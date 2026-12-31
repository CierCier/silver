//! The files the server can see, and an immutable view of them per request.

use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, LazyLock};
use std::time::{Duration, Instant, SystemTime};

use agc::frontend::Tooling;
use agc::module_loader::{ImportRoots, ModuleLoader, module_loader_default_dirs};
use agc::package::DependencyImport;
use agc::parser::ast::Identifier;
use agc::vfs::{DiskFs, OverlayFs, Vfs};
use lsp_types::Url;
use parking_lot::{Condvar, Mutex};
use rustc_hash::{FxHashMap, FxHashSet};

use crate::analysis::{self, Analysis, canonical};
use crate::index::FileIndex;
use crate::packages::{MANIFEST_FILE, Packages};
use crate::text::Text;

/// Directories that never hold a workspace's own sources.
const SKIPPED_DIRECTORIES: [&str; 3] = ["target", "node_modules", "dist"];

/// Set when the client no longer wants an answer.
#[derive(Clone, Default)]
pub struct Cancel(Arc<AtomicBool>);

/// The error of a cancelled request. The client already has its answer.
#[derive(Debug)]
pub struct Cancelled;

impl Cancel {
    pub fn cancel(&self) {
        self.0.store(true, Ordering::Relaxed);
    }

    pub fn is_cancelled(&self) -> bool {
        self.0.load(Ordering::Relaxed)
    }

    pub fn check(&self) -> Result<(), Cancelled> {
        if self.is_cancelled() { Err(Cancelled) } else { Ok(()) }
    }
}

pub struct SourceFile {
    pub path: PathBuf,
    pub text: Arc<Text>,
    /// Built by the first request that needs it, not by every edit.
    pub index: LazyLock<FileIndex, Box<dyn FnOnce() -> FileIndex + Send>>,
}

impl SourceFile {
    pub fn new(path: PathBuf, text: Text) -> Arc<Self> {
        let text = Arc::new(text);
        let indexed = text.clone();
        let index = LazyLock::new(Box::new(move || FileIndex::build(&indexed)) as _);
        Arc::new(Self { path, text, index })
    }

    /// The declaration called `name` whose name is at `range`, which is how a
    /// client refers back to one.
    pub fn decl_at(&self, name: &str, range: lsp_types::Range) -> Option<usize> {
        self.index
            .decls
            .iter()
            .position(|decl| decl.name == name && self.text.range(decl.name_span) == range)
    }
}

impl PartialEq for SourceFile {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.text.content == other.text.content
    }
}

#[derive(Clone)]
pub struct Document {
    /// As the client spells it.
    pub url: Url,
    pub version: i32,
    pub file: Arc<SourceFile>,
}

/// How long after its timestamp a file may change again without getting a new
/// one. File systems keep time in steps, some of them of two seconds.
const TIMESTAMP_STEP: Duration = Duration::from_secs(2);

/// A file as it was read from the disk.
struct DiskFile {
    modified: Option<SystemTime>,
    /// Whether a later change is sure to change `modified`.
    is_settled: bool,
    file: Arc<SourceFile>,
}

struct CachedAnalysis {
    /// The files the analysis read.
    files: Vec<(PathBuf, Option<Arc<SourceFile>>)>,
    /// Paths of the open files: opening a file can change what an import finds.
    open: FxHashSet<PathBuf>,
    /// The generation of the search paths and of files that came or went.
    layout: u64,
    analysis: Arc<Analysis>,
}

/// Results that stay valid across edits to other files.
#[derive(Default)]
struct Caches {
    /// One lock per file, so that requests for a file share one analysis and
    /// other files do not wait for it.
    analyses: Mutex<FxHashMap<PathBuf, Arc<Mutex<Option<CachedAnalysis>>>>>,
    disk: Mutex<FxHashMap<PathBuf, DiskFile>>,
    /// The link the workspace reaches a file by, for each linked file.
    links: Mutex<FxHashMap<PathBuf, PathBuf>>,
    /// Resolved packages by manifest. A Git dependency makes resolving slow.
    packages: Mutex<FxHashMap<PathBuf, Arc<Packages>>>,
    /// Whether the first scan of the workspace is over.
    indexed: Mutex<bool>,
    index_done: Condvar,
}

/// The state one request sees. Later edits do not change it.
#[derive(Clone)]
pub struct Snapshot {
    pub documents: Arc<FxHashMap<PathBuf, Document>>,
    pub roots: Arc<Vec<PathBuf>>,
    pub layout: u64,
    caches: Arc<Caches>,
}

impl Snapshot {
    pub fn new(roots: Vec<PathBuf>) -> Self {
        Self {
            documents: Arc::default(),
            roots: Arc::new(roots),
            layout: 0,
            caches: Arc::default(),
        }
    }

    /// Drops what was read from `path`, or from everything after a manifest.
    pub fn forget(&mut self, path: &Path) {
        self.layout += 1;
        self.caches.disk.lock().remove(path);
        if path.file_name().is_some_and(|name| name == MANIFEST_FILE) {
            self.caches.packages.lock().clear();
        }
    }

    /// Reads the workspace, the packages and the standard library ahead of
    /// the requests that need them. `report` is told of each file.
    pub fn preload(&self, cancel: &Cancel, mut report: impl FnMut(usize, usize)) {
        let mut files = self.workspace_files();
        for root in module_loader_default_dirs(None) {
            files.extend(source_files(&root.join("std")));
        }
        for (done, path) in files.iter().enumerate() {
            if cancel.is_cancelled() {
                break;
            }
            if let Some(file) = self.file(path) {
                LazyLock::force(&file.index);
            }
            report(done + 1, files.len());
        }
    }

    pub fn set_preloaded(&self, preloaded: bool) {
        *self.caches.indexed.lock() = preloaded;
        self.caches.index_done.notify_all();
    }

    pub fn is_preloaded(&self) -> bool {
        *self.caches.indexed.lock()
    }

    /// Waits for the first scan, so that a query does not repeat its work.
    pub fn wait_for_preload(&self, cancel: &Cancel) -> Result<(), Cancelled> {
        while !self.preloads_within(Duration::MAX, cancel)? {}
        Ok(())
    }

    /// Waits for the first scan for `limit` at most. False when it takes longer.
    pub fn preloads_within(&self, limit: Duration, cancel: &Cancel) -> Result<bool, Cancelled> {
        let start = Instant::now();
        let mut indexed = self.caches.indexed.lock();
        while !*indexed && start.elapsed() < limit {
            cancel.check()?;
            self.caches.index_done.wait_for(&mut indexed, Duration::from_millis(20));
        }
        cancel.check()?;
        Ok(*indexed)
    }

    /// The file at `path`. One that was removed stays until the client says so.
    pub fn file(&self, path: &Path) -> Option<Arc<SourceFile>> {
        if let Some(document) = self.documents.get(path) {
            return Some(document.file.clone());
        }
        // Taken before the content, so that a change in between is noticed.
        let now = SystemTime::now();
        let modified = std::fs::metadata(path).and_then(|metadata| metadata.modified()).ok();
        if let Some(cached) = self.caches.disk.lock().get(path)
            && (modified.is_none() || cached.is_settled && cached.modified == modified)
        {
            return Some(cached.file.clone());
        }
        let content =
            std::fs::read_to_string(path).ok().filter(|content| !content.contains('\0'))?;
        if let Ok(target) = std::fs::canonicalize(path)
            && target != path
        {
            self.caches.links.lock().insert(target, path.to_path_buf());
        }
        let is_settled = modified.is_some_and(|modified| {
            now.duration_since(modified).is_ok_and(|age| age > TIMESTAMP_STEP)
        });
        let mut disk = self.caches.disk.lock();
        // The same content keeps its index.
        let known = disk.get(path).filter(|cached| cached.file.text.content == content);
        let file = known
            .map(|cached| cached.file.clone())
            .unwrap_or_else(|| SourceFile::new(path.to_path_buf(), Text::new(content)));
        disk.insert(path.to_path_buf(), DiskFile { modified, is_settled, file: file.clone() });
        Some(file)
    }

    pub fn file_at(&self, url: &Url) -> Option<Arc<SourceFile>> {
        self.file(&path_of(url))
    }

    /// The address of `path` as the client knows it.
    pub fn url(&self, path: &Path) -> Option<Url> {
        match self.documents.get(path) {
            Some(document) => Some(document.url.clone()),
            None => Url::from_file_path(path).ok(),
        }
    }

    /// The files the compiler reads: the disk, with the text of open files
    /// and of files that vanished without the client saying so.
    pub fn vfs(&self) -> Arc<dyn Vfs> {
        Arc::new(OverlayFs::new(self.overlay(), Arc::new(DiskFs)))
    }

    fn overlay(&self) -> FxHashMap<PathBuf, String> {
        let disk = self.caches.disk.lock();
        let vanished = disk.iter().filter(|(path, _)| !path.exists());
        let vanished =
            vanished.map(|(path, cached)| (path.clone(), cached.file.text.content.clone()));
        let open = self
            .documents
            .iter()
            .map(|(path, document)| (path.clone(), document.file.text.content.clone()));
        vanished.chain(open).collect()
    }

    fn is_current(&self, cached: &CachedAnalysis) -> bool {
        cached.layout == self.layout
            && cached.open.len() == self.documents.len()
            && cached.open.iter().all(|path| self.documents.contains_key(path))
            && cached.files.iter().all(|(path, file)| self.file(path) == *file)
    }

    /// The checker's view of `path`, computed when a file it read has changed.
    pub fn analysis(&self, path: &Path) -> Arc<Analysis> {
        let slot = self.caches.analyses.lock().entry(path.to_path_buf()).or_default().clone();
        let mut slot = slot.lock();
        if let Some(cached) = slot.as_ref()
            && self.is_current(cached)
        {
            return cached.analysis.clone();
        }
        let Some(file) = self.file(path) else {
            return Arc::default();
        };
        let analysis = Arc::new(self.analyze_text(path, &file.text.content, Tooling::Diagnostics));
        *slot = Some(CachedAnalysis {
            files: analysis.files.iter().map(|path| (path.clone(), self.file(path))).collect(),
            open: self.documents.keys().cloned().collect(),
            layout: self.layout,
            analysis: analysis.clone(),
        });
        analysis
    }

    /// Analyzes `content` as the text of `path`, without caching.
    pub fn analyze_text(&self, path: &Path, content: &str, tooling: Tooling) -> Analysis {
        let links = self.caches.links.lock().clone();
        let vfs = self.vfs();
        analysis::run(path, content, || self.loader(path, vfs), &links, tooling)
    }

    /// Resolves imports as `agc check` does: relative to the file, then
    /// packages, workspace folders and the sysroot. It reads through `vfs`.
    pub fn loader(&self, path: &Path, vfs: Arc<dyn Vfs>) -> ModuleLoader {
        let mut loader = ModuleLoader::new();
        loader.vfs = vfs;
        loader.no_cache = true;
        let packages = self.packages_above(path);
        let package_roots: Vec<PathBuf> =
            packages.iter().flat_map(|packages| packages.roots.iter().cloned()).collect();
        let package_imports: Vec<DependencyImport> =
            packages.iter().flat_map(|packages| packages.imports.iter().cloned()).collect();
        loader.add_import_roots(&ImportRoots {
            dirs: &[],
            package_roots: &package_roots,
            include_dirs: &self.roots,
            package_imports: &package_imports,
            sysroot: None,
        });
        loader
    }

    pub fn packages(&self, manifest: &Path) -> Arc<Packages> {
        if let Some(packages) = self.caches.packages.lock().get(manifest) {
            return packages.clone();
        }
        let packages = Arc::new(Packages::load(manifest));
        self.caches.packages.lock().insert(manifest.to_path_buf(), packages.clone());
        packages
    }

    /// Packages of the manifests above `path`, nearest first.
    fn packages_above(&self, path: &Path) -> Vec<Arc<Packages>> {
        path.ancestors()
            .skip(1)
            .map(|directory| directory.join(MANIFEST_FILE))
            .filter(|manifest| manifest.is_file())
            .map(|manifest| self.packages(&manifest))
            .collect()
    }

    /// Manifests below the workspace folders and above the open files.
    pub fn manifests(&self) -> Vec<PathBuf> {
        let mut manifests: Vec<PathBuf> =
            self.roots.iter().flat_map(|root| files(root, |name| name == MANIFEST_FILE)).collect();
        for path in self.documents.keys() {
            let above = path.ancestors().skip(1).map(|directory| directory.join(MANIFEST_FILE));
            manifests.extend(above.filter(|manifest| manifest.is_file()));
        }
        manifests.sort();
        manifests.dedup();
        manifests
    }

    /// Source files of the workspace folders and their packages, open files,
    /// and everything these import.
    pub fn workspace_files(&self) -> Vec<PathBuf> {
        let mut imports = Imports::new(self);
        let mut found = self.own_files();
        let mut seen: FxHashSet<PathBuf> = found.iter().cloned().collect();
        let mut next = 0;
        while next < found.len() {
            if let Some(file) = self.file(&found[next]) {
                for import in &file.index.imports {
                    if let Some(path) = imports.find(&file.path, &import.path)
                        && path.extension().is_some_and(|extension| extension == "ag")
                        && seen.insert(path.clone())
                    {
                        found.push(path);
                    }
                }
            }
            next += 1;
        }
        found.sort();
        found
    }

    fn own_files(&self) -> Vec<PathBuf> {
        let mut found: Vec<PathBuf> = self.documents.keys().cloned().collect();
        for root in self.roots.iter() {
            found.extend(source_files(root));
        }
        for manifest in self.manifests() {
            let packages = self.packages(&manifest);
            found.extend(packages.entries.iter().map(|entry| canonical(entry)));
            for root in &packages.roots {
                if !self.roots.iter().any(|folder| root.starts_with(folder)) {
                    found.extend(source_files(root));
                }
            }
        }
        found.sort();
        found.dedup();
        found
    }

    /// Entry files of the packages at the workspace folders.
    pub fn project_entries(&self) -> Vec<PathBuf> {
        self.roots
            .iter()
            .map(|root| root.join(MANIFEST_FILE))
            .filter(|manifest| manifest.is_file())
            .flat_map(|manifest| self.packages(&manifest).entries.clone())
            .map(|entry| canonical(&entry))
            .collect()
    }

    /// Whether the user may edit `path` as part of the workspace.
    pub fn in_workspace(&self, path: &Path) -> bool {
        self.documents.contains_key(path) || self.roots.iter().any(|root| path.starts_with(root))
    }
}

/// Resolves imports of many files, with one loader per directory, over the
/// snapshot's files.
pub struct Imports<'a> {
    snapshot: &'a Snapshot,
    pub vfs: Arc<dyn Vfs>,
    loaders: FxHashMap<PathBuf, ModuleLoader>,
}

impl<'a> Imports<'a> {
    pub fn new(snapshot: &'a Snapshot) -> Self {
        Self { snapshot, vfs: snapshot.vfs(), loaders: FxHashMap::default() }
    }

    /// The file that `import path` in `from` names.
    pub fn find(&mut self, from: &Path, path: &[String]) -> Option<PathBuf> {
        let directory = from.parent()?;
        if !self.loaders.contains_key(directory) {
            let loader = self.snapshot.loader(from, self.vfs.clone());
            self.loaders.insert(directory.to_path_buf(), loader);
        }
        let segments: Vec<Identifier> = path
            .iter()
            .map(|name| Identifier { name: name.clone(), span: Default::default() })
            .collect();
        let found = self.loaders[directory].find_source_import(&segments, Some(directory))?;
        Some(canonical(&found.source_path))
    }
}

pub fn source_files(root: &Path) -> Vec<PathBuf> {
    files(root, |name| name.ends_with(".ag"))
}

/// Canonical paths of the files below `root` whose name `accepts`.
fn files(root: &Path, accepts: impl Fn(&str) -> bool) -> Vec<PathBuf> {
    let mut found = Vec::new();
    let mut directories = vec![root.to_path_buf()];
    while let Some(directory) = directories.pop() {
        for entry in std::fs::read_dir(&directory).into_iter().flatten().flatten() {
            let name = entry.file_name();
            let name = name.to_string_lossy();
            if name.starts_with('.') || SKIPPED_DIRECTORIES.contains(&name.as_ref()) {
                continue;
            }
            match entry.file_type() {
                Ok(kind) if kind.is_dir() => directories.push(entry.path()),
                Ok(_) if accepts(&name) => found.push(canonical(&entry.path())),
                _ => {}
            }
        }
    }
    found
}

/// The path the server knows `url` by. An unsaved buffer has a made-up one.
pub fn path_of(url: &Url) -> PathBuf {
    match url.to_file_path() {
        Ok(path) => canonical(&path),
        Err(()) => PathBuf::from(url.as_str()),
    }
}
