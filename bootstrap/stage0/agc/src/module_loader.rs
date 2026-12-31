use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::path::{Path, PathBuf};

use crate::module_artifact::{ExportKind, ModuleArtifact};
use crate::parser::ast;
use crate::vfs::{DiskFs, Vfs};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ResolvedSourceImport {
    pub module_path: String,
    pub source_path: PathBuf,
    pub kind: ResolvedSourceImportKind,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ResolvedSourceImportKind {
    File,
    Module,
}

#[derive(Debug, Clone)]
struct PackageImport {
    module_path: String,
    source_path: PathBuf,
    kind: ResolvedSourceImportKind,
    owner_root: PathBuf,
}

use crate::cache_store::{CacheFingerprint, CacheKey, CacheKeyBuilder, CacheStore, CachedModule};
use parking_lot::Mutex;
use std::sync::Arc;

pub struct ModuleLoader {
    /// What every read and path probe of the unit goes through.
    pub vfs: Arc<dyn Vfs>,
    pub search_dirs: Vec<PathBuf>,
    package_imports: Vec<PackageImport>,
    pub cwd: Option<PathBuf>,
    /// Cache of loaded module artifacts keyed by module path (e.g. "std.mem.vec").
    pub module_cache: Mutex<HashMap<String, Result<ModuleArtifact, String>>>,
    pub cache_store: Option<Arc<CacheStore>>,
    pub computed_keys: Mutex<HashMap<PathBuf, CacheKey>>,
    pub no_cache: bool,
    /// The settings the units of the build compile with.
    pub build: CacheFingerprint,
}

impl Default for ModuleLoader {
    fn default() -> Self {
        Self::new()
    }
}

impl ModuleLoader {
    pub fn new() -> Self {
        Self {
            vfs: Arc::new(DiskFs),
            search_dirs: Vec::new(),
            package_imports: Vec::new(),
            cwd: std::env::current_dir().ok(),
            module_cache: Mutex::new(HashMap::default()),
            cache_store: None,
            computed_keys: Mutex::new(HashMap::default()),
            no_cache: false,
            build: CacheFingerprint { emit: "default", ..CacheFingerprint::default() },
        }
    }

    pub fn record_computed_cache_key(&self, source_path: &Path, key: CacheKey) {
        self.computed_keys.lock().insert(canonical_or_self(source_path), key);
    }

    pub fn lookup_computed_cache_key(&self, source_path: &Path) -> Option<CacheKey> {
        self.computed_keys.lock().get(&canonical_or_self(source_path)).cloned()
    }

    /// The object cache key of `source_path`, with the keys of its dependencies.
    pub fn compute_cache_key(
        &self,
        source_path: &Path,
        deps: &[(String, String)],
    ) -> Option<CacheKey> {
        let canonical = canonical_or_self(source_path);
        let mut builder = CacheKeyBuilder::new(canonical.display().to_string());
        if builder.add_file(&canonical, self.vfs.as_ref()).is_err() {
            return None;
        }
        // Without a binary identity, objects from another compiler build at the
        // same commit would look current, so such a compiler does not cache.
        builder.add_field("compiler_version", crate::cache_store::compiler_identity()?);
        self.build.add_to(&mut builder);
        if !deps.is_empty() {
            builder.add_dependencies(deps);
        }
        Some(builder.finish())
    }

    pub fn get_cached_module(&self, source_path: &Path) -> Option<CachedModule> {
        if self.no_cache {
            return None;
        }
        let store = self.cache_store.as_ref()?;
        if let Some(key) = self.lookup_computed_cache_key(source_path) {
            return store.get(&key);
        }
        let key = self.compute_cache_key(source_path, &[])?;
        store.get(&key)
    }

    pub fn add_search_dir(&mut self, dir: impl Into<PathBuf>) {
        let dir = dir.into();
        if !self.search_dirs.contains(&dir) {
            self.search_dirs.push(dir);
        }
    }

    pub fn add_package_import(
        &mut self,
        module_path: impl Into<String>,
        source_path: impl Into<PathBuf>,
        owner_root: impl Into<PathBuf>,
    ) {
        let source_path = source_path.into();
        let (source_path, kind) =
            if source_path.extension().and_then(|ext| ext.to_str()) == Some("agm") {
                (source_path, ResolvedSourceImportKind::Module)
            } else {
                let artifact_path = source_path.with_extension("agm");
                if self.vfs.is_file(&artifact_path) {
                    (artifact_path, ResolvedSourceImportKind::Module)
                } else {
                    (source_path, ResolvedSourceImportKind::File)
                }
            };
        self.package_imports.push(PackageImport {
            module_path: module_path.into(),
            source_path,
            kind,
            owner_root: owner_root.into(),
        });
    }

    fn load_cached_module(&self, module_path: &str) -> Result<ModuleArtifact, String> {
        let mut cache = self.module_cache.lock();
        if let Some(entry) = cache.get(module_path) {
            return entry.clone();
        }
        let artifact_path = self.find_module_path(module_path).or_else(|| {
            let idents: Vec<ast::Identifier> = module_path
                .split('.')
                .map(|name| ast::Identifier {
                    name: name.to_string(),
                    span: crate::lexer::Span::default(),
                })
                .collect();
            let resolved = self.find_source_import(&idents, None)?;
            match self.get_cached_module(&resolved.source_path) {
                Some(cached) => Some(cached.agm_path),
                None => (resolved.kind == ResolvedSourceImportKind::Module)
                    .then_some(resolved.source_path),
            }
        });
        let artifact_path =
            artifact_path.ok_or_else(|| format!("module `{module_path}` not found"))?;
        let result = ModuleArtifact::from_path(&artifact_path, self.vfs.as_ref());
        cache.insert(module_path.to_string(), result.clone());
        result
    }

    pub fn find_module_path(&self, module: &str) -> Option<PathBuf> {
        let segments = module.split('.').filter(|segment| !segment.is_empty()).collect::<Vec<_>>();
        if segments.is_empty() {
            return None;
        }

        for dir in &self.search_dirs {
            let mut candidate = dir.clone();
            for segment in &segments {
                candidate.push(segment);
            }
            candidate.set_extension("agm");
            if self.vfs.is_file(&candidate) {
                return Some(candidate);
            }
            let submodule_config = candidate.with_extension("submodule.toml");
            if self.vfs.is_file(&submodule_config) {
                match ensure_submodule_built(self.vfs.as_ref(), &submodule_config, &candidate) {
                    Ok(compiled) => return Some(compiled),
                    Err(err) => {
                        eprintln!("agc: {err}");
                    }
                }
            }
        }
        None
    }

    pub fn resolve_module_closure(
        &self,
        roots: &[ModuleArtifact],
    ) -> Result<Vec<ModuleArtifact>, String> {
        let mut seen = HashSet::default();
        let mut resolved = Vec::new();

        self.resolve_module_closure_dfs(roots, &mut seen, &mut resolved)?;

        Ok(resolved)
    }

    /// Recursive DFS helper for `resolve_module_closure`. Every module path is
    /// visited at most once (the seen set dedups), so dependency cycles — even
    /// mutual ones — resolve to a single copy of each module rather than
    /// recursing forever.
    fn resolve_module_closure_dfs(
        &self,
        modules: &[ModuleArtifact],
        seen: &mut HashSet<String>,
        resolved: &mut Vec<ModuleArtifact>,
    ) -> Result<(), String> {
        for module in modules {
            if !seen.insert(module.module_path.clone()) {
                continue;
            }
            for dep in &module.module_deps {
                if let Ok(dep_module) = self.load_cached_module(dep) {
                    self.resolve_module_closure_dfs(
                        std::slice::from_ref(&dep_module),
                        seen,
                        resolved,
                    )?;
                }
            }
            resolved.push(module.clone());
        }
        Ok(())
    }

    pub fn find_source_import(
        &self,
        path: &[ast::Identifier],
        base_dir: Option<&Path>,
    ) -> Option<ResolvedSourceImport> {
        let segments: Vec<&str> = path.iter().map(|segment| segment.name.as_str()).collect();
        if segments.is_empty() {
            return None;
        }

        let module_path = segments.join(".");
        let found = |source_path, kind| ResolvedSourceImport {
            module_path: module_path.clone(),
            source_path,
            kind,
        };
        let from_import = |import: &PackageImport| found(import.source_path.clone(), import.kind);
        let in_root = |root: &Path| {
            resolve_source_in_root(self.vfs.as_ref(), root, &segments)
                .map(|(path, kind)| found(path, kind))
        };

        // Priority 1: relative to the currently compiled file. Priority 2: the
        // working directory of the process.
        if let Some(import) =
            base_dir.and_then(in_root).or_else(|| self.cwd.as_deref().and_then(in_root))
        {
            return Some(import);
        }

        // Package aliases are scoped to the package containing the importing
        // source, so nested packages can reuse a dependency name safely.
        let aliases =
            || self.package_imports.iter().filter(|import| import.module_path == module_path);
        if let Some(import) = aliases()
            .filter(|import| base_dir.is_some_and(|base| base.starts_with(&import.owner_root)))
            .max_by_key(|import| import.owner_root.components().count())
        {
            return Some(from_import(import));
        }

        // Priority 3+: include dirs then sysroot dirs as appended by
        // build_module_loader, skipping those already checked above.
        if let Some(import) = self
            .search_dirs
            .iter()
            .filter(|root| base_dir != Some(root.as_path()) && self.cwd.as_ref() != Some(*root))
            .find_map(|root| in_root(root))
        {
            return Some(import);
        }

        // Module dependency closure resolution has no importing source path.
        // Use a deterministic fallback for aliases that are unambiguous in
        // the resolved graph.
        let mut imports = aliases();
        let import = imports.next()?;
        imports
            .all(|other| other.source_path == import.source_path && other.kind == import.kind)
            .then(|| from_import(import))
    }
}

fn canonical_or_self(path: &Path) -> PathBuf {
    std::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf())
}

/// `agsm` next to this executable, in the working directory's build output,
/// or on `PATH`.
fn find_agsm_binary() -> Option<PathBuf> {
    let beside = std::env::current_exe().ok().and_then(|exe| Some(exe.parent()?.to_path_buf()));
    let built = std::env::current_dir()
        .ok()
        .into_iter()
        .flat_map(|cwd| ["debug", "release"].map(|profile| cwd.join("target").join(profile)));
    let path = std::env::var_os("PATH");
    beside
        .into_iter()
        .chain(built)
        .chain(path.iter().flat_map(std::env::split_paths))
        .map(|dir| dir.join("agsm"))
        .find(|candidate| candidate.is_file())
}

fn ensure_submodule_built(
    vfs: &dyn Vfs,
    submodule_config: &Path,
    output_path: &Path,
) -> Result<PathBuf, String> {
    // agsm decides staleness from timestamps and may rebuild the module, so
    // a manifest cannot prove such a build current.
    vfs.mark_unreplayable();
    let modified = |path: &Path| std::fs::metadata(path).map(|meta| meta.modified());
    let stale = !output_path.is_file()
        || match (modified(submodule_config), modified(output_path)) {
            (Ok(Ok(config)), Ok(Ok(output))) => config > output,
            (Ok(_), Ok(_)) => false,
            _ => true,
        };
    if !stale {
        return Ok(output_path.to_path_buf());
    }

    let agsm_bin = find_agsm_binary().ok_or_else(|| {
        format!("`agsm` binary not found to compile {}", submodule_config.display())
    })?;

    let output = std::process::Command::new(agsm_bin)
        .arg("build")
        .arg(submodule_config)
        .arg("-o")
        .arg(output_path)
        .output()
        .map_err(|err| format!("failed to execute agsm: {err}"))?;

    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        return Err(format!(
            "agsm build failed for {}: {}",
            submodule_config.display(),
            stderr.trim()
        ));
    }

    Ok(output_path.to_path_buf())
}

fn resolve_source_in_root(
    vfs: &dyn Vfs,
    root: &Path,
    segments: &[&str],
) -> Option<(PathBuf, ResolvedSourceImportKind)> {
    let mut joined = root.to_path_buf();
    for segment in segments {
        joined.push(segment);
    }

    // Prefer the source file, then the module interface file.
    for (extension, kind) in
        [("ag", ResolvedSourceImportKind::File), ("agm", ResolvedSourceImportKind::Module)]
    {
        let path = joined.with_extension(extension);
        if vfs.is_file(&path) {
            return Some((path, kind));
        }
    }

    // On-demand build from submodule configuration (.submodule.toml)
    let submodule_config = joined.with_extension("submodule.toml");
    if vfs.is_file(&submodule_config) {
        match ensure_submodule_built(vfs, &submodule_config, &joined.with_extension("agm")) {
            Ok(compiled) => return Some((compiled, ResolvedSourceImportKind::Module)),
            Err(err) => {
                eprintln!("agc: {err}");
            }
        }
    }

    None
}

pub fn import_path_to_string(path: &[ast::Identifier]) -> String {
    path.iter().map(|segment| segment.name.as_str()).collect::<Vec<_>>().join(".")
}

/// Where imports look after the importing file's directory and the working
/// directory, in order. `agc` and the language server both build their
/// loaders from one, so an editor resolves each import to the file the
/// compiler reads.
pub struct ImportRoots<'a> {
    /// Searched as they are, first.
    pub dirs: &'a [PathBuf],
    /// Each package root, then its `src` and `lib/silver` when they exist.
    pub package_roots: &'a [PathBuf],
    /// The `-I` directories, or an editor's workspace folders.
    pub include_dirs: &'a [PathBuf],
    /// The names a package's dependencies are imported by.
    pub package_imports: &'a [crate::package::DependencyImport],
    /// `--sysroot`, before the rest of the sysroot cascade.
    pub sysroot: Option<&'a Path>,
}

impl ModuleLoader {
    /// Adds `roots` to the search path.
    pub fn add_import_roots(&mut self, roots: &ImportRoots) {
        for dir in roots.dirs {
            self.add_search_dir(dir);
        }
        for root in roots.package_roots {
            self.add_search_dir(root);
            for dir in [root.join("src"), root.join("lib").join("silver")] {
                // Through the loader's files, so an editor's unsaved package
                // sources count.
                if self.vfs.is_dir(&dir) {
                    self.add_search_dir(dir);
                }
            }
        }
        for dir in roots.include_dirs {
            self.add_search_dir(dir);
        }
        for import in roots.package_imports {
            self.add_package_import(&import.name, &import.source, &import.owner_root);
        }
        for dir in module_loader_default_dirs(roots.sysroot) {
            self.add_search_dir(dir);
        }
    }
}

fn add_dir_unique(dirs: &mut Vec<PathBuf>, path: PathBuf) {
    if !dirs.contains(&path) {
        dirs.push(path);
    }
}

fn add_sysroot_candidates(dirs: &mut Vec<PathBuf>, root: &Path) {
    let inc = root.join("include");
    let inc_silver = inc.join("silver");
    if inc_silver.is_dir() {
        add_dir_unique(dirs, inc_silver);
    }
    add_dir_unique(dirs, inc);

    let lib = root.join("lib");
    let lib_silver = lib.join("silver");
    if lib_silver.is_dir() {
        add_dir_unique(dirs, lib_silver);
    }
    add_dir_unique(dirs, lib);
}

pub fn module_loader_default_dirs(sysroot: Option<&Path>) -> Vec<PathBuf> {
    let mut dirs = Vec::new();

    // 1. Explicit CLI --sysroot
    if let Some(root) = sysroot {
        add_sysroot_candidates(&mut dirs, root);
        // A source checkout keeps `std` at its top.
        add_dir_unique(&mut dirs, root.to_path_buf());
    }

    // 2. SILVER_SYSROOT environment variable
    if let Ok(home) = std::env::var("SILVER_SYSROOT")
        && !home.is_empty()
    {
        add_sysroot_candidates(&mut dirs, Path::new(&home));
        add_dir_unique(&mut dirs, PathBuf::from(home));
    }

    // 3. Build-time configured sysroot (from build.rs)
    if let Some(build_sysroot) = option_env!("SILVER_BUILD_SYSROOT")
        && !build_sysroot.is_empty()
    {
        add_sysroot_candidates(&mut dirs, Path::new(build_sysroot));
    }

    // 4. Executable-relative sysroot (e.g. <prefix>/bin/agc -> <prefix>/include, <prefix>/lib)
    if let Ok(current_exe) = std::env::current_exe()
        && let Some(bin_dir) = current_exe.parent()
        && let Some(prefix) = bin_dir.parent()
    {
        add_sysroot_candidates(&mut dirs, prefix);
    }

    // 5. User installation directory (~/.local/share/silver, $XDG_DATA_HOME/silver, etc.)
    if let Ok(xdg_data) = std::env::var("XDG_DATA_HOME") {
        if !xdg_data.is_empty() {
            let user_silver = Path::new(&xdg_data).join("silver");
            add_sysroot_candidates(&mut dirs, &user_silver);
        }
    } else if let Ok(home) = std::env::var("HOME")
        && !home.is_empty()
    {
        let user_silver = Path::new(&home).join(".local").join("share").join("silver");
        add_sysroot_candidates(&mut dirs, &user_silver);
    }

    // Standard system share directories
    add_sysroot_candidates(&mut dirs, Path::new("/usr/local/share/silver"));
    add_sysroot_candidates(&mut dirs, Path::new("/usr/share/silver"));

    // 6. Build-time configured include dirs
    if let Some(build_includes) = option_env!("SILVER_BUILD_INCLUDE_DIRS") {
        for path in std::env::split_paths(build_includes) {
            add_dir_unique(&mut dirs, path);
        }
    }

    // 7. Build-time configured root dirs
    if let Some(build_roots) = option_env!("SILVER_BUILD_ROOT_DIRS") {
        for path in std::env::split_paths(build_roots) {
            add_sysroot_candidates(&mut dirs, &path);
        }
    }

    dirs
}

/// A function export's signature, implemented trait and trait arguments: what
/// tells two overloads apart.
type OverloadKey = (String, Option<String>, Vec<String>);

pub fn validate_import_conflicts<'a>(
    imports: impl IntoIterator<Item = (&'a str, &'a ModuleArtifact)>,
) -> Result<(), String> {
    let mut non_function_exports: HashMap<String, (String, ExportKind)> = HashMap::default();
    let mut function_exports: HashMap<String, HashMap<OverloadKey, String>> = HashMap::default();
    let mut function_owner: HashMap<String, String> = HashMap::default();
    let mut seen_source_hashes = HashSet::default();

    for (module_path, module) in imports {
        if !seen_source_hashes.insert(module.source_hash_fnv1a64) {
            continue;
        }
        for export in &module.exports {
            let name = export.name.clone();
            match export.kind {
                ExportKind::Function => {
                    if let Some((prev_module, prev_kind)) = non_function_exports.get(&name) {
                        return Err(format!(
                            "import conflict for `{name}`: function from `{module_path}` conflicts with {} from `{prev_module}`",
                            export_kind_label(*prev_kind)
                        ));
                    }
                    function_owner.entry(name.clone()).or_insert_with(|| module_path.to_string());
                    let signatures = function_exports.entry(name.clone()).or_default();
                    let sig_key = (
                        export.signature.clone(),
                        export.impl_trait.clone(),
                        export.impl_trait_args.clone(),
                    );
                    if let Some(previous_module) = signatures.get(&sig_key) {
                        return Err(format!(
                            "import conflict for `{name}`: duplicate function signature `{}` from `{}` and `{}`",
                            export.signature, previous_module, module_path
                        ));
                    }
                    signatures.insert(sig_key, module_path.to_string());
                }
                kind => {
                    if let Some((prev_module, prev_kind)) = non_function_exports.get(&name) {
                        return Err(format!(
                            "import conflict for `{name}`: {} from `{module_path}` conflicts with {} from `{prev_module}`",
                            export_kind_label(kind),
                            export_kind_label(*prev_kind),
                        ));
                    }
                    if let Some(prev_module) = function_owner.get(&name) {
                        return Err(format!(
                            "import conflict for `{name}`: {} from `{module_path}` conflicts with function from `{prev_module}`",
                            export_kind_label(kind),
                        ));
                    }
                    non_function_exports.insert(name, (module_path.to_string(), kind));
                }
            }
        }
    }

    Ok(())
}

fn export_kind_label(kind: ExportKind) -> &'static str {
    match kind {
        ExportKind::Function => "function",
        ExportKind::Struct => "struct",
        ExportKind::Enum => "enum",
        ExportKind::Trait => "trait",
        ExportKind::Constant => "constant",
        ExportKind::Global => "global",
        ExportKind::TypeAlias => "type alias",
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::vfs::OverlayFs;

    #[test]
    fn an_unsaved_package_source_is_searched_when_its_directory_is_gone() {
        let root = std::env::temp_dir().join(format!("agc-overlay-pkg-{}", std::process::id()));
        std::fs::create_dir_all(&root).unwrap();
        let root = std::fs::canonicalize(&root).unwrap();
        let helper = root.join("src").join("helper.ag");
        let files = HashMap::from_iter([(helper.clone(), String::new())]);
        let mut loader = ModuleLoader::new();
        loader.vfs = Arc::new(OverlayFs::new(files, Arc::new(DiskFs)));
        loader.add_import_roots(&ImportRoots {
            dirs: &[],
            package_roots: std::slice::from_ref(&root),
            include_dirs: &[],
            package_imports: &[],
            sysroot: None,
        });
        let path = [ast::Identifier { name: "helper".into(), span: Default::default() }];
        let found = loader.find_source_import(&path, None).map(|import| import.source_path);
        std::fs::remove_dir_all(&root).unwrap();
        assert!(loader.search_dirs.contains(&root.join("src")), "{:?}", loader.search_dirs);
        assert_eq!(found, Some(helper));
    }
}
