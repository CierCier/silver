//! What a package manifest adds to a workspace.

use std::path::{Path, PathBuf};

use agc::package::{
    ManifestSourceSpec, PackageResolver, ResolvedTargetSource, TargetKind, TargetSourceSpec,
    parse_manifest,
};
use rustc_hash::FxHashSet;

pub use agc::package::MANIFEST_FILE;

#[derive(Debug, Default)]
pub struct Packages {
    /// The directory of each package, the manifest's own first.
    pub roots: Vec<PathBuf>,
    /// Entry files of the manifest's own targets and of its member packages.
    pub entries: Vec<PathBuf>,
    pub imports: Vec<DependencyImport>,
    pub errors: Vec<String>,
}

#[derive(Debug)]
pub struct DependencyImport {
    pub name: String,
    pub source: PathBuf,
    /// Only files below this directory see the import.
    pub owner_root: PathBuf,
}

impl Packages {
    /// Resolves `manifest` as `agc build` does. A graph the compiler refuses
    /// still gives its local packages, so that editing keeps working.
    pub fn load(manifest: &Path) -> Self {
        let Ok(graph) = PackageResolver::resolve_root(manifest) else {
            return Self::load_local(manifest);
        };
        // Members are packages a target names. Dependencies are not reported.
        let mut members = vec![graph.root()];
        let mut entries = Vec::new();
        let mut next = 0;
        while let Some(package) = members.get(next).and_then(|id| graph.package(*id)) {
            next += 1;
            for target in &package.targets {
                match &target.source {
                    ResolvedTargetSource::Entry(entry) => entries.push(entry.clone()),
                    ResolvedTargetSource::Manifest(id) if !members.contains(id) => members.push(*id),
                    ResolvedTargetSource::Manifest(_) => {}
                }
            }
        }
        let imports = graph
            .dependency_imports()
            .unwrap_or_default()
            .into_iter()
            .map(|import| DependencyImport {
                name: import.name,
                source: import.source,
                owner_root: import.owner_root,
            })
            .collect();
        Self { roots: graph.package_roots(), entries, imports, errors: Vec::new() }
    }

    fn load_local(manifest: &Path) -> Self {
        let mut packages = Self::default();
        let mut visited = FxHashSet::default();
        packages.visit(manifest, true, &mut visited);
        packages
    }

    /// Returns the entry of the package's library.
    fn visit(
        &mut self,
        manifest: &Path,
        is_member: bool,
        visited: &mut FxHashSet<PathBuf>,
    ) -> Option<PathBuf> {
        let parsed = match parse_manifest(manifest) {
            Ok(parsed) => parsed,
            Err(error) => {
                self.errors.push(format!("{}: {error}", manifest.display()));
                return None;
            }
        };
        let root = parsed.manifest_path.parent()?.to_path_buf();
        let local = |path: &Path| {
            let path = root.join(path);
            if path.is_dir() { path.join(MANIFEST_FILE) } else { path }
        };
        let library = parsed
            .targets
            .iter()
            .filter(|target| target.kind == TargetKind::Lib)
            .find_map(|target| match &target.source {
                TargetSourceSpec::Entry(entry) => Some(root.join(entry)),
                TargetSourceSpec::Manifest(_) => None,
            });
        if !visited.insert(parsed.manifest_path.clone()) {
            return library;
        }
        self.roots.push(root.clone());
        for target in &parsed.targets {
            match &target.source {
                TargetSourceSpec::Entry(entry) if is_member => self.entries.push(root.join(entry)),
                TargetSourceSpec::Manifest(ManifestSourceSpec::Local(path)) => {
                    self.visit(&local(path), is_member, visited);
                }
                _ => {}
            }
        }
        for (name, dependency) in &parsed.dependencies {
            if let ManifestSourceSpec::Local(path) = &dependency.source
                && let Some(source) = self.visit(&local(path), false, visited)
            {
                self.imports.push(DependencyImport {
                    name: name.clone(),
                    source,
                    owner_root: root.clone(),
                });
            }
        }
        library
    }
}
