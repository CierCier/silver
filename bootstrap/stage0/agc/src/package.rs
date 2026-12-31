//! Silver package manifests and dependency resolution.
//!
//! Package resolution deliberately stops at source paths and package roots.
//! The compiler's existing module loader and semantic pipeline remain the only
//! consumers of Silver source code.

use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

use rustc_hash::FxHashMap as HashMap;
use serde::Deserialize;

pub const MANIFEST_FILE: &str = "silver.toml";
const DEFAULT_PACKAGE_VERSION: &str = "0.1.0";
const DEFAULT_ENTRY: &str = "src/main.ag";
const DEFAULT_ENTRY_SOURCE: &str =
    "i32 main() {\n    @println(\"Hello, Silver!\");\n    return 0;\n}\n";

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InitializedPackage {
    pub root: PathBuf,
    pub name: String,
    pub manifest_path: PathBuf,
    pub entry_path: PathBuf,
}

pub fn initialize_package(
    root: &Path,
    name_override: Option<&str>,
) -> Result<InitializedPackage, String> {
    let fail = |what: &str, path: &Path, error: std::io::Error| {
        format!("failed to {what} `{}`: {error}", path.display())
    };
    if root.exists() && !root.is_dir() {
        return Err(format!("package target `{}` exists and is not a directory", root.display()));
    }
    fs::create_dir_all(root).map_err(|e| fail("create package directory", root, e))?;
    let root =
        fs::canonicalize(root).map_err(|e| fail("canonicalize package directory", root, e))?;
    let manifest_path = root.join(MANIFEST_FILE);
    if manifest_path.exists() {
        return Err(format!("package manifest already exists: `{}`", manifest_path.display()));
    }

    let name = match name_override {
        Some(name) => name,
        None => root.file_name().and_then(|name| name.to_str()).ok_or_else(|| {
            "could not detect a package name from the target directory; pass `--name NAME`"
                .to_string()
        })?,
    }
    .to_string();
    if name.trim().is_empty() {
        return Err("package name must not be empty".to_string());
    }
    if name.chars().any(char::is_control) {
        return Err("package name must not contain control characters".to_string());
    }

    let entry_path = root.join(DEFAULT_ENTRY);
    if entry_path.exists() && !entry_path.is_file() {
        return Err(format!(
            "package entry path `{}` exists and is not a file",
            entry_path.display()
        ));
    }
    let source_dir = entry_path.parent().unwrap_or(&root);
    fs::create_dir_all(source_dir)
        .map_err(|e| fail("create package source directory", source_dir, e))?;

    let quoted = toml::Value::String(name.clone()).to_string();
    let manifest = format!(
        "name = {quoted}\nversion = \"{DEFAULT_PACKAGE_VERSION}\"\n\n[bin.{quoted}]\nentry = \"{DEFAULT_ENTRY}\"\n"
    );
    fs::write(&manifest_path, manifest)
        .map_err(|e| fail("write package manifest", &manifest_path, e))?;
    if !entry_path.exists()
        && let Err(error) = fs::write(&entry_path, DEFAULT_ENTRY_SOURCE)
    {
        // Leave nothing that would make a retry report an existing package.
        let _ = fs::remove_file(&manifest_path);
        let _ = fs::remove_file(&entry_path);
        return Err(fail("write package entry", &entry_path, error));
    }

    // Best effort: a package works without Git.
    let git = |args: &[&str]| Command::new("git").args(args).current_dir(&root).output();
    let inside = git(&["rev-parse", "--is-inside-work-tree"])
        .is_ok_and(|output| output.status.success() && output.stdout.starts_with(b"true"));
    if !inside && !root.join(".git").exists() {
        let _ = git(&["init"]);
    }

    Ok(InitializedPackage { root, name, manifest_path, entry_path })
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TargetKind {
    Bin,
    Lib,
    Test,
}

impl TargetKind {
    pub fn label(self) -> &'static str {
        match self {
            Self::Bin => "bin",
            Self::Lib => "lib",
            Self::Test => "test",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TargetSelection {
    pub kind: Option<TargetKind>,
    pub name: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum GitSelector {
    Default,
    Branch(String),
    Tag(String),
    Rev(String),
}

/// Where a manifest says another package is.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ManifestSource {
    Local(PathBuf),
    /// The URL is the underlying Git one, without Silver's `git+` prefix.
    Git {
        url: String,
        selector: GitSelector,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct PackageId(pub usize);

/// A package as its manifest declares it (`R` is [`ManifestSource`]) or as
/// resolved, with other packages named by [`PackageId`] and entries absolute.
#[derive(Debug, Clone)]
pub struct Package<R = PackageId> {
    pub manifest_path: PathBuf,
    pub name: String,
    pub default_target: Option<String>,
    pub sanitize: Option<String>,
    pub targets: Vec<Target<R>>,
    pub dependencies: BTreeMap<String, R>,
}

pub type PackageManifest = Package<ManifestSource>;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Target<R = PackageId> {
    pub name: String,
    pub kind: TargetKind,
    pub source: TargetSource<R>,
    pub is_default: bool,
    pub sanitize: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TargetSource<R = PackageId> {
    Entry(PathBuf),
    /// The target is the one of the same name and kind in another package.
    Manifest(R),
}

/// A string field that may be omitted but not left empty.
#[derive(Debug, Deserialize, PartialEq, Eq, PartialOrd, Ord)]
#[serde(try_from = "String")]
struct Text(String);

impl TryFrom<String> for Text {
    type Error = &'static str;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        if value.is_empty() {
            return Err("must not be empty");
        }
        Ok(Self(value))
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawManifest {
    name: Text,
    #[expect(dead_code, reason = "required by the format, not used by the build")]
    version: Text,
    #[expect(dead_code, reason = "accepted by the format, not used by the build")]
    url: Option<Text>,
    #[serde(alias = "default-target", alias = "default")]
    default_target: Option<Text>,
    sanitize: Option<Text>,
    #[serde(default)]
    bin: BTreeMap<Text, RawTarget>,
    #[serde(default)]
    lib: BTreeMap<Text, RawTarget>,
    #[serde(default)]
    test: BTreeMap<Text, RawTarget>,
    #[serde(default)]
    dependencies: BTreeMap<Text, RawDependency>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields, expecting = "a table")]
struct RawTarget {
    entry: Option<Text>,
    manifest: Option<Text>,
    branch: Option<Text>,
    tag: Option<Text>,
    rev: Option<Text>,
    #[serde(default)]
    default: bool,
    sanitize: Option<Text>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields, expecting = "a table")]
struct RawDependency {
    manifest: Text,
    branch: Option<Text>,
    tag: Option<Text>,
    rev: Option<Text>,
}

fn relative_path(value: String, label: &str) -> Result<PathBuf, String> {
    let path = PathBuf::from(value);
    if path.is_absolute() {
        return Err(format!("{label} must be relative to the manifest"));
    }
    Ok(path)
}

fn git_selector(
    branch: Option<Text>,
    tag: Option<Text>,
    rev: Option<Text>,
    label: &str,
) -> Result<GitSelector, String> {
    if let Some(Text(rev)) = &rev
        && (rev.len() != 40 || !rev.bytes().all(|byte| byte.is_ascii_hexdigit()))
    {
        return Err(format!(
            "{label} field `rev` must be a full 40-character hexadecimal commit ID"
        ));
    }
    match (branch, tag, rev) {
        (None, None, None) => Ok(GitSelector::Default),
        (Some(Text(branch)), None, None) => Ok(GitSelector::Branch(branch)),
        (None, Some(Text(tag)), None) => Ok(GitSelector::Tag(tag)),
        (None, None, Some(Text(rev))) => Ok(GitSelector::Rev(rev)),
        _ => Err(format!(
            "{label} specifies multiple Git selectors; choose exactly one of `branch`, `tag`, or `rev`"
        )),
    }
}

fn manifest_source(
    manifest: String,
    selector: GitSelector,
    label: &str,
) -> Result<ManifestSource, String> {
    if let Some(url) = manifest.strip_prefix("git+") {
        if url.is_empty() {
            return Err(format!("{label} has an empty Git URL"));
        }
        let url = canonical_git_url(url);
        return Ok(ManifestSource::Git { url, selector });
    }
    if selector != GitSelector::Default {
        return Err(format!("{label} specifies Git selectors for a local manifest source"));
    }
    relative_path(manifest, &format!("{label} manifest")).map(ManifestSource::Local)
}

fn manifest_target(
    name: String,
    kind: TargetKind,
    raw: RawTarget,
) -> Result<Target<ManifestSource>, String> {
    let label = format!("target `[{}.{name}]`", kind.label());
    let selector = git_selector(raw.branch, raw.tag, raw.rev, &label)?;
    let source = match (raw.entry, raw.manifest) {
        (Some(Text(entry)), None) => {
            if selector != GitSelector::Default {
                return Err(format!(
                    "Git selectors are only valid with a `manifest` source for {label}"
                ));
            }
            TargetSource::Entry(relative_path(entry, &format!("{label} entry"))?)
        }
        (None, Some(Text(manifest))) => {
            TargetSource::Manifest(manifest_source(manifest, selector, &label)?)
        }
        _ => return Err(format!("{label} must specify exactly one of `entry` or `manifest`")),
    };
    Ok(Target {
        name,
        kind,
        source,
        is_default: raw.default,
        sanitize: raw.sanitize.map(|text| text.0),
    })
}

/// Every `tests/*.ag` beside the manifest is a test target unless one of
/// that name is declared.
fn discover_tests(manifest_path: &Path, targets: &mut Vec<Target<ManifestSource>>) {
    let entries = manifest_path.parent().and_then(|dir| fs::read_dir(dir.join("tests")).ok());
    let mut names: Vec<String> = entries
        .into_iter()
        .flatten()
        .flatten()
        .map(|entry| entry.path())
        .filter(|path| path.is_file() && path.extension().is_some_and(|ext| ext == "ag"))
        .filter_map(|path| path.file_stem()?.to_str().map(str::to_string))
        .filter(|name| !targets.iter().any(|t| t.kind == TargetKind::Test && t.name == *name))
        .collect();
    names.sort();
    targets.extend(names.into_iter().map(|name| Target {
        source: TargetSource::Entry(PathBuf::from(format!("tests/{name}.ag"))),
        name,
        kind: TargetKind::Test,
        is_default: false,
        sanitize: None,
    }));
}

fn lower_manifest(manifest_path: PathBuf, raw: RawManifest) -> Result<PackageManifest, String> {
    let mut targets = Vec::new();
    for (kind, table) in
        [(TargetKind::Bin, raw.bin), (TargetKind::Lib, raw.lib), (TargetKind::Test, raw.test)]
    {
        for (Text(name), target) in table {
            targets.push(manifest_target(name, kind, target)?);
        }
    }
    discover_tests(&manifest_path, &mut targets);
    let dependencies = raw
        .dependencies
        .into_iter()
        .map(|(Text(name), raw)| {
            let label = format!("dependency `{name}`");
            let selector = git_selector(raw.branch, raw.tag, raw.rev, &label)?;
            Ok((name, manifest_source(raw.manifest.0, selector, &label)?))
        })
        .collect::<Result<_, String>>()?;
    Ok(Package {
        manifest_path,
        name: raw.name.0,
        default_target: raw.default_target.map(|text| text.0),
        sanitize: raw.sanitize.map(|text| text.0),
        targets,
        dependencies,
    })
}

/// Reads the manifest at `path`, or `path/silver.toml` for a directory.
pub fn parse_manifest(path: impl AsRef<Path>) -> Result<PackageManifest, String> {
    let manifest_path = canonical_manifest_path(path.as_ref())?;
    let shown = manifest_path.display().to_string();
    let source = fs::read_to_string(&manifest_path)
        .map_err(|error| format!("failed to read package manifest `{shown}`: {error}"))?;
    toml::from_str(&source)
        .map_err(|error| format!("failed to parse package manifest `{shown}`: {error}"))
        .and_then(|raw| {
            lower_manifest(manifest_path, raw)
                .map_err(|error| format!("package manifest `{shown}`: {error}"))
        })
}

fn canonical_manifest_path(path: &Path) -> Result<PathBuf, String> {
    let candidate = if path.is_dir() { path.join(MANIFEST_FILE) } else { path.to_path_buf() };
    if !candidate.is_file() {
        return Err(format!("package manifest not found\n  path: {}", candidate.display()));
    }
    fs::canonicalize(&candidate).map_err(|error| {
        format!("failed to canonicalize package manifest `{}`: {error}", candidate.display())
    })
}

/// Return whether a command-line path names a manifest rather than a source
/// or module artifact. Manifest filenames are intentionally not restricted to
/// `silver.toml` so nested target manifests can use names such as `agc`.
pub fn is_manifest_candidate(path: &Path) -> bool {
    use std::io::Read;
    if !path.is_file() || path.extension().is_some_and(|ext| ext == "ag" || ext == "agm") {
        return false;
    }
    let mut magic = [0u8];
    !fs::File::open(path)
        .is_ok_and(|mut file| file.read_exact(&mut magic).is_ok() && magic[0] == 0x7f)
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ResolvedTarget {
    pub name: String,
    pub kind: TargetKind,
    pub entry: PathBuf,
    pub package: PackageId,
    pub sanitize: Option<String>,
}

/// A package dependency exposed to the compiler as a module import.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DependencyImport {
    pub name: String,
    pub owner_root: PathBuf,
    pub source: PathBuf,
}

/// The resolved packages, the root first. Loading rejects cycles.
#[derive(Debug, Clone)]
pub struct PackageGraph {
    packages: Vec<Package>,
}

fn package_dir(package: &Package) -> &Path {
    // A canonical file path always has a parent.
    package.manifest_path.parent().unwrap_or(Path::new("/"))
}

impl PackageGraph {
    /// Loads the package at `root` and everything it names. Git packages are
    /// cloned below `cache_dir`, by default the build cache's directory.
    pub fn resolve(root: &Path, cache_dir: Option<&Path>) -> Result<Self, String> {
        let mut resolver = Resolver {
            git_dir: cache_dir
                .map_or_else(crate::cache_store::CacheStore::default_cache_dir, Path::to_path_buf)
                .join("git"),
            ids: HashMap::default(),
            packages: Vec::new(),
            stack: Vec::new(),
        };
        let manifest = parse_manifest(root)?;
        resolver.load(manifest)?;
        let packages = resolver.packages.into_iter().flatten().collect();
        Ok(Self { packages })
    }

    pub fn root(&self) -> PackageId {
        PackageId(0)
    }

    pub fn package(&self, id: PackageId) -> Option<&Package> {
        self.packages.get(id.0)
    }

    /// Return every package directory as a module search root, preserving the
    /// graph's deterministic loading order and removing duplicate paths.
    pub fn package_roots(&self) -> Vec<PathBuf> {
        let mut roots: Vec<PathBuf> = Vec::new();
        for package in &self.packages {
            let root = package_dir(package);
            if !roots.iter().any(|seen| seen == root) {
                roots.push(root.to_path_buf());
            }
        }
        roots
    }

    /// Resolve each package dependency to its library target when one is
    /// declared. Binary-only dependencies remain valid graph nodes but are
    /// not importable modules.
    pub fn dependency_imports(&self) -> Result<Vec<DependencyImport>, String> {
        let mut imports: Vec<DependencyImport> = Vec::new();
        for owner in &self.packages {
            for (name, id) in &owner.dependencies {
                let dependency = &self.packages[id.0];
                if !dependency.targets.iter().any(|target| target.kind == TargetKind::Lib) {
                    continue;
                }
                let target =
                    find_target(dependency, TargetKind::Lib, Some(name)).map_err(|error| {
                        format!(
                            "cannot expose dependency `{name}` from package `{}`: {error}",
                            owner.name
                        )
                    })?;
                let target = self.flatten(*id, target)?;
                let import = DependencyImport {
                    name: name.clone(),
                    owner_root: package_dir(owner).to_path_buf(),
                    source: self.import_source(&target),
                };
                match imports
                    .iter()
                    .find(|i| i.name == import.name && i.owner_root == import.owner_root)
                {
                    Some(previous) if previous.source != import.source => {
                        return Err(format!(
                            "dependency import `{name}` is ambiguous between `{}` and `{}`",
                            previous.source.display(),
                            import.source.display()
                        ));
                    }
                    Some(_) => {}
                    None => imports.push(import),
                }
            }
        }
        Ok(imports)
    }

    /// A prebuilt interface beside the entry or installed with the package is
    /// preferred over the source.
    fn import_source(&self, target: &ResolvedTarget) -> PathBuf {
        let installed = package_dir(&self.packages[target.package.0])
            .join("lib/silver")
            .join(format!("{}.agm", target.name));
        [target.entry.with_extension("agm"), installed]
            .into_iter()
            .find(|path| path.is_file())
            .unwrap_or_else(|| target.entry.clone())
    }

    pub fn select_target(&self, selection: &TargetSelection) -> Result<ResolvedTarget, String> {
        let root = &self.packages[0];
        let named = |name: &str| root.targets.iter().find(|t| t.name == name);
        let target = match (&selection.name, selection.kind) {
            (Some(name), Some(kind)) => {
                root.targets.iter().find(|t| t.kind == kind && t.name == *name).ok_or_else(
                    || {
                        format!(
                            "package `{}` has no [{}.{name}] target (available: {})",
                            root.name,
                            kind.label(),
                            target_names(root, kind)
                        )
                    },
                )?
            }
            (Some(name), None) => named(name)
                .ok_or_else(|| format!("package `{}` has no target `{name}`", root.name))?,
            (None, Some(kind)) => find_target(root, kind, None)?,
            (None, None) => {
                let preferred = root
                    .default_target
                    .as_deref()
                    .and_then(named)
                    .or_else(|| root.targets.iter().find(|t| t.is_default))
                    .or_else(|| named(&root.name));
                match preferred {
                    Some(target) => target,
                    None if root.targets.iter().any(|t| t.kind == TargetKind::Bin) => {
                        find_target(root, TargetKind::Bin, None)?
                    }
                    None => find_target(root, TargetKind::Lib, None)?,
                }
            }
        };
        let resolved = self.flatten(self.root(), target)?;
        if !resolved.entry.is_file() {
            return Err(format!(
                "selected `{}` target `{}` has no source entry at `{}`; prebuilt `.agm` files can only satisfy library dependencies",
                resolved.kind.label(),
                resolved.name,
                resolved.entry.display()
            ));
        }
        Ok(resolved)
    }

    /// Follows manifest-backed targets to the one with an entry. Its sanitize
    /// setting wins, then each referring target's and its package's.
    fn flatten(&self, id: PackageId, target: &Target) -> Result<ResolvedTarget, String> {
        let mut resolved = match &target.source {
            TargetSource::Entry(entry) => ResolvedTarget {
                name: target.name.clone(),
                kind: target.kind,
                entry: entry.clone(),
                package: id,
                sanitize: None,
            },
            TargetSource::Manifest(child) => {
                let child_target =
                    find_target(&self.packages[child.0], target.kind, Some(&target.name))?;
                self.flatten(*child, child_target)?
            }
        };
        resolved.sanitize = resolved
            .sanitize
            .or_else(|| target.sanitize.clone())
            .or_else(|| self.packages[id.0].sanitize.clone());
        Ok(resolved)
    }

    pub fn test_targets(&self, id: PackageId) -> Result<Vec<ResolvedTarget>, String> {
        let mut targets = Vec::new();
        for target in self.packages[id.0].targets.iter().filter(|t| t.kind == TargetKind::Test) {
            let resolved = self.flatten(id, target)?;
            if resolved.entry.is_file() {
                targets.push(resolved);
            }
        }
        Ok(targets)
    }
}

fn target_names(package: &Package, kind: TargetKind) -> String {
    let names: Vec<&str> =
        package.targets.iter().filter(|t| t.kind == kind).map(|t| t.name.as_str()).collect();
    if names.is_empty() { "none".to_string() } else { names.join(", ") }
}

/// The target of `kind` to use when none is named: `preferred`, the
/// package's default, one named after the package, or the only one.
fn find_target<'a>(
    package: &'a Package,
    kind: TargetKind,
    preferred: Option<&str>,
) -> Result<&'a Target, String> {
    let targets: Vec<&Target> = package.targets.iter().filter(|t| t.kind == kind).collect();
    let named = |name: Option<&str>| targets.iter().find(|t| Some(t.name.as_str()) == name);
    let found = named(preferred)
        .or_else(|| named(package.default_target.as_deref()))
        .or_else(|| targets.iter().find(|t| t.is_default))
        .or_else(|| named(Some(&package.name)));
    match (found, targets.as_slice()) {
        (Some(target), _) | (None, [target]) => Ok(target),
        (None, []) => Err(format!("package `{}` has no `{}` targets", package.name, kind.label())),
        (None, _) => Err(format!(
            "package `{}` has multiple `{kind}` targets; select one with `--{kind}` (available: {})",
            package.name,
            target_names(package, kind),
            kind = kind.label(),
        )),
    }
}

struct Resolver {
    git_dir: PathBuf,
    /// Packages by canonical manifest path. A package's slot stays empty while
    /// what it names is being loaded.
    ids: HashMap<PathBuf, PackageId>,
    packages: Vec<Option<Package>>,
    /// Names of the packages being loaded, for cycle reports.
    stack: Vec<(PackageId, String)>,
}

impl Resolver {
    fn load(&mut self, manifest: PackageManifest) -> Result<PackageId, String> {
        if let Some(&id) = self.ids.get(&manifest.manifest_path) {
            let Some(start) = self.stack.iter().position(|(loading, _)| *loading == id) else {
                return Ok(id);
            };
            let chain: Vec<&str> =
                self.stack[start..].iter().map(|(_, name)| name.as_str()).collect();
            return Err(format!(
                "cyclic package dependency\n  {} -> {}",
                chain.join(" -> "),
                manifest.name
            ));
        }
        let id = PackageId(self.packages.len());
        self.ids.insert(manifest.manifest_path.clone(), id);
        self.stack.push((id, manifest.name.clone()));
        self.packages.push(None);

        let path = manifest.manifest_path;
        let dir = path.parent().unwrap_or(Path::new("/")).to_path_buf();
        let shown = path.display();
        let mut dependencies = BTreeMap::new();
        for (name, source) in &manifest.dependencies {
            let child = self.load_source(&dir, source).map_err(|error| {
                format!("failed to resolve dependency `{name}` from `{shown}`:\n  {error}")
            })?;
            dependencies.insert(name.clone(), child);
        }
        let mut targets = Vec::new();
        for target in manifest.targets {
            let label = format!("{}.{}", target.kind.label(), target.name);
            let source = match target.source {
                TargetSource::Entry(entry) => TargetSource::Entry(
                    resolve_entry_path(&dir, &entry, &label, target.kind == TargetKind::Lib)
                        .map_err(|error| format!("{error}\n  manifest: {shown}"))?,
                ),
                TargetSource::Manifest(source) => {
                    TargetSource::Manifest(self.load_source(&dir, &source).map_err(|error| {
                        format!("failed to resolve target `[{label}]` from `{shown}`:\n  {error}")
                    })?)
                }
            };
            targets.push(Target {
                name: target.name,
                kind: target.kind,
                source,
                is_default: target.is_default,
                sanitize: target.sanitize,
            });
        }

        self.stack.pop();
        self.packages[id.0] = Some(Package {
            manifest_path: path.clone(),
            name: manifest.name,
            default_target: manifest.default_target,
            sanitize: manifest.sanitize,
            targets,
            dependencies,
        });
        Ok(id)
    }

    fn load_source(
        &mut self,
        base_dir: &Path,
        source: &ManifestSource,
    ) -> Result<PackageId, String> {
        let path = match source {
            ManifestSource::Local(path) => {
                // A manifest may have any filename (`bin/agc`); otherwise the
                // path names the directory holding `silver.toml`.
                let joined = base_dir.join(path);
                if joined.is_file() || path.ends_with(MANIFEST_FILE) {
                    joined
                } else {
                    joined.join(MANIFEST_FILE)
                }
            }
            ManifestSource::Git { url, selector } => git_checkout(&self.git_dir, url, selector)?,
        };
        let manifest = parse_manifest(&path)?;
        self.load(manifest)
    }
}

/// A library entry may be absent when its prebuilt interface is present.
fn resolve_entry_path(
    base_dir: &Path,
    path: &Path,
    label: &str,
    allow_artifact: bool,
) -> Result<PathBuf, String> {
    let candidate = base_dir.join(path);
    if candidate.is_file() {
        return fs::canonicalize(&candidate).map_err(|error| {
            format!(
                "failed to canonicalize target `{label}` entry `{}`: {error}",
                candidate.display()
            )
        });
    }
    let artifact = candidate.with_extension("agm");
    if allow_artifact && artifact.is_file() {
        return fs::canonicalize(&artifact).map(|artifact| artifact.with_extension("ag")).map_err(
            |error| {
                format!(
                    "failed to canonicalize target `{label}` artifact `{}`: {error}",
                    artifact.display()
                )
            },
        );
    }
    Err(format!("target `{label}` entry source not found\n  path: {}", candidate.display()))
}

fn run_git(command: &mut Command, context: &str) -> Result<String, String> {
    let output =
        command.output().map_err(|error| format!("{context}: could not start Git: {error}"))?;
    if output.status.success() {
        return Ok(String::from_utf8_lossy(&output.stdout).into_owned());
    }
    let reason = String::from_utf8_lossy(&output.stderr).trim().to_string();
    let reason = if reason.is_empty() {
        format!("Git exited with status {}", output.status)
    } else {
        reason
    };
    Err(format!("{context}: {reason}"))
}

/// Clones or updates `url` and returns the manifest of the selected commit's
/// worktree.
fn git_checkout(git_dir: &Path, url: &str, selector: &GitSelector) -> Result<PathBuf, String> {
    let shown = display_git_url(url);
    let cache = git_dir.join(crate::mangling::signature_hash(url));
    let repository = cache.join("repo.git");
    let create = |dir: &Path| {
        fs::create_dir_all(dir).map_err(|error| {
            format!("failed to create Silver Git cache at `{}`: {error}", dir.display())
        })
    };
    // A directory left by an interrupted clone or checkout is replaced.
    let discard = |dir: &Path| {
        if !dir.exists() {
            return Ok(());
        }
        fs::remove_dir_all(dir).map_err(|error| {
            format!("failed to replace incomplete Git cache `{}`: {error}", dir.display())
        })
    };
    let git = || {
        let mut command = Command::new("git");
        command.arg("--git-dir").arg(&repository);
        command
    };

    create(&cache)?;
    if repository.join("HEAD").is_file() {
        run_git(
            git().args(["fetch", "--prune", "--tags", url, "+refs/heads/*:refs/heads/*"]),
            &format!("update Git dependency `{shown}`"),
        )?;
    } else {
        discard(&repository)?;
        run_git(
            Command::new("git").args(["clone", "--bare", url]).arg(&repository),
            &format!("clone Git dependency `{shown}`"),
        )?;
    }

    let (revision, description) = match selector {
        GitSelector::Branch(branch) => {
            (format!("refs/heads/{branch}"), format!("branch: {branch}"))
        }
        GitSelector::Tag(tag) => (format!("refs/tags/{tag}"), format!("tag: {tag}")),
        GitSelector::Rev(rev) => (rev.clone(), format!("revision: {rev}")),
        GitSelector::Default => {
            let remote_head = run_git(
                Command::new("git").args(["ls-remote", "--symref", url, "HEAD"]),
                "discover Git default branch",
            );
            let branch = remote_head.ok().and_then(|output| {
                let line = output.lines().find_map(|line| line.strip_prefix("ref: refs/heads/"))?;
                line.split_once('\t').map(|(branch, _)| format!("refs/heads/{branch}"))
            });
            (branch.unwrap_or_else(|| "HEAD".to_string()), "default branch".to_string())
        }
    };
    let commit = run_git(
        git().args(["rev-parse", "--verify", &format!("{revision}^{{commit}}")]),
        &format!("resolve Git {description}"),
    )
    .map_err(|error| {
        format!("failed to resolve Git dependency `{shown}` ({description})\n  reason: {error}")
    })?;
    let commit = commit.trim();

    let tree = cache.join("trees").join(commit);
    let manifest = tree.join(MANIFEST_FILE);
    if !manifest.is_file() {
        discard(&tree)?;
        create(&cache.join("trees"))?;
        run_git(
            git().args(["worktree", "add", "--detach"]).arg(&tree).arg(commit),
            &format!("materialize Git dependency `{shown}` at {commit}"),
        )?;
    }
    if !manifest.is_file() {
        return Err(format!(
            "failed to resolve Git dependency `{shown}`: selected revision `{commit}` does not contain `{MANIFEST_FILE}`"
        ));
    }
    Ok(manifest)
}

fn canonical_git_url(url: &str) -> String {
    url.trim().trim_end_matches('/').to_string()
}

fn display_git_url(url: &str) -> String {
    if let Some((prefix, rest)) = url.split_once("://")
        && let Some((_, host)) = rest.split_once('@')
    {
        return format!("{prefix}://***@{host}");
    }
    url.to_string()
}
