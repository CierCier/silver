use std::collections::BTreeMap;
use std::fmt;
use std::fs;
use std::path::{Path, PathBuf};

use serde::{Deserialize, Deserializer};

#[derive(Debug, Clone, PartialEq, Eq, Deserialize)]
#[serde(untagged)]
pub enum PkgConfigList {
    Single(String),
    Multiple(Vec<String>),
}

pub type StringList = PkgConfigList;

impl PkgConfigList {
    pub fn into_vec(self) -> Vec<String> {
        match self {
            Self::Single(s) => vec![s],
            Self::Multiple(v) => v,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SourcemapConfig {
    pub name: String,
    pub standard: CStandard,
    pub includes: Vec<PathBuf>,
    pub include_paths: Vec<PathBuf>,
    pub lib_paths: Vec<PathBuf>,
    pub defines: Vec<String>,
    pub libs: Vec<String>,
    pub pkg_config: Vec<String>,
    pub llvm_config: Vec<String>,
    pub llvm_config_version: Option<u32>,
    pub prefix_strip: Vec<String>,
    pub allow: Vec<String>,
    pub deny: Vec<String>,
    pub export_types: bool,
    pub export_opaque_types: bool,
    pub opaque_types: Vec<String>,
    targets: BTreeMap<String, TargetConfig>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LoadedConfig {
    pub path: PathBuf,
    pub config: SourcemapConfig,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CStandard {
    C99,
    C11,
}

impl CStandard {
    fn parse(value: &str) -> Result<Self, ConfigError> {
        match value {
            "c99" => Ok(Self::C99),
            "c11" => Ok(Self::C11),
            other => Err(ConfigError::InvalidField {
                field: "standard",
                message: format!("unsupported C standard `{other}`; expected `c99` or `c11`"),
            }),
        }
    }
}
impl<'de> Deserialize<'de> for CStandard {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let value = String::deserialize(deserializer)?;
        Self::parse(&value).map_err(|error| serde::de::Error::custom(error.to_string()))
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize)]
struct TargetConfig {
    standard: Option<CStandard>,
    includes: Option<Vec<PathBuf>>,
    include_paths: Option<Vec<PathBuf>>,
    lib_paths: Option<Vec<PathBuf>>,
    defines: Option<Vec<String>>,
    libs: Option<Vec<String>>,
    pkg_config: Option<PkgConfigList>,
    llvm_config: Option<PkgConfigList>,
    llvm_config_version: Option<u32>,
    prefix_strip: Option<PkgConfigList>,
    allow: Option<PkgConfigList>,
    deny: Option<PkgConfigList>,
    export_opaque_types: Option<bool>,
    export_types: Option<bool>,
}

#[derive(Debug, Deserialize)]
struct RawConfig {
    name: Option<String>,
    standard: Option<String>,
    includes: Option<Vec<PathBuf>>,
    #[serde(default)]
    include_paths: Vec<PathBuf>,
    #[serde(default)]
    lib_paths: Vec<PathBuf>,
    #[serde(default)]
    defines: Vec<String>,
    #[serde(default)]
    libs: Vec<String>,
    #[serde(default)]
    pkg_config: Option<PkgConfigList>,
    #[serde(default)]
    llvm_config: Option<PkgConfigList>,
    #[serde(default)]
    llvm_config_version: Option<u32>,
    #[serde(default)]
    prefix_strip: Option<PkgConfigList>,
    #[serde(default)]
    allow: Option<PkgConfigList>,
    #[serde(default)]
    deny: Option<PkgConfigList>,
    #[serde(default)]
    export_opaque_types: bool,
    #[serde(default)]
    opaque_types: Vec<String>,
    #[serde(default = "default_export_types")]
    export_types: bool,
    #[serde(flatten)]
    targets: BTreeMap<String, TargetConfig>,
}

fn default_export_types() -> bool {
    true
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ResolvedConfig {
    pub name: String,
    pub standard: CStandard,
    pub includes: Vec<PathBuf>,
    pub include_paths: Vec<PathBuf>,
    pub export_opaque_types: bool,
    pub opaque_types: Vec<String>,
    pub lib_paths: Vec<PathBuf>,
    pub defines: Vec<String>,
    pub libs: Vec<String>,
    pub prefix_strip: Vec<String>,
    pub allow: Vec<String>,
    pub deny: Vec<String>,
    pub export_types: bool,
    pub target: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TargetResolution {
    pub config: ResolvedConfig,
    pub warnings: Vec<String>,
}

#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct PkgConfigResolution {
    pub include_paths: Vec<PathBuf>,
    pub lib_paths: Vec<PathBuf>,
    pub defines: Vec<String>,
    pub libs: Vec<String>,
}

fn extend_unique<T: PartialEq>(values: &mut Vec<T>, additions: impl IntoIterator<Item = T>) {
    for value in additions {
        if !values.contains(&value) {
            values.push(value);
        }
    }
}

fn merge_resolution(into: &mut PkgConfigResolution, addition: PkgConfigResolution) {
    extend_unique(&mut into.include_paths, addition.include_paths);
    extend_unique(&mut into.lib_paths, addition.lib_paths);
    extend_unique(&mut into.defines, addition.defines);
    extend_unique(&mut into.libs, addition.libs);
}

/// `token` without `flag`, unless nothing follows the flag.
fn value_of<'a>(token: &'a str, flag: &str) -> Option<&'a str> {
    token.strip_prefix(flag).filter(|value| !value.is_empty())
}

pub fn query_pkg_config(packages: &[String]) -> Result<PkgConfigResolution, ConfigError> {
    if packages.is_empty() {
        return Ok(PkgConfigResolution::default());
    }
    let failed = |message: String| ConfigError::PkgConfig {
        packages: packages.to_vec(),
        message,
    };
    let run = |mode: &str| {
        let output = std::process::Command::new("pkg-config")
            .arg(mode)
            .args(packages)
            .output()
            .map_err(|err| failed(format!("failed to execute pkg-config: {err}")))?;
        if !output.status.success() {
            return Err(failed(String::from_utf8_lossy(&output.stderr).trim().to_string()));
        }
        Ok(String::from_utf8_lossy(&output.stdout).into_owned())
    };

    let mut resolution = PkgConfigResolution::default();
    for token in run("--cflags")?.split_whitespace() {
        if let Some(path) = value_of(token, "-I") {
            extend_unique(&mut resolution.include_paths, [PathBuf::from(path)]);
        } else if let Some(define) = value_of(token, "-D") {
            extend_unique(&mut resolution.defines, [define.to_string()]);
        }
    }
    for token in run("--libs")?.split_whitespace() {
        if let Some(path) = value_of(token, "-L") {
            extend_unique(&mut resolution.lib_paths, [PathBuf::from(path)]);
        } else if let Some(lib) = value_of(token, "-l") {
            extend_unique(&mut resolution.libs, [lib.to_string()]);
        } else if let Some((path, lib)) = parse_library_path(token) {
            extend_unique(&mut resolution.lib_paths, [path]);
            extend_unique(&mut resolution.libs, [lib]);
        }
    }

    Ok(resolution)
}

/// Resolve LLVM's headers and libraries through the installation's own
/// versioned `llvm-config` tool rather than guessing package or library names.
pub fn query_llvm_config(
    commands: &[String],
    expected_major: Option<u32>,
) -> Result<PkgConfigResolution, ConfigError> {
    if commands.is_empty() {
        return Ok(PkgConfigResolution::default());
    }

    let mut candidates = Vec::new();
    if let Ok(command) = std::env::var("LLVM_CONFIG")
        && !command.trim().is_empty()
    {
        candidates.push(command);
    }
    for command in commands {
        if !candidates.iter().any(|candidate| candidate == command) {
            candidates.push(command.clone());
        }
    }

    let mut failures = Vec::new();
    for command in &candidates {
        let version = match run_llvm_config(command, &["--version"]) {
            Ok(version) => version,
            Err(error) => {
                failures.push(format!("{command}: {error}"));
                continue;
            }
        };
        let major = parse_llvm_major(&version);
        if let Some(expected) = expected_major
            && major != Some(expected)
        {
            failures.push(format!(
                "{command}: found LLVM {}, expected major {expected}",
                version.trim()
            ));
            continue;
        }

        let result = (|| {
            let mut resolution = PkgConfigResolution::default();
            let include_dir = run_llvm_config(command, &["--includedir"])?;
            if !include_dir.is_empty() {
                extend_unique(&mut resolution.include_paths, [PathBuf::from(include_dir)]);
            }
            let prefix = run_llvm_config(command, &["--prefix"])?;
            extend_unique(&mut resolution.include_paths, clang_resource_include(Path::new(&prefix), major));
            let lib_dir = run_llvm_config(command, &["--libdir"])?;
            if !lib_dir.is_empty() {
                extend_unique(&mut resolution.lib_paths, [PathBuf::from(lib_dir)]);
            }
            let cflags = run_llvm_config(command, &["--cflags"])?;
            parse_llvm_flags(&cflags, &mut resolution, true, false);
            for mode in ["--ldflags", "--libs", "--system-libs"] {
                parse_llvm_flags(&run_llvm_config(command, &[mode])?, &mut resolution, false, true);
            }
            Ok::<_, String>(resolution)
        })();

        match result {
            Ok(resolution) => return Ok(resolution),
            Err(error) => failures.push(format!("{command}: {error}")),
        }
    }

    Err(ConfigError::LlvmConfig {
        commands: candidates,
        expected_major,
        message: failures.join("; "),
    })
}

fn run_llvm_config(command: &str, args: &[&str]) -> Result<String, String> {
    let output = std::process::Command::new(command)
        .args(args)
        .output()
        .map_err(|error| format!("failed to execute: {error}"))?;
    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        return Err(if stderr.trim().is_empty() {
            format!("exited with status {}", output.status)
        } else {
            stderr.trim().to_string()
        });
    }
    Ok(String::from_utf8_lossy(&output.stdout).trim().to_string())
}

fn parse_llvm_major(version: &str) -> Option<u32> {
    version
        .split(|character: char| !character.is_ascii_digit())
        .find(|part| !part.is_empty())
        .and_then(|part| part.parse().ok())
}

fn clang_resource_include(prefix: &Path, major: Option<u32>) -> Option<PathBuf> {
    let path = prefix
        .join("lib")
        .join("clang")
        .join(major?.to_string())
        .join("include");
    path.is_dir().then_some(path)
}

fn parse_llvm_flags(
    output: &str,
    resolution: &mut PkgConfigResolution,
    include_flags: bool,
    library_flags: bool,
) {
    let mut tokens = output.split_whitespace();
    while let Some(token) = tokens.next() {
        if include_flags {
            if token == "-I" || token == "-isystem" {
                extend_unique(&mut resolution.include_paths, tokens.next().map(PathBuf::from));
                continue;
            } else if let Some(path) = value_of(token, "-I") {
                extend_unique(&mut resolution.include_paths, [PathBuf::from(path)]);
            } else if let Some(define) = value_of(token, "-D") {
                extend_unique(&mut resolution.defines, [define.to_string()]);
            }
        }
        if !library_flags {
            continue;
        }
        if token == "-L" {
            extend_unique(&mut resolution.lib_paths, tokens.next().map(PathBuf::from));
            continue;
        }
        let separate = token == "-l";
        let library = if separate {
            let Some(value) = tokens.next() else { continue };
            value
        } else if let Some(path) = value_of(token, "-L") {
            extend_unique(&mut resolution.lib_paths, [PathBuf::from(path)]);
            continue;
        } else if let Some(lib) = value_of(token, "-l") {
            extend_unique(&mut resolution.libs, [lib.to_string()]);
            continue;
        } else {
            token
        };
        if let Some((path, lib)) = parse_library_path(library) {
            extend_unique(&mut resolution.lib_paths, [path]);
            extend_unique(&mut resolution.libs, [lib]);
        } else if separate {
            extend_unique(&mut resolution.libs, [library.to_string()]);
        }
    }
}

fn parse_library_path(token: &str) -> Option<(PathBuf, String)> {
    let path = Path::new(token);
    if !path.is_absolute() {
        return None;
    }
    let filename = path.file_name()?.to_str()?;
    let filename = filename.strip_prefix("lib")?;
    let library = filename
        .strip_suffix(".a")
        .or_else(|| filename.split_once(".so").map(|(name, _)| name))
        .or_else(|| filename.strip_suffix(".dylib"))?;
    if library.is_empty() {
        return None;
    }
    Some((
        path.parent()?.to_path_buf(),
        path.to_string_lossy().into_owned(),
    ))
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ConfigError {
    Io {
        path: PathBuf,
        message: String,
    },
    Parse(String),
    MissingField(&'static str),
    InvalidField {
        field: &'static str,
        message: String,
    },
    PkgConfig {
        packages: Vec<String>,
        message: String,
    },
    LlvmConfig {
        commands: Vec<String>,
        expected_major: Option<u32>,
        message: String,
    },
}

impl SourcemapConfig {
    pub fn load(path: impl AsRef<Path>) -> Result<LoadedConfig, ConfigError> {
        let path = path.as_ref().to_path_buf();
        let source = fs::read_to_string(&path).map_err(|error| ConfigError::Io {
            path: path.clone(),
            message: error.to_string(),
        })?;
        let config = Self::parse(&source)?;
        Ok(LoadedConfig { path, config })
    }

    pub fn parse(source: &str) -> Result<Self, ConfigError> {
        let raw: RawConfig =
            toml::from_str(source).map_err(|error| ConfigError::Parse(error.to_string()))?;
        let name = raw.name.ok_or(ConfigError::MissingField("name"))?;
        validate_name(&name)?;
        let includes = raw.includes.ok_or(ConfigError::MissingField("includes"))?;
        if includes.is_empty() {
            return Err(ConfigError::InvalidField {
                field: "includes",
                message: "at least one header is required".to_string(),
            });
        }
        let standard = CStandard::parse(raw.standard.as_deref().unwrap_or("c11"))?;
        let list = |list: Option<PkgConfigList>| list.map(PkgConfigList::into_vec).unwrap_or_default();
        Ok(Self {
            name,
            standard,
            includes,
            include_paths: raw.include_paths,
            lib_paths: raw.lib_paths,
            defines: raw.defines,
            libs: raw.libs,
            pkg_config: list(raw.pkg_config),
            llvm_config: list(raw.llvm_config),
            llvm_config_version: raw.llvm_config_version,
            prefix_strip: list(raw.prefix_strip),
            allow: list(raw.allow),
            deny: list(raw.deny),
            export_types: raw.export_types,
            export_opaque_types: raw.export_opaque_types,
            opaque_types: raw.opaque_types,
            targets: raw.targets,
        })
    }

    pub fn resolve_target(&self, target: Option<&str>) -> Result<TargetResolution, ConfigError> {
        let mut warnings = Vec::new();
        let defaults = TargetConfig::default();
        let overrides = match target.map(|name| (name, self.targets.get(name))) {
            Some((_, Some(overrides))) => overrides,
            Some((name, None)) => {
                warnings.push(format!("target `{name}` has no configuration; using top-level values"));
                &defaults
            }
            None => &defaults,
        };
        // A target's value replaces the top-level one.
        let strings = |list: &Option<PkgConfigList>, top: &Vec<String>| {
            list.clone().map_or_else(|| top.clone(), PkgConfigList::into_vec)
        };
        let mut tools = query_pkg_config(&strings(&overrides.pkg_config, &self.pkg_config))?;
        let llvm_version = overrides.llvm_config_version.or(self.llvm_config_version);
        let llvm_commands = strings(&overrides.llvm_config, &self.llvm_config);
        merge_resolution(&mut tools, query_llvm_config(&llvm_commands, llvm_version)?);

        let mut config = ResolvedConfig {
            name: self.name.clone(),
            standard: overrides.standard.unwrap_or(self.standard),
            includes: overrides.includes.clone().unwrap_or_else(|| self.includes.clone()),
            include_paths: overrides.include_paths.clone().unwrap_or_else(|| self.include_paths.clone()),
            lib_paths: overrides.lib_paths.clone().unwrap_or_else(|| self.lib_paths.clone()),
            defines: overrides.defines.clone().unwrap_or_else(|| self.defines.clone()),
            libs: overrides.libs.clone().unwrap_or_else(|| self.libs.clone()),
            prefix_strip: strings(&overrides.prefix_strip, &self.prefix_strip),
            allow: strings(&overrides.allow, &self.allow),
            deny: strings(&overrides.deny, &self.deny),
            export_types: overrides.export_types.unwrap_or(self.export_types),
            export_opaque_types: overrides.export_opaque_types.unwrap_or(self.export_opaque_types),
            opaque_types: self.opaque_types.clone(),
            target: target.map(str::to_string),
        };
        extend_unique(&mut config.include_paths, tools.include_paths);
        extend_unique(&mut config.lib_paths, tools.lib_paths);
        extend_unique(&mut config.defines, tools.defines);
        extend_unique(&mut config.libs, tools.libs);
        Ok(TargetResolution { config, warnings })
    }
}

impl ResolvedConfig {
    pub fn append_cli(
        &mut self,
        include_paths: impl IntoIterator<Item = PathBuf>,
        lib_paths: impl IntoIterator<Item = PathBuf>,
        defines: impl IntoIterator<Item = String>,
    ) {
        self.include_paths.extend(include_paths);
        self.lib_paths.extend(lib_paths);
        self.defines.extend(defines);
    }

    pub fn resolve_path(&self, base_dir: &Path, path: &Path) -> PathBuf {
        if path.is_absolute() {
            path.to_path_buf()
        } else {
            base_dir.join(path)
        }
    }
}

fn validate_name(name: &str) -> Result<(), ConfigError> {
    if name.is_empty() || name == "." || name == ".." || name.contains('/') || name.contains('\\') {
        return Err(ConfigError::InvalidField {
            field: "name",
            message: "must be a single module name without path separators".to_string(),
        });
    }
    Ok(())
}

impl fmt::Display for ConfigError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io { path, message } => {
                write!(formatter, "failed to read {}: {message}", path.display())
            }
            Self::Parse(message) => write!(formatter, "invalid sourcemap.toml: {message}"),
            Self::MissingField(field) => write!(formatter, "missing required field `{field}`"),
            Self::InvalidField { field, message } => {
                write!(formatter, "invalid `{field}`: {message}")
            }
            Self::PkgConfig { packages, message } => {
                write!(
                    formatter,
                    "pkg-config failed for `{}`: {message}",
                    packages.join(", ")
                )
            }
            Self::LlvmConfig {
                commands,
                expected_major,
                message,
            } => {
                let expected = expected_major
                    .map(|major| format!(" (expected LLVM major {major})"))
                    .unwrap_or_default();
                write!(
                    formatter,
                    "llvm-config{} failed for `{}`: {message}",
                    expected,
                    commands.join(", ")
                )
            }
        }
    }
}

impl std::error::Error for ConfigError {}
