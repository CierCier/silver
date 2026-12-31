//! What one invocation compiles: the command line resolved against the
//! package manifest and the host.

use std::io::IsTerminal;
use std::path::{Path, PathBuf};

use super::cli::{Cli, EmitKind};
use crate::cache_store::{CacheFingerprint, CacheKey, CacheKeyBuilder, compiler_identity};
use crate::codegen::llvm_ir::SanitizeConfig;
use crate::module_loader::ModuleLoader;
use crate::package::{self, MANIFEST_FILE, PackageGraph, TargetKind, TargetSelection};
use crate::semantic::linter::WarningConfig;
use crate::target::TargetSpec;

#[derive(Debug, Clone)]
pub(crate) struct CompilePlan {
    /// The options the plan takes over unchanged.
    pub(crate) cli: Cli,
    pub(crate) emit: EmitKind,
    pub(crate) inputs: Vec<PathBuf>,
    pub(crate) output: PathBuf,
    pub(crate) package_root: PathBuf,
    pub(crate) package_roots: Vec<PathBuf>,
    pub(crate) package_imports: Vec<package::DependencyImport>,
    pub(crate) package_target: Option<(TargetKind, String)>,
    pub(crate) target: TargetSpec,
    pub(crate) debug_info: bool,
    pub(crate) sanitize: SanitizeConfig,
    pub(crate) cfg_flags: Vec<String>,
    pub(crate) progress: bool,
    pub(crate) warning_config: WarningConfig,
    pub(crate) tree_shake: bool,
}

impl CompilePlan {
    pub(super) fn new(mut cli: Cli) -> Result<Self, String> {
        let emit = emit_kind(&cli)?;
        let current_dir = std::env::current_dir()
            .map_err(|error| format!("failed to determine current working directory: {error}"))?;
        let mut inputs = std::mem::take(&mut cli.inputs);
        // `--manifest silver.toml` is the positional form.
        inputs.extend(cli.manifest.take());
        let mut package_root = cli.root.clone().unwrap_or_else(|| current_dir.clone());
        let mut package_roots = Vec::new();
        let mut package_imports = Vec::new();
        let mut package_target = None;
        let mut package_sanitize = None;

        let selector = cli.bin.as_deref().or(cli.lib.as_deref()).filter(|name| !name.is_empty());
        let (mut manifest, mut selected_name) = (None, selector.map(str::to_string));
        if !matches!(emit, EmitKind::Tokens | EmitKind::Ast) && !cli.clean {
            manifest = package_manifest(&inputs, &current_dir, cli.root.as_deref());
            if manifest.is_none() && inputs.is_empty() {
                // `--bin path/to/package` names the package, not a target.
                manifest = selector.map(Path::new).and_then(|path| {
                    if path.is_dir() { manifest_in(path) } else { manifest_file(path) }
                });
                selected_name = selected_name.filter(|_| manifest.is_none());
            }
        }
        if let Some(manifest) = manifest {
            let graph = PackageGraph::resolve(&manifest, cli.cache_dir.as_deref())?;
            let kind = if cli.bin.is_some() {
                Some(TargetKind::Bin)
            } else {
                cli.lib.as_ref().map(|_| TargetKind::Lib)
            };
            let target = graph.select_target(&TargetSelection { kind, name: selected_name })?;
            package_root = graph
                .package(target.package)
                .and_then(|package| package.manifest_path.parent())
                .ok_or("resolved package graph has no selected target package")?
                .to_path_buf();
            package_roots = graph.package_roots();
            package_imports = graph.dependency_imports()?;
            package_target = Some((target.kind, target.name.clone()));
            package_sanitize = target.sanitize.clone();
            // `--root` stays a search path when it names another directory.
            if let Some(root) = &cli.root
                && *root != package_root
                && !cli.include_dirs.contains(root)
            {
                cli.include_dirs.push(root.clone());
            }
            inputs = vec![target.entry];
        } else if cli.bin.is_some() || cli.lib.is_some() {
            return Err("--bin and --lib require a package directory or manifest input".to_string());
        }

        if inputs.is_empty() && !cli.clean && !cli.cache_info && cli.cache_prune.is_none() {
            return Err(
                "at least one input file is required (except for --clean or cache commands)"
                    .to_string(),
            );
        }
        if inputs.len() > 1 && !matches!(emit, EmitKind::Exe | EmitKind::Tokens | EmitKind::Ast) {
            return Err(if cli.output.is_some() {
                "multiple input files with a single -o is not supported yet; omit -o or compile inputs individually"
            } else {
                "multiple input files are only supported for linking (no -c/-S/--emit-llvm)"
            }
            .to_string());
        }
        let is_text = matches!(emit, EmitKind::LlvmIr | EmitKind::Tokens | EmitKind::Ast);
        if cli.output.as_deref() == Some(Path::new("-")) && !is_text {
            return Err(
                "`-o -` (stdout) is only supported for text emissions (--emit-llvm, --emit=tokens, --emit=ast)"
                    .to_string(),
            );
        }

        let target = TargetSpec::resolve(cli.target.as_deref());
        let output = cli.output.clone().unwrap_or_else(|| {
            default_output(&cli, &target, emit, &inputs, package_target.as_ref())
        });
        let sanitize = resolve_sanitizers(
            package_sanitize.as_deref(),
            &cli,
            &target,
            emit != EmitKind::Check,
        )?;
        let is_debug =
            !matches!(cli.opt_level.as_deref(), Some("1" | "2" | "3" | "s" | "z" | "fast"));
        let is_terminal = std::io::stderr().is_terminal() || std::io::stdout().is_terminal();
        Ok(CompilePlan {
            // A wasm runtime unwinds through the module's `name` section, and
            // the backtrace post-pass reads ELF, so only `-g` adds DWARF there.
            debug_info: !cli.no_debug_info
                && (cli.debug_info || sanitize.any() || (is_debug && !target.is_wasm())),
            cfg_flags: cfg_flags(&cli.cfg_flags, sanitize),
            progress: !cli.no_progress
                && (cli.progress || (is_terminal && !cli.verbose && !cli.dry_run)),
            warning_config: WarningConfig::from_flags(&cli.warnings),
            tree_shake: !cli.no_tree_shake
                && (cli.tree_shake || matches!(emit, EmitKind::Exe | EmitKind::Obj)),
            cli,
            emit,
            inputs,
            output,
            package_root,
            package_roots,
            package_imports,
            package_target,
            target,
            sanitize,
        })
    }

    /// The one-line summary that `--dry-run` prints.
    pub(super) fn describe(&self) -> String {
        let mut line = format!(
            "agc emit={:?} output={} root={}",
            self.emit,
            self.output.display(),
            self.package_root.display()
        );
        let mut add = |name: &str, value: String| line.push_str(&format!(" {name}={value}"));
        if let Some((kind, name)) = &self.package_target {
            add("package_target", format!("{kind:?}:{name}"));
        }
        let sysroot = self.cli.sysroot.as_ref().map(|dir| dir.display().to_string());
        for (name, value) in
            [("target", &self.cli.target), ("sysroot", &sysroot), ("opt", &self.cli.opt_level)]
        {
            if let Some(value) = value {
                add(name, value.clone());
            }
        }
        for (name, is_set) in [
            ("debug", self.debug_info),
            ("leak_check", self.cli.leak_check),
            ("sanitize_address", self.sanitize.address),
            ("sanitize_leak", self.sanitize.leak),
            ("shared", self.cli.shared),
        ] {
            if is_set {
                add(name, "true".to_string());
            }
        }
        for (name, count) in [
            ("I", self.cli.include_dirs.len()),
            ("D", self.cli.defines.len()),
            ("L", self.cli.lib_dirs.len()),
            ("l", self.cli.libs.len()),
        ] {
            if count > 0 {
                add(name, count.to_string());
            }
        }
        line
    }

    /// The settings every unit of the build compiles with.
    pub(crate) fn fingerprint(&self) -> CacheFingerprint {
        CacheFingerprint {
            target: self.target.clone(),
            opt_level: self.cli.opt_level.clone(),
            debug_info: self.debug_info,
            leak_check: self.cli.leak_check,
            sanitize: self.sanitize,
            cfg_flags: self.cfg_flags.clone(),
            emit: self.emit.name(),
            tree_shake: self.tree_shake,
            test_harness: self.cli.test_harness,
        }
    }

    /// Key of the whole-build manifest: everything outside the recorded input
    /// facts that changes what the frontend, codegen and linker produce.
    /// `None` when the build has no cache or the compiler binary has no
    /// identity.
    pub(super) fn manifest_key(&self, loader: &ModuleLoader) -> Option<CacheKey> {
        loader.cache_store.as_ref()?;
        let mut key = CacheKeyBuilder::new("build-manifest");
        key.add_field("compiler_version", compiler_identity()?);
        loader.build.add_to(&mut key);
        self.add_root_fields(&mut key);
        // Import resolution searches the working directory and the search
        // dirs, which also reflect SILVER_SYSROOT, XDG_DATA_HOME and HOME.
        key.add_paths("cwd", loader.cwd.as_slice());
        key.add_paths("search_dirs", &loader.search_dirs);
        Some(key.finish())
    }

    /// Hashes what the plan adds to its [`CacheFingerprint`]: the inputs, the
    /// package and the link. Each field is named, so a new option fails to
    /// compile until it is hashed here or said not to change the output.
    fn add_root_fields(&self, key: &mut CacheKeyBuilder) {
        let Self {
            cli,
            emit: _,
            inputs,
            output: _,
            package_root,
            package_roots,
            package_imports,
            package_target,
            target: _,
            debug_info: _,
            sanitize: _,
            cfg_flags: _,
            progress: _,
            warning_config,
            tree_shake: _,
        } = self;
        key.add_paths("inputs", inputs);
        key.add_paths("package_root", std::slice::from_ref(package_root));
        key.add_paths("package_roots", package_roots);
        key.add_field("package_imports", &package_imports.len().to_string());
        for import in package_imports {
            let package::DependencyImport { name, owner_root, source } = import;
            key.add_field("package_import", name);
            key.add_paths("package_import_paths", &[owner_root.clone(), source.clone()]);
        }
        if let Some((kind, name)) = package_target {
            key.add_field("package_target", &format!("{kind:?}:{name}"));
        }
        let WarningConfig {
            unused_variables,
            unused_parameters,
            unreachable_code,
            unsafe_operations,
            warnings_as_errors,
        } = *warning_config;
        for (name, value) in [
            ("unused_variables", unused_variables),
            ("unused_parameters", unused_parameters),
            ("unreachable_code", unreachable_code),
            ("unsafe_operations", unsafe_operations),
            ("warnings_as_errors", warnings_as_errors),
        ] {
            key.add_bool(name, value);
        }
        let Cli {
            // Taken into the plan, or the fingerprint.
            inputs: _,
            manifest: _,
            compile_only: _,
            emit_asm: _,
            emit_llvm: _,
            emit: _,
            check_only: _,
            opt_level: _,
            debug_info: _,
            no_debug_info: _,
            target: _,
            leak_check: _,
            sanitize_flags: _,
            no_sanitize_flags: _,
            sanitize_ops: _,
            cfg_flags: _,
            tree_shake: _,
            no_tree_shake: _,
            test_harness: _,
            warnings: _,
            // What decides where imports and libraries are found.
            include_dirs,
            root,
            bin,
            lib,
            sysroot,
            lib_dirs,
            libs,
            defines,
            no_std,
            static_runtime,
            static_link,
            shared,
            // Output paths, the UI and the cache do not change the objects.
            output: _,
            init: _,
            init_name: _,
            verbose: _,
            dry_run: _,
            profile: _,
            cache_dir: _,
            no_cache: _,
            clean: _,
            cache_info: _,
            cache_prune: _,
            jobs: _,
            run_mode: _,
            run_args: _,
            show_graph: _,
            progress: _,
            no_progress: _,
            test_mode: _,
            nocapture: _,
        } = cli;
        key.add_paths("include_dirs", include_dirs);
        key.add_paths("root", root.as_slice());
        key.add_paths("sysroot", sysroot.as_slice());
        key.add_paths("lib_dirs", lib_dirs);
        key.add_list("bin", bin.as_slice());
        key.add_list("lib", lib.as_slice());
        key.add_list("libs", libs);
        key.add_list("defines", defines);
        for (name, value) in [
            ("no_std", *no_std),
            ("static_runtime", *static_runtime),
            ("static_link", *static_link),
            ("shared", *shared),
        ] {
            key.add_bool(name, value);
        }
    }
}

fn emit_kind(cli: &Cli) -> Result<EmitKind, String> {
    let mut shorthands = Vec::new();
    for (is_set, emit) in [
        (cli.emit_llvm, EmitKind::LlvmIr),
        (cli.emit_asm, EmitKind::Asm),
        (cli.compile_only, EmitKind::Obj),
    ] {
        shorthands.extend(is_set.then_some(emit));
    }
    if cli.lib.is_some() {
        if cli.run_mode {
            return Err(
                "`run --lib` is invalid: library targets are emitted as modules and cannot be executed".to_string()
            );
        }
        if cli.emit.is_some_and(|emit| !matches!(emit, EmitKind::Check | EmitKind::Module)) {
            return Err(
                "`--lib` requires `--emit=module` (or `check`) rather than an executable/object emit".to_string()
            );
        }
        if cli.emit.is_none() && !shorthands.is_empty() {
            return Err(
                "`--lib` requires module output; use `--emit=module` or `--emit=check`".to_string()
            );
        }
        return Ok(if cli.check_only {
            EmitKind::Check
        } else {
            cli.emit.unwrap_or(EmitKind::Module)
        });
    }
    if cli.check_only {
        return Ok(EmitKind::Check);
    }
    match (cli.emit, shorthands.as_slice()) {
        (Some(emit), _) => Ok(emit),
        (None, []) => Ok(EmitKind::Exe),
        (None, [emit]) => Ok(*emit),
        _ => {
            Err("conflicting flags: choose only one of --emit-llvm, -S, or -c (or use --emit=...)"
                .to_string())
        }
    }
}

fn manifest_file(path: &Path) -> Option<PathBuf> {
    package::is_manifest_candidate(path).then(|| path.to_path_buf())
}

fn manifest_in(dir: &Path) -> Option<PathBuf> {
    Some(dir.join(MANIFEST_FILE)).filter(|manifest| manifest.is_file())
}

/// The manifest of the package to build: the input, or without one the
/// package in the working directory or under `--root`.
fn package_manifest(
    inputs: &[PathBuf],
    current_dir: &Path,
    root: Option<&Path>,
) -> Option<PathBuf> {
    match inputs {
        [] => manifest_in(current_dir).or_else(|| manifest_in(root?)),
        [input] if input.is_dir() => manifest_in(input),
        [input] => manifest_file(input),
        _ => None,
    }
}

fn default_output(
    cli: &Cli,
    target: &TargetSpec,
    emit: EmitKind,
    inputs: &[PathBuf],
    package: Option<&(TargetKind, String)>,
) -> PathBuf {
    if cli.run_mode {
        // CreateProcess only finds the image when the path ends in .exe.
        let extension = if target.is_windows() { ".exe" } else { "" };
        return std::env::temp_dir().join(format!("agc_run_{}{extension}", super::unique_suffix()));
    }
    let named = |extension: &str| {
        let stem = inputs.first().map(|input| input.file_stem().and_then(|stem| stem.to_str()));
        PathBuf::from(format!("{}.{extension}", stem.flatten().unwrap_or("out")))
    };
    match (emit, package) {
        (EmitKind::Exe, _) => {
            let extension = target.executable_suffix();
            match package {
                Some((_, name)) => format!("{name}{extension}").into(),
                None if extension.is_empty() => "a.out".into(),
                None => format!("a{extension}").into(),
            }
        }
        (EmitKind::Module, Some((TargetKind::Lib, name))) => format!("{name}.agm").into(),
        (EmitKind::Check, _) => PathBuf::new(),
        (EmitKind::Obj, _) => named(target.object_extension()),
        (EmitKind::Asm, _) => named(target.assembly_extension()),
        (EmitKind::LlvmIr, _) => named("ll"),
        (EmitKind::Tokens, _) => named("tokens"),
        (EmitKind::Ast, _) => named("ast"),
        (EmitKind::Module, _) => named("agm"),
    }
}

/// The user's `--cfg` flags and the sanitizer keys. Those follow from
/// `-fsanitize` alone, so `@cfg(sanitize.*)` and codegen never disagree.
fn cfg_flags(flags: &[String], sanitize: SanitizeConfig) -> Vec<String> {
    let is_reserved = |entry: &&str| {
        matches!(entry.split('=').next().unwrap_or("").trim(), "sanitize.address" | "sanitize.leak")
    };
    let mut kept: Vec<String> = flags
        .iter()
        .map(|flag| flag.split(',').filter(|entry| !is_reserved(entry)).collect::<Vec<_>>())
        .filter(|entries| !entries.is_empty())
        .map(|entries| entries.join(","))
        .collect();
    kept.extend(sanitize.address.then(|| "sanitize.address".to_string()));
    kept.extend(sanitize.leak.then(|| "sanitize.leak".to_string()));
    kept
}

/// The sanitizers the manifest default and then each flag, in order, leave
/// on. AddressSanitizer brings leak detection unless a flag turned it off.
fn resolve_sanitizers(
    manifest: Option<&str>,
    cli: &Cli,
    target: &TargetSpec,
    builds: bool,
) -> Result<SanitizeConfig, String> {
    let (mut address, mut leak, mut leak_disabled) = (false, false, false);
    let default = manifest.filter(|list| !list.is_empty()).map(|list| (true, list));
    for (enable, list) in default
        .into_iter()
        .chain(cli.sanitize_ops.iter().map(|(enable, list)| (*enable, list.as_str())))
    {
        if list.is_empty() {
            let flag = if enable { "-fsanitize" } else { "-fno-sanitize" };
            return Err(format!("{flag} requires a sanitizer name (supported: address, leak)"));
        }
        for name in list.split(',').map(str::trim) {
            match name {
                "address" => address = enable,
                "leak" => (leak, leak_disabled) = (enable, !enable),
                "" => {
                    return Err(format!(
                        "empty sanitizer name in '{list}'; supported sanitizers are: address, leak"
                    ));
                }
                other => {
                    return Err(format!(
                        "unknown sanitizer '{other}'; supported sanitizers are: address, leak"
                    ));
                }
            }
        }
    }
    let config = SanitizeConfig { address, leak: !leak_disabled && (leak || address) };
    if !config.any() {
        return Ok(config);
    }
    let foreign = target.requested_triple().filter(|_| builds);
    Err(if cli.static_link {
        "-fsanitize cannot be combined with --static (the sanitizer runtime requires dynamic linking)".to_string()
    } else if cli.leak_check {
        "-fsanitize cannot be combined with --leak-check (sanitizers replace Silver's custom allocator; drop --leak-check)".to_string()
    } else if builds && !cfg!(target_os = "linux") {
        "-fsanitize is currently supported only on Linux hosts".to_string()
    } else if let Some(triple) = foreign.filter(|_| !target.is_linux()) {
        format!("-fsanitize is currently supported on Linux targets only (got target '{triple}')")
    } else if foreign.is_some() && target.is_foreign_linux() {
        "-fsanitize is only supported for the host Linux target (cross-target sanitizer linking is unsupported)"
            .to_string()
    } else {
        return Ok(config);
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// What `agc {args} main.ag` resolves to as (address, leak); None for an error.
    fn sanitizers(manifest: Option<&str>, args: &str, builds: bool) -> Option<(bool, bool)> {
        let argv = format!("agc {args} main.ag");
        let cli = Cli::parse_args(argv.split_whitespace().map(Into::into));
        let target = TargetSpec::resolve(cli.target.as_deref());
        resolve_sanitizers(manifest, &cli, &target, builds)
            .ok()
            .map(|config| (config.address, config.leak))
    }

    #[test]
    fn the_manifest_key_follows_what_changes_the_build() {
        let dir = std::env::temp_dir().join(format!("agc-manifest-key-{}", std::process::id()));
        let store =
            std::sync::Arc::new(crate::cache_store::CacheStore::with_dir(dir.clone()).unwrap());
        let key = |args: &str| {
            let argv = format!("agc {args} main.ag");
            let plan = CompilePlan::new(Cli::parse_args(argv.split_whitespace().map(Into::into)))
                .expect("the plan resolves");
            let mut loader = ModuleLoader::new();
            loader.cache_store = Some(store.clone());
            loader.build = plan.fingerprint();
            plan.manifest_key(&loader).expect("the build has a cache").hash_hex
        };
        let base = key("");
        for same in ["-o other", "--no-progress", "--jobs 3"] {
            assert_eq!(key(same), base, "{same}");
        }
        for changed in ["-O2", "-l m", "-L /opt", "--cfg feature", "--static", "-c", "--shared"] {
            assert_ne!(key(changed), base, "{changed}");
        }
        // Each list has its own label and length.
        assert_ne!(key("-D flags"), key("-l flags"));
        assert_ne!(key("-D a -D b"), key("-D a -l b"));
        // A native build and one for the host's triple derive other cfg keys.
        let host = crate::target::host_triple();
        assert_ne!(key(&format!("--target {host}")), base);
        std::fs::remove_dir_all(dir).ok();
    }

    /// Paths that are not UTF-8 are hashed as the bytes the OS stores, so two
    /// that a lossy conversion spells alike keep their own keys.
    #[cfg(unix)]
    #[test]
    fn non_utf8_paths_keep_distinct_keys() {
        use std::os::unix::ffi::OsStrExt;
        let key = |name: &[u8]| {
            let mut key = CacheKeyBuilder::new("paths");
            key.add_paths("inputs", &[PathBuf::from(std::ffi::OsStr::from_bytes(name))]);
            key.finish().hash_hex
        };
        assert_ne!(key(b"main\x80.ag"), key("main\u{FFFD}.ag".as_bytes()));
        assert_ne!(key(b"main\x80.ag"), key(b"main\x81.ag"));
    }

    #[test]
    fn sanitizer_flags_apply_in_order() {
        for (manifest, args, expected) in [
            (None, "-fsanitize=address", Some((true, true))),
            (Some("address"), "-fno-sanitize=address", Some((false, false))),
            (None, "-fsanitize=address -fno-sanitize=leak", Some((true, false))),
            (None, "-fno-sanitize=leak -fsanitize=leak", Some((false, true))),
            (None, "-fsanitize=", None),
            (None, "-fno-sanitize=", None),
            (None, "-fsanitize=address,", None),
            (None, "-fsanitize=asan", None),
            (None, "-fsanitize=all", None),
            (None, "-fsanitize=leak --leak-check", None),
            (None, "-fsanitize=address --static", None),
            // A check accepts any target.
            (None, "-fsanitize=address --target wasm32-wasip1", Some((true, true))),
        ] {
            assert_eq!(sanitizers(manifest, args, false), expected, "{args}");
        }
    }

    #[test]
    fn sanitizers_build_only_for_the_host() {
        let (arch, abi) =
            (std::env::consts::ARCH, if cfg!(target_env = "musl") { "gnu" } else { "musl" });
        let other = if arch == "x86_64" { "aarch64" } else { "x86_64" };
        for target in [
            "wasm32-wasip1",
            "x86_64-unknown-freebsd-linux",
            &format!("{other}-unknown-linux-gnu"),
            &format!("{arch}-unknown-linux-{abi}"),
        ] {
            assert_eq!(
                sanitizers(None, &format!("-fsanitize=address --target {target}"), true),
                None,
                "{target}"
            );
        }
    }
}
