//! Compiler driver: CLI planning and pipeline orchestration.
//!
//! Owns [`Cli`], [`EmitKind`], [`CompilePlan`] and the per-emit pipeline (lex,
//! parse, import lowering, semantic analysis, type check, monomorph,
//! codegen, link). The linker itself lives in `crate::link`.

use std::env;
use std::path::{Path, PathBuf};
use std::time::{SystemTime, UNIX_EPOCH};

use crate::attributes::{collect_program_link_libraries, extend_unique_libs};
use crate::build_manifest::BuildManifest;
use crate::build_graph::DependencyGraph;
use crate::cache_store::{CacheKey, CacheKeyBuilder, CacheStore};
use crate::codegen::llvm_ir::{CodegenInput, CodegenOptions, LlvmIrGenerator, SanitizeConfig};
use crate::module_artifact::{
    ModuleArtifact, ModuleCodeArtifacts, module_name_from_path,
};
use crate::module_loader::{ModuleLoader, module_loader_default_dirs};
use crate::package;
use crate::semantic::{
    self,
    analyzer::{Analyzer, SemanticAnalyzerHook},
    comptime_cast_hook::ComptimeCastHook,
};
use crate::symbol_table::{CompilerPhase, CompilerSymbolTable};
use crate::{codegen, diagnostics, frontend, lexer, parser, profiler};
use clap::builder::styling::{AnsiColor, Styles};
use clap::{ArgAction, CommandFactory, FromArgMatches, Parser, ValueEnum};
use inkwell::targets::{FileType, InitializationConfig, Target, TargetMachine, TargetTriple};
use owo_colors::OwoColorize;

use crate::link::{link_exe, link_shared_module};

/// Command-line options for the `agc` driver binary.
#[derive(Parser, Debug)]
#[command(
    name = "agc",
    version = concat!(env!("CARGO_PKG_VERSION"), "  ", env!("GIT_DESCRIBE"), " (", env!("GIT_SHA"), ")"),
    about = "Silver compiler — LLVM-backed systems language",
    override_usage = "agc [OPTIONS] <FILE>... [-o <OUT>]\n       agc [OPTIONS] <COMMAND>",
    help_template = "\
{before-help}{about} {version}

{usage-heading} {usage}

Commands:
  init        Create a new Silver package
  build, b    Compile and link an executable (default)
  run, r      Compile and immediately execute the output binary
  check, c    Analyze source files and report errors without codegen or linking
  clean       Remove cached compiler build artifacts
  test, t     Compile and run tests for a package or file
  cache       Inspect or prune the compiler cache (cache info, cache prune)

{all-args}{after-help}",
    styles = Styles::styled()
        .header(AnsiColor::Green.on_default().bold())
        .usage(AnsiColor::Green.on_default().bold())
        .literal(AnsiColor::Cyan.on_default().bold())
        .placeholder(AnsiColor::Cyan.on_default())
        .valid(AnsiColor::Green.on_default())
        .invalid(AnsiColor::Red.on_default().bold())
        .error(AnsiColor::Red.on_default().bold()),
    color = clap::ColorChoice::Always,
    after_help = "\
Examples:
  agc run examples/control_flow.ag          run a file
  agc check std/string.ag                   typecheck only
  agc -O2 -o app src/main.ag                 optimized build
  agc --emit-llvm -o - src/main.ag | opt -S  inspect IR

See 'https://github.com/CierCier/silver' for documentation.",
)]
pub struct Cli {
    /// Input source files (.ag). Optional for --clean.
    #[arg(value_name = "FILE", help_heading = "Arguments")]
    inputs: Vec<PathBuf>,

    /// Write output to <file>
    #[arg(
        short = 'o',
        long = "output",
        value_name = "FILE",
        help_heading = "Output & Compilation"
    )]
    output: Option<PathBuf>,

    /// Compile and assemble, but do not link (emit .o)
    #[arg(short = 'c', action = ArgAction::SetTrue, help_heading = "Output & Compilation")]
    compile_only: bool,

    /// Compile only and emit assembly (.s)
    #[arg(short = 'S', action = ArgAction::SetTrue, help_heading = "Output & Compilation")]
    emit_asm: bool,

    /// Emit LLVM IR instead of native output (.ll)
    #[arg(long = "emit-llvm", action = ArgAction::SetTrue, help_heading = "Output & Compilation")]
    emit_llvm: bool,

    /// Explicitly select the output kind (overrides -c/-S/--emit-llvm)
    #[arg(
        long = "emit",
        value_enum,
        value_name = "KIND",
        help_heading = "Output & Compilation"
    )]
    emit: Option<EmitKind>,

    /// Optimization level: 0,1,2,3,s,z,fast (accepts clang-style -O2)
    #[arg(short = 'O', value_name = "LEVEL", default_missing_value = "2", num_args = 0..=1, help_heading = "Output & Compilation")]
    opt_level: Option<String>,

    /// Generate debug information (DWARF). On by default for unoptimized builds.
    #[arg(short = 'g', action = ArgAction::SetTrue, help_heading = "Output & Compilation")]
    debug_info: bool,

    /// Disable debug information (clang-style -g0)
    #[arg(long = "g0", action = ArgAction::SetTrue, help_heading = "Output & Compilation")]
    no_debug_info: bool,

    /// Add directory to include search path
    #[arg(short = 'I', value_name = "DIR", action = ArgAction::Append, help_heading = "Search Paths & Linking")]
    include_dirs: Vec<PathBuf>,

    /// Add a primary module include root (defaults to current working directory)
    #[arg(
        long = "root",
        value_name = "DIR",
        help_heading = "Search Paths & Linking"
    )]
    root: Option<PathBuf>,

    /// Select a package binary target (defaults to the package's name or sole binary).
    #[arg(
        long = "bin",
        value_name = "NAME",
        num_args = 0..=1,
        default_missing_value = "",
        conflicts_with = "lib",
        help_heading = "Package"
    )]
    bin: Option<String>,

    /// Select a package library target (defaults to the package's name or sole library).
    #[arg(
        long = "lib",
        value_name = "NAME",
        num_args = 0..=1,
        default_missing_value = "",
        conflicts_with = "bin",
        help_heading = "Package"
    )]
    lib: Option<String>,

    /// Build the package described by this manifest (silver.toml).
    #[arg(
        long = "manifest",
        value_name = "PATH",
        conflicts_with = "inputs",
        help_heading = "Package"
    )]
    manifest: Option<PathBuf>,

    /// Initialize a package in the current directory or a target directory.
    #[arg(long = "init", action = ArgAction::SetTrue, hide = true)]
    init: bool,

    /// Override the package name used by `init`.
    #[arg(long = "name", value_name = "NAME", help_heading = "Package")]
    init_name: Option<String>,

    /// Define a preprocessor symbol (accepted for clang-compat; not yet used)
    #[arg(short = 'D', value_name = "NAME[=VALUE]", action = ArgAction::Append, help_heading = "Search Paths & Linking")]
    defines: Vec<String>,

    /// Add directory to library search path
    #[arg(short = 'L', value_name = "DIR", action = ArgAction::Append, help_heading = "Search Paths & Linking")]
    lib_dirs: Vec<PathBuf>,

    /// Link with library
    #[arg(short = 'l', value_name = "LIB", action = ArgAction::Append, help_heading = "Search Paths & Linking")]
    libs: Vec<String>,

    /// Warning options (e.g. -Wall, -Werror, -Wunused, -Wno-unused)
    #[arg(short = 'W', value_name = "WARNING", action = ArgAction::Append, help_heading = "Diagnostics")]
    warnings: Vec<String>,

    /// Compile for the given target triple
    #[arg(
        long = "target",
        value_name = "TRIPLE",
        help_heading = "Output & Compilation"
    )]
    target: Option<String>,

    /// Use the given sysroot
    #[arg(
        long = "sysroot",
        value_name = "DIR",
        help_heading = "Output & Compilation"
    )]
    sysroot: Option<PathBuf>,

    /// Do not link the standard library (accepted for clang-compat; not yet used)
    #[arg(long = "no-std", action = ArgAction::SetTrue, help_heading = "Search Paths & Linking")]
    no_std: bool,

    /// Link statically with the no-libc runtime. Always enabled: Silver never
    /// links against libc. This flag only governs the runtime, not the
    /// linker's static/dynamic mode (see `--static`).
    #[arg(long = "static-runtime", action = ArgAction::SetTrue, default_value_t = true, hide = true)]
    static_runtime: bool,

    /// Link the executable fully statically. By default the executable is
    /// dynamically linked so external shared libraries (e.g. raylib) can be
    /// used; Silver code and std are always linked statically into the
    /// objects either way.
    #[arg(long = "static", action = ArgAction::SetTrue, help_heading = "Search Paths & Linking")]
    static_link: bool,

    /// Prefer shared module artifacts and emit shared libraries for module packaging
    #[arg(long = "shared", action = ArgAction::SetTrue, help_heading = "Search Paths & Linking")]
    shared: bool,

    /// Use verbose output
    #[arg(short = 'v', long = "verbose", action = ArgAction::SetTrue)]
    verbose: bool,

    /// Print commands/plan but do not execute (clang-style: also accepts -###)
    #[arg(long = "dry-run", action = ArgAction::SetTrue, help_heading = "Diagnostics")]
    dry_run: bool,

    /// Enable time and memory profiling output
    #[arg(long = "profile", action = ArgAction::SetTrue, help_heading = "Diagnostics")]
    profile: bool,

    /// Enable allocator leak-check, double-free, and buffer overflow diagnostics
    #[arg(long = "leak-check", action = ArgAction::SetTrue, help_heading = "Diagnostics")]
    leak_check: bool,

    /// Enable sanitizers (comma-separated: address, leak; also -fsanitize=...)
    #[arg(long = "sanitize", value_name = "LIST", action = ArgAction::Append, help_heading = "Diagnostics")]
    sanitize_flags: Vec<String>,

    /// Disable sanitizers (comma-separated: address, leak; also -fno-sanitize=...)
    #[arg(long = "no-sanitize", value_name = "LIST", action = ArgAction::Append, help_heading = "Diagnostics")]
    no_sanitize_flags: Vec<String>,

    /// Command-line sanitizer enable/disable flags in exact invocation order.
    #[arg(skip)]
    ordered_sanitize_ops: Vec<(bool, String)>,

    /// Enable compile-time cfgs: --cfg "key=value,key2=value2" (repeatable).
    /// Drives #[cfg(key)] item gating and @cfg(key) folding; cpu.* keys also
    /// gate on the runtime CPU probe (see std/cpu.ag).
    #[arg(long = "cfg", value_name = "KEY=VALUE,...", action = ArgAction::Append, help_heading = "Diagnostics")]
    cfg_flags: Vec<String>,

    /// Check only: run syntax, semantic, type, and borrow/move checks without codegen or linking
    #[arg(long = "check", action = ArgAction::SetTrue, hide = true)]
    pub check_only: bool,

    /// Override default on-disk cache directory (defaults to XDG $XDG_CACHE_HOME/silver)
    #[arg(
        long = "cache-dir",
        value_name = "DIR",
        help_heading = "Cache & Performance"
    )]
    pub cache_dir: Option<PathBuf>,

    /// Disable artifact caching
    #[arg(long = "no-cache", alias = "nc", action = ArgAction::SetTrue, help_heading = "Cache & Performance")]
    pub no_cache: bool,

    /// Clean the on-disk compiler cache before building
    #[arg(long = "clean", alias = "clean-cache", action = ArgAction::SetTrue, help_heading = "Cache & Performance")]
    pub clean: bool,

    /// Display cache statistics and disk usage
    #[arg(long = "cache-info", action = ArgAction::SetTrue, help_heading = "Cache & Performance")]
    pub cache_info: bool,

    /// Prune cache by size (e.g. --cache-prune 100M or --cache-prune)
    #[arg(long = "cache-prune", value_name = "SIZE", num_args = 0..=1, default_missing_value = "500M", help_heading = "Cache & Performance")]
    pub cache_prune: Option<String>,

    /// Number of parallel compilation jobs (defaults to CPU count)
    #[arg(
        short = 'j',
        long = "jobs",
        value_name = "N",
        default_value_t = 0,
        help_heading = "Cache & Performance"
    )]
    pub jobs: usize,

    /// Enable AST-level dead code elimination / tree-shaking
    #[arg(long = "tree-shake", action = ArgAction::SetTrue, help_heading = "Cache & Performance")]
    pub tree_shake: bool,

    /// Disable AST-level dead code elimination / tree-shaking
    #[arg(long = "no-tree-shake", action = ArgAction::SetTrue, help_heading = "Cache & Performance")]
    pub no_tree_shake: bool,

    /// Run mode: compile and immediately execute the output binary
    #[arg(long = "run", action = ArgAction::SetTrue, hide = true)]
    pub run_mode: bool,

    /// Arguments to forward to the target binary in run mode
    #[arg(long = "run-arg", value_name = "ARG", action = ArgAction::Append, allow_hyphen_values = true, hide = true)]
    pub run_args: Vec<String>,

    /// Show module dependency build graph and codegen elements
    #[arg(long = "show-graph", action = ArgAction::SetTrue, help_heading = "Diagnostics")]
    pub show_graph: bool,

    /// Show build progress (defaults to on in interactive terminals)
    #[arg(long = "progress", action = ArgAction::SetTrue)]
    pub progress: bool,

    /// Disable build progress
    #[arg(long = "no-progress", action = ArgAction::SetTrue)]
    pub no_progress: bool,

    /// Test mode: compile and run tests
    #[arg(long = "test", action = ArgAction::SetTrue, hide = true)]
    pub test_mode: bool,

    /// Do not capture test output (print test stdout and stderr immediately)
    #[arg(long = "nocapture", action = ArgAction::SetTrue, help_heading = "Testing")]
    pub nocapture: bool,

    /// Generate and run test harness for #[test] functions
    #[arg(long = "test-harness", action = ArgAction::SetTrue, hide = true)]
    pub test_harness: bool,
}

#[derive(Debug, Copy, Clone, Eq, PartialEq, ValueEnum)]
pub(crate) enum EmitKind {
    /// Link an executable.
    Exe,
    /// Run frontend checks only (lex, parse, semantic, typeck, move/escape checks).
    Check,
    /// Emit an object file.
    Obj,
    /// Emit assembly.
    Asm,
    /// Emit LLVM IR (.ll).
    LlvmIr,
    /// Dump lexer tokens.
    Tokens,
    /// Dump parsed AST.
    Ast,
    /// Emit module interface artifact (.agm).
    Module,
}

#[derive(Debug, Clone)]
pub(crate) struct CompilePlan {
    pub(crate) emit: EmitKind,
    pub(crate) inputs: Vec<PathBuf>,
    pub(crate) output: PathBuf,
    pub(crate) package_root: PathBuf,
    pub(crate) package_roots: Vec<PathBuf>,
    pub(crate) package_imports: Vec<package::DependencyImport>,
    pub(crate) package_target_kind: Option<package::TargetKind>,
    pub(crate) package_target_name: Option<String>,
    pub(crate) include_dirs: Vec<PathBuf>,
    pub(crate) defines: Vec<String>,
    pub(crate) lib_dirs: Vec<PathBuf>,
    pub(crate) libs: Vec<String>,
    pub(crate) opt_level: Option<String>,
    pub(crate) debug_info: bool,
    pub(crate) target: Option<String>,
    pub(crate) sysroot: Option<PathBuf>,
    pub(crate) no_std: bool,
    pub(crate) static_runtime: bool,
    pub(crate) static_link: bool,
    pub(crate) shared: bool,
    pub(crate) verbose: bool,
    pub(crate) dry_run: bool,
    pub(crate) profile: bool,
    pub(crate) leak_check: bool,
    pub(crate) sanitize_address: bool,
    pub(crate) sanitize_leak: bool,
    pub(crate) cfg_flags: Vec<String>,
    pub(crate) cache_dir: Option<PathBuf>,
    pub(crate) no_cache: bool,
    pub(crate) clean: bool,
    pub(crate) cache_info: bool,
    pub(crate) cache_prune: Option<String>,
    pub(crate) jobs: usize,
    pub(crate) run_mode: bool,
    pub(crate) run_args: Vec<String>,
    pub(crate) show_graph: bool,
    pub(crate) progress: bool,
    pub(crate) auto_output: bool,
    pub(crate) warning_config: crate::semantic::linter::WarningConfig,
    pub(crate) test_harness: bool,
    pub(crate) tree_shake: bool,
}

impl CompilePlan {
    fn describe_for_driver(&self) -> String {
        let mut parts: Vec<String> = Vec::new();
        parts.push(format!("emit={:?}", self.emit));
        parts.push(format!("output={}", self.output.display()));
        parts.push(format!("root={}", self.package_root.display()));
        if let Some(kind) = self.package_target_kind {
            let name = self.package_target_name.as_deref().unwrap_or("<default>");
            parts.push(format!("package_target={kind:?}:{name}"));
        }

        if let Some(t) = &self.target {
            parts.push(format!("target={t}"));
        }
        if let Some(s) = &self.sysroot {
            parts.push(format!("sysroot={}", s.display()));
        }
        if let Some(o) = &self.opt_level {
            parts.push(format!("opt={o}"));
        }
        if self.debug_info {
            parts.push("debug=true".to_string());
        }
        if self.no_std {
            parts.push("no_std=true".to_string());
        }
        if self.static_runtime {
            parts.push("static_runtime=true".to_string());
        }
        if self.leak_check {
            parts.push("leak_check=true".to_string());
        }
        if self.sanitize_address {
            parts.push("sanitize_address=true".to_string());
        }
        if self.sanitize_leak {
            parts.push("sanitize_leak=true".to_string());
        }
        if self.shared {
            parts.push("shared=true".to_string());
        }
        if !self.include_dirs.is_empty() {
            parts.push(format!("I={}", self.include_dirs.len()));
        }
        if !self.defines.is_empty() {
            parts.push(format!("D={}", self.defines.len()));
        }
        if !self.lib_dirs.is_empty() {
            parts.push(format!("L={}", self.lib_dirs.len()));
        }
        if !self.libs.is_empty() {
            parts.push(format!("l={}", self.libs.len()));
        }

        format!("agc {}", parts.join(" "))
    }
}

fn derive_emit(cli: &Cli) -> Result<EmitKind, String> {
    if cli.check_only {
        return Ok(EmitKind::Check);
    }
    if let Some(e) = cli.emit {
        return Ok(e);
    }

    let mut derived_flags = 0;
    if cli.emit_llvm {
        derived_flags += 1;
    }
    if cli.emit_asm {
        derived_flags += 1;
    }
    if cli.compile_only {
        derived_flags += 1;
    }
    if derived_flags > 1 {
        return Err(
            "conflicting flags: choose only one of --emit-llvm, -S, or -c (or use --emit=...)"
                .to_string(),
        );
    }

    let mut derived: Option<EmitKind> = None;
    if cli.emit_llvm {
        derived = Some(EmitKind::LlvmIr);
    }
    if cli.emit_asm {
        derived = Some(EmitKind::Asm);
    }
    if cli.compile_only {
        derived = Some(EmitKind::Obj);
    }

    Ok(derived.unwrap_or(EmitKind::Exe))
}

fn default_output_for(emit: EmitKind, inputs: &[PathBuf], target: Option<&str>) -> PathBuf {
    let windows = crate::codegen::abi::target_is_windows(target);
    let wasm = crate::codegen::abi::target_is_wasm(target);
    match emit {
        EmitKind::Exe => {
            if wasm {
                PathBuf::from("a.wasm")
            } else if windows {
                PathBuf::from("a.exe")
            } else {
                PathBuf::from("a.out")
            }
        }
        EmitKind::Check => PathBuf::from(""),
        EmitKind::Obj => {
            if wasm {
                with_ext_or_default(inputs, "o.wasm")
            } else {
                with_ext_or_default(inputs, if windows { "obj" } else { "o" })
            }
        }
        EmitKind::Asm => with_ext_or_default(inputs, if windows { "asm" } else { "s" }),
        EmitKind::LlvmIr => with_ext_or_default(inputs, "ll"),
        EmitKind::Tokens => with_ext_or_default(inputs, "tokens"),
        EmitKind::Ast => with_ext_or_default(inputs, "ast"),
        EmitKind::Module => with_ext_or_default(inputs, "agm"),
    }
}

/// Read an input source file, hinting when the path looks like a mistyped command.
fn read_input_source(input: &Path) -> String {
    match crate::build_record::read_to_string(input) {
        Ok(s) => s,
        Err(e) => {
            eprintln!(
                "agc: {}: failed to read {}: {e}",
                "error".red().bold(),
                input.display()
            );
            let looks_like_command = input.extension().is_none()
                && input.components().count() == 1
                && !input.exists();
            if looks_like_command {
                eprintln!(
                    "agc: hint: '{}' is not a known command and no such file exists; see `agc --help`",
                    input.display()
                );
            }
            std::process::exit(2);
        }
    }
}

fn with_ext_or_default(inputs: &[PathBuf], ext: &str) -> PathBuf {
    let Some(first) = inputs.first() else {
        return PathBuf::from(format!("out.{ext}"));
    };
    let stem = first.file_stem().and_then(|s| s.to_str()).unwrap_or("out");
    PathBuf::from(format!("{stem}.{ext}"))
}

fn derive_plan(cli: Cli) -> Result<CompilePlan, String> {
    if cli.lib.is_some() && cli.run_mode {
        return Err("`run --lib` is invalid: library targets are emitted as modules and cannot be executed".to_string());
    }

    let mut emit = derive_emit(&cli)?;
    if cli.lib.is_some() {
        if let Some(explicit_emit) = cli.emit
            && !matches!(explicit_emit, EmitKind::Check | EmitKind::Module)
        {
            return Err("`--lib` requires `--emit=module` (or `check`) rather than an executable/object emit".to_string());
        }
        if cli.emit.is_none() && (cli.compile_only || cli.emit_asm || cli.emit_llvm) {
            return Err("`--lib` requires module output; use `--emit=module` or `--emit=check`".to_string());
        }
        if matches!(emit, EmitKind::Exe) {
            emit = EmitKind::Module;
        }
    }

    let mut inputs = cli.inputs;
    if let Some(manifest) = &cli.manifest {
        // Same package candidate as the positional `build silver.toml` form.
        inputs.push(manifest.clone());
    }
    let explicit_root = cli.root;
    let current_dir = env::current_dir()
        .map_err(|e| format!("failed to determine current working directory: {e}"))?;
    let mut package_root = explicit_root
        .clone()
        .unwrap_or_else(|| current_dir.clone());
    let mut package_roots = Vec::new();
    let mut package_imports = Vec::new();
    let mut package_target_kind = None;
    let mut package_target_name = None;
    let mut include_dirs = cli.include_dirs;
    let selector_package_manifest = if inputs.is_empty()
        && !current_dir.join(package::MANIFEST_FILE).is_file()
        && !explicit_root
            .as_deref()
            .map(|r| r.join(package::MANIFEST_FILE).is_file())
            .unwrap_or(false)
    {
        cli.bin
            .as_deref()
            .or(cli.lib.as_deref())
            .filter(|value| !value.is_empty())
            .and_then(|value| {
                let path = PathBuf::from(value);
                let manifest = if path.is_dir() {
                    path.join(package::MANIFEST_FILE)
                } else if package::is_manifest_candidate(&path) {
                    path
                } else {
                    return None;
                };
                manifest.is_file().then_some(manifest)
            })
    } else {
        None
    };

    let package_candidate = if matches!(
        emit,
        EmitKind::Exe
            | EmitKind::Check
            | EmitKind::Obj
            | EmitKind::Asm
            | EmitKind::LlvmIr
            | EmitKind::Module
    ) && !cli.clean
    {
        match inputs.as_slice() {
            [] => {
                if let Some(manifest) = selector_package_manifest.clone() {
                    Some(manifest)
                } else {
                    let current_manifest = current_dir.join(package::MANIFEST_FILE);
                    if current_manifest.is_file() {
                        Some(current_manifest)
                    } else {
                        explicit_root.as_deref().and_then(|root| {
                            let manifest = root.join(package::MANIFEST_FILE);
                            manifest.is_file().then_some(manifest)
                        })
                    }
                }
            }
            [input] if input.is_dir() => {
                let manifest = input.join(package::MANIFEST_FILE);
                manifest.is_file().then_some(manifest)
            }
            [input] if package::is_manifest_candidate(input) => Some(input.clone()),
            _ => None,
        }
    } else {
        None
    };

    let package_selection = match (&cli.bin, &cli.lib) {
        (Some(name), None) => package::TargetSelection::bin(
            (!name.is_empty() && selector_package_manifest.is_none()).then(|| name.clone()),
        ),
        (None, Some(name)) => package::TargetSelection::lib(
            (!name.is_empty() && selector_package_manifest.is_none()).then(|| name.clone()),
        ),
        (None, None) => package::TargetSelection::default_target(),
        (Some(_), Some(_)) => {
            return Err("only one of --bin or --lib may be specified".to_string());
        }
    };

    if (cli.bin.is_some() || cli.lib.is_some()) && package_candidate.is_none() {
        return Err("--bin and --lib require a package directory or manifest input".to_string());
    }

    let mut manifest_sanitize: Option<String> = None;
    if let Some(manifest_path) = package_candidate {
        let cache_root = match &cli.cache_dir {
            Some(path) => package::PackageResolver::with_cache_root(path.clone()),
            None => package::PackageResolver::new()
                .map_err(|error| format!("failed to initialize package cache: {error}"))?,
        };
        let mut resolver = cache_root;
        let graph = resolver.resolve(&manifest_path)?;
        let target = graph.select_target(&package_selection)?;
        let target_package = graph
            .package(target.package)
            .ok_or_else(|| "resolved package graph has no selected target package".to_string())?;
        let manifest_dir = target_package
            .manifest_path
            .parent()
            .ok_or_else(|| "selected package manifest has no parent directory".to_string())?;
        package_root = manifest_dir.to_path_buf();
        package_roots = graph.package_roots();
        package_imports = graph.dependency_imports()?;
        package_target_kind = Some(target.kind);
        package_target_name = Some(target.name.clone());
        manifest_sanitize = target.sanitize.clone();
        if let Some(root) = explicit_root
            && root != package_root
            && !include_dirs.contains(&root)
        {
            // Preserve the historical --root search path when the package
            // manifest is supplied from a different directory.
            include_dirs.push(root);
        }
        inputs = vec![target.entry];
    }

    if inputs.is_empty() && !cli.clean && !cli.cache_info && cli.cache_prune.is_none() {
        return Err(
            "at least one input file is required (except for --clean or cache commands)"
                .to_string(),
        );
    }

    // For now keep multi-input support limited to link stage, like most compilers.
    if inputs.len() > 1 {
        match emit {
            EmitKind::Exe | EmitKind::Tokens | EmitKind::Ast => {}
            _ => {
                if cli.output.is_some() {
                    return Err("multiple input files with a single -o is not supported yet; omit -o or compile inputs individually".to_string());
                }
                return Err(
                    "multiple input files are only supported for linking (no -c/-S/--emit-llvm)"
                        .to_string(),
                );
            }
        }
    }

    if cli.output.as_deref() == Some(Path::new("-"))
        && !matches!(emit, EmitKind::LlvmIr | EmitKind::Tokens | EmitKind::Ast)
    {
        return Err("`-o -` (stdout) is only supported for text emissions (--emit-llvm, --emit=tokens, --emit=ast)".to_string());
    }

    let auto_output = cli.output.is_none();
    let output = if cli.run_mode && auto_output {
        let timestamp = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map(|d| d.as_nanos())
            .unwrap_or(0);
        let mut bin = env::temp_dir().join(format!(
            "agc_run_{}_{}",
            std::process::id(),
            timestamp
        ));
        // CreateProcess only finds the image when the path ends in .exe
        if crate::codegen::abi::target_is_windows(cli.target.as_deref()) {
            bin.set_extension("exe");
        }
        bin
    } else if auto_output
        && emit == EmitKind::Module
        && package_target_kind == Some(package::TargetKind::Lib)
    {
        PathBuf::from(format!(
            "{}.agm",
            package_target_name.as_deref().unwrap_or("lib")
        ))
    } else if auto_output
        && emit == EmitKind::Exe
        && (package_target_kind == Some(package::TargetKind::Bin) || package_target_name.is_some())
    {
        let base_name = package_target_name.as_deref().unwrap_or("a");
        let windows = crate::codegen::abi::target_is_windows(cli.target.as_deref());
        let wasm = crate::codegen::abi::target_is_wasm(cli.target.as_deref());
        if wasm {
            PathBuf::from(format!("{base_name}.wasm"))
        } else if windows {
            PathBuf::from(format!("{base_name}.exe"))
        } else {
            PathBuf::from(base_name)
        }
    } else {
        cli.output
            .unwrap_or_else(|| default_output_for(emit, &inputs, cli.target.as_deref()))
    };

    let (sanitize_address, sanitize_leak) = resolve_sanitizers(
        manifest_sanitize.as_deref(),
        &cli.ordered_sanitize_ops,
        &cli.sanitize_flags,
        &cli.no_sanitize_flags,
        cli.static_link,
        cli.leak_check,
        cli.target.as_deref(),
        emit != EmitKind::Check,
    )?;
    // Strip reserved derived sanitizer cfg keys from user `--cfg` flags so
    // codegen/runtime settings and `@cfg(sanitize.*)` never drift.
    let mut cfg_flags: Vec<String> = cli
        .cfg_flags
        .into_iter()
        .filter_map(|flag| {
            let kept: Vec<&str> = flag
                .split(',')
                .filter(|entry| {
                    let key = entry.split('=').next().unwrap_or("").trim();
                    key != "sanitize.address" && key != "sanitize.leak"
                })
                .collect();
            if kept.is_empty() {
                None
            } else {
                Some(kept.join(","))
            }
        })
        .collect();
    if sanitize_address {
        cfg_flags.push("sanitize.address".to_string());
    }
    if sanitize_leak {
        cfg_flags.push("sanitize.leak".to_string());
    }

    Ok(CompilePlan {
        emit,
        inputs,
        output,
        package_root,
        package_roots,
        package_imports,
        package_target_kind,
        package_target_name,
        include_dirs,
        defines: cli.defines,
        lib_dirs: cli.lib_dirs,
        libs: cli.libs,
        // DWARF by default in debug builds (no -O / -O0) and sanitized builds;
        // stripped in release (-O1+). An explicit -g/-g0 always wins.
        debug_info: if cli.no_debug_info {
            false
        } else if cli.debug_info || sanitize_address || sanitize_leak {
            true
        } else if crate::codegen::abi::target_is_wasm(cli.target.as_deref()) {
            // WebAssembly: DWARF is not emitted by default. The host runtime
            // unwinds through the module's `name` section, and the DWARF-BT
            // post-pass (`codegen/dwarf_bt.rs`) parses ELF objects, which
            // wasm objects are not. An explicit -g still forces it on.
            false
        } else {
            !matches!(
                cli.opt_level.as_deref(),
                Some("1" | "2" | "3" | "s" | "z" | "fast")
            )
        },
        opt_level: cli.opt_level,
        target: cli.target,
        sysroot: cli.sysroot,
        no_std: cli.no_std || cli.static_runtime,
        static_runtime: cli.static_runtime,
        static_link: cli.static_link,
        shared: cli.shared,
        verbose: cli.verbose,
        dry_run: cli.dry_run,
        profile: cli.profile,
        run_mode: cli.run_mode,
        run_args: cli.run_args,
        auto_output,
        leak_check: cli.leak_check,
        sanitize_address,
        sanitize_leak,
        cfg_flags,
        cache_dir: cli.cache_dir,
        no_cache: cli.no_cache,
        clean: cli.clean,
        cache_info: cli.cache_info,
        cache_prune: cli.cache_prune,
        jobs: cli.jobs,
        show_graph: cli.show_graph,
        progress: {
            use std::io::IsTerminal;
            if cli.no_progress {
                false
            } else if cli.progress {
                true
            } else {
                (std::io::stderr().is_terminal() || std::io::stdout().is_terminal())
                    && !cli.verbose
                    && !cli.dry_run
            }
        },
        warning_config: crate::semantic::linter::WarningConfig::from_flags(&cli.warnings),
        test_harness: cli.test_harness,
        tree_shake: if cli.no_tree_shake {
            false
        } else if cli.tree_shake {
            true
        } else {
            matches!(emit, EmitKind::Exe | EmitKind::Obj)
        },
    })
}

fn build_module_loader(plan: &CompilePlan) -> ModuleLoader {
    let mut loader = ModuleLoader::new();
    loader.no_cache = plan.no_cache;
    loader.target = plan.target.clone();
    loader.opt_level = plan.opt_level.clone();
    loader.debug_info = plan.debug_info;
    loader.leak_check = plan.leak_check;
    loader.sanitize_address = plan.sanitize_address;
    loader.sanitize_leak = plan.sanitize_leak;
    loader.cfg_flags = plan.cfg_flags.clone();
    loader.emit_mode = format!("{:?}", plan.emit);
    loader.tree_shake = plan.tree_shake;
    loader.test_harness = plan.test_harness;

    if !plan.no_cache {
        let cache_store = match &plan.cache_dir {
            Some(dir) => crate::cache_store::CacheStore::with_dir(dir.clone()),
            None => crate::cache_store::CacheStore::new(),
        };
        match cache_store {
            Ok(store) => {
                loader.add_search_dir(store.agm_dir());
                loader.cache_store = Some(std::sync::Arc::new(store));
            }
            Err(e) => {
                let dir = plan
                    .cache_dir
                    .clone()
                    .unwrap_or_else(crate::cache_store::CacheStore::default_cache_dir);
                eprintln!(
                    "agc: warning: failed to initialize build cache at {} ({e}); continuing without cache",
                    dir.display()
                );
            }
        }
    }
    // Search roots (checked after relative path and cwd): package roots,
    // explicit --root/-I paths, then sysroot. Every package gets its own
    // artifact directory so prebuilt dependency modules remain consumable.
    loader.add_search_dir(&plan.package_root);
    for package_root in &plan.package_roots {
        loader.add_search_dir(package_root);
        let package_src = package_root.join("src");
        if package_src.is_dir() {
            loader.add_search_dir(package_src);
        }
        let package_lib = package_root.join("lib").join("silver");
        if package_lib.is_dir() {
            loader.add_search_dir(package_lib);
        }
    }

    for dir in &plan.include_dirs {
        loader.add_search_dir(dir);
    }

    for import in &plan.package_imports {
        loader.add_package_import(
            &import.name,
            &import.source,
            &import.owner_root,
        );
    }

    for dir in module_loader_default_dirs(plan.sysroot.as_deref()) {
        loader.add_search_dir(dir);
    }

    loader
}

/// Parses CLI arguments and preserves the exact relative order of `--sanitize`
/// and `--no-sanitize` flags so later options override earlier ones.
pub fn parse_cli<I, T>(itr: I) -> Cli
where
    I: IntoIterator<Item = T>,
    T: Into<std::ffi::OsString> + Clone,
{
    let matches = Cli::command().get_matches_from(itr);
    let mut cli = Cli::from_arg_matches(&matches).unwrap_or_else(|e| e.exit());
    cli.ordered_sanitize_ops = extract_ordered_sanitize_ops(&matches);
    cli
}

fn extract_ordered_sanitize_ops(matches: &clap::ArgMatches) -> Vec<(bool, String)> {
    let mut indexed: Vec<(usize, bool, String)> = Vec::new();
    if let (Some(indices), Some(values)) = (
        matches.indices_of("sanitize_flags"),
        matches.get_many::<String>("sanitize_flags"),
    ) {
        for (idx, val) in indices.zip(values) {
            indexed.push((idx, true, val.clone()));
        }
    }
    if let (Some(indices), Some(values)) = (
        matches.indices_of("no_sanitize_flags"),
        matches.get_many::<String>("no_sanitize_flags"),
    ) {
        for (idx, val) in indices.zip(values) {
            indexed.push((idx, false, val.clone()));
        }
    }
    indexed.sort_by_key(|(idx, _, _)| *idx);
    indexed
        .into_iter()
        .map(|(_, enable, val)| (enable, val))
        .collect()
}

fn canonical_linux_arch(triple: &str) -> Option<&'static str> {
    let arch = triple.split('-').next().unwrap_or("").to_ascii_lowercase();
    match arch.as_str() {
        "x86_64" | "amd64" => Some("x86_64"),
        "aarch64" | "arm64" => Some("aarch64"),
        _ => None,
    }
}

/// Index of the `linux` OS component in a `-`-separated triple, or `None` when
/// the OS is not Linux. Accepts `arch-vendor-linux[-env]` and
/// `arch-linux[-env]`; a `linux` vendor or environment does not count.
fn triple_linux_component(parts: &[&str]) -> Option<usize> {
    if parts.get(2) == Some(&"linux") {
        Some(2)
    } else if parts.get(1) == Some(&"linux") {
        Some(1)
    } else {
        None
    }
}

pub(crate) fn target_os_is_linux(triple: &str) -> bool {
    let parts: Vec<&str> = triple.split('-').collect();
    triple_linux_component(&parts).is_some()
}

fn target_linux_abi(triple: &str) -> Option<String> {
    let parts: Vec<&str> = triple.split('-').collect();
    let os = triple_linux_component(&parts)?;
    let abi = parts[os + 1..].join("-");
    if abi.is_empty() { None } else { Some(abi) }
}

pub(crate) fn target_is_foreign_linux_host(triple: &str) -> bool {
    let host_arch = if cfg!(target_arch = "x86_64") {
        "x86_64"
    } else if cfg!(target_arch = "aarch64") {
        "aarch64"
    } else {
        return true;
    };
    if canonical_linux_arch(triple) != Some(host_arch) {
        return true;
    }
    if let Some(target_abi) = target_linux_abi(triple) {
        let host_abi = if cfg!(target_env = "gnu") {
            Some("gnu")
        } else if cfg!(target_env = "musl") {
            Some("musl")
        } else {
            None
        };
        if let Some(host_abi) = host_abi
            && !target_abi.eq_ignore_ascii_case(host_abi)
        {
            return true;
        }
    }
    false
}

#[expect(
    clippy::too_many_arguments,
    reason = "each argument is one independent command-line or manifest input"
)]
fn resolve_sanitizers(
    manifest_sanitize: Option<&str>,
    ordered_ops: &[(bool, String)],
    enable_flags: &[String],
    disable_flags: &[String],
    static_link: bool,
    leak_check: bool,
    target: Option<&str>,
    enforce_build_target: bool,
) -> Result<(bool, bool), String> {
    let mut address = false;
    let mut leak = false;
    let mut leak_disabled = false;

    let mut apply_list = |list: &str, enable: bool| -> Result<(), String> {
        if list.is_empty() {
            return Err(if enable {
                "-fsanitize requires a sanitizer name (supported: address, leak)".to_string()
            } else {
                "-fno-sanitize requires a sanitizer name (supported: address, leak)".to_string()
            });
        }
        for raw in list.split(',') {
            let token = raw.trim();
            if token.is_empty() {
                return Err(format!(
                    "empty sanitizer name in '{list}'; supported sanitizers are: address, leak"
                ));
            }
            match token {
                "address" => {
                    address = enable;
                }
                "leak" => {
                    leak = enable;
                    leak_disabled = !enable;
                }
                other => {
                    return Err(format!(
                        "unknown sanitizer '{other}'; supported sanitizers are: address, leak"
                    ));
                }
            }
        }
        Ok(())
    };

    if let Some(list) = manifest_sanitize
        && !list.is_empty()
    {
        apply_list(list, true)?;
    }
    if !ordered_ops.is_empty() {
        for (enable, list) in ordered_ops {
            apply_list(list, *enable)?;
        }
    } else {
        for list in enable_flags {
            apply_list(list, true)?;
        }
        for list in disable_flags {
            apply_list(list, false)?;
        }
    }

    let detect_leaks = !leak_disabled && (leak || address);
    if !address && !detect_leaks {
        return Ok((false, false));
    }
    if static_link {
        return Err(
            "-fsanitize cannot be combined with --static (the sanitizer runtime requires dynamic linking)"
                .to_string(),
        );
    }
    if leak_check {
        return Err(
            "-fsanitize cannot be combined with --leak-check (sanitizers replace Silver's custom allocator; drop --leak-check)"
                .to_string(),
        );
    }
    if enforce_build_target {
        if !cfg!(target_os = "linux") {
            return Err("-fsanitize is currently supported only on Linux hosts".to_string());
        }
        if let Some(triple) = target {
            if !target_os_is_linux(triple) {
                return Err(format!(
                    "-fsanitize is currently supported on Linux targets only (got target '{triple}')"
                ));
            }
            if target_is_foreign_linux_host(triple) {
                return Err(
                    "-fsanitize is only supported for the host Linux target (cross-target sanitizer linking is unsupported)"
                        .to_string(),
                );
            }
        }
    }
    Ok((address, detect_leaks))
}

fn module_path_from_source_path(plan: &CompilePlan, input: &Path) -> String {
    let path = input.strip_prefix(&plan.package_root).unwrap_or(input);
    let without_ext = path.with_extension("");
    without_ext
        .components()
        .filter_map(|component| component.as_os_str().to_str())
        .collect::<Vec<_>>()
        .join(".")
}

fn module_binary_output_path(manifest_path: &Path, shared: bool, target: Option<&str>) -> PathBuf {
    let ext = if shared {
        if crate::codegen::abi::target_is_wasm(target) {
            "wasm"
        } else if crate::codegen::abi::target_is_windows(target) {
            "dll"
        } else {
            "so"
        }
    } else if crate::codegen::abi::target_is_wasm(target) {
        // wasm-ld consumes wasm object files (it also accepts ELF relocatable
        // inputs, but the LLVM wasm backend emits wasm objects).
        "o.wasm"
    } else if crate::codegen::abi::target_is_windows(target) {
        "obj"
    } else {
        "o"
    };
    manifest_path.with_extension(ext)
}

/// Extension of an executable's object files in the temp dir. The LLVM wasm
/// backend emits wasm object files; the .wasm extension lets wasm-ld classify
/// them (it also accepts ELF objects, but the extension keeps the temp dir
/// readable).
fn exe_object_extension(target: Option<&str>) -> &'static str {
    if crate::codegen::abi::target_is_wasm(target) {
        "o.wasm"
    } else {
        "o"
    }
}

/// Key of the whole-build manifest: everything outside the recorded input
/// facts that changes what the frontend and codegen produce. `None` when the
/// build has no cache or the compiler binary has no identity.
fn build_manifest_key(plan: &CompilePlan, loader: &ModuleLoader) -> Option<CacheKey> {
    loader.cache_store.as_ref()?;
    // Exhaustive so that a new plan field must be classified here. Output
    // paths, UI and cache-management options do not change the objects.
    let CompilePlan {
        emit,
        inputs,
        output: _,
        package_root,
        package_roots,
        package_imports,
        package_target_kind,
        package_target_name,
        include_dirs,
        defines,
        lib_dirs,
        libs,
        opt_level,
        debug_info,
        target,
        sysroot,
        no_std,
        static_runtime,
        static_link,
        shared,
        verbose: _,
        dry_run: _,
        profile: _,
        leak_check,
        sanitize_address,
        sanitize_leak,
        cfg_flags,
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
        auto_output: _,
        warning_config,
        test_harness,
        tree_shake,
    } = plan;
    let mut builder = CacheKeyBuilder::new("build-manifest");
    builder.add_compiler_version(crate::cache_store::compiler_identity()?);
    builder.add_str(&format!(
        "{emit:?} {inputs:?} {package_root:?} {package_roots:?} {package_imports:?} \
         {package_target_kind:?} {package_target_name:?} {include_dirs:?} {defines:?} \
         {lib_dirs:?} {libs:?} {opt_level:?} {debug_info:?} {target:?} {sysroot:?} \
         {no_std:?} {static_runtime:?} {static_link:?} {shared:?} {leak_check:?} \
         {sanitize_address:?} {sanitize_leak:?} \
         {cfg_flags:?} {warning_config:?} {test_harness:?} {tree_shake:?}"
    ));
    // Import resolution searches the working directory and the search dirs,
    // which also reflect SILVER_SYSROOT, XDG_DATA_HOME and HOME.
    builder.add_str(&format!("{:?} {:?}", loader.cwd, loader.search_dirs));
    Some(builder.finish())
}

/// Reports `error` and ends the process.
fn fail(error: impl std::fmt::Display) -> ! {
    eprintln!("agc: {}: {error}", "error".red().bold());
    std::process::exit(2);
}

fn fail_codegen(error: &codegen::CodegenError) -> ! {
    let Some(span) = error.span else { fail(&error.message) };
    eprintln!("{}", diagnostics::render(span, &error.message, diagnostics::Severity::Error));
    std::process::exit(2);
}

fn canonical(path: &Path) -> PathBuf {
    std::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf())
}

/// The cache key of root source `input`: its own content and every module
/// and source file it was compiled against.
fn root_cache_key(
    plan: &CompilePlan,
    loader: &ModuleLoader,
    graph: &DependencyGraph,
    unit: &frontend::Frontend,
    input: &Path,
    stem: &str,
) -> Option<CacheKey> {
    let roots: Vec<PathBuf> = plan.inputs.iter().map(|input| canonical(input)).collect();
    let in_graph: Vec<PathBuf> = graph.source_paths.values().map(|path| canonical(path)).collect();
    let mut dependencies: Vec<(String, String)> = Vec::new();
    for (name, path) in &graph.source_paths {
        if !roots.contains(&canonical(path)) {
            let key = loader.lookup_computed_cache_key(path).or_else(|| loader.compute_cache_key(path, name));
            dependencies.extend(key.map(|key| (name.clone(), key.hash_hex)));
        }
    }
    for path in unit.source_files.iter().map(|path| canonical(path)).filter(|path| !in_graph.contains(path)) {
        let name = format!("source:{}", path.display());
        let key = loader.compute_cache_key(&path, &name);
        dependencies.extend(key.map(|key| (name, key.hash_hex)));
    }
    dependencies.extend(
        unit.imported_modules.iter().map(|module| (module.module_path.clone(), module_artifact_content_hash(module))),
    );
    loader.compute_cache_key_with_deps(input, stem, &dependencies)
}

/// An executable's root unit may be split into several objects.
fn cached_root_objects(store: &CacheStore, key: &CacheKey, is_exe: bool) -> Option<Vec<Vec<u8>>> {
    if is_exe { store.get_objs(key) } else { Some(vec![std::fs::read(store.get_obj(key)?).ok()?]) }
}

fn cache_root_objects(store: &CacheStore, key: &CacheKey, objects: &[PathBuf], is_exe: bool) -> std::io::Result<()> {
    let objects = objects.iter().map(std::fs::read).collect::<Result<Vec<_>, _>>()?;
    match objects.as_slice() {
        [object] if !is_exe => store.put_obj(key, object).map(drop),
        objects => store.put_objs(key, objects).map(drop),
    }
}

fn write_root_objects(path: &Path, objects: &[Vec<u8>]) -> Option<Vec<PathBuf>> {
    objects
        .iter()
        .enumerate()
        .map(|(part, object)| {
            let path = codegen::llvm_ir::entry::part_object_path(path, part);
            std::fs::write(&path, object).ok().map(|()| path)
        })
        .collect()
}

fn module_artifact_content_hash(module: &ModuleArtifact) -> String {
    if let Some(path) = &module.artifact_path {
        if let Ok(bytes) = std::fs::read(path) {
            return crate::cache_store::Sha256::digest_hex(&bytes);
        }
    }
    if let Ok(bytes) = module.to_bytes() {
        return crate::cache_store::Sha256::digest_hex(&bytes);
    }
    format!("{:016x}", module.source_hash_fnv1a64)
}

fn split_shell_words(s: &str) -> Vec<String> {
    let mut words = Vec::new();
    let mut current = String::new();
    let mut in_single_quote = false;
    let mut in_double_quote = false;
    let mut escaped = false;

    for ch in s.chars() {
        if escaped {
            current.push(ch);
            escaped = false;
        } else if ch == '\\' && !in_single_quote {
            escaped = true;
        } else if ch == '\'' && !in_double_quote {
            in_single_quote = !in_single_quote;
        } else if ch == '"' && !in_single_quote {
            in_double_quote = !in_double_quote;
        } else if ch.is_whitespace() && !in_single_quote && !in_double_quote {
            if !current.is_empty() {
                words.push(current);
                current = String::new();
            }
        } else {
            current.push(ch);
        }
    }
    if !current.is_empty() {
        words.push(current);
    }
    words
}

/// The `SILVER_TEST_RUNNER` command (shell words) applied to `binary_path`.
fn env_runner_command(binary_path: &Path) -> Option<std::process::Command> {
    let runner = std::env::var("SILVER_TEST_RUNNER").ok()?;
    let mut parts = split_shell_words(&runner).into_iter();
    let mut cmd = std::process::Command::new(parts.next()?);
    cmd.args(parts);
    cmd.arg(binary_path);
    Some(cmd)
}

/// The architecture of a Linux-style target triple when this host cannot
/// execute it directly (normalized to the `qemu-<arch>` spelling).
fn foreign_target_arch(target: Option<&str>) -> Option<&'static str> {
    let arch = match target?.split('-').next()? {
        "x86_64" | "amd64" => "x86_64",
        "aarch64" | "arm64" => "aarch64",
        _ => return None,
    };
    (arch != std::env::consts::ARCH).then_some(arch)
}

fn build_target_runner_command(
    binary_path: &Path,
    target: Option<&str>,
) -> Result<std::process::Command, String> {
    // WebAssembly modules need a wasm runtime. Node (with WASI support) is the
    // default; SILVER_TEST_RUNNER overrides (e.g. 'wasmtime run --dir .').
    if crate::codegen::abi::target_is_wasm(target) {
        if let Some(cmd) = env_runner_command(binary_path) {
            return Ok(cmd);
        }
        if crate::link::command_exists("node") {
            // Node's bare `node file.wasm` path treats the module as an ESM
            // import and cannot resolve WASI imports, so run through a small
            // shim that instantiates the module with a preview1 WASI context
            // (args, env, and the working directory preopened as `.`).
            let shim = wasm_runner_shim_path()?;
            let mut cmd = std::process::Command::new("node");
            cmd.arg("--no-warnings");
            cmd.arg(shim);
            cmd.arg(binary_path);
            return Ok(cmd);
        }
        return Err(
            "cannot execute WebAssembly module without a runtime; install node or set SILVER_TEST_RUNNER (e.g. 'wasmtime run --dir .')".to_string(),
        );
    }
    if crate::codegen::abi::target_is_windows(target) && !cfg!(target_os = "windows") {
        if let Some(cmd) = env_runner_command(binary_path) {
            return Ok(cmd);
        }
        if let Ok(wine) = std::env::var("WINE") {
            let mut parts = split_shell_words(&wine).into_iter();
            if let Some(prog) = parts.next() {
                let mut cmd = std::process::Command::new(prog);
                cmd.args(parts);
                cmd.arg(binary_path);
                return Ok(cmd);
            }
        }
        return Err(
            "cannot execute Windows binary on non-Windows host without runner; set SILVER_TEST_RUNNER (e.g. 'wine64') or WINE".to_string(),
        );
    }
    // A Linux binary for another architecture runs under qemu user mode.
    if let Some(arch) = foreign_target_arch(target) {
        if let Some(cmd) = env_runner_command(binary_path) {
            return Ok(cmd);
        }
        let qemu = format!("qemu-{arch}");
        if crate::link::command_exists(&qemu) {
            let mut cmd = std::process::Command::new(qemu);
            cmd.arg(binary_path);
            return Ok(cmd);
        }
        return Err(format!(
            "cannot execute {arch} binary on this host; install {qemu} (qemu user mode) or set SILVER_TEST_RUNNER"
        ));
    }
    Ok(std::process::Command::new(binary_path))
}

/// JS shim used to run WASI modules under node. `node file.wasm` alone does
/// not work (node treats the argument as an ES module and fails to resolve
/// `wasi_snapshot_preview1`), so the driver runs this instead. Written once to
/// the system temp dir and reused.
const WASM_RUNNER_SHIM: &str = r#"import { readFileSync } from 'node:fs';
import { WASI } from 'node:wasi';
import { argv, exit } from 'node:process';
const file = argv[2];
const wasi = new WASI({
  version: 'preview1',
  args: argv.slice(2),
  env: process.env,
  preopens: { '.': process.cwd() },
});
const bytes = readFileSync(file);
const wasm = await WebAssembly.compile(bytes);
const instance = await WebAssembly.instantiate(wasm, wasi.getImportObject());
exit(wasi.start(instance) ?? 0);
"#;

fn wasm_runner_shim_path() -> Result<PathBuf, String> {
    let dir = std::env::temp_dir();
    let path = dir.join("silver-wasm-run.mjs");
    let needs_write = std::fs::read_to_string(&path)
        .map(|existing| existing != WASM_RUNNER_SHIM)
        .unwrap_or(true);
    if needs_write {
        std::fs::write(&path, WASM_RUNNER_SHIM)
            .map_err(|e| format!("failed to write wasm runner shim to {}: {e}", path.display()))?;
    }
    Ok(path)
}

fn collect_dependency_link_artifacts(
    loader: &ModuleLoader,
    roots: &[ModuleArtifact],
    plan: &CompilePlan,
    shared: bool,
) -> Result<Vec<PathBuf>, String> {
    let closure = loader.resolve_module_closure(roots)?;
    let mut paths = Vec::new();
    for module in closure {
        if let Some(error) = frontend::artifact_compatibility_error(&module, plan.target.as_deref()) {
            return Err(error);
        }
        let path = if shared {
            module.shared_library_path()
        } else {
            module.static_library_path()
        };
        let Some(path) = path else {
            continue;
        };
        if !paths.contains(&path) {
            paths.push(path);
        }
    }
    Ok(paths)
}

/// Execute the full compile pipeline for a parsed CLI.
pub fn run(cli: Cli) {
    if cli.init {
        let package = run_init(&cli).unwrap_or_else(|error| fail(error));
        println!("Created package `{}` in {}", package.name, package.root.display());
        return;
    }
    if cli.test_mode {
        return run_tests(cli);
    }
    if cli.init_name.is_some() {
        fail("`--name` is only valid with `init`");
    }
    let plan = derive_plan(cli).unwrap_or_else(|error| fail(error));
    if plan.verbose || env::var_os("AGC_VERBOSE").is_some() {
        eprintln!("{}", plan.describe_for_driver());
        plan.inputs.iter().for_each(|input| eprintln!("  input: {}", input.display()));
        eprintln!("  --root {}", plan.package_root.display());
        plan.include_dirs.iter().for_each(|dir| eprintln!("  -I {}", dir.display()));
        plan.defines.iter().for_each(|define| eprintln!("  -D {define}"));
        plan.lib_dirs.iter().for_each(|dir| eprintln!("  -L {}", dir.display()));
        plan.libs.iter().for_each(|lib| eprintln!("  -l {lib}"));
    }
    if plan.dry_run || env::var_os("AGC_DRY_RUN").is_some() {
        println!("{}", plan.describe_for_driver());
        return;
    }
    if plan.clean || plan.cache_info || plan.cache_prune.is_some() {
        manage_cache(&plan);
        if plan.inputs.is_empty() {
            return;
        }
    }
    if let Some(target) = plan.target.as_deref()
        && matches!(plan.emit, EmitKind::Exe | EmitKind::Obj | EmitKind::Asm | EmitKind::LlvmIr)
    {
        validate_target_triple_with_help(target).unwrap_or_else(|error| fail(error));
    }
    match plan.emit {
        EmitKind::Tokens => dump(&plan, |source| {
            let tokens = lexer::lex(source).unwrap_or_else(|errors| {
                for error in errors {
                    let message = format!("{:?}", error.kind);
                    eprintln!("{}", diagnostics::render(error.span, &message, diagnostics::Severity::Error));
                }
                fail("the input has lexer errors")
            });
            for token in tokens {
                println!("{:?} [{}..{}] {}", token.kind, token.span.start, token.span.end, token.text);
            }
        }),
        EmitKind::Ast => dump(&plan, |source| {
            let ast = parser::parse_source(source, 0).unwrap_or_else(|errors| {
                errors.iter().for_each(|error| eprintln!("{}", error.render()));
                let ast = parser::parse_recovering(source, 0);
                if ast.items.is_empty() {
                    std::process::exit(2);
                }
                eprintln!("agc: continuing with partial parse...");
                ast
            });
            println!("{ast:#?}");
        }),
        _ => compile(plan),
    }
}

/// Prints one representation of every input.
fn dump(plan: &CompilePlan, print: impl Fn(&str)) {
    for input in &plan.inputs {
        if plan.inputs.len() > 1 {
            println!("== {} ==", input.display());
        }
        print(&read_input_source(input));
    }
}

/// `--clean`, `--cache-info` and `--cache-prune`. A cache that cannot be
/// managed does not stop a build.
fn manage_cache(plan: &CompilePlan) {
    let store = match &plan.cache_dir {
        Some(dir) => CacheStore::with_dir(dir.clone()),
        None => CacheStore::new(),
    };
    let store = match store {
        Ok(store) => store,
        Err(error) => return eprintln!("agc: warning: failed to open the build cache ({error})"),
    };
    let root = store.root_dir().display();
    let mb = |bytes: u64| bytes as f64 / (1024.0 * 1024.0);
    if plan.clean {
        match std::fs::remove_dir_all(store.root_dir()).and_then(|()| store.ensure_dirs()) {
            Ok(()) if plan.verbose => eprintln!("agc: cleaned cache directory {root}"),
            Ok(()) => {}
            Err(error) => eprintln!("agc: warning: failed to clean cache directory {root} ({error})"),
        }
    }
    if plan.cache_info {
        match store.stats() {
            Ok(stats) => {
                println!("{}", "=== Silver Compiler Cache ===".bold().cyan());
                println!("  {:<18} {root}", "Location:".bold());
                let size = mb(stats.total_bytes);
                println!("  {:<18} {} files ({size:.2} MB)", "Total Size:".bold(), stats.total_files.bold());
                let metadata = stats.agm_bytes as f64 / 1024.0;
                println!("    • {:<14} {} files ({metadata:.1} KB)", "Metadata (.agm):", stats.agm_count);
                println!("    • {:<14} {} files ({:.2} MB)", "Objects (.o):", stats.obj_count, mb(stats.obj_bytes));
                if let Some(oldest) = stats.oldest_entry_age_secs {
                    println!("  {:<18} {} hours ago", "Oldest entry:".dimmed(), oldest / 3600);
                }
            }
            Err(error) => eprintln!("agc: error reading cache statistics: {error}"),
        }
    }
    if let Some(size) = &plan.cache_prune {
        let limit = crate::cache_store::parse_size_to_bytes(size).unwrap_or(500 * 1024 * 1024);
        match store.prune_to_max_size(limit) {
            Ok((deleted, freed)) => eprintln!("agc: pruned {deleted} files, freed {:.2} MB", mb(freed)),
            Err(error) => eprintln!("agc: error pruning cache: {error}"),
        }
    }
}

/// What linking needs besides the root objects.
#[derive(Default)]
struct LinkInputs {
    artifacts: Vec<PathBuf>,
    native_libs: Vec<String>,
    lib_dirs: Vec<PathBuf>,
}

impl LinkInputs {
    fn add(&mut self, unit: &frontend::Frontend, loader: &ModuleLoader, plan: &CompilePlan) {
        let libs = collect_program_link_libraries(&unit.program).unwrap_or_else(|error| {
            eprintln!("{}", diagnostics::render(error.span, &error.message, diagnostics::Severity::Error));
            std::process::exit(2)
        });
        extend_unique_libs(&mut self.native_libs, &unit.link_libs);
        extend_unique_libs(&mut self.native_libs, &libs);
        for module in &unit.imported_modules {
            extend_unique_libs(&mut self.native_libs, &module.native_libs);
            for path in module.native_lib_paths.iter().map(PathBuf::from) {
                if !self.lib_dirs.contains(&path) {
                    self.lib_dirs.push(path);
                }
            }
        }
        let artifacts = collect_dependency_link_artifacts(loader, &unit.imported_modules, plan, plan.shared)
            .unwrap_or_else(|error| fail(error));
        for path in artifacts {
            if !self.artifacts.contains(&path) {
                self.artifacts.push(path);
            }
        }
    }
}

/// A directory for the objects of one executable, removed with the value.
struct TempDir(PathBuf);

impl TempDir {
    fn new() -> Self {
        let nonce = SystemTime::now().duration_since(UNIX_EPOCH).map_or(0, |time| time.as_nanos());
        let dir = env::temp_dir().join(format!("agc-exe-{}-{nonce}", std::process::id()));
        if let Err(error) = std::fs::create_dir_all(&dir) {
            fail(format_args!("failed to create temp dir {}: {error}", dir.display()));
        }
        Self(dir)
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn compile(mut plan: CompilePlan) {
    let builds_objects = matches!(plan.emit, EmitKind::Exe | EmitKind::Obj);
    // Verbose and graph output describe frontend work that a reused build
    // skips, so those builds always run in full.
    let may_reuse = !plan.no_cache && builds_objects && !plan.verbose && !plan.show_graph;
    if may_reuse {
        // Loader construction probes package import paths, so the recording
        // starts before it.
        crate::build_record::begin();
    }
    let loader = build_module_loader(&plan);
    profiler::install(profiler::Profiler::new(plan.profile, plan.profile && plan.verbose));
    let manifest_key = may_reuse.then(|| build_manifest_key(&plan, &loader)).flatten();
    let is_exe = plan.emit == EmitKind::Exe;
    let reused = manifest_key
        .as_ref()
        // The type audit reports while compiling, so it never reuses a build.
        .filter(|_| env::var_os("SILVER_TYPE_AUDIT").is_none())
        .zip(loader.cache_store.as_deref())
        .and_then(|(key, store)| {
            profiler::phase("build manifest", || {
                BuildManifest::load_current(store, key, |root| cached_root_objects(store, root, is_exe))
            })
        });
    if reused.is_some() || manifest_key.is_none() {
        let _ = crate::build_record::finish();
    }

    // A reused build compiles nothing, so it needs no module graph.
    let graph = if reused.is_some() {
        DependencyGraph::default()
    } else {
        DependencyGraph::build(&loader, &plan.inputs).unwrap_or_else(|_| std::process::exit(2))
    };
    if plan.show_graph || plan.verbose {
        graph.display_graph();
    }
    let inputs: Vec<PathBuf> = plan.inputs.iter().map(|input| canonical(input)).collect();
    let dependencies = graph.nodes.values().filter(|node| !inputs.contains(&canonical(&node.source_path))).count();
    let own_steps = if builds_objects { plan.inputs.len() } else { 0 };
    // Only the parallel executor reports dependency progress; without it the
    // progress tree would show every dependency as waiting for the whole build.
    let executor_store = loader.cache_store.as_ref().filter(|_| !plan.no_cache && reused.is_none() && builds_objects);
    let progress = std::sync::Arc::new(crate::build_graph::BuildProgress::new(
        &graph,
        &plan.inputs,
        dependencies + own_steps + usize::from(is_exe),
        plan.progress,
        plan.verbose,
        executor_store.is_some(),
    ));
    let mut counts = BuildCounts::default();
    if let Some(store) = executor_store {
        let executor = crate::build_graph::ParallelGraphExecutor::new(
            &graph,
            &loader,
            store,
            plan.jobs,
            Some(progress.clone()),
            &plan.inputs,
        );
        let report = executor.execute().unwrap_or_else(|errors| {
            errors.iter().for_each(|error| eprintln!("agc: {error}"));
            std::process::exit(2)
        });
        counts = BuildCounts { cached: report.cache_hits, compiled: report.compiled_modules };
    }

    let temp_dir = is_exe.then(TempDir::new);
    let mut link =
        LinkInputs { native_libs: plan.libs.clone(), lib_dirs: plan.lib_dirs.clone(), ..LinkInputs::default() };
    let mut objects: Vec<PathBuf> = Vec::new();
    if let Some(reused) = reused {
        let manifest = reused.manifest;
        manifest.diagnostics.iter().for_each(|diagnostic| eprintln!("{diagnostic}"));
        for (index, object) in reused.root_objects.iter().enumerate() {
            let path = match &temp_dir {
                Some(dir) => dir.0.join(format!("root{index}.{}", exe_object_extension(plan.target.as_deref()))),
                // An obj build has a single root object.
                None => plan.output.clone(),
            };
            if let Err(error) = std::fs::write(&path, object) {
                fail(format_args!("failed to write {}: {error}", path.display()));
            }
            objects.push(path);
        }
        counts.cached += manifest.root_objects.len();
        link = LinkInputs {
            artifacts: manifest.dependency_artifacts,
            native_libs: manifest.native_libs,
            lib_dirs: manifest.lib_dirs,
        };
    } else {
        let mut root_keys = Vec::new();
        for input in &plan.inputs {
            compile_input(
                input,
                &plan,
                &loader,
                &graph,
                &progress,
                temp_dir.as_ref().map(|dir| dir.0.as_path()),
                &mut link,
                &mut objects,
                &mut root_keys,
                &mut counts,
            );
        }
        if let (Some(key), Some(store)) = (&manifest_key, &loader.cache_store)
            && let Some(recording) = crate::build_record::finish()
            && root_keys.len() == plan.inputs.len()
        {
            let manifest = BuildManifest {
                inputs: recording.inputs,
                root_objects: root_keys,
                dependency_artifacts: link.artifacts.clone(),
                native_libs: link.native_libs.clone(),
                lib_dirs: link.lib_dirs.clone(),
                diagnostics: recording.diagnostics,
            };
            // A manifest that cannot be stored only costs the next build its
            // shortcut.
            if let Some(bytes) = manifest.encode() {
                let _ = store.put_manifest(key, &bytes);
            }
        }
        counts.compiled += plan.inputs.len();
    }
    plan.lib_dirs = link.lib_dirs;

    if is_exe {
        if objects.is_empty() {
            fail("no object files to link");
        }
        progress.on_link(&plan.output);
        profiler::phase("link", || link_exe(&plan, &objects, &link.artifacts, &link.native_libs))
            .unwrap_or_else(|error| fail(error));
        progress.on_complete(graph.nodes.len(), &graph.total_codegen_elements(), counts.cached, counts.compiled);
        drop(temp_dir);
        if plan.run_mode {
            run_output(&plan);
        }
    }
    profiler::print_report();
}

#[derive(Default)]
struct BuildCounts {
    cached: usize,
    compiled: usize,
}

/// Compiles one input to what the plan emits, up to linking.
#[expect(clippy::too_many_arguments, reason = "the results accumulate over the inputs")]
fn compile_input(
    input: &Path,
    plan: &CompilePlan,
    loader: &ModuleLoader,
    graph: &DependencyGraph,
    progress: &crate::build_graph::BuildProgress,
    temp_dir: Option<&Path>,
    link: &mut LinkInputs,
    exe_objects: &mut Vec<PathBuf>,
    root_keys: &mut Vec<String>,
    counts: &mut BuildCounts,
) {
    let source = profiler::phase("read source", || read_input_source(input));
    let is_module = plan.emit == EmitKind::Module;
    let options = frontend::FrontendOptions {
        entry_import: plan.package_target_kind != Some(package::TargetKind::Lib) && !is_module,
        module: is_module,
        test_harness: plan.test_harness,
        warnings: plan.warning_config,
        tooling: None,
    };
    let mut unit = frontend::analyze(input, &source, loader, &options);
    for diagnostic in &unit.diagnostics {
        if diagnostic.is_error() {
            eprintln!("{}", diagnostic.render());
        } else {
            crate::build_record::emit_diagnostic(diagnostic.render());
        }
    }
    if unit.has_errors() {
        std::process::exit(2);
    }
    if plan.emit == EmitKind::Check {
        if plan.verbose {
            eprintln!("agc: check passed for {}", input.display());
        }
        return;
    }
    link.add(&unit, loader, plan);
    if is_module {
        unit.export_own_items(false);
    }
    // After monomorphization: instantiated generic bodies reference items no
    // earlier scan can see (imported templates arrive bodiless).
    if plan.tree_shake {
        let before = unit.program.items.len();
        let pruned = profiler::phase("tree-shake", || {
            let file = Some(unit.file);
            semantic::tree_shake::eliminate_dead_ast_items(&mut unit.program, file, is_module, &unit.monomorphs)
        });
        if plan.verbose {
            let after = unit.program.items.len();
            eprintln!("agc: tree-shaking eliminated {pruned} unused items ({before} -> {after})");
        }
    }

    let options = CodegenOptions {
        target: plan.target.as_deref(),
        opt_level: plan.opt_level.as_deref(),
        debug_info: plan.debug_info,
        leak_check: plan.leak_check,
        sanitize: SanitizeConfig { address: plan.sanitize_address, leak: plan.sanitize_leak },
        emit_bt_tables: true,
        inline_global_owner: None,
        split: false,
    };
    let mut table = std::mem::take(&mut unit.symbol_table);
    let artifact = is_module.then(|| {
        let code = ModuleCodeArtifacts { has_static_library: !plan.shared, has_shared_library: plan.shared };
        let names = (module_name_from_path(input), module_path_from_source_path(plan, input));
        unit.publish(names, (input, &source), plan.target.as_deref(), code, link.native_libs.clone())
    });
    let codegen = |options| CodegenInput {
        program: &unit.program,
        imported_modules: &unit.imported_modules,
        ownership: &unit.init_plan,
        source: (input, &source),
        options,
    };

    if let Some(artifact) = artifact {
        let bytes = artifact
            .to_bytes()
            .unwrap_or_else(|error| fail(format_args!("failed to encode module artifact: {error}")));
        if let Err(error) = std::fs::write(&plan.output, bytes) {
            fail(format_args!("failed to write {}: {error}", plan.output.display()));
        }
        let output = module_binary_output_path(&plan.output, plan.shared, plan.target.as_deref());
        let object = if plan.shared { plan.output.with_extension("module.tmp.o") } else { output.clone() };
        // Only a shared library is linked here, so only it needs the
        // process-global backtrace tables.
        let input = codegen(CodegenOptions { emit_bt_tables: plan.shared, ..options });
        LlvmIrGenerator::emit_file(&input, &mut table, FileType::Object, &object)
            .unwrap_or_else(|error| fail_codegen(&error));
        if plan.shared {
            link_shared_module(plan, &object, &output, &link.artifacts, &link.native_libs)
                .unwrap_or_else(|error| fail(error));
            let _ = std::fs::remove_file(&object);
        }
        return;
    }

    table.touch_phase(CompilerPhase::Codegen, "LLVM codegen");
    table.record_program_symbols(&unit.program, CompilerPhase::Codegen);
    profiler::begin_phase("codegen");
    match plan.emit {
        EmitKind::LlvmIr => {
            let ir = LlvmIrGenerator::generate_ir(&codegen(options), &mut table)
                .unwrap_or_else(|error| fail_codegen(&error));
            let ir = apply_llvm_target_metadata(ir, plan.target.as_deref());
            let written = if plan.output.as_os_str() == "-" {
                std::io::Write::write_all(&mut std::io::stdout().lock(), ir.as_bytes())
            } else {
                std::fs::write(&plan.output, ir)
            };
            if let Err(error) = written {
                fail(format_args!("failed to write {}: {error}", plan.output.display()));
            }
        }
        EmitKind::Asm => {
            LlvmIrGenerator::emit_file(&codegen(options), &mut table, FileType::Assembly, &plan.output)
                .unwrap_or_else(|error| fail_codegen(&error));
        }
        _ => {
            let stem = input.file_stem().and_then(|stem| stem.to_str()).unwrap_or("input");
            let is_exe = plan.emit == EmitKind::Exe;
            let object = match temp_dir {
                Some(dir) => dir.join(format!("{stem}.{}", exe_object_extension(plan.target.as_deref()))),
                None => plan.output.clone(),
            };
            let elements = crate::build_graph::CodegenElements::from_program(&unit.program);
            let store = loader.cache_store.as_ref().filter(|_| !plan.no_cache);
            let key = store.and_then(|_| root_cache_key(plan, loader, graph, &unit, input, stem));
            let cached = store.zip(key.as_ref()).and_then(|(store, key)| {
                write_root_objects(&object, &cached_root_objects(store, key, is_exe)?)
            });
            let objects = if let Some(objects) = cached {
                counts.cached += 1;
                root_keys.extend(key.map(|key| key.hash_hex));
                progress.on_finish(stem, &elements, true, std::time::Duration::ZERO);
                objects
            } else {
                progress.on_start(stem, &elements);
                let started = std::time::Instant::now();
                let input = codegen(CodegenOptions { split: is_exe, ..options });
                let objects = LlvmIrGenerator::emit_file(&input, &mut table, FileType::Object, &object)
                    .unwrap_or_else(|error| {
                        progress.on_fail(stem);
                        fail_codegen(&error)
                    });
                progress.on_finish(stem, &elements, false, started.elapsed());
                if let Some((store, key)) = store.zip(key)
                    && cache_root_objects(store, &key, &objects, is_exe).is_ok()
                {
                    root_keys.push(key.hash_hex);
                }
                counts.compiled += 1;
                objects
            };
            if is_exe {
                exe_objects.extend(objects);
            }
        }
    }
    profiler::end_phase("codegen");
    if plan.verbose {
        eprintln!("agc: symbol table [{}]: {}", input.display(), table.summary_line());
    }
}

/// Runs the linked executable and exits with its status.
fn run_output(plan: &CompilePlan) -> ! {
    let finish = |code: i32| -> ! {
        if plan.auto_output {
            let _ = std::fs::remove_file(&plan.output);
        }
        std::process::exit(code)
    };
    let mut command = build_target_runner_command(&plan.output, plan.target.as_deref()).unwrap_or_else(|error| {
        eprintln!("agc: {}: {error}", "error".red().bold());
        finish(1)
    });
    command.args(&plan.run_args);
    let sanitized = plan.sanitize_address || plan.sanitize_leak;
    let status = if sanitized {
        let detect = format!("detect_leaks={}:symbolize=1", u8::from(plan.sanitize_leak));
        let options = match env::var("ASAN_OPTIONS") {
            Ok(existing) if !existing.is_empty() => format!("{existing}:{detect}"),
            _ => detect,
        };
        command.env("ASAN_OPTIONS", options);
        crate::sanitizer_report::run(command, plan.verbose)
    } else {
        command.status()
    };
    match status {
        Ok(status) => finish(status.code().unwrap_or(1)),
        Err(error) => {
            eprintln!("agc: {}: failed to execute {}: {error}", "error".red().bold(), plan.output.display());
            finish(1)
        }
    }
}

fn run_init(cli: &Cli) -> Result<package::InitializedPackage, String> {
    let target_dir = match cli.inputs.as_slice() {
        [] => env::current_dir()
            .map_err(|error| format!("failed to determine current directory: {error}"))?,
        [target_dir] => target_dir.clone(),
        _ => return Err("`init` accepts at most one target directory".to_string()),
    };
    package::initialize_package(&target_dir, cli.init_name.as_deref())
}

#[derive(Debug, Clone)]
struct TestTarget {
    name: String,
    path: PathBuf,
    is_source_test: bool,
    /// Resolved manifest `sanitize` default; CLI flags apply after it.
    sanitize: Option<String>,
}

#[derive(Debug)]
struct TestExecutionResult {
    name: String,
    passed: bool,
    duration: std::time::Duration,
    error_message: Option<String>,
    output: String,
}

fn expected_exit_code(_test_path: &Path, content: &str) -> i32 {
    for line in content.lines() {
        let trimmed = line.trim();
        if let Some(rest) = trimmed.strip_prefix("//") {
            let rest = rest.trim();
            if let Some(code_str) = rest
                .strip_prefix("expected_exit:")
                .or_else(|| rest.strip_prefix("expected_exit ="))
                .or_else(|| rest.strip_prefix("exit:"))
            {
                if let Ok(code) = code_str.trim().parse::<i32>() {
                    return code;
                }
            }
        }
    }

    0
}

fn test_specific_flags(_test_path: &Path, content: &str) -> Vec<String> {
    let mut flags = Vec::new();
    for line in content.lines() {
        let trimmed = line.trim();
        if let Some(rest) = trimmed.strip_prefix("//") {
            let rest = rest.trim();
            if let Some(f_str) = rest
                .strip_prefix("compile_flags:")
                .or_else(|| rest.strip_prefix("flags:"))
            {
                for part in f_str.split_whitespace() {
                    flags.push(part.to_string());
                }
            }
        }
    }
    flags
}

fn scan_dir_for_ag_files(dir: &Path, acc: &mut Vec<PathBuf>) {
    if let Ok(entries) = std::fs::read_dir(dir) {
        for entry in entries.flatten() {
            let path = entry.path();
            if path.is_dir() {
                scan_dir_for_ag_files(&path, acc);
            } else if path.is_file() && path.extension().and_then(|e| e.to_str()) == Some("ag") {
                acc.push(path);
            }
        }
    }
}

fn discover_tests(cli: &Cli) -> Result<Vec<TestTarget>, String> {
    let mut targets = Vec::new();
    let current_dir = env::current_dir()
        .map_err(|e| format!("failed to determine current directory: {e}"))?;
    let root_dir = cli.root.clone().unwrap_or(current_dir);

    let mut explicit_ag_inputs = Vec::new();
    let mut filter_terms = Vec::new();

    for input in &cli.inputs {
        if input.extension().and_then(|e| e.to_str()) == Some("ag") && input.is_file() {
            explicit_ag_inputs.push(input.clone());
        } else if let Some(s) = input.to_str() {
            filter_terms.push(s.to_string());
        }
    }

    if !explicit_ag_inputs.is_empty() {
        for path in explicit_ag_inputs {
            let is_source_test = std::fs::read_to_string(&path)
                .map(|s| s.contains("#[test]"))
                .unwrap_or(false);
            let stem = path
                .file_stem()
                .and_then(|s| s.to_str())
                .unwrap_or("test")
                .to_string();
            targets.push(TestTarget {
                name: stem,
                path,
                is_source_test,
                sanitize: None,
            });
        }
    } else {
        let manifest_path = root_dir.join(package::MANIFEST_FILE);
        let mut manifest_targets = std::collections::HashSet::new();
        // Package-level default for tests discovered outside `[[target]]`.
        let mut package_sanitize = None;

        if manifest_path.is_file() {
            if let Ok(mut resolver) = package::PackageResolver::new() {
                if let Ok(graph) = resolver.resolve(&manifest_path) {
                    package_sanitize = graph.package(graph.root()).and_then(|p| p.sanitize.clone());
                    if let Ok(resolved_tests) = graph.test_targets(graph.root()) {
                        for t in resolved_tests {
                            let canon = std::fs::canonicalize(&t.entry).unwrap_or_else(|_| t.entry.clone());
                            manifest_targets.insert(canon);
                            let is_source_test = std::fs::read_to_string(&t.entry)
                                .map(|s| s.contains("#[test]"))
                                .unwrap_or(false);
                            targets.push(TestTarget {
                                name: t.name,
                                path: t.entry,
                                is_source_test,
                                sanitize: t.sanitize,
                            });
                        }
                    }
                }
            }
        }

        let mut source_seen = manifest_targets;
        for t in &targets {
            if let Ok(canon) = std::fs::canonicalize(&t.path) {
                source_seen.insert(canon);
            }
        }

        let src_dir = root_dir.join("src");
        if src_dir.is_dir() {
            let mut src_files = Vec::new();
            scan_dir_for_ag_files(&src_dir, &mut src_files);
            for path in src_files {
                let canon = std::fs::canonicalize(&path).unwrap_or_else(|_| path.clone());
                if !source_seen.insert(canon) {
                    continue;
                }
                if let Ok(content) = std::fs::read_to_string(&path) {
                    if content.contains("#[test]") {
                        let name = path
                            .strip_prefix(&root_dir)
                            .unwrap_or(&path)
                            .display()
                            .to_string();
                        targets.push(TestTarget {
                            name,
                            path,
                            is_source_test: true,
                            sanitize: package_sanitize.clone(),
                        });
                    }
                }
            }
        }

        if let Ok(entries) = std::fs::read_dir(&root_dir) {
            for entry in entries.flatten() {
                let path = entry.path();
                if path.is_file() && path.extension().and_then(|e| e.to_str()) == Some("ag") {
                    let canon = std::fs::canonicalize(&path).unwrap_or_else(|_| path.clone());
                    if !source_seen.insert(canon) {
                        continue;
                    }
                    if let Ok(content) = std::fs::read_to_string(&path) {
                        if content.contains("#[test]") {
                            let stem = path
                                .file_stem()
                                .and_then(|s| s.to_str())
                                .unwrap_or("test")
                                .to_string();
                            targets.push(TestTarget {
                                name: stem,
                                path,
                                is_source_test: true,
                                sanitize: package_sanitize.clone(),
                            });
                        }
                    }
                }
            }
        }
    }

    if !filter_terms.is_empty() {
        targets.retain(|target| {
            filter_terms.iter().any(|term| {
                target.name.to_lowercase().contains(&term.to_lowercase())
                    || target.path.to_string_lossy().to_lowercase().contains(&term.to_lowercase())
            })
        });
    }

    targets.sort_by(|a, b| a.name.cmp(&b.name));
    Ok(targets)
}

fn execute_test(
    cli: &Cli,
    target: &TestTarget,
    agc_exe: &Path,
    temp_dir: &Path,
    index: usize,
) -> TestExecutionResult {
    let start = std::time::Instant::now();
    let mut temp_bin = temp_dir.join(format!("test_bin_{index}"));
    let target_is_windows = crate::codegen::abi::target_is_windows(cli.target.as_deref());
    if target_is_windows {
        temp_bin.set_extension("exe");
    }
    let content = std::fs::read_to_string(&target.path).unwrap_or_default();
    let expected_code = expected_exit_code(&target.path, &content);
    let extra_flags = test_specific_flags(&target.path, &content);

    let mut compile_cmd = std::process::Command::new(agc_exe);
    compile_cmd.arg(&target.path);
    compile_cmd.arg("-o");
    compile_cmd.arg(&temp_bin);
    compile_cmd.arg("--no-progress");
    if target.is_source_test {
        compile_cmd.arg("--test-harness");
    }

    if let Some(opt) = &cli.opt_level {
        compile_cmd.arg(format!("-O{opt}"));
    }
    if cli.leak_check {
        compile_cmd.arg("--leak-check");
    }
    // The child compiles a bare source path and never reads the manifest, so
    // pass the target's manifest default first; CLI flags then override it.
    if let Some(list) = target.sanitize.as_deref().filter(|list| !list.is_empty()) {
        compile_cmd.arg("--sanitize");
        compile_cmd.arg(list);
    }
    if !cli.ordered_sanitize_ops.is_empty() {
        for (enable, list) in &cli.ordered_sanitize_ops {
            compile_cmd.arg(if *enable {
                "--sanitize"
            } else {
                "--no-sanitize"
            });
            compile_cmd.arg(list);
        }
    } else {
        for san in &cli.sanitize_flags {
            compile_cmd.arg("--sanitize");
            compile_cmd.arg(san);
        }
        for nosan in &cli.no_sanitize_flags {
            compile_cmd.arg("--no-sanitize");
            compile_cmd.arg(nosan);
        }
    }
    if let Some(target_triple) = &cli.target {
        compile_cmd.arg("--target");
        compile_cmd.arg(target_triple);
    }
    if let Some(sysroot) = &cli.sysroot {
        compile_cmd.arg("--sysroot");
        compile_cmd.arg(sysroot);
    }
    if let Some(root) = &cli.root {
        compile_cmd.arg("--root");
        compile_cmd.arg(root);
    }
    for inc in &cli.include_dirs {
        compile_cmd.arg("-I");
        compile_cmd.arg(inc);
    }
    for def in &cli.defines {
        compile_cmd.arg("-D");
        compile_cmd.arg(def);
    }
    for lib_dir in &cli.lib_dirs {
        compile_cmd.arg("-L");
        compile_cmd.arg(lib_dir);
    }
    for lib in &cli.libs {
        compile_cmd.arg("-l");
        compile_cmd.arg(lib);
    }
    for cfg in &cli.cfg_flags {
        compile_cmd.arg("--cfg");
        compile_cmd.arg(cfg);
    }
    if cli.no_cache {
        compile_cmd.arg("--no-cache");
    }
    if let Some(cache_dir) = &cli.cache_dir {
        compile_cmd.arg("--cache-dir");
        compile_cmd.arg(cache_dir);
    }

    for flag in &extra_flags {
        compile_cmd.arg(flag);
    }

    let compile_output = match compile_cmd.output() {
        Ok(out) => out,
        Err(e) => {
            return TestExecutionResult {
                name: target.name.clone(),
                passed: false,
                duration: start.elapsed(),
                error_message: Some(format!("failed to spawn compiler: {e}")),
                output: String::new(),
            };
        }
    };

    if !compile_output.status.success() {
        let stderr = String::from_utf8_lossy(&compile_output.stderr).to_string();
        let stdout = String::from_utf8_lossy(&compile_output.stdout).to_string();
        let mut output = String::new();
        if !stdout.is_empty() {
            output.push_str(&stdout);
            if !stdout.ends_with('\n') {
                output.push('\n');
            }
        }
        if !stderr.is_empty() {
            output.push_str(&stderr);
        }
        return TestExecutionResult {
            name: target.name.clone(),
            passed: false,
            duration: start.elapsed(),
            error_message: Some("compilation failed".to_string()),
            output,
        };
    }

    let mut run_cmd = match build_target_runner_command(&temp_bin, cli.target.as_deref()) {
        Ok(cmd) => cmd,
        Err(err) => {
            let _ = std::fs::remove_file(&temp_bin);
            return TestExecutionResult {
                name: target.name.clone(),
                passed: false,
                duration: start.elapsed(),
                error_message: Some(err),
                output: String::new(),
            };
        }
    };
    run_cmd.args(&cli.run_args);

    let run_output = match run_cmd.output() {
        Ok(out) => out,
        Err(e) => {
            let _ = std::fs::remove_file(&temp_bin);
            return TestExecutionResult {
                name: target.name.clone(),
                passed: false,
                duration: start.elapsed(),
                error_message: Some(format!("failed to execute test binary: {e}")),
                output: String::new(),
            };
        }
    };

    let _ = std::fs::remove_file(&temp_bin);

    let stdout = String::from_utf8_lossy(&run_output.stdout).to_string();
    let stderr = String::from_utf8_lossy(&run_output.stderr).to_string();
    let mut output = String::new();
    if !stdout.is_empty() {
        output.push_str(&stdout);
        if !stdout.ends_with('\n') {
            output.push('\n');
        }
    }
    if !stderr.is_empty() {
        output.push_str(&stderr);
    }

    #[cfg(unix)]
    let actual_code = {
        use std::os::unix::process::ExitStatusExt;
        run_output
            .status
            .code()
            .unwrap_or_else(|| run_output.status.signal().map(|s| 128 + s).unwrap_or(-1))
    };
    #[cfg(not(unix))]
    let actual_code = run_output.status.code().unwrap_or(-1);
    let mut passed = actual_code == expected_code;
    let mut error_message = None;

    if !passed {
        error_message = Some(format!(
            "exited with code {actual_code}, expected {expected_code}"
        ));
    } else {
        let stem = target.path.file_stem().and_then(|s| s.to_str()).unwrap_or("");
        if stem == "backtrace_test" && (!stderr.contains("level3") || !stderr.contains("args: x=")) {
            passed = false;
            error_message = Some("backtrace_test stderr missing expected frame markers".to_string());
        } else if stem == "assert_fail_test" && !stderr.contains("assertion failed") {
            passed = false;
            error_message = Some("assert_fail_test stderr missing 'assertion failed'".to_string());
        }
    }

    TestExecutionResult {
        name: target.name.clone(),
        passed,
        duration: start.elapsed(),
        error_message,
        output,
    }
}

fn run_tests(cli: Cli) {
    let targets = match discover_tests(&cli) {
        Ok(t) => t,
        Err(e) => {
            eprintln!("agc: {}: {e}", "error".red().bold());
            std::process::exit(1);
        }
    };

    if targets.is_empty() {
        eprintln!("agc: {}: no tests found", "error".red().bold());
        std::process::exit(1);
    }

    let agc_exe = env::current_exe().unwrap_or_else(|_| PathBuf::from("agc"));
    let temp_root = env::temp_dir().join(format!(
        "agc-tests-{}-{}",
        std::process::id(),
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map(|d| d.as_nanos())
            .unwrap_or(0)
    ));
    let _ = std::fs::create_dir_all(&temp_root);

    let count = targets.len();
    println!("\nrunning {count} test{}", if count == 1 { "" } else { "s" });

    let overall_start = std::time::Instant::now();
    let mut passed_count = 0;
    let mut failed_count = 0;
    let mut failures: Vec<(String, String)> = Vec::new();

    let jobs = if cli.jobs == 0 {
        std::thread::available_parallelism().map(|n| n.get()).unwrap_or(4)
    } else {
        cli.jobs
    };

    if jobs <= 1 || targets.len() <= 1 {
        for (i, target) in targets.iter().enumerate() {
            let res = execute_test(&cli, target, &agc_exe, &temp_root, i);
            if cli.nocapture && !res.output.is_empty() {
                print!("{}", res.output);
            }
            let ms = res.duration.as_millis();
            if res.passed {
                passed_count += 1;
                println!("test {} ... {} ({} ms)", res.name, "ok".green(), ms);
            } else {
                failed_count += 1;
                let msg = res.error_message.as_deref().unwrap_or("failed");
                println!("test {} ... {} ({msg})", res.name, "FAILED".red().bold());
                failures.push((res.name, res.output));
            }
        }
    } else {
        use rayon::prelude::*;
        let pool = rayon::ThreadPoolBuilder::new()
            .num_threads(jobs)
            .build()
            .unwrap_or_else(|_| rayon::ThreadPoolBuilder::new().num_threads(1).build().unwrap());

        let results: Vec<TestExecutionResult> = pool.install(|| {
            targets
                .par_iter()
                .enumerate()
                .map(|(i, target)| execute_test(&cli, target, &agc_exe, &temp_root, i))
                .collect()
        });

        for res in results {
            if cli.nocapture && !res.output.is_empty() {
                print!("{}", res.output);
            }
            let ms = res.duration.as_millis();
            if res.passed {
                passed_count += 1;
                println!("test {} ... {} ({} ms)", res.name, "ok".green(), ms);
            } else {
                failed_count += 1;
                let msg = res.error_message.as_deref().unwrap_or("failed");
                println!("test {} ... {} ({msg})", res.name, "FAILED".red().bold());
                failures.push((res.name, res.output));
            }
        }
    }

    let _ = std::fs::remove_dir_all(&temp_root);

    let total_secs = overall_start.elapsed().as_secs_f64();

    if !failures.is_empty() {
        println!("\nfailures:\n");
        for (name, output) in &failures {
            println!("---- {name} stdout/stderr ----");
            if output.is_empty() {
                println!("<no output>");
            } else {
                println!("{output}");
            }
        }
        println!("failures:");
        for (name, _) in &failures {
            println!("    {name}");
        }
        println!(
            "\ntest result: {}. {passed_count} passed; {failed_count} failed; finished in {total_secs:.2}s\n",
            "FAILED".red().bold()
        );
        std::process::exit(1);
    } else {
        println!(
            "\ntest result: {}. {passed_count} passed; 0 failed; finished in {total_secs:.2}s\n",
            "ok".green()
        );
        std::process::exit(0);
    }
}

#[allow(dead_code)]
fn _is_ag_file(path: &Path) -> bool {
    path.extension().and_then(|e| e.to_str()) == Some("ag")
}

pub(crate) fn run_semantic_hooks(
    program: &mut parser::Program,
    symbol_table: &mut CompilerSymbolTable,
    imported_modules: &[ModuleArtifact],
) -> Vec<semantic::analyzer::SemanticError> {
    let mut analyzer = Analyzer::new();
    analyzer.inject_imported_modules(imported_modules);
    let mut comptime_cast_hook = ComptimeCastHook::new();
    let mut hooks: [&mut dyn SemanticAnalyzerHook; 1] = [&mut comptime_cast_hook];
    analyzer.analyze_program_with_hooks_and_table(program, &mut hooks, symbol_table)
}

fn apply_llvm_target_metadata(ir: String, target: Option<&str>) -> String {
    let Some(target) = target else {
        return ir;
    };
    if ir.contains("target triple =") {
        return ir;
    }
    let escaped_target = target.replace('\\', "\\\\").replace('"', "\\\"");
    if let Some(first_newline) = ir.find('\n') {
        let (first_line, rest) = ir.split_at(first_newline + 1);
        format!("{first_line}target triple = \"{escaped_target}\"\n{rest}")
    } else {
        format!("target triple = \"{escaped_target}\"\n{ir}")
    }
}

fn validate_target_triple_with_help(target: &str) -> Result<(), String> {
    Target::initialize_all(&InitializationConfig::default());
    let triple = TargetTriple::create(target);
    if Target::from_triple(&triple).is_ok() {
        return Ok(());
    }

    let host = TargetMachine::get_default_triple();
    let host = host.as_str().to_str().unwrap_or("<unknown>");
    let available = list_available_llvm_targets();
    let available_text = if available.is_empty() {
        "  - <none>".to_string()
    } else {
        format!("  - {}", available.join("\n  - "))
    };
    Err(format!(
        "unknown target triple `{target}`.\n\
         host triple: `{host}`\n\
         available LLVM targets:\n{available_text}"
    ))
}

fn list_available_llvm_targets() -> Vec<String> {
    let mut out = Vec::new();
    let mut current = Target::get_first();
    while let Some(target) = current {
        let name = target.get_name().to_str().unwrap_or("<invalid>");
        let desc = target.get_description().to_str().unwrap_or("");
        if desc.is_empty() {
            out.push(name.to_string());
        } else {
            out.push(format!("{name} ({desc})"));
        }
        current = target.get_next();
    }
    out.sort();
    out
}

#[cfg(test)]
mod sanitizer_tests {
    use super::*;

    #[test]
    fn linux_target_is_detected_by_os_component_only() {
        assert!(target_os_is_linux("x86_64-unknown-linux-gnu"));
        assert!(target_os_is_linux("aarch64-linux-musl"));
        assert!(target_os_is_linux("x86_64-pc-linux"));
        assert!(!target_os_is_linux("x86_64-unknown-freebsd-linux"));
        assert!(!target_os_is_linux("x86_64-linuxish-freebsd"));
        assert!(!target_os_is_linux("wasm32-wasip1"));
        assert_eq!(target_linux_abi("x86_64-unknown-linux-gnu").as_deref(), Some("gnu"));
        assert_eq!(target_linux_abi("x86_64-unknown-freebsd-linux"), None);
        // The host check runs first, so the target message is Linux-only.
        if !cfg!(target_os = "linux") {
            return;
        }
        assert_eq!(
            resolve_sanitizers(
                None,
                &ops(&[(true, "address")]),
                &[],
                &[],
                false,
                false,
                Some("x86_64-unknown-freebsd-linux"),
                true
            ),
            Err("-fsanitize is currently supported on Linux targets only (got target 'x86_64-unknown-freebsd-linux')".to_string())
        );
    }

    fn ops(items: &[(bool, &str)]) -> Vec<(bool, String)> {
        items.iter().map(|(e, s)| (*e, (*s).to_string())).collect()
    }

    #[test]
    fn address_implies_leak_and_disable_address_clears_implied_leak() {
        assert_eq!(
            resolve_sanitizers(None, &ops(&[(true, "address")]), &[], &[], false, false, None, false),
            Ok((true, true))
        );
        assert_eq!(
            resolve_sanitizers(
                Some("address"),
                &ops(&[(false, "address")]),
                &[],
                &[],
                false,
                false,
                None,
                false
            ),
            Ok((false, false))
        );
        assert_eq!(
            resolve_sanitizers(
                None,
                &ops(&[(true, "address"), (false, "leak")]),
                &[],
                &[],
                false,
                false,
                None,
                false
            ),
            Ok((true, false))
        );
    }

    #[test]
    fn interleaved_flag_order_is_preserved() {
        let cli = parse_cli([
            "agc",
            "--no-sanitize=leak",
            "--sanitize=leak",
            "foo.ag",
        ]);
        assert_eq!(
            cli.ordered_sanitize_ops,
            ops(&[(false, "leak"), (true, "leak")])
        );
        assert_eq!(
            resolve_sanitizers(
                None,
                &cli.ordered_sanitize_ops,
                &cli.sanitize_flags,
                &cli.no_sanitize_flags,
                false,
                false,
                None,
                false
            ),
            Ok((false, true))
        );
    }

    #[test]
    fn empty_and_unknown_sanitizers_fail_closed() {
        assert!(resolve_sanitizers(None, &ops(&[(true, "")]), &[], &[], false, false, None, false).is_err());
        assert!(resolve_sanitizers(None, &ops(&[(false, "")]), &[], &[], false, false, None, false).is_err());
        assert!(resolve_sanitizers(None, &ops(&[(true, "address,")]), &[], &[], false, false, None, false).is_err());
        assert!(resolve_sanitizers(None, &ops(&[(true, "asan")]), &[], &[], false, false, None, false).is_err());
        assert!(resolve_sanitizers(None, &ops(&[(true, "all")]), &[], &[], false, false, None, false).is_err());
        assert!(resolve_sanitizers(None, &ops(&[(true, "bogus")]), &[], &[], false, false, None, false).is_err());
    }

    #[test]
    fn conflicts_and_foreign_targets_are_rejected() {
        assert!(resolve_sanitizers(None, &ops(&[(true, "leak")]), &[], &[], false, true, None, false).is_err());
        assert!(resolve_sanitizers(None, &ops(&[(true, "address")]), &[], &[], true, false, None, false).is_err());
        // Check mode allows any target triple.
        assert_eq!(
            resolve_sanitizers(
                None,
                &ops(&[(true, "address")]),
                &[],
                &[],
                false,
                false,
                Some("wasm32-wasip1"),
                false
            ),
            Ok((true, true))
        );
        // Build mode rejects non-Linux and foreign Linux architectures.
        assert!(resolve_sanitizers(
            None,
            &ops(&[(true, "address")]),
            &[],
            &[],
            false,
            false,
            Some("wasm32-wasip1"),
            true
        )
        .is_err());
        let foreign = if cfg!(target_arch = "x86_64") {
            "aarch64-unknown-linux-gnu"
        } else {
            "x86_64-unknown-linux-gnu"
        };
        assert!(resolve_sanitizers(
            None,
            &ops(&[(true, "address")]),
            &[],
            &[],
            false,
            false,
            Some(foreign),
            true
        )
        .is_err());
        // Build mode rejects foreign Linux C ABI (e.g. musl on a glibc host).
        let foreign_abi = if cfg!(target_env = "musl") {
            if cfg!(target_arch = "x86_64") {
                "x86_64-unknown-linux-gnu"
            } else {
                "aarch64-unknown-linux-gnu"
            }
        } else if cfg!(target_arch = "x86_64") {
            "x86_64-unknown-linux-musl"
        } else {
            "aarch64-unknown-linux-musl"
        };
        assert!(resolve_sanitizers(
            None,
            &ops(&[(true, "address")]),
            &[],
            &[],
            false,
            false,
            Some(foreign_abi),
            true
        )
        .is_err());
    }
}
