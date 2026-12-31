//! The command line: its options, and the spellings clap cannot parse itself.

use std::ffi::OsString;
use std::path::PathBuf;

use clap::builder::styling::{AnsiColor, Styles};
use clap::{ArgAction, CommandFactory, FromArgMatches, Parser, ValueEnum};

/// Command-line options for the `agc` driver binary.
#[derive(Parser, Debug, Clone)]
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
    pub(crate) inputs: Vec<PathBuf>,

    /// Write output to <file>
    #[arg(
        short = 'o',
        long = "output",
        value_name = "FILE",
        help_heading = "Output & Compilation"
    )]
    pub(crate) output: Option<PathBuf>,

    /// Compile and assemble, but do not link (emit .o)
    #[arg(short = 'c', action = ArgAction::SetTrue, help_heading = "Output & Compilation")]
    pub(crate) compile_only: bool,

    /// Compile only and emit assembly (.s)
    #[arg(short = 'S', action = ArgAction::SetTrue, help_heading = "Output & Compilation")]
    pub(crate) emit_asm: bool,

    /// Emit LLVM IR instead of native output (.ll)
    #[arg(long = "emit-llvm", action = ArgAction::SetTrue, help_heading = "Output & Compilation")]
    pub(crate) emit_llvm: bool,

    /// Explicitly select the output kind (overrides -c/-S/--emit-llvm)
    #[arg(long = "emit", value_enum, value_name = "KIND", help_heading = "Output & Compilation")]
    pub(crate) emit: Option<EmitKind>,

    /// Optimization level: 0,1,2,3,s,z,fast (accepts clang-style -O2)
    #[arg(short = 'O', value_name = "LEVEL", default_missing_value = "2", num_args = 0..=1, help_heading = "Output & Compilation")]
    pub(crate) opt_level: Option<String>,

    /// Generate debug information (DWARF). On by default for unoptimized builds.
    #[arg(short = 'g', action = ArgAction::SetTrue, help_heading = "Output & Compilation")]
    pub(crate) debug_info: bool,

    /// Disable debug information (clang-style -g0)
    #[arg(long = "g0", action = ArgAction::SetTrue, help_heading = "Output & Compilation")]
    pub(crate) no_debug_info: bool,

    /// Add directory to include search path
    #[arg(short = 'I', value_name = "DIR", action = ArgAction::Append, help_heading = "Search Paths & Linking")]
    pub(crate) include_dirs: Vec<PathBuf>,

    /// Add a primary module include root (defaults to current working directory)
    #[arg(long = "root", value_name = "DIR", help_heading = "Search Paths & Linking")]
    pub(crate) root: Option<PathBuf>,

    /// Select a package binary target (defaults to the package's name or sole binary).
    #[arg(
        long = "bin",
        value_name = "NAME",
        num_args = 0..=1,
        default_missing_value = "",
        conflicts_with = "lib",
        help_heading = "Package"
    )]
    pub(crate) bin: Option<String>,

    /// Select a package library target (defaults to the package's name or sole library).
    #[arg(
        long = "lib",
        value_name = "NAME",
        num_args = 0..=1,
        default_missing_value = "",
        conflicts_with = "bin",
        help_heading = "Package"
    )]
    pub(crate) lib: Option<String>,

    /// Build the package described by this manifest (silver.toml).
    #[arg(
        long = "manifest",
        value_name = "PATH",
        conflicts_with = "inputs",
        help_heading = "Package"
    )]
    pub(crate) manifest: Option<PathBuf>,

    /// Initialize a package in the current directory or a target directory.
    #[arg(long = "init", action = ArgAction::SetTrue, hide = true)]
    pub(crate) init: bool,

    /// Override the package name used by `init`.
    #[arg(long = "name", value_name = "NAME", help_heading = "Package")]
    pub(crate) init_name: Option<String>,

    /// Define a preprocessor symbol (accepted for clang-compat; not yet used)
    #[arg(short = 'D', value_name = "NAME[=VALUE]", action = ArgAction::Append, help_heading = "Search Paths & Linking")]
    pub(crate) defines: Vec<String>,

    /// Add directory to library search path
    #[arg(short = 'L', value_name = "DIR", action = ArgAction::Append, help_heading = "Search Paths & Linking")]
    pub(crate) lib_dirs: Vec<PathBuf>,

    /// Link with library
    #[arg(short = 'l', value_name = "LIB", action = ArgAction::Append, help_heading = "Search Paths & Linking")]
    pub(crate) libs: Vec<String>,

    /// Warning options (e.g. -Wall, -Werror, -Wunused, -Wno-unused)
    #[arg(short = 'W', value_name = "WARNING", action = ArgAction::Append, help_heading = "Diagnostics")]
    pub(crate) warnings: Vec<String>,

    /// Compile for the given target triple
    #[arg(long = "target", value_name = "TRIPLE", help_heading = "Output & Compilation")]
    pub(crate) target: Option<String>,

    /// Use the given sysroot
    #[arg(long = "sysroot", value_name = "DIR", help_heading = "Output & Compilation")]
    pub(crate) sysroot: Option<PathBuf>,

    /// Do not link the standard library (accepted for clang-compat; not yet used)
    #[arg(long = "no-std", action = ArgAction::SetTrue, help_heading = "Search Paths & Linking")]
    pub(crate) no_std: bool,

    /// Link statically with the no-libc runtime. Always enabled: Silver never
    /// links against libc. This flag only governs the runtime, not the
    /// linker's static/dynamic mode (see `--static`).
    #[arg(long = "static-runtime", action = ArgAction::SetTrue, default_value_t = true, hide = true)]
    pub(crate) static_runtime: bool,

    /// Link the executable fully statically. By default the executable is
    /// dynamically linked so external shared libraries (e.g. raylib) can be
    /// used; Silver code and std are always linked statically into the
    /// objects either way.
    #[arg(long = "static", action = ArgAction::SetTrue, help_heading = "Search Paths & Linking")]
    pub(crate) static_link: bool,

    /// Prefer shared module artifacts and emit shared libraries for module packaging
    #[arg(long = "shared", action = ArgAction::SetTrue, help_heading = "Search Paths & Linking")]
    pub(crate) shared: bool,

    /// Use verbose output
    #[arg(short = 'v', long = "verbose", action = ArgAction::SetTrue)]
    pub(crate) verbose: bool,

    /// Print commands/plan but do not execute (clang-style: also accepts -###)
    #[arg(long = "dry-run", action = ArgAction::SetTrue, help_heading = "Diagnostics")]
    pub(crate) dry_run: bool,

    /// Enable time and memory profiling output
    #[arg(long = "profile", action = ArgAction::SetTrue, help_heading = "Diagnostics")]
    pub(crate) profile: bool,

    /// Enable allocator leak-check, double-free, and buffer overflow diagnostics
    #[arg(long = "leak-check", action = ArgAction::SetTrue, help_heading = "Diagnostics")]
    pub(crate) leak_check: bool,

    /// Enable sanitizers (comma-separated: address, leak; also -fsanitize=...)
    #[arg(long = "sanitize", value_name = "LIST", action = ArgAction::Append, help_heading = "Diagnostics")]
    pub(crate) sanitize_flags: Vec<String>,

    /// Disable sanitizers (comma-separated: address, leak; also -fno-sanitize=...)
    #[arg(long = "no-sanitize", value_name = "LIST", action = ArgAction::Append, help_heading = "Diagnostics")]
    pub(crate) no_sanitize_flags: Vec<String>,

    /// `--sanitize` (true) and `--no-sanitize` lists in command-line order.
    #[arg(skip)]
    pub(super) sanitize_ops: Vec<(bool, String)>,

    /// Enable compile-time cfgs: --cfg "key=value,key2=value2" (repeatable).
    /// Drives top-level `if (@cfg(key))` item selection and @cfg(key) folding; cpu.* keys also
    /// gate on the runtime CPU probe (see std/cpu.ag).
    #[arg(long = "cfg", value_name = "KEY=VALUE,...", action = ArgAction::Append, help_heading = "Diagnostics")]
    pub(crate) cfg_flags: Vec<String>,

    /// Check only: run syntax, semantic, type, and borrow/move checks without codegen or linking
    #[arg(long = "check", action = ArgAction::SetTrue, hide = true)]
    pub(crate) check_only: bool,

    /// Override default on-disk cache directory (defaults to XDG $XDG_CACHE_HOME/silver)
    #[arg(long = "cache-dir", value_name = "DIR", help_heading = "Cache & Performance")]
    pub(crate) cache_dir: Option<PathBuf>,

    /// Disable artifact caching
    #[arg(long = "no-cache", alias = "nc", action = ArgAction::SetTrue, help_heading = "Cache & Performance")]
    pub(crate) no_cache: bool,

    /// Clean the on-disk compiler cache before building
    #[arg(long = "clean", alias = "clean-cache", action = ArgAction::SetTrue, help_heading = "Cache & Performance")]
    pub(crate) clean: bool,

    /// Display cache statistics and disk usage
    #[arg(long = "cache-info", action = ArgAction::SetTrue, help_heading = "Cache & Performance")]
    pub(crate) cache_info: bool,

    /// Prune cache by size (e.g. --cache-prune 100M or --cache-prune)
    #[arg(long = "cache-prune", value_name = "SIZE", num_args = 0..=1, default_missing_value = "500M", help_heading = "Cache & Performance")]
    pub(crate) cache_prune: Option<String>,

    /// Number of parallel compilation jobs (defaults to CPU count)
    #[arg(
        short = 'j',
        long = "jobs",
        value_name = "N",
        default_value_t = 0,
        help_heading = "Cache & Performance"
    )]
    pub(crate) jobs: usize,

    /// Enable AST-level dead code elimination / tree-shaking
    #[arg(long = "tree-shake", action = ArgAction::SetTrue, help_heading = "Cache & Performance")]
    pub(crate) tree_shake: bool,

    /// Disable AST-level dead code elimination / tree-shaking
    #[arg(long = "no-tree-shake", action = ArgAction::SetTrue, help_heading = "Cache & Performance")]
    pub(crate) no_tree_shake: bool,

    /// Run mode: compile and immediately execute the output binary
    #[arg(long = "run", action = ArgAction::SetTrue, hide = true)]
    pub(crate) run_mode: bool,

    /// Arguments to forward to the target binary in run mode
    #[arg(long = "run-arg", value_name = "ARG", action = ArgAction::Append, allow_hyphen_values = true, hide = true)]
    pub(crate) run_args: Vec<String>,

    /// Show module dependency build graph and codegen elements
    #[arg(long = "show-graph", action = ArgAction::SetTrue, help_heading = "Diagnostics")]
    pub(crate) show_graph: bool,

    /// Show build progress (defaults to on in interactive terminals)
    #[arg(long = "progress", action = ArgAction::SetTrue)]
    pub(crate) progress: bool,

    /// Disable build progress
    #[arg(long = "no-progress", action = ArgAction::SetTrue)]
    pub(crate) no_progress: bool,

    /// Test mode: compile and run tests
    #[arg(long = "test", action = ArgAction::SetTrue, hide = true)]
    pub(crate) test_mode: bool,

    /// Do not capture test output (print test stdout and stderr immediately)
    #[arg(long = "nocapture", action = ArgAction::SetTrue, help_heading = "Testing")]
    pub(crate) nocapture: bool,

    /// Generate and run test harness for #[test] functions
    #[arg(long = "test-harness", action = ArgAction::SetTrue, hide = true)]
    pub(crate) test_harness: bool,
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

impl EmitKind {
    /// The kind as `--emit` spells it.
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::Exe => "exe",
            Self::Check => "check",
            Self::Obj => "obj",
            Self::Asm => "asm",
            Self::LlvmIr => "llvm-ir",
            Self::Tokens => "tokens",
            Self::Ast => "ast",
            Self::Module => "module",
        }
    }
}

impl Cli {
    /// Parses `argv`. The error is clap's message, `--help` and `--version`
    /// included, which the caller prints with `clap::Error::exit`.
    pub fn try_parse_args(argv: impl IntoIterator<Item = OsString>) -> Result<Self, clap::Error> {
        let matches = Cli::command().try_get_matches_from(normalize(argv))?;
        let mut cli = Cli::from_arg_matches(&matches)?;
        let mut ops: Vec<(usize, bool, String)> = Vec::new();
        for (id, enable) in [("sanitize_flags", true), ("no_sanitize_flags", false)] {
            if let (Some(indices), Some(lists)) =
                (matches.indices_of(id), matches.get_many::<String>(id))
            {
                ops.extend(indices.zip(lists).map(|(index, list)| (index, enable, list.clone())));
            }
        }
        ops.sort();
        cli.sanitize_ops = ops.into_iter().map(|(_, enable, list)| (enable, list)).collect();
        Ok(cli)
    }

    /// Parses `argv`, which a test knows to be valid.
    #[cfg(test)]
    pub(crate) fn parse_args(argv: impl IntoIterator<Item = OsString>) -> Self {
        Self::try_parse_args(argv).expect("valid arguments")
    }
}

/// The hidden flag a command stands for.
fn command_flag(name: &str) -> Option<&'static str> {
    Some(match name {
        "init" => "--init",
        "build" | "b" => "",
        "run" | "r" => "--run",
        "check" | "c" => "--check",
        "test" | "t" => "--test",
        "clean" => "--clean",
        "cache" => "--cache-info",
        _ => return None,
    })
}

/// Options whose next argument is their value, whatever it looks like.
const TAKES_VALUE: &[&str] = &[
    "-o",
    "--output",
    "-I",
    "--root",
    "--name",
    "-D",
    "-L",
    "-l",
    "-W",
    "--target",
    "--sysroot",
    "--cfg",
    "--sanitize",
    "-fsanitize",
    "--no-sanitize",
    "-fno-sanitize",
    "--cache-dir",
    "-j",
    "--jobs",
    "--emit",
    "--run-arg",
];

/// Rewrites `argv` for clap: a command becomes its hidden flag, clang-style
/// spellings become long options, and what follows the input of `run` becomes
/// `--run-arg`. The value of an option is copied as it is.
fn normalize(argv: impl IntoIterator<Item = OsString>) -> Vec<OsString> {
    let mut args = argv.into_iter().peekable();
    let mut out: Vec<OsString> = args.next().into_iter().collect();
    let (mut before_command, mut is_run, mut has_input) = (true, false, false);
    while let Some(arg) = args.next() {
        let text = arg.to_str().unwrap_or("");
        if text == "--" && is_run {
            out.extend(args.flat_map(|arg| ["--run-arg".into(), arg]));
            break;
        }
        if text.starts_with('-') {
            let renamed = match text {
                "-###" | "--###" => "--dry-run".to_string(),
                "-g0" => "--g0".to_string(),
                "-nc" => "--no-cache".to_string(),
                _ => match text.strip_prefix("-f") {
                    Some(rest)
                        if rest.starts_with("sanitize") || rest.starts_with("no-sanitize") =>
                    {
                        format!("--{rest}")
                    }
                    _ => text.to_string(),
                },
            };
            let value_follows = TAKES_VALUE.contains(&text)
                || matches!(text, "-O" | "--bin" | "--lib")
                    && args.peek().and_then(|next| next.to_str()).is_some_and(|next| {
                        // `agc -O run f.ag` names a command; `agc run --bin run` a target.
                        !next.starts_with('-')
                            && !(before_command && text == "-O" && command_flag(next).is_some())
                    });
            before_command &= text != "--";
            out.push(if renamed == text { arg } else { renamed.into() });
            if value_follows {
                out.extend(args.next());
            }
            continue;
        }
        if std::mem::take(&mut before_command)
            && let Some(flag) = command_flag(text)
        {
            is_run = flag == "--run";
            let next = args.peek().and_then(|next| next.to_str());
            match (text, next) {
                ("cache", Some("clean")) => out.push("--clean".into()),
                ("cache", Some("prune")) => out.push("--cache-prune".into()),
                _ if flag.is_empty() => {}
                _ => out.push(flag.into()),
            }
            if text == "cache" && matches!(next, Some("clean" | "prune" | "info" | "stats")) {
                args.next();
            }
            continue;
        }
        if is_run && has_input {
            out.push("--run-arg".into());
        }
        has_input = true;
        out.push(arg);
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn normalized(args: &[&str]) -> Vec<String> {
        normalize(args.iter().map(OsString::from))
            .into_iter()
            .map(|arg| arg.into_string().unwrap())
            .collect()
    }

    #[test]
    fn option_values_are_not_rewritten() {
        assert_eq!(
            normalized(&["agc", "--run-arg", "-fsanitize=example", "run", "main.ag"]),
            ["agc", "--run-arg", "-fsanitize=example", "--run", "main.ag"]
        );
        assert_eq!(
            normalized(&["agc", "-fsanitize=address", "run", "main.ag"]),
            ["agc", "--sanitize=address", "--run", "main.ag"]
        );
    }

    #[test]
    fn run_forwards_what_follows_its_input() {
        assert_eq!(
            normalized(&["agc", "run", "-O", "2", "main.ag", "one", "--", "-g0"]),
            ["agc", "--run", "-O", "2", "main.ag", "--run-arg", "one", "--run-arg", "-g0"]
        );
        assert_eq!(normalized(&["agc", "cache", "prune", "10M"]), ["agc", "--cache-prune", "10M"]);
    }

    #[test]
    fn sanitizer_flags_keep_their_order() {
        let argv = ["agc", "--no-sanitize=leak", "--sanitize=leak", "foo.ag"];
        let cli = Cli::parse_args(argv.map(OsString::from));
        assert_eq!(cli.sanitize_ops, [(false, "leak".to_string()), (true, "leak".to_string())]);
    }
}
