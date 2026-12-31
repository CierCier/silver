//! `agc test`: finds the test programs of a package or directory, compiles
//! each with this compiler, runs it and compares its exit status.

use std::path::{Path, PathBuf};
use std::process::{Command, Output};
use std::time::{Duration, Instant};

use owo_colors::OwoColorize;
use rayon::prelude::*;
use rustc_hash::FxHashSet;

use super::cli::Cli;
use super::{DriverError, TempDir, canonical, target};
use crate::package::{MANIFEST_FILE, PackageGraph};
use crate::target::TargetSpec;

struct TestTarget {
    name: String,
    path: PathBuf,
    /// Resolved manifest `sanitize` default; CLI flags apply after it.
    sanitize: Option<String>,
}

/// Runs the tests `cli` selects. Returns the exit status: 0 when every test
/// passed, 1 when one failed or there were none.
pub(super) fn run(cli: &Cli) -> Result<i32, DriverError> {
    let targets = discover(cli);
    if targets.is_empty() {
        eprintln!("agc: {}: no tests found", "error".red().bold());
        return Ok(1);
    }
    let compiler = std::env::current_exe().unwrap_or_else(|_| PathBuf::from("agc"));
    let temp_dir = TempDir::new("agc-tests")?;
    let count = targets.len();
    println!("\nrunning {count} test{}", if count == 1 { "" } else { "s" });

    let started = Instant::now();
    let report = |target: &TestTarget,
                  (result, output, time): (Result<(), String>, String, Duration)| {
        if cli.nocapture {
            print!("{output}");
        }
        match result {
            Ok(()) => {
                println!("test {} ... {} ({} ms)", target.name, "ok".green(), time.as_millis());
                None
            }
            Err(message) => {
                println!("test {} ... {} ({message})", target.name, "FAILED".red().bold());
                Some((target.name.clone(), output))
            }
        }
    };
    let execute = |(index, target): (usize, &TestTarget)| {
        let started = Instant::now();
        let mut output = String::new();
        let binary = temp_dir.0.join(format!("test_bin_{index}"));
        let result = run_test(cli, target, &compiler, binary, &mut output);
        (result, output, started.elapsed())
    };
    // One job reports each test as it ends.
    let failures: Vec<(String, String)> = if cli.jobs == 1 || count == 1 {
        targets.iter().enumerate().filter_map(|test| report(test.1, execute(test))).collect()
    } else {
        let pool = rayon::ThreadPoolBuilder::new().num_threads(cli.jobs).build();
        let run_all = || targets.par_iter().enumerate().map(execute).collect::<Vec<_>>();
        let results = pool.map_or_else(|_| run_all(), |pool| pool.install(run_all));
        targets.iter().zip(results).filter_map(|(target, result)| report(target, result)).collect()
    };
    drop(temp_dir);

    let seconds = started.elapsed().as_secs_f64();
    let passed = count - failures.len();
    if failures.is_empty() {
        println!(
            "\ntest result: {}. {passed} passed; 0 failed; finished in {seconds:.2}s\n",
            "ok".green()
        );
        return Ok(0);
    }
    println!("\nfailures:\n");
    for (name, output) in &failures {
        println!(
            "---- {name} stdout/stderr ----\n{}",
            if output.is_empty() { "<no output>" } else { output }
        );
    }
    println!("failures:");
    failures.iter().for_each(|(name, _)| println!("    {name}"));
    println!(
        "\ntest result: {}. {passed} passed; {} failed; finished in {seconds:.2}s\n",
        "FAILED".red().bold(),
        failures.len()
    );
    Ok(1)
}

fn is_source(path: &Path) -> bool {
    path.is_file() && path.extension().is_some_and(|extension| extension == "ag")
}

fn has_test_functions(path: &Path) -> bool {
    std::fs::read_to_string(path).is_ok_and(|source| source.contains("#[test]"))
}

fn files_in(dir: &Path) -> impl Iterator<Item = PathBuf> {
    std::fs::read_dir(dir).into_iter().flatten().flatten().map(|entry| entry.path())
}

fn collect_sources(dir: &Path, out: &mut Vec<PathBuf>) {
    for path in files_in(dir) {
        if path.is_dir() {
            collect_sources(&path, out);
        } else if is_source(&path) {
            out.push(path);
        }
    }
}

/// The inputs that are source files, or without one the manifest's test
/// targets and every file with a `#[test]` function in the root directory and
/// under its `src`. The other inputs select tests by name or path.
fn discover(cli: &Cli) -> Vec<TestTarget> {
    let stem =
        |path: &Path| path.file_stem().and_then(|stem| stem.to_str()).unwrap_or("test").to_string();
    let (files, filters): (Vec<&PathBuf>, Vec<&PathBuf>) =
        cli.inputs.iter().partition(|input| is_source(input));
    let mut targets: Vec<TestTarget> = files
        .iter()
        .map(|&path| TestTarget { name: stem(path), path: path.clone(), sanitize: None })
        .collect();
    if targets.is_empty() {
        let root = cli.root.clone().unwrap_or_else(|| PathBuf::from("."));
        let manifest = root.join(MANIFEST_FILE);
        let graph =
            manifest.is_file().then(|| PackageGraph::resolve(&manifest, None).ok()).flatten();
        let mut sanitize = None;
        if let Some(graph) = graph {
            sanitize = graph.package(graph.root()).and_then(|package| package.sanitize.clone());
            targets.extend(graph.test_targets(graph.root()).into_iter().flatten().map(|target| {
                TestTarget { name: target.name, path: target.entry, sanitize: target.sanitize }
            }));
        }
        let mut seen: FxHashSet<PathBuf> =
            targets.iter().map(|target| canonical(&target.path)).collect();
        let mut sources = Vec::new();
        collect_sources(&root.join("src"), &mut sources);
        let in_src = sources.len();
        sources.extend(files_in(&root).filter(|path| is_source(path)));
        for (index, path) in sources.into_iter().enumerate() {
            if seen.insert(canonical(&path)) && has_test_functions(&path) {
                let relative = path.strip_prefix(&root).unwrap_or(&path);
                let name =
                    if index < in_src { relative.display().to_string() } else { stem(&path) };
                targets.push(TestTarget { name, path, sanitize: sanitize.clone() });
            }
        }
    }
    let filters: Vec<String> =
        filters.iter().map(|term| term.to_string_lossy().to_lowercase()).collect();
    if !filters.is_empty() {
        targets.retain(|target| {
            let names = [target.name.to_lowercase(), target.path.to_string_lossy().to_lowercase()];
            filters.iter().any(|term| names.iter().any(|name| name.contains(term)))
        });
    }
    targets.sort_by(|a, b| a.name.cmp(&b.name));
    targets
}

/// What a `// {key}` comment of the test source says, for the first key of
/// `keys` each line starts with.
fn directives<'a>(source: &'a str, keys: &'a [&str]) -> impl Iterator<Item = &'a str> {
    source.lines().filter_map(move |line| {
        let comment = line.trim().strip_prefix("//")?.trim();
        keys.iter().find_map(|key| comment.strip_prefix(key)).map(str::trim)
    })
}

/// Compiles and runs one test, and appends what it printed to `log`.
fn run_test(
    cli: &Cli,
    test: &TestTarget,
    compiler: &Path,
    mut binary: PathBuf,
    log: &mut String,
) -> Result<(), String> {
    let spec = TargetSpec::resolve(cli.target.as_deref());
    if spec.is_windows() {
        binary.set_extension("exe");
    }
    let source = std::fs::read_to_string(&test.path).unwrap_or_default();
    let expected = directives(&source, &["expected_exit:", "expected_exit =", "exit:"])
        .find_map(|code| code.parse::<i32>().ok())
        .unwrap_or(0);

    let mut compile = Command::new(compiler);
    compile.arg(&test.path).arg("-o").arg(&binary).arg("--no-progress");
    if source.contains("#[test]") {
        compile.arg("--test-harness");
    }
    if let Some(level) = &cli.opt_level {
        compile.arg(format!("-O{level}"));
    }
    // The child compiles a bare source path and never reads the manifest, so
    // the target's manifest default comes first; CLI flags then override it.
    let default = test.sanitize.as_ref().filter(|list| !list.is_empty()).map(|list| (true, list));
    for (enable, list) in
        default.into_iter().chain(cli.sanitize_ops.iter().map(|(enable, list)| (*enable, list)))
    {
        compile.arg(if enable { "--sanitize" } else { "--no-sanitize" }).arg(list);
    }
    for (is_set, flag) in [(cli.leak_check, "--leak-check"), (cli.no_cache, "--no-cache")] {
        if is_set {
            compile.arg(flag);
        }
    }
    for (flag, values) in [("-D", &cli.defines), ("-l", &cli.libs), ("--cfg", &cli.cfg_flags)] {
        for value in values {
            compile.arg(flag).arg(value);
        }
    }
    let single =
        [("--sysroot", &cli.sysroot), ("--root", &cli.root), ("--cache-dir", &cli.cache_dir)];
    let single =
        single.into_iter().flat_map(|(flag, path)| path.iter().map(move |path| (flag, path)));
    let include = cli.include_dirs.iter().map(|dir| ("-I", dir));
    let lib = cli.lib_dirs.iter().map(|dir| ("-L", dir));
    for (flag, path) in single.chain(include).chain(lib) {
        compile.arg(flag).arg(path);
    }
    if let Some(target) = &cli.target {
        compile.arg("--target").arg(target);
    }
    compile
        .args(directives(&source, &["compile_flags:", "flags:"]).flat_map(str::split_whitespace));

    let compiled =
        compile.output().map_err(|error| format!("failed to spawn compiler: {error}"))?;
    if !compiled.status.success() {
        append_output(log, &compiled);
        return Err("compilation failed".to_string());
    }
    let mut command = target::run_command(&binary, &spec)?;
    let finished = command
        .args(&cli.run_args)
        .output()
        .map_err(|error| format!("failed to execute test binary: {error}"))?;
    append_output(log, &finished);
    match exit_code(&finished) {
        actual if actual == expected => Ok(()),
        actual => Err(format!("exited with code {actual}, expected {expected}")),
    }
}

/// Standard output, then standard error on a new line.
fn append_output(log: &mut String, output: &Output) {
    log.push_str(&String::from_utf8_lossy(&output.stdout));
    if !log.is_empty() && !log.ends_with('\n') {
        log.push('\n');
    }
    log.push_str(&String::from_utf8_lossy(&output.stderr));
}

/// The exit status, with a signal N as 128 + N like a shell reports it.
fn exit_code(output: &Output) -> i32 {
    #[cfg(unix)]
    if let Some(signal) = std::os::unix::process::ExitStatusExt::signal(&output.status) {
        return 128 + signal;
    }
    output.status.code().unwrap_or(-1)
}
