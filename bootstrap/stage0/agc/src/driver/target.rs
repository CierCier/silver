//! What a target triple means for the driver, and running a program built for
//! one on this host.

use std::path::Path;
use std::process::Command;

use inkwell::targets::{InitializationConfig, Target, TargetMachine, TargetTriple};

use crate::link::command_exists;
use crate::target::TargetSpec;

/// Checks that LLVM knows `target`.
pub(super) fn validate(target: &str) -> Result<(), String> {
    Target::initialize_all(&InitializationConfig::default());
    if Target::from_triple(&TargetTriple::create(target)).is_ok() {
        return Ok(());
    }
    let mut available: Vec<String> = std::iter::successors(Target::get_first(), Target::get_next)
        .map(|target| {
            let name = target.get_name().to_str().unwrap_or("<invalid>");
            match target.get_description().to_str() {
                Ok(description) if !description.is_empty() => {
                    format!("\n  - {name} ({description})")
                }
                _ => format!("\n  - {name}"),
            }
        })
        .collect();
    available.sort();
    let host = TargetMachine::get_default_triple();
    Err(format!(
        "unknown target triple `{target}`.\nhost triple: `{}`\navailable LLVM targets:{}",
        host.as_str().to_str().unwrap_or("<unknown>"),
        available.concat()
    ))
}

/// The command in environment variable `name`, as shell words.
fn command_from_env(name: &str) -> Option<Command> {
    let value = std::env::var(name).ok()?;
    let mut words = shell_words(&value).into_iter();
    let mut command = Command::new(words.next()?);
    command.args(words);
    Some(command)
}

/// How to run `binary`, built for `target`, on this host. `SILVER_TEST_RUNNER`
/// replaces the runner of a target the host cannot execute.
pub(super) fn run_command(binary: &Path, target: &TargetSpec) -> Result<Command, String> {
    let arch = (!target.is_native())
        .then(|| target.arch_name())
        .flatten()
        .filter(|arch| *arch != std::env::consts::ARCH);
    let is_wasm = target.is_wasm();
    let is_windows = target.is_windows() && !cfg!(windows);
    if !is_wasm && !is_windows && arch.is_none() {
        return Ok(Command::new(binary));
    }
    let runner = command_from_env("SILVER_TEST_RUNNER").map_or_else(
        || {
            if is_wasm {
                node_wasi_command()
            } else if is_windows {
                command_from_env("WINE").ok_or_else(|| {
                    "cannot execute Windows binary on non-Windows host without runner; set SILVER_TEST_RUNNER (e.g. 'wine64') or WINE".to_string()
                })
            } else {
                // Another Linux architecture runs under qemu user mode.
                let arch = arch.unwrap_or_default();
                let qemu = format!("qemu-{arch}");
                if command_exists(&qemu) {
                    return Ok(Command::new(qemu));
                }
                Err(format!(
                    "cannot execute {arch} binary on this host; install {qemu} (qemu user mode) or set SILVER_TEST_RUNNER"
                ))
            }
        },
        Ok,
    );
    runner.map(|mut command| {
        command.arg(binary);
        command
    })
}

/// Runs a WASI module under node. `node file.wasm` takes the module for an ES
/// module and cannot resolve `wasi_snapshot_preview1`.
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

fn node_wasi_command() -> Result<Command, String> {
    if !command_exists("node") {
        return Err(
            "cannot execute WebAssembly module without a runtime; install node or set SILVER_TEST_RUNNER (e.g. 'wasmtime run --dir .')".to_string(),
        );
    }
    let shim = std::env::temp_dir().join("silver-wasm-run.mjs");
    if !std::fs::read_to_string(&shim).is_ok_and(|existing| existing == WASM_RUNNER_SHIM) {
        std::fs::write(&shim, WASM_RUNNER_SHIM).map_err(|error| {
            format!("failed to write wasm runner shim to {}: {error}", shim.display())
        })?;
    }
    let mut command = Command::new("node");
    command.arg("--no-warnings").arg(shim);
    Ok(command)
}

fn shell_words(text: &str) -> Vec<String> {
    let mut words = Vec::new();
    let mut word = String::new();
    let mut quote = None;
    let mut chars = text.chars();
    while let Some(ch) = chars.next() {
        match (ch, quote) {
            ('\\', None | Some('"')) => word.extend(chars.next()),
            ('\'' | '"', None) => quote = Some(ch),
            (ch, Some(open)) if ch == open => quote = None,
            (ch, None) if ch.is_whitespace() => {
                if !word.is_empty() {
                    words.push(std::mem::take(&mut word));
                }
            }
            (ch, _) => word.push(ch),
        }
    }
    if !word.is_empty() {
        words.push(word);
    }
    words
}
