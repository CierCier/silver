//! What a target triple means for the driver, and running a program built for
//! one on this host.

use std::path::Path;
use std::process::Command;

use inkwell::targets::{InitializationConfig, Target, TargetTriple};

use crate::codegen::abi::{host_target_triple, target_is_macos, target_is_wasm, target_is_windows};
use crate::link::command_exists;

/// The architecture a triple names, spelled like `std::env::consts::ARCH` and
/// `qemu-<arch>`. None for one that no Linux backend supports.
fn linux_arch(triple: &str) -> Option<&'static str> {
    match triple.split('-').next()?.to_ascii_lowercase().as_str() {
        "x86_64" | "amd64" => Some("x86_64"),
        "aarch64" | "arm64" => Some("aarch64"),
        _ => None,
    }
}

/// The part of a Linux triple after its OS (`gnu`, `musl` or empty). The OS is
/// the second or third component; a `linux` vendor or environment does not
/// count.
fn linux_abi(triple: &str) -> Option<String> {
    let parts: Vec<&str> = triple.split('-').collect();
    let os = [2, 1].into_iter().find(|index| parts.get(*index) == Some(&"linux"))?;
    Some(parts[os + 1..].join("-"))
}

pub(crate) fn is_linux(triple: &str) -> bool {
    linux_abi(triple).is_some()
}

/// Whether a Linux `triple` differs from this host in architecture or C ABI.
pub(crate) fn is_foreign_linux(triple: &str) -> bool {
    let host_abi = if cfg!(target_env = "gnu") { "gnu" } else { "musl" };
    linux_arch(triple) != Some(std::env::consts::ARCH)
        || linux_abi(triple).is_some_and(|abi| !abi.is_empty() && !abi.eq_ignore_ascii_case(host_abi))
}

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
                Ok(description) if !description.is_empty() => format!("\n  - {name} ({description})"),
                _ => format!("\n  - {name}"),
            }
        })
        .collect();
    available.sort();
    let host = host_target_triple();
    Err(format!(
        "unknown target triple `{target}`.\nhost triple: `{host}`\navailable LLVM targets:{}",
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
pub(super) fn run_command(binary: &Path, target: Option<&str>) -> Result<Command, String> {
    let arch = target
        .filter(|triple| is_linux(triple))
        .and_then(linux_arch)
        .filter(|arch| *arch != std::env::consts::ARCH);
    let is_wasm = target_is_wasm(target);
    let is_windows = target_is_windows(target) && !cfg!(windows);
    let is_macos = target_is_macos(target) && !cfg!(target_os = "macos");
    if !is_wasm && !is_windows && !is_macos && arch.is_none() {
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
            } else if is_macos {
                Err(
                    "cannot execute macOS binary on non-macOS host without runner; set SILVER_TEST_RUNNER".to_string(),
                )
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
        std::fs::write(&shim, WASM_RUNNER_SHIM)
            .map_err(|error| format!("failed to write wasm runner shim to {}: {error}", shim.display()))?;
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn linux_is_the_os_component_only() {
        assert_eq!(linux_abi("x86_64-unknown-linux-gnu").as_deref(), Some("gnu"));
        assert_eq!(linux_abi("aarch64-linux-musl").as_deref(), Some("musl"));
        assert_eq!(linux_abi("x86_64-pc-linux").as_deref(), Some(""));
        for other in ["x86_64-unknown-freebsd-linux", "x86_64-linuxish-freebsd", "wasm32-wasip1"] {
            assert!(!is_linux(other), "{other}");
        }
    }
}
