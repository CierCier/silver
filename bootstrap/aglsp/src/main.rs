//! `aglsp`: the Silver language server.
//!
//! `server` owns the protocol state on the main thread. Requests run on worker
//! threads over an immutable [`workspace::Snapshot`], so an edit never waits
//! for an analysis. `analysis` runs the compiler's own frontend.

mod actions;
mod analysis;
mod client;
mod commands;
mod completion;
mod diagnostics;
mod edits;
mod features;
mod format;
mod hierarchy;
mod imports;
mod index;
mod packages;
mod pool;
mod requests;
mod resolve;
mod sanitizer;
mod sanitizer_fixes;
mod server;
mod text;
mod tokens;
mod transport;
mod workspace;

use std::process::ExitCode;

// A check allocates a whole program; the system allocator costs a third more.
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

const HELP: &str = "\
Usage: aglsp [--stdio]

The Silver language server. It speaks the Language Server Protocol on stdin
and stdout, and is started by an editor.

Options:
  --stdio        Use stdin and stdout (the default)
  -h, --help     Print this help
  -V, --version  Print the version

Environment:
  SILVER_SYSROOT  Directory that holds std/
  AGLSP_JOBS      Files checked at the same time
";

fn main() -> ExitCode {
    for argument in std::env::args().skip(1) {
        match argument.as_str() {
            "-h" | "--help" => {
                print!("{HELP}");
                return ExitCode::SUCCESS;
            }
            "-V" | "--version" => {
                println!("aglsp {}", env!("CARGO_PKG_VERSION"));
                return ExitCode::SUCCESS;
            }
            "--stdio" => {}
            _ => eprintln!("aglsp: ignoring unknown argument '{argument}'"),
        }
    }
    server::run()
}
