# Language server

`aglsp` is the Silver language server, in [`bootstrap/aglsp`](../bootstrap/aglsp).
It speaks the Language Server Protocol on standard input and output, and supports
Linux. Start it with no arguments; `--stdio` is accepted.

It links the compiler crate and checks files with the compiler's own frontend
([`agc::frontend::analyze`](../bootstrap/stage0/agc/src/frontend.rs)), so the
editor and `agc check` run the same parser and semantic passes.

The server written in Silver that shipped up to v0.3.0 is archived in
[silver-aglsp](https://github.com/CierCier/silver-aglsp).

## Install and editor setup

`scripts/install.sh`, the Linux release bundle and the Nix package install
`aglsp` next to `agc`. To build it alone:

```sh
cargo build --release -p aglsp   # target/release/aglsp
```

[`tools/`](../tools) holds a [Zed extension](../tools/zed) and a
[VS Code extension](../tools/vscode). Both start the installed `aglsp`. Any
other LSP client only needs to run the binary for `.ag` files.

## Architecture

| Part | Role |
| --- | --- |
| [`server.rs`](../bootstrap/aglsp/src/server.rs) | Owns the protocol state on the main thread: open documents, running requests, checks and their reports |
| [`requests.rs`](../bootstrap/aglsp/src/requests.rs) | Answers a request on a worker thread |
| [`workspace.rs`](../bootstrap/aglsp/src/workspace.rs) | An immutable snapshot of the files for each request, and the cached analyses |
| [`analysis.rs`](../bootstrap/aglsp/src/analysis.rs) | Runs the compiler on one file and keeps its diagnostics, expression types and selected callees |
| [`index.rs`](../bootstrap/aglsp/src/index.rs), [`resolve.rs`](../bootstrap/aglsp/src/resolve.rs) | Declarations, scopes and names of a file, and what each name refers to |

- Requests read a snapshot, so an edit never waits for an analysis.
- An analysis is reused until a file it read changes, a file is opened or closed,
  or the workspace layout changes. Nothing is cached between runs of the server.
- Open documents replace the files on disk for the compiler.
- Parsing recovers from errors, so an unfinished file still gets symbols,
  completion and diagnostics.
- After `initialized`, the server reads the workspace, its packages and the
  standard library in the background.

## Finding sources

An import resolves as in `agc check`: next to the importing file, then through
the `silver.toml` packages above it, the workspace folders and the standard
library. The server and `agc` build their search paths with the same
`ModuleLoader::add_import_roots`, so each package root adds its `src` and
`lib/silver` directories for both. The standard library is looked up, in order, in `SILVER_SYSROOT`, the
installation that holds the `aglsp` binary, `$XDG_DATA_HOME/silver` (or
`~/.local/share/silver`), `/usr/local/share/silver` and `/usr/share/silver`.

## Features

| Area | What is supported |
| --- | --- |
| Diagnostics | Compiler errors and warnings. Pulled when the client supports it (document and workspace), pushed otherwise |
| Completion | Names, members, keywords, `@` macros, import paths and selections, auto-import, lazy detail and documentation, inline completion |
| Hover and signature help | Declarations, inferred types, doc comments, `$N :` parameter notes, size and alignment of structs and fields, field offsets |
| Navigation | Definition, declaration, type definition, implementation, references, document highlight, document links, monikers |
| Symbols and hierarchies | Document and workspace symbols, call hierarchy, type hierarchy |
| Editing | Rename, linked editing, import updates when files are renamed or moved |
| Code actions | Quick fixes: import an unresolved name, take a "did you mean" suggestion, add missing match arms, and fix sanitizer findings (free a leak, drop a double free, guard a null pointer). Refactors: extract to a variable, add missing trait methods |
| Presentation | Semantic tokens (full, delta, range), inlay hints for unannotated types and parameter names, reference-count code lenses, folding, selection ranges |
| Formatting | Document, ranges and on type. Only whitespace changes; a file that does not parse is left alone |

Generic structs have no layout of their own, so hover shows none.

A rename is refused when the new name would capture or hide another, when a use
is ambiguous, or when the declaration is outside the workspace.

Workspace diagnostics cover the open files, the entry files of the packages at
the workspace folders, and the workspace files those import. A `.ag` file that
nothing opens or imports is indexed for navigation but not reported.

## Commands

`workspace/executeCommand` accepts:

| Command | Arguments | Effect |
| --- | --- | --- |
| `silver.extractVariable` | URI, range, name or `null` | Binds the expression in the range to a variable |
| `silver.openDocument` | URI, optional range | Asks the client to show the document |
| `silver.runSanitizer` | URI | Runs the saved file with `agc run -fsanitize=address` and publishes what it finds as `silver-asan` diagnostics |

`silver.runSanitizer` executes the program. It uses the `agc` named by
`SILVER_AGC`, else the one next to `aglsp`, else the first on `PATH`. Findings
in files that changed since the run are withheld.

## Configuration

| Setting | Effect |
| --- | --- |
| `SILVER_SYSROOT` | Installation prefix or source checkout that holds `std/` |
| `AGLSP_JOBS` | Files checked at the same time (default: half the CPUs, from 1 to 4) |
| `SILVER_AGC` | Compiler for `silver.runSanitizer` |
| `SILVER_LSP_SANITIZER_TIMEOUT_MS` | Time limit of a sanitizer run (default 60000) |
| `silver.trace` (workspace configuration), `$/setTrace` | `off`, `messages` or `verbose` protocol trace |
| `telemetry` (initialization option) | Sends `telemetry/event` at startup and shutdown when `true` |

## Testing

[`scripts/check_lsp.py`](../scripts/check_lsp.py) drives the server over the
protocol. CI runs it on x86_64 Linux, and `nix run .#check` runs it too.

```sh
cargo build -p aglsp -p agc
python3 scripts/check_lsp.py --server target/debug/aglsp
```

| Option | Effect |
| --- | --- |
| `-k <substring>` | Run matching scenarios |
| `-v` | Name each scenario as it finishes |
| `-j <n>` | Scenarios run at the same time (default: CPU count) |
| `--list` | Print the scenario names |
| `--stdlib-root <dir>` | Use an installed `std` directory in the scenarios that need one |

The `silver.runSanitizer` scenarios use `SILVER_AGC` or `target/debug/agc`, and
are skipped without either.
