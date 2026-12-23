# Working on Silver

These instructions apply to the whole repository and to agents working through
OMP, OpenCode, Codex, or another host. Current user instructions take precedence
over the historical preferences summarized here.

## Start here

1. Read this file and [SYNTAX.md](SYNTAX.md) before reading or editing Silver code.
2. Inspect `git status`, the current branch, and the relevant diff. Preserve
   existing staged, unstaged, and untracked work.
3. Read nearby implementations and tests. Use `rg` and `rg --files` for searches.
4. For compiler work, consult [the compiler reference](docs/compiler-guide.md).
5. If present, read root `todo.md` and `handoff.md` for active work. Verify their
   claims against the current tree; they are local notes, not implementation truth.
6. Read [docs/internal/architecture-decisions.md](docs/internal/architecture-decisions.md)
   and [docs/internal/major-problems.md](docs/internal/major-problems.md) before
   design or compiler work. They record why things are the way they are and which
   problems are known or still open; check them before re-proposing a rejected
   design or re-investigating a known bug. See "Internal notes" below before
   writing to them.

## Internal notes: user approval required

[docs/internal/README.md](docs/internal/README.md) is the full rule. In short:

- **Never write to `docs/internal/architecture-decisions.md` or
  `docs/internal/major-problems.md` without explicit maintainer approval of
  that exact entry.** This covers new entries, status updates, corrections and
  "Superseded by" marks. Approving a PR or other work does not approve an entry.
- Apply the inclusion and exclusion tests in the README (A1 to A6 and X1 to X4
  for decisions, P1 to P6 and Y1 to Y4 for problems) to everything a change
  decides or finds. If unsure, report it as a candidate; never drop it silently.
- Report every candidate to the user as soon as it qualifies: the target file,
  the drafted entry, the test it passes, and the evidence the README requires
  (source, verified claims, reproducer, "unknown" instead of guesses).
- List candidates under "Internal notes" in the PR description, marked
  "proposed" or "approved", or write "Internal notes: none" after applying the
  tests. Approved entries go in the same PR as the change.

## How to work

- Carry the authorized task through implementation, verification, and handoff.
  "Continue" means resume the current objective. Fix blockers before expanding
  the feature list. Honor explicit instructions to plan, report, or stop.
- Work one coherent change at a time. Think through nontrivial changes before
  editing, then implement. Keep designs simple, with no speculative framework,
  compatibility layer, or placeholder implementation.
- Default to one agent. The latest explicit preference favors a single process.
  Follow the current task's delegation instructions if they differ.
- Ask about consequential syntax and public API choices with concrete examples
  and tradeoffs. Resolve routine implementation details from source and tests.
- Use relevant available skills. An unavailable tool or reviewer is a limitation
  to report, not a reason to invent a result.
- Use the host's patch/edit tools. Inspect every diff. Avoid blind regex rewrites
  or Python/shell scripts that rewrite source by line number.
- Give concise progress reports with the result, and any bugs encountered along the way.
  Number multi-step instructions, use tables for comparisons, and provide deeper
  detail when requested. Do not repeatedly ask whether to continue authorized work.

## Design and code

- Keep Silver idiomatic. Check actual syntax before introducing declarations,
  receivers, casts, trait implementations, or examples. Public items do not need
  `pub`; the current visibility keyword is `private`. Do not copy Rust syntax.
- Prefer existing stdlib functions, traits, shims, and generic implementations.
  Avoid redundant casts, magic numbers, duplicated dispatch, and wrapper chains.
- Keep files cohesive and imports narrow. Keep reusable compiler
  functionality in library modules and out of the driver.
- Keep parsing/lowering, symbol registration, type checking, ownership analysis,
  monomorphization, and code generation separate. Do not resolve types in parsing
  or imports in codegen. Use target layout/ABI interfaces rather than guesses.
- Prefer borrow references for caller-owned state. Use raw pointers when the
  memory or FFI contract needs them. Account for moves, temporaries, reinitialization,
  overwrite cleanup, returns, and scope exits.
- Struct fields cascade after the struct's own destructor. Do not manually drop
  owned fields again. Free raw-pointer pointees and other external resources as
  required. Enums with their own `Drop` implementation manage their payloads.
- Return structured errors for recoverable failures; avoid silent success,
  untyped error integers, and sentinel objects in new high-level APIs.
- Keep compiler diagnostic text in the stage's message catalog. Preserve source
  locations and useful errors across imports, generics, and LSP consumers.
- Keep comments short. Explain why a choice or constraint exists and which edge
  case matters. Public doc comments describe the contract, ownership, and errors.
- If a compiler limitation forces awkward stdlib code, identify the missing
  capability and propose the proper fix. Implement it when within the task's scope.

## One compiler and its language server

The Rust crate in `bootstrap/stage0/agc` is the definitive compiler. "Stage0" in
paths and older notes means this compiler. The language server, `aglsp` in
`bootstrap/aglsp`, is a Rust crate that uses the compiler as a library: fix a
wrong diagnostic or type in the compiler, not in the server. See
[docs/language-server.md](docs/language-server.md). Stage1, the compiler written
in Silver, and the language server written in Silver are archived in
`CierCier/silver-stage1` and `CierCier/silver-aglsp`; do not add to them.

- A new safety or soundness rule (unsafe boundaries, casts, exhaustiveness,
  definite initialization, traits, Send/Sync, borrows and ownership) goes into
  `bootstrap/stage0/agc/src/semantic/` with a case in `tests/safety/`.
- `tests/safety/known_failures.txt` lists cases that stage1 handled and this
  compiler does not yet. Port the rule and remove the case from the list. Do not
  add a case to the list to get a change through.
- `agc check --target <triple> file.ag` accepts any target.

## Builds and verification

All commands below run from the repo root. The default Cargo output is `target/`.
Use `nix develop` or the existing direnv shell for the LLVM 22 toolchain. Test
tools belong in the dev shell, not runtime package dependencies.

| Task | Command |
| --- | --- |
| Build the compiler | `cargo build -p agc` |
| Build every tool and the Rust FFI | `cargo build --workspace` |
| Check a file | `cargo run -p agc -- check path/to/file.ag` |
| Run a file | `cargo run -p agc -- run path/to/file.ag` |
| Stdlib suite | `python3 tests/run_tests.py --no-tui --jobs 4` |
| Focused stdlib tests | `python3 tests/run_tests.py --no-tui string vec collection_drop_glue` |
| Safety suite (compile-fail, run-trap, compile-pass, run-pass) | `python3 tests/run_safety_tests.py` |
| Build the language server | `cargo build -p aglsp` |
| Language server protocol suite | `python3 scripts/check_lsp.py --server target/debug/aglsp` (`-k <name>` for matching scenarios, `--list` to enumerate) |
| Every suite (Rust tests, stdlib, safety, language server) | `nix run .#check` |

- Test observable behavior, failure paths, output, and resource cleanup.
  Source-presence checks and a successful compile alone do not prove behavior.
- Keep at most 124 runnable test programs, focused on standard-library behavior.
  Extend the relevant stdlib fixture instead of adding smoke suites. Rules that
  reject a program or trap belong in the safety suite.
- Run focused checks while developing. Before committing compiler or stdlib
  behavior changes, build the Cargo workspace, then run the complete
  stdlib and safety suites. Run the language server suite after changing the
  server or the compiler's frontend.
- Rebuild the compiler after Rust edits. Identify the actual compiler used in
  results.
- Exercise package/workspace commands through `agc build`, not only isolated files.
- Old plans, cached executables, and test counts are not proof of current completion.
- The integration harness opts selected fixtures into `--leak-check`.
- Performance work needs a representative before/after benchmark. Keep workload,
  build flags, concurrency, and execution model comparable. For comparative
  performance reports use at least 10 runs and the median, with latency percentiles
  when relevant. Include measured results in the commit or PR when applicable.
- Report failed, skipped, and unrun checks explicitly. Documentation-only changes
  need link, command, and consistency checks; they do not require a compiler rebuild.

## Git and documentation

- Work on a branch. Do not mix unrelated changes or publish directly to `main`.
  Commit and publish when authorized by the active task; historical requests are
  evidence of preferred workflow, not authorization to push or merge now.
- Keep commits atomic. Finish and verify a change before beginning another.
  Name the behavior changed, without "phase N", numbered plan steps, or model
  coauthor trailers. Follow nearby commit conventions.
- Use PRs for review when publishing. If Greptile or another reviewer is requested,
  allow time for it to finish, verify each finding, fix valid findings, and check
  the updated head. The maintainer chooses when to merge unless explicitly delegated.
- Keep public behavior docs and examples synchronized with the implementation.
  Remove obsolete instructions within the edited scope. Verify language examples.
- Keep `todo.md` and `handoff.md` at the repo root, ignored and uncommitted. Use
  stable issue IDs, status, concrete evidence, and next actions in local trackers.
  Do not commit temporary plans, raw transcripts, or references to private plans
  in commit/PR text. Avoid multiplying progress documents.
- Hand off what changed, why, verification results, and remaining limits. Never
  call a migration complete merely because a smaller gate passed.
