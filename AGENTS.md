# Working on Silver

These rules apply to the whole repository and to every agent. The current
task's instructions take precedence.

## Before you edit

1. Read [SYNTAX.md](SYNTAX.md) before reading or writing Silver code, and
   [docs/compiler-guide.md](docs/compiler-guide.md) before compiler work.
2. Check `git status`, the branch and the diff. Keep work that is not yours.
3. Read the nearby code and tests.
4. If root `todo.md` or `handoff.md` exist, use them as local notes and check
   their claims against the tree. Never commit them.

## Making a change

1. Work on a branch, one coherent change at a time. Finish and verify it before
   starting the next.
2. Find the root cause. A fix for a bug comes with a test that fails without it.
3. Update everything the change touches in the same PR: code, tests, docs and
   examples. Remove text that is no longer true.
4. Run the [checks](#builds-and-verification) and read the whole diff.
5. Commit atomically. The subject names the behavior that changed, without phase
   numbers or model coauthor trailers.
6. Open a PR with the template: what changed, why, the checks run and their
   results, and what is left. Report failed, skipped and unrun checks.
7. Verify each review finding before acting on it. Fix the valid ones and check
   the new head. The maintainer decides when to merge; never push to `main`.

Ask the maintainer about syntax and public API choices, with a concrete example
of each option. Settle routine details from the source and tests.

## Changing the language

`docs/spec/` is the authority on what Silver programs mean, and
`docs/spec/changing-silver.md` is the process for changing it. SYNTAX.md is the
guide with examples.

- A PR that changes what Silver accepts, rejects or does updates `docs/spec/`,
  SYNTAX.md where it shows the feature, and the tests.
- If the spec and the compiler disagree, one of them has a bug. Say which, and
  don't quietly change the spec to match.
- If the spec leaves a question open, ask the maintainer. Never write a guess in
  as a rule.

## Code

- Check actual Silver syntax; it is not Rust. Items are public by default, and
  `private` hides them.
- Use existing std functions, traits and shims. No speculative frameworks,
  compatibility layers, placeholders or wrapper chains.
- Keep parsing, symbol registration, type checking, ownership analysis,
  monomorphization and code generation separate. Take sizes and calling
  conventions from the target layout and ABI interfaces.
- Prefer references for state the caller owns. Use raw pointers only where the
  memory or FFI contract needs them. Account for moves, temporaries,
  reinitialization, overwrites, returns and scope exits.
- A struct's fields are dropped after its own destructor, so never drop them by
  hand. An enum with its own `Drop` manages its payloads.
- Never guess or fail silently. Return structured errors, and emit a diagnostic
  that says why. Diagnostic text lives in the compiler's message catalog.
- Comments are short and explain why. Public doc comments state the contract,
  ownership and errors.
- If a compiler limit forces awkward std code, fix the compiler or report the
  limit.

## Where things live

- `bootstrap/stage0/agc`: the compiler, in Rust. "Stage0" in paths and older
  notes means this compiler.
- `bootstrap/aglsp`: the [language server](docs/language-server.md), which uses
  the compiler as a library. Fix a wrong diagnostic or type in the compiler.
- `std/`: the standard library, in Silver.
- Safety and soundness rules go in `bootstrap/stage0/agc/src/semantic/`, each
  with a case in `tests/safety/`.
- `.claude/skills/`: working notes from papers on borrowing, closures and unsafe
  code, with checked examples. Read the matching one before changing the borrow
  checker or a std type with raw pointers. `docs/spec/` decides where they differ.
- The compiler and language server written in Silver are archived in
  `CierCier/silver-stage1` and `CierCier/silver-aglsp`. Don't add to them.

## Builds and verification

Run from the repo root, inside `nix develop` or direnv (LLVM 22).

| Task | Command |
| --- | --- |
| Build every tool and the Rust FFI | `cargo build --workspace` |
| Check or run a file | `cargo run -p agc -- check file.ag` (`run` to run it, `--target <triple>` for another target) |
| Standard library suite | `python3 tests/run_tests.py --no-tui --jobs 4` (add names to select tests) |
| Safety suite | `python3 tests/run_safety_tests.py` |
| Language server suite | `python3 scripts/check_lsp.py --server target/debug/aglsp` (`-k <name>` to select, `--list` to list) |
| Everything, with the Rust tests | `nix run .#check` |

- While developing, run only the affected tests. Before committing a compiler or
  std change, rebuild the workspace and run the standard library and safety
  suites. After a change to the server or the compiler's frontend, run the
  language server suite too.
- Test behavior, failure paths and cleanup. A successful compile proves little.
  Build cross-module changes with and without `--no-cache`.
- Keep at most 124 test programs in `tests/`: extend an existing one. Programs
  that must be rejected or trap belong in the safety suite.
- A performance claim needs a before and after benchmark with the same workload
  and flags, at least 10 runs, and the median.
- A documentation change needs its links, commands and examples checked, not a
  compiler rebuild.
