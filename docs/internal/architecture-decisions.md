# Silver: architecture decisions

A running log of design and architecture decisions in Silver (CierCier/silver).
`#N` means an issue or PR in that repository. Entries are in date order, oldest
first. What qualifies and how to report it: [README.md](README.md).
**Only the user approves changes here:** draft an entry, show it to them,
and write it only after they agree. Approved entries go at the bottom with
this template:

```
## YYYY-MM-DD: <decision in a few words>
- **Decision:** what was decided, and by whom if it was cier's call.
- **Why:** the reason.
- **Alternatives rejected:** what else was considered ("not recorded" if unknown).
- **PR/issue:** #N, #M
```

If a later decision reverses an earlier one, add a new entry and put
"Superseded by <date> entry" on the old entry's Decision line.

Entries before 2026-11-26 were reconstructed from merged PR descriptions, so
their "why" is what the PR said and alternatives are often unknown.

---

## 2026-07-20: Pure-Silver runtime and std with no libc
- **Decision:** Move the runtime (syscalls/errno, mmap allocator, memory intrinsics, formatting and print/abort ABI, GC heap, type registry) out of the Rust runtime into Silver under `std/rt` and `std/sys` ("Wave 1" of `docs/runtime-migration.md`).
- **Why:** a self-contained std that does not depend on libc or on the Rust runtime.
- **Alternatives rejected:** keeping the Rust `silver_runtime` crate.
- **PR/issue:** #5, #7, #8, #9, #10

## 2026-08-27: Frontend parses through the Elise lossless CST engine
- **Decision:** Replace the hand-written stage0 parser with Elise (CierCier/elise), a separate lossless green-tree parser with no Silver-specific types, plus a CST-to-AST lowering pass.
- **Why:** 3.57x faster frontend end to end, lossless trees for tooling, and a reusable engine.
- **Alternatives rejected:** the legacy hand-written parser.
- **PR/issue:** #19

## 2026-08-28: Place-based ownership model
- **Decision:** Ownership is tracked on places (`{local, projections}`) with a move-path tree, definite-initialization state, and one `TypeProperties {is_copy, needs_drop}` source of truth. Primitives, raw pointers and all-Copy structs copy implicitly; owned types (`String`, `Vec`, maps) move; `move x` is the explicit transfer. Drop elaboration uses direct, elided or flag-guarded drops.
- **Why:** deterministic Rust-like ownership with C-shaped syntax, with field-granular moves (`move x.a` leaves `x.b` live).
- **Alternatives rejected:** not recorded.
- **PR/issue:** #20

## 2026-10-16: Stage1 (self-hosted) owns all supported workflows
- **Decision:** Stage1 does frontend, lowering, type checking, LLVM generation, modules and command dispatch itself. The stage0 runtime bridge is removed; unsupported stage1 commands fail instead of delegating. Stage0 stays as the bootstrap compiler.
- **Why:** make the self-hosted compiler real rather than a front for stage0.
- **Alternatives rejected:** keeping stage0 as a runtime fallback.
- **PR/issue:** #30

## 2026-10-24: Lambdas lower to functions and capture structs
- **Decision:** Lambdas with no captures become plain function pointers. Capturing lambdas become a generated function plus a capture struct; reads capture by shared borrow, writes by mutable borrow, and consuming a non-Copy capture moves it in.
- **Why:** closures without a GC or hidden heap allocation.
- **Alternatives rejected:** not recorded.
- **PR/issue:** #48

## 2026-11-19: Structured borrowing for threads
- **Decision:** `launch f(&x)` lends a local to a thread, and the compiler guarantees the task is joined before the borrow ends (local `Task`, local task collection, or direct `wait`; unwaited borrowing tasks join at scope exit through `Task<T>` drop glue). Sync types take `&self`. The raw `thread_spawn(fn, i64)` API is removed.
- **Why:** threads could only share through globals, so real code passed addresses as integers.
- **Alternatives rejected:** the raw spawn API.
- **PR/issue:** #59

## 2026-11-25: CI runs stage0 only (superseded)
- **Decision:** Superseded by the 2026-11-30 "Build and test stage1 in CI" entry. CI dropped the stage1 build and suite to speed up the x86_64 job, and added a Windows x86_64 job.
- **Why:** CI runs were slow.
- **Alternatives rejected:** not recorded.
- **PR/issue:** #79

## 2026-11-26: Long runs go to GitHub checks
- **Decision (cier):** full suites and long builds run in GitHub checks from a pushed branch, not in the cloud session.
- **Why:** results stay with the branch in the checks cier already uses.
- **Alternatives rejected:** cier's computer, the cloud session now, a cloud run overnight.
- **PR/issue:** none (process decision)

## 2026-11-27: A bare local in a brace initializer is a copy
- **Decision (cier):** `{ .r = r }` copies `r`. Ownership moves only with an explicit `{ .r = move r }`.
- **Why:** moves should be visible in the source.
- **Alternatives rejected:** an implicit move in brace initializers.
- **PR/issue:** #87, #93 context

## 2026-11-27: Brace initializers take their type from the target
- **Decision:** a lone `{ ... }` in `return` or as a call or method argument takes the return type or the parameter type, in both compilers.
- **Why:** both compilers failed or silently dropped the argument.
- **Alternatives rejected:** not recorded.
- **PR/issue:** #92, #98

## 2026-11-27: Types that contain themselves by value are rejected
- **Decision:** a struct or enum that stores itself inline (directly, through enums, arrays, tuples, `Optional` or generic arguments) is an error at the declaration. The search stops at pointers, references, slices and function types, and is capped at 4096 instantiations.
- **Why:** stage0 overflowed its stack and stage1 failed only in codegen.
- **Alternatives rejected:** not recorded.
- **PR/issue:** #78, #100

## 2026-11-28: Stage1 gets a flow-sensitive move check, run per generic instance
- **Decision:** stage1's `move_flow.ag` tracks each owned local as a tree of places (Init / Empty / Maybe per path) and rejects moves across branches, loops, `break`/`continue`/`defer`, and owned element moves out of containers. Generic bodies are additionally move-checked per concrete instantiation, reporting only errors the generic check missed.
- **Why:** ownership errors at control-flow boundaries compiled and then double-freed. A generic body alone cannot know whether `T` is Copy.
- **Alternatives rejected:** not recorded.
- **PR/issue:** #34, #72, #77, #101

## 2026-11-28: Any local or parameter shadows a global function
- **Decision (cier):** a local or parameter shadows a same-named global function for its whole scope, callable or not. `i64 f = 3; f(1)` is "'f' is not callable".
- **Why:** ordinary lexical scoping, the same as every other name.
- **Alternatives rejected:** shadowing only by function-typed locals (what #102 did first).
- **PR/issue:** #70, #97, #102

## 2026-11-28: Generic callback arguments are checked at instantiation
- **Decision (cier):** stage1 checks callback arguments of a generic call once the type parameters are known, inside the per-instance check.
- **Why:** the eager indirect-call check rejected valid code such as `i64 invoke<T>(i64 (T) f) { return f(1); }`.
- **Alternatives rejected:** skipping the check whenever a type mentions a type parameter.
- **PR/issue:** #74, #102, #108

## 2026-11-28: A `T` parameter may carry a borrow; containers keep references
- **Decision:** a parameter of bare type `T` is a possible borrow origin, so `same(&t)` borrows `t`. A container that is given a reference keeps the loan, and references stored in fields are escape-checked.
- **Why:** references escaped through generics, containers and fields in both compilers.
- **Alternatives rejected:** not recorded.
- **PR/issue:** #71, #104, #109

## 2026-11-28: Stage1 has its own C ABI classifier and targets aarch64
- **Decision:** `backend/llvm/c_abi.ag` classifies C struct arguments for SysV64 and AAPCS64, and stage1 accepts x86_64 and aarch64 Linux targets.
- **Why:** stage1 passed C structs wrong and was x86-only.
- **Alternatives rejected:** not recorded.
- **PR/issue:** #66, #107

## 2026-11-28: Stage1 backtraces use DWARF line tables plus a post-link table
- **Decision:** stage1 emits line-tables-only DWARF 4, then parses each object's `.debug_line` and emits one extra object defining `__silver_bt_lines` for the runtime's backtrace lookup.
- **Why:** stage1 emitted no debug info at all, so backtraces had no line numbers.
- **Alternatives rejected:** not recorded.
- **PR/issue:** #68, #105

## 2026-11-30: Safety roadmap toward a type- and memory-safe Silver
- **Decision (cier):** aim for full type soundness and formal memory safety in phases P0 to P4 (tracking issue #110, sub-issues #111 to #149, milestones 7 to 11). The memory-safety architecture is an open decision in #137: Path A (Rust-style lifetimes), B1 (second-class references and safe Rc) or B2 (GC). The review recommends B1.
- **Why:** cier's goal for the language.
- **Alternatives rejected:** pending #137.
- **PR/issue:** #110, #137

## 2026-11-30: Stage1 is the only strict checker; stage0 is bootstrap-only
- **Decision:** new safety and soundness rules go into stage1 (`libs/agc/src/frontend/`) only, each with a `tests/safety/` case. Stage0 must parse every syntax form std and the compiler use, but need not enforce new rules; stage0-only bugs are fixed only if they break bootstrapping or miscompile. wasm32 and Windows code still builds with stage0 and is checked by stage1 (`agc check --target`).
- **Why:** every rule was being implemented twice and the two already diverged; Path A would mean two region engines.
- **Alternatives rejected:** keeping both compilers as strict checkers.
- **PR/issue:** #112, #153

## 2026-11-30: Build and test stage1 in CI
- **Decision:** a `linux-x86_64-stage1` job builds stage1 with stage0 and runs the stdlib, safety and LSP suites with it, and builds stage2. Reverses the 2026-11-25 entry.
- **Why:** stage1 regressions were invisible, and stage1 is now the reference checker.
- **Alternatives rejected:** stage0-only CI (#79).
- **PR/issue:** #111, #151

## 2026-11-30: Stage1 default builds use no LLVM optimisation
- **Decision:** a build without `-O` uses LLVM CodeGenLevelNone; also array init plans of Copy elements collapse to one leaf and all allocas go in the entry block.
- **Why:** 3 to 4x faster compiles (self-build 2m07 to 43 s).
- **Alternatives rejected:** not recorded.
- **PR/issue:** #152

## 2026-12-01: Borrow-check every method body
- **Decision:** stage1 runs the borrow scan on every impl and trait method, not only those that launch tasks or take locks. Accepted about +2.9% self-build time.
- **Why:** methods were unchecked; the check found a real alias in `std/crypto/sha256.ag`.
- **Alternatives rejected:** not recorded. Method escape checks split out to #159 (cier's choice).
- **PR/issue:** #114, #158, #159

## 2026-12-01: A local `const T*` is a pointer to const
- **Decision:** when a local's type is a pointer, a leading `const` qualifies the pointee and the binding stays reassignable. A non-pointer `const i32 x` is still a const binding.
- **Why:** parameters, fields and SYNTAX.md already read it that way; locals did not.
- **Alternatives rejected:** not recorded.
- **PR/issue:** #123, #160, #161, #162

## 2026-12-01: No `unsafe` keyword; unsafety is inferred
- **Decision (cier):** Silver has no `unsafe` keyword, blocks, `unsafe fn` or `unsafe impl`. Stage1 infers unsafe operations, reports each as a warning (`-Wunsafe`, `-Wno-unsafe`, `-Werror` applies), and the LSP shows the boundary as an inlay hint. The boundary is the innermost enclosing block (loop body, if/else branch, bare `{ }`, else the function body). First cut: no propagation to callers (#166), no per-function silencer, `self` field access and `__lock_*` locals exempt.
- **Why:** keep code free of ceremony while still showing where unchecked operations live.
- **Alternatives rejected:** `unsafe { }` blocks, `unsafe fn`, `unsafe impl`, `--unsafe-check=warn|error` (the earlier #117 proposal); marking the whole function as the boundary.
- **PR/issue:** #117, #118, #119, #120, #166, #167

## 2026-12-01: Iterator adapters are default methods on `trait Iterator`
- **Decision:** `map`, `filter`, `zip` (and `zip3`, `zip4`), `sum` and friends live as default methods in `std/iter.ag`. Stage0 now compiles trait default bodies (`semantic/trait_defaults.rs`). Since neither parser supports method turbofish, bounds fix associated types (`zip<Other: Iterator<Item = OtherItem>, OtherItem>`). `std/ops.ag` is source-inlined because cached modules hide trait impls from stage0.
- **Why:** cier asked for Rust-style iterator helpers.
- **Alternatives rejected:** method turbofish `x.f<T>()` (not parseable today).
- **PR/issue:** #168

## 2026-12-01: Operators auto-deref `&number` operands
- **Decision (cier):** arithmetic, bitwise and comparison operators auto-deref `&` references to numbers, `char` and `bool` (not raw pointers), so `x % 2 == 0` works with `&i64 x`.
- **Why:** iterator callbacks receive `&Item`, and explicit `*x` everywhere was noise.
- **Alternatives rejected:** not recorded.
- **PR/issue:** #168

## 2026-12-01: Lambda parameters inferred from the method signature, in a follow-up PR
- **Decision (cier):** untyped lambda parameters take their types from the method's function-type parameter once the receiver fixes the impl's type parameters; `(&x)` binds a copy of a Copy value (rejected for a by-value non-Copy argument); `for [a, b] in` desugars to a hidden item plus `let [a, b] = item;`. Done as a separate PR after #168.
- **Why:** stage1 lowers lambdas before type checking, so inference needed its own receiver-typing step (`LambdaLowering.method_argument_type`) and did not fit in #168.
- **Alternatives rejected:** folding it into #168.
- **PR/issue:** #168, #170

## 2026-12-02: Releases are cut by hand from a bump PR
- **Decision:** a "Bump Silver to vX" PR changes every version string; then cier tags `vX` on main and publishes a GitHub release with `silver-linux-x86_64-vX.tar.gz` from `scripts/create-linux-bundle.sh`. Claude builds the bundle and hands it over in project files.
- **Why:** there is no release workflow in CI, and cloud sessions cannot push tags or create releases.
- **Alternatives rejected:** not recorded.
- **PR/issue:** #173

## 2026-12-03: A declared result type fixes a method's open type parameters through a call chain
- **Decision:** when a method chain has a known expected type (stage1: the chain is a whole declaration initializer or `return` value; stage0: any expected type), a method's own type parameters that the receiver leaves open (`map`'s `Out`) are solved before its lambda argument is checked. They become placeholders, the declared result types of the calls after the method are applied in order, and the result is unified with the expected type. A parameter the chain does not fix stays open for the lambda body to decide; nothing is guessed. A `u8` scrutinee also matches `char` literal patterns (above U+00FF is an error).
- **Why:** #210: `Vec<Vec<i64>> g = text.line_slices().map((s) => s.iter().map((c) => match c { '#': 1, _: 0 }).collect()).collect();` typed the arms with the literal default (i128 in stage0, i32 in stage1) and needed casts.
- **Alternatives rejected:** inference variables for integer literals resolved after the statement (needs patching recorded types and monomorph requests in both compilers); re-checking the receiver once the outer type is known (repeats side effects such as move tracking).
- **PR/issue:** #210, #213

## 2026-12-05: `-fsanitize` links the C runtime and libasan; default builds stay freestanding
- **Decision:** `-fsanitize=address|leak` (CLI or `silver.toml` `sanitize`) switches a Linux build from `_start` + `-nostdlib` to CRT `main` + `cc -fsanitize=... -no-pie -g`. User `main` becomes `__silver_main` behind `__silver_invoke_main`; std switches allocator, memory shims, threads and `exit` on `@cfg(sanitize.*)`; `#[no_sanitize("address")]` opts a function out. A stage1-only static memory-safety pass and `aglsp`'s `silver.runSanitizer` share the same report format. Details: `docs/sanitizer-architecture.md`.
- **Why:** linking `libasan` through `cc` matches the LLVM `asan` pass ABI, runs `asan.module_ctor` and LeakSanitizer through `__libc_start_main`, tracks threads via `pthread_create`, and symbolizes `.ag:line` frames from full DWARF, without a custom sanitizer runtime or any change to default binaries.
- **Alternatives rejected:** emulating ASAN in the freestanding `--leak-check` allocator (cannot add stack or global redzones or instrument loads and stores); linking `libclang_rt.asan.a` with `-nostdlib` (not shipped in the Nix dev shell, and needs CRT and pthread initialization).
- **PR/issue:** #228

## 2026-12-05: Unparenthesized `if let`, per-arm `move [..]`, `__eq(str)` match patterns, and per-type `IntoIterator`
- **Decision:** `if let Pat = expr { ... }` is unparenthesized (rejecting `if (let ...)`); tuple-payload moves are written `move [a, b]` per arm rather than per binding; both `if let` and nested tuple patterns desugar during parsing/lowering. String-literal `match` patterns dispatch through `bool __eq(&self, str)` on non-enum types and require an unguarded catch-all arm in stage1. Stdlib iterators implement `IntoIterator` per type (`return self;`) rather than via a blanket impl.
- **Why:** matches Silver's existing unparenthesized `for-in`/`match`/`lock` forms, reuses existing move/drop tracking (`MatchArm.moves_payload` and `let [..]` destructuring), avoids hardcoding `Slice<u8>`/`String` in both compilers, and avoids introducing blanket trait matching + coherence checks.
- **Alternatives rejected:** `if (let P = e)` syntax; per-binding `Some([move a, move b])`; blanket `impl<I{Iterator}> IntoIterator for I` or compiler fallback in `for-in`; hardcoding `Slice<u8>`/`String` string-match codegen.
- **PR/issue:** pending PR on `feat/iterator-pattern-matching`

## 2026-12-11: Arrays and homogeneous tuples lend a Slice view for method calls
- **Decision (cier):** a method call on an array place or on a tuple whose elements share one type resolves on `Slice<T>` with the receiver rewritten as `receiver[:]`, so `for x in a`, `a.len()` and `a.iter()` work and the array or tuple is not consumed. Mixed tuples and temporaries get an error. Borrowed iteration of non-Copy elements (`for &x in`) is a separate follow-up.
- **Why:** #233; reuses the existing rule that an array passed to a `Slice<T>` parameter lends a view, with no new std code.
- **Alternatives rejected:** const generics (`impl<T, const N> IntoIterator for Array<T, N>`); a for-in-only index-loop desugar.
- **PR/issue:** #233
