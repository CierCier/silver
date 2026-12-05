# Silver: major problems

A running log of major problems hit while developing Silver (CierCier/silver):
bugs that cost real time, surprising root causes, and tooling or process
blockers. `#N` means an issue or PR in that repository. Entries are in date
order, oldest first. What qualifies and how to report it: [README.md](README.md).
**Only the user approves changes here:** draft an entry,
show it to them, and write it only after they agree. Approved entries go at the
bottom with this template:

```
## YYYY-MM-DD: <symptom in a few words>
- **Symptom:** what went wrong and where it showed up.
- **Root cause:** why ("unknown" if not found yet).
- **Fix / status:** what fixed it, or Open / Workaround / Fixed.
- **PR/issue:** #N, or "not filed"
```

When a problem is later fixed, propose the new Fix / status line (naming the
PR) to the user, and update it in place once they approve.

---

## 2026-11-26: The nix dev shell won't start in cloud sessions
- **Symptom:** `nix develop` fails in the cloud container, whose system LLVM is 18 (Silver needs 22).
- **Root cause:** the proxy returns 403 for the `github:nix-systems/default` flake input.
- **Fix / status:** Workaround. Point `--override-input systems path:<stub>` at a local stub flake. `nix print-dev-env ... > env.sh; source env.sh` avoids re-entering nix per command. The first entry built static libffi and took about 18 min once.
- **PR/issue:** none (environment)

## 2026-11-26: Stage1 leaks array elements after a computed-index move
- **Symptom:** `keep(move items[nx()])` drops only the moved element; the rest never drop. A match payload move from `items[nx()]` behaves the same. A constant index works.
- **Root cause:** stage1 had no owner-node state for computed indexes (stage0 does, via `resolve_lvalue_place`).
- **Fix / status:** Reads through computed indexes fixed by #94 and #150; stores to a computed index fixed by #164. A related stage1 leak is still open: reassigning a `move` payload binding inside a match arm doesn't drop the old value.
- **PR/issue:** #94, #115, #150, #164; arm-reassignment leak not filed

## 2026-11-26: macOS arm64 PR has a close race
- **Symptom:** in external PR #76, closing duplicated eventfds can crash; one-shot epoll events can fire twice with two waiters.
- **Root cause:** eventfd state shared without a lock across close/dup/dup2 and fork; kqueue can't serialize `EV_DISABLE` cheaply.
- **Fix / status:** Open. One-shot fixed for one waiter. Review draft in `reviews/pr76-review-draft.md` (not posted).
- **PR/issue:** #76

## 2026-11-27: GitHub refuses to merge stacked PRs from the API
- **Symptom:** merging #72, #85, #87 returned 403 "Merging stacked PRs via this endpoint is not supported"; auto-merge, update-branch and base changes also fail for PRs in a stack.
- **Root cause:** GitHub's stacked-PR feature has no API support.
- **Fix / status:** Workaround. Prepare the PR (merge main in by push, get CI green) and cier merges it in the web UI (squash). PRs only based on a stack branch can be retargeted.
- **PR/issue:** #72, #85, #87

## 2026-11-27: Force-push is blocked on Claude's branches
- **Symptom:** rebasing a pushed branch can't be pushed.
- **Root cause:** repository / session policy.
- **Fix / status:** Workaround. Merge main (or the old remote branch) into the branch instead of rebasing.
- **PR/issue:** #108

## 2026-11-27: Network tests fail in the cloud sandbox
- **Symptom:** `udp_test` and `dial_timeout_test` fail on both compilers in cloud sessions.
- **Root cause:** sandbox networking (a blackhole connect gets ECONNREFUSED, not ETIMEDOUT).
- **Fix / status:** Workaround. `SANDBOX_NET_SKIP` and `--skip-sandbox-net` report them as SKIP. Run suites inside the nix shell, or TLS and FFI tests fail too.
- **PR/issue:** #151

## 2026-11-27: Stage1 emitted no debug info
- **Symptom:** stage1 backtraces had no line numbers. Issue #68 assumed the line tables were only wrong.
- **Root cause:** stage1 emitted no DWARF at all; the runtime lookup also used the return address (off by one line after noreturn calls) and wrote a stray NUL.
- **Fix / status:** Fixed. DWARF line tables plus a post-link `__silver_bt_lines` object. Leftover: stage0 reports a multi-line call at its last argument's line.
- **PR/issue:** #68, #105

## 2026-11-27: Stage1 rejected generic callbacks
- **Symptom:** after #102, stage1 rejected `i64 invoke<T>(i64 (T) f) { return f(1); }` with "expected T, found i32".
- **Root cause:** the new indirect-call type check ran before type parameters were known.
- **Fix / status:** Fixed by checking at instantiation. Open: nested generic calls with the same `T` (`outer<T>` to `inner<T>`) skip the check. Stage0 still rejects the same program.
- **PR/issue:** #74, #102, #108

## 2026-11-27: A struct named like a type parameter confuses stage1
- **Symptom:** `struct T` plus a call with `GW<T>` skips the per-instance move check, and backend mono (`mono.ag:282`) crashes with exit 139.
- **Root cause:** stage1 interns type parameter `T` and struct `T` as one type.
- **Fix / status:** Open. An unpushed fix for a related false move error is in `patches/issue-77-caller-type-names.patch`.
- **PR/issue:** #101; not filed

## 2026-11-27: A stage1-built language server segfaulted
- **Symptom:** `aglsp` built by stage1 segfaulted in 106 to 113 LSP scenarios on main; a stage0-built `aglsp` passed.
- **Root cause:** not recorded.
- **Fix / status:** Fixed by 2026-11-30: the stage1 `aglsp` passed all 179 scenarios when #151 made the LSP suite a CI gate.
- **PR/issue:** #151

## 2026-11-30: Stage1 silently dropped `else if (@cfg)` branches
- **Symptom:** stage1 never saw `std.sys.os_wasi`, `os_windows`, or later branches of top-level cfg chains. Found the moment stage1 started checking wasm32 code.
- **Root cause:** the stage1 parser ended a top-level `if (@cfg) {} else if (@cfg) {} else {}` item at the `)` of the else-if condition; later branches became dropped fragments.
- **Fix / status:** Fixed in `ast.ag` and a `cfg_block_branches` helper.
- **PR/issue:** #112, #153

## 2026-11-30: Stage1 compiles were slow
- **Symptom:** stage1 self-build 2m07, an HTTP server 39 s (stage0: 0.9 s).
- **Root cause:** full LLVM optimisation by default, quadratic borrow return-status collection, per-element init plans for Copy arrays, stacksave allocas, slow name lookups.
- **Fix / status:** 3 to 4x faster. Still open: serial "typecheck expressions" (~10 s of self-build), no partitioned parallel emission, by-value enums forcing SelectionDAG.
- **PR/issue:** #152

## 2026-11-30: GitHub Projects boards unreachable from cloud sessions
- **Symptom:** couldn't create or clean the safety roadmap board.
- **Root cause:** Projects v2 needs GraphQL or `/users/...` REST, both blocked in cloud sessions.
- **Fix / status:** Workaround. cier runs `safety-roadmap/setup-safety-board.sh` locally. Labels and milestones work through the REST API.
- **PR/issue:** #110

## 2026-12-01: Borrow-checking methods found a real alias in std
- **Symptom:** `std/crypto/sha256.ag` called `self.process_block(&self.buf[0])`, aliasing `self` mutably and shared.
- **Root cause:** method bodies were never borrow-checked unless they launched tasks or took locks.
- **Fix / status:** Fixed. All methods checked; `process_buffer()` copies the block first. Also fixed a false positive where a member `.items` counted as a use of local `items`.
- **PR/issue:** #114, #158

## 2026-12-01: Stage1 leaked every element of loop-filled arrays
- **Symptom:** `items[i] = v` in a loop leaked each element.
- **Root cause:** assignment through a non-constant index skipped the pre-drop and never marked the element live.
- **Fix / status:** Fixed in `backend/llvm/stmt.ag`.
- **PR/issue:** #115, #164

## 2026-12-01: Stage0 leaked loop-condition temporaries
- **Symptom:** every call-result temporary in a `while`/`for` condition or `for` increment, except the last, leaked once per iteration.
- **Root cause:** conditions were not evaluated in their own scope with their own defers.
- **Fix / status:** Fixed (`emit_loop_condition`, `end_temporary_scope`). Stage1 was already correct.
- **PR/issue:** #116, #165

## 2026-12-01: Stage0 never compiled trait default methods
- **Symptom:** iterator helpers as `trait Iterator` defaults didn't exist on stage0; impls from cached std modules were invisible.
- **Root cause:** stage0 parsed default bodies but never copied them into impls; cached `.agm` modules hide trait impls.
- **Fix / status:** Fixed with `semantic/trait_defaults.rs`; `std/ops.ag` made source-inlined. Open: `where`-bounded defaults skip types whose bound impl lives in a cached module (`max()` over `Bytes` on stage0).
- **PR/issue:** #168

## 2026-12-01: Stage1 looped forever substituting nested adapters
- **Symptom:** `MapIter<MapIter<I, T, U>, U, Out>` hung stage1.
- **Root cause:** `resolve_subst` resolved bindings against each other repeatedly.
- **Fix / status:** Fixed. Substitution is simultaneous (a binding resolves only against earlier ones). Name default-method type params uniquely (`Out`, `Acc`, `Other`) to avoid clashes.
- **PR/issue:** #168

## 2026-12-01: Bootstrap segfault in `HashMapIter.next`
- **Symptom:** stage0-built programs crashed on `freq.iter().count()` and `map().collect()` over a HashMap (cier's Day 1 program).
- **Root cause:** on-demand generic instantiation built the payload layout of signature enums with the impl's type mapping (`K`, `V`) instead of the enum's own (`T`), so `Optional<HashMapEntry<i64, i64>>` got an 8-byte payload. `next()` wrote 24 bytes into a 16-byte slot and corrupted the stack.
- **Fix / status:** Fixed in `codegen/llvm_ir/symbols.rs`.
- **PR/issue:** #169

## 2026-12-01: Stage1 can't infer lambda parameters during lowering
- **Symptom:** untyped lambdas passed to `filter`/`map` couldn't get their parameter types in stage1.
- **Root cause:** stage1 lowers lambdas before type checking, so the method's function-type parameter isn't known at that point.
- **Fix / status:** Fixed in a separate PR: `LambdaLowering.method_argument_type` types the receiver chain from a copy of its nodes. Open: untyped lambdas inside generic functions or impls, and overloads whose function-type parameters disagree.
- **PR/issue:** #168, #170

## 2026-12-01: Inferred-unsafe warnings from std are mislabelled
- **Symptom:** `agc check tests/vec_test.ag` prints about 270 inferred-unsafe warnings from std code, labelled with the test file's path and lines. `aglsp`'s build prints 144.
- **Root cause:** not investigated; warnings are meant for the entry file only.
- **Fix / status:** Open. Shrinking the boundary is #120.
- **PR/issue:** #120, #167, #168

## 2026-12-01: Stage1 can't reassign a reference local from a `Vec` index
- **Symptom:** `r = &v[0];` fails in the stage1 backend with "cannot resolve assignment-value 'expression'".
- **Root cause:** unknown
- **Fix / status:** Open.
- **PR/issue:** found in #154; not filed

## 2026-12-01: Stage1 can't borrow a field element in a method
- **Symptom:** `&i64 r = &self.items[0];` inside a method fails in the stage1 backend with "cannot resolve local-initializer".
- **Root cause:** unknown
- **Fix / status:** Open.
- **PR/issue:** found in #158; not filed

## 2026-12-01: Stage1 can't compile a lambda returning an array literal
- **Symptom:** `(i64 x) => [x, x * x]` fails in the stage1 backend.
- **Root cause:** unknown
- **Fix / status:** Open. Tests avoid that shape.
- **PR/issue:** found in #170; not filed

## 2026-12-01: Stage1 can't index a `[i64]` slice parameter in a loop
- **Symptom:** a `[i64]` parameter indexed in a loop fails with the `Slice____index_get` monomorph unresolved; `Slice<i64>` with `import std.slice` works.
- **Root cause:** unknown
- **Fix / status:** Open. Use `Slice<i64>`.
- **PR/issue:** found in #167; not filed

## 2026-12-01: Stage1 `drop(&mut self)` fails LLVM verify
- **Symptom:** `impl Drop` with `void drop(&mut self)` fails LLVM verification in stage1. First noted earlier; exact date not recorded.
- **Root cause:** unknown
- **Fix / status:** Open. Repo tests use `drop(*self)`.
- **PR/issue:** not filed

## 2026-12-01: A user local named `__lock_*` hides unsafe operations
- **Symptom:** a user local whose name starts with `__lock_` skips the inferred-unsafe warning.
- **Root cause:** the exemption for compiler-generated lock locals matches by name.
- **Fix / status:** Open, part of the boundary audit.
- **PR/issue:** #120, #167

## 2026-12-02: Cloud sessions can't publish releases
- **Symptom:** pushing a tag returns 403 and creating a release via the API is "not permitted for this session type".
- **Root cause:** cloud session permissions.
- **Fix / status:** Workaround. Claude builds the bundle into `releases/` in project files; cier tags and publishes.
- **PR/issue:** #173

## 2026-12-05: Leaked `NIX_CFLAGS_LINK` links stage0 against host glibc 2.44 inside `nix develop`
- **Symptom:** `target/debug/agc` built inside `nix develop` fails to start with `libm.so.6: version 'GLIBC_2.44' not found` under the dev shell's glibc 2.42 loader.
- **Root cause:** `NIX_CFLAGS_LINK=-L/usr/lib` leaked from the outer shell into the `nix develop` Cargo link step.
- **Fix / status:** Workaround. Run `env -u NIX_CFLAGS_LINK nix develop -c ...` when building stage0.
- **PR/issue:** pending PR on `feat/iterator-pattern-matching`
