# Sanitizer architecture

This document describes how `-fsanitize` is implemented across the compilers,
the standard library, the linker step, the report pipeline, and `aglsp`. For
usage, flags, and examples, see [sanitizers.md](sanitizers.md). The decision
record is the 2026-12-05 entry in
[internal/architecture-decisions.md](internal/architecture-decisions.md).

## Design summary

Default Linux builds stay freestanding: `_start`, `-nostdlib`, and Silver's own
mmap allocator. A sanitized build switches the whole program to the C runtime
and `libasan`:

| Layer | Default build | Sanitized build (`address` or `leak`) |
| --- | --- | --- |
| Entry point | `std.sys.entry` defines `_start` | `std.sys.entry` defines C `main`; `__libc_start_main` calls it |
| User `main` | Emitted as `main` | Emitted as `__silver_main`, called through `__silver_invoke_main` |
| Allocator | Silver mmap allocator with headers | `libasan`-intercepted `malloc`, `calloc`, `realloc`, `posix_memalign`, `free` |
| Memory intrinsics | SIMD fast paths on x86_64 | Scalar loops; libc-named shims renamed to `silver_*` |
| Threads | Raw `clone()` with an mmapped stack | `pthread_create` + `pthread_detach` |
| `exit` | `exit_group` syscall | libc `exit` |
| Codegen | Line-table DWARF | Full DWARF and `frame-pointer=all`; under `address`, also `sanitize_address` and the LLVM `asan` pass (leak-only builds do not instrument memory accesses) |
| Link | `ld.lld` (or `cc -nostdlib`) | `cc -fsanitize=... -no-pie -g`, without `-nostdlib` |

The static checker is independent of this switch. It runs in the stage1
frontend whenever a sanitizer cfg key is set, and always in `aglsp`.

## Pipeline

```text
silver.toml sanitize ─┐
-fsanitize=LIST ──────┼─> SanitizerConfig ──> validate (static, leak-check, target)
-fno-sanitize=LIST ───┘          │
                                 ├─> cfg keys sanitize.address / sanitize.leak
                                 │      ├─> std selects the CRT/libasan branches
                                 │      └─> stage1 static checker (sanitizer_check.ag)
                                 ├─> object cache key "|sanitize=..."
                                 ├─> codegen: __silver_main, thunk, attributes, DWARF, asan pass
                                 └─> link: cc -fsanitize=... -no-pie -g
                                                 │
agc run ──> fork/pipe, ASAN_OPTIONS, SILVER_ASAN_DRIVER=1 ──> sanitizer_report.ag renders review
standalone binary ──> std/rt/sanitizer.ag callback renders review
aglsp ──> static diagnostics + quick fixes; silver.runSanitizer runs agc run
```

## Configuration

Stage1: [libs/agc/src/frontend/sanitizer.ag](../libs/agc/src/frontend/sanitizer.ag).
Stage0: `resolve_sanitizers` in
[bootstrap/stage0/agc/src/driver.rs](../bootstrap/stage0/agc/src/driver.rs).

- `SanitizerConfig { address, leak, leak_disabled }`. `sanitizer_detect_leaks`
  is true when `leak` is set, or `address` is set and `leak_disabled` is not.
  This models "`address` implies `leak` unless `-fno-sanitize=leak`".
- Precedence: nested manifests follow innermost-wins (`child target > child package > parent target > parent package`), and CLI `-fsanitize` / `-fno-sanitize` flags apply afterwards in exact command-line order. An explicit empty `sanitize = ""` in a manifest is rejected as a parse error in both stages. Stage0 `agc test` compiles each test from its source path, so it passes the target's resolved manifest default as `--sanitize` before the CLI flags; tests discovered outside `[test.*]` targets use the package default. Stage1 has no workspace `test` command yet.
- Validation (`sanitizer_validate_build` in stage1, `resolve_sanitizers` in
  stage0) rejects empty sanitizer lists/tokens, unknown names (only `address`
  and `leak` are accepted), `--static`, and `--leak-check`. For builds and runs
  (everything except `agc check`), both compilers also reject non-Linux hosts,
  non-Linux triples, foreign Linux architectures, and foreign Linux C ABIs
  (such as `musl` on a `gnu` host), because the sanitized link uses the host
  `cc` and the host `libasan`. A triple is Linux only when its OS component
  (the third component, or the second in `arch-linux-abi` form) is exactly
  `linux`; a vendor such as `x86_64-linuxish-none` does not match. Stage1 uses
  `sanitizer_triple_linux_start`, stage0 `target_os_is_linux`. `agc build
  --emit` resolves and validates the same configuration before it emits.
- `sanitizer_apply_cfg` clears and re-applies the reserved `sanitize.address`
  and `sanitize.leak` keys after user `--cfg` processing (stage0 strips user
  assignments to those keys before pushing the resolved ones), so `@cfg(sanitize.*)`
  always matches codegen and runtime settings. All std branching goes through
  these keys, so the library never reads compiler flags directly.
- `sanitizer_append_cache_key` appends `|sanitize=...` to the stage1 object
  cache identity. Stage0 adds `sanitize_address` and `sanitize_leak` to the
  module-loader and build-graph fingerprints. Sanitized and unsanitized
  objects never share a cache entry.

### Stage0 and stage1 differences

Flag parsing, precedence, conflict checks, target checks, manifest inheritance,
`#[no_sanitize]`, codegen attributes, DWARF emission, pass wiring, and linking
match between stage0 and stage1. Only two architectural differences remain:

| Behavior | Stage1 | Stage0 |
| --- | --- | --- |
| Static checker | Yes | No (stage1 is the reference checker) |
| `agc run` report formatting | Driver-side (`sanitizer_report.ag`, covers ASAN and LSan) | In-binary callback (`std/rt/sanitizer.ag`, covers ASAN) |

Stage0 only needs to build sanitized programs; it does not need to duplicate
stage1's static checks or report renderer (see `AGENTS.md`, "Which compiler
checks what").

## Static analysis

File: [libs/agc/src/frontend/sanitizer_check.ag](../libs/agc/src/frontend/sanitizer_check.ag).

- **Hook.** `typecheck_expr.ag` calls `sanitizer_check_body` after a body is
  type-checked. Findings go to `AstPool.sanitizer_diagnostics`. The driver
  merges them into the lint diagnostics, so they are warnings and `-Werror`
  promotes them.
- **Scope.** Only bodies in the primary file (`span.file == 1`) are checked,
  so std and imported modules produce no findings. The check runs when the cfg
  contains `sanitize.address` or `sanitize.leak`, or when
  `AstPool.force_sanitizer_check` is set (by `aglsp`). Leak checks need
  `sanitize.leak` or the force flag.
- **Model.** Each local has a `SanLocal` record with a `SanPtrState`:
  `Unknown`, `Null`, `HeapLive`, `Freed`, `StackAddr`, or `Escaped`, plus the
  allocation, free, and origin spans (and `is_static` storage duration) for
  related-site notes. Assignments update state through `san_apply_rhs_state`
  and warn before overwriting an unfreed `HeapLive` local. Branches, ternaries,
  short-circuit `&&`/`||`, and match arms snapshot full local state, apply null
  guards, isolate arm bindings, and join reachable continuations with
  `san_join_locals` (clearing the stack origin name when `StackAddr` paths
  disagree). Only definite bugs are reported. `defer` statements are queued and
  applied in LIFO execution order at scope exits and early returns, so
  `defer free(p);` satisfies leak checks (including `if` blocks inside `defer`)
  while `defer free(p); free(p);` reports `double-free`. A deferred block only
  sees locals declared before its `defer`, so a later shadowing local does not
  capture its effects, and leaving a scope pops only that scope's defers.
  `break` and `continue` run the defers queued inside the loop and check leaks
  of locals declared inside it. A `while` condition guard applies before the
  body, so `while (false)` bodies are unreachable. The right operand of
  `&&`/`||` is joined with the short-circuit path, or adopted outright when
  the left operand cannot short-circuit (`true && free_and_check(p)`). In
  `value ? fallback`, the fallback is checked only when `value` can be absent
  (null), and adopted outright when it is definitely null. Each allocation
  site reports one `leak` per body. A `for` step is checked only when the
  body falls through or reaches a `continue`. Passing, storing, or returning a
  live heap pointer marks it `Escaped` (a stack address keeps `StackAddr` for
  stack-escape checks), whereas reading a pointee (`*p`,
  `p.field`, `p[i]`) does not. Taking `&p` also drops a `Null`, `Freed`, or
  `StackAddr` fact about `p`, because the holder may overwrite it.
- **Checks.** Constant index (with exact integer cast evaluation) against a
  fixed array length (`bounds`); access through a `Null` local or a `(T*)0`
  literal (`null-deref`); access through a `Freed` local (`use-after-free`);
  `free` of a `Freed` local (`double-free`, ignoring null frees); return of a
  non-static `StackAddr` local (`stack-escape`); a `HeapLive` non-parameter
  local on overwrite, early return, or scope exit (`leak`).
- **Recognized calls.** Resolved non-local top-level functions with matching
  pointer/void signatures: `alloc`, `alloc_n`, `alloc_array`, `alloc_uninit_n`,
  `try_alloc`, `try_alloc_n`, `malloc`, `calloc`, `silver_rt_alloc`,
  `silver_rt_alloc_zeroed`; release: `free`, `mem_free_impl`, `silver_rt_dealloc`.
- **Message shape.** `sanitizer[<kind>]: ...` with a note at the related site
  that holds `review: ...; fix: ...`. `aglsp` keys its quick fixes on the
  `sanitizer[<kind>]` prefix.

## Code generation

Stage1: [context.ag](../libs/agc/src/backend/llvm/context.ag),
[generator.ag](../libs/agc/src/backend/llvm/generator.ag),
[debug_info.ag](../libs/agc/src/backend/llvm/debug_info.ag),
[optimization.ag](../libs/agc/src/backend/llvm/optimization.ag).
Stage0: `codegen/llvm_ir/{mod,generate,entry}.rs`.

1. **`main` renaming.** `llvm_free_function_symbol_for` emits a user `main`
   that has no `#[link_name]` as `__silver_main`. `std.sys.entry` then owns the
   C `main` symbol.
2. **Entry thunk.** `llvm_emit_entry_point` (stage0:
   `emit_sanitize_entry_thunk`) emits `i32 __silver_invoke_main()`. It returns
   0 for a `void` `main`, returns an `i32` result directly, and casts any other
   integer width to `i32`. If the module has no C `main` (a program built
   without std's entry), the compiler also emits a `main` that calls the thunk.
3. **Attributes.** `llvm_apply_sanitize_attributes` (stage0:
   `apply_sanitize_attributes`) runs over every defined function after
   generation, so monomorphized generics are covered. It adds
   `"frame-pointer"="all"` to all functions except `_start`. Under `address`
   it adds `sanitize_address`, except to generated entry wrappers
   (`__silver_invoke_main` and the synthetic fallback `main`) and functions,
   methods, or generic specializations recorded in `no_sanitize_fns` from
   `#[no_sanitize("address")]`, `#[no_sanitize("all")]`, or bare
   `#[no_sanitize]`. A generic template's `#[no_sanitize]` applies to each of
   its specializations, and only to those of that template (stage0 copies the
   attribute onto specializations during monomorphization). Source calls and
   references to `main` resolve to `__silver_main` when user `main` was renamed.
4. **Debug info.** The compile unit uses `LLVMDWARFEmissionFull` instead of
   line tables only. GCC's `libasan` symbolizes through its built-in
   `libbacktrace`, which needs full DWARF to resolve `.ag:line` frames.
5. **Pass pipeline.** `llvm_pass_pipeline` returns `asan` at `-O0` and
   appends `,asan` to the optimization pipeline at `-O1` and above. Stage0
   uses the same pipeline strings (with `sroa` in place of `mem2reg`).
6. **Object splitting.** Stage0 does not split a module into per-function ELF
   objects under sanitizers, so each object carries one `asan.module_ctor`.

## Standard library

All branches are selected by `@cfg(sanitize.address)` or `@cfg(sanitize.leak)`.

| File | Sanitized behavior |
| --- | --- |
| [std/sys/entry.ag](../std/sys/entry.ag) | Defines `__silver_crt_main` with `#[link_name("main")]` and `#[no_sanitize("address")]`. Under `address`, it installs the report callback unless `SILVER_ASAN_DRIVER=1` is in `envp`. Then it stores argc, argv, and envp, runs `__silver_cpu_init`, calls `__silver_invoke_main`, joins registered threads, flushes I/O, and returns to `__libc_start_main` so LeakSanitizer runs at exit. |
| [std/mem/alloc.ag](../std/mem/alloc.ag) | `mem_alloc_impl` and related functions call libc through `extern "C"` declarations with `#[link_name("malloc")]` and similar, with the same overflow size bounds as the unsanitized allocator before calling `realloc`/`calloc`. Alignment 16 or less uses `malloc`/`realloc`/`calloc`; larger alignment uses `posix_memalign` and copies on realloc using `malloc_usable_size`. Silver's own `malloc`, `calloc`, `realloc`, and `free` definitions are renamed to `silver_*` so they do not interpose on `libasan`. |
| [std/mem/memory.ag](../std/mem/memory.ag) | Takes scalar paths instead of x86_64 SIMD/inline-asm paths (including in `silver_rt_memset`, `silver_rt_memcpy`, and `silver_rt_memmove` under `sanitize.address`) so wide loads cannot cross into poisoned redzones and bulk accesses remain ASan-visible. `memchr`, `memcmp`, `bcmp`, `strcmp`, and the other libc-named shims are renamed to `silver_*` so the `libasan` interceptors stay in effect. |
| [std/thread.ag](../std/thread.ag) | `thread_spawn_claimed` calls `pthread_create` and `pthread_detach`, so `libasan` registers the thread's stack and allocator cache. `thread_entry` returns instead of calling `thread_exit`. |
| [std/rt/thread_registry.ag](../std/rt/thread_registry.ag) | `thread_await_exit` waits on `rec.done` instead of the `ctid` futex. The kernel does not clear `rec.ctid` for a `pthread_create` thread. |
| [std/process.ag](../std/process.ag) | `exit` calls libc `exit` (Silver's symbol is renamed `silver_exit`), so LeakSanitizer's exit hook runs. |
| [std/rt/backtrace.ag](../std/rt/backtrace.ag) | Frame-pointer walkers are `#[no_sanitize("address")]`. They read stack memory that ASAN may have poisoned. |
| [std/rt/sanitizer.ag](../std/rt/sanitizer.ag) | `__silver_asan_install` registers `__silver_asan_report_cb` through `__asan_set_error_report_callback`, and exports the only `__asan_default_options` (`detect_leaks` from `sanitize.leak`, plus `allocator_may_return_null=1`). The callback does not allocate. It finds the first non-runtime `.ag` frame (preserving spaces in file paths) for the access, the free site, and the allocation site, then prints source snippets, carets, `review:`, and `fix:` to stderr with raw `write` calls. |

## Linking

Stage1: [bin/agc/src/native_backend.ag](../bin/agc/src/native_backend.ag).
Stage0: [bootstrap/stage0/agc/src/link.rs](../bootstrap/stage0/agc/src/link.rs).

- The linker is `cc` (stage1 honors `SILVER_STAGE1_CC`). Stage0 skips the
  `ld.lld` path for sanitized builds.
- The arguments add `-fsanitize=address` (or `-fsanitize=leak` when only
  `leak` is set), `-no-pie`, and `-g`. They omit `-nostdlib`, so the CRT,
  libc, and `libpthread` are linked.
- Stage1 skips its own dynamic-linker handling, because `cc` adds the
  interpreter and `DT_NEEDED` entries.
- `-no-pie` is needed because Silver emits non-PIC objects.

## Reports

### `agc run` (stage1)

`native_run_sanitized` forks the program with stderr on a pipe and stdout
inherited. The child environment is the parent environment plus:

- `ASAN_OPTIONS=allocator_may_return_null=1:<existing>:detect_leaks=0|1:symbolize=1`
- `SILVER_ASAN_DRIVER=1`, which tells `std.sys.entry` not to install the
  in-binary callback, so the review prints once.

Ordinary stderr lines stream immediately to stderr. Only candidate sanitizer
reports are buffered (up to 1 MiB, falling back to raw streaming on overflow),
and every poll iteration first checks `sys_wait4(..., WNOHANG)`. Once the
program exits, stderr is read for at most 250 ms, so a descendant that keeps
writing to the inherited pipe cannot keep `agc run` alive. `sys_wait4`
returns `-EINTR` as is; `native_run_sanitized` retries it at each call site
and checks the returned PID before decoding the exit status. When a report is captured, the parser in
[libs/agc/src/tooling/sanitizer_report.ag](../libs/agc/src/tooling/sanitizer_report.ag)
builds `SanitizerFinding` records (kind, access, frames, free site, allocation
site). `sanitizer_populate_review_and_fix` adds the review and fix text, and
`sanitizer_render_findings` prints the snippets. `sanitizer_extract_user_stderr`
keeps any program stderr that preceded the sanitizer banner. `-v` or `SILVER_SANITIZER_RAW=1` also
prints the raw `libasan` output. The exit code is the child's exit code, or
128 plus the signal number.

### Standalone binaries and stage0 `agc run`

Without `SILVER_ASAN_DRIVER=1`, the callback in `std/rt/sanitizer.ag` prints
the Silver review after `libasan`'s report. Stage0 `agc run` only sets
`ASAN_OPTIONS`, so it relies on this callback.

## Language server

Files: [bin/aglsp/src/sanitizer.ag](../bin/aglsp/src/sanitizer.ag),
`actions.ag`, `capabilities.ag`, `main.ag`.

- **Diagnostics.** The editor diagnostics path
  (`libs/agc/src/tooling/diagnostics.ag`) sets `force_sanitizer_check`, so static findings
  publish for every open document without `-fsanitize`. The related-site note
  becomes `relatedInformation`.
- **Quick fixes.** `append_sanitizer_quick_fixes` maps `sanitizer[leak]` to an
  inserted `defer free(x);` inside the allocation's block (an "overwritten
  before being freed" leak instead gets `free(x);` before the assignment,
  only for a plain `x = ...;` whose right side does not read `x`, so not for
  `x = x.next;` or `x += 1;`),
  `sanitizer[double-free]`
  to deleting only the duplicate `free(x);` statement span (with its `defer`
  keyword when the deferred call is the duplicate), and
  `sanitizer[null-deref]` to wrapping a line that holds one non-declaration,
  non-return statement in a null guard. The variable name comes from the quoted identifier in the
  message.
- **`silver.runSanitizer`.** The server advertises it in
  `executeCommandProvider`. `SanitizerDispatcher` parks the request and sends
  it to a background `sanitizer_worker` thread so the LSP dispatcher stays
  responsive to hover, cancellation (`$/cancelRequest`), and `shutdown`. The
  worker runs `agc run -fsanitize=address -o <private path>` in its own
  process group with `SILVER_SANITIZER_RAW=1` and child stdin/stdout
  redirected to `/dev/null`. The binary goes to a per-run path under
  `$TMPDIR` (or `/tmp`) and is removed afterwards, so the binary stays out
  of the editor's working directory unless `TMPDIR` points there; a relative
  `TMPDIR` resolves against that directory. The program itself still runs
  there, so its own relative-path writes land there.
  A close-on-exec status pipe reports an `execve` failure, which completes the
  request with error `-32603`. Cancellation and timeout send SIGTERM to the
  whole group, then SIGKILL to any member alive after 100 ms, and reap the
  leader. The run ends when `agc` exits: stderr is read for at most 250 ms
  after that, and output from a descendant that keeps the pipe open is
  ignored. Before a report starts only the last 8 KiB of stderr is kept; a
  report cut off at the capture limit marks the run `incomplete` and installs
  no locations. On completion the dispatcher parses stderr with
  `sanitizer_report.ag`, groups findings by primary source URI, and stores
  them in `Document.runtime_diagnostic_items` (composed with checker
  diagnostics through `diagnostics.ag` for both push and pull reports). It
  clears obsolete runtime findings from prior runs. A file edited in the
  editor after the request, whose editor text differs from the file on disk,
  or whose file was modified on disk after `agc` started, keeps no runtime
  findings; their count is reported as `withheld`. A document the server first
  loads from disk during the run does not count as edited. The same check
  drops an allocation or free location in such a file from a finding's
  related information. The disk check compares modification times, not the
  bytes `agc` read: for a file the editor does not hold, an edit within one
  file-timestamp tick after `agc` starts, or one that restores the old mtime,
  goes unnoticed. Closing that gap needs `agc` to report fingerprints of the
  sources it compiled. Any edit that changes a document's text also clears
  its runtime findings. Pull clients get one `workspace/diagnostic/refresh` when findings
  change. The result is `{ ok, exitCode, findings, withheld, incomplete }`.

## Tests

- `tests/safety/sanitize_*.ag` (12 cases, stage1 only): static findings and
  clean near-misses, runtime stack, heap, and global out-of-bounds access,
  heap use-after-free, double free, an LSan leak, invalid flags, flag
  conflicts, and `@cfg(sanitize.*)` with `#[no_sanitize]`. Runtime cases are
  `run-trap` cases that assert on stderr (for example `previously freed at`
  and `fix:`).
- `tests/run_tests.py --sanitize address` builds the stdlib suite with
  sanitizers. `SANITIZE_SKIP` excludes `allocator_threads_test`, which uses raw
  `clone()`.
- `scripts/check_lsp.py`: static diagnostics, all three quick fixes, and a
  live `silver.runSanitizer` run.

## Limits

- Runtime sanitizers need a Linux host building for the same target.
  `agc check -fsanitize=...` runs the static checks on any target.
- Threads created with `thread_spawn_raw` (raw `clone()`) are not registered
  with `libasan`.
- The static checker tracks locals inside one function body. It does not
  follow pointers through struct fields, globals, or calls, and it reports
  only paths where the state is definite.
- Only `address` and `leak` exist. Other sanitizers (thread, undefined
  behavior, memory) are not implemented.
