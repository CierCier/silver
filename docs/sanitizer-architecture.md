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
| Codegen | Line-table DWARF | Full DWARF, `frame-pointer=all`, `sanitize_address`, LLVM `asan` pass |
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
- Precedence: the manifest `sanitize` value (package, then target) applies
  first, then `-fsanitize` and `-fno-sanitize` flags in command-line order.
- Validation (`sanitizer_validate_build` in stage1, `resolve_sanitizers` in
  stage0) rejects empty sanitizer lists/tokens, unknown names (only `address`
  and `leak` are accepted), `--static`, and `--leak-check`. For builds and runs
  (everything except `agc check`), both compilers also reject non-Linux hosts,
  non-Linux triples, and foreign Linux architectures, because the sanitized
  link uses the host `cc` and the host `libasan`.
- `sanitizer_apply_cfg` adds `sanitize.address` and `sanitize.leak` to the
  `CfgSet`. Stage0 pushes the same keys into `cfg_flags`. All std branching
  goes through these keys, so the library never reads compiler flags directly.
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
  allocation, free, and origin spans for the related-site notes. Assignments
  update state through `san_apply_rhs_state`. Branches snapshot the state and
  join with `san_join_states`. When the paths disagree, a local that is
  `Freed` or `Escaped` on one path becomes `Escaped`, and any other local
  becomes `Unknown`. Only definite bugs are reported. A `defer` statement
  marks every local it mentions as `Escaped`, so `defer free(p);` satisfies
  the leak check. Passing a pointer to a call, storing it, or returning it
  also marks it `Escaped`.
- **Checks.** Constant index against a fixed array length (`bounds`); access
  through a `Null` local or a `(T*)0` literal (`null-deref`); access through a
  `Freed` local (`use-after-free`); `free` of a `Freed` local
  (`double-free`); return of a `StackAddr` local (`stack-escape`); a
  `HeapLive` non-parameter local at the end of the body (`leak`).
- **Recognized calls.** Allocators: `alloc`, `alloc_n`, `try_alloc`,
  `try_alloc_n`, `malloc`, `calloc`. Release: `free`.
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
   it adds `sanitize_address`, except to `main`, `__silver_invoke_main`, and
   functions recorded in `no_sanitize_fns` from `#[no_sanitize("address")]`
   or `#[no_sanitize("all")]`.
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
| [std/mem/alloc.ag](../std/mem/alloc.ag) | `mem_alloc_impl` and related functions call libc through `extern "C"` declarations with `#[link_name("malloc")]` and similar. Alignment 16 or less uses `malloc`/`realloc`/`calloc`; larger alignment uses `posix_memalign` and copies on realloc using `malloc_usable_size`. Silver's own `malloc`, `calloc`, `realloc`, and `free` definitions are renamed to `silver_*` so they do not interpose on `libasan`. |
| [std/mem/memory.ag](../std/mem/memory.ag) | Takes the scalar path instead of the x86_64 SIMD path. Wide loads can cross into a poisoned redzone and cause false reports. `memchr`, `memcmp`, `bcmp`, `strcmp`, and the other libc-named shims are renamed to `silver_*` so the `libasan` interceptors stay in effect. |
| [std/thread.ag](../std/thread.ag) | `thread_spawn_claimed` calls `pthread_create` and `pthread_detach`, so `libasan` registers the thread's stack and allocator cache. `thread_entry` returns instead of calling `thread_exit`. |
| [std/rt/thread_registry.ag](../std/rt/thread_registry.ag) | `thread_await_exit` waits on `rec.done` instead of the `ctid` futex. The kernel does not clear `rec.ctid` for a `pthread_create` thread. |
| [std/process.ag](../std/process.ag) | `exit` calls libc `exit` (Silver's symbol is renamed `silver_exit`), so LeakSanitizer's exit hook runs. |
| [std/rt/backtrace.ag](../std/rt/backtrace.ag) | Frame-pointer walkers are `#[no_sanitize("address")]`. They read stack memory that ASAN may have poisoned. |
| [std/rt/sanitizer.ag](../std/rt/sanitizer.ag) | `__silver_asan_install` registers `__silver_asan_report_cb` through `__asan_set_error_report_callback`. The callback does not allocate. It finds the first non-runtime `.ag` frame for the access, the free site, and the allocation site, then prints source snippets, carets, `review:`, and `fix:` to stderr with raw `write` calls. |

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

- `ASAN_OPTIONS=<existing>:detect_leaks=0|1:symbolize=1`
- `SILVER_ASAN_DRIVER=1`, which tells `std.sys.entry` not to install the
  in-binary callback, so the review prints once.

After the child exits, `sanitizer_stderr_has_report` detects an ASAN or LSan
report. The parser in
[libs/agc/src/tooling/sanitizer_report.ag](../libs/agc/src/tooling/sanitizer_report.ag)
builds `SanitizerFinding` records (kind, access, frames, free site, allocation
site). `sanitizer_populate_review_and_fix` adds the review and fix text, and
`sanitizer_render_findings` prints the snippets. `sanitizer_extract_user_stderr`
keeps the program's own stderr that precedes the sanitizer banner. `-v` or `SILVER_SANITIZER_RAW=1` also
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
  inserted `defer free(x);`, `sanitizer[double-free]` to deleting the second
  `free(x);` line, and `sanitizer[null-deref]` to wrapping the statement in a
  null guard. The variable name comes from the quoted identifier in the
  message.
- **`silver.runSanitizer`.** The server advertises it in
  `executeCommandProvider`. `execute_run_sanitizer` finds `agc` (`SILVER_AGC`,
  a sibling binary, then `PATH`) and runs `agc run -fsanitize=address` with
  `SILVER_SANITIZER_RAW=1` and child stdin/stdout redirected to `/dev/null`
  (so user program output cannot corrupt LSP framing). It parses stderr with
  `sanitizer_report.ag`, publishes the findings under source `silver-asan`, and
  returns `{ ok, exitCode, findings }`.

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
