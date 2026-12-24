# Sanitizer architecture

This document describes how `-fsanitize` is implemented across the compiler,
the standard library, the linker step, and the report pipeline. For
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

The archived stage1 compiler also had a static checker and formatted reports in
the `agc run` driver. Neither is ported yet; the source is in
[silver-stage1](https://github.com/CierCier/silver-stage1)
(`libs/agc/src/frontend/sanitizer_check.ag`, `libs/agc/src/tooling/sanitizer_report.ag`).

## Pipeline

```text
silver.toml sanitize ─┐
-fsanitize=LIST ──────┼─> SanitizerConfig ──> validate (static, leak-check, target)
-fno-sanitize=LIST ───┘          │
                                 ├─> cfg keys sanitize.address / sanitize.leak
                                 │      └─> std selects the CRT/libasan branches
                                 ├─> cache fingerprints
                                 ├─> codegen: __silver_main, thunk, attributes, DWARF, asan pass
                                 └─> link: cc -fsanitize=... -no-pie -g
                                                 │
agc run, standalone binary ──> std/rt/sanitizer.ag callback renders review
```

## Configuration

File: `resolve_sanitizers` in
[bootstrap/stage0/agc/src/driver.rs](../bootstrap/stage0/agc/src/driver.rs).

- `address` implies `leak` unless `-fno-sanitize=leak` is given.
- Precedence: nested manifests follow innermost-wins (`child target > child package > parent target > parent package`), and CLI `-fsanitize` / `-fno-sanitize` flags apply afterwards in exact command-line order. An explicit empty `sanitize = ""` in a manifest is rejected as a parse error. `agc test` compiles each test from its source path, so it passes the target's resolved manifest default as `--sanitize` before the CLI flags; tests discovered outside `[test.*]` targets use the package default.
- Validation rejects empty sanitizer lists/tokens, unknown names (only `address`
  and `leak` are accepted), `--static`, and `--leak-check`. For builds and runs
  (everything except `agc check`), it also rejects non-Linux hosts,
  non-Linux triples, foreign Linux architectures, and foreign Linux C ABIs
  (such as `musl` on a `gnu` host), because the sanitized link uses the host
  `cc` and the host `libasan`. A triple is Linux only when its OS component
  (the third component, or the second in `arch-linux-abi` form) is exactly
  `linux`; a vendor such as `x86_64-linuxish-none` does not match
  (`target_os_is_linux`). `agc build
  --emit` resolves and validates the same configuration before it emits.
- The driver strips user `--cfg` assignments to the reserved `sanitize.address`
  and `sanitize.leak` keys before it pushes the resolved ones, so `@cfg(sanitize.*)`
  always matches codegen and runtime settings. All std branching goes through
  these keys, so the library never reads compiler flags directly.
- The driver adds `sanitize_address` and `sanitize_leak` to the
  module-loader and build-graph fingerprints. Sanitized and unsanitized
  objects never share a cache entry.

## Code generation

Files: `codegen/llvm_ir/{mod,generate,entry}.rs`.

1. **`main` renaming.** Codegen emits a user `main`
   that has no `#[link_name]` as `__silver_main`. `std.sys.entry` then owns the
   C `main` symbol.
2. **Entry thunk.** `emit_sanitize_entry_thunk` emits `i32 __silver_invoke_main()`. It returns
   0 for a `void` `main`, returns an `i32` result directly, and casts any other
   integer width to `i32`. If the module has no C `main` (a program built
   without std's entry), the compiler also emits a `main` that calls the thunk.
3. **Attributes.** `apply_sanitize_attributes` runs over every defined function after
   generation, so monomorphized generics are covered. It adds
   `"frame-pointer"="all"` to all functions except `_start`. Under `address`
   it adds `sanitize_address`, except to generated entry wrappers
   (`__silver_invoke_main` and the synthetic fallback `main`) and functions,
   methods, or generic specializations recorded in `no_sanitize_fns` from
   `#[no_sanitize("address")]`, `#[no_sanitize("all")]`, or bare
   `#[no_sanitize]`. A generic template's `#[no_sanitize]` applies to each of
   its specializations, and only to those of that template (the compiler copies the
   attribute onto specializations during monomorphization). Source calls and
   references to `main` resolve to `__silver_main` when user `main` was renamed.
4. **Debug info.** The compile unit uses `LLVMDWARFEmissionFull` instead of
   line tables only. GCC's `libasan` symbolizes through its built-in
   `libbacktrace`, which needs full DWARF to resolve `.ag:line` frames.
5. **Pass pipeline.** The pipeline is `asan` at `-O0`; `-O1` and above append
   `,asan` to the optimization pipeline.
6. **Object splitting.** The compiler does not split a module into per-function ELF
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

File: [bootstrap/stage0/agc/src/link.rs](../bootstrap/stage0/agc/src/link.rs).

- The linker is `cc`; sanitized builds skip the `ld.lld` path.
- The arguments add `-fsanitize=address` (or `-fsanitize=leak` when only
  `leak` is set), `-no-pie`, and `-g`. They omit `-nostdlib`, so the CRT,
  libc, and `libpthread` are linked.
- `-no-pie` is needed because Silver emits non-PIC objects.

## Reports

Unless `SILVER_ASAN_DRIVER=1` is set, the callback in `std/rt/sanitizer.ag`
prints the Silver review after `libasan`'s report. `agc run` only sets
`ASAN_OPTIONS`, so it relies on this callback too.

## Tests

- `tests/safety/sanitize_*.ag` (12 cases): static findings and
  clean near-misses, runtime stack, heap, and global out-of-bounds access,
  heap use-after-free, double free, an LSan leak, invalid flags, flag
  conflicts, and `@cfg(sanitize.*)` with `#[no_sanitize]`. Runtime cases are
  `run-trap` cases that assert on stderr (for example `previously freed at`
  and `fix:`).
- `tests/run_tests.py --sanitize address` builds the stdlib suite with
  sanitizers. `SANITIZE_SKIP` excludes `allocator_threads_test`, which uses raw
  `clone()`.

## Limits

- Runtime sanitizers need a Linux host building for the same target.
- Threads created with `thread_spawn_raw` (raw `clone()`) are not registered
  with `libasan`.
- Only `address` and `leak` exist. Other sanitizers (thread, undefined
  behavior, memory) are not implemented.
