# Sanitizers and static memory analysis

Silver supports AddressSanitizer (`address`), LeakSanitizer (`leak`), and
compile-time static memory-safety analysis through `-fsanitize`. Both the
native stage1 compiler and the stage0 bootstrap compiler accept the same flags
and manifest fields, and `aglsp` surfaces static findings, quick fixes, and
on-demand sanitizer runs inside editors.

## Quick start

```bash
# Build and run with AddressSanitizer, LeakSanitizer, and static checks
agc run -fsanitize=address path/to/file.ag

# Build a standalone sanitized executable
agc build -fsanitize=address path/to/file.ag -o app-asan

# Run static memory-safety checks only (no linking or execution)
agc check -fsanitize=address path/to/file.ag

# Run AddressSanitizer without leak detection at exit
agc run -fsanitize=address -fno-sanitize=leak path/to/file.ag

# Run LeakSanitizer only
agc run -fsanitize=leak path/to/file.ag
```

## CLI options

| Flag | Meaning |
| --- | --- |
| `-fsanitize=LIST`, `--sanitize LIST` | Enable comma-separated sanitizers: `address`, `leak`. Enabling `address` also enables `leak` unless disabled with `-fno-sanitize=leak`. |
| `-fno-sanitize=LIST`, `--no-sanitize LIST` | Disable comma-separated sanitizers previously enabled by the manifest or an earlier flag. |

Supported sanitizer names are `address` and `leak`. Unknown names fail before
compilation.

### Incompatible flags

- `--static`: sanitizer runtimes (`libasan`) require dynamic linking.
- `--leak-check`: AddressSanitizer includes LeakSanitizer and replaces Silver's
  custom allocator header; drop `--leak-check` when passing `-fsanitize`.

## Manifest configuration (`silver.toml`)

Packages and individual targets can set a default `sanitize` field in
`silver.toml`. Command-line `-fsanitize` and `-fno-sanitize` flags apply after
the manifest value and override it.

```toml
name = "myapp"
version = "0.1.0"
sanitize = "address"

[bin.myapp]
entry = "src/main.ag"
sanitize = "address,leak"
```

## Compile-time gating and opt-out attributes

### `@cfg` and `#[cfg]`

Enabling sanitizers defines these derived cfg keys:

- `sanitize.address`: set when AddressSanitizer is enabled.
- `sanitize.leak`: set when LeakSanitizer is enabled (including the default
  under `-fsanitize=address`, and cleared by `-fno-sanitize=leak`).

```silver
if (@cfg(sanitize.address)) {
    // Runs only under AddressSanitizer.
}
```

### `#[no_sanitize("address")]`

Attach `#[no_sanitize("address")]` (or `#[no_sanitize("all")]`) to a function
that must not receive LLVM `sanitize_address` instrumentation, such as low-level
frame-pointer walkers or sanitizer callbacks:

```silver
#[no_sanitize("address")]
i64 read_frame_pointer() {
    // Compiled without ASAN memory checks.
    return 0;
}
```

## Static memory-safety analysis

When `-fsanitize` is active in stage1 (`agc check`, `agc build`, `agc run`),
and unconditionally for open documents in `aglsp`, the frontend analyzes
type-checked bodies in the entry file for statically provable memory bugs:

| Diagnostic | What it catches |
| --- | --- |
| `sanitizer[bounds]` | Constant out-of-bounds index on a fixed-size array (`arr[5]` on `i32 arr[3]`). |
| `sanitizer[null-deref]` | Dereference, field access, or index on `(T*)0` or a local known to be null. |
| `sanitizer[use-after-free]` | Dereference, field access, or index on a raw pointer after `free(p)`. |
| `sanitizer[double-free]` | Second `free(p)` on a raw pointer that was not reassigned. |
| `sanitizer[stack-escape]` | Returning a raw pointer holding the address of a stack local. |
| `sanitizer[leak]` | Heap allocation (`alloc`, `alloc_n`, `try_alloc`, `try_alloc_n`, `malloc`, `calloc`) that is never freed, deferred, returned, or passed out of scope (active when `sanitize.leak` is enabled). |

Each diagnostic includes a note pointing to the related allocation, free, or
declaration site, plus a short review and Silver fix suggestion. Static checks
report warnings so `agc build` and `agc run` continue to compile and execute the
sanitized binary unless `-Werror` is passed.

## Runtime AddressSanitizer and LeakSanitizer

### How Silver integrates with `libasan`

Normal Silver executables are freestanding (`_start`, `-nostdlib`, Silver's own
allocator). A sanitized build instead links the C runtime and `libasan` through
`cc -fsanitize=... -no-pie -g`. User `main` runs behind the C `main` in
`std/sys/entry.ag`, heap memory comes from `libasan`'s `malloc` family (with
`allocator_may_return_null=1` by default so `try_alloc`/`try_realloc` return
null on OOM), threads start through `pthread_create`, and codegen emits full
DWARF (plus `sanitize_address` and the LLVM `asan` pass when `address` is
enabled; leak-only builds do not instrument memory accesses). See
[sanitizer-architecture.md](sanitizer-architecture.md) for the full design and
implementation details.

### Developer-experience reports, reviews, and fixes

When an error triggers, Silver prints a structured review pinpointing the exact
`.ag` source lines with surrounding code snippets, carets, allocation and free
sites, an explanation (`review:`), and a concrete Silver recommendation (`fix:`):

```text
=== Silver Sanitizer Review (AddressSanitizer) ===
error[asan]: heap-use-after-free (READ of size 4)
 --> uaf.ag:3 in `read_at`
    2 | i32 read_at(i32* p) {
  > 3 |     return *p;
      |     ^~~~~~~~~~ invalid memory access here
    4 | }
note: previously freed at uaf.ag:8
    7 |     *p = 123;
  > 8 |     free(p);
      |     ^~~~~~~~ memory freed here
    9 |     i32 x = read_at(p);
note: allocated at uaf.ag:6
    5 | void main() {
  > 6 |     i32* p = alloc<i32>(1);
      |     ^~~~~~~~~~~~~~~~~~~~~~~ memory allocated here
    7 |     *p = 123;
review: Dangling heap pointer access: this memory was already released by `free()` or a `Drop` destructor.
fix:    Own heap buffers through `Box<T>`, `Vec<T>`, or `Arc<T>` instead of keeping raw pointers across frees/reallocations, or clear `ptr = (T*)0;` after `free()`.
```

- In stage1 `agc run -fsanitize=...`, the driver streams ordinary stderr as it
  arrives and captures sanitizer reports so both AddressSanitizer and
  LeakSanitizer findings are formatted cleanly without duplicating the raw
  dump. Pass `-v` or set `SILVER_SANITIZER_RAW=1` to also print the raw
  `libasan` output. Stage0 `agc run` does not format reports in the driver: it
  prints raw LeakSanitizer output and formats AddressSanitizer reports through
  the in-binary callback.
- In standalone binaries (`agc build -fsanitize=address ...`), `std/rt/sanitizer.ag`
  registers an allocation-free `__asan_set_error_report_callback` hook that
  prints the same Silver source-snippet review directly after the `libasan`
  report.

## Editor and LSP integration (`aglsp`)

`aglsp` integrates sanitizer analysis in three ways:

1. **Live static diagnostics**: `sanitizer[bounds]`, `sanitizer[null-deref]`,
   `sanitizer[use-after-free]`, `sanitizer[double-free]`, `sanitizer[stack-escape]`,
   and `sanitizer[leak]` publish automatically with `relatedInformation` pointing
   to allocation, free, or declaration sites.
2. **Quick Fix code actions**:
   - `sanitizer[leak]`: offers `Add defer free(<name>);`.
   - `sanitizer[double-free]`: offers `Remove duplicate free(<name>)`.
   - `sanitizer[null-deref]`: offers `Guard '<name>' against null`.
3. **On-demand runtime ASAN command (`silver.runSanitizer`)**: editors can invoke
   `workspace/executeCommand` with `command: "silver.runSanitizer"` and
   `arguments: ["file:///path/to/file.ag"]`. `aglsp` runs `agc run -fsanitize=address`
   (locating `agc` via `SILVER_AGC`, a sibling `agc` binary, or `PATH`), parses
   any ASAN/LSan findings, publishes them as `silver-asan` diagnostics with
   `relatedInformation`, and returns `{ ok, exitCode, findings, withheld, incomplete }`.
   `withheld` counts findings for documents edited since the request or whose
   editor text differs from the saved file; `incomplete` is true when the
   report was cut off, in which case no locations are installed.

## Running the test suites with sanitizers

```bash
# Run the safety suite (includes static, runtime ASAN/LSan, and flag-conflict cases)
python3 tests/run_safety_tests.py --compiler /tmp/agc-stage1

# Run selected stdlib tests under AddressSanitizer + LeakSanitizer
python3 tests/run_tests.py --no-tui --jobs 4 --compiler /tmp/agc-stage1 --sanitize address vec string box hashmap collection_drop_glue thread scoped_launch
```

## Current limits

- Runtime `-fsanitize=address` and `-fsanitize=leak` builds need a Linux host
  building for its own Linux architecture and C ABI (e.g. `x86_64-unknown-linux-gnu`
  on an x86_64 glibc host); cross-arch and cross-ABI sanitizer builds (such as
  `musl` on a `gnu` host) are rejected. `agc check -fsanitize=...` still runs
  static checks on any target.
- Code that spawns threads via raw Linux `clone()` (`thread_spawn_raw`) bypasses
  `pthread_create` and is not tracked by `libasan`; use `launch`/`wait` or
  `std.thread` under ASAN.
