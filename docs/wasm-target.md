# WebAssembly target

`agc --target wasm32-wasip1` builds a WASI preview 1 module, and `agc run` with that
target runs it under Node. The CI job `wasi-wasm32` runs the standard library suite
this way. Threads, sockets, processes, `f80` and `c80` are not available.

```sh
agc --target wasm32-wasip1 -o hello.wasm hello.ag
agc run --target wasm32-wasip1 hello.ag
```

## The compiler

Paths are in `bootstrap/stage0/agc/src`. What the target cannot do is a compile error.

- **Cfg derivation** (`cfg.rs`): `triple_os` normalizes `wasi`/`wasip*`
  tokens to `os.wasi` regardless of position, so `wasm32-wasip1`,
  `wasm32-wasi`, and `wasm32-unknown-wasip1` all gate consistently.
  `arch.wasm32` derives from the triple automatically. No `cpu.*` keys on
  cross targets, so `@cfg(cpu.x)` folds `false` everywhere on wasm.
- **ABI** (`codegen/abi.rs`): `WasmAbi` implements the tool-conventions
  Basic C ABI — single-member aggregates pass by value as the member's own
  type (`{i64}`→`i64`), all other aggregates pass by pointer (`byval`),
  returns mirror with `sret`. Classification takes the struct type, not its
  size, because size alone cannot express the rule (`{i64}` vs `{i32,i32}`
  are both 8 bytes).
- **Inline asm** (`codegen/llvm_ir/expr.rs`): any `asm()` is a hard compile
  error on wasm triples — the x86 register model cannot be expressed.
- **`launch`** (`tasks.rs`): hard compile error — WASI preview1 is
  single-threaded, no thread runtime to reach.
- **Linker** (`link.rs`): `LinkFlavor::WasmLd` shells to `wasm-ld` (or
  `ld -flavor wasm`) with `--no-entry --export=_start --allow-undefined`;
  WASI imports resolve in the host at instantiation. Output defaults to
  `a.wasm` (`driver/plan.rs`); object files use `.o.wasm`.
- **Imports** (`#[link_module("wasi_snapshot_preview1")]` + `#[link_name]`):
  name the host function an `extern` declaration imports
  (LLVM `wasm-import-module` and `wasm-import-name`).
- **Memory builtins** (`builtin_macros`): `@wasm_memory_size()` /
  `@wasm_memory_grow(pages)` → `llvm.wasm.memory.size/grow`; compile errors
  on native targets.
- **Debug**: DWARF off by default on wasm (the `dwarf_bt` post-pass parses
  ELF objects, which wasm objects are not); the host unwinds via the module
  `name` section. Explicit `-g` still forces it on.

## The runtime layer (`std/sys/os_wasi.ag`)

`std/sys/os.ag` imports this file on `os.wasi`.
Two facts shape everything in it: WASI returns `errno` (0 = success), never
`-errno`, so every wrapper negates into the seam's `-1..-4095` encoding; and
there is no kernel address space, so pages come from `memory.grow` over a
grow-only bump region rooted at `__heap_base` (`munmap` is a best-effort
no-op — the page allocator recycles small blocks itself, same model as the
Windows path).

| Seam function | WASI mapping |
|---|---|
| `sys_write/read/close` | `fd_write` / `fd_read` (single iovec) / `fd_close` |
| `sys_open/openat` | `path_open` through a preopened dir fd found by scanning fd 3.. with `fd_prestat_get` |
| `sys_lseek/fcntl` | `fd_seek`; nonblock flag set accepted |
| `sys_stat` | `path_filestat_get` synthesized into the Linux `struct stat` layout (size@48, mtim@88/96, mode@24) — same contract the Windows seam honors |
| `sys_mkdir/rmdir/unlink/rename` | `path_create_directory` / `path_remove_directory` / `path_unlink_file` / `path_rename` |
| `sys_list_dir` | `fd_readdir` loop into the shared NUL-separated buffer layout |
| `sys_access` | `path_filestat_get` probe (F_OK semantics) |
| `sys_clock_gettime` | `clock_time_get` (monotonic/realtime) |
| `sys_getrandom` | `random_get` |
| `sys_nanosleep` | `poll_oneoff` clock subscription |
| `sys_exit/exit_group` | `proc_exit` |
| `sys_getpid/kill` | stubs (1 / ESRCH-style); `thread_*`, `sys_futex` | single-threaded no-ops |
| `sys_console_size/is_tty/raw_enable/raw_restore` | console absent under WASI stdio redirect: size/tty/raw report "not a console" errors |
| `sys_wait_readable` | `poll_oneoff` fd subscription (0 = timeout, 1 = ready) |

Entry (`std/sys/entry.ag`): the `_start` blob is x86 asm, so wasm gets a
portable `_start` built from `args_sizes_get`/`args_get` (+ `environ_*`) and
`proc_exit`, reaching `main` through the `@call_main()` builtin, which
normalizes any declared return type (`void`→0, `i64`→trunc) to the i32 exit
code. `__silver_cpu_init` is an empty stub on wasm (no cpuid; probe globals
stay zero-initialized, which is exactly what portable fallbacks want).
Backtrace (`std/rt/backtrace.ag`): rbp reader is Linux-only; wasm gets
plain-load/store lock helpers plus a stub printer (the host unwinds via the
names section), and the leak-check origin walker skips the rbp chain.

WASI has no working directory. The host opens a directory as `.`, relative paths
resolve inside it, and `std.env.current_dir()` returns `"."`.

WASI rights depend on the kind of file: `path_open` asks for the file rights or for
the directory rights, because a real host refuses a directory opened with every
right. `wasi_err` maps the error codes that hosts were seen to return and passes the
others through.

## The standard library

Sockets, `epoll`, `pty` and the raw syscalls are not available. `Command.status`
returns an error, `Command.spawn` does not exist, and `launch` is a compile error.

## The test suite

`WASM_SKIP` in [run_tests.py](../tests/run_tests.py) lists the tests that need
threads, sockets, processes, `asm()` or native object files. The runner builds with
`--no-cache`. It and `agc run` start the module through the same Node script, which
opens the working directory and passes on the exit code.

If a module seems to exit with 0 when run by a script of your own, check that the
script passes `args`, `env` and `returnOnExit` before suspecting the compiler.
