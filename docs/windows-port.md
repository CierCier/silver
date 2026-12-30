# Windows target

The compiler builds `x86_64-pc-windows-msvc` programs, natively on Windows and
cross-compiled from Linux. The CI job `windows-x86_64` builds the compiler on
Windows, and runs its Rust tests and the standard library suite. Windows is not a supported release
target: published archives are for Linux.

These parts of std are Linux-only, and `WINDOWS_SKIP` in
[run_tests.py](../tests/run_tests.py) skips their tests: raw syscalls and
`clone(2)`, epoll, eventfd, io_uring, DMA-BUF, pseudoterminals and termios, and
OpenSSL TLS. The language server does not build on Windows.

## Build the compiler

[setup-windows.ps1](../scripts/setup-windows.ps1) checks for the tools below, and
installs them with `-InstallMissing`.

| Component | Needed for |
| --- | --- |
| VS 2022 Build Tools with the C++ workload | Rust's linker and the C runtime libraries |
| Windows SDK 10 or later | `kernel32.lib`, `ucrt.lib` and the other system libraries |
| LLVM 22 | `LLVM-C.dll`, `lld-link` |
| Rust for `x86_64-pc-windows-msvc` | The compiler itself |

The official LLVM installer has no static libraries and no `llvm-config.exe`,
which `llvm-sys` runs to find LLVM. The compiler therefore links `LLVM-C.dll`, which
must be on `PATH` when `agc` runs, and
[llvm-config-shim](../scripts/llvm-config-shim) answers for `llvm-config.exe`.

## C calls

`Win64Abi` in [abi.rs](../bootstrap/stage0/agc/src/codegen/abi.rs) classifies C
parameters. An aggregate of exactly 1, 2, 4 or 8 bytes passes by value in an
integer register, even when it holds a single float. Any other size passes by
pointer to a copy, and returns through a hidden `sret` pointer.

Inline `asm()` cannot use `syscall`: Windows has no stable system call interface for
programs. Call the functions of
[os_windows.ag](../std/sys/os_windows.ag) instead. Win64 callees preserve `rbx`, `rdi`,
`rsi`, `r12` to `r15` and `xmm6` to `xmm15`. The compiler already treats `rdi` and
`rsi` as clobbered; an `asm()` that writes one of the others must list it.

## Linking

[link.rs](../bootstrap/stage0/agc/src/link.rs) runs `SILVER_LINKER` if it is set, else
`lld-link`, else the `link.exe` of Visual Studio. The entry point is Silver's own
`_start` ([entry.ag](../std/sys/entry.ag)), passed as `/ENTRY:_start`. MinGW triples are
rejected, because there is no link step for them yet.

`-lc` maps to `legacy_stdio_definitions.lib`, and `-lm`, `-lpthread`, `-ldl` and `-lrt`
to nothing, because the Windows C runtime has their contents. In a `-L` directory a
dynamic link prefers `<name>.dll.lib` to `<name>.lib`. The runtime
has `fabsf` and `hypotf` only as inline functions in `<math.h>`, so the compiler
defines them in each object that uses them.

## The runtime

[os_windows.ag](../std/sys/os_windows.ag) gives the rest of std the same functions as the
Linux layer, with Linux values for flags, `struct stat` and errno. It differs where
Windows does:

- A socket descriptor is the `SOCKET` handle with bit 0 set, which tells `read`,
  `write` and `close` to use Winsock.
- `SO_REUSEADDR` does nothing. Winsock already rebinds ports in `TIME_WAIT`, and its
  own option allows two live sockets on one port. `SO_REUSEPORT`, `TCP_CORK` and
  `TCP_QUICKACK` return `ENOPROTOOPT`.
- `F_GETFL` cannot report `O_NONBLOCK`; `F_SETFL` sets it.
- `sendfile` copies through a buffer. A call with an explicit offset must not share
  the input descriptor with another thread.
- Unix sockets work by path name. The abstract namespace is Linux-only.
- `Command.spawn` returns an error for a program that cannot start. On Linux that
  shows up as exit status 127.
- `abort()` exits with status 134, as on Linux.

## Run the suite for Windows from Linux

```sh
scripts/gen-win-importlibs.sh /tmp/wimplib   # import libraries, without the C runtime
python3 tests/run_tests.py --no-tui \
    --target x86_64-pc-windows-msvc \
    --libdir /tmp/wimplib \
    --runner wine64
```

The runner builds Windows programs with `--no-cache`.
