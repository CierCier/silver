#!/usr/bin/env python3
"""Compile and run the standard-library behavior suite."""

import argparse
import atexit
import dataclasses
import glob
import os
import platform
import shlex
import shutil
import subprocess
import sys
import tempfile
import threading
import time
from pathlib import Path
from typing import Dict, List, Optional, Set

# Terminal styling
C_RESET = "\033[0m"
C_BOLD = "\033[1m"
C_DIM = "\033[2m"
C_RED = "\033[31m"
C_GREEN = "\033[32m"
C_YELLOW = "\033[33m"
C_BLUE = "\033[34m"
C_MAGENTA = "\033[35m"
C_CYAN = "\033[36m"
C_WHITE = "\033[37m"
C_BG_RED = "\033[41m"
C_BG_GREEN = "\033[42m"
C_CLEAR_LINE = "\033[2K"
C_CURSOR_UP = "\033[A"

MAX_STDLIB_TESTS = 124

LEAK_CHECK_TESTS = {
    'alloc_validity_test',
    'allocation_bounds_test',
    'arc_test',
    'box_test',
    'bytes_test',
    'channel_test',
    'checked_conversion_test',
    'collections_set_test',
    'cookie_test',
    'display_net_test',
    'display_test',
    'dma_test',
    'format_bytes_test',
    'http_test',
    'mem_test',
    'memory_stress',
    'result_combinators_test',
    'scoped_launch_test',
    'shared_lock_test',
    'sequence_traits_test',
    'string_split_once_drop_test',
    'string_test',
    'uuid_test',
    'vec_test',
}


IS_WINDOWS = os.name == "nt"


def target_is_windows_name(target: Optional[str]) -> bool:
    return bool(target) and any(
        t in target.lower() for t in ("windows", "win32", "mingw")
    )


def target_is_wasm(target: Optional[str]) -> bool:
    return bool(target) and ("wasm" in target.lower())


def foreign_target_arch(target: Optional[str]) -> Optional[str]:
    """The qemu-user arch of a Linux target this host cannot run natively.
    Mirrors driver.rs (foreign_target_arch)."""
    if not target or target_is_wasm(target) or target_is_windows_name(target):
        return None
    aliases = {"x86_64": "x86_64", "amd64": "x86_64", "aarch64": "aarch64", "arm64": "aarch64"}
    arch = aliases.get(target.split("-")[0])
    host = aliases.get(platform.machine().lower())
    return arch if arch and arch != host else None


# Tests that cannot run on the wasm32-wasip1 target. Everything not listed
# here is expected to work: the WASI seam covers fd I/O, clocks, args, env,
# and random, and the portable std core (mem/rt/fmt/collections) is
# target-independent. Groups:
#   - threads/launch/atomics-backed sync: no WASI threading in v1
#   - sockets/process/pty/io_uring: std modules are empty on wasm (linux-gated)
#   - raw syscall/asm tests: x86_64 asm does not exist on wasm
#   - SIMD probes: cpu.* cfg keys are false on cross targets
WASM_SKIP = {
    'dma_test': 'Linux DMA-BUF and DMA-heap ioctls',
    'syscall_wrapper_test': 'raw Linux syscall wrappers (std.sys.syscall)',
    'allocator_threads_test': 'raw clone(2) thread creation',
    'thread_test': 'WASI threading pending (threads are a compile error on wasm)',
    'thread_stress_test': 'WASI threading pending (threads are a compile error on wasm)',
    'channel_test': 'depends on threads/atomics (WASI threading pending)',
    'channel_bounded_test': 'depends on threads/atomics (WASI threading pending)',
    'condvar_test': 'depends on threads/atomics (WASI threading pending)',
    'rwlock_test': 'depends on threads/atomics (WASI threading pending)',
    'guard_test': 'guarded counter across launched tasks (launch is a compile error on wasm)',
    'scoped_launch_test': 'borrowed launch across threads (launch is a compile error on wasm)',
    'launch_failure_test': 'thread registry exhaustion (launch is a compile error on wasm)',
    'arc_test': 'Arc clone/drop across launched tasks (launch is a compile error on wasm)',
    'shared_lock_test': 'shared values across launched tasks (launch is a compile error on wasm)',
    'rust_ffi_test': 'links a native-arch Rust staticlib (no wasm FFI artifact in v1)',
    'process_test': 'fork/exec via Linux process syscalls',
    'io_uring_test': 'Linux io_uring kernel interface',
    'net_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'net_udp_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'net_dns_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'socket_addr_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'udp_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'dial_timeout_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'timeout_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'http_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'http_server_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'http2_server_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'http2_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'http2_tls_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'https_server_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'json_tcp_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'server_raw_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'pool_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'sse_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'tls_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'websocket_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'cookie_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'stream_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'display_net_test': 'std.net over Linux socket syscalls (empty on wasm)',
    'term_pty_test': 'pty via Linux kernel interfaces (empty on wasm)',
    'term_raw_test': 'raw terminal mode via termios (empty on wasm)',
    'term_keys_test': 'raw terminal mode via termios (empty on wasm)',
    'term_loop_test': 'raw terminal mode via termios (empty on wasm)',
    'memory_stress': 'large memory footprint (wasm linear memory cap)',
}

# Tests that exercise Linux-only mechanisms (raw syscall/clone asm, epoll-
# adjacent kernel interfaces). These are platform tests by design, not
# portable suite members; on Windows the equivalent coverage comes from the
# std.sys.win seam and the thread/allocator tests that run on both.
WINDOWS_SKIP = {
    'dma_test': 'Linux DMA-BUF and DMA-heap ioctls',
    'syscall_wrapper_test': 'raw Linux syscall wrappers (std.sys.syscall)',
    'allocator_threads_test': 'raw clone(2) thread creation',
    'net_udp_test': 'raw Linux socket syscalls (std.sys.raw.socket, os_linux)',
    'server_raw_test': 'Linux epoll and eventfd',
    'http2_tls_test': 'OpenSSL TLS over the winsock layer pending',
    'https_server_test': 'OpenSSL TLS over the winsock layer pending',
    'tls_test': 'OpenSSL TLS over the winsock layer pending',
    'io_uring_test': 'Linux io_uring kernel interface',
    'term_pty_test': 'Linux pty (/dev/ptmx); ConPTY backend pending',
    'term_loop_test': 'Linux pty sessions and raw pipe2 syscalls',
    'term_raw_test': 'termios ioctls (raw mode itself is portable via RawMode)',
}


# Tests that cannot run on a foreign-architecture Linux target under qemu
# user mode: they link host-architecture native libraries (no target sysroot
# in the dev shell), use ioctls qemu does not translate, or exec a
# foreign-architecture binary, which needs binfmt_misc on the host.
CROSS_ARCH_SKIP = {
    'tls_test': 'links host-architecture OpenSSL',
    'http2_tls_test': 'links host-architecture OpenSSL',
    'https_server_test': 'links host-architecture OpenSSL',
    'rust_ffi_test': 'links a host-architecture Rust staticlib',
    'runtime_test': 'links host-architecture libc (sprintf, qsort)',
    'dma_test': 'udmabuf ioctls are not translated by qemu user mode',
    'process_test': 're-executes its own foreign-architecture binary',
}

# Tests that need real outbound networking. Sandboxed hosts (cloud dev
# containers, some CI runners) refuse or blackhole connects differently, so
# these fail there on every compiler: a blackholed dial gets ECONNREFUSED
# instead of ETIMEDOUT, and UDP loopback can be filtered. `--skip-sandbox-net`
# (or SILVER_SKIP_SANDBOX_NET=1) reports them as SKIP instead of FAIL.
SANDBOX_NET_SKIP = {
    'udp_test': 'needs unfiltered UDP loopback (sandboxed network)',
    'dial_timeout_test': 'needs a blackholed address that times out (sandboxed network)',
}

SANITIZE_SKIP = {
    'allocator_threads_test': 'uses raw Linux clone() via thread_spawn_raw, bypassing libasan pthread_create thread registration',
}


@dataclasses.dataclass
class TestResult:
    name: str
    status: str  # "PASS", "FAIL", "SKIP"
    reason: str = ""
    compile_ms: int = 0
    run_ms: int = 0
    peak_mem_kb: int = 0
    compile_output: str = ""
    run_output: str = ""
    exit_code: Optional[int] = None
    expected_exit: int = 0


def subprocess_output(stdout, stderr) -> str:
    def decode(value):
        return value.decode(errors="replace") if isinstance(value, bytes) else (value or "")

    out, err = decode(stdout), decode(stderr)
    return out + ("\n" + err if err else "")


# Path of the node WASI shim. Mirrors driver.rs (wasm_runner_shim_path): the
# shim is written to the system temp dir and reused; `agc run` on a wasm
# target keeps it fresh, so the harness just needs to reference the same file.
def wasm_runner_shim_path() -> str:
    return os.path.join(tempfile.gettempdir(), "silver-wasm-run.mjs")


def prime_wasm_runner_shim(agc_bin: Path) -> None:
    """Ensure the node WASI shim exists before the harness references it.

    The shim's content lives in driver.rs and is written by the driver's run
    path only. The harness compiles tests without running them through agc, so
    on a fresh machine (e.g. CI) nothing would have created the shim yet and
    every run would die with `Cannot find module .../silver-wasm-run.mjs`.
    Prime it with a trivial `agc run`, which routes through the driver's own
    writer and keeps driver.rs the single source of truth for the shim.
    """
    if os.path.exists(wasm_runner_shim_path()):
        return
    prime_dir = Path(tempfile.mkdtemp(prefix="silver-wasm-shim-"))
    try:
        src = prime_dir / "prime.ag"
        src.write_text("i32 main() {\n    return 0;\n}\n")
        result = subprocess.run(
            [str(agc_bin), "run", "--target", "wasm32-wasip1", str(src)],
            capture_output=True,
            timeout=120,
        )
    finally:
        shutil.rmtree(prime_dir, ignore_errors=True)
    if not os.path.exists(wasm_runner_shim_path()):
        detail = (result.stderr or result.stdout).decode(errors="replace").strip()
        print(
            f"{C_RED}error: the wasm runner shim was not created at "
            f"{wasm_runner_shim_path()}; run `agc run --target wasm32-wasip1 <file>` "
            f"once to generate it, or set SILVER_TEST_RUNNER. "
            f"Priming command exited {result.returncode}: {detail}{C_RESET}"
        )
        sys.exit(1)


class BackgroundServices:
    def __init__(self, root: Path, workdir: Path, target: Optional[str] = None):
        self.root = root
        self.workdir = workdir
        self.target = target
        self.procs: List[subprocess.Popen] = []
        self.openssl_lib = self._find_openssl()
        self.has_node = shutil.which("node") is not None
        self.ffi_dir = self._find_ffi()

    def _find_openssl(self) -> str:
        # Shared libssl names that `-lssl` links: ELF on Linux, the unversioned
        # Mach-O dylib on macOS (whose /usr/lib holds no linkable OpenSSL; Nix
        # and Homebrew provide one). ld64 does not resolve `-lssl` to a
        # versioned-only libssl.3.dylib, so such a directory does not count.
        if sys.platform == "darwin":
            names = ("libssl.dylib",)
        else:
            names = ("libssl.so", "libssl.so.3")

        def has_libssl(p: Path) -> bool:
            return any((p / name).is_file() for name in names)

        env_dir = os.environ.get("OPENSSL_LIB_DIR") or os.environ.get("SILVER_OPENSSL_LIB_DIR")
        if env_dir:
            p = Path(env_dir)
            if has_libssl(p):
                return str(p)
        if not shutil.which("openssl"):
            return ""
        for pattern in ["/nix/store/*openssl-*/lib", "/usr/lib", "/usr/local/lib",
                        "/opt/homebrew/opt/openssl@3/lib"]:
            for d in glob.glob(pattern):
                p = Path(d)
                if has_libssl(p):
                    return str(p)
        try:
            out = subprocess.check_output(["ldconfig", "-p"], stderr=subprocess.DEVNULL).decode(errors="replace")
            for line in out.splitlines():
                if "libssl.so" in line and "=>" in line:
                    path = line.split("=>")[-1].strip()
                    return str(Path(path).parent)
        except Exception:
            pass
        return ""

    def _find_ffi(self) -> str:
        env_val = os.environ.get("SILVER_FFI_LIBRARY_DIR", "")
        if env_val:
            return env_val
        target_is_win = target_is_windows_name(self.target) or IS_WINDOWS
        for build_mode in ["debug", "release"]:
            candidate = self.root / "target" / build_mode
            if target_is_win:
                if (candidate / "silver_ffi.dll").is_file() or (candidate / "silver_ffi.lib").is_file():
                    return str(candidate)
            else:
                if (candidate / "libsilver_ffi.a").is_file() or (candidate / "libsilver_ffi.so").is_file():
                    return str(candidate)
        return ""
    def start_service_if_needed(self, test_names: Set[str]):
        # Node TLS server
        if ("tls_test" in test_names or "https_server_test" in test_names) and self.has_node and self.openssl_lib:
            self._spawn_daemon(["node", "tests/tls_server.js"], "TLS_NODE_READY", "tls_node.log")

        # Node HTTP2 server
        if "http2_tls_test" in test_names and self.has_node:
            self._spawn_daemon(["node", "tests/h2_server.js"], "H2C_NODE_READY", "h2_node.log")

        # Node WebSocket / SSE server
        if ("websocket_test" in test_names or "sse_test" in test_names) and self.has_node:
            self._spawn_daemon(["node", "tests/ws_server.js"], "WS_NODE_READY", "ws_node.log")

    def _spawn_daemon(self, cmd: List[str], ready_token: str, log_name: str):
        log_path = self.workdir / log_name
        try:
            log_file = open(log_path, "w")
            p = subprocess.Popen(cmd, cwd=str(self.root), stdout=log_file, stderr=subprocess.STDOUT)
            self.procs.append(p)
            for _ in range(50):
                time.sleep(0.1)
                if log_path.exists() and ready_token in log_path.read_text(errors="replace"):
                    break
        except Exception as e:
            print(f"{C_YELLOW}warning: failed to spawn {cmd[0]}: {e}{C_RESET}")

    def cleanup(self):
        for p in self.procs:
            try:
                p.terminate()
                p.wait(timeout=1)
            except Exception:
                try:
                    p.kill()
                except Exception:
                    pass


def get_test_stdin(name: str) -> Optional[bytes]:
    if name == "scanner_test":
        return b"\xef\xbb\xbf3\n10 -20 caf\xc3\xa9\nlast line\n"
    elif name == "scanner_wide_test":
        # 1024 finite doubles from Random(733).randbytes(8), big endian,
        # formatted with repr, followed by fixed rounding boundaries.
        vectors = Path(__file__).with_name("decimal_vectors.txt").read_bytes()
        return (
            b"-5 -300 70000 -9000000000 170141183460469231731687303715884105727 255 65000 4000000000 "
            b"18446744073709551615 340282366920938463463374607431768211455 300 -40000 256 -1 3.5 -2.25 1e3 true false hello\n"
        ) + vectors + b"1" + b"0" * 1000000 + b"e-1000000 4607182418800017408\n"
    return None


def get_expected_exit(content: str) -> int:
    for line in content.splitlines():
        line = line.strip()
        if line.startswith("//"):
            rest = line[2:].strip()
            for prefix in ("expected_exit:", "expected_exit =", "exit:"):
                if rest.startswith(prefix):
                    val = rest[len(prefix):].strip()
                    try:
                        return int(val)
                    except ValueError:
                        pass
    return 0


def get_extra_flags(name: str, content: str, services: BackgroundServices) -> List[str]:
    flags = ["--cfg", "cpu.sse41=1,cpu.avx2=1,cpu.avx512f=1"]
    for line in content.splitlines():
        line = line.strip()
        if line.startswith("//"):
            rest = line[2:].strip()
            for prefix in ("compile_flags:", "flags:"):
                if rest.startswith(prefix):
                    flags.extend(rest[len(prefix):].strip().split())

    if name in ("tls_test", "http2_tls_test", "https_server_test") and services.openssl_lib:
        flags.extend(["-L", services.openssl_lib])
    if name == "rust_ffi_test" and services.ffi_dir:
        flags.extend(["-L", services.ffi_dir])
    if name in LEAK_CHECK_TESTS and "--leak-check" not in flags:
        flags.append("--leak-check")

    return flags


def check_single_test(
    test_path: Path,
    agc_bin: Path,
    services: BackgroundServices,
    target: Optional[str],
    timeout_secs: float,
    sanitize: str = "",
) -> TestResult:
    """Runs only the compiler's checker (`agc check`) on one test.

    Link and run steps are skipped, so any `--target` works on any host.
    """
    name = test_path.stem
    content = test_path.read_text(errors="replace")
    flags = get_extra_flags(name, content, services)
    # Link and runtime options mean nothing to the checker.
    check_flags: List[str] = []
    i = 0
    while i < len(flags):
        if flags[i] == "-L":
            i += 2
            continue
        if flags[i] not in ("--leak-check", "--no-cache"):
            check_flags.append(flags[i])
        i += 1
    cmd = [str(agc_bin), "check", str(test_path), *check_flags]
    if target:
        cmd += ["--target", target]
    if sanitize:
        cmd += [f"-fsanitize={sanitize}"]
    t0 = time.perf_counter()
    try:
        cp = subprocess.run(cmd, cwd=str(services.root), stdout=subprocess.PIPE,
                            stderr=subprocess.PIPE, text=True, errors="replace", timeout=timeout_secs)
    except subprocess.TimeoutExpired as e:
        return TestResult(name, "FAIL", f"check timeout ({timeout_secs}s)",
                          compile_ms=int((time.perf_counter() - t0) * 1000),
                          compile_output=f"Command: {shlex.join(cmd)}\n" + subprocess_output(e.stdout, e.stderr))
    except Exception as e:
        return TestResult(name, "FAIL", f"failed to spawn compiler: {e}")
    compile_ms = int((time.perf_counter() - t0) * 1000)
    output = f"Command: {shlex.join(cmd)}\n" + subprocess_output(cp.stdout, cp.stderr)
    if cp.returncode != 0:
        return TestResult(name, "FAIL", "check error", compile_ms=compile_ms, compile_output=output)
    return TestResult(name, "PASS", compile_ms=compile_ms, compile_output=output)


def run_single_test(
    test_path: Path,
    agc_bin: Path,
    workdir: Path,
    services: BackgroundServices,
    timeout_secs: int = 120,
    update_worker=None,
    target: Optional[str] = None,
    runner: Optional[List[str]] = None,
    libdirs: Optional[List[List[str]]] = None,
    compile_timeout_secs: float = 300,
    sanitize: str = "",
) -> TestResult:
    name = test_path.stem
    content = test_path.read_text(errors="replace")
    # A windows target produces a PE: the image name must end in .exe (and
    # Wine/CreateProcess refuse to execute extensionless images).
    target_is_windows = target_is_windows_name(target)
    needs_exe = target_is_windows or IS_WINDOWS
    bin_path = workdir / (f"bin_{name}.exe" if needs_exe else f"bin_{name}")
    run_dir = workdir / f"run_{name}"
    run_dir.mkdir(parents=True, exist_ok=True)
    if name in ("tls_test", "http2_tls_test", "https_server_test"):
        run_dir = services.root


    expected_code = get_expected_exit(content)
    extra_flags = get_extra_flags(name, content, services)
    if target:
        extra_flags = ["--target", target] + extra_flags
    if target_is_windows_name(target):
        # COFF has no linkonce dedup: cached .agm artifacts and the app unit
        # would define the same std symbols twice. Single-unit linking until
        # artifact dedup/import-libs land (docs/windows-port.md).
        if "--no-cache" not in extra_flags:
            extra_flags += ["--no-cache"]
    if target_is_wasm(target):
        # Same hazard as the COFF path, plus the std.cpu artifact cache can
        # hold native-cfg definitions that are wrong for wasm. The portable
        # core is small enough that single-unit linking is not a bottleneck.
        if "--no-cache" not in extra_flags:
            extra_flags += ["--no-cache"]
    for libdir in libdirs or []:
        extra_flags += ["-L", *libdir]
    if sanitize:
        # ASAN includes LeakSanitizer and conflicts with Silver's custom --leak-check.
        extra_flags = [f for f in extra_flags if f != "--leak-check"]
        extra_flags.append(f"-fsanitize={sanitize}")

    if update_worker:
        update_worker(name, "compiling")

    # Compile phase
    compile_cmd = [str(agc_bin), str(test_path), "-o", str(bin_path), "--no-progress"] + extra_flags
    t0 = time.perf_counter()
    try:
        cp = subprocess.run(compile_cmd, cwd=str(services.root), stdout=subprocess.PIPE,
                            stderr=subprocess.PIPE, text=True, errors="replace", timeout=compile_timeout_secs)
    except subprocess.TimeoutExpired as e:
        return TestResult(
            name, "FAIL", f"compile timeout ({compile_timeout_secs}s)",
            compile_ms=int((time.perf_counter() - t0) * 1000),
            compile_output=f"Command: {shlex.join(compile_cmd)}\n" + subprocess_output(e.stdout, e.stderr),
        )
    except Exception as e:
        return TestResult(name, "FAIL", f"failed to spawn compiler: {e}")

    compile_ms = int((time.perf_counter() - t0) * 1000)
    compile_output = subprocess_output(cp.stdout, cp.stderr)

    if cp.returncode != 0:
        return TestResult(name, "FAIL", "compile error", compile_ms=compile_ms, compile_output=compile_output)


    if update_worker:
        update_worker(name, "running")

    # Run phase
    env = os.environ.copy()
    if name == "rust_ffi_test" and services.ffi_dir:
        if target_is_windows or IS_WINDOWS:
            # DLL resolution: prepend the ffi dir to PATH and WINEPATH.
            env["PATH"] = f"{services.ffi_dir}{os.pathsep}{env.get('PATH', '')}"
            env["WINEPATH"] = f"{services.ffi_dir};{env.get('WINEPATH', '')}"
        else:
            ld_path = env.get("LD_LIBRARY_PATH", "")
            env["LD_LIBRARY_PATH"] = f"{services.ffi_dir}:{ld_path}" if ld_path else services.ffi_dir

    stdin_data = get_test_stdin(name)
    t0 = time.perf_counter()
    try:
        run_kwargs = {
            "cwd": str(run_dir),
            "stdout": subprocess.PIPE,
            "stderr": subprocess.PIPE,
            "timeout": timeout_secs,
            "env": env,
        }
        if stdin_data is not None:
            run_kwargs["input"] = stdin_data
        else:
            run_kwargs["stdin"] = subprocess.DEVNULL

        if target_is_windows and not IS_WINDOWS and not runner:
            return TestResult(
                name,
                "FAIL",
                "cannot execute Windows binary on non-Windows host without runner (use --runner wine64 or set SILVER_TEST_RUNNER/WINE)",
                compile_ms=compile_ms,
            )
        run_cmd = ([*runner, str(bin_path)]) if runner else [str(bin_path)]
        rp = subprocess.run(run_cmd, **run_kwargs)
    except subprocess.TimeoutExpired as e:
        return TestResult(
            name, "FAIL", f"timed out after {timeout_secs}s", compile_ms=compile_ms,
            run_ms=int((time.perf_counter() - t0) * 1000), compile_output=compile_output,
            run_output=f"Command: {shlex.join(run_cmd)}\n" + subprocess_output(e.stdout, e.stderr),
        )
    except Exception as e:
        return TestResult(name, "FAIL", f"failed to execute test: {e}", compile_ms=compile_ms)

    run_ms = int((time.perf_counter() - t0) * 1000)
    run_output = subprocess_output(rp.stdout, rp.stderr)




    # A failed assertion or abort must reach the process status.
    exit_code = rp.returncode
    # On Linux, negative code or signal
    if exit_code < 0:
        exit_code = 128 + (-exit_code)

    if exit_code != expected_code:
        return TestResult(
            name,
            "FAIL",
            f"exit code {exit_code}, expected {expected_code}",
            compile_ms=compile_ms,
            run_ms=run_ms,
            exit_code=exit_code,
            expected_exit=expected_code,
            run_output=run_output,
        )

    return TestResult(name, "PASS", compile_ms=compile_ms, run_ms=run_ms, exit_code=exit_code, expected_exit=expected_code, run_output=run_output)


class TestDashboard:
    def __init__(self, total_tests: int, jobs: int, is_tty: bool, verbose: bool):
        self.total = total_tests
        self.jobs = jobs
        self.is_tty = is_tty
        self.verbose = verbose
        self.passed = 0
        self.failed = 0
        self.skipped = 0
        self.done = 0
        self.workers: Dict[int, str] = {i: "idle" for i in range(jobs)}
        self.start_time = time.perf_counter()
        self.lock = threading.Lock()

    def update_worker(self, worker_id: int, text: str):
        with self.lock:
            self.workers[worker_id] = text
            if self.is_tty:
                self._render_tui()

    def on_result(self, res: TestResult):
        with self.lock:
            self.done += 1
            if res.status == "PASS":
                self.passed += 1
            elif res.status == "FAIL":
                self.failed += 1
            elif res.status == "SKIP":
                self.skipped += 1

            if not self.is_tty:
                # Streaming plain log for non-tty
                badge = f"[{res.status}]"
                timing = f"({res.compile_ms + res.run_ms}ms)" if res.status == "PASS" else f"({res.reason})"
                if self.verbose:
                    timing += f" [compile {res.compile_ms}ms, run {res.run_ms}ms]"
                print(f"  {badge:6} {res.name:<28} {timing}", flush=True)
                if res.status == "FAIL":
                    if res.compile_output:
                        print("    [Compiler Output]:\n" + "\n".join("      " + l for l in res.compile_output.splitlines()), flush=True)
                    if res.run_output:
                        print("    [Runtime Output]:\n" + "\n".join("      " + l for l in res.run_output.splitlines()), flush=True)
            else:
                self._render_tui(finished_res=res)

    def _render_tui(self, finished_res: Optional[TestResult] = None):
        elapsed = time.perf_counter() - self.start_time
        pct = (self.done / self.total) * 100 if self.total > 0 else 0
        bar_len = 24
        filled = int((pct / 100) * bar_len)
        bar = "█" * filled + "░" * (bar_len - filled)

        # If a test just finished, print a persistent line for it
        if finished_res:
            sys.stdout.write("\r" + C_CLEAR_LINE)
            if finished_res.status == "PASS":
                status_str = f"{C_GREEN}{C_BOLD}PASS{C_RESET}"
                extra = f"{C_DIM}({finished_res.compile_ms + finished_res.run_ms}ms){C_RESET}"
            elif finished_res.status == "SKIP":
                status_str = f"{C_YELLOW}{C_BOLD}SKIP{C_RESET}"
                extra = f"{C_DIM}({finished_res.reason}){C_RESET}" if finished_res.reason else ""
            else:
                status_str = f"{C_RED}{C_BOLD}FAIL{C_RESET}"
                extra = f"{C_RED}({finished_res.reason}){C_RESET}"
            if self.verbose:
                extra += f" [compile {finished_res.compile_ms}ms, run {finished_res.run_ms}ms]"
            sys.stdout.write(f"  {status_str}  {finished_res.name:<28} {extra}\n")

        # Live status header line
        sys.stdout.write("\r" + C_CLEAR_LINE)
        sys.stdout.write(
            f"[{bar}] {pct:5.1f}% ({self.done}/{self.total}) | "
            f"{C_GREEN}Passed: {self.passed}{C_RESET}  "
            f"{C_RED}Failed: {self.failed}{C_RESET}  "
            f"{C_YELLOW}Skipped: {self.skipped}{C_RESET} | "
            f"{elapsed:.1f}s"
        )
        sys.stdout.flush()

    def finish(self):
        if self.is_tty:
            sys.stdout.write("\n\n")
            sys.stdout.flush()


def save_metrics(root: Path, results: List[TestResult]) -> None:
    bench_dir = root / "bench"
    bench_dir.mkdir(exist_ok=True)
    metrics_file = bench_dir / "metrics.tsv"
    current_file = bench_dir / "current.tsv"
    try:
        with open(current_file, "w") as f:
            f.write(f"# run {time.strftime('%F %T')}\n")
            for r in results:
                if r.status == "PASS":
                    f.write(f"{r.name}\t{r.compile_ms}\t{r.run_ms}\t{r.peak_mem_kb}\n")
        with open(metrics_file, "a") as f:
            for r in results:
                if r.status == "PASS":
                    f.write(f"{r.name}\t{r.compile_ms}\t{r.run_ms}\t{r.peak_mem_kb}\n")
    except Exception:
        pass


def main():
    parser = argparse.ArgumentParser(description="Silver standard-library test runner")
    parser.add_argument("filters", nargs="*", default=[], help="Run only tests matching these filters/names")
    parser.add_argument("-j", "--jobs", type=int, default=os.cpu_count() or 4,
                        help="Number of concurrent workers (default: CPU count, or 4)")
    parser.add_argument("--list", action="store_true", help="List discovered test names and exit (honors filters)")
    parser.add_argument("--release", action="store_true", help="Use release compiler build")
    parser.add_argument("--debug", action="store_true", help="Use debug compiler build (default)")
    parser.add_argument("--no-tui", action="store_true", help="Disable live interactive TUI")
    parser.add_argument("-v", "--verbose", action="store_true", help="Verbose test execution output")
    parser.add_argument("--timeout", type=int, default=120, help="Per-test timeout in seconds")
    parser.add_argument("--compile-timeout", type=int, default=300, help="Per-test compiler timeout in seconds")
    parser.add_argument("--target", type=str, default="", help="Cross-compile for this target triple (e.g. x86_64-pc-windows-msvc)")
    parser.add_argument("--runner", type=str, default="", help="Prefix command used to execute each test binary (e.g. 'wine' on a posix host)")
    parser.add_argument("--compiler", type=Path, default=None, help="Run the stdlib suite with this compiler instead of building stage0")
    parser.add_argument("--libdir", action="append", default=[], help="Library search dir passed as -L to every compile (repeatable; e.g. generated Windows import libs)")
    parser.add_argument("--check-only", action="store_true",
                        help="Only run `agc check` on each test (frontend, any --target); nothing is linked or run")
    parser.add_argument("--sanitize", type=str, default="",
                        help="Enable sanitizers for all tests (e.g. 'address', 'leak', 'address,leak')")
    parser.add_argument("--compare", type=str, default="", help="Compare run time metrics with a baseline file")
    parser.add_argument("--skip-sandbox-net", action="store_true",
                        default=os.environ.get("SILVER_SKIP_SANDBOX_NET", "") not in ("", "0"),
                        help="Skip tests that need real networking (see SANDBOX_NET_SKIP); also SILVER_SKIP_SANDBOX_NET=1")
    args = parser.parse_args()

    root = Path(__file__).resolve().parent.parent
    compiler = args.compiler.resolve() if args.compiler is not None else None
    os.chdir(root)

    # Collect test files (before any build so --list is instant)
    tests_dir = root / "tests"
    all_test_files = sorted(tests_dir.glob("*.ag"))
    if len(all_test_files) > MAX_STDLIB_TESTS:
        parser.error(f"stdlib suite has {len(all_test_files)} programs; limit is {MAX_STDLIB_TESTS}. Extend an existing module test.")
    selected_tests: List[Path] = []

    filters = [f.strip().removesuffix(".ag").lower() for f in args.filters if f.strip()]
    is_explicit = bool(filters)

    for p in all_test_files:
        stem = p.stem
        if is_explicit:
            if any(f in stem.lower() for f in filters):
                selected_tests.append(p)
        else:
            selected_tests.append(p)

    if args.list:
        print(f"{len(selected_tests)} of {len(all_test_files)} tests selected:")
        for p in selected_tests:
            print(f"  {p.stem}")
        sys.exit(0)

    if not selected_tests:
        print(f"{C_RED}error: no tests matched {args.filters}{C_RESET}")
        sys.exit(1)

    mode = "release" if args.release else "debug"
    if compiler is None:
        # Cargo workspace root is the repo root, so stage0 binaries land in the
        # root target/ dir even though the crates live under bootstrap/.
        agc_bin = root / "target" / mode / ("agc.exe" if IS_WINDOWS else "agc")

        # Ensure stage0 is built for the ordinary integration path.
        print(f"{C_BOLD}== Building agc ({mode}) =={C_RESET}")
        build_cmd = ["cargo", "build", "-p", "agc"]
        if args.release:
            build_cmd.append("--release")
        res = subprocess.run(build_cmd)
        if res.returncode != 0:
            print(f"{C_RED}error: failed to build agc{C_RESET}")
            sys.exit(1)
    else:
        agc_bin = compiler
        print(f"{C_BOLD}== Using compiler {agc_bin} =={C_RESET}")

    if not agc_bin.is_file():
        print(f"{C_RED}error: agc binary not found at {agc_bin}{C_RESET}")
        sys.exit(1)

    target = args.target or None
    runner = shlex.split(args.runner) if args.runner else None
    # Initialize workdir and services
    workdir = Path(tempfile.mkdtemp(prefix="silver-test-run-"))
    services = BackgroundServices(root, workdir, target=target)
    atexit.register(services.cleanup)
    atexit.register(lambda: shutil.rmtree(workdir, ignore_errors=True))
    if args.check_only:
        runner = None
    elif not runner and target_is_windows_name(target) and not IS_WINDOWS:
        env_runner = os.environ.get("SILVER_TEST_RUNNER") or os.environ.get("WINE")
        if env_runner:
            runner = shlex.split(env_runner)
    if not args.check_only and not runner and target_is_wasm(target) and not IS_WINDOWS:
        # Mirror the driver's runner resolution: SILVER_TEST_RUNNER wins,
        # then node + the WASI shim the driver also writes to the temp dir.
        env_runner = os.environ.get("SILVER_TEST_RUNNER")
        if env_runner:
            runner = shlex.split(env_runner)
        elif services.has_node:
            prime_wasm_runner_shim(agc_bin)
            runner = ["node", "--no-warnings", wasm_runner_shim_path()]
    foreign_arch = foreign_target_arch(target)
    if not args.check_only and not runner and foreign_arch:
        # Mirror the driver: SILVER_TEST_RUNNER wins, then qemu user mode.
        env_runner = os.environ.get("SILVER_TEST_RUNNER")
        runner = shlex.split(env_runner) if env_runner else [f"qemu-{foreign_arch}"]
    # Each --libdir value is already a complete path from the shell/argparse;
    # re-splitting it would break paths containing spaces (e.g. a Windows SDK
    # under "Program Files").
    libdirs = [[d] for d in args.libdir]  # each value is one complete path; never resplit ("Program Files" spaces)

    selected_stems = {p.stem for p in selected_tests}
    if not args.check_only:
        services.start_service_if_needed(selected_stems)

    if IS_WINDOWS:
        os.system("")  # enable ANSI escape processing in the legacy console
    is_tty = sys.stdout.isatty() and not args.no_tui
    dashboard = TestDashboard(len(selected_tests), args.jobs, is_tty, args.verbose)

    verb = "Checking" if args.check_only else "Running"
    print(f"\n{C_BOLD}{verb} {len(selected_tests)} stdlib tests with {args.jobs} workers...{C_RESET}\n")

    results: List[TestResult] = []
    results_lock = threading.Lock()
    test_queue = list(selected_tests)
    queue_lock = threading.Lock()

    def worker_thread(worker_id: int):
        while True:
            with queue_lock:
                if not test_queue:
                    dashboard.update_worker(worker_id, "idle")
                    break
                test_path = test_queue.pop(0)

            name = test_path.stem

            # Check skip rules. A check-only run needs no services or runner,
            # so only the target's own gaps apply to it.
            skip_reason = ""
            if args.check_only:
                if target and target_is_windows_name(target) and name in WINDOWS_SKIP:
                    skip_reason = WINDOWS_SKIP[name]
                elif target and target_is_wasm(target) and name in WASM_SKIP:
                    skip_reason = WASM_SKIP[name]
            elif name in ("tls_test", "http2_tls_test", "https_server_test") and (not services.openssl_lib or not services.has_node):
                skip_reason = "requires OpenSSL and Node.js"
            elif name in ("http2_test", "websocket_test", "sse_test") and not services.has_node:
                skip_reason = "requires Node.js"
            elif name == "rust_ffi_test" and not services.ffi_dir:
                skip_reason = "requires built Rust FFI library (build bootstrap/stage0/ffi-rust)"
            elif IS_WINDOWS and name in WINDOWS_SKIP:
                skip_reason = WINDOWS_SKIP[name]
            elif target and target_is_windows_name(target) and name in WINDOWS_SKIP:
                # Cross-target runs: same skip set as a windows host.
                skip_reason = WINDOWS_SKIP[name]
            elif target and target_is_wasm(target) and name in WASM_SKIP:
                skip_reason = WASM_SKIP[name]
            elif foreign_arch and name in CROSS_ARCH_SKIP:
                skip_reason = CROSS_ARCH_SKIP[name]
            elif args.skip_sandbox_net and name in SANDBOX_NET_SKIP:
                skip_reason = SANDBOX_NET_SKIP[name]
            elif args.sanitize and name in SANITIZE_SKIP:
                skip_reason = SANITIZE_SKIP[name]

            if skip_reason:
                res = TestResult(name, "SKIP", skip_reason)
            elif args.check_only:
                res = check_single_test(test_path, agc_bin, services, target, args.compile_timeout, sanitize=args.sanitize)
            else:
                res = run_single_test(
                    test_path,
                    agc_bin,
                    workdir,
                    services,
                    timeout_secs=args.timeout,
                    update_worker=lambda n, st: dashboard.update_worker(worker_id, f"{st} {n}"),
                    target=target,
                    runner=runner,
                    libdirs=libdirs,
                    compile_timeout_secs=args.compile_timeout,
                    sanitize=args.sanitize,
                )

            with results_lock:
                results.append(res)
            dashboard.on_result(res)

    threads = []
    for wid in range(args.jobs):
        t = threading.Thread(target=worker_thread, args=(wid,), daemon=True)
        t.start()
        threads.append(t)

    for t in threads:
        t.join()

    dashboard.finish()

    # Save metrics. A check-only run has no build or run times to compare.
    if not args.check_only:
        save_metrics(root, results)

    # Print summary & slowest tests
    passed_tests = [r for r in results if r.status == "PASS"]
    failed_tests = [r for r in results if r.status == "FAIL"]
    skipped_tests = [r for r in results if r.status == "SKIP"]

    passed_tests.sort(key=lambda r: r.run_ms, reverse=True)
    if passed_tests and any(r.run_ms > 0 for r in passed_tests):
        print(f"{C_BOLD}== Slowest Tests (Execution) =={C_RESET}")
        for r in passed_tests[:5]:
            if r.run_ms > 0:
                print(f"  {r.name:<26} {r.run_ms:6} ms (compile: {r.compile_ms} ms)")
        print()

    passed_tests.sort(key=lambda r: r.compile_ms, reverse=True)
    if passed_tests:
        print(f"{C_BOLD}== Slowest Tests (Compilation) =={C_RESET}")
        for r in passed_tests[:5]:
            print(f"  {r.name:<26} {r.compile_ms:6} ms")
        print()

    # If failures occurred, print details
    if failed_tests:
        print(f"{C_RED}{C_BOLD}== Failures ({len(failed_tests)}) =={C_RESET}")
        for r in failed_tests:
            print(f"\n{C_RED}{C_BOLD}---- {r.name} ({r.reason}) ----{C_RESET}")
            if r.compile_output:
                print(f"{C_YELLOW}Compiler Output:{C_RESET}")
                for line in r.compile_output.splitlines():
                    print("  " + line)
            if r.run_output:
                print(f"{C_YELLOW}Runtime Output:{C_RESET}")
                for line in r.run_output.splitlines():
                    print("  " + line)
        print()

    # Final summary banner
    total_compile = sum(r.compile_ms for r in passed_tests)
    total_run = sum(r.run_ms for r in passed_tests)
    total_wall = int((time.perf_counter() - dashboard.start_time) * 1000)

    print(f"{C_BOLD}== Summary =={C_RESET}")
    print(f"  {C_GREEN}Passed:   {len(passed_tests)}{C_RESET}")
    print(f"  {C_RED}Failed:   {len(failed_tests)}{C_RESET}")
    print(f"  {C_YELLOW}Skipped:  {len(skipped_tests)}{C_RESET}")
    print(f"  Total Wall Time:    {total_wall / 1000:.2f}s")
    print(f"  Total Compile Time: {total_compile / 1000:.2f}s")
    print(f"  Total Run Time:     {total_run / 1000:.2f}s\n")

    if failed_tests:
        failing_names = ", ".join(r.name for r in failed_tests)
        print(f"{C_RED}{C_BOLD}Failing tests: {failing_names}{C_RESET}")
        sys.exit(1)

    print(f"{C_GREEN}{C_BOLD}All tests passed successfully!{C_RESET}")
    sys.exit(0)


if __name__ == "__main__":
    main()
