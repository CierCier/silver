#!/usr/bin/env python3
"""Run the safety suite: programs that must be rejected or must trap, and
near misses that must still compile.

Each `tests/safety/*.ag` file declares its expectation in leading `//` header
comments:

    // safety: compile-fail
    // error: use of moved value 'a'

The compiler must exit non-zero and its output must contain every `error:`
substring (one per line, all required).

    // safety: run-trap
    // exit: 134
    // stderr: index out of bounds

The program must compile, then exit non-zero when run. `exit:` pins the exact
status (a signal N counts as 128+N); `stderr:` lines must all appear in the
program's stderr.

    // safety: compile-pass

The program must compile. Use it next to a compile-fail case to pin the
borderline that a check must not cross (a false positive).

    // warning: unsafe operation: dereferences raw pointer
    // no-warning: unsafe operation

On a compile-pass case, each `warning:` substring must appear in the compiler
output and no `no-warning:` substring may. Inferred unsafety (#117) is a
warning, so its cases are compile-pass cases with these lines.

    // safety: run-pass

The program must compile, then exit 0 when run. Use it when a check's
borderline is a value the program computes, such as the overload a literal
picks and the value it receives.

Optional on any kind:

    // flags: -O2

adds compiler flags.

`tests/safety/known_failures.txt` lists cases the compiler does not handle yet.
A listed case that fails is reported as KNOWN and does not fail the run. A
listed case that passes does fail it, so the list only shrinks.
"""

import argparse
import dataclasses
import os
import re
import shutil
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from typing import List, Optional, Set

ROOT = Path(__file__).resolve().parent.parent
SAFETY_DIR = ROOT / "tests" / "safety"
KNOWN_FAILURES = SAFETY_DIR / "known_failures.txt"
IS_WINDOWS = os.name == "nt"
KINDS = ("compile-fail", "run-trap", "compile-pass", "run-pass")


@dataclasses.dataclass
class Case:
    path: Path
    kind: str
    errors: List[str]
    stderr: List[str]
    exit: Optional[int]
    flags: List[str]
    warnings: List[str] = dataclasses.field(default_factory=list)
    no_warnings: List[str] = dataclasses.field(default_factory=list)


@dataclasses.dataclass
class Result:
    name: str
    status: str  # PASS, FAIL or KNOWN
    reason: str = ""
    output: str = ""


def parse_case(path: Path) -> Case:
    kind = ""
    errors: List[str] = []
    stderr: List[str] = []
    exit_code: Optional[int] = None
    flags: List[str] = []
    warnings: List[str] = []
    no_warnings: List[str] = []
    for raw in path.read_text(errors="replace").splitlines():
        line = raw.strip()
        if not line:
            continue
        if not line.startswith("//"):
            break  # headers end at the first code line
        key, sep, value = line[2:].strip().partition(":")
        if not sep:
            continue
        key, value = key.strip(), value.strip()
        if key == "safety":
            kind = value
        elif key == "error":
            errors.append(value)
        elif key == "stderr":
            stderr.append(value)
        elif key == "exit":
            exit_code = int(value)
        elif key == "flags":
            flags.extend(value.split())
        elif key == "warning":
            warnings.append(value)
        elif key == "no-warning":
            no_warnings.append(value)
    if kind not in KINDS:
        raise ValueError(f"{path.name}: header needs '// safety: compile-fail', 'run-trap', 'compile-pass' or 'run-pass'")
    if kind == "compile-fail" and not errors:
        raise ValueError(f"{path.name}: compile-fail case needs at least one '// error:' line")
    if (warnings or no_warnings) and kind != "compile-pass":
        raise ValueError(f"{path.name}: 'warning:' and 'no-warning:' lines need '// safety: compile-pass'")
    return Case(path, kind, errors, stderr, exit_code, flags, warnings, no_warnings)


def read_known_failures() -> Set[str]:
    if not KNOWN_FAILURES.is_file():
        return set()
    lines = (line.split("#", 1)[0].strip() for line in KNOWN_FAILURES.read_text().splitlines())
    return {line for line in lines if line}


def apply_known_failure(result: Result, known: Set[str]) -> Result:
    if result.name not in known:
        return result
    if result.status == "PASS":
        return Result(result.name, "FAIL", f"passes now; remove it from {KNOWN_FAILURES.name}")
    return Result(result.name, "KNOWN", result.reason, result.output)


def decode(value) -> str:
    if value is None:
        return ""
    if isinstance(value, bytes):
        return value.decode(errors="replace")
    return value


def run_case(case: Case, agc: Path, workdir: Path, timeout: int) -> Result:
    name = case.path.stem
    exe = workdir / (f"{name}.exe" if IS_WINDOWS else name)
    cmd = [str(agc), str(case.path), "-o", str(exe), "--no-progress", *case.flags]
    try:
        cp = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, errors="replace", timeout=timeout)
    except subprocess.TimeoutExpired:
        return Result(name, "FAIL", f"compile timeout ({timeout}s)")
    # Expected lines are matched as text; diagnostics are always colored.
    compile_out = re.sub(r"\x1b\[[0-9;]*m", "", cp.stdout + cp.stderr)

    if case.kind == "compile-fail":
        if cp.returncode == 0:
            return Result(name, "FAIL", "compiled, expected a compile error", compile_out)
        missing = [e for e in case.errors if e not in compile_out]
        if missing:
            return Result(name, "FAIL", f"diagnostic missing: {missing}", compile_out)
        return Result(name, "PASS")

    if case.kind == "compile-pass":
        if cp.returncode != 0:
            return Result(name, "FAIL", "compile error, expected it to compile", compile_out)
        missing = [w for w in case.warnings if w not in compile_out]
        if missing:
            return Result(name, "FAIL", f"warning missing: {missing}", compile_out)
        unwanted = [w for w in case.no_warnings if w in compile_out]
        if unwanted:
            return Result(name, "FAIL", f"unexpected warning: {unwanted}", compile_out)
        return Result(name, "PASS")

    expected_run = "a clean exit" if case.kind == "run-pass" else "a run-time trap"
    if cp.returncode != 0:
        return Result(name, "FAIL", f"compile error, expected {expected_run}", compile_out)
    try:
        rp = subprocess.run([str(exe)], cwd=workdir, capture_output=True, stdin=subprocess.DEVNULL, timeout=timeout)
    except subprocess.TimeoutExpired:
        return Result(name, "FAIL", f"run timeout ({timeout}s), expected {expected_run}")
    code = rp.returncode if rp.returncode >= 0 else 128 - rp.returncode
    run_err = decode(rp.stderr)
    run_out = f"stdout:\n{decode(rp.stdout)}\nstderr:\n{run_err}"
    if case.kind == "run-pass":
        if code != 0:
            return Result(name, "FAIL", f"exit {code}, expected 0", run_out)
        return Result(name, "PASS")
    if code == 0:
        return Result(name, "FAIL", "exited 0, expected a trap", run_out)
    if case.exit is not None and code != case.exit:
        return Result(name, "FAIL", f"exit {code}, expected {case.exit}", run_out)
    missing = [s for s in case.stderr if s not in run_err]
    if missing:
        return Result(name, "FAIL", f"stderr missing: {missing}", run_out)
    return Result(name, "PASS")


def main() -> int:
    parser = argparse.ArgumentParser(description="Silver safety suite (compile-fail, run-trap, compile-pass and run-pass cases)")
    parser.add_argument("filters", nargs="*", help="Run only cases whose name contains one of these")
    parser.add_argument("--compiler", type=Path, help="Compiler under test (default: the Cargo build)")
    parser.add_argument("--release", action="store_true", help="Use the release Cargo build")
    parser.add_argument("-j", "--jobs", type=int, default=os.cpu_count() or 4)
    parser.add_argument("--timeout", type=int, default=120, help="Per-step timeout in seconds")
    parser.add_argument("--list", action="store_true", help="List cases and exit")
    args = parser.parse_args()

    try:
        cases = [parse_case(p) for p in sorted(SAFETY_DIR.glob("*.ag"))]
    except ValueError as e:
        print(f"error: {e}")
        return 1
    if args.filters:
        cases = [c for c in cases if any(f in c.path.stem for f in args.filters)]
    if args.list:
        for c in cases:
            print(f"  {c.kind:<13} {c.path.stem}")
        return 0
    if not cases:
        print("error: no safety cases selected")
        return 1

    known = read_known_failures()
    unknown_names = known - {p.stem for p in SAFETY_DIR.glob("*.ag")}
    if unknown_names:
        print(f"error: {KNOWN_FAILURES.name} names missing cases: {', '.join(sorted(unknown_names))}")
        return 1

    if args.compiler is not None:
        agc = args.compiler.resolve()
    else:
        profile = "release" if args.release else "debug"
        agc = ROOT / "target" / profile / ("agc.exe" if IS_WINDOWS else "agc")
    if not agc.is_file():
        print(f"error: compiler not found at {agc}; build it with: cargo build -p agc")
        return 1

    print(f"== Safety suite: {len(cases)} cases, compiler {agc} ==")
    workdir = Path(tempfile.mkdtemp(prefix="silver-safety-"))
    try:
        with ThreadPoolExecutor(max_workers=max(1, args.jobs)) as pool:
            results = list(pool.map(lambda c: apply_known_failure(run_case(c, agc, workdir, args.timeout), known), cases))
    finally:
        shutil.rmtree(workdir, ignore_errors=True)

    for r in results:
        line = f"  {r.status:<5} {r.name}"
        print(f"{line}  ({r.reason})" if r.reason else line)
    failed = [r for r in results if r.status == "FAIL"]
    for r in failed:
        print(f"\n---- {r.name}: {r.reason} ----")
        for out_line in r.output.splitlines():
            print("  " + out_line)
    passed = sum(r.status == "PASS" for r in results)
    known_count = sum(r.status == "KNOWN" for r in results)
    print(f"\n== Summary: {passed} passed, {len(failed)} failed, {known_count} known failures ==")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
