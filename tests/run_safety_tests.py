#!/usr/bin/env python3
"""Run the safety suite: programs that must be rejected or must trap.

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

Optional on either kind:

    // stage: 1

limits the case to one compiler stage. The stage of the compiler under test is
`--stage`, which defaults to 1 with `--compiler` and 0 otherwise. The safety
roadmap makes stage1 the only strict checker (#112), so a new rejection that
stage0 does not enforce is tagged `// stage: 1`.

    // flags: -O2

adds compiler flags.
"""

import argparse
import dataclasses
import os
import shutil
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from typing import List, Optional

ROOT = Path(__file__).resolve().parent.parent
SAFETY_DIR = ROOT / "tests" / "safety"
IS_WINDOWS = os.name == "nt"
KINDS = ("compile-fail", "run-trap")


@dataclasses.dataclass
class Case:
    path: Path
    kind: str
    errors: List[str]
    stderr: List[str]
    exit: Optional[int]
    stage: Optional[int]
    flags: List[str]


@dataclasses.dataclass
class Result:
    name: str
    status: str  # PASS, FAIL, SKIP
    reason: str = ""
    output: str = ""


def parse_case(path: Path) -> Case:
    kind = ""
    errors: List[str] = []
    stderr: List[str] = []
    exit_code: Optional[int] = None
    stage: Optional[int] = None
    flags: List[str] = []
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
        elif key == "stage":
            stage = int(value)
        elif key == "flags":
            flags.extend(value.split())
    if kind not in KINDS:
        raise ValueError(f"{path.name}: header needs '// safety: compile-fail' or '// safety: run-trap'")
    if kind == "compile-fail" and not errors:
        raise ValueError(f"{path.name}: compile-fail case needs at least one '// error:' line")
    return Case(path, kind, errors, stderr, exit_code, stage, flags)


def decode(value) -> str:
    if value is None:
        return ""
    if isinstance(value, bytes):
        return value.decode(errors="replace")
    return value


def run_case(case: Case, agc: Path, workdir: Path, stage: int, timeout: int) -> Result:
    name = case.path.stem
    if case.stage is not None and case.stage != stage:
        return Result(name, "SKIP", f"stage {case.stage} only")

    exe = workdir / (f"{name}.exe" if IS_WINDOWS else name)
    cmd = [str(agc), str(case.path), "-o", str(exe), "--no-progress", *case.flags]
    try:
        cp = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, errors="replace", timeout=timeout)
    except subprocess.TimeoutExpired:
        return Result(name, "FAIL", f"compile timeout ({timeout}s)")
    compile_out = cp.stdout + cp.stderr

    if case.kind == "compile-fail":
        if cp.returncode == 0:
            return Result(name, "FAIL", "compiled, expected a compile error", compile_out)
        missing = [e for e in case.errors if e not in compile_out]
        if missing:
            return Result(name, "FAIL", f"diagnostic missing: {missing}", compile_out)
        return Result(name, "PASS")

    if cp.returncode != 0:
        return Result(name, "FAIL", "compile error, expected a run-time trap", compile_out)
    try:
        rp = subprocess.run([str(exe)], cwd=workdir, capture_output=True, stdin=subprocess.DEVNULL, timeout=timeout)
    except subprocess.TimeoutExpired:
        return Result(name, "FAIL", f"run timeout ({timeout}s), expected a trap")
    code = rp.returncode if rp.returncode >= 0 else 128 - rp.returncode
    run_err = decode(rp.stderr)
    run_out = f"stdout:\n{decode(rp.stdout)}\nstderr:\n{run_err}"
    if code == 0:
        return Result(name, "FAIL", "exited 0, expected a trap", run_out)
    if case.exit is not None and code != case.exit:
        return Result(name, "FAIL", f"exit {code}, expected {case.exit}", run_out)
    missing = [s for s in case.stderr if s not in run_err]
    if missing:
        return Result(name, "FAIL", f"stderr missing: {missing}", run_out)
    return Result(name, "PASS")


def main() -> int:
    parser = argparse.ArgumentParser(description="Silver safety suite (compile-fail and run-trap cases)")
    parser.add_argument("filters", nargs="*", help="Run only cases whose name contains one of these")
    parser.add_argument("--compiler", type=Path, help="Compiler under test (default: stage0 from target/)")
    parser.add_argument("--release", action="store_true", help="Use target/release/agc when --compiler is omitted")
    parser.add_argument("--stage", type=int, choices=(0, 1), help="Stage of the compiler under test (default: 1 with --compiler, else 0)")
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
            stage = f" (stage {c.stage})" if c.stage is not None else ""
            print(f"  {c.kind:<13} {c.path.stem}{stage}")
        return 0
    if not cases:
        print("error: no safety cases selected")
        return 1

    if args.compiler is not None:
        agc = args.compiler.resolve()
        stage = 1 if args.stage is None else args.stage
    else:
        agc = ROOT / "target" / ("release" if args.release else "debug") / ("agc.exe" if IS_WINDOWS else "agc")
        stage = 0 if args.stage is None else args.stage
    if not agc.is_file():
        print(f"error: compiler not found at {agc}")
        return 1

    print(f"== Safety suite: {len(cases)} cases, compiler {agc} (stage {stage}) ==")
    workdir = Path(tempfile.mkdtemp(prefix="silver-safety-"))
    try:
        with ThreadPoolExecutor(max_workers=max(1, args.jobs)) as pool:
            results = list(pool.map(lambda c: run_case(c, agc, workdir, stage, args.timeout), cases))
    finally:
        shutil.rmtree(workdir, ignore_errors=True)

    for r in results:
        line = f"  {r.status:<4} {r.name}"
        print(f"{line}  ({r.reason})" if r.reason else line)
    failed = [r for r in results if r.status == "FAIL"]
    for r in failed:
        print(f"\n---- {r.name}: {r.reason} ----")
        for out_line in r.output.splitlines():
            print("  " + out_line)
    passed = sum(r.status == "PASS" for r in results)
    skipped = sum(r.status == "SKIP" for r in results)
    print(f"\n== Summary: {passed} passed, {len(failed)} failed, {skipped} skipped ==")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
