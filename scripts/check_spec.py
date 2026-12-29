#!/usr/bin/env python3
"""Check the language specification in docs/spec against the compiler.

Every rule starts a paragraph with its bold ID, as in **`expr.order`**. The
script checks that IDs are unique, that an ID used elsewhere exists, that
relative links resolve, and that each test named on a `Tests:` line exists.

Each ```silver block says what the compiler must do with it:

    ```silver run              builds and exits 0
    ```silver prints="1 2"     builds, exits 0 and prints this (trimmed)
    ```silver error="text"     is rejected, and a diagnostic contains the text
    ```silver trap             builds, then aborts when it runs
    ```silver ignore           is not checked

Three more modes record where the compiler does not follow the spec yet. They
fail once it does, so that a fixed deviation is taken off the list:

    ```silver accepted         builds, but should be an error
    ```silver rejected="text"  is rejected, but should build
    ```silver wrong="8"        prints this, but should print something else

`except-macos` after one of these modes skips the block on macOS, for a deviation
that does not show there.

A block without a `main(` is wrapped in one,
below its leading imports.

    python3 scripts/check_spec.py                 # target/debug/agc
    python3 scripts/check_spec.py --release own   # only blocks under own.* rules
    python3 scripts/check_spec.py --notes DIR     # notes that cite the spec, not the spec

Notes define no rules. Their blocks, links and rule IDs are checked the same way,
except that a dotted name counts as a rule ID only if a chapter uses its prefix.
"""

import argparse
import dataclasses
import os
import re
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SPEC = ROOT / "docs" / "spec"
SAFETY = ROOT / "tests" / "safety"
IS_WINDOWS = os.name == "nt"
IS_MACOS = sys.platform == "darwin"

RULE = re.compile(r"^(?:- )?\*\*`([a-z]+(?:\.[a-z0-9-]+)+)`\*\*")
MENTION = re.compile(r"`([a-z]+(?:\.[a-z0-9-]+)+)`")
LINK = re.compile(r"\]\((?:<([^>#]*)(?:#[^>]*)?>|([^)#\s]*)(?:#[^)]*)?)\)")
FENCE = re.compile(r"^ {0,3}(`{3,})([^\s`]*)\s*([^`]*?)\s*$")
MAIN = re.compile(r"^\s*(?:i32|void)\s+main\s*\(", re.MULTILINE)
MODE = re.compile(r'^(run|trap|accepted|ignore|prints|error|rejected|wrong)(?:="([^"]*)")?( except-macos)?$')
# What a dotted name starts with when it is a module, a file or an expression.
NOT_RULES = ("std", "silver", "a")
TAKES_TEXT = ("prints", "error", "rejected", "wrong")
FIXED = "no longer deviates from the spec: take it off the list"
ANSI = re.compile(r"\x1b\[[0-9;]*m")


@dataclasses.dataclass
class Block:
    where: str
    rule: str
    mode: str
    text: str
    code: str


def read_spec(problems, notes=None):
    """The rules of every chapter, and the code blocks of the chapters or the notes."""
    rules, blocks = read_files(sorted(SPEC.glob("*.md")), problems, {})
    if notes is None:
        return rules, blocks
    paths = sorted(notes.rglob("*.md"))
    if not paths:
        problems.append(f"{notes}: no Markdown files")
    return rules, read_files(paths, problems, rules)[1]


def read_files(paths, problems, known):
    """The rules and code blocks of `paths`, which may cite the `known` rules."""
    rules, blocks, mentions = {}, [], []
    prefixes = {name.split(".")[0] for name in known}
    for path in paths:
        rule, fence = "", None
        for number, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
            where = f"{path.relative_to(ROOT)}:{number}"
            mark = FENCE.match(line)
            if fence is not None:
                if mark and not mark[2] and not mark[3] and len(mark[1]) >= len(fence[2][1]):
                    blocks.extend(finish(fence, problems))
                    fence = None
                else:
                    fence[3].append(line)
                continue
            if mark:
                fence = (where, rule, mark, [])
                continue
            if line.lstrip().startswith("```"):
                problems.append(f"{where}: Markdown does not read this as the start of a code block")
            found = RULE.match(line)
            if found:
                rule = found[1]
                if known:
                    problems.append(f"{where}: notes cannot define rule `{rule}`")
                elif rule in rules:
                    problems.append(f"{where}: rule `{rule}` is already defined at {rules[rule]}")
                rules[rule] = where
            mentions += [(where, name) for name in MENTION.findall(line)]
            for target in map("".join, LINK.findall(line)):
                if target and "://" not in target and not (path.parent / target).exists():
                    problems.append(f"{where}: broken link {target}")
            if line.startswith("Tests:"):
                for name in re.findall(r"`([^`]+)`", line):
                    if not any(SAFETY.glob(f"{name}.ag")):
                        problems.append(f"{where}: no safety test matches {name}")
        if fence is not None:
            problems.append(f"{fence[0]}: code block is not closed")
    for where, name in mentions:
        prefix = name.split(".")[0]
        if prefix in NOT_RULES or (known and prefix not in prefixes):
            continue
        if name not in (known or rules):
            problems.append(f"{where}: rule `{name}` does not exist")
    return rules, blocks


def finish(fence, problems):
    where, rule, mark, lines = fence
    if mark[2] != "silver":
        return []
    mode = MODE.match(mark[3])
    if not mode or (mode[1] in TAKES_TEXT) != (mode[2] is not None):
        problems.append(f"{where}: unknown block mode {mark[3]!r}")
        return []
    if mode[3] and IS_MACOS:
        return []
    return [Block(where, rule, mode[1], mode[2] or "", "\n".join(lines) + "\n")]


def program(code):
    if MAIN.search(code):
        return code
    lines = code.splitlines()
    split = next((i for i, line in enumerate(lines) if line and not line.startswith("import ")), len(lines))
    return "\n".join([*lines[:split], "i32 main() {", *lines[split:], "return 0;", "}", ""])


def check(block, agc, workdir, timeout):
    """What is wrong with a block, or None."""
    workdir = Path(tempfile.mkdtemp(dir=workdir))  # two paths can give the same stem
    stem = re.sub(r"\W+", "_", block.where)
    source, exe = workdir / f"{stem}.ag", workdir / (stem + (".exe" if IS_WINDOWS else ""))
    source.write_text(program(block.code), encoding="utf-8")
    try:
        built = subprocess.run(
            [str(agc), str(source), "-o", str(exe), "--no-progress", "-Wno-unsafe"],
            cwd=ROOT, capture_output=True, text=True, errors="replace", timeout=timeout,
        )
        output = ANSI.sub("", built.stdout + built.stderr)
        rejected = built.returncode != 0
        if block.mode in ("error", "rejected"):
            if not rejected:
                return "compiled, but the spec says it is an error" if block.mode == "error" else FIXED
            return None if block.text in output else f"no diagnostic contains {block.text!r}\n{output}"
        if block.mode == "accepted":
            return f"{FIXED}\n{output}" if rejected else None
        if rejected:
            return f"does not compile\n{output}"
        ran = subprocess.run([str(exe)], cwd=workdir, capture_output=True, stdin=subprocess.DEVNULL, timeout=timeout)
    except subprocess.TimeoutExpired:
        return f"timed out after {timeout}s"
    if block.mode == "trap":
        # An abort, not a segmentation fault or an ordinary non-zero exit.
        aborted = ran.returncode != 0 if IS_WINDOWS else ran.returncode == -6
        return None if aborted else f"exit {ran.returncode}, expected an abort"
    if ran.returncode != 0:
        return f"exit {ran.returncode}, expected 0\n{ran.stderr.decode(errors='replace')}"
    printed = ran.stdout.decode(errors="replace").strip()
    if block.mode in ("prints", "wrong") and printed != block.text:
        return f"printed {printed!r}, expected {block.text!r}" if block.mode == "prints" else FIXED
    return None


def main():
    parser = argparse.ArgumentParser(description="Check docs/spec against the compiler")
    parser.add_argument("filters", nargs="*", help="check only blocks under rules that start with one of these")
    parser.add_argument("--compiler", type=Path, help="compiler under test (default: the Cargo build)")
    parser.add_argument("--notes", type=Path, help="check the Markdown files in this directory of the repository, not the spec")
    parser.add_argument("--release", action="store_true", help="use the release Cargo build")
    parser.add_argument("-j", "--jobs", type=int, default=os.cpu_count() or 4)
    parser.add_argument("--timeout", type=int, default=120, help="seconds for each build or run")
    args = parser.parse_args()
    notes = args.notes and args.notes.resolve()
    if notes and not notes.is_relative_to(ROOT):
        parser.error(f"--notes must be inside {ROOT}")
    if notes and args.filters:
        parser.error("--notes takes no filters: its blocks belong to no rule")

    problems = []
    rules, blocks = read_spec(problems, notes)
    checked = [
        block for block in blocks
        if block.mode != "ignore" and (not args.filters or block.rule.startswith(tuple(args.filters)))
    ]
    profile = "release" if args.release else "debug"
    agc = (args.compiler or ROOT / "target" / profile / ("agc.exe" if IS_WINDOWS else "agc")).resolve()
    if not agc.is_file():
        print(f"error: compiler not found at {agc}; build it with: cargo build -p agc")
        return 1
    with tempfile.TemporaryDirectory(prefix="silver-spec-") as directory:
        with ThreadPoolExecutor(max_workers=max(1, args.jobs)) as pool:
            results = pool.map(lambda block: check(block, agc, Path(directory), args.timeout), checked)
            problems += [f"{block.where} (`{block.rule}`): {why}" for block, why in zip(checked, results) if why]
    for problem in problems:
        print(problem)
    print(f"spec: {len(rules)} rules, {len(checked)} examples checked, {len(problems)} problems")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main())
