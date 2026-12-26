"""Opus 5.6's scalar model, transcribed and independently checked by Codex.

Run from the repository root. The output directory must be new.
"""

import argparse
from collections import Counter
import csv
from itertools import combinations, product
from pathlib import Path
import re
import subprocess


# Each type in this small domain has a distinct size, so the result identifies T.
SIZE = {"u8": 1, "i32": 4, "i64": 8, "i128": 16}
SPELLING = {"u8": "b", "i32": "n", "i64": "w", 5: "5", 300: "300"}
ARGS = list(product(SPELLING, repeat=2))
SIGNATURES = list(product(["T", *SIZE], repeat=2))
GROUPS = [cs for n in (1, 2) for cs in combinations(SIGNATURES, n)]


def score(signature, args, join):
    sources = [a for p, a in zip(signature, args) if p == "T"]
    binding = None
    if sources:
        # The four types form a chain under lossless widening. Both literals default to i32.
        if join:
            binding = max((a for a in sources if isinstance(a, str)), key=SIZE.get, default="i32")
        else:
            binding = sources[0] if isinstance(sources[0], str) else "i32"
    conversions = 0
    for parameter, arg in zip(signature, args):
        target = binding if parameter == "T" else parameter
        if isinstance(arg, int):
            if target == "u8" and arg > 255:
                return None
            conversions += target != "i32"
        else:
            if SIZE[arg] > SIZE[target]:
                return None
            conversions += arg != target
    return conversions, binding


def select(group, args, join):
    candidates = []
    for index, signature in enumerate(group, start=1):
        result = score(signature, args, join)
        if result is not None:
            cost, binding = result
            candidates.append((cost, index * 100 + SIZE.get(binding, 0)))
    if not candidates:
        return "none"
    if len(candidates) == 2 and candidates[0][0] == candidates[1][0]:
        return "ambiguous"
    return min(candidates)[1]


def emit(path, groups, calls, rejected):
    lines = ["import std.io;"]
    sites = {}
    for key, group in groups:
        for index, signature in enumerate(group, start=1):
            generic = "T" in signature
            params = "<T>" if generic else ""
            size = "@size(T)" if generic else "0"
            left, right = signature
            lines.append(f"i64 fn_{key}{params}({left} x, {right} y) {{ return {100*index} + {size}; }}")
    lines.append("i32 main() { u8 b = 1; i32 n = 1; i64 w = 1;")
    for i, (key, args) in enumerate(calls):
        if i in rejected:
            continue
        x, y = map(SPELLING.get, args)
        lines.append(f'@println("{i} {{}}", fn_{key}({x}, {y}));')
        sites[len(lines)] = i
    lines.append("return 0; }")
    path.write_text("\n".join(lines) + "\n")
    return sites


def measure(folder, groups):
    folder.mkdir()
    calls = [(key, args) for key, _ in groups for args in ARGS]
    outcomes = {}
    compiler = "target/debug/agc"
    # Save rejected calls with diagnostics, then compile and run only the survivors.
    while True:
        src = folder / f"check-{len(outcomes)}.ag"
        sites = emit(src, groups, calls, outcomes)
        result = subprocess.run([compiler, "check", src], capture_output=True, text=True, timeout=120)
        log = re.sub(r"\x1b\[[0-9;]*m", "", result.stdout + result.stderr)
        src.with_suffix(".log").write_text(log)
        if result.returncode == 0:
            break
        if result.returncode != 2:
            raise RuntimeError(f"unexpected compiler exit {result.returncode} at {src}")
        before = len(outcomes)
        for line in log.splitlines():
            if not line.startswith("error:"):
                continue
            match = re.search(r"\.ag:(\d+):\d+: (ambiguous overload|no matching overload)", line)
            if not match or int(match[1]) not in sites:
                raise RuntimeError(line)
            site = sites[int(match[1])]
            if site in outcomes:
                raise RuntimeError(f"duplicate diagnostic at {src} for call {site}")
            outcomes[site] = "ambiguous" if match[2].startswith("ambiguous") else "none"
        if len(outcomes) == before:
            raise RuntimeError(f"unexpected check failure at {src}")
    binary = folder / "accepted"
    with (folder / "build.log").open("w") as log:
        subprocess.run([compiler, "build", src, "--no-cache", "-o", binary], stderr=log, check=True, timeout=120)
    output = subprocess.check_output([binary], text=True, timeout=30)
    (folder / "observed.txt").write_text(output)
    remaining = set(sites.values())
    for line in output.splitlines():
        index, code = map(int, line.split())
        remaining.remove(index)
        outcomes[index] = code
    if remaining:
        raise RuntimeError(f"missing program output at {src}")
    return {call: outcomes[i] for i, call in enumerate(calls)}


def classify(old, new):
    if isinstance(old, int):
        if not isinstance(new, int):
            return "rejected"
        if old != new:
            return "target" if old // 100 != new // 100 else "type"
    elif isinstance(new, int):
        return "accepted"
    return "same-or-both-errors"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("out", type=Path)
    out = parser.parse_args().out.resolve()
    out.mkdir()
    version = subprocess.check_output(["target/debug/agc", "--version"], text=True)
    (out / "version.txt").write_text(version)
    measured = {}
    for i in range(8):
        groups = list(enumerate(GROUPS))[i::8]
        measured.update(measure(out / str(i), groups))
    counts, gated, asymmetric = Counter(), Counter(), Counter()
    differences = 0
    with (out / "calls.csv").open("w") as data:
        writer = csv.writer(data)
        writer.writerow(["group", "signatures", "arguments", "agc", "baseline", "join", "migration", "change"])
        for (key, args), actual in measured.items():
            group = GROUPS[key]
            old = select(group, args, False)
            new = select(group, args, True)
            gate = "reject-change" if isinstance(old, int) and old != new else new
            differences += old != actual
            change = classify(old, new)
            counts[change] += 1
            gated[classify(old, gate)] += 1
            reverse = tuple(s[::-1] for s in group)
            asymmetric["baseline"] += old != select(reverse, args[::-1], False)
            asymmetric["join"] += new != select(reverse, args[::-1], True)
            writer.writerow([key, group, args, actual, old, new, gate, change])
    print(version.strip(), len(measured), "calls,", differences, "baseline mismatches")
    print("join", dict(counts), "migration", dict(gated), "asymmetric", dict(asymmetric))
    return int(differences != 0 or len(measured) != 8125)


if __name__ == "__main__":
    raise SystemExit(main())
