#!/usr/bin/env python3
"""Decide which CI jobs a change needs.

Reads changed paths (one per line) on stdin and prints `<job>=true|false`
lines, one per CI job (hyphens become underscores), for $GITHUB_OUTPUT.

Every changed path is matched against RULES. A path that matches no rule and
no NO_CI entry runs every job, so a new top-level directory or an unexpected
input fails safe instead of being skipped silently. Pass `--all` to turn every
job on (pushes to main, manual runs).

    git diff --name-only --no-renames HEAD^1 HEAD | python3 scripts/ci_changes.py
"""
import sys

# Every platform job builds the compiler and runs the stdlib suite, so these
# inputs feed all of them.
COMPILER_JOBS = [
    "linux-x86_64",
    "linux-aarch64",
    "windows-x86_64",
    "wasi-wasm32",
]
JOBS = COMPILER_JOBS + ["editor-tools"]

# (path prefix or exact path, jobs it affects). A prefix ends with "/".
RULES = [
    # The workflow and this script decide what runs: check everything.
    (".github/workflows/", JOBS),
    ("scripts/ci_changes.py", JOBS),
    # The compiler, its FFI and vendored bindings, the stdlib, and the suites.
    ("bootstrap/", COMPILER_JOBS),
    ("Cargo.toml", COMPILER_JOBS),
    ("Cargo.lock", COMPILER_JOBS),
    ("clippy.toml", COMPILER_JOBS),
    ("std/", COMPILER_JOBS),
    ("tests/", COMPILER_JOBS),
    ("vendor/", COMPILER_JOBS),
    # The language server suite runs on x86_64 Linux and reads examples/.
    ("scripts/check_lsp.py", ["linux-x86_64"]),
    ("examples/", ["linux-x86_64"]),
    # The same job compiles the examples in the language specification.
    ("scripts/check_spec.py", ["linux-x86_64"]),
    ("docs/spec/", ["linux-x86_64"]),
    # The Windows job builds agc against LLVM-C.dll through this shim.
    ("scripts/llvm-config-shim/", ["windows-x86_64"]),
    # Grammar, Zed and VS Code extensions.
    ("tools/", ["editor-tools"]),
]

# Paths no CI job reads, except where a rule above names a part of them. nix/ and the flake are the local dev shell and
# `nix run .#check`; CI installs LLVM from apt and does not use them.
NO_CI = [
    "docs/",
    "assets/",
    "nix/",
    "flake.nix",
    "flake.lock",
    ".envrc",
    ".hoplite/",
    ".github/PULL_REQUEST_TEMPLATE.md",
    "README.md",
    "SYNTAX.md",
    "AGENTS.md",
    "CONTRIBUTING.md",
    "CODE_OF_CONDUCT.md",
    "LICENSE",
    "rustfmt.toml",
    "scripts/bench_compile.py",
    "scripts/benchmark_lsp.py",
    "scripts/benchmark_lsp_edits.py",
    "scripts/check.sh",
    "scripts/create-linux-bundle.sh",
    "scripts/gen-syscall-wrappers.py",
    "scripts/gen-win-importlibs.sh",
    "scripts/http_perf_rig.py",
    "scripts/install.sh",
    "scripts/release-local.sh",
    "scripts/set-user-env.ps1",
    "scripts/setup-windows.ps1",
]


def matches(path, entry):
    return path.startswith(entry) if entry.endswith("/") else path == entry


def affected(paths):
    needed = set()
    for path in paths:
        hit = False
        for entry, jobs in RULES:
            if matches(path, entry):
                needed.update(jobs)
                hit = True
        # tools/check.sh parses every .ag file in the repository.
        if path.endswith(".ag"):
            needed.add("editor-tools")
            hit = True
        if not hit and not any(matches(path, entry) for entry in NO_CI):
            print(f"unclassified path, running every job: {path}", file=sys.stderr)
            needed.update(JOBS)
    return needed


def main():
    if "--all" in sys.argv[1:]:
        needed = set(JOBS)
    else:
        paths = [line.strip() for line in sys.stdin if line.strip()]
        needed = affected(paths)
    for job in JOBS:
        key = job.replace("-", "_")
        print(f"{key}={'true' if job in needed else 'false'}")


if __name__ == "__main__":
    main()
