# Safety suite

Programs here must be **rejected by the compiler** or must **trap at run
time**. A few are near misses that **must still compile**, so a check that
starts rejecting sound code fails CI too. They pin the guarantees the safety roadmap (#110) adds, so a check that
silently stops firing fails CI. They are not part of the stdlib suite and do
not count toward its program cap.

The suite runs on stage1 only. Stage1 is the strict checker and stage0 is a
bootstrap compiler that is not held to these cases (#112, see `AGENTS.md`).

```sh
target/debug/agc build silver.toml --bin agc --no-cache -o /tmp/agc-stage1
python3 tests/run_safety_tests.py --compiler /tmp/agc-stage1
python3 tests/run_safety_tests.py --list
```

Each file starts with `//` header lines; the first non-comment line ends them.

| Header | Meaning |
| --- | --- |
| `// safety: compile-fail` | The compiler must exit non-zero. |
| `// error: <text>` | Required for compile-fail. Each line is a substring that must appear in the compiler output. |
| `// safety: run-trap` | The program must compile, then exit non-zero. |
| `// safety: compile-pass` | The program must compile. Pair it with the compile-fail case it borders. |
| `// safety: run-pass` | The program must compile, then exit 0. Use it when the borderline is a computed value, such as what an overload receives. |
| `// exit: <n>` | Run-trap exit status must be exactly `n` (a signal N counts as 128+N, so an abort is 134). |
| `// stderr: <text>` | Each line is a substring that must appear in the program's stderr. |
| `// flags: <flags>` | Extra compiler flags. |
| `// warning: <text>` | Compile-pass only. Each line is a substring that must appear in the compiler output. |
| `// no-warning: <text>` | Compile-pass only. Each line is a substring that must not appear in the compiler output. |

Inferred unsafety (#117) is reported as a warning, not an error, so the
`unsafe_*` cases are compile-pass cases with `warning:` lines, and their near
misses use `no-warning: unsafe operation`.

A new rule goes into stage1 only; do not add it to stage0 as well.

Keep one guarantee per file and say in a comment why the program must fail.
