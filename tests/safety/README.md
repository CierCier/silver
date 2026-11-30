# Safety suite

Programs here must be **rejected by the compiler** or must **trap at run
time**. They pin the guarantees the safety roadmap (#110) adds, so a check that
silently stops firing fails CI. They are not part of the stdlib suite and do
not count toward its program cap.

```sh
python3 tests/run_safety_tests.py                          # stage0 from target/debug
python3 tests/run_safety_tests.py --compiler /tmp/agc-stage1   # stage1
python3 tests/run_safety_tests.py --list
```

Each file starts with `//` header lines; the first non-comment line ends them.

| Header | Meaning |
| --- | --- |
| `// safety: compile-fail` | The compiler must exit non-zero. |
| `// error: <text>` | Required for compile-fail. Each line is a substring that must appear in the compiler output. |
| `// safety: run-trap` | The program must compile, then exit non-zero. |
| `// exit: <n>` | Run-trap exit status must be exactly `n` (a signal N counts as 128+N, so an abort is 134). |
| `// stderr: <text>` | Each line is a substring that must appear in the program's stderr. |
| `// stage: 0` or `// stage: 1` | Run the case only for that compiler stage. `--stage` names the stage under test; it defaults to 1 with `--compiler`, 0 otherwise. |
| `// flags: <flags>` | Extra compiler flags. |

Stage1 is the strict checker (#112). A new rejection that stage0 does not
enforce gets `// stage: 1`; do not add the check to stage0 to make the case
pass there.

Keep one guarantee per file and say in a comment why the program must fail.
