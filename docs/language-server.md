# Language server

`aglsp` is being rewritten in Rust on top of the compiler crate, so that the
editor and `agc check` run the same pipeline.

The earlier server, written in Silver, is archived in
[silver-aglsp](https://github.com/CierCier/silver-aglsp). Releases up to v0.3.0
include it as `aglsp`. [`scripts/check_lsp.py`](../scripts/check_lsp.py) is its
protocol suite; the new server is held to the same scenarios.
