"""Reproduce observations at 8271c901. This snapshot deliberately includes compiler bugs."""

import argparse
import os
from pathlib import Path
import re
import subprocess


TAG = 'struct Tag<T> { i32 n; }\nTag<T> make<T>() { Tag<T> v = { .n = 7 }; return v; }'
COUNT = 'i64 count<T, const i64 N>(&T[N] a) { return N; }'
SAME = 'T same<T>(T v) { return v; }'
PICK = 'T pick<T>(T a, T b) { return a; }'
WIDTH = 'i64 width<T, const i64 W>(T x) { return W; }'
BYTES = 'i32 bytes<T>(T x, T y) { return (i32)@size(T); }'
OBSERVE = 'i32 seen = 0; T width<T>(T x) { seen = (i32)@size(T); return x; }'
BLOCK = 'struct Block<const i64 N> { i32 n; }\nBlock<N> make<const i64 N>() { Block<N> b = { .n = (i32)N }; return b; }'
ROUTE = 'i32 route(i32 x) { return 1; }\ni64 route(i64 x) { return 2; }'
KERNEL = """import std.kernel;
#[kernel]
T scale<T{Copy}, const i64 D>(Kernel<D> k, Input<T, D> src, T gain) {
	return src[k] * gain;
}"""
EXTRA_SLOT = KERNEL.replace("const i64 D>", "const i64 D, const i64 W>")
LAUNCH = """let dev = Device.cpu();
	let x = Tensor<f32, 2>.full({ 2, 2 }, 3.0);
	let y = scale(&dev, &x, 2.0);
	return y[{ 1, 1 }] == 6.0 ? 0 : 1;"""

# Each entry gives the declarations, main body and observed outcome.
# An integer is a program's exit status. A diagnostic identifies its first failing phase.
CASES = {
    "kernel": (KERNEL, LAUNCH, 0),
    "kernel_open": (EXTRA_SLOT, LAUNCH, "check:cannot infer generic argument for 'scale'"),
    "kernel_explicit": (EXTRA_SLOT, LAUNCH.replace("scale(", "scale<f32, 2, 16>("), 0),
    "two_levels": (
        TAG + '\n' + SAME,
        'Tag<i32> x = same(make()); return x.n - 7;', 'check:type mismatch: expected Tag<i32>, found Tag<T>',
    ),
    "two_levels_control": (
        TAG + '\n' + SAME,
        'Tag<i32> x = same(make<i32>()); return x.n - 7;', 0,
    ),
    "carg": (
        WIDTH,
        'return (i32)width(7) - 16;', "check:cannot infer generic argument for 'width' from the argument types",
    ),
    "carg_partial": (
        WIDTH,
        'return (i32)width<_,16>(7) - 16;', 'check:a generic argument may be skipped only on a function parameter',
    ),
    "carg_explicit": (
        WIDTH,
        'return (i32)width<i32,16>(7) - 16;', 0,
    ),
    "carg_forward": (
        WIDTH + '\n' + 'i64 relay<U, const i64 M>(U x) { return width<U,M>(x); }',
        'return (i32)relay<i32,16>(7) - 16;', 0,
    ),
    "carg_unlinked": (
        WIDTH + '\n' + 'i64 relay<U, const i64 W>(U x) { return width(x); }',
        'return (i32)relay<i32,16>(7) - 16;', "check:cannot infer generic argument for 'width' from the argument types",
    ),
    "conflict": (
        'i64 eq<const i64 N>(&i32[N] a, &i32[N] b) { return N; }',
        'i32 a[3] = {1,2,3}; i32 b[2] = {1,2}; return (i32)eq(&a, &b);', "check:conflicting generic arguments for 'N'",
    ),
    "const_nested": (
        COUNT + '\n' + SAME,
        'i32 a[3] = {1,2,3}; let b = same(a); return (i32)count(&b) - 3;', "check:cannot infer generic argument for 'count' from the argument types",
    ),
    "const_direct": (
        COUNT,
        'i32 a[3] = {1,2,3}; return (i32)count(&a) - 3;', 0,
    ),
    "const_nested_control": (
        COUNT + '\n' + SAME,
        'i32 a[3] = {1,2,3}; i32[3] b = same(a); return (i32)count(&b) - 3;', 0,
    ),
    "const_res": (
        BLOCK,
        'Block<7> x = make(); return x.n - 7;', "check:cannot infer generic argument for 'make' from the argument types",
    ),
    "const_outer": (
        COUNT + '\n' + 'i64 relay<U, const i64 M>(&U[M] x) { return count(x); }',
        'i32 a[3] = {1,2,3}; return (i32)relay(&a) - 3;', 0,
    ),
    "expected": (
        TAG,
        'Tag<i32> v = make(); return v.n - 7;', 'check:type mismatch: expected Tag<i32>, found Tag<T>',
    ),
    "const_res_explicit": (
        BLOCK,
        'Block<7> x = make<7>(); return x.n - 7;', 0,
    ),
    "explicit": (
        TAG,
        'Tag<i32> v = make<i32>(); return v.n - 7;', 0,
    ),
    "forward": (
        SAME + '\n' + 'U relay<U>(U x) { return same(x); }',
        'return relay(7) - 7;', 0,
    ),
    "forward_bound": (
        SAME + '\n' + 'U relay<U{Copy}>(U x) { return same(x); }',
        'return relay(7) - 7;', 0,
    ),
    "lit_first": (
        PICK,
        'i64 w = 1; return (i32)pick(7, w) - 7;', "check:no matching overload for 'pick'",
    ),
    "lit_anchor": (
        PICK,
        'i64 w = 1; return (i32)pick((i64)7, w) - 7;', 0,
    ),
    "nested": (
        TAG + '\n' + 'i32 take(Tag<i32> x) { return x.n; }',
        'return take(make()) - 7;', "check:no matching overload for 'take'",
    ),
    "lit_last": (
        PICK,
        'i64 w = 7; return (i32)pick(w, 1) - 7;', 0,
    ),
    "noop": (
        TAG,
        'let v = make(); return v.n - 7;', 'build:unknown function `make`',
    ),
    "phantom": (
        'i32 constant<T>() { return 7; }',
        'return constant() - 7;', 'build:unknown function `constant`',
    ),
    "res_forward": (
        TAG + '\n' + 'Tag<U> relay<U>() { return make<U>(); }',
        'return relay<i32>().n - 7;', 0,
    ),
    "res_same_name": (
        TAG + '\n' + 'Tag<T> relay<T>() { return make(); }',
        'return relay<i32>().n - 7;', 'build:unknown function `make`',
    ),
    "returning": (
        TAG + '\n' + 'Tag<U> relay<U>() { return make(); }',
        'return relay<i32>().n - 7;', 'check:return type mismatch: expected Tag<U>, found Tag<T>',
    ),
    "sibling": (
        TAG + '\n' + 'i32 take<U>(Tag<U> x, U y) { return x.n; }',
        'i32 a = 1; return take(make(), a) - 7;', "check:no matching overload for 'take'",
    ),
    "type_outer": (
        COUNT + '\n' + 'i64 relay<U>(&U[3] x) { return count(x); }',
        'i32 a[3] = {1,2,3}; return (i32)relay(&a) - 3;', "check:unknown type 'U'",
    ),
    "sibling_explicit": (
        TAG + '\n' + 'i32 take<U>(Tag<U> x, U y) { return x.n; }',
        'i32 a = 1; return take(make<i32>(), a) - 7;', 0,
    ),
    "type_outer_control": (
        COUNT + '\n' + 'i64 relay<U>(&U[3] x) { return 3; }',
        'i32 a[3] = {1,2,3}; return (i32)relay(&a) - 3;', 0,
    ),
    "unused_bad": (
        'i32 broken<T,const i64 N>(T x) { return x.missing(); }',
        'return 0;', 0,
    ),
    "unused_bad_type": (
        'i32 broken<T>(T x) { return x.missing(); }',
        'return 0;', 'check:cannot call method `missing` on type parameter `T`',
    ),
    "choice": (
        ROUTE,
        'u8 a = 1; i32 w = route(a); return w;', "check:ambiguous overload for 'route'",
    ),
    "choice_nest": (
        TAG + '\n' + 'i32 pick(Tag<i32> x) { return 1; }\ni64 pick(Tag<i64> x) { return 2; }',
        'i32 w = pick(make()); return w;', "check:no matching overload for 'pick'",
    ),
    "choice_nested_control": (
        TAG + '\n' + 'i32 pick(Tag<i32> x) { return 1; }\ni64 pick(Tag<i64> x) { return 2; }',
        'i32 w = pick(make<i32>()); return w;', 1,
    ),
    "choice_reverse": (
        'i64 route(i64 x) { return 2; }\ni32 route(i32 x) { return 1; }',
        'u8 a = 1; i32 w = route(a); return w;', "check:ambiguous overload for 'route'",
    ),
    "delayed": (
        TAG + '\n' + 'i32 use(Tag<i32> x) { return x.n; }',
        'let x = make(); return use(x);', "check:no matching overload for 'use'",
    ),
    "delayed_control": (
        TAG + '\n' + 'i32 use(Tag<i32> x) { return x.n; }',
        'let x = make<i32>(); return use(x);', 7,
    ),
    "explicit_byte": (
        BYTES,
        'u8 w = 1; return bytes<u8>(7, w);', 1,
    ),
    "explicit_int": (
        BYTES,
        'u8 w = 1; return bytes<i32>(7, w);', 4,
    ),
    "flow_split": (
        'i64 size<const i64 N>() { return N; }\ni64 test(bool cond) { i64 n = 4; if (cond) { n = 5; } return size<n>(); }',
        'return (i32)test(false);', 'check:generic argument must be known at compile time',
    ),
    "narrow_big_rev": (
        BYTES,
        'u8 w = 1; return bytes(w, 300);', "check:no matching overload for 'bytes'",
    ),
    "flow_equal": (
        'i64 size<const i64 N>() { return N; }\ni64 test(bool cond) { i64 n = 4; if (cond) { n = 2 * 2; } return size<n>(); }',
        'return (i32)test(false);', 4,
    ),
    "narrow_big": (
        BYTES,
        'u8 w = 1; return bytes(300, w);', 4,
    ),
    "pair_literal": (
        BYTES,
        'return bytes(7, 4294967296);', "check:no matching overload for 'bytes'",
    ),
    "narrow_first": (
        BYTES,
        'u8 w = 1; return bytes(w, 7);', 1,
    ),
    "narrow_last": (
        BYTES,
        'u8 w = 1; return bytes(7, w);', 4,
    ),
    "typed_pair": (
        BYTES,
        'i32 x = 1; i64 y = 2; return bytes(x, y);', "check:no matching overload for 'bytes'",
    ),
    "width_expected": (
        OBSERVE,
        'i64 w = width(7); return seen;', 4,
    ),
    "width_explicit": (
        OBSERVE,
        'i64 w = width<i64>(7); return seen;', 8,
    ),
    "width_typed": (
        OBSERVE,
        'i32 a = 7; i64 w = width(a); return seen;', 4,
    ),
    "pair_literal_rev": (
        BYTES,
        'return bytes(4294967296, 7);', 8,
    ),
    "typed_pair_rev": (
        BYTES,
        'i32 x = 1; i64 y = 2; return bytes(y, x);', 8,
    ),
}


def observe(compiler, case, folder):
    declarations, body, expected = CASES[case]
    folder.mkdir()
    source = folder / "probe.ag"
    source.write_text(f"{declarations}\ni32 main() {{ {body} }}\n")
    env = dict(os.environ, XDG_CACHE_HOME=str(folder / "cache"))
    env.pop("SILVER_TYPE_AUDIT", None)

    def run(label, command):
        result = subprocess.run(command, capture_output=True, text=True, timeout=60, env=env)
        log = re.sub(r"\x1b\[[0-9;]*m", "", result.stdout + result.stderr)
        (folder / f"{label}.txt").write_text(f"{command!r}\nexit {result.returncode}\n{log}")
        return result.returncode, log

    def diagnose(label, command):
        code, log = run(label, command)
        if code == 0:
            return "pass"
        return next((line for line in log.splitlines() if line.startswith("error:")), f"exit {code}")

    check = diagnose("check", [compiler, "check", str(source)])
    results = {}
    for mode in ("uncached", "cold", "repeat"):
        output = folder / mode
        args = [compiler, "build", str(source), "-o", str(output)]
        if mode == "uncached":
            args.append("--no-cache")
        build = diagnose(mode, args)
        results[mode] = run(mode + "-run", [str(output)])[0] if build == "pass" else build

    if isinstance(expected, int):
        matches = check == "pass" and all(value == expected for value in results.values())
    else:
        phase, message = expected.split(":", 1)
        matches = (message in check if phase == "check" else check == "pass")
        matches &= all(isinstance(value, str) and message in value for value in results.values())
    print(f"{case}\t{check}\t{results}\t{'match' if matches else 'DIFF'}", flush=True)
    return matches


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("out", type=Path, help="new directory for sources, binaries and logs")
    parser.add_argument("--compiler", default="target/debug/agc")
    parser.add_argument("--case", choices=sorted(CASES), action="append")
    args = parser.parse_args()
    folder = args.out.resolve()
    folder.mkdir()
    version = subprocess.check_output([args.compiler, "--version"], text=True)
    (folder / "version.txt").write_text(version)
    print(version.strip())
    cases = args.case or sorted(CASES)
    results = [observe(args.compiler, name, folder / name) for name in dict.fromkeys(cases)]
    print(f"{sum(results)}/{len(results)} observations match the historical snapshot")
    return int(not all(results))


if __name__ == "__main__":
    raise SystemExit(main())
