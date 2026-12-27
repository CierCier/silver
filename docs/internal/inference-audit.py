"""Reproduce observations at 641a7de1. This snapshot deliberately includes compiler bugs.

The documents here cite 8271c901. This file at df751778 has its expectations.
"""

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
        'Tag<i32> x = same(make()); return x.n - 7;', 'check:cannot infer type parameter `T` of `make`',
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
        'Tag<i32> v = make(); return v.n - 7;', 0,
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
        'return take(make()) - 7;', 'check:cannot infer type parameter `T` of `make`',
    ),
    "lit_last": (
        PICK,
        'i64 w = 7; return (i32)pick(w, 1) - 7;', 0,
    ),
    "noop": (
        TAG,
        'let v = make(); return v.n - 7;', 'check:cannot infer type parameter `T` of `make`',
    ),
    "phantom": (
        'i32 constant<T>() { return 7; }',
        'return constant() - 7;', 'check:cannot infer type parameter `T` of `constant`',
    ),
    "res_forward": (
        TAG + '\n' + 'Tag<U> relay<U>() { return make<U>(); }',
        'return relay<i32>().n - 7;', 0,
    ),
    "res_same_name": (
        TAG + '\n' + 'Tag<T> relay<T>() { return make(); }',
        'return relay<i32>().n - 7;', 0,
    ),
    "returning": (
        TAG + '\n' + 'Tag<U> relay<U>() { return make(); }',
        'return relay<i32>().n - 7;', 0,
    ),
    "sibling": (
        TAG + '\n' + 'i32 take<U>(Tag<U> x, U y) { return x.n; }',
        'i32 a = 1; return take(make(), a) - 7;', 'check:cannot infer type parameter `T` of `make`',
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
        'i32 w = pick(make()); return w;', 'check:cannot infer type parameter `T` of `make`',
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
        'let x = make(); return use(x);', 'check:cannot infer type parameter `T` of `make`',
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


# Opus's counterexamples. A tuple checks the exit status and trimmed program output.
STATIC = """import std.io;
struct Box2<T> { i32 n; }
impl<T> Box2<T> {
    Box2<T> of(T v) { @print("generic"); Box2<T> b = { .n = 1 }; return b; }
    Box2<T> of(i128 v) { @print("i128"); Box2<T> b = { .n = 2 }; return b; }
}"""
SHOW = """import std.io;
i32 show<T>(&T x) { return 1; }
i32 show(&i32 x) { return 2; }"""
OVERLOADED = BYTES + '\ni32 bytes(i128 x, i128 y) { return 99; }'
LENGTH = 'i64 f<const i64 N>(&i32[N] a) { i32 x[N * 2] = {}; i32 y[4] = {}; x = y; return N; }'
REPLY = {
    "grow": (
        """import std.io;
struct Tag<T> { i32 n; T v; }
i64 seen<T>(&T x) { return @size(T); }
void grow<T>(&Tag<T> t, i32 n) {
    @print("[param {}] ", seen(t));
    if (n > 0) {
        Tag<Tag<T>> u = { .n = 1, .v = { .n = 2, .v = t.v } };
        @print("pass {} ", seen(&u));
        grow(&u, n - 1);
    }
}""",
        'Tag<i32> t = { .n = 1, .v = 9 }; grow(&t, 3); return 0;',
        'check:generic recursion keeps needing larger types',
    ),
    "lambda_type": (
        """import std.io;
i32 show(i32 x) { @print("i32 "); return x; }
i64 show(i64 x) { @print("i64 "); return x; }
struct Box2<T> { T v; }
impl<T> Box2<T> {
    Box2<T> run(T seed, T(T) f) { Box2<T> b = { .v = f(seed) }; return b; }
}""",
        """i32 n = 5;
    Box2<i32> a = Box2.run(n, (x) => show(x));
    Box2<i64> b = Box2.run(n, (x) => show(x));
    return 0;""", (0, 'i32 i64'),
    ),
    "some_literals": (
        'import std.optional;',
        'Optional<i64> a = Some(5); Optional<u8> b = Some(5); Optional<f32> c = Some(0.5); return 0;', 0,
    ),
    "some_typed": ('import std.optional;', 'i32 n = 3; Optional<i64> b = Some(n); return 0;', 0),
    "qualified_some": (
        'import std.optional;', 'Optional<i64> b = Optional.Some(5); return 0;',
        'check:type mismatch: expected Optional<i64>, found Optional<i128>',
    ),
    "free_box": (
        'struct Box2<T> { T v; }\nBox2<T> of<T>(T v) { Box2<T> b = { .v = v }; return b; }',
        'i32 n = 3; Box2<i64> b = of(n); return 0;', 'check:type mismatch: expected Box2<i64>, found Box2<i32>',
    ),
    "static_box": (
        """import std.io;
struct Box2<T> { T v; }
impl<T> Box2<T> { Box2<T> of(T v) { Box2<T> b = { .v = v }; return b; } }""",
        """Box2<i64> a = Box2.of(5); Box2<u8> b = Box2.of(5); Box2<i64> c = Box2.of((i32)5);
    @println("{} {} {}", @size(a), @size(b), @size(c)); return 0;""", (0, '8 1 8'),
    ),
    "static_open": (STATIC, 'i64 n = 3; let a = Box2.of(n); return 0;', (0, 'generic')),
    "static_32": (STATIC, 'i64 n = 3; Box2<i32> a = Box2.of(n); return 0;', (0, 'i128')),
    "static_64": (STATIC, 'i64 n = 3; Box2<i64> a = Box2.of(n); return 0;', (0, 'generic')),
    "static_128": (STATIC, 'i64 n = 3; Box2<i128> a = Box2.of(n); return 0;', "check:ambiguous overload for 'of'"),
    "relay_show": (
        SHOW + '\ni32 relay<U>(&U x) { return show(x); }',
        'i32 n = 1; i64 w = 1; @println("{} {}", relay(&w), relay(&n)); return 0;', (0, '1 1'),
    ),
    "direct_show": (SHOW, 'i32 n = 1; @println("{}", show(&n)); return 0;', "check:ambiguous overload for 'show'"),
    "target_left": (OVERLOADED, 'i32 x = 1; i64 y = 2; return bytes(x, y);', 99),
    "target_right": (OVERLOADED, 'i32 x = 1; i64 y = 2; return bytes(y, x);', 8),
    "length_equal": (LENGTH, 'i32 a[2] = {1,2}; return (i32)f(&a) - 2;', 0),
    "length_unequal": (
        LENGTH, 'i32 a[3] = {1,2,3}; return (i32)f(&a) - 3;',
        'check:assignment type mismatch: Array<i32, 6> = Array<i32, 4>',
    ),
    "multiply": (
        'import std.io;\nT mul<T>(T a, T b) { return a * b; }',
        """i64 g = mul(100000, 100000); i64 d = 100000 * 100000; i64 e = mul<i64>(100000, 100000);
    @println("{} {} {}", g, d, e); return 0;""", (0, '1410065408 10000000000 10000000000'),
    ),
}


MUL = """import std.io;
T mul<T>(T a, T b) { return a * b; }
T identity<T>(T a) { return a; }"""
PRODUCT = 'mul(100000, 100000)'
PRINT = ' @println("{}", y); return 0;'
VEC = """import std.mem;
i32 read(&Vec<i64> xs) { return (i32)xs.len; }"""
ROUTES = """i32 route(i32 v) { return 4; }
i32 route(i64 v) { return 8; }"""
CHOOSE = TAG + """
i32 inspect(&Tag<i32> v) { return 4; }
i64 inspect(&Tag<i64> v) { return 8; }"""
COLLECTION = """import std.mem;
i32 f(i32 x) { return 1; }
i32 f(i64 x) { return 2; }
void need(&Vec<i64> xs) {}"""
BODY = {
    "push_32": (COLLECTION, 'i32 n = 1; let v = Vec<i32>.new(); v.push(n); return f(v[0]);', 1),
    "push_64": (COLLECTION, 'i32 n = 1; let v = Vec<i64>.new(); v.push(n); i32 r = f(v[0]); need(&v); return r;', 2),
    "push_open": (COLLECTION, 'i32 n = 1; let v = Vec.new(); v.push(n); i32 r = f(v[0]); need(&v); return r;',
        'check:cannot infer type parameter `T` of `new`'),
    "direct_product": (MUL, 'i64 y = 100000 * 100000;' + PRINT, (0, '10000000000')),
    "nested_product": (MUL, f'i64 y = identity({PRODUCT});' + PRINT, (0, '1410065408')),
    "local_product": (MUL, f'let p = {PRODUCT}; i64 y = p;' + PRINT, (0, '1410065408')),
    "local_chain": (MUL, f'let p = {PRODUCT}; let q = identity(p); i64 y = q;' + PRINT, (0, '1410065408')),
    "local_explicit": (MUL, 'let p = mul<i64>(100000, 100000); i64 y = identity(p);' + PRINT, (0, '10000000000')),
    "shared_rev": (MUL, f'let p = {PRODUCT}; i32 z = p; i64 y = p;' + PRINT, (0, '1410065408')),
    "local_shared": (MUL, f'let p = {PRODUCT}; i64 y = p; i32 z = p;' + PRINT, (0, '1410065408')),
    "local_route": (MUL + '\n' + ROUTES, f'let p = {PRODUCT}; i32 r = route(p); i64 y = p; return r;', 4),
    "local_route_rev": (MUL + '\n' + ROUTES, f'let p = {PRODUCT}; i64 y = p; return route(p);', 4),
    "typed_route": (MUL + '\n' + ROUTES, 'i32 p = 5; i64 y = p; return route(p);', 4),
    "route_result": (CHOOSE, 'let x = make(); i32 y = inspect(&x); return y;', 'check:cannot infer type parameter `T` of `make`'),
    "route_anchor": (CHOOSE + '\nvoid need(&Tag<i64> t) {}', 'let x = make(); i64 y = inspect(&x); need(&x); return (i32)y;', 'check:cannot infer type parameter `T` of `make`'),
    "route_control": (CHOOSE, 'let x = make<i64>(); i64 y = inspect(&x); return (i32)y;', 8),
    "vec_inferred": (VEC, 'let v = Vec.new(); v.push(42); return read(&v);', 'check:cannot infer type parameter `T` of `new`'),
    "vec_push": ('import std.mem;', 'let v = Vec.new(); v.push(42); return (i32)v.len;', 'check:cannot infer type parameter `T` of `new`'),
    "vec_control": (VEC, 'let v = Vec<i64>.new(); v.push(42); return read(&v);', 1),
    "local_clash": (CHOOSE + '\nvoid small(&Tag<i32> x) {}\nvoid big(&Tag<i64> x) {}',
        'let v = make(); small(&v); big(&v); return 0;', 'check:cannot infer type parameter `T` of `make`'),
    "branch_writes": (VEC + '\ni32 test(bool c) { let v = Vec.new(); if (c) { v.push(42); } else { i64 n = 9; v.push(n); } return read(&v); }', 'return test(false);', 'check:cannot infer type parameter `T` of `new`'),
    "inferred_lambda": ('i64 apply(i64(i64) f) { return f(3); }', 'let f = (x) => x + 1; return (i32)apply(f);', "check:cannot infer lambda parameter 'x'"),
    "lambda_control": ('i64 apply(i64(i64) f) { return f(3); }', 'let f = (i64 x) => x + 1; return (i32)apply(f);', 4),
    "later_write": (ROUTES, 'let x = 1; i64 n = 2; x = n; return route(x);', 'check:assignment type mismatch: i32 = i64'),
    "late_narrow": (ROUTES, 'i32 n = 1; let x = n; i64 w = 2; x = w; return route(x);', 'check:assignment type mismatch: i32 = i64'),
    "capture_write": ('', 'let n = 2; let f = () => n; n = 7; return (i32)f();', "check:cannot assign to 'n' because it is borrowed"),
    "exact_limit": (MUL, 'u8 y = 200 + 100;' + PRINT, 'check:constant expression evaluates to 300'),
    "generic_limit": (MUL + '\nT add<T>(T x, T y) { return x + y; }', 'u8 y = add(200, 100);' + PRINT, 'check:type mismatch: expected u8, found i32'),
    "explicit_limit": (MUL + '\nT add<T>(T x, T y) { return x + y; }', 'u8 y = add<u8>(200, 100);' + PRINT, (0, '44')),
    "prefix": (MUL, 'let t = mul(100, 100); i64 y = t;' + PRINT, (0, '10000')),
    "prefix_low": (MUL, 'let t = mul(100, 100); i64 y = t; u8 low = t;' + PRINT,
        'check:implicit conversion from i32 to u8'),
    "prefix_control": (MUL, 'let t = mul<u8>(100, 100); i64 y = t; u8 low = t;' + PRINT, (0, '16')),
    "prefix_rev": (MUL, 'let t = mul(100, 100); u8 low = t; i64 y = t;' + PRINT,
        'check:implicit conversion from i32 to u8'),
    "print_first": (MUL, f'let t = {PRODUCT}; @println("{{}}", t); i64 y = t;' + PRINT,
        (0, '1410065408\n1410065408')),
    "integer_division": ('import std.io;', 'let n = 3; let h = n / 2; f64 y = h;' + PRINT, (0, '1')),
    "cycle_default": (
        'i32 pick(i32 a) { return a; }\ni64 pick(i64 a) { return a; }',
        'let a = 5; let b = pick(a); a = b; return (i32)@size(b);', 4,
    ),
    "branch_a": (MUL + '\nvoid test(bool c) { let t = mul(100, 100); if (c) { i64 x = t; } else { u8 x = t; } }',
        'test(false); return 0;', 'check:implicit conversion from i32 to u8'),
    "branch_b": (MUL + '\nvoid test(bool c) { let t = mul(100, 100); if (c) { u8 x = t; } else { i64 x = t; } }',
        'test(false); return 0;', 'check:implicit conversion from i32 to u8'),
}

ALL_CASES = CASES | REPLY | BODY


def observe(compiler, case, folder):
    declarations, body, expected = ALL_CASES[case]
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
        if build == "pass":
            status, log = run(mode + "-run", [str(output)])
            results[mode] = (status, log.strip()) if isinstance(expected, tuple) else status
        else:
            results[mode] = build

    if isinstance(expected, (int, tuple)):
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
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--reply", action="store_true", help="run the additional cross-review probes")
    group.add_argument("--body", action="store_true", help="run the whole-body context probes")
    group.add_argument("--case", choices=sorted(ALL_CASES), action="append")
    args = parser.parse_args()
    folder = args.out.resolve()
    folder.mkdir()
    version = subprocess.check_output([args.compiler, "--version"], text=True)
    (folder / "version.txt").write_text(version)
    print(version.strip())
    suite = BODY if args.body else REPLY if args.reply else CASES
    cases = args.case or sorted(suite)
    results = [observe(args.compiler, name, folder / name) for name in dict.fromkeys(cases)]
    print(f"{sum(results)}/{len(results)} observations match the historical snapshot")
    return int(not all(results))


if __name__ == "__main__":
    raise SystemExit(main())
