# Inferring types across calls

The adopted design for how a call, a `let` and a declared type decide each
other's types. The maintainer decided it on 2026-12-27.
[#323](https://github.com/CierCier/silver/issues/323) tracks the work.

This is a plan. [The spec](../spec/README.md) says what programs do today, and
each rule moves there in the PR that implements it. The examples use:

```silver
T mul<T>(T a, T b) { return a * b; }
struct Tag<T> { i64 size; }
Tag<T> make<T>() { return { .size = @size(T) }; }
```

## The rules

### 1. A plain number gets its type at once

`let n = 3;` is an `i32`, by `conv.literal`. No later line changes that, so this
keeps working:

```silver
let a = 1;
i64 h = a;
i32 x = a;
```

### 2. Arguments choose the overload

The type that the result is needed as never takes part in the choice. This is
how it works today.

### 3. The declared type decides a generic call

It applies when the result of the chosen function or method is a bare type
parameter `T`. The first of these that gives `T` a type decides:

1. **Written type arguments**, as in `mul<i32>(n, n)`.
2. **Exact places**: `T` in a reference, in another type such as `Vec<T>`, in the
   receiver, or in a callable bound such as `F{T(T)}`.
3. **The declared type**, if every argument for `T` converts to it by
   `conv.implicit`.
4. **The arguments**, as today.

```silver
let n = 100000;
i64 k = mul(n, n); // runs mul<i64>: 10000000000. Today it is 1410065408.
```

The normal conversion rules hold, with nothing added. A number goes to a wider
type and never to a narrower one, so `u8 k = mul(1, 2);` stays an error: `1` is
an `i32`. An `i32` also converts to `f64`, so with `T half<T>(T x)` returning
`x / 2`, `f64 h = half(3);` is 1.5. Today it is 1.

A declared type is that of a variable, field, parameter, assignment target or
`return`. It reaches through parentheses and the arms of `?:`. When it decides
the `T` of a call, it is the declared type of that call's arguments too, so in
`i64 k = add(mul(n, n), 1);` both calls run with `i64`.

**A missing trait is an error.** If `T` does not meet its bounds with the declared
type, the call does not fall back to the arguments. Otherwise an `impl` added
later would change what the call does.

**Operators do not change.** `i64 c = n * n;` multiplies two `i32`s, by
`conv.operands`. Widening its operands would change code that wraps on purpose,
such as a hash.

**Nothing reaches back over a line.** `let t = mul(n, n);` is an `i32`, and
`i64 h = t;` widens it.

### 4. A type that nothing decides is an error

A value can wait for its type until a use gives one:

```silver
let x = make();
need(&x);       // takes a &Tag<i64>, so x is a Tag<i64>
```

A use that has to know the type first is an error. With `inspect` for both
`&Tag<i32>` and `&Tag<i64>`:

```silver
let x = make();
inspect(&x);    // error: names the need(&x) below as the line that shows the type
need(&x);
```

`agc check` never accepts code that has a type it could not work out.

## What breaks

Only rule 3 changes working code, and it can do so without an overflow. With
`T mask<T>(T x)` returning `x | (T)256` and `u8 n = 1;`, `u16 a = mask(n);` goes
from 1 to 257. A trait method can also differ between the two types.

`C2` therefore asks for one release that rejects each call whose `T` would
change. The error offers both meanings:

| Wanted | Function | Method |
| --- | --- | --- |
| The new result | `mul<i64>(n, n)` | `s.square((i64)n)` |
| The old result | `mul<i32>(n, n)` | `i32 t = s.square(n);` |

A build of `cae085ca` that reported such calls between number types was run with
`agc check` over all 695 `.ag` files in `std`, `tests` and `examples`. It found
none.

## The order of work

1. **Method calls keep their type arguments**
   ([#322](https://github.com/CierCier/silver/issues/322)), as function calls do.
2. **Unknown is not an error type.** `check` separates "has an error" from "not
   known yet" and rejects the second at the end of a body
   ([#125](https://github.com/CierCier/silver/issues/125)). Today this passes
   `check` and fails in `build`: `i32 f<T>(T x) { let y = x(); return y; }`. In the
   same step a parameter type reaches the call inside: `take(make())`.
3. **Rule 3, rejecting.** `complete_bindings` in
   `semantic/typeck/overload.rs` compares the binding that the arguments give with
   the one that the declared type would, also when nothing is open.
4. **Rule 4.** Start with a prototype. A failed attempt at an overload must leave
   nothing behind, and `probing_at` restores only one of the tables that a check
   writes. Solving a body on the side and publishing it once is the first thing
   to try.
5. **Rule 3, new meaning**, one release after step 3.

## Not decided

- What `let v = Vec.new(); v.push(1);` makes `v`, and whether both arms of an `if`
  can decide a type together. Settle these with the prototype.
- Whether `i64 k = mul(n, w);` with an `i64 w` should work. Today no overload
  matches, since the arguments disagree about `T`.

## What was turned down

| Idea | Why not |
| --- | --- |
| A number stays open until a later line uses it | `let a = 1; i64 h = a; i32 x = a;` stops working, and an edit further down changes an earlier result |
| Only the result converts | `mul(n, n)` overflows although the declared type has room for it |
| A later line decides an overloaded call | It stops working when an `if` or a loop comes in between |
