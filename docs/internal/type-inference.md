# Inferring types

The adopted design for how the parts of a function decide each other's types. The
maintainer decided it on 2026-12-27, and chose to follow Haskell: numbers do not
convert on their own, and a use decides what a plain number is.
[#323](https://github.com/CierCier/silver/issues/323) tracks the work.

This is a plan. [The spec](../spec/README.md) says what programs do today, and
each rule moves there in the PR that implements it. The examples use:

```silver
T mul<T>(T a, T b) { return a * b; }
struct Tag<T> { i64 size; }
Tag<T> make<T>() { return { .size = @size(T) }; }
```

## The rules

### 1. A number never converts on its own

Not to a wider type either. This replaces `conv.implicit` and `conv.operands`.

```silver
i32 n = 100000;
i64 h = n;         // error: write the cast
i64 c = n * n;     // error: n is an i32. Today it is 1410065408.
i64 k = mul(n, n); // error, for the same reason
```

An index and a shift count can still have any integer type. Nothing takes over
their value.

### 2. A plain number takes the type of its use

`conv.literal` says this already for a literal next to its use. It now holds
through calls and names as well:

```silver
i64 k = mul(100000, 100000); // both are i64: 10000000000
let n = 100000;
i64 m = mul(n, n);           // n is an i64
```

If no use decides, it is an `i32`, or the first of `i64` and `i128` that holds
it, and an `f64` if it has a decimal point.

### 3. A variable has one type

All its uses in the function have to agree, wherever they stand:

```silver
let a = 1;
i64 h = a;
i32 x = a; // error: a is an i64, because of the line above
```

A type argument is decided the same way. The written type arguments, the arguments
and the declared type of the result all have to agree, and none outranks another.

### 4. Arguments choose the overload

The type that the result is needed as takes no part, and no later line does
either. With `inspect` for both `&Tag<i32>` and `&Tag<i64>`:

```silver
let x = make();
inspect(&x);    // error: names the need(&x) below as the line that shows the type
need(&x);       // without the inspect, this decides that x is a Tag<i64>
```

A plain number that has no type yet gets the one that rule 2 falls back to at such a
call: `i32` for `3`, `i64` for `5000000000`, `f64` for `4.5`.

### 5. A type that nothing decides is an error

`agc check` never accepts code that has a type it could not work out.

## Why no conversions

Most of the hard cases came from them. If an `i32` can become an `i64` anywhere,
a mismatch can mean two things: convert here, or compute in the wider type. Each
earlier draft needed a rule for which one, with exceptions. Without conversions a
mismatch is an error, the types follow from equations, and their order does not
matter.

The same programs in other languages, with an `i32 n` that holds 100000:

| | `i64 k = mul(n, n)` | `i64 k = n * n` |
| --- | --- | --- |
| Silver today, C++, C#, D | 1410065408 | 1410065408 |
| Scala 2.13 and 3 | 10000000000 | 1410065408 |
| Haskell, Rust, Swift, Go, Kotlin, Lean, Bend | Error | Error |

Kotlin and Bend ran close equivalents.

## What breaks

A build that reports each conversion between number types was run with `agc check`
over the 695 `.ag` files in `std`, `tests` and `examples`. At least 226 places in 45
files need a cast, 27 of them in `std`. The build can miss some, such as conversions
inside an initializer list.

No program changes its result without an error first (`C2`), as long as rules 1
and 2 ship in that order. A use can only give a plain number another type if the
number converts to that type today, and the first release rejects that.

## The order of work

1. **Method calls keep their type arguments**
   ([#322](https://github.com/CierCier/silver/issues/322)), as function calls do.
2. **Unknown is not an error type.** `check` separates "has an error" from "not
   known yet" and rejects the second at the end of a body
   ([#125](https://github.com/CierCier/silver/issues/125)). Today this passes
   `check` and fails in `build`: `i32 f<T>(T x) { let y = x(); return y; }`.
3. **Rule 1**, after the new cast syntax, so that the casts are written once.
4. **Rules 2 to 5**, one release later. Start with a prototype that solves a body on
   the side and publishes the result once. A failed attempt at an overload must
   leave nothing behind, and `probing_at` restores only one of the tables that a
   check writes.
