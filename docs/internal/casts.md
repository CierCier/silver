# Casts as calls

The adopted design. The maintainer decided on 2026-12-27 that a cast is written
`T(value)`, that one that can fail gives a `Result`, that casts are not traits, and that
errors stay values: there is no `try` and no operator that returns from the function, and
ignoring a `Result` is an error.

This is a plan. [The spec](../spec/README.md) says what programs do today, and each rule
moves there in the PR that implements it.

## The rules

### 1. `T(value)` casts

```silver
i64 wide = i64(n);
f64 ratio = f64(done) / f64(total);
String text = String(42);
```

`(T)value` was removed. The compiler still recognizes it and names the new form
(`C4`).

A function cannot have the name of a type, which is already an error. A local can:
with `struct Node`, `i32 Node = 3;` is valid, and `Node(x)` then calls the local. Making
that an error has to wait until a file sees only the types that it imports, because a
name in a program, such as `enum low`, reaches the parameters of `std` today.

### 2. The two types decide whether it can fail

| Cast | Result |
| --- | --- |
| To a type that holds every value, such as `i32` to `i64`, `u8` to `i32`, `bool` to `i32`, a unit enum to an integer that holds its tags | `T` |
| Integer to float, or to a narrower float: the nearest value | `T` |
| Number or `bool` to `String` | `T` |
| A literal that fits: `u8(200)`. One that does not is an error | `T` |
| To a type that cannot hold every value: `i64` to `u8`, `i32` to `u32` | `Result<T, CastError>` |
| Float to integer. Rounds toward zero. NaN and a value out of range fail | `Result<T, CastError>` |
| Integer to an enum or to `char` | `Result<T, CastError>` |
| Text to a number: `i64("12")` | `Result<T, CastError>` |

The value never decides it: `u8(n)` is a `Result` even if `n` is always small.
This settles `Q6`.

The type of the operand is worked out first, and then the cast is classified. In
`let n = 200; let r = u8(n); i64 k = n;`, `n` is an `i64`, so `r` is a `Result`. That
`r` is needed as a `Result` never decides anything about `n`. A cast is not a use that
gives a plain number its type, except for a literal written inside it: `u8(200)`.

A cast that always gave a `Result` would need a `Result` handled in `i64(n)`, where nothing
can go wrong.

### 3. Changing a number on purpose has a name that says how

`(u8)hash` cut bits off, and `(u32)n` turned -1 into 4294967295. Both became a call
that never fails:

| Call | Meaning | Places |
| --- | --- | --- |
| `u8.low_bits(hash)` | Keeps the lowest 8 bits. The source has to be wider | 662 |
| `u32.same_bits(n)` | The same 32 bits, read as a `u32`. The source has to be as wide | 138 |

```silver
out[17] = u8.low_bits(h4 >> 16);
i64 at = i64(u32.same_bits(high)) << 32;
```

Using the wrong one of the two is an error that names the other.

### 4. A failure is a value

A cast that fails gives an `Err` like any other `Result`. Nothing hides a `return`: the
code that wants to pass an error up says so. Everything needed exists today:

```silver
i64 port = i64(text) ? 8080;                      // a fallback

if let Ok(n) = i64(text) { listen(n); }           // only if it worked

match i64(text) {                                 // both ways
    Ok(n): { listen(n); }
    Err(e): { return Err(e); }
}
```

**Ignoring a `Result` is an error**, for every call and not only for casts. A statement
whose value is a `Result` gives no diagnostic today:

```silver
save(file);          // error: this can fail, and nothing looks at it
let _ = save(file);  // fine: ignored on purpose
```

It also holds for `wait task;` and for the arm of a `match` whose value nothing uses.
At least 89 places in 25 of the 695 files do this, 37 of them in `std`. Each needs a
look, not a script: some close a file after an error, but the HTTP server also ignores
writes that fail.

### 5. A type defines its own casts in its `impl`

The `cast` block stays, without a trait. One that can fail says so:

```silver
impl Port {
    cast i64(Port self) { return self.number; }
    cast Result<Port, PortError>(i64 number) { ... }
}
```

`i64(port)` and `Port(8080)` call them, and the second gives a
`Result<Port, PortError>`. They do not run on their own, as numbers do not. This is
`conv.user` in the spec. `std.convert` with its `TryFrom` trait was removed: only one
test used it.

### 6. In a generic body

A body has to mean the same for every `T`, so what the type parameter could be decides:

- Between pointers, as in `Ptr<T>(malloc(size))`: `Ptr<T>`. These are 118 of the 131 casts
  with a type parameter.
- A literal, as in `T(0)`: `T`. Each instance checks that it fits.
- A value to or from a bare `T`: an error in the body, unless both types are the same or a
  `cast` block defines it for every `T`. `T(value)` of a `T` is the value itself, also for a
  type that defines a cast to itself.

### 7. Pointers: `Ptr<T>` and `null`

`Ptr<T>` is another name for `T*`, as `Array<T, N>` is for `T[N]`. They are one type, and
both can be written anywhere. `Ptr<const T>` is `const T*`.

A pointer cast uses that name:

```silver
Ptr<Node> node = Ptr<Node>(malloc(@size(Node)));
i64 address = i64(node);
```

`Node*(p)` is not a cast. It would read as a multiplication, and is one if `Node` is a
number. A pointer cast never fails: it says nothing about what is at the address. What is
unsafe about it stays as `safe.ops` has it.

`null` is a new literal for the null pointer. It takes its type from its use, like a
number, and `let p = null;` alone is an error. It fits a raw pointer, a function pointer
and a `str`, and never a reference.

```silver
if (v.data == null) { return; }
```

## Text

`str` owns nothing, so `str(n)` has no place for its digits. `String(n)` does, and is the
way to turn a number into text.

The borrow checker does not follow a `str` yet
([#329](https://github.com/CierCier/silver/issues/329)), so a function can return one
whose text is freed. Once that is fixed, `str(n)` can mean a view of a `String` that
lives until the end of the enclosing block, and returning it is an error that names
`String(n)`. Until then `str(n)` is that error.

## How the code moved

A compiler that recorded the types of each cast counted 7616 of them, and a script used
the record to rewrite 6743 of the lines that hold them:

| Kind | Became |
| --- | --- |
| Of a number literal, `(u8)0` | Nothing where its use gives the type, `u8(0)` elsewhere |
| Null, `(T*)0` and `(str)0` | `null` |
| To the same type | Nothing |
| Other pointers and `str` | `Ptr<T>(p)`, `str(p)` |
| To a wider type, from an enum or a `bool`, to a float | `T(x)` |
| To a type that may not hold the value | `T.low_bits(x)` or `T.same_bits(x)`, which do what the old cast did |

About 220 were rewritten by hand: floats to integers, function types, and code that only
builds with special flags. The LLVM IR of every function of `std`, the tests and the
examples was compared before and after. Which of the `low_bits` and `same_bits` should
check the value instead is a review of its own.

## What is left

- A review of which `low_bits` and `same_bits` should check the value instead.
- `str(n)` as a view of a `String`, after
  [#329](https://github.com/CierCier/silver/issues/329).
- An error for a local that has the name of a type (rule 1).
