# Types and conversions

## Types

**`type.static`** Every expression has one type, known when the program is
compiled. The compiler never guesses: if it cannot work a type out, that is an
error at the expression.

**`type.scalar`** The scalar types are:

| Types | Values |
| --- | --- |
| `i8` `i16` `i32` `i64` `i128` | Two's complement signed integers |
| `u8` `u16` `u32` `u64` `u128` | Unsigned integers |
| `f32` `f64` | IEEE 754 single and double precision |
| `f80` | x87 extended precision, on x86_64 only |
| `bool` | `true` and `false` |
| `char` | A Unicode scalar value, stored in 32 bits |

Every numeric type `T` (`i8`..`i128`, `u8`..`u128`, `f32`, `f64`, `f80`) exposes
its lowest and highest finite values as `T.min` and `T.max`. In generic code, a
type parameter bounded by `Numeric`, `Integer` or `SignedInteger` has them too.
They are properties of the type, not of a value.

```silver prints="-128 127 0 255"
@println("{} {} {} {}", i8.min, i8.max, u8.min, u8.max);
```

Tests: `numeric_bounds_*`

**`type.void`** `void` is the result type of a function that returns nothing.
No variable, field or parameter has type `void`. `void*` is a pointer to
anything.

**`type.str`** `str` is a pointer to UTF-8 bytes that end in a zero byte. It
does not own them, and a program must not write to them. Two `str` values are
equal when their bytes are.

**`type.array`** `T[N]` is `N` values of type `T` stored in place, and
`Array<T, N>` is another name for it. In `T[H][W]` the first dimension is the
outer one. A variable can put the dimension after its name: `i32 a[3];`.

**`type.tuple`** `[A, B]` is a tuple. `t[0]` reads an element, and the index must
be a constant.

**`type.slice`** `[T]` is the same type as `Slice<T>` from `std.slice`: a pointer
and a length that view elements stored elsewhere. A view of a string's bytes is a
`[u8]`; `&str` as a declared type is an error that names it.

```silver error="is not a type: write"
u8 first(&str text) { return text[0]; }
i32 main() { return 0; }
```

Tests: `retired_str_view`

**`type.reference`** `&T` is a shared reference and `&mut T` a mutable one. Both
always refer to a live value ([`borrow.live`](ownership.md)). A reference to a
reference cannot be written, but a generic type or function can have one where its type
argument is a reference: `v.get_ref(0)` on a `Vec<&i64> v` refers to the element, so
`**v.get_ref(0)` reads the number.

A raw pointer does not become a reference on its own, because it can be null or
point to a value that is gone. Storing, returning, casting or passing one as a
reference is a type mismatch. `&*p` borrows what `p` points to, which is an unsafe
operation (`safe.ops`). The receiver of a method call is the exception: `p.get()`
calls a method that takes `&self`.

```silver error="type mismatch: expected the reference &i64, found the raw pointer i64*"
i64 read(&i64 value) { return *value; }
i32 main() {
    i64 n = 1;
    i64* p = &n;
    return i32.low_bits(read(p));
}
```

```silver prints="9"
import std.mem.vec;
i64 n = 9;
Vec<&i64> v;
v.push(&n);
@println("{}", **v.get_ref(0));
```

Tests: `reference_to_reference_ok`, `raw_pointer_*`

**`type.pointer`** `T*` is a raw pointer, and `Ptr<T>` is another name for the
same type (`Ptr<const T>` is `const T*`, and `Ptr<volatile T>` is `volatile T*`).
A raw pointer may be null, the compiler does not check what it points to, and it
owns nothing. `const T*` is a pointer that cannot be used to write. The `const`
applies to the value pointed to, so the pointer variable can still change. A
`T*` converts on its own to a `const T*`. A held reference (`&T` or `&mut T`)
does not become a raw pointer on its own; use `Ptr<T>(r)` to convert it, while
`T* p = &x` still takes the address of `x`.

```silver error="type mismatch: expected the raw pointer i64*, found the reference &i64"
void sink(i64* p) {}
i32 main() {
    i64 n = 1;
    &i64 r = &n;
    sink(r);
    return 0;
}
```

Tests: `reference_as_pointer*`

**`type.null`** `null` is the null-pointer literal. It takes its type from its
context and fits a raw pointer, a function pointer, or a `str`, and never a
reference. Without a type context (such as `let p = null;` or `null == null`), it
is an error.

```silver prints="true true true"
Ptr<i32> p = null;
str s = null;
i32 cb(i32) = null;
@println("{} {} {}", p == null, s == null, cb == null);
```

```silver error="cannot infer type for"
let p = null;
```

```silver error="references are never null"
&i32 r = null;
```

Tests: `ptr_*`, `null_*`

**`type.function`** `R(A, B)` is a pointer to a function that takes an `A` and a
`B` and returns an `R`. A variable with a value is declared as `R name(A, B) = value;`
(`decl.callable`).

```silver prints="3 seven 2 5"
[i32, str] pair = [3, "seven"];
i32 grid[2][4];
grid[1][3] = 5;
i32 next(i32) = (x) => x + 1;
@println("{} {} {} {}", pair[0], pair[1], next(1), grid[1][3]);
```

**`type.alias`** `type Name = T;` gives a type a second name. The two are the same
type and convert freely.

**`type.layout`** A struct stores its fields in the order they are declared,
each aligned as the C compiler for the target aligns it. `#[packed]` removes the
padding. `#[align(n)]` raises the alignment to `n`, a power of two up to 2^29, and
rounds the size up to a multiple of it. An `n` below the alignment that the fields
need changes nothing. The layout of an enum, and of a type that holds a reference or
a function value, is unspecified.

```silver prints="12 4"
struct Header { u8 kind; i32 size; u8 flags; }
i32 main() {
    @println("{} {}", @size(Header), @align(Header));
    return 0;
}
```

```silver prints="16 16"
#[align(16)]
struct Aligned { u8 a; i32 b; }
i32 main() {
    @println("{} {}", @size(Aligned), @align(Aligned));
    return 0;
}
```

**`type.packed-align`** `#[packed]` and `#[align(n)]` are not compatible: a
struct cannot carry both, and a `#[packed]` struct cannot hold a struct marked
`#[align(n)]` in place (only a pointer to one).

```silver error="packed and align cannot be combined"
#[packed]
#[align(16)]
struct Both { u8 a; }
i32 main() { return 0; }
```

```silver error="packed struct 'Bad' cannot hold Aligned"
#[align(16)]
struct Aligned { u8 a; }
#[packed]
struct Bad { u8 tag; Aligned value; }
i32 main() { return 0; }
```

Tests: `struct_align_*`

**`type.size`** `@size(x)` and `@align(x)` give the size and alignment in bytes of a
type, or of the type of a value. The value is not evaluated. The result is an
`i64`, or the 64-bit or wider integer type that the context expects.

```silver prints="20 4 8 0"
i32 calls = 0;
i64 bump() { calls += 1; return 0; }
i32 main() {
    i32 cells[5];
    i64 result_size = @size(bump());
    @println("{} {} {} {}", @size(cells), @align(cells), result_size, calls);
    return 0;
}
```

Tests: `size_align_*`

**`type.recursive`** A type cannot contain itself by value, directly or through
other types. Use a pointer or an owning container.

```silver error="contains itself by value"
struct Node { Node next; }
i32 main() { return 0; }
```

## Conversions

**`conv.literal`** An integer literal takes the type its context expects. The
value must fit that type. With no expected type it is `i32`, or the first of
`i64` and `i128` that holds it. A value that none of them holds needs a `u128` or an
exact floating-point type from its context. A floating-point literal takes the expected
floating-point type, and is `f64` without one. It never becomes an integer.

**`conv.literal-expr`** An expression made only of literals, such as `1 << 4`, is
computed exactly and then follows `conv.literal` as a whole. Each value that a
`?:` inside it can select must fit.

```silver error="does not fit in type u8"
u8 sum = 200 + 100;
```

**`conv.implicit`** A number converts on its own only when the new type can hold
every value of the old one:

| From | To |
| --- | --- |
| An integer | A wider integer of the same signedness |
| An unsigned integer | A wider signed integer |
| An integer | A floating-point type that holds all its values, such as `i32` to `f64` |
| `f32` | `f64`, `f80` |
| `f64` | `f80` |
| `u8` | `char` |
| `char` | `u32`, `i64` and wider integers |

Nothing converts on its own to or from `bool` or an enum, and a type's own `cast` blocks
run only where they are called (`conv.user`). A tuple converts when
each of its elements does.

```silver error="implicit conversion from i64 to i32 is not allowed"
i64 wide = 1;
i32 narrow = wide;
```

A `&T` borrows a value as it is, so a number passed, stored or returned as one must
already be a `T`. A literal passed to a `&T` parameter takes that type.

```silver error="&i64 borrows a value of type i64, and this one has type i32"
i64 read(&i64 value) { return *value; }
i32 main() {
    i32 n = 5;
    return i32.low_bits(read(5) + read(n));
}
```

Tests: `reference_argument_*`, `cast_not_implicit`, `cast_u16_to_char`, `cast_literal_*`, `literal_above_i128*`, `cast_ternary_*`, `cast_tuple_elements_ok`

**`conv.str`** Because `str` is a byte pointer internally, it converts on its
own to and from byte pointers (`u8*`, `const u8*`, `i8*`, `const i8*`). Writing
through a pointer obtained from a `str` remains forbidden (`type.str`).

```silver prints="65"
str s = "A";
u8* p = s;
@println("{}", p[0]);
```

**`conv.operands`** When an operator has operands of two number types, both
convert to the type that holds all values of both. If neither type does, it is
an error. A shift is the exception: it always has the type of its left operand.

```silver error="mixed numeric operands"
i64 count = 3;
f64 scale = 0.5;
f64 total = count * scale;
```

Tests: `cast_mixed_*`

**`conv.cast`** A cast is a call of the type: `T(value)` for a value (`conv.call`)
and `Ptr<T>(value)` for a pointer. A pointer cast takes a pointer, a reference, a
function, a `str` or an integer, never fails and gives the same address. It is mostly
unsafe, see `safe.ops`. `Node*(value)` is not a cast: `*` is multiplication.

```silver prints="7"
i32 value = 7;
Ptr<void> raw = Ptr<void>(&value);
Ptr<i32> back = Ptr<i32>(raw);
@println("{}", *back);
```

```silver error="to keep its bits"
i64 wide = 7;
i32 narrow = (i32)wide;
```

Tests: `retired_cast`, `ptr_cast_*`, `ptr_type_and_cast_ok`

**`conv.call`** In `T(value)`, first determine the operand's type without using
the result context. An integer literal written directly in the call, including
a negative literal, takes the requested numeric type under `conv.literal`. So does
a character literal whose code fits an integer type: `u8('-')`.
A float literal can take a float type. A literal outside the range of
its contextual type is a compile-time error. Otherwise the source and destination types determine
the result, even for a variable whose value is known.

| Conversion | Result |
| --- | --- |
| Same type, integer to integer that holds the source range, or `bool` to integer | `T` |
| Integer or float to float | `T`, rounded to the nearest value |
| Other integer to integer | `Result<T, CastError>`, checked against the destination range |
| Float to integer | `Result<T, CastError>`, truncated toward zero. NaN, infinity and a truncated value outside the range fail |
| Integer to `char` or a unit enum | `Result<T, CastError>`, requiring a Unicode scalar value or a declared tag |
| Unit enum to integer | The tag as `T` if all tags fit, otherwise `Result<T, CastError>` |
| Raw pointer or function to `i64` or `u64` | The address as `T`, also where a pointer has 32 bits |
| `u8*` or `i8*` to `str` | The same address as `str` |
| Raw pointer, function, `i64` or `u64` to a function type, which needs an alias (`type.alias`) | The same address as `T`. Unsafe, see `safe.ops` |

A function that takes or returns a reference has no single address, so these casts
reject it.

```silver prints="6"
type Twice = i64(i64);
i64 twice(i64 x) { return x * 2; }
i32 main() {
    i64 address = i64(twice);
    Twice again = Twice(address);
    @println("{}", again(3));
    return 0;
}
```

A failed range or domain check gives `Err(CastError.OutOfRange)`.

```silver prints="200 7"
u8 byte = u8(200);
i64 count = 300;
@println("{} {}", i64(byte), u8(count) ? 7);
```

Tests: `numeric_cast_ok`, `numeric_cast_widths_ok`, `numeric_cast_float_ok`,
`numeric_cast_literal`, `numeric_cast_negative`, `numeric_cast_float_literal`,
`numeric_cast_arity`, `numeric_cast_const_ok`, `numeric_cast_checked`, `numeric_cast_ignored`,
`numeric_cast_bool`, `numeric_cast_payload`, `numeric_cast_address_ok`,
`numeric_cast_address_width`, `numeric_cast_function_reference`,
`numeric_cast_targets_ok`

**`conv.bits`** For integer types, `T.low_bits(x)` keeps the low bits of a
wider integer. `T.same_bits(x)` reads an equal-width integer as `T`. Both
give `T`. Other widths and non-integer operands are errors.

Tests: `numeric_cast_ok`, `numeric_cast_low`, `numeric_cast_same`, `numeric_cast_bits_*`

**`conv.text`** Decimal text in a `str` or `String` converts to a number through
`Result<T, CastError>`. Malformed input, including leading or trailing
whitespace, gives `CastError.InvalidText`. Floating-point conversions round
directly to the nearest value of the destination type, breaking ties toward
an even significand. A result that rounds to zero retains its sign.
Overflow gives `CastError.OutOfRange`.
`String(n)` formats a number or boolean into an owned string. `str(n)` is
an error because a borrowed string cannot own the formatted text.

Tests: `numeric_cast_text_ok`, `numeric_cast_str`

**`conv.generic`** For a type parameter `T`, `T(0)` has type `T`. Each
instance checks the literal against its destination. A nonliteral conversion
to or from a bare type parameter requires identical types, and gives the value
itself, or a `cast` block that defines it for every type argument.

Tests: `numeric_cast_generic_*`, `numeric_cast_const_ok`, `numeric_cast_import_ok`, `numeric_cast_ok`

**`conv.user`** A `cast` block in an `impl` defines what a call of a type does. It
converts from or to the type of its `impl`: `cast Target(Self self)` or
`cast Self(Source value)`. It never runs on its own, only where the name of the
target is called, as in `i64(port)`, `Label(port)` and `Tagged<u64>(port)`. A
function with the name comes first. A cast to a tuple, an array or a function type
needs an alias, as in `type Wide = [i64, i64];` and `Wide(step)`.

A block that gives a `Result<T, E>` can fail. `T(value)` runs it as well, and has
that type.

```silver prints="80 out of range"
enum PortError { Range "display:out of range"; }
struct Port { i64 number; }
impl Port {
    cast i64(Port self) { return self.number; }
    cast Result<Port, PortError>(i64 number) {
        if (number < 0 || number > 65535) { return Err(PortError.Range); }
        return Ok({ .number = number });
    }
}
i32 main() {
    Port port = Port(80).unwrap();
    @println("{} {}", i64(port), Port(70000).unwrap_err());
    return 0;
}
```

```silver error="type mismatch: expected i32, found Meters"
struct Meters { i32 value; }
impl Meters { cast i32(Meters self) { return self.value; } }
i32 main() {
    Meters m = { .value = 3 };
    i32 direct = m;
    return 0;
}
```

The operand's type has to be the one that the block takes. A number written as a
literal takes that type if only one kind of number has a cast to the target
(`conv.literal`). The operand of a cast to `Self` is a number, a `bool`, a `char`, a `str` or
a type with a name, and its type names every type parameter of the `impl`.

Two blocks cannot convert the same type to the same target, also if one of them can
fail or if they name their type parameters differently.

Tests: `numeric_cast_user_ok`, `cast_fallible_ok`, `cast_not_implicit`, `cast_twice`

A generic type can have two casts that get one target for its type arguments, such
as `cast T` and `cast i64` where `T` is `i64`. Using either is an error then.

Tests: `cast_ambiguous_instance`

**`conv.user-self`** A `cast` block of a type to itself runs only where `T(value)` is
written with the name of the type, and never in a generic body (`conv.generic`).

**`conv.user-operand`** A `cast` block borrows its operand, which it takes by value.
The owner keeps the value, so the block cannot move out of it, or change it if it
has to be moved. What the cast gives can view the operand, and counts as a borrow of
it then. An operand that nothing owns lives until the end of the enclosing block. Through a reference, the cast converts the value that it refers to. A raw
pointer converts as an address (`conv.cast`).

```silver prints="7 7"
struct Handle { i32 id; }
impl Drop for Handle { void drop(*self) { } }
impl Handle { cast i32(Handle self) { return self.id; } }
i32 main() {
    Handle handle = { .id = 7 };
    i32 id = i32(handle);
    @println("{} {}", id, handle.id);
    return 0;
}
```

Tests: `cast_stored_ok`, `cast_moves_operand`, `cast_writes_operand`,
`cast_operand_by_reference`, `cast_borrows_operand`

**`conv.condition`** A condition is a `bool`. Numbers and pointers do not convert.
