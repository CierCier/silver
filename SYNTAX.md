# Silver Syntax Guide

This guide shows Silver syntax by example, as the compiler and standard library
implement it. The rules of the language are in the [language
specification](docs/spec/README.md). Where the two differ, the specification is
right and this guide has a mistake. The notes below identify known limits, and
the evidence index links the compiler source, standard-library modules, and
representative fixtures.

---

## Table of Contents

1. [Lexical Structure & Tokens](#1-lexical-structure--tokens)
2. [Type System & Type Expressions](#2-type-system--type-expressions)
3. [Top-Level Declarations (Items)](#3-top-level-declarations-items)
4. [Statements & Block Scopes](#4-statements--block-scopes)
5. [Expression Grammar & Taxonomy](#5-expression-grammar--taxonomy)
6. [Operator Precedence & Associativity](#6-operator-precedence--associativity)
7. [Operator Overloading & Custom Protocols](#7-operator-overloading--custom-protocols)
8. [Memory Management & Ownership Model](#8-memory-management--ownership-model)
9. [Concurrency & Threading](#9-concurrency--threading)
10. [Standard Library & Patterns](#10-standard-library--patterns)

### Evidence by area

These links are representative evidence. Parser acceptance does not by itself
prove type checking, code generation, or runtime behavior.

| Area | Implementation | Stdlib examples |
|---|---|---|
| Tokens and literals | [lexer](bootstrap/stage0/agc/src/lexer.rs) | [byte formatting](tests/format_bytes_test.ag) |
| Types, expressions, and patterns | [parser](bootstrap/stage0/agc/src/parser/mod.rs), [type checker](bootstrap/stage0/agc/src/semantic/typeck.rs) | [slices](tests/slice_syntax_test.ag) |
| Declarations and imports | [import loader](bootstrap/stage0/agc/src/parser/import_hook.rs) | [stdlib re-exports](tests/std_shim_test.ag) |
| Functions, callbacks, and generics | [monomorphization](bootstrap/stage0/agc/src/semantic/monomorph.rs) | [Result callbacks](tests/result_combinators_test.ag), [checked conversions](tests/checked_conversion_test.ag) |
| Traits, operators, and casts | [operator traits](std/ops.ag), [operator codegen](bootstrap/stage0/agc/src/codegen/llvm_ir/operators.rs) | [comparison](tests/compare_trait_test.ag), [sequences](tests/sequence_traits_test.ag) |
| Control flow, matching, and defers | [statement codegen](bootstrap/stage0/agc/src/codegen/llvm_ir/stmt.rs) | [iterators](tests/iterator_ergonomics_test.ag), [guards](tests/guard_test.ag) |
| Macros, attributes, cfg, and static values | [cfg](bootstrap/stage0/agc/src/cfg.rs), [macro expansion](bootstrap/stage0/agc/src/semantic/macro_expand.rs) | [JSON serialization](tests/json_test.ag), [formatting](tests/fmt_test.ag) |
| Ownership and borrowing | [borrow checker](bootstrap/stage0/agc/src/semantic/borrow_check/mod.rs), [move checker](bootstrap/stage0/agc/src/semantic/move_check.rs) | [container cleanup](tests/collection_drop_glue_test.ag), [Box](tests/box_test.ag), [owner transfers](tests/memory_stress.ag) |
| Threads and channels | [Send check](bootstrap/stage0/agc/src/semantic/send_check.rs), [borrowed launch](bootstrap/stage0/agc/src/semantic/scoped_launch.rs), [`shared` and `lock`](bootstrap/stage0/agc/src/sync_sugar.rs), [channels](std/channel.ag), [Arc](std/mem/arc.ag) | [borrowed launch](tests/scoped_launch_test.ag), [`shared` and `lock`](tests/shared_lock_test.ag), [channels](tests/channel_test.ag), [bounded channels](tests/channel_bounded_test.ag), [Arc](tests/arc_test.ag) |
| Compute kernels | [kernel lowering](bootstrap/stage0/agc/src/semantic/kernels.rs), [NVPTX codegen](bootstrap/stage0/agc/src/codegen/llvm_ir/nvptx.rs), [device math](bootstrap/stage0/agc/src/codegen/llvm_ir/nvptx_math.rs) | [std.kernel](std/kernel.ag), [CUDA backend](std/kernel/cuda.ag), [kernel guide](docs/kernels.md) |
| Result and optional values | [Optional](std/optional.ag), [Result](std/result.ag), [syscall errors](std/sys/result.ag) | [structured errors](tests/structured_error_test.ag), [Result cleanup](tests/unwrap_or_err_drop_test.ag) |
| Allocation, formatting, FFI, and assembly | [allocator](std/mem/alloc.ag), [display](std/display.ag), [codegen](bootstrap/stage0/agc/src/codegen/llvm_ir/generate.rs) | [allocation](tests/allocation_bounds_test.ag), [display](tests/display_test.ag), [Rust FFI](tests/rust_ffi_test.ag), [syscalls](tests/syscall_wrapper_test.ag) |

---

## 1. Lexical Structure & Tokens

Silver source files use UTF-8 encoding and the `.ag` extension.

### Comments

```silver
// Single-line comment

/* Multi-line block comment
   spanning multiple lines */
```

Doc comments (`///` lines or `/** ... */` blocks) attach to the item directly
below them; an empty line between the block and the item detaches it. They show
up in editor hover for functions, variables, and macros:

```silver
/// Adds two values.
/// $1 : the first addend
/// $2 : the second addend
i32 add(i32 a, i32 b) { return a + b; }
```

Inside a doc block, `$n : description` annotates the n-th parameter. The
language server renders these as a Parameters section in hover, mapped onto
the actual parameter names (`a`, `b` above).

### Identifiers

Identifiers match `[a-zA-Z_][a-zA-Z0-9_]*`. Letters outside ASCII, as in `café`,
are an error.

```silver
i32 my_variable_1 = 100;
f64 _internalCount = 3.14;
```

### Keywords

These are hard keywords — they cannot be used as identifiers:

| Keyword | Description | Keyword | Description |
|---|---|---|---|
| `struct` | Struct definition | `enum` | Enum definition |
| `impl` | Implementation block | `trait` | Trait definition |
| `mut` | Mutable modifier | `const` | Constant declaration (enforced immutability) |
| `static` | Local that keeps its value between calls | `volatile` | Volatile load/store qualifier |
| `if` | Conditional branch | `else` | Alternative branch |
| `while` | Condition loop | `for` | Counter or iterator loop |
| `in` | Iterator element | `break` | Loop termination |
| `continue` | Loop iteration skip | `return` | Early return |
| `defer` | Scope-exit deferred action | `import` | Module import directive |
| `comptime` | Compile-time evaluation | `launch` | Spawn a thread, returning a `Task<T>` |
| `wait` | Join a `Task`, moving out its result | `cast` | Type cast declaration/expr |
| `move` | Ownership transfer | `extern` | External symbol binding |
| `private` | Private visibility modifier (file-scoped) | `asm` | Inline assembly block |
| `macro` | Macro declaration | `true` / `false` | Boolean literals |
| `null` | Context-typed null pointer literal | `void` | Empty/unit return type |
| `match` | Match expression | `type` | Type alias / associated type |
| `Self` | Implementing type keyword | `as` | Import alias (`import m { a as b }`) |
| `let` | Inferred local binding (`let x = expr;`) | | |

**Not keywords**: `pub` (items are public by default; `private` restricts visibility), `fn`,
and the names of standard library types such as `Vec` and `Optional`.

**Contextual keywords**: `shared` is a keyword only before a type and a
declared name (`shared i64 total`, `shared i64* p`), `lock` only at the
start of a statement before a place and a block (`lock total { ... }`; see
[Shared values and `lock`](#shared-values-and-lock)), `where` before generic
constraints, and `self` as a method receiver. Elsewhere they are
ordinary names: `m.lock()`, `i64 lock = 0;`, and a type named `shared` in
`shared create() { ... }`.

### Literals

```silver
// Integers — decimal, binary, octal, and hexadecimal
i32 dec = 42;
i64 bin = 0b1010;
i64 oct = 0o755;
i64 hex = 0x1A2F;
i64 grouped = 1_000_000;

// Floating-point
f64 pi = 3.1415926535;
f64 small = 0.00001;           // there is no exponent form such as 1.0e-5

// Strings & Characters
str greeting = "Hello, Silver!\n";
char ch = 'A';
char esc = '\n';

// Booleans
bool active = true;
bool disabled = false;

// Null pointer (takes its type from context: raw pointer, function pointer, or str; never a reference)
Ptr<i32> none = null;
str missing = null;
```

Underscores may separate digits in integer and floating-point literals. Binary
(`0b`), octal (`0o`), and hexadecimal (`0x`) prefixes select the integer radix.
The prefix is lowercase; `0X1F` is an error that names `0x`. Hexadecimal digits
may be either case.

String escapes include newline, carriage return, tab, NUL, backslash, quotation
mark, apostrophe, two-digit hexadecimal bytes (`\xNN`), and Unicode scalar
values (`\u{...}`). Hex escapes contribute raw bytes, so the complete string
must remain valid UTF-8. Character literals support the single-character
escapes, but not the string-only hexadecimal or Unicode forms.

---

## 2. Type System & Type Expressions

Silver features a static type system with primitives, pointers, static arrays,
generics, and algebraic data types.

### Primitive Types

| Group | Types | Description |
|---|---|---|
| Signed Integers | `i8`, `i16`, `i32`, `i64`, `i128` | 2's complement |
| Unsigned Integers | `u8`, `u16`, `u32`, `u64`, `u128` | Unsigned |
| IEEE-754 Floats | `f32`, `f64`, `f80` | Single, double, extended precision |
| String & Character | `str`, `char` | NUL-terminated byte pointer, 32-bit codepoint |
| Boolean & Void | `bool`, `void` | `true`/`false`, unit return |

Every numeric type provides its lowest and highest finite values as `T.min` and
`T.max` (for example `i64.min`, `u8.max`, `f64.max`), including inside generic
functions bounded by `Numeric`, `Integer`, or `SignedInteger`.

`char` is a 32-bit Unicode scalar and `char*` points at `char` values. Byte
buffers use `u8`/`i8`, and a `u8*`/`i8*` never converts to a `char*` (or the
reverse) without an explicit cast: the element widths differ, so an implicit
conversion would let a `char` store write four bytes into a one-byte buffer.
C byte strings therefore use `u8*` or `str`, not `char*`.

### References & Borrowing

References are the **enforced** indirection mechanism.  A parameter declared
`&T` or `&mut T` is a **borrow origin**: the escape checker proves that any
pointer a function returns derives only from its `&`-marked parameters or
from independent data (globals, heap values, raw-pointer pointees).
Returning a reference to a local is a compile error.

A parameter typed by a bare type parameter, such as `x` in `T same<T>(T x)`,
holds a reference when `T` is one, so `return same(&local);` is rejected too.
A reference stored into a field keeps its referent: returning a struct whose
field holds `&local` is an error. A method that takes `&mut self` and a `T`
argument, such as `Vec<&Tok>.push`, keeps the reference it is given, so the
referent must live as long as the receiver.

```silver
T same<T>(T x) { return x; }
&Tok bad() { Tok t; return same(&t); }      // error: t dies with bad
void keep() {
    Vec<&Tok> refs = Vec<&Tok>.new();
    { Tok t; refs.push(&t); }               // error: refs outlives t
}
```

Silver has no lifetime names. The compiler reads from a function's body which
arguments its result borrows, so `same` below needs none, and `&'a i32` is an
error that says so.

```silver
&i32 same(&i32 x) { return x; }
i32 read(&i32 a) { return *same(a); }
&i32 bad() { i32 a = 7; return same(&a); }  // error: a dies with bad
```

The caller keeps only those arguments borrowed. A change to the body can
therefore make a caller an error. If the body is unknown, as for a function
pointer, a method of a trait bound or a C function, the result borrows every
argument that could give it a view.

```silver
&i64 first(&i64 a, &i64 b) { return a; }

&i64 r = first(&x, &y);
y = 5;                                      // fine: first never returns b
@println("{}", *r);
```

A `str` borrows the `String` or the bytes it was made from, in the same way. A
string literal borrows nothing.

```silver
str bad() { String s = String.from_str("x"); return s.to_str(); }  // error: s dies with bad
String good() { return String.from_str("x"); }
```

A semantic reference to a raw-pointer variable, such as `&slot` or `&mut slot`,
borrows that variable's storage. It cannot outlive the variable, and a live mutable
borrow prevents reassignment of the slot. Access through a raw pointee, such as
`&raw[index]`, retains the raw-pointer contract described below.

```silver
i64 read(&Pair p) { return *p.method(); }   // &T borrow origin
void update(&mut Pair p) { p.set(42); }     // &mut T borrow origin
Pair* borrow_first(&Pair a, &Pair b) { ... } // returned ref may borrow a or b
```

Methods can write the first receiver parameter as `self`, `&self`, or
`&mut self`. These forms mean by-value, shared-borrow, and mutable-borrow
receivers. The raw-pointer shorthand is `*self`.

A shared reference is read-only. Assigning through `&T`, or calling a
`&mut self` method through it, is an error; borrow with `&mut` instead. A
`const` local or global cannot be changed through a `&mut` borrow, a
`&mut self` call, or a view of it. A raw pointer (`T*`, `*self`) is not
checked. A `Slice<T>` passed by value is not checked either: the callee
can write the elements of a `const` array's view, because `Slice<T>` has
no read-only form yet.

```silver
void clear(&i64[3] a) { a[0] = 0; }   // error: `a` is a shared reference
void grow(&Vec<i64> v) { v.push(1); } // error: push takes `&mut self`
```

A reference to a reference (`&&T`) cannot be written as a parameter, local
or return type. `&r` of a reference `r` reborrows it as `&T`. In a generic
instance whose `T` is a reference, `&x` of a `T x` does refer to `x` itself:
`v.get_ref(0)` on a `Vec<&i64>` needs `**` to read the number.

### Raw Pointers

Raw pointers (`T*`, `const T*`, `mut T*`, and the equivalent built-in names
`Ptr<T>`, `Ptr<const T>`, `Ptr<volatile T>`) are the **unchecked escape
hatch**: non-owning views that are never automatically dropped and create
**no** borrow constraints. `Ptr<T>` and `T*` are the exact same type and can be
used interchangeably anywhere.

```silver
i32* p_mut;              // raw pointer to i32 (no borrow check)
Ptr<i32> same_mut;       // identical to i32*
const i32* p_const;      // raw pointer to const i32 (read-only target)
Ptr<const i32> same_c;   // identical to const i32*
i32** pp_mut;            // double raw pointer (same as Ptr<Ptr<i32>>)
Ptr<i32> empty = null;   // context-typed null literal
```

`null` is the null-pointer literal. It takes its type from its context and fits
any raw pointer, function pointer, or `str`, and never a reference (`&T` /
`&mut T`). Writing `let p = null;` without a type context is an error; use an
annotated declaration (`Ptr<Node> p = null;`) or a pointer cast
(`let p = Ptr<Node>(null);`).

A raw pointer is not a borrow: storing, returning, casting or passing one as a
reference is a type mismatch. Write `&*p`, or `&mut *p`, if `p` points to a live
value, or change one of the types to match:

```silver
&i64 r = p;      // error: expected the reference &i64, found the raw pointer i64*
&i64 r = &*p;    // borrows what `p` points to, which is an unsafe operation
read(&*p);       // the same for a parameter of type `&i64`
p.get();         // a method that takes `&self` can still be called on `p`
```

In the other direction, a held reference (`&T` or `&mut T`) does not convert
implicitly to a raw pointer either — use `Ptr<T>(r)` to convert it, while
`i64* p = &x` still takes the address of `x`. A mutable `T*` converts implicitly
to `const T*`.

A leading `const` on a pointer qualifies the pointee, not the binding: a
`const i32*` local can be reassigned to point elsewhere.

Pointer and reference field access auto-derefs: `p.x` is equivalent to `*(p).x`.

Arithmetic, bitwise and comparison operators read a reference to a number,
`char` or `bool` as its value, so `&i64 x` needs no `*` in `x % 2 == 0`, and
`a < b` on two `&i64` compares the numbers. `==` and `!=` between two
references still compare addresses; a reference compared with a value
(`x == 0`) reads through. Raw pointers are not dereferenced this way:
`p + 1` stays pointer arithmetic. An [overloaded operator](#7-operator-overloading--custom-protocols)
takes a reference on the left as a method call does: `m + n` works on an `&M m`.

Prefer `&T`/`&mut T` whenever the callee borrows caller-owned data; reserve
raw pointers for FFI, manual address arithmetic, and state owned by the
callee (heap-backed).

### Unsafe code (inferred)

Silver has no `unsafe` keyword and no `unsafe { }` blocks. The compiler
infers which operations can break memory safety and reports each one as a
**warning**; the program still compiles. These operations are inferred
unsafe:

| Operation | Example |
| --- | --- |
| Dereferencing a raw pointer | `*p` |
| Field access through a raw pointer | `p.x` with `p: T*` |
| Indexing or slicing a raw pointer (no bounds check) | `p[i]`, `p[a:b]` |
| Pointer arithmetic | `p + n`, `p - n`, `p - q` |
| Casting an integer to a pointer | `Ptr<T>(address)` |
| Casting a pointer to a different pointee | `Ptr<f64>(bits)` with `bits: i64*` |
| Casting to or from a function type | `Callback(p)` with `type Callback = i64(i64);` |
| Raw memory builtins | `@memcpy`, `@memmove`, `@memset`, `@drop_in_place` |
| Inline assembly | `asm(...)` |
| Calling a foreign function (`extern "C"` and other non-Silver ABIs) | `abs(-3)` |

Making, passing, returning, storing and comparing pointers is safe, and so
are `&x`, null checks, `null`, casts to `Ptr<void>`, adding or dropping `const`, reinterpreting between the one-byte
types `u8*` and `i8*`, and casts from a pointer to an integer. Fields reached through the
method receiver `self` are safe: method syntax always hands it a live place.
So are the pointers a `lock` block makes.

```silver
i64 first(i64* items) {
    return *items; // warning: unsafe operation: dereferences raw pointer `i64*`
}
```

The **inferred unsafe scope** of an operation is the innermost block around
it: a loop body, an `if` or `else` branch, a bare `{ }` block, or else the
function body. Only that block is unsafe. Each warning carries a note
pointing at the block's `{`, and the language server draws an `unsafe` inlay
hint right before it, so the editor reads `unsafe { ... }` where a keyword
block would sit:

```silver
i64 sum(i64* items, i64 n) {
    i64 total = 0;
    for (i64 i = 0; i < n; i += 1) unsafe {   // hint; only the loop body
        total += items[i];
    }
    return total;
}
```

A function is **unsafe to call** when one of its unsafe operations uses a raw
pointer parameter (or a local derived from one), or when it returns a pointer
it forged with an integer-to-pointer or reinterpreting cast (#166). Its safety
then depends on what the caller passes, so each call to it is an unsafe
operation in the caller. Unsafety climbs the call graph that way, through
recursion too, until a function encapsulates it: one that only hands such a
function pointers to its own locals keeps its callers safe. The method
receiver `self` never makes a method unsafe to call, and calls through
methods are not followed yet. This works across modules: an imported
function's body decides whether a call to it warns.

```silver
T read<T>(T* p) {
    return *p;           // warning: dereferences raw pointer `T*`
}

i64 own() {
    i64 value = 1;
    return read(&value); // warning: calls `read`; `own` encapsulates it
}

i32 main() {
    return i32.low_bits(own()); // safe
}
```

Like the other lints, the warnings cover the file being built or checked
(and the file open in the editor), not its imports. For `agc build` and
`agc check`, `-Wno-unsafe` turns them off, `-Wunsafe` or `-Wall` turns them
back on, and `-Werror` makes them errors. The language server always shows
them.

### Arrays, tuples, and slices

A fixed-size array takes `[N]` after the variable name. [Array types and
computed bounds](#const-generics) are also accepted.
Array literals use braces.

```silver
i32 fixed_arr[10];      // 10-element array of i32
u8 buf[512];            // local array
DnsCacheEntry cache[64]; // global array
i32 values[3] = { 1, 2, 3 };
```

Tuple types and tuple literals use square brackets. A comma separates tuple
elements. A bracket type with one element and no comma is a slice type.

```silver
[i32, str] pair = [42, "answer"];
[i32] view = values[1:];
```

The standard library also exposes the named `Slice<T>` type in
[`std/slice.ag`](std/slice.ag). Indexing uses `value[index]`. Slicing uses
`value[start:end]`; either bound may be omitted, as in `value[:]` or
`value[2:]`. Slicing arrays, vectors, strings, and slices produces a borrowed
slice view. A tuple whose elements all have one type slices like an array.

The compiler checks for an array impl first. Other method calls on arrays and
homogeneous tuples use a `Slice<T>` view, so `a.len()`, `a.iter()`, `a.as_slice()` and
`for x in a` work, and the array stays unchanged. These need
`import std.slice;`, which declares `Slice<T>`. Iterating it by value
needs a `Copy` element type, like any `Slice<T>`. A tuple with different
element types, such as `[i64, str]`, has no methods.

```silver
[i64, i64] DIRS[4] = { [-1, 0], [1, 0], [0, -1], [0, 1] };
for [dr, dc] in DIRS { /* ... */ }
i32 total = values.iter().sum();
```

A reference to an array or tuple works the same way: `a[1]`, `a.len()` and
`a.iter()` read the referenced array. Through a raw pointer such as
`i64[3]* p`, methods read the array too, but `p[1]` stays pointer indexing
(the array after `*p`); write `(*p)[1]` for an element.

An array or tuple field of a `#[packed]` struct may be unaligned, so it
cannot be sliced, borrowed with `&`, or used as a method receiver. Copy it
to a local first. For the same reason `#[packed]` and `#[align(n)]` cannot be
combined on one struct, and a `#[packed]` struct cannot hold a struct marked
`#[align(n)]` in place, only a pointer to one.

A slice view, and an iterator or struct holding one, borrows the storage it
views. The compiler rejects a view that outlives that storage: returning or
storing a view of a local, using a view after its owner is moved, dropped
or out of scope, and keeping a view a parameter lends in a global or
static. A temporary lives until its block exits, like an unnamed local, and
a `defer` body runs at that exit.

```silver
SliceIter<i64> bad() { i64 a[3] = { 1, 2, 3 }; return a.iter(); } // error
Slice<i64> s = values.as_slice();
values.drop();
i64 first = s[0];                      // error: values was dropped
Slice<i64> t = make_vec().as_slice();  // fine within this block
{ i64 b[1] = { 1 }; s = b[:]; }
i64 second = s[0];                     // error: b went out of scope
```

### Compound & Generic Types

```silver
Vec<i32> numbers;
HashMap<str, f64> scores;
Optional<str> name;
```

#### Const generics

A parameter declared as `const i64 N` binds a value of its declared type
when the compiler specializes a declaration. Each generic slot takes a type or a value as
specified by that parameter. The compiler accepts a value when it can determine
it at the point of use, including through local assignments and arithmetic.

```silver
i64 extent<const i64 N>() {
	return N;
}

i64 count<T, const i64 N>(&T[N] _values) {
	return N;
}

i32 main() {
	i32 n = 3;
	Array<i32, n> a = { 1, 2, 3 };
	n *= 2;
	return count(&a) == 3 && extent<n>() == 6 ? 0 : 1;
}
```

`T[N]`, `Array<T, N>` and the declaration `T a[N]` use the same fixed array
type. The first dimension of `T[H][W]` is outermost. Different lengths
identify distinct types. In function parameters, `&Array<f64>` and
`&Array<f64, _>` infer the length independently at each occurrence.
Repeat a named `N` to require equal lengths. A runtime slice length cannot
bind a const parameter.

See the [specification](docs/const-generics.md) for value identity,
inference, supported expressions and current limitations.

### Tuples

Tuple types and values use square brackets. Elements can have different types;
constant indices select individual elements.

```silver
[i32, str] pair = [7, "seven"];
i32 number = pair[0];
let [value, label] = pair;
```

Parentheses group expressions; `(i32, str)` and `(7, "seven")` are not tuple syntax.

### Function Types

A function pointer type is `ReturnType(ParamTypes...)`, as in a field, a parameter or a
variable without a value:

```silver
bool(i32, f64) predicate;   // takes i32, f64 → returns bool
void() callback;            // no params → void
```

A variable with a value has the parameter types after its name, like a function.
The value is a function, `null` or a lambda ([Lambdas](#lambdas)):

```silver
i64 op(i64) = double;
void done() = null;
&String longer(&String, &String) = pick_longer;
```

`i64(i64) op = double;` is an error that shows this form.

---

## 3. Top-Level Declarations (Items)

### Module Imports

```silver
// Whole-module imports bring all public module items into scope.
import std.io;

// Select names and give a function a local alias.
import std.io.file { println as print_line, STDOUT };
```

Selective imports can name exported items and rename them with `as`. Whole-module
imports remain supported and can coexist with selective imports.

Imports inline `.ag` source modules or ingest `.agm` binary artifacts.
Named selections are non-restrictive: other public exports remain available.
Function aliases introduce a local name for an imported function; they do not
create a module namespace.

### Type Aliases

```silver
type Distance = f64;
type Handler = void(i32);
```

### Global & Constant Variables

```silver
str g_app_name = "SilverApp";      // global variable
const f64 PI = 3.1415926535;       // const (enforced immutability)
const i32 COLUMNS = 3;
const i32 WIDTH = COLUMNS * 8 + 2; // folded at compile time
```

An integer or `bool` initializer may combine literals and other `const`
integers or bools with casts and arithmetic, bitwise, shift, comparison and
logical operators. Constants may be declared in any order and wrap to their
declared type. Each operation folds with the same widening and signedness as
the same expression inside a function. Mutable globals, calls, and a cycle of
constants are rejected.

`mut i32 g_counter` is **not** valid — `mut` cannot start a type declaration (variables are mutable by default).

### Functions

Silver uses **C-style syntax** for top-level functions: the return type precedes
the function name.  There is no `fn` keyword for top-level functions. Items are
public by default. `private` restricts visibility to the declaring file.

The entry point is `i32 main()`. It takes no arguments or generic parameters
and returns the program's exit status. Replace `void main() {}` with
`i32 main() { return 0; }` for a successful exit.

```silver
// Standard function with a bounded generic parameter
T max<T{Lt<T>}>(T a, T b) {
    if (a < b) { return b; }
    return a;
}

// Program entry point
i32 main() { return 0; }

// Void return (private to module)
private void log_message(str msg) {
    @println("[LOG] {}", msg);
}

// External variadic function
extern "C" i32 printf(const u8* fmt, ...);
```

A bound set `T{A, B}` lists the traits a type argument must implement, and
each call is checked against it. A parameter takes its bounds in the list that
declares it: `f<T>(T x) where T{A}` is an error that names `f<T{A}>`. `where`
bounds the other names, such as a trait's associated types (`where Item{Numeric}`
below). A concrete type argument
needs an impl of each trait (for a trait alias, of each of the alias's
traits). A caller's own type parameter needs a bound that is the trait or has
it as a supertrait:

```silver
trait Named { i64 id(&self); }
i64 show<T{Named}>(&T value) { return value.id(); }
i64 forward<U>(&U value) { return show(value); }
// error: `U` does not implement `Named`, which `show` requires of `T`;
//        add it to the bound set of `U`
```

Every type parameter of a call has to be decided where the call is written: by an
argument, by the type the context expects, or by the call itself. A type parameter
of the caller does not decide one of the callee, also if both are named `T`:

```silver
struct Tag<T> { i64 size; }
Tag<T> make<T>() { return { .size = @size(T) }; }

Tag<i32> a = make();     // the declared type decides
let b = make<i32>();     // the call does
let c = make();          // error: cannot infer type parameter `T` of `make`
```

A method call cannot write type arguments.

The compiler makes one instance of a generic for each set of type arguments it is
used with, so recursion must not need a larger type at every step. A
`grow<T>` that calls `grow<Tag<T>>` is an error, even if the program would stop at
run time: pass the same type on, or use a loop. So is a `struct Node<T>` with a
`Node<Tag<T>>*` field. The compiler gives up after 64 larger instances in one chain.

A function type in a bound set is a callable bound: `F{Out(Item)}` means a
value of type `F` can be called any number of times with an `Item` and returns
an `Out`. A named function satisfies it, and so does a lambda, including one
that captures locals. A lambda that moves a capture out can run only once, so
it is rejected. Type parameters that only the bound names (`Out` here) are
inferred from the argument's signature (#217):

```silver
i64 twice<F{i64(i64)}>(F f, i64 x) { return f(f(x)); }

i64 step = 5;
twice((i64 x) [copy step] => x + step, 1);   // 11: the lambda holds a copy of `step`
twice(add_one, 1);               // 3: a named function works too
// error: callable of type `bool(i64)` does not match the callable bound `i64(i64)`
```

### Struct Definitions

Fields are separated by `;` and are public by default. Prefix a field with
`private` to restrict its visibility. Struct items are public by default; use
`private struct ...` to restrict the item's visibility.

```silver
struct Point<T> {
    T x;
    T y;
}

struct Buffer {
    i32* data;
    i32 length;
    i32 capacity;
}
```

> **Note**: Fields on struct pointers and struct references can be directly accessed
> without dereferencing (`s.f` is the same as `*(s).f`).

### Enum Definitions

Variants are separated by `;` (**not** `,`).  Discriminants use `=` (not `:`).
All three variant kinds are supported.

```silver
// Unit enum with discriminants
enum SYSCALL {
    READ = 0;
    WRITE = 1;
    OPEN = 2;
    CLOSE = 3;
}

// Algebraic data type
enum Shape {
    Circle(f64);                          // tuple variant
    Rectangle { f64 width; f64 height; }; // struct variant
    Point;                                // unit variant
}
```

Discriminants accept signed decimal, hexadecimal, binary, and octal literals
with digit separators. Automatic successors and literal overflow are diagnosed
instead of wrapping. Payload enums use 16-bit tags; unit-only enums support
signed 128-bit discriminants. The 16-bit range is `-32768..=32767` if any variant is negative,
otherwise `0..=65535`. Values outside the supported range are rejected.
Payload enums require unique discriminants. Unit-only enums may alias a value;
aliases share identity and cannot be distinguished by matching or display.
These limits do not establish a stable C enum ABI.

### Trait Declarations

Traits define interface contracts, associated types, and optional default method
bodies.  Methods use **C-style syntax**: return type before name.

```silver
trait Display {
    void fmt(*self, BufWriter* out);
}

trait Iterator<Self> {
    type Item;
    Optional<Item> next(Self* self);
}
```

> **Note**: `Self` is a keyword referencing the implementing type in trait and method declarations.

A trait can require other traits, its supertraits, written after `=` and
joined with `+`. A type parameter bounded by the trait can call the
supertraits' methods too:

```silver
trait Named { str name(&self); }
trait Aged { i64 age(&self); }
trait Person = Named + Aged {
    bool adult(&self);
}

str label<T{Person}>(&T p) {
    return p.adult() ? p.name() : "minor";   // `name` comes from `Named`
}
```

`trait X: A` is the old spelling and is rejected with a message naming
`trait X = A`.

A default method body is copied into each impl that does not define the
method, with `Self`, the trait's type parameters and its associated types
spelled as the impl's. A default may be generic and may bound the trait's
names with `where`; only impls that satisfy the bound receive it, so a
default can rely on operations that some implementations lack:

```silver
trait Iterator {
    type Item;
    Optional<Item> next(*self);
    MapIter<Self, Item, Out> map<Out>(self, Out(Item) f) { ... }
    Item sum(self) where Item{Numeric} { ... }   // only numeric items
}
```

An impl whose associated type is one of its own type parameters receives
the method, and each instance is checked when it is used.

A bound may also fix a trait's associated type, `Other{Iterator<Item = T>}`.
When `T` is one of the method's own type parameters and appears nowhere in
the arguments, it is inferred from the impl the argument's type has, which is
how `zip` learns the other iterator's item type:

```silver
ZipIter<Self, Other, Item, OtherItem> zip<Other{Iterator<Item = OtherItem>}, OtherItem>(self, Other other) { ... }

for [n, name] in numbers.iter().zip(names.iter()) { ... }   // OtherItem is the names' item type
```

### Implementation Blocks (`impl`)

```silver
struct Vector2 { f64 x; f64 y; }

// Inherent implementation
impl Vector2 {
    Vector2 new(f64 x, f64 y) {
        Vector2 v = { .x = x, .y = y };
        return move v;
    }

    f64 magnitude(Vector2* self) {
        return sqrt(self.x * self.x + self.y * self.y);
    }
}

// Custom cast block
impl Vector2 {
    cast f64(Vector2 self) {
        return sqrt(self.x * self.x + self.y * self.y);
    }
}

// Trait implementation
impl Display for Vector2 {
    void fmt(*self, BufWriter* out) { out.write_str("Vector2"); }
}
```

An impl over a generic type declares its type parameters after `impl`. A name in
the impl's type that is neither a type nor declared there is an error that shows
the list to write:

```silver
struct Box<T> { T value; }
impl<T> Box<T> { T get(&self) { return self.value; } }
impl Box<i64> { i64 doubled(&self) { return self.value * 2; } }   // a concrete instance
// impl Box<T> { ... }   error: `T` is not a type; an impl declares its type
//                       parameters after `impl`: `impl<T> Box<T>`
```

A bound on an impl's parameters limits where its methods apply. A call to one
of them on a type that misses the bound is rejected at the call site. The
built-in bound `Copy` holds for the Copy types of §8.1 and needs no impl:

```silver
impl<T{Copy}> Vec<T> {
    T get(&self, i64 index) { ... }   // a copy is safe only for Copy elements
}

Vec<i64> ids;     i64 first = ids.get(0);        // accepted
Vec<String> names; &String n = names.get_ref(0);  // borrow an owned element
// names.get(0)  error: 'get' is not available on 'Vec<String>': 'String' is
//               not Copy, so a copy of a borrowed one would be dropped twice
```

### External Declarations (`extern`)

```silver
extern "C" f32 sinf(f32 x);

extern "C" {
    i32 open(const u8* path, i32 flags);
    i32 close(i32 fd);
    i32 errno;    // mutable extern variables not supported (no `mut` keyword)
}
```

Supported linkage specs: `"C"`, `"Silver"`, `"system"`, `"Rust"`, `"cdecl"`,
`"stdcall"`, `"fastcall"`.

C string parameters use `const u8*` (or `str`): Silver's `char` is a 32-bit
codepoint, so `char*` addresses `char` values and cannot alias a byte buffer.
The C ABI is unchanged — both spellings are pointers — and a `str` converts
implicitly to `const u8*` or `u8*` (prefer `const u8*` in C declarations for
read-only strings).

Indirect C function values and C callback signatures currently support `void`
results, 32/64-bit integers, `f32`/`f64`, 32-bit `char`, borrowed `str`,
pointers/references, and recursively compatible function types. Pointers and
references to aggregates remain supported. By-value aggregates/enums, `bool`,
narrow/128-bit integers, complex values, and `f80` are not supported in these
signatures and are rejected, including through aliases and nested callbacks.
Checks also inspect callback fields inside C-boundary aggregates and enum
payloads. Native checking rejects unresolved aggregate metadata and omitted
generic defaults at these boundaries rather than guessing a callback ABI.
Variadic C functions may be called directly but cannot escape as function values.
Ordinary Silver callbacks, including aggregate callbacks, are not subject to
this C-boundary restriction. This is a checked subset, not general C ABI parity.

### Attributes & Metadata

```silver
#[link("pthread")]
#[link("m")]

#[link_name("native_c_pow")]
extern "C" f64 c_pow(f64 base, f64 exp);

#[used]               // never dead-code-eliminated (globaldce root)
i32 runtime_shim() { return 0; }

#[no_sanitize("address")] // skip AddressSanitizer instrumentation on this function
i32 low_level_helper() { return 0; }
```

`#[used]` on a top-level function or global keeps the item alive even
when nothing references it: it survives dead-code elimination at `-O2+`
(the standard-library `memcmp`/`bcmp` shims use it, because LLVM introduces
calls to them only after DCE has run). `#[volatile]` and `#[export]` are
rejected with a message naming `#[used]`; the `volatile` type qualifier makes
loads/stores LLVM-volatile.

`@attr(...)` is **not** attribute syntax — `@` is for expression macro calls
(`@println`, `@size`, etc.).

### Conditional Compilation (`@cfg` / top-level `if`)

Platform and build configuration gate through one key space:

- Derived: `debug`/`release` (opt level), `arch.<arch>` / `os.<os>`
  (target triple or host), `cpu.<feature>` (native x86_64 probe only),
  `sanitize.address` / `sanitize.leak` (`-fsanitize`).
- Custom: `--cfg "key=val,..."` (repeatable, AND-composed).

```silver
if (@cfg(os.linux)) {
    i32 linux_only() { return 1; }
}

i32 v() {
    if (@cfg(os.linux)) { return 1; } else { return 2; }
    // absent key -> false (dead branch pruned before typeck);
    // present cpu.* -> runtime probe global (g_has_<feat>).
}
```

Top-level `if (@cfg(...))` blocks select items and compose per-platform files.
They expand before import lowering, so dead-branch imports are never resolved.
A block holds whole items; a method for one platform goes in its own `impl`
inside the block. `#[cfg(...)]` is rejected with a message that shows the `if`
to write:

```silver
if (@cfg(os.linux)) {
    import cfg_platform.linux;
} else if (@cfg(os.windows)) {
    import cfg_platform.windows;
} else {
    import cfg_platform.windows; // fallback
}
```

Conditions support `!`, `&&`, `||`. `cpu.*` is runtime-only and cannot
gate items (top-level use is an error).

### Macro Definitions

The compiler expands positional user macros, including a final variadic
parameter. A variadic binding supports `.len` and constant nonnegative integer
indexing. Statement macros may also use `for item in values { ... }` to unroll
their body once per argument in a final variadic binding; an empty binding
produces no iterations. This is not general iteration or variadic splicing.
An expression macro ends each of its paths with `return`, at the end of the body
or in an `if`; statement macros must not contain `return`.
Nested calls are supported. Expansion renames local bindings. Macro arguments substitute at each use, so
repeated parameters repeat evaluation and unused arguments do not run.
Incorrect value-argument counts are rejected. See the
[macro contract](docs/macros.md) for evaluation rules and limits.
Built-in compiler macros include `@print`, `@println`,
`@eprint`, `@eprintln`, `@fprint`, `@sprint`, `@format`, `@size`, `@align`,
`@hash`, `@json`, `@from_json`, `@memcpy`, `@memset`, and `@memmove`.

```silver
macro swap(a, b) {
    a = a + b;
    b = a - b;
    a = a - b;
}
```

---

## 4. Statements & Block Scopes

### Variable Declarations

Silver uses **C-style syntax**: type before name. An initializer-less binding
declares the variable with its annotated type.
```silver
i32 x = 42;           // C-style declaration (idiomatic)
f64 y;                // no value yet: assign it before reading it
```

**Inferred bindings**: `let name = expr;` declares a local whose type is
inferred from the initializer expression (including generic call results).
An initializer is required — `let x;` is an error; annotate instead.
```silver
let n = compute();    // type inferred from compute()'s return type
let b = move owned;   // move transfers ownership, as with annotated lets
```

Tuple destructuring uses square brackets. Use `_` to ignore an element.

```silver
let [x, y] = [10, 20];
let [first, _, last] = [1, 2, 3];
```

The parenthesized form `let (a, b) = ...` is not supported.

### Assignments & Compound Assignments

Compound assignments evaluate the target receiver and index once, before the
right-hand side. The current value is combined with the right-hand side and
stored back into that captured target. If target or index evaluation exits or
aborts, neither the right-hand side nor the store runs. Overloaded operators and
indexed collection access follow the same evaluation order. Numeric operands
convert as they do for the corresponding binary operator.

All compound assignment operators are supported:

```silver
x = 100;
*ptr = 42;
arr[0] = 5;
point.x = 3.14;

count += 1;
sub   -= 5;
total *= 2;
div   /= 4;
rem   %= 3;

u8 byte = 200;
i64 sum = 0;
sum += byte;     // 200, just like sum = sum + byte
```

### Defer Cleanup Statements

`defer` postpones a statement or block until the enclosing scope exits.
Defers fire in **LIFO** order, including before early returns.

```silver
{
    i32 fd = open("file.txt", 0);
    defer close(fd);

    void* buf = malloc(1024);
    defer { free(buf); }   // fires BEFORE close(fd)

    if (error_condition) { return -1; }  // defers fire here
}
```

A deferred statement names the bindings visible where it was written. An
inner binding that shadows one of those names does not change what the defer
reads, even when a `return` inside the inner scope runs it.

### Control Flow Statements

```silver
return;
return result_value;

break;               // loop exit
continue;             // skip iteration
```

### Block Statements

```silver
{
    i32 inner_var = 10;
    // scope exit drops local resources
}
```

---

## 5. Expression Grammar & Taxonomy

### Primary & Path Expressions

```silver
my_var;
```

### Literals & Aggregate Initializers

```silver
// Primitives
42;
3.14;
"Hello";

// Designated struct initializer
Point p = { .x = 10.0, .y = 20.0 };

// Positional struct initializer
Point p2 = { 10.0, 20.0 };

// Array initializer
i32 arr[3] = { 1, 2, 3 };

// Array field and reassignment
Board b = { .cells = { 7, 8, 9 } };
b.cells = { 1, 2, 3 };

// Tuple initializer
[i32, str] entry = [100, "OK"];
```

Array and struct initializers use braces, including an array field inside a
struct initializer and an assignment to an array. Bracket literals such as
`[1, 2, 3]` construct tuples, not fixed-size arrays. Parenthesized tuple
literals are not supported.

### Binary Expressions

| Category | Operators | Example |
|---|---|---|
| Arithmetic | `+`, `-`, `*`, `/`, `%` | `a + b * c` |
| Bitwise | `&`, `\|`, `^`, `<<`, `>>` | `(mask & 0xFF) << 4` |
| Comparison | `==`, `!=`, `<`, `>`, `<=`, `>=` | `x >= 0 && x < length` |
| Logical | `&&`, `\|\|` | `is_valid && !is_expired` |
| Range | `..`, `..=` | `0..10`, `0..=10` |


Numeric literal operands can take their type from context. For example,
`value << 1` works with a `u64 value`. Use `(Type)expression`
when an explicit numeric conversion is needed.

### Unary Expressions

```silver
+val;       // unary plus
-val;       // unary minus
!flag;      // logical NOT
~mask;      // bitwise NOT
&var;       // address-of
*ptr;       // pointer dereference
i += 1;     // step a value with a compound assignment
```

Silver has no `++` or `--`. Either one is an error that names `x += 1` or
`x -= 1`, so `--x` never reads as `-(-x)`.

### Ownership & Move Expressions

```silver
Buffer b1 = create_buffer();
Buffer b2 = move b1;    // b1's drop flag cleared; only b2 drops
```

**References** are created with `&var` (address-of). A `&` expression passed as an
argument or receiver is a **borrow**: the escape checker verifies it does not escape
its source (see [§8](#8-memory-management--ownership-model)).
```silver
Buffer* r1 = &b2;     // raw pointer view of b2 (auto-derefs on field access)
void take(&Buffer b) { ... }
take(&b2);            // borrow of b2 — escape-checked
```

`ref mut` is not a distinct syntax. `&T` and `&mut T` are valid reference
types and `&expr` / `&mut expr` produce reference expressions.

### Cast & Conversion Expressions

Use a type as a call for a numeric conversion. A literal takes the target
type if it fits. With a variable, the two types decide whether the conversion
can fail. Handle a checked conversion like any other `Result`.

```silver
u8 byte = u8(200);                 // u8(300) is a compile-time error
i64 count = i64(byte);
Result<u8, CastError> checked = u8(count);
u8 low = u8.low_bits(count);       // discard high bits of a wider integer
u64 bits = u64.same_bits(count);   // keep the same 64 bits
i64 port = i64("8080") ? 80;
String digits = String(count);
```

Numeric casts read the entire string. Surrounding whitespace gives
`CastError.InvalidText`. A decimal such as `f32("0.1")` rounds directly to
the nearest destination value, with ties to even.

Float-to-integer calls truncate toward zero and fail for NaN, infinity or
a result outside the destination range. Integer conversions to `char` and
unit enums check for a Unicode scalar or a declared tag. In a generic body,
`T(0)` checks the literal at each instance. A nonliteral cast involving
a bare type parameter requires the same source and target type.

### Checked Integer Arithmetic

Plain integer `+`, `-`, and `*` stay in the operands' width and wrap on
overflow in every build. An integer `/` or `%` by zero, or of the lowest value by
`-1`, stops the program and prints where and with which operands, except on a
GPU, where it only stops:

```text
integer division by zero at main.ag:4: 10 / 0
```

It is a compile error when the compiler knows the operands, as in `n / 0`.
Dividing a float by zero gives `inf` or `NaN`. An integer `<<` or `>>` by a
negative count or by the type's width or more stops the same way (and is a
compile error when the count is known).

When overflow, underflow, division by zero, or an out-of-range shift must be
handled as an error, use the `checked_*` methods on any integer type
(`i8`..`i128`, `u8`..`u128`), which return `Result<T, MathError>`:

```silver
u8 a = 255;
Result<u8, MathError> sum = a.checked_add(1);    // Err(MathError.Overflow)
Result<u8, MathError> diff = u8(0).checked_sub(1); // Err(MathError.Underflow)
Result<i8, MathError> quot = i8(10).checked_div(0); // Err(MathError.DivisionByZero)
Result<i8, MathError> pos = i8(-128).checked_abs(); // Err(MathError.Overflow)
Result<u8, MathError> sh = u8(1).checked_shl(8);   // Err(MathError.Overflow)
```

Available methods: `checked_add`, `checked_sub`, `checked_mul`, `checked_div`,
`checked_rem`, `checked_neg`, `checked_shl`, `checked_shr` (all integer types),
and `checked_abs` (signed integer types only). A shift count is a `u32`.
`MathError` (`Overflow`, `Underflow`, `DivisionByZero`) and `Result` are
auto-imported when used.

Generic code gets these methods from the `Integer` trait of `std.integer`, and
`checked_abs` from `SignedInteger`, which includes `Integer`. Your own type can
implement them too:

```silver
import std.integer;

Result<T, MathError> sum3<T{Integer}>(T a, T b, T c) {
    match a.checked_add(b) {
        Ok(sum): { return sum.checked_add(c); },
        Err(e): { return Err(e); },
    };
}
```

A trait or `impl` cannot give an integer type another method with the name of a
built-in one, such as `checked_add` or `low_bits`.

### Pointer Casts, User Casts & Implicit Conversions

```silver
Ptr<void> raw = Ptr<void>(buf);     // a pointer cast never fails
Ptr<Node> node = Ptr<Node>(raw);    // and says nothing about what is there
type Callback = i64(i64);
Callback run = Callback(address);   // a function type needs an alias
f64 magnitude = f64(point);         // calls the `cast f64` block of its type
```

`Node*(expression)` is **not** a cast: it parses as multiplication. The older
`(T)value` was removed, and the compiler names what replaces it.

A `cast` block converts from its impl's type, or to it. One that can fail gives a
`Result<T, E>`, and `T(value)` runs it as well:

```silver
struct Port { i64 number; }
impl Port {
    cast i64(Port self) { return self.number; }
    cast Result<Port, str>(i64 number) {
        if (number < 0 || number > 65535) { return Err("no such port"); }
        return Ok({ .number = number });
    }
}
Port port = Port(8080) ? Port(80).unwrap();
i64 number = i64(port);
```

The block takes one operand by value and only borrows it: the operand's owner still drops it, so the block can neither move out of it
nor change it. A temporary operand is dropped with the scope. `Type(view)` converts the value a
reference refers to, while a raw pointer converts as an address. Casts of a
generic type may use its parameters, and importing a module brings its casts.
If `S<T>` defines both `cast T` and `cast i64`, converting an `S<i64>` to
`i64` is ambiguous. The compiler reports both casts.

#### Implicit conversions

A scalar converts implicitly only when no value can change (#214), as in Zig:

| Implicit | Needs a cast |
| --- | --- |
| Widening with the same signedness (`u8` → `u32`, `i16` → `i64`) | Narrowing (`i64` → `i32`) |
| Unsigned to a strictly wider signed type (`u8` → `i16`, `u32` → `i64`) | Signed to unsigned, or unsigned to the same-width signed type |
| Integer to a float whose mantissa holds every value (`i32` → `f64`, `u16` → `f32`) | `i64` → `f64`, float to integer |
| Float widening (`f32` → `f64` → `f80`) | Float narrowing (`f64` → `f32`) |
| `u8` → `char`; `char` → `u32`, `i64`, `u64`, `i128`, `u128` | `char` → `u8`, any other integer → `char` (`char(x)`) |
| `str` ↔ `u8*`, `const u8*`, `i8*`, `const i8*` | Anything to or from `bool`, or between integers and enums |

```silver
u8 byte = 200;
i32 wide = byte;          // implicit: every u8 fits an i32
u8 back = u8.low_bits(wide); // explicit: an i32 may not fit a u8
i64 bits = i64(flag);     // explicit: a bool is 1 or 0 only through a cast
```

Integer literals, and literal-only expressions such as `-1` or `1 << 4`,
take the type the context expects when their value fits it: `u8 b = 200`,
`f64 x = 2` and `b + 1` (the literal takes `b`'s type) need no cast, while
`u8 b = 300` is an error. The check covers every place a literal takes its
type: declarations, assignments, returns, call arguments (`take_byte(1 << 8)`
is an error for a `u8` parameter), the other operand of an operator
(`b == 256`), ternary branches and integer `match` patterns. A literal-only
expression is checked as a whole, so `u8 n = 200 + 100` is an error although
each operand fits. Every value a `?:` inside it can select is checked, so
`u8 n = (flag ? 200 : 1) + 100` is an error too, as is
`u8 n = 200 / (flag ? 1 : 0) + 100` (a selection that divides by zero is
skipped, the others are checked). Up to 4096 combinations are checked; past
that, split the expression into parts held in variables. The arithmetic is exact over
the whole 128-bit ranges (`u128` holds `2^126 + 2^126`), and `~v` flips the
bits of `v` in the destination type, so `u8 m = ~0x0F` is `0xF0` while
`~300` is an error. A literal argument also rules out an overload whose
parameter cannot hold it: with `f(u8)` and `f(u16)`, `f(300)` calls
`f(u16)`. A float takes an integer literal only when it holds it
exactly (`f32 x = 16777217` is an error, `f32 x = 33554432` is 2^25 and
fits). A fractional literal never takes an integer type: with an `i32 x`,
`x + 0.5` is `f64`. `@size(T)` and `@align(T)` are `i64` without a context
and take an integer type of 64 bits or more from it; a narrower one needs a
cast (`i32.low_bits(@size(T))`), since the layout may only be known later and a
narrower type could not hold every size.

Arithmetic, bitwise and comparison operators on two different numeric types
use the type both operands widen to without loss (`i32 + i64` is `i64`). When
there is none (`i32 + u32`, `i64 * f64`, `i32 < u32`) the expression is an
error until one operand is cast, so `-1 < 1u` never becomes an unsigned
comparison. A shift has its left operand's type and signedness, whatever the
amount's type: `i8 x >> u16 n` is an arithmetic `i8` shift.
A type's own `cast` block never runs implicitly: write `i64(port)`, `str(text)` or
`Step(step)`.

### Compile-Time (`comptime`) Expressions

```silver
const i32 BLOCK_SIZE = comptime (1024 * 64);
u8 low_byte = comptime u8.low_bits(BLOCK_SIZE + 7); // → 7
```

A `comptime` operand must have a value the compiler can compute. It can
use constants, const parameters, layout queries and calls the compiler can
evaluate. A `const` local initialized from a runtime parameter still depends
on that parameter.

**Migration for `expr.comptime`.** To take a local's address at run time,
replace `i64 address = comptime i64(&x);` with `i64 address = i64(&x);`.

### Function Calls & Method Invocations

```silver
i32 res = add(10, 20);           // direct call
f64 dist = point.magnitude();    // method call (passes self pointer)
Vector2 v = Vector2.new(1, 2);   // static method (no self param)
```

A method must give its own type and constant parameters names distinct from
those of the enclosing impl or trait. Inside `impl<T> Box<T>`, write
`i64 size<U>(&self, U value)` so `@size(T)` and `@size(U)` identify the
receiver’s element type and the argument type respectively.

A call through a trait bound (`T{Named}`) resolves to that trait's method even
when the concrete type also defines an inherent or other-trait method of the
same name. Otherwise, if a type and a trait it implements (or two bounds on a
type parameter) provide equally good matches for `x.name()`, the call is
ambiguous; qualify it with the trait (`Named.name(&x)` or `Convert<i64>.convert(&x)`)
to select the intended trait method.

### Lambdas

A lambda is a function without a name, which can capture locals. Declare it like a
function, with the types before the `=` and the parameter names after it:

```silver
i64 step = 5;
i64 add(i64) = (x) [copy step] => x + step;
i64 nine = add(4);
```

As an argument it is only the right side: `v.iter().map((x) [copy step] => x + step)`.
Run the [lambda example](examples/lambdas.ag):

```bash
cargo run -p agc -- run examples/lambdas.ag
```

An expression body returns its result automatically. A block body needs an
explicit `return` to produce a value; a block without a return produces `void`.
`return` exits the lambda. A `match` expression can be the entire body.
The parameter list is always parenthesized; `() => ...` declares no parameters.

```silver
i32 double(i32) = (value) => value * 2;
i32 absolute(i32) = (value) => {
    if (value < 0) { return -value; }
    return value;
};
str classify(i32) = (value) => match value { 0: "zero", _: "nonzero" };
i32 answer() = () => 42;
```

A `let` takes the types from the lambda, which then writes the types of its
parameters: `let double = (i32 value) => value * 2;`. A type goes before its name. `&T`
and `&mut T` parameters borrow; `T name` takes its argument by value with Silver's
usual copy or move behavior, and the caller writes `move` for an owned argument.
`(move T name) =>` is an error that names `(T name) =>`. An expected function type
can supply omitted parameter types, including an unambiguous non-generic named
callback parameter:

```silver
i32 product = apply((a, b) => a * b, 3, 6);   // i32 apply(i32(i32, i32) f, i32 a, i32 b)
let length = (&String value) => value.len();
let consume = (String value) => value.len();
```

A lambda passed to a method takes its untyped parameters from that method's
function-type parameter or callable bound once the receiver fixes its types.
`filter` takes `P{bool(&Item)}`, so `x` below is `&i64`; `map` takes
`F{Out(Item)}`, so its `x` is `i64` and the body's type decides `Out`:

```silver
i64 total = v.iter().filter((x) => x % 2 == 0).map((x) => x * 10).sum();
```

When the chain is a declaration's initializer or a `return` value, the
declared type fixes `Out` first: it is passed back through the calls after
`map` (here `collect`'s `Vec<Item>`), and the lambda body is checked against
it. Literals and `match` arms in the body then need no casts. A `u8`
scrutinee matches `char` literal patterns, since every byte converts to the
`char` with the same value:

```silver
Vec<Vec<i64>> grid = text.line_slices()
    .map((s) => s.iter().map((c) => match c { '#': 1, _: 0 }).collect())
    .collect();
```

An untyped `(&x)` reads the value out of its argument: when the argument is a
reference to a Copy value, or a Copy value itself, `x` is a copy of that value.
A reference to a value that is not Copy stays borrowed, and a by-value argument
that is not Copy is rejected (write `(x)` to take it).

```silver
for [num, repr] in items.iter()
    .filter((&x) => x % 2 == 0)
    .map((&x) => [x, @format("{}", x)]) {
    @println("{} {}", num, repr);
}
```

`for [a, b] in ...` destructures each item like `let [a, b] = item;` at the top
of the body.

A lambda lists the outer locals that it uses, and how it holds each one, between
its parameters and `=>`:

| Capture | Meaning |
| --- | --- |
| `copy x` | a copy of the value, which the lambda only reads; the type has to copy |
| `move x` | the lambda owns the value, and `x` is empty afterwards, also for a number |
| `&x` | borrows `x` to read it |
| `&mut x` | borrows `x` to change it |

```silver
i64 step = 5;
i64 seen = 0;
i64 add(i64) = (x) [copy step, &mut seen] => { seen += x; return x + step; };
```

Using a local that is not in the list is an error that names the capture to
write. So are a capture that the body does not use, changing what `copy` or `&`
captured, and using `x` again after `move x`. Globals, functions, types and
`const` locals with a literal value need no capture. A lambda inside a lambda
captures from the outer one, which lists the local too.

While the lambda can still be called, `x` cannot be changed or moved after `&x`,
and not be used at all after `&mut x`. A lambda also keeps what the captured value
borrows: one that captures a struct with a reference in it keeps the reference's
target borrowed. Capturing never allocates. A lambda drops what it owns, also if it is
never called, and one that moves a capture out can be called once.

```silver
String text = String.from_str("silver");
i64 length() = () [&text] => text.len();
@println("length={}, text={}", length(), text);

String take() = () [move text] => move text;
String received = take();
```

A lambda without captures can be stored in a function pointer. A capturing
lambda has its own generated type, which a local declared as above or with `let` keeps.
A field, a parameter such as `i64(i64) f`, a `static` and an alias of a function type are
function pointers and have no room for the captures. Pass the lambda where a callable
bound is expected. Every std callback takes a callable bound
(iterator adapters and consumers, `Optional.map`/`and_then`,
`Result.map`/`map_err`/`and_then`, `Vec.sort_by_key`/`sort_by_keys`), so
capturing lambdas work there. An adapter that stores the lambda holds its
borrows for as long as the adapter is used:

```silver
i64 limit = 3;
i64 seen = 0;
i64 big = v.iter().filter((x) [&limit] => x > limit).map((x) [&mut seen] => { seen += 1; return x; }).sum();
let it = v.iter().map((x) [&limit] => x + limit);
limit = 4;          // error: `limit` is borrowed by the lambda inside `it`
i64 total = it.sum();
```

Untyped parameters are inferred from a function-type context or callable
bound; an untyped local lambda's parameters are not inferred from later calls,
and a parameter whose type depends on another argument (`fold`'s `Acc`) needs
a written type: `v.iter().fold(0, (i64 acc, i64 x) => acc + x)`.
Lambdas inside generic functions or impls are not supported yet. Map integration
is outside this change.

### Field Access & Indexing

```silver
f64 x = point.x;          // direct field access
Point* p_ptr = &point;
f64 y = p_ptr.y;          // auto-deref: equivalent to (*p_ptr).y
i32 item = arr[0];        // array/container index (may invoke __index_get)
arr[1] = 100;             // index write (may invoke __index_set)
```

Array, `Vec`, and `Slice` element access is checked in every build profile,
including optimized builds. Negative indices, indices at or beyond the length,
and access to empty containers abort before accessing memory. The compiler
rejects indexing a zero-length array at compile time. This includes
reads, writes, compound assignments, and checked element-pointer access.
`Vec.try_get` returns `None` instead. No existing method signatures change.
`Vec` and `Slice` index parameters remain `i64`; bounds checks apply after
argument conversion. Range-check wider integers before converting them to `i64`.
Raw-pointer indexing (including pointers returned by `as_ptr`/`as_mut_ptr`) is
explicitly unchecked; callers must ensure validity. Slice ranges retain their
clamping semantics, which differ from element indexing.

> **Note**: Fields on struct pointers and struct references can be directly accessed
> without dereferencing (`s.f` is the same as `*(s).f`).

### Control Flow Expressions

#### If-Else and `if let`

```silver
if (a > b) { return a; } else { return b; }

if let Some([lhs, rhs]) = body.split_once("->") {
    use_pair(lhs, rhs);
} else if let Some(rest) = body.strip_prefix("*") {
    use_rest(rest);
} else {
    fallback();
}
```

`if let Pat = expr { ... }` matches `expr` against `Pat`, binding pattern
names only inside the `then` block. It chains with `else if let`, `else if
(cond)`, and `else`. The header is unparenthesized (`if (let ...)` is
rejected), and the scrutinee runs up to the first top-level `{` — wrap a
struct-literal scrutinee in parentheses.

#### Loops

```silver
while (i < 10) { i += 1; }

for (i32 i = 0; i < 10; i += 1) {   // C-style for
    @println("i = {}", i);
}

for i in 0..10 {                     // exclusive range: 0..9
    @println("i = {}", i);
}

for i in 0..=10 {                    // inclusive range: 0..10
    @println("i = {}", i);
}

for i in (0..=10).reverse() {        // countdown: 10..0 (via std.range)
    @println("i = {}", i);
}

for item in container {              // for-in (lowers to IntoIterator+Iterator)
    @println("item = {}", item);
}
```

Outside a direct `for` header, `a..b` and `a..=b` produce copyable `Range<T>`
and `RangeInclusive<T>` values from `std.range` (imported automatically), with
`.reverse()`, `.contains(v)`, `.is_empty()`, and full `Iterator` adapter support.
A `for` loop with reversed constant bounds (like `for i in 5..1`) is a
compile-time error suggesting `.reverse()`.

#### Match

`match` evaluates an expression and selects an arm by pattern. It is an
**expression**: every arm yields a value of the same type.

```silver
enum Shape { Circle(f64); Rect(f64, f64); }

f64 area(Shape s) {
    return match s {
        Circle(r)  : 3.14159 * r * r,
        Rect(w, h) : w * h,
    };
}
```

Arm syntax is `pattern : value` separated by commas. Variant patterns use
just the variant name (`Circle(r)`, `None`) — the enum type is inferred from
the scrutinee. Patterns bind payload values (`r` in `Circle(r)`), and a
wildcard `_` arm can be used as a catch-all.

Tuple patterns destructure tuple payloads and tuple scrutinees, including
nested tuples and `_` wildcards (`Some([a, b])`, `Some([[a, b], _])`, `[x, y]`).
Non-Copy tuple payloads require `move` on the tuple as a whole (`Some(move [a, b])`;
per-element `Some([move a, move b])` is rejected). Guards are not supported on
tuple-destructuring arms.

Range patterns (`a..b` exclusive and `a..=b` inclusive) match integer types and
`char` (and `char` literals up to `U+00FF` on `u8`) in both `match` and `if let`.
Bounds may be literals, constants, or runtime expressions (`0..10`, `'a'..='z'`,
`lo..=hi`); empty or reversed constant range patterns (`5..5`, `5..1`, `5..=1`)
are compile-time errors.

A multi-statement match-arm block yields its final expression when that
expression omits a trailing `;`:

```silver
return match token {
    "oct" : {
        let n = parse_oct(arg);
        n * 2
    },
    "bksp" : 0,
    _ : -1,
};
```

Declarations, `return`/`break`/`continue`, and block-ended statements (`if`,
`while`, `for`, `defer`, nested `{ ... }`) remain statements rather than tail
expressions. Regular blocks outside `match` arms still require `;`.

String-literal patterns match `str` scrutinees (by `strcmp`) as well as any
non-enum type implementing `bool __eq(&self, str)` (such as `Slice<u8>` and
`String`). Matches with string-literal patterns require an unguarded `_` or
binding catch-all arm.

Numeric patterns may be negative. On an `f32` or `f64`, the arm patterns `nan`,
`inf` and `-inf` match those values; `nan` covers every NaN, so there is no
`-nan`. As a whole arm pattern on any other type they are errors. In
expressions and payload patterns `nan` and `inf` are ordinary names:

```silver
str kind(f64 x) {
    return match x { nan: "nan", -inf: "-inf", inf: "inf", -1.0: "minus one", _: "other" };
}
```

### Inline Assembly (`asm`)

```silver
asm("nop");

asm("syscall", [num, arg1]);   // string, operand list in [...]
```

The asm string is passed directly to LLVM inline assembly.  Operands are
positional — `{}` in the string has no special meaning.
### Macro Invocation Expressions

Builtin macros use `@name(...)` syntax:

```silver
@print("Value: {}", x);
@println("Formatted {} {}", val1, val2);
@eprintln("Error: {}", err_msg);
String formatted = @format("Coordinate: ({}, {})", point.x, point.y);

i64 struct_size = @size(Vector2);
i64 struct_align = @align(Vector2);
u64 obj_hash = @hash(my_object);

@memcpy(dst_ptr, src_ptr, bytes_count);
@memset(dst_ptr, 0, bytes_count);
@memmove(dst_ptr, src_ptr, bytes_count);
```

> **Note**: Only `@name(...)` syntax works.  `name!(...)` syntax is **not**
> parsed — the `!` token is only used as logical NOT.

`{}` placeholders dispatch through the `Display` trait (`void fmt(*self,
BufWriter* out)`). Types without a `Display` impl fall back to a comptime
debug expansion: structs print as `Name { field: value, ... }` and unit
enums print their variant name.

An enum gets its `Display` impl from `display` tags on its variants. The text is a
format string for the payload values, with one `{}` for each:

```silver
enum ConfigError {
    MissingKey(String) "display:no value for key '{}'";
    BadLine(i64, String) "display:line {}: {}";
    InvalidPort;                    // prints "InvalidPort"
    At(i64);                        // At(17) prints "At(17)"
}

@println("{}", ConfigError.BadLine(4, String.from_str("expected '='")));  // line 4: expected '='
```

One tag is enough for the whole enum to implement `Display`. Untagged variants
print their names exactly as declared. Payload values follow in parentheses,
separated by commas and spaces in declaration order. For custom formatting,
write `impl Display` instead of using tags. Formatting borrows the value, so
an error can still be matched afterwards.

---

## 6. Operator Precedence & Associativity

The order is C's:

| Priority | Operators | Associativity |
|---|---|---|
| 1 (highest) | `()` `[]` `.` | Left-to-Right |
| 2 | `+` `-` `!` `~` `*` `&` `move` `launch` `wait` `comptime` `(Type)` | Right-to-Left |
| 3 | `*` `/` `%` | Left-to-Right |
| 4 | `+` `-` | Left-to-Right |
| 5 | `<<` `>>` | Left-to-Right |
| 6 | `<` `>` `<=` `>=` `..` `..=` | Left-to-Right |
| 7 | `==` `!=` | Left-to-Right |
| 8 | `&` (bitwise) | Left-to-Right |
| 9 | `^` | Left-to-Right |
| 10 | `\|` | Left-to-Right |
| 11 | `&&` | Left-to-Right |
| 12 | `\|\|` | Left-to-Right |
| 13 | `? :` `v ? fallback` `=` `+=` `-=` `*=` `/=` `%=` `&=` `\|=` `^=` `<<=` `>>=` | Right-to-Left |

`flags & mask == 0` therefore means `flags & (mask == 0)`, which is a type error.
Write `(flags & mask) == 0`. There is no `::` operator.

---

## 7. Operator Overloading & Custom Protocols

Silver maps operators to double-underscore methods.  Implement these in `impl`
blocks or via standard traits from `std/ops.ag`.

| Operator | Method | Trait |
|---|---|---|
| `a + b` | `__add(Self, Other) -> Self` | `Add<A, B>` |
| `a - b` | `__sub(Self, Other) -> Self` | `Sub<A, B>` |
| `a * b` | `__mul(Self, Other) -> Self` | `Mul<A, B>` |
| `a / b` | `__div(Self, Other) -> Self` | `Div<A, B>` |
| `a % b` | `__mod(Self, Other) -> Self` | `Mod<A, B>` |
| `-a` | `__neg(Self) -> Self` | `Neg<A>` |
| `!a` | `__not(Self) -> Self` | — |
| `~a` | `__bitnot(Self) -> Self` | — |
| `a == b` | `__eq(Self, Self) -> bool` | `Eq<A>` |
| `a != b` | `__ne(Self, Self) -> bool` | `Ne<A>` |
| `a < b` | `__lt(Self, Self) -> bool` | `Lt<A>` |
| `a > b` | `__gt(Self, Self) -> bool` | `Gt<A>` |
| `a <= b` | `__le(Self, Self) -> bool` | `Le<A>` |
| `a >= b` | `__ge(Self, Self) -> bool` | `Ge<A>` |
| `a & b` | `__bitand(Self, Self) -> Self` | — |
| `a \| b` | `__bitor(Self, Self) -> Self` | — |
| `a ^ b` | `__bitxor(Self, Self) -> Self` | — |
| `a << b` | `__shl(Self, Shift) -> Self` | — |
| `a >> b` | `__shr(Self, Shift) -> Self` | — |
| `c[i]` (read) | `__index_get(Self*, i64) -> Item` | `IndexedAccess<Container>` |
| `c[i] = v` (write) | `__index_set(Self*, i64, Item)` | `IndexedAccess<Container>` |
| `Target(a)` | `cast Target(Self)`, `cast Result<Target, E>(Self)` | Custom `cast` block |

A method outside of these traits can return another type than `Self`, which is
then the type of the expression. In a generic body, `x + x` on a `T` is a `T`, so
a call with a type whose `+` returns something else is an error:

```silver
struct Money { i64 cents; }
impl Money { i64 __add(&self, Money o) { return self.cents + o.cents; } }

T twice<T{Copy}>(T x) { return x + x; }

Money m = { .cents = 5 };
i64 cents = (m + m) * 2;   // 20
twice(m);                  // error: '+' on 'Money' returns 'i64', not 'Money'
```

### Iterator Protocol

`for item in container` lowers to the `IntoIterator` and `Iterator` protocol:

For `Vec<T>`, `for item in values` consumes the vector, while
`for item in &values` and `for item in values.iter()` borrow its storage.
Borrowed iteration preserves the vector's contents. A local `Vec<T>*` used
as the iterable also remains usable after the loop.

```silver
struct RangeIter {
    i32 current;
    i32 end;
}

impl Iterator<RangeIter> for RangeIter {
    type Item = i32;
    Optional<i32> next(RangeIter* self) {
        if (self.current < self.end) {
            Optional<i32> res = Optional<i32>.some(self.current);
            self.current += 1;
            return res;
        }
        return Optional<i32>.none();
    }
}
```

Every standard-library iterator implements `IntoIterator` (returning `self`),
so `for` loops accept iterator expressions directly (such as
`text.split_slices(" ")` or `text.split_whitespace()`). Arrays and tuples
whose elements share one type iterate through their `Slice<T>` view (see
"Arrays, tuples, and slices"). Using any other type in
`for ... in` requires an `IntoIterator` implementation (whose `into_iter`
returns its `IntoIter` associated type — either `Self` or another iterator
type). For example, `RangeIter` can return `self`:

```silver
impl IntoIterator for RangeIter {
    type Item = i32;
    type IntoIter = RangeIter;
    RangeIter into_iter(self) { return self; }
}
```

Every `Iterator` also gets adapter and consumer methods from the trait's
default bodies in `std/iter.ag`, so iterators chain:

```silver
bool is_even(&i64 x) { return x % 2 == 0; }
i64 square(i64 x) { return x * x; }

i64 total = values.iter().filter(is_even).map(square).sum();
Vec<i64> firsts = values.iter().take(3).collect();
```

Adapters (`map`, `filter`, `filter_map`, `enumerate`, `zip`, `chain`,
`take`, `skip`, `step_by`, `take_while`, `skip_while`) take the iterator by
value and return a new one that a `for` loop also accepts. Consumers
(`count`, `sum`, `product`, `fold`, `reduce`, `min`, `max`, `min_by`,
`max_by`, `find`, `position`, `any`, `all`, `last`, `nth`, `for_each`,
`collect`) take it by value too. Callbacks take callable bounds, so a named
function or any lambda with the right signature works, including one that
captures locals (one that moves a capture out is rejected). `filter`, `find`, `position`,
`take_while` and `skip_while` borrow each element (`bool(&Item)`), so they
work on owned elements. `enumerate` yields `[i64, Item]` tuples (index,
element). `zip` pairs this iterator with another of any item type, yielding
`[A, B]` tuples; `zip3` and `zip4` take two or three more iterators and yield
`[A, B, C]` and `[A, B, C, D]`, and nesting `zip` reaches further. A `for`
loop destructures these tuples directly: `for [i, x] in v.iter().enumerate()`,
`for [a, b] in xs.iter().zip(ys.iter())`. `sum` and `product` exist for numeric items and `min` and `max` for items
with a `Compare` impl.

---

## 8. Memory Management & Ownership Model

Silver uses explicit moves and compiler-generated initialization state to
control cleanup of local owned values.

### Core Memory Rules

1. **RAII with auto field drops**: The compiler automatically drops struct
   fields that implement `Drop`, after the struct's own `drop()` method returns.
   `drop()` methods should **not** explicitly call `drop()` on fields — doing so
   causes a double-drop.  `drop()` is for cleaning up non-field resources
   (pointers, file descriptors).

2. **Move semantics**: `move x` marks the source place uninitialized. At scope
   exit, cleanup skips moved or uninitialized places. A partially initialized
   struct cleans only its initialized descendants. Its own `Drop` method runs
   only after every required field is initialized, including scalar fields.

3. **Borrows are enforced, raw pointers are not**: A parameter of type
   `&T` or `&mut T` is a borrow origin, and so is a `str`.  The escape checker
   proves that any reference or view a function returns derives only from its
   parameters or
   from independent data (globals, heap values, raw-pointer pointees);
   returning a reference to a local is a compile error, as is storing a
   reference to a local into a global.  Raw pointers (`T*`, `const T*`,
   `mut T*`) create no borrow constraints and are never automatically
   dropped — they are non-owning escape hatches for FFI and address
   arithmetic.

4. **Defer stack**: `defer` statements execute in **LIFO** order at scope exit,
   including before `return`.

### 8.1 Copy, Move and Place Granularity

`TypeProperties {is_copy, needs_drop}` is the single source of truth:

- **Copy** (bitwise, `copy_from` — no invalidation): primitives (`bool`, `i8`/`i16`/`i32`/`i64`/`u8`…/`f32`/`f64`/`char`), raw pointers (`T*`), and structs/enums without a `Drop` implementation whose every field/variant payload is Copy. `T x = y` copies.
- **Move** (destructive, `move_out` — invalidates source): `String`, `Vec<T>`, `HashMap<K,V>`, `HashSet<K>`, `Deque<T>`, `Box<T>`, `Rc<T>`, `File`, etc., any type with its own `Drop` implementation (even when every field is Copy), and any struct containing them. Write `T x = move y`, `x = move y`, `f(move y)` and `{ .f = move y }`, or `y.clone()` to keep `y` if its type implements `Clone`. Leaving the word out is an error that suggests the one that fits. Only `return y`, the receiver of a consuming method such as `y.unwrap()`, `y ? other` and `for a in y` move `y` without it. A global cannot be moved: clone or borrow it.

```silver
String a = String.from_str("hello");
String b = move a;     // `a` is uninitialized after
String c = b.clone();  // `b` stays live
i64 x = 42;
i64 y = x;             // copy, `x` stays live
```

`Clone` is in `std.clone`, and the compiler never calls it. Scalars, `str`,
`String`, `Rc`, `Arc`, and `Vec`, `Deque`, `HashMap`, `HashSet`, `Box`,
`Optional` and `Result` of types with a clone implement it. Add it to your own:

```silver
import std.clone;

struct User { String name; i64 id; }

impl Clone for User {
    User clone(&self) { return { .name = self.name.clone(), .id = self.id }; }
}
```

Moves are field-granular via `Place {local, projections}` with `is_prefix_of`/`overlaps`:

An owned field cannot be consumed while any containing value has its own
`Drop` implementation. This includes explicit moves, implicit transfers,
by-value calls, returns, and explicit field drops. The containing destructor
must retain its owned fields. Move the whole containing value instead, or
borrow the field. Copy fields can still be copied from a value with `Drop`.

```silver
struct Zoo { String cage; String keeper; }
Zoo zoo;
zoo.cage = String.from_str("a");
zoo.keeper = String.from_str("b");
String cage = move zoo.cage; // moves only `zoo.cage`; `zoo.keeper` stays live
zoo.cage = String.from_str("c"); // reinit — `zoo.cage` is live again
// move zoo  would invalidate both fields; `zoo.cage` vs `zoo.keeper` are disjoint
```

An element of a fixed-size array is an `Index` place. Moving `a[i]` out
empties that element until it is reassigned. Constant indices are separate places.
A variable index may be any of them, so after `move a[i]` no element can be used
until `a[i]` is assigned again through the same unchanged variable or constant
index, or the whole array is assigned. Assigning through a different variable or
a computed expression such as `a[i + 1]` does not establish a refill.

```silver
String a[2];
a[0] = String.from_str("a");
a[1] = String.from_str("b");
String s = move a[0];          // `a[1]` is still usable
a[0] = String.from_str("c");   // reinitialize before using `a[0]` or `a`
```

A heap container (`Vec<T>`, `Slice<T>`, or any type with `__index_get`)
still owns its elements, so a non-Copy element cannot be moved out by
indexing: `move v[i]` and `T x = v[i]` are rejected. Use `v.take(i)`,
`v.pop()`, `v.swap_remove(i)`, or borrow the element.

Accessors that return a copy of an element (`get`, `try_get`, `iter`,
`Slice.iter`, `for x in &v`, `HashMap.get`, `values`, `peek`, `front`, a lock
guard's `get`)
live in `impl<T{Copy}>` blocks. For a non-Copy element, borrow it with
`get_ref` or `get_mut`, or take it out. Iterating `for x in v` consumes `v`
and moves each element out; `v` is left empty and stays usable.

### 8.2 Moves Across Control Flow

Each path through a function carries its own record of which places hold a
value. Where paths meet, after an `if`, a `match`, a `&&` or `||`, a loop, a
`break`, or a `continue`, a place holds a value only if it holds one on every
incoming path. Using a place that a move emptied on any incoming path is an
error:

```silver
String s = String.from_str("x");
while (more()) {
    if (done()) { consume(move s); break; }  // leaves the loop with `s` empty
}
print(&s);                                   // error: use of possibly moved value 's'
```

A loop is checked until its state stops changing, so a move late in the body
reaches the next iteration's start, and a move in a `while` condition repeats
on every test. A `defer` runs when its scope exits, on the fall-through path
and on every `return`, `break`, or `continue` that leaves the scope, and is
checked against the state at each exit. A block that yields a value, such as
a `match` arm `{ ...; leaf; }`, hands `leaf` out before its defers run, so a
defer in that block cannot consume it. Code after a `return`, `break`,
`continue`, or a call that never returns is unreachable and is not checked.

A conditional expression moves only the arm it takes: in
`Token t = ready ? a : make();`, `a` is moved when `ready` is true and still
owned when it is false, so a later use of `a` is a use of a possibly moved
value. A `match` arm moves its result the same way. Both rules hold whatever
the result is used for, as in `keep(ready ? a : make())` or
`(ready ? a : make()).id`. `r ? fallback` consumes an owned `r`. In a
`match`, a `move` binding owns its payload for the arm and can be moved on; the scrutinee no longer
owns that payload. A guard that fails falls through to the next arm with
the scrutinee intact.

Passing a `Vec<T>` or an array to a `Slice<T>` parameter lends a view; the
caller keeps the container and its elements.

A temporary that owns a resource, such as the result of `make()` in
`make().id` or of a `match` or `?` fallback whose field or method is used,
lives like an unnamed local: it drops once when its enclosing
block exits, on every exit path, and a loop body drops its temporaries on
each pass.

A local declared without a value starts as zeroed storage. It must be assigned
on every path before it is read or moved, unless part of it is assigned: the
unassigned fields of a value built field by field keep their zero value. A
whole array of owned elements needs every element assigned before it, or a
struct that holds it, is read or moved; a read of another field of that struct
is unaffected. The same goes for a reference, which cannot be null, and for an
enum without a variant numbered 0. A global or `static` of such a type needs an
initializer. A
method that takes `*self` or `&mut self`, `&mut x`, and `&x` or an array passed
as a `T*`, may initialize the storage in place, so `Vec<i64> v; v.push(1);`
and `u8 buf[64]; read(fd, buf, 64);` are accepted. Such a borrow of a value that
was moved out is still rejected.

A reference does not own its value, so a bare `*view` or `view.field` that owns
a resource cannot be passed by value, stored, returned or matched with a `move`
binding: the owner would drop it again. Through `&mut`, `move *view` takes the
value, and every path has to assign `*view` again before the function returns.
To take a value for good, use a by-value parameter. Through `&`, clone it or pass the
reference on. A user-defined cast only reads its operand. Raw
pointers are not checked.

Borrow origins interact with places: `&x` vs `move x` conflicts; `&x.a` vs `move x.b` is allowed (disjoint fields); `&mut x.a` vs `move x.a` conflicts.
All elements count as one, so `v[1] = 5` conflicts with a `&v[0]` that is used later.

Using a `&mut` is a use of what it refers to, so `x.push(2)` through `&mut Vec<i64> x`
conflicts with a view such as `x.get_ref(0)` that is used later. `y = x` and `f(x)` borrow
`*x` again: `x` can be used once `y`, or what `f` returned, is no longer in use.
A struct, tuple or array that holds a `&mut` is not copied: write `move h` to hand it
over. Nothing can be written through a `&mut` that is reached through a `&`.

Direct assignment to a local owned place drops its initialized old value before
storing the replacement, then updates the containing value's initialization
state. An empty field has no old value to drop. Reinitializing a moved field
restores its subtree without changing initialized siblings.

This state belongs to local owners and their inline fields and fixed elements.
Codegen carries a data pointer and projected owner-state pointer in internal
references. Reborrows, stored references, returned references and indirect calls
preserve that state. Assignment through a mutable borrow drops an initialized
old value, stores the replacement and updates the original owner's state.
Raw-pointer stores do not acquire owner state; their callers manage pointee
initialization and cleanup. Heap elements use their container's mutation and
initialized-length contracts.

Extern-C `&T` and `&mut T` signatures retain their thin-pointer ABI. Adapters also
preserve thin C callback signatures. Internally, a function value whose signature
requires reference adaptation carries internal and foreign entry points. A
reference arriving from C denotes initialized foreign storage; it cannot transfer
ownership by moving out, because C supplies no owner-state capability. A value
passed through a tracked reference must be fully initialized before that reference
crosses into C; a failed initialization guard traps before the foreign call.
Raw-pointer APIs retain their explicit initialization contract. Types
containing internal reference or adapted function values have Silver layouts;
use raw pointers and C-compatible fields for shared foreign records. AGM modules
compiled with the old internal reference ABI must be rebuilt.

## 9. Concurrency & Threading

Threads are 1:1 OS threads running on the pure-Silver static runtime
(no libc; `--static-runtime` is the default and only mode).

### Launching Tasks

`launch f(args...)` spawns a thread that calls `f`, returning a `Task<T>`
handle where `T` is `f`'s return type. By-value arguments are **moved** into
the child thread.

```silver
Task<i64> t = launch compute(21);   // Task<i64>: the callee's return type
Task<void> u = launch worker();     // void tasks are fine
```

Joining is explicit, and consumes the handle:

```silver
i64 r = wait t;          // join, move out the result, consume the handle
defer wait t;            // join on every exit path of the scope
```

A second `wait` on the same handle is a move error, whether a variable, a field or
an array element holds it. A global keeps its value, so keep shared tasks in a
global `Vec<Task<T>>` and `wait` for what `pop()` returns.

`launch` fails when the 64-slot thread registry is full or the OS cannot
create the thread. `t.started()` reports whether the thread was created
without consuming the handle; `wait` on a task that never started aborts the
process, because there is no result to return:

```silver
Task<void> t = launch serve(&listener);
if (!t.started()) {
    serve(&listener);   // fall back to running on this thread
}
```

`started()` is the only method of `Task`. A task whose arguments
are all moved is **detached** when its handle is dropped unwaited: the
thread keeps running and is reaped by the exit-time join-all.

The result type `T` need not be `Send`: `wait` joins the worker before exposing
the result to the caller.

### Borrowed launch

When the callee takes a `&T` or `&mut T` parameter, the launch passes a
reference to the launcher's local instead of moving it. Threads can share
state without globals or wrapper types:

```silver
void add(&shared i64 total, i64 amount) {
    lock total { total += amount; }
}

i32 main() {
    shared i64 total = 0;
    Task<void> a = launch add(&total, 5);
    Task<void> b = launch add(&total, 7);
    wait a;
    wait b;
    i64 result = 0;
    lock total { result = total; }
    return i32.low_bits(result);   // 12
}
```

The compiler joins a borrowing task before its borrows end:

- It must initialize a local `Task` (`Task<T> t = launch f(&x);`), be
  pushed into a local `Vec<Task<T>>` (below), or be waited directly
  (`wait launch f(&x)`). The local cannot be returned,
  moved, passed by value or stored; only `wait t` or `defer wait t` consume
  it, and `t.started()` reads it.
- An unwaited borrowing task is joined when its local leaves scope,
  including on an early `return`. Its result is dropped there.
- Until the join, each `&x` is a shared loan and each `&mut x` a mutable
  loan on `x`. The launcher cannot assign, move or `drop()` `x`, and a
  `&mut x` excludes every other use of `x`, including a second launch. A
  `wait t;` statement in the task's own block ends the loans; a `wait`
  inside a condition does not. When a task's loan blocks a change, the error suggests
  the two ways to let several threads change the place, a `shared` value
  changed inside `lock`, or an atomic such as `AtomicI64` passed as `&x`, and
  leaves the choice to you.
- A reference parameter can be forwarded: `launch f(r)` with a `&T` or
  `&mut T` variable `r` keeps `r`'s loans until the join.
- The argument for a reference parameter must be `&place`, `&mut place` or
  a reference variable. A plain local (`launch f(x)`) is rejected rather
  than borrowed implicitly: declare it `shared`, or move it into the task
  through a by-value parameter. A call that returns a reference is
  rejected too.
- A borrowing launch can also be pushed into a local `Vec<Task<T>>`, for a
  worker pool. The vector's drop joins its tasks, so it must be declared
  after everything they borrow. Another type with a `push` method may not
  join what it holds, so it cannot take a borrowing launch. Its tasks may run at once, so they borrow
  only with `&`, and the borrowed places stay read-only from the
  collection's declaration to the end of its scope. Use the collection only
  through `push`, `len`, `is_empty`, `clear` and `drop`, or `wait` on `pop`,
  `take`, `swap_remove` or `get`:

  ```silver
  i64 total = 0;
  {
      Vec<Task<i64>> pool = Vec<Task<i64>>.new();
      for (i64 i = 0; i < 4; i += 1) {
          pool.push(launch sum(&data));
      }
      while (pool.len() > 0) {
          total += wait pool.pop();
      }
  }
  ```

A thread that must outlive the function that launched it cannot borrow;
move owned values into it, or share them through `Arc<T>`.

### Shared values and `lock`

`shared T` declares a value that several threads change. Its type is
`Mutex<T>` from `std.sync`, and a declaration's initializer is a plain `T`:

```silver
import std.sync;

shared i64 total = 0;                    // Mutex<i64> total = Mutex<i64>.new(0);
shared Vec<i64> seen = Vec<i64>.new();
```

`shared` declares locals, struct fields, and reference parameters
(`&shared i64 total`). It applies to the type name it precedes, so
`shared i64*` is a pointer to a shared `i64` (`Mutex<i64>*`), like
`&shared i64`; a shared pointer is written `Mutex<i64*>`.
`lock x { ... }` is the way to read or
change the value. Inside the block `x` names the value itself, a `T`, and
the lock is held until the block ends:

```silver
void add(&shared i64 total, i64 amount) {
    lock total { total += amount; }
}
```

The lock is released on every exit from the block: its end, `return`,
`break` and `continue`. To lock a place that is not a plain name, name the
value with `as`:

```silver
struct Limiter {
    shared i64 hits;
    i64 limit;
}

impl Limiter {
    bool accept(&self) {
        lock self.hits as hits {
            if (hits >= self.limit) { return false; }   // unlocks, then returns
            hits += 1;
        }
        return true;
    }
}
```

`lock` also takes a `Mutex<T>` written out, a reference to one, or a pointer
to one (`lock state.get() as count { ... }` for an `Arc<Mutex<i64>>`).
`m.lock()` still returns a `Guard<T>` for code that holds a lock across
statements that a block cannot express.

The compiler rejects the mistakes it can see:

- Using a shared value outside a lock: `` `total` is shared between threads:
  read or change it inside `lock total { ... }` ``.
- Locking a value that is not shared: `` `count` is `i64`, not shared:
  declare it `shared i64` to lock it ``.
- Locking the same place again inside its own lock block, which would
  deadlock, and declaring another `x` inside `lock x`.
- Moving the value, or an owned field or element of it, out of the block:
  `` cannot move 'seen' out of its lock block: the shared value still owns
  it; clone it instead ``.
- Moving, dropping, or overwriting the place the block locks while the block
  runs, such as `state` in `lock state.get() as count { ... }`: the lock
  points into it. `` cannot drop 'state' inside a lock block on it: the lock
  guard points into it ``.
- A place that is not a plain name without `as name`.

Two rules are not checked. A reference to the value taken inside the block
must not outlive it, because the lock no longer protects the value. And
threads that hold two locks at once must take them in the same order, or
they can deadlock.

`lock` is a statement, not an expression. Editors show a shared value's
type as `Mutex<T>`; an `as` name is a declaration of its own.

### Send gate

Every value that crosses the thread boundary must be **Send**: a by-value
argument itself, and the pointee of a borrowed argument. Silver has no
unsynchronized shared mutation outside raw pointers, so a value that may be
moved to another thread may also be shared with it. The check is a
structural field walk:

- **Send**: primitives (`i64`, `str`, `bool`, …), function values, `Task<T>`
  handles, arrays, `Optional<T>`, tuples; owned containers (`Vec<T>`,
  `Box<T>`, `Arc<T>`, `String`, `Bytes`, `HashMap<K, V>`) iff their owned
  type arguments are Send; structs/enums whose fields/variant payloads are
  all Send (generic parameters substituted from the instantiation).
- **Not Send** (compile error at the launch site): `Rc<T>` (shared,
  non-atomic refcount), `Guard<T>`, raw pointers (`T*`),
  slices, references stored in a by-value argument, and any struct holding
  a raw pointer that is not marked `#[safe]`. `&x` passed to a `T*`
  parameter is a raw pointer.

A struct whose raw pointers are synchronized by its own locks or atomics can
be marked `#[safe]`: its author vouches that it may be moved to and shared
with other threads, and the compiler does not inspect its fields. Like
`Vec<T>` or `Arc<T>`, a generic `#[safe]` struct is still Send only when its
type arguments are. The compiler cannot check the promise, so name the lock
or atomic that protects each pointer in the struct's doc comment:

```silver
/// `items` is read and written only while `lock` is held.
#[safe]
struct Inbox {
    Vec<Message>* items;
    RawMutex lock;
}
```

### Synchronization primitives

Every operation that may run on several threads at once takes `&self`, so
threads share a primitive through `&T`. Teardown such as `Channel.destroy`
still needs exclusive access.

- **`Mutex<T>`** + **`Guard<T>`** (RAII): `shared T` spells a `Mutex<T>`,
  and `lock m { ... }` locks it for a block. `m.lock()` returns a guard granting
  access to the value (`get`/`set`/`get_ptr`) and unlocking the underlying
  `RawMutex` when the guard drops — at scope exit, on early return, or when
  moved.  A zero-initialized global `Mutex<T>` is a valid unlocked mutex
  holding a zero value. Do not move a mutex while a guard is alive.
- **`RawMutex`**: the low-level futex lock (`lock`/`unlock`/`try_lock`)
  underneath `Mutex<T>` and `Channel<T>`.
- **`RwLock<T>`**: `read()` and `write()` return RAII guards for shared or
  exclusive access.
- **`Condvar`**: `wait_on(&mu)` releases a held `RawMutex`, sleeps, and
  re-acquires it; `notify_one`/`notify_all` wake waiters. Re-check the
  awaited condition in a loop.
- **`Channel<T>`**: thread-safe FIFO with unbounded (`Channel<T>.new()`) and
  bounded (`Channel<T>.bounded(cap)`) modes. `send(T)` moves a value into the
  queue; bounded sends block when the queue is full. `recv()` blocks until it
  can return `Some(value)`, or until a closed, drained channel returns `None`.
  `send()` returns false if the channel is closed. `close()` wakes blocked
  senders and receivers. Call `destroy()` after use to drop queued values and
  free the queue buffer.
- **`WaitGroup`**: `add(n)` / `done()` / `wait_all()` — a counter that
  blocks `wait_all()` until `done()` brings it to zero.
- **`Arc<T>`** (`std.mem.arc`): atomically reference-counted shared
  ownership. Handles may be cloned and dropped on any thread; the last drop
  destroys the value once. Arc shares the value read-only; wrap mutable
  state as `Arc<Mutex<T>>`.
- **Atomics**: the `__atomic_*` intrinsic layer (`__atomic_load_i64`,
  `__atomic_fetch_add_i64`, …) wrapped by `std.atomic` value types
  (`AtomicI8`/`AtomicI32`/`AtomicI64`/`AtomicBool`).

All futex-based primitives are seq_cst by default.

### Runtime model

- Threads are 1:1 OS threads registered in a fixed-size (64-slot) registry;
  a detached task keeps its slot until a waiter or the exit-time join-all
  reaps it. A launch that finds no free slot yields a task whose
  `started()` is false.
- A `Task` can be stored in a collection. It is not Copy, so `Vec.get` on a
  `Vec<Task<T>>` is rejected. Move handles out with `pop`, `take` or
  `swap_remove`. Waiting one task from two threads at once is not supported.
- The runtime entry (`std.sys.entry`) is imported automatically and provides
  `_start`; every binary links statically against the pure-Silver runtime —
  there is no libc, and `--dynamic-runtime` no longer exists.

### Compute kernels

Mark a top-level function with `#[kernel]` to define an SPMD compute kernel
that executes across every coordinate of a `D`-dimensional index space
(`D >= 1`) on CPU (`std.kernel`) or CUDA (`std.kernel.cuda`). The first
parameter is `Kernel<D>`; the remaining parameters are `Input<T, R>` gather
views, `Output<T, D>` views, `Accum<T, R>` accumulators, and pointer-free `Copy`
uniforms.

```silver
import std.kernel;

#[kernel]
f32 scale<const i64 D>(Kernel<D> k, Input<f32, D> src, f32 gain) {
    return src[k] * gain;
}

i32 main() {
    let dev = Device.cpu();
    let x = Tensor<f32, 2>.full({ 2, 3 }, 4.0);
    let y = scale(&dev, &x, 0.5);        // aborts with a shape report on failure
    let r = try_scale(&dev, &x, 0.5);    // Result<Tensor<f32, 2>, KernelError>
    return y[{ 0, 0 }] == 2.0 && r.is_ok() ? 0 : 1;
}
```

A compute kernel either returns one element (producing a new `Tensor<T, D>`) or
returns `void` and writes through `Output<T, D>` parameters (`dst[k] = value`).
Writes follow an owner-computes discipline (each invocation writes only its own
`k`). An `Accum<T, R>` takes `add`, `min` or `max` at any position instead, as in
`bins.add({ src[k] }, 1)`. Views cannot escape or expose `.data`, and device
portability is checked at compile time even on CPU. See
[the compute kernel specification](docs/spec/kernels.md) for the rules and
[the kernel guide](docs/kernels.md) for tensors, CUDA, transforms, reductions,
arithmetic, and linear algebra.

---

## 10. Standard Library & Patterns

### Error Handling

Handle a `Result` before continuing, return it to the caller, or bind it.
A bare `save();` is an error if `save` returns a `Result`. The same rule applies
to `wait task;`, loop increments and unused match arms. Use `let _ = save();`
only when both outcomes can safely be ignored. Each `let _` holds its value
until the block ends. You can repeat it, but cannot read the value through `_`.

**Migration for `stmt.expr` and `decl.var`.** Replace a bare `save();` with
`return save();` when the caller expects the same result, or check the error
locally with `if (save().is_err()) { return 1; }`. When cleanup must preserve
an earlier error, write `let _ = try_close(fd);`. Give an old `let _` binding
a name if you need to refer to it later.

Silver uses explicit return values for recoverable failures. `Optional<T>` and
`Result<T, E>` are payload enums; inspect them with `match` or their predicate
methods before extracting a value. There is no exception mechanism.

| Type | Module | Representation |
|---|---|---|
| `Optional<T>` | `std.optional` | `None` or `Some(T)` |
| `Result<T, E>` | `std.result` | `Ok(T)` or `Err(E)` |
| `Error` | `std.error` | `i64 code`, borrowed `str message` |

Typed syscall wrappers in `std.sys.result` return `Result<i64, Error>`.
Their error codes are positive errno values.

`Optional.is_some()` / `is_none()` and `Result.is_ok()` / `is_err()` borrow the
container. `unwrap()`, `unwrap_err()`, and `unwrap_or(fallback)` consume it and
transfer the selected value. `unwrap()` and `unwrap_err()` abort when called
on the wrong variant. `Result.get_error()` is a consuming alias for
`unwrap_err()` and aborts on `Ok(T)`.

The `value ? fallback` operator also selects a fallback when an `Optional` or
`Result` has no success value; it does not propagate errors to the caller. A
pointer on the left gives itself unless it is null.

`map` and `and_then` consume `Optional` or `Result` and call a function only
on the success/present variant. `Result.map_err` transforms only the error.
Payloads move into callbacks; unselected variants pass through unchanged.
See [stdlib contracts](docs/stdlib-contracts.md) for signatures and examples.

Unrecoverable errors call `abort()` from `std.mem.memory`.

### Output

| Mechanism | How |
|---|---|
| `@print`, `@println`, `@eprintln` | Compiler builtin macro with `{}` formatting. Preferred. |
| `println(str)`, `eprintln(str)` | Plain functions in `std.io`, single NUL-terminated string. |

Formatting `String` preserves its full byte length, including embedded NULs.
Formatting `str` stops at NUL. Character formatting writes UTF-8, replacing
invalid Unicode scalars with U+FFFD. `BufWriter.write_u8` writes a raw byte.

### Checked conversions and hardware DMA

`T(value)` gives a `Result<T, CastError>` where the value may not fit. Implicit
conversions never narrow (see "Implicit conversions").

On Linux, `std.dma.DmaBuffer` owns a DMA-BUF descriptor, supports explicit
DMA-heap allocation and fd import, and brackets scoped CPU access with kernel
coherency ioctls. Device submission and fence waits remain driver-specific.
See [stdlib contracts](docs/stdlib-contracts.md) for ownership and error behavior.

### Building strings

`String.push_display(&value)` appends the `Display` representation of a borrowed
value. It calls the formatter once and leaves the source value available to the
caller. Custom types use the same `Display` implementation as `{}` formatting.
For signed decimal integers, `String.from_i64(value)` constructs a new string.

```silver
import std.string;

i32 main() {
    String message = String.from_str("count=");
    i64 count = 42;
    message.push_display(&count);
    return message.equals("count=42") && count == 42 ? 0 : 1;
}
```

The append preserves the bytes emitted by the formatter, including embedded NUL
bytes. Use `len()` and `as_slice()` for byte content; `to_str()` exposes a
NUL-terminated view. Formatting may allocate when its output exceeds the scratch
buffer or the destination's remaining capacity.

### Borrowing and comparing sequences

`AsSlice<T>` in `std.slice` provides `Slice<T> as_slice(&self)` for generic
borrowers. Vec, Slice, String, and Bytes implement it. Slice, Vec, and Bytes
support content equality and lexicographic comparison through the operator
traits. Ordering requires an element `Compare` implementation. See
[the sequence API](docs/stdlib-sequences.md) for ownership, examples, and hashing
limits.

### Memory Allocation

The allocator (`std.mem.alloc`) provides three tiers:

1. **Libc shims**: `malloc`, `calloc`, `realloc`, `free` — for compatibility.
2. **Frozen C-ABI**: `silver_rt_alloc`, `silver_rt_realloc`, etc.
3. **Typed generic**: `alloc<T>()`, `alloc<T>(count)` — aborts on OOM. Preferred.

### Receiver Convention

| Receiver form | Meaning |
|---|---|
| `&self` / `&mut self` | Shared or mutable borrow of caller-owned state; the borrow is escape-checked |
| `*self` | Raw-pointer receiver; creates no borrow constraint |
| `self` | By-value receiver; follows normal copy or move rules |
| `T* self` | Explicit raw-pointer parameter form |

Constructors return by value: `Vec<T> new() { ... return move v; }`.
Prefer `&T`/`&mut T` receivers for methods that inspect or mutate
caller-owned state; keep `T*` for methods whose state lives on the heap or
behind an FFI boundary.

### Test Framework

```silver
import std.test;

i32 main() {
    test_start("My Tests");
    assert_true(1 + 1 == 2, "basic arithmetic");
    assert_eq_i64(42, answer(), "answer check");
    return done();  // returns failure count
}
```

See `std/test.ag` for: `assert_true`, `assert_false`, `check`, `assert_eq_i64`,
`assert_eq_i32`, `assert_eq_str`, `done`.
