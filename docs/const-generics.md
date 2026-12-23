# Const generics for stage0

**Stage0 feature. Stage1 deferred.** The [support table](#compiler-support)
tracks implementation coverage and [current limits](#current-limits).
The [syntax reference](../SYNTAX.md#const-generics-stage0) shows a small
working example.

A generic parameter determines whether its argument is a
[type or a value](#generic-argument-expressions). A value must be known
[at the point of use](#constant-propagation-at-the-point-of-use).
Function parameters can infer [trailing const arguments](#omitted-trailing-const-arguments)
or [individual arguments marked with `_`](#skipping-generic-arguments).
The [built-in `Array<T, N>`](#the-built-in-array-type) and `T[N]` name
the same type.

[Inline vectors](#vectors-and-initialized-storage) and
[multidimensional kernels](#multidimensional-kernels) illustrate how
libraries could use these rules. Their APIs remain separate design work.

## A length that the compiler can infer

A const parameter binds a typed value when the compiler specializes a generic
declaration. In `Block<f64, 1024>`, `T` is the type `f64` and `N` is the
`i64` value `1024`. The block stores 1,024 elements inline. It needs no
length field, and a call needs no extra argument for `N`.

```silver
struct Block<T, const i64 N> {
	T data[N];
}

i64 length<T, const i64 N>(&Block<T, N> _block) {
	return N;
}

i32 main() {
	Block<i32, 3> block = { .data = { 4, 5, 6 } };
	return length(&block) == 3 ? 0 : 1;
}
```

The caller supplies one borrow. The compiler infers `T = i32` and `N = 3`
from its type. The specialized body returns the constant `3`. A block of
four elements selects a different instance even though both calls return
`i64`.

## Language rules

### Declarations

Functions, structs, enums, and impls can declare `const Type name` alongside
type parameters. Each const parameter binds one typed value. Variadic
parameters and defaults for const parameters are outside this specification.

### Generic argument expressions

Each generic argument is a **type expression** or a **value expression**.
The corresponding parameter determines which kind is required. Arguments
follow declaration order in type applications and explicit function calls.
For example, in `length<i32, 3>(&block)`, `i32` supplies the type parameter
`T`, and `3` supplies the value parameter `const i64 N`.

```text
generic_argument_list = "<" generic_argument ("," generic_argument)* ">"
generic_argument      = type_expression | value_expression | "_"
```

Use Silver's existing type and expression grammars. A type expression must
resolve to a type that satisfies the parameter's bounds. A value expression
must produce an [eligible value](#eligible-values) of the parameter's declared
type. The [`_` placeholder](#skipping-generic-arguments) requests inference
where permitted.

Value expressions need no enclosing parentheses or `comptime` marker.

| Use | Result |
| --- | --- |
| `Block<f64, 1024>` | Bind `N` to the `i64` value `1024`. |
| `Block<f64, 512 * 2>` | Reuse the same instance. |
| `Block<f64, KERNEL_SIZE>` | Reuse it when `const i32 KERNEL_SIZE = 1024;` is in scope. |
| `Block<[i32, i32], shape.width>` | Use a tuple type and the value of a field. |
| `Block<Vec<u8>, dims[0]>` | Use a nested generic type and an indexed value. |
| `Block<f64, wide ? 1024 : 512>` | Select a length using a boolean condition. |
| `Block<u8, @size(f64)>` | Use the target's size of `f64` in bytes. |
| `Block<f64, tile_width()>` | Accept the call only if Silver can evaluate it at compile time. |
| `Block<f64, i32>` | Reject a type in a value position. |
| `Block<1024, f64>` | Reject a value in a type position. |
| `Block<f64, n>` | Use the value stage0 proves for `n` here. Reject the use if the value is unknown. |
| `Block<f64, true>` | Reject a boolean where an integer is required. |

#### Parsing and resolution

A name such as `Size` can denote a type or a value. Likewise, `[A, B]`
can denote a tuple type or a tuple value. Preserve ambiguous arguments
until name resolution can check each candidate against its parameter
kinds. Resolve names by binding so substitution respects local scopes.
Inside a function, a named const parameter is an immutable value.

Commas separate arguments only at the current nesting level. For example,
`Block<[i32, i32], dims[0]>` has two arguments, and `tile_area<[16, 8]>()`
has one. Preserve ordinary operator precedence inside value expressions.

When both parses are valid, a closing `>` takes priority over an operator.
Thus `Vec<Block<u8, N>>` closes two lists and `extent<N>()`
calls a function. Use grouping to disambiguate an operator when needed,
as in `extent<(N >> 1)>()`. Outside a generic list, an expression such as
`a < b` remains a comparison.

### Eligible values

Any value that Silver can determine at compile time can be a const argument.
The expression must type-check against the declared parameter type and
produce a complete value for the compilation target. The same rule applies
to explicit arguments, inferred arguments, and values forwarded by a
generic caller.

```silver
f64 scale<const f64 Gain>(f64 sample) {
	return sample * Gain;
}

str label<const str Name>() {
	return Name;
}

i64 tile_area<const [i64, i64] Shape>() {
	let [width, height] = Shape;
	return width * height;
}
```

| Call | Result |
| --- | --- |
| `scale<0.5>(8.0)` | Bind `Gain` to the `f64` value `0.5`. Return `4.0`. |
| `label<"blur">()` | Return the compile-time string `"blur"`. |
| `tile_area<[16, 8]>()` | Bind one tuple argument. Return `128`. |
| `scale<gain>(8.0)` where `gain` comes from user input | Reject the runtime value, even if the binding is immutable. |

Characters, enums, arrays, tuples, and user-defined structs follow the
same rule. An aggregate qualifies when its complete value is known,
including the active variant and its payload for an enum. A known array
length alone cannot supply the array's contents.

The use of a value can impose additional constraints. For example,
`0.5` is a valid gain but cannot supply an integer array length. A
runtime argument such as `sample` remains free to vary across calls to
the same specialization.

### Constant propagation at the point of use

For each const argument, ask whether the compiler can prove one typed
value on every reachable path to that use. A mutable local can meet this
condition. A `const` binding initialized from runtime input can still have
an unknown value. The rule applies to all [eligible values](#eligible-values),
including intermediate results and copies.

```silver
const i32 KERNEL_SIZE = 1024;

i64 extent<const i64 N>() {
	return N;
}

i32 main() {
	i32 n = KERNEL_SIZE;
	i64 first = extent<n>();
	n /= 2;
	i64 second = extent<n>();
	return first == 1024 && second == 512 ? 0 : 1;
}
```

The first call selects the same instance as `extent<KERNEL_SIZE>()` and
`extent<1024>()`. The `i32` value widens losslessly to the parameter's
`i64` type before specialization. The second call selects `extent<512>()`.
Each use captures a value. It neither freezes the local nor keeps a
reference to it.

The same rule applies when forming a type. Given `i32 n = KERNEL_SIZE;`,
the declaration `Block<f64, n> block;` fixes the type of `block` for its
entire lifetime. A later assignment to `n` can affect a new declaration
but can never resize `block`.

#### Control flow and mutation

Track the current value of each binding and its fields. A known assignment
establishes a value even after an unknown one. Evaluate a compound
assignment using the previous value and the ordinary rules of its type.
Keep the usual initialization, move, and borrow checks.

| Code reaching `extent<n>()` | Required result |
| --- | --- |
| `i32 n = KERNEL_SIZE;` followed by `n /= 2;` | Select 512. |
| Both branches assign 1024, one as `512 * 2` | Select 1024. |
| A runtime condition selects 512 or 1024 | Reject the call after the branches join. A call inside each branch can use its own value. |
| One branch returns and the other assigns 512 | Select 512. The returning path cannot reach this call. |
| A call might change `n` through `&mut n` | Reject a later use unless the resulting value is known. |
| A runtime read overwrites `n`, then `n = 64;` | Select 64 if no intervening write can change it. |
| A loop reaches the same call with different values of `n` | Reject that use. An invariant value remains eligible. |

An unknown write invalidates facts about every place it may affect.
Preserve independent copies and disjoint fields. Account for aliases,
including escaped pointers and concurrent writes. Do not propagate a
volatile read or assume mutable global state still has its initial value.
Never run a program's side effects to discover a const argument.

If the value is unknown, diagnose the generic argument at its use. When
possible, point to the conflicting assignments or the call that could
have changed it. Acceptance must be identical with and without LLVM
optimization. A frontend proof is required before selecting an instance.

### Compile-time arithmetic

Silver evaluates built-in arithmetic automatically in const arguments and
array bounds. No `comptime` marker is required. Apply the same rule to
intermediate calculations when [propagating a local](#constant-propagation-at-the-point-of-use).

```silver
const i32 KERNEL_SIZE = 1024;
const i32 BORDER = 128;

i64 extent<const i64 N>() {
	return N;
}

i32 main() {
	i32 width = KERNEL_SIZE - 2 * BORDER;
	i64 area = extent<width * width>();
	return area == 589824 ? 0 : 1;
}
```

The compiler computes `width = 768` and selects the same instance as
`extent<589824>()`. The expression
`Block<f64, KERNEL_SIZE - 2 * BORDER>` likewise names `Block<f64, 768>`.

| Expression | Compile-time result |
| --- | --- |
| `KERNEL_SIZE - 2 * BORDER` | 768, following ordinary operator precedence |
| `(KERNEL_SIZE - 2) * BORDER` | 130816, following explicit grouping |
| `-7 / 2` and `-7 % 2` | Integer quotient −3 and remainder −1 |
| `1.0 / 2.0` | Floating-point value 0.5 |
| `KERNEL_SIZE / 0` or `KERNEL_SIZE % 0` | Compile-time error at the offending operator |
| `KERNEL_SIZE - runtime_width` | Reject as a const argument if `runtime_width` is unknown here |

Use Silver's normal operand types, precedence, and lossless conversions.
Evaluate unary signs, addition, subtraction, multiplication, division,
and remainder where the operand types support them. Round floating-point
results to the target type at each operation. A user-defined operator
qualifies only when the compiler can evaluate its implementation.

Reject cycles, integer division or remainder by zero, and integer overflow
in generic arguments and array bounds. Check intermediate results before
widening to the parameter type. For example, if `limit` is the maximum
`i32`, `extent<limit + 1>()` overflows in `i32` even though `N` is
`i64`. A named constant supplies its declared value. Ordinary constant
initializers keep their current semantics.

### Inference from argument types

An expression that mentions an outer parameter stays symbolic until that
parameter has a value. For example, `Block<T, N * 2>` inside another
generic becomes `Block<u8, 16>` when `T = u8` and `N = 8`.

Infer a parameter from a direct match in an argument type. Every occurrence
must agree. Evaluate derived expressions after their operands are known.
For a parameter that appears only as `N * 2`, require an explicit argument
instead of solving an equation. A runtime slice length cannot supply `N`.
Report conflicting inferences at the call and point to both arguments.

For a by-value array parameter such as `i64[N] shape`, a positional
initializer such as `{ 2, 3 }` supplies length two when `N` is still
unbound. The parameter supplies the element type. Designated initializers
do not participate in length inference.

For example, this function infers a floating-point gain from the input
type and leaves the name anonymous.

```silver
struct Sample<const str Name, const f64 Gain> {
	f64 reading;
}

f64 scaled<const f64 Gain>(&Sample<_, Gain> sample) {
	return sample.reading * Gain;
}
```

Given `Sample<"red", 0.5> red = { .reading = 8.0 };`, the call
`scaled(&red)` returns `4.0`. Both `"red"` and `0.5` participate in
specialization. Changing only `reading` reuses the same instance.

### Specialization identity

Compare arguments after evaluation and conversion to the declared type.
For a given declaration, the specialization key contains each type argument
and each const argument's declared type and value, including inferred
arguments. Use the same identity for repeated parameter matches, module
imports, and cache lookup.

| Value | Identity within its type |
| --- | --- |
| Integer, boolean, or character | Exact value |
| Floating point | Target-format bits, including the sign of zero and NaN payloads |
| Constant `str` | Byte length and contents, including embedded zero bytes |
| Array or tuple | Ordered element identities |
| Struct | Field identities in declaration order, excluding padding |
| Enum | Discriminant and the active payload's identity |
| Symbolic address or function | Resolved symbol and offset, or a distinct null value where permitted |

For example, `scale<0.5>` and `scale<1.0 / 2.0>` select the same
instance. Positive and negative floating-point zero select distinct
instances because a function can observe the sign. Compare structured
values recursively without calling user-defined equality or hashing.
Keep these identities stable across compiler processes. A runtime address
or an address in the compiler's own memory cannot identify a constant.

If evaluation cannot produce a complete value, report the failing
expression and the expected parameter type. Distinguish runtime input
from a compile-time operation the evaluator has yet to implement.

### Omitted trailing const arguments

A function or method parameter may omit a suffix of const arguments on
its outermost generic type. The rule applies to built-in and user-defined
types passed by value, by `&`, or by `&mut`. Each omitted argument binds
independently, even when the same type appears twice in the signature.
Each call must supply enough static type information to determine every
omitted value.

Consider a user-defined matrix whose first dimension is its width.

```silver
struct Matrix<T, const i64 W, const i64 H> {
	T rows[H][W];
}
```

| Parameter | Accepted matrices |
| --- | --- |
| `&Matrix<f64>` | Any width and height with `f64` elements |
| `&Matrix<f64, 4>` | Width 4 and any height |
| `&Matrix<f64, _, 1024>` | Any width, exactly 1024 rows |
| `&Matrix<f64, 4, 6>` | Width 4 and height 6 |
| `&Matrix<f64, N, N>` | Square matrices when the function declares `const i64 N` |

A parameter of type `&Matrix<f64, 4>` accepts both `Matrix<f64, 4, 5>` and
`Matrix<f64, 4, 6>`. It rejects `Matrix<f64, 5, 4>` because the first
dimension is fixed.

### Skipping generic arguments

Write `_` to infer a generic argument without naming it. This follows
Silver's [tuple destructuring syntax](../SYNTAX.md#variable-declarations).
For example, a function can require exactly 1,024 rows and accept any width.

```silver
import std.slice;

i64 row_count(&Matrix<f64, _, 1024> image) {
	return image.rows.len();
}
```

The caller writes `row_count(&image)`. For a `Matrix<f64, 768, 1024>`,
the compiler binds the skipped width to 768. Width still affects layout,
bounds checks, and specialization. A `Matrix<f64, 1024, 768>` fails the
height check.

- Each `_` occupies one complete argument position. The corresponding
  declaration determines whether to infer a type or a const value.
  For example, `&Matrix<_, 4, 6>` infers the element type and fixes both
  dimensions. All declared bounds still apply.
- Each occurrence is independent. `&Matrix<f64, _, _>` accepts rectangles
  and has the same signature as `&Matrix<f64>`. Repeating a named `N` in
  both positions requires a square matrix.
- An explicit `_` can precede a fixed argument or an omitted suffix.
  `&Matrix<f64, 4, _>` means the same as `&Matrix<f64, 4>`. An empty
  position such as `&Matrix<f64, , 4>` is invalid.
- This rule applies to the outermost generic type of a function or method
  parameter. It does not introduce `_` in generic parameter declarations,
  explicit call arguments, or expressions such as `(_ * 2)`.

Name a parameter to refer to it in the body, relate two positions, or
carry it into the return type. Fields, explicit local types, return types,
impl targets, and nested type arguments still require complete types.
For example, `&Vec<Matrix<f64>>` leaves the element type incomplete.
An inferred local such as `let copy = matrix;` keeps the full type of its
initializer. Required type arguments and existing type defaults keep their
current rules.

#### Signature and call resolution

1. Resolve the parameter's type declaration. Check the supplied arguments
   in declaration order. Preserve `_` as an explicit request for inference.
   Apply the omission rule only to trailing const arguments.
2. Introduce a fresh anonymous parameter for each `_` and each omitted
   const argument. Preserve its kind, type, and bounds. Order them by
   parameter position, then by slot within the type. Compare signatures after this
   expansion, ignoring parameter names and preserving repeated bindings.
   Anonymous parameters have no source name. An explicit argument list at
   the call site binds only the function's declared generic parameters.
3. Match each overload independently. Bind each anonymous parameter to the
   corresponding type or value in the argument's static type. A generic caller
   can forward a symbolic value until its own specialization. A runtime
   length, including a slice length, cannot bind a const parameter.
4. Discard candidates with conflicting or missing bindings. Apply ordinary
   overload ranking to the remaining candidates. Report ambiguity on a tie.
   If no candidate matches, identify the argument and the missing or
   conflicting type or value. Point to the original `_` when inference
   fails there. Use the source type and slot in diagnostics so
   callers never see a compiler-generated parameter name.
5. Include the inferred types and typed values in the specialization key. Calls
   with the same concrete bindings reuse one instance. Preserve the original
   parameter's ownership and borrow rules. No length argument crosses the
   runtime call boundary for a fixed array.

#### Acceptance cases

These functions exercise independent dimensions and a shared width.

```silver
import std.slice;

i64 total_rows(&Matrix<f64> left, &Matrix<f64> right) {
	return left.rows.len() + right.rows.len();
}

i64 common_width<const i64 W>(&Matrix<f64, W> _left, &Matrix<f64, W> _right) {
	return W;
}
```

| Call or declaration | Required result |
| --- | --- |
| `row_count` with 768 by 1024 and then 512 by 1024 | Return 1024 twice. Select distinct instances for the two widths. |
| `row_count` with 1024 by 768 | Reject the height. Report expected 1024 and found 768. |
| Overloads differing only in `&Matrix<f64, _, _>` and `&Matrix<f64>` | Reject the duplicate signature. |
| `&Matrix<_, 4, 6>` with `Matrix<i32, 4, 6>` | Infer `i32` for the element type. |
| `total_rows` with 4 by 5 and 6 by 7 | Return 12. Both widths and both heights are independent. |
| `common_width` with 4 by 5 and 4 by 6 | Return 4. Only the widths must match. |
| `common_width<4>` with 4 by 5 and 4 by 6 | Reuse the preceding instance. Both heights remain inferred. |
| `common_width` with 4 by 5 and 6 by 5 | Reject the call. Show both inferred widths, 4 and 6. |
| `common_width` with 4 by 5 and 4 by 7 | Select a different instance from the 4 by 6 case, even though both return 4. |
| `Matrix<f64> field;` in a struct | Reject the declaration. Both dimensions are missing. |
| `&Matrix<f64, 4>` with a `Slice<f64>` argument | Reject the call. The slice supplies no static height. |

## Fixed arrays and collections

### The built-in Array type

`Array<T, N>` is the built-in fixed array type. It takes an element type
`T` and a length `const i64 N`. It requires no import. In a type position,
`T[N]` resolves to `Array<T, N>`. The existing declaration `T name[N];`
also declares a value of that type. In a value expression, `name[i]`
continues to index an element.

| Source | Resolved type |
| --- | --- |
| `i32 a[3];`, `i32[3] a;`, or `Array<i32, 3> a;` | `Array<i32, 3>` |
| `&f64[N]` | `&Array<f64, N>` |
| `&mut f64[W * H]` | `&mut Array<f64, W * H>` |
| `i32[2][3]` | `Array<Array<i32, 3>, 2>` |
| `Vec<u8[16]>` | `Vec<Array<u8, 16>>` |
| `[i32]` | `Slice<i32>` |

The first dimension is outermost. A grid declared as `i32 grid[2][3];`
contains two rows. Each row has type `Array<i32, 3>`. Preserve the
existing row-major layout.

After substitution, each length must be a nonnegative integer that fits
the target. Check the total byte size of nested arrays against target
layout limits before code generation. Keep the existing prohibition on
indexing a zero-length array. A negative signed const stays valid in
contexts that permit negative values.

Normalize the spellings before comparing signatures, matching traits,
or selecting specializations. Stage0 already represents fixed arrays as
[`Type::Array`](../bootstrap/stage0/agc/src/types/mod.rs). Use that same
representation for both spellings, with the same layout, bounds checks,
move and drop behavior, and module identity. Keep the source spelling
and location for diagnostics.

An impl for `Array<T, N>` applies to `T[N]` and vice versa. Two overloads
that differ only in these spellings are duplicates. A call passing a
`T[N]` to an `Array<T, N>` parameter requires no conversion or slice view.

### Array identity and omitted lengths

The element type and the evaluated length together identify a fixed array.
`Array<f64, 5>` and `Array<f64, 6>` are distinct types. Assigning one to
the other is an error. `Array<f64, 2 + 3>` and `Array<f64, 5>` are the
same type.

The [omission rule](#omitted-trailing-const-arguments) lets a function accept
any fixed length. The two declarations below match the same argument types.
Declaring both in one scope is a duplicate signature error.

```silver
import std.slice;

i64 count(&Array<f64> values) {
	return values.len();
}
```

```silver
i64 count<const i64 N>(&Array<f64, N> _values) {
	return N;
}
```

Given `f64 a[5]` and `f64 b[6]`, both `count(&a)` and `count(&b)` are
valid. The first selects the length-5 instance and the second selects the
length-6 instance. Each instance knows the length at compile time.
Only the second declaration exposes a parameter that the caller can
specify explicitly with `count<5>(&a)`.

| Parameter types | Can a single call take lengths 5 and 6? |
| --- | --- |
| `&Array<f64>, &Array<f64>` | Yes. Each parameter infers its own length. |
| `&Array<f64, N>, &Array<f64, M>` | Yes. The body can also refer to `N` and `M`. |
| `&Array<f64, N>, &Array<f64, N>` | No. Both lengths must bind the same `N`. |
| `Slice<f64>, Slice<f64>` | Yes. One implementation receives two runtime lengths. |

To return an array of the same length, name the shared length in the
signature, as in `Array<f64, N> reverse<const i64 N>(&Array<f64, N> values)`.

### Matching lengths across arguments

```silver
i64 dot<const i64 N>(&i32[N] a, &Array<i32, N> b) {
	i64 total = 0;
	for (i64 i = 0; i < N; i += 1) {
		total += (i64)a[i] * b[i];
	}
	return total;
}

i32 main() {
	i32 a[3] = { 1, 2, 3 };
	Array<i32, 3> b = { 4, 5, 6 };
	return dot(&a, &b) == 32 && dot(&b, &a) == 32 ? 0 : 1;
}
```

Both calls select the same `dot<3>` instance. Changing `b` to a
four-element array makes both calls invalid because the arguments would
bind `N` to different lengths.

### Array traits and slice methods

[Stage0 method lookup](../bootstrap/stage0/agc/src/semantic/typeck.rs)
checks for a direct array method before borrowing a slice. An array method
hides the slice method of the same name, as an inherent method does, so
`a.iter()` reaches `Slice.iter()` only when no array impl defines `iter`.
Homogeneous tuples still borrow a slice. Calling `a.as_slice()` through that fallback
is distinct from satisfying an `AsSlice<T>` trait bound on the array itself.

The following stage0 impl provides that bound. Shared std modules still
use syntax both compilers accept.

```silver
import std.slice;

impl<T, const i64 N> AsSlice<T> for Array<T, N> {
	Slice<T> as_slice(&self) {
		return self[:];
	}
}
```

Resolve array methods first. Preserve the slice fallback for other
methods such as `iter()` and leave homogeneous tuples unchanged. Keep
iteration over an array borrowed so existing loops preserve the array.
Algorithms that work at any length can still share one
[slice implementation](stdlib-sequences.md) across lengths.

An array cannot implement `Drop`: destructors belong to structs and
enums, and an array drops its elements. Stage0 rejects `impl Drop for
P[2]` and `impl<T, const i64 N> Drop for Array<T, N>`, as it rejects
`Drop` on a primitive, a trait or a bare type parameter.

### Vectors and initialized storage

Keep [`Vec<T>`](../std/mem/vec.ag) growable. Its capacity changes at runtime.
A separate `ArrayVec<T, N>` could store up to `N` elements inline and track
its current length at runtime.

Const generics supply the capacity. An owning vector also needs a way to
represent unused slots. A plain `T data[N]` field would give array cleanup
responsibility for all elements. Before introducing `ArrayVec`, specify how
push, pop, overwrite, moves, and early returns preserve the initialized
prefix. Only that prefix may be read or dropped. Test owned elements and
full-capacity failures before exposing this API. Inline storage that spills
to the heap is a separate design.

## Multidimensional kernels

A kernel can specialize on rank, the number of axes, while accepting the
length of each axis at runtime. For example, a `Tensor<f32, 2>` can carry
two lengths and two memory strides.
Images of different resolutions then share a specialization. A fixed-size
matrix can instead bind both lengths when the algorithm depends on them.

This sketch illustrates the proposed boundary between const generics and
the kernel API. The kernel types and attribute require separate work.

```silver
#[kernel]
void scale<const i64 D>(
	Kernel<D> k,
	Input<f32, D> src,
	Output<f32, D> dst,
	f32 gain
) {
	dst[k.position] = src[k.position] * gain;
}
```

The host calls `scale(&image, &mut result, gain)`. Stage0 infers the common
rank from the resources and supplies the invocation context. Each invocation
reads one source element and owns one destination position. For this
operation the runtime must also check that the shapes agree before dispatch.
Two images can both have rank two and still differ in width. A crop from
1,024 by 1,024 to 768 by 768 would keep the same rank and use a different
shape rule. A centered crop reads the source 128 positions farther along
each axis.

The host entry point marshals arguments and selects an allowed backend.
Only a kernel environment may execute the body. A CPU kernel backend is
eligible when allowed. An unavailable required backend must fail without
calling the body as an ordinary host function. The kernel proposal still
needs to define how callers receive errors and how the compiler checks
access through helpers and callbacks.

## Implementation plan

Each step has an observable completion check. Keep shared bootstrap sources
within the syntax both compilers accept while stage1 support is pending.

Start with `i64 extent<const i64 N>() { return N; }` and the call
`extent<1024>()`. Follow this example from parsing through code generation.
Every instance has the same runtime signature. Returning the correct value
therefore tests whether specialization accounts for `N` in the body.

1. **Represent type and value arguments.** Extend the
   [AST](../bootstrap/stage0/agc/src/parser/ast.rs) and
   [parser](../bootstrap/stage0/agc/src/parser/prt_parser.rs) for declarations,
   type uses, explicit calls, and symbolic array bounds. Preserve source spans.
   `GenericParam::Const` records the binding. The parser keeps literal
   bounds in `ArrayType.size` and symbolic bounds in a named `Array`
   application. `TypeKind::Value` preserves each unambiguous expression.
   Share the [argument grammar](#generic-argument-expressions) between
   type uses and the [expression parser](../bootstrap/stage0/agc/src/parser/expr_parser.rs).
   Check nested generic closers, tuple commas, comparisons, shifts, and
   existing pointer qualifiers. Inspect the parsed forms of `extent<1024>()`,
   `Block<f64, N * 2>`, `Matrix<f64, _, 1024>`, and `Vec<T*>`.
   Test `&i32[3] a` and `&i32[N] a` in function signatures. Stage0 currently
   expects the parameter name before the opening bracket in the first case.
   Keep ambiguous names unresolved. Reject `Matrix<f64, , 1024>` at the
   empty slot.
2. **Check and infer values.** Extend
   [type checking](../bootstrap/stage0/agc/src/semantic/typeck.rs) to request
   a typed compile-time value. The [integer folder](../bootstrap/stage0/agc/src/const_fold.rs)
   and [comptime evaluator](../bootstrap/stage0/agc/src/semantic/macro_expand.rs)
   currently cover different expressions. Share evaluation with ordinary
   constants and check integer arithmetic before wrapping. Keep typed
   values separate from type substitutions. Check candidate bindings before
   selecting an overload. Expand `_` and omitted trailing const arguments
   before comparing signatures. Check the bindings and diagnostics in the
   [inference cases](#acceptance-cases). Verify that `extent<512 * 2>()`
   binds the same `i64` value as `extent<1024>()`. Check the
   [value examples](#eligible-values), forwarding, wrong argument kinds,
   incomplete aggregates, and [arithmetic errors](#compile-time-arithmetic).
3. **Propagate constants at each use.** Track typed values by binding and
   program point during semantic analysis. Merge facts at branches and
   iterate loop facts until stable, including `break` and `continue`.
   Defer facts that depend on outer const parameters until substitution.
   Resolve each const argument before committing to a type or overload.
   Check the inferred values and diagnostic locations for the
   [control flow cases](#control-flow-and-mutation).
4. **Specialize and emit code.** [Const specialization](../bootstrap/stage0/agc/src/semantic/const_generics/resolve.rs)
   substitutes values in signatures, fields, array lengths and bodies
   before symbol registration. The [monomorphizer](../bootstrap/stage0/agc/src/semantic/monomorph.rs)
   continues to handle type-only templates.
   Resolve concrete lengths before layout and ownership analysis that needs
   element counts. Include argument kind, declared type, and normalized value
   in [canonical keys](../bootstrap/stage0/agc/src/types/mod.rs) and
   [symbols](../bootstrap/stage0/agc/src/mangling.rs). Preserve existing
   type-only identities. Inspect specialization requests before optimization.
   `extent<512 * 2>()` and `extent<1024>()` must share one instance.
   `extent<512>()` must select another. Both instances take zero runtime
   arguments. Run the [block](#a-length-that-the-compiler-can-infer),
   [propagation](#constant-propagation-at-the-point-of-use), and
   [arithmetic](#compile-time-arithmetic) programs at `-O0` and `-O2`.
   Test signed zero, strings containing zero bytes, and two equal
   aggregates constructed by different expressions.
5. **Preserve module boundaries.** Carry parameter kinds, types, values, and
   dependent expressions through [module exports](../bootstrap/stage0/agc/src/module_artifact.rs)
   and templates. The [v17 template section](agm-format.md#stage0-v16-and-v17)
   retains the source declarations. Verify that a consumer can instantiate an
   imported generic with the source removed.
   Repeat with a warm cache and a changed const argument. Round-trip a
   float, a string, and an aggregate without losing their
   [specialization identities](#specialization-identity).
6. **Resolve fixed arrays to the built-in type.** Check the
   [array spellings](#the-built-in-array-type) in fields, locals, signatures,
   generic arguments, and impl targets. Run both `dot` calls and verify they
   share one instance. Reject conflicting lengths and duplicate overloads.
   Exercise zero lengths, nested arrays, borrowed iteration, and cleanup
   of owned elements. Check that an array satisfies a generic `AsSlice<T>` bound
   directly in a stage0 fixture.

Extend the existing collection fixtures where both compilers can run them.
Use stage0 compiler tests for stage0-only cases. Before merging compiler
changes, follow the [build and verification instructions](../AGENTS.md#builds-and-verification),
including the workspace build and both stdlib runs. Record which compiler
ran each check. Update the syntax reference only when the feature ships.

## Compiler support

Track each feature independently. Mark a stage as implemented when it
passes the behavior checks and link the evidence here. Keep stage1 marked
deferred until its own implementation passes those checks.

| Feature | Stage0 | Stage1 | Evidence to check |
| --- | --- | --- | --- |
| Fixed arrays and borrowed slice methods | Existing | Existing | [Array iteration](../tests/iterator_ergonomics_test.ag) |
| Type and value expressions in generic lists | Implemented with parsing limits | Deferred | [Parser cases](../bootstrap/stage0/agc/src/parser/const_generics_tests.rs) |
| Any compile-time value as a const argument | Partial | Deferred | [Typed scalar, string and tuple cases](../bootstrap/stage0/agc/src/semantic/const_generics/tests.rs) |
| Constant propagation at each use | Partial | Deferred | [Assignments, joins, loops and invalidation](../bootstrap/stage0/agc/src/semantic/const_generics/tests.rs) |
| Direct inference from argument types | Implemented for direct matches | Deferred | [Imported block and array calls](../bootstrap/stage0/agc/tests/build_cache.rs) |
| Compile-time arithmetic and specialization | Implemented for built-in operations | Deferred | [Identity, signed zero and overflow](../bootstrap/stage0/agc/src/semantic/const_generics/tests.rs) |
| Const parameters across AGM imports | Implemented for public templates | Deferred | [Source-free consumer and cache checks](../bootstrap/stage0/agc/tests/build_cache.rs) |
| Built-in `Array<T, N>` and equivalent `T[N]` syntax | Implemented | Deferred | [Mixed-spelling dot product](../bootstrap/stage0/agc/tests/build_cache.rs) |
| Generic array impls | Implemented | Deferred | [Direct AsSlice bound and iteration](../bootstrap/stage0/agc/tests/build_cache.rs) |
| Omitted trailing const arguments in parameters | Implemented | Deferred | [Independent heights and a shared width](../bootstrap/stage0/agc/src/semantic/const_generics/tests.rs) |
| `_` in generic arguments of parameter types | Implemented | Deferred | [Inferred matrix element and width](../bootstrap/stage0/agc/src/semantic/const_generics/tests.rs) |
| Inline vector storage | Separate design | Deferred | [Ownership tests](../tests/collection_drop_glue_test.ag) extended for partial initialization |
| Transparent multidimensional kernels | Separate design | Deferred | Shape checks and execution confined to allowed backends |

### Current limits

- The [evaluator](../bootstrap/stage0/agc/src/semantic/const_generics/eval.rs)
  supports scalars, tuples, fixed arrays, structs, enum constructors and
  simple functions with local bindings and a return. Symbolic addresses,
  arbitrary function bodies and user-defined operators still need work.
- [Propagation](../bootstrap/stage0/agc/src/semantic/const_generics/flow.rs)
  keeps facts shared by reachable branches. A loop conservatively discards
  facts about places it may write, even when the write preserves the value.
- Const inference runs before ordinary type checking. It relies on direct
  matches from known argument types. Some overloaded calls and expressions
  whose types require later inference need explicit arguments.
- Group comparisons and shifts inside value arguments. In ambiguous calls
  such as `f(a < 1, 2 > (b))`, parenthesize the comparisons separately.
  The current LLVM array lowering accepts up to `2^32 - 1` elements per
  dimension, subject to the target's byte-size limit.
- Const arguments are lowered before type-only monomorphization. A
  declaration with only type parameters cannot pass one of them to a const
  template, as in `struct Wrap<T> { Block<T, 3> value; }`. Give it a const
  parameter as well, or apply the template to concrete types.
- A bounded generic impl such as
  `impl<T{Gate}, const i64 N> Allowed for Array<T, N>` is specialized for
  every array type the program names, but applies only where its bounds
  hold. Where `T` does not implement `Gate`, the array does not implement
  `Allowed`, and the specialization's body is not checked or emitted. Its
  const arguments, including those of inherited trait defaults, are still
  lowered before the bounds are known; a failure there is rolled back and
  reported only where the impl applies, as are the bounds of the types the
  body names. A function or struct that the body specializes in turn is
  lowered and checked as an independent declaration, so an error in it is
  reported even where the impl does not apply.
- `@size` knows primitives, pointers, references, fixed arrays and tuples of
  them. The size of a struct or enum is fixed during code generation, so a
  value argument that needs one is rejected rather than estimated.
- A module interface carries the integer, `bool` and `char` values of its
  public constants. A string, float or aggregate constant used as a const
  argument needs the source of its module. Only public templates travel
  with a module interface, so building a module rejects a public template
  that names a private one; make the private template public. User macros do
  not travel with a module interface either, so a template that calls one
  also needs its module's source.
- An integer literal above `i128::MAX` is out of range in a value argument,
  including for `u128`.
