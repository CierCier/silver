# Expressions and statements

## Order and operators

**`expr.order`** Operands, arguments and initializers are evaluated from left to
right, before the operation that uses them. In an assignment, the place on the
left is evaluated first. A compound assignment such as `a[f()] += g()` evaluates
its place once.

```silver prints="1 2 3 4 5 1 2"
i32 show(i32 x) { @print("{} ", x); return x; }
i32 add(i32 a, i32 b) { return a + b; }
i32 main() {
    add(show(1), show(2));
    i32 mixed = show(3) - show(4) * show(5);
    i32 cells[3] = { 0, 0, 0 };
    cells[show(1)] += show(2);
    return 0;
}
```

**`expr.short-circuit`** `&&` and `||` evaluate the right operand only when the left
one does not decide the result. `c ? a : b` evaluates one of `a` and `b`.

**`expr.precedence`** From the tightest to the loosest:

| Level | Operators | Groups |
| --- | --- | --- |
| 1 | `f(x)` `a[i]` `a.b` | Left |
| 2 | `-x` `+x` `!x` `~x` `*x` `&x` `&mut x` `move` `launch` `wait` `comptime` | Right |
| 3 | `*` `/` `%` | Left |
| 4 | `+` `-` | Left |
| 5 | `<<` `>>` | Left |
| 6 | `<` `>` `<=` `>=` `..` `..=` | Left |
| 7 | `==` `!=` | Left |
| 8 | `&` | Left |
| 9 | `^` | Left |
| 10 | <code>&#124;</code> | Left |
| 11 | `&&` | Left |
| 12 | <code>&#124;&#124;</code> | Left |
| 13 | `c ? a : b` `v ? fallback` `=` `+=` and the other assignments | Right |

This is C's order. `flags & mask == 0` therefore means `flags & (mask == 0)`. A
`bool` is not a number, so that is an error and not a silent mistake.

```silver error="bitwise operator requires integer operands"
i32 flags = 6;
bool clear = flags & 1 == 0;
```

**`expr.arith`** `+ - * / %` work on two numbers of one type, after
`conv.operands`. Integer `+`, `-`, and `*` stay in the operands' width and wrap
on overflow in every build. Integer division rounds toward zero, and `a % b` has
the sign of `a`. What the result is assigned to does not change the width:
`i32 w = (flag ? b : 9) * b` multiplies two `u8` if `b` is one.

```silver prints="-3 -1 0 false"
i32 a = -7;
u8 x = 255;
@println("{} {} {} {}", a / 2, a % 2, x + 1, x + 1 > 255);
```

Floating-point `%` computes the IEEE-754 remainder (`fmod`), keeping the sign of
the left operand, without requiring `libm`.

```silver prints="1.5 -1.5"
f64 a = 5.5;
f64 b = 2.0;
@println("{} {}", a % b, (-a) % b);
```

Tests: `float_remainder_ok`

**`expr.divide`** An integer `/` or `%` by zero stops the program in every build,
with the file, the line and the operands on stderr, a backtrace, and the status of
`abort`. WebAssembly has no backtrace, and code on a GPU stops without a message.
So does dividing the lowest value of a signed type by `-1`, or taking that
remainder, because the quotient does not fit. Both are compile errors if the
compiler knows the operands: from literals, constants, and casts and arithmetic on
them. An operand that depends on a const parameter is checked at run time. A
division that a constant condition keeps from running is no error, as in
`LIMIT == 0 ? 0 : n / LIMIT`. Floating-point division by zero gives an infinity or
NaN.

```silver error="integer division or remainder by zero"
const i32 LIMIT = 0;
i32 main() { return 10 / LIMIT; }
```

```silver prints="inf -inf"
f64 zero = 0.0;
@println("{} {}", 1.0 / 0.0, -1.0 / zero);
```

Tests: `division_*`

**`expr.checked-arith`** Every integer type (`i8`..`i128`, `u8`..`u128`) provides
checked methods that return `Result<T, MathError>` instead of wrapping or
trapping:

- `a.checked_add(b)`, `a.checked_sub(b)`, `a.checked_mul(b)`,
  `a.checked_div(b)`, `a.checked_rem(b)` take an operand of the same integer
  type `T`.
- `a.checked_neg()` takes no arguments; on signed types it fails on `MIN` with
  `MathError.Overflow`, and on unsigned types it fails for any nonzero value
  with `MathError.Underflow`.
- `a.checked_abs()` is defined on signed integers (`i8`..`i128`) and fails on
  `MIN` with `MathError.Overflow`.
- `a.checked_shl(n)` and `a.checked_shr(n)` take a `u32` shift count `n`, and fail
  with `MathError.Overflow` if `n >= bit_width`.

Results above `MAX` return `Err(MathError.Overflow)`, results below `MIN` (or
below `0` for unsigned types) return `Err(MathError.Underflow)`, and division
or remainder by zero returns `Err(MathError.DivisionByZero)`. Calling any
`checked_*` method automatically imports `Result` and `MathError`.

```silver prints="true true true true"
u8 x = 255;
u8 z = 0;
i8 s = -120;
@println("{} {} {} {}",
    x.checked_add(1).unwrap_err() == MathError.Overflow,
    z.checked_sub(1).unwrap_err() == MathError.Underflow,
    s.checked_add(-20).unwrap_err() == MathError.Underflow,
    s.checked_div(0).unwrap_err() == MathError.DivisionByZero);
```

In generic code the bound `T{Integer}` gives these methods, and `T{SignedInteger}`
also `checked_abs`. Both traits are in `std.integer`. Any type can implement them.

Tests: `checked_math_*`, `operand_width_ok`, `integer_trait_ok`

**`expr.bits`** `& | ^ ~ << >>` work on integers only. `>>` copies the sign bit for a
signed left operand and shifts in zeros for an unsigned one. A shift count that is
negative or at least the bit width of the left operand stops the program in every
build, with the file, the line, the count and the width on stderr, a backtrace, and
the status of `abort`. WebAssembly has no backtrace, and code on a GPU stops
without a message. It is a compile error if the compiler knows the count, with the
same const-parameter and dead-branch rules as `expr.divide`.

```silver error="shift count 32 is out of range for type i32"
i32 main() {
    i32 x = 1;
    return x << 32;
}
```

Tests: `shift_*`

**`expr.logic`** `!`, `&&` and `||` work on `bool` only.

**`expr.compare`** Comparisons give a `bool`. Floating-point equality departs
from IEEE 754: `NaN == NaN` is `true` and `NaN != NaN` is `false`, so `!=` is
always the negation of `==`. `==` and `!=` between two references, or two
pointers, compare addresses. `<` and the other orders compare the addresses of
raw pointers but what two references refer to. A struct can be compared only if it
defines the operator.

```silver prints="true false false true true"
f64 nan = 0.0 / 0.0;
@println("{} {} {} {} {}", nan == nan, nan != nan, nan == 1.0, nan != 1.0, -0.0 == 0.0);
```

Tests: `float_nan_equality_ok`, `reference_order_*`

**`expr.auto-deref`** An operator reads a reference to a number, `char` or `bool` as
its value, so `x % 2 == 0` works on an `&i64`. The exception is `expr.compare`
between two references. Raw pointers are never read this way. A `.` reads through
references and pointers alike.

```silver prints="false true"
i32 a = 1;
i32 b = 1;
&i32 x = &a;
&i32 y = &b;
@println("{} {}", x == y, x == 1);
```

**`expr.overload-op`** A type defines an operator with the method that
[SYNTAX.md](../../SYNTAX.md#7-operator-overloading--custom-protocols) lists for
it, such as `__add` for `+`. In a generic body, an operator on a `T` gives a `T`
and a comparison gives a `bool`. A call with a type whose operator gives another
type is an error.

```silver error="generic call uses '+' on 'Money', which returns 'i64'"
struct Money { i64 cents; }
impl Money { i64 __add(&self, Money o) { return self.cents + o.cents; } }
T twice<T{Copy}>(T x) { return x + x; }
i32 main() { Money m = { .cents = 5 }; let _ = twice(m); return 0; }
```

Tests: `generic_operator_result`, `generic_operator_result_nested`, `generic_operator_result_method`, `operator_result_type_ok`, `operator_operands_ok`

**`expr.assign`** An assignment is an expression and its value is the value
assigned. If that value owns something ([`own.move`](ownership.md)), it belongs to
the place on the left, and using the value of the assignment is an error.

A numeric compound assignment uses the operand conversions of the corresponding
binary operator (`conv.operands`) and evaluates the place once (`expr.order`).

```silver prints="200"
u8 byte = 200;
i64 sum = 0;
sum += byte;
@println("{}", sum);
```

```silver error="the value of this assignment belongs to the place on its left"
import std.string;
String a = String.from_str("one");
String b = (a = String.from_str("two"));
```

Tests: `assigned_value_*`, `compound_assign_unsigned_widen_ok`

**`expr.step`** Silver has no `++` or `--`. Each one, before or after its operand,
is an error that names `x += 1` or `x -= 1`, so `--x` never means `-(-x)`.

```silver error="was removed: write"
i32 n = 0;
n++;
```

Tests: `retired_increment`, `retired_decrement`

**`expr.index`** `a[i]` reads or writes an element and `i` is any integer. For an
array, `Vec` or `Slice`, an index outside the bounds traps, in every build. For a
raw pointer it is not checked (`safe.ops`).

```silver trap
i32 cells[3] = { 1, 2, 3 };
i32 i = 3;
i32 bad = cells[i];
```

**`expr.slice`** `a[from:to]` views the elements from `from` up to but not including
`to`. Either can be left out. A negative bound counts from the end, so `a[:-1]`
leaves out the last element. Bounds outside the sequence then move to its nearest
end, and if `to` is before `from` the view is empty. A slice has no step:
`a[from:to:step]` is an error that names `.iter().step_by(n)`.

```silver prints="2 0"
import std.slice;
i32 cells[4] = { 1, 2, 3, 4 };
[i32] tail = cells[2:99];
[i32] none = cells[3:1];
@println("{} {}", tail.len(), none.len());
```

Tests: `retired_slice_step`

**`expr.fallback`** `value ? other` takes the value out of an `Optional` or `Result`,
or gives `other` if there is none. `other` is evaluated only then. A pointer on
the left gives itself, or `other` if it is null. `value` is evaluated once, and one
that copies keeps its contents.

Tests: `fallback_*`

**`expr.comptime`** `comptime e` computes `e` while compiling, or is an error if that
is not possible. A local's address is known only when the program runs. A
layout query uses only the type of its operand.

```silver error="cannot evaluate this expression at compile time"
i32 x = 1;
i64 address = comptime i64(&x);
```

```silver prints="42 4"
const i32 BASE = 6;
i32 main() {
    i32 x = comptime (BASE * 7);
    @println("{} {}", x, comptime @size(x));
    return 0;
}
```

Tests: `comptime_*`

## Calls

**`call.overload`** Functions can share a name if their parameters differ. A call
considers those that accept its arguments, with a literal accepted only where it
fits, and picks the one that needs the least conversion. If no single one is
best, the call is an error. The result type does not take part.

```silver error="ambiguous overload for 'pick'"
i32 pick(i32 x) { return 32; }
i32 pick(i64 x) { return 64; }
i32 main() {
    u8 small = 1;
    return pick(small);
}
```

Tests: `method_literal_overload*`, `cast_overload_*`

**`call.receiver`** In `x.f()`, `x` is borrowed, copied or moved as the method's
`self` asks.

**`call.lambda`** `(T a, U b) => e` is a lambda, and its body can be a block with
`return`. A capture list can follow the parameters (`call.capture`). Parameter types can be left out when the context gives them, as the declaration
`i64 add(i64) = (x) => x + 1;` does (`decl.callable`).

**`call.capture`** A lambda lists the locals that it uses between its parameters and
`=>`, and says how it holds each one. Using a local that is not in the list is an error,
and so is a capture that is listed twice or not used.

| Capture | The lambda | The local |
| --- | --- | --- |
| `copy x` | has a copy of the value. The type has to copy | stays usable |
| `move x` | owns the value, and drops it | is empty, also if its type copies |
| `&x` | borrows it to read it | can be read, until the lambda's last use |
| `&mut x` | borrows it to change it | cannot be used, until the lambda's last use |

In the body, `x` is the value itself. The values are captured when the lambda is made,
which allocates nothing. Without captures the list is left out.

```silver prints="1 5 7"
i64 n = 1;
let before = () [copy n] => n;
n = 5;
i64 seen = 3;
void add(i64) = (x) [&mut seen] => { seen += x; };
add(4);
@println("{} {} {}", before(), n, seen);
```

```silver error="the lambda does not capture it"
i64 step = 5;
let add = (i64 x) => x + step;
@println("{} {}", add(1), step);
```

```silver error="use of moved value 'n'"
i64 n = 1;
let read = () [move n] => n;
@println("{} {}", read(), n);
```

Tests: `lambda_capture_*`

**`call.capture-read-only`** A lambda cannot change what it holds with `copy` or `&`, or the
elements of a slice that it holds so. Changing a copy would leave the local as it was,
which `&mut` or `move` says openly. Writing through a captured raw pointer does not change
the capture.

```silver error="a lambda only reads what it captures with"
i64 seen = 0;
let add = (i64 x) [copy seen] => { seen += x; };
add(2);
```

**`call.capture-none`** Globals, functions, types and a `const` local with a literal value
need no capture, and cannot be listed. A lambda inside a lambda captures from the outer
one, which has to list the local too.

**`call.capture-borrow`** A lambda holds every borrow that a captured value holds, in a field,
an element, a payload or another lambda.

```silver error="cannot assign to 'n' because it is borrowed"
i32 n = 0;
let read = () [&n] => n;
n = 2;
i32 seen = read();
```

```silver error="cannot borrow 'v' as mutable because it is already borrowed as shared"
import std.mem.vec;
struct Holder { &i64 r; }
i32 main() {
    Vec<i64> v;
    v.push(1);
    Holder h = { .r = v.get_ref(0) };
    let read = () [move h] => *h.r;
    v.push(2);
    return i32.low_bits(read());
}
```

A lambda can store a view in something it captured, which then holds that borrow. For a
view of another capture that starts when the lambda is made, called or not. It
cannot store one that its caller lends for a single call, which is what a reference in a
callable bound is (`borrow.live`).

```silver error="this lambda keeps a view that it is lent only for one call"
import std.mem.vec;
void show<F{void(&i64)}>(F f) {
    i64 local = 2;
    f(&local);
}
i32 main() {
    Vec<&i64> kept;
    show((&i64 x) [&mut kept] => { kept.push(x); });
    return 0;
}
```

**`call.lambda-result`** Without a type to return, a lambda that returns `&place` returns
a reference, not a raw pointer. If it chooses between that and `null` or another raw
pointer, the result is a raw pointer. As for any function, it cannot refer to something the
lambda owns (`borrow.live`).

```silver error="returned reference does not outlive the function"
&i64 leak() {
    i64 n = 1;
    let read = () [move n] => &n;
    return read();
}
i32 main() { return i32.low_bits(*leak()); }
```

**`call.fn-pointer`** A lambda that captures nothing converts to a function pointer.
One that captures does not: it keeps its own type.

```silver error="a function pointer has no room for what a lambda captures"
type Op = i64(i64);
i32 main() {
    i64 step = 5;
    Op add = (x) [copy step] => x + step;
    return 0;
}
```

Tests: `closure_*`, `view_closure_*`

## Match

**`match.arms`** `match v { pattern: result, ... }` tries the arms from top to bottom
and evaluates the first that fits. It is an expression, and every arm has the
same type. A block arm `{ ...; e }` gives its last expression.

**`match.guard`** `pattern, condition: result` fits only if the condition also holds.

**`match.pattern`** A pattern is one of these:

| Pattern | Fits |
| --- | --- |
| `_` | Anything |
| `name` | Anything, and names it |
| `12`, `-12`, `1.5`, `-1.5`, `'a'`, `"text"`, `true` | An equal value (`expr.compare`) |
| `a..b`, `a..=b` | A value in an exclusive (`a <= v < b`) or inclusive (`a <= v <= b`) range |
| `nan`, `inf`, `-inf` | Floating-point NaN (quiet or signaling, any sign/payload), `+inf`, or `-inf` |
| `Variant`, `Enum.Variant` | That variant |
| `Variant(a, _)` | That variant, and names its payload |
| `[a, [b, _]]` | A tuple, element by element |

A capitalized name is a variant. `nan` and `inf` are special only as whole arm
patterns on floating-point scrutinees (they remain ordinary identifiers in
expressions and are rejected on non-float scrutinees); `-nan` and overflowing
float pattern literals are compile-time errors. Range patterns (`a..b` and
`a..=b`) match integer types and `char` (plus `char` literals up to `U+00FF` on
`u8`), accept literals, constants, and runtime expressions as bounds, and reject
constant ranges that are empty or reversed (`5..5`, `5..1`, `5..=1`). Any other
lowercase name is a new variable. `0.0` and `-0.0` match the same values
(`expr.compare`). There are no patterns for alternatives.

**`match.exhaustive`** The arms must cover every value. An arm with a guard does not
count. An enum is covered when every variant is, and a `bool` when `true` and
`false` are. For `str`, numbers and other types, one arm must be `_` or a name.

```silver prints="nan -inf zero other below"
str kind(f64 x) {
    return match x { nan: "nan", -inf: "-inf", inf: "inf", 0.0: "zero", _: "other" };
}
i32 main() {
    @print("{} {} {} {} ", kind(0.0 / 0.0), kind(-1.0 / 0.0), kind(-0.0), kind(1.5));
    @println("{}", match 3 - 4 { -1: "below", _: "elsewhere" });
    return 0;
}
```

```silver error="'nan' pattern is only valid"
i32 main() { return match 3 { nan: 1, _: 0 }; }
```

```silver error="no arm covers 'Blue'"
enum Color { Red; Green; Blue; }
i32 main() {
    Color c = Color.Red;
    return match c { Red: 0, Green: 1 };
}
```

```silver error="add a '_' arm"
i32 name(i32 n) { return match n { 1: 10, 2: 20 }; }
i32 main() { return name(7); }
```

```silver prints="digit lower dynamic"
str classify(char c) {
    return match c { '0'..='9': "digit", 'a'..='z': "lower", _: "other" };
}
i32 main() {
    i32 lo = 10;
    i32 hi = 20;
    str span = match 15 { lo..hi: "dynamic", _: "outside" };
    @println("{} {} {}", classify('7'), classify('m'), span);
    return 0;
}
```

```silver error="empty range pattern"
i32 main() { return match 3 { 5..1: 1, _: 0 }; }
```

**`match.move`** Naming a payload borrows or copies it. `Variant(move a)` takes it
out, and the matched value is then moved from.

Tests: `match_*`

## Statements

**`stmt.if`** `if (condition) { ... } else { ... }`. The braces are required. `if` is a
statement and has no value.

**`stmt.if-let`** `if let Pattern = value { ... } else { ... }` runs the first block
when the pattern fits. It takes no parentheses and no guard.

Tests: `if_let_*`

**`stmt.loop`** `while (condition) { ... }`, and `for (T i = a; condition; step) { ... }`,
whose first part must declare a variable. `break;` leaves the innermost loop and
`continue;` starts its next turn. Loops have no labels and yield no value, so
`break value;` is an error.

Tests: `retired_break_value`

**`stmt.for-in`** `for x in e { ... }` calls `into_iter` on `e`, then `next` until it
gives `None`. `a..b` counts over an integer type or `char` from `a` up to but
not including `b`, and `a..=b` counts through `b` (including the maximum of its
type without wrapping). `char` ranges skip the Unicode surrogates
(`U+D800`..=`U+DFFF`). A `for` range whose constant bounds have `a > b` is a
compile-time error suggesting `(b..a).reverse()` or `(b..=a).reverse()`; runtime
bounds with `a > b` run zero times. Outside a direct `for` header, `a..b` and
`a..=b` produce copyable `Range<T>` and `RangeInclusive<T>` values from
`std.range` (imported automatically) with `.reverse()`, `.contains(v)`,
`.is_empty()`, and `Iterator` methods. An array, or a tuple with elements of
one type, gives its elements. `for [a, b] in e` takes each element apart.
`for const x in e` makes `x` constant. `for x in &e` borrows the items;
`for *x in e` and `for const *x in e` are errors that say so.

```silver prints="0 1 2 0 1 2 3 3 2 1 a1 b2"
for i in 0..3 { @print("{} ", i); }
for i in 0..=3 { @print("{} ", i); }
for i in (1..=3).reverse() { @print("{} ", i); }
[str, i32] pairs[2] = { ["a", 1], ["b", 2] };
for [name, n] in pairs { @print("{}{} ", name, n); }
```

```silver error="(1..5).reverse()"
i32 main() {
    for i in 5..1 { @println("{}", i); }
    return 0;
}
```

Tests: `iterate_*`, `range_for_*`, `range_user_type`, `retired_pointer_binding`

**`stmt.defer`** `defer s;` or `defer { ... }` runs when the enclosing block is left, by
any route. Several run in reverse order. `return e;` evaluates `e` first. A
deferred statement cannot leave its block with `break`, `continue` or `return`.

```silver prints="body second first 1"
i32 count() {
    i32 n = 1;
    defer n = 5;
    return n;
}
i32 main() {
    {
        defer @print("first ");
        defer @print("second ");
        @print("body ");
    }
    @println("{}", count());
    return 0;
}
```

Tests: `defer_*`, `view_defer_after_drop`

**`stmt.expr`** An expression followed by `;` is a statement. Its result is
destroyed at once. A discarded expression of type `Result<T, E>` is an error.
This includes a `wait`, a loop increment and each arm (including its block
tail) of a discarded `match`. An assignment stores the value. A binding,
including `let _ = expression;`, also counts as a use.

```silver error="ignored Result"
import std.result;
Result<i32, i32> save() { return Ok(1); }
i32 main() { save(); return 0; }
```

Tests: `ignored_result*`
