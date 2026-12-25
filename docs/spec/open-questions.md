# Open questions

Two lists. **Decisions** are rules that nobody has settled. The maintainer
settles them, and a pull request must not settle one in passing. **Deviations** are
places where the rule is clear and the compiler does not follow it yet. All of them
were seen on `main` at `80e5cf4`.

Remove an entry in the change that settles or fixes it. The IDs are not reused.

## Decisions

| ID | Question | Today | Recommendation |
| --- | --- | --- | --- |
| `Q1` | What does integer overflow do? ([#129](https://github.com/CierCier/silver/issues/129)) | It wraps, in every build. Nothing is reported. | Trap in every build, as Swift does, and add named wrapping operations. A different result in debug and release builds, as in Rust, hides bugs until release. |
| `Q2` | What do `x / 0`, the lowest value divided by `-1`, and a shift by too much do? ([#129](https://github.com/CierCier/silver/issues/129)) | Division kills the program with `SIGFPE` on x86_64. A constant `5 / 0` compiles and gives an arbitrary number. So does an oversized shift. | Trap. Make it an error when the compiler knows the value. |
| `Q4` | What converts to a reference or pointer on its own? ([#123](https://github.com/CierCier/silver/issues/123), [#124](https://github.com/CierCier/silver/issues/124)) | `f(x)` borrows `x` for a `&T` parameter. `T*` converts to `&T`. `&T` converts to `T*`, which can then be written through. `str` converts to `u8*`. `T*` to `const T*`, which is harmless, needs a cast. | Keep `f(x)` for `&T`. Make the next three errors: each one breaks `borrow.shared-read` or `type.reference` without a cast. Allow `T*` to `const T*`. |
| `Q5` | Can a generic body use `a + b`, or copy an `a`, without a bound? ([#179](https://github.com/CierCier/silver/issues/179)) | Yes. It is checked for each use of the generic, and the error points into its body. Numbers do not implement `Add`, so the bound cannot be written for them. | Require the bound, as `generic.checked-once` does for methods, once the built-in types implement the operator traits. |
| `Q6` | What does a cast give when the value does not fit the target? ([#121](https://github.com/CierCier/silver/issues/121)) | A float outside the integer's range gives an arbitrary number. `(Color)7` and `(char)0xD800` give values that the type does not have. So does a `u16` of `0xD800`, which converts to `char` on its own. A `match` on such an enum can crash. | Saturate floats, as Rust does. Make integer to enum, and integer to `char`, go through a checked function. Keep only `u8` to `char` implicit. |
| `Q7` | How does a program choose between two methods with the same name? | It cannot. The call is an error (`trait.same-name`). | Prefer the type's own method to a trait's, and add a way to name the trait. |
| `Q8` | Is `1..5` in a pattern inclusive? | The parser reads `..` as inclusive and `...` as exclusive, the reverse of what `for` does. The checker then rejects both. | Exclusive, the same as in `for`. |
| `Q9` | How does Silver become memory safe? ([#137](https://github.com/CierCier/silver/issues/137)) | Borrow checks within one function, with the known gaps in [#110](https://github.com/CierCier/silver/issues/110). | See the issue. |
| `Q10` | What does 1.0 promise? | Nothing is written down. | The model under "At 1.0" in [Changing Silver](changing-silver.md). |

## Deviations

**`D1`** `match.exhaustive`: a `match` on a number or `bool` with a missing case is
accepted. If its value is used, the program crashes when it gets there
([#126](https://github.com/CierCier/silver/issues/126)).

```silver accepted
i32 name(i32 n) { return match n { 1: 10, 2: 20 }; }
i32 main() { return name(7); }
```

**`D2`** `init.before-use`: only types that move are checked. A number reads as zero. A
reference reads as null, and using it crashes
([#127](https://github.com/CierCier/silver/issues/127)).

```silver accepted
&i32 r;
@println("{}", *r);
```

**`D3`** `decl.visibility`: `private` has no effect. Another file can read a private
field and call a private function.

**`D4`** `decl.unique`: a second function with the same parameters is accepted and
ignored. So is a second field with the same name.

```silver accepted
i32 answer() { return 1; }
i32 answer() { return 2; }
i32 main() { return answer(); }
```

```silver accepted
struct Pair { i32 a; i32 a; }
i32 main() { return 0; }
```

With `--no-cache`, a function of the program's own is also ignored if an imported
module has one with the same parameters. A cached build reports it.

**`D5`** `type.size`: `@size` of an array variable gives the size of a pointer. The size
in this example is 20. `@size` of a call also makes the call.

```silver wrong="8"
i32 cells[5];
@println("{}", @size(cells));
```

**`D6`** Code that the compiler does not understand is dropped without a word. These are
an unknown attribute, an unknown ABI (read as `"C"`), the step in a slice, and
the value of a `break`.

```silver accepted
#[inlinee(always)]
i32 main() { return 0; }
```

```silver accepted
extern "banana" i32 missing(i32 x);
i32 main() { return 0; }
```

```silver accepted
import std.slice;
i32 cells[4] = { 1, 2, 3, 4 };
[i32] every_other = cells[0:4:2];
```

```silver accepted
while (true) { break 5; }
```

**`D7`** `decl.main`: other signatures are accepted. `void main()` exits with an
arbitrary status, and parameters hold arbitrary values.

```silver accepted
i32 main(str first) { return 0; }
```

**`D8`** `decl.scope`: a type named like a type parameter in the standard library
changes the library's meaning, and the errors appear in its files.

```silver rejected="slice.ag"
import std.slice;
struct T { i32 a; }
i32 main() { return 0; }
```

**`D9`** `borrow.lifetime`: a function whose only generic parameters are lifetimes
cannot be called. [#225](https://github.com/CierCier/silver/issues/225) reported
it for the archived compiler, and this one has it too.

```silver rejected="unknown function"
&i32 same<'a>(&'a i32 x) { return x; }
i32 main() {
    i32 a = 0;
    return *same(&a);
}
```

**`D10`** `trait.method`: calling a method without a receiver on a type parameter
crashes the compiler.

```silver rejected="panicked"
trait Make { i32 make(); }
struct S { i32 a; }
impl Make for S { i32 make() { return 4; } }
i32 call<T{Make}>(&T x) { return T.make(); }
i32 main() {
    S s = { .a = 1 };
    return call(&s) - 4;
}
```

**`D11`** `expr.arith`: `%` on floating-point numbers does not link.

```silver rejected="fmod"
f64 a = 5.5;
f64 b = 2.0;
@println("{}", a % b);
```

**`D12`** `own.drop`: a `Drop` whose method takes `&mut self` is not reported as a
mistake. The compiler fails later with invalid LLVM IR.

```silver rejected="invalid LLVM IR"
struct D { i32 n; }
impl Drop for D { void drop(&mut self) { } }
i32 main() {
    D d = { .n = 1 };
    return 0;
}
```

**`D13`** `type.scalar`: `c32`, `c64`, `c80` and literals such as `3.5i` are reserved for
complex numbers, but no program can use them.

```silver rejected="not supported"
c64 z = 3.5i;
```

**`D14`** Expressions cannot nest deeper than 16 levels.

```silver rejected="expression nesting exceeds maximum depth"
i32 a = (((((((((((((((((1)))))))))))))))));
```

**`D15`** `expr.comptime`: a `comptime` expression that depends on a value known only
when the program runs is accepted, and computed then.

```silver accepted
i32 x = 1;
i64 address = comptime (i64)&x;
```

**`D16`** `type.layout`: `#[align(n)]` on a struct does not change its size or alignment.
Both numbers in this example should be 16.

```silver wrong="8 4"
import std.io;
#[align(16)]
struct Aligned { u8 a; i32 b; }
i32 main() {
    @println("{} {}", @size(Aligned), @align(Aligned));
    return 0;
}
```

**`D17`** `own.drop-call`: `x.drop()` runs the `drop` method of `x` but does not destroy
its fields. [#282](https://github.com/CierCier/silver/pull/282) fixes this.

**`D18`** `lex.ident`: the compiler checks a name byte by byte, so it accepts some
letters outside ASCII after the first one. It accepts `fê` and rejects `fé`.

```silver accepted
i32 fê = 1;
```

**`D19`** `lex.keyword`: `Vec` and `Optional` are ordinary names from the standard
library, but a variable cannot be called either.

```silver rejected="unsupported expression form"
i32 Vec = 1;
```

**`D20`** `own.move`: a bare value is moved without a word, where it should be an error.
`own.move-hint` does not exist yet for the same reason. `std`, `tests` and
`examples` have about 60 places to change, not counting `launch` arguments.

```silver accepted
import std.string;
String a = String.from_str("text");
String b = a;
```

**`D21`** `own.clone`: there is no `Clone` trait. A few types, such as `String` and `Arc`,
have a method called `clone`, and `Vec` has none.

**`D22`** `own.path`: after a function empties a place through a `&mut` reference with
`move *r`, its caller can still use the place. A value that was moved on this way is
then used, or destroyed, a second time.

```silver accepted
struct D { i32 n; }
impl Drop for D { void drop(*self) { } }
void eat(D d) { }
void take(&mut D r) { eat(move *r); }
i32 main() {
    D d = { .n = 1 };
    take(&mut d);
    @println("{}", d.n);
    return 0;
}
```
