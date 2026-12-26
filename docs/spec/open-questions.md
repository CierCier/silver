# Open questions

Two lists. **Decisions** are rules that nobody has settled. The maintainer
settles them, and a pull request must not settle one in passing. **Deviations** are
places where the rule is clear and the compiler does not follow it yet. All of them
were seen on `main` at `467df0b`.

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
| `Q11` | How should compute kernels express hierarchical SPMD (workgroups, shared memory, workgroup barriers, warp/subgroup primitives, and device atomics)? | `#[kernel]` takes no arguments and uses flat element-level owner-computes SPMD. | Research hierarchical SPMD and tile designs before changing [Compute kernels](kernels.md). |
| `Q12` | How should asynchronous compute launches (command queues/streams and events) work? | Launches synchronize before returning. | Research stream/event lifetimes and memory coherence before extending [Compute kernels](kernels.md). |
| `Q13` | How should non-CUDA compute backends (Vulkan compute, OpenCL, Metal) and automatic device discovery work? | Only CPU (`std.kernel`) and CUDA (`std.kernel.cuda`) exist. | Research backend compilation targets and capability discovery before changing the spec. |
| `Q14` | Should `match` support floating-point patterns such as `nan` and finite value arms? | `match` does not match on `nan` or floating-point variants. | Decide pattern syntax (e.g. `nan` vs value bindings) and exhaustiveness rules before extending `match.pattern`. |

## Deviations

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

**`D12`** `own.drop`: a `Drop` whose method takes `self` by value is not reported as a
mistake. The compiler fails later with invalid LLVM IR.

```silver rejected="invalid LLVM IR"
struct D { i32 n; }
impl Drop for D { void drop(self) { } }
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

**`D23`** `own.refill`: a `*self` method that destroys a field by hand, with
`self.x.drop()`, is accepted, and the owner destroys the field again. The `drop`
methods in `std` do this to fields whose `drop` can run twice, against `own.drop`.

```silver wrong="drop drop"
struct D { i32 n; }
impl Drop for D { void drop(*self) { @print("drop "); } }
struct Pair { D d; }
impl Pair { void clear(*self) { self.d.drop(); } }
i32 main() {
    Pair p = { .d = { .n = 1 } };
    p.clear();
    return 0;
}
```

**`D24`** `own.element`: after `move a[i]`, assigning `a[j]` makes every element usable,
although `j` may be another index.

```silver accepted
struct D { i32 n; }
impl Drop for D { void drop(*self) { } }
void eat(D d) { }
i32 main() {
    D a[2] = { { .n = 1 }, { .n = 2 } };
    i32 i = 0;
    i32 j = 1;
    eat(move a[i]);
    a[j] = { .n = 3 };
    return a[i].n;
}
```

**`D25`** `decl.static`: a `static` local without an initializer does not compile.

```silver rejected="invalid LLVM IR"
i32 next() { static i32 n; n += 1; return n; }
i32 main() { return next() - 1; }
```

**`D26`** `kernel.rank`: `Tensor<T, 0>` and `Kernel<0>` fail with cascading
`cannot index into zero-size array` errors inside `std/kernel.ag` instead of a
single rank diagnostic.

**`D27`** `kernel.generic`: a `#[kernel]` with type parameters and a fixed rank
(no `const` rank parameter) is rejected.

```silver rejected="requires a const rank parameter"
import std.kernel;
#[kernel]
T scale1d<T{Copy}>(Kernel<1> k, Input<T, 1> src, T s) {
    return src[k] * s;
}
i32 main() {
    let dev = Device.cpu();
    let x = Tensor<f32, 1>.full({ 2 }, 3.0);
    let y = scale1d(&dev, &x, 2.0);
    return y[0] == 6.0 ? 0 : 1;
}
```

**`D28`** `kernel.device`: calling a non-generic helper function imported from
another module fails NVPTX codegen under cached builds; `--no-cache` is
currently required.

**`D29`** `kernel.tensor-send`: `Tensor<T, D>` is not yet `Send` because its
internal `KernelBuf*` field lacks synchronization and `#[safe]`.

```silver rejected="is not Send"
import std.kernel;
void drop_tensor(Tensor<f32, 1> t) { }
i32 main() {
    let t = Tensor<f32, 1>.zeros({ 4 });
    let task = launch drop_tensor(move t);
    wait task;
    return 0;
}
```

**`D30`** `kernel.cuda-portability`: `std.kernel.cuda` fails to compile on
non-Linux targets (macOS, Windows, WASI) and requires Linux glibc `dlmopen`.

**`D31`** `kernel.full-overwrite`: exhaustive `if`/`else` or `match` writes to
`dst[k]` are not yet recognized as full overwrites; only straight-line
top-level `dst[k] = expr;` before any `return` qualifies.

**`D32`** `kernel.arg-limit`: `std.kernel.cuda`'s runtime launch check accepts
`args_bytes <= 4096` without accounting for alignment padding and the 8-byte
invocation count.

**`D33`** `kernel.internal-macros`: `@kernel_module()` and `@kernel_entry(...)`
are accepted in user code instead of rejected outside lowered `#[kernel]`
dispatchers.

```silver accepted
str m = @kernel_module();
```

**`D34`** `expr.compare`: floating-point `==` lowers to `fcmp oeq` (and `!=` to
`fcmp one`), so `NaN == NaN` evaluates to `false` instead of `true`.

```silver wrong="false"
f64 nan = 0.0 / 0.0;
@println("{}", nan == nan);
```
