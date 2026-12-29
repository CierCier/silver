# Open questions

Two lists. **Decisions** are rules that nobody has settled. The maintainer
settles them, and a pull request must not settle one in passing. **Deviations** are
places where the rule is clear and the compiler does not follow it yet. All of them
were seen on `main` at `467df0b`.

Remove an entry in the change that settles or fixes it. The IDs are not reused.

## Decisions

| ID | Question | Today | Recommendation |
| --- | --- | --- | --- |
| `Q4` | Should `str` convert to `u8*` on its own? ([#123](https://github.com/CierCier/silver/issues/123)) | `str` converts to `u8*` without a cast. | Make `str` to `u8*` an error: it breaks `borrow.shared-read` without a cast. |
| `Q5` | Can a generic body use `a + b`, or copy an `a`, without a bound? ([#179](https://github.com/CierCier/silver/issues/179)) | Yes. It is checked for each use of the generic, and the error points into its body. Numbers do not implement `Add`, so the bound cannot be written for them. | Require the bound, as `generic.checked-once` does for methods, once the built-in types implement the operator traits. |
| `Q6` | What does a cast give when the value does not fit the target? ([#121](https://github.com/CierCier/silver/issues/121)) | A float outside the integer's range gives an arbitrary number. `(Color)7` and `(char)0xD800` give values that the type does not have. So does a `u16` of `0xD800`, which converts to `char` on its own. A `match` on such an enum can crash. | Saturate floats, as Rust does. Make integer to enum, and integer to `char`, go through a checked function. Keep only `u8` to `char` implicit. |
| `Q7` | How does a program choose between two methods with the same name? | It cannot. The call is an error (`trait.same-name`). | Keep the error, and add a way to name the trait. |
| `Q8` | Is `1..5` in a pattern inclusive? | The parser reads `..` as inclusive and `...` as exclusive, the reverse of what `for` does. The checker then rejects both. | Exclusive, the same as in `for`. |
| `Q9` | How does Silver become memory safe? ([#137](https://github.com/CierCier/silver/issues/137)) | Borrow checks within one function, with the known gaps in [#110](https://github.com/CierCier/silver/issues/110). | See the issue. |
| `Q10` | What does 1.0 promise? | Nothing is written down. | The model under "At 1.0" in [Changing Silver](changing-silver.md). |

## Deviations

**`D13`** `type.scalar`: `c32`, `c64`, `c80` and literals such as `3.5i` are reserved for
complex numbers, but no program can use them.

```silver rejected="not supported"
c64 z = 3.5i;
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

**`D38`** `kernel.group`, `kernel.local`, `kernel.uniformity`: phase-structured
`Group<D, S>`, `Local<T, D, S>`, `GroupOutput<T, D>`, group collectives, and
compile-time uniformity analysis are not yet implemented.

**`D39`** `kernel.queue`: opt-in asynchronous `Queue` execution is not yet
implemented.

**`D40`** `kernel.backends`: backend-neutral `KernelModule` payloads,
`KernelError.Unsupported(str)`, Vulkan compute (`std.kernel.vulkan`), and
`std.kernel.gpu` discovery are not yet implemented.

**`D41`** `match.pattern`: the grammar allows any pattern as a payload, but the
compiler accepts only a name, `_`, `move` and `[...]` there. It rejects the
others, such as `Pair(-1, x)`. A guard does the same job: `Pair(a, x), a == -1`.

**`D42`** `kernel.data`: only a kernel checks that elements are pointer-free, so
host code can make a `Tensor` of pointers.

```silver accepted
import std.kernel;
i32 main() {
    let t = Tensor<i32*, 1>.zeros({ 1 });
    return (i32)t.len() - 1;
}
```

**`D43`** `own.refill`: in a `*self` method, a call that takes a field by value, such as
`self.x.unwrap()`, is accepted, and the owner destroys the value again. `move self.x`
is checked.

```silver wrong="drop drop"
import std.optional;
struct D { i32 n; }
impl Drop for D { void drop(*self) { @print("drop "); } }
struct Pair { Optional<D> d; }
impl Pair { void clear(*self) { D _taken = self.d.unwrap(); } }
i32 main() {
    Pair p = { .d = Some({ .n = 1 }) };
    p.clear();
    return 0;
}
```

**`D44`** `own.drop-assign`: in a `*self` method, assigning a field or `*self` does not
destroy the value it held. Call `self.x.drop()` first. This example should print
`1 2`.

```silver wrong="2"
struct D { i32 n; }
impl Drop for D { void drop(*self) { @print("{} ", self.n); } }
struct Pair { D d; }
impl Pair { void set(*self) { self.d = { .n = 2 }; } }
i32 main() {
    Pair p = { .d = { .n = 1 } };
    p.set();
    return 0;
}
```

**`D45`** `own.refill`: `r.drop()` followed by `*r = value` destroys the old value
twice if `r` refers into a container, such as a `Vec`. It should print `1 2`.
Assign without the `drop` instead.

```silver wrong="1 1 2"
import std.mem.vec;
struct D { i32 n; }
impl Drop for D { void drop(*self) { @print("{} ", self.n); } }
void replace(&mut D r) { r.drop(); *r = { .n = 2 }; }
i32 main() {
    Vec<D> v;
    v.push({ .n = 1 });
    replace(v.get_mut(0));
    return 0;
}
```
