# Open questions

Two lists. **Decisions** are rules that nobody has settled. The maintainer
settles them, and a pull request must not settle one in passing. **Deviations** are
places where the rule is clear and the compiler does not follow it yet. All of them
were seen on `main` at `467df0b`.

Remove an entry in the change that settles or fixes it. The IDs are not reused.

## Decisions

| ID | Question | Today | Recommendation |
| --- | --- | --- | --- |
| `Q9` | How does Silver become memory safe? ([#137](https://github.com/CierCier/silver/issues/137)) | Borrow checks within one function, with the known gaps in [#110](https://github.com/CierCier/silver/issues/110). | See the issue. |

## Deviations

**`D13`** `type.scalar`: `c32`, `c64`, `c80` and literals such as `3.5i` are reserved for
complex numbers, but no program can use them.

```silver rejected="not supported"
c64 z = 3.5i;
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

**`D46`** `generic.checked-once`: operators (`a + b`) and copying a value of a
type parameter `T` are still checked per instantiation rather than requiring
trait and `Copy` bounds at the generic definition, until built-in types
implement the operator traits.

**`D47`** `conv.implicit`, `conv.cast`: `u16` still converts implicitly to
`char` (allowing surrogates such as `0xD800`), legacy `(T)value` float-to-integer
casts do not saturate, and legacy `(Enum)value` and `(char)value` casts are
still accepted without range or domain checks.

**`D48`** `trait.same-name`: a call on a trait-bounded type parameter
`T{Named}` is still rejected as ambiguous if the concrete type also defines an
inherent or other-trait method with the same name, and explicit
`Trait.method(...)` disambiguation syntax is not yet implemented.

**`D49`** `match.pattern`: range patterns (`a..b` exclusive and `a..=b`
inclusive) are not yet implemented; use a match guard such as
`n, n >= 1 && n < 5` in the meantime.

```silver rejected="range patterns are not supported yet"
i32 classify(i32 n) {
    return match n { 1..5: 1, _: 0 };
}
i32 main() { return classify(3); }
```
