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
