# Open questions

Two lists. **Decisions** are rules that nobody has settled. The maintainer
settles them, and a pull request must not settle one in passing. **Deviations** are
places where the rule is clear and the compiler does not follow it yet. All of them
were seen on `main` at `467df0b`.

Remove an entry in the change that settles or fixes it. The IDs are not reused.

## Decisions

| ID | Question | Today | Recommendation |
| --- | --- | --- | --- |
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
