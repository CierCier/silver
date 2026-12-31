# Safety

Silver has no `unsafe` keyword. The compiler finds the operations it cannot prove
safe, warns about each, and compiles the program.

**`safe.goal`** A program without a warning from `safe.ops` should have no undefined
behaviour. That is the goal and not yet a guarantee: issue
[#110](https://github.com/CierCier/silver/issues/110) tracks the remaining work.

## Traps

**`safe.trap`** These stop the program in every build, whatever the optimization level:

- an index out of bounds in an array, `Vec` or `Slice`
- integer `/` or `%` by zero, or dividing a signed type's minimum by `-1` (`expr.divide`)
- an integer `<<` or `>>` with a negative count or a count at least the type's width (`expr.bits`)
- `unwrap()` on `None` or `Err`, and `unwrap_err()` on `Ok`
- waiting for a task that never started
- a kernel trap, dispatch failure, or invalid residency (`kernel.trap`, `kernel.dispatch`, `kernel.residency`)
- a call to `abort()`

A trap does not run `defer` statements or destructors.

```silver trap
import std.optional;
Optional<i32> none = Optional<i32>.none();
i32 value = none.unwrap();
```

Tests: `array_index_out_of_bounds`, `vec_index_out_of_bounds`, `optional_unwrap_none`

## Inferred unsafe code

**`safe.ops`** These operations are unsafe:

- reading, writing, indexing or slicing through a raw pointer, except a field of `self`
- arithmetic on a raw pointer
- casting an integer to a pointer, a pointer to another pointee type, or to or from a function type
- `@memcpy`, `@memmove`, `@memset`, `@drop_in_place` and `asm`
- calling a function with a non-Silver ABI
- calling a function that `safe.propagate` marks

Making, copying and comparing pointers (including `null` and `Ptr<T>(null)`) is
safe, and so is casting to `void*` / `Ptr<void>`, casting a pointer to an
integer, casting between `u8*` and `i8*`, and adding or removing `const`. Pointer
casts written `Ptr<T>(value)` follow the same rules as `(T*)value`.

**`safe.warning`** Each unsafe operation gives a warning that names it. The unsafe scope
is the innermost block around the operation. The language server marks that block.
`-Wno-unsafe` turns the warnings off and `-Werror` makes them errors.

**`safe.propagate`** Calling a function is unsafe if the function does an unsafe
operation with one of its raw pointer parameters, or returns a pointer it made
with an unsafe cast. This passes on through callers until one supplies a pointer
to its own locals. It does not follow method calls yet.

**`safe.marker`** `#[safe]` on a struct promises that its raw pointers are guarded, so that it
can cross threads (`thread.send`). The compiler trusts it.

Tests: `unsafe_*`

## Undefined behaviour

**`safe.undefined`** A program is undefined if it does one of these. Each needs an
operation from `safe.ops`:

- uses a raw pointer that is null, misaligned, outside its object, or whose
  target is gone
- writes through a pointer to memory that is read-only, or that a live `&T` refers to
- makes a reference, `bool`, `char`, `str` or enum with a value its type does not have
- lets two threads use the same memory without synchronization, where one of them writes
- calls foreign code with a signature that does not match, or breaks a function's
  documented contract
