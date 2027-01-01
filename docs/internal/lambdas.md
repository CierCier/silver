# The declaration form of a lambda

The adopted design. The maintainer decided on 2026-12-27: the form of the declaration, and
the capture list, which is in [the spec](../spec/expressions.md) (`call.capture`).

This is a plan. The spec says what programs do today, and each rule moves there in the PR
that implements it.

## The form

```silver
i64 step = 5;
i64 add(i64) = (x) [copy step] => { return x + step; };
i64 nine = add(4);
```

- `i64 add(i64)` declares the name, the result and the parameter types.
- `(x)` names the parameters, and `[copy step]` lists the captures.
- The body is a block or an expression: `(x) [copy step] => x + step`.

An argument has no declaration, so it is only the right side:

```silver
i64 total = v.iter().map((x) [copy step] => x + step).sum();
```

The form also declares a function pointer: `i64 op(i64) = double;` replaces
`i64(i64) op = double;`. The type itself is still written `i64(i64)`, as in `F{i64(i64)}`.

It also gives a function pointer that returns a reference a spelling. Today
`&i64(&i64) f = first;` is read as a reference to a function pointer, and is an error.

## Later

- Returning a lambda that captures. Owning the captures makes it safe, but the
  function needs a way to write the result type. A function pointer has no room for them.
  The advice for a missing capture must then never be `&x` for a lambda that leaves the
  block of `x`.
- `launch` with a lambda, and lambdas in generic functions, which are errors today.
