# What lambdas cannot do yet

Lambdas, their captures and how they are declared are in [the spec](../spec/expressions.md)
(`call.lambda`, `call.capture`) and [`decl.callable`](../spec/declarations.md#variables).
This lists what is missing. None of it is designed or decided.

- Returning a lambda that captures. Owning the captures makes it safe, but the
  function needs a way to write the result type. A function pointer has no room for them.
  The advice for a missing capture must then never be `&x` for a lambda that leaves the
  block of `x`.
- `launch` with a lambda, and lambdas in generic functions, which are errors today.
- The type of a function pointer that returns a reference or a raw pointer, for a field or
  a parameter. `&i64(&i64)` is a reference to a function pointer, and `i64(i64)*` points to
  one. A variable can be declared: `&i64 first(&i64) = pick;`.
- A global or a `static` local that starts as a function. Only `null` is a constant.
- A lambda that calls itself: its name is not visible in its own body.
