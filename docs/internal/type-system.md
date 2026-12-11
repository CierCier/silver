# Expression typing

Type checking is the only place a Silver expression gets a type. Code
generation reads that type. It does not infer one from an LLVM value, and it
does not default an unknown type to `i64`.

The judgment is the usual one. Under a context Γ of locals, parameters and
the expected type (when the expression is checked against one):

```
Γ ⊢ e : τ
```

τ is stored on the expression before codegen runs.

- Stage0 stores it in the expression's type slot (`Expression.ty`). The slot
  travels with the node, including clones, so a monomorphized copy starts
  from the generic body's type. Substitution then replaces type parameters
  in that slot. A byte span is not a key: the same span occurs in imports,
  macros and lowered sugar.
- Stage1 stores it in `inferred_type` on the lowered expression. `0` and
  `TYPE_UNKNOWN` both mean "not resolved".

A program that has no τ for an expression is ill-typed, and the checker
reports why. A resolved program that still has an expression with no τ at
codegen is a compiler bug. Stage0 reports it as
`internal compiler error: no resolved type for this expression` at the sites
that used to guess from an LLVM value. Stage1 reports
`native backend cannot resolve expression-type`. `SILVER_TYPE_AUDIT=error`
makes stage0 refuse to codegen any non-generic function that still contains
an untyped expression.

## Checking and synthesis

Checking is bidirectional.

- Synthesis (`Γ ⊢ e ⇒ τ`) produces a type from the expression: a variable
  lookup, a call's return type, a field, an operator.
- Checking (`Γ ⊢ e ⇐ τ`) runs when the context already has a type: the
  left-hand side of a declaration, a `return`, a call parameter, a match
  arm beside a typed arm. A literal adopts τ when every value it can take
  fits τ. The range check is `typecheck_literal_fits` in stage1 and
  `integer_value_fits` in stage0.

An integer literal with no expected type has a default: the narrowest of
`i32`, `i64` and `i128` that holds it (else `u128`) in stage1, and `i128` in
stage0, except where overload resolution looks at the natural width
(`i32` / `i64` / `i128`). A literal is a constrained type, not a commitment
to that default. The default is only what remains when nothing else fixes it.

Generics use unification. A type parameter in a callee parameter is a
pattern; the argument type binds it. Substitution applies that binding to
the return type and to the recorded types of the instantiated body. A
parameter no argument or expected type fixes is an error. Nothing is guessed.

## Trait bounds

A call on a type parameter is typed from the one bound that declares the
method. The bound's signature is the judgment; the receiver is `Self`. The
method's own type parameters (`U` in `U echo<U>(&self, U value)`) are
unified with the argument types.

The generic body does not name a concrete function. The method's own type
parameters are unified with the argument types in both compilers, so
`v.echo(5)` has type `i32`, not the unbound name `U`. Unification walks the
parameter type: a bare `U`, a reference or pointer `&U` / `*U`, and a type
argument such as `Vec<U>` all bind `U` from the corresponding part of the
argument. `v.echo(&n)` on `U echo<U>(&self, &U value)` therefore has type
`i64` when `n` is `i64`.

When a call instantiates the body (`go<S>` for `go<T{Echo}>`), stage0
resolves the bound call against `S` and records a monomorphization request
for that call site, including the method's own type arguments. A request's
identity is the template, the substitution, and the call site's file, byte
range, and macro expansion. Two expansions of one macro are two calls even
when the copied nodes share a source range. Each call site is kept: two
calls of `push_display<i64>` are the same instance and two rewrites.

Rewriting a call to its specialization also requires the call's arguments
to bind the method's own type parameters as that specialization does. Two
copies of one generic body (`relay<T, i32>` and `relay<T, i64>`) share the
call's span; each keeps the method instance its arguments selected. As in
the checker, the first argument that mentions a type parameter binds it, so
`i32` and `i64` stay different. A later argument may reach an already bound
parameter by a conversion the checker accepted: `pick(wide, narrow)` with
`U pick<U>(&self, U a, U b)` is `pick<i64>`, not a concrete `pick(i128,
i128)` overload. A parameter whose type is fixed for every specialization
(`i64 extra`) is not compared; it may take an `i32`, or an `f32` for `f64`.
A `&U` parameter binds through a recorded pointer. Codegen emits the instance and calls it. Dropping
the request, keeping only one expansion, or renaming every copy to the
first specialization is what made `unknown method` a codegen error (#198).

## Overloads

Several functions or methods with one name are candidates. A candidate is
kept only when:

1. its arity accepts the arguments, and
2. each argument's type can satisfy the parameter, and
3. a literal argument fits the parameter (`300` does not fit `u8`).

The surviving candidate with the best score is the call's meaning. No
survivor is `no overload of method '…'` (or the free-function equivalent).
Two survivors with the same score are ambiguous for free functions. Method
resolution keeps the first of an equal score; a literal that rules one of
them out is what makes `pick(u8)` / `pick(u16)` and `s.pick(300)` select
`u16` (#220). The same score function runs in the checker and in the
backend, and the backend holds the symbol table so a literal folds the same
way in both.

## Extern functions

An `extern "C"` function is typed by its declaration, not by a Silver
function type in the symbol table. The judgment is the signature as written:

```
Γ ⊢ f(e…) : τ        when extern "C" { τ f(π…); } and each e satisfies π
```

Arguments use the declared parameter types (a variadic tail keeps C's
default promotions). The call expression's type is τ, from
`item_c_extern_function_return_type_id`, and every use of the result is
checked with the ordinary conversion rules. `bool b = putchar(65)` is a
type mismatch because `putchar` returns `i32` (#219).

## What codegen may do

Codegen may lower τ to an LLVM type, substitute a type parameter that
monomorphization has already bound, and read a local's declared type when
the expression is a use of that local. It may not:

- invent τ from the bit width or struct name of an LLVM value
- turn a missing τ into `i64`
- pick a method overload by taking the first one that has the right name

Stage0 still has a structural walk for the shapes its lowering was written
against (a literal's width, a reference versus a pointer). When that walk
has no type, it reads the checker's slot. It does not invent a type from an
LLVM value. A `for` range is the exception that must not use the walk: the
walk reports `i32` for every integer literal, while the checker types the
bounds at their natural width. The slot, the end bound, and loads of the
loop variable all use that integer type, so `for n in 4294967296..4294967297`
reads `4294967296` back. When neither the range nor its start has a recorded
integer type, the range still falls back to the emitted start value's width
(`emitted_integer_type`, a signed type). That is an LLVM-width guess the
checker-only contract does not allow; it remains until every range bound is
typed. A C-style `for (let n = …)` counter is annotated from the checker's
type like any other inferred `let`. The comparison uses that type's signedness too:
`200u8..100u8` is empty, because an unsigned compare does not read `200` as
a negative `i8`. Stage1's `llvm_expr_type` returns `inferred_type`
as soon as substitution has made it concrete.
