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

It lives in the expression's type slot (`Expression.ty`). The slot travels with
the node, including clones, so a monomorphized copy starts from the generic
body's type. Substitution then replaces type parameters in that slot. A byte
span is not a key: the same span occurs in imports, macros and lowered sugar.

A program that has no τ for an expression is ill-typed, and the checker
reports why. A resolved program that still has an expression with no τ at
codegen is a compiler bug. It is reported as
`internal compiler error: no resolved type for this expression` at the sites
that used to guess from an LLVM value. `SILVER_TYPE_AUDIT=error`
makes the compiler refuse to codegen any non-generic function that still contains
an untyped expression.

## Checking and synthesis

Checking is bidirectional.

- Synthesis (`Γ ⊢ e ⇒ τ`) produces a type from the expression: a variable
  lookup, a call's return type, a field, an operator.
- Checking (`Γ ⊢ e ⇐ τ`) runs when the context already has a type: the
  left-hand side of a declaration, a `return`, a call parameter, a match
  arm beside a typed arm. A literal adopts τ when every value it can take
  fits τ. The range check is `integer_value_fits`.

An integer literal with no expected type has a default: `i128`, except where overload resolution looks at the natural width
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

The method's own type parameters are unified with the argument types, so
`v.echo(5)` has type `i32`, not the unbound name `U`. Unification walks the
parameter type: a bare `U`, a reference or pointer `&U` / `*U`, and a type
argument such as `Vec<U>` all bind `U` from the corresponding part of the
argument. `v.echo(&n)` on `U echo<U>(&self, &U value)` therefore has type
`i64` when `n` is `i64`.

The generic body does not name a concrete function. The checker records what a
call means beside the call (`Expression::methods`):

- `Declared`: the declaration, and the type arguments of its impl and its own.
  They are in the terms of the body around the call, so substitution gives each
  instance of that body its own. Nothing infers them again.
- `Bound`: a method of a type parameter, with the trait, the argument types and
  the type arguments. When an instance (`go<S>` for `go<T{Echo}>`) gives the
  parameter its type, `TypeChecker::method_of_instance` finds the declaration.

An instance is its declaration and its type arguments. Two calls of
`push_display<i64>` mean one instance, and `f(&self, T)` and `f(&self, i64)`
stay two where `T` is `i64`, although they have one signature there.

What a method returns can differ between the types that meet a bound only where
the trait says so. An operator has no trait to say it: a body is checked with
`x + x` on a `T` as a `T`, and an instance whose `+` returns something else is
an error at the call that led to it.

A default method that bounds a name of its trait (`where Item{Mark}`) is a method
only of the types that meet the bound. The others get no instance of it.

## Overloads

Several functions or methods with one name are candidates. A candidate is
kept only when:

1. its arity accepts the arguments, and
2. each argument's type can satisfy the parameter, and
3. a literal argument fits the parameter (`300` does not fit `u8`).

The surviving candidate with the best score is the call's meaning. No
survivor is `no overload of method '…'` (or the free-function equivalent).
Two survivors with the same score are ambiguous, also when one is a type's own
method and the other a trait's, and for a call through a bound. A literal can
rule one of them out: `s.pick(300)` selects `pick(u16)` over `pick(u8)` (#220).
The same score function runs in the checker and in the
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

The compiler still has a structural walk for the shapes its lowering was written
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
a negative `i8`.
