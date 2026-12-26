# Rust-Like Borrowing with 2nd-Class Values

Leo Osvald and Tiark Rompf. Scala Symposium 2017, short paper, 5 pages.
<https://doi.org/10.1145/3136000.3136010>, author copy at
<https://www.cs.purdue.edu/homes/rompf/papers/osvald-scala17.pdf>

These notes are in our own words, with the paper's section numbers.

## What it is

A sketch of Rust-like borrowing as a library for Scala. It has two parts:

- **Flow becomes scope** (section 1.1). `let y = &mut x; rest` is written as
  `bindMut(x) { y => rest }`. What a flow-sensitive checker would track, plain scoping
  now decides. The paper says this rewriting could be automatic.
- **Second-class values** model the scopes. They come from earlier work, Osvald et al.
  2016 (reference 23 of the paper).

## The rules

The three goals (section 1.1): variables have lexical scope, no mutable variable is made
out of another variable, and an immutable variable is not assigned.

A second-class value (section 2.1):

- cannot be stored in a mutable variable;
- cannot be returned from a function;
- cannot be used by a first-class function through a free variable. A closure that uses
  one is second-class itself.

A first-class value can be used as a second-class one, and not the other way round.

How that gives borrowing:

- `bindImm` takes a second-class source, so immutable names can alias each other.
- `bindMut` needs a first-class source. Every name it introduces is second-class, so no
  bound name can be the source of another mutable one.
- Whether a variable is mutable is part of its type, and that parameter is invariant, so an
  immutable variable cannot be turned into a mutable one.

The library alone has a hole: reading `ref.value` gives a first-class value that can be bound
again, or kept in an ordinary variable first. Section 2.2 closes it with macros that inspect
the syntax of the argument, and by overriding how Scala creates and assigns variables. So the
result depends on two layers: types, and syntactic checks.

## Borrowing (section 3)

A borrow is a call with a second-class parameter, or an inner scope with a second-class
local. The paper's example is a function that tries
to store its parameter in a field, which is an error once the parameter is second-class.

## Limits

- No ownership transfer (section 4). The authors argue that this is not limiting, since a call
  can alias for its duration. Transfer and lifetimes are future work (section 5), perhaps through a
  lattice of privilege levels.
- No returned references, no borrowing structs, no threads in the examples.
- It does not discuss passing one mutable variable for two parameters. By our reading, the
  rules above accept it.

## Correction to our earlier summary

We said that the paper "states soundness without giving the proof". It has no proof of
its own, and says that it relies on an extended Scala type system that is proven sound. That proof is in
the 2016 paper, and covers second-class values. It does not cover the borrowing layer
or the macros of this paper.

The reachability types paper (its section 6) adds a useful point about the 2016 proof:
the ban on returning second-class values is what makes lifetimes stack-bounded, and it is not
essential for weaker guarantees. So a Silver rule that allows some returns is
reasonable, but the 2016 proof does not cover it.

## Read next

Osvald, Essertel, Wu, González Alayón and Rompf, "Gentrification gone too far?
Affordable 2nd-class values for fun and (co-)effect", OOPSLA 2016. We have not read it.
Read it before relying on the soundness result.
