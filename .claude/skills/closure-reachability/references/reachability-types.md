# Reachability Types

Yuyan Bao, Guannan Wei, Oliver Bračevac, Yuxuan Jiang, Qiyang He and Tiark Rompf.
"Reachability Types: Tracking Aliasing and Separation in Higher-Order Functional Programs",
OOPSLA 2021, article 139. <https://doi.org/10.1145/3485516>, author copy at
<https://www.cs.purdue.edu/homes/rompf/papers/bao-oopsla21.pdf>, code at
<https://github.com/tiarkrompf/reachability>

These notes are in our own words, with the paper's section numbers.

## What it is

A type system that records which variables a value may reach. It allows sharing, and
lets a function demand separation. Uniqueness and moves come on top, as effects.

## Qualifiers (section 2.1)

- A qualifier is either `⊥`, "untracked", or a set of variables.
- The empty set means "fresh": tracked, and not reachable from any variable in scope yet. It is
  **not** the same as untracked. Fresh does not mean unique in the whole program either.
- It is an upper bound: "may reach".
- An untracked value can be used as tracked, never the reverse.

## Functions (sections 2.2 and 2.3)

- A function reaches what its free variables reach.
- An argument has to be separate from the function's own reach, unless the parameter's
  type says which overlap is allowed. Overlap with other variables is fine, because the function cannot see it.
- A result can come from the environment, from an argument, or be fresh. The type can name
  the parameter, and the call puts the real argument in its place.
- When a closure leaves the scope of a variable it captured, that variable has no name outside. Dropping
  the name from the result type would make each returned reference look
  fresh, which is wrong. So the name is replaced by a reference to the function itself:
  "the result reaches whatever this closure reaches".

Section 2.4 gives patterns built from this: two closures over one hidden counter, a `par`
that needs two separate functions, a capability that cannot leave its block, and
borrowing as a block that cannot reach the original.

## The proof (section 3.7)

Progress, preservation, and preservation of separation (Corollary 3.4): two terms that reach
disjoint sets still do after each runs. In the base system a mutable cell holds only
untracked values.

## Effects (section 4)

- Effects are ordered: none, read, write, kill. Nothing may follow a kill on the same
  variable.
- `move` kills every alias of its operand and returns a fresh value. `swap` kills the
  aliases of the value it puts in (section 4.3).
- With effects, two computations may run in parallel when whatever both can reach is only read
  (section 5.3).
- Section 4.4 shows a trap: a function that kills a local and then returns it. The caller sees a
  fresh value. The paper lists fixes and does not build one in. Silver's nearest
  case is `move *r` through a `&mut`. `own.refill` settles it: the function has to put a value back.

## Limits

- Tracking is deep: a qualifier covers everything reachable, so two disjoint fields of
  one value are not told apart. Section 3.9 sketches field paths as an extension.
- The soundness of the effect system comes from an earlier generic framework, and the
  argument is a sketch.
- The paper's system is a small functional language. It has no destructors, no stack
  storage and no layout.

## Follow-up

Haotian Deng, Siyuan He, Songlin Jia, Yuyan Bao and Tiark Rompf, "Complete the Cycle:
Reachability Types with Expressive Cyclic References", <https://arxiv.org/abs/2503.07328>
(version 3, August 2025). It names three limits of the earlier systems: no cyclic references,
deep tracking only, and referents that cannot leave the scope they were made in. It lifts all
three, with a machine-checked proof. We read its introduction, not the whole paper.

## Check of our earlier summary

We described it as tracking what a closure can reach, for aliasing between closures and
arguments. That holds. What the summary left out is that sharing is allowed by default here, so
the system is not a borrow checker until effects are added.
