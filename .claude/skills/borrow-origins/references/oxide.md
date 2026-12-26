# Oxide: The Essence of Rust

Aaron Weiss, Olek Gierczak, Daniel Patterson and Amal Ahmed. arXiv 1903.00982, read in version 4
(October 2021). <https://arxiv.org/abs/1903.00982>

These notes are in our own words. Section and rule names are the paper's.

## What it is

A type system close to surface Rust, for safe Rust with non-lexical lifetimes. A
region is not a span of code. It is a set of loans: the places a reference may have
come from. The proof (progress and preservation, Appendix E) is on paper and not
machine-checked.

## Terms

- **Place** π: a variable and a path of fields, with no dereference. A **place
  expression** `p` may also dereference.
- **Loan**: `uniq p` or `shrd p`.
- **Region** `r`: a concrete one maps to a set of loans in the environment. An
  abstract one comes from the function's signature.
- **Judgment**: `Σ; Δ; Γ; Θ ⊢ e : τ ⇒ Γ′`. The environment that comes out differs from
  the one that goes in, so the system is flow-sensitive. Θ holds the types of values
  that are computed but not yet stored.

## Ownership safety (section 3.4, figure 4)

It answers one question: may `p` be used as `uniq` or `shrd` now, and which loans does
that create?

- **O-SafePlace**, for a place with no dereference. For each region in use, each loan in
  it either does not overlap the place, or both uses are shared, or every
  reference with that region is on the exclusion list for this reborrow.
- **O-Deref**, for `*p` where `p` has a reference type. Look up the loans of that
  reference. Each of them has to be safe as well, with the reference added to the
  exclusion list. The answer is all of those loans and `*p` itself.
- The use may not ask for more than the reference gives: no `uniq` through `shrd`.
- **O-DerefAbs** covers a reference whose region is abstract. There are no loans to
  look up, so the chain ends there.

Two places overlap when one is a prefix of the other or they are equal.

## Typing rules to keep in mind

| Rule | What it does |
| --- | --- |
| T-Move | Needs `uniq` safety, works on a place only, and marks it dead |
| T-Copy | Needs `shrd` safety and a type that copies |
| T-Borrow | Puts the loans from ownership safety into a region that is still empty |
| T-Seq, T-Let | Between statements, empties each region that no live type mentions. This is how NLL is modelled |
| T-Branch | Types both sides and unions their loans |
| T-While | Types the condition and body a second time, from the state after the first |
| T-Assign | Drops loans that go through the overwritten place, then stores the new ones |
| T-AssignDeref | Combines the old and new loans and drops nothing |
| T-Closure | Keeps the types of what it captured in the function's own type |
| T-AppFunction | Checks the caller's regions against the `where` bounds of the signature |

Section 3.3 shows why Θ exists: a tuple of two unique borrows of one variable. When
the second is typed, the first is in no variable yet. Without Θ it looks dead, and the
tuple is accepted. Silver has this bug in struct literals today.

## Outlives (figure 6)

An abstract region outlives any concrete one. Two concrete regions compare by the
order in which they were introduced, and their loans flow from one to the other. A
concrete region outlives an abstract one only if it was reborrowed from something that does.

## Limits

- Tested against Rust's own suite (section 3.8): 208 tests in scope behave the same, and 407 are
  excluded. The larger excluded groups are traits, the heap, enums, uninitialized
  variables, statics and constants, and out-of-scope libraries. Two-phase borrows are excluded too.
- Drops can happen at any point where they are allowed. The rules do not say when.
- No threads and no interior mutability.

## Correction to our earlier summary

We said that Oxide "needs full annotations". That is true of the calculus and not of
the approach. The implementation (section 3.8) infers the types of `let` bindings, makes a fresh
region for each borrow without one, and binds the free regions of a function at its
start. Section 5 gives the strategy: always take a new region, except where a
signature asks for a shared one. A Silver version would need regions in signatures
only, and could give those defaults.

## Read next

Polonius, Rust's next borrow checker, uses the same idea of origins. The paper calls
Oxide close to its analogue as a type system. Silver's stale mark, reported at the
next use, is nearer to Polonius than to Oxide's rules.
