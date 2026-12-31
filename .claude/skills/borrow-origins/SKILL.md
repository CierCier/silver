---
name: borrow-origins
description: Use when changing or reviewing Silver's borrow checker (loans, reborrows, `&mut` arguments, struct or tuple literals that borrow, loops, returned references, lifetimes). Working notes from the Oxide paper, mapped to borrow_check.
---

# Borrow origins

What Silver takes from Oxide: a reference is only as good as the set of places it
may have come from, and every use of a place is checked against the live sets.

These are working notes, not rules. [docs/spec](../../../docs/spec/README.md) decides
what Silver means; rule IDs below point there. The paper notes, with section
numbers, are in [references/oxide.md](references/oxide.md). What the compiler does was
checked at `4fe4933`, so check it again before relying on it.

## The two models side by side

| Oxide | `semantic/borrow_check/` |
| --- | --- |
| place `x.a.b` | a `Slot` with its chain of parents (`field_slot`, `enclosing`) |
| loan `uniq p` or `shrd p` | `Loan`, and `Root`: one slot under one loan |
| region: a set of loans | the roots of a holder slot, in `State` |
| frame typing: values already computed | `hold` and `release` |
| join of two branches | `State::join` |
| loop | `walk_loop`, repeated until nothing changes |
| assignment kills old loans | `forget_tree`, `revive_tree` |
| garbage collection of loans (NLL) | none: `access` marks a loan stale, and `check_fresh` reports it at the next use |
| `*x` for a `&mut x` | the pointee slot of a parameter, or the `REFERENT` slot of a local or a field |
| abstract region of a parameter | the `CALLER` marker |

Oxide puts regions in types. Silver puts roots on variables, so a type says only
whether it can hold a borrow (`Index::carries`), not which one.

## Rules to follow

1. **Every borrow has origins.** An expression that makes or passes on a reference
   returns the roots it may point into. No roots means "nothing to track". It must
   never mean "I don't know". If the origin is unknown, report that.
2. **Check a use by overlap.** Two places conflict if one is a prefix of the other
   and either use is mutable. `p.a` and `p.b` do not conflict (`borrow.place`).
3. **A use through a reference is a use of what it refers to.** Follow its origins,
   and theirs, to the end. This holds for a parameter, a local and a field alike.
4. **Passing or copying a `&mut` is a borrow, not a read.** `f(x)` with `&mut T x`
   means `f(&mut *x)`. The result's origins are `*x` and everything `x` came from.
   `let y = x` has to move `x`, because `own.copy` lists shared references only.
5. **A reborrow does not conflict with its own source.** While `y = &mut *x` is in
   use, `y` may write and `x` may not. Exclude the chain that `y` came through, and
   nothing else.
6. **Never get `&mut` through `&`** (`borrow.shared-read`).
7. **Hold what is already evaluated.** While part `n` of a call, tuple, array or
   struct literal is evaluated, the borrows in parts `1..n` are live.
8. **Branches join by union. Loops run to a fixpoint.**
9. **Overwriting a whole reference drops its old origins.** Writing through a
   reference (`h.r = v` with `&mut H h`) adds origins and drops none, because the
   write may hit any of several places.
10. **A call is checked against the signature.** The body has to satisfy the
    signature, and the caller must not look further (`borrow.result`).

## What works

Rule 2, by place:

```silver run
struct P { i32 a; i32 b; }
i32 main() {
    P p = { .a = 1, .b = 2 };
    &mut i32 x = &mut p.a;
    &mut i32 y = &mut p.b;
    *x = 3;
    *y = 4;
    return p.a + p.b - 7;
}
```

Rule 7, in a call:

```silver error="cannot borrow 'a' as mutable more than once at a time"
void two(&mut i32 a, &mut i32 b) { *a = 1; *b = 2; }
i32 main() {
    i32 a = 1;
    two(&mut a, &mut a);
    return 0;
}
```

Rule 8, for a branch and for the way back round a loop:

```silver error="cannot assign to 'a' because it is borrowed"
i32 a = 1;
i32 b = 2;
&i32 r = &a;
if (b > 1) { r = &b; }
a = 5;
@println("{}", *r);
```

```silver error="cannot assign to 'a' because it is borrowed"
i32 a = 1;
i32 b = 2;
&i32 r = &b;
for i in 0..3 {
    if (*r > 100) { break; }
    r = &a;
    a = 5;
}
```

Rule 9, for a whole reference:

```silver run
i32 a = 1;
i32 b = 2;
&i32 r = &a;
r = &b;
a = 5;
@println("{}", *r);
```

Rules 3 and 4, for a `&mut` that is passed on, used by a method, or reborrowed
(`borrow.reborrow`):

```silver error="cannot borrow 'v' as mutable because it is already borrowed as shared"
import std.mem.vec;
import std.slice;
void grow(&mut Vec<i64> v) { v.push(2); }
i64 f(&mut Vec<i64> v) {
    [i64] s = v.as_slice();
    grow(v);
    return s[0];
}
i32 main() {
    Vec<i64> v;
    v.push(1);
    i64 _used = f(&mut v);
    return 0;
}
```

```silver error="cannot borrow 'x' as mutable because it is already borrowed as shared"
import std.mem.vec;
Vec<i64> v;
v.push(1);
&mut Vec<i64> x = &mut v;
&i64 first = x.get_ref(0);
x.push(2);
i64 _used = *first;
```

```silver error="cannot borrow 'x' as mutable because it is already borrowed as shared"
import std.mem.vec;
Vec<i64> v;
v.push(1);
&mut Vec<i64> x = &mut v;
&mut Vec<i64> y = &mut *x;
&i64 first = y.get_ref(0);
x.push(2);
i64 _used = *first;
```

```silver error="cannot assign to 'x' because it is borrowed"
i32 a = 1;
&mut i32 x = &mut a;
&mut i32 y = &mut *x;
*x = 2;
*y = 3;
```

```silver error="cannot assign to 'x' because it is borrowed"
i32 a = 1;
&mut i32 x = &mut a;
&mut i32 y = x;
*x = 2;
*y = 3;
```

Rule 7, in a literal:

```silver error="cannot borrow 'x' as mutable more than once at a time"
struct T { &mut i32 a; &mut i32 b; }
void two(&mut i32 a, &mut i32 b) { *a = 1; *b = 2; }
i32 main() {
    i32 x = 1;
    T t = { .a = &mut x, .b = &mut x };
    two(t.a, t.b);
    return 0;
}
```

## Known gaps

The block below compiles today and should be an error. It breaks `borrow.result`, with
no unsafe warning. `check_spec.py` fails once it is fixed: turn it into an `error` block
then.

### The result of a call depends on the callee's body

This is rule 10. `returned_parameters` reads the body and drops the parameters that it
does not return. `borrow.result` keeps all of them borrowed.

```silver accepted
&i64 first(&i64 a, &i64 b) { return a; }
i32 main() {
    i64 x = 1;
    i64 y = 4;
    &i64 r = first(&x, &y);
    y = 9;
    return i32.low_bits(*r - 1);
}
```

This is not a memory error: `r` does point to `x`. The harm is that an edit to a body
breaks its callers, and that the answer depends on whether the body is loaded. With
`first` in an imported module, the same program is rejected with the cache and
accepted with `--no-cache`. Either the compiler or `borrow.result` has to change, and
that is the maintainer's choice.

## What not to copy

- **Annotations.** The calculus writes every region, but that is not a cost of the
  idea. See the correction in the reference.
- **Moving only out of places.** Oxide cannot move through a reference at all.
  Silver allows `move *r` (`own.move-reference`), and `own.refill` makes the function
  put a value back on every path. So the caller never sees an empty place.
- **Leaving out two-phase borrows.** Silver accepts `v.push(v.len())`. Keep it.
- **The soundness claim.** Oxide's proof covers Oxide. It says nothing about Silver.

## Before a pull request

Try the change in each of these shapes. In past bugs one shape worked and the next did
not.

- the reference is a local, a parameter, a field, an element
- it is used by a call, a method, a reborrow, a plain copy
- it sits in a call, a struct literal, a tuple, an array, a closure
- the second use comes after a branch, in the next loop round, in a `defer`
- the callee is in the same file, or imported, with and without `--no-cache`

Then run `python3 tests/run_safety_tests.py borrow_ view_`, and
`python3 scripts/check_spec.py --notes .claude/skills`. For a program that was
accepted, build it with `--sanitize=address` before calling it a memory error.

## What waits on Q9

`Q9` ([#137](https://github.com/CierCier/silver/issues/137), how Silver becomes memory safe) is not decided. The
rules above are needed by every path that keeps references and moves:

- **Path A** (lifetimes) also needs origins in types: a region per reference
  parameter, `where 'a: 'b`, and roots that belong to a type argument. Lifetime
  names, which `borrow.lifetime` now rejects, would return as checked syntax.
- **Path B1** (second-class references) needs rules 1 to 10 inside a function. It
  drops origins in types, because no type outlives the call.
- **Path B2** (garbage collection) removes dangling references, not exclusivity.
  Rules 2 to 5 would still matter for views into a buffer that moves and for threads.
