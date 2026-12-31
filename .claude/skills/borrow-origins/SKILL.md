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

## Known gaps

Each block below compiles today and should be an error. They break
`borrow.exclusive` or `borrow.result`, with no unsafe warning. `check_spec.py` fails
once one is fixed: turn the block into an `error` block then.

### A `&mut` reference that is passed on or reborrowed

This is rules 3 and 4. An identifier argument is recorded as `Access::Read`, and
`named_storage` finds the place behind a reference only for a parameter
(`pointees`). So neither a call nor a reborrow conflicts with a live view.

```silver accepted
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

```silver accepted
import std.mem.vec;
Vec<i64> v;
v.push(1);
&mut Vec<i64> x = &mut v;
&i64 first = x.get_ref(0);
x.push(2);
i64 _used = *first;
```

```silver accepted
import std.mem.vec;
Vec<i64> v;
v.push(1);
&mut Vec<i64> x = &mut v;
&mut Vec<i64> y = &mut *x;
&i64 first = y.get_ref(0);
x.push(2);
i64 _used = *first;
```

```silver accepted
i32 a = 1;
&mut i32 x = &mut a;
&mut i32 y = &mut *x;
*x = 2;
*y = 3;
```

```silver accepted
i32 a = 1;
&mut i32 x = &mut a;
&mut i32 y = x;
*x = 2;
*y = 3;
```

With enough pushes to move the buffer, AddressSanitizer reports a
heap-use-after-free for the first three.
[#222](https://github.com/CierCier/silver/issues/222) describes the first one for
the archived compiler. The explicit forms are right: `grow(&mut *v)` on a parameter
and `grow(&mut v)` on a local are both rejected.

Fix them together: treat every use of a `&mut` value as a reborrow, and let a local
reference find its place through its roots, as a parameter does. A special case for
call arguments leaves the others open.

### Struct and tuple literals

This is rule 7. `eval_fields` does not `hold` each field as `arguments` does.

```silver accepted
struct T { &mut i32 a; &mut i32 b; }
void two(&mut i32 a, &mut i32 b) { *a = 1; *b = 2; }
i32 main() {
    i32 x = 1;
    T t = { .a = &mut x, .b = &mut x };
    two(t.a, t.b);
    return 0;
}
```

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
    return (i32)(*r - 1);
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

Try the change in each of these shapes. The gaps above are cases where one shape
worked and the next did not.

- the reference is a local, a parameter, a field, an element
- it is used by a call, a method, a reborrow, a plain copy
- it sits in a call, a struct literal, a tuple, an array, a closure
- the second use comes after a branch, in the next loop round, in a `defer`
- the callee is in the same file, or imported, with and without `--no-cache`

Then run `python3 tests/run_safety_tests.py borrow_ view_`, and
`python3 scripts/check_spec.py --notes .claude/skills`. For a program that was
accepted, build it with `--sanitize=address` before calling it a memory error.

## What waits on Q9

`Q9` in the [open questions](../../../docs/spec/open-questions.md) is not decided. The
rules above are needed by every path that keeps references and moves:

- **Path A** (lifetimes) also needs origins in types: a region per reference
  parameter, `where 'a: 'b`, and roots that belong to a type argument. Lifetime
  names, which `borrow.lifetime` now rejects, would return as checked syntax.
- **Path B1** (second-class references) needs rules 1 to 10 inside a function. It
  drops origins in types, because no type outlives the call.
- **Path B2** (garbage collection) removes dangling references, not exclusivity.
  Rules 2 to 5 would still matter for views into a buffer that moves and for threads.
