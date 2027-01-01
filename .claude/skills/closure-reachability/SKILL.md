---
name: closure-reachability
description: Use when working on closures, captures, callable bounds, iterator adapters, launch closures, or aliasing between a call's arguments and what the callee captured in Silver. Working notes from the Reachability Types paper.
---

# Closure reachability

What Silver takes from reachability types: a closure reaches everything it captured.
Calling it, storing it or sending it to a thread touches all of that.

These are working notes, not rules. [docs/spec](../../../docs/spec/README.md) decides
what Silver means; rule IDs below point there. The paper notes are in
[references/reachability-types.md](references/reachability-types.md). What the
compiler does was checked at `4fe4933`, and for nested captures with
[#331](https://github.com/CierCier/silver/issues/331).

## The two models side by side

| Paper | Silver |
| --- | --- |
| qualifier: the variables a value may reach | the roots of a holder slot (`State`) |
| untracked (`⊥`) | no roots, and a type for which `Index::carries` is false |
| a qualifier followed through what it names | `check_fresh` and `first_dead`: a root that holds views is read through |
| fresh (`∅`): tracked, reachable from nowhere else | no equivalent |
| a function's qualifier: all its free variables | the capture list (`call.capture`). The closure is a generated struct that holds them |
| argument separate from the function | the overlap check on held roots in `arguments` |
| self-reference of an escaping closure | no equivalent |
| effects `rd`, `wr`, `kill` | `Access` |

## Rules to follow

1. **A closure's borrows are the union of its captures**, and of what the captures borrow
   in turn. The list says which are borrows: `&x` and `&mut x`. `copy x` and `move x` hold
   the value, with the borrows that are in it.
2. **The borrow lasts as long as the closure can be called**, not as long as its body runs.
3. **A call uses the captures and the arguments together.** An argument may overlap a
   capture only if both uses are reads.
4. **A result may reach what the closure captured, and what it was given.** Keep both.
5. **A closure that leaves its scope keeps its identity.** If two calls can return a
   reference to one captured variable, the results alias each other and the closure. They are
   not fresh.
6. **"Untracked", "fresh" and "unknown" are three answers.** Silver records all three
   as "no roots". That is right only for the first.
7. **Moving a value ends every alias of it**, also through a closure.
8. **Two threads may share what both only read.** A write to something both can reach is
   an error (`borrow.exclusive`, `thread.borrow`), unless it goes through a lock
   (`thread.shared`, `thread.lock`).

## What works

Rule 3, with an overlap and without:

```silver error="cannot borrow 'c' as mutable more than once at a time"
void apply<F{void(i64)}>(F f, &mut i64 n) { f(1); *n = 5; f(2); }
i32 main() {
    i64 c = 0;
    apply((i64 x) [&mut c] => { c += x; }, &mut c);
    return 0;
}
```

```silver run
void apply<F{void(i64)}>(F f, &mut i64 n) { f(1); *n = 5; f(2); }
i32 main() {
    i64 c = 0;
    i64 d = 0;
    apply((i64 x) [&mut c] => { c += x; }, &mut d);
    return i32.low_bits(c + d - 8);
}
```

Rule 1, through a struct field (`closure_capture_carries_borrow` has the other shapes):

```silver error="cannot assign to 'n' because it is borrowed"
struct Holder { &i64 r; }
i32 main() {
    i64 n = 1;
    Holder h = { .r = &n };
    let f = () [&h] => *h.r;
    n = 2;
    return i32.low_bits(f());
}
```

A closure can also store one capture, or an argument, in another capture. Its body is
checked first and leaves a summary (`Kept`). The function around it applies the summary
when it makes the closure, and for an argument when it calls the closure or passes it on:

```silver error="cannot assign to 'b' because it is borrowed"
struct Holder { &i64 r; }
i32 main() {
    i64 a = 1;
    i64 b = 2;
    Holder h = { .r = &a };
    let set = (&i64 x) [&mut h] => { h.r = x; };
    set(&b);
    b = 3;
    return i32.low_bits(*h.r);
}
```

A method that stores one field through another has a summary too (`borrow_check/flows.rs`),
which every call applies:

```silver error="reference to a block-local value escapes its scope"
struct Holder { &i64 r; }
struct Setter { &mut Holder h; &i64 value; }
impl Setter { void set(&mut self) { self.h.r = self.value; } }
i32 main() {
    i64 a = 1;
    Holder h = { .r = &a };
    { i64 b = 2; Setter s = { .h = &mut h, .value = &b }; s.set(); }
    return i32.low_bits(*h.r);
}
```

Rule 2. The paper accepts two closures that change one variable, as long as they
are not run in parallel. Silver does not, because each one holds a `&mut`:

```silver error="cannot borrow 'c' as mutable more than once at a time"
i64 c = 0;
let up = () [&mut c] => { c += 1; };
let down = () [&mut c] => { c -= 1; };
up();
down();
up();
```

```silver error="cannot assign to 'k' because it is borrowed"
i64 k = 3;
let f = (i64 x) [&k] => x + k;
k = 4;
@println("{}", f(1));
```

Rule 4, for a result and for a lazy adapter:

```silver error="cannot borrow 'v' as mutable because it is already borrowed as shared"
import std.mem.vec;
Vec<i64> v;
v.push(3);
let f = () [&v] => v.get_ref(0);
&i64 r = f();
v.push(9);
@println("{}", *r);
```

```silver error="cannot borrow 'v' as mutable because it is already borrowed as shared"
import std.mem.vec;
import std.iter;
import std.slice;
Vec<i64> v;
v.push(3);
i64 k = 1;
let it = v.iter().map((i64 x) [&k] => x + k);
v.push(5);
i64 total = it.sum();
```

Rule 7:

```silver error="this view of 'v' is used after 'v' was moved, dropped or went out of scope"
import std.mem.vec;
import std.slice;
void eat(Vec<i64> v) { }
i32 main() {
    Vec<i64> v;
    v.push(3);
    [i64] s = v.as_slice();
    [i64] t = s;
    eat(move v);
    return i32.low_bits(t[0] - 3);
}
```

Rule 8:

```silver error="cannot borrow 'x' as mutable because it is already borrowed as shared"
i64 read(&i64 a) { return *a; }
void write(&mut i64 a) { *a = 2; }
i32 main() {
    i64 x = 1;
    Task<i64> a = launch read(&x);
    Task<void> b = launch write(&mut x);
    i64 r = wait a;
    wait b;
    return i32.low_bits(r - 1);
}
```

```silver run
i64 read(&i64 a) { return *a; }
i32 main() {
    i64 x = 1;
    Task<i64> a = launch read(&x);
    Task<i64> b = launch read(&x);
    return i32.low_bits(wait a + wait b - 2);
}
```

## Known gaps

**Rule 6: a reference made from a raw pointer has no roots**, which reads as "borrows
nothing". This is why a view can outlive a `lock` block. The examples are in
[unsafe-obligations](../unsafe-obligations/SKILL.md), because a library's contract is the
other half of the problem.

**Two borrows in one struct or tuple literal** are not checked against each other. See
[borrow-origins](../borrow-origins/SKILL.md).

**Not reachable yet: rule 5.** A function cannot return a closure that it makes over its own
variables: "a function pointer has no room for what a lambda captures". One that it was given
comes back with its borrows, which is right:

```silver error="cannot assign to 'a' because it is borrowed"
F same<F{i64()}>(F f) { return move f; }
i32 main() {
    i64 a = 4;
    let f = same(() [&a] => a);
    a = 5;
    return i32.low_bits(f() - 5);
}
```

If a change lets a function return its own closure, rule 5 comes first: a returned
`() => &T` has to say that its result lives in the closure.

## What not to copy

- **Aliasing by default.** The paper allows shared mutable aliases and checks separation only
  where it is asked for. Silver forbids them (`borrow.exclusive`).
- **Qualifiers in every type.** A capture list for each closure value gives the same
  answer inside one function.
- **The base calculus' ban on nested references.** Silver has `Vec<&T>`. The
  2025 follow-up paper relaxes the ban.
- **Effects in signatures.** `&` and `&mut` already say read and write for each parameter.

## Before a pull request

Try each of these closures: one with each kind of capture, and one that
returns a reference to a capture. Use each in these ways:

- call it twice, with a change to the captured variable in between
- pass it to a generic function with an argument that overlaps a capture
- keep it in a lazy adapter, and change the source before the adapter runs
- pass it to `launch`

Then run `python3 tests/run_safety_tests.py closure_ lambda_ view_closure callable_`, and
`python3 scripts/check_spec.py --notes .claude/skills`.

## What waits on Q9

`Q9` ([#137](https://github.com/CierCier/silver/issues/137), how Silver becomes memory safe) is not decided.

- **Path A** needs rule 5 in types: a region for each borrowed capture, as part of the
  closure's type.
- **Path B1** makes a closure that captures a reference second-class. Then rule 5 does
  not arise, because the closure cannot escape. Rules 1 to 4 stay.
- **Path B2** lets closures escape onto the heap ([#148](https://github.com/CierCier/silver/issues/148)).
  Rule 8 then matters most, since captured variables become shared mutable state.
