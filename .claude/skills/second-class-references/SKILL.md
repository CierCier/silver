---
name: second-class-references
description: Use when working on what may hold, store, return or capture a reference in Silver (escape checks, Slice and iterator structs, Path B1, issues 142 to 144). Working notes from "Rust-Like Borrowing with 2nd-Class Values".
---

# Second-class references

What Silver can take from Osvald and Rompf: if a reference can only go down the
stack, no lifetime has to be written or solved. The question left for Silver is which
exceptions it needs.

These are working notes, not rules. [docs/spec](../../../docs/spec/README.md) decides
what Silver means; rule IDs below point there. The paper notes are in
[references/second-class-values.md](references/second-class-values.md). What the
compiler does was checked at `4fe4933`.

**Nothing here is adopted.** Second-class references are Path B1 of `Q9`
([#137](https://github.com/CierCier/silver/issues/137)), which the maintainer has not
decided. Use these notes to weigh a change or to prototype. Do not reject programs on
their strength.

## The rules in the paper, in Silver's terms

1. **Down is free.** A reference may be passed to a call and bound to a local.
2. **It is not stored.** Not in a mutable variable, and so not in a field, a global or
   a container.
3. **It is not returned.**
4. **It is not captured by a value that can escape.** A closure that uses a
   second-class value is second-class too, and then rules 2 and 3 hold for it.
5. **First-class becomes second-class, never the reverse.**
6. **`&` may be bound again, `&mut` may not.** While the new name is in scope, the old
   one is not a source for a second mutable name. A name that is second-class itself, such as
   a parameter, may stand for the old one. That is how the paper lends.
7. **There is no way around it by copying the value out.** The paper needs a second
   layer of checks for this. In Silver that means raw pointers: `&x` to `T*` and
   back gives a reference with no history.

## What these rules do not do

- **They do not replace the borrow checker.** They stop a reference from outliving its
  target. They do not stop `v.push(2)` while `v.get_ref(0)` is in use, or `f(&mut a, &mut a)`.
  The paper gets exclusivity by hiding the old name in a new scope, and it does not
  discuss one variable passed for two parameters. Silver needs
  [borrow-origins](../borrow-origins/SKILL.md) inside a function on every path.
- **They do not cover ownership.** The paper has no ownership transfer. Silver has `move`.

## Silver today, rule by rule

| Rule | Silver at `4fe4933` | Under strict B1 |
| --- | --- | --- |
| Store in a field | Allowed and tracked | Error |
| Store in a `Vec<&T>` | Allowed and tracked | Error |
| Store in a global | Error for a parameter's view (`CALLER`) or a local's | Error |
| Return a parameter's reference | Allowed (`borrow.result`) | Error in the paper. #142 leaves it open |
| Return a local's reference, also inside a struct | Error (`first_local`) | Error |
| Capture in a closure | Tracked as a borrow | The closure becomes second-class |
| Pass to a thread | Borrowed until `wait` (`thread.borrow`) | Needs an exception: a `Task` holds the borrow |

So Silver already accepts more than the paper, and checks it with origins.

```silver run
struct Holder { &i64 r; }
&i64 larger(&i64 a, &i64 b) {
    if (*a > *b) { return a; }
    return b;
}
i32 main() {
    i64 x = 1;
    i64 y = 4;
    Holder h = { .r = larger(&x, &y) };
    return i32.low_bits(*h.r - 4);
}
```

```silver error="returned reference does not outlive the function"
struct Holder { &i64 r; }
Holder make() {
    i64 a = 4;
    Holder h = { .r = &a };
    return h;
}
i32 main() {
    Holder h = make();
    return i32.low_bits(*h.r - 4);
}
```

```silver error="a view borrowed from a parameter cannot be kept in a global or static"
i64 zero = 0;
&i64 kept = &zero;
void keep(&i64 r) { kept = r; }
i32 main() {
    i64 a = 4;
    keep(&a);
    return 0;
}
```

Storing through `&mut H` is followed into the caller:

```silver error="reference to a block-local value escapes its scope"
struct H { &i64 r; }
void put(&mut H h, &i64 v) { h.r = v; }
i32 main() {
    i64 a = 1;
    H h = { .r = &a };
    { i64 b = 2; put(&mut h, &b); }
    return i32.low_bits(*h.r - 2);
}
```

## What strict rules would cost std

A text search over the 134 files of `std/` (not a type-checked survey) found:

- **3 structs with a reference or slice field**: `RevIter` in `std/iter.ag`,
  `SliceIter` in `std/slice.ag`, and `HttpRequest` in `std/net/http.ag`, with 4 slices.
- **24 functions that return a view.** 20 take it from a `&self` or `&mut self` receiver, and
  3 in `std/net/http.ag` from a raw `*self`. The other is `Slice.from_raw`, which makes it
  from a pointer.

The search does not see generic types. Iterator adapters hold another iterator and a
closure, so they hold a borrow whenever those do.

What follows from this, as evidence for `Q9` and not as a decision:

- "Never return a reference" breaks all 24. "Return it if it comes from a parameter"
  keeps 20, and is what `borrow.result` says already. The 3 with `*self` need a `&self`
  receiver, or a rule for it: the compiler follows them today, but `borrow.result` names
  reference parameters only.
- "Never store a reference" touches few structs by name, but also every adapter chain. It
  needs an exception for a struct that is itself second-class, which is how the paper
  treats a closure.

## If Path B1 is chosen

1. Decide the exceptions first, with an example of each: a return tied to a
   parameter, a second-class struct, a `Task`.
2. Give each type one property, "can hold a reference". `Index::carries` computes it.
3. Add the rule as a warning and count what it hits in `std/` and the tests. #137 asks
   for this before the decision.
4. Then make it an error where a value goes into a field, an element, a global or a
   result. `store` and `report_escape` see most of these places.
5. Keep the borrow checker's exclusivity checks. Do not trade them for this.

If Path A or B2 is chosen, keep rule 4 as a way of thinking about closures, and drop
the rest.

## Before a pull request

- Name the rule above that the change relies on, and the exception, if any.
- Test a store through each way in: assignment, struct literal, `push`, an out
  parameter, a closure capture, `launch`.
- Run `python3 tests/run_safety_tests.py borrow_ view_ closure_`, and
  `python3 scripts/check_spec.py --notes .claude/skills`.
