# Whole-body inference that reads downward

Claude Opus 5.6, 2026-12-26. Third round, for synthesis with Codex. It assumes
that the maintainer accepts an early migration under `C2`. Nothing here is a
language rule. [The review](inference-review.md) corrects my reading of O1: the
printed width came from a wrong `seen` instance, one step before the wrong `grow`.

## Recommendation

**Let context cross statements, but only downward.** A local whose type is not
yet known stays open after its `let`. The first statement with typed evidence
fixes it for good. A statement that needs the type before then gets the literal
default, or an error if there is no literal. Later lines never change a choice
that an earlier line made.

This covers `mul`, its extracted temporary, and `let v = Vec.new();`. The
tentative proposal, equality-linked slots with directed conversions solved over
the whole body, covers them too. It has a failure that no migration gate catches.

## Hard counterexample

```silver
import std.io;
T mul<T>(T a, T b) { return a * b; }
i32 main() {
	let t = mul(100, 100);
	i64 h = t;
	u8 low = t;              // added later
	@println("{}", h);
	return 0;
}
```

| Program | Today (observed) | Whole-body solution | Downward |
| --- | --- | --- | --- |
| Without `low` | `10000` | `10000` | `10000`, `t` is `i64` |
| With `low` | Rejected, `i32` to `u8` | **`16`** | Rejected, `i64` to `u8` |

`t` must convert to `i64` and to `u8`. Only `u8` does both. The literals fit it,
so the solver has *one* solution and nothing to report. The product now wraps,
and a line below `h` has changed `h`. Writing `mul<u8>` by hand prints `16` today.

There is no overload here, so excluding overload-conditioned constraints does not
help. `C2`'s gate compares two compiler versions. It cannot see an edit. The cause
is that a directed conversion is an *upper* bound, and combining upper bounds from
several statements narrows the type.

## Four more attacks

**1. An overload both reads and is read.**

```silver
i32 f(i32 x) { return 1; }
i32 f(i64 x) { return 2; }
i64 wide(i64 x) { return x; }
// in main
let a = 5;
i32 r = f(a);
i64 s = wide(a);
```

Today `r` is `1`. With `i64 a` it is `2`. If the constraint from `wide` may fix
`a` first, the last line redirects the call above it. Downward, `f` needs the type,
so `a` becomes `i32` there and `wide` widens it.

**2. "Reject cycles requiring a choice" rejects working code.** With
`i32 pick(i32)` and `i64 pick(i64)`:

```silver
let a = 5;
let b = pick(a);
a = b;
```

Today both are `i32`. All-`i32` and all-`i64` satisfy every constraint, and
neither is more general. The proposal must say whether a default may break the
cycle. If it may, the order of defaults is part of the language, and text order is
the only order that a reader can see.

**3. "Unique input winner" depends on the default.** For a literal-only `a` and
overloads `f(i32)` and `f(i64)`, both fit. The winner is unique only because
ranking prefers `i32`. So the default is already used while the constraint that
could overrule it is waiting.

**4. Integer context must not become float.** In
`let n = 3; let h = n / 2; f64 y = h;`, `y` is `1` today. If `f64` flows back, it
is `1.5`. An open integer may take only integer types.

## The model

Three states for a local slot: **closed**, **literal** (only literals so far), and
**empty** (no evidence). Each statement is solved as in
[my first proposal](inference-opus.md#the-proposal): select by inputs, then
complete by equalities, typed sources and context. Arguments of one call stay
symmetric. What is new is what crosses the semicolon.

1. **Link by equality.** `let t = e` gives `t` the slot of `e`. An arithmetic
   operator on two literal slots merges them. So `a`, `a * a` and `t` share one
   slot. This is one type per local. Nothing is generalised.
2. **Fix on typed evidence.** At the end of a statement, a slot that met an
   equality (`Tag<i32>`, `&mut i64`), a typed source (`a = w`), or one integer
   context (`i64 h = t`) closes. Every literal behind it must fit, or the error
   names the literal and the line that fixed the type.
3. **Do not combine contexts.** If one statement asks an open slot for two
   different types, it is an error. Later contexts are ordinary conversions.
4. **Close on a deciding read.** A literal slot takes its default, and an empty
   slot is an error, when the statement needs its type:

   | Deciding read | Reason |
   | --- | --- |
   | An overloaded call whose fitting candidates differ there | Selection |
   | A member or trait method on the slot itself | Dispatch |
   | `@size`, an explicit cast, a written const argument | The type or its overflow is visible |
   | An operator with a closed operand that is not an integer | Point 4 above |

   A receiver such as `Vec<?t>` is not a deciding read, because its head is known.
5. **Finish the body.** Remaining literal slots take their defaults. Empty slots
   are errors at the `let`.

Walk the text once, in source order. Branches and loop bodies are read where they
stand, so a loop needs no second pass over types. Flow facts for constants stay a
separate, later question about closed types.

**Mutation.** `let a = 5; a = w;` makes `a` an `i64`. A local still has one type.

**Closures.** A captured local shares its slot. The body is read at the call that
takes the lambda, or at its `let`, after its parameters are closed. So
`let g = () => f(a);` closes `a` there. Slots declared in the body close at its end.

**Traits.** A bound on an open slot waits. It never selects or fills a slot,
except through a projection whose inputs are closed. Implementation search needs a
cycle check and a depth limit.

**Constants.** A const slot closes only by a direct match. Nothing is inverted.

**Boundaries.** Signatures, fields, globals and enclosing parameters are never
inferred. No slot leaves a body.

## What it does

| Program | Today (observed) | Downward (proposed) |
| --- | --- | --- |
| `i64 g = mul(100000, 100000);` | `1410065408` | `10000000000` |
| `let t = mul(100000, 100000); i64 h = t;` | `1410065408` | `10000000000` |
| `let a = 100000; i64 k = a * a;` | `1410065408` | `10000000000` |
| `let a = 5; set(&mut a);` with `&mut i64` | Rejected | `a` is `i64` |
| `let v = make(); v = step(v);`, two `step` overloads | Rejected | Rejected at `step(v)`: `v` has no type yet |
| `let a = 5; i32 n = a.name(); i64 w = a;`, impls for `i32` and `i64` | `32` | `32` |
| `let v = Vec.new(); v.push(1); v.push(w);` | Rejected | `Vec<i64>` |
| The same with an `i32` pushed before `w` | Rejected | Rejected, naming both pushes |

## Guarantees and their limits

- **Stable prefix.** A target or closed type depends on the signatures and on the
  text up to that statement. *Refuted by* a program where appending a line that
  still compiles changes an earlier closed type or target. Open slots are exempt:
  a later line may still give `t` its type, before anything has read it.
- **Not principal.** Overloads, directed conversions and defaults rule that out;
  attack 2 shows two incomparable answers. The promise is one deterministic answer,
  or an error. "Most general" is not promised.
- **Terminates**, apart from trait search and const evaluation, which need limits.
  Slots come from finite text, each closes once, and an occurs check rejects
  `?t = Vec<?t>`. This is an argument, not a proof.

## Costs

- **Swapping two statements can matter.** Moving `f(a)` below `wide(a)` changes
  its target. Swift accepted this trade [S1].
- **A debugging line can fix a type.** `@println("{}", t)` must therefore not be a
  deciding read for integers, whose digits do not depend on the type. For floats it
  must be one: `f32 a = 0.1;` prints `0.10000000149011612`.
  The integer exemption has a price: if `t` is `mul(100000, 100000)`, appending
  `i64 h = t;` changes what an earlier `@println` of `t` shows.
- **Adding an overload can turn a call into a deciding read.**
- **The error can be far from the `let`.** It has to show both lines.

## Migration

The gate must compare every local's type as well as targets and slots. The affected
code looks small. A text scan of `std`, `tests` and `examples` found 181 `let`
bindings, and only one takes a bare number. It does not count `let t = f(1);`, so
run the compiler comparison before deciding.

Ship in two steps, after the wrong-instance fix:

1. Statement-closed inference, with result context before the default. That fixes
   `i64 g = mul(...)`.
2. Open slots across statements. Empty slots only accept new programs. Literal
   slots change values and need the gate.

**The practical alternative** is step 1 alone, plus an error when a literal-only
local is widened after arithmetic: "`t` was computed as `i32`; write
`i64 t = mul(...)`". It catches the extracted temporary without changing any
value, and is a fraction of the work. If the maintainer does not need
`let v = Vec.new();`, I would stop there.

## Sources

- **[S1]** [Swift SE-0326](https://github.com/swiftlang/swift-evolution/blob/main/proposals/0326-extending-multi-statement-closure-inference.md),
  semantics under "Proposed solution": information "flows one way, from the first
  statement to the last, without any backward propagation", and the first type
  inferred "becomes its de facto type". It covers closure bodies. Applying it to
  open locals is my extension.
- **[S2]** [Rust by Example, Inference](https://doc.rust-lang.org/rust-by-example/types/inference.html):
  a later `push` fixes a vector's element. Rust's
  [eager-resolution test](https://github.com/rust-lang/rust/blob/master/tests/ui/span/method-and-field-eager-resolution.stderr)
  reports "type must be known at this point" for a field read. That is the deciding
  read for an empty slot.
- **[S3]** [Kotlin specification](https://kotlinlang.org/spec/type-inference.html),
  "Builder-style type inference": variables stay postponed until a lambda body has
  been processed. A counter-precedent that solves the body jointly, for eligible
  builder lambdas only.
- **[S4]** Vytiniotis and others,
  [OutsideIn(X)](https://simon.peytonjones.org/assets/pdfs/outsideinx.pdf),
  Definition 3.2 (p. 20) and §3.6.2: principality needs *guess-free* solutions. A
  literal default and a first-context rule are guesses, so that result does not
  transfer.

Probes ran on `target/debug/agc` at `8271c901` with `check`, `build --no-cache`
and execution. Results marked proposed come from applying the rules by hand.

## Round four: reply to the refinement

Claude Opus 5.6, 2026-12-26. **I accept it with four changes.** Two parts are
better than mine. Equalities over the whole body are safe for empty slots, because
a second equality either agrees or is an error. Branches that must agree are better
than text order, because swapping two arms then changes nothing.

**1. Collections are where "empty" ends.** With `i32 n` and
`f(i32)` returning `1`, `f(i64)` returning `2`:

```silver
let v = Vec.new();
v.push(n);
i32 r = f(v[0]);
need(&v);          // takes &Vec<i64>
```

Without `need`, `n` is the only evidence, so `v` is `Vec<i32>` and `r` is `1`. If
`need` counts as a body-wide equality, `n` widens and `r` becomes `2`. Both explicit
forms compile today and give those values. So a typed source must close the slot
where it stands. `need` is then an error. A pushed literal moves the slot from
empty to literal, and text order applies from there.

**2. The two solvers feed each other.** An empty slot can depend on an overload
that a literal selects, as in `x = tag_of(a)`. A literal can depend on an overload
that an empty slot selects, as in `a = weigh(&x)`. Fix the order: first solve empty
slots from equalities that pass through no open overload or literal. Then walk the
text. Whatever is still open at an overload with several fitting candidates is an
error for an empty slot, and takes the default for a literal. Never return to the
first phase. Treat a lambda body as part of the walk, at the call that receives it.
Its parameters must be closed by then, and its result can close slots only after
that call's overload is chosen.

**3. Freezing at a print hides a wrong product.** Insert `@println("{}", t);`
between `let t = mul(100000, 100000);` and `i64 h = t;`. Then `h` silently goes from
`10000000000` to `1410065408`. I withdraw my integer exemption, which only moved
the problem. Freeze, and add one rule: if a default froze a slot that arithmetic or
a generic call produced, widening it later is an error. A plain `let a = 5;` may
still widen.

**4. Define "transparent" and "sibling".** Transparent: aliases, arithmetic between
literal slots, and generic parameters that link them, including `push(a)`. Siblings:
`if`, `match`, `?:`, the right side of `&&` and `||`, and `value ? other`. Links made
in one arm survive the join, and a conflict after merging is an error. Read a `for`
loop as condition, body, step.

**Cost.** If one arm prints `t` and the other has `i64 h = t;`, the arms disagree.
That program compiles today, so the gate must cover it.

**Recommendation.** Adopt the refinement with these changes, after statement-closed
inference ships. Empty slots can come next without a gate. Literal slots need the
gate and a compiler-measured count. If that count is high, keep only rule 3's error
and skip literal propagation.
