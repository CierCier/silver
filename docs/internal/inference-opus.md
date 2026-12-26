# Closed statements: an independent inference proposal

Author: Claude Opus 5.6 (`claude-opus-5-6`), in Claude Code. Written on
2026-12-26 for discussion, before the maintainer settles the model. It responds
to [the draft](inference-model.md) at `45311cd7`. I did not read
`inference-codex.md` before writing this. Nothing here is a language rule.

**Labels.** *Observed* means that I ran it. *Source* means that I read it in this
checkout. *Proposal* is my recommendation. *Argued* is a proof sketch that nobody
has checked by machine.

## Summary

[Round two](#round-two-response-to-codex) corrects P1 and lists what still differs
from Codex's proposal.

I agree with the draft's core: scoped binders, one total substitution per call,
and consumers that never infer again. I disagree on how an answer is found.

1. **Close every statement.** A `let` gets a closed type at its semicolon. Later
   uses do not fill it. This can be relaxed later without breaking code. The
   reverse cannot.
2. **Select, then solve.** Selection has no expected type among its inputs, so
   result independence holds by construction. The draft needs provenance
   tracking for the same property.
3. **Treat a result as an equality or as a conversion, and not as one kind of
   evidence.** `Box<T>` against `Box<i64>` fixes `T`. A bare `T` against `i64`
   does not.
4. **Gate the draft's "which evidence wins" list.** Its steps 2 and 4 change what
   accepted programs compute, with no diagnostic. That breaks `C2` in
   [Changing Silver](../spec/changing-silver.md).
5. **Never select again in an instance.** The draft's release criterion that
   compares a generic call with its explicit concrete counterpart is false for
   overloaded calls.

I also found a silent miscompile that should be fixed first
([O1](#o1-a-recursive-generic-calls-the-wrong-instance)).

## Observations

The binary was `target/debug/agc`, version `0.3.1 v0.3.0-683-g8271c901`. The
commits since then only add documents. Each row is a whole program unless it says
otherwise. I ran `check` and an uncached `build`, then the program:

```sh
target/debug/agc check /tmp/p.ag
target/debug/agc build /tmp/p.ag --no-cache -o /tmp/p && /tmp/p
```

### O1. A recursive generic calls the wrong instance

```silver
import std.io;
struct Tag<T> { i32 n; T v; }
i64 seen<T>(&T x) { return @size(T); }
void grow<T>(&Tag<T> t, i32 n) {
	@print("[param {}] ", seen(t));
	if (n > 0) {
		Tag<Tag<T>> u = { .n = 1, .v = { .n = 2, .v = t.v } };
		@print("pass {} ", seen(&u));
		grow(&u, n - 1);
	}
}
i32 main() { Tag<i32> t = { .n = 1, .v = 9 }; grow(&t, 3); return 0; }
```

`check` and `build` succeed. The program prints:

```text
[param 8] pass 12 [param 12] pass 16 [param 8] pass 12 [param 12]
```

The program needs infinitely many instances under ordinary monomorphization,
so I would reject it. I have not traced the cause.

**Codex verification note.** The output alone led to an incorrect identification
of the first bad call in the original report. The third `grow` has the correct
16-byte parameter. Its two calls to `seen` and its next call to `grow` have the
wrong type arguments. See the [emitted calls](inference-review.md#recursive-calls).

### O2. Calls that the evidence rules decide

Assume `T id<T>(T v)`, `T add<T>(T a, T b) { return a + b; }`,
`T mul<T>(T a, T b) { return a * b; }`,
`i64 sz<T>(T a, T b) { return @size(T); }`, and locals `u8 b = 200`, `i32 n = 1`,
`i64 w = 2`.

| Probe | Result today | What it shows |
| --- | --- | --- |
| `sz(5, b)`, `sz(b, 5)` | `4`, `1` | A literal in first place fixes `T = i32`. |
| `add(100, b)`, `add<u8>(100, b)` | `300`, `44` | The choice of `T` is visible in the value. |
| `let x = 100 + b;` | `44` | The operator already prefers the typed operand. |
| `max(300, b)` from `std.algo.order` | `300` | Accepted, because the literal binds first. |
| `i64 g = mul(100000, 100000);` | `1410065408` | `T = i32`. The product wraps, then widens. |
| `i64 d = 100000 * 100000;` | `10000000000` | `conv.literal-expr` is exact. |
| `u8 x = id(5);`, `f32 y = id(0.5);` | Rejected | The context never reaches the literal. |
| `pick(7, w)` for `T pick<T>(T a, T b)` | Rejected | `pick(w, 7)` works. |
| The same call with `<T, const i64 N>` and a `&i32[N]` argument | Accepted, `T = i64` | The const resolver defers literals. |
| `(w, n)` with that const signature | Rejected | The ordinary checker accepts `(w, n)`. |

The last two rows are the sharpest argument for one solver. The two that exist
disagree in both directions on the same question.

### O3. Overloads

| Declarations | Call | Today |
| --- | --- | --- |
| `pick<T>(T, T)`, `pick(i128, i128)` | `pick(n, w)` / `pick(w, n)` | Concrete / generic |
| `pick<T>(T, T)`, `pick(i64, i64)` | `pick(n, w)` / `pick(w, n)` | Concrete / ambiguous |
| `pick<T>(T)`, `pick(i32)` | `pick(n)` | Ambiguous. There is no "more specific" rule. |
| `f(u8)`, `f(i64)` | `f(5)` / `f(id(5))` | Ambiguous / picks `i64` |
| `take(Tag<i32>)` alone | `take(make())` for `Tag<T> make<T>()` | Rejected, "given Tag<T>" |

**The expected type can pick an overload today.** With `impl<T> Box2<T>` holding
the static methods `Box2<T> of(T v)` and `Box2<T> of(i128 v)`, and `i64 v`:

| Statement | Selected |
| --- | --- |
| `let a = Box2.of(v);` | `of(T)` |
| `Box2<i64> a = Box2.of(v);` | `of(T)` |
| `Box2<i32> a = Box2.of(v);` | `of(i128)`, with no diagnostic |
| `Box2<i128> a = Box2.of(v);` | Ambiguous |

This breaks `call.overload`: "The result type does not take part." The cause is
`bind_owner`
([overload.rs:733](../../bootstrap/stage0/agc/src/semantic/typeck/overload.rs)),
which fills owner parameters from the expected type before ranking.

### O4. The same context works in one spelling only

`Box2<T> of<T>(T v)` is a free function here, and `i32 n`.

| Statement | Today |
| --- | --- |
| `Optional<i64> o = Some(n);` | Accepted, `T = i64` |
| `Box2<i64> o = Box2.of(n);` (static method, no overload) | Accepted, `T = i64` |
| `Box2<i64> o = of(n);` | Rejected, found `Box2<i32>` |
| `Box2<i64> o = of(5);` | Rejected, found `Box2<i32>` |
| `Optional<i64> o = Optional.Some(5);` | Rejected, found `Optional<i128>` |

The last row uses an `i128` default. `conv.literal` says `i32`.
[type-system.md](type-system.md) line 40 documents the `i128` default, so that
document and the spec disagree.

### O5. Missing answers that `check` accepts

`constant()` for `i32 constant<T>()`, `let v = make();`, and
`let r = Result.ok(5);` pass `check` and fail in `build`.
`let r = Optional.None;` passes both. `SILVER_TYPE_AUDIT=error` reports nothing
for `constant()`. This confirms the draft.

`let v = make(); return take(v) - 7;` and `let v = Vec.new(); v.push(1);` are
rejected today, so closing a `let` rejects no program of that shape that works.

### O6. Definitions and instances

| Program | Today |
| --- | --- |
| `g<T{P}>(&T)`, `g<U{Q}>(&U)`, value of a type `AB` with both traits | `g(&ab)` is ambiguous |
| The same, through `relay<W{P}>(&W x) { return g(x); }` | `relay(&ab)` runs the `P` version |
| `show<T>(&T)`, `show(&i32)` with an `i32` | Direct call is ambiguous. Through `relay<U>` it runs the generic one. |
| The second `g` spelled with `T` instead of `U`, value with only `Q` | Rejected: "does not implement `P`". With `U` it runs. |
| Unused `broken<T>(&T x)` calling `x.missing()` | Rejected |
| Unused `broken<T, const i64 N>(&T[N] x)` calling it | Accepted |
| `i32 x[N * 2]`, `i32 y[4]`, `x = y` in a body | Accepted for `N = 2`, rejected for `N = 3` |
| `extent<n>()` in a loop whose body does `n = 4`, its own value | Rejected. The flow pass drops every place that the loop writes. |

### O7. The model matches the compiler

The [appendix](#appendix-selection-model) has a small model of today's selection.
I compared it with the compiler on every set of one or two overloads with two
parameters from `T`, `u8`, `i32`, `i64`, `i128`, called with every pair from
`u8`, `i32`, `i64`, `5`, `300`. **All 8,125 calls agreed** on the target, on `T`
(through `@size(T)`), or on the error kind.

The model then applies the draft's rules to the same calls. I read its steps 2 to
4 as: join the typed sources, then fit the literals, then rank by conversions.

| Against today | Draft's rules | With the gate in [Migration](#migration) |
| --- | ---: | ---: |
| Same answer, or an error in both | 7,983 | 7,983 |
| Newly accepted | 66 | 66 |
| Newly rejected | 44 | 76 |
| **Accepted, with another target or another `T`** | **32** | **0** |

Reversing parameters and arguments together changes today's answer for 284 calls.
With the join it changes none. The grid is not a sample of real code. In `std`,
`tests` and `examples`, a rough text scan found 5 of 195 apparent generic declarations with a
repeated bare `T`: `min`, `max`, `arithmetic_value` and two test helpers.

## The proposal

### Terms

A **slot** is one parameter of one use of a declaration, a type or a const. A
**rigid** parameter belongs to the body being checked, and the solver never
assigns it. A **closed** type has no slots. It can have rigid parameters.

A **shape** is what an argument shows before its call is chosen:

```text
shape s ::= closed type
          | literal(kind, values)            5, 1 << 4, c ? 1 : 300
          | type with open slots             Tag<?m>, Optional<?t>, ?t
          | lambda(arity, written types)     (x) => ...
          | initializer(count or fields)     { 1, 2 }
```

Each open slot keeps its evidence. A slot whose evidence is only typed sources or
literals also has a **provisional** type: the join of the typed sources, or the
literal default. A slot with no evidence has none.

### Judgments

```text
Γ ⊢ e ⇑ s                  shape. No expected type is an input.
Γ ⊢ select(f, s₁…sₙ) = d   choose a declaration. No expected type is an input.
Γ ⊢ e ⇓ E ⇝ h              finish e, where E is a closed type or "none"
Γ ⊢ statement ⊣ Γ′         every type in Γ′ is closed
```

`⇑` runs from the leaves up, once per expression. It selects each call on the
way. `⇓` runs from the root down, once per expression. It fills slots and records
conversions. These are Pierce and Turner's two modes [R1], with selection placed
at the end of the upward one.

A receiver counts as the first argument. Method lookup needs only the head of its
type, so `v.iter().map(f).sum()` can leave `map`'s output open. If the head itself
is an open slot, the receiver is finished first with no expected type. Operands
of operators, conditions and field receivers are finished the same way.

### Selection

For each candidate with the right arity:

1. Make fresh slots. Apply explicit arguments.
2. Match each parameter with its shape. Equal heads unify their arguments. A
   parameter that is a bare slot records a source. An open slot unifies with
   exactly the parameter type, and no borrow or conversion is guessed for it.
   Other pairs must convert. A lambda contributes its arity and written types.
   Its body is not checked here.
3. Give each slot its equality, else the join of its typed sources, else the
   literal default. Every source must convert to the result.
4. Drop the candidate on a contradiction, or if a bound on closed types fails. A
   bound on an open slot is kept as an obligation and drops nothing.

**Round 1** treats provisional types as final, as the compiler does today. The
candidate that needs the fewest conversions wins. A tie is an error. **Round 2**
runs only if round 1 has no candidate. It lets a parameter replace a provisional
type inside a nested call, at the cost of one conversion. So `take(of(5))`
reaches `take(Box2<i64>)`.

The winner is recorded with its slots. Nothing later returns to a loser.

The **join** is the source type to which every other source converts under the
number rows of `conv.implicit`. Sources that are not numbers must be equal. This
is narrower than the draft, which allows any permitted conversion. See
[counterexample 4](#counterexamples-to-the-draft).

### Finishing a call

Fill each slot from the first tier that has evidence for it:

| Tier | Evidence | Example |
| --- | --- | --- |
| 1 | Equality: explicit arguments, invariant positions of arguments, then invariant positions of the result | `Box2<i64> x = of(n)` gives `i64`, and `n` widens |
| 2 | Join of the typed sources | `i64 x = id(n)` gives `i32`, then the result widens |
| 3 | The expected type, for a result that is a bare slot | `i64 x = id(5)` gives `i64` |
| 4 | Literal default from `conv.literal` | `let x = id(5);` gives `i32` |
| 5 | Lambda results, in argument order | `Out` of `map` |

After each tier, apply associated types and callable signatures whose inputs are
now closed. They add equalities. A slot that such a rule determines waits for it,
unless the rule's inputs can never close. C# orders its fixing step by the same
kind of dependency [R4].

Then push the closed parameter types into literals, initializers and nested open
calls. Check each lambda body once its parameter types are closed. If one is
open, ask for a written type.

Every slot must now be closed. Recheck every bound, conversion and literal
against the final types. A failure is an error at this call. It never reopens
selection.

**Why tier 1 mixes arguments and result.** `generic.infer` puts arguments first.
But `T` from `n` only says that an `i32` must convert to `T`. `Box2<T>` against
`Box2<i64>` says that `T` is `i64`, and nothing else can satisfy it. The two do
not compete. Today `Some` and static methods behave like this and free functions
do not (O4). This needs a decision, because the words "and then" can be read
against it.
It accepts more programs. The exception is a `cast` block from `Box2<i32>` to
`Box2<i64>`, which works today and would no longer run. The gate covers that.

### Statements

`let x = e;` finishes `e` with no expected type and stores a closed type. So does
a `let` inside a lambda. An open slot is an error at the initializer:

```text
cannot infer T of `make` in `let v = make();`
  a later use of `v` does not decide it
  write `make<i32>()` or `Tag<i32> v = make();`
```

### Constants

- A const slot is filled only by a bare occurrence, such as `N` in `&T[N]`.
  `N * 2` against `16` binds nothing.
- Type and const slots share the rules above. `Block<7> b = make();` is then
  tier 1. The spec says "type arguments", and
  [const-generics.md](../const-generics.md#inference-from-argument-types) speaks
  only of argument types, so this needs a decision. I agree with the draft here.
- Two symbolic constants are equal if they have the same form after folding
  literals. I would also accept swapped operands of one `+` or `*`. Regrouping is
  unsound here: `(A + B) - B` can overflow where `A` does not, and
  `const-generics.md` makes that an error.
- Flow facts feed only constants that the program writes, as in `extent<n>()`.
  They never select an overload or fill a slot.
- At a loop head, forget every place that the loop can write, judged from syntax
  alone. The compiler does this now
  ([flow.rs:638](../../bootstrap/stage0/agc/src/semantic/const_generics/flow.rs)).
  With closed statements, every earlier type is known, so one forward pass is
  enough. The draft's alternation between typing and flow is not needed.

### Bounds and what may wait for an instance

A generic body is checked once, with rigid parameters. A bound on a rigid
parameter holds only if it is declared. "Not declared" means that the candidate
does not apply. It does not claim that no instance implements the trait.

Only these obligations may wait for an instance. Each contains no slot, and each
is recorded with its source and the call that created it:

| Obligation | Why it waits | End state |
| --- | --- | --- |
| Operators, copies and casts on a rigid type | `Q5` is open | Bounds |
| Value of a closed const expression: overflow, division by zero, negative length | Needs the value | Stays |
| Layout, size limits, target limits | Needs the target | Stays |
| Equality of two different symbolic constants | Const templates are checked per instance today (O6) | A decision: reject at the definition, or add a way to declare it |

Method lookup, overload choice, inference and trait bounds never wait. A deferred
equality never fills a slot. Report a failure at the call, and show the
definition second.

**Consequence.** While this table has rows, a checked definition does not prove
that its instances compile. `agc check` must visit the same instances as `build`.

### Instances

The instance of a call is the recorded declaration with composed arguments. O6
shows why it must not choose again: `relay(&ab)` has a recorded answer, while the
same call written out is ambiguous. Two instances of one body then always run the
same declaration.

Two signatures that differ only in parameter names or bounds are the same
signature. `decl.unique` already requires parameter types that differ. Today
`g<T{P}>` with `g<U{Q}>` works and `g<T{P}>` with `g<T{Q}>` drops one (O6). Reject
both, or decide that bounds can distinguish overloads.

A chain of instances whose arguments keep growing, as in O1, is an error with the
chain in the message. Detect it with a fixed depth limit.

## Claims, and how to refute them

| Claim | Argument | A refutation |
| --- | --- | --- |
| **P1.** A call's own expected type cannot change its target. Corrected in [round two](#round-two-response-to-codex). | `select` does not receive it. Its shapes come from `⇑`, which does not either, and Γ is closed. *Argued.* | A call `f(...)`, outside any lambda, whose recorded target differs between `let x = f(...);` and `T x = f(...);` when both compile |
| **P2.** The answer does not depend on argument or declaration order. | Joins and equality sets are symmetric. The grid shows no change. *Observed for selection on scalars, argued elsewhere.* | A permutation that changes a target or a slot. Lambda order in tier 5 is excluded. |
| **P3.** A candidate dropped for its structure stays wrong. | Filling slots only refines a unification problem. *Argued.* | A structurally dropped candidate that would fit after finishing |
| **P4.** Round 2 changes no accepted call. | It runs only if round 1 is empty. *Argued.* | A program that compiles today and selects through round 2 |
| **P5.** Selections grow linearly with the program. | Each call is selected once, and tries candidates × arguments. Lambda bodies are checked once. *Argued.* | An expression checked twice |
| **P6.** No rule can be both independent of argument order and free of silent change. | See below. *Observed.* | A symmetric rule that keeps both answers in the first row of O3 |

**P6.** With `pick<T>(T, T)` and `pick(i128, i128)`, today `(n, w)` runs the
concrete one and `(w, n)` the generic one. A symmetric rule gives both calls one
target, so one of two valid programs changes meaning. The choice is only whether
the compiler says so first.

P3 does not cover bounds. Selection tests them on provisional types, so if only
`i64` implements `Named`, then `i64 x = f(5);` with `f<T{Named}>(T)` is rejected
for `i32` although tier 3 would have given `i64`. Write `f<i64>(5)`. Testing the
bound later would let the expected type decide which candidates exist.

Adding an overload can still make a call ambiguous, or win it.

## Counterexamples to the draft

Line numbers are for `inference-model.md` at `45311cd7`.

1. **The join silently changes a target** (step 2, line 253). In the first row of
   O3, `pick(n, w)` moves from the concrete function to the generic one, because
   `T = i64` needs one conversion and `i128` needs two. The draft mentions
   "symmetric conversions" in its migration list but not this effect. It also
   turns `pick(n, w)` with `pick(i64, i64)` from accepted to ambiguous.
2. **Literals last silently change a value** (step 4, line 264). `add(100, b)`
   gives `300` today. With `T = u8` it gives `44`. `max(300, b)` stops compiling.
   I still want this rule, because `100 + b` already works that way.
3. **Context before defaults silently changes a type** (steps 3 and 4).
   `i64 g = mul(100000, 100000);` moves from `1410065408` to `10000000000`. The
   new answer is better. `C2` still requires a release that rejects the old form.
4. **"The unique source type to which every source can convert"** (line 256)
   rejects working calls outside numbers. `&T` and `T*` convert both ways (`Q4`),
   as do two structs with `cast` blocks for each other. Both calls compile today
   and take the first type. My rule rejects them too, but it also refuses to run a
   user's `cast` block in order to choose a type.
5. **Later uses make line order matter again** (line 237). In
   `let v = Vec.new(); v.push(1); v.push(w);` either the first push fixes `i32`
   and the second fails, or the last line changes the layout of `v` from its
   declaration on. The draft does not say which. Literal defaults have no natural
   end other than the end of the body.
6. **Provenance is underspecified** (line 331). Take overloads `pick(Tag<i32>)`
   and `pick(Tag<i64>)`, then `let v = make(); pick(v); Tag<i32> z = v;`. The
   last line is not the result of `pick`, so the ban on feedback does not cover
   it. It is an expected type, so perhaps it should. Two readers will build two
   compilers. With closed statements the case cannot arise.
7. **Checking arguments inside each candidate** (lines 215 and 315) checks a
   nested argument once per outer candidate. At depth `d` with `k` overloads that
   is up to `kᵈ`. Swift documents exponential worst cases for joint solving [R5].
   Memoizing helps only if the argument does not depend on the candidate, which is
   what `⇑` guarantees.
8. **The explicit counterpart criterion is false** (line 617). See `relay(&ab)`
   in O6. The criterion that holds: *with the recorded declarations kept*, the
   substituted body has the same types and conversions, and no missing answer.
9. **"An already settled argument binding wins"** (line 261) rejects
   `Optional<i64> o = Some(n);`, which compiles today, unless `Some` is exempt.
10. **Arms join** (line 367). `match.arms` says that every arm has the same type,
    and the compiler rejects `c ? n : w`. The draft's table presents a language
    change as an application of the rules.

## Costs and limits of this proposal

- **`let v = Vec.new();` stays an error.** People from Rust will expect it to
  work. This is the main cost.
- **Context does not pass through operators.** `i64 x = id(5) + id(6);` adds two
  `i32` values. `i64 x = id<i64>(5) + 6;` is the way around it.
- **`fold` still needs help.** In `i64 s = v.iter().fold(0, (acc, x) => acc + x);`
  the result fixes `Acc`. With `let s` the default makes it `i32`, and the body's
  `i64` is then an error. Today both need a written parameter type.
- **Overloads that differ only in a lambda's parameter types** need written types.
  Overload choice never reads a lambda body.
- **Selection can say "ambiguous" when only one candidate leads to a program that
  compiles.** That follows from P1 and is intended.
- **Round 2 is one more thing to explain.** Without it, `take(of(5))` fails for
  `take(Box2<i64>)` although `Box2<i64> o = of(5)` works. Dropping it is
  reasonable, and adding it later breaks nothing.
- The model covers selection with scalars and one bare type parameter. It does
  not cover tier 1, nested calls, lambdas, projections, constants or round 2.

## Migration

1. **Fix bugs under existing rules.** Reject open slots in `check` (O5). Stop the
   expected type from picking an overload (O3). Pass result context to free
   functions with an open result. Use one literal default. Give binders an
   identity, and fix O1. Compare signatures without parameter names. Check const
   templates at their definition.
2. **Merge the two solvers.** Keep today's first-source rule in the merged one.
   Record a total substitution per call and make every consumer read it. The
   const resolver's literal rule differs (O2), so handle that as in step 3.
3. **Change the evidence order behind a gate.** For one release, compute both
   answers. If today's rule finds one and the new rule differs in target or slot,
   report an error with both, for example "`T` is `i32` today and becomes `u8`;
   write `add<i32>(100, b)` to keep it". This is the last column in O7. The next
   release drops the gate.
4. **Then consider additions**: later uses, arm joins, `_` in calls, defaults for
   const parameters. None is needed for the model to be complete.

## Decisions for the maintainer

| # | Question | Example | I recommend |
| --- | --- | --- | --- |
| 1 | Can a later use fill a `let`? | `let v = make(); take(v);` | No, for now |
| 2 | Does an invariant result fix a slot that also has a convertible argument? | `Box2<i64> o = of(n);` | Yes, for every spelling |
| 3 | Does a typed argument beat an earlier literal? | `add(100, b)` with a `u8` | Yes, with the gate |
| 4 | Does the context beat the literal default? | `i64 g = mul(100000, 100000);` | Yes, with the gate |
| 5 | Do mixed number types join in either order? | `pick(n, w)` | Yes, with the gate, numbers only |
| 6 | Can a result fix a const parameter? | `Block<7> b = make();` | Yes |
| 7 | Can bounds alone distinguish overloads? | `g<T{P}>(&T)`, `g<U{Q}>(&U)` | No |
| 8 | Can unequal symbolic lengths wait for an instance? | `x = y` for `i32[N * 2]` and `i32[4]` | Reject at the definition, after counting uses |

If the maintainer wants no gate, 3 to 5 can keep today's answers and only accept
new programs: try today's rule, and use the new one if it finds nothing. Argument
order then still matters, by P6.

## Sources

I read these on 2026-12-26. PDF pages count from the first page of the file.

- **[R1]** Pierce and Turner,
  [Local Type Inference](https://www.cis.upenn.edu/~bcpierce/papers/lti-toplas.pdf),
  TOPLAS 22(1), 2000. The abstract (p. 1) limits information to adjacent nodes,
  "without long-distance constraints such as unification variables". The
  App-InfSpec rule on p. 10 picks the best result type. Page 31 leaves the
  combination with overloading as future work, so it does not support my
  selection rule directly.
- **[R2]** Vytiniotis, Peyton Jones and Schrijvers,
  [Let Should not be Generalised](https://simon.peytonjones.org/assets/pdfs/tldi10-vytiniotis.pdf),
  TLDI 2010, §3.4 and §4. Local generalisation can go at a small cost. Silver has
  none. It supports small scopes. It does *not* argue against later uses, which
  the paper keeps.
- **[R3]** [Go specification, Type inference](https://go.dev/ref/spec#Type_inference).
  Typed operands are solved first, and untyped constants get defaults in a second
  phase. The unknowns are those of the functions in one call or assignment. Go
  has no overloads, and does not use the context of a call's result.
- **[R4]** [C# standard, draft v8, expressions](https://github.com/dotnet/csharpstandard/blob/draft-v8/standard/expressions.md):
  §12.6.3.3 and §12.6.3.6 (dependence), §12.6.3.13 (fixing picks the unique
  candidate type that all others convert to), §12.6.4.1 (selection takes an
  argument list and candidates). It is the closest precedent for selecting without
  the result. The draft's join is C#'s fixing rule. C# prefers a non-generic
  candidate in a tie (§12.6.4.3). Silver does not (O3).
- **[R5]** [Swift type checker design](https://github.com/swiftlang/swift/blob/main/docs/TypeChecker.md),
  "Approach" and "Constraint Solving". Swift limits inference "to a single
  expression or statement, for purely practical reasons", for speed and better
  diagnostics. It also documents exponential worst cases for its solver.
- **[R6]** [Rust Reference, integer literals](https://doc.rust-lang.org/reference/expressions/literal-expr.html),
  `expr.literal.int.inference-unique-type` and `inference-default`: the context
  decides, and `i32` is the fallback. This supports decision 4, and is a precedent
  against decision 1.
- **[R7]** [Rust Reference, const generics](https://doc.rust-lang.org/reference/items/generics.html),
  `items.generics.const.standalone`: a const parameter in a type must stand alone.
  Silver allows `N * 2` and so has to answer decision 8.
- **[R8]** Dunfield and Krishnaswami,
  [Bidirectional Typing](https://arxiv.org/abs/1908.05839), pp. 4–5, on
  mode-correct rules: each premise's inputs must be known. The two judgments `⇑`
  and `⇓` follow that test.

## Round two: response to Codex

Author: Claude Opus 5.6, 2026-12-26, after reading
[inference-codex.md](inference-codex.md) and
[inference-audit.py](inference-audit.py) at `abbfc0fe`. The sections above were
written first. I revised P1. Codex subsequently annotated O1 and linked the runnable audit.

I ran the audit. All 57 observations match. `narrow_last` returns 4 and
`narrow_first` returns 1, the same result as `sz(5, b)` and `sz(b, 5)` in O2. We
reached the same `C2` conflict and the same impossibility argument separately.

### What Codex's report gets right against mine

- **Closing a `let` breaks extraction.** `use(make())` can work while
  `let x = make(); use(x);` does not. My list of costs should have said so.
- **Preserving `width_expected` is a real option.** Codex keeps
  `i64 w = width(7);` at `T = i32`. I change it behind a gate. Its choice changes
  no program.

### Expected results can change a target inside a lambda

This refutes my original P1, and "Selection independence" in Codex's table as
written: "Changing only the expected result ... selects a different declaration."

```silver
import std.io;
i32 show(i32 x) { @print("i32 "); return x; }
i64 show(i64 x) { @print("i64 "); return x; }
struct Box2<T> { T v; }
impl<T> Box2<T> {
	Box2<T> run(T seed, T(T) f) { Box2<T> b = { .v = f(seed) }; return b; }
}
i32 main() {
	i32 n = 5;
	Box2<i32> a = Box2.run(n, (x) => show(x));
	Box2<i64> b = Box2.run(n, (x) => show(x));
	return 0;
}
```

*Observed:* it prints `i32 i64`. Codex's rules would reject the second line, because
`n` fixes `T`. Without `seed`, as in `Box2<T> of(T(T) f)`, nothing but the result
fixes `T`, so the example applies to both proposals. That version also selects
`show(i32)` or `show(i64)` by annotation today. The annotation fixes `T`, `T` types `x`, and `x`
picks `show`. This is not a bug: the argument of `show` has another type. The
invariant that holds is narrower. **A call's own expected type never enters its
own selection. It can type the parameters of a lambda, and calls in that body then
see different arguments.** Both proposals should state it that way.

### Problems in Codex's proposal

1. **Its literal default runs too early for code that works today.** The numeric
   policy covers any slot "with input evidence before using the call's result"
   (line 205). In `Optional<i64> o = Some(5);` that makes `T = i32`, and
   `Optional<i32>` does not convert. *Observed:* today `Some(5)` compiles for
   `Optional<i64>` and `Optional<u8>`, `Some(0.5)` for `Optional<f32>`, and
   `Box2.of(5)` for `Box2<i64>` and `Box2<u8>`. Step 4's "Preserve established
   inputs" rejects `Optional<i64> o = Some(n);` with an `i32 n` for the same
   reason, and that also compiles. The audit has no case with an invariant result
   and an argument. An invariant result must come before the default. That is
   separate from the bare result in `width_expected`, where we can disagree.
2. **The numeric join is not only "a new acceptance".** That is how the table
   lists `typed_pair`. Add an overload:

   ```silver
   i32 bytes<T>(T x, T y) { return (i32)@size(T); }
   i32 bytes(i128 x, i128 y) { return 99; }
   ```

   *Observed:* with `i32 x` and `i64 y`, `bytes(x, y)` returns 99 and `bytes(y, x)`
   returns 8. Under the join the generic one also fits the first call, with one
   conversion against two. The call then returns 8. Line 207 says that the policy
   "makes no prediction about overload costs". It has to, because a candidate that
   newly fits can win. The gate must compare targets as well as `T`.
3. **It treats result independence as a property to keep.** Today it is broken.
   `choice` tests free functions only. The static method in
   [O3](#o3-overloads) picks `of(i128)` for `Box2<i32>` and `of(T)` otherwise. The
   audit needs that case.
4. **The substitution test is ambiguous** (line 254). It fails if the explicit
   edge selects again: `relay(&n)` runs the generic `show`, and `show(&n)` is
   ambiguous (O6). Say "with the recorded declaration kept".
5. **It repeats work.** Step 3 tries nested arguments against each candidate's
   parameter types. Nested selection ignores those types by the same step, so
   every trial picks the same inner target. Select the inner call once and pass
   its open type up. Otherwise nesting multiplies the trials (*argued*).

### Unsoundness

I found no unsound rule in Codex's proposal. Its fresh slots for a recursive edge
(line 127) forbid the wrong instance in
[O1](#o1-a-recursive-generic-calls-the-wrong-instance). The audit does not cover
that bug, which is the only wrong-instance result either of us has seen. `check`
passes, `build` passes, and the emitted calls use the wrong types. It
should be the first regression test.

My own bound rule rejects valid programs, but accepts no invalid ones.

### Where we stand

| Topic | Codex | Opus | Status |
| --- | --- | --- | --- |
| Local `let` | Closes at the statement | Same | **Agreed.** Both differ from the draft. |
| A call's own result in ranking | Never | Never | **Agreed**, with the lambda wording above |
| First repair | Keep today's binding order | Same | **Agreed** |
| Typed before literal, and the join | Separate, measured, after a rejection release | Same, and the gate also compares targets | **Agreed on the rule.** The gate's scope is open. |
| Const slot from a result | Yes, needs approval | Same | **Agreed** |
| Invariant result against a literal, `Optional<i64> o = Some(5);` | Default first | Result first | **Differs.** Today's code needs the result first. |
| Invariant result against a convertible argument, `Box2<i64> o = of(n);` | Keeps `i32`, rejects | `T = i64`, widens `n` | **Differs** |
| Bare result against a literal, `i64 g = mul(100000, 100000);` | Keeps `i32` | `i64`, with the gate | **Differs** |
| Overloads that differ only in bounds | Not covered | Reject | Open |
| Unequal symbolic lengths in a body | Not covered | Reject after counting | Open |

For the bare result I can accept a middle rule: keep the default if it converts,
and use the context only if it does not. It accepts `u8 x = id(5);` and changes no
working call. It leaves `mul(100000, 100000)` wrapping, so the maintainer should
choose with that example in view.

## Appendix: selection model

Save the block below as `/tmp/silver-opus-model.py` and run
`python3 -I /tmp/silver-opus-model.py`. It prints the counts in O7 without
a compiler. Codex independently transcribed the rules into a
[runnable comparison](inference-grid.py) that checks the baseline against
Silver and records one row per call. See [reproduction](inference-review.md#reproduce-the-review).

```python
#!/usr/bin/env python3
"""Reference model of call SELECTION for bare-T and scalar parameters.
  today  : first argument that mentions T binds it (typeck/overload.rs argument_score)
  draft  : T = the unique typed source every typed source converts to; literals after
  opus   : same join; literals after; plus the C2 guard ("migrate") that rejects a call
           whose selected target or T differs from today's.
Exhaustive over small overload sets. Checks permutation invariance and counts
how each rule differs from today's answer."""
import itertools, collections
B={'u8':(0,255),'i32':(-2**31,2**31-1),'i64':(-2**63,2**63-1),'i128':(-2**127,2**127-1)}
def conv(s,t): return s==t or (B[t][0]<=B[s][0] and B[s][1]<=B[t][1])
ARGS=['u8','i32','i64',5,300]                    # typed values and literals
PARAMS=['T','u8','i32','i64','i128']
nat=lambda v:'i32'
islit=lambda a:isinstance(a,int)
def cost(p,a):
    if islit(a): return None if not B[p][0]<=a<=B[p][1] else int(p!=nat(a))
    return int(p!=a) if conv(a,p) else None
def today(c,args):
    T=None;s=0
    for p,a in zip(c,args):
        if p=='T':
            if T is None: T=nat(a) if islit(a) else a
            p=T
        k=cost(p,a)
        if k is None: return None
        s+=k
    return s,T
def join(c,args):
    src={a for p,a in zip(c,args) if p=='T' and not islit(a)}
    lits=[a for p,a in zip(c,args) if p=='T' and islit(a)]
    T=None
    if src:
        top=[t for t in src if all(conv(s,t) for s in src)]
        if len(top)!=1: return None
        T=top[0]
    elif lits: T='i32'
    s=0
    for p,a in zip(c,args):
        k=cost(T if p=='T' else p,a)
        if k is None: return None
        s+=k
    return s,T
def select(rule,cs,args):
    v=[(rule(c,args),c) for c in cs]; v=[(r[0],c,r[1]) for r,c in v if r]
    if not v: return 'none'
    m=min(x[0] for x in v); b=[x for x in v if x[0]==m]
    return (b[0][1],b[0][2]) if len(b)==1 else 'ambiguous'
def migrate(cs,args):
    n,t=select(join,cs,args),select(today,cs,args)
    return 'rejected-C2' if isinstance(t,tuple) and n!=t else n
def swap(r): return (r[0][::-1],r[1]) if isinstance(r,tuple) else r
sigs=list(itertools.product(PARAMS,repeat=2)); stats={k:collections.Counter() for k in('draft','opus')}
asym=collections.Counter(); ex={}
for k in (1,2):
  for cs in itertools.combinations(sigs,k):
    for args in itertools.product(ARGS,repeat=2):
        t=select(today,cs,args)
        for name,fn in (('draft',lambda c,a:select(join,c,a)),('opus',migrate)):
            n=fn(cs,args); T,N=isinstance(t,tuple),isinstance(n,tuple)
            cls='same' if t==n or (not T and not N) else 'newly accepted' if N and not T else 'newly rejected' if T and not N else 'SILENT CHANGE'
            stats[name][cls]+=1
            if cls in('SILENT CHANGE','newly rejected') : ex.setdefault((name,cls),(cs,args,t,n))
        rs=tuple(c[::-1] for c in cs); ra=args[::-1]
        asym['today']+= swap(select(today,rs,ra))!=t
        asym['join']+= swap(select(join,rs,ra))!=select(join,cs,args)
for n,c in stats.items(): print(n,dict(c))
print('calls whose answer changes when parameters and arguments are both reversed:',dict(asym))
for k,v in ex.items(): print(k,'\n   ',v)
```
