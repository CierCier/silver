# Contextual inference across a Silver function

Codex proposal for maintainer review, 2026-12-26. This is the current
recommendation after [two more exchanges with Opus 5.6](inference-opus-context.md).
It revises proposal A and the statement boundary in the
[previous comparison](inference-review.md). [Silver's spec](../spec/README.md)
still governs programs. No new syntax is needed.

## The decision

**Give each local one type for its whole lifetime. Let context reach the
expression that produced it until the program has committed to a type.**
Collect constraints for the whole definition. Use source order to decide
when a choice becomes final. A later use can supply missing information.
It cannot revise a committed choice.

With `T mul<T>(T a, T b)` returning `a * b` and `T identity<T>(T x)`
returning `x`, I recommend that all four results be 10,000,000,000.

```silver
i64 a = 100000 * 100000;
i64 b = mul(100000, 100000);
i64 c = identity(mul(100000, 100000));
let p = mul(100000, 100000);
let q = identity(p);
i64 d = q;
```

Today only the first computes that value. I previously favored preserving
the default width for a bare result. That would preserve the overflow
in the last three forms. With an early migration, I favor preserving
context through the calls and temporaries. An explicitly typed `i32`
input still carries information a literal lacks.

### Why not solve every conversion at once?

Opus supplied the decisive counterexample. I reproduced it with
`prefix`, `prefix_low`, `prefix_rev` and `prefix_control`.

```silver
let t = mul(100, 100);
i64 h = t;
u8 low = t;
```

A solver that looks for a type convertible to both destinations can choose
`u8`. Both inputs fit. The product wraps to 16 on this compiler. Removing
the last statement restores 10,000. Even a unique solution can change a
previous result. Comparing old and new compiler versions cannot catch an
edit made in the future.

Under this proposal `h` fixes the product at `i64`. The last line fails.
Reversing the two consumers selects `u8` first and permits widening to
`i64`. That order dependence is deliberate. Use `mul<i64>` or a typed
local to state a stable choice. Integer overflow itself remains
[Q1](../spec/open-questions.md).

### What abstraction preserves

Inserting a fresh, single-use `let` or a uniquely resolved identity call
preserves the chosen type when it adds only equality links, stays on the
same control path and crosses no observation, new conversion, explicit
binding or ownership boundary. Contract those links and the same evidence
reaches the same slots. This is a proposed test law.

Arbitrary extraction cannot preserve all semantics. Under
[conv.literal-expr](../spec/types.md#conversions), `u8 y = 200 + 100;`
rejects the exact value 300. In `add<u8>(200, 100)` each input fits, and
the body performs typed arithmetic. It prints 44 on this compiler.
Inferring `u8` for `u8 y = add(200, 100);` would reproduce the explicit
call. Neither the solver nor a call to an opaque function evaluates an
arbitrary generic body as an exact literal expression.

## Terms and judgments

`Σ` holds visible signatures, including receiver and trait identities.
`Δ` holds rigid type and const binders of the definition and their bounds.
`Γ` maps resolved local identities to monomorphic types. `S` contains
the accumulated equations, directed conversions, obligations, choices
and source locations. Scope follows lexical visibility. Collecting a body
does not put a later declaration in scope earlier.

```text
kind        k ::= Type | Const(τ)
term        t ::= rigid(d,i) | slot(site,candidate,i) | constructor(d,t…)
                 | checked_const(expr,τ) | projection(trait,item,t…)
signature   d ::= ∀ p:k . bounds ⇒ (receiver?, A…) → R

Σ Δ Γ ; S ⊢ e ⇒ shape, constraints       synthesize, with no result demand
Σ Δ Γ ; S ⊢ e ⇐ E ↝ h ; S′               check under expectation, elaborate
Σ Δ Γ ; S ⊢ choose(site, inputs) ↝ d     rank applicable declarations
Σ Δ Γ ; S ⊢ statement ↝ Γ′ ; S′          advance the commitment rules
Σ Δ Γ ; S ⊢ finish ↝ checked body         close every slot and verify evidence
```

These are schematic judgments. The following rules specify the proposed
algorithm. They do not constitute a mechanized soundness proof.

| Constraint | Meaning and source |
| --- | --- |
| `a ≡ b` | Equality from a binding, invariant argument, receiver, reference referent, or a direct index occurrence. Preserve modes. |
| `a → b` | An actual value must be accepted at the destination. Record the adjustment. This edge alone is not equality. |
| `fits(L, a)` | Every represented literal value must fit `a`. Keep the source kind and exact literal-expression rules. |
| `implements(a,P)`, `project(a,P,X) ≡ b` | Prove a bound or normalize an associated type after its inputs are known. |
| `choose(site, shapes)` | An isolated overload decision with its evidence and score. |
| `known(place,point)`, `valid(expr,τ)` | Separate point-of-use and checked evaluation obligations for constants. |

A rigid binder has the identity of its declaration and ordinal. A flexible
slot belongs to one use, including recursive calls. Only slots may be
assigned. Check kinds, occurs and scope before linking terms. Decompose
equal nominal heads by declaration identity. Reject incompatible heads
in equality positions. A projection is neither injective nor invertible
unless an explicit rule establishes that fact.

### The three states of a slot

| State | Evidence | Permitted next step |
| --- | --- | --- |
| Empty | No value type, literal or binding yet | Link to another slot, acquire evidence or report underdetermination |
| Literal | Only literal constraints and linked computations | Accumulate compatible evidence, accept context or default at a deciding use |
| Fixed | A term closed relative to `Δ` | Check equality or insert a permitted conversion at the use |

A constructed type such as `Vec<?E>` has a known head and an empty element
slot. A slot fixed to outer `U` is complete in a generic body. Fixed never
returns to open. A local does not acquire a fresh type at every read.
Unresolved terms may exist in the solver and in editor diagnostics only.

## Algorithm

### 1. Collect independent evidence

Register signatures first. Collect the body's sites, scopes, branches,
capture dependencies and equations, including those inside ordinary
generic definitions. Keep labeled edges for every potential conversion.
A written annotation fixes storage. For `let x = e`, equate storage with
the result of the initializer after its own adjustments. Destructuring
projects the same relation to each binding. Shadowing creates new identities.

Index independent exact uses of empty slots before ranking calls. A valid
witness has a known type, follows equality links only and requires no
pending overload, candidate result, implicit conversion, inferred lambda
body, literal default, trait search or speculative dispatch. A unique
function taking `&Tag<i64>` supplies this evidence for `&Tag<?T>`.
A bare value parameter accepting widening supplies a demand instead.

Use this index as **lookahead only for a genuinely blocked empty slot**.
A fixed or literal slot never consults it. Along a straight-line path, cross
aliases and unrelated statements. Stop at the first relevant independent
exact witness or intervening write, typed input, literal input, unresolved
dependency, branch, loop, closure or exit. A required read can use the
witness if the path reaches it first. Several simultaneous exact witnesses
must agree. Validate subsequent uses normally. The prepass records evidence
once. It never repeats based on a speculative choice.

For `route_anchor`, the type of `x` in `let x = make();` is `Tag<?T>`. Both
`inspect(&x)` overloads fit its shape. A later unique `need(&x)` requires
`Tag<i64>`, so the earlier call has an independently typed input. Remove
`need` and even an `i32` expectation on `inspect` cannot choose an overload.
The narrow lookahead is my refinement to the [Opus reply](inference-opus-context.md#round-four-reply-to-the-refinement).
It prevents a future exact use from overriding an earlier typed push.

### 2. Choose from inputs, then complete

1. Resolve visible candidates by name, receiver head, arity, parameter
   modes and explicit arguments. Instantiate private slots per candidate.
   Eliminate structural contradictions. An open receiver head requires
   evidence before member lookup. Never search every type for a method.
2. Synthesize input shapes. For a nested call, preserve its own declaration
   selection and export any open result. Use a private copy of the remaining
   constraints in each parent trial. Include lambda arity and written
   parameter types. Hold the body until its input types are available.
3. If an overload choice depends on an open local, use the independent
   empty-slot rule or the literal default. An unresolved empty slot with
   several remaining possibilities is an error. For literal syntax directly
   in an argument, test each candidate for fit and use the natural default
   for scoring. A unique structural candidate can supply context directly.
4. Use only receiver and argument evidence to check applicability. Test
   closed bounds, keep open goals, and retain Silver's
   receiver, variadic and temporary-loan rules. Minimize the pair
   (brace initializer misfit, input adjustment cost), in that order.
   See [initializer_rank](../../bootstrap/stage0/agc/src/semantic/typeck.rs)
   and [argument_score](../../bootstrap/stage0/agc/src/semantic/typeck/overload.rs). Exact inputs and
   the existing exact receiver loan cost zero. A permitted conversion,
   including fitting a literal away from its natural width, costs one.
   Require a unique best candidate under [call.overload](../spec/expressions.md#calls).
   If a blocked competitor might tie or win, require an annotation.
5. Complete the selected declaration using the rules below. Revalidate
   every input, bound, projection and result conversion. A failed check
   cannot reopen selection. Erase all losing trials, including proposed
   loans, moves and specialization requests.

Only the call's **own** expected result is excluded from ranking. In
`Box2.run(n, (x) => show(x))` the selected callable can give `x` a
different type, which legitimately changes `show`'s input. A candidate must
never prove its own applicability with a fact derived from its selection.
For this revision I would omit proposal B's speculative second ranking
round. This deliberately leaves some nested overloads requiring annotations.

### 3. Complete a statement symmetrically

Within one expression, collect evidence from every sibling before fixing
a shared slot. Apply these tiers to a selected call and the locals it
touches. Repeat decomposition and normalization when inputs become known.

1. **Exact types.** Explicit arguments, fixed storage, invariant input
   positions and exact result positions must agree. For
   `Optional<i64> o = Some(n);` the payload is `i64` and an `i32 n` can
   widen. For `Box2<i64> o = of(n);` apply the same rule to a free
   function. Only decompose matching invariant constructors. Retain an
   explicitly fixed result and check any permitted whole-result conversion.
2. **Typed sources.** For a bare value slot, use the sole member of the
   set of supplied numeric types that accepts all the others by a
   lossless built-in conversion. Check each literal against it. If none
   exists, require a type. Do not invent a wider third type. Equal
   nonnumeric sources agree. Other nonnumeric conversions require an
   established destination. With `i32 n`, `i64 y = identity(n);` binds
   `T = i32`, then widens. In either argument order, `bytes(n, w)` with
   `i64 w` binds `i64`. The choice precedes a scalar result preference.
3. **A contextual target.** With no typed source, a unique expectation
   supplies a bare result slot. Push it through linked open parameters.
   Two distinct scalar demands on one open slot at this tier in the same
   statement require an annotation. Never intersect them to find a
   narrower arithmetic type. An open integer computation takes only an
   integer width. For a floating destination first close the integer
   computation, then check widening. In `integer_division` this preserves
   `3 / 2` as 1. An explicit floating argument can require floating
   arithmetic. Direct literal syntax still follows `conv.literal`.
4. **Defaults.** At a required commitment, use an applicable declared
   generic default after substituting earlier parameters, then the
   first fitting `i32`, `i64`, `i128` for integer literals or `f64` for
   floating literals. For mixed literal kinds use a floating target only
   if all inputs fit under Silver's literal rules. Check every literal,
   conversion and bound. A slot with no evidence or applicable default
   is an error. No search over all trait implementations supplies a type.

During overloaded applicability, apply only the input portions of these
rules. Keep tentative numeric bindings private. Result completion can
change an unfixed parameter of the winner. It cannot change the recorded
winner, the rank calculation or a previously fixed local.

### 4. Decide what stays open across statements

Allow open slots to travel through fresh local aliases, destructuring,
same-kind built-in arithmetic on open literals, and **any uniquely
selected generic call** whose open parameter remains linked to a
surviving local, receiver, or result. For example, in `A = genericcall();
B = genericCall2(A); C = takestype_T(B);`, the concrete type flows back
through `B`, `genericCall2`, `A`, and `genericcall`. The same holds when
`void touch<U>(U x)` is called on a live local `t`: `U` stays linked to
`t`'s slot rather than forcing an early default. A conversion between
already known types ends this link. A generic argument absent from the
result and linked to no surviving local or receiver (such as
`ignore(make())`) has to close at the call. A callee body supplies no
caller constraints.

- **Storage and writes.** A typed initializer fixes storage. Assignment
  into an open slot contributes a source. A write into fixed storage
  checks conversion. There is one type, including across reinitialization.
  Thus `let a = 1; a = w;` with `i64 w` can infer `i64`.
  `let a = n;` with `i32 n` fixes `i32` immediately.
- **Containers.** Look up `push` on the known `Vec` head. A pushed literal
  constrains the element without forcing its default. A typed push closes
  the element at that statement. A later `need(&Vec<i64>)` can complete
  `Vec.new()` followed by `push(42)`. After `push(n)` with `i32 n` the
  same use fails. The explicit controls `push_32` and `push_64` select
  distinct overloads on an indexed read.
- **Observations.** Close the relevant slots before a type-dependent
  overload, unknown-head lookup, concrete dispatch, type query, cast,
  formatting, external ABI call, explicit const evaluation, or an
  unattached generic argument that escapes no surviving local, receiver,
  or result. An explicit expected parameter can supply the type at that
  use. Resolve an exact borrow from its referent, or require closure if
  it escapes. Do not use an assignment's value before its evaluation
  point.
- **Defaulted arithmetic.** If an observation forced a literal default
  for a computed integer or floating value from arithmetic or a generic
  call, retain that provenance on its open aliases when closing them.
  Reject a later implicit widening of that value within its numeric
  family. Show where it defaulted and suggest a typed producer or an
  explicit cast at the use. An explicit cast acknowledges the earlier
  width. A plain literal, an already typed source and conversion of an
  integer computation to floating point are exempt. Apply this rule to
  the slot, not to unrelated future results with the same scalar type.

The last rule addresses `print_first`. Inserting a print between a product
and its first wide use would otherwise change the product silently.
In `local_route`, an earlier overload fixes the default and the subsequent
widening is diagnosed. In `local_route_rev`, the typed use comes first
and `route(i64)` wins. A default can also break a selection cycle at a
deciding read, as in `cycle_default`. If only a speculative overload
could supply evidence, report the cycle instead.

This protection has limits. A generic function can observe its own type
or perform side effects before the caller reads its result. Completing
an open result later can change that specialization. We promise stability
for fixed bindings and chosen declarations. We do not promise that every
edit preserves the behavior of an open computation. A written type or
explicit type argument provides that stronger boundary.

### 5. Join control flow without ordering sibling arms

Check the condition first. Fork the same incoming type state for `if`,
`match`, `?:`, the executed and skipped paths of `&&`, `||` and
`value ? fallback`. Respect guard scopes. Use the same expected type
for branches producing a result. Check the result against Silver's arm
rules. Merge equality links and obligations for outer slots, retaining
their origins. Two fixed answers must agree. A single fixed answer must
satisfy the other arm's open evidence. Carry the union of literal and
default provenance. Reject a conflict even if one arm returns, because
the local has one representation. Only continuing paths contribute to
subsequent runtime value facts. Reversing independent siblings must leave
the merge unchanged.

For a loop, process initializer, condition, body and step in their
evaluation order, including `continue` paths to the step and `break`
exits. Merge type requirements for zero and one iteration and validate
back edges against the same bindings. Propagate new equality links to
a fixed point. If a recorded decision would have to change, require an
annotation. Never infer a different storage type per iteration.

### 6. Close callbacks, traits and constants

- A lambda literal exposes arity and written parameters. A local lambda
  may wait for one independent callable signature, as in
  `inferred_lambda`. Check the body in its definition environment when
  the inputs are fixed. Link captures to the original storage at the
  definition site. Keep the actual capture and loan there. A delayed
  lambda must not retroactively supply evidence to an intervening
  choice. If this would be required, demand a written parameter.
  Infer results against the selected callable, including callable
  bounds. Close lambda-local slots at its boundary. Do not infer a
  polymorphic local from unrelated invocations.
- Require methods on rigid parameters to follow declared bounds even in
  unused templates. After inputs close, normalize a unique associated
  type and add its equality. A cycle with no new evidence requires an
  annotation or a missing-bound diagnostic. Reject duplicate signatures
  modulo binder renaming, including those differing only in bounds.
- Infer direct const occurrences in invariant input and result positions.
  For `Block<7> b = make();`, bind the matching const to 7. Keep checked
  expressions over rigid outer binders symbolic. Fold safely in their
  declared kinds. Never invert `N * 2`, reassociate overflow-sensitive
  arithmetic or guess from a runtime value. Keep unequal symbolic
  expressions as recorded instance checks during migration. They may
  validate an answer and cannot fill an unknown.
- For a written value argument such as `extent<n>()`, prove a unique
  constant at that use. Merge agreeing reachable predecessors, invalidate
  on unknown writes and aliases, and iterate loop facts to stability.
  A future assignment cannot prove a past value. Type decisions may
  enable constant evaluation. A value proof depending on its own
  unresolved type selection is a cycle. Require an annotation.

At scope exit, close any escaping or unlinked computation. At body exit
apply defaults to remaining literal components and reject every empty
slot without an applicable declared default. No unification variable
crosses a definition, global, field, exported signature or module boundary.

## What reaches execution

Store one immutable checked edge per call, including methods, operators,
callbacks and host-to-kernel calls. Let `p` be all parameters of the
recorded declaration, `θ` the chosen substitution and `ρ` the enclosing
instance. The verifier needs the following facts.

```text
edge = (declaration or dispatch slot, θ, adjustments, θ(R), proofs, obligations)
dom(θ) = p                      free(edge) ⊆ Δ             holes(edge) = ∅
instantiate(edge, ρ) = (same target, ρ ∘ θ, ρ(adjustments), ρ(θ(R)), …)
concrete(edge) ⇒ free(edge) = ∅ and all obligations discharged
```

For `relay<U, M>` calling `count<U, M>`, write the edge once. At
`relay<i32, 3>` compose to get `count<i32, 3>`. Preserve the chosen
declaration. A trait call resolves the recorded dispatch slot through
its evidence. A same-named overload at the use site cannot replace it.

An independent checker should verify the total substitution, kinds,
equality, conversions, modes, bounds, final result and recorded witnesses.
Keep a separate selection trace to audit rank and rejected competitors.
For now, permit only [Q5](../spec/open-questions.md) operations, symbolic
constant validity and equality, target layout and resource limits to wait
for an instance. Both `check` and `build` must visit the same reachable
concrete obligations for the same target. This guarantee excludes linking,
driver availability and runtime failures.

Run ownership, capture, initialization, drop, thread transfer and kernel
effect checks over the chosen operations in [evaluation order](../spec/expressions.md#order-and-operators).
A failed loan never retries another overload. Store identity, checked
body version and symbolic arguments in imported templates or require
their re-elaboration under the same rules. Include the inference version,
target and layout in cache validity. Before lowering, compare each
requested instance key with the emitted callee. An unresolved slot or
mismatch must stop emission.

In [current kernels](../spec/kernels.md#declarations-and-signatures),
`Tensor<f32, 2>` can determine element type and rank. Independent
workgroup width `W` is still underdetermined if absent from input and
result types. An enclosing binder can supply it via an explicit call
argument or a typed witness. Equal spelling supplies no equation.
A default or device-dependent schedule needs a separate D38 decision.
A complete type never proves uniform participation, race freedom,
capability support or sufficient shared memory.

## Correctness and cost

For finite trees of free constructors, after kind and scope checks, use
first-order unification with an occurs check. Here a most general
unifier describes the equality solutions. A concrete integer default
or overload is a policy decision. In `cycle_default`, both all-`i32`
and all-`i64` satisfy the undecided equations. Neither concrete solution
is a substitution instance of the other. The default at the input read
chooses `i32`. We make no principal-type claim for full Silver.

Use a worklist with stable site identities. An equation merges classes,
a slot gains evidence or closes, a pending projection normalizes, or an
overload decision becomes final. Deduplicate facts and wake only dependent
goals. Stop when no fact changes. Report a blocked dependency component
with no determining evidence. This termination argument covers a finite
constraint graph. It gives no linear-time bound. Avoid enumerating full
program assignments or multiplying nested overload trials.

Memoize trait, const and specialization requests by canonical key.
A repeated specialization key reuses an instance. New keys growing
without bound require a diagnostic with the expansion chain. A resource
limit signals exhaustion, never proof of inconsistency. The [recursive
miscompile](inference-review.md#recursive-calls) is the first required
regression. A correct checker for the generic body alone would miss it.

### Diagnostics the compiler owes the caller

| Failure | Evidence to display | Repair |
| --- | --- | --- |
| Missing parameter | Declaration, slot and calls that left it open | Annotate a producer or supply explicit arguments where permitted |
| Conflicting uses | Both locations, required types and the original binding | Give the binding one intentional type |
| Ambiguous or cyclic selection | Tied signatures, costs and blocked input | Type the argument that actually distinguishes them |
| Widening after default | Arithmetic site, deciding read and later use | Specify the width before evaluation or cast the result explicitly |
| Instance failure | Concrete substitutions, call chain and failing definition | Correct the call or the missing bound |

For example, `print_first` should explain that printing `t` fixed the
product at `i32`, and that a later `i64` assignment cannot recover lost
bits. Suggest `i64 t = mul(100000, 100000);` or an explicit result cast
if the programmer intended the narrower multiplication.

## Evidence and falsifiers

From the repository root in the LLVM 22 shell, with the compiler built
at `8271c9015493be7f497754964951052a90504e31`, run the following.

```sh
out=$(mktemp -d)
target/debug/agc --version
python3 docs/internal/inference-audit.py "$out/body" --body
python3 docs/internal/inference-context.py
```

The [audit](inference-audit.py) reproduced 38 additional programs on
x86-64 Linux. Of these, 21 ran and 17 failed checking. The driver checks
the historical results in uncached, fresh-cache and repeated builds.
These are separate from the [75 earlier probes and 8,125 scalar calls](inference-review.md#reproduce-the-review).
No new inference rules ran inside the compiler.

| Probe | Current compiler | Proposed outcome |
| --- | --- | --- |
| `direct_product`, `local_explicit` | 10000000000 | 10000000000 |
| `prefix` / `prefix_low` / `prefix_rev` / `prefix_control` | 10000 / error / error / 16 | 10000 / error / 16 / 16 under today's overflow behavior |
| `nested_product`, `local_product`, `local_chain` | 1410065408 | 10000000000 |
| `local_shared` / `shared_rev` | Both print 1410065408 | Wide first rejects narrowing. Narrow first fixes `i32` and permits widening. |
| `local_route` / `local_route_rev` | Both choose 4 | First diagnoses widening after default. Second chooses 8. |
| `print_first` | Prints 1410065408 twice | Diagnose widening after default |
| `route_result` / `route_anchor` | Both rejected | Ambiguous / return 8 |
| `typed_route` / `route_control` | 4 / 8 | 4 / 8 |
| `local_clash` | Rejected at first use | Reject conflicting invariant types |
| `vec_control` / `push_32` / `push_64` | 1 / 1 / 2 | 1 / 1 / 2 |
| `branch_writes` | Rejected | Both arms allow `Vec<i64>`, return 1 |
| `vec_push` / `vec_inferred` | Both rejected | `Vec<i32>` / `Vec<i64>` |
| `push_open` | Rejected at push | Reject at later incompatible `need` |
| `later_write` / `late_narrow` | Both rejected | Return 8 / reject narrowing |
| `branch_a` / `branch_b` | Both rejected | Reject both arm conflicts |
| `inferred_lambda` / `capture_write` | Both rejected | Return 4 / preserve the loan error |
| `lambda_control` | 4 | 4 |
| `exact_limit` / `generic_limit` / `explicit_limit` | Error / error / 44 | Error / 44 / 44 under today's overflow behavior |
| `integer_division` / `cycle_default` | 1 / 4 | 1 / 4 |

The [executable model](inference-context.py) starts after unification
with one scalar slot, six possible starting states and twelve events.
It checks all 124,416 length-four sequences. In 30,502 successful
extensions of a successful, already fixed three-event prefix the width
and earlier read records were unchanged. It also swaps two two-event
arms for every sequence, checking agreement or rejection. The model
exercises three integer types, exact demands, writes, observations,
aliases and the computed-value guard. It omits full overload ranking,
multiple interacting slots, conversions outside this chain, lifetime
analysis and expression execution. These finite checks can refute bugs
in that fragment. They cannot prove the full algorithm correct.

### Research basis

- Damas and Milner, [Principal type-schemes for functional programs, p. 1](https://www.cs.tufts.edu/comp/150FP/archive/robin-milner/damas-milner-original.pdf#page=1),
  explicitly scope the result to the purely applicative part of ML.
  [The earlier research trail](inference-codex.md#research-trail) gives
  the unification result and separate applicability precedent.
- Vytiniotis and colleagues, [OutsideIn(X), Definition 3.2 and §3.6](https://simon.peytonjones.org/assets/pdfs/outsideinx.pdf#page=20),
  distinguish sound solutions and what their constraint solver can
  establish without guessing. Silver's defaults are additional rules.
- [Swift SE-0326](https://github.com/swiftlang/swift-evolution/blob/main/proposals/0326-extending-multi-statement-closure-inference.md)
  uses forward information flow for multi-statement closures.
  [Kotlin local and builder inference](https://kotlinlang.org/spec/type-inference.html)
  contrasts statement-local solving with selected postponed constraints.
  [Rust by Example](https://doc.rust-lang.org/rust-by-example/types/inference.html)
  shows a later push supplying the element type. The restricted
  lookahead, branch merge and widening guard here are Silver proposals.

## Migration and approval

1. **Repair correctness first.** Guard the recursive instance mismatch,
   reject incomplete substitutions, and make renamed binders equivalent.
   Test positive and negative cases before changing numeric policy.
2. **Build one checker in comparison mode.** Replace the separate
   inference decisions in [const resolution](../../bootstrap/stage0/agc/src/semantic/const_generics/resolve.rs),
   [local binding](../../bootstrap/stage0/agc/src/semantic/typeck.rs)
   and [overload resolution](../../bootstrap/stage0/agc/src/semantic/typeck/overload.rs).
   Compare old and proposed locals, arithmetic widths, targets,
   substitutions, conversions, dispatch, captures and cleanup on real
   programs. Include imports, warm and disabled caches, LSP and targets.
3. **Sequence adoption.** Check statement-level contextual completion
   first, then independent empty slots, then literal propagation across
   statements. Measure each separately. Under [C2](../spec/changing-silver.md#the-constraints)
   every successful program that would change meaning must receive a
   rejection release before its new meaning ships. Test explicit
   migrations and publish diagnostics. A formerly rejected program whose
   newly viable overload displaces a successful call also requires that
   comparison at the enclosing program level.
4. **Require evidence before shipping.** Add regressions for each
   counterexample, test alpha-renaming and worklist permutations,
   alternate selected and losing candidate order, check that loops and
   branch swaps preserve bindings, and compare checked edges with emitted
   keys. Update the spec, examples, compiler and suites together. Report
   corpus impact and unresolved examples before enabling each stage.

**Maintainer decision (2026-12-26):** Adopted as Silver's target
inference model, including keeping slots open through any uniquely
selected generic call, the widening-after-default guard, and
straight-line lookahead for empty slots. All compiler work targets `agc`
only. No changes to accepted Silver programs are made by this document
itself.
