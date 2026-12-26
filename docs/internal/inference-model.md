# How Silver can infer and preserve generic arguments

Start with the [contextual inference proposal](inference-context.md) and
the [earlier comparison](inference-review.md). This is
the original hypothesis. [Codex](inference-codex.md) and
[Opus 5.6](inference-opus.md) both revised it after testing.

Design proposal for review. The [specification](../spec/README.md) still
defines Silver. The examples below distinguish compiler bugs from changes
that need a language decision. This proposal adds no syntax.

**Check a definition once, solve each use in its caller, and preserve the
answer.** A generic body can know exactly which function it calls and with
which arguments, even when those arguments have no concrete values yet.
For example, a call inside `relay<U, const i64 M>` can resolve to
`count<U, M>`. Building `relay<i32, 3>` then requires substitution.
It should never require guessing which `count` the author meant.

The critical invariant is stronger than "every expression has a type".
In `i32 constant<T>()`, both the function type and the result type can be
complete while the call still lacks `T`. Every successful call needs a
selected declaration or dispatch rule **and a total substitution**.
That means one binding for every generic parameter, including those
absent from the result. A binding can mention an enclosing parameter.
It cannot be an unanswered question.

The [examples](#where-information-goes-missing-today) show why this matters.
The [call rules](#solving-calls) specify which information may flow in
each direction. [Workgroups](#workgroups-as-a-test-of-the-model) show
where inference must stop.

## Where information goes missing today

These three programs isolate different failures on `8271c901`. Each is
a separate file. To reproduce, save one as `/tmp/inference.ag` and run
the following commands from the repository root in the development shell.

```sh
target/debug/agc check /tmp/inference.ag
SILVER_TYPE_AUDIT=error target/debug/agc check /tmp/inference.ag
target/debug/agc build /tmp/inference.ag --no-cache -o /tmp/inference
```

### A generic name escapes its declaration

```silver
struct Tag<T> { i32 n; }
Tag<T> make<T>() { Tag<T> v = { .n = 7 }; return v; }
Tag<T> relay<T>() { return make(); }
i32 main() { return relay<i32>().n - 7; }
```

Both checks pass. The build reports an unknown function `make`. Rename
only the two occurrences of `T` on the `relay` line to `U`. Now checking
fails with "expected Tag<U>, found Tag<T>". Writing `make<U>()` inside
the renamed function builds and returns zero. Even the direct initializer
`Tag<i32> v = make();` fails to check.

[generic.infer](../spec/declarations.md#generics) gives the expected
type a role after the arguments. The compiler violates that rule. Changing
a bound name must also preserve the program's meaning.

### The type is available too late

```silver
i64 count<T, const i64 N>(&T[N] a) { return N; }
T same<T>(T v) { return v; }
i32 main() {
	i32 a[3] = { 1, 2, 3 };
	let b = same(a);
	return (i32)count(&b) - 3;
}
```

Checking cannot infer the arguments of `count`. Replace `let b` with
`i32[3] b` and the program returns zero. Both initializers have the same
static type. Likewise `count(x)` works in `relay<U, const i64 M>(&U[M] x)`
when instantiated, but in `relay<U>(&U[3] x)` the compiler reports an
unknown type `U`. The [const generic rules](../const-generics.md#inference-from-argument-types)
allow the direct match. This is a compiler limitation.

### There is no equation for the missing argument

```silver
i32 constant<T>() { return 7; }
i32 main() { return constant() - 7; }
```

Both checks pass, including an audit reporting zero untyped expressions.
The build reports an unknown function `constant`. No part of `i32()`
mentions `T`. Under `generic.infer`, checking must reject the call and
name the missing parameter. Writing `constant<i32>()` supplies the choice.

### Why the results differ

1. The [frontend](../../bootstrap/stage0/agc/src/frontend.rs) expands kernels
   and specializes const templates before ordinary type checking.
   [Const candidate matching](../../bootstrap/stage0/agc/src/semantic/const_generics/resolve.rs)
   needs all the keys before it resolves the return type. It cannot wait for
   `same(a)` to acquire a type. An unused const template can also escape
   checking. Adding `const i64 N` to an unused `broken<T>(T x)` that calls
   `x.missing()` made the missing bound diagnostic disappear in a probe.
   This conflicts with `generic.checked-once` for method calls.
2. The ordinary [type representation](../../bootstrap/stage0/agc/src/types/mod.rs)
   stores array sizes as `usize`. It uses names for type parameters. It has
   no term for an unsolved length that two uses can share.
3. [Named calls](../../bootstrap/stage0/agc/src/semantic/typeck/calls.rs)
   receive an expected type. The free-function path drops it at
   `resolve_overload`. [Overload resolution](../../bootstrap/stage0/agc/src/semantic/typeck/overload.rs)
   checks most arguments independently, then grows a mapping in parameter
   order. Methods, chains, constructors and callbacks have separate paths
   for recovering context. A small literal can bind `T` before a typed
   argument arrives. For `T pick<T>(T a, T b)` and an `i64 w`,
   `pick(7, w)` fails and `pick(w, 7)` works.
4. The resolver can admit an incomplete mapping. `record_callable` collects
   only present entries. [record_function_monomorph](../../bootstrap/stage0/agc/src/semantic/typeck.rs)
   skips a mapping that is not concrete. That conflates a valid reference to
   an outer parameter with a missing argument. Parts of
   [monomorphization](../../bootstrap/stage0/agc/src/semantic/monomorph.rs)
   infer arguments again. The [type audit](../../bootstrap/stage0/agc/src/semantic/type_audit.rs)
   checks expression types in concrete bodies. It cannot establish that
   every callee received every parameter.

## The proposed core

Use a first-order, explicitly quantified signature for each declaration.
Parameters can range over types or typed compile-time values. Function
values have ordinary monomorphic signatures at their use sites. A local
`let` never creates a fresh polymorphic declaration.

```text
kind     k ::= Type | Const(τ)
argument a ::= τ | c
type     τ ::= primitive | void | never | X | ?α | D<a…>
             | Array(τ,c) | Slice(τ) | Tuple(τ…) | Ref(mode,τ)
             | Ptr(qualifiers,τ) | Fn(ABI,τ… → τ) | Projection(trait,Self,item)
const    c ::= value(τ,bits or fields) | N | ?n | checked operation(c…)
             | layout(target,τ)
scheme   σ ::= ∀ (p : k)… . requirements ⇒ (parameters → result)
```

This is notation for the checker. `D` is a resolved declaration, including
built-in constructors such as `Task`. Preserve call modes, variadic tails,
closure identity and capture requirements alongside function types. Expand
aliases without losing their source names for diagnostics. Check parameter
kinds in dependency order, so a shape of type `i64[D]` depends on the
earlier rank. Reject cyclic kinds.

| Entity | Identity | What can change |
| --- | --- | --- |
| Declared `X` or `N` | Defining declaration and slot | Rigid in its own body. An instance substitutes it. |
| Inferred `?α` or `?n` | Fresh per use, candidate and slot | The solver can bind it to a well-scoped term of the same kind. |
| Anonymous parameter in `&Array<T, _>` | Fresh declaration slot per occurrence | Rigid in the body, fresh inference variable per call. Two occurrences need not agree. |
| Literal | Expression and exact value or set of branch values | Waits for a fitting contextual type or its prescribed default. |
| Runtime value | Place and program point | Its type can be known while its value varies. |
| Error | Root diagnostic and source location | Suppresses dependent diagnostics. Never evidence for a successful binding. |

A use of `T` in two positions of one signature denotes one slot. Two
declarations spelling it `T` have distinct slots. Even a recursive call
gets fresh variables for the callee. A macro expansion, a substituted
argument copy and an implicit operation each get separate node identities.
Keep file, span and expansion history for reporting.

### Judgments and evidence

Let `Δ` contain the rigid parameters and their assumptions. Let `Γ` map
resolved local identities to types, places and mutability. `K` holds
compile-time facts at the current program point. `P` describes the target
and execution context. `C` is a set of obligations with source reasons.
`h` is the checked expression, including its selected operations.

```text
Δ Γ K P ⊢ e ⇒ τ ⇝ h | C       synthesize a type
Δ Γ K P ⊢ e ⇐ τ ⇝ h | C       check against an expected type
Δ K P   ⊢ c ⇓ v : τ           evaluate a typed constant when closed
Δ       ⊢ C ⇝ θ, evidence     solve and record how each obligation holds
```

Checking can supply context to a child. Otherwise synthesize its type
`s` and require `Convert(s, τ, site)`. Record the conversion on the edge
where it occurs. A node retains its actual result type. For example, a
call returning `i32` can initialize an `i64` by widening after the call.

The solver distinguishes the following relations.

- `Equal(a,b)` unifies terms of the same kind. Decompose matching nominal
  constructors, tuples and arrays. Require identical constant indices.
  Bind a flexible variable only if the term excludes that variable and
  all free parameters are in scope. Reject `?A = Vec<?A>`. Never assign
  a rigid parameter, equate unrelated nominal types or erase mutability.
- `Convert(s,t,site)` checks an allowed directional adjustment. It may
  widen, borrow, reborrow or form a view only where Silver permits it.
  A conversion between scalars does not convert the elements of a
  `Vec` or let a borrower change the layout of its referent.
- `Fits(value,t)` checks literals under [the conversion rules](../spec/types.md#conversions).
  Keep literal expressions exact until their context is known. Check all
  selectable values of a conditional. Treat `never` as divergence, which
  satisfies a result context but supplies no evidence about its type.
- `Implements(t,trait,args)`, `Project(...)=a` and `Callable(f,args,r,mode)`
  require a declared bound, a built-in rule or a unique applicable impl.
  Substitute `Self`, trait arguments and associated types. A known iterator
  can determine its item. Its item alone cannot identify the iterator.
  A closure moving out a capture cannot meet a repeatable callable bound.
- `Known(c,t,point)`, `WellFormed(t)` and `Layout(t,target)` distinguish
  a value available now, a legal symbolic type and a concrete layout.
  Record dependencies between them. Do not require a layout just to
  propagate a type.
- `Select` chooses a declaration. Ownership, borrow, thread and kernel
  checks consume that choice. A failed move check cannot silently switch
  the call to a different overload.

## Solving calls

For a candidate with signature `∀p. B ⇒ (A₁…Aₙ → R)`, instantiate each
slot exactly once. Let `ρ` map written arguments to their checked terms and
other slots to fresh variables. Include receiver and anonymous slots.

```text
callee f : ∀p. B ⇒ (A₁…Aₙ → R)
each argument eᵢ ⇐ ρAᵢ ⇝ hᵢ | Cᵢ
candidate obligations = ρB ∪ C₁ ∪ … ∪ Cₙ
selected result       = θρR
checked call          = Call(site, f, θρ, h₁…hₙ, evidence)
```

For an indirect call the callee is a checked value with a callable
signature. For a trait call the target may be a specific method slot
justified by a bound. A concrete instance supplies its implementation.

### How far information travels

Use one inference context per body. Check a signature before entering its
body. Register mutually recursive signatures together. A call consults the
signature and obligations visible at the definition site. It never opens a
callee body to discover an argument or learns a new bound from its callers.

Within an expression, connect the receiver, arguments, callback parameters,
callback results and enclosing expected type. A child may have an incomplete
type while siblings are being checked. Solve equations in either direction.
Do not finalize a nested call just because a recursive visit returned.

For local bindings I recommend allowing later uses in the same body to
fill an otherwise unresolved slot. Thus `let v = make(); take(v);` can learn
`T = i32` from a unique `take(Tag<i32>)`. All uses share one type. Two uses
requiring different invariant arguments conflict. An initializer that already
determines its type keeps it, including the ordinary default for a standalone
literal in `let n = 1;`. Later assignments convert to that type. No later
assignment supplies a compile-time value at an earlier point. Extending
`decl.var` this way needs a decision. The narrower alternative closes each
initializer immediately and requires `Tag<i32> v = make();`.

### Which evidence wins

1. Check explicit arguments, declaration kinds and arity. Match exact
   structure, including receiver arguments, reference targets, fixed array
   lengths and repeated invariant positions. Propagate associated types and
   callable signatures as soon as their inputs become known.
2. For a bare value parameter `T`, collect already typed argument sources
   together. If an exact binding exists, check each conversion to it.
   Otherwise prefer the unique source type to which every source can
   convert losslessly. For `i32` and `i64` that is `i64`, in either order.
   Do not invent a third type. If none works, require an explicit choice.
   This symmetric rule is proposed. It differs from first-argument binding.
3. Select overloads using receiver and argument evidence only. For the
   winner, match still-open result positions to their expected type,
   including outer rigid parameters. An already settled argument binding
   wins. Check the conversion of the result separately. Do not invert
   conversions to enumerate possible source types.
4. Contextualize literals. For unresolved literal-only numeric positions
   use [conv.literal](../spec/types.md#conversions), checking fit. For a
   shared integer position use the first of `i32`, `i64`, `i128` holding all
   its values. For floats use `f64` absent context. Check mixed operands
   under the applicable conversion rule. Apply declared defaults only to
   slots still free where the language permits defaults. Recheck bounds,
   representability and conversions. A default cannot repair a conflict.
5. Require a total answer for every slot. Report the earliest unsatisfied
   obligation with the evidence that caused it. Unconstrained parameters,
   competing choices and contradictions are different errors.

These priorities apply regardless of the order in which the checker visits
the syntax tree. Within a dependency cycle, collect all evidence of the same
priority before choosing. A tentative choice has to survive all constraints.
A cycle with no independent evidence needs an annotation.

### When solving ends

Keep a queue of obligations and a list of dependents for each open term.
Each attempt either proves a goal, disproves it or reports the terms it
needs. A blocked goal waits for one of those terms to change. When the queue
empties, process the next eligible source of weaker evidence. Never commit
a default while a stronger independent source can still decide the slot.

At the final fixed point, inspect every unresolved component together.
For a missing input, point to the declaration and its use. For a conflict,
show both origins, even when one came through an intermediate call.
For a cycle, show the dependency preventing progress. For ambiguity, list
the tied signatures and the argument that would distinguish them.

For example, `constant()` should produce a diagnostic of this form.

```text
cannot infer T in constant()
  T is declared on constant<T>
  neither the parameters nor the result i32 mention T
  supply an argument explicitly, for example constant<i32>()
```

The completeness target is structural equality of finite, well-kinded
terms with direct bindings. For this fragment, decomposing matching
constructors and substituting flexible variables with an occurs check
should produce the most general solution whenever one exists. A solution
can still contain free variables. A concrete executable cannot.
Overload choices, directional conversions and const evaluation add
restrictions. The compiler need not find every mathematically possible
solution to a value equation. It must explain which obligation it could
not establish.

### Overloads cannot be selected by their results

Give each candidate an isolated snapshot. Check arity, explicit slots,
receiver, arguments, applicable bounds and conversions. A possible candidate
with a pending goal stays pending. Discard a candidate only on a proven
contradiction. Roll back its bindings, capture decisions, rewrites,
diagnostics and instance requests. Commit only the winner.

Use [call.overload](../spec/expressions.md#calls) for free functions and
methods. Rank by required argument conversions, including Silver's existing
literal and borrow preferences. A tie is an ambiguity. A parameter used
only in a result can stay open during selection. The surrounding result
cannot rescue a worse candidate, reject a tied one or cause a retry after
selection. For example, if `pick(i32)` and `pick(i64)` tie on a `u8`,
annotating the result cannot resolve the tie.

A selected outer parameter can complete the generic result of a nested
call. It cannot choose between two nested overloads with equally good
arguments. Track the source of each constraint so expected results cannot
feed back into ranking through another variable. If selection depends on
such a cycle, report ambiguity. Require a cast on an argument or an
explicit generic argument. Do not use declaration order.

### Two derivations

Given `Tag` and `make` above and `i32 take<U>(Tag<U> x, U y)`, consider
`take(make(), a)` where `a` is `i32`.

| Source | Constraint | Consequence |
| --- | --- | --- |
| The two calls | `make : () → Tag<?m>`, `take : (Tag<?u>, ?u) → i32` | Each call has its own slots. |
| Argument one | `Tag<?m> = Tag<?u>` | `?m = ?u`, even before either is known. |
| Argument two | `?u` receives an `i32` | Both slots resolve to `i32`. |
| Finalization | `take<i32>(make<i32>(), a)` | Evaluate `make()` before reading `a`. |

For `Tag<U> relay<U>() { return make(); }`, the return gives
`Tag<?m> = Tag<U>`. The checked body records `make<U>()`.
Specializing `relay<i32>` composes `{U ↦ i32}` with `{T ↦ U}`.
The inner call becomes `make<i32>()`. No caller can change how another
instance of `relay` type checks.

## Applying the same rules throughout a body

| Construct | Source of constraints | Evidence to preserve |
| --- | --- | --- |
| Declaration, assignment, return | Annotation, destination place, declared result | Actual type, conversion, storage and transfer |
| Struct, array, tuple, enum | Expected constructor and field types, payloads, positional length | Nominal identity, active variant, ordered field initializers |
| Field, index, slice, iteration | Receiver, dereference rules, index type, iterator and item projections | Place projections, view loans, chosen methods and bounds checks |
| Operators and casts | Built-in operand rules or selected trait method, explicit cast target | Signedness, width, comparison mode and each adjustment |
| Conditional, match, fallback | Check conditions and patterns against their inputs. Share the expected result across yielding paths. | Arm conversions, bindings, guard failure and exits |
| Function value, lambda, method chain | Function signature, receiver, callable bound, parameter annotations and body result | Resolved callable, ABI, environment and capture mode |
| `launch`, `wait` | Selected call returning `R`, handle `Task<R>` | Send checks, borrowed arguments, join and consumption |
| Macro or generated code | Resolve each expanded use in its proper lexical scope | Original and expanded sites, distinct identities for generated operations |

A join without an expected type uses the common exact type, or the unique
permitted conversion target among the yielding arms under the proposed
symmetric rule. Ignore diverging arms for that choice. All diverging arms
give `never`. An omitted lambda parameter can wait for a callable input.
If it remains open, ask for its type. Neither a method name nor the current
set of imported impls is enough to invent a receiver type.

### Const inference and evaluation

Keep type and const slots in the same substitution. Separate forming a
symbolic term from evaluating it. In the array example, `same` binds its
type argument to `Array(i32,3)`. The local `b` therefore has that type.
Matching `&b` against `&Array(?T,?N)` binds both parameters directly.
Inside a type-only caller with `&U[3]` the answer is `{T ↦ U, N ↦ 3}`.
Inside a caller with `&U[M]` it is `{T ↦ U, N ↦ M}`.

1. Check a const expression against its declared type and its dependencies.
   Bind a direct occurrence of a parameter. Repeated occurrences must agree.
   Decompose known aggregate constructors where the fields determine their
   components. For a positional array initializer infer its count only if
   the length is open. A known length still permits omitted zero elements.
2. Retain expressions like `N * 2` as typed operations. Substitute a known
   `N` and evaluate. The single equation `N * 2 = 16` does not bind `N`.
   Never infer from runtime slice lengths or tensor extents. Compare identical
   symbolic terms structurally. Record a remaining equality on outer
   parameters as an explicit instance requirement only where the language
   permits deferral. Otherwise require evidence at the definition.
3. At each use, compute [flow facts](../const-generics.md#constant-propagation-at-the-point-of-use)
   over the control-flow graph. Unreachable predecessors contribute nothing.
   Equal typed values on all reachable paths survive a join. Disagreement
   gives unknown. An assignment can restore a known value. Invalidate facts
   on possible writes through aliases, mutable calls, volatile access and
   concurrent mutation. A loop must stabilize before a fact can select an
   instance. A missing call summary invalidates all possibly affected facts.
4. Alternate dependent typing and flow queries only as facts become stable.
   If a const argument depends on an earlier call whose write set is
   unresolved, wait or use a conservative write set. A speculative fact
   cannot justify the overload whose selection made the fact true.
5. Evaluate closed terms using the target and the rules of their context.
   For [const arguments](../const-generics.md#compile-time-arithmetic),
   reject intermediate integer overflow and division by zero. Preserve
   target float rounding. Use the target layout interface for size and
   alignment. Do not evaluate an operand merely to compute its type.
6. Use [typed value identity](../const-generics.md#specialization-identity)
   across matching, specialization and imports. Include float bits, signed
   zero, string bytes, ordered fields and active enum payloads. Exclude
   padding and compiler addresses. Distinguish a runtime dependency, an
   unsupported evaluator operation, a cycle and an invalid computation.

The proposed extension to result context would allow `Block<7> b = make();`
when the sole signature is `Block<N> make<const i64 N>()`. This is a direct
match. The current const rules describe inference from arguments. Extending
them to results needs approval.

### Checking generic bodies and bounds

A definition must type check for arbitrary values of its parameters under
its declared assumptions. Register trait defaults, supertraits, aliases
and associated equalities in the declaration environment. A call to
`needs_named(&x)` in `relay<U>` requires evidence that `U` implements
`Named`. An unrelated caller that happens to pass a suitable concrete type
cannot supply a missing public contract. A generic method receives its own
slots in addition to the owner's slots.

Distinguish three outcomes when checking the definition.

- **Proved.** Record the direct operation or the bound and method slot that
  justify it. This includes symbolic forwarding to another generic.
- **Depends on an instance.** Record the exact predicate, operands and
  source, for example a valid layout or a target workgroup limit. Only
  designated obligations may wait. They must contain no inference variables.
  At each required instance substitute and discharge them before emission.
- **Invalid.** Reject the definition even if nobody calls it. Missing methods
  on an unbounded parameter belong here under `generic.checked-once`.

[Q5](../spec/open-questions.md) leaves generic operators and copies open.
During migration retain their current per-instance checks as explicit
obligations. My preferred endpoint is to make the built-in operations
expressible as bounds, then require those bounds and `Copy` where needed.
That is a separate language decision. Inferring a missing public bound from
today's use sites would make imports change the definition's contract.

### Effects, ownership and order

Inference can inspect a later argument first. Evaluation follows
[expr.order](../spec/expressions.md#order-and-operators). Lower the checked
body to ordered operations with explicit places, temporaries, calls, branches
and exits. Preserve short-circuiting, one evaluation of a compound assignment
target, macro argument multiplicity and the evaluation of a return value
before defers and cleanup.

Run [ownership and borrow analysis](../spec/ownership.md) on those operations.
Track initialization per place, reachable loans and reference origins,
including those carried through a generic value or closure. Require
initialization on every incoming path before a read. Retain possible loans
from any path. Iterate loop back edges to stability. Apply the selected
parameter modes to all arguments and recheck loan conflicts at the call.
For example, knowing the type of both arguments cannot make
`f(&x, move x)` valid while the borrow is live.

Track moves, partial moves, reinitialization, overwrites, reference refill
and each scope exit. Each initialized owner is transferred or cleaned up
once along an ordinary exiting path. Struct destructors precede field cleanup.
An enum with its own destructor manages its payload. Preserve projected
owner state across internal references and the separate foreign ABI checks.
Keep raw-pointer warnings and foreign contracts explicit. Type inference
cannot prove arbitrary foreign code safe.

Compute return origins, possible writes, callable captures, thread and
device restrictions from the checked operations. Propagate summaries across
recursive calls to a conservative fixed point. Verify them against concrete
instances. A missing or unproved summary never grants permission to escape,
share, read a constant or execute on a device.

## Workgroups as a test of the model

Register the host and device signatures together before checking bodies.
The host signature replaces the kernel context with the device argument
and views with tensors. Both signatures refer to the same declared slots.
Check the device body with typed operations before lowering phases to CPU
loops or GPU barriers.

For a tiled product with `Group<2, { S, S }>` and `Tensor<T, 2>` arguments,
the tensors determine `T` and confirm the rank. The host signature has no
equation for `S`. Repeating `S` in the group shape says the tile is square.
It does not give the side length. Even if only one size fits a particular
device, device availability must not change generic inference.

| Caller intent | How the choice reaches the callee |
| --- | --- |
| Always use 16 | Declare a fixed `Group<2, { 16, 16 }>` or use a wrapper specializing the kernel. |
| Forward the caller's size | A wrapper with `<U, const i64 W>` calls `matmul_tiled<U, W>(...)`. Both slots are solved symbolically. |
| Choose a size and infer the element | Proposed `matmul_tiled<_, 16>(...)`. The current parameter placeholder rule excludes call arguments. |
| Omit the size | A proposed author default `const i64 S = 16` supplies it only if inference leaves it free. |

I recommend explicit forwarding and fixed wrappers first. Decide call
placeholders and defaults independently. Reusing a caller's similarly named
parameter by convention would break renaming. A default can change the
number of workgroups and the results of group reductions. It is observable.

Two labels, uniform and lane-dependent, describe values. Track **control**
and **memory effects** separately. A uniform literal inside a lane-dependent
branch does not make that branch safe for a collective.

- A group parameter or coordinate is uniform within its group. A lane
  coordinate varies. A pure deterministic operation joins the labels of
  its inputs. A call also needs a device-safe summary of its reads and
  effects. A load needs a uniform address and a stable, initialized source
  before it can count as uniform.
- A branch joins its condition into the control label. Include loop bounds,
  exits and path-dependent assignments. A phase or collective requires
  group scope and uniform control. All participating lanes must reach the
  same barriers in the same order. Mask inactive edge lanes for work,
  keeping them in the synchronization protocol.
- Enforce [kernel.local](../spec/kernels.md#hierarchical-spmd-shared-memory-and-accumulators)
  with per-buffer access and initialization facts. Own-index writes
  require a unique in-range lane mapping. A full `lanes()` phase proves
  complete initialization only if every element is covered on every path.
  An edge `items()` phase alone gives no such proof. Gather reads require
  complete initialization and a read-only phase. A join publishes the
  completed writes only after synchronization.
- Check pointer-free kernel data, captures, aliasing, write ownership,
  no-escape and resource limits independently. A shared reduction needs
  a single group result made visible to all participants. Independent
  floating-point reductions with different orders cannot justify a uniform
  branch merely because they have the same type.

The [group rules](../spec/kernels.md#hierarchical-spmd-shared-memory-and-accumulators)
do not settle every API choice. In particular, admitting more uniform loads,
allowing local atomics or differently shaped local storage, and choosing
portable limits need their own decisions. No inference rule grants them.

## The handoff to execution

Keep source syntax for editing. Extend the existing expression types and
resolved call records into a checked body that all consumers can read.
The minimum persistent facts are these.

```text
Definition = stable identity, binders, signature, assumptions, body, obligations
Expression = node identity, type, value or place, ordered children, adjustments
Call       = node identity, target, complete ordered arguments, parameter modes,
             result, bound evidence, source of each binding
Instance   = definition identity, normalized arguments, resolved evidence
Artifact   = instance, target, ABI, configuration, dependencies, compiler version
```

A node identifies a use, separate from the instance it requests. Share one
instance across two identical calls but preserve both evaluations. Serialize
definition identities and checked generic facts in module artifacts. Rebind
local IDs on import. Invalidate older artifacts when the contract changes.
A downstream overload with the same name cannot retarget an imported body.

For each checked edge `f → g[ρ]` and concrete caller substitution `θ`,
enqueue `g[normalize(θ ∘ ρ)]`. Resolve bound dispatch with its recorded
evidence. Memoize instances before visiting children so ordinary recursion
reuses the same key. Detect expanding specialization chains separately.
Detect recursive layout, cyclic const evaluation and cyclic trait evidence
at the responsible query. Use deterministic resource limits for unbounded
search or evaluation and report exhaustion with the dependency trace.
A limit never proves a program invalid or licenses a fallback.

### What success guarantees

| Point | Required invariant |
| --- | --- |
| Generic definition | Every term is well-kinded and scoped. Every call has a complete substitution over the enclosing binders. Only named, permitted obligations remain. |
| Concrete instance | No free parameters, holes, error terms or pending predicates. Every call, conversion, ownership action and layout needed by this target is known. |
| `agc check` | Validate the same reachable instances and semantic obligations as a build with the same inputs, flags and target. A library can export checked open definitions. |
| Code generation | Lower the selected operations and ABI. Never redo inference, overload ranking, signedness selection or borrow decisions. A missing fact is a compiler defect. |
| Language server | Read the same results. In an incomplete edit, retain partial answers with diagnostics. Never publish recovery terms as valid module facts. |

Check success cannot promise a linker, driver or device will succeed.
Runtime shape, allocation and bounds checks still apply. The intended
guarantee is that building a checked program cannot discover a missing type,
generic argument or callable. Proving that property for the compiler
requires separate work.

## Verification and migration

1. **Make missing evidence visible.** Extend the audit to check ordered
   substitutions and binder scope as well as expression types. Turn the
   three programs above into regressions. Fix the known `generic.infer`
   violations and report missing arguments at their calls. Keep the audit
   independent of the diagnostic path.
2. **Unify call checking.** Use scoped identities, delayed obligations and
   isolated candidate trials for functions, methods, constructors,
   operators, callbacks and generated calls. Compare the resolved target,
   arguments and adjustments with existing successful programs.
3. **Retain symbolic constants.** Move const template matching into the same
   checker. Keep the evaluator and flow analysis. Replace early concrete
   expansion with checked instance requests. Test type-only callers of
   const templates, conditional impls and imported definitions.
4. **Make downstream consumers use the recorded answer.** Migrate
   specialization, safety passes, module serialization and code generation
   together for each operation. Remove the corresponding re-inference path.
   Verify concrete bodies unconditionally before either checking or building
   succeeds. Use this boundary for group kernels.
5. **Decide extensions separately.** Measure changes on `std`, `tests` and
   `examples` before adopting later-use inference, symmetric conversions,
   const result inference, call placeholders, defaults or stricter bounds.
   Follow [Changing Silver](../spec/changing-silver.md) for any previously
   valid program that would acquire a different meaning.

For each step, compare inferred calls against explicit equivalents. Include
the selected declaration and substitutions in the comparison. Equal output
alone can hide a wrong instance. Use these properties as release criteria.

- Renaming binders, reordering candidate declarations or changing the
  solver's work order preserves the answer and diagnostics up to names.
- Substituting a checked generic call and checking its explicit concrete
  counterpart agree on types, conversions, calls and allowed effects.
- Successful calls survive nested wrappers, repeated macro expansions,
  source and module imports, cold and warm caches and disabled caching.
  Check optimized and unoptimized builds for each target independently.
- Conflicting lengths identify both sites. A runtime length, missing bound,
  ambiguous overload, escaping loan or divergent collective is rejected
  before emission. No unsuccessful candidate leaves a capture or instance.
- Differential tests compare constant evaluation with defined executions
  on the same target. Check side effects and drop counts on each exit path.
  Workgroup tests include partial tiles and compare defined CPU and GPU
  behavior under the specified floating-point rules.

The alternatives are to keep adding context to individual calls or to infer
contracts from every use across the program. The first leaves the split
between const and ordinary checking. The second lets unrelated clients
affect a library's meaning. The proposed boundary keeps constraints local to
a body and exports explicit contracts. Two precedents are
[Go's type equations](https://go.dev/ref/spec#Type_inference), which
distinguish the callee's unknowns from an enclosing function's parameters,
and [Rust's inference snapshots](https://rustc-dev-guide.rust-lang.org/type-inference.html#snapshots),
which let a failed candidate leave no bindings behind.
