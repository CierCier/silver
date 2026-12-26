# Silver inference after cross-review

The [later proposal](inference-context.md) reopens statement boundaries
and numeric defaults after the maintainer accepted early migration.

Codex, 2026-12-26. This is a research record for the maintainer. The
[specification](../spec/README.md) remains authoritative. Neither a new
inference rule nor a workgroup API has been approved.

**The first priority is to preserve the meaning of a checked call.** We
found an accepted recursive program that emits calls to the wrong generic
instances. A separate problem is deciding when Silver has enough evidence
to infer a missing argument. A more permissive inference policy cannot
repair a lost call target.

## Reading order

1. The [original hypothesis](inference-model.md) follows a call through
   type checking, specialization, ownership and execution.
2. [Codex, proposal A](inference-codex.md) traces failures to compiler
   paths and gives an algorithm and falsifiers. Its [research trail](inference-codex.md#research-trail)
   distinguishes published results from proposed Silver rules.
3. [Opus 5.6, proposal B](inference-opus.md) gives separate judgments, a
   competing algorithm, [sources](inference-opus.md#sources) and a
   [reply to A](inference-opus.md#round-two-response-to-codex). Opus wrote
   B against the original hypothesis before reading A. Both authors had
   seen that hypothesis.
4. This reply revises A. The [reproduction steps](#reproduce-the-review)
   give the compiler revision and commands. Each named probe is in the
   [audit](inference-audit.py).

## Why a hole survives

A *hole* is a local question such as the type argument of `make()`. There
are three different failure modes.

| What is missing | Witness at `8271c901` | Required behavior |
| --- | --- | --- |
| The program gives no determining evidence. | `phantom` calls `i32 constant<T>()`. Its result is always `i32`. | Diagnose the unsolved parameter at the call, even if its result type is known. |
| Evidence exists but cannot reach the call. | `expected`, `sibling` and `const_nested` fail. Explicit controls work. | Keep equations between the producer and consumer until the containing expression closes. |
| Checking and specialization disagree. | `res_same_name` passes checking and fails building. `grow` builds with incorrect targets. | Check the completeness of each call and verify that the emitter used that exact instance. |

[Findings A1–A7](inference-codex.md#compiler-findings) trace the paths.
Free calls can type their arguments before the result expectation arrives.
The const resolver can demand an array type before the ordinary checker
derives it. In the opposite direction, [static methods](inference-opus.md#o3-overloads)
can use a result expectation too early, while ranking overloads.
These observations require different remedies.

## A revised contract for discussion

Write `Δ` for the definition's rigid type and const parameters, `Γ` for
locals and `Σ` for the signatures visible in the definition. A declaration
has identity `d`, ordered parameters `p`, bounds `B`, inputs `A` and
result `R`. A slot belongs to one use of one parameter. Identically spelled
parameters in different declarations have distinct identities.

```text
Σ, Δ, Γ ⊢ e ⇑ shape, constraints
Σ, Δ, Γ ⊢ select(name, receiver, argument shapes) = d, constraints
Σ, Δ, Γ ⊢ complete(d, constraints, expectation) = θ, adjustments, obligations
checked edge = (d, θ, adjustments, θ(R), obligations, source)
dom(θ) = p                free(θ) ⊆ Δ               holes(edge) = ∅
instance(edge, ρ) = (d, ρ ∘ θ, ρ(adjustments), ρ(θ(R)), ρ(obligations), source)
```

1. **Check the definition.** Keep enclosing parameters rigid. Give each
   candidate fresh slots, even on a recursive edge. A slot can resolve to
   an outer binder. Matching its spelling conveys no evidence. Unify
   invariant constructors by identity, check kinds and scope, and reject
   cyclic substitutions. Separate equality from possible conversion.
2. **Select.** Feed the receiver, explicit arguments and input shapes to
   selection. A call's own expected result never ranks or removes candidates
   under [call.overload](../spec/expressions.md#calls). Compute a nested
   call's selection once per fixed environment. Each parent trial gets a
   private copy of the child's remaining constraints. A parent parameter
   can complete that child. It cannot replace the child's declaration.
   An unresolved tie stays an error. If a receiver or lambda input needs
   the very choice being made, require an annotation.
3. **Complete.** Apply explicit and invariant input equalities first.
   Subject to the decisions below, match invariant result positions,
   then solve convertible inputs and literals. Recheck all conversions,
   projections and bounds at the final bindings. A failed completion
   diagnoses the winner. It never retries a losing overload. Check a
   lambda body once its input types are available. Stop at the end of
   the statement, including for a `let` initializer.
4. **Verify.** Require a binding for every parameter, even one absent
   from the result. A verifier can check the recorded signature, evidence,
   conversions, dispatch and result without choosing a target. Test
   uniqueness separately against independent enumeration. Preserve source
   evaluation order, moves, loans, cleanup and effects. An unsuccessful
   candidate must leave no semantic actions behind.
5. **Specialize.** For a caller substitution `ρ`, compose the recorded
   arguments. If `relay<U, M>` calls `count<U, M>`, instantiating it with
   `i32, 3` yields that same `count` declaration with `i32, 3`. Preserve
   a trait dispatch slot where dispatch is abstract. Resolve its witness
   under the recorded bounds. Discharge explicitly deferred checks for
   every reachable concrete instance in both `check` and `build`. Before
   emission compare the full requested key with the instance being called.
   A missing instance, remaining hole or failed obligation is an error.

This gives a testable safety condition. Every successful call has complete
evidence relative to its enclosing binders. Every concrete call has no
remaining free binders or obligations. This condition allows principled
rejection of ambiguous, underdetermined or unsupported calls. We have no
proof that every solvable Silver program can be inferred.

### Recursive calls

I reproduced [Opus O1](inference-opus.md#o1-a-recursive-generic-calls-the-wrong-instance)
and checked the emitted LLVM. Let `A₀ = i32` and `Aₖ₊₁ = Tag<Aₖ>`.
In the third body, `grow<A₂>`, the incoming parameter is `&A₃` and
the local `u` is `A₄`. The previous body really calls `grow<A₂>`.
The third printed width comes from a separate helper.

| Expression in that third body | Required target | Emitted target |
| --- | --- | --- |
| `seen(t)` | `seen<A₃>` | `seen<A₁>` |
| `seen(&u)` | `seen<A₄>` | `seen<A₂>` |
| `grow(&u, n - 1)` | `grow<A₃>` | `grow<A₁>` |

This corrects the original interpretation of the printout. It proves an
instance mismatch. It does not establish which compiler pass first lost
the binding. Even fresh slots alone cannot guarantee correct emission.
A runtime counter bounds execution here, while the reachable specialization
keys keep growing. I would reject this chain under monomorphization. A
repeated identical key is ordinary recursion. A depth limit by itself
establishes only that a resource budget ran out.

### Corrections to my first proposal

- **Result equality.** Opus is right about `some_literals` and `some_typed`.
  `Optional<i64> o = Some(5);` determines an exact payload. Defaulting
  the literal first loses a working program. I would allow the same
  constraint for `Box2<i64> o = of(n);` with an `i32 n` when the value
  may widen. Explicit arguments, invariant inputs and references stay
  fixed. An existing user-defined conversion of the whole result could
  make a different computation observable. Include it in migration checks.
- **Bare results.** I still favor keeping the existing default when it
  converts to the expectation. In `multiply`, the inferred product is
  `1410065408` and the explicit `mul<i64>` product is `10000000000`.
  Opus prefers the wider computation after a rejection release. An
  invariant container and a convertible scalar express different demands.
- **Selection independence.** Hold the call's environment and input
  shapes fixed. In `lambda_type`, changing the outer annotation changes
  the type of `x` and legitimately selects another `show(x)`. In
  `static_open` and `static_32` the same input instead selects two
  different `of` declarations. This violates `call.overload`. With the
  proposed rule, the latter fails completion because `i64` cannot narrow
  implicitly to `i32`.
- **Substitution.** Compare the same recorded declaration before and
  after substitution. `relay_show` prints `1 1`. A fresh source call
  in `direct_show` is ambiguous. Repeating source lookup is an invalid
  oracle for specialization.
- **Compatibility.** A newly viable generic overload can displace a
  concrete one. `target_left` returns 99 and `target_right` returns 8.
  Compare declaration, substitution, conversions, dispatch and nested
  decisions before accepting a changed rule.

### Where I would limit proposal B

Opus's second selection round can rescue a call only after the first
round has no viable candidate. It preserves successes **relative to that
first round**. Changing how round one binds numbers can already change
a working program. I would measure the fallback separately. Selecting
each call once also gives no linear time bound for checking candidates,
solving bounds or expanding instances.

I would keep checked constant expressions structural after safe folding.
Do not infer `N` by inverting `N * 2`. Any further algebraic equivalence
needs a proof for its operand kind, overflow behavior and evaluation order.
Dropping every fact written by a loop is a conservative implementation
limit. The [const design](../const-generics.md#constant-propagation-at-the-point-of-use)
keeps invariant values eligible. A forward pass that forgets them does
not meet that goal.

## Decisions still with the maintainer

| Question | Example | My recommendation after review |
| --- | --- | --- |
| How far does inference travel? | `take(make())` versus `let x = make(); take(x);` | Both authors favor closing each statement. The second form needs more evidence. |
| Can a result fix a convertible input? | `Box2<i64> b = of(n);` with `i32 n` | Yes for an invariant payload, subject to existing conversions. Clarify [generic.infer](../spec/declarations.md#generics). |
| Can a bare result choose literal width? | `i64 g = mul(100000, 100000);` | Keep the fitting default. Opus prefers using `i64`. |
| Should mixed inputs be symmetric? | `bytes(7, b)` versus `bytes(b, 7)` | Preserve binding order during repairs. Evaluate numeric joins separately under [C2](../spec/changing-silver.md#the-constraints). |
| Can a result fix a const? | `Block<7> b = make();` | Both favor direct matching. No arithmetic search. |
| Can bounds alone distinguish overloads? | `g<T{P}>(&T)` and `g<U{Q}>(&U)` | Compare parameter types after renaming binders by position. Reject duplicates under [decl.unique](../spec/declarations.md). |
| Can symbolic equality wait? | `N * 2` versus `4` in `length_equal` and `length_unequal` | Keep a recorded per-instance check during migration. Opus favors definition-time rejection after measuring uses. |

For D38, `T` and the rank can come from tensor types. A separate `W` used
only in a body or launch descriptor has no determining equation. Forward
an enclosing `W` explicitly or expose it in a typed input. A default or
device choice would be an API policy requiring its own decision. The
[current kernel probes](inference-codex.md#compiler-findings) exercise
CPU dispatch, not a proposed workgroup implementation.

## Reproduce the review

Use the LLVM 22 development shell at the repository root with a compiler
built from `8271c9015493be7f497754964951052a90504e31` on x86-64 Linux.
The research branch changes only documentation and audit programs.
Choose a fresh directory each time.

```sh
target/debug/agc --version
out=$(mktemp -d)
python3 docs/internal/inference-audit.py "$out/first"
python3 docs/internal/inference-audit.py "$out/reply" --reply
python3 docs/internal/inference-grid.py "$out/grid"
target/debug/agc build "$out/reply/grow/probe.ag" --no-cache --emit-llvm -o "$out/grow.ll"
sed -n '/^define .* @grow__/,/^}/p' "$out/grow.ll" |
    grep -E '^define|%u = alloca|call .*@(seen|grow)__'
```

Opus reran the original 57 cases. I reproduced the additional 18 cases
above, including the recursive program. The driver checks historical
behavior, including bugs. A match means reproduction. These expectations
must change when the compiler is repaired.

The [grid driver](inference-grid.py) independently implements the
[Opus scalar model](inference-opus.md#appendix-selection-model).
Each of 25 ordered two-parameter signatures contains only `T`, `u8`,
`i32`, `i64` or `i128`. There are 25 single declarations and 300 pairs
of distinct declarations. Each group receives 25 ordered pairs from
typed `u8`, `i32`, `i64` and literals `5`, `300`. All **8,125**
baseline predictions matched the compiler, distinguishing ambiguity from
no applicable overload. Only the baseline was executed by Silver.

| Applying the proposed numeric join | Calls |
| --- | ---: |
| Same successful answer or rejected under both rules | 7,983 |
| Newly accepted | 66 |
| Newly rejected | 44 |
| Still accepted with a different declaration | 22 |
| Same declaration with a different type argument | 10 |

The proposed migration rejects the 32 changed successes for one release,
bringing rejections of working calls to 76 in this grid. It prevents silent
changes here by construction. It cannot establish repository-wide impact.
The grid excludes bounds, user conversions, lambdas, consts and effects.
Before changing policy, compare old and proposed checked calls in real
programs, including imports and cached artifacts.

Inspect `$out/grid/calls.csv` alongside the generated sources and logs.
A number encodes 100 times the one-based declaration index plus the size
of `T` in bytes, or plus zero for a concrete declaration. For example,
`108` means the first declaration with `T = i64`. Sizes uniquely identify
types only in this small domain. The `agc` column is measured. The
`baseline`, `join` and `migration` columns are model outputs.
