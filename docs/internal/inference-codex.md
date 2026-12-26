# Silver inference research, Codex proposal

Codex proposal for review against compiler `8271c9015493be7f497754964951052a90504e31`.
The [original design](inference-model.md) is a hypothesis. This report
challenges its priority rules. The [language specification](../spec/README.md)
still governs Silver.

I recommend one constraint solver with **a separate decision about which
facts may choose a declaration**. Inference should traverse nested calls in
both directions. It must preserve the language's order of evaluation and
the observable type of calls that already work. Some attractive symmetric
rules fail the last test.

## Reproduce the evidence

The [audit](inference-audit.py) contains the Silver source and expected
historical outcome for every observation, including bugs. Use a compiler
built from the revision above in the LLVM 22 development shell. From the
repository root, choose a fresh output directory.

```sh
target/debug/agc --version
python3 docs/internal/inference-audit.py /tmp/silver-inference-audit
```

To isolate the main compatibility counterexample, run a smaller set.

```sh
python3 docs/internal/inference-audit.py /tmp/silver-numeric-audit \
	--case narrow_first --case narrow_last --case explicit_byte --case explicit_int
```

On x86-64 Linux, 31 programs ran, 23 failed checking, and three passed
checking and failed to build. The first 31 probes from the original
investigation are included. A successful run can still expose a bug,
as in `unused_bad`.

Each case directory includes `probe.ag`, the exact commands, exit statuses
and diagnostic logs for checking, building and running. Every case gets a
fresh cache directory, a build with `--no-cache`, a first cache-enabled
build and a repeat. A repeat does not prove a cache hit. The program exit
status is the measurement. For example, status 8 means eight bytes in the
width probes. A diagnostic expectation matches the phase and a message
fragment. A difference from this snapshot merits inspection. It may be a
fix. This is research data, unsuitable as a permanent acceptance suite.

### Compiler findings

| Claim | Reproduce by case ID | Observation | Source and interpretation |
| --- | --- | --- | --- |
| A1. A renamed binder changes the failure phase. | `res_same_name`, `returning`, `res_forward` | With `T`, checking succeeds and building cannot find `make`. With `U`, checking rejects the return. Explicit `make<U>()` runs. | [Named calls](../../bootstrap/stage0/agc/src/semantic/typeck/calls.rs), `check_named_call`, omits the expectation for free functions. [infer_type_params](../../bootstrap/stage0/agc/src/semantic/typeck.rs) uses names as keys. Renaming must be immaterial. |
| A2. A call can lack an instance even with a complete result type. | `phantom`, `noop` | Checking succeeds and building fails. The first call returns plain `i32`. | [admit and record_callable](../../bootstrap/stage0/agc/src/semantic/typeck/overload.rs) can keep an incomplete map and omit absent entries. [record_function_monomorph](../../bootstrap/stage0/agc/src/semantic/typeck.rs) skips incomplete maps. Both calls require a missing-argument error under [generic.infer](../spec/declarations.md#generics). |
| A3. A known expectation fails to reach the producer. | `expected`, `nested`, `sibling`, `explicit`, `sibling_explicit` | The inferred versions fail. The explicit controls run. | [resolve_overload_with_explicit](../../bootstrap/stage0/agc/src/semantic/typeck/overload.rs) types most arguments first. The declared result context in `expected` already falls under `generic.infer`. |
| A4. An extra phase boundary loses array evidence. | `const_direct`, `const_nested`, `const_nested_control`, `type_outer`, `const_outer` | An annotation repairs `count(&b)` after `let b = same(a)`. The type-only wrapper fails. The const-generic wrapper works. | [Frontend::run](../../bootstrap/stage0/agc/src/frontend.rs) and [candidate](../../bootstrap/stage0/agc/src/semantic/const_generics/resolve.rs) demand specialization before normal type checking. [Direct matching](../const-generics.md#inference-from-argument-types) should suffice. |
| A5. Unused bodies receive different checks. | `unused_bad_type`, `unused_bad` | Adding a const parameter suppresses the error for `x.missing()`. | A method missing from declared bounds violates `generic.checked-once`. This case does not depend on the open operator and copy question [Q5](../spec/open-questions.md). |
| A6. A runtime path join changes available evidence. | `flow_split`, `flow_equal`, `conflict` | Different possible values fail, equivalent assignments run, conflicting lengths fail. | Keep [point-of-use evaluation](../const-generics.md#constant-propagation-at-the-point-of-use). A concrete caller passing `false` cannot fix a missing fact in an ordinary callee body. |
| A7. A kernel's signature determines which dimensions propagate. | `kernel`, `kernel_open`, `kernel_explicit` | A CPU scale kernel infers `f32` and rank 2. Adding independent `W` fails. Writing `scale<f32, 2, 16>` works. | [kernel.generic and kernel.dispatch](../spec/kernels.md#declarations-and-signatures) expose the type and rank to host calls. This tests current kernels. Workgroups are still a design exercise. |

These results isolate observable differences. The source references identify
paths consistent with them. Proving that a particular edit fixes each defect
requires a failing regression and a patched compiler.

### A silent change in two lines

```silver
i32 bytes<T>(T x, T y) { return (i32)@size(T); }
i32 main() {
	u8 w = 1;
	return bytes(7, w);
}
```

This returns 4. Exchange the arguments and it returns 1. The function ignores
the argument values. Only the choice of `T` explains the width. The explicit
`i32` and `u8` controls reproduce the two results. A second experiment uses
a global to observe the chosen width even after the result widens.

| Test | Observed | My candidate rule | Consequence |
| --- | --- | --- | --- |
| `narrow_last`, `narrow_first` | 4, 1 | 1, 1 | The first program changes meaning. |
| `narrow_big`, `narrow_big_rev` with 300 | 4, rejected | Both reject because 300 cannot fit the typed `u8` argument's type. | One accepted program would need `bytes<i32>`. |
| `typed_pair`, `typed_pair_rev` with `i32`, `i64` | Rejected, 8 | 8, 8 | A new acceptance. |
| `pair_literal`, `pair_literal_rev` | Rejected, 8 | 8, 8 | The two literals together require at least `i64`. |
| `width_expected`, `width_explicit`, `width_typed` | 4, 8, 4 | 4, 8, 4 | The original design's result-before-literal order would change the first to 8. |

There is a small impossibility result here. Preserving both successful
`bytes` calls requires two different widths. Symmetry requires one width.
No single rule satisfies both demands. [Changing Silver, C2](../spec/changing-silver.md#the-constraints)
requires a rejection release before changing meaning. I would preserve
the existing binding order in the first compiler repair. Consider the
symmetric policy below separately, after measuring the affected calls.
A migration diagnostic should show both inferred types and both explicit
spellings. Existing rejections and potential changes to successful programs
need separate counts.

## Proposal A, staged bidirectional inference

This is a proposed contract. The audit measures today's compiler. It cannot
validate a future implementation.

### A definition and an application bind different variables

Write `Δ` for the rigid parameters and declared bounds of one definition.
Write `Σ` for visible signatures. A binder has a declaration identity and
an ordinal. A flexible variable belongs to one candidate at one call site.
A signature is `∀p:k. B ⇒ (A → R)`, with vectors of parameters and
arguments. Kinds are `Type` and `Const(τ)`. Check dependent slot kinds in
declaration order. `Γ` holds local types and `G` is the set of obligations.

```text
Σ Δ Γ ⊢ e ⇒ τ | G        synthesize a type and goals
Σ Δ Γ ⊢ e ⇐ τ | G        check against a type and emit goals
Δ ⊢ θ : p                θ fills every slot of p with a scoped term of its kind
Δ ⊢ θB                   all instantiated bounds have evidence
```

A complete symbolic call has a target, a total `θ`, adjustments and
evidence. Its free parameters are a subset of `Δ`. A missing slot, a
recovery value or a solver variable fails this test. A deferred check
is legal only for an expressly permitted predicate over `Δ`. A missing
type is never such a predicate. A concrete call additionally has no free
parameters or deferred predicates.

For `relay<U>(&U[3] x)` calling `count(x)`, the answer is
`{T ↦ U, N ↦ 3}`. For `relay<i32>`, compose with `{U ↦ i32}`.
Preserve the inner declaration identity. Apply the same rule to receiver
slots, anonymous indices and callbacks. A recursive edge gets fresh slots
even if its target is the caller.

### Selection and completion

Use the following decision procedure for each complete expression. Share
solver state through nested calls within that expression. Rigid parameters
and local types are visible throughout the body.

1. **Instantiate.** For each candidate, supply explicit arguments and fresh
   variables for omitted slots. Create a private set of equalities,
   conversions, literal constraints, trait goals and deferred children.
   Reject wrong arity or kinds, impossible bounds and structural conflicts.
2. **Collect input evidence.** Unify identical constructors componentwise.
   Treat rigid variables as constants. Reject `?X = Vec<?X>` and bindings that
   escape their scope. Preserve exact receiver, reference and invariant
   arguments.
   Delay a projection until the receiver and impl inputs determine it.
   A child with one target may export an unsolved result to the parent.
   Its variables remain linked to that child's call record.
3. **Rank without the result.** Compare only candidates' receiver and input
   conversions. Use each candidate's own parameter types when trying
   nested arguments. Never pass this call's expected result into these
   trials. A candidate cannot commit while a blocked competitor could tie
   or beat it. A tie remains ambiguous. A goal requiring a choice of this
   very overload to establish its own applicability requires an annotation.
4. **Complete the selected candidate.** Fill still-open result positions
   from the expected type. Preserve established inputs. Then apply permitted
   defaults and check remaining conversions and bounds. Check the final
   result conversion separately. A failure here cannot reopen selection.
5. **Freeze.** Validate every child and every slot, including parameters
   absent from `R`. Commit exactly one checked tree. An unresolved component
   reports the missing evidence, two conflicting sources, or the tied
   candidates. Discard every losing trial's side effects.

For a uniquely selected signature, a bound referring only to a result slot
can wait for completion. A slot with no possible source in the signature,
bounds, defaults or explicit list is already impossible. Evaluate nested
overloads by the same rule recursively. For a lambda, check agreed parameter
types and use the callable result to complete independent slots. If choosing
between candidates would require guessing untyped lambda parameters, ask
for an annotation. This conservative rule can reject solvable programs.

**Falsifier.** In `choice_nest`, the two outer declarations take
`Tag<i32>` and `Tag<i64>`. In each isolated trial the inner `make()` can
produce the requested tag with zero conversion. The outer result annotation
must leave the tie intact. In `choice_nested_control`, explicitly fixing
the inner type selects the first declaration. In `sibling`, there is a
single outer target. Matching `Tag<?m>` with `Tag<?u>` and the sibling
with `i32` gives `?m = ?u = i32`. These cases distinguish legitimate
backward propagation from result-directed overload selection.

**How far back?** In `two_levels`, `Tag<i32> x = same(make());` first
relates the input and output of `same` to `Tag<?m>`. Neither call has a
competing declaration. Completing the outer result should bind `?m = i32`
in the inner call. The compiler currently needs `make<i32>()`, as shown by
`two_levels_control`. The [lambda suite](../../tests/lambda_param_inference_test.ag)
already tests propagation through nested `map` and `collect` calls.
Treat those contextually checked lambda bodies separately from bare
numeric arguments. Their result expressions receive the selected callable
type before falling back to literal defaults.

### Numeric policy to evaluate separately

For a free numeric slot shared by ordinary value parameters, let `S` be the
set of their already typed source types and `L` their literal values.
Explicit and invariant bindings take precedence. Otherwise, for nonempty
`S`, compute the following finite set.

```text
A = { t in S | for every s in S, s converts losslessly to t }
```

Require a unique member and check every literal against it. If `S` is empty
and `L` consists of one or more integers, choose the first of `i32, i64, i128` fitting
all values. Use `f64` for float literals in the absence of typed context.
For a mixture of integer and float literals, use `f64` only if all integer
values qualify under Silver's literal rules. Otherwise require annotation.
Apply this policy only to a slot with input evidence before using the call's
result. A directly typed literal such as `u8 w = 7;` still receives its
declared context. This rule makes no prediction about overload costs beyond
[call.overload](../spec/expressions.md#calls).

The rule is permutation invariant because `S` and the fit predicate ignore
argument order. It is deliberately incomplete for conversion search.
For instance, an explicit third type might accept two inputs even if no
member of `S` does. Requiring the declaration or user to name it avoids
searching all possible supertypes. Preserve source evaluation order under
[expr.order](../spec/expressions.md#order-and-operators) even when solving
constraints in a different order.

### Limits on propagation

- **Local bindings.** I would first close each initializer at the statement
  boundary. `use(make())` can succeed and `let x = make(); use(x);` still
  needs an annotation. The cost is that extracting a local can break
  inference. The benefit is that a later edit cannot change earlier
  diagnostics or overloads. The [original draft](inference-model.md#how-far-information-travels)
  recommends allowing later uses to fill holes. I would consider that as a
  separately measured extension limited to previously unresolved slots.
- **Constant arguments.** Infer a direct typed index, preserve a checked
  expression over outer binders, or use a proven point-of-use value.
  Never invert arithmetic or assume a runtime length. I favor allowing
  direct result matching for `const_res` as a separately approved extension.
  A default for an unconstrained tile size remains policy. The caller tests
  `carg_forward` and `carg_unlinked` show why a matching name cannot count.
- **Body checks.** Check ordinary methods against declared bounds even in
  unused templates. Retain explicit per-instance obligations for Q5 during
  migration. A concrete instance must discharge them. Keep target layout,
  resource checks and constant evaluation separate from type equality.
- **Safety.** Preserve modes and adjustments through substitution. Verify
  moves, loans, captures, initialization, cleanup, thread transfer and
  kernel effects on ordered operations. Reject an illegal selected call.
  Retrying another candidate could change which values get moved.
  Uniform data alone does not prove that every lane reaches a collective.

## What would establish correctness

A second checker for the elaborated call can test `Δ ⊢ θ : p`, instantiated
bounds, each recorded adjustment, the instantiated result and the chosen
dispatch slot. It needs no inference. It cannot establish uniqueness by
itself. For small overload sets, compare the production selector with an
independent enumeration of viable argument-only candidates and scores.

| Obligation | Counterexample or test that would refute it |
| --- | --- |
| Scope preservation | Renaming a bound parameter changes acceptance, target or runtime width. |
| Substitution | A symbolic edge composed with a concrete caller differs from the same explicitly specialized edge in the same definition environment. |
| Selection independence | Changing only the expected result breaks an input tie or selects a different declaration. A later result mismatch is allowed. |
| Phase agreement | A checked concrete call lacks a target or binding at emission. A linker failure is outside this claim. |
| Order preservation | Switching solver work order changes calls, conversions, side effects or drop counts. |
| Separate compilation | Importing the same checked body from source and an artifact changes a decision in that body. |

For finite free constructor equations, decompose, substitute and check
occurrence. The cited unification result covers this fragment. It gives
no general termination or completeness theorem for trait search, arbitrary
const execution or expanding specialization. Use explicit cycle diagnostics
and resource limits. Exhaustion is inconclusive. The 57 probes do not prove
these properties. Before any language decision, measure old and proposed
bindings on the repository corpus and separate compile failures, newly
accepted programs and changed successful programs.

## Research trail

Each reference supports a specific design choice. None specifies Silver.

| Primary source and locator | What I used | Where Silver differs |
| --- | --- | --- |
| Dunfield and Krishnaswami, [Bidirectional Typing, introduction](https://arxiv.org/pdf/1908.05839#page=1) | Separate synthesis from checking against an expectation. | That split alone says nothing about which overload wins. |
| Martelli and Montanari, [An Efficient Unification Algorithm, §2, Algorithm 1 and Theorems 2.2–2.3](https://www.cs.tufts.edu/~nr/cs257/archive/alberto-martelli/efficient-unification.pdf#page=4) | Decomposition and variable elimination with an occurs check for finite terms. | Only flexible variables can be assigned. Computed indices and projections require separate goals. |
| [Java Language Specification 21, §§18.5.1–18.5.2](https://docs.oracle.com/javase/specs/jls/se21/html/jls-18.html#jls-18.5.1) and [§18.2.1](https://docs.oracle.com/javase/specs/jls/se21/html/jls-18.html#jls-18.2.1) | Separate applicability from result completion and delay nested invocation constraints. | Silver uses its own conversion costs and nominal identities. |
| [Go specification, Type inference](https://go.dev/ref/spec#Type_inference) | Distinguish enclosing parameters from inference variables and collect typed arguments before untyped constants. | The proposed finite set of source types and Silver's literal widths are local choices. |
| [Kotlin specification, Local type inference](https://kotlinlang.org/spec/type-inference.html#local-type-inference) and [Rust by Example, Inference](https://doc.rust-lang.org/rust-by-example/types/inference.html) | Kotlin describes statement-local inference. Rust illustrates a later insertion fixing an earlier vector element type. | These are two real choices for `delayed`. Neither decides Silver's `decl.var`. |
| [WGSL §15.2, Uniformity](https://www.w3.org/TR/WGSL/#uniformity), especially §15.2.7 | Check control dependencies and calls around collective execution. | Silver's implicit phases and exclusive lane indices require additional memory checks. |

## After cross-review

[My reply](inference-review.md) revises which evidence fixes a slot, narrows
the selection and substitution claims, and adds static overload, lambda and
recursive counterexamples. The original proposal above is preserved so that
[Opus's objections](inference-opus.md#problems-in-codexs-proposal) can be
checked against it.
