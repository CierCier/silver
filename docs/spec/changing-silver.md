# Changing Silver

How a language rule gets added, changed or removed. The standard library's API
follows the same steps when a change breaks callers.

## The constraints

- **`C1`** The maintainer decides language rules. A pull request writes down a
  decision and does not make one.
- **`C2`** A program never changes meaning without a diagnostic. If old code still
  compiles and would do something else, one release must reject the old form
  before the new meaning ships.
- **`C3`** New syntax does not take names away. Use a contextual word, or an operator
  that was an error until now.
- **`C4`** When a form is removed, the compiler still recognizes it and names the
  replacement: ``supertraits are written `trait X = A + B`, not `trait X: A` ``.
- **`C5`** The compiler never ignores or guesses. Code that it does not understand is
  an error.
- **`C6`** The spec, the compiler, the tests, `std` and the examples change together.
  `main` never holds a rule that only one of them follows.

## The steps

1. **Sort the change.** The kind decides what it needs.

   | Kind | Example | Needs |
   | --- | --- | --- |
   | Clarification | The spec is vague and the compiler is right | Pull request |
   | Bug fix | A rule is clear and the compiler breaks it | Pull request. If it rejects working code, a release note as well |
   | Addition | New syntax, or an error becomes valid | Decision, then pull request |
   | Breaking change | Valid code becomes an error or means something else | Decision, migration, release note |

2. **Ask for a decision.** Open an issue, or ask the maintainer, with:
   - the problem, as real code that is bad today
   - the proposed rule, and an example that must work and one that must fail
   - what breaks, counted by trying it on `std`, `tests` and `examples`
   - the alternatives, including doing nothing, and what one or two other
     languages do

   Until it is decided it can sit in [Open questions](open-questions.md). The rule's text
   must not claim it.

3. **Make one pull request** that has:
   - the rule, in the right chapter, under its ID
   - a checked example in the spec, and a case in `tests/safety/` for each way
     that code can be rejected
   - the compiler change
   - `std`, tests, examples, [SYNTAX.md](../../SYNTAX.md) and the editor grammar
     brought up to date
   - the IDs of the rules it adds, changes or removes, in the description

4. **Check it** with `python3 scripts/check_spec.py`, besides the usual suites.

5. **Release it.** The release notes list each breaking change by rule ID, with the
   code before and after.

## Writing a rule

- One rule says one thing. If it needs "and also", split it.
- Say what the program does, not how the compiler does it.
- Give a changed rule the same ID. Give a different rule a new one.
- If the compiler is behind, write the rule and add a deviation to
  [Open questions](open-questions.md). Do not write the bug into the rule.

## Versions

**Before 1.0**, which is now: a minor release (0.4) can break code by the steps above. A
patch release (0.4.1) only fixes bugs.

**At 1.0**: this is a proposal, and `Q10` in [Open questions](open-questions.md).

- Code that compiles keeps compiling, except where it relied on a compiler bug
  or on a hole in memory safety.
- `silver.toml` names the language version of each package. A package that says
  nothing new gets the old rules, and packages with different versions link together.
- A breaking change applies only from a new language version on, and comes with an
  automatic rewrite where one is possible.

## What this takes from other languages

| Language | What it does | What Silver takes |
| --- | --- | --- |
| Rust | The Reference [names each rule](https://rust-lang.github.io/reference/dev-guide/rules/index.html), and compiler tests [point at the names](https://rust-lang.github.io/reference/dev-guide/rules/test-annotations.html). A feature is not stable [without its Reference text](https://rustc-dev-guide.rust-lang.org/stabilization-guide.html). | Rule IDs, checked examples, `C6` |
| Rust | [Editions](https://doc.rust-lang.org/edition-guide/editions/index.html) are opt-in for each crate, and crates of different editions work together. | The model for 1.0 |
| Go | A change must [matter to many, disturb few, and be well understood](https://go.dev/blog/go2-here-we-come). | What a proposal must show |
| Go | The [`go` line](https://go.googlesource.com/proposal/+/HEAD/design/57001-gotoolchain.md) of a module selects its language version. That is how the loop variable could change meaning. | `C2`, the model for 1.0 |
| Swift | A proposal needs [a working prototype](https://github.com/Apple/Swift-evolution/blob/master/process.md) before review. | Counting what breaks by trying it |
| Zig | Before 1.0 it breaks code freely, and the [release notes](https://ziglang.org/download/0.16.0/release-notes.html) show old and new code for most changes. | The rules before 1.0 |
| Python | Removal takes [a warning for at least two years](https://peps.python.org/pep-0387/). | Not taken before 1.0, when there are few users to protect. `C4` does that job. |
