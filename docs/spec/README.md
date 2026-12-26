# The Silver language specification

This directory says what Silver programs mean. When it and another document
disagree, this one is right. [SYNTAX.md](../../SYNTAX.md) is the guide: it
teaches the same language with longer examples.

| Chapter | Rules | Covers |
| --- | --- | --- |
| [Lexical structure](lexical.md) | `lex` | Files, comments, names, literals |
| [Types and conversions](types.md) | `type`, `conv` | Built-in types, layout, literals, casts |
| [Declarations](declarations.md) | `decl`, `generic`, `trait` | Modules, functions, structs, enums, traits, generics |
| [Expressions and statements](expressions.md) | `expr`, `call`, `match`, `stmt` | Precedence, evaluation order, overloads, control flow |
| [Ownership and borrowing](ownership.md) | `own`, `borrow`, `init` | Copies, moves, destruction, references |
| [Safety](safety.md) | `safe` | Traps, inferred unsafe code, undefined behaviour |
| [Threads](threads.md) | `thread` | Tasks, `shared`, `lock`, what may cross threads |
| [Compute kernels](kernels.md) | `kernel` | `#[kernel]`, SPMD grids, tensors, device rules, memory coherence |
| [Grammar](grammar.md) | | The syntax in one place |

These documents are part of the specification for their own subject:
[const generics](../const-generics.md) (its "Language rules" section),
[user macros](../macros.md) and
[packages](<../Silver Package Specification v0.1.md>). The standard library
is specified separately, in [stdlib contracts](../stdlib-contracts.md).

- [Changing Silver](changing-silver.md) is how a rule gets added, changed or removed.
- [Open questions](open-questions.md) lists the rules nobody has decided yet, and
  the places where the compiler does not follow the spec yet.

## How to read a rule

Each rule starts with a permanent ID, such as **`expr.order`**. Use the ID in
issues, pull requests, tests and diagnostics. An ID is never reused for a
different rule.

- "Is an error" means the compiler must reject the program and say why.
- "Traps" means the program stops with a failure status before it does anything else.
- "Undefined" means the program has no meaning. It is only possible through an
  operation that [Safety](safety.md) lists.
- "Unspecified" means the result is a valid one, but the program must not rely on which.

If the compiler accepts something that no rule describes, that is not a promise.
Report it, so that it becomes a rule or an error.

## Examples are checked

The code blocks are compiled, and most of them run, by
`python3 scripts/check_spec.py`. The word after `silver` on a block says what
must happen. A `Tests:` line names more cases in
[tests/safety](../../tests/safety/README.md).
