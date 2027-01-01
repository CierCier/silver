# Silver compiler reference

This reference describes the Silver compiler, the Rust crate in
`bootstrap/stage0/agc`, and the ownership and runtime contracts it keeps. Read
[AGENTS.md](../AGENTS.md) for working rules and [SYNTAX.md](../SYNTAX.md) for
current syntax. Verify implementation details against source and tests when
changing a pass.

"Stage0" in paths, issues and older notes is this compiler. The
[language server](language-server.md) is built on it. A second compiler written
in Silver (stage1) and a language server written in Silver are archived in
[silver-stage1](https://github.com/CierCier/silver-stage1) and
[silver-aglsp](https://github.com/CierCier/silver-aglsp).

---

## 1. Project Overview

Silver is a statically typed, LLVM-backed systems programming language exploring a design space between raw C-level control and modern ergonomics.

### Core Architecture Goals
- **Ownership**: Use `move expr` for explicit ownership transfers. A bare value is copied, or is an error if its type cannot copy; [the spec](spec/ownership.md) lists the few places that move without the word. Prefer borrow receivers for caller-owned state and raw pointers for FFI or manual memory access.
- **Deterministic Resource Management (RAII)**: Scoped cleanup through the `Drop` trait and compiler-generated drop flags, allowing deterministic object destruction on block exit.
- **Zero-Cost Abstractions**: Generics monomorphize at compile-time to concrete struct/enum layout configurations and mangled function symbols.
- **Packaged Module Resolution**: Packages can be imported as source files (which are inlined) or loaded as binary metadata modules (`.agm` artifacts).

### Safety rules

A safety or soundness rule goes into `bootstrap/stage0/agc/src/semantic/` with a
case in `tests/safety/`.

`agc check --target <triple>` applies the target's `cfg` keys (`os.wasi`,
`arch.wasm32`, ...) and runs the full checker without code generation.

---

## 2. Repository Structure

```
silver/
├── bootstrap/                   # Cargo workspace members
│   ├── aglsp/                   # Language server, built on the compiler crate
│   ├── stage0/
│   │   ├── agc/                 # The Silver compiler source code (Rust crate)
│   │   │   ├── src/
│   │   │   │   ├── main.rs          # Entry point; the driver is in driver/
│   │   │   │   ├── lib.rs           # Exported compiler modules
│   │   │   │   ├── lexer.rs         # Token definition, lexical scanner, and spans
│   │   │   │   ├── source_map.rs    # The unit's source files and generated ids
│   │   │   │   ├── target.rs        # TargetSpec: what a target triple means
│   │   │   │   ├── parser/          # Syntactic analysis and import resolution
│   │   │   │   ├── semantic/        # Semantic analysis, type checking, and monomorphization
│   │   │   │   │   ├── place.rs          # Place {local, projections} — structural location
│   │   │   │   │   ├── move_path.rs      # InitState: initialized, uninitialized or partial
│   │   │   │   │   ├── type_properties.rs # TypeProperties {is_copy, needs_drop}
│   │   │   │   │   ├── init_plan.rs      # Typed owner layouts and resolved places
│   │   │   │   │   ├── move_check.rs / borrow_check/ # Place-based analyses
│   │   │   │   ├── symbol_table.rs  # Small ids for symbol names
│   │   │   │   ├── diagnostics/     # Centralized message catalog and error visualizer
│   │   │   │   └── profiler.rs      # Phase timing instrumenter
│   │   │   └── Cargo.toml
│   │   ├── agsm/                # Source maps/module artifact generator
│   │   └── ffi-rust/            # Optional Rust implementation behind Silver's versioned C ABI
├── target/                      # Default Rust build output (cargo)
├── std/                         # Silver standard library sources
│   ├── mem/                     # Allocator, smart pointers (Box, Rc, Vec, Arena)
│   ├── rt/                      # Backtraces, 128-bit builtins, thread table, sanitizer reports
│   └── ops.ag                   # Core arithmetic and index operator overloading traits
├── examples/                    # Silver example applications (.ag files)
├── tests/                       # Standard-library behavior suite
└── scripts/                     # Packaging and release scripts
```
---

## 3. Build & Test

### Development Commands

1. **Build the Compiler**:
   ```bash
   cargo build -p agc
   ```
2. **Run the Stdlib Suite**:
   ```bash
   python3 tests/run_tests.py --no-tui --jobs 4
   ```
3. **Compile a Silver file**:
   ```bash
   cargo run -p agc -- path/to/file.ag -o out
   ```
4. **Fast Frontend-Only Typecheck (`agc check`)**:
   ```bash
   cargo run -p agc -- check path/to/file.ag
   ```
5. **Compile and Run (`agc run`)**:
   ```bash
   cargo run -p agc -- run path/to/file.ag [args...]
   ```
6. **Run a single test file**:
   ```bash
   cargo run -p agc -- test path/to/test_file.ag
   ```
7. **Create a package**:
   ```bash
   cargo run -p agc -- init myapp
   ```

Default output names: executables land in `./a.out` (package builds in
`./<target name>`), `-c`/`-S`/`--emit-llvm` in `./<stem>.<ext>`; `-o -` is
accepted for text emissions and streams them to stdout.

---

Imports resolve through a sysroot cascade: `--sysroot DIR`, then
`SILVER_SYSROOT`, then the sysroot set when the compiler was built
(`SILVER_BUILD_SYSROOT`), then the executable-relative prefix (`<prefix>/bin/agc`
→ `<prefix>`), then `$XDG_DATA_HOME/silver` or `~/.local/share/silver`, then
`/usr/local/share/silver` and `/usr/share/silver`. Each root contributes its
`include/silver`, `include`, `lib/silver` and `lib` directories when present.

## 4. Compiler Pipeline

```mermaid
flowchart TD
    Source[Source File .ag] --> Lex[Lexer: Tokenization & Spans]
    Lex --> Parse[Parser: Tokens to AST]
    Parse --> Import[Import Lowering: Inlines Files / Ingests .agm Metadata]
    Import --> Semantic[Semantic Analyzer: Symbol & Scope Validation]
    Semantic --> TypeCheck[Type Checker: Resolves Aliases, Overloads, and Computes Layouts]
    TypeCheck --> Ownership[Ownership: Place / MoveCheck / BorrowCheck / InitPlan]
    Ownership --> Monomorph[Monomorphization: Resolves Generics to Fixpoint]
    Monomorph --> Codegen[Codegen: System V ABI Struct Passing & LLVM IR Generation]
    Codegen --> Link[Linker: System CC / ld.lld Orchestration]
```

### Detailed Compiler Stages

#### 1. Lexer (`lexer.rs`)
- Scans raw text into a flat vector of `LexToken` containing the enum token type, exact character spans, and lexed text.
- Supports multi-character tokens, escape sequences, and keyword mapping.
- A span names its file by an id in the unit's `SourceMap` (`source_map.rs`), which `frontend::analyze` creates and `Frontend::sources` keeps. Every pass that reads a file's path or text, or asks whether generated code belongs to a file, takes the map as an argument; diagnostics render against it. The map's `ExpansionTable` numbers macro expansions, synthetic kernel spans and `@dbg` bindings, and the parser numbers tuple-pattern bindings per file, so analyzing a unit twice in one process gives the same program. The map can move to another thread with the unit's results.

#### 2. Parser (`parser/`)
- A hand-written recursive-descent parser over one token cursor (`cursor.rs`), with precedence climbing for binary operators.
- `items.rs`, `statements.rs`, `expressions.rs`, `patterns.rs` and `types.rs` each hold that part of the grammar. `cursor.rs` documents how ambiguities are resolved.
- `recover.rs` keeps what can be read from a file being edited, for the language server.

#### 3. Import Lowering (`parser/import_hook.rs`)
- Resolves module import directives (`import std.io;`) recursively:
  - **Source File Imports**: The target `.ag` file is parsed, its imports recursively lowered, and its AST items are **fully inlined** into the importing program's item list.
  - **Precompiled modules** use the [AGM format](agm-format.md). A module's macro definitions are stored as source with its generic templates, added to the importing program before macro expansion, and expanded in that module's templates when the templates are parsed.
- Configuration (`cfg::configure_file`) runs once for each file, right after the file is parsed and before its imports are found: the unit's own file in `frontend.rs`, each imported file in import lowering, each template of a precompiled module when the import parses it, and each file the build graph reads to find dependencies. It expands top-level `if (@cfg(...))` blocks and folds `@cfg` with `@assert`, `@dbg`, `@file`, `@line` and `@column`, also in the arguments of user macros. No later pass evaluates a cfg; in a debug build `cfg::assert_configured` checks after macro expansion that none is left. Import lowering therefore sees an `@assert` as the `__silver_assert_failed` call it became, and imports `std.mem.memory` for it only when the build kept the check.

After imports and macro expansion, [const generic resolution](../bootstrap/stage0/agc/src/semantic/const_generics/mod.rs)
binds each dependent declaration to a concrete set of types and values.
It normalizes fixed arrays to `Type::Array` and queues concrete declarations
for ordinary symbol registration, type checking, bound validation and
ownership analysis. The existing monomorphizer handles type-only templates.

#### 4. Semantic Analyzer (`semantic/analyzer.rs`)
- Registers top-level functions, structs, enums, globals, aliases and traits, and tracks the local names each block binds.
- Performs static checks (checking for duplicate symbols and validating declaration formats).

#### 5. Type Checker (`semantic/typeck.rs`)
- Calculates struct memory layouts (System V / C structure alignment). LLVM has no
  alignment on a struct type, so code generation ends a struct with `#[align(n)]`
  with a field of no size and alignment `n` (`set_struct_layout`). A pass that walks
  the fields of an LLVM struct can meet it.
- Enforces trait bounds and matches type signatures.
- Maps arithmetic/logical expressions to overloaded methods (traits like `Add`, `Eq`, `IndexedAccess` in `std.ops`) by searching for double-underscored matching functions (e.g., `__add`, `__index_get`).
- Generates type error reports and compiles `MonomorphRequest` generics requests.

After type checking, [constant evaluation](../bootstrap/stage0/agc/src/semantic/const_generics/comptime.rs)
replaces `comptime` expressions with their values. It shares the const argument
evaluator, but only tracks immutable locals with known initializers. Layout
queries that depend on a type parameter wait for its concrete type.

#### 6. Ownership (`place.rs` / `move_path.rs` / `type_properties.rs` / `move_check.rs` / `borrow_check/` / `init_plan.rs`)
- `Place {local, projections}` with `is_prefix_of` / `overlaps` (Index `v[i]` vs `v[j]` conservative, `v` overlaps `v[i]`).
- `TypeProperties {is_copy, needs_drop}`: primitives/ptr/all-Copy struct = Copy, `String`/`Vec`/`HashMap`/`HashSet`/`Deque` = Move. A type with its own `Drop` impl is a drop owner, so it moves even when every field is Copy.
- `move_check.rs` walks statements in order. Loops repeat until the state is stable (at most 8 passes) and join their `break` states into the exit and their `continue` states before the step. `return`, `break`, and `continue` check the defers of the scopes they leave. A `let`, an assignment, or an initializer element that reads a tracked place moves it and records an owner transfer; codegen clears the source's drop state only at recorded transfers. A borrowed call argument is checked again after the other arguments, so `f(&t, move t)` is rejected. Moving an owned element out of a heap container by index is rejected, also as a by-value argument or a returned value. A conditional transfers each arm on its own path and joins the results. Statements after a terminating statement are not checked. A `match` arm declares its `move` bindings in a scope of its own, and a guarded refutable arm joins the guard-miss state into the next arm. A condition yields one state for each outcome, so `a && b` keeps what `b` assigned only where the condition held. A local whose type copies has a state only if it is declared without a value. A `&mut` parameter or local, and the `self` of a `*self` method, has a state for the value it refers to, which must be full at each exit from its scope. A computed index in a moved place keeps the name of its variable until that variable is written, shadowed or leaves its scope; only an assignment through the same name fills the element again, and `UnstableIndexes` finds the variables whose writes the walk cannot see.
- `InitState` is tracked per field: moving `x.a` leaves `x.b` usable, and `x.a = make()` makes `x` whole again.
- `Borrow {place, kind}` via `places_overlap`.
- `borrow_check/` gives each value the places it may view, and follows views held by what a view points at. It checks lambda bodies first: what a body stores in its captures (`Kept`) is applied where the lambda is made, called or passed on. `flows.rs` summarizes, for each function, which places reached from its arguments may hold a view from another one afterwards, and what its result can view through each parameter (`Through`): only what a view that the parameter holds points at, or what the parameter refers to or owns. A call applies the summary of its callee. A cached module publishes its own (`view_summaries`). A callee without a summary, such as a function pointer, a trait bound's method or a C function, is taken to store any argument's views wherever its parameters allow, and to return them. A raw pointer to plain data gives it none.
- `init_plan.rs` carries typed owner layouts and resolved places from move
  analysis to LLVM. Concrete generic instances complete their plans through the
  same semantic layout resolver.
- Drop emission is in `codegen/llvm_ir/scope.rs`. Runtime drop flags guard
  cleanup at scope exit; `codegen/llvm_ir/owner_state.rs` consumes the owner
  layouts from `init_plan.rs`.

#### 7. Monomorphization (`semantic/monomorph.rs`)
- Runs a fixpoint generation loop:
  - Discovers template types (structs, enums, impls, functions) matching type signatures in `MonomorphRequest`.
  - Replaces type variables with concrete types and mangles the new struct/method names.
  - Instantiates nested generic calls inside monomorphized code to fixpoint.
- The checker binds every type parameter of a call, or reports the call. `Rewrites::write_type_arguments` then writes the arguments of a function call into the tree, as in `f<T, i32>(x)`. They are in the terms of the calling body, so substitution gives each instance of that body its own, and no later pass infers them. A method call cannot be written with type arguments, so the checker records them beside it: `Expression::methods` names the declaration that each called method comes from and the arguments for its own and its impl's type parameters. That covers the methods that a `for` loop, an index, a slice or an operator calls. A method of a type parameter is recorded as such, and `TypeChecker::method_of_instance` finds the declaration when an instance gives the parameter its type: a method of the trait that the bound names. A generic body is checked with the result of an operator on a `T` as a `T`, so an instance whose operator gives another type is reported at the call that led to it (`check_instance_operator`). The symbol of an instance includes its declaration (`method_instance_attr`), since `f(&self, T)` and `f(&self, i64)` have one signature where `T` is `i64`.
- `spell_out_defaults` runs before checking, so a type with a defaulted argument is the same type in signatures, recorded types and instances.
- `Lineage` records which instance asked for each new one, and gives up on a chain whose types grow for `MAX_GROWTH_LEVELS`, or that reaches too large a type or too many instances first. It covers functions, methods, the types that fields need, and the instances that codegen makes itself, such as destructors. `check_instance_calls` compares every call of a generic function's or method's instance, also one whose body is in a module's object, with the callee type the checker recorded, and reports a generic call that got no instance.

#### 8. Codegen (`codegen/llvm_ir/`)
- Leverages the `inkwell` LLVM bindings wrapper.
- Every pass asks a `TargetSpec` (`target.rs`) about the target: its architecture, OS, object format, C ABI, pointer size and primitive layouts. No pass reads the triple text. Building one starts no LLVM backend, so `agc check` and the language server see the target that codegen sees. A build without `--target` uses the host's spec, which keeps the host's `arch.*`, `os.*` and `cpu.*` cfg keys.
- Interfaces with target machine layouts via `codegen/abi.rs`, classifying struct layouts <= 8 bytes, <= 16 bytes, and > 16 bytes according to System V AMD64 ABI specifications. `AbiHandler::argument_slots` counts registers across the signature: a struct that does not fit in the ones left goes on the stack whole.
- Translates syntax constructs (variables, scopes, defer blocks, drop flags, and inline `asm`) into native LLVM IR code.
- Codegen emits a large executable root module (ELF targets) as four objects in parallel (`codegen/llvm_ir/partition.rs`). The split comes after the whole-module IR passes, so inlining is unaffected. Each worker reloads the module's bitcode into its own LLVM context and keeps only its functions. Locals that partitions share become hidden `*.silver_part` symbols. The partition count depends only on the module's size, so the objects are identical for any thread count. The root-object cache stores all of them as one `.objs` entry. `-c`, `-S`, module, and unit builds stay one object.
- Keeps struct and array values in memory (`aggregate.rs`), as clang does. A value is the `load` of its place: storing it copies the place with `memcpy`, and reading a field loads through a GEP, as long as nothing has written memory since the load. Structs of one or two scalar fields stay SSA values and are loaded and stored field by field. The -O2 pipeline runs `sroa` to promote these GEP- and `memcpy`-accessed locals to registers.
- Never passes or returns a struct or array as a first-class LLVM value between Silver functions, because LLVM's -O0 instruction selector (FastISel) cannot lower one. `function_abi.rs` (`PassMode`) defines the internal ABI. A struct of one to four scalar fields passes as those fields, so it travels in registers. Any other aggregate passes as a pointer to a caller-owned copy, and the callee copies it into its own frame slot, where debug info and backtraces read it. A one-field struct returns as its field; any other aggregate result returns through a hidden first pointer argument. `extern "C"` and other foreign linkages keep the platform ABI.

#### 9. Linker (`link.rs`)
- Compiles generated LLVM IR into temporary object files.
- The driver (`driver/`) compiles each input with the steps in `unit.rs` that the build graph's dependency modules also take: the unit's libraries, tree shaking, the codegen input, and `unit::emit_module`, which publishes a module and writes its object. Driver functions return a `DriverError` instead of ending the process; only `main.rs` exits, with the status `driver::run` returns.
- The driver describes each link with a `LinkRequest`: target, output, sysroot, `-L` directories, static or dynamic, debug info, sanitizers, module libraries and native libraries.
- Invokes target toolchains (system `cc` or `ld.lld`) to perform symbol resolution, linking in required library dependencies and producing executables or shared libraries.

#### 10. Build cache (`cache_store.rs`, `build_manifest.rs`, `build_record.rs`, `vfs.rs`)
- The compiler caches module and root objects by content. Every key includes the compiler identity: crate version, git SHA, internal ABI revision, and the size and modification time of the `agc` executable. A rebuilt compiler therefore reuses no object from another build. An `obj` root is cached as one `.o` file. An `exe` root is cached as one `.objs` set holding every partition, and the driver reads it back through the same path whether the root comes from a per-root cache hit or a reused manifest.
- An `exe` or `obj` build with the cache enabled also stores a whole-build manifest. The manifest is keyed by the compiler identity, the build options, the working directory and the import search directories. It lists every file the frontend read (with a SHA-256 digest), every path that import resolution probed (including paths that did not exist), the root object keys, the link inputs and the warnings the build printed. If every recorded fact still holds, the next build prints the same warnings and links the cached objects without running the frontend.
- The settings that decide what a unit compiles to (target, whether it is the native host, optimization level, debug info, leak checks, sanitizers, cfg flags, emit kind, tree shaking, test harness) are one `CacheFingerprint`, which `ModuleLoader::build` carries. Object keys and the manifest key both hash it with `CacheFingerprint::add_to`. The manifest key adds the plan's own fields in `CompilePlan::add_root_fields`, which names every field of the plan and of `Cli`, so a new option does not compile until it is hashed or marked as not changing the output. Each list goes in with its name and length (`add_list`, `add_paths`), and paths as the bytes the OS stores.
- `--verbose`, `--show-graph`, `--no-cache` and other emit kinds always run the full build. A build that runs `agsm` for a `.submodule.toml` stores no manifest.
- Frontend code that reads a source or module file, or makes a decision from whether a path exists, goes through the unit's `Vfs` (`loader.vfs`, in `vfs.rs`): `read`, `read_to_string`, `is_file`, `is_dir` and `exists`. `DiskFs` reads the disk. A build that may store a manifest reads through a `RecordingFs`, which records each fact, and prints its warnings through `RecordingFs::emit_diagnostic`. The language server reads through an `OverlayFs`, which puts the editor's unsaved text over the disk. A direct `std::fs` call or `eprintln!` in the frontend is a dependency or an output that a reused build cannot see, and a file that the editor's text cannot replace. Import lowering returns its warnings as diagnostics instead of printing them.
---

## 5. Coding Style & Conventions

- **Compiler Implementation (Rust)**:
  - Avoid duplicate semantic checks; separate parsing/lowering and typecheck/codegen.
  - Keep pipeline passes strictly isolated. No code generation or type resolution should occur during parsing.
  - Maintain absolute correctness in target data layouts. Do not guess structure alignments.
- **Silver Language Idioms**:
  - Struct constructors are standard static methods returning a moved instance:
    ```silver
    Rc<T> new(T val) {
        // ...
        return move rc;
    }
    ```
  - Instance methods take the receiver as the first argument. Borrow receivers are preferred for caller-owned state; raw pointers remain available at FFI and manual memory boundaries:
    ```silver
    T* get(&Rc<T> self) {
        return self.ptr;
    }
    ```

---

## 6. Memory & Ownership Conventions

The compiler tracks initialization of local owned places and uses that state
for overwrite and scope-exit cleanup.

### Critical Invariants

1. **Automatic Field Cleanups**:
   - The compiler automatically drops struct fields after the struct's own `drop` method returns.
   - Struct `drop` methods do NOT need to explicitly call `drop()` on fields — the compiler handles this.
   - Consuming an owned field beneath a value with its own `Drop` is rejected,
     including nested fields. Whole-value moves and Copy field reads are allowed.
   - The `drop` method is for cleaning up non-field resources (e.g., freeing pointers, closing fds).
     ```silver
     impl Drop for HasInner {
         void drop(*self) {
             outer_drop_count = outer_drop_count + 1;
         }
     }
     ```
2. **Pointer/Reference Exemption**:
   - The compiler only tracks ownership and emits destructors for value-type variables.
   - Pointers (`T*`) and reference types are assumed to be non-owning views and are never automatically dropped.
3. **Explicit Move Semantics (`move`)**:
   - Marking a variable transfer with `move x` invalidates the local resource inside the caller's stack frame.
   - Each tracked local has one tree of initialization nodes. Nodes hold parent
     and child links and a state byte: `Uninit = 0`, `Partial = 1`, `Init = 2`.
     LLVM's target layout determines storage alignment and field addresses.
   - A move marks the source subtree uninitialized and recomputes ancestor
     states. Direct assignment initializes the target subtree after the store.
4. **Deferred Cleanup Stack (`defers`)**:
   - Scope exit drops are placed on a deferred stack.
   - Cleanup skips `Uninit`. A full value runs its own destructor and then its
     field cascade. A partial value skips its own destructor and cleans only
     initialized descendants in declaration order.
5. **Return and Exit Handling**:
   - When executing `return expr;`, the compiler evaluates the expression value first, saves it in a temporary register, runs all pending `defers` up to the function scope level, and then issues the final return instruction. This avoids use-after-free conditions.
   - By-value owned parameters begin initialized. Uninitialized local declarations
     begin empty; declaration execution resets their state on each loop entry.
6. **Inline Owner State**: plans include every required inline child, including
   scalar and Copy fields. A struct's own destructor cannot run until all those
   fields are initialized. Copy-only locals need no runtime
   cleanup tree. Direct local overwrite cleans the target subtree before the
   replacement store. Codegen lowers internal references to data and
   projected-node pointers. Borrowed overwrite, initialization and moves update
   the original nodes and summarize their ancestors. Reborrows and stored,
   returned or indirectly passed references preserve that capability. Raw stores
   retain their explicit pointee-management contract; heap containers retain
   their mutation and initialized-length contracts.
   C references remain thin. Entry-point adapters wrap incoming references with
   an initialized foreign capability and unwrap outgoing references. Foreign
   capabilities permit initialized replacement but trap an ownership move.
   Exporting a tracked reference to C also checks its whole-node initialized
   state, since the thin ABI cannot represent a partial value. Raw-pointer
   parameters keep their separate explicit initialization contract.
   Reference-bearing function signatures use internal/foreign entry-point pairs
   inside Silver, with thin callback pointers at the C boundary. Cache identities
   include the internal ABI revision. C variadic arguments also unwrap reference and callback carriers
   before applying the platform's ordinary argument promotions.
7. **Enum Payload Ownership**: constructing a variant with an owned payload requires `move` (`Res.Ok(move i)` — a bare `Res.Ok(i)` is a compile error). Enums WITHOUT a Drop impl of their own get a tag-aware payload cascade: the active variant's Drop-typed payload is dropped at scope exit (so a never-unwrapped `Result<Owned, E>` does not leak). Extract owned payloads with a `move` binding — `match r { Ok(move v) : v, ... }` — which transfers ownership and zeroes the enum's slot (freeing via a plain binding copy now double-frees, since the cascade still runs). Enums WITH a Drop impl manage their payloads in the drop body and get no cascade.
8. **Place & Overlap**: `Place {local, projections=[Field/Index/Deref]}` with `is_prefix_of` (x is prefix of x.a) and `overlaps` (x overlaps x.a, x.a vs x.b disjoint, `v` overlaps `v[i]`, `v[i]` vs `v[j]` conservative). Borrow/move/init/drop all share this.
9. **Copy vs Move**: `TypeProperties {is_copy, needs_drop}` distinguishes reads
   that preserve a source from transfers that invalidate it. Copy classification
   does not remove scalar children from an owned parent's initialization plan.

### Lambda lowering

Arrow lambdas use `(parameters) => expression` or `(parameters) => { statements }`
with the capture rules in [SYNTAX.md](../SYNTAX.md#lambdas).
The compiler checks lambda bodies with a separate return context and lowers them
after type checking in `semantic/typeck/lambda.rs`.
A local declared as `i64 add(i64) = <lambda>;` has a function type whose span holds the
name. `declared_lambda` replaces it with the lambda's own type if the lambda captures.

It keys lambda replacements and capture bindings by span. Macro expansion
copies body spans, so it also tags copied nodes with `Span::expansion`: one id per
expansion of the macro body, and a fresh id for each substituted argument copy,
preserving any distinct ids already inside the argument.

Lowering generates private functions and ordinary capture structs, with a field for
each entry of the capture list. The checker notes what the body does with each capture
(`Access`) and compares that with the list (`check_captures`). It also decides whether
a call borrows the environment, borrows it mutably, or takes it. A local that is used
and not listed is reported at the end of the function, when it is known whether the
local is used again. `move_check.rs` treats a local captured with `move` as empty, also
if its type copies (`CapturedMoves`).
The regular ownership, layout, and cleanup passes handle the generated items;
capture structs need no custom destructor. Borrowed environments must not escape
their sources, and aliases retain the underlying capture loans.

`examples/lambdas.ag` demonstrates the supported forms. The existing collection
drop-glue fixture checks owned Vec captures and transfers, and the HTTP server
fixture exercises the local routing predicates in `std.net.http`. Standard
callbacks (`Iterator`, `Optional`, `Result`, `Vec.sort_by_key`) take callable
bounds so capturing lambdas work through generic callable APIs; lambdas inside
generic functions or impls remain unsupported.

### Trait defaults and associated types

Before checking, each `impl Trait for X` receives a copy of every trait default
method it does not define, so defaults check and build like impl methods
([`trait_defaults.rs`](../bootstrap/stage0/agc/src/semantic/trait_defaults.rs)).
The copy replaces the trait's type parameters with the impl's arguments, spells
`Self` as the impl's type, and spells each associated type as the impl's
definition (`Item` becomes `U` under `type Item = U;`). A default whose `where`
clause bounds one of those names goes only to impls that satisfy it. The pass
runs right after cfg folding. The trait can come from an imported module's
interface, and an interface lists the defaults that its own impls took, so an
importer gives them the same ones (see [the AGM format](agm-format.md#templates)).
Each copy gets expansion ids of its own (`Span::expansion`), because the checker
can decide differently about one place in each impl. An impl over const parameters gets its
defaults later, once const generic resolution has specialized it.

A bound that fixes an associated type (`Other{Iterator<Item = T>}`) also infers
a method type parameter the arguments leave open: once `Other` is known, `T` is
the `Item` that `Other`'s impl defines (`infer_assoc_bindings` in
[`typeck.rs`](../bootstrap/stage0/agc/src/semantic/typeck.rs)).

### Bounds and temporaries

Each call checks the bounds of a method's inherent impl. The built-in bound
`Copy` is satisfied by the `TypeProperties` Copy rule and has no impl; it is
judged only where the receiver is concrete. The compiler also checks a `Copy`
bound on a trait's type parameter in `impl Trait<X> for Y`.

A temporary that owns a resource, such as a method receiver built by a call,
stays an unnamed local that drops when its block exits. Each arm of `?:` is
lowered as a block and drops its temporaries at the end of the arm. `&` applied
to a temporary, as in `peek(&mk(6))`, is rejected.

## 7. Diagnostics

Compiler diagnostic messages are rendered using the `diagnostics::render` utility.
- **Centralized message catalog**: every user-facing diagnostic string lives in `bootstrap/stage0/agc/src/diagnostics/messages.rs` as a named function (`msg::unknown_identifier`, `msg::type_mismatch`, `msg::use_of_moved_value`, ...). Passes import `crate::diagnostics::messages as msg` and call catalog functions instead of inlining literals — editing/translating messages is a single-file change.
- Formatting reports: `error: file:line:col: message` or `warn: file:line:col: message` followed by the source line text and carets (`^`) pointing precisely to the span (with automatic tab expansion for character alignment).
- Severity levels are defined by the `Severity` enum (`Error`, `Warning`, or `Note`).
- **Multi-Span Move Diagnostics**: `move_check` records the original move site and reason, rendering a secondary `note: file:line:col: value explicitly moved here` under use-after-move errors.
- **Compiler Warning System & Linter**: Configured via `-Wall`, `-Werror` (treat warnings as errors), `-Wunused`, `-Wunreachable-code`, `-Wunsafe`, and `-Wno-*` flags. Detects unused variables/parameters (suppressed with `_` prefix) and unreachable statements following unconditional returns/breaks/continues.
- **Fuzzy Typo Suggestions ("Did you mean ...?")**: Levenshtein distance matching generates suggestion suffixes (`did you mean '...'?`) across unknown identifiers, struct fields, methods, types/enums, traits, and compiler-builtin macros.
- **In-Memory Formatting (`@format`)**: Builtin macro `@format("...", args...)` builds a formatted heap string into an owned `String` instance.

When tooling needs to act on a diagnostic, set `Diagnostic.code` in the pass that
discovered it. Keep the relevant names, suggestions and missing variants on
`DiagnosticCode`. The language server publishes `DiagnosticCode::id()` in the LSP
`code` field and uses compiler data to build edits. Changes to English wording
must leave those edits intact.

## 7.1 Debugging Support (DWARF by default)

DWARF is emitted by default for non-release builds (no `-O` / `-O0`) and
stripped for release builds (`-O1+`). `-g` forces it on, `-g0` (normalized
to `--g0` in `driver/cli.rs` — clap shorts are single characters) forces
it off; an explicit flag always wins.

Full DWARF (not just line tables):
- Basic types (ints, floats, bool, char, str), pointers, arrays, and struct types with member offsets; recursive structs are cycle-guarded (members referencing the type under construction fall back to `u8*`).
- `DILocalVariable` + `llvm.dbg.declare` records for parameters, let bindings, range/iterator for-loop bindings, and enum payload match bindings — gdb can `print` locals, inspect struct fields, and watch variables. Enum values themselves have no DWARF mapping (prints as raw bytes); pointers to enums show as `u8*`.
- Multi-file source maps: spans from inlined `std/`/imported files resolve against their own `DIFile`/`SourceMap` in `DebugContext.files`, so breakpoints inside std code hit at the right file/line.
- Generic instances emitted lazily mid-codegen (`Vec::drop`, `realloc<T>`, ...) are suppressed from debug output (LLVM 22's DbgRecord DIE construction crashes on their dangling scope chains); their enclosing function's debug state is saved/restored around the emission (`debug_nested` flag). Lexical blocks are tagged with their owning subprogram so they never leak into another function's scope chain.
- **LLVM 22 invariants (all three crash the backend if violated):** (1) a `DILexicalBlock` may never be parented to the compile unit — it materializes as a broken `scope: null` node and ISel's `LexicalScopes::scanFunction` segfaults, so `push_lexical_block` returns false (callers skip the matching pop) when `current_scope()` is the CU; (2) a `DILocation` must never be scoped to the CU (`DwarfDebug::finishEntityDefinitions` dies in `DIE::getUnitDie`), so `set_debug_location` is a no-op while `debug_nested`; (3) nested lazy emissions must save/restore both `debug_nested` and `current_subprogram` — an inner instantiation otherwise leaves the outer function with a None subprogram and its remaining variables get invalid CU-scoped debug info. The full integration suite compiles with DWARF on by default, and `opt -passes=verify` on the emitted IR is clean.
- Every function carries the `"frame-pointer"="all"` attribute so the runtime backtrace walker can follow the rbp chain at any opt level.

## 7.2 Runtime Backtraces

The compiler emits a link-time-resolved symbol table for every function with a body:
- `@__silver_bt_entries` (linkonce_odr, pointer to a private `[N x {i64 addr, u8* name}]` array; `addr` is `ptrtoint(ptr @F to i64)` in a global initializer, resolved by the linker) and `@__silver_bt_count`.
- `linkonce_odr` dedups the table when .agm library objects are linked into a consumer — the application's own copy (first in link order) wins, so its addresses match the final binary.
- `std/rt/backtrace.ag` walks the rbp chain (inline asm reads rbp), resolves each return address to the entry with the largest `addr <= ret_addr`, and prints `#N  <name> (0x...)` to stderr. `abort()` (in `std/mem/memory.ag`) and `__silver_assert_failed` print the trace before dying.
- **Exact source lines and argument values** come from a compiler post-pass: after emitting the object, `bootstrap/stage0/agc/src/codegen/dwarf_bt.rs` parses the object's ELF + DWARF (`.symtab`, `.debug_line` v4/v5, `.debug_info`/`.debug_abbrev`/`.debug_str` — including relocations) and folds the results into alloc'd, link-time-resolved tables: `__silver_bt_lines` ({fn start, offset, line, file} per line transition) and `__silver_bt_args` ({fn start, count, args} where each arg = {name, rbp-relative fbreg, size}; the DWARF frame base is rbp, so the slot is `rbp + fbreg`). On ELF the tables are written into the `.data.silver_bt` section reserved in the (first) object (`codegen/bt_tables.rs`); other formats re-emit the module with the tables. Frames print the call-site line (`level3 at probe.ag:4` — the assert's line) and `args: x=42`. Without DWARF (`-O1+`, `-g0`) the tables are empty and the trace falls back to declaration lines, no args.

## 7.3 Leak-Check Allocation Origins

Under `--leak-check`, the debug allocator (`std/mem/alloc.ag`) captures the caller's return address by walking up the `%rbp` frame pointer chain past allocator internals (`__silver_leak_alloc`, `mem_alloc_impl`, `alloc<T>`).
When unreleased memory remains at process exit, `__silver_leak_check_report()` resolves the return address via `bt_resolve` and `bt_line_lookup`, reporting the exact allocation call site:
```
leak-check: leak ptr=0x... size=64 allocated at create_user (test.ag:15)
```

---

## 7.4 Code generation audits

After building the workspace, run both checks on a single compilation unit with

```sh
SILVER_LAYOUT_AUDIT=warn SILVER_LATE_AUDIT=count \
  target/debug/agc build tests/collection_drop_glue_test.ag --no-cache -o /tmp/silver-glue
```

- `SILVER_LAYOUT_AUDIT=warn` compares semantic sizes, alignments and field
  offsets with LLVM target data for concrete structs and enums. Differences
  include both byte values. An unknown layout is a finding. In particular, the
  checker currently registers a payload enum by its backing integer, which
  can also affect the layout of enclosing types.
- `SILVER_LATE_AUDIT=count` lists symbols instantiated during IR generation
  and totals for methods, free functions and generic destructors. Reusing a
  previously emitted function adds nothing. Use `warn` to flag a nonzero total.
- Either variable accepts `error` to fail the build on findings. Both are
  off by default. Audited builds bypass whole-build and root object reuse.
  Reports cover each unit that generates IR. Use `--no-cache` to include
  source dependencies in the same unit.

## 8. Testing Expectations

### Standard-library contracts

The test suite is limited to stdlib behavior and at most 124 runnable programs.
Extend a module's existing test to check values, failure paths, and resource
cleanup. The library and compiler builds exercise language features; dedicated
compiler unit and parity suites are retired.

Build the Cargo workspace, then run the stdlib and safety suites. Container ownership is
exercised by `tests/box_test.ag` and `tests/collection_drop_glue_test.ag`.
See [the test guide](../tests/README.md) for commands and platform skips.

---

## 9. Performance Guidelines

- **Arena Allocations**: Avoid heavy heap thrashing in time-sensitive code paths. Use stdline `std.mem.arena` or `bootstrap` caches where possible.
- **Timing and Profiling**: Executing `agc` with `--profile` triggers phase timing reports, detailing milliseconds spent in `read source`, `lex`, `parse`, `import lowering`, `semantic`, `type check`, `monomorph`, `codegen`, and `link`. Keep compile times lean and optimize pass loops.

---

## 10. Feature Implementation Checklist

When introducing a new syntax item or language capability, follow this checklist sequentially:

1. **Lexer (`lexer.rs`)**:
   - Define a token variant in `Token` enum.
   - Add scanner rules mapping keyword text or character sequences to the token.
2. **AST (`parser/ast.rs`)**:
   - Add the AST structural representation (struct or enum variant).
3. **Parser (`parser/`)**:
   - Parse the new form where its kind is read, such as `Parser::item` in `items.rs` or `block_statement` in `statements.rs`.
4. **Semantic Analyzer (`semantic/analyzer.rs`)**:
   - Add a matching `SymbolKind` if the new item binds a name, and record it in `collect_symbols`.
   - Implement validation functions to check scope constraints or duplicate definitions.
5. **Type Checker (`semantic/typeck.rs`)**:
   - Add type-checking rules. Register types, check signature compatibility, and compute layouts.
6. **Monomorphization (`semantic/monomorph.rs`)**:
   - Register the generic pattern if the feature supports generic parameters. Implement type mappings.
7. **Codegen (`codegen/llvm_ir/`)**:
   - Add code generation logic translating the AST nodes to LLVM instructions.
   - Setup debug info lines, stack allocations, drop flags, and defer stack scopes if needed.
8. **Tests**:
   - Exercise the feature through an appropriate stdlib API and extend its existing fixture.
   - Run the stdlib suite.
   - Add a `tests/safety/` case for each rule that rejects a program or traps.

---

## 11. Things Never To Do

- **DO NOT** mix compilation phases. Do not perform type checking or code generation directly inside the parser, and do not resolve imports during codegen.
- **DO NOT** manually drop owned struct fields in a custom destructor. The compiler cascades their drops after the destructor, and rejects a manual field drop unless every path assigns the field again. Raw-pointer pointees and other non-field resources still need explicit cleanup. See `tests/collection_drop_glue_test.ag` and `codegen/llvm_ir/scope.rs`.
- **DO NOT** guess platform layout dimensions. Always use target data classification interfaces provided by System V AMD64 ABI specifications in `codegen/abi.rs`.
- **DO NOT** modify the runtime (`std/rt/') in a way that breaks compatibility with existing test suite expectations. Always run 'python3 tests/run_tests.py' after changes.
