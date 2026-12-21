# Silver compiler reference

> **Layout note (bootstrap migration):** the Rust toolchain lives under
> `bootstrap/`; the Silver self-host workspace is split into the `bin/agc`
> driver and the reusable `libs/agc` frontend library. All `cargo` commands
> still run from the repo root; `cargo build -p agc` builds the stage0
> bootstrap from `bootstrap/stage0/agc`.

This reference describes the Rust stage0 pipeline and the ownership and runtime contracts the Silver stage1 compiler must preserve. Read [AGENTS.md](../AGENTS.md) for working rules and [SYNTAX.md](../SYNTAX.md) for current syntax. Verify implementation details against source and tests when changing a pass. A stage0 capability described here is not evidence that stage1 implements it.

---

## 1. Project Overview

Silver is a statically typed, LLVM-backed systems programming language exploring a design space between raw C-level control and modern ergonomics.

### Core Architecture Goals
- **Ownership**: Use `move expr` for explicit ownership transfers. The compiler also analyzes implicit move/copy sites; consult `SYNTAX.md` and ownership tests for the rules. Prefer borrow receivers for caller-owned state and raw pointers for FFI or manual memory access.
- **Deterministic Resource Management (RAII)**: Scoped cleanup through the `Drop` trait and compiler-generated drop flags, allowing deterministic object destruction on block exit.
- **Zero-Cost Abstractions**: Generics monomorphize at compile-time to concrete struct/enum layout configurations and mangled function symbols.
- **Packaged Module Resolution**: Packages can be imported as source files (which are inlined) or loaded as binary metadata modules (`.agm` artifacts).

### Which compiler checks what

Stage1 is the only strict checker. New safety and soundness rules land in the
stage1 frontend (`libs/agc/src/frontend/`) with a `tests/safety/` case, and the
safety suite runs on stage1 only. Stage0 is a bootstrap compiler: it must
build `libs/agc`, `bin/agc` and `std/`, so it parses every syntax form they
use, but it need not enforce new rules, and its stage0-only bugs are fixed only
when they break bootstrapping or miscompile. Where this guide says stage1 is
stricter than stage0, that gap is intended and stays.

Stage1 has native backends for x86_64 and aarch64 Linux only. Code for
wasm32-wasip1 and Windows builds with stage0 and is checked with stage1's
frontend: `agc check --target <triple>` applies the target's `cfg` keys
(`os.wasi`, `arch.wasm32`, ...) and runs the full checker without code
generation. CI runs `tests/run_tests.py --check-only --target wasm32-wasip1`
with stage1. [AGENTS.md](../AGENTS.md) states the same policy for
contributors.

---

## 2. Repository Structure

```
silver/
├── silver.toml                  # Silver workspace manifest (self-host root)
├── bin/agc/                     # Stage1 Silver compiler driver
│   └── src/agsm.ag               # AGSM command integrated into agc
├── bin/aglsp/                   # Silver language-server package
├── libs/agc/                    # Reusable Stage1 Silver compiler library
├── bootstrap/                   # Rust bootstrap (stage0) — the pre-self-host toolchain
│   ├── stage0/
│   │   ├── agc/                 # The Silver compiler source code (Rust crate, uses Elise)
│   │   │   ├── src/
│   │   │   │   ├── main.rs          # Compiler driver, CLI options parsing, and build orchestrator
│   │   │   │   ├── lib.rs           # Exported bootstrap compiler modules
│   │   │   │   ├── lexer.rs         # Token definition, lexical scanner, and spans
│   │   │   │   ├── parser/          # Syntactic analysis and import resolution
│   │   │   │   ├── semantic/        # Semantic analysis, type checking, and monomorphization
│   │   │   │   │   ├── place.rs          # Place {local, projections} — structural location
│   │   │   │   │   ├── move_path.rs      # MovePathTree + InitState (Partial/Init/Uninit)
│   │   │   │   │   ├── init.rs           # move_out / copy_from / initialize / read
│   │   │   │   │   ├── type_properties.rs # TypeProperties {is_copy, needs_drop}
│   │   │   │   │   ├── init_plan.rs      # Typed owner layouts and resolved places
│   │   │   │   │   ├── move_check.rs / borrow_check.rs # Place-based analyses
│   │   │   │   ├── symbol_table.rs  # Phase-aware compiler symbol registration & scopes
│   │   │   │   ├── diagnostics/     # Centralized message catalog and error visualizer
│   │   │   │   └── profiler.rs      # Phase timing instrumenter
│   │   │   └── Cargo.toml
│   │   ├── agsm/                # Bootstrap source maps/module artifact generator
│   │   └── ffi-rust/            # Optional Rust implementation behind Silver's versioned C ABI
├── target/                      # Default Rust build output (cargo)
├── std/                         # Silver standard library sources
│   ├── mem/                     # Allocator, smart pointers (Box, Rc, Vec, Arena)
│   ├── rt/                      # Pure-Silver runtime: GC heap, type system, casts, method dispatch
│   └── ops.ag                   # Core arithmetic and index operator overloading traits
├── examples/                    # Silver example applications (.ag files)
├── tests/                       # Standard-library behavior suite
└── scripts/                     # Packaging and release scripts
```
> **External Dependency**: Parsing engine libraries (`elise-core`, `elise-lex`, `elise-parse`, `elise-grammar`) are maintained in the standalone repository [**CierCier/elise**](https://github.com/CierCier/elise).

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
6. **Run a single test file (stage0)**:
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

### Native target contract

Stage1's native backend targets x86_64 and aarch64 Linux. Omitting `--target`
selects the host triple from `LLVMGetDefaultTargetTriple()`; an explicit
`--target` may name either architecture with a Linux OS component, from either
host. The triple sets the LLVM target machine, the `arch.*`/`os.*` cfg keys
(including `@cfg` inside function bodies), the inline `asm()` register model,
the C struct ABI, and the glibc loader for dynamic links. `agc run` executes a
binary for the other architecture under `qemu-<arch>` (or `SILVER_TEST_RUNNER`).

By-value structs at `extern "C"` calls follow the System V AMD64 psABI or
AAPCS64, as in stage0 ([`c_abi.ag`](../libs/agc/src/backend/llvm/c_abi.ag)):
small structs travel in the registers clang uses, larger ones as `byval` copies
or caller copies, and large results through `sret`.

The restriction covers native source and workspace build/run commands, including
object and module emission. Unsupported targets fail before source compilation
and output creation so that target-specific cfg cannot select code
for a different machine than the backend emits. Program arguments forwarded by
`run ... --` or `--run-arg` are not compiler target options.

Source and workspace `check` commands retain target-dependent cfg selection.
`lex`, `parse`, and `ast` accept `--target` but dump the unfiltered source; they
do not apply target cfg. Neither checks nor dumps prove that a program can be
compiled or linked for that target. Stage0's cross-target implementations are
separate and unchanged.

The [native driver](../bin/agc/src/native_backend.ag) implements this contract.
The option audit below describes the other native driver boundaries.

### Native options

Audited on 2026-10-18 against the native driver based on `962ed91`, including
the host-target guard committed as `64dfb27`. This is the stage1 `build`/`run` contract,
not the Rust stage0 CLI contract. The [schema](../bin/agc/src/cli.ag) accepts
more options than the [native backend](../bin/agc/src/native_backend.ag)
implements. An accepted spelling alone does not establish behavior.

| Option or command | Observed native behavior and scope |
| --- | --- |
| `--help`, `-h`, `--version`, `-V` | Print the stage1 help/version and exit. |
| `build`/`b`, `run`/`r`, direct source paths | Build native code; `run` executes the result. Use the command form rather than hidden `--run`. |
| `check`/`c`, `lex`, `parse`, `ast` | Local frontend commands. `check` runs the same expression checker as `build` and the language server; see [native expression checking](#native-expression-checking) for what it judges and its limits. |
| `--manifest PATH`, `--bin NAME`, `--lib NAME` | Select supported package/workspace targets. Git dependencies remain unsupported. See the [workspace implementation](../bin/agc/src/workspace.ag). |
| `-o FILE`, `--output FILE`, `--output=FILE` | Select the output path. |
| `--emit=exe` or no emit option | Produce an executable. |
| `--emit=obj`, `--emit=object`, `-c`, `--compile-only` | Produce one ELF relocatable object for the whole program, without linking. |
| `-S`, `--emit-asm`, `--emit=asm` | Write target assembly for the whole program, without linking. |
| `--emit-llvm`, `--emit=llvm-ir` | Write textual LLVM IR for the whole program (after the selected `-O` passes), without linking. `-o -` streams assembly or IR to stdout. |
| `--emit=module` | Produce frontend AGM metadata plus its native object. Rich ABI/layout metadata parity remains open. `--shared` does not select shared native output. |
| Output-kind conflicts and other `--emit` values | More than one of `-c`, `-S`, and `--emit-llvm` is rejected; `--emit` overrides them, as in stage0. `run` rejects unlinked output kinds. Native builds reject `--emit` values `check`, `tokens`, `ast`, and `grammar`; use the frontend commands for checking and dumps. Unlinked outputs default to `./<stem>.<ext>`. |
| `-I DIR`, `-IDIR`, `--include DIR`, `--include=DIR`, `--include-path DIR` | Add source import roots. `--root DIR` is accepted but does not set a native import root. |
| `--target TRIPLE` or `--target=TRIPLE` | Native builds accept x86_64 or aarch64 Linux triples from either host; other targets fail before output is created. `check` accepts any target for cfg. |
| `--cfg KEY=VALUE,...` | Add cfg values; repeated flags are accepted. Explicit cfg values can coexist with derived values. |
| `-O`, `-O LEVEL`, `-O1`/`2`/`3`/`s`/`z`/`fast`, `--opt-level LEVEL`, `--opt-level=LEVEL` | Native builds apply the stage0 IR pass sequence and select the corresponding target-machine codegen level. Bare `-O` means level 2. Nonzero levels select release cfg and prune debug assertions; `-O0` retains debug cfg and skips the IR pass sequence. Invalid levels fail before source compilation. Size and `fast` spellings currently follow stage0's limited pass mapping, not full LLVM size pipelines or fast-math semantics. |
| `-g`, `--debug-info`, `-g0`, `--g0` | Accepted; they do not change native DWARF. Stage1 emits line-table DWARF. Under `-fsanitize`, LLVM full emission is used for `.ag:line` lookup; types and locals are not emitted. The debug cfg flag controls assertions, not DWARF. |
| `--leak-check` | Accepted without enabling native allocator instrumentation. The generated `__silver_leak_check_enabled` global remains false. |
| `-fsanitize=LIST`, `--sanitize LIST`, `-fno-sanitize=LIST`, `--no-sanitize LIST` | Enable or disable `address` and `leak` sanitizers (static frontend checks, LLVM ASAN pass + full DWARF + `libasan` linking on Linux, and Silver source-snippet reviews). Rejects unknown names, `--static`, and `--leak-check`. See [sanitizers.md](sanitizers.md) and [sanitizer-architecture.md](sanitizer-architecture.md). |
| `-L DIR`/`-LDIR`, `-l LIB`/`-lLIB`, `--static` | Forward native library/search/static-link inputs. Long `--library-path`, `--lib-path`, and `--library` spellings are accepted but not forwarded. |
| `-Wall`, `-Wextra`, `-Wunused`, `-Wunreachable-code`, `-Wunsafe`, `-Werror`, their implemented `-Wno-*` forms | Configure the selected entry-file lints. The [lint configuration](../libs/agc/src/frontend/lint.ag) enumerates the supported spellings; unknown warnings and long `--warning` forms have no effect. |
| `-j N`, `--jobs N` | Require a positive worker count and bound native module workers. |
| `--no-cache`, `-nc`, `--cache-dir DIR` | Bypass native object caching or select its directory. Dependency-local invalidation and full artifact reproducibility remain open. |
| `cache info`/`prune`/`clean`, `clean`, `--clean`, `--clean-cache`, `--cache-info`, `--cache-prune` | Inspect or remove native object cache entries; not package initialization. |
| `--progress`, `--no-progress`, `-v`/`--verbose`, `--profile` | Control build progress, details, and phase profiling. |
| `--run-arg ARG`, program arguments after `--` | Forward program arguments for `run`. They do not select compiler target cfg. |
| `--static-runtime` | Accepted for the existing static Silver runtime; it does not select a second runtime implementation. |
| `--tree-shake`, `--no-tree-shake`, `--dry-run`, `-###`, `--show-graph` | Accepted without the promised behavior. In particular, a native dry run still creates an executable. |
| `--sysroot`, `-D`/`--define`, `--no-std` | `--sysroot` feeds the std search cascade (see below); `-D`/`--define` and `--no-std` are accepted without applying preprocessor definitions or standard-runtime exclusion. |
| `--check`, `--run`, `--test`, `--test-harness`, `--nocapture` | Accepted without selecting those native build behaviors. Workspace `test`/`t` explicitly reports unsupported; use the integration harness for tests. |
| `init`, `--init`, `--name` | `agc init [DIR] [--name NAME]` writes `silver.toml` + `src/main.ag` and starts a git repository when git is on PATH and the directory is not already inside one. |
| `agsm` | Own CLI/help and local rejection of unsupported foreign-module generation; it does not invoke a bootstrap generator. |

Stage1 resolves `std.*` and other imports through a sysroot fallback cascade,
mirroring stage0: `--sysroot DIR`, then `SILVER_SYSROOT`, then the
executable-relative prefix (`<prefix>/bin/agc` → `<prefix>`), then
`$XDG_DATA_HOME/silver` or `~/.local/share/silver`, then `/usr/local/share/silver`
and `/usr/share/silver`. Each root contributes itself (repo checkouts and
installed trees keep `std/` at the top level), `include/silver`, `include`,
and `lib/silver`/`lib` when present, so installed stage1 binaries work from any
working directory.

The audit used executable exit codes for cfg and option probes, ELF type
inspection to distinguish objects from executables, section inspection for
DWARF, and runtime reads of the allocator flag. For example, compiling this
program with `--leak-check` returned 43 under stage0 and 42 under stage1:

```silver
import std.mem.alloc;

i32 main() {
    if (__silver_leak_check_enabled) { return 43; }
    return 42;
}
```

These gaps remain compiler work. [C06](https://github.com/CierCier/silver/issues/36)
tracks native artifacts and option behavior; [C04](https://github.com/CierCier/silver/issues/34)
tracks ownership and cleanup proof. Passing fixtures with an ignored leak flag
does not establish allocator leak freedom. Neither C01 documentation nor
parser acceptance closes those correctness gates.

The [native optimization implementation](../libs/agc/src/backend/llvm/optimization.ag)
applies LLVM IR passes before object emission.
With no optimization flag, native stage1 uses LLVM's `Default` machine-codegen
level without running IR optimization; stage0 instead uses `None`. Explicit
`-O0` uses `None` in both stages and retains debug cfg. Record the exact flags
when comparing compile times; an omitted `-O` is not equivalent to `-O0` across
stages. This does not establish binary size or performance parity; reachability
and artifact work remain open. Scalar local storage is allocated in the entry
block so LLVM can promote it even when the declaration follows control flow.
Initialization stays at the declaration; aggregate allocation behavior is
unchanged. Verbose profiles report LLVM optimization separately from object emission.

## 4. Compiler Pipeline

```mermaid
flowchart TD
    Source[Source File .ag] --> Lex[Lexer: Tokenization & Spans]
    Lex --> Parse[PRT Parser: Top-level Item Prediction & Reduction]
    Parse --> Import[Import Lowering: Inlines Files / Ingests .agm Metadata]
    Import --> SymInit[Symbol Table: Global Registration]
    SymInit --> Semantic[Semantic Analyzer: Symbol Validation & Comptime Hooks]
    Semantic --> TypeCheck[Type Checker: Resolves Aliases, Overloads, and Computes Layouts]
    TypeCheck --> Ownership[Ownership: Place / MoveCheck / BorrowCheck / InitPlan]
    Ownership --> Monomorph[Monomorphization: Resolves Generics to Fixpoint]
    Monomorph --> Codegen[Codegen: System V ABI Struct Passing & LLVM IR Generation]
    Codegen --> Link[Linker: System CC / ld.lld Orchestration]
```

### Detailed Compiler Stages

#### 1. Lexer (`lexer.rs`)
- Depends on the [**Elise**](https://github.com/CierCier/elise) parsing engine (`elise-core`, `elise-lex`) for token extraction, span tracking, and lexical streaming.
- Scans raw text into a flat vector of `LexToken` containing the enum token type, exact character spans, and lexed text.
- Supports multi-character tokens, complex numbers (e.g. `3.5i`), escape sequences, and keyword mapping.

#### 2. Parser (`parser/prt_parser.rs`)
- Built on the [**Elise**](https://github.com/CierCier/elise) grammar/reduction framework (`elise-parse`, `elise-grammar`) as a **Predictive Reduction Table (PRT) Parser**.
- Looks ahead at the start of top-level blocks to map tokens to `TokenClass` (e.g., `Struct`, `Enum`, `Impl`, `TypeStart`) and predicts which `ItemProduction` to instantiate.
- Finds item boundary segments (`find_item_end`) and executes a specialized reduction parser block on that slice of tokens.

#### 3. Import Lowering (`parser/import_hook.rs`)
- Resolves module import directives (`import std.io;`) recursively:
  - **Source File Imports**: The target `.ag` file is parsed, its imports recursively lowered, and its AST items are **fully inlined** into the importing program's item list.
  - **Precompiled modules** use the [AGM format](agm-format.md). Stage0 reads v16 and v17. Modules exporting const generic declarations use the v17 template section. Stage1 reads v12. A module's macro definitions are stored as source with its generic templates, added to the importing program before macro expansion, and expanded in that module's templates when the templates are parsed.

After imports, configuration and macro expansion, [stage0 const generic resolution](../bootstrap/stage0/agc/src/semantic/const_generics/mod.rs)
binds each dependent declaration to a concrete set of types and values.
It normalizes fixed arrays to `Type::Array` and queues concrete declarations
for ordinary symbol registration, type checking, bound validation and
ownership analysis. The existing monomorphizer handles type-only templates.

#### 4. Symbol Table Init (`symbol_table.rs`)
- Registers top-level functions, structs, globals, and traits.
- Tracks phase-based transitions (`CompilerPhase`) and maintains scopes for local variables.

#### 5. Semantic Analyzer (`semantic/analyzer.rs`)
- Performs static checks (checking for duplicate symbols and validating declaration formats).
- Runs `SemanticAnalyzerHook` steps, such as `ComptimeCastHook`, which folds constant casts (e.g. `comptime (i32) 3.9` into `3`).

#### 6. Type Checker (`semantic/typeck.rs`)
- Calculates struct memory layouts (System V / C structure alignment).
- Enforces trait bounds and matches type signatures.
- Maps arithmetic/logical expressions to overloaded methods (traits like `Add`, `Eq`, `IndexedAccess` in `std.ops`) by searching for double-underscored matching functions (e.g., `__add`, `__index_get`).
- Generates type error reports and compiles `MonomorphRequest` generics requests.

#### 7. Ownership (`place.rs` / `move_path.rs` / `init.rs` / `type_properties.rs` / `move_check.rs` / `borrow_check.rs` / `init_plan.rs`)
- `Place {local, projections}` with `is_prefix_of` / `overlaps` (Index `v[i]` vs `v[j]` conservative, `v` overlaps `v[i]`).
- `TypeProperties {is_copy, needs_drop}`: primitives/ptr/all-Copy struct = Copy, `String`/`Vec`/`HashMap`/`HashSet`/`Deque` = Move. A type with its own `Drop` impl is a drop owner, so it moves even when every field is Copy.
- `move_check.rs` walks statements in order. Loops repeat until the state is stable (at most 8 passes) and join their `break` states into the exit and their `continue` states before the step. `return`, `break`, and `continue` check the defers of the scopes they leave. A `let`, an assignment, or an initializer element that reads a tracked place moves it and records an owner transfer; codegen clears the source's drop state only at recorded transfers. A borrowed call argument is checked again after the other arguments, so `f(&t, move t)` is rejected. Moving an owned element out of a heap container by index is rejected, also as a by-value argument or a returned value. A conditional transfers each arm on its own path and joins the results. Statements after a terminating statement are not checked. A `match` arm declares its `move` bindings in a scope of its own, and a guarded refutable arm joins the guard-miss state into the next arm.
- `MovePathTree` + `InitState` + `move_out`/`copy_from`/`initialize`/`read`; field-granular `x.a` vs `x.b`, reinit `x.a = make()`.
- `Borrow {place, kind}` via `places_overlap`.
- `init_plan.rs` carries typed owner layouts and resolved places from move
  analysis to LLVM. Concrete generic instances complete their plans through the
  same semantic layout resolver. The native frontend uses `init_plan.ag` and
  builds owner plans with `build_owner_plans` before expression checking.
- Drop emission is in `codegen/llvm_ir/scope.rs`. Runtime drop flags guard
  cleanup at scope exit; `codegen/llvm_ir/owner_state.rs` consumes the owner
  layouts from `init_plan.rs`.

#### 8. Monomorphization (`semantic/monomorph.rs`)
- Runs a fixpoint generation loop:
  - Discovers template types (structs, enums, impls, functions) matching type signatures in `MonomorphRequest`.
  - Replaces type variables with concrete types and mangles the new struct/method names.
  - Instantiates nested generic calls inside monomorphized code to fixpoint.

#### 9. Codegen (`codegen/llvm_ir/`)
- Leverages the `inkwell` LLVM bindings wrapper.
- Interfaces with target machine layouts via `codegen/abi.rs`, classifying struct layouts <= 8 bytes, <= 16 bytes, and > 16 bytes according to System V AMD64 ABI specifications.
- Translates syntax constructs (variables, scopes, defer blocks, drop flags, and inline `asm`) into native LLVM IR code.
- Stage0 emits a large executable root module (ELF targets) as four objects in parallel (`codegen/llvm_ir/partition.rs`). The split comes after the whole-module IR passes, so inlining is unaffected. Each worker reloads the module's bitcode into its own LLVM context and keeps only its functions. Locals that partitions share become hidden `*.silver_part` symbols. The partition count depends only on the module's size, so the objects are identical for any thread count. The root-object cache stores all of them as one `.objs` entry. `-c`, `-S`, module, and unit builds stay one object.
- Keeps struct and array values in memory (`aggregate.rs`), as clang does. A value is the `load` of its place: storing it copies the place with `memcpy`, and reading a field loads through a GEP, as long as nothing has written memory since the load. Structs of one or two scalar fields stay SSA values and are loaded and stored field by field. The -O2 pipeline runs `sroa` to promote these GEP- and `memcpy`-accessed locals to registers.
- Never passes or returns a struct or array as a first-class LLVM value between Silver functions, because LLVM's -O0 instruction selector (FastISel) cannot lower one. `function_abi.rs` (`PassMode`) defines the internal ABI. A struct of one to four scalar fields passes as those fields, so it travels in registers. Any other aggregate passes as a pointer to a caller-owned copy, and the callee copies it into its own frame slot, where debug info and backtraces read it. A one-field struct returns as its field; any other aggregate result returns through a hidden first pointer argument. `extern "C"` and other foreign linkages keep the platform ABI. Stage0 artifacts only cross to stage1 through scalar C signatures, so the two compilers do not need to agree on this ABI.

#### 10. Linker (`main.rs` link driver)
- Compiles generated LLVM IR into temporary object files.
- Invokes target toolchains (system `cc` or `ld.lld`) to perform symbol resolution, linking in required library dependencies and producing executables or shared libraries.

#### 11. Build cache (`cache_store.rs`, `build_manifest.rs`, `build_record.rs`)
- Stage0 caches module and root objects by content. Every key includes the compiler identity: crate version, git SHA, internal ABI revision, and the size and modification time of the `agc` executable. A rebuilt compiler therefore reuses no object from another build. An `obj` root is cached as one `.o` file. An `exe` root is cached as one `.objs` set holding every partition, and the driver reads it back through the same path whether the root comes from a per-root cache hit or a reused manifest.
- An `exe` or `obj` build with the cache enabled also stores a whole-build manifest. The manifest is keyed by the compiler identity, the build options, the working directory and the import search directories. It lists every file the frontend read (with a SHA-256 digest), every path that import resolution probed (including paths that did not exist), the root object keys, the link inputs and the warnings the build printed. If every recorded fact still holds, the next build prints the same warnings and links the cached objects without running the frontend.
- `--verbose`, `--show-graph`, `--no-cache` and other emit kinds always run the full build. A build that runs `agsm` for a `.submodule.toml` stores no manifest.
- Frontend code that reads a source or module file, or makes a decision from whether a path exists, must use `build_record::{read, read_to_string, is_file, exists}`. A successful build prints its diagnostics through `build_record::emit_diagnostic`. A direct `std::fs` call or `eprintln!` there is a dependency or an output that a reused build cannot see.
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
   fields are initialized. Legacy native flag handles alias these state bytes;
   they do not maintain separate liveness. Copy-only locals need no runtime
   cleanup tree. Direct local overwrite cleans the target subtree before the
   replacement store. Both backends lower internal references to data and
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
   inside Silver, with thin callback pointers at the C boundary. AGM readers
   require v12 module headers, and cache identities include the internal ABI revision.
   The native backend shares a read-only node-layout table for each concrete
   type in a module. Node initialization and whole-tree state changes emit
   bounded loops shared within the module rather than a store sequence for every
   inline child. C variadic arguments also unwrap reference and callback carriers
   before applying the platform's ordinary argument promotions.
7. **Enum Payload Ownership**: constructing a variant with an owned payload requires `move` (`Res.Ok(move i)` — a bare `Res.Ok(i)` is a compile error). Enums WITHOUT a Drop impl of their own get a tag-aware payload cascade: the active variant's Drop-typed payload is dropped at scope exit (so a never-unwrapped `Result<Owned, E>` does not leak). Extract owned payloads with a `move` binding — `match r { Ok(move v) : v, ... }` — which transfers ownership and zeroes the enum's slot (freeing via a plain binding copy now double-frees, since the cascade still runs). Enums WITH a Drop impl manage their payloads in the drop body and get no cascade.
8. **Place & Overlap**: `Place {local, projections=[Field/Index/Deref]}` with `is_prefix_of` (x is prefix of x.a) and `overlaps` (x overlaps x.a, x.a vs x.b disjoint, `v` overlaps `v[i]`, `v[i]` vs `v[j]` conservative). Borrow/move/init/drop all share this.
9. **Copy vs Move**: `TypeProperties {is_copy, needs_drop}` distinguishes reads
   that preserve a source from transfers that invalidate it. Copy classification
   does not remove scalar children from an owned parent's initialization plan.

### Lambda lowering

Arrow lambdas use `(parameters) => expression` or `(parameters) => { statements }`
with the capture rules in [SYNTAX.md](../SYNTAX.md#lambdas).
Stage0 checks lambda bodies with a separate return context and lowers them after
type checking in `semantic/typeck/lambda.rs`. The native frontend converts them
before name resolution in `frontend/lambdas.ag`, using the existing expression
checker to infer parameter contexts, returns, and capture access.

Stage0 keys lambda replacements and capture bindings by span. Macro expansion
copies body spans, so it also tags copied nodes with `Span::expansion`: one id per
expansion of the macro body, and a fresh id for each substituted argument copy,
preserving any distinct ids already inside the argument.

Both paths generate private functions and ordinary capture structs. Reads borrow
captured locals, writes borrow them mutably, and consuming non-Copy state moves
it into the environment. Consuming calls transfer the environment by value.
The regular ownership, layout, and cleanup passes handle the generated items;
capture structs need no custom destructor. Borrowed environments must not escape
their sources, and aliases retain the underlying capture loans.

`examples/lambdas.ag` demonstrates the supported forms. The existing collection
drop-glue fixture checks owned Vec captures and transfers, and the HTTP server
fixture exercises the local routing predicates in `std.net.http`. Generic
lambda scopes and capturing callbacks through generic callable APIs remain
unsupported.

### Native expression checking

Stage1 `check`, `build`, and the language server run one expression checker
([`typecheck_expressions_scoped`](../libs/agc/src/frontend/typecheck_expr.ag))
over every cfg-active function, impl method, and `cast` block, generic ones
included. A `cast T(Owner self)` block checks like a method returning `T`. Inside
a generic body a type parameter is opaque: it matches only itself, so
`return w;` with a `W w` fails in a function returning `T`. In an impl, `Self`
keeps the target's type arguments (`HashMap<K, V>`, `Result<i64, Error>`) and
pointer layers (`impl Record*`). Codegen binds the same `Self`, so a method may
return `Self`. Before checking, each `impl Trait for X` receives a copy of every
trait default method it does not define, so defaults check and build like impl
methods. The copy replaces the trait's type parameters with the impl's
arguments: `impl Echo<i64> for X` gives `X` an `echo` that takes `i64`. It
also spells `Self` as the impl's type and each associated type as the impl's
definition (`Item` becomes `U` under `type Item = U;`). A default whose `where`
clause bounds one of those names goes only to impls that satisfy it: one of
the impl's own type parameters always does, any other type needs an impl of
the bound. Stage0 copies defaults the same way
([`trait_defaults.rs`](../bootstrap/stage0/agc/src/semantic/trait_defaults.rs)),
right after cfg folding; it sees impls only in source-inlined modules, which is
why `std/ops.ag` is not cached. An impl over const parameters gets its
defaults later, once const generic resolution has specialized it; those
copies are lowered too and marked as instances.

A bound that fixes an associated type (`Other: Iterator<Item = T>`) also
infers a method type parameter the arguments leave open: once `Other` is
known, `T` is the `Item` that `Other`'s impl defines. Stage1 does this in
[`mono_infer_assoc_bindings`](../libs/agc/src/frontend/monomorph.ag), which
every generic method call goes through; stage0 in `infer_assoc_bindings`
([`typeck.rs`](../bootstrap/stage0/agc/src/semantic/typeck.rs)).

All three also see the same modules and JSON impls. `@assert`, `@print`,
`@println`, `@format`, `@json`, `@from_json`, and `#[serialize]` import their
library module without an `import` line, as in stage0
([`collect_implicit_import_names`](../libs/agc/src/frontend/cfg.ag)). A
non-generic struct used with them receives its synthesized `ToJson` and
`FromJson` impls before checking; a generic struct needs its own impls.
Every error the checker reports fails the command, so `check` and `build`
agree on semantic acceptance. Link and environment failures remain
build-only.

The checker rejects these invalid core forms with a source diagnostic:

| Family | Rejected |
| --- | --- |
| Literals | A literal of the wrong kind for its declared type, such as `str s = 42;`. |
| Calls | Unknown functions, wrong argument counts, and argument types that do not convert. |
| Methods | On a declared struct, enum, or primitive type (`i64`, `str`), a name that neither its impls nor a blanket impl declares, and arguments that fit no non-generic overload. A `str` also takes the methods of `Slice<u8>`. |
| Generic calls | Explicit type argument lists of the wrong length, and arguments and results that conflict with explicit type arguments or with type arguments inferred from non-literal arguments. |
| Aggregates | Unknown fields in struct literals and field access, and field or array element values that do not convert. |
| Assignments | Values that do not convert to the target, and undeclared targets. |
| Globals | Initializers that do not convert to the declared type. Bodies read a global with its declared type, so `str s = g_count;` fails for an `i64 g_count`. |
| Returns | Values that do not convert to the return type, and `return;` in a function with a resolved non-void return type. |

Implicit conversions follow stage0 and the lossless rules in SYNTAX.md
("Implicit conversions", #214): `scalar_conversion_loss` in `typecheck_expr.ag`
names why a scalar conversion could change a value, and the diagnostic names
the `(T)value` fix. Unit enums (enums without payloads) and integers convert
only through a cast. Literals take the context's type (`types_match_value`),
`typecheck_literal_range` rejects one that does not fit, and
`typecheck_binary_numeric_type` gives a literal operand the other operand's
type and rejects mixed operands without a lossless common type. Array and tuple elements take
these conversions but not a user `cast` block, because element stores do not
run one. A user `cast` block also converts
implicitly, and `&r` of a reference `r` reborrows through it. Overload selection
ranks a scalar or `cast` conversion below a numeric match, so `f(1)` picks
`f(i64)` over `f(bool)`, and `f(bool)` over `f(str)`. `launch f(x)` runs the
same `cast` block as `f(x)` before packing the argument for the task.

A value passed to an immutable `&T` parameter is borrowed implicitly. In
overload selection an implicit borrow costs two conversions, as in stage0, so
`f(x)` picks `f(i64)` over `f(&i64)` for an `i64 x`. A `&mut T` parameter
needs `&mut place`. In `launch f(x)`, the scoped-launch pass reports a bare
local or parameter for a reference parameter with its own diagnostic. A
`[a, b]` literal fills a tuple type in a declaration, an assignment, a
`return`, or an argument, so `[i64, i64] p = [1, 2];` is accepted. Generic
named types require identical type arguments, so neither a `Cell<str>` nor a
`Cell<i32>` is a `Cell<i64>`: codegen passes the struct unconverted.

The checker does not judge a type it cannot resolve. It accepts an unknown type
or an unbound type parameter wherever a type is expected. A call with explicit
type arguments selects the generic declaration of that name and arity, even
after a plain function of the same name, and takes those arguments. Otherwise,
each non-literal argument binds the parameters that appear in its declared type.
Parameters left unbound stay unknown.

A function body that the checker cannot lower does not pass silently. When
lowering explains the construct, that diagnostic is reported on its own, at
the macro call when a macro body contains it. Otherwise the body fails with
`cannot check the body of '<name>'`.

A local array declaration with designators (`i32 a[4] = { [1]=7, 8 };`)
lowers to a zero-filled array followed by one element assignment per entry.
As in C, an entry after `[i]=v` fills index `i + 1`, and nested initializers
may use designators too. Other array literals, such as a `static` local or a
function argument, fail with a designator diagnostic because the array
literal form has no indices.

### Native move and initialization checking

After a body type-checks cleanly, `typecheck_body` runs
[`move_flow_check`](../libs/agc/src/frontend/move_flow.ag) on the same lowered
statements, so functions, impl methods, trait defaults, and `cast` blocks share
one pass. The checker records how each argument is passed while it selects
overloads: `AstPool.consumed` marks by-value uses, and
`AstPool.mutable_borrows` marks `*self`, `&mut self`, `&mut x`, and `T*`
arguments. The pass reads only those facts and the inferred types.

Each owned (non-Copy) local is a tree of places: the local, its struct and
tuple fields, and the constant-index elements of a fixed-size array. A path
state records `Init`, `Empty`, or `Maybe` per place, with the cause (moved or
declared without a value) and its span for the note. An array's own entry
stands for its elements without a place, so a whole-array read needs every
element. Branches fork the state;
joins mark disagreeing places `Maybe`. A loop repeats its condition and body,
joining the `continue` states before the step, until the head state is stable.
Its exit joins the false-condition state with the `break` states. `return`,
`break`, and `continue` first walk the deferred statements of the scopes they
leave; a block walks its own defers at its end. While a defer is walked, the
locals declared after its registration are hidden, so its names resolve as
written; both backends hide the same locals when they emit it. A `let` reuses
its place on each loop pass, so the states converge. A conditional expression
consumes each arm on its own branch, and the backends clear the source of the
arm that ran. A `match` arm, a `?` fallback, and a value block's result are
consumed the same way, whatever the result is used for: the result is a new
owner even when only its field or method is used. A `move` binding in a
`match` arm is an owned place for that arm.

Section 8.2 of [SYNTAX.md](../SYNTAX.md) states the rules the pass enforces.
`ownership.ag` now only builds owner initialization plans before expression
checking.

Stage1 is stricter than stage0 in three cases. It rejects a non-exhaustive `match`
on an enum and an unknown field in a struct literal. Stage0 accepts both, and
the generated code fails at run time. Stage1 also rejects a read of a local
that only some paths initialized; stage0 accepts it and reads the zeroed
storage, and the runtime init state still prevents a drop of that storage.

A method called on a declared type parameter must be declared by one of its
bounds or their supertraits (`frontend/bound_methods.ag`). Each call to a
generic function checks its type arguments against the callee's bounds,
including `where` clauses. A concrete type needs an impl of each bound
trait; for a trait alias, an impl of each of the alias's traits. A caller's
own type parameter needs a bound that is the trait or has it as a supertrait.
A failure names the type, the missing trait, the callee and the callee's
type parameter. A generic bound is read with the call's arguments, so
`T{Source<X>}` with `X = i64` needs `Source<i64>`; a bound that names a
parameter the call does not infer (a literal's type) is not judged. When the
bounds hold, the call also reports `generic call requires method 'get' on type Box`
for a method that the body calls on a parameter the bounds do not cover, such
as an impl's implicit parameter. A local of the same name
shadows the parameter. The check follows a parameter that the body passes
whole to another generic function. A call to a method
with its own type parameters fails when no declaration takes that many
arguments, or when monomorphization cannot infer the method's type arguments.

Both stages check the bounds of a method's inherent impl at each call. The
built-in bound `Copy` is satisfied by the `TypeProperties` Copy rule and has
no impl. Stage1 skips the check while the receiver's type arguments are still
open, as in a generic body, and checks again on each concrete instantiation;
a type that an imported artifact defines is not open. Stage0 judges a `Copy`
bound only where the receiver is concrete, and it also checks a `Copy` bound
on a trait's type parameter in `impl Trait<X> for Y`, which stage1 does not
check yet.
Stage1 also resolves a call to an imported free function against the retained
declaration, so the call's arguments move or borrow as the signature says.

Both backends keep a temporary that owns a resource, such as a method
receiver built by a call, as an unnamed local that drops when its block
exits. In stage1, `llvm_emit_reference_place` gives every value-producing
expression (a call, block, `?:`, `match`, `?` fallback, or `wait`) such a
local when its field or method is used. Stage1 starts that local's drop state empty in the entry block, so a
temporary built in only one arm of `?:` drops only when that arm ran. Stage0
lowers each arm as a block and drops the arm's temporaries at the end of the
arm. Stage0 also rejects `&` applied to a temporary, as in `peek(&mk(6))`.

## 7. Diagnostics

Compiler diagnostic messages are rendered using the `diagnostics::render` utility.
- **Centralized message catalog**: every user-facing diagnostic string lives in `bootstrap/stage0/agc/src/diagnostics/messages.rs` as a named function (`msg::unknown_identifier`, `msg::type_mismatch`, `msg::use_of_moved_value`, ...). Passes import `crate::diagnostics::messages as msg` and call catalog functions instead of inlining literals — editing/translating messages is a single-file change.
- Formatting reports: `error: file:line:col: message` or `warn: file:line:col: message` followed by the source line text and carets (`^`) pointing precisely to the span (with automatic tab expansion for character alignment).
- Severity levels are defined by the `Severity` enum (`Error`, `Warning`, or `Note`).
- **Multi-Span Move Diagnostics**: `move_check` records the original move site and reason, rendering a secondary `note: file:line:col: value explicitly moved here` under use-after-move errors.
- **Compiler Warning System & Linter**: Configured via `-Wall`, `-Werror` (treat warnings as errors), `-Wunused`, `-Wunreachable-code`, `-Wunsafe`, and `-Wno-*` flags. Detects unused variables/parameters (suppressed with `_` prefix) and unreachable statements following unconditional returns/breaks/continues.
- **Inferred unsafety (stage1 only, #117/#118)**: Silver has no `unsafe` keyword. After a body type-checks, `libs/agc/src/frontend/unsafety.ag` walks its typed AST and records each unsafe operation (raw pointer deref, field access and indexing, pointer arithmetic, pointer-forging casts, raw memory builtins, `@asm`, extern C calls) on the `AstPool`. `agc build`, `agc check` and the LSP report them as `unsafe operation:` warnings for the entry file (`agc build`/`agc check` honor `-Wunsafe`/`-Wno-unsafe`; the LSP always reports them), and `aglsp` shows the innermost block around each one (loop body, `if` branch, bare `{ }`, else the function body) as an inferred unsafe scope with an `unsafe` inlay hint before its `{`. A function whose unsafe operations use a raw pointer parameter, or that returns a pointer it forged, is unsafe to call (#166): the type checker records calls to free functions that take or return a raw pointer (`AstPool.unsafe_calls`), the scan marks which ones pass the caller's own pointer parameters, and `unsafety_propagate` spreads the flag to a fixed point before reporting each call to an unsafe-to-call function as an unsafe operation. `agc check` and the LSP check imported bodies only for this (`typecheck_unsafe_callees`, run after the borrow and Send checks; their diagnostics are dropped and their owners marked `foreign`); the LSP's cached dependency signatures keep the bodies of functions whose signature spells a pointer for it, so a body edit changes the cache key. Stage0 does not infer unsafety.
- **Fuzzy Typo Suggestions ("Did you mean ...?")**: Levenshtein distance matching generates suggestion suffixes (`did you mean '...'?`) across unknown identifiers, struct fields, methods, types/enums, traits, and compiler-builtin macros.
- **In-Memory Formatting (`@format`)**: Builtin macro `@format("...", args...)` builds a formatted heap string into an owned `String` instance.
- **Native Silver LSP**: `libs/agc/src/tooling/index.ag` records declarations, lexical scopes, and identifier occurrences for `bin/aglsp`. The native server provides parameter and type hints and checks lexer-token preservation before formatting. See [native LSP setup, capabilities, and limits](language-server.md).
## 7.1 Debugging Support (DWARF by default)

DWARF is emitted by default for non-release builds (no `-O` / `-O0`) and
stripped for release builds (`-O1+`). `-g` forces it on, `-g0` (normalized
to `--g0` by the `main.rs` shim — clap shorts are single characters) forces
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

## 8. Testing Expectations

### Standard-library contracts

The test suite is limited to stdlib behavior and at most 124 runnable programs.
Extend a module's existing test to check values, failure paths, and resource
cleanup. The library and compiler builds exercise language features; dedicated
compiler unit, parity, and self-host suites are retired.

Build the bootstrap workspace, build the Silver compiler and language server,
then run the stdlib suite with stage0 and native stage1. Container ownership is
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
3. **Parser (`parser/prt_parser.rs`)**:
   - Register token class mappings in `TokenClass` if lookahead is affected.
   - Implement the syntactic reduction rule function mapping from token streams to your AST node.
4. **Symbol Table (`symbol_table.rs`)**:
   - Add a matching `SymbolKind` if the new item defines a scope or binds names.
   - Implement name recording in `record_item_symbols`.
5. **Semantic Analyzer (`semantic/analyzer.rs`)**:
   - Implement validation functions to check scope constraints or duplicate definitions.
6. **Type Checker (`semantic/typeck.rs`)**:
   - Add type-checking rules. Register types, check signature compatibility, and compute layouts.
7. **Monomorphization (`semantic/monomorph.rs`)**:
   - Register the generic pattern if the feature supports generic parameters. Implement type mappings.
8. **Codegen (`codegen/llvm_ir/`)**:
   - Add code generation logic translating the AST nodes to LLVM instructions.
   - Setup debug info lines, stack allocations, drop flags, and defer stack scopes if needed.
9. **Tests**:
   - Exercise the feature through an appropriate stdlib API and extend its existing fixture.
   - Build the compiler tools and run the stdlib suite with both compilers.

---

## 11. Things Never To Do

- **DO NOT** mix compilation phases. Do not perform type checking or code generation directly inside the parser, and do not resolve imports during codegen.
- **DO NOT** manually drop owned struct fields in a custom destructor. The compiler cascades their drops after the destructor; manual field drops can double-free. Raw-pointer pointees and other non-field resources still need explicit cleanup. See `tests/collection_drop_glue_test.ag` and `codegen/llvm_ir/scope.rs`.
- **DO NOT** guess platform layout dimensions. Always use target data classification interfaces provided by System V AMD64 ABI specifications in `codegen/abi.rs`.
- **DO NOT** modify the runtime (`std/rt/') in a way that breaks compatibility with existing test suite expectations. Always run 'python3 tests/run_tests.py' after changes.
