use std::path::Path;
use std::rc::Rc;

use rustc_hash::FxHashSet as HashSet;

use rustc_hash::FxHashMap as HashMap;

use inkwell::basic_block::BasicBlock;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::types::StructType;
use inkwell::values::{BasicValueEnum, FunctionValue, GlobalValue, PointerValue};

use crate::codegen::abi::AbiHandler;
use crate::debug_info::DebugContext;
use crate::lexer::Span;
use crate::module_artifact::ModuleArtifact;
use crate::parser::ast;
use crate::semantic::methods::{ImplTemplate, LateMethods};
use crate::semantic::monomorph::{ImportedTemplates, Lineage};
use crate::symbol_table::{CompilerSymbolTable, SymbolId};
use crate::types::{StructAttributes, Type};

/// Visibility boundary of a private symbol in codegen, so overload dispatch
/// skips out-of-file private overloads when an accessible overload matches.
#[derive(Clone, Debug)]
pub(crate) enum PrivateScope {
    File(u32),
    Module(String),
}

impl PrivateScope {
    pub(crate) fn is_accessible_from(
        &self,
        sources: &crate::source_map::SourceMap,
        usage_file: u32,
    ) -> bool {
        match self {
            Self::File(decl_file) => !sources.outside_file(*decl_file, usage_file),
            Self::Module(source_path) => {
                usage_file == 0
                    || sources.file(usage_file).is_some_and(|source| {
                        let base = source.path.split('#').next().unwrap_or(&source.path);
                        base == source_path
                    })
            }
        }
    }
}

#[derive(Clone)]
pub(crate) struct FunctionSig {
    pub(crate) params: Vec<ast::Type>,
    pub(crate) return_type: Option<ast::Type>,
    pub(crate) is_variadic: bool,
    pub(crate) is_slice_variadic: bool,
    pub(crate) linkage: Option<ast::ExternLinkage>,
}

/// Canonical signature of a free function, used to decide whether a name is
/// overloaded and to compute its collision-safe symbol hash. Keys are the
/// PRE-sanitization canonical type keys of concrete types.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct FreeFunctionSig {
    pub(crate) params: Vec<String>,
    pub(crate) return_type: Option<String>,
    pub(crate) is_variadic: bool,
    /// Of an instance or trait impl: the declaration string hashed into the symbol.
    pub(crate) declaration: Option<String>,
    /// True only for monomorphized generic instances (excluded from plain lookup).
    pub(crate) is_generic_instance: bool,
    /// Owning trait name for trait impl methods (`None` for inherent methods).
    pub(crate) of_trait: Option<String>,
}

/// How a method call says which method it means.
#[derive(Clone, Copy)]
pub(crate) enum CalledMethod<'a> {
    /// By what type checking recorded. Without a record, the method has no type
    /// parameters.
    Checked(&'a ast::MethodSlot),
    /// By name, in a call that code generation makes up or that is built in for
    /// type checking. It is a method of the trait, if one is given.
    Named(Option<&'a str>),
}

/// The receiver of a method call.
pub(crate) struct Receiver<'a, 'ctx> {
    pub(crate) expression: &'a ast::Expression,
    /// Its place and value, when the caller has evaluated it already.
    pub(crate) prepared: Option<(reference::ResolvedPlace<'ctx>, BasicValueEnum<'ctx>)>,
}

impl<'a> Receiver<'a, '_> {
    /// A receiver that the call evaluates.
    pub(crate) fn unevaluated(expression: &'a ast::Expression) -> Self {
        Self { expression, prepared: None }
    }
}

/// A function, method or cast whose body is emitted under a symbol.
#[derive(Clone, Copy)]
pub(crate) struct FunctionBody<'a> {
    pub(crate) symbol: &'a str,
    pub(crate) parameters: &'a [ast::Parameter],
    pub(crate) return_type: Option<&'a ast::Type>,
    pub(crate) block: &'a ast::Block,
    pub(crate) span: &'a Span,
}

impl PartialEq for FunctionSig {
    fn eq(&self, other: &Self) -> bool {
        self.is_variadic == other.is_variadic
            && self.is_slice_variadic == other.is_slice_variadic
            && self.linkage == other.linkage
            && self.params.len() == other.params.len()
            && self.params.iter().zip(other.params.iter()).all(|(lhs, rhs)| {
                Type::from_ast(lhs).canonical_key() == Type::from_ast(rhs).canonical_key()
            })
            && match (&self.return_type, &other.return_type) {
                (None, None) => true,
                (Some(lhs), Some(rhs)) => {
                    Type::from_ast(lhs).canonical_key() == Type::from_ast(rhs).canonical_key()
                }
                _ => false,
            }
    }
}

/// One `@kernel_entry(...)` site recorded for NVPTX device codegen.
#[derive(Clone, Debug)]
pub(crate) struct KernelEntryMeta<'ctx> {
    pub(crate) symbol: String,
    /// Named LLVM struct of `struct __kernel_args_<name>` for lowered
    /// `#[kernel]` entries (`None` for manual `@kernel_entry` on plain functions).
    pub(crate) args_struct_name: Option<String>,
    /// Lowered LLVM element types for every `Input<T, D>` and `Output<T, D>`
    /// parameter, verified against NVPTX layout separately because LLVM opaque
    /// pointers hide `T` inside view structs.
    pub(crate) elem_types: Vec<(String, inkwell::types::BasicTypeEnum<'ctx>)>,
}

/// What the runtime backtrace table records about a function it defines.
pub(crate) struct FnSourceInfo {
    /// Source file basename.
    pub(crate) file: String,
    /// Standard library file that defines a function which device code traps
    /// on instead of calling (see `nvptx::DEVICE_TRAPS`).
    pub(crate) trap_source: Option<&'static str>,
    /// Declaration line.
    pub(crate) line: u32,
    /// The name and `BtArg::size` of each source-level parameter; the internal
    /// ABI may pass one parameter as several LLVM arguments or as a pointer.
    pub(crate) param_sizes: Vec<(String, i64)>,
}

#[derive(Clone)]
pub(crate) struct VarInfo<'ctx> {
    pub(crate) ptr: PointerValue<'ctx>,
    pub(crate) ty: ast::Type,
    pub(crate) is_mutable: bool,
    pub(crate) is_volatile: bool,
    /// Drop flag (i1*): cleared on move/by-value transfer, checked at scope
    /// exit. Lives on the variable (not a name-keyed map) so shadowed
    /// bindings never clear each other's flags.
    pub(crate) drop_flag: Option<PointerValue<'ctx>>,
    /// Per-field Drop flags (i1* each, initialized false = "field holds no
    /// live value yet"), for struct-typed variables. Keyed by the dotted
    /// field path ("f", "f.g", …) as registered by register_field_drops;
    /// set true when the field is assigned, checked by the scope-exit field
    /// cascade and the assignment pre-drop. This is the definite-init
    /// tracking that keeps uninitialized fields from being spuriously
    /// dropped.
    pub(crate) field_flags: Vec<(String, PointerValue<'ctx>)>,
}

#[derive(Clone)]
#[expect(
    clippy::large_enum_variant,
    reason = "defer payloads are emitted once; boxing adds indirection for no benefit"
)]
pub(crate) enum DeferAction<'ctx> {
    OwnerCleanup(owner_state::RuntimeOwner<'ctx>),
    /// Execute a parsed AST statement (from `defer { }` or `defer stmt;`)
    /// with the variables its scope held where it was written.
    Statement(ast::Statement, HashMap<String, VarInfo<'ctx>>),
    /// Call the drop function for a variable: (mangled_fn_name, ptr_to_var)
    DropCall(String, PointerValue<'ctx>),
    /// Tag-aware drop of an enum's payload: (enum_type, ptr_to_enum).
    /// Switches on the i16 tag and drops the active variant's Drop-typed
    /// payload values (for enums WITHOUT a Drop impl of their own — those
    /// manage payloads in the drop body).
    EnumPayloadDrop(ast::Type, PointerValue<'ctx>),
}

#[derive(Clone)]
pub(crate) struct DeferredEntry<'ctx> {
    pub(crate) action: DeferAction<'ctx>,
    /// Optional i1* drop flag; if set, action only executes when the flag is true
    pub(crate) flag: Option<PointerValue<'ctx>>,
}

/// Sanitizer codegen configuration for stage0 LLVM IR emission.
#[derive(Copy, Clone, Debug, Default, PartialEq, Eq)]
pub struct SanitizeConfig {
    pub address: bool,
    pub leak: bool,
}

impl SanitizeConfig {
    pub fn any(self) -> bool {
        self.address || self.leak
    }
}

/// A method with type parameters for one set of type arguments.
#[derive(Clone)]
pub(crate) struct GenericMethod {
    template: Rc<ImplTemplate>,
    /// The method among those of `template`.
    index: usize,
    base: String,
    owner: String,
    mapping: HashMap<String, ast::Type>,
    parameters: Vec<ast::Parameter>,
    return_type: Option<ast::Type>,
    is_variadic: bool,
    symbol: String,
}

/// A checked and monomorphized program to generate code for.
pub struct CodegenInput<'a> {
    pub program: &'a ast::Program,
    pub imported_modules: &'a [ModuleArtifact],
    /// The generic declarations of `imported_modules`.
    pub imported_templates: &'a ImportedTemplates,
    pub methods: &'a LateMethods,
    pub ownership: &'a crate::semantic::init_plan::ProgramInitPlan,
    /// The unit's sources, which the program's spans point into.
    pub sources: &'a crate::source_map::SourceMap,
    /// The path and text of the main source file.
    pub source: (&'a Path, &'a str),
    pub options: CodegenOptions<'a>,
}

#[derive(Clone, Copy)]
pub struct CodegenOptions<'a> {
    pub target: &'a crate::target::TargetSpec,
    pub opt_level: Option<&'a str>,
    pub debug_info: bool,
    pub leak_check: bool,
    pub sanitize: SanitizeConfig,
    pub emit_bt_tables: bool,
    /// The unit whose inline globals this module defines.
    pub inline_global_owner: Option<&'a Path>,
    /// Emit a large module as several objects in parallel, written next to
    /// the requested path as `part_object_path` names them.
    pub split: bool,
}

pub struct LlvmIrGenerator<'ctx> {
    pub(crate) target: crate::target::TargetSpec,
    pub(crate) sources: &'ctx crate::source_map::SourceMap,
    pub(crate) ownership: crate::semantic::init_plan::ProgramInitPlan,
    pub(crate) owner_function: Option<crate::semantic::init_plan::FunctionId>,
    pub(crate) owner_states: HashMap<PointerValue<'ctx>, owner_state::RuntimeOwner<'ctx>>,
    /// Entry slots holding the owner state of an inline array element read at
    /// a computed index, keyed by the read's span and its function, since
    /// monomorphized bodies share spans. Consuming the read releases only
    /// that element.
    pub(crate) indexed_owner_states: HashMap<
        (crate::semantic::init_plan::SpanId, FunctionValue<'ctx>),
        (PointerValue<'ctx>, ast::Type),
    >,
    /// Lowered aliases of initialized atomic payloads and local `*self`
    /// tracking trees; these do not own scope-exit cleanup.
    pub(crate) borrowed_binding_states: HashMap<PointerValue<'ctx>, PointerValue<'ctx>>,
    /// Stack-allocated owner trees `(base, byte_size)` created for `*self` or
    /// promoted external `&mut` references in the current function. Any
    /// reference escaping the function must not point into these ranges.
    pub(crate) local_borrowed_owners: Vec<(PointerValue<'ctx>, u64)>,
    /// Alloca slots of `&mut` bindings promoted to a reusable local owner tree
    /// when receiving an external reference.
    pub(crate) promoted_ref_slots: HashMap<PointerValue<'ctx>, (PointerValue<'ctx>, u64)>,
    /// Root owner-tree node of `*self` while emitting `impl Drop ... void drop(*self)`,
    /// so `*self = value` inside `drop` drops live fields without re-entering `drop`.
    pub(crate) dropping_self_owner: Option<PointerValue<'ctx>>,
    pub(crate) context: &'ctx Context,
    pub(crate) module: Module<'ctx>,
    pub(crate) builder: Builder<'ctx>,
    pub(crate) current_fn: Option<FunctionValue<'ctx>>,
    pub(crate) current_return_type: Option<ast::Type>,
    pub(crate) variables: Vec<HashMap<String, VarInfo<'ctx>>>,
    pub(crate) argument_type_scopes: Vec<HashMap<String, ast::Type>>,
    pub(crate) function_sigs: HashMap<SymbolId, FunctionSig>,
    pub(crate) private_symbols: HashMap<String, PrivateScope>,
    pub(crate) function_name_to_symbol: HashMap<String, SymbolId>,
    /// Distinct full signatures per source function name (params + return +
    /// variadic, as canonical keys). Names with more than one signature get
    /// hash-suffixed symbols; single-signature names keep their plain name.
    pub(crate) free_function_sigs: HashMap<String, Vec<FreeFunctionSig>>,
    /// Source function name -> every LLVM symbol registered for it. Used at
    /// call sites to enumerate overload candidates.
    pub(crate) source_function_symbols: HashMap<String, Vec<String>>,
    pub(crate) imported_function_links: HashMap<String, String>,
    pub(crate) extern_globals: HashMap<String, ast::Type>,
    pub(crate) global_variables: HashMap<String, ast::Type>,
    /// Source file whose externally linked inline globals this object owns.
    /// `None` means this is a final, monolithic compilation unit.
    pub(crate) inline_global_owner: Option<std::path::PathBuf>,
    /// Immutable global constants that hold a single integer literal, keyed by
    /// name; used by `__atomic_*` to fold an ordering argument that names a
    /// constant (e.g. `seq_cst`) into a literal, since LLVM atomic instructions
    /// require a compile-time ordering.
    pub(crate) global_const_values: HashMap<String, i128>,
    /// Type and initializer of every immutable global in the program, so a
    /// constant initializer can fold a reference to another constant
    /// regardless of declaration order.
    pub(crate) const_global_initializers: HashMap<String, (ast::Type, ast::Expression)>,
    /// Constants being folded, to reject a cycle instead of recursing forever.
    pub(crate) const_eval_stack: Vec<String>,
    /// Folded values of integer and bool constants, by name.
    pub(crate) const_int_cache: HashMap<String, i128>,
    pub(crate) struct_types: HashMap<String, StructType<'ctx>>,
    pub(crate) struct_fields: HashMap<String, Vec<(String, ast::Type)>>,
    pub(crate) union_types: HashSet<String>,
    /// The layout attributes of structs, by name without type arguments.
    pub(crate) struct_attributes: HashMap<String, StructAttributes>,
    pub(crate) enum_backing_types: HashMap<String, ast::PrimitiveType>,
    pub(crate) enum_variants: HashMap<String, HashMap<String, i128>>,
    pub(crate) enum_payload_layouts: HashMap<String, StructType<'ctx>>,
    pub(crate) enum_variant_payload_types: HashMap<String, HashMap<String, Vec<ast::Type>>>,
    pub(crate) defers: Vec<Vec<DeferredEntry<'ctx>>>,
    /// Variable scopes `[start, end)` that name lookup skips while a defer
    /// runs: scopes opened after the defer was registered.
    pub(crate) hidden_scopes: Vec<(usize, usize)>,
    pub(crate) volatile_globals: HashSet<String>,
    /// Names declared as `type X = ...` aliases; consulted by the generic-
    /// placeholder classifier so an alias may share a generic-param name.
    pub(crate) type_aliases: HashSet<String>,
    pub(crate) static_local_counter: usize,
    pub(crate) method_receivers: HashMap<(String, String), bool>,
    /// Distinct full signatures per `(owner, method)` (params + return +
    /// variadic, as canonical keys). Every method symbol carries an
    /// FNV-1a-64 hash of its full signature, so distinct methods always get
    /// distinct symbols (see crate::mangling).
    pub(crate) method_overload_signatures: HashMap<(String, String), Vec<FreeFunctionSig>>,
    /// Exact LLVM symbol for each concrete trait method, keyed by `method_declaration`.
    pub(crate) concrete_method_symbols: HashMap<String, String>,
    /// Imported trait method symbols keyed by `(owner, method, trait)`.
    pub(crate) imported_trait_symbols: HashMap<(String, String, String), Vec<String>>,
    /// Method names that some owner declares with more than one signature,
    /// so type resolution resolves a receiver only for calls that need it.
    pub(crate) overloaded_method_names: HashSet<String>,
    pub(crate) string_constants: HashMap<String, PointerValue<'ctx>>,
    pub(crate) struct_generics: HashMap<String, Vec<String>>,
    /// Shared so per-call scans (every drop-glue lookup walks them) copy
    /// pointers, not impl bodies.
    /// By the name of the type.
    pub(crate) generic_impl_templates: HashMap<String, Vec<Rc<ImplTemplate>>>,
    pub(crate) methods: &'ctx LateMethods,
    pub(crate) imported_templates: &'ctx ImportedTemplates,
    /// Generic free-function templates (functions with `generics`), keyed by
    /// name. The lazy generic-impl instantiation path emits nested instances
    /// (e.g. `realloc<i64>` inside `Vec<i64>.push`) that the semantic
    /// monomorph pass never requested. The flag is true when the template has
    /// `#[no_sanitize("address")]`, so only its own instances are exempted.
    pub(crate) generic_function_templates: HashMap<String, Vec<(ast::FunctionItem, bool)>>,
    /// The instances made here, such as the destructors that scopes need, and
    /// the one being emitted. A chain of them can grow without end as well.
    pub(crate) late_instances: Lineage,
    audits: audit::Audits,
    pub(crate) late_caller: Option<String>,
    /// LLVM symbols registered via `@kernel_entry(...)` for device codegen.
    pub(crate) kernel_entries: Vec<KernelEntryMeta<'ctx>>,
    /// Per-module placeholder global returned by `@kernel_module()` and
    /// replaced with the emitted PTX constant at the end of `generate_program`.
    pub(crate) kernel_ptx_placeholder: Option<GlobalValue<'ctx>>,
    pub(crate) drop_trait_impl_owners: HashSet<String>,
    /// Concrete owners with an `impl Display for Owner` (populated in the
    /// pass-1 impl scan, mirroring `drop_trait_impl_owners`). The `@print`
    /// family dispatches `{}` placeholders through this set — never through
    /// bare method-name sniffing — with a comptime struct-field fallback for
    /// types that lack a Display impl.
    pub(crate) display_trait_impl_owners: HashSet<String>,
    pub(crate) loop_stack: Vec<(BasicBlock<'ctx>, BasicBlock<'ctx>)>,
    pub(crate) loop_defers_base: Vec<usize>,
    pub(crate) symbol_table: CompilerSymbolTable,
    pub(crate) debug: Option<DebugContext<'ctx>>,
    /// True while a generic instance is being emitted mid-codegen (inside
    /// another function's body). Nested emissions get no debug info: their
    /// scopes would dangle under LLVM 22's DbgRecord DIE construction.
    pub(crate) debug_nested: bool,
    /// llvm symbol name -> backtrace table facts (works without -g: the
    /// lexer's source registry holds the file path, and spans carry
    /// precomputed lines).
    pub(crate) fn_source_info: rustc_hash::FxHashMap<String, FnSourceInfo>,
    /// Aggregate slots written only by the instructions just before their
    /// one load (call result slots, enum constructions); see
    /// `load_stable_value`.
    pub(crate) stable_places: rustc_hash::FxHashSet<PointerValue<'ctx>>,
    /// By-value C struct classification; `None` on a target without one.
    pub(crate) abi_handler: Option<Box<dyn AbiHandler>>,
    pub(crate) temp_counter: u64,
    /// The spilled temporary that holds each rvalue whose field was read, so
    /// moving that field out releases it in the temporary.
    pub(crate) rvalue_temporaries:
        rustc_hash::FxHashMap<crate::semantic::init_plan::SpanId, PointerValue<'ctx>>,
    /// Monotonic counter for per-launch-site trampoline function names.
    pub(crate) task_trampoline_counter: u64,
    pub(crate) leak_check: bool,
    pub(crate) sanitize: SanitizeConfig,
    pub(crate) no_sanitize_fns: HashSet<String>,
    /// Whether this module defines the process-global backtrace tables.
    /// Suppressed for per-module unit builds (see entry.rs emit_bt_tables).
    pub(crate) emit_bt_tables: bool,
    pub(crate) root_symbols: HashSet<String>,
    /// LLVM names of `#[volatile]` items (functions and globals): emitted
    /// into `@llvm.used` so `globaldce` treats them as roots and never
    /// dead-strips them, even when private and unreferenced.
    pub(crate) keep_items: Vec<String>,
    /// (LLVM function name, doc comment text) pairs collected while
    /// generating; spliced into the printed IR in `finish()` as `;` lines.
    pub(crate) doc_comments: Vec<(String, String)>,
    pub(crate) noreturn_functions: HashSet<String>,
}

impl<'ctx> LlvmIrGenerator<'ctx> {
    pub(crate) fn default_noreturn_functions() -> HashSet<String> {
        let mut set = HashSet::default();
        for name in [
            "abort",
            "silver_rt_abort",
            "exit",
            "sys_exit",
            "sys_exit_group",
            "__optional_abort",
            "__result_abort",
        ] {
            set.insert(name.to_string());
        }
        set
    }
}

pub(crate) mod aggregate;
pub(crate) mod audit;
pub(crate) mod call;
mod checked_math;
pub(crate) mod entry;
pub(crate) mod expr;
pub(crate) mod function_abi;
pub(crate) mod generate;
pub(crate) mod json;
pub(crate) mod matching;
mod numeric_cast;
pub(crate) mod nvptx;
pub(crate) mod operators;
pub(crate) mod owner_state;
pub(crate) mod partition;
pub(crate) mod reference;
pub(crate) mod scope;
pub(crate) mod stmt;
pub(crate) mod symbols;
pub(crate) mod tasks;
pub(crate) mod types;
