use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::attributes::validate_global_attributes;
use crate::diagnostics::{Diagnostic, messages as msg};
use crate::lexer::Span;
use crate::module_artifact::{
    ExportKind, ModuleArtifact, ModuleExport, ast_type_from_canonical_key, synthetic_generics, synthetic_identifier,
};
use crate::parser::ast;
use crate::semantic::analyzer::Analyzer;
use crate::semantic::methods::{method_declaration, method_type_params};
use crate::semantic::monomorph::{Lineage, MonomorphRequest};
use crate::semantic::send_check::{self, DefView};
use crate::symbol_table::{CompilerSymbolTable, SymbolId};
use crate::traits::validate_traits_with_imports;
use crate::types::{
    StructAttrError, Type, TypeContext, TypeLayout, choose_enum_backing_type, is_bool, is_integer, is_numeric, is_string,
    is_void, parse_struct_attributes, struct_layout,
};


mod access;
mod aliases;
mod bounds;
mod callback_abi;
mod calls;
mod lambda;
mod matching;
mod checked_math;
mod numeric_cast;
mod operators;
mod overload;

use overload::MethodSite;

const MAX_EXPR_TYPE_CHECK_DEPTH: usize = 2000;
const MAX_TRAIT_CHECK_DEPTH: usize = 32;

/// Check the selected entry point before const specialization can remove a generic `main`.
pub(crate) fn check_main(program: &ast::Program, modules: &[ModuleArtifact]) -> Vec<Diagnostic> {
    let returns_i32 = |ty: &ast::Type| {
        let mut result = ty.clone();
        if matches!(result.kind.as_ref(), ast::TypeKind::Named(_)) {
            let aliases = aliases::declared_aliases(program, modules);
            TypeChecker::resolve_type_aliases_in_type(&mut result, &aliases);
        }
        matches!(result.kind.as_ref(), ast::TypeKind::Primitive(ast::PrimitiveType::I32))
    };
    let mut errors = Vec::new();
    for item in &program.items {
        let externs = match &item.kind {
            ast::ItemKind::Function(f) if f.name.name == "main" => {
                if f.generics.is_some()
                    || !f.parameters.is_empty()
                    || f.is_variadic
                    || !f.return_type.as_ref().is_some_and(returns_i32)
                {
                    errors.push(Diagnostic::error(f.name.span, msg::MAIN_SIGNATURE));
                }
                continue;
            }
            ast::ItemKind::ExternFunction(f) => std::slice::from_ref(f),
            ast::ItemKind::ExternBlock(block) => &block.functions,
            _ => continue,
        };
        for f in externs {
            if f.name.name == "main" {
                errors.push(Diagnostic::error(f.name.span, msg::MAIN_SIGNATURE));
            }
        }
    }
    // An imported entry can come from an object instead of inlined source.
    for module in modules {
        for export in module.exports.iter().filter(|e| e.is_function() && e.name == "main") {
            let signature = crate::types::parse_canonical_function_signature(&export.signature);
            if export.abi != Some(ast::ExternLinkage::Silver)
                || !export.type_params.is_empty()
                || export.is_variadic
                || !matches!(signature, Ok((params, Type::Primitive(ast::PrimitiveType::I32))) if params.is_empty())
            {
                errors.push(Diagnostic::unlocated(msg::imported_main_signature(&module.module_path)));
            }
        }
    }
    errors
}

/// Where an expression or statement is: its file, byte range and expansion tag,
/// so synthesized nodes at one source span (macro bodies, `lock` blocks) stay
/// distinct.
pub type CallSiteKey = (u32, usize, usize, u32);
/// A match scrutinee's span within one function body. A monomorph keeps its
/// generic body's spans, so the function tells instances apart.
pub type ScrutineeKey = (CallSiteKey, crate::semantic::init_plan::FunctionId);

/// True when `ty` is a Mutex<T>, directly or behind a reference: the type a
/// `shared T` is spelled as.
fn is_mutex_type(ty: &Type) -> bool {
    let ty = match ty {
        Type::Reference { inner, .. } => inner.as_ref(),
        other => other,
    };
    matches!(ty, Type::Named { path, .. } if path.last().is_some_and(|name| name == "Mutex"))
}

/// The operand to name in a "lock it first" error when `left` or `right` is
/// a Mutex: its identifier when it is one, otherwise a generic description.
fn shared_operand(left: &Type, right: &Type, expr: &ast::Expression) -> Option<String> {
    let is_mutex = is_mutex_type;
    let ast::ExpressionKind::Binary {
        left: left_expr,
        right: right_expr,
        ..
    } = expr.kind.as_ref()
    else {
        return (is_mutex(left) || is_mutex(right)).then(|| "this value".to_string());
    };
    let name_of = |operand: &ast::Expression| match operand.kind.as_ref() {
        ast::ExpressionKind::Identifier(identifier) => identifier.name.clone(),
        _ => "this value".to_string(),
    };
    if is_mutex(left) {
        Some(name_of(left_expr))
    } else if is_mutex(right) {
        Some(name_of(right_expr))
    } else {
        None
    }
}

/// The place a `lock` block locks, when `block` is one lowered by
/// sync_sugar: `{ let __lock_N_guard = place.lock(); ... }`.
fn lock_block_place(block: &ast::Block) -> Option<&ast::Expression> {
    let ast::StatementKind::Let(guard) = &block.statements.first()?.kind else {
        return None;
    };
    let ast::PatternKind::Identifier(guard_name) = &guard.pattern.kind else {
        return None;
    };
    if !guard_name.name.starts_with("__lock_") || !guard_name.name.ends_with("_guard") {
        return None;
    }
    let ast::ExpressionKind::MethodCall { receiver, method, .. } = guard.initializer.as_ref()?.kind.as_ref()
    else {
        return None;
    };
    (method.name == "lock").then_some(receiver.as_ref())
}

/// True when `expr` reads a lock block's value or a field or element of it:
/// sync_sugar lowers the value to `(*__lock_N__name)`.
fn reads_locked_value(expr: &ast::Expression) -> bool {
    let mut place = expr;
    while let ast::ExpressionKind::FieldAccess { object, .. }
    | ast::ExpressionKind::Index { object, .. } = place.kind.as_ref()
    {
        place = object;
    }
    matches!(place.kind.as_ref(), ast::ExpressionKind::Unary {
        operator: ast::UnaryOperator::Dereference,
        operand,
    } if matches!(operand.kind.as_ref(),
        ast::ExpressionKind::Identifier(pointer)
            if crate::sync_sugar::locked_name(&pointer.name).is_some()))
}

/// Source text of a simple place (`x`, `self.hits`), or None.
fn place_text(expr: &ast::Expression) -> Option<String> {
    match expr.kind.as_ref() {
        ast::ExpressionKind::Identifier(identifier) => Some(identifier.name.clone()),
        ast::ExpressionKind::FieldAccess { object, field } => {
            Some(format!("{}.{}", place_text(object)?, field.name))
        }
        _ => None,
    }
}

pub fn site_key(span: Span) -> CallSiteKey {
    (span.file, span.start, span.end, span.expansion)
}

/// Source declaration selected by type checking for a call expression.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct CallableIdentity {
    pub file: u32,
    pub start: usize,
    pub end: usize,
    pub expansion: u32,
    pub is_method: bool,
}

/// The method that a call on a type parameter means in one instance.
#[derive(Debug, Default)]
pub(crate) struct InstanceMethod {
    /// Set if the method has type parameters.
    pub declared: Option<ast::DeclaredMethod>,
    /// What it returns, or the result of an operator that is built in.
    pub result: Option<Type>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct ResolvedCallable {
    pub identity: CallableIdentity,
    pub returns_reference: bool,
    pub returns_mutable: bool,
    pub reference_parameters: Vec<usize>,
    /// The `&mut T` subset of `reference_parameters`.
    pub mutable_parameters: Vec<usize>,
    /// The signature as declared, which tells overloads apart that have no
    /// source here.
    pub parameters: Vec<Type>,
    pub return_type: Type,
    /// The parameters with the type arguments of this call.
    pub argument_types: Vec<Type>,
    /// The type arguments of this call, in declaration order.
    pub type_arguments: Vec<Type>,
    /// The type parameters of the body that holds the call.
    pub type_parameters: HashSet<String>,
}

/// An instance method call's source span and method name. A `for` loop's
/// implicit `into_iter` call shares its iterable's span, so the span alone
/// does not name one call.
pub type MethodCallKey = (CallSiteKey, String);

/// Indices of the reference parameters in `params`, or of only the `&mut`
/// ones when `mutable_only`.
fn reference_parameter_indices(params: &[Type], mutable_only: bool) -> Vec<usize> {
    params
        .iter()
        .enumerate()
        .filter_map(|(index, parameter)| match parameter {
            Type::Reference { is_mutable, .. } if *is_mutable || !mutable_only => Some(index),
            _ => None,
        })
        .collect()
}

impl CallableIdentity {
    pub(crate) fn from_decl_span(span: Span, is_method: bool) -> Self {
        Self {
            file: span.file,
            start: span.start,
            end: span.end,
            expansion: span.expansion,
            is_method,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeError {
    pub message: String,
    pub span: Span,
}

/// What a for-in loop iterates with, and the type it binds.
pub struct IterationType {
    pub iterator: ast::Type,
    pub item: Option<ast::Type>,
}

#[derive(Default)]
pub struct TypeChecker {
    pub(crate) const_obligations: Vec<super::const_generics::Obligation>,
    pub(crate) const_conditions: Vec<super::const_generics::Condition>,
    pub(crate) const_safe_type_args: HashMap<String, Vec<Type>>,
    /// Const specializations whose bounds fail, by self-type span and owner.
    /// They register no methods, are not checked, and are dropped after
    /// checking, as a generic impl whose bounds fail is never instantiated.
    inapplicable_impls: Vec<(Span, Type)>,
    callback_abi: callback_abi::CallbackAbiState,
    lambdas: lambda::LambdaState,
    errors: Vec<TypeError>,
    expression_depth: usize,
    /// The ternary checked next is an operand of an arithmetic operator.
    ternary_is_operand: bool,
    scopes: Vec<HashMap<String, (Type, bool)>>,
    known_types: HashSet<String>,
    struct_defs: HashMap<String, StructDef>,
    enum_defs: HashMap<String, EnumDef>,
    /// Type parameters `(decl, index)` that a generic struct or enum stores
    /// inline (not only behind a pointer or reference).
    params_held_in_place: HashSet<(TypeDeclKey, usize)>,
    static_vars: Vec<HashSet<String>>,
    /// The variables inferred from a borrow: `r` of `let r = &x;` has the type
    /// of a raw pointer, but it is one that the borrow checker follows.
    borrowed_vars: Vec<HashSet<String>>,
    volatile_vars: Vec<HashSet<String>>,
    volatile_globals: HashSet<String>,
    current_return: Option<Type>,
    /// The type a method-chain receiver must produce for the calls after it,
    /// set just before that receiver is checked (#210).
    chain_expectation: Option<ChainExpectation>,
    current_type_params: HashSet<String>,
    call_type_arguments: rewrite::CallTypeArguments,
    /// Declared bounds of the type parameters in scope (`T{A, B}`, `where`).
    current_bounds: HashMap<String, Vec<bounds::DeclaredBound>>,
    /// Generics of the impl whose members are being checked.
    current_impl_generics: Option<ast::Generics>,
    /// Trait method signatures for resolving methods through bounds.
    bound_trait_sigs: HashMap<String, bounds::BoundTraitSig>,
    method_symbols: HashMap<SymbolId, MethodSig>,
    defer_depth: u32,
    /// Loops around the statement, inside the innermost `defer` or lambda.
    loop_depth: u32,
    methods: HashMap<(String, String), Vec<SymbolId>>,
    type_ctx: TypeContext,
    function_symbols: HashMap<SymbolId, FunctionSig>,
    functions: HashMap<String, Vec<SymbolId>>,
    /// Default type arguments for local aggregate definitions.
    generic_defaults: HashMap<String, Vec<Option<ast::Type>>>,
    source_trait_impls: HashMap<String, Vec<TraitImpl>>,
    /// Trait aliases (`trait X<P> = A<P> + B;`), local and imported: their
    /// type parameters and the traits (with arguments over those
    /// parameters and `Self`) a type must implement to implement the alias.
    trait_aliases: HashMap<String, (Vec<String>, Vec<(String, Vec<Type>)>)>,
    /// Base type names that implement Drop (from `impl Drop<X>` — including
    /// generic impls like `impl<T> Drop<Vec<T>>`), used to require explicit
    /// `move` when an owned payload enters an enum.
    drop_owner_bases: HashSet<String>,
    monomorph_requests: Vec<MonomorphRequest>,
    imported_functions: HashMap<String, Vec<FunctionSig>>,
    extern_variables: HashMap<String, Type>,
    global_variables: HashMap<String, Type>,
    imported_types: HashSet<String>,
    imported_traits: HashSet<String>,
    imported_modules: Vec<ModuleArtifact>,
    imported_source_hashes: HashSet<u64>,
    casts: Vec<UserCast>,
    type_aliases: HashMap<String, ast::Type>,
    /// Expression type cache for LSP hover support.
    /// Maps (start_byte, end_byte) → type string.
    pub expr_types: HashMap<(usize, usize), String>,
    /// Callable declaration chosen by overload resolution, keyed by source call span.
    /// The driver may enrich or clone the AST after type checking; this remains
    /// valid while those changes preserve call spans. A rewrite that changes a
    /// call's dispatch must type-check that call again before safety analysis.
    resolved_callables: HashMap<CallSiteKey, ResolvedCallable>,
    /// Whether the overload selected at each instance method call takes its
    /// receiver by value.
    consuming_method_calls: HashMap<MethodCallKey, bool>,
    /// The container and element type of each index through `__index_get`,
    /// keyed by the index expression's span. An impl's `Item` need not be its
    /// type argument; a monomorph shares its generic body's span, so the move
    /// checker maps the recorded container onto the one it sees.
    indexed_elements: HashMap<CallSiteKey, (ast::Type, ast::Type)>,
    /// The type of each rvalue whose field is read (`make().leaf`), keyed by
    /// the rvalue's span, so the move checker can reject moving a field out
    /// of a temporary whose type implements Drop.
    field_rvalue_types: HashMap<CallSiteKey, ast::Type>,
    /// The type of each match scrutinee, keyed by its span, so the move
    /// checker can type payload bindings of a returned value such as
    /// `match make_twin() { ... }`.
    scrutinee_types: HashMap<ScrutineeKey, ast::Type>,
    /// The function whose body is being checked, for `scrutinee_types`.
    current_function: Option<crate::semantic::init_plan::FunctionId>,
    /// The iterator and item types of each for-in loop, copied onto the AST
    /// after checking.
    resolved_iter_types: HashMap<CallSiteKey, IterationType>,
    /// Bare enum constructors (`Some(x)`, `None`, `Ok(x)`, `Err(x)`) resolved
    /// via expected-type inference during typeck; applied to the AST after typeck.
    bare_constructors: HashMap<CallSiteKey, BareConstructorRewrite>,
    /// Implicit guards: binary operators on bare type params recorded while
    /// checking a generic function body, keyed by function/method signature.
    /// Checked at every concrete monomorphization request.
    current_implicit_reqs: Vec<ImplicitReq>,
    implicit_reqs: HashMap<String, Vec<ImplicitReq>>,
    /// Target triple of the compilation unit (empty = host default). Used for
    /// target-gated semantic checks, e.g. rejecting `launch` on wasm.
    pub target_triple: String,
    /// Trait-style method calls on bare type params, deferred until concrete
    /// monomorphization.
    current_implicit_method_reqs: Vec<ImplicitMethodReq>,
    implicit_method_reqs: HashMap<String, Vec<ImplicitMethodReq>>,
    /// Inferred `let x = expr;` bindings recorded during typeck:
    /// (stmt start, stmt end) → (inferred type, binding-name span).
    /// The driver materializes these as type annotations after typeck so
    /// downstream passes (move/borrow/escape checks, monomorphization,
    /// codegen) see ordinary annotated bindings.
    inferred_lets: HashMap<CallSiteKey, (Type, Span)>,
    /// Where a user-defined cast converts a stored value on its own.
    implicit_casts: ImplicitCasts,
    /// Per-item memoization of bottom-up literal-only integer evaluation,
    /// keyed by expression address and destination primitive type.
    const_literal_cache: HashMap<(usize, Option<ast::PrimitiveType>), Option<Result<ConstValues, ConstFoldError>>>,
}

/// The types an expression, by its span, is converted from and to.
pub type ImplicitCasts = HashMap<CallSiteKey, (Type, Type)>;

/// A binary operation on a type parameter recorded during generic body
/// checking. The requirement is enforced at each concrete instantiation:
/// the substituted operand types must support the operator (builtin or
/// `__<op>` overload), or the call site errors.
#[derive(Debug, Clone)]
struct ImplicitReq {
    left: Type,
    right: Type,
    op: ast::BinaryOperator,
    origin_span: Span,
}

#[derive(Debug, Clone)]
struct ImplicitMethodReq {
    name: String,
    method: ast::BoundMethod,
    origin_span: Span,
}

fn argument_texts(method: &ast::BoundMethod) -> Vec<String> {
    method.arguments.iter().map(ToString::to_string).collect()
}

/// A bare enum constructor (`Some(x)`, `None`, `Ok(x)`, `Err(x)`) resolved
/// via expected-type inference during typeck. The driver rewrites the AST node
/// into an `Enum.Variant(...)` construction after typeck, like
/// the other [`Rewrites`].
#[derive(Debug, Clone)]
pub struct BareConstructorRewrite {
    /// Enum type name ("Optional", "Result").
    pub enum_name: String,
    /// Variant name ("Some", "None", "Ok", "Err").
    pub variant: String,
    /// Concrete generic arguments (e.g. [i32] for `Optional<i32>`).
    pub generics: Vec<ast::Type>,
}

/// A user-defined cast `cast to(from self)`, of a generic impl if it has
/// `type_params`.
#[derive(Debug, Clone)]
struct UserCast {
    type_params: Vec<String>,
    from: Type,
    to: Type,
    bounds: Vec<TypeBoundPredicate>,
}

#[derive(Debug, Clone)]
struct MethodSig {
    params: Vec<Type>,
    return_type: Type,
    type_params: Vec<String>,
    owner: Type,
    bounds: Vec<TypeBoundPredicate>,
    // Shared handles: all methods of one impl block reference the same
    // Arc'd impl, so registering N methods clones the impl once instead of
    // N times (the O(N^2) AST blow-up that dominated typecheck RSS).
    source_impl: std::sync::Arc<ast::ImplItem>,
    source_method: std::sync::Arc<ast::ImplFunction>,
}

#[derive(Debug, Clone)]
struct FunctionSig {
    params: Vec<Type>,
    return_type: Type,
    type_params: Vec<String>,
    bounds: Vec<TypeBoundPredicate>,
    source: std::sync::Arc<ast::FunctionItem>,
    is_variadic: bool,
    /// True when the signature came from an imported module artifact: the
    /// source is a signature-only placeholder with no body, and any
    /// monomorphized instance must be emitted as an external declaration.
    is_imported: bool,
    visibility: ast::Visibility,
    /// Source files that declared this signature. Merged identical extern
    /// declarations remain accessible from every file that declared them.
    declaring_files: Vec<u32>,
}

impl FunctionSig {
    pub(super) fn is_accessible_from(&self, usage_file: u32) -> bool {
        if self.visibility == ast::Visibility::Public {
            return true;
        }
        self.declaring_files
            .iter()
            .any(|&decl_file| !crate::lexer::outside_file(decl_file, usage_file))
    }
}

fn type_bounds(predicates: &[ast::WherePredicate]) -> Vec<TypeBoundPredicate> {
    let type_bound = |predicate: &ast::WherePredicate| match predicate {
        ast::WherePredicate::Type { bounded_type, bounds } => {
            Some(TypeBoundPredicate { bounded: Type::from_ast(bounded_type), bounds: bounds.clone() })
        }
        ast::WherePredicate::Lifetime { .. } => None,
    };
    predicates.iter().filter_map(type_bound).collect()
}

#[derive(Debug, Clone)]
struct TypeBoundPredicate {
    bounded: Type,
    bounds: Vec<ast::TraitBound>,
}

#[derive(Debug, Clone)]
struct TraitImpl {
    owner: Type,
    params: Vec<String>,
    args: Vec<Type>,
    bounds: Vec<TypeBoundPredicate>,
    /// Bindings `bounds` read that the owner does not hold: a const
    /// specialization keeps its element type here, as in `T = i32` for
    /// `impl<T{Marker}, const i64 N> Has for Array<T, N>` at `i32[3]`.
    fixed: HashMap<String, Type>,
    /// The impl's associated types (`type Item = U;`), over `params`.
    associated: Vec<(String, Type)>,
}

/// Identifies a local/public struct or enum, or a private one inside an
/// imported module (where two modules may share the same private name).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
enum TypeDeclKey {
    Public(String),
    Private(usize, String),
}

#[derive(Debug, Clone)]
struct StructDef {
    type_params: Vec<String>,
    fields: HashMap<String, Type>,
    /// Private fields mapped to their declaring file id (`None` for fields
    /// imported from a precompiled `.agm` module).
    private_fields: HashMap<String, Option<u32>>,
    /// Field names as declared, for positional initializers.
    field_order: Vec<String>,
    /// Marked `#[safe]`: trusted to cross a thread boundary.
    thread_safe: bool,
    /// Marked `#[packed]`: its fields may be unaligned.
    packed: bool,
    /// Marked `#[align(n)]`.
    aligned: bool,
    /// The index in `imported_modules` of the module that this came from.
    module: Option<usize>,
}

#[derive(Debug, Clone)]
struct VariantInfo {
    value: i128,
    payload: Vec<ast::Type>,
}

#[derive(Debug, Clone)]
struct EnumDef {
    backing_type: ast::PrimitiveType,
    variants: HashMap<String, VariantInfo>,
    type_params: Vec<String>,
    /// The index in `imported_modules` of the module that this came from.
    module: Option<usize>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum MethodCallStyle {
    Instance,
    Static,
}

/// A method call followed by `calls` (name, argument count, style), whose
/// last result must have type `expected`: `.map(f)` in
/// `Vec<Vec<i64>> v = it.map(f).collect();` has calls `[collect]` and expects
/// `Vec<Vec<i64>>`, which fixes `map`'s `Out` before `f`'s body is checked.
#[derive(Debug, Clone)]
struct ChainExpectation {
    target: Span,
    calls: Vec<(String, usize, MethodCallStyle)>,
    expected: Type,
}

impl TypeChecker {
    pub fn new() -> Self {
        Self::default()
    }
    /// Records the element type `container[i]` resolves to through
    /// `__index_get`, with the container type it was resolved for.
    fn record_indexed_element(&mut self, span: Span, container: &Type, element: &Type) {
        let key = (span.file, span.start, span.end, span.expansion);
        self.indexed_elements.entry(key).or_insert_with(|| (container.to_ast(), element.to_ast()));
    }

    fn type_from_ast(&mut self, source: &ast::Type) -> Type {
        if self.report_malformed_ptr(source) {
            return Type::Unknown;
        }
        let mut normalized = source.clone();
        let defaults = self
            .generic_defaults
            .iter()
            .map(|(name, params)| (name.clone(), params.clone()))
            .collect::<Vec<_>>();
        let is_parameter = |name: &str| self.current_type_params.contains(name);
        if let Err(message) = ast::apply_generic_defaults(&mut normalized, &defaults, &is_parameter) {
            self.error(message, source.span);
        }
        Self::expand_imported_type_aliases(Type::from_ast(&normalized), &self.type_aliases)
    }

    /// Reports malformed `Ptr` spellings (bare `Ptr`, wrong arity, value arg)
    /// that survive parsing in local annotations (which `Analyzer` leaves to
    /// `TypeChecker`).
    fn report_malformed_ptr(&mut self, ty: &ast::Type) -> bool {
        match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => {
                if named.path.len() == 1
                    && named.path[0].name == "Ptr"
                    && !self.current_type_params.contains("Ptr")
                {
                    let (message, span) = match named.generics.as_deref() {
                        None => (msg::PTR_NEEDS_TYPE_ARG.to_string(), ty.span),
                        Some([arg]) if matches!(*arg.kind, ast::TypeKind::Value(_)) => {
                            (msg::const_generics::TYPE.to_string(), arg.span)
                        }
                        Some(args) => (msg::ptr_arity(args.len()), ty.span),
                    };
                    if !self.errors.iter().any(|e| e.span == span && e.message == message) {
                        self.error(message, span);
                    }
                    return true;
                }
                named
                    .generics
                    .iter()
                    .flatten()
                    .fold(false, |bad, arg| self.report_malformed_ptr(arg) || bad)
            }
            ast::TypeKind::Pointer(ptr) => self.report_malformed_ptr(&ptr.inner),
            ast::TypeKind::Reference(r) => self.report_malformed_ptr(&r.inner),
            ast::TypeKind::Slice(s) => self.report_malformed_ptr(&s.element_type),
            ast::TypeKind::Array(a) => self.report_malformed_ptr(&a.element_type),
            ast::TypeKind::Optional(inner) => self.report_malformed_ptr(inner),
            ast::TypeKind::Tuple(items) => {
                items.iter().fold(false, |bad, item| self.report_malformed_ptr(item) || bad)
            }
            ast::TypeKind::Function(f) => {
                let bad_params = f
                    .parameters
                    .iter()
                    .fold(false, |bad, p| self.report_malformed_ptr(p) || bad);
                self.report_malformed_ptr(&f.return_type) || bad_params
            }
            _ => false,
        }
    }

    pub fn with_imported_modules(mut self, modules: &[ModuleArtifact]) -> Self {
        self.imported_modules = modules.to_vec();
        for (index, module) in modules.iter().enumerate() {
            self.ingest_module(index, module);
        }
        self
    }

    pub fn check_program(
        mut self,
        program: &ast::Program,
    ) -> (Vec<TypeError>, Vec<MonomorphRequest>) {
        let mut table = CompilerSymbolTable::new();
        self.check_program_with_table(program, &mut table)
    }

    pub fn check_program_with_table(
        &mut self,
        program: &ast::Program,
        table: &mut CompilerSymbolTable,
    ) -> (Vec<TypeError>, Vec<MonomorphRequest>) {
        let mut analyzer = Analyzer::new();
        analyzer.inject_imported_modules(&self.imported_modules);
        for error in analyzer.analyze_program(program) {
            self.errors.push(TypeError {
                message: error.message,
                span: error.span,
            });
        }
        for trait_error in validate_traits_with_imports(
            program,
            &self.imported_traits,
            &self.imported_modules,
        ) {
            self.errors.push(TypeError {
                message: trait_error.message,
                span: trait_error.span,
            });
        }
        self.collect_known_types(program);
        self.known_types.extend(self.imported_types.iter().cloned());
        self.resolve_const_aliases(program);
        self.collect_trait_impls(program);
        self.collect_functions(program, table);
        self.collect_extern_variables(program, table);
        self.collect_global_variables(program, table);
        self.collect_imported_functions(table);
        self.check_c_callback_contracts(program);
        self.collect_bound_trait_sigs(program);
        self.collect_impl_methods(program, table);
        // Bounds of const specializations, once imported impls are known too.
        // `std.kernel` names more views of a tensor's element, so each invalid
        // element is reported once, where the program first uses it.
        let mut invalid_elements = HashSet::default();
        for obligation in std::mem::take(&mut self.const_obligations) {
            let bounds = self.collect_bounds(Some(&obligation.generics));
            if self.bounds_satisfied(&bounds, &obligation.mapping, None, obligation.span)
                && let Some(span) = obligation.kernel_element
            {
                for element in obligation.mapping.values() {
                    if let Err(reason) = self.check_kernel_data_type(element, &mut Vec::new(), 0)
                        && invalid_elements.insert(element.canonical_key())
                    {
                        self.error(msg::kernel_element(element, &reason), span);
                    }
                }
            }
        }
        self.collect_struct_layouts(program);
        self.compute_params_held_in_place();
        self.check_recursive_value_types(program);
        self.check_packed_fields(program);
        self.check_global_attributes(&program.attributes);
        self.lambdas.symbols = std::mem::take(table);
        for item in &program.items {
            self.check_global_attributes(&item.attributes);
            if let ast::ItemKind::Struct(_) = &item.kind {
                self.check_struct_attributes(&item.attributes);
            }
            if let ast::ItemKind::Function(func) = &item.kind {
                // The functions generated for a `#[kernel]` share its attributes.
                for error in Self::check_function_attributes(&item.attributes) {
                    if !self.errors.contains(&error) {
                        self.errors.push(error);
                    }
                }
                if crate::attributes::is_test_function(&item.attributes) {
                    if !func.parameters.is_empty() {
                        self.errors.push(TypeError {
                            message: msg::test_fn_must_take_no_parameters(&func.name.name),
                            span: func.name.span,
                        });
                    }
                    if let Some(ref ret) = func.return_type {
                        let ret_ty = Type::from_ast(ret);
                        if !matches!(
                            ret_ty,
                            Type::Unit | Type::Primitive(ast::PrimitiveType::Void)
                        ) {
                            self.errors.push(TypeError {
                                message: msg::test_fn_must_return_void(&func.name.name),
                                span: ret.span,
                            });
                        }
                    }
                }
                self.check_function(func);
                self.const_literal_cache.clear();
            }
            if let ast::ItemKind::ExternFunction(_) = &item.kind {
                self.errors
                    .extend(Self::check_function_attributes(&item.attributes));
            }
            if let ast::ItemKind::GlobalVariable(var) = &item.kind {
                self.check_global_variable(program, var);
                self.const_literal_cache.clear();
            }
            if let ast::ItemKind::Impl(impl_item) = &item.kind {
                let self_ty = Type::from_ast(&impl_item.self_type);
                if self.is_inapplicable(impl_item, &self_ty) {
                    continue;
                }
                let mut type_params: HashSet<String> =
                    Self::type_param_names(impl_item.generics.as_ref()).collect();
                type_params.extend(impl_item.implicit_type_params.iter().cloned());
                self.current_impl_generics = impl_item.generics.clone();
                self.check_super_traits(impl_item, &self_ty, &type_params);
                for impl_member in &impl_item.items {
                    match impl_member {
                        ast::ImplItemKind::Function(func) => {
                            self.errors
                                .extend(Self::check_function_attributes(&func.attributes));
                            self.check_impl_method(impl_item, &self_ty, func, &type_params);
                            self.const_literal_cache.clear();
                        }
                        ast::ImplItemKind::Cast(cast) => {
                            self.check_impl_cast(&self_ty, cast, &type_params);
                            self.const_literal_cache.clear();
                        }
                        _ => {}
                    }
                }
            }
        }
        *table = std::mem::take(&mut self.lambdas.symbols);
        // Checking a concrete instantiation can resolve a method the generic
        // body only knew through a bound (`v.echo(5)` on `T{Echo}`). Those
        // requests used to be discarded, so codegen never saw `S.echo<i32>`
        // (#198). Drain them to a fixpoint, once each.
        // Each request can lead to a deeper type (`W<W<S>>` from `W<S>`), which
        // the seen-set never stops. The lineage stops it, as in monomorphization.
        let found = std::mem::take(&mut self.monomorph_requests);
        let mut pending: std::collections::VecDeque<_> = found.into_iter().map(|request| (None, request)).collect();
        let mut requests = Vec::new();
        let mut seen = HashSet::default();
        let mut lineage = Lineage::default();
        while let Some((caller, request)) = pending.pop_front() {
            if !seen.insert(Self::monomorph_request_key(&request)) {
                continue;
            }
            let instance = match lineage.add(caller.as_deref(), &request) {
                Ok(instance) => instance,
                Err(message) => {
                    self.errors.push(TypeError { message, span: request.call_span() });
                    break;
                }
            };
            match &request {
                MonomorphRequest::Function {
                    source,
                    mapping,
                    call_span,
                    ..
                } => {
                    let key = Self::free_fn_key(source);
                    self.check_implicit_guards(&key, mapping, *call_span);
                    self.check_implicit_method_guards(&key, mapping, *call_span);
                }
                MonomorphRequest::ImplMethod {
                    impl_item,
                    method,
                    mapping,
                    call_span,
                    ..
                } => {
                    let key = method_declaration(impl_item, method);
                    self.check_implicit_guards(&key, mapping, *call_span);
                    self.check_implicit_method_guards(&key, mapping, *call_span);
                }
            }
            requests.push(request);
            let found = std::mem::take(&mut self.monomorph_requests);
            pending.extend(found.into_iter().map(|request| (Some(instance.clone()), request)));
        }
        (std::mem::take(&mut self.errors), requests)
    }

    /// Consume inferred `let` bindings for post-typeck AST materialization.
    pub fn take_inferred_lets(&mut self) -> HashMap<CallSiteKey, (Type, Span)> {
        std::mem::take(&mut self.inferred_lets)
    }

    /// Consume what checking decided to spell out in the AST.
    pub fn take_rewrites(&mut self) -> Rewrites {
        Rewrites {
            casts: std::mem::take(&mut self.implicit_casts),
            loops: std::mem::take(&mut self.resolved_iter_types),
            constructors: std::mem::take(&mut self.bare_constructors),
            type_arguments: std::mem::take(&mut self.call_type_arguments),
        }
    }

    pub fn type_context(&self) -> &TypeContext {
        &self.type_ctx
    }

    pub fn resolved_callables(&self) -> &HashMap<CallSiteKey, ResolvedCallable> {
        &self.resolved_callables
    }

    pub fn consuming_method_calls(&self) -> &HashMap<MethodCallKey, bool> {
        &self.consuming_method_calls
    }

    pub fn indexed_elements(&self) -> &HashMap<CallSiteKey, (ast::Type, ast::Type)> {
        &self.indexed_elements
    }

    pub fn field_rvalue_types(&self) -> &HashMap<CallSiteKey, ast::Type> {
        &self.field_rvalue_types
    }

    pub fn scrutinee_types(&self) -> &HashMap<ScrutineeKey, ast::Type> {
        &self.scrutinee_types
    }

    fn ingest_module(&mut self, index: usize, module: &ModuleArtifact) {
        if !self
            .imported_source_hashes
            .insert(module.source_hash_fnv1a64)
        {
            return;
        }
        for export in &module.exports {
            match export.kind {
                ExportKind::Function => self.ingest_function(export),
                ExportKind::Struct => self.ingest_struct(index, export),
                ExportKind::Enum => self.ingest_enum(index, export),
                ExportKind::Trait => {
                    self.imported_traits.insert(export.name.clone());
                }
                ExportKind::Constant | ExportKind::Global => {
                    if let Some(Ok(ty)) = export.type_key.as_deref().map(Type::from_canonical_key) {
                        self.global_variables.insert(export.name.clone(), ty);
                    }
                }
                ExportKind::TypeAlias => {
                    if let Some(Ok(ty)) = export.type_key.as_deref().map(ast_type_from_canonical_key) {
                        self.type_aliases.insert(export.name.clone(), ty);
                    }
                }
            }
        }
    }

    /// Registers an imported signature, and for `Owner::name` also the method.
    /// The source of each is a signature-only placeholder: the params/return
    /// must be carried so monomorphizing the imported generic function yields a
    /// correctly-typed mangled instance (identity__i64). The body stays empty;
    /// codegen emits an external declaration.
    fn ingest_function(&mut self, export: &ModuleExport) {
        let Ok((params, return_type)) =
            crate::types::parse_canonical_function_signature(&export.signature)
        else {
            return;
        };
        self.imported_functions
            .entry(export.name.clone())
            .or_default()
            .push(FunctionSig {
                params: params.clone(),
                return_type: return_type.clone(),
                type_params: export.type_params.clone(),
                bounds: Vec::new(),
                source: std::sync::Arc::new(ast::FunctionItem {
                    name: synthetic_identifier(export.name.clone()),
                    generics: synthetic_generics(&export.type_params),
                    is_variadic: export.is_variadic,
                    parameters: placeholder_parameters(&params),
                    return_type: placeholder_return(&return_type),
                    body: placeholder_body(),
                }),
                is_variadic: export.is_variadic,
                is_imported: true,
                visibility: ast::Visibility::Public,
                declaring_files: Vec::new(),
            });

        let Some((owner_name, method_name)) = export.name.split_once("::") else {
            return;
        };
        let owner_ty = Type::from_canonical_key(owner_name).unwrap_or_else(|_| Type::Named {
            path: vec![owner_name.to_string()],
            generics: Vec::new(),
        });
        if crate::mangling::is_cast_method(method_name) {
            self.casts.push(UserCast {
                type_params: export.type_params.clone(),
                from: owner_ty,
                to: return_type,
                bounds: Vec::new(),
            });
            return;
        }
        let owner_key = self.method_key(&owner_ty);
        let method_sig = MethodSig {
            type_params: export.type_params.clone(),
            owner: owner_ty.clone(),
            bounds: Vec::new(),
            source_impl: std::sync::Arc::new(ast::ImplItem {
                generics: None,
                trait_ref: export.impl_trait.as_ref().map(|name| ast::TraitRef {
                    path: vec![synthetic_identifier(name.clone())],
                    generics: (!export.impl_trait_args.is_empty()).then(|| {
                        export
                            .impl_trait_args
                            .iter()
                            .filter_map(|key| Type::from_canonical_key(key).ok().map(|ty| ty.to_ast()))
                            .collect()
                    }),
                    assoc_bindings: Vec::new(),
                    span: Span::default(),
                }),
                self_type: owner_ty.to_ast(),
                items: Vec::new(),
                implicit_type_params: Vec::new(),
            }),
            source_method: std::sync::Arc::new(ast::ImplFunction {
                name: synthetic_identifier(method_name.to_string()),
                generics: None,
                is_variadic: export.is_variadic,
                parameters: placeholder_parameters(&params),
                method_kind: Self::imported_method_kind(params.first(), &owner_ty),
                visibility: ast::Visibility::Public,
                return_type: placeholder_return(&return_type),
                body: placeholder_body(),
                attributes: Vec::new(),
                body_bounds: Vec::new(),
                span: Span::default(),
            }),
            params,
            return_type,
        };
        let symbol_id = (self.method_symbols.len() + 100_000 + self.methods.len()) as u64;
        self.method_symbols.insert(symbol_id, method_sig);
        self.methods
            .entry((owner_key, method_name.to_string()))
            .or_default()
            .push(symbol_id);
    }

    /// A receiver is a first parameter naming the owner itself (by value,
    /// pointer, or reference) — any other first parameter makes this a static
    /// method, even when it is a pointer (e.g. `Terminal.new(BufWriter*, ...)`).
    /// The owner is compared first, because a pointer owner such as `impl S*`
    /// takes `self` by value as `S*`.
    fn imported_method_kind(first: Option<&Type>, owner: &Type) -> ast::MethodKind {
        match first {
            Some(first) if first == owner => ast::MethodKind::InstanceValue,
            Some(
                Type::Pointer { inner, is_mutable, .. } | Type::Reference { inner, is_mutable },
            ) if **inner == *owner => ast::MethodKind::InstancePointer {
                is_mutable: *is_mutable,
            },
            _ => ast::MethodKind::Static,
        }
    }

    fn ingest_struct(&mut self, module: usize, export: &ModuleExport) {
        self.imported_types.insert(export.name.clone());
        let fields: HashMap<_, _> = export
            .fields
            .iter()
            .filter_map(|field| {
                let ty = Type::from_canonical_key(&field.type_key).ok()?;
                Some((field.name.clone(), ty))
            })
            .collect();
        // Register only a complete definition; an empty struct is one.
        if fields.len() == export.fields.len() {
            let private_fields = export
                .fields
                .iter()
                .filter(|field| field.is_private)
                .map(|field| (field.name.clone(), None))
                .collect();
            self.struct_defs.insert(
                export.name.clone(),
                StructDef {
                    type_params: export.type_params.clone(),
                    field_order: export.fields.iter().map(|f| f.name.clone()).collect(),
                    fields,
                    private_fields,
                    thread_safe: export.thread_safe,
                    packed: export.layout.is_some_and(|layout| layout.packed),
                    aligned: export
                        .layout
                        .is_some_and(|layout| layout.declared_align.is_some()),
                    module: Some(module),
                },
            );
        }
        if let Some(layout) = export.layout
            && let (Some(size), Some(align)) = (layout.size, layout.align)
        {
            self.type_ctx.register_named(
                std::slice::from_ref(&export.name),
                TypeLayout::known(size as usize, align as usize),
            );
        }
    }

    fn ingest_enum(&mut self, module: usize, export: &ModuleExport) {
        self.imported_types.insert(export.name.clone());
        let backing_type = export
            .enum_backing_type
            .as_deref()
            .and_then(|text| ast_type_from_canonical_key(text).ok())
            .and_then(|ty| match *ty.kind {
                ast::TypeKind::Primitive(primitive) => Some(primitive),
                _ => None,
            })
            .unwrap_or(ast::PrimitiveType::I32);
        let variants = export
            .enum_variants
            .iter()
            .map(|variant| {
                let payload = variant
                    .payload_types
                    .iter()
                    .map(|key| ast_type_from_canonical_key(key))
                    .collect::<Result<_, _>>()
                    .unwrap_or_default();
                (
                    variant.name.clone(),
                    VariantInfo {
                        payload,
                        value: variant.value,
                    },
                )
            })
            .collect();
        self.register_enum_layout(&export.name, &backing_type);
        self.enum_defs.insert(
            export.name.clone(),
            EnumDef {
                backing_type,
                variants,
                type_params: export.type_params.clone(),
                module: Some(module),
            },
        );
    }

    fn collect_imported_functions(&mut self, table: &mut CompilerSymbolTable) {
        for (name, sigs) in &self.imported_functions {
            for (index, sig) in sigs.iter().enumerate() {
                let symbol_key = format!("imported::{name}::{index}");
                let symbol_id = table.intern(symbol_key.clone());
                self.function_symbols.insert(symbol_id, sig.clone());
                self.functions
                    .entry(name.clone())
                    .or_default()
                    .push(symbol_id);
            }
        }
    }

    fn collect_known_types(&mut self, program: &ast::Program) {
        for item in &program.items {
            match &item.kind {
                ast::ItemKind::TypeAlias(alias) => {
                    self.type_aliases
                        .insert(alias.name.name.clone(), alias.type_def.clone());
                }
                ast::ItemKind::Struct(struct_item) => {
                    self.known_types.insert(struct_item.name.name.clone());
                    let type_params = Self::type_param_names(struct_item.generics.as_ref()).collect();
                    self.generic_defaults
                        .insert(
                            struct_item.name.name.clone(),
                            Self::type_param_defaults(struct_item.generics.as_ref()),
                        );
                    let fields = struct_item
                        .fields
                        .iter()
                        .map(|field| {
                            let ty = Type::from_ast(&field.field_type);
                            self.reject_wasm_extended_float(&ty, field.field_type.span);
                            (field.name.name.clone(), ty)
                        })
                        .collect::<HashMap<_, _>>();
                    let attributes = crate::types::parse_struct_attributes(&item.attributes);
                    let has = |test: fn(&crate::types::StructAttributes) -> bool| {
                        attributes.as_ref().is_ok_and(test)
                    };
                    let private_fields = struct_item
                        .fields
                        .iter()
                        .filter(|field| matches!(field.visibility, ast::Visibility::Private))
                        .map(|field| (field.name.name.clone(), Some(field.name.span.file)))
                        .collect();
                    self.struct_defs.insert(
                        struct_item.name.name.clone(),
                        StructDef {
                            type_params,
                            field_order: struct_item
                                .fields
                                .iter()
                                .map(|field| field.name.name.clone())
                                .collect(),
                            fields,
                            private_fields,
                            thread_safe: has(|attributes| attributes.safe),
                            packed: has(|attributes| attributes.packed),
                            aligned: has(|attributes| attributes.align.is_some()),
                            module: None,
                        },
                    );
                }
                ast::ItemKind::Enum(enum_item) => {
                    self.generic_defaults
                        .insert(enum_item.name.name.clone(), Self::type_param_defaults(enum_item.generics.as_ref()));
                    self.known_types.insert(enum_item.name.name.clone());
                    if let Some(enum_def) = self.build_enum_def(enum_item) {
                        self.register_enum_layout(&enum_item.name.name, &enum_def.backing_type);
                        self.enum_defs.insert(enum_item.name.name.clone(), enum_def);
                    }
                }
                _ => {}
            }
        }
    }

    fn collect_trait_impls(&mut self, program: &ast::Program) {
        for export in self.imported_modules.iter().flat_map(|module| &module.exports) {
            if export.is_trait() && export.is_alias {
                // Keys this compiler wrote always parse; an alias with one
                // that does not is not read as an alias at all.
                let supers: Result<Vec<_>, String> = export
                    .super_traits
                    .iter()
                    .map(|super_ref| {
                        let args = super_ref
                            .generics
                            .iter()
                            .map(|key| Type::from_canonical_key(key))
                            .collect::<Result<_, _>>()?;
                        Ok((super_ref.name.clone(), args))
                    })
                    .collect();
                if let Ok(supers) = supers {
                    self.trait_aliases
                        .insert(export.name.clone(), (export.type_params.clone(), supers));
                }
            }
        }
        for item in &program.items {
            let ast::ItemKind::Trait(trait_item) = &item.kind else {
                continue;
            };
            if trait_item.is_alias {
                let params = Self::type_param_names(trait_item.generics.as_ref()).collect();
                let supers = trait_item
                    .super_traits
                    .iter()
                    .filter_map(|bound| {
                        let name = bound.trait_ref.path.last()?.name.clone();
                        let args = bound
                            .trait_ref
                            .generics
                            .iter()
                            .flatten()
                            .map(Type::from_ast)
                            .collect();
                        Some((name, args))
                    })
                    .collect();
                self.trait_aliases
                    .insert(trait_item.name.name.clone(), (params, supers));
            }
        }
        for item in &program.items {
            let ast::ItemKind::Impl(impl_item) = &item.kind else {
                continue;
            };
            self.collect_trait_impl(impl_item);
        }
    }

    fn collect_trait_impl(&mut self, impl_item: &ast::ImplItem) {
        let Some(trait_ref) = &impl_item.trait_ref else {
            return;
        };
        let name = trait_ref
            .path
            .last()
            .map(|id| id.name.clone())
            .unwrap_or_default();
        if name.is_empty() {
            return;
        }
        // An impl of a trait alias is reported by the trait checker.
        if self.trait_aliases.contains_key(&name) {
            return;
        }
        let self_ty = Type::from_ast(&impl_item.self_type);
        let params = Self::impl_type_parameters(impl_item);
        let mut bounds = self.collect_bounds(impl_item.generics.as_ref());
        let mut fixed = HashMap::default();
        if let Some(condition) = self.const_condition(impl_item, &self_ty) {
            bounds.extend(self.collect_bounds(Some(&condition.obligation.generics)));
            fixed = condition.obligation.mapping.clone();
        }
        let implementation = TraitImpl {
            owner: self_ty,
            params,
            args: trait_ref
                .generics
                .as_deref()
                .unwrap_or_default()
                .iter()
                .map(Type::from_ast)
                .collect(),
            bounds,
            fixed,
            associated: impl_item
                .items
                .iter()
                .filter_map(|member| match member {
                    ast::ImplItemKind::AssociatedType(assoc) => {
                        Some((assoc.name.name.clone(), Type::from_ast(&assoc.type_def)))
                    }
                    _ => None,
                })
                .collect(),
        };
        self.source_trait_impls
            .entry(name.clone())
            .or_default()
            .push(implementation);
        // Record the Drop-owner base name for generic templates too.
        // Only a struct or enum is a known type here; a type parameter
        // (`impl<T> Drop for T`) or a trait is not.
        if name == "Drop" {
            match impl_item.self_type.kind.as_ref() {
                ast::TypeKind::Named(named)
                    if self.known_types.contains(&named.path[0].name) =>
                {
                    self.drop_owner_bases.insert(named.path[0].name.clone());
                }
                _ => self.error(
                    msg::drop_needs_named_type(&Type::from_ast(&impl_item.self_type).to_string()),
                    impl_item.self_type.span,
                ),
            }
            let drop_methods: Vec<&ast::ImplFunction> = impl_item
                .items
                .iter()
                .filter_map(|item| match item {
                    ast::ImplItemKind::Function(func) if func.name.name == "drop" => Some(func.as_ref()),
                    _ => None,
                })
                .collect();
            if drop_methods.is_empty() {
                self.error(msg::DROP_SIGNATURE, impl_item.self_type.span);
            } else {
                for func in drop_methods {
                    let returns_void = func.return_type.as_ref().is_none_or(|ret| {
                        matches!(ret.kind.as_ref(), ast::TypeKind::Primitive(ast::PrimitiveType::Void))
                    });
                    let valid = matches!(
                        func.method_kind,
                        ast::MethodKind::InstancePointer { is_mutable: true }
                    ) && func.parameters.len() == 1
                        && !func.is_variadic
                        && func.generics.is_none()
                        && returns_void;
                    if !valid {
                        self.error(msg::DROP_SIGNATURE, func.name.span);
                    }
                }
            }
        }
    }

    /// The bounds a const specialization of `impl_item` at `self_ty` kept.
    fn const_condition(
        &self,
        impl_item: &ast::ImplItem,
        self_ty: &Type,
    ) -> Option<&super::const_generics::Condition> {
        self.const_conditions.iter().find(|condition| {
            condition.obligation.span == impl_item.self_type.span && condition.owner == *self_ty
        })
    }

    /// Const lowering runs before type aliases are resolved, so its owners
    /// and bindings can still name an alias the program no longer uses.
    fn resolve_const_aliases(&mut self, program: &ast::Program) {
        let aliases = aliases::declared_aliases(program, &self.imported_modules);
        if aliases.is_empty() {
            return;
        }
        let resolve = |ty: &mut Type| {
            let mut resolved = ty.to_ast();
            Self::resolve_type_aliases_in_type(&mut resolved, &aliases);
            *ty = Type::from_ast(&resolved);
        };
        // Bounds are compared with impls whose trait arguments are expanded.
        let resolve_obligation = |obligation: &mut super::const_generics::Obligation| {
            obligation.mapping.values_mut().for_each(&resolve);
            aliases::expand_generics(&mut obligation.generics, &aliases);
        };
        for condition in &mut self.const_conditions {
            resolve(&mut condition.owner);
            resolve_obligation(&mut condition.obligation);
            condition.obligations.iter_mut().for_each(&resolve_obligation);
        }
        self.const_obligations.iter_mut().for_each(&resolve_obligation);
    }

    fn is_inapplicable(&self, impl_item: &ast::ImplItem, self_ty: &Type) -> bool {
        self.inapplicable_impls
            .iter()
            .any(|(span, owner)| *span == impl_item.self_type.span && owner == self_ty)
    }

    /// Removes the const specializations whose bounds failed, so no later
    /// pass sees a body that was never checked.
    pub fn drop_inapplicable_impls(&self, program: &mut ast::Program) {
        if self.inapplicable_impls.is_empty() {
            return;
        }
        program.items.retain(|item| match &item.kind {
            ast::ItemKind::Impl(impl_item) => {
                !self.is_inapplicable(impl_item, &Type::from_ast(&impl_item.self_type))
            }
            _ => true,
        });
    }

    /// Lifetime parameters occupy no type-argument slot (erased at use sites).
    fn type_param_defaults(generics: Option<&ast::Generics>) -> Vec<Option<ast::Type>> {
        generics
            .into_iter()
            .flat_map(|generics| &generics.params)
            .filter_map(|param| match param {
                ast::GenericParam::Type(param) => Some(param.default.clone()),
                ast::GenericParam::Lifetime(_) | ast::GenericParam::Const { .. } => None,
            })
            .collect()
    }

    fn impl_type_parameters(impl_item: &ast::ImplItem) -> Vec<String> {
        let explicit: Vec<_> = Self::type_param_names(impl_item.generics.as_ref()).collect();
        if explicit.is_empty() {
            impl_item.implicit_type_params.clone()
        } else {
            explicit
        }
    }

    /// True if `ty` owns resources (base implements Drop). TODO(Phase 5): centralize via `type_properties::{is_copy,needs_drop}`.
    fn type_has_drop_impl(&self, ty: &ast::Type) -> bool {
        match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => {
                // Base-name check only: concrete payloads whose type (or a
                // type parameter resolving to a known owner) implements
                // Drop. Bare type parameters are deliberately NOT treated as
                // owned here — a concrete enum impl like `impl
                // Result<i64, Error>` still shows the generic `T` payload, so
                // flagging it would be a false positive; generic-template
                // constructions are enforced at their instantiation sites
                // (the std template bodies already use `move`).
                named.path.len() == 1 && self.drop_owner_bases.contains(&named.path[0].name)
            }
            ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_) => false,
            ast::TypeKind::Array(array) => self.type_has_drop_impl(&array.element_type),
            ast::TypeKind::Tuple(types) => types.iter().any(|t| self.type_has_drop_impl(t)),
            _ => false,
        }
    }

    fn check_function_attributes(attributes: &[ast::Attribute]) -> Vec<TypeError> {
        use ast::AttributeArg as Arg;
        use ast::Literal::String as Text;
        attributes
            .iter()
            .filter_map(|attr| {
                let message = match (attr.name.name.as_str(), attr.args.as_slice()) {
                    ("link_name", [Arg::Literal(Text(s))]) if s.is_empty() => {
                        "#[link_name] requires a non-empty string".to_string()
                    }
                    ("link_name", [Arg::Literal(Text(_))]) => return None,
                    ("link_name", [_]) => "#[link_name] requires a string literal".to_string(),
                    ("link_name", _) => msg::LINK_NAME_EXPECTS_ONE.to_string(),
                    ("inline", []) => return None,
                    ("inline", [Arg::Identifier(id)]) if id.name == "always" => return None,
                    ("inline", _) => msg::INLINE_ONLY_ALWAYS.to_string(),
                    ("target_feature", [Arg::Literal(Text(name))]) => {
                        if crate::attributes::llvm_target_feature(name).is_some() {
                            return None;
                        }
                        msg::unknown_target_feature(name)
                    }
                    ("target_feature", [_]) => msg::TARGET_FEATURE_STRING_LITERAL.to_string(),
                    ("target_feature", _) => msg::TARGET_FEATURE_EXACTLY_ONE.to_string(),
                    ("test", [_, ..]) => msg::TEST_TAKES_NO_ARGUMENTS.to_string(),
                    _ => return None,
                };
                Some(TypeError { message, span: attr.span })
            })
            .collect()
    }

    pub(crate) fn type_param_names(generics: Option<&ast::Generics>) -> impl Iterator<Item = String> + '_ {
        generics.into_iter().flat_map(|generics| &generics.params).filter_map(|param| match param {
            ast::GenericParam::Type(param) => Some(param.name.name.clone()),
            _ => None,
        })
    }

    fn check_function(&mut self, func: &ast::FunctionItem) {
        self.current_type_params = Self::type_param_names(func.generics.as_ref()).collect();
        self.set_current_bounds(&self.current_type_params.clone(), &[func.generics.as_ref()]);
        let return_type = func.return_type.as_ref();
        self.check_body(&func.parameters, return_type, &func.body, None);
        self.store_implicit_requirements(Self::free_fn_key(func));
        self.end_body();
    }

    fn check_impl_method(&mut self, impl_item: &ast::ImplItem, self_ty: &Type, func: &ast::ImplFunction,
                         impl_type_params: &HashSet<String>) {
        self.check_built_in_conflict(self_ty, &func.name);
        self.current_type_params = impl_type_params.clone();
        self.current_type_params.extend(Self::type_param_names(func.generics.as_ref()));
        let impl_generics = self.current_impl_generics.clone();
        self.set_current_bounds(
            &self.current_type_params.clone(),
            &[impl_generics.as_ref(), func.generics.as_ref()],
        );
        self.add_body_bounds(&func.body_bounds);
        let return_type = func.return_type.as_ref();
        self.check_body(&func.parameters, return_type, &func.body, Some(self_ty));
        self.store_implicit_requirements(method_declaration(impl_item, func));
        self.end_body();
    }

    fn check_impl_cast(&mut self, self_ty: &Type, cast: &ast::ImplCast,
                       impl_type_params: &HashSet<String>) {
        let operand = match cast.parameters.as_slice() {
            [operand] => self.substitute_self_type(&Type::from_ast(&operand.param_type), self_ty),
            _ => Type::Unknown,
        };
        if operand != *self_ty {
            self.error(msg::cast_operand_mismatch(self_ty), cast.span);
        }
        self.current_type_params = impl_type_params.clone();
        let impl_generics = self.current_impl_generics.clone();
        self.set_current_bounds(impl_type_params, &[impl_generics.as_ref()]);
        self.check_body(&cast.parameters, Some(&cast.target_type), &cast.body, Some(self_ty));
        self.end_body();
    }

    fn end_body(&mut self) {
        self.current_type_params.clear();
        self.current_bounds.clear();
    }

    /// Checks one function, method or cast body with its parameters bound.
    /// `self_ty` is what `Self` names inside an impl.
    fn check_body(
        &mut self,
        parameters: &[ast::Parameter],
        return_type: Option<&ast::Type>,
        body: &ast::Block,
        self_ty: Option<&Type>,
    ) {
        self.current_function = Some(crate::semantic::init_plan::FunctionId::for_body(
            parameters,
            return_type,
            body,
        ));
        self.current_implicit_reqs = Vec::new();
        self.current_implicit_method_reqs = Vec::new();
        let resolve = |checker: &Self, source: &ast::Type| match self_ty {
            Some(self_ty) => checker.substitute_self_type(&Type::from_ast(source), self_ty),
            None => Type::from_ast(source),
        };
        let resolved_return = return_type.map(|source| resolve(self, source));
        if let (Some(source), Some(ty)) = (return_type, &resolved_return) {
            self.reject_wasm_extended_float(ty, source.span);
        }
        self.current_return = Some(resolved_return.unwrap_or(Type::Unit));

        self.push_scope();
        for param in parameters {
            let mut param_type = resolve(self, &param.param_type);
            if param.is_variadic {
                param_type = Type::Slice {
                    element: Box::new(param_type),
                };
            }
            self.reject_plain_void_value_type(&param_type, param.param_type.span);
            self.reject_wasm_extended_float(&param_type, param.param_type.span);
            self.bind(&param.name.name, param_type, param.is_mutable, param.span);
        }
        self.check_block(body);
        self.pop_scope();
        self.current_return = None;
    }

    fn check_block(&mut self, block: &ast::Block) {
        self.push_scope();
        for stmt in &block.statements {
            self.check_statement(stmt);
        }
        self.pop_scope();
    }

    fn block_diverges(block: &ast::Block) -> bool {
        block.statements.iter().any(Self::stmt_diverges)
    }

    fn stmt_diverges(stmt: &ast::Statement) -> bool {
        match &stmt.kind {
            ast::StatementKind::Return(_)
            | ast::StatementKind::Break(_)
            | ast::StatementKind::Continue => true,
            ast::StatementKind::Block(block) => Self::block_diverges(block),
            ast::StatementKind::Expression(expr) => match expr.kind.as_ref() {
                ast::ExpressionKind::If {
                    then_branch,
                    else_branch: Some(else_branch),
                    ..
                } => Self::block_diverges(then_branch) && Self::block_diverges(else_branch),
                ast::ExpressionKind::Block(block) => Self::block_diverges(block),
                _ => false,
            },
            _ => false,
        }
    }

    /// Checks a `match` arm. Later arms take the first arm's type, so integer
    /// literals widen to it instead of defaulting to i32.
    fn check_match_arm_body(
        &mut self,
        body: &ast::Expression,
        earlier: &[Type],
        expected: Option<&Type>,
    ) -> Type {
        if expected == Some(&Type::Unit) {
            return self.check_discarded(body);
        }
        let first = earlier.iter().find(|ty| **ty != Type::Never);
        self.check_expr(body, first.or(expected))
    }

    /// Checks an expression whose value nobody reads. Its arms and branches
    /// need not agree, which the `Unit` context tells a `match` or block.
    fn check_discarded(&mut self, expr: &ast::Expression) -> Type {
        let branches = matches!(
            expr.kind.as_ref(),
            ast::ExpressionKind::Match { .. } | ast::ExpressionKind::Block(_)
        );
        let ty = self.check_expr(expr, branches.then_some(&Type::Unit));
        // Blocks check their own tail. An assignment stores the value even
        // though its expression has the type of the destination.
        if !branches
            && matches!(&ty, Type::Named { path, .. } if path == &["Result"])
            && !self.is_current_type_param(&ty)
            && !matches!(expr.kind.as_ref(), ast::ExpressionKind::Binary { operator, .. } if operator.is_assignment())
        {
            self.error(msg::IGNORED_RESULT, expr.span);
        }
        ty
    }

    fn unify_match_arms(
        &mut self,
        types: &[Type],
        arms: &[ast::MatchArm],
        expected: Option<&Type>,
    ) -> Type {
        let Some(first) = types.iter().find(|ty| **ty != Type::Never) else {
            return Type::Never;
        };
        if expected == Some(&Type::Unit) {
            return Type::Unit;
        }
        for (index, ty) in types.iter().enumerate().skip(1) {
            if ty != &Type::Never && ty != first && !Self::void_compatible(first, ty) {
                self.error(
                    format!("match arm {} has type {ty}, expected {first}", index + 1),
                    arms[index].span,
                );
            }
        }
        first.clone()
    }

    fn check_block_value(&mut self, block: &ast::Block, expected: Option<&Type>) -> Type {
        if block.statements.is_empty() {
            return Type::Unit;
        }
        self.push_scope();
        for stmt in &block.statements[..block.statements.len() - 1] {
            self.check_statement(stmt);
        }
        let last = &block.statements[block.statements.len() - 1];
        let ty = match &last.kind {
            ast::StatementKind::Expression(expr) => {
                let expr_ty = match expected {
                    Some(Type::Unit) => self.check_discarded(expr),
                    _ => self.check_expr(expr, expected),
                };
                if Self::stmt_diverges(last) {
                    Type::Never
                } else {
                    expr_ty
                }
            }
            // Diverging statements — control flow never reaches the merge point.
            ast::StatementKind::Return(_)
            | ast::StatementKind::Break(_)
            | ast::StatementKind::Continue => {
                self.check_statement(last);
                Type::Never
            }
            _ => {
                self.check_statement(last);
                if Self::stmt_diverges(last) {
                    Type::Never
                } else {
                    Type::Unit
                }
            }
        };
        self.pop_scope();
        ty
    }

    /// Builtin macros read some operands at compile time without checking
    /// them as values: a format string, or the type in `@size(T)`. Those
    /// still get their type recorded (#179).
    fn record_macro_operand_types(&mut self, args: &[ast::MacroArg]) {
        for arg in args {
            let ast::MacroArg::Expression(operand) = arg else {
                continue;
            };
            if operand.ty.is_set() {
                continue;
            }
            match operand.kind.as_ref() {
                ast::ExpressionKind::Literal(ast::Literal::String(_)) => {
                    set_expression_type(operand, Type::Primitive(ast::PrimitiveType::Str));
                }
                // `@size(T)` names a type. Inside a generic body `T` is a
                // type parameter: record it as written, and monomorphization
                // substitutes it like every other recorded type.
                ast::ExpressionKind::TypeName(named) => match self.type_from_ast(named) {
                    Type::Unknown => operand.ty.set(named.clone()),
                    ty => set_expression_type(operand, ty),
                },
                ast::ExpressionKind::Identifier(name) if self.lookup_type(&name.name).is_none() => {
                    let named = ast::Type {
                        kind: Box::new(ast::TypeKind::Named(ast::NamedType {
                            path: vec![name.clone()],
                            generics: None,
                        })),
                        span: operand.span,
                    };
                    match self.type_from_ast(&named) {
                        Type::Unknown => {}
                        ty => set_expression_type(operand, ty),
                    }
                }
                // `@size(x)` with a local `x` measures the local's type.
                ast::ExpressionKind::Identifier(name) => {
                    if let Some(ty) = self.lookup_type(&name.name) {
                        set_expression_type(operand, ty);
                    }
                }
                _ => {}
            }
        }
    }

    /// Checks a `let` binding. `span` is the statement's span (the key of an
    /// inferred binding). The `for` loop's initializer comes here directly,
    /// so its expressions keep their resolved types (#179).
    fn check_let(&mut self, let_stmt: &ast::LetStatement, span: Span) {
        // Two binding forms:
        // - `T x = expr;`  — declared type comes from the annotation.
        // - `let x = expr;` — inferred binding: the declared type is
        //   taken from the initializer and materialized into the AST
        //   after type checking (see populate_inferred_let_types).
        if let Some(annotation) = &let_stmt.type_annotation {
            let declared = self.type_from_ast(annotation);
            self.reject_plain_void_value_type(&declared, annotation.span);
            self.reject_wasm_extended_float(&declared, annotation.span);

            if let Some(init) = &let_stmt.initializer {
                let init_type = self.check_expr(init, Some(&declared));
                self.record_implicit_cast(init, &init_type, &declared);
                if !self.lambdas.frames.is_empty() && !self.type_is_copy(&init_type) {
                    self.consume_capture(init);
                }
                if !self.is_assignable(&declared, &init_type)
                    && !self.is_implicitly_castable(&init_type, &declared)
                {
                    self.error(
                        msg::type_mismatch(&declared, &init_type)
                            + &self.lossy_conversion_note(&init_type, &declared),
                        init.span,
                    );
                }
            }

            self.bind_let_pattern(let_stmt, declared);
        } else {
            let Some(init) = &let_stmt.initializer else {
                self.error(msg::INFERRED_LET_NEEDS_INITIALIZER, span);
                return;
            };
            let inferred = self.check_expr(init, None);
            if !self.lambdas.frames.is_empty() && !self.type_is_copy(&inferred) {
                self.consume_capture(init);
            }
            if Self::is_void_like(&inferred) {
                self.error(msg::VOID_FUNC_CANNOT_RETURN_VALUE, init.span);
                return;
            }
            self.inferred_lets.insert(
                site_key(span),
                (inferred.clone(), let_stmt.pattern.span),
            );
            let is_borrow = matches!(inferred, Type::Pointer { .. }) && self.raw_pointer(init).is_none();
            self.bind_let_pattern(let_stmt, inferred);
            if let ast::PatternKind::Identifier(name) = &let_stmt.pattern.kind
                && let Some(scope) = self.borrowed_vars.last_mut().filter(|_| is_borrow)
            {
                scope.insert(name.name.clone());
            }
        }
    }

    fn check_statement(&mut self, stmt: &ast::Statement) {
        match &stmt.kind {
            ast::StatementKind::Block(block) => {
                // A `lock` block on a value that is not shared gets one error
                // naming the fix, not errors from its lowered body.
                if let Some(place) = lock_block_place(block) {
                    let before = self.errors.len();
                    let place_type = self.check_expr(place, None);
                    // `.lock()` reaches a Mutex through a reference or a pointer.
                    let value_type = match &place_type {
                        Type::Reference { inner, .. } | Type::Pointer { inner, .. } => inner.as_ref(),
                        other => other,
                    };
                    if !is_mutex_type(value_type) {
                        if !matches!(value_type, Type::Unknown) {
                            let place_name = place_text(place)
                                .map_or_else(|| "this value".to_string(), |text| format!("`{text}`"));
                            self.error(msg::lock_needs_shared(&place_name, value_type), place.span);
                        }
                        return;
                    }
                    // check_block checks the place again.
                    self.errors.truncate(before);
                }
                self.check_block(block)
            }
            ast::StatementKind::Let(let_stmt) => self.check_let(let_stmt, stmt.span),
            ast::StatementKind::Expression(expr) => {
                self.check_discarded(expr);
            }
            ast::StatementKind::Return(value) => {
                if self.defer_depth > 0 {
                    self.error(msg::RETURN_NOT_ALLOWED_IN_DEFER, stmt.span);
                }
                if !self.lambdas.frames.is_empty() {
                    let expected = self.current_return.clone();
                    let found = value.as_ref().map(|value| {
                        let found = self.check_expr(value, expected.as_ref());
                        let found = if expected.is_none() { lambda::as_reference(value, found) } else { found };
                        // Without an expected type, the first `return` decides.
                        let first = self.lambdas.frames.last().and_then(|frame| frame.returns.first());
                        if let Some(result) = expected.clone().or_else(|| first.cloned()) {
                            self.record_implicit_cast(value, &found, &result);
                        }
                        if !self.type_is_copy(&found) {
                            self.consume_capture(value);
                        }
                        found
                    }).unwrap_or(Type::Unit);
                    if let Some(frame) = self.lambdas.frames.last_mut() {
                        frame.returns.push(found);
                    }
                    return;
                }
                let expected = self.current_return.clone().unwrap_or(Type::Unit);
                match value {
                    Some(expr) => {
                        let found = self.check_expr(expr, Some(&expected));
                        self.record_implicit_cast(expr, &found, &expected);
                        if Self::is_void_like(&expected) {
                            self.error(msg::VOID_FUNC_CANNOT_RETURN_VALUE, expr.span);
                        } else if !self.is_assignable(&expected, &found)
                            && !self.is_implicitly_castable(&found, &expected)
                        {
                            self.error(
                                msg::return_type_mismatch(&expected, &found)
                                    + &self.lossy_conversion_note(&found, &expected),
                                expr.span,
                            );
                        }
                    }
                    None => {
                        if !Self::is_void_like(&expected) {
                            self.error(msg::return_type_mismatch_unit(&expected), stmt.span);
                        }
                    }
                }
            }
            ast::StatementKind::Break(value) => {
                self.check_loop_control("break", stmt.span);
                if let Some(expr) = value {
                    self.check_expr(expr, None);
                    self.error(
                        "break cannot take a value; loops in Silver do not produce values"
                            .to_string(),
                        expr.span,
                    );
                }
            }
            ast::StatementKind::Continue => {
                self.check_loop_control("continue", stmt.span);
            }
            ast::StatementKind::Defer(inner) => {
                self.defer_depth += 1;
                let outer_loops = std::mem::replace(&mut self.loop_depth, 0);
                self.check_statement(inner);
                self.loop_depth = outer_loops;
                self.defer_depth -= 1;
            }
        }
    }

    /// `break` and `continue` need a loop, and a `defer` body cannot leave one
    /// that is around it.
    fn check_loop_control(&mut self, keyword: &str, span: Span) {
        if self.loop_depth > 0 {
            return;
        }
        let message = if self.defer_depth > 0 {
            msg::loop_control_in_defer(keyword)
        } else {
            msg::loop_control_outside_loop(keyword)
        };
        self.error(message, span);
    }

    fn check_loop_body(&mut self, body: &ast::Block) {
        self.loop_depth += 1;
        self.check_block(body);
        self.loop_depth -= 1;
    }

    /// Reports a char literal whose code point the expected integer type
    /// cannot hold, and gives that type.
    fn char_misfit(
        &mut self,
        literal: char,
        is_negated: bool,
        expected: Option<&Type>,
        span: Span,
    ) -> Option<Type> {
        let ty = expected?;
        let Type::Primitive(prim) = ty else { return None };
        let value = i128::from(u32::from(literal)) * if is_negated { -1 } else { 1 };
        if Self::integer_layout(prim).is_none() || Self::const_value_fits(prim, value) {
            return None;
        }
        self.error(msg::char_literal_does_not_fit(literal, value, ty), span);
        Some(ty.clone())
    }

    /// Bind an identifier or tuple let pattern to its declared (or inferred) type:
    /// registers the local(s), static/volatile qualifiers, and the hover type.
    fn bind_let_pattern(&mut self, let_stmt: &ast::LetStatement, declared: Type) {
        self.bind_pattern(
            &let_stmt.pattern,
            &declared,
            let_stmt.is_mutable,
            let_stmt.is_static,
            let_stmt.is_volatile,
        );
    }

    fn bind_pattern(
        &mut self,
        pattern: &ast::Pattern,
        declared: &Type,
        is_mutable: bool,
        is_static: bool,
        is_volatile: bool,
    ) {
        match &pattern.kind {
            ast::PatternKind::Identifier(ident) => {
                self.bind(&ident.name, declared.clone(), is_mutable, pattern.span);
                if let Some(scope) = self.static_vars.last_mut()
                    && is_static
                {
                    scope.insert(ident.name.clone());
                }
                if let Some(scope) = self.volatile_vars.last_mut()
                    && is_volatile
                {
                    scope.insert(ident.name.clone());
                }
                // Record for hover: variable name gets its declared type
                self.expr_types
                    .insert((pattern.span.start, pattern.span.end), declared.to_string());
            }
            ast::PatternKind::Wildcard => {}
            ast::PatternKind::Tuple(sub_patterns) => match declared {
                Type::Tuple(elem_types) => {
                    if sub_patterns.len() != elem_types.len() {
                        self.error(
                            format!(
                                "cannot unpack tuple of {} elements into {} variables",
                                elem_types.len(),
                                sub_patterns.len()
                            ),
                            pattern.span,
                        );
                        return;
                    }
                    for (sub_pat, elem_ty) in sub_patterns.iter().zip(elem_types.iter()) {
                        self.bind_pattern(sub_pat, elem_ty, is_mutable, is_static, is_volatile);
                    }
                    self.expr_types
                        .insert((pattern.span.start, pattern.span.end), declared.to_string());
                }
                _ => {
                    self.error(
                        format!(
                            "cannot destructure non-tuple type `{}` with tuple pattern",
                            declared
                        ),
                        pattern.span,
                    );
                }
            },
            _ => {
                self.error(
                    "destructuring pattern is not supported in let statement".to_string(),
                    pattern.span,
                );
            }
        }
    }

    /// If `block` is a lone `if` expression statement (an `else if` arm),
    /// return its parts so the checker can walk the chain iteratively
    /// instead of nesting one frame per arm.
    fn as_else_if_arm(
        else_branch: &Option<ast::Block>,
    ) -> Option<(
        &ast::Expression,
        &Box<ast::Expression>,
        &ast::Block,
        &Option<ast::Block>,
    )> {
        if let [ast::Statement { kind: ast::StatementKind::Expression(next), .. }] =
            else_branch.as_ref()?.statements.as_slice()
            && let ast::ExpressionKind::If { condition, then_branch, else_branch } = next.kind.as_ref()
        {
            return Some((next, condition, then_branch, else_branch));
        }
        None
    }

    pub(crate) fn check_expr(&mut self, expr: &ast::Expression, expected: Option<&Type>) -> Type {
        if self.expression_depth >= MAX_EXPR_TYPE_CHECK_DEPTH {
            self.error(
                format!(
                    "type-check expression nesting exceeds maximum depth ({MAX_EXPR_TYPE_CHECK_DEPTH})"
                ),
                expr.span,
            );
            return Type::Unknown;
        }
        // With no context, `5` and `1 << 40` take the smallest standard width
        // that holds them.
        let natural = match expected {
            Some(_) => None,
            None => Self::natural_literal_type(expr).map(Type::Primitive),
        };
        let expected = expected.or(natural.as_ref());
        self.expression_depth += 1;
        let ty = self.check_expr_inner(expr, expected);
        self.expression_depth -= 1;
        self.check_const_expression_fits(expr, &ty);
        if ty != Type::Unknown && ty != Type::Null {
            expr.ty.set(ty.to_ast());
        }
        ty
    }

    fn check_expr_inner(&mut self, expr: &ast::Expression, expected: Option<&Type>) -> Type {
        self.observe_lambda_access(expr);
        #[expect(
            clippy::match_like_matches_macro,
            reason = "two-column (primitive, literal) table reads better as a match than matches!"
        )]
        let ty = match expr.kind.as_ref() {
            ast::ExpressionKind::Lambda { parameters, body } => {
                self.check_lambda(parameters, body, expected, expr.span)
            }
            ast::ExpressionKind::Literal(literal) => {
                if let ast::Literal::Char(value) = literal
                    && let Some(ty) = self.char_misfit(*value, false, expected, expr.span)
                {
                    return ty;
                }
                self.literal_type(literal, expected, &expr.span)
            }
            ast::ExpressionKind::Identifier(ident) => match self.lookup_type(&ident.name) {
                Some(ty) => ty,
                None => {
                    self.check_c_function_value(&ident.name, ident.span);
                    // Bare payload-less enum constructor with expected-type
                    // inference: `Optional<i32> x = None;` / `Result<i32,str> r = Err("x")`.
                    if let Some(bare) = self.check_bare_enum_constructor(
                        &ident.name,
                        &[] as &[&ast::Expression],
                        expected,
                        &expr.span,
                    ) {
                        return bare;
                    }
                    if let Some(syms) = self.functions.get(&ident.name) {
                        if let Some(sig) = syms
                            .iter()
                            .filter_map(|sym| self.function_symbols.get(sym))
                            .find(|sig| sig.is_accessible_from(ident.span.file))
                        {
                            return Type::Function {
                                params: sig.params.clone(),
                                return_type: Box::new(sig.return_type.clone()),
                            };
                        }
                        if let Some(sig) = syms.first().and_then(|sym| self.function_symbols.get(sym)) {
                            let fn_ty = Type::Function {
                                params: sig.params.clone(),
                                return_type: Box::new(sig.return_type.clone()),
                            };
                            self.error(msg::private_item("function", &ident.name), ident.span);
                            return fn_ty;
                        }
                    }
                    if let Some(sigs) = self.imported_functions.get(&ident.name)
                        && let Some(sig) = sigs.first()
                    {
                        return Type::Function {
                            params: sig.params.clone(),
                            return_type: Box::new(sig.return_type.clone()),
                        };
                    }
                    if self.known_types.contains(&ident.name) {
                        return Type::Named {
                            path: vec![ident.name.clone()],
                            generics: Vec::new(),
                        };
                    }
                    let suggestion = self.identifier_suggestion(&ident.name);
                    self.error(
                        msg::unknown_identifier(&ident.name, &suggestion),
                        ident.span,
                    );
                    Type::Unknown
                }
            },
            ast::ExpressionKind::TypeName(ty) => Type::from_ast(ty),
            ast::ExpressionKind::Unary { operator, operand } => {
                self.check_unary(operator, operand, expr, expected)
            }
            ast::ExpressionKind::Postfix { operator, operand } => self.check_postfix(operator, operand, expr.span),
            ast::ExpressionKind::Binary { .. } => self.check_binary(expr, expected),
            ast::ExpressionKind::Ternary { condition, then_expr, else_expr } => {
                let ty = self.check_ternary(expr, condition, then_expr, else_expr, expected);
                // The result is a new value, so it takes the arm that runs.
                self.consume_capture(then_expr);
                self.consume_capture(else_expr);
                ty
            }
            ast::ExpressionKind::UnwrapOr { value, fallback } => self.check_unwrap_or(value, fallback),
            ast::ExpressionKind::If {
                condition,
                then_branch,
                else_branch,
            } => {
                // Check else-if chains iteratively. Statement-level chains
                // nest If expressions (Silver has no If statement), and
                // holding one check_expr frame per arm exhausts the 32-deep
                // budget on legitimate long dispatch chains. Conditions and
                // bodies are still checked at the usual depth; only the
                // chaining itself no longer nests.
                let mut cond = condition;
                let mut then_b = then_branch;
                let mut else_b = else_branch;
                loop {
                    self.check_condition("if", cond);
                    self.check_block(then_b);
                    match Self::as_else_if_arm(else_b) {
                        Some((arm, next_cond, next_then, next_else)) => {
                            // The chained arm is never passed to check_expr,
                            // so record its type here.
                            arm.ty.set(Type::Unit.to_ast());
                            cond = next_cond;
                            then_b = next_then;
                            else_b = next_else;
                        }
                        None => {
                            if let Some(block) = else_b {
                                self.check_block(block);
                            }
                            break;
                        }
                    }
                }
                Type::Unit
            }
            ast::ExpressionKind::While { condition, body } => {
                self.check_condition("while", condition);
                self.check_loop_body(body);
                Type::Unit
            }
            ast::ExpressionKind::For { init, condition, increment, body } => {
                self.push_scope();
                self.check_let(init, init.pattern.span);
                self.check_condition("for", condition);
                self.check_discarded(increment);
                self.check_loop_body(body);
                self.pop_scope();
                Type::Unit
            }
            ast::ExpressionKind::Block(block) => self.check_block_value(block, expected),
            ast::ExpressionKind::Array(elements) => {
                if let Some(Type::Slice { element }) = expected {
                    for element_expr in elements {
                        let item_ty = self.check_expr(element_expr, Some(element));
                        self.reject_raw_pointer(element_expr, element);
                        if !self.is_assignable(element, &item_ty) {
                            self.error(
                                format!(
                                    "array element type mismatch: expected {}, found {}",
                                    element, item_ty
                                ),
                                element_expr.span,
                            );
                        }
                    }
                    Type::Slice {
                        element: element.clone(),
                    }
                } else {
                    for element_expr in elements {
                        self.check_expr(element_expr, None);
                    }
                    Type::Unknown
                }
            }
            ast::ExpressionKind::Initializer { items } => {
                self.check_initializer(items, expected, expr.span)
            }
            ast::ExpressionKind::Tuple(items) => {
                let elem_expected = match expected {
                    Some(Type::Tuple(elem_tys)) => elem_tys.as_slice(),
                    _ => &[],
                };
                let types = items
                    .iter()
                    .enumerate()
                    .map(|(i, item)| self.check_expr(item, elem_expected.get(i)))
                    .collect();
                Type::Tuple(types)
            }
            ast::ExpressionKind::Cast {
                expression,
                target_type,
            } => {
                let to = Type::from_ast(target_type);
                self.reject_wasm_extended_float(&to, target_type.span);
                // `Ptr<Node>(null)`, `(Node*)null`, `(str)null` type `null` from the target.
                let wide = Type::Primitive(ast::PrimitiveType::U128);
                let expected_operand = match expression.kind.as_ref() {
                    ast::ExpressionKind::Literal(ast::Literal::Null) => Some(&to),
                    _ => Self::needs_u128(expression).then_some(&wide),
                };
                let from = self.check_expr(expression, expected_operand);
                if self.is_unchecked_domain_cast(&from, &to) {
                    if self
                        .enum_backing_type(&from)
                        .is_some_and(|p| Self::integer_layout(&p).is_some())
                    {
                        self.error(msg::unchecked_domain_cast(&from, &to), expr.span);
                    } else {
                        self.error(msg::invalid_cast(&from, &to), expr.span);
                    }
                } else if !self.is_castable(&from, &to) {
                    self.error(msg::invalid_cast(&from, &to), expr.span);
                }
                // Explicit `Ptr<T>(r)` / `(T*)r` is allowed to convert a
                // reference to a raw pointer, but `(&T)p` is not.
                if matches!(to, Type::Reference { .. }) {
                    self.reject_raw_pointer(expression, &to);
                }
                to
            }
            ast::ExpressionKind::Reference { expression, .. } => self.check_address_of(expr, expression),
            ast::ExpressionKind::Move(inner) => self.check_move(expr, inner),
            ast::ExpressionKind::Comptime(inner) => self.check_expr(inner, None),
            ast::ExpressionKind::Launch(inner) => self.check_launch(inner),
            ast::ExpressionKind::Wait(inner) => {
                // `wait t` joins the Task t (consuming it) and yields its
                // result type. Non-Task operands are rejected.
                match self.check_expr(inner, None) {
                    Type::Task(inner_ty) => *inner_ty,
                    other => {
                        self.error(msg::wait_requires_task(&other), expr.span);
                        Type::Unknown
                    }
                }
            }
            ast::ExpressionKind::Call { function, arguments } => self.check_call(expr, function, arguments, expected),
            ast::ExpressionKind::MethodCall { receiver, method, arguments } => {
                self.check_method_call(expr, receiver, method, arguments, expected)
            }
            ast::ExpressionKind::Index { object, index } => self.check_index(expr, object, index),
            ast::ExpressionKind::Slice { object, start, end, step } => {
                let bounds = [start.as_deref(), end.as_deref(), step.as_deref()];
                self.check_slice(expr, object, bounds, expected)
            }
            ast::ExpressionKind::FieldAccess { object, field } => self.check_field_access(object, field, expected),
            ast::ExpressionKind::Match { expression, arms } => self.check_match(expr, expression, arms, expected),
            ast::ExpressionKind::StructLiteral { .. } => {
                self.error(
                    "struct literal expressions are not supported here; use a variable \
                    initializer ('Type id = { .field = value }') instead"
                        .to_string(),
                    expr.span,
                );
                Type::Unknown
            }
            ast::ExpressionKind::MacroCall { name, args } => {
                match crate::builtin_macros::handle_typeck(&name.name, self, expr, args) {
                    Some(ty) => {
                        self.record_macro_operand_types(args);
                        // `@size`/`@align` are compile-time constants: like an
                        // integer literal they take the integer type the
                        // context expects (#214).
                        if Self::is_layout_macro(expr)
                            && ty != Type::Unknown
                            && let Some(Type::Primitive(prim)) = expected
                            && Self::layout_macro_adopts(prim)
                        {
                            return expected.cloned().unwrap_or(ty);
                        }
                        ty
                    }
                    None => {
                        let known_macros = [
                            "print",
                            "println",
                            "eprint",
                            "eprintln",
                            "fprint",
                            "sprint",
                            "assert",
                            "align",
                            "size",
                            "json",
                            "from_json",
                            "hash",
                            "memcpy",
                            "memset",
                            "memmove",
                            "file",
                            "line",
                            "column",
                            "dbg",
                        ];
                        let suggestion =
                            crate::diagnostics::suggestion_suffix(&name.name, known_macros);
                        self.error(
                            msg::unknown_builtin_macro(&name.name, &suggestion),
                            expr.span,
                        );
                        Type::Unknown
                    }
                }
            }
            ast::ExpressionKind::ForIn {
                binding,
                is_mutable,
                iterable,
                body,
                mode,
                ..
            } => {
                self.push_scope();
                let item_ty = match iterable.kind.as_ref() {
                    ast::ExpressionKind::Binary {
                        left,
                        operator: ast::BinaryOperator::Range,
                        right,
                    } => {
                        let (left_ty, right_ty) = self.check_range_bounds(left, right);
                        if self.range_bounds_agree(&left_ty, &right_ty, expr.span) {
                            // A for-in range is typed by its bounds.
                            set_expression_type(iterable, left_ty.clone());
                            left_ty
                        } else {
                            Type::Unknown
                        }
                    }
                    _ => {
                        let method_name = match mode {
                            ast::IterAccessMode::ByValue => "into_iter",
                            ast::IterAccessMode::ByPtr => "into_iter_ptr",
                            ast::IterAccessMode::ByConstPtr => "into_iter_const_ptr",
                        };
                        let iterable_ty = self.check_expr(iterable, None);
                        let sequence_problem = if self.is_unaligned_sequence(iterable, &iterable_ty) {
                            Some(msg::packed_field_view(&iterable_ty))
                        } else {
                            self.missing_slice_view(&iterable_ty, None)
                        };
                        if let Some(problem) = sequence_problem {
                            self.error(problem, iterable.span);
                            self.bind(&binding.name, Type::Unknown, *is_mutable, binding.span);
                            self.check_loop_body(body);
                            self.pop_scope();
                            return Type::Unit;
                        }

                        let method_ident = ast::Identifier {
                            name: method_name.to_string(),
                            span: iterable.span,
                        };
                        let iterator_ty = self.resolve_method_overload(
                            &iterable_ty,
                            &method_ident,
                            &[],
                            MethodCallStyle::Instance,
                            None,
                            None,
                            MethodSite::of(expr, iterable.span),
                        );

                        let item = if iterator_ty == Type::Unknown {
                            self.error(
                                format!(
                                    "type {} cannot be iterated over: missing `impl IntoIterator for {}`",
                                    iterable_ty, iterable_ty
                                ),
                                iterable.span,
                            );
                            Type::Unknown
                        } else {
                            let next_ret = self.resolve_method_overload_types(
                                &iterator_ty,
                                "next",
                                &[],
                                None,
                                MethodCallStyle::Instance,
                                None,
                                MethodSite::of(expr, expr.span),
                            );
                            match next_ret {
                                Some(Type::Named { path, generics })
                                    if path.last().map(|s| s.as_str()) == Some("Optional") =>
                                {
                                    generics.first().cloned().unwrap_or(Type::Unknown)
                                }
                                Some(Type::Optional { inner }) => *inner,
                                Some(other) => {
                                    self.error(
                                        format!(
                                            "'next' on iterator must return Optional<T>, found {}",
                                            other
                                        ),
                                        expr.span,
                                    );
                                    Type::Unknown
                                }
                                None => {
                                    self.error(
                                        format!(
                                            "type {} has no 'next' method returning Optional<T>",
                                            iterator_ty
                                        ),
                                        expr.span,
                                    );
                                    Type::Unknown
                                }
                            }
                        };
                        self.resolved_iter_types.insert(
                            site_key(expr.span),
                            IterationType {
                                iterator: iterator_ty.to_ast(),
                                item: (item != Type::Unknown).then(|| item.to_ast()),
                            },
                        );
                        item
                    }
                };
                self.bind(&binding.name, item_ty, *is_mutable, binding.span);
                self.check_loop_body(body);
                self.pop_scope();
                Type::Unit
            }
            ast::ExpressionKind::Asm { inputs, .. } => {
                for input in inputs {
                    self.check_expr(input, None);
                }
                Type::Primitive(ast::PrimitiveType::I64)
            }
            ast::ExpressionKind::EnumVariant {
                path,
                variant,
                fields,
            } => {
                for field in fields {
                    self.check_expr(field, None);
                }
                // Resolve to the enum type
                let enum_name = if path.len() == 1 { &path[0].name } else { "" };
                if let Some(enum_def) = self.enum_defs.get(enum_name) {
                    let variant_payload: Vec<ast::Type> = enum_def
                        .variants
                        .get(&variant.name)
                        .map(|info| info.payload.clone())
                        .unwrap_or_default();
                    if variant_payload.len() != fields.len() {
                        self.error(
                            msg::enum_variant_field_count_mismatch(
                                &variant.name,
                                enum_name,
                                variant_payload.len(),
                                fields.len(),
                            ),
                            expr.span,
                        );
                    }
                    // Move-in enforcement: an owned payload (Drop type, or a
                    // type parameter that may instantiate to one) passed as a
                    // named lvalue must be `move`d — otherwise the source
                    // keeps its drop flag and the enum's copy shares the same
                    // buffers (silent double owner / dangling payload).
                    Type::Named {
                        path: path.iter().map(|p| p.name.clone()).collect(),
                        generics: Vec::new(),
                    }
                } else {
                    let suggestion = self.type_suggestion(enum_name);
                    self.error(msg::unknown_enum(enum_name, &suggestion), expr.span);
                    Type::Unknown
                }
            }
        };
        self.expr_types
            .insert((expr.span.start, expr.span.end), ty.to_string());
        self.record_lambda_type(expr, &ty);
        ty
    }

    /// Structural Send gate: returns `Err(reason)` if `ty` cannot be MOVED
    /// across a thread boundary (used for `launch` arguments).  See
    /// `send_check` for the walk's rules.
    fn check_send(&self, ty: &Type) -> Result<(), String> {
        send_check::structural_send(ty, &|name: &str| {
            if let Some(def) = self.struct_defs.get(name) {
                return Some(DefView::Struct {
                    thread_safe: def.thread_safe,
                    type_params: def.type_params.clone(),
                    specialized_type_args: self
                        .const_safe_type_args
                        .get(name)
                        .cloned()
                        .unwrap_or_default(),
                    fields: def
                        .fields
                        .iter()
                        .map(|(field, ty)| (field.clone(), ty.clone()))
                        .collect(),
                });
            }
            if let Some(def) = self.enum_defs.get(name) {
                return Some(DefView::Enum {
                    type_params: def.type_params.clone(),
                    variants: def
                        .variants
                        .values()
                        .map(|variant| {
                            variant
                                .payload
                                .iter()
                                .map(Type::from_ast)
                                .collect::<Vec<_>>()
                        })
                        .collect(),
                });
            }
            None
        })
    }

    /// Collect type-parameter-like names from an owner type — the set of bare
    /// single-segment `Named` types that appear as generic arguments.
    fn owner_type_param_names(&self, ty: &Type) -> Vec<String> {
        match ty {
            Type::Named { generics, .. } => {
                let mut out = Vec::new();
                for g in generics {
                    if let Type::Named {
                        path,
                        generics: inner_gs,
                    } = g
                        && path.len() == 1
                        && inner_gs.is_empty()
                    {
                        out.push(path[0].clone());
                    }
                }
                out
            }
            _ => Vec::new(),
        }
    }

    /// Whether `place` of type `ty` is an array or tuple inside a packed
    /// struct, so that its elements may be unaligned.
    fn is_unaligned_sequence(&self, place: &ast::Expression, ty: &Type) -> bool {
        matches!(ty, Type::Array { .. } | Type::Tuple(_)) && self.is_in_packed(place)
    }

    fn is_in_packed(&self, place: &ast::Expression) -> bool {
        let object = match place.kind.as_ref() {
            ast::ExpressionKind::FieldAccess { object, .. }
            | ast::ExpressionKind::Index { object, .. } => object,
            _ => return false,
        };
        let Some(object_ty) = object.ty.get().map(|ty| Type::from_ast(&ty)) else {
            return false;
        };
        let is_packed = matches!(place.kind.as_ref(), ast::ExpressionKind::FieldAccess { .. })
            && matches!(object_ty.strip_refs(), Type::Named { path, .. }
                if path.last().and_then(|name| self.struct_defs.get(name)).is_some_and(|def| def.packed));
        // Storage behind a pointer or a container's index has its own alignment.
        let is_direct = matches!(object_ty, Type::Named { .. } | Type::Array { .. } | Type::Tuple(_))
            && (matches!(place.kind.as_ref(), ast::ExpressionKind::FieldAccess { .. })
                || !matches!(object_ty, Type::Named { .. }));
        is_packed || (is_direct && self.is_in_packed(object))
    }

    fn method_owner_type(ty: &Type) -> &Type {
        match ty {
            Type::Reference { inner, .. } | Type::Pointer { inner, .. } => {
                Self::method_owner_type(inner.as_ref())
            }
            _ => ty,
        }
    }

    fn collect_functions(&mut self, program: &ast::Program, table: &mut CompilerSymbolTable) {
        let extern_stub = |name: &ast::Identifier, signature: &ast::FunctionSignature| ast::FunctionItem {
            name: name.clone(),
            generics: None,
            is_variadic: signature.is_variadic,
            parameters: signature.parameters.clone(),
            return_type: signature.return_type.clone(),
            body: ast::Block {
                statements: Vec::new(),
                span: name.span,
            },
        };
        for item in &program.items {
            match &item.kind {
                ast::ItemKind::Function(func) => {
                    let is_var = func.is_variadic || func.parameters.iter().any(|p| p.is_variadic);
                    let synthetic = crate::semantic::monomorph::is_monomorph_instance(&item.attributes)
                        || item.attributes.iter().any(|attr| {
                            attr.name.name == crate::semantic::monomorph::MODULE_IMPORT_ATTR
                        });
                    // The const-generic resolver checked access before replacing the call.
                    let visibility = if crate::semantic::monomorph::is_monomorph_instance(&item.attributes) {
                        ast::Visibility::Public
                    } else {
                        item.visibility.clone()
                    };
                    self.collect_function_item(func, is_var, !synthetic, visibility, table);
                }
                ast::ItemKind::ExternFunction(func) => {
                    let stub = extern_stub(&func.name, &func.signature);
                    self.collect_function_item(&stub, func.signature.is_variadic, false, item.visibility.clone(), table);
                }
                ast::ItemKind::ExternBlock(block) => {
                    for func in &block.functions {
                        let stub = extern_stub(&func.name, &func.signature);
                        self.collect_function_item(&stub, func.signature.is_variadic, false, item.visibility.clone(), table);
                    }
                }
                _ => {}
            }
        }
    }

    fn collect_extern_variables(
        &mut self,
        program: &ast::Program,
        table: &mut CompilerSymbolTable,
    ) {
        for item in &program.items {
            let variables = match &item.kind {
                ast::ItemKind::ExternVariable(var) => std::slice::from_ref(var),
                ast::ItemKind::ExternBlock(block) => &block.variables,
                _ => continue,
            };
            for var in variables {
                table.intern(format!("extern_var::{}", var.name.name));
                self.extern_variables
                    .insert(var.name.name.clone(), Type::from_ast(&var.var_type));
            }
        }
    }

    fn collect_global_variables(
        &mut self,
        program: &ast::Program,
        table: &mut CompilerSymbolTable,
    ) {
        for item in &program.items {
            let ast::ItemKind::GlobalVariable(var) = &item.kind else {
                continue;
            };
            let symbol_key = format!("global_var::{}", var.name.name);
            table.intern(symbol_key);
            self.global_variables
                .insert(var.name.name.clone(), Type::from_ast(&var.var_type));
            if var.is_volatile {
                self.volatile_globals.insert(var.name.name.clone());
            }
        }
    }

    fn check_global_variable(&mut self, program: &ast::Program, var: &ast::GlobalVariableItem) {
        let declared = Type::from_ast(&var.var_type);
        self.reject_plain_void_value_type(&declared, var.var_type.span);
        self.reject_wasm_extended_float(&declared, var.var_type.span);
        if let Some(init) = &var.initializer {
            let integral = matches!(&declared, Type::Primitive(primitive)
                if Self::integer_layout(primitive).is_some()
                    || matches!(primitive, ast::PrimitiveType::Bool));
            let init_type = self.check_expr(init, Some(&declared));
            if let Some(part) = Self::non_constant_part(program, init, integral) {
                self.error(msg::GLOBAL_INITIALIZER_NOT_CONSTANT, part.span);
            }
            self.reject_raw_pointer(init, &declared);
            if !self.is_assignable(&declared, &init_type)
                && !self.is_implicitly_castable(&init_type, &declared)
            {
                self.error(
                        msg::type_mismatch(&declared, &init_type)
                            + &self.lossy_conversion_note(&init_type, &declared),
                        init.span,
                    );
            }
        }
    }

    fn collect_function_item(
        &mut self,
        func: &ast::FunctionItem,
        is_variadic: bool,
        reject_duplicate: bool,
        visibility: ast::Visibility,
        table: &mut CompilerSymbolTable,
    ) {
        let type_params: Vec<String> = Self::type_param_names(func.generics.as_ref()).collect();
        let bounds = self.collect_bounds(func.generics.as_ref());
        let params = func
            .parameters
            .iter()
            .map(|param| Type::from_ast(&param.param_type))
            .collect::<Vec<_>>();
        let return_type = func
            .return_type
            .as_ref()
            .map(Type::from_ast)
            .unwrap_or(Type::Unit);
        if reject_duplicate
            && let Some(existing_ids) = self.functions.get(&func.name.name)
            && existing_ids.iter().any(|id| {
                self.function_symbols.get(id).is_some_and(|sig| {
                    sig.params == params
                        && sig.is_variadic == is_variadic
                        && sig.type_params.len() == type_params.len()
                        && (sig.is_imported || sig.source.name.span != func.name.span)
                })
            })
        {
            self.error(
                format!(
                    "duplicate function '{}' with the same parameter types",
                    func.name.name
                ),
                func.name.span,
            );
            return;
        }
        let symbol_id = table.intern(format!(
            "fn::{}({})->{}{}",
            func.name.name,
            Self::params_key(&func.parameters),
            return_type.canonical_key(),
            if is_variadic { "::variadic" } else { "" }
        ));
        let decl_file = func.name.span.file;
        self.function_symbols
            .entry(symbol_id)
            .and_modify(|sig| {
                if visibility == ast::Visibility::Public {
                    sig.visibility = ast::Visibility::Public;
                } else if !sig.declaring_files.contains(&decl_file) {
                    sig.declaring_files.push(decl_file);
                }
            })
            .or_insert_with(|| FunctionSig {
                params,
                return_type,
                type_params,
                bounds,
                source: std::sync::Arc::new(func.clone()),
                is_variadic,
                is_imported: false,
                visibility,
                declaring_files: vec![decl_file],
            });
        let overloads = self.functions.entry(func.name.name.clone()).or_default();
        // Identical redeclarations (e.g. the same `extern "C"` prototype
        // inlined from multiple imported files) intern to the same symbol id;
        // registering the id twice would make overload resolution report a
        // phantom ambiguity between a candidate and itself.
        if !overloads.contains(&symbol_id) {
            overloads.push(symbol_id);
        }
    }

    fn literal_type(
        &mut self,
        literal: &ast::Literal,
        expected: Option<&Type>,
        span: &Span,
    ) -> Type {
        // Integer literals default to the biggest integer type (i128) and
        // decompose down to the expected type with an overflow check when a
        // narrower integer type is expected (e.g. `u8 x = 300` errors).
        if let ast::Literal::Integer(value) = literal {
            // Source integer literals are always non-negative magnitudes in the
            // range 0..=u128::MAX (stored as wrapped two's-complement i128 bits).
            // Unary negation (`-n`) is represented as ast::UnaryOperator::Minus
            // and handled by check_expr, so bare integer literals have negated = false.
            let magnitude = *value as u128;
            return self.type_integer_literal_value(magnitude, false, expected, span);
        }
        if matches!(literal, ast::Literal::Null) {
            return match expected {
                Some(ty) if ty.is_nullable() => ty.clone(),
                Some(ty @ Type::Reference { .. }) => {
                    self.error(msg::null_for_reference(ty), *span);
                    Type::Unknown
                }
                Some(Type::Unknown) => Type::Unknown,
                Some(other) => {
                    self.error(msg::null_for_non_pointer(other), *span);
                    Type::Unknown
                }
                None => {
                    self.error(msg::AMBIGUOUS_NULL, *span);
                    Type::Unknown
                }
            };
        }
        if let Some(expected_ty) = expected
            && self.literal_matches_expected(literal, expected_ty)
        {
            return expected_ty.clone();
        }

        match literal {
            ast::Literal::Integer(_) | ast::Literal::Null => unreachable!("handled above"),
            ast::Literal::Float(_) => Type::Primitive(ast::PrimitiveType::F64),
            ast::Literal::Complex(_, _) => Type::Primitive(ast::PrimitiveType::C64),
            ast::Literal::String(_) => Type::Primitive(ast::PrimitiveType::Str),
            ast::Literal::Char(_) => Type::Primitive(ast::PrimitiveType::Char),
            ast::Literal::Bool(_) => Type::Primitive(ast::PrimitiveType::Bool),
        }
    }

    /// Type an integer literal value against an optional expected type: i128
    /// without one (see `natural_literal_type`), narrowed to the expected
    /// integer type with an overflow error when it does not fit.
    ///
    /// `magnitude` is the SOURCE magnitude (the lexer stores full-u128
    /// magnitudes as their two's-complement bit pattern; `as u128` recovers
    /// them exactly), and `negated` records a unary minus. Keeping them
    /// separate is what distinguishes `u128 x = u128::MAX` (wrapped, legal)
    /// from `u128 x = -1` (negated, illegal) — the combined i128 value alone
    /// cannot.
    fn type_integer_literal_value(
        &mut self,
        magnitude: u128,
        negated: bool,
        expected: Option<&Type>,
        span: &Span,
    ) -> Type {
        if let Some(expected_ty) = expected
            && let Type::Primitive(prim) = expected_ty
        {
            if let Some(max) = Self::unsigned_prim_max(prim) {
                // A negated literal never fits an unsigned type
                // (`u8 x = -5`, `u128 x = -1` both error).
                if negated || magnitude > max {
                    self.error(msg::integer_literal_does_not_fit(negated, magnitude, expected_ty), *span);
                }
                return expected_ty.clone();
            }
            // A literal fills a float exactly when the mantissa holds it, and
            // a char when it is a Unicode scalar value (#214).
            if let Some((mantissa, _)) = Self::float_layout(prim) {
                let exact = Self::magnitude_fits_mantissa(magnitude, mantissa);
                if !exact {
                    self.error(
                        msg::integer_literal_not_exact(negated, magnitude, expected_ty),
                        *span,
                    );
                }
                return expected_ty.clone();
            }
            if matches!(prim, ast::PrimitiveType::Char) {
                if negated || magnitude > 0x10FFFF || (0xD800..=0xDFFF).contains(&magnitude) {
                    self.error(
                        format!(
                            "integer literal {}{magnitude} is not a Unicode scalar value",
                            if negated { "-" } else { "" }
                        ),
                        *span,
                    );
                }
                return expected_ty.clone();
            }
            if let Some((min, max)) = Self::signed_prim_range(prim) {
                let fits = if negated {
                    match magnitude {
                        m if m <= i128::MAX as u128 => {
                            let v = -(m as i128);
                            v >= min && v <= max
                        }
                        // -(2^127) is exactly i128::MIN.
                        m if m == (i128::MAX as u128) + 1 => min == i128::MIN,
                        _ => false,
                    }
                } else {
                    magnitude <= i128::MAX as u128 && {
                        let v = magnitude as i128;
                        v >= min && v <= max
                    }
                };
                if !fits {
                    self.error(msg::integer_literal_does_not_fit(negated, magnitude, expected_ty), *span);
                }
                return expected_ty.clone();
            }
            // A mismatch such as `str s = 2` names the literal's own type.
            return Type::Primitive(Self::literal_natural_type(magnitude as i128));
        }
        let natural = Type::Primitive(ast::PrimitiveType::I128);
        if expected.is_none() && ConstInt::new(negated, magnitude).to_i128().is_none() {
            self.error(msg::integer_literal_does_not_fit(negated, magnitude, &natural), *span);
        }
        natural
    }

    /// Inclusive maximum for an unsigned integer primitive, or None.
    fn unsigned_prim_max(prim: &ast::PrimitiveType) -> Option<u128> {
        match Self::integer_layout(prim)? {
            (bits, false) if !matches!(prim, ast::PrimitiveType::Char) => Some(u128::MAX >> (128 - bits)),
            _ => None,
        }
    }

    /// Inclusive value range for an integer primitive, or None for non-ints.
    /// Unsigned prims report the signed-representable subset; checks that
    /// need the full source magnitude use `unsigned_prim_max` instead.
    fn integer_prim_range(prim: &ast::PrimitiveType) -> Option<(i128, i128)> {
        if let Some((min, max)) = Self::signed_prim_range(prim) {
            return Some((min, max));
        }
        Self::unsigned_prim_max(prim).map(|max| (0, (max as i128).min(i128::MAX)))
    }

    /// Inclusive value range for a signed integer primitive, or None.
    fn signed_prim_range(prim: &ast::PrimitiveType) -> Option<(i128, i128)> {
        let (bits, signed) = Self::integer_layout(prim)?;
        let max = i128::MAX >> (128 - bits);
        signed.then_some((-max - 1, max))
    }

    /// True when an integer literal value fits the integer primitive.
    ///
    /// `value` is the combined signed value (unary minus already applied), so
    /// a negative value never fits an unsigned primitive. Note this cannot
    /// see a wrapped positive magnitude (full-u128 literals): the
    /// expected-type path routes those through `type_integer_literal_value`
    /// with magnitude/negated kept separate.
    fn integer_value_fits(value: i128, prim: &ast::PrimitiveType) -> bool {
        if let Some(max) = Self::unsigned_prim_max(prim) {
            return value >= 0 && (value as u128) <= max;
        }
        Self::signed_prim_range(prim).is_some_and(|(min, max)| value >= min && value <= max)
    }

    /// Whether an integer literal has a minus sign, and its value without it.
    pub(crate) fn literal_sign_and_magnitude(expr: &ast::Expression) -> Option<(bool, u128)> {
        let (negated, literal) = match expr.kind.as_ref() {
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Minus, operand } => (true, operand.as_ref()),
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Plus, operand } => (false, operand.as_ref()),
            _ => (false, expr),
        };
        match literal.kind.as_ref() {
            // A value above i128::MAX is stored as its bits.
            ast::ExpressionKind::Literal(ast::Literal::Integer(bits)) => Some((negated, *bits as u128)),
            _ => None,
        }
    }

    /// The value of an integer literal with its sign, if an i128 holds it.
    pub(crate) fn literal_integer_value(expr: &ast::Expression) -> Option<i128> {
        let (negated, magnitude) = Self::literal_sign_and_magnitude(expr)?;
        ConstInt::new(negated, magnitude).to_i128()
    }

    /// Whether `expr` is made of literals and only a `u128` holds its value.
    fn needs_u128(expr: &ast::Expression) -> bool {
        use ast::PrimitiveType as P;
        Self::is_integer_literal_tree(expr)
            && Self::const_literal_misfit(expr, &P::I128).is_some()
            && Self::const_literal_misfit(expr, &P::U128).is_none()
    }

    /// True when an integer magnitude is exactly representable with a
    /// `mantissa`-bit significand. Trailing zero bits go to the exponent, so
    /// 2^25 fits f32 while 2^24 + 1 does not (#214).
    pub(crate) fn magnitude_fits_mantissa(magnitude: u128, mantissa: u32) -> bool {
        if magnitude == 0 {
            return true;
        }
        128 - magnitude.leading_zeros() - magnitude.trailing_zeros() <= mantissa
    }

    /// Every distinct value a literal-only integer expression (`200 + 100`,
    /// `-(1 << 8)`, `(flag ? 200 : 1) + 100`) can take across its `?:` branch
    /// combinations. None when it is not literal-only; `Some(Err(Overflow))`
    /// when a value leaves the u128 magnitude range; `Some(Err(TooManyBranches))`
    /// when it has more branch combinations than are checked (#214). `prim`
    /// is the type it computes in, which `~v` needs.
    fn const_literal_values(
        expr: &ast::Expression,
        prim: Option<&ast::PrimitiveType>,
    ) -> Option<Result<Vec<ConstInt>, ConstFoldError>> {
        let mut cache = HashMap::default();
        Self::const_literal_values_with_cache(expr, prim, &mut cache)
    }

    fn const_literal_values_with_cache(
        expr: &ast::Expression,
        prim: Option<&ast::PrimitiveType>,
        cache: &mut HashMap<(usize, Option<ast::PrimitiveType>), Option<Result<ConstValues, ConstFoldError>>>,
    ) -> Option<Result<Vec<ConstInt>, ConstFoldError>> {
        let set = match Self::eval_const_literal_set(expr, prim, cache)? {
            Ok(set) => set,
            Err(err) => return Some(Err(err)),
        };
        let values = set
            .outcomes
            .into_iter()
            .filter_map(|outcome| match outcome {
                ConstOutcome::Value(v) | ConstOutcome::Misfit(v) => Some(v),
                ConstOutcome::Undefined => None,
            })
            .collect();
        Some(Ok(values))
    }

    /// The first value of a literal-only expression that does not fit
    /// `prim`, as an i128 when it has one, or None when every value fits or
    /// the expression is not literal-only.
    pub(crate) fn const_literal_misfit(
        expr: &ast::Expression,
        prim: &ast::PrimitiveType,
    ) -> Option<Option<i128>> {
        match Self::const_literal_values(expr, Some(prim))? {
            Ok(values) => values
                .into_iter()
                .find(|value| !Self::const_int_fits(prim, *value))
                .map(ConstInt::to_i128),
            Err(_) => Some(None),
        }
    }

    fn eval_const_literal_set(
        expr: &ast::Expression,
        prim: Option<&ast::PrimitiveType>,
        cache: &mut HashMap<(usize, Option<ast::PrimitiveType>), Option<Result<ConstValues, ConstFoldError>>>,
    ) -> Option<Result<ConstValues, ConstFoldError>> {
        let key = (expr as *const ast::Expression as usize, prim.cloned());
        if let Some(cached) = cache.get(&key) {
            return cached.clone();
        }
        let result = Self::eval_const_literal_set_uncached(expr, prim, cache);
        cache.insert(key, result.clone());
        result
    }

    fn eval_const_literal_set_uncached(
        expr: &ast::Expression,
        prim: Option<&ast::PrimitiveType>,
        cache: &mut HashMap<(usize, Option<ast::PrimitiveType>), Option<Result<ConstValues, ConstFoldError>>>,
    ) -> Option<Result<ConstValues, ConstFoldError>> {
        use ast::BinaryOperator as B;
        let push_unique = |out: &mut Vec<ConstOutcome>, seen: &mut HashSet<ConstOutcome>, item: ConstOutcome| {
            if seen.insert(item) {
                out.push(item);
            }
        };
        match expr.kind.as_ref() {
            // Magnitudes above i128::MAX are stored wrapped; the bits are the
            // magnitude.
            ast::ExpressionKind::Literal(ast::Literal::Integer(n)) => Some(Ok(ConstValues {
                ternaries: 0,
                outcomes: vec![ConstOutcome::Value(ConstInt::new(false, *n as u128))],
            })),
            // A char literal is its code point.
            ast::ExpressionKind::Literal(ast::Literal::Char(value)) => Some(Ok(ConstValues {
                ternaries: 0,
                outcomes: vec![ConstOutcome::Value(ConstInt::new(
                    false,
                    u128::from(u32::from(*value)),
                ))],
            })),
            // `@size`/`@align` have no value until layout; the other `?:`
            // selections are still checked.
            ast::ExpressionKind::MacroCall { .. } if Self::is_layout_macro(expr) => {
                Some(Ok(ConstValues {
                    ternaries: 0,
                    outcomes: vec![ConstOutcome::Undefined],
                }))
            }
            ast::ExpressionKind::Ternary { condition, then_expr, else_expr } => {
                if let ast::ExpressionKind::Literal(ast::Literal::Bool(b)) = condition.kind.as_ref() {
                    let branch = if *b { then_expr } else { else_expr };
                    return Self::eval_const_literal_set(branch, prim, cache);
                }
                let else_res = Self::eval_const_literal_set(else_expr, prim, cache)?;
                let then_res = Self::eval_const_literal_set(then_expr, prim, cache)?;
                let else_set = match else_res {
                    Ok(set) => set,
                    Err(err) => return Some(Err(err)),
                };
                let then_set = match then_res {
                    Ok(set) => set,
                    Err(err) => return Some(Err(err)),
                };
                let ternaries = 1u32.saturating_add(then_set.ternaries.max(else_set.ternaries));
                if ternaries >= 64 || (1u64 << ternaries) > CONST_MAX_CHOICES {
                    return Some(Err(ConstFoldError::TooManyBranches));
                }
                let mut outcomes = Vec::with_capacity(else_set.outcomes.len() + then_set.outcomes.len());
                let mut seen = HashSet::default();
                for item in else_set.outcomes.into_iter().chain(then_set.outcomes) {
                    push_unique(&mut outcomes, &mut seen, item);
                }
                Some(Ok(ConstValues { ternaries, outcomes }))
            }
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::Minus,
                operand,
            } => {
                let set = match Self::eval_const_literal_set(operand, prim, cache)? {
                    Ok(set) => set,
                    Err(err) => return Some(Err(err)),
                };
                let mut outcomes = Vec::with_capacity(set.outcomes.len());
                let mut seen = HashSet::default();
                for item in set.outcomes {
                    let mapped = match item {
                        ConstOutcome::Value(v) => ConstOutcome::Value(v.negate()),
                        other => other,
                    };
                    push_unique(&mut outcomes, &mut seen, mapped);
                }
                Some(Ok(ConstValues { ternaries: set.ternaries, outcomes }))
            }
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::Plus,
                operand,
            } => Self::eval_const_literal_set(operand, prim, cache),
            // `~v` flips the bits of v in the destination type, so v must
            // fit it: `u8 m = ~0x0F` is 0xF0, while `~300` has no u8 value.
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::BitwiseNot,
                operand,
            } => {
                let prim = prim.filter(|p| Self::integer_layout(p).is_some())?;
                let set = match Self::eval_const_literal_set(operand, Some(prim), cache)? {
                    Ok(set) => set,
                    Err(err) => return Some(Err(err)),
                };
                let mut outcomes = Vec::with_capacity(set.outcomes.len());
                let mut seen = HashSet::default();
                for item in set.outcomes {
                    let mapped = match item {
                        ConstOutcome::Value(v) => match Self::const_bitwise_not(prim, v) {
                            Some(flipped) => ConstOutcome::Value(flipped),
                            None => ConstOutcome::Misfit(v),
                        },
                        other => other,
                    };
                    push_unique(&mut outcomes, &mut seen, mapped);
                }
                Some(Ok(ConstValues { ternaries: set.ternaries, outcomes }))
            }
            ast::ExpressionKind::Binary { left, operator, right } => {
                if !matches!(
                    operator,
                    B::Add
                        | B::Subtract
                        | B::Multiply
                        | B::Divide
                        | B::Modulo
                        | B::LeftShift
                        | B::RightShift
                        | B::BitwiseAnd
                        | B::BitwiseOr
                        | B::BitwiseXor
                ) {
                    return None;
                }
                let left_res = Self::eval_const_literal_set(left, prim, cache)?;
                let right_res = Self::eval_const_literal_set(right, prim, cache)?;
                let left_set = match left_res {
                    Ok(set) => set,
                    Err(err) => return Some(Err(err)),
                };
                let right_set = match right_res {
                    Ok(set) => set,
                    Err(err) => return Some(Err(err)),
                };
                let ternaries = left_set.ternaries.saturating_add(right_set.ternaries);
                if ternaries >= 64 || (1u64 << ternaries) > CONST_MAX_CHOICES {
                    return Some(Err(ConstFoldError::TooManyBranches));
                }
                let mut outcomes = Vec::new();
                let mut seen = HashSet::default();
                for &lo in &left_set.outcomes {
                    for &ro in &right_set.outcomes {
                        let outcome = match (lo, ro) {
                            (ConstOutcome::Misfit(v), _) | (_, ConstOutcome::Misfit(v)) => {
                                ConstOutcome::Misfit(v)
                            }
                            (ConstOutcome::Undefined, _) | (_, ConstOutcome::Undefined) => {
                                ConstOutcome::Undefined
                            }
                            (ConstOutcome::Value(l), ConstOutcome::Value(r)) => {
                                match Self::eval_const_binary(l, operator, r) {
                                    Ok(v) => ConstOutcome::Value(v),
                                    Err(ConstStop::Undefined) => ConstOutcome::Undefined,
                                    Err(ConstStop::Overflow) => {
                                        return Some(Err(ConstFoldError::Overflow));
                                    }
                                }
                            }
                        };
                        push_unique(&mut outcomes, &mut seen, outcome);
                    }
                }
                Some(Ok(ConstValues { ternaries, outcomes }))
            }
            _ => None,
        }
    }

    fn eval_const_binary(
        l: ConstInt,
        operator: &ast::BinaryOperator,
        r: ConstInt,
    ) -> Result<ConstInt, ConstStop> {
        use ast::BinaryOperator as B;
        let value = match operator {
            B::Add => l.add(r),
            B::Subtract => l.add(r.negate()),
            B::Multiply => l.mag.checked_mul(r.mag).map(|mag| ConstInt::new(l.neg != r.neg, mag)),
            // Division by zero is not a value; leave it to codegen.
            B::Divide | B::Modulo if r.mag == 0 => return Err(ConstStop::Undefined),
            // Both truncate toward zero; a remainder takes the dividend's sign.
            B::Divide => Some(ConstInt::new(l.neg != r.neg, l.mag / r.mag)),
            B::Modulo => Some(ConstInt::new(l.neg, l.mag % r.mag)),
            B::LeftShift if r.neg => return Err(ConstStop::Undefined),
            B::LeftShift if l.mag == 0 => Some(l),
            B::LeftShift => u32::try_from(r.mag)
                .ok()
                .filter(|shift| *shift < 128 && l.mag.leading_zeros() >= *shift)
                .map(|shift| ConstInt::new(l.neg, l.mag << shift)),
            B::RightShift if r.neg => return Err(ConstStop::Undefined),
            B::RightShift => Some(l.shift_right(r.mag)),
            B::BitwiseAnd | B::BitwiseOr | B::BitwiseXor => {
                let apply = |a: u128, b: u128| match operator {
                    B::BitwiseAnd => a & b,
                    B::BitwiseOr => a | b,
                    _ => a ^ b,
                };
                if !l.neg && !r.neg {
                    Some(ConstInt::new(false, apply(l.mag, r.mag)))
                } else {
                    // A negative operand works in two's complement, which i128
                    // holds for every integer type's values.
                    match (l.to_i128(), r.to_i128()) {
                        (Some(a), Some(b)) => {
                            Some(ConstInt::from_i128(apply(a as u128, b as u128) as i128))
                        }
                        _ => None,
                    }
                }
            }
            _ => unreachable!("checked by caller"),
        };
        value.ok_or(ConstStop::Overflow)
    }

    /// `~value` in integer type `prim`, or None when `value` does not fit it.
    fn const_bitwise_not(prim: &ast::PrimitiveType, value: ConstInt) -> Option<ConstInt> {
        if !Self::const_int_fits(prim, value) {
            return None;
        }
        if let Some(max) = Self::unsigned_prim_max(prim) {
            return Some(ConstInt::new(false, max - value.mag));
        }
        // Two's complement: ~v is -v - 1.
        value.negate().add(ConstInt::new(true, 1))
    }

    /// True when the folded `value` converts to `prim` without loss.
    fn const_int_fits(prim: &ast::PrimitiveType, value: ConstInt) -> bool {
        if let Some(max) = Self::unsigned_prim_max(prim) {
            return !value.neg && value.mag <= max;
        }
        if Self::signed_prim_range(prim).is_some() {
            return value.to_i128().is_some_and(|v| Self::const_value_fits(prim, v));
        }
        if let Some((mantissa, _)) = Self::float_layout(prim) {
            return Self::magnitude_fits_mantissa(value.mag, mantissa);
        }
        if matches!(prim, ast::PrimitiveType::Char) {
            return !value.neg
                && value.mag <= 0x10FFFF
                && !(0xD800..=0xDFFF).contains(&value.mag);
        }
        true
    }

    /// True when the integer `value` converts to `prim` without loss.
    fn const_value_fits(prim: &ast::PrimitiveType, value: i128) -> bool {
        if let Some(max) = Self::unsigned_prim_max(prim) {
            return value >= 0 && value as u128 <= max;
        }
        if let Some((min, max)) = Self::signed_prim_range(prim) {
            return value >= min && value <= max;
        }
        if let Some((mantissa, _)) = Self::float_layout(prim) {
            return Self::magnitude_fits_mantissa(value.unsigned_abs(), mantissa);
        }
        if matches!(prim, ast::PrimitiveType::Char) {
            return (0..=0x10FFFF).contains(&value) && !(0xD800..=0xDFFF).contains(&value);
        }
        true
    }

    /// Range-checks a compound literal-only expression (`200 + 100`) against
    /// the type it took from its context. Leaf literals are checked when
    /// typed; this catches results and intermediate values that wrap (#214).
    fn check_const_expression_fits(&mut self, expr: &ast::Expression, ty: &Type) {
        let compound = match expr.kind.as_ref() {
            ast::ExpressionKind::Binary { .. } => true,
            ast::ExpressionKind::Unary { operand, .. } => {
                !matches!(operand.kind.as_ref(), ast::ExpressionKind::Literal(_))
            }
            _ => false,
        };
        if !compound || !Self::is_context_typed_literal(expr) {
            return;
        }
        let Type::Primitive(prim) = ty else {
            return;
        };
        match Self::const_literal_values_with_cache(expr, Some(prim), &mut self.const_literal_cache) {
            Some(Ok(values)) => {
                if let Some(value) = values.into_iter().find(|v| !Self::const_int_fits(prim, *v)) {
                    match value.to_i128() {
                        Some(value) => self.error(msg::constant_does_not_fit(value, ty), expr.span),
                        // Past i128 the value fits no type but u128.
                        None => self.error(msg::constant_overflows(ty), expr.span),
                    }
                }
            }
            // The exact value is beyond every integer type.
            Some(Err(ConstFoldError::Overflow)) => self.error(msg::constant_overflows(ty), expr.span),
            Some(Err(ConstFoldError::TooManyBranches)) => {
                self.error(msg::constant_too_many_branches(ty), expr.span)
            }
            None => {}
        }
    }

    /// Natural integer type for a literal value: the smallest standard width
    /// that holds it (i32, then i64, then i128).
    fn literal_natural_type(value: i128) -> ast::PrimitiveType {
        if value >= i32::MIN as i128 && value <= i32::MAX as i128 {
            ast::PrimitiveType::I32
        } else if value >= i64::MIN as i128 && value <= i64::MAX as i128 {
            ast::PrimitiveType::I64
        } else {
            ast::PrimitiveType::I128
        }
    }

    /// The type a literal-only integer expression takes without a context:
    /// the first of `i32`, `i64` and `i128` that holds the values it computes.
    /// `None` when none does, or for another kind of expression.
    fn natural_literal_type(expr: &ast::Expression) -> Option<ast::PrimitiveType> {
        if !Self::is_integer_literal_tree(expr) {
            return None;
        }
        [ast::PrimitiveType::I32, ast::PrimitiveType::I64, ast::PrimitiveType::I128]
            .into_iter()
            .find(|prim| Self::const_literal_misfit(expr, prim).is_none())
    }

    /// True for arithmetic on literals with an integer among them. A char
    /// literal next to it is a number too: `'0' + 9`.
    fn is_integer_literal_tree(expr: &ast::Expression) -> bool {
        fn has_integer(expr: &ast::Expression) -> Option<bool> {
            match expr.kind.as_ref() {
                ast::ExpressionKind::Literal(ast::Literal::Integer(_)) => Some(true),
                ast::ExpressionKind::Literal(ast::Literal::Char(_)) => Some(false),
                ast::ExpressionKind::Unary { operand, .. } => has_integer(operand),
                ast::ExpressionKind::Binary { left: a, right: b, .. }
                | ast::ExpressionKind::Ternary { then_expr: a, else_expr: b, .. } => {
                    Some(has_integer(a)? | has_integer(b)?)
                }
                _ => None,
            }
        }
        Self::is_context_typed_literal(expr) && has_integer(expr) == Some(true)
    }

    /// Natural type of an integer literal, `None` for any other expression. It
    /// is `u128` for a value that no other type holds, which only an argument
    /// may have: `let x = 1 << 127;` is an error.
    pub(crate) fn integer_literal_type(expr: &ast::Expression) -> Option<ast::PrimitiveType> {
        let (negated, _) = Self::literal_sign_and_magnitude(expr)?;
        match Self::literal_integer_value(expr) {
            Some(value) => Some(Self::literal_natural_type(value)),
            None => (!negated).then_some(ast::PrimitiveType::U128),
        }
    }

    /// Type-check an expression, and record the natural width of integer
    /// literals on them, so overload and generic-parameter resolution sees the
    /// literal's intrinsic type.
    fn check_expr_with_literal_naturals(&mut self, expr: &ast::Expression) -> Type {
        if matches!(expr.kind.as_ref(), ast::ExpressionKind::Literal(ast::Literal::Null)) {
            return Type::Null;
        }
        if let Some(natural) = Self::integer_literal_type(expr) {
            let natural = Type::Primitive(natural);
            // Recorded now so a literal with no parameter to type it (a C
            // variadic argument) still carries its type (#179). A fixed or
            // typed-variadic parameter overrides this after resolution.
            record_literal_type(expr, &natural);
            return natural;
        }
        if let ast::ExpressionKind::Tuple(items) = expr.kind.as_ref() {
            let items = items.iter().map(|item| self.check_expr_with_literal_naturals(item));
            let ty = Type::Tuple(items.collect());
            set_expression_type(expr, ty.clone());
            return ty;
        }
        let wide = Type::Primitive(ast::PrimitiveType::U128);
        self.check_expr(expr, Self::needs_u128(expr).then_some(&wide))
    }

    fn literal_matches_expected(&self, literal: &ast::Literal, expected: &Type) -> bool {
        if let Some(backing) = self.enum_backing_type(expected)
            && !matches!(expected, Type::Primitive(_))
        {
            return self.literal_matches_expected(literal, &Type::Primitive(backing));
        }

        match literal {
            ast::Literal::Integer(_) => is_integer(expected),
            ast::Literal::Float(_) => matches!(
                expected,
                Type::Primitive(
                    ast::PrimitiveType::F32 | ast::PrimitiveType::F64 | ast::PrimitiveType::F80
                )
            ),
            ast::Literal::Complex(_, _) => matches!(
                expected,
                Type::Primitive(
                    ast::PrimitiveType::C32 | ast::PrimitiveType::C64 | ast::PrimitiveType::C80
                )
            ),
            ast::Literal::String(_) => {
                is_string(expected)
                    || matches!(expected, Type::Slice { element } if Self::is_byte_element(element))
                    || matches!(expected, Type::Reference { inner, .. } | Type::Pointer { inner, .. } if matches!(inner.as_ref(), Type::Slice { element } if Self::is_byte_element(element)))
            }
            ast::Literal::Char(value) => {
                if matches!(expected, Type::Primitive(ast::PrimitiveType::Char)) {
                    return true;
                }
                // A char literal (a code point, 0..=0x10FFFF) also fits any
                // integer type whose range covers it: `u8 b = 'a';` needs no
                // cast.
                if let Type::Primitive(prim) = expected
                    && let Some((min, max)) = Self::integer_prim_range(prim)
                    && i128::from(u32::from(*value)) >= min
                    && i128::from(u32::from(*value)) <= max
                {
                    return true;
                }
                false
            }
            ast::Literal::Bool(_) => is_bool(expected),
            ast::Literal::Null => expected.is_nullable(),
        }
    }

    /// Whether the bounds of `impl_item` hold for its type parameters.
    pub fn impl_applies(&self, impl_item: &ast::ImplItem, mapping: &HashMap<String, Type>) -> bool {
        self.bounds_hold(&self.collect_bounds(impl_item.generics.as_ref()), mapping, 0)
    }

    /// Whether the bounds that `method` has as a trait's default hold. Without
    /// them the type does not have the method.
    pub fn default_applies(&self, method: &ast::ImplFunction, mapping: &HashMap<String, Type>) -> bool {
        self.bounds_hold(&type_bounds(&method.body_bounds), mapping, 0)
    }

    fn collect_bounds(&self, generics: Option<&ast::Generics>) -> Vec<TypeBoundPredicate> {
        let Some(generics) = generics else {
            return Vec::new();
        };
        let mut bounds = Vec::new();
        for param in &generics.params {
            if let ast::GenericParam::Type(type_param) = param
                && !type_param.bounds.is_empty()
            {
                bounds.push(TypeBoundPredicate {
                    bounded: Type::Named {
                        path: vec![type_param.name.name.clone()],
                        generics: Vec::new(),
                    },
                    bounds: type_param.bounds.clone(),
                });
            }
        }
        if let Some(where_clause) = &generics.where_clause {
            bounds.extend(type_bounds(&where_clause.predicates));
        }
        bounds
    }

    /// Infers type parameters that only an associated type binding names:
    /// in `zip<Other{Iterator<Item = OtherItem>}, OtherItem>`, once `Other`
    /// is mapped, `OtherItem` is the `Item` of `Other`'s `Iterator` impl.
    /// Returns false when a binding contradicts a type already mapped.
    fn infer_assoc_bindings(
        &self,
        bounds: &[TypeBoundPredicate],
        type_params: &[String],
        mapping: &mut HashMap<String, Type>,
    ) -> bool {
        for predicate in bounds {
            // An open parameter is no type yet, also when the caller has a
            // parameter of that name.
            let is_open = |name: &str| type_params.iter().any(|param| param == name) && !mapping.contains_key(name);
            if predicate.bounded.any(&|part| part.bare_name().is_some_and(is_open)) {
                continue;
            }
            let bounded = predicate.bounded.substitute(mapping);
            for bound in &predicate.bounds {
                // A callable bound's signature names type parameters only it
                // decides (`Out` in `map<Out, F{Out(Item)}>`): they come from
                // the call signature of the type `F` is mapped to (#217).
                if let Some(signature) = crate::traits::callable_bound_signature(&bound.trait_ref) {
                    let found = self.callable_bound_of(&bounded);
                    let Some(found) = found.or_else(|| Some(self.callable_signature(&bounded)?.0)) else {
                        continue;
                    };
                    let expected = Type::from_ast(signature);
                    // A signature that does not fit leaves the mapping as is;
                    // the bound check then reports the mismatch.
                    let mut inferred = mapping.clone();
                    if self.infer_type_params(&expected, &found, type_params, &mut inferred) {
                        *mapping = inferred;
                    }
                    continue;
                }
                if bound.trait_ref.assoc_bindings.is_empty() {
                    continue;
                }
                let Some(trait_name) = bound.trait_ref.path.last() else {
                    continue;
                };
                for (name, value) in &bound.trait_ref.assoc_bindings {
                    let Some(found) = self.associated_type(&trait_name.name, &bounded, &name.name) else {
                        continue;
                    };
                    let value = Type::from_ast(value);
                    let mut inferred = mapping.clone();
                    if !self.infer_type_params(&value, &found, type_params, &mut inferred)
                        || value.substitute(&inferred) != found
                    {
                        return false;
                    }
                    *mapping = inferred;
                }
            }
        }
        true
    }

    /// What `assoc` of `trait_name` is for `ty`: a type parameter's bounds say
    /// so, and any other type's impl does.
    fn associated_type(&self, trait_name: &str, ty: &Type, assoc: &str) -> Option<Type> {
        if let Some(param) = ty.bare_name().filter(|name| self.current_bounds.contains_key(*name)) {
            return self.declared_associated_type(param, trait_name, assoc);
        }
        self.is_concrete_type(ty).then(|| self.impl_associated_type(trait_name, ty, assoc)).flatten()
    }

    /// The type that `ty`'s impl of `trait_name` gives associated type
    /// `assoc`, with the impl's parameters bound from `ty`.
    fn impl_associated_type(&self, trait_name: &str, ty: &Type, assoc: &str) -> Option<Type> {
        self.source_trait_impls.get(trait_name)?.iter().find_map(|implementation| {
            let (_, definition) = implementation.associated.iter().find(|(n, _)| n == assoc)?;
            let mut mapping = HashMap::default();
            if !self.infer_type_params(&implementation.owner, ty, &implementation.params, &mut mapping)
                || implementation.owner.substitute(&mapping) != *ty
            {
                return None;
            }
            Some(definition.substitute(&mapping))
        })
    }

    /// Whether `bounds` hold, reporting nothing. An overload whose bounds
    /// fail is skipped; its failure is reported only when no overload fits.
    fn bounds_hold_quietly(
        &mut self,
        bounds: &[TypeBoundPredicate],
        mapping: &HashMap<String, Type>,
        span: Span,
    ) -> bool {
        let reported = self.errors.len();
        let holds = self.bounds_satisfied(bounds, mapping, None, span);
        self.errors.truncate(reported);
        holds
    }

    /// Reports each of `bounds` that the call to `callee` does not meet.
    fn bounds_satisfied(
        &mut self,
        bounds: &[TypeBoundPredicate],
        mapping: &HashMap<String, Type>,
        callee: Option<&str>,
        span: Span,
    ) -> bool {
        let mut ok = true;
        for predicate in bounds {
            let bounded = predicate.bounded.substitute(mapping);
            // A declared type parameter is never a concrete type, even when a
            // concrete type shares its name. It meets a bound only through
            // its own bounds: later instantiations do not count (#189).
            let parameter = bounded
                .bare_name()
                .filter(|name| self.current_bounds.contains_key(*name))
                .map(str::to_string);
            if parameter.is_none() && !self.is_concrete_type(&bounded) {
                continue;
            }
            for bound in &predicate.bounds {
                let trait_name = bound
                    .trait_ref
                    .path
                    .last()
                    .map(|id| id.name.clone())
                    .unwrap_or_default();
                if trait_name.is_empty() {
                    continue;
                }
                let args = bound
                    .trait_ref
                    .generics
                    .as_deref()
                    .unwrap_or_default()
                    .iter()
                    .map(|arg| Type::from_ast(arg).substitute(mapping))
                    .collect::<Vec<_>>();
                // An error names a parameter that is still open.
                let shown = || -> Vec<Type> {
                    let declared = bound.trait_ref.generics.iter().flatten().map(Type::from_ast);
                    let known = args.iter().zip(declared);
                    known.map(|(arg, declared)| if arg.contains_unknown() { declared } else { arg.clone() }).collect()
                };
                if let Some(parameter) = &parameter {
                    if !self.has_trait_impl(&trait_name, &bounded, &args, 0) {
                        let required = match shown().first() {
                            Some(signature) if trait_name == crate::traits::BUILTIN_CALLABLE => {
                                signature.to_string()
                            }
                            _ => msg::bound_text(&trait_name, &shown()),
                        };
                        let reason = msg::required_bound(callee, &predicate.bounded);
                        self.error(msg::parameter_lacks_bound(parameter, &required, &reason), span);
                        ok = false;
                    }
                    continue;
                }
                let has_impl = self.has_trait_impl(&trait_name, &bounded, &args, 0);
                if !has_impl && trait_name == crate::traits::BUILTIN_CALLABLE {
                    let bound = shown().first().cloned().unwrap_or(Type::Unknown);
                    let message = match self.callable_signature(&bounded) {
                        Some((_, true)) => msg::callable_bound_call_once(&bound),
                        Some((found, false)) => msg::callable_bound_mismatch(&bound, &found),
                        None => msg::callable_bound_not_callable(&bound, &bounded),
                    };
                    self.error(message, span);
                    ok = false;
                } else if !has_impl && trait_name == crate::traits::BUILTIN_COPY && args.is_empty() {
                    self.error(msg::bound_requires_copy(&bounded), span);
                    ok = false;
                } else if !has_impl && let Some(missing) = self.alias_missing_trait(&trait_name, &bounded, &args) {
                    let through = format!(" (through trait alias `{trait_name}`)");
                    let reason = msg::required_bound(callee, &predicate.bounded);
                    self.error(msg::unmet_bound(&bounded, &missing, &through, &reason), span);
                    ok = false;
                } else if !has_impl {
                    let required = msg::bound_text(&trait_name, &shown());
                    let reason = msg::required_bound(callee, &predicate.bounded);
                    self.error(msg::unmet_bound(&bounded, &required, "", &reason), span);
                    ok = false;
                }
            }
        }
        ok
    }

    /// When a call returns a borrowing lambda inside its result (`map`
    /// storing its `F` in `MapIter`), the parameters that bring such a
    /// lambda in, and whether any of its borrows is mutable. The borrow
    /// checker then lets the result inherit those arguments' borrows (#217).
    fn lambda_carrier_parameters(
        &self,
        params: &[Type],
        mapping: &HashMap<String, Type>,
        return_type: &Type,
    ) -> Option<(bool, Vec<usize>)> {
        let returned = self.lambda_borrows_in(return_type)?;
        let indices: Vec<usize> = params
            .iter()
            .enumerate()
            .filter(|(_, param)| {
                self.lambda_borrows_in(&param.substitute(mapping)).is_some()
            })
            .map(|(index, _)| index)
            .collect();
        (!indices.is_empty()).then_some((returned, indices))
    }

    fn record_function_monomorph(
        &mut self,
        candidate: &FunctionSig,
        mapping: &HashMap<String, Type>,
        span: Span,
    ) {
        if candidate.type_params.is_empty() {
            return;
        }
        if !self.mapping_is_concrete(mapping, &candidate.type_params) {
            return;
        }
        self.monomorph_requests.push(MonomorphRequest::Function {
            source: candidate.source.clone(),
            type_params: candidate.type_params.clone(),
            mapping: mapping.clone(),
            call_span: span,
            is_imported: candidate.is_imported,
        });
    }

    fn record_method_monomorph(
        &mut self,
        candidate: &MethodSig,
        mapping: &HashMap<String, Type>,
        span: Span,
    ) {
        if candidate.type_params.is_empty() && candidate.source_impl.generics.is_none() {
            return;
        }
        if !self.mapping_is_concrete(mapping, &candidate.type_params) {
            return;
        }
        self.monomorph_requests.push(MonomorphRequest::ImplMethod {
            impl_item: candidate.source_impl.clone(),
            method: candidate.source_method.clone(),
            mapping: mapping.clone(),
            call_span: span,
        });
    }

    fn mapping_is_concrete(&self, mapping: &HashMap<String, Type>, type_params: &[String]) -> bool {
        type_params.iter().all(|param| {
            mapping
                .get(param)
                .is_some_and(|ty| self.is_concrete_type(ty))
        })
    }

    /// A type parameter in scope is not concrete, also if a type has its name.
    fn is_concrete_type(&self, ty: &Type) -> bool {
        let is_open = |name: &String| self.current_type_params.contains(name) || !self.known_types.contains(name);
        !ty.any(&|part| match part {
            Type::Named { path, .. } => path.len() == 1 && is_open(&path[0]),
            part => *part == Type::Unknown,
        })
    }

    /// Byte-sized element types. `char` is deliberately absent: it is a
    /// 32-bit Unicode scalar, so treating it as byte-like would let a `u8*`
    /// pass as a `char*` and a char store would write four bytes into a
    /// one-byte buffer.
    pub(crate) fn is_byte_element(ty: &Type) -> bool {
        matches!(
            ty,
            Type::Primitive(ast::PrimitiveType::U8 | ast::PrimitiveType::I8)
        )
    }

    /// True when two distinct primitive pointees differ in layout: a value
    /// cast between them converts, but a pointer to one cannot stand in for
    /// a pointer to the other (`&mut i64` over an `i32` writes 8 bytes).
    fn pointee_layouts_differ(from: &Type, to: &Type) -> bool {
        matches!((from, to), (Type::Primitive(a), Type::Primitive(b))
            if a != b && !(Self::is_byte_element(from) && Self::is_byte_element(to)))
    }

    pub(crate) fn can_coerce_to_slice(&self, found: &Type, expected_elem: &Type) -> bool {
        match found {
            Type::Slice { element } => {
                self.slice_element_matches(expected_elem, element)
                    || (Self::is_byte_element(expected_elem) && Self::is_byte_element(element))
            }
            Type::Primitive(ast::PrimitiveType::Str) => Self::is_byte_element(expected_elem),
            Type::Named { path, generics } => {
                if path.last().map(|s| s.as_str()) == Some("String") && generics.is_empty() {
                    Self::is_byte_element(expected_elem)
                } else if path.last().map(|s| s.as_str()) == Some("Vec") && generics.len() == 1 {
                    self.slice_element_matches(expected_elem, &generics[0])
                        || (Self::is_byte_element(expected_elem) && Self::is_byte_element(&generics[0]))
                } else {
                    false
                }
            }
            Type::Reference { inner, .. } | Type::Pointer { inner, .. } => {
                if Self::is_byte_element(inner) && Self::is_byte_element(expected_elem) {
                    true
                } else {
                    self.can_coerce_to_slice(inner, expected_elem)
                }
            }
            Type::Array { element, .. } => {
                self.slice_element_matches(expected_elem, element)
                    || (Self::is_byte_element(expected_elem) && Self::is_byte_element(element))
            }
            _ => false,
        }
    }

    /// True when a view of `found` elements can be read as `expected`
    /// elements without copying. Scalars must match exactly: widening one
    /// value is lossless, but a view reuses the same bytes (#214).
    fn slice_element_matches(&self, expected: &Type, found: &Type) -> bool {
        // A view reuses the elements in place, so every scalar inside them
        // must already have the expected representation (#214).
        match (expected, found) {
            (Type::Primitive(e), Type::Primitive(f)) => e == f,
            (Type::Tuple(e), Type::Tuple(f)) => {
                e.len() == f.len()
                    && e.iter().zip(f).all(|(e, f)| self.slice_element_matches(e, f))
            }
            (
                Type::Array { element: e, size: es },
                Type::Array { element: f, size: fs },
            ) => es == fs && self.slice_element_matches(e, f),
            // Writable slice views are invariant in pointer mutability:
            // widening `T*` to `const T*` inside a slice would allow storing a
            // `const T*` into a `T*` slot.
            (
                Type::Pointer { is_mutable: false, .. },
                Type::Pointer { is_mutable: true, .. },
            ) => false,
            _ => self.is_assignable(expected, found),
        }
    }

    /// Whether the numbers in `found` have the types that `expected` has there.
    /// A `&T` borrows a value as it is, so no number in it is converted.
    fn lends_same_numbers(found: &Type, expected: &Type) -> bool {
        match (found, expected) {
            (Type::Primitive(ast::PrimitiveType::Str), _) | (_, Type::Primitive(ast::PrimitiveType::Str)) => true,
            (Type::Primitive(found), Type::Primitive(expected)) => found == expected,
            (Type::Tuple(found), Type::Tuple(expected)) => {
                found.iter().zip(expected).all(|(found, expected)| Self::lends_same_numbers(found, expected))
            }
            _ => true,
        }
    }

    /// Whether `from` lends a slice to `to`, a slice or a shared pointer or
    /// reference to one.
    fn coerces_to_slice_view(&self, from: &Type, to: &Type) -> bool {
        let slice = match to {
            Type::Reference { is_mutable: false, inner } | Type::Pointer { is_mutable: false, inner, .. } => {
                inner.as_ref()
            }
            other => other,
        };
        matches!(slice, Type::Slice { element } if self.can_coerce_to_slice(from, element))
    }

    fn is_assignable(&self, expected: &Type, found: &Type) -> bool {
        if expected == found || Self::void_compatible(expected, found) {
            return true;
        }

        if self.coerces_to_slice_view(found, expected) {
            return true;
        }
        if let Type::Pointer { inner: e_inner, .. } | Type::Reference { inner: e_inner, .. } =
            expected
        {
            if let Type::Array {
                element: f_elem, ..
            } = found
            {
                if e_inner == f_elem || self.slice_element_matches(e_inner, f_elem) {
                    return true;
                }
            }
        }

        // References and pointers share the same representation: a reference
        // is accepted where a pointer is expected and vice versa (legacy `&x`
        // expressions type as Pointer while `&T` params are Reference).
        // Non-volatile pointers only (a volatile pointee must not silently
        // become a plain reference).
        let view_compatible = match (expected, found) {
            (
                Type::Reference { inner: e_inner, .. },
                Type::Pointer {
                    inner: f_inner,
                    is_volatile,
                    ..
                },
            ) => {
                // Transparent reborrow (mirrors inference above): a pointer
                // to a reference used as a reference dereferences through.
                !is_volatile
                    && match f_inner.as_ref() {
                        Type::Reference { inner: deref, .. } => e_inner.as_ref() == deref.as_ref(),
                        _ => e_inner == f_inner,
                    }
            }
            (
                Type::Pointer {
                    inner: e_inner,
                    is_volatile,
                    ..
                },
                Type::Reference { inner: f_inner, .. },
            ) => !is_volatile && e_inner == f_inner,
            // Mutable references coerce to immutable ones.
            (
                Type::Reference {
                    is_mutable,
                    inner: e_inner,
                },
                Type::Reference {
                    is_mutable: f_mut,
                    inner: f_inner,
                },
            ) => (!*is_mutable || *f_mut) && e_inner == f_inner,
            (
                Type::Pointer {
                    is_mutable: false,
                    is_volatile: to_vol,
                    inner: to_inner,
                },
                Type::Pointer {
                    is_mutable: true,
                    is_volatile: from_vol,
                    inner: from_inner,
                },
            ) if to_inner == from_inner => !*to_vol && !*from_vol,
            // Byte pointers (u8*/i8*) convert implicitly; a mutable source
            // may become a const target, never the reverse. Volatile pointees
            // must not silently become plain pointers. `char*` is excluded:
            // a char is four bytes wide, so the pointers do not alias.
            (
                Type::Pointer {
                    is_mutable: to_mut,
                    is_volatile: to_vol,
                    inner: to_inner,
                },
                Type::Pointer {
                    is_mutable: from_mut,
                    is_volatile: from_vol,
                    inner: from_inner,
                },
            ) if Self::is_byte_element(to_inner.as_ref())
                && Self::is_byte_element(from_inner.as_ref()) =>
            {
                !*to_vol && !*from_vol && (!*to_mut || *from_mut)
            }
            // str and u8* are the same byte pointer: convert implicitly in
            // both directions (str is a non-owning view of a NUL-terminated
            // byte buffer, so mutable u8* is accepted as well).
            (Type::Primitive(ast::PrimitiveType::Str), Type::Pointer { inner, .. }) => {
                Self::is_byte_element(inner.as_ref())
            }
            (Type::Pointer { inner, .. }, Type::Primitive(ast::PrimitiveType::Str)) => {
                Self::is_byte_element(inner.as_ref())
            }
            (Type::Primitive(ast::PrimitiveType::Str), Type::Slice { element }) => {
                Self::is_byte_element(element.as_ref())
            }
            (Type::Slice { element }, Type::Primitive(ast::PrimitiveType::Str)) => {
                Self::is_byte_element(element.as_ref())
            }
            (Type::Pointer { inner, .. }, Type::Slice { element }) => {
                Self::is_byte_element(inner.as_ref())
                    && Self::is_byte_element(element.as_ref())
            }
            _ => false,
        };
        if view_compatible {
            return true;
        }
        if let (Type::Primitive(expected_p), Type::Primitive(found_p)) = (expected, found)
            && let Some(loss) = Self::scalar_conversion_loss(found_p, expected_p)
        {
            return loss.is_none();
        }
        if let (Type::Tuple(expected_items), Type::Tuple(found_items)) = (expected, found) {
            if expected_items.len() == found_items.len()
                && expected_items
                    .iter()
                    .zip(found_items.iter())
                    .all(|(e, f)| self.is_assignable(e, f) || self.is_implicitly_castable(f, e))
            {
                return true;
            }
        }
        false
    }

    fn infer_type_params(
        &self,
        expected: &Type,
        found: &Type,
        type_params: &[String],
        mapping: &mut HashMap<String, Type>,
    ) -> bool {
        if *found == Type::Null {
            // `null` fits a nullable target or an open type parameter without
            // binding any type parameter itself; references are never nullable.
            if let Type::Named { path, generics } = expected
                && path.len() == 1
                && type_params.contains(&path[0])
                && generics.is_empty()
            {
                return mapping.get(&path[0]).is_none_or(Type::is_nullable);
            }
            return expected.is_nullable();
        }
        if let Type::Named { path, generics } = expected
            && path.len() == 1
            && type_params.contains(&path[0])
            && generics.is_empty()
        {
            if let Some(existing) = mapping.get(&path[0]) {
                return existing == found;
            }
            mapping.insert(path[0].clone(), found.clone());
            return true;
        }

        let infer = |expected: &Type, found: &Type, mapping: &mut HashMap<String, Type>| {
            self.infer_type_params(expected, found, type_params, mapping)
        };
        let all = |expected: &[Type], found: &[Type], mapping: &mut HashMap<String, Type>| {
            expected.len() == found.len()
                && expected.iter().zip(found).all(|(expected, found)| infer(expected, found, mapping))
        };
        match (expected, found) {
            (Type::Array { element, size }, Type::Array { element: other, size: len }) => {
                size == len && infer(element, other, mapping)
            }
            (Type::Primitive(_), _) | (Type::Unit, _) => {
                expected == found || Self::void_compatible(expected, found)
            }
            (Type::Pointer { is_mutable, inner, .. }, Type::Primitive(ast::PrimitiveType::Str)) => {
                !*is_mutable && Self::is_byte_element(inner)
            }
            (
                Type::Named { path, generics },
                Type::Named { path: found_path, generics: found_generics },
            ) => {
                if path != found_path {
                    return false;
                }
                // If the expected type has generic arguments but the found type
                // does not, allow the mismatch when the missing generics are
                // all type-parameter references (they'll be inferred from
                // argument types instead).
                if generics.len() != found_generics.len() {
                    return found_generics.is_empty()
                        && generics
                            .iter()
                            .all(|g| g.bare_name().is_some_and(|name| type_params.iter().any(|p| p == name)));
                }
                all(generics, found_generics, mapping)
            }
            (
                Type::Reference { is_mutable, inner },
                Type::Reference { is_mutable: found_mut, inner: found_inner },
            ) => {
                // Mutable references coerce to immutable ones.
                (!*is_mutable || *found_mut) && infer(inner, found_inner, mapping)
            }
            (Type::Reference { inner, .. }, Type::Pointer { inner: found_inner, .. }) => {
                // Address-of always adds a Pointer layer, so a Pointer-typed
                // argument whose pointee is itself a reference (e.g. `&mut r`
                // where r: &mut T) must dereference through before binding:
                // the variable denotes the referent T, not the pointer slot.
                match found_inner.as_ref() {
                    Type::Reference { inner: deref, .. } => infer(inner, deref, mapping),
                    _ => infer(inner, found_inner, mapping),
                }
            }
            (Type::Pointer { inner, .. }, Type::Reference { inner: found_inner, .. }) => {
                infer(inner, found_inner, mapping)
            }
            (
                Type::Pointer { is_mutable, is_volatile, inner },
                Type::Pointer { is_mutable: found_mut, is_volatile: found_volatile, inner: found_inner },
            ) => is_mutable == found_mut && is_volatile == found_volatile && infer(inner, found_inner, mapping),
            (Type::Slice { element }, Type::Slice { element: found } | Type::Array { element: found, .. })
            | (Type::Optional { inner: element }, Type::Optional { inner: found }) => {
                infer(element, found, mapping)
            }
            (Type::Slice { element }, Type::Named { path, generics })
                if path.last().map(|s| s.as_str()) == Some("Vec") && generics.len() == 1 =>
            {
                infer(element, &generics[0], mapping)
            }
            (Type::Slice { .. }, Type::Reference { inner, .. } | Type::Pointer { inner, .. }) => {
                infer(expected, inner, mapping)
            }
            (Type::Reference { inner, .. }, found) if matches!(inner.as_ref(), Type::Slice { .. }) => {
                infer(inner, found, mapping)
            }
            (
                Type::Pointer { inner, .. } | Type::Reference { inner, .. },
                Type::Array { element: found, .. },
            ) => infer(inner, found, mapping),
            (Type::Tuple(items), Type::Tuple(found_items)) => all(items, found_items, mapping),
            (
                Type::Function { params, return_type },
                Type::Function { params: found_params, return_type: found_return },
            ) => all(params, found_params, mapping) && infer(return_type, found_return, mapping),
            (Type::Unknown, _) => true,
            _ => false,
        }
    }

    pub(super) fn is_unchecked_domain_cast(&self, from: &Type, to: &Type) -> bool {
        if from == to
            || matches!(from, Type::Unknown)
            || from
                .bare_name()
                .is_some_and(|name| self.current_type_params.contains(name))
            || self.has_user_cast(from, to)
        {
            return false;
        }
        matches!(to, Type::Primitive(ast::PrimitiveType::Char))
            || (matches!(to, Type::Named { .. }) && self.enum_backing_type(to).is_some())
    }

    fn is_castable(&self, from: &Type, to: &Type) -> bool {
        if from == to {
            return true;
        }
        if matches!(from, Type::Unknown) || matches!(to, Type::Unknown) {
            return true;
        }
        // `(T)0` in a generic body: each instance's concrete cast is checked
        // when it is monomorphized.
        let is_type_param = |ty: &Type| ty.bare_name().is_some_and(|name| self.current_type_params.contains(name));
        if is_type_param(from) || is_type_param(to) {
            return true;
        }
        if self.is_unchecked_domain_cast(from, to) {
            return false;
        }
        if Self::is_void_like(from) || Self::is_void_like(to) {
            return Self::void_compatible(from, to);
        }
        let from_ok = self.enum_backing_type(from).is_some()
            || matches!(
                from,
                Type::Pointer { .. }
                    | Type::Reference { .. }
                    | Type::Function { .. }
                    | Type::Array { .. }
            );
        let to_ok = self.enum_backing_type(to).is_some()
            || matches!(
                to,
                Type::Pointer { .. } | Type::Reference { .. } | Type::Function { .. }
            );
        if from_ok && to_ok {
            return true;
        }
        if let Type::Slice { element } = to {
            if self.can_coerce_to_slice(from, element) {
                return true;
            }
        }
        if let (Some(from_backing), Some(to_backing)) =
            (self.enum_backing_type(from), self.enum_backing_type(to))
            && (!matches!(from, Type::Primitive(_)) || !matches!(to, Type::Primitive(_)))
        {
            return self.is_castable(&Type::Primitive(from_backing), &Type::Primitive(to_backing));
        }
        if self.enum_backing_type(from).is_some() && self.enum_backing_type(to).is_some() {
            return true;
        }
        self.has_user_cast(from, to)
    }

    /// Rejects a raw pointer where a reference is stored, returned or passed:
    /// nothing says that what it points to is alive. `&place` counts as a borrow,
    /// although it has the type of a raw pointer.
    pub(crate) fn reject_raw_pointer(&mut self, value: &ast::Expression, to: &Type) {
        self.reject_raw_pointer_in(value, to, false);
    }

    /// As `reject_raw_pointer`, for an argument and the type of its parameter.
    fn reject_pointer_argument(&mut self, argument: &ast::Expression, param: &Type) {
        self.reject_raw_pointer_in(argument, param, true);
    }

    fn reject_raw_pointer_in(&mut self, value: &ast::Expression, to: &Type, is_argument: bool) {
        if let Type::Reference { is_mutable, inner } = to
            && !matches!(inner.as_ref(), Type::Unknown)
            && let Some(pointer) = self.raw_pointer(value)
        {
            let found = pointer.ty.get().map_or(Type::Unknown, |ty| Type::from_ast(&ty));
            let place = place_text(pointer);
            let message =
                msg::raw_pointer_as_reference(to, *is_mutable, &found, place.as_deref(), is_argument);
            self.error(message, pointer.span);
        } else if let Type::Pointer { is_mutable, is_volatile, inner } = to
            && !matches!(inner.as_ref(), Type::Unknown)
            && let Some(reference) = self.held_reference(value)
        {
            let found = reference.ty.get().map_or(Type::Unknown, |ty| Type::from_ast(&ty));
            let place = place_text(reference);
            let message = msg::reference_as_raw_pointer(
                to,
                inner,
                !*is_mutable,
                *is_volatile,
                &found,
                place.as_deref(),
                is_argument,
            );
            self.error(message, reference.span);
        } else if let Type::Tuple(target_items) = to {
            if let ast::ExpressionKind::Tuple(exprs) = value.kind.as_ref() {
                for (expr, target) in exprs.iter().zip(target_items) {
                    self.reject_raw_pointer_in(expr, target, is_argument);
                }
            } else if let Some(found_ty) = value.ty.get().map(|ty| Type::from_ast(&ty)) {
                self.reject_tuple_pointer_mismatch(&found_ty, to, value.span, is_argument);
            }
        }
    }

    fn reject_tuple_pointer_mismatch(
        &mut self,
        found: &Type,
        target: &Type,
        span: Span,
        is_argument: bool,
    ) {
        match (found, target) {
            (Type::Tuple(found_items), Type::Tuple(target_items)) => {
                for (found_item, target_item) in found_items.iter().zip(target_items) {
                    self.reject_tuple_pointer_mismatch(found_item, target_item, span, is_argument);
                }
            }
            (
                Type::Reference { .. },
                Type::Pointer { is_mutable, is_volatile, inner },
            ) if !matches!(inner.as_ref(), Type::Unknown) => {
                let message = msg::reference_as_raw_pointer(
                    target,
                    inner,
                    !*is_mutable,
                    *is_volatile,
                    found,
                    None,
                    is_argument,
                );
                self.error(message, span);
            }
            (
                Type::Pointer { .. },
                Type::Reference { is_mutable, inner },
            ) if !matches!(inner.as_ref(), Type::Unknown) => {
                let message =
                    msg::raw_pointer_as_reference(target, *is_mutable, found, None, is_argument);
                self.error(message, span);
            }
            _ => {}
        }
    }

    /// The part of `value` that gives it a held reference (`&T` / `&mut T`),
    /// if it has one. `&place` takes an address (`i64* p = &x`) and is allowed.
    fn held_reference<'e>(&self, value: &'e ast::Expression) -> Option<&'e ast::Expression> {
        use ast::ExpressionKind as E;
        let tail = |block: &'e ast::Block| match block.statements.last().map(|last| &last.kind) {
            Some(ast::StatementKind::Expression(value)) => self.held_reference(value),
            _ => None,
        };
        match value.kind.as_ref() {
            E::Reference { .. } => return None,
            E::Ternary { then_expr, else_expr, .. } => {
                return self.held_reference(then_expr).or_else(|| self.held_reference(else_expr));
            }
            E::If { then_branch, else_branch, .. } => {
                return tail(then_branch).or_else(|| else_branch.as_ref().and_then(tail));
            }
            E::Block(block) => return tail(block),
            E::Match { arms, .. } => return arms.iter().find_map(|arm| self.held_reference(&arm.body)),
            E::UnwrapOr { fallback, .. } => return self.held_reference(fallback),
            E::Move(inner) | E::Comptime(inner) => return self.held_reference(inner),
            _ => {}
        }
        let ty = value.ty.get()?;
        matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)).then_some(value)
    }

    /// The part of `value` that gives it a raw pointer, if it has one.
    fn raw_pointer<'e>(&self, value: &'e ast::Expression) -> Option<&'e ast::Expression> {
        use ast::ExpressionKind as E;
        let tail = |block: &'e ast::Block| match block.statements.last().map(|last| &last.kind) {
            Some(ast::StatementKind::Expression(value)) => self.raw_pointer(value),
            _ => None,
        };
        match value.kind.as_ref() {
            E::Reference { .. } => return None,
            E::Ternary { then_expr, else_expr, .. } => {
                return self.raw_pointer(then_expr).or_else(|| self.raw_pointer(else_expr));
            }
            E::If { then_branch, else_branch, .. } => {
                return tail(then_branch).or_else(|| else_branch.as_ref().and_then(tail));
            }
            E::Block(block) => return tail(block),
            E::Match { arms, .. } => return arms.iter().find_map(|arm| self.raw_pointer(&arm.body)),
            E::Move(inner) | E::Comptime(inner) => return self.raw_pointer(inner),
            _ => {}
        }
        let ty = value.ty.get()?;
        if !matches!(ty.kind.as_ref(), ast::TypeKind::Pointer(_)) {
            return None;
        }
        let is_borrow = match value.kind.as_ref() {
            E::Identifier(name) => {
                let scope = self.scopes.iter().rposition(|scope| scope.contains_key(&name.name));
                scope.is_some_and(|scope| self.borrowed_vars[scope].contains(&name.name))
            }
            // A generic function that takes a borrow as its `T` returns one.
            E::Call { arguments, .. } => {
                let declared = self.resolved_callables.get(&site_key(value.span)).map(|call| &call.return_type);
                !matches!(declared, Some(Type::Pointer { .. }))
                    && arguments.iter().any(|argument| {
                        argument.ty.get().is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Pointer(_)))
                            && self.raw_pointer(argument).is_none()
                    })
            }
            _ => false,
        };
        (!is_borrow).then_some(value)
    }

    /// Notes that a user-defined cast converts `value` where it is stored, so
    /// that later passes see the cast written out, or rejects a raw pointer that
    /// is stored as a reference. The elements of a tuple literal are stored one
    /// by one.
    pub(crate) fn record_implicit_cast(&mut self, value: &ast::Expression, from: &Type, to: &Type) {
        if let (ast::ExpressionKind::Tuple(items), Type::Tuple(from), Type::Tuple(to)) = (value.kind.as_ref(), from, to) {
            for ((item, from), to) in items.iter().zip(from).zip(to) {
                self.record_implicit_cast(item, from, to);
            }
        } else if from.strip_refs() != to && self.is_implicitly_castable(from, to) && self.has_user_cast(from, to) {
            self.implicit_casts.insert(site_key(value.span), (from.clone(), to.clone()));
        } else {
            self.reject_raw_pointer(value, to);
        }
    }

    /// Whether a user-defined cast converts `from`, or the value it refers
    /// to, into `to`.
    fn has_user_cast(&self, from: &Type, to: &Type) -> bool {
        let mut from = from;
        while let Type::Reference { inner, .. } = from {
            from = inner.as_ref();
        }
        self.casts.iter().any(|cast| {
            let mut mapping = HashMap::default();
            self.infer_type_params(&cast.from, from, &cast.type_params, &mut mapping)
                && cast.from.substitute(&mapping) == *from
                && cast.to.substitute(&mapping) == *to
                && self.bounds_hold(&cast.bounds, &mapping, 0)
        })
    }

    pub(crate) fn validate_kernel_entry_call(&mut self, span: Span, inner: &ast::Expression) {
        let ast::ExpressionKind::Call {
            function,
            arguments,
        } = inner.kind.as_ref()
        else {
            self.error("@kernel_entry argument must be a function call", inner.span);
            return;
        };
        let ast::ExpressionKind::Identifier(id) = function.kind.as_ref() else {
            self.error("@kernel_entry callee must be a named free function", function.span);
            return;
        };
        let is_var = self.scopes.iter().rev().any(|s| s.contains_key(&id.name))
            || self.global_variables.contains_key(&id.name)
            || self.extern_variables.contains_key(&id.name);
        if is_var {
            self.error(
                format!(
                    "@kernel_entry callee '{}' must be a free function, not a variable",
                    id.name
                ),
                function.span,
            );
            return;
        }
        if !self.functions.contains_key(&id.name) && !self.imported_functions.contains_key(&id.name) {
            self.error(
                format!(
                    "@kernel_entry callee '{}' does not name a free function",
                    id.name
                ),
                function.span,
            );
            return;
        }
        let _ = self.check_expr(inner, None);

        // Validate every concrete uniform type in a lowered `#[kernel]` argument
        // block. Naming a view already validated its element type.
        if id.name.starts_with("__kernel_entry_")
            && let Some(first_arg) = arguments.first()
            && let Some(ast_ty) = first_arg.ty.get()
        {
            let args_ty = Type::from_ast(&ast_ty);
            if let Type::Named { path, generics } = &args_ty
                && let Some(struct_name) = path.last()
                && let Some(def) = self.struct_defs.get(struct_name).cloned()
            {
                let mapping = type_mapping(&def.type_params, generics);
                for (field_name, field_ty) in &def.fields {
                    if !field_name.starts_with("__agk_u_") {
                        continue;
                    }
                    let uniform = field_ty.substitute(&mapping);
                    if let Err(reason) = self.check_kernel_data_type(&uniform, &mut Vec::new(), 0) {
                        self.error(msg::kernel_uniform(&reason), span);
                    }
                }
            }
        }
    }

    fn check_kernel_data_type(
        &self,
        ty: &Type,
        visiting: &mut Vec<Type>,
        depth: usize,
    ) -> Result<(), String> {
        if depth >= 64 {
            return Err("type nesting exceeds maximum depth (64)".to_string());
        }
        match ty {
            Type::Primitive(p) => match p {
                ast::PrimitiveType::Str => Err("type 'str' contains a host pointer".to_string()),
                ast::PrimitiveType::Void => Err("type 'void' is not valid kernel data".to_string()),
                _ => Ok(()),
            },
            Type::Unit => Ok(()),
            Type::Array { element, .. } => {
                self.check_kernel_data_type(element, visiting, depth + 1)
            }
            Type::Optional { inner } => self.check_kernel_data_type(inner, visiting, depth + 1),
            Type::Tuple(items) => {
                for item in items {
                    self.check_kernel_data_type(item, visiting, depth + 1)?;
                }
                Ok(())
            }
            Type::Pointer { .. } => {
                Err("raw pointer types cannot be passed as kernel elements or uniforms".to_string())
            }
            Type::Reference { .. } => {
                Err("reference types cannot be passed as kernel elements or uniforms".to_string())
            }
            Type::Slice { .. } => {
                Err("slice types cannot be passed as kernel elements or uniforms".to_string())
            }
            Type::Function { .. } => {
                Err("function pointers cannot be passed as kernel elements or uniforms".to_string())
            }
            Type::Task(_) => {
                Err("Task handles cannot be passed as kernel elements or uniforms".to_string())
            }
            Type::Never | Type::Null | Type::Unknown => Ok(()),
            Type::Named { path, generics } => {
                let Some(name) = path.last() else {
                    return Err("unnamed type is not valid kernel data".to_string());
                };
                if self.drop_owner_bases.contains(name) {
                    return Err(format!(
                        "owning type '{}' implements Drop and cannot be shared across kernel invocations",
                        name
                    ));
                }
                if visiting.iter().any(|v| v == ty) {
                    return Ok(());
                }
                visiting.push(ty.clone());
                // Every field or payload the instantiation stores, under its name.
                let parts: Vec<(&str, &str, Type)> = if let Some(def) = self.struct_defs.get(name) {
                    let mapping = type_mapping(&def.type_params, generics);
                    def.fields
                        .iter()
                        .map(|(field, ty)| ("field", field.as_str(), ty.substitute(&mapping)))
                        .collect()
                } else if let Some(def) = self.enum_defs.get(name) {
                    let mapping = type_mapping(&def.type_params, generics);
                    def.variants
                        .iter()
                        .flat_map(|(variant, info)| {
                            info.payload.iter().map(move |payload| (variant.as_str(), payload))
                        })
                        .map(|(variant, payload)| ("variant", variant, Type::from_ast(payload).substitute(&mapping)))
                        .collect()
                } else if let Some(parts) = self.private_import_parts(name, generics) {
                    parts
                } else {
                    visiting.pop();
                    return Err(format!(
                        "type '{}' has no visible struct or enum definition and cannot be verified as pointer-free kernel data",
                        name
                    ));
                };
                let res = parts.iter().try_for_each(|(kind, part, ty)| {
                    self.check_kernel_data_type(ty, visiting, depth + 1)
                        .map_err(|reason| format!("{kind} '{name}.{part}': {reason}"))
                });
                visiting.pop();
                res
            }
        }
    }

    /// What a private struct or enum of an imported module stores, as a public
    /// type of that module can hold one. Two modules can use the same name, so
    /// this lists the parts of each. `None` for an owner or an unknown type.
    fn private_import_parts(&self, name: &str, generics: &[Type]) -> Option<Vec<(&str, &str, Type)>> {
        let private = || self.imported_modules.iter().flat_map(|module| &module.internal_exports);
        let drops = |export: &ModuleExport| {
            export.impl_trait.as_deref() == Some("Drop")
                && export.name.split("::").next().and_then(|owner| owner.split('<').next()) == Some(name)
        };
        if private().any(drops) {
            return None;
        }
        let mut parts = None;
        for export in private().filter(|export| export.name == name) {
            if !matches!(export.kind, ExportKind::Struct | ExportKind::Enum) {
                continue;
            }
            let mapping = type_mapping(&export.type_params, generics);
            let fields = export.fields.iter().map(|field| ("field", field.name.as_str(), &field.type_key));
            let payloads = export.enum_variants.iter().flat_map(|variant| {
                variant.payload_types.iter().map(|key| ("variant", variant.name.as_str(), key))
            });
            for (kind, part, key) in fields.chain(payloads) {
                let ty = Type::from_canonical_key(key).ok()?.substitute(&mapping);
                parts.get_or_insert_with(Vec::new).push((kind, part, ty));
            }
            parts.get_or_insert_with(Vec::new);
        }
        parts
    }

    pub(crate) fn size_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        let messages = [msg::SIZE_EXACTLY_ONE, msg::SIZE_EXPRESSION];
        self.layout_typeck(expr, args, messages, ("size", "size of"), |layout| layout.size)
    }

    pub(crate) fn align_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        let messages = [msg::ALIGN_EXACTLY_ONE, msg::ALIGN_EXPRESSION];
        self.layout_typeck(expr, args, messages, ("alignment", "alignment of"), |layout| layout.align)
    }

    /// `@size(T)` and `@align(T)`: both are an `i64`, known now or at monomorphization.
    fn layout_typeck(
        &mut self,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
        [arity, operand]: [&str; 2],
        (what, what_of): (&str, &str),
        part: fn(TypeLayout) -> Option<usize>,
    ) -> Type {
        if args.len() != 1 {
            self.error(arity, expr.span);
            return Type::Unknown;
        }
        let Some(ast::MacroArg::Expression(inner_expr)) = args.first() else {
            self.error(operand, expr.span);
            return Type::Unknown;
        };
        let Some(ty) = self.resolve_type_name(inner_expr) else {
            // Could be a generic type parameter — defer to codegen
            if matches!(inner_expr.kind.as_ref(), ast::ExpressionKind::Identifier(_)) {
                return Type::Primitive(ast::PrimitiveType::I64);
            }
            self.error(
                format!("cannot determine {what}: argument is not a known type name or variable"),
                expr.span,
            );
            return Type::Unknown;
        };
        if matches!(ty, Type::Unit | Type::Primitive(ast::PrimitiveType::Void)) {
            self.error(format!("cannot determine {what_of} type void"), expr.span);
            return Type::Unknown;
        }
        if !inner_expr.ty.is_set() && ty != Type::Unknown {
            set_expression_type(inner_expr, ty.clone());
        }
        // A named type (struct/enum/type parameter) or a compound type
        // containing one (e.g. `Pair[5]`, `T[3]`, `[T, i32]`) resolves its
        // exact ABI layout at monomorphization / codegen.
        if part(self.type_ctx.layout_of(&ty)).is_some() || Self::has_deferred_layout(&ty) {
            Type::Primitive(ast::PrimitiveType::I64)
        } else {
            self.error(format!("cannot determine {what_of} type {ty}"), expr.span);
            Type::Unknown
        }
    }

    fn has_deferred_layout(ty: &Type) -> bool {
        match ty {
            Type::Named { .. } => true,
            Type::Array { element, .. } | Type::Optional { inner: element } => {
                Self::has_deferred_layout(element)
            }
            Type::Tuple(items) => items.iter().any(Self::has_deferred_layout),
            _ => false,
        }
    }

    pub(crate) fn hash_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        if args.len() != 1 {
            self.error(msg::HASH_EXACTLY_ONE, expr.span);
            return Type::Unknown;
        }
        let Some(ast::MacroArg::Expression(inner_expr)) = args.first() else {
            self.error(msg::HASH_EXPRESSION, expr.span);
            return Type::Unknown;
        };
        // Type-check the inner expression (emits errors if invalid, returns type)
        let _ = self.check_expr(inner_expr, None);
        // @hash always returns i64
        Type::Primitive(ast::PrimitiveType::I64)
    }

    pub(crate) fn memcpy_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        self.memory_typeck(expr, args, msg::MEMCPY_EXPECTS_THREE)
    }

    pub(crate) fn memset_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        self.memory_typeck(expr, args, msg::MEMSET_EXPECTS_THREE)
    }

    pub(crate) fn memmove_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        self.memory_typeck(expr, args, msg::MEMMOVE_EXPECTS_THREE)
    }

    /// `@memcpy`, `@memset` and `@memmove` return the destination pointer (u8*).
    fn memory_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg], arity: &str) -> Type {
        if args.len() != 3 {
            self.error(arity, expr.span);
            return Type::Unknown;
        }
        self.check_macro_operands(args);
        Type::Pointer {
            is_mutable: true,
            is_volatile: false,
            inner: Box::new(Type::Primitive(ast::PrimitiveType::U8)),
        }
    }

    fn check_macro_operands(&mut self, args: &[ast::MacroArg]) {
        for arg in args {
            if let ast::MacroArg::Expression(e) = arg {
                self.check_expr(e, None);
            }
        }
    }

    pub(crate) fn drop_in_place_typeck(
        &mut self,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        if args.len() != 2 && args.len() != 3 {
            self.error(
                format!(
                    "@drop_in_place expects 2 or 3 arguments, got {}",
                    args.len()
                ),
                expr.span,
            );
            return Type::Unknown;
        }
        // A leading type argument is not checked as a value.
        self.check_macro_operands(&args[args.len() - 2..]);
        Type::Primitive(ast::PrimitiveType::Void)
    }

    pub(crate) fn json_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        if !(1..=2).contains(&args.len()) {
            self.error(msg::JSON_ARG_COUNT, expr.span);
            return Type::Unknown;
        }

        let value_expr = match &args[0] {
            ast::MacroArg::Expression(value) => value,
            _ => {
                self.error(msg::JSON_EXPRESSION, expr.span);
                return Type::Unknown;
            }
        };
        let value_ty = self.check_expr(value_expr, None);
        let owner_ty = Self::json_owner_type(&value_ty);
        if !self.has_trait_impl("ToJson", &owner_ty, &[], 0) {
            self.error(
                format!("type {} does not implement ToJson", owner_ty),
                value_expr.span,
            );
        }

        if args.len() == 2 {
            match &args[1] {
                ast::MacroArg::Expression(prefix) => {
                    let prefix_ty = self.check_expr(prefix, None);
                    if prefix_ty != Type::Primitive(ast::PrimitiveType::Str) {
                        self.error(msg::JSON_PREFIX_TYPE, prefix.span);
                    }
                }
                _ => self.error(msg::JSON_PREFIX_STRING, expr.span),
            }
        }

        Type::Primitive(ast::PrimitiveType::Str)
    }

    pub(crate) fn json_from_typeck(
        &mut self,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        if args.len() != 2 {
            self.error(msg::FROM_JSON_ARG_COUNT, expr.span);
            return Type::Unknown;
        }
        let target = match &args[0] {
            ast::MacroArg::Expression(target) => target,
            _ => {
                self.error(msg::FROM_JSON_TARGET, expr.span);
                return Type::Unknown;
            }
        };
        let target_ty = match target.kind.as_ref() {
            ast::ExpressionKind::TypeName(ty) => Type::from_ast(ty),
            ast::ExpressionKind::Identifier(identifier) => {
                if let Some(primitive) = crate::types::parse_primitive_name(&identifier.name) {
                    Type::Primitive(primitive)
                } else if self.known_types.contains(&identifier.name) {
                    Type::Named {
                        path: vec![identifier.name.clone()],
                        generics: Vec::new(),
                    }
                } else {
                    Type::Unknown
                }
            }
            _ => Type::Unknown,
        };
        if target_ty == Type::Unknown {
            self.error(msg::FROM_JSON_NAMED_TARGET, target.span);
            return Type::Unknown;
        }
        let input = match &args[1] {
            ast::MacroArg::Expression(input) => input,
            _ => {
                self.error(msg::FROM_JSON_INPUT, expr.span);
                return Type::Unknown;
            }
        };
        if self.check_expr(input, None) != Type::Primitive(ast::PrimitiveType::Str) {
            self.error(msg::FROM_JSON_INPUT_TYPE, input.span);
        }
        if !self.has_trait_impl("FromJson", &target_ty, &[], 0) {
            self.error(
                format!("type {} does not implement FromJson", target_ty),
                target.span,
            );
        }
        Type::Named {
            path: vec!["Result".to_string()],
            generics: vec![
                target_ty,
                Type::Named {
                    path: vec!["JsonError".to_string()],
                    generics: Vec::new(),
                },
            ],
        }
    }

    fn json_owner_type(ty: &Type) -> Type {
        match ty {
            Type::Reference { inner, .. } | Type::Pointer { inner, .. } => {
                Self::json_owner_type(inner)
            }
            _ => ty.clone(),
        }
    }

    /// The first trait of alias `trait_name` (with its arguments) that `ty`
    /// lacks, or None when `trait_name` is not an alias.
    fn alias_missing_trait(&self, trait_name: &str, ty: &Type, args: &[Type]) -> Option<String> {
        let (params, supers) = self.trait_aliases.get(trait_name)?;
        let mut mapping: HashMap<String, Type> =
            params.iter().cloned().zip(args.iter().cloned()).collect();
        mapping.insert("Self".to_string(), ty.clone());
        supers.iter().find_map(|(name, super_args)| {
            let super_args: Vec<Type> =
                super_args.iter().map(|arg| arg.substitute(&mapping)).collect();
            if self.has_trait_impl(name, ty, &super_args, 1) {
                return None;
            }
            Some(if super_args.is_empty() {
                name.clone()
            } else {
                let args: Vec<String> = super_args.iter().map(ToString::to_string).collect();
                format!("{}<{}>", name, args.join(", "))
            })
        })
    }

    /// Whether `known` is `wanted`, whose parts that are not inferred yet
    /// (`Unknown`) match any type.
    fn could_be(&self, wanted: &Type, known: &Type) -> bool {
        wanted == known
            || wanted.contains_unknown() && self.infer_type_params(wanted, known, &[], &mut HashMap::default())
    }

    /// Whether `ty` implements the trait. With an argument that is not inferred
    /// yet: whether it does for some type in its place.
    fn has_trait_impl(&self, trait_name: &str, ty: &Type, args: &[Type], depth: usize) -> bool {
        if depth >= MAX_TRAIT_CHECK_DEPTH {
            return false;
        }
        if self.is_declared_bound(ty, trait_name, args) {
            return true;
        }
        if trait_name == crate::traits::BUILTIN_COPY && args.is_empty() {
            return self.type_is_copy(ty);
        }
        if trait_name == crate::traits::BUILTIN_CALLABLE {
            return args.first().is_some_and(|bound| {
                self.callable_signature(ty)
                    .is_some_and(|(signature, once)| !once && self.could_be(bound, &signature))
            });
        }
        if let Some((params, supers)) = self.trait_aliases.get(trait_name) {
            let mut mapping: HashMap<String, Type> =
                params.iter().cloned().zip(args.iter().cloned()).collect();
            mapping.insert("Self".to_string(), ty.clone());
            return supers.iter().all(|(name, super_args)| {
                let super_args: Vec<Type> =
                    super_args.iter().map(|arg| arg.substitute(&mapping)).collect();
                self.has_trait_impl(name, ty, &super_args, depth + 1)
            });
        }
        self.source_trait_impls
            .get(trait_name)
            .is_some_and(|implementations| {
                implementations.iter().any(|implementation| {
                    if implementation.args.len() != args.len() {
                        return false;
                    }
                    let mut mapping = implementation.fixed.clone();
                    if !self.infer_type_params(
                        &implementation.owner,
                        ty,
                        &implementation.params,
                        &mut mapping,
                    ) || implementation.owner.substitute(&mapping) != *ty
                    {
                        return false;
                    }
                    for (param, arg) in implementation.args.iter().zip(args) {
                        self.infer_type_params(param, arg, &implementation.params, &mut mapping);
                        if !self.could_be(arg, &param.substitute(&mapping)) {
                            return false;
                        }
                    }
                    if args.iter().any(Type::contains_unknown) {
                        for param in &implementation.params {
                            mapping.entry(param.clone()).or_insert(Type::Unknown);
                        }
                    }
                    self.bounds_hold(&implementation.bounds, &mapping, depth + 1)
                })
            })
    }

    /// Whether every predicate holds under `mapping`, without reporting.
    fn bounds_hold(
        &self,
        bounds: &[TypeBoundPredicate],
        mapping: &HashMap<String, Type>,
        depth: usize,
    ) -> bool {
        bounds.iter().all(|predicate| {
            let bounded = predicate.bounded.substitute(mapping);
            // Nothing is known yet about a type that is not inferred.
            if bounded.contains_unknown() {
                return true;
            }
            predicate.bounds.iter().all(|bound| {
                let name = bound
                    .trait_ref
                    .path
                    .last()
                    .map(|id| id.name.as_str())
                    .unwrap_or_default();
                let args = bound
                    .trait_ref
                    .generics
                    .as_deref()
                    .unwrap_or_default()
                    .iter()
                    .map(|arg| Type::from_ast(arg).substitute(mapping))
                    .collect::<Vec<_>>();
                self.has_trait_impl(name, &bounded, &args, depth)
            })
        })
    }

    pub(crate) fn print_typeck(
        &mut self,
        name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        let fmt_arg_idx = if name == "fprint" { 1 } else { 0 };

        // Minimum args: format string (+ BufWriter for @fprint)
        let min_args = fmt_arg_idx + 1;
        if args.len() < min_args {
            self.error(msg::macro_requires_min_args(name, min_args), expr.span);
            return Type::Unknown;
        }

        // Extract format string
        let placeholder_count = match &args[fmt_arg_idx] {
            ast::MacroArg::Expression(e) => match e.kind.as_ref() {
                ast::ExpressionKind::Literal(ast::Literal::String(s)) => {
                    let segments = crate::builtin_macros::parse_format(s);
                    segments
                        .iter()
                        .filter(|seg| {
                            matches!(seg, crate::builtin_macros::FormatSegment::Placeholder)
                        })
                        .count()
                }
                _ => {
                    self.error(msg::format_string_must_be_literal(), e.span);
                    return Type::Unknown;
                }
            },
            _ => {
                self.error(msg::format_string_must_be_literal(), expr.span);
                return Type::Unknown;
            }
        };

        // Check value arg count
        let value_args_start = fmt_arg_idx + 1;
        let value_args_count = args.len().saturating_sub(value_args_start);

        if placeholder_count != value_args_count {
            self.error(
                msg::macro_expected_format_args(name, placeholder_count, value_args_count),
                expr.span,
            );
            return Type::Unknown;
        }

        self.check_macro_operands(&args[value_args_start..]);

        // For @fprint, also type-check the BufWriter argument
        if name == "fprint"
            && let ast::MacroArg::Expression(e) = &args[0]
        {
            self.check_expr(e, None);
        }

        match name {
            "format" => Type::Named {
                path: vec!["String".to_string()],
                generics: Vec::new(),
            },
            "sprint" => Type::Primitive(ast::PrimitiveType::Str),
            _ => Type::Unit,
        }
    }

    fn resolve_type_name(&mut self, expr: &ast::Expression) -> Option<Type> {
        match &expr.kind.as_ref() {
            ast::ExpressionKind::Identifier(ident) => {
                let builtin = crate::types::parse_primitive_name(&ident.name).map(|primitive| match primitive {
                    ast::PrimitiveType::Void => Type::Unit,
                    primitive => Type::Primitive(primitive),
                });
                if let Some(ty) = builtin {
                    return Some(ty);
                }
                if let Some(ty) = self.lookup_type(&ident.name) {
                    return Some(ty);
                }
                if let Some(alias) = self.type_aliases.get(&ident.name).cloned() {
                    return Some(self.type_from_ast(&alias));
                }
                if self.known_types.contains(&ident.name) {
                    return Some(Type::Named {
                        path: vec![ident.name.clone()],
                        generics: Vec::new(),
                    });
                }
                None
            }
            ast::ExpressionKind::TypeName(ty) => Some(self.type_from_ast(ty)),
            _ => {
                let inner_ty = self.check_expr(expr, None);
                if inner_ty != Type::Unknown {
                    Some(inner_ty)
                } else {
                    None
                }
            }
        }
    }

    fn is_implicitly_castable(&self, from: &Type, to: &Type) -> bool {
        if Self::void_compatible(from, to) {
            return true;
        }
        // A unit enum and an integer (or another enum) convert only with
        // `as`: an integer may name no variant (#214).
        if self.enum_backing_type(from).is_some()
            && self.enum_backing_type(to).is_some()
            && (!matches!(from, Type::Primitive(_)) || !matches!(to, Type::Primitive(_)))
        {
            return from == to;
        }
        if from == to {
            return true;
        }
        if matches!(from, Type::Unknown) || matches!(to, Type::Unknown) {
            return true;
        }
        // Scalars convert implicitly only when no value can change (#214):
        // widening, never narrowing, sign change, float to int or to bool.
        if let (Type::Primitive(from_p), Type::Primitive(to_p)) = (from, to)
            && let Some(loss) = Self::scalar_conversion_loss(from_p, to_p)
        {
            return loss.is_none();
        }
        // User-defined casts. One of a type to itself has to be written.
        if from.strip_refs() != to && self.has_user_cast(from, to) {
            return true;
        }

        if self.coerces_to_slice_view(from, to) {
            return true;
        }
        if let Type::Slice { element } = from {
            if matches!(to, Type::Primitive(ast::PrimitiveType::Str)) && Self::is_byte_element(element)
            {
                return true;
            }
            if let Type::Pointer {
                is_mutable: false,
                inner,
                ..
            } = to
            {
                if self.is_assignable(inner, element)
                    || (Self::is_byte_element(inner) && Self::is_byte_element(element))
                {
                    return true;
                }
            }
        }
        if let Type::Pointer {
            inner: to_inner, ..
        }
        | Type::Reference {
            inner: to_inner, ..
        } = to
        {
            if let Type::Array {
                element: from_elem, ..
            } = from
            {
                if to_inner == from_elem || self.slice_element_matches(to_inner, from_elem) {
                    return true;
                }
            }
        }

        match (from, to) {
            (
                Type::Primitive(ast::PrimitiveType::Str),
                Type::Pointer {
                    is_mutable,
                    is_volatile: _,
                    inner,
                },
            ) => {
                // str is a byte pointer; implicit conversion to const u8* or
                // const i8* (mutable targets require an explicit cast).
                // `char*` is excluded: a char is four bytes wide.
                if *is_mutable {
                    return false;
                }
                Self::is_byte_element(inner.as_ref())
            }
            (Type::Pointer { inner, .. }, Type::Primitive(ast::PrimitiveType::Str)) => {
                Self::is_byte_element(inner.as_ref())
            }
            (
                Type::Pointer {
                    is_mutable: true,
                    is_volatile: from_vol,
                    inner: from_inner,
                },
                Type::Pointer {
                    is_mutable: false,
                    is_volatile: to_vol,
                    inner: to_inner,
                },
            ) if to_inner == from_inner => !*to_vol && !*from_vol,
            // Byte pointers (u8*/i8*) convert implicitly; a mutable source
            // may become a const target, never the reverse. `char*` is
            // excluded: a char is four bytes wide, so the pointers do not
            // alias.
            (
                Type::Pointer {
                    is_mutable: from_mut,
                    is_volatile: from_vol,
                    inner: from_inner,
                },
                Type::Pointer {
                    is_mutable: to_mut,
                    is_volatile: to_vol,
                    inner: to_inner,
                },
            ) if Self::is_byte_element(to_inner.as_ref())
                && Self::is_byte_element(from_inner.as_ref()) =>
            {
                !*to_vol && !*from_vol && (!*to_mut || *from_mut)
            }
            (
                Type::Pointer {
                    is_mutable: from_mut,
                    ..
                },
                Type::Pointer {
                    is_mutable: to_mut,
                    is_volatile: _,
                    inner,
                },
            ) if is_void(inner.as_ref()) => !*to_mut || *from_mut,
            (
                Type::Pointer {
                    is_mutable: from_mut,
                    inner: from_inner,
                    ..
                },
                Type::Reference {
                    is_mutable: to_mut,
                    inner: to_inner,
                },
            )
            | (
                Type::Reference {
                    is_mutable: from_mut,
                    inner: from_inner,
                },
                Type::Pointer {
                    is_mutable: to_mut,
                    inner: to_inner,
                    ..
                },
            )
            | (
                Type::Reference {
                    is_mutable: from_mut,
                    inner: from_inner,
                },
                Type::Reference {
                    is_mutable: to_mut,
                    inner: to_inner,
                },
            ) => {
                (!*to_mut || *from_mut)
                    && (from_inner == to_inner
                        || (!Self::pointee_layouts_differ(from_inner, to_inner)
                            && self.is_implicitly_castable(from_inner, to_inner)))
            }
            (
                from_val,
                Type::Reference {
                    is_mutable: false,
                    inner: to_inner,
                },
            ) if self.is_concrete_type(from_val)
                && (from_val == to_inner.as_ref()
                    || (Self::lends_same_numbers(from_val, to_inner)
                        && self.is_implicitly_castable(from_val, to_inner))) =>
            {
                true
            }
            (
                Type::Pointer { inner, .. },
                Type::Function {
                    params,
                    return_type,
                },
            ) => {
                if let Type::Function {
                    params: from_params,
                    return_type: from_ret,
                } = inner.as_ref()
                {
                    from_params == params && from_ret == return_type
                } else {
                    false
                }
            }
            (
                Type::Function {
                    params,
                    return_type,
                },
                Type::Pointer { inner, .. },
            ) => {
                if let Type::Function {
                    params: to_params,
                    return_type: to_ret,
                } = inner.as_ref()
                {
                    params == to_params && return_type == to_ret
                } else {
                    false
                }
            }
            _ => false,
        }
    }

    /// Bit width and signedness of an integer primitive (`char` is a
    /// 21-bit Unicode scalar held in 32 bits; it counts as unsigned 32).
    pub(super) fn integer_layout(p: &ast::PrimitiveType) -> Option<(u32, bool)> {
        use ast::PrimitiveType as P;
        Some(match p {
            P::I8 => (8, true),
            P::I16 => (16, true),
            P::I32 => (32, true),
            P::I64 => (64, true),
            P::I128 => (128, true),
            P::U8 => (8, false),
            P::U16 => (16, false),
            P::U32 | P::Char => (32, false),
            P::U64 => (64, false),
            P::U128 => (128, false),
            _ => return None,
        })
    }

    /// Mantissa bits (including the implicit bit) of a real or complex
    /// float primitive, used to decide which integers it holds exactly.
    pub(crate) fn float_layout(p: &ast::PrimitiveType) -> Option<(u32, bool)> {
        use ast::PrimitiveType as P;
        Some(match p {
            P::F32 => (24, false),
            P::F64 => (53, false),
            P::F80 => (64, false),
            P::C32 => (24, true),
            P::C64 => (53, true),
            P::C80 => (64, true),
            _ => return None,
        })
    }

    /// Classifies an implicit conversion between scalar primitives (#214).
    /// `None`: not a scalar pair. `Some(None)`: lossless, so it is implicit.
    /// `Some(Some(reason))`: the value can change, so it needs `as`.
    pub(super) fn scalar_conversion_loss(
        from: &ast::PrimitiveType,
        to: &ast::PrimitiveType,
    ) -> Option<Option<&'static str>> {
        use ast::PrimitiveType as P;
        let scalar = |p: &P| {
            Self::integer_layout(p).is_some() || Self::float_layout(p).is_some() || matches!(p, P::Bool)
        };
        if !scalar(from) || !scalar(to) {
            return None;
        }
        if from == to {
            return Some(None);
        }
        if matches!(to, P::Bool) {
            return Some(Some("a conversion to bool tests for zero"));
        }
        if matches!(from, P::Bool) {
            return Some(Some("bool has no implicit numeric value"));
        }
        if matches!(to, P::Char) && !matches!(from, P::U8) {
            return Some(Some("not every value is a Unicode scalar value"));
        }
        if let (Some((from_bits, from_signed)), Some((to_bits, to_signed))) =
            (Self::integer_layout(from), Self::integer_layout(to))
        {
            return Some(if from_signed && !to_signed {
                Some("a negative value changes sign")
            } else if from_signed == to_signed && to_bits >= from_bits
                || !from_signed && to_signed && to_bits > from_bits
            {
                None
            } else if !from_signed && to_signed && to_bits == from_bits {
                Some("a large value changes sign")
            } else {
                Some("narrowing can truncate the value")
            });
        }
        if let (Some((from_bits, from_signed)), Some((mantissa, _))) =
            (Self::integer_layout(from), Self::float_layout(to))
        {
            let value_bits = if from_signed { from_bits - 1 } else { from_bits };
            return Some(if value_bits <= mantissa {
                None
            } else {
                Some("the float cannot hold every value of the integer exactly")
            });
        }
        if let (Some((from_mantissa, from_complex)), Some((to_mantissa, to_complex))) =
            (Self::float_layout(from), Self::float_layout(to))
        {
            return Some(if from_complex && !to_complex {
                Some("a complex to real conversion drops the imaginary part")
            } else if to_mantissa >= from_mantissa {
                None
            } else {
                Some("narrowing can round the value")
            });
        }
        // Float to integer (or char).
        Some(Some("a float to integer conversion truncates the fraction"))
    }

    /// Like `is_implicitly_castable`, for a call argument: a context-typed
    /// literal (`f(1)`, `f('a')`) fills any numeric parameter it fits, as in
    /// a `let`. Integer range checks happen before this (#214).
    fn is_argument_castable(&self, arg: Option<&ast::Expression>, from: &Type, to: &Type) -> bool {
        if *from == Type::Null {
            return to.is_nullable();
        }
        if let (Type::Primitive(from), Type::Primitive(to)) = (from, to)
            && let Some(fits) = Self::scalar_argument_fits(arg, from, to)
        {
            return fits;
        }
        // A literal passed as a `&T` is a `T`.
        if let Type::Reference { is_mutable: false, inner } = to
            && arg.is_some_and(|arg| {
                Self::is_context_typed_literal(arg)
                    || matches!(arg.kind.as_ref(), ast::ExpressionKind::Tuple(_))
            })
        {
            return self.is_argument_castable(arg, from, inner);
        }
        // The literals of a tuple literal take the parameter's element types.
        if let Some(ast::ExpressionKind::Tuple(items)) = arg.map(|arg| arg.kind.as_ref())
            && let (Type::Tuple(from), Type::Tuple(to)) = (from, to)
        {
            return from.len() == to.len()
                && items.iter().zip(from.iter().zip(to)).all(|(item, (from, to))| {
                    let adapts = Self::is_context_typed_literal(item)
                        || matches!(
                            item.kind.as_ref(),
                            ast::ExpressionKind::Literal(ast::Literal::Null)
                                | ast::ExpressionKind::Tuple(_)
                        );
                    from == to || (adapts && self.is_argument_castable(Some(item), from, to))
                });
        }
        self.is_implicitly_castable(from, to)
    }

    fn initializer_rank(
        params: &[Type],
        args: &[ast::Expression],
        variadic: bool,
        conversions: usize,
    ) -> (bool, usize) {
        let misfit = args.iter().enumerate().any(|(i, arg)| {
            let param = params.get(i).or_else(|| params.last().filter(|_| variadic));
            param.is_some_and(|ty| Self::initializer_misfit(ty, arg))
        });
        (misfit, conversions)
    }

    /// Prefer an aggregate for a brace initializer before counting conversions
    /// of the other arguments. Codegen uses the same ordering.
    pub(crate) fn initializer_misfit(param: &Type, arg: &ast::Expression) -> bool {
        matches!(param, Type::Primitive(_))
            && matches!(*arg.kind, ast::ExpressionKind::Initializer { .. })
    }

    /// Whether an argument of primitive type `from` converts to a `to`
    /// parameter, `None` when they are not both scalars. Codegen selects
    /// overloads by the same rule.
    pub(crate) fn scalar_argument_fits(
        arg: Option<&ast::Expression>,
        from: &ast::PrimitiveType,
        to: &ast::PrimitiveType,
    ) -> Option<bool> {
        if let Some(arg) = arg.filter(|arg| Self::is_context_typed_literal(arg)) {
            let is_int = |p: &ast::PrimitiveType| Self::integer_layout(p).is_some();
            let is_float = |p: &ast::PrimitiveType| Self::float_layout(p).is_some();
            // The value must fit the parameter: `f(200 + 100)` does not
            // fill a u8, nor does `f(16777217)` an f32.
            if Self::const_literal_misfit(arg, to).is_some() {
                return Some(false);
            }
            if (!Self::is_layout_macro(arg) || Self::layout_macro_adopts(to))
                && ((is_int(from) && (is_int(to) || is_float(to))) || (is_float(from) && is_float(to)))
                // `1 << 127` is computed as a u128, which no float holds.
                && (*from != ast::PrimitiveType::U128 || is_int(to) || Self::integer_literal_type(arg).is_some())
            {
                return Some(true);
            }
        }
        Self::scalar_conversion_loss(from, to).map(|loss| loss.is_none())
    }

    /// Names the first argument that does not convert to its parameter, with
    /// the reason and the cast that fixes it; empty when none is found.
    /// Positions count from `position_base` + 1, so a one-argument slice
    /// still names its place in the call.
    fn argument_rejection_hint(
        &self,
        arguments: &[ast::Expression],
        arg_types: &[Type],
        params: &[Type],
        position_base: usize,
    ) -> String {
        for (index, ((argument, arg_ty), param)) in
            arguments.iter().zip(arg_types).zip(params).enumerate()
        {
            if self.is_assignable(param, arg_ty)
                || self.is_argument_castable(Some(argument), arg_ty, param)
            {
                continue;
            }
            if *arg_ty == Type::Null {
                return if matches!(param, Type::Reference { .. }) {
                    format!("; {}", msg::null_for_reference(param))
                } else {
                    format!("; {}", msg::null_for_non_pointer(param))
                };
            }
            if Self::is_context_typed_literal(argument)
                && let Type::Primitive(param_prim) = param
                && let Some(Some(value)) = Self::const_literal_misfit(argument, param_prim)
            {
                return msg::argument_value_does_not_fit(position_base + index + 1, value, param);
            }
            if let Type::Reference { inner, is_mutable } = param
                && !Self::lends_same_numbers(arg_ty, inner)
            {
                return msg::borrowed_argument_type(position_base + index + 1, param, arg_ty, inner, *is_mutable);
            }
            let note = self.lossy_conversion_note(arg_ty, param);
            if !note.is_empty() {
                return msg::argument_conversion_hint(position_base + index + 1, &note);
            }
            return String::new();
        }
        String::new()
    }

    /// Explains why `from` does not convert to `to` implicitly when both are
    /// scalars and the conversion could change the value, naming the `as`
    /// fix (#214). Empty when the pair is not a lossy scalar conversion.
    fn lossy_conversion_note(&self, from: &Type, to: &Type) -> String {
        let (Some(from_p), Some(to_p)) = (self.enum_backing_type(from), self.enum_backing_type(to))
        else {
            return String::new();
        };
        let is_enum = |ty: &Type| !matches!(ty, Type::Primitive(_));
        if is_enum(from) || is_enum(to) {
            if from == to {
                return String::new();
            }
            return msg::enum_integer_conversion_note(to, is_enum(to));
        }
        match Self::scalar_conversion_loss(&from_p, &to_p) {
            Some(Some(reason)) if matches!(to_p, ast::PrimitiveType::Char) => {
                msg::checked_conversion_note(from, to, reason)
            }
            Some(Some(reason)) => msg::lossy_conversion_note(from, to, reason),
            _ => String::new(),
        }
    }

    fn is_numeric_type(&self, ty: &Type) -> bool {
        self.numeric_type(ty).is_some()
    }

    fn is_integer_type(&self, ty: &Type) -> bool {
        self.numeric_type(ty)
            .map(|primitive| is_integer(&Type::Primitive(primitive)))
            .unwrap_or(false)
    }

    /// The receiver parameter type to infer from, and the type it must
    /// match. `target_owner` is the receiver for a pointer owner and its
    /// pointee otherwise.
    fn receiver_inference<'t>(
        receiver_param: &'t Type,
        owner: &Type,
        receiver: &'t Type,
        target_owner: &'t Type,
    ) -> (&'t Type, &'t Type) {
        match receiver_param {
            // By-value `self`, which is a pointer for a pointer owner (`impl S*`).
            _ if receiver_param == owner => (receiver_param, target_owner),
            // `&self` and `*self` name the owner.
            Type::Reference { inner, .. } | Type::Pointer { inner, .. } => (inner, target_owner),
            _ => (receiver_param, receiver),
        }
    }

    fn receiver_compatible(&self, param: &Type, receiver: &Type, score: &mut usize) -> bool {
        match param {
            Type::Reference { inner, .. } => {
                if self.is_assignable(param, receiver) || self.is_assignable(inner, receiver) {
                    true
                } else if self.is_implicitly_castable(receiver, inner) {
                    *score += 1;
                    true
                } else {
                    false
                }
            }
            Type::Pointer { inner, .. } => {
                if self.is_assignable(param, receiver) {
                    true
                } else if self.is_assignable(inner, receiver) {
                    // Allow instance call on value receiver for pointer-self methods:
                    // `T x; x.m()` where method expects `T* self`.
                    true
                } else if self.is_implicitly_castable(receiver, inner) {
                    *score += 1;
                    true
                } else {
                    false
                }
            }
            _ => {
                // A by-value `self` copies out of a pointer or reference.
                let receiver = match receiver {
                    Type::Pointer { inner, .. } | Type::Reference { inner, .. }
                        if self.type_is_copy(inner) =>
                    {
                        *score += 1;
                        inner
                    }
                    _ => receiver,
                };
                if self.is_assignable(param, receiver) {
                    true
                } else if self.is_implicitly_castable(receiver, param) {
                    *score += 1;
                    true
                } else {
                    false
                }
            }
        }
    }

    /// Resolve a bare enum constructor (`Some(x)`, `None`, `Ok(x)`, `Err(x)`)
    /// against the expected type. Returns the constructed enum type and records
    /// a rewrite for the post-typeck AST pass; returns None when the name is
    /// not a recognized constructor or the expected type is not a matching enum.
    fn check_bare_enum_constructor(
        &mut self,
        name: &str,
        arguments: &[&ast::Expression],
        expected: Option<&Type>,
        span: &Span,
    ) -> Option<Type> {
        let (enum_name, variant) = match name {
            "Some" => ("Optional", "Some"),
            "None" => ("Optional", "None"),
            "Ok" => ("Result", "Ok"),
            "Err" => ("Result", "Err"),
            _ => return None,
        };
        // The expected type must be the matching enum with concrete args.
        let (exp_enum_name, exp_generics) = match expected? {
            Type::Named { path, generics } => (path.last()?.as_str(), generics.clone()),
            Type::Optional { inner } => ("Optional", vec![*inner.clone()]),
            _ => return None,
        };
        if exp_enum_name != enum_name {
            return None;
        }
        // Special case: Err(code, message) constructing Result<T, Error> directly.
        if name == "Err" && arguments.len() == 2 {
            let arg0_ty = self.check_expr_with_literal_naturals(arguments[0]);
            let arg1_ty = self.check_expr(
                arguments[1],
                Some(&Type::Primitive(ast::PrimitiveType::Str)),
            );
            if !crate::types::is_integer(&arg0_ty) {
                self.error(
                    format!("Err(code, message) expected integer error code, found {arg0_ty}"),
                    arguments[0].span,
                );
                return None;
            }
            if !crate::types::is_string(&arg1_ty) {
                self.error(
                    format!("Err(code, message) expected str message, found {arg1_ty}"),
                    arguments[1].span,
                );
                return None;
            }
            if let Some(e_ty) = exp_generics.get(1) {
                if let Type::Named { path, .. } = e_ty {
                    if path.last().map(|s| s.as_str()) != Some("Error") {
                        self.error(
                            format!(
                                "Err(code, message) produces Error, but expected error type is {e_ty}"
                            ),
                            *span,
                        );
                        return None;
                    }
                }
            }
            let err_ty = Type::Named {
                path: vec!["Error".to_string()],
                generics: Vec::new(),
            };
            let generics = if !exp_generics.is_empty() {
                vec![exp_generics[0].clone(), err_ty]
            } else {
                vec![Type::Unit, err_ty]
            };
            return Some(self.bare_constructor(*span, enum_name, variant, generics));
        }
        let enum_def = self.enum_defs.get(enum_name)?;
        let variant_info = enum_def.variants.get(variant)?;
        let enum_type_params = enum_def.type_params.clone();
        let payload_types: Vec<Type> = variant_info.payload.iter().map(Type::from_ast).collect();
        if arguments.len() != payload_types.len() {
            self.error(
                msg::variant_arg_count_mismatch(variant, payload_types.len(), arguments.len()),
                *span,
            );
            return None;
        }
        let expected_args: HashMap<String, Type> =
            enum_type_params.iter().cloned().zip(exp_generics.iter().cloned()).collect();
        for (arg, payload) in arguments.iter().zip(&payload_types) {
            let payload = payload.substitute(&expected_args);
            self.check_expr(arg, Some(&payload));
            self.reject_raw_pointer(arg, &payload);
        }
        // Infer generic args: prefer the expected type's concrete args;
        // fall back to inferring from the argument against the payload type.
        let generics: Vec<Type> =
            if exp_generics.len() == enum_type_params.len() && !exp_generics.is_empty() {
                exp_generics.clone()
            } else {
                let mut mapping = HashMap::default();
                for (i, arg) in arguments.iter().enumerate() {
                    if let Some(pt) = payload_types.get(i) {
                        let arg_ty = self.check_expr_with_literal_naturals(arg);
                        if !self.infer_type_params(pt, &arg_ty, &enum_type_params, &mut mapping) {
                            return None;
                        }
                    }
                }
                enum_type_params
                    .iter()
                    .map(|param| {
                        mapping.get(param).cloned().unwrap_or_else(|| Type::Named {
                            path: vec![param.clone()],
                            generics: Vec::new(),
                        })
                    })
                    .collect()
            };
        Some(self.bare_constructor(*span, enum_name, variant, generics))
    }

    /// Records the rewrite of a bare constructor and gives the type it builds.
    fn bare_constructor(&mut self, span: Span, enum_name: &str, variant: &str, generics: Vec<Type>) -> Type {
        self.bare_constructors.insert(
            site_key(span),
            BareConstructorRewrite {
                enum_name: enum_name.to_string(),
                variant: variant.to_string(),
                generics: generics.iter().map(Type::to_ast).collect(),
            },
        );
        Type::Named {
            path: vec![enum_name.to_string()],
            generics,
        }
    }

    fn substitute_self_type(&self, ty: &Type, receiver: &Type) -> Type {
        ty.rewrite(&mut |ty| match ty {
            Type::Named { path, .. } if path.len() == 1 && path[0] == "Self" => Some(receiver.clone()),
            _ => None,
        })
    }

    /// Replaces the bare type parameters of `ty` (`T` in `enum Box2<T>`) with
    /// their concrete arguments, so a payload of `Box2<i32>` binds as `i32`.
    fn substitute_type_params(&self, ty: &Type, mapping: &HashMap<String, Type>) -> Type {
        ty.rewrite(&mut |ty| mapping.get(ty.bare_name()?).cloned())
    }

    fn is_void_like(ty: &Type) -> bool {
        matches!(ty, Type::Unit) || is_void(ty)
    }

    fn void_compatible(expected: &Type, found: &Type) -> bool {
        Self::is_void_like(expected) && Self::is_void_like(found)
    }

    fn reject_plain_void_value_type(&mut self, ty: &Type, span: Span) {
        if is_void(ty) {
            self.error(
                "plain `void` is only valid as a function return type; use `void*` for opaque data",
                span,
            );
        }
    }

    /// WebAssembly has no 80-bit float type: reject `f80`/`c80` anywhere they
    /// enter through source-level types so `agc check` reports a
    /// target-specific message instead of an LLVM lowering failure.
    fn reject_wasm_extended_float(&mut self, ty: &Type, span: Span) {
        if crate::codegen::abi::target_is_wasm(Some(&self.target_triple))
            && ty.contains_extended_float()
        {
            self.error(
                "`f80`/`c80` are not supported on WebAssembly targets: wasm has no 80-bit float type (use `f64`/`c64`)",
                span,
            );
        }
    }

    /// True when `expr` is a number or char literal, optionally negated:
    /// its type comes from the context, like Zig's comptime literals.
    pub(crate) fn is_context_typed_literal(expr: &ast::Expression) -> bool {
        use ast::BinaryOperator as B;
        match expr.kind.as_ref() {
            ast::ExpressionKind::Literal(
                ast::Literal::Integer(_) | ast::Literal::Float(_) | ast::Literal::Char(_),
            ) => true,
            ast::ExpressionKind::Unary {
                operator:
                    ast::UnaryOperator::Minus | ast::UnaryOperator::Plus | ast::UnaryOperator::BitwiseNot,
                operand,
            } => Self::is_context_typed_literal(operand),
            ast::ExpressionKind::MacroCall { .. } => Self::is_layout_macro(expr),
            ast::ExpressionKind::Ternary { then_expr, else_expr, .. } => {
                Self::is_context_typed_literal(then_expr) && Self::is_context_typed_literal(else_expr)
            }
            ast::ExpressionKind::Binary {
                left,
                operator:
                    B::Add | B::Subtract | B::Multiply | B::Divide | B::Modulo | B::BitwiseAnd
                    | B::BitwiseOr | B::BitwiseXor | B::LeftShift | B::RightShift,
                right,
            } => Self::is_context_typed_literal(left) && Self::is_context_typed_literal(right),
            _ => false,
        }
    }

    /// True when `@size`/`@align` may take the integer type `prim` from the
    /// context. Their value is not known while checking (a generic layout is
    /// resolved later), so only 64-bit
    /// and wider types qualify: those hold every size and alignment. A
    /// narrower one needs an explicit cast, never a silent truncation (#214).
    fn layout_macro_adopts(prim: &ast::PrimitiveType) -> bool {
        !matches!(prim, ast::PrimitiveType::Char)
            && Self::integer_layout(prim).is_some_and(|(bits, _)| bits >= 64)
    }

    /// True when a context-typed literal may take the operand type `ty`: a
    /// fractional literal never becomes an integer, so `x + 0.5` with an
    /// i32 `x` is f64 arithmetic, not `x + 0` (#214).
    fn literal_can_adopt(literal: &ast::Expression, ty: &Type) -> bool {
        let is_float = matches!(ty, Type::Primitive(p) if Self::float_layout(p).is_some());
        is_float || !Self::contains_float_literal(literal)
    }

    fn contains_float_literal(expr: &ast::Expression) -> bool {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Literal(ast::Literal::Float(_) | ast::Literal::Complex(..)) => true,
            ast::ExpressionKind::Unary { operand, .. } => Self::contains_float_literal(operand),
            ast::ExpressionKind::Binary { left, right, .. } => {
                Self::contains_float_literal(left) || Self::contains_float_literal(right)
            }
            ast::ExpressionKind::Ternary { then_expr, else_expr, .. } => {
                Self::contains_float_literal(then_expr) || Self::contains_float_literal(else_expr)
            }
            _ => false,
        }
    }

    /// True for `@size(T)` and `@align(T)`.
    fn is_layout_macro(expr: &ast::Expression) -> bool {
        matches!(expr.kind.as_ref(), ast::ExpressionKind::MacroCall { name, .. }
            if name.name == "size" || name.name == "align")
    }

    fn store_implicit_requirements(&mut self, key: String) {
        let reqs = std::mem::take(&mut self.current_implicit_reqs);
        if !reqs.is_empty() {
            self.implicit_reqs.insert(key.clone(), reqs);
        }
        let reqs = std::mem::take(&mut self.current_implicit_method_reqs);
        if !reqs.is_empty() {
            self.implicit_method_reqs.insert(key, reqs);
        }
    }

    fn params_key(params: &[ast::Parameter]) -> String {
        params
            .iter()
            .map(|p| Type::from_ast(&p.param_type).canonical_key())
            .collect::<Vec<_>>()
            .join(",")
    }

    fn monomorph_request_key(request: &MonomorphRequest) -> String {
        match request {
            MonomorphRequest::Function {
                source,
                mapping,
                call_span,
                ..
            } => format!(
                "fn:{}:{}:{}:{}:{}:{}",
                source.name.name,
                Self::mapping_key(mapping),
                call_span.file,
                call_span.start,
                call_span.end,
                call_span.expansion
            ),
            MonomorphRequest::ImplMethod {
                impl_item,
                method,
                mapping,
                call_span,
                ..
            } => format!(
                "m:{}:{}:{}:{}:{}:{}",
                method_declaration(impl_item, method),
                Self::mapping_key(mapping),
                call_span.file,
                call_span.start,
                call_span.end,
                call_span.expansion
            ),
        }
    }

    fn mapping_key(mapping: &HashMap<String, Type>) -> String {
        let mut parts: Vec<String> = mapping
            .iter()
            .map(|(name, ty)| format!("{name}={}", ty.canonical_key()))
            .collect();
        parts.sort();
        parts.join(",")
    }

    fn free_fn_key(func: &ast::FunctionItem) -> String {
        format!(
            "fn:{}:{}",
            func.name.name,
            Self::params_key(&func.parameters)
        )
    }

    fn check_implicit_method_guards(
        &mut self,
        key: &str,
        mapping: &HashMap<String, Type>,
        span: Span,
    ) {
        let Some(reqs) = self.implicit_method_reqs.get(key).cloned() else {
            return;
        };
        for ImplicitMethodReq { name, mut method, origin_span } in reqs {
            method.update_types(|ty| *ty = ty.substitute(mapping));
            let is_concrete = |ty: &Type| self.is_concrete_type(ty);
            if !is_concrete(&method.receiver) || !method.arguments.iter().all(is_concrete) {
                continue;
            }
            let found = self.resolve_for_instance(origin_span, |checker| {
                checker.resolve_method_of_bound(&name, &method, MethodSite::probe(origin_span))
            });
            if found.is_none() {
                self.error(msg::implicit_method_guard_missing(&name, &method.receiver, &argument_texts(&method)), span);
                self.error(msg::implicit_method_guard_origin(&name), origin_span);
            }
        }
    }

    /// The method of a concrete type that a call through a bound means.
    fn resolve_method_of_bound(&mut self, name: &str, method: &ast::BoundMethod, site: MethodSite) -> Option<Type> {
        let ast::BoundMethod { receiver, is_static, of_trait, of_trait_args, arguments, type_arguments } = method;
        let style = if *is_static { MethodCallStyle::Static } else { MethodCallStyle::Instance };
        let site = MethodSite {
            type_arguments,
            of_trait: of_trait.as_deref(),
            of_trait_args: (!of_trait_args.is_empty()).then_some(of_trait_args.as_slice()),
            ..site
        };
        self.resolve_method_overload_types(receiver, name, arguments, None, style, None, site)
    }

    /// Runs `resolve` for one instance of the body that holds the call at `span`.
    /// The instances share that place, and what checking recorded for it stays:
    /// borrow checking sees the bound's signature, not one concrete impl (#198).
    fn resolve_for_instance<R>(&mut self, span: Span, resolve: impl FnOnce(&mut Self) -> R) -> R {
        let site = site_key(span);
        let is_here = |key: &MethodCallKey| key.0 == site;
        let consuming = self.consuming_method_calls.iter().filter(|(key, _)| is_here(key));
        let consuming: Vec<_> = consuming.map(|(key, value)| (key.clone(), *value)).collect();
        let (resolved, _) = self.probing_at(span, resolve);
        self.consuming_method_calls.retain(|key, _| !is_here(key));
        self.consuming_method_calls.extend(consuming);
        resolved
    }

    /// The method that `expr`, in an instance's body, calls as `name` on what was
    /// a type parameter there. There is none for an operator on numbers.
    pub(crate) fn method_of_instance(
        &mut self,
        expr: &ast::Expression,
        name: &str,
        method: &ast::BoundMethod,
    ) -> Result<InstanceMethod, Vec<TypeError>> {
        let chosen = ast::MethodSlot::default();
        let site = MethodSite { methods: Some(&chosen), ..MethodSite::probe(expr.span) };
        let known = (self.errors.len(), self.monomorph_requests.len());
        let found = self.resolve_for_instance(expr.span, |checker| match (expr.kind.as_ref(), method.arguments.as_slice()) {
            (ast::ExpressionKind::Binary { operator, .. }, [right]) => {
                let operator = operator.compound_base().unwrap_or_else(|| operator.clone());
                checker.operator_is_supported(&method.receiver, right, &operator, site)
            }
            _ => checker.resolve_method_of_bound(name, method, site),
        });
        // Monomorphization makes the instance.
        self.monomorph_requests.truncate(known.1);
        let mut errors = self.errors.split_off(known.0);
        if found.is_none() {
            if errors.is_empty() && method.of_trait.is_some() {
                let message = msg::implicit_method_guard_missing(name, &method.receiver, &argument_texts(method));
                errors.push(TypeError { message, span: expr.span });
            }
            return if errors.is_empty() { Ok(InstanceMethod::default()) } else { Err(errors) };
        }
        let declared = chosen.get(name).and_then(|callee| match callee.choice {
            ast::MethodChoice::Declared(method) => Some(method),
            ast::MethodChoice::Bound(_) => None,
        });
        Ok(InstanceMethod { declared, result: found })
    }

    /// The error of an operator in an instance whose result has another type than
    /// its generic body was checked with: the left operand's, or `bool` for a
    /// comparison. Following `result` instead would change what the body means.
    pub(crate) fn check_instance_operator(
        &self,
        operator: &ast::BinaryOperator,
        left: &Type,
        result: &Type,
    ) -> Option<String> {
        const BOOL: Type = Type::Primitive(ast::PrimitiveType::Bool);
        let left = left.referent();
        let is_comparison = crate::const_fold::is_comparison(operator);
        let checked = if is_comparison { &BOOL } else { left };
        let read_back = |ty: &Type| Type::from_ast(&ty.to_ast()).canonical_key();
        let fits = read_back(result) == read_back(checked)
            || is_comparison && self.is_implicitly_castable(result, checked);
        (!fits).then(|| {
            msg::instance_operator_result(Self::binary_operator_symbol(operator), left, result, checked)
        })
    }

    fn method_call_style(&self, receiver: &ast::Expression) -> MethodCallStyle {
        match receiver.kind.as_ref() {
            ast::ExpressionKind::TypeName(_) => MethodCallStyle::Static,
            ast::ExpressionKind::Identifier(ident) => {
                if self.lookup_type(&ident.name).is_some() {
                    MethodCallStyle::Instance
                } else if self.known_types.contains(&ident.name)
                    || self.current_type_params.contains(&ident.name)
                {
                    MethodCallStyle::Static
                } else {
                    MethodCallStyle::Instance
                }
            }
            _ => MethodCallStyle::Instance,
        }
    }

    fn collect_impl_methods(&mut self, program: &ast::Program, table: &mut CompilerSymbolTable) {
        let mut all_impls: Vec<ast::ImplItem> = Vec::new();
        for item in &program.items {
            if let ast::ItemKind::Impl(impl_item) = &item.kind {
                all_impls.push(impl_item.clone());
            }
        }
        let local_impl_count = all_impls.len();
        // Their aliases are spelled out, as in the exports of the same methods.
        for item in crate::semantic::monomorph::imported_templates(&self.imported_modules).items {
            if let ast::ItemKind::Impl(impl_item) = item.kind {
                all_impls.push(impl_item);
            }
        }

        // Imported templates carry complete trait arguments and conditional bounds.
        for impl_item in all_impls.iter().skip(local_impl_count) {
            self.collect_trait_impl(impl_item);
        }
        // Every impl is known now, so the bounds of const specializations
        // can be decided.
        for impl_item in &all_impls[..local_impl_count] {
            let self_ty = Type::from_ast(&impl_item.self_type);
            let Some(condition) = self.const_condition(impl_item, &self_ty) else {
                continue;
            };
            let bounds = self.collect_bounds(Some(&condition.obligation.generics));
            if !self.bounds_hold(&bounds, &condition.obligation.mapping, 0) {
                self.inapplicable_impls
                    .push((impl_item.self_type.span, self_ty));
            }
        }
        // A specialization whose body failed to lower is not in the program.
        // Its error, and the bounds its body required, stand only where its
        // own bounds hold.
        let mut failed = vec![];
        let mut nested = vec![];
        for condition in &self.const_conditions {
            let bounds = self.collect_bounds(Some(&condition.obligation.generics));
            if self.bounds_hold(&bounds, &condition.obligation.mapping, 0) {
                failed.extend(condition.error.clone());
                nested.extend(condition.obligations.iter().cloned());
            }
        }
        self.errors.extend(failed);
        self.const_obligations.extend(nested);

        for (index, impl_item) in all_impls.iter().enumerate() {
            let self_ty = Type::from_ast(&impl_item.self_type);
            if index < local_impl_count && self.is_inapplicable(impl_item, &self_ty) {
                continue;
            }
            let self_key = self.method_key(&self_ty);

            // One Arc per impl block, shared by every method's MethodSig:
            // registering N methods clones the impl body once, not N times.
            let shared_impl = std::sync::Arc::new(impl_item.clone());

            let impl_type_params = Self::impl_type_parameters(impl_item);
            let bounds = self.collect_bounds(impl_item.generics.as_ref());

            for impl_member in &impl_item.items {
                match impl_member {
                    ast::ImplItemKind::Function(func) => {
                        if index >= local_impl_count
                            && matches!(func.visibility, ast::Visibility::Private)
                        {
                            continue;
                        }
                        let type_params = method_type_params(impl_item, func);

                        let mut func_bounds = bounds.clone();
                        func_bounds.extend(self.collect_bounds(func.generics.as_ref()));
                        func_bounds.extend(type_bounds(&func.body_bounds));

                        let params = func
                            .parameters
                            .iter()
                            .map(|param| Type::from_ast(&param.param_type))
                            .collect::<Vec<_>>();
                        let return_type = func
                            .return_type
                            .as_ref()
                            .map(Type::from_ast)
                            .unwrap_or(Type::Unit);
                        if index >= local_impl_count
                            && type_params.is_empty()
                            && self
                                .imported_functions
                                .get(&format!("{}::{}", self_ty.canonical_key(), func.name.name))
                                .is_some_and(|signatures| {
                                    signatures.iter().any(|signature| {
                                        signature.type_params.is_empty()
                                            && signature.params == params
                                            && signature.return_type == return_type
                                            && signature.is_variadic == func.is_variadic
                                    })
                                })
                        {
                            // Use a linked signature only when this method was actually exported.
                            continue;
                        }
                        let symbol_id = table.intern(method_declaration(impl_item, func));
                        let candidates = self
                            .methods
                            .entry((self_key.clone(), func.name.name.clone()))
                            .or_default();
                        // A module that exports the same specialization declares
                        // this method too. The linker keeps one definition.
                        if super::monomorph::is_monomorph_instance(&func.attributes) {
                            candidates.retain(|id| {
                                self.method_symbols.get(id).is_none_or(|known| {
                                    !known.source_impl.items.is_empty() || known.params != params
                                })
                            });
                        }
                        candidates.push(symbol_id);
                        self.method_symbols.insert(
                            symbol_id,
                            MethodSig {
                                params,
                                return_type,
                                type_params,
                                owner: self_ty.clone(),
                                bounds: func_bounds,
                                source_impl: shared_impl.clone(),
                                source_method: std::sync::Arc::new((**func).clone()),
                            },
                        );
                    }
                    ast::ImplItemKind::Cast(cast) => {
                        self.casts.push(UserCast {
                            type_params: impl_type_params.clone(),
                            from: self_ty.clone(),
                            to: Type::from_ast(&cast.target_type),
                            bounds: self.collect_bounds(impl_item.generics.as_ref()),
                        });
                    }
                    _ => {}
                }
            }
        }
    }

    fn method_key(&self, ty: &Type) -> String {
        match ty {
            Type::Reference { inner, .. } | Type::Pointer { inner, .. } => self.method_key(inner),
            Type::Named { path, .. } => path.join("::"),
            Type::Slice { .. } => "Slice".to_string(),
            _ => ty.canonical_key(),
        }
    }

    fn check_struct_field_visibility(
        &mut self,
        struct_ty: &Type,
        field_name: &str,
        use_span: Span,
    ) {
        let mut current = struct_ty;
        while let Type::Reference { inner, .. } | Type::Pointer { inner, .. } = current {
            current = inner.as_ref();
        }
        if let Type::Named { path, .. } = current
            && let Some(struct_name) = path.last()
            && let Some(def) = self.struct_defs.get(struct_name)
            && let Some(&decl_file) = def.private_fields.get(field_name)
            && decl_file.is_none_or(|file| crate::lexer::outside_file(file, use_span.file))
        {
            self.error(
                msg::private_member("field", struct_name, field_name),
                use_span,
            );
        }
    }

    /// Checks private field visibility on brace initializers passed as call
    /// arguments once the callee's parameter type is known.
    pub(super) fn check_initializer_argument_visibility(
        &mut self,
        expr: &ast::Expression,
        expected: &Type,
    ) {
        let target = expected.strip_refs();
        match expr.kind.as_ref() {
            ast::ExpressionKind::Initializer { items } => {
                let struct_fields = match target {
                    Type::Named { path, .. } => path
                        .last()
                        .and_then(|name| self.struct_defs.get(name))
                        .map(|def| def.field_order.clone()),
                    _ => None,
                };
                for (position, item) in items.iter().enumerate() {
                    let (value, field, item_span) = match item {
                        ast::InitializerItem::Field { name, value } => {
                            (value, Some(&name.name), name.span)
                        }
                        ast::InitializerItem::Positional(value) => (
                            value,
                            struct_fields.as_ref().and_then(|fields| fields.get(position)),
                            value.span,
                        ),
                        ast::InitializerItem::Index { value, .. } => (value, None, value.span),
                    };
                    if let Some(field_name) = field {
                        self.check_struct_field_visibility(target, field_name, item_span);
                    }
                    let field_ty = match (target, field) {
                        (ty, Some(name)) => self.resolve_field_access_type(ty, name),
                        (Type::Tuple(types), None) => types.get(position).cloned(),
                        (Type::Array { element, .. } | Type::Slice { element }, None) => {
                            Some((**element).clone())
                        }
                        _ => None,
                    };
                    if let Some(field_ty) = field_ty {
                        self.check_initializer_argument_visibility(value, &field_ty);
                    }
                }
            }
            ast::ExpressionKind::Tuple(items) => {
                if let Type::Tuple(types) = target {
                    for (item, ty) in items.iter().zip(types) {
                        self.check_initializer_argument_visibility(item, ty);
                    }
                }
            }
            ast::ExpressionKind::Reference { expression, .. } => {
                self.check_initializer_argument_visibility(expression, target);
            }
            ast::ExpressionKind::Ternary { then_expr, else_expr, .. } => {
                self.check_initializer_argument_visibility(then_expr, target);
                self.check_initializer_argument_visibility(else_expr, target);
            }
            _ => {}
        }
    }

    fn check_initializer(
        &mut self,
        items: &[ast::InitializerItem],
        expected: Option<&Type>,
        span: Span,
    ) -> Type {
        let struct_fields = match expected {
            Some(Type::Named { path, .. }) => path
                .last()
                .and_then(|name| self.struct_defs.get(name))
                .map(|def| def.field_order.clone()),
            _ => None,
        };
        let named = |item: &ast::InitializerItem| matches!(item, ast::InitializerItem::Field { .. });
        if struct_fields.is_some() && items.iter().any(named) && !items.iter().all(named) {
            self.error(msg::MIXED_STRUCT_INITIALIZER, span);
        }
        let elements = match expected {
            Some(Type::Array { size, .. }) => Some(*size as i128),
            _ => None,
        };
        let designated = items
            .iter()
            .any(|item| matches!(item, ast::InitializerItem::Index { .. }));
        // The element a positional item fills: the one after the last filled.
        let mut next = 0i128;
        for (position, item) in items.iter().enumerate() {
            let (value, field, item_span) = match item {
                ast::InitializerItem::Field { name, value } => (value, Some(&name.name), name.span),
                ast::InitializerItem::Positional(value) => (
                    value,
                    struct_fields.as_ref().and_then(|fields| fields.get(position)),
                    value.span,
                ),
                ast::InitializerItem::Index { index, value } => {
                    self.check_expr(index, None);
                    match Self::literal_integer_value(index) {
                        Some(at) => next = at,
                        None => self.error(msg::array_designator_not_constant(), index.span),
                    }
                    (value, None, value.span)
                }
            };
            if let (Some(expected_ty), Some(field_name)) = (expected, field) {
                self.check_struct_field_visibility(expected_ty, field_name, item_span);
            }
            if designated
                && let Some(count) = elements
                && !(0..count).contains(&next)
            {
                let span = match item {
                    ast::InitializerItem::Index { index, .. } => index.span,
                    _ => value.span,
                };
                self.error(msg::array_designator_out_of_bounds(next, count), span);
            }
            next = next.saturating_add(1);
            let target = match (expected, field) {
                (Some(ty), Some(name)) => self.resolve_field_access_type(ty, name),
                (Some(Type::Tuple(types)), None) => types.get(position).cloned(),
                (Some(Type::Array { element, .. } | Type::Slice { element }), None) => {
                    Some((**element).clone())
                }
                _ => None,
            };
            if target.is_none()
                && let (Some(_), Some(ty)) = (&struct_fields, expected)
            {
                match item {
                    ast::InitializerItem::Field { name, .. } => {
                        let suggestion = self.field_suggestion(ty, &name.name);
                        self.error(msg::unknown_field(&name.name, ty, &suggestion), name.span);
                    }
                    ast::InitializerItem::Positional(value) => {
                        self.error(msg::too_many_initializer_entries(ty), value.span);
                    }
                    ast::InitializerItem::Index { .. } => {}
                }
            }
            let found = self.check_expr(value, target.as_ref());
            if let Some(target) = target.as_ref() {
                self.record_implicit_cast(value, &found, target);
            }
            if let Some(target) = target.as_ref()
                && !self.is_assignable(target, &found)
                && !self.is_implicitly_castable(&found, target)
            {
                self.error(msg::type_mismatch(target, &found), value.span);
            }
        }
        expected.cloned().unwrap_or(Type::Unknown)
    }

    /// The first part of a global's initializer that code generation cannot
    /// fold: a call, a mutable global, or an operation outside integers.
    fn non_constant_part<'a>(
        program: &ast::Program,
        expr: &'a ast::Expression,
        integral: bool,
    ) -> Option<&'a ast::Expression> {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Call { arguments, .. } | ast::ExpressionKind::MethodCall { arguments, .. }
                if matches!(expr.ty.numeric_cast.borrow().as_deref(), Some(ast::NumericCast::Direct)) =>
            {
                Self::non_constant_part(program, &arguments[0], true)
            }
            ast::ExpressionKind::Call { .. } | ast::ExpressionKind::MethodCall { .. } => Some(expr),
            ast::ExpressionKind::Binary { .. } | ast::ExpressionKind::Identifier(_)
                if !integral =>
            {
                Some(expr)
            }
            ast::ExpressionKind::Identifier(name) => program
                .items
                .iter()
                .any(|item| {
                    matches!(&item.kind, ast::ItemKind::GlobalVariable(global)
                        if global.name.name == name.name && (global.is_mutable || global.is_volatile))
                })
                .then_some(expr),
            ast::ExpressionKind::Binary { left, right, .. } => {
                Self::non_constant_part(program, left, true)
                    .or_else(|| Self::non_constant_part(program, right, true))
            }
            ast::ExpressionKind::Unary { operand, .. } => {
                Self::non_constant_part(program, operand, integral)
            }
            ast::ExpressionKind::Cast { expression, .. } => {
                Self::non_constant_part(program, expression, true)
            }
            ast::ExpressionKind::Initializer { items } => items.iter().find_map(|item| match item {
                ast::InitializerItem::Positional(value)
                | ast::InitializerItem::Field { value, .. }
                | ast::InitializerItem::Index { value, .. } => {
                    Self::non_constant_part(program, value, true)
                }
            }),
            _ => None,
        }
    }

    fn resolve_field_access_type(&self, object_ty: &Type, field_name: &str) -> Option<Type> {
        let mut current = object_ty;
        while let Type::Reference { inner, .. } | Type::Pointer { inner, .. } = current {
            current = inner.as_ref();
        }

        // Builtin Slice<T> has pseudo-fields `data: T*` and `len: i64`.
        if let Type::Slice { element } = current {
            match field_name {
                "data" => {
                    return Some(Type::Pointer {
                        is_mutable: true,
                        is_volatile: false,
                        inner: Box::new((**element).clone()),
                    });
                }
                "len" => {
                    return Some(Type::Primitive(crate::parser::ast::PrimitiveType::I64));
                }
                _ => return None,
            }
        }

        // Builtin str has pseudo-fields `data: u8*` and `len: i64`.
        if let Type::Primitive(crate::parser::ast::PrimitiveType::Str) = current {
            match field_name {
                "data" => {
                    return Some(Type::Pointer {
                        is_mutable: false,
                        is_volatile: false,
                        inner: Box::new(Type::Primitive(crate::parser::ast::PrimitiveType::U8)),
                    });
                }
                "len" => {
                    return Some(Type::Primitive(crate::parser::ast::PrimitiveType::I64));
                }
                _ => return None,
            }
        }

        let Type::Named { path, generics } = current else {
            return None;
        };

        let struct_name = path.last()?;
        if let Some(enum_def) = self.enum_defs.get(struct_name) {
            if enum_def.variants.contains_key(field_name) {
                return Some(current.clone());
            }
            return None;
        }
        let struct_def = self.struct_defs.get(struct_name)?;
        let field_ty = struct_def.fields.get(field_name)?;

        Some(field_ty.substitute(&type_mapping(&struct_def.type_params, generics)))
    }

    fn identifier_suggestion(&self, name: &str) -> String {
        let mut candidates: Vec<&str> = Vec::new();
        for scope in self.scopes.iter().rev() {
            candidates.extend(scope.keys().map(|s| s.as_str()));
        }
        candidates.extend(self.global_variables.keys().map(|s| s.as_str()));
        candidates.extend(self.extern_variables.keys().map(|s| s.as_str()));
        candidates.extend(self.functions.keys().map(|s| s.as_str()));
        candidates.extend(self.imported_functions.keys().map(|s| s.as_str()));
        candidates.extend(self.known_types.iter().map(|s| s.as_str()));
        crate::diagnostics::suggestion_suffix(name, candidates)
    }

    fn function_suggestion(&self, name: &str) -> String {
        let mut candidates: Vec<&str> = Vec::new();
        candidates.extend(self.functions.keys().map(|s| s.as_str()));
        candidates.extend(self.imported_functions.keys().map(|s| s.as_str()));
        for scope in self.scopes.iter().rev() {
            candidates.extend(scope.keys().map(|s| s.as_str()));
        }
        crate::diagnostics::suggestion_suffix(name, candidates)
    }

    fn field_suggestion(&self, object_ty: &Type, field_name: &str) -> String {
        let mut current = object_ty;
        while let Type::Reference { inner, .. } | Type::Pointer { inner, .. } = current {
            current = inner.as_ref();
        }
        let Type::Named { path, .. } = current else {
            return String::new();
        };
        let Some(type_name) = path.last() else {
            return String::new();
        };
        if let Some(enum_def) = self.enum_defs.get(type_name) {
            return crate::diagnostics::suggestion_suffix(field_name, enum_def.variants.keys());
        }
        if let Some(struct_def) = self.struct_defs.get(type_name) {
            return crate::diagnostics::suggestion_suffix(field_name, struct_def.fields.keys());
        }
        String::new()
    }

    fn type_suggestion(&self, name: &str) -> String {
        let mut candidates: Vec<&str> = Vec::new();
        candidates.extend(self.known_types.iter().map(|s| s.as_str()));
        candidates.extend(self.struct_defs.keys().map(|s| s.as_str()));
        candidates.extend(self.enum_defs.keys().map(|s| s.as_str()));
        candidates.extend(self.type_aliases.keys().map(|s| s.as_str()));
        candidates.extend([
            "i8", "i16", "i32", "i64", "i128", "u8", "u16", "u32", "u64", "u128", "f32", "f64",
            "bool", "str", "char", "void",
        ]);
        crate::diagnostics::suggestion_suffix(name, candidates)
    }

    fn collect_struct_layouts(&mut self, program: &ast::Program) {
        for item in &program.items {
            let ast::ItemKind::Struct(struct_item) = &item.kind else {
                continue;
            };

            let attrs = match parse_struct_attributes(&item.attributes) {
                Ok(attrs) => attrs,
                Err(err) => {
                    self.error(err.message, err.span);
                    continue;
                }
            };

            let field_types = struct_item
                .fields
                .iter()
                .map(|field| Type::from_ast(&field.field_type))
                .collect::<Vec<_>>();
            let layout = struct_layout(&self.type_ctx, &field_types, &attrs);
            let path = vec![struct_item.name.name.clone()];
            self.type_ctx.register_named(&path, layout);
        }
    }

    /// Reports each local struct or enum that holds itself by value, directly
    /// or through other fields, arrays, tuples, optionals, or generic
    /// arguments. Such a type has no finite size, and later passes would
    /// recurse through it forever.
    fn check_recursive_value_types(&mut self, program: &ast::Program) {
        // If `S` cannot reach `S`, no cycle can pass through `S`'s own
        // non-parameter fields, so later declarations only need to follow
        // `S`'s inline type arguments.
        let mut non_recursive = HashSet::default();
        for item in &program.items {
            let (kind, name) = match &item.kind {
                ast::ItemKind::Struct(item) => ("struct", &item.name),
                ast::ItemKind::Enum(item) => ("enum", &item.name),
                _ => continue,
            };
            let fields = self.value_field_types(std::slice::from_ref(&name.name), &[]);
            // The type that never ends is itself reported.
            let is_same = |path: &[String]| self.private_import(path).is_none() && path.last() == Some(&name.name);
            if self.holds_in_place(fields, &non_recursive, is_same) {
                self.error(msg::type_contains_itself(kind, &name.name), name.span);
            } else {
                non_recursive.insert(TypeDeclKey::Public(name.name.clone()));
            }
        }
    }

    /// Reports each field of a packed struct that holds a struct with
    /// `#[align]`: a packed field can be at any address, so its alignment
    /// would not hold.
    fn check_packed_fields(&mut self, program: &ast::Program) {
        for item in &program.items {
            let ast::ItemKind::Struct(definition) = &item.kind else { continue };
            let name = &definition.name.name;
            // A type parameter holds nothing known here, even one with the name
            // of a struct. Monomorphization checks the fields of each instance.
            let parameters = Self::type_param_names(definition.generics.as_ref());
            let unknown = parameters.zip(std::iter::repeat(Type::Unknown)).collect();
            for field in &definition.fields {
                let ty = Type::from_ast(&field.field_type).substitute(&unknown);
                if let Some(message) = self.misaligned_field(name, ty) {
                    self.error(message, field.name.span);
                }
            }
        }
    }

    /// The error for a field of type `ty` in the struct `name`, if that struct
    /// is packed and the field holds a struct with `#[align]`.
    pub(crate) fn misaligned_field(&self, name: &str, ty: Type) -> Option<String> {
        if !self.struct_defs.get(name).is_some_and(|def| def.packed) {
            return None;
        }
        let empty = HashSet::default();
        if self.holds_in_place(vec![ty.clone()], &empty, |path| self.is_aligned_type(path)) {
            Some(msg::packed_holds_aligned(name, &self.display_type(&ty)))
        } else {
            None
        }
    }

    /// Whether any generic struct — local, public imported, or private inside
    /// an imported module — is packed.
    pub(crate) fn has_packed_template(&self) -> bool {
        self.struct_defs
            .values()
            .any(|def| def.packed && !def.type_params.is_empty())
            || self.imported_modules.iter().any(|module| {
                module.internal_exports.iter().any(|export| {
                    export.kind == ExportKind::Struct
                        && !export.type_params.is_empty()
                        && export.layout.is_some_and(|layout| layout.packed)
                })
            })
    }

    fn is_aligned_type(&self, path: &[String]) -> bool {
        match self.private_import(path) {
            Some((_, export)) => export.layout.is_some_and(|layout| layout.declared_align.is_some()),
            None => path
                .last()
                .and_then(|name| self.struct_defs.get(name))
                .is_some_and(|def| def.aligned),
        }
    }

    fn packed_info<'a>(&'a self, path: &'a [String]) -> (bool, &'a str) {
        if let Some((_, export)) = self.private_import(path) {
            (
                export.kind == ExportKind::Struct && export.layout.is_some_and(|layout| layout.packed),
                export.name.as_str(),
            )
        } else if let Some(name) = path.last() {
            (
                self.struct_defs.get(name).is_some_and(|def| def.packed),
                name.as_str(),
            )
        } else {
            (false, "")
        }
    }

    /// Drops the synthetic module index from private-import paths before
    /// printing a type in a diagnostic.
    fn display_type(&self, ty: &Type) -> Type {
        ty.rewrite(&mut |part| match part {
            Type::Named { path, generics } if self.private_import(path).is_some() => {
                let name = path.last()?.clone();
                let args = generics.iter().map(|arg| self.display_type(arg)).collect();
                Some(Type::Named { path: vec![name], generics: args })
            }
            _ => None,
        })
    }

    fn decl_key(&self, path: &[String]) -> Option<TypeDeclKey> {
        if let Some((module, export)) = self.private_import(path) {
            Some(TypeDeclKey::Private(module, export.name.clone()))
        } else {
            Some(TypeDeclKey::Public(path.last()?.clone()))
        }
    }

    /// Solves, for every generic struct or enum (local or imported), which of
    /// its type parameters it stores inline. Each occurrence of a parameter
    /// inside nested generic arguments yields one Horn clause, solved in linear
    /// time by unit propagation.
    fn compute_params_held_in_place(&mut self) {
        type ParamKey = (TypeDeclKey, usize);
        let mut generic_decls: Vec<(TypeDeclKey, Vec<String>)> = Vec::new();
        for (name, def) in &self.struct_defs {
            if !def.type_params.is_empty() {
                generic_decls.push((TypeDeclKey::Public(name.clone()), vec![name.clone()]));
            }
        }
        for (name, def) in &self.enum_defs {
            if !def.type_params.is_empty() {
                generic_decls.push((TypeDeclKey::Public(name.clone()), vec![name.clone()]));
            }
        }
        for (module, artifact) in self.imported_modules.iter().enumerate() {
            for export in &artifact.internal_exports {
                if matches!(export.kind, ExportKind::Struct | ExportKind::Enum)
                    && !export.type_params.is_empty()
                {
                    generic_decls.push((
                        TypeDeclKey::Private(module, export.name.clone()),
                        vec![module.to_string(), export.name.clone()],
                    ));
                }
            }
        }

        let mut known: HashSet<ParamKey> = HashSet::default();
        let mut worklist: Vec<ParamKey> = Vec::new();
        let mut clause_remaining: Vec<usize> = Vec::new();
        let mut clause_target: Vec<ParamKey> = Vec::new();
        let mut waiters: HashMap<ParamKey, Vec<usize>> = HashMap::default();

        fn collect_clauses(
            checker: &TypeChecker,
            ty: &Type,
            params: &[String],
            enclosing: &mut Vec<ParamKey>,
            direct: &mut Vec<usize>,
            clauses: &mut Vec<(Vec<ParamKey>, usize)>,
        ) {
            match ty {
                Type::Named { path, generics } => {
                    if generics.is_empty()
                        && let [name] = path.as_slice()
                        && let Some(index) = params.iter().position(|param| param == name)
                    {
                        if enclosing.is_empty() {
                            direct.push(index);
                        } else {
                            clauses.push((enclosing.clone(), index));
                        }
                        return;
                    }
                    let Some(callee) = checker.decl_key(path) else { return };
                    for (arg_index, arg) in generics.iter().enumerate() {
                        enclosing.push((callee.clone(), arg_index));
                        collect_clauses(checker, arg, params, enclosing, direct, clauses);
                        enclosing.pop();
                    }
                }
                Type::Array { element, .. } | Type::Optional { inner: element } => {
                    collect_clauses(checker, element, params, enclosing, direct, clauses);
                }
                Type::Tuple(items) => {
                    for item in items {
                        collect_clauses(checker, item, params, enclosing, direct, clauses);
                    }
                }
                _ => {}
            }
        }

        let mut enclosing = Vec::new();
        let mut direct = Vec::new();
        let mut clauses = Vec::new();
        for (decl_key, path) in generic_decls {
            let Some((params, fields)) = self.decl_value_fields(&path) else { continue };
            direct.clear();
            clauses.clear();
            for field in &fields {
                collect_clauses(self, field, params, &mut enclosing, &mut direct, &mut clauses);
            }
            for index in direct.drain(..) {
                let fact = (decl_key.clone(), index);
                if known.insert(fact.clone()) {
                    worklist.push(fact);
                }
            }
            for (prereqs, target_index) in clauses.drain(..) {
                let mut unique = Vec::with_capacity(prereqs.len());
                for prereq in prereqs {
                    if !unique.contains(&prereq) {
                        unique.push(prereq);
                    }
                }
                let clause_id = clause_remaining.len();
                clause_remaining.push(unique.len());
                clause_target.push((decl_key.clone(), target_index));
                for prereq in unique {
                    waiters.entry(prereq).or_default().push(clause_id);
                }
            }
        }

        while let Some(fact) = worklist.pop() {
            if let Some(waiting) = waiters.get(&fact) {
                for &clause_id in waiting {
                    clause_remaining[clause_id] -= 1;
                    if clause_remaining[clause_id] == 0 {
                        let target = clause_target[clause_id].clone();
                        if known.insert(target.clone()) {
                            worklist.push(target);
                        }
                    }
                }
            }
        }
        self.params_held_in_place = known;
    }

    /// Whether a value of one of the types in `pending` holds, in place, a
    /// struct or enum whose path `matches`. Visits each declared type once
    /// (skipping non-parameter fields of declarations in `skip_decls`) and
    /// follows only type arguments that its declaration stores inline, so the
    /// search always terminates in linear time with no arbitrary depth cap.
    fn holds_in_place(
        &self,
        mut pending: Vec<Type>,
        skip_decls: &HashSet<TypeDeclKey>,
        matches: impl Fn(&[String]) -> bool,
    ) -> bool {
        let mut visited = HashSet::default();
        while let Some(ty) = pending.pop() {
            match ty {
                Type::Named { path, generics } => {
                    if matches(&path) {
                        return true;
                    }
                    let Some(key) = self.decl_key(&path) else { continue };
                    if !skip_decls.contains(&key)
                        && visited.insert(key.clone())
                        && let Some((params, fields)) = self.decl_value_fields(&path)
                    {
                        let unknown = params
                            .iter()
                            .cloned()
                            .zip(std::iter::repeat(Type::Unknown))
                            .collect();
                        pending.extend(fields.iter().map(|field| field.substitute(&unknown)));
                    }
                    for (index, arg) in generics.into_iter().enumerate() {
                        if self.params_held_in_place.contains(&(key.clone(), index)) {
                            pending.push(arg);
                        }
                    }
                }
                Type::Array { element, .. } | Type::Optional { inner: element } => {
                    pending.push(*element);
                }
                Type::Tuple(items) => pending.extend(items),
                _ => {}
            }
        }
        false
    }

    /// Checks every concrete type reachable from `roots` for an instantiated
    /// packed generic struct — local, public imported, or private inside an
    /// imported module — whose fields hold a struct with `#[align]` in place.
    pub(crate) fn check_packed_types(&self, roots: &[(Type, Span)]) -> Result<(), Vec<Diagnostic>> {
        let mut sorted = roots.to_vec();
        sorted.sort_by_key(|(_, span)| (span.file, span.start, span.end));
        let mut visited = HashSet::default();
        let mut lineage = Lineage::default();
        let mut errors = Vec::new();
        for (root, root_span) in sorted {
            let mut pending = vec![(root, root_span, None::<String>)];
            while let Some((ty, span, holder)) = pending.pop() {
                match ty {
                    Type::Named { path, generics } => {
                        for arg in generics.iter().rev() {
                            pending.push((arg.clone(), span, holder.clone()));
                        }
                        if generics.is_empty() {
                            continue;
                        }
                        let Some(key) = self.decl_key(&path) else { continue };
                        let named = Type::Named { path: path.clone(), generics: generics.clone() };
                        let canonical = named.canonical_key();
                        if !visited.insert(canonical.clone()) {
                            continue;
                        }
                        let template = match &key {
                            TypeDeclKey::Public(name) => format!("public:{name}"),
                            TypeDeclKey::Private(module, name) => format!("private:{module}:{name}"),
                        };
                        let display = self.display_type(&named).to_string();
                        if let Err(growth) =
                            lineage.insert(holder.as_deref(), &canonical, template, display, generics.iter())
                        {
                            errors.push(Diagnostic::error(span, growth.type_message()));
                            continue;
                        }
                        let (is_packed, name) = self.packed_info(&path);
                        let fields = self.value_field_types(&path, &generics);
                        if is_packed {
                            let empty = HashSet::default();
                            for field in &fields {
                                if self.holds_in_place(vec![field.clone()], &empty, |p| self.is_aligned_type(p)) {
                                    let field_display = self.display_type(field);
                                    errors.push(Diagnostic::error(
                                        span,
                                        msg::packed_holds_aligned(name, &field_display),
                                    ));
                                }
                            }
                        }
                        for field in fields.into_iter().rev() {
                            pending.push((field, span, Some(canonical.clone())));
                        }
                    }
                    Type::Pointer { inner, .. }
                    | Type::Reference { inner, .. }
                    | Type::Slice { element: inner }
                    | Type::Array { element: inner, .. }
                    | Type::Optional { inner }
                    | Type::Task(inner) => pending.push((*inner, span, holder)),
                    Type::Tuple(items) => {
                        for item in items.into_iter().rev() {
                            pending.push((item, span, holder.clone()));
                        }
                    }
                    Type::Function { params, return_type } => {
                        pending.push((*return_type, span, holder.clone()));
                        for param in params.into_iter().rev() {
                            pending.push((param, span, holder.clone()));
                        }
                    }
                    _ => {}
                }
            }
        }
        errors.sort_by_key(|error| error.span.map(|span| (span.file, span.start)));
        if errors.is_empty() { Ok(()) } else { Err(errors) }
    }

    /// The private struct or enum that `path` names, with the index of its
    /// module. Only `with_private_types` makes such a path, as source cannot
    /// name the type.
    fn private_import(&self, path: &[String]) -> Option<(usize, &ModuleExport)> {
        let [module, name] = path else { return None };
        let module = module.parse().ok()?;
        Some((module, self.private_type_of(module, name)?))
    }

    fn private_type_of(&self, module: usize, name: &str) -> Option<&ModuleExport> {
        self.imported_modules.get(module)?.internal_exports.iter().find(|export| {
            export.name == name && matches!(export.kind, ExportKind::Struct | ExportKind::Enum)
        })
    }

    /// `ty` as a declaration in `module` writes it, with the module's index in
    /// the path of each private type: other modules can use the same name.
    pub(crate) fn with_private_types(&self, module: usize, params: &[String], ty: &Type) -> Type {
        ty.rewrite(&mut |part| match part {
            Type::Named { path, generics } => {
                let [name] = path.as_slice() else { return None };
                if params.contains(name) {
                    return None;
                }
                self.private_type_of(module, name)?;
                let arguments = generics.iter().map(|ty| self.with_private_types(module, params, ty));
                Some(Type::Named {
                    path: vec![module.to_string(), name.clone()],
                    generics: arguments.collect(),
                })
            }
            _ => None,
        })
    }

    /// The type parameters and declared field/payload types of the struct or
    /// enum at `path`, with each private type of its module qualified by
    /// module index.
    fn decl_value_fields(&self, path: &[String]) -> Option<(&[String], Vec<Type>)> {
        let name = path.last()?;
        let (module, params, mut fields) = if let Some((module, export)) = self.private_import(path) {
            let fields = export.fields.iter().map(|field| &field.type_key);
            let payloads = export.enum_variants.iter().flat_map(|variant| &variant.payload_types);
            let types = fields.chain(payloads).filter_map(|key| Type::from_canonical_key(key).ok());
            (Some(module), export.type_params.as_slice(), types.collect())
        } else if let Some(def) = self.struct_defs.get(name) {
            let fields = def
                .field_order
                .iter()
                .filter_map(|field| def.fields.get(field).cloned())
                .collect::<Vec<_>>();
            (def.module, def.type_params.as_slice(), fields)
        } else if let Some(def) = self.enum_defs.get(name) {
            let payloads = def
                .variants
                .values()
                .flat_map(|variant| variant.payload.iter().map(Type::from_ast))
                .collect();
            (def.module, def.type_params.as_slice(), payloads)
        } else {
            return None;
        };
        if let Some(module) = module {
            for field in &mut fields {
                *field = self.with_private_types(module, params, field);
            }
        }
        Some((params, fields))
    }

    /// Returns the field or payload types that the struct or enum at `path`
    /// instantiated with `arguments` stores inline. Unknown names have none.
    /// Parameters without an argument become `Type::Unknown`, so a parameter
    /// never names an unrelated type that it shadows.
    fn value_field_types(&self, path: &[String], arguments: &[Type]) -> Vec<Type> {
        let Some((params, fields)) = self.decl_value_fields(path) else {
            return Vec::new();
        };
        let mapping = params
            .iter()
            .cloned()
            .zip(
                arguments
                    .iter()
                    .cloned()
                    .chain(std::iter::repeat(Type::Unknown)),
            )
            .collect();
        fields
            .iter()
            .map(|field| field.substitute(&mapping))
            .collect()
    }

    pub(crate) fn variant_payload(variant_data: &ast::EnumVariantData) -> Vec<ast::Type> {
        match variant_data {
            ast::EnumVariantData::Unit => vec![],
            ast::EnumVariantData::Tuple(types) => types.clone(),
            ast::EnumVariantData::Struct(fields) => {
                fields.iter().map(|f| f.field_type.clone()).collect()
            }
        }
    }

    fn build_enum_def(&mut self, enum_item: &ast::EnumItem) -> Option<EnumDef> {
        let mut variants = HashMap::default();
        let mut next_value = Some(0i128);
        let mut min_value = 0i128;
        let mut max_value = 0i128;
        let mut saw_any = false;
        let has_payload = enum_item
            .variants
            .iter()
            .any(|variant| !Self::variant_payload(&variant.data).is_empty());
        let mut seen_tags = HashSet::default();

        for variant in &enum_item.variants {
            let payload = Self::variant_payload(&variant.data);

            let Some(value) = variant.discriminant.or(next_value) else {
                self.error(
                    msg::enum_discriminant_overflow(&variant.name.name),
                    variant.span,
                );
                continue;
            };
            if variants
                .insert(variant.name.name.clone(), VariantInfo { payload, value })
                .is_some()
            {
                self.error(
                    format!(
                        "duplicate enum variant '{}' in '{}'",
                        variant.name.name, enum_item.name.name
                    ),
                    variant.name.span,
                );
                continue;
            }

            next_value = value.checked_add(1);

            if has_payload && !seen_tags.insert(value) {
                self.error(
                    msg::enum_payload_duplicate_discriminant(&variant.name.name, value),
                    variant.span,
                );
            }

            if !saw_any {
                min_value = value;
                max_value = value;
                saw_any = true;
            } else {
                min_value = min_value.min(value);
                max_value = max_value.max(value);
            }
        }

        if has_payload
            && (min_value < i16::MIN as i128
                || max_value
                    > if min_value < 0 {
                        i16::MAX as i128
                    } else {
                        u16::MAX as i128
                    })
        {
            self.error(
                msg::enum_tag_out_of_range(&enum_item.name.name, min_value < 0),
                enum_item.name.span,
            );
        }

        Some(EnumDef {
            backing_type: choose_enum_backing_type(min_value, max_value),
            variants,
            type_params: Self::type_param_names(enum_item.generics.as_ref()).collect(),
            module: None,
        })
    }

    fn register_enum_layout(&mut self, name: &str, backing_type: &ast::PrimitiveType) {
        let bytes = match backing_type {
            ast::PrimitiveType::I8 | ast::PrimitiveType::U8 | ast::PrimitiveType::Bool => 1,
            ast::PrimitiveType::I16 | ast::PrimitiveType::U16 => 2,
            ast::PrimitiveType::I32 | ast::PrimitiveType::U32 | ast::PrimitiveType::Char => 4,
            ast::PrimitiveType::I64 | ast::PrimitiveType::U64 => 8,
            ast::PrimitiveType::I128 | ast::PrimitiveType::U128 => 16,
            _ => return,
        };
        self.type_ctx
            .register_named(&[name.to_string()], TypeLayout::known(bytes, bytes));
    }

    pub(super) fn enum_backing_type(&self, ty: &Type) -> Option<ast::PrimitiveType> {
        match ty {
            Type::Primitive(primitive) => Some(primitive.clone()),
            Type::Named { path, .. } if path.len() == 1 => self
                .enum_defs
                .get(&path[0])
                .filter(|enum_def| enum_def.variants.values().all(|v| v.payload.is_empty()))
                .map(|enum_def| enum_def.backing_type.clone()),
            _ => None,
        }
    }

    fn numeric_type(&self, ty: &Type) -> Option<ast::PrimitiveType> {
        let primitive = self.enum_backing_type(ty)?;
        if is_numeric(&Type::Primitive(primitive.clone())) {
            Some(primitive)
        } else {
            None
        }
    }

    fn push_scope(&mut self) {
        self.scopes.push(HashMap::default());
        self.static_vars.push(HashSet::default());
        self.borrowed_vars.push(HashSet::default());
        self.volatile_vars.push(HashSet::default());
    }

    fn pop_scope(&mut self) {
        self.scopes.pop();
        self.static_vars.pop();
        self.borrowed_vars.pop();
        self.volatile_vars.pop();
    }

    fn bind(&mut self, name: &str, ty: Type, is_mutable: bool, span: Span) {
        let mut duplicate = false;
        if let Some(scope) = self.scopes.last_mut() {
            duplicate = scope.contains_key(name);
            scope.insert(name.to_string(), (ty, is_mutable));
        }
        if duplicate {
            self.error(msg::duplicate_binding(name), span);
        }
    }

    fn is_local_binding(&self, name: &str) -> bool {
        self.scopes.iter().any(|scope| scope.contains_key(name))
    }

    fn lookup(&self, name: &str) -> Option<(Type, bool)> {
        for scope in self.scopes.iter().rev() {
            if let Some((ty, is_mut)) = scope.get(name) {
                return Some((ty.clone(), *is_mut));
            }
        }
        if let Some(ty) = self.extern_variables.get(name) {
            return Some((ty.clone(), true));
        }
        if let Some(ty) = self.global_variables.get(name) {
            return Some((ty.clone(), true));
        }
        None
    }

    fn lookup_type(&self, name: &str) -> Option<Type> {
        self.lookup(name).map(|(ty, _)| ty)
    }

    /// True if `name` is declared `static` in any enclosing scope.
    fn is_static_var(&self, name: &str) -> bool {
        self.static_vars
            .iter()
            .rev()
            .any(|scope| scope.contains(name))
    }

    /// True if `name` is declared `volatile` in the innermost scope that binds it.
    fn is_volatile_local(&self, name: &str) -> bool {
        self.volatile_vars
            .iter()
            .rev()
            .any(|scope| scope.contains(name))
    }

    pub(crate) fn error(&mut self, message: impl Into<String>, span: Span) {
        self.errors.push(TypeError {
            message: message.into(),
            span,
        });
    }
    fn check_struct_attributes(&mut self, attributes: &[ast::Attribute]) {
        if attributes.is_empty() {
            return;
        }

        if let Err(StructAttrError { message, span }) = parse_struct_attributes(attributes) {
            self.error(message, span);
        }
    }

    fn check_global_attributes(&mut self, attributes: &[ast::Attribute]) {
        for error in validate_global_attributes(attributes) {
            self.error(error.message, error.span);
        }
    }
}

pub(crate) fn operator_method_name(operator: &ast::BinaryOperator) -> Option<&'static str> {
    match operator {
        ast::BinaryOperator::Add => Some("__add"),
        ast::BinaryOperator::Subtract => Some("__sub"),
        ast::BinaryOperator::Multiply => Some("__mul"),
        ast::BinaryOperator::Divide => Some("__div"),
        ast::BinaryOperator::Modulo => Some("__mod"),
        ast::BinaryOperator::Equal => Some("__eq"),
        ast::BinaryOperator::NotEqual => Some("__ne"),
        ast::BinaryOperator::Less => Some("__lt"),
        ast::BinaryOperator::Greater => Some("__gt"),
        ast::BinaryOperator::LessEqual => Some("__le"),
        ast::BinaryOperator::GreaterEqual => Some("__ge"),
        ast::BinaryOperator::BitwiseAnd => Some("__bitand"),
        ast::BinaryOperator::BitwiseOr => Some("__bitor"),
        ast::BinaryOperator::BitwiseXor => Some("__bitxor"),
        ast::BinaryOperator::LeftShift => Some("__shl"),
        ast::BinaryOperator::RightShift => Some("__shr"),
        _ => None,
    }
}

pub(crate) fn unary_operator_method_name(operator: &ast::UnaryOperator) -> Option<&'static str> {
    match operator {
        ast::UnaryOperator::Minus => Some("__neg"),
        ast::UnaryOperator::Not => Some("__not"),
        ast::UnaryOperator::BitwiseNot => Some("__bitnot"),
        _ => None,
    }
}

mod rewrite;
pub(crate) use rewrite::write_type_arguments;
pub use rewrite::{Rewrites, populate_inferred_let_types, remove_same_type_casts};

/// The pieces of the signature-only items that stand for imported functions.
pub(crate) fn placeholder_parameters(types: &[Type]) -> Vec<ast::Parameter> {
    types
        .iter()
        .enumerate()
        .map(|(index, ty)| ast::Parameter {
            name: synthetic_identifier(format!("p{index}")),
            param_type: ty.to_ast(),
            is_mutable: false,
            is_variadic: false,
            span: Span::default(),
        })
        .collect()
}

fn placeholder_return(ty: &Type) -> Option<ast::Type> {
    (!matches!(ty, Type::Unit)).then(|| ty.to_ast())
}

fn placeholder_body() -> ast::Block {
    ast::Block {
        statements: Vec::new(),
        span: Span::default(),
    }
}

/// Binds each type parameter to the argument at its position.
fn type_mapping(params: &[String], args: &[Type]) -> HashMap<String, Type> {
    params.iter().cloned().zip(args.iter().cloned()).collect()
}

/// Records `ty` as the resolved type of `expression` (#179).
fn set_expression_type(expression: &ast::Expression, ty: Type) {
    if ty != Type::Unknown {
        expression.ty.set(ty.to_ast());
    }
}

/// A literal argument takes its type from the parameter it is passed to,
/// which overload resolution only knows after checking the arguments.
/// Arguments past the fixed parameters take the typed-variadic element type
/// when there is one; C variadic arguments keep the natural types their own
/// checks recorded.
fn record_contextual_literal_types(
    arguments: &[ast::Expression],
    parameters: &[Type],
    variadic: Option<&Type>,
) {
    for (index, argument) in arguments.iter().enumerate() {
        if let Some(parameter) = parameters.get(index).or(variadic) {
            record_literal_type(argument, parameter);
        }
    }
}

/// Gives a literal (or a signed literal) the type its context fixed.
/// Passed as a `&T`, it is a `T`.
fn record_literal_type(expression: &ast::Expression, ty: &Type) {
    let ty = match ty {
        Type::Reference { inner, .. } => inner,
        _ => ty,
    };
    match expression.kind.as_ref() {
        ast::ExpressionKind::Literal(_) => set_expression_type(expression, ty.clone()),
        ast::ExpressionKind::Unary {
            operator: ast::UnaryOperator::Minus | ast::UnaryOperator::Plus,
            operand,
        } if matches!(operand.kind.as_ref(), ast::ExpressionKind::Literal(_)) => {
            set_expression_type(expression, ty.clone());
            set_expression_type(operand, ty.clone());
        }
        ast::ExpressionKind::Tuple(items) => {
            if let Type::Tuple(types) = ty {
                items.iter().zip(types).for_each(|(item, ty)| record_literal_type(item, ty));
                set_expression_type(expression, ty.clone());
            }
        }
        _ => {}
    }
}

#[cfg(test)]
mod tests {
    use super::{TypeChecker, msg};
    use crate::semantic::monomorph::{self, MonomorphRequest};
    use crate::{lexer, parser::ast, parser::parse_tokens, symbol_table::CompilerSymbolTable};

    /// `Tok` has a destructor, so it is not Copy. Stage0 converts between
    /// `bool` and `i64` arguments, so `read` and `pick` fit both overloads
    /// and `look` and `keep` fit only the bounded one.
    const OVERLOADS: &str = "trait Drop { void drop(*self); }\n\
         struct Tok { i64 n; }\n\
         impl Drop for Tok { void drop(*self) {} }\n\
         trait Peek { i64 read(self, i64 i); i64 look(self, i64 i); }\n\
         struct Cell<T> { T value; i64 tag; }\n\
         impl<T> Cell<T> {\n\
             i64 read(&self, bool more) { return self.tag; }\n\
             i64 look(&self, &Tok other) { return self.tag; }\n\
         }\n\
         impl<T{Copy}> Peek for Cell<T>* {\n\
             i64 read(self, i64 i) { return i; }\n\
             i64 look(self, i64 i) { return i; }\n\
         }\n\
         i64 pick<T{Copy}>(T value, i64 i) { return i; }\n\
         i64 pick(Tok value, bool more) { return 0; }\n\
         i64 keep<T{Copy}>(T value, i64 i) { return i; }\n\
         i64 keep(Tok value, &Tok other) { return 0; }\n";

    fn type_errors(body: &str) -> Vec<String> {
        type_errors_in(&format!("{OVERLOADS}i32 main() {{\nCell<Tok> c;\nTok t;\n{body}\nreturn 0;\n}}\n"))
    }

    fn type_errors_in(source: &str) -> Vec<String> {
        checked(source).1
    }

    /// Lexes and parses `source` and resolves its type aliases.
    fn parsed(source: &str) -> ast::Program {
        let tokens = lexer::lex(source).expect("probe should lex");
        let mut program = parse_tokens(tokens).expect("probe should parse");
        TypeChecker::resolve_type_aliases_in_program(&mut program);
        monomorph::spell_out_defaults(&mut program, &[]);
        program
    }

    /// Type checks `source`: the program, the error messages and the
    /// requested specializations, which `Checked` keeps with their checker.
    fn checked(source: &str) -> (ast::Program, Vec<String>, Checked) {
        check_parsed(parsed(source))
    }

    fn check_parsed(mut program: ast::Program) -> (ast::Program, Vec<String>, Checked) {
        let mut checker = TypeChecker::new();
        let (errors, requests) = checker.check_program_with_table(&program, &mut CompilerSymbolTable::new());
        let rewrites = checker.take_rewrites();
        program.items.iter_mut().for_each(|item| rewrites.write_type_arguments(item));
        (program, errors.into_iter().map(|error| error.message).collect(), Checked { requests, checker })
    }

    struct Checked {
        requests: Vec<MonomorphRequest>,
        checker: TypeChecker,
    }

    impl Checked {
        /// Adds the requested specializations to `program`, and returns them.
        fn specialize(&mut self, program: &mut ast::Program) -> Result<Vec<ast::Item>, Vec<crate::diagnostics::Diagnostic>> {
            monomorph::refresh_monomorph_bodies(&mut self.requests, program);
            monomorph::append_monomorphs(program, &self.requests, &[], &Default::default(), &mut self.checker)
        }
    }

    /// The errors of the calls in `program`.
    fn call_errors(program: &ast::Program) -> Vec<String> {
        let methods = crate::semantic::methods::MethodTemplates::new(program.items.iter());
        let checker = TypeChecker::new();
        let errors = monomorph::check_instance_calls(program, &Default::default(), &methods, &checker).err();
        errors.into_iter().flatten().map(|error| error.message).collect()
    }

    /// `source`, which must check cleanly, with its specializations added.
    fn specialized(source: &str) -> ast::Program {
        let (mut program, errors, mut checked) = checked(source);
        assert!(errors.is_empty(), "{errors:?}");
        checked.specialize(&mut program).unwrap_or_else(|errors| panic!("{}", errors[0].message));
        program
    }

    /// The top-level expressions of each non-generic function, with its name.
    fn concrete_roots(program: &ast::Program) -> Vec<(&str, &ast::Expression)> {
        let mut roots = Vec::new();
        for item in &program.items {
            if let ast::ItemKind::Function(function) = &item.kind
                && function.generics.is_none()
            {
                let name = function.name.name.as_str();
                function.body.for_each_expression(&mut |root| roots.push((name, root)));
            }
        }
        roots
    }

    /// Literal-only arguments and initializers are range-checked on every
    /// `?:` selection that has a value, `~v` folds in the parameter type,
    /// and a literal picks the overload that holds it (#214).
    #[test]
    fn resolved_call_sites_include_source_file_identity() {
        let source_a = "struct A { i32 value; }\n\
                        impl A { &i32 get(&self) { return &self.value; } }\n\
                        &i32 pass_a(&A owner) { return owner.get(); }";
        let source_b = "struct B { i32 value; }\n\
                        impl B { &i32 get(&self) { return &self.value; } }\n\
                        &i32 pass_b(&B owner) { return owner.get(); }";
        let tokens = lexer::lex_with_source(source_a, 21).expect("probe should lex");
        let mut program = parse_tokens(tokens).expect("probe should parse");
        let tokens = lexer::lex_with_source(source_b, 22).expect("probe should lex");
        let second_program = parse_tokens(tokens).expect("probe should parse");
        program.items.extend(second_program.items);
        let mut checker = TypeChecker::new();
        let (type_errors, _) = checker
            .check_program_with_table(&program, &mut CompilerSymbolTable::new());
        assert!(type_errors.is_empty(), "probe should type check: {type_errors:?}");
        let sites = checker.resolved_callables().keys().copied().collect::<Vec<_>>();
        assert_eq!(sites.len(), 2, "both files' call sites should resolve: {sites:?}");
        assert!(sites.iter().any(|site| site.0 == 21));
        assert!(sites.iter().any(|site| site.0 == 22));
        assert_ne!(sites[0], sites[1]);
        let identities = checker
            .resolved_callables()
            .values()
            .map(|resolved| resolved.identity)
            .collect::<Vec<_>>();
        assert_ne!(identities[0], identities[1]);
    }

    #[test]
    fn literal_ranges_cover_ternaries_bitwise_not_and_overloads() {
        let prelude = "bool flag() { return true; }\n\
             i32 take(u8 v) { return (i32)v; }\n\
             i32 pick(u8 v) { return 1; }\n\
             i32 pick(u16 v) { return 2; }\n";
        let errors = |body: &str| type_errors_in(&format!("{prelude}i32 main() {{\nbool f = flag();\n{body}\nreturn 0;\n}}\n"));
        let fits = |body: &str| {
            let found = errors(body);
            assert!(found.is_empty(), "{body}: {found:?}");
        };
        let rejects = |body: &str, needle: &str| {
            let found = errors(body);
            assert!(found.iter().any(|m| m.contains(needle)), "{body}: {found:?}");
        };
        rejects("take(f ? 200 : 300);", "300");
        fits("take(f ? 200 : 100);");
        rejects("take(~300);", "300");
        fits("take(~0x0F);");
        rejects("u8 n = 200 / (f ? 1 : 0) + 100;", "300");
        fits("u8 n = 200 / (f ? 1 : 0) + 50;");
        rejects("u64 n = (f ? 18446744073709551615 : @size(i32)) + 1;", "u64");
        fits("i32 p = pick(300);");
    }

    /// `pick(u8)` cannot hold 300, so the method overload `pick(u16)` is
    /// the one that type-checks (#220). Stage0 already applied this rule
    /// to methods; the test keeps the two compilers on the same judgment.
    #[test]
    fn method_literal_rules_out_a_narrow_overload() {
        let source = "struct S { i32 x; }\n\
             impl S {\n\
                 i32 pick(&self, u8 v) { return 1; }\n\
                 i32 pick(&self, u16 v) { return 2; }\n\
             }\n\
             i32 main() { S s = { .x = 1 }; i32 n = s.pick(300); return n; }\n";
        let errors = type_errors_in(source);
        assert!(errors.is_empty(), "{errors:?}");
        let only_narrow = "struct S { i32 x; }\n\
             impl S { i32 pick(&self, u8 v) { return 1; } }\n\
             i32 main() { S s = { .x = 1 }; return s.pick(300); }\n";
        let rejected = type_errors_in(only_narrow);
        assert!(
            rejected.iter().any(|message| message.contains("pick")),
            "{rejected:?}"
        );
    }

    #[test]
    fn a_method_tie_is_not_also_reported_as_no_match() {
        let errors = type_errors_in(
            "trait Named { i64 name(&self); }
             struct S { i64 n; }
             impl S { i64 name(&self) { return 1; } }
             impl Named for S { i64 name(&self) { return 2; } }
             i32 main() { S s = { .n = 1 }; return (i32)s.name(); }",
        );
        assert!(errors.iter().any(|e| e.contains("ambiguous overload for 'name'")), "{errors:?}");
        assert!(!errors.iter().any(|e| e.contains("no matching overload")), "{errors:?}");
    }

    /// Instantiating `go<S>` must request `S.echo` with the literal's type.
    /// The request used to be dropped after the bound was checked (#198).
    #[test]
    fn bound_method_instantiation_requests_the_method() {
        let source = "trait Echo { U echo<U>(&self, U value); }\n\
             struct S { i64 x; }\n\
             impl Echo for S { U echo<U>(&self, U value) { return value; } }\n\
             i64 go<T{Echo}>(&T v) { return v.echo(5); }\n\
             i32 main() { S s = { .x = 4 }; return (i32)go(&s) - 5; }\n";
        let (mut program, errors, mut checked) = checked(source);
        assert!(errors.is_empty(), "{errors:?}");
        assert!(
            checked.requests.iter().any(|request| matches!(
                request,
                MonomorphRequest::ImplMethod { method, .. } if method.name.name == "echo"
            )),
            "expected a monomorph request for echo, got {} requests",
            checked.requests.len()
        );
        checked.specialize(&mut program).unwrap_or_else(|errors| panic!("{}", errors[0].message));
        assert!(
            concrete_roots(&program).iter().any(|(_, root)| matches!(
                root.kind.as_ref(),
                ast::ExpressionKind::MethodCall { method, .. }
                    if method.name != "echo" && method.name.contains("echo")
            )),
            "the concrete call still names the generic method"
        );
    }

    /// Two macro expansions of one generic call share a source range and
    /// differ by expansion id. Both requests are kept, and both call sites
    /// are rewritten.
    #[test]
    fn macro_expansions_keep_distinct_generic_calls() {
        let source = "macro call_id(v) { return id(v); }\n\
             i64 id<T>(T value) { return 1; }\n\
             i32 main() {\n\
             i64 a = @call_id((i64)3);\n\
             i64 b = @call_id((i64)4);\n\
             return (i32)(a + b);\n\
             }\n";
        let tokens = lexer::lex(source).expect("probe should lex");
        let mut program = parse_tokens(tokens).expect("probe should parse");
        let macro_errors = crate::semantic::macro_expand::expand_macros_in_program(&mut program);
        assert!(macro_errors.is_empty(), "{macro_errors:?}");
        TypeChecker::resolve_type_aliases_in_program(&mut program);
        let (mut program, errors, mut checked) = check_parsed(program);
        assert!(errors.is_empty(), "{errors:?}");
        let id_sites = checked
            .requests
            .iter()
            .filter(|request| {
                matches!(
                    request,
                    MonomorphRequest::Function { source, .. } if source.name.name == "id"
                )
            })
            .count();
        assert_eq!(id_sites, 2, "each expansion is its own monomorph request");
        checked.specialize(&mut program).unwrap_or_else(|errors| panic!("{}", errors[0].message));
        let specialized = concrete_roots(&program)
            .iter()
            .filter(|(name, root)| {
                *name == "main"
                    && matches!(
                        root.kind.as_ref(),
                        ast::ExpressionKind::Call { function, .. }
                            if matches!(
                                function.kind.as_ref(),
                                ast::ExpressionKind::Identifier(ident)
                                    if ident.name != "id" && ident.name.contains("id")
                            )
                    )
            })
            .count();
        assert_eq!(specialized, 2, "both expanded calls name the specialization");
    }

    /// `echo_ref(&n)` binds `U` through the reference and the call is rewritten.
    #[test]
    fn reference_method_type_argument_is_rewritten() {
        let source = "trait Echo { U echo_ref<U>(&self, &U value); }\n\
             struct S { i64 x; }\n\
             impl Echo for S { U echo_ref<U>(&self, &U value) { return *value; } }\n\
             i64 go<T{Echo}>(&T v, i64 n) { return v.echo_ref(&n); }\n\
             i32 main() { S s = { .x = 1 }; return (i32)go(&s, (i64)9); }\n";
        let program = specialized(source);
        let mut names = Vec::new();
        for (_, root) in concrete_roots(&program) {
            if let ast::ExpressionKind::MethodCall { method, arguments, .. } = root.kind.as_ref() {
                let args = arguments
                    .iter()
                    .map(|argument| {
                        argument
                            .ty
                            .get()
                            .map(|ty| format!("{ty:?}"))
                            .unwrap_or_else(|| "<none>".to_string())
                    })
                    .collect::<Vec<_>>()
                    .join(", ");
                names.push(format!("{}({args})", method.name));
            }
        }
        assert!(
            names.iter().any(|name| name.contains("echo") && !name.starts_with("echo_ref(")),
            "{names:?}"
        );
    }

    /// Both instances of `outer` call the `inner` of their own type. A call
    /// renamed to the other one is reported before code generation (#321).
    #[test]
    fn a_call_of_another_types_instance_is_reported() {
        let source = "i64 inner<T>(&T v) { return 1; }\n\
             i64 outer<T>(&T v) { return inner(v); }\n\
             i32 main() { i32 a = 1; i64 b = 2; return (i32)(outer(&a) + outer(&b)); }\n";
        let mut program = specialized(source);
        assert_eq!(call_errors(&program), [""; 0]);
        let mut names = Vec::new();
        crate::parser::visit::expressions_in_program(&mut program, &mut |expr| {
            if let ast::ExpressionKind::Call { function, .. } = expr.kind.as_mut()
                && let ast::ExpressionKind::Identifier(callee) = function.kind.as_mut()
                && callee.name.starts_with("inner__")
            {
                names.push(callee.name.clone());
                callee.name = names[0].clone();
            }
        });
        assert_eq!(names.len(), 2);
        assert_ne!(names[0], names[1]);
        let errors = call_errors(&program);
        assert_eq!(errors.len(), 1);
        assert!(errors[0].contains("generic instance"), "{errors:?}");
    }

    /// As for functions, also where the method is a type parameter's (#322).
    #[test]
    fn a_method_call_of_another_types_instance_is_reported() {
        let source = "struct S { i64 n; }\n\
             impl S { i64 size<U>(&self, U v) { return @size(U); } }\n\
             i64 relay<T>(&S s, T v) { return s.size(v); }\n\
             i32 main() { S s = { .n = 0 }; return (i32)(relay(&s, (i32)1) + relay(&s, (i64)2)); }\n";
        let mut program = specialized(source);
        assert_eq!(call_errors(&program), [""; 0]);
        // The call of `relay<i32>`: the record of another instance, another
        // name, and an instance that is gone.
        let edit = |program: &mut ast::Program, edit: &mut dyn FnMut(&mut ast::Expression)| {
            for item in &mut program.items {
                if let ast::ItemKind::Function(function) = &mut item.kind
                    && function.name.name.starts_with("relay__1_i32")
                {
                    crate::parser::visit::expressions_in_block(&mut function.body, &mut |expr| {
                        if matches!(expr.kind.as_ref(), ast::ExpressionKind::MethodCall { .. }) {
                            edit(expr);
                        }
                    });
                }
            }
        };
        let mut wrong = program.clone();
        edit(&mut wrong, &mut |expr| {
            let ast::MethodChoice::Declared(mut chosen) = expr.methods.take().remove(0).choice else { unreachable!() };
            chosen.type_arguments = vec![crate::types::Type::Primitive(ast::PrimitiveType::I64)];
            let templates = crate::semantic::methods::MethodTemplates::new(program.items.iter());
            let name = templates.instance(&chosen).unwrap().name();
            let ast::ExpressionKind::MethodCall { method, .. } = expr.kind.as_mut() else { unreachable!() };
            method.name = name.clone();
            expr.methods.set(ast::MethodCallee { name, choice: ast::MethodChoice::Declared(chosen) });
        });
        let errors = call_errors(&wrong);
        assert!(errors.len() == 1 && errors[0].contains("would run the generic instance"), "{errors:?}");
        let mut renamed = program.clone();
        edit(&mut renamed, &mut |expr| {
            let ast::ExpressionKind::MethodCall { method, .. } = expr.kind.as_mut() else { unreachable!() };
            method.name = "size".to_string();
        });
        let errors = call_errors(&renamed);
        assert!(errors.len() == 1 && errors[0].contains("no instance of"), "{errors:?}");
        // The instance of another declaration in its place.
        let mut replaced = program.clone();
        for item in &mut replaced.items {
            if let ast::ItemKind::Impl(item) = &mut item.kind
                && let ast::ImplItemKind::Function(method) = &mut item.items[0]
                && method.name.name.starts_with("size__1_i32")
            {
                method.attributes = vec![monomorph::method_instance_attr("another".to_string())];
            }
        }
        let errors = call_errors(&replaced);
        assert!(errors.len() == 1 && errors[0].contains("no instance of"), "{errors:?}");
        program.items.retain(|item| !matches!(&item.kind, ast::ItemKind::Impl(item)
            if matches!(&item.items[0], ast::ImplItemKind::Function(method) if method.name.name.starts_with("size__1_i32"))));
        let errors = call_errors(&program);
        assert!(errors.len() == 1 && errors[0].contains("no instance of"), "{errors:?}");
    }

    /// A generic call that no request names an instance for is reported, rather
    /// than left for code generation to look up by name (#322).
    #[test]
    fn a_generic_call_without_an_instance_is_reported() {
        let source = "i64 size<T>(&T v) { return @size(T); }\n\
             i32 main() { i32 a = 1; return (i32)size(&a); }\n";
        let (mut program, errors, mut checked) = checked(source);
        assert!(errors.is_empty(), "{errors:?}");
        checked.requests.clear();
        let errors = checked.specialize(&mut program).unwrap_err();
        assert!(errors[0].message.contains("no instance of `size`"), "{}", errors[0].message);
    }

    /// `relay` and the program both have a `T`. A request with the struct for it
    /// made every instance of `relay` call `blank` for the struct.
    #[test]
    fn a_type_parameter_is_not_the_type_of_that_name() {
        let source = |param: &str| {
            format!(
                "struct T {{ i64 dummy; }}\n\
                 struct Tag<V> {{ i64 n; }}\n\
                 struct S {{ i32 n; }}\n\
                 impl S {{ Tag<U> blank<U>(&self) {{ return {{ .n = @size(U) }}; }} }}\n\
                 i64 relay<{param}>(&S s) {{ Tag<{param}> t = s.blank(); return t.n; }}\n\
                 i32 main() {{ S s = {{ .n = 0 }}; return (i32)relay<i32>(&s); }}\n"
            )
        };
        for param in ["T", "W"] {
            let (_, errors, checked) = checked(&source(param));
            assert!(errors.is_empty(), "{errors:?}");
            let methods = checked.requests.iter().filter(|request| matches!(request, MonomorphRequest::ImplMethod { .. }));
            assert_eq!(methods.count(), 0, "{param}");
        }
    }

    /// `step` moves one of its `width` type arguments on in each call, so the
    /// chain ends after `width` larger instances. The compiler gives up at 64,
    /// and says that it did, not that the chain has no end.
    #[test]
    fn a_long_chain_reports_the_limit_it_ran_into() {
        let chain = |width: usize| {
            let params: Vec<String> = (0..width).map(|index| format!("T{index}")).collect();
            let start = vec!["i32"; width].join(", ");
            format!(
                "struct Tag<T> {{ T n; }}\n\
                 i32 step<{}>(i32 n) {{ if (n == 0) {{ return 0; }} return step<{}, Tag<i32>>(n - 1); }}\n\
                 i32 main() {{ return step<{start}>(2); }}\n",
                params.join(", "),
                params[1..].join(", "),
            )
        };
        let instances = |width: usize| {
            let (mut program, errors, mut checked) = checked(&chain(width));
            assert!(errors.is_empty(), "{errors:?}");
            checked.specialize(&mut program)
        };
        assert_eq!(instances(64).unwrap().len(), 65 + 1);
        let errors = instances(65).unwrap_err();
        assert!(errors[0].message.contains("gave up at the limit of 64 larger instances in one chain"), "{}", errors[0].message);
        assert!(errors[0].message.len() < 600, "{}", errors[0].message);
    }

    /// The type an impl is for is no type parameter of it, also when another
    /// file declares that type.
    #[test]
    fn an_impls_own_type_is_not_a_type_parameter() {
        let program = parsed("impl Elsewhere<T> { i64 one() { return 1; } }\nimpl Other { i64 one() { return 1; } }\n");
        let params: Vec<_> = program
            .items
            .iter()
            .filter_map(|item| match &item.kind {
                ast::ItemKind::Impl(item) => Some(item.implicit_type_params.clone()),
                _ => None,
            })
            .collect();
        assert_eq!(params, [vec!["T".to_string()], vec![]]);
    }

    /// A bound call whose argument type grows each round (`W<V>` passed on
    /// as `V`) is reported once the chain exceeds its bound, rather
    /// than expanding until the checker runs out of stack.
    #[test]
    fn growing_bound_requests_stop_with_an_error() {
        let source = "trait R { void next<V{R}>(&self, V v); }\n\
             struct W<A> { i64 n; }\n\
             struct S { i64 n; }\n\
             impl R for S { void next<V{R}>(&self, V v) { W<V> w = { .n = 0 }; v.next(w); } }\n\
             impl<A> R for W<A> { void next<V{R}>(&self, V v) { W<V> w = { .n = 0 }; v.next(w); } }\n\
             i32 main() { S s = { .n = 0 }; s.next(s); return 0; }\n";
        let errors = type_errors_in(source);
        assert!(errors.iter().any(|message| message.contains("generic recursion keeps needing larger types: W<S>.next<W<W<S>>> -> ")), "{errors:?}");
    }

    /// `i32` passed to a fixed `i64` parameter is a conversion the checker
    /// accepts. The rewrite must still name the specialization.
    #[test]
    fn fixed_parameter_accepts_a_widening_argument() {
        let source = "trait Echo { i64 echo<U>(&self, U value, i64 extra); }\n\
             struct S { i64 x; }\n\
             impl Echo for S { i64 echo<U>(&self, U _value, i64 extra) { return extra; } }\n\
             i64 go<T{Echo}>(&T v, i32 small) { return v.echo(5, small); }\n\
             i32 main() { S s = { .x = 1 }; return (i32)go(&s, (i32)3); }\n";
        let program = specialized(source);
        assert!(
            concrete_roots(&program).iter().any(|(_, root)| matches!(
                root.kind.as_ref(),
                ast::ExpressionKind::MethodCall { method, .. }
                    if method.name != "echo" && method.name.contains("echo")
            )),
            "the widened argument kept the generic method name"
        );
    }

    /// `relay<T, i32>` and `relay<T, i64>` copy one call. Each copy must
    /// name the specialization of its own argument type.
    #[test]
    fn method_specialization_follows_the_argument_type() {
        let source = "trait Echo { U echo<U>(&self, U value); }\n\
             struct S { i64 x; }\n\
             impl Echo for S { U echo<U>(&self, U value) { return value; } }\n\
             V relay<T{Echo}, V>(&T v, V x) { return v.echo(x); }\n\
             i32 main() {\n\
             S s = { .x = 1 };\n\
             i32 a = relay(&s, (i32)7);\n\
             i64 b = relay(&s, (i64)99);\n\
             return a + (i32)b;\n\
             }\n";
        let program = specialized(source);
        let mut names = Vec::new();
        for (_, root) in concrete_roots(&program) {
            if let ast::ExpressionKind::MethodCall { method, .. } = root.kind.as_ref()
                && method.name != "echo"
                && method.name.contains("echo")
            {
                names.push(method.name.clone());
            }
        }
        names.sort();
        names.dedup();
        assert!(
            names.len() >= 2,
            "i32 and i64 must not share one echo specialization, got {names:?}"
        );
    }

    /// Every expression in a concrete function has a recorded type, so
    /// codegen does not have to guess one (#179).
    #[test]
    fn concrete_function_records_every_expression_type() {
        let source = "i32 add(i32 a, i32 b) { return a + b; }\n\
             i32 main() {\n\
             i32 n = add(1, 2);\n\
             i32 m = n > 0 ? n : 0;\n\
             return m;\n}\n";
        let (program, errors, _) = checked(source);
        assert!(errors.is_empty(), "{errors:?}");
        let untyped = crate::semantic::type_audit::untyped_expressions(&program);
        assert!(
            untyped.is_empty(),
            "{:?}",
            untyped.iter().map(|entry| format!("{}:{}", entry.kind, entry.span.start)).collect::<Vec<_>>()
        );
    }

    /// A slice view reuses elements in place, so a tuple or array element
    /// must match exactly: `[u8, u8]` items are not `[i16, i16]` (#214).
    #[test]
    fn slice_views_need_exact_tuple_elements() {
        use super::Type;
        let checker = TypeChecker::new();
        let prim = |p| Type::Primitive(p);
        let pair = |p: ast::PrimitiveType| Type::Tuple(vec![prim(p.clone()), prim(p)]);
        let narrow = Type::Slice { element: Box::new(pair(ast::PrimitiveType::U8)) };
        assert!(!checker.can_coerce_to_slice(&narrow, &pair(ast::PrimitiveType::I16)));
        assert!(checker.can_coerce_to_slice(&narrow, &pair(ast::PrimitiveType::U8)));
    }

    /// Literal arguments past the fixed parameters still get a type: the
    /// typed-variadic element type, or the natural width for a C variadic
    /// (#179).
    #[test]
    fn variadic_literal_arguments_record_their_types() {
        let source = "extern \"C\" { i32 printf(str format, ...); }\n\
             i64 total(i64 first, i64... rest) { return first; }\n\
             i32 main() {\n\
             printf(\"%d %lld\", 7, 5000000000);\n\
             total(1, 2, 3);\n\
             return 0;\n}\n";
        let (program, errors, _) = checked(source);
        assert!(errors.is_empty(), "{errors:?}");
        let mut literals = Vec::new();
        for (name, root) in concrete_roots(&program) {
            if name == "main" {
                collect_integer_literals(root, &mut literals);
            }
        }
        // `7` and `5000000000` at natural width, `1, 2, 3` as i64, `return 0` as i32.
        let expected = ["i32", "i64", "i64", "i64", "i64", "i32"];
        assert_eq!(literals.len(), expected.len(), "{literals:?}");
        for ((value, ty), want) in literals.iter().zip(expected) {
            assert_eq!(ty.as_deref(), Some(want), "literal {value}");
        }
    }

    fn collect_integer_literals(
        expression: &ast::Expression,
        out: &mut Vec<(i128, Option<String>)>,
    ) {
        use ast::{ExpressionKind, Literal};
        if let ExpressionKind::Literal(Literal::Integer(value)) = expression.kind.as_ref() {
            let ty = expression.ty.get().map(|ty| crate::types::Type::from_ast(&ty).to_string());
            out.push((*value, ty));
        }
        expression.for_each_child(&mut |child| collect_integer_literals(child, out));
    }

    /// `trait X = A + B;` is met by implementing each of its traits and is
    /// never implemented directly (#179).
    #[test]
    fn trait_aliases_hold_through_their_traits() {
        let base = "trait Named { i64 id(&self); }\n\
             trait Aged { i64 age(&self); }\n\
             trait Person = Named + Aged;\n\
             struct P { i64 n; }\n\
             impl Named for P { i64 id(&self) { return self.n; } }\n\
             i64 f<T{Person}>(&T p) { return p.id() + p.age(); }\n";
        let ok = type_errors_in(&format!(
            "{base}impl Aged for P {{ i64 age(&self) {{ return 1; }} }}\n\
             i32 main() {{ P p = {{ .n = 1 }}; return (i32)f(&p); }}\n"
        ));
        assert!(ok.is_empty(), "{ok:?}");
        let missing = type_errors_in(&format!(
            "{base}i32 main() {{ P p = {{ .n = 1 }}; return (i32)f(&p); }}\n"
        ));
        assert!(
            missing.iter().any(|m| m.contains("`P` does not implement `Aged` (through trait alias `Person`)")),
            "{missing:?}"
        );
    }

    /// An overload whose bound fails is skipped for one that fits; the bound
    /// is reported only when no overload fits.
    #[test]
    fn an_unmet_bound_skips_an_overload_without_reporting_it() {
        for accepted in ["(&c).read(true);", "pick(t, true);"] {
            let errors = type_errors(accepted);
            assert!(errors.is_empty(), "{accepted} {errors:?}");
        }
        let copy = crate::diagnostics::messages::bound_requires_copy(&"Tok");
        for rejected in ["(&c).look(5);", "keep(t, 5);"] {
            let errors = type_errors(rejected);
            assert!(errors.iter().any(|message| message.contains(&copy)), "{rejected} {errors:?}");
        }
    }

    /// A named variant field of a precompiled enum owns its value, and a task
    /// handle is never Copy, whatever its payload.
    #[test]
    fn a_copy_bound_rejects_imported_named_variants_and_tasks() {
        let dir = std::env::temp_dir().join(format!("agc-enum-import-{}", std::process::id()));
        std::fs::create_dir_all(&dir).expect("create temp dir");
        let path = dir.join("msgs.ag");
        std::fs::write(
            &path,
            "trait Drop { void drop(*self); }\n\
             struct Text { u8* bytes; }\n\
             impl Drop for Text { void drop(*self) {} }\n\
             enum Msg { Note { Text body; }; Empty; }\n\
             enum Mode { On; Off; }\n",
        )
        .expect("write module");
        let module = crate::module_artifact::ModuleArtifact::from_source(&path).expect("module");
        std::fs::remove_dir_all(&dir).ok();
        let check = |target: &str| {
            let source = format!(
                "i64 pick<T{{Copy}}>(T value) {{ return 0; }}\ni64 run({target} value) {{ return pick(value); }}\n"
            );
            let program = parsed(&source);
            let (errors, _) = TypeChecker::new()
                .with_imported_modules(&[module.clone()])
                .check_program_with_table(&program, &mut CompilerSymbolTable::new());
            errors.into_iter().map(|error| error.message).collect::<Vec<_>>()
        };
        for owner in ["Msg", "Task<i64>"] {
            let copy = crate::diagnostics::messages::bound_requires_copy(&owner);
            let errors = check(owner);
            assert!(errors.iter().any(|message| message.contains(&copy)), "{owner} {errors:?}");
        }
        assert!(check("Mode").is_empty(), "{:?}", check("Mode"));
    }

    /// Methods on a bounded type parameter are typed through its bounds,
    /// supertraits included, with the bound's arguments and bindings (#179).
    #[test]
    fn bound_methods_resolve_through_supertraits() {
        let check = |body: &str| {
            let source = format!(
                "trait Parent<X> {{ X give(&self, X x); }}\n\
                 trait Child<Y> = Parent<Y> {{ i64 tag(&self); }}\n\
                 trait Pair<A, B> {{ A left(&self); B right(&self); }}\n\
                 trait Named {{ i64 id(&self); }}\n\
                 trait Sink<X> {{ U echo<U>(&self, X x, U y); }}\n\
                 trait Maker {{ U make<U>(&self); }}\n\
                 trait Provider = Child<i64> {{}}\n\
                 trait Selfish = Parent<Self> {{}}\n\
                 trait Holder = Parent<Item> {{ type Item; }}\n\
                 trait Filler = Holder<Item = i64> {{}}\n\
                 {body}\n"
            );
            type_errors_in(&source)
        };
        let ok = check("i64 f<T{Child<i64>}>(T t) { i64 v = t.give(5); return v + t.tag(); }");
        assert!(ok.is_empty(), "{ok:?}");
        let ordered = check("i64 f<T{Pair<i64, bool>}>(T t) { bool b = t.right(); return t.left(); }");
        assert!(ordered.is_empty(), "{ordered:?}");
        let wrong = check("i64 f<T{Child<i64>}>(T t) { bool b = true; return t.give(b); }");
        assert!(
            wrong.iter().any(|m| m.contains("argument to `Parent.give` expects i64, found bool")),
            "{wrong:?}"
        );
        // The method's own `U` is not the caller's `U` named in the bound.
        let shadowed =
            check("bool f<U, T{Sink<U>}>(T t, U x) { bool b = t.echo(x, true); return b; }");
        assert!(shadowed.is_empty(), "{shadowed:?}");
        // A later bound's arguments reach the supertrait edge, whatever
        // the order the bounds are written in.
        let merged = check("i64 f<T{Child}>(T t) where T{Child<i64>} { return t.give(5); }");
        assert!(merged.is_empty(), "{merged:?}");
        // The child's argument can also arrive through another bound's
        // supertrait, in either order.
        for bounds in ["Child, Provider", "Provider, Child", "Holder, Filler", "Filler, Holder"] {
            let indirect = check(&format!("i64 f<T{{{bounds}}}>(T t) {{ return t.give(5); }}"));
            assert!(indirect.is_empty(), "{bounds}: {indirect:?}");
        }
        // `Self` in a supertrait edge is the bounded parameter.
        let selfish = check("T f<T{Selfish}>(T t, T u) { return t.give(u); }");
        assert!(selfish.is_empty(), "{selfish:?}");
        let uninferred = check("i64 f<T{Maker}>(T t) { i64 v = t.make(); return v; }");
        assert!(
            uninferred.iter().any(|m| m.contains("cannot infer type parameter `U` of `Maker.make`")),
            "{uninferred:?}"
        );
        let missing = check("i64 f<T>(T t) { return t.id(); }");
        assert!(
            missing.iter().any(|m| m.contains("cannot call method `id` on type parameter `T`")
                && m.contains("T{Named}")),
            "{missing:?}"
        );
    }

    #[test]
    fn rejects_types_that_contain_themselves_by_value() {
        let cases = [
            ("struct R { i64 n; R inner; }", "struct", "R"),
            ("struct R { R items[2]; }", "struct", "R"),
            ("struct R { [i64, R] pair; }", "struct", "R"),
            ("struct Pair<T> { T a; T b; }\nstruct R { Pair<R> pair; }", "struct", "R"),
            ("struct G<T> { G<G<T>> next; }", "struct", "G"),
            ("enum E { Leaf(i64); Node(E); }", "enum", "E"),
        ];
        let contains = |kind: &str, name: &str| msg::type_contains_itself(kind, name);
        for (source, kind, name) in cases {
            assert_eq!(type_errors_in(source), [contains(kind, name)], "{source}");
        }
        let mut mutual = type_errors_in("struct A { B b; }\nstruct B { A a; }");
        mutual.sort();
        assert_eq!(mutual, [contains("struct", "A"), contains("struct", "B")]);
    }

    #[test]
    fn accepts_types_that_reach_themselves_through_pointers() {
        let source = "struct Vec<T> { T* data; i64 len; }\n\
                      struct Pair<T> { T a; T b; }\n\
                      struct Node { Node* next; Vec<Node> children; Pair<Pair<i64>> span; }\n\
                      enum List { Nil; Cons(i64, List*); }\n\
                      struct Holder<T> { T* data; }\n\
                      struct Outer<T> { Holder<Holder<T>> value; }\n\
                      struct T { Wrap<i64> value; }\n\
                      struct Wrap<T> { T value; }\n\
                      struct Ref<T> { Wrap<T*> field; }";
        assert!(type_errors_in(source).is_empty(), "{:?}", type_errors_in(source));
    }

    /// A byte pointer may gain `const` implicitly but never lose it (#123).
    /// Both sides are parameters: a local's leading `const` qualifies the
    /// binding, not the pointee.
    #[test]
    fn byte_pointers_convert_to_const_but_not_back() {
        let check = |from: &str, to: &str| {
            type_errors_in(&format!("void g({to} q) {{}}\nvoid f({from} p) {{ g(p); }}\n"))
        };
        for (from, to) in [
            ("u8*", "const u8*"),
            ("i8*", "const i8*"),
            ("u8*", "const i8*"),
            ("i8*", "u8*"),
        ] {
            let errors = check(from, to);
            assert!(errors.is_empty(), "{from} -> {to}: {errors:?}");
        }
        for (from, to) in [
            ("const u8*", "u8*"),
            ("const i8*", "i8*"),
            ("const u8*", "i8*"),
        ] {
            assert!(!check(from, to).is_empty(), "{from} -> {to} should be rejected");
        }
    }

    /// A local's leading `const` qualifies a pointer's pointee, as it does for
    /// parameters and fields (#161).
    #[test]
    fn a_local_const_pointer_points_to_const() {
        let accepted = "void f(const u8* c, u8* m) { const u8* p = c; const u8* q = m; }\n";
        assert!(type_errors_in(accepted).is_empty(), "{:?}", type_errors_in(accepted));
        let rejected = "void sink(u8* p) {}\nvoid f(u8* m) { const u8* p = m; sink(p); }\n";
        assert!(!type_errors_in(rejected).is_empty(), "sink(p) should be rejected");
    }

    #[test]
    fn str_converts_implicitly_with_byte_pointers() {
        let ok = "void take_mut(u8* p) {}\n\
                  void take_const(const u8* p) {}\n\
                  void take_str(str s) {}\n\
                  T take_gen_ptr<T>(u8* p, T x) { return x; }\n\
                  T take_gen_str<T>(str s, T x) { return x; }\n\
                  struct Box<T> { T value; }\n\
                  impl Box<str> { i32 tag() { return 1; } }\n\
                  impl Box<u8*> { i32 tag() { return 2; } }\n\
                  i32 f(str s, u8* p) {\n\
                      u8* a = s;\n\
                      const u8* b = s;\n\
                      str c = p;\n\
                      take_mut(s);\n\
                      take_const(s);\n\
                      take_str(p);\n\
                      i32 x = take_gen_ptr(s, 1);\n\
                      i32 y = take_gen_str(p, 2);\n\
                      return x + y + Box<u8*>.tag() + Box<str>.tag();\n\
                  }\n";
        assert!(type_errors_in(ok).is_empty(), "{:?}", type_errors_in(ok));
    }

    #[test]
    fn rejects_large_recursive_generic_types_and_accepts_large_nonrecursive_ones() {
        let tail = vec!["u8"; 510].join(", ");
        let recursive = format!("struct Id<T> {{ T held; }}\nstruct R {{ Id<[R, {tail}]> f; }}\n");
        assert_eq!(type_errors_in(&recursive), [msg::type_contains_itself("struct", "R")]);

        let nonrecursive = format!("struct Id<T> {{ T held; }}\nstruct Big {{ Id<[{tail}]> f; }}\n");
        assert!(type_errors_in(&nonrecursive).is_empty(), "{:?}", type_errors_in(&nonrecursive));
    }

    #[test]
    fn a_packed_field_is_checked_to_its_last_type() {
        // 20,000 types, and only the innermost level holds the aligned one.
        let mut source = String::from("#[align(16)] struct Aligned { u8 a; }\nstruct W0 { Aligned held; }\n");
        for level in 1..=20 {
            let mut fields = format!("W{} inner;", level - 1);
            for leaf in 0..1000 {
                source.push_str(&format!("struct L{level}_{leaf} {{ u8 a; }}\n"));
                fields.push_str(&format!(" L{level}_{leaf} leaf{leaf};"));
            }
            source.push_str(&format!("struct W{level} {{ {fields} }}\n"));
        }
        source.push_str("#[packed] struct P { W20 held; }\ni32 main() { return 0; }\n");
        let field = crate::types::Type::Named { path: vec!["W20".to_string()], generics: Vec::new() };
        assert_eq!(type_errors_in(&source), [msg::packed_holds_aligned("P", &field)]);

        // Deep generic chains are solved exactly, without a size or depth cap.
        let mut generic_chain = String::from("#[align(16)] struct Aligned { u8 a; }\nstruct D0<T> { T held; }\n");
        for level in 1..=5000 {
            generic_chain.push_str(&format!("struct D{level}<T> {{ D{}<T> held; }}\n", level - 1));
        }
        let bad_chain = format!("{generic_chain}#[packed] struct P {{ D5000<Aligned> held; }}\ni32 main() {{ return 0; }}\n");
        let bad_field = crate::types::Type::Named {
            path: vec!["D5000".to_string()],
            generics: vec![crate::types::Type::Named { path: vec!["Aligned".to_string()], generics: Vec::new() }],
        };
        assert_eq!(type_errors_in(&bad_chain), [msg::packed_holds_aligned("P", &bad_field)]);
        let ok_chain = format!("{generic_chain}#[packed] struct P {{ D5000<u8> held; }}\ni32 main() {{ return 0; }}\n");
        assert!(type_errors_in(&ok_chain).is_empty(), "{:?}", type_errors_in(&ok_chain));

        // `G` never ends, which is reported without hanging or missing aligned fields.
        for next in ["G<G<T>>", "G<[T, T]>"] {
            let endless = type_errors_in(&format!(
                "struct G<T> {{ u8 a; {next} next; }}\n#[packed] struct P {{ G<i64> held; }}\ni32 main() {{ return 0; }}\n",
            ));
            assert_eq!(endless, [msg::type_contains_itself("struct", "G")], "{endless:?}");

            let endless_aligned = type_errors_in(&format!(
                "#[align(16)] struct Aligned {{ u8 a; }}\n\
                 struct G<T> {{ T v; {next} next; }}\n\
                 #[packed] struct P {{ G<Aligned> held; }}\n\
                 i32 main() {{ return 0; }}\n",
            ));
            let g_aligned = crate::types::Type::Named {
                path: vec!["G".to_string()],
                generics: vec![crate::types::Type::Named { path: vec!["Aligned".to_string()], generics: Vec::new() }],
            };
            assert!(endless_aligned.contains(&msg::type_contains_itself("struct", "G")), "{endless_aligned:?}");
            assert!(endless_aligned.contains(&msg::packed_holds_aligned("P", &g_aligned)), "{endless_aligned:?}");
        }
    }

    #[test]
    fn ptr_type_equals_star_and_null_is_context_typed() {
        let ok = "struct Node { i64 x; }\n\
            void take_mut(Node* p) {}\n\
            void take_const(Ptr<const u8> p) {}\n\
            void take_fn(i32(i32) f) {}\n\
            void take_str(str s) {}\n\
            void f(Ptr<Node> p, const u8* c) {\n\
                Node* a = p;\n\
                Ptr<Node> b = a;\n\
                Ptr<const u8> d = c;\n\
                take_mut(b);\n\
                take_const(d);\n\
                take_mut(null);\n\
                take_const(null);\n\
                take_fn(null);\n\
                take_str(null);\n\
                let typed = Ptr<Node>(null);\n\
                bool checks = typed == null && null == typed && d != null;\n\
            }\n";
        assert!(type_errors_in(ok).is_empty(), "{:?}", type_errors_in(ok));

        let const_leak = "void sink(Ptr<u8> p) {}\nvoid f(Ptr<u8> m) { Ptr<const u8> p = m; sink(p); }\n";
        assert!(!type_errors_in(const_leak).is_empty(), "Ptr<const u8> must not pass to Ptr<u8>");

        let ambig = "void f() { let p = null; }\n";
        let errs = type_errors_in(ambig);
        assert!(errs.iter().any(|e| e.contains("cannot infer type for `null`")), "{errs:?}");

        let ref_null = "void f() { &i32 r = null; }\n";
        let errs = type_errors_in(ref_null);
        assert!(errs.iter().any(|e| e.contains("cannot use `null` for reference type")), "{errs:?}");
    }

    #[test]
    fn deep_constant_ternary_sum_reuses_cached_values() {
        std::thread::Builder::new()
            .stack_size(crate::driver::STACK_BYTES)
            .spawn(|| {
                let ternaries = vec!["(flag ? 0 : 0)"; 12].join(" + ");
                let tail = " + 0".repeat(500);
                let ok = format!("i32 f(bool flag) {{ return {ternaries}{tail}; }}\n");
                let errs = type_errors_in(&ok);
                assert!(errs.is_empty(), "{errs:?}");

                let misfit = format!("u8 f(bool flag) {{ return {ternaries}{tail} + 300; }}\n");
                let errs = type_errors_in(&misfit);
                assert!(!errs.is_empty(), "expected range error for + 300 into u8");
            })
            .unwrap()
            .join()
            .unwrap();
    }

    #[test]
    fn deeply_nested_lambda_method_arguments_do_not_recheck_exponentially() {
        let mut expr = "x".to_string();
        for _ in 0..22 {
            expr = format!("Boxed.make(x).apply((x) => {expr})");
        }
        let code = format!(
            "struct Boxed {{ i32 v; }}\n\
             impl Boxed {{\n\
                 Boxed make(i32 v) {{ Boxed out = {{ .v = v }}; return out; }}\n\
                 i32 apply(&self, i32(i32) f) {{ return f(self.v); }}\n\
             }}\n\
             i32 f(i32 x) {{ return {expr}; }}\n"
        );
        let errs = type_errors_in(&code);
        assert!(errs.is_empty(), "{errs:?}");
    }
}

/// A folded literal-only integer as sign and magnitude, so every value from
/// -u128::MAX to u128::MAX is exact: a u128 sum such as 2^127 fits, and
/// i128::MIN is an ordinary negative value (#214).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
struct ConstInt {
    neg: bool,
    mag: u128,
}

impl ConstInt {
    /// A folded value; zero is never negative.
    fn new(neg: bool, mag: u128) -> Self {
        ConstInt { neg: neg && mag != 0, mag }
    }

    fn negate(self) -> Self {
        ConstInt::new(!self.neg, self.mag)
    }

    fn from_i128(value: i128) -> Self {
        ConstInt::new(value < 0, value.unsigned_abs())
    }

    /// The value as an i128, when it is in range.
    fn to_i128(self) -> Option<i128> {
        if self.neg {
            0i128.checked_sub_unsigned(self.mag)
        } else {
            i128::try_from(self.mag).ok()
        }
    }

    /// Exact `self + other`; None past the u128 magnitude range.
    fn add(self, other: Self) -> Option<Self> {
        if self.neg == other.neg {
            return self.mag.checked_add(other.mag).map(|mag| ConstInt::new(self.neg, mag));
        }
        Some(if self.mag >= other.mag {
            ConstInt::new(self.neg, self.mag - other.mag)
        } else {
            ConstInt::new(other.neg, other.mag - self.mag)
        })
    }

    /// Exact `self >> shift`, flooring like an arithmetic shift.
    fn shift_right(self, shift: u128) -> Self {
        if shift >= 128 {
            return ConstInt::new(self.neg, u128::from(self.neg));
        }
        let quotient = self.mag >> shift;
        let inexact = quotient << shift != self.mag;
        ConstInt::new(self.neg, quotient + u128::from(self.neg && inexact))
    }
}

/// Why a literal-only expression has no checked value set.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ConstFoldError {
    /// A value leaves the u128 magnitude range.
    Overflow,
    /// More `?:` branch combinations than `CONST_MAX_CHOICES`.
    TooManyBranches,
}

/// Why one binary evaluation of a literal-only expression has no value.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ConstStop {
    /// The value leaves the u128 magnitude range.
    Overflow,
    /// No value on this combination: a division by zero or a negative shift.
    /// The other combinations are still checked.
    Undefined,
}

/// Deduplicated set of outcomes for a literal-only integer subtree.
#[derive(Clone, Debug)]
struct ConstValues {
    ternaries: u32,
    outcomes: Vec<ConstOutcome>,
}

/// One distinct outcome of a literal-only integer subtree.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum ConstOutcome {
    Value(ConstInt),
    Misfit(ConstInt),
    Undefined,
}

/// Most `?:` branch combinations one literal-only expression is checked over.
const CONST_MAX_CHOICES: u64 = 4096;
