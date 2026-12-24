use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::attributes::validate_global_attributes;
use crate::diagnostics::messages as msg;
use crate::lexer::Span;
use crate::module_artifact::{ModuleArtifact, ast_type_from_canonical_key};
use crate::parser::ast;
use crate::semantic::analyzer::Analyzer;
use crate::semantic::monomorph::MonomorphRequest;
use crate::semantic::send_check::{self, DefView};
use crate::symbol_table::{CompilerPhase, CompilerSymbolTable, SymbolId, SymbolKind};
use crate::traits::validate_traits_with_imports;
use crate::types::{
    StructAttrError, Type, TypeContext, TypeLayout, is_bool, is_integer, is_numeric, is_string,
    is_void, parse_struct_attributes, struct_layout,
};

mod bounds;
mod callback_abi;
mod lambda;

const MAX_TYPE_CHECK_DEPTH: usize = 32;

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

/// Identifies a `let` statement whose type was inferred: its file, byte
/// range and expansion tag, so synthesized statements at one source span
/// (macro bodies, `lock` blocks) stay distinct.
pub type InferredLetKey = (u32, usize, usize, u32);

fn inferred_let_key(span: Span) -> InferredLetKey {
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

#[derive(Debug, Clone, PartialEq)]
pub struct ResolvedCallable {
    pub identity: CallableIdentity,
    pub returns_reference: bool,
    pub returns_mutable: bool,
    pub reference_parameters: Vec<usize>,
    /// The `&mut T` subset of `reference_parameters`.
    pub mutable_parameters: Vec<usize>,
    /// As declared: this tells overloads apart that have no source here.
    pub parameters: Vec<Type>,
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
    iterator: ast::Type,
    item: Option<ast::Type>,
}

/// Keyed by the span of the loop.
pub type IterationTypes = HashMap<(u32, usize, usize), IterationType>;

#[derive(Default)]
pub struct TypeChecker {
    pub(crate) const_obligations: Vec<super::const_generics::Obligation>,
    pub(crate) const_conditions: Vec<super::const_generics::Condition>,
    /// Const specializations whose bounds fail, by self-type span and owner.
    /// They register no methods, are not checked, and are dropped after
    /// checking, as a generic impl whose bounds fail is never instantiated.
    inapplicable_impls: Vec<(Span, Type)>,
    callback_abi: callback_abi::CallbackAbiState,
    lambdas: lambda::LambdaState,
    errors: Vec<TypeError>,
    expression_depth: usize,
    scopes: Vec<HashMap<String, (Type, bool)>>,
    known_type_ids: HashSet<SymbolId>,
    known_types: HashMap<String, SymbolId>,
    struct_defs: HashMap<String, StructDef>,
    enum_defs: HashMap<String, EnumDef>,
    moved_locals: Vec<HashSet<String>>,
    static_vars: Vec<HashSet<String>>,
    volatile_vars: Vec<HashSet<String>>,
    volatile_globals: HashSet<String>,
    current_return: Option<Type>,
    /// The type a method-chain receiver must produce for the calls after it,
    /// set just before that receiver is checked (#210).
    chain_expectation: Option<ChainExpectation>,
    current_type_params: HashSet<String>,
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
    casts: HashMap<(String, String), ()>,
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
    pub resolved_iter_types: IterationTypes,
    /// Bare enum constructors (`Some(x)`, `None`, `Ok(x)`, `Err(x)`) resolved
    /// via expected-type inference during typeck; applied to the AST after typeck.
    pub bare_constructors: HashMap<(u32, usize, usize), BareConstructorRewrite>,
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
    inferred_lets: HashMap<InferredLetKey, (Type, Span)>,
}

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
    receiver: Type,
    name: String,
    args: Vec<Type>,
    style: MethodCallStyle,
    origin_span: Span,
}

/// A bare enum constructor (`Some(x)`, `None`, `Ok(x)`, `Err(x)`) resolved
/// via expected-type inference during typeck. The driver rewrites the AST node
/// into an `Enum.Variant(...)` construction after typeck, mirroring the
/// `populate_for_in_iterator_types` post-pass.
#[derive(Debug, Clone)]
pub struct BareConstructorRewrite {
    /// Enum type name ("Optional", "Result").
    pub enum_name: String,
    /// Variant name ("Some", "None", "Ok", "Err").
    pub variant: String,
    /// Concrete generic arguments (e.g. [i32] for `Optional<i32>`).
    pub generics: Vec<ast::Type>,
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

#[derive(Debug, Clone)]
struct StructDef {
    type_params: Vec<String>,
    fields: HashMap<String, Type>,
    /// Field names as declared, for positional initializers.
    field_order: Vec<String>,
    /// Marked `#[safe]`: trusted to cross a thread boundary.
    thread_safe: bool,
    /// Marked `#[packed]`: its fields may be unaligned.
    packed: bool,
}

#[derive(Debug, Clone)]
struct VariantInfo {
    payload: Vec<ast::Type>,
}

#[derive(Debug, Clone)]
struct EnumDef {
    backing_type: ast::PrimitiveType,
    variants: HashMap<String, VariantInfo>,
    type_params: Vec<String>,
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
        let mut normalized = source.clone();
        let defaults = self
            .generic_defaults
            .iter()
            .map(|(name, params)| (name.clone(), params.clone()))
            .collect::<Vec<_>>();
        if let Err(message) = ast::apply_generic_defaults(&mut normalized, &defaults) {
            self.error(message, source.span);
        }
        Self::expand_imported_type_aliases(Type::from_ast(&normalized), &self.type_aliases)
    }

    pub fn with_imported_modules(mut self, modules: &[ModuleArtifact]) -> Self {
        self.imported_modules = modules.to_vec();
        for module in modules {
            self.ingest_module(module);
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
        table.touch_phase(CompilerPhase::TypeCheck, "type checking start");
        let mut analyzer = Analyzer::new();
        analyzer.inject_imported_modules(&self.imported_modules);
        for error in analyzer.analyze_program_with_table(program, table) {
            self.errors.push(TypeError {
                message: error.message,
                span: error.span,
            });
        }
        table.record_program_symbols(program, CompilerPhase::TypeCheck);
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
        self.collect_known_types(program, table);
        self.register_imported_types();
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
        for obligation in std::mem::take(&mut self.const_obligations) {
            let bounds = self.collect_bounds(Some(&obligation.generics));
            self.bounds_satisfied(&bounds, &obligation.mapping, None, obligation.span);
        }
        self.collect_struct_layouts(program);
        self.check_recursive_value_types(program);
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
            }
            if let ast::ItemKind::ExternFunction(_) = &item.kind {
                self.errors
                    .extend(Self::check_function_attributes(&item.attributes));
            }
            if let ast::ItemKind::GlobalVariable(var) = &item.kind {
                self.check_global_variable(program, var);
            }
            if let ast::ItemKind::Impl(impl_item) = &item.kind {
                let self_ty = Type::from_ast(&impl_item.self_type);
                if self.is_inapplicable(impl_item, &self_ty) {
                    continue;
                }
                let mut type_params = Self::type_param_names(impl_item.generics.as_ref());
                type_params.extend(impl_item.implicit_type_params.iter().cloned());
                self.current_impl_generics = impl_item.generics.clone();
                self.check_super_traits(impl_item, &self_ty, &type_params);
                for impl_member in &impl_item.items {
                    match impl_member {
                        ast::ImplItemKind::Function(func) => {
                            self.errors
                                .extend(Self::check_function_attributes(&func.attributes));
                            self.check_impl_method(&self_ty, func, &type_params);
                        }
                        ast::ImplItemKind::Cast(cast) => {
                            self.check_impl_cast(&self_ty, cast, &type_params);
                        }
                        _ => {}
                    }
                }
            }
        }
        *table = std::mem::take(&mut self.lambdas.symbols);
        table.touch_phase(
            CompilerPhase::TypeCheck,
            format!("type checking done (errors={})", self.errors.len()),
        );
        // Checking a concrete instantiation can resolve a method the generic
        // body only knew through a bound (`v.echo(5)` on `T{Echo}`). Those
        // requests used to be discarded, so codegen never saw `S.echo<i32>`
        // (#198). Drain them to a fixpoint, once each.
        let mut pending = std::mem::take(&mut self.monomorph_requests);
        let mut requests = Vec::new();
        let mut seen = HashSet::default();
        // Each round can request a deeper type (`W<W<S>>` from `W<S>`),
        // which the seen-set never stops. Bound it as monomorphization does.
        let mut generation = 0usize;
        while !pending.is_empty() {
            generation += 1;
            if generation > crate::semantic::monomorph::MAX_FIXPOINT_GENERATIONS {
                self.errors.push(TypeError {
                    message: msg::generic_requests_did_not_converge(generation - 1),
                    span: pending[0].call_span(),
                });
                break;
            }
            for request in pending.drain(..) {
                let key = Self::monomorph_request_key(&request);
                if !seen.insert(key) {
                    continue;
                }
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
                        let self_ty = Type::from_ast(&impl_item.self_type);
                        let key = Self::impl_method_key(&self_ty, method);
                        self.check_implicit_guards(&key, mapping, *call_span);
                        self.check_implicit_method_guards(&key, mapping, *call_span);
                    }
                }
                requests.push(request);
            }
            pending = std::mem::take(&mut self.monomorph_requests);
        }
        (std::mem::take(&mut self.errors), requests)
    }

    /// Consume the resolved iterator types map for post-typeck AST population.
    pub fn take_resolved_iter_types(&mut self) -> IterationTypes {
        std::mem::take(&mut self.resolved_iter_types)
    }

    /// Consume bare-constructor rewrite records for post-typeck AST rewriting.
    pub fn take_bare_constructors(
        &mut self,
    ) -> HashMap<(u32, usize, usize), BareConstructorRewrite> {
        std::mem::take(&mut self.bare_constructors)
    }

    /// Consume inferred `let` bindings for post-typeck AST materialization.
    pub fn take_inferred_lets(&mut self) -> HashMap<InferredLetKey, (Type, Span)> {
        std::mem::take(&mut self.inferred_lets)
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

    fn ingest_module(&mut self, module: &ModuleArtifact) {
        if !self
            .imported_source_hashes
            .insert(module.source_hash_fnv1a64)
        {
            return;
        }
        for export in &module.exports {
            match export.kind {
                crate::module_artifact::ExportKind::Function => {
                    if let Ok((params, return_type)) =
                        crate::types::parse_canonical_function_signature(&export.signature)
                    {
                        let sig = FunctionSig {
                            params: params.clone(),
                            return_type: return_type.clone(),
                            type_params: export.type_params.clone(),
                            bounds: Vec::new(),
                            // Signature-only placeholder: the params/return
                            // must be carried so monomorphizing the imported
                            // generic function yields a correctly-typed
                            // mangled instance (identity__i64). The body stays
                            // empty; codegen emits an external declaration.
                            source: std::sync::Arc::new(ast::FunctionItem {
                                name: ast::Identifier {
                                    name: export.name.clone(),
                                    span: Span::default(),
                                },
                                generics: Self::export_type_params_to_generics(&export.type_params),
                                is_variadic: export.is_variadic,
                                parameters: params
                                    .iter()
                                    .enumerate()
                                    .map(|(index, param_type)| ast::Parameter {
                                        name: ast::Identifier {
                                            name: format!("p{index}"),
                                            span: Span::default(),
                                        },
                                        param_type: param_type.to_ast(),
                                        is_mutable: false,
                                        is_variadic: false,
                                        span: Span::default(),
                                    })
                                    .collect(),
                                return_type: if matches!(return_type, Type::Unit) {
                                    None
                                } else {
                                    Some(return_type.to_ast())
                                },
                                body: ast::Block {
                                    statements: Vec::new(),
                                    span: Span::default(),
                                },
                            }),
                            is_variadic: export.is_variadic,
                            is_imported: true,
                        };
                        self.imported_functions
                            .entry(export.name.clone())
                            .or_default()
                            .push(sig);

                        if let Some((owner_name, method_name)) = export.name.split_once("::") {
                            let owner_ty =
                                Type::from_canonical_key(owner_name).unwrap_or_else(|_| {
                                    Type::Named {
                                        path: vec![owner_name.to_string()],
                                        generics: Vec::new(),
                                    }
                                });
                            let owner_key = self.method_key(&owner_ty);
                            let method_sig = MethodSig {
                                params: params.clone(),
                                return_type: return_type.clone(),
                                type_params: export.type_params.clone(),
                                owner: owner_ty.clone(),
                                bounds: Vec::new(),
                                source_impl: std::sync::Arc::new(ast::ImplItem {
                                    generics: None,
                                    trait_ref: None,
                                    self_type: owner_ty.to_ast(),
                                    items: Vec::new(),
                                    implicit_type_params: Vec::new(),
                                }),
                                source_method: std::sync::Arc::new(ast::ImplFunction {
                                    name: ast::Identifier {
                                        name: method_name.to_string(),
                                        span: Span::default(),
                                    },
                                    generics: None,
                                    is_variadic: export.is_variadic,
                                    parameters: params
                                        .iter()
                                        .enumerate()
                                        .map(|(i, p)| ast::Parameter {
                                            name: ast::Identifier {
                                                name: format!("p{i}"),
                                                span: Span::default(),
                                            },
                                            param_type: p.to_ast(),
                                            is_mutable: false,
                                            is_variadic: false,
                                            span: Span::default(),
                                        })
                                        .collect(),
                                    method_kind: if let Some(first) = params.first() {
                                        // A receiver is a first parameter naming the owner
                                        // itself (by value, pointer, or reference) — any
                                        // other first parameter makes this a static
                                        // method, even when it is a pointer (e.g.
                                        // `Terminal.new(BufWriter*, ...)`). The owner is
                                        // compared first, because a pointer owner such as
                                        // `impl S*` takes `self` by value as `S*`.
                                        match first {
                                            _ if *first == owner_ty => {
                                                ast::MethodKind::InstanceValue
                                            }
                                            Type::Pointer { inner, is_mutable, .. }
                                            | Type::Reference { inner, is_mutable }
                                                if **inner == owner_ty =>
                                            {
                                                ast::MethodKind::InstancePointer {
                                                    is_mutable: *is_mutable,
                                                }
                                            }
                                            _ => ast::MethodKind::Static,
                                        }
                                    } else {
                                        ast::MethodKind::Static
                                    },
                                    visibility: ast::Visibility::Public,
                                    return_type: if matches!(return_type, Type::Unit) {
                                        None
                                    } else {
                                        Some(return_type.to_ast())
                                    },
                                    body: ast::Block {
                                        statements: Vec::new(),
                                        span: Span::default(),
                                    },
                                    attributes: Vec::new(),
                                    body_bounds: Vec::new(),
                                    span: Span::default(),
                                }),
                            };
                            let symbol_id =
                                (self.method_symbols.len() + 100_000 + self.methods.len()) as u64;
                            self.method_symbols.insert(symbol_id, method_sig);
                            self.methods
                                .entry((owner_key, method_name.to_string()))
                                .or_default()
                                .push(symbol_id);
                        }
                    }
                }
                crate::module_artifact::ExportKind::Struct => {
                    self.imported_types.insert(export.name.clone());
                    let mut fields = HashMap::default();
                    for field in &export.fields {
                        if let Ok(field_ty) =
                            crate::types::Type::from_canonical_key(&field.type_key)
                        {
                            fields.insert(field.name.clone(), field_ty);
                        }
                    }
                    // Register only a complete definition; an empty struct is one.
                    if fields.len() == export.fields.len() {
                        self.struct_defs.insert(
                            export.name.clone(),
                            StructDef {
                                type_params: export.type_params.clone(),
                                field_order: export.fields.iter().map(|f| f.name.clone()).collect(),
                                fields,
                                thread_safe: export.thread_safe,
                                packed: export.layout.is_some_and(|layout| layout.packed),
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
                crate::module_artifact::ExportKind::Enum => {
                    self.imported_types.insert(export.name.clone());
                    let backing_type = export
                        .enum_backing_type
                        .as_deref()
                        .and_then(|text| ast_type_from_canonical_key(text).ok())
                        .and_then(|ty| match *ty.kind {
                            ast::TypeKind::Primitive(ref primitive) => Some(primitive.clone()),
                            _ => None,
                        })
                        .unwrap_or(ast::PrimitiveType::I32);
                    let variants = export
                        .enum_variants
                        .iter()
                        .map(|variant| {
                            (
                                variant.name.clone(),
                                VariantInfo {
                                    payload: variant
                                        .payload_types
                                        .iter()
                                        .map(|key| ast_type_from_canonical_key(key))
                                        .collect::<Result<Vec<_>, _>>()
                                        .unwrap_or_else(|_| vec![]),
                                },
                            )
                        })
                        .collect::<HashMap<_, _>>();
                    self.enum_defs.insert(
                        export.name.clone(),
                        EnumDef {
                            backing_type: backing_type.clone(),
                            variants,
                            type_params: export.type_params.clone(),
                        },
                    );
                    self.register_enum_layout(&export.name, &backing_type);
                }
                crate::module_artifact::ExportKind::Trait => {
                    self.imported_traits.insert(export.name.clone());
                }
                crate::module_artifact::ExportKind::Constant
                | crate::module_artifact::ExportKind::Global => {
                    if let Some(type_key) = &export.type_key {
                        if let Ok(ty) = crate::types::Type::from_canonical_key(type_key) {
                            self.global_variables.insert(export.name.clone(), ty);
                        }
                    }
                }
                crate::module_artifact::ExportKind::TypeAlias => {
                    if let Some(type_key) = &export.type_key {
                        if let Ok(ast_ty) = ast_type_from_canonical_key(type_key) {
                            self.type_aliases.insert(export.name.clone(), ast_ty);
                        }
                    }
                }
            }
        }
    }

    fn export_type_params_to_generics(type_params: &[String]) -> Option<ast::Generics> {
        if type_params.is_empty() {
            return None;
        }
        let params = type_params
            .iter()
            .map(|name| {
                ast::GenericParam::Type(ast::TypeParam {
                    name: ast::Identifier {
                        name: name.clone(),
                        span: Span::default(),
                    },
                    bounds: Vec::new(),
                    default: None,
                    span: Span::default(),
                })
            })
            .collect::<Vec<_>>();
        Some(ast::Generics {
            params,
            where_clause: None,
            span: Span::default(),
        })
    }

    fn register_imported_types(&mut self) {
        for name in &self.imported_types {
            if self.known_types.contains_key(name) {
                continue;
            }
            let id = self.known_type_ids.len() as SymbolId + 10_000;
            self.known_type_ids.insert(id);
            self.known_types.insert(name.clone(), id);
        }
    }

    fn collect_imported_functions(&mut self, table: &mut CompilerSymbolTable) {
        for (name, sigs) in &self.imported_functions {
            for (index, sig) in sigs.iter().enumerate() {
                let symbol_key = format!("imported::{name}::{index}");
                let symbol_id = table.intern_symbol(
                    symbol_key.clone(),
                    SymbolKind::Function,
                    None,
                    CompilerPhase::TypeCheck,
                );
                self.function_symbols.insert(symbol_id, sig.clone());
                self.functions
                    .entry(name.clone())
                    .or_default()
                    .push(symbol_id);
            }
        }
    }

    fn collect_known_types(&mut self, program: &ast::Program, table: &mut CompilerSymbolTable) {
        for item in &program.items {
            match &item.kind {
                ast::ItemKind::Struct(struct_item) => {
                    let type_id = table.intern_symbol(
                        format!("type::{}", struct_item.name.name),
                        SymbolKind::Struct,
                        Some(struct_item.name.span),
                        CompilerPhase::TypeCheck,
                    );
                    self.known_type_ids.insert(type_id);
                    self.known_types
                        .insert(struct_item.name.name.clone(), type_id);
                    let type_params = struct_item
                        .generics
                        .as_ref()
                        .map(|generics| {
                            generics
                                .params
                                .iter()
                                .filter_map(|param| {
                                    if let ast::GenericParam::Type(type_param) = param {
                                        Some(type_param.name.name.clone())
                                    } else {
                                        None
                                    }
                                })
                                .collect::<Vec<_>>()
                        })
                        .unwrap_or_default();
                    let defaults = struct_item
                        .generics
                        .as_ref()
                        .map(|generics| {
                            // Lifetime parameters occupy no type-argument
                            // slot (erased at use sites).
                            generics
                                .params
                                .iter()
                                .filter_map(|param| match param {
                                    ast::GenericParam::Type(param) => Some(param.default.clone()),
                                    ast::GenericParam::Lifetime(_) | ast::GenericParam::Const { .. } => None,
                                })
                                .collect::<Vec<_>>()
                        })
                        .unwrap_or_default();
                    self.generic_defaults
                        .insert(struct_item.name.name.clone(), defaults);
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
                            thread_safe: has(|attributes| attributes.safe),
                            packed: has(|attributes| attributes.packed),
                        },
                    );
                }
                ast::ItemKind::Enum(enum_item) => {
                    let defaults = enum_item
                        .generics
                        .as_ref()
                        .map(|generics| {
                            // Lifetime parameters occupy no type-argument
                            // slot (erased at use sites).
                            generics
                                .params
                                .iter()
                                .filter_map(|param| match param {
                                    ast::GenericParam::Type(param) => Some(param.default.clone()),
                                    ast::GenericParam::Lifetime(_) | ast::GenericParam::Const { .. } => None,
                                })
                                .collect::<Vec<_>>()
                        })
                        .unwrap_or_default();
                    self.generic_defaults
                        .insert(enum_item.name.name.clone(), defaults);
                    let type_id = table.intern_symbol(
                        format!("type::{}", enum_item.name.name),
                        SymbolKind::Enum,
                        Some(enum_item.name.span),
                        CompilerPhase::TypeCheck,
                    );
                    self.known_type_ids.insert(type_id);
                    self.known_types
                        .insert(enum_item.name.name.clone(), type_id);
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
                let params = trait_item
                    .generics
                    .iter()
                    .flat_map(|generics| &generics.params)
                    .filter_map(|param| match param {
                        ast::GenericParam::Type(param) => Some(param.name.name.clone()),
                        _ => None,
                    })
                    .collect();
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
                    if self.known_types.contains_key(&named.path[0].name) =>
                {
                    self.drop_owner_bases.insert(named.path[0].name.clone());
                }
                _ => self.error(
                    msg::drop_needs_named_type(&Type::from_ast(&impl_item.self_type).to_string()),
                    impl_item.self_type.span,
                ),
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
        let aliases = Self::type_aliases(program, &self.imported_modules);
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
            Self::resolve_type_aliases_in_generics(Some(&mut obligation.generics), &aliases);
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

    fn impl_type_parameters(impl_item: &ast::ImplItem) -> Vec<String> {
        let explicit = impl_item
            .generics
            .iter()
            .flat_map(|generics| &generics.params)
            .filter_map(|param| match param {
                ast::GenericParam::Type(param) => Some(param.name.name.clone()),
                _ => None,
            })
            .collect::<Vec<_>>();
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
        let mut errors = Vec::new();
        for attr in attributes {
            if attr.name.name == "link_name" {
                if attr.args.len() != 1 {
                    errors.push(TypeError {
                        message: msg::link_name_expects_one().to_string(),
                        span: attr.span,
                    });
                } else if let Some(arg) = attr.args.first() {
                    match arg {
                        ast::AttributeArg::Literal(ast::Literal::String(s)) => {
                            if s.is_empty() {
                                errors.push(TypeError {
                                    message: "#[link_name] requires a non-empty string".to_string(),
                                    span: attr.span,
                                });
                            }
                        }
                        _ => {
                            errors.push(TypeError {
                                message: "#[link_name] requires a string literal".to_string(),
                                span: attr.span,
                            });
                        }
                    }
                }
            } else if attr.name.name == "inline" {
                let supported = match attr.args.as_slice() {
                    [] => true,
                    [ast::AttributeArg::Identifier(id)] => id.name == "always",
                    _ => false,
                };
                if !supported {
                    errors.push(TypeError {
                        message: msg::inline_only_always().to_string(),
                        span: attr.span,
                    });
                }
            } else if attr.name.name == "target_feature" {
                if attr.args.len() != 1 {
                    errors.push(TypeError {
                        message: msg::target_feature_exactly_one().to_string(),
                        span: attr.span,
                    });
                } else if let Some(arg) = attr.args.first() {
                    match arg {
                        ast::AttributeArg::Literal(ast::Literal::String(name)) => {
                            if crate::attributes::llvm_target_feature(name).is_none() {
                                errors.push(TypeError {
                                    message: msg::unknown_target_feature(name),
                                    span: attr.span,
                                });
                            }
                        }
                        _ => {
                            errors.push(TypeError {
                                message: msg::target_feature_string_literal().to_string(),
                                span: attr.span,
                            });
                        }
                    }
                }
            } else if attr.name.name == "test" {
                if !attr.args.is_empty() {
                    errors.push(TypeError {
                        message: msg::test_takes_no_arguments().to_string(),
                        span: attr.span,
                    });
                }
            }
        }
        errors
    }

    fn type_param_names(generics: Option<&ast::Generics>) -> HashSet<String> {
        generics.iter().flat_map(|g| &g.params)
            .filter_map(|p| match p {
                ast::GenericParam::Type(p) => Some(p.name.name.clone()),
                _ => None,
            }).collect()
    }

    fn check_function(&mut self, func: &ast::FunctionItem) {
        self.current_function = Some(crate::semantic::init_plan::FunctionId::for_body(
            &func.parameters,
            func.return_type.as_ref(),
            &func.body,
        ));
        self.current_type_params = Self::type_param_names(func.generics.as_ref());
        self.set_current_bounds(&self.current_type_params.clone(), &[func.generics.as_ref()]);
        self.current_implicit_reqs = Vec::new();
        self.current_implicit_method_reqs = Vec::new();
        let return_type = func
            .return_type
            .as_ref()
            .map(Type::from_ast)
            .unwrap_or(Type::Unit);
        if let Some(ast_ty) = func.return_type.as_ref() {
            self.reject_wasm_extended_float(&return_type, ast_ty.span);
        }
        self.current_return = Some(return_type);

        self.push_scope();
        for param in &func.parameters {
            let mut param_type = Type::from_ast(&param.param_type);
            if param.is_variadic {
                param_type = Type::Slice {
                    element: Box::new(param_type),
                };
            }
            self.reject_plain_void_value_type(&param_type, param.param_type.span);
            self.reject_wasm_extended_float(&param_type, param.param_type.span);
            self.bind(&param.name.name, param_type, param.is_mutable, param.span);
        }
        self.check_block(&func.body);
        self.pop_scope();
        self.current_return = None;
        let key = Self::free_fn_key(func);
        self.store_implicit_reqs(key.clone());
        self.store_implicit_method_reqs(key);
        self.current_type_params.clear();
        self.current_bounds.clear();
    }
    fn check_impl_method(&mut self, self_ty: &Type, func: &ast::ImplFunction,
                         impl_type_params: &HashSet<String>) {
        self.current_function = Some(crate::semantic::init_plan::FunctionId::for_body(
            &func.parameters,
            func.return_type.as_ref(),
            &func.body,
        ));
        self.current_type_params = impl_type_params.clone();
        self.current_type_params.extend(Self::type_param_names(func.generics.as_ref()));
        let impl_generics = self.current_impl_generics.clone();
        self.set_current_bounds(
            &self.current_type_params.clone(),
            &[impl_generics.as_ref(), func.generics.as_ref()],
        );
        self.add_body_bounds(&func.body_bounds);
        self.current_implicit_reqs = Vec::new();
        self.current_implicit_method_reqs = Vec::new();
        let return_type = func
            .return_type
            .as_ref()
            .map(|t| self.substitute_self_type(&Type::from_ast(t), self_ty))
            .unwrap_or(Type::Unit);
        if let Some(ast_ty) = func.return_type.as_ref() {
            self.reject_wasm_extended_float(&return_type, ast_ty.span);
        }
        self.current_return = Some(return_type);

        self.push_scope();
        for param in &func.parameters {
            let mut param_type =
                self.substitute_self_type(&Type::from_ast(&param.param_type), self_ty);
            if param.is_variadic {
                param_type = Type::Slice {
                    element: Box::new(param_type),
                };
            }
            self.reject_plain_void_value_type(&param_type, param.param_type.span);
            self.reject_wasm_extended_float(&param_type, param.param_type.span);
            self.bind(&param.name.name, param_type, param.is_mutable, param.span);
        }
        self.check_block(&func.body);
        self.pop_scope();
        self.current_return = None;
        let key = Self::impl_method_key(self_ty, func);
        self.store_implicit_reqs(key.clone());
        self.store_implicit_method_reqs(key);
        self.current_type_params.clear();
        self.current_bounds.clear();
    }

    fn check_impl_cast(&mut self, self_ty: &Type, cast: &ast::ImplCast,
                       impl_type_params: &HashSet<String>) {
        self.current_function = Some(crate::semantic::init_plan::FunctionId::for_body(
            &cast.parameters,
            Some(&cast.target_type),
            &cast.body,
        ));
        self.current_type_params = impl_type_params.clone();
        let impl_generics = self.current_impl_generics.clone();
        self.set_current_bounds(impl_type_params, &[impl_generics.as_ref()]);
        let return_type = self.substitute_self_type(&Type::from_ast(&cast.target_type), self_ty);
        self.reject_wasm_extended_float(&return_type, cast.target_type.span);
        self.current_return = Some(return_type);

        self.push_scope();
        for param in &cast.parameters {
            let param_type = self.substitute_self_type(&Type::from_ast(&param.param_type), self_ty);
            self.reject_plain_void_value_type(&param_type, param.param_type.span);
            self.reject_wasm_extended_float(&param_type, param.param_type.span);
            self.bind(&param.name.name, param_type, param.is_mutable, param.span);
        }
        self.check_block(&cast.body);
        self.pop_scope();
        self.current_return = None;
        self.current_type_params.clear();
        self.current_bounds.clear();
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
        self.check_expr(expr, branches.then_some(&Type::Unit))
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

            Self::bind_let_pattern(self, let_stmt, declared);
        } else {
            let Some(init) = &let_stmt.initializer else {
                self.error(msg::inferred_let_needs_initializer(), span);
                return;
            };
            let inferred = self.check_expr(init, None);
            if !self.lambdas.frames.is_empty() && !self.type_is_copy(&inferred) {
                self.consume_capture(init);
            }
            if Self::is_void_like(&inferred) {
                self.error(msg::void_func_cannot_return_value(), init.span);
                return;
            }
            self.inferred_lets.insert(
                inferred_let_key(span),
                (inferred.clone(), let_stmt.pattern.span),
            );
            Self::bind_let_pattern(self, let_stmt, inferred);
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
                    self.error(msg::return_not_allowed_in_defer(), stmt.span);
                }
                if !self.lambdas.frames.is_empty() {
                    let expected = self.current_return.clone();
                    let found = value.as_ref().map(|value| {
                        let found = self.check_expr(value, expected.as_ref());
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
                        if Self::is_void_like(&expected) {
                            self.error(msg::void_func_cannot_return_value(), expr.span);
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
        let block = else_branch.as_ref()?;
        if block.statements.len() != 1 {
            return None;
        }
        if let ast::StatementKind::Expression(next) = &block.statements[0].kind {
            if let ast::ExpressionKind::If {
                condition,
                then_branch,
                else_branch,
            } = next.kind.as_ref()
            {
                return Some((next, condition, then_branch, else_branch));
            }
        }
        None
    }

    pub(crate) fn check_expr(&mut self, expr: &ast::Expression, expected: Option<&Type>) -> Type {
        if self.expression_depth >= MAX_TYPE_CHECK_DEPTH {
            self.error(
                format!(
                    "type-check expression nesting exceeds maximum depth ({MAX_TYPE_CHECK_DEPTH})"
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
        if ty != Type::Unknown {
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
                    if let Some(sigs) = self.functions.get(&ident.name).and_then(|syms| {
                        syms.first().and_then(|sym| self.function_symbols.get(sym))
                    }) {
                        return Type::Function {
                            params: sigs.params.clone(),
                            return_type: Box::new(sigs.return_type.clone()),
                        };
                    }
                    if let Some(sigs) = self.imported_functions.get(&ident.name)
                        && let Some(sig) = sigs.first()
                    {
                        return Type::Function {
                            params: sig.params.clone(),
                            return_type: Box::new(sig.return_type.clone()),
                        };
                    }
                    if self.known_types.contains_key(&ident.name) {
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
                // Signed literals: `-n` / `+n` are range-checked as a single
                // value (so `i8 x = -128` is legal while `u8 x = -5` errors)
                // instead of checking the positive magnitude in isolation.
                if matches!(
                    operator,
                    ast::UnaryOperator::Minus | ast::UnaryOperator::Plus
                ) && let ast::ExpressionKind::Literal(ast::Literal::Integer(n)) =
                    operand.kind.as_ref()
                {
                    let magnitude = *n as u128;
                    let negated = *operator == ast::UnaryOperator::Minus;
                    let ty =
                        self.type_integer_literal_value(magnitude, negated, expected, &expr.span);
                    set_expression_type(operand, ty.clone());
                    ty
                } else if *operator == ast::UnaryOperator::Minus
                    && let ast::ExpressionKind::Literal(ast::Literal::Char(value)) = operand.kind.as_ref()
                    && let Some(Type::Primitive(prim)) = expected
                    && Self::integer_layout(prim).is_some()
                    && *prim != ast::PrimitiveType::Char
                {
                    // `-'é'` is the negated code point.
                    let ty = Type::Primitive(prim.clone());
                    self.char_misfit(*value, true, expected, expr.span);
                    set_expression_type(operand, ty.clone());
                    ty
                } else {
                    let operand_expected =
                        expected.filter(|ty| self.is_numeric_type(ty) || is_bool(ty));
                    let operand_ty = self.check_expr(operand, operand_expected);
                    match operator {
                        ast::UnaryOperator::Plus | ast::UnaryOperator::Minus => {
                            if !self.is_numeric_type(&operand_ty) {
                                // For Minus on non-primitive types, try __neg overload
                                if *operator == ast::UnaryOperator::Minus
                                    && !self.is_primitive_type(&operand_ty)
                                {
                                    if let Some(result_ty) = self.resolve_method_overload_types(
                                        &operand_ty,
                                        "__neg",
                                        &[],
                                        None,
                                        MethodCallStyle::Instance,
                                        None,
                                        expr.span,
                                    ) {
                                        result_ty
                                    } else {
                                        self.error(
                                            format!(
                                                "unary +/- requires numeric operand, found {}",
                                                operand_ty
                                            ),
                                            expr.span,
                                        );
                                        operand_ty
                                    }
                                } else {
                                    self.error(
                                        format!(
                                            "unary +/- requires numeric operand, found {}",
                                            operand_ty
                                        ),
                                        expr.span,
                                    );
                                    operand_ty
                                }
                            } else {
                                operand_ty
                            }
                        }
                        ast::UnaryOperator::Dereference => {
                            let operand_ty_clone = operand_ty.clone();
                            match operand_ty {
                                Type::Pointer { inner, .. } | Type::Reference { inner, .. } => {
                                    *inner
                                }
                                _ => {
                                    self.error(
                                        format!(
                                            "dereference requires pointer or reference operand, found {}",
                                            operand_ty_clone
                                        ),
                                        expr.span,
                                    );
                                    operand_ty_clone
                                }
                            }
                        }
                        ast::UnaryOperator::Not => {
                            if is_bool(&operand_ty) {
                                Type::Primitive(ast::PrimitiveType::Bool)
                            } else if !self.is_primitive_type(&operand_ty) {
                                if let Some(result_ty) = self.resolve_method_overload_types(
                                    &operand_ty,
                                    "__not",
                                    &[],
                                    None,
                                    MethodCallStyle::Instance,
                                    None,
                                    expr.span,
                                ) {
                                    result_ty
                                } else {
                                    self.error(
                                        format!("logical not requires bool, found {}", operand_ty),
                                        expr.span,
                                    );
                                    Type::Primitive(ast::PrimitiveType::Bool)
                                }
                            } else {
                                self.error(
                                    format!("logical not requires bool, found {}", operand_ty),
                                    expr.span,
                                );
                                Type::Primitive(ast::PrimitiveType::Bool)
                            }
                        }
                        ast::UnaryOperator::BitwiseNot => {
                            if self.is_integer_type(&operand_ty) {
                                operand_ty
                            } else if !self.is_primitive_type(&operand_ty) {
                                if let Some(result_ty) = self.resolve_method_overload_types(
                                    &operand_ty,
                                    "__bitnot",
                                    &[],
                                    None,
                                    MethodCallStyle::Instance,
                                    None,
                                    expr.span,
                                ) {
                                    result_ty
                                } else {
                                    self.error(
                                        format!(
                                            "bitwise not requires integer, found {}",
                                            operand_ty
                                        ),
                                        expr.span,
                                    );
                                    operand_ty
                                }
                            } else {
                                self.error(
                                    format!("bitwise not requires integer, found {}", operand_ty),
                                    expr.span,
                                );
                                operand_ty
                            }
                        }
                        ast::UnaryOperator::Increment | ast::UnaryOperator::Decrement => {
                            if !self.is_incdec_type(&operand_ty) {
                                self.error(
                                    "increment/decrement requires numeric or pointer operand",
                                    expr.span,
                                );
                            }
                            operand_ty
                        }
                    }
                }
            }
            ast::ExpressionKind::Postfix { operator, operand } => {
                let operand_ty = self.check_expr(operand, None);
                match operator {
                    ast::UnaryOperator::Increment | ast::UnaryOperator::Decrement => {
                        if !self.is_incdec_type(&operand_ty) {
                            self.error(
                                format!("increment/decrement requires numeric or pointer operand, found {}", operand_ty),
                                expr.span,
                            );
                        }
                        operand_ty
                    }
                    _ => {
                        self.error(msg::invalid_postfix_operator(), expr.span);
                        Type::Unknown
                    }
                }
            }
            ast::ExpressionKind::Binary {
                left,
                operator,
                right,
            } => match operator {
                ast::BinaryOperator::Add
                | ast::BinaryOperator::Subtract
                | ast::BinaryOperator::Multiply
                | ast::BinaryOperator::Divide
                | ast::BinaryOperator::Modulo => {
                    let numeric_expected = expected.filter(|ty| self.is_numeric_type(ty)).cloned();
                    let (left_ty, right_ty) =
                        self.check_binary_operands(left, right, numeric_expected.as_ref());
                    let left_ty = self.deref_primitive_operand(left_ty);
                    let right_ty = self.deref_primitive_operand(right_ty);
                    // An operand that already failed has its own error.
                    if left_ty == Type::Unknown || right_ty == Type::Unknown {
                        return Type::Unknown;
                    }
                    // Pointer arithmetic: p + i, i + p, p - i (str is a byte
                    // pointer, so s + n / s - n work too).
                    if let Some(ptr_ty) = self.pointer_arith_result(&left_ty, &right_ty, operator) {
                        return ptr_ty;
                    }
                    if self.is_numeric_type(&left_ty)
                        && self.is_numeric_type(&right_ty)
                        && let Some(common) = self.common_numeric_type(&left_ty, &right_ty)
                    {
                        return common;
                    }
                    if self.is_numeric_type(&left_ty) && self.is_numeric_type(&right_ty) {
                        self.error(Self::mixed_operands_message(&left_ty, &right_ty), expr.span);
                        return Type::Unknown;
                    }

                    if self.defer_operator_if_generic(&left_ty, &right_ty, operator, expr.span) {
                        return left_ty;
                    }

                    if let Some(ty) =
                        self.resolve_operator_overload(&left_ty, &right_ty, operator, expr)
                    {
                        return ty;
                    }

                    self.error(
                        format!(
                            "binary operator requires numeric operands, got {} and {}",
                            left_ty, right_ty
                        ),
                        expr.span,
                    );
                    Type::Unknown
                }
                ast::BinaryOperator::Equal
                | ast::BinaryOperator::NotEqual
                | ast::BinaryOperator::Less
                | ast::BinaryOperator::Greater
                | ast::BinaryOperator::LessEqual
                | ast::BinaryOperator::GreaterEqual => {
                    let (left_ty, right_ty) = self.check_binary_operands(left, right, None);
                    if left_ty == Type::Unknown || right_ty == Type::Unknown {
                        return Type::Primitive(ast::PrimitiveType::Bool);
                    }
                    // `==` and `!=` on two references compare addresses.
                    let identity = matches!(
                        operator,
                        ast::BinaryOperator::Equal | ast::BinaryOperator::NotEqual
                    ) && matches!(left_ty, Type::Reference { .. } | Type::Pointer { .. })
                        && matches!(right_ty, Type::Reference { .. } | Type::Pointer { .. });
                    let (left_ty, right_ty) = if identity {
                        (left_ty, right_ty)
                    } else {
                        (self.deref_primitive_operand(left_ty), self.deref_primitive_operand(right_ty))
                    };
                    // char vs byte (u8/u16): both widen losslessly, so
                    // `buf[i] == 'x'` needs no cast.
                    let char_ty = Type::Primitive(ast::PrimitiveType::Char);
                    let is_byte = |ty: &Type| {
                        matches!(
                            ty,
                            Type::Primitive(ast::PrimitiveType::U8 | ast::PrimitiveType::U16)
                        )
                    };
                    if (left_ty == char_ty && (right_ty == char_ty || is_byte(&right_ty)))
                        || (right_ty == char_ty && is_byte(&left_ty))
                    {
                        return Type::Primitive(ast::PrimitiveType::Bool);
                    }
                    if self.is_numeric_type(&left_ty) && self.is_numeric_type(&right_ty) {
                        // Mixed operands need a lossless common type, as in
                        // arithmetic, so `i32 -1 < u32 1` never silently
                        // becomes an unsigned comparison (#214).
                        if self.common_numeric_type(&left_ty, &right_ty).is_none() {
                            self.error(Self::mixed_operands_message(&left_ty, &right_ty), expr.span);
                        }
                        return Type::Primitive(ast::PrimitiveType::Bool);
                    }

                    if left_ty == right_ty
                        && matches!(left_ty, Type::Pointer { .. } | Type::Reference { .. })
                    {
                        return Type::Primitive(ast::PrimitiveType::Bool);
                    }

                    // Matching generic type params: the comparison is checked
                    // at monomorphization time via the recorded implicit guard.
                    if left_ty == right_ty
                        && let Type::Named { path, generics } = &left_ty
                        && path.len() == 1
                        && generics.is_empty()
                        && !self.known_types.contains_key(&path[0])
                    {
                        self.defer_operator_if_generic(&left_ty, &right_ty, operator, expr.span);
                        return Type::Primitive(ast::PrimitiveType::Bool);
                    }

                    if let Some(ty) =
                        self.resolve_operator_overload(&left_ty, &right_ty, operator, expr)
                    {
                        let bool_ty = Type::Primitive(ast::PrimitiveType::Bool);
                        if !self.is_implicitly_castable(&ty, &bool_ty) {
                            self.error(
                                format!("comparison operator must return bool, found {}", ty),
                                expr.span,
                            );
                        }
                        return bool_ty;
                    }

                    if left_ty != right_ty {
                        if self.defer_operator_if_generic(&left_ty, &right_ty, operator, expr.span)
                        {
                            return Type::Primitive(ast::PrimitiveType::Bool);
                        }
                        self.error(
                            format!(
                                "comparison operands must match, got {} and {}",
                                left_ty, right_ty
                            ),
                            expr.span,
                        );
                    }
                    Type::Primitive(ast::PrimitiveType::Bool)
                }
                ast::BinaryOperator::LogicalAnd | ast::BinaryOperator::LogicalOr => {
                    let left_ty = self.check_expr(left, None);
                    let right_ty = self.check_expr(right, None);
                    let bool_ty = Type::Primitive(ast::PrimitiveType::Bool);
                    if !is_bool(&left_ty) && !self.is_implicitly_castable(&left_ty, &bool_ty) {
                        self.error(
                            format!("logical operator requires bool operands, found {}", left_ty),
                            expr.span,
                        );
                    }
                    if !is_bool(&right_ty) && !self.is_implicitly_castable(&right_ty, &bool_ty) {
                        self.error(
                            format!(
                                "logical operator requires bool operands, found {}",
                                right_ty
                            ),
                            expr.span,
                        );
                    }
                    Type::Primitive(ast::PrimitiveType::Bool)
                }
                ast::BinaryOperator::BitwiseAnd
                | ast::BinaryOperator::BitwiseOr
                | ast::BinaryOperator::BitwiseXor
                | ast::BinaryOperator::LeftShift
                | ast::BinaryOperator::RightShift => {
                    let numeric_expected = expected.filter(|ty| self.is_numeric_type(ty)).cloned();
                    let (left_ty, right_ty) =
                        self.check_binary_operands(left, right, numeric_expected.as_ref());
                    let left_ty = self.deref_primitive_operand(left_ty);
                    let right_ty = self.deref_primitive_operand(right_ty);
                    if left_ty == Type::Unknown || right_ty == Type::Unknown {
                        return Type::Unknown;
                    }
                    if self.is_integer_type(&left_ty) && self.is_integer_type(&right_ty) {
                        if matches!(
                            operator,
                            ast::BinaryOperator::LeftShift | ast::BinaryOperator::RightShift
                        ) {
                            return left_ty;
                        }
                        if let Some(common) = self.common_numeric_type(&left_ty, &right_ty) {
                            return common;
                        }
                        self.error(Self::mixed_operands_message(&left_ty, &right_ty), expr.span);
                        return Type::Unknown;
                    }

                    if self.defer_operator_if_generic(&left_ty, &right_ty, operator, expr.span) {
                        return left_ty;
                    }

                    // Try operator overload for non-primitive types
                    if !self.is_primitive_type(&left_ty)
                        && let Some(result_ty) =
                            self.resolve_operator_overload(&left_ty, &right_ty, operator, expr)
                    {
                        return result_ty;
                    }

                    if self.is_primitive_type(&left_ty) || self.is_primitive_type(&right_ty) {
                        self.error(
                            msg::bitwise_operator_requires_integers(&left_ty, &right_ty),
                            expr.span,
                        );
                    }

                    Type::Unknown
                }
                ast::BinaryOperator::Assign => {
                    let left_ty = self.check_expr(left, None);
                    // The target's type flows into the value, as in a `let`
                    // with an annotation: `items[0] = { .id = 1 }` (#179).
                    let target = (left_ty != Type::Unknown).then_some(&left_ty);
                    let right_ty = self.check_expr(right, target);
                    if !self.lambdas.frames.is_empty() && !self.type_is_copy(&right_ty) {
                        self.consume_capture(right);
                    }
                    if is_mutex_type(&left_ty) && !is_mutex_type(&right_ty) && right_ty != Type::Unknown {
                        // Assigning a plain value to a `shared T` meant its value.
                        let name = match left.kind.as_ref() {
                            ast::ExpressionKind::Identifier(identifier) => identifier.name.clone(),
                            _ => "this value".to_string(),
                        };
                        self.error(msg::shared_value_outside_lock(&name), expr.span);
                    } else if left_ty != right_ty && !self.is_implicitly_castable(&right_ty, &left_ty) {
                        self.error(
                            msg::assignment_type_mismatch(&left_ty, &right_ty)
                                + &self.lossy_conversion_note(&right_ty, &left_ty),
                            expr.span,
                        );
                    }
                    // Check mutability of assignment target
                    if let ast::ExpressionKind::Identifier(ident) = left.kind.as_ref()
                        && let Some((_, is_mut)) = self.lookup(&ident.name)
                        && !is_mut
                    {
                        self.error(msg::cannot_assign_const(&ident.name), ident.span);
                    }
                    if let ast::ExpressionKind::FieldAccess { object, .. } = left.kind.as_ref()
                        && let ast::ExpressionKind::Identifier(ident) = object.kind.as_ref()
                        && let Some((_, is_mut)) = self.lookup(&ident.name)
                        && !is_mut
                    {
                        self.error(msg::cannot_assign_const_field(&ident.name), ident.span);
                    }
                    left_ty
                }
                ast::BinaryOperator::AddAssign
                | ast::BinaryOperator::SubtractAssign
                | ast::BinaryOperator::MultiplyAssign
                | ast::BinaryOperator::DivideAssign
                | ast::BinaryOperator::ModuloAssign
                | ast::BinaryOperator::BitwiseAndAssign
                | ast::BinaryOperator::BitwiseOrAssign
                | ast::BinaryOperator::BitwiseXorAssign
                | ast::BinaryOperator::LeftShiftAssign
                | ast::BinaryOperator::RightShiftAssign => {
                    let left_ty = self.check_expr(left, None);
                    let operand = self.deref_primitive_operand(left_ty.clone());
                    let target = self.numeric_type(&operand).is_some().then_some(&operand);
                    let right_ty = self.check_expr(right, target);
                    // Check mutability of assignment target
                    if let ast::ExpressionKind::Identifier(ident) = left.kind.as_ref()
                        && let Some((_, is_mut)) = self.lookup(&ident.name)
                        && !is_mut
                    {
                        self.error(msg::cannot_assign_const(&ident.name), ident.span);
                    }
                    if let ast::ExpressionKind::FieldAccess { object, .. } = left.kind.as_ref()
                        && let ast::ExpressionKind::Identifier(ident) = object.kind.as_ref()
                        && let Some((_, is_mut)) = self.lookup(&ident.name)
                        && !is_mut
                    {
                        self.error(msg::cannot_assign_const_field(&ident.name), ident.span);
                    }

                    if self.is_primitive_type(&left_ty) {
                        if left_ty != right_ty && !self.is_implicitly_castable(&right_ty, &left_ty)
                        {
                            self.error(
                                msg::assignment_type_mismatch(&left_ty, &right_ty)
                                + &self.lossy_conversion_note(&right_ty, &left_ty),
                                expr.span,
                            );
                        }
                        // For bitwise compound assignments on primitive types, enforce integer operands
                        if matches!(
                            operator,
                            ast::BinaryOperator::BitwiseAndAssign
                                | ast::BinaryOperator::BitwiseOrAssign
                                | ast::BinaryOperator::BitwiseXorAssign
                                | ast::BinaryOperator::LeftShiftAssign
                                | ast::BinaryOperator::RightShiftAssign
                        ) && (!self.is_integer_type(&left_ty)
                            || !self.is_integer_type(&right_ty))
                        {
                            self.error(
                                msg::bitwise_assignment_requires_integers(&left_ty, &right_ty),
                                expr.span,
                            );
                        }
                    } else {
                        let bin_op = match operator {
                            ast::BinaryOperator::AddAssign => ast::BinaryOperator::Add,
                            ast::BinaryOperator::SubtractAssign => ast::BinaryOperator::Subtract,
                            ast::BinaryOperator::MultiplyAssign => ast::BinaryOperator::Multiply,
                            ast::BinaryOperator::DivideAssign => ast::BinaryOperator::Divide,
                            ast::BinaryOperator::ModuloAssign => ast::BinaryOperator::Modulo,
                            ast::BinaryOperator::BitwiseAndAssign => {
                                ast::BinaryOperator::BitwiseAnd
                            }
                            ast::BinaryOperator::BitwiseOrAssign => ast::BinaryOperator::BitwiseOr,
                            ast::BinaryOperator::BitwiseXorAssign => {
                                ast::BinaryOperator::BitwiseXor
                            }
                            ast::BinaryOperator::LeftShiftAssign => ast::BinaryOperator::LeftShift,
                            ast::BinaryOperator::RightShiftAssign => {
                                ast::BinaryOperator::RightShift
                            }
                            _ => unreachable!(),
                        };
                        // `p += n` steps a raw pointer, as `p + n` does.
                        let stepped = matches!(left_ty, Type::Pointer { .. })
                            .then(|| self.pointer_arith_result(&left_ty, &right_ty, &bin_op))
                            .flatten();
                        if let Some(res_ty) = stepped.or_else(|| {
                            self.resolve_operator_overload(&left_ty, &right_ty, &bin_op, expr)
                        }) {
                            if res_ty != left_ty && !self.is_implicitly_castable(&res_ty, &left_ty)
                            {
                                self.error(
                                    msg::assignment_type_mismatch(&left_ty, &res_ty),
                                    expr.span,
                                );
                            }
                        }
                    }

                    left_ty
                }
                ast::BinaryOperator::Range => {
                    let (left_ty, right_ty) = self.check_range_bounds(left, right);
                    if !self.is_integer_type(&left_ty) || !self.is_integer_type(&right_ty) {
                        self.error(
                            format!(
                                "range bounds must be integers, got {} and {}",
                                left_ty, right_ty
                            ),
                            expr.span,
                        );
                    } else if left_ty != right_ty {
                        self.error(
                            format!(
                                "range bounds must be the same type, got {} and {}",
                                left_ty, right_ty
                            ),
                            expr.span,
                        );
                    }
                    left_ty
                }
            },
            ast::ExpressionKind::Ternary {
                condition,
                then_expr,
                else_expr,
            } => {
                let cond_ty = self.check_expr(condition, None);
                if !is_bool(&cond_ty) {
                    self.error(
                        format!("ternary condition must be bool, found {}", cond_ty),
                        condition.span,
                    );
                }
                // A literal branch takes the other branch's type (#214).
                let (then_ty, else_ty) = if expected.is_none()
                    && Self::is_context_typed_literal(else_expr)
                    && !Self::is_context_typed_literal(then_expr)
                {
                    let then_ty = self.check_expr(then_expr, None);
                    let hint = self.numeric_type(&then_ty).is_some().then(|| then_ty.clone());
                    (then_ty, self.check_expr(else_expr, hint.as_ref()))
                } else if expected.is_none()
                    && Self::is_context_typed_literal(then_expr)
                    && !Self::is_context_typed_literal(else_expr)
                {
                    let else_ty = self.check_expr(else_expr, None);
                    let hint = self.numeric_type(&else_ty).is_some().then(|| else_ty.clone());
                    (self.check_expr(then_expr, hint.as_ref()), else_ty)
                } else {
                    // `flag ? <past i64> : 1`: both branches take the wide type.
                    let wide = (expected.is_none() && Self::is_integer_literal_tree(expr))
                        .then_some(Type::Primitive(ast::PrimitiveType::I128));
                    let mut check = |branch| {
                        let hint = wide.as_ref().filter(|_| Self::natural_literal_type(branch).is_some());
                        self.check_expr(branch, expected.or(hint))
                    };
                    (check(then_expr), check(else_expr))
                };
                if then_ty == else_ty {
                    then_ty
                } else if let Some(exp) = expected {
                    if self.is_assignable(exp, &then_ty) && self.is_assignable(exp, &else_ty) {
                        exp.clone()
                    } else {
                        self.error(
                            format!(
                                "ternary branches must have the same type, found {} and {}",
                                then_ty, else_ty
                            ),
                            expr.span,
                        );
                        then_ty
                    }
                } else {
                    self.error(
                        format!(
                            "ternary branches must have the same type, found {} and {}",
                            then_ty, else_ty
                        ),
                        expr.span,
                    );
                    then_ty
                }
            }
            ast::ExpressionKind::UnwrapOr { value, fallback } => {
                let val_ty = self.check_expr(value, None);
                let target_ty = match &val_ty {
                    Type::Optional { inner } => Some((**inner).clone()),
                    Type::Named { path, generics } => {
                        let name = path.last().map(|s| s.as_str());
                        if name == Some("Optional")
                            || name == Some("Result")
                            || name == Some("SysResult")
                        {
                            generics.first().cloned()
                        } else {
                            None
                        }
                    }
                    Type::Pointer {
                        is_mutable,
                        is_volatile,
                        inner,
                    } => Some(Type::Pointer {
                        is_mutable: *is_mutable,
                        is_volatile: *is_volatile,
                        inner: inner.clone(),
                    }),
                    _ => None,
                };

                if let Some(target) = target_ty {
                    let fallback_ty = self.check_expr(fallback, Some(&target));
                    if self.is_assignable(&target, &fallback_ty) {
                        target
                    } else {
                        self.error(
                            format!(
                                "unwrap-or fallback type mismatch: expected {}, found {}",
                                target, fallback_ty
                            ),
                            fallback.span,
                        );
                        target
                    }
                } else if val_ty != Type::Unknown {
                    self.error(
                        format!(
                            "unwrap-or operator '?' requires Optional, Result, or pointer on left-hand side, found {}",
                            val_ty
                        ),
                        value.span,
                    );
                    Type::Unknown
                } else {
                    Type::Unknown
                }
            }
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
                    let cond_ty = self.check_expr(cond, None);
                    if !is_bool(&cond_ty) {
                        self.error(
                            format!("if condition must be bool, found {}", cond_ty),
                            cond.span,
                        );
                    }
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
                let cond_ty = self.check_expr(condition, None);
                if !is_bool(&cond_ty) {
                    self.error(
                        format!("while condition must be bool, found {}", cond_ty),
                        condition.span,
                    );
                }
                self.check_loop_body(body);
                Type::Unit
            }
            ast::ExpressionKind::For {
                init,
                condition,
                increment,
                body,
            } => {
                self.push_scope();
                self.check_let(init, init.pattern.span);
                let cond_ty = self.check_expr(condition, None);
                if !is_bool(&cond_ty) {
                    self.error(
                        format!("for condition must be bool, found {}", cond_ty),
                        condition.span,
                    );
                }
                self.check_expr(increment, None);
                self.check_loop_body(body);
                self.pop_scope();
                Type::Unit
            }
            ast::ExpressionKind::Block(block) => self.check_block_value(block, expected),
            ast::ExpressionKind::Array(elements) => {
                if let Some(Type::Slice { element }) = expected {
                    for element_expr in elements {
                        let item_ty = self.check_expr(element_expr, Some(element));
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
                let from = self.check_expr(expression, None);
                let to = Type::from_ast(target_type);
                self.reject_wasm_extended_float(&to, target_type.span);
                if !self.is_castable(&from, &to) {
                    self.error(msg::invalid_cast(&from, &to), expr.span);
                }
                to
            }
            ast::ExpressionKind::Reference {
                expression,
                is_mutable: _is_mutable,
            } => {
                let inner = self.check_expr(expression, None);
                if self.is_unaligned_sequence(expression, &inner) {
                    self.error(msg::packed_field_view(&inner), expr.span);
                }
                // Reject address-of on volatile variables (local or global):
                // the pointee could be observed changing underneath, so a plain
                // pointer view would bypass the volatile access guarantees.
                // Field chains and array element accesses are walked to the
                // root, so `&volatile_arr[0]` is rejected too.
                let mut root = expression;
                while let ast::ExpressionKind::FieldAccess { object, .. } = root.kind.as_ref() {
                    root = object;
                }
                while let ast::ExpressionKind::Index { object, .. } = root.kind.as_ref() {
                    root = object;
                }
                if let ast::ExpressionKind::Identifier(ident) = root.kind.as_ref() {
                    let is_local = self
                        .scopes
                        .iter()
                        .rev()
                        .any(|scope| scope.contains_key(ident.name.as_str()));
                    let volatile = if is_local {
                        self.is_volatile_local(&ident.name)
                    } else {
                        self.volatile_globals.contains(&ident.name)
                    };
                    if volatile {
                        self.error(
                            format!(
                                "cannot take the address of volatile variable '{}'",
                                ident.name
                            ),
                            expr.span,
                        );
                    }
                }
                // Constness of &expr depends on the source variable:
                // if the source is const, the pointer is immutable regardless of syntax.
                let source_is_mutable =
                    if let ast::ExpressionKind::Identifier(ident) = expression.kind.as_ref() {
                        self.lookup(&ident.name)
                            .map(|(_, mutability)| mutability)
                            .unwrap_or(true) // unknown/global → assume mutable
                    } else {
                        true // non-identifier expression → assume mutable
                    };
                // `&r` of a reference reborrows it.
                if matches!(inner, Type::Reference { .. }) {
                    return inner;
                }
                Type::Pointer {
                    is_mutable: source_is_mutable,
                    is_volatile: false,
                    inner: Box::new(inner),
                }
            }
            ast::ExpressionKind::Move(inner) => {
                let ty = self.check_expr(inner, None);
                if let ast::ExpressionKind::Identifier(ident) = inner.kind.as_ref() {
                    self.mark_moved(&ident.name);
                    if self.is_static_var(&ident.name) {
                        self.error(
                            format!("cannot move out of static variable '{}'", ident.name),
                            expr.span,
                        );
                    }
                } else if matches!(
                    inner.kind.as_ref(),
                    ast::ExpressionKind::FieldAccess { .. }
                        | ast::ExpressionKind::Index { .. }
                        | ast::ExpressionKind::Unary {
                            operator: ast::UnaryOperator::Dereference,
                            ..
                        }
                ) {
                    // Any addressable place may transfer ownership.
                } else {
                    self.error(msg::move_operand_place(), inner.span);
                }
                ty
            }
            ast::ExpressionKind::Comptime(inner) => self.check_expr(inner, None),
            ast::ExpressionKind::Launch(inner) => {
                // WebAssembly (WASI preview1) is single-threaded: reject
                // `launch` at typecheck time so `agc check` catches it and
                // users get a target-specific message before codegen.
                if crate::codegen::abi::target_is_wasm(Some(&self.target_triple.clone())) {
                    self.error(
                        "`launch` is not supported on WebAssembly targets: WASI preview1 is single-threaded".to_string(),
                        inner.span,
                    );
                }
                // `launch f(args...)`: the callee must be a directly-named
                // function (no indirect/fn-pointer launch in v1). The wrapped
                // call is validated through the normal overload path, which
                // resolves overloads, checks argument types, and records
                // monomorph requests. The result is a Task<ret>.
                //
                // The structural Send gate runs on every argument: launch
                // MOVES its args into the child thread, so shared-ownership
                // (Rc), GC-handle, and raw-pointer types are rejected here.
                // A reference passed to a reference parameter is a borrow
                // (a scoped launch); its pointee must be Send.
                let ast::ExpressionKind::Call {
                    function,
                    arguments,
                } = inner.kind.as_ref()
                else {
                    self.error(
                        "launch operand must be a call to a named function ".to_string()
                            + "(function pointers are not supported in v1)",
                        inner.span,
                    );
                    return Type::Unknown;
                };
                let named = match function.kind.as_ref() {
                    ast::ExpressionKind::Identifier(ident) => Some((ident, Vec::new())),
                    // `launch worker<i64>(...)`
                    ast::ExpressionKind::TypeName(ty) => match ty.kind.as_ref() {
                        ast::TypeKind::Named(named) if named.path.len() == 1 => Some((
                            &named.path[0],
                            named.generics.iter().flatten().map(Type::from_ast).collect(),
                        )),
                        _ => None,
                    },
                    _ => None,
                };
                let Some((ident, explicit_types)) = named else {
                    self.error(
                        "launch operand must be a call to a named function ".to_string()
                            + "(function pointers are not supported in v1)",
                        inner.span,
                    );
                    return Type::Unknown;
                };
                let (call_ty, arg_types) = self.resolve_overload_with_explicit(
                    function,
                    ident,
                    &explicit_types,
                    arguments,
                    inner.span,
                );
                let borrowed_parameters = self
                    .resolved_callables
                    .get(&(
                        inner.span.file,
                        inner.span.start,
                        inner.span.end,
                        inner.span.expansion,
                    ))
                    .map(|callable| callable.reference_parameters.clone())
                    .unwrap_or_default();
                for (index, (arg, arg_ty)) in arguments.iter().zip(arg_types.iter()).enumerate() {
                    // A borrowed argument shares its referent with the child,
                    // so the gate applies to the pointee.
                    // `&x` types as a pointer until the call coerces it; a raw
                    // pointer variable is not a tracked borrow and stays gated.
                    let borrows = borrowed_parameters.contains(&index);
                    let crossing_ty = match arg_ty {
                        Type::Reference { inner, .. } if borrows => inner.as_ref(),
                        Type::Pointer { inner, .. }
                            if borrows
                                && matches!(
                                    arg.kind.as_ref(),
                                    ast::ExpressionKind::Reference { .. }
                                ) =>
                        {
                            // `&r` of a reference `r` passes `r` itself, as
                            // overload resolution adapts it.
                            match inner.as_ref() {
                                Type::Reference { inner, .. } => inner.as_ref(),
                                inner => inner,
                            }
                        }
                        other => other,
                    };
                    if let Err(reason) = self.check_send(crossing_ty) {
                        let passed = if borrows {
                            format!("&{crossing_ty}")
                        } else {
                            arg_ty.to_string()
                        };
                        self.error(
                            format!("launch argument of type {passed} is not Send: {reason}"),
                            arg.span,
                        );
                    }
                }
                // The launched call is checked by overload resolution, not
                // check_expr, so record its type here.
                set_expression_type(inner, call_ty.clone());
                if call_ty == Type::Unknown {
                    return Type::Unknown;
                }
                Type::Task(Box::new(call_ty))
            }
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
            ast::ExpressionKind::Call {
                function,
                arguments,
            } => {
                let checked_callee = if matches!(
                    function.kind.as_ref(),
                    ast::ExpressionKind::Identifier(_)
                ) {
                    None
                } else {
                    Some(self.check_expr(function, None))
                };
                if let Some(result) = self.check_lambda_call(
                    function, arguments, expr.span, checked_callee.as_ref(),
                ) {
                    return result;
                }
                if let ast::ExpressionKind::Identifier(ident) = function.kind.as_ref() {
                    // Bare enum constructor with expected-type inference:
                    // `Optional<i32> x = Some(42);` / `Result<i32,str> r = Ok(7);`.
                    if !self.functions.contains_key(&ident.name) {
                        let arg_refs: Vec<&ast::Expression> = arguments.iter().collect();
                        if let Some(bare) = self.check_bare_enum_constructor(
                            &ident.name,
                            &arg_refs,
                            expected,
                            &expr.span,
                        ) {
                            return bare;
                        }
                    }
                    // Atomic intrinsics (`__atomic_*`) are recognized by name and
                    // type-checked by a dedicated hook; they never live in the
                    // symbol table.
                    if let Some(result) =
                        self.try_resolve_atomic_intrinsic(function, &ident.name, arguments, expr.span)
                    {
                        return result;
                    }
                    // A local or parameter shadows a global function of the
                    // same name for its whole scope.
                    if self.functions.contains_key(&ident.name)
                        && !self.is_local_binding(&ident.name)
                    {
                        self.resolve_overload(function, ident, arguments, expr.span)
                    } else {
                        // Type-check the function expression — may be a fn pointer variable
                        let fn_ty = self.check_expr(function, None);
                        // A callable-bound parameter is called through its
                        // bound (`f(x)` with `F{U(T)}`, #217).
                        let fn_ty = self.callable_bound_of(&fn_ty).unwrap_or(fn_ty);
                        if let Type::Function {
                            params,
                            return_type,
                        } = &fn_ty
                        {
                            let arg_types: Vec<Type> = arguments
                                .iter()
                                .enumerate()
                                .map(|(index, arg)| {
                                    if matches!(arg.kind.as_ref(), ast::ExpressionKind::Lambda { .. }) {
                                        self.check_expr(arg, params.get(index))
                                    } else {
                                        self.check_expr_with_literal_naturals(arg)
                                    }
                                })
                                .collect();
                            if arguments.len() != params.len() {
                                self.error(
                                    format!(
                                        "function '{}' expected {} arguments, got {}",
                                        ident.name,
                                        params.len(),
                                        arguments.len()
                                    ),
                                    expr.span,
                                );
                            }
                            record_contextual_literal_types(arguments, params, None);
                            for (i, (param_ty, arg_ty)) in
                                params.iter().zip(arg_types.iter()).enumerate()
                            {
                                self.capture_argument(&arguments[i], param_ty);
                                // A literal argument fills the parameter when
                                // its value fits, as in a named call (#214).
                                if !self.is_assignable(param_ty, arg_ty)
                                    && !self.is_argument_castable(Some(&arguments[i]), arg_ty, param_ty)
                                {
                                    let hint = self.argument_rejection_hint(
                                        std::slice::from_ref(&arguments[i]),
                                        std::slice::from_ref(arg_ty),
                                        std::slice::from_ref(param_ty),
                                        i,
                                    );
                                    self.error(
                                        format!(
                                            "mismatched argument type for parameter {}: expected {}, got {}{}",
                                            i + 1, param_ty, arg_ty, hint
                                        ),
                                        arguments[i].span,
                                    );
                                }
                            }
                            *return_type.clone()
                        } else if self.is_bare_type_param(&fn_ty) {
                            // What `F` is, and so whether it can be called, is
                            // known per instantiation.
                            for argument in arguments {
                                self.check_expr(argument, None);
                            }
                            Type::Unknown
                        } else {
                            self.error(msg::not_callable(&ident.name), expr.span);
                            Type::Unknown
                        }
                    }
                } else if let ast::ExpressionKind::TypeName(ty) = function.kind.as_ref() {
                    if let ast::TypeKind::Named(named) = ty.kind.as_ref() {
                        if named.path.len() == 1 {
                            let ident = &named.path[0];
                            if self.functions.contains_key(&ident.name) {
                                let explicit_types: Vec<Type> = named
                                    .generics
                                    .as_ref()
                                    .map(|gs| gs.iter().map(Type::from_ast).collect())
                                    .unwrap_or_default();
                                self.resolve_overload_with_explicit(
                                    function,
                                    ident,
                                    &explicit_types,
                                    arguments,
                                    expr.span,
                                )
                                .0
                            } else {
                                for arg in arguments {
                                    self.check_expr(arg, None);
                                }
                                self.error(msg::type_not_callable(&named.path[0].name), expr.span);
                                Type::Unknown
                            }
                        } else {
                            for arg in arguments {
                                self.check_expr(arg, None);
                            }
                            self.error(
                                "cannot call a namespaced type path; calls must use a single function name".to_string(),
                                expr.span,
                            );
                            Type::Unknown
                        }
                    } else {
                        for arg in arguments {
                            self.check_expr(arg, None);
                        }
                        self.error(msg::type_expression_not_callable(), expr.span);
                        Type::Unknown
                    }
                } else {
                    // Type-check the function expression and try indirect call
                    let fn_ty = checked_callee.unwrap_or_else(|| self.check_expr(function, None));
                    // A callable-bound parameter is called through its bound
                    // (`(self.f)(x)` with `F{U(T)}`, #217).
                    let fn_ty = self.callable_bound_of(&fn_ty).unwrap_or(fn_ty);
                    if let Type::Function {
                        params,
                        return_type,
                    } = &fn_ty
                    {
                        let arg_types: Vec<Type> = arguments
                            .iter()
                            .enumerate()
                            .map(|(index, arg)| {
                                if matches!(arg.kind.as_ref(), ast::ExpressionKind::Lambda { .. }) {
                                    self.check_expr(arg, params.get(index))
                                } else {
                                    self.check_expr_with_literal_naturals(arg)
                                }
                            })
                            .collect();
                        for (i, (param_ty, arg_ty)) in params.iter().zip(&arg_types).enumerate() {
                            self.capture_argument(&arguments[i], param_ty);
                            let literal_ok = Self::literal_integer_value(&arguments[i])
                                .is_some_and(|value| {
                                    matches!(param_ty, Type::Primitive(prim)
                                        if Self::integer_value_fits(value, prim))
                                });
                            if !literal_ok
                                && !self.is_assignable(param_ty, arg_ty)
                                && !self.is_implicitly_castable(arg_ty, param_ty)
                            {
                                self.error(
                                    format!(
                                        "mismatched argument type for parameter {}: expected {}, got {}",
                                        i + 1, param_ty, arg_ty
                                    ),
                                    arguments[i].span,
                                );
                            }
                        }
                        if arguments.len() != params.len() {
                            self.error(
                                format!(
                                    "expected {} arguments, got {}",
                                    params.len(),
                                    arguments.len()
                                ),
                                expr.span,
                            );
                        }
                        *return_type.clone()
                    } else {
                        for arg in arguments {
                            self.check_expr(arg, None);
                        }
                        self.error(msg::expr_not_callable(&fn_ty), expr.span);
                        Type::Unknown
                    }
                }
            }
            ast::ExpressionKind::MethodCall {
                receiver,
                method,
                arguments,
            } => {
                let style = self.method_call_style(receiver);
                // What this call's result must become: its own expected type,
                // or the one the calls chained after it pass back (#210).
                let chain = match self.chain_expectation.take() {
                    Some(pending) if pending.target == expr.span => Some(pending),
                    _ => expected
                        .filter(|ty| !ty.contains_unknown())
                        .map(|ty| ChainExpectation {
                            target: expr.span,
                            calls: Vec::new(),
                            expected: ty.clone(),
                        }),
                };
                let receiver_ty = if let ast::ExpressionKind::Identifier(ident) = receiver.kind.as_ref()
                    && style == MethodCallStyle::Static
                    && self.current_type_params.contains(&ident.name)
                {
                    Type::Named { path: vec![ident.name.clone()], generics: Vec::new() }
                } else {
                    if let Some(chain) = &chain
                        && matches!(receiver.kind.as_ref(), ast::ExpressionKind::MethodCall { .. })
                    {
                        let mut calls = vec![(method.name.clone(), arguments.len(), style)];
                        calls.extend(chain.calls.iter().cloned());
                        self.chain_expectation = Some(ChainExpectation {
                            target: receiver.span,
                            calls,
                            expected: chain.expected.clone(),
                        });
                    }
                    let ty = self.check_expr(receiver, None);
                    self.chain_expectation = None;
                    ty
                };
                // `Task<T>` is builtin; `started()` is its only method.
                if let Type::Task(_) = &receiver_ty {
                    if method.name == "started" && arguments.is_empty() {
                        return Type::Primitive(ast::PrimitiveType::Bool);
                    }
                    self.error(msg::unknown_task_method(&method.name), method.span);
                    return Type::Unknown;
                }
                // Check if this is an enum variant construction first
                // A type parameter named like an enum is not that enum.
                if let Type::Named { path: ty_path, .. } = &receiver_ty
                    && ty_path.len() == 1
                    && !self.is_current_type_param(&receiver_ty)
                {
                    let enum_name = &ty_path[0];
                    if let Some(enum_def) = self.enum_defs.get(enum_name)
                        && let Some(variant_info) = enum_def.variants.get(&method.name)
                    {
                        let expected_count = variant_info.payload.len();
                        let enum_type_params = enum_def.type_params.clone();
                        let mut receiver_mapping = HashMap::default();
                        if let Type::Named { generics, .. } = &receiver_ty {
                            for (param, concrete) in enum_type_params.iter().zip(generics.iter()) {
                                receiver_mapping.insert(param.clone(), concrete.clone());
                            }
                        }
                        let payload_types: Vec<ast::Type> = variant_info.payload.clone();
                        let expected_types: Vec<Type> = payload_types
                            .iter()
                            .map(|t| Type::from_ast(t).substitute(&receiver_mapping))
                            .collect();
                        if arguments.len() != expected_count {
                            self.error(
                                msg::variant_arg_count_mismatch(
                                    &method.name,
                                    expected_count,
                                    arguments.len(),
                                ),
                                expr.span,
                            );
                        } else {
                            // Collect argument types upfront (releasing the
                            // immutable borrow of enum_defs).
                            let mut arg_types: Vec<Type> = Vec::with_capacity(arguments.len());
                            for (i, arg) in arguments.iter().enumerate() {
                                arg_types.push(self.check_expr(arg, expected_types.get(i)));
                                // Move-in enforcement: an owned payload (Drop
                                // type, or a type param that may instantiate
                                // to one) passed as a named lvalue must be
                                // `move`d — otherwise the source keeps its
                                // drop flag and the enum's copy shares the
                                // same buffers (silent double owner).
                                // A lock block's value is `(*__lock_N__name)`.
                                let is_named_lvalue = match arg.kind.as_ref() {
                                    ast::ExpressionKind::Identifier(_)
                                    | ast::ExpressionKind::FieldAccess { .. } => true,
                                    ast::ExpressionKind::Unary {
                                        operator: ast::UnaryOperator::Dereference,
                                        operand,
                                    } => matches!(operand.kind.as_ref(),
                                        ast::ExpressionKind::Identifier(pointer)
                                            if crate::sync_sugar::locked_name(&pointer.name).is_some()),
                                    _ => false,
                                };
                                // Check the CONCRETE argument type (resolved
                                // through the expected payload type): in a
                                // concrete enum impl the arg is i64 even
                                // though the enum def still shows T.
                                if is_named_lvalue
                                    && !matches!(arg.kind.as_ref(), ast::ExpressionKind::Move(_))
                                    && self.type_has_drop_impl(&arg_types[i].to_ast())
                                {
                                    let locked = match arg.kind.as_ref() {
                                        ast::ExpressionKind::Unary { operand, .. } => {
                                            match operand.kind.as_ref() {
                                                ast::ExpressionKind::Identifier(pointer) => {
                                                    crate::sync_sugar::locked_name(&pointer.name)
                                                }
                                                _ => None,
                                            }
                                        }
                                        _ => None,
                                    };
                                    let message = match locked {
                                        Some(name) => msg::move_out_of_lock(name),
                                        None => msg::payload_must_be_moved(&arg_types[i]),
                                    };
                                    self.error(message, arg.span);
                                }
                            }
                            if !receiver_mapping.is_empty() {
                                return receiver_ty.clone();
                            }
                            // For a generic enum (`Optional.Some(x)`), infer the
                            // type args from the argument types so the result is
                            // `Optional<i32>` rather than bare `Optional`.
                            if !enum_type_params.is_empty() {
                                let mut mapping = HashMap::default();
                                let mut inferred = true;
                                for (i, arg_ty) in arg_types.iter().enumerate() {
                                    if let Some(pt) = expected_types.get(i)
                                        && !self.infer_type_params(
                                            pt,
                                            arg_ty,
                                            &enum_type_params,
                                            &mut mapping,
                                        )
                                    {
                                        inferred = false;
                                        break;
                                    }
                                }
                                // For unmapped or partially mapped type parameters
                                // (e.g. `Optional.None` or `Result.Ok(x)` missing E),
                                // take the generic args from the expected type when it is
                                // the same enum with concrete args.
                                if let Some(Type::Named {
                                    path: exp_path,
                                    generics: exp_generics,
                                }) = expected
                                    && exp_path == ty_path
                                    && exp_generics.len() == enum_type_params.len()
                                {
                                    for (param, exp_arg) in
                                        enum_type_params.iter().zip(exp_generics.iter())
                                    {
                                        mapping
                                            .entry(param.clone())
                                            .or_insert_with(|| exp_arg.clone());
                                    }
                                }
                                if inferred {
                                    let complete = enum_type_params
                                        .iter()
                                        .all(|param| mapping.contains_key(param));
                                    let generics = enum_type_params
                                        .iter()
                                        .map(|param| {
                                            mapping.get(param).cloned().unwrap_or_else(|| {
                                                Type::Named {
                                                    path: vec![param.clone()],
                                                    generics: Vec::new(),
                                                }
                                            })
                                        })
                                        .collect::<Vec<_>>();
                                    // Written out for code generation, which
                                    // lays the payload out by these types.
                                    if complete {
                                        self.bare_constructors.insert(
                                            (expr.span.file, expr.span.start, expr.span.end),
                                            BareConstructorRewrite {
                                                enum_name: enum_name.clone(),
                                                variant: method.name.clone(),
                                                generics: generics.iter().map(Type::to_ast).collect(),
                                            },
                                        );
                                    }
                                    return Type::Named {
                                        path: ty_path.clone(),
                                        generics,
                                    };
                                }
                            }
                        }
                        return receiver_ty.clone();
                    }
                }
                if self.is_unaligned_sequence(receiver, &receiver_ty) {
                    self.error(msg::packed_field_method(&method.name, &receiver_ty), expr.span);
                    return Type::Unknown;
                }
                // Otherwise, resolve as normal method call
                self.resolve_method_overload(
                    &receiver_ty,
                    method,
                    arguments,
                    style,
                    expected,
                    chain.as_ref(),
                    expr.span,
                )
            }
            ast::ExpressionKind::Index { object, index } => {
                let object_ty = self.check_expr(object, None);
                let index_ty = self.check_expr(index, None);
                let object_ty_display = object_ty.to_string();
                let indexed = match &object_ty {
                    Type::Reference { inner, .. } if matches!(**inner, Type::Array { .. }) => inner.as_ref(),
                    other => other,
                };
                match indexed {
                    Type::Slice { element } => {
                        if !is_integer(&index_ty) {
                            self.error(
                                format!("slice index must be integer, found {}", index_ty),
                                index.span,
                            );
                        }
                        (**element).clone()
                    }
                    Type::Pointer { inner, .. } => match &**inner {
                        Type::Slice { element } => {
                            if !is_integer(&index_ty) {
                                self.error(
                                    format!("slice index must be integer, found {}", index_ty),
                                    index.span,
                                );
                            }
                            (**element).clone()
                        }
                        _ => {
                            if !is_integer(&index_ty) {
                                self.error(
                                    format!("pointer index must be integer, found {}", index_ty),
                                    index.span,
                                );
                            }
                            inner.as_ref().clone()
                        }
                    },
                    Type::Reference { inner, .. } => match &**inner {
                        Type::Primitive(ast::PrimitiveType::Str) => {
                            // A borrowed str is a byte view: s[i] reads the i-th byte.
                            if !is_integer(&index_ty) {
                                self.error(
                                    format!(
                                        "string index must be integer, found {}",
                                        index_ty
                                    ),
                                    index.span,
                                );
                            }
                            Type::Primitive(ast::PrimitiveType::U8)
                        }
                        Type::Slice { element } => {
                            if !is_integer(&index_ty) {
                                self.error(
                                    format!("slice index must be integer, found {}", index_ty),
                                    index.span,
                                );
                            }
                            (**element).clone()
                        }
                        Type::Pointer { inner, .. } => match &**inner {
                            Type::Slice { element } => {
                                if !is_integer(&index_ty) {
                                    self.error(
                                        format!("slice index must be integer, found {}", index_ty),
                                        index.span,
                                    );
                                }
                                (**element).clone()
                            }
                            _ => {
                                if !is_integer(&index_ty) {
                                    self.error(
                                        format!(
                                            "pointer index must be integer, found {}",
                                            index_ty
                                        ),
                                        index.span,
                                    );
                                }
                                inner.as_ref().clone()
                            }
                        },
                        Type::Tuple(elem_types) => {
                            let Some(idx) = Self::literal_integer_value(index) else {
                                self.error(
                                    "tuple index must be a constant integer literal".to_string(),
                                    index.span,
                                );
                                return Type::Unknown;
                            };
                            if idx < 0 || idx as usize >= elem_types.len() {
                                self.error(
                                    format!(
                                        "tuple index out of bounds: index is {}, but tuple has {} elements",
                                        idx,
                                        elem_types.len()
                                    ),
                                    index.span,
                                );
                                return Type::Unknown;
                            }
                            elem_types[idx as usize].clone()
                        }
                        _ => {
                            if let Some(result_ty) = self.resolve_method_overload_types(
                                &object_ty,
                                "__index_get",
                                &[index_ty],
                                Some(std::slice::from_ref(&**index)),
                                MethodCallStyle::Instance,
                                None,
                                object.span,
                            ) {
                                self.record_indexed_element(expr.span, &object_ty, &result_ty);
                                result_ty
                            } else if let Some(result_ty) =
                                self.index_through_bound(&object_ty, index, expr.span)
                            {
                                result_ty
                            } else {
                                self.error(
                                    format!(
                                        "indexing requires array or pointer type with integer index, found {}",
                                        object_ty_display
                                    ),
                                    object.span,
                                );
                                Type::Unknown
                            }
                        }
                    },
                    Type::Array { element, size } => {
                        if *size == 0 {
                            self.error(
                                "cannot index into zero-size array".to_string(),
                                object.span,
                            );
                            return Type::Unknown;
                        }
                        if !is_integer(&index_ty) {
                            self.error(
                                format!("array index must be integer, found {}", index_ty),
                                index.span,
                            );
                            return Type::Unknown;
                        }
                        (**element).clone()
                    }
                    Type::Tuple(elem_types) => {
                        let Some(idx) = Self::literal_integer_value(index) else {
                            self.error(
                                "tuple index must be a constant integer literal".to_string(),
                                index.span,
                            );
                            return Type::Unknown;
                        };
                        if idx < 0 || idx as usize >= elem_types.len() {
                            self.error(
                                format!(
                                    "tuple index out of bounds: index is {}, but tuple has {} elements",
                                    idx,
                                    elem_types.len()
                                ),
                                index.span,
                            );
                            return Type::Unknown;
                        }
                        elem_types[idx as usize].clone()
                    }
                    Type::Primitive(ast::PrimitiveType::Str) => {
                        // str is a byte pointer: s[i] reads the i-th byte (u8).
                        if !is_integer(&index_ty) {
                            self.error(
                                format!("string index must be integer, found {}", index_ty),
                                index.span,
                            );
                        }
                        Type::Primitive(ast::PrimitiveType::U8)
                    }
                    _ => {
                        if let Some(result_ty) = self.resolve_method_overload_types(
                            &object_ty,
                            "__index_get",
                            &[index_ty],
                            Some(std::slice::from_ref(&**index)),
                            MethodCallStyle::Instance,
                            None,
                            object.span,
                        ) {
                            self.record_indexed_element(expr.span, &object_ty, &result_ty);
                            result_ty
                        } else if let Some(result_ty) =
                            self.index_through_bound(&object_ty, index, expr.span)
                        {
                            result_ty
                        } else {
                            self.error(
                                format!(
                                    "indexing requires array or pointer type with integer index, found {}",
                                    object_ty_display
                                ),
                                object.span,
                            );
                            Type::Unknown
                        }
                    }
                }
            }
            ast::ExpressionKind::Slice {
                object,
                start,
                end,
                step,
            } => {
                let object_ty = self.check_expr(object, None);
                let object_ty_display = object_ty.to_string();

                let mut arg_types = Vec::new();
                let i64_expected = Type::Primitive(ast::PrimitiveType::I64);

                if let Some(s) = start {
                    let s_ty = self.check_expr(s, Some(&i64_expected));
                    if !is_integer(&s_ty) {
                        self.error(
                            format!("slice start index must be integer, found {}", s_ty),
                            s.span,
                        );
                    }
                    arg_types.push(s_ty);
                } else {
                    arg_types.push(Type::Primitive(ast::PrimitiveType::I64));
                }

                if let Some(e) = end {
                    let e_ty = self.check_expr(e, Some(&i64_expected));
                    if !is_integer(&e_ty) {
                        self.error(
                            format!("slice end index must be integer, found {}", e_ty),
                            e.span,
                        );
                    }
                    arg_types.push(e_ty);
                } else {
                    arg_types.push(Type::Primitive(ast::PrimitiveType::I64));
                }

                if let Some(st) = step {
                    let st_ty = self.check_expr(st, Some(&i64_expected));
                    if !is_integer(&st_ty) {
                        self.error(
                            format!("slice step must be integer, found {}", st_ty),
                            st.span,
                        );
                    }
                    arg_types.push(st_ty);
                }

                if let Some(declared_ty) = match object.kind.as_ref() {
                    ast::ExpressionKind::Identifier(ident) => self.lookup_type(&ident.name),
                    _ => None,
                } {
                    if let Type::Array { element, .. } = declared_ty {
                        return Type::Slice { element };
                    }
                }

                if self.is_unaligned_sequence(object, &object_ty) {
                    self.error(msg::packed_field_view(&object_ty), expr.span);
                    return Type::Unknown;
                }

                // An array or homogeneous tuple, directly or behind one
                // pointer or reference, is viewed as its elements.
                let viewed = match &object_ty {
                    Type::Pointer { inner, .. } | Type::Reference { inner, .. } => &**inner,
                    ty => ty,
                };
                if let Some(element) = viewed.sequence_element() {
                    return Type::Slice {
                        element: Box::new(element.clone()),
                    };
                }

                match &object_ty {
                    Type::Primitive(ast::PrimitiveType::Str) => {
                        if matches!(
                            expected,
                            Some(
                                Type::Primitive(ast::PrimitiveType::Str)
                                    | Type::Pointer { .. }
                                    | Type::Reference { .. }
                            )
                        ) {
                            Type::Primitive(ast::PrimitiveType::Str)
                        } else {
                            Type::Slice {
                                element: Box::new(Type::Primitive(ast::PrimitiveType::U8)),
                            }
                        }
                    }
                    Type::Array { element, .. } => Type::Slice {
                        element: element.clone(),
                    },
                    Type::Slice { element } => Type::Slice {
                        element: element.clone(),
                    },
                    Type::Pointer { inner, .. } => match &**inner {
                        Type::Primitive(ast::PrimitiveType::Str) => {
                            if matches!(
                                expected,
                                Some(
                                    Type::Primitive(ast::PrimitiveType::Str)
                                        | Type::Pointer { .. }
                                        | Type::Reference { .. }
                                )
                            ) {
                                Type::Primitive(ast::PrimitiveType::Str)
                            } else {
                                Type::Slice {
                                    element: Box::new(Type::Primitive(ast::PrimitiveType::U8)),
                                }
                            }
                        }
                        Type::Array { element, .. } => Type::Slice {
                            element: element.clone(),
                        },
                        Type::Slice { element } => Type::Slice {
                            element: element.clone(),
                        },
                        _ => {
                            if let Some(result_ty) = self.resolve_method_overload_types(
                                &object_ty,
                                "__slice_get",
                                &arg_types,
                                None,
                                MethodCallStyle::Instance,
                                None,
                                object.span,
                            ) {
                                result_ty
                            } else {
                                self.error(
                                    format!("cannot slice type {}", object_ty_display),
                                    object.span,
                                );
                                Type::Unknown
                            }
                        }
                    },
                    Type::Reference { inner, .. } => match &**inner {
                        Type::Primitive(ast::PrimitiveType::Str) => {
                            if matches!(
                                expected,
                                Some(
                                    Type::Primitive(ast::PrimitiveType::Str)
                                        | Type::Pointer { .. }
                                        | Type::Reference { .. }
                                )
                            ) {
                                Type::Primitive(ast::PrimitiveType::Str)
                            } else {
                                Type::Slice {
                                    element: Box::new(Type::Primitive(ast::PrimitiveType::U8)),
                                }
                            }
                        }
                        Type::Array { element, .. } => Type::Slice {
                            element: element.clone(),
                        },
                        Type::Slice { element } => Type::Slice {
                            element: element.clone(),
                        },
                        _ => {
                            if let Some(result_ty) = self.resolve_method_overload_types(
                                &object_ty,
                                "__slice_get",
                                &arg_types,
                                None,
                                MethodCallStyle::Instance,
                                None,
                                object.span,
                            ) {
                                result_ty
                            } else {
                                self.error(
                                    format!("cannot slice type {}", object_ty_display),
                                    object.span,
                                );
                                Type::Unknown
                            }
                        }
                    },
                    _ => {
                        if let Some(result_ty) = self.resolve_method_overload_types(
                            &object_ty,
                            "__slice_get",
                            &arg_types,
                            None,
                            MethodCallStyle::Instance,
                            None,
                            object.span,
                        ) {
                            result_ty
                        } else {
                            self.error(
                                format!("cannot slice type {}", object_ty_display),
                                object.span,
                            );
                            Type::Unknown
                        }
                    }
                }
            }
            ast::ExpressionKind::FieldAccess { object, field } => {
                let object_ty = self.check_expr(object, None);
                if !matches!(
                    object.kind.as_ref(),
                    ast::ExpressionKind::Identifier(_)
                        | ast::ExpressionKind::FieldAccess { .. }
                        | ast::ExpressionKind::Index { .. }
                        | ast::ExpressionKind::TypeName(_)
                ) && !matches!(object_ty, Type::Unknown)
                {
                    let span = object.span;
                    self.field_rvalue_types
                        .entry((span.file, span.start, span.end, span.expansion))
                        .or_insert_with(|| object_ty.to_ast());
                }
                if let Type::Named { path, .. } = &object_ty
                    && path.len() == 1
                    && self.enum_defs.contains_key(&path[0])
                {
                    let is_type_scoped_access = matches!(
                        object.kind.as_ref(),
                        ast::ExpressionKind::Identifier(ident) if ident.name == path[0]
                    ) || matches!(
                        object.kind.as_ref(),
                        ast::ExpressionKind::TypeName(ty) if matches!(
                            ty.kind.as_ref(),
                            ast::TypeKind::Named(named) if named.path.len() == 1 && named.path[0].name == path[0]
                        )
                    );
                    if !is_type_scoped_access {
                        self.error(msg::enum_members_type_scoped(), object.span);
                        return Type::Unknown;
                    }
                }
                if let Some(mut field_ty) = self.resolve_field_access_type(&object_ty, &field.name)
                {
                    if let Type::Named { path, generics } = &mut field_ty
                        && generics.is_empty()
                        && let Some(Type::Named {
                            path: exp_path,
                            generics: exp_generics,
                        }) = expected
                        && path == exp_path
                    {
                        *generics = exp_generics.clone();
                    }
                    field_ty
                } else {
                    let suggestion = self.field_suggestion(&object_ty, &field.name);
                    self.error(
                        msg::unknown_field(&field.name, &object_ty, &suggestion),
                        field.span,
                    );
                    Type::Unknown
                }
            }
            ast::ExpressionKind::Match { expression, arms } => {
                // A literal scrutinee has its natural type (i32, then i64),
                // not the i128 literal default, so `match 3 { n: n }` binds
                // an i32 that widens implicitly (#214).
                let scrutinee_ty = if Self::literal_integer_value(expression).is_some() {
                    self.check_expr_with_literal_naturals(expression)
                } else {
                    self.check_expr(expression, None)
                };
                if let Some(function) = &self.current_function {
                    let span = expression.span;
                    self.scrutinee_types
                        .entry(((span.file, span.start, span.end, span.expansion), function.clone()))
                        .or_insert_with(|| scrutinee_ty.to_ast());
                }
                // The shared value keeps owning a locked scrutinee's payload.
                let locked = reads_locked_value(expression);

                // A non-enum type with `__eq(&self, str) -> bool` (`Slice<u8>`,
                // `String`) matches string-literal patterns through that
                // overload, like a `str` value.
                let str_eq_scrutinee = self.has_str_eq_overload(&scrutinee_ty, expression.span);
                let string_pattern = arms.iter().find(|arm| {
                    matches!(arm.pattern.kind, ast::PatternKind::Literal(ast::Literal::String(_)))
                });
                let catches_all = arms.iter().any(|arm| {
                    arm.guard.is_none()
                        && matches!(
                            arm.pattern.kind,
                            ast::PatternKind::Wildcard | ast::PatternKind::Identifier(_)
                        )
                });
                if string_pattern.is_some() && !catches_all {
                    self.error(msg::non_exhaustive_string_match(), expr.span);
                }

                // Enum dispatch: scrutinee is a named enum type.
                if let Type::Named { path, .. } = &scrutinee_ty
                    && !str_eq_scrutinee
                {
                    if path.len() == 1 && self.enum_defs.contains_key(&path[0]) {
                        let enum_name = path[0].clone();
                        // For a generic enum like `Box2<i32>`, map the enum's
                        // type params (`T`) to the scrutinee's concrete generic
                        // args (`i32`) so payload bindings get the concrete type.
                        let type_param_map = self
                            .enum_defs
                            .get(&enum_name)
                            .map(|def| def.type_params.clone())
                            .unwrap_or_default();
                        let concrete_args: Vec<Type> = match &scrutinee_ty {
                            Type::Named { generics, .. } => generics.clone(),
                            _ => Vec::new(),
                        };
                        let mut enum_type_map = HashMap::default();
                        for (param, concrete) in type_param_map.iter().zip(concrete_args.iter()) {
                            enum_type_map.insert(param.clone(), concrete.clone());
                        }
                        let missing: Vec<String> = self.enum_defs[&enum_name]
                            .variants
                            .keys()
                            .filter(|name| {
                                !catches_all
                                    && !arms.iter().any(|arm| {
                                        arm.guard.is_none()
                                            && matches!(
                                                &arm.pattern.kind,
                                                ast::PatternKind::Enum { variant, .. }
                                                    if variant.name == **name
                                            )
                                    })
                            })
                            .cloned()
                            .collect();
                        if !missing.is_empty() {
                            let mut missing: Vec<&str> = missing.iter().map(String::as_str).collect();
                            missing.sort_unstable();
                            self.error(msg::non_exhaustive_match(&enum_name, &missing), expr.span);
                        }
                        let mut arm_types: Vec<Type> = Vec::new();
                        for arm in arms {
                            self.push_scope();
                            let mut owned_bindings: Vec<&str> = Vec::new();
                            match &arm.pattern.kind {
                                ast::PatternKind::Wildcard
                                | ast::PatternKind::Identifier(_)
                                | ast::PatternKind::Move(_) => {
                                    // A top-level `move v` pattern is only
                                    // meaningful on enum payloads; reject it here.
                                    if matches!(arm.pattern.kind, ast::PatternKind::Move(_)) {
                                        self.error(
                                            "move patterns are only supported on enum payload bindings (Event(move v))"
                                                .to_string(),
                                            arm.pattern.span,
                                        );
                                    }
                                }
                                ast::PatternKind::Enum { variant, data, .. } => {
                                    if let Some(data_pattern) = data {
                                        let payload_types = self
                                            .enum_defs
                                            .get(&enum_name)
                                            .and_then(|def| def.variants.get(&variant.name))
                                            .map(|info| info.payload.clone())
                                            .unwrap_or_default();
                                        match &data_pattern.kind {
                                            ast::PatternKind::Identifier(binding)
                                            | ast::PatternKind::Move(binding) => {
                                                if let Some(pt) = payload_types.first() {
                                                    let bound = self.substitute_type_params(
                                                        &Type::from_ast(pt),
                                                        &enum_type_map,
                                                    );
                                                    let is_mut = matches!(
                                                        data_pattern.kind,
                                                        ast::PatternKind::Move(_)
                                                    );
                                                    if locked && is_mut {
                                                        self.error(
                                                            msg::move_out_of_lock(&binding.name),
                                                            data_pattern.span,
                                                        );
                                                    }
                                                    if !is_mut && self.type_has_drop_impl(&bound.to_ast()) {
                                                        owned_bindings.push(&binding.name);
                                                    }
                                                    self.bind(
                                                        &binding.name,
                                                        bound,
                                                        is_mut,
                                                        binding.span,
                                                    );
                                                }
                                            }
                                            ast::PatternKind::Tuple(bindings) => {
                                                // One `move` element gives the arm
                                                // every payload, so each named
                                                // element binds owned and mutable,
                                                // like a single `move` payload.
                                                let any_move = bindings.iter().any(|sub| {
                                                    matches!(sub.kind, ast::PatternKind::Move(_))
                                                });
                                                for (i, sub) in bindings.iter().enumerate() {
                                                    let (b, is_move) = match &sub.kind {
                                                        ast::PatternKind::Identifier(b) => (b, any_move),
                                                        ast::PatternKind::Move(b) => (b, true),
                                                        _ => continue,
                                                    };
                                                    if locked && matches!(sub.kind, ast::PatternKind::Move(_)) {
                                                        self.error(msg::move_out_of_lock(&b.name), sub.span);
                                                    }
                                                    let Some(pt) = payload_types.get(i) else {
                                                        continue;
                                                    };
                                                    let bound = self.substitute_type_params(
                                                        &Type::from_ast(pt),
                                                        &enum_type_map,
                                                    );
                                                    if !is_move && self.type_has_drop_impl(&bound.to_ast()) {
                                                        owned_bindings.push(&b.name);
                                                    }
                                                    self.bind(&b.name, bound, is_move, b.span);
                                                }
                                            }
                                            _ => {
                                                self.error(
                                                    "data pattern in match must bind identifiers"
                                                        .to_string(),
                                                    data_pattern.span,
                                                );
                                            }
                                        }
                                    }
                                }
                                _ => {
                                    self.error(
                                        format!(
                                            "unsupported pattern in enum match arm; expected a variant pattern like '{}.Variant(...)', a binding, or '_'",
                                            enum_name
                                        ),
                                        arm.pattern.span,
                                    );
                                }
                            }
                            if let Some(guard) = &arm.guard {
                                let guard_ty = self.check_expr(
                                    guard,
                                    Some(&Type::Primitive(ast::PrimitiveType::Bool)),
                                );
                                if guard_ty != Type::Primitive(ast::PrimitiveType::Bool)
                                    && guard_ty != Type::Unknown
                                {
                                    self.error(
                                        format!(
                                            "match guard expression must have type 'bool', found '{}'",
                                            guard_ty
                                        ),
                                        guard.span,
                                    );
                                }
                            }
                            arm_types.push(self.check_match_arm_body(&arm.body, &arm_types, expected));
                            // Yielding an owning payload binding would give the
                            // match result a second owner of the locked storage.
                            if locked
                                && let ast::ExpressionKind::Identifier(name) = arm.body.kind.as_ref()
                                && owned_bindings.contains(&name.name.as_str())
                            {
                                self.error(msg::move_out_of_lock(&name.name), arm.body.span);
                            }
                            self.pop_scope();
                        }
                        self.unify_match_arms(&arm_types, arms, expected)
                    } else {
                        if let Some(arm) = string_pattern {
                            self.error(msg::string_pattern_needs_eq(&scrutinee_ty), arm.pattern.span);
                        } else {
                            let suggestion = self.type_suggestion(&path[0]);
                            self.error(msg::unknown_enum_type(&path[0], &suggestion), expr.span);
                        }
                        for arm in arms {
                            self.check_expr(&arm.body, None);
                        }
                        Type::Unknown
                    }
                } else if let Some(prim) = if str_eq_scrutinee {
                    Some(&ast::PrimitiveType::Str)
                } else if let Type::Primitive(prim) = &scrutinee_ty {
                    Some(prim)
                } else {
                    None
                } && matches!(
                        prim,
                        ast::PrimitiveType::I8
                            | ast::PrimitiveType::I16
                            | ast::PrimitiveType::I32
                            | ast::PrimitiveType::I64
                            | ast::PrimitiveType::I128
                            | ast::PrimitiveType::U8
                            | ast::PrimitiveType::U16
                            | ast::PrimitiveType::U32
                            | ast::PrimitiveType::U64
                            | ast::PrimitiveType::U128
                            | ast::PrimitiveType::F32
                            | ast::PrimitiveType::F64
                            | ast::PrimitiveType::Bool
                            | ast::PrimitiveType::Char
                            | ast::PrimitiveType::Str
                    )
                {
                    // Value dispatch: literal patterns compared against a
                    // primitive int / float / bool / char / str scrutinee.
                    let mut arm_types: Vec<Type> = Vec::new();
                    for arm in arms {
                        self.push_scope();
                        match &arm.pattern.kind {
                            ast::PatternKind::Wildcard => {}
                            ast::PatternKind::Identifier(ident) => {
                                self.bind(&ident.name, scrutinee_ty.clone(), false, ident.span);
                            }
                            ast::PatternKind::Literal(lit) => {
                                let ok = match (prim, lit) {
                                    (
                                        ast::PrimitiveType::F32 | ast::PrimitiveType::F64,
                                        ast::Literal::Float(_),
                                    )
                                    | (
                                        ast::PrimitiveType::I8
                                        | ast::PrimitiveType::I16
                                        | ast::PrimitiveType::I32
                                        | ast::PrimitiveType::I64
                                        | ast::PrimitiveType::I128
                                        | ast::PrimitiveType::U8
                                        | ast::PrimitiveType::U16
                                        | ast::PrimitiveType::U32
                                        | ast::PrimitiveType::U64
                                        | ast::PrimitiveType::U128,
                                        ast::Literal::Integer(_),
                                    )
                                    | (ast::PrimitiveType::Bool, ast::Literal::Bool(_))
                                    | (ast::PrimitiveType::Char, ast::Literal::Char(_))
                                    | (ast::PrimitiveType::Str, ast::Literal::String(_)) => true,
                                    // A byte converts losslessly to `char`, so a
                                    // `char` pattern matches a `u8` holding its
                                    // value; one above U+00FF never could (#210).
                                    (ast::PrimitiveType::U8, ast::Literal::Char(ch)) => {
                                        if u32::from(*ch) > 0xFF {
                                            self.error(
                                                msg::char_pattern_outside_byte(*ch),
                                                arm.pattern.span,
                                            );
                                        }
                                        true
                                    }
                                    _ => false,
                                };
                                // An integer pattern must fit the scrutinee,
                                // or a truncated compare picks the wrong arm.
                                if ok
                                    && let ast::Literal::Integer(n) = lit
                                    && !(if *n < 0 {
                                        matches!(prim, ast::PrimitiveType::U128)
                                    } else {
                                        Self::const_value_fits(prim, *n)
                                    })
                                {
                                    let shown = if *n < 0 { (*n as u128).to_string() } else { n.to_string() };
                                    self.error(
                                        msg::pattern_does_not_fit(&shown, &scrutinee_ty),
                                        arm.pattern.span,
                                    );
                                }
                                if !ok {
                                    self.error(
                                        format!(
                                            "match pattern type does not match scrutinee type {}",
                                            scrutinee_ty
                                        ),
                                        arm.pattern.span,
                                    );
                                }
                            }
                            _ => {
                                self.error(
                                    format!(
                                        "unsupported pattern in match on a {} value; expected a literal pattern, a binding, or '_'",
                                        scrutinee_ty
                                    ),
                                    arm.pattern.span,
                                );
                            }
                        }
                        if let Some(guard) = &arm.guard {
                            let guard_ty = self.check_expr(
                                guard,
                                Some(&Type::Primitive(ast::PrimitiveType::Bool)),
                            );
                            if guard_ty != Type::Primitive(ast::PrimitiveType::Bool)
                                && guard_ty != Type::Unknown
                            {
                                self.error(
                                    format!(
                                        "match guard expression must have type 'bool', found '{}'",
                                        guard_ty
                                    ),
                                    guard.span,
                                );
                            }
                        }
                        arm_types.push(self.check_match_arm_body(&arm.body, &arm_types, expected));
                        self.pop_scope();
                    }
                    self.unify_match_arms(&arm_types, arms, expected)
                } else if matches!(scrutinee_ty, Type::Tuple(_)) {
                    // A tuple scrutinee takes bindings and `_` only. A `[a, b]`
                    // arm pattern is a hidden binding of the whole tuple that
                    // the arm destructures, so an owning tuple would be copied.
                    if self.type_has_drop_impl(&scrutinee_ty.to_ast()) {
                        self.error(
                            format!(
                                "cannot match on tuple `{}` by value: it owns data that would be duplicated; destructure it with `let [a, b] = move tuple;`",
                                scrutinee_ty
                            ),
                            expression.span,
                        );
                    }
                    let mut arm_types: Vec<Type> = Vec::new();
                    for arm in arms {
                        self.push_scope();
                        match &arm.pattern.kind {
                            ast::PatternKind::Wildcard => {}
                            ast::PatternKind::Identifier(ident) => {
                                self.bind(&ident.name, scrutinee_ty.clone(), false, ident.span);
                            }
                            _ => {
                                self.error(
                                    format!(
                                        "unsupported pattern in match on tuple `{}`; expected `[a, b]`, a binding, or '_'",
                                        scrutinee_ty
                                    ),
                                    arm.pattern.span,
                                );
                            }
                        }
                        if let Some(guard) = &arm.guard {
                            self.check_expr(guard, Some(&Type::Primitive(ast::PrimitiveType::Bool)));
                        }
                        arm_types.push(self.check_match_arm_body(&arm.body, &arm_types, expected));
                        self.pop_scope();
                    }
                    self.unify_match_arms(&arm_types, arms, expected)
                } else {
                    self.error(
                        "match expression requires an enum type or a primitive int/float/bool/char/str value".to_string(),
                        expr.span,
                    );
                    for arm in arms {
                        self.check_expr(&arm.body, None);
                    }
                    Type::Unknown
                }
            }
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
                        if !self.is_integer_type(&left_ty) || !self.is_integer_type(&right_ty) {
                            self.error(
                                format!(
                                    "range bounds must be integers, got {} and {}",
                                    left_ty, right_ty
                                ),
                                expr.span,
                            );
                            Type::Unknown
                        } else if left_ty != right_ty {
                            self.error(
                                format!(
                                    "range bounds must be the same type, got {} and {}",
                                    left_ty, right_ty
                                ),
                                expr.span,
                            );
                            Type::Unknown
                        } else {
                            // A for-in range is typed by its bounds.
                            set_expression_type(iterable, left_ty.clone());
                            left_ty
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
                            iterable.span,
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
                                expr.span,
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
                            (expr.span.file, expr.span.start, expr.span.end),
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

    fn resolve_overload(
        &mut self,
        function_expr: &ast::Expression,
        ident: &ast::Identifier,
        arguments: &[ast::Expression],
        span: Span,
    ) -> Type {
        self.resolve_overload_with_explicit(function_expr, ident, &[], arguments, span)
            .0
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

    /// Recognizes compiler intrinsics of the form `__atomic_<op>_<width>` and
    /// returns the type of the call site, or `None` if `name` is not an atomic
    /// intrinsic. Atomic intrinsics are always bare identifiers (never generic),
    /// so only the plain-call path consults this hook.
    ///
    /// Widths: i8/i32/i64 for load/store/exchange (byte flags are i8), i32/i64
    /// for fetch_add/fetch_sub/cmpxchg, plus the width-less `__atomic_fence`.
    fn try_resolve_atomic_intrinsic(
        &mut self,
        callee: &ast::Expression,
        name: &str,
        arguments: &[ast::Expression],
        span: Span,
    ) -> Option<Type> {
        let body = name.strip_prefix("__atomic_")?;

        // (op, optional element width). Unknown suffix -> None (not an intrinsic).
        let (op, width): (&str, Option<ast::PrimitiveType>) = match body {
            "load_i8" => ("load", Some(ast::PrimitiveType::I8)),
            "load_i32" => ("load", Some(ast::PrimitiveType::I32)),
            "load_i64" => ("load", Some(ast::PrimitiveType::I64)),
            "store_i8" => ("store", Some(ast::PrimitiveType::I8)),
            "store_i32" => ("store", Some(ast::PrimitiveType::I32)),
            "store_i64" => ("store", Some(ast::PrimitiveType::I64)),
            "exchange_i8" => ("exchange", Some(ast::PrimitiveType::I8)),
            "exchange_i32" => ("exchange", Some(ast::PrimitiveType::I32)),
            "exchange_i64" => ("exchange", Some(ast::PrimitiveType::I64)),
            "fetch_add_i8" => ("fetch_add", Some(ast::PrimitiveType::I8)),
            "fetch_add_i32" => ("fetch_add", Some(ast::PrimitiveType::I32)),
            "fetch_add_i64" => ("fetch_add", Some(ast::PrimitiveType::I64)),
            "fetch_sub_i8" => ("fetch_sub", Some(ast::PrimitiveType::I8)),
            "fetch_sub_i32" => ("fetch_sub", Some(ast::PrimitiveType::I32)),
            "fetch_sub_i64" => ("fetch_sub", Some(ast::PrimitiveType::I64)),
            "cmpxchg_i8" => ("cmpxchg", Some(ast::PrimitiveType::I8)),
            "cmpxchg_i32" => ("cmpxchg", Some(ast::PrimitiveType::I32)),
            "cmpxchg_i64" => ("cmpxchg", Some(ast::PrimitiveType::I64)),
            "fence" => ("fence", None),
            _ => return None,
        };

        let elem = width.map(Type::Primitive);
        let order = Type::Primitive(ast::PrimitiveType::I32);
        let addr = |inner: &Type| Type::Pointer {
            is_mutable: true,
            is_volatile: false,
            inner: Box::new(inner.clone()),
        };
        // Only the elemental ops carry an element width; `fence` is standalone.
        let elem_ty = || elem.as_ref().expect("atomic intrinsic without width");

        let (params, result): (Vec<Type>, Type) = match op {
            "load" => (vec![addr(elem_ty()), order.clone()], elem_ty().clone()),
            "store" => (
                vec![addr(elem_ty()), elem_ty().clone(), order.clone()],
                Type::Unit,
            ),
            "exchange" => (
                vec![addr(elem_ty()), elem_ty().clone(), order.clone()],
                elem_ty().clone(),
            ),
            "fetch_add" | "fetch_sub" => (
                vec![addr(elem_ty()), elem_ty().clone(), order.clone()],
                elem_ty().clone(),
            ),
            "cmpxchg" => (
                vec![
                    addr(elem_ty()),
                    elem_ty().clone(),
                    elem_ty().clone(),
                    order.clone(),
                    order.clone(),
                ],
                Type::Primitive(ast::PrimitiveType::Bool),
            ),
            "fence" => (vec![order.clone()], Type::Unit),
            _ => return None,
        };

        // Type-check each argument. Integer literals (e.g. the ordering
        // constant) are accepted when they fit the expected width.
        let arg_types = arguments
            .iter()
            .map(|arg| self.check_expr_with_literal_naturals(arg))
            .collect::<Vec<_>>();
        set_expression_type(
            callee,
            Type::Function {
                params: params.clone(),
                return_type: Box::new(result.clone()),
            },
        );
        record_contextual_literal_types(arguments, &params, None);
        if arguments.len() != params.len() {
            self.error(
                format!(
                    "atomic intrinsic '{}' expected {} arguments, got {}",
                    name,
                    params.len(),
                    arguments.len()
                ),
                span,
            );
        }
        for (i, (param_ty, arg_ty)) in params.iter().zip(arg_types.iter()).enumerate() {
            let literal_ok = Self::literal_integer_value(&arguments[i]).is_some_and(|value| {
                matches!(param_ty, Type::Primitive(prim)
                    if Self::integer_value_fits(value, prim))
            });
            // The address parameter accepts a pointer of any mutability: LLVM
            // atomic operations do not distinguish constness at runtime, and
            // wrappers hand over `&self.value` through a const `&Self` receiver.
            let addr_ok = i == 0
                && matches!(
                    (param_ty, arg_ty),
                    (Type::Pointer { inner: pe, .. }, Type::Pointer { inner: ae, .. })
                        if self.is_assignable(pe, ae)
                );
            if !literal_ok
                && !addr_ok
                && !self.is_assignable(param_ty, arg_ty)
                && !self.is_implicitly_castable(arg_ty, param_ty)
            {
                self.error(
                    format!(
                        "atomic intrinsic '{}' parameter {}: expected {}, got {}",
                        name, i, param_ty, arg_ty
                    ),
                    arguments[i].span,
                );
            }
        }

        Some(result)
    }

    /// Resolves `ident` to the best matching overload and returns the call's
    /// return type together with the (already type-checked) argument types,
    /// so callers can run the Send gate on `launch` arguments.
    fn resolve_overload_with_explicit(
        &mut self,
        function_expr: &ast::Expression,
        ident: &ast::Identifier,
        explicit_types: &[Type],
        arguments: &[ast::Expression],
        span: Span,
    ) -> (Type, Vec<Type>) {
        let contextual_parameters: Vec<_> = if arguments.iter().any(|argument| {
            matches!(argument.kind.as_ref(), ast::ExpressionKind::Lambda { .. })
        }) {
            self.functions.get(&ident.name).into_iter().flatten()
                .filter_map(|symbol| self.function_symbols.get(symbol))
                .filter(|signature| signature.type_params.is_empty() && signature.params.len() == arguments.len())
                .map(|signature| signature.params.clone()).collect()
        } else {
            Vec::new()
        };
        let arg_types = arguments
            .iter()
            .enumerate()
            .map(|(index, arg)| {
                if matches!(arg.kind.as_ref(), ast::ExpressionKind::Lambda { .. })
                    && let Some(first) = contextual_parameters.first().and_then(|params| params.get(index))
                    && contextual_parameters.iter().all(|params| params.get(index) == Some(first))
                {
                    self.check_expr(arg, Some(first))
                } else {
                    self.check_expr_with_literal_naturals(arg)
                }
            })
            .collect::<Vec<_>>();

        let Some(candidate_ids) = self.functions.get(&ident.name).cloned() else {
            let suggestion = self.function_suggestion(&ident.name);
            self.error(msg::unknown_function(&ident.name, &suggestion), span);
            return (Type::Unknown, arg_types);
        };

        let mut matches = Vec::new();
        let mut unmet_bounds = None;

        for candidate_id in &candidate_ids {
            let Some(candidate) = self.function_symbols.get(candidate_id).cloned() else {
                continue;
            };
            let mut ok = true;
            let mut score = 0usize;
            let mut mapping = HashMap::default();
            if !explicit_types.is_empty() {
                if explicit_types.len() != candidate.type_params.len() {
                    continue;
                }
                for (i, tp) in candidate.type_params.iter().enumerate() {
                    mapping.insert(tp.clone(), explicit_types[i].clone());
                }
            }

            let has_var_param = candidate.source.parameters.iter().any(|p| p.is_variadic);
            if has_var_param {
                let fixed_params_count = candidate.params.len().saturating_sub(1);
                if arguments.len() < fixed_params_count {
                    continue;
                }
                let var_elem_ty = &candidate.params[fixed_params_count];

                // Check fixed arguments:
                for (i, param_ty) in candidate.params[..fixed_params_count].iter().enumerate() {
                    let arg_ty = &arg_types[i];
                    let mut matched = false;
                    if let Some(lit_value) = Self::literal_integer_value(&arguments[i])
                        && let Type::Primitive(prim) = &self.substitute_type(param_ty, &mapping)
                        && Self::integer_prim_range(prim).is_some()
                        && !Self::integer_value_fits(lit_value, prim)
                    {
                        ok = false;
                        break;
                    }
                    let mut inferred_mapping = mapping.clone();
                    if self.infer_type_params(
                        param_ty,
                        arg_ty,
                        &candidate.type_params,
                        &mut inferred_mapping,
                    ) {
                        let substituted = self.substitute_type(param_ty, &inferred_mapping);
                        if self.is_assignable(&substituted, arg_ty) {
                            if substituted != *arg_ty {
                                score += 1;
                            }
                            mapping = inferred_mapping;
                            matched = true;
                        } else if self.is_argument_castable(Some(&arguments[i]), arg_ty, &substituted) {
                            score += 1;
                            mapping = inferred_mapping;
                            matched = true;
                        }
                    }
                    if !matched {
                        let substituted = self.substitute_type(param_ty, &mapping);
                        if self.is_assignable(&substituted, arg_ty) {
                            if substituted != *arg_ty {
                                score += 1;
                            }
                            matched = true;
                        } else if self.is_argument_castable(Some(&arguments[i]), arg_ty, &substituted) {
                            score += 1;
                            matched = true;
                        }
                    }
                    if !matched {
                        ok = false;
                        break;
                    }
                }

                // Check trailing variadic arguments against var_elem_ty:
                if ok {
                    for i in fixed_params_count..arguments.len() {
                        let arg_ty = &arg_types[i];
                        let mut matched = false;
                        if let Some(lit_value) = Self::literal_integer_value(&arguments[i])
                            && let Type::Primitive(prim) =
                                &self.substitute_type(var_elem_ty, &mapping)
                            && Self::integer_prim_range(prim).is_some()
                            && !Self::integer_value_fits(lit_value, prim)
                        {
                            ok = false;
                            break;
                        }
                        let mut inferred_mapping = mapping.clone();
                        if self.infer_type_params(
                            var_elem_ty,
                            arg_ty,
                            &candidate.type_params,
                            &mut inferred_mapping,
                        ) {
                            let substituted = self.substitute_type(var_elem_ty, &inferred_mapping);
                            if self.is_assignable(&substituted, arg_ty) {
                                if substituted != *arg_ty {
                                    score += 1;
                                }
                                mapping = inferred_mapping;
                                matched = true;
                            } else if self.is_argument_castable(Some(&arguments[i]), arg_ty, &substituted) {
                                score += 1;
                                mapping = inferred_mapping;
                                matched = true;
                            }
                        }
                        if !matched {
                            let substituted = self.substitute_type(var_elem_ty, &mapping);
                            if self.is_assignable(&substituted, arg_ty) {
                                if substituted != *arg_ty {
                                    score += 1;
                                }
                                matched = true;
                            } else if self.is_argument_castable(Some(&arguments[i]), arg_ty, &substituted) {
                                score += 1;
                                matched = true;
                            }
                        }
                        if !matched {
                            ok = false;
                            break;
                        }
                    }
                }
            } else {
                if candidate.is_variadic {
                    if candidate.params.len() > arguments.len() {
                        continue;
                    }
                } else if candidate.params.len() != arguments.len() {
                    continue;
                }

                for (i, (param_ty, arg_ty)) in
                    candidate.params.iter().zip(arg_types.iter()).enumerate()
                {
                    let mut matched = false;

                    // Phase 0: integer literals cannot narrow into a parameter
                    // type they overflow (e.g. `foo(300)` cannot call `foo(u8)`);
                    // otherwise the natural-typed arg flows through the normal
                    // assignable/cast matching below.
                    if let Some(lit_value) = Self::literal_integer_value(&arguments[i])
                        && let Type::Primitive(prim) = &self.substitute_type(param_ty, &mapping)
                        && Self::integer_prim_range(prim).is_some()
                        && !Self::integer_value_fits(lit_value, prim)
                    {
                        ok = false;
                        break;
                    }

                    // Phase 1: try with inferred type-parameter mapping
                    let mut inferred_mapping = mapping.clone();
                    if !matched
                        && self.infer_type_params(
                            param_ty,
                            arg_ty,
                            &candidate.type_params,
                            &mut inferred_mapping,
                        )
                    {
                        let substituted = self.substitute_type(param_ty, &inferred_mapping);
                        if self.is_assignable(&substituted, arg_ty) {
                            if substituted != *arg_ty {
                                score += 1;
                            }
                            mapping = inferred_mapping;
                            matched = true;
                        } else if self.is_argument_castable(Some(&arguments[i]), arg_ty, &substituted) {
                            score += 1;
                            mapping = inferred_mapping;
                            matched = true;
                        }
                    }

                    // Phase 2: fallback for concrete types (e.g. f32 vs f64)
                    if !matched {
                        let substituted = self.substitute_type(param_ty, &mapping);
                        if self.is_assignable(&substituted, arg_ty) {
                            if substituted != *arg_ty {
                                score += 1;
                            }
                            matched = true;
                        } else if self.is_argument_castable(Some(&arguments[i]), arg_ty, &substituted) {
                            score += 1;
                            matched = true;
                        }
                    }

                    if !matched {
                        ok = false;
                        break;
                    }
                    // Borrowing a literal's temporary ranks behind taking it.
                    if matches!(param_ty, Type::Reference { .. })
                        && Self::literal_integer_value(&arguments[i]).is_some()
                    {
                        score += 1;
                    }
                }
            }

            if ok && !self.infer_assoc_bindings(&candidate.bounds, &candidate.type_params, &mut mapping) {
                ok = false;
            }
            if ok {
                if !self.bounds_hold_quietly(&candidate.bounds, &mapping, span) {
                    unmet_bounds.get_or_insert_with(|| (candidate.bounds.clone(), mapping.clone()));
                    continue;
                }
                let return_type = self.substitute_type(&candidate.return_type, &mapping);
                let rank = Self::initializer_rank(&candidate.params, arguments, has_var_param, score);
                matches.push((rank, return_type, mapping, candidate));
            }
        }

        if matches.is_empty()
            && let Some((bounds, mapping)) = unmet_bounds
        {
            self.bounds_satisfied(&bounds, &mapping, Some(&ident.name), span);
            return (Type::Unknown, arg_types);
        }
        if matches.is_empty() {
            let arg_desc: String = if arg_types.len() == 1 {
                format!("{}", arg_types[0])
            } else {
                let args: Vec<String> = arg_types.iter().map(|t| t.to_string()).collect();
                format!("({})", args.join(", "))
            };
            let candidates: Vec<String> = candidate_ids
                .iter()
                .filter_map(|id| {
                    self.function_symbols.get(id).map(|c| {
                        let params: Vec<String> = c.params.iter().map(|p| p.to_string()).collect();
                        format!("{}({})", ident.name, params.join(", "))
                    })
                })
                .collect();
            // With one plain candidate of the right arity, say which
            // argument does not convert and how to fix it (#214).
            let hint = match candidate_ids.as_slice() {
                [only] => match self.function_symbols.get(only) {
                    Some(c) if c.type_params.is_empty() && c.params.len() == arg_types.len() => {
                        let params = c.params.clone();
                        self.argument_rejection_hint(arguments, &arg_types, &params, 0)
                    }
                    _ => String::new(),
                },
                _ => String::new(),
            };
            self.error(
                format!(
                    "{}{hint}",
                    msg::no_matching_overload(&ident.name, &arg_desc, &candidates, "")
                ),
                span,
            );
            return (Type::Unknown, arg_types);
        }
        matches.sort_by_key(|(score, _, _, _)| *score);
        let best_score = matches[0].0;
        let best_matches: Vec<_> = matches
            .into_iter()
            .filter(|(score, _, _, _)| *score == best_score)
            .collect();

        if best_matches.len() > 1 {
            let candidates: Vec<String> = best_matches
                .iter()
                .map(|(_, _, _, c)| {
                    let params: Vec<String> = c.params.iter().map(|p| p.to_string()).collect();
                    format!("{}({})", ident.name, params.join(", "))
                })
                .collect();
            self.error(msg::ambiguous_overload(&ident.name, &candidates), span);
            return (Type::Unknown, arg_types);
        }

        let (_, return_type, mapping, candidate) = &best_matches[0];
        let lambda_carriers = self.lambda_carrier_parameters(&candidate.params, mapping, return_type);
        self.resolved_callables.insert(
            (span.file, span.start, span.end, span.expansion),
            ResolvedCallable {
                identity: CallableIdentity::from_decl_span(candidate.source.name.span, false),
                returns_reference: matches!(return_type, Type::Reference { .. })
                    || lambda_carriers.is_some(),
                returns_mutable: matches!(return_type, Type::Reference { is_mutable: true, .. })
                    || lambda_carriers.as_ref().is_some_and(|(mutable, _)| *mutable),
                reference_parameters: lambda_carriers
                    .as_ref()
                    .map(|(_, indices)| indices.clone())
                    .unwrap_or_else(|| reference_parameter_indices(&candidate.params, false)),
                mutable_parameters: reference_parameter_indices(&candidate.params, true),
                parameters: candidate.params.clone(),
            },
        );
        self.record_function_monomorph(candidate, mapping, span);
        let parameters: Vec<Type> = candidate
            .params
            .iter()
            .map(|parameter| self.substitute_type(parameter, mapping))
            .collect();
        set_expression_type(
            function_expr,
            Type::Function {
                params: parameters.clone(),
                return_type: Box::new(return_type.clone()),
            },
        );
        let variadic_element = candidate
            .source
            .parameters
            .iter()
            .any(|p| p.is_variadic)
            .then(|| parameters.last())
            .flatten();
        record_contextual_literal_types(arguments, &parameters, variadic_element);
        if !self.lambdas.frames.is_empty() {
            // Trailing variadic arguments all take the variadic element type.
            let variadic = candidate
                .source
                .parameters
                .iter()
                .any(|p| p.is_variadic)
                .then(|| candidate.params.last())
                .flatten();
            for (index, argument) in arguments.iter().enumerate() {
                let Some(parameter) = candidate.params.get(index).or(variadic) else {
                    break;
                };
                let parameter = self.substitute_type(parameter, mapping);
                self.capture_argument(argument, &parameter);
            }
        }
        (return_type.clone(), arg_types)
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

    fn resolve_method_overload(
        &mut self,
        receiver_ty: &Type,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
        style: MethodCallStyle,
        expected: Option<&Type>,
        chain: Option<&ChainExpectation>,
        span: Span,
    ) -> Type {
        // An array method hides a Slice method of the same name, as an
        // inherent method does; other sequence calls borrow receiver[:].
        // Codegen applies the same name rule.
        let direct = self.methods.contains_key(&(self.method_key(receiver_ty), method.name.clone()));
        let slice_view = receiver_ty.strip_refs().sequence_element().filter(|_| !direct).map(|element| Type::Slice {
            element: Box::new(element.clone()),
        });
        let written_ty = receiver_ty;
        let receiver_ty = slice_view.as_ref().unwrap_or(receiver_ty);
        // A lambda with untyped parameters takes them from the method's
        // function-type parameter once the receiver fixes its types
        // (`v.iter().filter((x) => ...)` types `x` as `&i64`), and its return
        // type from what the chain expects (`map`'s `Out`, #210).
        if !self.is_current_type_param(receiver_ty) {
            for (index, argument) in arguments.iter().enumerate() {
                if let ast::ExpressionKind::Lambda { parameters, .. } = argument.kind.as_ref()
                    && (parameters.iter().any(|p| p.type_annotation.is_none()) || chain.is_some())
                    && let Some((expected_fn, from_bound)) = self.lambda_argument_expectation(
                        receiver_ty,
                        &method.name,
                        index,
                        arguments.len(),
                        style,
                        chain,
                    )
                {
                    if from_bound {
                        self.allow_capturing_argument(argument.span);
                    }
                    self.check_expr(argument, Some(&expected_fn));
                }
            }
        }
        let arg_types = arguments
            .iter()
            .map(|arg| self.check_expr_with_literal_naturals(arg))
            .collect::<Vec<_>>();

        // A type parameter can share its name with a concrete type in scope
        // (`ChainIter<A, ..>` beside a user `struct A`); its methods are only
        // known at instantiation, so never resolve against the concrete type.
        let resolved = if self.is_current_type_param(receiver_ty) {
            None
        } else {
            self.resolve_method_overload_types(
                receiver_ty,
                &method.name,
                &arg_types,
                Some(arguments),
                style,
                expected,
                span,
            )
        };
        match resolved {
            Some(ty) => ty,
            None => {
                // A type parameter's methods come only from its declared
                // bounds (#179): typed from the trait, or an error.
                if let Some(param) = self.bounded_receiver_name(receiver_ty) {
                    let ty = self.resolve_bound_method(
                        receiver_ty, &param, method, arguments, &arg_types, style, span,
                    );
                    self.current_implicit_method_reqs.push(ImplicitMethodReq {
                        receiver: receiver_ty.clone(),
                        name: method.name.clone(),
                        args: arg_types,
                        style,
                        origin_span: span,
                    });
                    return ty;
                }
                if self.is_bare_type_param(receiver_ty) {
                    self.current_implicit_method_reqs.push(ImplicitMethodReq {
                        receiver: receiver_ty.clone(),
                        name: method.name.clone(),
                        args: arg_types,
                        style,
                        origin_span: span,
                    });
                    return expected.cloned().unwrap_or(Type::Unknown);
                }
                if let Some(problem) = self.missing_slice_view(written_ty, Some(&method.name)) {
                    self.error(problem, span);
                    return Type::Unknown;
                }
                // Only a `&mut self` method fits: the receiver is what's wrong.
                if let Type::Reference {
                    is_mutable: false,
                    inner,
                } = receiver_ty
                {
                    let mutable = Type::Reference {
                        is_mutable: true,
                        inner: inner.clone(),
                    };
                    if self
                        .resolve_method_overload_types(
                            &mutable,
                            &method.name,
                            &arg_types,
                            Some(arguments),
                            style,
                            expected,
                            span,
                        )
                        .is_some()
                    {
                        self.error(msg::cannot_write_through_shared(), span);
                        return Type::Unknown;
                    }
                }
                let arg_desc: String = if arg_types.len() == 1 {
                    format!("{}", arg_types[0])
                } else {
                    let args: Vec<String> = arg_types.iter().map(|t| t.to_string()).collect();
                    format!("({})", args.join(", "))
                };
                let key = (self.method_key(receiver_ty), method.name.clone());
                let suggestion = {
                    let target_key = self.method_key(receiver_ty);
                    let method_names: Vec<&str> = self
                        .methods
                        .keys()
                        .filter(|(ty, _)| ty == &target_key)
                        .map(|(_, m)| m.as_str())
                        .collect();
                    crate::diagnostics::suggestion_suffix(&method.name, method_names)
                };
                let candidates: Vec<String> = self
                    .methods
                    .get(&key)
                    .map(|candidate_ids| {
                        candidate_ids
                            .iter()
                            .filter_map(|id| {
                                self.method_symbols.get(id).map(|c| {
                                    let params: Vec<String> =
                                        c.params.iter().map(|p| p.to_string()).collect();
                                    format!("{}({})", method.name, params.join(", "))
                                })
                            })
                            .collect()
                    })
                    .unwrap_or_default();
                if candidates.is_empty() {
                    let ty = receiver_ty.strip_refs();
                    self.error(msg::unknown_method(&method.name, ty, &suggestion), span);
                    return Type::Unknown;
                }
                self.error(
                    msg::no_matching_overload(&method.name, &arg_desc, &candidates, ""),
                    span,
                );
                Type::Unknown
            }
        }
    }

    /// Why an array or tuple has no Slice methods, or cannot be iterated when
    /// `method` is `None`.
    fn missing_slice_view(&self, ty: &Type, method: Option<&str>) -> Option<String> {
        let sequence = ty.strip_refs();
        if !matches!(sequence, Type::Array { .. } | Type::Tuple(_))
            || self.methods.contains_key(&(self.method_key(sequence), method.unwrap_or("into_iter").to_string()))
        {
            return None;
        }
        let Some(element) = sequence.sequence_element() else {
            return Some(msg::mixed_sequence(sequence, method));
        };
        let view = self.method_key(&Type::Slice { element: Box::new(element.clone()) });
        (!self.methods.keys().any(|(owner, name)| *owner == view && name == "iter"))
            .then(|| msg::slice_view_needs_import(sequence, method))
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

    /// The function type that argument `index` of `receiver_ty.name(...)`
    /// expects, with the receiver's type parameters bound, when every
    /// candidate with `arg_count` arguments agrees on it. A return type that
    /// names a method type parameter (`map`'s `Out`) is left unknown for the
    /// lambda's body to decide. None when no candidate fits or a parameter
    /// type still names an unbound type parameter.
    fn lambda_argument_expectation(
        &self,
        receiver_ty: &Type,
        name: &str,
        index: usize,
        arg_count: usize,
        style: MethodCallStyle,
        chain: Option<&ChainExpectation>,
    ) -> Option<(Type, bool)> {
        let key = (self.method_key(receiver_ty), name.to_string());
        let candidate_ids = self.methods.get(&key)?;
        let owner_ty = Self::method_owner_type(receiver_ty);
        let mut found: Option<(Type, bool)> = None;
        for candidate_id in candidate_ids {
            let Some(candidate) = self.method_symbols.get(candidate_id) else {
                continue;
            };
            let is_instance =
                !matches!(candidate.source_method.method_kind, ast::MethodKind::Static);
            if is_instance != (style == MethodCallStyle::Instance) {
                continue;
            }
            let offset = usize::from(is_instance);
            if candidate.params.len() != arg_count + offset
                || candidate.source_method.parameters.iter().any(|p| p.is_variadic)
            {
                continue;
            }
            let mut mapping = HashMap::default();
            let target_owner = match &candidate.owner {
                Type::Reference { .. } | Type::Pointer { .. } => receiver_ty,
                _ => owner_ty,
            };
            if !self.infer_type_params(
                &candidate.owner,
                target_owner,
                &candidate.type_params,
                &mut mapping,
            ) {
                continue;
            }
            if let Some(chain) = chain {
                self.solve_from_chain(candidate, receiver_ty, chain, &mut mapping);
            }
            let param = self.substitute_self_type(&candidate.params[offset + index], receiver_ty);
            // A parameter typed by a callable-bound type parameter
            // (`F f` with `F{Out(Item)}`) expects its bound's signature (#217).
            let bound_signature = match &param {
                Type::Named { path, generics }
                    if path.len() == 1
                        && generics.is_empty()
                        && candidate.type_params.contains(&path[0]) =>
                {
                    candidate
                        .bounds
                        .iter()
                        .filter(|predicate| predicate.bounded == param)
                        .flat_map(|predicate| predicate.bounds.iter())
                        .find_map(|bound| crate::traits::callable_bound_signature(&bound.trait_ref))
                        .map(Type::from_ast)
                }
                _ => None,
            };
            let from_bound = bound_signature.is_some();
            let param = bound_signature.unwrap_or(param);
            let Type::Function {
                params,
                return_type,
            } = self.substitute_type(&param, &mapping)
            else {
                continue;
            };
            let unbound: Vec<String> = candidate
                .type_params
                .iter()
                .filter(|param| !mapping.contains_key(*param))
                .cloned()
                .collect();
            let mentions_unbound = |ty: &Type| {
                unbound.iter().any(|param| {
                    let mut probe: HashMap<String, Type> = HashMap::default();
                    probe.insert(param.clone(), Type::Unknown);
                    ty.substitute(&probe) != *ty
                })
            };
            if params.iter().any(mentions_unbound) {
                continue;
            }
            let return_type = if mentions_unbound(&return_type) {
                Type::Unknown
            } else {
                *return_type
            };
            let expected = (
                Type::Function {
                    params,
                    return_type: Box::new(return_type),
                },
                from_bound,
            );
            match &found {
                Some(previous) if *previous != expected => return None,
                _ => found = Some(expected),
            }
        }
        found
    }

    /// Binds `candidate`'s own type parameters that the receiver leaves open
    /// (`map`'s `Out`) from what the chain expects: each open parameter
    /// becomes a placeholder, the chained calls' declared result types are
    /// applied to it, and the result is matched against the expected type.
    /// A parameter that cannot be solved stays open for the arguments to
    /// decide; nothing is guessed.
    fn solve_from_chain(
        &self,
        candidate: &MethodSig,
        receiver_ty: &Type,
        chain: &ChainExpectation,
        mapping: &mut HashMap<String, Type>,
    ) {
        let open: Vec<&String> = candidate
            .type_params
            .iter()
            .filter(|param| !mapping.contains_key(*param))
            .collect();
        if open.is_empty() {
            return;
        }
        let mut placeholders: Vec<String> = Vec::new();
        let mut with_placeholders = mapping.clone();
        for param in &open {
            let placeholder = format!("?{param}");
            with_placeholders.insert(
                (*param).clone(),
                Type::Named { path: vec![placeholder.clone()], generics: Vec::new() },
            );
            placeholders.push(placeholder);
        }
        let returned = self.substitute_self_type(&candidate.return_type, receiver_ty);
        let mut result = self.substitute_type(&returned, &with_placeholders);
        for (depth, (name, arg_count, style)) in chain.calls.iter().enumerate() {
            let Some(next) =
                self.chained_result_type(&result, name, *arg_count, *style, depth, &mut placeholders)
            else {
                return;
            };
            result = next;
        }
        let mut solved = HashMap::default();
        if !self.infer_type_params(&result, &chain.expected, &placeholders, &mut solved) {
            return;
        }
        for param in open {
            if let Some(ty) = solved.get(&format!("?{param}"))
                && !ty.contains_unknown()
            {
                mapping.insert(param.clone(), ty.clone());
            }
        }
    }

    /// The declared result type of `receiver_ty.name(..)` with `arg_count`
    /// arguments, when every such candidate agrees on it. The candidate's own
    /// open type parameters become placeholders (pushed to `placeholders`)
    /// that match anything.
    fn chained_result_type(
        &self,
        receiver_ty: &Type,
        name: &str,
        arg_count: usize,
        style: MethodCallStyle,
        depth: usize,
        placeholders: &mut Vec<String>,
    ) -> Option<Type> {
        let key = (self.method_key(receiver_ty), name.to_string());
        let candidate_ids = self.methods.get(&key)?;
        let owner_ty = Self::method_owner_type(receiver_ty);
        let mut found: Option<Type> = None;
        for candidate_id in candidate_ids {
            let candidate = self.method_symbols.get(candidate_id)?;
            let is_instance =
                !matches!(candidate.source_method.method_kind, ast::MethodKind::Static);
            if is_instance != (style == MethodCallStyle::Instance) {
                continue;
            }
            let offset = usize::from(is_instance);
            if candidate.params.len() != arg_count + offset
                || candidate.source_method.parameters.iter().any(|p| p.is_variadic)
            {
                continue;
            }
            let mut mapping = HashMap::default();
            let target_owner = match &candidate.owner {
                Type::Reference { .. } | Type::Pointer { .. } => receiver_ty,
                _ => owner_ty,
            };
            if !self.infer_type_params(
                &candidate.owner,
                target_owner,
                &candidate.type_params,
                &mut mapping,
            ) {
                continue;
            }
            for param in &candidate.type_params {
                if !mapping.contains_key(param) {
                    let placeholder = format!("?{depth}{param}");
                    mapping.insert(
                        param.clone(),
                        Type::Named { path: vec![placeholder.clone()], generics: Vec::new() },
                    );
                    if !placeholders.contains(&placeholder) {
                        placeholders.push(placeholder);
                    }
                }
            }
            let returned = self.substitute_self_type(&candidate.return_type, receiver_ty);
            let result = self.substitute_type(&returned, &mapping);
            match &found {
                Some(previous) if *previous != result => return None,
                _ => found = Some(result),
            }
        }
        found
    }

    fn resolve_method_overload_types(
        &mut self,
        receiver_ty: &Type,
        name: &str,
        arg_types: &[Type],
        arg_exprs: Option<&[ast::Expression]>,
        style: MethodCallStyle,
        expected: Option<&Type>,
        span: Span,
    ) -> Option<Type> {
        let key = (self.method_key(receiver_ty), name.to_string());
        let candidate_ids = self.methods.get(&key).cloned()?;

        let mut matches = Vec::new();
        let mut unmet_bounds = None;
        let owner_ty = Self::method_owner_type(receiver_ty);

        for candidate_id in candidate_ids {
            let Some(candidate) = self.method_symbols.get(&candidate_id).cloned() else {
                continue;
            };
            let is_instance =
                !matches!(candidate.source_method.method_kind, ast::MethodKind::Static);
            if style == MethodCallStyle::Static && is_instance {
                continue;
            }
            if style == MethodCallStyle::Instance && !is_instance {
                continue;
            }

            let mut ok = true;
            let mut score = 0usize;
            let mut mapping = HashMap::default();

            // Try owner type inference — but if the receiver type lacks generic args
            // that correspond to method type params, don't fail: those can be
            // inferred from argument types further below.
            let target_owner = match &candidate.owner {
                Type::Reference { .. } | Type::Pointer { .. } => receiver_ty,
                _ => owner_ty,
            };
            let owner_inferred = self.infer_type_params(
                &candidate.owner,
                target_owner,
                &candidate.type_params,
                &mut mapping,
            );
            if !owner_inferred {
                // If all type params are generic placeholders that could not be matched
                // because the receiver type has fewer generics than the owner type,
                // allow them to be inferred from arguments instead.
                let all_type_params = self.owner_type_param_names(&candidate.owner);
                if all_type_params.is_empty()
                    || !self.infer_type_params(
                        &candidate.owner,
                        target_owner,
                        &all_type_params,
                        &mut mapping,
                    )
                {
                    continue;
                }
            }

            // A bare generic receiver (`Result.ok(x)` with no type args) leaves
            // the owner's type params unmapped. Fill them from the expected
            // type when it names the same generic with concrete args, so
            // `Result<i32, Error> r = Result.ok(x);` infers E from the LHS.
            if mapping.len() < candidate.type_params.len()
                && let Some(Type::Named {
                    path: exp_path,
                    generics: exp_generics,
                }) = expected
                && let Type::Named {
                    path: owner_path,
                    generics: owner_generics,
                } = &candidate.owner
                && owner_path == exp_path
                && owner_generics.len() == exp_generics.len()
            {
                for (owner_param, exp_arg) in owner_generics.iter().zip(exp_generics.iter()) {
                    if let Type::Named {
                        path: param_path, ..
                    } = owner_param
                        && param_path.len() == 1
                        && candidate.type_params.contains(&param_path[0])
                    {
                        mapping.entry(param_path[0].clone()).or_insert_with(|| exp_arg.clone());
                    }
                }
            }

            let has_var_param = candidate
                .source_method
                .parameters
                .iter()
                .any(|p| p.is_variadic);
            if has_var_param {
                let fixed_arg_count = if style == MethodCallStyle::Instance {
                    candidate.params.len().saturating_sub(2)
                } else {
                    candidate.params.len().saturating_sub(1)
                };
                if arg_types.len() < fixed_arg_count {
                    continue;
                }
                if style == MethodCallStyle::Instance {
                    let receiver_param =
                        self.substitute_self_type(&candidate.params[0], receiver_ty);
                    let (infer_expected, infer_found) =
                        Self::receiver_inference(&receiver_param, &candidate.owner, receiver_ty, target_owner);
                    if !self.infer_type_params(
                        infer_expected,
                        infer_found,
                        &candidate.type_params,
                        &mut mapping,
                    ) {
                        ok = false;
                    } else {
                        let substituted = self.substitute_type(&receiver_param, &mapping);
                        if !self.receiver_compatible(&substituted, receiver_ty, &mut score) {
                            ok = false;
                        }
                    }
                }
                if !ok {
                    continue;
                }
                let param_offset = if style == MethodCallStyle::Instance {
                    1
                } else {
                    0
                };
                // Check fixed arguments:
                for (i, param_ty) in candidate.params[param_offset..param_offset + fixed_arg_count]
                    .iter()
                    .enumerate()
                {
                    let param_ty = self.substitute_self_type(param_ty, receiver_ty);
                    let arg_ty = &arg_types[i];
                    let mut matched = false;
                    if let Some(exprs) = arg_exprs
                        && let Some(lit_value) = exprs.get(i).and_then(Self::literal_integer_value)
                        && let Type::Primitive(prim) = &self.substitute_type(&param_ty, &mapping)
                        && Self::integer_prim_range(prim).is_some()
                        && !Self::integer_value_fits(lit_value, prim)
                    {
                        ok = false;
                        break;
                    }
                    let mut inferred_mapping = mapping.clone();
                    if self.infer_type_params(
                        &param_ty,
                        arg_ty,
                        &candidate.type_params,
                        &mut inferred_mapping,
                    ) {
                        let substituted = self.substitute_type(&param_ty, &inferred_mapping);
                        if self.is_assignable(&substituted, arg_ty) {
                            if substituted != *arg_ty {
                                score += 1;
                            }
                            mapping = inferred_mapping;
                            matched = true;
                        } else if self.is_argument_castable(arg_exprs.and_then(|exprs| exprs.get(i)), arg_ty, &substituted) {
                            score += 1;
                            mapping = inferred_mapping;
                            matched = true;
                        }
                    }
                    if !matched {
                        let substituted = self.substitute_type(&param_ty, &mapping);
                        if self.is_assignable(&substituted, arg_ty) {
                            if substituted != *arg_ty {
                                score += 1;
                            }
                            matched = true;
                        } else if self.is_argument_castable(arg_exprs.and_then(|exprs| exprs.get(i)), arg_ty, &substituted) {
                            score += 1;
                            matched = true;
                        }
                    }
                    if !matched {
                        ok = false;
                        break;
                    }
                }
                // Check trailing variadic arguments:
                if ok {
                    let var_elem_ty = candidate.params.last().unwrap();
                    let var_elem_ty = self.substitute_self_type(var_elem_ty, receiver_ty);
                    for i in fixed_arg_count..arg_types.len() {
                        let arg_ty = &arg_types[i];
                        let mut matched = false;
                        if let Some(exprs) = arg_exprs
                            && let Some(lit_value) =
                                exprs.get(i).and_then(Self::literal_integer_value)
                            && let Type::Primitive(prim) =
                                &self.substitute_type(&var_elem_ty, &mapping)
                            && Self::integer_prim_range(prim).is_some()
                            && !Self::integer_value_fits(lit_value, prim)
                        {
                            ok = false;
                            break;
                        }
                        let mut inferred_mapping = mapping.clone();
                        if self.infer_type_params(
                            &var_elem_ty,
                            arg_ty,
                            &candidate.type_params,
                            &mut inferred_mapping,
                        ) {
                            let substituted = self.substitute_type(&var_elem_ty, &inferred_mapping);
                            if self.is_assignable(&substituted, arg_ty) {
                                if substituted != *arg_ty {
                                    score += 1;
                                }
                                mapping = inferred_mapping;
                                matched = true;
                            } else if self.is_argument_castable(arg_exprs.and_then(|exprs| exprs.get(i)), arg_ty, &substituted) {
                                score += 1;
                                mapping = inferred_mapping;
                                matched = true;
                            }
                        }
                        if !matched {
                            let substituted = self.substitute_type(&var_elem_ty, &mapping);
                            if self.is_assignable(&substituted, arg_ty) {
                                if substituted != *arg_ty {
                                    score += 1;
                                }
                                matched = true;
                            } else if self.is_argument_castable(arg_exprs.and_then(|exprs| exprs.get(i)), arg_ty, &substituted) {
                                score += 1;
                                matched = true;
                            }
                        }
                        if !matched {
                            ok = false;
                            break;
                        }
                    }
                }
            } else if style == MethodCallStyle::Instance
                && candidate.params.len() == arg_types.len() + 1
            {
                let receiver_param = self.substitute_self_type(&candidate.params[0], receiver_ty);
                let (infer_expected, infer_found) =
                    Self::receiver_inference(&receiver_param, &candidate.owner, receiver_ty, target_owner);
                if !self.infer_type_params(
                    infer_expected,
                    infer_found,
                    &candidate.type_params,
                    &mut mapping,
                ) {
                    ok = false;
                } else {
                    let substituted = self.substitute_type(&receiver_param, &mapping);
                    if self.receiver_compatible(&substituted, receiver_ty, &mut score) {
                        // ok
                    } else {
                        ok = false;
                    }
                }
            } else if candidate.params.len() != arg_types.len() {
                ok = false;
            }

            if ok && !has_var_param {
                let mut iter = candidate.params.iter();
                if style == MethodCallStyle::Instance
                    && candidate.params.len() == arg_types.len() + 1
                {
                    iter.next();
                }
                for (param_offset, (param_ty, arg_ty)) in iter.zip(arg_types.iter()).enumerate() {
                    let param_ty = self.substitute_self_type(param_ty, receiver_ty);
                    let mut matched = false;

                    // Phase 0: integer literals cannot narrow into a parameter
                    // type they overflow; otherwise the natural-typed arg flows
                    // through the normal assignable/cast matching below.
                    if let Some(exprs) = arg_exprs
                        && let Some(lit_value) = exprs
                            .get(param_offset)
                            .and_then(Self::literal_integer_value)
                        && let Type::Primitive(prim) = &self.substitute_type(&param_ty, &mapping)
                        && Self::integer_prim_range(prim).is_some()
                        && !Self::integer_value_fits(lit_value, prim)
                    {
                        ok = false;
                        break;
                    }

                    // First try with inferred type-parameter mapping.
                    let mut inferred_mapping = mapping.clone();
                    if !matched
                        && self.infer_type_params(
                            &param_ty,
                            arg_ty,
                            &candidate.type_params,
                            &mut inferred_mapping,
                        )
                    {
                        let substituted = self.substitute_type(&param_ty, &inferred_mapping);
                        if self.is_assignable(&substituted, arg_ty) {
                            if substituted != *arg_ty
                                && !matches!(&substituted, Type::Reference { inner, .. } if inner.as_ref() == arg_ty)
                            {
                                score += 1;
                            }
                            mapping = inferred_mapping;
                            matched = true;
                        } else if let Type::Reference {
                            is_mutable: false,
                            inner,
                        } = &substituted
                            && (inner.as_ref() == arg_ty || self.is_assignable(inner, arg_ty))
                        {
                            if inner.as_ref() != arg_ty {
                                score += 1;
                            }
                            mapping = inferred_mapping;
                            matched = true;
                        } else if self.is_argument_castable(arg_exprs.and_then(|exprs| exprs.get(param_offset)), arg_ty, &substituted) {
                            score += 1;
                            mapping = inferred_mapping;
                            matched = true;
                        }
                    }

                    // If inference did not match (e.g., concrete mapped param + numeric literal),
                    // fall back to current mapping and allow implicit cast.
                    if !matched {
                        let substituted = self.substitute_type(&param_ty, &mapping);
                        if self.is_assignable(&substituted, arg_ty) {
                            if substituted != *arg_ty
                                && !matches!(&substituted, Type::Reference { inner, .. } if inner.as_ref() == arg_ty)
                            {
                                score += 1;
                            }
                            matched = true;
                        } else if let Type::Reference {
                            is_mutable: false,
                            inner,
                        } = &substituted
                            && (inner.as_ref() == arg_ty || self.is_assignable(inner, arg_ty))
                        {
                            if inner.as_ref() != arg_ty {
                                score += 1;
                            }
                            matched = true;
                        } else if self.is_argument_castable(arg_exprs.and_then(|exprs| exprs.get(param_offset)), arg_ty, &substituted) {
                            score += 1;
                            matched = true;
                        }
                    }

                    if !matched {
                        ok = false;
                        break;
                    }
                }
            }

            if ok && !self.infer_assoc_bindings(&candidate.bounds, &candidate.type_params, &mut mapping) {
                ok = false;
            }
            if ok {
                if !self.bounds_hold_quietly(&candidate.bounds, &mapping, span) {
                    unmet_bounds.get_or_insert_with(|| (candidate.bounds.clone(), mapping.clone()));
                    continue;
                }
                let return_type = self.substitute_type(&candidate.return_type, &mapping);
                let skip = usize::from(
                    is_instance && (has_var_param || candidate.params.len() == arg_types.len() + 1),
                );
                let rank = Self::initializer_rank(
                    &candidate.params[skip..],
                    arg_exprs.unwrap_or_default(),
                    has_var_param,
                    score,
                );
                matches.push((rank, return_type, mapping, candidate));
            }
        }

        if matches.is_empty() {
            if let Some((bounds, mapping)) = unmet_bounds {
                self.bounds_satisfied(&bounds, &mapping, Some(name), span);
            }
            return None;
        }

        matches.sort_by_key(|(score, _, _, _)| *score);
        let best_score = matches[0].0;
        let best_matches: Vec<_> = matches
            .into_iter()
            .filter(|(score, _, _, _)| *score == best_score)
            .collect();
        if best_matches.len() > 1 {
            let candidates: Vec<String> = best_matches
                .iter()
                .map(|(_, _, _, c)| {
                    let params: Vec<String> = c.params.iter().map(|p| p.to_string()).collect();
                    format!("{}({})", name, params.join(", "))
                })
                .collect();
            self.error(msg::ambiguous_overload(name, &candidates), span);
            return None;
        }

        let (_, return_type, mapping, candidate) = &best_matches[0];
        let lambda_carriers = self.lambda_carrier_parameters(&candidate.params, mapping, return_type);
        self.resolved_callables.insert(
            (span.file, span.start, span.end, span.expansion),
            ResolvedCallable {
                identity: CallableIdentity::from_decl_span(candidate.source_method.name.span, true),
                returns_reference: matches!(return_type, Type::Reference { .. })
                    || lambda_carriers.is_some(),
                returns_mutable: matches!(return_type, Type::Reference { is_mutable: true, .. })
                    || lambda_carriers.as_ref().is_some_and(|(mutable, _)| *mutable),
                reference_parameters: lambda_carriers
                    .as_ref()
                    .map(|(_, indices)| indices.clone())
                    .unwrap_or_else(|| reference_parameter_indices(&candidate.params, false)),
                mutable_parameters: reference_parameter_indices(&candidate.params, true),
                parameters: candidate.params.clone(),
            },
        );
        if style == MethodCallStyle::Instance {
            // A body checked once per instantiation may select a by-value
            // overload in only some of them; any one makes the call a move.
            *self
                .consuming_method_calls
                .entry(((span.file, span.start, span.end, span.expansion), name.to_string()))
                .or_default() |= candidate.source_method.method_kind == ast::MethodKind::InstanceValue;
        }
        self.record_method_monomorph(candidate, mapping, span);
        if let Some(arguments) = arg_exprs {
            let offset = usize::from(style == MethodCallStyle::Instance);
            let parameters: Vec<Type> = candidate.params[offset.min(candidate.params.len())..]
                .iter()
                .map(|parameter| {
                    self.substitute_type(&self.substitute_self_type(parameter, receiver_ty), mapping)
                })
                .collect();
            let variadic_element = candidate
                .source_method
                .parameters
                .iter()
                .any(|p| p.is_variadic)
                .then(|| parameters.last())
                .flatten();
            record_contextual_literal_types(arguments, &parameters, variadic_element);
        }
        if !self.lambdas.frames.is_empty() {
            let offset = usize::from(style == MethodCallStyle::Instance);
            if offset != 0 && let Some(parameter) = candidate.params.first() {
                let parameter = self.substitute_type(&self.substitute_self_type(parameter, receiver_ty), mapping);
                self.capture_method_receiver(span, &parameter);
            }
            if let Some(arguments) = arg_exprs {
                let parameters = &candidate.params[offset.min(candidate.params.len())..];
                // Trailing variadic arguments all take the variadic element type.
                let variadic = candidate
                    .source_method
                    .parameters
                    .iter()
                    .any(|p| p.is_variadic)
                    .then(|| parameters.last())
                    .flatten();
                for (index, argument) in arguments.iter().enumerate() {
                    let Some(parameter) = parameters.get(index).or(variadic) else {
                        break;
                    };
                    let parameter = self.substitute_type(&self.substitute_self_type(parameter, receiver_ty), mapping);
                    self.capture_argument(argument, &parameter);
                }
            }
        }
        Some(return_type.clone())
    }

    /// A reference to a number, `char` or `bool` reads as its value in an
    /// arithmetic, bitwise or comparison operator (`x % 2` for `&i64 x`).
    /// Codegen loads it the same way (`auto_deref_operand`).
    fn deref_primitive_operand(&self, ty: Type) -> Type {
        match ty {
            Type::Reference { inner, .. } if Self::is_operator_primitive(&inner) => *inner,
            other => other,
        }
    }

    fn is_operator_primitive(ty: &Type) -> bool {
        matches!(ty, Type::Primitive(p) if !matches!(p, ast::PrimitiveType::Str | ast::PrimitiveType::Void))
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
        for item in &program.items {
            match &item.kind {
                ast::ItemKind::Function(func) => {
                    let is_var = func.is_variadic || func.parameters.iter().any(|p| p.is_variadic);
                    self.collect_function_item(func, is_var, table);
                }
                ast::ItemKind::ExternFunction(func) => {
                    let stub = ast::FunctionItem {
                        name: func.name.clone(),
                        generics: None,
                        is_variadic: func.signature.is_variadic,
                        parameters: func.signature.parameters.clone(),
                        return_type: func.signature.return_type.clone(),
                        body: ast::Block {
                            statements: Vec::new(),
                            span: func.name.span,
                        },
                    };
                    self.collect_function_item(&stub, func.signature.is_variadic, table);
                }
                ast::ItemKind::ExternBlock(block) => {
                    for func in &block.functions {
                        let stub = ast::FunctionItem {
                            name: func.name.clone(),
                            generics: None,
                            is_variadic: func.signature.is_variadic,
                            parameters: func.signature.parameters.clone(),
                            return_type: func.signature.return_type.clone(),
                            body: ast::Block {
                                statements: Vec::new(),
                                span: func.name.span,
                            },
                        };
                        self.collect_function_item(&stub, func.signature.is_variadic, table);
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
            match &item.kind {
                ast::ItemKind::ExternVariable(var) => {
                    let symbol_key = format!("extern_var::{}", var.name.name);
                    table.intern_symbol(
                        symbol_key,
                        SymbolKind::ExternVariable,
                        Some(var.name.span),
                        CompilerPhase::TypeCheck,
                    );
                    self.extern_variables
                        .insert(var.name.name.clone(), Type::from_ast(&var.var_type));
                }
                ast::ItemKind::ExternBlock(block) => {
                    for var in &block.variables {
                        let symbol_key = format!("extern_var::{}", var.name.name);
                        table.intern_symbol(
                            symbol_key,
                            SymbolKind::ExternVariable,
                            Some(var.name.span),
                            CompilerPhase::TypeCheck,
                        );
                        self.extern_variables
                            .insert(var.name.name.clone(), Type::from_ast(&var.var_type));
                    }
                }
                _ => {}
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
            table.intern_symbol(
                symbol_key,
                SymbolKind::GlobalVariable,
                Some(var.name.span),
                CompilerPhase::TypeCheck,
            );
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
            if let Some(part) = Self::non_constant_part(program, init, integral) {
                self.error(msg::global_initializer_not_constant(), part.span);
            }
            let init_type = self.check_expr(init, Some(&declared));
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
        table: &mut CompilerSymbolTable,
    ) {
        let mut type_params = Vec::new();
        if let Some(generics) = &func.generics {
            for param in &generics.params {
                if let ast::GenericParam::Type(type_param) = param {
                    type_params.push(type_param.name.name.clone());
                }
            }
        }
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
        let symbol_key = self.function_symbol_key(func, is_variadic);
        let symbol_id = table.intern_symbol(
            symbol_key.clone(),
            SymbolKind::Function,
            Some(func.name.span),
            CompilerPhase::TypeCheck,
        );
        debug_assert_eq!(table.symbol_id(&symbol_key), Some(symbol_id));
        debug_assert_eq!(table.symbol_key(symbol_id), Some(symbol_key.as_str()));
        self.function_symbols
            .entry(symbol_id)
            .or_insert_with(|| FunctionSig {
                params,
                return_type,
                type_params,
                bounds,
                source: std::sync::Arc::new(func.clone()),
                is_variadic,
                is_imported: false,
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
        if let Some(expected_ty) = expected
            && self.literal_matches_expected(literal, expected_ty)
        {
            return expected_ty.clone();
        }

        match literal {
            ast::Literal::Integer(_) => unreachable!("handled above"),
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
                    let shown = if negated {
                        format!("-{magnitude}")
                    } else {
                        format!("{magnitude}")
                    };
                    self.error(
                        format!("integer literal {shown} does not fit in type {expected_ty}"),
                        *span,
                    );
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
                    let shown = if negated {
                        format!("-{magnitude}")
                    } else {
                        format!("{magnitude}")
                    };
                    self.error(
                        format!("integer literal {shown} does not fit in type {expected_ty}"),
                        *span,
                    );
                }
                return expected_ty.clone();
            }
            // A mismatch such as `str s = 2` names the literal's own type.
            return Type::Primitive(Self::literal_natural_type(magnitude as i128));
        }
        Type::Primitive(ast::PrimitiveType::I128)
    }

    /// Inclusive maximum for an unsigned integer primitive, or None.
    fn unsigned_prim_max(prim: &ast::PrimitiveType) -> Option<u128> {
        Some(match prim {
            ast::PrimitiveType::U8 => u8::MAX as u128,
            ast::PrimitiveType::U16 => u16::MAX as u128,
            ast::PrimitiveType::U32 => u32::MAX as u128,
            ast::PrimitiveType::U64 => u64::MAX as u128,
            ast::PrimitiveType::U128 => u128::MAX,
            _ => return None,
        })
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
        Some(match prim {
            ast::PrimitiveType::I8 => (i8::MIN as i128, i8::MAX as i128),
            ast::PrimitiveType::I16 => (i16::MIN as i128, i16::MAX as i128),
            ast::PrimitiveType::I32 => (i32::MIN as i128, i32::MAX as i128),
            ast::PrimitiveType::I64 => (i64::MIN as i128, i64::MAX as i128),
            ast::PrimitiveType::I128 => (i128::MIN, i128::MAX),
            _ => return None,
        })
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

    /// Extract the effective integer value of a literal expression, honoring
    /// unary +/- (so `-128` yields -128, not 128).
    pub(crate) fn literal_integer_value(expr: &ast::Expression) -> Option<i128> {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Literal(ast::Literal::Integer(n)) => Some(*n),
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::Minus,
                operand,
            } => match operand.kind.as_ref() {
                ast::ExpressionKind::Literal(ast::Literal::Integer(n)) => n.checked_neg(),
                _ => None,
            },
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::Plus,
                operand,
            } => match operand.kind.as_ref() {
                ast::ExpressionKind::Literal(ast::Literal::Integer(n)) => Some(*n),
                _ => None,
            },
            _ => None,
        }
    }

    /// True when an integer magnitude is exactly representable with a
    /// `mantissa`-bit significand. Trailing zero bits go to the exponent, so
    /// 2^25 fits f32 while 2^24 + 1 does not (#214).
    fn magnitude_fits_mantissa(magnitude: u128, mantissa: u32) -> bool {
        if magnitude == 0 {
            return true;
        }
        128 - magnitude.leading_zeros() - magnitude.trailing_zeros() <= mantissa
    }

    /// Every value a literal-only integer expression (`200 + 100`,
    /// `-(1 << 8)`, `(flag ? 200 : 1) + 100`) can take, one per `?:` branch
    /// combination that has one. None when it is not one; `Some(Err(Overflow))`
    /// when a value leaves the u128 magnitude range; `Some(Err(TooManyBranches))`
    /// when it has more branch combinations than are checked (#214). `prim`
    /// is the type it computes in, which `~v` needs.
    fn const_literal_values(
        expr: &ast::Expression,
        prim: Option<&ast::PrimitiveType>,
    ) -> Option<Result<Vec<ConstInt>, ConstFoldError>> {
        let mut values = Vec::new();
        let mut choices: u64 = 0;
        let mut limit: u64 = 1;
        while choices < limit {
            let mut ternaries = 0u32;
            let value = Self::const_literal_eval(expr, prim, choices, &mut ternaries)?;
            match value {
                Ok(value) => values.push(value),
                Err(ConstStop::Overflow) => return Some(Err(ConstFoldError::Overflow)),
                // `~300` for a u8: the operand is the value that misfits.
                Err(ConstStop::Misfit(value)) => values.push(value),
                // `200 / (flag ? 1 : 0) + 100` has no value when flag is
                // false, but still reaches 300 when it is true.
                Err(ConstStop::Undefined) => {}
            }
            if ternaries >= 64 || (1u64 << ternaries) > CONST_MAX_CHOICES {
                return Some(Err(ConstFoldError::TooManyBranches));
            }
            limit = limit.max(1u64 << ternaries);
            choices += 1;
        }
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

    /// Folds a literal-only integer expression exactly, taking at each `?:`
    /// with a non-literal condition the branch bit `choices` holds for it
    /// (numbered in visiting order through `ternaries`). None when it is not
    /// one; `Some(Err(Overflow))` when the value leaves the u128 magnitude
    /// range; `Some(Err(Misfit(v)))` when a `~v` operand does not fit
    /// `prim`; `Some(Err(Undefined))`
    /// when this combination has no value (a division by zero).
    fn const_literal_eval(
        expr: &ast::Expression,
        prim: Option<&ast::PrimitiveType>,
        choices: u64,
        ternaries: &mut u32,
    ) -> Option<Result<ConstInt, ConstStop>> {
        use ast::BinaryOperator as B;
        match expr.kind.as_ref() {
            // Magnitudes above i128::MAX are stored wrapped; the bits are the
            // magnitude.
            ast::ExpressionKind::Literal(ast::Literal::Integer(n)) => {
                Some(Ok(ConstInt::new(false, *n as u128)))
            }
            // A char literal is its code point.
            ast::ExpressionKind::Literal(ast::Literal::Char(value)) => {
                Some(Ok(ConstInt::new(false, u128::from(u32::from(*value)))))
            }
            // `@size`/`@align` have no value until layout; the other `?:`
            // selections are still checked.
            ast::ExpressionKind::MacroCall { .. } if Self::is_layout_macro(expr) => {
                Some(Err(ConstStop::Undefined))
            }
            ast::ExpressionKind::Ternary { condition, then_expr, else_expr } => {
                let take_then = match condition.kind.as_ref() {
                    ast::ExpressionKind::Literal(ast::Literal::Bool(b)) => *b,
                    _ => {
                        let index = *ternaries;
                        *ternaries += 1;
                        index < 64 && (choices >> index) & 1 == 1
                    }
                };
                let branch = if take_then { then_expr } else { else_expr };
                Self::const_literal_eval(branch, prim, choices, ternaries)
            }
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::Minus,
                operand,
            } => Some(Self::const_literal_eval(operand, prim, choices, ternaries)?.map(ConstInt::negate)),
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::Plus,
                operand,
            } => Self::const_literal_eval(operand, prim, choices, ternaries),
            // `~v` flips the bits of v in the destination type, so v must
            // fit it: `u8 m = ~0x0F` is 0xF0, while `~300` has no u8 value.
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::BitwiseNot,
                operand,
            } => {
                let prim = prim.filter(|p| Self::integer_layout(p).is_some())?;
                let value = Self::const_literal_eval(operand, Some(prim), choices, ternaries)?;
                Some(value.and_then(|v| Self::const_bitwise_not(prim, v).ok_or(ConstStop::Misfit(v))))
            }
            ast::ExpressionKind::Binary { left, operator, right } => {
                let l = Self::const_literal_eval(left, prim, choices, ternaries)?;
                let r = Self::const_literal_eval(right, prim, choices, ternaries)?;
                let (l, r) = match (l, r) {
                    (Ok(l), Ok(r)) => (l, r),
                    (Err(ConstStop::Overflow), _) | (_, Err(ConstStop::Overflow)) => {
                        return Some(Err(ConstStop::Overflow));
                    }
                    (Err(misfit @ ConstStop::Misfit(_)), _) | (_, Err(misfit @ ConstStop::Misfit(_))) => {
                        return Some(Err(misfit));
                    }
                    _ => return Some(Err(ConstStop::Undefined)),
                };
                let value = match operator {
                    B::Add => l.add(r),
                    B::Subtract => l.add(r.negate()),
                    B::Multiply => l.mag.checked_mul(r.mag).map(|mag| ConstInt::new(l.neg != r.neg, mag)),
                    // Division by zero is not a value; leave it to codegen.
                    B::Divide | B::Modulo if r.mag == 0 => return Some(Err(ConstStop::Undefined)),
                    // Both truncate toward zero; a remainder takes the
                    // dividend's sign.
                    B::Divide => Some(ConstInt::new(l.neg != r.neg, l.mag / r.mag)),
                    B::Modulo => Some(ConstInt::new(l.neg, l.mag % r.mag)),
                    B::LeftShift if r.neg => return Some(Err(ConstStop::Undefined)),
                    B::LeftShift if l.mag == 0 => Some(l),
                    B::LeftShift => u32::try_from(r.mag)
                        .ok()
                        .filter(|shift| *shift < 128 && l.mag.leading_zeros() >= *shift)
                        .map(|shift| ConstInt::new(l.neg, l.mag << shift)),
                    B::RightShift if r.neg => return Some(Err(ConstStop::Undefined)),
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
                            // A negative operand works in two's complement,
                            // which i128 holds for every integer type's values.
                            match (l.to_i128(), r.to_i128()) {
                                (Some(a), Some(b)) => {
                                    Some(ConstInt::from_i128(apply(a as u128, b as u128) as i128))
                                }
                                _ => None,
                            }
                        }
                    }
                    _ => return None,
                };
                Some(value.ok_or(ConstStop::Overflow))
            }
            _ => None,
        }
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
        match Self::const_literal_values(expr, Some(prim)) {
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
    /// `i32`, or `i64` when a value it computes needs that. `None` when it
    /// needs more, or is another kind of expression.
    fn natural_literal_type(expr: &ast::Expression) -> Option<ast::PrimitiveType> {
        if !Self::is_integer_literal_tree(expr) {
            return None;
        }
        [ast::PrimitiveType::I32, ast::PrimitiveType::I64]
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

    /// Natural type of an integer literal, `None` for any other expression.
    pub(crate) fn integer_literal_type(expr: &ast::Expression) -> Option<ast::PrimitiveType> {
        Self::literal_integer_value(expr).map(Self::literal_natural_type)
    }

    /// Type-check an expression, and record the natural width of integer
    /// literals on them, so overload and generic-parameter resolution sees the
    /// literal's intrinsic type.
    fn check_expr_with_literal_naturals(&mut self, expr: &ast::Expression) -> Type {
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
        self.check_expr(expr, None)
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
        }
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
            for predicate in &where_clause.predicates {
                if let ast::WherePredicate::Type {
                    bounded_type,
                    bounds: preds,
                } = predicate
                {
                    bounds.push(TypeBoundPredicate {
                        bounded: Type::from_ast(bounded_type),
                        bounds: preds.clone(),
                    });
                }
            }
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
            for bound in &predicate.bounds {
                // A callable bound's signature names type parameters only it
                // decides (`Out` in `map<Out, F{Out(Item)}>`): they come from
                // the call signature of the type `F` is mapped to (#217).
                if let Some(signature) = crate::traits::callable_bound_signature(&bound.trait_ref) {
                    let bounded = predicate.bounded.substitute(mapping);
                    let Some((found, _)) = self.callable_signature(&bounded) else {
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
                let bounded = predicate.bounded.substitute(mapping);
                if !self.is_concrete_type(&bounded) {
                    continue;
                }
                let Some(trait_name) = bound.trait_ref.path.last() else {
                    continue;
                };
                for (name, value) in &bound.trait_ref.assoc_bindings {
                    let Some(found) = self.impl_associated_type(&trait_name.name, &bounded, &name.name)
                    else {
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
            let parameter = match &bounded {
                Type::Named { path, generics } if path.len() == 1 && generics.is_empty() => {
                    Some(path[0].clone()).filter(|name| self.current_bounds.contains_key(name))
                }
                _ => None,
            };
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
                if let Some(parameter) = &parameter {
                    if !self.has_trait_impl(&trait_name, &bounded, &args, 0) {
                        let required = match args.first() {
                            Some(signature) if trait_name == crate::traits::BUILTIN_CALLABLE => {
                                signature.to_string()
                            }
                            _ => msg::bound_text(&trait_name, &args),
                        };
                        let reason = msg::required_bound(callee, &predicate.bounded);
                        self.error(msg::parameter_lacks_bound(parameter, &required, &reason), span);
                        ok = false;
                    }
                    continue;
                }
                let has_impl = self.has_trait_impl(&trait_name, &bounded, &args, 0);
                if !has_impl && trait_name == crate::traits::BUILTIN_CALLABLE {
                    let bound = args.first().cloned().unwrap_or(Type::Unknown);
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
                    let required = msg::bound_text(&trait_name, &args);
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
                self.lambda_borrows_in(&self.substitute_type(param, mapping)).is_some()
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
            type_params: candidate.type_params.clone(),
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

    fn dedup_type_params(&self, params: Vec<String>) -> Vec<String> {
        let mut seen = HashSet::default();
        let mut out = Vec::new();
        for param in params {
            if seen.insert(param.clone()) {
                out.push(param);
            }
        }
        out
    }

    fn is_concrete_type(&self, ty: &Type) -> bool {
        match ty {
            Type::Named { path, generics } => {
                if path.len() == 1 && !self.known_types.contains_key(&path[0]) {
                    return false;
                }
                generics.iter().all(|inner| self.is_concrete_type(inner))
            }
            Type::Reference { inner, .. } | Type::Pointer { inner, .. } => {
                self.is_concrete_type(inner)
            }
            Type::Slice { element } => self.is_concrete_type(element),
            Type::Task(inner) => self.is_concrete_type(inner),
            Type::Array { element, .. } => self.is_concrete_type(element),
            Type::Optional { inner } => self.is_concrete_type(inner),
            Type::Tuple(items) => items.iter().all(|inner| self.is_concrete_type(inner)),
            Type::Function {
                params,
                return_type,
            } => {
                params.iter().all(|inner| self.is_concrete_type(inner))
                    && self.is_concrete_type(return_type)
            }
            Type::Primitive(_) | Type::Unit | Type::Never => true,
            Type::Unknown => false,
        }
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
            _ => self.is_assignable(expected, found),
        }
    }

    fn is_assignable(&self, expected: &Type, found: &Type) -> bool {
        if expected == found || Self::void_compatible(expected, found) {
            return true;
        }

        if let Type::Slice { element } = expected {
            if self.can_coerce_to_slice(found, element) {
                return true;
            }
        }
        if let Type::Reference {
            is_mutable: false,
            inner,
        }
        | Type::Pointer {
            is_mutable: false,
            inner,
            ..
        } = expected
        {
            if let Type::Slice { element } = inner.as_ref() {
                if self.can_coerce_to_slice(found, element) {
                    return true;
                }
            }
        }
        if let Type::Pointer { inner: e_inner, .. } | Type::Reference { inner: e_inner, .. } =
            expected
        {
            if let Type::Array {
                element: f_elem, ..
            } = found
            {
                if e_inner == f_elem || self.is_assignable(e_inner, f_elem) {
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

        match (expected, found) {
            (Type::Array { element, size }, Type::Array { element: other, size: len }) => {
                size == len && self.infer_type_params(element, other, type_params, mapping)
            }
            (Type::Primitive(_), _) | (Type::Unit, _) => {
                expected == found || Self::void_compatible(expected, found)
            }
            (
                Type::Pointer {
                    is_mutable,
                    is_volatile: _,
                    inner,
                },
                Type::Primitive(ast::PrimitiveType::Str),
            ) => {
                if *is_mutable {
                    return false;
                }
                Self::is_byte_element(inner.as_ref())
            }
            (
                Type::Named { path, generics },
                Type::Named {
                    path: found_path,
                    generics: found_generics,
                },
            ) => {
                if path != found_path {
                    return false;
                }
                // If the expected type has generic arguments but the found type
                // does not, allow the mismatch when the missing generics are
                // all type-parameter references (they'll be inferred from
                // argument types instead).
                if generics.len() != found_generics.len() {
                    if found_generics.is_empty() && generics.iter().all(|g| {
                        matches!(g, Type::Named { path, generics: gs } if path.len() == 1 && gs.is_empty() && type_params.contains(&path[0]))
                    }) {
                        return true;
                    }
                    return false;
                }
                for (exp, got) in generics.iter().zip(found_generics.iter()) {
                    if !self.infer_type_params(exp, got, type_params, mapping) {
                        return false;
                    }
                }
                true
            }
            (
                Type::Reference { is_mutable, inner },
                Type::Reference {
                    is_mutable: found_mut,
                    inner: found_inner,
                },
            ) => {
                // Mutable references coerce to immutable ones.
                (!*is_mutable || *found_mut)
                    && self.infer_type_params(inner, found_inner, type_params, mapping)
            }
            (
                Type::Reference { inner, .. },
                Type::Pointer {
                    inner: found_inner, ..
                },
            ) => {
                // Address-of always adds a Pointer layer, so a Pointer-typed
                // argument whose pointee is itself a reference (e.g. `&mut r`
                // where r: &mut T) must dereference through before binding:
                // the variable denotes the referent T, not the pointer slot.
                match found_inner.as_ref() {
                    Type::Reference { inner: deref, .. } => {
                        self.infer_type_params(inner, deref, type_params, mapping)
                    }
                    _ => self.infer_type_params(inner, found_inner, type_params, mapping),
                }
            }
            (
                Type::Pointer { inner, .. },
                Type::Reference {
                    inner: found_inner, ..
                },
            ) => self.infer_type_params(inner, found_inner, type_params, mapping),
            (
                Type::Pointer {
                    is_mutable,
                    is_volatile,
                    inner,
                },
                Type::Pointer {
                    is_mutable: found_mut,
                    is_volatile: found_volatile,
                    inner: found_inner,
                },
            ) => {
                is_mutable == found_mut
                    && is_volatile == found_volatile
                    && self.infer_type_params(inner, found_inner, type_params, mapping)
            }
            (
                Type::Slice { element },
                Type::Slice {
                    element: found_elem,
                },
            ) => self.infer_type_params(element, found_elem, type_params, mapping),
            (Type::Slice { element }, Type::Named { path, generics })
                if path.last().map(|s| s.as_str()) == Some("Vec") && generics.len() == 1 =>
            {
                self.infer_type_params(element, &generics[0], type_params, mapping)
            }
            (
                Type::Slice { element },
                Type::Array {
                    element: found_elem,
                    ..
                },
            ) => self.infer_type_params(element, found_elem, type_params, mapping),
            (Type::Slice { .. }, Type::Reference { inner, .. } | Type::Pointer { inner, .. }) => {
                self.infer_type_params(expected, inner, type_params, mapping)
            }
            (Type::Reference { inner, .. }, found)
                if matches!(inner.as_ref(), Type::Slice { .. }) =>
            {
                self.infer_type_params(inner, found, type_params, mapping)
            }
            (
                Type::Pointer { inner, .. } | Type::Reference { inner, .. },
                Type::Array {
                    element: f_elem, ..
                },
            ) => self.infer_type_params(inner, f_elem, type_params, mapping),
            (Type::Optional { inner }, Type::Optional { inner: found_inner }) => {
                self.infer_type_params(inner, found_inner, type_params, mapping)
            }
            (Type::Tuple(items), Type::Tuple(found_items)) => {
                if items.len() != found_items.len() {
                    return false;
                }
                for (exp, got) in items.iter().zip(found_items.iter()) {
                    if !self.infer_type_params(exp, got, type_params, mapping) {
                        return false;
                    }
                }
                true
            }
            (
                Type::Function {
                    params,
                    return_type,
                },
                Type::Function {
                    params: found_params,
                    return_type: found_return,
                },
            ) => {
                if params.len() != found_params.len() {
                    return false;
                }
                for (exp, got) in params.iter().zip(found_params.iter()) {
                    if !self.infer_type_params(exp, got, type_params, mapping) {
                        return false;
                    }
                }
                self.infer_type_params(return_type, found_return, type_params, mapping)
            }
            (Type::Unknown, _) => true,
            _ => false,
        }
    }

    fn substitute_type(&self, ty: &Type, mapping: &HashMap<String, Type>) -> Type {
        ty.substitute(mapping)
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
        let is_type_param = |ty: &Type| {
            matches!(ty, Type::Named { path, generics }
                if generics.is_empty() && path.len() == 1
                    && self.current_type_params.contains(&path[0]))
        };
        if is_type_param(from) || is_type_param(to) {
            return true;
        }
        if Self::is_void_like(from) || Self::is_void_like(to) {
            return Self::void_compatible(from, to);
        }
        let from_ok = self.is_primitive_type(from)
            || matches!(
                from,
                Type::Pointer { .. }
                    | Type::Reference { .. }
                    | Type::Function { .. }
                    | Type::Array { .. }
            );
        let to_ok = self.is_primitive_type(to)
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
        if self.is_primitive_type(from) && self.is_primitive_type(to) {
            return true;
        }
        self.casts
            .contains_key(&(self.method_key(from), self.method_key(to)))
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

        // Recursively validate every concrete element and uniform type in a
        // lowered `#[kernel]` argument block after generic specialization.
        if id.name.starts_with("__kernel_entry_")
            && let Some(first_arg) = arguments.first()
            && let Some(ast_ty) = first_arg.ty.get()
        {
            let args_ty = Type::from_ast(&ast_ty);
            if let Type::Named { path, generics } = &args_ty
                && let Some(struct_name) = path.last()
                && let Some(def) = self.struct_defs.get(struct_name).cloned()
            {
                let mut mapping = HashMap::default();
                for (param, arg) in def.type_params.iter().zip(generics.iter()) {
                    mapping.insert(param.clone(), arg.clone());
                }
                for (field_name, field_ty) in &def.fields {
                    if field_name == "__agk_grid" {
                        continue;
                    }
                    let concrete_field = if mapping.is_empty() {
                        field_ty.clone()
                    } else {
                        self.substitute_type(field_ty, &mapping)
                    };
                    let check_ty = if field_name.starts_with("__agk_in_")
                        || field_name.starts_with("__agk_out_")
                    {
                        match self.extract_kernel_view_element(&concrete_field) {
                            Some(elem) => elem,
                            None => {
                                self.error(
                                    "#[kernel] view parameter did not resolve to Input<T, D> or Output<T, D>",
                                    span,
                                );
                                continue;
                            }
                        }
                    } else {
                        // Uniform parameter: validate the type directly without
                        // ever mistaking a user struct for a kernel view.
                        concrete_field
                    };
                    let mut visiting = Vec::new();
                    if let Err(reason) =
                        self.check_kernel_data_type(&check_ty, &mut visiting, 0)
                    {
                        self.error(
                            format!("#[kernel] invalid element or uniform type: {reason}"),
                            span,
                        );
                    }
                }
            }
        }
    }

    fn extract_kernel_view_element(&self, ty: &Type) -> Option<Type> {
        let Type::Named { path, generics } = ty else {
            return None;
        };
        let name = path.last()?;
        let is_view = name == "Input"
            || name == "Output"
            || name.starts_with("Input__const_")
            || name.starts_with("Output__const_");
        if !is_view {
            return None;
        }
        let def = self.struct_defs.get(name)?;
        let mut mapping = HashMap::default();
        for (param, arg) in def.type_params.iter().zip(generics.iter()) {
            mapping.insert(param.clone(), arg.clone());
        }
        let data_ty = def.fields.get("data")?;
        let resolved = if mapping.is_empty() {
            data_ty.clone()
        } else {
            self.substitute_type(data_ty, &mapping)
        };
        match resolved {
            Type::Pointer { inner, .. } => Some(*inner),
            _ => None,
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
            Type::Never | Type::Unknown => Ok(()),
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
                let res = if let Some(def) = self.struct_defs.get(name) {
                    let mut mapping = HashMap::default();
                    for (param, arg) in def.type_params.iter().zip(generics.iter()) {
                        mapping.insert(param.clone(), arg.clone());
                    }
                    let mut out = Ok(());
                    for (fname, fty) in &def.fields {
                        let resolved = if mapping.is_empty() {
                            fty.clone()
                        } else {
                            self.substitute_type(fty, &mapping)
                        };
                        if let Err(reason) =
                            self.check_kernel_data_type(&resolved, visiting, depth + 1)
                        {
                            out = Err(format!("field '{name}.{fname}': {reason}"));
                            break;
                        }
                    }
                    out
                } else if let Some(def) = self.enum_defs.get(name) {
                    let mut mapping = HashMap::default();
                    for (param, arg) in def.type_params.iter().zip(generics.iter()) {
                        mapping.insert(param.clone(), arg.clone());
                    }
                    let mut out = Ok(());
                    'outer: for (vname, variant) in &def.variants {
                        for payload in &variant.payload {
                            let pty = Type::from_ast(payload);
                            let resolved = if mapping.is_empty() {
                                pty
                            } else {
                                self.substitute_type(&pty, &mapping)
                            };
                            if let Err(reason) =
                                self.check_kernel_data_type(&resolved, visiting, depth + 1)
                            {
                                out = Err(format!("variant '{name}.{vname}': {reason}"));
                                break 'outer;
                            }
                        }
                    }
                    out
                } else {
                    Err(format!(
                        "type '{}' has no visible struct or enum definition and cannot be verified as pointer-free kernel data",
                        name
                    ))
                };
                visiting.pop();
                res
            }
        }
    }

    pub(crate) fn size_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        if args.len() != 1 {
            self.error(msg::size_exactly_one(), expr.span);
            return Type::Unknown;
        }
        let inner_expr = match args.first() {
            Some(ast::MacroArg::Expression(e)) => e,
            _ => {
                self.error(msg::size_expression(), expr.span);
                return Type::Unknown;
            }
        };
        let sized_ty = self.resolve_type_name(inner_expr);
        let sized_ty = match sized_ty {
            Some(ty) => ty,
            None => {
                // Could be a generic type parameter — defer to codegen
                if matches!(inner_expr.kind.as_ref(), ast::ExpressionKind::Identifier(_)) {
                    return Type::Primitive(ast::PrimitiveType::I64);
                }
                self.error(
                    "cannot determine size: argument is not a known type name or variable"
                        .to_string(),
                    expr.span,
                );
                return Type::Unknown;
            }
        };
        let layout = self.type_ctx.layout_of(&sized_ty);
        if layout.size.is_some() {
            Type::Primitive(ast::PrimitiveType::I64)
        } else if matches!(&sized_ty, Type::Named { .. }) {
            // Generic type param like T — will be resolved during monomorphization
            Type::Primitive(ast::PrimitiveType::I64)
        } else {
            self.error(
                format!("cannot determine size of type {}", sized_ty),
                expr.span,
            );
            Type::Unknown
        }
    }

    pub(crate) fn align_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        if args.len() != 1 {
            self.error(msg::align_exactly_one(), expr.span);
            return Type::Unknown;
        }
        let inner_expr = match args.first() {
            Some(ast::MacroArg::Expression(e)) => e,
            _ => {
                self.error(msg::align_expression(), expr.span);
                return Type::Unknown;
            }
        };
        let aligned_ty = self.resolve_type_name(inner_expr);
        let aligned_ty = match aligned_ty {
            Some(ty) => ty,
            None => {
                // Could be a generic type parameter — defer to codegen
                if matches!(inner_expr.kind.as_ref(), ast::ExpressionKind::Identifier(_)) {
                    return Type::Primitive(ast::PrimitiveType::I64);
                }
                self.error(
                    "cannot determine alignment: argument is not a known type name or variable"
                        .to_string(),
                    expr.span,
                );
                return Type::Unknown;
            }
        };
        let layout = self.type_ctx.layout_of(&aligned_ty);
        if layout.align.is_some() {
            Type::Primitive(ast::PrimitiveType::I64)
        } else if matches!(&aligned_ty, Type::Named { .. }) {
            // Generic type param like T — will be resolved during monomorphization
            Type::Primitive(ast::PrimitiveType::I64)
        } else {
            self.error(
                format!("cannot determine alignment of type {}", aligned_ty),
                expr.span,
            );
            Type::Unknown
        }
    }

    pub(crate) fn hash_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        if args.len() != 1 {
            self.error(msg::hash_exactly_one(), expr.span);
            return Type::Unknown;
        }
        let Some(ast::MacroArg::Expression(inner_expr)) = args.first() else {
            self.error(msg::hash_expression(), expr.span);
            return Type::Unknown;
        };
        // Type-check the inner expression (emits errors if invalid, returns type)
        let _ = self.check_expr(inner_expr, None);
        // @hash always returns i64
        Type::Primitive(ast::PrimitiveType::I64)
    }

    pub(crate) fn memcpy_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        if args.len() != 3 {
            self.error(msg::memcpy_expects_three(), expr.span);
            return Type::Unknown;
        }
        // dst
        if let ast::MacroArg::Expression(e) = &args[0] {
            self.check_expr(e, None);
        }
        // src
        if let ast::MacroArg::Expression(e) = &args[1] {
            self.check_expr(e, None);
        }
        // len
        if let ast::MacroArg::Expression(e) = &args[2] {
            self.check_expr(e, None);
        }
        // Returns the destination pointer (u8*)
        Type::Pointer {
            is_mutable: true,
            is_volatile: false,
            inner: Box::new(Type::Primitive(ast::PrimitiveType::U8)),
        }
    }

    pub(crate) fn memset_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        if args.len() != 3 {
            self.error(msg::memset_expects_three(), expr.span);
            return Type::Unknown;
        }
        // dst
        if let ast::MacroArg::Expression(e) = &args[0] {
            self.check_expr(e, None);
        }
        // value
        if let ast::MacroArg::Expression(e) = &args[1] {
            self.check_expr(e, None);
        }
        // len
        if let ast::MacroArg::Expression(e) = &args[2] {
            self.check_expr(e, None);
        }
        Type::Pointer {
            is_mutable: true,
            is_volatile: false,
            inner: Box::new(Type::Primitive(ast::PrimitiveType::U8)),
        }
    }

    pub(crate) fn memmove_typeck(
        &mut self,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        if args.len() != 3 {
            self.error(msg::memmove_expects_three(), expr.span);
            return Type::Unknown;
        }
        // dst
        if let ast::MacroArg::Expression(e) = &args[0] {
            self.check_expr(e, None);
        }
        // src
        if let ast::MacroArg::Expression(e) = &args[1] {
            self.check_expr(e, None);
        }
        // len
        if let ast::MacroArg::Expression(e) = &args[2] {
            self.check_expr(e, None);
        }
        Type::Pointer {
            is_mutable: true,
            is_volatile: false,
            inner: Box::new(Type::Primitive(ast::PrimitiveType::U8)),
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
        let (ptr_arg, count_arg) = if args.len() == 3 {
            (&args[1], &args[2])
        } else {
            (&args[0], &args[1])
        };
        if let ast::MacroArg::Expression(e) = ptr_arg {
            self.check_expr(e, None);
        }
        if let ast::MacroArg::Expression(e) = count_arg {
            self.check_expr(e, None);
        }
        Type::Primitive(ast::PrimitiveType::Void)
    }

    pub(crate) fn json_typeck(&mut self, expr: &ast::Expression, args: &[ast::MacroArg]) -> Type {
        if !(1..=2).contains(&args.len()) {
            self.error(msg::json_arg_count(), expr.span);
            return Type::Unknown;
        }

        let value_expr = match &args[0] {
            ast::MacroArg::Expression(value) => value,
            _ => {
                self.error(msg::json_expression(), expr.span);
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
                        self.error(msg::json_prefix_type(), prefix.span);
                    }
                }
                _ => self.error(msg::json_prefix_string(), expr.span),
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
            self.error(msg::from_json_arg_count(), expr.span);
            return Type::Unknown;
        }
        let target = match &args[0] {
            ast::MacroArg::Expression(target) => target,
            _ => {
                self.error(msg::from_json_target(), expr.span);
                return Type::Unknown;
            }
        };
        let target_ty = match target.kind.as_ref() {
            ast::ExpressionKind::TypeName(ty) => Type::from_ast(ty),
            ast::ExpressionKind::Identifier(identifier) => {
                if let Some(primitive) = crate::types::parse_primitive_name(&identifier.name) {
                    Type::Primitive(primitive)
                } else if self.known_types.contains_key(&identifier.name) {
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
            self.error(msg::from_json_named_target(), target.span);
            return Type::Unknown;
        }
        let input = match &args[1] {
            ast::MacroArg::Expression(input) => input,
            _ => {
                self.error(msg::from_json_input(), expr.span);
                return Type::Unknown;
            }
        };
        if self.check_expr(input, None) != Type::Primitive(ast::PrimitiveType::Str) {
            self.error(msg::from_json_input_type(), input.span);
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

    fn has_trait_impl(&self, trait_name: &str, ty: &Type, args: &[Type], depth: usize) -> bool {
        if depth >= MAX_TYPE_CHECK_DEPTH {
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
                    .is_some_and(|(signature, once)| !once && signature == *bound)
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
                        if !self.infer_type_params(param, arg, &implementation.params, &mut mapping)
                            || param.substitute(&mapping) != *arg
                        {
                            return false;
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

        // Type-check each value argument
        for arg in &args[value_args_start..] {
            if let ast::MacroArg::Expression(e) = arg {
                self.check_expr(e, None);
            }
        }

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
                let builtin = match ident.name.as_str() {
                    "i8" => Some(Type::Primitive(ast::PrimitiveType::I8)),
                    "i16" => Some(Type::Primitive(ast::PrimitiveType::I16)),
                    "i32" => Some(Type::Primitive(ast::PrimitiveType::I32)),
                    "i64" => Some(Type::Primitive(ast::PrimitiveType::I64)),
                    "i128" => Some(Type::Primitive(ast::PrimitiveType::I128)),
                    "u8" => Some(Type::Primitive(ast::PrimitiveType::U8)),
                    "u16" => Some(Type::Primitive(ast::PrimitiveType::U16)),
                    "u32" => Some(Type::Primitive(ast::PrimitiveType::U32)),
                    "u64" => Some(Type::Primitive(ast::PrimitiveType::U64)),
                    "u128" => Some(Type::Primitive(ast::PrimitiveType::U128)),
                    "f32" => Some(Type::Primitive(ast::PrimitiveType::F32)),
                    "f64" => Some(Type::Primitive(ast::PrimitiveType::F64)),
                    "f80" => Some(Type::Primitive(ast::PrimitiveType::F80)),
                    "c32" => Some(Type::Primitive(ast::PrimitiveType::C32)),
                    "c64" => Some(Type::Primitive(ast::PrimitiveType::C64)),
                    "c80" => Some(Type::Primitive(ast::PrimitiveType::C80)),
                    "bool" => Some(Type::Primitive(ast::PrimitiveType::Bool)),
                    "char" => Some(Type::Primitive(ast::PrimitiveType::Char)),
                    "str" => Some(Type::Primitive(ast::PrimitiveType::Str)),
                    "void" => Some(Type::Unit),
                    _ => None,
                };
                if let Some(ty) = builtin {
                    return Some(ty);
                }
                if let Some(ty) = self.lookup_type(&ident.name) {
                    return Some(ty);
                }
                if self.known_types.contains_key(&ident.name) {
                    return Some(Type::Named {
                        path: vec![ident.name.clone()],
                        generics: Vec::new(),
                    });
                }
                None
            }
            ast::ExpressionKind::TypeName(ty) => Some(Type::from_ast(ty)),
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
        // User-defined casts
        if self
            .casts
            .contains_key(&(self.method_key(from), self.method_key(to)))
        {
            return true;
        }

        if let Type::Slice { element } = to {
            if self.can_coerce_to_slice(from, element) {
                return true;
            }
        }
        if let Type::Reference {
            is_mutable: false,
            inner,
        }
        | Type::Pointer {
            is_mutable: false,
            inner,
            ..
        } = to
        {
            if let Type::Slice { element } = inner.as_ref() {
                if self.can_coerce_to_slice(from, element) {
                    return true;
                }
            }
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
                if to_inner == from_elem || self.is_implicitly_castable(from_elem, to_inner) {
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
                    || self.is_implicitly_castable(from_val, to_inner)) =>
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
    fn integer_layout(p: &ast::PrimitiveType) -> Option<(u32, bool)> {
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
    fn float_layout(p: &ast::PrimitiveType) -> Option<(u32, bool)> {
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
        if !Self::is_numeric_or_bool_primitive(from) || !Self::is_numeric_or_bool_primitive(to) {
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
        if matches!(to, P::Char) && !matches!(from, P::U8 | P::U16) {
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
        if let (Type::Primitive(from), Type::Primitive(to)) = (from, to)
            && let Some(fits) = Self::scalar_argument_fits(arg, from, to)
        {
            return fits;
        }
        // The literals of a tuple literal take the parameter's element types.
        if let Some(ast::ExpressionKind::Tuple(items)) = arg.map(|arg| arg.kind.as_ref())
            && let (Type::Tuple(from), Type::Tuple(to)) = (from, to)
        {
            return from.len() == to.len()
                && items.iter().zip(from.iter().zip(to)).all(|(item, (from, to))| {
                    let adapts = Self::is_context_typed_literal(item)
                        || matches!(item.kind.as_ref(), ast::ExpressionKind::Tuple(_));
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
            if Self::is_context_typed_literal(argument)
                && let Type::Primitive(param_prim) = param
                && let Some(Some(value)) = Self::const_literal_misfit(argument, param_prim)
            {
                return msg::argument_value_does_not_fit(position_base + index + 1, value, param);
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
            return msg::enum_integer_conversion_note(to);
        }
        match Self::scalar_conversion_loss(&from_p, &to_p) {
            Some(Some(reason)) => msg::lossy_conversion_note(from, to, reason),
            _ => String::new(),
        }
    }

    fn is_numeric_or_bool_primitive(p: &ast::PrimitiveType) -> bool {
        matches!(
            p,
            ast::PrimitiveType::I8
                | ast::PrimitiveType::I16
                | ast::PrimitiveType::I32
                | ast::PrimitiveType::I64
                | ast::PrimitiveType::I128
                | ast::PrimitiveType::U8
                | ast::PrimitiveType::U16
                | ast::PrimitiveType::U32
                | ast::PrimitiveType::U64
                | ast::PrimitiveType::U128
                | ast::PrimitiveType::F32
                | ast::PrimitiveType::F64
                | ast::PrimitiveType::F80
                | ast::PrimitiveType::C32
                | ast::PrimitiveType::C64
                | ast::PrimitiveType::C80
                | ast::PrimitiveType::Char
                | ast::PrimitiveType::Bool
        )
    }

    fn is_numeric_type(&self, ty: &Type) -> bool {
        self.numeric_type(ty).is_some()
    }

    fn is_integer_type(&self, ty: &Type) -> bool {
        self.numeric_type(ty)
            .map(|primitive| is_integer(&Type::Primitive(primitive)))
            .unwrap_or(false)
    }

    /// Result type of pointer arithmetic, or None when the operand shapes do
    /// not form a pointer + integer pair. `str` counts as a byte pointer, so
    /// `s + n`, `n + s`, and `s - n` are valid on strings.
    fn pointer_arith_result(
        &self,
        left: &Type,
        right: &Type,
        operator: &ast::BinaryOperator,
    ) -> Option<Type> {
        let is_ptr = |ty: &Type| {
            matches!(
                ty,
                Type::Pointer { .. }
                    | Type::Reference { .. }
                    | Type::Primitive(ast::PrimitiveType::Str)
            )
        };
        match operator {
            ast::BinaryOperator::Add => {
                if is_ptr(left) && self.is_integer_type(right) {
                    Some(left.clone())
                } else if is_ptr(right) && self.is_integer_type(left) {
                    Some(right.clone())
                } else {
                    None
                }
            }
            ast::BinaryOperator::Subtract => {
                if is_ptr(left) && self.is_integer_type(right) {
                    Some(left.clone())
                } else {
                    None
                }
            }
            _ => None,
        }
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
            self.bare_constructors.insert(
                (span.file, span.start, span.end),
                BareConstructorRewrite {
                    enum_name: enum_name.to_string(),
                    variant: variant.to_string(),
                    generics: generics.iter().map(|g| g.to_ast()).collect(),
                },
            );
            return Some(Type::Named {
                path: vec![enum_name.to_string()],
                generics,
            });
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
            self.check_expr(arg, Some(&payload.substitute(&expected_args)));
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
        self.bare_constructors.insert(
            (span.file, span.start, span.end),
            BareConstructorRewrite {
                enum_name: enum_name.to_string(),
                variant: variant.to_string(),
                generics: generics.iter().map(|g| g.to_ast()).collect(),
            },
        );
        Some(Type::Named {
            path: vec![enum_name.to_string()],
            generics,
        })
    }

    fn substitute_self_type(&self, ty: &Type, receiver: &Type) -> Type {
        match ty {
            Type::Named { path, generics } => {
                if path.len() == 1 && path[0] == "Self" {
                    return receiver.clone();
                }
                Type::Named {
                    path: path.clone(),
                    generics: generics
                        .iter()
                        .map(|inner| self.substitute_self_type(inner, receiver))
                        .collect(),
                }
            }
            Type::Reference { is_mutable, inner } => Type::Reference {
                is_mutable: *is_mutable,
                inner: Box::new(self.substitute_self_type(inner, receiver)),
            },
            Type::Pointer {
                is_mutable,
                is_volatile,
                inner,
            } => Type::Pointer {
                is_mutable: *is_mutable,
                is_volatile: *is_volatile,
                inner: Box::new(self.substitute_self_type(inner, receiver)),
            },
            Type::Slice { element } => Type::Slice {
                element: Box::new(self.substitute_self_type(element, receiver)),
            },
            Type::Optional { inner } => Type::Optional {
                inner: Box::new(self.substitute_self_type(inner, receiver)),
            },
            Type::Tuple(items) => Type::Tuple(
                items
                    .iter()
                    .map(|ty| self.substitute_self_type(ty, receiver))
                    .collect(),
            ),
            Type::Function {
                params,
                return_type,
            } => Type::Function {
                params: params
                    .iter()
                    .map(|ty| self.substitute_self_type(ty, receiver))
                    .collect(),
                return_type: Box::new(self.substitute_self_type(return_type, receiver)),
            },
            _ => ty.clone(),
        }
    }

    /// Replace generic type parameters (e.g. `T` in `enum Box2<T>`) with
    /// their concrete arguments from a type-param → type mapping. Used to bind
    /// payload patterns with the scrutinee's concrete types (`Box2<i32>` binds
    /// `val : i32`, not `val : T`).
    fn substitute_type_params(&self, ty: &Type, mapping: &HashMap<String, Type>) -> Type {
        match ty {
            Type::Named { path, generics } => {
                // A bare single-segment name that is a known type param (e.g.
                // `T`) resolves to its concrete argument.
                if path.len() == 1
                    && generics.is_empty()
                    && let Some(replacement) = mapping.get(&path[0])
                {
                    return replacement.clone();
                }
                Type::Named {
                    path: path.clone(),
                    generics: generics
                        .iter()
                        .map(|inner| self.substitute_type_params(inner, mapping))
                        .collect(),
                }
            }
            Type::Reference { is_mutable, inner } => Type::Reference {
                is_mutable: *is_mutable,
                inner: Box::new(self.substitute_type_params(inner, mapping)),
            },
            Type::Pointer {
                is_mutable,
                is_volatile,
                inner,
            } => Type::Pointer {
                is_mutable: *is_mutable,
                is_volatile: *is_volatile,
                inner: Box::new(self.substitute_type_params(inner, mapping)),
            },
            Type::Slice { element } => Type::Slice {
                element: Box::new(self.substitute_type_params(element, mapping)),
            },
            Type::Optional { inner } => Type::Optional {
                inner: Box::new(self.substitute_type_params(inner, mapping)),
            },
            Type::Tuple(items) => Type::Tuple(
                items
                    .iter()
                    .map(|ty| self.substitute_type_params(ty, mapping))
                    .collect(),
            ),
            Type::Function {
                params,
                return_type,
            } => Type::Function {
                params: params
                    .iter()
                    .map(|ty| self.substitute_type_params(ty, mapping))
                    .collect(),
                return_type: Box::new(self.substitute_type_params(return_type, mapping)),
            },
            _ => ty.clone(),
        }
    }

    fn is_incdec_type(&self, ty: &Type) -> bool {
        is_numeric(ty) || matches!(ty, Type::Pointer { .. })
    }

    fn is_primitive_type(&self, ty: &Type) -> bool {
        self.enum_backing_type(ty).is_some()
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

    fn numeric_rank(p: &ast::PrimitiveType) -> u32 {
        match p {
            ast::PrimitiveType::Bool => 1,
            ast::PrimitiveType::I8 => 10,
            ast::PrimitiveType::U8 => 11,
            ast::PrimitiveType::I16 => 20,
            ast::PrimitiveType::U16 => 21,
            ast::PrimitiveType::Char => 29,
            ast::PrimitiveType::I32 => 30,
            ast::PrimitiveType::U32 => 31,
            ast::PrimitiveType::I64 => 40,
            ast::PrimitiveType::U64 => 41,
            ast::PrimitiveType::I128 => 50,
            ast::PrimitiveType::U128 => 51,
            ast::PrimitiveType::F32 => 60,
            ast::PrimitiveType::F64 => 70,
            ast::PrimitiveType::F80 => 80,
            ast::PrimitiveType::C32 => 90,
            ast::PrimitiveType::C64 => 100,
            ast::PrimitiveType::C80 => 110,
            _ => 0,
        }
    }

    fn common_numeric_type(&self, left: &Type, right: &Type) -> Option<Type> {
        let left_prim = self.numeric_type(left)?;
        let right_prim = self.numeric_type(right)?;
        if left_prim == right_prim {
            return Some(Type::Primitive(left_prim));
        }
        let common = if Self::numeric_rank(&left_prim) >= Self::numeric_rank(&right_prim) {
            left_prim.clone()
        } else {
            right_prim.clone()
        };
        // Mixed operands meet only at a type both widen to without loss
        // (#214): `i32 + u32` and `i64 * f64` need an explicit `as`.
        let lossless = |p: &ast::PrimitiveType| {
            Self::scalar_conversion_loss(p, &common).is_none_or(|loss| loss.is_none())
        };
        (lossless(&left_prim) && lossless(&right_prim)).then_some(Type::Primitive(common))
    }

    /// Error text for numeric operands that have no lossless common type.
    fn mixed_operands_message(left: &Type, right: &Type) -> String {
        msg::mixed_numeric_operands(left, right)
    }

    /// True when `expr` is a number or char literal, optionally negated:
    /// its type comes from the context, like Zig's comptime literals.
    pub(crate) fn is_context_typed_literal(expr: &ast::Expression) -> bool {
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
            ast::ExpressionKind::Binary { left, operator, right }
                if !matches!(
                    operator,
                    ast::BinaryOperator::Assign
                        | ast::BinaryOperator::Equal
                        | ast::BinaryOperator::NotEqual
                        | ast::BinaryOperator::Less
                        | ast::BinaryOperator::Greater
                        | ast::BinaryOperator::LessEqual
                        | ast::BinaryOperator::GreaterEqual
                        | ast::BinaryOperator::LogicalAnd
                        | ast::BinaryOperator::LogicalOr
                        | ast::BinaryOperator::Range
                ) && !matches!(
                    operator,
                    ast::BinaryOperator::AddAssign
                        | ast::BinaryOperator::SubtractAssign
                        | ast::BinaryOperator::MultiplyAssign
                        | ast::BinaryOperator::DivideAssign
                        | ast::BinaryOperator::ModuloAssign
                        | ast::BinaryOperator::BitwiseAndAssign
                        | ast::BinaryOperator::BitwiseOrAssign
                        | ast::BinaryOperator::BitwiseXorAssign
                        | ast::BinaryOperator::LeftShiftAssign
                        | ast::BinaryOperator::RightShiftAssign
                ) =>
            {
                Self::is_context_typed_literal(left) && Self::is_context_typed_literal(right)
            }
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

    /// Checks the bounds of `lo..hi`. A literal bound takes the other
    /// bound's type; two literals take their natural type (i32, then i64),
    /// not the i128 literal default (#214).
    fn check_range_bounds(
        &mut self,
        left: &ast::Expression,
        right: &ast::Expression,
    ) -> (Type, Type) {
        let natural = Self::literal_integer_value(left)
            .zip(Self::literal_integer_value(right))
            .map(|(lo, hi)| {
                let lo = Self::literal_natural_type(lo);
                let hi = Self::literal_natural_type(hi);
                Type::Primitive(if Self::numeric_rank(&lo) >= Self::numeric_rank(&hi) {
                    lo
                } else {
                    hi
                })
            });
        self.check_binary_operands(left, right, natural.as_ref())
    }

    /// Checks the operands of a binary operator. A literal operand takes the
    /// other operand's numeric type (`x + 1`, `b == 'a'`), so it never forces
    /// a wider or mixed type (#214). Other operands see `expected`.
    fn check_binary_operands(
        &mut self,
        left: &ast::Expression,
        right: &ast::Expression,
        expected: Option<&Type>,
    ) -> (Type, Type) {
        let left_literal = Self::is_context_typed_literal(left);
        let right_literal = Self::is_context_typed_literal(right);
        if right_literal && !left_literal {
            let left_ty = self.check_expr(left, expected);
            let operand = self.deref_primitive_operand(left_ty.clone());
            let hint = if self.numeric_type(&operand).is_some()
                && Self::literal_can_adopt(right, &operand)
            {
                Some(&operand)
            } else {
                expected
            };
            let right_ty = self.check_expr(right, hint);
            return (left_ty, right_ty);
        }
        if left_literal && !right_literal {
            let right_ty = self.check_expr(right, expected);
            let operand = self.deref_primitive_operand(right_ty.clone());
            let hint = if self.numeric_type(&operand).is_some()
                && Self::literal_can_adopt(left, &operand)
            {
                Some(&operand)
            } else {
                expected
            };
            let left_ty = self.check_expr(left, hint);
            return (left_ty, right_ty);
        }
        (self.check_expr(left, expected), self.check_expr(right, expected))
    }

    /// True when `ty` is a non-enum type whose `__eq(&self, str) -> bool`
    /// overload lets `match` compare it against string-literal patterns.
    /// `span` is the scrutinee's, so the probe restores the resolution a call
    /// scrutinee recorded there: move checking reads it for out-parameters.
    fn has_str_eq_overload(&mut self, ty: &Type, span: Span) -> bool {
        let candidate = match ty {
            Type::Slice { .. } => true,
            Type::Named { path, .. } => !(path.len() == 1 && self.enum_defs.contains_key(&path[0])),
            _ => false,
        };
        if !candidate {
            return false;
        }
        let site = (span.file, span.start, span.end, span.expansion);
        let scrutinee_call = self.resolved_callables.get(&site).cloned();
        let found = self.resolve_method_overload_types(
            ty,
            "__eq",
            &[Type::Primitive(ast::PrimitiveType::Str)],
            None,
            MethodCallStyle::Instance,
            None,
            span,
        ) == Some(Type::Primitive(ast::PrimitiveType::Bool));
        // The match keeps the scrutinee, so the method may only borrow it.
        let found = found
            && self
                .resolved_callables
                .get(&site)
                .is_none_or(|resolved| resolved.reference_parameters.contains(&0));
        match scrutinee_call {
            Some(resolved) => {
                self.resolved_callables.insert(site, resolved);
            }
            None => {
                self.resolved_callables.remove(&site);
            }
        }
        found
    }

    fn resolve_operator_overload(
        &mut self,
        left: &Type,
        right: &Type,
        operator: &ast::BinaryOperator,
        expr: &ast::Expression,
    ) -> Option<Type> {
        if self.is_primitive_type(left) {
            return None;
        }
        // A `shared T` is a Mutex<T>: its value is reached only by locking it.
        if let Some(operand) = shared_operand(left, right, expr) {
            self.error(msg::shared_value_outside_lock(&operand), expr.span);
            // Already reported: the unknown type suppresses follow-on errors.
            return Some(Type::Unknown);
        }

        let name = operator_method_name(operator)?;

        let result = self.resolve_method_overload_types(
            left,
            name,
            std::slice::from_ref(right),
            None,
            MethodCallStyle::Instance,
            None,
            expr.span,
        );
        if result.is_none() {
            if self.defer_operator_if_generic(left, right, operator, expr.span) {
                // Recorded as an implicit guard; enforced at instantiation.
                return None;
            }
            // The operand has its own error.
            if *left != Type::Unknown && *right != Type::Unknown {
                self.error(msg::missing_operator(name, left), expr.span);
            }
        }
        result
    }

    /// True when `ty` (through pointers and references) names a type
    /// parameter of the item being checked.
    fn is_current_type_param(&self, ty: &Type) -> bool {
        match ty {
            Type::Named { path, generics } => {
                path.len() == 1
                    && generics.is_empty()
                    && self.current_type_params.contains(&path[0])
            }
            Type::Pointer { inner, .. } | Type::Reference { inner, .. } => {
                self.is_current_type_param(inner)
            }
            _ => false,
        }
    }

    /// True for a bare type-parameter reference (`T`, not `Vec<T>` and not a
    /// known concrete type) — the operands whose operators become implicit
    /// guards on generic functions.
    fn is_bare_type_param(&self, ty: &Type) -> bool {
        match ty {
            Type::Named { path, generics } => {
                path.len() == 1
                    && generics.is_empty()
                    && (self.current_type_params.contains(&path[0])
                        || !self.known_types.contains_key(&path[0]))
            }
            Type::Pointer { inner, .. } | Type::Reference { inner, .. } => {
                self.is_bare_type_param(inner)
            }
            _ => false,
        }
    }

    fn is_generic_operand(&self, left: &Type, right: &Type) -> bool {
        self.is_bare_type_param(left) || self.is_bare_type_param(right)
    }

    /// Record an operator-on-type-param requirement during generic body
    /// checking. Returns true when the operands are bare type params (the
    /// check is deferred to instantiation); false for concrete operands.
    fn defer_operator_if_generic(
        &mut self,
        left: &Type,
        right: &Type,
        op: &ast::BinaryOperator,
        origin_span: Span,
    ) -> bool {
        if !self.is_generic_operand(left, right) {
            return false;
        }
        self.current_implicit_reqs.push(ImplicitReq {
            left: left.clone(),
            right: right.clone(),
            op: op.clone(),
            origin_span,
        });
        true
    }
    fn store_implicit_method_reqs(&mut self, key: String) {
        let reqs = std::mem::take(&mut self.current_implicit_method_reqs);
        if !reqs.is_empty() {
            self.implicit_method_reqs.insert(key, reqs);
        }
    }

    fn store_implicit_reqs(&mut self, key: String) {
        let reqs = std::mem::take(&mut self.current_implicit_reqs);
        if !reqs.is_empty() {
            self.implicit_reqs.insert(key, reqs);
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
                "m:{}:{}:{}:{}:{}:{}:{}",
                Type::from_ast(&impl_item.self_type).canonical_key(),
                method.name.name,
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

    fn impl_method_key(self_ty: &Type, func: &ast::ImplFunction) -> String {
        format!(
            "m:{}:{}:{}",
            self_ty.canonical_key(),
            func.name.name,
            Self::params_key(&func.parameters)
        )
    }

    fn binary_operator_symbol(op: &ast::BinaryOperator) -> &'static str {
        use ast::BinaryOperator::*;
        match op {
            Add | AddAssign => "+",
            Subtract | SubtractAssign => "-",
            Multiply | MultiplyAssign => "*",
            Divide | DivideAssign => "/",
            Modulo | ModuloAssign => "%",
            Equal => "==",
            NotEqual => "!=",
            Less => "<",
            Greater => ">",
            LessEqual => "<=",
            GreaterEqual => ">=",
            BitwiseAnd | BitwiseAndAssign => "&",
            BitwiseOr | BitwiseOrAssign => "|",
            BitwiseXor | BitwiseXorAssign => "^",
            LeftShift | LeftShiftAssign => "<<",
            RightShift | RightShiftAssign => ">>",
            LogicalAnd => "&&",
            LogicalOr => "||",
            Assign => "=",
            Range => "..",
        }
    }

    /// Enforce recorded implicit guards for one concrete instantiation. The
    /// substituted operand types must support the operator (builtin or an
    /// `__<op>` overload), otherwise the call site errors.
    fn check_implicit_guards(&mut self, key: &str, mapping: &HashMap<String, Type>, span: Span) {
        let Some(reqs) = self.implicit_reqs.get(key).cloned() else {
            return;
        };
        for req in reqs {
            let left = req.left.substitute(mapping);
            let right = req.right.substitute(mapping);
            if !self.is_concrete_type(&left) || !self.is_concrete_type(&right) {
                continue;
            }
            if self
                .operator_is_supported(&left, &right, &req.op, span)
                .is_none()
            {
                self.error(
                    msg::implicit_guard_missing(
                        Self::binary_operator_symbol(&req.op),
                        &left,
                        &right,
                    ),
                    span,
                );
                self.error(
                    msg::implicit_guard_origin(Self::binary_operator_symbol(&req.op)),
                    req.origin_span,
                );
            }
        }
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
        for req in reqs {
            let receiver = req.receiver.substitute(mapping);
            let args = req
                .args
                .iter()
                .map(|arg| arg.substitute(mapping))
                .collect::<Vec<_>>();
            if !self.is_concrete_type(&receiver)
                || args.iter().any(|arg| !self.is_concrete_type(arg))
            {
                continue;
            }
            // Record the method instance at the call inside the generic
            // body, so monomorphization rewrites `v.echo` to the concrete
            // specialization. That span is shared with the instance. The
            // callable map is restored: borrow checking still sees the
            // bound's signature, not one concrete impl (#198).
            let site = (
                req.origin_span.file,
                req.origin_span.start,
                req.origin_span.end,
                req.origin_span.expansion,
            );
            let saved_callable = self.resolved_callables.get(&site).cloned();
            let saved_consuming: Vec<_> = self
                .consuming_method_calls
                .iter()
                .filter(|(key, _)| key.0 == site)
                .map(|(key, value)| (key.clone(), *value))
                .collect();
            let resolved = self.resolve_method_overload_types(
                &receiver,
                &req.name,
                &args,
                None,
                req.style,
                None,
                req.origin_span,
            );
            match saved_callable {
                Some(value) => {
                    self.resolved_callables.insert(site, value);
                }
                None => {
                    self.resolved_callables.remove(&site);
                }
            }
            self.consuming_method_calls.retain(|key, _| key.0 != site);
            for (key, value) in saved_consuming {
                self.consuming_method_calls.insert(key, value);
            }
            if resolved.is_none() {
                let arg_strings = args.iter().map(ToString::to_string).collect::<Vec<_>>();
                self.error(
                    msg::implicit_method_guard_missing(&req.name, &receiver, &arg_strings),
                    span,
                );
                self.error(
                    msg::implicit_method_guard_origin(&req.name),
                    req.origin_span,
                );
            }
        }
    }

    /// Whether a binary operator is supported on these (concrete) operand
    /// types: a builtin numeric/pointer/string path or a `__<op>` overload.
    /// Mirrors the body-check logic in the binary-expression arms.
    fn operator_is_supported(
        &mut self,
        left: &Type,
        right: &Type,
        op: &ast::BinaryOperator,
        span: Span,
    ) -> Option<Type> {
        use ast::BinaryOperator::*;
        let bool_ty = Type::Primitive(ast::PrimitiveType::Bool);
        match op {
            Add | Subtract | Multiply | Divide | Modulo => {
                if let Some(ptr_ty) = self.pointer_arith_result(left, right, op) {
                    return Some(ptr_ty);
                }
                if self.is_numeric_type(left) && self.is_numeric_type(right) {
                    return self.common_numeric_type(left, right);
                }
                self.operator_overload_probe(left, right, op, span)
            }
            Equal | NotEqual | Less | Greater | LessEqual | GreaterEqual => {
                let char_ty = Type::Primitive(ast::PrimitiveType::Char);
                let is_byte = |ty: &Type| {
                    matches!(
                        ty,
                        Type::Primitive(ast::PrimitiveType::U8 | ast::PrimitiveType::U16)
                    )
                };
                if (left == &char_ty && (right == &char_ty || is_byte(right)))
                    || (right == &char_ty && is_byte(left))
                {
                    return Some(bool_ty);
                }
                if self.is_numeric_type(left) && self.is_numeric_type(right) {
                    return self.common_numeric_type(left, right).map(|_| bool_ty);
                }
                if left == right && matches!(left, Type::Pointer { .. } | Type::Reference { .. }) {
                    return Some(bool_ty);
                }
                // str equality/inequality lowers to strcmp.
                if matches!(op, Equal | NotEqual) && is_string(left) && is_string(right) {
                    return Some(bool_ty);
                }
                self.operator_overload_probe(left, right, op, span)
            }
            BitwiseAnd | BitwiseOr | BitwiseXor | LeftShift | RightShift => {
                if self.is_integer_type(left) && self.is_integer_type(right) {
                    // A shift keeps its left type; the others need a
                    // lossless common type, as in a concrete body (#214).
                    if matches!(op, LeftShift | RightShift) {
                        return Some(left.clone());
                    }
                    return self.common_numeric_type(left, right);
                }
                self.operator_overload_probe(left, right, op, span)
            }
            _ => None,
        }
    }

    /// Probe for a `__<op>` overload without emitting errors.
    fn operator_overload_probe(
        &mut self,
        left: &Type,
        right: &Type,
        op: &ast::BinaryOperator,
        span: Span,
    ) -> Option<Type> {
        if self.is_primitive_type(left) {
            return None;
        }
        let name = operator_method_name(op)?;
        self.resolve_method_overload_types(
            left,
            name,
            std::slice::from_ref(right),
            None,
            MethodCallStyle::Instance,
            None,
            span,
        )
    }

    fn method_call_style(&self, receiver: &ast::Expression) -> MethodCallStyle {
        match receiver.kind.as_ref() {
            ast::ExpressionKind::TypeName(_) => MethodCallStyle::Static,
            ast::ExpressionKind::Identifier(ident) => {
                if self.lookup_type(&ident.name).is_some() {
                    MethodCallStyle::Instance
                } else if self.known_types.contains_key(&ident.name)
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
        for module in &self.imported_modules {
            let macros = module.macro_items().unwrap_or_default();
            for template_src in &module.generic_templates {
                let file_id = crate::lexer::register_source_fragment(&module.source_path, template_src);
                if let Ok(tokens) = crate::lexer::lex_with_source(template_src, file_id) {
                    let mut parser =
                        crate::parser::Parser::new_with_source(tokens, module.source_path.clone());
                    let (mut prog, _) = parser.parse_program();
                    crate::semantic::macro_expand::expand_imported_macros(&macros, &mut prog, &module.active_cfg);
                    for item in prog.items {
                        if let ast::ItemKind::Impl(mut impl_item) = item.kind {
                            // Templates are parsed without the module's concrete declarations.
                            impl_item.implicit_type_params.retain(|name| {
                                !module.exports.iter().any(|export| {
                                    matches!(
                                        export.kind,
                                        crate::module_artifact::ExportKind::Struct
                                            | crate::module_artifact::ExportKind::Enum
                                            | crate::module_artifact::ExportKind::TypeAlias
                                    )
                                        && export.name == *name
                                })
                            });
                            all_impls.push(impl_item);
                        }
                    }
                }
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

            let mut impl_type_params = Self::impl_type_parameters(impl_item);
            if index < local_impl_count
                && impl_type_params.is_empty()
                && impl_item.generics.is_none()
            {
                // Preserve parameter order from the AST (HashSet loses order,
                // causing non-deterministic generic argument swapping).
                let mut implicit = Vec::new();
                self.collect_implicit_type_params_ordered(&impl_item.self_type, &mut implicit);
                impl_type_params.extend(implicit);
            }

            let bounds = self.collect_bounds(impl_item.generics.as_ref());

            for impl_member in &impl_item.items {
                match impl_member {
                    ast::ImplItemKind::Function(func) => {
                        if index >= local_impl_count
                            && matches!(func.visibility, ast::Visibility::Private)
                        {
                            continue;
                        }
                        let mut type_params = impl_type_params.clone();
                        if let Some(generics) = &func.generics {
                            for param in &generics.params {
                                if let ast::GenericParam::Type(type_param) = param {
                                    type_params.push(type_param.name.name.clone());
                                }
                            }
                        }
                        type_params = self.dedup_type_params(type_params);

                        let mut func_bounds = bounds.clone();
                        func_bounds.extend(self.collect_bounds(func.generics.as_ref()));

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
                        let symbol_key = self.method_symbol_key(
                            &self_ty,
                            &func.name.name,
                            &params,
                            &return_type,
                        );
                        let symbol_id = table.intern_symbol(
                            symbol_key.clone(),
                            SymbolKind::ImplMethod,
                            Some(func.name.span),
                            CompilerPhase::TypeCheck,
                        );
                        debug_assert_eq!(table.symbol_id(&symbol_key), Some(symbol_id));
                        debug_assert_eq!(table.symbol_key(symbol_id), Some(symbol_key.as_str()));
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
                        let from_ty = Type::from_ast(&impl_item.self_type);
                        let to_ty = Type::from_ast(&cast.target_type);
                        let from_key = self.method_key(&from_ty);
                        let to_key = self.method_key(&to_ty);
                        self.casts.insert((from_key, to_key), ());
                    }
                    _ => {}
                }
            }
        }
    }

    /// Collects implicit type parameters from a type AST, preserving insertion order.
    /// Uses Vec + contains() for dedup instead of HashSet, so that parameter order
    /// matches the order they appear in the source.
    fn collect_implicit_type_params_ordered(&self, ty: &ast::Type, params: &mut Vec<String>) {
        match ty.kind.as_ref() {
            ast::TypeKind::Value(_) => {}
            ast::TypeKind::Named(named) => {
                if named.path.len() == 1 {
                    let name = &named.path[0].name;
                    if !self.known_types.contains_key(name) && !params.contains(name) {
                        params.push(name.clone());
                    }
                }
                if let Some(generics) = &named.generics {
                    for arg in generics {
                        self.collect_implicit_type_params_ordered(arg, params);
                    }
                }
            }
            ast::TypeKind::Generic(generic) => {
                if !self.known_types.contains_key(&generic.name.name)
                    && !params.contains(&generic.name.name)
                {
                    params.push(generic.name.name.clone());
                }
                for arg in &generic.args {
                    self.collect_implicit_type_params_ordered(arg, params);
                }
            }
            ast::TypeKind::Reference(reference) => {
                self.collect_implicit_type_params_ordered(&reference.inner, params)
            }
            ast::TypeKind::Pointer(pointer) => {
                self.collect_implicit_type_params_ordered(&pointer.inner, params)
            }
            ast::TypeKind::Slice(slice) => {
                self.collect_implicit_type_params_ordered(&slice.element_type, params)
            }
            ast::TypeKind::Array(array) => {
                self.collect_implicit_type_params_ordered(&array.element_type, params)
            }
            ast::TypeKind::Optional(inner) => {
                self.collect_implicit_type_params_ordered(inner, params)
            }
            ast::TypeKind::Tuple(items) => {
                for item in items {
                    self.collect_implicit_type_params_ordered(item, params);
                }
            }
            ast::TypeKind::Function(func) => {
                for param in &func.parameters {
                    self.collect_implicit_type_params_ordered(param, params);
                }
                self.collect_implicit_type_params_ordered(&func.return_type, params)
            }
            ast::TypeKind::Primitive(_) => {}
        }
    }

    fn function_symbol_key(&self, func: &ast::FunctionItem, is_variadic: bool) -> String {
        let params = func
            .parameters
            .iter()
            .map(|param| Type::from_ast(&param.param_type).canonical_key())
            .collect::<Vec<_>>()
            .join(",");
        let return_type = func
            .return_type
            .as_ref()
            .map(Type::from_ast)
            .unwrap_or(Type::Unit)
            .canonical_key();
        format!(
            "fn::{}({params})->{return_type}{}",
            func.name.name,
            if is_variadic { "::variadic" } else { "" }
        )
    }

    fn method_symbol_key(
        &self,
        owner: &Type,
        method: &str,
        params: &[Type],
        return_type: &Type,
    ) -> String {
        let params = params
            .iter()
            .map(Type::canonical_key)
            .collect::<Vec<_>>()
            .join(",");
        format!(
            "method::{}::{method}({params})->{}",
            owner.canonical_key(),
            return_type.canonical_key()
        )
    }

    fn method_key(&self, ty: &Type) -> String {
        match ty {
            Type::Reference { inner, .. } | Type::Pointer { inner, .. } => self.method_key(inner),
            Type::Named { path, .. } => path.join("::"),
            Type::Slice { .. } => "Slice".to_string(),
            _ => ty.canonical_key(),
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
            self.error(msg::mixed_struct_initializer(), span);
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
            let (value, field) = match item {
                ast::InitializerItem::Field { name, value } => (value, Some(&name.name)),
                ast::InitializerItem::Positional(value) => (
                    value,
                    struct_fields.as_ref().and_then(|fields| fields.get(position)),
                ),
                ast::InitializerItem::Index { index, value } => {
                    self.check_expr(index, None);
                    match Self::literal_integer_value(index) {
                        Some(at) => next = at,
                        None => self.error(msg::array_designator_not_constant(), index.span),
                    }
                    (value, None)
                }
            };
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

        if struct_def.type_params.is_empty() || generics.is_empty() {
            return Some(field_ty.clone());
        }

        let mut mapping = HashMap::default();
        for (param, arg) in struct_def.type_params.iter().zip(generics.iter()) {
            mapping.insert(param.clone(), arg.clone());
        }
        Some(field_ty.substitute(&mapping))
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
        candidates.extend(self.known_types.keys().map(|s| s.as_str()));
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
        candidates.extend(self.known_types.keys().map(|s| s.as_str()));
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
        // Bounds the search through generic instantiations that keep growing,
        // such as `G<G<T>>`; the type that grows is itself reported.
        const MAX_VISITED: usize = 4096;
        for item in &program.items {
            let (kind, name) = match &item.kind {
                ast::ItemKind::Struct(item) => ("struct", &item.name),
                ast::ItemKind::Enum(item) => ("enum", &item.name),
                _ => continue,
            };
            let mut pending = self.value_field_types(&name.name, &[]);
            let mut visited = HashSet::default();
            while let Some(ty) = pending.pop() {
                if visited.len() >= MAX_VISITED {
                    break;
                }
                match ty {
                    Type::Named { path, generics } => {
                        let Some(last) = path.last() else { continue };
                        if *last == name.name {
                            self.error(msg::type_contains_itself(kind, &name.name), name.span);
                            break;
                        }
                        let key = Type::Named {
                            path: path.clone(),
                            generics: generics.clone(),
                        }
                        .to_string();
                        if visited.insert(key) {
                            pending.extend(self.value_field_types(last, &generics));
                        }
                    }
                    Type::Array { element, .. } | Type::Optional { inner: element } => {
                        pending.push(*element);
                    }
                    Type::Tuple(items) => pending.extend(items),
                    _ => {}
                }
            }
        }
    }

    /// Returns the field or payload types that struct or enum `name`
    /// instantiated with `arguments` stores inline. Unknown names have none.
    /// Parameters without an argument become `Type::Unknown`, so a parameter
    /// never names an unrelated type that it shadows.
    fn value_field_types(&self, name: &str, arguments: &[Type]) -> Vec<Type> {
        let (params, fields) = if let Some(def) = self.struct_defs.get(name) {
            (
                &def.type_params,
                def.fields.values().cloned().collect::<Vec<_>>(),
            )
        } else if let Some(def) = self.enum_defs.get(name) {
            let payloads = def
                .variants
                .values()
                .flat_map(|variant| variant.payload.iter().map(Type::from_ast))
                .collect();
            (&def.type_params, payloads)
        } else {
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

    pub fn resolve_type_aliases_in_program(program: &mut ast::Program) {
        let aliases = Self::local_type_aliases(program);
        Self::resolve_type_aliases_in_program_with_aliases(program, &aliases);
    }

    pub fn resolve_type_aliases_in_program_with_imports(
        program: &mut ast::Program,
        modules: &[ModuleArtifact],
    ) {
        let aliases = Self::type_aliases(program, modules);
        Self::resolve_type_aliases_in_program_with_aliases(program, &aliases);
    }

    /// The program's own type aliases, then those its modules export.
    fn type_aliases(
        program: &ast::Program,
        modules: &[ModuleArtifact],
    ) -> HashMap<String, ast::Type> {
        let mut aliases = Self::local_type_aliases(program);
        for module in modules {
            for export in &module.exports {
                if export.kind != crate::module_artifact::ExportKind::TypeAlias {
                    continue;
                }
                let Some(type_key) = &export.type_key else {
                    continue;
                };
                let Ok(type_def) = ast_type_from_canonical_key(type_key) else {
                    continue;
                };
                aliases.entry(export.name.clone()).or_insert(type_def);
            }
        }
        aliases
    }

    fn local_type_aliases(program: &ast::Program) -> HashMap<String, ast::Type> {
        program
            .items
            .iter()
            .filter_map(|item| {
                if let ast::ItemKind::TypeAlias(alias) = &item.kind {
                    Some((alias.name.name.clone(), alias.type_def.clone()))
                } else {
                    None
                }
            })
            .collect()
    }

    fn resolve_type_aliases_in_program_with_aliases(
        program: &mut ast::Program,
        aliases: &HashMap<String, ast::Type>,
    ) {
        for item in &mut program.items {
            let mut visible = Self::aliases_visible_in(item, aliases);
            // Within an impl, `Self` is one more name for its type.
            if let ast::ItemKind::Impl(impl_item) = &item.kind {
                visible
                    .get_or_insert_with(|| aliases.clone())
                    .insert("Self".to_string(), impl_item.self_type.clone());
            }
            Self::resolve_type_aliases_in_item(item, visible.as_ref().unwrap_or(aliases));
        }
    }

    /// A generic parameter hides the alias of the same name in its item.
    /// `None` when the item hides none.
    fn aliases_visible_in(
        item: &ast::Item,
        aliases: &HashMap<String, ast::Type>,
    ) -> Option<HashMap<String, ast::Type>> {
        let generics = match &item.kind {
            ast::ItemKind::Struct(d) => d.generics.as_ref(),
            ast::ItemKind::Enum(d) => d.generics.as_ref(),
            ast::ItemKind::Function(d) => d.generics.as_ref(),
            ast::ItemKind::Impl(d) => d.generics.as_ref(),
            ast::ItemKind::Trait(d) => d.generics.as_ref(),
            _ => None,
        }?;
        let hidden: Vec<&str> = generics
            .params
            .iter()
            .filter_map(|param| match param {
                ast::GenericParam::Type(t) => Some(t.name.name.as_str()),
                ast::GenericParam::Const { name, .. } => Some(name.name.as_str()),
                ast::GenericParam::Lifetime(_) => None,
            })
            .filter(|name| aliases.contains_key(*name))
            .collect();
        if hidden.is_empty() {
            return None;
        }
        let mut visible = aliases.clone();
        for name in hidden {
            visible.remove(name);
        }
        Some(visible)
    }

    fn expand_imported_type_aliases(ty: Type, aliases: &HashMap<String, ast::Type>) -> Type {
        fn expand(
            ty: Type,
            aliases: &HashMap<String, ast::Type>,
            visiting: &mut HashSet<String>,
        ) -> Type {
            match ty {
                Type::Named { path, generics } => {
                    let generics = generics
                        .into_iter()
                        .map(|generic| expand(generic, aliases, visiting))
                        .collect::<Vec<_>>();
                    if path.len() == 1
                        && generics.is_empty()
                        && let Some(alias) = aliases.get(&path[0])
                        && visiting.insert(path[0].clone())
                    {
                        let expanded = expand(Type::from_ast(alias), aliases, visiting);
                        visiting.remove(&path[0]);
                        return expanded;
                    }
                    Type::Named { path, generics }
                }
                Type::Reference { is_mutable, inner } => Type::Reference {
                    is_mutable,
                    inner: Box::new(expand(*inner, aliases, visiting)),
                },
                Type::Pointer {
                    is_mutable,
                    is_volatile,
                    inner,
                } => Type::Pointer {
                    is_mutable,
                    is_volatile,
                    inner: Box::new(expand(*inner, aliases, visiting)),
                },
                Type::Slice { element } => Type::Slice {
                    element: Box::new(expand(*element, aliases, visiting)),
                },
                Type::Task(inner) => Type::Task(Box::new(expand(*inner, aliases, visiting))),
                Type::Array { element, size } => Type::Array {
                    element: Box::new(expand(*element, aliases, visiting)),
                    size,
                },
                Type::Optional { inner } => Type::Optional {
                    inner: Box::new(expand(*inner, aliases, visiting)),
                },
                Type::Tuple(items) => Type::Tuple(
                    items
                        .into_iter()
                        .map(|item| expand(item, aliases, visiting))
                        .collect(),
                ),
                Type::Function {
                    params,
                    return_type,
                } => Type::Function {
                    params: params
                        .into_iter()
                        .map(|param| expand(param, aliases, visiting))
                        .collect(),
                    return_type: Box::new(expand(*return_type, aliases, visiting)),
                },
                other => other,
            }
        }

        expand(ty, aliases, &mut HashSet::default())
    }

    fn resolve_type_aliases_in_item(item: &mut ast::Item, aliases: &HashMap<String, ast::Type>) {
        match &mut item.kind {
            ast::ItemKind::Struct(s) => {
                Self::resolve_type_aliases_in_generics(s.generics.as_mut(), aliases);
                for field in &mut s.fields {
                    Self::resolve_type_aliases_in_type(&mut field.field_type, aliases);
                }
            }
            ast::ItemKind::Enum(e) => {
                Self::resolve_type_aliases_in_generics(e.generics.as_mut(), aliases);
                for variant in &mut e.variants {
                    match &mut variant.data {
                        ast::EnumVariantData::Tuple(types) => {
                            for ty in types {
                                Self::resolve_type_aliases_in_type(ty, aliases);
                            }
                        }
                        ast::EnumVariantData::Struct(fields) => {
                            for field in fields {
                                Self::resolve_type_aliases_in_type(&mut field.field_type, aliases);
                            }
                        }
                        ast::EnumVariantData::Unit => {}
                    }
                }
            }
            ast::ItemKind::Function(f) => {
                Self::resolve_type_aliases_in_generics(f.generics.as_mut(), aliases);
                for param in &mut f.parameters {
                    Self::resolve_type_aliases_in_type(&mut param.param_type, aliases);
                }
                if let Some(return_type) = &mut f.return_type {
                    Self::resolve_type_aliases_in_type(return_type, aliases);
                }
                Self::resolve_type_aliases_in_block(&mut f.body, aliases);
            }
            ast::ItemKind::Impl(impl_item) => {
                Self::resolve_type_aliases_in_type(&mut impl_item.self_type, aliases);
                // Later passes look `Self` up by a struct name, which a
                // pointer impl does not have, so its signatures spell it out.
                let with_self;
                let aliases = if matches!(*impl_item.self_type.kind, ast::TypeKind::Pointer(_)) {
                    let mut names = aliases.clone();
                    names.insert("Self".to_string(), impl_item.self_type.clone());
                    with_self = names;
                    &with_self
                } else {
                    aliases
                };
                Self::resolve_type_aliases_in_generics(impl_item.generics.as_mut(), aliases);
                if let Some(trait_ref) = &mut impl_item.trait_ref {
                    Self::resolve_type_aliases_in_trait_ref(trait_ref, aliases);
                }
                for member in &mut impl_item.items {
                    match member {
                        ast::ImplItemKind::Function(func) => {
                            Self::resolve_type_aliases_in_generics(func.generics.as_mut(), aliases);
                            for predicate in &mut func.body_bounds {
                                Self::resolve_type_aliases_in_predicate(predicate, aliases);
                            }
                            for param in &mut func.parameters {
                                Self::resolve_type_aliases_in_type(&mut param.param_type, aliases);
                            }
                            if let Some(return_type) = &mut func.return_type {
                                Self::resolve_type_aliases_in_type(return_type, aliases);
                            }
                            Self::resolve_type_aliases_in_block(&mut func.body, aliases);
                        }
                        ast::ImplItemKind::AssociatedType(assoc) => {
                            Self::resolve_type_aliases_in_type(&mut assoc.type_def, aliases);
                        }
                        ast::ImplItemKind::Cast(cast) => {
                            Self::resolve_type_aliases_in_type(&mut cast.target_type, aliases);
                            for param in &mut cast.parameters {
                                Self::resolve_type_aliases_in_type(&mut param.param_type, aliases);
                            }
                            Self::resolve_type_aliases_in_block(&mut cast.body, aliases);
                        }
                    }
                }
            }
            ast::ItemKind::Trait(trait_item) => {
                Self::resolve_type_aliases_in_generics(trait_item.generics.as_mut(), aliases);
                for bound in &mut trait_item.super_traits {
                    Self::resolve_type_aliases_in_trait_ref(&mut bound.trait_ref, aliases);
                }
                for member in &mut trait_item.items {
                    match member {
                        ast::TraitItemKind::Function(func) => {
                            Self::resolve_type_aliases_in_generics(func.generics.as_mut(), aliases);
                            for param in &mut func.parameters {
                                Self::resolve_type_aliases_in_type(&mut param.param_type, aliases);
                            }
                            if let Some(return_type) = &mut func.return_type {
                                Self::resolve_type_aliases_in_type(return_type, aliases);
                            }
                        }
                        ast::TraitItemKind::AssociatedType(assoc) => {
                            if let Some(default) = &mut assoc.default {
                                Self::resolve_type_aliases_in_type(default, aliases);
                            }
                        }
                        ast::TraitItemKind::AssociatedFunctionValue(fv) => {
                            for param in &mut fv.fn_type.parameters {
                                Self::resolve_type_aliases_in_type(param, aliases);
                            }
                            Self::resolve_type_aliases_in_type(
                                &mut fv.fn_type.return_type,
                                aliases,
                            );
                        }
                    }
                }
            }
            ast::ItemKind::ExternFunction(f) => {
                for param in &mut f.signature.parameters {
                    Self::resolve_type_aliases_in_type(&mut param.param_type, aliases);
                }
                if let Some(return_type) = &mut f.signature.return_type {
                    Self::resolve_type_aliases_in_type(return_type, aliases);
                }
            }
            ast::ItemKind::ExternVariable(v) => {
                Self::resolve_type_aliases_in_type(&mut v.var_type, aliases);
            }
            ast::ItemKind::GlobalVariable(v) => {
                Self::resolve_type_aliases_in_type(&mut v.var_type, aliases);
            }
            ast::ItemKind::TypeAlias(_) => {}
            _ => {}
        }
    }

    pub(crate) fn resolve_type_aliases_in_type(
        ty: &mut ast::Type,
        aliases: &HashMap<String, ast::Type>,
    ) {
        Self::resolve_type_aliases_in_type_with_visiting(ty, aliases, &mut HashSet::default());
    }

    fn resolve_type_aliases_in_type_with_visiting(
        ty: &mut ast::Type,
        aliases: &HashMap<String, ast::Type>,
        visiting: &mut HashSet<String>,
    ) {
        if let ast::TypeKind::Named(named) = ty.kind.as_ref()
            && named.path.len() == 1
            && named.generics.is_none()
            && let Some(alias_name) = named.path.first().map(|name| name.name.clone())
            && let Some(aliased) = aliases.get(&alias_name)
        {
            if !visiting.insert(alias_name.clone()) {
                return;
            }
            let mut expanded = aliased.clone();
            Self::resolve_type_aliases_in_type_with_visiting(&mut expanded, aliases, visiting);
            visiting.remove(&alias_name);
            *ty = expanded;
            return;
        }

        match ty.kind.as_mut() {
            ast::TypeKind::Named(named) => {
                if let Some(generics) = &mut named.generics {
                    for g in generics.iter_mut() {
                        Self::resolve_type_aliases_in_type_with_visiting(g, aliases, visiting);
                    }
                }
            }
            ast::TypeKind::Reference(r) => {
                Self::resolve_type_aliases_in_type_with_visiting(&mut r.inner, aliases, visiting)
            }
            ast::TypeKind::Pointer(p) => {
                Self::resolve_type_aliases_in_type_with_visiting(&mut p.inner, aliases, visiting)
            }
            ast::TypeKind::Slice(s) => Self::resolve_type_aliases_in_type_with_visiting(
                &mut s.element_type,
                aliases,
                visiting,
            ),
            ast::TypeKind::Array(array) => Self::resolve_type_aliases_in_type_with_visiting(
                &mut array.element_type,
                aliases,
                visiting,
            ),
            ast::TypeKind::Optional(inner) => {
                Self::resolve_type_aliases_in_type_with_visiting(inner, aliases, visiting)
            }
            ast::TypeKind::Function(f) => {
                for p in &mut f.parameters {
                    Self::resolve_type_aliases_in_type_with_visiting(p, aliases, visiting);
                }
                Self::resolve_type_aliases_in_type_with_visiting(
                    &mut f.return_type,
                    aliases,
                    visiting,
                );
            }
            ast::TypeKind::Tuple(items) => {
                for item in items.iter_mut() {
                    Self::resolve_type_aliases_in_type_with_visiting(item, aliases, visiting);
                }
            }
            _ => {}
        }
    }

    /// Bounds are compared with impls by their trait arguments, so both sides
    /// need the same expansion.
    fn resolve_type_aliases_in_generics(
        generics: Option<&mut ast::Generics>,
        aliases: &HashMap<String, ast::Type>,
    ) {
        let Some(generics) = generics else { return };
        for param in &mut generics.params {
            match param {
                ast::GenericParam::Type(param) => {
                    for bound in &mut param.bounds {
                        Self::resolve_type_aliases_in_trait_ref(&mut bound.trait_ref, aliases);
                    }
                    if let Some(default) = &mut param.default {
                        Self::resolve_type_aliases_in_type(default, aliases);
                    }
                }
                ast::GenericParam::Const { ty, .. } => {
                    Self::resolve_type_aliases_in_type(ty, aliases)
                }
                ast::GenericParam::Lifetime(_) => {}
            }
        }
        for predicate in generics
            .where_clause
            .iter_mut()
            .flat_map(|w| &mut w.predicates)
        {
            Self::resolve_type_aliases_in_predicate(predicate, aliases);
        }
    }

    fn resolve_type_aliases_in_predicate(
        predicate: &mut ast::WherePredicate,
        aliases: &HashMap<String, ast::Type>,
    ) {
        if let ast::WherePredicate::Type {
            bounded_type,
            bounds,
        } = predicate
        {
            Self::resolve_type_aliases_in_type(bounded_type, aliases);
            for bound in bounds {
                Self::resolve_type_aliases_in_trait_ref(&mut bound.trait_ref, aliases);
            }
        }
    }

    fn resolve_type_aliases_in_trait_ref(
        trait_ref: &mut ast::TraitRef,
        aliases: &HashMap<String, ast::Type>,
    ) {
        for ty in trait_ref.generics.iter_mut().flatten() {
            Self::resolve_type_aliases_in_type(ty, aliases);
        }
        for (_, ty) in &mut trait_ref.assoc_bindings {
            Self::resolve_type_aliases_in_type(ty, aliases);
        }
    }

    fn resolve_type_aliases_in_block(block: &mut ast::Block, aliases: &HashMap<String, ast::Type>) {
        for stmt in &mut block.statements {
            Self::resolve_type_aliases_in_statement(stmt, aliases);
        }
    }

    fn resolve_type_aliases_in_statement(
        stmt: &mut ast::Statement,
        aliases: &HashMap<String, ast::Type>,
    ) {
        match &mut stmt.kind {
            ast::StatementKind::Let(var) => {
                if let Some(type_ann) = &mut var.type_annotation {
                    Self::resolve_type_aliases_in_type(type_ann, aliases);
                }
                if let Some(initializer) = &mut var.initializer {
                    Self::resolve_type_aliases_in_expression(initializer, aliases);
                }
            }
            ast::StatementKind::Expression(expr) => {
                Self::resolve_type_aliases_in_expression(expr, aliases);
            }
            ast::StatementKind::Return(expr) => {
                if let Some(expr) = expr {
                    Self::resolve_type_aliases_in_expression(expr, aliases);
                }
            }
            ast::StatementKind::Block(block) => {
                Self::resolve_type_aliases_in_block(block, aliases);
            }
            ast::StatementKind::Break(_) | ast::StatementKind::Continue => {}
            ast::StatementKind::Defer(inner) => {
                Self::resolve_type_aliases_in_statement(inner, aliases);
            }
        }
    }

    fn resolve_type_aliases_in_expression(
        expr: &mut ast::Expression,
        aliases: &HashMap<String, ast::Type>,
    ) {
        use ast::ExpressionKind;
        match expr.kind.as_mut() {
            ExpressionKind::Lambda { parameters, body } => {
                for parameter in parameters {
                    if let Some(ty) = &mut parameter.type_annotation { Self::resolve_type_aliases_in_type(ty, aliases); }
                }
                Self::resolve_type_aliases_in_block(body, aliases);
            }
            ExpressionKind::Binary { left, right, .. } => {
                Self::resolve_type_aliases_in_expression(left, aliases);
                Self::resolve_type_aliases_in_expression(right, aliases);
            }
            ExpressionKind::Unary { operand, .. } | ExpressionKind::Postfix { operand, .. } => {
                Self::resolve_type_aliases_in_expression(operand, aliases);
            }
            ExpressionKind::Call {
                function,
                arguments,
            } => {
                Self::resolve_type_aliases_in_expression(function, aliases);
                for arg in arguments.iter_mut() {
                    Self::resolve_type_aliases_in_expression(arg, aliases);
                }
            }
            ExpressionKind::MethodCall {
                receiver,
                arguments,
                ..
            } => {
                Self::resolve_type_aliases_in_expression(receiver, aliases);
                for arg in arguments.iter_mut() {
                    Self::resolve_type_aliases_in_expression(arg, aliases);
                }
            }
            ExpressionKind::FieldAccess { object, .. } => {
                Self::resolve_type_aliases_in_expression(object, aliases);
            }
            ExpressionKind::Index { object, index } => {
                Self::resolve_type_aliases_in_expression(object, aliases);
                Self::resolve_type_aliases_in_expression(index, aliases);
            }
            ExpressionKind::Block(block) => {
                Self::resolve_type_aliases_in_block(block, aliases);
            }
            ExpressionKind::If {
                condition,
                then_branch,
                else_branch,
            } => {
                Self::resolve_type_aliases_in_expression(condition, aliases);
                Self::resolve_type_aliases_in_block(then_branch, aliases);
                if let Some(else_branch) = else_branch {
                    Self::resolve_type_aliases_in_block(else_branch, aliases);
                }
            }
            ExpressionKind::While { condition, body } => {
                Self::resolve_type_aliases_in_expression(condition, aliases);
                Self::resolve_type_aliases_in_block(body, aliases);
            }
            ExpressionKind::ForIn {
                iterable,
                body,
                item_type,
                ..
            } => {
                Self::resolve_type_aliases_in_expression(iterable, aliases);
                if let Some(item_type) = item_type {
                    Self::resolve_type_aliases_in_type(item_type, aliases);
                }
                Self::resolve_type_aliases_in_block(body, aliases);
            }
            ExpressionKind::For {
                init,
                condition,
                increment,
                body,
            } => {
                if let Some(type_ann) = &mut init.type_annotation {
                    Self::resolve_type_aliases_in_type(type_ann, aliases);
                }
                if let Some(init_expr) = &mut init.initializer {
                    Self::resolve_type_aliases_in_expression(init_expr, aliases);
                }
                Self::resolve_type_aliases_in_expression(condition, aliases);
                Self::resolve_type_aliases_in_expression(increment, aliases);
                Self::resolve_type_aliases_in_block(body, aliases);
            }
            ExpressionKind::Match { expression, arms } => {
                Self::resolve_type_aliases_in_expression(expression, aliases);
                for arm in arms.iter_mut() {
                    if let Some(guard) = &mut arm.guard {
                        Self::resolve_type_aliases_in_expression(guard, aliases);
                    }
                    Self::resolve_type_aliases_in_expression(&mut arm.body, aliases);
                }
            }
            ExpressionKind::Cast {
                expression,
                target_type,
            } => {
                Self::resolve_type_aliases_in_type(target_type, aliases);
                Self::resolve_type_aliases_in_expression(expression, aliases);
            }
            ExpressionKind::Move(inner) => {
                Self::resolve_type_aliases_in_expression(inner, aliases);
            }
            ExpressionKind::Reference { expression, .. } => {
                Self::resolve_type_aliases_in_expression(expression, aliases);
            }
            ExpressionKind::Comptime(inner) => {
                Self::resolve_type_aliases_in_expression(inner, aliases);
            }
            ExpressionKind::TypeName(ty) => {
                Self::resolve_type_aliases_in_type(ty, aliases);
            }
            ExpressionKind::Array(items) | ExpressionKind::Tuple(items) => {
                for item in items.iter_mut() {
                    Self::resolve_type_aliases_in_expression(item, aliases);
                }
            }
            ExpressionKind::MacroCall { args, .. } => {
                for arg in args.iter_mut() {
                    if let ast::MacroArg::Type(ty) = arg {
                        Self::resolve_type_aliases_in_type(ty, aliases);
                    }
                }
            }
            _ => {}
        }
    }

    fn variant_payload(variant_data: &ast::EnumVariantData) -> Vec<ast::Type> {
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
                .insert(variant.name.name.clone(), VariantInfo { payload })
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
            type_params: enum_item
                .generics
                .as_ref()
                .map(|generics| {
                    generics
                        .params
                        .iter()
                        .filter_map(|param| {
                            if let ast::GenericParam::Type(type_param) = param {
                                Some(type_param.name.name.clone())
                            } else {
                                None
                            }
                        })
                        .collect::<Vec<_>>()
                })
                .unwrap_or_default(),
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

    fn enum_backing_type(&self, ty: &Type) -> Option<ast::PrimitiveType> {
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
        self.moved_locals.push(HashSet::default());
        self.static_vars.push(HashSet::default());
        self.volatile_vars.push(HashSet::default());
    }

    fn pop_scope(&mut self) {
        self.scopes.pop();
        self.moved_locals.pop();
        self.static_vars.pop();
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

    fn mark_moved(&mut self, name: &str) {
        if let Some(scope) = self.moved_locals.last_mut() {
            scope.insert(name.to_string());
        }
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

fn choose_enum_backing_type(min_value: i128, max_value: i128) -> ast::PrimitiveType {
    if min_value < 0 {
        if min_value >= i8::MIN as i128 && max_value <= i8::MAX as i128 {
            ast::PrimitiveType::I8
        } else if min_value >= i16::MIN as i128 && max_value <= i16::MAX as i128 {
            ast::PrimitiveType::I16
        } else if min_value >= i32::MIN as i128 && max_value <= i32::MAX as i128 {
            ast::PrimitiveType::I32
        } else if min_value >= i64::MIN as i128 && max_value <= i64::MAX as i128 {
            ast::PrimitiveType::I64
        } else {
            ast::PrimitiveType::I128
        }
    } else if max_value <= u8::MAX as i128 {
        ast::PrimitiveType::U8
    } else if max_value <= u16::MAX as i128 {
        ast::PrimitiveType::U16
    } else if max_value <= u32::MAX as i128 {
        ast::PrimitiveType::U32
    } else if max_value <= u64::MAX as i128 {
        ast::PrimitiveType::U64
    } else {
        ast::PrimitiveType::U128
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

/// After type checking, fills in `iterator_type` and `item_type` on all ForIn AST nodes
/// using the resolved iterator types collected during type checking.
pub fn populate_for_in_iterator_types(
    program: &mut ast::Program,
    resolved_iter_types: &IterationTypes,
) {
    for item in &mut program.items {
        populate_item_for_in_types(item, resolved_iter_types);
    }
}

/// After type checking, rewrites bare enum constructors (`Some(x)`, `None`,
/// `Ok(x)`, `Err(x)`) into typed `Enum<V>.Variant(...)` constructions using the
/// expected-type inference recorded during typeck.
pub fn rewrite_bare_constructors(
    program: &mut ast::Program,
    rewrites: &HashMap<(u32, usize, usize), BareConstructorRewrite>,
) {
    for item in &mut program.items {
        rewrite_item_bare_constructors(item, rewrites);
    }
}

/// Materialize inferred `let x = expr;` bindings as annotated lets.
/// Runs after type checking so every downstream consumer (escape/move/borrow
/// checks, monomorphization substitution, codegen) sees a plain annotated
/// binding instead of having to handle inference itself.
pub fn populate_inferred_let_types(
    program: &mut ast::Program,
    inferred: &HashMap<InferredLetKey, (Type, Span)>,
) {
    for item in &mut program.items {
        match &mut item.kind {
            ast::ItemKind::Function(func) => {
                populate_block_inferred_let_types(&mut func.body, inferred)
            }
            ast::ItemKind::Impl(impl_item) => {
                for member in &mut impl_item.items {
                    if let ast::ImplItemKind::Function(func) = member {
                        populate_block_inferred_let_types(&mut func.body, inferred);
                    }
                }
            }
            ast::ItemKind::Macro(def) => populate_block_inferred_let_types(&mut def.body, inferred),
            _ => {}
        }
    }
}

fn populate_block_inferred_let_types(
    block: &mut ast::Block,
    inferred: &HashMap<InferredLetKey, (Type, Span)>,
) {
    for stmt in &mut block.statements {
        populate_statement_inferred_let_types(stmt, inferred);
    }
}

fn populate_statement_inferred_let_types(
    stmt: &mut ast::Statement,
    inferred: &HashMap<InferredLetKey, (Type, Span)>,
) {
    if let ast::StatementKind::Let(let_stmt) = &mut stmt.kind
        && let_stmt.type_annotation.is_none()
        && let Some((ty, _name_span)) = inferred.get(&inferred_let_key(stmt.span))
    {
        let_stmt.type_annotation = Some(ty.to_ast());
    }
    // Recurse into nested statement positions regardless of whether this
    // statement itself was an inferred binding.
    match &mut stmt.kind {
        ast::StatementKind::Block(block) => populate_block_inferred_let_types(block, inferred),
        ast::StatementKind::Defer(inner) => {
            populate_statement_inferred_let_types(inner, inferred);
        }
        ast::StatementKind::Let(let_stmt) => {
            if let Some(init) = &mut let_stmt.initializer {
                populate_expr_blocks_inferred_let_types(init, inferred);
            }
        }
        ast::StatementKind::Expression(expr)
        | ast::StatementKind::Return(Some(expr))
        | ast::StatementKind::Break(Some(expr)) => {
            populate_expr_blocks_inferred_let_types(expr, inferred);
        }
        _ => {}
    }
}

/// Inferred lets nested inside block-valued expressions (if/while/match/for
/// bodies and blocks).
fn populate_expr_blocks_inferred_let_types(
    expr: &mut ast::Expression,
    inferred: &HashMap<InferredLetKey, (Type, Span)>,
) {
    match expr.kind.as_mut() {
        ast::ExpressionKind::Block(block) | ast::ExpressionKind::Lambda { body: block, .. } => {
            populate_block_inferred_let_types(block, inferred);
        }
        ast::ExpressionKind::If {
            condition,
            then_branch,
            else_branch,
        } => {
            populate_expr_blocks_inferred_let_types(condition, inferred);
            populate_block_inferred_let_types(then_branch, inferred);
            if let Some(else_block) = else_branch {
                populate_block_inferred_let_types(else_block, inferred);
            }
        }
        ast::ExpressionKind::Ternary {
            condition,
            then_expr,
            else_expr,
        } => {
            populate_expr_blocks_inferred_let_types(condition, inferred);
            populate_expr_blocks_inferred_let_types(then_expr, inferred);
            populate_expr_blocks_inferred_let_types(else_expr, inferred);
        }
        ast::ExpressionKind::While { condition, body } => {
            populate_expr_blocks_inferred_let_types(condition, inferred);
            populate_block_inferred_let_types(body, inferred);
        }
        ast::ExpressionKind::For {
            init,
            condition,
            increment,
            body,
        } => {
            // `check_let` keys the counter by its pattern span: the loop's
            // initializer has no statement span of its own.
            if init.type_annotation.is_none()
                && let Some((ty, _)) = inferred.get(&inferred_let_key(init.pattern.span))
            {
                init.type_annotation = Some(ty.to_ast());
            }
            if let Some(initializer) = &mut init.initializer {
                populate_expr_blocks_inferred_let_types(initializer, inferred);
            }
            populate_expr_blocks_inferred_let_types(condition, inferred);
            populate_expr_blocks_inferred_let_types(increment, inferred);
            populate_block_inferred_let_types(body, inferred);
        }
        ast::ExpressionKind::Match { expression, arms } => {
            populate_expr_blocks_inferred_let_types(expression, inferred);
            for arm in arms {
                // Arm bodies are block-valued: recurse through the block.
                populate_expr_blocks_inferred_let_types(&mut arm.body, inferred);
            }
        }
        ast::ExpressionKind::ForIn { iterable, body, .. } => {
            populate_expr_blocks_inferred_let_types(iterable, inferred);
            populate_block_inferred_let_types(body, inferred);
        }
        ast::ExpressionKind::Binary { left, right, .. } => {
            populate_expr_blocks_inferred_let_types(left, inferred);
            populate_expr_blocks_inferred_let_types(right, inferred);
        }
        ast::ExpressionKind::Unary { operand, .. }
        | ast::ExpressionKind::Postfix { operand, .. }
        | ast::ExpressionKind::Move(operand)
        | ast::ExpressionKind::Comptime(operand)
        | ast::ExpressionKind::Reference {
            expression: operand,
            ..
        }
        | ast::ExpressionKind::Launch(operand)
        | ast::ExpressionKind::Wait(operand)
        | ast::ExpressionKind::Cast {
            expression: operand,
            ..
        } => {
            populate_expr_blocks_inferred_let_types(operand, inferred);
        }
        ast::ExpressionKind::FieldAccess { object, .. }
        | ast::ExpressionKind::Index { object, .. } => {
            populate_expr_blocks_inferred_let_types(object, inferred);
        }
        ast::ExpressionKind::MethodCall {
            receiver,
            arguments,
            ..
        } => {
            populate_expr_blocks_inferred_let_types(receiver, inferred);
            for arg in arguments {
                populate_expr_blocks_inferred_let_types(arg, inferred);
            }
        }
        ast::ExpressionKind::Call {
            function,
            arguments,
        } => {
            populate_expr_blocks_inferred_let_types(function, inferred);
            for arg in arguments {
                populate_expr_blocks_inferred_let_types(arg, inferred);
            }
        }
        ast::ExpressionKind::Literal(_)
        | ast::ExpressionKind::Identifier(_)
        | ast::ExpressionKind::TypeName(_)
        | ast::ExpressionKind::Asm { .. }
        | ast::ExpressionKind::EnumVariant { .. } => {}
        _ => {}
    }
}

fn rewrite_item_bare_constructors(
    item: &mut ast::Item,
    rewrites: &HashMap<(u32, usize, usize), BareConstructorRewrite>,
) {
    match &mut item.kind {
        ast::ItemKind::Function(func) => {
            rewrite_block_bare_constructors(&mut func.body, rewrites);
        }
        ast::ItemKind::Impl(impl_item) => {
            for member in &mut impl_item.items {
                if let ast::ImplItemKind::Function(func) = member {
                    rewrite_block_bare_constructors(&mut func.body, rewrites);
                }
            }
        }
        ast::ItemKind::Macro(def) => {
            rewrite_block_bare_constructors(&mut def.body, rewrites);
        }
        _ => {}
    }
}

fn rewrite_block_bare_constructors(
    block: &mut ast::Block,
    rewrites: &HashMap<(u32, usize, usize), BareConstructorRewrite>,
) {
    for stmt in &mut block.statements {
        rewrite_statement_bare_constructors(stmt, rewrites);
    }
}

fn rewrite_statement_bare_constructors(
    stmt: &mut ast::Statement,
    rewrites: &HashMap<(u32, usize, usize), BareConstructorRewrite>,
) {
    match &mut stmt.kind {
        ast::StatementKind::Expression(expr)
        | ast::StatementKind::Return(Some(expr))
        | ast::StatementKind::Break(Some(expr)) => {
            rewrite_expression_bare_constructors(expr, rewrites);
        }
        ast::StatementKind::Let(let_stmt) => {
            if let Some(init) = &mut let_stmt.initializer {
                rewrite_expression_bare_constructors(init, rewrites);
            }
        }
        ast::StatementKind::Block(block) => rewrite_block_bare_constructors(block, rewrites),
        ast::StatementKind::Defer(inner) => {
            rewrite_statement_bare_constructors(inner, rewrites);
        }
        ast::StatementKind::Return(None) | ast::StatementKind::Break(None) => {}
        ast::StatementKind::Continue => {}
    }
}

fn rewrite_expression_bare_constructors(
    expr: &mut ast::Expression,
    rewrites: &HashMap<(u32, usize, usize), BareConstructorRewrite>,
) {
    let key = (expr.span.file, expr.span.start, expr.span.end);
    if let Some(rewrite) = rewrites.get(&key).cloned() {
        // Prefer the type recorded on the expression itself: rewrites are
        // keyed by span, which a generic body and its instances share, and
        // the recorded type is the one substituted for this instance (#179).
        let recorded = expr.ty.get().filter(|ty| {
            matches!(ty.kind.as_ref(), ast::TypeKind::Named(named)
                if named.path.last().is_some_and(|last| last.name == rewrite.enum_name))
        });
        let receiver_ty = recorded.unwrap_or_else(|| ast::Type {
            kind: Box::new(ast::TypeKind::Named(ast::NamedType {
                path: vec![ast::Identifier {
                    name: rewrite.enum_name.clone(),
                    span: expr.span,
                }],
                generics: if rewrite.generics.is_empty() {
                    None
                } else {
                    Some(rewrite.generics.clone())
                },
            })),
            span: expr.span,
        });
        // The rewritten nodes carry the types typeck resolved: the
        // receiver names the enum type the whole expression already has.
        let receiver = ast::Expression {
            kind: Box::new(ast::ExpressionKind::TypeName(receiver_ty.clone())),
            span: expr.span,
            ty: Default::default(),
        };
        receiver.ty.set(receiver_ty);
        let mut args: Vec<ast::Expression> = match expr.kind.as_ref() {
            ast::ExpressionKind::Call { arguments, .. }
            | ast::ExpressionKind::MethodCall { arguments, .. } => arguments.clone(),
            _ => Vec::new(),
        };
        for arg in &mut args {
            rewrite_expression_bare_constructors(arg, rewrites);
        }
        let final_args = if rewrite.variant == "Err" && args.len() == 2 {
            let mut it = args.into_iter();
            let code_arg = it.next().unwrap();
            let msg_arg = it.next().unwrap();
            // `Err(code, msg)` becomes `Error.new((i64)code, msg)`: literal
            // operands take those parameter types.
            record_literal_type(&code_arg, &Type::Primitive(ast::PrimitiveType::I64));
            record_literal_type(&msg_arg, &Type::Primitive(ast::PrimitiveType::Str));
            let cast_code = ast::Expression {
                kind: Box::new(ast::ExpressionKind::Cast {
                    expression: Box::new(code_arg),
                    target_type: Box::new(ast::Type {
                        kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::I64)),
                        span: expr.span,
                    }),
                }),
                span: expr.span,
                ty: Default::default(),
            };
            cast_code.ty.set(ast::Type {
                kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::I64)),
                span: expr.span,
            });
            let error_type = ast::Type {
                kind: Box::new(ast::TypeKind::Named(ast::NamedType {
                    path: vec![ast::Identifier {
                        name: "Error".to_string(),
                        span: expr.span,
                    }],
                    generics: None,
                })),
                span: expr.span,
            };
            let error_receiver = ast::Expression {
                kind: Box::new(ast::ExpressionKind::TypeName(ast::Type {
                    kind: Box::new(ast::TypeKind::Named(ast::NamedType {
                        path: vec![ast::Identifier {
                            name: "Error".to_string(),
                            span: expr.span,
                        }],
                        generics: None,
                    })),
                    span: expr.span,
                })),
                span: expr.span,
                ty: Default::default(),
            };
            error_receiver.ty.set(error_type.clone());
            let error_call = ast::Expression {
                kind: Box::new(ast::ExpressionKind::MethodCall {
                    receiver: Box::new(error_receiver),
                    method: ast::Identifier {
                        name: "new".to_string(),
                        span: expr.span,
                    },
                    arguments: vec![cast_code, msg_arg],
                }),
                span: expr.span,
                ty: Default::default(),
            };
            error_call.ty.set(error_type);
            vec![error_call]
        } else {
            args
        };
        if final_args.is_empty() && matches!(expr.kind.as_ref(), ast::ExpressionKind::Identifier(_))
        {
            *expr.kind = ast::ExpressionKind::FieldAccess {
                object: Box::new(receiver),
                field: ast::Identifier {
                    name: rewrite.variant.clone(),
                    span: expr.span,
                },
            };
        } else {
            *expr.kind = ast::ExpressionKind::MethodCall {
                receiver: Box::new(receiver),
                method: ast::Identifier {
                    name: rewrite.variant.clone(),
                    span: expr.span,
                },
                arguments: final_args,
            };
        }
        return;
    }
    match expr.kind.as_mut() {
        ast::ExpressionKind::Block(block) | ast::ExpressionKind::Lambda { body: block, .. } => {
            rewrite_block_bare_constructors(block, rewrites);
        }
        ast::ExpressionKind::If {
            condition,
            then_branch,
            else_branch,
        } => {
            rewrite_expression_bare_constructors(condition, rewrites);
            rewrite_block_bare_constructors(then_branch, rewrites);
            if let Some(else_block) = else_branch {
                rewrite_block_bare_constructors(else_block, rewrites);
            }
        }
        ast::ExpressionKind::Ternary {
            condition,
            then_expr,
            else_expr,
        } => {
            rewrite_expression_bare_constructors(condition, rewrites);
            rewrite_expression_bare_constructors(then_expr, rewrites);
            rewrite_expression_bare_constructors(else_expr, rewrites);
        }
        ast::ExpressionKind::UnwrapOr { value, fallback } => {
            rewrite_expression_bare_constructors(value, rewrites);
            rewrite_expression_bare_constructors(fallback, rewrites);
        }
        ast::ExpressionKind::While { condition, body } => {
            rewrite_expression_bare_constructors(condition, rewrites);
            rewrite_block_bare_constructors(body, rewrites);
        }
        ast::ExpressionKind::For {
            condition, body, ..
        } => {
            rewrite_expression_bare_constructors(condition, rewrites);
            rewrite_block_bare_constructors(body, rewrites);
        }
        ast::ExpressionKind::Binary { left, right, .. } => {
            rewrite_expression_bare_constructors(left, rewrites);
            rewrite_expression_bare_constructors(right, rewrites);
        }
        ast::ExpressionKind::Unary { operand, .. }
        | ast::ExpressionKind::Postfix { operand, .. }
        | ast::ExpressionKind::Move(operand)
        | ast::ExpressionKind::Comptime(operand)
        | ast::ExpressionKind::Reference {
            expression: operand,
            ..
        }
        | ast::ExpressionKind::Launch(operand)
        | ast::ExpressionKind::Wait(operand) => {
            rewrite_expression_bare_constructors(operand, rewrites);
        }
        ast::ExpressionKind::Cast { expression, .. } => {
            rewrite_expression_bare_constructors(expression, rewrites);
        }
        ast::ExpressionKind::FieldAccess { object, .. } => {
            rewrite_expression_bare_constructors(object, rewrites);
        }
        ast::ExpressionKind::Index { object, index, .. } => {
            rewrite_expression_bare_constructors(object, rewrites);
            rewrite_expression_bare_constructors(index, rewrites);
        }
        ast::ExpressionKind::Slice {
            object,
            start,
            end,
            step,
            ..
        } => {
            rewrite_expression_bare_constructors(object, rewrites);
            if let Some(s) = start {
                rewrite_expression_bare_constructors(s, rewrites);
            }
            if let Some(e) = end {
                rewrite_expression_bare_constructors(e, rewrites);
            }
            if let Some(st) = step {
                rewrite_expression_bare_constructors(st, rewrites);
            }
        }
        ast::ExpressionKind::MethodCall {
            receiver,
            arguments,
            ..
        } => {
            rewrite_expression_bare_constructors(receiver, rewrites);
            for arg in arguments {
                rewrite_expression_bare_constructors(arg, rewrites);
            }
        }
        ast::ExpressionKind::Call {
            function,
            arguments,
        } => {
            rewrite_expression_bare_constructors(function, rewrites);
            for arg in arguments {
                rewrite_expression_bare_constructors(arg, rewrites);
            }
        }
        ast::ExpressionKind::StructLiteral { fields, .. } => {
            for field in fields {
                rewrite_expression_bare_constructors(&mut field.value, rewrites);
            }
        }
        ast::ExpressionKind::Array(elements) | ast::ExpressionKind::Tuple(elements) => {
            for element in elements {
                rewrite_expression_bare_constructors(element, rewrites);
            }
        }
        ast::ExpressionKind::Initializer { items, .. } => {
            for item in items {
                match item {
                    ast::InitializerItem::Positional(expr)
                    | ast::InitializerItem::Field { value: expr, .. } => {
                        rewrite_expression_bare_constructors(expr, rewrites);
                    }
                    ast::InitializerItem::Index { index, value, .. } => {
                        rewrite_expression_bare_constructors(index, rewrites);
                        rewrite_expression_bare_constructors(value, rewrites);
                    }
                }
            }
        }
        ast::ExpressionKind::Match { expression, arms } => {
            rewrite_expression_bare_constructors(expression, rewrites);
            for arm in arms {
                rewrite_expression_bare_constructors(&mut arm.body, rewrites);
            }
        }
        ast::ExpressionKind::MacroCall { args, .. } => {
            for arg in args {
                if let ast::MacroArg::Expression(expr) = arg {
                    rewrite_expression_bare_constructors(expr, rewrites);
                }
            }
        }
        ast::ExpressionKind::ForIn { iterable, body, .. } => {
            rewrite_expression_bare_constructors(iterable, rewrites);
            rewrite_block_bare_constructors(body, rewrites);
        }
        ast::ExpressionKind::Literal(_)
        | ast::ExpressionKind::Identifier(_)
        | ast::ExpressionKind::TypeName(_)
        | ast::ExpressionKind::Asm { .. }
        | ast::ExpressionKind::EnumVariant { .. } => {}
    }
}

fn populate_item_for_in_types(
    item: &mut ast::Item,
    resolved_iter_types: &IterationTypes,
) {
    match &mut item.kind {
        ast::ItemKind::Function(func) => {
            populate_block_for_in_types(&mut func.body, resolved_iter_types);
        }
        ast::ItemKind::Impl(impl_item) => {
            for member in &mut impl_item.items {
                if let ast::ImplItemKind::Function(func) = member {
                    populate_block_for_in_types(&mut func.body, resolved_iter_types);
                }
            }
        }
        ast::ItemKind::Macro(def) => {
            populate_block_for_in_types(&mut def.body, resolved_iter_types);
        }
        _ => {}
    }
}

fn populate_block_for_in_types(
    block: &mut ast::Block,
    resolved_iter_types: &IterationTypes,
) {
    for stmt in &mut block.statements {
        populate_statement_for_in_types(stmt, resolved_iter_types);
    }
}

fn populate_statement_for_in_types(
    stmt: &mut ast::Statement,
    resolved_iter_types: &IterationTypes,
) {
    match &mut stmt.kind {
        ast::StatementKind::Expression(expr) => {
            populate_expression_for_in_types(expr, resolved_iter_types);
        }
        ast::StatementKind::Let(let_stmt) => {
            if let Some(init) = &mut let_stmt.initializer {
                populate_expression_for_in_types(init, resolved_iter_types);
            }
        }
        ast::StatementKind::Block(block) => {
            populate_block_for_in_types(block, resolved_iter_types);
        }
        ast::StatementKind::Return(expr) => {
            if let Some(expr) = expr {
                populate_expression_for_in_types(expr, resolved_iter_types);
            }
        }
        ast::StatementKind::Defer(inner) => {
            populate_statement_for_in_types(inner, resolved_iter_types);
        }
        ast::StatementKind::Break(expr) => {
            if let Some(expr) = expr {
                populate_expression_for_in_types(expr, resolved_iter_types);
            }
        }
        ast::StatementKind::Continue => {}
    }
}

fn populate_expression_for_in_types(
    expr: &mut ast::Expression,
    resolved_iter_types: &IterationTypes,
) {
    match expr.kind.as_mut() {
        ast::ExpressionKind::ForIn {
            iterator_type,
            item_type,
            iterable,
            body,
            ..
        } => {
            if let Some(types) =
                resolved_iter_types.get(&(expr.span.file, expr.span.start, expr.span.end))
            {
                *iterator_type = Some(Box::new(types.iterator.clone()));
                if item_type.is_none() {
                    *item_type = types.item.clone().map(Box::new);
                }
            }
            // A for-in nested in the iterable or the body needs its own
            // iterator type too (#172).
            populate_expression_for_in_types(iterable, resolved_iter_types);
            populate_block_for_in_types(body, resolved_iter_types);
        }
        ast::ExpressionKind::Block(block) => {
            populate_block_for_in_types(block, resolved_iter_types);
        }
        ast::ExpressionKind::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => {
            populate_expression_for_in_types(condition, resolved_iter_types);
            populate_block_for_in_types(then_branch, resolved_iter_types);
            if let Some(else_block) = else_branch {
                populate_block_for_in_types(else_block, resolved_iter_types);
            }
        }
        ast::ExpressionKind::While {
            condition, body, ..
        } => {
            populate_expression_for_in_types(condition, resolved_iter_types);
            populate_block_for_in_types(body, resolved_iter_types);
        }
        ast::ExpressionKind::For {
            condition, body, ..
        } => {
            populate_expression_for_in_types(condition, resolved_iter_types);
            populate_block_for_in_types(body, resolved_iter_types);
        }
        ast::ExpressionKind::Binary { left, right, .. } => {
            populate_expression_for_in_types(left, resolved_iter_types);
            populate_expression_for_in_types(right, resolved_iter_types);
        }
        ast::ExpressionKind::Unary { operand, .. } => {
            populate_expression_for_in_types(operand, resolved_iter_types);
        }
        ast::ExpressionKind::Postfix { operand, .. } => {
            populate_expression_for_in_types(operand, resolved_iter_types);
        }
        ast::ExpressionKind::Cast { expression, .. } => {
            populate_expression_for_in_types(expression, resolved_iter_types);
        }
        ast::ExpressionKind::StructLiteral { fields, .. } => {
            for field in fields {
                populate_expression_for_in_types(&mut field.value, resolved_iter_types);
            }
        }
        ast::ExpressionKind::FieldAccess { object, .. } => {
            populate_expression_for_in_types(object, resolved_iter_types);
        }
        ast::ExpressionKind::Index { object, index, .. } => {
            populate_expression_for_in_types(object, resolved_iter_types);
            populate_expression_for_in_types(index, resolved_iter_types);
        }
        ast::ExpressionKind::Slice {
            object,
            start,
            end,
            step,
            ..
        } => {
            populate_expression_for_in_types(object, resolved_iter_types);
            if let Some(s) = start {
                populate_expression_for_in_types(s, resolved_iter_types);
            }
            if let Some(e) = end {
                populate_expression_for_in_types(e, resolved_iter_types);
            }
            if let Some(st) = step {
                populate_expression_for_in_types(st, resolved_iter_types);
            }
        }
        ast::ExpressionKind::MethodCall {
            receiver,
            arguments,
            ..
        } => {
            populate_expression_for_in_types(receiver, resolved_iter_types);
            for arg in arguments {
                populate_expression_for_in_types(arg, resolved_iter_types);
            }
        }
        ast::ExpressionKind::Call {
            function,
            arguments,
            ..
        } => {
            populate_expression_for_in_types(function, resolved_iter_types);
            for arg in arguments {
                populate_expression_for_in_types(arg, resolved_iter_types);
            }
        }
        ast::ExpressionKind::Array(elements) => {
            for element in elements {
                populate_expression_for_in_types(element, resolved_iter_types);
            }
        }
        ast::ExpressionKind::Tuple(elements) => {
            for element in elements {
                populate_expression_for_in_types(element, resolved_iter_types);
            }
        }
        ast::ExpressionKind::Initializer { items, .. } => {
            for item in items {
                match item {
                    ast::InitializerItem::Positional(expr) => {
                        populate_expression_for_in_types(expr, resolved_iter_types);
                    }
                    ast::InitializerItem::Field { value, .. } => {
                        populate_expression_for_in_types(value, resolved_iter_types);
                    }
                    ast::InitializerItem::Index { index, value, .. } => {
                        populate_expression_for_in_types(index, resolved_iter_types);
                        populate_expression_for_in_types(value, resolved_iter_types);
                    }
                }
            }
        }
        ast::ExpressionKind::Match {
            expression, arms, ..
        } => {
            populate_expression_for_in_types(expression, resolved_iter_types);
            for arm in arms {
                populate_expression_for_in_types(&mut arm.body, resolved_iter_types);
            }
        }
        ast::ExpressionKind::MacroCall { args, .. } => {
            for arg in args {
                if let ast::MacroArg::Expression(expr) = arg {
                    populate_expression_for_in_types(expr, resolved_iter_types);
                }
            }
        }
        ast::ExpressionKind::Lambda { body, .. } => {
            populate_block_for_in_types(body, resolved_iter_types);
        }
        ast::ExpressionKind::Ternary {
            condition,
            then_expr,
            else_expr,
        } => {
            populate_expression_for_in_types(condition, resolved_iter_types);
            populate_expression_for_in_types(then_expr, resolved_iter_types);
            populate_expression_for_in_types(else_expr, resolved_iter_types);
        }
        _ => {}
    }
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
fn record_literal_type(expression: &ast::Expression, ty: &Type) {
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
    use crate::{lexer, parser::Parser, symbol_table::CompilerSymbolTable};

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
        let tokens = lexer::lex(source).expect("probe should lex");
        let (mut program, errors) = Parser::new(tokens).parse_program();
        assert!(errors.is_empty(), "probe should parse: {errors:?}");
        TypeChecker::resolve_type_aliases_in_program(&mut program);
        let (errors, _) =
            TypeChecker::new().check_program_with_table(&program, &mut CompilerSymbolTable::new());
        errors.into_iter().map(|error| error.message).collect()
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
        let (mut program, errors) = Parser::new(tokens).parse_program();
        assert!(errors.is_empty(), "probe should parse: {errors:?}");
        let tokens = lexer::lex_with_source(source_b, 22).expect("probe should lex");
        let (second_program, errors) = Parser::new(tokens).parse_program();
        assert!(errors.is_empty(), "probe should parse: {errors:?}");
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

    /// Instantiating `go<S>` must request `S.echo` with the literal's type.
    /// The request used to be dropped after the bound was checked (#198).
    #[test]
    fn bound_method_instantiation_requests_the_method() {
        use crate::semantic::monomorph::MonomorphRequest;
        let source = "trait Echo { U echo<U>(&self, U value); }\n\
             struct S { i64 x; }\n\
             impl Echo for S { U echo<U>(&self, U value) { return value; } }\n\
             i64 go<T{Echo}>(&T v) { return v.echo(5); }\n\
             i32 main() { S s = { .x = 4 }; return (i32)go(&s) - 5; }\n";
        let tokens = lexer::lex(source).expect("probe should lex");
        let (mut program, parse_errors) = Parser::new(tokens).parse_program();
        assert!(parse_errors.is_empty(), "{parse_errors:?}");
        TypeChecker::resolve_type_aliases_in_program(&mut program);
        let (errors, mut requests) =
            TypeChecker::new().check_program_with_table(&program, &mut CompilerSymbolTable::new());
        assert!(
            errors.is_empty(),
            "{:?}",
            errors.iter().map(|error| &error.message).collect::<Vec<_>>()
        );
        assert!(
            requests.iter().any(|request| matches!(
                request,
                MonomorphRequest::ImplMethod { method, .. } if method.name.name == "echo"
            )),
            "expected a monomorph request for echo, got {} requests",
            requests.len()
        );
        crate::semantic::monomorph::refresh_monomorph_bodies(&mut requests, &program);
        crate::semantic::monomorph::append_monomorphs(&mut program, &requests, &[]);
        let mut specialized = false;
        for item in &program.items {
            let crate::parser::ast::ItemKind::Function(function) = &item.kind else {
                continue;
            };
            if function.generics.is_some() {
                continue;
            }
            function.body.for_each_expression(&mut |expr| {
                if let crate::parser::ast::ExpressionKind::MethodCall { method, .. } =
                    expr.kind.as_ref()
                    && method.name != "echo"
                    && method.name.contains("echo")
                {
                    specialized = true;
                }
            });
        }
        assert!(specialized, "the concrete call still names the generic method");
    }

    /// Two macro expansions of one generic call share a source range and
    /// differ by expansion id. Both requests are kept, and both call sites
    /// are rewritten.
    #[test]
    fn macro_expansions_keep_distinct_generic_calls() {
        use crate::semantic::monomorph::MonomorphRequest;
        let source = "macro call_id(v) { return id(v); }\n\
             i64 id<T>(T value) { return 1; }\n\
             i32 main() {\n\
             i64 a = @call_id((i64)3);\n\
             i64 b = @call_id((i64)4);\n\
             return (i32)(a + b);\n\
             }\n";
        let tokens = lexer::lex(source).expect("probe should lex");
        let (mut program, parse_errors) = Parser::new(tokens).parse_program();
        assert!(parse_errors.is_empty(), "{parse_errors:?}");
        let macro_errors = crate::semantic::macro_expand::expand_macros_in_program(&mut program);
        assert!(macro_errors.is_empty(), "{macro_errors:?}");
        TypeChecker::resolve_type_aliases_in_program(&mut program);
        let (errors, mut requests) =
            TypeChecker::new().check_program_with_table(&program, &mut CompilerSymbolTable::new());
        assert!(
            errors.is_empty(),
            "{:?}",
            errors.iter().map(|error| &error.message).collect::<Vec<_>>()
        );
        let id_sites = requests
            .iter()
            .filter(|request| {
                matches!(
                    request,
                    MonomorphRequest::Function { source, .. } if source.name.name == "id"
                )
            })
            .count();
        assert_eq!(id_sites, 2, "each expansion is its own monomorph request");
        crate::semantic::monomorph::refresh_monomorph_bodies(&mut requests, &program);
        crate::semantic::monomorph::append_monomorphs(&mut program, &requests, &[]);
        let mut specialized = 0;
        for item in &program.items {
            let crate::parser::ast::ItemKind::Function(function) = &item.kind else {
                continue;
            };
            if function.name.name != "main" {
                continue;
            }
            function.body.for_each_expression(&mut |expr| {
                if let crate::parser::ast::ExpressionKind::Call { function, .. } =
                    expr.kind.as_ref()
                    && let crate::parser::ast::ExpressionKind::Identifier(ident) =
                        function.kind.as_ref()
                    && ident.name != "id"
                    && ident.name.contains("id")
                {
                    specialized += 1;
                }
            });
        }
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
        let tokens = lexer::lex(source).expect("probe should lex");
        let (mut program, parse_errors) = Parser::new(tokens).parse_program();
        assert!(parse_errors.is_empty(), "{parse_errors:?}");
        TypeChecker::resolve_type_aliases_in_program(&mut program);
        let (errors, mut requests) =
            TypeChecker::new().check_program_with_table(&program, &mut CompilerSymbolTable::new());
        assert!(
            errors.is_empty(),
            "{:?}",
            errors.iter().map(|error| &error.message).collect::<Vec<_>>()
        );
        crate::semantic::monomorph::refresh_monomorph_bodies(&mut requests, &program);
        crate::semantic::monomorph::append_monomorphs(&mut program, &requests, &[]);
        let mut names = Vec::new();
        for item in &program.items {
            let crate::parser::ast::ItemKind::Function(function) = &item.kind else {
                continue;
            };
            if function.generics.is_some() {
                continue;
            }
            function.body.for_each_expression(&mut |expr| {
                if let crate::parser::ast::ExpressionKind::MethodCall { method, arguments, .. } =
                    expr.kind.as_ref()
                {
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
            });
        }
        assert!(
            names.iter().any(|name| name.contains("echo") && !name.starts_with("echo_ref(")),
            "{names:?}"
        );
    }

    /// A bound call whose argument type grows each round (`W<V>` passed on
    /// as `V`) is reported once the request loop exceeds its bound, rather
    /// than expanding until the checker runs out of stack.
    #[test]
    fn growing_bound_requests_stop_with_an_error() {
        let source = "trait R { void next<V{R}>(&self, V v); }\n\
             struct W<A> { i64 n; }\n\
             struct S { i64 n; }\n\
             impl R for S { void next<V{R}>(&self, V v) { W<V> w = { .n = 0 }; v.next(w); } }\n\
             impl<A> R for W<A> { void next<V{R}>(&self, V v) { W<V> w = { .n = 0 }; v.next(w); } }\n\
             i32 main() { S s = { .n = 0 }; s.next(s); return 0; }\n";
        let tokens = lexer::lex(source).expect("probe should lex");
        let (mut program, parse_errors) = Parser::new(tokens).parse_program();
        assert!(parse_errors.is_empty(), "{parse_errors:?}");
        TypeChecker::resolve_type_aliases_in_program(&mut program);
        let (errors, _) =
            TypeChecker::new().check_program_with_table(&program, &mut CompilerSymbolTable::new());
        assert!(
            errors
                .iter()
                .any(|error| error.message.contains("did not converge")),
            "{:?}",
            errors.iter().map(|error| &error.message).collect::<Vec<_>>()
        );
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
        let tokens = lexer::lex(source).expect("probe should lex");
        let (mut program, parse_errors) = Parser::new(tokens).parse_program();
        assert!(parse_errors.is_empty(), "{parse_errors:?}");
        TypeChecker::resolve_type_aliases_in_program(&mut program);
        let (errors, mut requests) =
            TypeChecker::new().check_program_with_table(&program, &mut CompilerSymbolTable::new());
        assert!(
            errors.is_empty(),
            "{:?}",
            errors.iter().map(|error| &error.message).collect::<Vec<_>>()
        );
        crate::semantic::monomorph::refresh_monomorph_bodies(&mut requests, &program);
        crate::semantic::monomorph::append_monomorphs(&mut program, &requests, &[]);
        let mut specialized = false;
        for item in &program.items {
            let crate::parser::ast::ItemKind::Function(function) = &item.kind else {
                continue;
            };
            if function.generics.is_some() {
                continue;
            }
            function.body.for_each_expression(&mut |expr| {
                if let crate::parser::ast::ExpressionKind::MethodCall { method, .. } =
                    expr.kind.as_ref()
                    && method.name != "echo"
                    && method.name.contains("echo")
                {
                    specialized = true;
                }
            });
        }
        assert!(specialized, "the widened argument kept the generic method name");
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
        let tokens = lexer::lex(source).expect("probe should lex");
        let (mut program, parse_errors) = Parser::new(tokens).parse_program();
        assert!(parse_errors.is_empty(), "{parse_errors:?}");
        TypeChecker::resolve_type_aliases_in_program(&mut program);
        let (errors, mut requests) =
            TypeChecker::new().check_program_with_table(&program, &mut CompilerSymbolTable::new());
        assert!(
            errors.is_empty(),
            "{:?}",
            errors.iter().map(|error| &error.message).collect::<Vec<_>>()
        );
        crate::semantic::monomorph::refresh_monomorph_bodies(&mut requests, &program);
        crate::semantic::monomorph::append_monomorphs(&mut program, &requests, &[]);
        let mut names = Vec::new();
        for item in &program.items {
            let crate::parser::ast::ItemKind::Function(function) = &item.kind else {
                continue;
            };
            if function.generics.is_some() {
                continue;
            }
            function.body.for_each_expression(&mut |expr| {
                if let crate::parser::ast::ExpressionKind::MethodCall { method, .. } =
                    expr.kind.as_ref()
                    && method.name != "echo"
                    && method.name.contains("echo")
                {
                    names.push(method.name.clone());
                }
            });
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
        let tokens = lexer::lex(source).expect("probe should lex");
        let (mut program, parse_errors) = Parser::new(tokens).parse_program();
        assert!(parse_errors.is_empty(), "{parse_errors:?}");
        TypeChecker::resolve_type_aliases_in_program(&mut program);
        let (errors, _) =
            TypeChecker::new().check_program_with_table(&program, &mut CompilerSymbolTable::new());
        assert!(
            errors.is_empty(),
            "{:?}",
            errors.iter().map(|error| &error.message).collect::<Vec<_>>()
        );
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
        use super::{Type, ast};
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
        let tokens = lexer::lex(source).expect("probe should lex");
        let (mut program, errors) = Parser::new(tokens).parse_program();
        assert!(errors.is_empty(), "probe should parse: {errors:?}");
        TypeChecker::resolve_type_aliases_in_program(&mut program);
        let (errors, _) =
            TypeChecker::new().check_program_with_table(&program, &mut CompilerSymbolTable::new());
        assert!(errors.is_empty(), "{:?}", errors.iter().map(|e| &e.message).collect::<Vec<_>>());
        let mut literals = Vec::new();
        for item in &program.items {
            if let crate::parser::ast::ItemKind::Function(function) = &item.kind
                && function.name.name == "main"
            {
                function.body.for_each_expression(&mut |expression| {
                    collect_integer_literals(expression, &mut literals);
                });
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
        expression: &crate::parser::ast::Expression,
        out: &mut Vec<(i128, Option<String>)>,
    ) {
        use crate::parser::ast::{ExpressionKind, Literal};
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
            let tokens = lexer::lex(&source).expect("probe should lex");
            let (mut program, errors) = Parser::new(tokens).parse_program();
            assert!(errors.is_empty(), "probe should parse: {errors:?}");
            TypeChecker::resolve_type_aliases_in_program(&mut program);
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
            let tokens = lexer::lex(&source).expect("probe should lex");
            let (mut program, errors) = Parser::new(tokens).parse_program();
            assert!(errors.is_empty(), "probe should parse: {errors:?}");
            TypeChecker::resolve_type_aliases_in_program(&mut program);
            let (errors, _) = TypeChecker::new()
                .check_program_with_table(&program, &mut CompilerSymbolTable::new());
            errors.into_iter().map(|error| error.message).collect::<Vec<_>>()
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
}

/// A folded literal-only integer as sign and magnitude, so every value from
/// -u128::MAX to u128::MAX is exact: a u128 sum such as 2^127 fits, and
/// i128::MIN is an ordinary negative value (#214).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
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

/// Why one `?:` combination of a literal-only expression has no value.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ConstStop {
    /// The value leaves the u128 magnitude range.
    Overflow,
    /// The operand of a `~v` does not fit the destination type.
    Misfit(ConstInt),
    /// No value on this combination: a division by zero, a negative shift
    /// or a layout macro. The other combinations are still checked.
    Undefined,
}

/// Most `?:` branch combinations one literal-only expression is checked over.
const CONST_MAX_CHOICES: u64 = 4096;
