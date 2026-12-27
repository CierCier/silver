use super::const_generics::flow::{assignment, pattern_names};
use std::sync::Arc;

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::diagnostics::{Diagnostic, messages as msg};
use crate::lexer::Span;
use crate::module_artifact::{
    ExportKind, ModuleArtifact, ModuleField, ast_type_from_canonical_key, synthetic_generics, synthetic_identifier,
};
use crate::parser::ast;
use crate::template_facts::ChosenCalls;
use crate::semantic::typeck::{CallSiteKey, CallableIdentity, ResolvedCallable, TypeChecker};
use crate::parser::visit::{
    Visit, VisitMut, walk_block_mut, walk_expression, walk_expression_mut, walk_function, walk_function_mut, walk_item,
    walk_item_mut, walk_local_mut, walk_type, walk_type_mut,
};
use crate::types::Type;

/// Upper bound on fixpoint generations for both the request-driven and the
/// struct-instantiation loops. Each generation only instantiates previously
/// unseen keys, so a well-formed program converges in a few rounds; hitting
/// the cap indicates runaway recursive generic expansion (compiler bug or
/// pathological input) and is reported instead of hanging the compiler.
pub(crate) const MAX_FIXPOINT_GENERATIONS: usize = 256;

/// Synthetic attribute marking a generated monomorph instance (a concrete
/// function or impl-method produced from a generic template). Codegen gives
/// marked functions `linkonce_odr` linkage plus an `any` COMDAT so duplicate
/// instantiations across compilation units deduplicate at link time — on ELF
/// via weak symbols and on COFF via COMDAT selection (COFF has no dedup for
/// bare weak symbols, so the COMDAT is what makes Windows links work).
pub(crate) const MONOMORPH_INSTANCE_ATTR: &str = "silver_monomorph_instance";

pub(crate) fn monomorph_instance_attr() -> ast::Attribute {
    ast::Attribute {
        name: ast::Identifier {
            name: MONOMORPH_INSTANCE_ATTR.to_string(),
            span: Span::default(),
        },
        args: Vec::new(),
        span: Span::default(),
    }
}

pub(crate) fn is_monomorph_instance(attributes: &[ast::Attribute]) -> bool {
    attributes
        .iter()
        .any(|attr| attr.name.name == MONOMORPH_INSTANCE_ATTR)
}

fn did_not_converge(span: Span) -> Vec<Diagnostic> {
    vec![Diagnostic::error(span, msg::generic_requests_did_not_converge(MAX_FIXPOINT_GENERATIONS))]
}

/// How often a template may lead back to itself with larger type arguments.
/// Every instance exists at compile time, so a chain that always needs a larger
/// one has no end. A finite chain can be longer than this too: the limits here
/// bound the work, and prove nothing about the program.
const MAX_GROWTH_LEVELS: usize = 64;

/// The largest type arguments that a growing chain may reach. `Pair<T, T>`
/// doubles at each level and would run out of memory long before the last.
const MAX_GROWN_TYPE_SIZE: usize = 4096;

/// How many larger instances of its own template one instance may lead to.
/// Recursion into two larger types doubles them at each level.
const MAX_GROWN_INSTANCES: usize = 256;

/// The limit that a growing chain of instances ran into.
#[derive(Clone, Copy)]
pub enum GrowthLimit {
    Levels,
    TypeSize,
    Instances,
}

impl std::fmt::Display for GrowthLimit {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Levels => write!(f, "{MAX_GROWTH_LEVELS} larger instances in one chain"),
            Self::TypeSize => write!(f, "{MAX_GROWN_TYPE_SIZE} types in one set of type arguments"),
            Self::Instances => write!(f, "{MAX_GROWN_INSTANCES} larger instances of one generic"),
        }
    }
}

/// A chain of instances that ran into a limit.
pub(crate) struct Growth {
    /// The first instances of the chain.
    first: Vec<String>,
    limit: GrowthLimit,
}

impl Growth {
    pub(crate) fn message(&self) -> String {
        msg::generic_recursion_grows(&self.first, self.limit)
    }
}

/// One generic instance, for telling a chain that keeps growing.
struct Instance {
    /// The declaration it is an instance of.
    template: String,
    name: String,
    size: usize,
    caller: Option<String>,
    /// The larger instances of the same template that this one led to.
    grown: usize,
}

/// Which instance asked for each instance first.
#[derive(Default)]
pub(crate) struct Lineage(HashMap<String, Instance>);

impl Lineage {
    /// Adds the instance that `caller` requests, unless its chain has reached a
    /// limit. Returns the key of the instance, or the error message.
    pub(crate) fn add(&mut self, caller: Option<&str>, request: &MonomorphRequest) -> Result<String, String> {
        let (key, declared, name, mapping) = match request {
            MonomorphRequest::Function { source, type_params, mapping, .. } => {
                let generics = ordered_args(type_params, mapping);
                let key = mangle_function_instance(source, &generics, mapping);
                let name = Type::Named { path: vec![source.name.name.clone()], generics }.to_string();
                (key, source.name.span, name, mapping)
            }
            MonomorphRequest::ImplMethod { impl_item, method, type_params, mapping, .. } => {
                let owner = Type::from_ast(&impl_item.self_type).substitute(mapping);
                let declared = method.name.span;
                let own = type_param_names(method.generics.as_ref());
                let generics = ordered_args(&own, mapping);
                let key = method_instance(&owner, &concrete_method_name(method, type_params, mapping), declared);
                let method = Type::Named { path: vec![method.name.name.clone()], generics };
                (key, declared, format!("{owner}.{method}"), mapping)
            }
        };
        self.insert(caller, &key, declaration_key(declared), name, mapping.values())
            .map_err(|growth| growth.message())?;
        Ok(key)
    }

    /// As `add`, for the instance `key` of any `template`, which users know as
    /// `name`.
    pub(crate) fn insert<'t>(
        &mut self,
        caller: Option<&str>,
        key: &str,
        template: String,
        name: String,
        arguments: impl Iterator<Item = &'t Type>,
    ) -> Result<(), Growth> {
        if self.0.contains_key(key) {
            return Ok(());
        }
        // A caller that is not recorded starts a chain. Callers always come
        // before what they ask for, so the chains have no cycle.
        let caller = caller.filter(|caller| self.0.contains_key(*caller)).map(str::to_string);
        let size = arguments.map(type_size).sum();
        let mut smaller = Vec::new();
        let mut origin = None;
        let mut next = caller.as_ref();
        while let Some((key, ancestor)) = next.and_then(|key| self.0.get_key_value(key)) {
            if ancestor.template == template && ancestor.size < size {
                smaller.push(ancestor);
                origin = Some(key.clone());
            }
            next = ancestor.caller.as_ref();
        }
        let limit = if smaller.len() >= MAX_GROWTH_LEVELS {
            Some(GrowthLimit::Levels)
        } else if !smaller.is_empty() && size > MAX_GROWN_TYPE_SIZE {
            Some(GrowthLimit::TypeSize)
        } else {
            smaller.last().filter(|origin| origin.grown >= MAX_GROWN_INSTANCES).map(|_| GrowthLimit::Instances)
        };
        if let Some(limit) = limit {
            let chain = smaller.iter().rev().map(|instance| instance.name.clone()).chain([name]);
            return Err(Growth { first: chain.take(3).collect(), limit });
        }
        if let Some(origin) = origin.and_then(|key| self.0.get_mut(&key)) {
            origin.grown += 1;
        }
        self.0.insert(key.to_string(), Instance { template, name, size, caller, grown: 0 });
        Ok(())
    }
}

pub(crate) fn declaration_key(declared: Span) -> String {
    format!("{}:{}:{}", declared.file, declared.start, declared.expansion)
}

/// The key of a method's instance in the lineage.
fn method_instance(owner: &Type, name: &str, declared: Span) -> String {
    format!("{}.{name} {}", owner.canonical_key(), declaration_key(declared))
}

/// The name of a method's instance, which spells out its own type arguments.
fn concrete_method_name(method: &ast::ImplFunction, type_params: &[String], mapping: &HashMap<String, Type>) -> String {
    if method.generics.is_none() {
        return method.name.name.clone();
    }
    let concrete = |ty: &ast::Type| Type::from_ast(ty).substitute(mapping).canonical_key();
    let args: Vec<String> = ordered_args(type_params, mapping).iter().map(Type::canonical_key).collect();
    let params: Vec<String> = method.parameters.iter().map(|param| concrete(&param.param_type)).collect();
    let return_type = method.return_type.as_ref().map(concrete);
    crate::mangling::generic_instance_symbol(&method.name.name, &args, &params, return_type.as_deref(), method.is_variadic)
}

/// The number of types that `ty` is built from, itself included.
fn type_size(ty: &Type) -> usize {
    let sum = |items: &[Type]| items.iter().map(type_size).sum::<usize>();
    1 + match ty {
        Type::Named { generics: items, .. } | Type::Tuple(items) => sum(items),
        Type::Reference { inner, .. }
        | Type::Pointer { inner, .. }
        | Type::Slice { element: inner }
        | Type::Array { element: inner, .. }
        | Type::Optional { inner }
        | Type::Task(inner) => type_size(inner),
        Type::Function { params, return_type } => sum(params) + type_size(return_type),
        Type::Primitive(_) | Type::Unit | Type::Never | Type::Unknown => 0,
    }
}

#[derive(Debug, Clone)]
pub enum MonomorphRequest {
    Function {
        /// Shared with the typeck signature: one request per call site, so a
        /// copy here would clone the whole body per call.
        source: Arc<ast::FunctionItem>,
        type_params: Vec<String>,
        mapping: HashMap<String, Type>,
        call_span: Span,
        /// True when the source came from an imported module (no body in
        /// this compilation unit): the generated instance is emitted as an
        /// external declaration only.
        is_imported: bool,
    },
    ImplMethod {
        impl_item: Arc<ast::ImplItem>,
        method: Arc<ast::ImplFunction>,
        type_params: Vec<String>,
        mapping: HashMap<String, Type>,
        call_span: Span,
    },
}

impl MonomorphRequest {
    /// Span of the call site that produced this request.
    pub fn call_span(&self) -> Span {
        match self {
            MonomorphRequest::Function { call_span, .. }
            | MonomorphRequest::ImplMethod { call_span, .. } => *call_span,
        }
    }
}

pub fn refresh_monomorph_bodies(monomorphs: &mut [MonomorphRequest], program: &ast::Program) {
    let mut functions = HashMap::default();
    let mut impls = HashMap::default();
    let mut methods = HashMap::default();
    for request in monomorphs {
        match request {
            MonomorphRequest::Function { source, .. } => {
                update_shared(&mut functions, Arc::as_ptr(source), source, |source| {
                    for item in &program.items {
                        if let ast::ItemKind::Function(f) = &item.kind
                            && f.name.name == source.name.name
                            && f.generics == source.generics
                            && f.parameters == source.parameters
                            && f.return_type == source.return_type
                        {
                            source.body = f.body.clone();
                            break;
                        }
                    }
                });
            }
            MonomorphRequest::ImplMethod {
                impl_item, method, ..
            } => {
                // An overload has the name of another method, and the copies of a
                // trait's default method have one place, in different impls.
                let declared = &method.name;
                let is_declared = |func: &ast::ImplFunction| func.name == *declared;
                let Some(body) = program.items.iter().rev().find_map(|item| match &item.kind {
                    ast::ItemKind::Impl(impl_item_ast)
                        if impl_item_ast.self_type == impl_item.self_type =>
                    {
                        impl_item_ast.items.iter().find_map(|member| match member {
                            ast::ImplItemKind::Function(func) if is_declared(func) => Some(&func.body),
                            _ => None,
                        })
                    }
                    _ => None,
                }) else {
                    continue;
                };
                let impl_key = (Arc::as_ptr(impl_item), Arc::as_ptr(method));
                update_shared(&mut impls, impl_key, impl_item, |impl_item| {
                    for source_member in &mut impl_item.items {
                        if let ast::ImplItemKind::Function(source_func) = source_member
                            && is_declared(source_func)
                        {
                            source_func.body = body.clone();
                            break;
                        }
                    }
                });
                update_shared(&mut methods, Arc::as_ptr(method), method, |method| {
                    method.body = body.clone();
                });
            }
        }
    }
}

/// Replaces `value` with `update` applied to a copy, computing the copy
/// once per `key`. Requests from different call sites share one template;
/// updating each request's copy would clone the template per call site.
/// The cache keeps the original alive, so its address stays a valid key.
fn update_shared<K: Eq + std::hash::Hash, T: Clone>(
    cache: &mut HashMap<K, (Arc<T>, Arc<T>)>,
    key: K,
    value: &mut Arc<T>,
    update: impl FnOnce(&mut T),
) {
    let (_, updated) = cache.entry(key).or_insert_with(|| {
        let mut copy = T::clone(value);
        update(&mut copy);
        (Arc::clone(value), Arc::new(copy))
    });
    *value = Arc::clone(updated);
}

/// The generic declarations of the imported modules, and the signature of the
/// function that each call in them means.
#[derive(Default)]
pub struct ImportedTemplates {
    pub items: Vec<ast::Item>,
    pub calls: ChosenCalls,
}

impl ImportedTemplates {
    pub fn chosen(&self, call: Span) -> Option<&(Vec<Type>, Type)> {
        self.calls.get(&(call.file, call.start, call.end, call.expansion))
    }
}

/// Signatures spell aliases out, so the declarations do as well.
pub fn imported_templates(imported_modules: &[ModuleArtifact]) -> ImportedTemplates {
    let mut imported = ImportedTemplates::default();
    for module in imported_modules {
        let mut templates = ast::Program {
            attributes: Vec::new(),
            items: module.template_items().to_vec(),
            comments: Vec::new(),
            span: Span::default(),
        };
        imported.calls.extend(module.chosen_calls().iter().map(|(site, chosen)| (*site, chosen.clone())));
        TypeChecker::resolve_type_aliases_in_program_with_imports(&mut templates, std::slice::from_ref(module));
        TypeChecker::resolve_type_aliases_in_program_with_imports(&mut templates, imported_modules);
        imported.items.append(&mut templates.items);
    }
    imported
}

pub fn append_monomorphs(
    program: &mut ast::Program,
    requests: &[MonomorphRequest],
    imported_modules: &[ModuleArtifact],
    imported_templates: &ImportedTemplates,
    resolved: &HashMap<CallSiteKey, ResolvedCallable>,
    checker: &TypeChecker,
) -> Result<Vec<ast::Item>, Vec<Diagnostic>> {
    let imported_generic_items = &imported_templates.items[..];
    let defaults = collect_local_generic_defaults(program);
    let mut fill = FillDefaults::new(&defaults);
    program.items.iter_mut().for_each(|item| fill.item(item));
    let mut generic_types = collect_generic_types(program);
    // synthesize templates from the module export metadata (type params +
    // field type keys). Local templates win on name collisions.
    for (name, template) in collect_imported_generic_types(imported_modules) {
        generic_types.entry(name).or_insert(template);
    }

    for item in imported_generic_items {
        if let Some((name, template)) = GenericTypeItem::declared(&item.kind) {
            generic_types.entry(name).or_insert(template);
        }
    }

    let mut generic_impls = collect_generic_impls(program);
    // Imported impls for one instance, such as `impl Box<Item>`. Neither the
    // module's object nor a request holds their methods.
    let mut instance_impls = Vec::new();
    for item in imported_generic_items {
        if let ast::ItemKind::Impl(impl_item) = &item.kind {
            if impl_item.generics.is_none() && impl_item.implicit_type_params.is_empty() {
                if is_generic_self_type(&impl_item.self_type) {
                    instance_impls.push(impl_item.clone());
                }
            } else if impl_item.generics.is_some() || is_generic_self_type(&impl_item.self_type) {
                generic_impls.push(impl_item.clone());
            }
        }
    }

    let mut generic_fns = collect_generic_fns(program);
    // Imported generic function templates (parsed from artifact sources):
    // instantiating locally gives the instance a real body, so downstream
    // concrete types link without requiring the library to pre-instantiate
    // them (linkonce_odr deduplicates across units).
    let mut imported_fn_templates = ImportedFunctions::default();
    for item in imported_generic_items {
        if let ast::ItemKind::Function(func) = &item.kind {
            if func.generics.is_some() {
                generic_fns.insert(func.name.name.clone());
                let overloads = imported_fn_templates.entry(func.name.name.clone()).or_default();
                if overloads.iter().all(|(known, _)| signature(known) != signature(func)) {
                    overloads.push((func.clone(), no_sanitize_attrs(&item.attributes)));
                }
            }
        }
    }

    let mut generated = HashSet::default();
    let mut all_new_items = Vec::new();

    let mut instantiations = HashMap::default();
    collect_struct_instantiations(program, &generic_types, &mut instantiations)?;

    for (key, inst) in instantiations.iter() {
        if generated.insert(key.clone()) {
            let item = inst.item.clone();
            all_new_items.push(item);
            program.items.push(inst.item.clone());
        }
    }
    // Nothing requests a cast, so each instance of its type
    // gets them, also one that only a generic body below brings up.
    let mut whole_impls = cast_impls(&generic_impls);
    whole_impls.append(&mut instance_impls);
    for item in &mut generic_impls {
        item.items.retain(|member| !matches!(member, ast::ImplItemKind::Cast(_)));
    }
    let methods = collect_generic_methods(&generic_impls);
    let mut impl_items = instantiate_impls(&generic_impls, &instantiations, &mut generated, false, checker);
    // The copies of a method share their spans, so its calls are resolved here,
    // where each copy's types are known.
    let mut lineage = Lineage::default();
    let mut found_requests = discover_bare_generic_calls(&mut impl_items, program, resolved, &imported_fn_templates, imported_templates, &methods, checker, &generated, &mut lineage)?;
    // Collect all newly generated items for remaining-call scanning
    all_new_items.reserve(impl_items.len());
    for item in &impl_items {
        all_new_items.push(item.clone());
        program.items.push(item.clone());
    }

    // Process function/method monomorphization requests to fixpoint.
    let mut current_requests: Vec<MonomorphRequest> = requests.to_vec();
    current_requests.append(&mut found_requests);
    normalize_requests_defaults(&mut current_requests, &defaults);
    let mut generation = 0usize;
    loop {
        let whole = instantiate_impls(&whole_impls, &instantiations, &mut generated, true, checker);
        if current_requests.is_empty() && whole.is_empty() {
            break;
        }
        generation += 1;
        if generation > MAX_FIXPOINT_GENERATIONS {
            let span = current_requests.first().map(MonomorphRequest::call_span);
            return Err(did_not_converge(span.unwrap_or_default()));
        }
        let mut new_items = instantiate_requests(
            program,
            &current_requests,
            &mut generated,
            &imported_fn_templates,
        );
        new_items.extend(whole);
        // Bare-Identifier calls to generic functions carry no explicit type
        // arguments, so the span-based passes below cannot see them. Resolve
        // them against the substituted instance bodies here, rewriting each
        // matched site to its mangled instance inline.
        let mut bare_requests = discover_bare_generic_calls(
            &mut new_items,
            program,
            resolved,
            &imported_fn_templates,
            imported_templates,
            &methods,
            checker,
            &generated,
            &mut lineage,
        )?;
        for item in &new_items {
            all_new_items.push(item.clone());
            program.items.push(item.clone());
        }

        // Scan ALL new items (including newly generated impl items) for remaining
        // generic calls with concrete type args.
        current_requests = collect_remaining_function_requests(
            program,
            imported_generic_items,
            &all_new_items,
            &generic_fns,
            &generated,
        );
        current_requests.append(&mut bare_requests);
        if !whole_impls.is_empty() {
            collect_struct_instantiations(program, &generic_types, &mut instantiations)?;
        }
    }
    check_instance_calls(program)?;
    Ok(all_new_items)
}

/// The default of each type parameter. Lifetimes are erased at use sites, so
/// they take no slot: `StringView<'a>` is written plain `StringView`.
fn type_param_defaults(generics: Option<&ast::Generics>) -> Vec<Option<ast::Type>> {
    let params = generics.into_iter().flat_map(|generics| &generics.params);
    params
        .filter_map(|param| match param {
            ast::GenericParam::Type(param) => Some(param.default.clone()),
            ast::GenericParam::Lifetime(_) | ast::GenericParam::Const { .. } => None,
        })
        .collect()
}

fn collect_local_generic_defaults(program: &ast::Program) -> Vec<(String, Vec<Option<ast::Type>>)> {
    program
        .items
        .iter()
        .filter_map(|item| match &item.kind {
            ast::ItemKind::Struct(item) => Some((&item.name.name, &item.generics)),
            ast::ItemKind::Enum(item) => Some((&item.name.name, &item.generics)),
            _ => None,
        })
        .filter_map(|(name, generics)| {
            generics.as_ref().map(|generics| {
                (
                    name.clone(),
                    type_param_defaults(Some(generics)),
                )
            })
        })
        .collect()
}

/// Fills defaulted type arguments wherever a local generic type is written.
struct FillDefaults<'a> {
    defaults: &'a [(String, Vec<Option<ast::Type>>)],
    /// Type parameters in scope, which hide a generic type of the same name.
    scopes: Vec<HashSet<String>>,
}

impl<'a> FillDefaults<'a> {
    fn new(defaults: &'a [(String, Vec<Option<ast::Type>>)]) -> Self {
        Self { defaults, scopes: Vec::new() }
    }
}

impl VisitMut for FillDefaults<'_> {
    fn item(&mut self, item: &mut ast::Item) {
        self.scopes.push(item_type_params(item));
        walk_item_mut(self, item);
        self.scopes.pop();
    }

    fn function(
        &mut self,
        generics: Option<&ast::Generics>,
        parameters: &mut [ast::Parameter],
        return_type: Option<&mut ast::Type>,
        body: Option<&mut ast::Block>,
    ) {
        self.scopes.push(type_params(generics));
        walk_function_mut(self, parameters, return_type, body);
        self.scopes.pop();
    }

    fn ty(&mut self, ty: &mut ast::Type) {
        // The checker reports a wrong argument count.
        let _ = ast::apply_generic_defaults(ty, self.defaults, &|name| in_scope(&self.scopes, name));
    }
}

fn normalize_requests_defaults(
    requests: &mut [MonomorphRequest],
    defaults: &[(String, Vec<Option<ast::Type>>)],
) {
    let mut fill = FillDefaults::new(defaults);
    let mut functions = HashMap::default();
    let mut impls = HashMap::default();
    let mut methods = HashMap::default();
    for request in requests {
        match request {
            MonomorphRequest::Function { source, .. } => {
                update_shared(&mut functions, Arc::as_ptr(source), source, |source| {
                    let generics = source.generics.as_ref();
                    fill.function(generics, &mut source.parameters, source.return_type.as_mut(), Some(&mut source.body));
                });
            }
            MonomorphRequest::ImplMethod { impl_item, method, .. } => {
                fill.scopes.push(impl_type_params(impl_item).into_iter().collect());
                update_shared(&mut impls, Arc::as_ptr(impl_item), impl_item, |impl_item| {
                    fill.ty(&mut impl_item.self_type);
                });
                update_shared(&mut methods, Arc::as_ptr(method), method, |method| {
                    let generics = method.generics.as_ref();
                    fill.function(generics, &mut method.parameters, method.return_type.as_mut(), Some(&mut method.body));
                });
                fill.scopes.pop();
            }
        }
    }
}

#[derive(Clone)]
struct TypeInstance {
    base: String,
    mangled: String,
    args: Vec<Type>,
    mapping: HashMap<String, Type>,
    item: ast::Item,
}

enum GenericTypeItem {
    Struct(ast::StructItem),
    Enum(ast::EnumItem),
}

impl GenericTypeItem {
    /// The template a generic struct or enum declaration is, and its name.
    fn declared(kind: &ast::ItemKind) -> Option<(String, Self)> {
        match kind {
            ast::ItemKind::Struct(item) if item.generics.is_some() => {
                Some((item.name.name.clone(), Self::Struct(item.clone())))
            }
            ast::ItemKind::Enum(item) if item.generics.is_some() => {
                Some((item.name.name.clone(), Self::Enum(item.clone())))
            }
            _ => None,
        }
    }

    fn generics(&self) -> Option<&ast::Generics> {
        match self {
            Self::Struct(item) => item.generics.as_ref(),
            Self::Enum(item) => item.generics.as_ref(),
        }
    }

    /// The concrete declaration `mangled`, with `mapping` applied to the
    /// field and payload types.
    fn instantiate(&self, mangled: &str, mapping: &HashMap<String, Type>) -> ast::Item {
        let (kind, span) = match self {
            Self::Struct(template) => {
                let mut item = template.clone();
                item.name.name = mangled.to_string();
                item.generics = None;
                (ast::ItemKind::Struct(item), template.name.span)
            }
            Self::Enum(template) => {
                let mut item = template.clone();
                item.name.name = mangled.to_string();
                item.generics = None;
                (ast::ItemKind::Enum(item), template.name.span)
            }
        };
        let mut item = ast::Item {
            kind,
            span,
            visibility: ast::Visibility::Private,
            attributes: Vec::new(),
        };
        walk_item_mut(&mut SubstituteDeclared(mapping), &mut item);
        item
    }
}

/// Substitutes each declared type of an item once, as a whole.
struct SubstituteDeclared<'a>(&'a HashMap<String, Type>);

impl VisitMut for SubstituteDeclared<'_> {
    fn ty(&mut self, ty: &mut ast::Type) {
        *ty = substitute_ast_type(ty, self.0);
    }
}

fn collect_generic_types(program: &ast::Program) -> HashMap<String, GenericTypeItem> {
    program
        .items
        .iter()
        .filter_map(|item| GenericTypeItem::declared(&item.kind))
        .collect()
}

/// Rebuild generic struct templates for imported module exports that carry
/// type params, so the consumer can instantiate them (e.g. `Pair<i64>` from
/// an exported `Pair<T>`). The library's source is not available; the export
/// metadata (type param names + field type keys) is sufficient.
fn collect_imported_generic_types(modules: &[ModuleArtifact]) -> HashMap<String, GenericTypeItem> {
    let span = Span::default();
    let field = |field: &ModuleField| {
        Some(ast::Field {
            name: synthetic_identifier(field.name.clone()),
            field_type: ast_type_from_canonical_key(&field.type_key).ok()?,
            visibility: ast::Visibility::Public,
            tags: HashMap::default(),
            span,
        })
    };
    let mut types = HashMap::default();
    for export in modules.iter().flat_map(|module| &module.exports) {
        if export.type_params.is_empty() {
            continue;
        }
        let name = synthetic_identifier(export.name.clone());
        let generics = synthetic_generics(&export.type_params);
        let template = match export.kind {
            ExportKind::Struct => GenericTypeItem::Struct(ast::StructItem {
                name,
                generics,
                fields: export.fields.iter().filter_map(field).collect(),
            }),
            ExportKind::Enum => {
                let variants = export.enum_variants.iter().map(|variant| {
                    let data = if !variant.payload_fields.is_empty() {
                        let fields = variant.payload_fields.iter().filter_map(field).collect();
                        ast::EnumVariantData::Struct(fields)
                    } else if !variant.payload_types.is_empty() {
                        ast::EnumVariantData::Tuple(
                            variant
                                .payload_types
                                .iter()
                                .filter_map(|key| ast_type_from_canonical_key(key).ok())
                                .collect(),
                        )
                    } else {
                        ast::EnumVariantData::Unit
                    };
                    ast::EnumVariant {
                        name: synthetic_identifier(variant.name.clone()),
                        data,
                        discriminant: Some(variant.value),
                        span,
                    }
                });
                GenericTypeItem::Enum(ast::EnumItem {
                    name,
                    generics,
                    variants: variants.collect(),
                })
            }
            _ => continue,
        };
        types.insert(export.name.clone(), template);
    }
    types
}

fn collect_generic_impls(program: &ast::Program) -> Vec<ast::ImplItem> {
    let mut impls = Vec::new();
    for item in &program.items {
        let ast::ItemKind::Impl(impl_item) = &item.kind else {
            continue;
        };
        if impl_item.generics.is_some() || is_generic_self_type(&impl_item.self_type) {
            impls.push(impl_item.clone());
        }
    }
    impls
}

fn collect_struct_instantiations(
    program: &ast::Program,
    generic_structs: &HashMap<String, GenericTypeItem>,
    instantiations: &mut HashMap<String, TypeInstance>,
) -> Result<(), Vec<Diagnostic>> {
    let defaults = generic_structs
        .iter()
        .map(|(name, item)| (name.clone(), type_param_defaults(item.generics())))
        .collect();
    let mut collector = Instantiations {
        generic_structs,
        defaults,
        instantiations,
        scopes: Vec::new(),
        lineage: Lineage::default(),
        holder: None,
        growth: None,
    };
    program.items.iter().for_each(|item| collector.item(item));

    // A concrete generic type can contain another generic type after substitution,
    // e.g. HashSet<i64> has a HashMap<i64, bool> field even though HashSet<K>'s
    // source field is HashMap<K, bool>. Walk generated instances to a fixpoint so
    // nested concrete types get their structs and impls monomorphized normally.
    let mut processed = HashSet::default();
    let mut generation = 0usize;
    loop {
        generation += 1;
        let pending = collector
            .instantiations
            .iter()
            .filter(|(key, _)| !processed.contains(*key))
            .map(|(key, inst)| (key.clone(), inst.item.clone()))
            .collect::<Vec<_>>();
        if pending.is_empty() {
            break;
        }
        if generation > MAX_FIXPOINT_GENERATIONS {
            return Err(did_not_converge(pending[0].1.span));
        }
        for (key, item) in pending {
            collector.holder = Some(key.clone());
            processed.insert(key);
            collector.item(&item);
            if let Some(growth) = collector.growth.take() {
                let message = msg::generic_type_grows(&growth.first, growth.limit);
                return Err(vec![Diagnostic::error(item.span, message)]);
            }
        }
    }
    Ok(())
}

/// Records an instance for every concrete use of a generic struct or enum.
struct Instantiations<'a> {
    generic_structs: &'a HashMap<String, GenericTypeItem>,
    defaults: Vec<(String, Vec<Option<ast::Type>>)>,
    instantiations: &'a mut HashMap<String, TypeInstance>,
    /// Type parameters in scope, which are not concrete arguments.
    scopes: Vec<HashSet<String>>,
    /// Which instance's fields asked for each instance first.
    lineage: Lineage,
    /// The instance whose fields are being walked.
    holder: Option<String>,
    /// Why a type that keeps needing a larger one was given up on.
    growth: Option<Growth>,
}

impl<'ast> Visit<'ast> for Instantiations<'_> {
    fn item(&mut self, item: &'ast ast::Item) {
        if !matches!(
            item.kind,
            ast::ItemKind::Struct(_)
                | ast::ItemKind::Enum(_)
                | ast::ItemKind::Trait(_)
                | ast::ItemKind::Function(_)
                | ast::ItemKind::Impl(_)
        ) {
            return;
        }
        let mut scope = item_type_params(item);
        if let ast::ItemKind::Impl(item) = &item.kind
            && scope.is_empty()
        {
            collect_implicit_type_params(&item.self_type, &mut scope);
        }
        self.scopes.push(scope);
        // A function's own generics are already the item's scope.
        match &item.kind {
            ast::ItemKind::Function(f) => {
                walk_function(self, &f.parameters, f.return_type.as_ref(), Some(&f.body))
            }
            _ => walk_item(self, item),
        }
        self.scopes.pop();
    }

    fn function(
        &mut self,
        generics: Option<&'ast ast::Generics>,
        parameters: &'ast [ast::Parameter],
        return_type: Option<&'ast ast::Type>,
        body: Option<&'ast ast::Block>,
    ) {
        self.scopes.push(type_params(generics));
        walk_function(self, parameters, return_type, body);
        self.scopes.pop();
    }

    fn ty(&mut self, ty: &'ast ast::Type) {
        let mut normalized = ty.clone();
        let is_parameter = |name: &str| in_scope(&self.scopes, name);
        let _ = ast::apply_generic_defaults(&mut normalized, &self.defaults, &is_parameter);
        if let Some((base, args)) = concrete_named_type(&normalized, &self.scopes)
            && let Some(item) = self.generic_structs.get(&base)
        {
            let mapping = build_mapping_from_generics(item.generics(), &args);
            let mangled = mangle_name(&base, &args);
            let key = format!("type::{base}::{mangled}");
            if !self.instantiations.contains_key(&key) {
                let name = Type::Named { path: vec![base.clone()], generics: args.clone() }.to_string();
                let template = format!("type {base}");
                if let Err(growth) = self.lineage.insert(self.holder.as_deref(), &key, template, name, args.iter()) {
                    self.growth.get_or_insert(growth);
                    return;
                }
                let item = item.instantiate(&mangled, &mapping);
                self.instantiations.insert(key, TypeInstance { base, mangled, args, mapping, item });
            }
        }
        walk_type(self, ty);
    }

    fn expression(&mut self, expr: &'ast ast::Expression) {
        // The checker's item and iterator types of a `for in` are not uses:
        // every iterator adapter would be instantiated for them.
        if let ast::ExpressionKind::ForIn { iterable, body, .. } = expr.kind.as_ref() {
            self.expression(iterable);
            self.block(body);
        } else {
            walk_expression(self, expr);
        }
    }
}

/// Each impl's casts, for the impls that have any.
fn cast_impls(impls: &[ast::ImplItem]) -> Vec<ast::ImplItem> {
    let mut casts = impls.to_vec();
    for item in &mut casts {
        item.items.retain(|member| matches!(member, ast::ImplItemKind::Cast(_)));
    }
    casts.retain(|item| !item.items.is_empty());
    casts
}

/// The impls of each new instance: with `every_impl` all of its type's,
/// otherwise the first, and requests bring in the methods of the others.
fn instantiate_impls(
    generic_impls: &[ast::ImplItem],
    instantiations: &HashMap<String, TypeInstance>,
    generated: &mut HashSet<String>,
    every_impl: bool,
    checker: &TypeChecker,
) -> Vec<ast::Item> {
    let mut items = Vec::new();
    for (index, impl_item) in generic_impls.iter().enumerate() {
        let Some(base) = impl_self_base_name(&impl_item.self_type) else {
            continue;
        };
        for inst in instantiations.values().filter(|inst| inst.base == base) {
            let mut key = format!("impl::{base}::{}", inst.mangled);
            if every_impl {
                key.push_str(&format!("::{index}"));
            }
            if generated.contains(&key) {
                continue;
            }
            let Some(mapping) = impl_mapping(impl_item, inst).filter(|mapping| checker.impl_applies(impl_item, mapping)) else {
                continue;
            };
            generated.insert(key);
            // Body-only mapping: when the impl's owner is a GENERIC ENUM, also
            // rewrite bare references to the enum's own name inside method
            // bodies (e.g. `Optional.Some(x)` in `impl Optional<T>`
            // instantiated as `Optional<i32>`) so enum variant construction
            // targets the concrete monomorphized enum. Structs are excluded:
            // rewriting `Vec<T> v;` to `Vec__String v;` would desync local
            // variables from the monomorphized function signature.
            let is_enum_impl = matches!(inst.item.kind, ast::ItemKind::Enum(_));
            let body_mapping = if is_enum_impl {
                let mut body_mapping = mapping.clone();
                body_mapping.insert(
                    base.clone(),
                    Type::Named {
                        path: vec![inst.mangled.clone()],
                        generics: Vec::new(),
                    },
                );
                body_mapping
            } else {
                mapping.clone()
            };
            let mut new_impl = impl_item.clone();
            new_impl.generics = None;
            new_impl.self_type = substitute_ast_type(&impl_item.self_type, &mapping);
            for item in &mut new_impl.items {
                if let ast::ImplItemKind::Function(func) = item {
                    let mut method_mapping = mapping.clone();
                    let mut method_body_mapping = body_mapping.clone();
                    if let Some(generics) = &func.generics {
                        for param in &generics.params {
                            if let ast::GenericParam::Type(param) = param {
                                method_mapping.remove(&param.name.name);
                                method_body_mapping.remove(&param.name.name);
                            }
                        }
                    }
                    func.attributes.push(monomorph_instance_attr());
                    for param in &mut func.parameters {
                        param.param_type = substitute_ast_type(&param.param_type, &method_mapping);
                    }
                    if let Some(return_type) = &mut func.return_type {
                        *return_type = substitute_ast_type(return_type, &method_mapping);
                    }
                    substitute_block_types(&mut func.body, &method_body_mapping);
                }
                if let ast::ImplItemKind::Cast(cast) = item {
                    cast.target_type = substitute_ast_type(&cast.target_type, &mapping);
                    for param in &mut cast.parameters {
                        param.param_type = substitute_ast_type(&param.param_type, &mapping);
                    }
                    substitute_block_types(&mut cast.body, &body_mapping);
                }
            }
            items.push(ast::Item {
                kind: ast::ItemKind::Impl(new_impl),
                span: impl_item.self_type.span,
                visibility: ast::Visibility::Private,
                attributes: Vec::new(),
            });
        }
    }

    items
}

fn monomorph_request_order_key(
    request: &MonomorphRequest,
) -> (u32, usize, usize, u32, u32, u32, u32, String) {
    let span = request.call_span();
    let symbol = match request {
        MonomorphRequest::Function {
            source,
            type_params,
            mapping,
            ..
        } => {
            let args = ordered_args(type_params, mapping);
            format!("fn::{}", mangle_function_instance(source, &args, mapping))
        }
        MonomorphRequest::ImplMethod {
            impl_item,
            method,
            type_params,
            mapping,
            ..
        } => {
            let args = ordered_args(type_params, mapping);
            let base = impl_self_base_name(&impl_item.self_type).unwrap_or_default();
            let args = args
                .iter()
                .map(Type::canonical_key)
                .collect::<Vec<_>>()
                .join(",");
            format!("impl::{base}::{}<{args}>", method.name.name)
        }
    };
    (
        span.file,
        span.start,
        span.end,
        span.start_line,
        span.start_col,
        span.end_line,
        span.end_col,
        symbol,
    )
}

/// The `#[no_sanitize]` attributes of the program item that defines the
/// generic template `source` (matched by name and signature, like
/// `refresh_monomorph_bodies`).
fn template_no_sanitize_attrs(
    program: &ast::Program,
    source: &ast::FunctionItem,
) -> Vec<ast::Attribute> {
    program
        .items
        .iter()
        .find(|item| {
            matches!(&item.kind, ast::ItemKind::Function(f)
                if f.name.name == source.name.name
                    && f.generics == source.generics
                    && f.parameters == source.parameters
                    && f.return_type == source.return_type)
        })
        .map(|item| no_sanitize_attrs(&item.attributes))
        .unwrap_or_default()
}

fn no_sanitize_attrs(attributes: &[ast::Attribute]) -> Vec<ast::Attribute> {
    attributes
        .iter()
        .filter(|attr| attr.name.name == "no_sanitize")
        .cloned()
        .collect()
}

fn instantiate_requests(
    program: &mut ast::Program,
    requests: &[MonomorphRequest],
    generated: &mut HashSet<String>,
    imported_fn_templates: &ImportedFunctions,
) -> Vec<ast::Item> {
    let mut ordered_requests: Vec<_> = requests.iter().collect();
    ordered_requests.sort_by_key(|request| monomorph_request_order_key(request));
    let structs = program
        .items
        .iter()
        .filter_map(|item| match &item.kind {
            ast::ItemKind::Struct(definition) => {
                Some((definition.name.name.clone(), definition.clone()))
            }
            _ => None,
        })
        .collect::<HashMap<_, _>>();
    let mut items = Vec::new();
    let mut function_rewrites = FunctionCallRewrites::default();
    // A method request can be ordered before the function instance whose body
    // contains the call. Replay the rewrites once every instance in this
    // batch exists (#198).
    struct MethodRewrite {
        base: String,
        method: String,
        specialized: String,
        args: Vec<Type>,
        /// Two copies of one generic body share a span, so the rewrite has
        /// to tell `echo<i32>` from `echo<i64>` by the method's bindings.
        binding: MethodBinding,
        span: Span,
    }
    let mut method_rewrites: Vec<MethodRewrite> = Vec::new();
    for request in ordered_requests {
        match request {
            MonomorphRequest::Function {
                source,
                type_params,
                mapping,
                call_span,
                is_imported,
            } => {
                // Prefer a real template body over the import stub: the
                // defining unit cannot pre-instantiate downstream concrete
                // types, so the consuming unit emits the instance itself.
                let template;
                let mut imported_no_sanitize = None;
                let (source, is_imported) = if *is_imported {
                    let overloads = imported_fn_templates.get(&source.name.name).map_or(&[][..], Vec::as_slice);
                    let found = match overloads {
                        [only] => Some(only),
                        _ => overloads.iter().find(|(known, _)| signature(known) == signature(source)),
                    };
                    if let Some((tmpl, no_sanitize)) = found {
                        template = tmpl.clone();
                        imported_no_sanitize = Some(no_sanitize);
                        (&template, false)
                    } else {
                        (source.as_ref(), true)
                    }
                } else {
                    (source.as_ref(), false)
                };
                let source = source;
                let args = ordered_args(type_params, mapping);

                let mangled = mangle_function_instance(source, &args, mapping);
                let key = format!("fn::{mangled}");

                // Always rewrite call sites, even if the function was already
                // monomorphized from a different call site. The dedup below
                // prevents generating duplicate function definitions.
                function_rewrites
                    .entry(source.name.name.clone())
                    .or_default()
                    .push(FunctionCallRewrite {
                        args: args.clone(),
                        mangled: mangled.clone(),
                        span: *call_span,
                        param_count: source.parameters.len(),
                        callee: callee_key(&source.parameters, source.return_type.as_ref(), mapping),
                    });

                if !generated.insert(key) {
                    continue;
                }
                let mut func = source.clone();
                func.generics = None;
                func.name = ast::Identifier {
                    name: mangled,
                    span: func.name.span,
                };
                for param in &mut func.parameters {
                    param.param_type = substitute_ast_type(&param.param_type, mapping);
                }
                if let Some(return_type) = &mut func.return_type {
                    *return_type = substitute_ast_type(return_type, mapping);
                }
                substitute_block_types(&mut func.body, mapping);

                // Imported generic functions have no body in this unit: emit
                // an external declaration (marked with the synthetic
                // `agm_import` attribute; codegen skips the body) so the
                // mangled instance resolves against the library object.
                let attributes = if is_imported {
                    vec![ast::Attribute {
                        name: ast::Identifier {
                            name: "agm_import".to_string(),
                            span: Span::default(),
                        },
                        args: Vec::new(),
                        span: Span::default(),
                    }]
                } else {
                    let mut attributes = vec![monomorph_instance_attr()];
                    // Keep `#[no_sanitize]` on the specialization so codegen
                    // exempts exactly this instance's emitted symbol.
                    match imported_no_sanitize {
                        Some(attrs) => attributes.extend(attrs.iter().cloned()),
                        None => attributes.extend(template_no_sanitize_attrs(program, source)),
                    }
                    attributes
                };

                items.push(ast::Item {
                    kind: ast::ItemKind::Function(func),
                    span: source.name.span,
                    visibility: if is_imported {
                        ast::Visibility::Public
                    } else {
                        ast::Visibility::Private
                    },
                    attributes,
                });
            }
            MonomorphRequest::ImplMethod {
                impl_item,
                method,
                type_params,
                mapping,
                call_span,
            } => {
                let impl_item = impl_item.as_ref();
                let method = method.as_ref();
                let has_method_generics = method.generics.is_some();
                let base = impl_self_base_name(&impl_item.self_type).unwrap_or_default();
                let concrete_self_type = substitute_ast_type(&impl_item.self_type, mapping);
                let (concrete_owner, owner_args) = impl_self_owner(&concrete_self_type);
                let owner_params = impl_type_params(impl_item);
                let has_unresolved_owner_arg = owner_params.iter().any(|name| {
                    matches!(
                        mapping.get(name),
                        Some(Type::Named { path, generics })
                            if path.len() == 1 && path[0] == *name && generics.is_empty()
                    )
                });
                let is_unresolved_template_call = has_unresolved_owner_arg
                    && impl_item.items.iter().any(|item| {
                        let ast::ImplItemKind::Function(func) = item else {
                            return false;
                        };
                        func.span.file == call_span.file
                            && func.span.start <= call_span.start
                            && func.span.end >= call_span.end
                    });
                let concrete_params = method
                    .parameters
                    .iter()
                    .map(|param| {
                        Type::from_ast(&param.param_type)
                            .substitute(mapping)
                            .canonical_key()
                    })
                    .collect::<Vec<_>>();
                let concrete_return = method
                    .return_type
                    .as_ref()
                    .map(|ty| Type::from_ast(ty).substitute(mapping).canonical_key());
                let concrete_method_name = concrete_method_name(method, type_params, mapping);
                let specialized_name = crate::mangling::method_symbol(
                    &concrete_owner,
                    &concrete_method_name,
                    &concrete_params,
                    concrete_return.as_deref(),
                    method.is_variadic,
                );
                let key = format!("impl::{specialized_name}");
                // Rewrite concrete call sites before deduplication; different
                // requests may target different method specializations.
                // Keep template-body calls on the generic method path until
                // their owner is instantiated; an identity mapping can look
                // concrete when a global type shares the parameter's name.
                let binding = MethodBinding::new(method, mapping);
                // Any other call has its name and its receiver's type already.
                let names_instance = has_method_generics || method.method_kind == ast::MethodKind::Static;
                if !is_unresolved_template_call && names_instance {
                    method_rewrites.push(MethodRewrite {
                        base: base.clone(),
                        method: method.name.name.clone(),
                        specialized: concrete_method_name.clone(),
                        args: owner_args.clone(),
                        binding: binding.clone(),
                        span: *call_span,
                    });
                    rewrite_method_calls(
                        program,
                        &mut items,
                        &base,
                        &method.name.name,
                        &concrete_method_name,
                        &owner_args,
                        &binding,
                        call_span,
                        &structs,
                    );
                }
                // A method's generic arguments do not belong to its owner type.
                // Emit only this method so another specialization on the same
                // owner cannot shadow it or erase its generic signature.
                if !generated.insert(key) {
                    continue;
                }
                let mut new_impl = impl_item.clone();
                new_impl.generics = None;
                new_impl.self_type = substitute_ast_type(&impl_item.self_type, mapping);
                let mut method = method.clone();
                method.generics = None;
                method.name.name = concrete_method_name;
                method.attributes.push(monomorph_instance_attr());
                for param in &mut method.parameters {
                    param.param_type = substitute_ast_type(&param.param_type, mapping);
                }
                if let Some(return_type) = &mut method.return_type {
                    *return_type = substitute_ast_type(return_type, mapping);
                }
                substitute_block_types(&mut method.body, mapping);
                new_impl.items = vec![ast::ImplItemKind::Function(Box::new(method))];

                items.push(ast::Item {
                    kind: ast::ItemKind::Impl(new_impl),
                    span: impl_item.self_type.span,
                    visibility: ast::Visibility::Private,
                    attributes: Vec::new(),
                });
            }
        }
    }
    // Instances created later in this batch were absent for the first rewrite.
    for rewrite in &method_rewrites {
        rewrite_method_calls(
            program,
            &mut items,
            &rewrite.base,
            &rewrite.method,
            &rewrite.specialized,
            &rewrite.args,
            &rewrite.binding,
            &rewrite.span,
            &structs,
        );
    }
    // One walk applies every function rewrite. Method rewrites above only
    // touch method calls, so running these after them is equivalent.
    rewrite_function_calls(program, &function_rewrites);
    items
}

pub(crate) fn substitute_block_types(block: &mut ast::Block, mapping: &HashMap<String, Type>) {
    Substitute(mapping).block(block)
}

/// Replaces type parameters in every written type of an instance's body, and in
/// every type the checker recorded: the generic body was checked once with its
/// parameters opaque, so an instance's expression types are those, substituted
/// (#179).
struct Substitute<'a>(&'a HashMap<String, Type>);

impl VisitMut for Substitute<'_> {
    fn expression(&mut self, expr: &mut ast::Expression) {
        if let Some(ty) = expr.ty.get() {
            expr.ty.set(substitute_ast_type(&ty, self.0));
        }
        match expr.kind.as_mut() {
            // A parameter named as a value becomes the type, which is not
            // substituted a second time.
            ast::ExpressionKind::Identifier(ident) => {
                if let Some(rewrite) = self.0.get(&ident.name) {
                    let ty = type_to_ast(rewrite, ident.span);
                    *expr.kind = ast::ExpressionKind::TypeName(ty);
                }
                return;
            }
            ast::ExpressionKind::StructLiteral { path, .. } => {
                if let Some(last) = path.last_mut()
                    && let Some(Type::Named { path, .. }) = self.0.get(&last.name)
                    && let Some(new_name) = path.last()
                {
                    last.name = new_name.clone();
                }
            }
            _ => {}
        }
        walk_expression_mut(self, expr);
    }

    fn ty(&mut self, ty: &mut ast::Type) {
        // The resolved model has no compile-time values, so a type holding one
        // (`extent<3>`, `Block<T, N + 1>`) keeps its shape around each value.
        if holds_value(ty) {
            walk_type_mut(self, ty);
        } else {
            *ty = type_to_ast(&Type::from_ast(ty).substitute(self.0), ty.span);
        }
    }
}

pub(crate) fn substitute_ast_type(ty: &ast::Type, mapping: &HashMap<String, Type>) -> ast::Type {
    let mut out = ty.clone();
    Substitute(mapping).ty(&mut out);
    out
}

fn holds_value(ty: &ast::Type) -> bool {
    struct Values(bool);
    impl<'ast> Visit<'ast> for Values {
        fn ty(&mut self, ty: &'ast ast::Type) {
            self.0 |= matches!(ty.kind.as_ref(), ast::TypeKind::Value(_));
            walk_type(self, ty);
        }
    }
    let mut values = Values(false);
    values.ty(ty);
    values.0
}

/// The generic functions of imported modules by name, each overload with its
/// `#[no_sanitize]` attributes, which a `FunctionItem` does not carry.
type ImportedFunctions = HashMap<String, Vec<(ast::FunctionItem, Vec<ast::Attribute>)>>;

/// The declared parameter and return types, which tell overloads apart.
pub(crate) fn signature(func: &ast::FunctionItem) -> (Vec<Type>, Type) {
    (parameter_types(func), func.return_type.as_ref().map_or(Type::Unit, Type::from_ast))
}

fn parameter_types(func: &ast::FunctionItem) -> Vec<Type> {
    func.parameters.iter().map(|param| Type::from_ast(&param.param_type)).collect()
}

/// One generic function instance's call-site rewrite.
struct FunctionCallRewrite {
    args: Vec<Type>,
    mangled: String,
    /// An identifier call matches only at the requesting call site.
    span: Span,
    /// A `Name<T...>(...)` call elsewhere matches by its type arguments and
    /// arity, if only one instance does.
    param_count: usize,
    /// The instance's function type. Copies of one body share spans, and only
    /// the callee type that each copy's call recorded tells them apart.
    callee: String,
}

/// The type of a function, as the checker records it for a callee.
fn callee_key(parameters: &[ast::Parameter], return_type: Option<&ast::Type>, mapping: &HashMap<String, Type>) -> String {
    let concrete = |ty: &ast::Type| Type::from_ast(ty).substitute(mapping);
    let params = parameters.iter().map(|param| concrete(&param.param_type)).collect();
    let return_type = Box::new(return_type.map_or(Type::Unit, concrete));
    recorded_key(&Type::Function { params, return_type }.to_ast())
}

/// `ty` read back from the tree, so that types compare as the checker's do.
fn recorded_key(ty: &ast::Type) -> String {
    Type::from_ast(ty).canonical_key()
}

/// Rewrites for every function request, keyed by the template's name.
type FunctionCallRewrites = HashMap<String, Vec<FunctionCallRewrite>>;

fn rewrite_function_calls(program: &mut ast::Program, rewrites: &FunctionCallRewrites) {
    let mut rewriter = RewriteFunctionCalls(rewrites);
    program.items.iter_mut().for_each(|item| rewriter.item(item));
}

struct RewriteFunctionCalls<'a>(&'a FunctionCallRewrites);

impl VisitMut for RewriteFunctionCalls<'_> {
    /// A template keeps its calls as written: each instance is a copy of it,
    /// and an instance named here would become the callee of all of them.
    fn item(&mut self, item: &mut ast::Item) {
        if item_type_params(item).is_empty() {
            walk_item_mut(self, item);
        }
    }

    fn function(
        &mut self,
        generics: Option<&ast::Generics>,
        parameters: &mut [ast::Parameter],
        return_type: Option<&mut ast::Type>,
        body: Option<&mut ast::Block>,
    ) {
        if type_params(generics).is_empty() {
            walk_function_mut(self, parameters, return_type, body);
        }
    }

    fn expression(&mut self, expr: &mut ast::Expression) {
        if let ast::ExpressionKind::Call { function, arguments } = expr.kind.as_mut() {
            let callee = function.ty.get().map(|ty| recorded_key(&ty));
            let rule = match function.kind.as_ref() {
                ast::ExpressionKind::Identifier(ident) => self
                    .0
                    .get(&ident.name)
                    .and_then(|rules| {
                        rules.iter().find(|rule| rule.span == expr.span && callee.as_ref() == Some(&rule.callee))
                    }),
                ast::ExpressionKind::TypeName(ty) => match ty.kind.as_ref() {
                    ast::TypeKind::Named(named) if named.path.len() == 1 => {
                        self.0.get(&named.path[0].name).and_then(|rules| {
                            let actual_args: Vec<Type> =
                                named.generics.iter().flatten().map(Type::from_ast).collect();
                            let mut fitting = rules
                                .iter()
                                .filter(|rule| arguments.len() == rule.param_count && actual_args == rule.args);
                            let first = fitting.clone().next()?;
                            fitting
                                .clone()
                                .find(|rule| rule.span == expr.span)
                                .or_else(|| fitting.all(|rule| rule.mangled == first.mangled).then_some(first))
                        })
                    }
                    _ => None,
                },
                _ => None,
            };
            if let Some(rule) = rule {
                rename_callee(function, rule.mangled.clone());
            }
        }
        walk_expression_mut(self, expr);
    }
}

/// Compares each call of an instance with the callee type the checker recorded
/// for that call. A difference would run another instance's code.
pub(crate) fn check_instance_calls(program: &ast::Program) -> Result<(), Vec<Diagnostic>> {
    struct InstanceCalls<'a> {
        instances: HashMap<&'a str, String>,
        errors: Vec<Diagnostic>,
    }
    impl<'ast> Visit<'ast> for InstanceCalls<'_> {
        fn item(&mut self, item: &'ast ast::Item) {
            if item_type_params(item).is_empty() {
                walk_item(self, item);
            }
        }

        fn function(
            &mut self,
            generics: Option<&'ast ast::Generics>,
            parameters: &'ast [ast::Parameter],
            return_type: Option<&'ast ast::Type>,
            body: Option<&'ast ast::Block>,
        ) {
            if type_params(generics).is_empty() {
                walk_function(self, parameters, return_type, body);
            }
        }

        fn expression(&mut self, expr: &'ast ast::Expression) {
            if let ast::ExpressionKind::Call { function, .. } = expr.kind.as_ref()
                && let ast::ExpressionKind::Identifier(callee) = function.kind.as_ref()
                && let Some(instance) = self.instances.get(callee.name.as_str())
                && let Some(checked) = function.ty.get()
                && recorded_key(&checked) != *instance
            {
                let message = msg::wrong_generic_instance(&recorded_key(&checked), instance);
                self.errors.push(Diagnostic::error(expr.span, message));
            }
            walk_expression(self, expr);
        }
    }
    let instances = program
        .items
        .iter()
        .filter(|item| is_monomorph_instance(&item.attributes))
        .filter_map(|item| match &item.kind {
            ast::ItemKind::Function(func) => {
                let callee = callee_key(&func.parameters, func.return_type.as_ref(), &HashMap::default());
                Some((func.name.name.as_str(), callee))
            }
            _ => None,
        })
        .collect();
    let mut calls = InstanceCalls { instances, errors: Vec::new() };
    program.items.iter().for_each(|item| calls.item(item));
    if calls.errors.is_empty() { Ok(()) } else { Err(calls.errors) }
}

/// Points a call at an instance. Renaming the callee does not change its type.
fn rename_callee(function: &mut ast::Expression, name: String) {
    let span = function.span;
    *function.kind = ast::ExpressionKind::Identifier(ast::Identifier { name, span });
}

fn rewrite_method_calls(
    program: &mut ast::Program,
    pending: &mut [ast::Item],
    base: &str,
    method: &str,
    specialized_name: &str,
    args: &[Type],
    binding: &MethodBinding,
    span: &Span,
    structs: &HashMap<String, ast::StructItem>,
) {
    let contains_call =
        |body: Span| body.file == span.file && body.start <= span.start && body.end >= span.end;
    let count_item = |item: &ast::Item| match &item.kind {
        ast::ItemKind::Function(function) => usize::from(contains_call(function.body.span)),
        ast::ItemKind::Impl(implementation) => implementation
            .items
            .iter()
            .filter(|member| {
                matches!(member, ast::ImplItemKind::Function(function) if contains_call(function.span))
            })
            .count(),
        _ => 0,
    };
    let matching_bodies: usize = program.items.iter().map(count_item).sum::<usize>()
        + pending.iter().map(count_item).sum::<usize>();
    let mut rewrite = MethodCallRewrite {
        scope: BareCallScope::default(),
        base,
        method,
        specialized_name,
        args,
        binding,
        span,
        structs,
        unique_call_site: matching_bodies == 1,
    };
    let mut apply = |item: &mut ast::Item| match &mut item.kind {
        ast::ItemKind::Function(func) if contains_call(func.body.span) => {
            rewrite.scope = rewrite.parameter_scope(&func.parameters, None);
            rewrite.block(&mut func.body);
        }
        ast::ItemKind::Impl(impl_item) => {
            let owner = Type::from_ast(&impl_item.self_type);
            for member in &mut impl_item.items {
                if let ast::ImplItemKind::Function(func) = member
                    && contains_call(func.span)
                {
                    rewrite.scope = rewrite.parameter_scope(&func.parameters, Some(&owner));
                    rewrite.block(&mut func.body);
                }
            }
        }
        _ => {}
    };
    for item in &mut program.items {
        apply(item);
    }
    for item in pending {
        apply(item);
    }
}

struct MethodCallRewrite<'a> {
    base: &'a str,
    method: &'a str,
    specialized_name: &'a str,
    args: &'a [Type],
    binding: &'a MethodBinding,
    span: &'a Span,
    structs: &'a HashMap<String, ast::StructItem>,
    unique_call_site: bool,
    /// Bindings visible at the node being walked.
    scope: BareCallScope,
}

/// What one method specialization binds its own type parameters to, and
/// the declared parameter types (receiver excluded) those come from.
#[derive(Clone)]
struct MethodBinding {
    vars: HashSet<String>,
    /// `None` for a parameter that mentions none of `vars`.
    params: Vec<Option<Type>>,
    bindings: HashMap<String, Type>,
}

impl MethodBinding {
    fn new(method: &ast::ImplFunction, mapping: &HashMap<String, Type>) -> Self {
        let vars = method
            .generics
            .iter()
            .flat_map(|generics| &generics.params)
            .filter_map(|param| match param {
                ast::GenericParam::Type(type_param) => Some(type_param.name.name.clone()),
                ast::GenericParam::Lifetime(_) | ast::GenericParam::Const { .. } => None,
            })
            .collect::<HashSet<_>>();
        let params = method
            .parameters
            .iter()
            .skip(usize::from(method.method_kind != ast::MethodKind::Static))
            .map(|param| {
                let declared = Type::from_ast(&param.param_type);
                type_mentions_vars(&declared, &vars).then_some(declared)
            })
            .collect();
        let bindings = vars
            .iter()
            .filter_map(|var| Some((var.clone(), mapping.get(var)?.clone())))
            .collect();
        Self {
            vars,
            params,
            bindings,
        }
    }
}

impl MethodCallRewrite<'_> {
    fn parameter_scope(&self, params: &[ast::Parameter], owner: Option<&Type>) -> BareCallScope {
        let mapping = owner
            .map(|ty| HashMap::from_iter([("Self".to_string(), ty.clone())]))
            .unwrap_or_default();
        params
            .iter()
            .map(|param| {
                (
                    param.name.name.clone(),
                    Some(Type::from_ast(&param.param_type).substitute(&mapping)),
                )
            })
            .collect()
    }

    fn receiver_type(&self, receiver: &ast::Expression, scope: &BareCallScope) -> Option<Type> {
        // Typeck records every receiver's type, and cloned instance bodies
        // carry it substituted. Re-deriving it here lost the type of calls in
        // lowered lambda bodies, whose spans also sit inside the enclosing
        // function (#210).
        if let Some(ty) = receiver.ty.get() {
            return Some(Type::from_ast(&ty));
        }
        match receiver.kind.as_ref() {
            ast::ExpressionKind::TypeName(ty) => Some(Type::from_ast(ty)),
            ast::ExpressionKind::Cast { target_type, .. } => Some(Type::from_ast(target_type)),
            ast::ExpressionKind::FieldAccess { object, field } => {
                let owner = self.receiver_type(object, scope)?;
                let mut owner = &owner;
                while let Type::Pointer { inner, .. } | Type::Reference { inner, .. } = owner {
                    owner = inner;
                }
                let Type::Named { path, generics } = owner else {
                    return None;
                };
                let definition = self.structs.get(path.last()?)?;
                let field = definition
                    .fields
                    .iter()
                    .find(|candidate| candidate.name.name == field.name)?;
                let mapping = build_mapping_from_generics(definition.generics.as_ref(), generics);
                Some(Type::from_ast(&field.field_type).substitute(&mapping))
            }
            ast::ExpressionKind::Move(inner) | ast::ExpressionKind::Comptime(inner) => {
                self.receiver_type(inner, scope)
            }
            ast::ExpressionKind::Reference {
                is_mutable,
                expression,
            } => self
                .receiver_type(expression, scope)
                .map(|inner| Type::Pointer {
                    is_mutable: *is_mutable,
                    is_volatile: false,
                    inner: Box::new(inner),
                }),
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::Dereference,
                operand,
            } => match self.receiver_type(operand, scope)? {
                Type::Pointer { inner, .. } | Type::Reference { inner, .. } => Some(*inner),
                _ => None,
            },
            _ => infer_bare_arg_type(receiver, scope),
        }
    }

    fn receiver_matches(&self, receiver: &ast::Expression, scope: &BareCallScope) -> bool {
        if matches!(receiver.kind.as_ref(), ast::ExpressionKind::Identifier(id)
            if id.name == self.base && !scope.contains_key(&id.name))
        {
            return true;
        }
        let ty = self.receiver_type(receiver, scope);
        let Some(mut ty) = ty.as_ref() else {
            // Semantic analysis identifies a unique call directly. Cloned
            // bodies share spans, so they also need a concrete owner match.
            return self.unique_call_site;
        };
        while let Type::Pointer { inner, .. } | Type::Reference { inner, .. } = ty {
            ty = inner;
        }
        match ty {
            Type::Primitive(_) => self.args.is_empty() && ty.canonical_key() == self.base,
            Type::Named { path, generics } => path.last().is_some_and(|name| {
                (name == self.base && generics == self.args)
                    || (generics.is_empty() && name == &mangle_name(self.base, self.args))
            }),
            _ => false,
        }
    }

    /// The call's arguments must bind the method's own type parameters as
    /// this specialization does. Cloned instances share the generic body's
    /// span, so span and owner alone would rename every copy to the first
    /// specialization. As in the checker, the first argument that mentions
    /// a parameter binds it; a later one may reach it by a conversion the
    /// checker accepted (`pick(wide, narrow)` is `pick<i64>`). Parameters
    /// without one (`f64 extra`) are the same in every specialization.
    /// A call with no recorded types is renamed only when it is the only
    /// body that contains the span.
    fn arguments_match(&self, arguments: &[ast::Expression]) -> bool {
        let binding = self.binding;
        if binding.params.len() != arguments.len() {
            return self.unique_call_site;
        }
        let mut matched = true;
        let mut bound: HashMap<String, Type> = HashMap::default();
        for (argument, declared) in arguments.iter().zip(binding.params.iter()) {
            let Some(declared) = declared else {
                continue;
            };
            let Some(actual) = argument.ty.get() else {
                matched = false;
                continue;
            };
            let mut found = HashMap::default();
            if unify_call_arg(declared, &Type::from_ast(&actual), &binding.vars, &mut found) {
                for (var, ty) in found {
                    bound.entry(var).or_insert(ty);
                }
            } else if type_mentions_vars(&declared.substitute(&bound), &binding.vars) {
                // A conversion cannot bind a parameter nothing bound yet.
                return false;
            }
        }
        let agrees = bound.iter().all(|(var, ty)| {
            binding
                .bindings
                .get(var)
                .is_some_and(|expected| expected.canonical_key() == ty.canonical_key())
        });
        agrees && (matched || self.unique_call_site)
    }

    fn bind_let(binding: &ast::LetStatement, scope: &mut BareCallScope) {
        let ty = binding.type_annotation.as_ref().map(Type::from_ast).or_else(|| {
            binding.initializer.as_ref().and_then(|init| infer_bare_arg_type(init, scope))
        });
        bind_pattern(&binding.pattern, ty, scope);
    }

    fn rename(&self, expr: &mut ast::Expression) {
        let ast::ExpressionKind::MethodCall { receiver, method, arguments } = expr.kind.as_mut() else {
            return;
        };
        if expr.span != *self.span
            || method.name != self.method
            || !self.receiver_matches(receiver, &self.scope)
            || !self.arguments_match(arguments)
        {
            return;
        }
        method.name = self.specialized_name.to_string();
        let static_receiver = matches!(receiver.kind.as_ref(), ast::ExpressionKind::TypeName(_))
            || matches!(receiver.kind.as_ref(), ast::ExpressionKind::Identifier(id)
                if id.name == self.base && !self.scope.contains_key(&id.name));
        if static_receiver
            && !matches!(receiver.kind.as_ref(), ast::ExpressionKind::TypeName(ty)
                if matches!(ty.kind.as_ref(), ast::TypeKind::Primitive(_)))
        {
            let named = ast::NamedType {
                path: vec![ast::Identifier { name: self.base.to_string(), span: receiver.span }],
                generics: Some(self.args.iter().map(|arg| type_to_ast(arg, receiver.span)).collect()),
            };
            *receiver.kind = ast::ExpressionKind::TypeName(ast::Type {
                kind: Box::new(ast::TypeKind::Named(named)),
                span: receiver.span,
            });
        }
    }

    /// A generic `__index_get` has no symbol under its own name, so the index
    /// becomes a call of the instance.
    fn call_index(&self, expr: &mut ast::Expression) {
        let ast::ExpressionKind::Index { object, index } = expr.kind.as_ref() else {
            return;
        };
        if self.method == "__index_get"
            && self.specialized_name != self.method
            && (*self.span == object.span || *self.span == expr.span)
            && self.receiver_matches(object, &self.scope)
            && self.arguments_match(std::slice::from_ref(index))
        {
            let method = ast::Identifier { name: self.specialized_name.to_string(), span: expr.span };
            let (receiver, arguments) = (object.clone(), vec![(**index).clone()]);
            *expr.kind = ast::ExpressionKind::MethodCall { receiver, method, arguments };
        }
    }
}

impl VisitMut for MethodCallRewrite<'_> {
    fn block(&mut self, block: &mut ast::Block) {
        let saved = self.scope.clone();
        walk_block_mut(self, block);
        self.scope = saved;
    }

    fn local(&mut self, binding: &mut ast::LetStatement) {
        walk_local_mut(self, binding);
        Self::bind_let(binding, &mut self.scope);
    }

    fn expression(&mut self, expr: &mut ast::Expression) {
        self.rename(expr);
        let saved = match expr.kind.as_mut() {
            // An assigned index stays one: it is not a read.
            ast::ExpressionKind::Binary { left, operator, right }
                if assignment(operator).is_some()
                    && matches!(left.kind.as_ref(), ast::ExpressionKind::Index { .. }) =>
            {
                walk_expression_mut(self, left);
                return self.expression(right);
            }
            ast::ExpressionKind::Match { expression, arms } => {
                self.expression(expression);
                for arm in arms {
                    let saved = self.scope.clone();
                    bind_pattern(&arm.pattern, None, &mut self.scope);
                    if let Some(guard) = &mut arm.guard {
                        self.expression(guard);
                    }
                    self.expression(&mut arm.body);
                    self.scope = saved;
                }
                return;
            }
            ast::ExpressionKind::ForIn { iterable, body, binding, item_type, .. } => {
                self.expression(iterable);
                let saved = self.scope.clone();
                self.scope.insert(binding.name.clone(), item_type.as_deref().map(Type::from_ast));
                self.block(body);
                self.scope = saved;
                return;
            }
            // The loop variable lives as long as the loop.
            ast::ExpressionKind::For { .. } => Some(self.scope.clone()),
            _ => None,
        };
        walk_expression_mut(self, expr);
        if let Some(saved) = saved {
            self.scope = saved;
        }
        self.call_index(expr);
    }
}

fn type_to_ast(ty: &Type, span: Span) -> ast::Type {
    let kind = match ty {
        Type::Unit | Type::Never => ast::TypeKind::Tuple(Vec::new()),
        Type::Primitive(p) => ast::TypeKind::Primitive(p.clone()),
        Type::Named { path, generics } => ast::TypeKind::Named(ast::NamedType {
            path: path
                .iter()
                .map(|name| ast::Identifier {
                    name: name.clone(),
                    span,
                })
                .collect(),
            generics: if generics.is_empty() {
                None
            } else {
                Some(
                    generics
                        .iter()
                        .map(|inner| type_to_ast(inner, span))
                        .collect(),
                )
            },
        }),
        Type::Reference { is_mutable, inner } => ast::TypeKind::Reference(ast::ReferenceType {
            is_mutable: *is_mutable,
            lifetime: None,
            inner: Box::new(type_to_ast(inner, span)),
        }),
        Type::Pointer {
            is_mutable,
            is_volatile,
            inner,
        } => ast::TypeKind::Pointer(ast::PointerType {
            is_mutable: *is_mutable,
            is_volatile: *is_volatile,
            inner: Box::new(type_to_ast(inner, span)),
        }),
        Type::Slice { element } => ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier {
                name: "Slice".to_string(),
                span,
            }],
            generics: Some(vec![type_to_ast(element, span)]),
        }),
        Type::Task(inner) => ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier {
                name: "Task".to_string(),
                span,
            }],
            generics: Some(vec![type_to_ast(inner, span)]),
        }),
        Type::Array { element, size } => ast::TypeKind::Array(Box::new(ast::ArrayType {
            element_type: Box::new(type_to_ast(element, span)),
            size: *size as i64,
            span,
        })),
        Type::Optional { inner } => ast::TypeKind::Optional(Box::new(type_to_ast(inner, span))),
        Type::Tuple(items) => {
            ast::TypeKind::Tuple(items.iter().map(|inner| type_to_ast(inner, span)).collect())
        }
        Type::Function {
            params,
            return_type,
        } => ast::TypeKind::Function(ast::FunctionType {
            parameters: params
                .iter()
                .map(|inner| type_to_ast(inner, span))
                .collect(),
            return_type: Box::new(type_to_ast(return_type, span)),
        }),
        Type::Unknown => ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier {
                name: "_".to_string(),
                span,
            }],
            generics: None,
        }),
    };
    ast::Type {
        kind: Box::new(kind),
        span,
    }
}

fn type_params(generics: Option<&ast::Generics>) -> HashSet<String> {
    type_param_names(generics).into_iter().collect()
}

/// The type parameters `item` puts in scope for all it contains.
fn item_type_params(item: &ast::Item) -> HashSet<String> {
    match &item.kind {
        ast::ItemKind::Struct(item) => type_params(item.generics.as_ref()),
        ast::ItemKind::Enum(item) => type_params(item.generics.as_ref()),
        ast::ItemKind::Function(item) => type_params(item.generics.as_ref()),
        // `Self` is the implicit first type parameter of every trait, and
        // associated types stand for types as parameters do.
        ast::ItemKind::Trait(item) => {
            let mut scope = type_params(item.generics.as_ref());
            scope.insert("Self".to_string());
            for member in &item.items {
                if let ast::TraitItemKind::AssociatedType(assoc) = member {
                    scope.insert(assoc.name.name.clone());
                }
            }
            scope
        }
        ast::ItemKind::Impl(item) => impl_type_params(item).into_iter().collect(),
        _ => HashSet::default(),
    }
}

fn in_scope(scopes: &[HashSet<String>], name: &str) -> bool {
    scopes.iter().any(|scope| scope.contains(name))
}

fn collect_implicit_type_params(ty: &ast::Type, params: &mut HashSet<String>) {
    match ty.kind.as_ref() {
        ast::TypeKind::Value(_) => {}
        ast::TypeKind::Named(named) => {
            if let Some(generics) = &named.generics {
                for arg in generics {
                    collect_implicit_type_params(arg, params);
                }
            } else if named.path.len() == 1 {
                params.insert(named.path[0].name.clone());
            }
        }
        ast::TypeKind::Generic(generic) => {
            params.insert(generic.name.name.clone());
            for arg in &generic.args {
                collect_implicit_type_params(arg, params);
            }
        }
        ast::TypeKind::Reference(reference) => {
            collect_implicit_type_params(&reference.inner, params)
        }
        ast::TypeKind::Pointer(pointer) => collect_implicit_type_params(&pointer.inner, params),
        ast::TypeKind::Slice(slice) => collect_implicit_type_params(&slice.element_type, params),
        ast::TypeKind::Array(array) => collect_implicit_type_params(&array.element_type, params),
        ast::TypeKind::Optional(inner) => collect_implicit_type_params(inner, params),
        ast::TypeKind::Tuple(items) => {
            for item in items {
                collect_implicit_type_params(item, params);
            }
        }
        ast::TypeKind::Function(func) => {
            for param in &func.parameters {
                collect_implicit_type_params(param, params);
            }
            collect_implicit_type_params(&func.return_type, params)
        }
        ast::TypeKind::Primitive(_) => {}
    }
}

fn concrete_named_type(
    ty: &ast::Type,
    scopes: &Vec<HashSet<String>>,
) -> Option<(String, Vec<Type>)> {
    let ast::TypeKind::Named(named) = ty.kind.as_ref() else {
        return None;
    };
    let base = named.path.last()?.name.clone();
    let generics = named.generics.as_ref()?;
    let args = generics.iter().map(Type::from_ast).collect::<Vec<_>>();
    if args.iter().all(|arg| is_concrete_type(arg, scopes)) {
        Some((base, args))
    } else {
        None
    }
}

fn is_concrete_type(ty: &Type, scopes: &Vec<HashSet<String>>) -> bool {
    match ty {
        Type::Named { path, generics } => {
            if path.len() == 1 && in_scope(scopes, &path[0]) {
                return false;
            }
            generics.iter().all(|inner| is_concrete_type(inner, scopes))
        }
        Type::Array { element, .. } => is_concrete_type(element, scopes),
        Type::Slice { element } => is_concrete_type(element, scopes),
        Type::Task(inner) => is_concrete_type(inner, scopes),
        Type::Reference { inner, .. } | Type::Pointer { inner, .. } => {
            is_concrete_type(inner, scopes)
        }
        Type::Optional { inner } => is_concrete_type(inner, scopes),
        Type::Tuple(items) => items.iter().all(|inner| is_concrete_type(inner, scopes)),
        Type::Function {
            params,
            return_type,
        } => {
            params.iter().all(|inner| is_concrete_type(inner, scopes))
                && is_concrete_type(return_type, scopes)
        }
        Type::Primitive(_) | Type::Unit | Type::Never => true,
        Type::Unknown => false,
    }
}

fn build_mapping_from_generics(
    generics: Option<&ast::Generics>,
    args: &[Type],
) -> HashMap<String, Type> {
    let mut mapping = HashMap::default();
    if let Some(generics) = generics {
        for (param, arg) in generics.params.iter().zip(args.iter()) {
            if let ast::GenericParam::Type(type_param) = param {
                mapping.insert(type_param.name.name.clone(), arg.clone());
            }
        }
    }
    mapping
}

/// What the type parameters of `impl_item` stand for in `inst`, by the impl's
/// own names for them, or `None` if it is not an impl of that instance.
fn impl_mapping(impl_item: &ast::ImplItem, inst: &TypeInstance) -> Option<HashMap<String, Type>> {
    let (_, args) = impl_self_owner(&impl_item.self_type);
    impl_arguments(impl_item, &args, &inst.args, inst.mapping.keys().cloned().collect())
}

/// As `impl_mapping`, for `found` in place of the arguments `args` of the
/// impl's type. `declared` are the type parameters of an impl that lists none.
pub(crate) fn impl_arguments(
    impl_item: &ast::ImplItem,
    args: &[Type],
    found: &[Type],
    declared: HashSet<String>,
) -> Option<HashMap<String, Type>> {
    let mut params: HashSet<String> = impl_type_params(impl_item).into_iter().collect();
    if params.is_empty() {
        params = declared;
    }
    let mut mapping = HashMap::default();
    let applies = args.len() == found.len()
        && args.iter().zip(found).all(|(arg, found)| unify_call_arg(arg, found, &params, &mut mapping));
    applies.then_some(mapping)
}

fn impl_type_params(impl_item: &ast::ImplItem) -> Vec<String> {
    let mut params = impl_item.implicit_type_params.clone();
    if let Some(generics) = &impl_item.generics {
        for param in &generics.params {
            if let ast::GenericParam::Type(type_param) = param
                && !params.contains(&type_param.name.name)
            {
                params.push(type_param.name.name.clone());
            }
        }
    }
    params
}

fn is_generic_self_type(ty: &ast::Type) -> bool {
    matches!(ty.kind.as_ref(), ast::TypeKind::Named(named) if named.generics.is_some())
}

fn impl_self_base_name(ty: &ast::Type) -> Option<String> {
    match ty.kind.as_ref() {
        ast::TypeKind::Named(named) => named.path.last().map(|id| id.name.clone()),
        ast::TypeKind::Primitive(_) => Some(Type::from_ast(ty).canonical_key()),
        _ => None,
    }
}

fn impl_self_owner(ty: &ast::Type) -> (String, Vec<Type>) {
    if matches!(ty.kind.as_ref(), ast::TypeKind::Primitive(_)) {
        return (Type::from_ast(ty).canonical_key(), Vec::new());
    }
    let ast::TypeKind::Named(named) = ty.kind.as_ref() else {
        return (String::new(), Vec::new());
    };
    let base = named
        .path
        .last()
        .map(|id| id.name.clone())
        .unwrap_or_default();
    let args = named
        .generics
        .as_ref()
        .into_iter()
        .flatten()
        .map(Type::from_ast)
        .collect::<Vec<_>>();
    (mangle_name(&base, &args), args)
}

pub fn mangle_name(base: &str, args: &[Type]) -> String {
    let mut parts = Vec::new();
    for arg in args {
        parts.push(crate::mangling::sanitize_type_key(&arg.canonical_key()));
    }
    if parts.is_empty() {
        base.to_string()
    } else {
        format!("{}__{}", base, parts.join("_"))
    }
}

fn ordered_args(type_params: &[String], mapping: &HashMap<String, Type>) -> Vec<Type> {
    type_params
        .iter()
        .filter_map(|name| mapping.get(name).cloned())
        .collect()
}

/// Compute the full mangled function name including parameter type signature,
/// enabling disambiguation of overloaded generic functions with different
/// value parameter counts (e.g. alloc<i32>() vs alloc<i32>(i64)).
/// Format: `{name}__{K}_{args}__{P}_{params}__{hash}` — explicit arity
/// counts plus an FNV-1a-64 hash of the complete canonical signature make
/// distinct instances always distinct (see crate::mangling).
pub(crate) fn mangle_function_instance(
    source: &ast::FunctionItem,
    args: &[Type],
    mapping: &HashMap<String, Type>,
) -> String {
    let arg_keys = args
        .iter()
        .map(|arg| arg.canonical_key())
        .collect::<Vec<_>>();
    let param_keys = source
        .parameters
        .iter()
        .map(|param| {
            let concrete = Type::from_ast(&param.param_type).substitute(mapping);
            concrete.canonical_key()
        })
        .collect::<Vec<_>>();
    let ret_key = source
        .return_type
        .as_ref()
        .map(|ret| Type::from_ast(ret).substitute(mapping).canonical_key());
    crate::mangling::generic_instance_symbol(
        &source.name.name,
        &arg_keys,
        &param_keys,
        ret_key.as_deref(),
        source.is_variadic,
    )
}

/// Collect names of all generic functions (functions with generic type parameters).
/// Compute the full mangled function name including parameter type signature,
/// enabling disambiguation of overloaded generic functions with different
/// value parameter counts (e.g. alloc<i32>() vs alloc<i32>(i64)).
fn collect_generic_fns(program: &ast::Program) -> HashSet<String> {
    let mut fns = HashSet::default();
    for item in &program.items {
        if let ast::ItemKind::Function(func) = &item.kind
            && func.generics.is_some()
        {
            fns.insert(func.name.name.clone());
        }
    }
    fns
}

/// The generic function that a name, a number of type arguments and a parameter
/// count stand for. Of several overloads, any one would be a guess.
fn find_generic_fn<'a>(
    program: &'a ast::Program,
    imported_items: &'a [ast::Item],
    name: &str,
    type_arg_count: usize,
    param_count: usize,
) -> Option<&'a ast::FunctionItem> {
    let mut found = program.items.iter().chain(imported_items).filter_map(|item| match &item.kind {
        ast::ItemKind::Function(func)
            if func.name.name == name
                && func.generics.is_some()
                && func.parameters.len() == param_count
                && template_type_params(func).len() == type_arg_count =>
        {
            Some(func)
        }
        _ => None,
    });
    let first = found.next()?;
    found.all(|other| signature(other) == signature(first)).then_some(first)
}

/// Scan an expression tree for TypeName-style calls to generic functions with concrete
/// type arguments, and return the list as MonomorphRequest values so they can be processed
/// through the existing monomorphization pipeline.
/// TypeName-style calls to generic functions whose type arguments are all
/// concrete, as `(name, arguments, call span, parameter count)`.
struct RemainingCalls<'a> {
    generic_fns: &'a HashSet<String>,
    found: Vec<(String, Vec<Type>, Span, usize)>,
}

impl<'ast> Visit<'ast> for RemainingCalls<'_> {
    fn expression(&mut self, expr: &'ast ast::Expression) {
        if let ast::ExpressionKind::Call { function, arguments } = expr.kind.as_ref()
            && let ast::ExpressionKind::TypeName(ty) = function.kind.as_ref()
            && let ast::TypeKind::Named(named) = ty.kind.as_ref()
            && named.path.len() == 1
            && self.generic_fns.contains(&named.path[0].name)
            && let Some(generics) = &named.generics
        {
            let args: Vec<Type> = generics.iter().map(Type::from_ast).collect();
            if args.iter().all(is_concrete) {
                self.found.push((named.path[0].name.clone(), args, expr.span, arguments.len()));
            }
        }
        walk_expression(self, expr);
    }
}

/// Check if a type is fully concrete (no type parameter references).
fn is_concrete(ty: &Type) -> bool {
    match ty {
        Type::Named { generics, .. } => {
            // In a monomorphized body, all type params are substituted.
            // A Named type is concrete if all its generic args are concrete.
            generics.iter().all(is_concrete)
        }
        Type::Primitive(_) | Type::Unit | Type::Never => true,
        Type::Pointer { inner, .. } | Type::Reference { inner, .. } => is_concrete(inner),
        Type::Slice { element } => is_concrete(element),
        Type::Task(inner) => is_concrete(inner),
        Type::Optional { inner } => is_concrete(inner),
        Type::Tuple(items) => items.iter().all(is_concrete),
        Type::Function {
            params,
            return_type,
        } => params.iter().all(is_concrete) && is_concrete(return_type),
        Type::Array { element, .. } => is_concrete(element),
        Type::Unknown => false,
    }
}

/// Collect remaining concrete generic function calls that need monomorphization.
/// Returns MonomorphRequest values to be processed in a subsequent round.
fn collect_remaining_function_requests(
    program: &ast::Program,
    imported_items: &[ast::Item],
    items: &[ast::Item],
    generic_fns: &HashSet<String>,
    generated: &HashSet<String>,
) -> Vec<MonomorphRequest> {
    let mut requests = Vec::new();
    let mut calls = RemainingCalls { generic_fns, found: Vec::new() };
    items.iter().for_each(|item| calls.item(item));
    for (fn_name, concrete_args, call_span, param_count) in calls.found {
        if let Some(source) = find_generic_fn(program, imported_items, &fn_name, concrete_args.len(), param_count) {
            let mapping = build_mapping_from_generics(source.generics.as_ref(), &concrete_args);
            let full_mangled = mangle_function_instance(source, &concrete_args, &mapping);
            let key = format!("fn::{full_mangled}");
            if generated.contains(&key) {
                continue;
            }
            // Use source's type param order for deterministic mangling
            let type_params: Vec<String> = source
                .generics
                .as_ref()
                .map(|g| {
                    g.params
                        .iter()
                        .filter_map(|p| {
                            if let ast::GenericParam::Type(tp) = p {
                                mapping
                                    .contains_key(&tp.name.name)
                                    .then(|| tp.name.name.clone())
                            } else {
                                None
                            }
                        })
                        .collect()
                })
                .unwrap_or_default();
            // Only add if all type params are covered and at least one exists
            if !type_params.is_empty()
                && type_params.len()
                    == source
                        .generics
                        .as_ref()
                        .map(|g| g.params.len())
                        .unwrap_or(0)
            {
                requests.push(MonomorphRequest::Function {
                    source: Arc::new(source.clone()),
                    type_params,
                    mapping,
                    call_span,
                    is_imported: false,
                });
            }
        }
    }
    requests
}

/// Scope of known local bindings for bare-call inference. `None` means bound
// but type-unknown (e.g. destructured): calls using it are skipped, never
// guessed, so shadowing a generic function name can only suppress a request.
type BareCallScope = HashMap<String, Option<Type>>;

/// Best-effort type of an argument expression inside a substituted instance
// body. Only shapes with locally knowable types are covered; anything else
// yields None and the enclosing call is left for existing handling.
fn infer_bare_arg_type(expr: &ast::Expression, scope: &BareCallScope) -> Option<Type> {
    match expr.kind.as_ref() {
        ast::ExpressionKind::Identifier(ident) => scope.get(&ident.name).cloned().flatten(),
        ast::ExpressionKind::Reference {
            is_mutable,
            expression,
        } => {
            // Address-of always yields a Pointer (mirroring typeck); any
            // dereference-through happens in unify_call_arg, never here.
            infer_bare_arg_type(expression, scope).map(|inner| Type::Pointer {
                is_mutable: *is_mutable,
                is_volatile: false,
                inner: Box::new(inner),
            })
        }
        ast::ExpressionKind::Move(inner) | ast::ExpressionKind::Comptime(inner) => {
            infer_bare_arg_type(inner, scope)
        }
        ast::ExpressionKind::Cast { target_type, .. } => Some(Type::from_ast(target_type)),
        ast::ExpressionKind::Literal(ast::Literal::Bool(_)) => Some(Type::Primitive(ast::PrimitiveType::Bool)),
        ast::ExpressionKind::Literal(ast::Literal::String(_)) => Some(Type::Primitive(ast::PrimitiveType::Str)),
        _ => None,
    }
}

/// Whether a callee parameter type mentions any of the callee's own type
// parameters. Pairs without variables need no inference: typeck already
// proved them in the generic body and substitution preserves typing.
pub(crate) fn type_mentions_vars(ty: &Type, vars: &HashSet<String>) -> bool {
    match ty {
        Type::Named { path, generics } => {
            (path.len() == 1 && vars.contains(&path[0]))
                || generics.iter().any(|g| type_mentions_vars(g, vars))
        }
        Type::Reference { inner, .. } | Type::Pointer { inner, .. } => {
            type_mentions_vars(inner, vars)
        }
        Type::Slice { element } | Type::Optional { inner: element } | Type::Task(element) => {
            type_mentions_vars(element, vars)
        }
        Type::Array { element, .. } => type_mentions_vars(element, vars),
        Type::Tuple(items) => items.iter().any(|t| type_mentions_vars(t, vars)),
        Type::Function {
            params,
            return_type,
        } => {
            params.iter().any(|t| type_mentions_vars(t, vars))
                || type_mentions_vars(return_type, vars)
        }
        Type::Primitive(_) | Type::Unit | Type::Never | Type::Unknown => false,
    }
}

/// First-order unification of one callee parameter type against an argument
// type. Names in `vars` (the callee's own type params) bind; everything else
// must match structurally. Returns false on any doubt.
fn unify_call_arg(
    pattern: &Type,
    concrete: &Type,
    vars: &HashSet<String>,
    mapping: &mut HashMap<String, Type>,
) -> bool {
    if let Type::Named { path, generics } = pattern
        && path.len() == 1
        && generics.is_empty()
        && vars.contains(&path[0])
    {
        if let Some(bound) = mapping.get(&path[0]) {
            return bound == concrete;
        }
        mapping.insert(path[0].clone(), concrete.clone());
        return true;
    }
    match (pattern, concrete) {
        (
            Type::Reference {
                is_mutable: pm,
                inner: pi,
            },
            Type::Reference {
                is_mutable: cm,
                inner: ci,
            },
        ) => (!*pm || *cm) && unify_call_arg(pi, ci, vars, mapping),
        (
            Type::Reference { inner, .. },
            Type::Pointer {
                inner: found_inner, ..
            },
        ) => {
            // Mirrors typeck inference: a pointer to a reference
            // dereferences through before binding.
            match found_inner.as_ref() {
                Type::Reference { inner: deref, .. } => unify_call_arg(inner, deref, vars, mapping),
                _ => unify_call_arg(inner, found_inner, vars, mapping),
            }
        }
        (
            Type::Pointer { inner, .. },
            Type::Reference {
                inner: found_inner, ..
            },
        ) => unify_call_arg(inner, found_inner, vars, mapping),
        (
            Type::Pointer {
                is_mutable: pm,
                is_volatile: pv,
                inner: pi,
            },
            Type::Pointer {
                is_mutable: cm,
                is_volatile: cv,
                inner: ci,
            },
        ) => pm == cm && pv == cv && unify_call_arg(pi, ci, vars, mapping),
        (
            Type::Named {
                path: pp,
                generics: pg,
            },
            Type::Named {
                path: cp,
                generics: cg,
            },
        ) => {
            pp == cp
                && pg.len() == cg.len()
                && pg
                    .iter()
                    .zip(cg.iter())
                    .all(|(a, b)| unify_call_arg(a, b, vars, mapping))
        }
        (Type::Primitive(a), Type::Primitive(b)) => a == b,
        (Type::Unit, Type::Unit) => true,
        (Type::Never, _) | (_, Type::Never) => true,
        (Type::Slice { element: a }, Type::Slice { element: b })
        | (Type::Optional { inner: a }, Type::Optional { inner: b })
        | (Type::Task(a), Type::Task(b)) => unify_call_arg(a, b, vars, mapping),
        (
            Type::Array {
                element: a,
                size: sa,
            },
            Type::Array {
                element: b,
                size: sb,
            },
        ) => sa == sb && unify_call_arg(a, b, vars, mapping),
        (Type::Tuple(a), Type::Tuple(b)) => {
            a.len() == b.len()
                && a.iter()
                    .zip(b.iter())
                    .all(|(x, y)| unify_call_arg(x, y, vars, mapping))
        }
        (
            Type::Function {
                params: ap,
                return_type: ar,
            },
            Type::Function {
                params: bp,
                return_type: br,
            },
        ) => {
            ap.len() == bp.len()
                && ap
                    .iter()
                    .zip(bp.iter())
                    .all(|(x, y)| unify_call_arg(x, y, vars, mapping))
                && unify_call_arg(ar, br, vars, mapping)
        }
        _ => false,
    }
}

/// Source-ordered type parameter names of a generic function template.
pub(crate) fn template_type_params(source: &ast::FunctionItem) -> Vec<String> {
    type_param_names(source.generics.as_ref())
}

fn type_param_names(generics: Option<&ast::Generics>) -> Vec<String> {
    let params = generics.into_iter().flat_map(|generics| &generics.params);
    params
        .filter_map(|param| match param {
            ast::GenericParam::Type(param) => Some(param.name.name.clone()),
            _ => None,
        })
        .collect()
}

/// Walker discovering bare-Identifier calls to generic functions inside
// freshly substituted instance bodies, where no explicit type arguments
// exist to collect. Inferred mappings unify the callee template's parameters
// against locally knowable argument types; anything ambiguous is skipped.
fn bind_pattern(pattern: &ast::Pattern, ty: Option<Type>, scope: &mut BareCallScope) {
    match &pattern.kind {
        ast::PatternKind::Identifier(id) | ast::PatternKind::Move(id) => {
            scope.insert(id.name.clone(), ty);
        }
        _ => {
            // The type of a destructured part is not known here.
            let mut names = Vec::new();
            pattern_names(pattern, &mut names);
            scope.extend(names.into_iter().map(|id| (id.name.clone(), None)));
        }
    }
}

/// The methods of generic types that have no type parameters of their own, by
/// type and method name.
type GenericMethods = HashMap<(String, String), Vec<(Arc<ast::ImplItem>, Arc<ast::ImplFunction>)>>;

fn collect_generic_methods(impls: &[ast::ImplItem]) -> GenericMethods {
    let mut methods = GenericMethods::default();
    for item in impls {
        let Some(base) = impl_self_base_name(&item.self_type) else { continue };
        let owner = Arc::new(item.clone());
        for member in &item.items {
            if let ast::ImplItemKind::Function(method) = member
                && type_params(method.generics.as_ref()).is_empty()
            {
                let key = (base.clone(), method.name.name.clone());
                methods.entry(key).or_default().push((owner.clone(), Arc::new((**method).clone())));
            }
        }
    }
    methods
}

struct BareCallDiscoverer<'a> {
    methods: &'a GenericMethods,
    checker: &'a TypeChecker,
    /// The program's generic functions and its structs, by name.
    functions: HashMap<&'a str, Vec<&'a ast::FunctionItem>>,
    structs: HashMap<&'a str, &'a ast::StructItem>,
    resolved: &'a HashMap<CallSiteKey, ResolvedCallable>,
    imported: &'a ImportedFunctions,
    imported_templates: &'a ImportedTemplates,
    generated: &'a HashSet<String>,
    seen: HashSet<String>,
    requests: Vec<MonomorphRequest>,
    scope: BareCallScope,
    lineage: &'a mut Lineage,
    /// The instance whose body is being walked.
    caller: String,
    errors: Vec<Diagnostic>,
}

impl<'a> BareCallDiscoverer<'a> {
    /// Walks one instance, or each method of an impl's instance.
    fn instance(&mut self, item: &mut ast::Item) {
        let ast::ItemKind::Impl(impl_item) = &mut item.kind else {
            if let ast::ItemKind::Function(func) = &item.kind {
                self.caller = func.name.name.clone();
            }
            return self.item(item);
        };
        let owner = Type::from_ast(&impl_item.self_type);
        for member in &mut impl_item.items {
            match member {
                ast::ImplItemKind::Function(func) => {
                    self.caller = method_instance(&owner, &func.name.name, func.name.span);
                    self.function(func.generics.as_ref(), &mut func.parameters, func.return_type.as_mut(), Some(&mut func.body));
                }
                ast::ImplItemKind::Cast(cast) => {
                    self.caller = format!("{} cast", owner.canonical_key());
                    self.function(None, &mut cast.parameters, None, Some(&mut cast.body));
                }
                _ => {}
            }
        }
    }

    fn request(&mut self, request: MonomorphRequest) {
        match self.lineage.add(Some(&self.caller), &request) {
            Ok(_) => self.requests.push(request),
            Err(message) => self.errors.push(Diagnostic::error(request.call_span(), message)),
        }
    }

    /// The generic function that the call at `span` names, and whether it is
    /// imported. The checker's choice tells overloads apart, which an imported
    /// module exports for its templates.
    fn template(&self, name: &str, explicit: &[Type], arguments: &[ast::Expression], span: Span) -> Option<(&ast::FunctionItem, bool)> {
        let resolved = self.resolved.get(&(span.file, span.start, span.end, span.expansion));
        let imported = self.imported_templates.chosen(span);
        let fits = |func: &ast::FunctionItem| {
            func.parameters.len() == arguments.len()
                && template_type_params(func).len() >= explicit.len()
                && resolved.is_none_or(|chosen| {
                    let (parameters, return_type) = signature(func);
                    chosen.identity == CallableIdentity::from_decl_span(func.name.span, false)
                        || (parameters == chosen.parameters && return_type == chosen.return_type)
                })
                && imported.is_none_or(|chosen| signature(func) == *chosen)
        };
        let local = self.functions.get(name).into_iter().flatten().copied();
        let mut found: Vec<&ast::FunctionItem> = local.filter(|func| fits(func)).collect();
        let is_imported = found.is_empty();
        if is_imported {
            let imported = self.imported.get(name).into_iter().flatten().map(|(func, _)| func);
            found.extend(imported.filter(|func| fits(func)));
        }
        // Without a choice, one of several overloads would be a guess.
        if resolved.is_none() && imported.is_none() && found.len() > 1 {
            return None;
        }
        found.first().map(|func| (*func, is_imported))
    }

    /// The type of an argument, also of a field of a struct the program holds.
    fn argument_type(&self, expr: &ast::Expression) -> Option<Type> {
        let (object, field) = match expr.kind.as_ref() {
            ast::ExpressionKind::FieldAccess { object, field } => (object, field),
            ast::ExpressionKind::Reference { is_mutable, expression } => {
                let inner = Box::new(self.argument_type(expression)?);
                return Some(Type::Pointer { is_mutable: *is_mutable, is_volatile: false, inner });
            }
            ast::ExpressionKind::Move(inner) => return self.argument_type(inner),
            _ => {
                let checked = || expr.ty.get().map(|ty| Type::from_ast(&ty)).filter(is_concrete);
                return infer_bare_arg_type(expr, &self.scope).or_else(checked);
            }
        };
        let mut owner = self.argument_type(object)?;
        while let Type::Reference { inner, .. } | Type::Pointer { inner, .. } = owner {
            owner = *inner;
        }
        let Type::Named { path, generics } = owner else {
            return None;
        };
        let name = mangle_name(path.last()?, &generics);
        let fields = &self.structs.get(name.as_str())?.fields;
        let field = fields.iter().find(|candidate| candidate.name.name == field.name)?;
        Some(Type::from_ast(&field.field_type))
    }

    /// Requests the method that a call on a generic type means, which nothing
    /// has checked for this instance. Where the types known here do not tell
    /// the overloads apart, code generation instantiates the one it calls.
    fn visit_method_call(
        &mut self,
        receiver: &ast::Expression,
        name: &str,
        arguments: &[ast::Expression],
        span: Span,
    ) {
        let Some(mut owner) = self.argument_type(receiver) else { return };
        while let Type::Reference { inner, .. } | Type::Pointer { inner, .. } = owner {
            owner = *inner;
        }
        let Type::Named { path, generics: args } = &owner else { return };
        let Some(base) = path.last().filter(|_| !args.is_empty() && is_concrete(&owner)) else { return };
        let methods = self.methods;
        // `Box<T>.new(..)` names a type, and passes no receiver.
        let is_static = matches!(receiver.kind.as_ref(), ast::ExpressionKind::TypeName(_));
        let skip = usize::from(!is_static);
        let overloads = methods.get(&(base.clone(), name.to_string())).into_iter().flatten();
        let mut found: Vec<_> = overloads
            .filter(|(_, method)| {
                (method.method_kind == ast::MethodKind::Static) == is_static
                    && method.parameters.len() == arguments.len() + skip
            })
            .filter_map(|(item, method)| {
                // An impl for one concrete type is no instance of a template.
                let (_, params) = impl_self_owner(&item.self_type);
                let mapping = impl_arguments(item, &params, args, HashSet::default())?;
                (!mapping.is_empty() && self.checker.impl_applies(item, &mapping)).then_some((item, method, mapping))
            })
            .collect();
        if found.len() > 1 {
            let chosen = self.resolved.get(&(span.file, span.start, span.end, span.expansion));
            let is_chosen = |method: &ast::ImplFunction| {
                chosen.is_some_and(|chosen| {
                    chosen.identity == CallableIdentity::from_decl_span(method.name.span, true)
                })
            };
            found.retain(|(_, method, _)| is_chosen(method));
        }
        if found.len() == 1
            && let Some((item, method, mapping)) = found.pop()
        {
            let mut type_params: Vec<String> = mapping.keys().cloned().collect();
            type_params.sort();
            if self.seen.insert(format!("{:p}::{}", Arc::as_ptr(method), owner.canonical_key())) {
                let request = MonomorphRequest::ImplMethod {
                    impl_item: item.clone(),
                    method: method.clone(),
                    type_params,
                    mapping,
                    call_span: span,
                };
                self.request(request);
            }
        }
    }

    fn visit_bare_call(
        &mut self,
        function_expr: &mut ast::Expression,
        name: &str,
        explicit: Vec<Type>,
        arguments: &mut [ast::Expression],
        span: Span,
    ) {
        // A shadowing local binding means typeck did not resolve this to the
        // global function; infer nothing.
        if self.scope.contains_key(name) {
            return;
        }
        // Copy template data out first: the rewrite below needs &mut self.
        let resolved: Option<(
            ast::FunctionItem,
            bool,
            Vec<Type>,
            HashSet<String>,
            Vec<String>,
        )> = (|| {
            let (template, is_imported) = self.template(name, &explicit, arguments, span)?;
            if template.is_variadic {
                return None;
            }
            let params = parameter_types(template);
            let type_params = template_type_params(template);
            let vars: HashSet<String> = type_params.iter().cloned().collect();
            Some((template.clone(), is_imported, params, vars, type_params))
        })();
        let Some((source, is_imported, param_types, vars, type_params)) = resolved else {
            return;
        };
        let callee = function_expr.ty.get().map(|ty| Type::from_ast(&ty));
        let explicit: HashMap<String, Type> = type_params.iter().cloned().zip(explicit).collect();
        let is_bound = |mapping: &HashMap<String, Type>| type_params.iter().all(|param| mapping.contains_key(param));
        let inferred = || {
            let mut mapping = explicit.clone();
            for (param, argument) in param_types.iter().zip(arguments.iter()) {
                if is_bound(&mapping) {
                    break;
                }
                // Concrete parameters were already proved by typeck; only
                // variable-carrying ones need inference.
                if type_mentions_vars(param, &vars)
                    && !unify_call_arg(param, &self.argument_type(argument)?, &vars, &mut mapping)
                {
                    return None;
                }
            }
            is_bound(&mapping).then_some(mapping)
        };
        // The checker recorded the callee's type, with this instance's types.
        let recorded = || {
            let Some(Type::Function { params, return_type }) = &callee else { return None };
            let mut mapping = explicit.clone();
            let declared = source.return_type.as_ref().map(Type::from_ast);
            let result = declared.iter().zip(std::iter::once(return_type.as_ref()));
            let fits = param_types
                .iter()
                .zip(params)
                .chain(result)
                .filter(|(declared, _)| type_mentions_vars(declared, &vars))
                .all(|(declared, found)| unify_call_arg(declared, found, &vars, &mut mapping));
            (fits && is_bound(&mapping) && mapping.values().all(is_concrete)).then_some(mapping)
        };
        // A literal or a conversion can tell a type argument that is unknown here.
        let checked = || {
            let chosen = self.resolved.get(&(span.file, span.start, span.end, span.expansion))?;
            let mapping: HashMap<_, _> = type_params.iter().cloned().zip(chosen.type_arguments.iter().cloned()).collect();
            (is_bound(&mapping) && !chosen.type_arguments.iter().any(|ty| type_mentions_vars(ty, &chosen.type_parameters)))
                .then_some(mapping)
        };
        let Some(mapping) = recorded().or_else(inferred).or_else(checked) else { return };
        if type_params.is_empty() || mapping.values().any(|ty| !is_concrete(ty)) {
            return;
        }
        let args = ordered_args(&type_params, &mapping);
        let mangled = mangle_function_instance(&source, &args, &mapping);
        // Rewrite this call site now: the instance body is already
        // substituted, so no later span-based pass can match it.
        rename_callee(function_expr, mangled.clone());
        let key = format!("fn::{mangled}");
        if self.generated.contains(&key) || !self.seen.insert(key) {
            return;
        }
        let request =
            MonomorphRequest::Function { source: Arc::new(source), type_params, mapping, call_span: span, is_imported };
        self.request(request);
    }
}

impl VisitMut for BareCallDiscoverer<'_> {
    fn function(
        &mut self,
        generics: Option<&ast::Generics>,
        parameters: &mut [ast::Parameter],
        _return_type: Option<&mut ast::Type>,
        body: Option<&mut ast::Block>,
    ) {
        // A method with type parameters of its own is a template still.
        if !type_params(generics).is_empty() {
            return;
        }
        self.scope = parameters
            .iter()
            .map(|param| (param.name.name.clone(), Some(Type::from_ast(&param.param_type))))
            .collect();
        if let Some(body) = body {
            self.block(body);
        }
    }

    fn block(&mut self, block: &mut ast::Block) {
        let saved = self.scope.clone();
        walk_block_mut(self, block);
        self.scope = saved;
    }

    fn local(&mut self, binding: &mut ast::LetStatement) {
        walk_local_mut(self, binding);
        MethodCallRewrite::bind_let(binding, &mut self.scope);
    }

    fn expression(&mut self, expr: &mut ast::Expression) {
        if let ast::ExpressionKind::Call { function, arguments } = expr.kind.as_mut()
            && let Some((name, explicit)) = match function.kind.as_ref() {
                ast::ExpressionKind::Identifier(ident) => Some((ident.name.clone(), Vec::new())),
                ast::ExpressionKind::TypeName(ty) => match ty.kind.as_ref() {
                    ast::TypeKind::Named(named) if named.path.len() == 1 => {
                        let explicit = named.generics.iter().flatten().map(Type::from_ast).collect();
                        Some((named.path[0].name.clone(), explicit))
                    }
                    _ => None,
                },
                _ => None,
            }
        {
            self.visit_bare_call(function, &name, explicit, arguments, expr.span);
        }
        if let ast::ExpressionKind::MethodCall { receiver, method, arguments, .. } = expr.kind.as_ref() {
            self.visit_method_call(receiver, &method.name, arguments, expr.span);
        }
        // The loop variable lives as long as the loop.
        let saved = matches!(expr.kind.as_ref(), ast::ExpressionKind::For { .. })
            .then(|| self.scope.clone());
        walk_expression_mut(self, expr);
        if let Some(saved) = saved {
            self.scope = saved;
        }
    }
}

/// Discover bare-Identifier calls to generic functions inside freshly
/// substituted instance bodies and rewrite them to their mangled instances,
/// returning requests for instances not yet generated. Only unambiguous
/// local inference is attempted; everything else keeps existing behavior.
fn discover_bare_generic_calls(
    new_items: &mut [ast::Item],
    program: &ast::Program,
    resolved: &HashMap<CallSiteKey, ResolvedCallable>,
    imported_fn_templates: &ImportedFunctions,
    imported_templates: &ImportedTemplates,
    methods: &GenericMethods,
    checker: &TypeChecker,
    generated: &HashSet<String>,
    lineage: &mut Lineage,
) -> Result<Vec<MonomorphRequest>, Vec<Diagnostic>> {
    let mut functions: HashMap<&str, Vec<&ast::FunctionItem>> = HashMap::default();
    let mut structs = HashMap::default();
    for item in &program.items {
        match &item.kind {
            ast::ItemKind::Function(func) if func.generics.is_some() => {
                functions.entry(func.name.name.as_str()).or_default().push(func);
            }
            ast::ItemKind::Struct(item) => {
                structs.entry(item.name.name.as_str()).or_insert(item);
            }
            _ => {}
        }
    }
    let mut discoverer = BareCallDiscoverer {
        methods,
        checker,
        functions,
        structs,
        resolved,
        imported: imported_fn_templates,
        imported_templates,
        generated,
        seen: HashSet::default(),
        requests: Vec::new(),
        scope: BareCallScope::default(),
        lineage,
        caller: String::new(),
        errors: Vec::new(),
    };
    for item in new_items {
        discoverer.instance(item);
    }
    if discoverer.errors.is_empty() { Ok(discoverer.requests) } else { Err(discoverer.errors) }
}
