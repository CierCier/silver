use super::const_generics::flow::assignment;
use super::methods::{MethodInstance, MethodTemplates, method_declaration, method_type_params};
use std::rc::Rc;

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::diagnostics::{Diagnostic, messages as msg};
use crate::lexer::Span;
use crate::module_artifact::{
    ExportKind, ModuleArtifact, ModuleField, ast_type_from_canonical_key, synthetic_generics,
    synthetic_identifier,
};
use crate::parser::ast;
use crate::parser::visit::{
    Visit, VisitMut, walk_expression, walk_expression_mut, walk_function, walk_function_mut,
    walk_item, walk_item_mut, walk_type, walk_type_mut,
};
use crate::semantic::typeck::{CallableIdentity, TypeChecker};
use crate::template_facts::ChosenCalls;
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

/// Marks an instance whose body is in an imported module's object.
pub(crate) const MODULE_IMPORT_ATTR: &str = "agm_import";

fn marker_attr(name: &str) -> ast::Attribute {
    ast::Attribute {
        name: synthetic_identifier(name.to_string()),
        args: Vec::new(),
        span: Span::default(),
    }
}

fn has_marker(attributes: &[ast::Attribute], name: &str) -> bool {
    attributes.iter().any(|attr| attr.span.file == 0 && attr.name.name == name)
}

pub(crate) fn monomorph_instance_attr() -> ast::Attribute {
    marker_attr(MONOMORPH_INSTANCE_ATTR)
}

/// Marks the instance of a method, and says of which one.
pub(crate) fn method_instance_attr(declaration: String) -> ast::Attribute {
    let args = vec![ast::AttributeArg::Literal(ast::Literal::String(declaration))];
    ast::Attribute { args, ..monomorph_instance_attr() }
}

/// The `methods::method_declaration` that a method is an instance of.
pub(crate) fn instance_declaration(attributes: &[ast::Attribute]) -> Option<&str> {
    // The instance of a const template can have type parameters left, and gets a
    // second marker for them.
    let markers = attributes.iter().filter(|attr| attr.name.name == MONOMORPH_INSTANCE_ATTR);
    markers.filter_map(|marker| marker.args.first()).find_map(|argument| match argument {
        ast::AttributeArg::Literal(ast::Literal::String(declaration)) => Some(declaration.as_str()),
        _ => None,
    })
}

pub(crate) fn is_monomorph_instance(attributes: &[ast::Attribute]) -> bool {
    has_marker(attributes, MONOMORPH_INSTANCE_ATTR)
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

    pub(crate) fn type_message(&self) -> String {
        msg::generic_type_grows(&self.first, self.limit)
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
pub(crate) struct Lineage {
    instances: HashMap<String, Instance>,
    /// The first call of each instance, and the instance whose body holds it.
    calls: HashMap<String, (Option<String>, Span)>,
}

impl Lineage {
    /// Adds the instance that `caller` requests, unless its chain has reached a
    /// limit. Returns the key of the instance, or the error message.
    pub(crate) fn add(
        &mut self,
        caller: Option<&str>,
        request: &MonomorphRequest,
    ) -> Result<String, String> {
        match request {
            MonomorphRequest::Function { source, type_params, mapping, .. } => {
                let generics = ordered_args(type_params, mapping);
                let key = mangle_function_instance(source, &generics, mapping);
                let name =
                    Type::Named { path: vec![source.name.name.clone()], generics }.to_string();
                let template = declaration_key(source.name.span);
                self.insert(caller, &key, template, name, mapping.values())
                    .map_err(|growth| growth.message())?;
                self.called(caller, &key, request.call_span());
                Ok(key)
            }
            MonomorphRequest::ImplMethod { impl_item, method, mapping, call_span } => self
                .add_method(
                    caller,
                    &MethodInstance::new(impl_item, method, mapping.clone()),
                    *call_span,
                ),
        }
    }

    /// Records the call at `span` in the body of `caller`, unless `instance` has
    /// one. A caller without a call of its own is not followed, so the calls have
    /// no cycle.
    fn called(&mut self, caller: Option<&str>, instance: &str, span: Span) {
        if !self.calls.contains_key(instance) {
            let caller =
                caller.filter(|caller| self.calls.contains_key(*caller)).map(str::to_string);
            self.calls.insert(instance.to_string(), (caller, span));
        }
    }

    /// The call outside of any instance that led to `instance`.
    fn origin(&self, instance: &str) -> Option<Span> {
        let (caller, span) = self.calls.get(instance)?;
        let (mut caller, mut span) = (caller, *span);
        while let Some((next, call)) = caller.as_ref().and_then(|caller| self.calls.get(caller)) {
            (caller, span) = (next, *call);
        }
        Some(span)
    }

    fn add_method(
        &mut self,
        caller: Option<&str>,
        instance: &MethodInstance,
        call: Span,
    ) -> Result<String, String> {
        let owner = instance.owner();
        let declared = &instance.method.name;
        let key = method_instance(&owner, &instance.name(), declared.span);
        let generics =
            ordered_args(&type_param_names(instance.method.generics.as_ref()), &instance.mapping);
        let method = Type::Named { path: vec![declared.name.clone()], generics };
        let template = declaration_key(declared.span);
        self.insert(caller, &key, template, format!("{owner}.{method}"), instance.mapping.values())
            .map_err(|growth| growth.message())?;
        self.called(caller, &key, call);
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
        if self.instances.contains_key(key) {
            return Ok(());
        }
        // A caller that is not recorded starts a chain. Callers always come
        // before what they ask for, so the chains have no cycle.
        let caller =
            caller.filter(|caller| self.instances.contains_key(*caller)).map(str::to_string);
        let size = arguments.map(type_size).sum();
        let mut smaller = Vec::new();
        let mut origin = None;
        let mut next = caller.as_ref();
        while let Some((key, ancestor)) = next.and_then(|key| self.instances.get_key_value(key)) {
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
            smaller
                .last()
                .filter(|origin| origin.grown >= MAX_GROWN_INSTANCES)
                .map(|_| GrowthLimit::Instances)
        };
        if let Some(limit) = limit {
            let chain = smaller.iter().rev().map(|instance| instance.name.clone()).chain([name]);
            return Err(Growth { first: chain.take(3).collect(), limit });
        }
        if let Some(origin) = origin.and_then(|key| self.instances.get_mut(&key)) {
            origin.grown += 1;
        }
        self.instances.insert(key.to_string(), Instance { template, name, size, caller, grown: 0 });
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

/// The number of types that `ty` is built from, itself included.
pub(crate) fn type_size(ty: &Type) -> usize {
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
        Type::Primitive(_) | Type::Unit | Type::Never | Type::Null | Type::Unknown => 0,
    }
}

#[derive(Debug, Clone)]
pub enum MonomorphRequest {
    Function {
        /// Shared with the typeck signature: one request per call site, so a
        /// copy here would clone the whole body per call.
        source: Rc<ast::FunctionItem>,
        type_params: Vec<String>,
        mapping: HashMap<String, Type>,
        call_span: Span,
        /// True when the source came from an imported module (no body in
        /// this compilation unit): the generated instance is emitted as an
        /// external declaration only.
        is_imported: bool,
    },
    /// An instance that checking has to look into. The program's calls say which
    /// methods it needs.
    ImplMethod {
        impl_item: Rc<ast::ImplItem>,
        method: Rc<ast::ImplFunction>,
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

/// The requested functions get the bodies that checking has rewritten. Methods
/// are looked up in the program.
pub fn refresh_monomorph_bodies(monomorphs: &mut [MonomorphRequest], program: &ast::Program) {
    let mut functions = HashMap::default();
    for request in monomorphs {
        let MonomorphRequest::Function { source, .. } = request else { continue };
        update_shared(&mut functions, Rc::as_ptr(source), source, |source| {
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
}

/// Replaces `value` with `update` applied to a copy, computing the copy
/// once per `key`. Requests from different call sites share one template;
/// updating each request's copy would clone the template per call site.
/// The cache keeps the original alive, so its address stays a valid key.
fn update_shared<K: Eq + std::hash::Hash, T: Clone>(
    cache: &mut HashMap<K, (Rc<T>, Rc<T>)>,
    key: K,
    value: &mut Rc<T>,
    update: impl FnOnce(&mut T),
) {
    let (_, updated) = cache.entry(key).or_insert_with(|| {
        let mut copy = T::clone(value);
        update(&mut copy);
        (Rc::clone(value), Rc::new(copy))
    });
    *value = Rc::clone(updated);
}

/// The generic declarations of the imported modules, and the signature of the
/// function that each call in them means.
#[derive(Default)]
pub struct ImportedTemplates {
    pub items: Vec<ast::Item>,
    pub calls: ChosenCalls,
    /// Index in `imported_modules` of the module each template file came from.
    pub file_modules: HashMap<u32, usize>,
}

impl ImportedTemplates {
    pub fn chosen(&self, call: Span) -> Option<&(Vec<Type>, Type)> {
        self.calls.get(&(call.file, call.start, call.end, call.expansion))
    }

    pub fn module_of(&self, file: u32) -> Option<usize> {
        self.file_modules.get(&file).copied()
    }
}

/// Signatures spell aliases out, so the declarations do as well.
pub fn imported_templates(imported_modules: &[ModuleArtifact]) -> ImportedTemplates {
    let mut imported = ImportedTemplates::default();
    for (index, module) in imported_modules.iter().enumerate() {
        let mut templates = ast::Program {
            attributes: Vec::new(),
            items: module.template_items().to_vec(),
            comments: Vec::new(),
            span: Span::default(),
        };
        imported
            .calls
            .extend(module.chosen_calls().iter().map(|(site, chosen)| (*site, chosen.clone())));
        TypeChecker::resolve_type_aliases_in_program_with_imports(
            &mut templates,
            std::slice::from_ref(module),
        );
        TypeChecker::resolve_type_aliases_in_program_with_imports(&mut templates, imported_modules);
        spell_out_defaults(&mut templates, imported_modules);
        for item in &templates.items {
            if item.span.file != 0 {
                imported.file_modules.insert(item.span.file, index);
            }
            match &item.kind {
                ast::ItemKind::Function(func) if func.name.span.file != 0 => {
                    imported.file_modules.insert(func.name.span.file, index);
                }
                ast::ItemKind::Impl(impl_item) => {
                    if impl_item.self_type.span.file != 0 {
                        imported.file_modules.insert(impl_item.self_type.span.file, index);
                    }
                    for member in &impl_item.items {
                        if let ast::ImplItemKind::Function(func) = member
                            && func.name.span.file != 0
                        {
                            imported.file_modules.insert(func.name.span.file, index);
                        }
                    }
                }
                _ => {}
            }
        }
        imported.items.append(&mut templates.items);
    }
    imported
}

pub fn append_monomorphs(
    program: &mut ast::Program,
    requests: &[MonomorphRequest],
    imported_modules: &[ModuleArtifact],
    imported_templates: &ImportedTemplates,
    checker: &mut TypeChecker,
) -> Result<Vec<ast::Item>, Vec<Diagnostic>> {
    let imported_generic_items = &imported_templates.items[..];
    let methods = MethodTemplates::new(program.items.iter().chain(imported_generic_items));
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
        if let ast::ItemKind::Function(func) = &item.kind
            && func.generics.is_some()
        {
            generic_fns.insert(func.name.name.clone());
            let overloads = imported_fn_templates.entry(func.name.name.clone()).or_default();
            if overloads.iter().all(|(known, _)| signature(known) != signature(func)) {
                overloads.push((func.clone(), no_sanitize_attrs(&item.attributes)));
            }
        }
    }

    let imported = Imported { functions: &imported_fn_templates, templates: imported_templates };

    let original_len = program.items.len();
    let track_packed = checker.has_packed_template();
    let mut imported_packed_roots = Vec::new();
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
    let mut impl_items = instantiate_impls(
        &generic_impls,
        &instantiations,
        &mut generated,
        false,
        checker,
        imported_templates,
        track_packed.then_some(&mut imported_packed_roots),
    );
    let mut lineage = Lineage::default();
    let mut called = MethodCalls::new(&methods, checker, &mut lineage);
    program.items.iter_mut().for_each(|item| called.item(item));
    let (_, mut current_methods) = called.finish()?;
    let (mut found_requests, mut found_methods) = discover_generic_calls(
        &mut impl_items,
        program,
        imported,
        &methods,
        checker,
        &generated,
        &mut lineage,
    )?;
    current_methods.append(&mut found_methods);
    // Collect all newly generated items for remaining-call scanning
    all_new_items.reserve(impl_items.len());
    for item in &impl_items {
        all_new_items.push(item.clone());
        program.items.push(item.clone());
    }

    // Process function and method requests to fixpoint. The methods come from
    // the calls in the program, which say which one they mean.
    let is_function =
        |request: &&MonomorphRequest| matches!(request, MonomorphRequest::Function { .. });
    let mut current_requests: Vec<MonomorphRequest> =
        requests.iter().filter(is_function).cloned().collect();
    for request in &current_requests {
        if let MonomorphRequest::Function { source, type_params, mapping, call_span, .. } = request
        {
            let instance =
                mangle_function_instance(source, &ordered_args(type_params, mapping), mapping);
            lineage.called(None, &instance, *call_span);
        }
    }
    current_requests.append(&mut found_requests);
    let mut generation = 0usize;
    loop {
        let whole = instantiate_impls(
            &whole_impls,
            &instantiations,
            &mut generated,
            true,
            checker,
            imported_templates,
            track_packed.then_some(&mut imported_packed_roots),
        );
        if current_requests.is_empty() && current_methods.is_empty() && whole.is_empty() {
            break;
        }
        generation += 1;
        if generation > MAX_FIXPOINT_GENERATIONS {
            let method_span = current_methods.first().map(|request| request.call_span);
            let span = current_requests.first().map(MonomorphRequest::call_span).or(method_span);
            return Err(did_not_converge(span.unwrap_or_default()));
        }
        let mut new_items = instantiate_requests(
            program,
            &current_requests,
            &mut generated,
            imported,
            checker,
            &lineage,
            track_packed.then_some(&mut imported_packed_roots),
        );
        new_items.extend(instantiate_methods(
            current_methods,
            &methods,
            &mut generated,
            checker,
            imported_templates,
            &lineage,
            track_packed.then_some(&mut imported_packed_roots),
        ));
        new_items.extend(whole);
        // Each new body calls the instances for its own types.
        let (mut called_requests, called_methods) = discover_generic_calls(
            &mut new_items,
            program,
            imported,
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
        current_requests.append(&mut called_requests);
        current_methods = called_methods;
        if !whole_impls.is_empty() {
            collect_struct_instantiations(program, &generic_types, &mut instantiations)?;
        }
    }
    check_instance_calls(program, &generic_fns, &methods, checker)?;
    check_packed_instances(
        program,
        original_len,
        imported_templates,
        &imported_packed_roots,
        checker,
    )?;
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

/// The defaults of the generic types that `items` declare.
fn generic_defaults<'a>(
    items: impl IntoIterator<Item = &'a ast::Item>,
) -> Vec<(String, Vec<Option<ast::Type>>)> {
    items
        .into_iter()
        .filter_map(|item| match &item.kind {
            ast::ItemKind::Struct(item) => Some((&item.name.name, item.generics.as_ref()?)),
            ast::ItemKind::Enum(item) => Some((&item.name.name, item.generics.as_ref()?)),
            _ => None,
        })
        .map(|(name, generics)| (name.clone(), type_param_defaults(Some(generics))))
        .collect()
}

/// Spells out the type arguments that a written type leaves to their defaults.
/// It runs before checking, so `Box<T>` and `Box<T, i32>` are one type there
/// and in every instance.
pub fn spell_out_defaults(program: &mut ast::Program, imported_modules: &[ModuleArtifact]) {
    let mut defaults = generic_defaults(&program.items);
    for module in imported_modules {
        for default in generic_defaults(module.template_items().iter()) {
            if !defaults.iter().any(|(name, _)| *name == default.0) {
                defaults.push(default);
            }
        }
    }
    let mut fill = FillDefaults { defaults: &defaults, scopes: Vec::new() };
    program.items.iter_mut().for_each(|item| fill.item(item));
}

/// Fills defaulted type arguments wherever a local generic type is written.
struct FillDefaults<'a> {
    defaults: &'a [(String, Vec<Option<ast::Type>>)],
    /// Type parameters in scope, which hide a generic type of the same name.
    scopes: Vec<HashSet<String>>,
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
        let mut filled = ty.clone();
        if ast::apply_generic_defaults(&mut filled, self.defaults, &|name| {
            in_scope(&self.scopes, name)
        })
        .is_ok()
        {
            *ty = filled;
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
    /// Where the instance is first written.
    span: Span,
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
        let mut item =
            ast::Item { kind, span, visibility: ast::Visibility::Private, attributes: Vec::new() };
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
    program.items.iter().filter_map(|item| GenericTypeItem::declared(&item.kind)).collect()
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
    for export in modules.iter().flat_map(ModuleArtifact::link_exports) {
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
                        // The module exports the `Display` impl itself.
                        display: None,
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
    let mut collector = Instantiations::new(generic_structs, instantiations);
    program.items.iter().for_each(|item| collector.item(item));
    collect_nested_instantiations(&mut collector)
}

/// Records the instances that the fields of the recorded ones need.
fn collect_nested_instantiations(collector: &mut Instantiations) -> Result<(), Vec<Diagnostic>> {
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

/// Reports each instance of a packed struct — local, public imported, or
/// private inside an imported module — whose type arguments put a struct with
/// `#[align]` in it. Runs once every generic body has its instances.
fn check_packed_instances(
    program: &ast::Program,
    original_len: usize,
    imported_templates: &ImportedTemplates,
    imported_roots: &[(Type, Span)],
    checker: &TypeChecker,
) -> Result<(), Vec<Diagnostic>> {
    if !checker.has_packed_template() {
        return Ok(());
    }
    let mut roots = imported_roots.to_vec();
    let mut collector = ConcreteTypes { scopes: Vec::new(), out: &mut roots };
    for (index, item) in program.items.iter().enumerate() {
        // Generated struct/enum instances drop module qualification on private
        // field types; `check_packed_types` expands struct/enum fields directly
        // with each module's private types kept separate.
        if index >= original_len
            && matches!(item.kind, ast::ItemKind::Struct(_) | ast::ItemKind::Enum(_))
        {
            continue;
        }
        // Imported generic function/impl instances were collected before
        // substitution into `imported_roots`, preserving module scope.
        if imported_templates.module_of(item.span.file).is_some() {
            continue;
        }
        match &item.kind {
            // Codegen instantiates the types of these itself.
            ast::ItemKind::GlobalVariable(_) => walk_item(&mut collector, item),
            ast::ItemKind::ExternFunction(function) => collector.signature(&function.signature),
            ast::ItemKind::ExternBlock(block) => {
                block
                    .functions
                    .iter()
                    .for_each(|function| collector.signature(&function.signature));
                block.variables.iter().for_each(|variable| collector.ty(&variable.var_type));
            }
            ast::ItemKind::ExternVariable(variable) => collector.ty(&variable.var_type),
            _ => collector.item(item),
        }
    }
    checker.check_packed_types(&roots)
}

/// Collects maximal concrete types from consumer items and locally instantiated
/// generic bodies.
struct ConcreteTypes<'a> {
    scopes: Vec<HashSet<String>>,
    out: &'a mut Vec<(Type, Span)>,
}

impl ConcreteTypes<'_> {
    fn signature(&mut self, signature: &ast::FunctionSignature) {
        signature.parameters.iter().for_each(|parameter| self.ty(&parameter.param_type));
        signature.return_type.iter().for_each(|ty| self.ty(ty));
    }
}

impl<'ast> Visit<'ast> for ConcreteTypes<'_> {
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
            && !is_impl_instance(item)
        {
            collect_implicit_type_params(&item.self_type, &mut scope);
        }
        self.scopes.push(scope);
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
        let resolved = Type::from_ast(ty);
        if is_concrete_type(&resolved, &self.scopes) {
            self.out.push((resolved, ty.span));
        } else {
            walk_type(self, ty);
        }
    }

    fn expression(&mut self, expr: &'ast ast::Expression) {
        if let ast::ExpressionKind::ForIn { iterable, body, .. } = expr.kind.as_ref() {
            self.expression(iterable);
            self.block(body);
        } else {
            walk_expression(self, expr);
        }
    }
}

/// Collects concrete types from an imported template before substituting
/// `mapping`, qualifying private types of `module` while leaving type
/// parameters (which receive caller-scoped arguments) untouched.
struct TemplateTypes<'a> {
    checker: &'a TypeChecker,
    module: usize,
    mapping: &'a HashMap<String, Type>,
    params: Vec<String>,
    scopes: Vec<HashSet<String>>,
    span: Span,
    out: &'a mut Vec<(Type, Span)>,
}

impl<'ast> Visit<'ast> for TemplateTypes<'_> {
    fn ty(&mut self, ty: &'ast ast::Type) {
        let resolved = Type::from_ast(ty);
        if is_concrete_type(&resolved, &self.scopes) {
            let qualified = self.checker.with_private_types(self.module, &self.params, &resolved);
            self.out.push((qualified.substitute(self.mapping), self.span));
        } else {
            walk_type(self, ty);
        }
    }

    fn expression(&mut self, expr: &'ast ast::Expression) {
        if let ast::ExpressionKind::ForIn { iterable, body, .. } = expr.kind.as_ref() {
            self.expression(iterable);
            self.block(body);
        } else {
            walk_expression(self, expr);
        }
    }
}

/// Records an instance for every concrete use of a generic struct or enum.
struct Instantiations<'a> {
    generic_structs: &'a HashMap<String, GenericTypeItem>,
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

impl<'a> Instantiations<'a> {
    fn new(
        generic_structs: &'a HashMap<String, GenericTypeItem>,
        instantiations: &'a mut HashMap<String, TypeInstance>,
    ) -> Self {
        Self {
            generic_structs,
            instantiations,
            scopes: Vec::new(),
            lineage: Lineage::default(),
            holder: None,
            growth: None,
        }
    }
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
            && !is_impl_instance(item)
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
        if let Some((base, args)) = concrete_named_type(ty, &self.scopes)
            && let Some(item) = self.generic_structs.get(&base)
        {
            let mapping = build_mapping_from_generics(item.generics(), &args);
            let mangled = mangle_name(&base, &args);
            let key = format!("type::{base}::{mangled}");
            if !self.instantiations.contains_key(&key) {
                let name =
                    Type::Named { path: vec![base.clone()], generics: args.clone() }.to_string();
                let template = format!("type {base}");
                if let Err(growth) =
                    self.lineage.insert(self.holder.as_deref(), &key, template, name, args.iter())
                {
                    self.growth.get_or_insert(growth);
                    return;
                }
                let item = item.instantiate(&mangled, &mapping);
                self.instantiations.insert(
                    key,
                    TypeInstance { base, mangled, args, mapping, item, span: ty.span },
                );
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
    imported_templates: &ImportedTemplates,
    mut packed_roots: Option<&mut Vec<(Type, Span)>>,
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
            let Some(mapping) = impl_mapping(impl_item, inst)
                .filter(|mapping| checker.impl_applies(impl_item, mapping))
            else {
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
                    Type::Named { path: vec![inst.mangled.clone()], generics: Vec::new() },
                );
                body_mapping
            } else {
                mapping.clone()
            };
            let mut new_impl = impl_item.clone();
            new_impl.generics = None;
            new_impl.implicit_type_params = Vec::new();
            new_impl.self_type = substitute_ast_type(&impl_item.self_type, &mapping);
            new_impl.items.retain(|member| {
                !matches!(member, ast::ImplItemKind::Function(method) if !checker.default_applies(method, &mapping))
            });
            for item in &mut new_impl.items {
                if let ast::ImplItemKind::Function(func) = item {
                    let mut method_mapping = mapping.clone();
                    let mut method_body_mapping = body_mapping.clone();
                    let mut unbound = HashSet::default();
                    if let Some(generics) = &func.generics {
                        for param in &generics.params {
                            if let ast::GenericParam::Type(param) = param {
                                method_mapping.remove(&param.name.name);
                                method_body_mapping.remove(&param.name.name);
                                unbound.insert(param.name.name.clone());
                            }
                        }
                    }
                    if let Some(out) = packed_roots.as_deref_mut()
                        && let Some(module) = imported_templates
                            .module_of(func.name.span.file)
                            .or_else(|| imported_templates.module_of(impl_item.self_type.span.file))
                    {
                        let mut params: Vec<String> = method_mapping.keys().cloned().collect();
                        params.extend(unbound.iter().cloned());
                        let mut collector = TemplateTypes {
                            checker,
                            module,
                            mapping: &method_mapping,
                            params,
                            scopes: if unbound.is_empty() { Vec::new() } else { vec![unbound] },
                            span: inst.span,
                            out,
                        };
                        walk_function(
                            &mut collector,
                            &func.parameters,
                            func.return_type.as_ref(),
                            Some(&func.body),
                        );
                    }
                    // A call finds a method without type parameters by its name, as in
                    // `impl Box<Item>`.
                    let has_params = !method_type_params(impl_item, func).is_empty();
                    func.attributes.push(if has_params {
                        method_instance_attr(method_declaration(impl_item, func))
                    } else {
                        monomorph_instance_attr()
                    });
                    for param in &mut func.parameters {
                        param.param_type = substitute_ast_type(&param.param_type, &method_mapping);
                    }
                    if let Some(return_type) = &mut func.return_type {
                        *return_type = substitute_ast_type(return_type, &method_mapping);
                    }
                    Substitute { names: &method_body_mapping, params: &method_mapping }
                        .block(&mut func.body);
                }
                if let ast::ImplItemKind::Cast(cast) = item {
                    if let Some(out) = packed_roots.as_deref_mut()
                        && let Some(module) =
                            imported_templates.module_of(impl_item.self_type.span.file)
                    {
                        let params = mapping.keys().cloned().collect();
                        let mut collector = TemplateTypes {
                            checker,
                            module,
                            mapping: &mapping,
                            params,
                            scopes: Vec::new(),
                            span: inst.span,
                            out,
                        };
                        collector.ty(&cast.target_type);
                        walk_function(&mut collector, &cast.parameters, None, Some(&cast.body));
                    }
                    cast.target_type = substitute_ast_type(&cast.target_type, &mapping);
                    for param in &mut cast.parameters {
                        param.param_type = substitute_ast_type(&param.param_type, &mapping);
                    }
                    Substitute { names: &body_mapping, params: &mapping }.block(&mut cast.body);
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
        MonomorphRequest::Function { source, type_params, mapping, .. } => {
            mangle_function_instance(source, &ordered_args(type_params, mapping), mapping)
        }
        MonomorphRequest::ImplMethod { impl_item, method, mapping, .. } => {
            MethodInstance::new(impl_item, method, mapping.clone()).symbol()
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
    attributes.iter().filter(|attr| attr.name.name == "no_sanitize").cloned().collect()
}

fn instantiate_requests(
    program: &mut ast::Program,
    requests: &[MonomorphRequest],
    generated: &mut HashSet<String>,
    imported: Imported,
    checker: &TypeChecker,
    lineage: &Lineage,
    mut packed_roots: Option<&mut Vec<(Type, Span)>>,
) -> Vec<ast::Item> {
    let mut ordered_requests: Vec<_> = requests.iter().collect();
    ordered_requests.sort_by_key(|request| monomorph_request_order_key(request));
    let mut items = Vec::new();
    let mut function_rewrites = FunctionCallRewrites::default();
    for request in ordered_requests {
        match request {
            MonomorphRequest::Function { source, type_params, mapping, call_span, is_imported } => {
                // Prefer a real template body over the import stub: the
                // defining unit cannot pre-instantiate downstream concrete
                // types, so the consuming unit emits the instance itself.
                let template;
                let mut imported_no_sanitize = None;
                let (source, is_imported) = if *is_imported {
                    let overloads =
                        imported.functions.get(&source.name.name).map_or(&[][..], Vec::as_slice);
                    let found = match overloads {
                        [only] => Some(only),
                        _ => overloads
                            .iter()
                            .find(|(known, _)| signature(known) == signature(source)),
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
                let args = ordered_args(type_params, mapping);

                let mangled = mangle_function_instance(source, &args, mapping);
                let key = format!("fn::{mangled}");

                // Always rewrite call sites, even if the function was already
                // monomorphized from a different call site. The dedup below
                // prevents generating duplicate function definitions.
                function_rewrites.entry(source.name.name.clone()).or_default().push(
                    FunctionCallRewrite {
                        args: args.iter().map(|arg| Type::from_ast(&arg.to_ast())).collect(),
                        mangled: mangled.clone(),
                        param_count: source.parameters.len(),
                        callee: callee_key(
                            &source.parameters,
                            source.return_type.as_ref(),
                            mapping,
                        ),
                    },
                );

                if !generated.insert(key) {
                    continue;
                }
                if let Some(out) = packed_roots.as_deref_mut()
                    && let Some(module) = imported.templates.module_of(source.name.span.file)
                {
                    let params: Vec<String> = mapping.keys().cloned().collect();
                    let span = lineage.origin(&mangled).unwrap_or(*call_span);
                    let mut collector = TemplateTypes {
                        checker,
                        module,
                        mapping,
                        params,
                        scopes: Vec::new(),
                        span,
                        out,
                    };
                    walk_function(
                        &mut collector,
                        &source.parameters,
                        source.return_type.as_ref(),
                        Some(&source.body),
                    );
                }
                let mut func = source.clone();
                func.generics = None;
                func.name = ast::Identifier { name: mangled, span: func.name.span };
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
                    vec![marker_attr(MODULE_IMPORT_ATTR)]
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
            // `instantiate_methods` makes these, from the calls.
            MonomorphRequest::ImplMethod { .. } => {}
        }
    }
    // One walk applies every function rewrite.
    rewrite_function_calls(program, &function_rewrites);
    items
}

/// A call's method for concrete type arguments.
struct MethodRequest {
    method: ast::DeclaredMethod,
    symbol: String,
    call_span: Span,
}

/// The requested methods, each in an impl of its own, so another instance for
/// the same type cannot shadow it.
fn instantiate_methods(
    mut requests: Vec<MethodRequest>,
    methods: &MethodTemplates,
    generated: &mut HashSet<String>,
    checker: &TypeChecker,
    imported_templates: &ImportedTemplates,
    lineage: &Lineage,
    mut packed_roots: Option<&mut Vec<(Type, Span)>>,
) -> Vec<ast::Item> {
    requests.sort_by(|a, b| {
        let key = |request: &MethodRequest| {
            let span = request.call_span;
            (span.file, span.start, span.end, span.expansion)
        };
        key(a).cmp(&key(b)).then_with(|| a.symbol.cmp(&b.symbol))
    });
    let mut items = Vec::new();
    for request in requests {
        if !generated.insert(request.symbol.clone()) {
            continue;
        }
        let Some(instance) = methods.instance(&request.method) else { continue };
        let name = instance.name();
        let MethodInstance { impl_item, method, mapping } = instance;
        if let Some(out) = packed_roots.as_deref_mut()
            && let Some(module) = imported_templates
                .module_of(method.name.span.file)
                .or_else(|| imported_templates.module_of(impl_item.self_type.span.file))
        {
            let params: Vec<String> = mapping.keys().cloned().collect();
            let span = lineage.origin(&request.symbol).unwrap_or(request.call_span);
            let mut collector = TemplateTypes {
                checker,
                module,
                mapping: &mapping,
                params,
                scopes: Vec::new(),
                span,
                out,
            };
            walk_function(
                &mut collector,
                &method.parameters,
                method.return_type.as_ref(),
                Some(&method.body),
            );
        }
        let mut method = method.clone();
        method.generics = None;
        method.name.name = name;
        method.attributes.push(method_instance_attr(request.method.declaration));
        for param in &mut method.parameters {
            param.param_type = substitute_ast_type(&param.param_type, &mapping);
        }
        if let Some(return_type) = &mut method.return_type {
            *return_type = substitute_ast_type(return_type, &mapping);
        }
        substitute_block_types(&mut method.body, &mapping);
        let mut new_impl = impl_item.clone();
        new_impl.generics = None;
        new_impl.implicit_type_params = Vec::new();
        new_impl.self_type = substitute_ast_type(&impl_item.self_type, &mapping);
        new_impl.items = vec![ast::ImplItemKind::Function(Box::new(method))];
        items.push(ast::Item {
            kind: ast::ItemKind::Impl(new_impl),
            span: impl_item.self_type.span,
            visibility: ast::Visibility::Private,
            attributes: Vec::new(),
        });
    }
    items
}

pub(crate) fn substitute_block_types(block: &mut ast::Block, mapping: &HashMap<String, Type>) {
    Substitute { names: mapping, params: mapping }.block(block)
}

/// Replaces type parameters in every written type of an instance's body, and in
/// every type the checker recorded: the generic body was checked once with its
/// parameters opaque, so an instance's expression types are those, substituted
/// (#179).
struct Substitute<'a> {
    /// The type parameters, and the enum that an impl's bodies name bare.
    names: &'a HashMap<String, Type>,
    params: &'a HashMap<String, Type>,
}

impl VisitMut for Substitute<'_> {
    fn expression(&mut self, expr: &mut ast::Expression) {
        if let Some(ty) = expr.ty.get() {
            expr.ty.set(substitute_ast_type(&ty, self.names));
        }
        expr.methods.update_types(|ty| *ty = ty.substitute(self.params));
        match expr.kind.as_mut() {
            // A parameter named as a value becomes the type, which is not
            // substituted a second time.
            ast::ExpressionKind::Identifier(ident) => {
                if let Some(rewrite) = self.names.get(&ident.name) {
                    let ty = type_to_ast(rewrite, ident.span);
                    *expr.kind = ast::ExpressionKind::TypeName(ty);
                }
                return;
            }
            ast::ExpressionKind::StructLiteral { path, .. } => {
                if let Some(last) = path.last_mut()
                    && let Some(Type::Named { path, .. }) = self.names.get(&last.name)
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
            *ty = type_to_ast(&Type::from_ast(ty).substitute(self.names), ty.span);
        }
    }
}

pub(crate) fn substitute_ast_type(ty: &ast::Type, mapping: &HashMap<String, Type>) -> ast::Type {
    let mut out = ty.clone();
    Substitute { names: mapping, params: mapping }.ty(&mut out);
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

/// What the imported modules declare for instances made here.
#[derive(Clone, Copy)]
struct Imported<'a> {
    functions: &'a ImportedFunctions,
    templates: &'a ImportedTemplates,
}

/// The declared parameter and return types, which tell overloads apart.
pub(crate) fn signature(func: &ast::FunctionItem) -> (Vec<Type>, Type) {
    (parameter_types(func), func.return_type.as_ref().map_or(Type::Unit, Type::from_ast))
}

fn parameter_types(func: &ast::FunctionItem) -> Vec<Type> {
    func.parameters.iter().map(|param| Type::from_ast(&param.param_type)).collect()
}

/// One generic function instance, which the calls it fits are renamed to.
struct FunctionCallRewrite {
    args: Vec<Type>,
    mangled: String,
    param_count: usize,
    /// The instance's function type, which tells overloads apart that take the
    /// same type arguments.
    callee: String,
}

/// The type of a function, as the checker records it for a callee.
fn callee_key(
    parameters: &[ast::Parameter],
    return_type: Option<&ast::Type>,
    mapping: &HashMap<String, Type>,
) -> String {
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
        if let ast::ExpressionKind::Call { function, arguments } = expr.kind.as_mut()
            && let Some((name, args)) = written_type_arguments(function)
            && let Some(rules) = self.0.get(name)
        {
            let callee = function.ty.get().map(|ty| recorded_key(&ty));
            let mut fitting = rules.iter().filter(|rule| {
                rule.args == args
                    && callee.as_ref().map_or(rule.param_count == arguments.len(), |callee| {
                        *callee == rule.callee
                    })
            });
            if let Some(first) = fitting.next()
                && fitting.all(|rule| rule.mangled == first.mangled)
            {
                rename_callee(function, first.mangled.clone());
            }
        }
        walk_expression_mut(self, expr);
    }
}

/// The name and the type arguments of the callee in `name<A, B>(..)`.
fn written_type_arguments(function: &ast::Expression) -> Option<(&str, Vec<Type>)> {
    let ast::ExpressionKind::TypeName(ty) = function.kind.as_ref() else { return None };
    let ast::TypeKind::Named(named) = ty.kind.as_ref() else { return None };
    let [name] = named.path.as_slice() else { return None };
    Some((&name.name, named.generics.iter().flatten().map(Type::from_ast).collect()))
}

/// Compares each call of an instance with the callee type the checker recorded
/// for that call, which would run another instance's code if they differ. A
/// call of a generic function or method that got no instance is an error too.
pub(crate) fn check_instance_calls(
    program: &ast::Program,
    generic_fns: &HashSet<String>,
    methods: &MethodTemplates,
    checker: &TypeChecker,
) -> Result<(), Vec<Diagnostic>> {
    struct InstanceCalls<'a> {
        functions: HashMap<&'a str, String>,
        /// The types of the methods in the program, by symbol, which also tells
        /// the instances of two declarations apart.
        methods: HashMap<String, String>,
        /// The casts from one type to another.
        casts: HashMap<(String, String), Vec<&'a ast::ImplCast>>,
        checker: &'a TypeChecker,
        templates: &'a MethodTemplates,
        generic: HashSet<&'a str>,
        errors: Vec<Diagnostic>,
    }
    impl InstanceCalls<'_> {
        fn cast(&mut self, operand: &ast::Expression, target: &ast::Type, span: Span) {
            let Some(from) = operand.ty.get() else { return };
            let from_ty = Type::from_ast(&from);
            let to_ty = Type::from_ast(target);
            let key = (from_ty.strip_refs().canonical_key(), to_ty.canonical_key());
            if let Some(casts) = self.casts.get(&key).filter(|casts| casts.len() > 1) {
                let candidates: Vec<String> =
                    casts.iter().map(|cast| self.templates.cast_text(cast)).collect();
                self.errors.push(Diagnostic::error(
                    span,
                    msg::ambiguous_cast(&key.0, &key.1, &candidates),
                ));
                return;
            }
            if !self.casts.contains_key(&key)
                && self.checker.is_unchecked_domain_cast(&from_ty, &to_ty)
            {
                let from_is_int_or_enum = self
                    .checker
                    .enum_backing_type(&from_ty)
                    .is_some_and(|p| TypeChecker::integer_layout(&p).is_some());
                let message = if from_is_int_or_enum {
                    msg::unchecked_domain_cast(&from_ty, &to_ty)
                } else {
                    msg::invalid_cast(&from_ty, &to_ty)
                };
                self.errors.push(Diagnostic::error(span, message));
            }
        }

        fn compare(&mut self, checked: String, instance: &str, span: Span) {
            if checked != instance {
                self.errors
                    .push(Diagnostic::error(span, msg::wrong_generic_instance(&checked, instance)));
            }
        }

        fn method(&mut self, expr: &ast::Expression, callee: &ast::MethodCallee) {
            let instance = match &callee.choice {
                ast::MethodChoice::Declared(method) => match self.templates.instance(method) {
                    Some(instance) => Some((instance, method.signature.canonical_key())),
                    None if method.type_arguments.is_empty() => return,
                    None => None,
                },
                ast::MethodChoice::Bound(_) => None,
            };
            // A call goes by the name of its instance.
            let is_named = |instance: &MethodInstance| match expr.kind.as_ref() {
                ast::ExpressionKind::MethodCall { method, .. } if method.name == callee.name => {
                    method.name == instance.name()
                }
                // A `match` compares the result with `__eq`.
                ast::ExpressionKind::MethodCall { .. } => callee.name == instance.method.name.name,
                _ => true,
            };
            let found = instance.filter(|(instance, _)| is_named(instance)).and_then(
                |(instance, checked)| {
                    Some((checked, self.methods.get(&instance.symbol())?.clone()))
                },
            );
            match found {
                Some((checked, instance)) => self.compare(checked, &instance, expr.span),
                None => {
                    self.errors.push(Diagnostic::error(
                        expr.span,
                        msg::missing_generic_instance(&callee.name),
                    ));
                }
            }
        }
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
                && let Some((name, _)) = written_type_arguments(function)
                && self.generic.contains(name)
            {
                self.errors.push(Diagnostic::error(expr.span, msg::missing_generic_instance(name)));
            }
            if let ast::ExpressionKind::Call { function, .. } = expr.kind.as_ref()
                && let ast::ExpressionKind::Identifier(callee) = function.kind.as_ref()
                && let Some(instance) = self.functions.get(callee.name.as_str()).cloned()
                && let Some(checked) = function.ty.get()
            {
                self.compare(recorded_key(&checked), &instance, expr.span);
            }
            for callee in expr.methods.all() {
                self.method(expr, &callee);
            }
            if let ast::ExpressionKind::Cast { expression, target_type } = expr.kind.as_ref() {
                self.cast(expression, target_type, expr.span);
            }
            walk_expression(self, expr);
        }
    }
    let functions = program
        .items
        .iter()
        .filter(|item| {
            is_monomorph_instance(&item.attributes)
                || has_marker(&item.attributes, MODULE_IMPORT_ATTR)
        })
        .filter_map(|item| match &item.kind {
            ast::ItemKind::Function(func) => {
                let callee =
                    callee_key(&func.parameters, func.return_type.as_ref(), &HashMap::default());
                Some((func.name.name.as_str(), callee))
            }
            _ => None,
        })
        .collect();
    let mut defined = HashMap::default();
    let mut casts: HashMap<_, Vec<&ast::ImplCast>> = HashMap::default();
    for item in program.items.iter().filter(|item| item_type_params(item).is_empty()) {
        let ast::ItemKind::Impl(impl_item) = &item.kind else { continue };
        for member in &impl_item.items {
            if let ast::ImplItemKind::Function(method) = member
                && method.generics.is_none()
            {
                let instance = MethodInstance::new(impl_item, method, HashMap::default());
                defined
                    .entry(instance.symbol())
                    .or_insert_with(|| instance.signature().canonical_key());
            }
            if let ast::ImplItemKind::Cast(cast) = member {
                let from = Type::from_ast(&impl_item.self_type).canonical_key();
                let found = casts
                    .entry((from, Type::from_ast(&cast.target_type).canonical_key()))
                    .or_default();
                if found.iter().all(|known| known.span != cast.span) {
                    found.push(cast);
                }
            }
        }
    }
    let generic = generic_fns.iter().map(String::as_str).collect();
    let mut calls = InstanceCalls {
        functions,
        methods: defined,
        casts,
        checker,
        templates: methods,
        generic,
        errors: Vec::new(),
    };
    program.items.iter().for_each(|item| calls.item(item));
    if calls.errors.is_empty() { Ok(()) } else { Err(calls.errors) }
}

/// Points a call at an instance. Renaming the callee does not change its type.
fn rename_callee(function: &mut ast::Expression, name: String) {
    let span = function.span;
    *function.kind = ast::ExpressionKind::Identifier(ast::Identifier { name, span });
}

fn type_to_ast(ty: &Type, span: Span) -> ast::Type {
    let kind = match ty {
        Type::Unit | Type::Never => ast::TypeKind::Tuple(Vec::new()),
        Type::Primitive(p) => ast::TypeKind::Primitive(p.clone()),
        Type::Named { path, generics } => ast::TypeKind::Named(ast::NamedType {
            path: path.iter().map(|name| ast::Identifier { name: name.clone(), span }).collect(),
            generics: if generics.is_empty() {
                None
            } else {
                Some(generics.iter().map(|inner| type_to_ast(inner, span)).collect())
            },
        }),
        Type::Reference { is_mutable, inner } => ast::TypeKind::Reference(ast::ReferenceType {
            is_mutable: *is_mutable,
            lifetime: None,
            inner: Box::new(type_to_ast(inner, span)),
        }),
        Type::Pointer { is_mutable, is_volatile, inner } => {
            ast::TypeKind::Pointer(ast::PointerType {
                is_mutable: *is_mutable,
                is_volatile: *is_volatile,
                inner: Box::new(type_to_ast(inner, span)),
            })
        }
        Type::Slice { element } => ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier { name: "Slice".to_string(), span }],
            generics: Some(vec![type_to_ast(element, span)]),
        }),
        Type::Task(inner) => ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier { name: "Task".to_string(), span }],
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
        Type::Function { params, return_type } => ast::TypeKind::Function(ast::FunctionType {
            parameters: params.iter().map(|inner| type_to_ast(inner, span)).collect(),
            return_type: Box::new(type_to_ast(return_type, span)),
        }),
        Type::Null | Type::Unknown => ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier { name: "_".to_string(), span }],
            generics: None,
        }),
    };
    ast::Type { kind: Box::new(kind), span }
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

pub(crate) fn is_impl_instance(item: &ast::ImplItem) -> bool {
    item.items.iter().any(|member| match member {
        ast::ImplItemKind::Function(method) => is_monomorph_instance(&method.attributes),
        _ => false,
    })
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
    if args.iter().all(|arg| is_concrete_type(arg, scopes)) { Some((base, args)) } else { None }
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
        Type::Function { params, return_type } => {
            params.iter().all(|inner| is_concrete_type(inner, scopes))
                && is_concrete_type(return_type, scopes)
        }
        Type::Primitive(_) | Type::Unit | Type::Never => true,
        Type::Null | Type::Unknown => false,
    }
}

fn build_mapping_from_generics(
    generics: Option<&ast::Generics>,
    args: &[Type],
) -> HashMap<String, Type> {
    let mut mapping = HashMap::default();
    if let Some(generics) = generics {
        // A written type leaves lifetimes out, so they take no argument.
        let is_lifetime =
            |param: &&ast::GenericParam| matches!(param, ast::GenericParam::Lifetime(_));
        let params = generics.params.iter().filter(|param| !is_lifetime(param));
        for (param, arg) in params.zip(args.iter()) {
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
        && args
            .iter()
            .zip(found)
            .all(|(arg, found)| unify_call_arg(arg, found, &params, &mut mapping));
    applies.then_some(mapping)
}

pub(crate) fn impl_type_params(impl_item: &ast::ImplItem) -> Vec<String> {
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
    let base = named.path.last().map(|id| id.name.clone()).unwrap_or_default();
    let args =
        named.generics.as_ref().into_iter().flatten().map(Type::from_ast).collect::<Vec<_>>();
    (mangle_name(&base, &args), args)
}

pub fn mangle_name(base: &str, args: &[Type]) -> String {
    let mut parts = Vec::new();
    for arg in args {
        parts.push(crate::mangling::sanitize_type_key(&arg.canonical_key()));
    }
    if parts.is_empty() { base.to_string() } else { format!("{}__{}", base, parts.join("_")) }
}

fn ordered_args(type_params: &[String], mapping: &HashMap<String, Type>) -> Vec<Type> {
    type_params.iter().filter_map(|name| mapping.get(name).cloned()).collect()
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
    let arg_keys = args.iter().map(|arg| arg.canonical_key()).collect::<Vec<_>>();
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
    let mut found =
        program.items.iter().chain(imported_items).filter_map(|item| match &item.kind {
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
        Type::Function { params, return_type } => {
            params.iter().all(is_concrete) && is_concrete(return_type)
        }
        Type::Array { element, .. } => is_concrete(element),
        Type::Null | Type::Unknown => false,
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
        if let Some(source) =
            find_generic_fn(program, imported_items, &fn_name, concrete_args.len(), param_count)
        {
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
                                mapping.contains_key(&tp.name.name).then(|| tp.name.name.clone())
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
                    == source.generics.as_ref().map(|g| g.params.len()).unwrap_or(0)
            {
                requests.push(MonomorphRequest::Function {
                    source: Rc::new(source.clone()),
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
        Type::Function { params, return_type } => {
            params.iter().any(|t| type_mentions_vars(t, vars))
                || type_mentions_vars(return_type, vars)
        }
        Type::Primitive(_) | Type::Unit | Type::Never | Type::Null | Type::Unknown => false,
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
            Type::Reference { is_mutable: pm, inner: pi },
            Type::Reference { is_mutable: cm, inner: ci },
        ) => (!*pm || *cm) && unify_call_arg(pi, ci, vars, mapping),
        (Type::Reference { inner, .. }, Type::Pointer { inner: found_inner, .. }) => {
            // Mirrors typeck inference: a pointer to a reference
            // dereferences through before binding.
            match found_inner.as_ref() {
                Type::Reference { inner: deref, .. } => unify_call_arg(inner, deref, vars, mapping),
                _ => unify_call_arg(inner, found_inner, vars, mapping),
            }
        }
        (Type::Pointer { inner, .. }, Type::Reference { inner: found_inner, .. }) => {
            unify_call_arg(inner, found_inner, vars, mapping)
        }
        (
            Type::Pointer { is_mutable: pm, is_volatile: pv, inner: pi },
            Type::Pointer { is_mutable: cm, is_volatile: cv, inner: ci },
        ) => pm == cm && pv == cv && unify_call_arg(pi, ci, vars, mapping),
        (Type::Named { path: pp, generics: pg }, Type::Named { path: cp, generics: cg }) => {
            pp == cp
                && pg.len() == cg.len()
                && pg.iter().zip(cg.iter()).all(|(a, b)| unify_call_arg(a, b, vars, mapping))
        }
        (Type::Primitive(a), Type::Primitive(b)) => a == b,
        (Type::Unit, Type::Unit) => true,
        (Type::Never, _) | (_, Type::Never) => true,
        (Type::Slice { element: a }, Type::Slice { element: b })
        | (Type::Optional { inner: a }, Type::Optional { inner: b })
        | (Type::Task(a), Type::Task(b)) => unify_call_arg(a, b, vars, mapping),
        (Type::Array { element: a, size: sa }, Type::Array { element: b, size: sb }) => {
            sa == sb && unify_call_arg(a, b, vars, mapping)
        }
        (Type::Tuple(a), Type::Tuple(b)) => {
            a.len() == b.len()
                && a.iter().zip(b.iter()).all(|(x, y)| unify_call_arg(x, y, vars, mapping))
        }
        (
            Type::Function { params: ap, return_type: ar },
            Type::Function { params: bp, return_type: br },
        ) => {
            ap.len() == bp.len()
                && ap.iter().zip(bp.iter()).all(|(x, y)| unify_call_arg(x, y, vars, mapping))
                && unify_call_arg(ar, br, vars, mapping)
        }
        _ => false,
    }
}

/// Source-ordered type parameter names of a generic function template.
pub(crate) fn template_type_params(source: &ast::FunctionItem) -> Vec<String> {
    type_param_names(source.generics.as_ref())
}

pub(crate) fn type_param_names(generics: Option<&ast::Generics>) -> Vec<String> {
    let params = generics.into_iter().flat_map(|generics| &generics.params);
    params
        .filter_map(|param| match param {
            ast::GenericParam::Type(param) => Some(param.name.name.clone()),
            _ => None,
        })
        .collect()
}

/// Looks up the instance of each method that concrete bodies call, points the
/// calls at them, and requests those that are not made yet.
struct MethodCalls<'a> {
    templates: &'a MethodTemplates,
    checker: &'a mut TypeChecker,
    lineage: &'a mut Lineage,
    /// The instance whose body is being walked.
    caller: Option<String>,
    seen: HashSet<String>,
    requests: Vec<MonomorphRequest>,
    methods: Vec<MethodRequest>,
    errors: Vec<Diagnostic>,
}

/// What instances call: functions, and methods.
type FoundRequests = (Vec<MonomorphRequest>, Vec<MethodRequest>);

impl<'a> MethodCalls<'a> {
    fn new(
        templates: &'a MethodTemplates,
        checker: &'a mut TypeChecker,
        lineage: &'a mut Lineage,
    ) -> Self {
        Self {
            templates,
            checker,
            lineage,
            caller: None,
            seen: HashSet::default(),
            requests: Vec::new(),
            methods: Vec::new(),
            errors: Vec::new(),
        }
    }

    fn finish(self) -> Result<FoundRequests, Vec<Diagnostic>> {
        if self.errors.is_empty() { Ok((self.requests, self.methods)) } else { Err(self.errors) }
    }

    /// Reports `expr`, an operator on `left` in an instance's body, if its `result`
    /// has another type than the body was checked with. The body is right for
    /// other types, so the error is at the call that led to this instance.
    fn operator(&mut self, expr: &ast::Expression, left: &Type, result: &Type) {
        let ast::ExpressionKind::Binary { left: operand, operator, right } = expr.kind.as_ref()
        else {
            return;
        };
        // A literal takes the type of the operand next to it.
        if [operand, right]
            .into_iter()
            .any(|operand| TypeChecker::is_context_typed_literal(operand))
            && matches!(result, Type::Primitive(_))
        {
            return;
        }
        let operator = operator.compound_base().unwrap_or_else(|| operator.clone());
        let Some(message) = self.checker.check_instance_operator(&operator, left, result) else {
            return;
        };
        let call = self.caller.as_deref().and_then(|caller| self.lineage.origin(caller));
        let error = Diagnostic::error(call.unwrap_or(expr.span), message);
        let origin = call
            .map(|_| msg::implicit_guard_origin(TypeChecker::binary_operator_symbol(&operator)));
        self.errors.push(error.with_note(Some(expr.span), origin));
    }

    /// Settles which methods `expr` calls. The target of an assignment is not
    /// read, so its index does not become a call.
    fn call(&mut self, expr: &mut ast::Expression, is_target: bool) {
        for callee in expr.methods.take() {
            let method = match callee.choice {
                ast::MethodChoice::Declared(method) => method,
                ast::MethodChoice::Bound(method) => {
                    match self.checker.method_of_instance(expr, &callee.name, &method) {
                        Ok(found) => {
                            if let Some(result) = &found.result {
                                self.operator(expr, &method.receiver, result);
                            }
                            let Some(method) = found.declared else { continue };
                            method
                        }
                        Err(errors) => {
                            let errors = errors.into_iter().map(|error| {
                                Diagnostic::error(error.span, error.message).with_code(error.code)
                            });
                            self.errors.extend(errors);
                            continue;
                        }
                    }
                }
            };
            let Some(instance) = self.templates.instance(&method) else {
                if method.type_arguments.is_empty() {
                    expr.methods.set(ast::MethodCallee {
                        name: callee.name,
                        choice: ast::MethodChoice::Declared(method),
                    });
                    continue;
                }
                self.errors.push(Diagnostic::error(
                    expr.span,
                    msg::missing_generic_instance(&callee.name),
                ));
                continue;
            };
            let name =
                point_at_instance(expr, &callee.name, &instance, is_target).unwrap_or(callee.name);
            let symbol = instance.symbol();
            if self.seen.insert(symbol.clone()) {
                match self.lineage.add_method(self.caller.as_deref(), &instance, expr.span) {
                    Ok(_) => self.methods.push(MethodRequest {
                        method: method.clone(),
                        symbol,
                        call_span: expr.span,
                    }),
                    Err(message) => self.errors.push(Diagnostic::error(expr.span, message)),
                }
            }
            expr.methods
                .set(ast::MethodCallee { name, choice: ast::MethodChoice::Declared(method) });
        }
    }
}

/// Settles the calls in a body that code generation instantiates with `mapping`,
/// as in the instances made here. The caller makes the instances they need.
pub(crate) fn settle_late_calls(
    body: &mut ast::Block,
    mapping: &HashMap<String, Type>,
    templates: &MethodTemplates,
    checker: &mut TypeChecker,
) -> Result<(), Box<Diagnostic>> {
    struct Recorded<'a>(&'a HashMap<String, Type>);
    impl VisitMut for Recorded<'_> {
        fn expression(&mut self, expr: &mut ast::Expression) {
            if let Some(ty) = expr.ty.get() {
                expr.ty.set(substitute_ast_type(&ty, self.0));
            }
            expr.methods.update_types(|ty| *ty = ty.substitute(self.0));
            walk_expression_mut(self, expr);
        }
    }
    Recorded(mapping).block(body);
    let mut lineage = Lineage::default();
    let mut called = MethodCalls::new(templates, checker, &mut lineage);
    called.block(body);
    called.errors.into_iter().next().map_or(Ok(()), |error| Err(Box::new(error)))
}

/// Names `instance` in a call of `name`, and returns the new name. An index
/// becomes a call: a method with type parameters of its own goes by the name of
/// its instance. The other implicit calls keep their form.
fn point_at_instance(
    expr: &mut ast::Expression,
    name: &str,
    instance: &MethodInstance,
    is_target: bool,
) -> Option<String> {
    let span = expr.span;
    match expr.kind.as_mut() {
        ast::ExpressionKind::MethodCall { receiver, method, .. } if method.name == name => {
            method.name = instance.name();
            // `Tag.make()` leaves the arguments of `Tag` out.
            if instance.method.method_kind == ast::MethodKind::Static
                && let owner @ Type::Named { .. } = instance.owner()
            {
                *receiver.kind = ast::ExpressionKind::TypeName(type_to_ast(&owner, receiver.span));
            }
        }
        ast::ExpressionKind::Index { object, index }
            if !is_target && instance.method.generics.is_some() =>
        {
            let method = ast::Identifier { name: instance.name(), span };
            let (receiver, arguments) = (object.clone(), vec![(**index).clone()]);
            *expr.kind = ast::ExpressionKind::MethodCall { receiver, method, arguments };
        }
        _ => return None,
    }
    Some(instance.name())
}

/// The indexed target of an assignment and the value it gets.
fn indexed_assignment(
    expr: &mut ast::Expression,
) -> Option<(&mut ast::Expression, &mut ast::Expression)> {
    match expr.kind.as_mut() {
        ast::ExpressionKind::Binary { left, operator, right }
            if assignment(operator).is_some()
                && matches!(left.kind.as_ref(), ast::ExpressionKind::Index { .. }) =>
        {
            Some((left, right))
        }
        _ => None,
    }
}

impl VisitMut for MethodCalls<'_> {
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
        self.call(expr, false);
        if let Some((target, value)) = indexed_assignment(expr) {
            self.call(target, true);
            walk_expression_mut(self, target);
            return self.expression(value);
        }
        walk_expression_mut(self, expr);
    }
}

/// Finds what the body of an instance calls, for the types of that instance.
struct CallDiscoverer<'a> {
    called: MethodCalls<'a>,
    /// The program's generic functions, by name.
    functions: HashMap<&'a str, Vec<&'a ast::FunctionItem>>,
    imported: Imported<'a>,
    generated: &'a HashSet<String>,
}

impl<'a> CallDiscoverer<'a> {
    /// Walks one instance, or each method of an impl's instance.
    fn instance(&mut self, item: &mut ast::Item) {
        let ast::ItemKind::Impl(impl_item) = &mut item.kind else {
            if let ast::ItemKind::Function(func) = &item.kind {
                self.called.caller = Some(func.name.name.clone());
            }
            return self.item(item);
        };
        let owner = Type::from_ast(&impl_item.self_type);
        for member in &mut impl_item.items {
            match member {
                ast::ImplItemKind::Function(func) => {
                    self.called.caller =
                        Some(method_instance(&owner, &func.name.name, func.name.span));
                    self.function(
                        func.generics.as_ref(),
                        &mut func.parameters,
                        func.return_type.as_mut(),
                        Some(&mut func.body),
                    );
                }
                ast::ImplItemKind::Cast(cast) => {
                    self.called.caller = Some(format!("{} cast", owner.canonical_key()));
                    self.function(None, &mut cast.parameters, None, Some(&mut cast.body));
                }
                _ => {}
            }
        }
    }

    fn request(&mut self, request: MonomorphRequest) {
        match self.called.lineage.add(self.called.caller.as_deref(), &request) {
            Ok(_) => self.called.requests.push(request),
            Err(message) => {
                self.called.errors.push(Diagnostic::error(request.call_span(), message))
            }
        }
    }

    /// The generic function that the call at `span` names, and whether it is
    /// imported. The checker's choice tells overloads apart, which an imported
    /// module exports for its templates.
    fn template(
        &self,
        name: &str,
        explicit: &[Type],
        arguments: &[ast::Expression],
        span: Span,
    ) -> Option<(&ast::FunctionItem, bool)> {
        let resolved = self.called.checker.resolved_callables().get(&(
            span.file,
            span.start,
            span.end,
            span.expansion,
        ));
        let imported = self.imported.templates.chosen(span);
        let fits = |func: &ast::FunctionItem| {
            func.parameters.len() == arguments.len()
                && template_type_params(func).len() == explicit.len()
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
            let imported =
                self.imported.functions.get(name).into_iter().flatten().map(|(func, _)| func);
            found.extend(imported.filter(|func| fits(func)));
        }
        // Without a choice, one of several overloads would be a guess.
        if resolved.is_none() && imported.is_none() && found.len() > 1 {
            return None;
        }
        found.first().map(|func| (*func, is_imported))
    }

    /// Points a call at the instance for its type arguments, which checking
    /// wrote out, and requests that instance if it is new.
    fn visit_function_call(
        &mut self,
        function: &mut ast::Expression,
        arguments: &[ast::Expression],
        span: Span,
    ) {
        let Some((name, args)) = written_type_arguments(function) else { return };
        let Some((template, is_imported)) = self.template(name, &args, arguments, span) else {
            return;
        };
        let type_params = template_type_params(template);
        if template.is_variadic || type_params.len() != args.len() || !args.iter().all(is_concrete)
        {
            return;
        }
        let source = template.clone();
        let mapping: HashMap<String, Type> =
            type_params.iter().cloned().zip(args.iter().cloned()).collect();
        let mangled = mangle_function_instance(&source, &args, &mapping);
        rename_callee(function, mangled.clone());
        let key = format!("fn::{mangled}");
        if self.generated.contains(&key) || !self.called.seen.insert(key) {
            return;
        }
        let request = MonomorphRequest::Function {
            source: Rc::new(source),
            type_params,
            mapping,
            call_span: span,
            is_imported,
        };
        self.request(request);
    }
}

impl VisitMut for CallDiscoverer<'_> {
    fn function(
        &mut self,
        generics: Option<&ast::Generics>,
        parameters: &mut [ast::Parameter],
        return_type: Option<&mut ast::Type>,
        body: Option<&mut ast::Block>,
    ) {
        // A method with type parameters of its own is a template still.
        if type_params(generics).is_empty() {
            walk_function_mut(self, parameters, return_type, body);
        }
    }

    fn expression(&mut self, expr: &mut ast::Expression) {
        if matches!(
            expr.ty.numeric_cast.borrow().as_deref(),
            Some(ast::NumericCast::GenericLiteral)
        ) {
            for error in TypeChecker::check_cast_instance(expr) {
                self.called
                    .errors
                    .push(Diagnostic::error(error.span, error.message).with_code(error.code));
            }
        }
        if let ast::ExpressionKind::Call { function, arguments } = expr.kind.as_mut() {
            self.visit_function_call(function, arguments, expr.span);
        }
        self.called.call(expr, false);
        if let Some((target, value)) = indexed_assignment(expr) {
            self.called.call(target, true);
            walk_expression_mut(self, target);
            return self.expression(value);
        }
        walk_expression_mut(self, expr);
    }
}

/// Points the calls in freshly substituted bodies at the instances for their
/// type arguments, and returns requests for the instances not made yet.
fn discover_generic_calls(
    new_items: &mut [ast::Item],
    program: &ast::Program,
    imported: Imported,
    methods: &MethodTemplates,
    checker: &mut TypeChecker,
    generated: &HashSet<String>,
    lineage: &mut Lineage,
) -> Result<FoundRequests, Vec<Diagnostic>> {
    let mut functions: HashMap<&str, Vec<&ast::FunctionItem>> = HashMap::default();
    for item in &program.items {
        if let ast::ItemKind::Function(func) = &item.kind
            && func.generics.is_some()
        {
            functions.entry(func.name.name.as_str()).or_default().push(func);
        }
    }
    let mut discoverer = CallDiscoverer {
        called: MethodCalls::new(methods, checker, lineage),
        functions,
        imported,
        generated,
    };
    for item in new_items {
        discoverer.instance(item);
    }
    discoverer.called.finish()
}
