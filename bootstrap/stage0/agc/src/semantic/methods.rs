//! Methods with type parameters, their own or those of their impl: which
//! declaration a call means, and its instance for the call's type arguments.

use std::cell::RefCell;
use std::rc::Rc;

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::diagnostics::{Diagnostic, messages as msg};
use crate::lexer::Span;
use crate::mangling;
use crate::module_artifact::ModuleArtifact;
use crate::parser::ast;
use crate::semantic::monomorph::{
    instance_declaration, mangle_name, settle_late_calls, type_param_names,
};
use crate::semantic::typeck::TypeChecker;
use crate::types::Type;

/// Identifies `method` of `impl_item`. Spans cannot: the copies of a trait's
/// default method share one, and an importer reads the declaration from another
/// file. Two impls can differ in their bounds alone.
pub(crate) fn method_declaration(impl_item: &ast::ImplItem, method: &ast::ImplFunction) -> String {
    let key = |ty: &ast::Type| Type::from_ast(ty).canonical_key();
    let params: Vec<String> =
        method.parameters.iter().map(|param| key(&param.param_type)).collect();
    format!(
        "impl{} {} for {}: {}{}({}) -> {}",
        generics_key(impl_item.generics.as_ref()),
        impl_item.trait_ref.as_ref().map(trait_key).unwrap_or_default(),
        key(&impl_item.self_type),
        method.name.name,
        generics_key(method.generics.as_ref()),
        params.join(", "),
        method.return_type.as_ref().map(key).unwrap_or_default(),
    )
}

fn trait_key(trait_ref: &ast::TraitRef) -> String {
    let key = |ty: &ast::Type| Type::from_ast(ty).canonical_key();
    let path: Vec<&str> = trait_ref.path.iter().map(|segment| segment.name.as_str()).collect();
    let mut arguments: Vec<String> = trait_ref.generics.iter().flatten().map(key).collect();
    arguments.extend(
        trait_ref.assoc_bindings.iter().map(|(name, ty)| format!("{} = {}", name.name, key(ty))),
    );
    format!("{}<{}>", path.join("."), arguments.join(", "))
}

fn generics_key(generics: Option<&ast::Generics>) -> String {
    let Some(generics) = generics else { return String::new() };
    let bounds_key = |bounds: &[ast::TraitBound]| {
        let bounds: Vec<String> = bounds.iter().map(|bound| trait_key(&bound.trait_ref)).collect();
        format!("{{{}}}", bounds.join(", "))
    };
    let mut parts = Vec::new();
    for param in &generics.params {
        if let ast::GenericParam::Type(param) = param {
            parts.push(format!("{}{}", param.name.name, bounds_key(&param.bounds)));
        }
    }
    for predicate in generics.where_clause.iter().flat_map(|clause| &clause.predicates) {
        if let ast::WherePredicate::Type { bounded_type, bounds } = predicate {
            parts.push(format!(
                "where {}{}",
                Type::from_ast(bounded_type).canonical_key(),
                bounds_key(bounds)
            ));
        }
    }
    format!("<{}>", parts.join(", "))
}

/// The methods whose own type or const parameters have the name of one of their
/// impl or trait. The body could not name that one, and a call could not say
/// which of the two it binds.
pub(crate) fn hidden_params(program: &ast::Program, modules: &[ModuleArtifact]) -> Vec<Diagnostic> {
    // The parser takes a type of another file for an implicit parameter.
    let declared = program.items.iter().filter_map(|item| match &item.kind {
        ast::ItemKind::Struct(item) => Some(&item.name.name),
        ast::ItemKind::Enum(item) => Some(&item.name.name),
        ast::ItemKind::TypeAlias(item) => Some(&item.name.name),
        _ => None,
    });
    let exports = modules.iter().flat_map(|module| &module.exports);
    let exported = exports.filter(|export| export.is_type()).map(|export| &export.name);
    let types: HashSet<&String> = declared.chain(exported).collect();
    let mut errors = Vec::new();
    let mut check =
        |owner: &str, outer: &[String], method: &str, generics: Option<&ast::Generics>| {
            for param in param_names(generics).filter(|param| outer.contains(&param.name)) {
                let message = msg::hidden_generic_parameter(&param.name, method, owner);
                errors.push(Diagnostic::error(param.span, message));
            }
        };
    for item in &program.items {
        match &item.kind {
            ast::ItemKind::Impl(impl_item) => {
                let mut outer: Vec<_> = param_names(impl_item.generics.as_ref())
                    .map(|param| param.name.clone())
                    .collect();
                outer.extend(
                    impl_item
                        .implicit_type_params
                        .iter()
                        .filter(|name| !types.contains(name))
                        .cloned(),
                );
                for member in &impl_item.items {
                    if let ast::ImplItemKind::Function(method) = member {
                        check("impl", &outer, &method.name.name, method.generics.as_ref());
                    }
                }
            }
            ast::ItemKind::Trait(trait_item) => {
                let outer: Vec<_> = param_names(trait_item.generics.as_ref())
                    .map(|param| param.name.clone())
                    .collect();
                for member in &trait_item.items {
                    if let ast::TraitItemKind::Function(method) = member {
                        check("trait", &outer, &method.name.name, method.generics.as_ref());
                    }
                }
            }
            _ => {}
        }
    }
    errors
}

fn param_names(generics: Option<&ast::Generics>) -> impl Iterator<Item = &ast::Identifier> {
    generics.into_iter().flat_map(|generics| &generics.params).filter_map(|param| match param {
        ast::GenericParam::Type(param) => Some(&param.name),
        ast::GenericParam::Const { name, .. } => Some(name),
        ast::GenericParam::Lifetime(_) => None,
    })
}

/// The type parameters that a call of `method` binds: those of the impl, then
/// the method's own.
pub(crate) fn method_type_params(
    impl_item: &ast::ImplItem,
    method: &ast::ImplFunction,
) -> Vec<String> {
    let mut params = type_param_names(impl_item.generics.as_ref());
    if params.is_empty() {
        params = impl_item.implicit_type_params.clone();
    }
    params.extend(type_param_names(method.generics.as_ref()));
    params
}

/// A method for one set of type arguments.
pub(crate) struct MethodInstance<'a> {
    /// Its members play no part here.
    pub impl_item: &'a ast::ImplItem,
    pub method: &'a ast::ImplFunction,
    pub mapping: HashMap<String, Type>,
}

impl<'a> MethodInstance<'a> {
    pub(crate) fn new(
        impl_item: &'a ast::ImplItem,
        method: &'a ast::ImplFunction,
        mapping: HashMap<String, Type>,
    ) -> Self {
        Self { impl_item, method, mapping }
    }

    /// The type that has the method.
    pub(crate) fn owner(&self) -> Type {
        Type::from_ast(&self.impl_item.self_type).substitute(&self.mapping)
    }

    /// The name of the instance, which spells out the method's type arguments
    /// if it has type parameters of its own.
    pub(crate) fn name(&self) -> String {
        let method = self.method;
        if method.generics.is_none() {
            return method.name.name.clone();
        }
        let params = method_type_params(self.impl_item, method);
        let args: Vec<String> = params
            .iter()
            .filter_map(|param| self.mapping.get(param))
            .map(Type::canonical_key)
            .collect();
        let (params, return_type) = self.parameter_keys();
        mangling::generic_instance_symbol(
            &method.name.name,
            &args,
            &params,
            return_type.as_deref(),
            method.is_variadic,
        )
    }

    /// The symbol that code generation gives the instance.
    pub(crate) fn symbol(&self) -> String {
        let (mut params, return_type) = self.parameter_keys();
        let declared = &self.method.parameters;
        for (key, param) in params.iter_mut().zip(declared).filter(|(_, param)| param.is_variadic) {
            let element = Box::new(Type::from_ast(&param.param_type).substitute(&self.mapping));
            *key = Type::Slice { element }.canonical_key();
        }
        let is_variadic = self.method.is_variadic || declared.iter().any(|param| param.is_variadic);
        let (owner, name) = (owner_name(&self.owner()), self.name());
        let declaration = self.declaration();
        mangling::method_symbol(
            &owner,
            &name,
            &params,
            return_type.as_deref(),
            is_variadic,
            declaration.as_deref(),
        )
    }

    /// The declaration with the type parameters or owning trait, if this is not
    /// a plain inherent method.
    pub(crate) fn declaration(&self) -> Option<String> {
        if let Some(declaration) = instance_declaration(&self.method.attributes) {
            return Some(declaration.to_string());
        }
        let has_params = !method_type_params(self.impl_item, self.method).is_empty();
        let is_trait = self.impl_item.trait_ref.is_some();
        (has_params || is_trait).then(|| method_declaration(self.impl_item, self.method))
    }

    /// The function type of the instance, as it is read back from the tree.
    pub(crate) fn signature(&self) -> Type {
        let owner = self.owner();
        let concrete = |ty: &ast::Type| {
            Type::from_ast(ty)
                .substitute(&self.mapping)
                .rewrite(&mut |part| (part.bare_name() == Some("Self")).then(|| owner.clone()))
        };
        let params =
            self.method.parameters.iter().map(|param| concrete(&param.param_type)).collect();
        let return_type = Box::new(self.method.return_type.as_ref().map_or(Type::Unit, concrete));
        Type::from_ast(&Type::Function { params, return_type }.to_ast())
    }

    fn parameter_keys(&self) -> (Vec<String>, Option<String>) {
        let concrete =
            |ty: &ast::Type| Type::from_ast(ty).substitute(&self.mapping).canonical_key();
        let params =
            self.method.parameters.iter().map(|param| concrete(&param.param_type)).collect();
        (params, self.method.return_type.as_ref().map(concrete))
    }
}

/// The name that the symbols of a type's methods start with.
fn owner_name(ty: &Type) -> String {
    match ty {
        Type::Named { path, generics } => mangle_name(&path.join("::"), generics),
        Type::Slice { element } => mangle_name("Slice", std::slice::from_ref(element)),
        Type::Optional { inner } => mangle_name("Optional", std::slice::from_ref(inner)),
        Type::Reference { inner, .. } | Type::Pointer { inner, .. } => owner_name(inner),
        Type::Array { .. } => mangling::array_owner(&ty.canonical_key()),
        _ => ty.canonical_key(),
    }
}

/// An impl without its members, and its methods.
pub(crate) struct ImplTemplate {
    pub impl_item: ast::ImplItem,
    pub methods: Vec<ast::ImplFunction>,
}

impl ImplTemplate {
    pub(crate) fn new(impl_item: &ast::ImplItem) -> Self {
        let methods = impl_item.items.iter().filter_map(|member| match member {
            ast::ImplItemKind::Function(method) => Some((**method).clone()),
            _ => None,
        });
        let header = ast::ImplItem {
            generics: impl_item.generics.clone(),
            trait_ref: impl_item.trait_ref.clone(),
            self_type: impl_item.self_type.clone(),
            items: Vec::new(),
            implicit_type_params: impl_item.implicit_type_params.clone(),
        };
        Self { impl_item: header, methods: methods.collect() }
    }

    pub(crate) fn instance(
        &self,
        method: usize,
        mapping: HashMap<String, Type>,
    ) -> MethodInstance<'_> {
        MethodInstance::new(&self.impl_item, &self.methods[method], mapping)
    }
}

fn cast_text(cast: &ast::ImplCast) -> String {
    let from: Vec<String> =
        cast.parameters.iter().map(|param| Type::from_ast(&param.param_type).to_string()).collect();
    format!("cast {}({})", Type::from_ast(&cast.target_type), from.join(", "))
}

/// What generic impls declare.
#[derive(Default)]
pub(crate) struct MethodTemplates {
    /// The methods with type parameters that a program can call, by declaration.
    methods: HashMap<String, (Rc<ImplTemplate>, usize)>,
    /// The casts as they are written, by place.
    casts: Vec<(Span, String)>,
}

impl MethodTemplates {
    /// The first of several equal declarations wins.
    pub(crate) fn new<'i>(items: impl Iterator<Item = &'i ast::Item>) -> Self {
        let mut templates = Self::default();
        for item in items {
            let ast::ItemKind::Impl(impl_item) = &item.kind else { continue };
            let has_params = |member: &ast::ImplItemKind| {
                matches!(member, ast::ImplItemKind::Function(method)
                    if !method_type_params(impl_item, method).is_empty())
            };
            for member in &impl_item.items {
                if let ast::ImplItemKind::Cast(cast) = member {
                    templates.casts.push((cast.span, cast_text(cast)));
                }
            }
            if impl_item.items.iter().any(has_params) {
                templates.add(&Rc::new(ImplTemplate::new(impl_item)));
            }
        }
        templates
    }

    /// `instance` as its impl declares it.
    pub(crate) fn cast_text(&self, instance: &ast::ImplCast) -> String {
        let declared = self.casts.iter().find(|(span, _)| *span == instance.span);
        declared.map_or_else(|| cast_text(instance), |(_, text)| text.clone())
    }

    fn add(&mut self, template: &Rc<ImplTemplate>) {
        for (index, method) in template.methods.iter().enumerate() {
            if !method_type_params(&template.impl_item, method).is_empty() {
                let declaration = method_declaration(&template.impl_item, method);
                self.methods.entry(declaration).or_insert_with(|| (template.clone(), index));
            }
        }
    }

    /// The template of `method`, the method's place in it, and what the type
    /// arguments bind.
    pub(crate) fn find(
        &self,
        method: &ast::DeclaredMethod,
    ) -> Option<(&Rc<ImplTemplate>, usize, HashMap<String, Type>)> {
        let (template, index) = self.methods.get(&method.declaration)?;
        let params = method_type_params(&template.impl_item, &template.methods[*index]);
        (params.len() == method.type_arguments.len()).then(|| {
            (
                template,
                *index,
                params.into_iter().zip(method.type_arguments.iter().cloned()).collect(),
            )
        })
    }

    pub(crate) fn instance(&self, method: &ast::DeclaredMethod) -> Option<MethodInstance<'_>> {
        self.find(method).map(|(template, index, mapping)| template.instance(index, mapping))
    }
}

/// What code generation needs for the instances that it makes itself, such as
/// destructors.
pub struct LateMethods {
    templates: MethodTemplates,
    checker: RefCell<TypeChecker>,
}

impl LateMethods {
    pub fn new(program: &ast::Program, imported: &[ast::Item], checker: TypeChecker) -> Self {
        let templates = MethodTemplates::new(program.items.iter().chain(imported));
        Self { templates, checker: RefCell::new(checker) }
    }

    pub(crate) fn type_context(&self) -> std::cell::Ref<'_, crate::types::TypeContext> {
        std::cell::Ref::map(self.checker.borrow(), TypeChecker::type_context)
    }

    pub(crate) fn templates(&self) -> &MethodTemplates {
        &self.templates
    }

    /// Whether the bounds of `impl_item` hold for its type parameters.
    pub(crate) fn impl_applies(
        &self,
        impl_item: &ast::ImplItem,
        mapping: &HashMap<String, Type>,
    ) -> bool {
        self.checker.borrow().impl_applies(impl_item, mapping)
    }

    /// Points the calls in an instance's body at the methods for its types.
    pub(crate) fn settle(
        &self,
        body: &mut ast::Block,
        mapping: &HashMap<String, Type>,
    ) -> Result<(), Box<Diagnostic>> {
        settle_late_calls(body, mapping, &self.templates, &mut self.checker.borrow_mut())
    }
}
