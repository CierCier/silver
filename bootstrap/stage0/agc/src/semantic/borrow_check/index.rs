//! What the view checker needs to know about the program outside one body:
//! which types can hold a view, and what each call resolves to.

use std::cell::RefCell;
use std::rc::Rc;

use rustc_hash::{FxHashMap, FxHashSet};

use crate::lexer::Span;
use crate::module_artifact::{ExportKind, ModuleArtifact, function_signature};
use crate::parser::ast;
use crate::semantic::LAMBDA_TYPE_PREFIX;
use crate::semantic::move_check::Facts;
use crate::semantic::typeck::{CallSiteKey, CallableIdentity, MethodCallKey, ResolvedCallable};
use crate::types::Type;

use super::flows::{Summaries, Summary, Through};

/// A function, method or trait method a call can reach.
#[derive(Clone, Copy)]
pub(super) struct Callable<'a> {
    pub(super) name: &'a str,
    pub(super) parameters: &'a [ast::Parameter],
    pub(super) return_type: Option<&'a ast::Type>,
    pub(super) body: Option<&'a ast::Block>,
    /// It is called on a receiver, its first parameter.
    pub(super) takes_receiver: bool,
    /// What its module says that a call stores, when that has no body here.
    pub(super) published: Option<&'a Rc<Summary>>,
    /// Its own type parameters, then its impl's.
    pub(super) generics: [Option<&'a ast::Generics>; 2],
}

/// Where a view that a lambda keeps came from.
#[derive(Clone, Debug, PartialEq)]
pub(super) enum Source {
    Capture(String),
    /// By position, without the lambda's environment.
    Parameter(usize),
}

/// A lambda's body stores a view from `source` in what `capture` lends it, or
/// in a field of that.
#[derive(Clone, Debug, PartialEq)]
pub(super) struct Kept {
    pub(super) capture: String,
    pub(super) field: Field,
    pub(super) source: Source,
}

/// The fields that lead from storage of type `base` to one inside it, each
/// with its type. Empty for the storage itself.
#[derive(Clone, Debug, PartialEq)]
pub(super) struct Field {
    pub(super) base: Rc<Type>,
    pub(super) path: Vec<(String, Rc<Type>)>,
}

impl Callable<'_> {
    /// `&mut self`. A raw-pointer receiver (`*self`) is unchecked.
    pub(super) fn borrows_receiver_mutably(&self) -> bool {
        self.takes_receiver
            && self.parameters.first().is_some_and(|receiver| {
                matches!(receiver.param_type.kind.as_ref(),
                    ast::TypeKind::Reference(reference) if reference.is_mutable)
            })
    }
}

/// A function or method of a cached module, which has a signature but no body
/// here.
pub(super) struct Imported {
    /// The type a method belongs to.
    owner: Option<String>,
    name: String,
    declared: Vec<Type>,
    parameters: Vec<ast::Parameter>,
    return_type: ast::Type,
    summary: Option<Rc<Summary>>,
}

impl Imported {
    pub(super) fn collect(modules: &[ModuleArtifact]) -> Vec<Imported> {
        let exports = modules
            .iter()
            .flat_map(|module| module.link_exports().map(move |export| (module, export)));
        let functions = exports.filter(|(_, export)| export.kind == ExportKind::Function);
        let signatures = functions.filter_map(|(module, export)| {
            let (declared, return_type) =
                crate::types::parse_canonical_function_signature(&export.signature).ok()?;
            let (owner, name) = match export.name.split_once("::") {
                Some((owner, name)) => (Some(Type::from_canonical_key(owner).ok()?), name),
                None => (None, export.name.as_str()),
            };
            let link_name = export.link_name.as_ref();
            let summary =
                module.view_summaries.iter().find(|(symbol, _)| Some(symbol) == link_name);
            Some(Imported {
                owner: owner.as_ref().and_then(owner_name).map(str::to_string),
                name: name.to_string(),
                parameters: crate::semantic::typeck::placeholder_parameters(&declared),
                declared,
                return_type: return_type.to_ast(),
                summary: summary.map(|(_, summary)| Rc::new(summary.clone())),
            })
        });
        signatures.collect()
    }

    fn callable(&self) -> Callable<'_> {
        Callable {
            name: &self.name,
            parameters: &self.parameters,
            return_type: Some(&self.return_type),
            body: None,
            takes_receiver: self.owner.is_some(),
            published: self.summary.as_ref(),
            generics: [None, None],
        }
    }
}

/// Which borrows count, for `Index::holds`.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Holds {
    /// A `Slice` or a reference, directly or in a member or type argument.
    View,
    /// Only a `Slice`; a reference holds what its referent holds.
    Slice,
    /// A `&mut` reference.
    Mutable,
    /// `View` for a type as its declaration spells it: type parameters stay
    /// opaque, so `Optional<T>` holds none while `SliceIter<T>` does.
    Declared,
    /// `View` for a type of a generic body, where a type parameter may be one.
    Possible,
    /// `Mutable`, in the same way.
    PossiblyMutable,
    /// A raw pointer, or a view that is made of one, in the same way.
    Raw,
}

impl Holds {
    fn is_mutable(self) -> bool {
        matches!(self, Holds::Mutable | Holds::PossiblyMutable)
    }

    /// Whether a type that nothing declares counts.
    fn is_possible(self) -> bool {
        matches!(self, Holds::Possible | Holds::PossiblyMutable | Holds::Raw)
    }
}

struct Members {
    parameters: Vec<String>,
    types: Vec<Type>,
}

pub(super) struct Index<'a> {
    pub(super) facts: Facts,
    members: FxHashMap<String, Members>,
    callables: FxHashMap<CallableIdentity, Callable<'a>>,
    /// The parameters of each free function, and of each instance of a generic one,
    /// by its symbol. Those of an overloaded name are left out.
    functions: FxHashMap<&'a str, &'a [ast::Parameter]>,
    imported: &'a [Imported],
    methods: FxHashMap<String, FxHashMap<&'a str, Vec<Callable<'a>>>>,
    trait_methods: FxHashMap<&'a str, Vec<Callable<'a>>>,
    /// The types with a destructor, and whether a bound on one of its type
    /// parameters lets it use values of that type.
    destructors: FxHashMap<String, bool>,
    /// Trait names in scope (local and imported), so `Trait.method(&x)` is
    /// recognized as a static-style call whose receiver is argument 0.
    traits: FxHashSet<String>,
    /// `const` globals in program order.
    pub(super) const_globals: Vec<&'a str>,
    resolved: &'a FxHashMap<CallSiteKey, ResolvedCallable>,
    consuming: &'a FxHashMap<MethodCallKey, bool>,
    holds: RefCell<FxHashMap<(String, Holds), bool>>,
    /// What each lambda's body keeps, by the lambda's type.
    kept: RefCell<FxHashMap<String, Vec<Kept>>>,
    summaries: RefCell<Summaries>,
    owned: RefCell<FxHashMap<String, bool>>,
    /// The type parameters of the body being checked.
    type_parameters: RefCell<FxHashSet<String>>,
    /// Those of them that are functions, with the type each is called as.
    callable_bounds: RefCell<Vec<(String, Type)>>,
}

fn site(span: Span) -> CallSiteKey {
    (span.file, span.start, span.end, span.expansion)
}

fn owner_name(ty: &Type) -> Option<&str> {
    match ty.strip_refs() {
        Type::Named { path, .. } => path.last().map(String::as_str),
        Type::Slice { .. } => Some("Slice"),
        Type::Optional { .. } => Some("Optional"),
        Type::Array { .. } => Some("Array"),
        _ => None,
    }
}

impl<'a> Index<'a> {
    pub(super) fn new(
        program: &'a ast::Program,
        imported_modules: &[ModuleArtifact],
        imported: &'a [Imported],
        resolved: &'a FxHashMap<CallSiteKey, ResolvedCallable>,
        consuming: &'a FxHashMap<MethodCallKey, bool>,
    ) -> Self {
        let facts = Facts::build(program, imported_modules);
        let members = facts
            .struct_fields
            .iter()
            .map(|(name, info)| {
                let types = info.fields.iter().map(|(_, ty)| Type::from_ast(ty)).collect();
                (name.clone(), Members { parameters: info.generic_params.clone(), types })
            })
            .collect();
        let mut traits = FxHashSet::default();
        for module in imported_modules {
            for export in &module.exports {
                if matches!(export.kind, crate::module_artifact::ExportKind::Trait) {
                    traits.insert(export.name.clone());
                }
            }
        }
        let mut index = Index {
            facts,
            members,
            callables: FxHashMap::default(),
            functions: FxHashMap::default(),
            imported,
            methods: FxHashMap::default(),
            trait_methods: FxHashMap::default(),
            destructors: FxHashMap::default(),
            traits,
            const_globals: Vec::new(),
            resolved,
            consuming,
            holds: RefCell::default(),
            kept: RefCell::default(),
            summaries: RefCell::default(),
            owned: RefCell::default(),
            type_parameters: RefCell::default(),
            callable_bounds: RefCell::default(),
        };
        for item in &program.items {
            if let ast::ItemKind::Function(function) = &item.kind {
                // Overloads share a name, so it says nothing about either.
                let known = index.functions.entry(&function.name.name);
                known.and_modify(|known| *known = &[]).or_insert(&function.parameters);
            }
            index.add_item(item);
        }
        for method in imported {
            let Some(owner) = &method.owner else { continue };
            let named =
                index.methods.entry(owner.clone()).or_default().entry(&method.name).or_default();
            if named.iter().all(|known| known.body.is_none()) {
                named.push(method.callable());
            }
        }
        index
    }

    fn add_item(&mut self, item: &'a ast::Item) {
        match &item.kind {
            ast::ItemKind::GlobalVariable(global) if !global.is_mutable => {
                self.const_globals.push(&global.name.name);
            }
            ast::ItemKind::Function(function) => {
                self.callables
                    .entry(CallableIdentity::from_decl_span(function.name.span, false))
                    .or_insert(Callable {
                        name: &function.name.name,
                        parameters: &function.parameters,
                        return_type: function.return_type.as_ref(),
                        body: Some(&function.body),
                        takes_receiver: false,
                        published: None,
                        generics: [function.generics.as_ref(), None],
                    });
            }
            ast::ItemKind::ExternFunction(function) => self.add_extern(function),
            ast::ItemKind::ExternBlock(block) => {
                block.functions.iter().for_each(|function| self.add_extern(function))
            }
            ast::ItemKind::Impl(implementation) => {
                let owner = Type::from_ast(&implementation.self_type);
                let is_drop = implementation.trait_ref.as_ref().is_some_and(|implemented| {
                    implemented.path.last().is_some_and(|name| name.name == "Drop")
                });
                if let Some(owner) = owner_name(&owner).filter(|_| is_drop) {
                    let is_bounded = implementation.generics.as_ref().is_some_and(|generics| {
                        generics.where_clause.is_some()
                            || generics.params.iter().any(|param| {
                                matches!(param, ast::GenericParam::Type(param) if !param.bounds.is_empty())
                            })
                    });
                    *self.destructors.entry(owner.to_string()).or_default() |= is_bounded;
                }
                for member in &implementation.items {
                    let ast::ImplItemKind::Function(method) = member else { continue };
                    let callable = Callable {
                        name: &method.name.name,
                        parameters: &method.parameters,
                        return_type: method.return_type.as_ref(),
                        body: Some(&method.body),
                        takes_receiver: method.method_kind != ast::MethodKind::Static,
                        published: None,
                        generics: [method.generics.as_ref(), implementation.generics.as_ref()],
                    };
                    self.callables
                        .entry(CallableIdentity::from_decl_span(method.name.span, true))
                        .or_insert(callable);
                    if let Some(owner) = owner_name(&owner) {
                        self.methods
                            .entry(owner.to_string())
                            .or_default()
                            .entry(callable.name)
                            .or_default()
                            .push(callable);
                    }
                }
            }
            ast::ItemKind::Trait(declaration) => {
                self.traits.insert(declaration.name.name.clone());
                for member in &declaration.items {
                    let ast::TraitItemKind::Function(method) = member else { continue };
                    let takes_receiver =
                        method.parameters.first().is_some_and(|param| param.name.name == "self");
                    let callable = Callable {
                        name: &method.name.name,
                        parameters: &method.parameters,
                        return_type: method.return_type.as_ref(),
                        // An impl may have a body of its own.
                        body: None,
                        takes_receiver,
                        published: None,
                        generics: [method.generics.as_ref(), None],
                    };
                    self.callables
                        .entry(CallableIdentity::from_decl_span(method.name.span, true))
                        .or_insert(callable);
                    self.trait_methods.entry(&method.name.name).or_default().push(callable);
                }
            }
            _ => {}
        }
    }

    /// Names the type parameters in scope of the next body.
    pub(super) fn enter_body(&self, generics: &[Option<&ast::Generics>]) {
        let mut names = self.type_parameters.borrow_mut();
        names.clear();
        *self.callable_bounds.borrow_mut() = callable_bounds(generics);
        for parameter in generics.iter().flatten().flat_map(|generics| &generics.params) {
            if let ast::GenericParam::Type(parameter) = parameter {
                names.insert(parameter.name.name.clone());
            }
        }
    }

    /// The function type that a value of `ty` is called as in the body being
    /// checked.
    pub(super) fn called_as(&self, ty: &Type) -> Option<Type> {
        called_as(ty, &self.callable_bounds.borrow())
    }

    /// Whether a value of `ty` stores a value of a type parameter's type.
    fn holds_type_parameter(&self, ty: &Type) -> bool {
        match ty {
            Type::Named { path, generics } if generics.is_empty() => {
                matches!(path.as_slice(), [name] if self.type_parameters.borrow().contains(name))
            }
            Type::Named { path, generics } => {
                let mapping = path.last().and_then(|name| self.members.get(name)).map(|members| {
                    let arguments =
                        members.parameters.iter().cloned().zip(generics.iter().cloned());
                    (members, arguments.collect())
                });
                mapping.is_some_and(|(members, mapping)| {
                    members.types.iter().any(|member| {
                        !matches!(member, Type::Named { generics, .. } if !generics.is_empty())
                            && self.holds_type_parameter(&member.substitute(&mapping))
                    })
                })
            }
            Type::Array { element: inner, .. } | Type::Optional { inner } => {
                self.holds_type_parameter(inner)
            }
            Type::Tuple(items) => items.iter().any(|item| self.holds_type_parameter(item)),
            _ => false,
        }
    }

    fn add_extern(&mut self, function: &'a ast::ExternFunctionItem) {
        self.callables
            .entry(CallableIdentity::from_decl_span(function.name.span, false))
            .or_insert(Callable {
                name: &function.name.name,
                parameters: &function.signature.parameters,
                return_type: function.signature.return_type.as_ref(),
                body: None,
                takes_receiver: false,
                published: None,
                generics: [None, None],
            });
    }

    /// The parameter types that the function called `name` declares. Those of a
    /// generic instance have its type arguments.
    pub(super) fn declared_parameters(&self, name: &str) -> Vec<Type> {
        let parameters = self.functions.get(name).copied().unwrap_or_default();
        parameters.iter().map(|parameter| Type::from_ast(&parameter.param_type)).collect()
    }

    /// The function that `call` runs, when it is declared here or in a module.
    pub(super) fn function(&self, call: &ast::Expression) -> Option<Callable<'a>> {
        let (owner, name) = match call.kind.as_ref() {
            ast::ExpressionKind::Call { function, .. } => match function.kind.as_ref() {
                ast::ExpressionKind::Identifier(name) => (None, name.name.as_str()),
                _ => (None, ""),
            },
            ast::ExpressionKind::MethodCall { receiver, method, .. } => {
                (receiver.ty.get().map(|ty| Type::from_ast(&ty)), method.name.as_str())
            }
            _ => (None, ""),
        };
        self.resolved_callable(call.span, owner.as_ref().and_then(owner_name), name)
    }

    fn resolved_callable(
        &self,
        span: Span,
        owner: Option<&str>,
        name: &str,
    ) -> Option<Callable<'a>> {
        let resolved = self.resolved.get(&site(span))?;
        self.callables.get(&resolved.identity).copied().or_else(|| {
            let is_method = resolved.identity.is_method;
            let mut same_name = self.imported.iter().filter(|known| {
                known.name == name
                    && known.owner.is_some() == is_method
                    && (owner.is_none() || known.owner.as_deref() == owner)
            });
            let declared = |known: &&Imported| {
                let declared = known.declared.as_slice();
                declared == resolved.parameters || declared.get(1..) == Some(&resolved.parameters)
            };
            same_name.find(declared).map(Imported::callable)
        })
    }

    /// The method a call at `span` runs. The recorded callee can be the
    /// `into_iter` of a `for` loop over the call, and a generic body's bound
    /// methods have none, so the declarations of that name are next.
    pub(super) fn method(&self, span: Span, receiver: &Type, name: &str) -> Option<Callable<'a>> {
        let resolved = self.resolved_callable(span, owner_name(receiver), name);
        if let Some(callable) = resolved.filter(|callable| callable.name == name) {
            return Some(callable);
        }
        let of = |owner: &str| self.methods.get(owner)?.get(name);
        owner_name(receiver)
            .and_then(of)
            .or_else(|| {
                // An array or a homogeneous tuple lends `Slice`'s methods.
                receiver.strip_refs().sequence_element().and_then(|_| of("Slice"))
            })
            .or_else(|| self.trait_methods.get(name))
            .and_then(|overloads| {
                let first = *overloads.first()?;
                // Its signature stands for the others', but not what it does.
                Some(if overloads.len() == 1 {
                    first
                } else {
                    Callable { body: None, published: None, ..first }
                })
            })
    }

    /// Whether the instance call at `span` takes its receiver by value.
    pub(super) fn consumes_receiver(&self, span: Span, method: &str) -> bool {
        self.consuming.get(&(site(span), method.to_string())).copied().unwrap_or(false)
    }

    /// Whether `name` is a struct, enum, trait, or type parameter in scope.
    pub(super) fn is_type(&self, name: &str) -> bool {
        self.members.contains_key(name)
            || self.traits.contains(name)
            || self.type_parameters.borrow().contains(name)
    }

    /// A value whose destruction or move ends its storage.
    ///
    /// A type parameter counts: some instance of the body owns memory.
    pub(super) fn is_owned(&self, ty: &Type) -> bool {
        if matches!(
            ty,
            Type::Primitive(_) | Type::Pointer { .. } | Type::Reference { .. } | Type::Slice { .. }
        ) {
            return false;
        }
        if self.holds_type_parameter(ty) {
            return true;
        }
        let key = ty.canonical_key();
        if let Some(known) = self.owned.borrow().get(&key) {
            return *known;
        }
        let owned = self.facts.is_tracked(&ty.to_ast());
        self.owned.borrow_mut().insert(key, owned);
        owned
    }

    /// Whether a value of `ty` can hold a view.
    pub(super) fn carries(&self, ty: &Type) -> bool {
        self.holds(ty, Holds::View, &mut FxHashSet::default())
    }

    /// What a call of `callable` stores of its arguments in others and in its
    /// result, or None if that is not known.
    pub(super) fn summary(&self, callable: Callable<'a>) -> Option<Rc<Summary>> {
        self.summaries.borrow_mut().of(self, callable)
    }

    /// What the result, a `result`, of an unknown function can view through its
    /// parameter of type `ty`. A raw pointer is no view. So an `Error`, which only
    /// holds a view, has none of it, but a `&i64` or `Slice<i64>` can be one.
    pub(super) fn assumed(&self, ty: &Type, result: &Type) -> Option<Through> {
        let is_view = matches!(result, Type::Pointer { .. } | Type::Unknown) || spells_view(result);
        match ty {
            Type::Pointer { .. } if !is_view => self.leads_to_views(ty).then_some(Through::Held),
            _ => Some(Through::Own),
        }
    }

    /// Whether what a call is given as a `ty` can lead to a view. A raw pointer to
    /// plain data cannot: what keeps it does not keep a view.
    pub(super) fn leads_to_views(&self, ty: &Type) -> bool {
        match ty {
            Type::Pointer { inner, .. } => crate::types::is_void(inner) || self.may_carry(inner),
            _ => true,
        }
    }

    /// The summaries of `file`'s own functions, each with its module export's name
    /// and signature.
    pub(super) fn own_summaries(
        &self,
        items: &'a [ast::Item],
        file: u32,
    ) -> Vec<(String, String, Summary)> {
        let mut found = Vec::new();
        let mut publish = |name: String, span: Span, is_method: bool| {
            let Some(callable) =
                self.callables.get(&CallableIdentity::from_decl_span(span, is_method))
            else {
                return;
            };
            let leads = |parameter: &ast::Parameter| {
                let ty = Type::from_ast(&parameter.param_type);
                matches!(ty, Type::Pointer { .. }) || self.may_carry(&ty)
            };
            if callable.parameters.iter().any(leads)
                && let Some(summary) = self.summary(*callable)
            {
                let signature = function_signature(callable.parameters, callable.return_type);
                found.push((name, signature, summary.as_ref().clone()));
            }
        };
        for item in items.iter().filter(|item| item.span.file == file) {
            match &item.kind {
                ast::ItemKind::Function(function) => {
                    publish(function.name.name.clone(), function.name.span, false);
                }
                ast::ItemKind::Impl(implementation) if implementation.generics.is_none() => {
                    let owner = Type::from_ast(&implementation.self_type).canonical_key();
                    for member in &implementation.items {
                        if let ast::ImplItemKind::Function(method) = member {
                            publish(
                                format!("{owner}::{}", method.name.name),
                                method.name.span,
                                true,
                            );
                        }
                    }
                }
                _ => {}
            }
        }
        found
    }

    /// Whether a value of `ty` can hold a view for some type arguments.
    pub(super) fn may_carry(&self, ty: &Type) -> bool {
        self.holds(ty, Holds::Possible, &mut FxHashSet::default())
    }

    /// Whether a value of `ty` can hold a raw pointer, or a view made of one,
    /// for some type arguments.
    pub(super) fn may_hold_raw(&self, ty: &Type) -> bool {
        self.holds(ty, Holds::Raw, &mut FxHashSet::default())
    }

    /// Whether a value of `ty` can hold a `&mut` for some type arguments.
    pub(super) fn may_hold_mutable(&self, ty: &Type) -> bool {
        self.holds(ty, Holds::PossiblyMutable, &mut FxHashSet::default())
    }

    /// Whether `ty` spells a view, itself or in a part, so that a call that
    /// returns it can borrow what it was given.
    pub(super) fn may_view(&self, ty: &Type) -> bool {
        match ty {
            Type::Unknown
            | Type::Slice { .. }
            | Type::Reference { .. }
            | Type::Pointer { .. }
            | Type::Primitive(ast::PrimitiveType::Str) => true,
            Type::Optional { inner } | Type::Array { element: inner, .. } | Type::Task(inner) => {
                self.may_view(inner)
            }
            Type::Tuple(items) => items.iter().any(|item| self.may_view(item)),
            Type::Named { generics, .. } => {
                generics.iter().any(|ty| self.may_view(ty))
                    || self.holds(ty, Holds::Declared, &mut FxHashSet::default())
            }
            _ => false,
        }
    }

    /// Whether destroying a value of `ty` can store a view that it holds in a
    /// place that it leads to.
    pub(super) fn destructor_stores(&self, ty: &Type) -> bool {
        self.destructors_of(ty)
            .into_iter()
            .any(|(drop, _)| self.summary(drop).is_none_or(|known| !known.flows.is_empty()))
    }

    /// The destructors that destroying a value of `ty` runs, and whether each is
    /// that of a part of it.
    pub(super) fn destructors_of(&self, ty: &Type) -> Vec<(Callable<'a>, bool)> {
        let mut parts = Vec::new();
        self.collect_parts(ty, &mut parts, &mut FxHashSet::default());
        let whole = ty.bare_name();
        parts
            .iter()
            .filter(|name| self.destructors.contains_key(*name))
            .flat_map(|name| {
                let drops = self
                    .methods
                    .get(name)
                    .and_then(|methods| methods.get("drop"))
                    .into_iter()
                    .flatten();
                drops.map(move |drop| (*drop, whole != Some(name)))
            })
            .collect()
    }

    /// The names of the types that a value of `ty` is made of.
    fn collect_parts(&self, ty: &Type, found: &mut Vec<String>, seen: &mut FxHashSet<String>) {
        match ty {
            Type::Named { path, generics } => {
                if !seen.insert(ty.canonical_key()) {
                    return;
                }
                let name = path.last().map(String::as_str).unwrap_or_default();
                found.push(name.to_string());
                generics.iter().for_each(|ty| self.collect_parts(ty, found, seen));
                self.member_types(name, generics)
                    .iter()
                    .for_each(|ty| self.collect_parts(ty, found, seen));
            }
            Type::Optional { inner } | Type::Array { element: inner, .. } => {
                self.collect_parts(inner, found, seen)
            }
            Type::Tuple(items) => items.iter().for_each(|ty| self.collect_parts(ty, found, seen)),
            _ => {}
        }
    }

    /// Whether a value of `ty` can lead to another of its type.
    pub(super) fn contains_itself(&self, ty: &Type) -> bool {
        let mut seen = FxHashSet::default();
        let mut pending = vec![ty.clone()];
        while let Some(part) = pending.pop() {
            match &part {
                Type::Reference { inner, .. }
                | Type::Pointer { inner, .. }
                | Type::Optional { inner }
                | Type::Array { element: inner, .. }
                | Type::Slice { element: inner }
                | Type::Task(inner) => {
                    pending.push((**inner).clone());
                }
                Type::Tuple(items) => pending.extend(items.iter().cloned()),
                Type::Named { path, generics } => {
                    if !seen.insert(part.canonical_key()) {
                        if part == *ty {
                            return true;
                        }
                        continue;
                    }
                    pending.extend(generics.iter().cloned());
                    pending.extend(
                        self.member_types(path.last().map_or("", String::as_str), generics),
                    );
                }
                _ => {}
            }
        }
        false
    }

    /// Whether `view` can point into storage that a value of `owner` frees or
    /// reuses while it lives on: the memory behind its pointers, or a payload.
    pub(super) fn may_lend(&self, owner: &Type, view: &Type) -> bool {
        let (mut viewed, mut lent) = (Vec::new(), Vec::new());
        self.collect_viewed(view, &mut viewed, &mut FxHashSet::default());
        self.collect_lent(owner, false, &mut lent, &mut FxHashSet::default());
        let is_open = |ty: &Type| *ty == Type::Unknown || self.holds_type_parameter(ty);
        !lent.is_empty()
            && viewed
                .iter()
                .any(|ty| is_open(ty) || lent.iter().any(|lent| lent == ty || is_open(lent)))
    }

    /// The types that the views in a value of `ty` point at.
    fn collect_viewed(&self, ty: &Type, found: &mut Vec<Type>, seen: &mut FxHashSet<String>) {
        match ty {
            Type::Reference { inner, .. } | Type::Slice { element: inner } => {
                found.push((**inner).clone());
                self.collect_viewed(inner, found, seen);
            }
            Type::Optional { inner } | Type::Array { element: inner, .. } => {
                self.collect_viewed(inner, found, seen)
            }
            Type::Tuple(items) => items.iter().for_each(|ty| self.collect_viewed(ty, found, seen)),
            Type::Named { path, generics } if seen.insert(ty.canonical_key()) => {
                let name = path.last().map_or("", String::as_str);
                generics.iter().for_each(|ty| self.collect_viewed(ty, found, seen));
                self.member_types(name, generics)
                    .iter()
                    .for_each(|ty| self.collect_viewed(ty, found, seen));
            }
            Type::Named { .. } | Type::Primitive(_) | Type::Unit => {}
            _ => found.push(Type::Unknown),
        }
    }

    /// The types of the values in the storage of `ty` that `may_lend` is about.
    /// `is_lent` says that `ty` lies in such storage itself.
    fn collect_lent(
        &self,
        ty: &Type,
        is_lent: bool,
        found: &mut Vec<Type>,
        seen: &mut FxHashSet<(String, bool)>,
    ) {
        if is_lent {
            found.push(ty.clone());
        }
        match ty {
            Type::Pointer { inner, .. } | Type::Optional { inner } => {
                self.collect_lent(inner, true, found, seen)
            }
            Type::Array { element: inner, .. } => self.collect_lent(inner, is_lent, found, seen),
            Type::Tuple(items) => {
                items.iter().for_each(|ty| self.collect_lent(ty, is_lent, found, seen))
            }
            Type::Named { path, generics } if seen.insert((ty.canonical_key(), is_lent)) => {
                let name = path.last().map_or("", String::as_str);
                let is_lent =
                    is_lent || self.facts.variant_payloads.keys().any(|(owner, _)| owner == name);
                self.member_types(name, generics)
                    .iter()
                    .for_each(|ty| self.collect_lent(ty, is_lent, found, seen));
            }
            _ => {}
        }
    }

    /// The type of `field` of a value of `ty`.
    pub(super) fn member(&self, ty: &Type, field: &str) -> Option<Type> {
        let Type::Named { path, generics } = ty else { return None };
        let info = self.facts.struct_fields.get(path.last()?)?;
        let (_, member) = info.fields.iter().find(|(name, _)| name == field)?;
        let arguments = info.generic_params.iter().cloned().zip(generics.iter().cloned()).collect();
        Some(Type::from_ast(member).substitute(&arguments))
    }

    /// The bodies of the lambdas that a value of `ty` is or holds.
    pub(super) fn lambdas(&self, ty: &Type) -> Vec<Callable<'a>> {
        let mut found = Vec::new();
        self.collect_lambdas(ty, &mut found, &mut FxHashSet::default());
        found
            .iter()
            .filter_map(|name| self.methods.get(name)?.get("__call")?.first().copied())
            .collect()
    }

    fn collect_lambdas(&self, ty: &Type, found: &mut Vec<String>, seen: &mut FxHashSet<String>) {
        match ty {
            Type::Named { path, generics } => {
                if !seen.insert(ty.canonical_key()) {
                    return;
                }
                let name = path.last().map(String::as_str).unwrap_or_default();
                found.extend(closure_name(ty).map(str::to_string));
                generics.iter().for_each(|ty| self.collect_lambdas(ty, found, seen));
                self.member_types(name, generics)
                    .iter()
                    .for_each(|ty| self.collect_lambdas(ty, found, seen));
            }
            Type::Reference { inner, .. }
            | Type::Optional { inner }
            | Type::Array { element: inner, .. } => {
                self.collect_lambdas(inner, found, seen);
            }
            Type::Tuple(items) => items.iter().for_each(|ty| self.collect_lambdas(ty, found, seen)),
            _ => {}
        }
    }

    /// Whether a value of `ty` can hold a `Slice` or is a closure that holds a
    /// view: an expired one is reported by its owner's name.
    pub(super) fn holds_slice(&self, ty: &Type) -> bool {
        self.holds(ty, Holds::Slice, &mut FxHashSet::default())
            || (closure_name(ty).is_some() && self.carries(ty))
    }

    /// Whether a value of `ty` can hold a `&mut` reference.
    pub(super) fn holds_mutable(&self, ty: &Type) -> bool {
        self.holds(ty, Holds::Mutable, &mut FxHashSet::default())
    }

    /// Whether `callable` returns a view of its receiver: its declared
    /// return type holds a borrow of its own (`Slice<T> as_slice(&self)`),
    /// not one a type argument brings (`T get(&self, i64 i)`).
    pub(super) fn returns_view(&self, callable: Callable) -> bool {
        // A `*self` receiver borrows nothing, so only a view by itself is
        // taken to be one of it, and not an iterator's `Optional<Item>`.
        let is_borrowed = matches!(
            callable.parameters.first().map(|own| own.param_type.kind.as_ref()),
            Some(ast::TypeKind::Reference(_))
        );
        let known = self.summary(callable);
        if known.is_some_and(|known| known.returned(0).all(|through| through == Through::Held)) {
            return false;
        }
        callable.return_type.map(Type::from_ast).is_some_and(|ty| {
            self.holds(&ty, Holds::Declared, &mut FxHashSet::default())
                || (is_borrowed && self.may_view(&ty))
        })
    }

    /// The captures of lambda type `ty`, each with the type it is kept as.
    pub(super) fn captures(&self, ty: &Type) -> Vec<(String, Type)> {
        closure_name(ty).and_then(|name| self.facts.struct_fields.get(name)).map_or_else(
            Vec::new,
            |info| {
                info.fields.iter().map(|(name, ty)| (name.clone(), Type::from_ast(ty))).collect()
            },
        )
    }

    pub(super) fn keep(&self, lambda: &str, kept: Vec<Kept>) {
        if !kept.is_empty() {
            self.kept.borrow_mut().insert(lambda.to_string(), kept);
        }
    }

    /// What the lambda named `name` keeps when it is called.
    pub(super) fn kept(&self, name: &str) -> Vec<Kept> {
        self.kept.borrow().get(name).cloned().unwrap_or_default()
    }

    /// The parameters whose views a lambda in `ty` keeps: `ty` itself, or one
    /// that `ty` stores, as an iterator adapter does.
    pub(super) fn kept_parameters(&self, ty: &Type) -> Vec<usize> {
        let mut found = Vec::new();
        self.collect_kept_parameters(ty, &mut found, &mut FxHashSet::default());
        found
    }

    fn collect_kept_parameters(
        &self,
        ty: &Type,
        found: &mut Vec<usize>,
        seen: &mut FxHashSet<String>,
    ) {
        if self.kept.borrow().is_empty() || !seen.insert(ty.canonical_key()) {
            return;
        }
        match ty {
            Type::Named { path, generics } => {
                let name = path.last().map(String::as_str).unwrap_or_default();
                found.extend(self.kept(name).into_iter().filter_map(|kept| match kept.source {
                    Source::Parameter(position) => Some(position),
                    Source::Capture(_) => None,
                }));
                generics.iter().for_each(|ty| self.collect_kept_parameters(ty, found, seen));
                self.member_types(name, generics)
                    .iter()
                    .for_each(|ty| self.collect_kept_parameters(ty, found, seen));
            }
            Type::Reference { inner, .. }
            | Type::Optional { inner }
            | Type::Array { element: inner, .. } => {
                self.collect_kept_parameters(inner, found, seen);
            }
            Type::Tuple(items) => {
                items.iter().for_each(|ty| self.collect_kept_parameters(ty, found, seen))
            }
            _ => {}
        }
    }

    /// Whether `callable` may pass a view of its own locals as argument
    /// `position` of the function it is given as its parameter `operand`: the
    /// bound takes a reference there, as `Pred{bool(&Item)}` does.
    pub(super) fn lends_argument(
        &self,
        callable: Callable,
        operand: usize,
        position: usize,
    ) -> bool {
        let bounds = callable_bounds(&callable.generics);
        let lends = |bound: &Type| {
            let Type::Function { params, .. } = bound else { return false };
            params
                .get(position)
                .is_some_and(|ty| self.holds(ty, Holds::Declared, &mut FxHashSet::default()))
        };
        // An operand that is not a function itself, such as an iterator
        // adapter, can hold one with any of the bounds.
        let declared = callable
            .parameters
            .get(operand)
            .map(|parameter| Type::from_ast(&parameter.param_type).strip_refs().canonical_key());
        let is_own = |name: &String| declared.as_ref() == Some(name);
        let any = !bounds.iter().any(|(name, _)| is_own(name));
        bounds.iter().any(|(name, bound)| (any || is_own(name)) && lends(bound))
    }

    /// Whether destroying a value of `ty` may read a view it holds. An
    /// unbounded type parameter is opaque to a destructor, so `Vec<&T>` may
    /// outlive what its elements point at.
    pub(super) fn destructor_reads_views(&self, ty: &Type) -> bool {
        self.destructor_reads(ty, &mut FxHashSet::default())
    }

    fn destructor_reads(&self, ty: &Type, seen: &mut FxHashSet<String>) -> bool {
        if !self.carries(ty) || !seen.insert(ty.canonical_key()) {
            return false;
        }
        match ty {
            Type::Array { element: inner, .. } | Type::Optional { inner } => {
                self.destructor_reads(inner, seen)
            }
            Type::Tuple(items) => items.iter().any(|item| self.destructor_reads(item, seen)),
            Type::Named { path, generics } => {
                let name = path.last().map(String::as_str).unwrap_or_default();
                self.destructors.get(name).is_some_and(|is_bounded| {
                    *is_bounded || self.holds(ty, Holds::Declared, &mut FxHashSet::default())
                }) || generics.iter().any(|ty| self.destructor_reads(ty, seen))
                    || self
                        .member_types(name, generics)
                        .iter()
                        .any(|ty| self.destructor_reads(ty, seen))
            }
            _ => false,
        }
    }

    /// The types of the members of `name<generics>`.
    fn member_types(&self, name: &str, generics: &[Type]) -> Vec<Type> {
        self.members.get(name).map_or_else(Vec::new, |members| {
            let arguments =
                members.parameters.iter().cloned().zip(generics.iter().cloned()).collect();
            members.types.iter().map(|member| member.substitute(&arguments)).collect()
        })
    }

    fn holds(&self, ty: &Type, what: Holds, seen: &mut FxHashSet<String>) -> bool {
        match ty {
            Type::Unknown => what.is_possible(),
            // A slice lends its elements for writing, and those may be views.
            Type::Slice { element } => {
                !what.is_mutable()
                    || (what.is_possible() && self.holds(element, Holds::Possible, seen))
            }
            // A `str` points into the text that it was made from.
            Type::Primitive(ast::PrimitiveType::Str) => {
                matches!(what, Holds::View | Holds::Declared | Holds::Possible)
            }
            Type::Reference { is_mutable, inner } => match what {
                Holds::View | Holds::Declared | Holds::Possible | Holds::Raw => true,
                Holds::Mutable | Holds::PossiblyMutable => {
                    *is_mutable || self.holds(inner, what, seen)
                }
                Holds::Slice => self.holds(inner, what, seen),
            },
            Type::Array { element: inner, .. } => self.holds(inner, what, seen),
            Type::Optional { inner } => what != Holds::Declared && self.holds(inner, what, seen),
            // A task holds what its launch was given.
            Type::Task(_) => what == Holds::View || what.is_possible(),
            Type::Pointer { .. } => what == Holds::Raw,
            Type::Tuple(items) => items.iter().any(|item| self.holds(item, what, seen)),
            Type::Named { path, generics } => {
                let Some(name) = path.last() else { return false };
                if !self.members.contains_key(name) && what.is_possible() {
                    return true;
                }
                let key = (ty.canonical_key(), what);
                if let Some(known) = self.holds.borrow().get(&key) {
                    return *known;
                }
                // A type met again adds nothing: what it holds was, or is
                // being, looked for already.
                let outermost = seen.is_empty();
                if !seen.insert(key.0.clone()) {
                    return false;
                }
                let declared = what == Holds::Declared;
                let held = (!declared && generics.iter().any(|ty| self.holds(ty, what, seen)))
                    || if declared {
                        let members =
                            self.members.get(name).map_or(&[][..], |members| &members.types);
                        members.iter().any(|member| self.holds(member, what, seen))
                    } else {
                        self.member_types(name, generics)
                            .iter()
                            .any(|member| self.holds(member, what, seen))
                    };
                // So a "no" is only sure for the type first asked about.
                if held || outermost {
                    self.holds.borrow_mut().insert(key, held);
                }
                held
            }
            _ => false,
        }
    }

    /// The payload types variant `variant` of `ty` holds.
    pub(super) fn payload(&self, ty: &Type, variant: &str) -> Vec<Type> {
        let (name, generics) = match ty.strip_refs() {
            Type::Named { path, generics } => {
                (path.last().map(String::as_str).unwrap_or_default(), generics.clone())
            }
            Type::Optional { inner } => ("Optional", vec![inner.as_ref().clone()]),
            _ => return Vec::new(),
        };
        let Some(payload) =
            self.facts.variant_payloads.get(&(name.to_string(), variant.to_string()))
        else {
            return Vec::new();
        };
        let parameters = self.members.get(name).map(|members| members.parameters.as_slice());
        let arguments = parameters.unwrap_or_default().iter().cloned().zip(generics).collect();
        payload.iter().map(|ty| Type::from_ast(ty).substitute(&arguments)).collect()
    }
}

/// Whether `ty` is a view, or spells one in a part, as `Optional<&T>` does.
fn spells_view(ty: &Type) -> bool {
    match ty {
        Type::Reference { .. } | Type::Slice { .. } | Type::Primitive(ast::PrimitiveType::Str) => {
            true
        }
        Type::Optional { inner } | Type::Array { element: inner, .. } | Type::Task(inner) => {
            spells_view(inner)
        }
        Type::Tuple(items) => items.iter().any(spells_view),
        Type::Named { generics, .. } => generics.iter().any(spells_view),
        _ => false,
    }
}

/// A task, or a collection of them.
pub(super) fn holds_task(ty: &Type) -> bool {
    match ty {
        Type::Task(_) => true,
        Type::Named { generics, .. } => generics.iter().any(holds_task),
        Type::Optional { inner } => holds_task(inner),
        _ => false,
    }
}

/// The name of a closure's generated environment type.
pub(super) fn closure_name(ty: &Type) -> Option<&str> {
    match ty {
        Type::Named { path, .. } => {
            path.last().map(String::as_str).filter(|name| name.starts_with(LAMBDA_TYPE_PREFIX))
        }
        _ => None,
    }
}

/// A view of storage `ty` owns dies with the value: an array, a tuple or a
/// named owner such as a `Vec`. A `Slice` does not own what it points at.
pub(super) fn owns_storage(ty: &Type) -> bool {
    matches!(ty, Type::Array { .. } | Type::Tuple(_) | Type::Optional { .. })
        || matches!(ty, Type::Named { .. })
}

/// The type parameters of `generics` that a bound such as `F{bool(T)}` makes
/// callable, with that type.
pub(super) fn callable_bounds(generics: &[Option<&ast::Generics>]) -> Vec<(String, Type)> {
    let mut found = Vec::new();
    let mut collect = |name: &str, bounds: &[ast::TraitBound]| {
        let types = bounds
            .iter()
            .flat_map(|bound| bound.trait_ref.generics.iter().flatten())
            .map(Type::from_ast);
        let functions = types.filter(|ty| matches!(ty, Type::Function { .. }));
        found.extend(functions.map(|ty| (name.to_string(), ty)));
    };
    for generics in generics.iter().flatten() {
        for parameter in &generics.params {
            let ast::GenericParam::Type(parameter) = parameter else { continue };
            collect(&parameter.name.name, &parameter.bounds);
        }
        for predicate in generics.where_clause.iter().flat_map(|clause| &clause.predicates) {
            collect(&Type::from_ast(&predicate.bounded_type).canonical_key(), &predicate.bounds);
        }
    }
    found
}

/// The function type that a value of `ty` is called as, given the callable
/// type parameters.
pub(super) fn called_as(ty: &Type, bounds: &[(String, Type)]) -> Option<Type> {
    match ty.strip_refs() {
        ty @ Type::Function { .. } => Some(ty.clone()),
        ty => bounds
            .iter()
            .find(|(name, _)| ty.bare_name() == Some(name))
            .map(|(_, bound)| bound.clone()),
    }
}
