//! What the view checker needs to know about the program outside one body:
//! which types can hold a view, and what each call resolves to.

use std::cell::RefCell;
use std::rc::Rc;

use rustc_hash::{FxHashMap, FxHashSet};

use crate::lexer::Span;
use crate::module_artifact::ModuleArtifact;
use crate::parser::ast;
use crate::semantic::LAMBDA_TYPE_PREFIX;
use crate::semantic::move_check::Facts;
use crate::semantic::typeck::{CallSiteKey, CallableIdentity, MethodCallKey, ResolvedCallable};
use crate::types::Type;

/// A function, method or trait method a call can reach.
#[derive(Clone, Copy)]
pub(super) struct Callable<'a> {
    pub(super) name: &'a str,
    pub(super) parameters: &'a [ast::Parameter],
    pub(super) return_type: Option<&'a ast::Type>,
    pub(super) body: Option<&'a ast::Block>,
    /// It is called on a receiver, its first parameter.
    pub(super) takes_receiver: bool,
    /// Its own type parameters, then its impl's.
    generics: [Option<&'a ast::Generics>; 2],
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
}

struct Members {
    parameters: Vec<String>,
    types: Vec<Type>,
}

pub(super) struct Index<'a> {
    pub(super) facts: Facts,
    members: FxHashMap<String, Members>,
    callables: FxHashMap<CallableIdentity, Callable<'a>>,
    methods: FxHashMap<String, FxHashMap<&'a str, Vec<Callable<'a>>>>,
    trait_methods: FxHashMap<&'a str, Vec<Callable<'a>>>,
    /// The types with a destructor, and whether a bound on one of its type
    /// parameters lets it use values of that type.
    destructors: FxHashMap<String, bool>,
    /// `const` globals in program order.
    pub(super) const_globals: Vec<&'a str>,
    resolved: &'a FxHashMap<CallSiteKey, ResolvedCallable>,
    consuming: &'a FxHashMap<MethodCallKey, bool>,
    holds: RefCell<FxHashMap<(String, Holds), bool>>,
    /// What each lambda's body keeps, by the lambda's type.
    kept: RefCell<FxHashMap<String, Vec<Kept>>>,
    owned: RefCell<FxHashMap<String, bool>>,
    /// The type parameters of the body being checked.
    type_parameters: RefCell<FxHashSet<String>>,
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
        let mut index = Index {
            facts,
            members,
            callables: FxHashMap::default(),
            methods: FxHashMap::default(),
            trait_methods: FxHashMap::default(),
            destructors: FxHashMap::default(),
            const_globals: Vec::new(),
            resolved,
            consuming,
            holds: RefCell::default(),
            kept: RefCell::default(),
            owned: RefCell::default(),
            type_parameters: RefCell::default(),
        };
        for item in &program.items {
            index.add_item(item);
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
                        generics: [function.generics.as_ref(), None],
                    });
            }
            ast::ItemKind::ExternFunction(function) => self.add_extern(function),
            ast::ItemKind::ExternBlock(block) => block.functions.iter().for_each(|function| self.add_extern(function)),
            ast::ItemKind::Impl(implementation) => {
                let owner = Type::from_ast(&implementation.self_type);
                let is_drop = implementation
                    .trait_ref
                    .as_ref()
                    .is_some_and(|implemented| implemented.path.last().is_some_and(|name| name.name == "Drop"));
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
                for member in &declaration.items {
                    let ast::TraitItemKind::Function(method) = member else { continue };
                    let takes_receiver =
                        method.parameters.first().is_some_and(|param| param.name.name == "self");
                    let callable = Callable {
                        name: &method.name.name,
                        parameters: &method.parameters,
                        return_type: method.return_type.as_ref(),
                        body: method.default_body.as_ref(),
                        takes_receiver,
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
        for parameter in generics.iter().flatten().flat_map(|generics| &generics.params) {
            if let ast::GenericParam::Type(parameter) = parameter {
                names.insert(parameter.name.name.clone());
            }
        }
    }

    /// Whether a value of `ty` stores a value of a type parameter's type.
    fn holds_type_parameter(&self, ty: &Type) -> bool {
        match ty {
            Type::Named { path, generics } if generics.is_empty() => {
                matches!(path.as_slice(), [name] if self.type_parameters.borrow().contains(name))
            }
            Type::Named { path, generics } => {
                let mapping = path.last().and_then(|name| self.members.get(name)).map(|members| {
                    let arguments = members.parameters.iter().cloned().zip(generics.iter().cloned());
                    (members, arguments.collect())
                });
                mapping.is_some_and(|(members, mapping)| {
                    members.types.iter().any(|member| {
                        !matches!(member, Type::Named { generics, .. } if !generics.is_empty())
                            && self.holds_type_parameter(&member.substitute(&mapping))
                    })
                })
            }
            Type::Array { element: inner, .. } | Type::Optional { inner } => self.holds_type_parameter(inner),
            Type::Tuple(items) => items.iter().any(|item| self.holds_type_parameter(item)),
            _ => false,
        }
    }

    fn add_extern(&mut self, function: &'a ast::ExternFunctionItem) {
        self.callables.entry(CallableIdentity::from_decl_span(function.name.span, false)).or_insert(Callable {
            name: &function.name.name,
            parameters: &function.signature.parameters,
            return_type: function.signature.return_type.as_ref(),
            body: None,
            takes_receiver: false,
            generics: [None, None],
        });
    }

    /// The function a plain call at `span` runs, when it is declared here.
    pub(super) fn function(&self, span: Span) -> Option<Callable<'a>> {
        let resolved = self.resolved.get(&site(span))?;
        self.callables.get(&resolved.identity).copied()
    }

    /// The method a call at `span` runs. The recorded callee can be the
    /// `into_iter` of a `for` loop over the call, and a generic body's bound
    /// methods have none, so the declarations of that name are next.
    pub(super) fn method(&self, span: Span, receiver: &Type, name: &str) -> Option<Callable<'a>> {
        if let Some(callable) = self.function(span).filter(|callable| callable.name == name) {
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
            .and_then(|overloads| overloads.first())
            .copied()
    }

    /// Whether the instance call at `span` takes its receiver by value.
    pub(super) fn consumes_receiver(&self, span: Span, method: &str) -> bool {
        self.consuming.get(&(site(span), method.to_string())).copied().unwrap_or(false)
    }

    /// Whether `name` is a struct, enum, or type parameter in scope.
    pub(super) fn is_type(&self, name: &str) -> bool {
        self.members.contains_key(name) || self.type_parameters.borrow().contains(name)
    }

    /// A value whose destruction or move ends its storage.
    ///
    /// A type parameter counts: some instance of the body owns memory.
    pub(super) fn is_owned(&self, ty: &Type) -> bool {
        if matches!(ty, Type::Primitive(_) | Type::Pointer { .. } | Type::Reference { .. } | Type::Slice { .. }) {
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
        callable.return_type.is_some_and(|ty| {
            self.holds(&Type::from_ast(ty), Holds::Declared, &mut FxHashSet::default())
        })
    }

    /// The captures of lambda type `ty`, each with the type it is kept as.
    pub(super) fn captures(&self, ty: &Type) -> Vec<(String, Type)> {
        closure_name(ty).and_then(|name| self.facts.struct_fields.get(name)).map_or_else(Vec::new, |info| {
            info.fields.iter().map(|(name, ty)| (name.clone(), Type::from_ast(ty))).collect()
        })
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

    fn collect_kept_parameters(&self, ty: &Type, found: &mut Vec<usize>, seen: &mut FxHashSet<String>) {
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
                self.member_types(name, generics).iter().for_each(|ty| self.collect_kept_parameters(ty, found, seen));
            }
            Type::Reference { inner, .. } | Type::Optional { inner } | Type::Array { element: inner, .. } => {
                self.collect_kept_parameters(inner, found, seen);
            }
            Type::Tuple(items) => items.iter().for_each(|ty| self.collect_kept_parameters(ty, found, seen)),
            _ => {}
        }
    }

    /// Whether `callable` may pass a view of its own locals as argument
    /// `position` of the function it is given as its parameter `operand`: the
    /// bound takes a reference there, as `Pred{bool(&Item)}` does.
    pub(super) fn lends_argument(&self, callable: Callable, operand: usize, position: usize) -> bool {
        let mut bounds: Vec<(String, Type)> = Vec::new();
        for generics in callable.generics.into_iter().flatten() {
            for parameter in &generics.params {
                if let ast::GenericParam::Type(parameter) = parameter {
                    collect_callable_bounds(&parameter.name.name, &parameter.bounds, &mut bounds);
                }
            }
            for predicate in generics.where_clause.iter().flat_map(|clause| &clause.predicates) {
                if let ast::WherePredicate::Type { bounded_type, bounds: written } = predicate {
                    collect_callable_bounds(&Type::from_ast(bounded_type).canonical_key(), written, &mut bounds);
                }
            }
        }
        let lends = |bound: &Type| {
            let Type::Function { params, .. } = bound else { return false };
            params.get(position).is_some_and(|ty| self.holds(ty, Holds::Declared, &mut FxHashSet::default()))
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
            Type::Array { element: inner, .. } | Type::Optional { inner } => self.destructor_reads(inner, seen),
            Type::Tuple(items) => items.iter().any(|item| self.destructor_reads(item, seen)),
            Type::Named { path, generics } => {
                let name = path.last().map(String::as_str).unwrap_or_default();
                self.destructors.get(name).is_some_and(|is_bounded| {
                    *is_bounded || self.holds(ty, Holds::Declared, &mut FxHashSet::default())
                }) || generics.iter().any(|ty| self.destructor_reads(ty, seen))
                    || self.member_types(name, generics).iter().any(|ty| self.destructor_reads(ty, seen))
            }
            _ => false,
        }
    }

    /// The types of the members of `name<generics>`.
    fn member_types(&self, name: &str, generics: &[Type]) -> Vec<Type> {
        self.members.get(name).map_or_else(Vec::new, |members| {
            let arguments = members.parameters.iter().cloned().zip(generics.iter().cloned()).collect();
            members.types.iter().map(|member| member.substitute(&arguments)).collect()
        })
    }

    fn holds(&self, ty: &Type, what: Holds, seen: &mut FxHashSet<String>) -> bool {
        match ty {
            Type::Slice { .. } => what != Holds::Mutable,
            Type::Reference { is_mutable, inner } => match what {
                Holds::View | Holds::Declared => true,
                Holds::Mutable => *is_mutable || self.holds(inner, what, seen),
                Holds::Slice => self.holds(inner, what, seen),
            },
            Type::Array { element: inner, .. } => self.holds(inner, what, seen),
            Type::Optional { inner } => what != Holds::Declared && self.holds(inner, what, seen),
            // A task holds what its launch was given.
            Type::Task(_) => what == Holds::View,
            Type::Tuple(items) => items.iter().any(|item| self.holds(item, what, seen)),
            Type::Named { path, generics } => {
                let Some(name) = path.last() else { return false };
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
                        let members = self.members.get(name).map_or(&[][..], |members| &members.types);
                        members.iter().any(|member| self.holds(member, what, seen))
                    } else {
                        self.member_types(name, generics).iter().any(|member| self.holds(member, what, seen))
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
        let arguments =
            parameters.unwrap_or_default().iter().cloned().zip(generics).collect();
        payload.iter().map(|ty| Type::from_ast(ty).substitute(&arguments)).collect()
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
        Type::Named { path, .. } => path.last().map(String::as_str).filter(|name| name.starts_with(LAMBDA_TYPE_PREFIX)),
        _ => None,
    }
}

/// A view of storage `ty` owns dies with the value: an array, a tuple or a
/// named owner such as a `Vec`. A `Slice` does not own what it points at.
pub(super) fn owns_storage(ty: &Type) -> bool {
    matches!(ty, Type::Array { .. } | Type::Tuple(_) | Type::Optional { .. })
        || matches!(ty, Type::Named { .. })
}

/// Adds each function type that `bounds` of the type parameter `name` hold.
fn collect_callable_bounds(name: &str, bounds: &[ast::TraitBound], found: &mut Vec<(String, Type)>) {
    let types = bounds.iter().flat_map(|bound| bound.trait_ref.generics.iter().flatten());
    found.extend(types.map(Type::from_ast).filter(|ty| matches!(ty, Type::Function { .. })).map(|ty| (name.to_string(), ty)));
}
