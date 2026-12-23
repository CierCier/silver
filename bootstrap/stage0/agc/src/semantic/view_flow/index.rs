//! What the view checker needs to know about the program outside one body:
//! which types can hold a view, and what each call resolves to.

use std::cell::RefCell;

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
    /// `const` globals in program order.
    pub(super) const_globals: Vec<&'a str>,
    resolved: &'a FxHashMap<CallSiteKey, ResolvedCallable>,
    consuming: &'a FxHashMap<MethodCallKey, bool>,
    holds: RefCell<FxHashMap<(String, Holds), bool>>,
    owned: RefCell<FxHashMap<String, bool>>,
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
            const_globals: Vec::new(),
            resolved,
            consuming,
            holds: RefCell::default(),
            owned: RefCell::default(),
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
                    });
            }
            ast::ItemKind::Impl(implementation) => {
                let owner = Type::from_ast(&implementation.self_type);
                for member in &implementation.items {
                    let ast::ImplItemKind::Function(method) = member else { continue };
                    let callable = Callable {
                        name: &method.name.name,
                        parameters: &method.parameters,
                        return_type: method.return_type.as_ref(),
                        body: Some(&method.body),
                        takes_receiver: method.method_kind != ast::MethodKind::Static,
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
                    self.trait_methods.entry(&method.name.name).or_default().push(Callable {
                        name: &method.name.name,
                        parameters: &method.parameters,
                        return_type: method.return_type.as_ref(),
                        body: method.default_body.as_ref(),
                        takes_receiver: true,
                    });
                }
            }
            _ => {}
        }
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

    /// Whether `name` is a struct or enum.
    pub(super) fn is_type(&self, name: &str) -> bool {
        self.members.contains_key(name)
    }

    /// A value whose destruction or move ends its storage.
    pub(super) fn is_owned(&self, ty: &Type) -> bool {
        if matches!(ty, Type::Primitive(_) | Type::Pointer { .. } | Type::Reference { .. } | Type::Slice { .. }) {
            return false;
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

    /// Whether a value of `ty` can hold a `Slice`, not only references. The
    /// borrow checker reports a reference that outlives its referent, so
    /// lifetimes are reported only for these. It does not follow a closure's
    /// captures, so a closure counts whenever it holds either.
    pub(super) fn holds_slice(&self, ty: &Type) -> bool {
        self.holds(ty, Holds::Slice, &mut FxHashSet::default())
            || (is_closure(ty) && self.carries(ty))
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
                    || self.members.get(name).is_some_and(|members| {
                        let arguments = members
                            .parameters
                            .iter()
                            .cloned()
                            .zip(generics.iter().cloned())
                            .collect();
                        members.types.iter().any(|member| {
                            if declared {
                                self.holds(member, what, seen)
                            } else {
                                self.holds(&member.substitute(&arguments), what, seen)
                            }
                        })
                    });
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

/// A closure's generated environment type.
fn is_closure(ty: &Type) -> bool {
    matches!(ty, Type::Named { path, .. }
        if path.last().is_some_and(|name| name.starts_with(LAMBDA_TYPE_PREFIX)))
}

/// A view of storage `ty` owns dies with the value: an array, a tuple or a
/// named owner such as a `Vec`. A `Slice` does not own what it points at.
pub(super) fn owns_storage(ty: &Type) -> bool {
    matches!(ty, Type::Array { .. } | Type::Tuple(_) | Type::Optional { .. })
        || matches!(ty, Type::Named { .. })
}
