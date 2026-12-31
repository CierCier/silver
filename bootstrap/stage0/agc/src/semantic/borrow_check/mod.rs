//! The borrow checker: follows what each value refers to along every path.
//!
//! A view is a value that points into storage it does not own: a `Slice`, a
//! reference, or any value holding one (a `SliceIter`, a struct field, an
//! `Optional` payload, a container element, a closure's capture). Each local
//! maps to its roots: the locals whose storage its value may view. Every
//! expression yields roots. Viewing a place (`a[:]`, `&a`, a method that
//! returns a view of its receiver) adds that place's local, and whatever
//! combines values (calls, literals, branches) unions its operands' roots,
//! since a function may hand back any view it is given. The walk rejects:
//!
//! - returning a view of a local;
//! - storing one where it outlives the local: a global, a static, a
//!   parameter's pointee, or a container behind one;
//! - keeping a view a parameter lends in a global or static;
//! - using a view after its owner was moved, dropped or went out of scope. A
//!   temporary lives like an unnamed local of its block, and a `defer` body
//!   runs when its block exits;
//! - writing through a shared reference, or through a view of one or of a
//!   `const`;
//! - using a view after its owner was borrowed mutably, assigned to or
//!   changed by a `&mut self` method, which may have moved what it points at;
//! - destroying a value whose destructor may read a view after its owner is
//!   gone.
//!
//! A conflict is reported once the older view is used again, not where it is
//! made. Using a view also uses the views in what it points at. A raw pointer
//! is the unchecked escape hatch, not a view.
//!
//! A lambda's body is checked before the function that makes it, and leaves a
//! list of the views it stores in its captures (`Kept`). The function applies
//! that where it makes, calls or passes on the lambda.

mod flows;
mod index;
mod state;
#[cfg(test)]
mod tests;

use std::rc::Rc;

use rustc_hash::FxHashMap;

use crate::diagnostics::messages as msg;
use crate::lexer::Span;
use crate::module_artifact::ModuleArtifact;
use crate::parser::ast;
use crate::semantic::LAMBDA_TYPE_PREFIX;
use crate::semantic::typeck::{CallSiteKey, MethodCallKey, ResolvedCallable};
use crate::types::Type;

pub use flows::Flow;
use flows::{Path, Step, writes_argument};
use index::{
    Callable, Field, Imported, Index, Kept, Source, closure_name, holds_task, owns_storage,
};
use state::{
    CALLER, CONST_GLOBAL, FIRST, GLOBAL, LAST, LoanId, READONLY, REFERENT, Root, Roots, SlotId,
    State, add_root, add_roots, is_marker, is_referent,
};

/// A use of a borrow, or of what it borrows, that the borrow rules forbid.
#[derive(Debug, Clone)]
pub struct BorrowError {
    pub message: String,
    pub span: Span,
    pub note_span: Option<Span>,
    pub note_message: Option<String>,
}

/// What checking a program found.
pub struct Checked {
    pub errors: Vec<BorrowError>,
    /// What calls of the published functions store, each function by name and
    /// signature.
    pub flows: Vec<(String, String, Vec<Flow>)>,
}

/// Checks the bodies of `items`. A generic body is checked once, as it is
/// written, so the monomorphs appended after it are not among them. For a
/// module, `published` is the file whose functions it exports.
pub fn check_program(
    program: &ast::Program,
    items: usize,
    imported_modules: &[ModuleArtifact],
    resolved: &FxHashMap<CallSiteKey, ResolvedCallable>,
    consuming: &FxHashMap<MethodCallKey, bool>,
    published: Option<u32>,
) -> Checked {
    let imported = Imported::collect(imported_modules);
    let index = Index::new(program, imported_modules, &imported, resolved, consuming);
    let mut errors = Vec::new();
    type Generics<'a> = [Option<&'a ast::Generics>];
    // A lambda's caller needs to know what its body keeps. An inner lambda
    // comes before the one around it.
    let is_lambda = |item: &&ast::Item| {
        matches!(&item.kind, ast::ItemKind::Impl(implementation)
            if closure_name(&Type::from_ast(&implementation.self_type)).is_some())
    };
    let (lambdas, others): (Vec<_>, Vec<_>) = program.items.iter().take(items).partition(is_lambda);
    let mut check = |generics: &Generics,
                     parameters: &[ast::Parameter],
                     returns: Option<&ast::Type>,
                     body: &ast::Block,
                     is_cast: bool| {
        index.enter_body(generics);
        errors.extend(Walker::new(&index, returns).check_body(parameters, body, is_cast));
    };
    for item in lambdas.into_iter().chain(others) {
        match &item.kind {
            ast::ItemKind::Function(function) => {
                check(
                    &[function.generics.as_ref()],
                    &function.parameters,
                    function.return_type.as_ref(),
                    &function.body,
                    false,
                );
            }
            ast::ItemKind::Impl(implementation) => {
                let generics = implementation.generics.as_ref();
                for member in &implementation.items {
                    match member {
                        ast::ImplItemKind::Function(method) => {
                            check(
                                &[generics, method.generics.as_ref()],
                                &method.parameters,
                                method.return_type.as_ref(),
                                &method.body,
                                false,
                            );
                        }
                        ast::ImplItemKind::Cast(cast) => {
                            check(
                                &[generics],
                                &cast.parameters,
                                Some(&cast.target_type),
                                &cast.body,
                                true,
                            );
                        }
                        ast::ImplItemKind::AssociatedType(_) => {}
                    }
                }
            }
            _ => {}
        }
    }
    let flows =
        published.map(|file| index.own_flows(&program.items[..items], file)).unwrap_or_default();
    Checked { errors, flows }
}

/// A local, a parameter or a temporary, or a field path of one (`w.r`). A
/// slot is never reused, so shadowing names distinct storage. A field slot
/// only holds views; its storage belongs to the local it is a field of.
#[derive(Clone)]
struct Slot {
    name: String,
    ty: Rc<Type>,
    is_const: bool,
    /// What a user-defined cast converts: the caller keeps the value.
    is_cast_operand: bool,
    /// A `static` local outlives the body like a global does.
    is_static: bool,
    /// The slot this is a field of, and the field's name.
    parent: Option<(SlotId, String)>,
    /// Holds a temporary until its block exits.
    temporary: bool,
    /// What a reference parameter points at: it outlives the body.
    lent: bool,
    /// See `REFERENT`.
    is_referent: bool,
}

impl Slot {
    fn local(name: &str, ty: Rc<Type>) -> Self {
        Slot {
            name: name.to_string(),
            ty,
            is_const: false,
            is_cast_operand: false,
            is_static: false,
            parent: None,
            temporary: false,
            lent: false,
            is_referent: false,
        }
    }
}

/// Where storage was borrowed.
#[derive(Clone, Copy, PartialEq, Eq)]
struct Loan {
    span: Span,
    is_mutable: bool,
    /// A call returned it, so it may view only a part of the borrowed place.
    is_partial: bool,
}

/// Why a holder's loans last until it goes away, used or not.
#[derive(Clone, Copy, PartialEq)]
enum Pin {
    /// The thread it stands for may use them at any time.
    Task,
    /// Its destructor unlocks the place it points into.
    Lock,
}

/// How a statement touches storage that may be borrowed.
#[derive(Clone, Copy, PartialEq)]
enum Access {
    /// Reads its value.
    Read,
    /// Takes a shared borrow of it.
    Share,
    /// Takes a mutable borrow of it.
    Borrow,
    Assign,
    /// Writes an element of it, which frees none of its storage.
    AssignElement,
    Move,
    Drop,
}

impl Access {
    /// The error for `name` borrowed as `loan` says, by a `pin`ned holder.
    fn conflict(self, name: &str, loan: Loan, pin: Option<Pin>) -> String {
        match (self, pin) {
            (Access::Read, _) => msg::cannot_use_mutably_borrowed(name),
            (Access::Share, _) => msg::cannot_borrow_as_shared_while_mutable(name),
            (Access::Borrow, _) if loan.is_mutable => {
                msg::cannot_borrow_as_mutable_more_than_once(name)
            }
            (Access::Borrow, _) => msg::cannot_borrow_as_mutable_while_shared(name),
            (Access::Assign | Access::AssignElement, _) => msg::cannot_assign_to_borrowed(name),
            (Access::Move, _) => msg::cannot_move_out_of_borrowed(name),
            (Access::Drop, Some(Pin::Lock)) => msg::cannot_drop_locked_owner(name),
            (Access::Drop, _) => msg::cannot_drop_task_borrowed(name),
        }
    }
}

/// An access that views taken before it do not survive.
struct Conflict {
    span: Span,
    message: String,
    loan: Loan,
}

/// Where a place's storage lives.
#[derive(Default)]
struct Place {
    /// The slots whose storage holds the place.
    roots: Vec<SlotId>,
    /// Storage the body does not own: a global, a static, or the pointee of
    /// a parameter.
    external: bool,
    /// The place lies behind a shared reference.
    readonly: bool,
    /// The place was reached through a reference, pointer or view.
    indirect: bool,
    /// The place is a global or a static, which outlives every call.
    global: bool,
    /// The place is storage a parameter lends (`self.items` for `&self`).
    lent: bool,
}

/// An enclosing loop: the joined states leaving it through `break` and
/// returning to its head through `continue`, and the scope depth outside it.
struct Loop {
    breaks: State,
    continues: State,
    depth: usize,
}

/// Identifies a node of the body for as long as it is borrowed.
type NodeId = usize;

fn node<T>(value: &T) -> NodeId {
    std::ptr::from_ref(value) as NodeId
}

struct Walker<'a> {
    index: &'a Index<'a>,
    returns: Type,
    slots: Vec<Slot>,
    /// The names in scope, innermost last, and where each scope starts.
    locals: Vec<(&'a str, SlotId)>,
    scopes: Vec<usize>,
    loops: Vec<Loop>,
    /// The slot a node declared, reused when a loop pass walks it again so
    /// loop states converge.
    declared: FxHashMap<NodeId, SlotId>,
    /// Live temporaries, and pending defers with the number of locals
    /// visible to them, by the scope depth that ends them.
    scope_temporaries: Vec<(usize, SlotId)>,
    scope_defers: Vec<(usize, &'a ast::Statement, usize)>,
    /// A place through a call's result (`v.as_slice()[0] = 1`) needs the
    /// roots its evaluation gave.
    call_roots: FxHashMap<NodeId, Roots>,
    /// See `retire`.
    tombstones: FxHashMap<SlotId, SlotId>,
    types: FxHashMap<NodeId, Rc<Type>>,
    /// What each reference parameter points at.
    pointees: FxHashMap<SlotId, SlotId>,
    /// The `REFERENT` slot of each local or field that is a `&mut`.
    referents: FxHashMap<SlotId, SlotId>,
    pins: FxHashMap<SlotId, Pin>,
    conflicts: Vec<Conflict>,
    /// The first is a placeholder for markers.
    loans: Vec<Loan>,
    errors: Vec<BorrowError>,
    /// In a lambda's body, what each capture and parameter views.
    sources: Vec<(SlotId, Source)>,
    kept: Vec<Kept>,
}

/// Where a flow's path leads.
struct Found {
    /// None while it is still a value that the callee was passed.
    places: Option<Vec<SlotId>>,
    /// It passed through storage whose parts are not told apart.
    is_coarse: bool,
}

impl Found {
    /// The places that a store there may write, `roots` being the operand's.
    fn places(
        self,
        walker: &Walker,
        state: &State,
        roots: &[Root],
        path: &Path,
        raw: bool,
    ) -> Vec<SlotId> {
        if !path.deep {
            return self.places.unwrap_or_default();
        }
        let mut targets = Vec::new();
        let mut reached = Roots::new();
        let is_mutable =
            |root: &Root| !root.is_marker() && walker.loans[root.loan as usize].is_mutable;
        match self.places {
            Some(places) => {
                for place in places {
                    targets.push(place);
                    walker.read_roots(state, place, &mut reached);
                }
            }
            None if raw => {
                for root in roots.iter().filter(|root| !root.is_marker()) {
                    targets.push(root.slot);
                    walker.read_roots(state, root.slot, &mut reached);
                }
            }
            None => reached = roots.to_vec(),
        }
        let mut all = Roots::new();
        walker.led_to(state, &reached, &mut all);
        targets.extend(all.iter().filter(|root| is_mutable(root)).map(|root| root.slot));
        targets.sort_unstable();
        targets.dedup();
        targets
    }

    /// The views read there, or those of its address if a borrow at `address`
    /// took that. A `raw` operand is no view itself, only what it points to may
    /// hold some.
    fn values(
        self,
        walker: &mut Walker,
        state: &State,
        roots: &[Root],
        path: &Path,
        raw: bool,
        address: Option<Span>,
    ) -> Roots {
        let address = address.filter(|_| !raw);
        let mut values = Roots::new();
        match self.places {
            None if raw => {
                for root in roots.iter().filter(|root| !root.is_marker()) {
                    walker.read_roots(state, root.slot, &mut values);
                }
            }
            None => values = roots.to_vec(),
            Some(places) => {
                for place in places {
                    if let Some(span) = address {
                        let loan = walker.loan(Loan { span, is_mutable: false, is_partial: true });
                        add_root(&mut values, Root { slot: place, loan });
                    }
                    if address.is_none() || path.deep {
                        // What `x` leads to, also where only `&x` is kept.
                        walker.read_roots(state, place, &mut values);
                    }
                }
            }
        }
        if path.deep || self.is_coarse {
            let direct = std::mem::take(&mut values);
            walker.led_to(state, &direct, &mut values);
        }
        values
    }
}

/// The value each named field of an initializer takes, when every entry
/// names its field: `{ .a = x, .b = y }`.
fn named_fields(value: &ast::Expression) -> Option<Vec<(&str, &ast::Expression)>> {
    match value.kind.as_ref() {
        ast::ExpressionKind::StructLiteral { fields, .. } => {
            Some(fields.iter().map(|field| (field.name.name.as_str(), &field.value)).collect())
        }
        ast::ExpressionKind::Initializer { items } if !items.is_empty() => items
            .iter()
            .map(|item| match item {
                ast::InitializerItem::Field { name, value } => Some((name.name.as_str(), value)),
                _ => None,
            })
            .collect(),
        _ => None,
    }
}

/// The place whose storage `expr` names, or None for a value.
fn is_place(expr: &ast::Expression) -> bool {
    matches!(
        expr.kind.as_ref(),
        ast::ExpressionKind::Identifier(_)
            | ast::ExpressionKind::FieldAccess { .. }
            | ast::ExpressionKind::Index { .. }
            | ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, .. }
    )
}

impl<'a> Walker<'a> {
    fn new(index: &'a Index<'a>, returns: Option<&ast::Type>) -> Self {
        Walker {
            index,
            returns: returns.map_or(Type::Unit, Type::from_ast),
            slots: Vec::new(),
            locals: Vec::new(),
            scopes: Vec::new(),
            loops: Vec::new(),
            declared: FxHashMap::default(),
            scope_temporaries: Vec::new(),
            scope_defers: Vec::new(),
            call_roots: FxHashMap::default(),
            tombstones: FxHashMap::default(),
            types: FxHashMap::default(),
            pointees: FxHashMap::default(),
            referents: FxHashMap::default(),
            conflicts: Vec::new(),
            pins: FxHashMap::default(),
            loans: vec![Loan { span: Span::default(), is_mutable: false, is_partial: false }],
            errors: Vec::new(),
            sources: Vec::new(),
            kept: Vec::new(),
        }
    }

    fn check_body(
        mut self,
        parameters: &'a [ast::Parameter],
        body: &'a ast::Block,
        is_cast: bool,
    ) -> Vec<BorrowError> {
        let mut state = State { reachable: true, ..State::default() };
        self.push_scope();
        let lambda = parameters.first().and_then(|environment| {
            let ty = Type::from_ast(&environment.param_type);
            closure_name(ty.strip_refs())
                .map(|name| (name.to_string(), self.index.captures(ty.strip_refs())))
        });
        for (position, parameter) in parameters.iter().enumerate() {
            let ty = Rc::new(Type::from_ast(&parameter.param_type));
            let slot = self.declare(&mut state, node(parameter), &parameter.name.name, ty.clone());
            self.slots[slot as usize].is_cast_operand = is_cast && self.index.is_owned(&ty);
            let lent = self.lend(&mut state, slot, &parameter.name.name, &ty, parameter.name.span);
            let Some((_, captures)) = &lambda else { continue };
            if position > 0 {
                self.sources.extend(lent.map(|lent| (lent, Source::Parameter(position - 1))));
                continue;
            }
            // Each capture lends its own storage, so the body tells them
            // apart as the function around it does.
            let environment = self.pointees.get(&slot).copied().unwrap_or(slot);
            for (name, ty) in captures {
                let field = self.field_slot(environment, name, Rc::new(ty.clone()));
                let lent = self.lend(&mut state, field, name, ty, parameter.name.span);
                self.sources.extend(lent.map(|lent| (lent, Source::Capture(name.clone()))));
            }
        }
        for statement in &body.statements {
            self.statement(&mut state, statement);
        }
        self.pop_scope(&mut state);
        if let Some((name, _)) = lambda {
            self.index.keep(&name, self.kept);
        }
        self.errors
    }

    /// Gives `slot`, a parameter or a lambda's capture of type `ty`, the views
    /// that the caller lends with it, and returns the storage they point into.
    fn lend(
        &mut self,
        state: &mut State,
        slot: SlotId,
        name: &str,
        ty: &Type,
        span: Span,
    ) -> Option<SlotId> {
        if !self.index.carries(ty) {
            return None;
        }
        let (viewed, is_mutable) = match ty {
            Type::Reference { inner, is_mutable } => (inner.as_ref(), *is_mutable),
            ty => (ty, false),
        };
        let pointee =
            self.new_slot(Slot { lent: true, ..Slot::local(name, Rc::new(viewed.clone())) });
        if matches!(ty, Type::Reference { .. }) {
            self.pointees.insert(slot, pointee);
        }
        let loan = self.loan(Loan { span, is_mutable, is_partial: false });
        state.add(slot, &[Root::marker(CALLER), Root { slot: pointee, loan }]);
        Some(pointee)
    }

    // ---- Types ------------------------------------------------------------

    fn ty(&mut self, expr: &ast::Expression) -> Rc<Type> {
        // The type checker calls `r` of `let r = &x;` a pointer; its slot
        // says otherwise.
        if let ast::ExpressionKind::Identifier(name) = expr.kind.as_ref()
            && let Some(slot) = self.lookup(&name.name)
            && matches!(*self.slot(slot).ty, Type::Reference { .. })
        {
            return self.slot(slot).ty.clone();
        }
        let id = node(expr);
        if let Some(known) = self.types.get(&id) {
            return known.clone();
        }
        let mut ty = expr.ty.get().map_or(Type::Unknown, |ty| Type::from_ast(&ty));
        if !matches!(expr.kind.as_ref(), ast::ExpressionKind::Reference { .. }) {
            ty = self.as_borrow(ty, expr);
        }
        let ty = Rc::new(ty);
        self.types.insert(id, ty.clone());
        ty
    }

    /// `ty`, or the reference `value` is when the type checker inferred the
    /// raw pointer `ty` for it.
    fn as_borrow(&mut self, ty: Type, value: &ast::Expression) -> Type {
        match ty {
            Type::Pointer { inner, .. } if let Some(is_mutable) = self.borrows(value) => {
                Type::Reference { is_mutable, inner }
            }
            ty => ty,
        }
    }

    /// Whether pointer `value` is a borrow, and if so a mutable one: `&x`, or
    /// a call that takes one as its type parameter and returns that type.
    fn borrows(&mut self, value: &ast::Expression) -> Option<bool> {
        match value.kind.as_ref() {
            ast::ExpressionKind::Reference { is_mutable, .. } => Some(*is_mutable),
            ast::ExpressionKind::Identifier(name) => {
                let slot = self.lookup(&name.name)?;
                let Type::Reference { is_mutable, .. } = *self.slot(slot).ty else { return None };
                Some(is_mutable)
            }
            ast::ExpressionKind::Call { arguments, .. } => {
                let returns = self.index.function(value)?.return_type?;
                let is_raw = matches!(returns.kind.as_ref(), ast::TypeKind::Pointer(_));
                arguments.iter().filter(|_| !is_raw).find_map(|argument| self.borrows(argument))
            }
            _ => None,
        }
    }

    fn carries(&mut self, expr: &ast::Expression) -> bool {
        let ty = self.ty(expr);
        self.index.carries(&ty)
    }

    fn loan(&mut self, loan: Loan) -> LoanId {
        let known = self.loans.iter().position(|known| *known == loan);
        known.unwrap_or_else(|| {
            self.loans.push(loan);
            self.loans.len() - 1
        }) as LoanId
    }

    // ---- Locals -----------------------------------------------------------

    fn lookup(&self, name: &str) -> Option<SlotId> {
        self.locals.iter().rev().find(|(known, _)| *known == name).map(|(_, slot)| *slot)
    }

    fn slot(&self, slot: SlotId) -> &Slot {
        &self.slots[(slot & !REFERENT) as usize]
    }

    fn new_slot(&mut self, slot: Slot) -> SlotId {
        let flag = if slot.is_referent { REFERENT } else { 0 };
        self.slots.push(slot);
        (self.slots.len() - 1) as SlotId | flag
    }

    fn declare(&mut self, state: &mut State, key: NodeId, name: &'a str, ty: Rc<Type>) -> SlotId {
        let slot = match self.declared.get(&key) {
            Some(slot) => *slot,
            None => {
                let slot = self.new_slot(Slot::local(name, ty));
                self.declared.insert(key, slot);
                slot
            }
        };
        self.forget_tree(state, slot);
        self.revive_tree(state, slot, false);
        self.locals.push((name, slot));
        slot
    }

    /// The unnamed local holding `expr`'s value until its block exits.
    fn temporary(&mut self, state: &mut State, expr: &ast::Expression) -> SlotId {
        let key = node(expr);
        let slot = match self.declared.get(&key) {
            Some(slot) => *slot,
            None => {
                let ty = self.ty(expr);
                let slot = self.new_slot(Slot { temporary: true, ..Slot::local("", ty) });
                self.declared.insert(key, slot);
                slot
            }
        };
        state.dead.remove(&slot);
        let scoped = (self.scopes.len(), slot);
        if !self.scope_temporaries.contains(&scoped) {
            self.scope_temporaries.push(scoped);
        }
        slot
    }

    /// The slots of the fields of `slot`. What a reference refers to is none.
    fn children(&self, slot: SlotId) -> Vec<SlotId> {
        let flag = slot & REFERENT;
        (0..self.slots.len() as SlotId)
            .map(|child| child | flag)
            .filter(|child| {
                let child = self.slot(*child);
                child.is_referent == (flag != 0)
                    && matches!(&child.parent, Some((parent, _)) if *parent == slot)
            })
            .collect()
    }

    /// `slot` and the slots it is a field of, innermost first. What a
    /// reference refers to comes before the reference.
    fn enclosing(&self, slot: SlotId) -> impl Iterator<Item = SlotId> + '_ {
        std::iter::successors(Some(slot).filter(|slot| *slot < CONST_GLOBAL), |slot| {
            self.slot(*slot).parent.as_ref().map(|(parent, _)| *parent)
        })
    }

    /// The slot for `field` of `parent`, made on first use, so `w.r = p` can
    /// replace only what `w.r` held.
    fn field_slot(&mut self, parent: SlotId, field: &str, ty: Rc<Type>) -> SlotId {
        let existing = self
            .children(parent)
            .into_iter()
            .find(|child| matches!(&self.slot(*child).parent, Some((_, name)) if name == field));
        existing.unwrap_or_else(|| {
            let parent_slot = self.slot(parent);
            // The declared type: `&x` stored in it has a pointer's.
            let ty = self.index.member(parent_slot.ty.strip_refs(), field).map_or(ty, Rc::new);
            let field = Slot {
                parent: Some((parent, field.to_string())),
                lent: parent_slot.lent,
                is_referent: parent_slot.is_referent,
                ..Slot::local(&parent_slot.name, ty)
            };
            self.new_slot(field)
        })
    }

    /// The slot holding the views stored in `expr` when it names a local or
    /// a field path of one.
    fn holder(&mut self, expr: &ast::Expression) -> Option<SlotId> {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Identifier(name) => {
                self.lookup(&name.name).filter(|slot| !self.slot(*slot).is_static)
            }
            ast::ExpressionKind::FieldAccess { object, field } => {
                let parent = match self.environment(object) {
                    Some(environment) => environment,
                    None if matches!(
                        *self.ty(object),
                        Type::Pointer { .. } | Type::Reference { .. }
                    ) =>
                    {
                        return None;
                    }
                    None => self.holder(object)?,
                };
                let ty = self.ty(expr);
                Some(self.field_slot(parent, &field.name, ty))
            }
            _ => None,
        }
    }

    /// The storage of a lambda's captures when `expr` names the reference to
    /// them that its body gets.
    fn environment(&self, expr: &ast::Expression) -> Option<SlotId> {
        let ast::ExpressionKind::Identifier(name) = expr.kind.as_ref() else { return None };
        let pointee = *self.pointees.get(&self.lookup(&name.name)?)?;
        closure_name(&self.slot(pointee).ty).map(|_| pointee)
    }

    /// The marker for global `name`'s storage when it is `const`.
    fn const_global(&self, name: &str) -> Option<SlotId> {
        let position = self.index.const_globals.iter().position(|known| *known == name)?;
        Some(CONST_GLOBAL + position as SlotId)
    }

    /// The error for a write to root `slot`, if that is, or is part of, a
    /// `const`, which `message` gets the name of, or the operand of a cast.
    fn unwritable(&self, slot: SlotId, message: impl Fn(&str) -> String) -> Option<String> {
        if is_referent(slot) {
            return None;
        }
        if is_marker(slot) {
            let position = (slot - CONST_GLOBAL) as usize;
            return self.index.const_globals.get(position).map(|name| message(name));
        }
        if let Some(operand) = self.enclosing(slot).find(|slot| self.slot(*slot).is_cast_operand) {
            return Some(msg::cannot_write_cast_operand(&self.slot(operand).name));
        }
        self.enclosing(slot)
            .any(|slot| self.slot(slot).is_const)
            .then(|| message(&self.slot(slot).name))
    }

    // ---- Storage ----------------------------------------------------------

    /// Forgets every root of `holder` and its fields. What was taken through a
    /// reference there goes on without it.
    fn forget_tree(&self, state: &mut State, holder: SlotId) {
        state.forget(holder);
        self.detach(state, holder);
        for child in self.children(holder) {
            self.forget_tree(state, child);
        }
    }

    /// Forgets that views were taken through the reference in `slot`, which now
    /// refers to something else.
    fn detach(&self, state: &mut State, slot: SlotId) {
        if let Some(referent) = self.referents.get(&slot) {
            state
                .edges
                .retain(|(_, root)| !self.enclosing(root.slot).any(|slot| slot == *referent));
        }
    }

    /// `detach` for `slot` and its fields.
    fn detach_tree(&self, state: &mut State, slot: SlotId) {
        self.detach(state, slot);
        for child in self.children(slot) {
            self.detach_tree(state, child);
        }
    }

    /// Records that `holder` holds `roots`. One that was taken through a
    /// reference in `holder` replaces that reference (`r = &mut r.next`).
    fn add_views(&self, state: &mut State, holder: SlotId, roots: &[Root]) {
        let is_replaced = |root: &Root| {
            is_referent(root.slot) && self.enclosing(root.slot).any(|slot| slot == holder)
        };
        let roots: Roots = roots.iter().filter(|root| !is_replaced(root)).copied().collect();
        state.add(holder, &roots);
    }

    /// Marks `slot` and its fields live again: storage written whole. Views
    /// of the storage they held before stay dead when it `ended`.
    fn revive_tree(&mut self, state: &mut State, slot: SlotId, ended: bool) {
        let ended = ended || state.dead.contains(&slot);
        if ended {
            self.retire(state, slot);
        }
        state.dead.remove(&slot);
        for child in self.children(slot) {
            self.revive_tree(state, child, ended);
        }
    }

    /// Moves every view of `slot`'s current storage onto its tombstone, a
    /// slot that is always dead, so new storage written to `slot` does not
    /// revive views of the old (`s = v.as_slice(); v.drop(); v = ...;`).
    fn retire(&mut self, state: &mut State, slot: SlotId) {
        let viewers: Vec<(SlotId, Root)> =
            state.edges.iter().filter(|(_, root)| root.slot == slot).copied().collect();
        if viewers.is_empty() {
            return;
        }
        let tombstone = self.tombstone(state, slot);
        for (viewer, root) in viewers {
            state.edges.remove(&(viewer, root));
            state.edges.insert((viewer, Root { slot: tombstone, ..root }));
        }
    }

    /// The tombstone of `slot`, dead on this path. One per slot keeps loop
    /// states converging.
    fn tombstone(&mut self, state: &mut State, slot: SlotId) -> SlotId {
        let tombstone = match self.tombstones.get(&slot) {
            Some(tombstone) => *tombstone,
            None => {
                let stone = Slot { parent: None, is_static: false, ..self.slot(slot).clone() };
                let tombstone = self.new_slot(stone);
                self.tombstones.insert(slot, tombstone);
                tombstone
            }
        };
        state.dead.insert(tombstone);
        tombstone
    }

    /// Marks the owner `expr` names as moved, when it is a local or a field
    /// path of one that owns its storage.
    fn end_storage(&mut self, state: &mut State, expr: &ast::Expression, how: Access) {
        if let Some(slot) = self.holder(expr)
            && self.index.is_owned(&self.slot(slot).ty)
        {
            self.access(state, expr, expr.span, how);
            // A move can lead to where it is destroyed.
            self.run_destructor(state, slot);
            if how == Access::Drop {
                self.check_destructor(state, slot);
            }
            state.dead.insert(slot);
        }
    }

    // ---- Diagnostics ------------------------------------------------------

    fn report(&mut self, span: Span, message: String) {
        if !self.errors.iter().any(|error| error.span == span) {
            self.errors.push(BorrowError { message, span, note_span: None, note_message: None });
        }
    }

    /// Reports the access that made a view `holder` holds stale, now that the
    /// view is used again. What it views may hold views too (`&h`, or a lambda
    /// that captured `h`), and a use reaches those as well.
    fn check_fresh(&mut self, state: &State, holder: SlotId) {
        if state.stale.is_empty() {
            return;
        }
        // Each slot comes with whether its fields are reached: a field reads
        // what was stored whole into its parents, not its siblings.
        let mut reached = vec![(holder, true)];
        let mut next = 0;
        let mut found = None;
        while let Some((slot, whole)) = reached.get(next).copied() {
            next += 1;
            found = state.stale.range((slot, FIRST, 0)..=(slot, LAST, usize::MAX)).next();
            if found.is_some() {
                break;
            }
            let fields = if whole { self.children(slot) } else { Vec::new() };
            let parent = self.enclosing(slot).nth(1);
            let viewed = state
                .roots_of(slot)
                .map(|root| root.slot)
                .filter(|slot| !is_marker(*slot) && self.index.carries(&self.slot(*slot).ty));
            let more = fields
                .into_iter()
                .chain(viewed)
                .map(|slot| (slot, true))
                .chain(parent.map(|slot| (slot, false)));
            for entry in more {
                if !reached.contains(&entry) {
                    reached.push(entry);
                }
            }
        }
        let Some(&(.., conflict)) = found else {
            return;
        };
        let Conflict { span, message, loan } = &self.conflicts[conflict];
        let kind = if loan.is_mutable { "mutable" } else { "shared" };
        self.report_loan(*span, message.clone(), *loan, msg::note_previous_borrow_here(kind));
    }

    fn report_loan(&mut self, span: Span, message: String, loan: Loan, note: String) {
        if !self.errors.iter().any(|error| error.span == span) {
            self.errors.push(BorrowError {
                message,
                span,
                note_span: (loan.span != Span::default()).then_some(loan.span),
                note_message: (loan.span != Span::default()).then_some(note),
            });
        }
    }

    /// The storage that `expr` names: a local, a field path of one, or what a
    /// reference there refers to.
    fn named_storage(&mut self, state: &State, expr: &ast::Expression) -> Option<SlotId> {
        let slot = self.named_place(state, expr)?;
        Some(self.referent(state, slot))
    }

    /// Like `named_storage`, but the reference itself where `expr` is one.
    fn named_place(&mut self, state: &State, expr: &ast::Expression) -> Option<SlotId> {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Identifier(name) => self.lookup(&name.name),
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, operand }
                if matches!(*self.ty(operand), Type::Reference { .. }) =>
            {
                self.named_storage(state, operand)
            }
            ast::ExpressionKind::FieldAccess { object, field } => {
                let parent = self.named_storage(state, object)?;
                let ty = self.ty(expr);
                Some(self.field_slot(parent, &field.name, ty))
            }
            _ => None,
        }
    }

    /// `slot`, or what it refers to if it is a `&mut`, or a parameter that still
    /// points where the caller made it. Nothing changes what a `&` refers to
    /// while it is in use, so a use of one is only a use of itself.
    fn referent(&mut self, state: &State, slot: SlotId) -> SlotId {
        let ty = self.slot(slot).ty.clone();
        let Type::Reference { inner, is_mutable } = ty.as_ref() else { return slot };
        if let Some(pointee) = self.pointees.get(&slot)
            && state.roots_of(slot).any(|root| root.slot == *pointee)
        {
            return *pointee;
        }
        if !is_mutable {
            return slot;
        }
        if let Some(referent) = self.referents.get(&slot) {
            return *referent;
        }
        let referent = self.new_slot(Slot {
            parent: Some((slot, "*".to_string())),
            is_referent: true,
            ..Slot::local(&self.slot(slot).name, Rc::new((**inner).clone()))
        });
        self.referents.insert(slot, referent);
        referent
    }

    /// Whether `expr` is a place that holds a `&mut`, so that using its value
    /// lends what the reference refers to.
    fn is_mutable_reference(&mut self, expr: &ast::Expression) -> bool {
        is_place(expr) && matches!(*self.ty(expr), Type::Reference { is_mutable: true, .. })
    }

    /// Appends what taking the value of `expr`, a `&mut` that lives in a local,
    /// borrows on top of what the reference views.
    fn reborrow(
        &mut self,
        state: &State,
        expr: &ast::Expression,
        is_mutable: bool,
        out: &mut Roots,
    ) {
        if self.is_mutable_reference(expr)
            && let Some(slot) = self.named_storage(state, expr).filter(|slot| is_referent(*slot))
        {
            let loan = self.loan(Loan { span: expr.span, is_mutable, is_partial: false });
            add_root(out, Root { slot, loan });
        }
    }

    /// Records an access at `span` to what `expr` names. The views it does
    /// not agree with turn stale, and conflict once they are used again; a
    /// task's or a lock guard's conflict now.
    fn access(&mut self, state: &mut State, expr: &ast::Expression, span: Span, access: Access) {
        // Assigning a reference leaves what it referred to alone.
        let is_repointed =
            access == Access::Assign && matches!(*self.ty(expr), Type::Reference { .. });
        let named = if is_repointed {
            self.named_place(state, expr)
        } else {
            self.named_storage(state, expr)
        };
        let Some(storage) = named else {
            return;
        };
        let shares = matches!(access, Access::Read | Access::Share);
        // Changing a plain field frees nothing a partial view may point at.
        let is_plain = access == Access::Assign && !self.index.is_owned(&self.slot(storage).ty);
        let views: Vec<(SlotId, Root)> = state
            .edges
            .iter()
            .copied()
            .filter(|(holder, root)| {
                root.is_borrow()
                    && (!shares || self.loans[root.loan as usize].is_mutable)
                    && !(access == Access::Assign && self.is_behind_reference(root.slot, storage))
                    && !(is_plain
                        && root.slot != storage
                        && self.loans[root.loan as usize].is_partial)
                    && self.pointees.get(holder) != Some(&root.slot)
                    && (self.enclosing(root.slot).any(|slot| slot == storage)
                        || self.enclosing(storage).any(|slot| slot == root.slot))
            })
            .collect();
        for (holder, root) in views {
            let loan = self.loans[root.loan as usize];
            let pin = self.pins.get(&holder).copied().filter(|_| {
                !state.dead.contains(&holder) && self.locals.iter().any(|(_, slot)| *slot == holder)
            });
            let mut message = access.conflict(&place_name(expr), loan, pin);
            if let Some(pin) = pin {
                let note = match pin {
                    Pin::Lock => msg::NOTE_LOCKED_HERE,
                    Pin::Task => msg::NOTE_TASK_BORROW_HERE,
                };
                if pin == Pin::Task && !matches!(access, Access::Drop | Access::Move) {
                    message.push_str(&msg::thread_share_help(&self.path(root.slot)));
                }
                self.report_loan(span, message, loan, note.to_string());
                if matches!(access, Access::Drop | Access::Move) {
                    // Reported here: the holder's later use is the same mistake.
                    state.edges.remove(&(holder, root));
                }
            } else if match access {
                // The new owner can use the reference that the view came through.
                Access::Move => self.is_behind_reference(root.slot, storage),
                Access::Drop | Access::AssignElement => false,
                _ => true,
            } {
                let known = self
                    .conflicts
                    .iter()
                    .position(|conflict| conflict.span == span && conflict.loan == loan);
                let conflict = known.unwrap_or_else(|| {
                    self.conflicts.push(Conflict { span, message, loan });
                    self.conflicts.len() - 1
                });
                state.stale.insert((holder, root, conflict));
            }
        }
    }

    /// Whether `slot` is reached through a reference that is stored in `storage`.
    fn is_behind_reference(&self, slot: SlotId, storage: SlotId) -> bool {
        let mut is_behind = false;
        for slot in self.enclosing(slot) {
            if slot == storage {
                return is_behind;
            }
            is_behind |= is_referent(slot)
                && matches!(&self.slot(slot).parent, Some((parent, _)) if self.referents.get(parent) == Some(&slot));
        }
        false
    }

    /// The source name of `slot`: `x` or `self.items`.
    fn path(&self, slot: SlotId) -> String {
        match &self.slot(slot).parent {
            Some((parent, field)) => format!("{}.{field}", self.path(*parent)),
            None => self.slot(slot).name.clone(),
        }
    }

    /// Reports storing a view of `slot` where it outlives it.
    fn report_escape(&mut self, span: Span, slot: SlotId) {
        let message = if slot == CALLER {
            msg::VIEW_OF_PARAMETER_KEPT.to_string()
        } else if self.slot(slot).temporary {
            msg::VIEW_OF_TEMPORARY_ESCAPES.to_string()
        } else {
            msg::view_escapes_local(&self.slot(slot).name)
        };
        self.report(span, message);
    }

    /// Whether `slot` dies with the body: a local or a temporary.
    fn is_local(&self, slot: SlotId) -> bool {
        !is_marker(slot) && !self.slot(slot).is_static && !self.slot(slot).lent
    }

    fn first_local(&self, roots: &[Root]) -> Option<SlotId> {
        roots.iter().map(|root| root.slot).find(|slot| self.is_local(*slot))
    }

    /// The first of `roots` that is dead on this path. A field dies with the
    /// local it is a field of. A root that itself holds views (`&s` for a
    /// `Slice` local `s`) is read through, so its roots count too.
    fn first_dead(&self, state: &State, roots: &[Root]) -> Option<SlotId> {
        let mut seen = roots.to_vec();
        let mut next = 0;
        while let Some(root) = seen.get(next).copied() {
            next += 1;
            if root.is_marker() {
                continue;
            }
            if let Some(dead) = self.enclosing(root.slot).find(|slot| state.dead.contains(slot)) {
                return Some(dead);
            }
            self.holder_roots(state, root.slot, &mut seen);
        }
        None
    }

    /// Reports reading a view of type `ty` whose owner is gone.
    fn check_live(&mut self, state: &State, roots: &[Root], ty: &Type, span: Span) {
        if roots.is_empty() || !self.index.carries(ty) {
            return;
        }
        let expired = roots
            .iter()
            .find_map(|root| self.first_dead(state, &[*root]).map(|dead| (dead, root.loan)));
        let Some((dead, loan)) = expired else {
            return;
        };
        let in_scope = self.locals.iter().any(|(_, slot)| *slot == dead);
        let message = if self.slot(dead).temporary {
            msg::VIEW_OUTLIVES_TEMPORARY.to_string()
        } else if !in_scope && !self.index.holds_slice(ty) {
            msg::REFERENCE_ESCAPES_SCOPE.to_string()
        } else {
            msg::view_outlives_owner(&self.slot(dead).name)
        };
        let loan = self.loans[loan as usize];
        self.report_loan(span, message, loan, msg::NOTE_BORROWED_HERE.to_string());
    }

    /// Applies what the destructor of `slot` stores in the places that the value
    /// leads to: anything it holds, if it stores any.
    fn run_destructor(&mut self, state: &mut State, slot: SlotId) {
        let ty = self.slot(slot).ty.clone();
        if state.dead.contains(&slot)
            || !self.index.holds_mutable(&ty)
            || !self.index.destructor_stores(&ty)
        {
            return;
        }
        let mut held = Roots::new();
        self.read_roots(state, slot, &mut held);
        // Leaving a scope has no place of its own to report.
        let mut borrowed = held.iter().map(|root| self.loans[root.loan as usize].span);
        let span = borrowed.rfind(|span| *span != Span::default()).unwrap_or_default();
        let any = Path { parameter: 0, steps: Vec::new(), deep: true };
        let flow = Flow { target: any.clone(), source: any, is_address: false, is_called: false };
        self.run_flows(state, &[flow], &[held], &[(*ty).clone()], span);
    }

    /// Reports destroying `slot` when its destructor may read a view whose
    /// owner is gone, at the borrow that gave the view.
    fn check_destructor(&mut self, state: &State, slot: SlotId) {
        let ty = self.slot(slot).ty.clone();
        if state.dead.contains(&slot) || !self.index.destructor_reads_views(&ty) {
            return;
        }
        let mut roots = Roots::new();
        self.holder_roots(state, slot, &mut roots);
        for root in roots {
            if self.first_dead(state, &[root]).is_some() {
                let span = self.loans[root.loan as usize].span;
                self.report(span, msg::destructor_reads_expired_view(&self.path(slot)));
            }
        }
    }

    /// Reports writing to `expr`, or borrowing it mutably, through a shared
    /// reference or where it is `const`.
    fn check_writable(&mut self, state: &mut State, expr: &'a ast::Expression, span: Span) {
        let place = self.place(state, expr);
        if place.readonly {
            self.report(span, msg::CANNOT_WRITE_THROUGH_SHARED.to_string());
        } else if let Some(message) = place
            .roots
            .iter()
            .find_map(|root| self.unwritable(*root, msg::cannot_write_const_through_view))
        {
            self.report(span, message);
        }
    }

    /// Whether raw pointer `value` is `&local`, as written or through a call
    /// that may return it. A pointer kept in a variable is unchecked.
    fn is_local_address(&mut self, state: &mut State, value: &'a ast::Expression) -> bool {
        match value.kind.as_ref() {
            ast::ExpressionKind::Reference { expression, .. } => {
                let place = self.place(state, expression);
                !place.indirect && place.roots.iter().any(|slot| self.is_local(*slot))
            }
            ast::ExpressionKind::Ternary { then_expr, else_expr, .. } => {
                self.is_local_address(state, then_expr) || self.is_local_address(state, else_expr)
            }
            ast::ExpressionKind::Call { arguments, .. } => {
                let Some(callable) = self.index.function(value) else { return false };
                let returned = callable.return_type.map(Type::from_ast);
                let is_untyped = matches!(&returned, Some(Type::Pointer { inner, .. }) if crate::types::is_void(inner));
                let sources = self.returned_parameters(callable, 0);
                arguments.iter().zip(callable.parameters).enumerate().any(
                    |(position, (argument, parameter))| {
                        // `i64*` from an `i64**` parameter is what it points at;
                        // a `void*` can be any address.
                        let is_loaded = !is_untyped
                            && matches!(Type::from_ast(&parameter.param_type),
                            Type::Pointer { inner, .. } if returned.as_ref() == Some(&*inner));
                        !is_loaded
                            && sources.as_ref().is_none_or(|sources| sources.contains(&position))
                            && self.is_local_address(state, argument)
                    },
                )
            }
            _ => false,
        }
    }

    /// Reports a `&mut self` call that writes where it may not: a `const`,
    /// the pointee of a shared reference, or elements a view lends from
    /// either.
    fn check_mutable_receiver(
        &mut self,
        state: &mut State,
        receiver: &'a ast::Expression,
        method: &str,
    ) {
        // `a[:].reverse()` runs on `a`.
        let owner = match receiver.kind.as_ref() {
            ast::ExpressionKind::Slice { object, start: None, end: None, .. } => object,
            _ => receiver,
        };
        let ty = self.ty(receiver);
        if is_place(owner) && owns_storage(&self.ty(owner)) {
            let place = self.place(state, owner);
            if place.readonly {
                self.report(receiver.span, msg::CANNOT_WRITE_THROUGH_SHARED.to_string());
            } else if let Some(message) = place.roots.iter().find_map(|root| {
                self.unwritable(*root, |name| {
                    if place.indirect {
                        msg::cannot_write_const_through_view(name)
                    } else {
                        msg::cannot_mutate_const_receiver(method, name)
                    }
                })
            }) {
                self.report(receiver.span, message);
            }
            return;
        }
        let mut roots = Roots::new();
        match *ty {
            Type::Pointer { .. } => return,
            Type::Reference { is_mutable: false, .. } => roots.push(Root::marker(READONLY)),
            _ => self.value_roots(state, receiver, &mut roots),
        }
        for root in roots {
            if root.slot == READONLY {
                return self.report(receiver.span, msg::CANNOT_WRITE_THROUGH_SHARED.to_string());
            }
            if let Some(message) = self.unwritable(root.slot, msg::cannot_write_const_through_view)
            {
                return self.report(receiver.span, message);
            }
        }
    }

    // ---- Roots and places -------------------------------------------------

    /// Appends the roots `holder` and its fields have on this path.
    fn holder_roots(&self, state: &State, holder: SlotId, out: &mut Roots) {
        state.roots_of(holder).for_each(|root| add_root(out, root));
        for child in self.children(holder) {
            self.holder_roots(state, child, out);
        }
    }

    /// The roots a read of `slot` sees: its own views and its fields', plus
    /// those stored whole into each enclosing slot (`h = make()` may fill
    /// any field), but not its siblings'.
    fn read_roots(&self, state: &State, slot: SlotId, out: &mut Roots) {
        self.holder_roots(state, slot, out);
        for enclosing in self.enclosing(slot).skip(1) {
            state.roots_of(enclosing).for_each(|root| add_root(out, root));
        }
    }

    /// Where `expr` lives. It reads no state but the roots of the views it
    /// passes through; evaluation has already walked its subscripts.
    fn place(&mut self, state: &mut State, expr: &'a ast::Expression) -> Place {
        let mut place = Place::default();
        let (base, dereferences, indexes) = match expr.kind.as_ref() {
            ast::ExpressionKind::Identifier(name) => {
                match self.lookup(&name.name) {
                    Some(slot) if !self.slot(slot).is_static => place.roots.push(slot),
                    local => {
                        place.external = true;
                        place.global = true;
                        // A `const` is external storage that is never written.
                        let constant = match local {
                            Some(slot) => Some(slot).filter(|slot| self.slot(*slot).is_const),
                            None => self.const_global(&name.name),
                        };
                        place.roots.extend(constant);
                    }
                }
                return place;
            }
            ast::ExpressionKind::FieldAccess { object, .. } => (object, false, false),
            ast::ExpressionKind::Index { object, .. } => (object, false, true),
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
                (operand, true, false)
            }
            _ => {
                place.roots.push(self.temporary(state, expr));
                return place;
            }
        };
        let base_ty = self.ty(base);
        let through = dereferences
            || matches!(*base_ty, Type::Pointer { .. } | Type::Reference { .. })
            || (indexes && !owns_storage(&base_ty));
        if !through {
            // A field of a local is its own root, so dropping `b.items` ends
            // only the views of `b.items`.
            if !indexes && let Some(field) = self.holder(expr) {
                place.roots.push(field);
                return place;
            }
            let mut place = self.place(state, base);
            for root in &mut place.roots {
                *root = self.field_of_root(*root, &base_ty, expr);
            }
            return place;
        }
        place.indirect = true;
        place.readonly = matches!(*base_ty, Type::Reference { is_mutable: false, .. });
        let mut roots = Roots::new();
        self.value_roots(state, base, &mut roots);
        // A `&mut` to a place that holds a `&T` can still write that place.
        let holds_views = matches!(&*base_ty, Type::Reference { is_mutable: true, inner } if self.index.carries(inner));
        for root in roots {
            match root.slot {
                READONLY => place.readonly |= !holds_views,
                CALLER => (place.external, place.lent) = (true, true),
                GLOBAL => (place.external, place.global) = (true, true),
                root => {
                    if !is_marker(root) && self.slot(root).lent {
                        (place.external, place.lent) = (true, true);
                    }
                    place.roots.push(self.field_of_root(root, base_ty.strip_refs(), expr));
                }
            }
        }
        place.external |= place.roots.iter().all(|root| is_referent(*root));
        place
    }

    /// `root`, or its field when `expr` reads one of a `base` that `root`
    /// is: `self.items` is apart from `self.count`.
    fn field_of_root(&mut self, root: SlotId, base: &Type, expr: &ast::Expression) -> SlotId {
        match expr.kind.as_ref() {
            ast::ExpressionKind::FieldAccess { field, .. }
                if root < CONST_GLOBAL && self.slot(root).ty.as_ref() == base =>
            {
                let ty = self.ty(expr);
                self.field_slot(root, &field.name, ty)
            }
            _ => root,
        }
    }

    /// Appends the roots of a view of place `expr`.
    fn view_of_place(
        &mut self,
        state: &mut State,
        expr: &'a ast::Expression,
        shared: bool,
        is_mutable: bool,
        out: &mut Roots,
    ) {
        let place = self.place(state, expr);
        let loan = self.loan(Loan { span: expr.span, is_mutable, is_partial: false });
        for slot in place.roots {
            add_root(out, Root { slot, loan });
        }
        for (applies, marker) in
            [(place.readonly || shared, READONLY), (place.lent, CALLER), (place.global, GLOBAL)]
        {
            if applies {
                add_root(out, Root::marker(marker));
            }
        }
    }

    /// The roots of `expr`'s value without its effects, for an expression
    /// that was already evaluated.
    fn value_roots(&mut self, state: &mut State, expr: &'a ast::Expression, out: &mut Roots) {
        self.held_roots(state, expr, out);
        self.reborrow(state, expr, true, out);
    }

    /// `value_roots` without what using a `&mut` borrows of its referent.
    fn held_roots(&mut self, state: &mut State, expr: &'a ast::Expression, out: &mut Roots) {
        if let ast::ExpressionKind::Reference { expression, is_mutable } = expr.kind.as_ref() {
            return self.view_of_place(state, expression, !is_mutable, *is_mutable, out);
        }
        if !self.carries(expr) {
            return;
        }
        if let Some(copied) = self.copied_roots(state, expr) {
            return add_roots(out, &copied);
        }
        if let Some(operand) = expr.converted() {
            return self.held_roots(state, operand, out);
        }
        match expr.kind.as_ref() {
            ast::ExpressionKind::Identifier(name) => {
                if let Some(slot) = self.lookup(&name.name) {
                    self.holder_roots(state, slot, out);
                }
            }
            ast::ExpressionKind::FieldAccess { object, .. } => match self.holder(expr) {
                Some(slot) => self.read_roots(state, slot, out),
                None => self.held_roots(state, object, out),
            },
            ast::ExpressionKind::Index { object: inner, .. }
            | ast::ExpressionKind::Move(inner)
            | ast::ExpressionKind::Cast { expression: inner, .. } => {
                self.held_roots(state, inner, out)
            }
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
                // `*s` for `&Slice<T> s` is a view behind a shared reference.
                if matches!(*self.ty(operand), Type::Reference { is_mutable: false, .. }) {
                    add_root(out, Root::marker(READONLY));
                }
                self.held_roots(state, operand, out);
            }
            ast::ExpressionKind::Slice { object, .. } => self.slice_roots(state, object, out),
            ast::ExpressionKind::Call { .. } | ast::ExpressionKind::MethodCall { .. } => {
                if let Some(roots) = self.call_roots.get(&node(expr)) {
                    add_roots(out, roots);
                }
            }
            _ => {}
        }
    }

    /// What a copy of `expr` views when that is part of what a parameter lends:
    /// the views stored there. They do not borrow the parameter, as `self.r` of
    /// type `&i64` outlives the `&mut self` it was read through. None for any
    /// other value, and for one that is still tied to its place: an owner, one
    /// that can hold a `&mut`, or a view that an earlier call may have taken of
    /// memory that the parameter leads to.
    fn copied_roots(&mut self, state: &State, expr: &ast::Expression) -> Option<Roots> {
        // `record_kept` finds what a lambda keeps by the parameter it came from.
        if !is_place(expr) || !self.sources.is_empty() {
            return None;
        }
        let ty = self.ty(expr);
        if self.index.is_owned(&ty) || self.index.may_hold_mutable(&ty) {
            return None;
        }
        let (parameter, storage) = self.lent_storage(state, expr)?;
        let lent = self.pointees[&parameter];
        if self.index.may_lend(&self.slot(lent).ty, &ty) {
            return None;
        }
        let mut copied: Roots = state.roots_of(parameter).filter(|root| root.is_marker()).collect();
        self.read_roots(state, storage, &mut copied);
        Some(copied)
    }

    /// The reference parameter that place `expr` is reached through, and only
    /// through it, and the slot that holds the views stored in the place.
    fn lent_storage(&mut self, state: &State, expr: &ast::Expression) -> Option<(SlotId, SlotId)> {
        use ast::ExpressionKind as E;
        let (object, field) = match expr.kind.as_ref() {
            E::FieldAccess { object, field } => (object, Some(field)),
            E::Index { object, .. } => (object, None),
            E::Unary { operator: ast::UnaryOperator::Dereference, operand } => (operand, None),
            _ => return None,
        };
        let ty = self.ty(object);
        let (parameter, storage) = if matches!(*ty, Type::Reference { .. }) {
            let E::Identifier(name) = object.kind.as_ref() else { return None };
            let parameter = self.lookup(&name.name)?;
            let pointee = *self.pointees.get(&parameter)?;
            // A store through a view of a part that has the whole's type is
            // taken for one in the whole.
            let is_whole =
                state.roots_of(parameter).all(|root| root.is_marker() || root.slot == pointee);
            if !is_whole || self.index.contains_itself(ty.strip_refs()) {
                return None;
            }
            (parameter, pointee)
        } else if owns_storage(&ty) {
            self.lent_storage(state, object)?
        } else {
            return None;
        };
        // The views in an owner's elements count as its own.
        let field = field.filter(|_| *self.slot(storage).ty == *ty.strip_refs());
        let storage = match field {
            Some(field) => {
                let ty = self.ty(expr);
                self.field_slot(storage, &field.name, ty)
            }
            None => storage,
        };
        Some((parameter, storage))
    }

    /// The roots of a `Slice` over all of `object`, whose value was already
    /// evaluated.
    fn slice_roots(&mut self, state: &mut State, object: &'a ast::Expression, out: &mut Roots) {
        let ty = self.ty(object);
        if owns_storage(&ty) {
            self.view_of_place(state, object, false, false, out);
        }
        if matches!(*ty, Type::Reference { is_mutable: false, .. }) {
            add_root(out, Root::marker(READONLY));
        }
        self.held_roots(state, object, out);
        self.reborrow(state, object, false, out);
    }

    // ---- Expressions ------------------------------------------------------

    /// Evaluates `expr` for its effects.
    fn effects(&mut self, state: &mut State, expr: &'a ast::Expression) {
        self.eval(state, expr, &mut Roots::new());
    }

    /// Evaluates `expr` where a value of type `target` is stored or passed:
    /// an owned local moves, and an owner becomes the view the target takes.
    fn eval_into(
        &mut self,
        state: &mut State,
        expr: &'a ast::Expression,
        target: Option<&Type>,
        out: &mut Roots,
    ) {
        if let ast::ExpressionKind::Reference { expression, is_mutable } = expr.kind.as_ref() {
            let raw = matches!(target, Some(Type::Pointer { .. }));
            return self.borrow(state, expr, expression, *is_mutable, raw, out);
        }
        let ty = self.ty(expr);
        if let Some(target) = target
            && owns_storage(&ty)
        {
            let lends = match target {
                Type::Slice { .. } => Some(false),
                Type::Reference { is_mutable, .. } => Some(!is_mutable),
                _ => None,
            };
            if let Some(shared) = lends {
                if is_place(expr) {
                    self.subscripts(state, expr);
                } else {
                    self.eval(state, expr, out);
                }
                self.access(
                    state,
                    expr,
                    expr.span,
                    if shared { Access::Share } else { Access::Read },
                );
                self.view_of_place(state, expr, shared, false, out);
                self.value_roots(state, expr, out);
                return;
            }
        }
        self.eval_as(state, expr, target, out);
        let borrows = matches!(
            target,
            Some(
                Type::Pointer { .. }
                    | Type::Reference { .. }
                    | Type::Slice { .. }
                    | Type::Primitive(_)
            )
        );
        if !borrows && is_place(expr) {
            self.end_storage(state, expr, Access::Move);
        }
    }

    /// Evaluates `expr`, a place that holds a `&mut`. `access` says what its value
    /// is used for: to read what it refers to, or to borrow that.
    fn eval_reference(
        &mut self,
        state: &mut State,
        expr: &'a ast::Expression,
        access: Access,
        out: &mut Roots,
    ) {
        self.access(state, expr, expr.span, access);
        self.subscripts(state, expr);
        let mut roots = Roots::new();
        self.held_roots(state, expr, &mut roots);
        if access == Access::Share {
            for root in roots.iter_mut().filter(|root| root.is_borrow()) {
                let loan = self.loans[root.loan as usize];
                root.loan = self.loan(Loan { is_mutable: false, ..loan });
            }
        }
        if access != Access::Read {
            self.reborrow(state, expr, access == Access::Borrow, &mut roots);
        }
        add_roots(out, &roots);
    }

    /// Evaluates `expr` to read the value, also if it is a `&mut` to one.
    fn inspect(&mut self, state: &mut State, expr: &'a ast::Expression, out: &mut Roots) {
        if self.is_mutable_reference(expr) {
            self.eval_reference(state, expr, Access::Read, out);
        } else {
            self.eval(state, expr, out);
        }
    }

    /// Evaluates `&place`. A raw pointer to it is unchecked.
    fn borrow(
        &mut self,
        state: &mut State,
        expr: &ast::Expression,
        place: &'a ast::Expression,
        is_mutable: bool,
        raw: bool,
        out: &mut Roots,
    ) {
        self.subscripts(state, place);
        if is_mutable && !raw {
            self.check_writable(state, place, expr.span);
        }
        if !raw {
            self.access(
                state,
                place,
                expr.span,
                if is_mutable { Access::Borrow } else { Access::Share },
            );
        }
        self.view_of_place(state, place, !is_mutable && !raw, is_mutable && !raw, out);
    }

    /// Applies `expr`'s effects to `state` and appends its value's roots.
    fn eval(&mut self, state: &mut State, expr: &'a ast::Expression, out: &mut Roots) {
        self.eval_as(state, expr, None, out);
    }

    /// `eval`, where the value becomes one of type `target`: a `&mut` that becomes
    /// a `&` only shares what it refers to.
    fn eval_as(
        &mut self,
        state: &mut State,
        expr: &'a ast::Expression,
        target: Option<&Type>,
        out: &mut Roots,
    ) {
        use ast::ExpressionKind as E;
        if !state.reachable {
            return;
        }
        if self.is_mutable_reference(expr) {
            let access = match target {
                Some(Type::Reference { is_mutable: false, .. } | Type::Slice { .. }) => {
                    Access::Share
                }
                Some(Type::Pointer { .. } | Type::Primitive(_)) => Access::Read,
                _ => Access::Borrow,
            };
            return self.eval_reference(state, expr, access, out);
        }
        if let Some(operand) = expr.converted() {
            return self.inspect(state, operand, out);
        }
        if let Some(operand) = expr.user_cast_operand() {
            // The `cast` block borrows its operand, which the result can view: a
            // place, a temporary, or what a `&mut` refers to.
            let carries = self.carries(expr);
            let mut roots = Roots::new();
            if self.is_mutable_reference(operand) {
                let access = if carries { Access::Share } else { Access::Read };
                self.eval_reference(state, operand, access, &mut roots);
            } else if owns_storage(&self.ty(operand)) && (carries || is_place(operand)) {
                self.borrow(state, expr, operand, false, false, &mut roots);
            } else {
                self.eval(state, operand, &mut roots);
            }
            if !carries {
                roots.clear();
            }
            return self.record_call(expr, roots, out);
        }
        match expr.kind.as_ref() {
            E::Literal(_) | E::TypeName(_) | E::Lambda { .. } => {}
            E::Identifier(name) => {
                if let Some(slot) = self.lookup(&name.name) {
                    self.access(state, expr, expr.span, Access::Read);
                    self.read(state, slot, expr, out);
                }
            }
            E::FieldAccess { object, .. } => {
                if let Some(slot) = self.holder(expr) {
                    self.access(state, expr, expr.span, Access::Read);
                    self.read(state, slot, expr, out);
                } else if self.named_storage(state, expr).is_some() {
                    self.access(state, expr, expr.span, Access::Read);
                    self.subscripts(state, object);
                    self.value_roots(state, expr, out);
                } else {
                    self.eval_part(state, expr, object, out);
                }
            }
            E::Index { object, index } => {
                self.eval_part(state, expr, object, out);
                self.effects(state, index);
            }
            E::Move(inner) => {
                self.eval(state, inner, out);
                self.end_storage(state, inner, Access::Move);
                let ty = self.ty(inner);
                if owns_storage(&ty) && !self.index.is_owned(&ty) {
                    // Its storage stays readable, but a lock or a task may
                    // still use it: a `Mutex<i64>` moved while held guards
                    // nothing.
                    self.access(state, inner, inner.span, Access::Move);
                }
            }
            E::Reference { expression, is_mutable } => {
                self.borrow(state, expr, expression, *is_mutable, false, out);
            }
            E::Unary { operand, .. } => {
                self.eval_part(state, expr, operand, out);
            }
            E::Slice { object, start, end } => {
                if is_place(object) {
                    self.subscripts(state, object);
                } else {
                    self.eval(state, object, out);
                }
                for bound in [start, end].into_iter().flatten() {
                    self.effects(state, bound);
                }
                let ty = self.ty(object);
                let mut roots = Roots::new();
                self.value_roots(state, object, &mut roots);
                self.check_live(state, &roots, &ty, expr.span);
                self.slice_roots(state, object, out);
            }
            E::MethodCall { receiver, method, arguments } => {
                let mut result = Roots::new();
                self.method_call(state, expr, receiver, &method.name, arguments, &mut result);
                self.record_call(expr, result, out);
            }
            E::Call { function, arguments } => {
                let carries = self.carries(expr);
                let mut result = Roots::new();
                // A closure holds what it captured, and calling it may
                // return a view of that.
                self.eval(state, function, &mut result);
                if !carries {
                    result.clear();
                }
                let callable = self.index.function(expr);
                let sources = match function.kind.as_ref() {
                    E::Identifier(name) if self.lookup(&name.name).is_none() => {
                        callable.and_then(|callable| self.returned_parameters(callable, 0))
                    }
                    _ => None,
                };
                let parameters = callable.map(|callable| callable.parameters).unwrap_or_default();
                // `Some(x)`
                let known = match (function.kind.as_ref(), callable) {
                    (E::Identifier(name), None) => self.index.payload(&self.ty(expr), &name.name),
                    (E::Identifier(name), Some(_)) => self.index.declared_parameters(&name.name),
                    _ => Vec::new(),
                };
                let roots = self.arguments(state, arguments, callable, parameters, &known);
                self.keep_operands(state, callable, arguments, &roots);
                match function.kind.as_ref() {
                    E::Identifier(name) if self.lookup(&name.name).is_none() => {
                        self.apply_flows(
                            state,
                            callable,
                            arguments.iter(),
                            &roots,
                            false,
                            expr.span,
                        );
                    }
                    // A function value also has what it captured.
                    _ => {
                        let operands = arguments.iter().chain([function.as_ref()]);
                        let mut held = Roots::new();
                        self.value_roots(state, function, &mut held);
                        let roots: Vec<Roots> = roots.iter().cloned().chain([held]).collect();
                        self.apply_flows(state, None, operands, &roots, true, expr.span);
                    }
                }
                if carries {
                    for (position, roots) in roots.iter().enumerate() {
                        if sources.as_ref().is_none_or(|sources| sources.contains(&position)) {
                            add_roots(&mut result, roots);
                        }
                    }
                }
                self.record_call(expr, result, out);
                if super::move_check::is_noreturn_call(expr) {
                    state.reachable = false;
                }
            }
            E::Ternary { condition, then_expr, else_expr } => {
                self.effects(state, condition);
                let mut other = state.clone();
                self.eval_as(state, then_expr, target, out);
                self.eval_as(&mut other, else_expr, target, out);
                state.join(&other);
            }
            E::UnwrapOr { value, fallback } => {
                self.eval(state, value, out);
                let mut other = state.clone();
                self.eval_as(&mut other, fallback, target, out);
                state.join(&other);
            }
            E::If { condition, then_branch, else_branch } => {
                self.effects(state, condition);
                let mut other = state.clone();
                self.block(state, then_branch, target, out);
                if let Some(else_branch) = else_branch {
                    self.block(&mut other, else_branch, target, out);
                }
                state.join(&other);
            }
            E::Block(block) => self.block(state, block, target, out),
            E::Match { expression, arms } => self.match_arms(state, expression, arms, target, out),
            E::Cast { expression, .. } => self.inspect(state, expression, out),
            E::Array(items) | E::Tuple(items) | E::EnumVariant { fields: items, .. } => {
                let ty = target.cloned().map_or_else(|| self.ty(expr), Rc::new);
                let types = match (expr.kind.as_ref(), ty.as_ref()) {
                    (_, Type::Tuple(types)) => types.clone(),
                    (_, Type::Array { element, .. }) => vec![(**element).clone(); items.len()],
                    (E::EnumVariant { variant, .. }, ty) => self.index.payload(ty, &variant.name),
                    _ => Vec::new(),
                };
                let types = types.into_iter().map(Some).chain(std::iter::repeat(None));
                self.eval_parts(state, items.iter().zip(types), out);
            }
            E::StructLiteral { fields, .. } => {
                let ty = self.ty(expr);
                let index = self.index;
                let parts =
                    fields.iter().map(|field| (&field.value, index.member(&ty, &field.name.name)));
                self.eval_parts(state, parts, out);
                self.capture(state, expr);
            }
            E::Initializer { items } => {
                let ty = target.cloned().map_or_else(|| self.ty(expr), Rc::new);
                let index = self.index;
                let parts = items.iter().map(|item| match item {
                    ast::InitializerItem::Field { name, value } => {
                        (value, index.member(&ty, &name.name))
                    }
                    ast::InitializerItem::Positional(value)
                    | ast::InitializerItem::Index { value, .. } => match ty.as_ref() {
                        Type::Array { element, .. } => (value, Some((**element).clone())),
                        _ => (value, None),
                    },
                });
                self.eval_parts(state, parts, out);
            }
            E::Binary { left, operator, right } if operator.is_assignment() => {
                let compound = *operator != ast::BinaryOperator::Assign;
                self.assign(state, left, right, compound);
            }
            E::Binary { left, right, .. } => {
                self.inspect(state, left, &mut Roots::new());
                let mut other = state.clone();
                self.inspect(&mut other, right, &mut Roots::new());
                state.join(&other);
            }
            E::While { condition, body } => {
                self.walk_loop(state, Some(condition), None, |walker, state| {
                    walker.block(state, body, None, &mut Roots::new());
                });
            }
            E::For { init, condition, increment, body } => {
                self.push_scope();
                self.let_statement(state, init, expr.span);
                self.walk_loop(state, Some(condition), Some(increment), |walker, state| {
                    walker.block(state, body, None, &mut Roots::new());
                });
                self.pop_scope(state);
            }
            E::ForIn { binding, iterable, body, item_type, iterator_type, .. } => {
                self.for_in(state, binding, iterable, body, [item_type, iterator_type]);
            }
            E::Launch(call) => match call.kind.as_ref() {
                E::Call { arguments, .. } => {
                    let callable = self.index.function(call);
                    let parameters =
                        callable.map(|callable| callable.parameters).unwrap_or_default();
                    let roots = self.arguments(state, arguments, callable, parameters, &[]);
                    self.apply_flows(state, callable, arguments.iter(), &roots, false, call.span);
                    roots.iter().for_each(|roots| add_roots(out, roots));
                }
                _ => self.eval(state, call, out),
            },
            E::Wait(task) => {
                self.effects(state, task);
                // The thread is done with what it was lent.
                if let Some(slot) = self.holder(task) {
                    self.forget_tree(state, slot);
                }
            }
            E::Comptime(inner) => self.eval_as(state, inner, target, out),
            E::Asm { inputs, .. } => {
                for input in inputs {
                    self.effects(state, input);
                }
            }
            E::MacroCall { name, args } => {
                if matches!(name.name.as_str(), "size" | "align") {
                    return;
                }
                for argument in args {
                    if let ast::MacroArg::Expression(argument) = argument {
                        self.inspect(state, argument, &mut Roots::new());
                    }
                }
            }
        }
    }

    /// Reads local or field `slot` as `expr`.
    fn read(&mut self, state: &State, slot: SlotId, expr: &ast::Expression, out: &mut Roots) {
        let mut roots = Roots::new();
        self.read_roots(state, slot, &mut roots);
        let ty = self.ty(expr);
        self.check_live(state, &roots, &ty, expr.span);
        if self.index.carries(&ty) {
            self.check_fresh(state, slot);
            add_roots(out, &roots);
        } else if let ast::ExpressionKind::FieldAccess { object, .. } = expr.kind.as_ref()
            && matches!(*self.ty(object), Type::Slice { .. })
        {
            // The length of a view goes with what it points at.
            self.check_fresh(state, slot);
        }
    }

    /// Holds `roots` in an unnamed local while the rest of a call's operands
    /// are evaluated.
    fn hold(&mut self, state: &mut State, operand: &'a ast::Expression, roots: &[Root]) -> SlotId {
        let key = node(operand.kind.as_ref());
        let ty = self.ty(operand);
        let slot = *self.declared.entry(key).or_insert_with(|| {
            self.slots.push(Slot::local("", ty));
            (self.slots.len() - 1) as SlotId
        });
        state.forget(slot);
        state.add(slot, roots);
        slot
    }

    /// Ends `hold`: the call reads the operand now.
    fn release(&mut self, state: &mut State, slot: SlotId) {
        self.check_fresh(state, slot);
        state.forget(slot);
    }

    /// Evaluates the parts of a literal, each with its declared type. Each keeps
    /// what it borrows while the ones after it are evaluated.
    fn eval_parts(
        &mut self,
        state: &mut State,
        parts: impl IntoIterator<Item = (&'a ast::Expression, Option<Type>)>,
        out: &mut Roots,
    ) {
        let mut held = Vec::new();
        for (part, ty) in parts {
            let mut roots = Roots::new();
            self.eval_into(state, part, ty.filter(is_shared_view).as_ref(), &mut roots);
            held.push(self.hold(state, part, &roots));
            add_roots(out, &roots);
        }
        for slot in held {
            self.release(state, slot);
        }
    }

    /// Evaluates `base`, part of which is `expr`'s value.
    fn eval_part(
        &mut self,
        state: &mut State,
        expr: &ast::Expression,
        base: &'a ast::Expression,
        out: &mut Roots,
    ) {
        let mut roots = Roots::new();
        self.inspect(state, base, &mut roots);
        if self.carries(expr) {
            add_roots(out, &self.copied_roots(state, expr).unwrap_or(roots));
        }
    }

    /// Walks what place `expr` evaluates without reading the place itself.
    fn subscripts(&mut self, state: &mut State, expr: &'a ast::Expression) {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Identifier(_) | ast::ExpressionKind::FieldAccess { .. } => {
                if let Some(slot) = self.holder(expr) {
                    // Only this field's views are reached; its siblings may
                    // be dead.
                    self.read(state, slot, expr, &mut Roots::new());
                } else if let ast::ExpressionKind::FieldAccess { object, .. } = expr.kind.as_ref() {
                    self.subscripts(state, object);
                }
            }
            ast::ExpressionKind::Index { object, index } => {
                self.subscripts(state, object);
                self.effects(state, index);
            }
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
                if self.is_mutable_reference(operand) {
                    self.subscripts(state, operand);
                } else {
                    self.effects(state, operand);
                }
            }
            _ => self.effects(state, expr),
        }
    }

    // ---- Calls ------------------------------------------------------------

    /// Records what a call's result holds. One that cannot hold a `&mut`
    /// only shares what its arguments borrowed mutably.
    fn record_call(&mut self, expr: &ast::Expression, mut result: Roots, out: &mut Roots) {
        let ty = self.ty(expr);
        let holds_mutable = self.index.holds_mutable(&ty);
        for root in result.iter_mut().filter(|root| root.is_borrow()) {
            let loan = self.loans[root.loan as usize];
            let is_mutable = loan.is_mutable && holds_mutable;
            root.loan = self.loan(Loan { is_mutable, is_partial: true, ..loan });
        }
        add_roots(out, &result);
        add_roots(self.call_roots.entry(node(expr)).or_default(), &result);
    }

    fn method_call(
        &mut self,
        state: &mut State,
        expr: &'a ast::Expression,
        receiver: &'a ast::Expression,
        method: &str,
        arguments: &'a [ast::Expression],
        out: &mut Roots,
    ) {
        let carries = self.carries(expr);
        let is_static = match receiver.kind.as_ref() {
            ast::ExpressionKind::TypeName(_) => true,
            ast::ExpressionKind::Identifier(name) => {
                self.lookup(&name.name).is_none() && self.index.is_type(&name.name)
            }
            _ => false,
        };
        if is_static {
            // `Vec.new()`, or a variant that holds what it is given.
            let callable = self.index.function(expr).filter(|callable| callable.name == method);
            let parameters = callable.map(|callable| callable.parameters).unwrap_or_default();
            let known = match callable {
                Some(_) => Vec::new(),
                None => self.index.payload(&self.ty(expr), method),
            };
            let roots = self.arguments(state, arguments, callable, parameters, &known);
            self.keep_operands(state, callable, arguments, &roots);
            self.apply_flows(state, callable, arguments.iter(), &roots, false, expr.span);
            if carries {
                roots.iter().for_each(|roots| add_roots(out, roots));
            }
            return;
        }
        let receiver_ty = self.ty(receiver);
        let callable = self
            .index
            .method(expr.span, &receiver_ty, method)
            .filter(|callable| callable.takes_receiver);
        let consumed = self.index.consumes_receiver(expr.span, method);
        let mut receiver_roots = Roots::new();
        if method == "drop" && arguments.is_empty() && self.holder(receiver).is_some() {
            // Dropping a local does not read the views it holds.
            self.end_storage(state, receiver, Access::Drop);
            return;
        } else if is_place(receiver) && !consumed {
            // The receiver lends its place, not its value.
            self.subscripts(state, receiver);
            self.value_roots(state, receiver, &mut receiver_roots);
        } else {
            self.eval(state, receiver, &mut receiver_roots);
        }
        let mutates = callable.is_some_and(|callable| callable.borrows_receiver_mutably());
        if mutates {
            self.check_mutable_receiver(state, receiver, method);
        }
        let parameters =
            callable.and_then(|callable| callable.parameters.get(1..)).unwrap_or_default();
        // A `&self` receiver is borrowed while the arguments run.
        let held = (is_place(receiver) && !consumed && !mutates && callable.is_some()).then(|| {
            let mut lent = Roots::new();
            self.access(state, receiver, receiver.span, Access::Share);
            self.view_of_place(state, receiver, true, false, &mut lent);
            self.hold(state, receiver, &lent)
        });
        let known = callable.map_or_else(Vec::new, |callable| {
            self.receiver_parameters(callable.generics[1], receiver_ty.strip_refs(), parameters)
        });
        let roots = self.arguments(state, arguments, callable, parameters, &known);
        if let Some(held) = held {
            self.release(state, held);
        }
        if mutates {
            self.access(state, receiver, receiver.span, Access::Borrow);
        }
        if let Some(lambda) = closure_name(receiver_ty.strip_refs()).filter(|_| method == "__call")
        {
            self.keep_arguments(state, lambda, receiver, &receiver_roots, &roots, expr.span);
        } else {
            let operands = std::iter::once(receiver).chain(arguments);
            let roots: Vec<Roots> =
                std::iter::once(&receiver_roots).chain(&roots).cloned().collect();
            // `callable` can be an instance, which has no bounds left.
            let declared = self.index.function(expr).or(callable);
            self.keep_operands(state, declared, operands, &roots);
        }
        // A mutable receiver that can hold a view may keep an argument's, if
        // nothing says that it does not.
        let is_known = callable.is_some_and(|callable| self.index.flows(callable).is_some());
        if mutates && !is_known && roots.iter().any(|roots| !roots.is_empty()) {
            self.store_into_pointee(state, receiver, &roots.concat(), expr.span, true);
        }
        // An unknown method may take `&mut self`.
        let lent = callable.map_or(Some(true), |callable| {
            match callable.parameters[0].param_type.kind.as_ref() {
                ast::TypeKind::Reference(reference) => Some(reference.is_mutable),
                ast::TypeKind::Pointer(_) => Some(true),
                _ => None,
            }
        });
        let mut passed = receiver_roots.clone();
        if let Some(is_mutable) = lent.filter(|_| is_place(receiver) && owns_storage(&receiver_ty))
        {
            passed.clear();
            self.view_of_place(state, receiver, !is_mutable, is_mutable, &mut passed);
        }
        let operands: Vec<Roots> = std::iter::once(&passed).chain(&roots).cloned().collect();
        self.apply_flows(
            state,
            callable,
            std::iter::once(receiver).chain(arguments),
            &operands,
            false,
            expr.span,
        );
        if carries {
            let sources = callable.and_then(|callable| self.returned_parameters(callable, 0));
            let returns = |position: usize| {
                sources.as_ref().is_none_or(|sources| sources.contains(&position))
            };
            let views_receiver =
                returns(0) && callable.is_some_and(|callable| self.index.returns_view(callable));
            if views_receiver && !consumed {
                match receiver_ty.as_ref() {
                    Type::Reference { is_mutable: false, inner } if owns_storage(inner) => {
                        add_root(out, Root::marker(READONLY));
                    }
                    ty if owns_storage(ty) => {
                        self.view_of_place(state, receiver, false, mutates, out);
                    }
                    _ => {}
                }
            }
            if returns(0) {
                // `it.next()` gives what `*it` holds, not a part of `*it`.
                let own = Some(receiver)
                    .filter(|receiver| !views_receiver && self.is_mutable_reference(receiver))
                    .and_then(|receiver| self.named_storage(state, receiver))
                    .filter(|slot| is_referent(*slot));
                receiver_roots.retain(|root| Some(root.slot) != own);
                add_roots(out, &receiver_roots);
            }
            for (_, roots) in roots.iter().enumerate().filter(|(position, _)| returns(position + 1))
            {
                add_roots(out, roots);
            }
        }
        if consumed {
            self.end_storage(state, receiver, Access::Move);
        }
    }

    /// The types of `parameters` in a call on `receiver`, whose impl has `generics`.
    /// If its type arguments hold no `&mut`, one is passed for them as a `&`.
    fn receiver_parameters(
        &self,
        generics: Option<&ast::Generics>,
        receiver: &Type,
        parameters: &[ast::Parameter],
    ) -> Vec<Type> {
        let Type::Named { generics: arguments, .. } = receiver else { return Vec::new() };
        // Without type arguments nothing says what a parameter stands for.
        if arguments.is_empty()
            || arguments.iter().any(|argument| self.index.may_hold_mutable(argument))
        {
            return Vec::new();
        }
        let names: Vec<&str> = generics
            .iter()
            .flat_map(|generics| &generics.params)
            .filter_map(|parameter| match parameter {
                ast::GenericParam::Type(parameter) => Some(parameter.name.name.as_str()),
                ast::GenericParam::Const { .. } => None,
            })
            .collect();
        parameters
            .iter()
            .map(|parameter| match Type::from_ast(&parameter.param_type) {
                Type::Named { path, generics }
                    if generics.is_empty()
                        && path.len() == 1
                        && names.contains(&path[0].as_str()) =>
                {
                    Type::Reference { is_mutable: false, inner: Box::new(Type::Unknown) }
                }
                ty => ty,
            })
            .collect()
    }

    /// Evaluates the arguments of a call of `callable`, or of a value, and
    /// returns each one's roots. If nothing says what the call stores, one that
    /// passes mutable access to storage that can hold a view (`&mut out`) may
    /// receive any other argument's view. `known` has the types of the
    /// parameters where this call says more than their declarations.
    fn arguments(
        &mut self,
        state: &mut State,
        arguments: &'a [ast::Expression],
        callable: Option<Callable<'a>>,
        parameters: &[ast::Parameter],
        known: &[Type],
    ) -> Vec<Roots> {
        let targets: Vec<Option<Type>> = (0..arguments.len())
            .map(|position| {
                let declared = parameters.get(position);
                let known = known.get(position).filter(|ty| is_shared_view(ty)).cloned();
                known.or_else(|| Some(Type::from_ast(&declared?.param_type)))
            })
            .collect();
        let mut held = Vec::new();
        let roots: Vec<Roots> = arguments
            .iter()
            .zip(&targets)
            .map(|(argument, target)| {
                let mut roots = Roots::new();
                self.eval_into(state, argument, target.as_ref(), &mut roots);
                held.push(self.hold(state, argument, &roots));
                roots
            })
            .collect();
        for slot in held {
            self.release(state, slot);
        }
        if callable.is_some_and(|callable| self.index.flows(callable).is_some()) {
            return roots;
        }
        let is_raw = |target: &Option<Type>| matches!(target, Some(Type::Pointer { .. }));
        for (position, (argument, target)) in arguments.iter().zip(&targets).enumerate() {
            let ty = self.ty(argument);
            let explicit = matches!(
                argument.kind.as_ref(),
                ast::ExpressionKind::Reference { is_mutable: true, .. }
            );
            // Where a raw pointer leads outside the body is unchecked, but
            // it still updates local views.
            let raw = match target {
                Some(_) => is_raw(target),
                None => {
                    matches!(*ty, Type::Pointer { .. })
                        && !matches!(argument.kind.as_ref(), ast::ExpressionKind::Reference { .. })
                }
            };
            let writable = raw
                || explicit
                || matches!(target, Some(Type::Reference { is_mutable: true, .. }))
                || (target.is_none() && matches!(*ty, Type::Reference { is_mutable: true, .. }));
            if !writable {
                continue;
            }
            let mut others = Roots::new();
            for (other, roots) in roots.iter().enumerate() {
                // What keeps a raw pointer does not keep a view.
                if other != position && !is_raw(&targets[other]) {
                    add_roots(&mut others, roots);
                }
            }
            if !others.is_empty() {
                self.store_into_pointee(state, argument, &others, argument.span, !raw);
            }
        }
        roots
    }

    /// Records that `roots` may now be held by the storage `pointer` points
    /// at, or is. Storage outside the body is checked only on `check`.
    fn store_into_pointee(
        &mut self,
        state: &mut State,
        pointer: &'a ast::Expression,
        roots: &[Root],
        span: Span,
        check: bool,
    ) {
        let ty = self.ty(pointer);
        let (storage, place) = match ty.as_ref() {
            Type::Reference { inner, .. } | Type::Pointer { inner, .. } => {
                let place = if let ast::ExpressionKind::Reference { expression, .. } =
                    pointer.kind.as_ref()
                {
                    // `&mut saved` names its place, which says whether it is
                    // a global; the reference's roots alone do not.
                    self.place(state, expression)
                } else {
                    let mut pointee = Roots::new();
                    self.value_roots(state, pointer, &mut pointee);
                    let holds = |marker: SlotId| pointee.iter().any(|root| root.slot == marker);
                    let global = holds(GLOBAL);
                    let external = global || holds(CALLER);
                    let pointee: Vec<SlotId> = pointee
                        .iter()
                        .map(|root| root.slot)
                        .filter(|slot| {
                            !matches!(*slot, CALLER | GLOBAL | READONLY) && !is_referent(*slot)
                        })
                        .collect();
                    Place {
                        external: external || pointee.is_empty(),
                        global,
                        roots: pointee,
                        ..Place::default()
                    }
                };
                (inner.as_ref(), place)
            }
            ty => (ty, self.place(state, pointer)),
        };
        if self.index.carries(storage) {
            self.store(state, &place, place.external && check, roots, storage, span);
        }
    }

    /// Stores `roots` into `place`, and, when `external`, into storage the
    /// body does not own as well.
    fn store(
        &mut self,
        state: &mut State,
        place: &Place,
        external: bool,
        roots: &[Root],
        storage: &Type,
        span: Span,
    ) {
        self.record_kept(&place.roots, roots);
        let local = self.first_local(roots);
        let escaping = local
            .or(roots.iter().any(|root| root.slot == CALLER).then_some(CALLER))
            .filter(|_| self.index.carries(storage));
        if external
            && let Some(escaping) = escaping
            && (local.is_some() || place.global)
        {
            return self.report_escape(span, escaping);
        }
        // A local keeps every root, including ones that cannot escape:
        // `s = G[:]` must still mark `s` as viewing the const `G`.
        for target in place.roots.iter().copied().filter(|target| !is_marker(*target)) {
            if !self.slot(target).is_static {
                self.add_views(state, target, roots);
            } else if let Some(escaping) = escaping {
                return self.report_escape(span, escaping);
            }
        }
    }

    /// In a lambda's body, notes for its callers that it stores `roots` in
    /// `targets`.
    fn record_kept(&mut self, targets: &[SlotId], roots: &[Root]) {
        let source = |slot: SlotId| {
            self.enclosing(slot)
                .find_map(|slot| self.sources.iter().find(|(known, _)| *known == slot))
        };
        let mut kept = Vec::new();
        for (slot, (storage, target)) in
            targets.iter().filter_map(|slot| Some((*slot, source(*slot)?)))
        {
            let Source::Capture(capture) = target else { continue };
            let mut path: Vec<_> = self
                .enclosing(slot)
                .take_while(|slot| slot != storage)
                .filter_map(|slot| {
                    Some((self.slot(slot).parent.as_ref()?.1.clone(), self.slot(slot).ty.clone()))
                })
                .collect();
            path.reverse();
            let field = Field { base: self.slot(*storage).ty.clone(), path };
            for (_, source) in roots
                .iter()
                .filter_map(|root| source(root.slot))
                .filter(|(_, source)| source != target)
            {
                kept.push(Kept {
                    capture: capture.clone(),
                    field: field.clone(),
                    source: source.clone(),
                });
            }
        }
        kept.retain(|kept| !self.kept.contains(kept));
        self.kept.extend(kept);
    }

    /// Records that a call may store `roots` in whatever a value that has the
    /// roots `holder` can write to, or only in `field` of it.
    fn store_behind(
        &mut self,
        state: &mut State,
        holder: &[Root],
        field: Option<&Field>,
        roots: &[Root],
        span: Span,
    ) {
        let mut reached: Vec<SlotId> = Vec::new();
        let mut pending = holder.to_vec();
        while let Some(root) = pending.pop() {
            if root.is_marker()
                || !self.loans[root.loan as usize].is_mutable
                || reached.contains(&root.slot)
            {
                continue;
            }
            reached.push(root.slot);
            self.holder_roots(state, root.slot, &mut pending);
        }
        for mut slot in reached {
            // Of the whole storage: a field set with `&x` has a slot that calls
            // it a raw pointer.
            let ty = self.slot(slot).ty.clone();
            // Storage that holds a `&mut` can lead to more of its own type, so
            // there the field may be of any of them.
            if let Some(field) = field.filter(|field| {
                self.slot(slot).ty == field.base && !self.index.holds_mutable(&field.base)
            }) {
                for (name, ty) in &field.path {
                    slot = self.field_slot(slot, name, ty.clone());
                }
            }
            let apart = |root: &&Root| {
                !self.enclosing(root.slot).any(|other| other == slot)
                    && !self.enclosing(slot).any(|other| other == root.slot)
            };
            let roots: Vec<Root> = roots.iter().filter(apart).copied().collect();
            if !roots.is_empty() && self.index.carries(&ty) {
                let place = Place { roots: vec![slot], ..Place::default() };
                self.store(state, &place, self.slot(slot).lent, &roots, &ty, span);
            }
        }
    }

    /// Applies what a new lambda's body keeps of one capture in another.
    fn capture(&mut self, state: &mut State, lambda: &'a ast::Expression) {
        let ast::ExpressionKind::StructLiteral { path, fields } = lambda.kind.as_ref() else {
            return;
        };
        let kept = path.last().map(|name| self.index.kept(&name.name)).unwrap_or_default();
        for Kept { capture, field, source } in kept {
            let Source::Capture(source) = source else { continue };
            let mut roots = [Roots::new(), Roots::new()];
            for (name, roots) in [capture, source].iter().zip(&mut roots) {
                if let Some(field) = fields.iter().find(|field| field.name.name == *name) {
                    self.value_roots(state, &field.value, roots);
                }
            }
            self.store_behind(state, &roots[0], Some(&field), &roots[1], lambda.span);
        }
    }

    /// Applies what a call of `lambda` with arguments that have `roots` keeps
    /// of them.
    fn keep_arguments(
        &mut self,
        state: &mut State,
        lambda: &str,
        value: &ast::Expression,
        value_roots: &[Root],
        roots: &[Roots],
        span: Span,
    ) {
        for Kept { capture, field, source } in self.index.kept(lambda) {
            let Source::Parameter(position) = source else { continue };
            let captured = self.holder(value).and_then(|holder| {
                self.children(holder)
                    .into_iter()
                    .find(|child| matches!(&self.slot(*child).parent, Some((_, name)) if *name == capture))
            });
            let mut holder = value_roots.to_vec();
            if let Some(captured) = captured {
                holder.clear();
                self.read_roots(state, captured, &mut holder);
            }
            self.store_behind(
                state,
                &holder,
                Some(&field),
                roots.get(position).map_or(&[], Vec::as_slice),
                span,
            );
        }
    }

    /// Applies what the lambdas among a call's operands keep of the others:
    /// the function it calls may pass any of them on.
    fn keep_operands(
        &mut self,
        state: &mut State,
        callable: Option<Callable>,
        operands: impl IntoIterator<Item = &'a ast::Expression>,
        roots: &[Roots],
    ) {
        for (position, operand) in operands.into_iter().enumerate() {
            let ty = self.ty(operand);
            let kept = self.index.kept_parameters(&ty);
            if kept.is_empty() {
                continue;
            }
            if callable.is_some_and(|callable| {
                kept.iter().any(|kept| self.index.lends_argument(callable, position, *kept))
            }) {
                self.report(operand.span, msg::LAMBDA_KEEPS_PARAMETER.to_string());
                continue;
            }
            let others = roots.iter().enumerate().filter(|(other, _)| *other != position);
            let others: Vec<Root> = others.flat_map(|(_, roots)| roots.iter().copied()).collect();
            self.store_behind(state, &roots[position], None, &others, operand.span);
        }
    }

    /// Applies what a call stores of its operands' views in the places that the
    /// operands lead to. `roots` are those of each operand as it is passed. For
    /// a call of a function value, `is_value`, that value is the last operand.
    fn apply_flows(
        &mut self,
        state: &mut State,
        callable: Option<Callable<'a>>,
        operands: impl IntoIterator<Item = &'a ast::Expression>,
        roots: &[Roots],
        is_value: bool,
        span: Span,
    ) {
        // Nothing to store, or nowhere to store it.
        let mut reached = Roots::new();
        roots.iter().for_each(|roots| self.led_to(state, roots, &mut reached));
        let is_target = |root: &Root| match root.slot {
            CALLER | GLOBAL => true,
            slot => !is_marker(slot) && self.index.carries(&self.slot(slot).ty),
        };
        if !reached.iter().any(is_target) {
            return;
        }
        let types: Vec<Type> = operands
            .into_iter()
            .map(|operand| {
                let ty = (*self.ty(operand)).clone();
                self.as_borrow(ty, operand)
            })
            .collect();
        let parameters = callable.map(|callable| callable.parameters).unwrap_or_default();
        // A function value comes last, after its arguments.
        let called = types.last().filter(|_| is_value).and_then(|ty| self.index.called_as(ty));
        let bound = match &called {
            Some(Type::Function { params, .. }) => params.as_slice(),
            _ => &[],
        };
        let passed = |position: usize| {
            let declared =
                parameters.get(position).map(|parameter| Type::from_ast(&parameter.param_type));
            declared
                .or_else(|| bound.get(position).cloned())
                .unwrap_or_else(|| types[position].clone())
        };
        let flows = callable.and_then(|callable| self.index.flows(callable)).unwrap_or_else(|| {
            let writable: Vec<bool> = (0..types.len())
                .map(|position| {
                    let ty = passed(position);
                    matches!(ty, Type::Pointer { .. } | Type::Reference { is_mutable: true, .. })
                        // `x.f()` lends `x`, for writing if `f` is unknown.
                        || (callable.is_none() && position == 0 && owns_storage(&ty))
                        || self.index.may_hold_mutable(&ty)
                })
                .collect();
            flows::unknown(&writable, callable.is_none()).into()
        });
        let lambdas: Vec<Callable> = types.iter().flat_map(|ty| self.index.lambdas(ty)).collect();
        let only_captures = !lambdas.is_empty()
            && lambdas.iter().all(|lambda| {
                self.index.flows(*lambda).is_some_and(|flows| !writes_argument(&flows))
            });
        let flows: Vec<Flow> =
            flows.iter().filter(|flow| !flow.is_called || !only_captures).cloned().collect();
        let passed: Vec<Type> = (0..types.len()).map(passed).collect();
        self.run_flows(state, &flows, roots, &passed, span);
        for flow in flows.iter().filter(|flow| flow.target.parameter != flow.source.parameter) {
            let is_lent =
                matches!(passed[flow.target.parameter], Type::Reference { is_mutable: true, .. });
            if is_lent && self.index.carries(types[flow.target.parameter].strip_refs()) {
                self.check_kept_outside(state, flow, roots, &passed, span);
            }
        }
    }

    /// Reports a call that stores a view outside the body where it may not. Such
    /// storage has no slot when it is a global, or when only a view that the
    /// caller lends leads to it.
    fn check_kept_outside(
        &mut self,
        state: &State,
        flow: &Flow,
        roots: &[Roots],
        types: &[Type],
        span: Span,
    ) {
        let target = &roots[flow.target.parameter];
        let is_global = target.iter().any(|root| root.slot == GLOBAL);
        if !is_global && !target.is_empty() && target.iter().all(|root| root.slot != CALLER) {
            return;
        }
        let source = &roots[flow.source.parameter];
        let raw = matches!(types[flow.source.parameter], Type::Pointer { .. });
        let address = flow.is_address.then_some(span);
        let values = self.follow(state, source, &flow.source).values(
            self,
            state,
            source,
            &flow.source,
            raw,
            address,
        );
        let is_lent = is_global && values.iter().any(|root| root.slot == CALLER);
        if let Some(escaping) = self.first_local(&values).or(is_lent.then_some(CALLER)) {
            self.report_escape(span, escaping);
        }
    }

    /// Applies `flows` to operands with `roots`, passed as values of `types`.
    fn run_flows(
        &mut self,
        state: &mut State,
        flows: &[Flow],
        roots: &[Roots],
        types: &[Type],
        span: Span,
    ) {
        let is_raw = |parameter: usize| matches!(types.get(parameter), Some(Type::Pointer { .. }));
        // One flow can feed another.
        loop {
            let before = state.edges.len();
            for flow in flows {
                let (Some(target), Some(source)) =
                    (roots.get(flow.target.parameter), roots.get(flow.source.parameter))
                else {
                    continue;
                };
                let (raw, raw_source) =
                    (is_raw(flow.target.parameter), is_raw(flow.source.parameter));
                let targets = self.follow(state, target, &flow.target).places(
                    self,
                    state,
                    target,
                    &flow.target,
                    raw,
                );
                let found = self.follow(state, source, &flow.source);
                let address = flow.is_address.then_some(span);
                let values = found.values(self, state, source, &flow.source, raw_source, address);
                self.store_flow(state, &targets, &values, flow.is_address, span);
            }
            if state.edges.len() == before {
                return;
            }
        }
    }

    /// Stores `values` in the places a call leads to. A place does not come to
    /// hold itself unless the call stores its address.
    fn store_flow(
        &mut self,
        state: &mut State,
        targets: &[SlotId],
        values: &[Root],
        is_address: bool,
        span: Span,
    ) {
        for target in targets {
            let ty = self.slot(*target).ty.clone();
            if !self.index.carries(&ty) {
                continue;
            }
            let overlaps = |root: &Root| {
                !root.is_marker()
                    && (self.enclosing(root.slot).any(|slot| slot == *target)
                        || self.enclosing(*target).any(|slot| slot == root.slot))
            };
            let known: Vec<Root> =
                self.enclosing(*target).flat_map(|slot| state.roots_of(slot)).collect();
            let values: Vec<Root> = values
                .iter()
                .filter(|root| (is_address || !overlaps(root)) && !known.contains(root))
                .copied()
                .collect();
            if !values.is_empty() {
                let place = Place { roots: vec![*target], ..Place::default() };
                self.store(state, &place, self.slot(*target).lent, &values, &ty, span);
            }
        }
    }

    /// `roots`, and those of all they lead to.
    fn led_to(&self, state: &State, roots: &[Root], out: &mut Roots) {
        let mut next = out.len();
        add_roots(out, roots);
        while let Some(root) = out.get(next).copied() {
            next += 1;
            if !root.is_marker() {
                self.read_roots(state, root.slot, out);
            }
        }
    }

    /// Walks `path` from an operand that has `roots`.
    fn follow(&mut self, state: &State, roots: &[Root], path: &Path) -> Found {
        let slots = |roots: &[Root]| -> Vec<SlotId> {
            roots.iter().map(|root| root.slot).filter(|slot| !is_marker(*slot)).collect()
        };
        let mut found = Found { places: None, is_coarse: false };
        for step in &path.steps {
            let mut next: Vec<SlotId> = Vec::new();
            match (step, found.places.take()) {
                (Step::Field(_), None) => continue,
                (Step::Deref, None) => next = slots(roots),
                (Step::Field(name), Some(places)) => {
                    for place in places {
                        let member = self.index.member(&self.slot(place).ty, name);
                        match member.filter(|member| self.index.carries(member)) {
                            Some(member) => {
                                next.push(self.field_slot(place, name, Rc::new(member)))
                            }
                            // Memory behind a raw pointer counts as its
                            // owner's, and so do the elements of an owner.
                            None => {
                                found.is_coarse = true;
                                next.push(place);
                            }
                        }
                    }
                }
                (Step::Deref, Some(places)) => {
                    for place in places {
                        if matches!(*self.slot(place).ty, Type::Reference { .. }) {
                            let mut held = Roots::new();
                            self.read_roots(state, place, &mut held);
                            next.extend(slots(&held));
                        } else {
                            found.is_coarse = true;
                            next.push(place);
                        }
                    }
                    if found.is_coarse {
                        for place in next.clone() {
                            let mut held = Roots::new();
                            self.read_roots(state, place, &mut held);
                            next.extend(slots(&held));
                        }
                    }
                }
            }
            next.sort_unstable();
            next.dedup();
            found.places = Some(next);
        }
        found
    }

    /// The positions of the parameters whose views can reach `callable`'s
    /// result, when each `return` gives back a parameter it never writes, or
    /// calls a function that does with those. None when any may.
    fn returned_parameters(&self, callable: Callable<'a>, depth: usize) -> Option<Vec<usize>> {
        const MAX_CALLS: usize = 8;
        if depth > MAX_CALLS {
            return None;
        }
        let mut returns = Vec::new();
        returned_values(callable.body?, &mut returns);
        let parameter = |value: &ast::Expression| {
            let ast::ExpressionKind::Identifier(name) = value.kind.as_ref() else { return None };
            let position = callable
                .parameters
                .iter()
                .position(|parameter| parameter.name.name == name.name)?;
            (!self.writes_local(callable.body?, &name.name)).then_some(position)
        };
        let mut sources = Vec::new();
        for value in returns {
            let mut value = value?;
            if let ast::ExpressionKind::Move(inner)
            | ast::ExpressionKind::Reference { expression: inner, .. } = value.kind.as_ref()
            {
                value = inner;
            }
            let (callee, operands): (_, Vec<&ast::Expression>) = match value.kind.as_ref() {
                ast::ExpressionKind::Call { function, arguments } => {
                    let ast::ExpressionKind::Identifier(name) = function.kind.as_ref() else {
                        return None;
                    };
                    let hidden = callable
                        .parameters
                        .iter()
                        .any(|parameter| parameter.name.name == name.name);
                    (self.index.function(value).filter(|_| !hidden)?, arguments.iter().collect())
                }
                ast::ExpressionKind::MethodCall { receiver, method, arguments, .. } => {
                    let callee = self
                        .index
                        .function(value)
                        .filter(|callee| callee.takes_receiver && callee.name == method.name)?;
                    (callee, std::iter::once(receiver.as_ref()).chain(arguments).collect())
                }
                _ => {
                    sources.push(parameter(value)?);
                    continue;
                }
            };
            for source in self.returned_parameters(callee, depth + 1)? {
                sources.push(parameter(operands.get(source)?)?);
            }
        }
        Some(sources)
    }

    /// Whether `body` may change what local `name` holds: it declares the
    /// name again, assigns to a path of it, borrows it mutably or calls a
    /// method on it that is not known to only read.
    fn writes_local(&self, body: &ast::Block, name: &str) -> bool {
        fn root(expr: &ast::Expression) -> Option<&str> {
            match expr.kind.as_ref() {
                ast::ExpressionKind::Identifier(name) => Some(&name.name),
                ast::ExpressionKind::FieldAccess { object, .. }
                | ast::ExpressionKind::Index { object, .. } => root(object),
                _ => None,
            }
        }
        fn declares(block: &ast::Block, name: &str) -> bool {
            block.statements.iter().any(|statement| match &statement.kind {
                ast::StatementKind::Let(binding) => binds(&binding.pattern, name),
                ast::StatementKind::Block(block) => declares(block, name),
                _ => false,
            })
        }
        let mut found = declares(body, name);
        let mut visit: Vec<&ast::Expression> = Vec::new();
        body.for_each_expression(&mut |expr| visit.push(expr));
        while let Some(expr) = visit.pop() {
            found |= match expr.kind.as_ref() {
                ast::ExpressionKind::Binary { left, operator, .. } => {
                    operator.is_assignment() && root(left) == Some(name)
                }
                ast::ExpressionKind::Reference { expression, is_mutable: true } => {
                    root(expression) == Some(name)
                }
                ast::ExpressionKind::MethodCall { receiver, method, .. }
                    if root(receiver) == Some(name) =>
                {
                    let ty = receiver.ty.get().map_or(Type::Unknown, |ty| Type::from_ast(&ty));
                    self.index.method(expr.span, &ty, &method.name).is_none_or(|callable| {
                        matches!(
                            callable.parameters.first().map(|own| own.param_type.kind.as_ref()),
                            Some(ast::TypeKind::Pointer(_))
                        ) || callable.borrows_receiver_mutably()
                    })
                }
                ast::ExpressionKind::Block(block)
                | ast::ExpressionKind::While { body: block, .. }
                | ast::ExpressionKind::If { then_branch: block, else_branch: None, .. } => {
                    declares(block, name)
                }
                ast::ExpressionKind::If { then_branch, else_branch: Some(other), .. } => {
                    declares(then_branch, name) || declares(other, name)
                }
                ast::ExpressionKind::For { init, body, .. } => {
                    binds(&init.pattern, name) || declares(body, name)
                }
                ast::ExpressionKind::ForIn { binding, body, .. } => {
                    binding.name == name || declares(body, name)
                }
                ast::ExpressionKind::Match { arms, .. } => {
                    arms.iter().any(|arm| binds(&arm.pattern, name))
                }
                _ => false,
            };
            if found {
                return true;
            }
            expr.for_each_child(&mut |child| visit.push(child));
        }
        found
    }

    // ---- Branches and loops -----------------------------------------------

    fn match_arms(
        &mut self,
        state: &mut State,
        scrutinee: &'a ast::Expression,
        arms: &'a [ast::MatchArm],
        target: Option<&Type>,
        out: &mut Roots,
    ) {
        let mut roots = Roots::new();
        self.eval(state, scrutinee, &mut roots);
        let ty = self.ty(scrutinee);
        let mut merged = State::default();
        for arm in arms {
            for bound in arm.pattern.bounds() {
                self.effects(state, bound);
            }
            let mut branch = state.clone();
            self.push_scope();
            self.bind_pattern(&mut branch, &arm.pattern, &ty, &roots);
            if let Some(guard) = &arm.guard {
                self.effects(&mut branch, guard);
                // If the guard returns false, control falls through to later
                // arms after leaving this arm's pattern-binding scope, keeping
                // any drops or writes the guard performed.
                let mut missed = branch.clone();
                self.exit_scopes(&mut missed, self.scopes.len() - 1);
                state.join(&missed);
            }
            self.eval_as(&mut branch, &arm.body, target, out);
            self.pop_scope(&mut branch);
            merged.join(&branch);
        }
        if !arms.is_empty() {
            *state = merged;
        }
    }

    /// Declares what `pattern` binds. A binding of a value that can hold a
    /// view holds what the matched value does.
    fn bind_pattern(
        &mut self,
        state: &mut State,
        pattern: &'a ast::Pattern,
        ty: &Type,
        roots: &[Root],
    ) {
        let named = match &pattern.kind {
            ast::PatternKind::Identifier(name) | ast::PatternKind::Move(name) => {
                vec![(name, ty.clone())]
            }
            ast::PatternKind::Tuple(items) => {
                if let Type::Tuple(types) = ty.strip_refs() {
                    for (item, ty) in items.iter().zip(types) {
                        self.bind_pattern(state, item, ty, roots);
                    }
                }
                Vec::new()
            }
            ast::PatternKind::Enum { variant, data: Some(data), .. } => {
                let payload = self.index.payload(ty, &variant.name);
                match &data.kind {
                    ast::PatternKind::Tuple(items) if payload.len() == items.len() => {
                        for (item, ty) in items.iter().zip(&payload) {
                            self.bind_pattern(state, item, ty, roots);
                        }
                    }
                    _ => {
                        let ty = payload.into_iter().next().unwrap_or(Type::Unknown);
                        self.bind_pattern(state, data, &ty, roots);
                    }
                }
                Vec::new()
            }
            _ => Vec::new(),
        };
        for (name, ty) in named {
            let carries = self.index.carries(&ty);
            let slot = self.declare(state, node(pattern), &name.name, Rc::new(ty));
            if carries {
                self.add_views(state, slot, roots);
            }
        }
    }

    /// Walks a loop until its head state stops growing. Facts only add up,
    /// and there are finitely many, so it does.
    fn walk_loop(
        &mut self,
        state: &mut State,
        condition: Option<&'a ast::Expression>,
        increment: Option<&'a ast::Expression>,
        mut body: impl FnMut(&mut Self, &mut State),
    ) {
        let mut head = state.clone();
        loop {
            let mut path = head.clone();
            if let Some(condition) = condition {
                self.effects(&mut path, condition);
            }
            let mut exit = path.clone();
            let depth = self.scopes.len();
            self.loops.push(Loop { breaks: State::default(), continues: State::default(), depth });
            body(self, &mut path);
            let done = self.loops.pop().expect("the loop pushed above");
            path.join(&done.continues);
            if let Some(increment) = increment {
                self.effects(&mut path, increment);
            }
            exit.join(&done.breaks);
            if !head.join(&path) {
                *state = exit;
                return;
            }
        }
    }

    fn for_in(
        &mut self,
        state: &mut State,
        binding: &'a ast::Identifier,
        iterable: &'a ast::Expression,
        body: &'a ast::Block,
        [item_type, iterator_type]: [&Option<Box<ast::Type>>; 2],
    ) {
        let known = |ty: &Option<Box<ast::Type>>| {
            Rc::new(ty.as_ref().map_or(Type::Unknown, |ty| Type::from_ast(ty)))
        };
        let (item, iterator) = (known(item_type), known(iterator_type));
        self.push_scope();
        let ty = self.ty(iterable);
        let consumed = self.index.consumes_receiver(iterable.span, "into_iter")
            && ty.sequence_element().is_none();
        let mut roots = Roots::new();
        if consumed {
            self.eval(state, iterable, &mut roots);
            self.end_storage(state, iterable, Access::Move);
        } else {
            if is_place(iterable) {
                self.subscripts(state, iterable);
            } else {
                self.eval(state, iterable, &mut roots);
            }
            self.slice_roots(state, iterable, &mut roots);
        }
        // The iterator is an unnamed local that each step reads.
        let slot = self.declare(state, node(body), "", iterator.clone());
        if self.index.carries(&iterator) {
            state.add(slot, &roots);
        }
        self.walk_loop(state, None, None, |walker, state| {
            let mut roots = Roots::new();
            walker.holder_roots(state, slot, &mut roots);
            walker.check_live(state, &roots, &iterator, iterable.span);
            walker.check_fresh(state, slot);
            walker.push_scope();
            let bound = walker.declare(state, node(binding), &binding.name, item.clone());
            if walker.index.carries(&item) {
                walker.add_views(state, bound, &roots);
            }
            walker.block(state, body, None, &mut Roots::new());
            walker.pop_scope(state);
        });
        self.pop_scope(state);
    }

    // ---- Statements -------------------------------------------------------

    fn push_scope(&mut self) {
        self.scopes.push(self.locals.len());
    }

    /// Leaves the innermost scope: its defers run and its locals die.
    fn pop_scope(&mut self, state: &mut State) {
        let depth = self.scopes.len();
        self.exit_scopes(state, depth - 1);
        self.scope_defers.retain(|(at, ..)| *at != depth);
        self.scope_temporaries.retain(|(at, _)| *at != depth);
        let start = self.scopes.pop().expect("a scope to leave");
        self.locals.truncate(start);
    }

    /// Does to `state` what leaving every scope past `depth` does, innermost
    /// first, without leaving them: the path `return` and `break` take.
    fn exit_scopes(&mut self, state: &mut State, depth: usize) {
        for level in (depth + 1..=self.scopes.len()).rev() {
            if !state.reachable {
                return;
            }
            let defers: Vec<_> =
                self.scope_defers.iter().rev().filter(|(at, ..)| *at == level).copied().collect();
            for (_, deferred, visible) in defers {
                // The body sees the locals visible where it was written.
                let hidden = self.locals.split_off(visible.min(self.locals.len()));
                self.push_scope();
                self.statement(state, deferred);
                self.pop_scope(state);
                self.locals.extend(hidden);
            }
            let end = self.scopes.get(level).copied().unwrap_or(self.locals.len());
            for position in (self.scopes[level - 1]..end).rev() {
                let slot = self.locals[position].1;
                if !self.slot(slot).is_static {
                    self.run_destructor(state, slot);
                    self.check_destructor(state, slot);
                    state.dead.insert(slot);
                }
            }
            let ended = self.scope_temporaries.iter().filter(|(at, _)| *at == level);
            state.dead.extend(ended.map(|(_, slot)| *slot));
        }
    }

    /// Walks a block and appends the roots of the value it yields.
    fn block(
        &mut self,
        state: &mut State,
        block: &'a ast::Block,
        target: Option<&Type>,
        out: &mut Roots,
    ) {
        self.push_scope();
        if let Some((last, rest)) = block.statements.split_last() {
            for statement in rest {
                self.statement(state, statement);
            }
            match &last.kind {
                ast::StatementKind::Expression(value) => self.eval_as(state, value, target, out),
                _ => self.statement(state, last),
            }
        }
        self.pop_scope(state);
    }

    fn statement(&mut self, state: &mut State, statement: &'a ast::Statement) {
        if !state.reachable {
            return;
        }
        match &statement.kind {
            ast::StatementKind::Block(block) => self.block(state, block, None, &mut Roots::new()),
            ast::StatementKind::Expression(expr) => self.effects(state, expr),
            ast::StatementKind::Let(binding) => self.let_statement(state, binding, statement.span),
            ast::StatementKind::Return(value) => {
                if let Some(value) = value {
                    let mut roots = Roots::new();
                    let returns = self.returns.clone();
                    self.eval_into(state, value, Some(&returns), &mut roots);
                    let escapes = match returns {
                        Type::Pointer { .. } => self.is_local_address(state, value),
                        _ => self.index.carries(&returns) && self.first_local(&roots).is_some(),
                    };
                    if escapes {
                        self.report(value.span, msg::RETURNED_REFERENCE_ESCAPES.to_string());
                    }
                }
                self.exit_scopes(state, 0);
                state.reachable = false;
            }
            ast::StatementKind::Break | ast::StatementKind::Continue => {
                if let Some(depth) = self.loops.last().map(|frame| frame.depth) {
                    self.exit_scopes(state, depth);
                    if let Some(frame) = self.loops.last_mut() {
                        match statement.kind {
                            ast::StatementKind::Continue => frame.continues.join(state),
                            _ => frame.breaks.join(state),
                        };
                    }
                }
                state.reachable = false;
            }
            ast::StatementKind::Defer(deferred) => {
                // It runs when its scope exits, on every path out.
                let entry = (self.scopes.len(), deferred.as_ref(), self.locals.len());
                let known = |other: &(usize, &ast::Statement, usize)| {
                    other.0 == entry.0 && std::ptr::eq(other.1, entry.1)
                };
                if !self.scope_defers.iter().any(known) {
                    self.scope_defers.push(entry);
                }
            }
        }
    }

    fn let_statement(&mut self, state: &mut State, binding: &'a ast::LetStatement, span: Span) {
        let mut declared = binding.type_annotation.as_ref().map(Type::from_ast);
        // The type checker writes the type of an inferred `let r = &x;` out,
        // without a span.
        if binding.type_annotation.as_ref().is_some_and(|ty| ty.span == Span::default())
            && let Some(value) = &binding.initializer
        {
            declared = declared.map(|ty| self.as_borrow(ty, value));
        }
        let mut fields = Vec::new();
        let mut roots = Roots::new();
        let mut by_field = false;
        if let Some(value) = &binding.initializer {
            by_field = !binding.is_static && self.eval_fields(state, value, &mut fields);
            if !by_field {
                self.eval_into(state, value, declared.as_ref(), &mut roots);
            }
        }
        let ty = match (declared, &binding.initializer) {
            (Some(ty), _) => Rc::new(ty),
            (None, Some(value)) => self.ty(value),
            (None, None) => Rc::new(Type::Unknown),
        };
        let ast::PatternKind::Identifier(name) = &binding.pattern.kind else {
            return self.bind_pattern(state, &binding.pattern, &ty, &roots);
        };
        let slot = self.declare(state, node(binding), &name.name, ty.clone());
        self.slots[slot as usize].is_const = !binding.is_mutable;
        self.slots[slot as usize].is_static = binding.is_static;
        if holds_task(&ty) {
            self.pins.insert(slot, Pin::Task);
        }
        for place in lock_guard_places(&name.name, binding.initializer.as_ref()) {
            self.pins.insert(slot, Pin::Lock);
            let mut locked = Roots::new();
            self.view_of_place(state, place, true, false, &mut locked);
            // `lock view as n` locks what `view` points at.
            self.value_roots(state, place, &mut locked);
            state.add(slot, &locked);
        }
        if by_field {
            self.store_fields(state, slot, &fields, span);
        } else if self.index.carries(&ty) {
            if binding.is_static {
                let place = Place { external: true, global: true, ..Place::default() };
                self.store(state, &place, true, &roots, &ty, span);
            } else {
                self.add_views(state, slot, &roots);
            }
        }
    }

    /// Evaluates an initializer that names its fields one by one, so a read
    /// of `h.b` does not see `.a`'s views. A nested one (`.inner = { .a = x
    /// }`) is walked the same way. Returns false, evaluating nothing, for
    /// any other value.
    fn eval_fields(
        &mut self,
        state: &mut State,
        value: &'a ast::Expression,
        out: &mut Vec<(Vec<&'a str>, Rc<Type>, Roots)>,
    ) -> bool {
        let Some(fields) = named_fields(value) else {
            return false;
        };
        let owner = self.ty(value);
        let mut held = Vec::new();
        for (name, value) in fields {
            let mut nested = Vec::new();
            if self.eval_fields(state, value, &mut nested) {
                let roots: Vec<Root> =
                    nested.iter().flat_map(|(_, _, roots)| roots.iter().copied()).collect();
                held.push(self.hold(state, value, &roots));
                out.extend(nested.into_iter().map(|(mut path, ty, roots)| {
                    path.insert(0, name);
                    (path, ty, roots)
                }));
            } else {
                let mut roots = Roots::new();
                let target = self.index.member(&owner, name).filter(is_shared_view);
                self.eval_into(state, value, target.as_ref(), &mut roots);
                held.push(self.hold(state, value, &roots));
                out.push((vec![name], self.ty(value), roots));
            }
        }
        for slot in held {
            self.release(state, slot);
        }
        self.capture(state, value);
        true
    }

    fn store_fields(
        &mut self,
        state: &mut State,
        holder: SlotId,
        fields: &[(Vec<&'a str>, Rc<Type>, Roots)],
        span: Span,
    ) {
        for (path, ty, roots) in fields {
            if roots.is_empty() {
                continue;
            }
            let slot =
                path.iter().fold(holder, |slot, name| self.field_slot(slot, name, ty.clone()));
            let place = Place { roots: vec![slot], ..Place::default() };
            self.store(state, &place, false, roots, ty, span);
        }
    }

    /// `target = value`: the value's views move into the target's storage.
    /// Storing a whole local or field path replaces its views; storing part
    /// of one adds to them.
    fn assign(
        &mut self,
        state: &mut State,
        target: &'a ast::Expression,
        value: &'a ast::Expression,
        compound: bool,
    ) {
        let holder = if compound { None } else { self.holder(target) };
        let ty = self.ty(target);
        let mut fields = Vec::new();
        let mut roots = Roots::new();
        let by_field = holder.is_some() && self.eval_fields(state, value, &mut fields);
        if !by_field {
            self.eval_into(state, value, Some(&ty), &mut roots);
        }
        // Overwriting a whole local does not read the view it held.
        if holder.is_none() {
            self.subscripts(state, target);
        }
        // `a += b` on an `&mut M` changes what `a` refers to, like a method that
        // takes `&mut self`.
        if compound && matches!(*ty, Type::Reference { .. }) {
            self.check_mutable_receiver(state, target, "");
            self.access(state, target, target.span, Access::Borrow);
            if !roots.is_empty() {
                self.store_into_pointee(state, target, &roots, target.span, true);
            }
            return;
        }
        let mut place = self.place(state, target);
        if place.readonly {
            self.report(target.span, msg::CANNOT_WRITE_THROUGH_SHARED.to_string());
        } else if let Some(message) = place.roots.iter().find_map(|root| {
            let direct = !place.indirect && !place.external;
            self.unwritable(
                *root,
                if direct {
                    msg::cannot_assign_const
                } else {
                    msg::cannot_write_const_through_view
                },
            )
        }) {
            self.report(target.span, message);
        }
        self.access(state, target, target.span, Access::Assign);
        for slot in place.roots.iter().copied().filter(|slot| !compound && !is_marker(*slot)) {
            if self.slot(slot).ty == ty {
                self.run_destructor(state, slot);
            }
        }
        if let Some(object) = indexed(target)
            && owns_storage(self.ty(object).strip_refs())
        {
            self.access(state, object, target.span, Access::AssignElement);
        }
        if let Some(holder) = holder {
            self.forget_tree(state, holder);
            // The assignment drops an owner's old value, so its views end
            // even when it was live. That goes for the ones the new value
            // just took: `b = { .view = b.items.as_slice(), ... }`.
            let owned = self.index.is_owned(&self.slot(holder).ty);
            self.revive_tree(state, holder, owned);
            if owned {
                let kept = fields.iter_mut().map(|(_, _, roots)| roots).chain([&mut roots]);
                for root in kept.flatten() {
                    if self.enclosing(root.slot).any(|slot| slot == holder) {
                        root.slot = self.tombstone(state, root.slot);
                    }
                }
            }
            // A lambda's captures outlive the call that assigns one.
            place =
                Place { roots: vec![holder], external: self.slot(holder).lent, ..Place::default() };
        } else if !compound {
            // `p.r = q` through a `&mut` points that `r` elsewhere too.
            let named = match *ty {
                Type::Reference { .. } => self.named_place(state, target),
                _ => self.named_storage(state, target),
            };
            if let Some(slot) = named {
                self.detach_tree(state, slot);
                let taken = fields.iter_mut().map(|(_, _, roots)| roots).chain([&mut roots]);
                for roots in taken {
                    roots.retain(|root| !self.is_behind_reference(root.slot, slot));
                }
            }
        }
        if by_field {
            self.store_fields(state, place.roots[0], &fields, target.span);
        } else if self.index.carries(&ty) {
            self.store(state, &place, place.external, &roots, &ty, target.span);
        }
    }
}

/// Whether a value of type `ty` reads what it views, so that a `&mut` stored as
/// one is only shared.
fn is_shared_view(ty: &Type) -> bool {
    matches!(ty, Type::Reference { is_mutable: false, .. })
}

/// What the first index of place `expr` reads: `a.items` in `a.items[0].n`.
fn indexed(expr: &ast::Expression) -> Option<&ast::Expression> {
    match expr.kind.as_ref() {
        ast::ExpressionKind::Index { object, .. } => Some(indexed(object).unwrap_or(object)),
        ast::ExpressionKind::FieldAccess { object, .. } => indexed(object),
        _ => None,
    }
}

/// `x` or `self.items`, for a message.
fn place_name(expr: &ast::Expression) -> String {
    match expr.kind.as_ref() {
        ast::ExpressionKind::Identifier(name) => name.name.clone(),
        ast::ExpressionKind::FieldAccess { object, field } => match place_name(object) {
            // A capture goes by the name it was captured under.
            owner if owner.starts_with(LAMBDA_TYPE_PREFIX) => field.name.clone(),
            owner => format!("{owner}.{}", field.name),
        },
        ast::ExpressionKind::Unary { operand, .. } => place_name(operand),
        _ => String::new(),
    }
}

fn binds(pattern: &ast::Pattern, name: &str) -> bool {
    match &pattern.kind {
        ast::PatternKind::Identifier(bound) | ast::PatternKind::Move(bound) => bound.name == name,
        ast::PatternKind::Tuple(items) => items.iter().any(|item| binds(item, name)),
        ast::PatternKind::Enum { data: Some(data), .. } => binds(data, name),
        _ => false,
    }
}

/// The value of each `return` in `block`; None for one that has none.
fn returned_values<'a>(block: &'a ast::Block, out: &mut Vec<Option<&'a ast::Expression>>) {
    fn in_expression<'a>(expr: &'a ast::Expression, out: &mut Vec<Option<&'a ast::Expression>>) {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Block(block)
            | ast::ExpressionKind::While { body: block, .. }
            | ast::ExpressionKind::For { body: block, .. }
            | ast::ExpressionKind::ForIn { body: block, .. } => returned_values(block, out),
            ast::ExpressionKind::If { then_branch, else_branch, .. } => {
                returned_values(then_branch, out);
                if let Some(else_branch) = else_branch {
                    returned_values(else_branch, out);
                }
            }
            ast::ExpressionKind::Match { arms, .. } => {
                arms.iter().for_each(|arm| in_expression(&arm.body, out));
            }
            _ => {}
        }
    }
    for statement in &block.statements {
        match &statement.kind {
            ast::StatementKind::Return(value) => out.push(value.as_ref()),
            ast::StatementKind::Block(block) => returned_values(block, out),
            ast::StatementKind::Expression(expr) => in_expression(expr, out),
            _ => {}
        }
    }
}

/// The places a `lock` block's guard points into: sync_sugar lowers `lock
/// state.get() as n` to `let __lock_N__n_guard = state.get().lock();`, which
/// locks `state`. `lock get(&owner)` locks into each place the call borrows.
/// Empty for a temporary such as `lock create()`, which no local owns.
fn lock_guard_places<'a>(
    name: &str,
    initializer: Option<&'a ast::Expression>,
) -> Vec<&'a ast::Expression> {
    let Some(initializer) = initializer.filter(|_| crate::sync_sugar::is_lock_guard(name)) else {
        return Vec::new();
    };
    let mut place = initializer;
    while let ast::ExpressionKind::MethodCall { receiver, .. } = place.kind.as_ref() {
        place = receiver;
    }
    let ast::ExpressionKind::Call { arguments, .. } = place.kind.as_ref() else {
        return if is_place(place) { vec![place] } else { Vec::new() };
    };
    arguments
        .iter()
        .filter_map(|argument| match argument.kind.as_ref() {
            ast::ExpressionKind::Reference { expression, .. } if is_place(expression) => {
                Some(expression.as_ref())
            }
            _ => None,
        })
        .collect()
}
