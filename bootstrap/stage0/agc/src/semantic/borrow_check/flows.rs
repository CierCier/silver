//! What a call does with the views its arguments hold: which of the places that
//! its arguments lead to may hold, afterwards, a view that another one held.
//!
//! The walker cannot see this at a call. `p.link()` with `self.a = self.b` in
//! its body leaves `p.a` holding what `p.b` did. So each body gets a summary, a
//! list of `Flow`s, and the walker applies it to the call's arguments. A
//! summary ignores the order of statements and never forgets a store, so it can
//! only claim too much. A module publishes the summaries of its functions,
//! since a cached module has no bodies. A callee without one, such as a
//! function pointer or a trait bound's method, may do anything its parameters
//! allow (`unknown`).

use std::collections::VecDeque;
use std::rc::Rc;

use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};

use crate::parser::ast::{self, ExpressionKind as E};
use crate::types::Type;

use super::index::{Callable, Index, callable_bounds, called_as, owns_storage};
use super::is_place;

/// One step from a value to a place it leads to.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum Step {
    Field(String),
    /// Through a reference, a raw pointer, or to an element.
    Deref,
}

/// A place that a parameter leads to: `self.a` is `[Deref, Field("a")]` of
/// parameter 0.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Path {
    pub parameter: usize,
    pub steps: Vec<Step>,
    /// It stands for everything the place leads to as well.
    pub deep: bool,
}

/// A call may store what `source` holds, or its address, in `target`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Flow {
    pub target: Path,
    pub source: Path,
    pub is_address: bool,
    /// Only a function value that the callee was given can do this.
    pub is_called: bool,
}

/// What is known of the views that a call passes on.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct Summary {
    pub flows: Vec<Flow>,
    /// What the result can view through the parameters.
    pub returned: Vec<Returned>,
}

impl Summary {
    /// How the result can view something through `parameter`.
    pub(super) fn returned(&self, parameter: usize) -> impl Iterator<Item = Through> {
        let found = self.returned.iter().filter(move |returned| returned.parameter == parameter);
        found.map(|returned| returned.through)
    }
}

/// The result of a call can view something through this parameter.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Returned {
    pub parameter: usize,
    pub through: Through,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum Through {
    /// What a view that the parameter holds points at.
    Held,
    /// What the parameter refers to, or memory that this owns.
    Own,
    /// The same, but the result only has a raw pointer to it.
    Raw,
}

/// Paths are cut here, which makes them deep, so that a walk over a linked list
/// ends.
const MAX_STEPS: usize = 5;
/// A set of origins, or a summary, past this size falls back to whole
/// parameters.
const MAX_ORIGINS: usize = 48;

/// What a function may do that is known only by its signature: store what any
/// argument that `leads` to views holds in whatever a `writable` one leads to. It
/// is trusted not to make an argument refer to itself.
pub(super) fn unknown(writable: &[bool], leads: &[bool], is_called: bool) -> Vec<Flow> {
    let path = |parameter, steps| Path { parameter, steps, deep: true };
    let mut flows = Vec::new();
    for target in (0..writable.len()).filter(|target| writable[*target]) {
        for source in (0..leads.len()).filter(|source| leads[*source]) {
            let steps = if source == target { vec![Step::Deref] } else { Vec::new() };
            let (target, source) = (path(target, Vec::new()), path(source, steps));
            flows.push(Flow { target, source, is_address: false, is_called });
        }
    }
    flows
}

#[derive(Clone, Debug, PartialEq)]
enum Base {
    Parameter(usize),
    /// A variable, or a temporary, of the body.
    Local(String),
}

#[derive(Clone, Debug, PartialEq)]
struct Place {
    base: Base,
    steps: Vec<Step>,
    deep: bool,
}

impl Place {
    fn local(name: &str) -> Self {
        Place { base: Base::Local(name.to_string()), steps: Vec::new(), deep: false }
    }

    fn then(mut self, step: Step) -> Self {
        if self.deep {
            return self;
        }
        if self.steps.len() == MAX_STEPS {
            self.deep = true;
        } else {
            self.steps.push(step);
        }
        self
    }

    fn deep(mut self) -> Self {
        self.deep = true;
        self
    }

    /// The memory behind a pointer in this place, if a variable of the body
    /// holds it: it counts as the variable's own, as in a new `Vec`.
    fn owned(self) -> Option<Self> {
        matches!(self.base, Base::Local(_)).then(|| self.then(Step::Deref))
    }

    /// Whether this stands for `other` too.
    fn covers(&self, other: &Place) -> bool {
        self == other
            || (self.deep && self.base == other.base && other.steps.starts_with(&self.steps))
    }
}

/// A value: what `place` held when the call began, or its address.
#[derive(Clone, Debug, PartialEq)]
struct Origin {
    place: Place,
    is_address: bool,
    /// It views what the place refers to or owns, not only what it holds.
    is_own: bool,
    /// It is a raw pointer. The memory behind one that a value holds counts as
    /// the value's own, so a view that is made of it is an own one.
    is_raw: bool,
}

impl Origin {
    /// The place this value points at.
    fn pointee(self) -> Place {
        if self.is_address { self.place } else { self.place.then(Step::Deref) }
    }

    fn deep(self) -> Self {
        Origin { place: self.place.deep(), ..self }
    }

    /// This value without the address that it may be itself.
    fn contents(self) -> Self {
        if self.is_address {
            Origin { place: self.place.deep(), is_address: false, is_own: false, is_raw: false }
        } else {
            self.deep()
        }
    }

    /// The view that is made of this value.
    fn viewed(self) -> Self {
        Origin { is_own: self.is_own || self.is_raw, ..self }
    }

    fn field(self, name: &str) -> Self {
        // An address was stored whole in the value the field is read from.
        if self.is_address {
            return self;
        }
        Origin { place: self.place.then(Step::Field(name.to_string())), ..self }
    }
}

type Origins = Vec<Origin>;

/// Adds `origin` unless one that is there stands for it.
fn insert(origins: &mut Origins, origin: Origin) -> bool {
    let is_covered = origins.iter().any(|known| {
        known.is_address == origin.is_address
            && (known.is_own || (!origin.is_own && known.is_raw == origin.is_raw))
            && known.place.covers(&origin.place)
    });
    if !is_covered {
        origins.push(origin);
    }
    !is_covered
}

/// As `insert`, and past `MAX_ORIGINS` keeps only what each origin is based on. A
/// function with many parameters can still have more than that.
fn add(origins: &mut Origins, origin: Origin) -> bool {
    if !insert(origins, origin) {
        return false;
    }
    if origins.len() > MAX_ORIGINS {
        for origin in std::mem::take(origins) {
            let place = Place { steps: Vec::new(), deep: true, ..origin.place };
            insert(origins, Origin { place, ..origin });
        }
    }
    true
}

fn union(origins: &mut Origins, more: Origins) {
    more.into_iter().for_each(|origin| {
        add(origins, origin);
    });
}

/// Where a path leads from an argument: a value, or places in memory.
enum At {
    Values(Origins),
    Places(Vec<Place>),
}

/// What identifies a body.
type Body = usize;

fn body_id(body: &ast::Block) -> Body {
    std::ptr::from_ref(body) as Body
}

/// The summaries found so far.
#[derive(Default)]
pub(super) struct Summaries(FxHashMap<Body, Rc<Summary>>);

impl Summaries {
    /// The summary of `callable`, or None if neither its body nor its module says.
    pub(super) fn of<'a>(
        &mut self,
        index: &Index<'a>,
        callable: Callable<'a>,
    ) -> Option<Rc<Summary>> {
        if let Some(published) = callable.published {
            return Some(published.clone());
        }
        let root = body_id(callable.body?);
        if !self.0.contains_key(&root) {
            self.solve(index, callable);
        }
        self.0.get(&root).cloned()
    }

    /// Finds the summaries of `root` and all it calls, together: each starts
    /// empty and grows until none changes, which also settles recursion.
    fn solve<'a>(&mut self, index: &Index<'a>, root: Callable<'a>) {
        let Some(body) = root.body else { return };
        let mut open: FxHashMap<Body, Rc<Summary>> = FxHashMap::default();
        let mut callables = FxHashMap::from_iter([(body_id(body), root)]);
        let mut callers: FxHashMap<Body, Vec<Body>> = FxHashMap::default();
        let mut pending = VecDeque::from([body_id(body)]);
        while let Some(id) = pending.pop_front() {
            let callable = callables[&id];
            let mut analysis = Analysis {
                index,
                known: &self.0,
                open: &open,
                callees: Vec::new(),
                locals: FxHashMap::default(),
                hidden: Vec::new(),
                bounds: callable_bounds(&callable.generics),
                parameters: callable.parameters.len(),
                return_type: callable.return_type.map(Type::from_ast),
                summary: Summary::default(),
                changed: true,
            };
            analysis.run(callable);
            let (callees, summary) = (analysis.callees, analysis.summary);
            for callee in callees {
                let Some(body) = callee.body.map(body_id) else { continue };
                let known = callers.entry(body).or_default();
                if !known.contains(&id) {
                    known.push(id);
                }
                if let std::collections::hash_map::Entry::Vacant(entry) = callables.entry(body) {
                    entry.insert(callee);
                    pending.push_front(body);
                }
            }
            if open.get(&id).is_none_or(|known| **known != summary) {
                open.insert(id, summary.into());
                for caller in callers.get(&id).into_iter().flatten() {
                    if !pending.contains(caller) {
                        pending.push_back(*caller);
                    }
                }
            }
        }
        self.0.extend(open);
    }
}

struct Analysis<'a, 'b> {
    index: &'b Index<'a>,
    known: &'b FxHashMap<Body, Rc<Summary>>,
    open: &'b FxHashMap<Body, Rc<Summary>>,
    callees: Vec<Callable<'a>>,
    /// What each variable may hold. One that shadows another shares its entry.
    locals: FxHashMap<String, Origins>,
    /// The names declared in the body.
    hidden: Vec<String>,
    /// The type parameters that are functions.
    bounds: Vec<(String, Type)>,
    /// How many parameters the body has.
    parameters: usize,
    return_type: Option<Type>,
    summary: Summary,
    changed: bool,
}

/// A call's operand: the value passed, its type, and the parameter's.
struct Operand {
    value: Origins,
    ty: Type,
    target: Option<Type>,
}

impl<'a> Analysis<'a, '_> {
    fn run(&mut self, callable: Callable<'a>) {
        let Some(body) = callable.body else { return };
        for (position, parameter) in callable.parameters.iter().enumerate() {
            let place = Place { base: Base::Parameter(position), steps: Vec::new(), deep: false };
            self.locals.insert(
                parameter.name.name.clone(),
                vec![Origin { place, is_address: false, is_own: false, is_raw: false }],
            );
        }
        while std::mem::take(&mut self.changed) {
            self.block(body);
            for parameter in callable.parameters {
                self.destroy(
                    Place::local(&parameter.name.name),
                    &Type::from_ast(&parameter.param_type),
                );
            }
        }
    }

    /// Notes what destroying the value of `ty` in `place` stores. The body may
    /// do that to any value that it is given or makes.
    fn destroy(&mut self, place: Place, ty: &Type) {
        if is_address(ty) || !self.index.may_hold_mutable(ty) {
            return;
        }
        for (drop, is_part) in self.index.destructors_of(ty) {
            let place = if is_part { place.clone().deep() } else { place.clone() };
            let value = vec![Origin { place, is_address: true, is_own: false, is_raw: false }];
            let ty = Type::Reference { is_mutable: true, inner: Box::new(ty.clone()) };
            self.apply(Some(drop), vec![Operand { value, ty, target: None }], false);
        }
    }

    fn ty(&self, expr: &ast::Expression) -> Type {
        expr.ty.get().map_or(Type::Unknown, |ty| Type::from_ast(&ty))
    }

    /// Whether a value of `ty` can lead to a view.
    fn matters(&self, ty: &Type) -> bool {
        matches!(ty, Type::Pointer { .. } | Type::Unknown) || self.index.may_carry(ty)
    }

    fn assign(&mut self, name: &str, value: Origins) {
        let known = self.locals.entry(name.to_string()).or_default();
        for origin in value {
            self.changed |= add(known, origin);
        }
    }

    // ---- Places -----------------------------------------------------------

    /// What `place` holds.
    fn read(&self, place: Place) -> Origins {
        let Base::Local(name) = &place.base else {
            return vec![Origin { place, is_address: false, is_own: false, is_raw: false }];
        };
        let mut values = Origins::new();
        for origin in self.locals.get(name).into_iter().flatten().cloned() {
            let mut origin = origin;
            for step in &place.steps {
                origin = match step {
                    Step::Field(field) => origin.field(field),
                    Step::Deref => origin,
                };
            }
            add(&mut values, if place.deep { origin.deep() } else { origin });
        }
        values
    }

    fn store(&mut self, place: Place, values: &[Origin], is_called: bool) {
        if values.is_empty() {
            return;
        }
        match &place.base {
            Base::Local(name) => {
                let name = name.clone();
                // What it leads to is written as well.
                let reached = if place.deep {
                    self.locals.get(&name).cloned().unwrap_or_default()
                } else {
                    Vec::new()
                };
                self.assign(&name, values.to_vec());
                for origin in reached {
                    if matches!(origin.place.base, Base::Parameter(_)) {
                        self.store(origin.pointee().deep(), values, is_called);
                    }
                }
            }
            Base::Parameter(parameter) => {
                let target =
                    Path { parameter: *parameter, steps: place.steps.clone(), deep: place.deep };
                for origin in values {
                    self.flow(&target, origin.clone(), is_called, &mut Vec::new());
                }
            }
        }
    }

    fn flow(&mut self, target: &Path, origin: Origin, is_called: bool, seen: &mut Vec<String>) {
        let parameter = match &origin.place.base {
            Base::Parameter(parameter) => *parameter,
            // The address of a local that is kept is reported where it is
            // stored. What the local holds may be kept too.
            Base::Local(name) => {
                if origin.place.deep && !seen.contains(name) {
                    seen.push(name.clone());
                    for held in self.read(origin.place) {
                        self.flow(target, held, is_called, seen);
                    }
                }
                return;
            }
        };
        // A value that refers to itself is not followed: it is sound as long as
        // it stays in place, which only a type's own methods can tell.
        let is_address = origin.is_address && parameter != target.parameter;
        if origin.is_address && !is_address && !origin.place.deep {
            return;
        }
        let source = Path { parameter, steps: origin.place.steps, deep: origin.place.deep };
        let flow = Flow { target: target.clone(), source, is_address, is_called };
        let is_noop = !flow.is_address && !flow.source.deep && flow.source == flow.target;
        let covers = |known: &Path, path: &Path| {
            known == path
                || (known.deep
                    && known.parameter == path.parameter
                    && path.steps.starts_with(&known.steps))
        };
        let is_known = self.summary.flows.iter().any(|known| {
            known.is_address == flow.is_address
                && (known.is_called == flow.is_called || !known.is_called)
                && covers(&known.target, &flow.target)
                && covers(&known.source, &flow.source)
        });
        if is_noop || is_known {
            return;
        }
        self.summary.flows.push(flow);
        self.changed = true;
        if self.summary.flows.len() > MAX_ORIGINS {
            let mut coarse: Vec<Flow> = Vec::new();
            for Flow { target, source, is_address, is_called } in
                std::mem::take(&mut self.summary.flows)
            {
                let whole = |path: Path| {
                    // What the parameter refers to, not the parameter.
                    let steps = path
                        .steps
                        .into_iter()
                        .take_while(|step| *step == Step::Deref)
                        .take(1)
                        .collect();
                    Path { steps, deep: true, ..path }
                };
                let flow =
                    Flow { target: whole(target), source: whole(source), is_address, is_called };
                if !coarse.contains(&flow) {
                    coarse.push(flow);
                }
            }
            self.summary.flows = coarse;
        }
    }

    /// Notes that the body returns `values`.
    fn returns(&mut self, values: Origins, seen: &mut Vec<String>) {
        for origin in values {
            match origin.place.base.clone() {
                Base::Parameter(parameter) => {
                    let through = match origin {
                        Origin { is_address: true, .. } | Origin { is_own: true, .. } => {
                            Through::Own
                        }
                        Origin { is_raw: true, .. } => Through::Raw,
                        _ => Through::Held,
                    };
                    let returned = Returned { parameter, through };
                    if !self.summary.returned.contains(&returned) {
                        self.summary.returned.push(returned);
                        self.changed = true;
                    }
                }
                Base::Local(name) if !seen.contains(&name) => {
                    seen.push(name);
                    let held = self.read(origin.place.deep());
                    self.returns(held, seen);
                }
                Base::Local(_) => {}
            }
        }
    }

    /// Whether `target(value)` makes a pointer of a number, which can be any
    /// address that the body was given.
    fn is_made_pointer(&self, target: &ast::Expression, value: &ast::Expression) -> bool {
        matches!(self.ty(target), Type::Pointer { .. } | Type::Unknown)
            && matches!(self.ty(value), Type::Primitive(ty) if ty != ast::PrimitiveType::Str)
            && !matches!(value.kind.as_ref(), E::Literal(_))
    }

    fn any_parameter(&self) -> Origins {
        let place =
            |parameter| Place { base: Base::Parameter(parameter), steps: Vec::new(), deep: true };
        let origin = |parameter| Origin {
            place: place(parameter),
            is_address: false,
            is_own: true,
            is_raw: false,
        };
        (0..self.parameters).map(origin).collect()
    }

    /// The places `expr` names.
    fn places(&mut self, expr: &'a ast::Expression) -> Vec<Place> {
        match expr.kind.as_ref() {
            E::Identifier(name) if self.is_local(&name.name) => vec![Place::local(&name.name)],
            // A global: the walker checks what is kept in one.
            E::Identifier(_) => Vec::new(),
            E::FieldAccess { object, field } => {
                let places = if is_address(&self.ty(object)) {
                    self.pointees(object)
                } else {
                    self.places(object)
                };
                places
                    .into_iter()
                    .map(|place| place.then(Step::Field(field.name.clone())))
                    .collect()
            }
            E::Index { object, index } => {
                self.eval(index);
                let ty = self.ty(object);
                if is_address(&ty) || matches!(ty, Type::Slice { .. }) {
                    self.pointees(object)
                } else if matches!(ty, Type::Array { .. } | Type::Tuple(_)) {
                    self.places(object)
                } else {
                    self.places(object).into_iter().map(|place| place.then(Step::Deref)).collect()
                }
            }
            E::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
                self.pointees(operand)
            }
            _ => {
                let value = self.eval(expr);
                let name = format!("#{}", std::ptr::from_ref(expr) as usize);
                self.assign(&name, value);
                vec![Place::local(&name)]
            }
        }
    }

    fn is_local(&self, name: &str) -> bool {
        self.locals.contains_key(name) || self.hidden.iter().any(|hidden| hidden == name)
    }

    fn pointees(&mut self, expr: &'a ast::Expression) -> Vec<Place> {
        let mut pointees: Vec<Place> = self.eval(expr).into_iter().map(Origin::pointee).collect();
        // Memory that a raw pointer or a view of it leads to can be new.
        if is_place(expr) && matches!(self.ty(expr), Type::Pointer { .. } | Type::Slice { .. }) {
            let places = self.places(expr).into_iter().filter_map(Place::owned);
            pointees.extend(places);
        }
        pointees
    }

    fn address(&mut self, expr: &'a ast::Expression) -> Origins {
        self.places(expr)
            .into_iter()
            .map(|place| Origin { place, is_address: true, is_own: false, is_raw: false })
            .collect()
    }

    // ---- Expressions ------------------------------------------------------

    fn eval(&mut self, expr: &'a ast::Expression) -> Origins {
        let mut value = self.eval_any(expr);
        let ty = self.ty(expr);
        if value.is_empty() || !self.matters(&ty) {
            return Origins::new();
        }
        let is_raw = matches!(ty, Type::Pointer { .. } | Type::Unknown);
        let is_reference = matches!(ty, Type::Reference { .. });
        for origin in &mut value {
            let is_parameter = matches!(origin.place.base, Base::Parameter(_))
                && origin.place.steps.is_empty()
                && !origin.place.deep;
            origin.is_raw |= is_raw;
            origin.is_own |= is_reference && is_parameter;
        }
        if !self.index.may_hold_raw(&ty) {
            value.retain(|origin| !origin.is_raw || origin.is_own || origin.is_address);
        }
        if !is_place(expr) && !is_address(&ty) && self.index.may_hold_mutable(&ty) {
            let name = format!("#{}", std::ptr::from_ref(expr) as usize);
            self.assign(&name, value.clone());
            self.destroy(Place::local(&name), &ty);
        }
        value
    }

    fn all(&mut self, items: impl IntoIterator<Item = &'a ast::Expression>) -> Origins {
        let mut values = Origins::new();
        for item in items {
            let value = self.eval(item);
            union(&mut values, value);
        }
        values
    }

    fn eval_any(&mut self, expr: &'a ast::Expression) -> Origins {
        match expr.kind.as_ref() {
            E::Literal(_) | E::TypeName(_) | E::Lambda { .. } => Origins::new(),
            E::Identifier(name) => self.read(Place::local(&name.name)),
            E::FieldAccess { object, field } => {
                let ty = self.ty(object);
                let value = self.eval(object);
                if is_address(&ty) {
                    let mut read = Origins::new();
                    for origin in value {
                        union(
                            &mut read,
                            self.read(origin.pointee().then(Step::Field(field.name.clone()))),
                        );
                    }
                    read
                } else if matches!(ty, Type::Slice { .. }) {
                    value
                } else {
                    value.into_iter().map(|origin| origin.field(&field.name)).collect()
                }
            }
            E::Index { .. } | E::Unary { operator: ast::UnaryOperator::Dereference, .. } => {
                let mut read = Origins::new();
                for place in self.places(expr) {
                    union(&mut read, self.read(place));
                }
                read
            }
            E::Reference { expression, .. } => self.address(expression),
            E::Unary { operand, .. } => self.eval(operand),
            E::Slice { object, start, end } => {
                self.all([start, end].into_iter().flatten().map(AsRef::as_ref));
                self.lent(object).into_iter().map(Origin::viewed).collect()
            }
            E::Move(inner) | E::Comptime(inner) => self.eval(inner),
            E::Cast { expression, .. } => self.converted(expr, expression),
            E::Wait(task) => self.eval(task).into_iter().map(Origin::deep).collect(),
            E::Launch(call) => self.eval_any(call),
            E::Call { function, arguments } => {
                match expr.converted().or_else(|| expr.user_cast_operand()) {
                    Some(operand) => self.converted(expr, operand),
                    None => self.call(expr, function, arguments),
                }
            }
            E::MethodCall { receiver, method, arguments } => {
                self.method_call(expr, receiver, &method.name, arguments)
            }
            E::Array(items) | E::Tuple(items) | E::EnumVariant { fields: items, .. } => {
                self.all(items)
            }
            E::StructLiteral { fields, .. } => self.all(fields.iter().map(|field| &field.value)),
            E::Initializer { items } => self.all(items.iter().map(|item| match item {
                ast::InitializerItem::Positional(value)
                | ast::InitializerItem::Field { value, .. }
                | ast::InitializerItem::Index { value, .. } => value,
            })),
            E::Ternary { condition, then_expr, else_expr } => {
                self.eval(condition);
                self.all([then_expr.as_ref(), else_expr.as_ref()])
            }
            E::UnwrapOr { value, fallback } => self.all([value.as_ref(), fallback.as_ref()]),
            E::If { condition, then_branch, else_branch } => {
                self.eval(condition);
                let mut value = self.block(then_branch);
                if let Some(branch) = else_branch {
                    let other = self.block(branch);
                    union(&mut value, other);
                }
                value
            }
            E::Block(block) => self.block(block),
            E::Match { expression, arms } => {
                let scrutinee = self.eval(expression);
                let mut value = Origins::new();
                for arm in arms {
                    self.bind(&arm.pattern, &scrutinee);
                    for test in arm.tests() {
                        self.eval(test);
                    }
                    let result = self.eval(&arm.body);
                    union(&mut value, result);
                }
                value
            }
            E::Binary { left, operator, right } if operator.is_assignment() => {
                let ty = self.ty(left);
                let value = self.lent_as(right, Some(&ty));
                if *operator != ast::BinaryOperator::Assign || self.matters(&ty) {
                    let places = self.places(left);
                    let is_raw = matches!(ty, Type::Pointer { .. });
                    for place in places {
                        // The value that it replaces is destroyed.
                        self.destroy(place.clone(), &ty);
                        // A raw pointer does not borrow.
                        if !is_raw || matches!(place.base, Base::Local(_)) {
                            self.store(place, &value, false);
                        }
                    }
                }
                Origins::new()
            }
            E::Binary { left, right, .. } => self.all([left.as_ref(), right.as_ref()]),
            E::While { condition, body } => {
                self.eval(condition);
                self.block(body);
                Origins::new()
            }
            E::For { init, condition, increment, body } => {
                self.let_statement(init);
                self.eval(condition);
                self.eval(increment);
                self.block(body);
                Origins::new()
            }
            E::ForIn { binding, iterable, body, item_type, iterator_type, .. } => {
                let of = |ty: &Option<Box<ast::Type>>| {
                    ty.as_ref().map_or(Type::Unknown, |ty| Type::from_ast(ty))
                };
                let (item, iterator) = (of(item_type), of(iterator_type));
                let iterable = self.lent(iterable);
                let name = format!("#{}", std::ptr::from_ref(expr) as usize);
                self.assign(&name, iterable.into_iter().map(Origin::deep).collect());
                if self.matters(&iterator) {
                    let value = vec![Origin {
                        place: Place::local(&name),
                        is_address: true,
                        is_own: false,
                        is_raw: false,
                    }];
                    let next = self.index.method(expr.span, &iterator, "next");
                    let ty = Type::Reference { is_mutable: true, inner: Box::new(iterator) };
                    self.apply(next, vec![Operand { value, ty, target: None }], false);
                }
                let items = self.result(self.read(Place::local(&name)), self.index.may_view(&item));
                self.declare(&binding.name);
                if self.matters(&item) {
                    self.assign(&binding.name, items);
                }
                self.block(body);
                Origins::new()
            }
            E::Asm { inputs, .. } => {
                self.all(inputs);
                Origins::new()
            }
            E::MacroCall { name, args } => {
                if matches!(name.name.as_str(), "size" | "align") {
                    return Origins::new();
                }
                let operands: Vec<Operand> = args
                    .iter()
                    .filter_map(|argument| match argument {
                        ast::MacroArg::Expression(argument) => Some(argument),
                        _ => None,
                    })
                    .map(|argument| self.operand(argument, None))
                    .collect();
                let mut value = Origins::new();
                operands.iter().for_each(|operand| union(&mut value, operand.value.clone()));
                if matches!(name.name.as_str(), "memcpy" | "memmove") {
                    self.apply(None, operands, false);
                }
                value
            }
        }
    }

    fn converted(&mut self, expr: &'a ast::Expression, operand: &'a ast::Expression) -> Origins {
        let value = self.lent(operand);
        if self.is_made_pointer(expr, operand) {
            return self.any_parameter();
        }
        if matches!(self.ty(expr), Type::Pointer { .. }) {
            return value;
        }
        value.into_iter().map(Origin::viewed).collect()
    }

    /// The value of `expr`, or the view that it converts to.
    fn lent(&mut self, expr: &'a ast::Expression) -> Origins {
        if !owns_storage(&self.ty(expr)) {
            return self.eval(expr);
        }
        // Its address leads to what it holds too.
        self.address(expr).into_iter().map(Origin::deep).collect()
    }

    fn lent_as(&mut self, expr: &'a ast::Expression, target: Option<&Type>) -> Origins {
        match target {
            Some(Type::Slice { .. } | Type::Reference { .. } | Type::Pointer { .. })
                if owns_storage(&self.ty(expr)) =>
            {
                self.lent(expr)
            }
            _ => self.eval(expr),
        }
    }

    fn declare(&mut self, name: &str) {
        if !self.is_local(name) {
            self.hidden.push(name.to_string());
        }
    }

    fn bind(&mut self, pattern: &ast::Pattern, value: &Origins) {
        match &pattern.kind {
            ast::PatternKind::Identifier(name) | ast::PatternKind::Move(name) => {
                self.declare(&name.name);
                // A payload matched through a reference is read from there.
                let mut bound = value.clone();
                union(&mut bound, value.iter().cloned().map(Origin::contents).collect());
                self.assign(&name.name, bound);
            }
            ast::PatternKind::Tuple(items) => items.iter().for_each(|item| self.bind(item, value)),
            ast::PatternKind::Enum { data: Some(data), .. } => self.bind(data, value),
            _ => {}
        }
    }

    // ---- Statements -------------------------------------------------------

    fn block(&mut self, block: &'a ast::Block) -> Origins {
        let mut value = Origins::new();
        for statement in &block.statements {
            value = self.statement(statement);
        }
        value
    }

    fn statement(&mut self, statement: &'a ast::Statement) -> Origins {
        match &statement.kind {
            ast::StatementKind::Block(block) => {
                self.block(block);
            }
            ast::StatementKind::Expression(expr) => return self.eval(expr),
            ast::StatementKind::Let(binding) => self.let_statement(binding),
            ast::StatementKind::Return(Some(value)) => {
                let target = self.return_type.clone();
                let mut values = self.lent_as(value, target.as_ref());
                if !target.is_some_and(|ty| self.matters(&ty)) {
                    values.clear();
                }
                self.returns(values, &mut Vec::new());
            }
            ast::StatementKind::Defer(deferred) => {
                self.statement(deferred);
            }
            _ => {}
        }
        Origins::new()
    }

    fn let_statement(&mut self, binding: &'a ast::LetStatement) {
        let target = binding.type_annotation.as_ref().map(Type::from_ast);
        let value = binding
            .initializer
            .as_ref()
            .map(|value| self.lent_as(value, target.as_ref()))
            .unwrap_or_default();
        match &binding.pattern.kind {
            ast::PatternKind::Identifier(name) => {
                self.declare(&name.name);
                self.assign(&name.name, value);
            }
            _ => self.bind(&binding.pattern, &value),
        }
    }

    // ---- Calls ------------------------------------------------------------

    fn operand(&mut self, expr: &'a ast::Expression, target: Option<Type>) -> Operand {
        let value = self.lent_as(expr, target.as_ref());
        // `&x` has the type of a raw pointer on its own.
        let ty = match (expr.kind.as_ref(), self.ty(expr)) {
            (E::Reference { is_mutable, .. }, Type::Pointer { inner, .. }) => {
                Type::Reference { is_mutable: *is_mutable, inner }
            }
            (_, ty) => ty,
        };
        Operand { value, ty, target }
    }

    fn arguments(
        &mut self,
        callable: Option<Callable<'a>>,
        skip: usize,
        arguments: &'a [ast::Expression],
    ) -> Vec<Operand> {
        let parameters =
            callable.and_then(|callable| callable.parameters.get(skip..)).unwrap_or_default();
        let targets =
            parameters.iter().map(|parameter| Some(Type::from_ast(&parameter.param_type)));
        arguments
            .iter()
            .zip(targets.chain(std::iter::repeat(None)))
            .map(|(argument, target)| self.operand(argument, target))
            .collect()
    }

    fn call(
        &mut self,
        expr: &'a ast::Expression,
        function: &'a ast::Expression,
        arguments: &'a [ast::Expression],
    ) -> Origins {
        let is_named = matches!(function.kind.as_ref(), E::Identifier(name) if !self.is_local(&name.name))
            || matches!(function.kind.as_ref(), E::TypeName(_));
        let callable = self.index.function(expr).filter(|_| is_named);
        let mut operands = self.arguments(callable, 0, arguments);
        if !is_named
            && let Some(Type::Function { params, .. }) = called_as(&self.ty(function), &self.bounds)
        {
            operands
                .iter_mut()
                .zip(params)
                .for_each(|(operand, param)| operand.target = Some(param));
        }
        let mut value = self.passed_on(callable, &operands, expr);
        if !is_named {
            // What the function value itself writes to is noted where the
            // function value is made or passed on (`Kept`).
            let function = self.eval(function);
            union(&mut value, function.clone());
            operands.push(Operand { value: function, ty: Type::Unit, target: None });
        }
        self.apply(callable, operands, !is_named);
        self.result(value, self.returns_address(callable, expr))
    }

    fn method_call(
        &mut self,
        expr: &'a ast::Expression,
        receiver: &'a ast::Expression,
        method: &str,
        arguments: &'a [ast::Expression],
    ) -> Origins {
        let is_static = match receiver.kind.as_ref() {
            E::TypeName(_) => true,
            E::Identifier(name) => !self.is_local(&name.name) && self.index.is_type(&name.name),
            _ => false,
        };
        let ty = self.ty(receiver);
        let callable = if is_static {
            self.index.function(expr).filter(|callable| callable.name == method)
        } else {
            self.index.method(expr.span, &ty, method).filter(|callable| callable.takes_receiver)
        };
        let mut operands = Vec::new();
        if !is_static {
            let target =
                callable.map(|callable| Type::from_ast(&callable.parameters[0].param_type));
            let mut operand =
                if is_address(&ty) || target.as_ref().is_some_and(|target| !is_address(target)) {
                    self.operand(receiver, target)
                } else {
                    Operand { value: self.address(receiver), ty, target }
                };
            if operand.target.is_none() && !is_address(&operand.ty) {
                // An unknown method may take `&mut self`.
                operand.target =
                    Some(Type::Reference { is_mutable: true, inner: Box::new(operand.ty.clone()) });
            }
            operands.push(operand);
        }
        operands.extend(self.arguments(callable, usize::from(!is_static), arguments));
        let value = self.passed_on(callable, &operands, expr);
        self.apply(callable, operands, false);
        let is_view = self.returns_address(callable, expr);
        self.result(value, is_view)
    }

    /// What the `operands` give that the result of `callable` can hold.
    fn passed_on(
        &mut self,
        callable: Option<Callable<'a>>,
        operands: &[Operand],
        call: &ast::Expression,
    ) -> Origins {
        let ty = self.ty(call);
        let variant = match call.kind.as_ref() {
            E::Call { function, .. } => match function.kind.as_ref() {
                E::Identifier(name) => Some(&name.name),
                _ => None,
            },
            E::MethodCall { method, .. } => Some(&method.name),
            _ => None,
        };
        // A variant holds what it is given.
        if callable.is_none()
            && variant.is_some_and(|name| !self.index.payload(&ty, name).is_empty())
        {
            let mut value = Origins::new();
            operands.iter().for_each(|operand| union(&mut value, operand.value.clone()));
            return value;
        }
        let summary = callable.and_then(|callable| self.summary(callable));
        let mut value = Origins::new();
        for (position, operand) in operands.iter().enumerate() {
            let passed = operand.target.as_ref().unwrap_or(&operand.ty);
            let returned: Vec<Through> = match &summary {
                Some(summary) => summary.returned(position).collect(),
                None => self.index.assumed(passed, &ty).into_iter().collect(),
            };
            let is_address = is_address(passed) && !lends_slice(&operand.ty);
            for through in returned {
                for origin in operand.value.iter().cloned() {
                    if through == Through::Own {
                        let is_own = origin.is_own || summary.is_none();
                        add(&mut value, Origin { is_own, ..origin }.viewed());
                        continue;
                    }
                    // What was passed leads to the views that the result has.
                    let values =
                        if is_address { self.read(origin.pointee().deep()) } else { vec![origin] };
                    for origin in values {
                        let is_raw = origin.is_raw || through == Through::Raw;
                        add(&mut value, Origin { is_raw, ..origin.deep() });
                    }
                }
            }
        }
        value
    }

    /// What is known of `callable` so far, or None if nothing says.
    fn summary(&mut self, callable: Callable<'a>) -> Option<Rc<Summary>> {
        if let Some(published) = callable.published {
            return Some(published.clone());
        }
        let id = body_id(callable.body?);
        if let Some(known) = self.known.get(&id) {
            return Some(known.clone());
        }
        self.callees.push(callable);
        Some(self.open.get(&id).cloned().unwrap_or_default())
    }

    /// Whether the result of `call` may be the address of an argument, and not
    /// only a view that one holds.
    fn returns_address(&self, callable: Option<Callable>, call: &ast::Expression) -> bool {
        let declared = callable.and_then(|callable| callable.return_type).map(Type::from_ast);
        declared.is_none_or(|ty| self.index.may_view(&ty)) && self.index.may_view(&self.ty(call))
    }

    /// A result that may be any of `values`, or anything they lead to. One that
    /// is no view of its own is not the address of an argument.
    fn result(&self, values: Origins, is_view: bool) -> Origins {
        let mut result = Origins::new();
        for origin in values {
            add(&mut result, if is_view { origin.deep() } else { origin.contents() });
        }
        result
    }

    fn apply(&mut self, callable: Option<Callable<'a>>, operands: Vec<Operand>, is_called: bool) {
        let types: Vec<Type> = operands.iter().map(|operand| operand.ty.clone()).collect();
        let summary = callable.and_then(|callable| self.summary(callable));
        let summary = summary.unwrap_or_else(|| {
            let writable = |operand: &Operand| {
                let ty = operand.target.as_ref().unwrap_or(&operand.ty);
                matches!(ty, Type::Pointer { .. } | Type::Reference { is_mutable: true, .. })
                    || self.index.may_hold_mutable(ty)
            };
            let leads = |operand: &Operand| {
                self.index.leads_to_views(operand.target.as_ref().unwrap_or(&operand.ty))
            };
            let writable: Vec<bool> = operands.iter().map(writable).collect();
            let leads: Vec<bool> = operands.iter().map(leads).collect();
            let flows = unknown(&writable, &leads, is_called);
            Summary { flows, returned: Vec::new() }.into()
        });
        let lambdas = self.lambda_flows(&types);
        for flow in &summary.flows {
            if flow.is_called && lambdas.as_ref().is_some_and(|flows| !writes_argument(flows)) {
                continue;
            }
            let (Some(target), Some(source)) =
                (operands.get(flow.target.parameter), operands.get(flow.source.parameter))
            else {
                continue;
            };
            let targets = match self.follow(&target.value, &flow.target.steps) {
                At::Places(places) => places,
                At::Values(values) if flow.target.deep => {
                    values.into_iter().map(Origin::pointee).collect()
                }
                // A store in the callee's own copy.
                At::Values(_) => continue,
            };
            let mut values = Origins::new();
            match self.follow(&source.value, &flow.source.steps) {
                At::Values(found) => {
                    // A raw pointer is no view, but what it points to may hold some.
                    let is_raw = matches!(
                        source.target.as_ref().unwrap_or(&source.ty),
                        Type::Pointer { .. }
                    );
                    let found = found
                        .into_iter()
                        .map(|origin| if is_raw { origin.contents() } else { origin });
                    union(&mut values, found.collect());
                }
                At::Places(places) if flow.is_address => {
                    union(
                        &mut values,
                        places
                            .into_iter()
                            .map(|place| Origin {
                                place,
                                is_address: true,
                                is_own: false,
                                is_raw: false,
                            })
                            .collect(),
                    );
                }
                At::Places(places) => {
                    places.into_iter().for_each(|place| union(&mut values, self.read(place)))
                }
            }
            if flow.source.deep {
                values = values.into_iter().map(Origin::deep).collect();
            }
            for place in targets {
                let place = if flow.target.deep { place.deep() } else { place };
                self.store(place, &values, flow.is_called);
            }
        }
        // A lambda that the callee was given may store what it is passed, or
        // what it captured, in a capture.
        for (position, operand) in operands.iter().enumerate() {
            let flows = self.lambda_flows(&types[position..=position]);
            if !flows.is_some_and(|flows| flows.iter().any(|flow| flow.target.parameter == 0)) {
                continue;
            }
            let mut values = Origins::new();
            for (other, source) in operands.iter().enumerate() {
                let value = source.value.iter().cloned();
                if other == position {
                    union(&mut values, value.map(Origin::contents).collect());
                } else {
                    union(&mut values, value.map(Origin::deep).collect());
                }
            }
            for origin in operand.value.clone() {
                self.store(origin.pointee().deep(), &values, false);
            }
        }
    }

    /// The flows of the lambdas in `types`, or None if there are none.
    fn lambda_flows(&mut self, types: &[Type]) -> Option<Vec<Flow>> {
        let lambdas: Vec<Callable> = types.iter().flat_map(|ty| self.index.lambdas(ty)).collect();
        if lambdas.is_empty() {
            return None;
        }
        let mut flows = Vec::new();
        for lambda in lambdas {
            let Some(id) = lambda.body.map(body_id) else { continue };
            if let Some(known) = self.known.get(&id).or_else(|| self.open.get(&id)) {
                flows.extend(known.flows.iter().cloned());
            }
            if !self.known.contains_key(&id) {
                self.callees.push(lambda);
            }
        }
        Some(flows)
    }

    fn follow(&self, value: &Origins, steps: &[Step]) -> At {
        let mut at = At::Values(value.clone());
        for step in steps {
            at = match (step, at) {
                (Step::Field(name), At::Values(values)) => {
                    At::Values(values.into_iter().map(|origin| origin.field(name)).collect())
                }
                (step @ Step::Field(_), At::Places(places)) => {
                    At::Places(places.into_iter().map(|place| place.then(step.clone())).collect())
                }
                (Step::Deref, At::Values(values)) => {
                    At::Places(values.into_iter().map(Origin::pointee).collect())
                }
                (Step::Deref, At::Places(places)) => {
                    let mut reached = Vec::new();
                    for place in places {
                        reached.extend(self.read(place.clone()).into_iter().map(Origin::pointee));
                        reached.extend(place.owned());
                    }
                    At::Places(reached)
                }
            };
        }
        at
    }
}

/// Whether a lambda with `flows` stores anything in an argument, its first
/// parameter being what it captured.
pub(super) fn writes_argument(flows: &[Flow]) -> bool {
    flows.iter().any(|flow| flow.target.parameter > 0)
}

/// Whether a method of `Slice` runs on a view of a `ty`, and not on what it holds.
pub(super) fn lends_slice(ty: &Type) -> bool {
    matches!(ty.referent(), Type::Array { .. } | Type::Tuple(_))
}

fn is_address(ty: &Type) -> bool {
    matches!(ty, Type::Reference { .. } | Type::Pointer { .. })
}
