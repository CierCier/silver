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

/// Paths are cut here, which makes them deep, so that a walk over a linked list
/// ends.
const MAX_STEPS: usize = 5;
/// A set of origins, or a summary, past this size falls back to whole
/// parameters.
const MAX_ORIGINS: usize = 48;

/// What a function may do that is known only by its signature: store what any
/// argument holds in whatever a `writable` one leads to. It is trusted not to
/// make an argument refer to itself.
pub(super) fn unknown(writable: &[bool], is_called: bool) -> Vec<Flow> {
    let path = |parameter, steps| Path { parameter, steps, deep: true };
    let mut flows = Vec::new();
    for target in (0..writable.len()).filter(|target| writable[*target]) {
        for source in 0..writable.len() {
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
            Origin { place: self.place.deep(), is_address: false }
        } else {
            self.deep()
        }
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

fn add(origins: &mut Origins, origin: Origin) -> bool {
    if origins
        .iter()
        .any(|known| known.is_address == origin.is_address && known.place.covers(&origin.place))
    {
        return false;
    }
    origins.push(origin);
    if origins.len() > MAX_ORIGINS {
        let all = std::mem::take(origins);
        for Origin { place, is_address } in all {
            let coarse = Place { steps: Vec::new(), deep: true, ..place };
            add(origins, Origin { place: coarse, is_address });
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
pub(super) struct Summaries(FxHashMap<Body, Rc<[Flow]>>);

impl Summaries {
    /// The flows of `callable`, or None if neither its body nor its module says.
    pub(super) fn of<'a>(
        &mut self,
        index: &Index<'a>,
        callable: Callable<'a>,
    ) -> Option<Rc<[Flow]>> {
        if let Some(published) = callable.published {
            return Some(published.into());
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
        let mut open: FxHashMap<Body, Rc<[Flow]>> = FxHashMap::default();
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
                flows: Vec::new(),
                changed: true,
            };
            analysis.run(callable);
            let (callees, flows) = (analysis.callees, analysis.flows);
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
            if open.get(&id).is_none_or(|known| known.len() != flows.len() || **known != *flows) {
                open.insert(id, flows.into());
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
    known: &'b FxHashMap<Body, Rc<[Flow]>>,
    open: &'b FxHashMap<Body, Rc<[Flow]>>,
    callees: Vec<Callable<'a>>,
    /// What each variable may hold. One that shadows another shares its entry.
    locals: FxHashMap<String, Origins>,
    /// The names declared in the body.
    hidden: Vec<String>,
    /// The type parameters that are functions.
    bounds: Vec<(String, Type)>,
    flows: Vec<Flow>,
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
            self.locals
                .insert(parameter.name.name.clone(), vec![Origin { place, is_address: false }]);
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
            let value = vec![Origin { place, is_address: true }];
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
            return vec![Origin { place, is_address: false }];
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
        let is_known = self.flows.iter().any(|known| {
            known.is_address == flow.is_address
                && (known.is_called == flow.is_called || !known.is_called)
                && covers(&known.target, &flow.target)
                && covers(&known.source, &flow.source)
        });
        if is_noop || is_known {
            return;
        }
        self.flows.push(flow);
        self.changed = true;
        if self.flows.len() > MAX_ORIGINS {
            let mut coarse: Vec<Flow> = Vec::new();
            for Flow { target, source, is_address, is_called } in std::mem::take(&mut self.flows) {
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
            self.flows = coarse;
        }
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
        self.places(expr).into_iter().map(|place| Origin { place, is_address: true }).collect()
    }

    // ---- Expressions ------------------------------------------------------

    fn eval(&mut self, expr: &'a ast::Expression) -> Origins {
        let value = self.eval_any(expr);
        let ty = self.ty(expr);
        if value.is_empty() || !self.matters(&ty) {
            return Origins::new();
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
                self.lent(object)
            }
            E::Move(inner) | E::Comptime(inner) => self.eval(inner),
            E::Cast { expression, .. } => self.lent(expression),
            E::Wait(task) => self.eval(task).into_iter().map(Origin::deep).collect(),
            E::Launch(call) => self.eval_any(call),
            E::Call { function, arguments } => {
                match expr.converted().or_else(|| expr.user_cast_operand()) {
                    Some(operand) => self.lent(operand),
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
                    let value = vec![Origin { place: Place::local(&name), is_address: true }];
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
                self.eval(value);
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
        let mut value = Origins::new();
        operands.iter().for_each(|operand| union(&mut value, operand.value.clone()));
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
        let mut value = Origins::new();
        operands.iter().for_each(|operand| union(&mut value, operand.value.clone()));
        self.apply(callable, operands, false);
        let is_view = self.returns_address(callable, expr);
        self.result(value, is_view)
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
        let summary = callable.and_then(|callable| {
            if let Some(published) = callable.published {
                return Some(published.into());
            }
            let id = body_id(callable.body?);
            if let Some(known) = self.known.get(&id) {
                return Some(known.clone());
            }
            self.callees.push(callable);
            Some(self.open.get(&id).cloned().unwrap_or_default())
        });
        let flows = summary.unwrap_or_else(|| {
            let writable = |operand: &Operand| {
                let ty = operand.target.as_ref().unwrap_or(&operand.ty);
                matches!(ty, Type::Pointer { .. } | Type::Reference { is_mutable: true, .. })
                    || self.index.may_hold_mutable(ty)
            };
            unknown(&operands.iter().map(writable).collect::<Vec<_>>(), is_called).into()
        });
        let lambdas = self.lambda_flows(&types);
        for flow in flows.iter() {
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
                            .map(|place| Origin { place, is_address: true })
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
                flows.extend(known.iter().cloned());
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

fn is_address(ty: &Type) -> bool {
    matches!(ty, Type::Reference { .. } | Type::Pointer { .. })
}
