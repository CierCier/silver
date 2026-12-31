//! Static memory-safety findings on raw pointers: constant out-of-bounds
//! indexes, null dereference, use after free, double free, leaks and returned
//! stack addresses.
//!
//! Only definite bugs are reported, so a local's state is forgotten as soon as
//! two paths disagree or its pointer leaves the function's sight.

use std::ops::Range;

use crate::const_fold::{ConstEnv, ConstIntShape, ConstOperand, fold_const_int};
use crate::diagnostics::{Diagnostic, DiagnosticCode, messages as msg};
use crate::lexer::Span;
use crate::parser::ast::{
    self, BinaryOperator as Op, Expression, ExpressionKind as E, StatementKind as S, TypeKind,
};
use crate::semantic::const_generics::flow::{assignment, pattern_names};

const ALLOCATORS: [&str; 10] = [
    "alloc",
    "alloc_n",
    "alloc_array",
    "alloc_uninit_n",
    "try_alloc",
    "try_alloc_n",
    "malloc",
    "calloc",
    "silver_rt_alloc",
    "silver_rt_alloc_zeroed",
];
const RELEASERS: [&str; 3] = ["free", "mem_free_impl", "silver_rt_dealloc"];

/// Checks the functions `file` declares among the first `source_items` items.
/// `leaks` also reports allocations that are never released.
pub fn check_program(
    program: &ast::Program,
    file: u32,
    source_items: usize,
    leaks: bool,
) -> Vec<Diagnostic> {
    let mut checker = Checker { leaks, ..Checker::default() };
    let items = program.items.iter().take(source_items);
    for item in items.filter(|item| item.span.file == file) {
        match &item.kind {
            ast::ItemKind::Function(f) => {
                checker.function(&f.parameters, f.return_type.as_ref(), &f.body);
            }
            ast::ItemKind::Impl(block) => {
                for member in &block.items {
                    match member {
                        ast::ImplItemKind::Function(f) => {
                            checker.function(&f.parameters, f.return_type.as_ref(), &f.body);
                        }
                        ast::ImplItemKind::Cast(cast) => {
                            checker.function(&cast.parameters, Some(&cast.target_type), &cast.body);
                        }
                        ast::ImplItemKind::AssociatedType(_) => {}
                    }
                }
            }
            _ => {}
        }
    }
    checker.findings
}

/// What is known about the pointer a local holds.
#[derive(Debug, Clone, Copy, Default, PartialEq)]
enum State<'a> {
    #[default]
    Unknown,
    Null,
    /// Owns the allocation made at this site.
    Heap(Span),
    /// Released at this site.
    Freed(Span),
    /// Points into a local, named with its declaration unless paths disagree.
    Stack(Option<(&'a str, Span)>),
    /// Someone else may free or keep it.
    Escaped,
}

struct Local<'a> {
    name: &'a str,
    declared: Span,
    /// Declared by a statement of this function and not `static`: its storage
    /// dies with the function and its allocation is the function's to release.
    owned: bool,
}

/// The states where control left a loop body early.
#[derive(Default)]
struct Loop<'a> {
    locals: usize,
    defers: usize,
    breaks: Option<Vec<State<'a>>>,
    continues: Option<Vec<State<'a>>>,
}

/// The locals whose pointer an expression's value carries.
type Carried = Vec<usize>;

#[derive(Default)]
struct Checker<'a> {
    leaks: bool,
    returns_pointer: bool,
    locals: Vec<Local<'a>>,
    /// Parallel to `locals`.
    states: Vec<State<'a>>,
    /// False after a `return`, `break`, `continue` or an impossible branch.
    live: bool,
    /// Pending `defer` statements with the number of locals each can see.
    defers: Vec<(&'a ast::Statement, usize)>,
    /// Locals declared after the running `defer`, which it cannot name.
    hidden: Range<usize>,
    loops: Vec<Loop<'a>>,
    /// Set while a loop is run to a fixed point, before the reporting pass.
    quiet: bool,
    /// Allocation sites already reported as leaked.
    leaked: Vec<Span>,
    findings: Vec<Diagnostic>,
}

impl<'a> Checker<'a> {
    fn function(
        &mut self,
        parameters: &'a [ast::Parameter],
        return_type: Option<&ast::Type>,
        body: &'a ast::Block,
    ) {
        self.locals.clear();
        self.states.clear();
        self.live = true;
        self.returns_pointer =
            return_type.is_some_and(|ty| matches!(ty.kind.as_ref(), TypeKind::Pointer(_)));
        for parameter in parameters {
            self.declare(&parameter.name, false);
        }
        self.block(body);
    }

    fn declare(&mut self, name: &'a ast::Identifier, owned: bool) {
        self.locals.push(Local { name: &name.name, declared: name.span, owned });
        self.states.push(State::Unknown);
    }

    fn declare_pattern(&mut self, pattern: &'a ast::Pattern, owned: bool) {
        let mut names = Vec::new();
        pattern_names(pattern, &mut names);
        names.into_iter().for_each(|name| self.declare(name, owned));
    }

    fn find(&self, name: &str) -> Option<usize> {
        (0..self.locals.len())
            .rev()
            .find(|slot| !self.hidden.contains(slot) && self.locals[*slot].name == name)
    }

    /// The local `expression` reads, through casts and `move`.
    fn local(&self, expression: &Expression) -> Option<usize> {
        match uncast(expression).kind.as_ref() {
            E::Identifier(name) => self.find(&name.name),
            _ => None,
        }
    }

    /// A deferred statement runs at several exits, so one finding can recur.
    fn report(
        &mut self,
        code: DiagnosticCode,
        span: Span,
        message: impl Into<String>,
        note_span: Span,
        note: impl Into<String>,
    ) {
        let message = message.into();
        let repeated =
            || self.findings.iter().any(|old| old.span == Some(span) && old.message == message);
        if !self.quiet && !repeated() {
            let finding = Diagnostic::warning(span, message).with_code(code);
            self.findings.push(finding.with_note(Some(note_span), Some(note.into())));
        }
    }

    /// The current states of the first `len` locals, if control gets here.
    fn exit(&self, len: usize) -> Option<Vec<State<'a>>> {
        self.live.then(|| self.states[..len].to_vec())
    }

    fn enter(&mut self, states: Option<Vec<State<'a>>>) {
        self.live = states.is_some();
        if let Some(states) = states {
            self.states[..states.len()].copy_from_slice(&states);
        }
    }

    fn join(
        &self,
        left: Option<Vec<State<'a>>>,
        right: Option<Vec<State<'a>>>,
    ) -> Option<Vec<State<'a>>> {
        let (mut left, right) = match (left, right) {
            (Some(left), Some(right)) => (left, right),
            (left, right) => return left.or(right),
        };
        for (into, other) in left.iter_mut().zip(right) {
            *into = match (*into, other) {
                // Keep the allocation not yet reported, so a leak reported on
                // one path cannot hide the other path's.
                (State::Heap(site), State::Heap(second)) if self.leaked.contains(&site) => {
                    State::Heap(second)
                }
                (State::Stack(first), State::Stack(second)) if first != second => {
                    State::Stack(None)
                }
                (first, second)
                    if std::mem::discriminant(&first) == std::mem::discriminant(&second) =>
                {
                    first
                }
                (State::Freed(_) | State::Escaped, _) | (_, State::Freed(_) | State::Escaped) => {
                    State::Escaped
                }
                _ => State::Unknown,
            };
        }
        Some(left)
    }

    /// Runs two alternative paths from here and joins where they end.
    fn fork(&mut self, first: impl FnOnce(&mut Self), second: impl FnOnce(&mut Self)) {
        let len = self.locals.len();
        let before = self.exit(len);
        first(self);
        let after = self.exit(len);
        self.enter(before);
        second(self);
        let joined = self.join(after, self.exit(len));
        self.enter(joined);
    }

    /// Runs `body`, then its deferred statements and the leak check for the
    /// locals it declared.
    fn scope(&mut self, end: Span, body: impl FnOnce(&mut Self)) {
        let (locals, defers) = (self.locals.len(), self.defers.len());
        body(self);
        if self.live {
            self.leave(locals, defers, end);
        }
        self.defers.truncate(defers);
        self.locals.truncate(locals);
        self.states.truncate(locals);
    }

    /// Leaves every scope above the given depths, as at `end`.
    fn leave(&mut self, locals: usize, defers: usize, end: Span) {
        let pending = self.defers.split_off(defers);
        for (index, (statement, visible)) in pending.iter().enumerate().rev() {
            let hidden = std::mem::replace(&mut self.hidden, *visible..self.locals.len());
            self.defers.extend_from_slice(&pending[..index]);
            self.statement(statement);
            self.defers.truncate(defers);
            self.hidden = hidden;
        }
        self.defers.extend(pending);
        if !self.leaks {
            return;
        }
        for slot in locals..self.locals.len() {
            let State::Heap(site) = self.states[slot] else { continue };
            if self.locals[slot].owned && !self.leaked.contains(&site) && !self.quiet {
                self.leaked.push(site);
                let name = self.locals[slot].name;
                self.report(
                    DiagnosticCode::SanitizerLeak(name.to_string()),
                    site,
                    msg::sanitizer_leak(name),
                    end,
                    msg::sanitizer_leak_note(name),
                );
            }
        }
    }

    /// A block used as a value hands its last expression to someone else.
    fn block(&mut self, block: &'a ast::Block) {
        self.scope(block.span, |checker| {
            let mut tail = Carried::new();
            for statement in &block.statements {
                if !checker.live {
                    break;
                }
                tail = checker.statement(statement);
            }
            checker.escape(&tail);
        });
    }

    fn escape(&mut self, carried: &[usize]) {
        for &slot in carried {
            if matches!(self.states.get(slot), Some(State::Heap(_))) {
                self.states[slot] = State::Escaped;
            }
        }
    }

    fn consume(&mut self, expression: &'a Expression) {
        let carried = self.expression(expression);
        self.escape(&carried);
    }

    /// Returns what an expression statement's value carries.
    fn statement(&mut self, statement: &'a ast::Statement) -> Carried {
        match &statement.kind {
            S::Block(block) => self.block(block),
            S::Expression(expression) => return self.expression(expression),
            S::Let(binding) => self.binding(binding, statement.span),
            S::Return(value) => {
                if let Some(value) = value {
                    self.consume(value);
                    if self.returns_pointer {
                        self.stack_escape(value, statement.span);
                    }
                }
                self.leave(0, 0, statement.span);
                self.live = false;
            }
            S::Break => self.jump(statement.span, true),
            S::Continue => self.jump(statement.span, false),
            S::Defer(inner) => self.defers.push((inner, self.locals.len())),
        }
        Carried::new()
    }

    /// `break` or `continue`.
    fn jump(&mut self, span: Span, breaks: bool) {
        let Some(frame) = self.loops.last() else { return };
        let (locals, defers) = (frame.locals, frame.defers);
        self.leave(locals, defers, span);
        let here = self.exit(locals);
        if let Some(mut frame) = self.loops.pop() {
            let states = if breaks { &mut frame.breaks } else { &mut frame.continues };
            *states = self.join(states.take(), here);
            self.loops.push(frame);
        }
        self.live = false;
    }

    fn binding(&mut self, binding: &'a ast::LetStatement, span: Span) {
        let carried = binding.initializer.as_ref().map(|value| self.expression(value));
        self.escape(&carried.unwrap_or_default());
        // A `static` outlives the call, so its initializer says nothing.
        let state = match &binding.initializer {
            Some(value) if !binding.is_static => self.value_state(value, span),
            _ => State::Unknown,
        };
        self.declare_pattern(&binding.pattern, !binding.is_static);
        if matches!(binding.pattern.kind, ast::PatternKind::Identifier(_))
            && let Some(last) = self.states.last_mut()
        {
            *last = state;
        }
    }

    /// The state a local takes from `value`, assigned at `site`.
    fn value_state(&self, value: &Expression, site: Span) -> State<'a> {
        if is_null(value) {
            return State::Null;
        }
        if let Some(target) = self.stack_target(value) {
            return State::Stack(target);
        }
        if let E::Call { function, .. } = uncast(value).kind.as_ref()
            && self.callee(function).is_some_and(|name| is_one_of(name, &ALLOCATORS))
            && is_pointer(uncast(value))
        {
            return State::Heap(site);
        }
        match self.local(value).map(|slot| self.states[slot]) {
            Some(state @ (State::Null | State::Freed(_))) => state,
            _ => State::Unknown,
        }
    }

    /// The local `value` points into, when it is an address of this frame.
    fn stack_target(&self, value: &Expression) -> Option<Option<(&'a str, Span)>> {
        let value = uncast(value);
        let E::Reference { expression, .. } = value.kind.as_ref() else {
            return match self.local(value).map(|slot| self.states[slot]) {
                Some(State::Stack(target)) => Some(target),
                _ => None,
            };
        };
        let mut place = expression.as_ref();
        loop {
            match place.kind.as_ref() {
                E::Identifier(name) => {
                    let local = &self.locals[self.find(&name.name)?];
                    return local.owned.then_some(Some((local.name, local.declared)));
                }
                E::FieldAccess { object, .. } | E::Index { object, .. } => {
                    // Behind a pointer the address is the pointee's.
                    if object.ty.get().is_some_and(|ty| {
                        matches!(
                            ty.kind.as_ref(),
                            TypeKind::Pointer(_) | TypeKind::Reference(_) | TypeKind::Slice(_)
                        )
                    }) {
                        return self.stack_target(object);
                    }
                    place = object;
                }
                _ => return None,
            }
        }
    }

    fn stack_escape(&mut self, value: &Expression, span: Span) {
        let Some(target) = self.stack_target(value) else { return };
        let pointer =
            self.local(value).map(|slot| (self.locals[slot].name, self.locals[slot].declared));
        let message = msg::sanitizer_stack_escape(
            pointer.map(|(name, _)| name),
            target.map(|(name, _)| name),
        );
        let note_span = target.or(pointer).map_or(span, |(_, declared)| declared);
        let note = msg::sanitizer_stack_escape_note(target.map(|(name, _)| name));
        self.report(DiagnosticCode::SanitizerStackEscape, span, message, note_span, note);
    }

    /// The top-level function a call names, unless a local shadows it.
    fn callee<'e>(&self, function: &'e Expression) -> Option<&'e str> {
        match function.kind.as_ref() {
            E::Identifier(name) => self.find(&name.name).is_none().then_some(&name.name),
            _ => None,
        }
    }

    /// A read or write through `pointer`.
    fn access(&mut self, pointer: &Expression, span: Span) {
        if is_null(pointer) {
            let note = msg::SANITIZER_NULL_LITERAL_NOTE;
            self.report(
                DiagnosticCode::SanitizerNull(None),
                span,
                msg::SANITIZER_NULL_LITERAL,
                span,
                note,
            );
            return;
        }
        let Some(slot) = self.local(pointer) else { return };
        let Local { name, declared, .. } = self.locals[slot];
        match self.states[slot] {
            State::Null => {
                let note = msg::sanitizer_null_note(name);
                self.report(
                    DiagnosticCode::SanitizerNull(Some(name.to_string())),
                    span,
                    msg::sanitizer_null(name),
                    declared,
                    note,
                );
            }
            State::Freed(site) => {
                let note = msg::sanitizer_use_after_free_note(name);
                self.report(
                    DiagnosticCode::SanitizerUseAfterFree,
                    span,
                    msg::sanitizer_use_after_free(name),
                    site,
                    note,
                );
            }
            _ => {}
        }
    }

    /// `free(pointer)`.
    fn release(&mut self, pointer: &'a Expression, span: Span) {
        self.expression(pointer);
        let Some(slot) = self.local(pointer) else { return };
        match self.states[slot] {
            State::Freed(site) => {
                let name = self.locals[slot].name;
                let note = msg::sanitizer_double_free_note(name);
                self.report(
                    DiagnosticCode::SanitizerDoubleFree(name.to_string()),
                    span,
                    msg::sanitizer_double_free(name),
                    site,
                    note,
                );
            }
            // Freeing null does nothing.
            State::Null => {}
            _ => self.states[slot] = State::Freed(span),
        }
    }

    /// Taking the address of a local lets its holder free or overwrite it.
    fn address_taken(&mut self, place: &Expression) {
        let mut root = place;
        loop {
            root = match root.kind.as_ref() {
                E::FieldAccess { object, .. } | E::Index { object, .. } => object,
                E::Unary { operand, .. } => operand,
                E::Cast { expression, .. } => expression,
                E::Call { arguments, .. } if is_value_cast(root) => &arguments[0],
                _ => break,
            };
        }
        let E::Identifier(name) = root.kind.as_ref() else { return };
        let Some(slot) = self.find(&name.name) else { return };
        match self.states[slot] {
            State::Heap(_) => self.states[slot] = State::Escaped,
            State::Null | State::Freed(_) | State::Stack(_) if std::ptr::eq(root, place) => {
                self.states[slot] = State::Unknown;
            }
            _ => {}
        }
    }

    /// Marks the paths on which `condition` cannot be `truth` as dead and
    /// learns what it says about null pointers.
    fn guard(&mut self, condition: &Expression, truth: bool) {
        match condition.kind.as_ref() {
            E::Literal(ast::Literal::Bool(value)) => self.live &= *value == truth,
            E::Unary { operator: ast::UnaryOperator::Not, operand } => self.guard(operand, !truth),
            E::Binary { left, operator: operator @ (Op::LogicalAnd | Op::LogicalOr), right } => {
                if (*operator == Op::LogicalAnd) == truth {
                    self.guard(left, truth);
                    self.guard(right, truth);
                }
            }
            E::Binary { left, operator: operator @ (Op::Equal | Op::NotEqual), right } => {
                let pointer = if is_zero(right) {
                    left
                } else if is_zero(left) {
                    right
                } else {
                    return;
                };
                if !is_pointer(uncast(pointer)) {
                    return;
                }
                let Some(slot) = self.local(pointer) else { return };
                if (*operator == Op::NotEqual) == truth {
                    self.live &= self.states[slot] != State::Null;
                } else {
                    self.live &= !matches!(self.states[slot], State::Stack(_));
                    self.states[slot] = State::Null;
                }
            }
            _ => {}
        }
    }

    /// Runs a loop until the state at its head stops changing, then once more
    /// to report. `condition` is absent for `for in`.
    fn repeat(
        &mut self,
        condition: Option<&'a Expression>,
        body: &'a ast::Block,
        step: Option<&'a Expression>,
    ) {
        let len = self.locals.len();
        let quiet = std::mem::replace(&mut self.quiet, true);
        let mut head = self.exit(len);
        loop {
            self.iteration(condition, body, step);
            let next = self.join(head.clone(), self.exit(len));
            let stable = next == head;
            head = next;
            self.enter(head.clone());
            if stable {
                break;
            }
        }
        self.quiet = quiet;
        let (finished, breaks) = self.iteration(condition, body, step);
        let exit = self.join(finished, breaks);
        self.enter(exit);
    }

    /// One pass from the loop head. Returns the states where the condition
    /// ends the loop and where a `break` does.
    fn iteration(
        &mut self,
        condition: Option<&'a Expression>,
        body: &'a ast::Block,
        step: Option<&'a Expression>,
    ) -> (Option<Vec<State<'a>>>, Option<Vec<State<'a>>>) {
        let len = self.locals.len();
        let finished = match condition {
            Some(condition) => {
                self.consume(condition);
                let head = self.exit(len);
                self.guard(condition, false);
                let finished = self.exit(len);
                self.enter(head);
                self.guard(condition, true);
                finished
            }
            None => self.exit(len),
        };
        self.loops.push(Loop { locals: len, defers: self.defers.len(), ..Loop::default() });
        if self.live {
            self.block(body);
        }
        let frame = self.loops.pop().unwrap_or_default();
        let next = self.join(self.exit(len), frame.continues);
        self.enter(next);
        if self.live
            && let Some(step) = step
        {
            self.consume(step);
        }
        (finished, frame.breaks)
    }

    fn assign(&mut self, left: &'a Expression, operator: &Op, right: &'a Expression, span: Span) {
        let slot = match left.kind.as_ref() {
            E::Identifier(name) => self.find(&name.name),
            _ => None,
        };
        let Some(slot) = slot else {
            self.expression(left);
            self.consume(right);
            return;
        };
        let carried = self.expression(right);
        let plain = *operator == Op::Assign;
        if plain && self.local(right) == Some(slot) {
            return;
        }
        // `p = p + 1` loses the allocation; `p = c ? p : q` may keep it.
        let kept =
            plain && carried.contains(&slot) && !matches!(right.kind.as_ref(), E::Binary { .. });
        let lost =
            plain || (is_pointer(left) && matches!(operator, Op::AddAssign | Op::SubtractAssign));
        if let State::Heap(site) = self.states[slot]
            && self.leaks
            && self.locals[slot].owned
            && lost
            && !kept
            && !self.quiet
            && !self.leaked.contains(&site)
        {
            self.leaked.push(site);
            let name = self.locals[slot].name;
            let note = msg::sanitizer_overwrite_note(name);
            self.report(
                DiagnosticCode::SanitizerOverwrite(name.to_string()),
                span,
                msg::sanitizer_overwrite(name),
                site,
                note,
            );
        }
        self.escape(&carried);
        self.states[slot] = if plain { self.value_state(right, span) } else { State::Unknown };
    }

    /// Reports what evaluating `expression` does wrong and returns the locals
    /// whose pointer its value carries.
    fn expression(&mut self, expression: &'a Expression) -> Carried {
        let span = expression.span;
        match expression.kind.as_ref() {
            E::Identifier(name) => return self.find(&name.name).into_iter().collect(),
            E::Cast { expression, .. } | E::Move(expression) => return self.expression(expression),
            E::Call { arguments, .. } if is_value_cast(expression) => {
                return self.expression(&arguments[0]);
            }
            E::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
                if is_pointer(operand) {
                    self.access(operand, span);
                }
                self.expression(operand);
            }
            E::FieldAccess { object, .. } => {
                if is_pointer(object) {
                    self.access(object, span);
                }
                self.expression(object);
            }
            E::Index { object, index } => {
                if is_pointer(object) {
                    self.access(object, span);
                } else if let Some(ty) = object.ty.get()
                    && let TypeKind::Array(array) = ty.kind.as_ref()
                    && let Some(at) = fold_const_int(&mut Literals, index, ConstIntShape::WIDE)
                    && array.size > 0
                    && !(0..i128::from(array.size)).contains(&at)
                {
                    let note = msg::sanitizer_bounds_note(array.size);
                    self.report(
                        DiagnosticCode::SanitizerBounds,
                        span,
                        msg::sanitizer_bounds(at, array.size),
                        span,
                        note,
                    );
                }
                self.expression(object);
                self.consume(index);
            }
            E::Slice { object, start, end } => {
                if is_pointer(object) {
                    self.access(object, span);
                }
                let carried = self.expression(object);
                [start, end].into_iter().flatten().for_each(|bound| self.consume(bound));
                return carried;
            }
            E::Reference { expression, .. } => {
                self.expression(expression);
                self.address_taken(expression);
            }
            E::Binary { left, operator: operator @ (Op::LogicalAnd | Op::LogicalOr), right } => {
                self.consume(left);
                let evaluates = *operator == Op::LogicalAnd;
                self.fork(
                    |checker| checker.guard(left, !evaluates),
                    |checker| {
                        checker.guard(left, evaluates);
                        if checker.live {
                            checker.consume(right);
                        }
                    },
                );
            }
            E::Binary { left, operator, right } => match operator {
                _ if assignment(operator).is_some() => self.assign(left, operator, right, span),
                Op::Add | Op::Subtract => {
                    let mut carried = self.expression(left);
                    carried.extend(self.expression(right));
                    return carried;
                }
                _ => {
                    self.expression(left);
                    self.expression(right);
                }
            },
            E::Ternary { condition, then_expr, else_expr } => {
                self.consume(condition);
                let mut carried = Carried::new();
                let mut other = Carried::new();
                self.fork(
                    |checker| {
                        checker.guard(condition, true);
                        if checker.live {
                            carried = checker.expression(then_expr);
                        }
                    },
                    |checker| {
                        checker.guard(condition, false);
                        if checker.live {
                            other = checker.expression(else_expr);
                        }
                    },
                );
                carried.extend(other);
                return carried;
            }
            E::UnwrapOr { value, fallback } => {
                let mut carried = self.expression(value);
                // The fallback runs only when the value is null.
                let null = is_null(value)
                    || self.local(value).is_some_and(|slot| self.states[slot] == State::Null);
                if null {
                    carried.extend(self.expression(fallback));
                } else if self.stack_target(value).is_none() {
                    let mut other = Carried::new();
                    self.fork(|_| {}, |checker| other = checker.expression(fallback));
                    carried.extend(other);
                }
                return carried;
            }
            E::If { condition, then_branch, else_branch } => {
                self.consume(condition);
                self.fork(
                    |checker| {
                        checker.guard(condition, true);
                        if checker.live {
                            checker.block(then_branch);
                        }
                    },
                    |checker| {
                        checker.guard(condition, false);
                        if checker.live
                            && let Some(block) = else_branch
                        {
                            checker.block(block);
                        }
                    },
                );
            }
            E::Match { expression, arms } => {
                self.consume(expression);
                let len = self.locals.len();
                let mut before = self.exit(len);
                let mut joined = None;
                for arm in arms {
                    self.enter(before);
                    arm.pattern.bounds().for_each(|bound| self.consume(bound));
                    before = self.exit(len);
                    self.enter(before.clone());
                    self.scope(arm.span, |checker| {
                        checker.declare_pattern(&arm.pattern, false);
                        arm.guard.iter().for_each(|guard| checker.consume(guard));
                        checker.consume(&arm.body);
                    });
                    joined = self.join(joined, self.exit(len));
                }
                self.enter(joined);
            }
            E::Block(block) => self.block(block),
            E::While { condition, body } => self.repeat(Some(condition), body, None),
            E::For { init, condition, increment, body } => self.scope(span, |checker| {
                checker.binding(init, span);
                checker.repeat(Some(condition), body, Some(increment));
            }),
            E::ForIn { binding, iterable, body, .. } => {
                self.consume(iterable);
                self.scope(span, |checker| {
                    checker.declare(binding, false);
                    checker.repeat(None, body, None);
                });
            }
            E::Call { function, arguments } => {
                let releases =
                    self.callee(function).is_some_and(|name| is_one_of(name, &RELEASERS));
                match arguments.first() {
                    Some(pointer) if releases && is_pointer(pointer) => {
                        self.release(pointer, span);
                        arguments[1..].iter().for_each(|argument| self.consume(argument));
                    }
                    _ => {
                        self.consume(function);
                        arguments.iter().for_each(|argument| self.consume(argument));
                    }
                }
            }
            E::MacroCall { name, args } => {
                let pointers = match name.name.as_str() {
                    "memcpy" | "memmove" => 2,
                    "memset" => 1,
                    _ => 0,
                };
                for (index, argument) in args.iter().enumerate() {
                    if let ast::MacroArg::Expression(argument) = argument {
                        if index < pointers {
                            self.access(argument, span);
                        }
                        self.consume(argument);
                    }
                }
            }
            _ => expression.for_each_child(&mut |child| self.consume(child)),
        }
        Carried::new()
    }
}

/// Folds indexes made of literals and casts.
struct Literals;

impl ConstEnv for Literals {
    fn shape(&mut self, ty: &ast::Type) -> Option<ConstIntShape> {
        ConstIntShape::primitive(ty)
    }

    fn reference(&mut self, _name: &str) -> Option<ConstOperand> {
        None
    }
}

/// Whether `callee` is one of `names` or a generic instance of one, whose
/// symbol appends `__` and the type arguments.
fn is_one_of(callee: &str, names: &[&str]) -> bool {
    names.iter().any(|name| {
        callee.strip_prefix(name).is_some_and(|rest| rest.is_empty() || rest.starts_with("__"))
    })
}

fn uncast(expression: &Expression) -> &Expression {
    match expression.kind.as_ref() {
        E::Cast { expression, .. } | E::Move(expression) => uncast(expression),
        E::Call { arguments, .. } if is_value_cast(expression) => uncast(&arguments[0]),
        _ => expression,
    }
}

/// Whether `expression` is a `T(value)` that keeps its operand's address, as
/// `(T)value` does.
fn is_value_cast(expression: &Expression) -> bool {
    matches!(
        expression.ty.numeric_cast.borrow().as_deref(),
        Some(ast::NumericCast::Direct | ast::NumericCast::Address)
    )
}

fn is_pointer(expression: &Expression) -> bool {
    expression.ty.get().is_some_and(|ty| matches!(ty.kind.as_ref(), TypeKind::Pointer(_)))
}

fn is_zero(expression: &Expression) -> bool {
    matches!(uncast(expression).kind.as_ref(), E::Literal(ast::Literal::Integer(0)))
}

/// `null` or `(T*)0`.
fn is_null(expression: &Expression) -> bool {
    matches!(expression.kind.as_ref(), E::Literal(ast::Literal::Null))
        || (matches!(expression.kind.as_ref(), E::Cast { .. })
            && is_pointer(expression)
            && is_zero(expression))
}

#[cfg(test)]
mod tests {
    use crate::frontend::{self, FrontendOptions, Tooling};

    const PRELUDE: &str = "extern \"C\" i32* malloc(i64 n);\nextern \"C\" void free(i32* p);\n";

    /// The sanitizer findings in `body`, without their `sanitizer[` prefix.
    fn findings(body: &str) -> Vec<String> {
        let source = format!("{PRELUDE}{body}");
        let unit = frontend::analyze(
            std::path::Path::new("case.ag"),
            &source,
            &crate::module_loader::ModuleLoader::new(),
            &FrontendOptions {
                entry_import: false,
                module: false,
                test_harness: false,
                warnings: Default::default(),
                tooling: Some(Tooling::Diagnostics),
            },
        );
        assert!(!unit.has_errors(), "{:?}", unit.diagnostics);
        unit.diagnostics
            .iter()
            .filter_map(|finding| finding.message.strip_prefix("sanitizer["))
            .map(str::to_string)
            .collect()
    }

    #[track_caller]
    fn assert_clean(body: &str) {
        assert_eq!(findings(body), Vec::<String>::new(), "{body}");
    }

    #[track_caller]
    fn assert_finds(kind: &str, body: &str) {
        let found = findings(body);
        assert!(found.len() == 1 && found[0].starts_with(kind), "{body}: {found:?}");
    }

    #[test]
    fn a_call_cast_keeps_the_pointer_it_converts() {
        let raw = "type Raw = i32*;\n";
        assert_finds(
            "double-free",
            &format!("{raw}void f() {{ i32* p = malloc(4); free(Raw(p)); free(Raw(p)); }}"),
        );
        assert_finds(
            "stack-escape",
            &format!("{raw}i32* f() {{ i32 local = 3; return Raw(&local); }}"),
        );
    }

    #[test]
    fn paths_that_disagree_are_not_definite() {
        assert_clean(
            "void f(bool c) { i32* p = malloc(4); if (c) { free(p); } else { free(p); } }",
        );
        assert_clean("i32 f(bool c, i32* p) { if (c) { free(p); } return *p; }");
        assert_finds(
            "use-after-free",
            "i32 f(bool c, i32* p) { if (c) { free(p); } else { free(p); } return *p; }",
        );
    }

    #[test]
    fn null_literal_tracked_by_static_sanitizer() {
        assert_finds("null-deref", "i32 f() { Ptr<i32> p = null; return *p; }");
        assert_clean("i32 f(Ptr<i32> p) { if (p == null) { return 0; } return *p; }");
    }

    #[test]
    fn loops_carry_state_around_the_back_edge() {
        assert_clean(
            "void f(i32 n) { i32* p = (i32*)0; while (n > 0) { if (p != (i32*)0) { *p = 1; free(p); } p = malloc(4); n -= 1; } free(p); }",
        );
        assert_clean(
            "void f(i32 n) { i32* p = malloc(4); while (n > 0) { free(p); p = malloc(4); n -= 1; } free(p); }",
        );
        assert_clean("void f() { i32* p = malloc(4); while (true) { free(p); break; } }");
        assert_clean(
            "void f(bool c) { i32* p = malloc(4); while (true) { if (c) { free(p); break; } } }",
        );
        assert_finds(
            "leak",
            "void f(i32 n) { while (n > 0) { i32* p = malloc(4); *p = n; n -= 1; } }",
        );
        assert_finds(
            "use-after-free",
            "void f(i32* p) { for (i32 i = 0; i < 2; i += 1) { free(p); i32 v = *p; p = malloc(4); } free(p); }",
        );
    }

    #[test]
    fn a_pointer_that_leaves_is_not_a_leak() {
        assert_clean(
            "struct S { i32* at; } S f() { i32* p = malloc(4); S s = { .at = p }; return s; }",
        );
        assert_clean(
            "void f(bool c, i32* other) { i32* p = malloc(4); i32* q = c ? p : other; free(q); }",
        );
        assert_clean("void take(i32** at) {} void f() { i32* p = (i32*)0; take(&p); i32 v = *p; }");
        assert_clean(
            "void f() { static i32* cache = (i32*)0; if ((i64)cache != 0) { *cache = 1; } cache = malloc(4); }",
        );
        assert_clean("void f() { i32* p = malloc(4); if (p == (i32*)0) { return; } free(p); }");
    }
}
