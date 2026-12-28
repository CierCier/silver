//! Integer divisions that a constant divisor makes fail whenever they run.
//!
//! The generated code stops on these at run time (`expr.divide`). This pass
//! reports the ones the compiler can see. Code that a constant condition keeps
//! from running is skipped, so `LIMIT == 0 ? 0 : n / LIMIT` is fine for any `LIMIT`.

use rustc_hash::FxHashMap;

use crate::const_fold::{ConstEnv, ConstIntShape, ConstOperand, ProgramConsts, fold_const_int};
use crate::diagnostics::{Diagnostic, messages as msg};
use crate::parser::ast::{self, BinaryOperator as Op, ExpressionKind as E, StatementKind};
use crate::parser::visit::{Visit, walk_expression, walk_function, walk_local};
use crate::semantic::const_generics::flow::pattern_names;

pub fn check_program(program: &ast::Program) -> Vec<Diagnostic> {
    let mut finder = Finder {
        constants: ProgramConsts::new(program),
        locals: FxHashMap::default(),
        errors: Vec::new(),
    };
    program.items.iter().for_each(|item| finder.item(item));
    finder.errors
}

struct Finder<'a> {
    constants: ProgramConsts<'a>,
    /// Every name the current function declares, with its value if it is a
    /// constant. A name declared twice has none.
    locals: FxHashMap<&'a str, Option<ConstOperand>>,
    errors: Vec<Diagnostic>,
}

impl ConstEnv for Finder<'_> {
    fn shape(&mut self, ty: &ast::Type) -> Option<ConstIntShape> {
        ConstIntShape::primitive(ty)
    }

    fn reference(&mut self, name: &str) -> Option<ConstOperand> {
        match self.locals.get(name) {
            Some(local) => *local,
            None => self.constants.reference(name),
        }
    }
}

impl<'a> Finder<'a> {
    /// The value of `expr` as `shape`, unless it depends on the argument of a
    /// const generic: the body is written for every argument, so a division
    /// that fails for one of them is left to the run-time check.
    fn value(&mut self, expr: &ast::Expression, shape: ConstIntShape) -> Option<i128> {
        if names_const_argument(expr) { None } else { fold_const_int(self, expr, shape) }
    }

    fn condition(&mut self, expr: &ast::Expression) -> Option<bool> {
        self.value(expr, ConstIntShape::BOOL).map(|value| value != 0)
    }

    fn declare(&mut self, name: &'a str, value: Option<ConstOperand>) {
        self.locals.entry(name).and_modify(|known| *known = None).or_insert(value);
    }

    fn declare_pattern(&mut self, pattern: &'a ast::Pattern) {
        let mut names = Vec::new();
        pattern_names(pattern, &mut names);
        names.into_iter().for_each(|name| self.declare(&name.name, None));
    }

    fn check_division(&mut self, left: &'a ast::Expression, right: &'a ast::Expression, ty: &ast::Type) {
        let Some(shape) = ConstIntShape::primitive(ty) else {
            return;
        };
        match self.value(right, shape) {
            Some(0) => self.errors.push(Diagnostic::error(right.span, msg::const_generics::ZERO)),
            Some(-1) if !shape.unsigned => {
                let lowest = -1i128 << (shape.bits - 1);
                if self.value(left, shape) == Some(lowest) {
                    let ty = crate::types::Type::from_ast(ty);
                    self.errors
                        .push(Diagnostic::error(left.span.extend_to(&right.span), msg::quotient_overflows(lowest, ty)));
                }
            }
            _ => {}
        }
    }
}

/// Whether `expr` holds a number that replaced the name of a const parameter.
fn names_const_argument(expr: &ast::Expression) -> bool {
    let mut found = matches!(expr.kind.as_ref(), E::Literal(ast::Literal::Integer(_)))
        && crate::lexer::slice_span(expr.span)
            .is_some_and(|text| text.starts_with(|c: char| c.is_alphabetic() || c == '_'));
    expr.for_each_child(&mut |child| found |= names_const_argument(child));
    found
}

/// Whether control never goes past the end of `block`.
fn leaves(block: &ast::Block) -> bool {
    match block.statements.last().map(|statement| &statement.kind) {
        Some(StatementKind::Return(_) | StatementKind::Break(_) | StatementKind::Continue) => true,
        Some(StatementKind::Expression(value)) => super::move_check::is_noreturn_call(value),
        _ => false,
    }
}

impl<'a> Visit<'a> for Finder<'a> {
    fn function(
        &mut self,
        generics: Option<&'a ast::Generics>,
        parameters: &'a [ast::Parameter],
        return_type: Option<&'a ast::Type>,
        body: Option<&'a ast::Block>,
    ) {
        let outer = std::mem::take(&mut self.locals);
        for parameter in generics.into_iter().flat_map(|generics| &generics.params) {
            if let ast::GenericParam::Const { name, .. } = parameter {
                self.declare(&name.name, None);
            }
        }
        parameters.iter().for_each(|parameter| self.declare(&parameter.name.name, None));
        if let Some(body) = body {
            Names(self).block(body);
        }
        walk_function(self, parameters, return_type, body);
        self.locals = outer;
    }

    fn block(&mut self, block: &'a ast::Block) {
        for statement in &block.statements {
            self.statement(statement);
            // `if (LIMIT == 0) { return 0; }` guards the rest of the block.
            if let StatementKind::Expression(value) = &statement.kind
                && let E::If { condition, then_branch, else_branch: None } = value.kind.as_ref()
                && leaves(then_branch)
                && self.condition(condition) == Some(true)
            {
                return;
            }
        }
    }

    fn expression(&mut self, expression: &'a ast::Expression) {
        match expression.kind.as_ref() {
            E::If { condition, then_branch, else_branch } => {
                self.expression(condition);
                let known = self.condition(condition);
                if known != Some(false) {
                    self.block(then_branch);
                }
                if let Some(block) = else_branch
                    && known != Some(true)
                {
                    self.block(block);
                }
            }
            E::Ternary { condition, then_expr, else_expr } => {
                self.expression(condition);
                let known = self.condition(condition);
                if known != Some(false) {
                    self.expression(then_expr);
                }
                if known != Some(true) {
                    self.expression(else_expr);
                }
            }
            E::While { condition, body } => {
                self.expression(condition);
                if self.condition(condition) != Some(false) {
                    self.block(body);
                }
            }
            E::Binary { left, operator: operator @ (Op::LogicalAnd | Op::LogicalOr), right } => {
                self.expression(left);
                if self.condition(left) != Some(*operator == Op::LogicalOr) {
                    self.expression(right);
                }
            }
            E::Binary { left, operator: Op::Divide | Op::Modulo, right } => {
                walk_expression(self, expression);
                if let Some(ty) = expression.ty.get() {
                    self.check_division(left, right, &ty);
                }
            }
            E::Binary { left, operator: Op::DivideAssign | Op::ModuloAssign, right } => {
                walk_expression(self, expression);
                if let Some(ty) = left.ty.get() {
                    self.check_division(left, right, &ty);
                }
            }
            _ => walk_expression(self, expression),
        }
    }
}

/// Collects the names a body declares, before the body is checked.
struct Names<'f, 'a>(&'f mut Finder<'a>);

impl<'a> Visit<'a> for Names<'_, 'a> {
    fn local(&mut self, local: &'a ast::LetStatement) {
        walk_local(self, local);
        let constant = match (&local.pattern.kind, &local.type_annotation, &local.initializer) {
            (ast::PatternKind::Identifier(_), Some(ty), Some(value)) if !local.is_mutable && !local.is_volatile => {
                ConstIntShape::primitive(ty).and_then(|shape| {
                    Some(ConstOperand::typed(self.0.value(value, shape)?, shape))
                })
            }
            _ => None,
        };
        match &local.pattern.kind {
            ast::PatternKind::Identifier(name) => self.0.declare(&name.name, constant),
            _ => self.0.declare_pattern(&local.pattern),
        }
    }

    fn expression(&mut self, expression: &'a ast::Expression) {
        match expression.kind.as_ref() {
            E::ForIn { binding, .. } => self.0.declare(&binding.name, None),
            E::Match { arms, .. } => arms.iter().for_each(|arm| self.0.declare_pattern(&arm.pattern)),
            E::Lambda { parameters, .. } => {
                parameters.iter().for_each(|parameter| self.0.declare(&parameter.name.name, None));
            }
            _ => {}
        }
        walk_expression(self, expression);
    }
}
