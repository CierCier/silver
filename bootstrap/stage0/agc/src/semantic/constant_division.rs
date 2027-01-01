//! Integer divisions that a constant divisor makes fail whenever they run, and
//! `for` ranges whose constant bounds are the wrong way round.
//!
//! The generated code stops on the divisions at run time (`expr.divide`), and
//! runs such a loop zero times. This pass reports the ones the compiler can
//! see. Code that a constant condition keeps from running is skipped, so
//! `LIMIT == 0 ? 0 : n / LIMIT` is fine for any `LIMIT`.

use crate::const_fold::{ConstEnv, ConstIntShape, ConstOperand, ProgramConsts, fold_const_int};
use crate::diagnostics::{Diagnostic, messages as msg};
use crate::parser::ast::{self, BinaryOperator as Op, ExpressionKind as E, StatementKind};
use crate::parser::visit::{Visit, walk_expression, walk_function, walk_local};
use crate::semantic::const_generics::flow::pattern_names;
use crate::semantic::typeck::TypeChecker;
use crate::source_map::SourceMap;

pub fn check_program(program: &ast::Program, sources: &SourceMap) -> Vec<Diagnostic> {
    let mut finder = Finder {
        sources,
        constants: ProgramConsts::new(program),
        locals: Vec::new(),
        reachable: true,
        errors: Vec::new(),
    };
    program.items.iter().for_each(|item| finder.item(item));
    finder.errors
}

struct Finder<'a> {
    sources: &'a SourceMap,
    constants: ProgramConsts<'a>,
    reachable: bool,
    /// The locals in scope, innermost last, each with its value if it is a
    /// constant.
    locals: Vec<(&'a str, Option<ConstOperand>)>,
    errors: Vec<Diagnostic>,
}

impl ConstEnv for Finder<'_> {
    fn shape(&mut self, ty: &ast::Type) -> Option<ConstIntShape> {
        ConstIntShape::primitive(ty)
    }

    fn reference(&mut self, name: &str) -> Option<ConstOperand> {
        match self.locals.iter().rev().find(|(local, _)| *local == name) {
            Some((_, value)) => *value,
            None => self.constants.reference(name),
        }
    }
}

impl<'a> Finder<'a> {
    /// The value of `expr` as `shape`, unless it depends on the argument of a
    /// const generic: the body is written for every argument, so a division
    /// that fails for one of them is left to the run-time check.
    fn value(&mut self, expr: &ast::Expression, shape: ConstIntShape) -> Option<i128> {
        if names_const_argument(self.sources, expr) {
            None
        } else {
            fold_const_int(self, expr, shape)
        }
    }

    fn condition(&mut self, expr: &ast::Expression) -> Option<bool> {
        self.value(expr, ConstIntShape::BOOL).map(|value| value != 0)
    }

    fn declare(&mut self, name: &'a str, value: Option<ConstOperand>) {
        self.locals.push((name, value));
    }

    fn declare_pattern(&mut self, pattern: &'a ast::Pattern) {
        let mut names = Vec::new();
        pattern_names(pattern, &mut names);
        names.into_iter().for_each(|name| self.declare(&name.name, None));
    }

    /// Runs `visit`, then forgets the locals it declared.
    fn scoped(&mut self, visit: impl FnOnce(&mut Self)) {
        let outer = self.locals.len();
        let reachable = self.reachable;
        visit(self);
        self.reachable = reachable;
        self.locals.truncate(outer);
    }

    fn branch(&mut self, possible: bool, visit: impl FnOnce(&mut Self)) {
        self.scoped(|finder| {
            finder.reachable &= possible;
            visit(finder);
        });
    }

    /// Whether `statement` stops the rest of its block from running, as
    /// `if (LIMIT == 0) { return 0; }` does.
    fn ends_block(&mut self, statement: &ast::Statement) -> bool {
        if let StatementKind::Expression(value) = &statement.kind
            && let E::If { condition, then_branch, else_branch } = value.kind.as_ref()
            && let Some(known) = self.condition(condition)
        {
            let taken = if known { Some(then_branch) } else { else_branch.as_ref() };
            return taken.is_some_and(block_leaves);
        }
        leaves(statement)
    }

    fn check_division(
        &mut self,
        left: &'a ast::Expression,
        right: &'a ast::Expression,
        ty: &ast::Type,
    ) {
        let Some(shape) = ConstIntShape::primitive(ty) else {
            return;
        };
        match self.value(right, shape) {
            Some(0) => self.errors.push(Diagnostic::error(right.span, msg::const_generics::ZERO)),
            Some(-1) if !shape.unsigned => {
                let lowest = -1i128 << (shape.bits - 1);
                if self.value(left, shape) == Some(lowest) {
                    let ty = crate::types::Type::from_ast(ty);
                    self.errors.push(Diagnostic::error(
                        left.span.extend_to(&right.span),
                        msg::quotient_overflows(lowest, ty),
                    ));
                }
            }
            _ => {}
        }
    }

    fn check_shift(&mut self, right: &'a ast::Expression, left_ty: &ast::Type) {
        let Some(left_shape) = ConstIntShape::primitive(left_ty) else {
            return;
        };
        let right_shape = right
            .ty
            .get()
            .and_then(|ty| ConstIntShape::primitive(&ty))
            .unwrap_or(ConstIntShape::WIDE);
        let Some(count) = self.value(right, right_shape) else {
            return;
        };
        if right_shape.unsigned {
            let unsigned = (count as u128) & right_shape.mask();
            if unsigned >= u128::from(left_shape.bits) {
                let ty = crate::types::Type::from_ast(left_ty);
                self.errors.push(Diagnostic::error(
                    right.span,
                    msg::shift_count_out_of_range(unsigned, ty, left_shape.bits),
                ));
            }
        } else if count < 0 || count >= i128::from(left_shape.bits) {
            let ty = crate::types::Type::from_ast(left_ty);
            self.errors.push(Diagnostic::error(
                right.span,
                msg::shift_count_out_of_range(count, ty, left_shape.bits),
            ));
        }
    }

    fn check_range_pattern(
        &mut self,
        scrutinee_ty: &ast::Type,
        start: &'a ast::Expression,
        end: &'a ast::Expression,
        inclusive: bool,
        span: crate::lexer::Span,
    ) {
        let Some(shape) = ConstIntShape::primitive(scrutinee_ty) else {
            return;
        };
        let (Some(lo), Some(hi)) = (self.value(start, shape), self.value(end, shape)) else {
            return;
        };
        let empty = if shape.unsigned {
            let lo_u = (lo as u128) & shape.mask();
            let hi_u = (hi as u128) & shape.mask();
            if inclusive { lo_u > hi_u } else { lo_u >= hi_u }
        } else if inclusive {
            lo > hi
        } else {
            lo >= hi
        };
        if !empty {
            return;
        }
        let is_char = matches!(
            scrutinee_ty.kind.as_ref(),
            ast::TypeKind::Primitive(ast::PrimitiveType::Char)
        ) || (matches!(start.kind.as_ref(), E::Literal(ast::Literal::Char(_)))
            && matches!(end.kind.as_ref(), E::Literal(ast::Literal::Char(_))));
        let format_bound = |value: i128| {
            if is_char
                && let Ok(code) = u32::try_from((value as u128) & shape.mask())
                && let Some(ch) = char::from_u32(code)
            {
                return format!("'{}'", ch.escape_default());
            }
            if shape.unsigned {
                ((value as u128) & shape.mask()).to_string()
            } else {
                value.to_string()
            }
        };
        let lo_text = format_bound(lo);
        let hi_text = format_bound(hi);
        self.errors
            .push(Diagnostic::error(span, msg::empty_range_pattern(&lo_text, &hi_text, inclusive)));
    }

    /// Reports `for i in 5..1`. Equal bounds are fine: `0..COUNT` may be empty.
    fn check_for_range(&mut self, iterable: &ast::Expression) {
        let E::Binary { left, operator, right } = iterable.kind.as_ref() else {
            return;
        };
        if !operator.is_range() {
            return;
        }
        let Some(shape) = iterable.ty.get().and_then(|ty| ConstIntShape::primitive(&ty)) else {
            return;
        };
        let (Some(start), Some(end)) = (self.value(left, shape), self.value(right, shape)) else {
            return;
        };
        let reversed = if shape.unsigned { start as u128 > end as u128 } else { start > end };
        if reversed {
            let source = |bound: &ast::Expression, value: i128| {
                self.sources.slice(bound.span).unwrap_or_else(|| value.to_string())
            };
            let message = msg::reversed_range(
                &source(left, start),
                TypeChecker::binary_operator_symbol(operator),
                &source(right, end),
            );
            self.errors.push(Diagnostic::error(iterable.span, message));
        }
    }
}

/// Whether `expr` holds a number that replaced the name of a const parameter.
fn names_const_argument(sources: &SourceMap, expr: &ast::Expression) -> bool {
    let mut found = matches!(expr.kind.as_ref(), E::Literal(ast::Literal::Integer(_)))
        && sources
            .slice(expr.span)
            .is_some_and(|text| text.starts_with(|c: char| c.is_alphabetic() || c == '_'));
    expr.for_each_child(&mut |child| found |= names_const_argument(sources, child));
    found
}

/// Whether control never goes past `statement`, whatever its conditions are.
fn leaves(statement: &ast::Statement) -> bool {
    match &statement.kind {
        StatementKind::Return(_) | StatementKind::Break | StatementKind::Continue => true,
        StatementKind::Block(block) => block_leaves(block),
        StatementKind::Expression(value) => expression_leaves(value),
        _ => false,
    }
}

fn expression_leaves(value: &ast::Expression) -> bool {
    match value.kind.as_ref() {
        E::Block(block) => block_leaves(block),
        E::If { then_branch, else_branch: Some(other), .. } => {
            block_leaves(then_branch) && block_leaves(other)
        }
        E::Match { arms, .. } => arms.iter().all(|arm| expression_leaves(&arm.body)),
        _ => super::move_check::is_noreturn_call(value),
    }
}

fn block_leaves(block: &ast::Block) -> bool {
    block.statements.iter().any(leaves)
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
        walk_function(self, parameters, return_type, body);
        self.locals = outer;
    }

    fn block(&mut self, block: &'a ast::Block) {
        self.scoped(|finder| {
            for statement in &block.statements {
                finder.statement(statement);
                if finder.reachable && finder.ends_block(statement) {
                    finder.reachable = false;
                }
            }
        });
    }

    fn local(&mut self, local: &'a ast::LetStatement) {
        walk_local(self, local);
        let ast::PatternKind::Identifier(name) = &local.pattern.kind else {
            return self.declare_pattern(&local.pattern);
        };
        let constant = match (&local.type_annotation, &local.initializer) {
            (Some(ty), Some(value)) if !local.is_mutable && !local.is_volatile => {
                ConstIntShape::primitive(ty)
                    .and_then(|shape| Some(ConstOperand::typed(self.value(value, shape)?, shape)))
            }
            _ => None,
        };
        self.declare(&name.name, constant);
    }

    fn expression(&mut self, expression: &'a ast::Expression) {
        match expression.kind.as_ref() {
            E::If { condition, then_branch, else_branch } => {
                self.expression(condition);
                let known = self.condition(condition);
                self.branch(known != Some(false), |f| f.block(then_branch));
                if let Some(block) = else_branch {
                    self.branch(known != Some(true), |f| f.block(block));
                }
            }
            E::Ternary { condition, then_expr, else_expr } => {
                self.expression(condition);
                let known = self.condition(condition);
                self.branch(known != Some(false), |f| f.expression(then_expr));
                self.branch(known != Some(true), |f| f.expression(else_expr));
            }
            E::While { condition, body } => {
                self.expression(condition);
                let possible = self.condition(condition) != Some(false);
                self.branch(possible, |f| f.block(body));
            }
            E::For { init, condition, increment, body } => self.scoped(|finder| {
                finder.local(init);
                finder.expression(condition);
                finder.reachable &= finder.condition(condition) != Some(false);
                finder.expression(increment);
                finder.block(body);
            }),
            E::ForIn { binding, iterable, body, .. } => {
                self.expression(iterable);
                self.check_for_range(iterable);
                self.scoped(|finder| {
                    finder.declare(&binding.name, None);
                    finder.block(body);
                });
            }
            E::Match { expression, arms } => {
                self.expression(expression);
                let scrutinee_ty = expression.ty.get();
                for arm in arms {
                    if let ast::PatternKind::Range { start, end, inclusive } = &arm.pattern.kind {
                        self.expression(start);
                        self.expression(end);
                        if let Some(ty) = scrutinee_ty.as_ref() {
                            self.check_range_pattern(ty, start, end, *inclusive, arm.pattern.span);
                        }
                    }
                    self.scoped(|finder| {
                        finder.declare_pattern(&arm.pattern);
                        if let Some(guard) = &arm.guard {
                            finder.expression(guard);
                        }
                        finder.expression(&arm.body);
                    });
                }
            }
            E::Lambda { parameters, body, .. } => self.scoped(|finder| {
                parameters.iter().for_each(|parameter| finder.declare(&parameter.name.name, None));
                finder.block(body);
            }),
            E::Binary { left, operator: operator @ (Op::LogicalAnd | Op::LogicalOr), right } => {
                self.expression(left);
                let possible = self.condition(left) != Some(*operator == Op::LogicalOr);
                self.branch(possible, |f| f.expression(right));
            }
            E::Binary { left, operator: Op::Divide | Op::Modulo, right } if self.reachable => {
                walk_expression(self, expression);
                if let Some(ty) = expression.ty.get() {
                    self.check_division(left, right, &ty);
                }
            }
            E::Binary { left, operator: Op::DivideAssign | Op::ModuloAssign, right }
                if self.reachable =>
            {
                walk_expression(self, expression);
                if let Some(ty) = left.ty.get() {
                    self.check_division(left, right, &ty);
                }
            }
            E::Binary { operator: Op::LeftShift | Op::RightShift, right, .. } if self.reachable => {
                walk_expression(self, expression);
                if let Some(ty) = expression.ty.get() {
                    self.check_shift(right, &ty);
                }
            }
            E::Binary { left, operator: Op::LeftShiftAssign | Op::RightShiftAssign, right }
                if self.reachable =>
            {
                walk_expression(self, expression);
                if let Some(ty) = left.ty.get() {
                    self.check_shift(right, &ty);
                }
            }
            _ => walk_expression(self, expression),
        }
    }
}
