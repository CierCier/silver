//! An assignment hands its value to the place on its left. The value of the
//! whole expression is a second copy, so nothing may use it if it owns
//! something: both owners would destroy it.

use crate::diagnostics::messages as msg;
use crate::parser::ast::{self, ExpressionKind as E, StatementKind};
use crate::parser::visit::{Visit, walk_expression, walk_statement};

use super::move_check::{Facts, MoveError};

pub(super) struct AssignedValues<'a> {
    facts: &'a Facts,
    errors: Vec<MoveError>,
}

impl<'a> AssignedValues<'a> {
    pub fn check(facts: &'a Facts, item: &ast::Item) -> Vec<MoveError> {
        let mut checker = Self { facts, errors: Vec::new() };
        checker.item(item);
        checker.errors
    }

    /// Checks an instance of a generic body, whose types are known.
    pub fn check_body(facts: &'a Facts, body: &ast::Block) -> Vec<MoveError> {
        let mut checker = Self { facts, errors: Vec::new() };
        checker.block(body);
        checker.errors
    }

    /// Checks `expr`, whose value is used only if `is_used`.
    fn value(&mut self, expr: &ast::Expression, is_used: bool) {
        match expr.kind.as_ref() {
            E::Binary { operator, .. } if operator.is_assignment() => {
                if is_used && expr.ty.get().is_some_and(|ty| self.facts.is_tracked(&ty)) {
                    self.errors.push(MoveError {
                        code: None,
                        message: msg::ASSIGNED_VALUE_USED.to_string(),
                        span: expr.span,
                        note_span: None,
                        note_message: None,
                    });
                }
                walk_expression(self, expr);
            }
            E::Ternary { condition, then_expr, else_expr } => {
                self.expression(condition);
                self.value(then_expr, is_used);
                self.value(else_expr, is_used);
            }
            E::If { condition, then_branch, else_branch } => {
                self.expression(condition);
                self.tail(then_branch, is_used);
                else_branch.iter().for_each(|branch| self.tail(branch, is_used));
            }
            E::Block(block) => self.tail(block, is_used),
            E::Match { expression, arms } => {
                self.expression(expression);
                for arm in arms {
                    arm.tests().for_each(|test| self.expression(test));
                    self.value(&arm.body, is_used);
                }
            }
            E::For { init, condition, increment, body } => {
                self.local(init);
                self.expression(condition);
                self.value(increment, false);
                self.block(body);
            }
            _ => walk_expression(self, expr),
        }
    }

    /// The last expression of a block is the block's value.
    fn tail(&mut self, block: &ast::Block, is_used: bool) {
        for (position, statement) in block.statements.iter().enumerate() {
            match &statement.kind {
                StatementKind::Expression(value) if position + 1 == block.statements.len() => {
                    self.value(value, is_used)
                }
                _ => self.statement(statement),
            }
        }
    }
}

impl<'ast> Visit<'ast> for AssignedValues<'_> {
    fn statement(&mut self, statement: &'ast ast::Statement) {
        match &statement.kind {
            StatementKind::Expression(value) => self.value(value, false),
            _ => walk_statement(self, statement),
        }
    }

    fn expression(&mut self, expr: &'ast ast::Expression) {
        self.value(expr, true);
    }
}
