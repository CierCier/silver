//! Blocks and statements, and what tells a declaration from an expression.

use super::ParseError;
use super::ast::{self, Block, ExpressionKind, PatternKind, Statement, StatementKind};
use super::cursor::{Parser, expr, ident};
use super::items::{const_pointee, volatile_binding};
use super::patterns::{MOVE_TUPLE, TupleBind, attach_tuple_binds, is_tuple_bind};
use super::types::Grammar;
use crate::lexer::{Span, Token};

/// What follows `if`.
enum IfHeader {
    Condition(ast::Expression),
    /// The pattern's first token, its `=` and the then-block's `{`.
    Let(usize, usize, usize),
}

const MISSING_IF_LET: &str = "expected `if let Pattern = expression { ... }`";

fn statement(kind: StatementKind, span: Span) -> Statement {
    Statement { kind, span }
}

fn let_statement(pattern: ast::Pattern, initializer: Option<ast::Expression>) -> ast::LetStatement {
    ast::LetStatement {
        pattern,
        type_annotation: None,
        initializer,
        is_mutable: true,
        is_static: false,
        is_volatile: false,
    }
}

/// A `for`, `while` or `if` in statement position.
fn expression_statement(kind: ExpressionKind, span: Span) -> Statement {
    statement(StatementKind::Expression(expr(kind, span)), span)
}

fn binding(name: &str, span: Span) -> ast::Pattern {
    ast::Pattern {
        kind: PatternKind::Identifier(ident(name, span)),
        span,
    }
}

impl<'t> Parser<'t> {
    /// A token that starts a type without being a name to look up.
    pub(super) fn starts_type(token: &Token) -> bool {
        ast::PrimitiveType::from_token(token).is_some()
            || matches!(
                token,
                Token::Const
                    | Token::Static
                    | Token::Volatile
                    | Token::LeftBracket
                    | Token::BitwiseAnd
                    | Token::Vec
                    | Token::Optional
                    | Token::Identifier(_)
                    | Token::SelfType
            )
    }

    /// Whether the identifier at the cursor reads as the type of a declaration.
    /// Names declared here or imported do; other shapes count when they have no
    /// reading as a useful expression, since the type may come from elsewhere.
    pub(super) fn names_a_type(&mut self) -> bool {
        let Some(Token::Identifier(name)) = self.peek() else {
            return false;
        };
        let tokens = self.tokens;
        let kind = |index: usize| tokens.get(index).map(|token| &token.kind);
        let start = self.pos;
        let ends_declarator =
            |index: usize| matches!(kind(index), Some(Token::Assign | Token::Semicolon | Token::Comma));
        let past_stars = |mut index: usize| {
            while kind(index) == Some(&Token::Star) {
                index += 1;
            }
            index
        };
        if self.names.types.contains(name) || kind(start + 1) == Some(&Token::DoubleColon) {
            return true;
        }
        match kind(start + 1) {
            // `Name ident [`, `Name ident =`, `Name ident *;`
            Some(Token::Identifier(_)) => {
                kind(start + 2) == Some(&Token::LeftBracket) || ends_declarator(past_stars(start + 2))
            }
            // `Name* ident =`: a bare product has no effect.
            Some(Token::Star) => {
                let name = past_stars(start + 1);
                matches!(kind(name), Some(Token::Identifier(_))) && ends_declarator(name + 1)
            }
            // `Name<..> ident` and `Name[N] ident`: an expression never puts an
            // identifier right after `>`. After an index it can, in
            // `a[i] * f()`, so a declarator must end there.
            Some(opener @ (Token::Less | Token::LeftBracket)) => {
                let after = self.speculate(|p| p.ty(Grammar::Declaration).map(|_| p.pos));
                self.pos = start;
                after.is_some_and(|after| {
                    let ends = *opener == Token::Less
                        || ends_declarator(after + 1)
                        || kind(after + 1) == Some(&Token::LeftBracket);
                    ends && matches!(kind(after), Some(Token::Identifier(_)))
                })
            }
            _ => false,
        }
    }

    /// Whether `Type name` starts here, after any qualifiers.
    fn is_declaration(&mut self) -> bool {
        let starts = match self.peek() {
            Some(Token::Identifier(_)) => self.names_a_type(),
            Some(token) => Self::starts_type(token),
            None => false,
        };
        if !starts {
            return false;
        }
        let start = self.pos;
        let found = self.ty(Grammar::Declaration).is_some() && matches!(self.peek(), Some(Token::Identifier(_)));
        self.pos = start;
        found
    }

    /// The `{ ... }` at the cursor.
    pub(super) fn block(&mut self, missing: &str) -> Result<Block, ParseError> {
        self.braces(missing, false)
    }

    /// `value_tail` is set for a match-arm block, whose last expression may omit
    /// its `;` and yield the arm's value. Nested blocks stay strict.
    pub(super) fn braces(&mut self, missing: &str, value_tail: bool) -> Result<Block, ParseError> {
        let start = self.pos;
        let close = self.bracket(&Token::LeftBrace, missing)?;
        self.pos += 1;
        let depth = std::mem::take(&mut self.depth);
        let statements = self.within(close, |p| {
            let mut statements = Vec::new();
            while !p.eof() {
                p.nested(|p| p.block_statement(value_tail, &mut statements))?;
            }
            Ok::<_, ParseError>(statements)
        });
        self.depth = depth;
        let statements = statements?;
        self.pos = close + 1;
        Ok(Block {
            statements,
            span: self.span_from(start),
        })
    }

    fn block_statement(&mut self, value_tail: bool, statements: &mut Vec<Statement>) -> Result<(), ParseError> {
        let start = self.pos;
        let parsed = match self.peek() {
            // A stray `;`, such as after an `if` block, is an empty statement.
            Some(Token::Semicolon) => {
                self.pos += 1;
                return Ok(());
            }
            Some(Token::If) => self.if_statement()?,
            Some(Token::While) => self.while_statement()?,
            Some(Token::For) if self.nth(1) == Some(&Token::LeftParen) => self.for_statement()?,
            Some(Token::For) => self.for_in_statement()?,
            Some(Token::Break) => {
                self.through_semicolon("missing ';' after break", |p| {
                    p.pos += 1;
                    let value = if p.eof() { None } else { Some(p.whole_expression()?) };
                    statements.push(statement(
                        StatementKind::Break(value),
                        p.tokens[start].span.extend_to(&p.here()),
                    ));
                    Ok(())
                })?;
                return Ok(());
            }
            Some(Token::Continue) => {
                self.pos += 1;
                self.expect(&Token::Semicolon, "missing ';' after continue")?;
                statement(StatementKind::Continue, self.span_from(start))
            }
            Some(Token::Defer) => self.defer_statement()?,
            // A `match` statement needs no `;`.
            Some(Token::Match) => {
                self.depth += 1;
                let value = self.match_expression();
                self.depth -= 1;
                let value = value?;
                statement(StatementKind::Expression(value), self.span_from(start))
            }
            Some(Token::LeftBrace) => {
                let block = self.block("unterminated nested block")?;
                let span = block.span;
                statement(StatementKind::Block(block), span)
            }
            _ if self.terminator().is_none() => {
                if !(value_tail && self.is_value_tail()) {
                    return self.error("missing ';' for statement");
                }
                let value = self.whole_expression()?;
                let span = value.span;
                statement(StatementKind::Expression(value), span)
            }
            _ => {
                statements.extend(self.simple_statement()?);
                return Ok(());
            }
        };
        statements.push(parsed);
        Ok(())
    }

    /// Whether the rest of the block is an expression, not a declaration or a
    /// jump.
    fn is_value_tail(&mut self) -> bool {
        !matches!(
            self.peek(),
            Some(
                Token::Let
                    | Token::Return
                    | Token::Break
                    | Token::Continue
                    | Token::Static
                    | Token::Volatile
                    | Token::Const
            )
        ) && !self.is_declaration()
    }

    /// `return`, `let`, a declaration (several statements when grouped) or an
    /// expression, through its `;`.
    fn simple_statement(&mut self) -> Result<Vec<Statement>, ParseError> {
        let start = self.pos;
        let missing = "missing ';' for statement";
        if self.eat(&Token::Return) {
            let value = if self.eat(&Token::Semicolon) {
                None
            } else {
                Some(self.through_semicolon(missing, Self::whole_expression)?)
            };
            return Ok(vec![statement(StatementKind::Return(value), self.span_from(start))]);
        }
        if self.at(&Token::Let) {
            let (pattern, initializer) = self.through_semicolon(missing, Self::let_parts)?;
            let kind = StatementKind::Let(let_statement(pattern, initializer));
            return Ok(vec![statement(kind, self.span_from(start))]);
        }
        let Some(qualifiers) = self.qualifiers() else {
            return self.error_at(self.tokens[start].span, "duplicate declaration qualifier");
        };
        if !self.is_declaration() {
            self.pos = start;
            let value = self.through_semicolon(missing, Self::whole_expression)?;
            return Ok(vec![statement(StatementKind::Expression(value), self.span_from(start))]);
        }
        let declarators = self.through_semicolon(missing, |p| p.declarators(true, false))?;
        let end = self.prev().end;
        Ok(declarators
            .into_iter()
            .map(|mut declarator| {
                let is_volatile = volatile_binding(&mut declarator.ty, qualifiers.is_volatile);
                let is_const = qualifiers.is_const && !const_pointee(&mut declarator.ty);
                let name_span = declarator.name.span;
                let binding = ast::LetStatement {
                    pattern: ast::Pattern {
                        kind: PatternKind::Identifier(declarator.name),
                        span: name_span,
                    },
                    type_annotation: Some(declarator.ty),
                    initializer: declarator.initializer,
                    is_mutable: !is_const,
                    is_static: qualifiers.is_static,
                    is_volatile,
                };
                statement(StatementKind::Let(binding), declarator.span.with_end(end))
            })
            .collect())
    }

    fn one_statement(&mut self) -> Result<Statement, ParseError> {
        let start = self.pos;
        let mut statements = self.simple_statement()?;
        match statements.pop() {
            Some(only) if statements.is_empty() => Ok(only),
            _ => self.error_at(
                self.span_from(start),
                "grouped declaration is not allowed in this context",
            ),
        }
    }

    /// `let name`, `let [a, b]` or `let a, b`, with an optional initializer. The
    /// type checker derives the types.
    fn let_parts(&mut self) -> Result<(ast::Pattern, Option<ast::Expression>), ParseError> {
        self.pos += 1;
        let start = self.pos;
        let pattern = if self.at(&Token::LeftBracket) {
            self.tuple_pattern()?
        } else if matches!(self.peek(), Some(Token::Identifier(_))) && self.nth(1) == Some(&Token::Comma) {
            let mut names = Vec::new();
            while !self.eof() && !self.at(&Token::Assign) {
                let name = self.ident("expected identifier in let pattern")?;
                names.push(match name.name.as_str() {
                    "_" => ast::Pattern {
                        kind: PatternKind::Wildcard,
                        span: name.span,
                    },
                    _ => binding(&name.name, name.span),
                });
                if !self.eat(&Token::Comma) && !self.eof() && !self.at(&Token::Assign) {
                    return self.error("expected ',' or '=' in let pattern");
                }
            }
            ast::Pattern {
                kind: PatternKind::Tuple(names),
                span: self.span_from(start),
            }
        } else {
            let name = self.ident("expected a binding name after 'let'")?;
            match name.name.as_str() {
                // Keeps the value to the end of the scope under a name that no
                // source can spell, so one scope can have several.
                "_" => binding(&format!("_.{}", name.span.start), name.span),
                _ => binding(&name.name, name.span),
            }
        };
        let mut initializer = None;
        if self.eat(&Token::Assign) {
            if self.eof() {
                return self.error_at(self.prev(), "expected an initializer expression after '='");
            }
            initializer = Some(self.whole_expression()?);
        }
        if !self.eof() {
            return self.error("expected ';' after let binding");
        }
        Ok((pattern, initializer))
    }

    fn defer_statement(&mut self) -> Result<Statement, ParseError> {
        let start = self.pos;
        self.pos += 1;
        let deferred = if self.at(&Token::LeftBrace) {
            let block = self.block("unterminated defer block")?;
            let span = block.span;
            statement(StatementKind::Block(block), span)
        } else {
            if self.terminator().is_none() {
                return self.error_at(self.tokens[start].span, "missing ';' after defer statement");
            }
            self.one_statement()?
        };
        Ok(statement(
            StatementKind::Defer(Box::new(deferred)),
            self.span_from(start),
        ))
    }

    /// `( expression )`, for a condition.
    pub(super) fn parenthesized(&mut self, unterminated: &str) -> Result<ast::Expression, ParseError> {
        let close = self.bracket(&Token::LeftParen, unterminated)?;
        self.inside(close, Self::whole_expression)
    }

    fn while_statement(&mut self) -> Result<Statement, ParseError> {
        let start = self.pos;
        self.pos += 1;
        let condition = Box::new(self.parenthesized("unterminated while condition")?);
        let body = self.block("missing while block")?;
        Ok(expression_statement(
            ExpressionKind::While { condition, body },
            self.span_from(start),
        ))
    }

    /// `if (c) {..}` or `if let P = e {..}`, with any `else` chain.
    fn if_statement(&mut self) -> Result<Statement, ParseError> {
        let start = self.pos;
        self.pos += 1;
        let header = if self.at(&Token::Let) {
            self.if_let_header(start)?
        } else if self.at(&Token::LeftParen) {
            if self.nth(1) == Some(&Token::Let) {
                self.pos += 1;
                return self.error(
                    "`if (let ...)` is not supported; write `if let Pattern = expression { ... }` without parentheses",
                );
            }
            IfHeader::Condition(self.parenthesized("unterminated if condition")?)
        } else {
            return self.error_at(self.tokens[start].span, "unterminated if condition");
        };
        let then_branch = self.block("missing if block")?;
        let else_branch = if !self.eat(&Token::Else) {
            None
        } else if self.at(&Token::If) {
            let nested = self.nested(Self::if_statement)?;
            Some(Block {
                span: nested.span,
                statements: vec![nested],
            })
        } else {
            Some(self.block("expected '{' or 'if' after 'else'")?)
        };
        let span = self.span_from(start);
        let (pattern_start, assign, open) = match header {
            IfHeader::Condition(condition) => {
                let condition = Box::new(condition);
                return Ok(expression_statement(
                    ExpressionKind::If {
                        condition,
                        then_branch,
                        else_branch,
                    },
                    span,
                ));
            }
            IfHeader::Let(pattern, assign, open) => (pattern, assign, open),
        };
        // Read after the blocks, so hidden tuple bindings number inside out.
        let after = std::mem::replace(&mut self.pos, pattern_start);
        let mut binds = Vec::new();
        let pattern = self.within(assign, |p| p.if_let_pattern(&mut binds))?;
        self.pos = assign + 1;
        let scrutinee = self.within(open, Self::whole_expression)?;
        self.pos = after;
        // `if let P = e {a} else {b}` is `match e { P: {a}, _: {b} }`. A
        // trailing unit block keeps each arm a statement, so the arms agree on
        // their type however each ends.
        let unit_arm = |mut block: Block| {
            if matches!(
                block.statements.last().map(|last| &last.kind),
                Some(StatementKind::Expression(_))
            ) {
                let unit = Block {
                    statements: Vec::new(),
                    span: block.span,
                };
                block.statements.push(statement(StatementKind::Block(unit), block.span));
            }
            let span = block.span;
            expr(ExpressionKind::Block(block), span)
        };
        let then_body = attach_tuple_binds(binds, unit_arm(then_branch));
        let else_body = unit_arm(else_branch.unwrap_or(Block {
            statements: Vec::new(),
            span: self.prev(),
        }));
        let wildcard = ast::Pattern {
            kind: PatternKind::Wildcard,
            span,
        };
        let arms = vec![
            ast::MatchArm {
                guard: None,
                span: pattern.span.extend_to(&then_body.span),
                pattern,
                body: then_body,
            },
            ast::MatchArm {
                guard: None,
                span: else_body.span,
                pattern: wildcard,
                body: else_body,
            },
        ];
        let kind = ExpressionKind::Match {
            expression: Box::new(scrutinee),
            arms,
        };
        Ok(expression_statement(kind, span))
    }

    /// `let P = e` up to the `{` of the then-block.
    fn if_let_header(&mut self, start: usize) -> Result<IfHeader, ParseError> {
        let keyword = self.tokens[start].span;
        self.pos += 1;
        // The `=` and the block's `{`, outside any parentheses or brackets.
        let (mut depth, mut assign, mut open) = (0usize, None, None);
        for index in self.pos..self.end {
            match self.tokens[index].kind {
                Token::LeftParen | Token::LeftBracket => depth += 1,
                Token::RightParen | Token::RightBracket => depth = depth.saturating_sub(1),
                Token::Assign if depth == 0 && assign.is_none() => assign = Some(index),
                Token::LeftBrace if depth == 0 => {
                    open = Some(index);
                    break;
                }
                _ => {}
            }
        }
        let (Some(assign), Some(open)) = (assign, open) else {
            return self.error_at(keyword, MISSING_IF_LET);
        };
        if assign == self.pos || assign + 1 == open {
            return self.error_at(keyword, MISSING_IF_LET);
        }
        let header = IfHeader::Let(self.pos, assign, open);
        self.pos = open;
        Ok(header)
    }

    fn if_let_pattern(&mut self, binds: &mut Vec<TupleBind>) -> Result<ast::Pattern, ParseError> {
        let pattern = self.pattern(binds)?;
        if !self.eof() {
            return self.error(if self.at(&Token::Comma) {
                "`if let` does not support guards; use `match`, or nest an `if` in the body"
            } else {
                "unexpected tokens in `if let` pattern"
            });
        }
        if is_tuple_bind(&pattern) {
            return self.error_at(pattern.span, MOVE_TUPLE);
        }
        Ok(pattern)
    }

    /// `for (T i = 0; c; i++) {..}`.
    fn for_statement(&mut self) -> Result<Statement, ParseError> {
        let start = self.pos;
        let keyword = self.tokens[start].span;
        self.pos += 1;
        let close = self.bracket(&Token::LeftParen, "unterminated for header")?;
        let (init, condition, increment) = self.inside(close, |p| {
            let Some(first) = p.terminator() else {
                return p.error_at(keyword, "missing first ';' in for header");
            };
            let init = p.within(first + 1, Self::one_statement)?;
            let StatementKind::Let(init_binding) = init.kind else {
                return p.error_at(init.span, "for init must be a declaration in bootstrap parser");
            };
            let Some(second) = p.terminator() else {
                return p.error_at(keyword, "missing second ';' in for header");
            };
            // An omitted part is `true`, or a `0` that does nothing.
            let mut part = |end: usize, omitted: ast::Literal, at: usize| {
                if p.pos < end {
                    p.within(end, Self::whole_expression)
                } else {
                    Ok(expr(ExpressionKind::Literal(omitted), p.tokens[at].span))
                }
            };
            let condition = part(second, ast::Literal::Bool(true), first)?;
            p.pos = second + 1;
            let increment = if p.pos < p.end {
                p.whole_expression()?
            } else {
                expr(ExpressionKind::Literal(ast::Literal::Integer(0)), p.tokens[second].span)
            };
            Ok((init_binding, Box::new(condition), Box::new(increment)))
        })?;
        let body = self.block("missing for block")?;
        let kind = ExpressionKind::For {
            init,
            condition,
            increment,
            body,
        };
        Ok(expression_statement(kind, self.span_from(start)))
    }

    /// `for x in e {..}`, `for const x`, `for * x`, `for const * x` or
    /// `for [a, b]`.
    fn for_in_statement(&mut self) -> Result<Statement, ParseError> {
        let start = self.pos;
        let keyword = self.tokens[start].span;
        self.pos += 1;
        let mut mode = ast::IterAccessMode::ByValue;
        let mut is_mutable = true;
        // `for [a, b]` binds each item to a hidden name and moves it apart at
        // the top of the body, so its elements are not dropped twice.
        let mut destructure = None;
        let binding = if self.at(&Token::LeftBracket) {
            destructure = Some(self.tuple_pattern()?);
            let close = self.prev();
            ident(format!("__silver_for_item_{}_{}", close.file, close.start), close)
        } else {
            if self.eat(&Token::Star) {
                mode = ast::IterAccessMode::ByPtr;
            } else if self.eat(&Token::Const) {
                is_mutable = false;
                if self.eat(&Token::Star) {
                    mode = ast::IterAccessMode::ByConstPtr;
                }
            }
            let name = match self.peek() {
                Some(Token::Identifier(name)) => name.as_str(),
                token => match token.and_then(Token::keyword_name) {
                    Some(name) => name,
                    None => return self.error("expected identifier after for"),
                },
            };
            self.pos += 1;
            ident(name, self.prev())
        };
        if !self.eat(&Token::In) {
            return self.error_at(keyword, "expected 'in' after for binding");
        }
        let Some(open) = (self.pos..self.end).find(|&index| self.tokens[index].kind == Token::LeftBrace) else {
            return self.error_at(keyword, "missing for block");
        };
        if open == self.pos {
            return self.error_at(keyword, "missing iterable expression");
        }
        let iterable = Box::new(self.within(open, Self::whole_expression)?);
        let mut body = self.block("missing for block close")?;
        if let Some(pattern) = destructure {
            let span = pattern.span;
            let item = expr(ExpressionKind::Identifier(binding.clone()), span);
            let moved = expr(ExpressionKind::Move(Box::new(item)), span);
            let unpack = StatementKind::Let(let_statement(pattern, Some(moved)));
            body.statements.insert(0, statement(unpack, span));
        }
        let kind = ExpressionKind::ForIn {
            binding,
            is_mutable,
            iterable,
            body,
            item_type: None,
            mode,
            iterator_type: None,
        };
        Ok(expression_statement(kind, self.span_from(start)))
    }
}
