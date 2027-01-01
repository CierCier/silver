//! Expressions, by precedence climbing.

use super::ParseError;
use super::ast::{
    self, BinaryOperator as Op, Block, Expression, ExpressionKind as E, Statement, StatementKind,
};
use super::cursor::{Parser, expr, ident};
use super::patterns::{attach_tuple_binds, is_tuple_bind};
use super::types::Grammar;
use crate::diagnostics::messages as msg;
use crate::lexer::Token;

/// Binding strength, loosest first.
const SHIFT: u8 = 8;

fn assignment_operator(token: &Token) -> Option<Op> {
    Some(match token {
        Token::Assign => Op::Assign,
        Token::PlusAssign => Op::AddAssign,
        Token::MinusAssign => Op::SubtractAssign,
        Token::StarAssign => Op::MultiplyAssign,
        Token::SlashAssign => Op::DivideAssign,
        Token::PercentAssign => Op::ModuloAssign,
        Token::BitwiseAndAssign => Op::BitwiseAndAssign,
        Token::BitwiseOrAssign => Op::BitwiseOrAssign,
        Token::BitwiseXorAssign => Op::BitwiseXorAssign,
        Token::LeftShiftAssign => Op::LeftShiftAssign,
        Token::RightShiftAssign => Op::RightShiftAssign,
        _ => return None,
    })
}

impl<'t> Parser<'t> {
    /// An expression that fills the current bound.
    pub(super) fn whole_expression(&mut self) -> Result<Expression, ParseError> {
        let value = self.expression()?;
        if !self.eof() {
            return self.error(msg::unsupported_expression_form());
        }
        Ok(value)
    }

    /// A compile-time value filling the current bound: any expression except an
    /// assignment.
    pub(super) fn value(&mut self) -> Option<Expression> {
        let value = self.speculate(|p| p.whole_expression().ok());
        value.filter(|value| !matches!(value.kind.as_ref(), E::Binary { operator, .. } if operator.is_assignment()))
    }

    /// Assignment and `?`, both right associative.
    pub(super) fn expression(&mut self) -> Result<Expression, ParseError> {
        self.nested(|p| p.assignment())
    }

    fn assignment(&mut self) -> Result<Expression, ParseError> {
        let left = self.binary(0)?;
        // `cond ? then : else`, or `value ? fallback` to unwrap.
        if self.eat(&Token::Question) {
            let value = Box::new(self.expression()?);
            let start = left.span;
            let left = Box::new(left);
            let (kind, end) = if self.eat(&Token::Colon) {
                let other = Box::new(self.expression()?);
                let end = other.span;
                (E::Ternary { condition: left, then_expr: value, else_expr: other }, end)
            } else {
                let end = value.span;
                (E::UnwrapOr { value: left, fallback: value }, end)
            };
            return Ok(expr(kind, start.extend_to(&end)));
        }
        let Some(operator) = self.peek().and_then(assignment_operator) else {
            return Ok(left);
        };
        self.pos += 1;
        let right = self.expression()?;
        Ok(binary(left, operator, right))
    }

    /// The binary operator at the cursor, its strength and its token count.
    /// `<<` and `>>` are two tokens, so that `>>` can close two generic lists.
    fn operator(&self) -> Option<(Op, u8, usize)> {
        let token = self.peek()?;
        let doubled = self.nth(1) == Some(token);
        let (operator, strength) = match token {
            Token::Or => (Op::LogicalOr, 1),
            Token::And => (Op::LogicalAnd, 2),
            Token::BitwiseOr => (Op::BitwiseOr, 3),
            Token::BitwiseXor => (Op::BitwiseXor, 4),
            Token::BitwiseAnd => (Op::BitwiseAnd, 5),
            Token::Equal => (Op::Equal, 6),
            Token::NotEqual => (Op::NotEqual, 6),
            Token::Less if doubled => return Some((Op::LeftShift, SHIFT, 2)),
            Token::Greater if doubled => return Some((Op::RightShift, SHIFT, 2)),
            Token::Less => (Op::Less, 7),
            Token::Greater => (Op::Greater, 7),
            Token::LessEqual => (Op::LessEqual, 7),
            Token::GreaterEqual => (Op::GreaterEqual, 7),
            Token::DotDot => (Op::Range, 7),
            Token::DotDotEq => (Op::RangeInclusive, 7),
            Token::Plus => (Op::Add, 9),
            Token::Minus => (Op::Subtract, 9),
            Token::Star => (Op::Multiply, 10),
            Token::Slash => (Op::Divide, 10),
            Token::Percent => (Op::Modulo, 10),
            _ => return None,
        };
        Some((operator, strength, 1))
    }

    /// Left associative operators binding at least as strongly as `minimum`.
    fn binary(&mut self, minimum: u8) -> Result<Expression, ParseError> {
        self.operands(minimum)
    }

    fn operands(&mut self, minimum: u8) -> Result<Expression, ParseError> {
        let mut left = self.unary()?;
        while let Some((operator, strength, width)) = self.operator()
            && strength >= minimum
        {
            let left_deepest = self.deepest;
            self.deepest = self.nesting;
            self.pos += width;
            let right = self.binary(strength + 1)?;
            self.deepest = left_deepest.max(self.deepest);
            self.wrap(1)?;
            left = binary(left, operator, right);
        }
        Ok(left)
    }

    pub(super) fn unary(&mut self) -> Result<Expression, ParseError> {
        self.prefixed()
    }

    fn prefixed(&mut self) -> Result<Expression, ParseError> {
        let Some(token) = self.peek() else {
            return self.error(msg::expected_expression());
        };
        let start = self.tokens[self.pos].span;
        if *token == Token::LeftParen {
            if let Some(close) = self.close_of(self.pos).filter(|&close| close > self.pos + 1)
                && !self.is_arrow(close + 1)
                && let Some(target_type) = self.cast_type(close)
            {
                return self.retired_cast(close, &target_type);
            }
            return self.postfix();
        }
        use ast::UnaryOperator as U;
        let prefix: Box<dyn FnOnce(Box<Expression>) -> E> = match token {
            Token::Minus => prefix(U::Minus),
            Token::Plus => prefix(U::Plus),
            Token::Star => prefix(U::Dereference),
            Token::Not => prefix(U::Not),
            Token::BitwiseNot => prefix(U::BitwiseNot),
            Token::BitwiseAnd | Token::And => {
                let is_mutable = self.nth(1) == Some(&Token::Mut);
                self.pos += usize::from(is_mutable);
                Box::new(move |expression| E::Reference { is_mutable, expression })
            }
            Token::Move => Box::new(E::Move),
            Token::Launch => Box::new(E::Launch),
            Token::Wait => Box::new(E::Wait),
            Token::Comptime => Box::new(E::Comptime),
            _ => return self.postfix(),
        };
        self.pos += 1;
        let value = self.nested(Self::unary)?;
        let span = start.with_end(value.span.end);
        Ok(expr(prefix(Box::new(value)), span))
    }

    fn is_arrow(&self, index: usize) -> bool {
        self.tokens.get(index).is_some_and(|token| token.kind == Token::FatArrow)
    }

    fn postfix(&mut self) -> Result<Expression, ParseError> {
        let mut value = self.primary()?;
        loop {
            let Some(Token::LeftParen | Token::Dot | Token::LeftBracket) = self.peek() else {
                return Ok(value);
            };
            self.wrap(1)?;
            let token = self.here();
            let start = value.span;
            value = match self.peek() {
                Some(Token::LeftParen) => {
                    self.pos += 1;
                    let arguments = self.arguments(
                        start.with_end(start.start),
                        msg::expected_call_argument_separator(),
                        msg::unterminated_call_expression(),
                    )?;
                    let span = start.extend_to(&self.prev());
                    if let E::TypeName(target_type) = value.kind.as_ref()
                        && matches!(target_type.kind.as_ref(), ast::TypeKind::Pointer(_))
                    {
                        if arguments.len() != 1 {
                            return self.error_at(span, msg::pointer_cast_arity(arguments.len()));
                        }
                        let expression = Box::new(arguments.into_iter().next().unwrap());
                        let target_type = Box::new(target_type.clone());
                        expr(E::Cast { expression, target_type }, span)
                    } else {
                        let kind = E::Call { function: Box::new(value), arguments };
                        expr(kind, span)
                    }
                }
                Some(Token::Dot) => {
                    self.pos += 1;
                    if self.eof() {
                        return self.error_at(token, msg::expected_identifier_after_dot());
                    }
                    let name = self.ident(msg::expected_identifier_after_dot())?;
                    let object = Box::new(value);
                    let kind = if self.eat(&Token::LeftParen) {
                        let arguments = self.arguments(
                            name.span,
                            msg::expected_method_argument_separator(),
                            msg::unterminated_method_call_expression(),
                        )?;
                        E::MethodCall { receiver: object, method: name, arguments }
                    } else {
                        E::FieldAccess { object, field: name }
                    };
                    expr(kind, start.extend_to(&self.prev()))
                }
                Some(Token::LeftBracket) => {
                    self.pos += 1;
                    self.index(value, token)?
                }
                _ => return Ok(value),
            };
        }
    }

    /// Call arguments after `(`, through `)`.
    fn arguments(
        &mut self,
        callee: crate::lexer::Span,
        separator: &str,
        unterminated: &str,
    ) -> Result<Vec<Expression>, ParseError> {
        let arguments = self.list(&Token::RightParen, Self::expression)?;
        if !self.eat(&Token::RightParen) {
            return if self.eof() {
                self.error_at(callee, unterminated)
            } else {
                self.error(separator)
            };
        }
        Ok(arguments)
    }

    /// `[i]` or `[start:end]`, after the `[` at `open`.
    fn index(
        &mut self,
        object: Expression,
        open: crate::lexer::Span,
    ) -> Result<Expression, ParseError> {
        let span = object.span;
        let object = Box::new(object);
        let first = if self.at(&Token::Colon) { None } else { Some(Box::new(self.expression()?)) };
        if !self.eat(&Token::Colon) {
            let message = msg::expected_close_bracket_in_index_expression();
            let (Some(index), true) = (first, self.eat(&Token::RightBracket)) else {
                return if self.eof() { self.error_at(open, message) } else { self.error(message) };
            };
            return Ok(expr(E::Index { object, index }, span.extend_to(&self.prev())));
        }
        let mut end = None;
        if !matches!(self.peek(), Some(Token::Colon | Token::RightBracket)) {
            end = Some(Box::new(self.expression()?));
        }
        if self.at(&Token::Colon) {
            return self.retired_slice_step();
        }
        if !self.eat(&Token::RightBracket) {
            let message = msg::expected_close_bracket_in_slice_expression();
            return if self.eof() { self.error_at(open, message) } else { self.error(message) };
        }
        Ok(expr(E::Slice { object, start: first, end }, span.extend_to(&self.prev())))
    }

    fn primary(&mut self) -> Result<Expression, ParseError> {
        let Some(token) = self.peek() else {
            return self.error(msg::expected_expression());
        };
        let start = self.pos;
        let span = self.tokens[start].span;
        // From the opening token to the closer just read.
        let closed = |p: &Self| span.with_end(p.prev().end);
        match token {
            Token::LeftParen
                if self.close_of(start).is_some_and(|close| self.starts_body(close + 1)) =>
            {
                self.lambda()
            }
            Token::Match => self.match_expression(),
            Token::LeftParen => {
                self.pos += 1;
                let inner = self.expression()?;
                self.expect(&Token::RightParen, msg::expected_close_paren())?;
                Ok(expr(*inner.kind, closed(self)))
            }
            Token::Asm => self.asm(),
            Token::LeftBrace => {
                self.pos += 1;
                let items = self.list(&Token::RightBrace, Self::initializer_item)?;
                self.expect(&Token::RightBrace, msg::expected_close_brace_after_initializer())?;
                Ok(expr(E::Initializer { items }, closed(self)))
            }
            Token::LeftBracket => {
                self.pos += 1;
                let elements = self.list(&Token::RightBracket, Self::expression)?;
                self.expect(
                    &Token::RightBracket,
                    msg::expected_close_bracket_after_array_tuple_literal(),
                )?;
                Ok(expr(E::Tuple(elements), closed(self)))
            }
            Token::At => self.macro_call(),
            _ => {
                if let Some(mut literal) = Self::literal(token) {
                    self.pos += 1;
                    let mut span = span;
                    // "A" "B" is "AB".
                    if let ast::Literal::String(text) = &mut literal {
                        while let Some(Token::StringLiteral(part)) = self.peek() {
                            text.push_str(part);
                            span.end = self.here().end;
                            self.pos += 1;
                        }
                    }
                    return Ok(expr(E::Literal(literal), span));
                }
                let name = match token {
                    Token::Identifier(name) => name.as_str(),
                    Token::Static | Token::Volatile => {
                        return self.error(msg::unsupported_primary_expression());
                    }
                    _ => match token.keyword_name() {
                        Some(name) => name,
                        None => {
                            return self.error(msg::unsupported_primary_expression());
                        }
                    },
                };
                if let Some(value) = self.type_expression() {
                    return Ok(value);
                }
                self.pos += 1;
                Ok(expr(E::Identifier(ident(name, span)), span))
            }
        }
    }

    /// `.field = v`, `[i] = v` or a positional value in `{...}`.
    fn initializer_item(&mut self) -> Result<ast::InitializerItem, ParseError> {
        if self.eat(&Token::Dot) {
            let name = self.ident(msg::expected_field_name_in_initializer())?;
            self.expect(&Token::Assign, msg::expected_equals_in_initializer_field())?;
            return Ok(ast::InitializerItem::Field { name, value: self.expression()? });
        }
        // `[i] = v` is designated; `[a, b]` is a tuple value.
        let designated = self.at(&Token::LeftBracket)
            && self.close_of(self.pos).is_some_and(|close| {
                close + 1 < self.end && self.tokens[close + 1].kind == Token::Assign
            });
        if !designated {
            return Ok(ast::InitializerItem::Positional(self.expression()?));
        }
        self.pos += 1;
        let index = self.expression()?;
        self.expect(&Token::RightBracket, msg::expected_close_bracket_in_initializer_index())?;
        self.expect(&Token::Assign, msg::expected_equals_in_initializer_index())?;
        Ok(ast::InitializerItem::Index { index, value: self.expression()? })
    }

    /// `asm("code" ..., [inputs], ["clobbers"])`.
    fn asm(&mut self) -> Result<Expression, ParseError> {
        let start = self.tokens[self.pos].span;
        self.pos += 1;
        self.expect(&Token::LeftParen, msg::expected_open_paren_after_asm())?;
        let open = self.prev();
        let mut code: Option<String> = None;
        while let Some(Token::StringLiteral(line)) = self.peek() {
            self.pos += 1;
            match &mut code {
                None => code = Some(line.clone()),
                Some(code) => {
                    if !code.ends_with('\n') {
                        code.push('\n');
                    }
                    code.push_str(line);
                }
            }
        }
        let Some(code) = code else {
            return self.error_at(open, msg::asm_expects_a_string_literal());
        };
        let mut inputs = Vec::new();
        if self.eat(&Token::Comma) {
            self.expect(&Token::LeftBracket, msg::expected_asm_inputs_open())?;
            inputs = self.list(&Token::RightBracket, Self::expression)?;
            self.expect(&Token::RightBracket, msg::expected_close_bracket_after_asm_inputs())?;
        }
        let mut clobbers = Vec::new();
        if self.eat(&Token::Comma) {
            self.expect(&Token::LeftBracket, msg::expected_asm_clobbers_open())?;
            clobbers = self.list(&Token::RightBracket, |p| {
                let Some(Token::StringLiteral(name)) = p.peek() else {
                    return p.error(msg::asm_clobbers_must_be_string_literals());
                };
                p.pos += 1;
                Ok(name.clone())
            })?;
            self.expect(&Token::RightBracket, msg::expected_close_bracket_after_asm_clobbers())?;
        }
        self.expect(&Token::RightParen, msg::expected_close_paren_after_asm_string())?;
        Ok(expr(E::Asm { code, inputs, clobbers }, start.with_end(self.prev().end)))
    }

    /// `@name`, `@name<T>` or `@name(args)`.
    fn macro_call(&mut self) -> Result<Expression, ParseError> {
        let start = self.tokens[self.pos].span;
        self.pos += 1;
        let name = self.ident(msg::expected_identifier_as_macro_name())?;
        let mut args = Vec::new();
        if self.at(&Token::Less) {
            let types = self.speculate(|p| {
                p.pos += 1;
                let types = p.list(&Token::Greater, |p| match p.ty(Grammar::Expression) {
                    Some(ty) => Ok(ast::MacroArg::Type(ty)),
                    None => p.error(msg::expected_type()),
                });
                types.ok().filter(|types| !types.is_empty() && p.eat(&Token::Greater))
            });
            args = types.unwrap_or_default();
        }
        if self.eat(&Token::LeftParen) {
            args.extend(
                self.list(&Token::RightParen, |p| p.expression().map(ast::MacroArg::Expression))?,
            );
            self.expect(&Token::RightParen, msg::expected_close_paren_after_macro_arguments())?;
        }
        Ok(expr(E::MacroCall { name, args }, start.with_end(self.prev().end)))
    }

    /// `match e { pattern [, guard]: body, ... }`.
    pub(super) fn match_expression(&mut self) -> Result<Expression, ParseError> {
        let start = self.tokens[self.pos].span;
        self.pos += 1;
        let scrutinee = self.expression()?;
        self.expect(&Token::LeftBrace, msg::expected_open_brace_after_match_expression())?;
        let mut arms = Vec::new();
        while !self.eof() && !self.at(&Token::RightBrace) {
            arms.push(self.match_arm()?);
            self.eat(&Token::Comma);
        }
        self.expect(&Token::RightBrace, msg::unterminated_match_expression())?;
        let span = start.with_end(self.prev().end);
        Ok(expr(E::Match { expression: Box::new(scrutinee), arms }, span))
    }

    fn match_arm(&mut self) -> Result<ast::MatchArm, ParseError> {
        let mut binds = Vec::new();
        let pattern = self.pattern(&mut binds)?;
        if is_tuple_bind(&pattern) {
            return self.error_at(pattern.span, msg::move_tuple());
        }
        let mut guard = None;
        if self.at(&Token::Comma) {
            if !binds.is_empty() {
                return self.error(msg::tuple_arm_guard());
            }
            self.pos += 1;
            guard = Some(self.expression()?);
        }
        self.expect(&Token::Colon, msg::expected_colon_after_match_pattern())?;
        let body = if self.at(&Token::LeftBrace) {
            let block = self.braces(msg::unterminated_match_arm_block(), true)?;
            let span = block.span;
            expr(E::Block(block), span)
        } else {
            self.expression()?
        };
        let body = attach_tuple_binds(binds, body);
        let span = pattern.span.extend_to(&body.span);
        Ok(ast::MatchArm { pattern, guard, body, span })
    }

    /// Whether `=>`, or a capture list and `=>`, starts at `index`.
    fn starts_body(&self, index: usize) -> bool {
        let is_list = self.tokens.get(index).is_some_and(|t| t.kind == Token::LeftBracket);
        self.is_arrow(index)
            || is_list && self.close_of(index).is_some_and(|close| self.is_arrow(close + 1))
    }

    /// `(T x, y, &mut z) [copy a, &b] => body`.
    fn lambda(&mut self) -> Result<Expression, ParseError> {
        let open = self.tokens[self.pos].span;
        let Some(close) = self.close_of(self.pos) else {
            return self.error(msg::expected_close_paren());
        };
        self.pos += 1;
        let parameters =
            self.within(close, |p| p.list(&Token::RightParen, Self::lambda_parameter))?;
        self.pos = close + 1;
        let captures = if self.at(&Token::LeftBracket) { self.capture_list()? } else { Vec::new() };
        self.expect(&Token::FatArrow, msg::LAMBDA_ARROW_EXPECTED)?;
        let body = if self.at(&Token::LeftBrace) {
            self.block(msg::LAMBDA_BODY_UNTERMINATED)?
        } else {
            let value = self.expression()?;
            let span = value.span;
            let statements = vec![Statement { kind: StatementKind::Return(Some(value)), span }];
            Block { statements, span }
        };
        let span = open.extend_to(&body.span);
        Ok(expr(E::Lambda { parameters, captures, body }, span))
    }

    /// `[copy a, move b, &c, &mut d]`.
    fn capture_list(&mut self) -> Result<Vec<ast::LambdaCapture>, ParseError> {
        let start = self.tokens[self.pos].span;
        let Some(close) = self.close_of(self.pos) else {
            return self.error(msg::CAPTURE_EXPECTED);
        };
        self.pos += 1;
        let captures = self.within(close, |p| p.list(&Token::RightBracket, Self::capture))?;
        self.pos = close + 1;
        if captures.is_empty() {
            return self.error_at(start.extend_to(&self.prev()), msg::CAPTURE_LIST_EMPTY);
        }
        Ok(captures)
    }

    fn capture(&mut self) -> Result<ast::LambdaCapture, ParseError> {
        use ast::CaptureMode as Mode;
        let start = self.pos;
        let is_name = |token: Option<&Token>| matches!(token, Some(Token::Identifier(_)));
        let mode = if self.eat(&Token::Move) {
            Mode::Move
        } else if self.eat(&Token::BitwiseAnd) {
            if self.eat(&Token::Mut) { Mode::Mutable } else { Mode::Shared }
        } else if matches!(self.peek(), Some(Token::Identifier(word)) if word == "copy")
            && is_name(self.nth(1))
        {
            self.pos += 1;
            Mode::Copy
        } else if let Some(Token::Identifier(name)) = self.peek() {
            return self.error(msg::capture_needs_mode(name));
        } else {
            return self.error(msg::CAPTURE_EXPECTED);
        };
        let name = self.ident(msg::CAPTURE_EXPECTED)?;
        if !self.eof() && !self.at(&Token::Comma) {
            return self.error(msg::CAPTURE_IS_A_NAME);
        }
        let span = name.span;
        Ok(ast::LambdaCapture {
            mode,
            value: expr(E::Identifier(name), span),
            span: self.span_from(start),
        })
    }

    fn lambda_parameter(&mut self) -> Result<ast::LambdaParameter, ParseError> {
        use ast::LambdaParameterMode as Mode;
        let start = self.tokens[self.pos].span;
        if self.at(&Token::Move) {
            return self.retired_move_parameter();
        }
        let mode = if self.eat(&Token::BitwiseAnd) {
            if self.eat(&Token::Mut) { Mode::Mutable } else { Mode::Shared }
        } else {
            Mode::Value
        };
        // The parameter runs to the next comma; its last token is the name.
        let type_start = self.pos;
        let mut depth = 0usize;
        let end = (type_start..self.end)
            .find(|&index| {
                match self.tokens[index].kind {
                    Token::LeftParen | Token::LeftBracket | Token::Less => depth += 1,
                    Token::RightParen | Token::RightBracket | Token::Greater => {
                        depth = depth.saturating_sub(1)
                    }
                    Token::Comma => return depth == 0,
                    _ => {}
                }
                false
            })
            .unwrap_or(self.end);
        let name = self.tokens[type_start..end].last().and_then(|last| match &last.kind {
            Token::Identifier(name) => Some(ident(name.clone(), last.span)),
            _ => None,
        });
        let Some(name) = name else {
            return self.error_at(start, msg::LAMBDA_PARAMETER_NAME_EXPECTED);
        };
        let type_annotation = if end - 1 == type_start {
            None
        } else {
            match self.within(end - 1, |p| p.ty(Grammar::Declaration).filter(|_| p.eof())) {
                Some(ty) => Some(ty),
                None => {
                    let span = self.tokens[type_start].span.extend_to(&name.span);
                    return self.error_at(span, msg::LAMBDA_PARAMETER_INVALID_TYPE);
                }
            }
        };
        self.pos = end;
        let span = start.extend_to(&name.span);
        Ok(ast::LambdaParameter { name, type_annotation, mode, span })
    }
}

fn prefix(operator: ast::UnaryOperator) -> Box<dyn FnOnce(Box<Expression>) -> E> {
    Box::new(move |operand| E::Unary { operator, operand })
}

fn binary(left: Expression, operator: Op, right: Expression) -> Expression {
    let span = left.span.extend_to(&right.span);
    expr(E::Binary { left: Box::new(left), operator, right: Box::new(right) }, span)
}
