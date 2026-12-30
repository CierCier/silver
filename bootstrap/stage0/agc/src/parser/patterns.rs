//! Match and `let` patterns.

use std::sync::atomic::{AtomicUsize, Ordering};

use super::ParseError;
use super::ast::{self, Block, ExpressionKind, Pattern, PatternKind, Statement, StatementKind};
use super::cursor::{Parser, expr, ident};
use crate::lexer::Token;

/// Starts the name of the local that a `[a, b]` payload pattern is read through.
pub const HIDDEN_PREFIX: &str = ".agc.match_tuple.";
static HIDDEN_COUNT: AtomicUsize = AtomicUsize::new(0);

pub(super) const MOVE_TUPLE: &str = "`move [...]` only applies to an enum payload, as in `Some(move [a, b])`";

/// A `[...]` or `move [...]` sub-pattern of a match arm. The arm pattern binds
/// `name` in its place, and the arm body starts with `let <pattern> = [move] name;`.
pub(super) struct TupleBind {
    name: String,
    is_move: bool,
    pattern: Pattern,
}

/// Whether the whole pattern is a `move [...]`.
pub(super) fn is_tuple_bind(pattern: &Pattern) -> bool {
    matches!(&pattern.kind, PatternKind::Move(name) if name.name.starts_with(HIDDEN_PREFIX))
}

/// Starts an arm body with `let [..] = [move] <hidden name>;` for each deferred
/// tuple pattern. A block body gets the statements in place (so a diverging
/// block stays one); any other body becomes a value block ending in it.
pub(super) fn attach_tuple_binds(binds: Vec<TupleBind>, body: ast::Expression) -> ast::Expression {
    if binds.is_empty() {
        return body;
    }
    let span = body.span;
    let mut statements: Vec<Statement> = binds
        .into_iter()
        .map(|bind| {
            let span = bind.pattern.span;
            let mut value = expr(ExpressionKind::Identifier(ident(bind.name, span)), span);
            if bind.is_move {
                value = expr(ExpressionKind::Move(Box::new(value)), span);
            }
            let binding = ast::LetStatement {
                pattern: bind.pattern,
                type_annotation: None,
                initializer: Some(value),
                is_mutable: true,
                is_static: false,
                is_volatile: false,
            };
            Statement {
                kind: StatementKind::Let(binding),
                span,
            }
        })
        .collect();
    let block_span = match *body.kind {
        ExpressionKind::Block(block) => {
            statements.extend(block.statements);
            block.span
        }
        _ => {
            statements.push(Statement {
                kind: StatementKind::Expression(body),
                span,
            });
            span
        }
    };
    expr(
        ExpressionKind::Block(Block {
            statements,
            span: block_span,
        }),
        span,
    )
}

impl<'t> Parser<'t> {
    /// `[a, _, [b, c]]` at the cursor: names, `_` or nested tuple patterns.
    pub(super) fn tuple_pattern(&mut self) -> Result<Pattern, ParseError> {
        let start = self.pos;
        self.pos += 1;
        let mut items = Vec::new();
        while !self.eof() && !self.at(&Token::RightBracket) {
            items.push(match self.peek() {
                Some(Token::LeftBracket) => self.nested(Self::tuple_pattern)?,
                Some(Token::Identifier(name)) => {
                    self.pos += 1;
                    let span = self.prev();
                    let kind = match name.as_str() {
                        "_" => PatternKind::Wildcard,
                        _ => PatternKind::Identifier(ident(name.clone(), span)),
                    };
                    Pattern { kind, span }
                }
                Some(Token::Move) => {
                    return self.error(
                        "`move` cannot appear inside a tuple pattern; write `move [a, b]` to move the whole tuple",
                    );
                }
                _ => return self.error("expected a name, `_` or a nested `[...]` in tuple pattern"),
            });
            if !self.eat(&Token::Comma) && !self.at(&Token::RightBracket) {
                return self.error("expected ',' between tuple pattern elements, or ']'");
            }
        }
        if !self.eat(&Token::RightBracket) || items.is_empty() {
            return self.error_at(
                self.tokens[start].span,
                "expected a non-empty tuple pattern closed by ']'",
            );
        }
        Ok(Pattern {
            kind: PatternKind::Tuple(items),
            span: self.span_from(start),
        })
    }

    /// `[a, b]` or `move [a, b]` (cursor on the `[`) inside a match pattern:
    /// binds a hidden name here and records the destructuring for the arm body.
    fn tuple_bind(&mut self, is_move: bool, binds: &mut Vec<TupleBind>) -> Result<Pattern, ParseError> {
        let start = self.pos - usize::from(is_move);
        let pattern = self.tuple_pattern()?;
        let name = format!("{HIDDEN_PREFIX}{}", HIDDEN_COUNT.fetch_add(1, Ordering::Relaxed));
        let span = self.span_from(start);
        let hidden = ident(name.clone(), span);
        binds.push(TupleBind { name, is_move, pattern });
        let kind = if is_move {
            PatternKind::Move(hidden)
        } else {
            PatternKind::Identifier(hidden)
        };
        Ok(Pattern { kind, span })
    }

    pub(super) fn pattern(&mut self, binds: &mut Vec<TupleBind>) -> Result<Pattern, ParseError> {
        self.nested(|p| p.pattern_parts(binds, true))
    }

    /// Scans to the next arm/pattern separator, skipping balanced brackets, to
    /// detect `..`, `..=`, or `...` without speculatively parsing a non-range
    /// pattern as an expression.
    fn has_range_operator(&self) -> bool {
        let mut i = self.pos;
        while i < self.end {
            match self.tokens[i].kind {
                Token::DotDot | Token::DotDotEq | Token::DotDotDot => return true,
                Token::Comma | Token::Colon | Token::RightParen | Token::RightBrace | Token::Semicolon => break,
                _ => i = self.close_of(i).unwrap_or(i) + 1,
            }
        }
        false
    }

    fn range_pattern(&mut self) -> Result<Pattern, ParseError> {
        let first = self.pos;
        let start_expr = self.nested(Self::unary)?;
        if self.at(&Token::DotDotDot) {
            return self.error(
                "use '..' for an exclusive range or '..=' for an inclusive range, not '...'",
            );
        }
        let inclusive = self.eat(&Token::DotDotEq);
        if !inclusive {
            self.expect(&Token::DotDot, "expected '..' or '..=' in range pattern")?;
        }
        if matches!(
            self.peek(),
            None | Some(Token::Colon | Token::Comma | Token::RightParen | Token::RightBrace)
        ) {
            let op = if inclusive { "..=" } else { ".." };
            return self.error(format!("expected upper bound after '{op}' in range pattern"));
        }
        let end_expr = self.nested(Self::unary)?;
        Ok(Pattern {
            kind: PatternKind::Range {
                start: Box::new(start_expr),
                end: Box::new(end_expr),
                inclusive,
            },
            span: self.span_from(first),
        })
    }

    fn pattern_parts(
        &mut self,
        binds: &mut Vec<TupleBind>,
        top_level: bool,
    ) -> Result<Pattern, ParseError> {
        let Some(token) = self.peek() else {
            return self.error("expected match pattern");
        };
        if self.has_range_operator() {
            return self.range_pattern();
        }
        if *token == Token::LeftBracket {
            return self.tuple_bind(false, binds);
        }
        let start = self.pos;
        self.pos += 1;
        let span = self.prev();
        if *token == Token::Minus {
            let Some(next) = self.peek().cloned() else {
                return self.error_at(span, "expected numeric literal or 'inf' after '-' in match pattern");
            };
            self.pos += 1;
            let full_span = self.span_from(start);
            return match next {
                Token::IntLiteral(raw) => {
                    let mag = raw as u128;
                    if mag > (1u128 << 127) {
                        return self.error_at(full_span, "negative integer pattern overflows 'i128'");
                    }
                    let value = 0u128.wrapping_sub(mag) as i128;
                    Ok(Pattern {
                        kind: PatternKind::NegativeInteger(value),
                        span: full_span,
                    })
                }
                Token::FloatLiteral(value) => Ok(Pattern {
                    kind: PatternKind::Literal(ast::Literal::Float(-value)),
                    span: full_span,
                }),
                Token::Identifier(ref name) if top_level && name == "inf" => Ok(Pattern {
                    kind: PatternKind::Inf { negative: true },
                    span: full_span,
                }),
                Token::Identifier(ref name) if top_level && name == "nan" => self.error_at(
                    full_span,
                    "'-nan' is not a valid match pattern; use 'nan' to match any NaN",
                ),
                _ => self.error_at(
                    full_span,
                    "expected numeric literal or 'inf' after '-' in match pattern",
                ),
            };
        }
        if let Some(literal) = Self::literal(token) {
            return Ok(Pattern {
                kind: PatternKind::Literal(literal),
                span,
            });
        }
        if *token == Token::Move {
            if self.at(&Token::LeftBracket) {
                return self.tuple_bind(true, binds);
            }
            let name = self.ident("expected identifier after 'move' in pattern")?;
            return Ok(Pattern {
                kind: PatternKind::Move(name),
                span: self.span_from(start),
            });
        }
        let Token::Identifier(name) = token else {
            return self.error_at(span, "unsupported match pattern");
        };
        if name == "_" {
            return Ok(Pattern {
                kind: PatternKind::Wildcard,
                span,
            });
        }
        if top_level && name == "nan" {
            return Ok(Pattern {
                kind: PatternKind::Nan,
                span,
            });
        }
        if top_level && name == "inf" {
            return Ok(Pattern {
                kind: PatternKind::Inf { negative: false },
                span,
            });
        }
        let capitalized = name.starts_with(char::is_uppercase);
        // `Type.Variant(..)`, or a bare `Variant(..)` whose enum type the
        // checker infers from the scrutinee (an empty path).
        let (path, variant) = if self.eat(&Token::Dot) {
            (
                vec![ident(name, span)],
                self.ident("expected variant name in enum pattern")?,
            )
        } else if capitalized {
            (Vec::new(), ident(name, span))
        } else {
            return Ok(Pattern {
                kind: PatternKind::Identifier(ident(name, span)),
                span,
            });
        };
        let mut data = None;
        if self.eat(&Token::LeftParen) {
            let mut fields = vec![self.nested(|p| p.pattern_parts(binds, false))?];
            while self.eat(&Token::Comma) {
                fields.push(self.nested(|p| p.pattern_parts(binds, false))?);
            }
            self.expect(&Token::RightParen, "expected ')' in enum variant pattern")?;
            // Several payload bindings are one tuple pattern.
            let tuple_span = span.extend_to(if path.is_empty() {
                &self.tokens[self.pos - 1].span
            } else {
                &variant.span
            });
            data = Some(Box::new(match <[Pattern; 1]>::try_from(fields) {
                Ok([field]) => field,
                Err(fields) => Pattern {
                    kind: PatternKind::Tuple(fields),
                    span: tuple_span,
                },
            }));
        }
        let end = if self.eof() { span.start } else { self.here().start };
        Ok(Pattern {
            kind: PatternKind::Enum { path, variant, data },
            span: span.with_end(end),
        })
    }
}
