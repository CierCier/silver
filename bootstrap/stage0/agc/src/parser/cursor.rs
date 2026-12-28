//! The token cursor every part of the parser reads through.
//!
//! The parser is recursive descent over one token slice. A construct that has a
//! known last token (`;`, `)`, the `{` after an iterable) is parsed [`within`]
//! that bound, so nothing inside it can run past it.
//!
//! Where the grammar is ambiguous, a reading is tried and the position restored
//! when it fails ([`speculate`]):
//! - declaration or expression statement: see `Parser::is_declaration`;
//! - `<`: generic arguments when the whole list reads as such, else less-than.
//!   `>>` is two `>` tokens, so it closes two lists or shifts;
//! - `(`: a lambda before `=>`, a cast when it holds a pointer or keyword type,
//!   else a parenthesized expression.
//!
//! [`within`]: Parser::within
//! [`speculate`]: Parser::speculate

use rustc_hash::{FxHashMap, FxHashSet};

use super::ParseError;
use super::ast::{self, Expression, ExpressionKind, Identifier};
use super::types::GenericArgs;
use crate::lexer::{LexToken, Span, Token};

/// Names that decide whether `name ...` starts a declaration.
#[derive(Default)]
pub(crate) struct Names {
    /// The file's structs, enums, traits and imported names, wherever they are,
    /// and the type parameters in scope.
    pub types: FxHashSet<String>,
    /// Types declared in this file, without type parameters: a bare name in an
    /// impl's self type that is not one of these is a parameter.
    pub declared: FxHashSet<String>,
}

/// How many blocks, `else if`s, operators or type suffixes may contain each
/// other. Every later pass recurses once per level, on `driver::STACK_BYTES`.
const MAX_NESTING: usize = 2000;

pub(crate) struct Parser<'t> {
    pub tokens: &'t [LexToken],
    pub pos: usize,
    /// Index after the last token the current construct may read.
    pub end: usize,
    /// For each opening bracket, the index of its closer of the same kind.
    closers: Vec<usize>,
    pub names: Names,
    pub depth: usize,
    /// Levels the current construct is inside of.
    pub nesting: usize,
    /// The deepest level read in the innermost `nested`, which a node that
    /// wraps what was read moves down.
    pub deepest: usize,
    /// How many levels the last type read has.
    pub type_height: usize,
    /// The error for exceeding `MAX_NESTING`. It ends the parse: no other
    /// reading of the source is tried after it.
    pub too_deep: Option<ParseError>,
    /// An error found while trying a type, such as an empty generic argument
    /// slot. A failed item reports it instead of the later, vaguer error.
    pub type_error: Option<ParseError>,
    /// Generic argument lists already read. A slot is tried as a type and then
    /// as a value, and both parse the lists nested in it, so without this the
    /// work doubles with each level of `f<f<1>() * n>()`. Each entry has the
    /// list, the index after it and its levels.
    pub generic_args: FxHashMap<(usize, usize, bool), (GenericArgs, usize, usize)>,
}

pub(super) fn expr(kind: ExpressionKind, span: Span) -> Expression {
    Expression {
        kind: Box::new(kind),
        span,
        ty: Default::default(),
        methods: Default::default(),
    }
}

pub(super) fn ident(name: impl Into<String>, span: Span) -> Identifier {
    Identifier {
        name: name.into(),
        span,
    }
}

/// The name a token spells where a type name is expected.
pub(super) fn type_name(token: &Token) -> Option<&str> {
    match token {
        Token::Identifier(name) => Some(name),
        Token::Vec => Some("Vec"),
        Token::Optional => Some("Optional"),
        _ => None,
    }
}

impl<'t> Parser<'t> {
    pub fn new(tokens: &'t [LexToken], names: Names) -> Self {
        let mut closers = vec![usize::MAX; tokens.len()];
        let mut open: [Vec<usize>; 3] = Default::default();
        for (index, token) in tokens.iter().enumerate() {
            let (kind, opens) = match token.kind {
                Token::LeftParen => (0, true),
                Token::RightParen => (0, false),
                Token::LeftBracket => (1, true),
                Token::RightBracket => (1, false),
                Token::LeftBrace => (2, true),
                Token::RightBrace => (2, false),
                _ => continue,
            };
            if opens {
                open[kind].push(index);
            } else if let Some(opener) = open[kind].pop() {
                closers[opener] = index;
            }
        }
        Self {
            tokens,
            pos: 0,
            end: tokens.len(),
            closers,
            names,
            depth: 0,
            nesting: 0,
            deepest: 0,
            type_height: 0,
            too_deep: None,
            type_error: None,
            generic_args: Default::default(),
        }
    }

    pub fn eof(&self) -> bool {
        self.pos >= self.end
    }

    pub fn nth(&self, offset: usize) -> Option<&'t Token> {
        let index = self.pos + offset;
        (index < self.end).then(|| &self.tokens[index].kind)
    }

    pub fn peek(&self) -> Option<&'t Token> {
        self.nth(0)
    }

    pub fn at(&self, kind: &Token) -> bool {
        self.peek() == Some(kind)
    }

    pub fn eat(&mut self, kind: &Token) -> bool {
        let found = self.at(kind);
        self.pos += usize::from(found);
        found
    }

    /// The span of the token at the cursor, or of the last token.
    pub fn here(&self) -> Span {
        self.tokens
            .get(self.pos)
            .or(self.tokens.last())
            .map(|token| token.span)
            .unwrap_or_default()
    }

    /// The span of the last token read.
    pub fn prev(&self) -> Span {
        self.tokens[self.pos - 1].span
    }

    /// From the token at `start` through the last token read.
    pub fn span_from(&self, start: usize) -> Span {
        self.tokens[start].span.extend_to(&self.prev())
    }

    pub fn error_at<T>(&self, span: Span, message: impl Into<String>) -> Result<T, ParseError> {
        Err(ParseError {
            message: message.into(),
            span,
        })
    }

    pub fn error<T>(&self, message: impl Into<String>) -> Result<T, ParseError> {
        self.error_at(self.here(), message)
    }

    /// Runs `parse` one level deeper.
    pub fn nested<T>(&mut self, parse: impl FnOnce(&mut Self) -> Result<T, ParseError>) -> Result<T, ParseError> {
        let siblings = self.deepest;
        self.nesting += 1;
        self.deepest = self.nesting;
        let result = self.wrap(0).and_then(|()| parse(self));
        self.nesting -= 1;
        self.deepest = self.deepest.max(siblings);
        result
    }

    /// Counts `levels` nodes around all that the innermost `nested` has read.
    pub fn wrap(&mut self, levels: usize) -> Result<(), ParseError> {
        self.deepest += levels;
        if self.deepest > MAX_NESTING && self.too_deep.is_none() {
            let message = format!("nesting exceeds maximum depth ({MAX_NESTING})");
            self.too_deep = self.error::<()>(message).err();
        }
        self.too_deep.clone().map_or(Ok(()), Err)
    }

    pub fn expect(&mut self, kind: &Token, message: &str) -> Result<Span, ParseError> {
        if !self.eat(kind) {
            return self.error(message);
        }
        Ok(self.prev())
    }

    pub fn ident(&mut self, message: &str) -> Result<Identifier, ParseError> {
        let Some(Token::Identifier(name)) = self.peek() else {
            return self.error(message);
        };
        self.pos += 1;
        Ok(ident(name.clone(), self.prev()))
    }

    /// The closer of the bracket at `open`, when it is inside the current bound.
    pub fn close_of(&self, open: usize) -> Option<usize> {
        self.closers.get(open).copied().filter(|&close| close < self.end)
    }

    /// The closer of the `kind` bracket at the cursor, else `message`.
    pub fn bracket(&self, kind: &Token, message: &str) -> Result<usize, ParseError> {
        match self.close_of(self.pos).filter(|_| self.at(kind)) {
            Some(close) => Ok(close),
            None => self.error(message),
        }
    }

    /// Runs `parse` with nothing readable at or after `end`.
    pub fn within<T>(&mut self, end: usize, parse: impl FnOnce(&mut Self) -> T) -> T {
        let outer = std::mem::replace(&mut self.end, end);
        let result = parse(self);
        self.end = outer;
        result
    }

    /// Reads what is between the bracket at the cursor and `close`, and steps
    /// past both.
    pub fn inside<T>(
        &mut self,
        close: usize,
        parse: impl FnOnce(&mut Self) -> Result<T, ParseError>,
    ) -> Result<T, ParseError> {
        self.pos += 1;
        let result = self.within(close, parse)?;
        self.pos = close + 1;
        Ok(result)
    }

    /// `member`s filling the bracket that closes at `close`.
    pub fn members<T>(
        &mut self,
        close: usize,
        mut member: impl FnMut(&mut Self) -> Result<T, ParseError>,
    ) -> Result<Vec<T>, ParseError> {
        self.inside(close, |p| {
            let mut members = Vec::new();
            while !p.eof() {
                members.push(member(p)?);
            }
            Ok(members)
        })
    }

    /// Runs `parse`, restoring the position when it returns `None`.
    pub fn speculate<T>(&mut self, parse: impl FnOnce(&mut Self) -> Option<T>) -> Option<T> {
        let start = self.pos;
        let result = parse(self);
        if result.is_none() {
            self.pos = start;
        }
        result
    }

    /// Items separated by commas, with an optional trailing one, up to `close`.
    pub fn list<T>(
        &mut self,
        close: &Token,
        mut item: impl FnMut(&mut Self) -> Result<T, ParseError>,
    ) -> Result<Vec<T>, ParseError> {
        let mut items = Vec::new();
        while !self.eof() && !self.at(close) {
            items.push(item(self)?);
            if !self.eat(&Token::Comma) {
                break;
            }
        }
        Ok(items)
    }

    /// The `;` that ends the statement at the cursor, outside any bracket.
    pub fn terminator(&self) -> Option<usize> {
        let mut open = [0usize; 3];
        for index in self.pos..self.end {
            match self.tokens[index].kind {
                Token::LeftParen => open[0] += 1,
                Token::RightParen => open[0] = open[0].saturating_sub(1),
                Token::LeftBracket => open[1] += 1,
                Token::RightBracket => open[1] = open[1].saturating_sub(1),
                Token::LeftBrace => open[2] += 1,
                Token::RightBrace => open[2] = open[2].saturating_sub(1),
                Token::Semicolon if open == [0; 3] => return Some(index),
                _ => {}
            }
        }
        None
    }

    /// Parses up to the statement's `;` and past it.
    pub fn through_semicolon<T>(
        &mut self,
        missing: &str,
        parse: impl FnOnce(&mut Self) -> Result<T, ParseError>,
    ) -> Result<T, ParseError> {
        let Some(end) = self.terminator() else {
            return self.error(missing);
        };
        let result = self.within(end, parse)?;
        self.pos = end + 1;
        Ok(result)
    }

    /// The `>` that closes the `<` at `open`. A grouped comparison or shift, as
    /// in `<const i32[(8 >> 1)] A>`, neither opens nor closes a list.
    pub fn angle_close(&self, open: usize) -> Option<usize> {
        let (mut group, mut angle) = (0usize, 0usize);
        for index in open..self.end {
            match self.tokens[index].kind {
                Token::LeftParen | Token::LeftBracket | Token::LeftBrace => group += 1,
                Token::RightParen | Token::RightBracket | Token::RightBrace => group = group.checked_sub(1)?,
                Token::Semicolon if group == 0 => return None,
                Token::Less if group == 0 => angle += 1,
                Token::Greater if group == 0 => {
                    angle = angle.checked_sub(1)?;
                    if angle == 0 {
                        return Some(index);
                    }
                }
                _ => {}
            }
        }
        None
    }

    pub fn literal(token: &Token) -> Option<ast::Literal> {
        Some(match token {
            Token::IntLiteral(value) => ast::Literal::Integer(*value),
            Token::FloatLiteral(value) => ast::Literal::Float(*value),
            Token::ComplexLiteral(real, imaginary) => ast::Literal::Complex(*real, *imaginary),
            Token::StringLiteral(value) => ast::Literal::String(value.clone()),
            Token::CharLiteral(value) => ast::Literal::Char(*value),
            Token::True => ast::Literal::Bool(true),
            Token::False => ast::Literal::Bool(false),
            Token::Null => ast::Literal::Null,
            _ => return None,
        })
    }
}
