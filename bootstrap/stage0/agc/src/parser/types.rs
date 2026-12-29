//! Types, generic arguments and parameters, `where` clauses and trait bounds.

use super::ParseError;
use super::ast::{self, Type, TypeKind};
use super::cursor::{Parser, expr, ident, type_name};
use crate::diagnostics::messages as msg;
use crate::lexer::{Span, Token};

/// Where a type is written. Expressions read `[T]` as a tuple and have no
/// lifetimes or `&str` slices; a cast is a declaration type without the slices.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Grammar {
    Declaration,
    Cast,
    Expression,
    /// A type that starts an expression: `path::name[i]` indexes it.
    ExpressionHead,
}

impl Grammar {
    fn in_expression(self) -> bool {
        matches!(self, Grammar::Expression | Grammar::ExpressionHead)
    }

    fn nested(self) -> Self {
        if self == Grammar::ExpressionHead {
            Grammar::Expression
        } else {
            self
        }
    }
}

/// Why a `<...>` list did not parse as generic arguments.
#[derive(Debug, Clone)]
pub(crate) enum ArgsError {
    /// Not an argument list; the caller may try another reading (`a < b`).
    NotArguments,
    /// A slot is empty, as in `Matrix<f64, , 1024>` or `Matrix<f64,>`.
    EmptySlot(Span),
}

pub(crate) type GenericArgs = Result<Vec<Type>, ArgsError>;

fn ty_of(kind: TypeKind, span: Span) -> Type {
    Type {
        kind: Box::new(kind),
        span,
    }
}

fn named(path: Vec<ast::Identifier>, generics: Option<Vec<Type>>, span: Span) -> Type {
    ty_of(TypeKind::Named(ast::NamedType { path, generics }), span)
}

fn value_type(value: ast::Expression) -> Type {
    ty_of(TypeKind::Value(Box::new(value.clone())), value.span)
}

/// A token a function type's parameter list may hold, as in `void(i32, T*)`.
fn is_type_like(token: &Token) -> bool {
    ast::PrimitiveType::from_token(token).is_some()
        || matches!(
            token,
            Token::Vec
                | Token::Optional
                | Token::Identifier(_)
                | Token::IntLiteral(_)
                | Token::Const
                | Token::Volatile
                | Token::Mut
                | Token::Lifetime(_)
                | Token::BitwiseAnd
                | Token::Star
                | Token::Comma
                | Token::DoubleColon
                | Token::Less
                | Token::Greater
                | Token::LeftParen
                | Token::RightParen
                | Token::LeftBracket
                | Token::RightBracket
        )
}

/// Wrap `element` in the array dimensions `bounds`, first dimension outermost
/// (`i32[2][3]` is `Array<Array<i32, 3>, 2>`). An integer literal bound keeps
/// the concrete `TypeKind::Array`. Any other bound becomes the built-in
/// `Array<T, Value(bound)>` until it can be evaluated.
fn wrap_array_dims(element: Type, bounds: Vec<(ast::Expression, Span)>) -> Type {
    // Every dimension spans the whole spelling, as the declarator form did.
    let span = bounds
        .last()
        .map_or(element.span, |(_, brackets)| element.span.extend_to(brackets));
    bounds
        .into_iter()
        .rev()
        .fold(element, |element_type, (bound, brackets)| {
            let literal = match bound.kind.as_ref() {
                ast::ExpressionKind::Literal(ast::Literal::Integer(value)) => i64::try_from(*value).ok(),
                _ => None,
            };
            match literal {
                Some(size) => ty_of(
                    TypeKind::Array(Box::new(ast::ArrayType {
                        element_type: Box::new(element_type),
                        size,
                        span,
                    })),
                    span,
                ),
                None => named(
                    vec![ident("Array", brackets)],
                    Some(vec![element_type, value_type(bound)]),
                    span,
                ),
            }
        })
}

impl<'t> Parser<'t> {
    /// A type at the cursor, or `None` with the cursor unmoved.
    pub(super) fn ty(&mut self, grammar: Grammar) -> Option<Type> {
        let siblings = std::mem::take(&mut self.deepest);
        let ty = self.speculate(|p| p.nested(|p| Ok(p.type_parts(grammar))).ok().flatten());
        self.type_height = self.deepest.saturating_sub(self.nesting);
        self.deepest = if ty.is_some() { self.deepest.max(siblings) } else { siblings };
        ty
    }

    pub(super) fn require_ty(&mut self, message: &str) -> Result<Type, ParseError> {
        match self.ty(Grammar::Declaration) {
            Some(ty) => Ok(ty),
            None => self.error(message),
        }
    }

    fn type_parts(&mut self, grammar: Grammar) -> Option<Type> {
        let (ty, _unused_const, unused_volatile) = self.type_parts_raw(grammar)?;
        // Only a pointee can be volatile as a type; elsewhere it qualifies the
        // declaration, so dropping it here would lose it.
        let dropped = unused_volatile && !grammar.in_expression();
        (!dropped).then_some(ty)
    }

    /// Parses a type with optional leading `const`/`volatile` qualifiers and
    /// reports whether any leading qualifier was not consumed by a trailing `*`
    /// (needed for `Ptr<const T>` and `Ptr<volatile T>`).
    fn type_parts_raw(&mut self, grammar: Grammar) -> Option<(Type, bool, bool)> {
        let start = self.pos;
        let (mut is_const, mut is_volatile) = (false, false);
        loop {
            match self.peek()? {
                Token::Const => is_const = true,
                Token::Volatile => is_volatile = true,
                _ => break,
            }
            self.pos += 1;
        }
        if self.eat(&Token::BitwiseAnd) {
            if is_const || is_volatile {
                return None;
            }
            return self.reference(start, grammar).map(|ty| (ty, false, false));
        }
        let mut ty = self.base_type(grammar)?;
        if self.at(&Token::LeftParen) {
            ty = self.function_type(start, ty, grammar)?;
        }
        let mut consumed_star = false;
        // `*` and `[N]` apply in source order: `T[3]*` points to an array,
        // `T*[3]` is an array of pointers. In `ExpressionHead`, `*` stays
        // multiplication (`Node*(p)` is never a pointer cast).
        loop {
            match self.peek() {
                Some(Token::Star) if grammar != Grammar::ExpressionHead => {
                    self.wrap(1).ok()?;
                    self.pos += 1;
                    let pointer = ast::PointerType {
                        is_mutable: !is_const,
                        is_volatile,
                        inner: Box::new(ty),
                    };
                    ty = ty_of(TypeKind::Pointer(pointer), self.span_from(start));
                    consumed_star = true;
                    is_const = false;
                    is_volatile = false;
                }
                Some(Token::LeftBracket) if grammar != Grammar::ExpressionHead => {
                    let bounds = self.array_bounds().ok()?;
                    self.wrap(bounds.len()).ok()?;
                    ty = wrap_array_dims(ty, bounds);
                }
                _ => break,
            }
        }
        Some((ty, is_const && !consumed_star, is_volatile && !consumed_star))
    }

    /// Built-in `Ptr<T>` (and `Ptr<const T>`, `Ptr<volatile T>`): another
    /// spelling for `T*` / `const T*` / `volatile T*`. Returns `None` when
    /// malformed (empty or multi-argument) so the caller falls through to
    /// generic argument parsing and produces a clear diagnostic.
    fn ptr_type(&mut self, start: usize, grammar: Grammar) -> Option<Type> {
        let open = self.pos;
        let close = self.angle_close(open)?;
        if close == open + 1 {
            return None;
        }
        let inner_grammar = if grammar == Grammar::Declaration {
            Grammar::Declaration
        } else {
            Grammar::Cast
        };
        self.pos = open + 1;
        let parsed = self.within(close, |p| p.type_parts_raw(inner_grammar).filter(|_| p.eof()));
        let Some((inner, is_const, is_volatile)) = parsed else {
            self.pos = open;
            return None;
        };
        self.pos = close + 1;
        self.wrap(1).ok()?;
        let pointer = ast::PointerType {
            is_mutable: !is_const,
            is_volatile,
            inner: Box::new(inner),
        };
        Some(ty_of(TypeKind::Pointer(pointer), self.span_from(start)))
    }

    /// `&T`, `&mut T`, `&'a T`, after the `&`.
    fn reference(&mut self, start: usize, grammar: Grammar) -> Option<Type> {
        let lifetime = match self.peek() {
            Some(Token::Lifetime(name)) if !grammar.in_expression() => {
                self.pos += 1;
                Some(ast::Lifetime {
                    name: name.clone(),
                    span: self.prev(),
                })
            }
            _ => None,
        };
        let is_mutable = self.eat(&Token::Mut);
        let inner = self.ty(grammar.nested())?;
        let span = self.span_from(start);
        if grammar == Grammar::Declaration && !is_mutable {
            if lifetime.is_none() && matches!(*inner.kind, TypeKind::Primitive(ast::PrimitiveType::Str)) {
                let element_type = ty_of(TypeKind::Primitive(ast::PrimitiveType::U8), inner.span);
                let slice = ast::SliceType {
                    element_type: Box::new(element_type),
                };
                return Some(ty_of(TypeKind::Slice(Box::new(slice)), span));
            }
            if matches!(*inner.kind, TypeKind::Slice(_)) {
                return Some(inner);
            }
        }
        let reference = ast::ReferenceType {
            is_mutable,
            lifetime,
            inner: Box::new(inner),
        };
        Some(ty_of(TypeKind::Reference(reference), span))
    }

    fn base_type(&mut self, grammar: Grammar) -> Option<Type> {
        let start = self.pos;
        let token = self.peek()?;
        if *token == Token::LeftBracket {
            self.pos += 1;
            let mut elements = Vec::new();
            let mut comma = false;
            while !self.eat(&Token::RightBracket) {
                elements.push(self.ty(grammar.nested())?);
                if self.eat(&Token::Comma) {
                    comma = true;
                } else if grammar.in_expression() && !self.at(&Token::RightBracket) {
                    return None;
                }
            }
            let kind = match <[Type; 1]>::try_from(elements) {
                Ok([element]) if !comma && !grammar.in_expression() => TypeKind::Slice(Box::new(ast::SliceType {
                    element_type: Box::new(element),
                })),
                Ok(element) => TypeKind::Tuple(element.into()),
                Err(elements) => TypeKind::Tuple(elements),
            };
            return Some(ty_of(kind, self.span_from(start)));
        }
        if type_name(token).is_none() {
            self.pos += 1;
            let span = self.prev();
            if *token == Token::SelfType && !grammar.in_expression() {
                return Some(named(vec![ident("Self", span)], None, span));
            }
            return Some(ty_of(TypeKind::Primitive(ast::PrimitiveType::from_token(token)?), span));
        }
        let mut path = Vec::new();
        loop {
            let name = type_name(self.peek()?)?;
            self.pos += 1;
            path.push(ident(name, self.prev()));
            if !(self.at(&Token::DoubleColon) && self.nth(1).is_some()) {
                break;
            }
            self.pos += 1;
        }
        if path.len() == 1 && path[0].name == "Ptr" && self.at(&Token::Less)
            && let Some(pointer) = self.ptr_type(start, grammar)
        {
            return Some(pointer);
        }
        let generics = if self.at(&Token::Less) {
            match self.generic_args(grammar) {
                Ok(args) => Some(args),
                Err(ArgsError::EmptySlot(span)) if !grammar.in_expression() => {
                    let message = "expected a generic argument; empty slots are not allowed".to_string();
                    self.type_error = Some(ParseError { message, span });
                    return None;
                }
                Err(_) => return None,
            }
        } else {
            None
        };
        Some(named(path, generics, self.span_from(start)))
    }

    /// `R(A, B)` at the `(`. After a named type in an expression, parentheses
    /// are a call instead.
    fn function_type(&mut self, start: usize, return_type: Type, grammar: Grammar) -> Option<Type> {
        let primitive = matches!(*return_type.kind, TypeKind::Primitive(_));
        if grammar.in_expression() && !primitive {
            return Some(return_type);
        }
        let open = self.pos;
        let close = self.close_of(open);
        let typed = |close: usize| {
            self.tokens[open + 1..close]
                .iter()
                .all(|token| is_type_like(&token.kind))
        };
        let Some(close) = close.filter(|&close| grammar.in_expression() || typed(close)) else {
            return (!grammar.in_expression()).then_some(return_type);
        };
        self.pos += 1;
        let parameters = self.within(close, |p| {
            let mut parameters = Vec::new();
            while !p.eof() {
                parameters.push(p.ty(grammar.nested())?);
                if !p.eat(&Token::Comma) && !p.eof() {
                    return None;
                }
            }
            Some(parameters)
        });
        let Some(parameters) = parameters else {
            self.pos = open;
            return (!grammar.in_expression()).then_some(return_type);
        };
        self.pos = close + 1;
        let span = if grammar.in_expression() {
            self.span_from(start)
        } else {
            Span::new(return_type.span.start, self.prev().end)
        };
        self.wrap(1).ok()?;
        let function = ast::FunctionType {
            parameters,
            return_type: Box::new(return_type),
        };
        Some(ty_of(TypeKind::Function(function), span))
    }

    /// `element`, which has `height` levels, with the array suffixes after a
    /// declared name.
    pub(super) fn declared_array(&mut self, element: Type, height: usize) -> Result<Type, ParseError> {
        let bounds = self.nested(|p| {
            let bounds = p.array_bounds().map_err(|span| ParseError {
                message: "expected array size expression".to_string(),
                span,
            })?;
            // The dimensions go around the element and the bounds.
            p.deepest = p.deepest.max(p.nesting + height);
            p.wrap(bounds.len())?;
            Ok(bounds)
        })?;
        Ok(wrap_array_dims(element, bounds))
    }

    /// Consecutive `[bound]` suffixes, each with the span of its brackets.
    /// `Err` holds the span of a missing or invalid bound.
    fn array_bounds(&mut self) -> Result<Vec<(ast::Expression, Span)>, Span> {
        let mut bounds = Vec::new();
        while self.at(&Token::LeftBracket) {
            let open = self.pos;
            let opening = self.tokens[open].span;
            let close = self.close_of(open).ok_or(opening)?;
            if close == open + 1 {
                return Err(self.tokens[close].span);
            }
            self.pos += 1;
            let bound = self.within(close, Self::value).ok_or(self.tokens[open + 1].span)?;
            self.pos = close + 1;
            bounds.push((bound, opening.extend_to(&self.prev())));
        }
        Ok(bounds)
    }

    /// The `<...>` list at the cursor. A slot that parses completely as a type
    /// is a type, so a bare name, `_` and a tuple of names stay types until
    /// name resolution. Any other slot is a value expression.
    pub(super) fn generic_args(&mut self, grammar: Grammar) -> GenericArgs {
        let key = (self.pos, self.end, grammar.in_expression());
        if let Some((parsed, next, height)) = self.generic_args.get(&key).cloned() {
            self.pos = next;
            self.deepest = self.deepest.max(self.nesting + height);
            return self.wrap(0).map_err(|_| ArgsError::NotArguments).and(parsed);
        }
        let open = self.pos;
        let siblings = std::mem::replace(&mut self.deepest, self.nesting);
        let parsed = self.generic_slots(grammar.nested());
        let height = self.deepest - self.nesting;
        self.deepest = self.deepest.max(siblings);
        if parsed.is_err() {
            self.pos = open;
        }
        self.generic_args.insert(key, (parsed.clone(), self.pos, height));
        parsed
    }

    fn generic_slots(&mut self, grammar: Grammar) -> GenericArgs {
        self.pos += 1;
        let mut args = Vec::new();
        loop {
            let end = self.generic_slot_end().ok_or(ArgsError::NotArguments)?;
            let closes = self.tokens[end].kind == Token::Greater;
            if end == self.pos {
                return Err(ArgsError::EmptySlot(self.tokens[end].span));
            } else {
                // `tile_width()` also reads as a function type returning
                // `tile_width`. It stays a type until the parameter it binds
                // says which one it is.
                let arg = self.within(end, |p| {
                    p.speculate(|p| p.ty(grammar).filter(|_| p.eof()))
                        .or_else(|| p.value().map(value_type))
                });
                args.push(arg.ok_or(ArgsError::NotArguments)?);
            }
            self.pos = end + 1;
            if closes {
                return Ok(args);
            }
        }
    }

    /// The `,` or `>` that ends the argument slot at the cursor. `<` and `>`
    /// nest only outside `()`, `[]` and `{}`, so a closing `>` takes priority
    /// over a comparison or shift unless grouped, as in `extent<(N >> 1)>`.
    fn generic_slot_end(&self) -> Option<usize> {
        let (mut group, mut angle) = (0usize, 0usize);
        for index in self.pos..self.end {
            match self.tokens[index].kind {
                Token::LeftParen | Token::LeftBracket | Token::LeftBrace => group += 1,
                Token::RightParen | Token::RightBracket | Token::RightBrace => group = group.checked_sub(1)?,
                _ if group > 0 => {}
                Token::Semicolon => return None,
                Token::Less => angle += 1,
                Token::Greater if angle > 0 => angle -= 1,
                Token::Greater => return Some(index),
                Token::Comma if angle == 0 => return Some(index),
                _ => {}
            }
        }
        None
    }

    /// Generic parameters and a `where` clause, as every declaration header
    /// takes them.
    pub(super) fn header(&mut self) -> Result<Option<ast::Generics>, ParseError> {
        let generics = self.generics()?;
        self.finish_generics(generics)
    }

    pub(super) fn generics(&mut self) -> Result<Option<ast::Generics>, ParseError> {
        self.parse_generics(false)
    }

    pub(super) fn trait_generics(&mut self) -> Result<Option<ast::Generics>, ParseError> {
        self.parse_generics(true)
    }

    fn parse_generics(&mut self, in_trait: bool) -> Result<Option<ast::Generics>, ParseError> {
        if !self.at(&Token::Less) {
            return Ok(None);
        }
        let start = self.pos;
        let Some(close) = self.angle_close(start) else {
            return self.error("unterminated generic parameter list");
        };
        let mut params = Vec::new();
        self.members(close, |p| p.generic_param(&mut params, in_trait))?;
        let span = self.span_from(start);
        if params.is_empty() {
            return self.error_at(span, msg::EMPTY_GENERIC_PARAM_LIST);
        }
        Ok(Some(ast::Generics {
            params,
            where_clause: None,
            span,
        }))
    }

    fn generic_param(&mut self, params: &mut Vec<ast::GenericParam>, in_trait: bool) -> Result<(), ParseError> {
        let trailing = "generic parameters with defaults must be trailing";
        let has_default = params
            .iter()
            .any(|param| matches!(param, ast::GenericParam::Type(param) if param.default.is_some()));
        let has_name = |candidate: &str| {
            params.iter().any(|param| match param {
                ast::GenericParam::Type(param) => param.name.name == candidate,
                ast::GenericParam::Const { name, .. } => name.name == candidate,
                ast::GenericParam::Lifetime(_) => false,
            })
        };
        let start = self.pos;
        let first = self.here();
        match self.peek() {
            Some(Token::Lifetime(name)) => {
                let name_text = name.clone();
                self.pos += 1;
                let mut bounds = Vec::new();
                if self.eat(&Token::Colon) {
                    let mut after_plus = false;
                    loop {
                        let Some(Token::Lifetime(bound)) = self.peek() else {
                            return self.error(if after_plus {
                                msg::EXPECTED_LIFETIME_BOUND_AFTER_PLUS
                            } else {
                                msg::EXPECTED_LIFETIME_BOUND
                            });
                        };
                        bounds.push(ast::Lifetime {
                            name: bound.clone(),
                            span: self.here(),
                        });
                        self.pos += 1;
                        if !self.eat(&Token::Plus) {
                            break;
                        }
                        after_plus = true;
                    }
                }
                if self.at(&Token::Assign) {
                    return self.error("lifetime parameters cannot have defaults");
                }
                if has_default {
                    return self.error_at(first, trailing);
                }
                if params
                    .iter()
                    .any(|param| matches!(param, ast::GenericParam::Lifetime(prev) if prev.name.name == name_text))
                {
                    return self.error_at(first, msg::duplicate_lifetime_parameter(&name_text));
                }
                let span = self.span_from(start);
                let name = ident(name_text, first);
                params.push(ast::GenericParam::Lifetime(ast::LifetimeParam { name, bounds, span }));
                if !self.eof() && !self.at(&Token::Comma) {
                    return self.error(msg::EXPECTED_GENERIC_PARAM_SEPARATOR);
                }
            }
            Some(Token::Const) => {
                self.pos += 1;
                let ty = self.require_ty("expected type after 'const' in generic parameter")?;
                let name = self.ident("expected const generic parameter name")?;
                if self.at(&Token::Assign) {
                    return self.error("const generic parameters cannot have defaults");
                }
                if has_default {
                    return self.error_at(first, trailing);
                }
                if has_name(&name.name) {
                    return self.error_at(name.span, msg::duplicate_generic_parameter(&name.name));
                }
                params.push(ast::GenericParam::Const { name, ty });
                if !self.eof() && !self.at(&Token::Comma) {
                    return self.error("expected ',' or '>' after const generic parameter");
                }
            }
            token => {
                let name = match token {
                    Some(Token::Identifier(name)) => name.as_str(),
                    Some(Token::SelfType) => {
                        return self.error_at(
                            first,
                            if in_trait {
                                msg::TRAIT_SELF_PARAM_IMPLICIT
                            } else {
                                msg::SELF_GENERIC_PARAM_NOT_ALLOWED
                            },
                        );
                    }
                    _ => return self.error("expected generic parameter name"),
                };
                self.pos += 1;
                let bounds = self.bound_set(name)?;
                let default = if self.eat(&Token::Assign) {
                    Some(self.require_ty("expected type after generic parameter default")?)
                } else {
                    None
                };
                if default.is_none() && has_default {
                    return self.error_at(first, trailing);
                }
                if has_name(name) {
                    return self.error_at(first, msg::duplicate_generic_parameter(name));
                }
                params.push(ast::GenericParam::Type(ast::TypeParam {
                    name: ident(name, first),
                    bounds,
                    default,
                    span: self.span_from(start),
                }));
                if !self.eof() && !self.at(&Token::Comma) {
                    return self.error(msg::EXPECTED_GENERIC_PARAM_SEPARATOR);
                }
            }
        }
        self.eat(&Token::Comma);
        Ok(())
    }

    /// `T{A, B, C}`: T implements every trait in the set.
    fn bound_set(&mut self, name: &str) -> Result<Vec<ast::TraitBound>, ParseError> {
        if self.at(&Token::Colon) {
            return self.error(msg::bound_set_colon_form(name));
        }
        if !self.at(&Token::LeftBrace) {
            return Ok(Vec::new());
        }
        let close = self.bracket(&Token::LeftBrace, &msg::bound_set_unterminated(name))?;
        self.pos += 1;
        let bounds = self.within(close, |p| {
            let mut bounds = Vec::new();
            while !p.eof() {
                if p.at(&Token::Comma) {
                    return p.error(msg::bound_set_expected_trait(name));
                }
                let start = p.here();
                bounds.push(p.bound()?);
                if !p.eat(&Token::Comma) && !p.eof() {
                    return p.error_at(start, "invalid trait reference");
                }
            }
            Ok(bounds)
        })?;
        if bounds.is_empty() {
            return self.error(msg::bound_set_empty(name));
        }
        self.pos += 1;
        Ok(bounds)
    }

    pub(super) fn at_where(&self) -> bool {
        matches!(self.peek(), Some(Token::Identifier(word)) if word == "where")
    }

    /// Reads the optional `where` clause. A declaration with only lifetime
    /// parameters and lifetime bounds needs no specialization (`borrow.lifetime`).
    pub(super) fn finish_generics(
        &mut self,
        generics: Option<ast::Generics>,
    ) -> Result<Option<ast::Generics>, ParseError> {
        let generics = generics.filter(|g| g.params.iter().any(|p| !matches!(p, ast::GenericParam::Lifetime(_))));
        if !self.at_where() {
            return Ok(generics);
        }
        let start = self.pos;
        self.pos += 1;
        let mut predicates = Vec::new();
        while !self.eof() {
            predicates.push(self.where_predicate()?);
            if !self.eat(&Token::Comma) {
                break;
            }
        }
        if predicates.is_empty() {
            return self.error_at(self.tokens[start].span, msg::WHERE_CLAUSE_REQUIRES_PREDICATE);
        }
        // A trait default can consume the type bounds when copied into an
        // impl. A leftover lifetime bound must not make the copy a template.
        if generics.is_none() {
            predicates.retain(|p| matches!(p, ast::WherePredicate::Type { .. }));
            if predicates.is_empty() {
                return Ok(None);
            }
        }
        let clause = ast::WhereClause {
            predicates,
            span: self.span_from(start),
        };
        let mut generics = generics.unwrap_or(ast::Generics {
            params: Vec::new(),
            where_clause: None,
            span: clause.span,
        });
        generics.where_clause = Some(clause);
        Ok(Some(generics))
    }

    fn where_predicate(&mut self) -> Result<ast::WherePredicate, ParseError> {
        if let Some(Token::Lifetime(name)) = self.peek() {
            let lifetime = ast::Lifetime {
                name: name.clone(),
                span: self.here(),
            };
            self.pos += 1;
            self.expect(&Token::Colon, "expected ':' after lifetime in where-clause predicate")?;
            let mut bounds = Vec::new();
            loop {
                let Some(Token::Lifetime(bound)) = self.peek() else {
                    let missing = bounds.is_empty()
                        && matches!(
                            self.peek(),
                            None | Some(
                                Token::Comma
                                    | Token::Plus
                                    | Token::RightParen
                                    | Token::LeftParen
                                    | Token::RightBrace
                                    | Token::LeftBrace
                                    | Token::Semicolon
                            )
                        );
                    return self.error(if missing {
                        "where-clause lifetime predicate must include at least one lifetime bound"
                    } else {
                        "where-clause lifetime predicate bounds must be lifetimes"
                    });
                };
                bounds.push(ast::Lifetime {
                    name: bound.clone(),
                    span: self.here(),
                });
                self.pos += 1;
                if !self.eat(&Token::Plus) {
                    return Ok(ast::WherePredicate::Lifetime { lifetime, bounds });
                }
            }
        }
        let bounded_type = self.require_ty("expected where-clause type")?;
        if self.at(&Token::Colon) {
            return self.error(msg::where_bound_set_colon_form());
        }
        // A where clause always names its bounds, so the `{` after the type
        // opens the bound set, never the body.
        if !self.at(&Token::LeftBrace) {
            return self.error(msg::where_bound_set_missing());
        }
        let close = self.bracket(&Token::LeftBrace, &msg::where_bound_set_unterminated())?;
        self.pos += 1;
        let bounds = self.within(close, |p| {
            let bounds = p.list(&Token::RightBrace, Self::bound)?;
            if !p.eof() {
                return p.error(msg::where_bound_set_separator());
            }
            Ok(bounds)
        })?;
        self.pos += 1;
        if bounds.is_empty() {
            return self.error("where-clause predicate must include at least one trait bound");
        }
        Ok(ast::WherePredicate::Type { bounded_type, bounds })
    }

    pub(super) fn bound(&mut self) -> Result<ast::TraitBound, ParseError> {
        Ok(ast::TraitBound {
            trait_ref: self.trait_ref()?,
            is_optional: false,
        })
    }

    pub(super) fn trait_ref(&mut self) -> Result<ast::TraitRef, ParseError> {
        let start = self.pos;
        // `F{Out(Item)}`: a function type written as a bound means "callable
        // like this" (#217), carried as the built-in callable trait with the
        // function type as its argument.
        let saved_type_error = self.type_error.take();
        let callable = self.speculate(|p| {
            p.ty(Grammar::Declaration)
                .filter(|ty| matches!(*ty.kind, TypeKind::Function(_)))
        });
        if let Some(ty) = callable {
            return Ok(ast::TraitRef {
                path: vec![ident(crate::traits::BUILTIN_CALLABLE, self.tokens[start].span)],
                generics: Some(vec![ty]),
                assoc_bindings: Vec::new(),
                span: self.span_from(start),
            });
        }
        // Without a name either, the type's own error says more.
        let mut path = vec![self.ident("expected trait name")?];
        self.type_error = saved_type_error;
        while self.at(&Token::DoubleColon) && self.nth(1).is_some() {
            self.pos += 1;
            path.push(self.ident("invalid trait path segment")?);
        }
        let mut generics = None;
        let mut assoc_bindings = Vec::new();
        if self.at(&Token::Less) {
            let less_span = self.here();
            let Some(close) = self.angle_close(self.pos) else {
                return self.error("unterminated trait generic arguments");
            };
            self.pos += 1;
            let mut args = Vec::new();
            self.within(close, |p| {
                while !p.eof() {
                    // `Item = X` binds an associated type rather than passing a
                    // trait argument.
                    let binding = match (p.peek(), p.nth(1)) {
                        (Some(Token::Identifier(name)), Some(Token::Assign)) => {
                            let name = ident(name.clone(), p.here());
                            p.pos += 2;
                            Some(name)
                        }
                        _ => None,
                    };
                    let arg = p.require_ty("invalid trait generic argument")?;
                    match binding {
                        Some(name) => assoc_bindings.push((name, arg)),
                        None => args.push(arg),
                    }
                    if !p.eat(&Token::Comma) && !p.eof() {
                        return p.error("expected ',' between trait generic arguments");
                    }
                }
                Ok(())
            })?;
            self.pos += 1;
            if args.is_empty() && assoc_bindings.is_empty() {
                return self.error_at(less_span.extend_to(&self.prev()), msg::EMPTY_TRAIT_GENERIC_ARGS);
            }
            if !args.is_empty() {
                generics = Some(args);
            }
        }
        Ok(ast::TraitRef {
            path,
            generics,
            assoc_bindings,
            span: self.span_from(start),
        })
    }

    /// `(T)` in front of an operand: the type, when the parentheses read as a
    /// cast and not as a parenthesized expression.
    pub(super) fn cast_type(&mut self, close: usize) -> Option<Type> {
        let inside = &self.tokens[self.pos + 1..close];
        if inside
            .iter()
            .any(|token| matches!(token.kind, Token::Less | Token::LeftBracket))
        {
            return None;
        }
        // `(T)0`, `(T)x` and `(T)move x` have no reading as a parenthesized expression, so
        // generic code can write them.
        let operand = self.tokens.get(close + 1).map(|token| &token.kind);
        if let [token] = inside
            && let Token::Identifier(name) = &token.kind
            && matches!(
                operand,
                Some(
                    Token::IntLiteral(_)
                        | Token::FloatLiteral(_)
                        | Token::Identifier(_)
                        | Token::Move
                        | Token::Null,
                )
            )
        {
            return Some(named(vec![ident(name.clone(), token.span)], None, token.span));
        }
        // A bare name is ambiguous, so it needs a `*` or a keyword type.
        fn castable(ty: &Type) -> bool {
            match ty.kind.as_ref() {
                TypeKind::Primitive(_) => true,
                TypeKind::Reference(reference) => castable(&reference.inner),
                TypeKind::Pointer(pointer) => {
                    matches!(pointer.inner.kind.as_ref(), TypeKind::Named(named) if named.path.len() == 1)
                        || castable(&pointer.inner)
                }
                TypeKind::Function(function) => castable(&function.return_type),
                TypeKind::Named(named) => {
                    matches!(named.path[..], [ref name] if name.name == "Vec" || name.name == "Optional")
                }
                _ => false,
            }
        }
        let open = self.pos;
        self.pos += 1;
        let ty = self.within(close, |p| p.ty(Grammar::Cast).filter(|_| p.eof()));
        self.pos = open;
        ty.filter(castable)
    }

    /// The expression form of a type: `Vec<i32>.new()`, `i32.max()`.
    pub(super) fn type_expression(&mut self) -> Option<ast::Expression> {
        let start = self.pos;
        if ast::PrimitiveType::from_token(self.peek()?).is_some() && self.nth(1) == Some(&Token::Dot) {
            let ty = self.ty(Grammar::Expression)?;
            return Some(expr(ast::ExpressionKind::TypeName(ty.clone()), ty.span));
        }
        self.speculate(|p| {
            let is_ptr = matches!(p.peek(), Some(Token::Identifier(name)) if name == "Ptr")
                && p.nth(1) == Some(&Token::Less);
            let ty = p.ty(Grammar::ExpressionHead)?;
            if is_ptr && matches!(*ty.kind, TypeKind::Pointer(_)) {
                return Some(expr(ast::ExpressionKind::TypeName(ty.clone()), ty.span));
            }
            let TypeKind::Named(named) = ty.kind.as_ref() else {
                return None;
            };
            let plain = named.generics.is_none() && named.path.len() == 1;
            let has_value = named
                .generics
                .iter()
                .flatten()
                .any(|arg| matches!(*arg.kind, TypeKind::Value(_)));
            if plain || (has_value && !p.value_args_read_as_generic(start)) {
                return None;
            }
            Some(expr(ast::ExpressionKind::TypeName(ty.clone()), ty.span))
        })
    }

    /// In an expression, `a < b && c > (d)` must stay a comparison. A list with
    /// a value argument reads as generic arguments only when it has no
    /// ungrouped `&&` or `||` and the next token can follow a generic name.
    /// Parenthesize such a value: `flag<(a && b)>()`.
    fn value_args_read_as_generic(&self, start: usize) -> bool {
        let mut group = 0usize;
        for token in &self.tokens[start..self.pos] {
            match token.kind {
                Token::LeftParen | Token::LeftBracket | Token::LeftBrace => group += 1,
                Token::RightParen | Token::RightBracket | Token::RightBrace => group = group.saturating_sub(1),
                Token::And | Token::Or if group == 0 => return false,
                _ => {}
            }
        }
        matches!(
            self.peek(),
            None | Some(
                Token::LeftParen
                    | Token::RightParen
                    | Token::RightBracket
                    | Token::RightBrace
                    | Token::Dot
                    | Token::DoubleColon
                    | Token::Comma
                    | Token::Semicolon
            )
        )
    }
}
