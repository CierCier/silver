//! Recursive-descent expression parser (the "bootstrap parser" half of
//! the hybrid parser). Top-level item prediction is table-driven in
//! `prt_parser`; this module parses expression token ranges into AST
//! nodes with a simple cursor.

use std::cell::RefCell;
use std::collections::HashMap;

use crate::lexer::{LexToken, Span, Token};
use crate::diagnostics::messages as msg;
use crate::parser::{ParseError, ast};

/// A callback the expression parser invokes when it needs to parse a block
/// of statements (currently only inside match-arm `{ ... }` bodies).  The
/// PRT parser supplies its own `parse_block_reduction`; when `None` (legacy
/// callers / unit tests) the block is emitted with an empty statement list
/// (preserving the old behaviour). The `bool` is true for a match-arm block,
/// whose last expression may omit the `;` and yield the arm's value.
type BlockParser<'a> =
    Option<Box<dyn 'a + FnMut(&[LexToken], usize, usize, bool) -> Result<ast::Block, ParseError>>>;

struct ExprCursor<'a> {
    tokens: &'a [LexToken],
    pos: usize,
    end: usize,
    expression_depth: usize,
    block_parser: BlockParser<'a>,
    /// `[...]` sub-patterns the current match pattern replaced by hidden
    /// bindings; the arm (or `if let`) destructures them at the top of its body.
    tuple_binds: Vec<TupleBind>,
}

/// A `[...]` or `move [...]` sub-pattern of a match arm. The arm pattern binds
/// `name` in its place, and the arm body starts with `let <pattern> = [move] name;`.
pub(crate) struct TupleBind {
    name: String,
    is_move: bool,
    pattern: ast::Pattern,
}

static MATCH_TUPLE_COUNTER: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

impl<'a> ExprCursor<'a> {
    fn current(&self) -> Option<&'a LexToken> {
        if self.pos < self.end {
            self.tokens.get(self.pos)
        } else {
            None
        }
    }

    fn bump(&mut self) {
        self.pos += 1;
    }

    fn is_at(&self, kind: &Token) -> bool {
        self.current().is_some_and(|token| token.kind == *kind)
    }
}

fn parse_type_in_parens(tokens: &[LexToken], start: usize, end: usize) -> Option<ast::Type> {
    if start >= end {
        return None;
    }

    let mut cursor = start;
    let mut is_const = false;
    let mut type_volatile = false;
    loop {
        match tokens.get(cursor).map(|t| &t.kind) {
            Some(Token::Const) => {
                is_const = true;
                cursor += 1;
            }
            Some(Token::Volatile) => {
                type_volatile = true;
                cursor += 1;
            }
            _ => break,
        }
        if cursor >= end {
            return None;
        }
    }

    // Reference types: `&T` / `&mut T` / `&'a T` / `&'a mut T` inside casts.
    if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::BitwiseAnd)) {
        cursor += 1;
        let lifetime = if let Some(Token::Lifetime(lt_name)) = tokens.get(cursor).map(|t| &t.kind) {
            let lt_span = tokens[cursor].span;
            cursor += 1;
            Some(ast::Lifetime {
                name: lt_name.clone(),
                span: lt_span,
            })
        } else {
            None
        };
        let is_mutable = if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Mut)) {
            cursor += 1;
            true
        } else {
            false
        };
        let inner = parse_type_in_parens(tokens, cursor, end)?;
        let span = tokens[start].span.extend_to(&tokens[end - 1].span);
        return Some(ast::Type {
            kind: Box::new(ast::TypeKind::Reference(ast::ReferenceType {
                is_mutable,
                lifetime,
                inner: Box::new(inner),
            })),
            span,
        });
    }

    let base = match tokens.get(cursor)?.kind {
        Token::I8 => ast::TypeKind::Primitive(ast::PrimitiveType::I8),
        Token::I16 => ast::TypeKind::Primitive(ast::PrimitiveType::I16),
        Token::I32 => ast::TypeKind::Primitive(ast::PrimitiveType::I32),
        Token::I64 => ast::TypeKind::Primitive(ast::PrimitiveType::I64),
        Token::I128 => ast::TypeKind::Primitive(ast::PrimitiveType::I128),
        Token::U8 => ast::TypeKind::Primitive(ast::PrimitiveType::U8),
        Token::U16 => ast::TypeKind::Primitive(ast::PrimitiveType::U16),
        Token::U32 => ast::TypeKind::Primitive(ast::PrimitiveType::U32),
        Token::U64 => ast::TypeKind::Primitive(ast::PrimitiveType::U64),
        Token::U128 => ast::TypeKind::Primitive(ast::PrimitiveType::U128),
        Token::F32 => ast::TypeKind::Primitive(ast::PrimitiveType::F32),
        Token::F64 => ast::TypeKind::Primitive(ast::PrimitiveType::F64),
        Token::F80 => ast::TypeKind::Primitive(ast::PrimitiveType::F80),
        Token::C32 => ast::TypeKind::Primitive(ast::PrimitiveType::C32),
        Token::C64 => ast::TypeKind::Primitive(ast::PrimitiveType::C64),
        Token::C80 => ast::TypeKind::Primitive(ast::PrimitiveType::C80),
        Token::Bool => ast::TypeKind::Primitive(ast::PrimitiveType::Bool),
        Token::Str => ast::TypeKind::Primitive(ast::PrimitiveType::Str),
        Token::Char => ast::TypeKind::Primitive(ast::PrimitiveType::Char),
        Token::Void => ast::TypeKind::Primitive(ast::PrimitiveType::Void),
        Token::Identifier(ref name) => ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier {
                name: name.clone(),
                span: tokens[cursor].span,
            }],
            generics: None,
        }),
        Token::Vec => ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier {
                name: "Vec".to_string(),
                span: tokens[cursor].span,
            }],
            generics: None,
        }),
        Token::Optional => ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier {
                name: "Optional".to_string(),
                span: tokens[cursor].span,
            }],
            generics: None,
        }),
        _ => return None,
    };
    let from_identifier = matches!(tokens[cursor].kind, Token::Identifier(_));
    let mut ty = ast::Type {
        kind: Box::new(base),
        span: tokens[cursor].span,
    };
    cursor += 1;

    // Function-pointer cast target: `void(i64)*`, `(i32(i64, bool))*`, etc.
    // After the base (return) type, a `(` group of type-like tokens forms a
    // function type; the `*` loop below then wraps it in a pointer type.
    if cursor < end
        && matches!(tokens[cursor].kind, Token::LeftParen)
        && let Some(close) = find_matching_paren(tokens, cursor, end)
        && close > cursor + 1
        && tokens[(cursor + 1)..close]
            .iter()
            .all(|t| is_type_like(&t.kind))
    {
        let mut parsed_types = Vec::new();
        let mut arg_cursor = cursor + 1;
        let mut ok = true;
        while arg_cursor < close {
            if let Some((arg, next_arg)) = parse_paren_fn_arg(tokens, arg_cursor, close) {
                parsed_types.push(arg);
                arg_cursor = next_arg;
                if arg_cursor < close && matches!(tokens[arg_cursor].kind, Token::Comma) {
                    arg_cursor += 1;
                } else if arg_cursor < close {
                    ok = false;
                    break;
                }
            } else {
                ok = false;
                break;
            }
        }
        if ok {
            let start_span = ty.span.start;
            ty = ast::Type {
                kind: Box::new(ast::TypeKind::Function(ast::FunctionType {
                    parameters: parsed_types,
                    return_type: Box::new(ty),
                })),
                span: Span::new(start_span, tokens[close].span.end),
            };
            cursor = close + 1;
        }
    }

    let mut current_is_const = is_const;
    let mut has_pointer = false;
    while cursor < end {
        if !matches!(tokens[cursor].kind, Token::Star) {
            return None;
        }
        has_pointer = true;
        ty = ast::Type {
            kind: Box::new(ast::TypeKind::Pointer(ast::PointerType {
                is_mutable: !current_is_const,
                is_volatile: type_volatile,
                inner: Box::new(ty),
            })),
            span: tokens[start].span.extend_to(&tokens[cursor].span),
        };
        current_is_const = false;
        cursor += 1;
    }

    // A bare identifier in parens is ambiguous between a cast type and
    // a parenthesized expression (e.g. `(a)` could be cast-to-type-a
    // or parenthesized-var-a). Only treat it as a cast type when it's
    // followed by `*` (pointer type, unambiguous) or when it's a
    // primitive/vector/optional keyword (unambiguous tokens).
    if !has_pointer && from_identifier {
        return None;
    }

    Some(ty)
}

/// `(T)` holding one identifier is a cast target when a literal or identifier
/// operand follows the `)`: `(T)0` and `(T)x` have no reading as a
/// parenthesized expression, so generic code can write `(T)0`.
fn bare_named_cast_target(tokens: &[LexToken], start: usize, end: usize) -> Option<ast::Type> {
    let Token::Identifier(name) = &tokens.get(start)?.kind else {
        return None;
    };
    if end != start + 1
        || !matches!(
            tokens.get(end + 1).map(|t| &t.kind),
            Some(Token::IntLiteral(_) | Token::FloatLiteral(_) | Token::Identifier(_))
        )
    {
        return None;
    }
    Some(ast::Type {
        kind: Box::new(ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier {
                name: name.clone(),
                span: tokens[start].span,
            }],
            generics: None,
        })),
        span: tokens[start].span,
    })
}

/// Parse a single function-parameter type up to a top-level comma inside a
/// function-type cast target like `void(i64, bool)*`. `start`/`end` bound the
/// whole parenthesized parameter list; the returned `usize` is the index just
/// past the parsed parameter type (before any trailing comma).
fn parse_paren_fn_arg(tokens: &[LexToken], start: usize, end: usize) -> Option<(ast::Type, usize)> {
    let mut depth = 0usize;
    let mut i = start;
    while i < end {
        match tokens[i].kind {
            Token::Less | Token::LeftParen | Token::LeftBracket => depth += 1,
            Token::Greater | Token::RightParen | Token::RightBracket => {
                depth = depth.saturating_sub(1)
            }
            Token::Comma if depth == 0 => break,
            _ => {}
        }
        i += 1;
    }
    if i == start {
        return None;
    }
    let ty = parse_type_in_parens(tokens, start, i)?;
    Some((ty, i))
}

/// True when a token can appear inside a function-type cast target
/// (mirrors `PrdParser::is_type_like`).
fn is_type_like(token: &Token) -> bool {
    matches!(
        token,
        Token::I8
            | Token::I16
            | Token::I32
            | Token::I64
            | Token::I128
            | Token::U8
            | Token::U16
            | Token::U32
            | Token::U64
            | Token::U128
            | Token::F32
            | Token::F64
            | Token::F80
            | Token::C32
            | Token::C64
            | Token::C80
            | Token::Bool
            | Token::Str
            | Token::Char
            | Token::Void
            | Token::Vec
            | Token::Optional
            | Token::Identifier(_)
            | Token::Comma
            | Token::Star
            | Token::DoubleColon
            | Token::Less
            | Token::Greater
            | Token::LeftParen
            | Token::RightParen
            | Token::LeftBracket
            | Token::RightBracket
            | Token::IntLiteral(_)
            | Token::Const
            | Token::Mut
            | Token::Lifetime(_)
            | Token::BitwiseAnd
    )
}

/// Index of the matching closing paren for an opening paren at `start`.
fn find_matching_paren(tokens: &[LexToken], start: usize, end: usize) -> Option<usize> {
    if start >= end || !matches!(tokens[start].kind, Token::LeftParen) {
        return None;
    }
    let mut depth = 0usize;
    let mut i = start;
    while i < end {
        match tokens[i].kind {
            Token::LeftParen => depth += 1,
            Token::RightParen => {
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    return Some(i);
                }
            }
            _ => {}
        }
        i += 1;
    }
    None
}

fn parse_simple_type_prefix(
    tokens: &[LexToken],
    start: usize,
    end: usize,
) -> Option<(ast::Type, usize)> {
    parse_simple_type(tokens, start, end, true)
}

/// `array_suffix` is false where the type starts an expression, so that
/// `path::name[i]` stays an index rather than an array type.
fn parse_simple_type(
    tokens: &[LexToken],
    start: usize,
    end: usize,
    array_suffix: bool,
) -> Option<(ast::Type, usize)> {
    if start >= end {
        return None;
    }

    let mut cursor = start;
    let mut is_const = false;
    let mut type_volatile = false;
    loop {
        match tokens.get(cursor).map(|t| &t.kind) {
            Some(Token::Const) => {
                is_const = true;
                cursor += 1;
            }
            Some(Token::Volatile) => {
                type_volatile = true;
                cursor += 1;
            }
            _ => break,
        }
        if cursor >= end {
            return None;
        }
    }

    // Reference types: `&T` / `&mut T` (elided lifetime); nested recurse.
    if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::BitwiseAnd)) {
        cursor += 1;
        let is_mutable = if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Mut)) {
            cursor += 1;
            true
        } else {
            false
        };
        let (inner, next) = parse_simple_type_prefix(tokens, cursor, end)?;
        let ty = ast::Type {
            kind: Box::new(ast::TypeKind::Reference(ast::ReferenceType {
                is_mutable,
                lifetime: None,
                inner: Box::new(inner),
            })),
            span: tokens[start].span.extend_to(&tokens[next - 1].span),
        };
        return Some((ty, next));
    }

    let mut ty = {
        let mut path = Vec::new();
        let base_start = cursor;
        let first_name = match &tokens[cursor].kind {
            Token::Identifier(name) => Some(name.clone()),
            Token::Vec => Some("Vec".to_string()),
            Token::Optional => Some("Optional".to_string()),
            _ => None,
        };
        if let Some(name) = first_name {
            path.push(ast::Identifier {
                name,
                span: tokens[cursor].span,
            });
            cursor += 1;
            while cursor + 1 < end && matches!(tokens[cursor].kind, Token::DoubleColon) {
                cursor += 1;
                let seg = match &tokens[cursor].kind {
                    Token::Identifier(seg) => seg.clone(),
                    Token::Vec => "Vec".to_string(),
                    Token::Optional => "Optional".to_string(),
                    _ => return None,
                };
                path.push(ast::Identifier {
                    name: seg,
                    span: tokens[cursor].span,
                });
                cursor += 1;
            }
        }

        if !path.is_empty() {
            let mut generics = None;
            if cursor < end && matches!(tokens[cursor].kind, Token::Less) {
                let (args, next) = expression_generic_args(tokens, cursor, end).ok()?;
                generics = Some(args);
                cursor = next;
            }

            ast::Type {
                kind: Box::new(ast::TypeKind::Named(ast::NamedType { path, generics })),
                span: tokens[base_start].span.extend_to(&tokens[cursor - 1].span),
            }
        } else if matches!(tokens[cursor].kind, Token::LeftBracket) {
            let bracket_start = cursor;
            cursor += 1;
            let mut elements = Vec::new();
            while cursor < end && !matches!(tokens[cursor].kind, Token::RightBracket) {
                let (elem, next) = parse_simple_type_prefix(tokens, cursor, end)?;
                elements.push(elem);
                cursor = next;
                if cursor < end && matches!(tokens[cursor].kind, Token::Comma) {
                    cursor += 1;
                } else {
                    break;
                }
            }
            if cursor >= end || !matches!(tokens[cursor].kind, Token::RightBracket) {
                return None;
            }
            cursor += 1;
            ast::Type {
                kind: Box::new(ast::TypeKind::Tuple(elements)),
                span: tokens[bracket_start]
                    .span
                    .extend_to(&tokens[cursor - 1].span),
            }
        } else {
            let base = match tokens.get(cursor)?.kind {
                Token::I8 => ast::TypeKind::Primitive(ast::PrimitiveType::I8),
                Token::I16 => ast::TypeKind::Primitive(ast::PrimitiveType::I16),
                Token::I32 => ast::TypeKind::Primitive(ast::PrimitiveType::I32),
                Token::I64 => ast::TypeKind::Primitive(ast::PrimitiveType::I64),
                Token::I128 => ast::TypeKind::Primitive(ast::PrimitiveType::I128),
                Token::U8 => ast::TypeKind::Primitive(ast::PrimitiveType::U8),
                Token::U16 => ast::TypeKind::Primitive(ast::PrimitiveType::U16),
                Token::U32 => ast::TypeKind::Primitive(ast::PrimitiveType::U32),
                Token::U64 => ast::TypeKind::Primitive(ast::PrimitiveType::U64),
                Token::U128 => ast::TypeKind::Primitive(ast::PrimitiveType::U128),
                Token::F32 => ast::TypeKind::Primitive(ast::PrimitiveType::F32),
                Token::F64 => ast::TypeKind::Primitive(ast::PrimitiveType::F64),
                Token::F80 => ast::TypeKind::Primitive(ast::PrimitiveType::F80),
                Token::C32 => ast::TypeKind::Primitive(ast::PrimitiveType::C32),
                Token::C64 => ast::TypeKind::Primitive(ast::PrimitiveType::C64),
                Token::C80 => ast::TypeKind::Primitive(ast::PrimitiveType::C80),
                Token::Bool => ast::TypeKind::Primitive(ast::PrimitiveType::Bool),
                Token::Str => ast::TypeKind::Primitive(ast::PrimitiveType::Str),
                Token::Char => ast::TypeKind::Primitive(ast::PrimitiveType::Char),
                Token::Void => ast::TypeKind::Primitive(ast::PrimitiveType::Void),
                _ => return None,
            };
            cursor += 1;
            ast::Type {
                kind: Box::new(base),
                span: tokens[cursor - 1].span,
            }
        }
    };

    // `void(i32, T)`. After a named type, parentheses read as a call instead.
    if cursor < end
        && matches!(tokens[cursor].kind, Token::LeftParen)
        && matches!(ty.kind.as_ref(), ast::TypeKind::Primitive(_))
    {
        let close = find_matching_paren(tokens, cursor, end)?;
        let mut parameters = Vec::new();
        cursor += 1;
        while cursor < close {
            let (parameter, next) = parse_simple_type_prefix(tokens, cursor, close)?;
            parameters.push(parameter);
            cursor = next;
            if cursor < close {
                if !matches!(tokens[cursor].kind, Token::Comma) {
                    return None;
                }
                cursor += 1;
            }
        }
        cursor = close + 1;
        let span = tokens[start].span.extend_to(&tokens[close].span);
        let function = ast::FunctionType { parameters, return_type: Box::new(ty) };
        ty = ast::Type { kind: Box::new(ast::TypeKind::Function(function)), span };
    }

    // `*` and `[N]` suffixes apply in source order: `T[3]*` points to an
    // array, `T*[3]` is an array of pointers.
    while cursor < end {
        match tokens[cursor].kind {
            Token::Star => {
                ty = ast::Type {
                    kind: Box::new(ast::TypeKind::Pointer(ast::PointerType {
                        is_mutable: !is_const,
                        is_volatile: type_volatile,
                        inner: Box::new(ty),
                    })),
                    span: tokens[start].span.extend_to(&tokens[cursor].span),
                };
                cursor += 1;
            }
            Token::LeftBracket if array_suffix => {
                let (bounds, next) = parse_array_bounds(tokens, cursor, end).ok()?;
                ty = wrap_array_dims(ty, bounds);
                cursor = next;
            }
            _ => break,
        }
    }

    Some((ty, cursor))
}

fn parse_named_type_expr_prefix(
    tokens: &[LexToken],
    start: usize,
    end: usize,
) -> Option<(ast::Type, usize)> {
    let (ty, next) = parse_simple_type(tokens, start, end, false)?;
    let ast::TypeKind::Named(named) = ty.kind.as_ref() else {
        return None;
    };
    if named.generics.is_none() && named.path.len() == 1 {
        return None;
    }
    if let Some(args) = &named.generics
        && args
            .iter()
            .any(|arg| matches!(arg.kind.as_ref(), ast::TypeKind::Value(_)))
        && !value_args_read_as_generic(&tokens[start..next], tokens.get(next).filter(|_| next < end))
    {
        return None;
    }
    Some((ty, next))
}

/// In an expression, `a < b && c > (d)` must stay a comparison. A list with a
/// value argument reads as generic arguments only when it has no ungrouped
/// `&&` or `||` and the next token can follow a generic name.
/// Parenthesize such a value: `flag<(a && b)>()`.
fn value_args_read_as_generic(list: &[LexToken], next: Option<&LexToken>) -> bool {
    let mut group = 0usize;
    let logical = list.iter().any(|token| {
        match token.kind {
            Token::LeftParen | Token::LeftBracket | Token::LeftBrace => group += 1,
            Token::RightParen | Token::RightBracket | Token::RightBrace => {
                group = group.saturating_sub(1)
            }
            Token::And | Token::Or => return group == 0,
            _ => {}
        }
        false
    });
    let follows = match next {
        None => true,
        Some(token) => matches!(
            token.kind,
            Token::LeftParen
                | Token::RightParen
                | Token::RightBracket
                | Token::RightBrace
                | Token::Dot
                | Token::DoubleColon
                | Token::Comma
                | Token::Semicolon
        ),
    };
    !logical && follows
}

type GenericArgs = Result<(Vec<ast::Type>, usize), GenericArgsError>;

thread_local! {
    /// Lists already parsed by the expression grammar, keyed by token buffer
    /// and range. Present only while an outermost list is being parsed.
    static EXPRESSION_GENERIC_ARGS: RefCell<Option<HashMap<(usize, usize, usize, usize), GenericArgs>>> =
        const { RefCell::new(None) };
}

/// `parse_generic_args` with the expression type grammar, parsing each list
/// once. A slot is tried as a type and then as a value, and both readings
/// parse the lists nested in it, so without this the work doubles with each
/// level of `f<f<1>() * n>()`.
fn expression_generic_args(tokens: &[LexToken], open: usize, end: usize) -> GenericArgs {
    let key = (tokens.as_ptr() as usize, tokens.len(), open, end);
    let (outermost, cached) = EXPRESSION_GENERIC_ARGS.with_borrow_mut(|memo| match memo {
        Some(memo) => (false, memo.get(&key).cloned()),
        None => {
            *memo = Some(HashMap::new());
            (true, None)
        }
    });
    if let Some(cached) = cached {
        return cached;
    }
    // Reset even on unwind: a later parse may reuse the buffer's address.
    struct Reset(bool);
    impl Drop for Reset {
        fn drop(&mut self) {
            if self.0 {
                EXPRESSION_GENERIC_ARGS.set(None);
            }
        }
    }
    let _reset = Reset(outermost);
    let parsed = parse_generic_args(tokens, open, end, &parse_simple_type_prefix);
    EXPRESSION_GENERIC_ARGS.with_borrow_mut(|memo| {
        if let Some(memo) = memo {
            memo.insert(key, parsed.clone());
        }
    });
    parsed
}

/// Why a `<...>` list did not parse as generic arguments.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum GenericArgsError {
    /// Not an argument list; the caller may try another reading (`a < b`).
    NotArguments,
    /// A slot is empty, as in `Matrix<f64, , 1024>` or `Matrix<f64,>`.
    EmptySlot(Span),
}

/// The type grammar of the caller: the item parser and the expression parser
/// each have one, and both share the argument grammar below.
pub(crate) type TypeParser<'p> =
    &'p dyn Fn(&[LexToken], usize, usize) -> Option<(ast::Type, usize)>;

/// Index of the `,` or closing `>` that ends the generic argument slot at
/// `start`. `<` and `>` nest only outside `()`, `[]` and `{}`, so a closing
/// `>` takes priority over a comparison or shift unless it is grouped, as in
/// `extent<(N >> 1)>`.
fn generic_slot_end(tokens: &[LexToken], start: usize, end: usize) -> Option<usize> {
    let mut group = 0usize;
    let mut angle = 0usize;
    for (idx, token) in tokens.iter().enumerate().take(end).skip(start) {
        match token.kind {
            Token::LeftParen | Token::LeftBracket | Token::LeftBrace => group += 1,
            Token::RightParen | Token::RightBracket | Token::RightBrace => {
                group = group.checked_sub(1)?;
            }
            Token::Semicolon if group == 0 => return None,
            Token::Less if group == 0 => angle += 1,
            Token::Greater if group == 0 => {
                if angle == 0 {
                    return Some(idx);
                }
                angle -= 1;
            }
            Token::Comma if group == 0 && angle == 0 => return Some(idx),
            _ => {}
        }
    }
    None
}

/// Parse the generic argument list whose `<` is at `open`; returns the
/// arguments and the index after `>`. A slot that parses completely as a type
/// is a type, so a bare name, `_` and a tuple of names stay types until name
/// resolution. Any other slot is a value expression (`TypeKind::Value`).
pub(crate) fn parse_generic_args(
    tokens: &[LexToken],
    open: usize,
    end: usize,
    parse_type: TypeParser<'_>,
) -> Result<(Vec<ast::Type>, usize), GenericArgsError> {
    if !matches!(tokens.get(open).map(|t| &t.kind), Some(Token::Less)) {
        return Err(GenericArgsError::NotArguments);
    }
    let mut args = Vec::new();
    let mut slot = open + 1;
    loop {
        let slot_end = generic_slot_end(tokens, slot, end).ok_or(GenericArgsError::NotArguments)?;
        let closes = matches!(tokens[slot_end].kind, Token::Greater);
        if slot_end == slot {
            // `Foo<>` is an empty list; any other empty slot is an error.
            if closes && args.is_empty() {
                return Ok((args, slot_end + 1));
            }
            return Err(GenericArgsError::EmptySlot(tokens[slot_end].span));
        }
        let arg = parse_generic_arg(tokens, slot, slot_end, parse_type)
            .ok_or(GenericArgsError::NotArguments)?;
        args.push(arg);
        if closes {
            return Ok((args, slot_end + 1));
        }
        slot = slot_end + 1;
    }
}

fn parse_generic_arg(
    tokens: &[LexToken],
    start: usize,
    end: usize,
    parse_type: TypeParser<'_>,
) -> Option<ast::Type> {
    // `tile_width()` also reads as a function type returning `tile_width`.
    // It stays a type until the parameter it binds says which one it is.
    if let Some((ty, next)) = parse_type(tokens, start, end)
        && next == end
    {
        return Some(ty);
    }
    let value = parse_value_expression(tokens, start, end)?;
    Some(value_type(value))
}

fn value_type(value: ast::Expression) -> ast::Type {
    ast::Type {
        span: value.span,
        kind: Box::new(ast::TypeKind::Value(Box::new(value))),
    }
}

/// Parse `[start, end)` as a compile-time value: any expression except an
/// assignment.
fn parse_value_expression(
    tokens: &[LexToken],
    start: usize,
    end: usize,
) -> Option<ast::Expression> {
    let value = parse_expression(tokens, start, end, None).ok()?;
    if let ast::ExpressionKind::Binary { operator, .. } = value.kind.as_ref()
        && matches!(
            operator,
            ast::BinaryOperator::Assign
                | ast::BinaryOperator::AddAssign
                | ast::BinaryOperator::SubtractAssign
                | ast::BinaryOperator::MultiplyAssign
                | ast::BinaryOperator::DivideAssign
                | ast::BinaryOperator::ModuloAssign
                | ast::BinaryOperator::BitwiseAndAssign
                | ast::BinaryOperator::BitwiseOrAssign
                | ast::BinaryOperator::BitwiseXorAssign
                | ast::BinaryOperator::LeftShiftAssign
                | ast::BinaryOperator::RightShiftAssign
        )
    {
        return None;
    }
    Some(value)
}

/// Parse consecutive `[bound]` suffixes at `start`, in source order. Returns
/// each bound with the span of its brackets, and the index after the last
/// `]`. `Err` holds the span of a missing or invalid bound.
pub(crate) fn parse_array_bounds(
    tokens: &[LexToken],
    start: usize,
    end: usize,
) -> Result<(Vec<(ast::Expression, Span)>, usize), Span> {
    let mut bounds = Vec::new();
    let mut cursor = start;
    while cursor < end && matches!(tokens[cursor].kind, Token::LeftBracket) {
        let mut depth = 0usize;
        let mut close = None;
        for (idx, token) in tokens.iter().enumerate().take(end).skip(cursor) {
            match token.kind {
                Token::LeftBracket => depth += 1,
                Token::RightBracket => {
                    depth -= 1;
                    if depth == 0 {
                        close = Some(idx);
                        break;
                    }
                }
                _ => {}
            }
        }
        let Some(close) = close else {
            return Err(tokens[cursor].span);
        };
        if close == cursor + 1 {
            return Err(tokens[close].span);
        }
        let bound =
            parse_value_expression(tokens, cursor + 1, close).ok_or(tokens[cursor + 1].span)?;
        bounds.push((bound, tokens[cursor].span.extend_to(&tokens[close].span)));
        cursor = close + 1;
    }
    Ok((bounds, cursor))
}

/// Wrap `element` in the array dimensions `bounds`, first dimension outermost
/// (`i32[2][3]` is `Array<Array<i32, 3>, 2>`). An integer literal bound keeps
/// the concrete `TypeKind::Array`. Any other bound becomes the built-in
/// `Array<T, Value(bound)>` until it can be evaluated.
pub(crate) fn wrap_array_dims(
    element: ast::Type,
    bounds: Vec<(ast::Expression, Span)>,
) -> ast::Type {
    // Every dimension spans the whole spelling, as the declarator form did.
    let span = match bounds.last() {
        Some((_, brackets)) => element.span.extend_to(brackets),
        None => element.span,
    };
    let mut ty = element;
    for (bound, brackets) in bounds.into_iter().rev() {
        let literal = match bound.kind.as_ref() {
            ast::ExpressionKind::Literal(ast::Literal::Integer(value)) => {
                i64::try_from(*value).ok()
            }
            _ => None,
        };
        let kind = match literal {
            Some(size) => ast::TypeKind::Array(Box::new(ast::ArrayType {
                element_type: Box::new(ty),
                size,
                span,
            })),
            None => ast::TypeKind::Named(ast::NamedType {
                path: vec![ast::Identifier {
                    name: "Array".to_string(),
                    span: brackets,
                }],
                generics: Some(vec![ty, value_type(bound)]),
            }),
        };
        ty = ast::Type {
            kind: Box::new(kind),
            span,
        };
    }
    ty
}

fn find_matching_brace(tokens: &[LexToken], start: usize, end: usize) -> Option<usize> {
    if start >= end {
        return None;
    }
    if !matches!(tokens[start].kind, Token::LeftBrace) {
        return None;
    }
    let mut depth = 0usize;
    for (idx, token) in tokens.iter().enumerate().take(end).skip(start) {
        match token.kind {
            Token::LeftBrace => depth += 1,
            Token::RightBrace => {
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    return Some(idx);
                }
            }
            _ => {}
        }
    }
    None
}

fn is_designated_index_init(tokens: &[LexToken], start: usize, end: usize) -> bool {
    if start >= end || !matches!(tokens[start].kind, Token::LeftBracket) {
        return false;
    }
    let mut depth = 0usize;
    for (idx, token) in tokens.iter().enumerate().take(end).skip(start) {
        match token.kind {
            Token::LeftBracket => depth += 1,
            Token::RightBracket => {
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    return idx + 1 < end && matches!(tokens[idx + 1].kind, Token::Assign);
                }
            }
            _ => {}
        }
    }
    false
}

fn parse_match_pattern(cursor: &mut ExprCursor<'_>) -> Result<ast::Pattern, ParseError> {
    let token = cursor.current().ok_or_else(|| ParseError::InvalidSyntax {
        message: "expected match pattern".to_string(),
        span: Span::default(),
    })?;
    match &token.kind {
        Token::IntLiteral(value) => {
            let span = token.span;
            cursor.bump();
            if matches!(
                cursor.current().map(|t| &t.kind),
                Some(Token::DotDot | Token::DotDotDot)
            ) {
                let op = cursor.current().map(|t| t.kind.clone()).unwrap();
                let inclusive = matches!(op, Token::DotDot);
                cursor.bump();
                let end_token = cursor.current().ok_or_else(|| ParseError::InvalidSyntax {
                    message: "expected range end in match pattern".to_string(),
                    span,
                })?;
                let end_value = match &end_token.kind {
                    Token::IntLiteral(v) => *v,
                    _ => {
                        return Err(ParseError::InvalidSyntax {
                            message: "range patterns require integer literals".to_string(),
                            span: end_token.span,
                        });
                    }
                };
                let end_span = end_token.span;
                cursor.bump();
                Ok(ast::Pattern {
                    kind: ast::PatternKind::Range {
                        start: ast::Expression {
                            kind: Box::new(ast::ExpressionKind::Literal(ast::Literal::Integer(
                                *value,
                            ))),
                            span,
                            ty: Default::default(),
                        },
                        end: ast::Expression {
                            kind: Box::new(ast::ExpressionKind::Literal(ast::Literal::Integer(
                                end_value,
                            ))),
                            span: end_span,
                            ty: Default::default(),
                        },
                        inclusive,
                    },
                    span: span.extend_to(&end_span),
                })
            } else {
                Ok(ast::Pattern {
                    kind: ast::PatternKind::Literal(ast::Literal::Integer(*value)),
                    span,
                })
            }
        }
        Token::FloatLiteral(value) => {
            let span = token.span;
            cursor.bump();
            Ok(ast::Pattern {
                kind: ast::PatternKind::Literal(ast::Literal::Float(*value)),
                span,
            })
        }
        Token::ComplexLiteral(r, i) => {
            let span = token.span;
            cursor.bump();
            Ok(ast::Pattern {
                kind: ast::PatternKind::Literal(ast::Literal::Complex(*r, *i)),
                span,
            })
        }
        Token::StringLiteral(value) => {
            let span = token.span;
            cursor.bump();
            Ok(ast::Pattern {
                kind: ast::PatternKind::Literal(ast::Literal::String(value.clone())),
                span,
            })
        }
        Token::CharLiteral(value) => {
            let span = token.span;
            cursor.bump();
            Ok(ast::Pattern {
                kind: ast::PatternKind::Literal(ast::Literal::Char(*value)),
                span,
            })
        }
        Token::True => {
            let span = token.span;
            cursor.bump();
            Ok(ast::Pattern {
                kind: ast::PatternKind::Literal(ast::Literal::Bool(true)),
                span,
            })
        }
        Token::False => {
            let span = token.span;
            cursor.bump();
            Ok(ast::Pattern {
                kind: ast::PatternKind::Literal(ast::Literal::Bool(false)),
                span,
            })
        }
        Token::LeftBracket => parse_tuple_bind(cursor, false),
        Token::Move
            if matches!(
                cursor.tokens.get(cursor.pos + 1).map(|t| &t.kind),
                Some(Token::LeftBracket)
            ) =>
        {
            cursor.bump();
            parse_tuple_bind(cursor, true)
        }
        Token::Move => {
            // `move x` binding (ownership-extracting pattern).
            let span = token.span;
            cursor.bump();
            let Some(binding_token) = cursor.current() else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected identifier after 'move' in pattern".to_string(),
                    span,
                });
            };
            let Token::Identifier(binding_name) = &binding_token.kind else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected identifier after 'move' in pattern".to_string(),
                    span: binding_token.span,
                });
            };
            cursor.bump();
            Ok(ast::Pattern {
                kind: ast::PatternKind::Move(ast::Identifier {
                    name: binding_name.clone(),
                    span: binding_token.span,
                }),
                span: span.extend_to(&binding_token.span),
            })
        }
        Token::Identifier(name) => {
            let span = token.span;
            let name = name.clone();
            cursor.bump();
            if name == "_" {
                Ok(ast::Pattern {
                    kind: ast::PatternKind::Wildcard,
                    span,
                })
            } else if name.starts_with(|c: char| c.is_uppercase())
                && matches!(cursor.current().map(|t| &t.kind), Some(Token::Dot))
            {
                // Enum type pattern: TypeName.Variant or TypeName.Variant(data)
                // (handles bare identifiers plus the dedicated type tokens
                // `Optional` / `Vec`, which lex as keywords).
                parse_enum_type_pattern(name, span, cursor)
            } else if name.starts_with(|c: char| c.is_uppercase()) {
                // Bare variant pattern: `Variant` or `Variant(data)`. The enum
                // type is inferred from the scrutinee during type checking; an
                // empty path marks this as infer-from-scrutinee.
                let data = if matches!(cursor.current().map(|t| &t.kind), Some(Token::LeftParen)) {
                    cursor.bump();
                    let mut data_patterns = vec![parse_match_pattern(cursor)?];
                    while matches!(cursor.current().map(|t| &t.kind), Some(Token::Comma)) {
                        cursor.bump();
                        data_patterns.push(parse_match_pattern(cursor)?);
                    }
                    if !matches!(cursor.current().map(|t| &t.kind), Some(Token::RightParen)) {
                        return Err(ParseError::InvalidSyntax {
                            message: "expected ')' in enum variant pattern".to_string(),
                            span,
                        });
                    }
                    cursor.bump();
                    let data_pattern = if data_patterns.len() == 1 {
                        data_patterns.pop().unwrap()
                    } else {
                        ast::Pattern {
                            kind: ast::PatternKind::Tuple(data_patterns),
                            span: span.extend_to(&cursor.tokens[cursor.pos - 1].span),
                        }
                    };
                    Some(Box::new(data_pattern))
                } else {
                    None
                };
                Ok(ast::Pattern {
                    kind: ast::PatternKind::Enum {
                        path: vec![],
                        variant: ast::Identifier {
                            name: name.clone(),
                            span,
                        },
                        data,
                    },
                    span: span
                        .with_end(cursor.current().map(|t| t.span.start).unwrap_or(span.start)),
                })
            } else {
                Ok(ast::Pattern {
                    kind: ast::PatternKind::Identifier(ast::Identifier {
                        name: name.clone(),
                        span,
                    }),
                    span,
                })
            }
        }
        Token::Optional | Token::Vec => {
            let span = token.span;
            let name = match &token.kind {
                Token::Optional => "Optional".to_string(),
                Token::Vec => "Vec".to_string(),
                _ => unreachable!(),
            };
            cursor.bump();
            if matches!(cursor.current().map(|t| &t.kind), Some(Token::Dot)) {
                // Enum type pattern: Optional.Some(...) / Vec.Empty(...)
                parse_enum_type_pattern(name, span, cursor)
            } else {
                // A bare `Optional` / `Vec` type name used as a binding is
                // unusual; fall through to an identifier pattern.
                Ok(ast::Pattern {
                    kind: ast::PatternKind::Identifier(ast::Identifier {
                        name: name.clone(),
                        span,
                    }),
                    span,
                })
            }
        }
        _ => Err(ParseError::InvalidSyntax {
            message: "unsupported match pattern".to_string(),
            span: token.span,
        }),
    }
}

const MATCH_TUPLE_PREFIX: &str = ".agc.match_tuple.";

const TUPLE_PATTERN_GUARD_MESSAGE: &str = "a match arm with a tuple pattern cannot have a guard: the guard runs before the tuple's bindings exist; destructure with `let [a, b] = ...;` in the arm body instead";

/// Parses a tuple destructuring pattern `[a, _, [b, c]]` starting at the `[`
/// at `start`. Elements are names, `_`, or nested tuple patterns. Returns the
/// pattern and the index after its closing `]`. `on_name` sees each bound name.
pub(crate) fn parse_tuple_pattern(
    tokens: &[LexToken],
    start: usize,
    end: usize,
    on_name: &mut dyn FnMut(&str),
) -> Result<(ast::Pattern, usize), ParseError> {
    let open = &tokens[start];
    let mut cursor = start + 1;
    let mut items = Vec::new();
    while cursor < end && !matches!(tokens[cursor].kind, Token::RightBracket) {
        let token = &tokens[cursor];
        match &token.kind {
            Token::Identifier(name) if name == "_" => {
                items.push(ast::Pattern { kind: ast::PatternKind::Wildcard, span: token.span });
                cursor += 1;
            }
            Token::Identifier(name) => {
                on_name(name);
                items.push(ast::Pattern {
                    kind: ast::PatternKind::Identifier(ast::Identifier {
                        name: name.clone(),
                        span: token.span,
                    }),
                    span: token.span,
                });
                cursor += 1;
            }
            Token::LeftBracket => {
                let (nested, next) = parse_tuple_pattern(tokens, cursor, end, on_name)?;
                items.push(nested);
                cursor = next;
            }
            Token::Move => {
                return Err(ParseError::InvalidSyntax {
                    message: "`move` cannot appear inside a tuple pattern; write `move [a, b]` to move the whole tuple".to_string(),
                    span: token.span,
                });
            }
            _ => {
                return Err(ParseError::InvalidSyntax {
                    message: "expected a name, `_` or a nested `[...]` in tuple pattern".to_string(),
                    span: token.span,
                });
            }
        }
        if cursor < end && matches!(tokens[cursor].kind, Token::Comma) {
            cursor += 1;
        } else if cursor >= end || !matches!(tokens[cursor].kind, Token::RightBracket) {
            return Err(ParseError::InvalidSyntax {
                message: "expected ',' between tuple pattern elements, or ']'".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
    }
    if cursor >= end || items.is_empty() {
        return Err(ParseError::InvalidSyntax {
            message: "expected a non-empty tuple pattern closed by ']'".to_string(),
            span: open.span,
        });
    }
    Ok((
        ast::Pattern {
            kind: ast::PatternKind::Tuple(items),
            span: open.span.extend_to(&tokens[cursor].span),
        },
        cursor + 1,
    ))
}

/// `[a, b]` or `move [a, b]` (cursor on the `[`) inside a match pattern:
/// binds a hidden name here and records the destructuring for the arm body.
fn parse_tuple_bind(cursor: &mut ExprCursor<'_>, is_move: bool) -> Result<ast::Pattern, ParseError> {
    let start = cursor.pos;
    let (pattern, next) = parse_tuple_pattern(cursor.tokens, start, cursor.end, &mut |_| {})?;
    cursor.pos = next;
    let name = format!(
        "{MATCH_TUPLE_PREFIX}{}",
        MATCH_TUPLE_COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
    );
    let span = if is_move {
        cursor.tokens[start - 1].span.extend_to(&pattern.span)
    } else {
        pattern.span
    };
    let ident = ast::Identifier { name: name.clone(), span };
    cursor.tuple_binds.push(TupleBind { name, is_move, pattern });
    Ok(ast::Pattern {
        kind: if is_move {
            ast::PatternKind::Move(ident)
        } else {
            ast::PatternKind::Identifier(ident)
        },
        span,
    })
}

/// Parses `tokens[start..end]` as a whole match pattern (the `if let`
/// pattern), returning it with the tuple destructurings it deferred.
pub(crate) fn parse_pattern_range(
    tokens: &[LexToken],
    start: usize,
    end: usize,
) -> Result<(ast::Pattern, Vec<TupleBind>), ParseError> {
    let mut cursor = ExprCursor {
        tokens,
        pos: start,
        end,
        expression_depth: 0,
        block_parser: None,
        tuple_binds: Vec::new(),
    };
    let pattern = parse_match_pattern(&mut cursor)?;
    if cursor.pos != end {
        let message = if matches!(tokens[cursor.pos].kind, Token::Comma) {
            "`if let` does not support guards; use `match`, or nest an `if` in the body"
        } else {
            "unexpected tokens in `if let` pattern"
        };
        return Err(ParseError::InvalidSyntax {
            message: message.to_string(),
            span: tokens[cursor.pos].span,
        });
    }
    if let ast::PatternKind::Move(top) = &pattern.kind
        && top.name.starts_with(MATCH_TUPLE_PREFIX)
    {
        return Err(ParseError::InvalidSyntax {
            message: "`move [...]` only applies to an enum payload, as in `Some(move [a, b])`"
                .to_string(),
            span: pattern.span,
        });
    }
    Ok((pattern, std::mem::take(&mut cursor.tuple_binds)))
}

/// Starts an arm body with `let [..] = [move] <hidden name>;` for each deferred
/// tuple pattern. A block body gets the statements in place (so a diverging
/// block stays one); any other body becomes a value block ending in it.
pub(crate) fn attach_tuple_binds(binds: Vec<TupleBind>, body: ast::Expression) -> ast::Expression {
    if binds.is_empty() {
        return body;
    }
    let span = body.span;
    let mut statements: Vec<ast::Statement> = binds
        .into_iter()
        .map(|bind| {
            let pattern_span = bind.pattern.span;
            let name = ast::Expression {
                kind: Box::new(ast::ExpressionKind::Identifier(ast::Identifier {
                    name: bind.name,
                    span: pattern_span,
                })),
                span: pattern_span,
                ty: Default::default(),
            };
            let initializer = if bind.is_move {
                ast::Expression {
                    kind: Box::new(ast::ExpressionKind::Move(Box::new(name))),
                    span: pattern_span,
                    ty: Default::default(),
                }
            } else {
                name
            };
            ast::Statement {
                kind: ast::StatementKind::Let(ast::LetStatement {
                    pattern: bind.pattern,
                    type_annotation: None,
                    initializer: Some(initializer),
                    is_mutable: true,
                    is_static: false,
                    is_volatile: false,
                }),
                span: pattern_span,
            }
        })
        .collect();
    let block = match *body.kind {
        ast::ExpressionKind::Block(block) => {
            statements.extend(block.statements);
            ast::Block { statements, span: block.span }
        }
        other => {
            statements.push(ast::Statement {
                kind: ast::StatementKind::Expression(ast::Expression {
                    kind: Box::new(other),
                    span,
                    ty: body.ty,
                }),
                span,
            });
            ast::Block { statements, span }
        }
    };
    ast::Expression {
        kind: Box::new(ast::ExpressionKind::Block(block)),
        span,
        ty: Default::default(),
    }
}

/// Parse an `EnumType.Variant` / `EnumType.Variant(data)` match pattern after
/// the enum type name has already been consumed. `cursor` sits on the `.`.
fn parse_enum_type_pattern(
    type_name: String,
    type_span: Span,
    cursor: &mut ExprCursor<'_>,
) -> Result<ast::Pattern, ParseError> {
    let path = vec![ast::Identifier {
        name: type_name,
        span: type_span,
    }];
    cursor.bump(); // consume dot
    let variant_token = cursor.current().ok_or_else(|| ParseError::InvalidSyntax {
        message: "expected variant name after '.' in enum pattern".to_string(),
        span: type_span,
    })?;
    let variant_name = match &variant_token.kind {
        Token::Identifier(v) => v.clone(),
        _ => {
            return Err(ParseError::InvalidSyntax {
                message: "expected variant name in enum pattern".to_string(),
                span: variant_token.span,
            });
        }
    };
    let variant_span = variant_token.span;
    cursor.bump();
    let data = if matches!(cursor.current().map(|t| &t.kind), Some(Token::LeftParen)) {
        cursor.bump();
        let mut data_patterns = vec![parse_match_pattern(cursor)?];
        // Multiple payload bindings: Variant(a, b, c)
        while matches!(cursor.current().map(|t| &t.kind), Some(Token::Comma)) {
            cursor.bump();
            data_patterns.push(parse_match_pattern(cursor)?);
        }
        if !matches!(cursor.current().map(|t| &t.kind), Some(Token::RightParen)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected ')' in enum variant pattern".to_string(),
                span: variant_span,
            });
        }
        cursor.bump();
        let data_pattern = if data_patterns.len() == 1 {
            data_patterns.pop().unwrap()
        } else {
            ast::Pattern {
                kind: ast::PatternKind::Tuple(data_patterns),
                span: type_span.extend_to(&variant_span),
            }
        };
        Some(Box::new(data_pattern))
    } else {
        None
    };
    Ok(ast::Pattern {
        kind: ast::PatternKind::Enum {
            path,
            variant: ast::Identifier {
                name: variant_name,
                span: variant_span,
            },
            data,
        },
        span: type_span.with_end(
            cursor
                .current()
                .map(|t| t.span.start)
                .unwrap_or(type_span.start),
        ),
    })
}

fn parse_lambda(cursor: &mut ExprCursor<'_>, close: usize) -> Result<ast::Expression, ParseError> {
    let opening = &cursor.tokens[cursor.pos];
    cursor.bump();
    let mut parameters = Vec::new();
    let type_parser = super::prt_parser::PRT_Parser::new(None);
    while cursor.pos < close {
        let start = cursor.pos;
        let mode = match cursor.current().map(|t| &t.kind) {
            Some(Token::Move) => {
                cursor.bump();
                ast::LambdaParameterMode::Move
            }
            Some(Token::BitwiseAnd) => {
                cursor.bump();
                if matches!(cursor.current().map(|t| &t.kind), Some(Token::Mut)) {
                    cursor.bump();
                    ast::LambdaParameterMode::Mutable
                } else {
                    ast::LambdaParameterMode::Shared
                }
            }
            _ => ast::LambdaParameterMode::Value,
        };
        let type_start = cursor.pos;
        let mut depth = 0usize;
        while cursor.pos < close {
            let token = &cursor.tokens[cursor.pos];
            match token.kind {
                Token::Comma if depth == 0 => break,
                Token::LeftParen | Token::LeftBracket | Token::Less => depth += 1,
                Token::RightParen | Token::RightBracket | Token::Greater => {
                    depth = depth.saturating_sub(1);
                }
                _ => {}
            }
            cursor.bump();
        }
        let end = cursor.pos;
        let name_index = end.checked_sub(1).filter(|&i| i >= type_start);
        let Some((name, name_span)) = name_index.and_then(|i| match &cursor.tokens[i].kind {
            Token::Identifier(name) => Some((name.clone(), cursor.tokens[i].span)),
            _ => None,
        }) else {
            return Err(ParseError::InvalidSyntax {
                message: msg::lambda_parameter_name_expected().to_string(),
                span: cursor
                    .tokens
                    .get(start)
                    .map(|t| t.span)
                    .unwrap_or(opening.span),
            });
        };
        let type_annotation = if end - 1 == type_start {
            None
        } else {
            Some(
                type_parser
                    .parse_type_prefix(cursor.tokens, type_start, end - 1)
                    .filter(|(_, next)| *next == end - 1)
                    .map(|(ty, _)| ty)
                    .ok_or_else(|| ParseError::InvalidSyntax {
                        message: msg::lambda_parameter_invalid_type().to_string(),
                        span: cursor.tokens[type_start].span.extend_to(&name_span),
                    })?,
            )
        };
        parameters.push(ast::LambdaParameter {
            name: ast::Identifier {
                name,
                span: name_span,
            },
            type_annotation,
            mode,
            span: cursor.tokens[start].span.extend_to(&name_span),
        });
        if matches!(cursor.current().map(|t| &t.kind), Some(Token::Comma)) {
            cursor.bump();
        } else {
            break;
        }
    }
    cursor.pos = close + 2;
    let body = if matches!(cursor.current().map(|t| &t.kind), Some(Token::LeftBrace)) {
        let start = cursor.pos;
        let end = find_matching_brace(cursor.tokens, start, cursor.end).ok_or_else(|| {
            ParseError::InvalidSyntax {
                message: msg::lambda_body_unterminated().to_string(),
                span: cursor.tokens[start].span,
            }
        })?;
        let Some(parser) = cursor.block_parser.as_mut() else {
            return Err(ParseError::InvalidSyntax {
                message: msg::lambda_block_requires_parser().to_string(),
                span: cursor.tokens[start].span,
            });
        };
        let body = parser(cursor.tokens, start, end + 1, false)?;
        cursor.pos = end + 1;
        body
    } else {
        let value = parse_assignment(cursor)?;
        let span = value.span;
        ast::Block {
            statements: vec![ast::Statement {
                kind: ast::StatementKind::Return(Some(value)),
                span,
            }],
            span,
        }
    };
    Ok(ast::Expression {
        span: opening.span.extend_to(&body.span),
        kind: Box::new(ast::ExpressionKind::Lambda { parameters, body }),
        ty: Default::default(),
    })
}

fn parse_primary(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let token = cursor.current().ok_or_else(|| ParseError::InvalidSyntax {
        message: "expected expression".to_string(),
        span: Span::default(),
    })?;

    let mut expr = match &token.kind {
        Token::LeftParen
            if let Some(close) = find_matching_paren(cursor.tokens, cursor.pos, cursor.end)
                && matches!(cursor.tokens.get(close + 1).map(|t| &t.kind), Some(Token::FatArrow)) =>
        {
            return parse_lambda(cursor, close);
        }
        Token::Match => {
            let match_start = token.span.start;
            cursor.bump();
            let scrutinee = parse_assignment(cursor)?;
            let Some(lbrace) = cursor.current() else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected '{' after match expression".to_string(),
                    span: scrutinee.span,
                });
            };
            if !matches!(lbrace.kind, Token::LeftBrace) {
                return Err(ParseError::InvalidSyntax {
                    message: "expected '{' after match expression".to_string(),
                    span: lbrace.span,
                });
            }
            cursor.bump();
            let mut arms = Vec::new();
            while !matches!(cursor.current().map(|t| &t.kind), Some(Token::RightBrace)) {
                let pattern = parse_match_pattern(cursor)?;
                let tuple_binds = std::mem::take(&mut cursor.tuple_binds);
                if let ast::PatternKind::Move(top) = &pattern.kind
                    && top.name.starts_with(MATCH_TUPLE_PREFIX)
                {
                    return Err(ParseError::InvalidSyntax {
                        message: "`move [...]` only applies to an enum payload, as in `Some(move [a, b])`"
                            .to_string(),
                        span: pattern.span,
                    });
                }
                let guard = if matches!(cursor.current().map(|t| &t.kind), Some(Token::Comma)) {
                    let comma = cursor.current().map(|t| t.span).unwrap_or(pattern.span);
                    if !tuple_binds.is_empty() {
                        return Err(ParseError::InvalidSyntax {
                            message: TUPLE_PATTERN_GUARD_MESSAGE.to_string(),
                            span: comma,
                        });
                    }
                    cursor.bump();
                    Some(parse_assignment(cursor)?)
                } else {
                    None
                };
                let Some(colon) = cursor.current() else {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected ':' after match pattern".to_string(),
                        span: pattern.span,
                    });
                };
                if !matches!(colon.kind, Token::Colon) {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected ':' after match pattern".to_string(),
                        span: colon.span,
                    });
                }
                cursor.bump();
                let body = if matches!(cursor.current().map(|t| &t.kind), Some(Token::LeftBrace)) {
                    let block_start = cursor.pos;
                    let Some(close) = find_matching_brace(cursor.tokens, block_start, cursor.end)
                    else {
                        return Err(ParseError::InvalidSyntax {
                            message: "unterminated match arm block".to_string(),
                            span: cursor.tokens[block_start].span,
                        });
                    };
                    cursor.pos = close + 1;
                    let block_span = cursor.tokens[block_start]
                        .span
                        .extend_to(&cursor.tokens[close].span);
                    let statements = if let Some(parse_block) = cursor.block_parser.as_mut() {
                        parse_block(cursor.tokens, block_start, close + 1, true)?.statements
                    } else {
                        Vec::new()
                    };
                    ast::Expression {
                        kind: Box::new(ast::ExpressionKind::Block(ast::Block {
                            statements,
                            span: block_span,
                        })),
                        span: block_span,
                        ty: Default::default(),
                    }
                } else {
                    parse_assignment(cursor)?
                };
                let body = attach_tuple_binds(tuple_binds, body);
                let arm_span = pattern.span.extend_to(&body.span);
                arms.push(ast::MatchArm {
                    pattern,
                    guard,
                    body,
                    span: arm_span,
                });
                if matches!(cursor.current().map(|t| &t.kind), Some(Token::Comma)) {
                    cursor.bump();
                }
            }
            let Some(rbrace) = cursor.current() else {
                return Err(ParseError::InvalidSyntax {
                    message: "unterminated match expression".to_string(),
                    span: token.span.with_end(match_start),
                });
            };
            let span = token.span.with_end(rbrace.span.end);
            cursor.bump();
            return Ok(ast::Expression {
                kind: Box::new(ast::ExpressionKind::Match {
                    expression: Box::new(scrutinee),
                    arms,
                }),
                span,
                ty: Default::default(),
            });
        }
        Token::Identifier(name) => {
            if let Some((ty, next)) =
                parse_named_type_expr_prefix(cursor.tokens, cursor.pos, cursor.end)
            {
                cursor.pos = next;
                return Ok(ast::Expression {
                    kind: Box::new(ast::ExpressionKind::TypeName(ty.clone())),
                    span: ty.span,
                    ty: Default::default(),
                });
            }
            ast::Expression {
                kind: Box::new(ast::ExpressionKind::Identifier(ast::Identifier {
                    name: name.clone(),
                    span: token.span,
                })),
                span: token.span,
                ty: Default::default(),
            }
        }
        Token::Vec
        | Token::Optional
        | Token::I8
        | Token::I16
        | Token::I32
        | Token::I64
        | Token::I128
        | Token::U8
        | Token::U16
        | Token::U32
        | Token::U64
        | Token::U128
        | Token::F32
        | Token::F64
        | Token::F80
        | Token::C32
        | Token::C64
        | Token::C80
        | Token::Bool
        | Token::Str
        | Token::Char
        | Token::Void => {
            if cursor.pos + 1 < cursor.end
                && matches!(cursor.tokens.get(cursor.pos + 1).map(|t| &t.kind), Some(Token::Dot))
                && let Some((ty, next)) =
                    parse_simple_type_prefix(cursor.tokens, cursor.pos, cursor.end)
                && matches!(ty.kind.as_ref(), ast::TypeKind::Primitive(_))
            {
                cursor.pos = next;
                return Ok(ast::Expression {
                    kind: Box::new(ast::ExpressionKind::TypeName(ty.clone())),
                    span: ty.span,
                    ty: Default::default(),
                });
            }
            if let Some((ty, next)) =
                parse_named_type_expr_prefix(cursor.tokens, cursor.pos, cursor.end)
            {
                cursor.pos = next;
                return Ok(ast::Expression {
                    kind: Box::new(ast::ExpressionKind::TypeName(ty.clone())),
                    span: ty.span,
                    ty: Default::default(),
                });
            }
            let name = token
                .kind
                .keyword_name()
                .unwrap_or_else(|| panic!("keyword token without keyword_name: {:?}", token.kind));
            ast::Expression {
                kind: Box::new(ast::ExpressionKind::Identifier(ast::Identifier {
                    name: name.to_string(),
                    span: token.span,
                })),
                span: token.span,
                ty: Default::default(),
            }
        }
        Token::IntLiteral(value) => ast::Expression {
            kind: Box::new(ast::ExpressionKind::Literal(ast::Literal::Integer(*value))),
            span: token.span,
            ty: Default::default(),
        },
        Token::FloatLiteral(value) => ast::Expression {
            kind: Box::new(ast::ExpressionKind::Literal(ast::Literal::Float(*value))),
            span: token.span,
            ty: Default::default(),
        },
        Token::ComplexLiteral(r, i) => ast::Expression {
            kind: Box::new(ast::ExpressionKind::Literal(ast::Literal::Complex(*r, *i))),
            span: token.span,
            ty: Default::default(),
        },
        Token::StringLiteral(value) => ast::Expression {
            kind: Box::new(ast::ExpressionKind::Literal(ast::Literal::String(
                value.clone(),
            ))),
            span: token.span,
            ty: Default::default(),
        },
        Token::CharLiteral(value) => ast::Expression {
            kind: Box::new(ast::ExpressionKind::Literal(ast::Literal::Char(*value))),
            span: token.span,
            ty: Default::default(),
        },
        Token::True => ast::Expression {
            kind: Box::new(ast::ExpressionKind::Literal(ast::Literal::Bool(true))),
            span: token.span,
            ty: Default::default(),
        },
        Token::False => ast::Expression {
            kind: Box::new(ast::ExpressionKind::Literal(ast::Literal::Bool(false))),
            span: token.span,
            ty: Default::default(),
        },
        Token::LeftParen => {
            let left_span = token.span;
            cursor.bump();
            let inner = parse_assignment(cursor)?;
            let Some(close) = cursor.current() else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected ')'".to_string(),
                    span: left_span,
                });
            };
            if !matches!(close.kind, Token::RightParen) {
                return Err(ParseError::InvalidSyntax {
                    message: "expected ')'".to_string(),
                    span: close.span,
                });
            }
            let span = left_span.with_end(close.span.end);
            cursor.bump();
            return Ok(ast::Expression {
                kind: inner.kind,
                span,
                ty: Default::default(),
            });
        }
        Token::Asm => {
            let asm_start = token.span.start;
            cursor.bump();
            let Some(open) = cursor.current() else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected '(' after asm".to_string(),
                    span: token.span,
                });
            };
            if !matches!(open.kind, Token::LeftParen) {
                return Err(ParseError::InvalidSyntax {
                    message: "expected '(' after asm".to_string(),
                    span: open.span,
                });
            }
            cursor.bump();
            let mut code = String::new();
            let mut has_str = false;
            while let Some(tok) = cursor.current() {
                if let Token::StringLiteral(ref s) = tok.kind {
                    if has_str && !code.ends_with('\n') {
                        code.push('\n');
                    }
                    code.push_str(s);
                    has_str = true;
                    cursor.bump();
                } else {
                    break;
                }
            }
            if !has_str {
                return Err(ParseError::InvalidSyntax {
                    message: "asm expects a string literal".to_string(),
                    span: open.span,
                });
            }

            let mut inputs = Vec::new();
            let mut clobbers = Vec::new();
            // Optional input list: asm("code", [expr, expr, ...])
            if let Some(comma) = cursor.current()
                && matches!(comma.kind, Token::Comma)
            {
                cursor.bump();
                let Some(open_bracket) = cursor.current() else {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected '[' after ',' in asm inputs".to_string(),
                        span: comma.span,
                    });
                };
                if !matches!(open_bracket.kind, Token::LeftBracket) {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected '[' after ',' in asm inputs".to_string(),
                        span: open_bracket.span,
                    });
                }
                cursor.bump();
                // Parse comma-separated expression list
                while !matches!(cursor.current().map(|t| &t.kind), Some(Token::RightBracket)) {
                    let expr = parse_assignment(cursor)?;
                    inputs.push(expr);
                    if matches!(cursor.current().map(|t| &t.kind), Some(Token::Comma)) {
                        cursor.bump();
                    } else {
                        break;
                    }
                }
                let Some(close_bracket) = cursor.current() else {
                    return Err(ParseError::InvalidSyntax {
                        message: "unterminated asm input list".to_string(),
                        span: token.span.with_end(asm_start),
                    });
                };
                if !matches!(close_bracket.kind, Token::RightBracket) {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected ']' after asm inputs".to_string(),
                        span: close_bracket.span,
                    });
                }
                cursor.bump();
            }

            // Optional clobber list: asm("code", [inputs], ["rbx", "rdx"])
            if let Some(comma) = cursor.current()
                && matches!(comma.kind, Token::Comma)
            {
                cursor.bump();
                let Some(open_bracket) = cursor.current() else {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected '[' after ',' in asm clobbers".to_string(),
                        span: comma.span,
                    });
                };
                if !matches!(open_bracket.kind, Token::LeftBracket) {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected '[' after ',' in asm clobbers".to_string(),
                        span: open_bracket.span,
                    });
                }
                cursor.bump();
                while !matches!(cursor.current().map(|t| &t.kind), Some(Token::RightBracket)) {
                    let Some(clobber) = cursor.current() else {
                        break;
                    };
                    let Token::StringLiteral(name) = &clobber.kind else {
                        return Err(ParseError::InvalidSyntax {
                            message: "asm clobbers must be string literals".to_string(),
                            span: clobber.span,
                        });
                    };
                    clobbers.push(name.clone());
                    cursor.bump();
                    if matches!(cursor.current().map(|t| &t.kind), Some(Token::Comma)) {
                        cursor.bump();
                    } else {
                        break;
                    }
                }
                let Some(close_bracket) = cursor.current() else {
                    return Err(ParseError::InvalidSyntax {
                        message: "unterminated asm clobber list".to_string(),
                        span: token.span.with_end(asm_start),
                    });
                };
                if !matches!(close_bracket.kind, Token::RightBracket) {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected ']' after asm clobbers".to_string(),
                        span: close_bracket.span,
                    });
                }
                cursor.bump();
            }

            let Some(close) = cursor.current() else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected ')' after asm string".to_string(),
                    span: open.span,
                });
            };
            if !matches!(close.kind, Token::RightParen) {
                return Err(ParseError::InvalidSyntax {
                    message: "expected ')' after asm string".to_string(),
                    span: close.span,
                });
            }
            let span = token.span.with_end(close.span.end);
            cursor.bump();
            return Ok(ast::Expression {
                kind: Box::new(ast::ExpressionKind::Asm {
                    code: code.clone(),
                    inputs,
                    clobbers,
                }),
                span,
                ty: Default::default(),
            });
        }
        Token::LeftBrace => {
            cursor.bump();
            let mut items = Vec::new();
            while !matches!(cursor.current().map(|t| &t.kind), Some(Token::RightBrace)) {
                let Some(item_start) = cursor.current() else {
                    return Err(ParseError::InvalidSyntax {
                        message: "unterminated initializer".to_string(),
                        span: token.span,
                    });
                };
                match &item_start.kind {
                    Token::Dot => {
                        cursor.bump();

                        let Some(name_token) = cursor.current() else {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected field name in initializer".to_string(),
                                span: item_start.span,
                            });
                        };
                        let Token::Identifier(field_name) = &name_token.kind else {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected field name in initializer".to_string(),
                                span: name_token.span,
                            });
                        };
                        let field_ident = ast::Identifier {
                            name: field_name.clone(),
                            span: name_token.span,
                        };
                        cursor.bump();

                        let Some(assign) = cursor.current() else {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected '=' in initializer field".to_string(),
                                span: field_ident.span,
                            });
                        };
                        if !matches!(assign.kind, Token::Assign) {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected '=' in initializer field".to_string(),
                                span: assign.span,
                            });
                        }
                        cursor.bump();

                        let value = parse_assignment(cursor)?;
                        items.push(ast::InitializerItem::Field {
                            name: field_ident,
                            value,
                        });
                    }
                    Token::LeftBracket
                        if is_designated_index_init(cursor.tokens, cursor.pos, cursor.end) =>
                    {
                        cursor.bump();
                        let index = parse_assignment(cursor)?;
                        let Some(close) = cursor.current() else {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected ']' in initializer index".to_string(),
                                span: item_start.span,
                            });
                        };
                        if !matches!(close.kind, Token::RightBracket) {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected ']' in initializer index".to_string(),
                                span: close.span,
                            });
                        }
                        cursor.bump();

                        let Some(assign) = cursor.current() else {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected '=' in initializer index".to_string(),
                                span: index.span,
                            });
                        };
                        if !matches!(assign.kind, Token::Assign) {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected '=' in initializer index".to_string(),
                                span: assign.span,
                            });
                        }
                        cursor.bump();

                        let value = parse_assignment(cursor)?;
                        items.push(ast::InitializerItem::Index { index, value });
                    }
                    _ => {
                        let value = parse_assignment(cursor)?;
                        items.push(ast::InitializerItem::Positional(value));
                    }
                }

                if matches!(cursor.current().map(|t| &t.kind), Some(Token::Comma)) {
                    cursor.bump();
                } else {
                    break;
                }
            }

            let Some(close) = cursor.current() else {
                return Err(ParseError::InvalidSyntax {
                    message: "unterminated initializer".to_string(),
                    span: token.span,
                });
            };
            if !matches!(close.kind, Token::RightBrace) {
                return Err(ParseError::InvalidSyntax {
                    message: "expected '}' after initializer".to_string(),
                    span: close.span,
                });
            }
            let span = token.span.with_end(close.span.end);
            cursor.bump();
            return Ok(ast::Expression {
                kind: Box::new(ast::ExpressionKind::Initializer { items }),
                span,
                ty: Default::default(),
            });
        }
        Token::LeftBracket => {
            let bracket_start = token.span.start;
            cursor.bump();
            let mut elements = Vec::new();
            while !matches!(cursor.current().map(|t| &t.kind), Some(Token::RightBracket)) {
                let elem = parse_assignment(cursor)?;
                elements.push(elem);
                if matches!(cursor.current().map(|t| &t.kind), Some(Token::Comma)) {
                    cursor.bump();
                } else {
                    break;
                }
            }
            let Some(close) = cursor.current() else {
                return Err(ParseError::InvalidSyntax {
                    message: "unterminated array/tuple literal".to_string(),
                    span: token.span.with_end(bracket_start),
                });
            };
            if !matches!(close.kind, Token::RightBracket) {
                return Err(ParseError::InvalidSyntax {
                    message: "expected ']' after array/tuple literal".to_string(),
                    span: close.span,
                });
            }
            let span = token.span.with_end(close.span.end);
            cursor.bump();
            return Ok(ast::Expression {
                kind: Box::new(ast::ExpressionKind::Tuple(elements)),
                span,
                ty: Default::default(),
            });
        }
        Token::At => {
            let at_start = token.span.start;
            cursor.bump();
            let Some(name_token) = cursor.current() else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected macro name after '@'".to_string(),
                    span: token.span.with_end(at_start),
                });
            };
            let name = match &name_token.kind {
                Token::Identifier(n) => n.clone(),
                _ => {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected identifier as macro name".to_string(),
                        span: name_token.span,
                    });
                }
            };
            let name_span = name_token.span;
            cursor.bump();
            let mut args = Vec::new();

            // Optional type arguments: @name<T, U>(...)
            if matches!(cursor.current().map(|t| &t.kind), Some(Token::Less)) {
                let saved_pos = cursor.pos;
                cursor.bump();
                let mut type_args = Vec::new();
                let mut valid = true;
                while !matches!(cursor.current().map(|t| &t.kind), Some(Token::Greater)) {
                    if let Some((ty, next_pos)) =
                        parse_simple_type_prefix(cursor.tokens, cursor.pos, cursor.end)
                    {
                        type_args.push(ty);
                        cursor.pos = next_pos;
                        if matches!(cursor.current().map(|t| &t.kind), Some(Token::Comma)) {
                            cursor.bump();
                        } else {
                            break;
                        }
                    } else {
                        valid = false;
                        break;
                    }
                }
                if valid && matches!(cursor.current().map(|t| &t.kind), Some(Token::Greater)) {
                    cursor.bump();
                    for ty in type_args {
                        args.push(ast::MacroArg::Type(ty));
                    }
                } else {
                    cursor.pos = saved_pos;
                }
            }

            if matches!(cursor.current().map(|t| &t.kind), Some(Token::LeftParen)) {
                cursor.bump();
                while !matches!(cursor.current().map(|t| &t.kind), Some(Token::RightParen)) {
                    let arg = parse_assignment(cursor)?;
                    args.push(ast::MacroArg::Expression(arg));
                    if matches!(cursor.current().map(|t| &t.kind), Some(Token::Comma)) {
                        cursor.bump();
                    } else {
                        break;
                    }
                }
                let Some(close) = cursor.current() else {
                    return Err(ParseError::InvalidSyntax {
                        message: "unterminated macro call".to_string(),
                        span: token.span.with_end(at_start),
                    });
                };
                if !matches!(close.kind, Token::RightParen) {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected ')' after macro arguments".to_string(),
                        span: close.span,
                    });
                }
                cursor.bump();
            }
            let span = token.span.with_end(
                cursor
                    .current()
                    .map(|t| t.span.end)
                    .unwrap_or(name_span.end),
            );
            return Ok(ast::Expression {
                kind: Box::new(ast::ExpressionKind::MacroCall {
                    name: ast::Identifier {
                        name,
                        span: name_span,
                    },
                    args,
                }),
                span,
                ty: Default::default(),
            });
        }
        _ => {
            return Err(ParseError::InvalidSyntax {
                message: "unsupported primary expression in bootstrap parser".to_string(),
                span: token.span,
            });
        }
    };

    cursor.bump();
    // String literal concatenation: "A" "B" → "AB"
    if matches!(
        &*expr.kind,
        ast::ExpressionKind::Literal(ast::Literal::String(_))
    ) {
        while let Some(next) = cursor.current()
            && matches!(&next.kind, Token::StringLiteral(_))
        {
            if let Token::StringLiteral(part) = &next.kind {
                match &mut *expr.kind {
                    ast::ExpressionKind::Literal(ast::Literal::String(val)) => {
                        val.push_str(part);
                        expr.span.end = next.span.end;
                    }
                    _ => unreachable!(),
                }
            }
            cursor.bump();
        }
    }
    Ok(expr)
}

fn parse_postfix(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let mut expr = parse_primary(cursor)?;

    while let Some(token) = cursor.current() {
        match token.kind {
            Token::LeftParen => {
                let call_start = expr.span.start;
                cursor.bump();
                let mut arguments = Vec::new();
                if !matches!(cursor.current().map(|t| &t.kind), Some(Token::RightParen)) {
                    loop {
                        let arg = parse_assignment(cursor)?;
                        arguments.push(arg);
                        match cursor.current().map(|t| &t.kind) {
                            Some(Token::Comma) => {
                                cursor.bump();
                                if cursor.is_at(&Token::RightParen) {
                                    break;
                                }
                            }
                            Some(Token::RightParen) => break,
                            Some(_) => {
                                return Err(ParseError::InvalidSyntax {
                                    message: "expected ',' or ')' in call arguments".to_string(),
                                    span: cursor.current().unwrap().span,
                                });
                            }
                            None => {
                                return Err(ParseError::InvalidSyntax {
                                    message: "unterminated call expression".to_string(),
                                    span: expr.span.with_end(call_start),
                                });
                            }
                        }
                    }
                }

                let close = cursor.current().ok_or_else(|| ParseError::InvalidSyntax {
                    message: "expected ')' in call expression".to_string(),
                    span: expr.span.with_end(call_start),
                })?;
                let call_span = expr.span.extend_to(&close.span);
                cursor.bump();

                expr = ast::Expression {
                    kind: Box::new(ast::ExpressionKind::Call {
                        function: Box::new(expr),
                        arguments,
                    }),
                    span: call_span,
                    ty: Default::default(),
                };
            }
            Token::Dot => {
                cursor.bump();
                let Some(field_token) = cursor.current() else {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected identifier after '.'".to_string(),
                        span: token.span,
                    });
                };
                let Token::Identifier(ref field_name) = field_token.kind else {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected identifier after '.'".to_string(),
                        span: field_token.span,
                    });
                };
                let field_ident = ast::Identifier {
                    name: field_name.clone(),
                    span: field_token.span,
                };
                cursor.bump();

                if matches!(cursor.current().map(|t| &t.kind), Some(Token::LeftParen)) {
                    cursor.bump();
                    let mut arguments = Vec::new();
                    if !matches!(cursor.current().map(|t| &t.kind), Some(Token::RightParen)) {
                        loop {
                            arguments.push(parse_assignment(cursor)?);
                            match cursor.current().map(|t| &t.kind) {
                                Some(Token::Comma) => {
                                    cursor.bump();
                                    if cursor.is_at(&Token::RightParen) {
                                        break;
                                    }
                                }
                                Some(Token::RightParen) => break,
                                Some(_) => {
                                    return Err(ParseError::InvalidSyntax {
                                        message: "expected ',' or ')' in method arguments"
                                            .to_string(),
                                        span: cursor.current().unwrap().span,
                                    });
                                }
                                None => {
                                    return Err(ParseError::InvalidSyntax {
                                        message: "unterminated method call expression".to_string(),
                                        span: field_ident.span,
                                    });
                                }
                            }
                        }
                    }
                    let close = cursor.current().ok_or_else(|| ParseError::InvalidSyntax {
                        message: "expected ')' in method call".to_string(),
                        span: field_ident.span,
                    })?;
                    let span = expr.span.extend_to(&close.span);
                    cursor.bump();
                    expr = ast::Expression {
                        kind: Box::new(ast::ExpressionKind::MethodCall {
                            receiver: Box::new(expr),
                            method: field_ident,
                            arguments,
                        }),
                        span,
                        ty: Default::default(),
                    };
                } else {
                    let span = expr.span.extend_to(&field_ident.span);
                    expr = ast::Expression {
                        kind: Box::new(ast::ExpressionKind::FieldAccess {
                            object: Box::new(expr),
                            field: field_ident,
                        }),
                        span,
                        ty: Default::default(),
                    };
                }
            }
            Token::LeftBracket => {
                let open_span = token.span;
                cursor.bump();

                // Case 1: starts with Colon e.g. `[:end]`, `[:]`, `[::step]`, `[:end:step]`
                if matches!(cursor.current().map(|t| &t.kind), Some(Token::Colon)) {
                    cursor.bump(); // consume first ':'
                    let mut end = None;
                    let mut step = None;
                    if !matches!(
                        cursor.current().map(|t| &t.kind),
                        Some(Token::Colon) | Some(Token::RightBracket)
                    ) {
                        end = Some(Box::new(parse_assignment(cursor)?));
                    }
                    if matches!(cursor.current().map(|t| &t.kind), Some(Token::Colon)) {
                        cursor.bump(); // consume second ':'
                        if !matches!(cursor.current().map(|t| &t.kind), Some(Token::RightBracket)) {
                            step = Some(Box::new(parse_assignment(cursor)?));
                        }
                    }
                    let Some(close) = cursor.current() else {
                        return Err(ParseError::InvalidSyntax {
                            message: "expected ']' in slice expression".to_string(),
                            span: open_span,
                        });
                    };
                    if !matches!(close.kind, Token::RightBracket) {
                        return Err(ParseError::InvalidSyntax {
                            message: "expected ']' in slice expression".to_string(),
                            span: close.span,
                        });
                    }
                    let span = expr.span.extend_to(&close.span);
                    cursor.bump();
                    expr = ast::Expression {
                        kind: Box::new(ast::ExpressionKind::Slice {
                            object: Box::new(expr),
                            start: None,
                            end,
                            step,
                        }),
                        span,
                        ty: Default::default(),
                    };
                } else {
                    // Case 2: starts with an expression `[start...]` or `[index]`
                    let first_expr = parse_assignment(cursor)?;
                    if matches!(cursor.current().map(|t| &t.kind), Some(Token::Colon)) {
                        cursor.bump(); // consume first ':'
                        let mut end = None;
                        let mut step = None;
                        if !matches!(
                            cursor.current().map(|t| &t.kind),
                            Some(Token::Colon) | Some(Token::RightBracket)
                        ) {
                            end = Some(Box::new(parse_assignment(cursor)?));
                        }
                        if matches!(cursor.current().map(|t| &t.kind), Some(Token::Colon)) {
                            cursor.bump(); // consume second ':'
                            if !matches!(
                                cursor.current().map(|t| &t.kind),
                                Some(Token::RightBracket)
                            ) {
                                step = Some(Box::new(parse_assignment(cursor)?));
                            }
                        }
                        let Some(close) = cursor.current() else {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected ']' in slice expression".to_string(),
                                span: open_span,
                            });
                        };
                        if !matches!(close.kind, Token::RightBracket) {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected ']' in slice expression".to_string(),
                                span: close.span,
                            });
                        }
                        let span = expr.span.extend_to(&close.span);
                        cursor.bump();
                        expr = ast::Expression {
                            kind: Box::new(ast::ExpressionKind::Slice {
                                object: Box::new(expr),
                                start: Some(Box::new(first_expr)),
                                end,
                                step,
                            }),
                            span,
                            ty: Default::default(),
                        };
                    } else {
                        // Standard index expression
                        let Some(close) = cursor.current() else {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected ']' in index expression".to_string(),
                                span: open_span,
                            });
                        };
                        if !matches!(close.kind, Token::RightBracket) {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected ']' in index expression".to_string(),
                                span: close.span,
                            });
                        }
                        let span = expr.span.extend_to(&close.span);
                        cursor.bump();
                        expr = ast::Expression {
                            kind: Box::new(ast::ExpressionKind::Index {
                                object: Box::new(expr),
                                index: Box::new(first_expr),
                            }),
                            span,
                            ty: Default::default(),
                        };
                    }
                }
            }
            Token::Increment => {
                let end_span = token.span.end;
                cursor.bump();
                expr = ast::Expression {
                    kind: Box::new(ast::ExpressionKind::Postfix {
                        operator: ast::UnaryOperator::Increment,
                        operand: Box::new(expr.clone()),
                    }),
                    span: expr.span.with_end(end_span),
                    ty: Default::default(),
                };
            }
            Token::Decrement => {
                let end_span = token.span.end;
                cursor.bump();
                expr = ast::Expression {
                    kind: Box::new(ast::ExpressionKind::Postfix {
                        operator: ast::UnaryOperator::Decrement,
                        operand: Box::new(expr.clone()),
                    }),
                    span: expr.span.with_end(end_span),
                    ty: Default::default(),
                };
            }
            _ => break,
        }
    }

    Ok(expr)
}

fn parse_unary(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let Some(token) = cursor.current() else {
        return Err(ParseError::InvalidSyntax {
            message: "expected expression".to_string(),
            span: Span::default(),
        });
    };

    let operator = match token.kind {
        Token::Minus => Some(ast::UnaryOperator::Minus),
        Token::Plus => Some(ast::UnaryOperator::Plus),
        Token::Star => Some(ast::UnaryOperator::Dereference),
        Token::Not => Some(ast::UnaryOperator::Not),
        Token::BitwiseNot => Some(ast::UnaryOperator::BitwiseNot),
        Token::Increment => Some(ast::UnaryOperator::Increment),
        Token::Decrement => Some(ast::UnaryOperator::Decrement),
        _ => None,
    };

    if let Some(operator) = operator {
        cursor.bump();
        let operand = parse_unary(cursor)?;
        return Ok(ast::Expression {
            kind: Box::new(ast::ExpressionKind::Unary {
                operator,
                operand: Box::new(operand.clone()),
            }),
            span: token.span.with_end(operand.span.end),
            ty: Default::default(),
        });
    }

    if matches!(token.kind, Token::BitwiseAnd | Token::And) {
        cursor.bump();
        let is_mutable = if matches!(cursor.current().map(|t| &t.kind), Some(Token::Mut)) {
            cursor.bump();
            true
        } else {
            false
        };
        let inner = parse_unary(cursor)?;
        return Ok(ast::Expression {
            kind: Box::new(ast::ExpressionKind::Reference {
                is_mutable,
                expression: Box::new(inner.clone()),
            }),
            span: token.span.with_end(inner.span.end),
            ty: Default::default(),
        });
    }

    if matches!(token.kind, Token::Move) {
        cursor.bump();
        let inner = parse_unary(cursor)?;
        return Ok(ast::Expression {
            kind: Box::new(ast::ExpressionKind::Move(Box::new(inner.clone()))),
            span: token.span.with_end(inner.span.end),
            ty: Default::default(),
        });
    }

    if matches!(token.kind, Token::Launch) {
        cursor.bump();
        let call = parse_unary(cursor)?;
        return Ok(ast::Expression {
            kind: Box::new(ast::ExpressionKind::Launch(Box::new(call.clone()))),
            span: token.span.with_end(call.span.end),
            ty: Default::default(),
        });
    }

    if matches!(token.kind, Token::Wait) {
        cursor.bump();
        let task = parse_unary(cursor)?;
        return Ok(ast::Expression {
            kind: Box::new(ast::ExpressionKind::Wait(Box::new(task.clone()))),
            span: token.span.with_end(task.span.end),
            ty: Default::default(),
        });
    }

    if matches!(token.kind, Token::Comptime) {
        cursor.bump();
        let inner = parse_unary(cursor)?;
        return Ok(ast::Expression {
            kind: Box::new(ast::ExpressionKind::Comptime(Box::new(inner.clone()))),
            span: token.span.with_end(inner.span.end),
            ty: Default::default(),
        });
    }

    if matches!(token.kind, Token::LeftParen) {
        // Find the matching closing paren (nesting-aware) so nested function
        // types like `(void(i64)*)expr` work; a naive first-`)` scan would
        // truncate at the inner `(i64)` group.
        let mut i = cursor.pos + 1;
        let mut depth = 1usize;
        let mut close_paren = None;
        while i < cursor.end {
            match cursor.tokens[i].kind {
                Token::LeftParen => depth += 1,
                Token::RightParen => {
                    depth -= 1;
                    if depth == 0 {
                        close_paren = Some(i);
                        break;
                    }
                }
                _ => {}
            }
            i += 1;
        }
        if let Some(end) = close_paren
            && matches!(cursor.tokens.get(end + 1).map(|t| &t.kind), Some(Token::FatArrow))
        {
            return parse_postfix(cursor);
        }
        if let Some(end) = close_paren
            && end > cursor.pos + 1
            && let Some(target_type) = parse_type_in_parens(cursor.tokens, cursor.pos + 1, end)
                .or_else(|| bare_named_cast_target(cursor.tokens, cursor.pos + 1, end))
        {
            cursor.pos = end + 1;
            let operand = parse_unary(cursor)?;
            return Ok(ast::Expression {
                kind: Box::new(ast::ExpressionKind::Cast {
                    expression: Box::new(operand.clone()),
                    target_type: Box::new(target_type),
                }),
                span: token.span.with_end(operand.span.end),
                ty: Default::default(),
            });
        }
    }

    parse_postfix(cursor)
}

fn parse_multiplicative(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let mut expr = parse_unary(cursor)?;
    while let Some(token) = cursor.current() {
        let operator = match token.kind {
            Token::Star => Some(ast::BinaryOperator::Multiply),
            Token::Slash => Some(ast::BinaryOperator::Divide),
            Token::Percent => Some(ast::BinaryOperator::Modulo),
            _ => None,
        };
        let Some(operator) = operator else { break };
        cursor.bump();
        let rhs = parse_unary(cursor)?;
        let span = expr.span.extend_to(&rhs.span);
        expr = ast::Expression {
            kind: Box::new(ast::ExpressionKind::Binary {
                left: Box::new(expr),
                operator,
                right: Box::new(rhs),
            }),
            span,
            ty: Default::default(),
        };
    }
    Ok(expr)
}

fn parse_additive(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let mut expr = parse_multiplicative(cursor)?;
    while let Some(token) = cursor.current() {
        let operator = match token.kind {
            Token::Plus => Some(ast::BinaryOperator::Add),
            Token::Minus => Some(ast::BinaryOperator::Subtract),
            _ => None,
        };
        let Some(operator) = operator else { break };
        cursor.bump();
        let rhs = parse_multiplicative(cursor)?;
        let span = expr.span.extend_to(&rhs.span);
        expr = ast::Expression {
            kind: Box::new(ast::ExpressionKind::Binary {
                left: Box::new(expr),
                operator,
                right: Box::new(rhs),
            }),
            span,
            ty: Default::default(),
        };
    }
    Ok(expr)
}

fn parse_shift(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let mut expr = parse_additive(cursor)?;
    while let Some(token) = cursor.current() {
        let operator = match token.kind {
            Token::Less
                if cursor.pos + 1 < cursor.end
                    && matches!(cursor.tokens[cursor.pos + 1].kind, Token::Less) =>
            {
                cursor.bump(); // consume first <
                Some(ast::BinaryOperator::LeftShift)
            }
            Token::Greater
                if cursor.pos + 1 < cursor.end
                    && matches!(cursor.tokens[cursor.pos + 1].kind, Token::Greater) =>
            {
                cursor.bump(); // consume first >
                Some(ast::BinaryOperator::RightShift)
            }
            _ => None,
        };
        let Some(operator) = operator else { break };
        cursor.bump(); // consume second < or >
        let rhs = parse_additive(cursor)?;
        let span = expr.span.extend_to(&rhs.span);
        expr = ast::Expression {
            kind: Box::new(ast::ExpressionKind::Binary {
                left: Box::new(expr),
                operator,
                right: Box::new(rhs),
            }),
            span,
            ty: Default::default(),
        };
    }
    Ok(expr)
}

fn parse_relational(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let mut expr = parse_shift(cursor)?;
    while let Some(token) = cursor.current() {
        let operator = match token.kind {
            Token::Less => Some(ast::BinaryOperator::Less),
            Token::Greater => Some(ast::BinaryOperator::Greater),
            Token::LessEqual => Some(ast::BinaryOperator::LessEqual),
            Token::GreaterEqual => Some(ast::BinaryOperator::GreaterEqual),
            Token::DotDot => Some(ast::BinaryOperator::Range),
            _ => None,
        };
        let Some(operator) = operator else { break };
        cursor.bump();
        let rhs = if matches!(operator, ast::BinaryOperator::Range) {
            parse_shift(cursor)?
        } else {
            parse_additive(cursor)?
        };
        let span = expr.span.extend_to(&rhs.span);
        expr = ast::Expression {
            kind: Box::new(ast::ExpressionKind::Binary {
                left: Box::new(expr),
                operator,
                right: Box::new(rhs),
            }),
            span,
            ty: Default::default(),
        };
    }
    Ok(expr)
}

fn parse_equality(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let mut expr = parse_relational(cursor)?;
    while let Some(token) = cursor.current() {
        let operator = match token.kind {
            Token::Equal => Some(ast::BinaryOperator::Equal),
            Token::NotEqual => Some(ast::BinaryOperator::NotEqual),
            _ => None,
        };
        let Some(operator) = operator else { break };
        cursor.bump();
        let rhs = parse_relational(cursor)?;
        let span = expr.span.extend_to(&rhs.span);
        expr = ast::Expression {
            kind: Box::new(ast::ExpressionKind::Binary {
                left: Box::new(expr),
                operator,
                right: Box::new(rhs),
            }),
            span,
            ty: Default::default(),
        };
    }
    Ok(expr)
}

fn parse_bitwise_and(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let mut expr = parse_equality(cursor)?;
    while let Some(token) = cursor.current() {
        if !matches!(token.kind, Token::BitwiseAnd) {
            break;
        }
        cursor.bump();
        let rhs = parse_equality(cursor)?;
        let span = expr.span.extend_to(&rhs.span);
        expr = ast::Expression {
            kind: Box::new(ast::ExpressionKind::Binary {
                left: Box::new(expr),
                operator: ast::BinaryOperator::BitwiseAnd,
                right: Box::new(rhs),
            }),
            span,
            ty: Default::default(),
        };
    }
    Ok(expr)
}

fn parse_bitwise_xor(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let mut expr = parse_bitwise_and(cursor)?;
    while let Some(token) = cursor.current() {
        if !matches!(token.kind, Token::BitwiseXor) {
            break;
        }
        cursor.bump();
        let rhs = parse_bitwise_and(cursor)?;
        let span = expr.span.extend_to(&rhs.span);
        expr = ast::Expression {
            kind: Box::new(ast::ExpressionKind::Binary {
                left: Box::new(expr),
                operator: ast::BinaryOperator::BitwiseXor,
                right: Box::new(rhs),
            }),
            span,
            ty: Default::default(),
        };
    }
    Ok(expr)
}

fn parse_bitwise_or(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let mut expr = parse_bitwise_xor(cursor)?;
    while let Some(token) = cursor.current() {
        if !matches!(token.kind, Token::BitwiseOr) {
            break;
        }
        cursor.bump();
        let rhs = parse_bitwise_xor(cursor)?;
        let span = expr.span.extend_to(&rhs.span);
        expr = ast::Expression {
            kind: Box::new(ast::ExpressionKind::Binary {
                left: Box::new(expr),
                operator: ast::BinaryOperator::BitwiseOr,
                right: Box::new(rhs),
            }),
            span,
            ty: Default::default(),
        };
    }
    Ok(expr)
}

fn parse_logical_and(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let mut expr = parse_bitwise_or(cursor)?;
    while let Some(token) = cursor.current() {
        if !matches!(token.kind, Token::And) {
            break;
        }
        cursor.bump();
        let rhs = parse_bitwise_or(cursor)?;
        let span = expr.span.extend_to(&rhs.span);
        expr = ast::Expression {
            kind: Box::new(ast::ExpressionKind::Binary {
                left: Box::new(expr),
                operator: ast::BinaryOperator::LogicalAnd,
                right: Box::new(rhs),
            }),
            span,
            ty: Default::default(),
        };
    }
    Ok(expr)
}

fn parse_logical_or(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let mut expr = parse_logical_and(cursor)?;
    while let Some(token) = cursor.current() {
        if !matches!(token.kind, Token::Or) {
            break;
        }
        cursor.bump();
        let rhs = parse_logical_and(cursor)?;
        let span = expr.span.extend_to(&rhs.span);
        expr = ast::Expression {
            kind: Box::new(ast::ExpressionKind::Binary {
                left: Box::new(expr),
                operator: ast::BinaryOperator::LogicalOr,
                right: Box::new(rhs),
            }),
            span,
            ty: Default::default(),
        };
    }
    Ok(expr)
}

const MAX_EXPRESSION_DEPTH: usize = 16;

fn parse_assignment(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    if cursor.expression_depth >= MAX_EXPRESSION_DEPTH {
        return Err(ParseError::InvalidSyntax {
            message: format!("expression nesting exceeds maximum depth ({MAX_EXPRESSION_DEPTH})"),
            span: cursor.current().map(|token| token.span).unwrap_or_default(),
        });
    }
    cursor.expression_depth += 1;
    let result = parse_assignment_inner(cursor);
    cursor.expression_depth -= 1;
    result
}

fn parse_assignment_inner(cursor: &mut ExprCursor<'_>) -> Result<ast::Expression, ParseError> {
    let lhs = parse_logical_or(cursor)?;

    // Ternary / Unwrap-or:
    //   - `cond ? then : else` (Ternary: value-producing branch)
    //   - `value ? fallback`   (Unwrap-or: unwrap Optional, Result, or pointer)
    if matches!(cursor.current().map(|t| &t.kind), Some(Token::Question)) {
        cursor.bump();
        let then_or_fallback = parse_assignment(cursor)?;
        if matches!(cursor.current().map(|t| &t.kind), Some(Token::Colon)) {
            cursor.bump();
            let else_expr = parse_assignment(cursor)?;
            let span = lhs.span.extend_to(&else_expr.span);
            return Ok(ast::Expression {
                kind: Box::new(ast::ExpressionKind::Ternary {
                    condition: Box::new(lhs),
                    then_expr: Box::new(then_or_fallback),
                    else_expr: Box::new(else_expr),
                }),
                span,
                ty: Default::default(),
            });
        } else {
            let span = lhs.span.extend_to(&then_or_fallback.span);
            return Ok(ast::Expression {
                kind: Box::new(ast::ExpressionKind::UnwrapOr {
                    value: Box::new(lhs),
                    fallback: Box::new(then_or_fallback),
                }),
                span,
                ty: Default::default(),
            });
        }
    }

    let Some(token) = cursor.current() else {
        return Ok(lhs);
    };

    let operator = match token.kind {
        Token::Assign => Some(ast::BinaryOperator::Assign),
        Token::PlusAssign => Some(ast::BinaryOperator::AddAssign),
        Token::MinusAssign => Some(ast::BinaryOperator::SubtractAssign),
        Token::StarAssign => Some(ast::BinaryOperator::MultiplyAssign),
        Token::SlashAssign => Some(ast::BinaryOperator::DivideAssign),
        Token::PercentAssign => Some(ast::BinaryOperator::ModuloAssign),
        Token::BitwiseAndAssign => Some(ast::BinaryOperator::BitwiseAndAssign),
        Token::BitwiseOrAssign => Some(ast::BinaryOperator::BitwiseOrAssign),
        Token::BitwiseXorAssign => Some(ast::BinaryOperator::BitwiseXorAssign),
        Token::LeftShiftAssign => Some(ast::BinaryOperator::LeftShiftAssign),
        Token::RightShiftAssign => Some(ast::BinaryOperator::RightShiftAssign),
        _ => None,
    };

    let operator = if let Some(op) = operator {
        cursor.bump();
        op
    } else if cursor.pos + 2 < cursor.end
        && matches!(cursor.tokens[cursor.pos].kind, Token::Less)
        && matches!(cursor.tokens[cursor.pos + 1].kind, Token::Less)
        && matches!(cursor.tokens[cursor.pos + 2].kind, Token::Assign)
    {
        cursor.bump();
        cursor.bump();
        cursor.bump();
        ast::BinaryOperator::LeftShiftAssign
    } else if cursor.pos + 2 < cursor.end
        && matches!(cursor.tokens[cursor.pos].kind, Token::Greater)
        && matches!(cursor.tokens[cursor.pos + 1].kind, Token::Greater)
        && matches!(cursor.tokens[cursor.pos + 2].kind, Token::Assign)
    {
        cursor.bump();
        cursor.bump();
        cursor.bump();
        ast::BinaryOperator::RightShiftAssign
    } else {
        return Ok(lhs);
    };
    let rhs = parse_assignment(cursor)?;
    let span = lhs.span.extend_to(&rhs.span);
    Ok(ast::Expression {
        kind: Box::new(ast::ExpressionKind::Binary {
            left: Box::new(lhs),
            operator,
            right: Box::new(rhs),
        }),
        span,
        ty: Default::default(),
    })
}

/// Parse the token range `[start, end)` as an expression.
///
/// `block_parser` lets the caller (PRT parser) supply a function that parses
/// a `{ ... }` block of statements, which the expression parser needs when a
/// match arm body is a block.  Pass `None` for legacy callers.
pub(crate) fn parse_expression(
    tokens: &[LexToken],
    start: usize,
    end: usize,
    block_parser: BlockParser<'_>,
) -> Result<ast::Expression, ParseError> {
    let mut cursor = ExprCursor {
        tokens,
        pos: start,
        end,
        expression_depth: 0,
        block_parser,
        tuple_binds: Vec::new(),
    };
    let expr = parse_assignment(&mut cursor)?;
    if cursor.pos != end {
        let span = cursor
            .current()
            .map(|t| t.span)
            .unwrap_or_else(|| expr.span);
        return Err(ParseError::InvalidSyntax {
            message: "unsupported expression form in bootstrap parser".to_string(),
            span,
        });
    }
    Ok(expr)
}
