//! Parsing for tools that must read a file while it is being edited.
//!
//! [`parse_ag`](super::parse_ag) lowers nothing when a file has a syntax
//! error, because codegen must never see a truncated program. An editor needs
//! every declaration it can still get, so this parser drops the smallest
//! statement or item around each error and keeps the rest. It never invents
//! code: each node it returns covers source text as written.

use crate::lexer::{self, LexError, LexErrorCompat, LexToken, Token, lex_as_written, lex_with_source};
use crate::parser::ast::{CommentItem, Program};
use crate::parser::prt_parser::PRT_Parser;

/// Statements dropped from one item before the whole item is.
const MAX_DROPPED_STATEMENTS: usize = 16;

/// Parses `source` with every item that can be read. Spans and byte offsets
/// match `source`. Reports no errors; `parse_ag` does.
pub fn parse_recovering(source: &str, file: u32) -> Program {
    let mut comments = Vec::new();
    let tokens: Vec<LexToken> = lex_recovering(source, file, lex_with_source)
        .into_iter()
        .filter(|token| match &token.kind {
            Token::Comment { kind, text } => {
                comments.push(CommentItem {
                    kind: *kind,
                    text: text.clone(),
                    span: token.span,
                });
                false
            }
            Token::Eof => false,
            _ => true,
        })
        .collect();

    let mut parser = PRT_Parser::new(None);
    if let Ok(mut program) = parser.parse_program(&tokens) {
        program.comments = comments;
        return program;
    }
    // Items name types declared later in the file.
    parser.seed_known_types_from_tokens(&tokens);
    let mut program = Program {
        attributes: Vec::new(),
        items: Vec::new(),
        comments,
        span: tokens.last().map(|token| token.span).unwrap_or_default(),
    };
    for item in split_items(&tokens) {
        let mut item = item.to_vec();
        for _ in 0..MAX_DROPPED_STATEMENTS {
            let around = mismatched(&item).and_then(|at| statement_around(&item, at));
            let Some((start, end)) = around else { break };
            item.drain(start..end);
        }
        let mut item = close(&item);
        for _ in 0..MAX_DROPPED_STATEMENTS {
            match parser.parse_program(&item) {
                Ok(parsed) => {
                    program.attributes.extend(parsed.attributes);
                    program.items.extend(parsed.items);
                    break;
                }
                Err(error) => {
                    let at = error.span().start;
                    let Some((start, end)) = statement_around(&item, at) else {
                        break;
                    };
                    item.drain(start..end);
                }
            }
        }
    }
    program
}

/// Every token `source` spells, comments included, past lexical errors.
pub fn source_tokens(source: &str) -> Vec<LexToken> {
    let mut tokens = lex_recovering(source, 0, lex_as_written);
    tokens.retain(|token| token.kind != Token::Eof);
    tokens
}

type Lex = fn(&str, u32) -> Result<Vec<LexToken>, Vec<LexErrorCompat>>;

/// Lexes `source`, blanking the rest of the line at each lexical error. A
/// blank keeps every later byte offset.
fn lex_recovering(source: &str, file: u32, lex: Lex) -> Vec<LexToken> {
    let mut text = source.to_string();
    loop {
        let errors = match lex(&text, file) {
            Ok(tokens) => return tokens,
            Err(errors) => errors,
        };
        let Some(error) = errors.first() else {
            return Vec::new();
        };
        // The span of an unterminated literal runs to the end of the file.
        let start = match &error.kind {
            LexError::UnexpectedEof { span } | LexError::InvalidString { span, .. } => span.0,
            _ => error.span.start,
        };
        let start = floor_char_boundary(&text, start.min(text.len()));
        let end = text[start..]
            .find('\n')
            .map_or(text.len(), |newline| start + newline);
        if text[start..end].trim().is_empty() {
            return Vec::new();
        }
        text.replace_range(start..end, &" ".repeat(end - start));
    }
}

fn floor_char_boundary(text: &str, mut offset: usize) -> usize {
    while !text.is_char_boundary(offset) {
        offset -= 1;
    }
    offset
}

/// The bracket that `closer` closes.
fn opener(closer: &Token) -> Option<Token> {
    match closer {
        Token::RightParen => Some(Token::LeftParen),
        Token::RightBracket => Some(Token::LeftBracket),
        Token::RightBrace => Some(Token::LeftBrace),
        _ => None,
    }
}

/// The offset of the first closing bracket of another kind than the open one.
fn mismatched(tokens: &[LexToken]) -> Option<usize> {
    let mut open = Vec::new();
    for token in tokens {
        if matches!(token.kind, Token::LeftBrace | Token::LeftParen | Token::LeftBracket) {
            open.push(&token.kind);
        } else if let Some(opener) = opener(&token.kind)
            && open.pop().is_some_and(|kind| *kind != opener)
        {
            return Some(token.span.start);
        }
    }
    None
}

/// Closes the brackets an unfinished item left open. The new tokens are empty
/// and stand at the end of the item.
fn close(item: &[LexToken]) -> Vec<LexToken> {
    let mut open = Vec::new();
    for token in item {
        match token.kind {
            Token::LeftBrace | Token::LeftParen | Token::LeftBracket => open.push(&token.kind),
            Token::RightBrace | Token::RightParen | Token::RightBracket => {
                open.pop();
            }
            _ => {}
        }
    }
    let mut closed = item.to_vec();
    if open.is_empty() {
        return closed;
    }
    let written = item[item.len() - 1].span;
    // `f(a, ` reads as `f(a)`.
    while closed.last().is_some_and(|token| matches!(token.kind, Token::Comma | Token::Dot)) {
        closed.pop();
    }
    let Some(last) = closed.last().cloned() else {
        return closed;
    };
    let mut push = |kind: Token| {
        let end = lexer::Span {
            start: written.end,
            start_line: written.end_line,
            start_col: written.end_col,
            ..written
        };
        closed.push(LexToken { kind, span: end, text: String::new() });
    };
    // A lambda without a body yet.
    if last.kind == Token::FatArrow {
        push(Token::LeftBrace);
        push(Token::RightBrace);
    }
    let mut is_statement = !matches!(last.kind, Token::Semicolon | Token::LeftBrace | Token::RightBrace);
    for kind in open.iter().rev() {
        match kind {
            Token::LeftBrace => {
                if is_statement {
                    push(Token::Semicolon);
                }
                push(Token::RightBrace);
                is_statement = false;
            }
            Token::LeftParen => {
                push(Token::RightParen);
                is_statement = true;
            }
            _ => {
                push(Token::RightBracket);
                is_statement = true;
            }
        }
    }
    closed
}

/// Splits tokens into top-level items. A token in the first column starts an
/// item even inside an unclosed brace, so one missing `}` costs one item.
fn split_items(tokens: &[LexToken]) -> Vec<&[LexToken]> {
    let mut items = Vec::new();
    let mut start = 0;
    let mut depth = 0usize;
    for (index, token) in tokens.iter().enumerate() {
        let unclosed_item_ends = depth > 0
            && index > start
            && token.span.start_col == 1
            && !matches!(token.kind, Token::RightBrace | Token::RightParen | Token::RightBracket);
        if unclosed_item_ends {
            items.push(&tokens[start..index]);
            start = index;
            depth = 0;
        }
        match token.kind {
            Token::LeftBrace | Token::LeftParen | Token::LeftBracket => depth += 1,
            Token::RightParen | Token::RightBracket => depth = depth.saturating_sub(1),
            Token::RightBrace => {
                depth = depth.saturating_sub(1);
                let continues = matches!(
                    tokens.get(index + 1).map(|next| &next.kind),
                    Some(Token::Else | Token::Semicolon)
                );
                if depth == 0 && !continues {
                    items.push(&tokens[start..=index]);
                    start = index + 1;
                }
            }
            Token::Semicolon if depth == 0 => {
                items.push(&tokens[start..=index]);
                start = index + 1;
            }
            _ => {}
        }
    }
    if start < tokens.len() {
        items.push(&tokens[start..]);
    }
    items
}

/// The token range of the innermost statement around byte offset `at`, or
/// `None` when the offset is not inside a block.
fn statement_around(tokens: &[LexToken], at: usize) -> Option<(usize, usize)> {
    let error = tokens
        .iter()
        .position(|token| token.span.end > at)
        .unwrap_or(tokens.len().checked_sub(1)?);
    let mut depth = 0usize;
    let mut start = None;
    for index in (0..error).rev() {
        match tokens[index].kind {
            // `if (c) { .. }` on the lines before is its own statement.
            Token::RightBrace
                if depth == 0 && tokens[index + 1].span.start_line > tokens[index].span.end_line =>
            {
                start = Some(index + 1);
                break;
            }
            Token::RightBrace | Token::RightParen | Token::RightBracket => depth += 1,
            // A literal's brace opens no block.
            Token::LeftBrace
                if index > 0
                    && matches!(
                        tokens[index - 1].kind,
                        Token::LeftParen | Token::LeftBracket | Token::Comma | Token::Assign
                    ) =>
            {
                depth = depth.saturating_sub(1);
            }
            Token::LeftBrace | Token::Semicolon if depth == 0 => {
                start = Some(index + 1);
                break;
            }
            Token::LeftBrace | Token::LeftParen | Token::LeftBracket => {
                depth = depth.saturating_sub(1);
            }
            _ => {}
        }
    }
    let start = start?;
    let mut open: Vec<&Token> = Vec::new();
    for (index, token) in tokens.iter().enumerate().skip(start) {
        match token.kind {
            Token::LeftBrace | Token::LeftParen | Token::LeftBracket => {
                open.push(&token.kind);
                continue;
            }
            // No parentheses but those of `for (..; ..)` hold a semicolon.
            Token::Semicolon
                if index >= error
                    && !open.contains(&&Token::LeftBrace)
                    && (open.is_empty() || tokens[start].kind != Token::For) =>
            {
                return Some((start, index + 1));
            }
            _ => {}
        }
        let Some(opener) = opener(&token.kind) else { continue };
        // `f([1)`: the parenthesis closes the bracket too.
        match open.iter().rposition(|kind| **kind == opener) {
            Some(matching) => open.truncate(matching),
            // The brace that closes the enclosing block ends the statement.
            None if token.kind == Token::RightBrace => {
                return (index > start).then_some((start, index));
            }
            // `{1]`: one is written for the other.
            None => {
                open.pop();
            }
        }
        if token.kind == Token::RightBrace && open.is_empty() && index >= error {
            return Some((start, index + 1));
        }
    }
    (tokens.len() > start).then_some((start, tokens.len()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::ast::{ItemKind, StatementKind};

    fn functions(source: &str) -> Vec<(String, usize)> {
        parse_recovering(source, 0)
            .items
            .iter()
            .filter_map(|item| match &item.kind {
                ItemKind::Function(function) => {
                    Some((function.name.name.clone(), function.body.statements.len()))
                }
                _ => None,
            })
            .collect()
    }

    #[test]
    fn a_broken_statement_costs_only_itself() {
        let source = "i32 a() {\n    i32 x = 1;\n    x.;\n    return x;\n}\ni32 b() { return 2; }\n";
        assert_eq!(functions(source), [("a".to_string(), 2), ("b".to_string(), 1)]);
    }

    #[test]
    fn a_mismatched_bracket_costs_only_its_statement() {
        assert_eq!(functions("i32 a() { f([1), 9; return 1; }"), [("a".to_string(), 1)]);
        assert_eq!(functions("i32 a() { f({1], g(2); return 1; }"), [("a".to_string(), 1)]);
        let source = "i32 g(i32 x) { return x; }\ni32 a() { g({1], g(2); return g(3); }\n";
        let program = parse_recovering(source, 0);
        let Some(ItemKind::Function(a)) = program.items.last().map(|item| &item.kind) else {
            panic!("no function");
        };
        assert!(matches!(a.body.statements[0].kind, StatementKind::Return(_)));
    }

    #[test]
    fn an_unclosed_block_keeps_the_items_after_it() {
        let source = "i32 a() {\n    if (true) {\n    return 1;\n\ni32 b() { return 2; }\n";
        assert!(functions(source).iter().any(|(name, _)| name == "b"));
    }

    #[test]
    fn an_unfinished_call_keeps_what_is_written() {
        assert_eq!(functions("i32 a() { i32 x = 1; return add(x, "), [("a".to_string(), 2)]);
        assert_eq!(functions("i32 a() { let f = (i32 x) =>"), [("a".to_string(), 1)]);
    }

    #[test]
    fn an_unterminated_string_keeps_the_items_around_it() {
        let source = "i32 a() { return 1; }\nvoid s() {\n    str t = \"open;\n}\ni32 b() { return 2; }\n";
        let names: Vec<String> = functions(source).into_iter().map(|(name, _)| name).collect();
        assert!(names.contains(&"a".to_string()) && names.contains(&"b".to_string()), "{names:?}");
    }

    #[test]
    fn spans_match_the_source() {
        let source = "void f() {\n    broken broken;;;(\n}\nvoid g() { i32 value = 3; }\n";
        let program = parse_recovering(source, 0);
        let ItemKind::Function(g) = &program.items.last().unwrap().kind else {
            panic!("no function");
        };
        assert_eq!(&source[g.name.span.start..g.name.span.end], "g");
        assert!(matches!(g.body.statements[0].kind, StatementKind::Let(_)));
    }
}
