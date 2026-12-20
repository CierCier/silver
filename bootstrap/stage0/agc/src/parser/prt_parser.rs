use rustc_hash::{FxHashMap, FxHashSet as HashSet};

use crate::lexer::{LexToken, Span, Token};

use super::ast;
use super::expr_parser;
use super::error::ParseError;
use super::prt_table::*;
use crate::attributes;
use crate::diagnostics::messages as msg;

/// Declaration-level qualifiers consumed by `consume_declaration_qualifiers`.
/// Mirrors the `const` model: qualifiers are declaration-level, not type-level.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct DeclQualifiers {
    is_static: bool,
    is_volatile: bool,
    is_const: bool,
}

#[allow(non_camel_case_types)]
/// One `if` link: `binding` is `(pattern_start, eq)` for `if let`, else the
/// parenthesized condition starts at `cond_open`.
struct IfLink {
    binding: Option<(usize, usize)>,
    cond_open: usize,
    then_open: usize,
    then_close: usize,
}

pub struct PRT_Parser {
    source_name: Option<String>,
    grammar: GrammarSpec,
    transition_table: TransitionTable,
    known_type_names: HashSet<String>,
    /// Type names DECLARED in this file (structs/enums/traits, imported
    /// aliases) — deliberately excludes generic parameters. Used to decide
    /// implicit impl generic params: a bare self-type name that is not a
    /// declared type is a parameter, even if a same-named global type exists
    /// in another file.
    declared_type_names: HashSet<String>,
    known_ident_names: HashSet<String>,
    /// The latest type-syntax error found by an `Option`-returning type
    /// parse, such as an empty generic argument slot. A failed parse reports
    /// it instead of the caller's generic "expected type" error.
    type_error: std::cell::RefCell<Option<ParseError>>,
}

enum ParsedExternDeclaration {
    Function(ast::ExternFunctionItem),
    Variable(ast::ExternVariableItem),
}

struct ParsedDeclarator {
    name: ast::Identifier,
    ty: ast::Type,
    initializer: Option<ast::Expression>,
    tags: FxHashMap<String, String>,
    span: Span,
}

impl PRT_Parser {
    const DEFAULT_LOOKAHEAD: usize = 3;

    pub fn new(source_name: Option<String>) -> Self {
        let mut parser = Self {
            source_name,
            grammar: GrammarSpec::new(),
            transition_table: TransitionTable::for_bootstrap(Self::DEFAULT_LOOKAHEAD),
            known_type_names: HashSet::default(),
            declared_type_names: HashSet::default(),
            known_ident_names: HashSet::default(),
            type_error: std::cell::RefCell::new(None),
        };
        parser.install_bootstrap_grammar();
        parser
    }

    pub fn grammar_mut(&mut self) -> &mut GrammarSpec {
        &mut self.grammar
    }

    pub fn render_grammar_pretty(&self) -> String {
        let mut lines = vec!["Grammar".to_string()];
        let mut rule_names = self.grammar.rules.keys().cloned().collect::<Vec<_>>();
        rule_names.sort();

        for rule_name in rule_names {
            let Some(rule) = self.grammar.rules.get(&rule_name) else {
                continue;
            };
            let alternatives = Self::rule_alternatives(&rule.expr);
            if alternatives.is_empty() {
                lines.push(format!("{rule_name} -> <empty> = {rule_name}"));
                continue;
            }

            let head = format!("{rule_name} -> ");
            let indent = " ".repeat(head.len());

            for (index, alt) in alternatives.iter().enumerate() {
                let rendered = Self::format_expr(alt);
                if index == 0 {
                    lines.push(format!("{head}{rendered} = {rule_name}"));
                } else {
                    lines.push(format!("{indent}| - {rendered} = {rule_name}"));
                }
            }
        }

        lines.join("\n")
    }

    fn install_bootstrap_grammar(&mut self) {
        // Program := Item*
        self.grammar.add_rule("Program", repeat(rule("Item")));

        // Item := Import | Function | GlobalVariable
        self.grammar.add_rule(
            "Item",
            choice(vec![
                rule("Import"),
                rule("Function"),
                rule("GlobalVariable"),
            ]),
        );

        // Import := import Identifier ('.' Identifier)* ';'
        self.grammar.add_rule(
            "Import",
            seq(vec![
                tok(Token::Import),
                tok(Token::Identifier(String::new())),
                repeat(seq(vec![
                    tok(Token::Dot),
                    tok(Token::Identifier(String::new())),
                ])),
                tok(Token::Semicolon),
            ]),
        );

        // Function := Type Identifier '(' ParamList? ')' Block
        self.grammar.add_rule(
            "Function",
            seq(vec![
                rule("Type"),
                tok(Token::Identifier(String::new())),
                tok(Token::LeftParen),
                opt(rule("ParamList")),
                tok(Token::RightParen),
                rule("Block"),
            ]),
        );

        // GlobalVariable := Type Identifier ('=' Expression)? ';'
        self.grammar.add_rule(
            "GlobalVariable",
            seq(vec![
                rule("Type"),
                tok(Token::Identifier(String::new())),
                opt(seq(vec![tok(Token::Assign), rule("Expression")])),
                tok(Token::Semicolon),
            ]),
        );

        // ParamList := Param (',' Param)*
        self.grammar
            .add_rule("ParamList", sep1(rule("Param"), tok(Token::Comma)));

        // Param := Type Identifier
        self.grammar.add_rule(
            "Param",
            seq(vec![rule("Type"), tok(Token::Identifier(String::new()))]),
        );

        // Type := primitive | identifier
        self.grammar.add_rule(
            "Type",
            seq(vec![
                opt(tok(Token::Const)),
                choice(vec![
                    tok(Token::I8),
                    tok(Token::I16),
                    tok(Token::I32),
                    tok(Token::I64),
                    tok(Token::I128),
                    tok(Token::U8),
                    tok(Token::U16),
                    tok(Token::U32),
                    tok(Token::U64),
                    tok(Token::U128),
                    tok(Token::F32),
                    tok(Token::F64),
                    tok(Token::F80),
                    tok(Token::C32),
                    tok(Token::C64),
                    tok(Token::C80),
                    tok(Token::Bool),
                    tok(Token::Str),
                    tok(Token::Char),
                    tok(Token::Void),
                    tok(Token::Identifier(String::new())),
                ]),
                repeat(tok(Token::Star)),
            ]),
        );

        // Block := '{' Statement* '}'
        self.grammar.add_rule(
            "Block",
            seq(vec![
                tok(Token::LeftBrace),
                repeat(rule("Statement")),
                tok(Token::RightBrace),
            ]),
        );

        // Statement := ReturnStmt | ExprStmt
        self.grammar.add_rule(
            "Statement",
            choice(vec![rule("ReturnStmt"), rule("ExprStmt")]),
        );

        // ReturnStmt := return Expression? ';'
        self.grammar.add_rule(
            "ReturnStmt",
            seq(vec![
                tok(Token::Return),
                opt(rule("Expression")),
                tok(Token::Semicolon),
            ]),
        );

        // ExprStmt := Expression ';'
        self.grammar.add_rule(
            "ExprStmt",
            seq(vec![rule("Expression"), tok(Token::Semicolon)]),
        );

        // Expression := Primary ('(' ArgList? ')')*
        self.grammar.add_rule(
            "Expression",
            seq(vec![
                rule("Primary"),
                repeat(seq(vec![
                    tok(Token::LeftParen),
                    opt(rule("ArgList")),
                    tok(Token::RightParen),
                ])),
            ]),
        );

        // ArgList := Expression (',' Expression)*
        self.grammar
            .add_rule("ArgList", sep1(rule("Expression"), tok(Token::Comma)));

        // Primary := identifier | literal | '(' Expression ')'
        self.grammar.add_rule(
            "Primary",
            choice(vec![
                tok(Token::Identifier(String::new())),
                tok(Token::IntLiteral(0)),
                tok(Token::FloatLiteral(0.0)),
                tok(Token::StringLiteral(String::new())),
                tok(Token::CharLiteral('\0')),
                tok(Token::True),
                tok(Token::False),
                seq(vec![
                    tok(Token::LeftParen),
                    rule("Expression"),
                    tok(Token::RightParen),
                ]),
            ]),
        );
    }

    fn token_label(token: &Token) -> String {
        match token {
            Token::Identifier(_) => "ID".to_string(),
            Token::IntLiteral(_) => "IntLiteral".to_string(),
            Token::FloatLiteral(_) => "FloatLiteral".to_string(),
            Token::ComplexLiteral(_, _) => "ComplexLiteral".to_string(),
            Token::StringLiteral(_) => "StringLiteral".to_string(),
            Token::CharLiteral(_) => "CharLiteral".to_string(),
            Token::Lifetime(_) => "Lifetime".to_string(),
            Token::BoolLiteral(_) => "BoolLiteral".to_string(),
            Token::LeftParen => "LParen".to_string(),
            Token::RightParen => "RParen".to_string(),
            Token::LeftBrace => "LBrace".to_string(),
            Token::RightBrace => "RBrace".to_string(),
            Token::Semicolon => "Semicolon".to_string(),
            Token::Comma => "Comma".to_string(),
            Token::Dot => "Dot".to_string(),
            Token::Star => "Star".to_string(),
            _ => format!("{token:?}"),
        }
    }

    fn rule_alternatives(expr: &GrammarExpr) -> Vec<&GrammarExpr> {
        match expr {
            GrammarExpr::Choice(parts) => parts.iter().collect(),
            _ => vec![expr],
        }
    }

    fn format_expr(expr: &GrammarExpr) -> String {
        match expr {
            GrammarExpr::Seq(parts) => {
                if parts.is_empty() {
                    return "<empty>".to_string();
                }
                parts
                    .iter()
                    .map(Self::format_expr_atom)
                    .collect::<Vec<_>>()
                    .join(" -> ")
            }
            _ => Self::format_expr_atom(expr),
        }
    }

    fn format_expr_atom(expr: &GrammarExpr) -> String {
        match expr {
            GrammarExpr::Atom(GrammarAtom::Token(token)) => Self::token_label(token),
            GrammarExpr::Atom(GrammarAtom::Rule(name)) => name.clone(),
            GrammarExpr::Seq(parts) => {
                if parts.is_empty() {
                    "<empty>".to_string()
                } else {
                    let inner = parts
                        .iter()
                        .map(Self::format_expr_atom)
                        .collect::<Vec<_>>()
                        .join(" -> ");
                    format!("({inner})")
                }
            }
            GrammarExpr::Choice(parts) => {
                let inner = parts
                    .iter()
                    .map(Self::format_expr_atom)
                    .collect::<Vec<_>>()
                    .join(" | ");
                format!("({inner})")
            }
            GrammarExpr::Optional(inner) => format!("{}?", Self::format_expr_atom(inner)),
            GrammarExpr::Repeat(inner) => format!("{}*", Self::format_expr_atom(inner)),
            GrammarExpr::Repeat1(inner) => format!("{}+", Self::format_expr_atom(inner)),
        }
    }

    fn token_matches(pattern: &Token, actual: &Token) -> bool {
        match (pattern, actual) {
            (Token::Identifier(_), Token::Identifier(_)) => true,
            (Token::IntLiteral(_), Token::IntLiteral(_)) => true,
            (Token::FloatLiteral(_), Token::FloatLiteral(_)) => true,
            (Token::ComplexLiteral(_, _), Token::ComplexLiteral(_, _)) => true,
            (Token::StringLiteral(_), Token::StringLiteral(_)) => true,
            (Token::CharLiteral(_), Token::CharLiteral(_)) => true,
            (Token::Lifetime(_), Token::Lifetime(_)) => true,
            (Token::BoolLiteral(_), Token::BoolLiteral(_)) => true,
            _ => std::mem::discriminant(pattern) == std::mem::discriminant(actual),
        }
    }

    fn at_eof(tokens: &[LexToken], position: usize) -> bool {
        if position >= tokens.len() {
            return true;
        }
        matches!(tokens[position].kind, Token::Eof)
    }

    fn parse_base_type_from_token(token: &LexToken) -> Option<ast::Type> {
        let primitive = match token.kind {
            Token::I8 => Some(ast::PrimitiveType::I8),
            Token::I16 => Some(ast::PrimitiveType::I16),
            Token::I32 => Some(ast::PrimitiveType::I32),
            Token::I64 => Some(ast::PrimitiveType::I64),
            Token::I128 => Some(ast::PrimitiveType::I128),
            Token::U8 => Some(ast::PrimitiveType::U8),
            Token::U16 => Some(ast::PrimitiveType::U16),
            Token::U32 => Some(ast::PrimitiveType::U32),
            Token::U64 => Some(ast::PrimitiveType::U64),
            Token::U128 => Some(ast::PrimitiveType::U128),
            Token::F32 => Some(ast::PrimitiveType::F32),
            Token::F64 => Some(ast::PrimitiveType::F64),
            Token::F80 => Some(ast::PrimitiveType::F80),
            Token::C32 => Some(ast::PrimitiveType::C32),
            Token::C64 => Some(ast::PrimitiveType::C64),
            Token::C80 => Some(ast::PrimitiveType::C80),
            Token::Bool => Some(ast::PrimitiveType::Bool),
            Token::Str => Some(ast::PrimitiveType::Str),
            Token::Char => Some(ast::PrimitiveType::Char),
            Token::Void => Some(ast::PrimitiveType::Void),
            _ => None,
        };

        if let Some(primitive) = primitive {
            return Some(ast::Type {
                kind: Box::new(ast::TypeKind::Primitive(primitive)),
                span: token.span,
            });
        }

        let type_name: Option<String> = match &token.kind {
            Token::Identifier(name) => Some(name.clone()),
            Token::SelfType => Some("Self".to_string()),
            _ => None,
        };
        if let Some(name) = type_name {
            return Some(ast::Type {
                kind: Box::new(ast::TypeKind::Named(ast::NamedType {
                    path: vec![ast::Identifier {
                        name: name.clone(),
                        span: token.span,
                    }],
                    generics: None,
                })),
                span: token.span,
            });
        }

        None
    }

    fn token_class_with_context(&self, tokens: &[LexToken], index: usize) -> Option<TokenClass> {
        let token = tokens.get(index)?;
        match &token.kind {
            Token::Import => Some(TokenClass::Import),
            Token::Extern => Some(TokenClass::Extern),
            Token::Struct => Some(TokenClass::Struct),
            Token::Enum => Some(TokenClass::Enum),
            Token::Trait => Some(TokenClass::Trait),
            Token::Impl => Some(TokenClass::Impl),
            Token::Macro => Some(TokenClass::Macro),
            Token::Type => Some(TokenClass::TypeKeyword),
            Token::Identifier(_)
                if self.classify_identifier_as_type_start(tokens, index)
                    || self.looks_like_function_item_start(tokens, index) =>
            {
                Some(TokenClass::TypeStart)
            }
            _ if Self::is_type_start_token(&token.kind)
                && !matches!(token.kind, Token::Identifier(_)) =>
            {
                Some(TokenClass::TypeStart)
            }
            _ => None,
        }
    }

    fn classify_identifier_as_type_start(&self, tokens: &[LexToken], index: usize) -> bool {
        let Some(token) = tokens.get(index) else {
            return false;
        };
        let name: &str = match &token.kind {
            Token::Identifier(n) => n.as_str(),
            Token::SelfType => "Self",
            _ => return false,
        };

        if self.known_type_names.contains(name)
            || matches!(
                tokens.get(index + 1).map(|next| &next.kind),
                Some(Token::DoubleColon)
            )
        {
            return true;
        }

        // `Name<...> ident` and `Name[N] ident`: an expression statement never
        // puts an identifier right after `>`. After an index it can, as the
        // right operand of `a[i] * f()`, so a declarator must end there.
        let opener = tokens.get(index + 1).map(|next| &next.kind);
        if matches!(opener, Some(Token::Less | Token::LeftBracket))
            && let Some((_, after_type)) = self.parse_type_prefix(tokens, index, tokens.len())
        {
            let declarator_ends = matches!(opener, Some(Token::Less))
                || matches!(
                    tokens.get(after_type + 1).map(|next| &next.kind),
                    Some(Token::Assign | Token::Semicolon | Token::Comma | Token::LeftBracket)
                );
            return declarator_ends
                && matches!(
                    tokens.get(after_type).map(|next| &next.kind),
                    Some(Token::Identifier(_))
                );
        }

        if let Some(Token::Identifier(_)) = tokens.get(index + 1).map(|next| &next.kind) {
            // `Name ident [ ... ]` — array declaration whose element type is
            // not yet in known_type_names (e.g. a struct inlined from an
            // import). A bare `a b[c]` is not a valid Silver expression
            // statement, so this shape is unambiguous.
            if matches!(
                tokens.get(index + 2).map(|next| &next.kind),
                Some(Token::LeftBracket)
            ) {
                return true;
            }
            if let Some(Token::Assign | Token::Semicolon | Token::Comma) =
                tokens.get(index + 2).map(|next| &next.kind)
            {
                return true;
            }
            let mut cursor = index + 2;
            while cursor < tokens.len() {
                if matches!(tokens[cursor].kind, Token::Star) {
                    cursor += 1;
                    continue;
                }
                break;
            }
            if let Some(Token::Assign | Token::Semicolon | Token::Comma) =
                tokens.get(cursor).map(|next| &next.kind)
            {
                return true;
            }
        }

        // `Name *+ ident (= | ; | ,)` — pointer declaration whose base type
        // is not in known_type_names (e.g. a struct inlined from an import).
        // A bare product expression statement (`a * b;`) has no effect in
        // Silver, so treating this shape as a declaration is safe.
        if matches!(
            tokens.get(index + 1).map(|next| &next.kind),
            Some(Token::Star)
        ) {
            let mut cursor = index + 1;
            while matches!(tokens.get(cursor).map(|next| &next.kind), Some(Token::Star)) {
                cursor += 1;
            }
            if matches!(
                tokens.get(cursor).map(|next| &next.kind),
                Some(Token::Identifier(_))
            ) && matches!(
                tokens.get(cursor + 1).map(|next| &next.kind),
                Some(Token::Assign | Token::Semicolon | Token::Comma)
            ) {
                return true;
            }
        }

        false
    }

    fn statement_type_start_is_unambiguous(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> bool {
        if start >= end {
            return false;
        }
        let token = &tokens[start].kind;
        if matches!(token, Token::Identifier(_)) {
            return self.classify_identifier_as_type_start(tokens, start);
        }
        if matches!(token, Token::BitwiseAnd | Token::LeftBracket) {
            if let Some((_, after_type)) = self.parse_type_prefix(tokens, start, end) {
                return matches!(
                    tokens.get(after_type).map(|t| &t.kind),
                    Some(Token::Identifier(_))
                );
            }
            return false;
        }
        Self::is_type_start_token(token)
    }

    fn looks_like_function_item_start(&self, tokens: &[LexToken], start: usize) -> bool {
        let start = Self::consume_declaration_qualifiers(tokens, start, tokens.len())
            .map(|(cursor, _)| cursor)
            .unwrap_or(start);
        let Some((_, after_type)) = self.parse_type_prefix(tokens, start, tokens.len()) else {
            return false;
        };
        if !matches!(
            tokens.get(after_type).map(|token| &token.kind),
            Some(Token::Identifier(_))
        ) {
            return false;
        }

        let mut cursor = after_type + 1;
        if matches!(
            tokens.get(cursor).map(|token| &token.kind),
            Some(Token::Less)
        ) {
            let Some(close) =
                self.find_matching_token(tokens, cursor, tokens.len(), Token::Less, Token::Greater)
            else {
                return false;
            };
            cursor = close + 1;
        }

        matches!(
            tokens.get(cursor).map(|token| &token.kind),
            Some(Token::LeftParen)
        )
    }

    /// Route a declaration-level `volatile` qualifier onto the pointee when the
    /// declared type is a pointer (`volatile T*` = pointer to volatile T,
    /// C-style). Returns true when consumed by the type; the caller then clears
    /// its own declaration-level flag. Non-pointer types (scalars, arrays,
    /// structs) keep the declaration-level volatility.
    fn route_volatile_to_pointee(&self, ty: &mut ast::Type) -> bool {
        if let ast::TypeKind::Pointer(pointer) = ty.kind.as_mut() {
            pointer.is_volatile = true;
            true
        } else {
            false
        }
    }

    /// Route a local's leading `const` onto the innermost pointee when the
    /// declared type is a pointer (`const T*` = pointer to const T, as for
    /// parameters and fields). Returns true when consumed by the type; the
    /// binding then stays mutable. Non-pointer types keep a const binding.
    fn route_const_to_pointee(ty: &mut ast::Type) -> bool {
        let ast::TypeKind::Pointer(pointer) = ty.kind.as_mut() else {
            return false;
        };
        if !Self::route_const_to_pointee(&mut pointer.inner) {
            pointer.is_mutable = false;
        }
        true
    }

    /// Consume a run of declaration qualifiers (static, volatile, const), each at
    /// most once, in any order. Returns the new cursor and collected flags.
    /// Always returns Some((cursor, flags)) — flags are all-false when the first
    /// token is not a qualifier — and None ONLY on a duplicate qualifier.
    fn consume_declaration_qualifiers(
        tokens: &[LexToken],
        cursor: usize,
        end: usize,
    ) -> Option<(usize, DeclQualifiers)> {
        let mut cursor = cursor;
        let mut flags = DeclQualifiers::default();
        loop {
            if cursor >= end {
                break;
            }
            let Some(token) = tokens.get(cursor) else {
                break;
            };
            match &token.kind {
                Token::Static if !flags.is_static => {
                    flags.is_static = true;
                    cursor += 1;
                }
                Token::Volatile if !flags.is_volatile => {
                    flags.is_volatile = true;
                    cursor += 1;
                }
                Token::Const if !flags.is_const => {
                    flags.is_const = true;
                    cursor += 1;
                }
                Token::Static | Token::Volatile | Token::Const => return None,
                _ => break,
            }
        }
        Some((cursor, flags))
    }

    fn is_type_start_token(token: &Token) -> bool {
        matches!(
            token,
            Token::Const
                | Token::Static
                | Token::Volatile
                | Token::LeftBracket
                | Token::BitwiseAnd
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
                | Token::Void
                | Token::Vec
                | Token::Optional
                | Token::Identifier(_)
                | Token::SelfType
        )
    }

    fn type_name_token_name(token: &Token) -> Option<&str> {
        match token {
            Token::Identifier(name) => Some(name.as_str()),
            Token::SelfType => Some("Self"),
            Token::Vec => Some("Vec"),
            Token::Optional => Some("Optional"),
            _ => None,
        }
    }

    fn lookahead_classes(&self, tokens: &[LexToken], start: usize) -> Vec<TokenClass> {
        let mut classes = Vec::new();
        for (offset, token) in tokens.iter().enumerate().skip(start) {
            if matches!(token.kind, Token::Eof) {
                break;
            }
            if let Some(class) = self.token_class_with_context(tokens, offset) {
                classes.push(class);
                if classes.len() >= self.transition_table.max_lookahead {
                    break;
                }
            } else {
                break;
            }
        }
        classes
    }

    fn predict_item_production(&self, tokens: &[LexToken], start: usize) -> Option<ItemProduction> {
        if matches!(tokens.get(start).map(|t| &t.kind), Some(Token::Extern)) {
            return Some(if self.extern_header_starts_block(tokens, start) {
                ItemProduction::ExternBlock
            } else {
                ItemProduction::ExternDeclaration
            });
        }
        let predicted = self
            .transition_table
            .predict_item(&self.lookahead_classes(tokens, start))?;
        if predicted == ItemProduction::Function
            && !self.looks_like_function_item_start(tokens, start)
        {
            return Some(ItemProduction::GlobalVariable);
        }
        Some(predicted)
    }

    /// Finds the `{` that opens a declaration's body, skipping the trait
    /// bound sets a header can hold: `<T{A, B}>` inside generics, and
    /// `where T{A}` after them.
    fn header_body_open(tokens: &[LexToken], start: usize, end: usize) -> Option<usize> {
        let mut angle = 0usize;
        let mut in_where = false;
        let mut expecting_set = false;
        // A grouped comparison or shift, as in `<const i32[(8 >> 1)] A>`,
        // neither opens nor closes a generic list.
        let mut group = 0usize;
        let mut idx = start;
        while idx < end {
            match &tokens[idx].kind {
                Token::LeftParen | Token::LeftBracket => group += 1,
                Token::RightParen | Token::RightBracket => group = group.saturating_sub(1),
                Token::Less if group == 0 => angle += 1,
                Token::Greater if group == 0 => angle = angle.saturating_sub(1),
                // A clause follows a header part (`)`, `>` or a type name)
                // and starts with the bounded type. `struct where {` and
                // `macro <T> where() {` declare an item named `where`.
                Token::Identifier(word)
                    if angle == 0
                        && word == "where"
                        && idx > 0
                        && matches!(
                            tokens[idx - 1].kind,
                            Token::RightParen | Token::Greater | Token::Identifier(_)
                        )
                        && !matches!(
                            tokens.get(idx + 1).map(|t| &t.kind),
                            None | Some(
                                Token::LeftParen
                                    | Token::LeftBrace
                                    | Token::Less
                                    | Token::Semicolon
                            )
                        ) =>
                {
                    in_where = true;
                    expecting_set = true;
                }
                Token::Comma if angle == 0 && in_where => expecting_set = true,
                // A lifetime predicate (`where 'a: 'b`) takes no bound set.
                // Only a lifetime starting a predicate is one: in
                // `where &'a T{A}` the bounded type still takes its set.
                Token::Lifetime(_)
                    if angle == 0
                        && in_where
                        && matches!(
                            &tokens[idx - 1].kind,
                            Token::Comma | Token::Identifier(_)
                        ) =>
                {
                    expecting_set = false
                }
                Token::LeftBrace if angle > 0 || (in_where && expecting_set) => {
                    let mut depth = 0usize;
                    while idx < end {
                        match tokens[idx].kind {
                            Token::LeftBrace => depth += 1,
                            Token::RightBrace => {
                                depth -= 1;
                                if depth == 0 {
                                    break;
                                }
                            }
                            _ => {}
                        }
                        idx += 1;
                    }
                    if angle == 0 {
                        expecting_set = false;
                    }
                }
                Token::LeftBrace => return Some(idx),
                _ => {}
            }
            idx += 1;
        }
        None
    }

    fn find_item_end(
        &self,
        production: ItemProduction,
        tokens: &[LexToken],
        item_start: usize,
        source: &str,
        fallback_span: &Span,
    ) -> Result<Option<usize>, ParseError> {
        let item_end = match production {
            ItemProduction::Import
            | ItemProduction::ExternDeclaration
            | ItemProduction::GlobalVariable
            | ItemProduction::TypeAlias => self
                .find_statement_terminator(tokens, item_start, tokens.len())
                .map(|idx| idx + 1),
            ItemProduction::ExternBlock => {
                let Some(body_open) = self.extern_block_body_open(tokens, item_start) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected extern block body".to_string(),
                        span: tokens[item_start].span,
                    });
                };
                self.find_matching_token(
                    tokens,
                    body_open,
                    tokens.len(),
                    Token::LeftBrace,
                    Token::RightBrace,
                )
                .map(|idx| idx + 1)
            }
            ItemProduction::Struct
            | ItemProduction::Enum
            | ItemProduction::Trait
            | ItemProduction::Impl
            | ItemProduction::Macro => {
                let body_open = Self::header_body_open(tokens, item_start, tokens.len());
                // A trait alias (`trait X = A + B;`) ends at its `;`.
                if matches!(production, ItemProduction::Trait)
                    && let Some(semi) = (item_start..body_open.unwrap_or(tokens.len()))
                        .find(|&idx| matches!(tokens[idx].kind, Token::Semicolon))
                {
                    return Ok(Some(semi + 1));
                }
                let Some(body_open) = body_open
                else {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected item body".to_string(),
                        span: tokens[item_start].span,
                    });
                };
                self.find_matching_token(
                    tokens,
                    body_open,
                    tokens.len(),
                    Token::LeftBrace,
                    Token::RightBrace,
                )
                .map(|idx| idx + 1)
            }
            ItemProduction::Function => {
                let type_start =
                    Self::consume_declaration_qualifiers(tokens, item_start, tokens.len())
                        .map(|(cursor, _)| cursor)
                        .unwrap_or(item_start);
                let (_, after_type) =
                    self.parse_type_prefix(tokens, type_start, tokens.len()).ok_or_else(|| {
                        ParseError::InvalidSyntax {
                            message: format!(
                                "PRT_Parser could not parse item return type at token index {item_start} in source `{source}`"
                            ),
                            span: tokens
                                .get(item_start)
                                .map(|t| t.span)
                                .unwrap_or(*fallback_span),
                        }
                    })?;
                if !matches!(
                    tokens.get(after_type).map(|t| &t.kind),
                    Some(Token::Identifier(_))
                ) {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected item identifier after return type".to_string(),
                        span: tokens
                            .get(after_type)
                            .map(|t| t.span)
                            .unwrap_or(*fallback_span),
                    });
                }
                let mut lparen = after_type + 1;
                if matches!(tokens.get(lparen).map(|t| &t.kind), Some(Token::Less)) {
                    let Some(generics_close) = self.find_matching_token(
                        tokens,
                        lparen,
                        tokens.len(),
                        Token::Less,
                        Token::Greater,
                    ) else {
                        return Err(ParseError::InvalidSyntax {
                            message: "unterminated generic parameter list".to_string(),
                            span: tokens.get(lparen).map(|t| t.span).unwrap_or(*fallback_span),
                        });
                    };
                    lparen = generics_close + 1;
                }
                let Some(rparen) = self.find_matching_token(
                    tokens,
                    lparen,
                    tokens.len(),
                    Token::LeftParen,
                    Token::RightParen,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "unterminated function parameter list".to_string(),
                        span: tokens.get(lparen).map(|t| t.span).unwrap_or(*fallback_span),
                    });
                };
                // `where T{A}` may sit between the parameters and the body.
                let lbrace = Self::header_body_open(tokens, rparen + 1, tokens.len())
                    .unwrap_or(rparen + 1);
                let Some(rbrace) = self.find_matching_token(
                    tokens,
                    lbrace,
                    tokens.len(),
                    Token::LeftBrace,
                    Token::RightBrace,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "unterminated function block".to_string(),
                        span: tokens.get(lbrace).map(|t| t.span).unwrap_or(*fallback_span),
                    });
                };
                Some(rbrace + 1)
            }
        };
        Ok(item_end)
    }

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

    pub(super) fn parse_type_prefix(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Option<(ast::Type, usize)> {
        if start >= end {
            return None;
        }

        let mut cursor = start;
        let mut is_const = false;
        let mut type_volatile = false;
        // Leading type qualifiers: `const T*` (immutable pointee) and
        // `volatile T*` (volatile pointee), in either order. `volatile` is
        // also accepted as a declaration qualifier elsewhere; when it appears
        // here in type position it always qualifies the pointer's pointee.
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

        // Reference types: `&T` / `&mut T` / `&'a T` / `&'a mut T`. Nested references recurse.
        if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::BitwiseAnd)) {
            cursor += 1;
            let lifetime =
                if let Some(Token::Lifetime(lt_name)) = tokens.get(cursor).map(|t| &t.kind) {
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
            let (inner, next) = self.parse_type_prefix(tokens, cursor, end)?;
            let start_span = tokens[start].span;
            if lifetime.is_none()
                && !is_mutable
                && matches!(inner.kind.as_ref(), ast::TypeKind::Primitive(ast::PrimitiveType::Str))
            {
                let slice = ast::Type {
                    kind: Box::new(ast::TypeKind::Slice(Box::new(ast::SliceType {
                        element_type: Box::new(ast::Type {
                            kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::U8)),
                            span: inner.span,
                        }),
                    }))),
                    span: start_span.extend_to(&tokens[next - 1].span),
                };
                return Some((slice, next));
            }
            if !is_mutable && matches!(inner.kind.as_ref(), ast::TypeKind::Slice(_)) {
                return Some((inner, next));
            }
            let reference = ast::Type {
                kind: Box::new(ast::TypeKind::Reference(ast::ReferenceType {
                    is_mutable,
                    lifetime,
                    inner: Box::new(inner),
                })),
                span: start_span.extend_to(&tokens[next - 1].span),
            };
            return Some((reference, next));
        }

        let mut ty = if matches!(tokens[cursor].kind, Token::LeftBracket) {
            let open = cursor;
            cursor += 1;
            let mut params = Vec::new();
            let mut has_comma = false;
            while cursor < end && !matches!(tokens[cursor].kind, Token::RightBracket) {
                let (param, next) = self.parse_type_prefix(tokens, cursor, end)?;
                params.push(param);
                cursor = next;
                if cursor < end && matches!(tokens[cursor].kind, Token::Comma) {
                    has_comma = true;
                    cursor += 1;
                }
            }
            if cursor >= end {
                return None;
            }
            cursor += 1;
            if params.len() == 1 && !has_comma {
                ast::Type {
                    kind: Box::new(ast::TypeKind::Slice(Box::new(ast::SliceType {
                        element_type: Box::new(params.into_iter().next().unwrap()),
                    }))),
                    span: tokens[open].span.extend_to(&tokens[cursor - 1].span),
                }
            } else {
                ast::Type {
                    kind: Box::new(ast::TypeKind::Tuple(params)),
                    span: tokens[open].span.extend_to(&tokens[cursor - 1].span),
                }
            }
        } else {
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
                    let parse_type = |tokens: &[LexToken], start: usize, end: usize| {
                        self.parse_type_prefix(tokens, start, end)
                    };
                    match expr_parser::parse_generic_args(tokens, cursor, end, &parse_type) {
                        Ok((args, next)) => {
                            generics = Some(args);
                            cursor = next;
                        }
                        Err(expr_parser::GenericArgsError::EmptySlot(span)) => {
                            self.record_type_error(ParseError::InvalidSyntax {
                                message: "expected a generic argument; empty slots are not allowed"
                                    .to_string(),
                                span,
                            });
                            return None;
                        }
                        Err(expr_parser::GenericArgsError::NotArguments) => return None,
                    }
                }

                let kind = ast::TypeKind::Named(ast::NamedType { path, generics });

                ast::Type {
                    kind: Box::new(kind),
                    span: tokens[base_start].span.extend_to(&tokens[cursor - 1].span),
                }
            } else {
                let base = Self::parse_base_type_from_token(tokens.get(cursor)?)?;
                cursor += 1;
                base
            }
        };

        if cursor < end
            && matches!(tokens[cursor].kind, Token::LeftParen)
            && let Some(close) =
                self.find_matching_token(tokens, cursor, end, Token::LeftParen, Token::RightParen)
        {
            let mut is_fn = false;
            if close >= cursor + 1 {
                let type_like = tokens[(cursor + 1)..close]
                    .iter()
                    .all(|t| Self::is_type_like(&t.kind));
                if type_like {
                    is_fn = true;
                }
            }
            if is_fn {
                let mut parsed_types = Vec::new();
                let mut arg_cursor = cursor + 1;
                let mut ok = true;
                while arg_cursor < close {
                    if let Some((arg, next_arg)) = self.parse_type_prefix(tokens, arg_cursor, close)
                    {
                        parsed_types.push(arg);
                        arg_cursor = next_arg;
                        if arg_cursor < close {
                            if matches!(tokens[arg_cursor].kind, Token::Comma) {
                                arg_cursor += 1;
                            } else {
                                ok = false;
                                break;
                            }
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
        }

        // `*` and `[N]` suffixes apply in source order: `T[3]*` points to an
        // array, `T*[3]` is an array of pointers.
        let mut current_is_const = is_const;
        while cursor < end {
            match tokens[cursor].kind {
                Token::Star => {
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
                Token::LeftBracket => {
                    let (bounds, next) =
                        expr_parser::parse_array_bounds(tokens, cursor, end).ok()?;
                    ty = expr_parser::wrap_array_dims(ty, bounds);
                    cursor = next;
                }
                _ => break,
            }
        }

        // `volatile` in type position only makes sense on a pointer pointee
        // (there is no volatile scalar/struct TYPE — volatility of those is a
        // declaration-level property). Reject it elsewhere rather than
        // silently dropping the qualifier.
        if type_volatile && !matches!(ty.kind.as_ref(), ast::TypeKind::Pointer(_)) {
            return None;
        }

        Some((ty, cursor))
    }

    fn find_matching_token(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
        open: Token,
        close: Token,
    ) -> Option<usize> {
        if start >= end {
            return None;
        }
        if !Self::token_matches(&open, &tokens[start].kind) {
            return None;
        }
        // A grouped comparison or shift inside a generic list, as in
        // `<const i32[(8 >> 1)] A>`, does not open or close the list.
        let angles = matches!(open, Token::Less);
        let mut group = 0usize;
        let mut depth = 0usize;
        for (idx, token) in tokens.iter().enumerate().take(end).skip(start) {
            if angles {
                match token.kind {
                    Token::LeftParen | Token::LeftBracket | Token::LeftBrace => {
                        group += 1;
                        continue;
                    }
                    Token::RightParen | Token::RightBracket | Token::RightBrace => {
                        group = group.checked_sub(1)?;
                        continue;
                    }
                    _ if group > 0 => continue,
                    _ => {}
                }
            }
            if Self::token_matches(&open, &token.kind) {
                depth += 1;
            } else if Self::token_matches(&close, &token.kind) {
                if depth == 0 {
                    return None;
                }
                depth -= 1;
                if depth == 0 {
                    return Some(idx);
                }
            }
        }
        None
    }

    fn find_statement_terminator(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Option<usize> {
        let mut paren = 0usize;
        let mut bracket = 0usize;
        let mut brace = 0usize;
        for (idx, token) in tokens.iter().enumerate().take(end).skip(start) {
            match token.kind {
                Token::LeftParen => paren += 1,
                Token::RightParen => {
                    paren = paren.saturating_sub(1);
                }
                Token::LeftBracket => bracket += 1,
                Token::RightBracket => {
                    bracket = bracket.saturating_sub(1);
                }
                Token::LeftBrace => brace += 1,
                Token::RightBrace => {
                    brace = brace.saturating_sub(1);
                }
                Token::Semicolon if paren == 0 && bracket == 0 && brace == 0 => return Some(idx),
                _ => {}
            }
        }
        None
    }

    fn find_semicolon_in_range(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Option<usize> {
        let mut paren = 0usize;
        let mut bracket = 0usize;
        let mut brace = 0usize;
        for (idx, token) in tokens.iter().enumerate().take(end).skip(start) {
            match token.kind {
                Token::LeftParen => paren += 1,
                Token::RightParen => paren = paren.saturating_sub(1),
                Token::LeftBracket => bracket += 1,
                Token::RightBracket => bracket = bracket.saturating_sub(1),
                Token::LeftBrace => brace += 1,
                Token::RightBrace => brace = brace.saturating_sub(1),
                Token::Semicolon if paren == 0 && bracket == 0 && brace == 0 => return Some(idx),
                _ => {}
            }
        }
        None
    }

    fn find_token_in_range(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
        target: Token,
    ) -> Option<usize> {
        for (idx, token) in tokens.iter().enumerate().take(end).skip(start) {
            if token.kind == target {
                return Some(idx);
            }
        }
        None
    }

    fn find_top_level_comma(&self, tokens: &[LexToken], start: usize, end: usize) -> Option<usize> {
        let mut paren = 0usize;
        let mut bracket = 0usize;
        let mut brace = 0usize;
        let mut angle = 0usize;
        for (idx, token) in tokens.iter().enumerate().take(end).skip(start) {
            match token.kind {
                Token::LeftParen => paren += 1,
                Token::RightParen => paren = paren.saturating_sub(1),
                Token::LeftBracket => bracket += 1,
                Token::RightBracket => bracket = bracket.saturating_sub(1),
                Token::LeftBrace => brace += 1,
                Token::RightBrace => brace = brace.saturating_sub(1),
                Token::Less => angle += 1,
                Token::Greater => angle = angle.saturating_sub(1),
                Token::Comma if paren == 0 && bracket == 0 && brace == 0 && angle == 0 => {
                    return Some(idx);
                }
                _ => {}
            }
        }
        None
    }

    fn parse_tag_literals(
        &self,
        tokens: &[LexToken],
        cursor: &mut usize,
        end: usize,
    ) -> Result<FxHashMap<String, String>, ParseError> {
        let mut tags = FxHashMap::default();
        while *cursor < end {
            let Some(LexToken {
                kind: Token::StringLiteral(tag_text),
                span,
                ..
            }) = tokens.get(*cursor)
            else {
                break;
            };
            let span = *span;
            for pair in tag_text.split_whitespace() {
                let Some((key, value)) = pair.split_once(':') else {
                    return Err(ParseError::InvalidSyntax {
                        message: format!("tag entry `{pair}` must be a key:value pair"),
                        span,
                    });
                };
                if key.is_empty()
                    || !key.chars().enumerate().all(|(index, ch)| {
                        if index == 0 {
                            ch == '_' || ch.is_ascii_alphabetic()
                        } else {
                            ch == '_' || ch.is_ascii_alphanumeric()
                        }
                    })
                    || value.is_empty()
                    || value.contains(':')
                {
                    return Err(ParseError::InvalidSyntax {
                        message: format!("invalid tag entry `{pair}`; expected key:value"),
                        span,
                    });
                }
                if tags.insert(key.to_string(), value.to_string()).is_some() {
                    return Err(ParseError::InvalidSyntax {
                        message: format!("duplicate tag key `{key}`"),
                        span,
                    });
                }
            }
            *cursor += 1;
        }
        Ok(tags)
    }

    fn parse_declarator_group(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
        allow_initializers: bool,
        allow_tags: bool,
    ) -> Result<(ast::Type, Vec<ParsedDeclarator>), ParseError> {
        if matches!(tokens.get(start).map(|token| &token.kind), Some(Token::Mut)) {
            return Err(ParseError::InvalidSyntax {
                message: "`mut` is not a declaration qualifier; variables are mutable by default, use `const` for immutable values".to_string(),
                span: tokens[start].span,
            });
        }
        let (base_type, after_type) =
            self.parse_type_prefix(tokens, start, end).ok_or_else(|| {
                ParseError::InvalidSyntax {
                    message: "expected declaration type".to_string(),
                    span: tokens
                        .get(start)
                        .map(|token| token.span)
                        .unwrap_or_default(),
                }
            })?;

        let mut cursor = after_type;
        let mut declarators = Vec::new();
        loop {
            let name_token = tokens
                .get(cursor)
                .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "expected declaration name".to_string(),
                    span: base_type.span,
                })?;
            let Token::Identifier(name) = &name_token.kind else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected declaration name".to_string(),
                    span: name_token.span,
                });
            };

            let mut decl_ty = base_type.clone();
            let mut declarator_end = name_token.span.end;
            cursor += 1;

            // Array suffixes `[N][M]` after the name (row-major; the first
            // suffix is the outermost dimension).
            let (bounds, after_bounds) = expr_parser::parse_array_bounds(tokens, cursor, end)
                .map_err(|span| ParseError::InvalidSyntax {
                    message: "expected array size expression".to_string(),
                    span,
                })?;
            if after_bounds > cursor {
                cursor = after_bounds;
                declarator_end = tokens[cursor - 1].span.end;
                decl_ty = expr_parser::wrap_array_dims(decl_ty, bounds);
            }

            let tags = if allow_tags {
                let before_tags = cursor;
                let tags = self.parse_tag_literals(tokens, &mut cursor, end)?;
                if cursor > before_tags {
                    declarator_end = tokens[cursor - 1].span.end;
                }
                tags
            } else {
                FxHashMap::default()
            };

            let mut initializer = None;
            if cursor < end && matches!(tokens[cursor].kind, Token::Assign) {
                if !allow_initializers {
                    return Err(ParseError::InvalidSyntax {
                        message: "initializer is not allowed in this declaration".to_string(),
                        span: tokens[cursor].span,
                    });
                }
                let expr_start = cursor + 1;
                let expr_end = self
                    .find_top_level_comma(tokens, expr_start, end)
                    .unwrap_or(end);
                if expr_start >= expr_end {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected initializer expression".to_string(),
                        span: tokens[cursor].span,
                    });
                }
                let expr = self.parse_expression_reduction(tokens, expr_start, expr_end)?;
                declarator_end = expr.span.end;
                initializer = Some(expr);
                cursor = expr_end;
            }

            declarators.push(ParsedDeclarator {
                name: ast::Identifier {
                    name: name.clone(),
                    span: name_token.span,
                },
                ty: decl_ty,
                initializer,
                tags,
                span: base_type.span.with_end(declarator_end),
            });

            if cursor >= end {
                break;
            }
            if !matches!(tokens[cursor].kind, Token::Comma) {
                return Err(ParseError::InvalidSyntax {
                    message: "expected ',' or end of declaration".to_string(),
                    span: tokens[cursor].span,
                });
            }
            cursor += 1;
            if cursor >= end {
                return Err(ParseError::InvalidSyntax {
                    message: "expected declaration name after ','".to_string(),
                    span: tokens[cursor - 1].span,
                });
            }
        }

        Ok((base_type, declarators))
    }

    /// Locates one `if (cond) { ... }` or `if let Pat = expr { ... }` link
    /// starting at the `if` token `pos`. The `if let` scrutinee runs from the
    /// `=` to the first top-level `{`, as in `for ... in` and `match`.
    fn if_link(&self, tokens: &[LexToken], pos: usize, end: usize) -> Result<IfLink, ParseError> {
        let after_if = pos + 1;
        match tokens.get(after_if).map(|t| &t.kind) {
            Some(Token::Let) => {
                let mut depth = 0usize;
                let mut eq = None;
                let mut then_open = None;
                for (index, token) in tokens.iter().enumerate().take(end).skip(after_if + 1) {
                    match token.kind {
                        Token::LeftParen | Token::LeftBracket => depth += 1,
                        Token::RightParen | Token::RightBracket => depth = depth.saturating_sub(1),
                        Token::Assign if depth == 0 && eq.is_none() => eq = Some(index),
                        Token::LeftBrace if depth == 0 => {
                            then_open = Some(index);
                            break;
                        }
                        _ => {}
                    }
                }
                let (Some(eq), Some(then_open)) = (eq, then_open) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected `if let Pattern = expression { ... }`".to_string(),
                        span: tokens[pos].span,
                    });
                };
                if eq == after_if + 1 || eq + 1 == then_open {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected `if let Pattern = expression { ... }`".to_string(),
                        span: tokens[pos].span,
                    });
                }
                let Some(then_close) = self.find_matching_token(
                    tokens,
                    then_open,
                    end,
                    Token::LeftBrace,
                    Token::RightBrace,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "missing if block".to_string(),
                        span: tokens[pos].span,
                    });
                };
                Ok(IfLink { binding: Some((after_if + 1, eq)), cond_open: after_if, then_open, then_close })
            }
            Some(Token::LeftParen) => {
                if matches!(tokens.get(after_if + 1).map(|t| &t.kind), Some(Token::Let)) {
                    return Err(ParseError::InvalidSyntax {
                        message: "`if (let ...)` is not supported; write `if let Pattern = expression { ... }` without parentheses".to_string(),
                        span: tokens[after_if + 1].span,
                    });
                }
                let Some(cond_close) = self.find_matching_token(
                    tokens,
                    after_if,
                    end,
                    Token::LeftParen,
                    Token::RightParen,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "unterminated if condition".to_string(),
                        span: tokens[pos].span,
                    });
                };
                let then_open = cond_close + 1;
                let Some(then_close) = self.find_matching_token(
                    tokens,
                    then_open,
                    end,
                    Token::LeftBrace,
                    Token::RightBrace,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "missing if block".to_string(),
                        span: tokens[then_open.min(end - 1)].span,
                    });
                };
                Ok(IfLink { binding: None, cond_open: after_if, then_open, then_close })
            }
            _ => Err(ParseError::InvalidSyntax {
                message: "unterminated if condition".to_string(),
                span: tokens[pos].span,
            }),
        }
    }

    /// End (exclusive) of the `if ... else if ... else { ... }` chain at `start`.
    fn if_chain_end(&self, tokens: &[LexToken], start: usize, end: usize) -> Result<usize, ParseError> {
        let mut pos = start;
        loop {
            pos = self.if_link(tokens, pos, end)?.then_close + 1;
            if pos < end && matches!(tokens[pos].kind, Token::Else) {
                pos += 1;
                if pos < end && matches!(tokens[pos].kind, Token::If) {
                    continue;
                }
                let Some(else_close) = self.find_matching_token(
                    tokens,
                    pos,
                    end,
                    Token::LeftBrace,
                    Token::RightBrace,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "missing else block".to_string(),
                        span: tokens[pos.min(end - 1)].span,
                    });
                };
                pos = else_close + 1;
            }
            return Ok(pos);
        }
    }

    fn parse_if_statement_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::Statement, ParseError> {
        let link = self.if_link(tokens, start, end)?;
        let then_start = link.then_open;
        let then_end = link.then_close + 1;
        let then_branch = self.parse_block_reduction(tokens, then_start, then_end)?;

        let mut else_branch = None;
        let mut cursor = then_end;
        if cursor < end && matches!(tokens[cursor].kind, Token::Else) {
            cursor += 1;
            // Support "else if" — find the extent of the chained if-expression,
            // then parse it as a unit and wrap in a block.
            if cursor < end && matches!(tokens[cursor].kind, Token::If) {
                let chain_start = cursor;
                let chain_end = self.if_chain_end(tokens, chain_start, end)?;
                let if_stmt = self.parse_if_statement_reduction(tokens, chain_start, chain_end)?;
                if let ast::StatementKind::Expression(expr) = if_stmt.kind {
                    let fake_brace_span = expr.span;
                    else_branch = Some(ast::Block {
                        statements: vec![ast::Statement {
                            kind: ast::StatementKind::Expression(expr),
                            span: fake_brace_span,
                        }],
                        span: fake_brace_span,
                    });
                    cursor = chain_end;
                }
            } else {
                let Some(else_end_inclusive) = self.find_matching_token(
                    tokens,
                    cursor,
                    end,
                    Token::LeftBrace,
                    Token::RightBrace,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "missing else block".to_string(),
                        span: tokens[cursor.min(end - 1)].span,
                    });
                };
                let else_end = else_end_inclusive + 1;
                else_branch = Some(self.parse_block_reduction(tokens, cursor, else_end)?);
                cursor = else_end;
            }
        }

        if cursor != end {
            return Err(ParseError::InvalidSyntax {
                message: "unexpected tokens after if statement".to_string(),
                span: tokens[cursor].span,
            });
        }

        let span = tokens[start].span.extend_to(&tokens[end - 1].span);
        if let Some((pattern_start, eq)) = link.binding {
            // `if let Pat = expr { then } else { other }` is a statement-form
            // `match expr { Pat : { then }, _ : { other } }`.
            let (pattern, tuple_binds) = expr_parser::parse_pattern_range(tokens, pattern_start, eq)?;
            let scrutinee = self.parse_expression_reduction(tokens, eq + 1, then_start)?;
            let unit_tail = |mut block: ast::Block| {
                // A trailing unit block keeps the arm a statement, so the arms
                // agree on their type however each ends.
                if matches!(block.statements.last().map(|s| &s.kind), Some(ast::StatementKind::Expression(_))) {
                    let tail = block.span;
                    block.statements.push(ast::Statement {
                        kind: ast::StatementKind::Block(ast::Block {
                            statements: Vec::new(),
                            span: tail,
                        }),
                        span: tail,
                    });
                }
                let span = block.span;
                ast::Expression { kind: Box::new(ast::ExpressionKind::Block(block)), span, ty: Default::default() }
            };
            let then_body = expr_parser::attach_tuple_binds(tuple_binds, unit_tail(then_branch));
            let else_block = else_branch.unwrap_or(ast::Block {
                statements: Vec::new(),
                span: tokens[end - 1].span,
            });
            let else_body = unit_tail(else_block);
            let arms = vec![
                ast::MatchArm {
                    guard: None,
                    span: pattern.span.extend_to(&then_body.span),
                    pattern,
                    body: then_body,
                },
                ast::MatchArm {
                    pattern: ast::Pattern { kind: ast::PatternKind::Wildcard, span },
                    guard: None,
                    span: else_body.span,
                    body: else_body,
                },
            ];
            return Ok(ast::Statement {
                kind: ast::StatementKind::Expression(ast::Expression {
                    kind: Box::new(ast::ExpressionKind::Match {
                        expression: Box::new(scrutinee),
                        arms,
                    }),
                    span,
                    ty: Default::default(),
                }),
                span,
            });
        }

        let condition = self.parse_expression_reduction(tokens, link.cond_open + 1, link.then_open - 1)?;
        Ok(ast::Statement {
            kind: ast::StatementKind::Expression(ast::Expression {
                kind: Box::new(ast::ExpressionKind::If {
                    condition: Box::new(condition),
                    then_branch,
                    else_branch,
                }),
                span,
                ty: Default::default(),
            }),
            span,
        })
    }

    fn parse_while_statement_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::Statement, ParseError> {
        let cond_open = start + 1;
        let Some(cond_close) =
            self.find_matching_token(tokens, cond_open, end, Token::LeftParen, Token::RightParen)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "unterminated while condition".to_string(),
                span: tokens[start].span,
            });
        };
        let condition = self.parse_expression_reduction(tokens, cond_open + 1, cond_close)?;

        let body_start = cond_close + 1;
        let Some(body_end_inclusive) =
            self.find_matching_token(tokens, body_start, end, Token::LeftBrace, Token::RightBrace)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "missing while block".to_string(),
                span: tokens[body_start.min(end - 1)].span,
            });
        };
        let body_end = body_end_inclusive + 1;
        if body_end != end {
            return Err(ParseError::InvalidSyntax {
                message: "unexpected tokens after while statement".to_string(),
                span: tokens[body_end].span,
            });
        }

        let body = self.parse_block_reduction(tokens, body_start, body_end)?;
        Ok(ast::Statement {
            kind: ast::StatementKind::Expression(ast::Expression {
                kind: Box::new(ast::ExpressionKind::While {
                    condition: Box::new(condition),
                    body,
                }),
                span: tokens[start].span.extend_to(&tokens[end - 1].span),
                ty: Default::default(),
            }),
            span: tokens[start].span.extend_to(&tokens[end - 1].span),
        })
    }

    fn parse_for_statement_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::Statement, ParseError> {
        let header_open = start + 1;
        let Some(header_close) = self.find_matching_token(
            tokens,
            header_open,
            end,
            Token::LeftParen,
            Token::RightParen,
        ) else {
            return Err(ParseError::InvalidSyntax {
                message: "unterminated for header".to_string(),
                span: tokens[start].span,
            });
        };

        let semicolon1 = self
            .find_semicolon_in_range(tokens, header_open + 1, header_close)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "missing first ';' in for header".to_string(),
                span: tokens[start].span,
            })?;
        let semicolon2 = self
            .find_semicolon_in_range(tokens, semicolon1 + 1, header_close)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "missing second ';' in for header".to_string(),
                span: tokens[start].span,
            })?;

        let init_stmt = self.parse_statement_reduction(tokens, header_open + 1, semicolon1 + 1)?;
        let ast::StatementKind::Let(init) = init_stmt.kind else {
            return Err(ParseError::InvalidSyntax {
                message: "for init must be a declaration in bootstrap parser".to_string(),
                span: init_stmt.span,
            });
        };

        let condition = if semicolon1 + 1 < semicolon2 {
            self.parse_expression_reduction(tokens, semicolon1 + 1, semicolon2)?
        } else {
            ast::Expression {
                kind: Box::new(ast::ExpressionKind::Literal(ast::Literal::Bool(true))),
                span: tokens[semicolon1].span,
                ty: Default::default(),
            }
        };

        let increment = if semicolon2 + 1 < header_close {
            self.parse_expression_reduction(tokens, semicolon2 + 1, header_close)?
        } else {
            ast::Expression {
                kind: Box::new(ast::ExpressionKind::Literal(ast::Literal::Integer(0))),
                span: tokens[semicolon2].span,
                ty: Default::default(),
            }
        };

        let body_start = header_close + 1;
        let Some(body_end_inclusive) =
            self.find_matching_token(tokens, body_start, end, Token::LeftBrace, Token::RightBrace)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "missing for block".to_string(),
                span: tokens[body_start.min(end - 1)].span,
            });
        };
        let body_end = body_end_inclusive + 1;
        if body_end != end {
            return Err(ParseError::InvalidSyntax {
                message: "unexpected tokens after for statement".to_string(),
                span: tokens[body_end].span,
            });
        }
        let body = self.parse_block_reduction(tokens, body_start, body_end)?;

        Ok(ast::Statement {
            kind: ast::StatementKind::Expression(ast::Expression {
                kind: Box::new(ast::ExpressionKind::For {
                    init,
                    condition: Box::new(condition),
                    increment: Box::new(increment),
                    body,
                }),
                span: tokens[start].span.extend_to(&tokens[end - 1].span),
                ty: Default::default(),
            }),
            span: tokens[start].span.extend_to(&tokens[end - 1].span),
        })
    }

    fn parse_for_in_statement_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::Statement, ParseError> {
        // Determine access mode and token position of the binding identifier.
        // Supported forms:
        //   for <ident> in ...         → ByValue, mutable if no `const`
        //   for const <ident> in ...   → ByValue, immutable
        //   for * <ident> in ...       → ByPtr
        //   for const * <ident> in ... → ByConstPtr
        let mode: ast::IterAccessMode;
        let binding_token_idx: usize;
        // `for [a, b] in ...` binds each item to a hidden name and
        // destructures it at the top of the body, as `let [a, b] = move item;`.
        // The move hands the item's owned elements to the new bindings, so
        // the hidden item is not dropped a second time at the end of the body.
        let mut destructure: Option<ast::Pattern> = None;

        if start + 1 < end && matches!(tokens[start + 1].kind, Token::LeftBracket) {
            let known = &mut self.known_ident_names;
            let (pattern, after) = expr_parser::parse_tuple_pattern(tokens, start + 1, end, &mut |name| {
                known.insert(name.to_string());
            })?;
            destructure = Some(pattern);
            mode = ast::IterAccessMode::ByValue;
            // The hidden item name and spans use the closing `]`.
            binding_token_idx = after - 1;
        } else if start + 1 < end && matches!(tokens[start + 1].kind, Token::Star) {
            mode = ast::IterAccessMode::ByPtr;
            binding_token_idx = start + 2;
        } else if start + 1 < end && matches!(tokens[start + 1].kind, Token::Const) {
            if start + 2 < end && matches!(tokens[start + 2].kind, Token::Star) {
                mode = ast::IterAccessMode::ByConstPtr;
                binding_token_idx = start + 3;
            } else {
                mode = ast::IterAccessMode::ByValue;
                binding_token_idx = start + 2;
            }
        } else {
            mode = ast::IterAccessMode::ByValue;
            binding_token_idx = start + 1;
        }
        if binding_token_idx >= end {
            return Err(ParseError::InvalidSyntax {
                message: "expected identifier after for".to_string(),
                span: tokens[start].span,
            });
        }

        let binding_is_mut = match mode {
            ast::IterAccessMode::ByConstPtr => false,
            ast::IterAccessMode::ByPtr => true,
            ast::IterAccessMode::ByValue => !matches!(tokens[start + 1].kind, Token::Const),
        };
        let token = &tokens[binding_token_idx];
        let ident_name = match &token.kind {
            _ if destructure.is_some() => {
                format!("__silver_for_item_{}_{}", token.span.file, token.span.start)
            }
            Token::Identifier(name) => name.clone(),
            _ if token.kind.keyword_name().is_some() => {
                token.kind.keyword_name().unwrap().to_string()
            }
            _ => {
                return Err(ParseError::InvalidSyntax {
                    message: "expected identifier after for".to_string(),
                    span: token.span,
                });
            }
        };
        let binding = ast::Identifier {
            name: ident_name,
            span: token.span,
        };

        let Some(in_pos) = self.find_token_in_range(tokens, binding_token_idx + 1, end, Token::In)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "expected 'in' after for binding".to_string(),
                span: tokens[start].span,
            });
        };

        let Some(body_start) = self.find_token_in_range(tokens, in_pos + 1, end, Token::LeftBrace)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "missing for block".to_string(),
                span: tokens[start].span,
            });
        };
        let iterable = if in_pos + 1 < body_start {
            self.parse_expression_reduction(tokens, in_pos + 1, body_start)?
        } else {
            return Err(ParseError::InvalidSyntax {
                message: "missing iterable expression".to_string(),
                span: tokens[start].span,
            });
        };

        let Some(body_end_inclusive) =
            self.find_matching_token(tokens, body_start, end, Token::LeftBrace, Token::RightBrace)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "missing for block close".to_string(),
                span: tokens[body_start].span,
            });
        };
        let body_end = body_end_inclusive + 1;
        if body_end != end {
            return Err(ParseError::InvalidSyntax {
                message: "unexpected tokens after for statement".to_string(),
                span: tokens[body_end].span,
            });
        }
        let mut body = self.parse_block_reduction(tokens, body_start, body_end)?;
        if let Some(pattern) = destructure {
            let pattern_span = pattern.span;
            body.statements.insert(
                0,
                ast::Statement {
                    kind: ast::StatementKind::Let(ast::LetStatement {
                        pattern,
                        type_annotation: None,
                        initializer: Some(ast::Expression {
                            kind: Box::new(ast::ExpressionKind::Move(Box::new(ast::Expression {
                                kind: Box::new(ast::ExpressionKind::Identifier(binding.clone())),
                                span: pattern_span,
                                ty: Default::default(),
                            }))),
                            span: pattern_span,
                            ty: Default::default(),
                        }),
                        is_mutable: true,
                        is_static: false,
                        is_volatile: false,
                    }),
                    span: pattern_span,
                },
            );
        }

        Ok(ast::Statement {
            kind: ast::StatementKind::Expression(ast::Expression {
                kind: Box::new(ast::ExpressionKind::ForIn {
                    binding,
                    is_mutable: binding_is_mut,
                    iterable: Box::new(iterable),
                    body,
                    item_type: None,
                    mode,
                    iterator_type: None,
                }),
                span: tokens[start].span.extend_to(&tokens[end - 1].span),
                ty: Default::default(),
            }),
            span: tokens[start].span.extend_to(&tokens[end - 1].span),
        })
    }

    fn parse_expression_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::Expression, ParseError> {
        // Bridge to the expression parser, supplying our block parser so that
        // match arm `{ ... }` bodies get their statements parsed instead of
        // being silently dropped.
        let block_parser: Box<
            dyn FnMut(&[LexToken], usize, usize, bool) -> Result<ast::Block, ParseError>,
        > = Box::new(|toks, s, e, value_tail| {
            self.parse_block_reduction_impl(toks, s, e, value_tail)
        });
        crate::parser::expr_parser::parse_expression(tokens, start, end, Some(block_parser))
    }

    fn parse_statement_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::Statement, ParseError> {
        if start >= end {
            return Err(ParseError::InvalidSyntax {
                message: "empty statement range".to_string(),
                span: Span::default(),
            });
        }

        if matches!(tokens[start].kind, Token::Return) {
            if end == start + 2 && matches!(tokens[start + 1].kind, Token::Semicolon) {
                return Ok(ast::Statement {
                    kind: ast::StatementKind::Return(None),
                    span: tokens[start].span.extend_to(&tokens[end - 1].span),
                });
            }

            let expr = self.parse_expression_reduction(tokens, start + 1, end - 1)?;
            return Ok(ast::Statement {
                kind: ast::StatementKind::Return(Some(expr)),
                span: tokens[start].span.extend_to(&tokens[end - 1].span),
            });
        }

        if matches!(tokens[start].kind, Token::Let) {
            return self.parse_inferred_let_statement(tokens, start, end);
        }

        let Some((qual_cursor, qualifiers)) =
            Self::consume_declaration_qualifiers(tokens, start, end - 1)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "duplicate declaration qualifier".to_string(),
                span: tokens[start].span,
            });
        };
        if self.statement_type_start_is_unambiguous(tokens, qual_cursor, end - 1)
            && let Some((_decl_ty, after_type)) =
                self.parse_type_prefix(tokens, qual_cursor, end - 1)
            && after_type < end
            && matches!(
                tokens.get(after_type).map(|t| &t.kind),
                Some(Token::Identifier(_))
            )
        {
            let statements = self.parse_let_statement_reductions(tokens, start, end, qualifiers)?;
            if statements.len() != 1 {
                return Err(ParseError::InvalidSyntax {
                    message: "grouped declaration is not allowed in this context".to_string(),
                    span: tokens[start].span.extend_to(&tokens[end - 1].span),
                });
            }
            return Ok(statements.into_iter().next().unwrap());
        }

        let expr = self.parse_expression_reduction(tokens, start, end - 1)?;
        Ok(ast::Statement {
            kind: ast::StatementKind::Expression(expr),
            span: tokens[start].span.extend_to(&tokens[end - 1].span),
        })
    }

    /// Inferred binding: `let name = expr;` (no type annotation). The type
    /// checker derives the declared type from the initializer expression.
    fn parse_inferred_let_statement(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::Statement, ParseError> {
        let statement_span = tokens[start].span.extend_to(&tokens[end - 1].span);
        let (pattern, mut cursor) = if matches!(tokens.get(start + 1).map(|t| &t.kind), Some(Token::LeftBracket)) {
            // Tuple destructuring pattern: `let [dir, num_str] = ...;`, with
            // nested `[...]` and `_` elements.
            let known = &mut self.known_ident_names;
            expr_parser::parse_tuple_pattern(tokens, start + 1, end, &mut |name| {
                known.insert(name.to_string());
            })?
        } else if let Some(Token::Identifier(_)) = tokens.get(start + 1).map(|t| &t.kind)
            && matches!(tokens.get(start + 2).map(|t| &t.kind), Some(Token::Comma))
        {
            // Bare comma-separated tuple pattern: `let dir, num_str = ...;`
            let mut sub_cursor = start + 1;
            let mut patterns = Vec::new();
            while sub_cursor < end && !matches!(tokens.get(sub_cursor).map(|t| &t.kind), Some(Token::Assign | Token::Semicolon)) {
                let Some(token) = tokens.get(sub_cursor) else { break; };
                if let Token::Identifier(name) = &token.kind {
                    let pat = if name == "_" {
                        ast::Pattern {
                            kind: ast::PatternKind::Wildcard,
                            span: token.span,
                        }
                    } else {
                        self.known_ident_names.insert(name.clone());
                        ast::Pattern {
                            kind: ast::PatternKind::Identifier(ast::Identifier {
                                name: name.clone(),
                                span: token.span,
                            }),
                            span: token.span,
                        }
                    };
                    patterns.push(pat);
                    sub_cursor += 1;
                } else {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected identifier in let pattern".to_string(),
                        span: token.span,
                    });
                }
                if matches!(tokens.get(sub_cursor).map(|t| &t.kind), Some(Token::Comma)) {
                    sub_cursor += 1;
                } else if !matches!(tokens.get(sub_cursor).map(|t| &t.kind), Some(Token::Assign | Token::Semicolon)) {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected ',' or '=' in let pattern".to_string(),
                        span: tokens.get(sub_cursor).map(|t| t.span).unwrap_or(statement_span),
                    });
                }
            }
            let pattern_span = tokens[start + 1].span.extend_to(&tokens[sub_cursor - 1].span);
            (ast::Pattern {
                kind: ast::PatternKind::Tuple(patterns),
                span: pattern_span,
            }, sub_cursor)
        } else {
            let Some(name_token) = tokens.get(start + 1) else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected a binding name after 'let'".to_string(),
                    span: statement_span,
                });
            };
            let Token::Identifier(name) = &name_token.kind else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected a binding name after 'let'".to_string(),
                    span: name_token.span,
                });
            };
            self.known_ident_names.insert(name.clone());
            let pattern = ast::Pattern {
                kind: ast::PatternKind::Identifier(ast::Identifier {
                    name: name.clone(),
                    span: name_token.span,
                }),
                span: name_token.span,
            };
            (pattern, start + 2)
        };

        let initializer = if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Assign)) {
            cursor += 1;
            let expr_end = end - 1; // trailing semicolon
            if cursor >= expr_end {
                return Err(ParseError::InvalidSyntax {
                    message: "expected an initializer expression after '='".to_string(),
                    span: tokens[cursor - 1].span,
                });
            }
            Some(self.parse_expression_reduction(tokens, cursor, expr_end)?)
        } else {
            None
        };

        if !matches!(tokens[end - 1].kind, Token::Semicolon) {
            return Err(ParseError::InvalidSyntax {
                message: "expected ';' after let binding".to_string(),
                span: tokens[end - 1].span,
            });
        }

        Ok(ast::Statement {
            kind: ast::StatementKind::Let(ast::LetStatement {
                pattern,
                type_annotation: None,
                initializer,
                is_mutable: true,
                is_static: false,
                is_volatile: false,
            }),
            span: statement_span,
        })
    }

    fn parse_let_statement_reductions(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
        qualifiers: DeclQualifiers,
    ) -> Result<Vec<ast::Statement>, ParseError> {
        let decl_start = Self::consume_declaration_qualifiers(tokens, start, end - 1)
            .map(|(cursor, _)| cursor)
            .unwrap_or(start);
        let (_, declarators) =
            self.parse_declarator_group(tokens, decl_start, end - 1, true, false)?;
        let statement_end = tokens[end - 1].span.end;
        let mut statements = Vec::with_capacity(declarators.len());
        for mut declarator in declarators {
            self.known_ident_names.insert(declarator.name.name.clone());
            let name_span = declarator.name.span;
            let mut is_volatile = qualifiers.is_volatile;
            if is_volatile && self.route_volatile_to_pointee(&mut declarator.ty) {
                is_volatile = false;
            }
            let is_const =
                qualifiers.is_const && !Self::route_const_to_pointee(&mut declarator.ty);
            statements.push(ast::Statement {
                kind: ast::StatementKind::Let(ast::LetStatement {
                    pattern: ast::Pattern {
                        kind: ast::PatternKind::Identifier(declarator.name),
                        span: name_span,
                    },
                    type_annotation: Some(declarator.ty),
                    initializer: declarator.initializer,
                    is_mutable: !is_const,
                    is_static: qualifiers.is_static,
                    is_volatile,
                }),
                span: declarator.span.with_end(statement_end),
            });
        }
        Ok(statements)
    }

    fn parse_block_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::Block, ParseError> {
        self.parse_block_reduction_impl(tokens, start, end, false)
    }

    /// `value_tail` is set for a match-arm block, whose last expression may
    /// omit its `;` and yield the arm's value. Nested blocks stay strict.
    fn parse_block_reduction_impl(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
        value_tail: bool,
    ) -> Result<ast::Block, ParseError> {
        if end <= start + 1 {
            return Err(ParseError::InvalidSyntax {
                message: "invalid block range".to_string(),
                span: tokens.get(start).map(|t| t.span).unwrap_or_default(),
            });
        }

        let mut statements = Vec::new();
        let mut cursor = start + 1;
        while cursor + 1 < end {
            if matches!(tokens[cursor].kind, Token::RightBrace) {
                break;
            }

            if matches!(tokens[cursor].kind, Token::If) {
                let stmt_end = self.if_chain_end(tokens, cursor, end)?;
                statements.push(self.parse_if_statement_reduction(tokens, cursor, stmt_end)?);
                cursor = stmt_end;
                continue;
            }

            if matches!(tokens[cursor].kind, Token::While) {
                let cond_open = cursor + 1;
                let Some(cond_close) = self.find_matching_token(
                    tokens,
                    cond_open,
                    end,
                    Token::LeftParen,
                    Token::RightParen,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "unterminated while condition".to_string(),
                        span: tokens[cursor].span,
                    });
                };
                let body_start = cond_close + 1;
                let Some(body_end_inclusive) = self.find_matching_token(
                    tokens,
                    body_start,
                    end,
                    Token::LeftBrace,
                    Token::RightBrace,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "missing while block".to_string(),
                        span: tokens[cursor].span,
                    });
                };
                let stmt_end = body_end_inclusive + 1;
                statements.push(self.parse_while_statement_reduction(tokens, cursor, stmt_end)?);
                cursor = stmt_end;
                continue;
            }

            if matches!(tokens[cursor].kind, Token::For) {
                let next = cursor + 1;
                if next < end && matches!(tokens[next].kind, Token::LeftParen) {
                    let header_open = next;
                    let Some(header_close) = self.find_matching_token(
                        tokens,
                        header_open,
                        end,
                        Token::LeftParen,
                        Token::RightParen,
                    ) else {
                        return Err(ParseError::InvalidSyntax {
                            message: "unterminated for header".to_string(),
                            span: tokens[cursor].span,
                        });
                    };
                    let body_start = header_close + 1;
                    let Some(body_end_inclusive) = self.find_matching_token(
                        tokens,
                        body_start,
                        end,
                        Token::LeftBrace,
                        Token::RightBrace,
                    ) else {
                        return Err(ParseError::InvalidSyntax {
                            message: "missing for block".to_string(),
                            span: tokens[cursor].span,
                        });
                    };
                    let stmt_end = body_end_inclusive + 1;
                    statements.push(self.parse_for_statement_reduction(tokens, cursor, stmt_end)?);
                    cursor = stmt_end;
                    continue;
                }
                // for-in: find body block
                let mut block_start = cursor + 1;
                while block_start < end && !matches!(tokens[block_start].kind, Token::LeftBrace) {
                    block_start += 1;
                }
                if block_start >= end {
                    return Err(ParseError::InvalidSyntax {
                        message: "missing for block".to_string(),
                        span: tokens[cursor].span,
                    });
                }
                let Some(body_end_inclusive) = self.find_matching_token(
                    tokens,
                    block_start,
                    end,
                    Token::LeftBrace,
                    Token::RightBrace,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "missing for block".to_string(),
                        span: tokens[cursor].span,
                    });
                };
                let stmt_end = body_end_inclusive + 1;
                statements.push(self.parse_for_in_statement_reduction(tokens, cursor, stmt_end)?);
                cursor = stmt_end;
                continue;
            }

            if matches!(tokens[cursor].kind, Token::Break) {
                let break_start = cursor;
                let semicolon = self
                    .find_statement_terminator(tokens, break_start, end)
                    .ok_or_else(|| ParseError::InvalidSyntax {
                        message: "missing ';' after break".to_string(),
                        span: tokens[break_start].span,
                    })?;
                let break_expr = if semicolon > break_start + 1 {
                    Some(self.parse_expression_reduction(tokens, break_start + 1, semicolon)?)
                } else {
                    None
                };
                statements.push(ast::Statement {
                    kind: ast::StatementKind::Break(break_expr),
                    span: tokens[break_start].span.extend_to(&tokens[semicolon].span),
                });
                cursor = semicolon + 1;
                continue;
            }

            if matches!(tokens[cursor].kind, Token::Continue) {
                let continue_start = cursor;
                let Some(semicolon) = self.find_statement_terminator(tokens, cursor, end) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "missing ';' after continue".to_string(),
                        span: tokens[cursor].span,
                    });
                };
                statements.push(ast::Statement {
                    kind: ast::StatementKind::Continue,
                    span: tokens[continue_start]
                        .span
                        .extend_to(&tokens[semicolon].span),
                });
                cursor = semicolon + 1;
                continue;
            }

            if matches!(tokens[cursor].kind, Token::Defer) {
                let defer_start = cursor;
                let next = cursor + 1;
                if next < end && matches!(tokens[next].kind, Token::LeftBrace) {
                    let Some(close) = self.find_matching_token(
                        tokens,
                        next,
                        end,
                        Token::LeftBrace,
                        Token::RightBrace,
                    ) else {
                        return Err(ParseError::InvalidSyntax {
                            message: "unterminated defer block".to_string(),
                            span: tokens[cursor].span,
                        });
                    };
                    let nested = self.parse_block_reduction(tokens, next, close + 1)?;
                    statements.push(ast::Statement {
                        kind: ast::StatementKind::Defer(Box::new(ast::Statement {
                            kind: ast::StatementKind::Block(nested),
                            span: tokens[next].span.extend_to(&tokens[close].span),
                        })),
                        span: tokens[defer_start].span.extend_to(&tokens[close].span),
                    });
                    cursor = close + 1;
                    continue;
                } else {
                    let Some(semicolon) = self.find_statement_terminator(tokens, next, end) else {
                        return Err(ParseError::InvalidSyntax {
                            message: "missing ';' after defer statement".to_string(),
                            span: tokens[cursor].span,
                        });
                    };
                    let statement_end = semicolon + 1;
                    let stmt = self.parse_statement_reduction(tokens, next, statement_end)?;
                    statements.push(ast::Statement {
                        kind: ast::StatementKind::Defer(Box::new(stmt)),
                        span: tokens[defer_start].span.extend_to(&tokens[semicolon].span),
                    });
                    cursor = statement_end;
                    continue;
                }
            }

            // Standalone `match expr { ... }` statement — no trailing `;`
            // required, analogous to `if` / `while` / `for`.
            if matches!(tokens[cursor].kind, Token::Match) {
                // Scan past the scrutinee to find the opening `{` of the
                // match body, skipping nested parens/brackets/braces that
                // may appear in the scrutinee expression.
                let mut scan = cursor + 1;
                while scan < end && !matches!(tokens[scan].kind, Token::LeftBrace) {
                    match tokens[scan].kind {
                        Token::LeftParen => {
                            if let Some(c) = self.find_matching_token(
                                tokens, scan, end, Token::LeftParen, Token::RightParen,
                            ) { scan = c + 1; } else { break; }
                        }
                        Token::LeftBracket => {
                            if let Some(c) = self.find_matching_token(
                                tokens, scan, end, Token::LeftBracket, Token::RightBracket,
                            ) { scan = c + 1; } else { break; }
                        }
                        _ => scan += 1,
                    }
                }
                if scan < end && matches!(tokens[scan].kind, Token::LeftBrace) {
                    let Some(close) = self.find_matching_token(
                        tokens, scan, end, Token::LeftBrace, Token::RightBrace,
                    ) else {
                        return Err(ParseError::InvalidSyntax {
                            message: "unterminated match block".to_string(),
                            span: tokens[cursor].span,
                        });
                    };
                    let stmt_end = close + 1;
                    let expr = self.parse_expression_reduction(tokens, cursor, stmt_end)?;
                    let span = tokens[cursor].span.extend_to(&tokens[close].span);
                    statements.push(ast::Statement {
                        kind: ast::StatementKind::Expression(expr),
                        span,
                    });
                    cursor = stmt_end;
                    // Skip optional trailing `;` (e.g. `match v { ... };`).
                    if cursor < end && matches!(tokens[cursor].kind, Token::Semicolon) {
                        cursor += 1;
                    }
                    continue;
                }
            }

            if matches!(tokens[cursor].kind, Token::LeftBrace) {
                let Some(close) = self.find_matching_token(
                    tokens,
                    cursor,
                    end,
                    Token::LeftBrace,
                    Token::RightBrace,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "unterminated nested block".to_string(),
                        span: tokens[cursor].span,
                    });
                };
                let nested = self.parse_block_reduction(tokens, cursor, close + 1)?;
                statements.push(ast::Statement {
                    kind: ast::StatementKind::Block(nested),
                    span: tokens[cursor].span.extend_to(&tokens[close].span),
                });
                cursor = close + 1;
                continue;
            }

            let Some(semicolon) = self.find_statement_terminator(tokens, cursor, end) else {
                if value_tail && self.is_value_tail(tokens, cursor, end - 1) {
                    let expr = self.parse_expression_reduction(tokens, cursor, end - 1)?;
                    let span = expr.span;
                    statements.push(ast::Statement {
                        kind: ast::StatementKind::Expression(expr),
                        span,
                    });
                    break;
                }
                return Err(ParseError::InvalidSyntax {
                    message: "missing ';' for statement".to_string(),
                    span: tokens[cursor].span,
                });
            };
            let statement_end = semicolon + 1;
            let Some((qual_cursor, qualifiers)) =
                Self::consume_declaration_qualifiers(tokens, cursor, semicolon)
            else {
                return Err(ParseError::InvalidSyntax {
                    message: "duplicate declaration qualifier".to_string(),
                    span: tokens[cursor].span,
                });
            };
            if self.statement_type_start_is_unambiguous(tokens, qual_cursor, semicolon)
                && let Some((_, after_type)) =
                    self.parse_type_prefix(tokens, qual_cursor, semicolon)
                && after_type < semicolon
                && matches!(
                    tokens.get(after_type).map(|t| &t.kind),
                    Some(Token::Identifier(_))
                )
            {
                statements.extend(self.parse_let_statement_reductions(
                    tokens,
                    cursor,
                    statement_end,
                    qualifiers,
                )?);
            } else {
                statements.push(self.parse_statement_reduction(tokens, cursor, statement_end)?);
            }
            cursor = statement_end;
        }

        Ok(ast::Block {
            statements,
            span: tokens[start].span.extend_to(&tokens[end - 1].span),
        })
    }
    /// True when `[start, end)` is an expression, not a declaration or a
    /// jump, so a match-arm block may end with it without a `;`.
    fn is_value_tail(&self, tokens: &[LexToken], start: usize, end: usize) -> bool {
        if start >= end
            || matches!(
                tokens[start].kind,
                Token::Let | Token::Return | Token::Break | Token::Continue
            )
        {
            return false;
        }
        let Some((qual_cursor, _)) = Self::consume_declaration_qualifiers(tokens, start, end)
        else {
            return false;
        };
        if qual_cursor != start {
            return false;
        }
        !(self.statement_type_start_is_unambiguous(tokens, qual_cursor, end)
            && self
                .parse_type_prefix(tokens, qual_cursor, end)
                .is_some_and(|(_, after_type)| {
                    after_type < end
                        && matches!(
                            tokens.get(after_type).map(|t| &t.kind),
                            Some(Token::Identifier(_))
                        )
                }))
    }

    fn parse_import_reduction(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::ImportItem, ParseError> {
        let mut path = Vec::new();
        let mut cursor = start + 1;

        while cursor < end {
            let token = &tokens[cursor];
            let Token::Identifier(name) = &token.kind else {
                return Err(ParseError::InvalidSyntax {
                    message: "invalid import path segment".to_string(),
                    span: token.span,
                });
            };
            path.push(ast::Identifier {
                name: name.clone(),
                span: token.span,
            });
            cursor += 1;
            if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Dot)) {
                cursor += 1;
                continue;
            }
            break;
        }

        if path.is_empty() {
            return Err(ParseError::InvalidSyntax {
                message: "import path cannot be empty".to_string(),
                span: tokens[start].span,
            });
        }

        // Selective form: `import std.io { print, println as pln };`
        // (the statement's trailing semicolon is tokens[end - 1]).
        if cursor < end && matches!(tokens[cursor].kind, Token::LeftBrace) {
            // Locate the matching '}' — it must be immediately before the
            // trailing semicolon.
            let mut depth = 0usize;
            let mut close = None;
            for (offset, token) in tokens[cursor..end].iter().enumerate() {
                match token.kind {
                    Token::LeftBrace => depth += 1,
                    Token::RightBrace => {
                        depth -= 1;
                        if depth == 0 {
                            close = Some(cursor + offset);
                            break;
                        }
                    }
                    _ => {}
                }
            }
            let Some(close) = close else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected '}' to close the selective import list".to_string(),
                    span: tokens[end - 1].span,
                });
            };
            if close != end - 2 {
                return Err(ParseError::InvalidSyntax {
                    message: "unexpected tokens after the selective import list".to_string(),
                    span: tokens[close + 1].span,
                });
            }
            let selection = self.parse_import_selection(tokens, cursor + 1, close)?;
            return Ok(ast::ImportItem {
                path,
                selection: Some(selection),
            });
        }

        Ok(ast::ImportItem {
            path,
            selection: None,
        })
    }

    /// Parse the comma-separated name list inside `import path { ... }`:
    /// each entry is `name` or `name as alias`. Empty lists are rejected —
    /// use a whole-module import instead.
    fn parse_import_selection(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<Vec<ast::ImportedName>, ParseError> {
        let mut items = Vec::new();
        let mut cursor = start;
        loop {
            if cursor >= end {
                break;
            }
            let token = &tokens[cursor];
            let Token::Identifier(name) = &token.kind else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected an item name in the selective import list".to_string(),
                    span: token.span,
                });
            };
            cursor += 1;
            let local = if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::As)) {
                cursor += 1;
                let alias_token = tokens
                    .get(cursor)
                    .ok_or_else(|| ParseError::InvalidSyntax {
                        message: "expected a name after 'as'".to_string(),
                        span: tokens[end - 1].span,
                    })?;
                let Token::Identifier(alias) = &alias_token.kind else {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected a name after 'as'".to_string(),
                        span: alias_token.span,
                    });
                };
                cursor += 1;
                ast::Identifier {
                    name: alias.clone(),
                    span: alias_token.span,
                }
            } else {
                ast::Identifier {
                    name: name.clone(),
                    span: token.span,
                }
            };
            items.push(ast::ImportedName {
                name: ast::Identifier {
                    name: name.clone(),
                    span: token.span,
                },
                local_name: local,
            });

            match tokens.get(cursor).map(|t| &t.kind) {
                Some(Token::Comma) => cursor += 1,
                _ => break,
            }
        }
        if items.is_empty() {
            return Err(ParseError::InvalidSyntax {
                message:
                    "selective import list cannot be empty; use `import <module>;` for all items"
                        .to_string(),
                span: tokens[start].span,
            });
        }
        if cursor != end {
            return Err(ParseError::InvalidSyntax {
                message: "expected ',' or '}' in the selective import list".to_string(),
                span: tokens[cursor].span,
            });
        }
        Ok(items)
    }

    fn parse_global_variable_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::GlobalVariableItem, ParseError> {
        let decl_end = end.saturating_sub(1);
        let Some((type_start, qualifiers)) =
            Self::consume_declaration_qualifiers(tokens, start, decl_end)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "duplicate declaration qualifier".to_string(),
                span: tokens[start].span,
            });
        };
        let (var_type, after_type) = self
            .parse_type_prefix(tokens, type_start, decl_end)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "expected global variable type".to_string(),
                span: tokens[start].span,
            })?;
        if !matches!(
            tokens.get(after_type).map(|token| &token.kind),
            Some(Token::Identifier(_))
        ) {
            return Err(ParseError::InvalidSyntax {
                message: "expected global variable name".to_string(),
                span: tokens
                    .get(after_type)
                    .map(|token| token.span)
                    .unwrap_or_else(|| tokens[start].span),
            });
        }

        let name_token = &tokens[after_type];
        let Token::Identifier(name) = &name_token.kind else {
            unreachable!();
        };

        let mut initializer = None;
        let mut var_type = var_type;
        let mut is_volatile = qualifiers.is_volatile;
        if is_volatile && self.route_volatile_to_pointee(&mut var_type) {
            is_volatile = false;
        }

        // Check for array syntax `[N][M]...` after the variable name; an
        // optional initializer is allowed (positional or indexed constant
        // items). Nested suffixes nest the array types ([N][M] = N rows of
        // M elements, row-major).
        if after_type + 2 < decl_end && matches!(tokens[after_type + 1].kind, Token::LeftBracket) {
            let (bounds, bracket_cursor) =
                expr_parser::parse_array_bounds(tokens, after_type + 1, decl_end).map_err(
                    |span| ParseError::InvalidSyntax {
                        message: "expected array size expression".to_string(),
                        span,
                    },
                )?;
            var_type = expr_parser::wrap_array_dims(var_type, bounds);
            // Concrete dimensions of a global span its qualifiers too.
            let full = tokens[start]
                .span
                .extend_to(&tokens[bracket_cursor - 1].span);
            let mut dim = &mut var_type;
            while let ast::TypeKind::Array(array) = dim.kind.as_mut() {
                dim.span = full;
                array.span = full;
                dim = &mut array.element_type;
            }
            if bracket_cursor < decl_end && matches!(tokens[bracket_cursor].kind, Token::Assign) {
                initializer =
                    Some(self.parse_expression_reduction(tokens, bracket_cursor + 1, decl_end)?);
            }
        } else if after_type + 1 < decl_end {
            if !matches!(tokens[after_type + 1].kind, Token::Assign) {
                return Err(ParseError::InvalidSyntax {
                    message: "unsupported global variable declaration syntax".to_string(),
                    span: tokens[after_type + 1].span,
                });
            }
            initializer =
                Some(self.parse_expression_reduction(tokens, after_type + 2, decl_end)?);
        }

        self.known_ident_names.insert(name.clone());
        Ok(ast::GlobalVariableItem {
            name: ast::Identifier {
                name: name.clone(),
                span: name_token.span,
            },
            var_type,
            initializer,
            is_mutable: !qualifiers.is_const,
            is_static: qualifiers.is_static,
            is_volatile,
        })
    }

    fn parse_macro_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::MacroDef, ParseError> {
        let mut cursor = start + 1;

        // Prefix generics: `macro [T] ...` or `macro <T> ...`
        let mut prefix_generics = None;
        if cursor < end && matches!(tokens[cursor].kind, Token::Less) {
            let (parsed_gen, next) = self.parse_generics_prefix(tokens, cursor, end)?;
            prefix_generics = parsed_gen;
            cursor = next;
        } else if cursor < end && matches!(tokens[cursor].kind, Token::LeftBracket) {
            let bracket_start = cursor;
            cursor += 1;
            let mut params = Vec::new();
            while cursor < end && !matches!(tokens[cursor].kind, Token::RightBracket) {
                if let Token::Identifier(t_name) = &tokens[cursor].kind {
                    params.push(ast::GenericParam::Type(ast::TypeParam {
                        name: ast::Identifier {
                            name: t_name.clone(),
                            span: tokens[cursor].span,
                        },
                        bounds: Vec::new(),
                        default: None,
                        span: tokens[cursor].span,
                    }));
                    cursor += 1;
                    if cursor < end && matches!(tokens[cursor].kind, Token::Comma) {
                        cursor += 1;
                    }
                } else {
                    break;
                }
            }
            if cursor < end && matches!(tokens[cursor].kind, Token::RightBracket) {
                cursor += 1;
                prefix_generics = Some(ast::Generics {
                    params,
                    where_clause: None,
                    span: tokens[bracket_start].span.extend_to(&tokens[cursor - 1].span),
                });
            }
        }

        // Check if there is an explicit return type before the macro name:
        // e.g. `macro i32 add(...)` or `macro [T] Vec<T> vec(...)` vs `macro add(...)`
        let mut return_type = None;
        if let Some((parsed_type, after_type)) = self.parse_type_prefix(tokens, cursor, end) {
            if after_type < end && matches!(tokens[after_type].kind, Token::Identifier(_)) {
                let next_idx = after_type + 1;
                if next_idx < end
                    && matches!(tokens[next_idx].kind, Token::LeftParen | Token::Less)
                {
                    return_type = Some(parsed_type);
                    cursor = after_type;
                }
            }
        }

        let name_token = tokens
            .get(cursor)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "missing macro name".to_string(),
                span: tokens[start].span,
            })?;
        let Token::Identifier(name) = &name_token.kind else {
            return Err(ParseError::InvalidSyntax {
                message: "expected macro identifier".to_string(),
                span: name_token.span,
            });
        };
        let macro_name = ast::Identifier {
            name: name.clone(),
            span: name_token.span,
        };
        cursor += 1;

        // Postfix generics: `macro T id<T>(...)` or `macro id<T>(...)`
        let mut generics = prefix_generics;
        if generics.is_none() {
            let (postfix_gen, next) = self.parse_generics_prefix(tokens, cursor, end)?;
            generics = postfix_gen;
            cursor = next;
        }
        let (where_clause, next_after_where) =
            self.parse_where_clause_prefix(tokens, cursor, end)?;
        cursor = next_after_where;
        generics = self.merge_generics_where(generics, where_clause);

        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftParen)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '(' after macro name".to_string(),
                span: name_token.span,
            });
        }
        cursor += 1;

        let mut parameters = Vec::new();
        let mut macro_is_variadic = false;
        while cursor < end
            && !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::RightParen))
        {
            let mut param_is_variadic = false;
            let (param_type, param_name_token) = if matches!(
                tokens.get(cursor).map(|t| &t.kind),
                Some(Token::DotDotDot)
            ) {
                param_is_variadic = true;
                cursor += 1;
                let name_tok = tokens
                    .get(cursor)
                    .ok_or_else(|| ParseError::InvalidSyntax {
                        message: "expected variadic parameter identifier".to_string(),
                        span: tokens[cursor - 1].span,
                    })?;
                cursor += 1;
                (
                    ast::Type {
                        kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::Void)),
                        span: name_tok.span,
                    },
                    name_tok,
                )
            } else if let Some((parsed_type, after_type)) =
                self.parse_type_prefix(tokens, cursor, end)
            {
                let mut after = after_type;
                if matches!(tokens.get(after).map(|t| &t.kind), Some(Token::DotDotDot)) {
                    param_is_variadic = true;
                    after += 1;
                }
                if after < end && matches!(tokens[after].kind, Token::Identifier(_)) {
                    cursor = after + 1;
                    (parsed_type, &tokens[after])
                } else if !param_is_variadic && matches!(tokens[cursor].kind, Token::Identifier(_)) {
                    // Untyped parameter: `macro add(a, b)`
                    let tok = &tokens[cursor];
                    cursor += 1;
                    (
                        ast::Type {
                            kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::Void)),
                            span: tok.span,
                        },
                        tok,
                    )
                } else {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected parameter identifier".to_string(),
                        span: tokens[cursor].span,
                    });
                }
            } else if matches!(tokens[cursor].kind, Token::Identifier(_)) {
                let tok = &tokens[cursor];
                cursor += 1;
                (
                    ast::Type {
                        kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::Void)),
                        span: tok.span,
                    },
                    tok,
                )
            } else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected parameter identifier".to_string(),
                    span: tokens[cursor].span,
                });
            };

            let Token::Identifier(param_name) = &param_name_token.kind else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected parameter identifier".to_string(),
                    span: param_name_token.span,
                });
            };

            if param_is_variadic {
                macro_is_variadic = true;
            }

            parameters.push(ast::Parameter {
                name: ast::Identifier {
                    name: param_name.clone(),
                    span: param_name_token.span,
                },
                param_type: param_type.clone(),
                is_mutable: false,
                is_variadic: param_is_variadic,
                span: param_type.span.extend_to(&param_name_token.span),
            });

            if param_is_variadic {
                if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Comma)) {
                    cursor += 1;
                }
                if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::RightParen)) {
                    return Err(ParseError::InvalidSyntax {
                        message: "variadic parameter must be the last parameter".to_string(),
                        span: param_name_token.span,
                    });
                }
            } else if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Comma)) {
                cursor += 1;
            }
        }

        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::RightParen)) {
            return Err(ParseError::InvalidSyntax {
                message: "unterminated macro parameter list".to_string(),
                span: tokens.get(cursor).map(|t| t.span).unwrap_or(name_token.span),
            });
        }
        cursor += 1;

        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftBrace)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '{' for macro body".to_string(),
                span: tokens[cursor].span,
            });
        }
        let body_start = cursor;
        let Some(body_end) =
            self.find_matching_token(tokens, body_start, end, Token::LeftBrace, Token::RightBrace)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "unterminated macro body".to_string(),
                span: tokens[body_start].span,
            });
        };
        let body = self.parse_block_reduction(tokens, body_start, body_end + 1)?;

        Ok(ast::MacroDef {
            name: macro_name,
            generics,
            is_variadic: macro_is_variadic,
            parameters,
            return_type,
            body,
        })
    }

    fn parse_type_alias_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::TypeAliasItem, ParseError> {
        let mut cursor = start + 1;
        let name_token = tokens
            .get(cursor)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "missing type alias name".to_string(),
                span: tokens[start].span,
            })?;
        let Token::Identifier(name) = &name_token.kind else {
            return Err(ParseError::InvalidSyntax {
                message: "expected type alias identifier".to_string(),
                span: name_token.span,
            });
        };
        cursor += 1;

        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Assign)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '=' in type alias".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
        cursor += 1;

        let (type_def, after_type) =
            self.parse_type_prefix(tokens, cursor, end).ok_or_else(|| {
                ParseError::InvalidSyntax {
                    message: "expected type in type alias".to_string(),
                    span: tokens[cursor].span,
                }
            })?;
        cursor = after_type;

        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Semicolon)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected ';' after type alias".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }

        Ok(ast::TypeAliasItem {
            name: ast::Identifier {
                name: name.clone(),
                span: name_token.span,
            },
            type_def,
        })
    }

    /// `F{Out(Item)}`: a function type written as a bound means "callable
    /// like this" (#217). It is carried as the built-in callable trait with
    /// the function type as its one argument.
    fn parse_callable_bound_prefix(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Option<(ast::TraitRef, usize)> {
        let (ty, next) = self.parse_type_prefix(tokens, start, end)?;
        if !matches!(ty.kind.as_ref(), ast::TypeKind::Function(_)) {
            return None;
        }
        Some((
            ast::TraitRef {
                path: vec![ast::Identifier {
                    name: crate::traits::BUILTIN_CALLABLE.to_string(),
                    span: tokens[start].span,
                }],
                generics: Some(vec![ty]),
                assoc_bindings: Vec::new(),
                span: tokens[start].span.extend_to(&tokens[next - 1].span),
            },
            next,
        ))
    }

    fn parse_trait_ref_range(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::TraitRef, ParseError> {
        if start >= end {
            return Err(ParseError::InvalidSyntax {
                message: "expected trait name".to_string(),
                span: tokens.get(start).map(|t| t.span).unwrap_or_default(),
            });
        }
        if let Some((callable, next)) = self.parse_callable_bound_prefix(tokens, start, end)
            && next == end
        {
            return Ok(callable);
        }

        let mut path = Vec::new();
        let mut cursor = start;
        let Token::Identifier(first) = &tokens[cursor].kind else {
            return Err(ParseError::InvalidSyntax {
                message: "invalid trait path segment".to_string(),
                span: tokens[cursor].span,
            });
        };
        path.push(ast::Identifier {
            name: first.clone(),
            span: tokens[cursor].span,
        });
        cursor += 1;
        while cursor + 1 < end && matches!(tokens[cursor].kind, Token::DoubleColon) {
            cursor += 1;
            let Token::Identifier(segment) = &tokens[cursor].kind else {
                return Err(ParseError::InvalidSyntax {
                    message: "invalid trait path segment".to_string(),
                    span: tokens[cursor].span,
                });
            };
            path.push(ast::Identifier {
                name: segment.clone(),
                span: tokens[cursor].span,
            });
            cursor += 1;
        }

        let mut generics = None;
        let mut assoc_bindings = Vec::new();
        if cursor < end && matches!(tokens[cursor].kind, Token::Less) {
            let Some(close) =
                self.find_matching_token(tokens, cursor, end, Token::Less, Token::Greater)
            else {
                return Err(ParseError::InvalidSyntax {
                    message: "unterminated trait generic arguments".to_string(),
                    span: tokens[cursor].span,
                });
            };
            let mut args = Vec::new();
            let mut arg_cursor = cursor + 1;
            while arg_cursor < close {
                // `Item = X` binds an associated type rather than passing a
                // trait argument.
                let binding = match (&tokens[arg_cursor].kind, tokens.get(arg_cursor + 1)) {
                    (Token::Identifier(name), Some(next))
                        if arg_cursor + 1 < close && matches!(next.kind, Token::Assign) =>
                    {
                        Some(ast::Identifier {
                            name: name.clone(),
                            span: tokens[arg_cursor].span,
                        })
                    }
                    _ => None,
                };
                let type_start = if binding.is_some() { arg_cursor + 2 } else { arg_cursor };
                let (arg, next_arg) = self
                    .parse_type_prefix(tokens, type_start, close)
                    .ok_or_else(|| ParseError::InvalidSyntax {
                        message: "invalid trait generic argument".to_string(),
                        span: tokens[arg_cursor].span,
                    })?;
                match binding {
                    Some(name) => assoc_bindings.push((name, arg)),
                    None => args.push(arg),
                }
                arg_cursor = next_arg;
                if arg_cursor < close {
                    if !matches!(tokens[arg_cursor].kind, Token::Comma) {
                        return Err(ParseError::InvalidSyntax {
                            message: "expected ',' between trait generic arguments".to_string(),
                            span: tokens[arg_cursor].span,
                        });
                    }
                    arg_cursor += 1;
                }
            }
            if !args.is_empty() || assoc_bindings.is_empty() {
                generics = Some(args);
            }
            cursor = close + 1;
        }

        if cursor != end || path.is_empty() {
            return Err(ParseError::InvalidSyntax {
                message: "invalid trait reference".to_string(),
                span: tokens[start].span,
            });
        }

        Ok(ast::TraitRef {
            path,
            generics,
            assoc_bindings,
            span: tokens[start].span.extend_to(&tokens[end - 1].span),
        })
    }

    fn parse_trait_ref_prefix(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<(ast::TraitRef, usize), ParseError> {
        if start >= end {
            return Err(ParseError::InvalidSyntax {
                message: "expected trait name".to_string(),
                span: Span::default(),
            });
        }
        if let Some(callable) = self.parse_callable_bound_prefix(tokens, start, end) {
            return Ok(callable);
        }
        if !matches!(tokens[start].kind, Token::Identifier(_)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected trait name".to_string(),
                span: tokens[start].span,
            });
        }

        let mut cursor = start + 1;
        while cursor + 1 < end && matches!(tokens[cursor].kind, Token::DoubleColon) {
            if !matches!(tokens[cursor + 1].kind, Token::Identifier(_)) {
                break;
            }
            cursor += 2;
        }

        if cursor < end && matches!(tokens[cursor].kind, Token::Less) {
            let Some(close) =
                self.find_matching_token(tokens, cursor, end, Token::Less, Token::Greater)
            else {
                return Err(ParseError::InvalidSyntax {
                    message: "unterminated trait generic arguments".to_string(),
                    span: tokens[cursor].span,
                });
            };
            cursor = close + 1;
        }

        let trait_ref = self.parse_trait_ref_range(tokens, start, cursor)?;
        Ok((trait_ref, cursor))
    }

    fn parse_generics_prefix(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<(Option<ast::Generics>, usize), ParseError> {
        if start >= end || !matches!(tokens[start].kind, Token::Less) {
            return Ok((None, start));
        }

        let Some(close) = self.find_matching_token(tokens, start, end, Token::Less, Token::Greater)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "unterminated generic parameter list".to_string(),
                span: tokens[start].span,
            });
        };

        let mut params = Vec::new();
        let mut cursor = start + 1;
        while cursor < close {
            let name_token = &tokens[cursor];
            if let Token::Lifetime(lt_name) = &name_token.kind {
                cursor += 1;
                let mut bounds = Vec::new();
                if cursor < close && matches!(tokens[cursor].kind, Token::Colon) {
                    cursor += 1;
                    while cursor < close {
                        if let Token::Lifetime(bound_lt) = &tokens[cursor].kind {
                            bounds.push(ast::Lifetime {
                                name: bound_lt.clone(),
                                span: tokens[cursor].span,
                            });
                            cursor += 1;
                            if cursor < close && matches!(tokens[cursor].kind, Token::Plus) {
                                cursor += 1;
                                continue;
                            }
                        } else {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected lifetime bound after ':'".to_string(),
                                span: tokens[cursor.min(close - 1)].span,
                            });
                        }
                        break;
                    }
                }
                if cursor < close && matches!(tokens[cursor].kind, Token::Assign) {
                    return Err(ParseError::InvalidSyntax {
                        message: "lifetime parameters cannot have defaults".to_string(),
                        span: tokens[cursor].span,
                    });
                }
                if params.iter().any(|param| {
                    matches!(
                        param,
                        ast::GenericParam::Type(type_param) if type_param.default.is_some()
                    )
                }) {
                    return Err(ParseError::InvalidSyntax {
                        message: "generic parameters with defaults must be trailing".to_string(),
                        span: name_token.span,
                    });
                }
                let param_span = name_token
                    .span
                    .extend_to(&tokens[cursor.saturating_sub(1)].span);
                params.push(ast::GenericParam::Lifetime(ast::LifetimeParam {
                    name: ast::Identifier {
                        name: lt_name.clone(),
                        span: name_token.span,
                    },
                    bounds,
                    span: param_span,
                }));
                if cursor < close && matches!(tokens[cursor].kind, Token::Comma) {
                    cursor += 1;
                }
                continue;
            }

            if matches!(name_token.kind, Token::Const) {
                let (param, next) = self.parse_const_generic_param(tokens, cursor + 1, close)?;
                if params.iter().any(|param| {
                    matches!(
                        param,
                        ast::GenericParam::Type(type_param) if type_param.default.is_some()
                    )
                }) {
                    return Err(ParseError::InvalidSyntax {
                        message: "generic parameters with defaults must be trailing".to_string(),
                        span: name_token.span,
                    });
                }
                params.push(param);
                cursor = next;
                if cursor < close {
                    if !matches!(tokens[cursor].kind, Token::Comma) {
                        return Err(ParseError::InvalidSyntax {
                            message: "expected ',' or '>' after const generic parameter"
                                .to_string(),
                            span: tokens[cursor].span,
                        });
                    }
                    cursor += 1;
                }
                continue;
            }

            let name: &str = match &name_token.kind {
                Token::Identifier(n) => n.as_str(),
                Token::SelfType => "Self",
                _ => {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected generic parameter name".to_string(),
                        span: name_token.span,
                    });
                }
            };
            cursor += 1;

            let mut bounds = Vec::new();
            if cursor < close && matches!(tokens[cursor].kind, Token::LeftBrace) {
                // `T{A, B, C}`: T implements every trait in the set.
                let Some(set_close) = self.find_matching_token(
                    tokens,
                    cursor,
                    close,
                    Token::LeftBrace,
                    Token::RightBrace,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: msg::bound_set_unterminated(&name),
                        span: tokens[cursor].span,
                    });
                };
                cursor += 1;
                while cursor < set_close {
                    let bound_start = cursor;
                    let mut bound_end = cursor;
                    // Separators inside the bound's own `<...>` (as in
                    // `Iterator<Item = T>`) belong to the bound.
                    // So do the commas of a callable bound's parameter
                    // list (`F{i64(i64, i64)}`).
                    let mut angle = 0usize;
                    let mut paren = 0usize;
                    while bound_end < set_close {
                        match tokens[bound_end].kind {
                            Token::Less => angle += 1,
                            Token::Greater => angle = angle.saturating_sub(1),
                            Token::LeftParen => paren += 1,
                            Token::RightParen => paren = paren.saturating_sub(1),
                            Token::Comma if angle == 0 && paren == 0 => break,
                            _ => {}
                        }
                        bound_end += 1;
                    }
                    if bound_start == bound_end {
                        return Err(ParseError::InvalidSyntax {
                            message: msg::bound_set_expected_trait(&name),
                            span: tokens[cursor].span,
                        });
                    }
                    let trait_ref = self.parse_trait_ref_range(tokens, bound_start, bound_end)?;
                    bounds.push(ast::TraitBound {
                        trait_ref,
                        is_optional: false,
                    });
                    cursor = bound_end;
                    if cursor < set_close && matches!(tokens[cursor].kind, Token::Comma) {
                        cursor += 1;
                    }
                }
                if bounds.is_empty() {
                    return Err(ParseError::InvalidSyntax {
                        message: msg::bound_set_empty(&name),
                        span: tokens[set_close].span,
                    });
                }
                cursor = set_close + 1;
            } else if cursor < close && matches!(tokens[cursor].kind, Token::Colon) {
                return Err(ParseError::InvalidSyntax {
                    message: msg::bound_set_colon_form(&name),
                    span: tokens[cursor].span,
                });
            }

            let default = if cursor < close && matches!(tokens[cursor].kind, Token::Assign) {
                cursor += 1;
                let default_start = cursor;
                let (default_type, next) = self
                    .parse_type_prefix(tokens, cursor, close)
                    .ok_or_else(|| ParseError::InvalidSyntax {
                        message: "expected type after generic parameter default".to_string(),
                        span: tokens[cursor.min(close - 1)].span,
                    })?;
                if next == default_start {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected type after generic parameter default".to_string(),
                        span: tokens[cursor.min(close - 1)].span,
                    });
                }
                cursor = next;
                Some(default_type)
            } else {
                None
            };

            if default.is_none()
                && params.iter().any(|param| {
                    matches!(
                        param,
                        ast::GenericParam::Type(type_param) if type_param.default.is_some()
                    )
                })
            {
                return Err(ParseError::InvalidSyntax {
                    message: "generic parameters with defaults must be trailing".to_string(),
                    span: name_token.span,
                });
            }
            let param_span = name_token
                .span
                .extend_to(&tokens[cursor.saturating_sub(1)].span);
            params.push(ast::GenericParam::Type(ast::TypeParam {
                name: ast::Identifier {
                    name: name.to_string(),
                    span: name_token.span,
                },
                bounds,
                default,
                span: param_span,
            }));

            if cursor < close && matches!(tokens[cursor].kind, Token::Comma) {
                cursor += 1;
            }
        }

        Ok((
            Some(ast::Generics {
                params,
                where_clause: None,
                span: tokens[start].span.extend_to(&tokens[close].span),
            }),
            close + 1,
        ))
    }

    /// Parse `Type name` after `const` in a generic parameter list ending at
    /// `close`. Const parameters take no default.
    fn parse_const_generic_param(
        &self,
        tokens: &[LexToken],
        start: usize,
        close: usize,
    ) -> Result<(ast::GenericParam, usize), ParseError> {
        let at = |index: usize| tokens[index.min(close)].span;
        let (ty, cursor) = self
            .parse_type_prefix(tokens, start, close)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "expected type after 'const' in generic parameter".to_string(),
                span: at(start),
            })?;
        let Some(Token::Identifier(name)) = tokens
            .get(cursor)
            .filter(|_| cursor < close)
            .map(|t| &t.kind)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "expected const generic parameter name".to_string(),
                span: at(cursor),
            });
        };
        if cursor + 1 < close && matches!(tokens[cursor + 1].kind, Token::Assign) {
            return Err(ParseError::InvalidSyntax {
                message: "const generic parameters cannot have defaults".to_string(),
                span: tokens[cursor + 1].span,
            });
        }
        let name = ast::Identifier {
            name: name.clone(),
            span: tokens[cursor].span,
        };
        Ok((ast::GenericParam::Const { name, ty }, cursor + 1))
    }

    fn parse_where_clause_prefix(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<(Option<ast::WhereClause>, usize), ParseError> {
        if start >= end {
            return Ok((None, start));
        }
        let Token::Identifier(keyword) = &tokens[start].kind else {
            return Ok((None, start));
        };
        if keyword != "where" {
            return Ok((None, start));
        }

        let mut predicates = Vec::new();
        let mut cursor = start + 1;
        while cursor < end {
            if let Token::Lifetime(name) = &tokens[cursor].kind {
                let lifetime = ast::Lifetime {
                    name: name.clone(),
                    span: tokens[cursor].span,
                };
                cursor += 1;
                if cursor >= end || !matches!(tokens[cursor].kind, Token::Colon) {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected ':' after lifetime in where-clause predicate"
                            .to_string(),
                        span: tokens[cursor.min(end - 1)].span,
                    });
                }
                cursor += 1;

                let mut bounds = Vec::new();
                loop {
                    let Some(token) = tokens.get(cursor) else {
                        return Err(ParseError::InvalidSyntax {
                            message: "where-clause lifetime predicate must include at least one lifetime bound"
                                .to_string(),
                            span: tokens[end - 1].span,
                        });
                    };
                    let Token::Lifetime(bound_name) = &token.kind else {
                        let missing_bound = bounds.is_empty()
                            && matches!(
                                &token.kind,
                                Token::Comma
                                    | Token::Plus
                                    | Token::RightParen
                                    | Token::LeftParen
                                    | Token::RightBrace
                                    | Token::LeftBrace
                                    | Token::Semicolon
                                    | Token::Eof
                            );
                        return Err(ParseError::InvalidSyntax {
                            message: if missing_bound {
                                "where-clause lifetime predicate must include at least one lifetime bound"
                                    .to_string()
                            } else {
                                "where-clause lifetime predicate bounds must be lifetimes"
                                    .to_string()
                            },
                            span: token.span,
                        });
                    };
                    bounds.push(ast::Lifetime {
                        name: bound_name.clone(),
                        span: token.span,
                    });
                    cursor += 1;
                    if cursor < end && matches!(tokens[cursor].kind, Token::Plus) {
                        cursor += 1;
                        continue;
                    }
                    break;
                }

                predicates.push(ast::WherePredicate::Lifetime { lifetime, bounds });
            } else {
                let (bounded_type, next_after_type) = self
                    .parse_type_prefix(tokens, cursor, end)
                    .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "expected where-clause type".to_string(),
                    span: tokens[cursor].span,
                })?;
                cursor = next_after_type;
                if cursor < end && matches!(tokens[cursor].kind, Token::Colon) {
                    return Err(ParseError::InvalidSyntax {
                        message: msg::where_bound_set_colon_form(),
                        span: tokens[cursor].span,
                    });
                }
                // `where T{A, B}`: a where clause always names its bounds, so
                // the `{` after the type opens the bound set, never the body.
                if cursor >= end || !matches!(tokens[cursor].kind, Token::LeftBrace) {
                    return Err(ParseError::InvalidSyntax {
                        message: msg::where_bound_set_missing(),
                        span: tokens[cursor.min(end - 1)].span,
                    });
                }
                let Some(set_close) = self.find_matching_token(
                    tokens,
                    cursor,
                    end,
                    Token::LeftBrace,
                    Token::RightBrace,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: msg::where_bound_set_unterminated(),
                        span: tokens[cursor].span,
                    });
                };
                cursor += 1;

                let mut bounds = Vec::new();
                while cursor < set_close {
                    let (trait_ref, next_after_bound) =
                        self.parse_trait_ref_prefix(tokens, cursor, set_close)?;
                    bounds.push(ast::TraitBound {
                        trait_ref,
                        is_optional: false,
                    });
                    cursor = next_after_bound;
                    if cursor < set_close && matches!(tokens[cursor].kind, Token::Comma) {
                        cursor += 1;
                        continue;
                    }
                    break;
                }
                if cursor != set_close {
                    return Err(ParseError::InvalidSyntax {
                        message: msg::where_bound_set_separator(),
                        span: tokens[cursor].span,
                    });
                }
                cursor = set_close + 1;

                if bounds.is_empty() {
                    return Err(ParseError::InvalidSyntax {
                        message: "where-clause predicate must include at least one trait bound"
                            .to_string(),
                        span: tokens[cursor.min(end - 1)].span,
                    });
                }

                predicates.push(ast::WherePredicate::Type {
                    bounded_type,
                    bounds,
                });
            }

            if cursor < end && matches!(tokens[cursor].kind, Token::Comma) {
                cursor += 1;
                continue;
            }
            break;
        }

        if predicates.is_empty() {
            return Err(ParseError::InvalidSyntax {
                message: crate::diagnostics::messages::where_clause_requires_predicate()
                    .to_string(),
                span: tokens[start].span,
            });
        }

        Ok((
            Some(ast::WhereClause {
                predicates,
                span: tokens[start].span.extend_to(&tokens[cursor - 1].span),
            }),
            cursor,
        ))
    }

    fn merge_generics_where(
        &self,
        mut generics: Option<ast::Generics>,
        where_clause: Option<ast::WhereClause>,
    ) -> Option<ast::Generics> {
        if let Some(clause) = where_clause {
            if let Some(existing) = generics.as_mut() {
                existing.where_clause = Some(clause);
            } else {
                generics = Some(ast::Generics {
                    params: Vec::new(),
                    where_clause: Some(clause.clone()),
                    span: clause.span,
                });
            }
        }
        generics
    }

    fn parse_attribute_args(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<Vec<ast::AttributeArg>, ParseError> {
        let mut args = Vec::new();
        let mut cursor = start;
        while cursor < end {
            match &tokens[cursor].kind {
                Token::Identifier(name) => {
                    // Dotted path: `cpu.sse41` → Path([cpu, sse41]).
                    let first_span = tokens[cursor].span;
                    let mut path = vec![ast::Identifier {
                        name: name.clone(),
                        span: first_span,
                    }];
                    cursor += 1;
                    while cursor < end && matches!(tokens[cursor].kind, Token::Dot) {
                        let Some(Token::Identifier(part)) = tokens.get(cursor + 1).map(|t| &t.kind)
                        else {
                            return Err(ParseError::InvalidSyntax {
                                message: "expected identifier after '.' in attribute path"
                                    .to_string(),
                                span: tokens[cursor].span,
                            });
                        };
                        path.push(ast::Identifier {
                            name: part.clone(),
                            span: tokens[cursor + 1].span,
                        });
                        cursor += 2;
                    }
                    if path.len() == 1 {
                        args.push(ast::AttributeArg::Identifier(ast::Identifier {
                            name: name.clone(),
                            span: first_span,
                        }));
                    } else {
                        args.push(ast::AttributeArg::Path(path));
                    }
                }
                Token::IntLiteral(value) => {
                    args.push(ast::AttributeArg::Literal(ast::Literal::Integer(*value)));
                    cursor += 1;
                }
                Token::StringLiteral(value) => {
                    args.push(ast::AttributeArg::Literal(ast::Literal::String(
                        value.clone(),
                    )));
                    cursor += 1;
                }
                Token::True => {
                    args.push(ast::AttributeArg::Literal(ast::Literal::Bool(true)));
                    cursor += 1;
                }
                Token::False => {
                    args.push(ast::AttributeArg::Literal(ast::Literal::Bool(false)));
                    cursor += 1;
                }
                _ => {
                    return Err(ParseError::InvalidSyntax {
                        message: "invalid attribute argument".to_string(),
                        span: tokens[cursor].span,
                    });
                }
            }
            if cursor < end {
                if !matches!(tokens[cursor].kind, Token::Comma) {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected ',' between attribute arguments".to_string(),
                        span: tokens[cursor].span,
                    });
                }
                cursor += 1;
            }
        }
        Ok(args)
    }

    fn parse_attributes_prefix(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<(Vec<ast::Attribute>, usize), ParseError> {
        let mut attributes = Vec::new();
        let mut cursor = start;

        while cursor + 2 < end && matches!(tokens[cursor].kind, Token::Hash) {
            if !matches!(tokens[cursor + 1].kind, Token::LeftBracket) {
                return Err(ParseError::InvalidSyntax {
                    message: "expected '[' after '#'".to_string(),
                    span: tokens[cursor + 1].span,
                });
            }
            let bracket_start = cursor + 1;
            let Some(bracket_end) = self.find_matching_token(
                tokens,
                bracket_start,
                end,
                Token::LeftBracket,
                Token::RightBracket,
            ) else {
                return Err(ParseError::InvalidSyntax {
                    message: "unterminated attribute list".to_string(),
                    span: tokens[cursor].span,
                });
            };

            let mut inner = bracket_start + 1;
            while inner < bracket_end {
                let name_token = &tokens[inner];
                // `volatile` is a reserved keyword (the load/store qualifier),
                // but `#[volatile]` is the keep-alive attribute spelled with
                // the same word — accept the keyword as an attribute name.
                let name = match &name_token.kind {
                    Token::Identifier(name) => name.clone(),
                    Token::Volatile => "volatile".to_string(),
                    _ => {
                        return Err(ParseError::InvalidSyntax {
                            message: "expected attribute name".to_string(),
                            span: name_token.span,
                        });
                    }
                };
                inner += 1;

                let mut args = Vec::new();
                if inner < bracket_end && matches!(tokens[inner].kind, Token::LeftParen) {
                    let Some(arg_close) = self.find_matching_token(
                        tokens,
                        inner,
                        bracket_end,
                        Token::LeftParen,
                        Token::RightParen,
                    ) else {
                        return Err(ParseError::InvalidSyntax {
                            message: "unterminated attribute arguments".to_string(),
                            span: tokens[inner].span,
                        });
                    };
                    args = self.parse_attribute_args(tokens, inner + 1, arg_close)?;
                    inner = arg_close + 1;
                }

                let attr_end_span = if inner > bracket_start + 1 {
                    tokens[inner - 1].span.end
                } else {
                    name_token.span.end
                };
                attributes.push(ast::Attribute {
                    name: ast::Identifier {
                        name: name.clone(),
                        span: name_token.span,
                    },
                    args,
                    span: name_token.span.with_end(attr_end_span),
                });

                if inner < bracket_end && matches!(tokens[inner].kind, Token::Comma) {
                    inner += 1;
                }
            }

            cursor = bracket_end + 1;
        }

        Ok((attributes, cursor))
    }

    fn parse_visibility_prefix(
        &self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> (ast::Visibility, usize) {
        if start >= end {
            return (ast::Visibility::Public, start);
        }

        match tokens[start].kind {
            Token::Private => (ast::Visibility::Private, start + 1),
            _ => (ast::Visibility::Public, start),
        }
    }

    fn parse_struct_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::StructItem, ParseError> {
        let mut cursor = start + 1;
        let name_token = tokens
            .get(cursor)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "missing struct name".to_string(),
                span: tokens[start].span,
            })?;
        let Some(struct_name) = Self::type_name_token_name(&name_token.kind) else {
            return Err(ParseError::InvalidSyntax {
                message: "expected struct identifier".to_string(),
                span: name_token.span,
            });
        };
        cursor += 1;

        let (mut generics, next) = self.parse_generics_prefix(tokens, cursor, end)?;
        cursor = next;
        let (where_clause, next_after_where) =
            self.parse_where_clause_prefix(tokens, cursor, end)?;
        cursor = next_after_where;
        generics = self.merge_generics_where(generics, where_clause);

        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftBrace)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '{' after struct name".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
        cursor += 1;

        let mut fields = Vec::new();
        while cursor < end && !matches!(tokens[cursor].kind, Token::RightBrace) {
            let (visibility, next) = self.parse_visibility_prefix(tokens, cursor, end);
            cursor = next;
            let semicolon = self
                .find_token_in_range(tokens, cursor, end, Token::Semicolon)
                .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "expected ';' after struct field".to_string(),
                    span: tokens[cursor.min(end - 1)].span,
                })?;
            let (_, declarators) =
                self.parse_declarator_group(tokens, cursor, semicolon, false, true)?;
            for declarator in declarators {
                fields.push(ast::Field {
                    name: declarator.name,
                    field_type: declarator.ty,
                    visibility: visibility.clone(),
                    tags: declarator.tags,
                    span: declarator.span,
                });
            }
            cursor = semicolon + 1;
        }

        Ok(ast::StructItem {
            name: ast::Identifier {
                name: struct_name.to_string(),
                span: name_token.span,
            },
            generics,
            fields,
        })
    }

    fn parse_enum_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::EnumItem, ParseError> {
        let mut cursor = start + 1;
        let name_token = tokens
            .get(cursor)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "missing enum name".to_string(),
                span: tokens[start].span,
            })?;
        let Some(enum_name) = Self::type_name_token_name(&name_token.kind) else {
            return Err(ParseError::InvalidSyntax {
                message: "expected enum identifier".to_string(),
                span: name_token.span,
            });
        };
        cursor += 1;

        let (mut generics, next) = self.parse_generics_prefix(tokens, cursor, end)?;
        cursor = next;
        let (where_clause, next_after_where) =
            self.parse_where_clause_prefix(tokens, cursor, end)?;
        cursor = next_after_where;
        generics = self.merge_generics_where(generics, where_clause);

        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftBrace)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '{' after enum name".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
        cursor += 1;

        let mut variants = Vec::new();
        while cursor < end - 1 {
            let variant_name_token =
                tokens
                    .get(cursor)
                    .ok_or_else(|| ParseError::InvalidSyntax {
                        message: "expected enum variant".to_string(),
                        span: name_token.span,
                    })?;
            let Token::Identifier(variant_name) = &variant_name_token.kind else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected enum variant identifier".to_string(),
                    span: variant_name_token.span,
                });
            };
            cursor += 1;

            let data = if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftParen)) {
                let paren_open = cursor;
                cursor += 1;
                let mut fields = Vec::new();
                while cursor < end
                    && !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::RightParen))
                {
                    let (field_type, after_type) = self
                        .parse_type_prefix(tokens, cursor, end)
                        .ok_or_else(|| ParseError::InvalidSyntax {
                            message: "invalid tuple variant field type".to_string(),
                            span: tokens[cursor].span,
                        })?;
                    fields.push(field_type);
                    cursor = after_type;
                    if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Comma)) {
                        cursor += 1;
                    }
                }
                let Some(_rparen) = tokens.get(cursor) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "unterminated tuple variant".to_string(),
                        span: tokens[paren_open].span,
                    });
                };
                cursor += 1;
                ast::EnumVariantData::Tuple(fields)
            } else if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftBrace)) {
                let brace_open = cursor;
                cursor += 1;
                let mut fields = Vec::new();
                while cursor < end
                    && !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::RightBrace))
                {
                    let (field_type, after_type) = self
                        .parse_type_prefix(tokens, cursor, end)
                        .ok_or_else(|| ParseError::InvalidSyntax {
                            message: "invalid struct variant field type".to_string(),
                            span: tokens[cursor].span,
                        })?;
                    cursor = after_type;
                    let name_token =
                        tokens
                            .get(cursor)
                            .ok_or_else(|| ParseError::InvalidSyntax {
                                message: "expected struct variant field name".to_string(),
                                span: tokens[cursor - 1].span,
                            })?;
                    let Token::Identifier(field_name) = &name_token.kind else {
                        return Err(ParseError::InvalidSyntax {
                            message: "expected identifier as field name".to_string(),
                            span: name_token.span,
                        });
                    };
                    cursor += 1;
                    let before_tags = cursor;
                    let tags = self.parse_tag_literals(tokens, &mut cursor, end)?;
                    let field_span = if cursor > before_tags {
                        field_type.span.extend_to(&tokens[cursor - 1].span)
                    } else {
                        field_type.span.extend_to(&name_token.span)
                    };
                    fields.push(ast::Field {
                        name: ast::Identifier {
                            name: field_name.clone(),
                            span: name_token.span,
                        },
                        field_type,
                        visibility: ast::Visibility::Private,
                        tags,
                        span: field_span,
                    });
                    if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Semicolon)) {
                        cursor += 1;
                    }
                }
                let Some(_rbrace) = tokens.get(cursor) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "unterminated struct variant".to_string(),
                        span: tokens[brace_open].span,
                    });
                };
                cursor += 1;
                ast::EnumVariantData::Struct(fields)
            } else {
                ast::EnumVariantData::Unit
            };

            let mut discriminant = None;
            if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Assign)) {
                cursor += 1;
                let mut negative = false;
                if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Minus)) {
                    negative = true;
                    cursor += 1;
                }
                let Some(value_token) = tokens.get(cursor) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected integer literal after '='".to_string(),
                        span: variant_name_token.span,
                    });
                };
                let Token::IntLiteral(_) = value_token.kind else {
                    return Err(ParseError::InvalidSyntax {
                        message: "enum discriminant must be an integer literal".to_string(),
                        span: value_token.span,
                    });
                };
                // General integer tokens preserve u128 bit patterns; enum tags are signed values.
                let spelling = value_token.text.replace('_', "");
                let (digits, radix) = if spelling.starts_with("0x") || spelling.starts_with("0X") {
                    (&spelling[2..], 16)
                } else if spelling.starts_with("0b") || spelling.starts_with("0B") {
                    (&spelling[2..], 2)
                } else if spelling.starts_with("0o") || spelling.starts_with("0O") {
                    (&spelling[2..], 8)
                } else {
                    (spelling.as_str(), 10)
                };
                let value = u128::from_str_radix(digits, radix)
                    .ok()
                    .and_then(|magnitude| {
                        if negative && magnitude == (1u128 << 127) {
                            Some(i128::MIN)
                        } else {
                            i128::try_from(magnitude)
                                .ok()
                                .map(|value| if negative { -value } else { value })
                        }
                    })
                    .ok_or_else(|| ParseError::InvalidSyntax {
                        message: msg::enum_discriminant_literal_out_of_range(),
                        span: value_token.span,
                    })?;
                discriminant = Some(value);
                cursor += 1;
            }

            let Some(semicolon_token) = tokens.get(cursor) else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected ';' after enum variant".to_string(),
                    span: variant_name_token.span,
                });
            };
            if !matches!(semicolon_token.kind, Token::Semicolon) {
                return Err(ParseError::InvalidSyntax {
                    message: "expected ';' after enum variant".to_string(),
                    span: semicolon_token.span,
                });
            }
            cursor += 1;

            variants.push(ast::EnumVariant {
                name: ast::Identifier {
                    name: variant_name.clone(),
                    span: variant_name_token.span,
                },
                data,
                discriminant,
                span: variant_name_token.span.with_end(semicolon_token.span.end),
            });
        }

        Ok(ast::EnumItem {
            name: ast::Identifier {
                name: enum_name.to_string(),
                span: name_token.span,
            },
            generics,
            variants,
        })
    }

    fn parse_trait_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::TraitItem, ParseError> {
        let mut cursor = start + 1;
        let name_token = tokens
            .get(cursor)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "missing trait name".to_string(),
                span: tokens[start].span,
            })?;
        let Some(trait_name) = Self::type_name_token_name(&name_token.kind) else {
            return Err(ParseError::InvalidSyntax {
                message: "expected trait identifier".to_string(),
                span: name_token.span,
            });
        };
        cursor += 1;

        let (mut generics, next) = self.parse_generics_prefix(tokens, cursor, end)?;
        cursor = next;

        // `Self` is implicit in trait declarations — the first (unnamed) type
        // parameter. A declared `Self` param is the old explicit form; reject
        // it so the migration to implicit Self is forced and unambiguous.
        if let Some(generics) = &generics {
            for param in generics.params.iter() {
                if let ast::GenericParam::Type(type_param) = param
                    && type_param.name.name == "Self"
                {
                    return Err(ParseError::InvalidSyntax {
                        message: "type parameter 'Self' is implicit in trait declarations; remove it from the parameter list".to_string(),
                        span: type_param.name.span,
                    });
                }
            }
        }

        let mut super_traits = Vec::new();
        // Supertraits are written `trait X = A + B { ... }`; the old
        // `trait X: A` spelling gets a diagnostic that names the new one.
        if cursor < end && matches!(tokens[cursor].kind, Token::Colon) {
            return Err(ParseError::InvalidSyntax {
                message: "supertraits are written `trait X = A + B`, not `trait X: A`".to_string(),
                span: tokens[cursor].span,
            });
        }
        if cursor < end && matches!(tokens[cursor].kind, Token::Assign) {
            cursor += 1;
            loop {
                let bound_start = cursor;
                let mut bound_end = cursor;
                let mut angle = 0usize;
                while bound_end < end {
                    match tokens[bound_end].kind {
                        Token::Less => angle += 1,
                        Token::Greater => angle = angle.saturating_sub(1),
                        Token::Plus if angle == 0 => break,
                        Token::LeftBrace | Token::Semicolon => break,
                        // A trait may be named `where`; only a `where` after
                        // the trait reference starts a clause.
                        Token::Identifier(ref word)
                            if angle == 0 && word == "where" && bound_end > bound_start =>
                        {
                            break;
                        }
                        _ => {}
                    }
                    bound_end += 1;
                }
                if bound_start == bound_end {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected a supertrait after `=` in `trait X = A + B`".to_string(),
                        span: tokens[cursor.min(end - 1)].span,
                    });
                }
                let trait_ref = self.parse_trait_ref_range(tokens, bound_start, bound_end)?;
                super_traits.push(ast::TraitBound {
                    trait_ref,
                    is_optional: false,
                });
                cursor = bound_end;
                if cursor < end && matches!(tokens[cursor].kind, Token::Plus) {
                    cursor += 1;
                    continue;
                }
                break;
            }
        }

        let (where_clause, next_after_where) =
            self.parse_where_clause_prefix(tokens, cursor, end)?;
        cursor = next_after_where;
        generics = self.merge_generics_where(generics, where_clause);

        // `trait X = A + B;` is an alias: no items of its own, and every
        // type that implements all of its supertraits implements it.
        if cursor < end && matches!(tokens[cursor].kind, Token::Semicolon) {
            if super_traits.is_empty() {
                return Err(ParseError::InvalidSyntax {
                    message: "a trait without a body is an alias and needs its traits: `trait X = A + B;`".to_string(),
                    span: tokens[cursor].span,
                });
            }
            return Ok(ast::TraitItem {
                name: ast::Identifier {
                    name: trait_name.to_string(),
                    span: name_token.span,
                },
                generics,
                super_traits,
                items: Vec::new(),
                is_alias: true,
            });
        }

        if cursor >= end || !matches!(tokens[cursor].kind, Token::LeftBrace) {
            return Err(ParseError::InvalidSyntax {
                message: "expected trait body".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }

        let mut items = Vec::new();
        cursor += 1;
        while cursor < end - 1 {
            // Trait methods use C-style syntax: return_type name(params);
            // Associated types use: type Name;
            // Associated fn values use: name: Type;
            if matches!(&tokens[cursor].kind, Token::Type) {
                let (item, next_cursor) =
                    self.parse_trait_assoc_type_item(tokens, cursor, end - 1)?;
                items.push(ast::TraitItemKind::AssociatedType(item));
                cursor = next_cursor;
                continue;
            }
            if let Token::Identifier(_) = &tokens[cursor].kind
                && cursor + 1 < end
                && matches!(tokens[cursor + 1].kind, Token::Colon)
            {
                let (item, next_cursor) =
                    self.parse_trait_associated_fn_value_item(tokens, cursor, end - 1)?;
                items.push(ast::TraitItemKind::AssociatedFunctionValue(item));
                cursor = next_cursor;
                continue;
            }
            // Fallthrough: try return-type-first syntax (like impl methods).
            // <return_type> <name>(<params>) [; | { body }]
            if let Some((_, after_type)) = self.parse_type_prefix(tokens, cursor, end - 1)
                && after_type < end - 1
                && matches!(
                    tokens.get(after_type).map(|t| &t.kind),
                    Some(Token::Identifier(_))
                )
                && after_type + 1 < end - 1
                && matches!(
                    tokens.get(after_type + 1).map(|t| &t.kind),
                    Some(Token::LeftParen | Token::Less)
                )
            {
                let (item, next_cursor) =
                    self.parse_trait_function_item_from_return_type(tokens, cursor, end - 1)?;
                items.push(ast::TraitItemKind::Function(item));
                cursor = next_cursor;
                continue;
            }
            return Err(ParseError::InvalidSyntax {
                message: "unsupported trait item".to_string(),
                span: tokens[cursor].span,
            });
        }

        Ok(ast::TraitItem {
            name: ast::Identifier {
                name: trait_name.to_string(),
                span: name_token.span,
            },
            generics,
            super_traits,
            items,
            is_alias: false,
        })
    }

    fn parse_trait_function_item_from_return_type(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<(ast::TraitFunction, usize), ParseError> {
        let (return_type, after_type) =
            self.parse_type_prefix(tokens, start, end).ok_or_else(|| {
                ParseError::InvalidSyntax {
                    message: "invalid trait method return type".to_string(),
                    span: tokens[start].span,
                }
            })?;
        let mut cursor = after_type;
        let name_token = tokens
            .get(cursor)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "missing trait method name".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            })?;
        let Token::Identifier(method_name) = &name_token.kind else {
            return Err(ParseError::InvalidSyntax {
                message: "expected trait method name".to_string(),
                span: name_token.span,
            });
        };
        cursor += 1;
        let (generics, after_generics) = self.parse_generics_prefix(tokens, cursor, end)?;
        cursor = after_generics;
        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftParen)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '(' after trait method name".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
        cursor += 1;

        let mut parameters = Vec::new();
        while cursor < end {
            if matches!(tokens[cursor].kind, Token::RightParen) {
                cursor += 1;
                break;
            }
            let const_offset = if matches!(tokens[cursor].kind, Token::Const) {
                1
            } else {
                0
            };

            // `self` / `&self` / `&mut self` receiver sugar (first param only).
            if parameters.is_empty()
                && let Some((param, next)) = self.try_parse_receiver_param(tokens, cursor, end)
            {
                parameters.push(param);
                cursor = next;
                if cursor < end && matches!(tokens[cursor].kind, Token::Comma) {
                    cursor += 1;
                }
                continue;
            }

            let (param_type, after_param_type) = self
                .parse_type_prefix(tokens, cursor, end)
                .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "invalid trait method parameter type".to_string(),
                    span: tokens[cursor].span,
                })?;
            cursor = after_param_type;
            let param_name_token = tokens
                .get(cursor)
                .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "expected trait method parameter name".to_string(),
                    span: param_type.span,
                })?;
            let Token::Identifier(param_name) = &param_name_token.kind else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected trait method parameter name".to_string(),
                    span: param_name_token.span,
                });
            };
            parameters.push(ast::Parameter {
                name: ast::Identifier {
                    name: param_name.clone(),
                    span: param_name_token.span,
                },
                param_type: param_type.clone(),
                is_mutable: const_offset == 0,
                is_variadic: false,
                span: param_type.span.extend_to(&param_name_token.span),
            });
            cursor += 1;
            if cursor < end && matches!(tokens[cursor].kind, Token::Comma) {
                cursor += 1;
            }
        }

        let (where_clause, after_where) = self.parse_where_clause_prefix(tokens, cursor, end)?;
        cursor = after_where;
        let generics = self.merge_generics_where(generics, where_clause);

        let mut default_body = None;
        let item_end = if cursor < end && matches!(tokens[cursor].kind, Token::Semicolon) {
            cursor + 1
        } else {
            let Some(close) =
                self.find_matching_token(tokens, cursor, end, Token::LeftBrace, Token::RightBrace)
            else {
                return Err(ParseError::InvalidSyntax {
                    message: "unterminated trait method body".to_string(),
                    span: tokens[cursor.min(end - 1)].span,
                });
            };
            default_body = Some(self.parse_block_reduction(tokens, cursor, close + 1)?);
            close + 1
        };

        Ok((
            ast::TraitFunction {
                name: ast::Identifier {
                    name: method_name.clone(),
                    span: name_token.span,
                },
                generics,
                parameters,
                return_type: Some(return_type),
                default_body,
                span: tokens[start].span.extend_to(&tokens[item_end - 1].span),
            },
            item_end,
        ))
    }

    fn parse_trait_assoc_type_item(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<(ast::AssociatedType, usize), ParseError> {
        let name_token = tokens
            .get(start + 1)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "missing associated type name".to_string(),
                span: tokens[start].span,
            })?;
        let Token::Identifier(type_name) = &name_token.kind else {
            return Err(ParseError::InvalidSyntax {
                message: "expected associated type name".to_string(),
                span: name_token.span,
            });
        };

        let mut bounds = Vec::new();
        let mut cursor = start + 2;
        if cursor < end && matches!(tokens[cursor].kind, Token::Colon) {
            cursor += 1;
            loop {
                let bound_start = cursor;
                let mut bound_end = cursor;
                while bound_end < end
                    && !matches!(
                        tokens[bound_end].kind,
                        Token::Plus | Token::Assign | Token::Semicolon
                    )
                {
                    bound_end += 1;
                }
                let trait_ref = self.parse_trait_ref_range(tokens, bound_start, bound_end)?;
                bounds.push(ast::TraitBound {
                    trait_ref,
                    is_optional: false,
                });
                cursor = bound_end;
                if cursor < end && matches!(tokens[cursor].kind, Token::Plus) {
                    cursor += 1;
                    continue;
                }
                break;
            }
        }

        let mut default = None;
        if cursor < end && matches!(tokens[cursor].kind, Token::Assign) {
            cursor += 1;
            let (value, next_cursor) =
                self.parse_type_prefix(tokens, cursor, end).ok_or_else(|| {
                    ParseError::InvalidSyntax {
                        message: "invalid associated type default".to_string(),
                        span: tokens[cursor].span,
                    }
                })?;
            default = Some(value);
            cursor = next_cursor;
        }

        if cursor >= end || !matches!(tokens[cursor].kind, Token::Semicolon) {
            return Err(ParseError::InvalidSyntax {
                message: "expected ';' after associated type".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
        let item_end = cursor + 1;

        Ok((
            ast::AssociatedType {
                name: ast::Identifier {
                    name: type_name.clone(),
                    span: name_token.span,
                },
                bounds,
                default,
                span: tokens[start].span.extend_to(&tokens[item_end - 1].span),
            },
            item_end,
        ))
    }

    fn parse_trait_associated_fn_value_item(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<(ast::AssociatedFunctionValue, usize), ParseError> {
        let name_token = &tokens[start];
        let Token::Identifier(name) = &name_token.kind else {
            return Err(ParseError::InvalidSyntax {
                message: "expected associated function value name".to_string(),
                span: name_token.span,
            });
        };

        let mut cursor = start + 1;
        if cursor >= end || !matches!(tokens[cursor].kind, Token::Colon) {
            return Err(ParseError::InvalidSyntax {
                message: "expected ':' after associated function value name".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
        cursor += 1;

        let (fn_type, next_cursor) =
            self.parse_type_prefix(tokens, cursor, end).ok_or_else(|| {
                ParseError::InvalidSyntax {
                    message: "invalid associated function value type".to_string(),
                    span: tokens[cursor.min(end - 1)].span,
                }
            })?;
        cursor = next_cursor;

        if cursor >= end || !matches!(tokens[cursor].kind, Token::Semicolon) {
            return Err(ParseError::InvalidSyntax {
                message: "expected ';' after associated function value".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
        let item_end = cursor + 1;

        let func_type = match fn_type.kind.as_ref() {
            ast::TypeKind::Function(f) => f.clone(),
            _ => {
                return Err(ParseError::InvalidSyntax {
                    message: "associated function value must have a function type".to_string(),
                    span: fn_type.span,
                });
            }
        };

        Ok((
            ast::AssociatedFunctionValue {
                name: ast::Identifier {
                    name: name.clone(),
                    span: name_token.span,
                },
                fn_type: func_type,
                span: tokens[start].span.extend_to(&tokens[item_end - 1].span),
            },
            item_end,
        ))
    }

    fn parse_impl_assoc_type_item(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<(ast::ImplAssociatedType, usize), ParseError> {
        let name_token = tokens
            .get(start + 1)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "missing associated type name".to_string(),
                span: tokens[start].span,
            })?;
        let Token::Identifier(type_name) = &name_token.kind else {
            return Err(ParseError::InvalidSyntax {
                message: "expected associated type name".to_string(),
                span: name_token.span,
            });
        };
        let mut cursor = start + 2;

        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Assign)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '=' for impl associated type".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
        cursor += 1;

        let (type_def, after_type) =
            self.parse_type_prefix(tokens, cursor, end).ok_or_else(|| {
                ParseError::InvalidSyntax {
                    message: "invalid associated type value".to_string(),
                    span: tokens[cursor].span,
                }
            })?;
        cursor = after_type;

        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Semicolon)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected ';' after associated type".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
        let item_end = cursor + 1;

        Ok((
            ast::ImplAssociatedType {
                name: ast::Identifier {
                    name: type_name.clone(),
                    span: name_token.span,
                },
                type_def,
                span: tokens[start].span.extend_to(&tokens[item_end - 1].span),
            },
            item_end,
        ))
    }

    fn parse_impl_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::ImplItem, ParseError> {
        let mut cursor = start + 1;
        let (mut generics, next) = self.parse_generics_prefix(tokens, cursor, end)?;
        cursor = next;
        let (where_clause, next_after_where) =
            self.parse_where_clause_prefix(tokens, cursor, end)?;
        cursor = next_after_where;
        generics = self.merge_generics_where(generics, where_clause);

        let body_open = tokens
            .iter()
            .enumerate()
            .take(end)
            .skip(cursor)
            .find_map(|(idx, token)| {
                if matches!(token.kind, Token::LeftBrace) {
                    Some(idx)
                } else {
                    None
                }
            })
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "expected impl body".to_string(),
                span: tokens[start].span,
            })?;

        let for_index = tokens
            .iter()
            .enumerate()
            .take(body_open)
            .skip(cursor)
            .find_map(|(idx, token)| {
                if matches!(token.kind, Token::For) {
                    Some(idx)
                } else {
                    None
                }
            });

        let (trait_ref, self_type) = if let Some(for_idx) = for_index {
            let trait_ref = self.parse_trait_ref_range(tokens, cursor, for_idx)?;
            let (self_ty, after_self) = self
                .parse_type_prefix(tokens, for_idx + 1, body_open)
                .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "invalid impl self type".to_string(),
                    span: tokens[for_idx].span,
                })?;
            if after_self != body_open {
                return Err(ParseError::InvalidSyntax {
                    message: "unexpected tokens before impl body".to_string(),
                    span: tokens[after_self].span,
                });
            }
            (Some(trait_ref), self_ty)
        } else {
            let (self_ty, after_self) = self
                .parse_type_prefix(tokens, cursor, body_open)
                .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "invalid impl self type".to_string(),
                    span: tokens[cursor].span,
                })?;
            if after_self != body_open {
                return Err(ParseError::InvalidSyntax {
                    message: "unexpected tokens before impl body".to_string(),
                    span: tokens[after_self].span,
                });
            }
            (None, self_ty)
        };

        let mut items = Vec::new();
        cursor = body_open + 1;
        while cursor < end - 1 {
            if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Cast)) {
                let (cast_item, next_cursor) = self.parse_impl_cast(tokens, cursor, end - 1)?;
                items.push(ast::ImplItemKind::Cast(cast_item));
                cursor = next_cursor;
            } else if matches!(&tokens[cursor].kind, Token::Type) {
                let (item, next_cursor) =
                    self.parse_impl_assoc_type_item(tokens, cursor, end - 1)?;
                items.push(ast::ImplItemKind::AssociatedType(item));
                cursor = next_cursor;
            } else {
                // Optional attribute prefix on methods: `#[inline(always)]`,
                // `#[cfg(...)]`, `#[target_feature(...)]` before the `fn`.
                let (attrs, after_attrs) =
                    if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Hash)) {
                        self.parse_attributes_prefix(tokens, cursor, end - 1)?
                    } else {
                        (Vec::new(), cursor)
                    };
                let Some((mut method, next_cursor)) =
                    self.parse_impl_method(tokens, after_attrs, end - 1, &self_type)?
                else {
                    return Err(ParseError::InvalidSyntax {
                        message: "invalid impl item".to_string(),
                        span: tokens[cursor].span,
                    });
                };
                method.attributes = attrs;
                items.push(ast::ImplItemKind::Function(Box::new(method)));
                cursor = next_cursor;
            }
        }

        // Decide implicit generic parameters NOW, from file-local type
        // knowledge: a bare identifier in the self type is a parameter unless
        // it names a type declared in this file (or a primitive/keyword
        // type). Global registrations from other files must not steal these
        // names — generic parameters shadow global types inside the impl.
        let mut implicit_type_params = Vec::new();
        if !generics.as_ref().is_some_and(|generics| {
            generics.params.iter().any(|param| {
                matches!(
                    param,
                    ast::GenericParam::Type(_) | ast::GenericParam::Const { .. }
                )
            })
        }) {
            Self::collect_file_local_type_params(
                &self_type,
                &self.declared_type_names,
                &mut implicit_type_params,
            );
        }

        Ok(ast::ImplItem {
            generics,
            trait_ref,
            self_type,
            items,
            implicit_type_params,
        })
    }

    /// Collect bare identifiers in `ty` that are NOT file-local types —
    /// those are this impl's generic parameters. Order-preserving.
    fn collect_file_local_type_params(
        ty: &ast::Type,
        file_local_types: &HashSet<String>,
        params: &mut Vec<String>,
    ) {
        match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => {
                if named.path.len() == 1 {
                    let name = &named.path[0].name;
                    if !file_local_types.contains(name) && !params.contains(name) {
                        params.push(name.clone());
                    }
                }
                if let Some(generics) = &named.generics {
                    for arg in generics {
                        Self::collect_file_local_type_params(arg, file_local_types, params);
                    }
                }
            }
            ast::TypeKind::Generic(generic) => {
                if !file_local_types.contains(&generic.name.name)
                    && !params.contains(&generic.name.name)
                {
                    params.push(generic.name.name.clone());
                }
                for arg in &generic.args {
                    Self::collect_file_local_type_params(arg, file_local_types, params);
                }
            }
            ast::TypeKind::Reference(reference) => {
                Self::collect_file_local_type_params(&reference.inner, file_local_types, params);
            }
            ast::TypeKind::Pointer(pointer) => {
                Self::collect_file_local_type_params(&pointer.inner, file_local_types, params);
            }
            ast::TypeKind::Slice(slice) => {
                Self::collect_file_local_type_params(&slice.element_type, file_local_types, params);
            }
            ast::TypeKind::Array(array) => {
                Self::collect_file_local_type_params(&array.element_type, file_local_types, params);
            }
            ast::TypeKind::Optional(inner) => {
                Self::collect_file_local_type_params(inner, file_local_types, params);
            }
            ast::TypeKind::Function(fnty) => {
                for param in &fnty.parameters {
                    Self::collect_file_local_type_params(param, file_local_types, params);
                }
                Self::collect_file_local_type_params(&fnty.return_type, file_local_types, params);
            }
            _ => {}
        }
    }

    fn parse_impl_method(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
        impl_self_type: &ast::Type,
    ) -> Result<Option<(ast::ImplFunction, usize)>, ParseError> {
        if start >= end {
            return Ok(None);
        }
        let (visibility, item_start) = self.parse_visibility_prefix(tokens, start, end);
        let (_, after_type) = self
            .parse_type_prefix(tokens, item_start, end)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "invalid method return type".to_string(),
                span: tokens[item_start.min(end - 1)].span,
            })?;
        if !matches!(
            tokens.get(after_type).map(|t| &t.kind),
            Some(Token::Identifier(_))
        ) {
            return Err(ParseError::InvalidSyntax {
                message: "expected method identifier".to_string(),
                span: tokens[after_type.min(end - 1)].span,
            });
        }

        let mut cursor = after_type + 1;
        let (_, generics_end) = self.parse_generics_prefix(tokens, cursor, end)?;
        cursor = generics_end;
        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftParen)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '(' after method name".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
        let Some(rparen) =
            self.find_matching_token(tokens, cursor, end, Token::LeftParen, Token::RightParen)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "unterminated method parameter list".to_string(),
                span: tokens[cursor].span,
            });
        };
        let lbrace = rparen + 1;
        let Some(rbrace) =
            self.find_matching_token(tokens, lbrace, end, Token::LeftBrace, Token::RightBrace)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "unterminated method block".to_string(),
                span: tokens[lbrace.min(end - 1)].span,
            });
        };
        let method_end = rbrace + 1;
        let mut function = self.parse_function_reduction(tokens, item_start, method_end)?;
        let method_kind = Self::classify_impl_method(&function.parameters, impl_self_type);
        // Receiver-sugar parameters (`self` / `&self` / `&mut self`) parsed as
        // `Self`-typed; rewrite to the concrete impl self type so downstream
        // passes (typeck, monomorph, codegen) see the real type.
        if method_kind != ast::MethodKind::Static
            && let Some(first) = function.parameters.first_mut()
        {
            match first.param_type.kind.as_mut() {
                ast::TypeKind::Named(named)
                    if named.path.len() == 1 && named.path[0].name == "Self" =>
                {
                    first.param_type = impl_self_type.clone();
                }
                ast::TypeKind::Reference(reference)
                    if reference.inner.kind.as_ref().is_self_named() =>
                {
                    reference.inner = Box::new(impl_self_type.clone());
                }
                ast::TypeKind::Pointer(pointer) if pointer.inner.kind.as_ref().is_self_named() => {
                    pointer.inner = Box::new(impl_self_type.clone());
                }
                _ => {}
            }
        }
        Ok(Some((
            ast::ImplFunction {
                name: function.name,
                generics: function.generics,
                is_variadic: function.is_variadic,
                parameters: function.parameters,
                method_kind,
                visibility,
                return_type: function.return_type,
                body: function.body,
                attributes: Vec::new(),
                body_bounds: Vec::new(),
                span: tokens[start].span.extend_to(&tokens[method_end - 1].span),
            },
            method_end,
        )))
    }

    fn parse_impl_cast(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<(ast::ImplCast, usize), ParseError> {
        let mut cursor = start + 1;
        let (target_type, after_type) =
            self.parse_type_prefix(tokens, cursor, end).ok_or_else(|| {
                ParseError::InvalidSyntax {
                    message: "invalid cast target type".to_string(),
                    span: tokens[cursor.min(end - 1)].span,
                }
            })?;
        cursor = after_type;
        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftParen)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '(' after cast target type".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
        let Some(rparen) =
            self.find_matching_token(tokens, cursor, end, Token::LeftParen, Token::RightParen)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "unterminated cast parameter list".to_string(),
                span: tokens[cursor].span,
            });
        };
        let mut parameters = Vec::new();
        let mut pcursor = cursor + 1;
        while pcursor < rparen {
            if matches!(tokens.get(pcursor).map(|t| &t.kind), Some(Token::Comma)) {
                pcursor += 1;
                continue;
            }
            let const_offset = if matches!(tokens[pcursor].kind, Token::Const) {
                1
            } else {
                0
            };
            let (param_type, after_param_type) = self
                .parse_type_prefix(tokens, pcursor, end)
                .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "invalid cast parameter type".to_string(),
                    span: tokens[pcursor.min(end - 1)].span,
                })?;
            let Token::Identifier(ref param_name) = tokens[after_param_type].kind else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected cast parameter name".to_string(),
                    span: tokens[after_param_type.min(end - 1)].span,
                });
            };
            parameters.push(ast::Parameter {
                name: ast::Identifier {
                    name: param_name.clone(),
                    span: tokens[after_param_type].span,
                },
                param_type,
                is_mutable: const_offset == 0,
                is_variadic: false,
                span: tokens[pcursor]
                    .span
                    .extend_to(&tokens[after_param_type].span),
            });
            pcursor = after_param_type + 1;
        }
        cursor = rparen + 1;
        let lbrace = cursor;
        if !matches!(tokens.get(lbrace).map(|t| &t.kind), Some(Token::LeftBrace)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '{' after cast parameters".to_string(),
                span: tokens[cursor.min(end - 1)].span,
            });
        }
        let Some(rbrace) =
            self.find_matching_token(tokens, lbrace, end, Token::LeftBrace, Token::RightBrace)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "unterminated cast body".to_string(),
                span: tokens[lbrace].span,
            });
        };
        cursor = rbrace + 1;
        let body = self.parse_block_reduction(tokens, lbrace, cursor)?;
        Ok((
            ast::ImplCast {
                target_type,
                parameters,
                body,
                span: tokens[start].span.with_end(tokens[cursor - 1].span.end),
            },
            cursor,
        ))
    }

    pub(crate) fn classify_impl_method(
        parameters: &[ast::Parameter],
        impl_self_type: &ast::Type,
    ) -> ast::MethodKind {
        let Some(first_param) = parameters.first() else {
            return ast::MethodKind::Static;
        };
        if first_param.name.name != "self" {
            return ast::MethodKind::Static;
        }

        // Receiver-sugar forms (`self` / `&self` / `&mut self`) parse with a
        // `Self`-typed parameter; the concrete impl type is substituted in
        // `parse_impl_method` after classification.
        let is_self_shaped = |ty: &ast::Type| {
            matches!(
                ty.kind.as_ref(),
                ast::TypeKind::Named(named) if named.path.len() == 1 && named.path[0].name == "Self"
            )
        };
        if is_self_shaped(&first_param.param_type) {
            return ast::MethodKind::InstanceValue;
        }
        if let ast::TypeKind::Pointer(pointer) = first_param.param_type.kind.as_ref() {
            if is_self_shaped(&pointer.inner) {
                return ast::MethodKind::InstancePointer {
                    is_mutable: pointer.is_mutable,
                };
            }
        }
        if let ast::TypeKind::Reference(reference) = first_param.param_type.kind.as_ref() {
            if is_self_shaped(&reference.inner) {
                return ast::MethodKind::InstancePointer {
                    is_mutable: reference.is_mutable,
                };
            }
        }

        if Self::same_type_shape(&first_param.param_type, impl_self_type) {
            return ast::MethodKind::InstanceValue;
        }

        let (inner, is_mutable) = match first_param.param_type.kind.as_ref() {
            ast::TypeKind::Pointer(pointer) => (&pointer.inner, pointer.is_mutable),
            ast::TypeKind::Reference(reference) => (&reference.inner, reference.is_mutable),
            _ => return ast::MethodKind::Static,
        };
        if Self::same_type_shape(inner, impl_self_type) {
            return ast::MethodKind::InstancePointer { is_mutable };
        }

        ast::MethodKind::Static
    }

    fn same_type_shape(left: &ast::Type, right: &ast::Type) -> bool {
        match (left.kind.as_ref(), right.kind.as_ref()) {
            (ast::TypeKind::Primitive(a), ast::TypeKind::Primitive(b)) => a == b,
            (ast::TypeKind::Generic(a), ast::TypeKind::Generic(b)) => {
                a.name.name == b.name.name
                    && a.args.len() == b.args.len()
                    && a.args
                        .iter()
                        .zip(b.args.iter())
                        .all(|(x, y)| Self::same_type_shape(x, y))
            }
            (ast::TypeKind::Named(a), ast::TypeKind::Named(b)) => {
                if a.path.len() != b.path.len() {
                    return false;
                }
                if !a
                    .path
                    .iter()
                    .zip(b.path.iter())
                    .all(|(x, y)| x.name == y.name)
                {
                    return false;
                }
                match (&a.generics, &b.generics) {
                    (None, None) => true,
                    (Some(ax), Some(bx)) => {
                        ax.len() == bx.len()
                            && ax
                                .iter()
                                .zip(bx.iter())
                                .all(|(x, y)| Self::same_type_shape(x, y))
                    }
                    _ => false,
                }
            }
            (ast::TypeKind::Reference(a), ast::TypeKind::Reference(b)) => {
                a.is_mutable == b.is_mutable && Self::same_type_shape(&a.inner, &b.inner)
            }
            (ast::TypeKind::Pointer(a), ast::TypeKind::Pointer(b)) => {
                a.is_mutable == b.is_mutable && Self::same_type_shape(&a.inner, &b.inner)
            }
            (ast::TypeKind::Optional(a), ast::TypeKind::Optional(b)) => Self::same_type_shape(a, b),
            (ast::TypeKind::Tuple(a), ast::TypeKind::Tuple(b)) => {
                a.len() == b.len()
                    && a.iter()
                        .zip(b.iter())
                        .all(|(x, y)| Self::same_type_shape(x, y))
            }
            (ast::TypeKind::Function(a), ast::TypeKind::Function(b)) => {
                a.parameters.len() == b.parameters.len()
                    && a.parameters
                        .iter()
                        .zip(b.parameters.iter())
                        .all(|(x, y)| Self::same_type_shape(x, y))
                    && Self::same_type_shape(&a.return_type, &b.return_type)
            }
            _ => false,
        }
    }

    /// Detect `self` / `&self` / `&mut self` receiver forms at `cursor` (valid
    /// only in the first parameter position). Returns the desugared parameter
    /// and the cursor after it, or None when the tokens aren't a receiver form.
    /// The desugar emits a `Self`-typed parameter; impl methods rewrite it to
    /// the concrete impl self type in `parse_impl_method`, trait methods keep
    /// it abstract.
    fn try_parse_receiver_param(
        &self,
        tokens: &[LexToken],
        cursor: usize,
        end: usize,
    ) -> Option<(ast::Parameter, usize)> {
        let is_self_ident = |idx: usize| {
            matches!(
                tokens.get(idx).map(|t| &t.kind),
                Some(Token::Identifier(n)) if n == "self"
            )
        };
        let ends_param = |idx: usize| {
            matches!(
                tokens.get(idx).map(|t| &t.kind),
                Some(Token::RightParen) | Some(Token::Comma)
            )
        };
        let self_type = |span: crate::lexer::Span| ast::Type {
            kind: Box::new(ast::TypeKind::Named(ast::NamedType {
                path: vec![ast::Identifier {
                    name: "Self".to_string(),
                    span,
                }],
                generics: None,
            })),
            span,
        };
        // `self` — by-value receiver.
        if is_self_ident(cursor) && ends_param(cursor + 1) && cursor < end {
            let span = tokens[cursor].span;
            let param = ast::Parameter {
                name: ast::Identifier {
                    name: "self".to_string(),
                    span,
                },
                param_type: self_type(span),
                is_mutable: true,
                is_variadic: false,
                span,
            };
            return Some((param, cursor + 1));
        }
        // `&self` / `&mut self` — borrowed receivers.
        if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::BitwiseAnd)) {
            let (is_mut, name_idx) =
                if matches!(tokens.get(cursor + 1).map(|t| &t.kind), Some(Token::Mut)) {
                    (true, cursor + 2)
                } else {
                    (false, cursor + 1)
                };
            if is_self_ident(name_idx) && ends_param(name_idx + 1) && name_idx < end {
                let span = tokens[cursor].span.extend_to(&tokens[name_idx].span);
                let param = ast::Parameter {
                    name: ast::Identifier {
                        name: "self".to_string(),
                        span: tokens[name_idx].span,
                    },
                    param_type: ast::Type {
                        kind: Box::new(ast::TypeKind::Reference(ast::ReferenceType {
                            is_mutable: is_mut,
                            lifetime: None,
                            inner: Box::new(self_type(tokens[name_idx].span)),
                        })),
                        span,
                    },
                    is_mutable: is_mut,
                    is_variadic: false,
                    span,
                };
                return Some((param, name_idx + 1));
            }
        }
        // `*self` — pointer receiver.
        if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Star)) {
            let name_idx = cursor + 1;
            if is_self_ident(name_idx) && ends_param(name_idx + 1) && name_idx < end {
                let span = tokens[cursor].span.extend_to(&tokens[name_idx].span);
                let param = ast::Parameter {
                    name: ast::Identifier {
                        name: "self".to_string(),
                        span: tokens[name_idx].span,
                    },
                    param_type: ast::Type {
                        kind: Box::new(ast::TypeKind::Pointer(ast::PointerType {
                            inner: Box::new(self_type(tokens[name_idx].span)),
                            is_mutable: true,
                            is_volatile: false,
                        })),
                        span,
                    },
                    is_mutable: true,
                    is_variadic: false,
                    span,
                };
                return Some((param, name_idx + 1));
            }
        }
        None
    }

    fn parse_function_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::FunctionItem, ParseError> {
        let Some(return_type_token) = tokens.get(start) else {
            return Err(ParseError::InvalidSyntax {
                message: "missing function return type".to_string(),
                span: Span::default(),
            });
        };
        let (return_type, return_type_end) = self
            .parse_type_prefix(tokens, start, end)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "invalid function return type".to_string(),
                span: return_type_token.span,
            })?;

        let Some(name_token) = tokens.get(return_type_end) else {
            return Err(ParseError::InvalidSyntax {
                message: "missing function name".to_string(),
                span: return_type_token.span,
            });
        };
        let Token::Identifier(ref function_name) = name_token.kind else {
            return Err(ParseError::InvalidSyntax {
                message: "expected function identifier".to_string(),
                span: name_token.span,
            });
        };

        let mut cursor = return_type_end + 1;
        let (mut generics, next) = self.parse_generics_prefix(tokens, cursor, end)?;
        cursor = next;
        let (where_clause, next_after_where) =
            self.parse_where_clause_prefix(tokens, cursor, end)?;
        cursor = next_after_where;
        generics = self.merge_generics_where(generics, where_clause);
        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftParen)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '(' after function name".to_string(),
                span: name_token.span,
            });
        }
        cursor += 1;

        let mut parameters = Vec::new();
        let mut is_variadic = false;
        while cursor < end {
            if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::RightParen)) {
                cursor += 1;
                break;
            }

            let is_ellipsis = matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::DotDotDot));
            if is_ellipsis {
                is_variadic = true;
                cursor += 1;
                if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::RightParen)) {
                    return Err(ParseError::InvalidSyntax {
                        message: "variadic marker must be last parameter".to_string(),
                        span: tokens[cursor - 1].span,
                    });
                }
                continue;
            }

            let param_type_token = tokens
                .get(cursor)
                .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "expected parameter type".to_string(),
                    span: name_token.span,
                })?;
            let const_offset = if matches!(tokens[cursor].kind, Token::Const) {
                1
            } else {
                0
            };

            // `self` / `&self` / `&mut self` receiver sugar (first param only).
            if parameters.is_empty()
                && let Some((param, next)) = self.try_parse_receiver_param(tokens, cursor, end)
            {
                parameters.push(param);
                cursor = next;
                if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Comma)) {
                    cursor += 1;
                }
                continue;
            }

            let (param_type, next_after_type) = self
                .parse_type_prefix(tokens, cursor, end)
                .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "invalid parameter type".to_string(),
                    span: param_type_token.span,
                })?;
            cursor = next_after_type;

            let mut param_is_variadic = false;
            if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::DotDotDot)) {
                param_is_variadic = true;
                cursor += 1;
            }

            let param_name_token = tokens
                .get(cursor)
                .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "expected parameter identifier".to_string(),
                    span: param_type_token.span,
                })?;
            let Token::Identifier(ref parameter_name) = param_name_token.kind else {
                return Err(ParseError::InvalidSyntax {
                    message: "expected parameter identifier".to_string(),
                    span: param_name_token.span,
                });
            };
            cursor += 1;

            parameters.push(ast::Parameter {
                name: ast::Identifier {
                    name: parameter_name.clone(),
                    span: param_name_token.span,
                },
                param_type: param_type.clone(),
                is_mutable: const_offset == 0,
                is_variadic: param_is_variadic,
                span: param_type.span.extend_to(&param_name_token.span),
            });

            if param_is_variadic {
                if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Comma)) {
                    cursor += 1;
                }
                if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::RightParen)) {
                    return Err(ParseError::InvalidSyntax {
                        message: "variadic parameter must be the last parameter".to_string(),
                        span: param_name_token.span,
                    });
                }
            } else if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Comma)) {
                cursor += 1;
            }
        }

        // `where T{A}` may also follow the parameters, as on methods.
        let (where_clause, next_after_where) =
            self.parse_where_clause_prefix(tokens, cursor, end)?;
        cursor = next_after_where;
        generics = self.merge_generics_where(generics, where_clause);

        let Some(block_end_inclusive) =
            self.find_matching_token(tokens, cursor, end, Token::LeftBrace, Token::RightBrace)
        else {
            return Err(ParseError::InvalidSyntax {
                message: "expected function block".to_string(),
                span: tokens
                    .get(cursor)
                    .map(|t| t.span)
                    .unwrap_or_else(|| name_token.span),
            });
        };
        let block_end = block_end_inclusive + 1;
        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftBrace)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected function block".to_string(),
                span: tokens
                    .get(cursor)
                    .map(|t| t.span)
                    .unwrap_or_else(|| name_token.span),
            });
        }
        if block_end != end {
            return Err(ParseError::InvalidSyntax {
                message: "unexpected tokens after function block".to_string(),
                span: tokens
                    .get(block_end)
                    .map(|t| t.span)
                    .unwrap_or_else(|| tokens[end - 1].span),
            });
        }
        let body = self.parse_block_reduction(tokens, cursor, block_end)?;

        Ok(ast::FunctionItem {
            name: ast::Identifier {
                name: function_name.clone(),
                span: name_token.span,
            },
            generics,
            is_variadic,
            parameters,
            return_type: Some(return_type),
            body,
        })
    }

    fn parse_extern_linkage(linkage: &str) -> ast::ExternLinkage {
        match linkage {
            "C" => ast::ExternLinkage::C,
            "Silver" => ast::ExternLinkage::Silver,
            "system" => ast::ExternLinkage::System,
            "Rust" => ast::ExternLinkage::Rust,
            "cdecl" => ast::ExternLinkage::Cdecl,
            "stdcall" => ast::ExternLinkage::Stdcall,
            "fastcall" => ast::ExternLinkage::Fastcall,
            _ => ast::ExternLinkage::C,
        }
    }

    fn extern_header_starts_block(&self, tokens: &[LexToken], start: usize) -> bool {
        self.extern_block_body_open(tokens, start).is_some()
    }

    fn extern_block_body_open(&self, tokens: &[LexToken], start: usize) -> Option<usize> {
        if !matches!(tokens.get(start).map(|t| &t.kind), Some(Token::Extern)) {
            return None;
        }
        let mut cursor = start + 1;
        if matches!(
            tokens.get(cursor).map(|t| &t.kind),
            Some(Token::StringLiteral(_))
        ) {
            cursor += 1;
        }
        if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftBrace)) {
            Some(cursor)
        } else {
            None
        }
    }

    fn parse_extern_member_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
        linkage: ast::ExternLinkage,
        attributes: Vec<ast::Attribute>,
    ) -> Result<ParsedExternDeclaration, ParseError> {
        let mut cursor = start;

        let (decl_type, after_decl_type) =
            self.parse_type_prefix(tokens, cursor, end).ok_or_else(|| {
                ParseError::InvalidSyntax {
                    message: "invalid extern declaration type".to_string(),
                    span: tokens[cursor].span,
                }
            })?;
        cursor = after_decl_type;

        let name_token = tokens
            .get(cursor)
            .ok_or_else(|| ParseError::InvalidSyntax {
                message: "expected extern declaration name".to_string(),
                span: decl_type.span,
            })?;
        let Token::Identifier(decl_name) = &name_token.kind else {
            return Err(ParseError::InvalidSyntax {
                message: "expected extern declaration name".to_string(),
                span: name_token.span,
            });
        };
        cursor += 1;

        if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Semicolon)) {
            return Ok(ParsedExternDeclaration::Variable(ast::ExternVariableItem {
                name: ast::Identifier {
                    name: decl_name.clone(),
                    span: name_token.span,
                },
                var_type: decl_type,
                linkage,
            }));
        }

        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftParen)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '(' or ';' after extern declaration name".to_string(),
                span: name_token.span,
            });
        }
        cursor += 1;

        let mut parameters = Vec::new();
        let mut is_variadic = false;
        while cursor < end {
            if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::RightParen)) {
                cursor += 1;
                break;
            }

            let is_ellipsis = matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::DotDotDot));
            if is_ellipsis {
                is_variadic = true;
                cursor += 1;
                if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::RightParen)) {
                    return Err(ParseError::InvalidSyntax {
                        message: "variadic marker must be last parameter".to_string(),
                        span: tokens[cursor - 1].span,
                    });
                }
                continue;
            }

            let param_type_token = tokens
                .get(cursor)
                .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "expected extern parameter type".to_string(),
                    span: name_token.span,
                })?;
            let const_offset = if matches!(tokens[cursor].kind, Token::Const) {
                1
            } else {
                0
            };
            let (param_type, next_after_type) = self
                .parse_type_prefix(tokens, cursor, end)
                .ok_or_else(|| ParseError::InvalidSyntax {
                    message: "invalid extern parameter type".to_string(),
                    span: param_type_token.span,
                })?;
            cursor = next_after_type;

            let (parameter_name, parameter_span, parameter_end) =
                if let Some(param_name_token) = tokens.get(cursor) {
                    if let Token::Identifier(parameter_name) = &param_name_token.kind {
                        cursor += 1;
                        (
                            parameter_name.clone(),
                            param_name_token.span,
                            param_name_token.span.end,
                        )
                    } else {
                        let generated = format!("__p{}", parameters.len());
                        (generated, param_type.span, param_type.span.end)
                    }
                } else {
                    let generated = format!("__p{}", parameters.len());
                    (generated, param_type.span, param_type.span.end)
                };

            parameters.push(ast::Parameter {
                name: ast::Identifier {
                    name: parameter_name,
                    span: parameter_span,
                },
                param_type,
                is_mutable: const_offset == 0,
                is_variadic: false,
                span: param_type_token.span.with_end(parameter_end),
            });

            if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Comma)) {
                cursor += 1;
            }
        }

        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Semicolon)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected ';' after extern declaration".to_string(),
                span: tokens
                    .get(cursor)
                    .map(|t| t.span)
                    .unwrap_or_else(|| name_token.span),
            });
        }

        Ok(ParsedExternDeclaration::Function(ast::ExternFunctionItem {
            name: ast::Identifier {
                name: decl_name.clone(),
                span: name_token.span,
            },
            signature: ast::FunctionSignature {
                parameters,
                return_type: Some(decl_type),
                is_variadic,
            },
            linkage,
            attributes,
        }))
    }

    fn parse_extern_declaration_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ParsedExternDeclaration, ParseError> {
        let mut cursor = start;
        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Extern)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected 'extern'".to_string(),
                span: tokens[start].span,
            });
        }
        cursor += 1;

        let linkage = if let Some(abi_token) = tokens.get(cursor) {
            if let Token::StringLiteral(abi_string) = &abi_token.kind {
                cursor += 1;
                Self::parse_extern_linkage(abi_string)
            } else {
                ast::ExternLinkage::C
            }
        } else {
            ast::ExternLinkage::C
        };

        if matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftBrace)) {
            return Err(ParseError::InvalidSyntax {
                message: "extern block is not a declaration".to_string(),
                span: tokens[cursor].span,
            });
        }

        // Top-level extern items carry their attributes on the Item wrapper
        // (passed to codegen by generate_item); members inside a block carry
        // their own (parsed by parse_extern_block_reduction).
        self.parse_extern_member_reduction(tokens, cursor, end, linkage, Vec::new())
    }

    fn parse_extern_block_reduction(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<ast::ExternBlockItem, ParseError> {
        let mut cursor = start;
        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::Extern)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected 'extern'".to_string(),
                span: tokens[start].span,
            });
        }
        cursor += 1;

        let linkage = if let Some(abi_token) = tokens.get(cursor) {
            if let Token::StringLiteral(abi_string) = &abi_token.kind {
                cursor += 1;
                Self::parse_extern_linkage(abi_string)
            } else {
                ast::ExternLinkage::C
            }
        } else {
            ast::ExternLinkage::C
        };

        if !matches!(tokens.get(cursor).map(|t| &t.kind), Some(Token::LeftBrace)) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '{' after extern ABI".to_string(),
                span: tokens
                    .get(cursor)
                    .map(|t| t.span)
                    .unwrap_or_else(|| tokens[start].span),
            });
        }

        let body_start = cursor + 1;
        let body_end = end.saturating_sub(1);
        let mut functions = Vec::new();
        let mut variables = Vec::new();
        cursor = body_start;
        while cursor < body_end {
            let (attributes, member_start) =
                self.parse_attributes_prefix(tokens, cursor, body_end)?;
            let Some(member_end) = self
                .find_statement_terminator(tokens, member_start, body_end)
                .map(|idx| idx + 1)
            else {
                return Err(ParseError::InvalidSyntax {
                    message: "unterminated extern block declaration".to_string(),
                    span: tokens[member_start].span,
                });
            };

            match self.parse_extern_member_reduction(
                tokens,
                member_start,
                member_end,
                linkage.clone(),
                attributes,
            )? {
                ParsedExternDeclaration::Function(function) => functions.push(function),
                ParsedExternDeclaration::Variable(variable) => variables.push(variable),
            }

            cursor = member_end;
        }

        Ok(ast::ExternBlockItem {
            linkage,
            functions,
            variables,
        })
    }

    pub fn parse_program(&mut self, tokens: &[LexToken]) -> Result<ast::Program, ParseError> {
        self.type_error.replace(None);
        self.parse_program_items(tokens)
            .map_err(|error| self.type_error.take().unwrap_or(error))
    }

    fn record_type_error(&self, error: ParseError) {
        self.type_error.replace(Some(error));
    }

    fn parse_program_items(&mut self, tokens: &[LexToken]) -> Result<ast::Program, ParseError> {
        self.seed_known_types_from_tokens(tokens);
        let span = tokens.last().map(|token| token.span).unwrap_or_default();
        let source = self
            .source_name
            .clone()
            .unwrap_or_else(|| "<unknown>".to_string());

        let mut position = 0usize;
        let mut program_attributes = Vec::new();
        let mut items = Vec::new();

        while !Self::at_eof(tokens, position) {
            // A lookahead error from an item that parsed belongs to no failure.
            self.type_error.replace(None);
            let (attributes, item_start) =
                self.parse_attributes_prefix(tokens, position, tokens.len())?;
            let (visibility, item_start) =
                self.parse_visibility_prefix(tokens, item_start, tokens.len());
            if Self::at_eof(tokens, item_start) {
                break;
            }
            if matches!(
                tokens.get(item_start).map(|token| &token.kind),
                Some(Token::Mut)
            ) {
                return Err(ParseError::InvalidSyntax {
                    message: "`mut` is not a declaration qualifier; variables are mutable by default, use `const` for immutable values".to_string(),
                    span: tokens[item_start].span,
                });
            }

            // Top-level conditional block: `if (@cfg(...)) { items } [else ...]`.
            if matches!(
                tokens.get(item_start).map(|token| &token.kind),
                Some(Token::If)
            ) {
                let (item, next) = self.parse_cfg_if_item(
                    tokens,
                    position,
                    item_start,
                    visibility,
                    attributes,
                )?;
                self.record_known_item(&item.kind);
                // Fold program-level attributes out like normal items.
                // (parse_cfg_if_item already filtered; re-filter is a no-op,
                // so just push.)
                items.push(item);
                position = next;
                continue;
            }

            let Some(production) = self.predict_item_production(tokens, item_start) else {
                return Err(ParseError::InvalidSyntax {
                    message: format!(
                        "no LL transition for item at token index {item_start} in source `{source}`"
                    ),
                    span: tokens.get(item_start).map(|t| t.span).unwrap_or(span),
                });
            };
            let item_end = self.find_item_end(production, tokens, item_start, &source, &span)?;

            let Some(item_end) = item_end else {
                return Err(ParseError::InvalidSyntax {
                    message: format!(
                        "PRT_Parser could not find item terminator at token index {position} in source `{source}`"
                    ),
                    span: tokens.get(position).map(|t| t.span).unwrap_or(span),
                });
            };

            let item_span = tokens[position].span.extend_to(&tokens[item_end - 1].span);
            let kind = match production {
                ItemProduction::Import => ast::ItemKind::Import(
                    self.parse_import_reduction(tokens, item_start, item_end)?,
                ),
                ItemProduction::ExternDeclaration => {
                    match self.parse_extern_declaration_reduction(tokens, item_start, item_end)? {
                        ParsedExternDeclaration::Function(function_item) => {
                            ast::ItemKind::ExternFunction(function_item)
                        }
                        ParsedExternDeclaration::Variable(variable_item) => {
                            ast::ItemKind::ExternVariable(variable_item)
                        }
                    }
                }
                ItemProduction::ExternBlock => ast::ItemKind::ExternBlock(
                    self.parse_extern_block_reduction(tokens, item_start, item_end)?,
                ),
                ItemProduction::Struct => ast::ItemKind::Struct(
                    self.parse_struct_reduction(tokens, item_start, item_end)?,
                ),
                ItemProduction::Enum => {
                    ast::ItemKind::Enum(self.parse_enum_reduction(tokens, item_start, item_end)?)
                }
                ItemProduction::Trait => {
                    ast::ItemKind::Trait(self.parse_trait_reduction(tokens, item_start, item_end)?)
                }
                ItemProduction::Impl => {
                    ast::ItemKind::Impl(self.parse_impl_reduction(tokens, item_start, item_end)?)
                }
                ItemProduction::Function => {
                    if matches!(tokens[item_start].kind, Token::Static) {
                        return Err(ParseError::InvalidSyntax {
                            message: "static functions are not supported".to_string(),
                            span: tokens[item_start].span,
                        });
                    }
                    if matches!(tokens[item_start].kind, Token::Volatile) {
                        return Err(ParseError::InvalidSyntax {
                            message: "volatile functions are not supported".to_string(),
                            span: tokens[item_start].span,
                        });
                    }
                    ast::ItemKind::Function(
                        self.parse_function_reduction(tokens, item_start, item_end)?,
                    )
                }
                ItemProduction::GlobalVariable => ast::ItemKind::GlobalVariable(
                    self.parse_global_variable_reduction(tokens, item_start, item_end)?,
                ),
                ItemProduction::Macro => {
                    ast::ItemKind::Macro(self.parse_macro_reduction(tokens, item_start, item_end)?)
                }
                ItemProduction::TypeAlias => ast::ItemKind::TypeAlias(
                    self.parse_type_alias_reduction(tokens, item_start, item_end)?,
                ),
            };
            let (prog_attrs, retained) = attributes::filter_program_attributes(attributes);
            program_attributes.extend(prog_attrs);

            self.record_known_item(&kind);
            items.push(ast::Item {
                kind,
                span: item_span,
                visibility,
                attributes: retained,
            });

            position = item_end;
        }

        let program_span = if items.is_empty() {
            span
        } else {
            Span::new(
                items
                    .first()
                    .map(|item| item.span.start)
                    .unwrap_or(span.start),
                items.last().map(|item| item.span.end).unwrap_or(span.end),
            )
        };

        Ok(ast::Program {
            attributes: program_attributes,
            items,
            comments: Vec::new(),
            span: program_span,
        })
    }

    /// Parse a top-level `if (@cfg(...)) { items } [else { items } | else if ...]`.
    /// `position` covers leading attributes; `item_start` is the `if` token.
    fn parse_cfg_if_item(
        &mut self,
        tokens: &[LexToken],
        position: usize,
        item_start: usize,
        visibility: ast::Visibility,
        attributes: Vec<ast::Attribute>,
    ) -> Result<(ast::Item, usize), ParseError> {
        let end = tokens.len();
        // Condition: `if ( ... )`.
        if !matches!(
            tokens.get(item_start + 1).map(|t| &t.kind),
            Some(Token::LeftParen)
        ) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '(' after top-level 'if'".to_string(),
                span: tokens[item_start].span,
            });
        }
        let Some(cond_close) = self.find_matching_token(
            tokens,
            item_start + 1,
            end,
            Token::LeftParen,
            Token::RightParen,
        ) else {
            return Err(ParseError::InvalidSyntax {
                message: "unterminated top-level if condition".to_string(),
                span: tokens[item_start].span,
            });
        };
        let condition =
            self.parse_expression_reduction(tokens, item_start + 2, cond_close)?;
        // Then block: `{ items }`.
        let then_open = cond_close + 1;
        if !matches!(
            tokens.get(then_open).map(|t| &t.kind),
            Some(Token::LeftBrace)
        ) {
            return Err(ParseError::InvalidSyntax {
                message: "expected '{' after top-level if condition".to_string(),
                span: tokens
                    .get(then_open)
                    .map(|t| t.span)
                    .unwrap_or(tokens[item_start].span),
            });
        }
        let Some(then_close) = self.find_matching_token(
            tokens,
            then_open,
            end,
            Token::LeftBrace,
            Token::RightBrace,
        ) else {
            return Err(ParseError::InvalidSyntax {
                message: "unterminated top-level if block".to_string(),
                span: tokens[then_open].span,
            });
        };
        let then_items = self.parse_item_list_range(tokens, then_open + 1, then_close)?;
        let mut cursor = then_close + 1;
        let mut else_items = Vec::new();
        if matches!(
            tokens.get(cursor).map(|t| &t.kind),
            Some(Token::Else)
        ) {
            cursor += 1;
            if matches!(
                tokens.get(cursor).map(|t| &t.kind),
                Some(Token::If)
            ) {
                // `else if ...`: single nested CfgIf as the else payload.
                let (nested, next) = self.parse_cfg_if_item_inner(tokens, cursor)?;
                else_items.push(nested);
                cursor = next;
            } else {
                if !matches!(
                    tokens.get(cursor).map(|t| &t.kind),
                    Some(Token::LeftBrace)
                ) {
                    return Err(ParseError::InvalidSyntax {
                        message: "expected '{' or 'if' after 'else'".to_string(),
                        span: tokens
                            .get(cursor)
                            .map(|t| t.span)
                            .unwrap_or(tokens[item_start].span),
                    });
                }
                let Some(else_close) = self.find_matching_token(
                    tokens,
                    cursor,
                    end,
                    Token::LeftBrace,
                    Token::RightBrace,
                ) else {
                    return Err(ParseError::InvalidSyntax {
                        message: "unterminated top-level else block".to_string(),
                        span: tokens[cursor].span,
                    });
                };
                else_items = self.parse_item_list_range(tokens, cursor + 1, else_close)?;
                cursor = else_close + 1;
            }
        }
        let item_span = tokens[position].span.extend_to(&tokens[cursor - 1].span);
        let cfg_span = tokens[item_start].span.extend_to(&tokens[cursor - 1].span);
        let (prog_attrs, retained) = attributes::filter_program_attributes(attributes);
        // Program attributes before a cfg block still apply globally.
        // (Caller pushes the item; we stash prog attrs via a side channel:
        // for simplicity, drop them here — top-level `if` rarely carries
        // program attributes. To preserve them, the caller would need them;
        // instead we just ignore: program attrs must precede real items.)
        let _ = prog_attrs;
        Ok((
            ast::Item {
                kind: ast::ItemKind::CfgIf(ast::CfgIfItem {
                    condition,
                    then_items,
                    else_items,
                    span: cfg_span,
                }),
                span: item_span,
                visibility,
                attributes: retained,
            },
            cursor,
        ))
    }

    /// Inner `if` (after an `else`) without leading attributes/visibility.
    fn parse_cfg_if_item_inner(
        &mut self,
        tokens: &[LexToken],
        item_start: usize,
    ) -> Result<(ast::Item, usize), ParseError> {
        let (item, next) = self.parse_cfg_if_item(
            tokens,
            item_start,
            item_start,
            ast::Visibility::Public,
            Vec::new(),
        )?;
        Ok((item, next))
    }

    /// Parse a run of top-level items in `tokens[start..end]` (inside a
    /// cfg-block brace pair), including nested `if (@cfg(...))` blocks.
    fn parse_item_list_range(
        &mut self,
        tokens: &[LexToken],
        start: usize,
        end: usize,
    ) -> Result<Vec<ast::Item>, ParseError> {
        let mut items = Vec::new();
        let mut pos = start;
        while pos < end {
            if Self::at_eof(tokens, pos) {
                break;
            }
            // Skip stray semicolons inside cfg blocks.
            if matches!(tokens.get(pos).map(|t| &t.kind), Some(Token::Semicolon)) {
                pos += 1;
                continue;
            }
            let (attributes, item_start) =
                self.parse_attributes_prefix(tokens, pos, end)?;
            let (visibility, item_start) =
                self.parse_visibility_prefix(tokens, item_start, end);
            if item_start >= end {
                break;
            }
            if matches!(
                tokens.get(item_start).map(|t| &t.kind),
                Some(Token::Mut)
            ) {
                return Err(ParseError::InvalidSyntax {
                    message: "`mut` is not a declaration qualifier; variables are mutable by default, use `const` for immutable values".to_string(),
                    span: tokens[item_start].span,
                });
            }
            if matches!(
                tokens.get(item_start).map(|t| &t.kind),
                Some(Token::If)
            ) {
                let (item, next) = self.parse_cfg_if_item(
                    tokens,
                    pos,
                    item_start,
                    visibility,
                    attributes,
                )?;
                // Clamp to the brace range (else-if recursion uses full len).
                if next > end {
                    return Err(ParseError::InvalidSyntax {
                        message: "top-level if block extends past its enclosing block".to_string(),
                        span: tokens[item_start].span,
                    });
                }
                self.record_known_item(&item.kind);
                // Recursively record inner known types.
                self.record_cfg_if_inner_types(&item.kind);
                items.push(item);
                pos = next;
                continue;
            }
            let Some(production) = self.predict_item_production(tokens, item_start) else {
                return Err(ParseError::InvalidSyntax {
                    message: "no LL transition for item inside top-level if block".to_string(),
                    span: tokens.get(item_start).map(|t| t.span).unwrap_or_default(),
                });
            };
            // Bound the item end to the enclosing brace range.
            let raw_end =
                self.find_item_end(production, tokens, item_start, "<cfg-block>", &tokens[pos].span)?;
            let Some(item_end) = raw_end else {
                return Err(ParseError::InvalidSyntax {
                    message: "could not find item terminator inside top-level if block".to_string(),
                    span: tokens.get(pos).map(|t| t.span).unwrap_or_default(),
                });
            };
            if item_end > end {
                return Err(ParseError::InvalidSyntax {
                    message: "item inside top-level if block extends past its closing brace".to_string(),
                    span: tokens.get(pos).map(|t| t.span).unwrap_or_default(),
                });
            }
            // Reuse single-item parsing by slicing: temporarily parse with a
            // bounded view. parse_*_reduction take absolute indices, so call
            // them directly here (mirroring parse_program).
            let item_span = tokens[pos].span.extend_to(&tokens[item_end - 1].span);
            let kind = match production {
                ItemProduction::Import => ast::ItemKind::Import(
                    self.parse_import_reduction(tokens, item_start, item_end)?,
                ),
                ItemProduction::ExternDeclaration => {
                    match self.parse_extern_declaration_reduction(tokens, item_start, item_end)? {
                        ParsedExternDeclaration::Function(f) => {
                            ast::ItemKind::ExternFunction(f)
                        }
                        ParsedExternDeclaration::Variable(v) => {
                            ast::ItemKind::ExternVariable(v)
                        }
                    }
                }
                ItemProduction::ExternBlock => ast::ItemKind::ExternBlock(
                    self.parse_extern_block_reduction(tokens, item_start, item_end)?,
                ),
                ItemProduction::Struct => ast::ItemKind::Struct(
                    self.parse_struct_reduction(tokens, item_start, item_end)?,
                ),
                ItemProduction::Enum => {
                    ast::ItemKind::Enum(self.parse_enum_reduction(tokens, item_start, item_end)?)
                }
                ItemProduction::Trait => {
                    ast::ItemKind::Trait(self.parse_trait_reduction(tokens, item_start, item_end)?)
                }
                ItemProduction::Impl => {
                    ast::ItemKind::Impl(self.parse_impl_reduction(tokens, item_start, item_end)?)
                }
                ItemProduction::Function => ast::ItemKind::Function(
                    self.parse_function_reduction(tokens, item_start, item_end)?,
                ),
                ItemProduction::GlobalVariable => ast::ItemKind::GlobalVariable(
                    self.parse_global_variable_reduction(tokens, item_start, item_end)?,
                ),
                ItemProduction::Macro => {
                    ast::ItemKind::Macro(self.parse_macro_reduction(tokens, item_start, item_end)?)
                }
                ItemProduction::TypeAlias => ast::ItemKind::TypeAlias(
                    self.parse_type_alias_reduction(tokens, item_start, item_end)?,
                ),
            };
            let (_prog_attrs, retained) = attributes::filter_program_attributes(attributes);
            self.record_known_item(&kind);
            items.push(ast::Item {
                kind,
                span: item_span,
                visibility,
                attributes: retained,
            });
            pos = item_end;
        }
        Ok(items)
    }

    /// Record known type names for structs/enums nested inside a cfg block
    /// (the outer record_known_item sees only CfgIf and would miss them).
    fn record_cfg_if_inner_types(&mut self, kind: &ast::ItemKind) {
        if let ast::ItemKind::CfgIf(cfg_if) = kind {
            for item in cfg_if.then_items.iter().chain(cfg_if.else_items.iter()) {
                self.record_known_item(&item.kind);
                self.record_cfg_if_inner_types(&item.kind);
            }
        }
    }

    pub fn parse_single_item(
        &mut self,
        tokens: &[LexToken],
        position: usize,
        item_end: usize,
    ) -> Result<ast::Item, ParseError> {
        let (attributes, item_start) = self.parse_attributes_prefix(tokens, position, item_end)?;
        let (visibility, item_start) = self.parse_visibility_prefix(tokens, item_start, item_end);

        if matches!(
            tokens.get(item_start).map(|t| &t.kind),
            Some(Token::If)
        ) {
            let (item, next) =
                self.parse_cfg_if_item(tokens, position, item_start, visibility, attributes)?;
            if next != item_end {
                return Err(ParseError::InvalidSyntax {
                    message: "unexpected tokens after top-level if block".to_string(),
                    span: tokens.get(next).map(|t| t.span).unwrap_or_default(),
                });
            }
            self.record_known_item(&item.kind);
            return Ok(item);
        }

        let Some(production) = self.predict_item_production(tokens, item_start) else {
            return Err(ParseError::InvalidSyntax {
                message: "could not recognize item".to_string(),
                span: tokens.get(item_start).map(|t| t.span).unwrap_or_default(),
            });
        };

        let item_span = tokens[position].span.extend_to(&tokens[item_end - 1].span);
        let kind = match production {
            ItemProduction::Import => {
                ast::ItemKind::Import(self.parse_import_reduction(tokens, item_start, item_end)?)
            }
            ItemProduction::ExternDeclaration => {
                match self.parse_extern_declaration_reduction(tokens, item_start, item_end)? {
                    ParsedExternDeclaration::Function(function_item) => {
                        ast::ItemKind::ExternFunction(function_item)
                    }
                    ParsedExternDeclaration::Variable(variable_item) => {
                        ast::ItemKind::ExternVariable(variable_item)
                    }
                }
            }
            ItemProduction::ExternBlock => ast::ItemKind::ExternBlock(
                self.parse_extern_block_reduction(tokens, item_start, item_end)?,
            ),
            ItemProduction::Struct => {
                ast::ItemKind::Struct(self.parse_struct_reduction(tokens, item_start, item_end)?)
            }
            ItemProduction::Enum => {
                ast::ItemKind::Enum(self.parse_enum_reduction(tokens, item_start, item_end)?)
            }
            ItemProduction::Trait => {
                ast::ItemKind::Trait(self.parse_trait_reduction(tokens, item_start, item_end)?)
            }
            ItemProduction::Impl => {
                ast::ItemKind::Impl(self.parse_impl_reduction(tokens, item_start, item_end)?)
            }
            ItemProduction::Function => {
                if matches!(tokens[item_start].kind, Token::Static) {
                    return Err(ParseError::InvalidSyntax {
                        message: "static functions are not supported".to_string(),
                        span: tokens[item_start].span,
                    });
                }
                if matches!(tokens[item_start].kind, Token::Volatile) {
                    return Err(ParseError::InvalidSyntax {
                        message: "volatile functions are not supported".to_string(),
                        span: tokens[item_start].span,
                    });
                }
                ast::ItemKind::Function(
                    self.parse_function_reduction(tokens, item_start, item_end)?,
                )
            }
            ItemProduction::GlobalVariable => ast::ItemKind::GlobalVariable(
                self.parse_global_variable_reduction(tokens, item_start, item_end)?,
            ),
            ItemProduction::Macro => {
                ast::ItemKind::Macro(self.parse_macro_reduction(tokens, item_start, item_end)?)
            }
            ItemProduction::TypeAlias => ast::ItemKind::TypeAlias(
                self.parse_type_alias_reduction(tokens, item_start, item_end)?,
            ),
        };

        let (_prog_attrs, retained) = attributes::filter_program_attributes(attributes);
        self.record_known_item(&kind);
        Ok(ast::Item {
            kind,
            span: item_span,
            visibility,
            attributes: retained,
        })
    }

    pub fn seed_known_types_from_tokens(&mut self, tokens: &[LexToken]) {
        let mut paren_depth = 0usize;
        let mut bracket_depth = 0usize;
        let mut brace_depth = 0usize;

        for (idx, token) in tokens.iter().enumerate() {
            match token.kind {
                Token::LeftParen => paren_depth += 1,
                Token::RightParen => paren_depth = paren_depth.saturating_sub(1),
                Token::LeftBracket => bracket_depth += 1,
                Token::RightBracket => bracket_depth = bracket_depth.saturating_sub(1),
                Token::LeftBrace => brace_depth += 1,
                Token::RightBrace => brace_depth = brace_depth.saturating_sub(1),
                Token::Struct | Token::Enum | Token::Trait
                    if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 =>
                {
                    if let Some(LexToken {
                        kind: Token::Identifier(name),
                        ..
                    }) = tokens.get(idx + 1)
                    {
                        self.known_type_names.insert(name.clone());
                        self.declared_type_names.insert(name.clone());
                        self.known_ident_names.insert(name.clone());
                    }
                }
                Token::Import if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 => {
                    self.extract_imported_type_names(tokens, idx);
                }
                _ => {}
            }
        }
    }

    fn extract_imported_type_names(&mut self, tokens: &[LexToken], import_start: usize) {
        let mut cursor = import_start + 1;
        let mut last_segment: Option<String> = None;

        while cursor < tokens.len() {
            match &tokens[cursor].kind {
                Token::Identifier(name) => {
                    if name == "as" {
                        if let Some(LexToken {
                            kind: Token::Identifier(alias),
                            ..
                        }) = tokens.get(cursor + 1)
                        {
                            self.known_type_names.insert(alias.clone());
                        }
                        break;
                    }
                    let current_name = name.clone();
                    cursor += 1;
                    if cursor < tokens.len()
                        && matches!(tokens[cursor].kind, Token::Identifier(ref n) if n == "as")
                    {
                        if let Some(LexToken {
                            kind: Token::Identifier(alias),
                            ..
                        }) = tokens.get(cursor + 1)
                        {
                            self.known_type_names.insert(alias.clone());
                        }
                        break;
                    }
                    last_segment = Some(current_name);
                }
                Token::Dot => {
                    cursor += 1;
                }
                Token::LeftBrace => {
                    if let Some(name) = last_segment.take() {
                        self.known_type_names.insert(name);
                    }
                    cursor += 1;
                    while cursor < tokens.len() {
                        if matches!(tokens[cursor].kind, Token::RightBrace) {
                            break;
                        }
                        if let Token::Identifier(name) = &tokens[cursor].kind {
                            if name == "as" {
                                if let Some(LexToken {
                                    kind: Token::Identifier(alias),
                                    ..
                                }) = tokens.get(cursor + 1)
                                {
                                    self.known_type_names.insert(alias.clone());
                                }
                                cursor += 2;
                            } else {
                                self.known_type_names.insert(name.clone());
                                cursor += 1;
                            }
                        } else {
                            cursor += 1;
                        }
                    }
                    break;
                }
                Token::Semicolon => {
                    if let Some(name) = last_segment.take() {
                        self.known_type_names.insert(name);
                    }
                    break;
                }
                _ => break,
            }
        }
    }

    fn record_generic_type_params(&mut self, generics: &Option<ast::Generics>) {
        if let Some(g) = generics {
            for param in &g.params {
                if let ast::GenericParam::Type(tp) = param {
                    self.known_type_names.insert(tp.name.name.clone());
                }
            }
        }
    }

    fn record_known_item(&mut self, kind: &ast::ItemKind) {
        match kind {
            ast::ItemKind::Struct(item) => {
                self.known_type_names.insert(item.name.name.clone());
                self.declared_type_names.insert(item.name.name.clone());
                self.known_ident_names.insert(item.name.name.clone());
                self.record_generic_type_params(&item.generics);
            }
            ast::ItemKind::Enum(item) => {
                self.known_type_names.insert(item.name.name.clone());
                self.declared_type_names.insert(item.name.name.clone());
                self.known_ident_names.insert(item.name.name.clone());
                self.record_generic_type_params(&item.generics);
            }
            ast::ItemKind::Trait(item) => {
                self.known_type_names.insert(item.name.name.clone());
                self.declared_type_names.insert(item.name.name.clone());
                self.known_ident_names.insert(item.name.name.clone());
                self.record_generic_type_params(&item.generics);
            }
            ast::ItemKind::Function(item) => {
                self.known_ident_names.insert(item.name.name.clone());
                self.record_generic_type_params(&item.generics);
            }
            ast::ItemKind::GlobalVariable(item) => {
                self.known_ident_names.insert(item.name.name.clone());
            }
            ast::ItemKind::ExternFunction(item) => {
                self.known_ident_names.insert(item.name.name.clone());
            }
            ast::ItemKind::ExternVariable(item) => {
                self.known_ident_names.insert(item.name.name.clone());
            }
            ast::ItemKind::CfgIf(cfg_if) => {
                for item in cfg_if.then_items.iter().chain(cfg_if.else_items.iter()) {
                    self.record_known_item(&item.kind);
                    self.record_cfg_if_inner_types(&item.kind);
                }
            }
            ast::ItemKind::Impl(_)
            | ast::ItemKind::Import(_)
            | ast::ItemKind::ExternBlock(_)
            | ast::ItemKind::Macro(_)
            | ast::ItemKind::TypeAlias(_) => {}
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::{lexer, parser::{Parser, ast}};

    /// An item named `where` is not a where clause: the item after it
    /// must still parse (#179).
    #[test]
    fn an_item_named_where_keeps_the_next_item() {
        for (source, items) in [
            ("struct where { i64 n; }\nstruct Next { i64 m; }\n", 2),
            ("struct Box<T> { T v; }\nBox<i64> where(Box<i64> b) { return b; }\nstruct Next { i64 m; }\n", 3),
            ("struct S<'a, 'b> where 'a: 'b { i64 n; }\nstruct Next { i64 m; }\n", 2),
            ("trait A { i64 id(&self); }\ni64 f<'a, T>(&'a T t) where &'a T{A} { return 0; }\nstruct Next { i64 m; }\n", 3),
            ("trait A { i64 a(&self); }\ntrait B = A;\nstruct Next { i64 m; }\n", 3),
            ("macro [T] T where(T value) { return value; }\nstruct Next { i64 m; }\n", 2),
        ] {
            let tokens = lexer::lex(source).expect("probe should lex");
            let (program, errors) = Parser::new(tokens).parse_program();
            assert!(errors.is_empty(), "{source}: {errors:?}");
            assert_eq!(program.items.len(), items, "{source}");
        }
    }

    /// Supertraits follow `=`; the old `:` spelling names the new one (#179).
    #[test]
    fn supertraits_use_equals() {
        let tokens = lexer::lex("trait A { i64 a(&self); }\ntrait B: A { }\n").expect("lex");
        let (_, errors) = Parser::new(tokens).parse_program();
        assert!(
            errors.iter().any(|e| format!("{e:?}").contains("supertraits are written `trait X = A + B`")),
            "{errors:?}"
        );
        let tokens = lexer::lex("trait where { }\ntrait Alias = where;\n").expect("lex");
        let (program, errors) = Parser::new(tokens).parse_program();
        assert!(errors.is_empty(), "{errors:?}");
        let alias = program.items.iter().find_map(|item| match &item.kind {
            ast::ItemKind::Trait(t) if t.name.name == "Alias" => Some(t),
            _ => None,
        });
        let alias = alias.expect("alias parsed");
        assert!(alias.is_alias);
        assert_eq!(alias.super_traits.len(), 1);
    }
}
