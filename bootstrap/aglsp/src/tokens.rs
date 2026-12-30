//! Semantic tokens.

use agc::lexer::Token;
use lsp_types::SemanticTokenType;
use serde::Serialize;
use serde_json::{Value, json};

use crate::client::{TOKEN_MODIFIERS, TOKEN_TYPES};
use crate::index::{DeclKind, Role};
use crate::resolve::{Resolver, Target};
use crate::text::Bytes;

/// The kinds and modifiers one client knows, in the order they are encoded.
#[derive(Debug, Clone, Serialize)]
pub struct Legend {
    #[serde(rename = "tokenTypes")]
    pub types: Vec<&'static str>,
    #[serde(rename = "tokenModifiers")]
    pub modifiers: Vec<&'static str>,
}

impl Legend {
    pub fn new(types: &[&str], modifiers: &[&str]) -> Self {
        Self {
            types: TOKEN_TYPES
                .iter()
                .map(SemanticTokenType::as_str)
                .filter(|name| types.contains(name))
                .collect(),
            modifiers: TOKEN_MODIFIERS
                .iter()
                .map(|modifier| modifier.as_str())
                .filter(|name| modifiers.contains(name))
                .collect(),
        }
    }

    /// The client's number for `kind`, or for the nearest kind it knows.
    fn kind(&self, kind: &SemanticTokenType) -> Option<u32> {
        let find = |name: &str| self.types.iter().position(|known| *known == name);
        let fallback = match kind.as_str() {
            "struct" | "enum" | "typeParameter" => "type",
            "method" => "function",
            "parameter" | "property" | "enumMember" => "variable",
            _ => return find(kind.as_str()).map(|kind| kind as u32),
        };
        find(kind.as_str()).or_else(|| find(fallback)).map(|kind| kind as u32)
    }

    fn modifiers(&self, is_declaration: bool, is_readonly: bool) -> u32 {
        self.modifiers
            .iter()
            .enumerate()
            .filter(|(_, name)| if **name == "readonly" { is_readonly } else { is_declaration })
            .map(|(bit, _)| 1 << bit)
            .sum()
    }
}

fn decl_type(kind: DeclKind) -> SemanticTokenType {
    match kind {
        DeclKind::Function => SemanticTokenType::FUNCTION,
        DeclKind::Method => SemanticTokenType::METHOD,
        DeclKind::Struct => SemanticTokenType::STRUCT,
        DeclKind::Enum => SemanticTokenType::ENUM,
        DeclKind::Trait | DeclKind::TypeAlias => SemanticTokenType::TYPE,
        DeclKind::Macro => SemanticTokenType::MACRO,
        DeclKind::Global | DeclKind::Constant | DeclKind::Local => SemanticTokenType::VARIABLE,
        DeclKind::Field => SemanticTokenType::PROPERTY,
        DeclKind::Variant => SemanticTokenType::ENUM_MEMBER,
        DeclKind::TypeParameter => SemanticTokenType::TYPE_PARAMETER,
        DeclKind::Parameter => SemanticTokenType::PARAMETER,
    }
}

/// The kind of a token that is not a name.
fn lexical_type(token: &Token) -> Option<SemanticTokenType> {
    Some(match token {
        Token::Comment { .. } => SemanticTokenType::COMMENT,
        Token::StringLiteral(_) | Token::CharLiteral(_) => SemanticTokenType::STRING,
        Token::IntLiteral(_) | Token::FloatLiteral(_) | Token::ComplexLiteral(..) => {
            SemanticTokenType::NUMBER
        }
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
        | Token::SelfType => SemanticTokenType::TYPE,
        Token::BoolLiteral(_)
        | Token::Struct
        | Token::Enum
        | Token::Impl
        | Token::Trait
        | Token::Mut
        | Token::Const
        | Token::Static
        | Token::Volatile
        | Token::If
        | Token::Else
        | Token::While
        | Token::For
        | Token::Match
        | Token::Break
        | Token::Continue
        | Token::Return
        | Token::Type
        | Token::Let
        | Token::Defer
        | Token::Import
        | Token::Comptime
        | Token::Cast
        | Token::Move
        | Token::Extern
        | Token::Private
        | Token::Asm
        | Token::As
        | Token::In
        | Token::True
        | Token::False
        | Token::Null
        | Token::Launch
        | Token::Wait
        | Token::Macro => SemanticTokenType::KEYWORD,
        Token::Plus
        | Token::Minus
        | Token::Star
        | Token::Slash
        | Token::Percent
        | Token::Equal
        | Token::NotEqual
        | Token::Less
        | Token::Greater
        | Token::LessEqual
        | Token::GreaterEqual
        | Token::And
        | Token::Or
        | Token::Not
        | Token::Assign
        | Token::FatArrow
        | Token::PlusAssign
        | Token::MinusAssign
        | Token::StarAssign
        | Token::SlashAssign
        | Token::PercentAssign
        | Token::BitwiseAndAssign
        | Token::BitwiseOrAssign
        | Token::BitwiseXorAssign
        | Token::LeftShiftAssign
        | Token::RightShiftAssign
        | Token::BitwiseAnd
        | Token::BitwiseOr
        | Token::BitwiseXor
        | Token::BitwiseNot
        | Token::Increment
        | Token::Decrement
        | Token::DotDot
        | Token::DotDotEq
        | Token::DotDotDot
        | Token::Question => SemanticTokenType::OPERATOR,
        Token::Identifier(name) if matches!(name.as_str(), "shared" | "lock") => {
            SemanticTokenType::KEYWORD
        }
        _ => return None,
    })
}

/// The encoded tokens that overlap `range`.
pub fn encode(resolver: &Resolver, legend: &Legend, range: Bytes) -> Vec<u32> {
    let file = &resolver.file;
    let mut data = Vec::new();
    let mut previous = (0, 0);
    if range.0 == range.1 {
        return data;
    }
    for token in agc::parser::source_tokens(&file.text.content) {
        let span = (token.span.start, token.span.end);
        if span.1 <= range.0 || range.1 <= span.0 {
            continue;
        }
        let name = file.index.name_at(span.0).filter(|name| name.span == span);
        let decl = name.and_then(|name| resolver.resolve(name).into_iter().next());
        let decl = decl.as_ref().map(Target::decl);
        let kind = match decl {
            Some(decl) => Some(decl_type(decl.kind)),
            None => lexical_type(&token.kind),
        };
        let Some(kind) = kind.and_then(|kind| legend.kind(&kind)) else { continue };
        let modifiers = legend.modifiers(
            name.is_some_and(|name| matches!(name.role, Role::Declaration(_))),
            decl.is_some_and(|decl| decl.is_constant),
        );
        // Clients draw one line at a time.
        let mut start = span.0;
        for line in file.text.slice(span).split('\n') {
            let text = line.trim_end_matches('\r');
            if !text.is_empty() {
                let at = file.text.position(start);
                let delta_line = at.line - previous.0;
                let delta_start =
                    if delta_line == 0 { at.character - previous.1 } else { at.character };
                let length = text.encode_utf16().count() as u32;
                data.extend([delta_line, delta_start, length, kind, modifiers]);
                previous = (at.line, at.character);
            }
            start += line.len() + 1;
        }
    }
    data
}

/// The edits that turn `before` into `after`.
pub fn delta(before: &[u32], after: &[u32]) -> Value {
    let prefix = before.iter().zip(after).take_while(|(old, new)| old == new).count();
    let suffix = before[prefix..]
        .iter()
        .rev()
        .zip(after[prefix..].iter().rev())
        .take_while(|(old, new)| old == new)
        .count();
    if prefix + suffix == before.len() && before.len() == after.len() {
        return json!([]);
    }
    json!([{
        "start": prefix,
        "deleteCount": before.len() - prefix - suffix,
        "data": after[prefix..after.len() - suffix],
    }])
}
