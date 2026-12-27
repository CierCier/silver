//! Writes `impl Display` for an enum whose variants have `display` tags:
//!
//! ```silver
//! enum ParseError { Empty "display:nothing to parse"; At(i64) "display:invalid byte at {}"; }
//! ```
//!
//! A variant without a tag gets a message from its name.

use crate::builtin_macros::{FormatSegment, parse_format};
use crate::diagnostics::{Diagnostic, messages as msg};
use crate::lexer;
use crate::parser::ast;

pub fn has_display_tag(item: &ast::Item) -> bool {
    matches!(&item.kind, ast::ItemKind::Enum(e) if e.variants.iter().any(|v| v.display.is_some()))
}

/// Adds the `impl Display` of every enum with a `display` tag.
pub fn synthesize(program: &mut ast::Program) -> Vec<Diagnostic> {
    let mut errors = Vec::new();
    let mut impls = Vec::new();
    for item in program.items.iter().filter(|item| has_display_tag(item)) {
        let ast::ItemKind::Enum(e) = &item.kind else { continue };
        if let Some(written) = program.items.iter().find(|other| implements_display(other, &e.name.name)) {
            errors.push(Diagnostic::error(written.span, msg::display_tags_and_impl(&e.name.name)));
            continue;
        }
        let mismatched = errors.len();
        for variant in &e.variants {
            if let Some(text) = &variant.display {
                let segments = parse_format(text);
                let placeholders = segments.iter().filter(|s| **s == FormatSegment::Placeholder).count();
                let payloads = payload_count(variant);
                if placeholders != payloads {
                    let message = msg::display_tag_placeholders(&variant.name.name, placeholders, payloads);
                    errors.push(Diagnostic::error(variant.span, message));
                }
            }
        }
        if errors.len() == mismatched {
            impls.push(display_impl(item, e));
        }
    }
    program.items.extend(impls);
    errors
}

fn implements_display(item: &ast::Item, enum_name: &str) -> bool {
    let ast::ItemKind::Impl(written) = &item.kind else { return false };
    let is_display = written
        .trait_ref
        .as_ref()
        .is_some_and(|t| t.path.last().is_some_and(|id| id.name == "Display"));
    is_display
        && matches!(written.self_type.kind.as_ref(), ast::TypeKind::Named(named)
            if named.path.last().is_some_and(|id| id.name == enum_name))
}

fn payload_count(variant: &ast::EnumVariant) -> usize {
    match &variant.data {
        ast::EnumVariantData::Unit => 0,
        ast::EnumVariantData::Tuple(types) => types.len(),
        ast::EnumVariantData::Struct(fields) => fields.len(),
    }
}

fn display_impl(enum_item: &ast::Item, e: &ast::EnumItem) -> ast::Item {
    let name = &e.name.name;
    let params: Vec<&str> = e
        .generics
        .iter()
        .flat_map(|generics| &generics.params)
        .filter_map(|param| match param {
            ast::GenericParam::Type(ty) => Some(ty.name.name.as_str()),
            ast::GenericParam::Const { name, .. } => Some(name.name.as_str()),
            ast::GenericParam::Lifetime(_) => None,
        })
        .collect();
    let args = if params.is_empty() { String::new() } else { format!("<{}>", params.join(", ")) };
    let generic_params = e
        .generics
        .as_ref()
        .filter(|generics| !generics.params.is_empty())
        .and_then(|generics| lexer::slice_span(generics.span))
        .unwrap_or_default();
    let where_clause = e
        .generics
        .as_ref()
        .and_then(|generics| generics.where_clause.as_ref())
        .and_then(|clause| lexer::slice_span(clause.span))
        .map(|clause| format!(" {clause}"))
        .unwrap_or_default();
    let mut source = format!(
        "impl{generic_params} Display for {name}{args}{where_clause} {{\n    void fmt(*self, BufWriter* out) {{\n        match *self {{\n"
    );
    for variant in &e.variants {
        let values: Vec<String> = (0..payload_count(variant)).map(|i| format!("value{i}")).collect();
        let pattern = if values.is_empty() { String::new() } else { format!("({})", values.join(", ")) };
        let text = escape(&variant.display.clone().unwrap_or_else(|| inferred_text(variant)));
        let operands: String = values.iter().map(|value| format!(", {value}")).collect();
        source.push_str(&format!(
            "            {}{pattern} : {{ @fprint(out, \"{text}\"{operands}); }},\n",
            variant.name.name
        ));
    }
    source.push_str("        };\n    }\n}\n");

    let file = lexer::register_derived_source(enum_item.span.file, &format!("<display tags of {name}>"), &source);
    let tokens = lexer::lex_with_source(&source, file).expect("the generated impl lexes");
    let program = crate::parser::parse_tokens(tokens).expect("the generated impl parses");
    let mut item = program.items.into_iter().next().expect("the generated source has one item");
    item.visibility = enum_item.visibility.clone();
    if generic_params.is_empty()
        && where_clause.is_empty()
        && e.generics.is_some()
        && let ast::ItemKind::Impl(written) = &mut item.kind
    {
        // Fallback when the enum itself came from a synthetic source.
        written.generics = e.generics.clone();
    }
    item
}

/// `OutOfRange(i64)` gives `out of range: {}`.
fn inferred_text(variant: &ast::EnumVariant) -> String {
    let name: Vec<char> = variant.name.name.chars().collect();
    let mut text = String::new();
    for (i, &c) in name.iter().enumerate() {
        let starts_word = c.is_uppercase()
            && i > 0
            && (!name[i - 1].is_uppercase() || name.get(i + 1).is_some_and(|next| next.is_lowercase()));
        if (c == '_' || starts_word) && !text.is_empty() && !text.ends_with(' ') {
            text.push(' ');
        }
        if c != '_' {
            text.extend(c.to_lowercase());
        }
    }
    let payloads = vec!["{}"; payload_count(variant)];
    if payloads.is_empty() { text } else { format!("{text}: {}", payloads.join(", ")) }
}

fn escape(text: &str) -> String {
    text.chars()
        .map(|c| match c {
            '"' | '\\' => format!("\\{c}"),
            c if c.is_control() => format!("\\u{{{:x}}}", c as u32),
            c => c.to_string(),
        })
        .collect()
}
