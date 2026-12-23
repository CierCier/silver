//! Code actions.

use lsp_types::{Range, TextEdit};
use serde_json::{Value, json};

use crate::client::Client;
use crate::edits::workspace_edit;
use crate::imports::candidates;
use crate::index::{DeclKind, NodeKind, Role};
use crate::resolve::Resolver;
use crate::text::Bytes;
use crate::workspace::SourceFile;

pub const KINDS: [&str; 2] = ["quickfix", "refactor.extract"];
pub const EXTRACT_TITLE: &str = "Extract to variable";
const EXTRACTED_NAME: &str = "extracted";

/// Whether the client's `only` list admits `kind`.
fn wants(only: Option<&[String]>, kind: &str) -> bool {
    only.is_none_or(|only| {
        only.iter().any(|wanted| {
            wanted.is_empty()
                || kind == wanted
                || kind.strip_prefix(wanted.as_str()).is_some_and(|rest| rest.starts_with('.'))
        })
    })
}

pub fn code_actions(
    resolver: &Resolver,
    client: &Client,
    range: Bytes,
    only: Option<&[String]>,
) -> Vec<Value> {
    let mut actions = Vec::new();
    let file = &resolver.file;
    if wants(only, "quickfix") {
        for (name, module, edit) in missing_imports(resolver, range) {
            actions.push(json!({
                "title": format!("Import {name} from {module}"),
                "kind": "quickfix",
                "edit": workspace_edit(
                    resolver.snapshot,
                    client,
                    vec![(file.path.clone(), vec![edit])],
                ),
            }));
        }
    }
    // Extraction is offered for a selection, not for every cursor move.
    if range.0 < range.1
        && wants(only, "refactor.extract")
        && let Some(edits) = extract_variable(file, range, None)
    {
        actions.push(json!({
            "title": EXTRACT_TITLE,
            "kind": "refactor.extract",
            "edit": workspace_edit(resolver.snapshot, client, vec![(file.path.clone(), edits)]),
        }));
    }
    actions
}

/// Imports that would declare an unresolved name in `range`.
fn missing_imports(resolver: &Resolver, range: Bytes) -> Vec<(String, String, TextEdit)> {
    let file = &resolver.file;
    let unresolved: Vec<(&str, bool)> = file
        .index
        .names
        .iter()
        .filter(|name| name.span.0 <= range.1 && range.0 <= name.span.1)
        .filter(|name| matches!(name.role, Role::Value { .. } | Role::Type))
        .filter(|name| resolver.resolve(name).is_empty())
        .map(|name| (file.text.slice(name.span), name.role == Role::Type))
        .collect();
    if unresolved.is_empty() {
        return Vec::new();
    }
    let mut found: Vec<(String, String, TextEdit)> = candidates(resolver, |decl| {
        unresolved
            .iter()
            .any(|(name, is_type)| decl.name == *name && (!is_type || decl.kind.is_type()))
    })
    .into_iter()
    .map(|candidate| (candidate.decl().name.clone(), candidate.module.clone(), candidate.import))
    .collect();
    found.sort_by(|left, right| (&left.0, &left.1).cmp(&(&right.0, &right.1)));
    found.dedup_by(|left, right| (&left.0, &left.1) == (&right.0, &right.1));
    found
}

/// Binds the expression at `range` to a variable before its statement.
pub fn extract_variable(file: &SourceFile, range: Bytes, name: Option<&str>) -> Option<Vec<TextEdit>> {
    let selected = file.text.slice(range);
    let start = range.0 + selected.len() - selected.trim_start().len();
    let expression = (start, start + selected.trim().len());
    let nodes = &file.index.nodes;
    if !nodes.contains(&(expression, NodeKind::Expression)) {
        return None;
    }
    let holds = |span: Bytes| span.0 <= expression.0 && expression.1 <= span.1;
    let statement = nodes
        .iter()
        .filter(|(span, kind)| *kind == NodeKind::Statement && holds(*span))
        .map(|(span, _)| *span)
        .min_by_key(|span| span.1 - span.0)?;
    // A loop head runs again on each iteration, the new statement would not.
    let repeats = nodes.iter().any(|(span, kind)| {
        *kind == NodeKind::LoopHead && holds(*span) && statement.0 <= span.0 && span.1 <= statement.1
    });
    if repeats {
        return None;
    }
    let taken = |name: &str| file.index.names.iter().any(|used| file.text.slice(used.span) == name);
    let name = match name {
        Some(name) => name.to_string(),
        None => std::iter::once(EXTRACTED_NAME.to_string())
            .chain((2..).map(|number| format!("{EXTRACTED_NAME}{number}")))
            .find(|name| !taken(name))?,
    };
    let content = &file.text.content;
    let line = content[..statement.0].rfind('\n').map_or(0, |newline| newline + 1);
    let before = &content[line..statement.0];
    let separator = if before.trim().is_empty() {
        let newline = if content.contains("\r\n") { "\r\n" } else { "\n" };
        format!("{newline}{before}")
    } else {
        " ".to_string()
    };
    let at = (statement.0, statement.0);
    Some(vec![
        TextEdit::new(
            file.text.range(at),
            format!("let {name} = {};{separator}", selected.trim()),
        ),
        TextEdit::new(file.text.range(expression), name),
    ])
}

/// Every range that contains `offset`, smallest first.
pub fn selection_ranges(file: &SourceFile, offset: usize) -> Vec<Range> {
    let mut spans: Vec<Bytes> = file.text.word_at(offset).into_iter().collect();
    spans.extend(file.index.nodes.iter().map(|(span, _)| *span));
    spans.extend(file.index.decls.iter().filter(|decl| decl.scope.is_none()).map(|decl| decl.span));
    spans.push((0, file.text.content.len()));
    spans.retain(|span| span.0 <= offset && offset <= span.1);
    spans.sort_by_key(|span| (span.1 - span.0, span.0));
    let mut nested: Vec<Bytes> = Vec::new();
    for span in spans {
        let grows = nested
            .last()
            .is_none_or(|inner| *inner != span && span.0 <= inner.0 && inner.1 <= span.1);
        if grows {
            nested.push(span);
        }
    }
    nested.into_iter().map(|span| file.text.range(span)).collect()
}

/// The names that change together with the one at `offset`.
pub fn linked_ranges(resolver: &Resolver, offset: usize) -> Option<Vec<Range>> {
    let file = &resolver.file;
    let name = file.index.name_at(offset)?;
    let (Role::Declaration(decl) | Role::Local(decl)) = name.role else {
        return None;
    };
    let is_local = matches!(
        file.index.decls[decl].kind,
        DeclKind::Local | DeclKind::Parameter | DeclKind::TypeParameter
    );
    is_local.then(|| {
        file.index
            .names
            .iter()
            .filter(|name| matches!(name.role, Role::Declaration(other) | Role::Local(other) if other == decl))
            .map(|name| file.text.range(name.span))
            .collect()
    })
}
