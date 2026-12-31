//! Code actions.

use agc::diagnostics::DiagnosticCode;
use lsp_types::{Diagnostic, NumberOrString, Range, TextEdit};
use serde_json::{Value, json};

use crate::analysis::Problem;
use crate::client::Client;
use crate::completion::code_end;
use crate::edits::workspace_edit;
use crate::features::is_valid_name;
use crate::imports::candidates;
use crate::index::{Decl, DeclKind, Name, NodeKind, Role};
use crate::resolve::{Resolver, Target};
use crate::sanitizer_fixes;
use crate::text::Bytes;
use crate::workspace::SourceFile;

pub const KINDS: [&str; 3] = ["quickfix", "refactor.extract", "refactor.rewrite"];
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
    diagnostics: &[Diagnostic],
) -> Vec<Value> {
    let mut actions = Vec::new();
    let file = &resolver.file;
    let mut offer = |title: String, kind: &str, edits: Vec<TextEdit>| {
        let edit = workspace_edit(resolver.snapshot, client, vec![(file.path.clone(), edits)]);
        actions.push(json!({ "title": title, "kind": kind, "edit": edit }));
    };
    if wants(only, "quickfix") {
        for (name, module, edit) in missing_imports(resolver, range) {
            offer(format!("Import {name} from {module}"), "quickfix", vec![edit]);
        }
        let here = resolver.analysis().problems.iter().filter(|problem| {
            let span = problem.location.span;
            problem.location.path == file.path && span.0 <= range.1 && range.0 <= span.1
        });
        for problem in here {
            let fix = did_you_mean(file, problem).or_else(|| missing_arms(resolver, problem));
            if let Some((title, edits)) = fix {
                offer(title, "quickfix", edits);
            }
            // Use the checker's name for edits. A client may localize the
            // message or send a stale diagnostic for a different binding.
            if let Some(code) = &problem.code
                && diagnostics.iter().any(|diagnostic| {
                    diagnostic.source.as_deref() == Some(crate::diagnostics::SOURCE)
                        && matches!(&diagnostic.code, Some(NumberOrString::String(id)) if id == code.id())
                        && file.text.bytes(diagnostic.range) == Some(problem.location.span)
                })
                && let Some((title, edit)) = sanitizer_fixes::fix(file, problem.location.span, code)
            {
                offer(title, "quickfix", vec![edit]);
            }
        }
    }
    // Extraction is offered for a selection, not for every cursor move.
    if range.0 < range.1
        && wants(only, "refactor.extract")
        && let Some(edits) = extract_variable(file, range, None)
    {
        offer(EXTRACT_TITLE.to_string(), "refactor.extract", edits);
    }
    if wants(only, "refactor.rewrite")
        && let Some((title, edits)) = missing_methods(resolver, range.0)
    {
        offer(title, "refactor.rewrite", edits);
    }
    actions
}

type Fix = Option<(String, Vec<TextEdit>)>;

fn replace(file: &SourceFile, span: Bytes, text: impl Into<String>) -> TextEdit {
    TextEdit::new(file.text.range(span), text.into())
}

/// The spaces that start the line of `offset`.
fn indentation(text: &str, offset: usize) -> &str {
    let line = &text[text[..offset].rfind('\n').map_or(0, |newline| newline + 1)..];
    &line[..line.len() - line.trim_start_matches([' ', '\t']).len()]
}

/// Replaces the misspelled name by the one the checker suggests.
fn did_you_mean(file: &SourceFile, problem: &Problem) -> Fix {
    let DiagnosticCode::UnknownName { name: misspelled, suggestion: Some(suggestion) } =
        problem.code.as_ref()?
    else {
        return None;
    };
    let span = problem.location.span;
    let name = file.index.names.iter().rfind(|name| {
        span.0 <= name.span.0 && name.span.1 <= span.1 && file.text.slice(name.span) == misspelled
    })?;
    Some((format!("Change to '{suggestion}'"), vec![replace(file, name.span, suggestion)]))
}

/// An empty arm for each variant or `bool` a `match` leaves out.
fn missing_arms(resolver: &Resolver, problem: &Problem) -> Fix {
    let DiagnosticCode::NonExhaustiveMatch { owner, missing } = problem.code.as_ref()? else {
        return None;
    };
    let file = &resolver.file;
    let content = &file.text.content;
    let span = problem.location.span;
    let close = span.1.checked_sub(1).filter(|_| file.text.slice(span).ends_with('}'))?;
    let (newline, outer) = (file.text.newline(), indentation(content, close));
    let mut arms = String::new();
    for variant in missing {
        let payload = match owner.as_str() {
            "bool" => 0,
            _ => resolver.members(owner, variant).first()?.decl().parameters.len(),
        };
        let bindings = if payload == 0 {
            String::new()
        } else {
            format!("({})", vec!["_"; payload].join(", "))
        };
        arms.push_str(&format!("{newline}{outer}    {variant}{bindings} : {{}},"));
    }
    arms.push_str(&format!("{newline}{outer}"));
    let at = content[..close].trim_end().len();
    let code = code_end(content, close);
    let comma = if content[..code].ends_with([',', '{']) { "" } else { "," };
    let edits = if code == at {
        vec![replace(file, (at, close), format!("{comma}{arms}"))]
    } else {
        // A comment stays between the last arm and the new ones.
        vec![replace(file, (code, code), comma), replace(file, (at, close), arms)]
    };
    Some(("Add missing match arms".to_string(), edits))
}

/// Stubs for the trait methods the impl block around `offset` lacks.
fn missing_methods(resolver: &Resolver, offset: usize) -> Fix {
    let file = &resolver.file;
    let (block, implementation) = file.index.implementations.iter().find_map(|implementation| {
        let block = file
            .index
            .nodes
            .iter()
            .filter(|(span, kind)| {
                *kind == NodeKind::Item
                    && span.0 <= implementation.type_span.0
                    && implementation.type_span.1 <= span.1
            })
            .map(|(span, _)| *span)
            .min_by_key(|span| span.1 - span.0)?;
        (block.0 <= offset && offset <= block.1).then_some((block, implementation))
    })?;
    let owner = implementation.trait_name.as_ref()?;
    let written_name = Name {
        span: implementation.type_span,
        role: Role::StaticMember {
            owner: owner.clone(),
            arguments: implementation.trait_arguments.clone(),
            call: None,
        },
    };
    let implemented: Vec<&Decl> = file
        .index
        .decls
        .iter()
        .filter(|decl| decl.kind == DeclKind::Method)
        .filter(|decl| block.0 <= decl.name_span.0 && decl.name_span.1 <= block.1)
        .collect();
    let required: Vec<Target> = resolver
        .all_members(owner)
        .filter(|target| {
            let is_required = target.file.text.slice(target.decl().span).trim_end().ends_with(';');
            target.decl().kind == DeclKind::Method && is_required
        })
        .collect();
    // Types alone tell overloads apart; the parameter names may differ.
    let types = |decl: &Decl, instantiated: &dyn Fn(&String) -> String| -> Vec<String> {
        let parameters = decl.parameters.iter().zip(&decl.parameter_names);
        parameters.map(|(written, name)| parameter_type(&instantiated(written), name)).collect()
    };
    let is_missing = |target: &Target| {
        let name = &target.decl().name;
        let mut own = implemented.iter().filter(|decl| decl.name == *name);
        if required.iter().filter(|other| other.decl().name == *name).count() == 1 {
            return own.next().is_none();
        }
        let wanted = types(target.decl(), &|written| {
            resolver.instantiated(&written_name, target, written.clone())
        });
        !own.any(|decl| types(decl, &String::clone) == wanted)
    };
    let content = &file.text.content;
    let close = block.1.checked_sub(1).filter(|_| file.text.slice(block).ends_with('}'))?;
    let (newline, outer) = (file.text.newline(), indentation(content, close));
    let stubs: String = required
        .iter()
        .filter(|target| is_missing(target))
        .map(|target| {
            let signature = target.decl().signature.clone();
            let signature = resolver.instantiated(&written_name, target, signature);
            format!("{newline}{outer}    {signature} {{{newline}{outer}    }}")
        })
        .collect();
    if stubs.is_empty() {
        return None;
    }
    let at = content[..close].trim_end().len();
    let edit = replace(file, (at, close), format!("{stubs}{newline}{outer}"));
    Some((format!("Add the missing methods of {owner}"), vec![edit]))
}

/// Parameter `written` without its name and spaces: `i64[4]` for `i64 a[4]`.
fn parameter_type(written: &str, name: &str) -> String {
    let at = written.rfind(name).unwrap_or(written.len());
    let (ty, rest) = (&written[..at], written.get(at + name.len()..).unwrap_or(""));
    [ty, rest].concat().split_whitespace().collect()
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
pub fn extract_variable(
    file: &SourceFile,
    range: Bytes,
    name: Option<&str>,
) -> Option<Vec<TextEdit>> {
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
    // The new statement would run once, whatever the condition or the loop.
    let is_conditional = nodes.iter().any(|(span, kind)| {
        *kind == NodeKind::Conditional
            && holds(*span)
            && statement.0 <= span.0
            && span.1 <= statement.1
    });
    if is_conditional {
        return None;
    }
    let taken = |name: &str| file.index.names.iter().any(|used| file.text.slice(used.span) == name);
    let name = match name {
        Some(name) if is_valid_name(name) && !taken(name) => name.to_string(),
        Some(_) => return None,
        None => std::iter::once(EXTRACTED_NAME.to_string())
            .chain((2..).map(|number| format!("{EXTRACTED_NAME}{number}")))
            .find(|name| !taken(name))?,
    };
    let content = &file.text.content;
    let line = content[..statement.0].rfind('\n').map_or(0, |newline| newline + 1);
    let before = &content[line..statement.0];
    let separator = if before.trim().is_empty() {
        format!("{}{before}", file.text.newline())
    } else {
        " ".to_string()
    };
    let at = (statement.0, statement.0);
    Some(vec![
        TextEdit::new(file.text.range(at), format!("let {name} = {};{separator}", selected.trim())),
        TextEdit::new(file.text.range(expression), name),
    ])
}

/// Every range that contains `offset`, smallest first.
pub fn selection_ranges(file: &SourceFile, offset: usize) -> Vec<Range> {
    let mut spans: Vec<Bytes> = file.text.word_at(offset).into_iter().collect();
    spans.extend(file.index.nodes.iter().map(|(span, _)| *span));
    spans.extend(file.index.outer().map(|decl| decl.span));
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
