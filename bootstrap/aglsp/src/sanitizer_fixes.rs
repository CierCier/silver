//! Quick fixes for the static `sanitizer[...]` findings.

use lsp_types::{Diagnostic, TextEdit};

use crate::index::{NodeKind, Role};
use crate::text::Bytes;
use crate::workspace::SourceFile;

/// The smallest statement holding `span`.
fn statement(file: &SourceFile, span: Bytes) -> Option<Bytes> {
    file.index
        .nodes
        .iter()
        .filter(|(node, kind)| *kind == NodeKind::Statement && node.0 <= span.0 && span.1 <= node.1)
        .map(|(node, _)| *node)
        .min_by_key(|node| node.1 - node.0)
}

/// The title and edit that resolve `diagnostic`, when one can be offered safely.
pub fn fix(file: &SourceFile, diagnostic: &Diagnostic) -> Option<(String, TextEdit)> {
    let message = diagnostic.message.strip_prefix("sanitizer[")?;
    let (kind, message) = message.split_once("]: ")?;
    let name = message.split('\'').nth(1)?;
    let span = file.text.bytes(diagnostic.range)?;
    let statement = statement(file, span)?;
    let content = file.text.content.as_str();
    let line_start = |at: usize| content[..at].rfind('\n').map_or(0, |newline| newline + 1);
    let line_end = |at: usize| content[at..].find('\n').map_or(content.len(), |end| at + end);
    let indent = &content[line_start(statement.0)..statement.0];
    let starts_line = indent.trim().is_empty();
    let tail = content[statement.1..line_end(statement.1)].trim();
    let ends_line = tail.is_empty();
    let text = file.text.slice(statement);
    let declares = file.index.names.iter().any(|used| {
        matches!(used.role, Role::Declaration(_))
            && statement.0 <= used.span.0
            && used.span.1 <= statement.1
    });
    let replace = |range: Bytes, new_text: String| TextEdit::new(file.text.range(range), new_text);

    let fix = match kind {
        "leak" if message.ends_with("is overwritten before being freed") => {
            // Only `x = value;` can free first: a compound assignment or
            // `x = x.next;` reads the allocation it replaces.
            let value = text.strip_prefix(name)?.trim_start().strip_prefix('=')?;
            let from = statement.1 - value.len();
            let reads = file.index.names.iter().any(|used| {
                from <= used.span.0
                    && used.span.1 <= statement.1
                    && file.text.slice(used.span) == name
            });
            if value.starts_with('=') || reads || !starts_line {
                return None;
            }
            let at = line_start(statement.0);
            let edit = replace((at, at), format!("{indent}free({name});\n"));
            (format!("Free '{name}' before overwriting"), edit)
        }
        // Deferring after an assignment would free at the end of its block,
        // while the variable may live on.
        "leak" if declares => {
            let defer = format!("defer free({name});");
            let edit = if ends_line || tail.starts_with("//") {
                let end = line_end(statement.1);
                let new_line = if starts_line { indent } else { "" };
                replace((end, end), format!("\n{new_line}{defer}"))
            } else {
                replace((statement.1, statement.1), format!(" {defer}"))
            };
            (format!("Add defer free({name});"), edit)
        }
        "double-free" => {
            let call = file.text.slice(span);
            if text.trim_end_matches(';').trim_end() != call {
                return None;
            }
            // Removing a deferred call must take `defer` with it.
            let before = content[..statement.0].trim_end();
            let start = before.strip_suffix("defer").map_or(statement.0, str::len);
            let first = line_start(start);
            let range = if content[first..start].trim().is_empty() && ends_line {
                (first, (line_end(statement.1) + 1).min(content.len()))
            } else {
                let space = usize::from(content[statement.1..].starts_with(' '));
                (start, statement.1 + space)
            };
            (format!("Remove duplicate free({name})"), replace(range, String::new()))
        }
        "null-deref" => {
            // Wrapping a declaration would hide it, a jump would change the
            // flow, and a second statement on the line would move too.
            let jumps = ["return", "break", "continue", "defer"];
            if declares
                || !starts_line
                || !ends_line
                || jumps.iter().any(|jump| text.starts_with(jump))
            {
                return None;
            }
            let guarded = format!("if ((i64){name} != 0) {{ {text} }}");
            (format!("Guard '{name}' against null"), replace(statement, guarded))
        }
        _ => return None,
    };
    Some(fix)
}
