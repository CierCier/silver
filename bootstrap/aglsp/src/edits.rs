//! Workspace edits, and the import changes a moved file needs.

use std::path::{Path, PathBuf};

use lsp_types::{TextEdit, Url};
use serde_json::{Map, Value, json};

use crate::client::Client;
use crate::workspace::{Imports, Snapshot, path_of};

/// The edit in the form the client negotiated.
pub fn workspace_edit(
    snapshot: &Snapshot,
    client: &Client,
    changes: Vec<(PathBuf, Vec<TextEdit>)>,
) -> Value {
    let located =
        changes.into_iter().filter_map(|(path, edits)| Some((snapshot.url(&path)?, path, edits)));
    if client.versioned_edits {
        let changes: Vec<Value> = located
            .map(|(uri, path, edits)| {
                let version = snapshot.documents.get(&path).map(|document| document.version);
                json!({ "textDocument": { "uri": uri, "version": version }, "edits": edits })
            })
            .collect();
        json!({ "documentChanges": changes })
    } else {
        let changes: Map<String, Value> =
            located.map(|(uri, _, edits)| (uri.to_string(), json!(edits))).collect();
        json!({ "changes": changes })
    }
}

/// Import edits for files and directories that are about to move.
pub fn moved_imports(snapshot: &Snapshot, moves: &[(Url, Url)]) -> Vec<(PathBuf, Vec<TextEdit>)> {
    let moves: Vec<(PathBuf, PathBuf)> =
        moves.iter().map(|(old, new)| (path_of(old), path_of(new))).collect();
    let moved = |path: &Path| {
        moves.iter().find_map(|(old, new)| {
            let rest = path.strip_prefix(old).ok()?;
            Some(if rest.as_os_str().is_empty() { new.clone() } else { new.join(rest) })
        })
    };
    let mut imports = Imports::new(snapshot);
    let roots = &snapshot.roots;
    let mut changes = Vec::new();
    for path in snapshot.workspace_files() {
        if !snapshot.in_workspace(&path) {
            continue;
        }
        let Some(file) = snapshot.file(&path) else { continue };
        let mut edits = Vec::new();
        for import in &file.index.imports {
            let Some(target) = imports.find(&path, &import.path) else { continue };
            let new_target = moved(&target);
            let new_home = moved(&path);
            if new_target.is_none() && new_home.is_none() {
                continue;
            }
            let new_target = new_target.unwrap_or_else(|| target.clone());
            let Some(name) =
                renamed(&import.path, &path, &target, &new_target, new_home.as_deref(), roots)
            else {
                continue;
            };
            // A nearer file of that name would be imported instead.
            let from = new_home.as_deref().unwrap_or(&path);
            let shadow = imports
                .find(from, &name)
                .filter(|found| *found != new_target && moved(found).as_ref() != Some(&new_target));
            if name != import.path && shadow.is_none() {
                edits.push(TextEdit::new(file.text.range(import.path_span), name.join(".")));
            }
        }
        if !edits.is_empty() {
            changes.push((path, edits));
        }
    }
    changes
}

/// The module name for `new_target`, from the same root the old name used.
fn renamed(
    old_name: &[String],
    importer: &Path,
    target: &Path,
    new_target: &Path,
    new_importer: Option<&Path>,
    roots: &[PathBuf],
) -> Option<Vec<String>> {
    let depth = old_name.len();
    let root = target.ancestors().nth(depth)?;
    let named = target.with_extension("");
    let suffix: Vec<&str> =
        named.strip_prefix(root).ok()?.iter().filter_map(|part| part.to_str()).collect();
    // A package alias does not spell its file.
    if suffix != old_name.iter().map(String::as_str).collect::<Vec<_>>() {
        return None;
    }
    // A name relative to the importer follows the importer.
    let root = if importer.parent() == Some(root) {
        new_importer.and_then(Path::parent).unwrap_or(root)
    } else {
        root
    };
    let relative = new_target.with_extension("");
    let relative = std::iter::once(root)
        .chain(importer.parent())
        .chain(roots.iter().map(PathBuf::as_path))
        .find_map(|root| relative.strip_prefix(root).ok())?;
    relative.iter().map(|part| part.to_str().map(str::to_string)).collect()
}
