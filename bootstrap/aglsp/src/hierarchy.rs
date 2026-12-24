//! Call and type hierarchies.

use lsp_types::Range;
use serde::Deserialize;
use serde_json::{Value, json};

use crate::features::{symbol_kind, type_targets};
use crate::index::{DeclKind, Role};
use crate::requests::Failure;
use crate::resolve::{Resolver, Target, Use, family, references};
use crate::text::Bytes;
use crate::workspace::{Cancel, Snapshot, path_of};

/// An item the client sends back.
#[derive(Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Item {
    pub name: String,
    pub uri: lsp_types::Url,
    pub selection_range: Range,
}

fn item(snapshot: &Snapshot, target: &Target) -> Option<Value> {
    let decl = target.decl();
    Some(json!({
        "name": decl.name,
        "kind": symbol_kind(decl.kind),
        "detail": decl.signature,
        "uri": snapshot.url(&target.file.path)?,
        "range": target.file.text.range(decl.span),
        "selectionRange": target.file.text.range(decl.name_span),
    }))
}

/// The declaration `item` was made from, unless the file changed since.
fn declaration(snapshot: &Snapshot, item: &Item) -> Result<Target, Failure> {
    let file = snapshot.file(&path_of(&item.uri)).ok_or(Failure::Modified)?;
    let decl = file
        .index
        .decls
        .iter()
        .position(|decl| {
            decl.name == item.name && file.text.range(decl.name_span) == item.selection_range
        })
        .ok_or(Failure::Modified)?;
    Ok(Target { file, decl })
}

pub fn prepare_calls(resolver: &Resolver, offset: usize) -> Vec<Value> {
    let name = resolver.file.index.name_at(offset);
    let targets = name.map(|name| resolver.resolve(name)).unwrap_or_default();
    let is_function = |target: &&Target| {
        matches!(target.decl().kind, DeclKind::Function | DeclKind::Method)
    };
    let found = targets.iter().filter(is_function);
    found.filter_map(|target| item(resolver.snapshot, target)).collect()
}

pub fn prepare_types(resolver: &Resolver, offset: usize) -> Vec<Value> {
    let targets = type_targets(resolver, offset);
    targets.iter().filter_map(|target| item(resolver.snapshot, target)).collect()
}

/// The function whose declaration holds `span`.
fn enclosing(target: &Target, span: Bytes) -> bool {
    let decl = target.decl();
    matches!(decl.kind, DeclKind::Function | DeclKind::Method)
        && decl.span.0 <= span.0
        && span.1 <= decl.span.1
}

/// Adds `range` to the group of `target`.
fn group(groups: &mut Vec<(Target, Vec<Range>)>, target: Target, range: Range) {
    match groups.iter_mut().find(|(known, _)| *known == target) {
        Some((_, ranges)) => ranges.push(range),
        None => groups.push((target, vec![range])),
    }
}

pub fn incoming(snapshot: &Snapshot, item_: &Item, cancel: &Cancel) -> Result<Vec<Value>, Failure> {
    let target = declaration(snapshot, item_)?;
    let resolver = Resolver::new(snapshot, target.file.clone());
    let targets = family(snapshot, &resolver, vec![target]);
    let mut groups = Vec::new();
    for Use { file, span, .. } in references(snapshot, &resolver.file.path, &targets, true, cancel)? {
        let is_call = file.index.calls.iter().any(|call| call.callee == span);
        let caller = (0..file.index.decls.len())
            .map(|decl| Target { file: file.clone(), decl })
            .filter(|target| is_call && enclosing(target, span))
            .min_by_key(|target| target.decl().span.1 - target.decl().span.0);
        if let Some(caller) = caller {
            let range = file.text.range(span);
            group(&mut groups, caller, range);
        }
    }
    Ok(groups
        .into_iter()
        .filter_map(|(caller, ranges)| {
            Some(json!({ "from": item(snapshot, &caller)?, "fromRanges": ranges }))
        })
        .collect())
}

pub fn outgoing(snapshot: &Snapshot, item_: &Item) -> Result<Vec<Value>, Failure> {
    let caller = declaration(snapshot, item_)?;
    let resolver = Resolver::new(snapshot, caller.file.clone());
    let file = &caller.file;
    let mut groups = Vec::new();
    for call in file.index.calls.iter().filter(|call| enclosing(&caller, call.callee)) {
        let Some(name) = file.index.name_at(call.callee.0) else { continue };
        if let [callee] = resolver.resolve(name).as_slice()
            && matches!(callee.decl().kind, DeclKind::Function | DeclKind::Method)
        {
            group(&mut groups, callee.clone(), file.text.range(call.callee));
        }
    }
    Ok(groups
        .into_iter()
        .filter_map(|(callee, ranges)| {
            Some(json!({ "to": item(snapshot, &callee)?, "fromRanges": ranges }))
        })
        .collect())
}

/// Traits the type implements, and the traits a trait extends.
pub fn supertypes(snapshot: &Snapshot, item_: &Item, cancel: &Cancel) -> Result<Vec<Value>, Failure> {
    let target = declaration(snapshot, item_)?;
    let name = &target.decl().name;
    let mut found = Vec::new();
    for path in snapshot.workspace_files() {
        cancel.check()?;
        let Some(file) = snapshot.file(&path) else { continue };
        let traits: Vec<&String> = file
            .index
            .implementations
            .iter()
            .filter(|implementation| implementation.type_name == *name)
            .filter_map(|implementation| implementation.trait_name.as_ref())
            .collect();
        if traits.is_empty() {
            continue;
        }
        let resolver = Resolver::new(snapshot, file.clone());
        for name in traits {
            found.extend(resolver.top_level(name, |kind| kind == DeclKind::Trait));
        }
    }
    if target.decl().kind == DeclKind::Trait {
        let resolver = Resolver::new(snapshot, target.file.clone());
        let decl = target.decl();
        let head = decl.span.0..decl.span.0 + decl.signature.len();
        for name in &target.file.index.names {
            if head.contains(&name.span.0) && name.role == Role::Type {
                let resolved = resolver.resolve(name);
                found.extend(resolved.into_iter().filter(|name| name.decl().kind == DeclKind::Trait));
            }
        }
    }
    Ok(items(snapshot, found))
}

/// Types that implement the trait.
pub fn subtypes(snapshot: &Snapshot, item_: &Item, cancel: &Cancel) -> Result<Vec<Value>, Failure> {
    let target = declaration(snapshot, item_)?;
    if target.decl().kind != DeclKind::Trait {
        return Ok(Vec::new());
    }
    let mut found = Vec::new();
    for path in snapshot.workspace_files() {
        cancel.check()?;
        let Some(file) = snapshot.file(&path) else { continue };
        let types: Vec<&String> = file
            .index
            .implementations
            .iter()
            .filter(|implementation| implementation.trait_name.as_ref() == Some(&target.decl().name))
            .map(|implementation| &implementation.type_name)
            .collect();
        if types.is_empty() {
            continue;
        }
        let resolver = Resolver::new(snapshot, file.clone());
        let names_target = resolver
            .top_level(&target.decl().name, |kind| kind == DeclKind::Trait)
            .contains(&target);
        for name in types.into_iter().filter(|_| names_target) {
            found.extend(resolver.top_level(name, DeclKind::is_type));
        }
    }
    Ok(items(snapshot, found))
}

fn items(snapshot: &Snapshot, targets: Vec<Target>) -> Vec<Value> {
    let mut unique: Vec<Target> = Vec::new();
    for target in targets {
        if !unique.contains(&target) {
            unique.push(target);
        }
    }
    unique.iter().filter_map(|target| item(snapshot, target)).collect()
}
