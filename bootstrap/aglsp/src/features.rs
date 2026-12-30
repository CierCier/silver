//! Read-only editor features over a resolved file.

use std::path::PathBuf;

use lsp_types::{
    CodeLens, CompletionItemKind, DocumentHighlight, DocumentHighlightKind, DocumentLink,
    DocumentSymbol, FoldingRange, FoldingRangeKind, Hover, HoverContents, InlayHint, InlayHintKind,
    InlayHintLabel, InlayHintTooltip, Location, MarkupContent, MarkupKind, SymbolInformation,
    SymbolKind, TextEdit,
};
use serde_json::{Value, json};

use crate::client::Client;
use crate::index::{Decl, DeclKind, Name, Role};
use crate::requests::Failure;
use crate::resolve::{Resolver, Target, Use, display, family, known, member_owner, references};
use crate::text::Bytes;
use crate::workspace::{Cancel, Cancelled, Imports, Snapshot, SourceFile, path_of};

/// Macros the compiler implements, with what they do.
pub const BUILTIN_MACROS: [(&str, &str); 25] = [
    ("align", "Alignment in bytes of a type, as a constant."),
    ("asm", "Inline assembly."),
    ("assert", "Abort with a message when the condition is false."),
    ("cfg", "Evaluate a cfg condition at compile time."),
    ("column", "Current source column as a constant."),
    ("dbg", "Print a value with its type and source location for debugging."),
    ("drop_in_place", "Run the destructor of a raw pointer's pointee."),
    ("eprint", "Print a format string to stderr."),
    ("eprintln", "Print a format string to stderr with a trailing newline."),
    ("file", "Current source file path as a constant."),
    ("format", "Build a formatted string value."),
    ("fprint", "Write a formatted string to a writer such as STDOUT or STDERR."),
    ("from_json", "Parse a value of a type from JSON text."),
    ("hash", "Hash a value to an i64 at runtime (needs std.hash)."),
    ("json", "Build a JSON value."),
    ("line", "Current source line as a constant."),
    ("memcpy", "Copy bytes between raw pointers."),
    ("memmove", "Copy bytes between possibly overlapping raw pointers."),
    ("memset", "Fill a byte region of a raw pointer with a value."),
    ("print", "Print a format string to stdout."),
    ("println", "Print a format string to stdout with a trailing newline."),
    ("size", "Size in bytes of a type, as a constant."),
    ("sprint", "Write a formatted string into a String."),
    ("to_json", "Write a value as JSON text."),
    ("vec", "Build a Vec from its elements."),
];

/// A longer struct or enum is shown without its members.
const MAX_HOVER_LINES: usize = 40;
const MAX_WORKSPACE_SYMBOLS: usize = 512;

/// How a symbol list and a completion list show a kind of declaration.
pub fn protocol_kinds(kind: DeclKind) -> (SymbolKind, CompletionItemKind) {
    use CompletionItemKind as Item;
    use SymbolKind as Symbol;
    match kind {
        DeclKind::Function | DeclKind::Macro => (Symbol::FUNCTION, Item::FUNCTION),
        DeclKind::Method => (Symbol::METHOD, Item::METHOD),
        DeclKind::Struct => (Symbol::STRUCT, Item::STRUCT),
        DeclKind::Enum => (Symbol::ENUM, Item::ENUM),
        DeclKind::Trait => (Symbol::INTERFACE, Item::INTERFACE),
        DeclKind::TypeAlias => (Symbol::CLASS, Item::CLASS),
        DeclKind::Global | DeclKind::Parameter | DeclKind::Local => {
            (Symbol::VARIABLE, Item::VARIABLE)
        }
        DeclKind::Constant => (Symbol::CONSTANT, Item::CONSTANT),
        DeclKind::Field => (Symbol::FIELD, Item::FIELD),
        DeclKind::Variant => (Symbol::ENUM_MEMBER, Item::ENUM_MEMBER),
        DeclKind::TypeParameter => (Symbol::TYPE_PARAMETER, Item::TYPE_PARAMETER),
    }
}

pub fn location(snapshot: &Snapshot, target: &Target) -> Option<Location> {
    let range = target.file.text.range(target.decl().name_span);
    Some(Location::new(snapshot.url(&target.file.path)?, range))
}

fn locations(snapshot: &Snapshot, targets: &[Target]) -> Vec<Location> {
    targets.iter().filter_map(|target| location(snapshot, target)).collect()
}

/// One target, or none when the name could mean several unrelated things.
/// Overloads of one function are related.
fn unambiguous(targets: Vec<Target>) -> Vec<Target> {
    let mut traits = targets.iter().map(|target| &target.decl().trait_name);
    let first = traits.next();
    if first.is_some_and(|first| first.is_some() && traits.any(|other| other != first)) {
        return Vec::new();
    }
    targets
}

pub fn markup(markdown: bool, value: String) -> MarkupContent {
    let kind = if markdown { MarkupKind::Markdown } else { MarkupKind::PlainText };
    MarkupContent { kind, value }
}

/// The doc comment, with `$1 : ..` lines as a list of parameters.
pub fn documented(decl: &Decl, markdown: bool) -> String {
    let Some(doc) = &decl.doc else {
        return String::new();
    };
    let mut prose = Vec::new();
    let mut parameters = Vec::new();
    for line in doc.lines() {
        let annotation =
            line.trim_start().strip_prefix('$').and_then(|rest| rest.split_once(':')).and_then(
                |(number, text)| Some((number.trim().parse::<usize>().ok()?, text.trim())),
            );
        let Some((number, text)) = annotation else {
            prose.push(line.to_string());
            continue;
        };
        let name = number
            .checked_sub(1)
            .and_then(|index| decl.parameter_names.get(index))
            .cloned()
            .unwrap_or_else(|| format!("${number}"));
        parameters.push(if markdown {
            format!("- `{name}` — {text}")
        } else {
            format!("{name}: {text}")
        });
    }
    let mut parts = vec![prose.join("\n").trim_end().to_string()];
    if !parameters.is_empty() {
        let title = if markdown { "**Parameters**" } else { "Parameters" };
        parts.push(format!("{title}\n{}", parameters.join("\n")));
    }
    parts.retain(|part| !part.is_empty());
    parts.join("\n\n")
}

/// The declaration as a reader would want to see it.
pub fn description(resolver: &Resolver, target: &Target) -> String {
    let decl = target.decl();
    match decl.kind {
        DeclKind::Struct | DeclKind::Enum => {
            let source = target.file.text.slice(decl.span);
            if source.lines().count() <= MAX_HOVER_LINES {
                source.trim_end().to_string()
            } else {
                source.lines().next().unwrap_or_default().trim_end_matches(['{', ' ']).to_string()
            }
        }
        DeclKind::Local | DeclKind::Parameter => match resolver.type_of(target) {
            Some(ty) => format!("{ty} {}", decl.name),
            None => decl.signature.clone(),
        },
        DeclKind::Field => match &decl.container {
            Some(container) => format!("{}  // field of {container}", decl.signature),
            None => decl.signature.clone(),
        },
        DeclKind::Variant => match &decl.container {
            Some(container) => format!("{container}.{}", decl.signature),
            None => decl.signature.clone(),
        },
        DeclKind::Method => match (&decl.container, &decl.trait_name) {
            (Some(container), Some(name)) => {
                format!("// impl {name} for {container}\n{}", decl.signature)
            }
            (Some(container), None) => format!("// {container}\n{}", decl.signature),
            _ => decl.signature.clone(),
        },
        _ => decl.signature.clone(),
    }
}

/// `size 8, align 4` of a struct, or a field with its offset.
fn placement(resolver: &Resolver, target: &Target) -> Option<String> {
    let location =
        crate::analysis::Location { path: target.file.path.clone(), span: target.decl().name_span };
    let placement = resolver.analysis().placements.get(&location)?;
    let offset = placement.offset.map_or_else(String::new, |offset| format!("offset {offset}, "));
    Some(format!("{offset}size {}, align {}", placement.size, placement.align))
}

pub fn hover(resolver: &Resolver, client: &Client, offset: usize) -> Option<Hover> {
    let file = &resolver.file;
    let name = file.index.name_at(offset)?;
    let markdown = client.hover_markdown;
    let code = |text: &str| {
        if markdown { format!("```silver\n{text}\n```") } else { text.to_string() }
    };
    let mut parts = Vec::new();
    for target in &resolver.resolve(name) {
        let shown = resolver.instantiated(name, target, description(resolver, target));
        parts.push(code(&shown));
        parts.extend(placement(resolver, target));
        let doc = documented(target.decl(), markdown);
        if !doc.is_empty() {
            parts.push(doc);
        }
    }
    let text = file.text.slice(name.span);
    if parts.is_empty() {
        match name.role {
            Role::Module(import) => {
                parts.push(code(&format!("import {}", file.index.imports[import].path.join("."))));
            }
            Role::Macro => {
                let (_, summary) = BUILTIN_MACROS.iter().find(|(name, _)| *name == text)?;
                parts.push(code(&format!("@{text}(...)")));
                parts.push(summary.to_string());
            }
            _ => {
                let ty = resolver.analysis().types.get(&name.span).filter(|ty| known(ty))?;
                parts.push(code(&format!("{} {text}", display(ty))));
            }
        }
    }
    Some(Hover {
        contents: HoverContents::Markup(markup(markdown, parts.join("\n\n"))),
        range: Some(file.text.range(name.span)),
    })
}

/// The start of the file an import names.
fn imported_module(resolver: &Resolver, import: usize) -> Option<Location> {
    let path = &resolver.file.index.imports[import].path;
    let target = Imports::new(resolver.snapshot).find(&resolver.file.path, path)?;
    Some(Location::new(resolver.snapshot.url(&target)?, Default::default()))
}

/// What the name at `offset` refers to.
fn targets_at(resolver: &Resolver, offset: usize) -> Vec<Target> {
    let name = resolver.file.index.name_at(offset);
    unambiguous(name.map(|name| resolver.resolve(name)).unwrap_or_default())
}

pub fn definition(resolver: &Resolver, offset: usize) -> Vec<Location> {
    let role = resolver.file.index.name_at(offset).map(|name| &name.role);
    if let Some(Role::Module(import)) = role {
        return imported_module(resolver, *import).into_iter().collect();
    }
    locations(resolver.snapshot, &targets_at(resolver, offset))
}

/// The contract of a trait method, or the definition of anything else.
pub fn declaration(resolver: &Resolver, offset: usize) -> Vec<Location> {
    let targets = targets_at(resolver, offset);
    let contracts: Vec<Target> = targets
        .iter()
        .filter_map(|target| {
            let method = target.decl();
            let contract = resolver.members(method.trait_name.as_ref()?, &method.name);
            contract.into_iter().next()
        })
        .collect();
    if contracts.is_empty() {
        definition(resolver, offset)
    } else {
        locations(resolver.snapshot, &contracts)
    }
}

pub fn type_definition(resolver: &Resolver, offset: usize) -> Vec<Location> {
    locations(resolver.snapshot, &type_targets(resolver, offset))
}

/// The declared type of what is at `offset`.
pub fn type_targets(resolver: &Resolver, offset: usize) -> Vec<Target> {
    let Some(name) = resolver.file.index.name_at(offset) else {
        return Vec::new();
    };
    let targets = resolver.resolve(name);
    let target = targets.first();
    // An alias leads to the type it names, other types to themselves.
    let written = match target {
        Some(target) if target.decl().kind == DeclKind::TypeAlias => {
            target.decl().signature.split_once('=').map(|(_, aliased)| base_name(aliased.trim()))
        }
        Some(target) if target.decl().kind.is_type() => Some(target.decl().name.clone()),
        Some(target) if target.decl().kind.is_callable() => None,
        Some(target) => target.decl().type_text.as_deref().map(base_name),
        None => None,
    };
    let owner = written
        .or_else(|| resolver.analysis().types.get(&name.span).map(member_owner))
        .or_else(|| resolver.type_of(target?).map(|ty| base_name(&ty)))
        .unwrap_or_default();
    resolver.top_level(&owner, DeclKind::is_type)
}

/// `Vec` of the spelled type `&mut Vec<i64>`.
pub fn base_name(ty: &str) -> String {
    let ty = ty.trim_start_matches('&').trim_start();
    let ty = ty.strip_prefix("mut ").or_else(|| ty.strip_prefix("const ")).unwrap_or(ty);
    ty.chars().take_while(|character| character.is_alphanumeric() || *character == '_').collect()
}

/// Implementations of the trait, type or trait method at `offset`.
pub fn implementations(
    resolver: &Resolver,
    offset: usize,
    cancel: &Cancel,
) -> Result<Vec<Location>, Cancelled> {
    let snapshot = resolver.snapshot;
    let targets = targets_at(resolver, offset);
    let Some(target) = targets.first() else {
        return Ok(Vec::new());
    };
    let decl = target.decl();
    if decl.kind == DeclKind::Method {
        let name = decl.name.clone();
        let trait_method = decl.trait_name.is_some() || decl.signature.ends_with(')');
        let bodies = family(snapshot, resolver, targets.clone());
        let bodies = bodies.iter().filter(|member| {
            member.decl().trait_name.is_some() || (!trait_method && member.decl().name == name)
        });
        return Ok(bodies.filter_map(|target| location(snapshot, target)).collect());
    }
    let mut found = Vec::new();
    for path in snapshot.workspace_files() {
        cancel.check()?;
        let Some(file) = snapshot.file(&path) else { continue };
        for implementation in &file.index.implementations {
            let matches = if decl.kind == DeclKind::Trait {
                implementation.trait_name.as_ref() == Some(&decl.name)
            } else {
                implementation.type_name == decl.name
            };
            if matches && let Some(url) = snapshot.url(&path) {
                found.push(Location::new(url, file.text.range(implementation.type_span)));
            }
        }
    }
    Ok(found)
}

pub fn find_references(
    resolver: &Resolver,
    offset: usize,
    include_declaration: bool,
    cancel: &Cancel,
) -> Result<Vec<Location>, Cancelled> {
    let targets = family(resolver.snapshot, resolver, targets_at(resolver, offset));
    let locate = |Use { file, span, .. }: Use| {
        let keep = include_declaration || !is_declaration(&file, span);
        let url = resolver.snapshot.url(&file.path).filter(|_| keep)?;
        Some(Location::new(url, file.text.range(span)))
    };
    let found = references(resolver.snapshot, &resolver.file.path, &targets, true, cancel)?;
    Ok(found.into_iter().filter_map(locate).collect())
}

/// A name for the declaration at `offset` that other tools can match.
pub fn moniker(resolver: &Resolver, offset: usize) -> Value {
    let targets = targets_at(resolver, offset);
    let Some(target) = targets.first() else {
        return Value::Null;
    };
    let decl = target.decl();
    if decl.scope.is_some() {
        return Value::Null;
    }
    let name = match &decl.container {
        Some(container) => format!("{container}.{}", decl.name),
        None => decl.name.clone(),
    };
    let uri = resolver.snapshot.url(&target.file.path);
    let file = uri.as_ref().map(lsp_types::Url::as_str).unwrap_or_default();
    json!([{
        "scheme": crate::diagnostics::SOURCE,
        "identifier": format!("{file}#{name}"),
        "unique": "project",
        "kind": if resolver.file.path == target.file.path { "export" } else { "import" },
    }])
}

fn is_declaration(file: &SourceFile, span: Bytes) -> bool {
    file.index
        .name_at(span.0)
        .is_some_and(|name| name.span == span && matches!(name.role, Role::Declaration(_)))
}

pub fn highlights(resolver: &Resolver, offset: usize) -> Vec<DocumentHighlight> {
    let file = &resolver.file;
    let Some(name) = file.index.name_at(offset) else {
        return Vec::new();
    };
    let targets = targets_at(resolver, offset);
    let text = file.text.slice(name.span);
    file.index
        .names
        .iter()
        .filter(|other| file.text.slice(other.span) == text)
        .filter(|other| resolver.resolve(other).iter().any(|found| targets.contains(found)))
        .map(|other| DocumentHighlight {
            range: file.text.range(other.span),
            kind: Some(match other.role {
                Role::Declaration(_) => DocumentHighlightKind::WRITE,
                _ => DocumentHighlightKind::READ,
            }),
        })
        .collect()
}

/// What a rename changes: the declarations, or only an import's alias.
enum Renamed {
    Targets(Vec<Target>),
    Alias(String),
}

fn renamed(resolver: &Resolver, offset: usize) -> Result<(Bytes, Renamed), Failure> {
    let refuse = |message: &str| Failure::Refused(message.to_string());
    let name = resolver.file.index.name_at(offset);
    let name = name.ok_or_else(|| refuse("there is no name to rename here"))?;
    let text = resolver.file.text.slice(name.span);
    let targets = unambiguous(resolver.resolve(name));
    let first = targets
        .first()
        .ok_or_else(|| refuse("the declaration of this name was not found, or is ambiguous"))?;
    if text != first.decl().name {
        return Ok((name.span, Renamed::Alias(text.to_string())));
    }
    if text == "self" {
        return Err(refuse("`self` cannot be renamed"));
    }
    if first.decl().is_synthetic {
        return Err(Failure::Refused(format!(
            "generated wrapper `{text}` cannot be renamed directly; rename the `#[kernel]` function instead"
        )));
    }
    // A trait's method is renamed in the trait and every implementation.
    let targets = family(resolver.snapshot, resolver, targets);
    // An open or requested file counts even outside the workspace folders.
    let is_ours = |target: &&Target| {
        target.file.path == resolver.file.path || resolver.snapshot.in_workspace(&target.file.path)
    };
    if let Some(outside) = targets.iter().find(|target| !is_ours(target)) {
        return Err(Failure::Refused(format!(
            "`{text}` is declared outside the workspace, in {}",
            outside.file.path.display()
        )));
    }
    Ok((name.span, Renamed::Targets(targets)))
}

pub fn prepare_rename(resolver: &Resolver, offset: usize) -> Value {
    match renamed(resolver, offset) {
        Ok((span, _)) => {
            let file = &resolver.file;
            json!({ "range": file.text.range(span), "placeholder": file.text.slice(span) })
        }
        Err(_) => Value::Null,
    }
}

pub fn rename(
    resolver: &Resolver,
    offset: usize,
    new_name: &str,
    cancel: &Cancel,
) -> Result<Vec<(PathBuf, Vec<TextEdit>)>, Failure> {
    if !is_valid_name(new_name) {
        return Err(Failure::Refused(format!("`{new_name}` is not a valid name")));
    }
    let (_, renamed) = renamed(resolver, offset)?;
    let targets = match renamed {
        Renamed::Targets(targets) => targets,
        Renamed::Alias(alias) => {
            let file = &resolver.file;
            let hides = |role: &Role| match role {
                Role::Declaration(decl) => file.index.decls[*decl].container.is_none(),
                Role::Value { .. }
                | Role::Type
                | Role::Macro
                | Role::Imported { .. }
                | Role::Local(_) => true,
                _ => false,
            };
            if let Some(line) = line_using(file, (0, file.text.content.len()), new_name, hides) {
                return Err(Failure::Refused(format!(
                    "`{new_name}` is already used on line {line}"
                )));
            }
            let uses = file.index.names.iter().filter(|name| {
                file.text.slice(name.span) == alias
                    && matches!(name.role, Role::Value { .. } | Role::Type | Role::Imported { .. })
            });
            let edits =
                uses.map(|name| TextEdit::new(file.text.range(name.span), new_name.to_string()));
            return Ok(vec![(file.path.clone(), edits.collect())]);
        }
    };
    let uses = references(resolver.snapshot, &resolver.file.path, &targets, false, cancel)?;
    if let Some(unclear) = uses.iter().find(|found| found.is_ambiguous) {
        return Err(Failure::Refused(format!(
            "a use of `{}` in {} may mean another declaration",
            targets[0].decl().name,
            unclear.file.path.display()
        )));
    }
    if let Some(owner) = &targets[0].decl().container
        && declares_member(resolver, owner, targets[0].decl().kind, new_name, cancel)?
    {
        return Err(Failure::Refused(format!("`{new_name}` is already a member of the type")));
    }
    let mut changes: Vec<(PathBuf, Vec<TextEdit>)> = Vec::new();
    for Use { file, span, .. } in uses {
        if let Some(conflict) = capture(&file, span, &targets, new_name) {
            return Err(Failure::Refused(conflict));
        }
        let edit = TextEdit::new(file.text.range(span), new_name.to_string());
        match changes.last_mut() {
            Some((path, edits)) if *path == file.path => edits.push(edit),
            _ => changes.push((file.path.clone(), vec![edit])),
        }
    }
    Ok(changes)
}

/// Why `new_name` at `span` would name something else, or hide it.
fn capture(file: &SourceFile, span: Bytes, targets: &[Target], new_name: &str) -> Option<String> {
    let target = targets.first()?.decl();
    if target.container.is_some() {
        let taken = targets.iter().any(|target| {
            target.file.index.decls.iter().any(|decl| {
                decl.name == new_name
                    && decl.container == target.decl().container
                    && decl.kind == target.decl().kind
            })
        });
        return taken.then(|| format!("`{new_name}` is already a member of the type"));
    }
    if let Some((_, local)) = file.index.locals_at(span.0).find(|(_, local)| local.name == new_name)
    {
        let line = file.text.position(local.name_span.0).line + 1;
        return Some(format!("`{new_name}` already names a local declared on line {line}"));
    }
    let scope = target.scope.unwrap_or((0, file.text.content.len()));
    let line = line_using(file, scope, new_name, |role| match role {
        Role::Declaration(decl) => file.index.decls[*decl].container.is_none(),
        Role::Value { .. } | Role::Type | Role::Macro | Role::Imported { .. } => true,
        Role::Local(decl) => {
            target.scope.is_some()
                && file.index.decls[*decl].scope.is_some_and(|outer| outer.0 <= scope.0)
        }
        _ => false,
    })?;
    Some(format!("`{new_name}` is already used on line {line}"))
}

/// The line of the first use of `name` within `scope` in a role `counts`.
fn line_using(
    file: &SourceFile,
    scope: Bytes,
    name: &str,
    counts: impl Fn(&Role) -> bool,
) -> Option<u32> {
    let is_use = |used: &&Name| {
        file.text.slice(used.span) == name
            && scope.0 <= used.span.0
            && used.span.1 <= scope.1
            && counts(&used.role)
    };
    let used = file.index.names.iter().find(is_use)?;
    Some(file.text.position(used.span.0).line + 1)
}

/// Whether type `owner` has a member `name` in any file that names the type.
fn declares_member(
    resolver: &Resolver,
    owner: &str,
    kind: DeclKind,
    name: &str,
    cancel: &Cancel,
) -> Result<bool, Failure> {
    let declared = resolver.top_level(owner, DeclKind::is_type);
    let mut files: Vec<_> = resolver.visible().to_vec();
    files.extend(
        references(resolver.snapshot, &resolver.file.path, &declared, false, cancel)?
            .into_iter()
            .map(|found| found.file),
    );
    Ok(files.iter().flat_map(|file| &file.index.decls).any(|decl| {
        decl.name == name && decl.container.as_deref() == Some(owner) && decl.kind == kind
    }))
}

/// Whether `text` can name a declaration.
pub fn is_valid_name(text: &str) -> bool {
    agc::lexer::lex(text).is_ok_and(|tokens| {
        matches!(tokens.first().map(|token| &token.kind), Some(agc::lexer::Token::Identifier(name)) if name == text)
    })
}

/// The outline: nested, or a flat list for clients that want one.
pub fn document_symbols(snapshot: &Snapshot, client: &Client, file: &SourceFile) -> Value {
    if client.hierarchical_symbols {
        return json!(outline(file));
    }
    let Some(url) = snapshot.url(&file.path) else {
        return json!([]);
    };
    let symbols: Vec<SymbolInformation> = file
        .index
        .outer_in_order()
        .iter()
        .map(|decl| symbol_information(file, &url, decl))
        .collect();
    json!(symbols)
}

#[expect(deprecated, reason = "the protocol type still has the `deprecated` field")]
fn symbol_information(file: &SourceFile, url: &lsp_types::Url, decl: &Decl) -> SymbolInformation {
    SymbolInformation {
        name: decl.name.clone(),
        kind: protocol_kinds(decl.kind).0,
        tags: None,
        deprecated: None,
        location: Location::new(url.clone(), file.text.range(decl.name_span)),
        container_name: decl.container.clone(),
    }
}

#[expect(deprecated, reason = "the protocol type still has the `deprecated` field")]
fn outline(file: &SourceFile) -> Vec<DocumentSymbol> {
    let symbol = |decl: &Decl, children: Vec<DocumentSymbol>| {
        let is_method = decl.kind == DeclKind::Method;
        DocumentSymbol {
            name: match &decl.container {
                Some(container) if is_method => format!("{container}.{}", decl.name),
                _ => decl.name.clone(),
            },
            detail: Some(decl.signature.clone()),
            kind: protocol_kinds(decl.kind).0,
            tags: None,
            deprecated: None,
            range: file
                .text
                .range((decl.span.0.min(decl.name_span.0), decl.span.1.max(decl.name_span.1))),
            selection_range: file.text.range(decl.name_span),
            children: (!children.is_empty()).then_some(children),
        }
    };
    let holds = |owner: &Decl, decl: &Decl| {
        decl.container.as_ref() == Some(&owner.name)
            && owner.span.0 <= decl.span.0
            && decl.span.1 <= owner.span.1
    };
    let decls = || file.index.outer();
    let mut symbols: Vec<DocumentSymbol> = decls()
        // A method of an impl block is outside the type's own declaration.
        .filter(|decl| !decls().any(|owner| owner.kind.is_type() && holds(owner, decl)))
        .map(|decl| {
            let members = decls().filter(|member| decl.kind.is_type() && holds(decl, member));
            symbol(decl, members.map(|member| symbol(member, Vec::new())).collect())
        })
        .collect();
    symbols.sort_by_key(|symbol| (symbol.range.start.line, symbol.range.start.character));
    symbols
}

/// Rank of `name` for the typed `query`: exact, prefix, then letters in order.
pub fn fuzzy_rank(name: &str, query: &str) -> Option<u32> {
    let (name, query) = (name.to_lowercase(), query.to_lowercase());
    if name == query {
        return Some(0);
    }
    if name.starts_with(&query) {
        return Some(1);
    }
    if name.contains(&query) {
        return Some(2);
    }
    let mut letters = name.chars();
    query.chars().all(|wanted| letters.any(|letter| letter == wanted)).then_some(3)
}

pub fn workspace_symbols(
    snapshot: &Snapshot,
    query: &str,
    cancel: &Cancel,
) -> Result<Vec<SymbolInformation>, Cancelled> {
    let mut found = Vec::new();
    for path in snapshot.workspace_files() {
        cancel.check()?;
        let Some(file) = snapshot.file(&path) else { continue };
        let Some(url) = snapshot.url(&path) else { continue };
        for decl in file.index.outer() {
            if let Some(rank) = fuzzy_rank(&decl.name, query) {
                found.push((rank, symbol_information(&file, &url, decl)));
            }
        }
    }
    found.sort_by(|(left, a), (right, b)| (left, &a.name).cmp(&(right, &b.name)));
    found.truncate(MAX_WORKSPACE_SYMBOLS);
    Ok(found.into_iter().map(|(_, symbol)| symbol).collect())
}

/// A lens above each declaration. Counting waits until the lens is on screen.
pub fn code_lenses(snapshot: &Snapshot, file: &SourceFile) -> Vec<CodeLens> {
    let Some(url) = snapshot.url(&file.path) else {
        return Vec::new();
    };
    file.index
        .outer_in_order()
        .iter()
        .map(|decl| CodeLens {
            range: file.text.range(decl.name_span),
            command: None,
            data: Some(json!({ "uri": url, "name": decl.name })),
        })
        .collect()
}

/// `null` when the declaration the lens stood on is gone or has moved.
pub fn resolve_lens(snapshot: &Snapshot, params: Value, cancel: &Cancel) -> Result<Value, Failure> {
    let mut lens: CodeLens = serde_json::from_value(params).map_err(|_| Failure::InvalidParams)?;
    let data = lens.data.as_ref().ok_or(Failure::InvalidParams)?;
    let url: lsp_types::Url =
        serde_json::from_value(data["uri"].clone()).map_err(|_| Failure::InvalidParams)?;
    let Some(file) = snapshot.file(&path_of(&url)) else {
        return Ok(Value::Null);
    };
    let decl = data["name"].as_str().and_then(|name| file.decl_at(name, lens.range));
    let Some(decl) = decl else {
        return Ok(Value::Null);
    };
    let targets = [Target { file: file.clone(), decl }];
    let uses: Vec<Location> = references(snapshot, &file.path, &targets, true, cancel)?
        .into_iter()
        .filter(|found| !is_declaration(&found.file, found.span))
        .filter_map(|Use { file, span, .. }| {
            Some(Location::new(snapshot.url(&file.path)?, file.text.range(span)))
        })
        .collect();
    let title = if uses.len() == 1 {
        "1 reference".to_string()
    } else {
        format!("{} references", uses.len())
    };
    lens.command = Some(lsp_types::Command {
        title,
        command: "editor.action.showReferences".to_string(),
        arguments: Some(vec![json!(url), json!(lens.range.start), json!(uses)]),
    });
    Ok(json!(lens))
}

/// Links from imports to the files they name.
pub fn document_links(
    snapshot: &Snapshot,
    client: &Client,
    file: &SourceFile,
) -> Vec<DocumentLink> {
    let mut imports = Imports::new(snapshot);
    file.index
        .imports
        .iter()
        .filter_map(|import| {
            let target = imports.find(&file.path, &import.path)?;
            if target.extension().is_none_or(|extension| extension != "ag") {
                return None;
            }
            Some(DocumentLink {
                range: file.text.range(import.path_span),
                target: snapshot.url(&target),
                tooltip: client
                    .link_tooltips
                    .then(|| format!("Open module {}", import.path.join("."))),
                data: None,
            })
        })
        .collect()
}

/// Inferred types of `let` and loop bindings, names of literal arguments, and
/// `unsafe` before each inferred unsafe block, where a keyword would sit.
pub fn inlay_hints(resolver: &Resolver, range: Bytes) -> Vec<InlayHint> {
    let file = &resolver.file;
    let hint = |at: usize, label: String, kind: InlayHintKind| InlayHint {
        position: file.text.position(at),
        label: InlayHintLabel::String(label),
        kind: Some(kind),
        text_edits: None,
        tooltip: None,
        padding_left: None,
        padding_right: Some(kind == InlayHintKind::PARAMETER),
        data: None,
    };
    let inside = |span: Bytes| range.0 <= span.0 && span.1 <= range.1;
    let mut hints = Vec::new();
    for (index, decl) in file.index.decls.iter().enumerate() {
        let unannotated = decl.type_text.is_none()
            && matches!(decl.kind, DeclKind::Local | DeclKind::Parameter)
            && decl.name != "_"
            && inside(decl.name_span);
        if unannotated
            && let Some(ty) = resolver.type_of(&Target { file: file.clone(), decl: index })
        {
            hints.push(hint(decl.name_span.1, format!(": {ty}"), InlayHintKind::TYPE));
        }
    }
    let overlaps = |span: Bytes| range.0 <= span.1 && span.0 <= range.1;
    for call in file.index.calls.iter().filter(|call| overlaps(call.span)) {
        let Some(name) = file.index.name_at(call.callee.0) else { continue };
        let targets = resolver.resolve(name);
        let [target] = targets.as_slice() else { continue };
        let names = &target.decl().parameter_names;
        for (argument, parameter) in call.arguments.iter().zip(names) {
            let text = file.text.slice(*argument);
            let is_shown = range.0 <= argument.0 && argument.0 <= range.1;
            if is_shown && bare_name(text) != parameter && !parameter.starts_with('_') {
                hints.push(hint(argument.0, format!("{parameter}:"), InlayHintKind::PARAMETER));
            }
        }
    }
    for scope in &resolver.analysis().unsafe_scopes {
        if inside((scope.offset, scope.offset + 1)) {
            let count = scope.operations;
            let plural = if count == 1 { "" } else { "s" };
            hints.push(InlayHint {
                tooltip: Some(InlayHintTooltip::String(format!(
                    "Inferred unsafe scope in `{}`: this block has {count} unsafe \
                     operation{plural} (see its warnings). Silver infers unsafety; there is \
                     no unsafe keyword.",
                    scope.function
                ))),
                padding_right: Some(true),
                kind: None,
                ..hint(scope.offset, "unsafe".to_string(), InlayHintKind::TYPE)
            });
        }
    }
    hints.sort_by_key(|hint| (hint.position.line, hint.position.character));
    hints
}

/// `value` of `&mut (value)`, `move value` or `/* c */ value`.
fn bare_name(argument: &str) -> &str {
    let mut text = argument.trim();
    loop {
        let before = text;
        text = text.trim_start_matches(['(', '&']).trim_end_matches(')').trim();
        for word in ["mut ", "move "] {
            text = text.strip_prefix(word).unwrap_or(text).trim_start();
        }
        if let Some((_, rest)) = text.strip_prefix("/*").and_then(|rest| rest.split_once("*/")) {
            text = rest.trim();
        }
        if text == before {
            return text;
        }
    }
}

/// Blocks, bracketed lists, long comments and runs of line comments.
pub fn folding_ranges(client: &Client, file: &SourceFile) -> Vec<FoldingRange> {
    use agc::lexer::{CommentKind, Token};

    let text = &file.text;
    let mut ranges = Vec::new();
    let mut fold = |span: Bytes, kind: Option<FoldingRangeKind>, has_closer: bool| {
        let (start, end) = (text.position(span.0), text.position(span.1));
        if start.line >= end.line {
            return;
        }
        if client.folds_lines_only {
            // Keep the closing line visible.
            let end_line = end.line - u32::from(has_closer);
            if start.line < end_line {
                ranges.push(FoldingRange {
                    start_line: start.line,
                    end_line,
                    kind,
                    ..Default::default()
                });
            }
        } else {
            ranges.push(FoldingRange {
                start_line: start.line,
                start_character: Some(start.character),
                end_line: end.line,
                end_character: Some(end.character),
                kind,
                collapsed_text: None,
            });
        }
    };
    let mut open = Vec::new();
    let mut comments: Option<Bytes> = None;
    for token in agc::parser::source_tokens(&text.content) {
        let span = (token.span.start, token.span.end);
        let is_line_comment = matches!(
            token.kind,
            Token::Comment { kind: CommentKind::Line | CommentKind::DocLine, .. }
        );
        if let Some((start, end)) = comments {
            let is_next_line = text.position(span.0).line == text.position(end).line + 1;
            if !(is_line_comment && is_next_line) {
                fold((start, end), Some(FoldingRangeKind::Comment), false);
                comments = None;
            }
        }
        match token.kind {
            _ if is_line_comment => {
                comments = Some((comments.map_or(span.0, |(start, _)| start), span.1));
            }
            Token::Comment { .. } => fold(span, Some(FoldingRangeKind::Comment), true),
            Token::LeftBrace | Token::LeftParen | Token::LeftBracket => open.push(span.0),
            Token::RightBrace | Token::RightParen | Token::RightBracket => {
                if let Some(start) = open.pop() {
                    fold((start, span.1), None, true);
                }
            }
            _ => {}
        }
    }
    if let Some(comments) = comments {
        fold(comments, Some(FoldingRangeKind::Comment), false);
    }
    if let [first, .., last] = file.index.imports.as_slice() {
        fold((first.span.0, last.span.1), Some(FoldingRangeKind::Imports), false);
    }
    ranges.sort_by_key(|range| {
        (range.start_line, range.start_character, std::cmp::Reverse(range.end_line))
    });
    if client.folds_lines_only {
        ranges.dedup_by_key(|range| range.start_line);
    }
    ranges.truncate(client.folding_limit.unwrap_or(usize::MAX));
    ranges
}
