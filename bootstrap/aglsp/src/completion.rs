//! Completion and signature help, which must work on unfinished code.

use std::hash::{DefaultHasher, Hash, Hasher};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::Duration;

use agc::frontend::Tooling;
use agc::lexer::Token;
use lsp_types::{
    CompletionItem, CompletionItemKind, CompletionItemLabelDetails, CompletionTextEdit,
    Documentation, InsertTextFormat, ParameterInformation, ParameterLabel, SignatureHelp,
    SignatureInformation, TextEdit,
};
use rustc_hash::FxHashSet;
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};

use crate::analysis::Analysis;
use crate::client::Client;
use crate::features::{BUILTIN_MACROS, base_name, documented, fuzzy_rank, markup};
use crate::imports::candidates;
use crate::index::{Decl, DeclKind};
use crate::requests::Failure;
use crate::resolve::{Resolver, Target, member_owner};
use crate::text::Bytes;
use crate::workspace::{Cancel, Cancelled, Imports, Snapshot, SourceFile};

const MAX_ITEMS: usize = 100;
/// How long a list waits for the first scan, which finds names to import.
const PRELOAD_TIME: Duration = Duration::from_secs(1);

const KEYWORDS: [&str; 34] = [
    "as", "asm", "break", "cast", "comptime", "const", "continue", "defer", "else", "enum",
    "extern", "false", "for", "if", "impl", "import", "in", "launch", "let", "lock", "macro",
    "match", "move", "mut", "private", "return", "shared", "static", "struct", "trait", "true",
    "type", "wait", "while",
];
const TYPES: [&str; 22] = [
    "Optional", "Vec", "bool", "c32", "c64", "c80", "char", "f32", "f64", "f80", "i128", "i16",
    "i32", "i64", "i8", "str", "u128", "u16", "u32", "u64", "u8", "void",
];

/// What the text before the cursor asks for.
#[derive(Debug, PartialEq)]
enum Context {
    None,
    /// `import std.me|`: the finished segments.
    Module(Vec<String>),
    /// `import std.io { print, pr|`: the module and the names already taken.
    Selection { path: Vec<String>, taken: Vec<String> },
    /// `import std.io { print a|`.
    As,
    /// `value.na|`: the offset of the dot.
    Member(usize),
    Macro,
    Name,
}

fn context(text: &str, word: usize) -> Context {
    if in_comment_or_string(text, word) {
        return Context::None;
    }
    let before = &text[..word];
    if let Some(import) = unfinished_import(before) {
        let segments = |path: &str| path.split('.').map(|name| name.trim().to_string()).collect();
        let Some((path, selected)) = import.split_once('{') else {
            let mut path: Vec<String> = segments(import);
            path.pop();
            return Context::Module(path);
        };
        let entry = selected.rsplit(',').next().unwrap_or("").split_whitespace().count();
        match entry {
            0 => {}
            1 => return Context::As,
            _ => return Context::None,
        }
        // Names after the cursor are taken too.
        let rest = text[word..].split(['}', ';']).next().unwrap_or("");
        let rest = rest.split_once(',').map_or("", |(_, rest)| rest);
        let taken = selected
            .split(',')
            .chain(rest.split(','))
            .flat_map(|entry| entry.split_whitespace().filter(|word| *word != "as"))
            .map(str::to_string)
            .collect();
        return Context::Selection { path: segments(path.trim()), taken };
    }
    if before.ends_with('@') {
        return Context::Macro;
    }
    let trimmed = before.trim_end();
    if trimmed.ends_with('.') && !trimmed.ends_with("..") {
        return Context::Member(trimmed.len() - 1);
    }
    Context::Name
}

/// The text after `import` when `before` ends inside an import.
fn unfinished_import(before: &str) -> Option<&str> {
    let tokens = agc::grammar::source_tokens(before);
    let start = tokens
        .iter()
        .rposition(|token| matches!(token.kind, Token::Semicolon | Token::RightBrace))
        .map_or(0, |end| end + 1);
    let mut statement =
        tokens[start..].iter().filter(|token| !matches!(token.kind, Token::Comment { .. }));
    let first = statement.next().filter(|token| token.kind == Token::Import)?;
    Some(&before[first.span.end..])
}

fn in_comment_or_string(text: &str, offset: usize) -> bool {
    let bytes = text.as_bytes();
    let mut at = 0;
    while at < offset {
        let end = match bytes[at] {
            b'/' if bytes.get(at + 1) == Some(&b'/') => {
                text[at..].find('\n').map_or(text.len(), |newline| at + newline)
            }
            b'/' if bytes.get(at + 1) == Some(&b'*') => {
                text[at..].find("*/").map_or(text.len(), |close| at + close + 2)
            }
            quote @ (b'"' | b'\'') => {
                let mut end = at + 1;
                while end < bytes.len() && bytes[end] != quote && bytes[end] != b'\n' {
                    end += if bytes[end] == b'\\' { 2 } else { 1 };
                }
                end + 1
            }
            _ => {
                at += 1;
                continue;
            }
        };
        // At the very end of a line comment the cursor is still in it.
        let is_line_comment = bytes[at] == b'/' && bytes.get(at + 1) == Some(&b'/');
        if offset < end || (is_line_comment && offset == end) {
            return true;
        }
        at = end;
    }
    false
}

/// The start of the postfix expression that ends at `end`.
fn receiver_start(text: &str, end: usize) -> usize {
    let bytes = text.as_bytes();
    let is_word = |byte: u8| byte.is_ascii_alphanumeric() || byte == b'_' || byte >= 0x80;
    let skip_space = |mut at: usize| {
        while at > 0 && bytes[at - 1].is_ascii_whitespace() {
            at -= 1;
        }
        at
    };
    let mut at = skip_space(end);
    loop {
        // Call arguments, indexes and generic arguments after a name.
        while at > 0 && matches!(bytes[at - 1], b')' | b']' | b'>') {
            let mut depth = 0usize;
            let mut open = at;
            while open > 0 {
                open -= 1;
                match bytes[open] {
                    b')' | b']' | b'>' => depth += 1,
                    b'(' | b'[' | b'<' => {
                        depth -= 1;
                        if depth == 0 {
                            break;
                        }
                    }
                    _ => {}
                }
            }
            at = open;
        }
        while at > 0 && is_word(bytes[at - 1]) {
            at -= 1;
        }
        let before = skip_space(at);
        if before > 0 && bytes[before - 1] == b'.' {
            at = skip_space(before - 1);
        } else {
            return at;
        }
    }
}

/// The type of `local.field.field` from its declarations, when an error keeps
/// the checker from giving it one.
fn written_type(
    snapshot: &Snapshot,
    file: &Arc<SourceFile>,
    analysis: &Arc<Analysis>,
    receiver: &str,
    offset: usize,
) -> Option<String> {
    let mut names = receiver.split('.').map(str::trim);
    let first = names.next()?;
    let (_, local) = file.index.locals_at(offset).find(|(_, local)| local.name == first)?;
    let mut owner = base_name(local.type_text.as_deref()?);
    let resolver = Resolver::with_analysis(snapshot, file.clone(), analysis.clone());
    for name in names {
        let field = resolver.members(&owner, name).into_iter().next()?;
        owner = base_name(field.decl().type_text.as_deref()?);
    }
    Some(owner)
}

/// The end of the calls, indexes and members that follow `at`.
fn postfix_end(text: &str, mut at: usize) -> usize {
    loop {
        let rest = text[at..].trim_start();
        let start = text.len() - rest.len();
        let length = if rest.starts_with(['(', '[']) {
            let mut depth = 0usize;
            let close = rest.find(|character| {
                match character {
                    '(' | '[' | '{' => depth += 1,
                    ')' | ']' | '}' => depth -= 1,
                    _ => {}
                }
                depth == 0
            });
            match close {
                Some(close) => close + 1,
                None => return at,
            }
        } else if let Some(member) = rest.strip_prefix('.') {
            let name = member.find(|next: char| !next.is_alphanumeric() && next != '_');
            1 + name.unwrap_or(member.len())
        } else {
            return at;
        };
        at = start + length;
    }
}

/// The type a member access at `dot` goes through, and whether it names the
/// type itself. The access is removed first, because it may not parse.
fn receiver(
    snapshot: &Snapshot,
    file: &Arc<SourceFile>,
    dot: usize,
    cursor: usize,
) -> Option<(String, bool, Arc<Analysis>)> {
    let text = &file.text.content;
    let start = receiver_start(text, dot);
    let end = text[..dot].trim_end().len();
    let cursor = postfix_end(text, cursor);
    let after = text[cursor..].trim_start();
    let terminator = if after.starts_with([')', ']', ',', ';']) { "" } else { ";" };
    let repaired = format!("{}{terminator}{}", &text[..end], &text[cursor..]);
    let analysis = Arc::new(snapshot.analyze_text(&file.path, &repaired, Tooling::Facts));
    if let Some(ty) = analysis.types.get(&(start, end)) {
        let owner = member_owner(ty);
        if !owner.is_empty() {
            return Some((owner, false, analysis));
        }
    }
    let written = &text[start..end];
    if let Some(ty) = written_type(snapshot, file, &analysis, written, dot) {
        return Some((ty, false, analysis));
    }
    let name = written.split('<').next().unwrap_or(written).trim();
    let is_type = name.starts_with(char::is_uppercase) || TYPES.contains(&name);
    is_type.then(|| (name.to_string(), true, analysis))
}

/// The type a decl kind shows as in a completion list.
fn item_kind(kind: DeclKind) -> CompletionItemKind {
    match kind {
        DeclKind::Function | DeclKind::Macro => CompletionItemKind::FUNCTION,
        DeclKind::Method => CompletionItemKind::METHOD,
        DeclKind::Struct => CompletionItemKind::STRUCT,
        DeclKind::Enum => CompletionItemKind::ENUM,
        DeclKind::Trait => CompletionItemKind::INTERFACE,
        DeclKind::TypeAlias => CompletionItemKind::CLASS,
        DeclKind::Global | DeclKind::Local | DeclKind::Parameter => CompletionItemKind::VARIABLE,
        DeclKind::Constant => CompletionItemKind::CONSTANT,
        DeclKind::Field => CompletionItemKind::FIELD,
        DeclKind::Variant => CompletionItemKind::ENUM_MEMBER,
        DeclKind::TypeParameter => CompletionItemKind::TYPE_PARAMETER,
    }
}

/// What `completionItem/resolve` needs to find the declaration again.
#[derive(Serialize, Deserialize)]
struct Origin {
    /// The file that asked, and its text.
    caller: PathBuf,
    revision: String,
    /// The file that declares the item, and its text.
    source: PathBuf,
    source_revision: String,
    symbol: usize,
    #[serde(skip_serializing_if = "Option::is_none")]
    module: Option<String>,
}

fn revision(file: &SourceFile) -> String {
    let mut hasher = DefaultHasher::new();
    file.text.content.hash(&mut hasher);
    format!("{:016x}", hasher.finish())
}

struct Items<'a> {
    client: &'a Client,
    file: &'a SourceFile,
    prefix: &'a str,
    replaced: Bytes,
    /// The name is already followed by its arguments.
    is_called: bool,
    /// Names an inner scope declares.
    hidden: FxHashSet<String>,
    items: Vec<CompletionItem>,
}

impl Items<'_> {
    /// Adds `label` if it matches what is typed. `group` orders equal matches.
    fn add(&mut self, label: &str, kind: CompletionItemKind, group: u32) -> Option<&mut CompletionItem> {
        if self.hidden.contains(label) {
            return None;
        }
        let rank = fuzzy_rank(label.trim_start_matches('@'), self.prefix.trim_start_matches('@'))?;
        self.items.push(CompletionItem {
            label: label.to_string(),
            kind: Some(kind),
            sort_text: Some(format!("{rank}{group}{label}")),
            insert_text_format: Some(InsertTextFormat::PLAIN_TEXT),
            text_edit: Some(CompletionTextEdit::Edit(TextEdit::new(
                self.file.text.range(self.replaced),
                label.to_string(),
            ))),
            ..Default::default()
        });
        self.items.last_mut()
    }

    fn add_decl(&mut self, source: &SourceFile, index: usize, group: u32) -> Option<&mut CompletionItem> {
        let decl = &source.index.decls[index];
        let snippet = (self.client.completion_snippets && !self.is_called).then(|| call(decl));
        let origin = Origin {
            caller: self.file.path.clone(),
            revision: revision(self.file),
            source: source.path.clone(),
            source_revision: revision(source),
            symbol: index,
            module: None,
        };
        let client = self.client;
        let label = if decl.kind == DeclKind::Macro { format!("@{}", decl.name) } else { decl.name.clone() };
        let item = self.add(&label, item_kind(decl.kind), group)?;
        if !client.deferred_detail {
            item.detail = Some(decl.signature.clone());
        }
        if !client.deferred_documentation {
            item.documentation = documentation(client.completion_markdown, decl);
        }
        if let Some(arguments) = snippet.flatten()
            && let Some(CompletionTextEdit::Edit(edit)) = &mut item.text_edit
        {
            edit.new_text.push_str(&arguments);
            item.insert_text_format = Some(InsertTextFormat::SNIPPET);
        }
        item.data = serde_json::to_value(origin).ok();
        Some(item)
    }

    /// Makes the names added so far hide those added later.
    fn end_scope(&mut self) {
        self.hidden.extend(self.items.iter().map(|item| item.label.clone()));
    }
}

/// The arguments of a call to `decl`, as a snippet.
fn call(decl: &Decl) -> Option<String> {
    let is_call = decl.kind.is_callable()
        || (decl.kind == DeclKind::Variant && !decl.parameters.is_empty());
    is_call.then(|| {
        let names = if decl.parameter_names.is_empty() { &decl.parameters } else { &decl.parameter_names };
        let arguments: Vec<String> = names
            .iter()
            .enumerate()
            .map(|(index, name)| format!("${{{}:{name}}}", index + 1))
            .collect();
        format!("({})$0", arguments.join(", "))
    })
}

fn documentation(markdown: bool, decl: &Decl) -> Option<Documentation> {
    decl.doc.as_ref()?;
    Some(Documentation::MarkupContent(markup(markdown, documented(decl, markdown))))
}

/// Whether the text at `offset` passes arguments, comments aside.
fn is_called(text: &str, offset: usize) -> bool {
    let mut rest = text[offset..].trim_start();
    while let Some(comment) = rest.strip_prefix("/*") {
        rest = comment.find("*/").map_or("", |close| comment[close + 2..].trim_start());
    }
    rest.starts_with(['(', '<'])
}

struct List {
    items: Vec<CompletionItem>,
    is_incomplete: bool,
}

fn find(
    snapshot: &Snapshot,
    client: &Client,
    file: &Arc<SourceFile>,
    offset: usize,
    cancel: &Cancel,
) -> Result<List, Cancelled> {
    let text = &file.text.content;
    let word = file.text.word_at(offset).filter(|word| word.0 <= offset).unwrap_or((offset, offset));
    let context = context(text, word.0);
    let start = if context == Context::Macro { word.0 - 1 } else { word.0 };
    let mut items = Items {
        client,
        file,
        prefix: &text[word.0..offset],
        replaced: (start, word.1.max(offset)),
        is_called: is_called(text, word.1.max(offset)),
        hidden: FxHashSet::default(),
        items: Vec::new(),
    };
    let mut is_incomplete = false;
    match context {
        Context::None => {}
        Context::Module(path) => modules(snapshot, file, &path, &mut items),
        Context::As => {
            items.add("as", CompletionItemKind::KEYWORD, 0);
        }
        Context::Selection { path, taken } => {
            items.is_called = true;
            if let Some(module) = Imports::new(snapshot)
                .find(&file.path, &path)
                .and_then(|path| snapshot.file(&path))
            {
                for (index, decl) in module.index.top_level() {
                    if !decl.is_private && !taken.contains(&decl.name) {
                        items.add_decl(&module, index, 0);
                    }
                }
            }
        }
        Context::Member(dot) => {
            if let Some((owner, is_type, analysis)) = receiver(snapshot, file, dot, items.replaced.1) {
                let resolver = Resolver::with_analysis(snapshot, file.clone(), analysis);
                members(&resolver, &owner, is_type, &mut items);
            }
        }
        Context::Macro => {
            let resolver = Resolver::new(snapshot, file.clone());
            for visible in resolver.visible() {
                for (index, decl) in visible.index.top_level() {
                    if decl.kind == DeclKind::Macro {
                        items.add_decl(visible, index, 0);
                    }
                }
            }
            items.end_scope();
            for (name, summary) in BUILTIN_MACROS {
                if let Some(item) = items.add(&format!("@{name}"), CompletionItemKind::FUNCTION, 1) {
                    item.detail = Some(summary.to_string());
                }
            }
        }
        Context::Name => {
            is_incomplete = !snapshot.preloads_within(PRELOAD_TIME, cancel)?;
            names(snapshot, file, offset, &mut items, cancel)?;
        }
    }
    cancel.check()?;
    let mut items = items.items;
    items.sort_by(|left, right| left.sort_text.cmp(&right.sort_text));
    is_incomplete |= items.len() > MAX_ITEMS;
    items.truncate(MAX_ITEMS);
    Ok(List { items, is_incomplete })
}

/// `textDocument/completion`.
pub fn list(
    snapshot: &Snapshot,
    client: &Client,
    file: &Arc<SourceFile>,
    offset: usize,
    trigger: Option<&str>,
    cancel: &Cancel,
) -> Result<Value, Cancelled> {
    // These also occur in ordinary code, where they ask for nothing.
    let is_import_trigger = trigger.is_some_and(|trigger| matches!(trigger, " " | "{" | ","));
    let word = file.text.word_at(offset).map_or(offset, |word| word.0);
    if is_import_trigger && context(&file.text.content, word) == Context::Name {
        return Ok(json!({ "isIncomplete": false, "items": [] }));
    }
    let list = find(snapshot, client, file, offset, cancel)?;
    Ok(json!({ "isIncomplete": list.is_incomplete, "items": list.items }))
}

/// `textDocument/inlineCompletion`: the best item, if there is one.
pub fn inline(
    snapshot: &Snapshot,
    client: &Client,
    file: &Arc<SourceFile>,
    offset: usize,
    cancel: &Cancel,
) -> Result<Value, Cancelled> {
    let list = find(snapshot, client, file, offset, cancel)?;
    let best = list.items.into_iter().next().and_then(|item| match item.text_edit {
        Some(CompletionTextEdit::Edit(edit)) if item.additional_text_edits.is_none() => {
            Some(json!({ "insertText": item.label, "range": edit.range }))
        }
        _ => None,
    });
    Ok(json!({ "items": best.into_iter().collect::<Vec<_>>() }))
}

/// `completionItem/resolve`: adds what the list left out.
pub fn resolve(snapshot: &Snapshot, client: &Client, mut item: Value) -> Result<Value, Failure> {
    if item["data"].is_null() {
        return Ok(item);
    }
    let origin: Origin =
        serde_json::from_value(item["data"].clone()).map_err(|_| Failure::InvalidParams)?;
    let current = |path: &Path, wanted: &str| {
        snapshot.file(path).filter(|file| revision(file) == wanted).ok_or(Failure::Modified)
    };
    current(&origin.caller, &origin.revision)?;
    let source = current(&origin.source, &origin.source_revision)?;
    let decl = source.index.decls.get(origin.symbol).ok_or(Failure::InvalidParams)?;
    if client.deferred_detail {
        item["detail"] = json!(match &origin.module {
            Some(module) => format!("{} (import {module})", decl.signature),
            None => decl.signature.clone(),
        });
    }
    if let Some(documentation) = documentation(client.completion_markdown, decl) {
        item["documentation"] = json!(documentation);
    }
    Ok(item)
}

fn members(resolver: &Resolver, owner: &str, is_type: bool, items: &mut Items) {
    let fits = |decl: &Decl| {
        !decl.name.starts_with("__")
            && match decl.kind {
                DeclKind::Method => decl.has_receiver != is_type,
                DeclKind::Field => !is_type,
                DeclKind::Variant => is_type,
                _ => false,
            }
    };
    for target in resolver.all_members(owner) {
        if fits(target.decl()) {
            let group = u32::from(target.decl().kind == DeclKind::Method);
            items.add_decl(&target.file, target.decl, group);
        }
    }
    items.end_scope();
    for name in resolver.traits_of(owner) {
        for target in resolver.all_members(&name) {
            if fits(target.decl()) {
                items.add_decl(&target.file, target.decl, 2);
            }
        }
    }
}

fn names(
    snapshot: &Snapshot,
    file: &Arc<SourceFile>,
    offset: usize,
    items: &mut Items,
    cancel: &Cancel,
) -> Result<(), Cancelled> {
    for (index, local) in file.index.locals_at(offset) {
        if !items.items.iter().any(|item| item.label == local.name) {
            items.add_decl(file, index, 0);
        }
    }
    items.end_scope();
    // The unfinished name may keep the file from parsing, so the last text
    // that did tells which files are visible.
    let resolver = Resolver::new(snapshot, file.clone());
    for (position, visible) in resolver.visible().iter().enumerate() {
        let is_own = position == 0;
        for (index, decl) in visible.index.top_level() {
            let is_usable = (is_own || !decl.is_private)
                && decl.kind != DeclKind::Macro
                && !decl.name.starts_with("__")
                && (is_own || decl.name != "main");
            if is_usable {
                items.add_decl(visible, index, if is_own { 1 } else { 3 });
            }
        }
        if is_own {
            items.end_scope();
        }
    }
    for import in &file.index.imports {
        for (original, local) in import.selection.iter().flatten() {
            if original != local {
                items.add(local, CompletionItemKind::FUNCTION, 1);
            }
        }
    }
    items.end_scope();
    for name in TYPES {
        items.add(name, CompletionItemKind::CLASS, 2);
    }
    for keyword in KEYWORDS {
        items.add(keyword, CompletionItemKind::KEYWORD, 2);
    }
    items.end_scope();
    cancel.check()?;
    // Everything needs an import when nothing is typed.
    if items.prefix.is_empty() || !snapshot.is_preloaded() {
        return Ok(());
    }
    let prefix = items.prefix.to_string();
    let found = candidates(&resolver, |decl| {
        !decl.name.starts_with("__")
            && !items.hidden.contains(&decl.name)
            && fuzzy_rank(&decl.name, &prefix).is_some_and(|rank| rank <= 1)
    });
    for candidate in found {
        cancel.check()?;
        let signature = &candidate.decl().signature;
        let deferred = items.client.deferred_detail;
        let replaced = items.replaced;
        let Some(item) = items.add_decl(&candidate.file, candidate.decl, 4) else { continue };
        let detail = format!("{signature} (import {})", candidate.module);
        if deferred {
            item.label_details = Some(CompletionItemLabelDetails {
                detail: None,
                description: Some(candidate.module.clone()),
            });
        } else {
            item.detail = Some(detail);
        }
        if let Some(data) = &mut item.data {
            data["module"] = json!(candidate.module);
        }
        let at = file.text.offset(candidate.import.range.start);
        match &mut item.text_edit {
            // Two edits may not touch, so one edit does both.
            Some(CompletionTextEdit::Edit(edit)) if at == Some(replaced.0) => {
                edit.new_text.insert_str(0, &candidate.import.new_text);
            }
            _ => item.additional_text_edits = Some(vec![candidate.import]),
        }
    }
    Ok(())
}

/// Modules and directories in `directory`: name, path, is a directory.
fn entries(directory: &std::path::Path) -> Vec<(String, std::path::PathBuf, bool)> {
    std::fs::read_dir(directory)
        .into_iter()
        .flatten()
        .flatten()
        .filter_map(|entry| {
            let path = entry.path();
            let name = entry.file_name().into_string().ok()?;
            if name.starts_with('.') {
                return None;
            }
            if path.is_dir() {
                return Some((name, path, true));
            }
            let module = name.strip_suffix(".ag")?.to_string();
            Some((module, path, false))
        })
        .collect()
}

fn modules(snapshot: &Snapshot, file: &Arc<SourceFile>, path: &[String], items: &mut Items) {
    let loader = snapshot.loader(&file.path);
    let mut roots: Vec<PathBuf> = file.path.parent().map(Path::to_path_buf).into_iter().collect();
    roots.extend(loader.cwd);
    roots.extend(loader.search_dirs);
    let mut seen = FxHashSet::default();
    for root in roots {
        let directory = path.iter().fold(root, |directory, segment| directory.join(segment));
        let mut found = entries(&directory);
        // A module that is open but not saved.
        let open = snapshot.documents.keys();
        for open in open.filter(|open| open.parent() == Some(directory.as_path())) {
            if let Some(name) = open.file_stem().and_then(|name| name.to_str()) {
                found.push((name.to_string(), open.clone(), false));
            }
        }
        for (name, module, is_directory) in found {
            let holds_modules = || entries(&module).iter().any(|(_, _, nested)| !nested);
            if (is_directory && !holds_modules()) || module == file.path || !seen.insert(name.clone()) {
                continue;
            }
            items.add(&name, CompletionItemKind::MODULE, 0);
        }
    }
}

/// The call around `offset`: its open parenthesis and the argument index.
fn enclosing_call(text: &str, offset: usize) -> Option<(usize, u32)> {
    let mut depth = 0usize;
    let mut argument = 0;
    for (at, character) in text[..offset].char_indices().rev() {
        match character {
            ')' | ']' | '}' => depth += 1,
            '(' if depth == 0 => return Some((at, argument)),
            '[' | '{' if depth == 0 => return None,
            '(' | '[' | '{' => depth -= 1,
            ',' if depth == 0 => argument += 1,
            ';' if depth == 0 => return None,
            _ => {}
        }
    }
    None
}

pub fn signature_help(
    snapshot: &Snapshot,
    client: &Client,
    file: &Arc<SourceFile>,
    offset: usize,
) -> Option<SignatureHelp> {
    let text = &file.text.content;
    if in_comment_or_string(text, offset) {
        return None;
    }
    let (callee, argument) = complete_call(file, offset).or_else(|| {
        let (open, argument) = enclosing_call(text, offset)?;
        let callee = file.text.word_at(generic_start(text, code_end(text, open)))?;
        Some((callee, argument))
    })?;
    let targets = callees(snapshot, file, callee, offset);
    let signatures: Vec<SignatureInformation> = targets
        .iter()
        .map(Target::decl)
        .filter(|decl| decl.kind.is_callable() || decl.kind == DeclKind::Variant)
        .map(|decl| signature(client, decl))
        .collect();
    let active = targets
        .iter()
        .position(|target| target.decl().parameters.len() as u32 > argument)
        .unwrap_or(0) as u32;
    (!signatures.is_empty()).then_some(SignatureHelp {
        signatures,
        active_signature: Some(active),
        active_parameter: Some(argument),
    })
}

/// The name of the parsed call around `offset`, and its argument there.
fn complete_call(file: &SourceFile, offset: usize) -> Option<(Bytes, u32)> {
    let text = &file.text.content;
    let calls = file.index.calls.iter().filter_map(|call| {
        // The arguments start at the parenthesis after the name and `<..>`.
        let from = call.arguments.first().map_or(call.span.1, |first| first.0);
        let tokens = agc::grammar::source_tokens(&text[call.callee.1..from]);
        let open = tokens.iter().rfind(|token| token.kind == Token::LeftParen)?;
        let open = call.callee.1 + open.span.end;
        (open <= offset && offset < call.span.1).then_some(call)
    });
    let call = calls.min_by_key(|call| call.span.1 - call.span.0)?;
    let ends = call.arguments.iter().zip(call.arguments.iter().skip(1));
    let argument = ends
        .filter(|(end, next)| {
            let gap = agc::grammar::source_tokens(&text[end.1..next.0]);
            let comma = gap.iter().find(|token| token.kind == Token::Comma);
            comma.is_some_and(|comma| end.1 + comma.span.end <= offset)
        })
        .count();
    Some((call.callee, argument as u32))
}

/// The end of the last token before `end` that is not a comment.
pub fn code_end(text: &str, end: usize) -> usize {
    let tokens = agc::grammar::source_tokens(&text[..end]);
    let last = tokens.iter().rfind(|token| !matches!(token.kind, Token::Comment { .. }));
    last.map_or(0, |token| token.span.end)
}

/// The start of `<T>` that ends at `end`, or `end`.
fn generic_start(text: &str, end: usize) -> usize {
    if !text[..end].ends_with('>') {
        return end;
    }
    let mut depth = 0usize;
    for (at, character) in text[..end].char_indices().rev() {
        match character {
            '>' => depth += 1,
            '<' => depth -= 1,
            _ => {}
        }
        if depth == 0 {
            return code_end(text, at);
        }
    }
    end
}

/// The declarations the unfinished call at `callee` may name.
fn callees(snapshot: &Snapshot, file: &Arc<SourceFile>, callee: Bytes, offset: usize) -> Vec<Target> {
    let text = &file.text.content;
    let name = file.text.slice(callee);
    // A complete call is resolved as the checker sees it.
    let resolver = Resolver::new(snapshot, file.clone());
    if let Some(known) = file.index.name_at(callee.0).filter(|known| known.span == callee) {
        let targets = resolver.resolve(known);
        if !targets.is_empty() {
            return targets;
        }
    }
    let before = text[..callee.0].trim_end();
    if before.ends_with('.') {
        // Cut the call out before asking for the receiver's type.
        let line = text[offset..].find([';', '\n']).map_or(text.len(), |end| offset + end);
        return match receiver(snapshot, file, before.len() - 1, line) {
            Some((owner, _, analysis)) => {
                Resolver::with_analysis(snapshot, file.clone(), analysis).members(&owner, name)
            }
            None => Vec::new(),
        };
    }
    let wanted = if before.ends_with('@') { DeclKind::Macro } else { DeclKind::Function };
    resolver.top_level(name, |kind| kind == wanted)
}

fn signature(client: &Client, decl: &Decl) -> SignatureInformation {
    let label = decl.signature.clone();
    let mut from = label.find(&format!("{}", decl.name)).map_or(0, |at| at + decl.name.len());
    from += label[from..].find('(').unwrap_or(0);
    let units = |text: &str| text.encode_utf16().count() as u32;
    let parameters = decl.parameters.iter().map(|parameter| {
        let start = label[from..].find(parameter.as_str()).map_or(from, |at| from + at);
        from = start + parameter.len();
        ParameterInformation {
            label: if client.signature_label_offsets {
                ParameterLabel::LabelOffsets([units(&label[..start]), units(&label[..from])])
            } else {
                ParameterLabel::Simple(parameter.clone())
            },
            documentation: None,
        }
    });
    let parameters = parameters.collect();
    SignatureInformation {
        label,
        documentation: Some(Documentation::MarkupContent(markup(
            client.signature_markdown,
            documented(decl, client.signature_markdown),
        ))),
        parameters: Some(parameters),
        active_parameter: None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn at_end(text: &str) -> Context {
        let word = text.trim_end_matches(|last: char| last.is_alphanumeric() || last == '_').len();
        context(text, word)
    }

    #[test]
    fn the_text_before_the_cursor_selects_the_context() {
        assert_eq!(at_end("import std.me"), Context::Module(vec!["std".to_string()]));
        assert_eq!(
            at_end("import std.io { pr"),
            Context::Selection {
                path: vec!["std".to_string(), "io".to_string()],
                taken: Vec::new()
            }
        );
        assert_eq!(at_end("import std.io { print a"), Context::As);
        assert_eq!(at_end("import std.io { print as p"), Context::None);
        assert_eq!(at_end("void f() { v.pu"), Context::Member(12));
        assert_eq!(at_end("void f() { @pri"), Context::Macro);
        assert_eq!(at_end("void f() { ret"), Context::Name);
        assert_eq!(at_end("void f() { // v.pu"), Context::None);
        assert_eq!(at_end("void f() { str s = \"v.pu"), Context::None);
    }

    #[test]
    fn a_receiver_is_a_whole_postfix_expression() {
        let start = |text: &str| text[receiver_start(text, text.len())..].to_string();
        assert_eq!(start("return a + v.items[i + 1].get(2)"), "v.items[i + 1].get(2)");
        assert_eq!(start("x = Vec<i64>.new()"), "Vec<i64>.new()");
        assert_eq!(start("f(value"), "value");
    }

    #[test]
    fn the_enclosing_call_counts_arguments_at_its_own_depth() {
        assert_eq!(enclosing_call("f(a, g(1, 2), ", 14), Some((1, 2)));
        assert_eq!(enclosing_call("f(a); b", 7), None);
    }
}
