//! Declarations that need a new import, and whether adding it is safe.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use agc::diagnostics::DiagnosticCode;
use agc::frontend::Tooling;
use agc::module_loader::module_loader_default_dirs;
use lsp_types::TextEdit;
use rustc_hash::FxHashSet;

use crate::analysis::Problem;
use crate::index::{Decl, DeclKind};
use crate::resolve::Resolver;
use crate::workspace::{Imports, SourceFile, source_files};

pub struct Candidate {
    pub module: String,
    pub file: Arc<SourceFile>,
    pub decl: usize,
    pub import: TextEdit,
}

impl Candidate {
    pub fn decl(&self) -> &Decl {
        &self.file.index.decls[self.decl]
    }
}

/// Public declarations `accepts`, from modules the file does not see yet.
pub fn candidates(resolver: &Resolver, accepts: impl Fn(&Decl) -> bool) -> Vec<Candidate> {
    let snapshot = resolver.snapshot;
    let mut paths = snapshot.workspace_files();
    for root in module_loader_default_dirs(None) {
        paths.extend(source_files(&root.join("std")));
    }
    paths.sort();
    paths.dedup();
    let visible: FxHashSet<&Path> =
        resolver.visible().iter().map(|file| file.path.as_path()).collect();
    let mut search = Search::new(resolver);
    let mut found = Vec::new();
    for path in paths.iter().filter(|path| !visible.contains(path.as_path())) {
        let Some(file) = snapshot.file(path) else { continue };
        let mut module: Option<Option<String>> = None;
        for (decl, declared) in file.index.top_level() {
            let offered = !declared.is_private && accepts(declared);
            // Macros are not imported, and `main` belongs to its program.
            if !offered || declared.kind == DeclKind::Macro || declared.name == "main" {
                continue;
            }
            let module = module.get_or_insert_with(|| {
                let name = search.module_name(path)?;
                search.is_safe(&file, &name).then_some(name)
            });
            if let Some(module) = module {
                let import = insertion(&resolver.file, module);
                found.push(Candidate { module: module.clone(), file: file.clone(), decl, import });
            }
        }
    }
    found
}

/// Adds `import module;` after the last import, or at the top.
fn insertion(file: &SourceFile, module: &str) -> TextEdit {
    let text = &file.text;
    let newline = text.newline();
    match file.index.imports.last() {
        Some(last) => TextEdit::new(
            text.range((last.span.1, last.span.1)),
            format!("{newline}import {module};"),
        ),
        None => TextEdit::new(text.range((0, 0)), format!("import {module};{newline}")),
    }
}

/// The parameter types as written.
fn types(decl: &Decl) -> Vec<&str> {
    let parameters = decl.parameters.iter().zip(&decl.parameter_names);
    parameters
        .map(|(parameter, name)| {
            parameter.strip_suffix(name.as_str()).unwrap_or(parameter).trim_end()
        })
        .collect()
}

struct Search<'a> {
    resolver: &'a Resolver<'a>,
    imports: Imports<'a>,
    roots: Vec<PathBuf>,
    /// The file and what it imports. Filled when a candidate needs it.
    imported: Vec<Arc<SourceFile>>,
}

impl<'a> Search<'a> {
    fn new(resolver: &'a Resolver<'a>) -> Self {
        let from = &resolver.file.path;
        let mut roots: Vec<PathBuf> = from.parent().map(Path::to_path_buf).into_iter().collect();
        let imports = Imports::new(resolver.snapshot);
        roots.extend(resolver.snapshot.loader(from, imports.vfs.clone()).search_dirs);
        Self { resolver, imports, roots, imported: Vec::new() }
    }

    /// The shortest name that reaches `path` from the file.
    fn module_name(&mut self, path: &Path) -> Option<String> {
        let mut names: Vec<Vec<String>> = self
            .roots
            .iter()
            .filter_map(|root| {
                let root = crate::analysis::canonical(root);
                let relative = path.strip_prefix(&root).ok()?.with_extension("");
                relative
                    .components()
                    .map(|component| component.as_os_str().to_str().map(str::to_string))
                    .collect()
            })
            .collect();
        names.sort_by_key(Vec::len);
        let from = &self.resolver.file.path;
        names
            .into_iter()
            .find(|name| self.imports.find(from, name).as_deref() == Some(path))
            .map(|name| name.join("."))
    }

    /// `known`, then `file` and everything it imports beyond them.
    fn closure(
        &mut self,
        file: &Arc<SourceFile>,
        known: &[Arc<SourceFile>],
    ) -> Vec<Arc<SourceFile>> {
        let mut found = vec![file.clone()];
        let mut next = 0;
        while next < found.len() {
            let current = found[next].clone();
            next += 1;
            for import in &current.index.imports {
                let path = self.imports.find(&current.path, &import.path);
                let imported = path.and_then(|path| self.resolver.snapshot.file(&path));
                let Some(imported) = imported else { continue };
                if !known.iter().chain(&found).any(|file| file.path == imported.path) {
                    found.push(imported);
                }
            }
        }
        found
    }

    /// Whether the file still means the same with `file` imported.
    fn is_safe(&mut self, file: &Arc<SourceFile>, module: &str) -> bool {
        // The entry module every program gets does not count: its names are
        // not the file's.
        if self.imported.is_empty() {
            self.imported = self.closure(&self.resolver.file, &[]);
        }
        let visible = std::mem::take(&mut self.imported);
        let added = self.closure(file, &visible);
        let is_safe = self.is_safe_with(&visible, &added, module);
        self.imported = visible;
        is_safe
    }

    fn is_safe_with(
        &self,
        visible: &[Arc<SourceFile>],
        added: &[Arc<SourceFile>],
        module: &str,
    ) -> bool {
        let exported = |file: &'_ Arc<SourceFile>| -> Vec<(usize, Decl)> {
            file.index
                .top_level()
                .filter(|(_, decl)| !decl.is_private && decl.name != "main")
                .map(|(index, decl)| (index, decl.clone()))
                .collect()
        };
        let mut seen: Vec<Decl> =
            visible.iter().flat_map(&exported).map(|(_, decl)| decl).collect();
        let own = visible.first().map_or(0, |file| exported(file).len());
        let mut must_check = false;
        for (_, decl) in added.iter().flat_map(&exported) {
            for (index, other) in
                seen.iter().enumerate().filter(|(_, other)| other.name == decl.name)
            {
                let overloads = decl.kind == DeclKind::Function && other.kind == DeclKind::Function;
                let is_same = types(&decl) == types(other);
                // The checker lets this pass, but no call could choose.
                // Elsewhere, equal functions belong to different targets.
                if overloads && is_same && index < own {
                    return false;
                }
                must_check |= !overloads
                    || is_same
                    || (decl.parameters.len() == other.parameters.len() && self.calls(&decl.name));
            }
            seen.push(decl);
        }
        !must_check || self.checks_with(module)
    }

    fn calls(&self, name: &str) -> bool {
        let file = &self.resolver.file;
        file.index.calls.iter().any(|call| file.text.slice(call.callee) == name)
    }

    /// Asks the checker whether the import adds an error.
    fn checks_with(&self, module: &str) -> bool {
        let file = &self.resolver.file;
        let edit = insertion(file, module);
        let at = file.text.offset(edit.range.start).unwrap_or(0);
        let mut text = file.text.content.clone();
        text.insert_str(at, &edit.new_text);
        let analysis = self.resolver.snapshot.analyze_text(&file.path, &text, Tooling::Diagnostics);
        let before = &self.resolver.analysis().problems;
        let existed = |new: &Problem| {
            before.iter().filter(|old| !old.is_warning).any(|old| {
                if old.location.path != new.location.path {
                    return false;
                }
                let (mut start, mut end) = match &old.code {
                    Some(DiagnosticCode::UnknownName { name, .. })
                        if old.location.path == file.path =>
                    {
                        let span = old.location.span;
                        file.index
                            .calls
                            .iter()
                            .find(|call| call.span == span && file.text.slice(call.callee) == name)
                            .map(|call| call.callee)
                            .or_else(|| {
                                file.index
                                    .names
                                    .iter()
                                    .find(|entry| {
                                        span.0 <= entry.span.0
                                            && entry.span.1 <= span.1
                                            && file.text.slice(entry.span) == name
                                    })
                                    .map(|entry| entry.span)
                            })
                            .unwrap_or(span)
                    }
                    _ => old.location.span,
                };
                if old.location.path == file.path && start >= at {
                    start += edit.new_text.len();
                    end += edit.new_text.len();
                }
                let (lo, hi) = new.location.span;
                match (&old.code, &new.code) {
                    // Resolving a name may reveal a problem at that identifier.
                    // A different suggestion does not change the problem.
                    (Some(DiagnosticCode::UnknownName { .. }), _) => lo < end && start < hi,
                    _ => (start, end) == (lo, hi) && old.code == new.code,
                }
            })
        };
        analysis.problems.iter().filter(|problem| !problem.is_warning).all(existed)
    }
}
