//! Binds the names of a file to declarations, with the checker's facts.

use std::cell::OnceCell;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use agc::types::Type;

use crate::analysis::Analysis;
use crate::features::base_name;
use crate::index::{Decl, DeclKind, Name, Role};
use crate::text::Bytes;
use crate::workspace::{Cancel, Cancelled, Snapshot, SourceFile};

const MAX_ALIASES: usize = 16;

/// A declaration in some file.
#[derive(Clone)]
pub struct Target {
    pub file: Arc<SourceFile>,
    pub decl: usize,
}

impl Target {
    pub fn decl(&self) -> &Decl {
        &self.file.index.decls[self.decl]
    }

    /// Every declaration of `file`.
    pub fn all_in(file: &Arc<SourceFile>) -> impl Iterator<Item = Target> + use<'_> {
        (0..file.index.decls.len()).map(|decl| Target { file: file.clone(), decl })
    }
}

impl PartialEq for Target {
    fn eq(&self, other: &Self) -> bool {
        self.decl == other.decl && self.file.path == other.file.path
    }
}

/// One file with the facts to resolve its names.
pub struct Resolver<'a> {
    pub snapshot: &'a Snapshot,
    pub file: Arc<SourceFile>,
    /// Filled when a name needs them: syntax alone answers many requests.
    analysis: OnceCell<Arc<Analysis>>,
    visible: OnceCell<Vec<Arc<SourceFile>>>,
}

/// The name of the type whose members a value of type `ty` has.
pub fn member_owner(ty: &Type) -> String {
    match ty {
        Type::Named { path, .. } => {
            // A const generic instance is named by its symbol.
            let name = path.last().map(String::as_str).unwrap_or_default();
            name.split("__const_").next().unwrap_or(name).to_string()
        }
        Type::Reference { inner, .. } | Type::Pointer { inner, .. } => member_owner(inner),
        Type::Slice { .. } | Type::Array { .. } | Type::Tuple(_) => "Slice".to_string(),
        Type::Optional { .. } => "Optional".to_string(),
        Type::Task(_) => "Task".to_string(),
        Type::Primitive(_) => ty.to_string(),
        Type::Unit | Type::Never | Type::Function { .. } | Type::Null | Type::Unknown => {
            String::new()
        }
    }
}

impl<'a> Resolver<'a> {
    pub fn new(snapshot: &'a Snapshot, file: Arc<SourceFile>) -> Self {
        Self { snapshot, file, analysis: OnceCell::new(), visible: OnceCell::new() }
    }

    pub fn with_analysis(
        snapshot: &'a Snapshot,
        file: Arc<SourceFile>,
        analysis: Arc<Analysis>,
    ) -> Self {
        Self { snapshot, file, analysis: OnceCell::from(analysis), visible: OnceCell::new() }
    }

    pub fn analysis(&self) -> &Analysis {
        self.analysis.get_or_init(|| self.snapshot.analysis(&self.file.path))
    }

    /// The files whose declarations the file can name, itself first.
    pub fn visible(&self) -> &[Arc<SourceFile>] {
        self.visible.get_or_init(|| {
            let imported = self.analysis().files.iter().filter(|path| **path != self.file.path);
            std::iter::once(self.file.clone())
                .chain(imported.filter_map(|path| self.snapshot.file(path)))
                .collect()
        })
    }

    fn own(&self, decl: usize) -> Vec<Target> {
        vec![Target { file: self.file.clone(), decl }]
    }

    pub fn resolve(&self, name: &Name) -> Vec<Target> {
        let text = self.file.text.slice(name.span);
        match &name.role {
            Role::Declaration(decl) | Role::Local(decl) => self.own(*decl),
            Role::Value { call } => self
                .callee(*call, text)
                .unwrap_or_else(|| self.top_level(text, |kind| !matches!(kind, DeclKind::Macro))),
            Role::Type => self.top_level(text, DeclKind::is_type),
            Role::Macro => self.top_level(text, |kind| kind == DeclKind::Macro),
            Role::Member { receiver, call } => self.callee(*call, text).unwrap_or_else(|| {
                let mut members = self.members_of(*receiver, text);
                // A field and a method can share a name.
                let is_wanted =
                    |target: &Target| (target.decl().kind == DeclKind::Method) == call.is_some();
                if members.iter().any(is_wanted) {
                    members.retain(is_wanted);
                }
                members
            }),
            Role::StaticMember { owner, call, .. } => {
                self.callee(*call, text).unwrap_or_else(|| self.members(owner, text))
            }
            Role::LiteralField { literal, owner } => {
                let owner =
                    owner.clone().or_else(|| self.analysis().types.get(literal).map(member_owner));
                owner.map(|owner| self.members(&owner, text)).unwrap_or_default()
            }
            Role::Variant { scrutinee } => self.members_of(*scrutinee, text),
            Role::Module(_) => Vec::new(),
            Role::Imported { import } => {
                let import = &self.file.index.imports[*import];
                let original = import
                    .selection
                    .iter()
                    .flatten()
                    .find(|(_, local)| local == text)
                    .map_or(text, |(original, _)| original.as_str());
                let mut found = self.exported(original);
                let module: PathBuf = import.path.iter().collect();
                let is_from =
                    |target: &Target| target.file.path.with_extension("").ends_with(&module);
                // A package alias does not spell its file.
                if found.iter().any(is_from) {
                    found.retain(is_from);
                }
                found
            }
        }
    }

    /// Members named `name` of the type of the expression at `value`.
    fn members_of(&self, value: Bytes, name: &str) -> Vec<Target> {
        let ty = self.analysis().types.get(&value);
        ty.map(|ty| self.members(&member_owner(ty), name)).unwrap_or_default()
    }

    /// `text`, a description of `target`, with the type arguments that the
    /// use at `name` gives the type parameters of its owner.
    pub fn instantiated(&self, name: &Name, target: &Target, text: String) -> String {
        let arguments: Vec<String> = match &name.role {
            Role::Member { receiver, .. } => {
                let mut ty = self.analysis().types.get(receiver);
                while let Some(Type::Reference { inner, .. } | Type::Pointer { inner, .. }) = ty {
                    ty = Some(inner);
                }
                match ty {
                    Some(Type::Named { generics, .. }) => generics.iter().map(display).collect(),
                    _ => return text,
                }
            }
            Role::StaticMember { arguments, .. } => arguments
                .iter()
                .map(|argument| self.file.text.slice(*argument).to_string())
                .collect(),
            _ => return text,
        };
        let member = target.decl().span;
        // Those the member has itself stay as they are.
        let parameters = target.file.index.decls.iter().filter(|decl| {
            decl.kind == DeclKind::TypeParameter
                && decl.name_span.0 < member.0
                && decl.scope.is_some_and(|scope| scope.0 <= member.0 && member.1 <= scope.1)
        });
        let bindings: Vec<(&str, &String)> =
            parameters.map(|decl| decl.name.as_str()).zip(&arguments).collect();
        let is_word = |character: char| character.is_alphanumeric() || character == '_';
        let mut out = String::with_capacity(text.len());
        let mut rest = text.as_str();
        while !rest.is_empty() {
            let word = rest.find(|character| !is_word(character)).unwrap_or(rest.len());
            let (word, after) = rest.split_at(word);
            let bound = bindings.iter().find(|(name, _)| *name == word);
            out.push_str(bound.map_or(word, |(_, argument)| argument));
            let gap = after.find(is_word).unwrap_or(after.len());
            out.push_str(&after[..gap]);
            rest = &after[gap..];
        }
        out
    }

    /// The overload the checker selected for the call at `call`.
    fn callee(&self, call: Option<Bytes>, name: &str) -> Option<Vec<Target>> {
        let location = self.analysis().callees.get(&call?)?;
        let file = self.visible().iter().find(|file| file.path == location.path)?;
        let original = self.original_name(name);
        let decl = file
            .index
            .decls
            .iter()
            .position(|decl| {
                decl.name_span == location.span && (decl.name == name || decl.name == original)
            })
            .or_else(|| file.index.decls.iter().position(|decl| decl.name_span == location.span))?;
        // The compiler resolves calls to another file's private functions too.
        if file.index.decls[decl].is_private && file.path != self.file.path {
            return None;
        }
        // An alias calls a declaration of another name.
        let decl_name = &file.index.decls[decl].name;
        (decl_name == name || original == *decl_name)
            .then(|| vec![Target { file: file.clone(), decl }])
    }

    /// The exported name a selective import binds to `name`, in this file or
    /// one it imports.
    fn original_name<'n>(&'n self, name: &'n str) -> &'n str {
        let selections = |file: &'n SourceFile| {
            file.index.imports.iter().flat_map(|import| import.selection.iter().flatten())
        };
        std::iter::once(&self.file)
            .chain(self.visible())
            .flat_map(|file| selections(file))
            .find(|(_, local)| local == name)
            .map_or(name, |(original, _)| original)
    }

    /// The type an alias stands for.
    fn unaliased(&self, owner: &str) -> String {
        let mut owner = owner.to_string();
        // An alias cycle is an error the checker reports.
        for _ in 0..MAX_ALIASES {
            let aliased =
                self.top_level(&owner, |kind| kind == DeclKind::TypeAlias).first().and_then(
                    |alias| Some(base_name(alias.decl().signature.split_once('=')?.1.trim())),
                );
            match aliased {
                Some(name) => owner = name,
                None => break,
            }
        }
        owner
    }

    /// Declarations of `name` in the files this one imports.
    fn exported(&self, name: &str) -> Vec<Target> {
        let decls = self.visible()[1..].iter().flat_map(|file| {
            let decls = file.index.top_level();
            decls.map(|(decl, _)| Target { file: file.clone(), decl })
        });
        decls.filter(|target| target.decl().name == name && !target.decl().is_private).collect()
    }

    pub fn top_level(&self, name: &str, accepts: impl Fn(DeclKind) -> bool) -> Vec<Target> {
        let find = |name: &str, files: &[Arc<SourceFile>]| -> Vec<Target> {
            files
                .iter()
                .flat_map(|file| {
                    file.index
                        .top_level()
                        .filter(|(_, decl)| {
                            decl.name == name
                                && accepts(decl.kind)
                                && (!decl.is_private || file.path == self.file.path)
                        })
                        .map(|(decl, _)| Target { file: file.clone(), decl })
                })
                .collect()
        };
        let own = find(name, std::slice::from_ref(&self.file));
        if own.is_empty() { find(self.original_name(name), &self.visible()[1..]) } else { own }
    }

    /// Members named `name` of the type or trait `owner`, then those its
    /// traits declare.
    pub fn members(&self, owner: &str, name: &str) -> Vec<Target> {
        let members: Vec<Target> =
            self.all_members(owner).filter(|target| target.decl().name == name).collect();
        if members.is_empty() && !owner.is_empty() {
            let original = self.unaliased(owner);
            if original != owner {
                return self.members(&original, name);
            }
        }
        if !members.is_empty() || owner.is_empty() {
            return members;
        }
        let traits = self.traits_of(owner);
        self.visible()
            .iter()
            .flat_map(Target::all_in)
            .filter(|target| {
                let decl = target.decl();
                decl.name == name
                    && decl.trait_name.is_none()
                    && decl.container.as_ref().is_some_and(|container| traits.contains(container))
            })
            .collect()
    }

    pub fn all_members(&self, owner: &str) -> impl Iterator<Item = Target> {
        self.visible().iter().flat_map(Target::all_in).filter(move |target| {
            let decl = target.decl();
            !owner.is_empty()
                && decl.container.as_deref() == Some(owner)
                && (!decl.is_private || target.file.path == self.file.path)
        })
    }

    /// Traits with a method implemented for `owner`.
    pub fn traits_of(&self, owner: &str) -> Vec<String> {
        let mut traits: Vec<String> =
            self.all_members(owner).filter_map(|target| target.decl().trait_name.clone()).collect();
        traits.sort();
        traits.dedup();
        traits
    }

    /// The type of a declaration as text, inferred when it is not written.
    pub fn type_of(&self, target: &Target) -> Option<String> {
        let decl = target.decl();
        if let Some(ty) = &decl.type_text {
            return Some(ty.clone());
        }
        if target.file.path != self.file.path {
            return None;
        }
        if let Some(initializer) = decl.initializer {
            return self.analysis().types.get(&initializer).filter(|ty| known(ty)).map(display);
        }
        // Loop, pattern and lambda bindings have the type of their uses.
        self.file
            .index
            .names
            .iter()
            .filter(|name| name.role == Role::Local(target.decl))
            .find_map(|name| self.analysis().types.get(&name.span).filter(|ty| known(ty)))
            .map(display)
    }
}

pub fn known(ty: &Type) -> bool {
    !matches!(ty, Type::Unknown | Type::Never | Type::Null)
}

pub fn display(ty: &Type) -> String {
    agc::diagnostics::readable(&ty.to_string()).into_owned()
}

/// A name that refers to a declaration.
pub struct Use {
    pub file: Arc<SourceFile>,
    pub span: Bytes,
    /// It may also refer to something else.
    pub is_ambiguous: bool,
}

/// Every use of `targets` in the workspace and in `from`, the file that asks.
/// Declarations are included.
/// `with_aliases` adds uses that spell an import's alias.
pub fn references(
    snapshot: &Snapshot,
    from: &Path,
    targets: &[Target],
    with_aliases: bool,
    cancel: &Cancel,
) -> Result<Vec<Use>, Cancelled> {
    let Some(first) = targets.first() else {
        return Ok(Vec::new());
    };
    let decl = first.decl();
    let mut names = vec![decl.name.clone()];
    // A local's uses are in its own file.
    let paths: Vec<PathBuf> = if decl.scope.is_some() {
        vec![first.file.path.clone()]
    } else {
        let mut paths = snapshot.workspace_files();
        for path in targets.iter().map(|target| target.file.path.as_path()).chain([from]) {
            if !paths.iter().any(|known| known == path) {
                paths.push(path.to_path_buf());
            }
        }
        paths
    };
    let mut candidates: Vec<Arc<SourceFile>> =
        paths.iter().filter_map(|path| snapshot.file(path)).collect();
    if with_aliases && decl.scope.is_none() {
        let selections = candidates
            .iter()
            .flat_map(|file| &file.index.imports)
            .flat_map(|import| import.selection.iter().flatten());
        let aliases =
            selections.filter(|(original, local)| *original == names[0] && local != original);
        let aliases: Vec<String> = aliases.map(|(_, local)| local.clone()).collect();
        names.extend(aliases);
    }
    candidates.retain(|file| names.iter().any(|name| file.text.content.contains(name)));
    let next = std::sync::atomic::AtomicUsize::new(0);
    let found = parking_lot::Mutex::new(Vec::new());
    let workers =
        std::thread::available_parallelism().map_or(2, |count| count.get() / 2).clamp(1, 8);
    std::thread::scope(|scope| {
        for _ in 0..workers.min(candidates.len()) {
            scope.spawn(|| {
                while !cancel.is_cancelled() {
                    let index = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                    let Some(file) = candidates.get(index) else { return };
                    let uses = uses_in(snapshot, file, targets, &names);
                    let uses = uses.into_iter();
                    found
                        .lock()
                        .extend(uses.map(|(span, is_ambiguous)| (index, span, is_ambiguous)));
                }
            });
        }
    });
    cancel.check()?;
    let mut found = found.into_inner();
    found.sort_unstable();
    let locate = |(index, span, is_ambiguous): (usize, Bytes, bool)| Use {
        file: candidates[index].clone(),
        span,
        is_ambiguous,
    };
    Ok(found.into_iter().map(locate).collect())
}

fn uses_in(
    snapshot: &Snapshot,
    file: &Arc<SourceFile>,
    targets: &[Target],
    names: &[String],
) -> Vec<(Bytes, bool)> {
    let named: Vec<&Name> = file
        .index
        .names
        .iter()
        .filter(|candidate| {
            let text = file.text.slice(candidate.span);
            names.iter().any(|name| name == text)
        })
        .collect();
    // Names bound by syntax alone need no type check.
    let bound = |candidate: &&Name| {
        matches!(candidate.role, Role::Declaration(_) | Role::Local(_) | Role::Module(_))
    };
    if named.iter().all(bound) {
        return named
            .into_iter()
            .filter(|candidate| match candidate.role {
                Role::Declaration(decl) | Role::Local(decl) => {
                    targets.contains(&Target { file: file.clone(), decl })
                }
                _ => false,
            })
            .map(|candidate| (candidate.span, false))
            .collect();
    }
    let resolver = Resolver::new(snapshot, file.clone());
    named
        .into_iter()
        .filter_map(|candidate| {
            let found = resolver.resolve(candidate);
            let matches = found.iter().filter(|found| targets.contains(found)).count();
            // Other overloads of a function do not make its calls unclear.
            let is_ambiguous = matches < found.len()
                && found.iter().any(|found| found.decl().trait_name.is_some());
            (matches > 0).then_some((candidate.span, is_ambiguous))
        })
        .collect()
}

/// The declarations a rename or a reference search covers: a trait method with
/// its implementations, and overloads chosen by the same name use.
pub fn family(snapshot: &Snapshot, resolver: &Resolver, targets: Vec<Target>) -> Vec<Target> {
    let Some(method) = targets.iter().map(Target::decl).find(|decl| decl.kind == DeclKind::Method)
    else {
        return targets;
    };
    let is_trait =
        |name: &str| !resolver.top_level(name, |kind| kind == DeclKind::Trait).is_empty();
    let Some(trait_name) = method
        .trait_name
        .clone()
        .or_else(|| method.container.clone().filter(|container| is_trait(container)))
    else {
        return targets;
    };
    let name = method.name.clone();
    let mut family = targets;
    let files = snapshot.workspace_files().into_iter().filter_map(|path| snapshot.file(&path));
    for file in files.chain(resolver.visible().iter().cloned()) {
        for target in Target::all_in(&file) {
            let candidate = target.decl();
            let related = candidate.name == name
                && candidate.kind == DeclKind::Method
                && (candidate.trait_name.as_ref() == Some(&trait_name)
                    || candidate.container.as_ref() == Some(&trait_name));
            if related && !family.contains(&target) {
                family.push(target);
            }
        }
    }
    family
}
