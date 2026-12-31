use std::path::{Path, PathBuf};

use rustc_hash::{FxHashMap, FxHashMap as HashMap};
use serde::{Deserialize, Serialize};

use crate::attributes::function_link_name;
use crate::diagnostics::{Diagnostic, messages as msg};
use crate::lexer::Span;
use crate::mangling::fnv1a64;
use crate::parser;
use crate::parser::ast;
use crate::semantic::borrow_check::Flow;
use crate::semantic::monomorph::instance_declaration;
use crate::semantic::unsafety::UnsafeReason;
use crate::source_map::SourceMap;
use crate::template_facts::{self, ChosenCalls, TemplateFacts};
use crate::types::{
    Type, TypeContext, choose_enum_backing_type, parse_struct_attributes, struct_layout,
};
use crate::vfs::Vfs;

/// Interface file header. Change the last byte with any change to the types
/// below or to what their strings mean; other versions are rejected.
const MODULE_MAGIC: &[u8; 6] = b"AGM\x00\x00\x1d";

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ModuleArtifact {
    pub module_name: String,
    pub module_path: String,
    pub source_path: String,
    pub source_hash_fnv1a64: u64,
    pub compiler_version: String,
    pub target_triple: String,
    pub code_artifacts: ModuleCodeArtifacts,
    pub module_deps: Vec<String>,
    pub transitive_deps: Vec<String>,
    pub exports: Vec<ModuleExport>,
    /// Private declarations of this module needed to compile and link
    /// instantiations of its published templates; never exposed to source-level
    /// name lookup.
    #[serde(default)]
    pub internal_exports: Vec<ModuleExport>,
    pub native_libs: Vec<String>,
    pub native_lib_paths: Vec<String>,
    pub generic_templates: Vec<String>,
    /// What the checker decided about the bodies in `generic_templates`.
    pub template_facts: TemplateFacts,
    /// The default methods that the impls in `generic_templates` take.
    pub trait_defaults: TraitDefaults,
    pub const_templates: Vec<String>,
    /// The names that are types in the module's source. How a published
    /// declaration parses depends on them.
    pub type_names: Vec<String>,
    /// Debug-stripped, pre-optimization LLVM bitcode of this module so
    /// downstream `#[kernel]` functions can link non-generic helper definitions
    /// and constant globals into NVPTX device modules under cached builds.
    pub device_bitcode: Vec<u8>,
    /// `DEVICE_TRAPS` symbols defined in `device_bitcode` from their canonical
    /// std source file, so downstream NVPTX linking rewrites them to traps
    /// without colliding with user functions of the same name.
    pub device_trap_symbols: Vec<String>,
    /// Link names of the functions that are unsafe to call: that depends on
    /// their bodies, which importers do not see.
    pub unsafe_to_call: Vec<(String, UnsafeReason)>,
    /// What a call of an exported function stores of its arguments in others,
    /// by link name. Lists each function whose arguments can lead to a view.
    #[serde(default)]
    pub view_flows: Vec<(String, Vec<Flow>)>,
    #[serde(skip)]
    pub artifact_path: Option<PathBuf>,
    /// Active cfg flags of the current build when this artifact was imported.
    #[serde(skip)]
    pub active_cfg: crate::cfg::CfgSet,
    /// The parsed `generic_templates`, once `set_active_cfg` ran. Every phase
    /// gets the same expansions of their macros, whose ids the checker's
    /// choices are looked up by.
    #[serde(skip)]
    pub expanded_templates: Option<ExpandedTemplates>,
}

/// The parsed `generic_templates`, with the decisions of the module's checker
/// written in.
#[derive(Debug, Clone, Default)]
pub struct ExpandedTemplates {
    /// The macro definitions as written.
    macros: Vec<ast::Item>,
    items: Vec<ast::Item>,
    calls: ChosenCalls,
    /// `const_templates`, parsed and configured.
    consts: Vec<ast::Program>,
}

/// What the published templates take from declarations outside their own text:
/// the default methods of the impls, which the module's build chose, as their
/// bounds depend on what it imports, and the macros of other modules.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct TraitDefaults {
    /// The traits and macros that other modules declare.
    foreign: Vec<ForeignItem>,
    /// In the order in which each impl got its copies.
    copies: Vec<CopiedDefault>,
}

/// A declaration of another module, as that module writes it.
#[derive(Debug, Clone, Serialize, Deserialize)]
struct ForeignItem {
    source_path: String,
    text: String,
    /// The names that are types in that module's source.
    type_names: Vec<String>,
}

#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
struct CopiedDefault {
    /// The index of the impl in `generic_templates`.
    template: usize,
    /// The index of the trait in `generic_templates`, or past its end in `foreign`.
    source: usize,
    /// Where the method's name starts in the text of the trait.
    start: usize,
}

impl TraitDefaults {
    /// The defaults that the impls in `templates` got, and where the foreign
    /// declarations are that the templates need.
    pub(crate) fn collect(
        sources: &SourceMap,
        templates: &[&ast::Item],
        program: &ast::Program,
        modules: &[ModuleArtifact],
    ) -> (Self, Vec<Span>) {
        let mut defaults = Self::default();
        let mut foreign_spans: Vec<Span> = Vec::new();
        for (template, item) in templates.iter().enumerate() {
            let ast::ItemKind::Impl(impl_item) = &item.kind else { continue };
            for member in &impl_item.items {
                let ast::ImplItemKind::Function(method) = member else { continue };
                // A copy keeps the place where its trait writes the method.
                let name = method.name.span;
                if contains(item.span, name) {
                    continue;
                }
                let own = templates.iter().position(|item| is_trait_around(item, name));
                let known = || foreign_spans.iter().position(|span| contains(*span, name));
                let source = match own.or_else(|| Some(templates.len() + known()?)) {
                    Some(source) => source,
                    None => {
                        let Some((span, declaration)) =
                            foreign_item(sources, program, modules, |item| {
                                is_trait_around(item, name)
                            })
                        else {
                            continue;
                        };
                        foreign_spans.push(span);
                        defaults.foreign.push(declaration);
                        templates.len() + foreign_spans.len() - 1
                    }
                };
                let declared = templates
                    .get(source)
                    .map_or_else(|| foreign_spans[source - templates.len()], |item| item.span);
                defaults.copies.push(CopiedDefault {
                    template,
                    source,
                    start: name.start - declared.start,
                });
            }
        }
        // A macro's body can use more macros.
        let mut pending: Vec<String> = templates
            .iter()
            .map(|item| item.span)
            .chain(foreign_spans.iter().copied())
            .filter_map(|span| source_text(sources, span))
            .collect();
        while let Some(text) = pending.pop() {
            for name in macro_calls(&text) {
                let is_macro = |item: &ast::Item| matches!(&item.kind, ast::ItemKind::Macro(known) if known.name.name == name);
                if templates.iter().any(|item| is_macro(item)) {
                    continue;
                }
                let Some((span, declaration)) = foreign_item(sources, program, modules, is_macro)
                else {
                    continue;
                };
                if !foreign_spans.contains(&span) {
                    foreign_spans.push(span);
                    pending.push(declaration.text.clone());
                    defaults.foreign.push(declaration);
                }
            }
        }
        (defaults, foreign_spans)
    }

    /// Adds the copies to the impls in `templates`, each parsed from its text
    /// as the traits in `foreign` are. A template that the importer's cfg
    /// removed takes no copy. Gives the index of an impl whose copy the trait
    /// does not have, or of a template that does not exist.
    fn copy_into(
        &self,
        sources: &SourceMap,
        templates: &mut [ast::Program],
        foreign: &[ast::Program],
    ) -> Result<(), usize> {
        for copy in &self.copies {
            let CopiedDefault { template, source, start } = *copy;
            let Some(target) = templates.get_mut(template) else { return Err(template) };
            if target.items.is_empty() {
                continue;
            }
            let mut items = std::mem::take(&mut target.items);
            let declared =
                templates.get(source).or_else(|| foreign.get(source.checked_sub(templates.len())?));
            let copied =
                match (items.first_mut(), declared.and_then(|program| program.items.first())) {
                    (
                        Some(ast::Item { kind: ast::ItemKind::Impl(impl_item), .. }),
                        Some(ast::Item { kind: ast::ItemKind::Trait(trait_item), .. }),
                    ) => crate::semantic::trait_defaults::copy_default(
                        sources, impl_item, trait_item, start,
                    ),
                    _ => false,
                };
            templates[template].items = items;
            if !copied {
                return Err(template);
            }
        }
        Ok(())
    }
}

fn contains(outer: Span, inner: Span) -> bool {
    outer.file == inner.file && outer.start <= inner.start && inner.end <= outer.end
}

fn is_trait_around(item: &ast::Item, name: Span) -> bool {
    matches!(item.kind, ast::ItemKind::Trait(_)) && contains(item.span, name)
}

/// The declaration in another module that `is_wanted` accepts, and its place.
fn foreign_item(
    sources: &SourceMap,
    program: &ast::Program,
    modules: &[ModuleArtifact],
    is_wanted: impl Fn(&ast::Item) -> bool,
) -> Option<(Span, ForeignItem)> {
    let find =
        |items: &[ast::Item]| items.iter().find(|item| is_wanted(item)).map(|item| item.span);
    let (span, imported) = match find(&program.items) {
        Some(span) => (span, None),
        None => modules.iter().find_map(|module| {
            Some((
                find(module.template_items()).or_else(|| find(module.macro_items()))?,
                Some(module),
            ))
        })?,
    };
    let file = sources.file(span.file)?;
    let type_names =
        imported.map_or_else(|| parser::type_names(&file.text), |module| module.type_names.clone());
    let text = source_text(sources, span)?;
    Some((span, ForeignItem { source_path: file.path.clone(), text, type_names }))
}

fn source_text(sources: &SourceMap, span: Span) -> Option<String> {
    sources.slice(span)
}

/// The names after each `@` in `text`. One in a string or a comment does no harm.
fn macro_calls(text: &str) -> impl Iterator<Item = &str> {
    text.split('@').skip(1).map(|rest| {
        let end = rest.find(|c: char| !c.is_alphanumeric() && c != '_').unwrap_or(rest.len());
        &rest[..end]
    })
}

#[derive(Debug, Clone, Copy, Default, Serialize, Deserialize)]
pub struct ModuleCodeArtifacts {
    pub has_static_library: bool,
    pub has_shared_library: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ModuleExport {
    pub kind: ExportKind,
    pub name: String,
    pub signature: String,
    pub type_params: Vec<String>,
    pub link_name: Option<String>,
    pub abi: Option<ModuleAbi>,
    pub is_variadic: bool,
    pub type_key: Option<String>,
    pub fields: Vec<ModuleField>,
    pub layout: Option<ModuleTypeLayout>,
    pub enum_backing_type: Option<String>,
    pub enum_variants: Vec<ModuleEnumVariant>,
    pub trait_items: Vec<ModuleTraitItem>,
    /// A trait's supertraits.
    pub super_traits: Vec<ModuleTraitRef>,
    /// `trait X = A + B;`: met through `super_traits`, never implemented
    /// directly.
    pub is_alias: bool,
    pub const_value: Option<String>,
    pub is_mutable: bool,
    /// Owning trait for `Owner::method` exports (`None` for inherent methods).
    pub impl_trait: Option<String>,
    /// Canonical type keys of explicit generic arguments on `impl_trait`.
    #[serde(default)]
    pub impl_trait_args: Vec<String>,
    /// A `#[safe]` struct: its author vouches it may be moved to and
    /// shared with other threads.
    pub thread_safe: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum ExportKind {
    Function,
    Struct,
    Enum,
    Trait,
    Constant,
    Global,
    TypeAlias,
}

pub type ModuleAbi = ast::ExternLinkage;

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ModuleField {
    pub name: String,
    pub type_key: String,
    pub tags: FxHashMap<String, String>,
    pub is_private: bool,
}

#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
pub struct ModuleTypeLayout {
    pub size: Option<u64>,
    pub align: Option<u64>,
    /// Whether the struct was declared `#[packed]`.
    pub packed: bool,
    /// The `n` of `#[align(n)]`. `align` is unknown when a field's layout is.
    pub declared_align: Option<u64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ModuleEnumVariant {
    pub name: String,
    pub value: i128,
    pub payload_types: Vec<String>,
    pub payload_fields: Vec<ModuleField>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ModuleTraitItem {
    pub name: String,
    /// `fn(params) -> ret` for a method (canonical type keys, receiver
    /// included), `associated_type` for `type Item;`.
    pub signature: String,
    /// A method's own type parameters (`U echo<U>(&self, U value)`).
    pub type_params: Vec<String>,
}

/// One supertrait edge of an exported trait (`trait Child<X> = Parent<X,
/// Item = X>`), with its arguments as canonical type keys.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ModuleTraitRef {
    pub name: String,
    pub generics: Vec<String>,
    pub assoc_bindings: Vec<(String, String)>,
}

impl ModuleExport {
    pub fn is_type(&self) -> bool {
        matches!(self.kind, ExportKind::Struct | ExportKind::Enum | ExportKind::TypeAlias)
    }

    /// An export with nothing but its identity; callers fill in the rest.
    pub fn new(kind: ExportKind, name: impl Into<String>, signature: impl Into<String>) -> Self {
        Self {
            kind,
            name: name.into(),
            signature: signature.into(),
            type_params: Vec::new(),
            link_name: None,
            abi: None,
            is_variadic: false,
            type_key: None,
            fields: Vec::new(),
            layout: None,
            enum_backing_type: None,
            enum_variants: Vec::new(),
            trait_items: Vec::new(),
            super_traits: Vec::new(),
            is_alias: false,
            const_value: None,
            is_mutable: false,
            impl_trait: None,
            impl_trait_args: Vec::new(),
            thread_safe: false,
        }
    }

    pub fn is_function(&self) -> bool {
        self.kind == ExportKind::Function
    }

    pub fn is_struct(&self) -> bool {
        self.kind == ExportKind::Struct
    }

    pub fn is_enum(&self) -> bool {
        self.kind == ExportKind::Enum
    }

    pub fn is_trait(&self) -> bool {
        self.kind == ExportKind::Trait
    }
}

impl ModuleArtifact {
    #[expect(
        clippy::too_many_arguments,
        reason = "codegen context threading; a config struct would hide more than it clarifies"
    )]
    pub fn from_program(
        module_name: String,
        module_path: String,
        source_path: String,
        source_text: &str,
        program: &ast::Program,
        target_triple: String,
        code_artifacts: ModuleCodeArtifacts,
        module_deps: Vec<String>,
        transitive_deps: Vec<String>,
        native_libs: Vec<String>,
        sources: &SourceMap,
    ) -> Self {
        // Only the library's own items are API. Imported modules are inlined
        // into the program before this point; their items carry their own
        // source file ids, so filtering on the source file keeps the exports
        // to what the library actually declares (generated/synthetic items
        // with file id 0 are excluded too).
        let lib_file = sources.register(&source_path, source_text);
        let (exports, internal_exports) = collect_exports(sources, program, lib_file);
        let active_cfg = Self::default_cfg_for_target(&target_triple);
        Self {
            module_name,
            module_path,
            source_path,
            source_hash_fnv1a64: fnv1a64(source_text.as_bytes()),
            compiler_version: crate::cache_store::compiler_cache_version(),
            target_triple,
            code_artifacts,
            module_deps,
            transitive_deps,
            exports,
            internal_exports,
            native_libs,
            native_lib_paths: Vec::new(),
            generic_templates: Vec::new(),
            template_facts: TemplateFacts::default(),
            trait_defaults: TraitDefaults::default(),
            const_templates: Vec::new(),
            type_names: parser::type_names(source_text),
            device_bitcode: Vec::new(),
            device_trap_symbols: Vec::new(),
            unsafe_to_call: Vec::new(),
            view_flows: Vec::new(),
            artifact_path: None,
            active_cfg,
            expanded_templates: None,
        }
    }

    /// All declarations this module links against: public API plus private
    /// helpers needed by published templates.
    pub fn link_exports(&self) -> impl Iterator<Item = &ModuleExport> {
        self.exports.iter().chain(self.internal_exports.iter())
    }

    /// Records what calls of the exported functions store, each function given
    /// by name and signature.
    pub fn record_view_flows(&mut self, functions: Vec<(String, String, Vec<Flow>)>) {
        for (name, signature, flows) in functions {
            let export = self.link_exports().find(|export| {
                export.is_function() && export.name == name && export.signature == signature
            });
            if let Some(link_name) = export.and_then(|export| export.link_name.clone()) {
                self.view_flows.push((link_name, flows));
            }
        }
    }

    /// Records unsafe-to-call functions, each given by name and signature.
    pub fn record_unsafe_to_call(&mut self, functions: &[(String, String, UnsafeReason)]) {
        for (name, signature, reason) in functions {
            let export = self.link_exports().find(|export| {
                export.is_function() && export.name == *name && export.signature == *signature
            });
            if let Some(link_name) = export.and_then(|export| export.link_name.clone()) {
                self.unsafe_to_call.push((link_name, *reason));
            }
        }
    }

    pub fn to_bytes(&self) -> Result<Vec<u8>, String> {
        let mut out = MODULE_MAGIC.to_vec();
        serde_json::to_writer(&mut out, self)
            .map_err(|e| format!("cannot encode module interface: {e}"))?;
        Ok(out)
    }

    pub fn from_bytes(bytes: &[u8]) -> Result<Self, String> {
        let body = bytes
            .strip_prefix(MODULE_MAGIC)
            .ok_or_else(|| "invalid module interface header".to_string())?;
        let mut artifact: Self =
            serde_json::from_slice(body).map_err(|e| format!("invalid module interface: {e}"))?;
        artifact.check_published()?;
        artifact.active_cfg = Self::default_cfg_for_target(&artifact.target_triple);
        Ok(artifact)
    }

    /// Checks that every published text is one declaration, so that importers
    /// can rely on it.
    fn check_published(&self) -> Result<(), String> {
        // Parsed as no file: nothing reports where these are.
        let read = |text: &String, type_names: &[String]| {
            let reason = match parser::parse_published(text, 0, type_names) {
                Ok(program) if program.items.len() == 1 => return Ok(program),
                Ok(program) => msg::published_declaration_count(program.items.len()),
                Err(errors) => errors.first().map_or_else(String::new, |error| {
                    let span = error.span.unwrap_or_default();
                    msg::published_syntax_error(span.start_line, span.start_col, &error.message)
                }),
            };
            Err(msg::invalid_published_declaration(text, &reason))
        };
        let own = |texts: &[String]| {
            texts.iter().map(|text| read(text, &self.type_names)).collect::<Result<Vec<_>, _>>()
        };
        let mut templates = own(&self.generic_templates)?;
        own(&self.const_templates)?;
        let foreign = self
            .trait_defaults
            .foreign
            .iter()
            .map(|declared| read(&declared.text, &declared.type_names));
        let foreign = foreign.collect::<Result<Vec<_>, _>>()?;
        // The copies only need ids of their own.
        self.trait_defaults
            .copy_into(&SourceMap::new(), &mut templates, &foreign)
            .map_err(msg::invalid_copied_default)?;
        self.template_facts.check()
    }

    /// The target the module was built for, if it records one.
    fn target(&self) -> Option<&str> {
        recorded_target(&self.target_triple)
    }

    fn default_cfg_for_target(target_triple: &str) -> crate::cfg::CfgSet {
        let mut cfg = crate::cfg::CfgSet::default();
        let target = crate::target::TargetSpec::resolve(recorded_target(target_triple));
        crate::cfg::add_derived_cfgs(&mut cfg, None, &target);
        cfg
    }

    /// The module's macro definitions, which an importer expands without the
    /// module's source file.
    pub fn macro_items(&self) -> &[ast::Item] {
        &self.expanded().macros
    }

    /// The declarations the module publishes as source, its macros expanded.
    pub fn template_items(&self) -> &[ast::Item] {
        &self.expanded().items
    }

    /// The function that each call in `template_items` means.
    pub fn chosen_calls(&self) -> &ChosenCalls {
        &self.expanded().calls
    }

    /// The const-generic templates, one program for each of `const_templates`.
    pub fn const_template_programs(&self) -> &[ast::Program] {
        &self.expanded().consts
    }

    fn expanded(&self) -> &ExpandedTemplates {
        self.expanded_templates
            .as_ref()
            .expect("an import calls `set_active_cfg` before it reads templates")
    }

    /// Sets the flags of the current build and expands the templates by them,
    /// so that copies of the artifact hold the same expansions. Each template
    /// is configured with the flags as it is parsed. Reports a template that
    /// does not parse, has a malformed cfg or uses a macro wrongly.
    pub fn set_active_cfg(
        &mut self,
        active_cfg: crate::cfg::CfgSet,
        sources: &SourceMap,
    ) -> Result<(), Vec<Diagnostic>> {
        self.active_cfg = active_cfg;
        self.expanded_templates = Some(self.expand_templates(sources)?);
        Ok(())
    }

    /// Parses the templates into `sources`, the importing unit's.
    fn expand_templates(&self, sources: &SourceMap) -> Result<ExpandedTemplates, Vec<Diagnostic>> {
        let parse = |text: &str, file: u32, type_names: &[String]| -> Result<_, Vec<Diagnostic>> {
            let mut program = parser::parse_published(text, file, type_names)?;
            let errors = crate::cfg::configure_file(&mut program, &self.active_cfg, sources);
            if !errors.is_empty() {
                let errors = errors.into_iter().map(|e| Diagnostic::error(e.span, e.message));
                return Err(errors.collect());
            }
            Ok(program)
        };
        let mut files = Vec::new();
        let mut programs = Vec::new();
        for template in &self.generic_templates {
            let file_id = sources.register_fragment(&self.source_path, template);
            files.push(file_id);
            programs.push(parse(template, file_id, &self.type_names)?);
        }
        let mut foreign = Vec::new();
        for declared in &self.trait_defaults.foreign {
            let file_id = sources.register_fragment(&declared.source_path, &declared.text);
            files.push(file_id);
            foreign.push(parse(&declared.text, file_id, &declared.type_names)?);
        }
        let mut consts = Vec::new();
        for (index, template) in self.const_templates.iter().enumerate() {
            let file_id = sources.register(&format!("{}#const{index}", self.source_path), template);
            let program = parse(template, file_id, &self.type_names).map_err(|_| {
                vec![Diagnostic::unlocated(msg::const_generics::IMPORT.to_string())]
            })?;
            consts.push(program);
        }
        // Each was parsed without the module's other declarations, so it took
        // their names for type parameters.
        let is_type = |name: &String| {
            self.link_exports().any(|export| export.is_type() && export.name == *name)
        };
        for item in programs.iter_mut().flat_map(|program| &mut program.items) {
            if let ast::ItemKind::Impl(impl_item) = &mut item.kind {
                impl_item.implicit_type_params.retain(|name| !is_type(name));
            }
        }
        self.trait_defaults.copy_into(sources, &mut programs, &foreign).map_err(|template| {
            vec![Diagnostic::unlocated(msg::invalid_copied_default(template))]
        })?;
        let is_macro = |item: &&ast::Item| matches!(item.kind, ast::ItemKind::Macro(_));
        let macros: Vec<_> = programs
            .iter()
            .chain(&foreign)
            .flat_map(|program| &program.items)
            .filter(is_macro)
            .cloned()
            .collect();
        let mut items = Vec::new();
        for (index, mut program) in programs.into_iter().enumerate() {
            let errors = crate::semantic::macro_expand::expand_imported_macros(
                &macros,
                &mut program,
                sources,
            );
            if !errors.is_empty() {
                return Err(errors
                    .into_iter()
                    .map(|error| Diagnostic::error(error.span, error.message))
                    .collect());
            }
            items.extend(program.items.into_iter().map(|item| (index, item)));
        }
        let calls = template_facts::apply(&mut items, &files, &self.template_facts);
        Ok(ExpandedTemplates {
            macros,
            items: items.into_iter().map(|(_, item)| item).collect(),
            calls,
            consts,
        })
    }

    pub fn from_path(path: &Path, vfs: &dyn Vfs) -> Result<Self, String> {
        let bytes =
            vfs.read(path).map_err(|e| format!("failed to read {}: {e}", path.display()))?;
        let mut artifact = Self::from_bytes(&bytes)
            .map_err(|error| msg::invalid_module_interface(path.display(), &error))?;
        artifact.artifact_path = Some(path.to_path_buf());
        Ok(artifact)
    }

    /// An import built straight from a source file, for tests.
    #[cfg(test)]
    pub fn from_source(path: &Path, sources: &SourceMap) -> Result<Self, String> {
        let src = std::fs::read_to_string(path)
            .map_err(|e| format!("failed to read {}: {e}", path.display()))?;
        let file_id = sources.register(&path.display().to_string(), &src);
        let render = |errors: Vec<Diagnostic>| {
            errors.iter().map(|error| error.render(sources)).collect::<String>()
        };
        let ast = parser::parse_source(&src, file_id).map_err(render)?;
        let name = module_name_from_path(path);
        let mut artifact = Self::from_program(
            name.clone(),
            name,
            path.display().to_string(),
            &src,
            &ast,
            "unknown".to_string(),
            ModuleCodeArtifacts::default(),
            Vec::new(),
            Vec::new(),
            Vec::new(),
            sources,
        );
        artifact.generic_templates = published_templates(sources, &ast, file_id)
            .map(|item| {
                sources
                    .slice(item.span)
                    .unwrap_or_else(|| src[item.span.start..item.span.end].to_string())
            })
            .collect();
        artifact.set_active_cfg(artifact.active_cfg.clone(), sources).map_err(render)?;
        Ok(artifact)
    }

    /// The first of `candidates` that exists, or the first.
    fn existing(vfs: &dyn Vfs, candidates: Vec<PathBuf>) -> Option<PathBuf> {
        let found = candidates.iter().find(|path| vfs.exists(path)).cloned();
        found.or_else(|| candidates.into_iter().next())
    }

    /// Where a library built next to the interface can be. `extensions` are
    /// those of Unix and Windows. The target's own comes first, but `agsm`
    /// writes `.o` for every target.
    fn library_paths(&self, built: bool, mut extensions: [&str; 2]) -> Vec<PathBuf> {
        if crate::target::TargetSpec::resolve(self.target()).is_windows() {
            extensions.reverse();
        }
        let interface = self.artifact_path.iter().filter(|_| built);
        interface
            .flat_map(|path| extensions.map(|extension| path.with_extension(extension)))
            .collect()
    }

    pub fn static_library_path(&self, vfs: &dyn Vfs) -> Option<PathBuf> {
        let mut paths = self.library_paths(self.code_artifacts.has_static_library, ["o", "obj"]);
        // A build tree keeps `agm/x.agm` beside `obj/x.o`.
        if let Some(object) =
            paths.iter().find(|path| path.extension().is_some_and(|extension| extension == "o"))
            && let (Some(dir), Some(file)) = (object.parent(), object.file_name())
            && dir.ends_with("agm")
        {
            paths.push(dir.with_file_name("obj").join(file));
        }
        Self::existing(vfs, paths)
    }

    pub fn shared_library_path(&self, vfs: &dyn Vfs) -> Option<PathBuf> {
        let paths = self.library_paths(self.code_artifacts.has_shared_library, ["so", "dll"]);
        Self::existing(vfs, paths)
    }

    pub fn source_candidate_paths(&self) -> Vec<PathBuf> {
        let mut paths = Vec::new();
        if !self.source_path.is_empty() {
            paths.push(PathBuf::from(&self.source_path));
        }
        if let Some(artifact_path) = &self.artifact_path {
            let sibling = artifact_path.with_extension("ag");
            if !paths.contains(&sibling) {
                paths.push(sibling);
            }
        }
        paths
    }
}

/// The items that importers get as source.
pub fn published_templates<'a>(
    sources: &'a SourceMap,
    program: &'a ast::Program,
    lib_file: u32,
) -> impl Iterator<Item = &'a ast::Item> {
    let is_template = |item: &&ast::Item| {
        match &item.kind {
        ast::ItemKind::Function(func) => func.generics.is_some(),
        ast::ItemKind::Impl(impl_item) => {
            impl_item.trait_ref.is_some()
                || impl_item.generics.is_some()
                || is_type_or_named_generic(&impl_item.self_type)
                || impl_item.items.iter().any(has_type_params)
        }
        ast::ItemKind::Struct(s) => s.generics.is_some(),
        ast::ItemKind::Enum(e) => e.generics.is_some(),
        // Impls in the importer take the default methods.
        ast::ItemKind::Trait(t) => {
            t.generics.is_some()
                || t.items.iter().any(
                    |member| matches!(member, ast::TraitItemKind::Function(function) if function.default_body.is_some()),
                )
        }
        // Macros expand in the importer, so they travel as source.
        ast::ItemKind::Macro(_) => true,
        _ => false,
    }
    };
    let own = program.items.iter().filter(move |item| {
        sources.belongs_to(item.span.file, lib_file) && item.span.start < item.span.end
    });
    own.filter(is_template)
}

/// Whether an importer has to make the instances of `member` itself.
fn has_type_params(member: &ast::ImplItemKind) -> bool {
    matches!(member, ast::ImplItemKind::Function(func) if !type_params(func.generics.as_ref()).is_empty())
}

fn recorded_target(triple: &str) -> Option<&str> {
    Some(triple).filter(|target| !target.is_empty() && *target != "unknown")
}

pub fn module_name_from_path(path: &Path) -> String {
    path.file_stem().and_then(|s| s.to_str()).unwrap_or("module").to_string()
}

/// A name in a declaration rebuilt from an interface, which has no source.
pub(crate) fn synthetic_identifier(name: String) -> ast::Identifier {
    ast::Identifier { name, span: Span::default() }
}

/// The unbounded generic parameters an export's type parameter names declare.
pub(crate) fn synthetic_generics(type_params: &[String]) -> Option<ast::Generics> {
    if type_params.is_empty() {
        return None;
    }
    let params = type_params
        .iter()
        .map(|name| {
            ast::GenericParam::Type(ast::TypeParam {
                name: synthetic_identifier(name.clone()),
                bounds: Vec::new(),
                default: None,
                span: Span::default(),
            })
        })
        .collect();
    Some(ast::Generics { params, where_clause: None, span: Span::default() })
}

pub fn ast_type_from_canonical_key(text: &str) -> Result<ast::Type, String> {
    Ok(Type::from_canonical_key(text)?.to_ast())
}

pub fn hash_source_text(text: &str) -> u64 {
    fnv1a64(text.as_bytes())
}

fn type_key(ty: &ast::Type) -> String {
    Type::from_ast(ty).canonical_key()
}

fn param_keys(parameters: &[ast::Parameter]) -> Vec<String> {
    parameters.iter().map(|p| type_key(&p.param_type)).collect()
}

fn return_key(return_type: Option<&ast::Type>) -> String {
    return_type.map_or_else(|| Type::Unit.canonical_key(), type_key)
}

/// The canonical signature of a function export.
pub(crate) fn function_signature(
    parameters: &[ast::Parameter],
    return_type: Option<&ast::Type>,
) -> String {
    format!("fn({}) -> {}", param_keys(parameters).join(","), return_key(return_type))
}

/// Names of the declared type parameters, in declaration order: a bound's
/// arguments pair with a trait's by position.
fn type_params(generics: Option<&ast::Generics>) -> Vec<String> {
    generics
        .into_iter()
        .flat_map(|generics| &generics.params)
        .filter_map(|param| match param {
            ast::GenericParam::Type(param) => Some(param.name.name.clone()),
            _ => None,
        })
        .collect()
}

fn named_type_key(name: &str) -> String {
    type_key(&ast::Type {
        kind: Box::new(ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier { name: name.to_string(), span: Span::default() }],
            generics: None,
        })),
        span: Span::default(),
    })
}

fn module_field(field: &ast::Field) -> ModuleField {
    ModuleField {
        name: field.name.name.clone(),
        type_key: type_key(&field.field_type),
        tags: field.tags.clone(),
        is_private: matches!(field.visibility, ast::Visibility::Private),
    }
}

fn extern_export(
    name: &str,
    signature: &ast::FunctionSignature,
    linkage: ast::ExternLinkage,
) -> ModuleExport {
    let key = function_signature(&signature.parameters, signature.return_type.as_ref());
    ModuleExport {
        abi: Some(linkage),
        is_variadic: signature.is_variadic,
        ..ModuleExport::new(ExportKind::Function, name, key)
    }
}

/// Function names with more than one exported signature. Their symbols carry
/// a hash (the codegen symbol rule); single-signature names keep the plain one.
fn overloaded_names<'a>(items: &[&'a ast::Item]) -> Vec<&'a str> {
    let mut signatures: HashMap<&str, (String, bool)> = HashMap::default();
    let mut overloaded = Vec::new();
    for item in items {
        if function_link_name(&item.attributes).is_none()
            && let ast::ItemKind::Function(func) = &item.kind
            && func.generics.is_none()
        {
            let signature =
                (function_signature(&func.parameters, func.return_type.as_ref()), func.is_variadic);
            let first = signatures.entry(&func.name.name).or_insert_with(|| signature.clone());
            if *first != signature {
                overloaded.push(func.name.name.as_str());
            }
        }
    }
    overloaded
}

fn collect_exports(
    sources: &SourceMap,
    program: &ast::Program,
    lib_file: u32,
) -> (Vec<ModuleExport>, Vec<ModuleExport>) {
    let items: Vec<&ast::Item> =
        program.items.iter().filter(|item| sources.belongs_to(item.span.file, lib_file)).collect();
    // Compute overload hashing across every declaration codegen sees,
    // including private overloads, so exported link names match the object file.
    let overloaded = overloaded_names(&items);
    let mut program_consts = crate::const_fold::ProgramConsts::new(program);
    let mut exports = Vec::new();
    let mut internal_exports = Vec::new();
    for item in items {
        let is_public = item.visibility == ast::Visibility::Public
            || matches!(&item.kind, ast::ItemKind::Impl(imp) if crate::semantic::monomorph::is_impl_instance(imp));
        let target = if is_public { &mut exports } else { &mut internal_exports };
        let pinned = function_link_name(&item.attributes).map(str::to_string);
        match &item.kind {
            ast::ItemKind::Function(func) => {
                let name = &func.name.name;
                let link_name = pinned.unwrap_or_else(|| {
                    if !overloaded.contains(&name.as_str()) {
                        return name.clone();
                    }
                    let ret = return_key(func.return_type.as_ref());
                    let params = param_keys(&func.parameters);
                    crate::mangling::overloaded_free_function_symbol(
                        name,
                        &params,
                        Some(&ret),
                        func.is_variadic,
                    )
                });
                let signature = function_signature(&func.parameters, func.return_type.as_ref());
                target.push(ModuleExport {
                    type_params: type_params(func.generics.as_ref()),
                    link_name: Some(link_name),
                    abi: Some(ModuleAbi::Silver),
                    is_variadic: func.is_variadic,
                    ..ModuleExport::new(ExportKind::Function, name, signature)
                });
            }
            ast::ItemKind::ExternFunction(func) => target.push(ModuleExport {
                link_name: Some(pinned.unwrap_or_else(|| func.name.name.clone())),
                ..extern_export(&func.name.name, &func.signature, func.linkage)
            }),
            ast::ItemKind::Struct(s) => {
                let fields: Vec<ModuleField> = s.fields.iter().map(module_field).collect();
                let field_types: Vec<Type> =
                    s.fields.iter().map(|f| Type::from_ast(&f.field_type)).collect();
                let attrs = parse_struct_attributes(&item.attributes).unwrap_or_default();
                let layout = struct_layout(&TypeContext::default(), &field_types, &attrs);
                let shape: Vec<String> =
                    fields.iter().map(|f| format!("{}:{}", f.name, f.type_key)).collect();
                let signature = format!("struct{{{}}}", shape.join(","));
                target.push(ModuleExport {
                    type_params: type_params(s.generics.as_ref()),
                    type_key: Some(named_type_key(&s.name.name)),
                    fields,
                    layout: Some(ModuleTypeLayout {
                        size: layout.size.map(|size| size as u64),
                        align: layout.align.map(|align| align as u64),
                        packed: attrs.packed,
                        declared_align: attrs.align.map(|align| align as u64),
                    }),
                    thread_safe: attrs.safe,
                    ..ModuleExport::new(ExportKind::Struct, &s.name.name, signature)
                });
            }
            ast::ItemKind::Enum(e) => target.push(enum_export(e)),
            ast::ItemKind::Trait(t) => target.push(trait_export(t)),
            ast::ItemKind::GlobalVariable(global) => {
                let ty = type_key(&global.var_type);
                let kind =
                    if global.is_mutable { ExportKind::Global } else { ExportKind::Constant };
                // Importers fold constants defined from this one.
                let const_value = if global.is_mutable || global.is_volatile {
                    None
                } else {
                    program_consts.value(&global.name.name).map(|value| value.to_string())
                };
                target.push(ModuleExport {
                    link_name: Some(global.name.name.clone()),
                    abi: Some(ModuleAbi::Silver),
                    type_key: Some(ty.clone()),
                    const_value,
                    is_mutable: global.is_mutable,
                    ..ModuleExport::new(kind, &global.name.name, ty)
                });
            }
            ast::ItemKind::ExternBlock(block) => {
                for func in &block.functions {
                    let pinned = function_link_name(&func.attributes).map(str::to_string);
                    target.push(ModuleExport {
                        link_name: Some(pinned.unwrap_or_else(|| func.name.name.clone())),
                        ..extern_export(&func.name.name, &func.signature, block.linkage)
                    });
                }
                for var in &block.variables {
                    let ty = type_key(&var.var_type);
                    target.push(ModuleExport {
                        link_name: Some(var.name.name.clone()),
                        abi: Some(block.linkage),
                        type_key: Some(ty.clone()),
                        is_mutable: true,
                        ..ModuleExport::new(ExportKind::Global, &var.name.name, ty)
                    });
                }
            }
            ast::ItemKind::TypeAlias(alias) => {
                let ty = type_key(&alias.type_def);
                target.push(ModuleExport {
                    type_key: Some(ty.clone()),
                    ..ModuleExport::new(
                        ExportKind::TypeAlias,
                        &alias.name.name,
                        format!("type {ty}"),
                    )
                });
            }
            ast::ItemKind::Impl(impl_item) => {
                method_exports(impl_item, is_public, &mut exports, &mut internal_exports)
            }
            _ => {}
        }
    }
    (exports, internal_exports)
}

fn enum_export(e: &ast::EnumItem) -> ModuleExport {
    let mut next_value = 0i128;
    let variants: Vec<ModuleEnumVariant> = e
        .variants
        .iter()
        .map(|variant| {
            let value = variant.discriminant.unwrap_or(next_value);
            next_value = value.saturating_add(1);
            let (payload_types, payload_fields) = match &variant.data {
                ast::EnumVariantData::Unit => Default::default(),
                ast::EnumVariantData::Tuple(types) => {
                    (types.iter().map(type_key).collect(), Vec::new())
                }
                ast::EnumVariantData::Struct(fields) => (
                    fields.iter().map(|f| type_key(&f.field_type)).collect(),
                    fields.iter().map(module_field).collect(),
                ),
            };
            ModuleEnumVariant {
                name: variant.name.name.clone(),
                value,
                payload_types,
                payload_fields,
            }
        })
        .collect();
    let min = variants.iter().map(|variant| variant.value).min().unwrap_or(0);
    let max = variants.iter().map(|variant| variant.value).max().unwrap_or(0);
    let backing = Type::Primitive(choose_enum_backing_type(min, max));
    let layout = TypeContext::default().layout_of(&backing);
    let signature = format!("enum[{} variants]", variants.len());
    ModuleExport {
        type_params: type_params(e.generics.as_ref()),
        type_key: Some(named_type_key(&e.name.name)),
        layout: Some(ModuleTypeLayout {
            size: layout.size.map(|size| size as u64),
            align: layout.align.map(|align| align as u64),
            packed: false,
            declared_align: None,
        }),
        enum_backing_type: Some(backing.canonical_key()),
        enum_variants: variants,
        ..ModuleExport::new(ExportKind::Enum, &e.name.name, signature)
    }
}

fn trait_export(t: &ast::TraitItem) -> ModuleExport {
    let items: Vec<ModuleTraitItem> = t
        .items
        .iter()
        .map(|item| {
            let (name, signature, type_params) = match item {
                ast::TraitItemKind::Function(func) => (
                    &func.name,
                    function_signature(&func.parameters, func.return_type.as_ref()),
                    type_params(func.generics.as_ref()),
                ),
                ast::TraitItemKind::AssociatedType(assoc) => {
                    (&assoc.name, "associated_type".to_string(), Vec::new())
                }
                ast::TraitItemKind::AssociatedFunctionValue(value) => {
                    let params: Vec<String> =
                        value.fn_type.parameters.iter().map(type_key).collect();
                    let signature =
                        format!("{}({})", type_key(&value.fn_type.return_type), params.join(","));
                    (&value.name, signature, Vec::new())
                }
            };
            ModuleTraitItem { name: name.name.clone(), signature, type_params }
        })
        .collect();
    let super_traits = t
        .super_traits
        .iter()
        .filter_map(|bound| {
            let trait_ref = &bound.trait_ref;
            Some(ModuleTraitRef {
                name: trait_ref.path.last()?.name.clone(),
                generics: trait_ref.generics.iter().flatten().map(type_key).collect(),
                assoc_bindings: trait_ref
                    .assoc_bindings
                    .iter()
                    .map(|(name, ty)| (name.name.clone(), type_key(ty)))
                    .collect(),
            })
        })
        .collect();
    let signature = format!("trait[{} items]", items.len());
    ModuleExport {
        type_params: type_params(t.generics.as_ref()),
        type_key: Some(t.name.name.clone()),
        trait_items: items,
        super_traits,
        is_alias: t.is_alias,
        ..ModuleExport::new(ExportKind::Trait, &t.name.name, signature)
    }
}

/// `Owner::method` exports of a non-generic impl block.
fn method_exports(
    impl_item: &ast::ImplItem,
    impl_is_public: bool,
    exports: &mut Vec<ModuleExport>,
    internal_exports: &mut Vec<ModuleExport>,
) {
    if impl_item.generics.is_some() || is_type_or_named_generic(&impl_item.self_type) {
        return;
    }
    let self_ty = Type::from_ast(&impl_item.self_type);
    let self_type_name = self_ty.canonical_key();
    // Codegen names an array owner by its hashed token and a pointer or
    // reference owner (`impl S*`) by its target, so the method symbol does too.
    let symbol_owner = array_symbol_owner(&impl_item.self_type)
        .unwrap_or_else(|| self_ty.strip_refs().canonical_key());
    // Trait provenance for bound checks downstream: the owning trait's final
    // segment (mirrors typeck's collect_trait_impls).
    let impl_trait =
        impl_item.trait_ref.as_ref().and_then(|t| t.path.last()).map(|id| id.name.clone());
    let impl_trait_args: Vec<String> = impl_item
        .trait_ref
        .as_ref()
        .and_then(|t| t.generics.as_ref())
        .into_iter()
        .flatten()
        .map(type_key)
        .collect();
    let mut owner_params = Vec::new();
    collect_implicit_type_params(&impl_item.self_type, &mut owner_params);
    for member in impl_item.items.iter().filter(|member| !has_type_params(member)) {
        let (name, parameters, return_type, is_public) = match member {
            ast::ImplItemKind::Function(func) => (
                func.name.name.clone(),
                &func.parameters,
                func.return_type.as_ref(),
                impl_is_public && !matches!(func.visibility, ast::Visibility::Private),
            ),
            ast::ImplItemKind::Cast(cast) => {
                let name = crate::mangling::cast_method(&Type::from_ast(&cast.target_type));
                (name, &cast.parameters, Some(&cast.target_type), impl_is_public)
            }
            _ => continue,
        };
        let func = match member {
            ast::ImplItemKind::Function(func) => Some(func),
            _ => None,
        };
        let is_variadic = func.is_some_and(|func| func.is_variadic);
        let params = param_keys(parameters);
        let ret = return_key(return_type);
        let ret = (ret != "()").then_some(ret.as_str());
        let declaration = func.and_then(|func| {
            instance_declaration(&func.attributes).map(str::to_string).or_else(|| {
                impl_item
                    .trait_ref
                    .as_ref()
                    .map(|_| crate::semantic::methods::method_declaration(impl_item, func))
            })
        });
        let link_name = func.and_then(|func| function_link_name(&func.attributes)).map_or_else(
            || {
                crate::mangling::method_symbol(
                    &symbol_owner,
                    &name,
                    &params,
                    ret,
                    is_variadic,
                    declaration.as_deref(),
                )
            },
            str::to_string,
        );
        let target = if is_public { &mut *exports } else { &mut *internal_exports };
        target.push(ModuleExport {
            type_params: owner_params.clone(),
            link_name: Some(link_name),
            abi: Some(ModuleAbi::Silver),
            is_variadic,
            impl_trait: impl_trait.clone(),
            impl_trait_args: impl_trait_args.clone(),
            ..ModuleExport::new(
                ExportKind::Function,
                format!("{self_type_name}::{name}"),
                function_signature(parameters, return_type),
            )
        });
    }
}

/// Codegen names an array owner, also behind a reference or pointer, by the
/// hashed token of the array itself (see `owner_name_from_type`).
fn array_symbol_owner(ty: &ast::Type) -> Option<String> {
    match ty.kind.as_ref() {
        ast::TypeKind::Array(_) => {
            Some(crate::mangling::array_owner(&Type::from_ast(ty).canonical_key()))
        }
        ast::TypeKind::Reference(reference) => array_symbol_owner(&reference.inner),
        ast::TypeKind::Pointer(pointer) => array_symbol_owner(&pointer.inner),
        _ => None,
    }
}

fn is_type_or_named_generic(ty: &ast::Type) -> bool {
    match ty.kind.as_ref() {
        ast::TypeKind::Named(named) => named.generics.is_some(),
        ast::TypeKind::Pointer(ptr) => is_type_or_named_generic(&ptr.inner),
        ast::TypeKind::Optional(inner) => is_type_or_named_generic(inner),
        ast::TypeKind::Array(arr) => is_type_or_named_generic(&arr.element_type),
        _ => false,
    }
}

fn collect_implicit_type_params(ty: &ast::Type, params: &mut Vec<String>) {
    match ty.kind.as_ref() {
        ast::TypeKind::Named(named) => {
            if let Some(generics) = &named.generics {
                for g in generics {
                    if let ast::TypeKind::Named(g_named) = g.kind.as_ref()
                        && g_named.generics.is_none()
                        && g_named.path.len() == 1
                    {
                        let name = g_named.path[0].name.clone();
                        if !params.contains(&name) {
                            params.push(name);
                        }
                    }
                }
            }
        }
        ast::TypeKind::Pointer(ptr) => collect_implicit_type_params(&ptr.inner, params),
        ast::TypeKind::Optional(inner) => collect_implicit_type_params(inner, params),
        ast::TypeKind::Array(arr) => collect_implicit_type_params(&arr.element_type, params),
        _ => {}
    }
}

#[cfg(test)]
mod reference_abi_tests {
    use super::*;

    #[test]
    fn a_module_library_is_found_under_every_name_a_tool_writes() {
        let root = std::env::temp_dir().join(format!("agc-library-path-{}", std::process::id()));
        std::fs::create_dir_all(root.join("agm")).unwrap();
        std::fs::create_dir_all(root.join("obj")).unwrap();
        let source = root.join("cstub.ag");
        std::fs::write(&source, "").unwrap();
        let mut module = ModuleArtifact::from_source(&source, &SourceMap::new()).unwrap();
        module.code_artifacts =
            ModuleCodeArtifacts { has_static_library: true, has_shared_library: true };
        module.artifact_path = Some(root.join("agm/cstub.agm"));
        for (target, own, other, shared) in [
            ("x86_64-pc-windows-msvc", "agm/cstub.obj", "agm/cstub.o", "agm/cstub.dll"),
            ("x86_64-unknown-linux-gnu", "agm/cstub.o", "agm/cstub.obj", "agm/cstub.so"),
        ] {
            module.target_triple = target.into();
            assert_eq!(module.static_library_path(&crate::vfs::DiskFs), Some(root.join(own)));
            assert_eq!(module.shared_library_path(&crate::vfs::DiskFs), Some(root.join(shared)));
            // Each file written here takes precedence over the ones before.
            for path in ["obj/cstub.o", other, own] {
                std::fs::write(root.join(path), "").unwrap();
                assert_eq!(
                    module.static_library_path(&crate::vfs::DiskFs),
                    Some(root.join(path)),
                    "{target}"
                );
            }
            for path in ["obj/cstub.o", other, own] {
                std::fs::remove_file(root.join(path)).unwrap();
            }
        }
        module.code_artifacts = ModuleCodeArtifacts::default();
        assert_eq!(module.static_library_path(&crate::vfs::DiskFs), None);
        assert_eq!(module.shared_library_path(&crate::vfs::DiskFs), None);
        std::fs::remove_dir_all(root).unwrap();
    }

    #[test]
    fn current_artifacts_roundtrip_and_old_abi_headers_are_rejected() {
        let mut artifact = ModuleArtifact::from_program(
            "transport".into(),
            "transport".into(),
            "transport.ag".into(),
            "",
            &ast::Program {
                attributes: Vec::new(),
                items: Vec::new(),
                comments: Vec::new(),
                span: Span::default(),
            },
            "unknown".into(),
            ModuleCodeArtifacts::default(),
            vec!["dependency".into()],
            Vec::new(),
            vec!["native".into()],
            &SourceMap::new(),
        );
        artifact.unsafe_to_call = vec![("peek".into(), UnsafeReason::ForgedReturn)];
        let bytes = artifact.to_bytes().expect("encode current artifact");
        let decoded = ModuleArtifact::from_bytes(&bytes).expect("decode current artifact");
        assert_eq!(decoded.module_name, artifact.module_name);
        assert_eq!(decoded.module_deps, artifact.module_deps);
        assert_eq!(decoded.native_libs, artifact.native_libs);
        assert_eq!(decoded.unsafe_to_call, artifact.unsafe_to_call);
        for version in [2, 6, 7, 8, 9, 10, 11, 12, 16, 17, 18, 19, 20, 22, 23, 25] {
            let mut old = bytes.clone();
            old[5] = version;
            assert!(ModuleArtifact::from_bytes(&old).is_err(), "accepted ABI v{version}");
        }
        let mut trailing = bytes;
        trailing.extend_from_slice(&[0; 4]);
        assert!(ModuleArtifact::from_bytes(&trailing).is_err());
    }

    /// The interface of a module named `name` with this source.
    fn artifact_of(name: &str, source: &str) -> ModuleArtifact {
        let dir = std::env::temp_dir().join(format!("agc-{name}-{}", std::process::id()));
        std::fs::create_dir_all(&dir).expect("create temp dir");
        let path = dir.join(format!("{name}.ag"));
        std::fs::write(&path, source).expect("write module");
        let artifact =
            ModuleArtifact::from_source(&path, &SourceMap::new()).expect("build artifact");
        std::fs::remove_dir_all(&dir).ok();
        artifact
    }

    #[test]
    fn method_signatures_keep_reference_mutability() {
        let artifact = artifact_of(
            "counter",
            "struct Counter { i64 n; }\n\
             impl Counter {\n\
                 void bump(&mut self) { self.n = self.n + 1; }\n\
                 i64 read(&self) { return self.n; }\n\
             }\n",
        );
        let signature = |name: &str| {
            artifact
                .exports
                .iter()
                .find(|export| export.name == name)
                .map(|export| export.signature.clone())
                .unwrap_or_else(|| panic!("missing export {name}"))
        };
        assert!(signature("Counter::bump").starts_with("fn(&mut Counter)"));
        assert!(signature("Counter::read").starts_with("fn(&Counter)"));
    }

    #[test]
    fn exported_constants_record_folded_values() {
        let artifact = artifact_of(
            "sizes",
            "const i32 DERIVED = BASE + 1;\nconst i32 BASE = 3;\nconst u8 WRAPPED = (u8)(BASE * 100);\ni32 counter = BASE;\n",
        );
        let value = |name: &str| {
            artifact
                .exports
                .iter()
                .find(|export| export.name == name)
                .and_then(|export| export.const_value.clone())
        };
        assert_eq!(value("DERIVED").as_deref(), Some("4"));
        assert_eq!(value("WRAPPED").as_deref(), Some("44"));
        assert_eq!(value("counter"), None);
    }
}
