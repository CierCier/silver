use std::cell::OnceCell;
use std::path::{Path, PathBuf};

use rustc_hash::{FxHashMap, FxHashMap as HashMap};
use serde::{Deserialize, Serialize};

use crate::attributes::function_link_name;
use crate::diagnostics;
use crate::lexer::{self, Span};
use crate::mangling::fnv1a64;
use crate::parser;
use crate::parser::ast;
use crate::parser::visit::{Visit, walk_expression};
use crate::semantic::typeck::{CallSiteKey, TypeChecker};
use crate::semantic::unsafety::UnsafeReason;
use crate::types::{Type, TypeContext, choose_enum_backing_type, parse_struct_attributes, struct_layout};

/// Interface file header. Change the last byte with any change to the types
/// below or to what their strings mean; other versions are rejected.
const MODULE_MAGIC: &[u8; 6] = b"AGM\x00\x00\x15";

fn render_first(errors: Vec<diagnostics::Diagnostic>) -> String {
    errors.first().map(diagnostics::Diagnostic::render).unwrap_or_default()
}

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
    pub native_libs: Vec<String>,
    pub native_lib_paths: Vec<String>,
    pub generic_templates: Vec<String>,
    /// What the checker chose for the calls in `generic_templates`.
    pub template_calls: Vec<TemplateCall>,
    pub const_templates: Vec<String>,
    /// Link names of the functions that are unsafe to call: that depends on
    /// their bodies, which importers do not see.
    pub unsafe_to_call: Vec<(String, UnsafeReason)>,
    #[serde(skip)]
    pub artifact_path: Option<PathBuf>,
    /// Active cfg flags of the current build when this artifact was imported.
    #[serde(skip)]
    pub active_cfg: crate::cfg::CfgSet,
    /// The parsed `generic_templates`. Every phase gets the same expansions of
    /// their macros, whose ids the checker's choices are looked up by.
    #[serde(skip)]
    pub expanded_templates: OnceCell<Vec<ast::Item>>,
}

/// A function call in a published template. The importer does not check the
/// template's body, so it takes the overload and the type arguments from here.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
pub struct TemplateCall {
    /// The index of the template.
    pub template: usize,
    /// Where the call is written: a template, which is another one if a macro
    /// made the call, and the start and end in its text.
    pub place: (usize, usize, usize),
    /// How many calls from the same place come before this one in the
    /// template: each use of a macro makes one.
    pub copy: usize,
    /// The declared signature of the function.
    pub parameters: Vec<String>,
    pub return_type: String,
    /// In declaration order. Empty when one has no name outside the module.
    pub type_arguments: Vec<String>,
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
}

#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
pub struct ModuleTypeLayout {
    pub size: Option<u64>,
    pub align: Option<u64>,
    /// Whether the struct was declared `#[packed]`.
    pub packed: bool,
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
    ) -> Self {
        // Only the library's own items are API. Imported modules are inlined
        // into the program before this point; their items carry their own
        // source file ids, so filtering on the source file keeps the exports
        // to what the library actually declares (generated/synthetic items
        // with file id 0 are excluded too).
        let lib_file = lexer::register_source(&source_path, source_text);
        let exports = collect_exports(program, lib_file);
        let generic_templates = published_templates(program, lib_file)
            .filter_map(|item| source_text.get(item.span.start..item.span.end))
            .map(str::to_string)
            .collect();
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
            native_libs,
            native_lib_paths: Vec::new(),
            generic_templates,
            template_calls: Vec::new(),
            const_templates: Vec::new(),
            unsafe_to_call: Vec::new(),
            artifact_path: None,
            active_cfg,
            expanded_templates: OnceCell::new(),
        }
    }

    /// Records the choices of `checker` for the calls in the published
    /// templates of `program`, whose own file is `lib_file`.
    pub fn record_template_calls(&mut self, program: &ast::Program, lib_file: u32, checker: &TypeChecker) {
        let templates: Vec<&ast::Item> = published_templates(program, lib_file).collect();
        let keys = |types: &[Type]| types.iter().map(Type::canonical_key).collect::<Vec<_>>();
        let has_name = |key: &String| Type::from_canonical_key(key).is_ok_and(|ty| ty.canonical_key() == *key);
        for (template, item) in templates.iter().enumerate() {
            for (span, copy) in calls_in(item) {
                let site = (span.file, span.start, span.end, span.expansion);
                let choice = checker.resolved_callables().get(&site).filter(|call| !call.identity.is_method);
                let written = templates.iter().position(|item| {
                    item.span.file == span.file && item.span.start <= span.start && span.end <= item.span.end
                });
                let (Some(call), Some(written)) = (choice, written) else {
                    continue;
                };
                let start = templates[written].span.start;
                let type_arguments = Some(keys(&call.type_arguments)).filter(|keys| keys.iter().all(has_name));
                self.template_calls.push(TemplateCall {
                    template,
                    place: (written, span.start - start, span.end - start),
                    copy,
                    parameters: keys(&call.parameters),
                    return_type: call.return_type.canonical_key(),
                    type_arguments: type_arguments.unwrap_or_default(),
                });
            }
        }
    }

    /// Records unsafe-to-call functions, each given by name and signature.
    pub fn record_unsafe_to_call(&mut self, functions: &[(String, String, UnsafeReason)]) {
        for (name, signature, reason) in functions {
            let export = self
                .exports
                .iter()
                .find(|export| export.is_function() && export.name == *name && export.signature == *signature);
            if let Some(link_name) = export.and_then(|export| export.link_name.clone()) {
                self.unsafe_to_call.push((link_name, *reason));
            }
        }
    }

    pub fn to_bytes(&self) -> Result<Vec<u8>, String> {
        let mut out = MODULE_MAGIC.to_vec();
        serde_json::to_writer(&mut out, self).map_err(|e| format!("cannot encode module interface: {e}"))?;
        Ok(out)
    }

    pub fn from_bytes(bytes: &[u8]) -> Result<Self, String> {
        let body = bytes
            .strip_prefix(MODULE_MAGIC)
            .ok_or_else(|| "invalid module interface header".to_string())?;
        let mut artifact: Self =
            serde_json::from_slice(body).map_err(|e| format!("invalid module interface: {e}"))?;
        artifact.active_cfg = Self::default_cfg_for_target(&artifact.target_triple);
        Ok(artifact)
    }

    /// The target the module was built for, if it records one.
    fn target(&self) -> Option<&str> {
        recorded_target(&self.target_triple)
    }

    fn default_cfg_for_target(target_triple: &str) -> crate::cfg::CfgSet {
        let mut cfg = crate::cfg::CfgSet::default();
        crate::cfg::add_derived_cfgs(&mut cfg, None, recorded_target(target_triple));
        cfg
    }

    /// The module's macro definitions, parsed from its published source so
    /// an importer can expand them without the module's source file.
    pub fn macro_items(&self) -> Result<Vec<ast::Item>, String> {
        let mut items = Vec::new();
        for template in self.generic_templates.iter().filter(|t| t.contains("macro")) {
            let file_id = lexer::register_source_fragment(&self.source_path, template);
            let program = parser::parse_source(template, file_id).map_err(render_first)?;
            items.extend(
                program
                    .items
                    .into_iter()
                    .filter(|item| matches!(item.kind, ast::ItemKind::Macro(_))),
            );
        }
        Ok(items)
    }

    /// The declarations the module publishes as source, its macros expanded.
    /// One that does not parse is skipped.
    pub fn template_items(&self) -> &[ast::Item] {
        self.expanded_templates.get_or_init(|| self.expand_templates())
    }

    /// Sets the flags of the current build and expands the templates by them,
    /// so that copies of the artifact hold the same expansions.
    pub fn set_active_cfg(&mut self, active_cfg: crate::cfg::CfgSet) {
        self.active_cfg = active_cfg;
        self.expanded_templates = OnceCell::from(self.expand_templates());
    }

    fn expand_templates(&self) -> Vec<ast::Item> {
        let macros = self.macro_items().unwrap_or_default();
        let mut items = Vec::new();
        for template in &self.generic_templates {
            let file_id = lexer::register_source_fragment(&self.source_path, template);
            if let Ok(mut program) = parser::parse_source(template, file_id) {
                crate::semantic::macro_expand::expand_imported_macros(&macros, &mut program, &self.active_cfg);
                items.extend(program.items);
            }
        }
        // Each was parsed without the module's other declarations, so it took
        // their names for type parameters.
        let is_type = |name: &String| {
            self.exports.iter().any(|export| {
                matches!(export.kind, ExportKind::Struct | ExportKind::Enum | ExportKind::TypeAlias)
                    && export.name == *name
            })
        };
        for item in &mut items {
            if let ast::ItemKind::Impl(impl_item) = &mut item.kind {
                impl_item.implicit_type_params.retain(|name| !is_type(name));
            }
        }
        items
    }

    /// The calls in `template_items` that have an entry in `template_calls`.
    pub fn chosen_calls(&self) -> Vec<(CallSiteKey, &TemplateCall)> {
        let file = |template: &String| lexer::register_source_fragment(&self.source_path, template);
        let files: Vec<u32> = self.generic_templates.iter().map(file).collect();
        let index = |file: u32| files.iter().position(|known| *known == file);
        let entries: HashMap<_, _> =
            self.template_calls.iter().map(|call| ((call.template, call.place, call.copy), call)).collect();
        let mut chosen = Vec::new();
        for item in self.template_items() {
            let Some(template) = index(item.span.file) else {
                continue;
            };
            for (span, copy) in calls_in(item) {
                let written = index(span.file);
                let entry = written.and_then(|file| entries.get(&(template, (file, span.start, span.end), copy)));
                chosen.extend(entry.map(|call| ((span.file, span.start, span.end, span.expansion), *call)));
            }
        }
        chosen
    }

    pub fn from_path(path: &Path) -> Result<Self, String> {
        let bytes = crate::build_record::read(path).map_err(|e| format!("failed to read {}: {e}", path.display()))?;
        let mut artifact = Self::from_bytes(&bytes)?;
        artifact.artifact_path = Some(path.to_path_buf());
        Ok(artifact)
    }

    /// An interface built straight from a source file, for tests.
    #[cfg(test)]
    pub fn from_source(path: &Path) -> Result<Self, String> {
        let src = std::fs::read_to_string(path).map_err(|e| format!("failed to read {}: {e}", path.display()))?;
        let file_id = lexer::register_source(&path.display().to_string(), &src);
        let ast = parser::parse_source(&src, file_id).map_err(render_first)?;
        let name = module_name_from_path(path);
        Ok(Self::from_program(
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
        ))
    }

    /// The first of `candidates` that exists, or the first.
    fn existing(candidates: Vec<PathBuf>) -> Option<PathBuf> {
        let found = candidates.iter().find(|path| crate::build_record::exists(path)).cloned();
        found.or_else(|| candidates.into_iter().next())
    }

    /// Where a library built next to the interface can be. `extensions` are
    /// those of Unix and Windows. The target's own comes first, but `agsm`
    /// writes `.o` for every target.
    fn library_paths(&self, built: bool, mut extensions: [&str; 2]) -> Vec<PathBuf> {
        if crate::codegen::abi::target_is_windows(self.target()) {
            extensions.reverse();
        }
        let interface = self.artifact_path.iter().filter(|_| built);
        interface.flat_map(|path| extensions.map(|extension| path.with_extension(extension))).collect()
    }

    pub fn static_library_path(&self) -> Option<PathBuf> {
        let mut paths = self.library_paths(self.code_artifacts.has_static_library, ["o", "obj"]);
        // A build tree keeps `agm/x.agm` beside `obj/x.o`.
        if let Some(object) = paths.iter().find(|path| path.extension().is_some_and(|extension| extension == "o"))
            && let (Some(dir), Some(file)) = (object.parent(), object.file_name())
            && dir.ends_with("agm")
        {
            paths.push(dir.with_file_name("obj").join(file));
        }
        Self::existing(paths)
    }

    pub fn shared_library_path(&self) -> Option<PathBuf> {
        Self::existing(self.library_paths(self.code_artifacts.has_shared_library, ["so", "dll"]))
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
fn published_templates(program: &ast::Program, lib_file: u32) -> impl Iterator<Item = &ast::Item> {
    let is_template = |item: &&ast::Item| match &item.kind {
        ast::ItemKind::Function(func) => func.generics.is_some(),
        ast::ItemKind::Impl(impl_item) => {
            impl_item.trait_ref.is_some()
                || impl_item.generics.is_some()
                || is_type_or_named_generic(&impl_item.self_type)
        }
        ast::ItemKind::Struct(s) => s.generics.is_some(),
        ast::ItemKind::Enum(e) => e.generics.is_some(),
        ast::ItemKind::Trait(t) => t.generics.is_some(),
        // Macros expand in the importer, so they travel as source.
        ast::ItemKind::Macro(_) => true,
        _ => false,
    };
    let own = program.items.iter().filter(move |item| item.span.file == lib_file && item.span.start < item.span.end);
    own.filter(is_template)
}

/// The calls in `item`, each with how many before it are from the same place.
/// Expansion ids differ between the module and its importer, their order does not.
fn calls_in(item: &ast::Item) -> Vec<(Span, usize)> {
    #[derive(Default)]
    struct Calls {
        found: Vec<(Span, usize)>,
        expansions: HashMap<(u32, usize, usize), Vec<u32>>,
    }
    impl<'ast> Visit<'ast> for Calls {
        fn expression(&mut self, expr: &'ast ast::Expression) {
            let span = expr.span;
            if matches!(expr.kind.as_ref(), ast::ExpressionKind::Call { .. }) {
                let copies = self.expansions.entry((span.file, span.start, span.end)).or_default();
                if !copies.contains(&span.expansion) {
                    self.found.push((span, copies.len()));
                    copies.push(span.expansion);
                }
            }
            walk_expression(self, expr);
        }
    }
    let mut calls = Calls::default();
    calls.item(item);
    calls.found
}

fn recorded_target(triple: &str) -> Option<&str> {
    Some(triple).filter(|target| !target.is_empty() && *target != "unknown")
}

pub fn module_name_from_path(path: &Path) -> String {
    path.file_stem().and_then(|s| s.to_str()).unwrap_or("module").to_string()
}

/// A name in a declaration rebuilt from an interface, which has no source.
pub(crate) fn synthetic_identifier(name: String) -> ast::Identifier {
    ast::Identifier {
        name,
        span: Span::default(),
    }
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
    Some(ast::Generics {
        params,
        where_clause: None,
        span: Span::default(),
    })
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
pub(crate) fn function_signature(parameters: &[ast::Parameter], return_type: Option<&ast::Type>) -> String {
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
            path: vec![ast::Identifier {
                name: name.to_string(),
                span: Span::default(),
            }],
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
    }
}

fn extern_export(name: &str, signature: &ast::FunctionSignature, linkage: ast::ExternLinkage) -> ModuleExport {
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
            let signature = (
                function_signature(&func.parameters, func.return_type.as_ref()),
                func.is_variadic,
            );
            let first = signatures.entry(&func.name.name).or_insert_with(|| signature.clone());
            if *first != signature {
                overloaded.push(func.name.name.as_str());
            }
        }
    }
    overloaded
}

fn collect_exports(program: &ast::Program, lib_file: u32) -> Vec<ModuleExport> {
    let items: Vec<&ast::Item> = program
        .items
        .iter()
        .filter(|item| item.span.file == lib_file && !matches!(item.visibility, ast::Visibility::Private))
        .collect();
    let overloaded = overloaded_names(&items);
    let mut program_consts = crate::const_fold::ProgramConsts::new(program);
    let mut exports = Vec::new();
    for item in items {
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
                    crate::mangling::overloaded_free_function_symbol(name, &params, Some(&ret), func.is_variadic)
                });
                let signature = function_signature(&func.parameters, func.return_type.as_ref());
                exports.push(ModuleExport {
                    type_params: type_params(func.generics.as_ref()),
                    link_name: Some(link_name),
                    abi: Some(ModuleAbi::Silver),
                    is_variadic: func.is_variadic,
                    ..ModuleExport::new(ExportKind::Function, name, signature)
                });
            }
            ast::ItemKind::ExternFunction(func) => exports.push(ModuleExport {
                link_name: Some(pinned.unwrap_or_else(|| func.name.name.clone())),
                ..extern_export(&func.name.name, &func.signature, func.linkage)
            }),
            ast::ItemKind::Struct(s) => {
                let fields: Vec<ModuleField> = s.fields.iter().map(module_field).collect();
                let field_types: Vec<Type> = s.fields.iter().map(|f| Type::from_ast(&f.field_type)).collect();
                let attrs = parse_struct_attributes(&item.attributes).unwrap_or_default();
                let layout = struct_layout(&TypeContext::default(), &field_types, &attrs);
                let shape: Vec<String> = fields.iter().map(|f| format!("{}:{}", f.name, f.type_key)).collect();
                let signature = format!("struct{{{}}}", shape.join(","));
                exports.push(ModuleExport {
                    type_params: type_params(s.generics.as_ref()),
                    type_key: Some(named_type_key(&s.name.name)),
                    fields,
                    layout: Some(ModuleTypeLayout {
                        size: layout.size.map(|size| size as u64),
                        align: layout.align.map(|align| align as u64),
                        packed: attrs.packed,
                    }),
                    thread_safe: attrs.safe,
                    ..ModuleExport::new(ExportKind::Struct, &s.name.name, signature)
                });
            }
            ast::ItemKind::Enum(e) => exports.push(enum_export(e)),
            ast::ItemKind::Trait(t) => exports.push(trait_export(t)),
            ast::ItemKind::GlobalVariable(global) => {
                let ty = type_key(&global.var_type);
                let kind = if global.is_mutable { ExportKind::Global } else { ExportKind::Constant };
                // Importers fold constants defined from this one.
                let const_value = if global.is_mutable || global.is_volatile {
                    None
                } else {
                    program_consts.value(&global.name.name).map(|value| value.to_string())
                };
                exports.push(ModuleExport {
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
                    exports.push(ModuleExport {
                        link_name: Some(pinned.unwrap_or_else(|| func.name.name.clone())),
                        ..extern_export(&func.name.name, &func.signature, block.linkage)
                    });
                }
                for var in &block.variables {
                    let ty = type_key(&var.var_type);
                    exports.push(ModuleExport {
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
                exports.push(ModuleExport {
                    type_key: Some(ty.clone()),
                    ..ModuleExport::new(ExportKind::TypeAlias, &alias.name.name, format!("type {ty}"))
                });
            }
            ast::ItemKind::Impl(impl_item) => method_exports(impl_item, &mut exports),
            _ => {}
        }
    }
    exports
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
                ast::EnumVariantData::Tuple(types) => (types.iter().map(type_key).collect(), Vec::new()),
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
                    let params: Vec<String> = value.fn_type.parameters.iter().map(type_key).collect();
                    let signature = format!("{}({})", type_key(&value.fn_type.return_type), params.join(","));
                    (&value.name, signature, Vec::new())
                }
            };
            ModuleTraitItem {
                name: name.name.clone(),
                signature,
                type_params,
            }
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
fn method_exports(impl_item: &ast::ImplItem, exports: &mut Vec<ModuleExport>) {
    if impl_item.generics.is_some() || is_type_or_named_generic(&impl_item.self_type) {
        return;
    }
    let self_ty = Type::from_ast(&impl_item.self_type);
    let self_type_name = self_ty.canonical_key();
    // Codegen names an array owner by its hashed token and a pointer or
    // reference owner (`impl S*`) by its target, so the method symbol does too.
    let symbol_owner =
        array_symbol_owner(&impl_item.self_type).unwrap_or_else(|| self_ty.strip_refs().canonical_key());
    // Trait provenance for bound checks downstream: the owning trait's final
    // segment (mirrors typeck's collect_trait_impls).
    let impl_trait = impl_item
        .trait_ref
        .as_ref()
        .and_then(|t| t.path.last())
        .map(|id| id.name.clone());
    let mut owner_params = Vec::new();
    collect_implicit_type_params(&impl_item.self_type, &mut owner_params);
    for member in &impl_item.items {
        let (name, parameters, return_type) = match member {
            ast::ImplItemKind::Function(func) if !matches!(func.visibility, ast::Visibility::Private) => {
                (func.name.name.clone(), &func.parameters, func.return_type.as_ref())
            }
            ast::ImplItemKind::Cast(cast) => {
                let name = crate::mangling::cast_method(&Type::from_ast(&cast.target_type));
                (name, &cast.parameters, Some(&cast.target_type))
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
        let link_name = func.and_then(|func| function_link_name(&func.attributes)).map_or_else(
            || crate::mangling::method_symbol(&symbol_owner, &name, &params, ret, is_variadic),
            str::to_string,
        );
        let mut type_params_of_method = owner_params.clone();
        type_params_of_method.extend(type_params(func.and_then(|func| func.generics.as_ref())));
        exports.push(ModuleExport {
            type_params: type_params_of_method,
            link_name: Some(link_name),
            abi: Some(ModuleAbi::Silver),
            is_variadic,
            impl_trait: impl_trait.clone(),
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
                    if let ast::TypeKind::Named(g_named) = g.kind.as_ref() {
                        if g_named.generics.is_none() && g_named.path.len() == 1 {
                            let name = g_named.path[0].name.clone();
                            if !params.contains(&name) {
                                params.push(name);
                            }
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
        let mut module = ModuleArtifact::from_source(&source).unwrap();
        module.code_artifacts = ModuleCodeArtifacts { has_static_library: true, has_shared_library: true };
        module.artifact_path = Some(root.join("agm/cstub.agm"));
        for (target, own, other, shared) in [
            ("x86_64-pc-windows-msvc", "agm/cstub.obj", "agm/cstub.o", "agm/cstub.dll"),
            ("x86_64-unknown-linux-gnu", "agm/cstub.o", "agm/cstub.obj", "agm/cstub.so"),
        ] {
            module.target_triple = target.into();
            assert_eq!(module.static_library_path(), Some(root.join(own)));
            assert_eq!(module.shared_library_path(), Some(root.join(shared)));
            // Each file written here takes precedence over the ones before.
            for path in ["obj/cstub.o", other, own] {
                std::fs::write(root.join(path), "").unwrap();
                assert_eq!(module.static_library_path(), Some(root.join(path)), "{target}");
            }
            for path in ["obj/cstub.o", other, own] {
                std::fs::remove_file(root.join(path)).unwrap();
            }
        }
        module.code_artifacts = ModuleCodeArtifacts::default();
        assert_eq!(module.static_library_path(), None);
        assert_eq!(module.shared_library_path(), None);
        std::fs::remove_dir_all(root).unwrap();
    }

    #[test]
    fn current_artifacts_roundtrip_and_old_abi_headers_are_rejected() {
        let mut artifact = ModuleArtifact::from_program(
            "transport".into(), "transport".into(), "transport.ag".into(), "",
            &ast::Program {
                attributes: Vec::new(), items: Vec::new(), comments: Vec::new(),
                span: Span::default(),
            },
            "unknown".into(), ModuleCodeArtifacts::default(),
            vec!["dependency".into()], Vec::new(), vec!["native".into()],
        );
        artifact.unsafe_to_call = vec![("peek".into(), UnsafeReason::ForgedReturn)];
        let bytes = artifact.to_bytes().expect("encode current artifact");
        let decoded = ModuleArtifact::from_bytes(&bytes).expect("decode current artifact");
        assert_eq!(decoded.module_name, artifact.module_name);
        assert_eq!(decoded.module_deps, artifact.module_deps);
        assert_eq!(decoded.native_libs, artifact.native_libs);
        assert_eq!(decoded.unsafe_to_call, artifact.unsafe_to_call);
        for version in [2, 6, 7, 8, 9, 10, 11, 12, 16, 17, 18, 19, 20] {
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
        let artifact = ModuleArtifact::from_source(&path).expect("build artifact");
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
