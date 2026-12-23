use crate::diagnostics;
use rustc_hash::{FxHashMap, FxHashMap as HashMap};
use std::path::{Path, PathBuf};

use crate::attributes::function_link_name;
use crate::lexer::{self, Span};
use crate::parser;
use crate::parser::ast;
use crate::semantic::unsafety::UnsafeReason;
use crate::types::{Type, TypeContext, TypeLayout, parse_struct_attributes, struct_layout};
// v12 preserves the v11 metadata layout but requires borrow-state reference ABI.
// v14 adds trait supertraits and trait type parameters, and writes trait
// methods as `fn(params) -> ret`. v15 marks trait aliases. v16 records a
// trait method's own type parameters. v18 adds the unsafe-to-call functions.
const MODULE_MAGIC: &[u8; 6] = b"AGM\x00\x00\x12";
// v17 appends dependent declarations. Ordinary stage0 modules retain v16.
const CONST_MODULE_MAGIC: &[u8; 6] = b"AGM\x00\x00\x13";

#[derive(Debug, Clone)]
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
    pub const_templates: Vec<String>,
    /// Link names of the functions that are unsafe to call: that depends on
    /// their bodies, which importers do not see.
    pub unsafe_to_call: Vec<(String, UnsafeReason)>,
    pub artifact_path: Option<PathBuf>,
    /// Active cfg flags of the current build when this artifact was imported.
    pub active_cfg: crate::cfg::CfgSet,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct ModuleCodeArtifacts {
    pub has_static_library: bool,
    pub has_shared_library: bool,
}

#[derive(Debug, Clone)]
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
    /// A trait's supertraits (v14+).
    pub super_traits: Vec<ModuleTraitRef>,
    /// `trait X = A + B;`: met through `super_traits`, never implemented
    /// directly (v15+).
    pub is_alias: bool,
    pub const_value: Option<String>,
    pub is_mutable: bool,
    /// Owning trait for `Owner::method` exports (`None` for inherent
    /// methods and pre-v11 artifacts).
    pub impl_trait: Option<String>,
    /// A `#[safe]` struct: its author vouches it may be moved to and
    /// shared with other threads.
    pub thread_safe: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExportKind {
    Function,
    Struct,
    Enum,
    Trait,
    Constant,
    Global,
    TypeAlias,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ModuleAbi {
    C,
    Silver,
    System,
    Rust,
    Cdecl,
    Stdcall,
    Fastcall,
}

#[derive(Debug, Clone)]
pub struct ModuleField {
    pub name: String,
    pub type_key: String,
    pub tags: FxHashMap<String, String>,
}

#[derive(Debug, Clone, Copy)]
pub struct ModuleTypeLayout {
    pub size: Option<u64>,
    pub align: Option<u64>,
    /// Whether the struct was declared `#[packed]` (v10+; false for older).
    pub packed: bool,
}

#[derive(Debug, Clone)]
pub struct ModuleEnumVariant {
    pub name: String,
    pub value: i128,
    pub payload_types: Vec<String>,
    pub payload_fields: Vec<ModuleField>,
}

#[derive(Debug, Clone)]
pub struct ModuleTraitItem {
    pub name: String,
    /// `fn(params) -> ret` for a method (canonical type keys, receiver
    /// included), `associated_type` for `type Item;`.
    pub signature: String,
    /// A method's own type parameters (`U echo<U>(&self, U value)`), v16+.
    pub type_params: Vec<String>,
}

/// One supertrait edge of an exported trait (`trait Child<X> = Parent<X,
/// Item = X>`), with its arguments as canonical type keys.
#[derive(Debug, Clone)]
pub struct ModuleTraitRef {
    pub name: String,
    pub generics: Vec<String>,
    pub assoc_bindings: Vec<(String, String)>,
}

impl ExportKind {
    fn as_u8(self) -> u8 {
        match self {
            ExportKind::Function => 1,
            ExportKind::Struct => 2,
            ExportKind::Enum => 3,
            ExportKind::Trait => 4,
            ExportKind::Constant => 5,
            ExportKind::Global => 6,
            ExportKind::TypeAlias => 7,
        }
    }
}

impl ModuleAbi {
    fn as_u8(self) -> u8 {
        match self {
            ModuleAbi::C => 1,
            ModuleAbi::Silver => 2,
            ModuleAbi::System => 3,
            ModuleAbi::Rust => 4,
            ModuleAbi::Cdecl => 5,
            ModuleAbi::Stdcall => 6,
            ModuleAbi::Fastcall => 7,
        }
    }

    fn from_linkage(linkage: &ast::ExternLinkage) -> Self {
        match linkage {
            ast::ExternLinkage::C => ModuleAbi::C,
            ast::ExternLinkage::Silver => ModuleAbi::Silver,
            ast::ExternLinkage::System => ModuleAbi::System,
            ast::ExternLinkage::Rust => ModuleAbi::Rust,
            ast::ExternLinkage::Cdecl => ModuleAbi::Cdecl,
            ast::ExternLinkage::Stdcall => ModuleAbi::Stdcall,
            ast::ExternLinkage::Fastcall => ModuleAbi::Fastcall,
        }
    }
}

impl ModuleExport {
    pub fn is_function(&self) -> bool {
        matches!(self.kind, ExportKind::Function)
    }

    pub fn is_struct(&self) -> bool {
        matches!(self.kind, ExportKind::Struct)
    }

    pub fn is_enum(&self) -> bool {
        matches!(self.kind, ExportKind::Enum)
    }

    pub fn is_trait(&self) -> bool {
        matches!(self.kind, ExportKind::Trait)
    }

    pub fn is_constant(&self) -> bool {
        matches!(self.kind, ExportKind::Constant)
    }

    pub fn is_global(&self) -> bool {
        matches!(self.kind, ExportKind::Global)
    }

    pub fn is_type_alias(&self) -> bool {
        matches!(self.kind, ExportKind::TypeAlias)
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
        let lib_file = crate::lexer::register_source(&source_path, source_text);
        let exports = collect_exports(program, lib_file);
        let mut generic_templates = Vec::new();
        for item in &program.items {
            let is_template = match &item.kind {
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
            if item.span.file == lib_file && is_template {
                let start = item.span.start;
                let end = item.span.end;
                if end <= source_text.len() && start < end {
                    generic_templates.push(source_text[start..end].to_string());
                }
            }
        }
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
            const_templates: Vec::new(),
            unsafe_to_call: Vec::new(),
            artifact_path: None,
            active_cfg,
        }
    }

    /// Records unsafe-to-call functions, each given by name and signature.
    pub fn record_unsafe_to_call(&mut self, functions: &[(String, String, UnsafeReason)]) {
        for (name, signature, reason) in functions {
            let export = self.exports.iter().find(|export| {
                export.is_function() && export.name == *name && export.signature == *signature
            });
            if let Some(link_name) = export.and_then(|export| export.link_name.clone()) {
                self.unsafe_to_call.push((link_name, *reason));
            }
        }
    }

    pub fn to_bytes(&self) -> Result<Vec<u8>, String> {
        let mut out = Vec::new();
        out.extend_from_slice(if self.const_templates.is_empty() { MODULE_MAGIC } else { CONST_MODULE_MAGIC });
        write_string(&mut out, &self.module_name)?;
        write_string(&mut out, &self.module_path)?;
        write_string(&mut out, &self.source_path)?;
        out.extend_from_slice(&self.source_hash_fnv1a64.to_le_bytes());
        write_string(&mut out, &self.compiler_version)?;
        write_string(&mut out, &self.target_triple)?;
        out.push(self.code_artifacts.has_static_library as u8);
        out.push(self.code_artifacts.has_shared_library as u8);
        write_len(&mut out, self.module_deps.len())?;
        for dep in &self.module_deps {
            write_string(&mut out, dep)?;
        }
        write_len(&mut out, self.transitive_deps.len())?;
        for dep in &self.transitive_deps {
            write_string(&mut out, dep)?;
        }
        write_len(&mut out, self.exports.len())?;
        for export in &self.exports {
            out.push(export.kind.as_u8());
            write_string(&mut out, &export.name)?;
            write_string(&mut out, &export.signature)?;
            write_len(&mut out, export.type_params.len())?;
            for param in &export.type_params {
                write_string(&mut out, param)?;
            }
            write_optional_string(&mut out, export.link_name.as_deref())?;
            write_optional_u8(&mut out, export.abi.map(ModuleAbi::as_u8));
            out.push(export.is_variadic as u8);
            write_optional_string(&mut out, export.type_key.as_deref())?;
            write_len(&mut out, export.fields.len())?;
            for field in &export.fields {
                write_string(&mut out, &field.name)?;
                write_string(&mut out, &field.type_key)?;
                write_tags(&mut out, &field.tags)?;
            }
            write_layout(&mut out, export.layout)?;
            write_optional_string(&mut out, export.enum_backing_type.as_deref())?;
            write_len(&mut out, export.enum_variants.len())?;
            for variant in &export.enum_variants {
                write_string(&mut out, &variant.name)?;
                write_i128(&mut out, variant.value);
                write_len(&mut out, variant.payload_types.len())?;
                for pt in &variant.payload_types {
                    write_string(&mut out, pt)?;
                }
                write_len(&mut out, variant.payload_fields.len())?;
                for field in &variant.payload_fields {
                    write_string(&mut out, &field.name)?;
                    write_string(&mut out, &field.type_key)?;
                    write_tags(&mut out, &field.tags)?;
                }
            }
            write_len(&mut out, export.trait_items.len())?;
            for item in &export.trait_items {
                write_string(&mut out, &item.name)?;
                write_string(&mut out, &item.signature)?;
                write_len(&mut out, item.type_params.len())?;
                for param in &item.type_params {
                    write_string(&mut out, param)?;
                }
            }
            write_len(&mut out, export.super_traits.len())?;
            for super_ref in &export.super_traits {
                write_string(&mut out, &super_ref.name)?;
                write_len(&mut out, super_ref.generics.len())?;
                for arg in &super_ref.generics {
                    write_string(&mut out, arg)?;
                }
                write_len(&mut out, super_ref.assoc_bindings.len())?;
                for (name, ty) in &super_ref.assoc_bindings {
                    write_string(&mut out, name)?;
                    write_string(&mut out, ty)?;
                }
            }
            out.push(export.is_alias as u8);
            write_optional_string(&mut out, export.const_value.as_deref())?;
            out.push(export.is_mutable as u8);
            write_optional_string(&mut out, export.impl_trait.as_deref())?;
            out.push(export.thread_safe as u8);
        }
        write_len(&mut out, self.native_libs.len())?;
        for lib in &self.native_libs {
            write_string(&mut out, lib)?;
        }
        write_len(&mut out, self.native_lib_paths.len())?;
        for path in &self.native_lib_paths {
            write_string(&mut out, path)?;
        }
        write_len(&mut out, self.generic_templates.len())?;
        for template in &self.generic_templates {
            write_string(&mut out, template)?;
        }
        write_len(&mut out, self.unsafe_to_call.len())?;
        for (link_name, reason) in &self.unsafe_to_call {
            write_string(&mut out, link_name)?;
            out.push((*reason == UnsafeReason::ForgedReturn) as u8);
        }
        if !self.const_templates.is_empty() {
            write_len(&mut out, self.const_templates.len())?;
            for template in &self.const_templates {
                write_string(&mut out, template)?;
            }
        }
        Ok(out)
    }
    pub fn from_bytes(bytes: &[u8]) -> Result<Self, String> {
        let mut cursor = 0;
        let magic = read_exact(bytes, &mut cursor, MODULE_MAGIC.len())?;
        if magic != MODULE_MAGIC && magic != CONST_MODULE_MAGIC {
            return Err("invalid module interface header".to_string());
        }
        let module_name = read_string(bytes, &mut cursor)?;
        let module_path = read_string(bytes, &mut cursor)?;
        let source_path = read_string(bytes, &mut cursor)?;
        let hash_bytes = read_exact(bytes, &mut cursor, 8)?;
        let source_hash_fnv1a64 = u64::from_le_bytes(
            hash_bytes
                .try_into()
                .map_err(|_| "invalid source hash bytes".to_string())?,
        );
        let compiler_version = read_string(bytes, &mut cursor)?;
        let target_triple = read_string(bytes, &mut cursor)?;
        let code_artifacts = ModuleCodeArtifacts {
            has_static_library: read_u8(bytes, &mut cursor)? != 0,
            has_shared_library: read_u8(bytes, &mut cursor)? != 0,
        };
        let deps_len = read_len(bytes, &mut cursor)? as usize;
        let mut module_deps = Vec::with_capacity(deps_len);
        for _ in 0..deps_len {
            module_deps.push(read_string(bytes, &mut cursor)?);
        }
        let transitive_len = read_len(bytes, &mut cursor)? as usize;
        let mut transitive_deps = Vec::with_capacity(transitive_len);
        for _ in 0..transitive_len {
            transitive_deps.push(read_string(bytes, &mut cursor)?);
        }
        let exports_len = read_len(bytes, &mut cursor)? as usize;
        let mut exports = Vec::with_capacity(exports_len);
        for _ in 0..exports_len {
            let kind = match read_u8(bytes, &mut cursor)? {
                1 => ExportKind::Function,
                2 => ExportKind::Struct,
                3 => ExportKind::Enum,
                4 => ExportKind::Trait,
                5 => ExportKind::Constant,
                6 => ExportKind::Global,
                7 => ExportKind::TypeAlias,
                other => return Err(format!("unknown export kind {other}")),
            };
            let name = read_string(bytes, &mut cursor)?;
            let signature = read_string(bytes, &mut cursor)?;
            let type_params_len = read_len(bytes, &mut cursor)? as usize;
            let mut type_params = Vec::with_capacity(type_params_len);
            for _ in 0..type_params_len {
                type_params.push(read_string(bytes, &mut cursor)?);
            }
            let link_name = read_optional_string(bytes, &mut cursor)?;
            let abi = match read_optional_u8(bytes, &mut cursor)? {
                Some(1) => Some(ModuleAbi::C),
                Some(2) => Some(ModuleAbi::Silver),
                Some(3) => Some(ModuleAbi::System),
                Some(4) => Some(ModuleAbi::Rust),
                Some(5) => Some(ModuleAbi::Cdecl),
                Some(6) => Some(ModuleAbi::Stdcall),
                Some(7) => Some(ModuleAbi::Fastcall),
                Some(other) => return Err(format!("unknown module ABI {other}")),
                None => None,
            };
            let is_variadic = read_u8(bytes, &mut cursor)? != 0;
            let type_key = read_optional_string(bytes, &mut cursor)?;
            let fields_len = read_len(bytes, &mut cursor)? as usize;
            let mut fields = Vec::with_capacity(fields_len);
            for _ in 0..fields_len {
                fields.push(ModuleField {
                    name: read_string(bytes, &mut cursor)?,
                    type_key: read_string(bytes, &mut cursor)?,
                    tags: read_tags(bytes, &mut cursor, true)?,
                });
            }
            let layout = read_layout(bytes, &mut cursor, true)?;
            let enum_backing_type = read_optional_string(bytes, &mut cursor)?;
            let variants_len = read_len(bytes, &mut cursor)? as usize;
            let mut enum_variants = Vec::with_capacity(variants_len);
            for _ in 0..variants_len {
                let name = read_string(bytes, &mut cursor)?;
                let value = read_i128(bytes, &mut cursor)?;
                let payload_len = read_len(bytes, &mut cursor)? as usize;
                let mut payload_types = Vec::with_capacity(payload_len);
                for _ in 0..payload_len {
                    payload_types.push(read_string(bytes, &mut cursor)?);
                }
                let payload_fields = {
                    let fields_len = read_len(bytes, &mut cursor)? as usize;
                    let mut fields = Vec::with_capacity(fields_len);
                    for _ in 0..fields_len {
                        fields.push(ModuleField {
                            name: read_string(bytes, &mut cursor)?,
                            type_key: read_string(bytes, &mut cursor)?,
                            tags: read_tags(bytes, &mut cursor, true)?,
                        });
                    }
                    fields
                };
                enum_variants.push(ModuleEnumVariant {
                    name,
                    value,
                    payload_types,
                    payload_fields,
                });
            }
            let trait_items_len = read_len(bytes, &mut cursor)? as usize;
            let mut trait_items = Vec::with_capacity(trait_items_len);
            for _ in 0..trait_items_len {
                let name = read_string(bytes, &mut cursor)?;
                let signature = read_string(bytes, &mut cursor)?;
                let params_len = read_len(bytes, &mut cursor)? as usize;
                let mut type_params = Vec::with_capacity(params_len);
                for _ in 0..params_len {
                    type_params.push(read_string(bytes, &mut cursor)?);
                }
                trait_items.push(ModuleTraitItem {
                    name,
                    signature,
                    type_params,
                });
            }
            let super_traits_len = read_len(bytes, &mut cursor)? as usize;
            let mut super_traits = Vec::with_capacity(super_traits_len);
            for _ in 0..super_traits_len {
                let name = read_string(bytes, &mut cursor)?;
                let generics_len = read_len(bytes, &mut cursor)? as usize;
                let mut generics = Vec::with_capacity(generics_len);
                for _ in 0..generics_len {
                    generics.push(read_string(bytes, &mut cursor)?);
                }
                let bindings_len = read_len(bytes, &mut cursor)? as usize;
                let mut assoc_bindings = Vec::with_capacity(bindings_len);
                for _ in 0..bindings_len {
                    let binding = read_string(bytes, &mut cursor)?;
                    assoc_bindings.push((binding, read_string(bytes, &mut cursor)?));
                }
                super_traits.push(ModuleTraitRef {
                    name,
                    generics,
                    assoc_bindings,
                });
            }
            let is_alias = read_u8(bytes, &mut cursor)? != 0;
            let const_value = read_optional_string(bytes, &mut cursor)?;
            let is_mutable = read_u8(bytes, &mut cursor)? != 0;
            let impl_trait = read_optional_string(bytes, &mut cursor)?;
            let thread_safe = read_u8(bytes, &mut cursor)? != 0;
            exports.push(ModuleExport {
                kind,
                name,
                signature,
                type_params,
                link_name,
                abi,
                is_variadic,
                type_key,
                fields,
                layout,
                enum_backing_type,
                enum_variants,
                trait_items,
                super_traits,
                is_alias,
                const_value,
                is_mutable,
                thread_safe,
                impl_trait,
            });
        }
        let libs_len = read_len(bytes, &mut cursor)? as usize;
        let mut native_libs = Vec::with_capacity(libs_len);
        for _ in 0..libs_len {
            native_libs.push(read_string(bytes, &mut cursor)?);
        }
        let native_lib_paths = {
            let paths_len = read_len(bytes, &mut cursor)? as usize;
            let mut paths = Vec::with_capacity(paths_len);
            for _ in 0..paths_len {
                paths.push(read_string(bytes, &mut cursor)?);
            }
            paths
        };
        let generic_templates = {
            let templates_len = read_len(bytes, &mut cursor)? as usize;
            let mut templates = Vec::with_capacity(templates_len);
            for _ in 0..templates_len {
                templates.push(read_string(bytes, &mut cursor)?);
            }
            templates
        };
        let mut unsafe_to_call = Vec::new();
        for _ in 0..read_len(bytes, &mut cursor)? {
            let link_name = read_string(bytes, &mut cursor)?;
            let reason = match read_u8(bytes, &mut cursor)? {
                0 => UnsafeReason::PointerArgument,
                1 => UnsafeReason::ForgedReturn,
                other => return Err(format!("unknown unsafe reason {other}")),
            };
            unsafe_to_call.push((link_name, reason));
        }
        let mut const_templates = Vec::new();
        if magic == CONST_MODULE_MAGIC {
            for _ in 0..read_len(bytes, &mut cursor)? {
                const_templates.push(read_string(bytes, &mut cursor)?);
            }
        }
        if cursor != bytes.len() {
            return Err("trailing bytes in module interface".to_string());
        }
        let active_cfg = Self::default_cfg_for_target(&target_triple);
        Ok(Self {
            module_name,
            module_path,
            source_path,
            source_hash_fnv1a64,
            compiler_version,
            target_triple,
            code_artifacts,
            module_deps,
            transitive_deps,
            exports,
            native_libs,
            native_lib_paths,
            generic_templates,
            const_templates,
            unsafe_to_call,
            artifact_path: None,
            active_cfg,
        })
    }

    fn default_cfg_for_target(target_triple: &str) -> crate::cfg::CfgSet {
        let mut cfg = crate::cfg::CfgSet::default();
        let target = if target_triple.is_empty() || target_triple == "unknown" {
            None
        } else {
            Some(target_triple)
        };
        crate::cfg::add_derived_cfgs(&mut cfg, None, target);
        cfg
    }

    /// The module's macro definitions, parsed from its published source so
    /// an importer can expand them without the module's source file.
    pub fn macro_items(&self) -> Result<Vec<ast::Item>, String> {
        let mut items = Vec::new();
        for template in self.generic_templates.iter().filter(|t| t.contains("macro")) {
            let file_id = lexer::register_source_fragment(&self.source_path, template);
            let tokens = lexer::lex_with_source(template, file_id)
                .map_err(|e| format!("lexer errors in a template of {}: {e:?}", self.module_path))?;
            let mut parser = parser::Parser::new_with_source(tokens, self.source_path.clone());
            let (program, errors) = parser.parse_program();
            if let Some(error) = errors.first() {
                return Err(diagnostics::render(
                    *error.span(),
                    &error.format_with_help(),
                    diagnostics::Severity::Error,
                ));
            }
            items.extend(
                program
                    .items
                    .into_iter()
                    .filter(|item| matches!(item.kind, ast::ItemKind::Macro(_))),
            );
        }
        Ok(items)
    }

    pub fn from_path(path: &Path) -> Result<Self, String> {
        let bytes = crate::build_record::read(path)
            .map_err(|e| format!("failed to read {}: {e}", path.display()))?;
        let mut artifact = Self::from_bytes(&bytes)?;
        artifact.artifact_path = Some(path.to_path_buf());
        Ok(artifact)
    }

    pub fn from_source(path: &Path) -> Result<Self, String> {
        let src = crate::build_record::read_to_string(path)
            .map_err(|e| format!("failed to read {}: {e}", path.display()))?;

        let file_id = lexer::register_source(&path.display().to_string(), &src);
        let tokens = lexer::lex_with_source(&src, file_id)
            .map_err(|e| format!("lexer errors in {path:?}: {e:?}"))?;

        let mut parser = parser::Parser::new_with_source(tokens, path.display().to_string());
        let (ast, errors) = parser.parse_program();

        if !errors.is_empty() {
            return Err(diagnostics::render(
                *errors[0].span(),
                &errors[0].format_with_help(),
                diagnostics::Severity::Error,
            )
            .to_string());
        }

        let module_path = module_path_from_path(path);
        Ok(Self::from_program(
            module_name_from_module_path(&module_path),
            module_path,
            path.display().to_string(),
            &src,
            &ast,
            "unknown".to_string(),
            ModuleCodeArtifacts::default(),
            collect_module_dependencies(&ast),
            Vec::new(), // transitive_deps: not computed from source-only build
            Vec::new(),
        ))
    }

    /// Extension the producer would have used for this module's target.
    fn binary_extension(&self, shared: bool) -> &'static str {
        let target = if self.target_triple == "unknown" {
            None
        } else {
            Some(self.target_triple.as_str())
        };
        if shared {
            if crate::codegen::abi::target_is_windows(target) {
                "dll"
            } else {
                "so"
            }
        } else if crate::codegen::abi::target_is_windows(target) {
            "obj"
        } else {
            "o"
        }
    }

    /// Alternate extension tried when the target-specific one is missing
    /// (covers artifacts built by other toolchain versions).
    fn alternate_binary_extension(&self, shared: bool) -> &'static str {
        match (shared, self.binary_extension(shared)) {
            (false, "o") => "obj",
            (false, "obj") => "o",
            (true, "so") => "dll",
            (true, "dll") => "so",
            _ => "o",
        }
    }

    pub fn static_library_path(&self) -> Option<PathBuf> {
        if !self.code_artifacts.has_static_library {
            return None;
        }
        let artifact_path = self.artifact_path.as_ref()?;
        let primary = artifact_path.with_extension(self.binary_extension(false));
        if crate::build_record::exists(&primary) {
            return Some(primary);
        }
        let alt = artifact_path.with_extension(self.alternate_binary_extension(false));
        if crate::build_record::exists(&alt) {
            return Some(alt);
        }
        if let Some(parent) = artifact_path.parent()
            && let Some(grandparent) = parent.parent()
            && parent.file_name().and_then(|n| n.to_str()) == Some("agm")
        {
            if let Some(file_name) = artifact_path.file_name() {
                let obj_path = grandparent.join("obj").join(file_name).with_extension("o");
                if crate::build_record::exists(&obj_path) {
                    return Some(obj_path);
                }
            }
        }
        Some(primary)
    }

    pub fn shared_library_path(&self) -> Option<PathBuf> {
        if !self.code_artifacts.has_shared_library {
            return None;
        }
        let artifact_path = self.artifact_path.as_ref()?;
        let primary = artifact_path.with_extension(self.binary_extension(true));
        if crate::build_record::exists(&primary) {
            return Some(primary);
        }
        let alt = artifact_path.with_extension(self.alternate_binary_extension(true));
        if crate::build_record::exists(&alt) {
            return Some(alt);
        }
        Some(primary)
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

pub fn module_name_from_path(path: &Path) -> String {
    path.file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("module")
        .to_string()
}

pub fn module_path_from_path(path: &Path) -> String {
    let without_ext = path.with_extension("");
    without_ext
        .components()
        .filter_map(|component| component.as_os_str().to_str())
        .collect::<Vec<_>>()
        .join(".")
}

pub fn module_name_from_module_path(module_path: &str) -> String {
    module_path
        .rsplit('.')
        .next()
        .unwrap_or(module_path)
        .to_string()
}

pub fn ast_type_from_canonical_key(text: &str) -> Result<ast::Type, String> {
    Ok(Type::from_canonical_key(text)?.to_ast())
}

pub fn hash_source_text(text: &str) -> u64 {
    fnv1a64(text.as_bytes())
}

fn collect_module_dependencies(program: &ast::Program) -> Vec<String> {
    let mut deps = Vec::new();
    for item in &program.items {
        let ast::ItemKind::Import(import_item) = &item.kind else {
            continue;
        };
        let module_path = import_item
            .path
            .iter()
            .map(|segment| segment.name.as_str())
            .collect::<Vec<_>>()
            .join(".");
        if !module_path.is_empty() && !deps.contains(&module_path) {
            deps.push(module_path);
        }
    }
    deps
}

/// The canonical signature of a function export.
pub(crate) fn function_signature(
    parameters: &[ast::Parameter],
    return_type: Option<&ast::Type>,
) -> String {
    let key = |ty: &ast::Type| Type::from_ast(ty).canonical_key();
    let params: Vec<String> = parameters.iter().map(|p| key(&p.param_type)).collect();
    let ret = return_type.map_or_else(|| Type::Unit.canonical_key(), key);
    format!("fn({}) -> {ret}", params.join(","))
}

fn collect_exports(program: &ast::Program, lib_file: u32) -> Vec<ModuleExport> {
    let mut exports = Vec::new();
    let type_ctx = TypeContext::default();
    // Count distinct signatures per exported function name so overloaded
    // names get collision-safe hashed link names (mirroring the codegen
    // symbol rule: single-signature names keep the plain name).
    let mut function_arity: HashMap<String, Vec<(Vec<String>, String, bool)>> = HashMap::default();
    let mut program_consts = crate::const_fold::ProgramConsts::new(program);
    for item in &program.items {
        if item.span.file != lib_file
            || matches!(item.visibility, ast::Visibility::Private)
            || function_link_name(&item.attributes).is_some()
        {
            continue;
        }
        if let ast::ItemKind::Function(func) = &item.kind
            && func.generics.is_none()
        {
            let sig = (
                func.parameters
                    .iter()
                    .map(|p| Type::from_ast(&p.param_type).canonical_key())
                    .collect::<Vec<_>>(),
                func.return_type
                    .as_ref()
                    .map(Type::from_ast)
                    .unwrap_or(Type::Unit)
                    .canonical_key(),
                func.is_variadic,
            );
            let signatures = function_arity.entry(func.name.name.clone()).or_default();
            if !signatures.contains(&sig) {
                signatures.push(sig);
            }
        }
    }
    for item in &program.items {
        if item.span.file != lib_file {
            continue;
        }
        if matches!(item.visibility, ast::Visibility::Private) {
            continue;
        }
        let link_name_attr = function_link_name(&item.attributes);
        match &item.kind {
            ast::ItemKind::Function(func) => {
                let params = func
                    .parameters
                    .iter()
                    .map(|p| Type::from_ast(&p.param_type).canonical_key())
                    .collect::<Vec<_>>();
                let ret = func
                    .return_type
                    .as_ref()
                    .map(Type::from_ast)
                    .unwrap_or(Type::Unit)
                    .canonical_key();
                let type_params = func
                    .generics
                    .as_ref()
                    .map(|generics| {
                        generics
                            .params
                            .iter()
                            .filter_map(|param| match param {
                                ast::GenericParam::Type(type_param) => {
                                    Some(type_param.name.name.clone())
                                }
                                _ => None,
                            })
                            .collect::<Vec<_>>()
                    })
                    .unwrap_or_default();
                let link_name = match link_name_attr {
                    Some(pinned) => Some(pinned.to_string()),
                    None => {
                        // Overloaded names reference hash-suffixed symbols in
                        // the library object; single-signature names keep the
                        // plain symbol.
                        let overloaded = function_arity
                            .get(&func.name.name)
                            .is_some_and(|sigs| sigs.len() > 1);
                        if overloaded {
                            Some(crate::mangling::overloaded_free_function_symbol(
                                &func.name.name,
                                &params,
                                Some(&ret),
                                func.is_variadic,
                            ))
                        } else {
                            Some(func.name.name.clone())
                        }
                    }
                };
                exports.push(ModuleExport {
                    kind: ExportKind::Function,
                    name: func.name.name.clone(),
                    signature: function_signature(&func.parameters, func.return_type.as_ref()),
                    type_params,
                    link_name,
                    abi: Some(ModuleAbi::Silver),
                    is_variadic: func.is_variadic,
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
                    thread_safe: false,
                impl_trait: None,
                });
            }
            ast::ItemKind::ExternFunction(func) => {
                let params = func
                    .signature
                    .parameters
                    .iter()
                    .map(|p| Type::from_ast(&p.param_type).canonical_key())
                    .collect::<Vec<_>>();
                let ret = func
                    .signature
                    .return_type
                    .as_ref()
                    .map(Type::from_ast)
                    .unwrap_or(Type::Unit)
                    .canonical_key();
                exports.push(ModuleExport {
                    kind: ExportKind::Function,
                    name: func.name.name.clone(),
                    signature: format!("fn({}) -> {ret}", params.join(",")),
                    type_params: Vec::new(),
                    link_name: Some(
                        link_name_attr
                            .map(|s| s.to_string())
                            .unwrap_or(func.name.name.clone()),
                    ),
                    abi: Some(ModuleAbi::from_linkage(&func.linkage)),
                    is_variadic: func.signature.is_variadic,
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
                    thread_safe: false,
                impl_trait: None,
                });
            }
            ast::ItemKind::Struct(s) => {
                let type_params = s
                    .generics
                    .as_ref()
                    .map(|generics| {
                        generics
                            .params
                            .iter()
                            .filter_map(|param| match param {
                                ast::GenericParam::Type(type_param) => {
                                    Some(type_param.name.name.clone())
                                }
                                _ => None,
                            })
                            .collect::<Vec<_>>()
                    })
                    .unwrap_or_default();
                let fields = s
                    .fields
                    .iter()
                    .map(|f| ModuleField {
                        name: f.name.name.clone(),
                        type_key: Type::from_ast(&f.field_type).canonical_key(),
                        tags: f.tags.clone(),
                    })
                    .collect::<Vec<_>>();
                let field_types = s
                    .fields
                    .iter()
                    .map(|field| Type::from_ast(&field.field_type))
                    .collect::<Vec<_>>();
                let attrs = parse_struct_attributes(&item.attributes).unwrap_or_default();
                let layout = struct_layout(&type_ctx, &field_types, &attrs);
                exports.push(ModuleExport {
                    kind: ExportKind::Struct,
                    name: s.name.name.clone(),
                    signature: format!(
                        "struct{{{}}}",
                        fields
                            .iter()
                            .map(|field| format!("{}:{}", field.name, field.type_key))
                            .collect::<Vec<_>>()
                            .join(",")
                    ),
                    type_params,
                    link_name: None,
                    abi: None,
                    is_variadic: false,
                    type_key: Some(
                        Type::from_ast(&ast::Type {
                            kind: Box::new(ast::TypeKind::Named(ast::NamedType {
                                path: vec![ast::Identifier {
                                    name: s.name.name.clone(),
                                    span: Span::default(),
                                }],
                                generics: None,
                            })),
                            span: Span::default(),
                        })
                        .canonical_key(),
                    ),
                    fields,
                    layout: to_module_layout(layout, attrs.packed),
                    enum_backing_type: None,
                    enum_variants: Vec::new(),
                    trait_items: Vec::new(),
                    super_traits: Vec::new(),
                    is_alias: false,
                    const_value: None,
                    is_mutable: false,
                    thread_safe: attrs.safe,
                impl_trait: None,
                });
            }
            ast::ItemKind::Enum(e) => {
                let type_params = e
                    .generics
                    .as_ref()
                    .map(|generics| {
                        generics
                            .params
                            .iter()
                            .filter_map(|param| match param {
                                ast::GenericParam::Type(type_param) => {
                                    Some(type_param.name.name.clone())
                                }
                                _ => None,
                            })
                            .collect::<Vec<_>>()
                    })
                    .unwrap_or_default();
                let variants = collect_enum_variants(e);
                let backing_type = choose_enum_backing_type_from_variants(&variants);
                exports.push(ModuleExport {
                    kind: ExportKind::Enum,
                    name: e.name.name.clone(),
                    signature: format!("enum[{} variants]", variants.len()),
                    type_params,
                    link_name: None,
                    abi: None,
                    is_variadic: false,
                    type_key: Some(
                        Type::from_ast(&ast::Type {
                            kind: Box::new(ast::TypeKind::Named(ast::NamedType {
                                path: vec![ast::Identifier {
                                    name: e.name.name.clone(),
                                    span: Span::default(),
                                }],
                                generics: None,
                            })),
                            span: Span::default(),
                        })
                        .canonical_key(),
                    ),
                    fields: Vec::new(),
                    layout: Some(ModuleTypeLayout {
                        size: primitive_layout_size(&backing_type).map(|size| size as u64),
                        align: primitive_layout_align(&backing_type).map(|align| align as u64),
                        packed: false,
                    }),
                    enum_backing_type: Some(Type::Primitive(backing_type.clone()).canonical_key()),
                    enum_variants: variants,
                    trait_items: Vec::new(),
                    super_traits: Vec::new(),
                    is_alias: false,
                    const_value: None,
                    is_mutable: false,
                    thread_safe: false,
                impl_trait: None,
                });
            }
            ast::ItemKind::Trait(t) => {
                let items = t
                    .items
                    .iter()
                    .map(|item| match item {
                        ast::TraitItemKind::Function(func) => {
                            let params = func
                                .parameters
                                .iter()
                                .map(|p| Type::from_ast(&p.param_type).canonical_key())
                                .collect::<Vec<_>>()
                                .join(",");
                            let ret = func
                                .return_type
                                .as_ref()
                                .map(Type::from_ast)
                                .unwrap_or(Type::Unit)
                                .canonical_key();
                            ModuleTraitItem {
                                name: func.name.name.clone(),
                                signature: format!("fn({params}) -> {ret}"),
                                type_params: func
                                    .generics
                                    .iter()
                                    .flat_map(|generics| &generics.params)
                                    .filter_map(|param| match param {
                                        ast::GenericParam::Type(param) => {
                                            Some(param.name.name.clone())
                                        }
                                        _ => None,
                                    })
                                    .collect(),
                            }
                        }
                        ast::TraitItemKind::AssociatedType(assoc) => ModuleTraitItem {
                            name: assoc.name.name.clone(),
                            signature: "associated_type".to_string(),
                            type_params: Vec::new(),
                        },
                        ast::TraitItemKind::AssociatedFunctionValue(fv) => {
                            let params = fv
                                .fn_type
                                .parameters
                                .iter()
                                .map(|p| Type::from_ast(p).canonical_key())
                                .collect::<Vec<_>>()
                                .join(",");
                            let ret = Type::from_ast(&fv.fn_type.return_type).canonical_key();
                            ModuleTraitItem {
                                name: fv.name.name.clone(),
                                signature: format!("{ret}({params})"),
                                type_params: Vec::new(),
                            }
                        }
                    })
                    .collect::<Vec<_>>();
                // Declaration order: a bound's arguments pair with these by position.
                let type_params = t
                    .generics
                    .iter()
                    .flat_map(|generics| &generics.params)
                    .filter_map(|param| match param {
                        ast::GenericParam::Type(param) => Some(param.name.name.clone()),
                        _ => None,
                    })
                    .collect();
                let super_traits = t
                    .super_traits
                    .iter()
                    .filter_map(|bound| {
                        let trait_ref = &bound.trait_ref;
                        Some(ModuleTraitRef {
                            name: trait_ref.path.last()?.name.clone(),
                            generics: trait_ref
                                .generics
                                .iter()
                                .flatten()
                                .map(|arg| Type::from_ast(arg).canonical_key())
                                .collect(),
                            assoc_bindings: trait_ref
                                .assoc_bindings
                                .iter()
                                .map(|(name, ty)| {
                                    (name.name.clone(), Type::from_ast(ty).canonical_key())
                                })
                                .collect(),
                        })
                    })
                    .collect();
                exports.push(ModuleExport {
                    kind: ExportKind::Trait,
                    name: t.name.name.clone(),
                    signature: format!("trait[{} items]", items.len()),
                    type_params,
                    link_name: None,
                    abi: None,
                    is_variadic: false,
                    type_key: Some(t.name.name.clone()),
                    fields: Vec::new(),
                    layout: None,
                    enum_backing_type: None,
                    enum_variants: Vec::new(),
                    trait_items: items,
                    super_traits,
                    is_alias: t.is_alias,
                    const_value: None,
                    is_mutable: false,
                    thread_safe: false,
                impl_trait: None,
                });
            }
            ast::ItemKind::GlobalVariable(global) => {
                let ty = Type::from_ast(&global.var_type).canonical_key();
                let is_mutable = global.is_mutable;
                let kind = if !is_mutable {
                    ExportKind::Constant
                } else {
                    ExportKind::Global
                };
                // Importers fold constants defined from this one.
                let const_value = if is_mutable || global.is_volatile {
                    None
                } else {
                    program_consts
                        .value(&global.name.name)
                        .map(|value| value.to_string())
                };
                exports.push(ModuleExport {
                    kind,
                    name: global.name.name.clone(),
                    signature: ty.clone(),
                    type_params: Vec::new(),
                    link_name: Some(global.name.name.clone()),
                    abi: Some(ModuleAbi::Silver),
                    is_variadic: false,
                    type_key: Some(ty),
                    fields: Vec::new(),
                    layout: None,
                    enum_backing_type: None,
                    enum_variants: Vec::new(),
                    trait_items: Vec::new(),
                    super_traits: Vec::new(),
                    is_alias: false,
                    const_value,
                    is_mutable,
                    thread_safe: false,
                impl_trait: None,
                });
            }
            ast::ItemKind::ExternBlock(block) => {
                for func in &block.functions {
                    let params = func
                        .signature
                        .parameters
                        .iter()
                        .map(|p| Type::from_ast(&p.param_type).canonical_key())
                        .collect::<Vec<_>>();
                    let ret = func
                        .signature
                        .return_type
                        .as_ref()
                        .map(Type::from_ast)
                        .unwrap_or(Type::Unit)
                        .canonical_key();
                    let link_name = function_link_name(&func.attributes)
                        .map(|s| s.to_string())
                        .unwrap_or_else(|| func.name.name.clone());
                    exports.push(ModuleExport {
                        kind: ExportKind::Function,
                        name: func.name.name.clone(),
                        signature: format!("fn({}) -> {ret}", params.join(",")),
                        type_params: Vec::new(),
                        link_name: Some(link_name),
                        abi: Some(ModuleAbi::from_linkage(&block.linkage)),
                        is_variadic: func.signature.is_variadic,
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
                        thread_safe: false,
                    impl_trait: None,
                    });
                }
                for var in &block.variables {
                    let ty = Type::from_ast(&var.var_type).canonical_key();
                    let link_name = var.name.name.clone();
                    exports.push(ModuleExport {
                        kind: ExportKind::Global,
                        name: var.name.name.clone(),
                        signature: ty.clone(),
                        type_params: Vec::new(),
                        link_name: Some(link_name),
                        abi: Some(ModuleAbi::from_linkage(&block.linkage)),
                        is_variadic: false,
                        type_key: Some(ty),
                        fields: Vec::new(),
                        layout: None,
                        enum_backing_type: None,
                        enum_variants: Vec::new(),
                        trait_items: Vec::new(),
                        super_traits: Vec::new(),
                    is_alias: false,
                        const_value: None,
                        is_mutable: true,
                        thread_safe: false,
                    impl_trait: None,
                    });
                }
            }
            ast::ItemKind::TypeAlias(alias) => {
                let ty = Type::from_ast(&alias.type_def).canonical_key();
                exports.push(ModuleExport {
                    kind: ExportKind::TypeAlias,
                    name: alias.name.name.clone(),
                    signature: format!("type {ty}"),
                    type_params: Vec::new(),
                    link_name: None,
                    abi: None,
                    is_variadic: false,
                    type_key: Some(ty),
                    fields: Vec::new(),
                    layout: None,
                    enum_backing_type: None,
                    enum_variants: Vec::new(),
                    trait_items: Vec::new(),
                    super_traits: Vec::new(),
                    is_alias: false,
                    const_value: None,
                    is_mutable: false,
                    thread_safe: false,
                impl_trait: None,
                });
            }
            ast::ItemKind::Impl(impl_item) => {
                if impl_item.generics.is_some() || is_type_or_named_generic(&impl_item.self_type) {
                    continue;
                }
                let self_ty = Type::from_ast(&impl_item.self_type);
                let self_type_name = self_ty.canonical_key();
                // Codegen names an array owner by its hashed token and a
                // pointer or reference owner (`impl S*`) by its target, so
                // the method symbol does too.
                let symbol_owner = array_symbol_owner(&impl_item.self_type)
                    .unwrap_or_else(|| self_ty.strip_refs().canonical_key());
                for member in &impl_item.items {
                    let ast::ImplItemKind::Function(func) = member else {
                        continue;
                    };
                    if matches!(func.visibility, ast::Visibility::Private) {
                        continue;
                    }
                    let params = func
                        .parameters
                        .iter()
                        .map(|p| Type::from_ast(&p.param_type).canonical_key())
                        .collect::<Vec<_>>();
                    let ret = func
                        .return_type
                        .as_ref()
                        .map(Type::from_ast)
                        .unwrap_or(Type::Unit)
                        .canonical_key();
                    let mut type_params = Vec::new();
                    if let Some(generics) = &impl_item.generics {
                        for param in &generics.params {
                            if let ast::GenericParam::Type(tp) = param {
                                type_params.push(tp.name.name.clone());
                            }
                        }
                    } else {
                        collect_implicit_type_params(&impl_item.self_type, &mut type_params);
                    }
                    if let Some(generics) = &func.generics {
                        for param in &generics.params {
                            if let ast::GenericParam::Type(tp) = param {
                                type_params.push(tp.name.name.clone());
                            }
                        }
                    }
                    let method_name = &func.name.name;
                    let ret_opt = if ret == "()" { None } else { Some(ret.as_str()) };
                    let link_name = function_link_name(&func.attributes)
                        .map(|s| s.to_string())
                        .unwrap_or_else(|| crate::mangling::method_symbol(&symbol_owner, method_name, &params, ret_opt, func.is_variadic));
                    // Trait provenance for bound checks downstream: the
                    // owning trait's final segment (mirrors typeck's
                    // collect_trait_impls), or None for inherent methods.
                    let impl_trait = impl_item
                        .trait_ref
                        .as_ref()
                        .and_then(|t| t.path.last())
                        .map(|id| id.name.clone());
                    exports.push(ModuleExport {
                        kind: ExportKind::Function,
                        name: format!("{self_type_name}::{method_name}"),
                        signature: format!("fn({}) -> {ret}", params.join(",")),
                        type_params,
                        link_name: Some(link_name),
                        abi: Some(ModuleAbi::Silver),
                        is_variadic: func.is_variadic,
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
                        thread_safe: false,
                        impl_trait,
                    });
                }
            }
            _ => {}
        }
    }
    exports
}

fn variant_payload_types(variant: &ast::EnumVariant) -> Vec<String> {
    match &variant.data {
        ast::EnumVariantData::Unit => vec![],
        ast::EnumVariantData::Tuple(types) => types
            .iter()
            .map(|t| crate::types::Type::from_ast(t).canonical_key())
            .collect(),
        ast::EnumVariantData::Struct(fields) => fields
            .iter()
            .map(|f| crate::types::Type::from_ast(&f.field_type).canonical_key())
            .collect(),
    }
}
fn variant_payload_fields(variant: &ast::EnumVariant) -> Vec<ModuleField> {
    match &variant.data {
        ast::EnumVariantData::Struct(fields) => fields
            .iter()
            .map(|f| ModuleField {
                name: f.name.name.clone(),
                type_key: crate::types::Type::from_ast(&f.field_type).canonical_key(),
                tags: f.tags.clone(),
            })
            .collect(),
        ast::EnumVariantData::Unit | ast::EnumVariantData::Tuple(_) => Vec::new(),
    }
}

fn collect_enum_variants(enum_item: &ast::EnumItem) -> Vec<ModuleEnumVariant> {
    let mut variants = Vec::new();
    let mut next_value = 0i128;
    for variant in &enum_item.variants {
        let value = variant.discriminant.unwrap_or(next_value);
        variants.push(ModuleEnumVariant {
            name: variant.name.name.clone(),
            value,
            payload_types: variant_payload_types(variant),
            payload_fields: variant_payload_fields(variant),
        });
        next_value = value.saturating_add(1);
    }
    variants
}

fn choose_enum_backing_type_from_variants(variants: &[ModuleEnumVariant]) -> ast::PrimitiveType {
    let min_value = variants
        .iter()
        .map(|variant| variant.value)
        .min()
        .unwrap_or(0);
    let max_value = variants
        .iter()
        .map(|variant| variant.value)
        .max()
        .unwrap_or(0);
    choose_enum_backing_type(min_value, max_value)
}

fn choose_enum_backing_type(min_value: i128, max_value: i128) -> ast::PrimitiveType {
    if min_value >= 0 {
        if max_value <= u8::MAX as i128 {
            ast::PrimitiveType::U8
        } else if max_value <= u16::MAX as i128 {
            ast::PrimitiveType::U16
        } else if max_value <= u32::MAX as i128 {
            ast::PrimitiveType::U32
        } else if max_value <= u64::MAX as i128 {
            ast::PrimitiveType::U64
        } else {
            ast::PrimitiveType::U128
        }
    } else if min_value >= i8::MIN as i128 && max_value <= i8::MAX as i128 {
        ast::PrimitiveType::I8
    } else if min_value >= i16::MIN as i128 && max_value <= i16::MAX as i128 {
        ast::PrimitiveType::I16
    } else if min_value >= i32::MIN as i128 && max_value <= i32::MAX as i128 {
        ast::PrimitiveType::I32
    } else if min_value >= i64::MIN as i128 && max_value <= i64::MAX as i128 {
        ast::PrimitiveType::I64
    } else {
        ast::PrimitiveType::I128
    }
}

fn to_module_layout(layout: TypeLayout, packed: bool) -> Option<ModuleTypeLayout> {
    Some(ModuleTypeLayout {
        size: layout.size.map(|size| size as u64),
        align: layout.align.map(|align| align as u64),
        packed,
    })
}

fn primitive_layout_size(primitive: &ast::PrimitiveType) -> Option<usize> {
    Some(match primitive {
        ast::PrimitiveType::I8 | ast::PrimitiveType::U8 => 1,
        ast::PrimitiveType::I16 | ast::PrimitiveType::U16 => 2,
        ast::PrimitiveType::I32 | ast::PrimitiveType::U32 => 4,
        ast::PrimitiveType::I64 | ast::PrimitiveType::U64 => 8,
        ast::PrimitiveType::I128 | ast::PrimitiveType::U128 => 16,
        ast::PrimitiveType::F32 => 4,
        ast::PrimitiveType::F64 => 8,
        ast::PrimitiveType::F80 => 16,
        ast::PrimitiveType::C32 => 8,
        ast::PrimitiveType::C64 => 16,
        ast::PrimitiveType::C80 => 32,
        ast::PrimitiveType::Bool => 1,
        ast::PrimitiveType::Char => 4,
        ast::PrimitiveType::Str => 8,
        ast::PrimitiveType::Void => 0,
    })
}

fn primitive_layout_align(primitive: &ast::PrimitiveType) -> Option<usize> {
    Some(match primitive {
        ast::PrimitiveType::I8 | ast::PrimitiveType::U8 => 1,
        ast::PrimitiveType::I16 | ast::PrimitiveType::U16 => 2,
        ast::PrimitiveType::I32 | ast::PrimitiveType::U32 => 4,
        ast::PrimitiveType::I64 | ast::PrimitiveType::U64 => 8,
        ast::PrimitiveType::I128 | ast::PrimitiveType::U128 => 16,
        ast::PrimitiveType::F32 => 4,
        ast::PrimitiveType::F64 => 8,
        ast::PrimitiveType::F80 => 16,
        ast::PrimitiveType::C32 => 4,
        ast::PrimitiveType::C64 => 8,
        ast::PrimitiveType::C80 => 16,
        ast::PrimitiveType::Bool => 1,
        ast::PrimitiveType::Char => 4,
        ast::PrimitiveType::Str => 8,
        ast::PrimitiveType::Void => 1,
    })
}

fn write_len(out: &mut Vec<u8>, len: usize) -> Result<(), String> {
    let len32 = u32::try_from(len).map_err(|_| format!("length does not fit u32: {len}"))?;
    out.extend_from_slice(&len32.to_le_bytes());
    Ok(())
}

fn write_string(out: &mut Vec<u8>, text: &str) -> Result<(), String> {
    write_len(out, text.len())?;
    out.extend_from_slice(text.as_bytes());
    Ok(())
}

fn write_optional_string(out: &mut Vec<u8>, text: Option<&str>) -> Result<(), String> {
    match text {
        Some(text) => {
            out.push(1);
            write_string(out, text)
        }
        None => {
            out.push(0);
            Ok(())
        }
    }
}

fn write_tags(out: &mut Vec<u8>, tags: &FxHashMap<String, String>) -> Result<(), String> {
    write_len(out, tags.len())?;
    let mut entries = tags.iter().collect::<Vec<_>>();
    entries.sort_unstable_by_key(|(key, _)| *key);
    for (key, value) in entries {
        write_string(out, key)?;
        write_string(out, value)?;
    }
    Ok(())
}

fn write_optional_u8(out: &mut Vec<u8>, value: Option<u8>) {
    match value {
        Some(value) => {
            out.push(1);
            out.push(value);
        }
        None => out.push(0),
    }
}

fn write_layout(out: &mut Vec<u8>, layout: Option<ModuleTypeLayout>) -> Result<(), String> {
    match layout {
        Some(layout) => {
            out.push(1);
            write_optional_u64(out, layout.size);
            write_optional_u64(out, layout.align);
            out.push(layout.packed as u8);
        }
        None => out.push(0),
    }
    Ok(())
}

fn write_optional_u64(out: &mut Vec<u8>, value: Option<u64>) {
    match value {
        Some(value) => {
            out.push(1);
            out.extend_from_slice(&value.to_le_bytes());
        }
        None => out.push(0),
    }
}

fn write_i128(out: &mut Vec<u8>, value: i128) {
    out.extend_from_slice(&value.to_le_bytes());
}

fn read_exact<'a>(bytes: &'a [u8], cursor: &mut usize, len: usize) -> Result<&'a [u8], String> {
    if *cursor + len > bytes.len() {
        return Err("unexpected end of module interface".to_string());
    }
    let start = *cursor;
    let end = start + len;
    *cursor = end;
    Ok(&bytes[start..end])
}

fn read_u8(bytes: &[u8], cursor: &mut usize) -> Result<u8, String> {
    Ok(*read_exact(bytes, cursor, 1)?
        .first()
        .ok_or_else(|| "missing byte".to_string())?)
}

fn read_len(bytes: &[u8], cursor: &mut usize) -> Result<u32, String> {
    let slice = read_exact(bytes, cursor, 4)?;
    Ok(u32::from_le_bytes(
        slice
            .try_into()
            .map_err(|_| "invalid length bytes".to_string())?,
    ))
}

fn read_string(bytes: &[u8], cursor: &mut usize) -> Result<String, String> {
    let len = read_len(bytes, cursor)? as usize;
    let slice = read_exact(bytes, cursor, len)?;
    let text =
        std::str::from_utf8(slice).map_err(|_| "invalid utf-8 in module interface".to_string())?;
    Ok(text.to_string())
}

fn read_tags(
    bytes: &[u8],
    cursor: &mut usize,
    has_field_tags: bool,
) -> Result<FxHashMap<String, String>, String> {
    if !has_field_tags {
        return Ok(FxHashMap::default());
    }
    let tags_len = read_len(bytes, cursor)? as usize;
    let mut tags = FxHashMap::default();
    for _ in 0..tags_len {
        let key = read_string(bytes, cursor)?;
        let value = read_string(bytes, cursor)?;
        if tags.insert(key.clone(), value).is_some() {
            return Err(format!("duplicate tag key `{key}` in module interface"));
        }
    }
    Ok(tags)
}

fn read_optional_string(bytes: &[u8], cursor: &mut usize) -> Result<Option<String>, String> {
    match read_u8(bytes, cursor)? {
        0 => Ok(None),
        1 => Ok(Some(read_string(bytes, cursor)?)),
        other => Err(format!("invalid optional string tag {other}")),
    }
}

fn read_optional_u8(bytes: &[u8], cursor: &mut usize) -> Result<Option<u8>, String> {
    match read_u8(bytes, cursor)? {
        0 => Ok(None),
        1 => Ok(Some(read_u8(bytes, cursor)?)),
        other => Err(format!("invalid optional u8 tag {other}")),
    }
}

fn read_optional_u64(bytes: &[u8], cursor: &mut usize) -> Result<Option<u64>, String> {
    match read_u8(bytes, cursor)? {
        0 => Ok(None),
        1 => {
            let slice = read_exact(bytes, cursor, 8)?;
            Ok(Some(u64::from_le_bytes(
                slice
                    .try_into()
                    .map_err(|_| "invalid u64 bytes".to_string())?,
            )))
        }
        other => Err(format!("invalid optional u64 tag {other}")),
    }
}

fn read_layout(
    bytes: &[u8],
    cursor: &mut usize,
    has_packed: bool,
) -> Result<Option<ModuleTypeLayout>, String> {
    match read_u8(bytes, cursor)? {
        0 => Ok(None),
        1 => Ok(Some(ModuleTypeLayout {
            size: read_optional_u64(bytes, cursor)?,
            align: read_optional_u64(bytes, cursor)?,
            packed: if has_packed {
                read_u8(bytes, cursor)? != 0
            } else {
                false
            },
        })),
        other => Err(format!("invalid layout tag {other}")),
    }
}

fn read_i128(bytes: &[u8], cursor: &mut usize) -> Result<i128, String> {
    let slice = read_exact(bytes, cursor, 16)?;
    Ok(i128::from_le_bytes(
        slice
            .try_into()
            .map_err(|_| "invalid i128 bytes".to_string())?,
    ))
}

use crate::mangling::fnv1a64;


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
        for version in [2, 6, 7, 8, 9, 10, 11, 12, 16, 17] {
            let mut old = bytes.clone();
            old[5] = version;
            assert!(ModuleArtifact::from_bytes(&old).is_err(), "accepted ABI v{version}");
        }
        let mut trailing = bytes;
        trailing.extend_from_slice(&[0; 4]);
        assert!(ModuleArtifact::from_bytes(&trailing).is_err());
    }

    #[test]
    fn method_signatures_keep_reference_mutability() {
        let dir = std::env::temp_dir().join(format!("agc-mut-ref-{}", std::process::id()));
        std::fs::create_dir_all(&dir).expect("create temp dir");
        let path = dir.join("counter.ag");
        std::fs::write(
            &path,
            "struct Counter { i64 n; }\n\
             impl Counter {\n\
                 void bump(&mut self) { self.n = self.n + 1; }\n\
                 i64 read(&self) { return self.n; }\n\
             }\n",
        )
        .expect("write source");
        let artifact = ModuleArtifact::from_source(&path).expect("build artifact");
        std::fs::remove_dir_all(&dir).ok();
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
        let dir = std::env::temp_dir().join(format!("agc-const-export-{}", std::process::id()));
        std::fs::create_dir_all(&dir).expect("create temp dir");
        let path = dir.join("sizes.ag");
        std::fs::write(
            &path,
            "const i32 DERIVED = BASE + 1;\nconst i32 BASE = 3;\nconst u8 WRAPPED = (u8)(BASE * 100);\ni32 counter = BASE;\n",
        )
        .expect("write module");
        let artifact = ModuleArtifact::from_source(&path).expect("build artifact");
        let _ = std::fs::remove_dir_all(&dir);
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
