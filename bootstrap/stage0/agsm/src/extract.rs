use std::collections::BTreeSet;
use std::ffi::OsStr;
use std::fmt;
use std::path::{Path, PathBuf};

use agc::module_artifact::{
    ExportKind, ModuleAbi, ModuleArtifact, ModuleCodeArtifacts, ModuleEnumVariant, ModuleExport,
    ModuleField, ModuleTypeLayout, hash_source_text,
};
use clang::{Clang, Entity, EntityKind, Index, Type, TypeKind, Unsaved};

use crate::config::{CStandard, ResolvedConfig};

#[derive(Debug)]
pub enum ExtractError {
    Clang(String),
    Parse(String),
    Diagnostic(String),
    Unsupported(String),
    Io(String),
}

impl fmt::Display for ExtractError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Clang(message) => write!(formatter, "libclang: {message}"),
            Self::Parse(message) => write!(formatter, "failed to parse foreign headers: {message}"),
            Self::Diagnostic(message) => write!(formatter, "{message}"),
            Self::Unsupported(message) => {
                write!(formatter, "unsupported foreign declaration: {message}")
            }
            Self::Io(message) => write!(formatter, "foreign module I/O error: {message}"),
        }
    }
}

impl std::error::Error for ExtractError {}

fn unsupported(message: String) -> ExtractError {
    ExtractError::Unsupported(message)
}

/// The directories that compiler flags add to the include path, in order.
fn include_dirs(flags: &str) -> Vec<PathBuf> {
    let mut flags = flags.split_whitespace();
    let mut dirs = Vec::new();
    while let Some(flag) = flags.next() {
        dirs.extend(match flag {
            "-isystem" | "-I" => flags.next(),
            _ => flag.strip_prefix("-I"),
        });
    }
    dirs.into_iter().map(PathBuf::from).collect()
}

static CLANG_MUTEX: std::sync::Mutex<()> = std::sync::Mutex::new(());

pub fn build_artifact(
    config: &ResolvedConfig,
    base_dir: &Path,
    target: Option<&str>,
) -> Result<ModuleArtifact, ExtractError> {
    let _lock = CLANG_MUTEX.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
    let synthetic_path = base_dir.join(format!(".agsm-{}.c", std::process::id()));
    let includes = config
        .includes
        .iter()
        .map(|header| {
            let path = resolve_header(config, base_dir, header);
            format!("#include \"{}\"\n", include_literal(&path))
        })
        .collect::<String>();
    let unsaved = Unsaved::new(&synthetic_path, &includes);

    let clang = Clang::new().map_err(ExtractError::Clang)?;
    let index = Index::new(&clang, false, false);
    let mut parser = index.parser(&synthetic_path);
    let mut arguments = vec![
        "-x".to_string(),
        "c".to_string(),
        format!("-std={}", standard_name(config.standard)),
        "-I".to_string(),
        base_dir.display().to_string(),
    ];
    arguments.extend(config_flags(config, base_dir));
    arguments.extend(target.map(|target| format!("--target={target}")));
    let mut system_dirs = include_dirs(&std::env::var("NIX_CFLAGS_COMPILE").unwrap_or_default());
    for paths in ["C_INCLUDE_PATH", "CPATH"].into_iter().filter_map(|name| std::env::var(name).ok())
    {
        system_dirs.extend(std::env::split_paths(&paths));
    }
    system_dirs.extend(query_compiler_include_paths());
    for dir in system_dirs {
        arguments.extend(["-I".to_string(), dir.display().to_string()]);
    }
    parser
        .arguments(&arguments)
        .unsaved(&[unsaved])
        .detailed_preprocessing_record(true)
        .skip_function_bodies(true);
    let translation_unit =
        parser.parse().map_err(|error| ExtractError::Parse(error.to_string()))?;

    let errors = translation_unit
        .get_diagnostics()
        .into_iter()
        .filter(|diagnostic| diagnostic.get_severity() >= clang::diagnostic::Severity::Error)
        .map(|diagnostic| diagnostic.formatter().source_location(true).column(true).format())
        .collect::<Vec<_>>();
    if !errors.is_empty() {
        return Err(ExtractError::Diagnostic(errors.join("\n")));
    }

    let mut exports = Vec::new();
    let mut stubs = Vec::new();
    let mut stub_names = BTreeSet::new();
    let mut seen = BTreeSet::new();
    // Returns nothing for an export that is already there.
    let mut add = |export: ModuleExport| {
        if seen.insert(format!("{:?}:{}:{}", export.kind, export.name, export.signature)) {
            exports.push(export);
        }
    };
    for entity in translation_unit.get_entity().get_children() {
        if !is_external_declaration(&entity) || !is_target_entity(&entity, config) {
            continue;
        }
        let Some(name) = entity.get_name() else {
            continue;
        };
        // Filter functions before conversion, so `deny` also skips signatures agsm cannot map.
        if entity.get_kind() == EntityKind::FunctionDecl && !is_name_allowed(&name, config) {
            continue;
        }
        let mut extra_exports = Vec::new();
        let mut stub = None;
        let Some(export) = export_entity(
            &entity,
            &name,
            config.export_types,
            config.export_opaque_types || config.opaque_types.iter().any(|ty| ty == &name),
            &mut extra_exports,
            &mut stub,
        )?
        else {
            continue;
        };
        extra_exports
            .into_iter()
            .filter_map(|extra| apply_filtering_and_strip(extra, config))
            .for_each(&mut add);
        if let Some(filtered) = apply_filtering_and_strip(export, config) {
            // A prototype and its later definition are separate cursors; emit one stub per name.
            if let Some(stub) = stub
                && stub_names.insert(stub.stub_name.clone())
            {
                stubs.push(stub);
            }
            add(filtered);
        }
    }
    for name in config.opaque_types.iter().filter(|name| is_name_allowed(name, config)) {
        add(export_opaque_record(&apply_prefix_strip(name, config)));
    }

    let mut has_static_library = false;
    if !stubs.is_empty() || !config.defines.is_empty() {
        let stub_c_path = base_dir.join(format!(".agsm-{}-stubs.c", std::process::id()));
        let mut c_source = includes;
        for stub in &stubs {
            let list = |items: Vec<String>| items.join(", ");
            let params =
                list(stub.params.iter().map(|(ty, name)| format!("{ty} {name}")).collect());
            let args = list(stub.params.iter().map(|(_, name)| name.clone()).collect());
            // `(name)(...)` calls the function even when a function-like macro shares its name.
            c_source.push_str(&format!(
                "\n{} {}({}) {{\n    {}({})({args});\n}}\n",
                stub.return_type_c,
                stub.stub_name,
                if params.is_empty() { "void" } else { &params },
                if stub.returns_void { "" } else { "return " },
                stub.name,
            ));
        }
        let compiler = c_compiler();
        let target_flag = match target {
            Some(target) => stub_target_flag(&compiler, target)?,
            None => None,
        };
        std::fs::write(&stub_c_path, &c_source).map_err(|e| ExtractError::Io(e.to_string()))?;
        let obj_path = base_dir.join(format!("{}.o", config.name));

        let compiler_name = compiler.to_string_lossy().into_owned();
        let mut cmd = std::process::Command::new(&compiler);
        cmd.arg("-c");
        // COFF code is position-independent already; clang rejects -fPIC there.
        let windows_target = target.map_or(cfg!(windows), |t| t.contains("windows"));
        if !windows_target {
            cmd.arg("-fPIC");
        }
        cmd.arg("-O2")
            .arg("-fno-stack-protector")
            .arg("-U_FORTIFY_SOURCE")
            .arg(&stub_c_path)
            .arg("-o")
            .arg(&obj_path)
            .arg("-I")
            .arg(base_dir);
        cmd.args(config_flags(config, base_dir));
        cmd.args(target_flag);

        let output = cmd.output().map_err(|err| {
            ExtractError::Unsupported(format!("failed to run {compiler_name} for stubs: {err}"))
        })?;
        let _ = std::fs::remove_file(&stub_c_path);
        if !output.status.success() {
            let stderr = String::from_utf8_lossy(&output.stderr);
            return Err(ExtractError::Unsupported(format!("stub compilation failed: {stderr}")));
        }
        has_static_library = true;
    }

    let source_hash = hash_inputs(config, base_dir);
    Ok(ModuleArtifact {
        module_name: config.name.clone(),
        module_path: config.name.clone(),
        source_path: String::new(),
        source_hash_fnv1a64: source_hash,
        compiler_version: "foreign".to_string(),
        target_triple: target.unwrap_or("unknown").to_string(),
        code_artifacts: ModuleCodeArtifacts { has_static_library, has_shared_library: false },
        module_deps: Vec::new(),
        transitive_deps: Vec::new(),
        exports,
        internal_exports: Vec::new(),
        native_libs: config.libs.clone(),
        native_lib_paths: config
            .lib_paths
            .iter()
            .map(|path| config.resolve_path(base_dir, path).display().to_string())
            .collect(),
        artifact_path: None,
        generic_templates: Vec::new(),
        template_facts: Default::default(),
        trait_defaults: Default::default(),
        const_templates: Vec::new(),
        type_names: Vec::new(),
        device_bitcode: Vec::new(),
        device_trap_symbols: Vec::new(),
        unsafe_to_call: Vec::new(),
        view_summaries: Vec::new(),
        active_cfg: Default::default(),
        expanded_templates: Default::default(),
    })
}

/// The include paths and defines of `config` as compiler arguments.
fn config_flags(config: &ResolvedConfig, base_dir: &Path) -> Vec<String> {
    let include = |path: &PathBuf| format!("-I{}", config.resolve_path(base_dir, path).display());
    let mut flags: Vec<String> = config.include_paths.iter().map(include).collect();
    flags.extend(config.defines.iter().map(|define| format!("-D{define}")));
    flags
}

fn export_entity(
    entity: &Entity<'_>,
    name: &str,
    export_types: bool,
    export_opaque_types: bool,
    extra_exports: &mut Vec<ModuleExport>,
    stub: &mut Option<CStub>,
) -> Result<Option<ModuleExport>, ExtractError> {
    match entity.get_kind() {
        EntityKind::FunctionDecl => export_function(entity, name, stub),
        kind @ (EntityKind::StructDecl | EntityKind::UnionDecl) => {
            let Some(record_type) = entity.get_type() else {
                return Ok(None);
            };
            if record_type.get_sizeof().is_err() {
                Ok(export_opaque_types.then(|| export_opaque_record(name)))
            } else if export_types {
                export_record(entity, name, kind == EntityKind::UnionDecl, extra_exports).map(Some)
            } else {
                Ok(None)
            }
        }
        EntityKind::EnumDecl if export_types => export_enum(entity, name).map(Some),
        EntityKind::TypedefDecl => {
            if export_types {
                export_typedef(entity, name, export_opaque_types, extra_exports)
            } else {
                Ok(export_opaque_types.then(|| export_opaque_record(name)))
            }
        }
        EntityKind::VarDecl => export_var(entity, name),
        EntityKind::MacroDefinition => export_macro(entity, name),
        _ => Ok(None),
    }
}

fn export_typedef(
    entity: &Entity<'_>,
    name: &str,
    export_opaque_types: bool,
    extra_exports: &mut Vec<ModuleExport>,
) -> Result<Option<ModuleExport>, ExtractError> {
    let opaque = || export_opaque_types.then(|| export_opaque_record(name));
    let Some(underlying_type) = entity.get_typedef_underlying_type() else {
        return Ok(opaque());
    };

    // `typedef struct { ... } Name;` exports the declaration under the alias.
    if let Some(decl) = declaration_of(underlying_type)
        && (is_unnamed(&decl) || decl.get_name().as_deref() == Some(name))
    {
        let sized = decl.get_type().and_then(|t| t.get_sizeof().ok()).is_some();
        match decl.get_kind() {
            kind @ (EntityKind::StructDecl | EntityKind::UnionDecl) if sized => {
                return export_record(&decl, name, kind == EntityKind::UnionDecl, extra_exports)
                    .map(Some);
            }
            EntityKind::EnumDecl => return export_enum(&decl, name).map(Some),
            _ => {}
        }
    }

    match canonical_type(underlying_type) {
        Ok(target_type) => {
            if target_type == name {
                return Ok(None);
            }
            let signature = format!("type {target_type}");
            Ok(Some(ModuleExport {
                type_key: Some(target_type),
                ..ModuleExport::new(ExportKind::TypeAlias, name, signature)
            }))
        }
        Err(_) => Ok(opaque()),
    }
}

fn export_var(entity: &Entity<'_>, name: &str) -> Result<Option<ModuleExport>, ExtractError> {
    let Some(var_type) = entity.get_type() else {
        return Ok(None);
    };
    let type_key = canonical_type(var_type)?;
    let is_const = var_type.is_const_qualified();
    let kind = if is_const { ExportKind::Constant } else { ExportKind::Global };
    Ok(Some(ModuleExport {
        link_name: Some(name.to_string()),
        abi: Some(ModuleAbi::C),
        type_key: Some(type_key.clone()),
        is_mutable: !is_const,
        ..ModuleExport::new(kind, name, type_key)
    }))
}

fn export_macro(entity: &Entity<'_>, name: &str) -> Result<Option<ModuleExport>, ExtractError> {
    if name.starts_with("__") || entity.is_function_like_macro() {
        return Ok(None);
    }
    let Some(range) = entity.get_range() else {
        return Ok(None);
    };
    let tokens = range.tokenize();
    // The first token is the macro's name.
    let Some((inferred_type, const_val)) = tokens.get(1..).and_then(parse_macro_constant_tokens)
    else {
        return Ok(None);
    };

    Ok(Some(ModuleExport {
        type_key: Some(inferred_type.clone()),
        const_value: Some(const_val),
        ..ModuleExport::new(ExportKind::Constant, name, inferred_type)
    }))
}

struct CStub {
    name: String,
    stub_name: String,
    return_type_c: String,
    returns_void: bool,
    params: Vec<(String, String)>,
}

fn export_function(
    entity: &Entity<'_>,
    name: &str,
    stub: &mut Option<CStub>,
) -> Result<Option<ModuleExport>, ExtractError> {
    let is_inline_or_static = entity.is_inline_function()
        || entity
            .get_linkage()
            .is_some_and(|l| matches!(l, clang::Linkage::Internal | clang::Linkage::Automatic))
        || (entity.is_definition() && entity.get_linkage() != Some(clang::Linkage::External));

    // A stub cannot forward `...`, so variadic inline functions are not callable from Silver.
    // Checked before type conversion so an unsupported parameter type cannot fail the build.
    if is_inline_or_static && entity.is_variadic() {
        return Ok(None);
    }

    let function_type =
        entity.get_type().ok_or_else(|| unsupported(format!("function `{name}` has no type")))?;
    let arguments = entity.get_arguments().unwrap_or_default();
    let parameters = arguments
        .iter()
        .map(|parameter| {
            parameter
                .get_type()
                .ok_or_else(|| unsupported(format!("parameter in `{name}` has no type")))
                .and_then(canonical_type)
        })
        .collect::<Result<Vec<_>, _>>()?;
    let return_type = function_type
        .get_result_type()
        .ok_or_else(|| unsupported(format!("function `{name}` has no result type")))
        .and_then(canonical_type)?;

    let link_name = if is_inline_or_static {
        let stub_name = format!("__silver_stub_{name}");
        let result_type = function_type.get_result_type();
        let spelled = |ty: Option<Type<'_>>, missing: &str| {
            ty.map_or_else(|| missing.to_string(), |t| t.get_display_name())
        };
        *stub = Some(CStub {
            name: name.to_string(),
            stub_name: stub_name.clone(),
            return_type_c: spelled(result_type, "void"),
            returns_void: result_type
                .is_none_or(|t| t.get_canonical_type().get_kind() == TypeKind::Void),
            params: arguments
                .iter()
                .enumerate()
                .map(|(i, arg)| (spelled(arg.get_type(), "void*"), format!("__arg_{i}")))
                .collect(),
        });
        stub_name
    } else {
        name.to_string()
    };

    let signature = format!("fn({}) -> {return_type}", parameters.join(","));
    Ok(Some(ModuleExport {
        link_name: Some(link_name),
        abi: Some(ModuleAbi::C),
        is_variadic: entity.is_variadic(),
        ..ModuleExport::new(ExportKind::Function, name, signature)
    }))
}

// C records never carry Silver's `#[safe]`, so extracted exports are
// never thread-safe by declaration.
fn export_opaque_record(name: &str) -> ModuleExport {
    ModuleExport {
        type_key: Some(name.to_string()),
        ..ModuleExport::new(ExportKind::Struct, name, "struct{}")
    }
}

fn declaration_of(ty: Type<'_>) -> Option<Entity<'_>> {
    ty.get_declaration().or_else(|| ty.get_canonical_type().get_declaration())
}

/// libclang spells an unnamed declaration as empty or `(unnamed ...)`.
fn is_unnamed_name(name: Option<&str>) -> bool {
    name.is_none_or(|name| name.is_empty() || name.starts_with('('))
}

fn is_unnamed(decl: &Entity<'_>) -> bool {
    is_unnamed_name(decl.get_name().as_deref()) || decl.is_anonymous()
}

fn is_record(decl: &Entity<'_>) -> bool {
    matches!(decl.get_kind(), EntityKind::StructDecl | EntityKind::UnionDecl)
}

fn module_field(name: String, type_key: String) -> ModuleField {
    ModuleField { name, type_key, tags: Default::default(), is_private: false }
}

fn collect_record_fields(
    entity: &Entity<'_>,
    parent_name: &str,
    extra_exports: &mut Vec<ModuleExport>,
) -> Result<Vec<ModuleField>, ExtractError> {
    let mut fields = Vec::new();

    for child in entity.get_children() {
        match child.get_kind() {
            EntityKind::FieldDecl => {
                let Some(field_type) = child.get_type() else {
                    continue;
                };
                let decl = declaration_of(field_type);

                // The members of an anonymous record belong to its parent.
                if is_unnamed(&child)
                    && let Some(decl) = decl.filter(is_record)
                {
                    fields.extend(collect_record_fields(&decl, parent_name, extra_exports)?);
                    continue;
                }

                let field_name =
                    child.get_name().unwrap_or_else(|| format!("_anon_{}", fields.len()));
                let type_key = if let Some(decl) = decl.filter(|d| is_record(d) && is_unnamed(d)) {
                    let record_name = format!("{parent_name}_{field_name}");
                    let is_union = decl.get_kind() == EntityKind::UnionDecl;
                    let export = export_record(&decl, &record_name, is_union, extra_exports)?;
                    extra_exports.push(export);
                    record_name
                } else {
                    canonical_type(field_type)?
                };

                fields.push(module_field(field_name, type_key));
            }
            EntityKind::UnionDecl | EntityKind::StructDecl if is_unnamed(&child) => {
                fields.extend(collect_record_fields(&child, parent_name, extra_exports)?);
            }
            _ => {}
        }
    }

    if fields.is_empty()
        && let Some(entity_fields) = entity.get_type().and_then(|record| record.get_fields())
    {
        for field in entity_fields {
            let Some(field_type) = field.get_type() else {
                continue;
            };
            let field_name = field.get_name().unwrap_or_else(|| format!("_anon_{}", fields.len()));
            fields.push(module_field(field_name, canonical_type(field_type)?));
        }
    }

    Ok(fields)
}

fn export_record(
    entity: &Entity<'_>,
    name: &str,
    is_union: bool,
    extra_exports: &mut Vec<ModuleExport>,
) -> Result<ModuleExport, ExtractError> {
    let record_type = entity
        .get_type()
        .ok_or_else(|| ExtractError::Unsupported(format!("record `{name}` has no type")))?;
    let fields = collect_record_fields(entity, name, extra_exports)?;
    let align = record_type.get_alignof().map_err(|error| {
        ExtractError::Unsupported(format!("record `{name}` alignment: {error}"))
    })?;
    let field_align = record_type
        .get_fields()
        .into_iter()
        .flatten()
        .filter_map(|field| field.get_type()?.get_alignof().ok())
        .max()
        .unwrap_or(1);
    let layout =
        ModuleTypeLayout {
            size: Some(record_type.get_sizeof().map_err(|error| {
                ExtractError::Unsupported(format!("record `{name}` size: {error}"))
            })? as u64),
            align: Some(align as u64),
            // More than its fields need comes from an attribute, as in Silver.
            declared_align: (align > field_align).then_some(align as u64),
            // C records carry no Silver packed attribute; size/align above
            // already reflect the true ABI.
            packed: false,
        };
    let shape: Vec<String> =
        fields.iter().map(|field| format!("{}:{}", field.name, field.type_key)).collect();
    let signature = format!("struct{{{}}}", shape.join(","));
    let trait_items = is_union
        .then(|| agc::module_artifact::ModuleTraitItem {
            name: "__foreign_record_kind".to_string(),
            signature: "union".to_string(),
            type_params: Vec::new(),
        })
        .into_iter()
        .collect();
    Ok(ModuleExport {
        type_key: Some(name.to_string()),
        fields,
        layout: Some(layout),
        trait_items,
        ..ModuleExport::new(ExportKind::Struct, name, signature)
    })
}

fn export_enum(entity: &Entity<'_>, name: &str) -> Result<ModuleExport, ExtractError> {
    let backing_type = entity
        .get_enum_underlying_type()
        .ok_or_else(|| ExtractError::Unsupported(format!("enum `{name}` has no underlying type")))
        .and_then(canonical_type)?;
    let variants = entity
        .get_children()
        .into_iter()
        .filter(|child| child.get_kind() == EntityKind::EnumConstantDecl)
        .filter_map(|variant| {
            let variant_name = variant.get_name()?;
            let (signed, _) = variant.get_enum_constant_value()?;
            Some(ModuleEnumVariant {
                name: variant_name,
                value: signed as i128,
                payload_types: Vec::new(),
                payload_fields: Vec::new(),
            })
        })
        .collect::<Vec<_>>();
    let signature = format!("enum[{} variants]", variants.len());
    Ok(ModuleExport {
        type_key: Some(name.to_string()),
        enum_backing_type: Some(backing_type),
        enum_variants: variants,
        ..ModuleExport::new(ExportKind::Enum, name, signature)
    })
}

fn canonical_type(type_: Type<'_>) -> Result<String, ExtractError> {
    let type_ = type_.get_canonical_type();
    let primitive = match type_.get_kind() {
        TypeKind::Void => "void",
        TypeKind::Bool => "bool",
        TypeKind::CharS | TypeKind::SChar => "i8",
        TypeKind::CharU | TypeKind::UChar => "u8",
        TypeKind::Short => "i16",
        TypeKind::UShort => "u16",
        TypeKind::Int => "i32",
        TypeKind::UInt => "u32",
        TypeKind::Long => integer_key(type_, true, 4),
        TypeKind::ULong => integer_key(type_, false, 4),
        TypeKind::LongLong => "i64",
        TypeKind::ULongLong => "u64",
        TypeKind::Int128 => "i128",
        TypeKind::UInt128 => "u128",
        TypeKind::Float => "f32",
        TypeKind::Double => "f64",
        TypeKind::LongDouble => "f80",
        _ => return compound_type(type_),
    };
    Ok(primitive.to_string())
}

fn compound_type(type_: Type<'_>) -> Result<String, ExtractError> {
    let missing = |what: &str| unsupported(what.to_string());
    let pointer_to = |target: Type<'_>| {
        let mutability = if target.is_const_qualified() { "const" } else { "mut" };
        Ok(format!("*{mutability} {}", canonical_type(target)?))
    };
    let element = |what: &str| type_.get_element_type().ok_or_else(|| missing(what));
    match type_.get_kind() {
        TypeKind::Pointer => {
            pointer_to(type_.get_pointee_type().ok_or_else(|| missing("pointer without pointee"))?)
        }
        TypeKind::Record | TypeKind::Enum => type_
            .get_declaration()
            .and_then(|declaration| declaration.get_name())
            .ok_or_else(|| unsupported(format!("unnamed type `{}`", type_.get_display_name()))),
        TypeKind::ConstantArray => {
            let element = element("array without element")?;
            let size = type_.get_size().ok_or_else(|| missing("array without size"))?;
            Ok(format!("Array<{}, {size}>", canonical_type(element)?))
        }
        TypeKind::IncompleteArray => pointer_to(element("incomplete array without element")?),
        TypeKind::FunctionPrototype => {
            let args = type_
                .get_argument_types()
                .ok_or_else(|| missing("function type without arguments"))?
                .into_iter()
                .map(canonical_type)
                .collect::<Result<Vec<_>, _>>()?;
            let result =
                type_.get_result_type().ok_or_else(|| missing("function type without result"))?;
            Ok(format!("fn({}) -> {}", args.join(","), canonical_type(result)?))
        }
        TypeKind::Typedef => canonical_type(
            type_
                .get_declaration()
                .and_then(|declaration| declaration.get_typedef_underlying_type())
                .ok_or_else(|| unsupported(format!("typedef `{}`", type_.get_display_name())))?,
        ),
        kind => Err(unsupported(format!("type `{}` ({kind:?})", type_.get_display_name()))),
    }
}

fn integer_key(type_: Type<'_>, signed: bool, fallback_bytes: usize) -> &'static str {
    let keys = match type_.get_sizeof().unwrap_or(fallback_bytes) {
        1 => ["u8", "i8"],
        2 => ["u16", "i16"],
        4 => ["u32", "i32"],
        8 => ["u64", "i64"],
        _ => ["u128", "i128"],
    };
    keys[usize::from(signed)]
}

fn is_external_declaration(entity: &Entity<'_>) -> bool {
    let is_declaration_only = matches!(
        entity.get_kind(),
        EntityKind::StructDecl
            | EntityKind::UnionDecl
            | EntityKind::EnumDecl
            | EntityKind::TypedefDecl
            | EntityKind::MacroDefinition
    );
    let has_body = entity.get_kind() == EntityKind::FunctionDecl
        && (entity.is_inline_function() || entity.is_definition());
    let linkage = entity.get_linkage();
    is_declaration_only
        || has_body
        || matches!(linkage, Some(clang::Linkage::External | clang::Linkage::UniqueExternal))
}

fn standard_name(standard: CStandard) -> &'static str {
    match standard {
        CStandard::C99 => "c99",
        CStandard::C11 => "c11",
    }
}

pub fn matches_glob(pattern: &str, text: &str) -> bool {
    let p_chars: Vec<char> = pattern.chars().collect();
    let t_chars: Vec<char> = text.chars().collect();
    let mut p = 0;
    let mut t = 0;
    let mut star_p = None;
    let mut star_t = 0;

    while t < t_chars.len() {
        if p < p_chars.len() && (p_chars[p] == '?' || p_chars[p] == t_chars[t]) {
            p += 1;
            t += 1;
        } else if p < p_chars.len() && p_chars[p] == '*' {
            star_p = Some(p);
            p += 1;
            star_t = t;
        } else if let Some(sp) = star_p {
            p = sp + 1;
            star_t += 1;
            t = star_t;
        } else {
            return false;
        }
    }
    while p < p_chars.len() && p_chars[p] == '*' {
        p += 1;
    }
    p == p_chars.len()
}

fn apply_filtering_and_strip(
    mut export: ModuleExport,
    config: &ResolvedConfig,
) -> Option<ModuleExport> {
    let original_name = export.name.clone();
    if !is_name_allowed(&original_name, config) {
        return None;
    }
    let stripped = apply_prefix_strip(&original_name, config);
    if stripped != original_name {
        if export.link_name.is_none()
            && matches!(export.kind, ExportKind::Function | ExportKind::Global)
        {
            export.link_name = Some(original_name);
        }
        export.name = stripped;
    }
    Some(export)
}

fn is_name_allowed(name: &str, config: &ResolvedConfig) -> bool {
    let listed = |patterns: &[String]| patterns.iter().any(|pattern| matches_glob(pattern, name));
    !listed(&config.deny) && (config.allow.is_empty() || listed(&config.allow))
}

fn apply_prefix_strip(name: &str, config: &ResolvedConfig) -> String {
    let mut stripped = config.prefix_strip.iter().filter_map(|prefix| name.strip_prefix(prefix));
    stripped.find(|rest| !rest.is_empty()).unwrap_or(name).to_string()
}

fn resolve_header(config: &ResolvedConfig, base_dir: &Path, header: &Path) -> PathBuf {
    let candidate = config.resolve_path(base_dir, header);
    if candidate.is_file() {
        return candidate;
    }
    for include_path in &config.include_paths {
        let candidate = config.resolve_path(base_dir, include_path).join(header);
        if candidate.is_file() {
            return candidate;
        }
    }
    PathBuf::from(header)
}

fn include_literal(path: &Path) -> String {
    path.display().to_string().replace('\\', "\\\\").replace('"', "\\\"")
}

fn hash_inputs(config: &ResolvedConfig, base_dir: &Path) -> u64 {
    let mut input = format!("{}\n{:?}\n", config.name, config.standard);
    for path in &config.includes {
        let path = resolve_header(config, base_dir, path);
        input.push_str(&path.display().to_string());
        input.push('\n');
        if let Ok(contents) = std::fs::read_to_string(&path) {
            input.push_str(&contents);
        }
    }
    hash_source_text(&input)
}

fn is_target_entity(entity: &Entity<'_>, config: &ResolvedConfig) -> bool {
    let Some(location) = entity.get_location() else {
        return false;
    };
    let Some(file) = location.get_file_location().file else {
        return false;
    };
    let path = file.get_path();
    let file_name = path.file_name().and_then(|n| n.to_str()).unwrap_or("");

    let is_included = config.includes.iter().any(|inc| {
        let inc_name = inc.file_name().and_then(|n| n.to_str()).unwrap_or("");
        !inc_name.is_empty() && (file_name == inc_name || path.ends_with(inc))
    });
    is_included || !entity.is_in_system_header()
}

fn parse_macro_constant_tokens(tokens: &[clang::token::Token<'_>]) -> Option<(String, String)> {
    if tokens.is_empty() {
        return None;
    }

    if tokens.len() == 1 {
        let spelling = tokens[0].get_spelling();
        return parse_single_constant_literal(&spelling);
    }

    let text = tokens.iter().map(|t| t.get_spelling()).collect::<Vec<_>>().join(" ");

    let trimmed = text.trim();
    if trimmed.starts_with('(') && trimmed.ends_with(')') {
        let inner = trimmed[1..trimmed.len() - 1].trim();
        if let Some(res) = parse_single_constant_literal(inner) {
            return Some(res);
        }
    }

    if let Some(val) = eval_simple_c_int_expr(trimmed) {
        let ty = if val > (i32::MAX as i128) || val < (i32::MIN as i128) { "i64" } else { "i32" };
        return Some((ty.to_string(), val.to_string()));
    }

    None
}

fn parse_single_constant_literal(spelling: &str) -> Option<(String, String)> {
    let s = spelling.trim();
    if s.is_empty() {
        return None;
    }

    let quoted = |quote: char| s.starts_with(quote) && s.ends_with(quote) && s.len() >= 2;
    let kind = if quoted('"') {
        Some("str")
    } else if quoted('\'') {
        Some("char")
    } else {
        (s == "true" || s == "false").then_some("bool")
    };
    if let Some(kind) = kind {
        return Some((kind.to_string(), s.to_string()));
    }

    let is_float = (s.contains('.') || s.contains('e') || s.contains('E'))
        && !s.starts_with("0x")
        && !s.starts_with("0X");
    let is_f32 = s.ends_with(['f', 'F']);
    if is_float || is_f32 {
        let clean = s.trim_end_matches(['f', 'F']);
        if clean.parse::<f64>().is_ok() {
            let ty = if is_f32 { "f32" } else { "f64" };
            return Some((ty.to_string(), clean.to_string()));
        }
    }

    let (digits, is_unsigned, is_long) = parse_int_suffixes(s);
    if let Some(val) = parse_int_digits(&digits) {
        let ty = if is_long {
            if is_unsigned { "u64" } else { "i64" }
        } else if is_unsigned {
            "u32"
        } else if val > (i32::MAX as i128) || val < (i32::MIN as i128) {
            "i64"
        } else {
            "i32"
        };
        return Some((ty.to_string(), val.to_string()));
    }

    None
}

/// The literal without its `u`/`l` suffixes, and whether each was present.
fn parse_int_suffixes(s: &str) -> (String, bool, bool) {
    let mut lower = s.to_lowercase();
    let digits = lower.trim_end_matches(['u', 'l']).len();
    let suffix = lower.split_off(digits);
    (lower, suffix.contains('u'), suffix.contains('l'))
}

fn parse_int_digits(s: &str) -> Option<i128> {
    let s = s.trim();
    if s.starts_with("0x") || s.starts_with("0X") {
        i128::from_str_radix(&s[2..], 16).ok()
    } else if s.starts_with("0b") || s.starts_with("0B") {
        i128::from_str_radix(&s[2..], 2).ok()
    } else if s.starts_with('0') && s.len() > 1 && s.chars().all(|c| ('0'..='7').contains(&c)) {
        i128::from_str_radix(&s[1..], 8).ok()
    } else {
        s.parse::<i128>().ok()
    }
}

fn eval_simple_c_int_expr(expr: &str) -> Option<i128> {
    let tokens = tokenize_simple_expr(expr)?;
    let mut pos = 0;
    let val = parse_binary_expr(&tokens, &mut pos, 0)?;
    (pos == tokens.len()).then_some(val)
}

#[derive(Debug, PartialEq, Eq)]
enum ExprTok {
    Num(i128),
    Op(&'static str),
    LParen,
    RParen,
}

/// Binary operators, loosest binding first.
const PRECEDENCE: [&[&str]; 6] =
    [&["|"], &["^"], &["&"], &["<<", ">>"], &["+", "-"], &["*", "/", "%"]];

fn tokenize_simple_expr(s: &str) -> Option<Vec<ExprTok>> {
    let mut tokens = Vec::new();
    let mut rest = s.trim_start();
    while let Some(c) = rest.chars().next() {
        let operator = ["<<", ">>", "+", "-", "*", "/", "%", "|", "&", "^", "~"]
            .into_iter()
            .find(|op| rest.starts_with(op));
        let len = if let Some(op) = operator {
            tokens.push(ExprTok::Op(op));
            op.len()
        } else if c == '(' || c == ')' {
            tokens.push(if c == '(' { ExprTok::LParen } else { ExprTok::RParen });
            1
        } else if c.is_ascii_digit() {
            let len =
                rest.find(|c: char| !c.is_ascii_alphanumeric() && c != '_').unwrap_or(rest.len());
            tokens.push(ExprTok::Num(parse_int_digits(&parse_int_suffixes(&rest[..len]).0)?));
            len
        } else {
            return None;
        };
        rest = rest[len..].trim_start();
    }
    Some(tokens)
}

fn parse_binary_expr(tokens: &[ExprTok], pos: &mut usize, level: usize) -> Option<i128> {
    let Some(operators) = PRECEDENCE.get(level) else {
        return parse_unary_expr(tokens, pos);
    };
    let mut left = parse_binary_expr(tokens, pos, level + 1)?;
    while let Some(&ExprTok::Op(op)) = tokens.get(*pos)
        && operators.contains(&op)
    {
        *pos += 1;
        let right = parse_binary_expr(tokens, pos, level + 1)?;
        left = match op {
            "|" => left | right,
            "^" => left ^ right,
            "&" => left & right,
            "<<" => left.checked_shl(right as u32)?,
            ">>" => left.checked_shr(right as u32)?,
            "+" => left.checked_add(right)?,
            "-" => left.checked_sub(right)?,
            "*" => left.checked_mul(right)?,
            "/" => left.checked_div(right)?,
            _ => left.checked_rem(right)?,
        };
    }
    Some(left)
}

fn parse_unary_expr(tokens: &[ExprTok], pos: &mut usize) -> Option<i128> {
    let token = tokens.get(*pos)?;
    *pos += 1;
    match token {
        ExprTok::Op("+") => parse_unary_expr(tokens, pos),
        ExprTok::Op("-") => parse_unary_expr(tokens, pos)?.checked_neg(),
        ExprTok::Op("~") => Some(!parse_unary_expr(tokens, pos)?),
        ExprTok::LParen => {
            let val = parse_binary_expr(tokens, pos, 0)?;
            (tokens.get(*pos) == Some(&ExprTok::RParen)).then(|| {
                *pos += 1;
                val
            })
        }
        ExprTok::Num(n) => Some(*n),
        _ => None,
    }
}

/// `$CC`, else the platform's C compiler: Windows has no `cc`, and LLVM
/// (clang) is already required there.
fn c_compiler() -> std::ffi::OsString {
    std::env::var_os("CC").unwrap_or_else(|| if cfg!(windows) { "clang" } else { "cc" }.into())
}

/// What makes `compiler` compile for `target`. Clang takes `--target`; any
/// other compiler has one target of its own, so it has to be the right one.
fn stub_target_flag(compiler: &OsStr, target: &str) -> Result<Option<String>, ExtractError> {
    let ask = |question: &str| {
        let output =
            std::process::Command::new(compiler).arg(question).output().map_err(|err| {
                ExtractError::Unsupported(format!(
                    "failed to run {} for stubs: {err}",
                    compiler.to_string_lossy()
                ))
            })?;
        Ok(String::from_utf8_lossy(&output.stdout).trim().to_string())
    };
    if ask("--version")?.contains("clang") {
        return Ok(Some(format!("--target={target}")));
    }
    let own = ask("-dumpmachine")?;
    if same_platform(&own, target) {
        return Ok(None);
    }
    Err(ExtractError::Unsupported(format!(
        "the C compiler '{}' compiles for '{own}', not for '{target}': set CC to clang or to a compiler for that target",
        compiler.to_string_lossy()
    )))
}

/// Whether two target triples name the same architecture, system and C
/// environment (`gnu`, `gnux32`, `musl`, `gnueabihf`, ...). GCC spells them
/// differently: `x86_64-linux-gnu` or `x86_64-redhat-linux` for
/// `x86_64-unknown-linux-gnu`.
fn same_platform(left: &str, right: &str) -> bool {
    let platform = |triple: &str| {
        // From the right, since a vendor may be spelled like a system.
        let system = triple.rsplit('-').find_map(|part| {
            ["linux", "darwin", "windows", "mingw"]
                .into_iter()
                .find(|system| part.starts_with(system))
        });
        let last = triple.rsplit('-').next().unwrap_or_default();
        // The system comes last when the triple leaves out the environment.
        let environment =
            if system.is_some_and(|system| last.starts_with(system)) { "gnu" } else { last };
        (
            triple.split('-').next().map(str::to_string),
            system.map(|system| if system == "mingw" { "windows" } else { system }),
            environment.to_string(),
        )
    };
    let (left, right) = (platform(left), platform(right));
    left.1.is_some() && left == right
}

fn query_compiler_include_paths() -> Vec<PathBuf> {
    let null_device = if cfg!(windows) { "NUL" } else { "/dev/null" };
    let Ok(output) = std::process::Command::new(c_compiler())
        .args(["-E", "-Wp,-v", "-xc", null_device])
        .output()
    else {
        return Vec::new();
    };
    let stderr = String::from_utf8_lossy(&output.stderr);
    let listed = stderr
        .lines()
        .skip_while(|line| !line.contains("#include <...> search starts here:"))
        .skip(1)
        .take_while(|line| !line.contains("End of search list."));
    let mut paths = Vec::new();
    for path in listed.map(|line| PathBuf::from(line.trim())) {
        if path.is_dir() && !paths.contains(&path) {
            paths.push(path);
        }
    }
    paths
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::SourcemapConfig;

    #[test]
    fn a_compiler_with_one_target_serves_only_that_platform() {
        let host = "x86_64-unknown-linux-gnu";
        for own in ["x86_64-linux-gnu", "x86_64-pc-linux-gnu", "x86_64-redhat-linux"] {
            assert!(same_platform(own, host), "{own}");
        }
        assert!(same_platform("x86_64-w64-mingw32", "x86_64-pc-windows-gnu"));
        assert!(!same_platform("x86_64-linux-gnu", "x86_64-linux-windows-gnu"));
        for own in [
            "aarch64-linux-gnu",
            "x86_64-linux-gnux32",
            "x86_64-linux-musl",
            "x86_64-w64-mingw32",
            "",
        ] {
            assert!(!same_platform(own, host), "{own}");
        }
    }

    fn build_header(name: &str, header: &str, extra_config: &str) -> ModuleArtifact {
        let nanos =
            std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).unwrap().as_nanos();
        let dir = std::env::temp_dir().join(format!("agsm-{name}-{}-{nanos}", std::process::id()));
        // `create_dir` fails on an existing path, so a pre-planted directory is never reused.
        std::fs::create_dir(&dir).unwrap();
        std::fs::write(dir.join(format!("{name}.h")), header).unwrap();
        let source = format!(
            "name = \"{name}\"\nincludes = [\"{name}.h\"]\ninclude_paths = [\".\"]\n{extra_config}"
        );
        let config = SourcemapConfig::parse(&source).unwrap().resolve_target(None).unwrap().config;
        let artifact = build_artifact(&config, &dir, None);
        let _ = std::fs::remove_dir_all(&dir);
        artifact.unwrap_or_else(|error| panic!("{error}"))
    }

    fn function_link_name<'a>(artifact: &'a ModuleArtifact, name: &str) -> Option<&'a str> {
        let mut matches = artifact
            .exports
            .iter()
            .filter(|export| export.kind == ExportKind::Function && export.name == name);
        let found = matches.next()?;
        assert!(matches.next().is_none(), "`{name}` exported more than once");
        found.link_name.as_deref()
    }

    #[test]
    fn inline_function_stubs_follow_real_header_shapes() {
        // `repro_hidden` takes a function pointer, which the stub writer cannot spell;
        // the build only succeeds if `deny` keeps its stub out.
        let artifact = build_header(
            "repro",
            r#"
static inline int repro_add(int a, int b);
static inline int repro_add(int a, int b) { return a + b; }
static inline int repro_log(const char* fmt, ...) { (void)fmt; return 0; }
static inline void repro_log_complex(double _Complex value, ...) { (void)value; }
int repro_denied_complex(double _Complex value);
static inline int repro_hidden(int (*f)(int)) { return f(0); }
static inline void repro_free(void* p) { (void)p; }
#define repro_free(p) (repro_free)((p), 0)
"#,
            "deny = [\"repro_hidden\", \"repro_denied_*\"]\n",
        );
        assert!(artifact.code_artifacts.has_static_library);
        assert_eq!(function_link_name(&artifact, "repro_add"), Some("__silver_stub_repro_add"));
        assert_eq!(function_link_name(&artifact, "repro_free"), Some("__silver_stub_repro_free"));
        assert_eq!(function_link_name(&artifact, "repro_log"), None);
        assert_eq!(function_link_name(&artifact, "repro_hidden"), None);
        assert_eq!(function_link_name(&artifact, "repro_log_complex"), None);
        assert_eq!(function_link_name(&artifact, "repro_denied_complex"), None);
    }

    #[test]
    fn only_a_raised_alignment_is_a_declared_one() {
        let artifact = build_header(
            "repro_align",
            r#"
struct Empty {};
struct Plain { char tag; long long id; };
struct Raised { char tag; int id; } __attribute__((aligned(16)));
struct RaisedEmpty {} __attribute__((aligned(32)));
struct Holder { char tag; struct Raised inner; };
"#,
            "",
        );
        for (name, align, declared) in [
            ("Empty", 1, None),
            ("Plain", 8, None),
            ("Raised", 16, Some(16)),
            ("RaisedEmpty", 32, Some(32)),
            ("Holder", 16, None),
        ] {
            let export = artifact.exports.iter().find(|export| export.name == name).unwrap();
            let layout = export.layout.unwrap();
            assert_eq!((layout.align, layout.declared_align), (Some(align), declared), "{name}");
        }
    }

    #[test]
    fn include_flags_keep_their_order() {
        let dirs =
            include_dirs("-I /first -O2 -I/second -isystem /third -frandom-seed=1 -I/fourth");
        assert_eq!(dirs, ["/first", "/second", "/third", "/fourth"].map(PathBuf::from));
    }

    #[test]
    fn allow_list_limits_inline_stubs() {
        let artifact = build_header(
            "repro_allow",
            r#"
static inline int keep_one(int a) { return a; }
static inline int skip_one(int (*f)(int)) { return f(0); }
"#,
            "allow = [\"keep_*\"]\n",
        );
        assert_eq!(function_link_name(&artifact, "keep_one"), Some("__silver_stub_keep_one"));
        assert_eq!(function_link_name(&artifact, "skip_one"), None);
    }
}
