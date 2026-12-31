//! Extensible serialization system and automatic ToJson/FromJson synthesis.
//!
//! Supports `#[serialize]` (defaulting to JSON, extensible to YAML, TOML, etc.)
//! and auto-synthesizes `ToJson` and `FromJson` implementations for structs
//! referenced in `@json(...)` or `@from_json(...)` when explicit implementations
//! are not present.

use crate::lexer;
use crate::parser::ast;
use crate::parser::visit::{Visit, walk_expression, walk_local};
use crate::source_map::SourceMap;
use rustc_hash::{FxHashMap, FxHashSet};

/// Checks the arguments of a `#[serialize(...)]` attribute. JSON is the only
/// backend that synthesizes anything yet.
pub fn check_serialize_attribute(attr: &ast::Attribute) -> Result<(), String> {
    for arg in &attr.args {
        let format = match arg {
            ast::AttributeArg::Identifier(id) => id.name.as_str(),
            ast::AttributeArg::Literal(ast::Literal::String(s)) => s.as_str(),
            _ => {
                return Err(
                    "serialize expects format identifiers or strings (e.g. json, yaml, toml)"
                        .to_string(),
                );
            }
        };
        if !matches!(format.to_ascii_lowercase().as_str(), "json" | "yaml" | "yml" | "toml") {
            return Err(format!(
                "unknown serialization format '{format}'; supported formats: json, yaml, toml"
            ));
        }
    }
    Ok(())
}

/// Render a type back to source text with generics (Vec<String>), matching
/// how the user wrote it, for use in synthesized code.
fn type_to_source(ty: &ast::Type) -> String {
    match ty.kind.as_ref() {
        ast::TypeKind::Named(named) => {
            let base = named.path.iter().map(|id| id.name.as_str()).collect::<Vec<_>>().join("::");
            if let Some(generics) = &named.generics {
                let args = generics.iter().map(type_to_source).collect::<Vec<_>>().join(", ");
                format!("{base}<{args}>")
            } else {
                base
            }
        }
        ast::TypeKind::Tuple(types) => {
            let args = types.iter().map(type_to_source).collect::<Vec<_>>().join(", ");
            format!("[{args}]")
        }
        _ => type_to_canonical_name(ty),
    }
}

/// Canonicalizes a type into a simple name string.
fn type_to_canonical_name(ty: &ast::Type) -> String {
    match ty.kind.as_ref() {
        ast::TypeKind::Primitive(p) => match p {
            ast::PrimitiveType::C32 | ast::PrimitiveType::C64 | ast::PrimitiveType::C80 => {
                "unknown".to_string()
            }
            _ => format!("{p:?}").to_lowercase(),
        },
        ast::TypeKind::Named(named) => {
            named.path.iter().map(|id| id.name.as_str()).collect::<Vec<_>>().join("::")
        }
        ast::TypeKind::Tuple(_) => "tuple".to_string(),
        _ => "other".to_string(),
    }
}

fn is_internal_stdlib_struct(name: &str) -> bool {
    name.starts_with("__Buf")
        || name.starts_with('_')
        || matches!(
            name,
            "JsonWriter"
                | "JsonReader"
                | "File"
                | "Arena"
                | "TaskRecord"
                | "Scanner"
                | "ByteStream"
                | "BufWriter"
                | "SplitIter"
                | "StringBytesIter"
                | "StringIntoIter"
                | "StringCharIter"
        )
}

/// Synthesize `ToJson` and `FromJson` implementations for structs that have
/// `#[serialize]` or are used with `@json` / `@from_json` when explicit implementations
/// do not already exist in the program.
pub fn synthesize_serialization_for_program(program: &mut ast::Program, sources: &SourceMap) {
    // 1. Collect all explicit trait impls for each struct
    let mut existing_impls: FxHashSet<(String, String)> = FxHashSet::default(); // (trait_name, struct_name)
    let mut structs: Vec<ast::StructItem> = Vec::new();
    let mut structs_with_attr: FxHashSet<String> = FxHashSet::default();

    for item in &program.items {
        match &item.kind {
            ast::ItemKind::Struct(s) => {
                structs.push(s.clone());
                for attr in &item.attributes {
                    if attr.name.name == "serialize" || attr.name.name == "serialise" {
                        structs_with_attr.insert(s.name.name.clone());
                    }
                }
            }
            ast::ItemKind::Impl(impl_item) => {
                if let Some(trait_ref) = &impl_item.trait_ref
                    && let Some(trait_id) = trait_ref.path.last()
                    && let ast::TypeKind::Named(named) = impl_item.self_type.kind.as_ref()
                    && let Some(self_id) = named.path.last()
                {
                    existing_impls.insert((trait_id.name.clone(), self_id.name.clone()));
                }
            }
            _ => {}
        }
    }

    // 2. Scan program expressions for target struct types used with @json / @from_json
    let mut json_targets = JsonTargets::default();
    program.items.iter().for_each(|item| match &item.kind {
        ast::ItemKind::Function(_) | ast::ItemKind::Impl(_) => json_targets.item(item),
        _ => {}
    });
    let json_target_types = json_targets.targets;

    // 3. For each struct, synthesize missing ToJson / FromJson
    let mut synthesized_items = Vec::new();

    for s in &structs {
        // Only synthesize for non-generic structs
        if s.generics.is_some() {
            continue;
        }
        let struct_name = &s.name.name;
        if is_internal_stdlib_struct(struct_name) {
            continue;
        }

        if !structs_with_attr.contains(struct_name) && !json_target_types.contains(struct_name) {
            continue;
        }

        // `JsonDecode` lets containers (Vec<T>, Optional<T>) decode this
        // struct as an element type; `JsonDispose` lets a partial container
        // decode release it when the decode fails after it was stored.
        let generators: [(&str, ImplSource); 4] = [
            ("ToJson", to_json_source),
            ("FromJson", from_json_source),
            ("JsonDecode", json_decode_source),
            ("JsonDispose", json_dispose_source),
        ];
        for (trait_name, generate) in generators {
            let key = (trait_name.to_string(), struct_name.clone());
            if !existing_impls.contains(&key)
                && let Some(item) = parse_impl_snippet(sources, &generate(s))
            {
                synthesized_items.push(item);
                existing_impls.insert(key);
            }
        }
    }

    program.items.extend(synthesized_items);
}

/// Writes the source of one trait's impl for a struct.
type ImplSource = fn(&ast::StructItem) -> String;

/// The structs named by `@json` and `@from_json`.
#[derive(Default)]
struct JsonTargets {
    /// The declared types of the function's variables, for `@json(name)`.
    var_types: FxHashMap<String, String>,
    targets: FxHashSet<String>,
}

impl JsonTargets {
    fn declare(&mut self, name: &str, ty: &ast::Type) {
        let ty = type_to_canonical_name(ty);
        if !ty.is_empty() && ty != "other" && ty != "unknown" {
            self.var_types.insert(name.to_string(), ty);
        }
    }
}

impl<'ast> Visit<'ast> for JsonTargets {
    fn function(
        &mut self,
        _generics: Option<&'ast ast::Generics>,
        parameters: &'ast [ast::Parameter],
        _return_type: Option<&'ast ast::Type>,
        body: Option<&'ast ast::Block>,
    ) {
        self.var_types.clear();
        parameters.iter().for_each(|p| self.declare(&p.name.name, &p.param_type));
        if let Some(body) = body {
            self.block(body);
        }
    }

    fn local(&mut self, local: &'ast ast::LetStatement) {
        if let ast::PatternKind::Identifier(id) = &local.pattern.kind
            && let Some(ty) = &local.type_annotation
        {
            self.declare(&id.name, ty);
        }
        walk_local(self, local);
    }

    fn expression(&mut self, expr: &'ast ast::Expression) {
        if let ast::ExpressionKind::MacroCall { name, args } = expr.kind.as_ref()
            && let Some(ast::MacroArg::Expression(argument)) = args.first()
        {
            let target = match (name.name.as_str(), argument.kind.as_ref()) {
                ("json", ast::ExpressionKind::Identifier(id)) => {
                    self.var_types.get(&id.name).cloned()
                }
                ("json", ast::ExpressionKind::StructLiteral { path, .. }) => {
                    Some(path.iter().map(|id| id.name.as_str()).collect::<Vec<_>>().join("::"))
                }
                ("from_json", ast::ExpressionKind::TypeName(ty)) => {
                    Some(type_to_canonical_name(ty))
                }
                ("from_json", ast::ExpressionKind::Identifier(id)) => Some(id.name.clone()),
                _ => None,
            };
            self.targets.extend(target);
        }
        walk_expression(self, expr);
    }
}

fn emit_to_json_value(expr: &str, ty: &ast::Type, body: &mut String) {
    if let ast::TypeKind::Tuple(elem_types) = ty.kind.as_ref() {
        body.push_str("        out.begin_array();\n");
        for (i, elem_ty) in elem_types.iter().enumerate() {
            emit_to_json_value(&format!("{expr}[{i}]"), elem_ty, body);
        }
        body.push_str("        out.end_array();\n");
        return;
    }
    let call = match type_to_canonical_name(ty).as_str() {
        "i8" | "i16" | "i32" | "i64" => format!("out.write_i64((i64){expr})"),
        "i128" => format!("out.write_i128({expr})"),
        "u8" | "u16" | "u32" | "u64" => format!("out.write_u64((u64){expr})"),
        "u128" => format!("out.write_u128({expr})"),
        "f32" | "f64" => format!("out.write_f64((f64){expr})"),
        "bool" => format!("out.write_bool({expr})"),
        "str" => format!("out.write_string({expr})"),
        "String" => format!("out.write_string((str){expr}.data)"),
        _ => format!("{expr}.to_json(out)"),
    };
    body.push_str(&format!("        {call};\n"));
}

/// The JSON key of a field, or `None` for one tagged `-`.
fn json_key(field: &ast::Field) -> Option<&str> {
    let tag = field.tags.get("json").map_or(field.name.name.as_str(), String::as_str);
    let key = tag.split(',').next().unwrap_or(tag).trim();
    (key != "-").then_some(key)
}

fn to_json_source(s: &ast::StructItem) -> String {
    let name = &s.name.name;
    let mut body = format!(
        "impl ToJson for {name} {{\n    void to_json({name}* self, JsonWriter* out) {{\n        out.begin_object();\n"
    );
    for field in &s.fields {
        if let Some(key) = json_key(field) {
            body.push_str(&format!("        out.field(\"{key}\");\n"));
            emit_to_json_value(
                &format!("(*self).{}", field.name.name),
                &field.field_type,
                &mut body,
            );
        }
    }
    body.push_str("        out.end_object();\n    }\n}\n");
    body
}

fn json_decode_source(s: &ast::StructItem) -> String {
    let name = &s.name.name;
    format!(
        "impl JsonDecode for {name} {{\n    Result<{name}, JsonError> json_decode(*self, JsonReader* input) {{\n        \
         return {name}.from_json(input);\n    }}\n}}\n"
    )
}

fn emit_json_dispose_value(expr: &str, ty: &ast::Type, body: &mut String) {
    if let ast::TypeKind::Tuple(elem_types) = ty.kind.as_ref() {
        for (i, elem_ty) in elem_types.iter().enumerate() {
            emit_json_dispose_value(&format!("{expr}[{i}]"), elem_ty, body);
        }
    } else {
        body.push_str(&format!("        {expr}.dispose();\n"));
    }
}

fn json_dispose_source(s: &ast::StructItem) -> String {
    let mut body = format!("impl JsonDispose for {} {{\n    void dispose(*self) {{\n", s.name.name);
    for field in &s.fields {
        emit_json_dispose_value(
            &format!("(*self).{}", field.name.name),
            &field.field_type,
            &mut body,
        );
    }
    body.push_str("    }\n}\n");
    body
}

/// The source of a `from_json` body being written.
struct Decoder<'a> {
    name: &'a str,
    body: String,
}

impl Decoder<'_> {
    fn line(&mut self, indent: usize, text: &str) {
        self.body.push_str(&format!("{:indent$}{text}\n", ""));
    }

    /// Returns the decode error when `condition` holds.
    fn guard(&mut self, indent: usize, condition: &str) {
        let name = self.name;
        self.line(indent, &format!("if ({condition}) {{"));
        self.line(indent + 4, "JsonError err = JsonError.at_index(input.index);");
        self.line(indent + 4, &format!("return Result<{name}, JsonError>.Err(move err);"));
        self.line(indent, "}");
    }

    /// Reads one value of type `ty` into `target`, through the locals named
    /// `value`, or `element` and `result` for a type with a `JsonDecode` impl.
    fn value(&mut self, ty: &ast::Type, target: &str, [value, element, result]: [&str; 3]) {
        let canonical = type_to_canonical_name(ty);
        // (type read, zero, call that reads it, whether the target needs a cast)
        let scalar = match canonical.as_str() {
            "i8" => Some(("i64", "0", "read_signed(8, ", true)),
            "i16" => Some(("i64", "0", "read_signed(16, ", true)),
            "i32" => Some(("i64", "0", "read_signed(32, ", true)),
            "i64" => Some(("i64", "0", "read_i64(", false)),
            "i128" => Some(("i128", "(i128)0", "read_i128(", false)),
            "u8" => Some(("u64", "0", "read_unsigned(8, ", true)),
            "u16" => Some(("u64", "0", "read_unsigned(16, ", true)),
            "u32" => Some(("u64", "0", "read_unsigned(32, ", true)),
            "u64" => Some(("u64", "0", "read_u64(", false)),
            "u128" => Some(("u128", "(u128)0", "read_u128(", false)),
            "f32" => Some(("f32", "0.0", "read_f32(", false)),
            "f64" => Some(("f64", "0.0", "read_f64(", false)),
            "bool" => Some(("bool", "false", "read_bool(", false)),
            _ => None,
        };
        if let Some((read, zero, read_call, cast)) = scalar {
            self.line(16, &format!("{read} {value} = {zero};"));
            self.guard(16, &format!("!input.{read_call}&{value})"));
            let cast = if cast { format!("({canonical})") } else { String::new() };
            self.line(16, &format!("{target} = {cast}{value};"));
        } else if canonical == "str" || canonical == "String" {
            self.line(16, &format!("String {value} = input.read_string();"));
            self.guard(16, "input.failed");
            if canonical == "str" {
                self.line(16, &format!("{target} = (str){value}.data;"));
                self.line(16, &format!("{value}.data = (u8*)0;"));
            } else {
                self.line(16, &format!("{target} = move {value};"));
            }
        } else {
            // Vec<T>, Optional<T>, nested structs, or user types with a
            // JsonDecode impl. Decode through a zero-init receiver, then move
            // the value so partial failures never leave dangling values.
            let source = type_to_source(ty);
            self.line(16, &format!("{source} {element};"));
            self.line(
                16,
                &format!("Result<{source}, JsonError> {result} = {element}.json_decode(input);"),
            );
            self.guard(16, &format!("{result}.is_err()"));
            self.line(16, &format!("{target} = {result}.unwrap();"));
        }
    }

    fn field(&mut self, field: &ast::Field) {
        let target = format!("result.{}", field.name.name);
        let ast::TypeKind::Tuple(elem_types) = field.field_type.kind.as_ref() else {
            return self.value(&field.field_type, &target, ["val", "elem", "elem_res"]);
        };
        self.guard(16, "!input.begin_array()");
        for (i, elem_ty) in elem_types.iter().enumerate() {
            if i > 0 {
                self.guard(16, "!input.comma()");
            }
            let names = [format!("t_val_{i}"), format!("t_elem_{i}"), format!("t_res_{i}")];
            self.value(elem_ty, &format!("{target}[{i}]"), names.each_ref().map(String::as_str));
        }
        self.guard(16, "!input.end_array()");
    }
}

fn from_json_source(s: &ast::StructItem) -> String {
    let name = &s.name.name;
    let mut out = Decoder {
        name,
        body: format!(
            "impl FromJson for {name} {{\n    Result<{name}, JsonError> from_json(JsonReader* input) {{\n"
        ),
    };
    out.guard(8, "!input.begin_object()");
    out.line(8, &format!("{name} result;"));
    if !s.fields.is_empty() {
        out.line(8, "while (true) {");
        out.line(12, "if (input.at_object_end()) { break; }");
        out.line(12, "String key = input.read_string();");
        out.line(12, "if (input.failed) { break; }");
        out.guard(12, "!input.expect((u8)58)");
        let mut else_prefix = "";
        for field in &s.fields {
            if let Some(key) = json_key(field) {
                out.line(12, &format!("{else_prefix}if (key.equals(\"{key}\")) {{"));
                out.field(field);
                out.line(12, "}");
                else_prefix = "else ";
            }
        }
        out.line(12, "else {");
        out.guard(16, "!input.skip_value()");
        out.line(12, "}");
        out.line(12, "if (input.at_object_end()) { break; }");
        out.guard(12, "!input.comma()");
        out.guard(12, "input.at_object_end()");
        out.line(8, "}");
    }
    out.line(8, "if (!input.end_object()) {");
    out.line(12, "JsonError err = JsonError.at_index(input.index);");
    out.line(12, "return Err(move err);");
    out.line(8, "}");
    out.line(8, "return Ok(move result);");
    out.body.push_str("    }\n}\n");
    out.body
}

fn parse_impl_snippet(sources: &SourceMap, source: &str) -> Option<ast::Item> {
    let file_id = sources.register("<synthetic:serialize>", source);
    let tokens = lexer::lex_with_source(source, file_id).ok()?;
    let program = crate::parser::parse_tokens(tokens).ok()?;
    program.items.into_iter().next()
}
