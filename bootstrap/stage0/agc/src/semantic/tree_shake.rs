//! AST-level Dead Code Elimination (Tree-Shaking).
//!
//! Analyzes reachability starting from program entry points (`main`, runtime hooks,
//! user source file items, volatile/export attributes) and prunes unreferenced
//! standalone functions and method bodies inlined from imported modules before
//! monomorphization and LLVM codegen.

use crate::parser::ast::*;
use crate::parser::visit::{
    Visit, walk_expression, walk_function, walk_item, walk_statement, walk_type,
};
use crate::semantic::monomorph::MonomorphRequest;
use crate::source_map::SourceMap;
use rustc_hash::FxHashSet as HashSet;

/// Prune unreferenced standalone functions and impl methods from `program`.
///
/// Returns the number of items/methods eliminated.
pub fn eliminate_dead_ast_items(
    program: &mut Program,
    sources: &SourceMap,
    root_file_id: Option<u32>,
    is_module: bool,
    monomorphs: &[MonomorphRequest],
) -> usize {
    let mut collector = NameCollector::new();

    // 1. Mark roots and seed initial referenced names.
    let mut live_function_indices: HashSet<usize> = HashSet::default();

    for req in monomorphs {
        match req {
            MonomorphRequest::Function { source, .. } => {
                collector.names.insert(source.name.name.clone());
                collector.function_item(source);
            }
            MonomorphRequest::ImplMethod { impl_item, method, .. } => {
                collector.names.insert(method.name.name.clone());
                if let Some(owner) = base_type_name(&impl_item.self_type) {
                    collector.names.insert(owner);
                }
                collector.method(method);
            }
        }
    }

    let mut walked_impl_methods: HashSet<(usize, usize)> = HashSet::default();
    let mut walked_types: HashSet<usize> = HashSet::default();

    for (idx, item) in program.items.iter().enumerate() {
        if is_root_item(sources, item, root_file_id, is_module) {
            collector.item(item);
            if let ItemKind::Function(_) = &item.kind {
                live_function_indices.insert(idx);
            } else {
                walked_types.insert(idx);
            }
        } else if let ItemKind::GlobalVariable(_) = &item.kind {
            collector.item(item);
        }
    }

    // 2. Iterative reachability fixpoint.
    loop {
        let prev_names_count = collector.names.len();
        let prev_funcs_count = live_function_indices.len();
        let prev_methods_count = walked_impl_methods.len();
        let prev_types_count = walked_types.len();

        for (item_idx, item) in program.items.iter().enumerate() {
            let declared = match &item.kind {
                ItemKind::Struct(s) => Some(&s.name),
                ItemKind::Enum(e) => Some(&e.name),
                ItemKind::TypeAlias(a) => Some(&a.name),
                ItemKind::Trait(t) => Some(&t.name),
                _ => None,
            };
            if let Some(name) = declared
                && collector.names.contains(&name.name)
                && walked_types.insert(item_idx)
            {
                collector.item(item);
            }
            match &item.kind {
                ItemKind::Function(f) => {
                    if collector.names.contains(&f.name.name)
                        && live_function_indices.insert(item_idx)
                    {
                        collector.function_item(f);
                    }
                }
                ItemKind::Impl(imp) => {
                    let owner = base_type_name(&imp.self_type);
                    let owner_live = owner.as_ref().is_some_and(|o| collector.names.contains(o))
                        || root_file_id.is_some_and(|id| sources.belongs_to(item.span.file, id));

                    if owner_live {
                        let is_generic = is_generic_impl(imp);
                        let of_trait = imp.trait_ref.is_some();
                        for (method_idx, member) in imp.items.iter().enumerate() {
                            if let ImplItemKind::Function(f) = member
                                && (is_generic
                                    || is_kept_method(sources, of_trait, f, root_file_id)
                                    || collector.names.contains(&f.name.name))
                                && walked_impl_methods.insert((item_idx, method_idx))
                            {
                                collector.method(f);
                            }
                            // A cast is kept with its owner: nothing names it.
                            if let ImplItemKind::Cast(cast) = member
                                && walked_impl_methods.insert((item_idx, method_idx))
                            {
                                walk_function(
                                    &mut collector,
                                    &cast.parameters,
                                    Some(&cast.target_type),
                                    Some(&cast.body),
                                );
                            }
                        }
                    }
                }
                _ => {}
            }
        }

        if collector.names.len() == prev_names_count
            && live_function_indices.len() == prev_funcs_count
            && walked_impl_methods.len() == prev_methods_count
            && walked_types.len() == prev_types_count
        {
            break;
        }
    }

    // 3. Prune unreferenced items.
    let mut pruned_count = 0usize;
    let mut retained_items = Vec::with_capacity(program.items.len());

    for (item_idx, mut item) in program.items.drain(..).enumerate() {
        let is_root = is_root_item(sources, &item, root_file_id, is_module);
        match &mut item.kind {
            ItemKind::Function(_) => {
                if is_root || live_function_indices.contains(&item_idx) {
                    retained_items.push(item);
                } else {
                    pruned_count += 1;
                }
            }
            ItemKind::Impl(imp) => {
                let owner = base_type_name(&imp.self_type);
                let owner_live = owner.as_ref().is_some_and(|o| collector.names.contains(o))
                    || root_file_id.is_some_and(|id| sources.belongs_to(item.span.file, id));

                if !owner_live
                    && !root_file_id.is_some_and(|id| sources.belongs_to(item.span.file, id))
                {
                    pruned_count += imp.items.len().max(1);
                    continue;
                }

                if is_generic_impl(imp) {
                    retained_items.push(item);
                } else {
                    let original_count = imp.items.len();
                    let of_trait = imp.trait_ref.is_some();
                    imp.items.retain(|member| match member {
                        ImplItemKind::Function(f) => {
                            let keep = is_kept_method(sources, of_trait, f, root_file_id)
                                || collector.names.contains(&f.name.name);
                            if !keep {
                                pruned_count += 1;
                            }
                            keep
                        }
                        _ => true,
                    });

                    if !imp.items.is_empty() || imp.trait_ref.is_some() || original_count == 0 {
                        retained_items.push(item);
                    } else {
                        pruned_count += 1;
                    }
                }
            }
            _ => {
                // Structs, Enums, Traits, TypeAliases, Globals, Externs are preserved.
                retained_items.push(item);
            }
        }
    }

    program.items = retained_items;
    pruned_count
}

/// Methods that stay whether or not anything names them.
fn is_kept_method(
    sources: &SourceMap,
    of_trait: bool,
    method: &ImplFunction,
    root_file_id: Option<u32>,
) -> bool {
    method.name.name == "drop"
        || method.name.name.starts_with("__")
        || of_trait
        || has_keep_attribute(&method.attributes)
        || root_file_id.is_some_and(|id| sources.belongs_to(method.name.span.file, id))
}

fn has_keep_attribute(attributes: &[Attribute]) -> bool {
    attributes.iter().any(|attr| {
        attr.name.name == "volatile"
            || attr.name.name == "link_name"
            || attr.name.name == "export"
            || attr.name.name == "test"
            || attr.name.name == "used"
    })
}

fn is_root_item(
    sources: &SourceMap,
    item: &Item,
    root_file_id: Option<u32>,
    is_module: bool,
) -> bool {
    if root_file_id.is_some_and(|id| sources.belongs_to(item.span.file, id)) {
        return true;
    }
    if has_keep_attribute(&item.attributes) {
        return true;
    }
    if is_module && item.visibility == Visibility::Public {
        return true;
    }

    match &item.kind {
        ItemKind::Function(f) => is_root_function_name(&f.name.name),
        ItemKind::GlobalVariable(g) => is_root_function_name(&g.name.name),
        ItemKind::ExternFunction(_) | ItemKind::ExternVariable(_) | ItemKind::ExternBlock(_) => {
            true
        }
        _ => false,
    }
}

fn is_root_function_name(name: &str) -> bool {
    name == "main"
        || name == "_start"
        || name.starts_with("__")
        || matches!(
            name,
            "memset"
                | "memcpy"
                | "memmove"
                | "strlen"
                | "strcmp"
                | "abort"
                | "malloc"
                | "calloc"
                | "free"
                | "realloc"
                | "realloc_bytes"
                | "hash_bytes"
                | "hash_str"
                | "mem_alloc_raw_impl"
        )
}

pub fn is_generic_impl(imp: &ImplItem) -> bool {
    if imp.generics.is_some() {
        return true;
    }
    is_generic_type(&imp.self_type)
}

pub fn is_generic_type(ty: &Type) -> bool {
    match ty.kind.as_ref() {
        TypeKind::Named(n) => n.generics.is_some(),
        TypeKind::Generic(_) => true,
        TypeKind::Optional(_) => true,
        TypeKind::Pointer(p) => is_generic_type(&p.inner),
        TypeKind::Reference(r) => is_generic_type(&r.inner),
        TypeKind::Slice(s) => is_generic_type(&s.element_type),
        _ => false,
    }
}

pub fn base_type_name(ty: &Type) -> Option<String> {
    match ty.kind.as_ref() {
        TypeKind::Named(n) => n.path.last().map(|id| id.name.clone()),
        TypeKind::Generic(g) => Some(g.name.name.clone()),
        TypeKind::Pointer(p) => base_type_name(&p.inner),
        TypeKind::Reference(r) => base_type_name(&r.inner),
        // An array is named only through its element type, so its impl
        // stays live with that type, as `walk_type` records it.
        TypeKind::Array(a) => base_type_name(&a.element_type),
        TypeKind::Optional(_) => Some("Optional".to_string()),
        TypeKind::Slice(_) => Some("Slice".to_string()),
        TypeKind::Primitive(p) => Some(format!("{p:?}").to_lowercase()),
        _ => None,
    }
}

/// Every name the live code could reach an item by.
struct NameCollector {
    names: HashSet<String>,
}

impl NameCollector {
    fn new() -> Self {
        let mut collector = Self { names: HashSet::default() };
        collector.add_all(&["main", "_start", "drop"]);
        collector
    }

    fn add(&mut self, name: &str) {
        if !self.names.contains(name) {
            self.names.insert(name.to_string());
        }
    }

    fn add_all(&mut self, names: &[&str]) {
        names.iter().for_each(|name| self.add(name));
    }

    fn add_path(&mut self, path: &[Identifier]) {
        path.iter().for_each(|id| self.add(&id.name));
    }

    fn function_item(&mut self, func: &FunctionItem) {
        self.add(&func.name.name);
        walk_function(self, &func.parameters, func.return_type.as_ref(), Some(&func.body));
    }

    fn method(&mut self, func: &ImplFunction) {
        self.add(&func.name.name);
        walk_function(self, &func.parameters, func.return_type.as_ref(), Some(&func.body));
    }

    fn pattern(&mut self, pattern: &Pattern) {
        match &pattern.kind {
            PatternKind::Identifier(id) | PatternKind::Move(id) => self.add(&id.name),
            PatternKind::Tuple(items) => items.iter().for_each(|item| self.pattern(item)),
            PatternKind::Struct { path, fields } => {
                self.add_path(path);
                fields
                    .iter()
                    .filter_map(|field| field.pattern.as_ref())
                    .for_each(|p| self.pattern(p));
            }
            PatternKind::Enum { path, variant, data } => {
                self.add_path(path);
                self.add(&variant.name);
                if let Some(data) = data {
                    self.pattern(data);
                }
            }
            // A string pattern may compare through a type's `__eq(&self, str)`.
            PatternKind::Literal(Literal::String(_)) => self.add("__eq"),
            PatternKind::Literal(_)
            | PatternKind::Wildcard
            | PatternKind::NegativeInteger(_)
            | PatternKind::Nan
            | PatternKind::Inf { .. }
            | PatternKind::Range { .. } => {}
        }
    }
}

/// The methods an operator may call, or the type of the value it builds.
fn binary_operator_methods(operator: &BinaryOperator) -> &'static [&'static str] {
    use BinaryOperator as Op;
    match operator {
        Op::Add | Op::AddAssign => &["__add"],
        Op::Subtract | Op::SubtractAssign => &["__sub"],
        Op::Multiply | Op::MultiplyAssign => &["__mul"],
        Op::Divide | Op::DivideAssign => &["__div"],
        Op::Modulo | Op::ModuloAssign => &["__mod", "__rem"],
        Op::Equal => &["__eq"],
        Op::NotEqual => &["__ne"],
        Op::Less => &["__lt"],
        Op::LessEqual => &["__le"],
        Op::Greater => &["__gt"],
        Op::GreaterEqual => &["__ge"],
        Op::BitwiseAnd | Op::BitwiseAndAssign => &["__bitand"],
        Op::BitwiseOr | Op::BitwiseOrAssign => &["__bitor"],
        Op::BitwiseXor | Op::BitwiseXorAssign => &["__bitxor"],
        Op::LeftShift | Op::LeftShiftAssign => &["__shl"],
        Op::RightShift | Op::RightShiftAssign => &["__shr"],
        Op::Range => &["Range"],
        Op::RangeInclusive => &["RangeInclusive"],
        _ => &[],
    }
}

/// The items a builtin macro's expansion in codegen reaches.
fn builtin_macro_uses(name: &str) -> &'static [&'static str] {
    match name {
        "print" | "println" | "eprint" | "eprintln" | "format" => &[
            "write_str",
            "write_i64",
            "write_u64",
            "write_f64",
            "write_bool",
            "write_u8",
            "write_char",
            "write_i128",
            "write_u128",
            "write_ptr",
            "flush",
            "Stdout",
            "Stderr",
            "BufWriter",
            "stdout",
            "stderr",
            "STDOUT",
            "STDERR",
            "__promote_in_memory",
        ],
        "vec" => &["Vec", "new", "push"],
        "json" => &["JsonWriter", "new", "write_raw", "to_json", "finish"],
        "from_json" => &["JsonReader", "new", "from_json", "JsonError"],
        _ => &[],
    }
}

impl<'ast> Visit<'ast> for NameCollector {
    fn item(&mut self, item: &'ast Item) {
        match &item.kind {
            ItemKind::Function(f) => self.function_item(f),
            ItemKind::GlobalVariable(_) => walk_item(self, item),
            ItemKind::Struct(s) => {
                self.add(&s.name.name);
                walk_item(self, item);
            }
            ItemKind::Enum(e) => {
                self.add(&e.name.name);
                e.variants.iter().for_each(|variant| self.add(&variant.name.name));
                walk_item(self, item);
            }
            ItemKind::Impl(imp) => {
                self.ty(&imp.self_type);
                if let Some(trait_ref) = &imp.trait_ref {
                    self.add_path(&trait_ref.path);
                    trait_ref.generics.iter().flatten().for_each(|arg| self.ty(arg));
                }
                for member in &imp.items {
                    if let ImplItemKind::Function(f) = member {
                        self.method(f);
                    }
                }
            }
            ItemKind::Trait(t) => self.add(&t.name.name),
            ItemKind::TypeAlias(a) => {
                self.add(&a.name.name);
                self.ty(&a.type_def);
            }
            _ => {}
        }
    }

    fn statement(&mut self, statement: &'ast Statement) {
        walk_statement(self, statement);
        if let StatementKind::Let(local) = &statement.kind {
            self.pattern(&local.pattern);
        }
    }

    fn expression(&mut self, expr: &'ast Expression) {
        match expr.ty.numeric_cast.borrow().as_deref() {
            Some(NumericCast::Format) => self.add_all(builtin_macro_uses("format")),
            Some(NumericCast::Parse(name)) => self.add(name),
            _ => {}
        }
        match expr.kind.as_ref() {
            ExpressionKind::Identifier(id) => self.add(&id.name),
            ExpressionKind::Literal(literal) => self.add(match literal {
                Literal::Integer(_) => "i32",
                Literal::Float(_) => "f64",
                Literal::Complex(_, _) => "c64",
                Literal::String(_) => "str",
                Literal::Char(_) => "char",
                Literal::Bool(_) => "bool",
                Literal::Null => "null",
            }),
            ExpressionKind::Binary { operator, .. } => {
                self.add_all(binary_operator_methods(operator))
            }
            ExpressionKind::Unary { operator, .. } | ExpressionKind::Postfix { operator, .. } => {
                self.add_all(match operator {
                    UnaryOperator::Minus => &["__neg"],
                    UnaryOperator::Not => &["__not"],
                    UnaryOperator::BitwiseNot => &["__bitnot", "__bit_not"],
                    _ => &[],
                });
            }
            ExpressionKind::MethodCall { method, .. } => self.add(&method.name),
            ExpressionKind::FieldAccess { field, .. } => self.add(&field.name),
            ExpressionKind::Index { .. } => self.add_all(&["__index_get", "__index_set"]),
            ExpressionKind::Slice { .. } => self.add("__slice"),
            ExpressionKind::ForIn { .. } => self.add_all(&["__next", "next"]),
            ExpressionKind::Match { arms, .. } => {
                arms.iter().for_each(|arm| self.pattern(&arm.pattern))
            }
            ExpressionKind::StructLiteral { path, fields } => {
                self.add_path(path);
                fields.iter().for_each(|field| self.add(&field.name.name));
            }
            ExpressionKind::EnumVariant { path, variant, .. } => {
                self.add_path(path);
                self.add(&variant.name);
            }
            ExpressionKind::MacroCall { name, args } => {
                self.add(&name.name);
                self.add_all(builtin_macro_uses(&name.name));
                for arg in args {
                    match arg {
                        MacroArg::Expression(value) => self.expression(value),
                        MacroArg::Type(ty) => self.ty(ty),
                        MacroArg::Identifier(id) => self.add(&id.name),
                        _ => {}
                    }
                }
                return;
            }
            _ => {}
        }
        walk_expression(self, expr);
    }

    fn ty(&mut self, ty: &'ast Type) {
        match ty.kind.as_ref() {
            TypeKind::Value(value) => self.expression(value),
            TypeKind::Named(named) => self.add_path(&named.path),
            TypeKind::Generic(generic) => self.add(&generic.name.name),
            TypeKind::Optional(_) => self.add("Optional"),
            TypeKind::Slice(_) => self.add("Slice"),
            TypeKind::Primitive(p) => self.add(&format!("{p:?}").to_lowercase()),
            _ => {}
        }
        walk_type(self, ty);
    }
}
