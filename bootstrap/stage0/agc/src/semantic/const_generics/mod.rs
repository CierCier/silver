//! Resolve typed value arguments before ordinary symbol registration. Each
//! concrete declaration goes through the same checker and ownership passes
//! as a non-generic declaration. Type-only templates stay in monomorph.rs.
mod comptime;
mod eval;
pub(super) mod flow;
mod private;
mod resolve;
#[cfg(test)]
mod tests;

pub(crate) use comptime::fold_comptime;

use super::kernels::KERNEL_BODY_PREFIXES;
use super::typeck::TypeError;
use super::typeck::user_cast::cast_target;
use crate::diagnostics::messages::{self, const_generics as msg};
use crate::diagnostics::{INSTANCE_MARK, name_instance, readable};
use crate::lexer::Span;
use crate::module_artifact::{
    ExportKind, ModuleArtifact, ModuleExport, ast_type_from_canonical_key,
};
use crate::parser::ast::{self, *};
use crate::source_map::SourceMap;
use crate::types::{Type as Resolved, TypeContext};
use ast::{ExpressionKind as E, GenericParam as G, PrimitiveType as P, TypeKind as K};
use eval::Value;
use rustc_hash::{FxHashMap as Map, FxHashSet as Set};
use std::sync::Arc;

type Result<T> = std::result::Result<T, TypeError>;
fn error(span: Span, message: impl Into<String>) -> TypeError {
    TypeError { code: None, span, message: message.into() }
}
fn fail<T>(span: Span, message: impl Into<String>) -> Result<T> {
    Err(error(span, message))
}
fn key(t: &Type) -> String {
    Resolved::from_ast(t).canonical_key()
}
fn ty(kind: K, span: Span) -> Type {
    Type { kind: Box::new(kind), span }
}
fn primitive(p: P, s: Span) -> Type {
    ty(K::Primitive(p), s)
}
fn expr(kind: E, span: Span) -> Expression {
    Expression { kind: Box::new(kind), span, ty: Default::default(), methods: Default::default() }
}
fn named(name: &str, span: Span) -> Type {
    ty(
        K::Named(NamedType { path: vec![Identifier { name: name.into(), span }], generics: None }),
        span,
    )
}
fn bare(t: &Type) -> Option<&str> {
    match t.kind.as_ref() {
        K::Named(n) if n.path.len() == 1 && n.generics.is_none() => Some(&n.path[0].name),
        _ => None,
    }
}
fn params(g: &Option<Generics>) -> Vec<G> {
    g.iter().flat_map(|g| g.params.iter()).cloned().collect()
}
fn has_const(g: &Option<Generics>) -> bool {
    g.as_ref().is_some_and(|g| g.params.iter().any(|p| matches!(p, G::Const { .. })))
}

#[derive(Default, Clone)]
struct Env {
    types: Map<String, Type>,
    values: Map<String, Value>,
    locals: Map<String, Option<Type>>,
    declarations: Map<String, Span>,
    constants: Set<String>,
    escaped: Set<String>,
    /// Type parameters of an ordinary generic declaration. Stage0 lowers
    /// const arguments before type-only monomorphization binds them.
    open: Set<String>,
    diverges: bool,
    expansion: u32,
}

impl Env {
    /// Marks the type parameters of `generics` as not bound yet.
    fn open_types(&mut self, generics: Option<&Generics>) {
        self.open.extend(crate::semantic::typeck::TypeChecker::type_param_names(generics));
    }
}

#[derive(Clone)]
enum Arg {
    Type(Type),
    Value(Value),
}
impl Arg {
    fn key(&self) -> String {
        match self {
            Self::Type(t) => format!("T{}", key(t)),
            Self::Value(v) => format!("V{}", v.key()),
        }
    }
    fn display(&self) -> String {
        match self {
            Self::Type(t) => readable(&Resolved::from_ast(t).to_string()).into_owned(),
            Self::Value(v) => v.spelling(),
        }
    }
}
/// One argument of a call under inference.
#[derive(Clone)]
struct Actual {
    ty: Option<Type>,
    positional_len: Option<usize>,
    span: Span,
    /// A numeric literal converts to the type that other arguments give a
    /// parameter, so it is inferred last.
    literal: bool,
}
impl Actual {
    fn new(e: &Expression, ty: Option<Type>) -> Self {
        let number = match e.kind.as_ref() {
            E::Unary { operator: UnaryOperator::Minus, operand } => operand,
            _ => e,
        };
        Self {
            ty,
            positional_len: match e.kind.as_ref() {
                E::Initializer { items }
                    if items.iter().all(|i| matches!(i, InitializerItem::Positional(_))) =>
                {
                    Some(items.len())
                }
                _ => None,
            },
            span: e.span,
            literal: matches!(*number.kind, E::Literal(Literal::Integer(_) | Literal::Float(_))),
        }
    }
}
#[derive(Clone)]
struct Application {
    name: String,
    args: Vec<Arg>,
}
impl Application {
    /// The type as a source program writes it.
    fn spelling(&self) -> String {
        let args: Vec<_> = self.args.iter().map(Arg::display).collect();
        format!("{}<{}>", self.name, args.join(", "))
    }
}
struct Template {
    item: Item,
    explicit: usize,
}

#[derive(Default)]
pub struct Lowered {
    pub published: Published,
    /// Published templates that name a private template. A module build
    /// reports them; a program that is not published ignores them.
    pub private_uses: Vec<TypeError>,
    pub(crate) obligations: Vec<Obligation>,
    pub(crate) conditions: Vec<Condition>,
    pub(crate) reads: Set<(u32, usize)>,
    /// Type arguments of each const-specialized `#[safe]` struct, keyed by its
    /// specialized symbol name, so `send_check` still validates `T` after
    /// specialization erases the struct's generic parameter list.
    pub(crate) safe_type_args: Map<String, Vec<Resolved>>,
}

/// What an importer specializes a module's declarations from.
#[derive(Default)]
pub struct Published {
    /// Sources of the public templates.
    templates: Vec<String>,
    /// Symbol and spelling of each instance the program uses.
    instances: Vec<(String, String)>,
}

impl Published {
    /// The templates, and `type <symbol> = <spelling>;` for each instance that
    /// `exports` name: a symbol only hashes its arguments, so an importer could
    /// not specialize the type of an exported function or field from it.
    pub fn sources(mut self, exports: &[ModuleExport]) -> Vec<String> {
        let interface = format!("{exports:?}");
        self.instances.sort();
        let aliases = self
            .instances
            .into_iter()
            .filter(|(symbol, _)| interface.contains(symbol.as_str()))
            .map(|(symbol, spelling)| format!("type {symbol} = {spelling};"))
            .filter(|source| parses(source));
        self.templates.extend(aliases);
        self.templates
    }
}

/// Whether `source` is complete Silver syntax. Not every type prints as such.
fn parses(source: &str) -> bool {
    crate::parser::parse_source(source, 0).is_ok()
}

#[derive(Clone)]
pub(crate) struct Obligation {
    pub generics: Generics,
    pub mapping: Map<String, Resolved>,
    pub span: Span,
    /// Where a `Tensor` or kernel view names its element type. The mapped type
    /// must then be kernel data (`kernel.data`).
    pub kernel_element: Option<Span>,
}

/// The bounds a specialized impl keeps: it applies to `owner` only where
/// they hold. The obligation's span is that of the impl's self type.
pub(crate) struct Condition {
    pub owner: Resolved,
    pub obligation: Obligation,
    /// Why lowering the impl's body failed; the impl is then left out of
    /// the program. Reported only if the impl applies.
    pub error: Option<TypeError>,
    /// Bounds that lowering the impl's body required, as of a struct the body
    /// names. They hold only where the impl applies.
    pub obligations: Vec<Obligation>,
}

enum Added {
    Application(String),
    Symbol(String),
    Read((u32, usize)),
    /// An unconditioned use made this application's bounds unconditional.
    Unconditioned(String, Box<Obligation>),
}

enum GlobalVisibility {
    Public,
    PrivateFile(u32),
    PrivateModule(String),
}

impl GlobalVisibility {
    fn is_inaccessible_from(&self, sources: &SourceMap, usage_file: u32) -> bool {
        match self {
            Self::Public => false,
            Self::PrivateFile(decl_file) => sources.outside_file(*decl_file, usage_file),
            Self::PrivateModule(source_path) => {
                usage_file != 0
                    && sources.file(usage_file).is_none_or(|source| {
                        let base = source.path.split('#').next().unwrap_or(&source.path);
                        base != source_path
                    })
            }
        }
    }
}

struct GlobalDecl {
    item: GlobalVariableItem,
    visibility: GlobalVisibility,
}

/// A cast, as far as `T(value)` in an instance needs it for the type it gives.
struct DeclaredCast {
    /// The name of the target. None if it is a type parameter.
    target: Option<String>,
    /// Gives a `Result` instead of the target.
    can_fail: bool,
}

struct Engine {
    sources: Arc<SourceMap>,
    context: TypeContext,
    max_size: usize,
    globals: Map<String, GlobalDecl>,
    /// Completed values of immutable globals, so shared initializers are
    /// evaluated once per lowering run.
    global_values: std::cell::RefCell<Map<String, Value>>,
    pure: Map<String, Option<FunctionItem>>,
    function_types: Map<String, Option<Type>>,
    /// Declared return types of the overloads of each function, and of each
    /// method as `Owner::name`. `None` stands for `void`.
    returns: Map<String, Vec<Option<Type>>>,
    /// The known casts from each type.
    casts: Map<String, Vec<DeclaredCast>>,
    /// Source types of the instances that imported interfaces name.
    instances: Map<String, Type>,
    /// Type aliases, so a ternary compares an alias with its target.
    aliases: Map<String, Type>,
    /// Set while a conditioned impl is lowered: what it requires holds only
    /// where the impl applies.
    conditioned: bool,
    /// Bounds of applications first made by a conditioned impl. A later use
    /// outside it records them again.
    conditional_bounds: Map<String, Box<Obligation>>,
    fields: Map<String, Vec<Field>>,
    enums: Map<String, EnumItem>,
    shapes: Map<String, Vec<G>>,
    /// Struct/enum templates specialized by `const_generics` (including
    /// type-only generic data that embed const-generic types or kernel args).
    const_data_names: Set<String>,
    /// Function templates specialized by `const_generics` (including type-only
    /// generic functions whose signature or body instantiates a const template),
    /// keyed by declaration span so unrelated overloads of the same name stay ordinary.
    const_fn_spans: Set<Span>,
    data: Map<String, Item>,
    functions: Map<String, Vec<Template>>,
    /// Names of functions that need no specialization, so a call that no
    /// template accepts is left to ordinary overload resolution.
    ordinary_functions: Set<String>,
    type_names: Set<String>,
    methods: Map<(String, String), Vec<Item>>,
    implementations: Vec<Item>,
    applications: Map<String, Application>,
    emitted: Set<String>,
    /// Insertions since lowering began, so a rejected overload candidate can
    /// undo its own without copying the state it extends.
    added: Vec<Added>,
    pending: Vec<(Item, Env)>,
    /// Depth of struct instances whose fields are being resolved.
    nested_fields: usize,
    /// Writes in the lambda bodies being analyzed, each with the declaration
    /// its name resolved to, so a lambda's own locals are not captures.
    captured_writes: Option<Vec<(String, Option<Span>)>>,
    generation: u32,
    /// The id that replaced each (specialization tag, macro expansion id).
    retags: Map<(u32, u32), u32>,
    /// The (tag, id) pairs that `retags` handed out.
    retagged: Set<(u32, u32)>,
    lowered: Lowered,
    array_signatures: Set<(String, Vec<String>)>,
}

impl Engine {
    fn new(layout: crate::target::DataLayout, sources: Arc<SourceMap>) -> Self {
        let s = Span::default();
        let array = vec![
            G::Type(TypeParam {
                name: Identifier { name: "T".into(), span: s },
                bounds: vec![],
                default: None,
                span: s,
            }),
            G::Const { name: Identifier { name: "N".into(), span: s }, ty: primitive(P::I64, s) },
        ];
        Self {
            sources,
            context: TypeContext::new(layout),
            max_size: layout.max_object_size(),
            globals: Map::default(),
            global_values: Default::default(),
            pure: Map::default(),
            function_types: Map::default(),
            returns: Map::default(),
            casts: Map::default(),
            instances: Map::default(),
            aliases: Map::default(),
            conditioned: false,
            conditional_bounds: Map::default(),
            fields: Map::default(),
            enums: Map::default(),
            shapes: Map::from_iter([("Array".into(), array)]),
            const_data_names: Set::default(),
            const_fn_spans: Set::default(),
            data: Map::default(),
            functions: Map::default(),
            ordinary_functions: Set::default(),
            type_names: Set::default(),
            methods: Map::default(),
            implementations: vec![],
            applications: Map::default(),
            emitted: Set::default(),
            added: vec![],
            pending: vec![],
            nested_fields: 0,
            captured_writes: None,
            generation: 0,
            retags: Map::default(),
            retagged: Set::default(),
            lowered: Lowered::default(),
            array_signatures: Set::default(),
        }
    }
    /// Lowers `item`. An impl whose bounds fail is never instantiated, so
    /// what lowering its body requires or reports waits on its condition:
    /// false means the body failed and is left out of the program.
    fn lower_conditioned(&mut self, item: &mut Item, env: Env) -> Result<bool> {
        let Some(index) = self.condition_of(item) else {
            self.lower_item(item, env)?;
            return Ok(true);
        };
        let mark = self.mark();
        let start = self.lowered.obligations.len();
        let outer = std::mem::replace(&mut self.conditioned, true);
        let lowered = self.lower_item(item, env);
        self.conditioned = outer;
        if let Err(error) = lowered {
            self.rollback(mark);
            let condition = &mut self.lowered.conditions[index];
            condition.error.get_or_insert(error);
            return Ok(false);
        }
        let nested = self.lowered.obligations.split_off(start);
        self.lowered.conditions[index].obligations.extend(nested);
        Ok(true)
    }
    fn require_bounds(&mut self, generics: &Option<Generics>, env: &Env, span: Span) {
        if let Some(obligation) = self.bound_obligation(generics, env, span) {
            self.lowered.obligations.push(obligation);
        }
    }
    /// The condition of a specialized impl, if its bounds made it conditional.
    fn condition_of(&self, item: &Item) -> Option<usize> {
        let ItemKind::Impl(d) = &item.kind else {
            return None;
        };
        let owner = Resolved::from_ast(&d.self_type);
        self.lowered.conditions.iter().position(|condition| {
            condition.obligation.span == d.self_type.span && condition.owner == owner
        })
    }
    /// The bounds of `generics` under the types `env` binds, if it has any.
    fn bound_obligation(
        &mut self,
        generics: &Option<Generics>,
        env: &Env,
        span: Span,
    ) -> Option<Obligation> {
        let g = generics.as_ref()?;
        if g.where_clause.is_none()
            && !g.params.iter().any(|p| matches!(p, G::Type(t) if !t.bounds.is_empty()))
        {
            return None;
        }
        // The mapping carries only types, so `Accepts<i32[N]>` and
        // `where i32[N]{Gate}` need their values resolved here.
        let mut g = g.clone();
        let mut types = vec![];
        for p in &mut g.params {
            if let G::Type(t) = p {
                for b in &mut t.bounds {
                    types.extend(b.trait_ref.generics.iter_mut().flatten());
                }
            }
        }
        for w in g.where_clause.iter_mut().flat_map(|w| &mut w.predicates) {
            types.push(&mut w.bounded_type);
            for b in &mut w.bounds {
                types.extend(b.trait_ref.generics.iter_mut().flatten());
            }
        }
        for t in types {
            let mut resolved = t.clone();
            if self.resolve(&mut resolved, env).is_ok() {
                *t = resolved;
            }
        }
        Some(Obligation {
            generics: g,
            mapping: env.types.iter().map(|(n, t)| (n.clone(), Resolved::from_ast(t))).collect(),
            span,
            kernel_element: None,
        })
    }

    fn layout(&self, t: &Type) -> Option<usize> {
        if let K::Array(a) = t.kind.as_ref() {
            self.layout(&a.element_type)?.checked_mul(usize::try_from(a.size).ok()?)
        } else {
            self.context.layout_of(&Resolved::from_ast(t)).size
        }
    }
    fn register_shapes(&mut self, items: &[Item]) {
        for item in items {
            if let ItemKind::Impl(d) = &item.kind {
                for member in &d.items {
                    let ImplItemKind::Cast(cast) = member else { continue };
                    let operand = cast.parameters.first().map(|operand| &operand.param_type);
                    let operand = operand.filter(|ty| !ty.kind.is_self_named());
                    let operand = operand.unwrap_or(&d.self_type);
                    self.register_cast(operand, &cast.target_type, &d.self_type, &d.generics);
                }
            }
            match &item.kind {
                ItemKind::Struct(d) => {
                    self.shapes.insert(d.name.name.clone(), params(&d.generics));
                    self.fields.insert(d.name.name.clone(), d.fields.clone());
                }
                ItemKind::Enum(d) => {
                    self.shapes.insert(d.name.name.clone(), params(&d.generics));
                    self.enums.insert(d.name.name.clone(), d.clone());
                }
                ItemKind::GlobalVariable(g) => {
                    let visibility = if item.visibility == Visibility::Private {
                        GlobalVisibility::PrivateFile(item.span.file)
                    } else {
                        GlobalVisibility::Public
                    };
                    self.globals
                        .insert(g.name.name.clone(), GlobalDecl { item: g.clone(), visibility });
                }
                ItemKind::TypeAlias(a) => {
                    self.aliases.insert(a.name.name.clone(), a.type_def.clone());
                }
                ItemKind::Function(f) if !has_const(&f.generics) => {
                    if f.generics.is_none() && !f.is_variadic {
                        self.function_types
                            .entry(f.name.name.clone())
                            .and_modify(|t| *t = None)
                            .or_insert_with(|| {
                                Some(ty(
                                    K::Function(FunctionType {
                                        parameters: f
                                            .parameters
                                            .iter()
                                            .map(|p| p.param_type.clone())
                                            .collect(),
                                        return_type: Box::new(
                                            f.return_type
                                                .clone()
                                                .unwrap_or_else(|| primitive(P::Void, f.name.span)),
                                        ),
                                    }),
                                    f.name.span,
                                ))
                            });
                    }
                    self.declare_return(f.name.name.clone(), &f.generics, &f.return_type);
                    self.pure.entry(f.name.name.clone()).and_modify(|v| *v = None).or_insert_with(
                        || {
                            (f.generics.is_none()
                                && f.body.statements.iter().all(|s| {
                                    matches!(
                                        s.kind,
                                        StatementKind::Let(_) | StatementKind::Return(_)
                                    )
                                }))
                            .then(|| f.clone())
                        },
                    );
                }
                ItemKind::Impl(d) if d.generics.is_none() && bare(&d.self_type).is_some() => {
                    for member in &d.items {
                        if let ImplItemKind::Function(f) = member {
                            let name = format!("{}::{}", resolve::owner(&d.self_type), f.name.name);
                            self.declare_return(name, &f.generics, &f.return_type);
                        }
                    }
                }
                _ => {}
            }
        }
    }

    fn register_cast(
        &mut self,
        operand: &Type,
        result: &Type,
        own: &Type,
        generics: &Option<Generics>,
    ) {
        let result = Resolved::from_ast(result);
        let target = cast_target(&result);
        let can_fail = *target != result;
        let target = target.to_ast();
        let target = if target.kind.is_self_named() { own } else { &target };
        let is_param = params(generics).iter().any(|p| Some(resolve::parameter(p)) == bare(target));
        let target = (!is_param).then(|| resolve::owner(target));
        let casts = self.casts.entry(resolve::owner(operand)).or_default();
        casts.push(DeclaredCast { target, can_fail });
    }

    /// Whether the cast from `from` to `to` is known, and cannot fail.
    fn is_total_cast(&self, from: &Type, to: &Type) -> bool {
        let name = |ty: &Type| {
            let name = resolve::owner(ty);
            self.applications.get(&name).map_or(name, |application| application.name.clone())
        };
        let to = name(to);
        let casts = self.casts.get(&name(from)).into_iter().flatten();
        let mut fitting =
            casts.filter(|cast| cast.target.as_ref().is_none_or(|t| *t == to)).peekable();
        fitting.peek().is_some() && fitting.all(|cast| !cast.can_fail)
    }

    /// Records what ordinary function `name` returns, or `None` when that
    /// depends on its own type parameters, which only a call binds.
    fn declare_return(
        &mut self,
        name: String,
        generics: &Option<Generics>,
        declared: &Option<Type>,
    ) {
        let own = Env {
            open: params(generics).iter().map(|p| resolve::parameter(p).to_string()).collect(),
            ..Env::default()
        };
        let declared = declared.clone().filter(|t| !resolve::names_open(t, &own));
        self.returns.entry(name).or_default().push(declared);
    }

    /// Register exports, aliases, and folded constants from one compiled module.
    fn register_exports(&mut self, module: &ModuleArtifact) {
        for (export, is_internal) in module
            .exports
            .iter()
            .map(|export| (export, false))
            .chain(module.internal_exports.iter().map(|export| (export, true)))
        {
            if !is_internal {
                self.register_export(export);
                if export.kind == ExportKind::TypeAlias
                    && let Some(k) = &export.type_key
                    && let Ok(target) = ast_type_from_canonical_key(k)
                {
                    self.aliases.entry(export.name.clone()).or_insert(target);
                }
            }
            if let (Some(raw), Some(k)) = (&export.const_value, &export.type_key)
                && let (Ok(n), Ok(resolved)) =
                    (raw.parse::<i128>(), Resolved::from_canonical_key(k))
            {
                let span = Span::default();
                let initializer = match resolved {
                    Resolved::Primitive(P::Bool) => expr(E::Literal(Literal::Bool(n != 0)), span),
                    Resolved::Primitive(P::Char) => {
                        let Some(c) = u32::try_from(n).ok().and_then(char::from_u32) else {
                            continue;
                        };
                        expr(E::Literal(Literal::Char(c)), span)
                    }
                    _ => eval::integer(n, span),
                };
                let visibility = if is_internal {
                    GlobalVisibility::PrivateModule(module.source_path.clone())
                } else {
                    GlobalVisibility::Public
                };
                self.globals.insert(
                    export.name.clone(),
                    GlobalDecl {
                        item: GlobalVariableItem {
                            name: Identifier { name: export.name.clone(), span },
                            var_type: resolved.to_ast(),
                            initializer: Some(initializer),
                            is_mutable: false,
                            is_volatile: false,
                        },
                        visibility,
                    },
                );
            }
        }
    }

    /// Types that calls to and fields of imported declarations have.
    fn register_export(&mut self, export: &ModuleExport) {
        if !export.type_params.is_empty() {
            return;
        }
        let parse = |key: &str| ast_type_from_canonical_key(key).ok();
        match export.kind {
            ExportKind::Function => {
                let declared = parse(&export.signature).and_then(|t| match *t.kind {
                    K::Function(f) => Some(*f.return_type),
                    _ => None,
                });
                if let Some((owner, method)) = export.name.split_once("::")
                    && crate::mangling::is_cast_method(method)
                    && let (Some(operand), Some(result)) = (parse(owner), &declared)
                {
                    self.register_cast(&operand, result, &operand, &None);
                }
                self.declare_return(export.name.clone(), &None, &declared);
            }
            ExportKind::Struct => {
                let span = Span::default();
                let fields = export.fields.iter().filter_map(|field| {
                    Some(Field {
                        name: Identifier { name: field.name.clone(), span },
                        field_type: parse(&field.type_key)?,
                        visibility: Visibility::Public,
                        tags: Default::default(),
                        span,
                    })
                });
                self.fields.insert(export.name.clone(), fields.collect());
            }
            _ => {}
        }
    }

    /// Identifies type-only generic structs, enums, and functions that must be
    /// specialized by `const_generics` because they instantiate a const-generic
    /// type (or lowered kernel argument block) with an open type parameter.
    fn collect_const_dependents(&mut self, imported: &[Item], own: &[Item]) {
        use crate::parser::visit::{Visit, walk_expression, walk_item, walk_type};

        for (name, ps) in &self.shapes {
            if name != "Array" && ps.iter().any(|p| matches!(p, G::Const { .. })) {
                self.const_data_names.insert(name.clone());
            }
        }
        for item in imported.iter().chain(own.iter()) {
            if let ItemKind::Struct(d) = &item.kind
                && d.generics.is_some()
                && d.name.name.starts_with("__kernel_args_")
            {
                self.const_data_names.insert(d.name.name.clone());
            }
        }

        struct UsesConst<'a> {
            data: &'a Set<String>,
            fns: &'a Set<String>,
            env: Env,
            found: bool,
        }
        impl<'e> Visit<'e> for UsesConst<'_> {
            fn ty(&mut self, ty: &'e Type) {
                if self.found {
                    return;
                }
                if let K::Named(n) = ty.kind.as_ref()
                    && n.path.len() == 1
                    && self.data.contains(&n.path[0].name)
                    && n.generics.iter().flatten().any(|a| resolve::names_open(a, &self.env))
                {
                    self.found = true;
                    return;
                }
                walk_type(self, ty);
            }
            fn expression(&mut self, expr: &'e Expression) {
                if self.found {
                    return;
                }
                if let E::Call { function, .. } = expr.kind.as_ref()
                    && let E::TypeName(ty) = function.kind.as_ref()
                    && let K::Named(n) = ty.kind.as_ref()
                    && n.path.len() == 1
                    && self.fns.contains(&n.path[0].name)
                    && n.generics.iter().flatten().any(|a| resolve::names_open(a, &self.env))
                {
                    self.found = true;
                    return;
                }
                walk_expression(self, expr);
            }
        }

        let empty_fns = Set::default();
        loop {
            let before = self.const_data_names.len();
            for item in imported.iter().chain(own.iter()) {
                let (name, generics) = match &item.kind {
                    ItemKind::Struct(d) => (&d.name.name, d.generics.as_ref()),
                    ItemKind::Enum(d) => (&d.name.name, d.generics.as_ref()),
                    _ => continue,
                };
                if self.const_data_names.contains(name) {
                    continue;
                }
                let Some(generics) = generics else { continue };
                let mut env = Env::default();
                env.open_types(Some(generics));
                if env.open.is_empty() {
                    continue;
                }
                let mut probe =
                    UsesConst { data: &self.const_data_names, fns: &empty_fns, env, found: false };
                walk_item(&mut probe, item);
                if probe.found {
                    self.const_data_names.insert(name.clone());
                }
            }
            if self.const_data_names.len() == before {
                break;
            }
        }

        let mut const_fn_names = Set::default();
        for item in imported.iter().chain(own.iter()) {
            if let ItemKind::Function(f) = &item.kind
                && has_const(&f.generics)
            {
                const_fn_names.insert(f.name.name.clone());
                self.const_fn_spans.insert(f.name.span);
            }
        }
        loop {
            let before = self.const_fn_spans.len();
            for item in imported.iter().chain(own.iter()) {
                let ItemKind::Function(f) = &item.kind else { continue };
                if self.const_fn_spans.contains(&f.name.span) {
                    continue;
                }
                let Some(generics) = f.generics.as_ref() else { continue };
                let mut env = Env::default();
                env.open_types(Some(generics));
                if env.open.is_empty() {
                    continue;
                }
                let mut probe = UsesConst {
                    data: &self.const_data_names,
                    fns: &const_fn_names,
                    env,
                    found: false,
                };
                walk_item(&mut probe, item);
                if probe.found {
                    const_fn_names.insert(f.name.name.clone());
                    self.const_fn_spans.insert(f.name.span);
                }
            }
            if self.const_fn_spans.len() == before {
                break;
            }
        }
    }

    fn register(&mut self, mut item: Item, ordinary: &mut Vec<Item>) -> Result<bool> {
        // Specialization removes the template before the analyzer's
        // duplicate check can see it.
        let declared = match &item.kind {
            ItemKind::Struct(d) => Some((
                &d.name,
                has_const(&d.generics) || self.const_data_names.contains(&d.name.name),
            )),
            ItemKind::Enum(d) => Some((
                &d.name,
                has_const(&d.generics) || self.const_data_names.contains(&d.name.name),
            )),
            _ => None,
        };
        if let Some((name, template)) = declared
            && !self.type_names.insert(name.name.clone())
            && (template || self.data.contains_key(&name.name))
        {
            return fail(name.span, messages::duplicate_symbol(&name.name));
        }
        let mut has_methods = false;
        if let ItemKind::Impl(d) = &mut item.kind
            && d.trait_ref.is_none()
        {
            // Only a method's own placeholders require call-site inference.
            // Impl parameters are bound by the receiver when the type is used.
            let members = std::mem::take(&mut d.items);
            let header = d.clone();
            for mut member in members {
                if let ImplItemKind::Function(f) = &mut member {
                    let original = params(&f.generics).len();
                    self.expand_parameters(&mut f.parameters, &mut f.generics)?;
                    if has_const(&f.generics) || original != params(&f.generics).len() {
                        let index = (resolve::owner(&d.self_type), f.name.name.clone());
                        self.methods.entry(index).or_default().push(Item {
                            span: item.span,
                            visibility: item.visibility.clone(),
                            attributes: item.attributes.clone(),
                            kind: ItemKind::Impl(ImplItem {
                                items: vec![member],
                                ..header.clone()
                            }),
                        });
                        has_methods = true;
                        continue;
                    }
                }
                d.items.push(member);
            }
            if has_methods && d.items.is_empty() {
                return Ok(true);
            }
        }
        match &mut item.kind {
            ItemKind::Struct(d)
                if has_const(&d.generics) || self.const_data_names.contains(&d.name.name) =>
            {
                self.data.insert(d.name.name.clone(), item);
            }
            ItemKind::Enum(d)
                if has_const(&d.generics) || self.const_data_names.contains(&d.name.name) =>
            {
                self.data.insert(d.name.name.clone(), item);
            }
            ItemKind::Impl(d)
                if has_const(&d.generics)
                    || (d.generics.is_some() && self.application_pattern(&d.self_type)) =>
            {
                // Checked once here rather than in every array type it would
                // specialize for.
                if d.trait_ref
                    .as_ref()
                    .and_then(|t| t.path.last())
                    .is_some_and(|t| t.name == "Drop")
                    && resolve::owner(&d.self_type) == "Array"
                {
                    return fail(
                        d.self_type.span,
                        messages::drop_needs_named_type(
                            &Resolved::from_ast(&d.self_type).to_string(),
                        ),
                    );
                }
                self.implementations.push(item);
            }
            ItemKind::Function(f) => {
                let explicit = params(&f.generics).len();
                self.expand_parameters(&mut f.parameters, &mut f.generics)?;
                if !has_const(&f.generics)
                    && explicit == params(&f.generics).len()
                    && !self.const_fn_spans.contains(&f.name.span)
                {
                    self.ordinary_functions.insert(f.name.name.clone());
                    ordinary.push(item);
                    return Ok(false);
                }
                let name = f.name.name.clone();
                let cases = self.functions.entry(name).or_default();
                if cases.iter().any(|prev| match &prev.item.kind {
                    ItemKind::Function(old) => resolve::signature(old) == resolve::signature(f),
                    _ => false,
                }) {
                    return fail(f.name.span, msg::DUPLICATE);
                }
                cases.push(Template { item, explicit });
            }
            _ => {
                ordinary.push(item);
                return Ok(has_methods);
            }
        }
        Ok(true)
    }
    fn lower_item(&mut self, item: &mut Item, mut env: Env) -> Result<()> {
        let generics = match &item.kind {
            ItemKind::Function(f) => f.generics.as_ref(),
            ItemKind::Struct(d) => d.generics.as_ref(),
            ItemKind::Enum(d) => d.generics.as_ref(),
            ItemKind::Impl(d) => {
                env.open.extend(d.items.iter().filter_map(|it| match it {
                    ImplItemKind::AssociatedType(a) => Some(a.name.name.clone()),
                    _ => None,
                }));
                d.generics.as_ref()
            }
            // An associated type such as `Output` hides a template of that name.
            ItemKind::Trait(d) => {
                env.open.extend(d.items.iter().filter_map(|it| match it {
                    TraitItemKind::AssociatedType(a) => Some(a.name.name.clone()),
                    _ => None,
                }));
                d.generics.as_ref()
            }
            _ => None,
        };
        env.open_types(generics);
        match &mut item.kind {
            ItemKind::Function(f) => {
                self.signature(&mut f.parameters, &mut f.return_type, &mut env)?;
                if f.parameters.iter().any(|p| {
                    matches!(Resolved::from_ast(&p.param_type).strip_refs(), Resolved::Array { .. })
                }) && !self.array_signatures.insert((f.name.name.clone(), resolve::signature(f)))
                {
                    return fail(f.name.span, msg::DUPLICATE);
                }
                self.body(&mut f.body, &mut env)?;
            }
            ItemKind::GlobalVariable(g) => {
                self.resolve(&mut g.var_type, &env)?;
                if let Some(x) = &mut g.initializer {
                    self.expression(x, &mut env)?;
                }
                self.global_values.borrow_mut().remove(&g.name.name);
                let visibility = if item.visibility == Visibility::Private {
                    GlobalVisibility::PrivateFile(item.span.file)
                } else {
                    GlobalVisibility::Public
                };
                self.globals
                    .insert(g.name.name.clone(), GlobalDecl { item: g.clone(), visibility });
            }
            ItemKind::Struct(d) => {
                self.defaults(&mut d.generics, &env)?;
                for field in &mut d.fields {
                    self.resolve(&mut field.field_type, &env)?;
                }
                self.fields.insert(d.name.name.clone(), d.fields.clone());
            }
            ItemKind::Enum(d) => {
                self.defaults(&mut d.generics, &env)?;
                for v in &mut d.variants {
                    match &mut v.data {
                        EnumVariantData::Unit => {}
                        EnumVariantData::Tuple(ts) => {
                            for t in ts {
                                self.resolve(t, &env)?
                            }
                        }
                        EnumVariantData::Struct(fs) => {
                            for f in fs {
                                self.resolve(&mut f.field_type, &env)?
                            }
                        }
                    }
                }
                self.enums.insert(d.name.name.clone(), d.clone());
            }
            ItemKind::Impl(d) => {
                self.resolve(&mut d.self_type, &env)?;
                if let Some(tr) = &mut d.trait_ref {
                    for arg in tr.generics.iter_mut().flatten() {
                        self.resolve(arg, &env)?
                    }
                    for (_, arg) in &mut tr.assoc_bindings {
                        self.resolve(arg, &env)?
                    }
                }
                for it in &mut d.items {
                    let mut method = env.clone();
                    if let ImplItemKind::Function(f) = it {
                        method.open_types(f.generics.as_ref());
                    }
                    if !env.constants.is_empty() {
                        method.types.insert("Self".into(), d.self_type.clone());
                    }
                    match it {
                        ImplItemKind::Function(f) => {
                            self.signature(&mut f.parameters, &mut f.return_type, &mut method)?;
                            self.body(&mut f.body, &mut method)?;
                        }
                        ImplItemKind::Cast(c) => {
                            self.resolve(&mut c.target_type, &env)?;
                            self.signature(&mut c.parameters, &mut None, &mut method)?;
                            self.block(&mut c.body, &mut method)?;
                        }
                        ImplItemKind::AssociatedType(a) => self.resolve(&mut a.type_def, &env)?,
                    }
                }
            }
            ItemKind::TypeAlias(a) => {
                self.resolve(&mut a.type_def, &env)?;
                // Later uses see `Array<T, 3>` as the array type it names.
                self.aliases.insert(a.name.name.clone(), a.type_def.clone());
            }
            ItemKind::ExternFunction(f) => {
                self.signature(&mut f.signature.parameters, &mut f.signature.return_type, &mut env)?
            }
            ItemKind::ExternVariable(v) => self.resolve(&mut v.var_type, &env)?,
            ItemKind::ExternBlock(b) => {
                for f in &mut b.functions {
                    self.signature(
                        &mut f.signature.parameters,
                        &mut f.signature.return_type,
                        &mut env.clone(),
                    )?
                }
                for v in &mut b.variables {
                    self.resolve(&mut v.var_type, &env)?
                }
            }
            ItemKind::Trait(d) => {
                for member in &mut d.items {
                    // Default bodies are lowered where impls copy them.
                    if let TraitItemKind::Function(f) = member {
                        let mut method = env.clone();
                        method.open_types(f.generics.as_ref());
                        self.signature(&mut f.parameters, &mut f.return_type, &mut method)?;
                    }
                }
            }
            _ => {}
        }
        Ok(())
    }
    /// A default such as `T = i32[3]` must name the same type as the
    /// explicit argument. One that names an earlier parameter keeps it.
    fn defaults(&mut self, generics: &mut Option<Generics>, env: &Env) -> Result<()> {
        for p in generics.iter_mut().flat_map(|g| &mut g.params) {
            if let G::Type(TypeParam { default: Some(t), .. }) = p {
                self.resolve(t, env)?
            }
        }
        Ok(())
    }
    fn signature(
        &mut self,
        ps: &mut [Parameter],
        ret: &mut Option<Type>,
        env: &mut Env,
    ) -> Result<()> {
        for p in ps {
            self.tag(&mut p.name.span, env.expansion);
            self.resolve(&mut p.param_type, env)?;
            env.locals.insert(p.name.name.clone(), Some(p.param_type.clone()));
        }
        if let Some(t) = ret {
            self.resolve(t, env)?
        }
        Ok(())
    }
}

/// The name a declaration is registered under.
fn template_name(item: &Item) -> Option<&Identifier> {
    match &item.kind {
        ItemKind::Function(f) => Some(&f.name),
        ItemKind::Struct(d) => Some(&d.name),
        ItemKind::Enum(d) => Some(&d.name),
        _ => None,
    }
}

/// Keep template sources for module publication, before specialization discards
/// the original dependent declarations.
pub fn lower(
    program: &mut Program,
    imports: &[ModuleArtifact],
    layout: crate::target::DataLayout,
    sources: &Arc<SourceMap>,
    source: u32,
) -> Result<Lowered> {
    let mut engine = Engine::new(layout, sources.clone());
    let mut imported = vec![];
    for module in imports {
        engine.register_exports(module);
        for (src, p) in module.const_templates.iter().zip(module.const_template_programs()) {
            // A template travels as source text, so it takes this build's
            // kernel lowering, which the rest of the program already had. The
            // import configured it.
            let mut p = p.clone();
            crate::semantic::kernels::lower(&mut p, sources)?;
            for item in p.items {
                if let ItemKind::TypeAlias(a) = item.kind {
                    let span = a.type_def.span;
                    name_instance(&a.name.name, src[span.start..span.end].to_owned());
                    engine.instances.insert(a.name.name, a.type_def);
                } else {
                    imported.push(item);
                }
            }
        }
    }
    engine.register_shapes(&imported);
    engine.register_shapes(&program.items);
    engine.collect_const_dependents(&imported, &program.items);
    let mut ordinary = vec![];
    let mut private = Set::default();
    let mut published = vec![];
    let mut local_kernel_bodies: Map<String, Item> = Map::default();
    for item in imported {
        let _ = engine.register(item, &mut ordinary)?;
    }
    for item in std::mem::take(&mut program.items) {
        let span = item.span;
        let public = item.visibility == Visibility::Public;
        let name = template_name(&item).cloned();
        if public
            && let Some(n) = &name
            && KERNEL_BODY_PREFIXES.iter().any(|p| n.name.starts_with(p))
        {
            local_kernel_bodies.insert(n.name.clone(), item.clone());
        }
        let is_own = sources.belongs_to(span.file, source);
        let copy = (public && is_own).then(|| item.clone());
        if engine.register(item, &mut ordinary)? && is_own {
            if !public {
                private.extend(name.map(|n| n.name));
            } else if let Some(src) = sources.slice(span)
                && !src.is_empty()
                && let Some(copy) = copy
            {
                engine.lowered.published.templates.push(src);
                published.push((name.map_or(span, |n| n.span), copy));
            }
        }
    }
    for (span, item) in published {
        if let Some(name) = private::private_use(&item, &private) {
            engine.lowered.private_uses.push(error(span, msg::private_dependency(name)));
        } else if let Some(fn_name) = template_name(&item)
            && let Some(name) = KERNEL_BODY_PREFIXES.iter().find_map(|prefix| {
                let body = local_kernel_bodies.get(&format!("{prefix}{}", fn_name.name))?;
                private::private_use(body, &private)
            })
        {
            engine.lowered.private_uses.push(error(span, msg::private_dependency(name)));
        }
    }
    for item in &mut ordinary {
        engine.lower_item(item, Env::default())?
    }
    // Specialized trait impls, which take their defaults once settled.
    let mut instances = vec![];
    for _ in 0..super::monomorph::MAX_FIXPOINT_GENERATIONS {
        if engine.pending.is_empty() {
            let copied = super::trait_defaults::materialize_instances(
                sources,
                &mut ordinary,
                imports,
                &std::mem::take(&mut instances),
            );
            if copied.is_empty() {
                program.items = ordinary;
                engine.lowered.published.instances = engine
                    .applications
                    .iter()
                    .map(|(symbol, a)| (symbol.clone(), a.spelling()))
                    .collect();
                engine.lowered.safe_type_args = engine
                    .applications
                    .iter()
                    .filter_map(|(symbol, app)| {
                        let template = engine.data.get(&app.name)?;
                        let is_safe = matches!(template.kind, ItemKind::Struct(_))
                            && crate::types::parse_struct_attributes(&template.attributes)
                                .is_ok_and(|attrs| attrs.safe);
                        if !is_safe {
                            return None;
                        }
                        let type_args = app
                            .args
                            .iter()
                            .filter_map(|arg| match arg {
                                Arg::Type(t) => Some(Resolved::from_ast(t)),
                                Arg::Value(_) => None,
                            })
                            .collect::<Vec<_>>();
                        Some((symbol.clone(), type_args))
                    })
                    .collect();
                return Ok(engine.lowered);
            }
            // A copied body may name a const template, so it is lowered too.
            for (index, start) in copied {
                let item = &mut ordinary[index];
                let ItemKind::Impl(d) = &mut item.kind else {
                    continue;
                };
                let mut copies = Item {
                    kind: ItemKind::Impl(ImplItem {
                        generics: None,
                        trait_ref: d.trait_ref.clone(),
                        self_type: d.self_type.clone(),
                        items: d.items.split_off(start),
                    }),
                    span: item.span,
                    visibility: item.visibility.clone(),
                    attributes: vec![],
                };
                // Inherited defaults wait for the impl's bounds as its own
                // body does, with a distinct expansion tag so span-keyed
                // analyses never collide across specialized trait impls.
                let copy_env = Env { expansion: engine.next_expansion(), ..Env::default() };
                if !engine.lower_conditioned(&mut copies, copy_env)? {
                    continue;
                }
                if let (ItemKind::Impl(d), ItemKind::Impl(c)) =
                    (&mut ordinary[index].kind, copies.kind)
                {
                    d.items.extend(c.items);
                }
            }
            continue;
        }
        for (mut item, env) in std::mem::take(&mut engine.pending) {
            if !engine.lower_conditioned(&mut item, env)? {
                continue;
            }
            if matches!(&item.kind, ItemKind::Impl(d) if d.trait_ref.is_some()) {
                instances.push(ordinary.len());
            }
            ordinary.push(item);
        }
    }
    fail(
        program.span,
        messages::generic_requests_did_not_converge(super::monomorph::MAX_FIXPOINT_GENERATIONS),
    )
}
