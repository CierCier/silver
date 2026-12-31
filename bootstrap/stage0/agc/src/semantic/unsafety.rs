//! Inferred unsafety. Silver has no `unsafe` keyword: after a program type
//! checks, this pass finds the operations that can break memory safety and
//! reports them as warnings in the unit's own file.
//!
//! A free function whose unsafe operations use one of its raw pointer
//! parameters, or that returns a pointer it forged, is unsafe to call: its
//! safety depends on the caller, so a call to it is an unsafe operation too.
//! Module artifacts carry that fact, since they have no bodies to rescan.

use rustc_hash::{FxHashMap, FxHashSet};

use crate::diagnostics::messages as msg;
use crate::lexer::Span;
use crate::module_artifact::{ExportKind, ModuleAbi, ModuleArtifact, function_signature};
use crate::parser::ast::{self, BinaryOperator, ExpressionKind, StatementKind, UnaryOperator};
use crate::parser::visit::{Visit, walk_block, walk_expression, walk_local, walk_statement};
use crate::semantic::LAMBDA_TYPE_PREFIX;
use crate::semantic::typeck::{CallSiteKey, CallableIdentity, ResolvedCallable};
use crate::source_map::SourceMap;
use crate::types::{Type, parse_canonical_function_signature};

/// Why calling a function is unsafe.
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub enum UnsafeReason {
    PointerArgument,
    ForgedReturn,
}

#[derive(Debug)]
pub struct Warning {
    pub span: Span,
    pub message: String,
    /// The `{` of the innermost block holding the operation.
    pub scope: Span,
    pub function: String,
}

#[derive(Debug, Default)]
pub struct Unsafety {
    /// Sorted by position.
    pub warnings: Vec<Warning>,
    /// The unit's own unsafe-to-call free functions, as `(name, signature)`
    /// of their module export.
    pub unsafe_to_call: Vec<(String, String, UnsafeReason)>,
}

/// An operation found in a body. `uses` is the expression whose use of a
/// pointer parameter makes the enclosing function unsafe to call.
struct Site<'a> {
    span: Span,
    scope: Span,
    message: String,
    uses: &'a ast::Expression,
}

struct Call<'a> {
    span: Span,
    scope: Span,
    callee: Callee<'a>,
    arguments: &'a [ast::Expression],
}

#[derive(Clone, Copy)]
enum Callee<'a> {
    /// Index into the scanned bodies.
    Local(usize),
    Imported(&'a str, UnsafeReason),
}

struct Body<'a> {
    name: &'a str,
    function: Option<&'a ast::FunctionItem>,
    parameters: &'a [ast::Parameter],
    returns_pointer: bool,
    /// `None` for a body with no need to be scanned.
    block: Option<&'a ast::Block>,
    own: bool,
}

/// What one walk over a body collects.
#[derive(Default)]
struct Scan<'a> {
    sites: Vec<Site<'a>>,
    calls: Vec<Call<'a>>,
    /// `target = value`, including `let`.
    assignments: Vec<(&'a str, &'a ast::Expression)>,
    returns: Vec<&'a ast::Expression>,
    locals: FxHashSet<&'a str>,
}

struct Program<'a> {
    resolved: &'a FxHashMap<CallSiteKey, ResolvedCallable>,
    /// Every free function, by the identity a call resolves to.
    functions: FxHashMap<CallableIdentity, usize>,
    /// Imported unsafe-to-call functions: the parameters of each overload.
    imported: FxHashMap<&'a str, Vec<(Vec<Type>, UnsafeReason)>>,
    externs: FxHashSet<&'a str>,
    text: String,
}

fn is_pointer(ty: &ast::Type) -> bool {
    matches!(*ty.kind, ast::TypeKind::Pointer(_))
}

fn type_of(expression: &ast::Expression) -> Option<Type> {
    expression.ty.get().map(|ty| Type::from_ast(&ty))
}

/// The raw pointer type of `expression`, seen through references.
fn pointer_type(expression: &ast::Expression) -> Option<Type> {
    let mut ty = type_of(expression)?;
    while let Type::Reference { inner, .. } = ty {
        ty = *inner;
    }
    matches!(ty, Type::Pointer { .. }).then_some(ty)
}

fn name_of(expression: &ast::Expression) -> Option<&str> {
    match expression.kind.as_ref() {
        ExpressionKind::Identifier(identifier) => Some(&identifier.name),
        _ => None,
    }
}

/// Method syntax always hands `self` a live place, and a `lock` block's
/// pointer comes from its guard. A generated name is told from a user's
/// `__lock_x` by its span, which is that of the name it replaced.
fn is_live_place(expression: &ast::Expression) -> bool {
    let ExpressionKind::Identifier(identifier) = expression.kind.as_ref() else {
        return false;
    };
    identifier.name == "self"
        || identifier.name.starts_with("__lock_")
            && identifier.span.end - identifier.span.start != identifier.name.len()
}

fn mentions(expression: &ast::Expression, names: &FxHashSet<&str>) -> bool {
    if let Some(name) = name_of(expression) {
        return names.contains(name);
    }
    let mut found = false;
    expression.for_each_child(&mut |child| found = found || mentions(child, names));
    found
}

/// The warning for a cast that makes or reinterprets a pointer.
fn cast_message(operand: &ast::Expression, target: &ast::Type) -> Option<String> {
    let (from, to) = (type_of(operand)?, Type::from_ast(target));
    if from == to {
        return None;
    }
    if matches!(from, Type::Function { .. }) || matches!(to, Type::Function { .. }) {
        return Some(msg::unsafe_function_cast(&from, &to));
    }
    let Type::Pointer { inner: target, .. } = &to else {
        return None;
    };
    match &from {
        Type::Primitive(
            ast::PrimitiveType::Str | ast::PrimitiveType::Void | ast::PrimitiveType::Bool,
        ) => None,
        // `(T*)0` is a null pointer; dereferencing it is the unsafe part.
        Type::Primitive(_) => {
            (!matches!(operand.kind.as_ref(), ExpressionKind::Literal(ast::Literal::Integer(0))))
                .then(|| msg::unsafe_int_to_pointer(&to))
        }
        Type::Pointer { inner: source, .. } | Type::Reference { inner: source, .. } => {
            let byte = |ty: &Type| {
                matches!(ty, Type::Primitive(ast::PrimitiveType::U8 | ast::PrimitiveType::I8))
            };
            // Erasing the pointee, or changing only `const`, is safe.
            let safe = **target == Type::Primitive(ast::PrimitiveType::Void)
                || target == source
                || byte(target) && byte(source);
            (!safe).then(|| msg::unsafe_pointer_cast(&from, &to))
        }
        _ => None,
    }
}

/// Whether `expression` is `T(value)` between a pointer and an address.
fn is_address_cast(expression: &ast::Expression) -> bool {
    matches!(expression.ty.numeric_cast.borrow().as_deref(), Some(ast::NumericCast::Address))
}

/// Whether `expression` makes a pointer out of an integer or reinterprets one.
fn forges(expression: &ast::Expression, forged: &FxHashSet<&str>) -> bool {
    match expression.kind.as_ref() {
        ExpressionKind::Identifier(identifier) => forged.contains(identifier.name.as_str()),
        ExpressionKind::Cast { expression: operand, target_type } => {
            is_pointer(target_type) && cast_message(operand, target_type).is_some()
                || forges(operand, forged)
        }
        ExpressionKind::Call { arguments, .. } if is_address_cast(expression) => {
            let target = expression.ty.get();
            target.is_some_and(|ty| is_pointer(&ty) && cast_message(&arguments[0], &ty).is_some())
                || forges(&arguments[0], forged)
        }
        ExpressionKind::Binary { left, right, .. } => forges(left, forged) || forges(right, forged),
        ExpressionKind::Ternary { then_expr, else_expr, .. } => {
            forges(then_expr, forged) || forges(else_expr, forged)
        }
        ExpressionKind::Move(operand) => forges(operand, forged),
        _ => false,
    }
}

/// `names` plus every local assigned from a value that satisfies `from`, to a
/// fixed point so that a loop's later assignment counts.
fn derived<'a>(
    mut names: FxHashSet<&'a str>,
    assignments: &[(&'a str, &'a ast::Expression)],
    from: impl Fn(&ast::Expression, &FxHashSet<&'a str>) -> bool,
) -> FxHashSet<&'a str> {
    loop {
        let before = names.len();
        for &(target, value) in assignments {
            if !names.contains(target) && from(value, &names) {
                names.insert(target);
            }
        }
        if names.len() == before {
            return names;
        }
    }
}

/// The walk over one body, within the innermost written block `scope`.
struct Finder<'p, 'a> {
    program: &'p Program<'a>,
    scan: Scan<'a>,
    scope: Span,
}

impl<'a> Visit<'a> for Finder<'_, 'a> {
    fn block(&mut self, block: &'a ast::Block) {
        let outer = self.scope;
        // Blocks that lowering invented have no `{` to point at.
        if self.program.text.as_bytes().get(block.span.start) == Some(&b'{') {
            self.scope = Span {
                end: block.span.start + 1,
                end_line: block.span.start_line,
                end_col: block.span.start_col + 1,
                ..block.span
            };
        }
        walk_block(self, block);
        self.scope = outer;
    }

    fn statement(&mut self, statement: &'a ast::Statement) {
        if let StatementKind::Return(Some(value)) = &statement.kind {
            self.scan.returns.push(value);
        }
        walk_statement(self, statement);
    }

    fn local(&mut self, binding: &'a ast::LetStatement) {
        let name = match &binding.pattern.kind {
            ast::PatternKind::Identifier(name) | ast::PatternKind::Move(name) => Some(&name.name),
            _ => None,
        };
        self.scan.locals.extend(name.map(String::as_str));
        if let Some(value) = &binding.initializer {
            self.scan.assignments.extend(name.map(|name| (name.as_str(), value)));
        }
        walk_local(self, binding);
    }

    fn expression(&mut self, expression: &'a ast::Expression) {
        let scope = self.scope;
        let scan = &mut self.scan;
        let mut site = |message: String, uses: &'a ast::Expression| {
            scan.sites.push(Site { span: expression.span, scope, message, uses });
        };
        match expression.kind.as_ref() {
            ExpressionKind::Unary { operator: UnaryOperator::Dereference, operand } => {
                if let Some(ty) = pointer_type(operand).filter(|_| !is_live_place(operand)) {
                    site(msg::unsafe_deref(&ty), operand);
                }
            }
            ExpressionKind::FieldAccess { object, field } => {
                if let Some(ty) = pointer_type(object).filter(|_| !is_live_place(object)) {
                    site(msg::unsafe_field(&field.name, &ty), object);
                }
            }
            ExpressionKind::Index { object, .. } => {
                // `self[1]` reaches past the receiver, so only locks are exempt.
                if let Some(ty) = pointer_type(object)
                    .filter(|_| name_of(object) == Some("self") || !is_live_place(object))
                {
                    site(msg::unsafe_index(&ty), object);
                }
            }
            ExpressionKind::Slice { object, .. } => {
                if let Some(ty) = pointer_type(object) {
                    site(msg::unsafe_slice(&ty), object);
                }
            }
            ExpressionKind::Binary { left, operator, right } => {
                if *operator == BinaryOperator::Assign
                    && let Some(target) = name_of(left)
                {
                    scan.assignments.push((target, right));
                }
                if matches!(
                    operator,
                    BinaryOperator::Add
                        | BinaryOperator::Subtract
                        | BinaryOperator::AddAssign
                        | BinaryOperator::SubtractAssign
                ) && let Some(ty) = pointer_type(left).or_else(|| pointer_type(right))
                {
                    site(msg::unsafe_pointer_arithmetic(&ty), expression);
                }
            }
            ExpressionKind::Cast { expression: operand, target_type } => {
                if let Some(message) = cast_message(operand, target_type) {
                    site(message, operand);
                }
            }
            ExpressionKind::Asm { .. } => site(msg::UNSAFE_ASM.to_string(), expression),
            ExpressionKind::MacroCall { name, .. } => match name.name.as_str() {
                "size" | "align" => return,
                builtin @ ("memcpy" | "memmove" | "memset") => {
                    site(msg::unsafe_memory_builtin(builtin), expression);
                }
                "drop_in_place" => site(msg::UNSAFE_DROP_IN_PLACE.to_string(), expression),
                _ => {}
            },
            ExpressionKind::Call { arguments, .. } if is_address_cast(expression) => {
                let target = expression.ty.get();
                if let Some(message) = target.and_then(|ty| cast_message(&arguments[0], &ty)) {
                    site(message, &arguments[0]);
                }
            }
            ExpressionKind::Call { function, arguments } => {
                self.program.call(expression, function, arguments, scope, &mut self.scan);
            }
            _ => {}
        }
        walk_expression(self, expression);
    }
}

impl<'a> Program<'a> {
    fn call(
        &self,
        call: &'a ast::Expression,
        function: &'a ast::Expression,
        arguments: &'a [ast::Expression],
        scope: Span,
        scan: &mut Scan<'a>,
    ) {
        let span = call.span;
        let name = name_of(function);
        if let Some(name) = name
            && self.externs.contains(name)
            && !scan.locals.contains(name)
        {
            let message = msg::unsafe_extern_call(name);
            scan.sites.push(Site { span, scope, message, uses: call });
            return;
        }
        let site = (span.file, span.start, span.end, span.expansion);
        let callee = self
            .resolved
            .get(&site)
            .and_then(|resolved| self.functions.get(&resolved.identity))
            .map(|&index| Callee::Local(index))
            .or_else(|| {
                let name = name?;
                let parameters = &self.resolved.get(&site)?.parameters;
                let (_, reason) =
                    self.imported.get(name)?.iter().find(|(declared, _)| declared == parameters)?;
                Some(Callee::Imported(name, *reason))
            });
        if let Some(callee) = callee {
            scan.calls.push(Call { span, scope, callee, arguments });
        }
    }
}

/// Analyzes `items`, a type-checked program before monomorphization, whose own
/// source is `file`.
pub fn analyze(
    items: &[ast::Item],
    modules: &[ModuleArtifact],
    resolved: &FxHashMap<CallSiteKey, ResolvedCallable>,
    sources: &SourceMap,
    file: u32,
) -> Unsafety {
    let mut program = Program {
        resolved,
        functions: FxHashMap::default(),
        imported: FxHashMap::default(),
        externs: FxHashSet::default(),
        text: sources.file(file).map(|source| source.text.clone()).unwrap_or_default(),
    };
    for module in modules {
        for export in module.link_exports().filter(|export| export.kind == ExportKind::Function) {
            if export.abi.is_some_and(|abi| abi != ModuleAbi::Silver) {
                program.externs.insert(&export.name);
            }
            let link_name = export.link_name.as_ref();
            if let Some((_, reason)) =
                module.unsafe_to_call.iter().find(|(symbol, _)| Some(symbol) == link_name)
                && let Ok((parameters, _)) = parse_canonical_function_signature(&export.signature)
            {
                program
                    .imported
                    .entry(export.name.as_str())
                    .or_default()
                    .push((parameters, *reason));
            }
        }
    }

    let mut bodies = Vec::new();
    for item in items {
        let own = sources.belongs_to(item.span.file, file);
        match &item.kind {
            ast::ItemKind::Function(function) => {
                let returns_pointer = function.return_type.as_ref().is_some_and(is_pointer);
                program.functions.insert(
                    CallableIdentity::from_decl_span(function.name.span, false),
                    bodies.len(),
                );
                // An imported body matters only if it can be unsafe to call.
                let scanned = own
                    || returns_pointer
                    || function.parameters.iter().any(|p| is_pointer(&p.param_type));
                bodies.push(Body {
                    name: &function.name.name,
                    function: Some(function),
                    parameters: &function.parameters,
                    returns_pointer,
                    block: scanned.then_some(&function.body),
                    own,
                });
            }
            ast::ItemKind::Impl(implementation) if own => {
                for member in &implementation.items {
                    let (name, parameters, block) = match member {
                        ast::ImplItemKind::Function(method) => {
                            (method.name.name.as_str(), &method.parameters, &method.body)
                        }
                        ast::ImplItemKind::Cast(cast) => ("cast", &cast.parameters, &cast.body),
                        ast::ImplItemKind::AssociatedType(_) => continue,
                    };
                    bodies.push(Body {
                        name,
                        function: None,
                        parameters,
                        returns_pointer: false,
                        block: Some(block),
                        own,
                    });
                }
            }
            ast::ItemKind::ExternFunction(function)
                if function.linkage != ast::ExternLinkage::Silver =>
            {
                program.externs.insert(&function.name.name);
            }
            ast::ItemKind::ExternBlock(block) if block.linkage != ast::ExternLinkage::Silver => {
                program.externs.extend(block.functions.iter().map(|f| f.name.name.as_str()));
            }
            _ => {}
        }
    }

    let scans: Vec<Scan> = bodies
        .iter()
        .map(|body| {
            let mut scan = Scan::default();
            scan.locals.extend(body.parameters.iter().map(|p| p.name.name.as_str()));
            let Some(block) = body.block else {
                return scan;
            };
            let mut finder = Finder { program: &program, scan, scope: block.span };
            finder.block(block);
            finder.scan
        })
        .collect();

    // What each body derives from its pointer parameters, and whether that or
    // a forged return already makes it unsafe to call.
    let mut tainted = Vec::with_capacity(bodies.len());
    let mut reasons = Vec::with_capacity(bodies.len());
    for (body, scan) in bodies.iter().zip(&scans) {
        let parameters = body
            .parameters
            .iter()
            .filter(|p| p.name.name != "self" && is_pointer(&p.param_type))
            .map(|p| p.name.name.as_str())
            .collect();
        let names = derived(parameters, &scan.assignments, mentions);
        let reason = if scan.sites.iter().any(|site| mentions(site.uses, &names)) {
            Some(UnsafeReason::PointerArgument)
        } else {
            let forged = body
                .returns_pointer
                .then(|| derived(FxHashSet::default(), &scan.assignments, forges));
            forged
                .is_some_and(|forged| scan.returns.iter().any(|value| forges(value, &forged)))
                .then_some(UnsafeReason::ForgedReturn)
        };
        tainted.push(names);
        reasons.push(reason);
    }

    // Unsafety climbs to callers that hand on their own pointer parameters.
    let reason_of = |callee, reasons: &[Option<UnsafeReason>]| match callee {
        Callee::Local(index) => reasons[index],
        Callee::Imported(_, reason) => Some(reason),
    };
    let mut changed = true;
    while changed {
        changed = false;
        for (index, scan) in scans.iter().enumerate() {
            if reasons[index].is_none()
                && scan.calls.iter().any(|call| {
                    reason_of(call.callee, &reasons).is_some()
                        && call.arguments.iter().any(|a| mentions(a, &tainted[index]))
                })
            {
                reasons[index] = Some(UnsafeReason::PointerArgument);
                changed = true;
            }
        }
    }

    let mut result = Unsafety::default();
    // Const-generic copies of one body repeat its operations.
    let mut seen = FxHashSet::default();
    for ((body, scan), reason) in bodies.iter().zip(scans).zip(&reasons) {
        if !body.own {
            continue;
        }
        if let (Some(function), Some(reason)) = (body.function, *reason) {
            let signature = function_signature(&function.parameters, function.return_type.as_ref());
            result.unsafe_to_call.push((body.name.to_string(), signature, reason));
        }
        let function = if body.name.starts_with(LAMBDA_TYPE_PREFIX) || body.name == "__call" {
            "lambda"
        } else {
            body.name
        };
        let sites = scan.sites.into_iter().map(|site| (site.span, site.scope, site.message));
        let calls = scan.calls.iter().filter_map(|call| {
            let name = match call.callee {
                Callee::Local(index) => bodies[index].name,
                Callee::Imported(name, _) => name,
            };
            let message = msg::unsafe_call(name, reason_of(call.callee, &reasons)?);
            Some((call.span, call.scope, message))
        });
        for (span, scope, message) in sites.chain(calls) {
            if span.file == file && seen.insert((span.start, span.end, message.clone())) {
                let function = function.to_string();
                result.warnings.push(Warning { span, message, scope, function });
            }
        }
    }
    result.warnings.sort_by_key(|warning| (warning.span.start, warning.span.end));
    result
}

#[cfg(test)]
mod tests {
    use crate::frontend::{self, FrontendOptions};
    use crate::module_loader::ModuleLoader;
    use crate::semantic::linter::WarningConfig;

    fn warnings(source: &str) -> Vec<String> {
        let unit = frontend::analyze(
            std::path::Path::new("unit.ag"),
            source,
            &ModuleLoader::new(),
            &FrontendOptions {
                entry_import: false,
                module: false,
                test_harness: false,
                warnings: WarningConfig::from_flags(&["no-unused".to_string()]),
                tooling: None,
            },
        );
        assert!(!unit.has_errors(), "{:?}", unit.diagnostics);
        unit.diagnostics.into_iter().map(|d| d.message).collect()
    }

    #[test]
    fn a_pointer_stored_in_a_loop_later_is_still_the_parameter() {
        let found = warnings(
            "i64 last(i64* items) {
                 i64 x = 0;
                 i64* a = &x;
                 i64* b = &x;
                 for (i64 i = 0; i < 2; i += 1) { a = b; b = items; }
                 return *a;
             }
             i64 use(i64* p) { return last(p); }
             i64 own() { i64 v = 0; return use(&v); }",
        );
        assert_eq!(found.len(), 3, "{found:?}");
    }

    #[test]
    fn a_user_local_named_like_a_lock_pointer_is_not_exempt() {
        let found =
            warnings("i64 read() { i64 v = 0; i64* __lock_0__v = &v; return *__lock_0__v; }");
        assert_eq!(found, ["unsafe operation: dereferences raw pointer `i64*`"]);
    }

    #[test]
    fn a_function_value_shadowing_a_c_function_is_not_a_c_call() {
        let found = warnings(
            "extern \"C\" i32 abs(i32 value);
             i32 twice(i32 value) { return value * 2; }
             i32 local() { i32(i32) abs = twice; return abs(1); }
             i32 foreign() { return abs(1); }",
        );
        assert_eq!(found, ["unsafe operation: calls C function `abs`"]);
    }

    #[test]
    fn ptr_casts_keep_pointer_safety_rules() {
        let found = warnings(
            "Ptr<i64> forge(i64 addr) { return Ptr<i64>(addr); }
             Ptr<f64> pun(Ptr<i64> p) { return Ptr<f64>(p); }
             void safe_ones(Ptr<i64> p, Ptr<i8> b) {
                 Ptr<i64> n = null;
                 let n2 = Ptr<i64>(null);
                 Ptr<void> v = Ptr<void>(p);
                 Ptr<const i64> c = Ptr<const i64>(p);
                 Ptr<i64> m = Ptr<i64>(c);
                 Ptr<u8> u = Ptr<u8>(b);
                 bool eq = n == n2 && v != null && m != null && u != null;
             }
             i32 main() {
                 Ptr<i64> p = forge(4096);
                 return p == null ? 1 : 0;
             }",
        );
        assert_eq!(
            found,
            [
                "unsafe operation: casts an integer to pointer `i64*`",
                "unsafe operation: reinterprets `i64*` as `f64*`",
                "unsafe operation: calls `forge`, which returns a raw pointer it forged",
            ]
        );
    }
}
