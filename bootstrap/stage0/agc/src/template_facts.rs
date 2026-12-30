//! What type checking decided about the bodies that a module publishes as
//! source. An importer parses them again but does not check them.

use rustc_hash::FxHashMap as HashMap;
use serde::{Deserialize, Serialize};

use crate::diagnostics::messages as msg;
use crate::lexer::Span;
use crate::parser::ast;
use crate::parser::visit::{Visit, VisitMut, walk_expression, walk_expression_mut, walk_local_mut};
use crate::semantic::typeck::{
    BareConstructorRewrite, CallSiteKey, IterationType, Rewrites, TypeChecker, site_key,
    write_type_arguments,
};
use crate::types::Type;

/// Where in the published templates an expression is.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct TemplateSite {
    /// The index of the template.
    pub template: usize,
    /// Where the expression is written: a template, or past the last one a trait
    /// of another module, and the start and end in its text. It is another
    /// template if a macro made the expression or a trait gave the method.
    pub place: (usize, usize, usize),
    /// How many expressions with the same place come before this one in the
    /// template: each use of a macro makes one.
    pub copy: usize,
}

/// What the checker decided about the published templates.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct TemplateFacts {
    /// The types that the facts name by index.
    types: Vec<String>,
    /// The method declarations that the facts name by index.
    methods: Vec<String>,
    facts: Vec<(TemplateSite, TemplateFact)>,
}

/// Types are canonical keys, or indices of them.
#[derive(Debug, Clone, Serialize, Deserialize)]
enum TemplateFact {
    /// The type of the expression.
    Type(usize),
    /// The function a call means, by its declared signature.
    Call {
        parameters: Vec<String>,
        return_type: String,
        /// In declaration order. Empty when one has no name outside the module.
        type_arguments: Vec<String>,
    },
    /// A method with type parameters that the expression calls as `name`.
    Method {
        name: String,
        declaration: usize,
        type_arguments: Vec<usize>,
        signature: usize,
    },
    /// A method of a type parameter that the expression calls as `name`.
    BoundMethod {
        name: String,
        receiver: usize,
        is_static: bool,
        of_trait: Option<String>,
        #[serde(default)]
        of_trait_args: Vec<usize>,
        arguments: Vec<usize>,
        type_arguments: Vec<(String, usize)>,
    },
    /// What a `for in` loop iterates with, and the type it binds.
    Loop {
        iterator: String,
        item: Option<String>,
    },
    /// `Some(x)` and the like, without their enum.
    Constructor {
        enum_name: String,
        variant: String,
        generics: Vec<String>,
    },
    /// A user-defined cast that converts a stored value on its own.
    Cast {
        from: String,
        to: String,
    },
    NumericCast(ast::NumericCast),
    CheckedMath(ast::CheckedMathOp),
}

/// The key of `ty`, if an importer can read the type back from it.
fn key(ty: &Type) -> Option<String> {
    let key = ty.canonical_key();
    Type::from_canonical_key(&key).is_ok_and(|read| read.canonical_key() == key).then_some(key)
}

fn keys<'a>(types: impl IntoIterator<Item = &'a Type>) -> Option<Vec<String>> {
    types.into_iter().map(key).collect()
}

fn types(keys: &[String]) -> Option<Vec<Type>> {
    keys.iter().map(|key| Type::from_canonical_key(key).ok()).collect()
}

/// Strings by the order in which they were first met.
#[derive(Default)]
struct Table {
    texts: Vec<String>,
    indices: HashMap<String, usize>,
}

impl Table {
    fn add(&mut self, text: String) -> usize {
        *self.indices.entry(text).or_insert_with_key(|text| {
            self.texts.push(text.clone());
            self.texts.len() - 1
        })
    }

    fn add_type(&mut self, ty: &Type) -> Option<usize> {
        key(ty).map(|key| self.add(key))
    }

    fn add_types(&mut self, types: &[Type]) -> Option<Vec<usize>> {
        types.iter().map(|ty| self.add_type(ty)).collect()
    }
}

/// `None` if a type has no name outside the module.
fn method_fact(
    callee: ast::MethodCallee,
    types: &mut Table,
    methods: &mut Table,
) -> Option<TemplateFact> {
    let name = callee.name;
    Some(match callee.choice {
        ast::MethodChoice::Declared(method) => TemplateFact::Method {
            name,
            type_arguments: types.add_types(&method.type_arguments)?,
            signature: types.add_type(&method.signature)?,
            declaration: methods.add(method.declaration),
        },
        ast::MethodChoice::Bound(method) => TemplateFact::BoundMethod {
            name,
            receiver: types.add_type(&method.receiver)?,
            is_static: method.is_static,
            of_trait: method.of_trait,
            of_trait_args: types.add_types(&method.of_trait_args)?,
            arguments: types.add_types(&method.arguments)?,
            type_arguments: method
                .type_arguments
                .into_iter()
                .map(|(param, argument)| Some((param, types.add_type(&argument)?)))
                .collect::<Option<_>>()?,
        },
    })
}

/// The facts about the expressions in `templates`, as they are before
/// `rewrites` change them. `foreign` holds the places of the traits in other
/// modules that the templates have default methods of.
pub fn collect(
    templates: &[&ast::Item],
    foreign: &[Span],
    checker: &TypeChecker,
    rewrites: &Rewrites,
) -> TemplateFacts {
    let written_at: Vec<Span> =
        templates.iter().map(|item| item.span).chain(foreign.iter().copied()).collect();
    let (mut types, mut methods) = (Table::default(), Table::default());
    let mut facts = Vec::new();
    for (template, item) in templates.iter().enumerate() {
        let mut places = Places::default();
        each_expression(item, |expr| {
            let copy = places.copy(expr.span);
            let written = written_at.iter().position(|text| {
                text.file == expr.span.file
                    && text.start <= expr.span.start
                    && expr.span.end <= text.end
            });
            let Some(written) = written else { return };
            let start = written_at[written].start;
            let place = (written, expr.span.start - start, expr.span.end - start);
            let mut add = |fact| facts.push((TemplateSite { template, place, copy }, fact));
            if let Some(index) = expr.ty.get().and_then(|ty| types.add_type(&Type::from_ast(&ty))) {
                add(TemplateFact::Type(index));
            }
            if let Some(cast) = expr.ty.numeric_cast.borrow().as_deref() {
                add(TemplateFact::NumericCast(cast.clone()));
            }
            if let Some(op) = *expr.ty.checked_math.borrow() {
                add(TemplateFact::CheckedMath(op));
            }
            let called = expr.methods.all().into_iter();
            called
                .filter_map(|callee| method_fact(callee, &mut types, &mut methods))
                .for_each(&mut add);
            decisions_at(expr, checker, rewrites).into_iter().flatten().for_each(add);
        });
    }
    TemplateFacts { types: types.texts, methods: methods.texts, facts }
}

fn decisions_at(
    expr: &ast::Expression,
    checker: &TypeChecker,
    rewrites: &Rewrites,
) -> [Option<TemplateFact>; 4] {
    let site = site_key(expr.span);
    let is_call = matches!(expr.kind.as_ref(), ast::ExpressionKind::Call { .. });
    let call =
        checker.resolved_callables().get(&site).filter(|call| is_call && !call.identity.is_method);
    let call = call.map(|call| TemplateFact::Call {
        parameters: call.parameters.iter().map(Type::canonical_key).collect(),
        return_type: call.return_type.canonical_key(),
        type_arguments: keys(&call.type_arguments).unwrap_or_default(),
    });
    let is_loop = matches!(expr.kind.as_ref(), ast::ExpressionKind::ForIn { .. });
    let iteration = rewrites.loops.get(&site).filter(|_| is_loop).and_then(|iteration| {
        let item = match &iteration.item {
            Some(item) => Some(key(&Type::from_ast(item))?),
            None => None,
        };
        Some(TemplateFact::Loop { iterator: key(&Type::from_ast(&iteration.iterator))?, item })
    });
    let constructor = rewrites.constructors.get(&site).and_then(|constructor| {
        let generics: Vec<Type> = constructor.generics.iter().map(Type::from_ast).collect();
        let (enum_name, variant) = (constructor.enum_name.clone(), constructor.variant.clone());
        Some(TemplateFact::Constructor { enum_name, variant, generics: keys(&generics)? })
    });
    let cast = rewrites
        .casts
        .get(&site)
        .and_then(|(from, to)| Some(TemplateFact::Cast { from: key(from)?, to: key(to)? }));
    [call, iteration, constructor, cast]
}

/// The declared signature of the function that each call means.
pub type ChosenCalls = HashMap<CallSiteKey, (Vec<Type>, Type)>;

/// What to write into templates, besides what the checker writes itself.
#[derive(Default)]
struct Decisions {
    calls: ChosenCalls,
    type_arguments: HashMap<CallSiteKey, Vec<ast::Type>>,
    rewrites: Rewrites,
}

impl TemplateFacts {
    /// Checks that each fact can be read. An importer does not check the bodies
    /// again, so one that is lost would let it choose another method.
    pub fn check(&self) -> Result<(), String> {
        let types: Vec<Option<Type>> =
            self.types.iter().map(|key| Type::from_canonical_key(key).ok()).collect();
        let is_type = |index: &usize| types.get(*index).is_some_and(Option::is_some);
        let is_readable = |fact: &TemplateFact| match fact {
            TemplateFact::Type(index) => is_type(index),
            TemplateFact::Method { .. } | TemplateFact::BoundMethod { .. } => {
                read_method(fact, &types, &self.methods).is_some()
            }
            _ => Decisions::default().read(fact, CallSiteKey::default()).is_some(),
        };
        match self.facts.iter().find(|(_, fact)| !is_readable(fact)) {
            Some((_, fact)) => Err(msg::invalid_template_fact(&format!("{fact:?}"))),
            None => Ok(()),
        }
    }
}

/// Writes `facts` into `templates`, each given with its index. `files` holds
/// the file that each template, then each trait of another module, was parsed as.
pub fn apply(
    templates: &mut [(usize, ast::Item)],
    files: &[u32],
    facts: &TemplateFacts,
) -> ChosenCalls {
    let types: Vec<Option<Type>> =
        facts.types.iter().map(|key| Type::from_canonical_key(key).ok()).collect();
    let mut by_site: HashMap<&TemplateSite, Vec<&TemplateFact>> = HashMap::default();
    for (site, fact) in &facts.facts {
        by_site.entry(site).or_default().push(fact);
    }
    let files: HashMap<u32, usize> =
        files.iter().enumerate().rev().map(|(index, file)| (*file, index)).collect();
    let mut decisions = Decisions::default();
    for (template, item) in templates {
        let mut places = Places::default();
        each_expression(item, |expr| {
            let span = expr.span;
            let copy = places.copy(span);
            let Some(written) = files.get(&span.file) else { return };
            let site =
                TemplateSite { template: *template, place: (*written, span.start, span.end), copy };
            for fact in by_site.get(&site).into_iter().flatten() {
                match fact {
                    TemplateFact::Type(index) => {
                        if let Some(Some(ty)) = types.get(*index) {
                            expr.ty.set(ty.to_ast());
                        }
                    }
                    TemplateFact::Method { .. } | TemplateFact::BoundMethod { .. } => {
                        if let Some(callee) = read_method(fact, &types, &facts.methods) {
                            expr.methods.set(callee);
                        }
                    }
                    TemplateFact::NumericCast(cast) => {
                        *expr.ty.numeric_cast.borrow_mut() = Some(Box::new(cast.clone()));
                    }
                    TemplateFact::CheckedMath(op) => {
                        *expr.ty.checked_math.borrow_mut() = Some(*op);
                    }
                    _ => {
                        decisions.read(fact, site_key(span));
                    }
                }
            }
        });
        LetTypes.item(item);
        WriteTypeArguments(&decisions.type_arguments).item(item);
        decisions.rewrites.write_casts(item);
        decisions.rewrites.write_loops_and_constructors(item);
    }
    decisions.calls
}

fn read_method(
    fact: &TemplateFact,
    types: &[Option<Type>],
    methods: &[String],
) -> Option<ast::MethodCallee> {
    let ty = |index: &usize| types.get(*index).cloned().flatten();
    let (name, choice) = match fact {
        TemplateFact::Method { name, declaration, type_arguments, signature } => {
            let method = ast::DeclaredMethod {
                declaration: methods.get(*declaration)?.clone(),
                type_arguments: type_arguments.iter().map(ty).collect::<Option<_>>()?,
                signature: ty(signature)?,
            };
            (name, ast::MethodChoice::Declared(method))
        }
        TemplateFact::BoundMethod {
            name,
            receiver,
            is_static,
            of_trait,
            of_trait_args,
            arguments,
            type_arguments,
        } => {
            let type_arguments =
                type_arguments.iter().map(|(param, argument)| Some((param.clone(), ty(argument)?)));
            let method = ast::BoundMethod {
                receiver: ty(receiver)?,
                is_static: *is_static,
                of_trait: of_trait.clone(),
                of_trait_args: of_trait_args.iter().map(ty).collect::<Option<_>>()?,
                arguments: arguments.iter().map(ty).collect::<Option<_>>()?,
                type_arguments: type_arguments.collect::<Option<_>>()?,
            };
            (name, ast::MethodChoice::Bound(method))
        }
        _ => return None,
    };
    Some(ast::MethodCallee { name: name.clone(), choice })
}

/// `let x = value;` declares `x` with the type that checking gave the value.
struct LetTypes;

impl VisitMut for LetTypes {
    fn local(&mut self, binding: &mut ast::LetStatement) {
        walk_local_mut(self, binding);
        if binding.type_annotation.is_none() {
            binding.type_annotation = binding.initializer.as_ref().and_then(|value| value.ty.get());
        }
    }
}

fn each_expression(item: &ast::Item, visit: impl FnMut(&ast::Expression)) {
    struct Each<F>(F);
    impl<'ast, F: FnMut(&ast::Expression)> Visit<'ast> for Each<F> {
        fn expression(&mut self, expr: &'ast ast::Expression) {
            (self.0)(expr);
            walk_expression(self, expr);
        }
    }
    Each(visit).item(item);
}

/// Counts the expressions met at each place.
#[derive(Default)]
struct Places(HashMap<(u32, usize, usize), usize>);

impl Places {
    fn copy(&mut self, span: Span) -> usize {
        let count = self.0.entry((span.file, span.start, span.end)).or_default();
        *count += 1;
        *count - 1
    }
}

impl Decisions {
    /// A type that cannot be read leaves the expression as it is.
    fn read(&mut self, fact: &TemplateFact, site: CallSiteKey) -> Option<()> {
        let ty = |key: &String| Type::from_canonical_key(key).ok();
        match fact {
            TemplateFact::NumericCast(_)
            | TemplateFact::CheckedMath(_)
            | TemplateFact::Type(_)
            | TemplateFact::Method { .. }
            | TemplateFact::BoundMethod { .. } => {}
            TemplateFact::Call { parameters, return_type, type_arguments } => {
                self.calls.insert(site, (types(parameters)?, ty(return_type)?));
                if !type_arguments.is_empty() {
                    self.type_arguments
                        .insert(site, types(type_arguments)?.iter().map(Type::to_ast).collect());
                }
            }
            TemplateFact::Loop { iterator, item } => {
                let item = match item {
                    Some(item) => Some(ty(item)?.to_ast()),
                    None => None,
                };
                self.rewrites
                    .loops
                    .insert(site, IterationType { iterator: ty(iterator)?.to_ast(), item });
            }
            TemplateFact::Constructor { enum_name, variant, generics } => {
                let generics = types(generics)?.iter().map(Type::to_ast).collect();
                let (enum_name, variant) = (enum_name.clone(), variant.clone());
                self.rewrites
                    .constructors
                    .insert(site, BareConstructorRewrite { enum_name, variant, generics });
            }
            TemplateFact::Cast { from, to } => {
                self.rewrites.casts.insert(site, (ty(from)?, ty(to)?));
            }
        }
        Some(())
    }
}

/// Writes the type arguments of calls out: nothing infers them in the importer.
struct WriteTypeArguments<'a>(&'a HashMap<CallSiteKey, Vec<ast::Type>>);

impl VisitMut for WriteTypeArguments<'_> {
    fn expression(&mut self, expr: &mut ast::Expression) {
        if let ast::ExpressionKind::Call { function, .. } = expr.kind.as_mut()
            && let Some(generics) = self.0.get(&site_key(expr.span))
        {
            write_type_arguments(function, generics);
        }
        walk_expression_mut(self, expr);
    }
}
