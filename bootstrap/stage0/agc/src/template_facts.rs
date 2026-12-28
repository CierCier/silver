//! What type checking decided about the bodies that a module publishes as
//! source. An importer parses them again but does not check them.

use rustc_hash::{FxHashMap as HashMap};
use serde::{Deserialize, Serialize};

use crate::lexer::Span;
use crate::parser::ast;
use crate::parser::visit::{Visit, VisitMut, walk_expression, walk_expression_mut, walk_local_mut};
use crate::semantic::typeck::{BareConstructorRewrite, CallSiteKey, IterationType, Rewrites, TypeChecker, site_key, write_type_arguments};
use crate::types::Type;

/// Where in the published templates an expression is.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct TemplateSite {
    /// The index of the template.
    pub template: usize,
    /// Where the expression is written: a template, which is another one if a
    /// macro made the expression, and the start and end in its text.
    pub place: (usize, usize, usize),
    /// How many expressions with the same place come before this one in the
    /// template: each use of a macro makes one.
    pub copy: usize,
}

/// What the checker decided about the published templates.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct TemplateFacts {
    /// The types that expressions have, which `TemplateFact::Type` counts.
    types: Vec<String>,
    facts: Vec<(TemplateSite, TemplateFact)>,
}

/// Types are canonical keys.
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
    /// What a `for in` loop iterates with, and the type it binds.
    Loop { iterator: String, item: Option<String> },
    /// `Some(x)` and the like, without their enum.
    Constructor { enum_name: String, variant: String, generics: Vec<String> },
    /// A user-defined cast that converts a stored value on its own.
    Cast { from: String, to: String },
    NumericCast(ast::NumericCast),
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

/// The facts about the expressions in `templates`, as they are before
/// `rewrites` change them.
pub fn collect(templates: &[&ast::Item], checker: &TypeChecker, rewrites: &Rewrites) -> TemplateFacts {
    let mut types = Vec::new();
    let mut indices: HashMap<String, usize> = HashMap::default();
    let mut facts = Vec::new();
    for (template, item) in templates.iter().enumerate() {
        let mut places = Places::default();
        each_expression(item, |expr| {
            let copy = places.copy(expr.span);
            let written = templates.iter().position(|item| {
                item.span.file == expr.span.file && item.span.start <= expr.span.start && expr.span.end <= item.span.end
            });
            let Some(written) = written else { return };
            let start = templates[written].span.start;
            let place = (written, expr.span.start - start, expr.span.end - start);
            let mut add = |fact| facts.push((TemplateSite { template, place, copy }, fact));
            if let Some(key) = expr.ty.get().and_then(|ty| key(&Type::from_ast(&ty))) {
                let index = *indices.entry(key).or_insert_with_key(|key| {
                    types.push(key.clone());
                    types.len() - 1
                });
                add(TemplateFact::Type(index));
            }
            if let Some(cast) = expr.ty.numeric_cast.borrow().as_deref() {
                add(TemplateFact::NumericCast(cast.clone()));
            }
            decisions_at(expr, checker, rewrites).into_iter().flatten().for_each(add);
        });
    }
    TemplateFacts { types, facts }
}

fn decisions_at(expr: &ast::Expression, checker: &TypeChecker, rewrites: &Rewrites) -> [Option<TemplateFact>; 4] {
    let site = site_key(expr.span);
    let is_call = matches!(expr.kind.as_ref(), ast::ExpressionKind::Call { .. });
    let call = checker.resolved_callables().get(&site).filter(|call| is_call && !call.identity.is_method);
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
    let cast = rewrites.casts.get(&site).and_then(|(from, to)| Some(TemplateFact::Cast { from: key(from)?, to: key(to)? }));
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

/// Writes `facts` into `templates`, each given with its index. `files` holds
/// the file that each template was parsed as.
pub fn apply(templates: &mut [(usize, ast::Item)], files: &[u32], facts: &TemplateFacts) -> ChosenCalls {
    let types: Vec<Option<ast::Type>> =
        facts.types.iter().map(|key| Type::from_canonical_key(key).ok().map(|ty| ty.to_ast())).collect();
    let mut by_site: HashMap<&TemplateSite, Vec<&TemplateFact>> = HashMap::default();
    for (site, fact) in &facts.facts {
        by_site.entry(site).or_default().push(fact);
    }
    let files: HashMap<u32, usize> = files.iter().enumerate().rev().map(|(index, file)| (*file, index)).collect();
    let mut decisions = Decisions::default();
    for (template, item) in templates {
        let mut places = Places::default();
        each_expression(item, |expr| {
            let span = expr.span;
            let copy = places.copy(span);
            let Some(written) = files.get(&span.file) else { return };
            let site = TemplateSite { template: *template, place: (*written, span.start, span.end), copy };
            for fact in by_site.get(&site).into_iter().flatten() {
                if let TemplateFact::Type(index) = fact {
                    if let Some(Some(ty)) = types.get(*index) {
                        expr.ty.set(ty.clone());
                    }
                } else if let TemplateFact::NumericCast(cast) = fact {
                    *expr.ty.numeric_cast.borrow_mut() = Some(Box::new(cast.clone()));
                } else {
                    decisions.read(fact, site_key(span));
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
            TemplateFact::Type(_) | TemplateFact::NumericCast(_) => {}
            TemplateFact::Call { parameters, return_type, type_arguments } => {
                self.calls.insert(site, (types(parameters)?, ty(return_type)?));
                if !type_arguments.is_empty() {
                    self.type_arguments.insert(site, types(type_arguments)?.iter().map(Type::to_ast).collect());
                }
            }
            TemplateFact::Loop { iterator, item } => {
                let item = match item {
                    Some(item) => Some(ty(item)?.to_ast()),
                    None => None,
                };
                self.rewrites.loops.insert(site, IterationType { iterator: ty(iterator)?.to_ast(), item });
            }
            TemplateFact::Constructor { enum_name, variant, generics } => {
                let generics = types(generics)?.iter().map(Type::to_ast).collect();
                let (enum_name, variant) = (enum_name.clone(), variant.clone());
                self.rewrites.constructors.insert(site, BareConstructorRewrite { enum_name, variant, generics });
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
