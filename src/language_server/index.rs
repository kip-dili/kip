use std::collections::{BTreeSet, HashMap, HashSet};
use std::fmt::Write as _;
use std::path::Path;

use serde_json::{Value, json};

use crate::ast::{
    Case, Clause, Expression, ExpressionKind, Identifier, Name, Parameter, Pattern, PatternKind,
    Statement, Type, TypeKind,
};
use crate::engine::{BUILTIN_ROOT, SourceStatement};
use crate::names::NameResolver;
use crate::render::Renderer;
use crate::source::{LineIndex, Span};
use crate::typecheck::{CallTarget, Checked, ResolvedCall, Term};

use super::reorder::{ReorderSite, flat_call};
use super::{position_json, uri::file_uri};

#[derive(Clone)]
struct Symbol {
    label: String,
    hover: Option<String>,
    definition: Value,
    type_name: Option<String>,
    declaration: Option<(usize, Span)>,
    inputs: Option<Vec<Input>>,
}

#[derive(Clone)]
struct Input {
    name: Option<Identifier>,
    case: Case,
    type_name: Option<String>,
}

#[derive(Clone)]
pub(super) struct Occurrence {
    pub span: Span,
    pub hover: Option<String>,
    pub definition: Option<Value>,
    pub type_name: Option<String>,
    pub binding: bool,
}

#[derive(Clone, Default)]
pub(super) struct Index {
    symbols: HashMap<Identifier, Vec<Symbol>>,
    occurrences: HashMap<String, Vec<Occurrence>>,
    types: HashMap<String, Value>,
    labels: BTreeSet<String>,
    reorder_sites: HashMap<String, Vec<ReorderSite>>,
    current_definition: Option<Value>,
}

impl Index {
    pub fn build(
        statements: &[SourceStatement],
        resolver: &mut NameResolver<'_>,
        checked: &[Option<Checked>],
    ) -> Self {
        Self::build_with_base(statements, resolver, checked, &Self::default(), 0, None)
    }

    pub fn build_with_base(
        statements: &[SourceStatement],
        resolver: &mut NameResolver<'_>,
        checked: &[Option<Checked>],
        base: &Index,
        unit_offset: usize,
        primary_uri: Option<&str>,
    ) -> Self {
        debug_assert_eq!(statements.len(), checked.len());
        let mut index = Self {
            symbols: base.symbols.clone(),
            types: base.types.clone(),
            labels: base.labels.clone(),
            ..Self::default()
        };
        let analysis = checked
            .iter()
            .map(|checked| Analysis::new(checked.as_ref()))
            .collect::<Vec<_>>();
        let mut renderer = Renderer::new(resolver);
        let mut sites = HashMap::new();
        for (id, (unit, analysis)) in statements.iter().zip(&analysis).enumerate() {
            let site = sites
                .entry(unit.path.as_path())
                .or_insert_with(|| Site::new(unit, primary_uri));
            index.register(
                site,
                &unit.statement,
                &analysis.types,
                &mut renderer,
                unit_offset + id,
            );
        }
        for (unit, analysis) in statements.iter().zip(&analysis) {
            index.walk(
                &sites[unit.path.as_path()],
                &unit.statement,
                analysis,
                &mut renderer,
            );
        }
        index
    }

    fn register(
        &mut self,
        site: &Site<'_>,
        statement: &Statement,
        types: &ReferenceTypes<'_>,
        renderer: &mut Renderer<'_, '_>,
        unit: usize,
    ) {
        match statement {
            Statement::Function {
                name,
                parameters,
                result,
                infinitive,
                clauses,
            } => {
                let signature = renderer.signature(&name.identifier, parameters, *infinitive);
                let explicit_name = result.as_ref().and_then(type_name);
                let inferred = clauses
                    .iter()
                    .find_map(|clause| last_result_type(&clause.body, types));
                let type_name = explicit_name
                    .or(inferred)
                    .or_else(|| infinitive.then_some("bitim".into()));
                let result = result
                    .as_ref()
                    .map(|ty| renderer.type_text(ty, Case::Nominative, true))
                    .or_else(|| {
                        type_name.as_ref().map(|ty| {
                            let name = Identifier::from_qualified(ty);
                            renderer.inflect_name(&name, Case::Possessive)
                        })
                    });
                let hover = with_result(signature, result.as_deref());
                self.global(
                    site,
                    name,
                    Some(hover),
                    type_name,
                    Some(function_inputs(parameters)),
                    unit,
                );
            }
            Statement::PrimitiveFunction {
                name,
                parameters,
                result,
                infinitive,
            } => {
                let signature = renderer.signature(&name.identifier, parameters, *infinitive);
                let result_text = renderer.type_text(result, Case::Nominative, true);
                self.global(
                    site,
                    name,
                    Some(with_result(signature, Some(&result_text))),
                    type_name(result),
                    Some(function_inputs(parameters)),
                    unit,
                );
            }
            Statement::Value { name, ty, value } => {
                let ty = ty
                    .as_ref()
                    .and_then(type_name)
                    .or_else(|| expression_type(value));
                let hover = ty.as_ref().map(|ty| format!("{} {ty}", name.identifier));
                self.global(site, name, hover, ty, None, unit);
            }
            Statement::Type {
                name, constructors, ..
            } => {
                let ty = name.identifier.to_string();
                self.types
                    .insert(ty.clone(), site.location(name.annotation.span));
                self.global(site, name, Some(ty.clone()), None, None, unit);
                for constructor in constructors {
                    let details = constructor
                        .fields
                        .iter()
                        .map(|field| renderer.type_text(field, Case::Nominative, false))
                        .collect::<Vec<_>>()
                        .join(" ");
                    self.global(
                        site,
                        &constructor.name,
                        Some(format!(
                            "{details} {} {}",
                            constructor.name.identifier,
                            renderer.inflect_name(&name.identifier, Case::Possessive)
                        )),
                        Some(ty.clone()),
                        Some(
                            constructor
                                .fields
                                .iter()
                                .map(|field| Input {
                                    name: None,
                                    case: field.annotation.case,
                                    type_name: type_name(field),
                                })
                                .collect(),
                        ),
                        unit,
                    );
                }
            }
            Statement::PrimitiveType { name, .. } => {
                let ty = name.identifier.to_string();
                self.types
                    .insert(ty.clone(), site.location(name.annotation.span));
                self.global(site, name, Some(ty), None, None, unit);
            }
            Statement::Import { .. } | Statement::Expression(_) => (),
        }
    }

    fn global(
        &mut self,
        site: &Site<'_>,
        name: &Name,
        hover: Option<String>,
        type_name: Option<String>,
        inputs: Option<Vec<Input>>,
        unit: usize,
    ) {
        let symbol = Symbol {
            label: name.identifier.to_string(),
            hover,
            definition: site.location(name.annotation.span),
            type_name,
            declaration: Some((unit, name.annotation.span)),
            inputs,
        };
        self.labels.insert(symbol.label.clone());
        self.symbols
            .entry(name.identifier.clone())
            .or_default()
            .push(symbol.clone());
        self.use_symbol(site, name.annotation.span, &symbol);
    }

    fn walk(
        &mut self,
        site: &Site<'_>,
        statement: &Statement,
        analysis: &Analysis<'_>,
        renderer: &mut Renderer<'_, '_>,
    ) {
        match statement {
            Statement::Function {
                name,
                parameters,
                clauses,
                ..
            } => {
                self.current_definition = Some(site.location(name.annotation.span));
                let mut scope = HashMap::new();
                for parameter in parameters {
                    let rendered = renderer.type_text(&parameter.ty, Case::Nominative, false);
                    let ty = type_name(&parameter.ty);
                    self.bind(
                        site,
                        &mut scope,
                        &parameter.name.identifier,
                        parameter.name.annotation.span,
                        ty,
                        Some(rendered),
                    );
                    self.type_occurrences(site, &parameter.ty);
                }
                for clause in clauses {
                    self.clause(site, clause, &scope, None, analysis);
                }
                self.current_definition = None;
            }
            Statement::PrimitiveFunction {
                parameters, result, ..
            } => {
                self.type_occurrences(site, result);
                for parameter in parameters {
                    self.type_occurrences(site, &parameter.ty);
                }
            }
            Statement::Value { value, .. } | Statement::Expression(value) => {
                self.expression(site, value, &HashMap::new(), analysis, None);
            }
            Statement::Type { constructors, .. } => {
                for constructor in constructors {
                    for field in &constructor.fields {
                        self.type_occurrences(site, field);
                    }
                }
            }
            _ => (),
        }
    }

    fn type_occurrences(&mut self, site: &Site<'_>, ty: &Type) {
        match &ty.kind {
            TypeKind::Function(domain, result) => {
                self.type_occurrences(site, domain);
                self.type_occurrences(site, result);
            }
            TypeKind::Application(ctor, parameters) => {
                for param in parameters {
                    self.type_occurrences(site, param);
                }
                self.type_occurrences(site, ctor);
            }
            _ => {
                if let Some(name) = type_name(ty) {
                    let definition = self.types.get(&name).cloned();
                    self.push(
                        site,
                        Occurrence {
                            span: ty.annotation.span,
                            hover: Some(name.clone()),
                            definition,
                            type_name: Some(name),
                            binding: false,
                        },
                    );
                }
            }
        }
    }

    fn expression(
        &mut self,
        site: &Site<'_>,
        expression: &Expression,
        scope: &Scope,
        analysis: &Analysis<'_>,
        arguments: Option<&[Expression]>,
    ) {
        let types = &analysis.types;
        let span = expression.annotation.span;
        match &expression.kind {
            ExpressionKind::Reference { .. } => {
                if let Some(call) = analysis.calls.get(&std::ptr::from_ref(expression).addr())
                    && let CallTarget::Definition {
                        unit,
                        declaration,
                        name,
                        order,
                    } = &call.target
                    && let Some(symbol) = self.symbols.get(name).and_then(|symbols| {
                        symbols
                            .iter()
                            .find(|symbol| symbol.declaration == Some((*unit, *declaration)))
                    })
                {
                    let mut item = occurrence(span, symbol);
                    item.type_name = term_type_name(&call.result).or(item.type_name);
                    if let (Some(hover), Some(inputs), Some(arguments)) = (
                        &mut item.hover,
                        &symbol.inputs,
                        arguments.filter(|args| !args.is_empty()),
                    ) {
                        append_argument_mapping(hover, inputs, arguments, order, types);
                        if let Some(candidate) =
                            flat_call(site.source, expression, arguments, order)
                        {
                            self.reorder_sites
                                .entry(site.uri.clone())
                                .or_default()
                                .push(candidate);
                        }
                    }
                    self.push(site, item);
                    return;
                }
                let mut names = crate::names::reference_names(expression);
                names.extend(types.get(&span).map(|(name, _)| (*name).clone()));
                if let Some(local) = names.iter().find_map(|name| scope.get(name)) {
                    self.use_symbol(site, span, local);
                } else if let Some(symbol) = self
                    .resolve_symbol(&names, arguments, scope, types, (span, &site.uri))
                    .cloned()
                {
                    let mut item = occurrence(span, &symbol);
                    if let Some((_, ty)) = types.get(&span) {
                        item.type_name = term_type_name(ty).or(item.type_name);
                    }
                    self.push(site, item);
                } else if let Some((_, ty)) = types.get(&span) {
                    self.push(
                        site,
                        Occurrence {
                            span,
                            hover: Some(ty.to_string()),
                            definition: None,
                            type_name: term_type_name(ty),
                            binding: false,
                        },
                    );
                }
            }
            ExpressionKind::Literal(literal) => {
                let name = literal.primitive_type().spelling();
                self.push(
                    site,
                    Occurrence {
                        span,
                        hover: Some(name.to_owned()),
                        definition: None,
                        type_name: Some(name.to_owned()),
                        binding: false,
                    },
                );
            }
            ExpressionKind::Apply {
                function,
                arguments,
            } => {
                self.expression(site, function, scope, analysis, Some(arguments));
                for argument in arguments {
                    self.expression(site, argument, scope, analysis, None);
                }
            }
            ExpressionKind::List(items) => {
                for item in items {
                    self.expression(site, item, scope, analysis, None);
                }
                self.push(
                    site,
                    Occurrence {
                        span,
                        hover: Some("liste".into()),
                        definition: None,
                        type_name: Some("liste".into()),
                        binding: false,
                    },
                );
            }
            ExpressionKind::Sequence(left, right) => {
                self.expression(site, left, scope, analysis, None);
                if let ExpressionKind::Bind { name, value } = &left.kind {
                    let mut extended = scope.clone();
                    let typing = expression_type(value).or_else(|| {
                        let key = match &value.kind {
                            ExpressionKind::Apply { function, .. } => function.annotation.span,
                            _ => value.annotation.span,
                        };
                        types.get(&key).and_then(|(_, term)| term_type_name(term))
                    });
                    self.bind(
                        site,
                        &mut extended,
                        &name.identifier,
                        name.annotation.span,
                        typing.clone(),
                        typing,
                    );
                    self.expression(site, right, &extended, analysis, None);
                } else {
                    self.expression(site, right, scope, analysis, None);
                }
            }
            ExpressionKind::Bind { value, .. } => {
                self.expression(site, value, scope, analysis, None)
            }
            ExpressionKind::Ascribe(ty, subexpression) => {
                self.type_occurrences(site, ty);
                self.expression(site, subexpression, scope, analysis, None);
            }
            ExpressionKind::Match { scrutinee, clauses } => {
                self.expression(site, scrutinee, scope, analysis, None);
                let subject = crate::names::reference_names(scrutinee)
                    .iter()
                    .find_map(|name| scope.get(name).and_then(|symbol| symbol.hover.clone()))
                    .or_else(|| expression_type(scrutinee))
                    .or_else(|| {
                        types
                            .get(&scrutinee.annotation.span)
                            .map(|(_, term)| term.to_string())
                    });
                for clause in clauses {
                    self.clause(site, clause, scope, subject.as_deref(), analysis);
                }
            }
        }
    }

    fn clause(
        &mut self,
        site: &Site<'_>,
        clause: &Clause,
        scope: &Scope,
        ty: Option<&str>,
        analysis: &Analysis<'_>,
    ) {
        let mut locals = scope.clone();
        self.pattern(site, &clause.pattern, &mut locals, ty, &analysis.types);
        self.expression(site, &clause.body, &locals, analysis, None);
    }

    fn pattern(
        &mut self,
        site: &Site<'_>,
        pattern: &Pattern,
        scope: &mut Scope,
        ty: Option<&str>,
        types: &ReferenceTypes<'_>,
    ) {
        let span = pattern.annotation.span;
        let inferred = types.get(&span).and_then(|(_, term)| term_type_name(term));
        let subject = ty;
        let ty = inferred.as_deref().or(subject);
        match &pattern.kind {
            PatternKind::Variable(name) => {
                if name.qualifiers.is_empty()
                    && matches!(name.name.as_ref(), "bu" | "şu" | "o")
                    && let Some(parameter) = scope.get(name)
                {
                    self.use_symbol(site, span, parameter);
                } else {
                    self.bind(
                        site,
                        scope,
                        name,
                        span,
                        ty.map(str::to_owned),
                        ty.map(str::to_owned),
                    );
                }
            }
            PatternKind::Constructor(name, children) => {
                if let Some(symbol) = self
                    .symbols
                    .get(name)
                    .and_then(|options| options.last())
                    .cloned()
                {
                    let mut occurrence = occurrence(site.last_word(span), &symbol);
                    if let Some(ty) = subject
                        .map(str::to_owned)
                        .or_else(|| types.get(&span).map(|(_, term)| term.to_string()))
                    {
                        occurrence.hover = Some(format!(
                            "{}\n{ty}",
                            occurrence.hover.as_deref().unwrap_or_default()
                        ));
                    }
                    self.push(site, occurrence);
                }
                for child in children {
                    self.pattern(site, child, scope, None, types);
                }
            }
            PatternKind::List(items) => {
                for item in items {
                    self.pattern(site, item, scope, ty, types);
                }
            }
            PatternKind::Literal(literal) => {
                let ty = literal.primitive_type().spelling();
                self.push(
                    site,
                    Occurrence {
                        span,
                        hover: Some(ty.into()),
                        definition: None,
                        type_name: Some(ty.into()),
                        binding: false,
                    },
                );
            }
            PatternKind::Wildcard => (),
        }
    }

    fn bind(
        &mut self,
        site: &Site<'_>,
        scope: &mut Scope,
        name: &Identifier,
        span: Span,
        ty: Option<String>,
        hover: Option<String>,
    ) {
        let symbol = Symbol {
            label: name.to_string(),
            hover: hover.or_else(|| Some(name.to_string())),
            definition: site.location(span),
            type_name: ty,
            declaration: None,
            inputs: None,
        };
        scope.insert(name.clone(), symbol.clone());
        let mut bound = occurrence(span, &symbol);
        bound.binding = true;
        self.push(site, bound);
    }

    fn resolve_symbol(
        &self,
        choices: &[Identifier],
        arguments: Option<&[Expression]>,
        scope: &Scope,
        types: &ReferenceTypes<'_>,
        location: (Span, &str),
    ) -> Option<&Symbol> {
        let (span, current_uri) = location;
        let mut seen = HashSet::new();
        let variants = choices
            .iter()
            .filter(|name| seen.insert(*name))
            .flat_map(|name| {
                self.symbols
                    .get(name)
                    .into_iter()
                    .flat_map(|symbols| symbols.iter())
            });
        let actual = arguments
            .map(|args| {
                args.iter()
                    .filter_map(|argument| {
                        last_result_type(argument, types).or_else(|| {
                            let ExpressionKind::Reference {
                                identifier,
                                candidates,
                            } = &argument.kind
                            else {
                                return None;
                            };
                            std::iter::once(identifier)
                                .chain(candidates.iter().map(|(name, _)| name))
                                .find_map(|name| {
                                    scope.get(name).and_then(|symbol| symbol.type_name.clone())
                                })
                        })
                    })
                    .collect::<Vec<_>>()
            })
            .unwrap_or_default();
        let expected_result = types.get(&span).and_then(|(_, term)| term_type_name(term));
        variants.min_by_key(|symbol| {
            let arity = arguments.map_or(0, |arguments| {
                usize::from(symbol.inputs.as_ref().map(Vec::len) != Some(arguments.len()))
            });
            let mismatches = actual
                .iter()
                .filter(|ty| {
                    !symbol
                        .inputs
                        .iter()
                        .flatten()
                        .any(|input| input.type_name.as_ref() == Some(*ty))
                })
                .count();
            let result = usize::from(
                expected_result
                    .as_ref()
                    .is_some_and(|actual| symbol.type_name.as_ref() != Some(actual)),
            );
            let foreign = usize::from(symbol.definition["uri"].as_str() != Some(current_uri));
            let other = usize::from(self.current_definition.as_ref() != Some(&symbol.definition));
            (arity, mismatches, other, result, foreign)
        })
    }

    fn use_symbol(&mut self, site: &Site<'_>, span: Span, symbol: &Symbol) {
        self.push(site, occurrence(span, symbol));
    }

    fn push(&mut self, site: &Site<'_>, occurrence: Occurrence) {
        if occurrence.span.start < occurrence.span.end {
            self.occurrences
                .entry(site.uri.clone())
                .or_default()
                .push(occurrence);
        }
    }

    pub fn occurrences(&self, uri: &str) -> impl Iterator<Item = &Occurrence> {
        self.occurrences
            .get(uri)
            .or_else(|| {
                let path = super::uri_path(uri)?;
                self.occurrences.iter().find_map(|(key, entries)| {
                    (super::uri_path(key).as_ref() == Some(&path)).then_some(entries)
                })
            })
            .into_iter()
            .flatten()
    }

    pub fn at(&self, uri: &str, offset: usize) -> Option<&Occurrence> {
        self.occurrences(uri)
            .filter(|item| item.span.start <= offset && offset < item.span.end)
            .min_by_key(|item| item.span.end - item.span.start)
            .or_else(|| {
                self.occurrences(uri)
                    .filter(|item| {
                        offset.saturating_sub(item.span.end) <= 1 && item.span.end <= offset
                    })
                    .max_by_key(|item| item.span.end)
            })
    }

    pub fn type_location(&self, name: &str) -> Option<&Value> {
        self.types.get(name)
    }

    pub fn completions(&self) -> impl Iterator<Item = &str> {
        self.labels.iter().map(String::as_str)
    }

    pub fn reorder_site(&self, uri: &str, path: &Path, selection: Span) -> Option<ReorderSite> {
        self.reorder_sites
            .get(uri)
            .or_else(|| self.reorder_sites.get(&path_uri(path)))?
            .iter()
            .filter(|candidate| {
                let span = candidate.span;
                if selection.start == selection.end {
                    span.start <= selection.start && selection.start < span.end
                } else {
                    span.start < selection.end && selection.start < span.end
                }
            })
            .min_by_key(|candidate| candidate.span.end - candidate.span.start)
            .copied()
    }

    pub fn snapshot(&self, uri: &str) -> Value {
        let occurrences = self
            .occurrences(uri)
            .map(|item| {
                json!({
                    "start": item.span.start,
                    "end": item.span.end,
                    "hover": item.hover,
                    "definition": item.definition,
                    "type": item.type_name,
                "binding": item.binding,
                })
            })
            .collect::<Vec<_>>();
        let sites = self.reorder_sites.get(uri).or_else(|| {
            let path = super::uri_path(uri)?;
            self.reorder_sites.get(&path_uri(&path))
        });
        json!({ "occurrences": occurrences, "types": self.types, "labels": self.labels, "reorderSites": sites })
    }

    pub fn restore(uri: String, text: &str, snapshot: Value) -> Option<Self> {
        let types = serde_json::from_value(snapshot.get("types")?.clone()).ok()?;
        let labels = serde_json::from_value(snapshot.get("labels")?.clone()).ok()?;
        let occurrences = snapshot
            .get("occurrences")?
            .as_array()?
            .iter()
            .map(|item| {
                let start = usize::try_from(item["start"].as_u64()?).ok()?;
                let end = usize::try_from(item["end"].as_u64()?).ok()?;
                if start > end || !text.is_char_boundary(start) || !text.is_char_boundary(end) {
                    return None;
                }
                Some(Occurrence {
                    span: Span::new(start, end),
                    hover: item["hover"].as_str().map(str::to_owned),
                    definition: item
                        .get("definition")
                        .filter(|value| value.is_object())
                        .cloned(),
                    type_name: item["type"].as_str().map(str::to_owned),
                    binding: item["binding"].as_bool().unwrap_or_default(),
                })
            })
            .collect::<Option<Vec<_>>>()?;
        let reorder_sites =
            serde_json::from_value::<Option<Vec<ReorderSite>>>(snapshot["reorderSites"].clone())
                .ok()?
                .unwrap_or_default();
        let reorder_sites = reorder_sites
            .into_iter()
            .filter(|site| site.valid_for(text))
            .collect();
        Some(Self {
            types,
            labels,
            reorder_sites: HashMap::from([(uri.clone(), reorder_sites)]),
            occurrences: HashMap::from([(uri, occurrences)]),
            ..Self::default()
        })
    }
}

type Scope = HashMap<Identifier, Symbol>;
type ReferenceTypes<'a> = HashMap<Span, (&'a Identifier, &'a Term)>;

#[derive(Default)]
struct Analysis<'a> {
    types: ReferenceTypes<'a>,
    calls: HashMap<usize, &'a ResolvedCall>,
}

impl<'a> Analysis<'a> {
    fn new(checked: Option<&'a Checked>) -> Self {
        let Some(checked) = checked else {
            return Self::default();
        };
        Self {
            types: checked
                .references
                .iter()
                .map(|reference| (reference.span, (&reference.name, &reference.ty)))
                .collect(),
            calls: checked.calls.iter().map(|call| (call.site, call)).collect(),
        }
    }
}

struct Site<'a> {
    uri: String,
    source: &'a str,
    lines: LineIndex,
}

impl<'a> Site<'a> {
    fn new(unit: &'a SourceStatement, primary_uri: Option<&str>) -> Self {
        Self {
            uri: primary_uri
                .filter(|_| unit.primary)
                .map_or_else(|| path_uri(&unit.path), str::to_owned),
            source: &unit.source,
            lines: LineIndex::new(&unit.source),
        }
    }

    fn location(&self, span: Span) -> Value {
        json!({
            "uri": self.uri,
            "range": {
                "start": position_json(self.lines.position(self.source, span.start)),
                "end": position_json(self.lines.position(self.source, span.end)),
            },
        })
    }

    fn last_word(&self, span: Span) -> Span {
        let text = &self.source[span.range()];
        let offset = text.rfind(char::is_whitespace).map_or(0, |start| {
            start + text[start..].chars().next().unwrap().len_utf8()
        });
        Span::new(span.start + offset, span.end)
    }
}

pub(super) fn path_uri(path: &Path) -> String {
    if let Ok(relative) = path.strip_prefix(BUILTIN_ROOT) {
        let local = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("lib")
            .join(relative);
        return file_uri(&local);
    }
    file_uri(path)
}

fn occurrence(span: Span, symbol: &Symbol) -> Occurrence {
    Occurrence {
        span,
        hover: symbol.hover.clone().or_else(|| Some(symbol.label.clone())),
        definition: Some(symbol.definition.clone()),
        type_name: symbol.type_name.clone(),
        binding: false,
    }
}

fn function_inputs(parameters: &[Parameter]) -> Vec<Input> {
    parameters
        .iter()
        .map(|parameter| Input {
            name: Some(parameter.name.identifier.clone()),
            case: parameter.ty.annotation.case,
            type_name: type_name(&parameter.ty),
        })
        .collect()
}

fn append_argument_mapping(
    hover: &mut String,
    inputs: &[Input],
    arguments: &[Expression],
    order: &[Option<usize>],
    types: &ReferenceTypes<'_>,
) {
    hover.push_str("\n\n**Tip denetiminde argüman eşleşmesi**\n\n");
    for (position, (input, argument)) in inputs.iter().zip(order).enumerate() {
        let label = input.name.as_ref().map_or_else(
            || format!("alan {}", position + 1),
            |name| format!("`{name}`"),
        );
        let expected = case_label(input.case);
        if let Some(index) = argument {
            let argument = &arguments[*index];
            let actual = case_label(argument.annotation.case);
            let _ = write!(
                hover,
                "- Argüman {} ({actual}) → {label} ({expected})",
                index + 1
            );
            if let Some((stem, _)) = types.get(&argument.annotation.span) {
                let _ = write!(hover, " · kök `{stem}`");
            }
            hover.push('\n');
        } else {
            let _ = writeln!(hover, "- {label} ({expected}) bu çağrıda verilmedi");
        }
    }
}

fn case_label(case: Case) -> &'static str {
    match case {
        Case::Nominative => "yalın",
        Case::Accusative => "belirtme",
        Case::Dative => "yönelme",
        Case::Locative => "bulunma",
        Case::Ablative => "ayrılma",
        Case::Genitive => "tamlayan",
        Case::Instrumental => "araç",
        Case::Conditional => "koşul",
        Case::Possessive => "iyelik",
    }
}

fn type_name(ty: &Type) -> Option<String> {
    match &ty.kind {
        TypeKind::Named(name) | TypeKind::Variable(name) | TypeKind::Rigid(name) => {
            Some(name.to_string())
        }
        TypeKind::Primitive(ty) => Some(ty.spelling().into()),
        TypeKind::Application(ctor, _) => type_name(ctor),
        TypeKind::Function(..) => None,
    }
}

fn term_type_name(term: &Term) -> Option<String> {
    match term {
        Term::Named(name, _) => Some(name.to_string()),
        Term::Primitive(ty) => Some(ty.spelling().into()),
        _ => None,
    }
}

fn expression_type(expression: &Expression) -> Option<String> {
    match &expression.kind {
        ExpressionKind::Literal(literal) => Some(literal.primitive_type().spelling().into()),
        ExpressionKind::List(_) => Some("liste".into()),
        ExpressionKind::Ascribe(ty, _) => type_name(ty),
        _ => None,
    }
}

fn with_result(signature: String, result: Option<&str>) -> String {
    let Some(ty) = result else { return signature };
    if let Some((args, name)) = signature.rsplit_once(' ') {
        format!("{args} ({name} {ty})")
    } else {
        format!("({signature} {ty})")
    }
}

fn last_result_type(expression: &Expression, references: &ReferenceTypes<'_>) -> Option<String> {
    expression_type(expression)
        .or_else(|| last_result(expression, references).and_then(term_type_name))
}

fn last_result<'a>(expression: &Expression, references: &ReferenceTypes<'a>) -> Option<&'a Term> {
    let span = match &expression.kind {
        ExpressionKind::Apply { function, .. } => function.annotation.span,
        ExpressionKind::Sequence(_, right) => return last_result(right, references),
        _ => expression.annotation.span,
    };
    references.get(&span).map(|(_, term)| *term)
}
