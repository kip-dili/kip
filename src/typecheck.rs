//! Type inference for case-marked, overloaded applications.
mod coverage;
mod terms;

use std::collections::{HashMap, HashSet};
use std::fmt;

use crate::ast::{
    Case, Clause, Expression, ExpressionKind, Identifier, Parameter, Pattern, PatternKind,
    Statement, Type, TypeKind,
};
use crate::names::{copula_root, infinitive_stem, reference_names, strip_bare_case_suffix};
use crate::source::Span;

use terms::Solver;
pub use terms::Term;

type Result<T> = std::result::Result<T, Box<TypeError>>;
type Locals = HashMap<Identifier, Term>;

#[derive(Debug, Clone)]
pub struct TypeError {
    pub span: Span,
    pub kind: TypeErrorKind,
    pub related: Option<Span>,
}

#[derive(Debug, Clone)]
pub enum TypeErrorKind {
    UnknownName(Identifier),
    UndefinedType(Identifier),
    NoOverload(Identifier),
    NoConstructor(Identifier),
    Ascription {
        expected: Term,
        found: Term,
    },
    Argument {
        expected: Term,
        found: Term,
    },
    Pattern {
        constructor: Identifier,
        expected: Term,
        found: Term,
    },
    IncompatibleBranches,
    Nonexhaustive(Vec<String>),
    PureEffect,
    InvalidBinding,
    InvalidReturnCase,
    UnimplementedPrimitive(Identifier),
}

impl fmt::Display for TypeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        use TypeErrorKind::*;
        match &self.kind {
            UnknownName(name) => write!(f, "Tip hatası: {name} tanınmıyor."),
            UndefinedType(name) => write!(
                f,
                "Sözdizim hatası: '{name}' tip parametresi tanımlanmamış."
            ),
            NoOverload(name) => write!(f, "Tip hatası: {name} için uygun bir tanım bulunamadı."),
            NoConstructor(name) => write!(f, "Tip hatası: {name} için uygun bir örnek bulunamadı."),
            Ascription { expected, found } => {
                write!(
                    f,
                    "Tip hatası: Tip ataması uyuşmuyor: beklenen tip {expected}, bulunan tip {found}"
                )
            }
            Argument { expected, found } => {
                write!(
                    f,
                    "Tip hatası: Argüman tipi uyuşmuyor: beklenen tip {expected}, bulunan tip {found}"
                )
            }
            Pattern {
                constructor,
                expected,
                found,
            } => {
                if matches!(expected, Term::Named(name, _) if name.name.as_ref() == "doğruluk") {
                    return f.write_str("Tip hatası: Örüntülerin tipi doğruluk olmalı; bu yüzden yalnızca doğru, yanlış yapkılarını kullanabilirsiniz.");
                }
                let found = if matches!(found,
                    Term::Named(name, args) if name.name.as_ref() == "liste"
                        && args.iter().any(|arg| matches!(arg, Term::Variable(_) | Term::Generic(_)))
                ) {
                    "öğe listesi".to_owned()
                } else {
                    found.to_string()
                };
                write!(
                    f,
                    "Tip hatası: {constructor} yapkısı {found} tipindendir, ancak burada {expected} bekleniyor"
                )
            }
            IncompatibleBranches => f.write_str("Tip hatası: dalların tipleri uyuşmuyor."),
            Nonexhaustive(missing) => write!(
                f,
                "Tip hatası: Eksik kalan örüntüler şunlar: {}.",
                missing.join(", ")
            ),
            PureEffect => f.write_str("Tip hatası: bu ifade etkili bağlamda kullanılmalı."),
            InvalidBinding => {
                f.write_str("Tip hatası: bağlama için -e hali ve bir devam ifadesi bekleniyor.")
            }
            InvalidReturnCase => f.write_str("Tip hatası: bu hal dönüş tipinde kullanılamaz."),
            UnimplementedPrimitive(name) => write!(
                f,
                "Tip hatası: {name} için yerleşik fonksiyon uygulanmamış."
            ),
        }
    }
}

impl std::error::Error for TypeError {}

#[derive(Debug, Clone, PartialEq, Eq)]
struct Signature {
    cases: Vec<Case>,
    ty: Term,
    effect: bool,
    constructor: bool,
    declaration: Span,
    unit: Option<CheckUnit>,
}

/// Distinguish statement identity from indices exposed to call-report consumers.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CheckUnit {
    Indexed(usize),
    Unindexed(usize),
}

impl CheckUnit {
    fn index(self) -> Option<usize> {
        match self {
            Self::Indexed(index) => Some(index),
            Self::Unindexed(_) => None,
        }
    }
}

#[derive(Debug, Clone)]
pub struct Reference {
    pub name: Identifier,
    pub ty: Term,
    pub span: Span,
}

#[derive(Debug, Clone, Default)]
pub struct Checker {
    values: HashMap<Identifier, Term>,
    signatures: HashMap<Identifier, Vec<Signature>>,
    types: HashMap<Identifier, usize>,
    constructors: HashMap<Identifier, Vec<Identifier>>,
    headers: HashMap<Identifier, Vec<FunctionHeader>>,
    unit: Option<CheckUnit>,
    unindexed_units: usize,
}

#[derive(Debug, Clone)]
pub struct FunctionHeader {
    pub name: Identifier,
    pub parameters: Vec<Parameter>,
    pub result: Option<Type>,
    pub infinitive: bool,
}

#[derive(Debug, Default)]
pub struct Checked {
    pub ty: Option<Term>,
    pub references: Vec<Reference>,
    #[cfg_attr(
        not(all(target_arch = "x86_64", target_os = "linux")),
        allow(dead_code)
    )]
    pub(crate) calls: Vec<ResolvedCall>,
}

#[derive(Debug)]
#[cfg_attr(
    not(all(target_arch = "x86_64", target_os = "linux")),
    allow(dead_code)
)]
pub(crate) struct ResolvedCall {
    // The standalone emitter keeps the checked syntax tree in place until emission.
    pub site: usize,
    pub target: CallTarget,
    pub result: Term,
}

#[derive(Debug)]
#[cfg_attr(
    not(all(target_arch = "x86_64", target_os = "linux")),
    allow(dead_code)
)]
pub(crate) enum CallTarget {
    Local(Identifier),
    Definition {
        unit: usize,
        declaration: Span,
        name: Identifier,
        order: Vec<Option<usize>>,
    },
}

pub(crate) struct OverloadFailure {
    pub name: Identifier,
    pub span: Span,
    pub arguments: Vec<(Span, Case)>,
    pub candidates: Vec<RejectedCandidate>,
}

pub(crate) struct RejectedCandidate {
    pub name: Identifier,
    pub unit: Option<usize>,
    pub declaration: Span,
    pub cases: Vec<Case>,
    pub signature: Term,
    pub order: Option<Vec<Option<usize>>>,
    pub reason: Rejection,
}

impl RejectedCandidate {
    fn new(
        name: &Identifier,
        signature: &Signature,
        order: Option<Vec<Option<usize>>>,
        reason: Rejection,
    ) -> Self {
        Self {
            name: name.clone(),
            unit: signature.unit.and_then(CheckUnit::index),
            declaration: signature.declaration,
            cases: signature.cases.clone(),
            signature: signature.ty.clone(),
            order,
            reason,
        }
    }
}

pub(crate) enum Rejection {
    Arity,
    Cases,
    AmbiguousAccusative,
    EffectfulInfinitive,
    PureContext,
    Type {
        argument: Option<usize>,
        error: Box<TypeError>,
    },
}

impl Checker {
    pub(crate) fn reserve_unindexed_units(&mut self, count: usize) -> usize {
        let offset = self.unindexed_units;
        self.unindexed_units += count;
        offset
    }

    pub(crate) fn predeclare_unit(&mut self, unit: CheckUnit, statement: &Statement) {
        self.unit = Some(unit);
        self.predeclare(statement);
        self.unit = None;
    }

    pub(crate) fn check_unit(&mut self, unit: CheckUnit, statement: &Statement) -> Result<Checked> {
        self.unit = Some(unit);
        let result = self.check(statement);
        self.unit = None;
        result
    }

    pub(crate) fn trace_failed_unit(
        &mut self,
        unit: CheckUnit,
        statement: &Statement,
        failures: &mut Vec<OverloadFailure>,
    ) {
        self.unit = Some(unit);
        let _ = self.check_inner::<true>(statement, Some(failures));
        self.unit = None;
    }

    pub fn headers(&self, name: &Identifier) -> &[FunctionHeader] {
        self.headers.get(name).map_or(&[], Vec::as_slice)
    }

    pub fn all_headers(&self) -> impl Iterator<Item = &FunctionHeader> {
        self.headers.values().flatten()
    }

    fn record_header(
        &mut self,
        name: &Identifier,
        parameters: &[Parameter],
        result: Option<Type>,
        infinitive: bool,
    ) {
        let header = FunctionHeader {
            name: name.clone(),
            parameters: parameters.to_vec(),
            result,
            infinitive,
        };
        let options = self.headers.entry(name.clone()).or_default();
        if let Some(index) = options
            .iter()
            .position(|old| old.parameters == header.parameters)
        {
            options[index] = header;
        } else {
            options.push(header);
        }
    }

    pub fn predeclare(&mut self, statement: &Statement) {
        if let Statement::Function {
            name,
            parameters,
            result,
            infinitive,
            ..
        } = statement
        {
            self.insert_signature(
                &name.identifier,
                signature(
                    name.annotation.span,
                    parameters,
                    result.as_ref(),
                    *infinitive,
                    None,
                    self.unit,
                ),
            );
        }
        if let Statement::Value { name, .. } = statement {
            self.values
                .entry(name.identifier.clone())
                .or_insert(Term::Generic(0));
        }
    }

    pub fn check(&mut self, statement: &Statement) -> Result<Checked> {
        self.check_inner::<false>(statement, None)
    }

    fn check_inner<const TRACE: bool>(
        &mut self,
        statement: &Statement,
        failures: Option<&mut Vec<OverloadFailure>>,
    ) -> Result<Checked> {
        let mut checked = Checked::default();
        match statement {
            Statement::Import { .. } => (),
            Statement::PrimitiveType { name, parameters } => {
                self.types.insert(name.identifier.clone(), parameters.len());
            }
            Statement::Type {
                name,
                parameters,
                constructors,
            } => {
                let parameters = parameters
                    .iter()
                    .filter_map(|parameter| match &parameter.kind {
                        TypeKind::Variable(name) => Some(name.clone()),
                        _ => None,
                    })
                    .collect::<Vec<_>>();
                let known = |ty: &Identifier| {
                    ty == &name.identifier || self.types.contains_key(ty) || parameters.contains(ty)
                };
                let mut definitions = Vec::new();
                for constructor in constructors {
                    let mut solver = Solver::default();
                    let mut vars = HashMap::new();
                    for ty in &constructor.fields {
                        validate_names(ty, &known)?;
                    }
                    let domains = constructor
                        .fields
                        .iter()
                        .map(|field| solver.declaration(field, &mut vars, false))
                        .collect::<Vec<_>>();
                    let result = Term::Named(
                        name.identifier.clone(),
                        parameters
                            .iter()
                            .map(|param| {
                                vars.entry(param.clone())
                                    .or_insert_with(|| solver.fresh())
                                    .clone()
                            })
                            .collect(),
                    );
                    let ty = solver.generalize(
                        &domains
                            .into_iter()
                            .rev()
                            .fold(result, |result, domain| Term::arrow(domain, result)),
                    );
                    definitions.push((
                        constructor.name.identifier.clone(),
                        Signature {
                            cases: constructor
                                .fields
                                .iter()
                                .map(|field| field.annotation.case)
                                .collect(),
                            ty,
                            effect: false,
                            constructor: true,
                            declaration: constructor.name.annotation.span,
                            unit: self.unit,
                        },
                    ));
                }
                self.types.insert(name.identifier.clone(), parameters.len());
                self.constructors.insert(
                    name.identifier.clone(),
                    definitions.iter().map(|(name, _)| name.clone()).collect(),
                );
                for (name, signature) in definitions {
                    self.insert_signature(&name, signature);
                }
            }
            Statement::PrimitiveFunction {
                name,
                parameters,
                result,
                infinitive,
            } => {
                validate_return_case(result)?;
                if !primitive_known(&name.identifier, parameters.len()) {
                    return Err(error(
                        name.annotation.span,
                        TypeErrorKind::UnimplementedPrimitive(name.identifier.clone()),
                    ));
                }
                self.insert_signature(
                    &name.identifier,
                    signature(
                        name.annotation.span,
                        parameters,
                        Some(result),
                        *infinitive,
                        None,
                        self.unit,
                    ),
                );
                self.record_header(
                    &name.identifier,
                    parameters,
                    Some(result.clone()),
                    *infinitive,
                );
            }
            Statement::Value { name, ty, value } => {
                let mut inference = Inference::<TRACE>::new(self, failures);
                let inferred = inference.infer(value, &Locals::new(), None, false)?;
                if let Some(ty) = ty {
                    let expected = inference.solver.declaration(ty, &mut HashMap::new(), true);
                    if !inference.solver.unify(&expected, &inferred) {
                        return Err(error(
                            value.annotation.span,
                            TypeErrorKind::Ascription {
                                expected,
                                found: inference.solver.resolve(&inferred),
                            },
                        ));
                    }
                }
                let established = inference.solver.generalize(&inferred);
                checked = inference.finish(Some(&inferred));
                self.values.insert(name.identifier.clone(), established);
            }
            Statement::Function {
                name,
                parameters,
                result,
                clauses,
                infinitive,
            } => {
                if let Some(ty) = result {
                    validate_return_case(ty)?;
                }
                let old = self.signatures.get(&name.identifier).cloned();
                self.predeclare(statement);
                let result_check = self.check_body::<TRACE>(
                    parameters,
                    result.as_ref(),
                    clauses,
                    *infinitive,
                    failures,
                );
                let (result_check, inferred) = match result_check {
                    Ok(value) => value,
                    Err(error) => {
                        match old {
                            Some(old) => {
                                self.signatures.insert(name.identifier.clone(), old);
                            }
                            None => {
                                self.signatures.remove(&name.identifier);
                            }
                        }
                        return Err(error);
                    }
                };
                checked = result_check;
                self.insert_signature(
                    &name.identifier,
                    signature(
                        name.annotation.span,
                        parameters,
                        result.as_ref(),
                        *infinitive,
                        inferred.as_ref(),
                        self.unit,
                    ),
                );
                let return_type = result
                    .clone()
                    .or_else(|| inferred.as_ref().map(Term::surface_type));
                self.record_header(&name.identifier, parameters, return_type, *infinitive);
            }
            Statement::Expression(expression) => {
                checked = self.check_expression::<TRACE>(expression, failures)?;
            }
        }
        Ok(checked)
    }

    pub fn expression(&self, expression: &Expression) -> Result<Checked> {
        self.check_expression::<false>(expression, None)
    }

    fn check_expression<const TRACE: bool>(
        &self,
        expression: &Expression,
        failures: Option<&mut Vec<OverloadFailure>>,
    ) -> Result<Checked> {
        let mut inference = Inference::<TRACE>::new(self, failures);
        let ty = inference.infer(expression, &Locals::new(), None, true)?;
        Ok(inference.finish(Some(&ty)))
    }

    fn check_body<const TRACE: bool>(
        &self,
        parameters: &[Parameter],
        result: Option<&Type>,
        clauses: &[Clause],
        effects: bool,
        failures: Option<&mut Vec<OverloadFailure>>,
    ) -> Result<(Checked, Option<Term>)> {
        let mut inference = Inference::<TRACE>::new(self, failures);
        let mut variables = HashMap::new();
        inference.verb_functions.extend(parameters.iter().filter_map(|parameter| {
            matches!(&parameter.ty.kind, TypeKind::Function(domain, _) if domain.annotation.case != Case::Genitive)
                .then_some(parameter.name.identifier.clone())
        }));
        let locals = parameters
            .iter()
            .map(|parameter| {
                (
                    parameter.name.identifier.clone(),
                    inference
                        .solver
                        .declaration(&parameter.ty, &mut variables, true),
                )
            })
            .collect::<Locals>();
        let subject = parameters
            .first()
            .and_then(|parameter| locals.get(&parameter.name.identifier))
            .cloned();
        let mut first_branch = None;
        for clause in clauses {
            let mut frame = locals.clone();
            if let Some(ty) = &subject {
                inference.pattern(&clause.pattern, ty, &mut frame)?;
            }
            let ty = inference.infer(&clause.body, &frame, None, effects)?;
            first_branch.get_or_insert(ty);
        }
        let inferred = first_branch
            .as_ref()
            .map(|first| inference.solver.resolve(first));
        if let Some(declared) = result
            && contains_variable(declared)
            && let Some(inferred) = &inferred
        {
            let expected = inference.solver.declaration(declared, &mut variables, true);
            if !inference.solver.unify(&expected, inferred) {
                let span = declared.annotation.span;
                return Err(error(
                    span,
                    TypeErrorKind::Ascription {
                        expected,
                        found: inferred.clone(),
                    },
                ));
            }
        }
        Ok((inference.finish(inferred.as_ref()), inferred))
    }

    fn insert_signature(&mut self, name: &Identifier, signature: Signature) {
        let existing = self.signatures.entry(name.clone()).or_default();
        if let Some(index) = existing.iter().position(|previous| {
            previous.unit == signature.unit
                && previous.declaration == signature.declaration
                && previous.cases == signature.cases
        }) {
            existing[index] = signature;
        } else {
            existing.push(signature);
        }
    }
}

struct Inference<'a, 'trace, const TRACE: bool> {
    checker: &'a Checker,
    solver: Solver,
    references: Vec<Reference>,
    calls: Vec<ResolvedCall>,
    verb_functions: HashSet<Identifier>,
    failures: Option<&'trace mut Vec<OverloadFailure>>,
}

impl<'a, 'trace, const TRACE: bool> Inference<'a, 'trace, TRACE> {
    fn new(checker: &'a Checker, failures: Option<&'trace mut Vec<OverloadFailure>>) -> Self {
        Self {
            checker,
            solver: Solver::default(),
            references: Vec::new(),
            calls: Vec::new(),
            verb_functions: HashSet::new(),
            failures,
        }
    }

    fn finish(mut self, ty: Option<&Term>) -> Checked {
        for reference in &mut self.references {
            reference.ty = self.solver.resolve(&reference.ty);
        }
        for call in &mut self.calls {
            call.result = self.solver.resolve(&call.result);
        }
        Checked {
            ty: ty.map(|ty| self.solver.resolve(ty)),
            references: self.references,
            calls: self.calls,
        }
    }

    fn infer(
        &mut self,
        expression: &Expression,
        locals: &Locals,
        expected: Option<&Term>,
        effects: bool,
    ) -> Result<Term> {
        let span = expression.annotation.span;
        let ty = match &expression.kind {
            ExpressionKind::Literal(literal) => Term::Primitive(literal.primitive_type()),
            ExpressionKind::List(items) => {
                let item_type = self.solver.fresh();
                for item in items {
                    self.infer(item, locals, Some(&item_type), effects)?;
                }
                Term::Named(Identifier::simple("liste"), vec![item_type])
            }
            ExpressionKind::Reference { identifier, .. } => {
                return self.reference(expression, identifier, &[], locals, expected, effects);
            }
            ExpressionKind::Apply {
                function,
                arguments,
            } => {
                if let ExpressionKind::Reference { identifier, .. } = &function.kind {
                    return self
                        .reference(function, identifier, arguments, locals, expected, effects);
                }
                let signature = self.infer(function, locals, None, effects)?;
                self.apply_type(signature, arguments, locals, effects)?
            }
            ExpressionKind::Bind { .. } => return Err(error(span, TypeErrorKind::InvalidBinding)),
            ExpressionKind::Sequence(left, right) => {
                if let ExpressionKind::Bind { name, value } = &left.kind {
                    if name.annotation.case == Case::Dative && value.annotation.case != Case::Dative
                    {
                        return Err(error(span, TypeErrorKind::InvalidBinding));
                    }
                    let ty = self.infer(value, locals, None, effects)?;
                    let mut locals = locals.clone();
                    locals.insert(name.identifier.clone(), ty);
                    return self.infer(right, &locals, expected, effects);
                }
                self.infer(left, locals, None, effects)?;
                return self.infer(right, locals, expected, effects);
            }
            ExpressionKind::Ascribe(annotation, value) => {
                let found = self.infer(value, locals, None, effects)?;
                let expected = self
                    .solver
                    .declaration(annotation, &mut HashMap::new(), false);
                self.require(&expected, &found, span, |expected, found| {
                    TypeErrorKind::Ascription { expected, found }
                })
                .map_err(|mut error| {
                    error.related = Some(annotation.annotation.span);
                    error
                })?;
                expected
            }
            ExpressionKind::Match { scrutinee, clauses } => {
                let subject = self.infer(scrutinee, locals, None, effects)?;
                let result = expected.cloned().unwrap_or_else(|| self.solver.fresh());
                for clause in clauses {
                    let mut environment = locals.clone();
                    self.pattern(&clause.pattern, &subject, &mut environment)?;
                    self.infer(&clause.body, &environment, Some(&result), effects)?;
                }
                self.check_coverage(&subject, clauses, span)?;
                result
            }
        };
        if let Some(expected) = expected {
            self.require(expected, &ty, span, |expected, found| {
                TypeErrorKind::Argument { expected, found }
            })?;
        }
        Ok(ty)
    }

    fn reference(
        &mut self,
        expression: &Expression,
        identifier: &Identifier,
        arguments: &[Expression],
        locals: &Locals,
        expected: Option<&Term>,
        effects: bool,
    ) -> Result<Term> {
        let span = expression.annotation.span;
        let names = reference_names(expression);
        if let Some((name, ty)) = names
            .iter()
            .find_map(|name| locals.get(name).map(|ty| (name, ty)))
        {
            if arguments.len() == 1
                && expression.annotation.case != Case::Genitive
                && !self.verb_functions.contains(name)
                && let Term::Arrow(_, result) = self.solver.resolve(ty)
                && !matches!(result.as_ref(), Term::Named(name, _) if name.name.as_ref() == "doğruluk")
                && copula_root(&identifier.name).is_none()
            {
                if TRACE && !arguments.is_empty() {
                    self.record_failure(identifier, span, arguments, Vec::new());
                }
                return Err(error(span, TypeErrorKind::NoOverload(name.clone())));
            }
            let result = self.apply_type(ty.clone(), arguments, locals, effects)?;
            self.record(name, &result, span);
            if let Some(expected) = expected {
                self.require(expected, &result, span, |expected, found| {
                    TypeErrorKind::Argument { expected, found }
                })?;
            }
            self.record_call(expression, &result, || CallTarget::Local(name.clone()));
            return Ok(result);
        }
        let mut options = Vec::new();
        for name in &names {
            if let Some(ty) = self.checker.values.get(name) {
                if options.is_empty() {
                    let ty = self.solver.instantiate(ty);
                    let result = self.apply_type(ty, arguments, locals, effects)?;
                    if let Some(expected) = expected {
                        self.require(expected, &result, span, |expected, found| {
                            TypeErrorKind::Argument { expected, found }
                        })?;
                    }
                    self.record(name, &result, span);
                    return Ok(result);
                }
                break;
            }
            if let Some(signatures) = self.checker.signatures.get(name) {
                options.extend(signatures.iter().rev().map(|signature| (name, signature)));
            }
        }
        if options.is_empty() {
            if TRACE && !arguments.is_empty() {
                self.record_failure(identifier, span, arguments, Vec::new());
            }
            let candidate = if let ExpressionKind::Reference { candidates, .. } = &expression.kind {
                candidates
                    .iter()
                    .find(|(name, case)| {
                        *case == expression.annotation.case
                            && name.name.chars().all(char::is_lowercase)
                    })
                    .map(|(name, _)| name.clone())
            } else {
                None
            };
            return Err(error(
                span,
                TypeErrorKind::UnknownName(
                    candidate
                        .or_else(|| strip_bare_case_suffix(identifier).map(|(base, _)| base))
                        .unwrap_or_else(|| identifier.clone()),
                ),
            ));
        }
        let mut last_error: Option<Box<TypeError>> = None;
        let mut pure_effect = false;
        let mut rejections = Vec::new();
        let trace_start = if TRACE {
            self.failures.as_ref().map_or(0, |failures| failures.len())
        } else {
            0
        };
        // The stable sort keeps name lookup priority within each arity group.
        options.sort_by_key(|(_, signature)| signature.cases.len() != arguments.len());
        let first = options[0];
        let choices = arguments
            .iter()
            .map(|argument| match &argument.kind {
                ExpressionKind::Apply { .. } => true,
                ExpressionKind::Reference { .. } => reference_names(argument)
                    .iter()
                    .any(|name| locals.contains_key(name)),
                _ => false,
            })
            .collect::<Vec<_>>();
        for (name, signature) in options {
            if signature.cases.len() < arguments.len() {
                if TRACE {
                    rejections.push(RejectedCandidate::new(
                        name,
                        signature,
                        None,
                        Rejection::Arity,
                    ));
                }
                continue;
            }
            let preferred = if signature.constructor && signature.cases.len() == arguments.len() {
                Some((0..arguments.len()).map(Some).collect::<Vec<_>>())
            } else {
                assign_cases(&signature.cases, arguments, &choices)
            };
            let positionally_matched = (arguments.len() == signature.cases.len()
                && arguments.iter().zip(&signature.cases).enumerate().all(
                    |(index, (arg, &case))| {
                        case == arg.annotation.case
                            || choices[index]
                                && !(case == Case::Instrumental
                                    && arg.annotation.case == Case::Genitive)
                    },
                ))
            .then(|| (0..arguments.len()).map(Some).collect::<Vec<_>>());
            let fallback =
                positionally_matched.filter(|mapping| preferred.as_ref() != Some(mapping));
            if TRACE && preferred.is_none() && fallback.is_none() {
                rejections.push(RejectedCandidate::new(
                    name,
                    signature,
                    None,
                    Rejection::Cases,
                ));
            }
            for mapping in preferred.into_iter().chain(fallback) {
                let ambiguous_accusative =
                    mapping
                        .iter()
                        .zip(&signature.cases)
                        .any(|(source, &expected)| {
                            expected == Case::Accusative
                                && source.is_some_and(|index| {
                                    let argument = &arguments[index];
                                    let ExpressionKind::Apply { function, .. } = &argument.kind
                                    else {
                                        return false;
                                    };
                                    let ExpressionKind::Reference { identifier, .. } =
                                        &function.kind
                                    else {
                                        return false;
                                    };
                                    let end = &identifier.name;
                                    !end.contains('\'')
                                        && !["ki", "ni", "nı", "nu", "nü", "yi", "yı", "yu", "yü"]
                                            .iter()
                                            .any(|suffix| end.ends_with(suffix))
                                        && strip_bare_case_suffix(identifier).is_some_and(
                                            |(base, written)| {
                                                written == Case::Accusative
                                                    && self.checker.signatures.contains_key(&base)
                                            },
                                        )
                                })
                        });
                if ambiguous_accusative {
                    if TRACE {
                        rejections.push(RejectedCandidate::new(
                            name,
                            signature,
                            Some(mapping),
                            Rejection::AmbiguousAccusative,
                        ));
                    }
                    continue;
                }
                let direct = arguments.len() == signature.cases.len()
                    && !(arguments.is_empty() && infinitive_stem(&identifier.name).is_some());
                if signature.effect
                    && arguments.is_empty()
                    && ["mayı", "meyi", "manın", "menin"]
                        .iter()
                        .any(|ending| identifier.name.ends_with(ending))
                {
                    pure_effect = true;
                    if TRACE {
                        rejections.push(RejectedCandidate::new(
                            name,
                            signature,
                            Some(mapping),
                            Rejection::EffectfulInfinitive,
                        ));
                    }
                    continue;
                }
                let checkpoint = self.solver.checkpoint();
                let saved = self.references.len();
                let saved_calls = self.calls.len();
                let mut rejected_argument = None;
                let choice = self.apply_signature(
                    signature,
                    arguments,
                    &mapping,
                    locals,
                    expected,
                    &mut rejected_argument,
                );
                match choice {
                    Ok(ty) if !direct || effects || !signature.effect => {
                        self.record(name, &ty, span);
                        if let Some(unit) = signature.unit.and_then(CheckUnit::index) {
                            self.record_call(expression, &ty, || CallTarget::Definition {
                                unit,
                                declaration: signature.declaration,
                                name: name.clone(),
                                order: mapping,
                            });
                        }
                        if TRACE && let Some(failures) = &mut self.failures {
                            // A selected overload makes nested failures from discarded trials irrelevant.
                            failures.truncate(trace_start);
                        }
                        return Ok(ty);
                    }
                    Ok(_) => {
                        pure_effect = true;
                        if TRACE {
                            rejections.push(RejectedCandidate::new(
                                name,
                                signature,
                                Some(mapping),
                                Rejection::PureContext,
                            ));
                        }
                    }
                    Err(error) => {
                        if TRACE {
                            rejections.push(RejectedCandidate::new(
                                name,
                                signature,
                                Some(mapping),
                                Rejection::Type {
                                    argument: rejected_argument,
                                    error: error.clone(),
                                },
                            ));
                        }
                        if last_error.as_ref().is_none_or(|previous| {
                            diagnostic_rank(&error.kind) > diagnostic_rank(&previous.kind)
                        }) {
                            last_error = Some(error);
                        }
                    }
                }
                self.solver.rollback(checkpoint);
                self.references.truncate(saved);
                self.calls.truncate(saved_calls);
            }
        }
        if TRACE {
            self.record_failure(identifier, span, arguments, rejections);
        }
        if pure_effect {
            return Err(error(span, TypeErrorKind::PureEffect));
        }
        if let Some(error) = last_error
            && matches!(
                error.kind,
                TypeErrorKind::UnknownName(_)
                    | TypeErrorKind::Nonexhaustive(_)
                    | TypeErrorKind::PureEffect
                    | TypeErrorKind::Ascription { .. }
            )
        {
            return Err(error);
        }
        for argument in arguments {
            let checkpoint = self.solver.checkpoint();
            let saved = self.references.len();
            let saved_calls = self.calls.len();
            let saved_failures = if TRACE {
                self.failures.as_ref().map_or(0, |failures| failures.len())
            } else {
                0
            };
            let result = self.infer(argument, locals, None, false);
            self.solver.rollback(checkpoint);
            self.references.truncate(saved);
            self.calls.truncate(saved_calls);
            if TRACE && let Some(failures) = &mut self.failures {
                // This probe chooses the diagnostic, while the preceding trials reject the overload.
                failures.truncate(saved_failures);
            }
            if let Err(error) = result
                && matches!(
                    error.kind,
                    TypeErrorKind::UnknownName(_) | TypeErrorKind::Argument { .. }
                )
            {
                return Err(error);
            }
        }
        let kind = if first.1.constructor {
            TypeErrorKind::NoConstructor(first.0.clone())
        } else {
            TypeErrorKind::NoOverload(identifier.clone())
        };
        Err(error(span, kind))
    }

    fn apply_signature(
        &mut self,
        signature: &Signature,
        arguments: &[Expression],
        mapping: &[Option<usize>],
        locals: &Locals,
        expected: Option<&Term>,
        rejected_argument: &mut Option<usize>,
    ) -> Result<Term> {
        let mut result = self.solver.instantiate(&signature.ty);
        let mut remaining = Vec::new();
        let mut constrained = Vec::new();
        for index in mapping {
            let Term::Arrow(domain, image) = result else {
                unreachable!("signature has an arrow per case");
            };
            result = *image;
            if let Some(index) = index {
                constrained.push((&arguments[*index], *domain));
            } else {
                remaining.push(*domain);
            }
        }
        constrained.sort_by_key(|(argument, _)| match argument.kind {
            ExpressionKind::Literal(_) | ExpressionKind::Ascribe(..) => 0,
            ExpressionKind::List(_) => 1,
            ExpressionKind::Reference { .. }
                if reference_names(argument)
                    .iter()
                    .any(|name| locals.contains_key(name)) =>
            {
                1
            }
            ExpressionKind::Reference { .. } => 3,
            _ => 2,
        });
        for (argument, domain) in constrained {
            if let Err(error) = self.infer(argument, locals, Some(&domain), false) {
                if TRACE {
                    *rejected_argument = arguments
                        .iter()
                        .position(|source| std::ptr::eq(source, argument));
                }
                return Err(error);
            }
        }
        let result = remaining
            .into_iter()
            .rev()
            .fold(result, |result, domain| Term::arrow(domain, result));
        if let Some(expected) = expected {
            self.require(
                expected,
                &result,
                arguments
                    .last()
                    .map_or(signature.declaration, |argument| argument.annotation.span),
                |expected, found| TypeErrorKind::Argument { expected, found },
            )?;
        }
        Ok(result)
    }

    fn apply_type(
        &mut self,
        mut ty: Term,
        arguments: &[Expression],
        locals: &Locals,
        effects: bool,
    ) -> Result<Term> {
        for argument in arguments {
            let domain = self.solver.fresh();
            let result = self.solver.fresh();
            let signature = Term::arrow(domain.clone(), result.clone());
            self.require(
                &signature,
                &ty,
                argument.annotation.span,
                |expected, found| TypeErrorKind::Argument { expected, found },
            )?;
            self.infer(argument, locals, Some(&domain), effects)?;
            ty = result;
        }
        Ok(ty)
    }

    fn pattern(&mut self, pattern: &Pattern, expected: &Term, locals: &mut Locals) -> Result<()> {
        let span = pattern.annotation.span;
        match &pattern.kind {
            PatternKind::Wildcard => (),
            PatternKind::Variable(name) => {
                locals.insert(name.clone(), expected.clone());
                self.record(name, expected, span);
            }
            PatternKind::Literal(literal) => {
                self.require(
                    expected,
                    &Term::Primitive(literal.primitive_type()),
                    span,
                    |expected, found| TypeErrorKind::Argument { expected, found },
                )?;
            }
            PatternKind::List(patterns) => {
                let element = self.solver.fresh();
                self.require(
                    expected,
                    &Term::Named(Identifier::simple("liste"), vec![element.clone()]),
                    span,
                    |expected, found| TypeErrorKind::Argument { expected, found },
                )?;
                for item in patterns {
                    self.pattern(item, &element, locals)?;
                }
            }
            PatternKind::Constructor(name, children) => {
                let signature = self
                    .checker
                    .signatures
                    .get(name)
                    .and_then(|options| {
                        options.iter().rev().find(|signature| signature.constructor)
                    })
                    .ok_or_else(|| error(span, TypeErrorKind::UnknownName(name.clone())))?;
                let mut result = self.solver.instantiate(&signature.ty);
                let mut fields = Vec::new();
                for _ in &signature.cases {
                    let Term::Arrow(domain, image) = result else {
                        unreachable!("signature has an arrow per case");
                    };
                    fields.push(*domain);
                    result = *image;
                }
                self.require(expected, &result, span, |expected, found| {
                    TypeErrorKind::Pattern {
                        constructor: name.clone(),
                        expected,
                        found,
                    }
                })?;
                self.record(name, expected, span);
                if fields.len() != children.len() {
                    return Err(error(span, TypeErrorKind::NoConstructor(name.clone())));
                }
                let actual = children
                    .iter()
                    .map(|child| child.annotation.case)
                    .collect::<Vec<_>>();
                let order = crate::ast::argument_order(&signature.cases, &actual)
                    .unwrap_or_else(|| (0..fields.len()).collect());
                for (field, index) in fields.iter().zip(order) {
                    self.pattern(&children[index], field, locals)?;
                }
            }
        }
        Ok(())
    }

    fn record(&mut self, name: &Identifier, ty: &Term, span: Span) {
        self.references.push(Reference {
            name: name.clone(),
            ty: ty.clone(),
            span,
        });
    }

    fn record_failure(
        &mut self,
        name: &Identifier,
        span: Span,
        arguments: &[Expression],
        candidates: Vec<RejectedCandidate>,
    ) {
        if let Some(failures) = &mut self.failures {
            failures.push(OverloadFailure {
                name: name.clone(),
                span,
                arguments: arguments
                    .iter()
                    .map(|argument| (argument.annotation.span, argument.annotation.case))
                    .collect(),
                candidates,
            });
        }
    }

    fn record_call(
        &mut self,
        expression: &Expression,
        result: &Term,
        target: impl FnOnce() -> CallTarget,
    ) {
        if self.checker.unit.is_some() {
            self.calls.push(ResolvedCall {
                site: std::ptr::from_ref(expression).addr(),
                target: target(),
                result: result.clone(),
            });
        }
    }

    fn require(
        &mut self,
        expected: &Term,
        found: &Term,
        span: Span,
        kind: impl FnOnce(Term, Term) -> TypeErrorKind,
    ) -> Result<()> {
        if self.solver.unify(expected, found) {
            return Ok(());
        }
        Err(error(
            span,
            kind(self.solver.resolve(expected), self.solver.resolve(found)),
        ))
    }
}

fn error(span: Span, kind: TypeErrorKind) -> Box<TypeError> {
    Box::new(TypeError {
        span,
        kind,
        related: None,
    })
}

fn diagnostic_rank(kind: &TypeErrorKind) -> u8 {
    match kind {
        TypeErrorKind::UnknownName(_) => 4,
        TypeErrorKind::Nonexhaustive(_) | TypeErrorKind::Ascription { .. } => 3,
        TypeErrorKind::PureEffect | TypeErrorKind::Pattern { .. } => 2,
        TypeErrorKind::Argument { .. } => 1,
        _ => 0,
    }
}

fn signature(
    declaration: Span,
    args: &[Parameter],
    result: Option<&Type>,
    effect: bool,
    inferred: Option<&Term>,
    unit: Option<CheckUnit>,
) -> Signature {
    let mut solver = Solver::default();
    let mut variables = HashMap::new();
    let cases = args.iter().map(|arg| arg.ty.annotation.case).collect();
    let domains = args
        .iter()
        .map(|arg| solver.declaration(&arg.ty, &mut variables, false))
        .collect::<Vec<_>>();
    let result = result
        .map(|ty| solver.declaration(ty, &mut variables, false))
        .or_else(|| inferred.map(|inferred| rebind_result(inferred, &variables, &mut solver)))
        .unwrap_or_else(|| solver.fresh());
    let ty = solver.generalize(
        &domains
            .into_iter()
            .rev()
            .fold(result, |result, domain| Term::arrow(domain, result)),
    );
    Signature {
        cases,
        ty,
        effect,
        constructor: false,
        declaration,
        unit,
    }
}

fn rebind_result(term: &Term, variables: &HashMap<Identifier, Term>, solver: &mut Solver) -> Term {
    match term {
        Term::Rigid(name) => variables
            .get(name)
            .cloned()
            .unwrap_or_else(|| solver.fresh()),
        Term::Variable(_) | Term::Generic(_) => solver.fresh(),
        _ => term.map_children(|child| rebind_result(child, variables, solver)),
    }
}

fn validate_return_case(result: &Type) -> Result<()> {
    if !matches!(
        result.annotation.case,
        Case::Nominative | Case::Accusative | Case::Possessive
    ) {
        return Err(error(
            result.annotation.span,
            TypeErrorKind::InvalidReturnCase,
        ));
    }
    Ok(())
}

fn validate_names(ty: &Type, exists: &impl Fn(&Identifier) -> bool) -> Result<()> {
    match &ty.kind {
        TypeKind::Primitive(_) => Ok(()),
        TypeKind::Named(name) | TypeKind::Variable(name) | TypeKind::Rigid(name) => {
            if exists(name) {
                Ok(())
            } else {
                Err(error(
                    ty.annotation.span,
                    if name.name.chars().count() == 1 {
                        TypeErrorKind::UndefinedType(name.clone())
                    } else {
                        TypeErrorKind::UnknownName(name.clone())
                    },
                ))
            }
        }
        TypeKind::Function(domain, result) => {
            validate_names(domain, exists)?;
            validate_names(result, exists)
        }
        TypeKind::Application(constructor, arguments) => {
            validate_names(constructor, exists)?;
            arguments
                .iter()
                .try_for_each(|ty| validate_names(ty, exists))
        }
    }
}

fn contains_variable(ty: &Type) -> bool {
    match &ty.kind {
        TypeKind::Variable(_) | TypeKind::Rigid(_) => true,
        TypeKind::Function(domain, image) => contains_variable(domain) || contains_variable(image),
        TypeKind::Application(_, arguments) => arguments.iter().any(contains_variable),
        _ => false,
    }
}

fn assign_cases(
    expected: &[Case],
    arguments: &[Expression],
    flexible: &[bool],
) -> Option<Vec<Option<usize>>> {
    let mut actual = arguments
        .iter()
        .map(|argument| {
            let primary = argument.annotation.case;
            let mut cases = vec![primary];
            if let ExpressionKind::Reference { candidates, .. } = &argument.kind {
                cases.extend(candidates.iter().map(|(_, case)| *case));
            }
            cases
        })
        .map(Some)
        .collect::<Vec<_>>();
    let mut ordered = vec![None; expected.len()];
    for (index, case) in expected.iter().enumerate() {
        if let Some(position) = actual
            .iter()
            .position(|argument| argument.as_ref().is_some_and(|cases| cases[0] == *case))
        {
            ordered[index] = Some(position);
            actual[position] = None;
        }
    }
    for (index, case) in expected
        .iter()
        .enumerate()
        .filter(|(index, _)| ordered[*index].is_none())
        .collect::<Vec<_>>()
    {
        if let Some(position) = actual
            .iter()
            .position(|argument| argument.as_ref().is_some_and(|cases| cases.contains(case)))
        {
            ordered[index] = Some(position);
            actual[position] = None;
        }
    }
    for (position, argument) in actual.iter().enumerate() {
        let Some(cases) = argument.as_ref() else {
            continue;
        };
        let index = ordered.iter().position(Option::is_none)?;
        if !flexible[position]
            && cases[0] != Case::Possessive
            && !(cases[0] == Case::Nominative && expected[index] == Case::Nominative)
            || expected[index] == Case::Instrumental && cases[0] == Case::Genitive
        {
            return None;
        }
        ordered[index] = Some(position);
    }
    Some(ordered)
}

fn primitive_known(name: &Identifier, arity: usize) -> bool {
    matches!(
        (name.to_string().as_str(), arity),
        ("yaz" | "oku", 1)
            | ("yaz", 2)
            | ("oku" | "dur" | "argüman-oku" | "boş-küme" | "boş-sözlük", 0)
            | (
                "çevreden-oku"
                    | "uzunluk"
                    | "son"
                    | "ters"
                    | "boşluk"
                    | "satırlar"
                    | "kelimeler"
                    | "dizge-hal"
                    | "tam-sayı-hal"
                    | "ondalık-sayı-hal"
                    | "karakter-hal"
                    | "büyük-hal"
                    | "küçük-hal"
                    | "karekök"
                    | "taban"
                    | "tavan"
                    | "büyük"
                    | "küçük"
                    | "harflik"
                    | "rakamlık"
                    | "harf-rakamlık"
                    | "büyük-harflik"
                    | "küçük-harflik"
                    | "boşlukluk"
                    | "boyut"
                    | "liste-hal",
                1
            )
            | (
                "sayı-çek"
                    | "toplam"
                    | "fark"
                    | "çarpım"
                    | "bölüm"
                    | "kalan"
                    | "eşitlik"
                    | "küçüklük"
                    | "küçük-eşitlik"
                    | "büyüklük"
                    | "büyük-eşitlik"
                    | "birleşim"
                    | "öğe"
                    | "alış"
                    | "bırakış"
                    | "ek"
                    | "çıkarılmış"
                    | "üyelik"
                    | "karşılık",
                2
            )
            | ("ek", 3)
    )
}
