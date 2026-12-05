//! Case-ordered evaluation and overload dispatch.
mod primitives;
mod trace;

use std::borrow::Cow;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::fmt;
use std::io::{BufRead, Write};
use std::path::PathBuf;
use std::rc::Rc;

use crate::ast::{
    Case, Clause, Expression, ExpressionKind, Identifier, Literal, Parameter, Pattern, PatternKind,
    Statement, Type, TypeKind, argument_order,
};
use crate::names::{infinitive_stem, reference_names};
use crate::source::Span;
pub(crate) use primitives::show_float;

type Result<T> = std::result::Result<T, EvalError>;
type RcValue = Rc<Value>;
type Environment = HashMap<Identifier, RcValue>;

#[derive(Debug, Clone)]
pub enum Value {
    Literal(Literal),
    Constructor {
        name: Identifier,
        ty: Identifier,
        fields: Vec<RcValue>,
        cases: Vec<Case>,
    },
    Function(FunctionValue),
    Set(BTreeMap<String, RcValue>),
    Dictionary(Vec<(RcValue, RcValue)>),
}

#[derive(Debug, Clone)]
pub struct FunctionValue {
    options: Vec<Rc<Definition>>,
    supplied: Vec<Argument>,
}

impl FunctionValue {
    pub fn name(&self) -> &Identifier {
        &self.options[0].name
    }

    fn evaluates_bare(&self, case: Case, identifier: &Identifier) -> bool {
        infinitive_stem(&identifier.name).is_none()
            && self.options.iter().any(|definition| {
                definition.arguments.is_empty()
                    && (case != Case::Instrumental
                        || matches!(definition.implementation, Implementation::Constructor(_)))
            })
    }
}

#[derive(Debug)]
struct Definition {
    name: Identifier,
    arguments: Vec<Type>,
    implementation: Implementation,
}

#[derive(Debug)]
enum Implementation {
    User {
        parameters: Vec<Parameter>,
        clauses: Vec<Clause>,
        references: HashMap<*const Expression, PlannedReference>,
    },
    Primitive,
    Constructor(Identifier),
}

#[derive(Debug, Clone)]
struct Argument {
    value: RcValue,
    cases: Vec<Case>,
    flexible: bool,
}

struct Call {
    function: Rc<Definition>,
    arguments: Vec<RcValue>,
    span: Span,
}

impl Call {
    fn bindings(&self, parameters: &[Parameter]) -> Environment {
        parameters
            .iter()
            .zip(&self.arguments)
            .map(|(parameter, argument)| (parameter.name.identifier.clone(), Rc::clone(argument)))
            .collect()
    }
}

enum Flow {
    Value(RcValue),
    TailCall(Call),
}

#[derive(Debug)]
pub struct EvalError {
    pub span: Span,
    pub kind: EvalErrorKind,
}

#[derive(Debug)]
pub enum EvalErrorKind {
    UnknownName(Identifier),
    NoMatchingFunction(Identifier),
    NoMatchingClause,
    ExpectedFunction,
    BindingOutsideSequence,
    InvalidPrimitive(Identifier),
    Io(std::io::Error),
    Random(String),
}

impl EvalError {
    pub(crate) fn english(&self) -> String {
        match &self.kind {
            EvalErrorKind::UnknownName(name) => format!("Evaluation error: {name} is not defined."),
            EvalErrorKind::NoMatchingFunction(name) => {
                format!("Evaluation error: no matching definition found for {name}.")
            }
            EvalErrorKind::NoMatchingClause => "Evaluation error: no matching clause found.".into(),
            EvalErrorKind::ExpectedFunction => "Evaluation error: expected a function.".into(),
            EvalErrorKind::BindingOutsideSequence => {
                "Evaluation error: a binding requires a continuation.".into()
            }
            EvalErrorKind::InvalidPrimitive(name) => {
                format!("Evaluation error: could not perform primitive {name}.")
            }
            EvalErrorKind::Io(error) => error.to_string(),
            EvalErrorKind::Random(error) => error.clone(),
        }
    }
}

impl fmt::Display for EvalError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.kind {
            EvalErrorKind::UnknownName(name) => {
                write!(f, "Değerleme hatası: {name} tanımlı değil.")
            }
            EvalErrorKind::NoMatchingFunction(name) => {
                write!(f, "Eşleşen fonksiyon bulunamadı: {name}")
            }
            EvalErrorKind::NoMatchingClause => f.write_str("Eşleşen örüntü bulunamadı."),
            EvalErrorKind::ExpectedFunction => f.write_str("Burada bir işlev bekleniyordu."),
            EvalErrorKind::BindingOutsideSequence => {
                f.write_str("Bağlama için bir devam ifadesi bekleniyordu.")
            }
            EvalErrorKind::InvalidPrimitive(name) => {
                write!(f, "Yerleşik işlem uygulanamadı: {name}")
            }
            EvalErrorKind::Io(error) => error.fmt(f),
            EvalErrorKind::Random(error) => f.write_str(error),
        }
    }
}

impl std::error::Error for EvalError {}

pub struct Runtime<I, O> {
    input: I,
    output: O,
    values: Environment,
    definitions: HashMap<Identifier, Vec<Rc<Definition>>>,
    global_sites: usize,
    cached_globals: Vec<Option<RcValue>>,
    active_definition: Option<Rc<Definition>>,
    pub current_file: Option<PathBuf>,
    pub args: Vec<String>,
    rng_state: Option<u32>,
}

impl<I: BufRead, O: Write> Runtime<I, O> {
    pub fn new(input: I, output: O) -> Self {
        let rng_state = std::env::var("KIP_RANDOM_SEED")
            .ok()
            .and_then(|value| value.parse::<i128>().ok())
            .map(|value| value as u32);
        Self {
            input,
            output,
            values: HashMap::new(),
            definitions: HashMap::new(),
            global_sites: 0,
            cached_globals: Vec::new(),
            active_definition: None,
            current_file: None,
            args: Vec::new(),
            rng_state,
        }
    }

    pub fn input(&mut self) -> &mut I {
        &mut self.input
    }

    pub fn output(&mut self) -> &mut O {
        &mut self.output
    }

    pub fn statement(&mut self, statement: Statement) -> Result<Option<RcValue>> {
        match statement {
            Statement::Value { name, value, .. } => {
                let value = self.evaluate(&value)?;
                self.values.insert(name.identifier, value);
                self.cached_globals.clear();
            }
            Statement::Function {
                name,
                parameters,
                clauses,
                ..
            } => {
                let mut references = HashMap::new();
                let locals = parameters
                    .iter()
                    .map(|parameter| &parameter.name.identifier)
                    .collect();
                for clause in &clauses {
                    plan_clause(clause, &locals, &mut references);
                }
                for reference in references.values_mut() {
                    if let PlannedReference::Global { slot, .. } = reference {
                        *slot = self.global_sites;
                        self.global_sites += 1;
                    }
                }
                self.register(Definition {
                    name: name.identifier,
                    arguments: parameters.iter().map(|param| param.ty.clone()).collect(),
                    implementation: Implementation::User {
                        parameters,
                        clauses,
                        references,
                    },
                });
            }
            Statement::PrimitiveFunction {
                name, parameters, ..
            } => {
                self.register(Definition {
                    name: name.identifier,
                    arguments: parameters.into_iter().map(|param| param.ty).collect(),
                    implementation: Implementation::Primitive,
                });
            }
            Statement::Type {
                name, constructors, ..
            } => {
                for constructor in constructors {
                    self.register(Definition {
                        name: constructor.name.identifier,
                        arguments: constructor.fields,
                        implementation: Implementation::Constructor(name.identifier.clone()),
                    });
                }
            }
            Statement::Expression(expression) => return self.evaluate(&expression).map(Some),
            Statement::Import { .. } | Statement::PrimitiveType { .. } => (),
        }
        Ok(None)
    }

    pub fn evaluate(&mut self, expression: &Expression) -> Result<RcValue> {
        self.evaluate_in(expression, &Environment::new())
    }

    fn register(&mut self, definition: Definition) {
        self.cached_globals.clear();
        let options = self.definitions.entry(definition.name.clone()).or_default();
        // Primitives take precedence. Within each group the newest comes first.
        let position = if matches!(definition.implementation, Implementation::Primitive) {
            0
        } else {
            options.partition_point(|item| matches!(item.implementation, Implementation::Primitive))
        };
        options.insert(position, Rc::new(definition));
    }

    fn evaluate_in(&mut self, expression: &Expression, context: &Environment) -> Result<RcValue> {
        let flow = self.tail(expression, context)?;
        self.force(flow)
    }

    fn force(&mut self, flow: Flow) -> Result<RcValue> {
        match flow {
            Flow::Value(value) => Ok(value),
            Flow::TailCall(call) => self.invoke(call),
        }
    }

    fn tail(&mut self, expression: &Expression, environment: &Environment) -> Result<Flow> {
        let span = expression.annotation.span;
        match &expression.kind {
            ExpressionKind::Literal(literal) => Ok(Flow::Value(literal_value(literal.clone()))),
            ExpressionKind::List(items) => {
                let items = items
                    .iter()
                    .map(|item| self.evaluate_in(item, environment))
                    .collect::<Result<Vec<_>>>()?;
                Ok(Flow::Value(list(items)))
            }
            ExpressionKind::Ascribe(_, expression) => self.tail(expression, environment),
            ExpressionKind::Reference { identifier, .. } => {
                let value = self.resolve_reference(expression, environment)?;
                let Value::Function(function) = value.as_ref() else {
                    return Ok(Flow::Value(value));
                };
                if function.evaluates_bare(expression.annotation.case, identifier) {
                    select_call(function, Vec::new(), identifier, span)
                } else {
                    Ok(Flow::Value(value))
                }
            }
            ExpressionKind::Apply {
                function,
                arguments,
            } => {
                let callee = if matches!(function.kind, ExpressionKind::Reference { .. }) {
                    self.resolve_reference(function, environment)?
                } else {
                    self.evaluate_in(function, environment)?
                };
                let Value::Function(closures) = callee.as_ref() else {
                    return Err(EvalError {
                        span,
                        kind: EvalErrorKind::ExpectedFunction,
                    });
                };
                let args = arguments
                    .iter()
                    .map(|argument| {
                        let value = self.evaluate_in(argument, environment)?;
                        Ok(Argument {
                            value,
                            cases: argument.grammatical_cases(),
                            flexible: match &argument.kind {
                                ExpressionKind::Apply { .. } => true,
                                ExpressionKind::Reference { .. } => {
                                    self.is_local_reference(argument, environment)
                                }
                                _ => false,
                            },
                        })
                    })
                    .collect::<Result<_>>()?;
                select_call(closures, args, closures.name(), span)
            }
            ExpressionKind::Bind { .. } => Err(EvalError {
                span,
                kind: EvalErrorKind::BindingOutsideSequence,
            }),
            ExpressionKind::Sequence(first, second) => {
                if let ExpressionKind::Bind { name, value } = &first.kind {
                    let value = self.evaluate_in(value, environment)?;
                    let mut child = environment.clone();
                    child.insert(name.identifier.clone(), value);
                    self.tail(second, &child)
                } else {
                    self.evaluate_in(first, environment)?;
                    self.tail(second, environment)
                }
            }
            ExpressionKind::Match { scrutinee, clauses } => {
                let subject = self.evaluate_in(scrutinee, environment)?;
                let (body, bindings) =
                    select_clause(clauses, Some(&subject), environment).ok_or(EvalError {
                        span,
                        kind: EvalErrorKind::NoMatchingClause,
                    })?;
                self.tail(body, &bindings)
            }
        }
    }

    fn resolve_reference(
        &mut self,
        expression: &Expression,
        environment: &Environment,
    ) -> Result<RcValue> {
        let ExpressionKind::Reference { identifier, .. } = &expression.kind else {
            unreachable!("called only on references");
        };
        let span = expression.annotation.span;
        match self.planned_reference(expression) {
            Some(PlannedReference::Local(name)) => Ok(Rc::clone(&environment[name])),
            Some(PlannedReference::Global { names, slot }) => {
                let slot = *slot;
                if let Some(Some(value)) = self.cached_globals.get(slot) {
                    return Ok(Rc::clone(value));
                }
                let value = self.resolve_global(identifier, span, names)?;
                if slot >= self.cached_globals.len() {
                    self.cached_globals.resize_with(slot + 1, || None);
                }
                self.cached_globals[slot] = Some(Rc::clone(&value));
                Ok(value)
            }
            None => {
                if let Some(value) = environment.get(identifier) {
                    return Ok(Rc::clone(value));
                }
                let names = reference_names(expression);
                if let Some(value) = names.iter().skip(1).find_map(|name| environment.get(name)) {
                    return Ok(Rc::clone(value));
                }
                self.resolve_global(identifier, span, &names)
            }
        }
    }

    fn resolve_global(
        &self,
        identifier: &Identifier,
        span: Span,
        roots: &[Identifier],
    ) -> Result<RcValue> {
        let mut options = Vec::new();
        for name in roots {
            if let Some(value) = self.values.get(name) {
                if options.is_empty() {
                    return Ok(Rc::clone(value));
                }
                break;
            }
            if let Some(definitions) = self.definitions.get(name) {
                options.extend(definitions.iter().cloned());
            }
        }
        if options.is_empty() {
            return Err(EvalError {
                span,
                kind: EvalErrorKind::UnknownName(identifier.clone()),
            });
        }
        if let Some(active) = &self.active_definition
            && let Some(index) = options.iter().position(|option| Rc::ptr_eq(option, active))
        {
            options[..=index].rotate_right(1);
        }
        Ok(Rc::new(Value::Function(FunctionValue {
            options,
            supplied: Vec::new(),
        })))
    }

    fn planned_reference(&self, expression: &Expression) -> Option<&PlannedReference> {
        let Implementation::User { references, .. } =
            &self.active_definition.as_ref()?.implementation
        else {
            return None;
        };
        references.get(&std::ptr::from_ref(expression))
    }

    fn is_local_reference(&self, expression: &Expression, environment: &Environment) -> bool {
        match self.planned_reference(expression) {
            Some(reference) => matches!(reference, PlannedReference::Local(_)),
            None => {
                !environment.is_empty()
                    && reference_names(expression)
                        .iter()
                        .any(|name| environment.contains_key(name))
            }
        }
    }

    fn invoke(&mut self, mut call: Call) -> Result<RcValue> {
        loop {
            let span = call.span;
            match &call.function.implementation {
                Implementation::Primitive => {
                    return self.primitive(&call.function.name, &call.arguments, span);
                }
                Implementation::Constructor(ty) => {
                    return Ok(Rc::new(Value::Constructor {
                        name: call.function.name.clone(),
                        ty: ty.clone(),
                        fields: call.arguments,
                        cases: call
                            .function
                            .arguments
                            .iter()
                            .map(|ty| ty.annotation.case)
                            .collect(),
                    }));
                }
                Implementation::User {
                    parameters,
                    clauses,
                    ..
                } => {
                    let context = call.bindings(parameters);
                    let (body, env) = select_clause(clauses, call.arguments.first(), &context)
                        .ok_or(EvalError {
                            span,
                            kind: EvalErrorKind::NoMatchingClause,
                        })?;
                    let previous = self.active_definition.replace(Rc::clone(&call.function));
                    let next = self.tail(body, &env);
                    self.active_definition = previous;
                    match next? {
                        Flow::Value(value) => return Ok(value),
                        Flow::TailCall(next) => call = next,
                    }
                }
            }
        }
    }
}

#[derive(Debug)]
enum PlannedReference {
    Local(Identifier),
    Global { names: Vec<Identifier>, slot: usize },
}

fn plan_clause<'a>(
    clause: &'a Clause,
    locals: &HashSet<&'a Identifier>,
    references: &mut HashMap<*const Expression, PlannedReference>,
) {
    fn bind<'a>(pattern: &'a Pattern, locals: &mut HashSet<&'a Identifier>) {
        match &pattern.kind {
            PatternKind::Variable(name) => {
                locals.insert(name);
            }
            PatternKind::Constructor(_, patterns) | PatternKind::List(patterns) => {
                for pattern in patterns {
                    bind(pattern, locals);
                }
            }
            PatternKind::Literal(_) | PatternKind::Wildcard => {}
        }
    }
    let mut locals = locals.clone();
    bind(&clause.pattern, &mut locals);
    plan_expression(&clause.body, &locals, references);
}

fn plan_expression<'a>(
    expression: &'a Expression,
    locals: &HashSet<&'a Identifier>,
    references: &mut HashMap<*const Expression, PlannedReference>,
) {
    match &expression.kind {
        ExpressionKind::Reference { .. } => {
            let names = reference_names(expression);
            let reference = match names.iter().find(|name| locals.contains(name)) {
                Some(name) => PlannedReference::Local(name.clone()),
                None => PlannedReference::Global { names, slot: 0 },
            };
            // Function bodies live in the immutable Vec and Box allocations owned
            // by the definition. The address is only used as a lookup key.
            references.insert(std::ptr::from_ref(expression), reference);
        }
        ExpressionKind::Apply {
            function,
            arguments,
        } => {
            plan_expression(function, locals, references);
            for argument in arguments {
                plan_expression(argument, locals, references);
            }
        }
        ExpressionKind::List(items) => {
            for item in items {
                plan_expression(item, locals, references);
            }
        }
        ExpressionKind::Bind { value, .. } | ExpressionKind::Ascribe(_, value) => {
            plan_expression(value, locals, references);
        }
        ExpressionKind::Sequence(first, second) => {
            plan_expression(first, locals, references);
            if let ExpressionKind::Bind { name, .. } = &first.kind {
                let mut locals = locals.clone();
                locals.insert(&name.identifier);
                plan_expression(second, &locals, references);
            } else {
                plan_expression(second, locals, references);
            }
        }
        ExpressionKind::Match { scrutinee, clauses } => {
            plan_expression(scrutinee, locals, references);
            for clause in clauses {
                plan_clause(clause, locals, references);
            }
        }
        ExpressionKind::Literal(_) => {}
    }
}

fn select_clause<'a, 'env>(
    clauses: &'a [Clause],
    subject: Option<&RcValue>,
    environment: &'env Environment,
) -> Option<(&'a Expression, Cow<'env, Environment>)> {
    clauses.iter().find_map(|clause| {
        if matches!(clause.pattern.kind, PatternKind::Wildcard) {
            return Some((&clause.body, Cow::Borrowed(environment)));
        }
        let subject = subject?;
        let mut bindings = environment.clone();
        match_pattern(&clause.pattern, subject, &mut bindings)
            .then_some((&clause.body, Cow::Owned(bindings)))
    })
}

fn select_call(
    function: &FunctionValue,
    arguments: Vec<Argument>,
    name: &Identifier,
    span: Span,
) -> Result<Flow> {
    let supplied = if function.supplied.is_empty() {
        arguments
    } else {
        function.supplied.iter().cloned().chain(arguments).collect()
    };
    let total = supplied.len();
    let mut partial = Vec::new();
    let mut best: Option<(u32, Call)> = None;
    for option in &function.options {
        if option.arguments.len() < total {
            continue;
        }
        let exact = option.arguments.len() == total;
        if exact
            && option
                .arguments
                .iter()
                .zip(&supplied)
                .all(|(ty, argument)| {
                    ty.annotation.case == argument.cases[0] && value_matches(ty, &argument.value)
                })
        {
            return Ok(Flow::TailCall(Call {
                function: Rc::clone(option),
                arguments: supplied
                    .into_iter()
                    .map(|argument| argument.value)
                    .collect(),
                span,
            }));
        }
        let arranged = arrange_arguments(&option.arguments, &supplied).or_else(|| {
            (matches!(option.implementation, Implementation::Constructor(_))
                && exact
                && option
                    .arguments
                    .iter()
                    .zip(&supplied)
                    .all(|(ty, argument)| value_matches(ty, &argument.value)))
            .then(|| (8, (0..total).collect()))
        });
        if let Some((score, order)) = arranged {
            if exact {
                if best.as_ref().is_none_or(|(known, _)| score < *known) {
                    let arguments = order
                        .into_iter()
                        .map(|index| Rc::clone(&supplied[index].value))
                        .collect();
                    let call = Call {
                        function: Rc::clone(option),
                        arguments,
                        span,
                    };
                    if score == 0 {
                        return Ok(Flow::TailCall(call));
                    }
                    best = Some((score, call));
                }
            } else {
                partial.push(Rc::clone(option));
            }
        }
    }
    if let Some((_, call)) = best {
        return Ok(Flow::TailCall(call));
    }
    if partial.is_empty() {
        return Err(EvalError {
            span,
            kind: EvalErrorKind::NoMatchingFunction(name.clone()),
        });
    }
    Ok(Flow::Value(Rc::new(Value::Function(FunctionValue {
        options: partial,
        supplied,
    }))))
}

fn arrange_arguments(types: &[Type], arguments: &[Argument]) -> Option<(u32, Vec<usize>)> {
    let expected = types
        .iter()
        .map(|ty| ty.annotation.case)
        .collect::<Vec<_>>();
    let primary = arguments
        .iter()
        .map(|argument| argument.cases[0])
        .collect::<Vec<_>>();
    if let Some(order) = argument_order(&expected, &primary)
        && types
            .iter()
            .zip(&order)
            .all(|(ty, &index)| value_matches(ty, &arguments[index].value))
    {
        let score = expected
            .iter()
            .zip(&order)
            .map(|(case, &index)| u32::from(*case != primary[index]))
            .sum();
        return Some((score, order));
    }
    let mut available: Vec<_> = (0..arguments.len()).collect();
    let mut ordered = Vec::new();
    let mut score = 0;
    for ty in types {
        let Some((position, priority)) = available
            .iter()
            .enumerate()
            .filter_map(|(position, &index)| {
                let argument = &arguments[index];
                if !value_matches(ty, &argument.value) {
                    return None;
                }
                let case = ty.annotation.case;
                let priority = if argument.cases[0] == case {
                    0
                } else if argument.cases.contains(&case) {
                    2
                } else if argument.cases.contains(&Case::Nominative)
                    || matches!(
                        (case, argument.cases[0]),
                        (Case::Possessive, Case::Accusative) | (Case::Accusative, Case::Possessive)
                    )
                {
                    3
                } else if argument.flexible
                    && !(case == Case::Instrumental && argument.cases[0] == Case::Genitive)
                {
                    4
                } else {
                    return None;
                };
                Some((position, priority))
            })
            .min_by_key(|&(_, priority)| priority)
        else {
            continue;
        };
        score += priority;
        ordered.push(available.remove(position));
    }
    available.is_empty().then_some((score, ordered))
}

fn value_matches(ty: &Type, value: &Value) -> bool {
    match &ty.kind {
        TypeKind::Primitive(primitive) => {
            matches!(value, Value::Literal(literal) if literal.primitive_type() == *primitive)
        }
        TypeKind::Named(name) => match value {
            Value::Constructor { ty, .. } => name.matches(ty),
            Value::Set(_) => name.qualifiers.is_empty() && name.name.as_ref() == "küme",
            Value::Dictionary(_) => name.qualifiers.is_empty() && name.name.as_ref() == "sözlük",
            _ => false,
        },
        TypeKind::Application(constructor, parts) => {
            if !value_matches(constructor, value) {
                return false;
            }
            match (parts.as_slice(), value) {
                ([element], Value::Constructor { name, fields, .. })
                    if name.name.as_ref() == "eki" =>
                {
                    fields
                        .first()
                        .is_none_or(|head| value_matches(element, head))
                }
                ([left, right], Value::Constructor { name, fields, .. })
                    if name.name.as_ref() == "ikilisi" && fields.len() == 2 =>
                {
                    value_matches(left, &fields[0]) && value_matches(right, &fields[1])
                }
                _ => true,
            }
        }
        TypeKind::Function(..) => matches!(value, Value::Function(_)),
        TypeKind::Variable(_) | TypeKind::Rigid(_) => true,
    }
}

fn match_pattern(pattern: &Pattern, value: &RcValue, environment: &mut Environment) -> bool {
    match &pattern.kind {
        PatternKind::Wildcard => true,
        PatternKind::Variable(name) => {
            environment.insert(name.clone(), Rc::clone(value));
            true
        }
        PatternKind::Literal(literal) => {
            matches!(value.as_ref(), Value::Literal(item) if literal == item)
        }
        PatternKind::Constructor(name, patterns) => {
            let Value::Constructor {
                name: constructor,
                fields,
                cases,
                ..
            } = value.as_ref()
            else {
                return false;
            };
            if !name.matches(constructor) || patterns.len() != fields.len() {
                return false;
            }
            let actual = patterns
                .iter()
                .map(|pat| pat.annotation.case)
                .collect::<Vec<_>>();
            if let Some(order) = argument_order(cases, &actual) {
                order
                    .iter()
                    .zip(fields)
                    .all(|(&index, field)| match_pattern(&patterns[index], field, environment))
            } else {
                patterns
                    .iter()
                    .zip(fields)
                    .all(|(pattern, field)| match_pattern(pattern, field, environment))
            }
        }
        PatternKind::List(patterns) => {
            let mut rest = value;
            for pattern in patterns {
                let Value::Constructor { name, fields, .. } = rest.as_ref() else {
                    return false;
                };
                let [head, tail] = fields.as_slice() else {
                    return false;
                };
                if name.name.as_ref() != "eki" || !match_pattern(pattern, head, environment) {
                    return false;
                }
                rest = tail;
            }
            matches!(rest.as_ref(), Value::Constructor { name, fields, .. } if name.name.as_ref() == "boş" && fields.is_empty())
        }
    }
}

fn literal_value(value: Literal) -> RcValue {
    Rc::new(Value::Literal(value))
}

fn constructed(name: &str, ty: &str, fields: Vec<RcValue>) -> RcValue {
    Rc::new(Value::Constructor {
        name: Identifier::simple(name),
        ty: Identifier::simple(ty),
        cases: match name {
            "eki" => vec![Case::Genitive, Case::Dative],
            "varlığı" | "durumu" => vec![Case::Genitive],
            "ikilisi" => vec![Case::Instrumental, Case::Nominative],
            _ => vec![Case::Nominative; fields.len()],
        },
        fields,
    })
}

fn list(items: Vec<RcValue>) -> RcValue {
    items.into_iter().rev().enumerate().fold(
        constructed("boş", "liste", Vec::new()),
        |tail, (index, item)| {
            Rc::new(Value::Constructor {
                name: Identifier::simple("eki"),
                ty: Identifier::simple("liste"),
                fields: vec![item, tail],
                cases: vec![
                    Case::Genitive,
                    if index == 0 {
                        Case::Nominative
                    } else {
                        Case::Dative
                    },
                ],
            })
        },
    )
}
