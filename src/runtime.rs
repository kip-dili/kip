//! Case-ordered evaluation and overload dispatch.
#[cfg(all(kip_frontend, target_arch = "x86_64", target_os = "linux"))]
pub(crate) mod emit;
#[cfg(kip_frontend)]
mod lowered;
#[cfg(kip_frontend)]
mod primitives;
#[cfg(kip_frontend)]
mod trace;

#[cfg(kip_frontend)]
use std::borrow::Cow;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::convert::Infallible;
use std::fmt;

#[cfg(kip_frontend)]
use lowered::{Binding, Executable, ExecutableClause, Kind, Reference};
use std::io::{BufRead, Write};
use std::ops::Deref;
use std::path::PathBuf;
use std::rc::Rc;

use crate::ast::{Case, Identifier, Literal, Pattern, PatternKind, Type, TypeKind, argument_order};
#[cfg(kip_frontend)]
use crate::ast::{Clause, Expression, ExpressionKind, Parameter, Statement};
#[cfg(kip_frontend)]
use crate::names::{infinitive_stem, reference_names};
use crate::source::Span;
pub(crate) use primitives::show_float;

type Result<T> = std::result::Result<T, EvalError>;
type RcValue = Rc<Value>;
type Environment = HashMap<Identifier, RcValue>;
#[cfg(kip_frontend)]
type Frame = [Option<RcValue>];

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

    #[cfg(kip_frontend)]
    fn evaluates_bare(&self, case: Case, identifier: &Identifier) -> bool {
        self.evaluates_bare_case(case, infinitive_stem(&identifier.name).is_some())
    }

    fn evaluates_bare_case(&self, case: Case, infinitive: bool) -> bool {
        !infinitive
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
    #[cfg(kip_frontend)]
    User {
        parameters: Vec<Parameter>,
        clauses: Vec<Clause>,
        execution: Vec<ExecutableClause>,
        frame_size: usize,
    },
    #[cfg(not(kip_frontend))]
    Native(native::Function),
    Primitive,
    Constructor(Identifier),
}

#[derive(Debug, Clone)]
struct Argument {
    value: RcValue,
    cases: ArgumentCases,
    flexible: bool,
}

#[derive(Debug, Clone, Copy)]
struct ArgumentCases {
    primary: Case,
    available: u16,
}

impl ArgumentCases {
    #[cfg(kip_frontend)]
    fn new(primary: Case) -> Self {
        let mut available = 1 << primary as u8;
        if primary == Case::Possessive {
            available |= 1 << Case::Nominative as u8;
        }
        Self { primary, available }
    }

    #[cfg(kip_frontend)]
    fn from_expression(expression: &Expression) -> Self {
        let mut cases = Self::new(expression.annotation.case);
        if let ExpressionKind::Reference { candidates, .. } = &expression.kind {
            for (_, case) in candidates {
                cases.available |= 1 << *case as u8;
            }
        }
        cases
    }

    fn contains(self, case: Case) -> bool {
        self.available & (1 << case as u8) != 0
    }
}

enum ArgumentBuffer<T> {
    Empty,
    One([T; 1]),
    Two([T; 2]),
    Three([T; 3]),
    Heap(Vec<T>),
}

impl<T> ArgumentBuffer<T> {
    fn try_collect<E>(
        mut values: impl ExactSizeIterator<Item = std::result::Result<T, E>>,
    ) -> std::result::Result<Self, E> {
        Ok(match values.len() {
            0 => Self::Empty,
            1 => Self::One([values.next().unwrap()?]),
            2 => Self::Two([values.next().unwrap()?, values.next().unwrap()?]),
            3 => Self::Three([
                values.next().unwrap()?,
                values.next().unwrap()?,
                values.next().unwrap()?,
            ]),
            _ => Self::Heap(values.collect::<std::result::Result<_, _>>()?),
        })
    }

    fn collect(values: impl ExactSizeIterator<Item = T>) -> Self {
        Self::try_collect(values.map(Ok::<_, Infallible>)).unwrap()
    }

    fn map<U>(self, transform: impl FnMut(T) -> U) -> ArgumentBuffer<U> {
        match self {
            Self::Empty => ArgumentBuffer::Empty,
            Self::One(values) => ArgumentBuffer::One(values.map(transform)),
            Self::Two(values) => ArgumentBuffer::Two(values.map(transform)),
            Self::Three(values) => ArgumentBuffer::Three(values.map(transform)),
            Self::Heap(values) => ArgumentBuffer::Heap(values.into_iter().map(transform).collect()),
        }
    }

    fn into_vec(self) -> Vec<T> {
        match self {
            Self::Empty => Vec::new(),
            Self::One(values) => values.into(),
            Self::Two(values) => values.into(),
            Self::Three(values) => values.into(),
            Self::Heap(values) => values,
        }
    }
}

impl<T> Deref for ArgumentBuffer<T> {
    type Target = [T];

    fn deref(&self) -> &Self::Target {
        match self {
            Self::Empty => &[],
            Self::One(values) => values,
            Self::Two(values) => values,
            Self::Three(values) => values,
            Self::Heap(values) => values,
        }
    }
}

struct Call {
    function: Rc<Definition>,
    arguments: ArgumentBuffer<RcValue>,
    span: Span,
}

#[cfg(kip_frontend)]
impl Call {
    fn bindings(&self, parameters: &[Parameter]) -> Environment {
        parameters
            .iter()
            .zip(self.arguments.iter())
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
    #[cfg(kip_frontend)]
    global_sites: usize,
    #[cfg(not(kip_frontend))]
    definitions_sealed: bool,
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
            #[cfg(kip_frontend)]
            global_sites: 0,
            #[cfg(not(kip_frontend))]
            definitions_sealed: false,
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

    #[cfg(kip_frontend)]
    pub fn statement(&mut self, statement: Statement) -> Result<Option<RcValue>> {
        match statement {
            Statement::Value { name, value, .. } => {
                let value = self.evaluate(&value)?;
                self.set_value(name.identifier, value);
            }
            Statement::Function {
                name,
                parameters,
                clauses,
                ..
            } => {
                let (execution, frame_size) =
                    lowered::clauses(&clauses, &parameters, &mut self.global_sites);
                self.register(Definition {
                    name: name.identifier,
                    arguments: parameters.iter().map(|param| param.ty.clone()).collect(),
                    implementation: Implementation::User {
                        parameters,
                        clauses,
                        execution,
                        frame_size,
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

    #[cfg(kip_frontend)]
    pub fn evaluate(&mut self, expression: &Expression) -> Result<RcValue> {
        let (expression, frame_size) = lowered::expression(expression);
        self.evaluate_in(&expression, &mut vec![None; frame_size])
    }

    fn set_value(&mut self, name: Identifier, value: RcValue) {
        self.values.insert(name, value);
        self.cached_globals.clear();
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

    #[cfg(kip_frontend)]
    fn evaluate_in(&mut self, expression: &Executable, context: &mut Frame) -> Result<RcValue> {
        let flow = self.tail(expression, context)?;
        self.force(flow)
    }

    fn force(&mut self, flow: Flow) -> Result<RcValue> {
        match flow {
            Flow::Value(value) => Ok(value),
            Flow::TailCall(call) => self.invoke(call),
        }
    }

    #[cfg(kip_frontend)]
    fn tail(&mut self, expression: &Executable, environment: &mut Frame) -> Result<Flow> {
        let span = expression.annotation.span;
        match &expression.kind {
            Kind::Literal(literal) => Ok(Flow::Value(literal_value(literal.clone()))),
            Kind::List(items) => {
                let items = items
                    .iter()
                    .map(|item| self.evaluate_in(item, environment))
                    .collect::<Result<Vec<_>>>()?;
                Ok(Flow::Value(list(items)))
            }
            Kind::Ascribe(expression) => self.tail(expression, environment),
            Kind::Reference(reference) => {
                let identifier = &reference.identifier;
                let value = self.resolve_lowered(reference, span, environment)?;
                let Value::Function(function) = value.as_ref() else {
                    return Ok(Flow::Value(value));
                };
                if function.evaluates_bare(expression.annotation.case, identifier) {
                    select_call(function, ArgumentBuffer::Empty, identifier, span)
                } else {
                    Ok(Flow::Value(value))
                }
            }
            Kind::Apply(function, arguments) => {
                let callee = if let Kind::Reference(reference) = &function.kind {
                    self.resolve_lowered(reference, function.annotation.span, environment)?
                } else {
                    self.evaluate_in(function, environment)?
                };
                let Value::Function(closures) = callee.as_ref() else {
                    return Err(EvalError {
                        span,
                        kind: EvalErrorKind::ExpectedFunction,
                    });
                };
                if let [left, right] = arguments.as_slice()
                    && left.annotation.case != right.annotation.case
                    && closures.supplied.is_empty()
                    && matches!(
                        closures.options[0].implementation,
                        Implementation::Primitive
                    )
                {
                    let first = self.evaluate_in(left, environment)?;
                    let second = self.evaluate_in(right, environment)?;
                    if let Some((primitive, swap)) = exact_binary_primitive(
                        closures,
                        (left.annotation.case, right.annotation.case),
                        (&first, &second),
                    ) {
                        let inputs = if swap {
                            [second, first]
                        } else {
                            [first, second]
                        };
                        return self
                            .primitive(&primitive.name, &inputs, span)
                            .map(Flow::Value);
                    }
                    return select_call(
                        closures,
                        ArgumentBuffer::Two([
                            Argument::from_expression(left, first),
                            Argument::from_expression(right, second),
                        ]),
                        closures.name(),
                        span,
                    );
                }
                let args = ArgumentBuffer::try_collect(arguments.iter().map(|argument| {
                    let value = self.evaluate_in(argument, environment)?;
                    Ok(Argument::from_expression(argument, value))
                }))?;
                select_call(closures, args, closures.name(), span)
            }
            Kind::Bind => Err(EvalError {
                span,
                kind: EvalErrorKind::BindingOutsideSequence,
            }),
            Kind::Sequence {
                first,
                slot,
                second,
            } => {
                let value = self.evaluate_in(first, environment)?;
                if let Some(slot) = *slot {
                    environment[slot] = Some(value);
                }
                self.tail(second, environment)
            }
            Kind::Match(scrutinee, clauses) => {
                let subject = self.evaluate_in(scrutinee, environment)?;
                let body = select_executable_clause(clauses, Some(&subject), environment).ok_or(
                    EvalError {
                        span,
                        kind: EvalErrorKind::NoMatchingClause,
                    },
                )?;
                self.tail(body, environment)
            }
        }
    }

    #[cfg(kip_frontend)]
    fn resolve_lowered(
        &mut self,
        reference: &Reference,
        span: Span,
        environment: &Frame,
    ) -> Result<RcValue> {
        match &reference.binding {
            Binding::Local(slot) => Ok(Rc::clone(
                environment[*slot].as_ref().expect("bound local slot"),
            )),
            Binding::Global { names, slot } => {
                self.resolve_cached_global(span, *slot, || (&reference.identifier, names))
            }
        }
    }

    fn resolve_cached_global<'a>(
        &mut self,
        span: Span,
        slot: Option<usize>,
        metadata: impl FnOnce() -> (&'a Identifier, &'a [Identifier]),
    ) -> Result<RcValue> {
        let Some(slot) = slot else {
            let (identifier, names) = metadata();
            return self.resolve_global(identifier, span, names);
        };
        if let Some(Some(value)) = self.cached_globals.get(slot) {
            return Ok(Rc::clone(value));
        }
        let (identifier, names) = metadata();
        let value = self.resolve_global(identifier, span, names)?;
        if slot >= self.cached_globals.len() {
            self.cached_globals.resize_with(slot + 1, || None);
        }
        self.cached_globals[slot] = Some(Rc::clone(&value));
        Ok(value)
    }

    #[cfg(kip_frontend)]
    fn resolve_reference(
        &self,
        expression: &Expression,
        environment: &Environment,
    ) -> Result<RcValue> {
        let identifier = expression
            .reference_name()
            .expect("resolution requires a reference");
        if let Some(value) = environment.get(identifier) {
            return Ok(Rc::clone(value));
        }
        let names = reference_names(expression);
        if let Some(value) = names.iter().skip(1).find_map(|name| environment.get(name)) {
            return Ok(Rc::clone(value));
        }
        self.resolve_global(identifier, expression.annotation.span, &names)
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
                        fields: call.arguments.into_vec(),
                        cases: call
                            .function
                            .arguments
                            .iter()
                            .map(|ty| ty.annotation.case)
                            .collect(),
                    }));
                }
                #[cfg(not(kip_frontend))]
                Implementation::Native(body) => {
                    let previous = self.active_definition.replace(Rc::clone(&call.function));
                    let next = body(self, &call.arguments, span);
                    self.active_definition = previous;
                    match next?.0 {
                        Flow::Value(value) => return Ok(value),
                        Flow::TailCall(next) => call = next,
                    }
                }
                #[cfg(kip_frontend)]
                Implementation::User {
                    execution,
                    frame_size,
                    ..
                } => {
                    let mut frame = vec![None; *frame_size];
                    for (slot, argument) in call.arguments.iter().enumerate() {
                        frame[slot] = Some(Rc::clone(argument));
                    }
                    let body =
                        select_executable_clause(execution, call.arguments.first(), &mut frame)
                            .ok_or(EvalError {
                                span,
                                kind: EvalErrorKind::NoMatchingClause,
                            })?;
                    let previous = self.active_definition.replace(Rc::clone(&call.function));
                    let next = self.tail(body, &mut frame);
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

#[cfg(kip_frontend)]
fn select_executable_clause<'a>(
    clauses: &'a [ExecutableClause],
    subject: Option<&RcValue>,
    frame: &mut Frame,
) -> Option<&'a Executable> {
    clauses.iter().find_map(|clause| {
        if matches!(clause.pattern.kind, PatternKind::Wildcard) {
            return Some(&clause.body);
        }
        // Each clause has its own capture slots, even when a pattern fails partway.
        match_pattern_with(&clause.pattern, subject?, &mut |name, value| {
            let (_, slot) = clause
                .bindings
                .iter()
                .find(|(bound, _)| bound == name)
                .expect("compiled pattern variable");
            frame[*slot] = Some(Rc::clone(value));
        })
        .then_some(&clause.body)
    })
}

#[cfg(kip_frontend)]
impl Argument {
    fn from_expression(argument: &Executable, value: RcValue) -> Self {
        Self {
            value,
            cases: argument.grammatical_cases(),
            flexible: match &argument.kind {
                Kind::Apply(..) => true,
                Kind::Reference(reference) => matches!(reference.binding, Binding::Local(_)),
                _ => false,
            },
        }
    }
}

// Score zero requires exact primary cases. With two distinct cases, each
// signature has at most one such ordering. The first matching signature
// always wins over partial applications and candidates scored above zero.
fn exact_binary_primitive<'a>(
    function: &'a FunctionValue,
    cases: (Case, Case),
    (first, second): (&Value, &Value),
) -> Option<(&'a Definition, bool)> {
    for definition in &function.options {
        let [left, right] = definition.arguments.as_slice() else {
            continue;
        };
        let expected = (left.annotation.case, right.annotation.case);
        let swap = if expected == cases {
            false
        } else if expected == (cases.1, cases.0) {
            true
        } else {
            continue;
        };
        let (left_value, right_value) = if swap {
            (second, first)
        } else {
            (first, second)
        };
        if value_matches(left, left_value) && value_matches(right, right_value) {
            return matches!(definition.implementation, Implementation::Primitive)
                .then_some((definition, swap));
        }
    }
    None
}

#[cfg(kip_frontend)]
fn select_clause<'a, 'env, T: 'a>(
    mut clauses: impl Iterator<Item = (&'a Pattern, &'a T)>,
    subject: Option<&RcValue>,
    environment: &'env Environment,
) -> Option<(&'a T, Cow<'env, Environment>)> {
    clauses.find_map(|(pattern, body)| {
        if matches!(pattern.kind, PatternKind::Wildcard) {
            return Some((body, Cow::Borrowed(environment)));
        }
        let subject = subject?;
        let mut bindings = environment.clone();
        match_pattern(pattern, subject, &mut bindings).then_some((body, Cow::Owned(bindings)))
    })
}

fn select_call(
    function: &FunctionValue,
    arguments: ArgumentBuffer<Argument>,
    name: &Identifier,
    span: Span,
) -> Result<Flow> {
    let supplied = match (function.supplied.as_slice(), arguments) {
        ([], arguments) => arguments,
        ([captured], ArgumentBuffer::One([argument])) => {
            ArgumentBuffer::Two([captured.clone(), argument])
        }
        (captured, arguments) => {
            let mut supplied = captured.to_vec();
            supplied.extend_from_slice(&arguments);
            ArgumentBuffer::Heap(supplied)
        }
    };
    let total = supplied.len();
    let mut inline_order = [0; 8];
    let mut heap_order;
    let order = if total <= inline_order.len() {
        &mut inline_order[..total]
    } else {
        heap_order = vec![0; total];
        &mut heap_order
    };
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
                .zip(supplied.iter())
                .all(|(ty, argument)| {
                    ty.annotation.case == argument.cases.primary
                        && value_matches(ty, &argument.value)
                })
        {
            return Ok(Flow::TailCall(Call {
                function: Rc::clone(option),
                arguments: supplied.map(|argument| argument.value),
                span,
            }));
        }
        let score = arrange_call(
            &option.arguments,
            &supplied,
            order,
            matches!(option.implementation, Implementation::Constructor(_)),
        );
        if let Some(score) = score {
            if exact {
                if best.as_ref().is_none_or(|(known, _)| score < *known) {
                    let arguments = ArgumentBuffer::collect(
                        order.iter().map(|&index| Rc::clone(&supplied[index].value)),
                    );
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
        supplied: supplied.into_vec(),
    }))))
}

fn arrange_call(
    types: &[Type],
    arguments: &[Argument],
    order: &mut [usize],
    constructor: bool,
) -> Option<u32> {
    arrange_with(
        types,
        arguments,
        order,
        constructor,
        |ty| ty.annotation.case,
        |argument| (argument.cases, argument.flexible),
        |_, ty, _, argument| value_matches(ty, &argument.value),
    )
}

/// Score an application using source cases and a caller-provided runtime shape
/// match. The order contains supplied argument indices in matched domain order.
/// As at runtime, omitted domains in a partial application have no slot.
#[cfg(all(kip_frontend, target_arch = "x86_64", target_os = "linux"))]
pub(crate) fn probe_argument_order(
    domains: &[&Type],
    expressions: &[Expression],
    is_local: impl Fn(&Identifier) -> bool,
    constructor: bool,
    compatible: impl Fn(usize, usize) -> bool,
) -> Option<(u32, Vec<usize>)> {
    let arguments = ArgumentBuffer::collect(expressions.iter().map(|expression| {
        let flexible = match expression.kind {
            ExpressionKind::Apply { .. } => true,
            ExpressionKind::Reference { .. } => reference_names(expression).iter().any(&is_local),
            _ => false,
        };
        (ArgumentCases::from_expression(expression), flexible)
    }));
    let mut order = vec![0; arguments.len()];
    let score = arrange_with(
        domains,
        &arguments,
        &mut order,
        constructor,
        |ty| ty.annotation.case,
        |argument| *argument,
        |domain, _, argument, _| compatible(domain, argument),
    )?;
    Some((score, order))
}

fn arrange_with<D, A>(
    domains: &[D],
    arguments: &[A],
    order: &mut [usize],
    constructor: bool,
    domain_case: impl Fn(&D) -> Case,
    argument_meta: impl Fn(&A) -> (ArgumentCases, bool),
    compatible: impl Fn(usize, &D, usize, &A) -> bool,
) -> Option<u32> {
    arrange_arguments(
        domains,
        arguments,
        order,
        domain_case,
        argument_meta,
        &compatible,
    )
    .or_else(|| {
        if constructor
            && domains.len() == arguments.len()
            && domains
                .iter()
                .zip(arguments)
                .enumerate()
                .all(|(index, (domain, argument))| compatible(index, domain, index, argument))
        {
            for (index, slot) in order.iter_mut().enumerate() {
                *slot = index;
            }
            Some(8)
        } else {
            None
        }
    })
}

fn arrange_arguments<D, A>(
    domains: &[D],
    arguments: &[A],
    order: &mut [usize],
    domain_case: impl Fn(&D) -> Case,
    argument_meta: impl Fn(&A) -> (ArgumentCases, bool),
    compatible: impl Fn(usize, &D, usize, &A) -> bool,
) -> Option<u32> {
    let mut inline_available = [true; 8];
    let mut heap_available;
    let available = if arguments.len() <= inline_available.len() {
        &mut inline_available[..arguments.len()]
    } else {
        heap_available = vec![true; arguments.len()];
        &mut heap_available
    };

    let find_primary = |case: Case, available: &[bool]| {
        arguments
            .iter()
            .zip(available)
            .position(|(argument, &unused)| unused && argument_meta(argument).0.primary == case)
    };
    if domains.len() == arguments.len() {
        let mut score = 0;
        let matched = domains.iter().enumerate().zip(order.iter_mut()).all(
            |((domain_index, domain), slot)| {
                let case = domain_case(domain);
                let Some(index) = find_primary(case, available)
                    .or_else(|| find_primary(Case::Nominative, available))
                else {
                    return false;
                };
                let argument = &arguments[index];
                if !compatible(domain_index, domain, index, argument) {
                    return false;
                }
                score += u32::from(argument_meta(argument).0.primary != case);
                *slot = index;
                available[index] = false;
                true
            },
        );
        if matched {
            return Some(score);
        }
    }

    available.fill(true);
    let mut matched = 0;
    let mut score = 0;
    for (domain_index, domain) in domains.iter().enumerate() {
        let case = domain_case(domain);
        let Some((index, priority)) = available
            .iter()
            .enumerate()
            .filter_map(|(index, &unused)| {
                if !unused {
                    return None;
                }
                let argument = &arguments[index];
                if !compatible(domain_index, domain, index, argument) {
                    return None;
                }
                let (cases, flexible) = argument_meta(argument);
                let priority = if cases.primary == case {
                    0
                } else if cases.contains(case) {
                    2
                } else if cases.contains(Case::Nominative)
                    || matches!(
                        (case, cases.primary),
                        (Case::Possessive, Case::Accusative) | (Case::Accusative, Case::Possessive)
                    )
                {
                    3
                } else if flexible
                    && !(case == Case::Instrumental && cases.primary == Case::Genitive)
                {
                    4
                } else {
                    return None;
                };
                Some((index, priority))
            })
            .min_by_key(|&(_, priority)| priority)
        else {
            continue;
        };
        score += priority;
        order[matched] = index;
        available[index] = false;
        matched += 1;
    }
    (matched == arguments.len()).then_some(score)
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

#[cfg(kip_frontend)]
fn match_pattern(pattern: &Pattern, value: &RcValue, environment: &mut Environment) -> bool {
    match_pattern_with(pattern, value, &mut |name, value| {
        environment.insert(name.clone(), Rc::clone(value));
    })
}

fn match_pattern_with(
    pattern: &Pattern,
    value: &RcValue,
    bind: &mut impl FnMut(&Identifier, &RcValue),
) -> bool {
    match &pattern.kind {
        PatternKind::Wildcard => true,
        PatternKind::Variable(name) => {
            bind(name, value);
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
            if fields.len() <= 1
                || cases.len() == patterns.len()
                    && cases
                        .iter()
                        .zip(patterns)
                        .all(|(case, pattern)| *case == pattern.annotation.case)
            {
                return patterns
                    .iter()
                    .zip(fields)
                    .all(|(pattern, field)| match_pattern_with(pattern, field, bind));
            }
            let actual = patterns
                .iter()
                .map(|pat| pat.annotation.case)
                .collect::<Vec<_>>();
            if let Some(order) = argument_order(cases, &actual) {
                order
                    .iter()
                    .zip(fields)
                    .all(|(&index, field)| match_pattern_with(&patterns[index], field, bind))
            } else {
                patterns
                    .iter()
                    .zip(fields)
                    .all(|(pattern, field)| match_pattern_with(pattern, field, bind))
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
                if name.name.as_ref() != "eki" || !match_pattern_with(pattern, head, bind) {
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
