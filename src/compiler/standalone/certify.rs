//! Check that scalar typed bodies make the same choices as native dispatch.

use std::cell::RefCell;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::Path;

use crate::ast::{
    Clause, Expression, ExpressionKind, Identifier, Literal, PatternKind, PrimitiveType, Statement,
    Type, TypeKind,
};
use crate::engine::{BUILTIN_ROOT, SourceStatement};
use crate::names::{infinitive_stem, reference_names};
use crate::runtime::emit::probe_scalar_call;
use crate::typecheck::{CallTarget, Checked, ResolvedCall, Term};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ScalarResult {
    Integer,
    Boolean,
}

use ScalarResult::{Boolean, Integer};

type Locals = HashMap<Identifier, ScalarResult>;

pub(super) fn functions(
    units: &[&SourceStatement],
    checked: &[Checked],
    calls: &HashMap<usize, &ResolvedCall>,
) -> BTreeMap<usize, ScalarResult> {
    let proof = Proof::new(units, checked, calls);
    units
        .iter()
        .enumerate()
        .filter_map(|(unit, source)| {
            let Statement::Function { parameters, .. } = &source.statement else {
                return None;
            };
            if parameters.is_empty() || !parameters.iter().all(|p| scalar_type(&p.ty).is_some()) {
                return None;
            }
            Some((unit, proof.function(unit)?))
        })
        .collect()
}

struct Definition<'a> {
    unit: usize,
    name: &'a Identifier,
    domains: Vec<&'a Type>,
    constructor: bool,
}

struct Proof<'a> {
    units: &'a [&'a SourceStatement],
    checked: &'a [Checked],
    calls: &'a HashMap<usize, &'a ResolvedCall>,
    definitions: HashMap<&'a Identifier, Vec<Definition<'a>>>,
    values: HashSet<&'a Identifier>,
    boolean: Option<usize>,
    functions: RefCell<HashMap<usize, Option<ScalarResult>>>,
}

#[derive(Clone, Copy)]
struct Context {
    unit: usize,
    result: ScalarResult,
}

impl<'a> Proof<'a> {
    fn new(
        units: &'a [&'a SourceStatement],
        checked: &'a [Checked],
        calls: &'a HashMap<usize, &'a ResolvedCall>,
    ) -> Self {
        let mut definitions: HashMap<_, Vec<_>> = HashMap::new();
        let mut values = HashSet::new();
        let mut boolean_types = 0;
        let mut boolean_constructors = 0;
        let mut boolean = None;
        for (unit, source) in units.iter().enumerate() {
            let mut register = |name, domains, constructor| {
                definitions.entry(name).or_default().push(Definition {
                    unit,
                    name,
                    domains,
                    constructor,
                });
            };
            match &source.statement {
                Statement::Function {
                    name, parameters, ..
                }
                | Statement::PrimitiveFunction {
                    name, parameters, ..
                } => {
                    register(
                        &name.identifier,
                        parameters.iter().map(|p| &p.ty).collect(),
                        false,
                    );
                }
                Statement::Type {
                    name, constructors, ..
                } => {
                    if plain(&name.identifier, "doğruluk") {
                        boolean_types += 1;
                        if bundled(source, "temel.kip")
                            && constructors.len() == 2
                            && constructors.iter().all(|constructor| {
                                truth(&constructor.name.identifier).is_some()
                                    && constructor.fields.is_empty()
                            })
                        {
                            boolean = Some(unit);
                        }
                    }
                    for constructor in constructors {
                        boolean_constructors +=
                            usize::from(truth(&constructor.name.identifier).is_some());
                        register(
                            &constructor.name.identifier,
                            constructor.fields.iter().collect(),
                            true,
                        );
                    }
                }
                Statement::Value { name, .. } => {
                    values.insert(&name.identifier);
                }
                _ => {}
            }
        }
        if boolean_types != 1 || boolean_constructors != 2 {
            boolean = None;
        }
        Self {
            units,
            checked,
            calls,
            definitions,
            values,
            boolean,
            functions: RefCell::new(HashMap::new()),
        }
    }

    fn function(&self, unit: usize) -> Option<ScalarResult> {
        if let Some(checked) = self.functions.borrow().get(&unit) {
            return *checked;
        }
        // A dependency revisiting a function already under proof is a cycle.
        self.functions.borrow_mut().insert(unit, None);
        let result = self.function_body(unit);
        self.functions.borrow_mut().insert(unit, result);
        result
    }

    fn function_body(&self, unit: usize) -> Option<ScalarResult> {
        let Statement::Function {
            parameters,
            result,
            clauses,
            infinitive,
            ..
        } = &self.units[unit].statement
        else {
            return None;
        };
        if *infinitive {
            return None;
        }
        let result = match result {
            Some(ty) => scalar_type(ty)?,
            None => scalar_term(self.checked.get(unit)?.ty.as_ref()?)?,
        };
        if result == Boolean {
            self.boolean?;
        }
        let subject = scalar_type(&parameters.first()?.ty)?;
        let mut locals = Locals::new();
        for parameter in parameters {
            let shape = scalar_type(&parameter.ty)?;
            if locals
                .insert(parameter.name.identifier.clone(), shape)
                .is_some()
            {
                return None;
            }
        }
        let context = Context { unit, result };
        (self.clauses(clauses, subject, &locals, context, true, false)? == result).then_some(result)
    }

    fn clauses(
        &self,
        clauses: &[Clause],
        subject: ScalarResult,
        locals: &Locals,
        context: Context,
        tail: bool,
        has_error_branch: bool,
    ) -> Option<ScalarResult> {
        let mut result = None;
        let mut truth_seen = [false; 2];
        for clause in clauses {
            let mut frame = locals.clone();
            let exhaustive = match &clause.pattern.kind {
                PatternKind::Wildcard => true,
                PatternKind::Variable(name) => {
                    frame.insert(name.clone(), subject);
                    true
                }
                PatternKind::Literal(Literal::Integer(_)) if subject == Integer => false,
                PatternKind::Constructor(name, fields)
                    if subject == Boolean && fields.is_empty() && self.boolean.is_some() =>
                {
                    truth_seen[usize::from(truth(name)?)] = true;
                    false
                }
                _ => return None,
            };
            let branch = self.expression(&clause.body, &frame, context, tail)?;
            if result.is_some_and(|shape| shape != branch) {
                return None;
            }
            result = Some(branch);
            if exhaustive {
                return result;
            }
        }
        (has_error_branch || truth_seen == [true; 2])
            .then_some(result)
            .flatten()
    }

    fn expression(
        &self,
        expression: &Expression,
        locals: &Locals,
        context: Context,
        tail: bool,
    ) -> Option<ScalarResult> {
        match &expression.kind {
            ExpressionKind::Literal(Literal::Integer(_)) => Some(Integer),
            ExpressionKind::Reference { .. } => self.call(expression, &[], locals, context, tail),
            ExpressionKind::Apply {
                function,
                arguments,
            } => self.call(function, arguments, locals, context, tail),
            ExpressionKind::Ascribe(ty, value) => {
                let found = self.expression(value, locals, context, tail)?;
                (scalar_type(ty)? == found).then_some(found)
            }
            ExpressionKind::Sequence(first, second) => {
                if let ExpressionKind::Bind { name, value } = &first.kind {
                    let shape = self.expression(value, locals, context, false)?;
                    let mut inner = locals.clone();
                    inner.insert(name.identifier.clone(), shape);
                    self.expression(second, &inner, context, tail)
                } else {
                    self.expression(first, locals, context, false)?;
                    self.expression(second, locals, context, tail)
                }
            }
            ExpressionKind::Match { scrutinee, clauses } => {
                let subject = self.expression(scrutinee, locals, context, false)?;
                self.clauses(clauses, subject, locals, context, tail, true)
            }
            _ => None,
        }
    }

    fn call(
        &self,
        reference: &Expression,
        arguments: &[Expression],
        locals: &Locals,
        context: Context,
        tail: bool,
    ) -> Option<ScalarResult> {
        let ExpressionKind::Reference { identifier, .. } = &reference.kind else {
            return None;
        };
        let selected = self.calls.get(&std::ptr::from_ref(reference).addr())?;
        let names = reference_names(reference);
        if let Some((name, &shape)) = names
            .iter()
            .find_map(|name| Some((name, locals.get(name)?)))
        {
            return (arguments.is_empty()
                && matches!(&selected.target, CallTarget::Local(local) if local == name)
                && scalar_term(&selected.result) == Some(shape))
            .then_some(shape);
        }
        if arguments.is_empty() && infinitive_stem(&identifier.name).is_some() {
            return None;
        }
        let shapes: Vec<_> = arguments
            .iter()
            .map(|argument| self.expression(argument, locals, context, false))
            .collect::<Option<_>>()?;
        let CallTarget::Definition {
            unit, name, order, ..
        } = &selected.target
        else {
            return None;
        };
        let (winner, positions) = self.unique_winner(&names, arguments, &shapes, locals)?;
        if winner.unit != *unit
            || winner.name != name
            || !order.iter().copied().eq(positions.into_iter().map(Some))
        {
            return None;
        }
        let result = match &self.units[*unit].statement {
            Statement::Type { .. } if self.boolean == Some(*unit) && shapes.is_empty() => {
                truth(name)?;
                Boolean
            }
            Statement::PrimitiveFunction { .. } if shapes.as_slice() == [Integer, Integer] => {
                match name.to_string().as_str() {
                    "toplam" | "fark" | "çarpım" | "bölüm" | "kalan" => Integer,
                    "eşitlik" | "küçüklük" | "küçük-eşitlik" | "büyüklük" | "büyük-eşitlik" =>
                    {
                        self.boolean?;
                        Boolean
                    }
                    _ => return None,
                }
            }
            Statement::Function { .. } if *unit == context.unit && tail => context.result,
            Statement::Function { parameters, .. } if *unit != context.unit => {
                if parameters.len() != shapes.len() {
                    return None;
                }
                for (parameter, slot) in parameters.iter().zip(order) {
                    if scalar_type(&parameter.ty)? != shapes[(*slot)?] {
                        return None;
                    }
                }
                self.function(*unit)?
            }
            _ => return None,
        };
        (scalar_term(&selected.result) == Some(result)).then_some(result)
    }

    fn unique_winner(
        &self,
        names: &[Identifier],
        arguments: &[Expression],
        shapes: &[ScalarResult],
        locals: &Locals,
    ) -> Option<(&Definition<'_>, Vec<usize>)> {
        let mut winner = None;
        let mut best_score = u32::MAX;
        let mut tied = false;
        for name in names {
            // A value ends runtime global definition lookup, including when it
            // shadows definitions under the same spelling.
            if self.values.contains(name) {
                break;
            }
            for candidate in self.definitions.get(name).into_iter().flatten() {
                if let Some((score, order)) = probe_scalar_call(
                    &candidate.domains,
                    arguments,
                    shapes.iter().map(|&shape| shape == Boolean),
                    |name| locals.contains_key(name),
                    candidate.constructor,
                ) {
                    if score < best_score {
                        best_score = score;
                        winner = Some((candidate, order));
                        tied = false;
                    } else if score == best_score {
                        tied = true;
                    }
                }
            }
        }
        // A unique lowest-scoring exact call wins regardless of definition
        // priority. Longer arities produce partials only without an exact call.
        if tied { None } else { winner }
    }
}

pub(super) fn scalar_type(ty: &Type) -> Option<ScalarResult> {
    match &ty.kind {
        TypeKind::Primitive(PrimitiveType::Integer) => Some(Integer),
        TypeKind::Named(name) if plain(name, "doğruluk") => Some(Boolean),
        _ => None,
    }
}

fn scalar_term(ty: &Term) -> Option<ScalarResult> {
    match ty {
        Term::Primitive(PrimitiveType::Integer) => Some(Integer),
        Term::Named(name, args) if args.is_empty() && plain(name, "doğruluk") => Some(Boolean),
        _ => None,
    }
}

pub(super) fn truth(name: &Identifier) -> Option<bool> {
    match (name.qualifiers.as_slice(), name.name.as_ref()) {
        ([], "doğru") => Some(true),
        ([], "yanlış") => Some(false),
        _ => None,
    }
}

fn plain(name: &Identifier, spelling: &str) -> bool {
    name.qualifiers.is_empty() && name.name.as_ref() == spelling
}

fn bundled(unit: &SourceStatement, relative: &str) -> bool {
    unit.path.strip_prefix(BUILTIN_ROOT).ok() == Some(Path::new(relative))
}
