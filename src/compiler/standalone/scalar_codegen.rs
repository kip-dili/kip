//! Lower certified scalar bodies without the experimental whole-program emitter.

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::fmt::Write as _;

use crate::ast::{Clause, Expression, ExpressionKind, Identifier, Literal, PatternKind, Statement};
use crate::engine::SourceStatement;
use crate::typecheck::{CallTarget, Checked, ResolvedCall, Term};

use super::certify::{self, ScalarResult};

type Locals = HashMap<Identifier, String>;
type Calls<'a> = HashMap<usize, &'a ResolvedCall>;

pub(super) fn generate(
    units: &[&SourceStatement],
    checked: &[Checked],
) -> (String, BTreeSet<usize>, BTreeSet<usize>) {
    let calls: Calls<'_> = checked
        .iter()
        .flat_map(|unit| &unit.calls)
        .map(|call| (call.site, call))
        .collect();
    let mut bodies = BTreeMap::new();
    let mut entries = BTreeSet::new();
    let mut predicates = BTreeSet::new();
    let mut source = String::from(
        "\nmod direct_scalar {\nuse super::{Datum, Integer, primitive_support, fail_no_matching_clause};\n",
    );
    for (unit, kind) in certify::functions(units, checked, &calls) {
        let Some(body) = Body::generate(units, &calls, unit, kind) else {
            return (String::new(), BTreeSet::new(), BTreeSet::new());
        };
        bodies.insert(unit, body.source);
        let Statement::Function { parameters, .. } = &units[unit].statement else {
            unreachable!()
        };
        if !parameters
            .iter()
            .all(|p| certify::scalar_type(&p.ty) == Some(ScalarResult::Integer))
        {
            continue;
        }
        entry(&mut source, unit, kind, body.arity);
        entries.insert(unit);
        if kind == ScalarResult::Boolean && body.arity == 2 {
            predicates.insert(unit);
        }
    }
    if entries.is_empty() {
        return (String::new(), entries, predicates);
    }
    for body in bodies.values() {
        source.push_str(body);
    }
    source.push_str("}\n");
    (source, entries, predicates)
}

fn entry(source: &mut String, unit: usize, kind: ScalarResult, arity: usize) {
    let pattern: Vec<_> = (0..arity)
        .map(|id| format!("Datum::Integer(arg{id})"))
        .collect();
    let arguments: Vec<_> = (0..arity).map(|id| format!("arg{id}.clone()")).collect();
    let wrap = match kind {
        ScalarResult::Integer => "Datum::Integer",
        ScalarResult::Boolean => "Datum::boolean",
    };
    writeln!(
        source,
        "pub(super) fn try_{unit}(args: &[Datum]) -> Option<Datum> {{\n\
         let [{}] = args else {{ return None; }};\n\
         Some({wrap}(scalar_{unit}({})))\n}}",
        pattern.join(", "),
        arguments.join(", "),
    )
    .unwrap();
}

struct Body {
    source: String,
    arity: usize,
}

struct Emitter<'a> {
    units: &'a [&'a SourceStatement],
    calls: &'a Calls<'a>,
    unit: usize,
    arity: usize,
    temporary: usize,
    loops: bool,
}

impl Body {
    fn generate(
        units: &[&SourceStatement],
        calls: &Calls<'_>,
        unit: usize,
        result: ScalarResult,
    ) -> Option<Self> {
        let Statement::Function {
            parameters,
            clauses,
            ..
        } = &units[unit].statement
        else {
            return None;
        };
        let arity = parameters.len();
        let mut emitter = Emitter {
            units,
            calls,
            unit,
            arity,
            temporary: 0,
            loops: false,
        };
        let mut locals = Locals::new();
        let signatures = parameters
            .iter()
            .enumerate()
            .map(|(index, parameter)| {
                let local = format!("arg{index}");
                let kind = rust_type(certify::scalar_type(&parameter.ty)?);
                locals.insert(parameter.name.identifier.clone(), local.clone());
                Some((local, kind))
            })
            .collect::<Option<Vec<_>>>()?;
        let subject = match signatures.first()?.1 {
            "Integer" => "arg0.clone()",
            _ => "arg0",
        };
        let body = emitter.branches(clauses, subject, &locals, true, None)?;
        let mutable = if emitter.loops { "mut " } else { "" };
        let declarations: Vec<_> = signatures
            .iter()
            .map(|(name, kind)| format!("{mutable}{name}: {kind}"))
            .collect();
        let body = if emitter.loops {
            format!("loop {{\nreturn {{\n{body}\n}};\n}}")
        } else {
            body
        };
        let result = rust_type(result);
        let source = format!(
            "pub(super) fn scalar_{unit}({}) -> {result} {{\n{body}\n}}\n",
            declarations.join(", "),
        );
        Some(Self { source, arity })
    }
}

impl Emitter<'_> {
    fn temporary(&mut self) -> String {
        let id = self.temporary;
        self.temporary += 1;
        format!("v{id}")
    }

    fn branches(
        &mut self,
        clauses: &[Clause],
        subject: &str,
        locals: &Locals,
        tail: bool,
        failure: Option<usize>,
    ) -> Option<String> {
        if let [clause] = clauses
            && matches!(clause.pattern.kind, PatternKind::Wildcard)
        {
            return self.expression(&clause.body, locals, tail);
        }
        if let Some(site) = failure
            && let Some(patterns) = dense_unsigned_patterns(clauses)
        {
            let mut source = format!("match {subject}.to_u32() {{\n");
            for (clause, pattern) in clauses.iter().zip(patterns) {
                let body = self.expression(&clause.body, locals, tail)?;
                writeln!(source, "Some({pattern}) => {{\n{body}\n}},").unwrap();
            }
            writeln!(source, "_ => fail_no_matching_clause({site}),\n}}").unwrap();
            return Some(source);
        }
        let mut source = format!("match {subject} {{\n");
        let mut truth_seen = [false; 2];
        for clause in clauses {
            let mut frame = locals.clone();
            let (pattern, exhaustive) = match &clause.pattern.kind {
                PatternKind::Wildcard => ("_".into(), true),
                PatternKind::Variable(name) => {
                    let local = self.temporary();
                    frame.insert(name.clone(), local.clone());
                    (local, true)
                }
                PatternKind::Literal(value @ Literal::Integer(_)) => {
                    let local = self.temporary();
                    (
                        format!("{local} if {local} == {}", super::literal(value)),
                        false,
                    )
                }
                PatternKind::Constructor(name, fields) if fields.is_empty() => {
                    let condition = certify::truth(name)?;
                    truth_seen[usize::from(condition)] = true;
                    (condition.to_string(), false)
                }
                _ => return None,
            };
            let body = self.expression(&clause.body, &frame, tail)?;
            writeln!(source, "{pattern} => {{\n{body}\n}},").unwrap();
            if exhaustive {
                source.push('}');
                return Some(source);
            }
        }
        if truth_seen != [true; 2] {
            let site = failure?;
            writeln!(source, "_ => fail_no_matching_clause({site}),").unwrap();
        }
        source.push('}');
        Some(source)
    }

    fn expression(
        &mut self,
        expression: &Expression,
        locals: &Locals,
        tail: bool,
    ) -> Option<String> {
        match &expression.kind {
            ExpressionKind::Literal(value @ Literal::Integer(_)) => Some(super::literal(value)),
            ExpressionKind::Reference { .. } => self.call(expression, &[], locals, tail),
            ExpressionKind::Apply {
                function,
                arguments,
            } => self.call(function, arguments, locals, tail),
            ExpressionKind::Ascribe(_, value) => self.expression(value, locals, tail),
            ExpressionKind::Match { scrutinee, clauses } => {
                let value = self.expression(scrutinee, locals, false)?;
                let local = self.temporary();
                let body = self.branches(
                    clauses,
                    &local,
                    locals,
                    tail,
                    Some(expression.annotation.span.start),
                )?;
                Some(format!("{{\nlet {local} = {value};\n{body}\n}}"))
            }
            ExpressionKind::Sequence(first, second) => {
                let (name, assigned) = match &first.kind {
                    ExpressionKind::Bind { name, value } => {
                        (Some(&name.identifier), value.as_ref())
                    }
                    _ => (None, first.as_ref()),
                };
                let value = self.expression(assigned, locals, false)?;
                let mut frame = locals.clone();
                let binding = if let Some(name) = name {
                    let local = self.temporary();
                    frame.insert(name.clone(), local.clone());
                    local
                } else {
                    "_".into()
                };
                let body = self.expression(second, &frame, tail)?;
                Some(format!("{{\nlet {binding} = {value};\n{body}\n}}"))
            }
            _ => None,
        }
    }

    fn call(
        &mut self,
        reference: &Expression,
        arguments: &[Expression],
        locals: &Locals,
        tail: bool,
    ) -> Option<String> {
        let call = *self.calls.get(&std::ptr::from_ref(reference).addr())?;
        let (unit, name, order) = match &call.target {
            CallTarget::Local(name) if arguments.is_empty() => {
                let local = locals.get(name)?;
                return Some(match call.result {
                    Term::Primitive(crate::ast::PrimitiveType::Integer) => {
                        format!("{local}.clone()")
                    }
                    _ => local.clone(),
                });
            }
            CallTarget::Definition {
                unit, name, order, ..
            } => (*unit, name, order),
            _ => return None,
        };
        let unit_kind = &self.units[unit].statement;
        // Assign temporaries in source order before using the certified case order.
        let mut source = String::from("{\n");
        let mut arguments_in_source_order = Vec::with_capacity(arguments.len());
        for argument in arguments {
            let value = self.expression(argument, locals, false)?;
            let local = self.temporary();
            writeln!(source, "let {local} = {value};").unwrap();
            arguments_in_source_order.push(local);
        }
        let arranged: Vec<_> = order
            .iter()
            .map(|slot| Some(arguments_in_source_order.get((*slot)?)?.as_str()))
            .collect::<Option<_>>()?;
        let value = match (unit_kind, arranged.as_slice()) {
            (Statement::Type { .. }, []) => certify::truth(name)?.to_string(),
            (Statement::PrimitiveFunction { .. }, [left, right]) => {
                match name.to_string().as_str() {
                    "toplam" => format!("&{left} + &{right}"),
                    "fark" => format!("&{left} - &{right}"),
                    "çarpım" => format!("&{left} * &{right}"),
                    "bölüm" => format!("primitive_support::integer_div(&{left}, &{right})"),
                    "kalan" => format!("primitive_support::integer_mod(&{left}, &{right})"),
                    "eşitlik" => format!("{left} == {right}"),
                    "küçüklük" => format!("{left} < {right}"),
                    "küçük-eşitlik" => format!("{left} <= {right}"),
                    "büyüklük" => format!("{left} > {right}"),
                    "büyük-eşitlik" => format!("{left} >= {right}"),
                    _ => return None,
                }
            }
            (Statement::Function { .. }, args)
                if unit == self.unit && tail && args.len() == self.arity =>
            {
                let parameters: Vec<_> = (0..self.arity).map(|id| format!("arg{id}")).collect();
                self.loops = true;
                format!(
                    "({},) = ({},);\ncontinue;",
                    parameters.join(", "),
                    args.join(", "),
                )
            }
            (Statement::Function { .. }, args) if unit != self.unit => {
                format!("scalar_{unit}({})", args.join(", "))
            }
            _ => return None,
        };
        if arguments.is_empty() {
            return Some(value);
        }
        writeln!(source, "{value}\n}}").unwrap();
        Some(source)
    }
}

// Avoid a sequence of arbitrary-precision equality checks when Rust can
// lower dense small literals to a switch. Other patterns keep their order.
fn dense_unsigned_patterns(clauses: &[Clause]) -> Option<Vec<u32>> {
    if clauses.len() < 4 {
        return None;
    }
    let patterns: Vec<_> = clauses
        .iter()
        .map(|clause| match &clause.pattern.kind {
            PatternKind::Literal(Literal::Integer(value)) => value.to_string().parse::<u32>().ok(),
            _ => None,
        })
        .collect::<Option<_>>()?;
    let unique: BTreeSet<_> = patterns.iter().copied().collect();
    let span = u64::from(unique.last()? - unique.first()?) + 1;
    (unique.len() == patterns.len() && span <= 2 * patterns.len() as u64).then_some(patterns)
}

fn rust_type(kind: ScalarResult) -> &'static str {
    match kind {
        ScalarResult::Integer => "Integer",
        ScalarResult::Boolean => "bool",
    }
}
