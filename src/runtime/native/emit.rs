//! Turn Kip's resolved executable tree into Rust functions for native compilation.
use std::ffi::OsStr;
use std::fmt::Write as _;
use std::path::Path;

use crate::ast::{
    Annotation, Identifier, Literal, Pattern, PatternKind, Statement, Type, TypeKind,
};
use crate::engine::{BUILTIN_ROOT, Language, SourceStatement};
use crate::names::infinitive_stem;
use crate::source::Span;

use super::super::lowered::{self, Binding, Executable, ExecutableClause, Kind, Reference};

pub(crate) fn rust(units: &[SourceStatement], entry: &Path, language: Language) -> String {
    linked_rust(units, entry, language, None)
}

pub(crate) fn prelude_rust(units: &[SourceStatement]) -> (String, usize) {
    let mut next_global = 0;
    (module(units, &mut next_global, false), next_global)
}

pub(crate) fn linked_rust(
    units: &[SourceStatement],
    entry: &Path,
    language: Language,
    prelude_slots: Option<usize>,
) -> String {
    let mut next_global = prelude_slots.unwrap_or_default();
    let mut output = module(units, &mut next_global, prelude_slots.is_some());
    let entry = path_bytes(entry.as_os_str());
    writeln!(
        output,
        "fn main() -> std::process::ExitCode {{ Program::run(&{entry:?}, Language::{language:?}, initialize) }}"
    )
    .unwrap();
    output
}

fn module(units: &[SourceStatement], next_global: &mut usize, linked_prelude: bool) -> String {
    let mut functions = String::from(
        "#![allow(unused_imports)]\n\
         use kip::ast::{Annotation, Case, Identifier, Literal, Pattern, PatternKind, PrimitiveType, Type, TypeKind};\n\
         use kip::engine::{Error, Language};\n\
         use kip::runtime::native::*;\n\
         use kip::source::Span;\n\
         use std::{rc::Rc, sync::OnceLock};\n",
    );
    let mut initialize = String::from(
        "#[allow(unused_variables)]\npub fn initialize(p: &mut Program) -> Result<(), Error> {\n",
    );
    if linked_prelude {
        initialize.push_str("kip_prelude::initialize(p)?;\n");
    }
    let mut previous: Option<&Path> = None;
    for (index, unit) in units.iter().enumerate() {
        if previous != Some(unit.path.as_path()) {
            previous = Some(unit.path.as_path());
            let path = path_bytes(unit.path.as_os_str());
            let bundled = unit.path.starts_with(BUILTIN_ROOT);
            writeln!(
                initialize,
                "p.source(&{path:?}, {:?}, {bundled});",
                unit.source
            )
            .unwrap();
        }
        let body = format!("body_{index}");
        match &unit.statement {
            Statement::Function {
                name,
                parameters,
                clauses,
                ..
            } => {
                let (clauses, slots) = lowered::clauses(clauses, parameters, next_global);
                let block = branches(&clauses, "a.first()", "site");
                function(&mut functions, &body, slots, &block);
                let name = ident(&name.identifier);
                let arguments = vector(parameters.iter().map(|parameter| ty(&parameter.ty)));
                writeln!(initialize, "p.function({name}, {arguments}, {body});").unwrap();
            }
            Statement::PrimitiveFunction {
                name, parameters, ..
            } => {
                let name = ident(&name.identifier);
                let arguments = vector(parameters.iter().map(|parameter| ty(&parameter.ty)));
                writeln!(initialize, "p.primitive({name}, {arguments});").unwrap();
            }
            Statement::Type {
                name, constructors, ..
            } => {
                let owner = ident(&name.identifier);
                for entry in constructors {
                    let name = ident(&entry.name.identifier);
                    let fields = vector(entry.fields.iter().map(ty));
                    writeln!(initialize, "p.constructor({name}, {owner}, {fields});").unwrap();
                }
            }
            Statement::Value { name, value, .. } => {
                let (value, slots) = lowered::expression(value);
                function(&mut functions, &body, slots, &expression(&value));
                let name = ident(&name.identifier);
                writeln!(initialize, "p.value({name}, {body})?;").unwrap();
            }
            Statement::Expression(value) => {
                let (value, slots) = lowered::expression(value);
                function(&mut functions, &body, slots, &expression(&value));
                writeln!(initialize, "p.evaluate({body})?;").unwrap();
            }
            Statement::Import { .. } | Statement::PrimitiveType { .. } => (),
        }
    }
    initialize.push_str("Ok(())\n}\n");
    functions.push_str(&initialize);
    functions
}

fn function(output: &mut String, name: &str, slots: usize, body: &str) {
    let frame = if slots <= 32 {
        format!(
            "let mut frame: [Option<ValueRef>; {slots}] = std::array::from_fn(|i| a.get(i).cloned());"
        )
    } else {
        format!(
            "let mut frame: Vec<Option<ValueRef>> = (0..{slots}).map(|i| a.get(i).cloned()).collect();"
        )
    };
    writeln!(
        output,
        "#[allow(unused_variables, unused_mut)]\n\
         fn {name}(m: &mut dyn Machine, a: &[ValueRef], site: Span) -> NativeResult<Next> {{\n\
         {frame}\n\
         {body}\n\
         }}"
    )
    .unwrap();
}

fn expression(value: &Executable) -> String {
    let site = span(value.annotation.span);
    match &value.kind {
        Kind::Literal(_) | Kind::List(_) => {
            format!("NativeResult::Ok(Next::value({}))", evaluated(value))
        }
        Kind::Ascribe(expression_value) => expression(expression_value),
        Kind::Reference(reference) => bare_reference(value.annotation, reference, false),
        Kind::Apply(callee, arguments) => {
            let callee = match &callee.kind {
                Kind::Reference(item) => reference(item, &span(callee.annotation.span)),
                _ => evaluated(callee),
            };
            let arguments = arguments
                .iter()
                .map(|item| {
                    let cases = item.grammatical_cases();
                    let primary = cases.primary;
                    let available = cases.available;
                    let flexible = matches!(&item.kind, Kind::Apply(..))
                        || matches!(
                            &item.kind,
                            Kind::Reference(Reference {
                                binding: Binding::Local(_),
                                ..
                            })
                        );
                    format!(
                        "argument({}, Case::{primary:?}, {available}, {flexible})",
                        evaluated(item)
                    )
                })
                .collect::<Vec<_>>()
                .join(", ");
            format!(
                "{{ let callee = {callee}; let f = callable(&callee, {site})?; \
                 let supplied = arguments([{arguments}]); m.call(f, supplied, {site}) }}"
            )
        }
        Kind::Bind => format!("binding_error({site})"),
        Kind::Sequence {
            first,
            slot,
            second,
        } => {
            let first = evaluated(first);
            let second = expression(second);
            match slot {
                Some(slot) => {
                    format!("{{ let bound = {first}; frame[{slot}] = Some(bound); {second} }}")
                }
                None => format!("{{ let _ = {first}; {second} }}"),
            }
        }
        Kind::Match(subject, clauses) => {
            let subject = evaluated(subject);
            let block = branches(clauses, "Some(&subject)", &site);
            format!("{{ let subject = {subject}; {block} }}")
        }
    }
}

fn evaluated(value: &Executable) -> String {
    match &value.kind {
        Kind::Literal(value) => {
            let value = literal_data(value);
            format!(
                "{{ std::thread_local! {{ static CONSTANT: ValueRef = literal({value}); }}                  CONSTANT.with(Rc::clone) }}"
            )
        }
        Kind::List(items) => format!("make_list({})", vector(items.iter().map(evaluated))),
        Kind::Ascribe(inner) => evaluated(inner),
        Kind::Reference(reference) => {
            format!("{}?", bare_reference(value.annotation, reference, true))
        }
        _ => format!("{{ let next = {}?; m.force(next)? }}", expression(value)),
    }
}

fn bare_reference(annotation: Annotation, value_reference: &Reference, evaluated: bool) -> String {
    let identifier = ident(&value_reference.identifier);
    let site = span(annotation.span);
    let resolved = reference(value_reference, &site);
    let case = annotation.case;
    let infinitive = infinitive_stem(&value_reference.identifier.name).is_some();
    let call = if evaluated { "bare_value(m, " } else { "bare(" };
    format!(
        "{{ static NAME: OnceLock<Identifier> = OnceLock::new();          let resolved = {resolved};          {call}resolved, Case::{case:?}, {infinitive}, || NAME.get_or_init(|| {identifier}), {site}) }}"
    )
}

fn reference(reference: &Reference, site: &str) -> String {
    match &reference.binding {
        Binding::Local(slot) => format!("Rc::clone(frame[{slot}].as_ref().unwrap())"),
        Binding::Global { names, slot } => {
            let names = vector(names.iter().map(ident));
            format!(
                "{{ static NAMES: OnceLock<Vec<Identifier>> = OnceLock::new(); \
                 m.global(|| NAMES.get_or_init(|| {names}), {slot:?}, {site})? }}"
            )
        }
    }
}

fn branches(clauses: &[ExecutableClause], subject: &str, site: &str) -> String {
    let mut out = String::new();
    for clause in clauses {
        let body = expression(&clause.body);
        if matches!(clause.pattern.kind, PatternKind::Wildcard) {
            if out.is_empty() {
                return body;
            }
            write!(out, "{{ {body} }}").unwrap();
            return out;
        }
        let pattern = pattern_data(&clause.pattern);
        let bindings = vector(
            clause
                .bindings
                .iter()
                .map(|(name, slot)| format!("({}, {slot})", ident(name))),
        );
        writeln!(
            out,
            "if {{ #[allow(clippy::type_complexity)]\n\
             static SPEC: OnceLock<(Pattern, Vec<(Identifier, usize)>)> = OnceLock::new(); \
             let (pat, binds) = SPEC.get_or_init(|| ({pattern}, {bindings})); \
             captures(pat, binds, {subject}, &mut frame) }} {{ {body} }} else"
        )
        .unwrap();
    }
    if out.is_empty() {
        write!(out, "no_clause({site})").unwrap();
    } else {
        write!(out, "{{ no_clause({site}) }}").unwrap();
    }
    out
}

fn ident(ident: &Identifier) -> String {
    format!("identifier(&{:?}, {:?})", ident.qualifiers, ident.name)
}

fn span(span: Span) -> String {
    format!("Span {{ start: {}, end: {} }}", span.start, span.end)
}

fn annotation(annotation: Annotation) -> String {
    format!(
        "Annotation {{ case: Case::{:?}, span: {} }}",
        annotation.case,
        span(annotation.span)
    )
}

fn vector(items: impl Iterator<Item = String>) -> String {
    format!("vec![{}]", items.collect::<Vec<_>>().join(", "))
}

fn ty(value: &Type) -> String {
    let kind = match &value.kind {
        TypeKind::Primitive(item) => format!("TypeKind::Primitive(PrimitiveType::{item:?})"),
        TypeKind::Named(name) => format!("TypeKind::Named({})", ident(name)),
        TypeKind::Variable(name) => format!("TypeKind::Variable({})", ident(name)),
        TypeKind::Rigid(name) => format!("TypeKind::Rigid({})", ident(name)),
        TypeKind::Application(head, items) => {
            format!(
                "TypeKind::Application(Box::new({}), {})",
                ty(head),
                vector(items.iter().map(ty))
            )
        }
        TypeKind::Function(input, output) => {
            format!(
                "TypeKind::Function(Box::new({}), Box::new({}))",
                ty(input),
                ty(output)
            )
        }
    };
    format!(
        "Type {{ annotation: {}, kind: {kind} }}",
        annotation(value.annotation)
    )
}

fn literal_data(value: &Literal) -> String {
    match value {
        Literal::String(text) => format!("Literal::String({text:?}.into())"),
        Literal::Integer(number) => format!("integer(\"{number}\")"),
        Literal::Float(number) => format!("Literal::Float(f64::from_bits({}))", number.to_bits()),
        Literal::Character(ch) => format!("Literal::Character({ch:?})"),
    }
}

fn pattern_data(value: &Pattern) -> String {
    let kind = match &value.kind {
        PatternKind::Wildcard => "PatternKind::Wildcard".into(),
        PatternKind::Variable(name) => format!("PatternKind::Variable({})", ident(name)),
        PatternKind::Literal(value) => format!("PatternKind::Literal({})", literal_data(value)),
        PatternKind::Constructor(name, items) => format!(
            "PatternKind::Constructor({}, {})",
            ident(name),
            vector(items.iter().map(pattern_data))
        ),
        PatternKind::List(items) => format!(
            "PatternKind::List({})",
            vector(items.iter().map(pattern_data))
        ),
    };
    format!(
        "Pattern {{ annotation: {}, kind: {kind} }}",
        annotation(value.annotation)
    )
}

fn path_bytes(path: &OsStr) -> &[u8] {
    path.as_encoded_bytes()
}
