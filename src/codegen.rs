//! Emit standalone JavaScript programs and ES modules from the Kip syntax tree.
use std::fmt::Write as _;
use std::fs;
use std::io;
use std::path::Path;

use serde_json::{Value, json};

use crate::ast::{
    Case, Clause, Expression, ExpressionKind, Literal, Parameter, Pattern, PatternKind,
    PrimitiveType, Statement, Type, TypeKind,
};
use crate::engine::{BUILTIN_ROOT, SourceStatement};
use crate::names::{infinitive_stem, reference_names};

const RUNTIME: &str = include_str!("codegen/runtime.mjs");

pub fn javascript(statements: &[SourceStatement], entry: &str) -> String {
    let mut output = RUNTIME.to_owned();
    writeln!(output, "\nconst k = await createRuntime({});", json!(entry)).unwrap();
    emit_statements(&mut output, statements);
    output.push_str("await k.close();\n");
    output
}

pub fn javascript_modules(
    destination: &Path,
    statements: &[SourceStatement],
    entry: &str,
) -> io::Result<()> {
    fs::create_dir_all(destination)?;
    fs::write(destination.join("runtime.mjs"), RUNTIME)?;
    let mut main = String::from("import { createRuntime } from './runtime.mjs';\n");
    let mut initialize = format!("const k = await createRuntime({});\n", json!(entry));
    for (index, statements) in statements.chunk_by(|a, b| a.path == b.path).enumerate() {
        let mut module = String::from("export default async function initialize(k) {\n");
        emit_statements(&mut module, statements);
        module.push_str("}\n");
        fs::write(destination.join(format!("module-{index}.mjs")), module)?;
        writeln!(main, "import module{index} from './module-{index}.mjs';").unwrap();
        writeln!(initialize, "await module{index}(k);").unwrap();
    }
    main.push_str(&initialize);
    main.push_str("await k.close();\n");
    fs::write(destination.join("entry.mjs"), main)
}

fn emit_statements(output: &mut String, statements: &[SourceStatement]) {
    let definitions_start = output.len();
    let mut match_tables = 0;
    let mut previous = None;
    for unit in statements {
        if previous != Some(unit.path.as_path()) {
            previous = Some(unit.path.as_path());
            let path = (!unit.path.starts_with(BUILTIN_ROOT)).then(|| unit.path.to_string_lossy());
            writeln!(output, "k.file = {};", json!(path)).unwrap();
        }
        match &unit.statement {
            Statement::PrimitiveFunction {
                name, parameters, ..
            } => {
                writeln!(
                    output,
                    "k.primitive({}, {});",
                    json!(name.identifier.to_string()),
                    parameters_js(parameters)
                )
                .unwrap();
            }
            Statement::Function {
                name,
                parameters,
                clauses,
                ..
            } => {
                let body = match clauses.as_slice() {
                    [
                        Clause {
                            pattern:
                                Pattern {
                                    kind: PatternKind::Wildcard,
                                    ..
                                },
                            body,
                        },
                    ] => expression(body, true, &mut match_tables),
                    _ => {
                        let subject = parameters.first().map_or("null".into(), |parameter| {
                            format!("e.get({})", json!(parameter.name.identifier.to_string()))
                        });
                        format!(
                            "k.choose(e, {subject}, {})",
                            clauses_js(clauses, &mut match_tables)
                        )
                    }
                };
                writeln!(
                    output,
                    "k.define({}, {}, async e => {body});",
                    json!(name.identifier.to_string()),
                    parameters_js(parameters)
                )
                .unwrap();
            }
            Statement::Type {
                name, constructors, ..
            } => {
                for constructor in constructors {
                    let args = constructor
                        .fields
                        .iter()
                        .map(|field| json!([null, field.annotation.case as u8, ty(field)]))
                        .collect::<Vec<_>>();
                    writeln!(
                        output,
                        "k.constructor({}, {}, {});",
                        json!(constructor.name.identifier.to_string()),
                        json!(name.identifier.to_string()),
                        json!(args),
                    )
                    .unwrap();
                }
            }
            Statement::Value { name, value, .. } => {
                writeln!(
                    output,
                    "{{ const e = k.globals; k.globals.set({}, {}); }}",
                    json!(name.identifier.to_string()),
                    expression(value, false, &mut match_tables),
                )
                .unwrap();
            }
            Statement::Expression(value) => {
                writeln!(
                    output,
                    "{{ const e = k.globals; {}; }}",
                    expression(value, false, &mut match_tables)
                )
                .unwrap();
            }
            Statement::Import { .. } | Statement::PrimitiveType { .. } => (),
        }
    }
    if match_tables != 0 {
        let mut declarations = String::new();
        for index in 0..match_tables {
            writeln!(declarations, "let match_{index};").unwrap();
        }
        output.insert_str(definitions_start, &declarations);
    }
}

fn parameters_js(parameters: &[Parameter]) -> Value {
    parameters
        .iter()
        .map(|parameter| {
            json!([
                parameter.name.identifier.to_string(),
                parameter.ty.annotation.case as u8,
                ty(&parameter.ty)
            ])
        })
        .collect()
}

fn ty(value: &Type) -> Value {
    match &value.kind {
        TypeKind::Primitive(primitive) => json!(match primitive {
            PrimitiveType::Integer => "bigint",
            PrimitiveType::Float => "number",
            PrimitiveType::String => "string",
            PrimitiveType::Character => "char",
        }),
        TypeKind::Named(name) => json!([name.to_string()]),
        TypeKind::Application(head, arguments) => {
            let name = match &head.kind {
                TypeKind::Named(name) | TypeKind::Variable(name) => name.to_string(),
                _ => return ty(head),
            };
            json!([name, arguments.iter().map(ty).collect::<Vec<_>>()])
        }
        TypeKind::Function(..) => json!("function"),
        TypeKind::Variable(_) | TypeKind::Rigid(_) => Value::Null,
    }
}

fn expression(value: &Expression, tail: bool, match_tables: &mut usize) -> String {
    let code = match &value.kind {
        ExpressionKind::Literal(value) => return literal(value),
        ExpressionKind::List(items) => {
            return format!(
                "k.list([{}])",
                items
                    .iter()
                    .map(|item| expression(item, false, match_tables))
                    .collect::<Vec<_>>()
                    .join(", ")
            );
        }
        ExpressionKind::Reference { identifier, .. } => {
            let names = reference_names_js(value);
            let defer = infinitive_stem(&identifier.name).is_some()
                || value.annotation.case == Case::Instrumental;
            format!("k.reference(e, {names}, {defer})")
        }
        ExpressionKind::Apply {
            function,
            arguments,
        } => {
            let callee = if function.reference_name().is_some() {
                format!("k.resolve(e, {})", reference_names_js(function))
            } else {
                expression(function, false, match_tables)
            };
            let args = arguments
                .iter()
                .map(|arg| {
                    let cases = arg
                        .grammatical_cases()
                        .into_iter()
                        .map(|case| case as u8)
                        .collect::<Vec<_>>();
                    let flexible = match &arg.kind {
                        ExpressionKind::Apply { .. } => "true".into(),
                        ExpressionKind::Reference { .. } => {
                            format!("k.isBound(e, {})", reference_names_js(arg))
                        }
                        _ => "false".into(),
                    };
                    format!(
                        "[{}, {}, {flexible}]",
                        expression(arg, false, match_tables),
                        json!(cases)
                    )
                })
                .collect::<Vec<_>>()
                .join(", ");
            format!("k.call({callee}, [{args}])")
        }
        ExpressionKind::Ascribe(_, inner) => return expression(inner, tail, match_tables),
        ExpressionKind::Bind { .. } => "k.bindingError()".into(),
        ExpressionKind::Sequence(left, right) => {
            let (name, value) = match &left.kind {
                ExpressionKind::Bind { name, value } => {
                    (Some(name.identifier.to_string()), value.as_ref())
                }
                _ => (None, left.as_ref()),
            };
            format!(
                "k.sequence(e, {}, {}, async e => {})",
                json!(name),
                expression(value, false, match_tables),
                expression(right, true, match_tables)
            )
        }
        ExpressionKind::Match { scrutinee, clauses } => {
            format!(
                "k.choose(e, {}, {})",
                expression(scrutinee, false, match_tables),
                clauses_js(clauses, match_tables)
            )
        }
    };
    if tail {
        code
    } else {
        format!("(await k.force({code}))")
    }
}

fn reference_names_js(expression: &Expression) -> Value {
    reference_names(expression)
        .iter()
        .map(|name| Value::String(name.to_string()))
        .collect()
}

fn clauses_js(clauses: &[Clause], match_tables: &mut usize) -> String {
    let index = *match_tables;
    *match_tables += 1;
    let clauses = clauses
        .iter()
        .map(|clause| {
            format!(
                "[{}, async e => {}]",
                pattern(&clause.pattern),
                expression(&clause.body, true, match_tables)
            )
        })
        .collect::<Vec<_>>();
    // Pattern descriptors and branch functions only capture this module's
    // runtime. The current lexical scope is still supplied to each branch.
    format!("(match_{index} ??= [{}])", clauses.join(", "))
}

fn pattern(value: &Pattern) -> String {
    match &value.kind {
        PatternKind::Wildcard => "[0]".into(),
        PatternKind::Variable(name) => format!("[1, {}]", json!(name.to_string())),
        PatternKind::Literal(value) => format!("[2, {}]", literal(value)),
        PatternKind::Constructor(name, args) => {
            let fields = args
                .iter()
                .map(|field| format!("[{}, {}]", pattern(field), field.annotation.case as u8))
                .collect::<Vec<_>>()
                .join(", ");
            format!("[3, {}, [{fields}]]", json!(name.to_string()))
        }
        PatternKind::List(items) => {
            format!(
                "[4, [{}]]",
                items.iter().map(pattern).collect::<Vec<_>>().join(", ")
            )
        }
    }
}

fn literal(value: &Literal) -> String {
    match value {
        Literal::String(value) => json!(value.as_ref()).to_string(),
        Literal::Integer(value) => format!("{}n", value),
        Literal::Float(value) if value.is_nan() => "NaN".into(),
        Literal::Float(value) if value.is_infinite() => if value.is_sign_positive() {
            "Infinity"
        } else {
            "-Infinity"
        }
        .into(),
        Literal::Float(value) => format!("{value:?}"),
        Literal::Character(value) => format!("k.char({})", json!(value)),
    }
}
