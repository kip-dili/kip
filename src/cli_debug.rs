use std::fmt::Write;

use crate::ast::{
    Clause, Expression, ExpressionKind, Identifier, Literal, Pattern, PatternKind, Statement, Type,
    TypeKind,
};
use crate::runtime::show_float;

pub fn expression(value: &Expression) -> String {
    let mut tree = String::new();
    expr(&mut tree, value, 0);
    tree
}

pub fn statement(value: &Statement) -> String {
    let mut tree = String::new();
    match value {
        Statement::Expression(value) => {
            tree.push_str("ExpStmt\n");
            expr(&mut tree, value, 2);
        }
        Statement::Value { name, ty, value } => {
            let ty = ty.as_ref().map_or_else(|| "dizge".into(), type_text);
            writeln!(&mut tree, "Defn {} : {ty}", identifier(&name.identifier)).unwrap();
            expr(&mut tree, value, 2);
        }
        Statement::Function {
            name,
            parameters,
            result,
            clauses,
            infinitive,
        } => {
            let params = parameters
                .iter()
                .map(|param| {
                    format!(
                        "{} : {}",
                        identifier(&param.name.identifier),
                        type_text(&param.ty)
                    )
                })
                .collect::<Vec<_>>()
                .join(", ");
            let result = result.as_ref().map_or_else(|| "dizge".into(), type_text);
            let suffix = if *infinitive { " [infix]" } else { "" };
            write!(
                &mut tree,
                "Function {} ({params}) : {result}{suffix}",
                identifier(&name.identifier)
            )
            .unwrap();
            for clause in clauses {
                tree.push('\n');
                debug_clause(&mut tree, clause, 2);
            }
        }
        Statement::PrimitiveFunction {
            name,
            parameters,
            result,
            infinitive,
        } => {
            let params = parameters
                .iter()
                .map(|param| {
                    format!(
                        "{} : {}",
                        identifier(&param.name.identifier),
                        type_text(&param.ty)
                    )
                })
                .collect::<Vec<_>>()
                .join(", ");
            let suffix = if *infinitive { " [infix]" } else { "" };
            write!(
                &mut tree,
                "PrimFunc {} ({params}) : {}{suffix}",
                identifier(&name.identifier),
                type_text(result)
            )
            .unwrap();
        }
        Statement::Type {
            name,
            parameters,
            constructors,
        } => {
            let params = parameters
                .iter()
                .map(type_text)
                .collect::<Vec<_>>()
                .join(", ");
            write!(
                &mut tree,
                "NewType {} [{params}]",
                identifier(&name.identifier)
            )
            .unwrap();
            for constructor in constructors {
                let fields = constructor
                    .fields
                    .iter()
                    .map(type_text)
                    .collect::<Vec<_>>()
                    .join(", ");
                write!(
                    &mut tree,
                    "\n  {}({fields})",
                    identifier(&constructor.name.identifier)
                )
                .unwrap();
            }
        }
        Statement::PrimitiveType { name, parameters } => {
            let params = parameters
                .iter()
                .map(type_text)
                .collect::<Vec<_>>()
                .join(", ");
            write!(
                &mut tree,
                "PrimType {} [{params}]",
                identifier(&name.identifier)
            )
            .unwrap();
        }
        Statement::Import { directory, module } => {
            let dirs = directory.iter().map(|dir| dir.as_ref()).collect::<Vec<_>>();
            let module = identifier(&module.identifier);
            tree.push_str("Load ");
            tree.push_str(&dirs.join("/"));
            if !dirs.is_empty() {
                tree.push('/');
            }
            tree.push_str(&module);
        }
    }
    tree
}

fn expr(out: &mut String, value: &Expression, indent: usize) {
    write!(out, "{:indent$}", "").unwrap();
    match &value.kind {
        ExpressionKind::Reference {
            identifier: name, ..
        } => write!(out, "Var {}", identifier(name)).unwrap(),
        ExpressionKind::Literal(value) => {
            let kind = match value {
                Literal::String(_) => "Str",
                Literal::Integer(_) => "Int",
                Literal::Float(_) => "Float",
                Literal::Character(_) => "Char",
            };
            write!(out, "{kind}Lit {}", literal(value)).unwrap();
        }
        ExpressionKind::Apply {
            function,
            arguments,
        } => {
            let child = indent + 2;
            out.push_str("App\n");
            expr(out, function, child);
            write!(out, "\n{:child$}args:", "").unwrap();
            for argument in arguments {
                out.push('\n');
                expr(out, argument, indent + 4);
            }
        }
        ExpressionKind::Bind { name, value } => {
            writeln!(out, "Bind {}", identifier(&name.identifier)).unwrap();
            expr(out, value, indent + 2);
        }
        ExpressionKind::Sequence(left, right) => {
            out.push_str("Seq\n");
            expr(out, left, indent + 2);
            out.push('\n');
            expr(out, right, indent + 2);
        }
        ExpressionKind::Ascribe(ty, value) => {
            writeln!(out, "Ascribe {}", type_text(ty)).unwrap();
            expr(out, value, indent + 2);
        }
        ExpressionKind::Match { scrutinee, clauses } => {
            let child = indent + 2;
            out.push_str("Match\n");
            expr(out, scrutinee, child);
            write!(out, "\n{:child$}clauses:", "").unwrap();
            for clause in clauses {
                out.push('\n');
                debug_clause(out, clause, indent + 4);
            }
        }
        ExpressionKind::List(items) => {
            fn render_list(out: &mut String, items: &[Expression], indent: usize) {
                if let Some((head, tail)) = items.split_first() {
                    let child = indent + 2;
                    let arg = indent + 4;
                    writeln!(out, "App\n{:child$}Var eki\n{:child$}args:", "", "").unwrap();
                    expr(out, head, arg);
                    write!(out, "\n{:arg$}", "").unwrap();
                    render_list(out, tail, arg);
                } else {
                    out.push_str("Var boş");
                }
            }
            render_list(out, items, indent);
        }
    }
}

fn debug_clause(out: &mut String, clause: &Clause, indent: usize) {
    writeln!(out, "{:indent$}{} =>", "", pattern(&clause.pattern)).unwrap();
    expr(out, &clause.body, indent + 2);
}

fn pattern(value: &Pattern) -> String {
    match &value.kind {
        PatternKind::Wildcard => "_".into(),
        PatternKind::Variable(name) => identifier(name),
        PatternKind::Literal(value) => literal(value),
        PatternKind::Constructor(name, children) => {
            format!(
                "{}({})",
                identifier(name),
                children.iter().map(pattern).collect::<Vec<_>>().join(", ")
            )
        }
        PatternKind::List(items) => format!(
            "[{}]",
            items.iter().map(pattern).collect::<Vec<_>>().join(", ")
        ),
    }
}

fn literal(value: &Literal) -> String {
    match value {
        Literal::String(value) => format!("{value:?}"),
        Literal::Integer(value) => value.to_string(),
        Literal::Float(value) => show_float(*value),
        Literal::Character(value) => format!("{value:?}"),
    }
}

fn type_text(ty: &Type) -> String {
    match &ty.kind {
        TypeKind::Primitive(primitive) => primitive.spelling().into(),
        TypeKind::Named(name) | TypeKind::Variable(name) => identifier(name),
        TypeKind::Rigid(name) => format!("'{}", identifier(name)),
        TypeKind::Function(left, right) => format!("({} -> {})", type_text(left), type_text(right)),
        TypeKind::Application(head, parameters) => {
            format!(
                "{}({})",
                type_text(head),
                parameters
                    .iter()
                    .map(type_text)
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        }
    }
}

fn identifier(name: &Identifier) -> String {
    name.qualifiers
        .iter()
        .chain(std::iter::once(&name.name))
        .map(|part| part.as_ref())
        .collect::<Vec<_>>()
        .join(".")
}
