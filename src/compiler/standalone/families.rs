//! Collect callable families captured by strict top-level values.

use std::collections::BTreeMap;

use crate::ast::{Expression, ExpressionKind, PrimitiveType, Statement, TypeKind};
use crate::engine::SourceStatement;
use crate::runtime::ArgumentSyntax;

use super::dispatch::{Binding, Catalog, DefinitionId};
use super::invocation::{Leaf, plan};

#[derive(Clone)]
pub(super) struct CapturedFamily<'a> {
    pub(super) candidates: Vec<DefinitionId>,
    pub(super) expressions: &'a [Expression],
    pub(super) syntax: Vec<ArgumentSyntax>,
    pub(super) shapes: Vec<PrimitiveType>,
}

pub(super) fn analyze<'a>(
    units: &[&'a SourceStatement],
    catalog: &Catalog<'_>,
) -> BTreeMap<usize, CapturedFamily<'a>> {
    units
        .iter()
        .enumerate()
        .filter_map(|(id, unit)| {
            let Statement::Value { value, .. } = &unit.statement else {
                return None;
            };
            let (function, expressions) = super::scalar_joins::forwarding_call(value)?;
            let Binding::Functions(options) = catalog.resolve(function, id, None) else {
                return None;
            };
            let shapes: Vec<_> = expressions
                .iter()
                .map(literal_shape)
                .collect::<Option<_>>()?;
            let syntax: Vec<_> = expressions
                .iter()
                .map(|expression| ArgumentSyntax::from_expression(expression, |_| false))
                .collect();
            let Leaf::Partial { candidates } = scalar_plan(catalog, &options, &syntax, &shapes)
            else {
                return None;
            };
            (candidates.len() > 1).then_some((
                id,
                CapturedFamily {
                    candidates,
                    expressions,
                    syntax,
                    shapes,
                },
            ))
        })
        .collect()
}

fn literal_shape(expression: &Expression) -> Option<PrimitiveType> {
    match &expression.kind {
        ExpressionKind::Literal(value) => Some(value.primitive_type()),
        ExpressionKind::Ascribe(_, value) => literal_shape(value),
        _ => None,
    }
}

pub(super) fn scalar_plan(
    catalog: &Catalog<'_>,
    candidates: &[DefinitionId],
    syntax: &[ArgumentSyntax],
    shapes: &[PrimitiveType],
) -> Leaf {
    plan(
        catalog,
        candidates,
        syntax,
        |id, domain, argument| match catalog.definition(id).domains[domain].kind {
            TypeKind::Primitive(kind) => kind == shapes[argument],
            TypeKind::Rigid(_) | TypeKind::Variable(_) => true,
            _ => false,
        },
    )
}
