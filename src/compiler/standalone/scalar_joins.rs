//! Determine actual scalar return layouts across declaration epochs.

use std::collections::{BTreeMap, BTreeSet};
use std::ops::Range;

use crate::ast::{
    Expression, ExpressionKind, Identifier, PatternKind, PrimitiveType, Statement, TypeKind,
};
use crate::engine::SourceStatement;
use crate::names::reference_names;
use crate::runtime::ArgumentSyntax;

use super::dispatch::{Binding, Catalog, DefinitionId};
use super::emit::literal_branch_result;
use super::invocation::{Leaf, plan};

#[derive(Clone)]
pub(super) struct ScalarJoin {
    pub(super) alternatives: Vec<ScalarAlternative>,
    pub(super) kinds: BTreeSet<PrimitiveType>,
}

#[derive(Clone)]
pub(super) struct ScalarAlternative {
    pub(super) epochs: Range<usize>,
    pub(super) target: DefinitionId,
    pub(super) order: Vec<usize>,
    pub(super) kind: PrimitiveType,
}

pub(super) fn analyze(
    units: &[&SourceStatement],
    catalog: &Catalog<'_>,
) -> BTreeMap<usize, ScalarJoin> {
    units
        .iter()
        .enumerate()
        .filter_map(|(id, unit)| {
            find_join(id, &unit.statement, units, catalog).map(|join| (id, join))
        })
        .collect()
}

fn find_join(
    unit: usize,
    statement: &Statement,
    units: &[&SourceStatement],
    catalog: &Catalog<'_>,
) -> Option<ScalarJoin> {
    let Statement::Function {
        parameters,
        clauses,
        ..
    } = statement
    else {
        return None;
    };
    let [clause] = clauses.as_slice() else {
        return None;
    };
    if !matches!(clause.pattern.kind, PatternKind::Wildcard) {
        return None;
    }
    let (callee, arguments) = forwarding_call(&clause.body)?;
    let locals: BTreeMap<_, _> = parameters
        .iter()
        .map(|parameter| (&parameter.name.identifier, &parameter.ty))
        .collect();
    let local = |name: &Identifier| locals.contains_key(name);
    if reference_names(callee).iter().any(local) {
        return None;
    }
    let shapes: Vec<_> = arguments
        .iter()
        .map(|argument| {
            argument_shape(argument, |name| match locals.get(name)?.kind {
                TypeKind::Primitive(primitive) => Some(primitive),
                _ => None,
            })
        })
        .collect::<Option<_>>()?;
    let supplied: Vec<_> = arguments
        .iter()
        .map(|argument| ArgumentSyntax::from_expression(argument, local))
        .collect();
    let active = DefinitionId {
        unit,
        constructor: None,
    };
    let mut alternatives = Vec::new();
    let mut kinds = BTreeSet::new();
    for entry in catalog.epoch_ranges(callee, Some(active)) {
        let epochs = entry.epochs.start.max(unit + 1)..entry.epochs.end.min(units.len());
        if units.get(epochs.clone()).is_none_or(|units| {
            !units.iter().any(|unit| {
                matches!(
                    unit.statement,
                    Statement::Expression(_) | Statement::Value { .. }
                )
            })
        }) {
            continue;
        }
        let Binding::Functions(options) = entry.binding else {
            return None;
        };
        let Leaf::Direct { id, order } = plan(
            catalog,
            &options,
            &supplied,
            |id, domain, argument| match catalog.definition(id).domains[domain].kind {
                TypeKind::Primitive(kind) => kind == shapes[argument],
                TypeKind::Rigid(_) | TypeKind::Variable(_) => true,
                _ => false,
            },
        ) else {
            return None;
        };
        let Statement::Function { clauses, .. } = &units[id.unit].statement else {
            return None;
        };
        let kind = literal_branch_result(clauses)?;
        alternatives.push(ScalarAlternative {
            epochs,
            target: id,
            order,
            kind,
        });
        kinds.insert(kind);
    }
    (kinds.len() > 1).then_some(ScalarJoin {
        alternatives,
        kinds,
    })
}

pub(super) fn forwarding_call(expression: &Expression) -> Option<(&Expression, &[Expression])> {
    match &expression.kind {
        ExpressionKind::Ascribe(_, value) => forwarding_call(value),
        ExpressionKind::Apply {
            function,
            arguments,
        } => {
            function.reference_name()?;
            Some((function, arguments))
        }
        _ => None,
    }
}

fn argument_shape(
    expression: &Expression,
    local: impl Fn(&Identifier) -> Option<PrimitiveType>,
) -> Option<PrimitiveType> {
    match &expression.kind {
        ExpressionKind::Literal(value) => Some(value.primitive_type()),
        ExpressionKind::Ascribe(_, value) => argument_shape(value, local),
        ExpressionKind::Reference { .. } => reference_names(expression).iter().find_map(local),
        _ => None,
    }
}
