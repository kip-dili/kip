//! Find groups of ordinary functions that can share a tail-call loop.

use std::collections::HashMap;

use crate::ast::{Case, Expression, ExpressionKind, Statement, Type, TypeKind};
use crate::engine::SourceStatement;
use crate::names::infinitive_stem;
use crate::typecheck::{CallTarget, Checked, ResolvedCall, Term};

#[derive(Default)]
pub(super) struct TailGroups {
    group_by_unit: Vec<Option<usize>>,
    groups: Vec<Vec<usize>>,
}

impl TailGroups {
    pub(super) fn build(
        units: &[&SourceStatement],
        checked: &[Checked],
        calls: &HashMap<usize, &ResolvedCall>,
    ) -> Self {
        let returns: Vec<_> = units
            .iter()
            .zip(checked)
            .map(|(unit, checked)| monomorphic_result(&unit.statement, checked))
            .collect();
        let mut edges = vec![Vec::new(); units.len()];
        let mut reverse = vec![Vec::new(); units.len()];
        for (unit, source) in units.iter().enumerate() {
            let Some(result) = &returns[unit] else {
                continue;
            };
            let Statement::Function { clauses, .. } = &source.statement else {
                unreachable!("only ordinary functions have a loop return type");
            };
            let mut pending: Vec<_> = clauses.iter().map(|clause| &clause.body).collect();
            while let Some(expression) = pending.pop() {
                let callee = match &expression.kind {
                    ExpressionKind::Ascribe(_, inner) | ExpressionKind::Sequence(_, inner) => {
                        pending.push(inner);
                        continue;
                    }
                    ExpressionKind::Match { clauses, .. } => {
                        pending.extend(clauses.iter().map(|clause| &clause.body));
                        continue;
                    }
                    ExpressionKind::Apply {
                        function,
                        arguments,
                    } => selected_callee(function, arguments.len(), calls),
                    ExpressionKind::Reference { identifier, .. }
                        if infinitive_stem(&identifier.name).is_none()
                            && expression.annotation.case != Case::Instrumental =>
                    {
                        selected_callee(expression, 0, calls)
                    }
                    _ => None,
                };
                if let Some((callee, selected_result)) = callee
                    && callee != unit
                    && selected_result == result
                    && returns[callee].as_ref() == Some(result)
                {
                    edges[unit].push(callee);
                    reverse[callee].push(unit);
                }
            }
        }
        Self::from_graph(&edges, &reverse)
    }

    /// Members are ordered by source unit. The first unit identifies the loop.
    pub(super) fn members(&self, unit: usize) -> Option<&[usize]> {
        let group = self.group_by_unit.get(unit).copied().flatten()?;
        Some(&self.groups[group])
    }

    fn from_graph(edges: &[Vec<usize>], reverse: &[Vec<usize>]) -> Self {
        let mut groups = Self {
            group_by_unit: vec![None; edges.len()],
            groups: Vec::new(),
        };
        let mut assigned = vec![false; edges.len()];
        let mut pending = Vec::new();
        // In decreasing finish order, the reversed graph can reach only
        // the current component and components that were already assigned.
        for start in finish_order(edges).into_iter().rev() {
            if std::mem::replace(&mut assigned[start], true) {
                continue;
            }
            let mut component = Vec::new();
            pending.push(start);
            while let Some(unit) = pending.pop() {
                component.push(unit);
                pending.extend(
                    reverse[unit]
                        .iter()
                        .copied()
                        .filter(|&unit| !std::mem::replace(&mut assigned[unit], true)),
                );
            }
            if component.len() > 1 {
                component.sort_unstable();
                let group = groups.groups.len();
                for &unit in &component {
                    groups.group_by_unit[unit] = Some(group);
                }
                groups.groups.push(component);
            }
        }
        groups
    }
}

fn finish_order(edges: &[Vec<usize>]) -> Vec<usize> {
    let mut order = Vec::with_capacity(edges.len());
    let mut visited = vec![false; edges.len()];
    let mut pending = Vec::new();
    for start in 0..edges.len() {
        if std::mem::replace(&mut visited[start], true) {
            continue;
        }
        pending.push((start, edges[start].iter()));
        while let Some((unit, neighbors)) = pending.last_mut() {
            if let Some(&neighbor) = neighbors.next() {
                if !std::mem::replace(&mut visited[neighbor], true) {
                    pending.push((neighbor, edges[neighbor].iter()));
                }
            } else {
                order.push(*unit);
                pending.pop();
            }
        }
    }
    order
}

fn selected_callee<'a>(
    reference: &Expression,
    arity: usize,
    calls: &HashMap<usize, &'a ResolvedCall>,
) -> Option<(usize, &'a Term)> {
    // The checked AST remains in place while these reference-site IDs are used.
    let selected = calls.get(&std::ptr::from_ref(reference).addr())?;
    let CallTarget::Definition { unit, order, .. } = &selected.target else {
        return None;
    };
    (order.len() == arity && order.iter().all(Option::is_some)).then_some((*unit, &selected.result))
}

fn monomorphic_result(statement: &Statement, checked: &Checked) -> Option<Term> {
    let Statement::Function {
        parameters,
        result,
        infinitive: false,
        ..
    } = statement
    else {
        return None;
    };
    if parameters
        .iter()
        .any(|parameter| monomorphic_type(&parameter.ty).is_none())
    {
        return None;
    }
    match result {
        Some(result) => monomorphic_type(result),
        None => monomorphic_type(&checked.ty.as_ref()?.surface_type()),
    }
}

// Compare the structure used for Rust types. Source spans and grammatical
// annotations are relevant when arranging a call, not when storing its result.
fn monomorphic_type(ty: &Type) -> Option<Term> {
    Some(match &ty.kind {
        TypeKind::Primitive(primitive) => Term::Primitive(*primitive),
        TypeKind::Named(name) => Term::Named(name.clone(), Vec::new()),
        TypeKind::Application(head, arguments) => {
            let TypeKind::Named(name) = &head.kind else {
                return None;
            };
            let arguments = arguments
                .iter()
                .map(monomorphic_type)
                .collect::<Option<Vec<_>>>()?;
            Term::Named(name.clone(), arguments)
        }
        TypeKind::Function(domain, image) => Term::Arrow(
            Box::new(monomorphic_type(domain)?),
            Box::new(monomorphic_type(image)?),
        ),
        TypeKind::Variable(_) | TypeKind::Rigid(_) => return None,
    })
}
