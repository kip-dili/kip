//! Track functions whose return constructors have different concrete owners.

use std::collections::{BTreeMap, BTreeSet, HashSet};
use std::ops::Range;

use crate::ast::{Case, Expression, ExpressionKind, Identifier, Pattern, PatternKind, Statement};
use crate::engine::SourceStatement;
use crate::names::{infinitive_stem, reference_names};

use super::dispatch::{Binding, Catalog, DefinitionId, DefinitionKind};

pub(super) struct NominalJoin {
    pub(super) variants: BTreeMap<usize, BTreeSet<DefinitionId>>,
    sites: BTreeMap<usize, Vec<ReturnArm>>,
}

#[derive(Clone)]
pub(super) struct ReturnArm {
    pub(super) epochs: Range<usize>,
    pub(super) constructor: DefinitionId,
}

impl NominalJoin {
    pub(super) fn returns_at(&self, reference: &Expression) -> Option<&[ReturnArm]> {
        self.sites
            .get(&std::ptr::from_ref(reference).addr())
            .map(Vec::as_slice)
    }
}

pub(super) fn analyze(
    units: &[&SourceStatement],
    catalog: &Catalog<'_>,
) -> BTreeMap<usize, NominalJoin> {
    units
        .iter()
        .enumerate()
        .filter_map(|(id, unit)| {
            let Statement::Function {
                parameters,
                clauses,
                ..
            } = &unit.statement
            else {
                return None;
            };
            let locals = parameters
                .iter()
                .map(|parameter| parameter.name.identifier.clone())
                .collect::<HashSet<_>>();
            let mut sites = Vec::new();
            for clause in clauses {
                let mut locals = locals.clone();
                bind_pattern(&clause.pattern, &mut locals);
                return_sites(&clause.body, &locals, &mut sites)?;
            }
            let mut variants = BTreeMap::<_, BTreeSet<_>>::new();
            let mut plans = BTreeMap::new();
            let active = DefinitionId {
                unit: id,
                constructor: None,
            };
            for site in sites {
                let arms = catalog
                    .epoch_ranges(site, Some(active))
                    .into_iter()
                    .filter_map(|entry| {
                        let epochs =
                            entry.epochs.start.max(id + 1)..entry.epochs.end.min(units.len());
                        units
                            .get(epochs.clone())?
                            .iter()
                            .any(|unit| {
                                matches!(
                                    unit.statement,
                                    Statement::Value { .. } | Statement::Expression(_)
                                )
                            })
                            .then_some((epochs, entry.binding))
                    })
                    .map(|(epochs, binding)| {
                        let Binding::Functions(options) = binding else {
                            return None;
                        };
                        let constructor = *options
                            .iter()
                            .find(|&&id| catalog.definition(id).domains.is_empty())?;
                        if catalog.definition(constructor).kind != DefinitionKind::Constructor {
                            return None;
                        }
                        if let Statement::Type { parameters, .. } =
                            &units[constructor.unit].statement
                            && parameters.is_empty()
                        {
                            variants
                                .entry(constructor.unit)
                                .or_default()
                                .insert(constructor);
                            Some(ReturnArm {
                                epochs,
                                constructor,
                            })
                        } else {
                            None
                        }
                    })
                    .collect::<Option<Vec<_>>>()?;
                if arms.is_empty() {
                    return None;
                }
                plans.insert(std::ptr::from_ref(site).addr(), arms);
            }
            (variants.len() > 1).then_some((
                id,
                NominalJoin {
                    variants,
                    sites: plans,
                },
            ))
        })
        .collect()
}

fn return_sites<'a>(
    expression: &'a Expression,
    locals: &HashSet<Identifier>,
    sites: &mut Vec<&'a Expression>,
) -> Option<()> {
    match &expression.kind {
        ExpressionKind::Ascribe(_, value) => return_sites(value, locals, sites),
        ExpressionKind::Sequence(first, value) => {
            let mut locals = locals.clone();
            if let ExpressionKind::Bind { name, .. } = &first.kind {
                locals.insert(name.identifier.clone());
            }
            return_sites(value, &locals, sites)
        }
        ExpressionKind::Match { clauses, .. } => {
            for clause in clauses {
                let mut locals = locals.clone();
                bind_pattern(&clause.pattern, &mut locals);
                return_sites(&clause.body, &locals, sites)?;
            }
            Some(())
        }
        ExpressionKind::Reference { identifier, .. }
            if expression.annotation.case != Case::Instrumental
                && infinitive_stem(&identifier.name).is_none()
                && !reference_names(expression)
                    .iter()
                    .any(|name| locals.contains(name)) =>
        {
            sites.push(expression);
            Some(())
        }
        _ => None,
    }
}

fn bind_pattern(pattern: &Pattern, locals: &mut HashSet<Identifier>) {
    match &pattern.kind {
        PatternKind::Variable(name) => {
            locals.insert(name.clone());
        }
        PatternKind::Constructor(_, fields) | PatternKind::List(fields) => {
            for field in fields {
                bind_pattern(field, locals);
            }
        }
        _ => {}
    }
}
