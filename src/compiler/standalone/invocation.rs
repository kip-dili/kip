//! Compile one invocation outcome from runtime-observable argument shapes.

use std::cell::Cell;

use crate::runtime::{ArgumentSyntax, probe_argument_syntax_order};

use super::dispatch::{Catalog, DefinitionId, DefinitionKind};

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) enum Leaf {
    Direct {
        id: DefinitionId,
        order: Vec<usize>,
    },
    /// Keep these IDs in order, along with the unchanged supplied values and
    /// syntax. The next application appends its arguments and scores anew.
    Partial {
        candidates: Vec<DefinitionId>,
    },
    NoMatch,
}

/// Select an outcome for a resolved callable and one compatibility mask.
/// Candidates must be in lookup order, or the saved order of a partial.
/// Supplied syntax includes the captured prefix followed by this call's
/// arguments, in evaluation order. The matcher receives indices into that
/// sequence, irrespective of the order of domains in a viable candidate.
///
/// The caller handles name lookup, bare-reference forcing, non-callable
/// values, and evaluation of arguments before using the selected outcome.
pub(super) fn plan(
    catalog: &Catalog<'_>,
    candidates: &[DefinitionId],
    supplied: &[ArgumentSyntax],
    compatible: impl Fn(DefinitionId, usize, usize) -> bool,
) -> Leaf {
    let mut best = None;
    let mut partial = Vec::new();
    for &id in candidates {
        let definition = catalog.definition(id);
        if definition.domains.len() < supplied.len() {
            continue;
        }
        let Some((score, order)) = probe_argument_syntax_order(
            &definition.domains,
            supplied,
            definition.kind == DefinitionKind::Constructor,
            |domain, argument| compatible(id, domain, argument),
        ) else {
            continue;
        };
        if definition.domains.len() == supplied.len() {
            if score == 0 {
                return Leaf::Direct { id, order };
            }
            if best.as_ref().is_none_or(|(prior, _, _)| score < *prior) {
                best = Some((score, id, order));
            }
        } else {
            partial.push(id);
        }
    }

    match best {
        Some((_, id, order)) => Leaf::Direct { id, order },
        None if partial.is_empty() => Leaf::NoMatch,
        None => Leaf::Partial {
            candidates: partial,
        },
    }
}

/// An unobserved compatibility only prevents a direct decision when it is
/// consulted by the scorer. For example, a prior score-zero call can make the
/// shapes of the later candidates irrelevant.
pub(super) fn plan_known(
    catalog: &Catalog<'_>,
    candidates: &[DefinitionId],
    supplied: &[ArgumentSyntax],
    compatible: impl Fn(DefinitionId, usize, usize) -> Option<bool>,
) -> Option<Leaf> {
    let unknown = Cell::new(false);
    let leaf = plan(catalog, candidates, supplied, |id, domain, argument| {
        compatible(id, domain, argument).unwrap_or_else(|| {
            unknown.set(true);
            false
        })
    });
    (!unknown.get()).then_some(leaf)
}
