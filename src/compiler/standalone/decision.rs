//! Compile canonical invocation planning into tests of finite observations.

use std::cell::Cell;
use std::collections::HashMap;

use crate::runtime::ArgumentSyntax;

use super::dispatch::{Catalog, DefinitionId};
use super::invocation::{self, Leaf};

pub(super) type NodeId = usize;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Compatibility {
    Known(bool),
    Observation(usize),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) enum Node {
    Leaf(Leaf),
    Test {
        observation: usize,
        if_false: NodeId,
        if_true: NodeId,
    },
}

#[derive(Debug)]
pub(super) struct Dag {
    pub(super) root: NodeId,
    pub(super) nodes: Vec<Node>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum NoPlan {
    InvalidMatrix,
    ExplorationLimit,
    DepthLimit,
}

const MAX_SEARCHES: usize = 16_384;
const MAX_DEPTH: usize = 128;

/// The matrix axes are lookup-ordered candidate, declaration domain, and
/// supplied argument. Shorter-arity candidates may have empty rows because
/// the invocation planner skips them. Reused observation IDs denote the same
/// Boolean test, including when reused across candidates.
pub(super) fn build(
    catalog: &Catalog<'_>,
    candidates: &[DefinitionId],
    supplied: &[ArgumentSyntax],
    matrix: &[Vec<Vec<Compatibility>>],
) -> Result<Dag, NoPlan> {
    if matrix.len() != candidates.len() {
        return Err(NoPlan::InvalidMatrix);
    }

    let mut rows = HashMap::new();
    for (&candidate, row) in candidates.iter().zip(matrix) {
        let domains = catalog.definition(candidate).domains.len();
        let complete =
            row.len() == domains && row.iter().all(|domain| domain.len() == supplied.len());
        if !(complete || row.is_empty() && domains < supplied.len())
            || rows.insert(candidate, row.as_slice()).is_some()
        {
            return Err(NoPlan::InvalidMatrix);
        }
    }

    let mut builder = Builder {
        catalog,
        candidates,
        supplied,
        rows,
        assigned: HashMap::new(),
        nodes: Vec::new(),
        interned: HashMap::new(),
        remaining_searches: MAX_SEARCHES,
    };
    let root = builder.search()?;
    Ok(Dag {
        root,
        nodes: builder.nodes,
    })
}

struct Builder<'a> {
    catalog: &'a Catalog<'a>,
    candidates: &'a [DefinitionId],
    supplied: &'a [ArgumentSyntax],
    rows: HashMap<DefinitionId, &'a [Vec<Compatibility>]>,
    assigned: HashMap<usize, bool>,
    nodes: Vec<Node>,
    interned: HashMap<Node, NodeId>,
    remaining_searches: usize,
}

impl Builder<'_> {
    fn search(&mut self) -> Result<NodeId, NoPlan> {
        self.remaining_searches = self
            .remaining_searches
            .checked_sub(1)
            .ok_or(NoPlan::ExplorationLimit)?;
        let unassigned = Cell::new(None);
        let leaf = invocation::plan(
            self.catalog,
            self.candidates,
            self.supplied,
            |candidate, domain, argument| match self.rows[&candidate][domain][argument] {
                Compatibility::Known(value) => value,
                Compatibility::Observation(observation) => {
                    if let Some(&value) = self.assigned.get(&observation) {
                        value
                    } else {
                        if unassigned.get().is_none() {
                            unassigned.set(Some(observation));
                        }
                        false
                    }
                }
            },
        );
        let Some(observation) = unassigned.get() else {
            // The deterministic scorer did not consult any missing values.
            return Ok(self.intern(Node::Leaf(leaf)));
        };
        // Discard the speculative leaf. Both values for the first missing
        // observation are possible, and each may lead to a different query.
        if self.assigned.len() == MAX_DEPTH {
            return Err(NoPlan::DepthLimit);
        }
        self.assigned.insert(observation, false);
        let if_false = self.search()?;
        self.assigned.insert(observation, true);
        let if_true = self.search()?;
        self.assigned.remove(&observation);

        if if_false == if_true {
            Ok(if_false)
        } else {
            Ok(self.intern(Node::Test {
                observation,
                if_false,
                if_true,
            }))
        }
    }

    fn intern(&mut self, node: Node) -> NodeId {
        if let Some(&id) = self.interned.get(&node) {
            return id;
        }
        let id = self.nodes.len();
        self.interned.insert(node.clone(), id);
        self.nodes.push(node);
        id
    }
}
