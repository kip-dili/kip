//! Emit preplanned calls for a known family and source argument syntax.

use std::collections::{BTreeMap, HashMap};
use std::fmt::Write as _;

use crate::runtime::ArgumentSyntax;

use super::decision::{self, Compatibility, Dag, Node, NodeId};
use super::dispatch::{Catalog, DefinitionId, DefinitionKind};
use super::dynamic_lookup::LookupTable;
use super::dynamic_values::Layouts;
use super::invocation::Leaf;

type Syntax = (u8, u16, bool);

#[derive(PartialEq, Eq, Hash)]
struct CallKey {
    family: usize,
    syntax: Vec<Syntax>,
}

struct StaticCall {
    family: usize,
    name: String,
    syntax: Vec<Syntax>,
    observations: Vec<String>,
    dag: Dag,
    used_in_tail: bool,
}

#[derive(Default)]
pub(super) struct StaticCalls {
    ids: HashMap<CallKey, Option<usize>>,
    calls: Vec<StaticCall>,
}

impl StaticCalls {
    pub(super) fn partial_families(&self) -> impl Iterator<Item = usize> + '_ {
        self.calls.iter().filter_map(|call| {
            call.dag
                .nodes
                .iter()
                .any(|node| matches!(node, Node::Leaf(Leaf::Partial { .. })))
                .then_some(call.family)
        })
    }

    pub(super) fn tail_targets(&self) -> impl Iterator<Item = DefinitionId> + '_ {
        self.calls
            .iter()
            .filter(|call| call.used_in_tail)
            .flat_map(|call| &call.dag.nodes)
            .filter_map(|node| match node {
                Node::Leaf(Leaf::Direct { id, .. }) => Some(*id),
                _ => None,
            })
    }

    /// Specialize an invocation with an already resolved callable family.
    /// The family identifies the eligible snapshot in lookup order. Syntax
    /// and the eventual argument array include the raw captured prefix.
    pub(super) fn intern(
        &mut self,
        family: usize,
        lookup: &LookupTable,
        syntax: &[ArgumentSyntax],
        catalog: &Catalog<'_>,
        layouts: &Layouts,
        used_in_tail: bool,
    ) -> Option<usize> {
        let key = CallKey {
            family,
            syntax: syntax
                .iter()
                .map(|arg| (arg.primary(), arg.available(), arg.flexible()))
                .collect(),
        };
        if let Some(&result) = self.ids.get(&key) {
            if used_in_tail && let Some(id) = result {
                self.calls[id].used_in_tail = true;
            }
            return result;
        }

        let candidates = &lookup.families()[family];
        let name = catalog.definition(*candidates.first()?).name;
        let mut observations = Vec::new();
        let mut observation_ids = HashMap::new();
        let matrix: Vec<_> = candidates
            .iter()
            .map(|&id| {
                let domains = &catalog.definition(id).domains;
                if domains.len() < syntax.len() {
                    return Vec::new();
                }
                domains
                    .iter()
                    .map(|domain| {
                        (0..syntax.len())
                            .map(|index| {
                                let guard = layouts.shape_test(domain, &format!("&args[{index}]"));
                                match guard.as_str() {
                                    "true" => Compatibility::Known(true),
                                    "false" => Compatibility::Known(false),
                                    _ => {
                                        let id = *observation_ids.entry(guard).or_insert_with_key(
                                            |guard| {
                                                let id = observations.len();
                                                observations.push(guard.clone());
                                                id
                                            },
                                        );
                                        Compatibility::Observation(id)
                                    }
                                }
                            })
                            .collect()
                    })
                    .collect()
            })
            .collect();
        let result = decision::build(catalog, candidates, syntax, &matrix)
            .ok()
            .map(|dag| {
                let id = self.calls.len();
                self.calls.push(StaticCall {
                    family,
                    name: name.to_string(),
                    syntax: key.syntax.clone(),
                    observations,
                    dag,
                    used_in_tail,
                });
                id
            });
        self.ids.insert(key, result);
        result
    }

    pub(super) fn emit(
        &self,
        output: &mut String,
        keys: &BTreeMap<DefinitionId, usize>,
        catalog: &Catalog<'_>,
        layouts: &Layouts,
        families: &[Vec<DefinitionId>],
    ) {
        for (id, call) in self.calls.iter().enumerate() {
            call.emit(id, output, keys, catalog, layouts, &families[call.family]);
        }
    }
}

impl StaticCall {
    fn emit(
        &self,
        id: usize,
        output: &mut String,
        keys: &BTreeMap<DefinitionId, usize>,
        catalog: &Catalog<'_>,
        layouts: &Layouts,
        choices: &[DefinitionId],
    ) {
        let arity = self.syntax.len();
        writeln!(
            output,
            "\n#[inline]\nfn static_call_{id}<const TAIL: bool>(source_file: &std::path::Path, args: [Datum; {arity}], site: usize) -> Outcome {{"
        )
        .unwrap();
        if let Node::Leaf(leaf) = &self.dag.nodes[self.dag.root] {
            self.emit_leaf(output, leaf, keys, catalog, layouts, choices);
            output.push_str("\n}\n");
            return;
        }

        let mut incoming = vec![0; self.dag.nodes.len()];
        for node in &self.dag.nodes {
            if let Node::Test {
                if_true, if_false, ..
            } = node
            {
                incoming[*if_true] += 1;
                incoming[*if_false] += 1;
            }
        }
        for (node, &count) in incoming.iter().enumerate() {
            if count > 1 && matches!(self.dag.nodes[node], Node::Test { .. }) {
                writeln!(
                    output,
                    "#[inline]\nfn choose_{node}(args: &[Datum; {arity}]) -> usize {{"
                )
                .unwrap();
                self.emit_decision(output, node, &incoming, true);
                output.push_str("\n}\n");
            }
        }

        output.push_str("let selected = { let args = &args; ");
        self.emit_decision(output, self.dag.root, &incoming, true);
        output.push_str(" };\nmatch selected {\n");
        for (node, choice) in self.dag.nodes.iter().enumerate() {
            if let Node::Leaf(leaf) = choice {
                writeln!(output, "{node} => {{").unwrap();
                self.emit_leaf(output, leaf, keys, catalog, layouts, choices);
                output.push_str("\n}\n");
            }
        }
        output.push_str("_ => unreachable!(),\n}\n}\n");
    }

    fn emit_decision(
        &self,
        output: &mut String,
        node: NodeId,
        incoming: &[usize],
        inline_shared: bool,
    ) {
        match self.dag.nodes[node] {
            Node::Leaf(_) => write!(output, "{node}").unwrap(),
            Node::Test { .. } if incoming[node] > 1 && !inline_shared => {
                write!(output, "choose_{node}(args)").unwrap();
            }
            Node::Test {
                observation,
                if_false,
                if_true,
            } => {
                writeln!(output, "if {} {{", self.observations[observation]).unwrap();
                self.emit_decision(output, if_true, incoming, false);
                output.push_str("\n} else {\n");
                self.emit_decision(output, if_false, incoming, false);
                output.push_str("\n}");
            }
        }
    }

    fn emit_leaf(
        &self,
        output: &mut String,
        leaf: &Leaf,
        keys: &BTreeMap<DefinitionId, usize>,
        catalog: &Catalog<'_>,
        layouts: &Layouts,
        choices: &[DefinitionId],
    ) {
        match leaf {
            Leaf::Direct { id, order } => {
                let key = keys[id];
                let arguments = ordered_arguments(output, order);
                let arity = order.len();
                let buffer = match inline_argument_variant(arity) {
                    Some("Empty") => "ArgumentBuffer::Empty".to_owned(),
                    Some(variant) => format!("ArgumentBuffer::{variant}({arguments})"),
                    None => format!("ArgumentBuffer::collect({arguments}.into_iter())"),
                };
                match catalog.definition(*id).kind {
                    DefinitionKind::Function => {
                        write!(
                            output,
                            "if TAIL {{ Outcome::Tail {{ id: {key}, values: {buffer}, site }} }} else {{ body_{}(source_file, {arguments}, site) }}",
                            id.unit,
                        )
                        .unwrap();
                    }
                    DefinitionKind::Primitive => {
                        write!(
                            output,
                            "Outcome::Return(primitive_{key}(source_file, {buffer}, site))"
                        )
                        .unwrap();
                    }
                    DefinitionKind::Constructor => {
                        let value = layouts.construct(layouts.tag(*id), &arguments);
                        write!(output, "Outcome::Return({value})").unwrap();
                    }
                }
            }
            Leaf::Partial { candidates } => {
                // Saved callables index masks by their original family order.
                let allowed = choices
                    .iter()
                    .map(|id| candidates.contains(id))
                    .collect::<Vec<_>>();
                let viable = if allowed.iter().all(|&allowed| allowed) {
                    "None".to_owned()
                } else {
                    format!("Some(Viable::Static(&{allowed:?}))")
                };
                let syntax = self
                    .syntax
                    .iter()
                    .map(|&(primary, available, flexible)| {
                        format!("Syntax {{ primary: {primary}, available: {available}, flexible: {flexible} }}")
                    })
                    .collect::<Vec<_>>()
                    .join(", ");
                let family = self.family;
                write!(
                    output,
                    "Outcome::Return(Datum::Callable(Rc::new(Saved {{\n                     family: {family},\n                     viable: {viable},\n                     captured: Captured::collect(args.into_iter().zip([{syntax}]).map(|(value, syntax)| Supplied {{ value, syntax }})),\n                     }})))"
                )
                .unwrap();
            }
            Leaf::NoMatch => {
                write!(output, "fail_no_matching_function(site, {:?})", self.name).unwrap();
            }
        }
    }
}

pub(super) fn inline_argument_variant(arity: usize) -> Option<&'static str> {
    ["Empty", "One", "Two", "Three"].get(arity).copied()
}

fn ordered_arguments(output: &mut String, order: &[usize]) -> String {
    let names: Vec<_> = (0..order.len())
        .map(|index| format!("arg_{index}"))
        .collect();
    writeln!(output, "let [{}] = args;", names.join(", ")).unwrap();
    let arranged: Vec<_> = order.iter().map(|&index| names[index].as_str()).collect();
    format!("[{}]", arranged.join(", "))
}
