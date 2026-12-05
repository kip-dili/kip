//! Compile-time global resolution across the program's registration epochs.

use std::cmp::Reverse;
use std::collections::{BTreeSet, HashMap};
use std::ops::Range;

use crate::ast::{Expression, Identifier, Statement, Type};
use crate::engine::SourceStatement;
use crate::names::reference_names;

/// A flattened source unit identifies a function. Constructors share the
/// enclosing type's unit and use their declaration index to distinguish them.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct DefinitionId {
    pub(super) unit: usize,
    pub(super) constructor: Option<usize>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum DefinitionKind {
    Function,
    Primitive,
    Constructor,
}

#[derive(Debug)]
pub(super) struct Definition<'a> {
    pub(super) name: &'a Identifier,
    pub(super) kind: DefinitionKind,
    pub(super) domains: Vec<&'a Type>,
    pub(super) result: Option<&'a Type>,
    pub(super) owner: Option<&'a Identifier>,
    pub(super) effect: bool,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum Binding {
    Unknown,
    Value(usize),
    Functions(Vec<DefinitionId>),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct EpochBinding {
    pub(super) epochs: Range<usize>,
    pub(super) binding: Binding,
}

pub(super) struct Catalog<'a> {
    definitions: HashMap<DefinitionId, Definition<'a>>,
    by_name: HashMap<&'a Identifier, Vec<DefinitionId>>,
    values: HashMap<&'a Identifier, Vec<usize>>,
    unit_count: usize,
}

impl<'a> Catalog<'a> {
    pub(super) fn new(units: &[&'a SourceStatement]) -> Self {
        let mut catalog = Self {
            definitions: HashMap::new(),
            by_name: HashMap::new(),
            values: HashMap::new(),
            unit_count: units.len(),
        };
        for (unit, source) in units.iter().enumerate() {
            let id = DefinitionId {
                unit,
                constructor: None,
            };
            let mut register = |id, definition: Definition<'a>| {
                catalog.by_name.entry(definition.name).or_default().push(id);
                catalog.definitions.insert(id, definition);
            };
            match &source.statement {
                Statement::Function {
                    name,
                    parameters,
                    result,
                    infinitive,
                    ..
                } => register(
                    id,
                    Definition {
                        name: &name.identifier,
                        kind: DefinitionKind::Function,
                        domains: parameters.iter().map(|parameter| &parameter.ty).collect(),
                        result: result.as_ref(),
                        owner: None,
                        effect: *infinitive,
                    },
                ),
                Statement::PrimitiveFunction {
                    name,
                    parameters,
                    result,
                    infinitive,
                } => register(
                    id,
                    Definition {
                        name: &name.identifier,
                        kind: DefinitionKind::Primitive,
                        domains: parameters.iter().map(|parameter| &parameter.ty).collect(),
                        result: Some(result),
                        owner: None,
                        effect: *infinitive,
                    },
                ),
                Statement::Type {
                    name, constructors, ..
                } => {
                    for (index, constructor) in constructors.iter().enumerate() {
                        register(
                            DefinitionId {
                                unit,
                                constructor: Some(index),
                            },
                            Definition {
                                name: &constructor.name.identifier,
                                kind: DefinitionKind::Constructor,
                                domains: constructor.fields.iter().collect(),
                                result: None,
                                owner: Some(&name.identifier),
                                effect: false,
                            },
                        );
                    }
                }
                Statement::Value { name, .. } => {
                    catalog
                        .values
                        .entry(&name.identifier)
                        .or_default()
                        .push(unit);
                }
                _ => {}
            }
        }
        for ids in catalog.by_name.values_mut() {
            // Runtime::register keeps primitives first and newest first
            // within each group.
            ids.sort_unstable_by_key(|id| {
                (
                    catalog.definitions[id].kind != DefinitionKind::Primitive,
                    Reverse(*id),
                )
            });
        }
        catalog
    }

    pub(super) fn definition(&self, id: DefinitionId) -> &Definition<'a> {
        &self.definitions[&id]
    }

    /// Resolve a global reference just before unit `epoch`, or after all units
    /// when `epoch == units.len()`. Lexical references must be handled first.
    pub(super) fn resolve(
        &self,
        reference: &Expression,
        epoch: usize,
        active: Option<DefinitionId>,
    ) -> Binding {
        assert!(epoch <= self.unit_count);
        self.resolve_names(&reference_names(reference), epoch, active)
    }

    pub(super) fn epoch_ranges(
        &self,
        reference: &Expression,
        active: Option<DefinitionId>,
    ) -> Vec<EpochBinding> {
        let names = reference_names(reference);
        let mut boundaries = BTreeSet::from([0, self.unit_count + 1]);
        for name in &names {
            if let Some(ids) = self.by_name.get(name) {
                boundaries.extend(ids.iter().map(|id| id.unit + 1));
            }
            if let Some(values) = self.values.get(name) {
                boundaries.extend(values.iter().map(|unit| unit + 1));
            }
        }

        let mut ranges: Vec<EpochBinding> = Vec::new();
        let mut starts = boundaries.into_iter();
        let mut start = starts.next().expect("the initial epoch is a boundary");
        for end in starts {
            let binding = self.resolve_names(&names, start, active);
            if let Some(previous) = ranges.last_mut().filter(|range| range.binding == binding) {
                previous.epochs.end = end;
            } else {
                ranges.push(EpochBinding {
                    epochs: start..end,
                    binding,
                });
            }
            start = end;
        }
        ranges
    }

    fn resolve_names(
        &self,
        names: &[Identifier],
        epoch: usize,
        active: Option<DefinitionId>,
    ) -> Binding {
        let mut options = Vec::new();
        for name in names {
            let value = self.values.get(name).and_then(|values| {
                let visible = values.partition_point(|&unit| unit < epoch);
                values[..visible].last().copied()
            });
            if let Some(unit) = value {
                // A value is returned if encountered before any candidates,
                // and otherwise cuts off this root and all following roots.
                if options.is_empty() {
                    return Binding::Value(unit);
                }
                break;
            }
            if let Some(ids) = self.by_name.get(name) {
                options.extend(ids.iter().copied().filter(|id| id.unit < epoch));
            }
        }
        if let Some(active) = active
            && let Some(index) = options.iter().position(|&id| id == active)
        {
            options[..=index].rotate_right(1);
        }
        if options.is_empty() {
            Binding::Unknown
        } else {
            Binding::Functions(options)
        }
    }
}
