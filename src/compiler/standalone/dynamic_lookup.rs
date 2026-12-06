//! Compile residual global lookup into constant epoch tables.

use std::collections::HashMap;
use std::fmt::Write as _;
use std::ops::Range;

use super::dispatch::{Binding, DefinitionId, EpochBinding};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(super) struct LookupId(pub(super) usize);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(super) struct FamilyId(pub(super) usize);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum Target {
    Unknown,
    Value(usize),
    Family(FamilyId),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) struct Arm {
    pub(super) epochs: Range<usize>,
    pub(super) target: Target,
}

#[derive(Default)]
pub(super) struct LookupTable {
    lookups: Vec<Vec<Arm>>,
    lookup_ids: HashMap<Vec<Arm>, LookupId>,
    families: Vec<Vec<DefinitionId>>,
    family_ids: HashMap<Vec<DefinitionId>, FamilyId>,
}

impl LookupTable {
    /// Compile sorted, disjoint epoch ranges. Gaps and unknown ranges both
    /// resolve to Unknown, and are omitted from the stored and emitted arms.
    pub(super) fn intern_ranges(
        &mut self,
        ranges: impl IntoIterator<Item = EpochBinding>,
    ) -> LookupId {
        let mut arms: Vec<Arm> = Vec::new();
        let mut previous_end = 0;
        for EpochBinding { epochs, binding } in ranges {
            if epochs.is_empty() {
                continue;
            }
            assert!(epochs.start >= previous_end, "overlapping lookup ranges");
            previous_end = epochs.end;
            let target = match binding {
                Binding::Unknown => Target::Unknown,
                Binding::Value(unit) => Target::Value(unit),
                Binding::Functions(candidates) => Target::Family(self.intern_family(&candidates)),
            };
            if target == Target::Unknown {
                continue;
            }
            if let Some(previous) = arms.last_mut()
                && previous.epochs.end == epochs.start
                && previous.target == target
            {
                previous.epochs.end = epochs.end;
            } else {
                arms.push(Arm { epochs, target });
            }
        }

        if let Some(&id) = self.lookup_ids.get(&arms) {
            return id;
        }
        let id = LookupId(self.lookups.len());
        self.lookup_ids.insert(arms.clone(), id);
        self.lookups.push(arms);
        id
    }

    /// Intern exactly this candidate order. A saved callable can refer to
    /// this family and preserve a separate mask of viable candidate indices.
    pub(super) fn intern_family(&mut self, candidates: &[DefinitionId]) -> FamilyId {
        if let Some(&id) = self.family_ids.get(candidates) {
            return id;
        }
        let id = FamilyId(self.families.len());
        self.family_ids.insert(candidates.to_vec(), id);
        self.families.push(candidates.to_vec());
        id
    }

    pub(super) fn families(&self) -> &[Vec<DefinitionId>] {
        &self.families
    }

    pub(super) fn arms(&self, id: LookupId) -> &[Arm] {
        &self.lookups[id.0]
    }

    pub(super) fn emit(&self, output: &mut String) {
        output.push_str(
            "\n#[derive(Clone, Copy, Debug, PartialEq, Eq)]\nenum LookupTarget {\n             Unknown,\nValue(usize),\nFamily(usize),\n}\n",
        );
        for (id, arms) in self.lookups.iter().enumerate() {
            if arms.is_empty() {
                writeln!(
                    output,
                    "\n#[inline]\nfn lookup_{id}(_: usize) -> LookupTarget {{ LookupTarget::Unknown }}"
                )
                .unwrap();
                continue;
            }
            writeln!(
                output,
                "\n#[inline]\nfn lookup_{id}(epoch: usize) -> LookupTarget {{\nmatch epoch {{"
            )
            .unwrap();
            for arm in arms {
                let start = arm.epochs.start;
                let end = arm.epochs.end - 1;
                if start == end {
                    write!(output, "{start}").unwrap();
                } else {
                    write!(output, "{start}..={end}").unwrap();
                }
                match arm.target {
                    Target::Unknown => unreachable!("unknown lookup ranges are omitted"),
                    Target::Value(unit) => writeln!(output, " => LookupTarget::Value({unit}),"),
                    Target::Family(FamilyId(family)) => {
                        writeln!(output, " => LookupTarget::Family({family}),")
                    }
                }
                .unwrap();
            }
            output.push_str("_ => LookupTarget::Unknown,\n}\n}\n");
        }
    }
}
