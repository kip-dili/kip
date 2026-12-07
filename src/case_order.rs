//! Grammatical case scoring shared by Kip and generated Rust.

// The runtime checks these tags against its source-level Case discriminants.
pub(crate) const NOMINATIVE: u8 = 0;
pub(crate) const ACCUSATIVE: u8 = 1;
pub(crate) const GENITIVE: u8 = 5;
pub(crate) const INSTRUMENTAL: u8 = 6;
pub(crate) const POSSESSIVE: u8 = 8;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Syntax {
    pub(crate) primary: u8,
    pub(crate) available: u16,
    pub(crate) flexible: bool,
}

impl Syntax {
    fn contains(self, case: u8) -> bool {
        self.available & (1 << case) != 0
    }
}

/// Score compatible arguments in domain order, breaking equal argument costs
/// by supplied order. `order` has one slot per supplied argument. For partial
/// applications it contains only the matched domains' supplied indices.
pub(crate) fn arrange<D, A>(
    domains: &[D],
    arguments: &[A],
    order: &mut [usize],
    domain_case: impl Fn(&D) -> u8,
    argument_meta: impl Fn(&A) -> Syntax,
    compatible: impl Fn(usize, &D, usize, &A) -> bool,
) -> Option<u32> {
    debug_assert_eq!(order.len(), arguments.len());
    let mut inline_available = [true; 8];
    let mut heap_available;
    let available = if arguments.len() <= inline_available.len() {
        &mut inline_available[..arguments.len()]
    } else {
        heap_available = vec![true; arguments.len()];
        &mut heap_available
    };

    let find_primary = |case: u8, available: &[bool]| {
        arguments
            .iter()
            .zip(available)
            .position(|(argument, &unused)| unused && argument_meta(argument).primary == case)
    };
    if domains.len() == arguments.len() {
        let mut score = 0;
        let matched = domains.iter().enumerate().zip(order.iter_mut()).all(
            |((domain_index, domain), slot)| {
                let case = domain_case(domain);
                let Some(index) =
                    find_primary(case, available).or_else(|| find_primary(NOMINATIVE, available))
                else {
                    return false;
                };
                let argument = &arguments[index];
                if !compatible(domain_index, domain, index, argument) {
                    return false;
                }
                score += u32::from(argument_meta(argument).primary != case);
                *slot = index;
                available[index] = false;
                true
            },
        );
        if matched {
            return Some(score);
        }
    }

    available.fill(true);
    let mut matched = 0;
    let mut score = 0;
    for (domain_index, domain) in domains.iter().enumerate() {
        let case = domain_case(domain);
        let Some((index, priority)) = available
            .iter()
            .enumerate()
            .filter_map(|(index, &unused)| {
                if !unused {
                    return None;
                }
                let argument = &arguments[index];
                if !compatible(domain_index, domain, index, argument) {
                    return None;
                }
                let syntax = argument_meta(argument);
                let priority = if syntax.primary == case {
                    0
                } else if syntax.contains(case) {
                    2
                } else if syntax.contains(NOMINATIVE)
                    || matches!(
                        (case, syntax.primary),
                        (POSSESSIVE, ACCUSATIVE) | (ACCUSATIVE, POSSESSIVE)
                    )
                {
                    3
                } else if syntax.flexible && !(case == INSTRUMENTAL && syntax.primary == GENITIVE) {
                    4
                } else {
                    return None;
                };
                Some((index, priority))
            })
            .min_by_key(|&(_, priority)| priority)
        else {
            continue;
        };
        score += priority;
        order[matched] = index;
        available[index] = false;
        matched += 1;
    }
    (matched == arguments.len()).then_some(score)
}
