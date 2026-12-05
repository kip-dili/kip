//! Share dispatch and character-class rules with the native compiler.

use std::fmt::Write as _;

use crate::ast::{Expression, Identifier, Literal, Type};

use super::{constructed, literal_value, probe_argument_order, value_matches};

/// Scalar shapes suffice for dispatch because these values have no payload type parameters.
pub(crate) fn probe_scalar_call(
    domains: &[&Type],
    expressions: &[Expression],
    boolean: impl Iterator<Item = bool>,
    is_local: impl Fn(&Identifier) -> bool,
    constructor: bool,
) -> Option<(u32, Vec<usize>)> {
    if domains.len() != expressions.len() {
        return None;
    }
    let truth = constructed("yanlış", "doğruluk", Vec::new());
    let integer = literal_value(Literal::Integer(Default::default()));
    let shapes: Vec<_> = boolean.collect();
    probe_argument_order(
        domains,
        expressions,
        is_local,
        constructor,
        |domain, argument| {
            value_matches(
                domains[domain],
                if shapes[argument] { &truth } else { &integer },
            )
        },
    )
}

pub(crate) fn letter_ranges(output: &mut String) {
    let mut start = None;
    for point in 0..=0x11_0000 {
        if char::from_u32(point).is_some_and(crate::lexer::is_letter) {
            start.get_or_insert(point);
        } else if let Some(first) = start.take() {
            writeln!(output, "({first}, {}),", point - 1).unwrap();
        }
    }
}
