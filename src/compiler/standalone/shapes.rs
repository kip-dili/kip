//! Runtime value shapes used to reason about overload dispatch.

use crate::ast::{Expression, ExpressionKind, Identifier, PrimitiveType, Type, TypeKind};

// Widen growing recursive payloads or result unions without losing soundness.
const MAX_DEPTH: usize = 8;
const MAX_ALTERNATIVES: usize = 16;

/// Observed values, independent of their type annotations and Rust storage.
/// No alternatives represents an unreachable result. Unknown includes all values.
#[derive(Debug, Clone)]
pub(super) struct Shape(Option<Vec<Atom>>);

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum Atom {
    Primitive(PrimitiveType),
    Constructor {
        owner: Identifier,
        name: Identifier,
        fields: Vec<Shape>,
    },
    Set,
    Dictionary,
    Callable,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Compatibility {
    Yes,
    No,
    Maybe,
}

impl Compatibility {
    pub(super) fn as_bool(self) -> Option<bool> {
        match self {
            Self::Yes => Some(true),
            Self::No => Some(false),
            Self::Maybe => None,
        }
    }

    fn and(self, other: Self) -> Self {
        match (self, other) {
            (Self::No, _) | (_, Self::No) => Self::No,
            (Self::Yes, Self::Yes) => Self::Yes,
            _ => Self::Maybe,
        }
    }
}

impl From<bool> for Compatibility {
    fn from(matches: bool) -> Self {
        if matches { Self::Yes } else { Self::No }
    }
}

impl Shape {
    pub(super) const UNKNOWN: Self = Self(None);

    pub(super) fn alternatives(&self) -> Option<&[Atom]> {
        self.0.as_deref()
    }

    pub(super) fn union(shapes: impl IntoIterator<Item = Self>) -> Self {
        let mut alternatives = Vec::new();
        for shape in shapes {
            let Some(atoms) = shape.0 else {
                return Self::UNKNOWN;
            };
            for atom in atoms {
                if !alternatives.contains(&atom) {
                    if alternatives.len() == MAX_ALTERNATIVES {
                        return Self::UNKNOWN;
                    }
                    alternatives.push(atom);
                }
            }
        }
        Self(Some(alternatives))
    }

    /// Infer only shapes guaranteed by syntax. References and calls require
    /// separate analysis of bindings and runtime dispatch.
    pub(super) fn from_expression(expression: &Expression) -> Self {
        match &expression.kind {
            ExpressionKind::Literal(value) => Self::from(value.primitive_type()),
            ExpressionKind::List(items) => Self::list(items.first().map(Self::from_expression)),
            ExpressionKind::Ascribe(_, value) | ExpressionKind::Sequence(_, value) => {
                Self::from_expression(value)
            }
            ExpressionKind::Match { clauses, .. } => Self::union(
                clauses
                    .iter()
                    .map(|clause| Self::from_expression(&clause.body)),
            ),
            _ => Self::UNKNOWN,
        }
    }

    /// A built-in list with a known empty state and, if nonempty, head shape.
    pub(super) fn list(head: Option<Self>) -> Self {
        let (name, fields) = match head {
            Some(head) => ("eki", vec![head, Self::UNKNOWN]),
            None => ("boş", Vec::new()),
        };
        Atom::Constructor {
            owner: Identifier::simple("liste"),
            name: Identifier::simple(name),
            fields,
        }
        .into()
    }

    pub(super) fn compatibility(&self, domain: &Type) -> Compatibility {
        if matches!(domain.kind, TypeKind::Variable(_) | TypeKind::Rigid(_)) {
            return Compatibility::Yes;
        }
        let Some((first, rest)) = self.alternatives().and_then(<[Atom]>::split_first) else {
            return Compatibility::Maybe;
        };
        let first = first.compatibility(domain);
        if rest.iter().all(|atom| atom.compatibility(domain) == first) {
            first
        } else {
            Compatibility::Maybe
        }
    }

    fn limit_depth(&mut self, depth: usize) {
        if depth == 0 {
            *self = Self::UNKNOWN;
        } else if let Some(atoms) = &mut self.0 {
            for atom in &mut *atoms {
                atom.limit_fields(depth - 1);
            }
            for index in (1..atoms.len()).rev() {
                if atoms[..index].contains(&atoms[index]) {
                    atoms.remove(index);
                }
            }
        }
    }
}

impl From<PrimitiveType> for Shape {
    fn from(kind: PrimitiveType) -> Self {
        Atom::Primitive(kind).into()
    }
}

impl From<Atom> for Shape {
    fn from(mut atom: Atom) -> Self {
        atom.limit_fields(MAX_DEPTH - 1);
        Self(Some(vec![atom]))
    }
}

impl PartialEq for Shape {
    fn eq(&self, other: &Self) -> bool {
        match (&self.0, &other.0) {
            (None, None) => true,
            (Some(left), Some(right)) => {
                left.len() == right.len() && left.iter().all(|atom| right.contains(atom))
            }
            _ => false,
        }
    }
}

impl Eq for Shape {}

impl Atom {
    fn compatibility(&self, domain: &Type) -> Compatibility {
        use Compatibility::Yes;

        match &domain.kind {
            TypeKind::Primitive(expected) => {
                matches!(self, Self::Primitive(actual) if actual == expected).into()
            }
            TypeKind::Named(expected) => match self {
                Self::Constructor { owner, .. } => expected.matches(owner),
                Self::Set => expected.qualifiers.is_empty() && expected.name.as_ref() == "küme",
                Self::Dictionary => {
                    expected.qualifiers.is_empty() && expected.name.as_ref() == "sözlük"
                }
                _ => false,
            }
            .into(),
            TypeKind::Application(head, parts) => {
                let outer = self.compatibility(head);
                let Self::Constructor { name, fields, .. } = self else {
                    return outer;
                };
                let payload = match (parts.as_slice(), name.name.as_ref(), fields.as_slice()) {
                    ([element], "eki", [first, ..]) => first.compatibility(element),
                    ([left, right], "ikilisi", [first, second]) => {
                        first.compatibility(left).and(second.compatibility(right))
                    }
                    _ => Yes,
                };
                outer.and(payload)
            }
            TypeKind::Function(..) => matches!(self, Self::Callable).into(),
            TypeKind::Variable(_) | TypeKind::Rigid(_) => Yes,
        }
    }

    fn limit_fields(&mut self, depth: usize) {
        if let Self::Constructor { fields, .. } = self {
            for field in fields {
                field.limit_depth(depth);
            }
        }
    }
}
