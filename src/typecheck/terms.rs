use std::collections::HashMap;
use std::fmt;

use crate::ast::{Identifier, PrimitiveType, Type, TypeKind};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Term {
    Primitive(PrimitiveType),
    Named(Identifier, Vec<Term>),
    Arrow(Box<Term>, Box<Term>),
    Variable(usize),
    Generic(usize),
    Rigid(Identifier),
}

impl Term {
    pub fn surface_type(&self) -> Type {
        let kind = match self {
            Self::Primitive(primitive) => TypeKind::Primitive(*primitive),
            Self::Named(name, arguments) if arguments.is_empty() => TypeKind::Named(name.clone()),
            Self::Named(name, arguments) => TypeKind::Application(
                Box::new(Type {
                    annotation: Default::default(),
                    kind: TypeKind::Named(name.clone()),
                }),
                arguments.iter().map(Self::surface_type).collect(),
            ),
            Self::Arrow(domain, result) => TypeKind::Function(
                Box::new(domain.surface_type()),
                Box::new(result.surface_type()),
            ),
            Self::Rigid(name) => TypeKind::Variable(name.clone()),
            other => TypeKind::Variable(Identifier::simple(other.to_string())),
        };
        Type {
            annotation: Default::default(),
            kind,
        }
    }

    pub(super) fn arrow(domain: Term, result: Term) -> Self {
        Self::Arrow(Box::new(domain), Box::new(result))
    }

    pub(super) fn map_children(&self, mut map: impl FnMut(&Self) -> Self) -> Self {
        match self {
            Self::Named(name, arguments) => {
                Self::Named(name.clone(), arguments.iter().map(map).collect())
            }
            Self::Arrow(domain, result) => Self::arrow(map(domain), map(result)),
            leaf => leaf.clone(),
        }
    }
}

impl fmt::Display for Term {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Primitive(primitive) => f.write_str(primitive.spelling()),
            Self::Named(name, arguments) => {
                for argument in arguments {
                    write!(f, "{argument} ")?;
                }
                name.fmt(f)?;
                if !arguments.is_empty() {
                    let vowel = name.name.chars().rev().find(|ch| "aeıioöuü".contains(*ch));
                    let ending = match vowel {
                        Some('a' | 'ı') => 'ı',
                        Some('o' | 'u') => 'u',
                        Some('ö' | 'ü') => 'ü',
                        _ => 'i',
                    };
                    if name.name.ends_with(|ch| "aeıioöuü".contains(ch)) {
                        f.write_str("s")?;
                    }
                    write!(f, "{ending}")?;
                }
                Ok(())
            }
            Self::Arrow(..) => f.write_str("işlev"),
            Self::Variable(index) | Self::Generic(index) => {
                if let Ok(index) = u8::try_from(*index)
                    && index < 26
                {
                    return write!(f, "{}", char::from(b'a' + index));
                }
                write!(f, "t{index}")
            }
            Self::Rigid(name) => name.fmt(f),
        }
    }
}

#[derive(Debug, Default)]
pub(super) struct Solver {
    assignments: Vec<Option<Term>>,
    undo: Vec<usize>,
}

#[derive(Clone, Copy)]
pub(super) struct Checkpoint {
    variables: usize,
    assignments: usize,
}

impl Solver {
    pub fn fresh(&mut self) -> Term {
        let index = self.assignments.len();
        self.assignments.push(None);
        Term::Variable(index)
    }

    pub fn checkpoint(&self) -> Checkpoint {
        Checkpoint {
            variables: self.assignments.len(),
            assignments: self.undo.len(),
        }
    }

    pub fn rollback(&mut self, checkpoint: Checkpoint) {
        for index in self.undo.drain(checkpoint.assignments..) {
            self.assignments[index] = None;
        }
        self.assignments.truncate(checkpoint.variables);
    }

    pub fn resolve(&self, term: &Term) -> Term {
        self.root(term).map_children(|child| self.resolve(child))
    }

    fn root<'a>(&'a self, mut term: &'a Term) -> &'a Term {
        while let Term::Variable(index) = term {
            let Some(assigned) = &self.assignments[*index] else {
                break;
            };
            term = assigned;
        }
        term
    }

    pub fn unify(&mut self, left: &Term, right: &Term) -> bool {
        let left = self.root(left).clone();
        let right = self.root(right).clone();
        match (left, right) {
            (Term::Variable(left), Term::Variable(right)) if left == right => true,
            (Term::Variable(index), term) | (term, Term::Variable(index)) => {
                if self.occurs(index, &term) {
                    return false;
                }
                self.assignments[index] = Some(term);
                self.undo.push(index);
                true
            }
            (Term::Arrow(a, b), Term::Arrow(c, d)) => self.unify(&a, &c) && self.unify(&b, &d),
            (Term::Named(a, left), Term::Named(b, right)) => {
                a.matches(&b)
                    && left.len() == right.len()
                    && left.iter().zip(right).all(|(a, b)| self.unify(a, &b))
            }
            (left, right) => left == right,
        }
    }

    fn occurs(&self, id: usize, term: &Term) -> bool {
        match self.root(term) {
            Term::Variable(index) => id == *index,
            Term::Named(_, arguments) => arguments.iter().any(|argument| self.occurs(id, argument)),
            Term::Arrow(left, right) => self.occurs(id, left) || self.occurs(id, right),
            _ => false,
        }
    }

    pub fn generalize(&self, ty: &Term) -> Term {
        self.freshen(ty, &mut HashMap::new())
    }

    fn freshen(&self, ty: &Term, variables: &mut HashMap<usize, usize>) -> Term {
        match self.root(ty) {
            Term::Variable(index) => {
                let next = variables.len();
                Term::Generic(*variables.entry(*index).or_insert(next))
            }
            ty => ty.map_children(|child| self.freshen(child, variables)),
        }
    }

    pub fn instantiate(&mut self, ty: &Term) -> Term {
        self.replace_generics(ty, &mut HashMap::new())
    }

    fn replace_generics(&mut self, ty: &Term, variables: &mut HashMap<usize, Term>) -> Term {
        match ty {
            Term::Generic(index) => variables
                .entry(*index)
                .or_insert_with(|| self.fresh())
                .clone(),
            ty => ty.map_children(|child| self.replace_generics(child, variables)),
        }
    }

    pub fn declaration(
        &mut self,
        ty: &Type,
        variables: &mut HashMap<Identifier, Term>,
        rigid: bool,
    ) -> Term {
        match &ty.kind {
            TypeKind::Primitive(primitive) => Term::Primitive(*primitive),
            TypeKind::Named(name) => Term::Named(name.clone(), Vec::new()),
            TypeKind::Variable(name) => {
                if rigid {
                    Term::Rigid(name.clone())
                } else {
                    variables
                        .entry(name.clone())
                        .or_insert_with(|| self.fresh())
                        .clone()
                }
            }
            TypeKind::Rigid(name) => Term::Rigid(name.clone()),
            TypeKind::Function(domain, result) => {
                let domain = self.declaration(domain, variables, rigid);
                let result = self.declaration(result, variables, rigid);
                Term::arrow(domain, result)
            }
            TypeKind::Application(head, arguments) => {
                let name = match &head.kind {
                    TypeKind::Named(name) | TypeKind::Variable(name) => name.clone(),
                    _ => return self.declaration(head, variables, rigid),
                };
                Term::Named(
                    name,
                    arguments
                        .iter()
                        .map(|argument| self.declaration(argument, variables, rigid))
                        .collect(),
                )
            }
        }
    }
}
