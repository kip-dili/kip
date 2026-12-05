//! Runtime expressions with references resolved against their lexical scope.

use std::collections::HashSet;

use crate::ast::{
    Annotation, Case, Clause, Expression, ExpressionKind, Identifier, Literal, Parameter, Pattern,
    PatternKind,
};
use crate::names::reference_names;

#[derive(Debug)]
pub(super) struct Executable {
    pub(super) annotation: Annotation,
    pub(super) kind: Kind,
}

#[derive(Debug)]
pub(super) enum Kind {
    Reference(Reference),
    Apply(Box<Executable>, Vec<Executable>),
    Literal(Literal),
    List(Vec<Executable>),
    Bind(Identifier, Box<Executable>),
    Sequence(Box<Executable>, Box<Executable>),
    Match(Box<Executable>, Vec<ExecutableClause>),
    Ascribe(Box<Executable>),
}

#[derive(Debug)]
pub(super) struct ExecutableClause {
    pub(super) pattern: Pattern,
    pub(super) body: Executable,
}

#[derive(Debug)]
pub(super) struct Reference {
    pub(super) identifier: Identifier,
    pub(super) binding: Binding,
    cases: Vec<Case>,
}

#[derive(Debug)]
pub(super) enum Binding {
    Local(Identifier),
    Global {
        names: Vec<Identifier>,
        slot: Option<usize>,
    },
}

impl Executable {
    pub(super) fn grammatical_cases(&self) -> Vec<Case> {
        match &self.kind {
            Kind::Reference(reference) => reference.cases.clone(),
            _ if self.annotation.case == Case::Possessive => {
                vec![Case::Possessive, Case::Nominative]
            }
            _ => vec![self.annotation.case],
        }
    }
}

pub(super) fn expression(expression: &Expression) -> Executable {
    Compiler { next_global: None }.expression(expression, &HashSet::new())
}

pub(super) fn clauses(
    clauses: &[Clause],
    parameters: &[Parameter],
    next_global: &mut usize,
) -> Vec<ExecutableClause> {
    let locals = parameters
        .iter()
        .map(|parameter| &parameter.name.identifier)
        .collect();
    let mut compiler = Compiler {
        next_global: Some(next_global),
    };
    clauses
        .iter()
        .map(|clause| compiler.clause(clause, &locals))
        .collect()
}

struct Compiler<'a> {
    next_global: Option<&'a mut usize>,
}

impl Compiler<'_> {
    fn clause<'a>(
        &mut self,
        clause: &'a Clause,
        locals: &HashSet<&'a Identifier>,
    ) -> ExecutableClause {
        let mut locals = locals.clone();
        bind(&clause.pattern, &mut locals);
        ExecutableClause {
            pattern: clause.pattern.clone(),
            body: self.expression(&clause.body, &locals),
        }
    }

    fn expression<'a>(
        &mut self,
        expression: &'a Expression,
        locals: &HashSet<&'a Identifier>,
    ) -> Executable {
        let kind = match &expression.kind {
            ExpressionKind::Reference { identifier, .. } => {
                let names = reference_names(expression);
                let binding = match names.iter().find(|name| locals.contains(name)) {
                    Some(name) => Binding::Local(name.clone()),
                    None => Binding::Global {
                        names,
                        slot: self.next_global.as_deref_mut().map(|next| {
                            let slot = *next;
                            *next += 1;
                            slot
                        }),
                    },
                };
                Kind::Reference(Reference {
                    identifier: identifier.clone(),
                    binding,
                    cases: expression.grammatical_cases(),
                })
            }
            ExpressionKind::Apply {
                function,
                arguments,
            } => Kind::Apply(
                Box::new(self.expression(function, locals)),
                self.expressions(arguments, locals),
            ),
            ExpressionKind::Literal(literal) => Kind::Literal(literal.clone()),
            ExpressionKind::List(items) => Kind::List(self.expressions(items, locals)),
            ExpressionKind::Bind { name, value } => Kind::Bind(
                name.identifier.clone(),
                Box::new(self.expression(value, locals)),
            ),
            ExpressionKind::Sequence(first, second) => {
                let lowered_first = Box::new(self.expression(first, locals));
                let lowered_second = if let ExpressionKind::Bind { name, .. } = &first.kind {
                    let mut locals = locals.clone();
                    locals.insert(&name.identifier);
                    self.expression(second, &locals)
                } else {
                    self.expression(second, locals)
                };
                Kind::Sequence(lowered_first, Box::new(lowered_second))
            }
            ExpressionKind::Match { scrutinee, clauses } => Kind::Match(
                Box::new(self.expression(scrutinee, locals)),
                clauses
                    .iter()
                    .map(|clause| self.clause(clause, locals))
                    .collect(),
            ),
            ExpressionKind::Ascribe(_, value) => {
                Kind::Ascribe(Box::new(self.expression(value, locals)))
            }
        };
        Executable {
            annotation: expression.annotation,
            kind,
        }
    }

    fn expressions<'a>(
        &mut self,
        expressions: &'a [Expression],
        locals: &HashSet<&'a Identifier>,
    ) -> Vec<Executable> {
        expressions
            .iter()
            .map(|expression| self.expression(expression, locals))
            .collect()
    }
}

fn bind<'a>(pattern: &'a Pattern, locals: &mut HashSet<&'a Identifier>) {
    match &pattern.kind {
        PatternKind::Variable(name) => {
            locals.insert(name);
        }
        PatternKind::Constructor(_, patterns) | PatternKind::List(patterns) => {
            for pattern in patterns {
                bind(pattern, locals);
            }
        }
        PatternKind::Literal(_) | PatternKind::Wildcard => {}
    }
}
