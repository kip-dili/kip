//! Runtime expressions with references resolved against their lexical scope.

use std::collections::HashMap;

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
    Bind,
    Sequence {
        first: Box<Executable>,
        slot: Option<usize>,
        second: Box<Executable>,
    },
    Match(Box<Executable>, Vec<ExecutableClause>),
    Ascribe(Box<Executable>),
}

#[derive(Debug)]
pub(super) struct ExecutableClause {
    pub(super) pattern: Pattern,
    pub(super) bindings: Vec<(Identifier, usize)>,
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
    Local(usize),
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

pub(super) fn expression(expression: &Expression) -> (Executable, usize) {
    let mut compiler = Compiler {
        next_global: None,
        next_local: 0,
    };
    let expression = compiler.expression(expression, &HashMap::new());
    (expression, compiler.next_local)
}

pub(super) fn clauses(
    clauses: &[Clause],
    parameters: &[Parameter],
    next_global: &mut usize,
) -> (Vec<ExecutableClause>, usize) {
    let locals = parameters
        .iter()
        .enumerate()
        .map(|(slot, parameter)| (&parameter.name.identifier, slot))
        .collect();
    let mut compiler = Compiler {
        next_global: Some(next_global),
        next_local: parameters.len(),
    };
    let compiled = clauses
        .iter()
        .map(|clause| compiler.clause(clause, &locals))
        .collect();
    (compiled, compiler.next_local)
}

type Scope<'a> = HashMap<&'a Identifier, usize>;

struct Compiler<'a> {
    next_global: Option<&'a mut usize>,
    next_local: usize,
}

impl Compiler<'_> {
    fn clause<'a>(&mut self, clause: &'a Clause, locals: &Scope<'a>) -> ExecutableClause {
        let mut locals = locals.clone();
        let mut bindings = Vec::new();
        self.bind_pattern(&clause.pattern, &mut locals, &mut bindings);
        ExecutableClause {
            pattern: clause.pattern.clone(),
            bindings,
            body: self.expression(&clause.body, &locals),
        }
    }

    fn expression<'a>(&mut self, expression: &'a Expression, locals: &Scope<'a>) -> Executable {
        let kind = match &expression.kind {
            ExpressionKind::Reference { identifier, .. } => {
                let names = reference_names(expression);
                let binding = match names.iter().find_map(|name| locals.get(name)) {
                    Some(&slot) => Binding::Local(slot),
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
            ExpressionKind::Bind { .. } => Kind::Bind,
            ExpressionKind::Sequence(first, second) => {
                let (first, slot, second) =
                    if let ExpressionKind::Bind { name, value } = &first.kind {
                        let first = self.expression(value, locals);
                        let mut locals = locals.clone();
                        let slot = self.allocate(&mut locals, &name.identifier);
                        (first, Some(slot), self.expression(second, &locals))
                    } else {
                        (
                            self.expression(first, locals),
                            None,
                            self.expression(second, locals),
                        )
                    };
                Kind::Sequence {
                    first: Box::new(first),
                    slot,
                    second: Box::new(second),
                }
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
        locals: &Scope<'a>,
    ) -> Vec<Executable> {
        expressions
            .iter()
            .map(|expression| self.expression(expression, locals))
            .collect()
    }

    fn allocate<'a>(&mut self, locals: &mut Scope<'a>, name: &'a Identifier) -> usize {
        // Separate slots let nested scopes shadow a name without restoring its value.
        let slot = self.next_local;
        self.next_local += 1;
        locals.insert(name, slot);
        slot
    }

    fn bind_pattern<'a>(
        &mut self,
        pattern: &'a Pattern,
        locals: &mut Scope<'a>,
        bindings: &mut Vec<(Identifier, usize)>,
    ) {
        match &pattern.kind {
            PatternKind::Variable(name) => {
                if !bindings.iter().any(|(bound, _)| bound == name) {
                    let slot = self.allocate(locals, name);
                    bindings.push((name.clone(), slot));
                }
            }
            PatternKind::Constructor(_, patterns) | PatternKind::List(patterns) => {
                for pattern in patterns {
                    self.bind_pattern(pattern, locals, bindings);
                }
            }
            PatternKind::Literal(_) | PatternKind::Wildcard => {}
        }
    }
}
