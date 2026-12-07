//! Small-step evaluation used by the REPL's reduction view.
use crate::ast::Annotation;
use crate::names::{NameResolver, copula_root, infinitive_root};
use crate::render::Renderer;

use super::*;

#[derive(Clone)]
struct Tree {
    annotation: Annotation,
    kind: TreeKind,
}

#[derive(Clone)]
enum TreeKind {
    Value(RcValue),
    Reference(Expression),
    Apply(Box<Tree>, Vec<Tree>),
    Bind(Identifier, Box<Tree>),
    Sequence(Box<Tree>, Box<Tree>),
    Match(Box<Tree>, Vec<(Pattern, Tree)>),
}

struct Reduction {
    path: Vec<usize>,
    result: Tree,
}

impl<I: BufRead, O: Write> Runtime<I, O> {
    pub fn trace(
        &mut self,
        expression: &Expression,
        names: &mut NameResolver<'_>,
    ) -> Result<Vec<String>> {
        let renderer = &mut Renderer::for_trace(names);
        let mut current = Tree::from_expression(expression, &Environment::new());
        current.annotation.case = Case::Nominative;
        let mut lines = Vec::new();
        let mut first = true;
        while let Some(reduction) = self.reduce(&current)? {
            if !first || !reduction.path.is_empty() {
                let (rendered, focus) = current.render(
                    renderer,
                    Some(&reduction.path),
                    true,
                    current.annotation.case,
                );
                let mut block = format!("⇝ {rendered}");
                if !reduction.path.is_empty()
                    && let Some(mut selected) = focus
                {
                    if rendered[selected.clone()].starts_with('(')
                        && rendered[selected.clone()].ends_with(')')
                    {
                        selected.start += 1;
                        selected.end -= 1;
                    }
                    let column = rendered[..selected.start].chars().count() + 2;
                    let width = rendered[selected].chars().count();
                    let replacement = reduction.result.render_as(renderer, Case::Nominative, true);
                    let margin = width.saturating_sub(replacement.chars().count());
                    let hint_column = column + if margin > 2 { margin / 2 } else { 0 };
                    if width >= 3 {
                        block.push_str(&format!(
                            "\n{}└{}┘",
                            " ".repeat(column),
                            "─".repeat(width - 2)
                        ));
                    }
                    block.push_str(&format!("\n{}{replacement}", " ".repeat(hint_column)));
                }
                lines.push(block);
            }
            current.replace(&reduction.path, reduction.result);
            current = current.consume_evaluated_binding();
            first = false;
        }
        let last = format!("⇝ {}", current.render_as(renderer, Case::Nominative, true));
        if lines.last() != Some(&last) {
            lines.push(last);
        }
        Ok(lines)
    }

    fn reduce(&mut self, tree: &Tree) -> Result<Option<Reduction>> {
        let annotation = tree.annotation;
        let span = annotation.span;
        let reduced = match &tree.kind {
            TreeKind::Value(_) => return Ok(None),
            TreeKind::Reference(expression) => {
                let ExpressionKind::Reference { identifier, .. } = &expression.kind else {
                    unreachable!()
                };
                let value = self.resolve_reference(expression, &Environment::new())?;
                match value.as_ref() {
                    Value::Function(function)
                        if function.evaluates_bare(annotation.case, identifier) =>
                    {
                        let flow =
                            select_call(function, ArgumentBuffer::Empty, function.name(), span)?;
                        self.expand(flow, annotation)?
                    }
                    _ => Tree::value(value, annotation),
                }
            }
            TreeKind::Apply(function, arguments) => {
                let callee = match &function.kind {
                    TreeKind::Reference(expression) => {
                        self.resolve_reference(expression, &Environment::new())?
                    }
                    TreeKind::Value(value) => Rc::clone(value),
                    _ => return Ok(self.reduce(function)?.map(|step| step.nested(0))),
                };
                let Value::Function(closure) = callee.as_ref() else {
                    return Err(EvalError {
                        span,
                        kind: EvalErrorKind::ExpectedFunction,
                    });
                };
                let mut supplied = Vec::new();
                for (index, argument) in arguments.iter().enumerate() {
                    let value = match &argument.kind {
                        TreeKind::Value(value) => Rc::clone(value),
                        TreeKind::Reference(expression) => {
                            let ExpressionKind::Reference { identifier, .. } = &expression.kind
                            else {
                                unreachable!()
                            };
                            let reference =
                                self.resolve_reference(expression, &Environment::new())?;
                            if let Value::Function(closure) = reference.as_ref()
                                && closure.evaluates_bare(argument.annotation.case, identifier)
                            {
                                if !closure.options.iter().any(|def| {
                                    matches!(def.implementation, Implementation::Constructor(_))
                                }) {
                                    return Ok(self
                                        .reduce(argument)?
                                        .map(|step| step.nested(index + 1)));
                                }
                                let flow = select_call(
                                    closure,
                                    ArgumentBuffer::Empty,
                                    closure.name(),
                                    argument.annotation.span,
                                )?;
                                self.force(flow)?
                            } else {
                                reference
                            }
                        }
                        _ => return Ok(self.reduce(argument)?.map(|step| step.nested(index + 1))),
                    };
                    supplied.push(Argument {
                        value,
                        cases: match &argument.kind {
                            TreeKind::Reference(expression) => {
                                ArgumentCases::from_expression(expression)
                            }
                            _ => ArgumentCases::new(argument.annotation.case),
                        },
                        flexible: true,
                    });
                }
                let flow = select_call(
                    closure,
                    ArgumentBuffer::Heap(supplied),
                    closure.name(),
                    span,
                )?;
                self.expand(flow, annotation)?
            }
            TreeKind::Bind(_, value) => return Ok(self.reduce(value)?.map(|step| step.nested(0))),
            TreeKind::Sequence(first, second) => {
                if matches!(first.kind, TreeKind::Value(_)) {
                    let mut next = (**second).clone();
                    next.annotation.case = annotation.case;
                    next
                } else {
                    return Ok(self.reduce(first)?.map(|step| step.nested(0)));
                }
            }
            TreeKind::Match(subject, clauses) => {
                let TreeKind::Value(subject) = &subject.kind else {
                    return Ok(self.reduce(subject)?.map(|step| step.nested(0)));
                };
                let mut selected = None;
                for (pattern, body) in clauses {
                    let mut bindings = Environment::new();
                    if match_pattern(pattern, subject, &mut bindings) {
                        let mut next = body.clone().substitute(&bindings);
                        next.annotation.case = annotation.case;
                        selected = Some(next);
                        break;
                    }
                }
                selected.ok_or(EvalError {
                    span,
                    kind: EvalErrorKind::NoMatchingClause,
                })?
            }
        };
        Ok(Some(Reduction {
            path: Vec::new(),
            result: reduced,
        }))
    }

    fn expand(&mut self, flow: Flow, annotation: Annotation) -> Result<Tree> {
        let call = match flow {
            Flow::Value(value) => return Ok(Tree::value(value, annotation)),
            Flow::TailCall(call) => call,
        };
        let Implementation::User {
            parameters,
            clauses,
            ..
        } = &call.function.implementation
        else {
            return self
                .invoke(call)
                .map(|value| Tree::value(value, annotation));
        };
        let mut context = call.bindings(parameters);
        let mut selected = clauses.first().map(|clause| &clause.body);
        if let Some(Expression {
            kind: ExpressionKind::Match { scrutinee, clauses },
            ..
        }) = selected
            && matches!(scrutinee.kind, ExpressionKind::Reference { .. })
            && let Some(subject) = reference_names(scrutinee)
                .iter()
                .find_map(|name| context.get(name))
            && let Some((body, bindings)) = select_clause(
                clauses.iter().map(|clause| (&clause.pattern, &clause.body)),
                Some(subject),
                &context,
            )
        {
            if let Cow::Owned(bindings) = bindings {
                context = bindings;
            }
            selected = Some(body);
        }
        let selected = selected.ok_or(EvalError {
            span: annotation.span,
            kind: EvalErrorKind::NoMatchingClause,
        })?;
        let mut tree = Tree::from_expression(selected, &context);
        tree.annotation.case = annotation.case;
        Ok(tree)
    }
}

impl Reduction {
    fn nested(mut self, child: usize) -> Self {
        self.path.insert(0, child);
        self
    }
}

impl Tree {
    fn value(value: RcValue, annotation: Annotation) -> Self {
        Self {
            annotation,
            kind: TreeKind::Value(value),
        }
    }

    fn from_expression(expression: &Expression, environment: &Environment) -> Self {
        let annotation = expression.annotation;
        let child = |expression| Self::from_expression(expression, environment);
        let kind = match &expression.kind {
            ExpressionKind::Literal(value) => TreeKind::Value(literal_value(value.clone())),
            ExpressionKind::Reference { .. } => {
                if let Some(value) = reference_names(expression)
                    .iter()
                    .find_map(|name| environment.get(name))
                {
                    TreeKind::Value(Rc::clone(value))
                } else {
                    TreeKind::Reference(expression.clone())
                }
            }
            ExpressionKind::Apply {
                function,
                arguments,
            } => TreeKind::Apply(
                Box::new(child(function)),
                arguments.iter().map(&child).collect(),
            ),
            ExpressionKind::List(items) => {
                let items = items.iter().map(&child).collect::<Vec<_>>();
                if let Some(values) = items
                    .iter()
                    .map(|item| match &item.kind {
                        TreeKind::Value(value) => Some(Rc::clone(value)),
                        _ => None,
                    })
                    .collect::<Option<Vec<_>>>()
                {
                    return Self::value(list(values), annotation);
                }
                let constructor = Identifier::simple("eki");
                let cons = child(&Expression {
                    annotation: Annotation {
                        case: Case::Possessive,
                        ..annotation
                    },
                    kind: ExpressionKind::Reference {
                        identifier: constructor.clone(),
                        candidates: vec![(constructor, Case::Possessive)],
                    },
                });
                return items.into_iter().rev().fold(
                    Self::value(constructed("boş", "liste", Vec::new()), annotation),
                    |mut tail, mut head| {
                        tail.annotation.case = Case::Dative;
                        head.annotation.case = Case::Genitive;
                        Self {
                            annotation,
                            kind: TreeKind::Apply(Box::new(cons.clone()), vec![head, tail]),
                        }
                    },
                );
            }
            ExpressionKind::Ascribe(_, value) => return child(value),
            ExpressionKind::Bind { name, value } => {
                TreeKind::Bind(name.identifier.clone(), Box::new(child(value)))
            }
            ExpressionKind::Sequence(left, right) => {
                TreeKind::Sequence(Box::new(child(left)), Box::new(child(right)))
            }
            ExpressionKind::Match { scrutinee, clauses } => TreeKind::Match(
                Box::new(child(scrutinee)),
                clauses
                    .iter()
                    .map(|clause| (clause.pattern.clone(), child(&clause.body)))
                    .collect(),
            ),
        };
        Self { annotation, kind }
    }

    fn substitute(mut self, environment: &Environment) -> Self {
        match &mut self.kind {
            TreeKind::Reference(expression) => {
                return Self::from_expression(expression, environment);
            }
            TreeKind::Apply(function, arguments) => {
                **function = function.as_ref().clone().substitute(environment);
                for argument in arguments {
                    *argument = argument.clone().substitute(environment);
                }
            }
            TreeKind::Bind(_, value) => **value = value.as_ref().clone().substitute(environment),
            TreeKind::Sequence(left, right) => {
                **left = left.as_ref().clone().substitute(environment);
                let mut scope = environment.clone();
                if let TreeKind::Bind(name, _) = &left.kind {
                    scope.remove(name);
                }
                **right = right.as_ref().clone().substitute(&scope);
            }
            TreeKind::Match(subject, clauses) => {
                **subject = subject.as_ref().clone().substitute(environment);
                for (pattern, body) in clauses {
                    let mut scope = environment.clone();
                    hide_pattern_binders(pattern, &mut scope);
                    *body = body.clone().substitute(&scope);
                }
            }
            TreeKind::Value(_) => (),
        }
        self
    }

    fn consume_evaluated_binding(mut self) -> Self {
        if let TreeKind::Sequence(left, right) = &mut self.kind {
            let next = match &left.kind {
                TreeKind::Bind(name, value) => match &value.kind {
                    TreeKind::Value(value) => Some(
                        right
                            .as_ref()
                            .clone()
                            .substitute(&Environment::from([(name.clone(), Rc::clone(value))])),
                    ),
                    _ => None,
                },
                TreeKind::Value(_) => Some(right.as_ref().clone()),
                _ => None,
            };
            if let Some(mut next) = next {
                next.annotation.case = self.annotation.case;
                return next.consume_evaluated_binding();
            }
        }
        self
    }

    fn replace(&mut self, path: &[usize], value: Self) {
        let Some((&node, rest)) = path.split_first() else {
            *self = value;
            return;
        };
        let child = match &mut self.kind {
            TreeKind::Apply(function, _) if node == 0 => function.as_mut(),
            TreeKind::Apply(_, arguments) => &mut arguments[node - 1],
            TreeKind::Sequence(first, _) | TreeKind::Bind(_, first) | TreeKind::Match(first, _)
                if node == 0 =>
            {
                first.as_mut()
            }
            TreeKind::Sequence(_, second) => second.as_mut(),
            _ => unreachable!("reduction path refers to an evaluated child"),
        };
        child.replace(rest, value);
    }

    fn render_as(&self, renderer: &mut Renderer<'_, '_>, case: Case, top: bool) -> String {
        self.render(renderer, None, top, case).0
    }

    fn render(
        &self,
        renderer: &mut Renderer<'_, '_>,
        focus: Option<&[usize]>,
        top: bool,
        case: Case,
    ) -> (String, Option<std::ops::Range<usize>>) {
        let mut output = String::new();
        let mut selected = None;
        let target = focus.and_then(<[usize]>::split_first);
        let add = |output: &mut String,
                   selected: &mut Option<std::ops::Range<usize>>,
                   renderer: &mut Renderer<'_, '_>,
                   tree: &Tree,
                   index: usize,
                   top: bool| {
            let path = target
                .filter(|&(&child, _)| child == index)
                .map(|(_, rest)| rest);
            let (rendered, highlight) = tree.render(renderer, path, top, tree.annotation.case);
            if let Some(highlight) = highlight {
                *selected = Some(highlight.start + output.len()..highlight.end + output.len());
            }
            output.push_str(&rendered);
        };
        match &self.kind {
            TreeKind::Value(value) => output.push_str(&renderer.render_value(value, case, top)),
            TreeKind::Reference(expression) => {
                let ExpressionKind::Reference { identifier, .. } = &expression.kind else {
                    unreachable!()
                };
                let mut name = identifier.clone();
                if let Some(base) = copula_root(&name.name) {
                    name = name.with_name(base.trim_end_matches('\''));
                }
                if let Some(base) = infinitive_root(&name) {
                    name = base;
                }
                output.push_str(&name.to_string());
            }
            TreeKind::Apply(function, args) => {
                if !top {
                    output.push('(');
                }
                for (index, arg) in args.iter().enumerate() {
                    if matches!(arg.kind, TreeKind::Value(_))
                        && arg.annotation.case == Case::Possessive
                        && function.is_verb()
                    {
                        output.push_str(&arg.render_as(renderer, Case::Accusative, false));
                    } else {
                        add(&mut output, &mut selected, renderer, arg, index + 1, false);
                    }
                    output.push(' ');
                }
                if !top
                    && case != function.annotation.case
                    && let TreeKind::Reference(Expression {
                        kind: ExpressionKind::Reference { identifier, .. },
                        ..
                    }) = &function.kind
                {
                    output.push_str(&renderer.change_case(
                        identifier,
                        function.annotation.case,
                        case,
                    ));
                } else {
                    add(&mut output, &mut selected, renderer, function, 0, true);
                }
                if !top {
                    output.push(')');
                }
            }
            TreeKind::Bind(name, value) => {
                output.push_str(&format!("{name} için "));
                add(&mut output, &mut selected, renderer, value, 0, true);
            }
            TreeKind::Sequence(left, right) => {
                add(&mut output, &mut selected, renderer, left, 0, true);
                output.push_str(", ");
                add(&mut output, &mut selected, renderer, right, 1, true);
            }
            TreeKind::Match(subject, clauses) => {
                if !top {
                    output.push('(');
                }
                for (index, (pattern, body)) in clauses.iter().enumerate() {
                    if index == 0 {
                        if let TreeKind::Value(value) = &subject.kind {
                            output.push_str(&renderer.render_value(value, Case::Nominative, false));
                        } else {
                            add(&mut output, &mut selected, renderer, subject, 0, false);
                        }
                        output.push(' ');
                    } else {
                        output.push_str("; ");
                    }
                    output.push_str(&pattern_text(pattern, renderer, true));
                    output.push_str(", ");
                    if !top && index + 1 == clauses.len() {
                        let text = body.render_as(renderer, case, false);
                        let inner = text
                            .strip_prefix('(')
                            .and_then(|text| text.strip_suffix(')'));
                        output.push_str(inner.unwrap_or(&text));
                    } else {
                        output.push_str(&body.render_as(renderer, body.annotation.case, true));
                    }
                }
                if !top {
                    output.push(')');
                }
            }
        }
        if focus.is_some_and(<[usize]>::is_empty) {
            selected = Some(0..output.len());
        }
        (output, selected)
    }

    fn is_verb(&self) -> bool {
        let TreeKind::Reference(Expression {
            kind: ExpressionKind::Reference { identifier, .. },
            ..
        }) = &self.kind
        else {
            return false;
        };
        infinitive_stem(&identifier.name).is_some()
            || crate::names::converb_suffix(&identifier.name).is_some()
            || ["maktır", "maktir", "mektir", "mektır"]
                .iter()
                .any(|suffix| identifier.name.ends_with(suffix))
    }
}

fn hide_pattern_binders(pattern: &Pattern, environment: &mut Environment) {
    match &pattern.kind {
        PatternKind::Variable(name) => {
            environment.remove(name);
        }
        PatternKind::Constructor(_, fields) | PatternKind::List(fields) => {
            for field in fields {
                hide_pattern_binders(field, environment);
            }
        }
        _ => (),
    }
}

fn pattern_text(pattern: &Pattern, renderer: &mut Renderer<'_, '_>, conditional: bool) -> String {
    let case = if conditional {
        Case::Conditional
    } else {
        pattern.annotation.case
    };
    match &pattern.kind {
        PatternKind::Wildcard => "değilse".into(),
        PatternKind::Variable(name) => renderer.inflect_name(name, case),
        PatternKind::Literal(value) => renderer.render_literal(value, case),
        PatternKind::Constructor(name, fields) => {
            let mut words = fields
                .iter()
                .map(|field| pattern_text(field, renderer, false))
                .collect::<Vec<_>>();
            words.push(renderer.inflect_name(name, case));
            words.join(" ")
        }
        PatternKind::List(items) => format!(
            "[{}]",
            items
                .iter()
                .map(|item| pattern_text(item, renderer, false))
                .collect::<Vec<_>>()
                .join(", ")
        ),
    }
}
