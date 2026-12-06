use crate::ast::{ExpressionKind, Parameter};
use crate::names::{select_case, strip_bare_case_suffix};

use super::*;

impl<'s> Session<'s, '_, '_> {
    pub(super) fn function_body(
        &mut self,
        tokens: &Tokens<'s>,
        parameters: &[Parameter],
    ) -> Result<Expression> {
        if let Some(parameter) = parameters.first()
            && let Some(comma) = first_top_level(tokens, |kind| matches!(kind, TokenKind::Comma))
            && looks_like_pattern(&tokens[..comma])
        {
            let atoms = self.atoms(&tokens[..comma], false)?;
            if let Some((head, arguments)) = atoms.split_last() {
                let implicit = self
                    .constructor(head)
                    .and_then(|name| self.context.constructors.get(&name))
                    .is_some_and(|signature| signature.cases.len() == arguments.len())
                    || arguments.is_empty()
                        && matches!(
                            head.kind,
                            ExpressionKind::Literal(_) | ExpressionKind::List(_)
                        );
                if implicit {
                    let subject = Expression {
                        annotation: parameter.name.annotation,
                        kind: ExpressionKind::Reference {
                            identifier: parameter.name.identifier.clone(),
                            candidates: vec![(parameter.name.identifier.clone(), Case::Nominative)],
                        },
                    };
                    return self.parse_match(subject, &atoms, &tokens[comma + 1..]);
                }
            }
        }
        self.expr(tokens)
    }

    pub(super) fn expr(&mut self, tokens: &Tokens<'s>) -> Result<Expression> {
        let comma = first_top_level(tokens, |kind| matches!(kind, TokenKind::Comma));
        let Some(comma) = comma else {
            return self.inline(tokens);
        };
        let head = &tokens[..comma];
        let tail = &tokens[comma + 1..];
        if let Some((binding, name)) = self.dersek(head)? {
            let body = self.scoped([name], |parser| parser.expr(tail))?;
            return Ok(sequence(binding, body));
        }

        if looks_like_pattern(head) {
            let mut atoms = self.atoms(head, false)?;
            if atoms.len() > 1 {
                let scrutinee = atoms.remove(0);
                return self.parse_match(scrutinee, &atoms, tail);
            }
        }

        let first = self.inline(head)?;
        if self.is_converb(&first) {
            let binders = match &first.kind {
                ExpressionKind::Bind { name, .. } => vec![name.identifier.clone()],
                _ => Vec::new(),
            };
            let body = self.scoped(binders, |parser| parser.expr(tail))?;
            return Ok(sequence(first, body));
        }
        if let Some(next) = first_top_level(tail, |kind| matches!(kind, TokenKind::Comma))
            && looks_like_pattern(&tail[..next])
        {
            let pattern = self.atoms(&tail[..next], false)?;
            return self.parse_match(first, &pattern, &tail[next + 1..]);
        }
        Err(expected(&tokens[comma..=comma], "ifade sonu"))
    }

    fn dersek(&mut self, tokens: &Tokens<'s>) -> Result<Option<(Expression, Identifier)>> {
        let [
            left @ ..,
            Token {
                kind: TokenKind::Word("dersek"),
                ..
            },
        ] = tokens
        else {
            return Ok(None);
        };
        let name_index =
            last_identifier_start(left).ok_or_else(|| expected(left, "bağlama adı"))?;
        let mut name = whole_identifier(&left[name_index..])?;
        name.annotation.case = Case::Dative;
        let identifier = name.identifier.clone();
        let value = self.inline(&left[..name_index])?;
        let annotation = Annotation {
            case: value.annotation.case,
            span: span(tokens),
        };
        let binding = Expression {
            annotation,
            kind: ExpressionKind::Bind {
                name,
                value: Box::new(value),
            },
        };
        Ok(Some((binding, identifier)))
    }

    fn inline(&mut self, tokens: &Tokens<'s>) -> Result<Expression> {
        if let Some(index) = first_top_level(tokens, |kind| matches!(kind, TokenKind::Word("için")))
        {
            let name = whole_identifier(&tokens[..index])?;
            let value = self.inline(&tokens[index + 1..])?;
            return Ok(Expression {
                annotation: Annotation {
                    case: value.annotation.case,
                    span: span(tokens),
                },
                kind: ExpressionKind::Bind {
                    name,
                    value: Box::new(value),
                },
            });
        }
        if let Some(index) =
            first_top_level(tokens, |kind| matches!(kind, TokenKind::Word("olarak")))
        {
            let ty = self.parse_type(&tokens[..index])?;
            let value = self.inline(&tokens[index + 1..])?;
            return Ok(Expression {
                annotation: Annotation {
                    case: value.annotation.case,
                    span: span(tokens),
                },
                kind: ExpressionKind::Ascribe(Box::new(ty), Box::new(value)),
            });
        }
        let mut atoms = self.atoms(tokens, true)?;
        if let [value, case_source] = atoms.as_mut_slice()
            && let ExpressionKind::Reference {
                identifier,
                candidates,
            } = &case_source.kind
            && matches!(
                value.kind,
                ExpressionKind::Reference { .. } | ExpressionKind::Literal(_)
            )
        {
            let ty = self.named_type(Name {
                identifier: identifier.clone(),
                annotation: case_source.annotation,
            });
            let is_declared = |name: &Identifier| {
                self.context.functions.contains_key(name)
                    || self.context.constructors.contains_key(name)
            };
            let is_type_annotation = matches!(
                ty.kind,
                crate::ast::TypeKind::Primitive(_) | crate::ast::TypeKind::Named(_)
            ) && !candidates.iter().any(|(name, _)| is_declared(name));
            let is_param_annotation = matches!(&ty.kind, crate::ast::TypeKind::Variable(name)
                if self.context.type_parameters.contains(name)
                    && ty.annotation.case != Case::Nominative
                    && reference_names(value).any(|name| self.context.names.contains(name)))
                && !candidates.iter().any(|(name, _)| {
                    self.context
                        .functions
                        .get(name)
                        .is_some_and(|arities| arities.contains(&1))
                        || self.context.constructors.contains_key(name)
                });
            if is_type_annotation || is_param_annotation {
                value.annotation.case = ty.annotation.case;
                return Ok(atoms.remove(0));
            }
        }
        if atoms.len() >= 3
            && let Some((name, end)) = read_identifier(tokens)
            && self.context.names.contains(&name.identifier)
            && let Some(last) = atoms.last()
            && matches!(&last.kind, ExpressionKind::Reference { identifier, .. }
                if !reference_names(last).any(|name| self.context.functions.contains_key(name))
                    && self.context.types.contains_key(&self.names.normalize_possessive(identifier)))
            && let Ok(ty) = self.parse_type(&tokens[end..])
            && matches!(&ty.kind, crate::ast::TypeKind::Application(head, _)
                if matches!(head.kind, crate::ast::TypeKind::Named(_)))
        {
            let mut value = atoms.remove(0);
            value.annotation.case = ty.annotation.case;
            return Ok(value);
        }
        self.build_application(atoms)
            .ok_or_else(|| expected(tokens, "ifade"))
    }

    fn atoms(&mut self, tokens: &Tokens<'s>, contextual: bool) -> Result<Vec<Expression>> {
        let mut cursor = 0;
        let mut atoms = Vec::new();
        while let Some(token) = tokens.get(cursor) {
            let expression = match &token.kind {
                TokenKind::OpenParen => {
                    let end = cursor + group_end(&tokens[cursor..])?;
                    let inner = &tokens[cursor + 1..end];
                    cursor = end + 1;
                    self.expr(inner)?
                }
                TokenKind::OpenBracket => {
                    let end = cursor + group_end(&tokens[cursor..])?;
                    let contents = &tokens[cursor + 1..end];
                    let TokenKind::CloseBracket(case) = tokens[end].kind else {
                        unreachable!("group_end validated the closing token");
                    };
                    let elements = if contents.is_empty() {
                        Vec::new()
                    } else {
                        split_top_level(contents, |kind| matches!(kind, TokenKind::Comma))
                            .into_iter()
                            .map(|item| self.expr(item))
                            .collect::<Result<_>>()?
                    };
                    let full_span = token.span.cover(tokens[end].span);
                    cursor = end + 1;
                    Expression {
                        annotation: Annotation {
                            case,
                            span: full_span,
                        },
                        kind: ExpressionKind::List(elements),
                    }
                }
                TokenKind::Literal(value, case) => {
                    cursor += 1;
                    Expression {
                        annotation: Annotation {
                            case: *case,
                            span: token.span,
                        },
                        kind: ExpressionKind::Literal(value.clone()),
                    }
                }
                TokenKind::Word(_) => {
                    let (name, consumed) = read_identifier(&tokens[cursor..])
                        .ok_or_else(|| expected(&tokens[cursor..=cursor], "ifade"))?;
                    cursor += consumed;
                    self.reference(name, contextual)?
                }
                _ => return Err(expected(&tokens[cursor..=cursor], "ifade")),
            };
            atoms.push(expression);
        }
        Ok(atoms)
    }

    fn reference(&mut self, mut name: Name, contextual: bool) -> Result<Expression> {
        let raw = &name.identifier;
        let candidates = self.names.candidates(raw, &self.context.names, contextual);
        if candidates.is_empty() && contextual && !self.context.names.contains(raw) {
            let suggestions = self
                .names
                .suggest_inflections(&raw.name)
                .into_iter()
                .take(5)
                .collect::<Vec<_>>();
            if !suggestions.is_empty() || converb_suffix(&raw.name).is_some() {
                return Err(ParseError {
                    span: name.annotation.span,
                    kind: ParseErrorKind::UnrecognizedWord {
                        word: raw.name.to_string(),
                        suggestions,
                    },
                });
            }
        }
        name.annotation.case = if contextual
            && candidates
                .iter()
                .any(|(_, case)| *case == Case::Conditional)
        {
            Case::Conditional
        } else {
            select_case(&candidates, true)
        };
        Ok(Expression {
            annotation: name.annotation,
            kind: ExpressionKind::Reference {
                identifier: name.identifier,
                candidates,
            },
        })
    }

    fn is_converb(&mut self, expression: &Expression) -> bool {
        let mut head = expression;
        while let ExpressionKind::Bind { value, .. }
        | ExpressionKind::Apply {
            function: value, ..
        } = &head.kind
        {
            head = value;
        }
        let Some(name) = head.reference_name() else {
            return false;
        };
        converb_suffix(&name.name).is_some()
            || self
                .names
                .analyze(&name.name)
                .iter()
                .any(|analysis| analysis.contains("<cv:ip>"))
    }

    fn parse_match(
        &mut self,
        scrutinee: Expression,
        first_atoms: &[Expression],
        rest: &Tokens<'s>,
    ) -> Result<Expression> {
        if first_atoms.is_empty() {
            return Err(expected(rest, "örüntü"));
        }
        let first = self.pattern_atoms(first_atoms)?;
        let family = match &first.kind {
            PatternKind::Constructor(name, _) => self
                .context
                .constructors
                .get(name)
                .map(|signature| signature.owner.clone()),
            PatternKind::List(_) => Some(Identifier::simple("liste")),
            _ => None,
        };
        let first_column = self.indentation(first.annotation.span.start);
        let separators = top_level(rest, |kind| {
            matches!(kind, TokenKind::Semicolon | TokenKind::Comma)
        })
        .filter(|&i| {
            clause_separator(rest, i)
                && first_top_level(&rest[i + 1..], |kind| matches!(kind, TokenKind::Comma))
                    .is_some_and(|comma| looks_like_pattern(&rest[i + 1..i + 1 + comma]))
        })
        .collect::<Vec<_>>();
        let outer_column = separators
            .iter()
            .map(|&i| self.indentation(rest[i + 1].span.start))
            .min();
        let mut clauses = Vec::new();
        let mut pattern = first;
        let mut cursor = 0;
        for separator in separators {
            let next = &rest[separator + 1];
            let next_column = self.indentation(next.span.start);
            let first_line = self.source[..first_atoms[0].annotation.span.start].rfind('\n');
            let next_line = self.source[..next.span.start].rfind('\n');
            let body = &rest[cursor..separator];
            let mut body_start = 0;
            let nested_head =
                top_level(body, |kind| matches!(kind, TokenKind::Comma)).any(|comma| {
                    let nested = looks_like_pattern(&body[body_start..comma]);
                    body_start = comma + 1;
                    nested
                });
            if nested_head
                && first_line != next_line
                && (Some(next_column) != outer_column || next_column > first_column)
            {
                continue;
            }
            let head_start = separator + 1;
            let comma =
                first_top_level(&rest[head_start..], |kind| matches!(kind, TokenKind::Comma))
                    .expect("semicolon candidate has a clause body")
                    + head_start;
            let mut atoms = self.atoms(&rest[head_start..comma], false)?;
            if let Some(family) = &family
                && let Some(head) = atoms.last()
                && let Some(name) = self.constructor(head)
                && self
                    .context
                    .constructors
                    .get(&name)
                    .is_some_and(|signature| &signature.owner != family)
                && nested_head
            {
                continue;
            }
            clauses.push(self.clause(pattern, &rest[cursor..separator])?);
            if atoms.len() > 1
                && atoms[0]
                    .reference_name()
                    .is_some_and(|name| Some(name) == scrutinee.reference_name())
            {
                return Err(ParseError {
                    span: atoms.remove(0).annotation.span,
                    kind: ParseErrorKind::RepeatedArgument,
                });
            }
            pattern = self.pattern_atoms(&atoms)?;
            cursor = comma + 1;
        }
        clauses.push(self.clause(pattern, &rest[cursor..])?);
        let end = clauses
            .last()
            .expect("match has a first clause")
            .body
            .annotation
            .span;
        Ok(Expression {
            annotation: Annotation {
                case: scrutinee.annotation.case,
                span: scrutinee.annotation.span.cover(end),
            },
            kind: ExpressionKind::Match {
                scrutinee: Box::new(scrutinee),
                clauses,
            },
        })
    }

    fn indentation(&self, offset: usize) -> usize {
        self.source[..offset]
            .rsplit('\n')
            .next()
            .unwrap_or_default()
            .chars()
            .take_while(|ch| matches!(ch, ' ' | '\t'))
            .count()
    }

    fn clause(&mut self, pattern: Pattern, body: &Tokens<'s>) -> Result<Clause> {
        let mut locals = HashSet::new();
        pattern_binders(&pattern, &mut locals)?;
        let body = self.scoped(locals, |parser| parser.expr(body))?;
        Ok(Clause { pattern, body })
    }

    fn pattern_atoms(&mut self, atoms: &[Expression]) -> Result<Pattern> {
        let Some((head, args)) = atoms.split_last() else {
            return Err(expected(&[], "örüntü"));
        };
        if args.is_empty() {
            return self.pattern(head);
        }
        let annotation = Annotation {
            span: args[0].annotation.span.cover(head.annotation.span),
            ..head.annotation
        };
        if let Some(constructor) = self.constructor(head) {
            let expected = &self.context.constructors[&constructor].cases;
            let args = if args.len() > expected.len() && !expected.is_empty() {
                self.annotated_patterns(args, &expected.clone())?
            } else {
                args.iter()
                    .map(|arg| self.pattern(arg))
                    .collect::<Result<_>>()?
            };
            return Ok(Pattern {
                annotation,
                kind: PatternKind::Constructor(constructor, args),
            });
        }
        Err(ParseError {
            span: annotation.span,
            kind: ParseErrorKind::Expected("yapı örüntüsü"),
        })
    }

    fn annotated_patterns(
        &mut self,
        args: &[Expression],
        expected: &[Case],
    ) -> Result<Vec<Pattern>> {
        let mut output = Vec::new();
        let mut start = 0;
        for (index, &case) in expected.iter().enumerate() {
            let remaining_fields = expected.len() - index - 1;
            let last_allowed = args.len() - remaining_fields - 1;
            let end = if remaining_fields == 0 {
                last_allowed
            } else {
                (start..=last_allowed)
                    .find(|&position| {
                        let arg = &args[position];
                        arg.annotation.case == case
                            || match &arg.kind {
                                ExpressionKind::Reference { candidates, .. } => {
                                    candidates.iter().any(|(_, other)| *other == case)
                                }
                                _ => false,
                            }
                    })
                    .unwrap_or(start)
            };
            let mut binder = self.pattern(&args[start])?;
            if end != start {
                binder.annotation.case = case;
            }
            output.push(binder);
            start = end + 1;
        }
        Ok(output)
    }

    fn pattern(&mut self, expression: &Expression) -> Result<Pattern> {
        let kind = match &expression.kind {
            ExpressionKind::Literal(literal) => PatternKind::Literal(literal.clone()),
            ExpressionKind::List(elements) => PatternKind::List(
                elements
                    .iter()
                    .map(|item| self.pattern(item))
                    .collect::<Result<_>>()?,
            ),
            ExpressionKind::Apply {
                function,
                arguments,
            } => {
                let name = self.constructor(function).ok_or(ParseError {
                    span: function.annotation.span,
                    kind: ParseErrorKind::Expected("yapı örüntüsü"),
                })?;
                let expected = self.context.constructors[&name].cases.len();
                let is_article = |argument: &Expression| {
                    argument.reference_name().is_some_and(|name| {
                        name.qualifiers.is_empty() && name.name.as_ref() == "bir"
                    })
                };
                let has_articles = arguments.len() > expected
                    && arguments
                        .iter()
                        .filter(|argument| !is_article(argument))
                        .count()
                        == expected;
                PatternKind::Constructor(
                    name,
                    arguments
                        .iter()
                        .filter(|argument| !has_articles || !is_article(argument))
                        .map(|arg| self.pattern(arg))
                        .collect::<Result<_>>()?,
                )
            }
            ExpressionKind::Reference {
                identifier,
                candidates,
            } => {
                if identifier.qualifiers.is_empty() && identifier.name.as_ref() == "değilse" {
                    PatternKind::Wildcard
                } else if let Some(name) = self.constructor(expression) {
                    PatternKind::Constructor(name, Vec::new())
                } else {
                    let explicit = identifier
                        .name
                        .split_once('\'')
                        .map(|(base, _)| identifier.with_name(base));
                    let written = strip_bare_case_suffix(identifier);
                    let case = written
                        .as_ref()
                        .map(|(_, case)| *case)
                        .filter(|case| *case == Case::Genitive)
                        .or_else(|| {
                            candidates
                                .iter()
                                .find(|(_, case)| *case != Case::Nominative)
                                .map(|(_, case)| *case)
                        })
                        .unwrap_or(expression.annotation.case);
                    let narrow = |name: &Identifier| {
                        name.name.chars().all(|ch| ch == '\'' || ch.is_lowercase())
                    };
                    let fallback = candidates
                        .iter()
                        .find(|(name, seen)| *seen == case && narrow(name))
                        .map(|(name, _)| name.clone());
                    return Ok(Pattern {
                        annotation: Annotation {
                            case,
                            ..expression.annotation
                        },
                        kind: PatternKind::Variable(
                            explicit.or(fallback).unwrap_or_else(|| identifier.clone()),
                        ),
                    });
                }
            }
            _ => {
                return Err(ParseError {
                    span: expression.annotation.span,
                    kind: ParseErrorKind::Expected("örüntü"),
                });
            }
        };
        Ok(Pattern {
            annotation: expression.annotation,
            kind,
        })
    }

    fn constructor(&mut self, expression: &Expression) -> Option<Identifier> {
        let ExpressionKind::Reference {
            identifier,
            candidates,
        } = &expression.kind
        else {
            return None;
        };
        if self.context.constructors.contains_key(identifier) {
            return Some(identifier.clone());
        }
        let stripped = conditional_root(&identifier.name).map(|root| identifier.with_name(root));
        if stripped
            .as_ref()
            .is_some_and(|name| self.context.constructors.contains_key(name))
        {
            return stripped;
        }
        if let Some(stripped) = &stripped {
            let generated = self.names.generate(&format!("{}<N><p3s>", stripped.name));
            if let Some(name) = generated
                .iter()
                .map(|form| stripped.with_name(form.as_str()))
                .find(|name| self.context.constructors.contains_key(name))
            {
                return Some(name);
            }
        }
        candidates.iter().find_map(|(name, _)| {
            self.context
                .constructors
                .contains_key(name)
                .then(|| name.clone())
        })
    }

    fn build_application(&self, mut items: Vec<Expression>) -> Option<Expression> {
        if items.len() <= 1 {
            return items.pop();
        }
        if let Some(parsed) = self.strict_application(&items) {
            return Some(parsed);
        }
        let head = items.pop()?;
        if items.len() > 1
            && reference_names(&head)
                .any(|name| name.qualifiers.is_empty() && name.name.as_ref() == "yaz")
            && items.last().is_some_and(|item| {
                matches!(
                    item.kind,
                    ExpressionKind::Reference { .. } | ExpressionKind::Apply { .. }
                )
            })
        {
            let argument = self.build_application(items)?;
            items = vec![argument];
        }
        Some(apply(head, items))
    }

    fn strict_application(&self, items: &[Expression]) -> Option<Expression> {
        if items.len() > 64 {
            return None;
        }
        let arities = items
            .iter()
            .map(|item| self.arities(item))
            .collect::<Vec<_>>();
        let mut forest = HashMap::new();
        strict_parses(items, &arities, &mut forest, 0, items.len());
        let mut matches = forest.remove(&(0, items.len())).unwrap_or_default();
        (matches.len() == 1).then(|| matches.pop()).flatten()
    }

    fn arities(&self, expression: &Expression) -> BTreeSet<usize> {
        let mut arities = BTreeSet::new();
        for name in reference_names(expression) {
            arities.extend(
                self.context
                    .functions
                    .get(name)
                    .into_iter()
                    .flatten()
                    .copied(),
            );
            if let Some(signature) = self.context.constructors.get(name) {
                arities.insert(signature.cases.len());
            }
        }
        arities
    }
}

pub(crate) fn clause_separator(tokens: &[Token<'_>], index: usize) -> bool {
    match tokens[index].kind {
        TokenKind::Semicolon => index + 1 < tokens.len(),
        TokenKind::Comma => matches!(
            tokens.get(index + 1).map(|token| &token.kind),
            Some(TokenKind::Word("değilse"))
        ),
        _ => false,
    }
}

pub(crate) fn ends_pattern(kind: &TokenKind<'_>) -> bool {
    match kind {
        TokenKind::Word(word) => conditional_root(word).is_some(),
        TokenKind::Literal(_, Case::Conditional) | TokenKind::CloseBracket(Case::Conditional) => {
            true
        }
        _ => false,
    }
}

pub(crate) fn may_depend_on_indentation(tokens: &[Token<'_>]) -> bool {
    #[derive(Default)]
    struct Scope {
        pattern_commas: usize,
        ends_pattern: bool,
    }

    // parse_match consults line layout when a possible clause separator
    // follows both the outer pattern and the start of a nested match.
    let mut scopes = vec![Scope::default()];
    for (index, token) in tokens.iter().enumerate() {
        let nested = scopes.len() > 1;
        let scope = scopes.last_mut().unwrap();
        if scope.pattern_commas >= 2 && clause_separator(tokens, index) {
            return true;
        }
        match token.kind {
            TokenKind::OpenParen | TokenKind::OpenBracket => scopes.push(Scope::default()),
            TokenKind::CloseParen | TokenKind::CloseBracket(_) if nested => {
                let child = scopes.pop().unwrap();
                scopes.last_mut().unwrap().ends_pattern = ends_pattern(&token.kind)
                    || matches!(token.kind, TokenKind::CloseParen) && child.ends_pattern;
            }
            TokenKind::Comma => {
                scope.pattern_commas += usize::from(scope.ends_pattern);
                scope.ends_pattern = false;
            }
            _ => scope.ends_pattern = ends_pattern(&token.kind),
        }
    }
    false
}

fn looks_like_pattern(tokens: &Tokens<'_>) -> bool {
    if matches!(
        tokens.first().map(|token| &token.kind),
        Some(TokenKind::OpenParen)
    ) && group_end(tokens).is_ok_and(|end| end + 1 == tokens.len())
    {
        return looks_like_pattern(&tokens[1..tokens.len() - 1]);
    }
    tokens.last().is_some_and(|token| ends_pattern(&token.kind))
}

fn pattern_binders(pattern: &Pattern, seen: &mut HashSet<Identifier>) -> Result<()> {
    match &pattern.kind {
        PatternKind::Variable(name) if !seen.insert(name.clone()) => Err(ParseError {
            span: pattern.annotation.span,
            kind: ParseErrorKind::RepeatedPatternBinder(name.clone()),
        }),
        PatternKind::Constructor(_, children) | PatternKind::List(children) => children
            .iter()
            .try_for_each(|child| pattern_binders(child, seen)),
        _ => Ok(()),
    }
}

fn reference_names(expression: &Expression) -> impl Iterator<Item = &Identifier> {
    let (raw, candidates) = match &expression.kind {
        ExpressionKind::Reference {
            identifier,
            candidates,
        } => (Some(identifier), candidates.as_slice()),
        _ => (None, &[][..]),
    };
    raw.into_iter()
        .chain(candidates.iter().map(|(name, _)| name))
}

fn sequence(first: Expression, second: Expression) -> Expression {
    Expression {
        annotation: Annotation {
            span: first.annotation.span.cover(second.annotation.span),
            ..second.annotation
        },
        kind: ExpressionKind::Sequence(Box::new(first), Box::new(second)),
    }
}

fn apply(function: Expression, arguments: Vec<Expression>) -> Expression {
    let annotation = Annotation {
        span: arguments.first().map_or(function.annotation.span, |first| {
            first.annotation.span.cover(function.annotation.span)
        }),
        ..function.annotation
    };
    Expression {
        annotation,
        kind: ExpressionKind::Apply {
            function: Box::new(function),
            arguments,
        },
    }
}

type Forest = HashMap<(usize, usize), Vec<Expression>>;

fn strict_parses(
    items: &[Expression],
    arities: &[BTreeSet<usize>],
    forest: &mut Forest,
    from: usize,
    to: usize,
) {
    if forest.contains_key(&(from, to)) {
        return;
    }
    if to - from == 1 {
        forest.insert((from, to), vec![items[from].clone()]);
        return;
    }
    let mut parses = Vec::new();
    for &arity in &arities[to - 1] {
        if arity > 0 && arity < to - from {
            let mut splits = HashMap::new();
            strict_arguments(items, arities, forest, &mut splits, from, to - 1, arity);
            for arguments in splits.remove(&(from, to - 1, arity)).unwrap_or_default() {
                let parsed = apply(items[to - 1].clone(), arguments);
                if !parses.contains(&parsed) {
                    parses.push(parsed);
                }
                if parses.len() == 2 {
                    forest.insert((from, to), parses);
                    return;
                }
            }
        }
    }
    forest.insert((from, to), parses);
}

type Splits = HashMap<(usize, usize, usize), Vec<Vec<Expression>>>;

fn strict_arguments(
    items: &[Expression],
    arities: &[BTreeSet<usize>],
    forest: &mut Forest,
    splits: &mut Splits,
    from: usize,
    to: usize,
    count: usize,
) {
    let key = (from, to, count);
    if splits.contains_key(&key) {
        return;
    }
    if count == 1 {
        strict_parses(items, arities, forest, from, to);
        splits.insert(
            key,
            forest[&(from, to)]
                .iter()
                .cloned()
                .map(|item| vec![item])
                .collect(),
        );
        return;
    }
    let mut results = Vec::new();
    for cut in from + count - 1..to {
        strict_parses(items, arities, forest, cut, to);
        if forest[&(cut, to)].is_empty() {
            continue;
        }
        strict_arguments(items, arities, forest, splits, from, cut, count - 1);
        for head in &splits[&(from, cut, count - 1)] {
            for tail in &forest[&(cut, to)] {
                let mut args = head.clone();
                args.push(tail.clone());
                results.push(args);
                if results.len() == 2 {
                    splits.insert(key, results);
                    return;
                }
            }
        }
    }
    splits.insert(key, results);
}
