use crate::ast::{Constructor, Parameter, Type, TypeKind};
use crate::names::strip_bare_case_suffix;

use super::*;

type Header = (Vec<Parameter>, Name, Option<Type>);

impl<'s> Session<'s, '_, '_> {
    pub(super) fn header(&mut self, mut tokens: &Tokens<'s>) -> Result<Option<Header>> {
        let mut groups = Vec::new();
        while matches!(
            tokens.first().map(|token| &token.kind),
            Some(TokenKind::OpenParen)
        ) {
            let end = group_end(tokens)?;
            groups.push(&tokens[1..end]);
            tokens = &tokens[end + 1..];
        }
        let (name, result) = if tokens.is_empty() {
            let Some(last) = groups.pop() else {
                return Ok(None);
            };
            let Some((name, consumed)) = read_identifier(last) else {
                return Ok(None);
            };
            if consumed == last.len() || name.identifier.name.as_ref() == "değilse" {
                return Ok(None);
            }
            (name, Some(self.parse_type(&last[consumed..])?))
        } else {
            let Ok(name) = whole_identifier(tokens) else {
                return Ok(None);
            };
            let surface = name.identifier.name.as_ref();
            if surface == "değilse"
                || conditional_root(surface).is_some_and(|root| {
                    !groups.is_empty()
                        || self
                            .context
                            .constructors
                            .contains_key(&name.identifier.with_name(root))
                })
                || converb_suffix(surface).is_some()
                    && self
                        .names
                        .analyze(surface)
                        .iter()
                        .any(|item| item.contains("<cv:ip>"))
            {
                return Ok(None);
            }
            (name, None)
        };

        let parameters = groups
            .into_iter()
            .map(|group| self.parameter(group))
            .collect::<Result<_>>()?;
        Ok(Some((parameters, name, result)))
    }

    fn parameter(&mut self, tokens: &Tokens<'s>) -> Result<Parameter> {
        if let Some(open) = first_top_level(tokens, |kind| matches!(kind, TokenKind::OpenParen))
            && open != 0
            && group_end(&tokens[open..])? + open == tokens.len() - 1
            && let Some((mut name, consumed)) = read_identifier(&tokens[open + 1..tokens.len() - 1])
            && let Some(root) = infinitive_root(&name.identifier)
        {
            name.identifier = root;
            let domain = self.parse_type(&tokens[..open])?;
            let result = self.parse_type(&tokens[open + 1 + consumed..tokens.len() - 1])?;
            return Ok(Parameter {
                name,
                ty: arrow(domain, result),
                callable_label: None,
            });
        }
        let (name, consumed) =
            read_identifier(tokens).ok_or_else(|| expected(tokens, "argüman adı"))?;
        let type_tokens = &tokens[consumed..];
        let ty = self.parse_type(type_tokens)?;
        let callable_label = if matches!(ty.kind, TypeKind::Function(..)) {
            last_identifier_start(type_tokens)
                .and_then(|start| whole_identifier(&type_tokens[start..]).ok())
                .filter(|name| !name.identifier.qualifiers.is_empty())
                .and_then(|name| strip_bare_case_suffix(&name.identifier))
                .filter(|(_, case)| *case == Case::Instrumental)
                .map(|(name, _)| self.names.normalize_possessive(&name))
        } else {
            None
        };
        Ok(Parameter {
            name,
            ty,
            callable_label,
        })
    }

    pub(super) fn type_declaration(&mut self, tokens: &Tokens<'s>) -> Result<Statement> {
        let (head, constructors, primitive) = match tokens {
            [
                Token {
                    kind: TokenKind::Word("yerleşik"),
                    ..
                },
                head @ ..,
                Token {
                    kind: TokenKind::Word("olsun"),
                    ..
                },
            ] => (head, &[][..], true),
            [
                head @ ..,
                Token {
                    kind: TokenKind::Word("var"),
                    ..
                },
                Token {
                    kind: TokenKind::Word("olamaz"),
                    ..
                },
            ] => (head, &[][..], false),
            [
                body @ ..,
                Token {
                    kind: TokenKind::Word("olabilir"),
                    ..
                },
            ] => {
                let start = first_top_level(body, |kind| matches!(kind, TokenKind::Word("ya")))
                    .ok_or_else(|| expected(tokens, "yapı"))?;
                (&body[..start], &body[start + 1..], false)
            }
            _ => return Err(expected(tokens, "tip tanımı")),
        };

        let head = if matches!(
            head.first().map(|token| &token.kind),
            Some(TokenKind::OpenParen)
        ) && group_end(head)? == head.len() - 1
        {
            &head[1..head.len() - 1]
        } else {
            head
        };
        let mut parts = names_in(head)?;
        let mut name = parts.pop().ok_or_else(|| expected(head, "tip adı"))?;
        if name.identifier.qualifiers.is_empty() {
            name.identifier = self.names.normalize_possessive(&name.identifier);
        }
        let parameters: Vec<_> = parts
            .into_iter()
            .map(|param| self.type_parameter(param))
            .collect();
        if primitive {
            return Ok(Statement::PrimitiveType { name, parameters });
        }

        let previous = self
            .context
            .types
            .insert(name.identifier.clone(), parameters.len());
        for param in &parameters {
            if let TypeKind::Variable(identifier) = &param.kind {
                self.type_variables.insert(identifier.clone());
            }
        }
        let parsed = self.constructors(constructors);
        if let Some(arity) = previous {
            self.context.types.insert(name.identifier.clone(), arity);
        } else {
            self.context.types.remove(&name.identifier);
        }
        self.type_variables.clear();
        Ok(Statement::Type {
            name,
            parameters,
            constructors: parsed?,
        })
    }

    fn type_parameter(&mut self, mut name: Name) -> Type {
        if let Some((identifier, case)) = explicit_case(&name.identifier) {
            name.identifier = identifier;
            name.annotation.case = case;
        } else if let Some(analysis) = self.names.analyze(&name.identifier.name).first() {
            let root = analysis.split('<').next().unwrap_or_default();
            if root != name.identifier.name.as_ref() && !root.is_empty() {
                name.identifier = name.identifier.with_name(root);
                name.annotation.case = Case::from_analysis(analysis);
            }
        }
        Type {
            annotation: name.annotation,
            kind: TypeKind::Variable(name.identifier),
        }
    }

    fn constructors(&mut self, tokens: &Tokens<'s>) -> Result<Vec<Constructor>> {
        if tokens.is_empty() {
            return Ok(Vec::new());
        }
        let bodies = split_top_level(tokens, |kind| matches!(kind, TokenKind::Word("ya")));
        let last = bodies.len() - 1;
        bodies
            .into_iter()
            .enumerate()
            .map(|(index, body)| {
                let body = match body {
                    [
                        separator @ Token {
                            kind: TokenKind::Word("da"),
                            ..
                        },
                        rest @ ..,
                    ] => {
                        if index == 0 || index != last {
                            return Err(ParseError {
                                span: separator.span,
                                kind: ParseErrorKind::InvalidConstructorSeparator,
                            });
                        }
                        rest
                    }
                    _ => body,
                };
                let field_starts: Vec<_> =
                    top_level(body, |kind| matches!(kind, TokenKind::Word("bir"))).collect();
                if field_starts.is_empty() {
                    return self.constructor_name(body).map(|name| Constructor {
                        name,
                        fields: Vec::new(),
                    });
                }
                if field_starts[0] != 0 {
                    return Err(expected(body, "yapı"));
                }
                let trailing = *field_starts.last().expect("fields is nonempty");
                let name_index = last_identifier_start(&body[trailing + 1..])
                    .map(|position| trailing + 1 + position)
                    .ok_or_else(|| expected(body, "yapı adı"))?;
                let name = self.constructor_name(&body[name_index..])?;
                let fields = field_starts
                    .iter()
                    .copied()
                    .zip(
                        field_starts
                            .iter()
                            .copied()
                            .skip(1)
                            .chain(std::iter::once(name_index)),
                    )
                    .map(|(start, end)| self.parse_type(&body[start + 1..end]))
                    .collect::<Result<_>>()?;
                Ok(Constructor { name, fields })
            })
            .collect()
    }

    fn constructor_name(&mut self, tokens: &Tokens<'s>) -> Result<Name> {
        let mut name = whole_identifier(tokens)?;
        name.annotation.case = self
            .names
            .candidates(&name.identifier, &self.context.names, false)
            .into_iter()
            .next()
            .map_or(Case::Nominative, |(_, case)| case);
        Ok(name)
    }

    pub(super) fn parse_type(&mut self, tokens: &Tokens<'s>) -> Result<Type> {
        let mut parts = Vec::new();
        let mut index = 0;
        while index < tokens.len() {
            if matches!(tokens[index].kind, TokenKind::OpenParen) {
                let end = index + group_end(&tokens[index..])?;
                parts.push(self.parse_type(&tokens[index + 1..end])?);
                index = end + 1;
                continue;
            }
            let (name, consumed) = read_identifier(&tokens[index..])
                .ok_or_else(|| expected(&tokens[index..], "tip adı"))?;
            index += consumed;
            parts.push(self.named_type(name));
        }
        let mut last = parts.pop().ok_or_else(|| expected(tokens, "tip"))?;
        if parts.is_empty() {
            return Ok(last);
        }
        if let Some(combined) = self.modified_type(&parts, &last) {
            return Ok(combined);
        }
        let known_arity = type_name(&last)
            .and_then(|name| self.context.types.get(name))
            .copied();
        if known_arity != Some(parts.len())
            && parts.iter().all(|ty| ty.annotation.case == Case::Genitive)
            && matches!(last.annotation.case, Case::Possessive | Case::Instrumental)
        {
            if matches!(&last.kind, TypeKind::Variable(name) if !name.qualifiers.is_empty())
                && parts.len() >= 3
                && let Some(mut result) = parts.last().cloned()
            {
                result.annotation.case = last.annotation.case;
                last = result;
            }
            return Ok(parts
                .into_iter()
                .rev()
                .fold(last, |result, domain| arrow(domain, result)));
        }
        let annotation = Annotation {
            case: last.annotation.case,
            span: span(tokens),
        };
        Ok(Type {
            annotation,
            kind: TypeKind::Application(Box::new(last), parts),
        })
    }

    pub(super) fn named_type(&mut self, name: Name) -> Type {
        let raw = &name.identifier;
        let known = |name: &Identifier| {
            name.primitive().is_some()
                || self.type_variables.contains(name)
                || self.context.type_parameters.contains(name)
                || self.context.types.contains_key(name)
        };
        let explicit =
            explicit_case(raw).filter(|(name, _)| known(name) || name.name.chars().count() == 1);
        let bare = strip_bare_case_suffix(raw).and_then(|(name, case)| {
            if known(&name) {
                return Some((name, case));
            }
            let base = self.names.normalize_possessive(&name);
            known(&base).then_some((base, case))
        });
        let (ident, mut case) = if known(raw) {
            (raw.clone(), Case::Nominative)
        } else if let Some(explicit) = explicit.or(bare) {
            explicit
        } else {
            let candidates = self.names.candidates(raw, &self.context.names, false);
            let inflected = candidates
                .iter()
                .find(|(name, case)| known(name) && *case != Case::Nominative);
            let candidate = inflected.or_else(|| candidates.iter().find(|(name, _)| known(name)));
            candidate
                .cloned()
                .or_else(|| explicit_case(raw))
                .or_else(|| {
                    let (stem, case) = strip_bare_case_suffix(raw)?;
                    if candidates
                        .iter()
                        .any(|(name, seen)| name == raw && *seen == Case::Nominative)
                        && matches!(case, Case::Accusative | Case::Dative)
                    {
                        return None;
                    }
                    candidates
                        .iter()
                        .find(|(name, seen)| *seen == case && name == &stem)
                        .cloned()
                        .or_else(|| {
                            candidates
                                .iter()
                                .find(|(name, seen)| {
                                    *seen == case && name.name.chars().all(char::is_lowercase)
                                })
                                .cloned()
                        })
                })
                .unwrap_or_else(|| (raw.clone(), Case::Nominative))
        };
        if case == Case::Nominative
            && !known(&ident)
            && let Some((_, hint)) = strip_bare_case_suffix(raw)
            && (hint == Case::Genitive || !raw.qualifiers.is_empty() && hint == Case::Instrumental)
        {
            case = hint;
        }
        let kind = if let Some(primitive) = ident.primitive() {
            TypeKind::Primitive(primitive)
        } else if self.context.types.contains_key(&ident) {
            TypeKind::Named(ident)
        } else if ident.qualifiers.len() == 1 && !self.type_variables.contains(&ident) {
            let head = Identifier::simple(ident.name.clone());
            if self.context.types.get(&head) == Some(&1) {
                let argument = Name {
                    identifier: Identifier::simple(ident.qualifiers[0].clone()),
                    annotation: name.annotation,
                };
                TypeKind::Application(
                    Box::new(Type {
                        annotation: name.annotation,
                        kind: TypeKind::Named(head),
                    }),
                    vec![self.named_type(argument)],
                )
            } else {
                TypeKind::Variable(ident)
            }
        } else {
            TypeKind::Variable(ident)
        };
        Type {
            annotation: Annotation {
                case,
                ..name.annotation
            },
            kind,
        }
    }

    fn modified_type(&mut self, parts: &[Type], last: &Type) -> Option<Type> {
        if parts.len() != 1 {
            return None;
        }
        let modifier = type_name(&parts[0])?;
        let mut identifier = type_name(last)?.clone();
        let mut qualifiers = modifier.qualifiers.clone();
        qualifiers.push(modifier.name.clone());
        qualifiers.append(&mut identifier.qualifiers);
        identifier.qualifiers = qualifiers;
        let annotation = Annotation {
            case: last.annotation.case,
            span: parts[0].annotation.span.cover(last.annotation.span),
        };
        let mut combined = self.named_type(Name {
            identifier,
            annotation,
        });
        if !matches!(combined.kind, TypeKind::Primitive(_) | TypeKind::Named(_)) {
            return None;
        }
        if combined.annotation.case == Case::Nominative {
            combined.annotation.case = last.annotation.case;
        }
        Some(combined)
    }
}

fn type_name(ty: &Type) -> Option<&Identifier> {
    match &ty.kind {
        TypeKind::Named(ident) | TypeKind::Variable(ident) => Some(ident),
        _ => None,
    }
}

fn explicit_case(ident: &Identifier) -> Option<(Identifier, Case)> {
    let (base, suffix) = ident.name.rsplit_once('\'')?;
    for possessive in ["si", "sı", "su", "sü"] {
        if let Some(rest) = suffix.strip_prefix(possessive)
            && (rest.is_empty() || Case::from_explicit_suffix(rest) != Case::Nominative)
        {
            let case = if rest.is_empty() {
                Case::Possessive
            } else {
                Case::from_explicit_suffix(rest)
            };
            return Some((ident.with_name(base), case));
        }
    }
    let case = Case::from_explicit_suffix(suffix);
    (!base.is_empty() && case != Case::Nominative).then(|| (ident.with_name(base), case))
}

fn names_in(mut tokens: &Tokens<'_>) -> Result<Vec<Name>> {
    let mut parts = Vec::new();
    while !tokens.is_empty() {
        let (name, consumed) = read_identifier(tokens).ok_or_else(|| expected(tokens, "isim"))?;
        parts.push(name);
        tokens = &tokens[consumed..];
    }
    Ok(parts)
}

fn arrow(domain: Type, result: Type) -> Type {
    let annotation = Annotation {
        case: result.annotation.case,
        span: domain.annotation.span.cover(result.annotation.span),
    };
    Type {
        annotation,
        kind: TypeKind::Function(Box::new(domain), Box::new(result)),
    }
}
