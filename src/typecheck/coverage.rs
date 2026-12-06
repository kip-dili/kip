use crate::ast::Annotation;

use super::*;

impl<const TRACE: bool> Inference<'_, '_, TRACE> {
    pub(super) fn check_coverage(
        &mut self,
        subject: &Term,
        clauses: &[Clause],
        span: Span,
    ) -> Result<()> {
        if clauses.iter().any(|clause| wildcard(&clause.pattern)) {
            return Ok(());
        }
        let subject = self.solver.resolve(subject);
        let Term::Named(name, _) = &subject else {
            return Ok(());
        };
        if !self.checker.constructors.contains_key(name) {
            return Ok(());
        }
        let matrix = clauses
            .iter()
            .map(|clause| vec![lower_list(&clause.pattern)])
            .collect::<Vec<_>>();
        let witnesses = self.missing_vectors(&[subject], &matrix);
        if witnesses.is_empty() {
            return Ok(());
        }
        let labels = witnesses
            .iter()
            .filter_map(|vector| vector.first())
            .map(|pattern| {
                let mut index = 0;
                format_pattern(pattern, &mut index)
            })
            .collect();
        Err(error(span, TypeErrorKind::Nonexhaustive(labels)))
    }

    fn missing_vectors(&mut self, columns: &[Term], matrix: &[Vec<Pattern>]) -> Vec<Vec<Pattern>> {
        let Some((first, rest)) = columns.split_first() else {
            return if matrix.is_empty() {
                vec![Vec::new()]
            } else {
                Vec::new()
            };
        };
        let constructors = self.constructor_fields(first);
        if matrix.is_empty() {
            if constructors.is_empty() {
                return vec![vec![wild(); columns.len()]];
            }
            return constructors
                .into_iter()
                .map(|(constructor, fields)| {
                    let mut row = vec![ctor(constructor, vec![wild(); fields.len()])];
                    row.extend(std::iter::repeat_n(wild(), rest.len()));
                    row
                })
                .collect();
        }

        let default = matrix
            .iter()
            .filter_map(|row| {
                let (first, rest) = row.split_first()?;
                (wildcard(first) || constructors.is_empty()).then(|| rest.to_vec())
            })
            .collect::<Vec<_>>();
        if constructors.is_empty() || !default.is_empty() {
            return self
                .missing_vectors(rest, &default)
                .into_iter()
                .map(|mut row| {
                    row.insert(0, wild());
                    row
                })
                .collect();
        }

        let mut witnesses = Vec::new();
        for (name, fields) in constructors {
            let mut specialization = Vec::new();
            for row in matrix {
                if let Some((pattern, other_columns)) = row.split_first()
                    && let PatternKind::Constructor(constructor, children) = &pattern.kind
                    && constructor.matches(&name)
                {
                    let mut expanded = children.clone();
                    expanded.extend_from_slice(other_columns);
                    specialization.push(expanded);
                }
            }
            let field_count = fields.len();
            let mut field_columns = fields;
            field_columns.extend_from_slice(rest);
            for mut result in self.missing_vectors(&field_columns, &specialization) {
                let children = result.drain(..field_count).collect();
                result.insert(0, ctor(name.clone(), children));
                witnesses.push(result);
                if witnesses.len() >= 16 {
                    return witnesses;
                }
            }
        }
        witnesses
    }

    fn constructor_fields(&mut self, ty: &Term) -> Vec<(Identifier, Vec<Term>)> {
        let Term::Named(name, _) = self.solver.resolve(ty) else {
            return Vec::new();
        };
        let Some(names) = self.checker.constructors.get(&name) else {
            return Vec::new();
        };
        let mut variants = Vec::new();
        for name in names {
            let Some(signature) = self.checker.signatures[name]
                .iter()
                .find(|item| item.constructor)
            else {
                continue;
            };
            let checkpoint = self.solver.checkpoint();
            let mut result = self.solver.instantiate(&signature.ty);
            let mut fields = Vec::new();
            for _ in &signature.cases {
                let Term::Arrow(domain, image) = result else {
                    unreachable!("constructor has one arrow per field");
                };
                result = *image;
                fields.push(*domain);
            }
            if self.solver.unify(&result, ty) {
                variants.push((
                    name.clone(),
                    fields
                        .iter()
                        .map(|field| self.solver.resolve(field))
                        .collect(),
                ));
            } else {
                self.solver.rollback(checkpoint);
            }
        }
        variants
    }
}

fn wildcard(pattern: &Pattern) -> bool {
    matches!(
        pattern.kind,
        PatternKind::Wildcard | PatternKind::Variable(_)
    )
}

fn wild() -> Pattern {
    Pattern {
        annotation: Annotation::default(),
        kind: PatternKind::Wildcard,
    }
}

fn ctor(name: Identifier, fields: Vec<Pattern>) -> Pattern {
    Pattern {
        annotation: Annotation::default(),
        kind: PatternKind::Constructor(name, fields),
    }
}

fn lower_list(pattern: &Pattern) -> Pattern {
    match &pattern.kind {
        PatternKind::List(items) => items.iter().rev().fold(
            ctor(Identifier::simple("boş"), Vec::new()),
            |tail, item| ctor(Identifier::simple("eki"), vec![lower_list(item), tail]),
        ),
        PatternKind::Constructor(name, children) => {
            ctor(name.clone(), children.iter().map(lower_list).collect())
        }
        _ => pattern.clone(),
    }
}

fn format_pattern(pattern: &Pattern, index: &mut u8) -> String {
    match &pattern.kind {
        PatternKind::Wildcard | PatternKind::Variable(_) => {
            let value = char::from(b'a' + *index % 26);
            *index = index.wrapping_add(1);
            value.to_string()
        }
        PatternKind::Constructor(name, children) => {
            let mut parts: Vec<_> = children
                .iter()
                .map(|child| format_pattern(child, index))
                .collect();
            if name.name.as_ref() == "eki" && parts.len() == 2 {
                if parts[0].len() == 1 {
                    let suffix = if parts[0] == "a" { "'nın" } else { "'nin" };
                    parts[0].push_str(suffix);
                }
                if parts[1] == "boş" {
                    parts[1] = "boşa".into();
                }
            }
            parts.push(name.to_string());
            parts.join(" ")
        }
        _ => String::new(),
    }
}
