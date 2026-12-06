use crate::ast::{Case, Identifier, Literal, Parameter, Type, TypeKind};
use crate::lexer::is_letter;
use crate::morphology::strip_case_tags;
use crate::names::{NameResolver, copula_root};
use crate::runtime::Value;

pub struct Renderer<'a, 'm> {
    names: &'a mut NameResolver<'m>,
    trace: bool,
}

impl<'a, 'm> Renderer<'a, 'm> {
    pub fn new(names: &'a mut NameResolver<'m>) -> Self {
        Self {
            names,
            trace: false,
        }
    }

    pub(crate) fn for_trace(names: &'a mut NameResolver<'m>) -> Self {
        Self { names, trace: true }
    }

    pub fn signature(
        &mut self,
        name: &Identifier,
        arguments: &[Parameter],
        infinitive: bool,
    ) -> String {
        let force_genitive = arguments
            .iter()
            .any(|argument| argument.ty.annotation.case == Case::Locative);
        let mut rendered: Vec<_> = arguments
            .iter()
            .map(|parameter| {
                let original_name = &parameter.name.identifier;
                let normalized;
                let name = if infinitive && parameter.ty.annotation.case == Case::Ablative {
                    normalized = self.names.normalize_possessive(original_name);
                    &normalized
                } else {
                    original_name
                };
                if let TypeKind::Function(domain, result) = &parameter.ty.kind
                    && domain.annotation.case != Case::Genitive
                {
                    let domain = self.type_text(domain, domain.annotation.case, false);
                    let infinitive = self.infinitive(name);
                    let result = self.type_text(result, result.annotation.case, true);
                    let result = result
                        .replace("'si'yle", "'siyle")
                        .replace("'sı'yla", "'sıyla");
                    return format!("({domain} ({infinitive} {result}))");
                }
                let case = if force_genitive {
                    Case::Genitive
                } else {
                    parameter.ty.annotation.case
                };
                let possessive =
                    !name.qualifiers.is_empty() || !matches!(name.name.as_ref(), "bu" | "şu" | "o");
                let ty = self.signature_type(
                    &parameter.ty,
                    case,
                    possessive,
                    parameter.callable_label.as_ref(),
                );
                format!("({name} {ty})")
            })
            .collect();
        let name = if infinitive {
            self.infinitive(name)
        } else if arguments.is_empty() {
            name.to_string()
        } else {
            self.inflect(name, &[Case::Possessive])
        };
        rendered.push(name);
        rendered.join(" ")
    }

    pub fn infinitive(&mut self, name: &Identifier) -> String {
        let base = &name.name;
        let analysis = format!("{base}<V><vn:inf><N>");
        let generated = self.names.generate(&analysis);
        let stem = generated
            .iter()
            .find(|form| form.ends_with("mak") || form.ends_with("mek"));
        if let Some(stem) = stem {
            return name.with_name(stem.as_str()).to_string();
        }
        let ending = if is_front(last_vowel(base)) {
            "mek"
        } else {
            "mak"
        };
        name.with_name(format!("{base}{ending}")).to_string()
    }

    pub fn type_text(&mut self, ty: &Type, case: Case, possessive: bool) -> String {
        let cases = [Case::Possessive, case];
        let cases = if possessive && case != Case::Possessive {
            &cases[..]
        } else {
            &cases[1..]
        };
        match &ty.kind {
            TypeKind::Primitive(primitive) => {
                self.inflect(&Identifier::from_qualified(primitive.spelling()), cases)
            }
            TypeKind::Named(name) | TypeKind::Variable(name) | TypeKind::Rigid(name) => {
                self.inflect(name, cases)
            }
            TypeKind::Application(constructor, parameters) => {
                let mut words = parameters
                    .iter()
                    .map(|parameter| self.type_text(parameter, parameter.annotation.case, false))
                    .collect::<Vec<_>>();
                words.push(self.type_text(constructor, case, true));
                words.join(" ")
            }
            TypeKind::Function(domain, result) => {
                let mut domain = (**domain).clone();
                domain.set_case(Case::Genitive);
                format!(
                    "{} {}",
                    self.type_text(&domain, Case::Genitive, false),
                    self.type_text(result, case, true)
                )
                .replace("'si'yle", "'siyle")
                .replace("'sı'yla", "'sıyla")
            }
        }
    }

    fn signature_type(
        &mut self,
        ty: &Type,
        case: Case,
        possessive: bool,
        label: Option<&Identifier>,
    ) -> String {
        let mut function = ty;
        let mut words = Vec::new();
        while let TypeKind::Function(domain, result) = &function.kind {
            words.push(self.type_text(domain, Case::Genitive, false));
            function = result;
        }
        if words.is_empty() {
            return self.type_text(ty, case, possessive);
        }
        let result = if let Some(label) = label {
            self.inflect(label, &[case])
        } else if let TypeKind::Variable(name) = &function.kind
            && name.qualifiers.is_empty()
            && name.name.chars().count() == 1
            && case == Case::Instrumental
            && words.len() > 1
        {
            format!("{name}{}", suffix(&name.name, case, false))
        } else {
            self.type_text(function, case, true)
        };
        words.push(
            result
                .replace("'si'yle", "'siyle")
                .replace("'sı'yla", "'sıyla"),
        );
        words.join(" ")
    }

    pub fn inflect_name(&mut self, name: &Identifier, case: Case) -> String {
        self.inflect(name, &[case])
    }

    pub(crate) fn change_case(&mut self, surface: &Identifier, from: Case, to: Case) -> String {
        if from == to {
            return surface.to_string();
        }
        let root =
            copula_root(&surface.name).map(|stem| surface.with_name(stem.trim_end_matches('\'')));
        let surface = root.as_ref().unwrap_or(surface);
        let analyses = self.names.analyze(&surface.name);
        if let Some(analysis) = analyses.iter().find(|analysis| {
            analysis.contains("<N>")
                && !analysis.contains("<V>")
                && (from == Case::Nominative || analysis.contains(from.tag()))
        }) {
            let root = crate::names::analysis_root(analysis);
            return self.inflect(&surface.with_name(root), &[Case::Possessive, to]);
        }
        self.inflect(surface, &[to])
    }

    fn inflect(&mut self, name: &Identifier, cases: &[Case]) -> String {
        let tags: String = cases
            .iter()
            .copied()
            .filter(|&case| case != Case::Nominative)
            .map(Case::tag)
            .collect();
        if tags.is_empty() {
            return name.to_string();
        }
        let stem = &name.name;
        let mut forms = self.names.generate(&format!("{stem}<N>{tags}")).to_vec();
        if forms.is_empty() {
            let analyses = self.names.analyze(stem);
            let is_noun = |analysis: &str| analysis.contains("<N>") && !analysis.contains("<V>");
            let noun = analyses.iter().any(|analysis| is_noun(analysis));
            for analysis in analyses
                .iter()
                .filter(|analysis| !noun || is_noun(analysis))
            {
                let tagged = format!("{}{tags}", strip_case_tags(analysis));
                forms.extend_from_slice(&self.names.generate(&tagged));
            }
        }
        let plain = |form: &&String| {
            form.chars()
                .all(|ch| ch == '-' || (is_letter(ch) && ch.is_lowercase()))
        };
        let doubles_consonant = |form: &&String| {
            let Some(ch) = stem.chars().last() else {
                return false;
            };
            is_letter(ch)
                && !"aeıioöuü".contains(ch)
                && form
                    .strip_prefix(stem.as_ref())
                    .is_some_and(|rest| rest.starts_with(ch) && rest.chars().count() > 1)
        };
        let best = forms
            .iter()
            .filter(plain)
            .filter(|form| !doubles_consonant(form))
            .max_by_key(|form| form.chars().count())
            .or_else(|| {
                forms
                    .iter()
                    .filter(plain)
                    .max_by_key(|form| form.chars().count())
            })
            .or_else(|| forms.first());
        let root = best.map_or_else(
            || fallback(stem, cases),
            |form| {
                let mut previous_quote = false;
                form.chars()
                    .filter_map(|ch| {
                        let quote = matches!(ch, '\'' | '´' | '`' | 'ʼ' | '’' | '′');
                        let result = if quote && previous_quote {
                            None
                        } else if quote {
                            Some('\'')
                        } else {
                            Some(ch)
                        };
                        previous_quote = quote;
                        result
                    })
                    .collect()
            },
        );
        name.with_name(root).to_string()
    }

    pub fn value(&mut self, value: &Value) -> String {
        self.render_value(value, Case::Nominative, true)
    }

    pub(crate) fn render_value(&mut self, value: &Value, case: Case, top: bool) -> String {
        let text = self.value_in_case(value, case);
        if top
            && matches!(value, Value::Constructor { fields, .. } if !fields.is_empty())
            && let Some(inner) = text
                .strip_prefix('(')
                .and_then(|text| text.strip_suffix(')'))
        {
            inner.to_owned()
        } else {
            text
        }
    }

    pub(crate) fn render_literal(&mut self, literal: &Literal, case: Case) -> String {
        match literal {
            Literal::String(value) => {
                let literal = format!("{value:?}");
                if case == Case::Nominative {
                    literal
                } else {
                    format!("{literal}'{}", suffix(value, case, false))
                }
            }
            Literal::Character(value) => {
                let literal = format!("{value:?}");
                if case == Case::Nominative {
                    literal
                } else {
                    format!("{literal}'{}", suffix(&value.to_string(), case, false))
                }
            }
            Literal::Integer(value) => self.render_number(value.to_string(), case),
            Literal::Float(value) => self.render_number(crate::runtime::show_float(*value), case),
        }
    }

    fn render_number(&mut self, literal: String, case: Case) -> String {
        match (case, self.trace) {
            (Case::Nominative, _) => literal,
            (_, false) => self.inflect(&Identifier::simple(literal), &[case]),
            (_, true) => {
                let fraction = literal
                    .rsplit_once('.')
                    .map_or(literal.as_str(), |(_, fraction)| fraction);
                format!("{literal}'{}", suffix(number_ending(fraction), case, false))
            }
        }
    }

    fn value_in_case(&mut self, value: &Value, case: Case) -> String {
        match value {
            Value::Literal(literal) => self.render_literal(literal, case),
            Value::Constructor {
                name,
                fields,
                cases,
                ..
            } => {
                if fields.is_empty() {
                    return self.inflect(name, &[case]);
                }
                let mut parts = fields
                    .iter()
                    .enumerate()
                    .map(|(index, field)| {
                        let mut field_case = cases.get(index).copied().unwrap_or_default();
                        if self.trace && name.name.as_ref() == "eki" && index == 1 {
                            field_case = Case::Dative;
                        }
                        self.value_in_case(field, field_case)
                    })
                    .collect::<Vec<_>>();
                let head = if matches!(case, Case::Nominative | Case::Possessive) {
                    name.to_string()
                } else {
                    let root = self.names.normalize_possessive(name);
                    if root == *name {
                        self.inflect(name, &[case])
                    } else {
                        self.inflect(&root, &[Case::Possessive, case])
                    }
                };
                parts.push(head);
                format!("({})", parts.join(" "))
            }
            Value::Function(function) => function.name().to_string(),
            Value::Set(items) => format!(
                "[{}]",
                items
                    .values()
                    .map(|value| self.value(value))
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            Value::Dictionary(items) => {
                format!(
                    "{{{}}}",
                    items
                        .iter()
                        .map(|(key, value)| format!("{} -> {}", self.value(key), self.value(value)))
                        .collect::<Vec<_>>()
                        .join(", ")
                )
            }
        }
    }
}

fn number_ending(decimal: &str) -> &'static str {
    const DIGITS: [&str; 10] = [
        "sıfır", "bir", "iki", "üç", "dört", "beş", "altı", "yedi", "sekiz", "dokuz",
    ];
    const TENS: [&str; 10] = [
        "", "on", "yirmi", "otuz", "kırk", "elli", "altmış", "yetmiş", "seksen", "doksan",
    ];
    const SCALES: [&str; 7] = [
        "",
        "bin",
        "milyon",
        "milyar",
        "trilyon",
        "katrilyon",
        "kentilyon",
    ];
    let Some((zeros, digit)) = decimal
        .bytes()
        .rev()
        .enumerate()
        .find(|(_, byte)| matches!(byte, b'1'..=b'9'))
    else {
        return DIGITS[0];
    };
    let index = (digit - b'0') as usize;
    match zeros {
        0 => DIGITS[index],
        1 => TENS[index],
        2 => "yüz",
        _ => SCALES.get(zeros / 3).copied().unwrap_or("ilyon"),
    }
}

fn last_vowel(word: &str) -> char {
    word.chars()
        .rev()
        .find(|ch| "aeıioöuü".contains(*ch))
        .unwrap_or('e')
}

fn is_front(vowel: char) -> bool {
    "eiöü".contains(vowel)
}

fn suffix(word: &str, case: Case, possessive: bool) -> String {
    let vowel = last_vowel(word);
    let two = if is_front(vowel) { 'e' } else { 'a' };
    let four = match vowel {
        'a' | 'ı' => 'ı',
        'o' | 'u' => 'u',
        'ö' | 'ü' => 'ü',
        _ => 'i',
    };
    let end = word.chars().last().unwrap_or('e');
    let vowel_end = "aeıioöuü".contains(end);
    let consonant = if "fstkçşhp".contains(end) { 't' } else { 'd' };
    let glide = if possessive {
        "n"
    } else if vowel_end {
        "y"
    } else {
        ""
    };
    match case {
        Case::Nominative => String::new(),
        Case::Accusative => format!("{glide}{four}"),
        Case::Dative => format!("{glide}{two}"),
        Case::Locative => format!("{}{consonant}{two}", if possessive { "n" } else { "" }),
        Case::Ablative => format!("{}{consonant}{two}n", if possessive { "n" } else { "" }),
        Case::Genitive => format!("{}{four}n", if vowel_end { "n" } else { "" }),
        Case::Instrumental => format!("{}l{two}", if vowel_end { "y" } else { "" }),
        Case::Conditional => format!("{}s{two}", if vowel_end { "y" } else { "" }),
        Case::Possessive => format!("{}{four}", if vowel_end { "s" } else { "" }),
    }
}

fn fallback(stem: &str, cases: &[Case]) -> String {
    let mut result = stem.to_owned();
    let mut possessive = false;
    let apostrophe = stem.chars().count() == 1 || !stem.chars().all(is_letter);
    for &case in cases {
        if case == Case::Nominative {
            continue;
        }
        let ending = suffix(&result, case, possessive);
        if apostrophe && result == stem {
            result.push('\'');
        }
        result.push_str(&ending);
        possessive = case == Case::Possessive;
    }
    result
}
