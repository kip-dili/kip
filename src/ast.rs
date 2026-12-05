use std::fmt;
use std::sync::Arc;

#[cfg(kip_frontend)]
use num_bigint::BigInt;

#[cfg(not(kip_frontend))]
use crate::integer::Integer as BigInt;

use crate::source::Span;

#[cfg(kip_frontend)]
use serde::{Deserialize, Serialize};

#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Identifier {
    pub qualifiers: Vec<Arc<str>>,
    pub name: Arc<str>,
}

impl Identifier {
    pub fn simple(name: impl Into<Arc<str>>) -> Self {
        Self {
            qualifiers: Vec::new(),
            name: name.into(),
        }
    }

    pub fn with_name(&self, name: impl Into<Arc<str>>) -> Self {
        Self {
            qualifiers: self.qualifiers.clone(),
            name: name.into(),
        }
    }

    pub(crate) fn from_qualified(word: &str) -> Self {
        let Some((qualifiers, name)) = word.rsplit_once('-') else {
            return Self::simple(word);
        };
        Self {
            qualifiers: qualifiers.split('-').map(Arc::from).collect(),
            name: Arc::from(name),
        }
    }

    pub fn matches(&self, other: &Self) -> bool {
        self.name == other.name
            && (self.qualifiers == other.qualifiers
                || self.qualifiers.is_empty()
                || other.qualifiers.is_empty())
    }

    pub fn primitive(&self) -> Option<PrimitiveType> {
        match (self.qualifiers.as_slice(), self.name.as_ref()) {
            ([], "dizge") => Some(PrimitiveType::String),
            ([], "karakter") => Some(PrimitiveType::Character),
            ([kind], "sayı") if kind.as_ref() == "tam" => Some(PrimitiveType::Integer),
            ([kind], "sayı") if kind.as_ref() == "ondalık" => Some(PrimitiveType::Float),
            _ => None,
        }
    }
}

impl fmt::Display for Identifier {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for qualifier in &self.qualifiers {
            write!(f, "{qualifier}-")?;
        }
        f.write_str(&self.name)
    }
}

#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Case {
    #[default]
    Nominative,
    Accusative,
    Dative,
    Locative,
    Ablative,
    Genitive,
    Instrumental,
    Conditional,
    Possessive,
}

impl Case {
    // Try inflected forms before nominative when an analysis carries several tags.
    pub(crate) const ANALYSIS_ORDER: [Self; 9] = [
        Self::Accusative,
        Self::Dative,
        Self::Locative,
        Self::Ablative,
        Self::Genitive,
        Self::Instrumental,
        Self::Conditional,
        Self::Possessive,
        Self::Nominative,
    ];

    pub(crate) fn tag(self) -> &'static str {
        match self {
            Self::Nominative => "<nom>",
            Self::Accusative => "<acc>",
            Self::Dative => "<dat>",
            Self::Locative => "<loc>",
            Self::Ablative => "<abl>",
            Self::Genitive => "<gen>",
            Self::Instrumental => "<ins>",
            Self::Conditional => "<ise>",
            Self::Possessive => "<p3s>",
        }
    }

    pub fn from_explicit_suffix(suffix: &str) -> Self {
        match suffix.to_lowercase().as_str() {
            "ni" | "nı" | "nu" | "nü" | "yi" | "yı" | "yu" | "yü" | "i" | "ı" | "u" | "ü" => {
                Self::Accusative
            }
            "ne" | "na" | "ye" | "ya" | "e" | "a" => Self::Dative,
            "nde" | "nda" | "nte" | "nta" | "de" | "da" | "te" | "ta" => Self::Locative,
            "nden" | "ndan" | "nten" | "ntan" | "den" | "dan" | "ten" | "tan" => Self::Ablative,
            "in" | "ın" | "un" | "ün" | "nin" | "nın" | "nun" | "nün" => Self::Genitive,
            "le" | "la" | "yle" | "yla" => Self::Instrumental,
            "se" | "sa" | "yse" | "ysa" => Self::Conditional,
            _ => Self::Nominative,
        }
    }

    /// Infer an inflection from a TRmorph analysis in Kip's case priority order.
    pub fn from_analysis(analysis: &str) -> Self {
        Self::ANALYSIS_ORDER
            .into_iter()
            .find(|case| analysis.contains(case.tag()))
            .unwrap_or_default()
    }
}

/// Align arguments with a signature, preferring an exact case match and then a bare value.
pub fn argument_order(expected: &[Case], actual: &[Case]) -> Option<Vec<usize>> {
    if expected.len() != actual.len() {
        return None;
    }
    let mut actual: Vec<_> = actual.iter().copied().enumerate().collect();
    expected
        .iter()
        .map(|case| {
            let place = actual
                .iter()
                .position(|(_, candidate)| candidate == case)
                .or_else(|| {
                    actual
                        .iter()
                        .position(|(_, candidate)| *candidate == Case::Nominative)
                })?;
            Some(actual.remove(place).0)
        })
        .collect()
}

#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum PrimitiveType {
    String,
    Integer,
    Float,
    Character,
}

impl PrimitiveType {
    pub(crate) fn spelling(self) -> &'static str {
        match self {
            Self::String => "dizge",
            Self::Integer => "tam-sayı",
            Self::Float => "ondalık-sayı",
            Self::Character => "karakter",
        }
    }
}

#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Annotation {
    pub case: Case,
    pub span: Span,
}

#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Type {
    pub annotation: Annotation,
    pub kind: TypeKind,
}

#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum TypeKind {
    Primitive(PrimitiveType),
    Function(Box<Type>, Box<Type>),
    Named(Identifier),
    Variable(Identifier),
    Rigid(Identifier),
    Application(Box<Type>, Vec<Type>),
}

impl Type {
    pub fn set_case(&mut self, case: Case) {
        self.annotation.case = case;
        match &mut self.kind {
            TypeKind::Function(domain, result) => {
                domain.set_case(case);
                result.set_case(case);
            }
            TypeKind::Application(constructor, arguments) => {
                constructor.set_case(case);
                arguments
                    .iter_mut()
                    .for_each(|argument| argument.set_case(case));
            }
            _ => (),
        }
    }

    pub fn normalize_primitives(&mut self) {
        match &mut self.kind {
            TypeKind::Named(name) | TypeKind::Variable(name) => {
                if let Some(primitive) = name.primitive() {
                    self.kind = TypeKind::Primitive(primitive);
                }
            }
            TypeKind::Function(domain, result) => {
                domain.normalize_primitives();
                result.normalize_primitives();
            }
            TypeKind::Application(constructor, arguments) => {
                constructor.normalize_primitives();
                arguments.iter_mut().for_each(Type::normalize_primitives);
            }
            _ => (),
        }
    }
}

#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq)]
pub enum Literal {
    String(Arc<str>),
    Integer(BigInt),
    Float(f64),
    Character(char),
}

impl Literal {
    pub(crate) fn primitive_type(&self) -> PrimitiveType {
        match self {
            Self::String(_) => PrimitiveType::String,
            Self::Integer(_) => PrimitiveType::Integer,
            Self::Float(_) => PrimitiveType::Float,
            Self::Character(_) => PrimitiveType::Character,
        }
    }
}

#[cfg(kip_frontend)]
#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Name {
    pub identifier: Identifier,
    pub annotation: Annotation,
}

#[cfg(kip_frontend)]
#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq)]
pub struct Expression {
    pub annotation: Annotation,
    pub kind: ExpressionKind,
}

#[cfg(kip_frontend)]
impl Expression {
    pub(crate) fn reference_name(&self) -> Option<&Identifier> {
        match &self.kind {
            ExpressionKind::Reference { identifier, .. } => Some(identifier),
            _ => None,
        }
    }

    pub(crate) fn grammatical_cases(&self) -> Vec<Case> {
        let primary = self.annotation.case;
        let mut cases = vec![primary];
        if let ExpressionKind::Reference { candidates, .. } = &self.kind {
            for (_, case) in candidates {
                if !cases.contains(case) {
                    cases.push(*case);
                }
            }
        }
        if primary == Case::Possessive && !cases.contains(&Case::Nominative) {
            cases.push(Case::Nominative);
        }
        cases
    }
}

#[cfg(kip_frontend)]
#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq)]
pub enum ExpressionKind {
    Reference {
        identifier: Identifier,
        candidates: Vec<(Identifier, Case)>,
    },
    Apply {
        function: Box<Expression>,
        arguments: Vec<Expression>,
    },
    Literal(Literal),
    List(Vec<Expression>),
    Bind {
        name: Name,
        value: Box<Expression>,
    },
    Sequence(Box<Expression>, Box<Expression>),
    Match {
        scrutinee: Box<Expression>,
        clauses: Vec<Clause>,
    },
    Ascribe(Box<Type>, Box<Expression>),
}

#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq)]
pub struct Pattern {
    pub annotation: Annotation,
    pub kind: PatternKind,
}

#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq)]
pub enum PatternKind {
    Wildcard,
    Variable(Identifier),
    Constructor(Identifier, Vec<Pattern>),
    Literal(Literal),
    List(Vec<Pattern>),
}

#[cfg(kip_frontend)]
#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq)]
pub struct Clause {
    pub pattern: Pattern,
    pub body: Expression,
}

#[cfg(kip_frontend)]
#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Parameter {
    pub name: Name,
    pub ty: Type,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub callable_label: Option<Identifier>,
}

#[cfg(kip_frontend)]
#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Constructor {
    pub name: Name,
    pub fields: Vec<Type>,
}

#[cfg(kip_frontend)]
#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Clone, PartialEq)]
pub enum Statement {
    Value {
        name: Name,
        ty: Option<Type>,
        value: Expression,
    },
    Function {
        name: Name,
        parameters: Vec<Parameter>,
        result: Option<Type>,
        clauses: Vec<Clause>,
        infinitive: bool,
    },
    PrimitiveFunction {
        name: Name,
        parameters: Vec<Parameter>,
        result: Type,
        infinitive: bool,
    },
    Import {
        directory: Vec<Arc<str>>,
        module: Name,
    },
    Type {
        name: Name,
        parameters: Vec<Type>,
        constructors: Vec<Constructor>,
    },
    PrimitiveType {
        name: Name,
        parameters: Vec<Type>,
    },
    Expression(Expression),
}
