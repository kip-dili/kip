//! Parser for Kip's postfix, case-marked syntax.
mod expressions;
mod types;

pub(crate) use expressions::{clause_separator, ends_pattern, may_depend_on_indentation};

use std::collections::{BTreeSet, HashMap, HashSet};
use std::fmt;

use crate::ast::{
    Annotation, Case, Clause, Expression, Identifier, Name, Pattern, PatternKind, PrimitiveType,
    Statement, Type, TypeKind,
};
use crate::lexer::{LexError, Token, TokenKind, tokenize, tokenize_prefix};
use crate::morphology::Morphology;
use crate::names::{
    NameResolver, conditional_root, converb_suffix, infinitive_root, reference_names,
};
use crate::source::Span;

type Tokens<'s> = [Token<'s>];
type Result<T> = std::result::Result<T, ParseError>;

#[derive(Debug, Default, Clone)]
pub struct ParseContext {
    pub names: HashSet<Identifier>,
    pub constructors: HashMap<Identifier, ConstructorSignature>,
    pub functions: HashMap<Identifier, BTreeSet<usize>>,
    pub types: HashMap<Identifier, usize>,
    pub type_parameters: HashSet<Identifier>,
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ConstructorSignature {
    pub owner: Identifier,
    pub cases: Vec<Case>,
}

impl ParseContext {
    pub fn insert(&mut self, statement: &Statement) {
        match statement {
            Statement::Value { name, .. } => {
                self.names.insert(name.identifier.clone());
            }
            Statement::Function {
                name, parameters, ..
            }
            | Statement::PrimitiveFunction {
                name, parameters, ..
            } => {
                self.names.insert(name.identifier.clone());
                self.functions
                    .entry(name.identifier.clone())
                    .or_default()
                    .insert(parameters.len());
            }
            Statement::Type {
                name,
                parameters,
                constructors,
            } => {
                self.constructors
                    .retain(|_, signature| signature.owner != name.identifier);
                self.register_type(&name.identifier, parameters);
                for constructor in constructors {
                    self.names.insert(constructor.name.identifier.clone());
                    self.constructors.insert(
                        constructor.name.identifier.clone(),
                        ConstructorSignature {
                            owner: name.identifier.clone(),
                            cases: constructor
                                .fields
                                .iter()
                                .map(|field| field.annotation.case)
                                .collect(),
                        },
                    );
                }
            }
            Statement::PrimitiveType { name, parameters } => {
                self.register_type(&name.identifier, parameters);
            }
            Statement::Expression(_) | Statement::Import { .. } => (),
        }
    }

    fn register_type(&mut self, name: &Identifier, parameters: &[Type]) {
        self.types.insert(name.clone(), parameters.len());
        self.names.insert(name.clone());
        self.type_parameters.extend(parameters.iter().filter_map(
            |parameter| match &parameter.kind {
                TypeKind::Variable(name) => Some(name.clone()),
                _ => None,
            },
        ));
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParseError {
    pub span: Span,
    pub kind: ParseErrorKind,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ParseErrorKind {
    Lex(LexError),
    Expected(&'static str),
    UnrecognizedWord {
        word: String,
        suggestions: Vec<String>,
    },
    NoNominative,
    ImportCase,
    InvalidConstructorSeparator,
    RepeatedPatternBinder(Identifier),
    RepeatedArgument,
    AmbiguousApplication {
        name: Identifier,
        arities: Vec<usize>,
    },
}

impl ParseError {
    pub(crate) fn english(&self) -> String {
        use ParseErrorKind::*;
        match &self.kind {
            Lex(error) => error.to_string(),
            Expected(expected) => {
                let label = match *expected {
                    "argüman adı" => "an argument name",
                    "ifade" => "an expression",
                    "ifade sonu" => "the end of the expression",
                    "örüntü" => "a pattern",
                    "tip" => "a type",
                    "tip adı" => "a type name",
                    "yapı" => "a constructor",
                    "yapı adı" => "a constructor name",
                    "bağlama adı" => "a binding name",
                    "isim" | "tanımlayıcı" => "an identifier",
                    "tanım" => "a definition",
                    _ => expected,
                };
                format!("Expected {label} here.")
            }
            UnrecognizedWord { word, suggestions } => {
                let mut message = format!(
                    "'{word}' is not recognized as a Turkish word, so it cannot be used here."
                );
                if !suggestions.is_empty() {
                    let terms = suggestions
                        .iter()
                        .map(|term| format!("'{term}'"))
                        .collect::<Vec<_>>()
                        .join(", ");
                    message.push_str(&format!(" Did you mean one of: {terms}?"));
                }
                message
            }
            NoNominative => "No matching nominative identifier found here.".into(),
            ImportCase => "`yükle` expects the accusative case.".into(),
            InvalidConstructorSeparator => {
                "\"ya da\" can only appear before the last constructor.".into()
            }
            RepeatedPatternBinder(name) => {
                format!("The same binder name cannot be repeated in a pattern: {name}")
            }
            RepeatedArgument => "Pattern argument names cannot be repeated.".into(),
            AmbiguousApplication { name, arities } => {
                let arities = arities
                    .iter()
                    .map(ToString::to_string)
                    .collect::<Vec<_>>()
                    .join(", ");
                format!(
                    "'{name}' is overloaded with multiple arities ({arities}). This parenthesis-free call is ambiguous. Parenthesize subexpressions."
                )
            }
        }
    }
}

impl fmt::Display for ParseError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.kind {
            ParseErrorKind::Lex(error) => error.fmt(f),
            ParseErrorKind::Expected(expected) => write!(f, "Burada {expected} bekleniyordu."),
            ParseErrorKind::UnrecognizedWord { word, suggestions } => {
                write!(
                    f,
                    "'{word}' Türkçe bir kelime olarak tanınmadığı için burada kullanılamaz."
                )?;
                if let Some((first, rest)) = suggestions.split_first() {
                    write!(f, " Şunlardan birini mi demek istediniz: '{first}'")?;
                    for suggestion in rest {
                        write!(f, ", '{suggestion}'")?;
                    }
                    f.write_str("?")?;
                }
                Ok(())
            }
            ParseErrorKind::NoNominative => {
                f.write_str("Buraya uyan yalın halde bir isim bulunamadı.")
            }
            ParseErrorKind::ImportCase => f.write_str("`yükle` için -i hali bekleniyor."),
            ParseErrorKind::InvalidConstructorSeparator => f.write_str(
                "\"ya da\" yalnızca çok yapkılı tiplerin son yapkısında kullanılabilir.",
            ),
            ParseErrorKind::RepeatedPatternBinder(name) => {
                write!(f, "Örüntüde aynı bağlayıcı isim tekrar edilemez: {name}")
            }
            ParseErrorKind::RepeatedArgument => {
                f.write_str("Örüntüde argüman adı tekrar edilemez.")
            }
            ParseErrorKind::AmbiguousApplication { name, arities } => {
                if arities.len() <= 1 {
                    write!(
                        f,
                        "'{name}' işlevi farklı argüman sayılarıyla aşırı yüklenmiş olabilir. Parantezsiz çağrı bu yüzden belirsiz; alt ifadeleri parantezleyin."
                    )
                } else {
                    let arities = arities
                        .iter()
                        .map(ToString::to_string)
                        .collect::<Vec<_>>()
                        .join(", ");
                    write!(
                        f,
                        "'{name}' işlevinin farklı argüman sayılarıyla aşırı yüklenmiş sürümleri var ({arities}). Parantezsiz çağrı bu yüzden belirsiz; alt ifadeleri parantezleyin."
                    )
                }
            }
        }
    }
}

impl std::error::Error for ParseError {}

impl From<LexError> for ParseError {
    fn from(error: LexError) -> Self {
        Self {
            span: error.span,
            kind: ParseErrorKind::Lex(error),
        }
    }
}

/// A source stream can be parsed one declaration at a time so the module loader
/// can update scope after each import.
pub struct Parser<'s> {
    source: &'s str,
    tokens: Vec<Token<'s>>,
    cursor: usize,
}

impl<'s> Parser<'s> {
    pub fn new(source: &'s str) -> Result<Self> {
        Ok(Self::with_tokens(source, tokenize(source)?))
    }

    pub(crate) fn new_recovering(source: &'s str) -> (Self, Option<ParseError>) {
        let (tokens, error) = tokenize_prefix(source);
        (
            Self::with_tokens(source, tokens),
            error.map(ParseError::from),
        )
    }

    fn with_tokens(source: &'s str, mut tokens: Vec<Token<'s>>) -> Self {
        if tokens
            .last()
            .is_some_and(|token| token.kind == TokenKind::End)
        {
            tokens.pop();
        }
        Self {
            source,
            tokens,
            cursor: 0,
        }
    }

    pub fn next_statement(
        &mut self,
        names: &mut NameResolver<'_>,
        context: &mut ParseContext,
    ) -> Result<Option<Statement>> {
        let remaining = &self.tokens[self.cursor..];
        if remaining.is_empty() {
            return Ok(None);
        }
        let end = first_top_level(remaining, |kind| matches!(kind, TokenKind::Period)).ok_or_else(
            || {
                let eof = Span::new(self.source.len(), self.source.len());
                ParseError {
                    span: eof,
                    kind: ParseErrorKind::Expected("nokta"),
                }
            },
        )?;
        let statement = Session {
            source: self.source,
            names,
            context,
            type_variables: HashSet::new(),
        }
        .statement(&remaining[..end])?;
        context.insert(&statement);
        self.cursor += end + 1;
        Ok(Some(statement))
    }

    pub(crate) fn next_recovering(
        &mut self,
        names: &mut NameResolver<'_>,
        context: &mut ParseContext,
    ) -> Option<Result<Statement>> {
        match self.next_statement(names, context) {
            Ok(statement) => statement.map(Ok),
            Err(error) => {
                let remaining = &self.tokens[self.cursor..];
                let advance = first_top_level(remaining, |kind| matches!(kind, TokenKind::Period))
                    .map_or(remaining.len(), |end| end + 1);
                self.cursor += advance;
                Some(Err(error))
            }
        }
    }

    pub fn expression(
        &self,
        names: &mut NameResolver<'_>,
        context: &mut ParseContext,
    ) -> Result<Expression> {
        Session {
            source: self.source,
            names,
            context,
            type_variables: HashSet::new(),
        }
        .expr(&self.tokens)
    }

    pub fn repl_expression(
        &self,
        names: &mut NameResolver<'_>,
        context: &mut ParseContext,
    ) -> Result<Expression> {
        use crate::ast::ExpressionKind;
        let expression = self.expression(names, context)?;
        if let ExpressionKind::Apply {
            function,
            arguments,
        } = &expression.kind
            && let ExpressionKind::Reference { identifier, .. } = &function.kind
        {
            let head_arities = |expr: &Expression| {
                reference_names(expr)
                    .iter()
                    .filter_map(|name| context.functions.get(name))
                    .flatten()
                    .copied()
                    .collect::<BTreeSet<_>>()
            };
            let arities = head_arities(function);
            let name = crate::names::strip_bare_case_suffix(identifier)
                .map_or_else(|| identifier.clone(), |(name, _)| name);
            let max_arity = arities.last().copied().unwrap_or(usize::MAX);
            let parenthesis_free = !self.source.contains(['(', ')']);
            let repeated = arities.len() > 1
                && parenthesis_free
                && self.source.matches(name.name.as_ref()).count() >= 2;
            let nested = arities.len() > 1
                && parenthesis_free
                && arguments.iter().all(|argument| {
                    matches!(&argument.kind, ExpressionKind::Apply { function, .. }
                    if head_arities(function).last().is_some_and(|&arity| arity < max_arity))
                });
            let suspicious = arguments.len() >= 4
                && arguments
                    .iter()
                    .filter(|arg| {
                        arg.annotation.case != Case::Nominative
                            && matches!(arg.kind, ExpressionKind::Reference { .. })
                    })
                    .count()
                    >= 2;
            if arguments.len() > max_arity || suspicious || nested || repeated {
                return Err(ParseError {
                    span: expression.annotation.span,
                    kind: ParseErrorKind::AmbiguousApplication {
                        name,
                        arities: arities.into_iter().collect(),
                    },
                });
            }
        }
        Ok(expression)
    }
}

pub fn parse_module(source: &str, dictionary: &Morphology) -> Result<Vec<Statement>> {
    let mut syntax = Parser::new(source)?;
    let mut names = NameResolver::new(dictionary);
    let mut context = ParseContext::default();
    let mut statements = Vec::new();
    while let Some(statement) = syntax.next_statement(&mut names, &mut context)? {
        statements.push(statement);
    }
    Ok(statements)
}

struct Session<'s, 'c, 'm> {
    source: &'s str,
    names: &'c mut NameResolver<'m>,
    context: &'c mut ParseContext,
    type_variables: HashSet<Identifier>,
}

impl<'s> Session<'s, '_, '_> {
    fn statement(&mut self, tokens: &Tokens<'s>) -> Result<Statement> {
        if matches!(
            tokens.last().map(|token| &token.kind),
            Some(TokenKind::Word("yükle"))
        ) {
            return self.import(&tokens[..tokens.len() - 1]);
        }
        if matches!(
            tokens.first().map(|token| &token.kind),
            Some(TokenKind::Word("Bir"))
        ) {
            return self.type_declaration(&tokens[1..]);
        }
        if let Some(comma) = first_top_level(tokens, |kind| matches!(kind, TokenKind::Comma))
            && let Some((parameters, name, result)) = self.header(&tokens[..comma])?
        {
            let raw = &name.identifier;
            if self.names.analyze(&raw.name).is_empty() {
                let mut suggestions = self.names.suggest_spelling(&raw.name);
                suggestions.truncate(15);
                return Err(ParseError {
                    span: name.annotation.span,
                    kind: ParseErrorKind::UnrecognizedWord {
                        word: raw.name.to_string(),
                        suggestions,
                    },
                });
            }
            let body = &tokens[comma + 1..];
            let infinitive = infinitive_root(raw);
            let identifier = if let Some(root) = &infinitive {
                root.clone()
            } else {
                let base = self.names.normalize_possessive(raw);
                if base != *raw {
                    base
                } else {
                    self.names
                        .candidates(raw, &self.context.names, false)
                        .into_iter()
                        .find(|(_, case)| *case == Case::Nominative)
                        .map_or_else(|| raw.clone(), |(name, _)| name)
                }
            };
            let name = Name {
                identifier: identifier.clone(),
                annotation: name.annotation,
            };
            if parameters.is_empty() && infinitive.is_none() && result.is_none() {
                return Ok(Statement::Value {
                    name,
                    ty: None,
                    value: self.expr(body)?,
                });
            }
            if matches!(
                body,
                [Token {
                    kind: TokenKind::Word("yerleşiktir"),
                    ..
                }]
            ) {
                let result = result.unwrap_or_else(|| {
                    let kind = if name.identifier.name.as_ref() == "yaz" {
                        TypeKind::Named(Identifier::simple("bitim"))
                    } else {
                        TypeKind::Primitive(PrimitiveType::String)
                    };
                    Type {
                        annotation: Annotation::default(),
                        kind,
                    }
                });
                return Ok(Statement::PrimitiveFunction {
                    name,
                    parameters,
                    result,
                    infinitive: infinitive.is_some(),
                });
            }
            let parameters_in_scope = parameters
                .iter()
                .map(|param| param.name.identifier.clone())
                .collect::<Vec<_>>();
            let clauses = self.scoped(
                parameters_in_scope
                    .iter()
                    .cloned()
                    .chain(std::iter::once(identifier)),
                |parser| {
                    let expression = parser.function_body(body, &parameters)?;
                    Ok(vec![Clause {
                        pattern: Pattern {
                            annotation: expression.annotation,
                            kind: PatternKind::Wildcard,
                        },
                        body: expression,
                    }])
                },
            )?;
            return Ok(Statement::Function {
                name,
                parameters,
                result,
                clauses,
                infinitive: infinitive.is_some(),
            });
        }
        self.expr(tokens).map(Statement::Expression)
    }

    fn import(&mut self, tokens: &Tokens<'s>) -> Result<Statement> {
        let parts = split_top_level(tokens, |kind| matches!(kind, TokenKind::Slash));
        let (last, preceding) = parts.split_last().expect("split returns at least one part");
        let mut module = whole_identifier(last)?;
        module.identifier = self
            .names
            .candidates(&module.identifier, &self.context.names, false)
            .into_iter()
            .find_map(|(ident, case)| (case == Case::Accusative).then_some(ident))
            .ok_or(ParseError {
                span: module.annotation.span,
                kind: ParseErrorKind::ImportCase,
            })?;
        let directory = preceding
            .iter()
            .map(|part| whole_identifier(part).map(|name| name.identifier.to_string().into()))
            .collect::<Result<_>>()?;
        Ok(Statement::Import { directory, module })
    }

    fn scoped<T>(
        &mut self,
        locals: impl IntoIterator<Item = Identifier>,
        parse: impl FnOnce(&mut Self) -> Result<T>,
    ) -> Result<T> {
        let inserted = locals
            .into_iter()
            .filter(|name| self.context.names.insert(name.clone()))
            .collect::<Vec<_>>();
        let result = parse(self);
        for name in inserted {
            self.context.names.remove(&name);
        }
        result
    }
}

fn span(tokens: &Tokens<'_>) -> Span {
    match (tokens.first(), tokens.last()) {
        (Some(first), Some(last)) => first.span.cover(last.span),
        _ => Span::default(),
    }
}

fn expected(tokens: &Tokens<'_>, item: &'static str) -> ParseError {
    ParseError {
        span: span(tokens),
        kind: ParseErrorKind::Expected(item),
    }
}

fn keyword(word: &str) -> bool {
    matches!(word, "ya" | "var" | "için" | "olarak" | "dersek")
}

fn read_identifier(tokens: &Tokens<'_>) -> Option<(Name, usize)> {
    let TokenKind::Word(mut name) = tokens.first()?.kind else {
        return None;
    };
    let mut qualifiers = Vec::new();
    let mut position = 1;
    while let [
        Token {
            kind: TokenKind::Dash,
            span: dash,
        },
        Token {
            kind: TokenKind::Word(next),
            span: word,
        },
        ..,
    ] = &tokens[position..]
    {
        if tokens[position - 1].span.end != dash.start || dash.end != word.start {
            break;
        }
        qualifiers.push(name.into());
        name = next;
        position += 2;
    }
    if qualifiers.is_empty() && keyword(name) {
        return None;
    }
    let identifier = Identifier {
        qualifiers,
        name: name.into(),
    };
    let annotation = Annotation {
        case: Case::Nominative,
        span: span(&tokens[..position]),
    };
    Some((
        Name {
            identifier,
            annotation,
        },
        position,
    ))
}

fn whole_identifier(tokens: &Tokens<'_>) -> Result<Name> {
    read_identifier(tokens)
        .filter(|(_, consumed)| *consumed == tokens.len())
        .map(|(name, _)| name)
        .ok_or_else(|| expected(tokens, "isim"))
}

fn last_identifier_start(tokens: &Tokens<'_>) -> Option<usize> {
    let mut start = tokens.len().checked_sub(1)?;
    while start >= 2 && matches!(tokens[start - 1].kind, TokenKind::Dash) {
        start -= 2;
    }
    whole_identifier(&tokens[start..]).ok().map(|_| start)
}

fn open(kind: &TokenKind<'_>) -> bool {
    matches!(kind, TokenKind::OpenParen | TokenKind::OpenBracket)
}

fn close(kind: &TokenKind<'_>) -> bool {
    matches!(kind, TokenKind::CloseParen | TokenKind::CloseBracket(_))
}

pub(crate) fn top_level(
    tokens: &Tokens<'_>,
    predicate: impl Fn(&TokenKind<'_>) -> bool,
) -> impl Iterator<Item = usize> {
    let mut depth = 0usize;
    tokens.iter().enumerate().filter_map(move |(index, token)| {
        let matches = depth == 0 && predicate(&token.kind);
        if open(&token.kind) {
            depth += 1;
        } else if close(&token.kind) {
            depth = depth.saturating_sub(1);
        }
        matches.then_some(index)
    })
}

fn first_top_level(
    tokens: &Tokens<'_>,
    predicate: impl Fn(&TokenKind<'_>) -> bool,
) -> Option<usize> {
    top_level(tokens, predicate).next()
}

fn split_top_level<'a, 's>(
    tokens: &'a Tokens<'s>,
    predicate: impl Fn(&TokenKind<'_>) -> bool,
) -> Vec<&'a Tokens<'s>> {
    let mut left = 0;
    let mut parts = Vec::new();
    for index in top_level(tokens, predicate) {
        parts.push(&tokens[left..index]);
        left = index + 1;
    }
    parts.push(&tokens[left..]);
    parts
}

fn group_end(tokens: &Tokens<'_>) -> Result<usize> {
    debug_assert!(tokens.first().is_some_and(|token| open(&token.kind)));
    let end = first_top_level(&tokens[1..], close)
        .map(|index| index + 1)
        .ok_or_else(|| expected(tokens, "grup kapatıcı"))?;
    if !matches!(
        (&tokens[0].kind, &tokens[end].kind),
        (TokenKind::OpenParen, TokenKind::CloseParen)
            | (TokenKind::OpenBracket, TokenKind::CloseBracket(_))
    ) {
        return Err(expected(&tokens[end..=end], "grup kapatıcı"));
    }
    Ok(end)
}
