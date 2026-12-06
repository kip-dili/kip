use std::fmt;

use unicode_general_category::{GeneralCategory, get_general_category};

use crate::ast::{Case, Literal};
use crate::source::Span;

#[derive(Debug, Clone, PartialEq)]
pub struct Token<'a> {
    pub kind: TokenKind<'a>,
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq)]
pub enum TokenKind<'a> {
    Word(&'a str),
    Literal(Literal, Case),
    Period,
    Comma,
    Semicolon,
    Dash,
    Slash,
    OpenParen,
    CloseParen,
    OpenBracket,
    CloseBracket(Case),
    Punctuation(char),
    End,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LexError {
    pub span: Span,
    pub kind: LexErrorKind,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LexErrorKind {
    UnterminatedComment,
    UnterminatedLiteral(char),
    InvalidEscape(char),
    InvalidLiteralCharacter(char),
    EmptyNumericSuffix,
    InvalidNumber,
}

impl fmt::Display for LexError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        use LexErrorKind::*;
        match self.kind {
            UnterminatedComment => f.write_str("unterminated block comment"),
            UnterminatedLiteral(quote) => write!(f, "expected closing {quote}"),
            InvalidEscape(ch) => write!(f, "invalid escape \\{ch}"),
            InvalidLiteralCharacter(ch) => write!(f, "invalid literal character {ch:?}"),
            EmptyNumericSuffix => f.write_str("expected a case suffix after the apostrophe"),
            InvalidNumber => f.write_str("invalid number"),
        }
    }
}

impl std::error::Error for LexError {}

pub fn is_letter(ch: char) -> bool {
    use GeneralCategory::*;
    matches!(
        get_general_category(ch),
        UppercaseLetter | LowercaseLetter | TitlecaseLetter | ModifierLetter | OtherLetter
    )
}

pub fn tokenize(source: &str) -> Result<Vec<Token<'_>>, LexError> {
    let (tokens, error) = tokenize_prefix(source);
    match error {
        Some(error) => Err(error),
        None => Ok(tokens),
    }
}

pub(crate) fn tokenize_prefix(source: &str) -> (Vec<Token<'_>>, Option<LexError>) {
    scan_tokens(source, |_| {})
}

pub(crate) fn tokenize_with_comments(
    source: &str,
) -> Result<(Vec<Token<'_>>, Vec<Span>), LexError> {
    let mut comments = Vec::new();
    let (tokens, error) = scan_tokens(source, |comment| comments.push(comment));
    match error {
        Some(error) => Err(error),
        None => Ok((tokens, comments)),
    }
}

fn scan_tokens(source: &str, mut comment: impl FnMut(Span)) -> (Vec<Token<'_>>, Option<LexError>) {
    let mut lexer = Lexer { source, offset: 0 };
    let mut tokens = Vec::new();
    loop {
        let token = match lexer.next(&mut comment) {
            Ok(token) => token,
            Err(error) => return (tokens, Some(error)),
        };
        let finished = token.kind == TokenKind::End;
        tokens.push(token);
        if finished {
            return (tokens, None);
        }
    }
}

struct Lexer<'a> {
    source: &'a str,
    offset: usize,
}

impl<'a> Lexer<'a> {
    fn rest(&self) -> &'a str {
        &self.source[self.offset..]
    }

    fn bump(&mut self) -> Option<char> {
        let ch = self.rest().chars().next()?;
        self.offset += ch.len_utf8();
        Some(ch)
    }

    fn scan(&mut self, predicate: impl Fn(char) -> bool) -> &'a str {
        let start = self.offset;
        let end = self
            .rest()
            .find(|ch| !predicate(ch))
            .unwrap_or(self.source.len() - start);
        self.offset += end;
        &self.source[start..self.offset]
    }

    fn error(&self, start: usize, kind: LexErrorKind) -> LexError {
        LexError {
            span: Span::new(start, self.offset),
            kind,
        }
    }

    fn skip_trivia(&mut self, comment: &mut impl FnMut(Span)) -> Result<(), LexError> {
        loop {
            self.scan(char::is_whitespace);
            if !self.rest().starts_with("(*") {
                return Ok(());
            }
            let start = self.offset;
            self.offset += 2;
            let mut depth = 1;
            while depth > 0 {
                let Some(marker) = self.rest().find(['(', '*']) else {
                    self.offset = self.source.len();
                    return Err(self.error(start, LexErrorKind::UnterminatedComment));
                };
                self.offset += marker;
                if self.rest().starts_with("(*") {
                    depth += 1;
                    self.offset += 2;
                } else if self.rest().starts_with("*)") {
                    depth -= 1;
                    self.offset += 2;
                } else {
                    self.offset += 1;
                }
            }
            comment(Span::new(start, self.offset));
        }
    }

    fn next(&mut self, comment: &mut impl FnMut(Span)) -> Result<Token<'a>, LexError> {
        self.skip_trivia(comment)?;
        let start = self.offset;
        let kind = match self.bump() {
            None => TokenKind::End,
            Some('"') => self.string(start)?,
            Some('\'') => self.character(start)?,
            Some(ch) if ch.is_ascii_digit() => self.number(start)?,
            Some('-') if self.rest().starts_with(|ch: char| ch.is_ascii_digit()) => {
                self.number(start)?
            }
            Some(ch) if is_letter(ch) => {
                self.scan(|ch| is_letter(ch) || ch == '\'');
                TokenKind::Word(&self.source[start..self.offset])
            }
            Some('.') => TokenKind::Period,
            Some(',') => TokenKind::Comma,
            Some(';') => TokenKind::Semicolon,
            Some('-') => TokenKind::Dash,
            Some('/') => TokenKind::Slash,
            Some('(') => TokenKind::OpenParen,
            Some(')') => TokenKind::CloseParen,
            Some('[') => TokenKind::OpenBracket,
            Some(']') => TokenKind::CloseBracket(self.quoted_suffix()),
            Some(ch) => TokenKind::Punctuation(ch),
        };
        Ok(Token {
            kind,
            span: Span::new(start, self.offset),
        })
    }

    fn number(&mut self, start: usize) -> Result<TokenKind<'a>, LexError> {
        self.scan(|ch| ch.is_ascii_digit());
        let float = self
            .rest()
            .strip_prefix('.')
            .is_some_and(|rest| rest.starts_with(|ch: char| ch.is_ascii_digit()));
        if float {
            self.offset += 1;
            self.scan(|ch| ch.is_ascii_digit());
        }
        let number = &self.source[start..self.offset];
        let invalid_number = || self.error(start, LexErrorKind::InvalidNumber);
        let literal = if float {
            Literal::Float(number.parse().map_err(|_| invalid_number())?)
        } else {
            Literal::Integer(number.parse().map_err(|_| invalid_number())?)
        };
        let case = if self.rest().starts_with('\'') {
            let suffix_start = self.offset;
            self.offset += 1;
            let suffix = self.scan(is_letter);
            if suffix.is_empty() {
                return Err(self.error(suffix_start, LexErrorKind::EmptyNumericSuffix));
            }
            Case::from_explicit_suffix(suffix)
        } else {
            Case::Nominative
        };
        Ok(TokenKind::Literal(literal, case))
    }

    fn string(&mut self, start: usize) -> Result<TokenKind<'a>, LexError> {
        let mut value = String::new();
        while !self.rest().starts_with('"') {
            value.push(self.quoted_character(start, '"')?);
        }
        self.offset += 1;
        Ok(TokenKind::Literal(
            Literal::String(value.into()),
            self.quoted_suffix(),
        ))
    }

    fn character(&mut self, start: usize) -> Result<TokenKind<'a>, LexError> {
        let value = self.quoted_character(start, '\'')?;
        if !self.rest().starts_with('\'') {
            return Err(self.error(start, LexErrorKind::UnterminatedLiteral('\'')));
        }
        self.offset += 1;
        Ok(TokenKind::Literal(
            Literal::Character(value),
            self.quoted_suffix(),
        ))
    }

    fn quoted_character(&mut self, start: usize, quote: char) -> Result<char, LexError> {
        let offset = self.offset;
        let ch = self
            .bump()
            .ok_or_else(|| self.error(start, LexErrorKind::UnterminatedLiteral(quote)))?;
        match ch {
            '\\' => {
                let escaped = self
                    .bump()
                    .ok_or_else(|| self.error(start, LexErrorKind::UnterminatedLiteral(quote)))?;
                match escaped {
                    '\\' => Ok('\\'),
                    ch if ch == quote => Ok(ch),
                    '0' => Ok('\0'),
                    'n' => Ok('\n'),
                    'r' => Ok('\r'),
                    'v' => Ok('\u{000B}'),
                    't' => Ok('\t'),
                    'b' => Ok('\u{0008}'),
                    'f' => Ok('\u{000C}'),
                    ch => Err(self.error(offset, LexErrorKind::InvalidEscape(ch))),
                }
            }
            '\0' | '\n' | '\r' => {
                Err(self.error(offset, LexErrorKind::InvalidLiteralCharacter(ch)))
            }
            '\u{000B}' | '\t' | '\u{0008}' | '\u{000C}' if quote == '"' => {
                Err(self.error(offset, LexErrorKind::InvalidLiteralCharacter(ch)))
            }
            ch if ch == quote => Err(self.error(offset, LexErrorKind::InvalidLiteralCharacter(ch))),
            ch => Ok(ch),
        }
    }

    fn quoted_suffix(&mut self) -> Case {
        if let Some(rest) = self.rest().strip_prefix('\'')
            && rest.starts_with(is_letter)
        {
            self.offset += 1;
        }
        Case::from_explicit_suffix(self.scan(is_letter))
    }
}
