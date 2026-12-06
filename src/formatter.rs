//! Kip's fixed source style. The lexer provides raw spelling and comment spans.

use std::ffi::OsString;
use std::fs;
use std::io::{self, Read, Write as _};
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use crate::lexer::{LexError, Token, TokenKind, tokenize_with_comments};
use crate::source::{Span, line_column, write_file_atomic};

const INDENT: usize = 2;
const HELP: &str = "Usage: kip fmt [--check] [FILE ...]\n\
     Format each file in place. With no file or with -, format stdin to stdout.\n\
     --check reports files that need formatting and exits with status 1.";

pub(crate) fn main(args: impl IntoIterator<Item = OsString>) -> ExitCode {
    let mut check = false;
    let mut paths = Vec::new();
    let mut parse_options = true;
    for arg in args {
        match (parse_options, arg.to_str()) {
            (true, Some("-h" | "--help")) => {
                println!("{HELP}");
                return ExitCode::SUCCESS;
            }
            (true, Some("--")) => parse_options = false,
            (true, Some("--check")) => check = true,
            (true, Some(option)) if option.starts_with('-') && option != "-" => {
                eprintln!("kip fmt: unknown option {option:?}");
                return ExitCode::from(2);
            }
            _ => paths.push(PathBuf::from(arg)),
        }
    }
    let stdin = Path::new("-");
    if paths.is_empty() || paths == [stdin] {
        return match format_stdin(check) {
            Ok(false) => ExitCode::SUCCESS,
            Ok(true) => ExitCode::FAILURE,
            Err(error) => {
                eprintln!("{error}");
                ExitCode::FAILURE
            }
        };
    }
    if paths.iter().any(|path| path == stdin) {
        eprintln!("kip fmt: stdin cannot be combined with files");
        return ExitCode::from(2);
    }
    let mut failed = false;
    for path in paths {
        match format_file(&path, check) {
            Ok(false) => (),
            Ok(true) => {
                println!("{}", path.display());
                failed = true;
            }
            Err(error) => {
                eprintln!("{error}");
                failed = true;
            }
        }
    }
    if failed {
        ExitCode::FAILURE
    } else {
        ExitCode::SUCCESS
    }
}

fn format_stdin(check: bool) -> Result<bool, String> {
    let mut text = String::new();
    io::stdin()
        .read_to_string(&mut text)
        .map_err(|error| format!("stdin: {error}"))?;
    let formatted = format_named("stdin", &text)?;
    if check {
        return Ok(text != formatted);
    }
    io::stdout()
        .lock()
        .write_all(formatted.as_bytes())
        .map_err(|error| format!("stdout: {error}"))?;
    Ok(false)
}

fn format_file(path: &Path, check: bool) -> Result<bool, String> {
    let io_error = |error| format!("{}: {error}", path.display());
    // Preserve symlinks by formatting their targets.
    let target = path.canonicalize().map_err(io_error)?;
    let text = fs::read_to_string(&target).map_err(io_error)?;
    let formatted = format_named(path.display(), &text)?;
    if text == formatted || check {
        return Ok(text != formatted);
    }
    let permissions = fs::metadata(&target).map_err(io_error)?.permissions();
    write_file_atomic(&target, |file| {
        file.write_all(formatted.as_bytes())?;
        file.get_ref().set_permissions(permissions)?;
        if fs::read_to_string(&target)? != text {
            return Err(io::Error::other("file changed during formatting"));
        }
        Ok(())
    })
    .map_err(io_error)?;
    Ok(false)
}

fn format_named(name: impl std::fmt::Display, text: &str) -> Result<String, String> {
    format(text).map_err(|error| {
        let (line, column) = line_column(text, error.span.start);
        format!("{name}:{line}:{column}: {error}")
    })
}

pub fn format(source: &str) -> Result<String, LexError> {
    let (mut tokens, comments) = tokenize_with_comments(source)?;
    tokens.pop(); // End
    let layout = layout(source, &tokens, &comments);
    let indentation = target_indentation(&layout);
    let pieces = pieces(&tokens, &comments);
    if pieces.is_empty() {
        return Ok(String::new());
    }

    for indentation in [Some(indentation.as_slice()), None] {
        let formatted = render(source, &pieces, indentation);
        if preserves_layout(source, &tokens, &comments, &layout, indentation, &formatted) {
            return Ok(formatted);
        }
    }
    // A rigid token or comment line can prevent safe whitespace normalization.
    Ok(source.to_owned())
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Spacing {
    Word,
    Open,
    Close,
    Slash,
    Dash,
    Comment,
}

#[derive(Clone, Copy)]
struct Piece {
    span: Span,
    spacing: Spacing,
}

fn pieces(tokens: &[Token<'_>], comments: &[Span]) -> Vec<Piece> {
    let mut tokens = tokens.iter().peekable();
    let mut comments = comments.iter().peekable();
    let mut pieces = Vec::with_capacity(tokens.len() + comments.len());
    loop {
        let piece = match (tokens.peek(), comments.peek()) {
            (None, None) => break,
            (None, Some(_)) => comment(comments.next().unwrap()),
            (Some(token), Some(span)) if span.start < token.span.start => {
                comment(comments.next().unwrap())
            }
            (Some(_), _) => {
                let token = tokens.next().unwrap();
                let spacing = match token.kind {
                    TokenKind::OpenParen | TokenKind::OpenBracket => Spacing::Open,
                    TokenKind::CloseParen
                    | TokenKind::CloseBracket(_)
                    | TokenKind::Comma
                    | TokenKind::Semicolon
                    | TokenKind::Period => Spacing::Close,
                    TokenKind::Dash => Spacing::Dash,
                    TokenKind::Slash => Spacing::Slash,
                    _ => Spacing::Word,
                };
                Piece {
                    span: token.span,
                    spacing,
                }
            }
        };
        pieces.push(piece);
    }
    pieces
}

fn comment(span: &Span) -> Piece {
    Piece {
        span: *span,
        spacing: Spacing::Comment,
    }
}

fn render(source: &str, pieces: &[Piece], levels: Option<&[(usize, usize)]>) -> String {
    let mut formatted = String::with_capacity(source.len());
    let mut previous: Option<Piece> = None;
    for &piece in pieces {
        let start = previous.map_or(0, |previous| previous.span.end);
        let gap = &source[start..piece.span.start];
        if unusual_whitespace(gap) {
            formatted.push_str(gap);
        } else if let Some((before, indentation)) = gap.rsplit_once('\n') {
            if previous.is_some() {
                formatted.push('\n');
                if before.contains('\n') {
                    formatted.push('\n');
                }
            }
            write_indentation(&mut formatted, indentation, levels);
        } else if let Some(previous) = previous {
            if space_between(previous.spacing, piece.spacing, gap) {
                formatted.push(' ');
            }
        } else {
            write_indentation(&mut formatted, gap, levels);
        }
        formatted.push_str(&source[piece.span.range()]);
        previous = Some(piece);
    }
    let trailing = &source[pieces.last().unwrap().span.end..];
    formatted.push('\n');
    if trailing
        .bytes()
        .filter(|&byte| byte == b'\n')
        .take(2)
        .count()
        == 2
    {
        formatted.push('\n');
    }
    formatted
}

fn unusual_whitespace(gap: &str) -> bool {
    // Keep exotic whitespace and bare CR, which the parser does not treat
    // as the start of a new match-clause line.
    gap.bytes().enumerate().any(|(index, byte)| match byte {
        b' ' | b'\t' | b'\n' => false,
        b'\r' => gap.as_bytes().get(index + 1) != Some(&b'\n'),
        _ => true,
    })
}

fn space_between(left: Spacing, right: Spacing, original: &str) -> bool {
    use Spacing::*;
    if left == Dash || right == Dash {
        // A qualified name has no gaps at either side of a dash.
        return !original.is_empty();
    }
    if left == Comment || right == Comment {
        return left != Open && right != Close;
    }
    left != Open && right != Close && left != Slash && right != Slash
}

fn write_indentation(output: &mut String, indentation: &str, levels: Option<&[(usize, usize)]>) {
    let width = leading_indentation(indentation);
    let spaces = levels.map_or(width, |levels| {
        levels[levels.partition_point(|&(old, _)| old <= width) - 1].1
    });
    output.extend(std::iter::repeat_n(' ', spaces));
}

fn leading_indentation(line: &str) -> usize {
    line.bytes()
        .take_while(|byte| matches!(byte, b' ' | b'\t'))
        .count()
}

struct Line {
    starts_line: bool,
    indent: usize,
    joins_dash: bool,
    locked_indent: bool,
}

fn layout(source: &str, tokens: &[Token<'_>], comments: &[Span]) -> Vec<Line> {
    let mut indent = leading_indentation(source);
    let mut last_start = 0;
    let mut line_start = 0;
    let mut comments = comments.iter().peekable();
    let mut previous: Option<&Token<'_>> = None;
    tokens
        .iter()
        .map(|token| {
            let split = source[last_start..token.span.start].rfind('\n');
            if let Some(split) = split {
                line_start = last_start + split + 1;
                indent = leading_indentation(&source[line_start..]);
            }
            while comments.peek().is_some_and(|span| span.end <= line_start) {
                comments.next();
            }
            let starts_line = previous.is_none() || split.is_some();
            let joins_dash = previous.is_some_and(|previous| {
                (previous.kind == TokenKind::Dash || token.kind == TokenKind::Dash)
                    && previous.span.end == token.span.start
            });
            last_start = token.span.start;
            previous = Some(token);
            Line {
                starts_line,
                indent,
                joins_dash,
                locked_indent: comments.peek().is_some_and(|span| span.start < line_start),
            }
        })
        .collect()
}

fn target_indentation(layout: &[Line]) -> Vec<(usize, usize)> {
    let levels = indentation_levels(layout);
    let mut locked = vec![false; levels.len()];
    locked[0] = true;
    for line in layout.iter().filter(|line| line.locked_indent) {
        locked[levels.binary_search(&line.indent).unwrap()] = true;
    }

    // A line that starts inside a comment keeps its original indentation.
    // Reserve room for smaller levels before each fixed width.
    let mut maximum = usize::MAX;
    let mut bounds = vec![0; levels.len()];
    for index in (0..levels.len()).rev() {
        if locked[index] {
            maximum = levels[index];
        }
        bounds[index] = maximum;
        maximum = maximum.saturating_sub(1);
    }

    let mut previous = 0;
    levels
        .into_iter()
        .zip(locked)
        .zip(bounds)
        .map(|((original, locked), bound)| {
            let target = if locked {
                original
            } else {
                (previous + INDENT).min(bound)
            };
            previous = target;
            (original, target)
        })
        .collect()
}

fn indentation_levels(layout: &[Line]) -> Vec<usize> {
    let mut levels = vec![0];
    levels.extend(
        layout
            .iter()
            .filter(|line| line.starts_line)
            .map(|line| line.indent),
    );
    levels.sort_unstable();
    levels.dedup();
    levels
}

fn preserves_layout(
    before: &str,
    tokens: &[Token<'_>],
    comments: &[Span],
    original: &[Line],
    indentation: Option<&[(usize, usize)]>,
    after: &str,
) -> bool {
    let Ok((mut formatted_tokens, formatted_comments)) = tokenize_with_comments(after) else {
        return false;
    };
    formatted_tokens.pop(); // End
    if tokens.len() != formatted_tokens.len() || comments.len() != formatted_comments.len() {
        return false;
    }
    if !tokens.iter().zip(&formatted_tokens).all(|(old, new)| {
        old.kind == new.kind && before[old.span.range()] == after[new.span.range()]
    }) || !comments
        .iter()
        .zip(&formatted_comments)
        .all(|(old, new)| before[old.range()] == after[new.range()])
    {
        return false;
    }
    let formatted = layout(after, &formatted_tokens, &formatted_comments);
    original.iter().zip(formatted).all(|(old, new)| {
        let expected = indentation.map_or(old.indent, |levels| {
            levels[levels
                .binary_search_by_key(&old.indent, |&(level, _)| level)
                .unwrap()]
            .1
        });
        old.starts_line == new.starts_line
            && old.joins_dash == new.joins_dash
            && expected == new.indent
    })
}

#[cfg(test)]
mod tests {
    use super::format;

    #[test]
    fn fixed_style_preserves_nested_match_order_and_qualified_names() {
        let input = "(bu tam-sayının  )  durumu,  \n\
                     \x20\x20\x20\x20bu doğruysa , 5 ;\n\
                     \x20\x20\x20\x20değilse , 7 . \n";
        let expected = "(bu tam-sayının) durumu,\n  bu doğruysa, 5;\n  değilse, 7.\n";
        assert_eq!(format(input).unwrap(), expected);
        assert_eq!(format(expected).unwrap(), expected);
    }

    #[test]
    fn preserves_bytes_inside_comments_and_literals() {
        let input = "(* bir  \r\n (* iki  *) *)\r\n\"🙂  \"  yaz . \n\n  \n";
        let expected = "(* bir  \r\n (* iki  *) *)\n\"🙂  \" yaz.\n\n";
        assert_eq!(format(input).unwrap(), expected);
        assert_eq!(format(expected).unwrap(), expected);
    }

    #[test]
    fn comment_anchored_indentation_reaches_a_fixed_point() {
        let input = "(*\n        *) 1 yaz.\n        (* comment *)\n      2  yaz.\n";
        let expected = "(*\n        *) 1 yaz.\n        (* comment *)\n  2 yaz.\n";
        assert_eq!(format(input).unwrap(), expected);
        assert_eq!(format(expected).unwrap(), expected);
    }

    #[test]
    fn remains_safe_at_numeric_and_case_token_boundaries() {
        assert_eq!(
            format("5 . 2\n- 1\n[ 2] ek\n").unwrap(),
            "5. 2\n- 1\n[2] ek\n"
        );
        assert!(format("\"unterminated").is_err());
    }
}
