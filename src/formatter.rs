//! Kip's fixed source style, with lossless tokens and comments.

use std::ffi::OsString;
use std::fs;
use std::io::{self, Read, Write as _};
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use crate::lexer::{LexError, Token, TokenKind, tokenize_with_comments};
use crate::parser::{clause_separator, ends_pattern, may_depend_on_indentation, top_level};
use crate::source::{Span, line_column, write_file_atomic};

const INDENT: usize = 2;
const REFLOW_WIDTH: usize = 100;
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
    let pieces = pieces(&tokens, &comments);
    if pieces.is_empty() {
        return Ok(String::new());
    }

    if let Some(formatted) = reflow(source, &tokens, &comments, &layout, &pieces) {
        return Ok(formatted);
    }

    let indentation = target_indentation(&layout);
    for indentation in [Some(indentation.as_slice()), None] {
        let gaps = original_gaps(source, &pieces, 0, indentation);
        let formatted = render(source, &pieces, gaps);
        if let Some(after) = checked_layout(source, &tokens, &comments, &layout, &formatted)
            && layout.iter().zip(after).all(|(old, new)| {
                old.starts_line == new.starts_line
                    && remap_indentation(old.indent, indentation) == new.indent
            })
        {
            return Ok(formatted);
        }
    }
    // A rigid token or comment line can prevent safe whitespace normalization.
    Ok(source.to_owned())
}

#[derive(Clone, Copy)]
enum Gap {
    Original(usize),
    Inline,
    Line(usize),
    Statement(usize),
}

fn reflow(
    source: &str,
    tokens: &[Token<'_>],
    comments: &[Span],
    original: &[Line],
    pieces: &[Piece],
) -> Option<String> {
    let ends: Vec<_> = top_level(tokens, |kind| matches!(kind, TokenKind::Period)).collect();
    // Leave incomplete editor input and lines that start inside a raw comment
    // to the spacing-only pass.
    if ends.last().map(|end| end + 1) != Some(tokens.len())
        || original.iter().any(|line| line.locked_indent)
    {
        return None;
    }

    let mut gaps = vec![Gap::Original(0); pieces.len()];
    let mut protected = Vec::new();
    let mut token_start = 0;
    let mut piece_start = 0;
    for end in ends {
        while pieces[piece_start].spacing == Spacing::Comment {
            piece_start += 1;
        }
        let count = pieces[piece_start..]
            .partition_point(|piece| piece.span.start <= tokens[end].span.start);
        let piece_end = piece_start + count;
        let statement_pieces = &pieces[piece_start..piece_end];
        let statement_gaps = &mut gaps[piece_start..piece_end];
        let statement = &tokens[token_start..=end];
        let layout_sensitive = may_depend_on_indentation(statement);
        let indent = if !layout_sensitive && count == statement.len() {
            reflow_statement(source, statement, statement_pieces, statement_gaps);
            0
        } else {
            let lines = &original[token_start..=end];
            let levels = ranked_indentation(lines);
            let previous_end = pieces[..piece_start]
                .last()
                .map_or(0, |piece| piece.span.end);
            statement_gaps
                .iter_mut()
                .zip(original_gaps(
                    source,
                    statement_pieces,
                    previous_end,
                    Some(&levels),
                ))
                .for_each(|(gap, original)| *gap = original);
            remap_indentation(lines[0].indent, Some(&levels))
        };
        if layout_sensitive {
            protected.push(token_start..=end);
        }
        gaps[piece_start] = Gap::Statement(indent);
        token_start = end + 1;
        piece_start = piece_end;
    }

    let formatted = render(source, pieces, gaps);
    let after = checked_layout(source, tokens, comments, original, &formatted)?;
    for range in protected {
        let before = &original[range.clone()];
        let after = &after[range];
        let before_widths = ranked_indentation(before);
        let after_widths = ranked_indentation(after);
        if before
            .iter()
            .zip(after)
            .enumerate()
            .any(|(index, (old, new))| {
                (index > 0 && old.starts_line != new.starts_line)
                    || remap_indentation(old.indent, Some(&before_widths))
                        != remap_indentation(new.indent, Some(&after_widths))
            })
        {
            return None;
        }
    }
    Some(formatted)
}

fn reflow_statement(source: &str, tokens: &[Token<'_>], pieces: &[Piece], gaps: &mut [Gap]) {
    gaps.fill(Gap::Inline);
    let mut separators = top_level(tokens, |kind| {
        matches!(kind, TokenKind::Comma | TokenKind::Semicolon)
    })
    .peekable();
    if let Some(first) = separators.next()
        && separators.peek().is_some()
    {
        let starts_with_pattern = first > 0 && ends_pattern(&tokens[first - 1].kind);
        let arm_indent = if starts_with_pattern { 0 } else { INDENT };
        for index in std::iter::once(first).chain(separators) {
            if clause_separator(tokens, index) {
                gaps[index + 1] = Gap::Line(arm_indent);
            } else if index > 0 && !ends_pattern(&tokens[index - 1].kind) {
                gaps[index + 1] = Gap::Line(INDENT);
            }
        }
    }

    let mut width = 0;
    let mut previous: Option<Piece> = None;
    for (&piece, &gap) in pieces.iter().zip(gaps.iter()) {
        if let Gap::Line(indent) = gap {
            width = indent;
        } else if let Some(previous) = previous {
            let original = &source[previous.span.end..piece.span.start];
            width += usize::from(space_between(previous.spacing, piece.spacing, original));
        }
        width += source[piece.span.range()].chars().count();
        if width > REFLOW_WIDTH {
            wrap_statement(source, tokens, pieces, gaps);
            return;
        }
        previous = Some(piece);
    }
}

struct WrapToken {
    space: bool,
    width: usize,
    chunk_width: usize,
    group_width: usize,
}

fn wrap_tokens(source: &str, tokens: &[Token<'_>], pieces: &[Piece]) -> Vec<WrapToken> {
    let mut widths: Vec<WrapToken> = Vec::with_capacity(tokens.len());
    let mut open_groups = Vec::new();
    let mut column = 0;
    for (index, piece) in pieces.iter().enumerate() {
        let space = index > 0 && {
            let previous = pieces[index - 1];
            let original = &source[previous.span.end..piece.span.start];
            space_between(previous.spacing, piece.spacing, original)
        };
        column += usize::from(space);
        let width = source[piece.span.range()].chars().count();
        widths.push(WrapToken {
            space,
            width,
            chunk_width: width,
            group_width: 0,
        });
        match tokens[index].kind {
            TokenKind::OpenParen | TokenKind::OpenBracket => open_groups.push((index, column)),
            TokenKind::CloseParen | TokenKind::CloseBracket(_) => {
                if let Some((open, start)) = open_groups.pop() {
                    widths[open].group_width = column + width - start;
                }
            }
            _ => (),
        }
        column += width;
    }
    // Tokens that touch in the output form an unbreakable chunk.
    for next in (1..widths.len()).rev() {
        if !widths[next].space {
            widths[next - 1].chunk_width += widths[next].chunk_width;
        }
    }
    widths
}

fn wrap_statement(source: &str, tokens: &[Token<'_>], pieces: &[Piece], gaps: &mut [Gap]) {
    struct Scope {
        indent: usize,
        arm: usize,
        expanded: bool,
        is_list: bool,
        first_comma: bool,
    }

    let widths = wrap_tokens(source, tokens, pieces);
    let mut scopes = vec![Scope {
        indent: 0,
        arm: 0,
        expanded: true,
        is_list: false,
        first_comma: true,
    }];
    let mut column = 0;
    let mut line_indent = 0;
    let mut pending_break = None;
    let mut previous_ends_pattern = false;
    for (index, (token, width)) in tokens.iter().zip(widths).enumerate() {
        let root = scopes.len() == 1;
        let scope = scopes.last_mut().unwrap();
        let planned = pending_break.take().filter(|_| width.space);
        let wrap = width.space && column + 1 + width.chunk_width > REFLOW_WIDTH;
        let indent = planned.or_else(|| wrap.then_some(scope.indent + INDENT));
        gaps[index] = if let Some(indent) = indent {
            line_indent = indent;
            column = indent;
            Gap::Line(indent)
        } else {
            column += usize::from(width.space);
            Gap::Inline
        };
        column += width.width;

        let mut pattern = ends_pattern(&token.kind);
        match token.kind {
            TokenKind::OpenParen | TokenKind::OpenBracket => {
                scopes.push(Scope {
                    indent: line_indent,
                    arm: line_indent,
                    expanded: line_indent + width.group_width > REFLOW_WIDTH,
                    is_list: matches!(token.kind, TokenKind::OpenBracket),
                    first_comma: true,
                });
            }
            TokenKind::CloseParen | TokenKind::CloseBracket(_) if !root => {
                scopes.pop();
                pattern |= matches!(token.kind, TokenKind::CloseParen) && previous_ends_pattern;
            }
            TokenKind::Comma | TokenKind::Semicolon if scope.expanded && !scope.is_list => {
                if clause_separator(tokens, index) {
                    scope.indent = scope.arm;
                } else if previous_ends_pattern {
                    scope.arm = scope.indent;
                    scope.indent += INDENT;
                } else if root && scope.first_comma {
                    scope.indent += INDENT;
                    scope.arm = scope.indent;
                }
                scope.first_comma = false;
                pending_break = Some(scope.indent);
            }
            _ => (),
        }
        previous_ends_pattern = pattern;
    }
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

fn render(source: &str, pieces: &[Piece], gaps: impl IntoIterator<Item = Gap>) -> String {
    let mut formatted = String::with_capacity(source.len());
    let mut previous: Option<Piece> = None;
    for (&piece, style) in pieces.iter().zip(gaps) {
        let start = previous.map_or(0, |previous| previous.span.end);
        let gap = &source[start..piece.span.start];
        if unusual_whitespace(gap) {
            formatted.push_str(gap);
        } else {
            let original_break = gap.rsplit_once('\n');
            let (newline, indent) = match style {
                Gap::Original(indent) => (original_break.is_some(), indent),
                Gap::Inline => (false, 0),
                Gap::Line(indent) => (true, indent),
                Gap::Statement(indent) => (
                    original_break.is_some()
                        || previous.is_some_and(|piece| piece.spacing != Spacing::Comment),
                    indent,
                ),
            };
            if newline || previous.is_none() {
                if previous.is_some() {
                    formatted.push('\n');
                    if !matches!(style, Gap::Line(_))
                        && original_break.is_some_and(|(before, _)| before.contains('\n'))
                    {
                        formatted.push('\n');
                    }
                }
                formatted.extend(std::iter::repeat_n(' ', indent));
            } else if previous
                .is_some_and(|previous| space_between(previous.spacing, piece.spacing, gap))
            {
                formatted.push(' ');
            }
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

fn original_gaps<'a>(
    source: &'a str,
    pieces: &'a [Piece],
    mut previous_end: usize,
    levels: Option<&'a [(usize, usize)]>,
) -> impl Iterator<Item = Gap> + 'a {
    pieces.iter().map(move |piece| {
        let whitespace = &source[previous_end..piece.span.start];
        previous_end = piece.span.end;
        let indent = whitespace.rsplit('\n').next().unwrap();
        Gap::Original(remap_indentation(leading_indentation(indent), levels))
    })
}

fn remap_indentation(width: usize, levels: Option<&[(usize, usize)]>) -> usize {
    levels.map_or(width, |levels| {
        levels[levels
            .partition_point(|&(old, _)| old <= width)
            .saturating_sub(1)]
        .1
    })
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

fn ranked_indentation(layout: &[Line]) -> Vec<(usize, usize)> {
    let mut widths: Vec<_> = layout.iter().map(|line| line.indent).collect();
    widths.sort_unstable();
    widths.dedup();
    widths
        .into_iter()
        .enumerate()
        .map(|(level, width)| (width, level * INDENT))
        .collect()
}

fn checked_layout(
    before: &str,
    tokens: &[Token<'_>],
    comments: &[Span],
    original: &[Line],
    after: &str,
) -> Option<Vec<Line>> {
    let (mut formatted_tokens, formatted_comments) = tokenize_with_comments(after).ok()?;
    formatted_tokens.pop(); // End
    if tokens.len() != formatted_tokens.len() || comments.len() != formatted_comments.len() {
        return None;
    }
    if !tokens.iter().zip(&formatted_tokens).all(|(old, new)| {
        old.kind == new.kind && before[old.span.range()] == after[new.span.range()]
    }) || !comments
        .iter()
        .zip(&formatted_comments)
        .all(|(old, new)| before[old.range()] == after[new.range()])
    {
        return None;
    }
    let formatted = layout(after, &formatted_tokens, &formatted_comments);
    original
        .iter()
        .zip(&formatted)
        .all(|(old, new)| old.joins_dash == new.joins_dash)
        .then_some(formatted)
}

#[cfg(test)]
mod tests {
    use super::format;

    #[test]
    fn reflows_equivalent_statements_to_the_same_layout() {
        let packed =
            "(bu doğruluğun) durumu, bu doğruysa, 5; değilse, 7. (1'le 2'nin toplamını) yaz.";
        let spread = "\t(bu doğruluğun) durumu,\n       bu doğruysa,\n         5;\n     değilse,\n       7.\n    (1'le\n   2'nin toplamını)\n        yaz.\n";
        let expected = "(bu doğruluğun) durumu,\n  bu doğruysa, 5;\n  değilse, 7.\n(1'le 2'nin toplamını) yaz.\n";
        for input in [packed, spread, expected] {
            assert_eq!(format(input).unwrap(), expected);
        }
    }

    #[test]
    fn preserves_nested_match_layout_across_statement_boundaries() {
        let expected = "1 yaz.\nyanlış doğruysa,\n  0'ı yaz;\nyanlışsa,\n  yanlış yanlışsa,\n    11'i yaz;\n  değilse,\n    12'yi yaz.\n";
        let input = "   1 yaz. yanlış doğruysa,\n      0'ı yaz;\n   yanlışsa,\n      yanlış yanlışsa,\n          11'i yaz;\n      değilse,\n          12'yi yaz.\n";
        assert_eq!(format(input).unwrap(), expected);
        assert_eq!(format(expected).unwrap(), expected);
    }

    #[test]
    fn keeps_wrapping_when_compacting_would_make_a_long_line() {
        let first = "\"abcdefghijklmnopqrstuvwxyz ABCDEFGHIJKLMNOPQRSTUVWXYZ\"";
        let second = "\"ABCDEFGHIJKLMNOPQRSTUVWXYZ abcdefghijklmnopqrstuvwxyz\"";
        let input = format!("     {first}\n         {second} yaz.\n");
        let expected = format!("{first}\n  {second} yaz.\n");
        assert_eq!(format(&input).unwrap(), expected);
        assert_eq!(format(&expected).unwrap(), expected);
    }

    #[test]
    fn long_parenthesized_matches_use_fixed_wrapping_and_indentation() {
        let source = concat!(
            "(metin dizgenin) (dizin tam-sayıda) (durum ad-okumayla) (ad-parçası ad-okuma),\n",
            "  (metnin dizinde öğesi) harfin varlığıysa,\n",
            "    (durum (o-anahtar'dan o-genişlik'le o-puan biçimine) kayıtların tarama-durumuysa,\n",
            "    ((dizinin artırımına) sonraki dersek,\n",
            "    ((harfin tam-sayı-haliyle) 64'ün farkına) basamak dersek,\n",
            "    (basamağın 1'den küçüklüğü) doğruysa,\n",
            "      metnin sonrakide durumla ad-parçası;\n",
            "    değilse,\n",
            "      metnin sonrakide ((0'dan 0'la 0 biçimine) ((o-anahtar'dan o-genişlik'le o-puan biçiminin) kayıtlara ekinin) tarama-durumuyla) ad-parçası));\n",
            "  yokluksa, durumdur.\n",
        );
        let shifted = format!(
            "\n{}",
            source.replace("    (durum (", "            (durum (")
        );
        let packed = source.split_whitespace().collect::<Vec<_>>().join(" ");
        let formatted = format(source).unwrap();
        assert_eq!(format(&shifted).unwrap(), formatted);
        assert_eq!(format(&packed).unwrap(), formatted);
        assert_eq!(format(&formatted).unwrap(), formatted);
        assert!(formatted.contains("\n    (durum ("));
        assert!(formatted.lines().all(|line| line.chars().count() <= 100));
    }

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
