use std::ops::Range;

/// Half-open byte range in a UTF-8 source buffer.
use serde::{Deserialize, Serialize};

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash, Deserialize, Serialize)]
pub struct Span {
    pub start: usize,
    pub end: usize,
}

impl Span {
    pub fn new(start: usize, end: usize) -> Self {
        debug_assert!(start <= end);
        Self { start, end }
    }

    pub fn cover(self, other: Self) -> Self {
        Self::new(self.start.min(other.start), self.end.max(other.end))
    }

    pub fn range(self) -> Range<usize> {
        self.start..self.end
    }
}

/// An LSP position, using zero-based lines and UTF-16 columns.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Position {
    pub line: usize,
    pub character: usize,
}

#[derive(Debug, Clone)]
pub struct LineIndex {
    starts: Vec<usize>,
}

impl LineIndex {
    pub fn new(source: &str) -> Self {
        let mut starts = vec![0];
        let mut bytes = source.bytes().enumerate().peekable();
        while let Some((offset, byte)) = bytes.next() {
            match byte {
                b'\r' if bytes.peek().is_some_and(|(_, next)| *next == b'\n') => (),
                b'\r' | b'\n' => starts.push(offset + 1),
                _ => (),
            }
        }
        Self { starts }
    }

    pub fn offset(&self, source: &str, position: Position) -> usize {
        let Some(&start) = self.starts.get(position.line) else {
            return source.len();
        };
        let end = self.line_end(source, position.line);
        let mut units = 0;
        for (offset, ch) in source[start..end].char_indices() {
            units += ch.len_utf16();
            if units > position.character {
                return start + offset;
            }
        }
        end
    }

    pub fn position(&self, source: &str, offset: usize) -> Position {
        let offset = source.floor_char_boundary(offset.min(source.len()));
        let line = self.starts.partition_point(|&start| start <= offset) - 1;
        let end = offset.min(self.line_end(source, line));
        Position {
            line,
            character: source[self.starts[line]..end].encode_utf16().count(),
        }
    }

    fn line_end(&self, source: &str, line: usize) -> usize {
        let Some(&next) = self.starts.get(line + 1) else {
            return source.len();
        };
        let bytes = source.as_bytes();
        if bytes[next - 1] == b'\n' && next > 1 && bytes[next - 2] == b'\r' {
            next - 2
        } else {
            next - 1
        }
    }
}

pub fn format_document(source: &str) -> String {
    let mut formatted = String::with_capacity(source.len() + 1);
    for line in source.split_terminator('\n') {
        formatted.push_str(line.trim_end());
        formatted.push('\n');
    }
    formatted
}
