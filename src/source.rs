use std::fs::{self, File, OpenOptions};
use std::io::{self, BufWriter, Write};
use std::ops::Range;
use std::sync::atomic::{AtomicU64, Ordering};
use std::{fmt, path::Path};

#[cfg(kip_frontend)]
use serde::{Deserialize, Serialize};

/// Half-open byte range in a UTF-8 source buffer.
#[cfg_attr(kip_frontend, derive(Deserialize, Serialize))]
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Span {
    pub start: usize,
    pub end: usize,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Language {
    #[default]
    Turkish,
    English,
}

impl Language {
    pub fn text(self, turkish: &'static str, english: &'static str) -> &'static str {
        match self {
            Self::Turkish => turkish,
            Self::English => english,
        }
    }
}

pub(crate) fn display_location(
    f: &mut fmt::Formatter<'_>,
    path: &Path,
    location: Option<(&str, Span)>,
) -> fmt::Result {
    write!(f, "{}", path.display())?;
    if let Some((source, span)) = location {
        let (line, column) = line_column(source, span.start);
        write!(f, ":{line}:{column}")?;
    }
    f.write_str(": ")
}

pub(crate) fn line_column(source: &str, offset: usize) -> (usize, usize) {
    let prefix = &source[..source.floor_char_boundary(offset.min(source.len()))];
    let line = prefix.bytes().filter(|&byte| byte == b'\n').count() + 1;
    let column = prefix
        .rsplit('\n')
        .next()
        .unwrap_or_default()
        .chars()
        .count()
        + 1;
    (line, column)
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
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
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

pub(crate) fn write_file_atomic(
    path: &Path,
    write: impl FnOnce(&mut BufWriter<File>) -> io::Result<()>,
) -> io::Result<()> {
    static WRITES: AtomicU64 = AtomicU64::new(0);
    let suffix = WRITES.fetch_add(1, Ordering::Relaxed);
    let temporary = path.with_extension(format!("{}.{suffix}.tmp", std::process::id()));
    let mut file = BufWriter::new(
        OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(&temporary)?,
    );
    let result = write(&mut file).and_then(|()| file.flush());
    drop(file);
    let result = result.and_then(|()| fs::rename(&temporary, path));
    if result.is_err() {
        let _ = fs::remove_file(temporary);
    }
    result
}
