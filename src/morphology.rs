//! Bidirectional lookup of Kip's bundled TRmorph dictionary.
use std::collections::{BTreeSet, HashMap};
use std::io::{self, Read};
use std::num::NonZeroU32;
use std::ops::Range;
use std::sync::OnceLock;

use flate2::read::GzDecoder;

use crate::ast::Case;

const EPSILON: u16 = 0;
const UNKNOWN: u16 = 1;
const IDENTITY: u16 = 2;
const RESULT_LIMIT: usize = 50;

#[derive(Debug, Clone, Copy)]
struct Arc {
    upper: u16,
    lower: u16,
    target: u32,
}

#[derive(Debug)]
struct State {
    first_arc: u32,
    accepts: bool,
    index: Option<NonZeroU32>,
}

#[derive(Debug, Default)]
struct ArcIndex {
    upper: HashMap<u16, Vec<u32>>,
    lower: HashMap<u16, Vec<u32>>,
}

enum ArcCursor<'a> {
    Consecutive(Range<u32>),
    Indexed([&'a [u32]; 3]),
}

impl Iterator for ArcCursor<'_> {
    type Item = u32;

    fn next(&mut self) -> Option<u32> {
        match self {
            Self::Consecutive(range) => range.next(),
            Self::Indexed(streams) => {
                let mut lowest = None;
                for (stream, items) in streams.iter().enumerate() {
                    if let Some(&index) = items.first()
                        && lowest.is_none_or(|(_, previous)| index < previous)
                    {
                        lowest = Some((stream, index));
                    }
                }
                let (stream, index) = lowest?;
                streams[stream] = &streams[stream][1..];
                Some(index)
            }
        }
    }
}

#[derive(Debug, Default)]
struct TrieNode {
    symbol: Option<u16>,
    children: HashMap<char, usize>,
}

#[derive(Debug, Clone, Copy)]
enum Direction {
    Up,
    Down,
}

#[derive(Default)]
pub(crate) struct TraversalScratch {
    active: Vec<Visit>,
}

#[derive(Clone, Copy, Default)]
struct Visit(usize);

impl Visit {
    fn enter(self, token: usize) -> Option<Self> {
        const COUNT_MASK: usize = 0b11;
        // A token occupies at least four bytes in the token vector, so its
        // index fits while leaving two bits for the visit count.
        let token = token << 2;
        let visit = if self.0 & !COUNT_MASK == token {
            self.0 + 1
        } else {
            token | 1
        };
        (visit & COUNT_MASK != 3).then_some(Self(visit))
    }
}

impl TraversalScratch {
    pub(crate) fn analyze(&mut self, dictionary: &Morphology, surface: &str) -> Vec<String> {
        dictionary.apply(surface, Direction::Up, &mut self.active)
    }

    pub(crate) fn generate(&mut self, dictionary: &Morphology, analysis: &str) -> Vec<String> {
        dictionary.apply(analysis, Direction::Down, &mut self.active)
    }
}

/// A flag-free transducer in the Foma 1.0 format used by TRmorph.
#[derive(Debug)]
pub struct Morphology {
    alphabet: Vec<String>,
    trie: Vec<TrieNode>,
    states: Vec<State>,
    arcs: Vec<Arc>,
    indices: Vec<ArcIndex>,
}

impl Morphology {
    pub fn bundled() -> io::Result<&'static Self> {
        static BUNDLED: OnceLock<Result<Morphology, String>> = OnceLock::new();
        BUNDLED
            .get_or_init(|| {
                Self::from_gzip(&include_bytes!("../vendor/trmorph.fst")[..])
                    .map_err(|error| error.to_string())
            })
            .as_ref()
            .map_err(|message| io::Error::new(io::ErrorKind::InvalidData, message.clone()))
    }

    pub fn from_gzip(reader: impl Read) -> io::Result<Self> {
        let mut text = String::new();
        GzDecoder::new(reader).read_to_string(&mut text)?;
        Self::parse(&text)
    }

    fn parse(text: &str) -> io::Result<Self> {
        let mut lines = text.split_terminator('\n');
        if lines.next() != Some("##foma-net 1.0##") || lines.next() != Some("##props##") {
            return Err(invalid("missing Foma header"));
        }
        let properties = lines
            .next()
            .ok_or_else(|| invalid("missing Foma properties"))?;
        let mut fields = properties.split_ascii_whitespace();
        let [arity, arc_count, state_count] = [
            next_count(&mut fields)?,
            next_count(&mut fields)?,
            next_count(&mut fields)?,
        ];
        if !matches!(arity, 1 | 2)
            || state_count == 0
            || state_count > text.len()
            || arc_count > text.len()
            || lines.next() != Some("##sigma##")
        {
            return Err(invalid("invalid Foma properties or alphabet header"));
        }

        let mut alphabet: Vec<Option<String>> = Vec::new();
        let mut trie = vec![TrieNode::default()];
        loop {
            let line = lines
                .next()
                .ok_or_else(|| invalid("missing Foma state table"))?;
            if line == "##states##" {
                break;
            }
            if line.is_empty() {
                continue;
            }
            let (index, symbol) = line
                .split_once(' ')
                .ok_or_else(|| invalid("invalid Foma symbol"))?;
            let id: u16 = index
                .parse()
                .map_err(|_| invalid("invalid Foma symbol number"))?;
            let symbol = if symbol.is_empty() { "\n" } else { symbol };
            if is_flag(symbol) {
                return Err(invalid(
                    "TRmorph dictionaries with flag diacritics are unsupported",
                ));
            }
            if alphabet.len() <= usize::from(id) {
                alphabet.resize(usize::from(id) + 1, None);
            }
            if alphabet[usize::from(id)]
                .replace(symbol.to_owned())
                .is_some()
            {
                return Err(invalid("duplicate Foma symbol number"));
            }
            if id > IDENTITY {
                insert_symbol(&mut trie, id, symbol);
            }
        }

        let mut states = Vec::with_capacity(state_count + 1);
        let mut arcs = Vec::with_capacity(arc_count);
        let mut sentinel = false;
        for line in lines.by_ref() {
            let (values, count) = state_fields(line)?;
            let (state, arc) = match &values[..count] {
                [-1, -1, -1, -1, -1] => {
                    sentinel = true;
                    break;
                }
                &[state, upper, lower, target, accepts] => {
                    (Some((state, accepts)), Some((upper, lower, target)))
                }
                &[state, -1, -1, accepts] => (Some((state, accepts)), None),
                &[state, same, target, accepts] => {
                    (Some((state, accepts)), Some((same, same, target)))
                }
                &[upper, lower, target] => (None, Some((upper, lower, target))),
                &[same, target] => (None, Some((same, same, target))),
                _ => return Err(invalid("invalid Foma state record")),
            };
            if let Some((index, accepts)) = state {
                if usize::try_from(index).ok() != Some(states.len())
                    || states.len() >= state_count
                    || !matches!(accepts, 0 | 1)
                {
                    return Err(invalid("invalid Foma state number or acceptance bit"));
                }
                states.push(State {
                    first_arc: arcs.len() as u32,
                    accepts: accepts == 1,
                    index: None,
                });
            }
            if let Some((upper, lower, target)) = arc {
                let get_label = |label| {
                    u16::try_from(label)
                        .ok()
                        .filter(|&id| {
                            id <= IDENTITY
                                || alphabet.get(usize::from(id)).is_some_and(Option::is_some)
                        })
                        .ok_or_else(|| invalid("invalid Foma arc symbol"))
                };
                if states.is_empty() || arcs.len() >= arc_count {
                    return Err(invalid("unexpected Foma arc"));
                }
                let target = u32::try_from(target)
                    .ok()
                    .filter(|&id| (id as usize) < state_count)
                    .ok_or_else(|| invalid("invalid Foma arc target"))?;
                arcs.push(Arc {
                    upper: get_label(upper)?,
                    lower: get_label(lower)?,
                    target,
                });
            }
        }
        if !sentinel || arcs.len() != arc_count || states.len() != state_count {
            return Err(invalid("incomplete Foma state table"));
        }
        let mut end = lines.next();
        if end == Some("##cmatrix##") {
            end = lines.find(|line| line.starts_with('#'));
        }
        if end != Some("##end##") {
            return Err(invalid("missing Foma end marker"));
        }
        states.push(State {
            first_arc: arcs.len() as u32,
            accepts: false,
            index: None,
        });

        let mut indices = Vec::new();
        for state in 0..state_count {
            let start = states[state].first_arc;
            let end = states[state + 1].first_arc;
            if end - start >= 20 {
                let mut index = ArcIndex::default();
                for arc_number in start..end {
                    let arc = &arcs[arc_number as usize];
                    index.upper.entry(arc.upper).or_default().push(arc_number);
                    index.lower.entry(arc.lower).or_default().push(arc_number);
                }
                indices.push(index);
                states[state].index = NonZeroU32::new(indices.len() as u32);
            }
        }

        Ok(Self {
            alphabet: alphabet
                .into_iter()
                .map(Option::unwrap_or_default)
                .collect(),
            trie,
            states,
            arcs,
            indices,
        })
    }

    /// Find possible morphological analyses of a surface form, in dictionary order.
    pub fn analyze(&self, surface: &str) -> Vec<String> {
        TraversalScratch::default().analyze(self, surface)
    }

    /// Realize a morphological analysis as possible surface forms, in dictionary order.
    pub fn generate(&self, analysis: &str) -> Vec<String> {
        TraversalScratch::default().generate(self, analysis)
    }

    fn tokenize<'a>(&self, mut input: &'a str) -> Vec<(u16, &'a str)> {
        let mut tokens = Vec::new();
        while !input.is_empty() {
            let mut node = 0;
            let mut matched = None;
            let mut chars = input.char_indices();
            let first = chars.next().expect("nonempty input").1;
            for (offset, ch) in std::iter::once((0, first)).chain(chars) {
                let Some(&next) = self.trie[node].children.get(&ch) else {
                    break;
                };
                node = next;
                if let Some(symbol) = self.trie[node].symbol {
                    matched = Some((symbol, offset + ch.len_utf8()));
                }
            }
            let (mut symbol, mut end) = matched.unwrap_or((IDENTITY, first.len_utf8()));
            for ch in input[end..].chars() {
                if !matches!(ch, '\u{0300}'..='\u{036f}') {
                    break;
                }
                symbol = IDENTITY;
                end += ch.len_utf8();
            }
            let (token, rest) = input.split_at(end);
            tokens.push((symbol, token));
            input = rest;
        }
        tokens
    }

    fn apply(&self, input: &str, direction: Direction, active: &mut Vec<Visit>) -> Vec<String> {
        struct Frame<'a> {
            state: usize,
            token: usize,
            arcs: ArcCursor<'a>,
            restore_length: usize,
            previous_visit: Visit,
        }

        let tokens = self.tokenize(input);
        let mut results = Vec::new();
        let mut output = String::with_capacity(input.len());
        // Input only advances along a path, so the latest visit to a state
        // counts all active visits to it at the current token.
        active.resize(self.states.len(), Visit::default());
        active[0] = Visit(1);
        let mut stack = vec![Frame {
            state: 0,
            token: 0,
            arcs: self.arc_cursor(0, tokens.first().map(|(id, _)| *id), direction),
            restore_length: 0,
            previous_visit: Visit::default(),
        }];
        if self.states[0].accepts && tokens.is_empty() {
            results.push(String::new());
        }
        while let Some(frame) = stack.last_mut() {
            let Some(arc_number) = frame.arcs.next() else {
                active[frame.state] = frame.previous_visit;
                output.truncate(frame.restore_length);
                stack.pop();
                continue;
            };

            let arc = self.arcs[arc_number as usize];
            let (read, write) = match direction {
                Direction::Up => (arc.lower, arc.upper),
                Direction::Down => (arc.upper, arc.lower),
            };
            let token = tokens.get(frame.token);
            let consumed = match (read, token) {
                (EPSILON, _) => 0,
                (UNKNOWN, Some((IDENTITY, _))) => 1,
                (label, Some((symbol, _))) if label == *symbol => 1,
                _ => continue,
            };
            let next_token = frame.token + consumed;
            let destination = arc.target as usize;
            let previous_visit = active[destination];
            let Some(visit) = previous_visit.enter(next_token) else {
                continue;
            };
            active[destination] = visit;

            let restore_length = output.len();
            match write {
                EPSILON => (),
                UNKNOWN => output.push('?'),
                IDENTITY => {
                    if let Some((_, original)) = token {
                        output.push_str(original);
                    }
                }
                symbol => output.push_str(&self.alphabet[usize::from(symbol)]),
            }
            if next_token == tokens.len() && self.states[destination].accepts {
                results.push(output.clone());
                if results.len() == RESULT_LIMIT {
                    // The next lookup reuses this buffer. Restore the states
                    // that would otherwise be cleared during backtracking.
                    active[destination] = previous_visit;
                    for frame in stack.iter().rev() {
                        active[frame.state] = frame.previous_visit;
                    }
                    break;
                }
            }
            stack.push(Frame {
                state: destination,
                token: next_token,
                arcs: self.arc_cursor(
                    destination,
                    tokens.get(next_token).map(|(id, _)| *id),
                    direction,
                ),
                restore_length,
                previous_visit,
            });
        }
        results
    }

    fn arc_cursor(&self, state: usize, symbol: Option<u16>, direction: Direction) -> ArcCursor<'_> {
        let Some(index) = self.states[state].index else {
            return ArcCursor::Consecutive(
                self.states[state].first_arc..self.states[state + 1].first_arc,
            );
        };
        let index = &self.indices[index.get() as usize - 1];
        let arcs = match direction {
            Direction::Up => &index.lower,
            Direction::Down => &index.upper,
        };
        let lookup = |id| arcs.get(&id).map_or(&[][..], Vec::as_slice);
        ArcCursor::Indexed([
            lookup(EPSILON),
            symbol.map_or(&[], lookup),
            if symbol == Some(IDENTITY) {
                lookup(UNKNOWN)
            } else {
                &[]
            },
        ])
    }

    pub fn suggest_spelling(&self, word: &str) -> Vec<String> {
        const ALPHABET: &str = "abcçdefgğhıijklmnoöprsştuüvyzqwx";
        if word.is_empty() {
            return Vec::new();
        }
        let mut candidates = BTreeSet::new();
        let mut chars = word.char_indices().peekable();
        while let Some((index, ch)) = chars.next() {
            let prefix = &word[..index];
            let suffix = &word[index + ch.len_utf8()..];
            candidates.insert([prefix, suffix].concat());
            if let Some(&(_, next)) = chars.peek() {
                candidates.insert(format!("{prefix}{next}{ch}{}", &suffix[next.len_utf8()..]));
            }
            for letter in ALPHABET.chars() {
                candidates.insert(format!("{prefix}{letter}{ch}{suffix}"));
                if letter != ch {
                    candidates.insert(format!("{prefix}{letter}{suffix}"));
                }
            }
        }
        for letter in ALPHABET.chars() {
            candidates.insert(format!("{word}{letter}"));
        }
        self.validate_suggestions(candidates)
    }

    pub fn suggest_shorter_inflections(&self, mut word: &str) -> Vec<String> {
        const SUFFIXES: [&str; 24] = [
            "nının", "ninin", "nunun", "nünün", "ının", "inin", "unun", "ünün", "nın", "nin",
            "nun", "nün", "den", "dan", "ten", "tan", "ın", "in", "un", "ün", "de", "da", "te",
            "ta",
        ];
        let mut candidates = BTreeSet::new();
        for _ in 0..4 {
            let Some(stem) = SUFFIXES.iter().find_map(|suffix| word.strip_suffix(suffix)) else {
                break;
            };
            if stem.chars().take(2).count() < 2 {
                break;
            }
            candidates.insert(stem.to_owned());
            word = stem;
        }
        self.validate_suggestions(candidates)
    }

    fn validate_suggestions(&self, candidates: BTreeSet<String>) -> Vec<String> {
        candidates
            .into_iter()
            .filter(|candidate| !self.analyze(candidate).is_empty())
            .take(RESULT_LIMIT)
            .collect()
    }
}

fn invalid(message: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message)
}

fn next_count<'a>(fields: &mut impl Iterator<Item = &'a str>) -> io::Result<usize> {
    fields
        .next()
        .and_then(|field| field.parse::<u32>().ok())
        .map(|value| value as usize)
        .ok_or_else(|| invalid("invalid Foma count"))
}

fn state_fields(line: &str) -> io::Result<([i32; 5], usize)> {
    let mut fields = [0; 5];
    let mut count = 0;
    for field in line.split_ascii_whitespace() {
        let slot = fields
            .get_mut(count)
            .ok_or_else(|| invalid("too many Foma state fields"))?;
        *slot = field
            .parse()
            .map_err(|_| invalid("invalid Foma state field"))?;
        count += 1;
    }
    Ok((fields, count))
}

fn is_flag(symbol: &str) -> bool {
    matches!(
        symbol.as_bytes(),
        [
            b'@',
            b'P' | b'N' | b'R' | b'D' | b'U' | b'C',
            b'.',
            ..,
            b'@'
        ]
    )
}

fn insert_symbol(trie: &mut Vec<TrieNode>, id: u16, text: &str) {
    let mut node = 0;
    for ch in text.chars() {
        node = match trie[node].children.get(&ch) {
            Some(&index) => index,
            None => {
                let index = trie.len();
                trie.push(TrieNode::default());
                trie[node].children.insert(ch, index);
                index
            }
        };
    }
    trie[node].symbol = Some(id);
}

/// Strip only trailing case tags, preserving the lexical and derivation tags.
pub fn strip_case_tags(mut analysis: &str) -> &str {
    while let Some(stripped) = Case::ANALYSIS_ORDER
        .into_iter()
        .find_map(|case| analysis.strip_suffix(case.tag()))
    {
        analysis = stripped;
    }
    analysis
}
