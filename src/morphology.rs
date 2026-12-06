//! Bidirectional lookup of Kip's bundled TRmorph dictionary.
use std::collections::{BTreeSet, HashMap};
use std::io::{self, Read};
use std::num::NonZeroU32;
use std::ops::Range;
use std::sync::OnceLock;

mod table;

use table::{Arc, State, Table};

use crate::ast::Case;

const EPSILON: u16 = 0;
const UNKNOWN: u16 = 1;
const IDENTITY: u16 = 2;
const RESULT_LIMIT: usize = 50;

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
    dead: DeadPaths,
}

#[derive(Default)]
struct DeadPaths {
    positions: Vec<u64>,
    touched: Vec<usize>,
}

impl DeadPaths {
    fn contains(&self, state: usize, token: usize) -> bool {
        self.positions[state] & (1u64 << token) != 0
    }

    fn insert(&mut self, state: usize, token: usize) {
        let positions = &mut self.positions[state];
        if *positions == 0 {
            self.touched.push(state);
        }
        *positions |= 1u64 << token;
    }

    fn clear(&mut self) {
        for state in self.touched.drain(..) {
            self.positions[state] = 0;
        }
    }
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
        dictionary.apply::<false>(surface, Direction::Up, self)
    }

    pub(crate) fn generate(&mut self, dictionary: &Morphology, analysis: &str) -> Vec<String> {
        dictionary.apply::<true>(analysis, Direction::Down, self)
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
                Table::decode(include_bytes!(concat!(env!("OUT_DIR"), "/trmorph.bin")))
                    .map(Self::from_table)
                    .map_err(|error| error.to_string())
            })
            .as_ref()
            .map_err(|message| io::Error::new(io::ErrorKind::InvalidData, message.clone()))
    }

    pub fn from_gzip(reader: impl Read) -> io::Result<Self> {
        Table::from_gzip(reader).map(Self::from_table)
    }

    fn from_table(
        Table {
            alphabet,
            mut states,
            arcs,
        }: Table,
    ) -> Self {
        let mut trie = vec![TrieNode::default()];
        for (id, symbol) in alphabet.iter().enumerate().skip(usize::from(IDENTITY) + 1) {
            if !symbol.is_empty() {
                insert_symbol(&mut trie, id as u16, symbol);
            }
        }
        let state_count = states.len() - 1;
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

        Self {
            alphabet,
            trie,
            states,
            arcs,
            indices,
        }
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

    fn apply<const MEMOIZE: bool>(
        &self,
        input: &str,
        direction: Direction,
        scratch: &mut TraversalScratch,
    ) -> Vec<String> {
        struct Frame<'a> {
            state: usize,
            token: usize,
            arcs: ArcCursor<'a>,
            restore_length: usize,
            previous_visit: Visit,
            entered_at: u8,
            blocked: bool,
        }

        let tokens = self.tokenize(input);
        let TraversalScratch { active, dead } = scratch;
        let memoize = MEMOIZE && tokens.len() < 64;
        if memoize {
            dead.positions.resize(self.states.len(), 0);
        }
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
            entered_at: 0,
            blocked: false,
        }];
        if self.states[0].accepts && tokens.is_empty() {
            results.push(String::new());
        }
        while let Some(frame) = stack.last_mut() {
            let Some(arc_number) = frame.arcs.next() else {
                active[frame.state] = frame.previous_visit;
                output.truncate(frame.restore_length);
                let blocked = frame.blocked;
                // If no cycle was cut off, the exhausted subtree cannot
                // reach acceptance under any traversal history.
                if memoize && !blocked && usize::from(frame.entered_at) == results.len() {
                    dead.insert(frame.state, frame.token);
                }
                stack.pop();
                if memoize
                    && blocked
                    && let Some(parent) = stack.last_mut()
                {
                    parent.blocked = true;
                }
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
            if memoize && dead.contains(destination, next_token) {
                continue;
            }
            let previous_visit = active[destination];
            let Some(visit) = previous_visit.enter(next_token) else {
                if memoize {
                    frame.blocked = true;
                }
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
            let entered_at = results.len() as u8;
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
                entered_at,
                blocked: false,
            });
        }
        if memoize {
            dead.clear();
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
        let mut scratch = TraversalScratch::default();
        candidates
            .into_iter()
            .filter(|candidate| !scratch.analyze(self, candidate).is_empty())
            .take(RESULT_LIMIT)
            .collect()
    }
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
