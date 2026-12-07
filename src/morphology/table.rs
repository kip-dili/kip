//! Parse and encode data tables from a flag-free Foma 1.0 transducer.
use std::io::{self, Read, Write};
use std::num::NonZeroU32;

use flate2::read::GzDecoder;

const IDENTITY: u16 = 2;

#[derive(Debug, Clone, Copy)]
pub(crate) struct Arc {
    pub(crate) upper: u16,
    pub(crate) lower: u16,
    pub(crate) target: u32,
}

#[derive(Debug)]
pub(crate) struct State {
    pub(crate) first_arc: u32,
    pub(crate) accepts: bool,
    pub(crate) index: Option<NonZeroU32>,
}

pub(crate) struct Table {
    pub(crate) alphabet: Vec<String>,
    pub(crate) states: Vec<State>,
    pub(crate) arcs: Vec<Arc>,
}

impl Table {
    pub(crate) fn from_gzip(reader: impl Read) -> io::Result<Self> {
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

        Ok(Self {
            alphabet: alphabet
                .into_iter()
                .map(Option::unwrap_or_default)
                .collect(),
            states,
            arcs,
        })
    }

    // This private format keeps table counts and offsets in little-endian
    // u32s. States store acceptance in the low bit of the first-arc offset.
    // Arc labels occupy u16s, followed by their u32 target.
    #[allow(dead_code)] // Only the build script writes the bundled format.
    pub(crate) fn encode(&self, mut output: impl Write) -> io::Result<()> {
        let word = |output: &mut dyn Write, value: usize| {
            let value = u32::try_from(value).map_err(io::Error::other)?;
            output.write_all(&value.to_le_bytes())
        };
        word(&mut output, self.alphabet.len())?;
        for symbol in &self.alphabet {
            word(&mut output, symbol.len())?;
            output.write_all(symbol.as_bytes())?;
        }
        word(&mut output, self.states.len())?;
        for state in &self.states {
            let bits = state
                .first_arc
                .checked_mul(2)
                .ok_or_else(|| invalid("Foma state exceeds the encoded offset range"))?
                | u32::from(state.accepts);
            output.write_all(&bits.to_le_bytes())?;
        }
        word(&mut output, self.arcs.len())?;
        for arc in &self.arcs {
            output.write_all(&arc.upper.to_le_bytes())?;
            output.write_all(&arc.lower.to_le_bytes())?;
            output.write_all(&arc.target.to_le_bytes())?;
        }
        Ok(())
    }

    #[allow(dead_code)] // Only the library reads the bundled format.
    pub(crate) fn decode(mut input: &[u8]) -> io::Result<Self> {
        let alphabet_len = read_word(&mut input)?;
        let mut alphabet = Vec::with_capacity(alphabet_len);
        for _ in 0..alphabet_len {
            let len = read_word(&mut input)?;
            let bytes = take(&mut input, len)?;
            let symbol = std::str::from_utf8(bytes).map_err(io::Error::other)?;
            alphabet.push(symbol.to_owned());
        }
        let state_count = read_word(&mut input)?;
        let states = records::<4>(&mut input, state_count)?
            .map(|bytes| {
                let bits = u32::from_le_bytes(bytes);
                State {
                    first_arc: bits >> 1,
                    accepts: bits & 1 != 0,
                    index: None,
                }
            })
            .collect();
        let arc_count = read_word(&mut input)?;
        let arcs = records::<8>(&mut input, arc_count)?
            .map(|[u0, u1, l0, l1, t0, t1, t2, t3]| Arc {
                upper: u16::from_le_bytes([u0, u1]),
                lower: u16::from_le_bytes([l0, l1]),
                target: u32::from_le_bytes([t0, t1, t2, t3]),
            })
            .collect();
        if !input.is_empty() {
            return Err(invalid("trailing data in encoded Foma table"));
        }
        Ok(Self {
            alphabet,
            states,
            arcs,
        })
    }
}

fn records<'a, const N: usize>(
    input: &mut &'a [u8],
    count: usize,
) -> io::Result<impl ExactSizeIterator<Item = [u8; N]> + 'a> {
    let len = count
        .checked_mul(N)
        .ok_or_else(|| invalid("encoded Foma table too large"))?;
    let (records, []) = take(input, len)?.as_chunks::<N>() else {
        unreachable!("size of encoded Foma section is a whole number of records");
    };
    Ok(records.iter().copied())
}

fn take<'a>(input: &mut &'a [u8], size: usize) -> io::Result<&'a [u8]> {
    let (bytes, rest) = input
        .split_at_checked(size)
        .ok_or_else(|| invalid("incomplete encoded Foma table"))?;
    *input = rest;
    Ok(bytes)
}

fn read_word(input: &mut &[u8]) -> io::Result<usize> {
    let (bytes, rest) = input
        .split_first_chunk::<4>()
        .ok_or_else(|| invalid("incomplete encoded Foma word"))?;
    *input = rest;
    Ok(u32::from_le_bytes(*bytes) as usize)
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
