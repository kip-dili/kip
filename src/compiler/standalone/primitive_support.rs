// Typed implementations of Kip's standard primitives for generated Rust.
use std::cell::Cell;
use std::collections::{BTreeMap, HashSet};
use std::fmt::Display;
use std::fs;
use std::io::{self, Read as _, Write as _};
use std::path::{Path, PathBuf};
use std::rc::Rc;

use crate::integer::Integer;
use crate::support::List;

pub fn read_line() -> io::Result<Rc<str>> {
    let mut line = String::new();
    io::stdin().read_line(&mut line)?;
    if line.ends_with('\n') {
        line.pop();
    }
    Ok(Rc::from(line))
}

pub fn write_line(text: impl Display) -> io::Result<()> {
    let mut output = io::stdout().lock();
    writeln!(output, "{text}")?;
    output.flush()
}

pub fn read_text(source: Option<&Path>, filename: &str) -> Option<Rc<str>> {
    let filename = Path::new(filename);
    if filename.is_absolute() {
        return fs::read_to_string(filename).ok().map(Rc::from);
    }

    source
        .and_then(Path::parent)
        .into_iter()
        .flat_map(Path::ancestors)
        .find_map(|directory| fs::read_to_string(directory.join(filename)).ok())
        .or_else(|| fs::read_to_string(filename).ok())
        .map(Rc::from)
}

pub fn write_text(source: Option<&Path>, filename: &str, content: &str) -> bool {
    fs::write(relative_path(source, filename), content.as_bytes()).is_ok()
}

fn relative_path(source: Option<&Path>, filename: &str) -> PathBuf {
    source
        .and_then(Path::parent)
        .unwrap_or_else(|| Path::new(""))
        .join(filename)
}

pub fn arguments(entry: &Path) -> List<Rc<str>> {
    List::from_vec(
        std::iter::once(Rc::from(entry.to_string_lossy().as_ref()))
            .chain(
                std::env::args_os()
                    .skip(1)
                    .map(|argument| Rc::from(argument.to_string_lossy().as_ref())),
            )
            .collect(),
    )
}

pub fn read_environment(key: &str) -> Option<Rc<str>> {
    std::env::var(key).ok().map(Rc::from)
}

pub fn integer_div(left: &Integer, right: &Integer) -> Integer {
    if right.is_zero() {
        Integer::ZERO
    } else {
        left.div_floor(right)
    }
}

pub fn integer_mod(left: &Integer, right: &Integer) -> Integer {
    if right.is_zero() {
        Integer::ZERO
    } else {
        left.mod_floor(right)
    }
}

pub fn float_div(left: f64, right: f64) -> f64 {
    if right == 0.0 { 0.0 } else { left / right }
}

pub fn float_mod(left: f64, right: f64) -> f64 {
    if right == 0.0 {
        0.0
    } else {
        left - (left / right).floor() * right
    }
}

pub fn integer_to_float(value: &Integer) -> f64 {
    value.to_f64().unwrap_or(if value.is_negative() {
        f64::NEG_INFINITY
    } else {
        f64::INFINITY
    })
}

pub fn char_at(text: &str, index: &Integer) -> Option<char> {
    index.to_usize().and_then(|index| text.chars().nth(index))
}

pub fn take_chars(text: &str, count: &Integer) -> Rc<str> {
    Rc::from(&text[..char_boundary(text, count)])
}

pub fn drop_chars(text: &str, count: &Integer) -> Rc<str> {
    Rc::from(&text[char_boundary(text, count)..])
}

fn char_boundary(text: &str, count: &Integer) -> usize {
    if count.is_negative() {
        return 0;
    }
    count
        .to_usize()
        .and_then(|count| text.char_indices().nth(count))
        .map_or(text.len(), |(offset, _)| offset)
}

pub fn is_letter(ch: char, ranges: &[(u32, u32)]) -> bool {
    let point = u32::from(ch);
    ranges
        .get(ranges.partition_point(|&(_, end)| end < point))
        .is_some_and(|&(start, _)| start <= point)
}

pub fn random_inclusive(left: &Integer, right: &Integer) -> io::Result<Integer> {
    std::thread_local! {
        static SEED: Cell<Option<u32>> = Cell::new(
            std::env::var("KIP_RANDOM_SEED")
                .ok()
                .and_then(|value| value.parse::<i128>().ok())
                .map(|value| value as u32)
        );
    }

    let base = left.min(right);
    let one = Integer::from(1u8);
    let width = &(left.max(right) - base) + &one;
    if let Some(state) = SEED.with(|seed| {
        let state = seed
            .get()?
            .wrapping_mul(1_664_525)
            .wrapping_add(1_013_904_223);
        seed.set(Some(state));
        Some(state)
    }) {
        return Ok(base + &Integer::from(state).mod_floor(&width));
    }
    if width == one {
        return Ok(base.clone());
    }

    let bits = (&width - &one).bits();
    let mut bytes = vec![0; bits.div_ceil(8) as usize];
    let unused = (8 - bits % 8) % 8;
    let mut source = fs::File::open("/dev/urandom")?;
    loop {
        source.read_exact(&mut bytes)?;
        if let Some(last) = bytes.last_mut() {
            *last &= u8::MAX >> unused;
        }
        let candidate = Integer::from_unsigned_bytes_le(&bytes);
        if candidate < width {
            return Ok(base + &candidate);
        }
    }
}

pub fn show_float(value: f64) -> String {
    if !value.is_finite() {
        return if value.is_nan() {
            "NaN"
        } else if value.is_sign_negative() {
            "-Infinity"
        } else {
            "Infinity"
        }
        .to_owned();
    }
    let magnitude = value.abs();
    if magnitude != 0.0 && !(0.1..10_000_000.0).contains(&magnitude) {
        let scientific = format!("{value:e}");
        if let Some((mantissa, exponent)) = scientific.split_once('e')
            && !mantissa.contains('.')
        {
            return format!("{mantissa}.0e{exponent}");
        }
        return scientific;
    }
    let text = value.to_string();
    if text.contains('.') {
        text
    } else {
        format!("{text}.0")
    }
}

// Collection identity uses the interpreter's key encoding, including the
// rendered name of constructors and lexical ordering of encoded set elements.
pub trait KipKey {
    fn kip_key(&self) -> String;
}

impl<T: KipKey + ?Sized> KipKey for Rc<T> {
    fn kip_key(&self) -> String {
        self.as_ref().kip_key()
    }
}

impl KipKey for str {
    fn kip_key(&self) -> String {
        format!("StrLit {self:?}")
    }
}

impl KipKey for String {
    fn kip_key(&self) -> String {
        self.as_str().kip_key()
    }
}

impl KipKey for Integer {
    fn kip_key(&self) -> String {
        format!("IntLit {self}")
    }
}

impl KipKey for f64 {
    fn kip_key(&self) -> String {
        format!("FloatLit {}", show_float(*self))
    }
}

impl KipKey for char {
    fn kip_key(&self) -> String {
        format!("CharLit {self:?}")
    }
}

impl KipKey for bool {
    fn kip_key(&self) -> String {
        constructor_key(if *self { "doğru" } else { "yanlış" }, [])
    }
}

impl KipKey for () {
    fn kip_key(&self) -> String {
        constructor_key("bitimlik", [])
    }
}

impl<T: KipKey> KipKey for Option<T> {
    fn kip_key(&self) -> String {
        if let Some(value) = self {
            constructor_key("varlığı", [value.kip_key()])
        } else {
            constructor_key("yokluk", [])
        }
    }
}

impl<K: KipKey, V: KipKey> KipKey for (K, V) {
    fn kip_key(&self) -> String {
        constructor_key("ikilisi", [self.0.kip_key(), self.1.kip_key()])
    }
}

impl<T: KipKey> KipKey for List<T> {
    fn kip_key(&self) -> String {
        let mut key = String::new();
        let mut rest = self;
        let mut length = 0;
        while let Some((element, tail)) = rest.split_first() {
            key.push_str("App eki [");
            key.push_str(&element.kip_key());
            key.push(',');
            length += 1;
            rest = tail;
        }
        key.push_str("Var boş []");
        key.extend(std::iter::repeat_n(']', length));
        key
    }
}

pub fn constructor_key(name: &str, fields: impl IntoIterator<Item = String>) -> String {
    let fields: Vec<_> = fields.into_iter().collect();
    let kind = if fields.is_empty() { "Var" } else { "App" };
    format!("{kind} {name} [{}]", fields.join(","))
}

pub fn function_key(name: &str) -> String {
    format!("Function {name}")
}

#[derive(Clone)]
pub struct Set<T>(Rc<BTreeMap<String, T>>);

impl<T> Set<T> {
    pub fn new() -> Self {
        Self(Rc::new(BTreeMap::new()))
    }

    pub fn len(&self) -> usize {
        self.0.len()
    }
}

impl<T: KipKey> Set<T> {
    pub fn contains(&self, value: &T) -> bool {
        self.0.contains_key(&value.kip_key())
    }
}

impl<T: Clone> Set<T> {
    pub fn insert(mut self, value: T) -> Self
    where
        T: KipKey,
    {
        Rc::make_mut(&mut self.0).insert(value.kip_key(), value);
        self
    }

    pub fn remove(mut self, value: &T) -> Self
    where
        T: KipKey,
    {
        Rc::make_mut(&mut self.0).remove(&value.kip_key());
        self
    }

    pub fn union(mut self, right: &Self) -> Self {
        Rc::make_mut(&mut self.0).extend(
            right
                .0
                .iter()
                .map(|(key, value)| (key.clone(), value.clone())),
        );
        self
    }

    pub fn to_list(&self) -> List<T> {
        List::from_vec(self.0.values().cloned().collect())
    }
}

impl<T> KipKey for Set<T> {
    fn kip_key(&self) -> String {
        format!("SetLit {:?}", self.0.keys().collect::<Vec<_>>())
    }
}

#[derive(Clone)]
pub struct Dictionary<K, V>(Rc<Vec<DictionaryEntry<K, V>>>);

#[derive(Clone)]
struct DictionaryEntry<K, V> {
    encoded: String,
    key: K,
    value: V,
}

impl<K, V> Dictionary<K, V> {
    pub fn new() -> Self {
        Self(Rc::new(Vec::new()))
    }

    pub fn len(&self) -> usize {
        self.0.len()
    }
}

impl<K: KipKey, V> Dictionary<K, V> {
    pub fn get(&self, key: &K) -> Option<&V> {
        let encoded = key.kip_key();
        self.0
            .iter()
            .find(|entry| entry.encoded == encoded)
            .map(|entry| &entry.value)
    }
}

impl<K: Clone, V: Clone> Dictionary<K, V> {
    pub fn insert(mut self, key: K, value: V) -> Self
    where
        K: KipKey,
    {
        let encoded = key.kip_key();
        let items = Rc::make_mut(&mut self.0);
        if let Some(entry) = items.iter_mut().find(|entry| entry.encoded == encoded) {
            entry.value = value;
        } else {
            items.push(DictionaryEntry {
                encoded,
                key,
                value,
            });
        }
        self
    }

    pub fn remove(mut self, key: &K) -> Self
    where
        K: KipKey,
    {
        let encoded = key.kip_key();
        Rc::make_mut(&mut self.0).retain(|entry| entry.encoded != encoded);
        self
    }

    pub fn union(mut self, right: &Self) -> Self {
        let right_keys: HashSet<_> = right.0.iter().map(|entry| entry.encoded.as_str()).collect();
        let items = Rc::make_mut(&mut self.0);
        items.retain(|entry| !right_keys.contains(entry.encoded.as_str()));
        items.extend(right.0.iter().cloned());
        self
    }

    pub fn to_list(&self) -> List<(K, V)> {
        List::from_vec(
            self.0
                .iter()
                .map(|entry| (entry.key.clone(), entry.value.clone()))
                .collect(),
        )
    }
}

impl<K, V: KipKey> KipKey for Dictionary<K, V> {
    fn kip_key(&self) -> String {
        format!(
            "MapLit {:?}",
            self.0
                .iter()
                .map(|entry| (&entry.encoded, entry.value.kip_key()))
                .collect::<Vec<_>>()
        )
    }
}
