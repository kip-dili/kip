use std::borrow::Cow;
use std::fs;
use std::path::Path;

use crate::integer::Integer as Int;
#[cfg(kip_frontend)]
use crate::lexer::is_letter;
#[cfg(not(kip_frontend))]
use crate::unicode::is_letter;

use super::*;

impl<I: BufRead, O: Write> Runtime<I, O> {
    pub(super) fn primitive(
        &mut self,
        name: &Identifier,
        arguments: &[RcValue],
        span: Span,
    ) -> Result<RcValue> {
        use Literal::*;
        let spelling = if name.qualifiers.is_empty() {
            Cow::Borrowed(name.name.as_ref())
        } else {
            Cow::Owned(name.to_string())
        };
        let inputs = ArgumentBuffer::collect(arguments.iter().map(Rc::as_ref));
        let io_error = |error| EvalError {
            span,
            kind: EvalErrorKind::Io(error),
        };
        let result = match (spelling.as_ref(), &*inputs) {
            ("yaz", [Value::Literal(value)]) => {
                let text = literal_text(value);
                writeln!(self.output, "{text}")
                    .and_then(|()| self.output.flush())
                    .map_err(io_error)?;
                unit()
            }
            (
                "yaz",
                [
                    Value::Literal(String(path)),
                    Value::Literal(String(content)),
                ],
            ) => boolean(fs::write(self.relative_path(path), content.as_bytes()).is_ok()),
            ("oku", []) => {
                let mut input = std::string::String::new();
                self.input.read_line(&mut input).map_err(io_error)?;
                if input.ends_with('\n') {
                    input.pop();
                }
                string(input)
            }
            ("oku", [Value::Literal(String(path))]) => optional(self.read_path(path).map(string)),
            ("argüman-oku", []) => list(
                self.args
                    .iter()
                    .map(|argument| string(argument.as_str()))
                    .collect(),
            ),
            ("çevreden-oku", [Value::Literal(String(key))]) => {
                optional(std::env::var(key.as_ref()).ok().map(string))
            }
            ("dur", []) => unit(),
            ("sayı-çek", [Value::Literal(Integer(a)), Value::Literal(Integer(b))]) => {
                int(self.random(a, b, span)?)
            }
            ("toplam", [Value::Literal(Integer(a)), Value::Literal(Integer(b))]) => int(a + b),
            ("fark", [Value::Literal(Integer(a)), Value::Literal(Integer(b))]) => int(a - b),
            ("çarpım", [Value::Literal(Integer(a)), Value::Literal(Integer(b))]) => int(a * b),
            ("bölüm", [Value::Literal(Integer(a)), Value::Literal(Integer(b))]) => {
                int(if b.is_zero() {
                    Int::ZERO
                } else {
                    a.div_floor(b)
                })
            }
            ("kalan", [Value::Literal(Integer(a)), Value::Literal(Integer(b))]) => {
                int(if b.is_zero() {
                    Int::ZERO
                } else {
                    a.mod_floor(b)
                })
            }
            ("toplam", [Value::Literal(Float(a)), Value::Literal(Float(b))]) => float(a + b),
            ("fark", [Value::Literal(Float(a)), Value::Literal(Float(b))]) => float(a - b),
            ("çarpım", [Value::Literal(Float(a)), Value::Literal(Float(b))]) => float(a * b),
            ("bölüm", [Value::Literal(Float(a)), Value::Literal(Float(b))]) => {
                float(if *b == 0.0 { 0.0 } else { a / b })
            }
            ("kalan", [Value::Literal(Float(a)), Value::Literal(Float(b))]) => {
                float(if *b == 0.0 {
                    0.0
                } else {
                    a - (a / b).floor() * b
                })
            }
            ("eşitlik", [Value::Literal(a), Value::Literal(b)]) => boolean(a == b),
            ("küçüklük", [Value::Literal(Integer(a)), Value::Literal(Integer(b))]) => {
                boolean(a < b)
            }
            ("küçük-eşitlik", [Value::Literal(Integer(a)), Value::Literal(Integer(b))]) => {
                boolean(a <= b)
            }
            ("büyüklük", [Value::Literal(Integer(a)), Value::Literal(Integer(b))]) => {
                boolean(a > b)
            }
            ("büyük-eşitlik", [Value::Literal(Integer(a)), Value::Literal(Integer(b))]) => {
                boolean(a >= b)
            }
            ("küçüklük", [Value::Literal(Float(a)), Value::Literal(Float(b))]) => {
                boolean(a < b)
            }
            ("küçük-eşitlik", [Value::Literal(Float(a)), Value::Literal(Float(b))]) => {
                boolean(a <= b)
            }
            ("büyüklük", [Value::Literal(Float(a)), Value::Literal(Float(b))]) => boolean(a > b),
            ("büyük-eşitlik", [Value::Literal(Float(a)), Value::Literal(Float(b))]) => {
                boolean(a >= b)
            }
            ("karekök", [Value::Literal(Float(n))]) => float(n.sqrt()),
            ("taban", [Value::Literal(Float(n))]) => {
                int(Int::from_f64(n.floor()).unwrap_or_default())
            }
            ("tavan", [Value::Literal(Float(n))]) => {
                int(Int::from_f64(n.ceil()).unwrap_or_default())
            }
            ("uzunluk", [Value::Literal(String(text))]) => int(text.chars().count()),
            ("birleşim", [Value::Literal(String(a)), Value::Literal(String(b))]) => {
                string([a.as_ref(), b.as_ref()].concat())
            }
            ("ters", [Value::Literal(String(text))]) => {
                string(text.chars().rev().collect::<std::string::String>())
            }
            ("son", [Value::Literal(String(text))]) => {
                optional(text.chars().next_back().map(character))
            }
            ("boşluk", [Value::Literal(String(text))]) => boolean(text.is_empty()),
            ("öğe", [Value::Literal(String(text)), Value::Literal(Integer(n))]) => optional(
                n.to_usize()
                    .and_then(|index| text.chars().nth(index))
                    .map(character),
            ),
            ("alış", [Value::Literal(String(text)), Value::Literal(Integer(n))]) => {
                string(&text[..char_boundary(text, n)])
            }
            ("bırakış", [Value::Literal(String(text)), Value::Literal(Integer(n))]) => {
                string(&text[char_boundary(text, n)..])
            }
            ("satırlar", [Value::Literal(String(text))]) => {
                list(text.split_terminator('\n').map(string).collect())
            }
            ("kelimeler", [Value::Literal(String(text))]) => {
                list(text.split_whitespace().map(string).collect())
            }
            ("büyük-hal", [Value::Literal(String(text))]) => string(uppercase(text)),
            ("küçük-hal", [Value::Literal(String(text))]) => string(lowercase(text)),
            ("tam-sayı-hal", [Value::Literal(String(text))]) => {
                optional(text.trim().parse::<Int>().ok().map(int))
            }
            ("tam-sayı-hal", [Value::Literal(Character(ch))]) => int(u32::from(*ch)),
            ("ondalık-sayı-hal", [Value::Literal(String(text))]) => {
                optional(text.trim().parse::<f64>().ok().map(float))
            }
            ("ondalık-sayı-hal", [Value::Literal(Integer(number))]) => {
                float(number.to_f64().unwrap_or(if number.is_negative() {
                    f64::NEG_INFINITY
                } else {
                    f64::INFINITY
                }))
            }
            ("karakter-hal", [Value::Literal(Integer(number))]) => {
                optional(number.to_u32().and_then(char::from_u32).map(character))
            }
            ("dizge-hal", [Value::Literal(value @ (Integer(_) | Float(_) | Character(_)))]) => {
                string(literal_text(value))
            }
            ("büyük", [Value::Literal(Character(ch))]) => {
                character(uppercase(&ch.to_string()).chars().next().unwrap_or(*ch))
            }
            ("küçük", [Value::Literal(Character(ch))]) => {
                character(lowercase(&ch.to_string()).chars().next().unwrap_or(*ch))
            }
            ("harflik", [Value::Literal(Character(ch))]) => boolean(is_letter(*ch)),
            ("rakamlık", [Value::Literal(Character(ch))]) => boolean(ch.is_ascii_digit()),
            ("harf-rakamlık", [Value::Literal(Character(ch))]) => {
                boolean(is_letter(*ch) || ch.is_numeric())
            }
            ("büyük-harflik", [Value::Literal(Character(ch))]) => boolean(ch.is_uppercase()),
            ("küçük-harflik", [Value::Literal(Character(ch))]) => boolean(ch.is_lowercase()),
            ("boşlukluk", [Value::Literal(Character(ch))]) => boolean(ch.is_whitespace()),
            ("boş-küme", []) => Rc::new(Value::Set(BTreeMap::new())),
            ("boş-sözlük", []) => Rc::new(Value::Dictionary(Vec::new())),
            ("boyut", [Value::Set(items)]) => int(items.len()),
            ("boyut", [Value::Dictionary(items)]) => int(items.len()),
            ("ek", [Value::Set(items), _]) => {
                let mut items = items.clone();
                items.insert(value_key(&arguments[1]), Rc::clone(&arguments[1]));
                Rc::new(Value::Set(items))
            }
            ("ek", [Value::Dictionary(items), _, _]) => {
                let mut items = items.clone();
                let key = value_key(&arguments[1]);
                if let Some((_, old)) = items
                    .iter_mut()
                    .find(|(candidate, _)| value_key(candidate) == key)
                {
                    *old = Rc::clone(&arguments[2]);
                } else {
                    items.push((Rc::clone(&arguments[1]), Rc::clone(&arguments[2])));
                }
                Rc::new(Value::Dictionary(items))
            }
            ("çıkarılmış", [Value::Set(items), elem]) => {
                let mut items = items.clone();
                items.remove(&value_key(elem));
                Rc::new(Value::Set(items))
            }
            ("çıkarılmış", [Value::Dictionary(items), elem]) => {
                let key = value_key(elem);
                Rc::new(Value::Dictionary(
                    items
                        .iter()
                        .filter(|(current, _)| value_key(current) != key)
                        .cloned()
                        .collect(),
                ))
            }
            ("üyelik", [Value::Set(items), elem]) => boolean(items.contains_key(&value_key(elem))),
            ("karşılık", [Value::Dictionary(items), elem]) => {
                let key = value_key(elem);
                optional(
                    items
                        .iter()
                        .find(|(current, _)| value_key(current) == key)
                        .map(|(_, value)| Rc::clone(value)),
                )
            }
            ("birleşim", [Value::Set(left), Value::Set(right)]) => Rc::new(Value::Set(
                left.iter()
                    .chain(right)
                    .map(|(key, value)| (key.clone(), Rc::clone(value)))
                    .collect(),
            )),
            ("birleşim", [Value::Dictionary(left), Value::Dictionary(right)]) => {
                let right_keys = right
                    .iter()
                    .map(|(key, _)| value_key(key))
                    .collect::<HashSet<_>>();
                let items = left
                    .iter()
                    .filter(|(key, _)| !right_keys.contains(&value_key(key)))
                    .chain(right)
                    .cloned()
                    .collect();
                Rc::new(Value::Dictionary(items))
            }
            ("liste-hal", [Value::Set(items)]) => list(items.values().cloned().collect()),
            ("liste-hal", [Value::Dictionary(items)]) => list(
                items
                    .iter()
                    .map(|(key, item)| {
                        constructed("ikilisi", "çift", vec![Rc::clone(key), Rc::clone(item)])
                    })
                    .collect(),
            ),
            _ => {
                return Err(EvalError {
                    span,
                    kind: EvalErrorKind::InvalidPrimitive(name.clone()),
                });
            }
        };
        Ok(result)
    }

    fn relative_path(&self, name: &str) -> PathBuf {
        let path = Path::new(name);
        if path.is_absolute() {
            return path.to_owned();
        }
        self.current_file
            .as_deref()
            .and_then(Path::parent)
            .unwrap_or_else(|| Path::new(""))
            .join(path)
    }

    fn read_path(&self, name: &str) -> Option<String> {
        let name = Path::new(name);
        if name.is_absolute() {
            return fs::read_to_string(name).ok();
        }
        self.current_file
            .as_deref()
            .and_then(Path::parent)
            .into_iter()
            .flat_map(Path::ancestors)
            .find_map(|directory| fs::read_to_string(directory.join(name)).ok())
            .or_else(|| fs::read_to_string(name).ok())
    }

    fn random(&mut self, a: &Int, b: &Int, span: Span) -> Result<Int> {
        let base = a.min(b);
        let one = Int::from(1u8);
        let width = &(a.max(b) - base) + &one;
        if let Some(state) = &mut self.rng_state {
            *state = state.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
            return Ok(base + &Int::from(*state).mod_floor(&width));
        }
        if width == one {
            return Ok(base.clone());
        }
        let bits = (&width - &one).bits();
        let mut bytes = vec![0; bits.div_ceil(8) as usize];
        let unused = (8 - bits % 8) % 8;
        loop {
            fill_random(&mut bytes).map_err(|error| EvalError {
                span,
                kind: EvalErrorKind::Random(error),
            })?;
            if let Some(last) = bytes.last_mut() {
                *last &= u8::MAX >> unused;
            }
            let candidate = Int::from_unsigned_bytes_le(&bytes);
            if candidate < width {
                return Ok(base + &candidate);
            }
        }
    }
}

#[cfg(kip_frontend)]
fn fill_random(bytes: &mut [u8]) -> std::result::Result<(), String> {
    getrandom::fill(bytes).map_err(|error| error.to_string())
}

#[cfg(not(kip_frontend))]
fn fill_random(bytes: &mut [u8]) -> std::result::Result<(), String> {
    use std::io::Read as _;
    fs::File::open("/dev/urandom")
        .and_then(|mut source| source.read_exact(bytes))
        .map_err(|error| error.to_string())
}

fn literal_text(value: &Literal) -> Cow<'_, str> {
    match value {
        Literal::String(text) => Cow::Borrowed(text),
        Literal::Integer(number) => Cow::Owned(number.to_string()),
        Literal::Float(number) => Cow::Owned(show_float(*number)),
        Literal::Character(ch) => Cow::Owned(ch.to_string()),
    }
}

/// Uppercases with the Turkish pairs `i`/`İ` and `ı`/`I`.
fn uppercase(text: &str) -> String {
    text.replace('i', "İ").to_uppercase()
}

/// Lowercases with the Turkish pairs. `İ` may also come as `I` and U+0307.
fn lowercase(text: &str) -> String {
    text.replace("I\u{307}", "i")
        .replace('İ', "i")
        .replace('I', "ı")
        .to_lowercase()
}

fn char_boundary(text: &str, count: &Int) -> usize {
    if count.is_negative() {
        return 0;
    }
    count
        .to_usize()
        .and_then(|count| text.char_indices().nth(count))
        .map_or(text.len(), |(offset, _)| offset)
}

fn optional(value: Option<RcValue>) -> RcValue {
    match value {
        Some(value) => constructed("varlığı", "olasılık", vec![value]),
        None => constructed("yokluk", "olasılık", Vec::new()),
    }
}

fn unit() -> RcValue {
    constructed("bitimlik", "bitim", Vec::new())
}

pub(super) fn boolean(value: bool) -> RcValue {
    std::thread_local! {
        static FALSE: RcValue = constructed("yanlış", "doğruluk", Vec::new());
        static TRUE: RcValue = constructed("doğru", "doğruluk", Vec::new());
    }
    if value {
        TRUE.with(Rc::clone)
    } else {
        FALSE.with(Rc::clone)
    }
}

fn int(value: impl Into<Int>) -> RcValue {
    literal_value(Literal::Integer(value.into()))
}

fn float(value: f64) -> RcValue {
    literal_value(Literal::Float(value))
}

fn character(value: char) -> RcValue {
    literal_value(Literal::Character(value))
}

fn string(value: impl Into<std::sync::Arc<str>>) -> RcValue {
    literal_value(Literal::String(value.into()))
}

pub(crate) fn show_float(value: f64) -> String {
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

fn value_key(value: &Value) -> String {
    match value {
        Value::Literal(Literal::String(value)) => format!("StrLit {value:?}"),
        Value::Literal(Literal::Integer(value)) => format!("IntLit {value}"),
        Value::Literal(Literal::Float(value)) => format!("FloatLit {}", show_float(*value)),
        Value::Literal(Literal::Character(value)) => format!("CharLit {value:?}"),
        Value::Constructor { name, fields, .. } => {
            format!(
                "{} {name} [{}]",
                if fields.is_empty() { "Var" } else { "App" },
                fields
                    .iter()
                    .map(|field| value_key(field))
                    .collect::<Vec<_>>()
                    .join(",")
            )
        }
        Value::Function(function) => {
            format!("Function {}", function.options[0].name)
        }
        Value::Set(items) => format!("SetLit {:?}", items.keys().collect::<Vec<_>>()),
        Value::Dictionary(items) => format!(
            "MapLit {:?}",
            items
                .iter()
                .map(|(k, v)| (value_key(k), value_key(v)))
                .collect::<Vec<_>>()
        ),
    }
}
