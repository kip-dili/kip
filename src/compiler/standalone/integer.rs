// Arithmetic for integers in emitted standalone programs.
use std::borrow::Cow;
use std::cmp::Ordering;
use std::fmt;
use std::ops::{Add, Mul, Neg, Sub};
use std::str::FromStr;
use std::sync::Arc;

const BASE: u64 = 1_000_000_000;
const DECIMAL_DIGITS: u32 = 9;

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub struct Integer(Repr);

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
enum Repr {
    Small(i64),
    // Least significant limb first. Only magnitudes outside i64 are stored here.
    Large {
        negative: bool,
        digits: Arc<Vec<u32>>,
    },
}

impl Integer {
    pub(super) const ZERO: Self = Self(Repr::Small(0));

    pub(super) fn parse(text: &str) -> Option<Self> {
        if let Ok(value) = text.parse::<i64>() {
            return Some(value.into());
        }

        let (negative, text) = if let Some(rest) = text.strip_prefix('-') {
            (true, rest)
        } else {
            (false, text.strip_prefix('+').unwrap_or(text))
        };
        // Match the reference integer parser: underscores can follow a digit,
        // but cannot appear in place of the first digit.
        if !text.as_bytes().first()?.is_ascii_digit() {
            return None;
        }

        let mut digits = Vec::new();
        let mut digit = 0;
        let mut scale = 1;
        for byte in text.bytes().rev() {
            match byte {
                b'_' => continue,
                b'0'..=b'9' => digit += scale * u64::from(byte - b'0'),
                _ => return None,
            }
            scale *= 10;
            if scale == BASE {
                digits.push(digit as u32);
                digit = 0;
                scale = 1;
            }
        }
        if scale != 1 {
            digits.push(digit as u32);
        }
        Some(Self::from_parts(negative, digits))
    }

    pub(super) fn is_zero(&self) -> bool {
        matches!(self.0, Repr::Small(0))
    }

    pub(super) fn is_negative(&self) -> bool {
        match self.0 {
            Repr::Small(value) => value < 0,
            Repr::Large { negative, .. } => negative,
        }
    }

    pub(super) fn to_usize(&self) -> Option<usize> {
        usize::try_from(self.to_u64()?).ok()
    }

    pub(super) fn to_u32(&self) -> Option<u32> {
        u32::try_from(self.to_u64()?).ok()
    }

    fn to_u64(&self) -> Option<u64> {
        match &self.0 {
            Repr::Small(value) => u64::try_from(*value).ok(),
            Repr::Large {
                negative: false,
                digits,
            } => digits_to_u64(digits),
            Repr::Large { negative: true, .. } => None,
        }
    }

    pub(super) fn to_f64(&self) -> Option<f64> {
        let (negative, digits) = match &self.0 {
            Repr::Small(value) => return Some(*value as f64),
            Repr::Large { negative, digits } => (*negative, digits),
        };
        let words = digits_to_words(digits);
        let exponent = word_bits(&words).saturating_sub(64);
        let magnitude = if exponent > f64::MAX_EXP as u64 {
            f64::INFINITY
        } else {
            let start = exponent as usize / 32;
            let offset = (exponent % 32) as u32;
            let top = words[start..]
                .iter()
                .rev()
                .fold(0u128, |value, &word| (value << 32) | u128::from(word));
            let mut mantissa = (top >> offset) as u64;
            // Retain a sticky bit so the conversion rounds correctly at ties.
            if words[..start].iter().any(|&word| word != 0)
                || words[start] & ((1 << offset) - 1) != 0
            {
                mantissa |= 1;
            }
            mantissa as f64 * 2.0f64.powi(exponent as i32)
        };
        Some(if negative { -magnitude } else { magnitude })
    }

    pub(super) fn from_f64(value: f64) -> Option<Self> {
        if !value.is_finite() {
            return None;
        }
        // i64::MAX rounds to 2^63 when cast to f64.
        if value >= i64::MIN as f64 && value < i64::MAX as f64 {
            return Some(Self::from(value as i64));
        }

        let bits = value.to_bits();
        let shift = (((bits >> 52) & 0x7ff) - 1023 - 52) as usize;
        let significand = (bits & ((1 << 52) - 1)) | (1 << 52);
        let mut words = vec![0; shift / 32];
        let mut leading = u128::from(significand) << (shift % 32);
        while leading != 0 {
            words.push(leading as u32);
            leading >>= 32;
        }
        Some(Self::from_parts(
            value.is_sign_negative(),
            words_to_digits(&words),
        ))
    }

    pub(super) fn bits(&self) -> u64 {
        match &self.0 {
            Repr::Small(value) => u64::from(64 - value.unsigned_abs().leading_zeros()),
            Repr::Large { digits, .. } => word_bits(&digits_to_words(digits)),
        }
    }

    pub(super) fn from_unsigned_bytes_le(bytes: &[u8]) -> Self {
        if bytes.len() <= 8 {
            let mut value = [0; 8];
            value[..bytes.len()].copy_from_slice(bytes);
            return Self::from(u64::from_le_bytes(value));
        }
        let words: Vec<_> = bytes
            .chunks(4)
            .map(|chunk| {
                let mut word = [0; 4];
                word[..chunk.len()].copy_from_slice(chunk);
                u32::from_le_bytes(word)
            })
            .collect();
        Self::from_parts(false, words_to_digits(&words))
    }

    pub(super) fn div_floor(&self, divisor: &Self) -> Self {
        self.div_rem_floor(divisor).0
    }

    pub(super) fn mod_floor(&self, divisor: &Self) -> Self {
        self.div_rem_floor(divisor).1
    }

    fn div_rem_floor(&self, divisor: &Self) -> (Self, Self) {
        assert!(!divisor.is_zero(), "division by zero");
        if let (Repr::Small(left), Repr::Small(right)) = (&self.0, &divisor.0)
            && let Some(quotient) = left.checked_div(*right)
        {
            let remainder = left % right;
            if remainder != 0 && (*left < 0) != (*right < 0) {
                return ((quotient - 1).into(), (remainder + right).into());
            }
            return (quotient.into(), remainder.into());
        }
        let (left_negative, left) = self.signed_digits();
        let (right_negative, right) = divisor.signed_digits();
        let (mut quotient, mut remainder) = divide_digits(&left, &right);
        let quotient_negative = left_negative != right_negative;
        if quotient_negative && !remainder.is_empty() {
            quotient = add_digits(&quotient, &[1]);
            remainder = subtract_digits(&right, &remainder);
        }
        (
            Self::from_parts(quotient_negative, quotient),
            Self::from_parts(right_negative, remainder),
        )
    }

    fn from_parts(negative: bool, mut digits: Vec<u32>) -> Self {
        trim_digits(&mut digits);
        if let Some(value) = digits_to_u64(&digits) {
            if let Ok(small) = i64::try_from(value) {
                return (if negative { -small } else { small }).into();
            }
            if negative && value == i64::MIN.unsigned_abs() {
                return i64::MIN.into();
            }
        }
        Self(Repr::Large {
            negative,
            digits: Arc::new(digits),
        })
    }

    fn signed_digits(&self) -> (bool, Cow<'_, [u32]>) {
        match &self.0 {
            Repr::Small(value) => (
                *value < 0,
                Cow::Owned(digits_from_u64(value.unsigned_abs())),
            ),
            Repr::Large { negative, digits } => (*negative, Cow::Borrowed(digits)),
        }
    }

    fn combine(&self, other: &Self, subtract: bool) -> Self {
        if let (Repr::Small(left), Repr::Small(right)) = (&self.0, &other.0) {
            let value = if subtract {
                left.checked_sub(*right)
            } else {
                left.checked_add(*right)
            };
            if let Some(value) = value {
                return value.into();
            }
        }

        let (left_negative, left) = self.signed_digits();
        let (mut right_negative, right) = other.signed_digits();
        right_negative ^= subtract;
        if left_negative == right_negative {
            return Self::from_parts(left_negative, add_digits(&left, &right));
        }
        match compare_digits(&left, &right) {
            Ordering::Greater => Self::from_parts(left_negative, subtract_digits(&left, &right)),
            Ordering::Less => Self::from_parts(right_negative, subtract_digits(&right, &left)),
            Ordering::Equal => Self::ZERO,
        }
    }
}

fn trim_digits(digits: &mut Vec<u32>) {
    while digits.last() == Some(&0) {
        digits.pop();
    }
}

fn digits_to_u64(digits: &[u32]) -> Option<u64> {
    digits.iter().rev().try_fold(0u64, |value, &digit| {
        value.checked_mul(BASE)?.checked_add(u64::from(digit))
    })
}

fn digits_from_u64(mut value: u64) -> Vec<u32> {
    if value < BASE {
        return (value != 0).then_some(value as u32).into_iter().collect();
    }
    let mut digits = Vec::with_capacity(3);
    while value != 0 {
        digits.push((value % BASE) as u32);
        value /= BASE;
    }
    digits
}

// Convert between decimal limbs and binary words, both least significant first.
fn digits_to_words(digits: &[u32]) -> Vec<u32> {
    let mut words = Vec::new();
    for &digit in digits.iter().rev() {
        let mut carry = u64::from(digit);
        for word in &mut words {
            let value = u64::from(*word) * BASE + carry;
            *word = value as u32;
            carry = value >> 32;
        }
        if carry != 0 {
            words.push(carry as u32);
        }
    }
    words
}

fn words_to_digits(words: &[u32]) -> Vec<u32> {
    let mut digits = Vec::new();
    for &word in words.iter().rev() {
        let mut carry = u64::from(word);
        for digit in &mut digits {
            let value = (u64::from(*digit) << 32) + carry;
            *digit = (value % BASE) as u32;
            carry = value / BASE;
        }
        while carry != 0 {
            digits.push((carry % BASE) as u32);
            carry /= BASE;
        }
    }
    digits
}

fn word_bits(words: &[u32]) -> u64 {
    words.last().map_or(0, |last| {
        (words.len() - 1) as u64 * 32 + u64::from(32 - last.leading_zeros())
    })
}

fn compare_digits(left: &[u32], right: &[u32]) -> Ordering {
    left.len()
        .cmp(&right.len())
        .then_with(|| left.iter().rev().cmp(right.iter().rev()))
}

fn add_digits(left: &[u32], right: &[u32]) -> Vec<u32> {
    let count = left.len().max(right.len());
    let mut result = Vec::with_capacity(count + 1);
    let mut carry = 0;
    for index in 0..count {
        let sum = carry
            + u64::from(left.get(index).copied().unwrap_or_default())
            + u64::from(right.get(index).copied().unwrap_or_default());
        result.push((sum % BASE) as u32);
        carry = sum / BASE;
    }
    if carry != 0 {
        result.push(carry as u32);
    }
    result
}

fn subtract_digits(larger: &[u32], smaller: &[u32]) -> Vec<u32> {
    let mut result = Vec::with_capacity(larger.len());
    let mut borrow = 0;
    for (index, &digit) in larger.iter().enumerate() {
        let difference =
            i64::from(digit) - i64::from(smaller.get(index).copied().unwrap_or_default()) - borrow;
        borrow = i64::from(difference < 0);
        result.push((difference + borrow * BASE as i64) as u32);
    }
    trim_digits(&mut result);
    result
}

fn multiply_digits(left: &[u32], right: &[u32]) -> Vec<u32> {
    let mut result = vec![0; left.len() + right.len()];
    for (i, &a) in left.iter().enumerate() {
        let mut carry = 0;
        for (j, &b) in right.iter().enumerate() {
            let value = u64::from(a) * u64::from(b) + u64::from(result[i + j]) + carry;
            result[i + j] = (value % BASE) as u32;
            carry = value / BASE;
        }
        result[i + right.len()] = carry as u32;
    }
    trim_digits(&mut result);
    result
}

fn multiply_by_digit(digits: &[u32], multiplier: u32, product: &mut Vec<u32>) {
    product.clear();
    let multiplier = u64::from(multiplier);
    let mut carry = 0;
    for &digit in digits {
        let value = u64::from(digit) * multiplier + carry;
        product.push((value % BASE) as u32);
        carry = value / BASE;
    }
    if carry != 0 {
        product.push(carry as u32);
    }
}

fn divide_digits(dividend: &[u32], divisor: &[u32]) -> (Vec<u32>, Vec<u32>) {
    if compare_digits(dividend, divisor).is_lt() {
        return (Vec::new(), dividend.to_vec());
    }
    // Each step brings down a limb. Bound the divisor so the intermediate
    // remainder * BASE + next fits in a u64.
    let word = match divisor {
        [digit] => Some(u64::from(*digit)),
        _ => digits_to_u64(divisor).filter(|&divisor| divisor <= u64::MAX / BASE),
    };
    if let Some(divisor) = word {
        let mut quotient = vec![0; dividend.len()];
        let mut remainder = 0;
        for (digit, &next) in quotient.iter_mut().zip(dividend).rev() {
            let value = remainder * BASE + u64::from(next);
            *digit = (value / divisor) as u32;
            remainder = value % divisor;
        }
        trim_digits(&mut quotient);
        return (quotient, digits_from_u64(remainder));
    }

    let mut quotient = vec![0; dividend.len()];
    let mut remainder = Vec::with_capacity(divisor.len() + 1);
    let mut product = Vec::with_capacity(divisor.len() + 1);
    for (digit, &next) in quotient.iter_mut().zip(dividend).rev() {
        if !remainder.is_empty() || next != 0 {
            remainder.insert(0, next);
        }
        if compare_digits(&remainder, divisor).is_lt() {
            continue;
        }
        // Each step appends one base limb, so one limb can hold the quotient.
        let (mut low, mut high) = (1, BASE as u32);
        while high - low > 1 {
            let middle = low + (high - low) / 2;
            multiply_by_digit(divisor, middle, &mut product);
            if compare_digits(&product, &remainder).is_gt() {
                high = middle;
            } else {
                low = middle;
            }
        }
        *digit = low;
        multiply_by_digit(divisor, low, &mut product);
        remainder = subtract_digits(&remainder, &product);
    }
    trim_digits(&mut quotient);
    (quotient, remainder)
}

impl Default for Integer {
    fn default() -> Self {
        Self::ZERO
    }
}

impl FromStr for Integer {
    type Err = ();

    fn from_str(text: &str) -> Result<Self, Self::Err> {
        Self::parse(text).ok_or(())
    }
}

impl From<i64> for Integer {
    fn from(value: i64) -> Self {
        Self(Repr::Small(value))
    }
}

impl From<u8> for Integer {
    fn from(value: u8) -> Self {
        Self::from(i64::from(value))
    }
}

impl From<u32> for Integer {
    fn from(value: u32) -> Self {
        Self::from(i64::from(value))
    }
}

impl From<u64> for Integer {
    fn from(value: u64) -> Self {
        if let Ok(small) = i64::try_from(value) {
            return Self::from(small);
        }
        Self(Repr::Large {
            negative: false,
            digits: Arc::new(digits_from_u64(value)),
        })
    }
}

impl From<usize> for Integer {
    fn from(value: usize) -> Self {
        Self::from(value as u64)
    }
}

impl PartialOrd for Integer {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Integer {
    fn cmp(&self, other: &Self) -> Ordering {
        match (&self.0, &other.0) {
            (Repr::Small(left), Repr::Small(right)) => left.cmp(right),
            (Repr::Small(_), Repr::Large { negative, .. }) => {
                if *negative {
                    Ordering::Greater
                } else {
                    Ordering::Less
                }
            }
            (Repr::Large { negative, .. }, Repr::Small(_)) => {
                if *negative {
                    Ordering::Less
                } else {
                    Ordering::Greater
                }
            }
            (
                Repr::Large {
                    negative: left_negative,
                    digits: left,
                },
                Repr::Large {
                    negative: right_negative,
                    digits: right,
                },
            ) => right_negative.cmp(left_negative).then_with(|| {
                if *left_negative {
                    compare_digits(right, left)
                } else {
                    compare_digits(left, right)
                }
            }),
        }
    }
}

impl fmt::Display for Integer {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.0 {
            Repr::Small(value) => value.fmt(f),
            Repr::Large { negative, digits } => {
                if *negative {
                    f.write_str("-")?;
                }
                let (first, rest) = digits.split_last().expect("large integer has digits");
                write!(f, "{first}")?;
                for digit in rest.iter().rev() {
                    write!(f, "{digit:0width$}", width = DECIMAL_DIGITS as usize)?;
                }
                Ok(())
            }
        }
    }
}

impl Add for &Integer {
    type Output = Integer;

    fn add(self, other: Self) -> Integer {
        self.combine(other, false)
    }
}

impl Sub for &Integer {
    type Output = Integer;

    fn sub(self, other: Self) -> Integer {
        self.combine(other, true)
    }
}

impl Mul for &Integer {
    type Output = Integer;

    fn mul(self, other: Self) -> Integer {
        if let (Repr::Small(left), Repr::Small(right)) = (&self.0, &other.0)
            && let Some(value) = left.checked_mul(*right)
        {
            return value.into();
        }
        let (left_negative, left) = self.signed_digits();
        let (right_negative, right) = other.signed_digits();
        Integer::from_parts(
            left_negative != right_negative,
            multiply_digits(&left, &right),
        )
    }
}

impl Neg for &Integer {
    type Output = Integer;

    fn neg(self) -> Integer {
        if let Repr::Small(value) = self.0
            && let Some(value) = value.checked_neg()
        {
            return value.into();
        }
        let (negative, digits) = self.signed_digits();
        Integer::from_parts(!negative, digits.into_owned())
    }
}
