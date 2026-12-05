// Arithmetic for integers in emitted standalone programs.
use std::borrow::Cow;
use std::cmp::Ordering;
use std::fmt;
use std::ops::{Add, Neg, Sub};

const BASE: u64 = 1_000_000_000;
const DECIMAL_DIGITS: u32 = 9;

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub(super) struct Integer(Repr);

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
enum Repr {
    Small(i64),
    // Least significant limb first. Only magnitudes outside i64 are stored here.
    Large { negative: bool, digits: Vec<u32> },
}

impl Integer {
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

    fn from_parts(negative: bool, mut digits: Vec<u32>) -> Self {
        while digits.last() == Some(&0) {
            digits.pop();
        }
        let magnitude = digits.iter().rev().try_fold(0u64, |value, &digit| {
            value.checked_mul(BASE)?.checked_add(u64::from(digit))
        });
        if let Some(value) = magnitude {
            if let Ok(small) = i64::try_from(value) {
                return (if negative { -small } else { small }).into();
            }
            if negative && value == i64::MIN.unsigned_abs() {
                return i64::MIN.into();
            }
        }
        Self(Repr::Large { negative, digits })
    }

    fn signed_digits(&self) -> (bool, Cow<'_, [u32]>) {
        match &self.0 {
            Repr::Small(value) => {
                let mut magnitude = value.unsigned_abs();
                let mut digits = Vec::new();
                while magnitude != 0 {
                    digits.push((magnitude % BASE) as u32);
                    magnitude /= BASE;
                }
                (*value < 0, Cow::Owned(digits))
            }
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
            Ordering::Equal => 0.into(),
        }
    }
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
    result
}

impl From<i64> for Integer {
    fn from(value: i64) -> Self {
        Self(Repr::Small(value))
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

impl Neg for &Integer {
    type Output = Integer;

    fn neg(self) -> Integer {
        if let Repr::Small(value) = self.0 {
            if let Some(value) = value.checked_neg() {
                return value.into();
            }
        }
        let (negative, digits) = self.signed_digits();
        Integer::from_parts(!negative, digits.into_owned())
    }
}
