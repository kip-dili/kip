//! Arbitrary precision integers with an inline representation for machine integers.

use std::borrow::Cow;
use std::cmp::Ordering;
use std::fmt;
use std::ops::{Add, Mul, Sub};
use std::str::FromStr;
use std::sync::Arc;

use num_bigint::{BigInt, ParseBigIntError, Sign};
use num_integer::Integer as _;
use num_traits::{FromPrimitive, ToPrimitive};
use serde::{Deserialize, Deserializer, Serialize, Serializer};

#[derive(Clone, Eq, PartialEq)]
pub struct Integer(Repr);

#[derive(Clone, Eq, PartialEq)]
enum Repr {
    Small(i64),
    // Every value representable by i64 uses Small.
    Large(Arc<BigInt>),
}

impl Integer {
    pub(crate) const ZERO: Self = Self(Repr::Small(0));

    pub fn as_i64(&self) -> Option<i64> {
        match self.0 {
            Repr::Small(value) => Some(value),
            Repr::Large(_) => None,
        }
    }

    pub(crate) fn is_zero(&self) -> bool {
        matches!(self.0, Repr::Small(0))
    }

    pub(crate) fn is_negative(&self) -> bool {
        match &self.0 {
            Repr::Small(value) => *value < 0,
            Repr::Large(value) => value.sign() == Sign::Minus,
        }
    }

    pub(crate) fn to_usize(&self) -> Option<usize> {
        match &self.0 {
            Repr::Small(value) => usize::try_from(*value).ok(),
            Repr::Large(value) => value.to_usize(),
        }
    }

    pub(crate) fn to_u32(&self) -> Option<u32> {
        self.as_i64().and_then(|value| u32::try_from(value).ok())
    }

    pub(crate) fn to_f64(&self) -> Option<f64> {
        match &self.0 {
            Repr::Small(value) => Some(*value as f64),
            Repr::Large(value) => value.to_f64(),
        }
    }

    pub(crate) fn from_f64(value: f64) -> Option<Self> {
        BigInt::from_f64(value).map(Self::from)
    }

    pub(crate) fn from_unsigned_bytes_le(bytes: &[u8]) -> Self {
        BigInt::from_bytes_le(Sign::Plus, bytes).into()
    }

    pub(crate) fn bits(&self) -> u64 {
        match &self.0 {
            Repr::Small(value) => u64::from(u64::BITS - value.unsigned_abs().leading_zeros()),
            Repr::Large(value) => value.bits(),
        }
    }

    pub(crate) fn div_floor(&self, rhs: &Self) -> Self {
        if let (Repr::Small(left), Repr::Small(right)) = (&self.0, &rhs.0) {
            if let Some(quotient) = left.checked_div(*right) {
                let remainder = left % right;
                return (quotient - i64::from(needs_floor_adjustment(remainder, *right))).into();
            }
        }
        self.big().div_floor(&rhs.big()).into()
    }

    pub(crate) fn mod_floor(&self, rhs: &Self) -> Self {
        if let (Repr::Small(left), Repr::Small(right)) = (&self.0, &rhs.0) {
            if *right == -1 {
                return Self::ZERO;
            }
            let remainder = left % right;
            return if needs_floor_adjustment(remainder, *right) {
                (remainder + right).into()
            } else {
                remainder.into()
            };
        }
        self.big().mod_floor(&rhs.big()).into()
    }

    fn big(&self) -> Cow<'_, BigInt> {
        match &self.0 {
            Repr::Small(value) => Cow::Owned(BigInt::from(*value)),
            Repr::Large(value) => Cow::Borrowed(value),
        }
    }
}

fn needs_floor_adjustment(remainder: i64, divisor: i64) -> bool {
    remainder != 0 && (remainder < 0) != (divisor < 0)
}

impl From<BigInt> for Integer {
    fn from(value: BigInt) -> Self {
        match value.to_i64() {
            Some(value) => value.into(),
            None => Self(Repr::Large(Arc::new(value))),
        }
    }
}

impl From<i64> for Integer {
    fn from(value: i64) -> Self {
        Self(Repr::Small(value))
    }
}

impl From<u8> for Integer {
    fn from(value: u8) -> Self {
        i64::from(value).into()
    }
}

impl From<u32> for Integer {
    fn from(value: u32) -> Self {
        i64::from(value).into()
    }
}

impl From<u64> for Integer {
    fn from(value: u64) -> Self {
        match i64::try_from(value) {
            Ok(value) => value.into(),
            Err(_) => BigInt::from(value).into(),
        }
    }
}

impl From<usize> for Integer {
    fn from(value: usize) -> Self {
        match i64::try_from(value) {
            Ok(value) => value.into(),
            Err(_) => BigInt::from(value).into(),
        }
    }
}

impl Default for Integer {
    fn default() -> Self {
        Self::ZERO
    }
}

impl FromStr for Integer {
    type Err = ParseBigIntError;

    fn from_str(text: &str) -> Result<Self, Self::Err> {
        match text.parse::<i64>() {
            Ok(value) => Ok(value.into()),
            Err(_) => text.parse::<BigInt>().map(Self::from),
        }
    }
}

impl fmt::Display for Integer {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.0 {
            Repr::Small(value) => fmt::Display::fmt(value, formatter),
            Repr::Large(value) => fmt::Display::fmt(value, formatter),
        }
    }
}

impl fmt::Debug for Integer {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(self, formatter)
    }
}

impl Ord for Integer {
    fn cmp(&self, rhs: &Self) -> Ordering {
        match (&self.0, &rhs.0) {
            (Repr::Small(left), Repr::Small(right)) => left.cmp(right),
            (Repr::Large(left), Repr::Large(right)) => left.cmp(right),
            (Repr::Large(left), Repr::Small(_)) => {
                if left.sign() == Sign::Minus {
                    Ordering::Less
                } else {
                    Ordering::Greater
                }
            }
            (Repr::Small(_), Repr::Large(_)) => rhs.cmp(self).reverse(),
        }
    }
}

impl PartialOrd for Integer {
    fn partial_cmp(&self, rhs: &Self) -> Option<Ordering> {
        Some(self.cmp(rhs))
    }
}

impl Add for &Integer {
    type Output = Integer;

    fn add(self, rhs: Self) -> Integer {
        if let (Repr::Small(left), Repr::Small(right)) = (&self.0, &rhs.0)
            && let Some(value) = left.checked_add(*right)
        {
            return value.into();
        }
        (&*self.big() + &*rhs.big()).into()
    }
}

impl Sub for &Integer {
    type Output = Integer;

    fn sub(self, rhs: Self) -> Integer {
        if let (Repr::Small(left), Repr::Small(right)) = (&self.0, &rhs.0)
            && let Some(value) = left.checked_sub(*right)
        {
            return value.into();
        }
        (&*self.big() - &*rhs.big()).into()
    }
}

impl Mul for &Integer {
    type Output = Integer;

    fn mul(self, rhs: Self) -> Integer {
        if let (Repr::Small(left), Repr::Small(right)) = (&self.0, &rhs.0)
            && let Some(value) = left.checked_mul(*right)
        {
            return value.into();
        }
        (&*self.big() * &*rhs.big()).into()
    }
}

// Keep the same serialized numbers in the cached prelude.
impl Serialize for Integer {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.big().serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for Integer {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        BigInt::deserialize(deserializer).map(Self::from)
    }
}
