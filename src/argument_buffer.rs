//! Inline storage for short call argument lists.

use std::convert::Infallible;
use std::ops::Deref;

pub(crate) enum ArgumentBuffer<T> {
    Empty,
    One([T; 1]),
    Two([T; 2]),
    Three([T; 3]),
    Heap(Vec<T>),
}

impl<T> ArgumentBuffer<T> {
    pub(crate) fn try_collect<E>(
        mut values: impl ExactSizeIterator<Item = std::result::Result<T, E>>,
    ) -> std::result::Result<Self, E> {
        Ok(match values.len() {
            0 => Self::Empty,
            1 => Self::One([values.next().unwrap()?]),
            2 => Self::Two([values.next().unwrap()?, values.next().unwrap()?]),
            3 => Self::Three([
                values.next().unwrap()?,
                values.next().unwrap()?,
                values.next().unwrap()?,
            ]),
            _ => Self::Heap(values.collect::<std::result::Result<_, _>>()?),
        })
    }

    pub(crate) fn collect(values: impl ExactSizeIterator<Item = T>) -> Self {
        Self::try_collect(values.map(Ok::<_, Infallible>)).unwrap()
    }

    pub(crate) fn map<U>(self, transform: impl FnMut(T) -> U) -> ArgumentBuffer<U> {
        match self {
            Self::Empty => ArgumentBuffer::Empty,
            Self::One(values) => ArgumentBuffer::One(values.map(transform)),
            Self::Two(values) => ArgumentBuffer::Two(values.map(transform)),
            Self::Three(values) => ArgumentBuffer::Three(values.map(transform)),
            Self::Heap(values) => ArgumentBuffer::Heap(values.into_iter().map(transform).collect()),
        }
    }

    // Generated functions with a fixed arity already checked the argument count.
    #[allow(dead_code)]
    pub(crate) fn into_array<const N: usize>(self) -> [T; N] {
        fn collect_array<T, const N: usize>(
            mut values: impl ExactSizeIterator<Item = T>,
        ) -> [T; N] {
            assert_eq!(values.len(), N);
            std::array::from_fn(|_| values.next().unwrap())
        }
        match self {
            Self::Empty => collect_array(std::iter::empty()),
            Self::One(values) => collect_array(values.into_iter()),
            Self::Two(values) => collect_array(values.into_iter()),
            Self::Three(values) => collect_array(values.into_iter()),
            Self::Heap(values) => values.try_into().unwrap_or_else(|_| unreachable!()),
        }
    }

    pub(crate) fn into_vec(self) -> Vec<T> {
        match self {
            Self::Empty => Vec::new(),
            Self::One(values) => values.into(),
            Self::Two(values) => values.into(),
            Self::Three(values) => values.into(),
            Self::Heap(values) => values,
        }
    }
}

impl<T> Deref for ArgumentBuffer<T> {
    type Target = [T];

    fn deref(&self) -> &Self::Target {
        match self {
            Self::Empty => &[],
            Self::One(values) => values,
            Self::Two(values) => values,
            Self::Three(values) => values,
            Self::Heap(values) => values,
        }
    }
}
