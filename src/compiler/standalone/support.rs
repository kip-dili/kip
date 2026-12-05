use std::rc::Rc;

pub struct Callable<A, B> {
    name: &'static str,
    function: Rc<dyn Fn(&str, A) -> B>,
}

impl<A, B> Callable<A, B> {
    pub fn new(name: &'static str, function: impl Fn(&str, A) -> B + 'static) -> Self {
        Self {
            name,
            function: Rc::new(function),
        }
    }

    pub fn name(&self) -> &'static str {
        self.name
    }

    pub fn invoke(&self, source: &str, argument: A) -> B {
        (self.function)(source, argument)
    }
}

impl<A, B> Clone for Callable<A, B> {
    fn clone(&self) -> Self {
        Self {
            name: self.name,
            function: Rc::clone(&self.function),
        }
    }
}

/// An immutable list whose nodes share their tails.
pub struct List<T>(Option<Rc<ListNode<T>>>);

struct ListNode<T> {
    first: T,
    tail: List<T>,
}

impl<T> List<T> {
    pub fn new() -> Self {
        Self(None)
    }

    pub fn cons(first: T, tail: Self) -> Self {
        Self(Some(Rc::new(ListNode { first, tail })))
    }

    pub fn from_vec(values: Vec<T>) -> Self {
        values
            .into_iter()
            .rev()
            .fold(Self::new(), |tail, first| Self::cons(first, tail))
    }

    pub fn split_first(&self) -> Option<(&T, &Self)> {
        self.0.as_deref().map(|node| (&node.first, &node.tail))
    }

    fn iter(&self) -> impl Iterator<Item = &T> {
        let mut remaining = self;
        std::iter::from_fn(move || {
            let (first, rest) = remaining.split_first()?;
            remaining = rest;
            Some(first)
        })
    }

    pub fn any(&self, predicate: impl FnMut(&T) -> bool) -> bool {
        self.iter().any(predicate)
    }
}

impl<T: Clone> List<T> {
    pub fn append(&self, tail: &Self) -> Self {
        if tail.0.is_none() {
            return self.clone();
        }

        let left = self.iter().collect::<Vec<_>>();
        left.into_iter()
            .rev()
            .fold(tail.clone(), |tail, first| Self::cons(first.clone(), tail))
    }

    pub fn reversed(&self) -> Self {
        self.iter()
            .cloned()
            .fold(Self::new(), |tail, first| Self::cons(first, tail))
    }

    pub fn filter(&self, mut predicate: impl FnMut(&T) -> bool) -> Self {
        Self::from_vec(
            self.iter()
                .filter(|item| predicate(item))
                .cloned()
                .collect(),
        )
    }
}

impl<T> Clone for List<T> {
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl<T> Drop for List<T> {
    fn drop(&mut self) {
        // Drop the uniquely owned prefix iteratively so long lists use no stack.
        let mut next = self.0.take();
        while let Some(node) = next {
            let Ok(mut node) = Rc::try_unwrap(node) else {
                break;
            };
            next = node.tail.0.take();
        }
    }
}
