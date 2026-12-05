use std::rc::Rc;

use crate::homogeneous::Homogeneous;

pub struct Callable<A, B> {
    name: &'static str,
    cases: &'static [u8],
    function: Rc<dyn Fn(&str, A) -> B>,
    homogeneous: Option<Homogeneous<A>>,
}

impl<A, B> Callable<A, B> {
    pub fn new(
        name: &'static str,
        cases: &'static [u8],
        function: impl Fn(&str, A) -> B + 'static,
    ) -> Self {
        Self {
            name,
            cases,
            function: Rc::new(function),
            homogeneous: None,
        }
    }

    pub fn name(&self) -> &'static str {
        self.name
    }

    pub fn invoke(&self, source: &str, argument: A) -> B {
        (self.function)(source, argument)
    }

    pub fn with_homogeneous(mut self, homogeneous: Homogeneous<A>) -> Self {
        self.homogeneous = Some(homogeneous);
        self
    }

    pub fn retain_partial<C>(
        &self,
        mut next: Callable<A, C>,
        cases: &[crate::case_order::Syntax],
        values: &[A],
        start: usize,
    ) -> Callable<A, C>
    where
        A: Clone,
    {
        if let Some(homogeneous) = &self.homogeneous {
            next.homogeneous = Some(homogeneous.capture(cases, values, start, self.name));
        }
        next
    }

    pub fn finish_cases<R: 'static>(
        &self,
        source: &str,
        cases: &[crate::case_order::Syntax],
        values: &[A],
        start: usize,
    ) -> Option<R>
    where
        A: Clone,
    {
        self.homogeneous
            .as_ref()?
            .finish(source, cases, values, start, self.name)
    }

    pub fn case_order<const N: usize>(
        &self,
        cases: [crate::case_order::Syntax; N],
        values: [A; N],
        start: usize,
    ) -> [A; N] {
        if self.cases.len() != N {
            return values;
        }
        let mut order = [0; N];
        if crate::case_order::arrange(
            self.cases,
            &cases,
            &mut order,
            |case| *case,
            |syntax| *syntax,
            |_, _, _, _| true,
        )
        .is_none()
        {
            crate::fail_no_matching_function(start, self.name);
        }
        let mut values = values.map(Some);
        order.map(|index| values[index].take().unwrap())
    }
}

impl<A, B> Clone for Callable<A, B> {
    fn clone(&self) -> Self {
        Self {
            name: self.name,
            cases: self.cases,
            function: Rc::clone(&self.function),
            homogeneous: self.homogeneous.clone(),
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

    pub(crate) fn iter(&self) -> impl Iterator<Item = &T> {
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
