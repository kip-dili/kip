// Capture homogeneous callable arguments without binding their formal slots.
use std::any::Any;
use std::rc::Rc;

use crate::case_order::{self, Syntax};

type Call<A> = dyn Fn(&str, Vec<A>) -> Box<dyn Any>;

pub struct Homogeneous<A> {
    formals: &'static [u8],
    call: Rc<Call<A>>,
    supplied: Rc<[(Syntax, A)]>,
}

impl<A> Homogeneous<A> {
    pub fn new(
        formals: &'static [u8],
        call: impl Fn(&str, Vec<A>) -> Box<dyn Any> + 'static,
    ) -> Self {
        Self {
            formals,
            call: Rc::new(call),
            supplied: Rc::from([]),
        }
    }

    fn order(&self, cases: &[Syntax], start: usize, name: &str) -> Vec<usize> {
        let combined;
        let cases = if self.supplied.is_empty() {
            cases
        } else {
            combined = self
                .supplied
                .iter()
                .map(|(syntax, _)| *syntax)
                .chain(cases.iter().copied())
                .collect::<Vec<_>>();
            &combined
        };
        let mut order = vec![0; cases.len()];
        if cases.len() > self.formals.len()
            || case_order::arrange(
                self.formals,
                cases,
                &mut order,
                |case| *case,
                |syntax| *syntax,
                |_, _, _, _| true,
            )
            .is_none()
        {
            crate::fail_no_matching_function(start, name);
        }
        order
    }
}

impl<A: Clone> Homogeneous<A> {
    pub fn capture(&self, cases: &[Syntax], values: &[A], start: usize, name: &str) -> Self {
        assert_eq!(cases.len(), values.len());
        self.order(cases, start, name);
        Self {
            formals: self.formals,
            call: Rc::clone(&self.call),
            supplied: self
                .supplied
                .iter()
                .cloned()
                .chain(cases.iter().copied().zip(values.iter().cloned()))
                .collect(),
        }
    }

    pub fn finish<R: 'static>(
        &self,
        source: &str,
        cases: &[Syntax],
        values: &[A],
        start: usize,
        name: &str,
    ) -> Option<R> {
        assert_eq!(cases.len(), values.len());
        if self.supplied.len() + cases.len() < self.formals.len() {
            return None;
        }
        let order = self.order(cases, start, name);
        let arguments = order
            .into_iter()
            .map(|index| {
                if let Some((_, value)) = self.supplied.get(index) {
                    value.clone()
                } else {
                    values[index - self.supplied.len()].clone()
                }
            })
            .collect();
        Some(
            *(self.call)(source, arguments)
                .downcast::<R>()
                .expect("typed callable has its generated result type"),
        )
    }
}

impl<A> Clone for Homogeneous<A> {
    fn clone(&self) -> Self {
        Self {
            formals: self.formals,
            call: Rc::clone(&self.call),
            supplied: Rc::clone(&self.supplied),
        }
    }
}
