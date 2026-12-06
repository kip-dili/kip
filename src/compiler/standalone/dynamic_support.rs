// Call data for the program-specific lookup and function tables emitted below.
use crate::argument_buffer::ArgumentBuffer;
use crate::case_order::Syntax;

#[derive(Clone)]
struct Supplied {
    value: Datum,
    syntax: Syntax,
}

struct Saved {
    family: usize,
    viable: Option<Viable>,
    captured: Captured,
}

enum Viable {
    Static(&'static [bool]),
    Dynamic(Rc<[bool]>),
}

enum Captured {
    Empty,
    One(Supplied),
    Many(Vec<Supplied>),
}

impl Captured {
    fn collect(mut args: impl ExactSizeIterator<Item = Supplied>) -> Self {
        match args.len() {
            0 => Self::Empty,
            1 => Self::One(args.next().unwrap()),
            _ => Self::Many(args.collect()),
        }
    }

    fn from_buffer(args: ArgumentBuffer<Supplied>) -> Self {
        match args {
            ArgumentBuffer::Empty => Self::Empty,
            ArgumentBuffer::One([arg]) => Self::One(arg),
            ArgumentBuffer::Heap(mut args) if args.len() == 1 => Self::One(args.pop().unwrap()),
            args => Self::Many(args.into_vec()),
        }
    }

    fn as_slice(&self) -> &[Supplied] {
        match self {
            Self::Empty => &[],
            Self::One(arg) => std::slice::from_ref(arg),
            Self::Many(args) => args,
        }
    }
}

impl Saved {
    fn allows(&self, position: usize) -> bool {
        match &self.viable {
            None => true,
            Some(Viable::Static(allowed)) => allowed[position],
            Some(Viable::Dynamic(allowed)) => allowed[position],
        }
    }

    fn name(&self) -> &'static str {
        let choices = family_choices(self.family);
        let (position, &id) = choices
            .iter()
            .enumerate()
            .find(|(position, _)| self.allows(*position))
            .unwrap();
        debug_assert!(self.allows(position));
        DEFINITIONS[id].name
    }

    fn evaluates_bare(&self, instrumental: bool) -> bool {
        family_choices(self.family)
            .iter()
            .enumerate()
            .any(|(position, &id)| {
                let definition = &DEFINITIONS[id];
                self.allows(position)
                    && definition.arity == 0
                    && (!instrumental || definition.constructor)
            })
    }
}

struct DefinitionInfo {
    name: &'static str,
    arity: usize,
    constructor: bool,
}

enum Outcome {
    Return(Datum),
    Tail {
        id: usize,
        values: ArgumentBuffer<Datum>,
        site: usize,
    },
}

fn force(source_file: &std::path::Path, mut outcome: Outcome) -> Datum {
    loop {
        match outcome {
            Outcome::Return(value) => return value,
            Outcome::Tail { id, values, site } => {
                outcome = enter(source_file, id, values, site);
            }
        }
    }
}

#[inline]
fn evaluate_bare(
    source_file: &std::path::Path,
    value: &Datum,
    instrumental: bool,
    site: usize,
) -> Datum {
    match value {
        Datum::Callable(saved) if saved.evaluates_bare(instrumental) => {
            force(source_file, dispatch(saved.clone(), ArgumentBuffer::Empty, site))
        }
        value => value.clone(),
    }
}

fn dispatch(saved: Rc<Saved>, supplied: ArgumentBuffer<Supplied>, site: usize) -> Outcome {
    let supplied = match (saved.captured.as_slice(), supplied) {
        ([], supplied) => supplied,
        ([first], ArgumentBuffer::One([second])) => ArgumentBuffer::Two([first.clone(), second]),
        (captured, supplied) => ArgumentBuffer::Heap(
            captured
                .iter()
                .cloned()
                .chain(supplied.into_vec())
                .collect(),
        ),
    };
    let choices = family_choices(saved.family);
    let mut viable = Vec::new();
    let mut inline_order = [0; 8];
    let mut heap_order;
    let order = if supplied.len() <= inline_order.len() {
        &mut inline_order[..supplied.len()]
    } else {
        heap_order = vec![0; supplied.len()];
        &mut heap_order
    };
    let mut best = None;
    for (position, &id) in choices.iter().enumerate() {
        if !saved.allows(position) {
            continue;
        }
        let definition = &DEFINITIONS[id];
        if definition.arity < supplied.len() {
            continue;
        }
        let Some(score) = score(id, &supplied, order) else {
            continue;
        };
        if definition.arity > supplied.len() {
            if viable.is_empty() {
                viable.resize(choices.len(), false);
            }
            viable[position] = true;
            continue;
        }
        if score == 0 {
            return tail(id, order, &supplied, site);
        }
        if best.as_ref().is_none_or(|(previous, _)| score < *previous) {
            best = Some((score, tail(id, order, &supplied, site)));
        }
    }
    if let Some((_, outcome)) = best {
        return outcome;
    }
    if viable.is_empty() {
        fail_no_matching_function(site, saved.name());
    }
    Outcome::Return(Datum::Callable(Rc::new(Saved {
        family: saved.family,
        viable: Some(Viable::Dynamic(viable.into())),
        captured: Captured::from_buffer(supplied),
    })))
}

fn tail(id: usize, order: &[usize], supplied: &[Supplied], site: usize) -> Outcome {
    let values = ArgumentBuffer::collect(order.iter().map(|&index| supplied[index].value.clone()));
    Outcome::Tail { id, values, site }
}

fn resolve(target: LookupTarget, start: usize, name: &str) -> Datum {
    match target {
        LookupTarget::Unknown => fail_unknown(start, name),
        LookupTarget::Value(unit) => get_value(unit),
        LookupTarget::Family(id) => new_callable(id),
    }
}
