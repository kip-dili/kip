//! Recognize pure membership scans and emit borrowed Rust loops.

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::fmt::Write as _;

use crate::ast::{
    Clause, Expression, ExpressionKind, Identifier, Pattern, PatternKind, PrimitiveType, Statement,
    Type, TypeKind,
};
use crate::engine::SourceStatement;
use crate::names::{infinitive_stem, reference_names};
use crate::runtime::ArgumentSyntax;

use super::dispatch::{Binding, Catalog, DefinitionId, DefinitionKind};
use super::dynamic_values::Layouts;
use super::invocation::{Leaf, plan_known};

// Canonical constructors initialized by Layouts::collect. List literals use
// NOMINATIVE_CONS for their final cons; ordinary list constructors use CONS.
const FALSE: usize = 1;
const TRUE: usize = 0;
const NIL: usize = 5;
const CONS: usize = 6;
const NOMINATIVE_CONS: usize = 7;

#[derive(Clone, PartialEq, Eq)]
struct Record {
    owner: Identifier,
    name: Identifier,
    tag: usize,
}

#[derive(Clone, PartialEq, Eq)]
enum Element {
    Integer,
    Record(Record),
}

#[derive(Clone, PartialEq, Eq)]
enum Container {
    List(Element),
    Record(Record),
}

enum Predicate {
    IntegerEqual,
    Record(DefinitionId),
}

enum Body {
    List(Predicate),
    Record {
        tag: usize,
        empty: DefinitionId,
        nonempty: DefinitionId,
    },
}

struct Region {
    container: Container,
    body: Body,
}

#[derive(Default)]
pub(super) struct Regions(BTreeMap<DefinitionId, Region>);

impl Regions {
    pub(super) fn analyze(
        units: &[&SourceStatement],
        catalog: &Catalog<'_>,
        layouts: &Layouts,
    ) -> Self {
        let mut regions: BTreeMap<_, _> = units
            .iter()
            .enumerate()
            .filter_map(|(unit, _)| {
                let id = DefinitionId {
                    unit,
                    constructor: None,
                };
                Some((
                    id,
                    Analysis {
                        units,
                        catalog,
                        layouts,
                        active: id,
                    }
                    .region()?,
                ))
            })
            .collect();

        // A call may use a region only when its own projection verifies the
        // layout assumed by the caller. Reject missing/transitively rejected
        // dependencies before generating any body.
        loop {
            let count = regions.len();
            let compatible: BTreeSet<_> = regions
                .iter()
                .filter(|(_, region)| match (&region.container, &region.body) {
                    (Container::List(Element::Integer), Body::List(Predicate::IntegerEqual)) => {
                        true
                    }
                    (
                        Container::List(Element::Record(record)),
                        Body::List(Predicate::Record(target)),
                    ) => matches!(regions.get(target).map(|entry| &entry.container),
                                 Some(Container::Record(actual)) if actual == record),
                    (
                        Container::Record(_),
                        Body::Record {
                            empty, nonempty, ..
                        },
                    ) => {
                        matches!(
                            regions.get(empty).map(|entry| &entry.container),
                            Some(Container::List(_))
                        ) && matches!(
                            regions.get(nonempty).map(|entry| &entry.container),
                            Some(Container::List(Element::Integer))
                        )
                    }
                    _ => false,
                })
                .map(|(&id, _)| id)
                .collect();
            regions.retain(|id, _| compatible.contains(id));
            if regions.len() == count {
                return Self(regions);
            }
        }
    }

    pub(super) fn contains(&self, id: DefinitionId) -> bool {
        self.0.contains_key(&id)
    }

    pub(super) fn emit(&self, output: &mut String, reachable: &BTreeSet<DefinitionId>) {
        let mut pending: Vec<_> = reachable
            .iter()
            .copied()
            .filter(|&id| self.contains(id))
            .collect();
        let mut needed = BTreeSet::new();
        while let Some(id) = pending.pop() {
            if needed.insert(id) {
                match self.0[&id].body {
                    Body::List(Predicate::Record(target)) => pending.push(target),
                    Body::Record {
                        empty, nonempty, ..
                    } => pending.extend([empty, nonempty]),
                    Body::List(Predicate::IntegerEqual) => {}
                }
            }
        }
        for id in needed {
            let region = &self.0[&id];
            let unit = id.unit;
            writeln!(
                output,
                "\nfn membership_{unit}(value: &Datum, needle: &Integer) -> Option<bool> {{"
            )
            .unwrap();
            match &region.body {
                Body::List(predicate) => {
                    writeln!(output,
                        "let mut cursor = value;\nloop {{\n                         let fields = match cursor {{\n                         Datum::C{NIL} => return Some(false),\n                         Datum::C{CONS}(fields) | Datum::C{NOMINATIVE_CONS}(fields) => fields,\n                         _ => return None,\n}};\n                         let [head, tail] = fields.as_ref();"
                    ).unwrap();
                    match predicate {
                        Predicate::IntegerEqual => output.push_str(
                            "let Datum::Integer(head) = head else { return None; };\n                             if head == needle { return Some(true); }\n",
                        ),
                        Predicate::Record(target) => {
                            writeln!(output, "if membership_{}(head, needle)? {{ return Some(true); }}", target.unit).unwrap();
                        }
                    }
                    output.push_str("cursor = tail;\n}\n");
                }
                Body::Record {
                    tag,
                    empty,
                    nonempty,
                } => {
                    writeln!(output,
                        "let Datum::C{tag}(fields) = value else {{ return None; }};\n                         let [list] = fields.as_ref();\n                         if matches!(list, Datum::C{NIL}) {{ membership_{}(list, needle) }} else {{ membership_{}(list, needle) }}",
                        empty.unit, nonempty.unit
                    ).unwrap();
                }
            }
            output.push_str("}\n");
        }
    }
}

struct Analysis<'a> {
    units: &'a [&'a SourceStatement],
    catalog: &'a Catalog<'a>,
    layouts: &'a Layouts,
    active: DefinitionId,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Role {
    Container,
    Needle,
    Head,
    Tail,
    Payload,
}

type Locals<'a> = HashMap<&'a Identifier, Role>;

impl Analysis<'_> {
    fn region(&self) -> Option<Region> {
        let Statement::Function {
            parameters,
            clauses,
            infinitive: false,
            ..
        } = &self.units[self.active.unit].statement
        else {
            return None;
        };
        let [container, needle] = parameters.as_slice() else {
            return None;
        };
        if !integer(&needle.ty) || container.name.identifier == needle.name.identifier {
            return None;
        }
        let locals = Locals::from([
            (&container.name.identifier, Role::Container),
            (&needle.name.identifier, Role::Needle),
        ]);
        let [outer] = clauses.as_slice() else {
            return None;
        };
        if !matches!(outer.pattern.kind, PatternKind::Wildcard) {
            return None;
        }
        let clauses = local_match(&outer.body, &locals, Role::Container)?;
        if let Some(element) = list_element(&container.ty) {
            let element = if integer(element) {
                Element::Integer
            } else {
                Element::Record(self.record(element)?)
            };
            let body = self.list_body(clauses, &element, &locals)?;
            Some(Region {
                container: Container::List(element),
                body,
            })
        } else {
            let record = self.record(&container.ty)?;
            let body = self.record_body(clauses, &record, &locals)?;
            Some(Region {
                container: Container::Record(record),
                body,
            })
        }
    }

    fn list_body(
        &self,
        clauses: &[Clause],
        element: &Element,
        locals: &Locals<'_>,
    ) -> Option<Body> {
        let [empty, cons] = clauses else { return None };
        if !bool_or_nil_pattern(&empty.pattern, "boş")
            || !self.truth_reference(&empty.body, locals, FALSE)
        {
            return None;
        }
        let PatternKind::Constructor(name, children) = &cons.pattern.kind else {
            return None;
        };
        let [first, second] = children.as_slice() else {
            return None;
        };
        if !name.matches(&Identifier::simple("eki")) {
            return None;
        }
        let cases = [first.annotation.case, second.annotation.case];
        let layouts = self.layouts.pattern_layouts(name, &cases);
        for tag in [CONS, NOMINATIVE_CONS] {
            let (_, fields) = layouts.iter().find(|(layout, _)| *layout == tag)?;
            if fields.as_slice() != [0, 1] {
                return None;
            }
        }

        let mut frame = locals.clone();
        bind(first, Role::Head, &mut frame)?;
        bind(second, Role::Tail, &mut frame)?;
        let ExpressionKind::Match { scrutinee, clauses } = &strip(&cons.body).kind else {
            return None;
        };
        let [yes, no] = clauses.as_slice() else {
            return None;
        };
        if !bool_or_nil_pattern(&yes.pattern, "doğru")
            || !(matches!(no.pattern.kind, PatternKind::Wildcard)
                || bool_or_nil_pattern(&no.pattern, "yanlış"))
            || !self.truth_reference(&yes.body, &frame, TRUE)
        {
            return None;
        }

        let head = ObservedShape::element(element);
        let integer = ObservedShape::Integer;
        let predicate = self.call(
            scrutinee,
            &frame,
            (Role::Head, &head),
            (Role::Needle, &integer),
            matches!(element, Element::Integer),
        )?;
        let predicate = match element {
            Element::Integer
                if self.catalog.definition(predicate).kind == DefinitionKind::Primitive
                    && self.catalog.definition(predicate).name
                        == &Identifier::simple("eşitlik") =>
            {
                Predicate::IntegerEqual
            }
            Element::Record(_)
                if self.catalog.definition(predicate).kind == DefinitionKind::Function =>
            {
                Predicate::Record(predicate)
            }
            _ => return None,
        };

        // The live overload can change when the tail becomes empty, so
        // certify the self edge in both observational cases.
        for tail in [ObservedShape::Nil, ObservedShape::Cons(element)] {
            if self.call(
                &no.body,
                &frame,
                (Role::Tail, &tail),
                (Role::Needle, &integer),
                false,
            )? != self.active
            {
                return None;
            }
        }
        Some(Body::List(predicate))
    }

    fn record_body(
        &self,
        clauses: &[Clause],
        record: &Record,
        locals: &Locals<'_>,
    ) -> Option<Body> {
        let [clause] = clauses else { return None };
        let PatternKind::Constructor(name, children) = &clause.pattern.kind else {
            return None;
        };
        let [payload] = children.as_slice() else {
            return None;
        };
        if !name.matches(&record.name) {
            return None;
        }
        let mut frame = locals.clone();
        bind(payload, Role::Payload, &mut frame)?;
        let integer = ObservedShape::Integer;
        let empty = self.call(
            &clause.body,
            &frame,
            (Role::Payload, &ObservedShape::Nil),
            (Role::Needle, &integer),
            false,
        )?;
        let nonempty = self.call(
            &clause.body,
            &frame,
            (Role::Payload, &ObservedShape::Cons(&Element::Integer)),
            (Role::Needle, &integer),
            false,
        )?;
        Some(Body::Record {
            tag: record.tag,
            empty,
            nonempty,
        })
    }

    fn record(&self, ty: &Type) -> Option<Record> {
        let TypeKind::Named(owner) = &ty.kind else {
            return None;
        };
        let mut found = None;
        for (unit, source) in self.units.iter().enumerate() {
            let Statement::Type {
                name,
                parameters,
                constructors,
            } = &source.statement
            else {
                continue;
            };
            if &name.identifier != owner {
                continue;
            }
            let [constructor] = constructors.as_slice() else {
                return None;
            };
            let [field] = constructor.fields.as_slice() else {
                return None;
            };
            if !parameters.is_empty() || !integer(list_element(field)?) || found.is_some() {
                return None;
            }
            found = Some(Record {
                owner: owner.clone(),
                name: constructor.name.identifier.clone(),
                tag: self.layouts.tag(DefinitionId {
                    unit,
                    constructor: Some(0),
                }),
            });
        }
        found
    }

    fn truth_reference(&self, expression: &Expression, locals: &Locals<'_>, tag: usize) -> bool {
        let reference = strip(expression);
        let ExpressionKind::Reference { identifier, .. } = &reference.kind else {
            return false;
        };
        if infinitive_stem(&identifier.name).is_some() || resolve_local(reference, locals).is_some()
        {
            return false;
        }
        let Binding::Functions(candidates) =
            self.catalog
                .resolve(reference, self.units.len(), Some(self.active))
        else {
            return false;
        };
        candidates
            .into_iter()
            .find(|&id| self.catalog.definition(id).domains.is_empty())
            .is_some_and(|id| {
                self.catalog.definition(id).kind == DefinitionKind::Constructor
                    && self.layouts.tag(id) == tag
            })
    }

    fn call(
        &self,
        expression: &Expression,
        locals: &Locals<'_>,
        left: (Role, &ObservedShape<'_>),
        right: (Role, &ObservedShape<'_>),
        allow_swap: bool,
    ) -> Option<DefinitionId> {
        let ExpressionKind::Apply {
            function,
            arguments,
        } = &strip(expression).kind
        else {
            return None;
        };
        if !matches!(function.kind, ExpressionKind::Reference { .. })
            || resolve_local(function, locals).is_some()
        {
            return None;
        }
        let [first, second] = arguments.as_slice() else {
            return None;
        };
        let roles = [
            resolve_local(first, locals)?,
            resolve_local(second, locals)?,
        ];
        let wanted = [left.0, right.0];
        let shapes = if roles == wanted {
            [left.1, right.1]
        } else if roles == [right.0, left.0] {
            [right.1, left.1]
        } else {
            return None;
        };
        let syntax = arguments
            .iter()
            .map(|argument| {
                ArgumentSyntax::from_expression(argument, |name| locals.contains_key(name))
            })
            .collect::<Vec<_>>();
        let Binding::Functions(candidates) =
            self.catalog
                .resolve(function, self.units.len(), Some(self.active))
        else {
            return None;
        };
        let Leaf::Direct { id, order } = plan_known(
            self.catalog,
            &candidates,
            &syntax,
            |id, domain, argument| {
                shapes[argument].compatibility(self.catalog.definition(id).domains[domain])
            },
        )?
        else {
            return None;
        };
        let [first, second] = order.as_slice() else {
            return None;
        };
        let actual = [roles[*first], roles[*second]];
        (actual == wanted || allow_swap && actual == [right.0, left.0]).then_some(id)
    }
}

fn strip(mut value: &Expression) -> &Expression {
    while let ExpressionKind::Ascribe(_, inner) = &value.kind {
        value = inner;
    }
    value
}

fn resolve_local(value: &Expression, locals: &Locals<'_>) -> Option<Role> {
    reference_names(strip(value))
        .iter()
        .find_map(|name| locals.get(name).copied())
}

fn local_match<'a>(value: &'a Expression, locals: &Locals<'_>, role: Role) -> Option<&'a [Clause]> {
    let ExpressionKind::Match { scrutinee, clauses } = &strip(value).kind else {
        return None;
    };
    (resolve_local(scrutinee, locals) == Some(role)).then_some(clauses)
}

fn bind<'a>(pattern: &'a Pattern, role: Role, locals: &mut Locals<'a>) -> Option<()> {
    let PatternKind::Variable(name) = &pattern.kind else {
        return None;
    };
    locals.insert(name, role).is_none().then_some(())
}

fn bool_or_nil_pattern(pattern: &Pattern, spelling: &str) -> bool {
    matches!(&pattern.kind, PatternKind::Constructor(name, fields)
        if fields.is_empty() && name.matches(&Identifier::simple(spelling)))
}

fn integer(ty: &Type) -> bool {
    matches!(ty.kind, TypeKind::Primitive(PrimitiveType::Integer))
}

fn list_element(ty: &Type) -> Option<&Type> {
    let TypeKind::Application(head, elements) = &ty.kind else {
        return None;
    };
    let TypeKind::Named(name) = &head.kind else {
        return None;
    };
    let [element] = elements.as_slice() else {
        return None;
    };
    (name == &Identifier::simple("liste")).then_some(element)
}

#[derive(Clone, Copy)]
enum ObservedShape<'a> {
    Integer,
    Nil,
    Cons(&'a Element),
    Record(&'a Record),
}

impl<'a> ObservedShape<'a> {
    fn element(element: &'a Element) -> Self {
        match element {
            Element::Integer => Self::Integer,
            Element::Record(record) => Self::Record(record),
        }
    }

    fn compatibility(self, ty: &Type) -> Option<bool> {
        match &ty.kind {
            TypeKind::Variable(_) | TypeKind::Rigid(_) => Some(true),
            TypeKind::Primitive(kind) => {
                Some(matches!(self, Self::Integer) && *kind == PrimitiveType::Integer)
            }
            TypeKind::Function(..) => Some(false),
            TypeKind::Named(name) => Some(match self {
                Self::Integer => false,
                Self::Nil | Self::Cons(_) => name.matches(&Identifier::simple("liste")),
                Self::Record(record) => name.matches(&record.owner),
            }),
            TypeKind::Application(head, parts) => {
                if !self.compatibility(head)? {
                    return Some(false);
                }
                match (self, parts.as_slice()) {
                    (Self::Cons(element), [expected]) => {
                        Self::element(element).compatibility(expected)
                    }
                    // An unusually named record would expose an unvalidated
                    // payload to the runtime's list-head type check.
                    (Self::Record(record), [_]) if record.name.name.as_ref() == "eki" => None,
                    _ => Some(true),
                }
            }
        }
    }
}
