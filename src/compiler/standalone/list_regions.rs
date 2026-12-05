//! Certified iterative bodies for canonical append, filter, and reverse functions.

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::fmt::Write as _;

use crate::ast::{
    Case, Clause, Expression, ExpressionKind, Identifier, Pattern, PatternKind, Statement, Type,
    TypeKind,
};
use crate::engine::SourceStatement;
use crate::names::{infinitive_stem, reference_names};
use crate::runtime::ArgumentSyntax;

use super::dispatch::{Binding, Catalog, DefinitionId, DefinitionKind};
use super::dynamic_values::Layouts;
use super::invocation::{Leaf, plan_known};

// Canonical list variants from Layouts::collect.
const NIL: usize = 5;
const CONS: usize = 6;
const TERMINAL_CONS: usize = 7;

enum Plan {
    Append,
    Reverse {
        append: DefinitionId,
    },
    Filter {
        site: usize,
        syntax: ArgumentSyntax,
        matches_true: Vec<usize>,
        bare_force: Force,
    },
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Force {
    Never,
    Instrumental,
    Any,
}

#[derive(Default)]
pub(super) struct ListRegions(BTreeMap<DefinitionId, Plan>);

impl ListRegions {
    pub(super) fn analyze(
        units: &[&SourceStatement],
        catalog: &Catalog<'_>,
        layouts: &Layouts,
    ) -> Self {
        let mut plans: BTreeMap<_, _> = units
            .iter()
            .enumerate()
            .filter_map(|(unit, source)| {
                let id = DefinitionId {
                    unit,
                    constructor: None,
                };
                let proof = Analysis {
                    catalog,
                    layouts,
                    id,
                    epoch: units.len(),
                };
                Some((id, proof.function(&source.statement)?))
            })
            .collect();
        let appends: BTreeSet<_> = plans
            .iter()
            .filter_map(|(&id, plan)| matches!(plan, Plan::Append).then_some(id))
            .collect();
        plans.retain(|_, plan| match plan {
            Plan::Reverse { append } => appends.contains(append),
            _ => true,
        });
        Self(plans)
    }

    pub(super) fn arity(&self, id: DefinitionId) -> Option<usize> {
        self.0.get(&id).map(|plan| match plan {
            Plan::Reverse { .. } => 1,
            Plan::Append | Plan::Filter { .. } => 2,
        })
    }

    pub(super) fn emit(
        &self,
        out: &mut String,
        reachable: &BTreeSet<DefinitionId>,
        keys: &BTreeMap<DefinitionId, usize>,
        scored: &BTreeSet<DefinitionId>,
        predicate_units: &BTreeSet<usize>,
    ) -> bool {
        if !reachable.iter().any(|id| self.0.contains_key(id)) {
            return false;
        }
        let predicates: Vec<_> = keys
            .iter()
            .filter(|(id, _)| {
                id.constructor.is_none()
                    && scored.contains(id)
                    && predicate_units.contains(&id.unit)
            })
            .map(|(id, &key)| (key, id.unit))
            .collect();
        let stage_predicates = !predicates.is_empty()
            && reachable
                .iter()
                .any(|id| matches!(self.0.get(id), Some(Plan::Filter { .. })));
        if stage_predicates {
            emit_predicate_selection(out, &predicates);
            emit_small_integer_filter(out);
        }
        writeln!(
            out,
            "
fn certified_list_spine(mut value: &Datum) -> Option<(Vec<&Datum>, bool)> {{
    let mut heads = Vec::new();
    let mut rebuilt = true;
    loop {{
        let fields = match value {{
            Datum::C{NIL} => return Some((heads, rebuilt)),
            Datum::C{CONS}(fields) => fields,
            Datum::C{TERMINAL_CONS}(fields) => {{ rebuilt = false; fields }}
            _ => return None,
        }};
        let [head, tail] = fields.as_ref();
        if matches!(head, Datum::Callable(_)) {{ return None; }}
        heads.push(head);
        value = tail;
    }}
}}

fn rebuild_certified_list<'a>(heads: impl IntoIterator<Item = &'a Datum, IntoIter: DoubleEndedIterator>, tail: Datum) -> Datum {{
    heads.into_iter().rev().fold(tail, |tail, head| Datum::C{CONS}(Rc::new([head.clone(), tail])))
}}
"
        )
        .unwrap();
        for (&id, plan) in &self.0 {
            if !reachable.contains(&id) {
                continue;
            }
            let unit = id.unit;
            let parameters = if matches!(plan, Plan::Reverse { .. }) {
                "list: &Datum"
            } else {
                "source_file: &std::path::Path, list: &Datum, other: &Datum"
            };
            writeln!(
                out,
                "fn list_region_{unit}({parameters}) -> Option<Datum> {{"
            )
            .unwrap();
            match plan {
                Plan::Append => {
                    writeln!(out, "
    if !matches!(other, Datum::C{NIL} | Datum::C{CONS}(_) | Datum::C{TERMINAL_CONS}(_)) {{ return None; }}
    let (heads, rebuilt) = certified_list_spine(list)?;
    if rebuilt && matches!(other, Datum::C{NIL}) {{ return Some(list.clone()); }}
    Some(rebuild_certified_list(heads, other.clone()))
").unwrap();
                }
                Plan::Reverse { .. } => {
                    writeln!(out, "
    let (heads, _) = certified_list_spine(list)?;
    Some(heads.into_iter().fold(Datum::C{NIL}, |tail, head| Datum::C{CONS}(Rc::new([head.clone(), tail]))))
").unwrap();
                }
                Plan::Filter {
                    site,
                    syntax,
                    matches_true,
                    bare_force,
                } => {
                    out.push_str("    let Datum::Callable(saved) = other else { return None; };\n");
                    match bare_force {
                        Force::Never => {}
                        Force::Instrumental => {
                            out.push_str("    if saved.evaluates_bare(true) { return None; }\n")
                        }
                        Force::Any => {
                            out.push_str("    if saved.evaluates_bare(false) { return None; }\n")
                        }
                    }
                    let truth = matches_true
                        .iter()
                        .map(|tag| format!("Datum::C{tag}"))
                        .collect::<Vec<_>>()
                        .join(" | ");
                    writeln!(
                        out,
                        "    let syntax = Syntax {{ primary: {}, available: {}, flexible: {} }};",
                        syntax.primary(),
                        syntax.available(),
                        syntax.flexible()
                    )
                    .unwrap();
                    if stage_predicates {
                        out.push_str(
                            r"    let scalar = prepared_integer_predicate(saved, syntax);
    if let Some(predicate) = &scalar
        && let Some(filtered) = filter_small_integers(list, predicate)
    {
        return Some(filtered);
    }
",
                        );
                    }
                    out.push_str(
                        r"    let (mut heads, rebuilt) = certified_list_spine(list)?;
    let original_len = heads.len();
    heads.retain(|head| {
",
                    );
                    if stage_predicates {
                        out.push_str(
                            r"        if let (Some(predicate), Datum::Integer(head)) = (&scalar, head) {
            return predicate(head);
        }
",
                        );
                    }
                    writeln!(
                        out,
                        r"        let supplied = Supplied {{ value: (*head).clone(), syntax }};
        let result = force(source_file, dispatch(Rc::clone(saved), ArgumentBuffer::One([supplied]), {site}));
        matches!(result, {truth})
    }});
    if rebuilt && heads.len() == original_len {{ return Some(list.clone()); }}
    Some(rebuild_certified_list(heads, Datum::C{NIL}))",
                    )
                    .unwrap();
                }
            }
            out.push_str("}\n");
        }
        stage_predicates
    }
}

// Exact matching only observes the supplied case and the Integer layout. A
// probe can resolve the target for every Integer head without entering it.
fn emit_predicate_selection(out: &mut String, predicates: &[(usize, usize)]) {
    let match_keys = predicates
        .iter()
        .map(|(key, _)| key.to_string())
        .collect::<Vec<_>>()
        .join(" | ");
    writeln!(out, "
fn prepared_integer_predicate(saved: &Saved, syntax: Syntax) -> Option<impl Fn(&Integer) -> bool + '_> {{
    let [first] = saved.captured.as_slice() else {{ return None; }};
    let Datum::Integer(captured) = &first.value else {{ return None; }};
    let choices = family_choices(saved.family);
    if !choices.iter().any(|&key| matches!(key, {match_keys})) {{ return None; }}

    let probe = [
        first.clone(),
        Supplied {{ value: Datum::Integer(Integer::from(0i64)), syntax }},
    ];
    let mut best = None;
    for (position, &key) in choices.iter().enumerate() {{
        if !saved.allows(position) || DEFINITIONS[key].arity != 2 {{ continue; }}
        let mut order = [0; 2];
        let Some(score) = score(key, &probe, &mut order) else {{ continue; }};
        if best.is_none_or(|(previous, _, _)| score < previous) {{
            best = Some((score, key, order));
        }}
        if score == 0 {{ break; }}
    }}
    let (_, key, [first, _]) = best?;
    let predicate: fn(Integer, Integer) -> bool = match key {{"
    ).unwrap();
    for (key, unit) in predicates {
        writeln!(out, "        {key} => direct_scalar::scalar_{unit},").unwrap();
    }
    out.push_str(
        r"        _ => return None,
    };
    Some(move |head: &Integer| {
        if first == 0 {
            predicate(captured.clone(), head.clone())
        } else {
            predicate(head.clone(), captured.clone())
        }
    })
}
",
    );
}

// Keep the common short proper list on the stack. Only a certified
// predicate can run here, so an input that needs the general filter can retry.
fn emit_small_integer_filter(out: &mut String) {
    writeln!(
        out,
        "
fn filter_small_integers(list: &Datum, keep: impl Fn(&Integer) -> bool) -> Option<Datum> {{
    let mut cursor = list;
    let mut retained = [None; 3];
    let mut kept_count = 0;
    let mut changed = false;
    for _ in 0..retained.len() {{
        let fields = match cursor {{
            Datum::C{NIL} => break,
            Datum::C{CONS}(fields) => fields,
            Datum::C{TERMINAL_CONS}(fields) => {{ changed = true; fields }}
            _ => return None,
        }};
        let [head @ Datum::Integer(number), tail] = fields.as_ref() else {{ return None; }};
        if keep(number) {{
            retained[kept_count] = Some(head);
            kept_count += 1;
        }} else {{
            changed = true;
        }}
        cursor = tail;
    }}
    if !matches!(cursor, Datum::C{NIL}) {{
        return None;
    }}
    if !changed {{
        return Some(list.clone());
    }}
    Some(rebuild_certified_list(retained.into_iter().flatten(), Datum::C{NIL}))
}}
"
    )
    .unwrap();
}

struct Analysis<'a> {
    catalog: &'a Catalog<'a>,
    layouts: &'a Layouts,
    id: DefinitionId,
    epoch: usize,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Role {
    List,
    Other,
    Head,
    Tail,
}

type Locals<'a> = HashMap<&'a Identifier, Role>;

impl Analysis<'_> {
    fn function(&self, statement: &Statement) -> Option<Plan> {
        let Statement::Function {
            parameters,
            clauses,
            infinitive: false,
            ..
        } = statement
        else {
            return None;
        };
        let [list, rest @ ..] = parameters.as_slice() else {
            return None;
        };
        if !generic_list(&list.ty) || rest.len() > 1 {
            return None;
        }
        let mut locals = Locals::from([(&list.name.identifier, Role::List)]);
        if let [other] = rest
            && locals.insert(&other.name.identifier, Role::Other).is_some()
        {
            return None;
        }
        let [outer] = clauses.as_slice() else {
            return None;
        };
        if !matches!(outer.pattern.kind, PatternKind::Wildcard) {
            return None;
        }
        let (scrutinee, clauses) = match_expression(&outer.body)?;
        if local(scrutinee, &locals) != Some(Role::List) {
            return None;
        }
        let [empty, cons] = clauses else { return None };
        if !zero_pattern(&empty.pattern, "boş") {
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
        if [CONS, TERMINAL_CONS].iter().any(|tag| {
            !layouts
                .iter()
                .any(|(layout, order)| layout == tag && order.as_slice() == [0, 1])
        }) {
            return None;
        }
        let mut frame = locals.clone();
        bind(first, Role::Head, &mut frame)?;
        bind(second, Role::Tail, &mut frame)?;

        match rest {
            [] => self.reverse(empty, cons, &locals, &frame),
            [other] if generic_list(&other.ty) => {
                if local(&empty.body, &locals) != Some(Role::Other) {
                    return None;
                }
                self.cons(&cons.body, &frame, Shape::List)?;
                Some(Plan::Append)
            }
            [other] if matches!(other.ty.kind, TypeKind::Function(..)) => {
                self.filter(empty, cons, &locals, &frame)
            }
            _ => None,
        }
    }

    fn reverse(
        &self,
        empty: &Clause,
        cons: &Clause,
        parameters: &Locals<'_>,
        locals: &Locals<'_>,
    ) -> Option<Plan> {
        self.nil(&empty.body, parameters)?;
        let (callee, arguments) = application(&cons.body)?;
        let [first, second] = arguments else {
            return None;
        };
        let (singleton, order) = if self.reverse_tail(first, locals).is_some() {
            (second, [0, 1])
        } else {
            self.reverse_tail(second, locals)?;
            (first, [1, 0])
        };
        self.nil(self.cons_tail(singleton, locals)?, locals)?;
        let append = self.resolve(callee, arguments, locals, &[Shape::List; 2], &order)?;
        Some(Plan::Reverse { append })
    }

    fn reverse_tail(&self, expression: &Expression, locals: &Locals<'_>) -> Option<()> {
        let (callee, arguments) = application(expression)?;
        let [tail] = arguments else { return None };
        (local(tail, locals) == Some(Role::Tail)
            && self.resolve(callee, arguments, locals, &[Shape::List], &[0])? == self.id)
            .then_some(())
    }

    fn filter(
        &self,
        empty: &Clause,
        cons: &Clause,
        parameters: &Locals<'_>,
        locals: &Locals<'_>,
    ) -> Option<Plan> {
        self.nil(&empty.body, parameters)?;
        let (predicate, clauses) = match_expression(&cons.body)?;
        let (callback, arguments) = application(predicate)?;
        let [head] = arguments else { return None };
        if !matches!(callback.kind, ExpressionKind::Reference { .. })
            || local(callback, locals) != Some(Role::Other)
            || local(head, locals) != Some(Role::Head)
        {
            return None;
        }
        let [yes, no] = clauses else { return None };
        let PatternKind::Constructor(truth, fields) = &yes.pattern.kind else {
            return None;
        };
        if !fields.is_empty()
            || !truth.matches(&Identifier::simple("doğru"))
            || !matches!(no.pattern.kind, PatternKind::Wildcard)
        {
            return None;
        }
        let matches_true = self
            .layouts
            .pattern_layouts(truth, &[])
            .into_iter()
            .map(|(tag, _)| tag)
            .collect();
        let accepted = self.cons(&yes.body, locals, Shape::Callable)?;
        let rejected = self.recur(&no.body, locals, Shape::Callable)?;
        Some(Plan::Filter {
            site: strip(predicate).annotation.span.start,
            syntax: ArgumentSyntax::from_expression(head, |name| locals.contains_key(name)),
            matches_true,
            bare_force: force_mode(accepted)?.max(force_mode(rejected)?),
        })
    }

    fn nil(&self, expression: &Expression, locals: &Locals<'_>) -> Option<()> {
        let reference = strip(expression);
        if local(reference, locals).is_some() || force_mode(reference)? == Force::Never {
            return None;
        }
        let Binding::Functions(candidates) =
            self.catalog.resolve(reference, self.epoch, Some(self.id))
        else {
            return None;
        };
        let target = candidates
            .into_iter()
            .find(|&id| self.catalog.definition(id).domains.is_empty())?;
        let definition = self.catalog.definition(target);
        (definition.kind == DefinitionKind::Constructor && self.layouts.tag(target) == NIL)
            .then_some(())
    }

    fn cons<'a>(
        &self,
        expression: &'a Expression,
        locals: &Locals<'_>,
        other: Shape,
    ) -> Option<&'a Expression> {
        self.recur(self.cons_tail(expression, locals)?, locals, other)
    }

    fn cons_tail<'a>(
        &self,
        expression: &'a Expression,
        locals: &Locals<'_>,
    ) -> Option<&'a Expression> {
        let (constructor, arguments) = application(expression)?;
        let [first, second] = arguments else {
            return None;
        };
        let (tail, shapes, desired) = if local(first, locals) == Some(Role::Head) {
            (second, [Shape::Ordinary, Shape::List], [0, 1])
        } else if local(second, locals) == Some(Role::Head) {
            (first, [Shape::List, Shape::Ordinary], [1, 0])
        } else {
            return None;
        };
        let target = self.resolve(constructor, arguments, locals, &shapes, &desired)?;
        (self.catalog.definition(target).kind == DefinitionKind::Constructor
            && self.layouts.tag(target) == CONS)
            .then_some(tail)
    }

    fn recur<'a>(
        &self,
        expression: &'a Expression,
        locals: &Locals<'_>,
        other: Shape,
    ) -> Option<&'a Expression> {
        let (function, arguments) = application(expression)?;
        let [first, second] = arguments else {
            return None;
        };
        let roles = [local(first, locals)?, local(second, locals)?];
        let (value, shapes, desired) = match roles {
            [Role::Tail, Role::Other] => (second, [Shape::List, other], [0, 1]),
            [Role::Other, Role::Tail] => (first, [other, Shape::List], [1, 0]),
            _ => return None,
        };
        (self.resolve(function, arguments, locals, &shapes, &desired)? == self.id).then_some(value)
    }

    fn resolve(
        &self,
        callee: &Expression,
        args: &[Expression],
        locals: &Locals<'_>,
        shapes: &[Shape],
        desired: &[usize],
    ) -> Option<DefinitionId> {
        if !matches!(callee.kind, ExpressionKind::Reference { .. })
            || local(callee, locals).is_some()
        {
            return None;
        }
        let Binding::Functions(candidates) =
            self.catalog.resolve(callee, self.epoch, Some(self.id))
        else {
            return None;
        };
        let syntax: Vec<_> = args
            .iter()
            .map(|argument| {
                ArgumentSyntax::from_expression(argument, |name| locals.contains_key(name))
            })
            .collect();
        let Leaf::Direct { id, order } =
            plan_known(self.catalog, &candidates, &syntax, |id, domain, arg| {
                shapes[arg].compatible(self.catalog.definition(id).domains[domain])
            })?
        else {
            return None;
        };
        (order == desired).then_some(id)
    }
}

#[derive(Clone, Copy)]
enum Shape {
    List,
    Callable,
    Ordinary,
}

impl Shape {
    fn compatible(self, domain: &Type) -> Option<bool> {
        match &domain.kind {
            TypeKind::Variable(_) | TypeKind::Rigid(_) => Some(true),
            TypeKind::Primitive(_) => match self {
                Self::List | Self::Callable => Some(false),
                Self::Ordinary => None,
            },
            TypeKind::Function(..) => Some(matches!(self, Self::Callable)),
            TypeKind::Named(name) => match self {
                Self::List => Some(name.matches(&Identifier::simple("liste"))),
                Self::Callable => Some(false),
                Self::Ordinary => None,
            },
            TypeKind::Application(head, parts) => {
                if !self.compatible(head)? {
                    return Some(false);
                }
                match self {
                    Self::List => match parts.as_slice() {
                        [element] => {
                            // A nil also matches signatures whose element
                            // type a nonempty ordinary list cannot satisfy.
                            Self::Ordinary
                                .compatible(element)
                                .filter(|&matched| matched)
                        }
                        _ => Some(true),
                    },
                    Self::Callable => Some(true),
                    Self::Ordinary if matches!(parts.len(), 1 | 2) => None,
                    Self::Ordinary => Some(true),
                }
            }
        }
    }
}

fn strip(mut value: &Expression) -> &Expression {
    while let ExpressionKind::Ascribe(_, inner) = &value.kind {
        value = inner;
    }
    value
}

fn local(value: &Expression, locals: &Locals<'_>) -> Option<Role> {
    reference_names(strip(value))
        .iter()
        .find_map(|name| locals.get(name).copied())
}

fn force_mode(value: &Expression) -> Option<Force> {
    let ExpressionKind::Reference { identifier, .. } = &strip(value).kind else {
        return None;
    };
    Some(if infinitive_stem(&identifier.name).is_some() {
        Force::Never
    } else if strip(value).annotation.case == Case::Instrumental {
        Force::Instrumental
    } else {
        Force::Any
    })
}

fn match_expression(value: &Expression) -> Option<(&Expression, &[Clause])> {
    let ExpressionKind::Match { scrutinee, clauses } = &strip(value).kind else {
        return None;
    };
    Some((scrutinee, clauses))
}

fn application(value: &Expression) -> Option<(&Expression, &[Expression])> {
    let ExpressionKind::Apply {
        function,
        arguments,
    } = &strip(value).kind
    else {
        return None;
    };
    Some((function, arguments))
}

fn bind<'a>(pattern: &'a Pattern, role: Role, locals: &mut Locals<'a>) -> Option<()> {
    let PatternKind::Variable(name) = &pattern.kind else {
        return None;
    };
    locals.insert(name, role).is_none().then_some(())
}

fn zero_pattern(pattern: &Pattern, spelling: &str) -> bool {
    matches!(&pattern.kind, PatternKind::Constructor(name, fields)
        if fields.is_empty() && name.matches(&Identifier::simple(spelling)))
}

fn generic_list(ty: &Type) -> bool {
    let TypeKind::Application(head, elements) = &ty.kind else {
        return false;
    };
    let TypeKind::Named(name) = &head.kind else {
        return false;
    };
    let [element] = elements.as_slice() else {
        return false;
    };
    *name == Identifier::simple("liste")
        && matches!(element.kind, TypeKind::Variable(_) | TypeKind::Rigid(_))
}
