use std::cell::Cell;
use std::collections::{BTreeMap, HashMap};
use std::fmt::Write as _;
use std::path::Path;

use crate::ast::{
    Case, Clause, Expression, ExpressionKind, Identifier, Literal, Pattern, PatternKind,
    PrimitiveType, Statement, Type, TypeKind, argument_order,
};
use crate::engine::BUILTIN_ROOT;
use crate::names::{infinitive_stem, reference_names};
use crate::runtime::probe_argument_order;
use crate::source::Span;
use crate::typecheck::{CallTarget, Term};

use super::dispatch::{Binding, Definition, DefinitionId, DefinitionKind, EpochBinding};
use super::{Emitter, Result, unsupported};

type Locals = HashMap<Identifier, String>;
type Generics = BTreeMap<Identifier, String>;

struct SelfTailCall<'a> {
    unit: usize,
    parameters: &'a [String],
    emitted: Cell<bool>,
}

struct ListDispatch {
    index: usize,
    empty: CallTarget,
    nonempty: CallTarget,
}

impl Emitter<'_> {
    pub(super) fn unconditional_lookup_error(&self, expression: &Expression) -> Option<String> {
        match &expression.kind {
            ExpressionKind::Ascribe(_, value) => self.unconditional_lookup_error(value),
            ExpressionKind::Apply { function, .. } => self.unconditional_lookup_error(function),
            ExpressionKind::Reference { identifier, .. }
                if self.catalog.as_ref()?.resolve(expression, self.scope, None)
                    == Binding::Unknown =>
            {
                Some(unknown_name(expression, identifier))
            }
            _ => None,
        }
    }

    pub(super) fn generalized_empty(&self, id: usize) -> Option<&'static str> {
        let Statement::Value { value, .. } = &self.units[id].statement else {
            return None;
        };
        let ExpressionKind::Reference { identifier, .. } = &value.kind else {
            return None;
        };
        if infinitive_stem(&identifier.name).is_some() {
            return None;
        }
        let catalog = self.catalog.as_ref()?;
        let Binding::Functions(options) = catalog.resolve(value, id, None) else {
            return None;
        };
        if value.annotation.case == Case::Instrumental
            && !options.iter().any(|&option| {
                let definition = catalog.definition(option);
                definition.domains.is_empty() && definition.kind == DefinitionKind::Constructor
            })
        {
            return None;
        }
        let definition = options.iter().find_map(|&option| {
            let definition = catalog.definition(option);
            definition
                .domains
                .is_empty()
                .then_some((option, definition))
        })?;
        let (option, definition) = definition;
        if definition.effect || !self.units[option.unit].path.starts_with(BUILTIN_ROOT) {
            return None;
        }
        match (
            definition.owner.map(|owner| owner.name.as_ref()),
            definition.name.to_string().as_str(),
            definition.kind,
        ) {
            (Some("liste"), "boş", DefinitionKind::Constructor) => Some("List::new()"),
            (Some("olasılık"), "yokluk", DefinitionKind::Constructor) => Some("None"),
            (None, "boş-küme", DefinitionKind::Primitive) => Some("Set::new()"),
            (None, "boş-sözlük", DefinitionKind::Primitive) => Some("Dictionary::new()"),
            _ => None,
        }
    }

    fn global_bindings(&self, reference: &Expression) -> Vec<EpochBinding> {
        let Some(catalog) = &self.catalog else {
            return Vec::new();
        };
        if !matches!(self.units[self.scope].statement, Statement::Function { .. }) {
            return vec![EpochBinding {
                epochs: self.scope..self.scope + 1,
                binding: catalog.resolve(reference, self.scope, None),
            }];
        }
        let active = DefinitionId {
            unit: self.scope,
            constructor: None,
        };
        catalog
            .epoch_ranges(reference, Some(active))
            .into_iter()
            .filter_map(|mut range| {
                range.epochs.start = range.epochs.start.max(self.scope + 1);
                self.units
                    .get(range.epochs.start..range.epochs.end.min(self.units.len()))?
                    .iter()
                    .any(|unit| {
                        matches!(
                            unit.statement,
                            Statement::Value { .. } | Statement::Expression(_)
                        )
                    })
                    .then_some(range)
            })
            .collect()
    }

    fn exact_target(
        &self,
        reference: &Expression,
        arguments: &[Expression],
        locals: &Locals,
        bindings: &[EpochBinding],
        compatible: impl Fn(&Type, usize) -> Option<bool>,
    ) -> Option<CallTarget> {
        let catalog = self.catalog.as_ref()?;
        let identifier = reference.reference_name()?;
        if arguments.is_empty() && infinitive_stem(&identifier.name).is_some() {
            return None;
        }
        let mut target = None;
        for binding in bindings {
            let options = match &binding.binding {
                Binding::Functions(options) => options,
                Binding::Unknown => continue,
                Binding::Value(_) => return None,
            };
            if arguments.is_empty()
                && reference.annotation.case == Case::Instrumental
                && !options.iter().any(|&id| {
                    let option = catalog.definition(id);
                    option.domains.is_empty() && option.kind == DefinitionKind::Constructor
                })
            {
                return None;
            }
            let mut best = None;
            for &id in options {
                let option = catalog.definition(id);
                if option.domains.len() != arguments.len() {
                    continue;
                }
                let matches = option
                    .domains
                    .iter()
                    .map(|domain| {
                        (0..arguments.len())
                            .map(|index| compatible(domain, index))
                            .collect::<Option<Vec<_>>>()
                    })
                    .collect::<Option<Vec<_>>>()?;
                let Some((score, order)) = probe_argument_order(
                    &option.domains,
                    arguments,
                    |name| locals.contains_key(name),
                    option.kind == DefinitionKind::Constructor,
                    |domain, argument| matches[domain][argument],
                ) else {
                    continue;
                };
                if best
                    .as_ref()
                    .is_none_or(|(previous, _, _)| score < *previous)
                {
                    best = Some((score, id, order));
                }
                if score == 0 {
                    break;
                }
            }
            let (_, id, order) = best?;
            if target
                .as_ref()
                .is_some_and(|prior| *prior != (id, order.clone()))
            {
                return None;
            }
            target = Some((id, order));
        }
        let (id, order) = target?;
        let option = catalog.definition(id);
        Some(CallTarget::Definition {
            unit: id.unit,
            name: option.name.clone(),
            order: order.into_iter().map(Some).collect(),
        })
    }

    fn list_dispatch(
        &self,
        reference: &Expression,
        arguments: &[Expression],
        locals: &Locals,
        bindings: &[EpochBinding],
    ) -> Option<ListDispatch> {
        // Other argument shapes must stay fixed for both decisions. A list
        // declaration constrains its head only when the list is nonempty.
        let mut list = None;
        for (index, argument) in arguments.iter().enumerate() {
            let Some(ty) = self.parameter_type_of(argument, locals) else {
                continue;
            };
            if let Some(element) = primitive_list_element(ty) {
                if list.is_some() {
                    return None;
                }
                list = Some((index, element));
            }
        }
        let (list, element) = list?;
        let resolve = |empty: bool| {
            self.exact_target(reference, arguments, locals, bindings, |domain, index| {
                if index == list {
                    return list_matches(domain, (!empty).then_some(element));
                }
                let argument = &arguments[index];
                literal_matches(domain, argument).or_else(|| {
                    let input = self.parameter_type_of(argument, locals)?;
                    let TypeKind::Primitive(input) = input.kind else {
                        return None;
                    };
                    Some(primitive_matches(domain, input))
                })
            })
        };
        let empty = resolve(true)?;
        let nonempty = resolve(false)?;
        let (
            CallTarget::Definition {
                unit: empty_unit,
                order: empty_order,
                ..
            },
            CallTarget::Definition {
                unit: nonempty_unit,
                order: nonempty_order,
                ..
            },
        ) = (&empty, &nonempty)
        else {
            return None;
        };
        if empty_unit == nonempty_unit && empty_order == nonempty_order {
            return None;
        }
        let result_type = |unit: usize| match &self.units[unit].statement {
            Statement::Function {
                result: Some(ty), ..
            }
            | Statement::PrimitiveFunction { result: ty, .. } => Some(ty),
            _ => None,
        };
        same_type(result_type(*empty_unit)?, result_type(*nonempty_unit)?).then_some(ListDispatch {
            index: list,
            empty,
            nonempty,
        })
    }

    fn parameter_type_of(&self, expression: &Expression, locals: &Locals) -> Option<&Type> {
        let local = reference_names(expression)
            .iter()
            .find_map(|name| locals.get(name))?;
        self.parameter_types.get(local)
    }

    pub(super) fn definition(&mut self, id: usize) -> Result<String> {
        match &self.units[id].statement {
            Statement::Value { name, .. } => {
                let term = self.checked[id]
                    .ty
                    .as_ref()
                    .ok_or_else(|| unsupported(&name.identifier))?;
                let mut generics = Generics::new();
                let ty = self.ty(&term.surface_type(), &mut generics)?;
                if !generics.is_empty() {
                    return Err(unsupported(format!(
                        "polymorphic value {}",
                        name.identifier
                    )));
                }
                Ok(format!(
                    "\nstd::thread_local! {{ static VALUE_{id}: std::cell::OnceCell<{ty}> = const {{ std::cell::OnceCell::new() }}; }}\n"
                ))
            }
            Statement::Function {
                name,
                parameters,
                result,
                clauses,
                ..
            } => {
                let mut generics = Generics::new();
                let mut parameter_names = Vec::new();
                let mut parameter_types = Vec::new();
                let mut locals = Locals::new();
                for parameter in parameters {
                    let local = self.local();
                    parameter_types.push(self.ty(&parameter.ty, &mut generics)?);
                    self.parameter_types
                        .insert(local.clone(), parameter.ty.clone());
                    parameter_names.push(local.clone());
                    locals.insert(parameter.name.identifier.clone(), local);
                }
                let inferred;
                let result = if let Some(result) = result {
                    result
                } else {
                    let ty = self.checked[id]
                        .ty
                        .as_ref()
                        .ok_or_else(|| unsupported("an inferred return type"))?;
                    inferred = ty.surface_type();
                    &inferred
                };
                let result = self.ty(result, &mut generics)?;
                let tail = SelfTailCall {
                    unit: id,
                    parameters: &parameter_names,
                    emitted: Cell::new(false),
                };
                self.function_generics.clone_from(&generics);
                let body = self.branches(
                    clauses,
                    parameter_names.first().map(String::as_str),
                    &locals,
                    Some(&tail),
                )?;
                let generics = declare_generics(&generics);
                let mutable = if tail.emitted.get() { "mut " } else { "" };
                let args = std::iter::once("source_file: &str".to_owned())
                    .chain(
                        parameter_names
                            .iter()
                            .zip(parameter_types)
                            .map(|(name, ty)| format!("{mutable}{name}: {ty}")),
                    )
                    .collect::<Vec<_>>()
                    .join(", ");
                let body = if tail.emitted.get() {
                    format!("loop {{\nbreak {{\n{body}\n}};\n}}")
                } else {
                    body
                };
                Ok(format!(
                    "\n// Kip function {}\nfn {}{generics}({args}) -> {result} {{\n{body}\n}}\n",
                    name.identifier,
                    function_name(id, &name.identifier)
                ))
            }
            Statement::Type {
                name,
                parameters,
                constructors,
            } => {
                let mut generics = Generics::new();
                for parameter in parameters {
                    self.ty(parameter, &mut generics)?;
                }
                let mut variants = String::new();
                let mut key_arms = String::new();
                for (index, constructor) in constructors.iter().enumerate() {
                    let fields = constructor
                        .fields
                        .iter()
                        .map(|field| self.ty(field, &mut generics))
                        .collect::<Result<Vec<_>>>()?;
                    writeln!(variants, "V{index}({}),", fields.join(", ")).unwrap();
                    let bindings = (0..fields.len())
                        .map(|i| format!("field_{i}"))
                        .collect::<Vec<_>>();
                    let keys = bindings
                        .iter()
                        .map(|field| format!("{field}.kip_key()"))
                        .collect::<Vec<_>>();
                    writeln!(
                        key_arms,
                        "Self::V{index}({}) => primitive_support::constructor_key({:?}, [{}]),",
                        bindings
                            .iter()
                            .map(|name| format!("ref {name}"))
                            .collect::<Vec<_>>()
                            .join(", "),
                        constructor.name.identifier.to_string(),
                        keys.join(", ")
                    )
                    .unwrap();
                }
                let names = generic_names(&generics).join(", ");
                let arguments = if names.is_empty() {
                    String::new()
                } else {
                    writeln!(
                        variants,
                        "Marker(std::marker::PhantomData<fn() -> ({names},)>),"
                    )
                    .unwrap();
                    key_arms.push_str("Self::Marker(_) => unreachable!(),\n");
                    format!("<{names}>")
                };
                let generics = declare_generics(&generics);
                Ok(format!(
                    "\n// Kip type {}\nenum T{id}{generics} {{\n{variants}}}\n\
                     impl{generics} KipKey for T{id}{arguments} {{\nfn kip_key(&self) -> String {{\n\
                     match *self {{\n{key_arms}}}\n}}\n}}\n",
                    name.identifier
                ))
            }
            _ => Err(unsupported("a reachable definition")),
        }
    }

    pub(super) fn expression(
        &mut self,
        expression: &Expression,
        locals: &Locals,
    ) -> Result<String> {
        self.emit_expression(expression, locals, None)
    }

    fn emit_expression(
        &mut self,
        expression: &Expression,
        locals: &Locals,
        tail: Option<&SelfTailCall<'_>>,
    ) -> Result<String> {
        match &expression.kind {
            ExpressionKind::Literal(value) => Ok(literal(value)),
            ExpressionKind::List(items) => {
                let values = self.arguments(items, locals)?;
                Ok(format!("List::from_vec(vec![{}])", values.join(", ")))
            }
            ExpressionKind::Ascribe(_, value) => self.emit_expression(value, locals, tail),
            ExpressionKind::Reference { .. } => {
                self.call(expression, &[], locals, tail, expression.annotation.span)
            }
            ExpressionKind::Apply {
                function,
                arguments,
            } => {
                if matches!(function.kind, ExpressionKind::Reference { .. }) {
                    return self.call(
                        function,
                        arguments,
                        locals,
                        tail,
                        expression.annotation.span,
                    );
                }
                let function = self.expression(function, locals)?;
                let args = self.arguments(arguments, locals)?;
                Ok(self.invoke_callable(&function, &args))
            }
            ExpressionKind::Match { scrutinee, clauses } => {
                let value = self.expression(scrutinee, locals)?;
                let local = self.local();
                let branch = self.branches(clauses, Some(&local), locals, tail)?;
                Ok(format!("{{\nlet {local} = {value};\n{branch}\n}}"))
            }
            ExpressionKind::Sequence(first, second) => {
                let (value, frame, binding) =
                    if let ExpressionKind::Bind { name, value } = &first.kind {
                        let value = self.expression(value, locals)?;
                        let mut frame = locals.clone();
                        let binding = self.local();
                        frame.insert(name.identifier.clone(), binding.clone());
                        (value, Some(frame), binding)
                    } else {
                        (self.expression(first, locals)?, None, "_".to_owned())
                    };
                let next = self.emit_expression(second, frame.as_ref().unwrap_or(locals), tail)?;
                Ok(format!("{{\nlet {binding} = {value};\n{next}\n}}"))
            }
            ExpressionKind::Bind { .. } => Err(unsupported("a binding outside a sequence")),
        }
    }

    fn arguments(&mut self, arguments: &[Expression], locals: &Locals) -> Result<Vec<String>> {
        arguments
            .iter()
            .map(|arg| self.expression(arg, locals))
            .collect()
    }

    fn call(
        &mut self,
        reference: &Expression,
        arguments: &[Expression],
        locals: &Locals,
        tail: Option<&SelfTailCall<'_>>,
        span: Span,
    ) -> Result<String> {
        let selected = self
            .calls
            .get(&std::ptr::from_ref(reference).addr())
            .copied()
            .ok_or_else(|| {
                unsupported(format!(
                    "reference at byte {}",
                    reference.annotation.span.start
                ))
            })?;
        let bindings = if matches!(selected.target, CallTarget::Local(_)) {
            Vec::new()
        } else {
            self.global_bindings(reference)
        };
        let missing = bindings
            .iter()
            .filter(|range| range.binding == Binding::Unknown)
            .map(|range| format!("{}..={}", range.epochs.start, range.epochs.end - 1))
            .collect::<Vec<_>>();
        let unavailable = !missing.is_empty() && missing.len() == bindings.len();
        let missing = if missing.is_empty() {
            None
        } else {
            Some((
                missing.join(" | "),
                unknown_name(reference, reference.reference_name().unwrap()),
            ))
        };
        if unavailable {
            return Ok(missing.unwrap().1);
        }
        let values = self.arguments(arguments, locals)?;
        let result = if let Some(id) = known_value(&bindings) {
            self.value_reference(id, &values)
        } else if let Some(target) =
            self.exact_target(reference, arguments, locals, &bindings, |domain, index| {
                literal_matches(domain, &arguments[index])
            })
        {
            self.lower_call(&target, &selected.result, &values, locals, tail, span)?
        } else if let Some(dispatch) = self.list_dispatch(reference, arguments, locals, &bindings) {
            let mut block = String::from("{\n");
            let evaluated = values
                .iter()
                .map(|value| {
                    let local = self.local();
                    writeln!(block, "let {local} = {value};").unwrap();
                    local
                })
                .collect::<Vec<_>>();
            let mut empty_arguments = evaluated.clone();
            empty_arguments[dispatch.index] = "List::new()".into();
            let on_empty = self.lower_call(
                &dispatch.empty,
                &selected.result,
                &empty_arguments,
                locals,
                tail,
                span,
            )?;
            let on_nonempty = self.lower_call(
                &dispatch.nonempty,
                &selected.result,
                &evaluated,
                locals,
                tail,
                span,
            )?;
            let list = &evaluated[dispatch.index];
            writeln!(block, "if {list}.split_first().is_none() {{\n{on_empty}\n}} else {{\n{on_nonempty}\n}}\n}}").unwrap();
            block
        } else if let Some(variants) = self.equivalent_targets(&selected.target, &bindings) {
            if variants.iter().all(|(_, unit)| *unit == variants[0].1) {
                let target = retarget(&selected.target, variants[0].1);
                self.lower_call(&target, &selected.result, &values, locals, tail, span)?
            } else {
                let mut branch = String::from("match evaluation_epoch() {\n");
                for (epoch, unit) in variants {
                    let target = retarget(&selected.target, unit);
                    let call =
                        self.lower_call(&target, &selected.result, &values, locals, tail, span)?;
                    writeln!(branch, "{}..={} => {call},", epoch.start, epoch.end - 1).unwrap();
                }
                branch.push_str("_ => unreachable!(),\n}");
                branch
            }
        } else {
            self.lower_call(
                &selected.target,
                &selected.result,
                &values,
                locals,
                tail,
                span,
            )?
        };
        Ok(match missing {
            Some((epochs, error)) => format!(
                "{{\nif matches!(evaluation_epoch(), {epochs}) {{ {error}; }}\n{result}\n}}"
            ),
            None => result,
        })
    }

    fn equivalent_targets(
        &self,
        target: &CallTarget,
        bindings: &[EpochBinding],
    ) -> Option<Vec<(std::ops::Range<usize>, usize)>> {
        let catalog = self.catalog.as_ref()?;
        let CallTarget::Definition { unit, .. } = target else {
            return None;
        };
        if !matches!(self.units[*unit].statement, Statement::Function { .. }) {
            return None;
        }
        let expected = catalog.definition(DefinitionId {
            unit: *unit,
            constructor: None,
        });
        let mut variants = Vec::new();
        for range in bindings {
            let options = match &range.binding {
                Binding::Functions(options) => options,
                Binding::Unknown => continue,
                Binding::Value(_) => return None,
            };
            if !options
                .iter()
                .all(|&id| signatures_agree(expected, catalog.definition(id)))
            {
                return None;
            }
            variants.push((range.epochs.clone(), options.first()?.unit));
        }
        (!variants.is_empty()).then_some(variants)
    }

    fn lower_call(
        &mut self,
        target: &CallTarget,
        result: &Term,
        values: &[String],
        locals: &Locals,
        tail: Option<&SelfTailCall<'_>>,
        span: Span,
    ) -> Result<String> {
        match target {
            CallTarget::Local(name) => {
                let local = locals
                    .get(name)
                    .ok_or_else(|| unsupported(format!("local {name}")))?;
                Ok(self.invoke_callable(&format!("{local}.clone()"), values))
            }
            CallTarget::Value(name) => {
                let id = *self.values.get(name).ok_or_else(|| unsupported(name))?;
                Ok(self.value_reference(id, values))
            }
            CallTarget::Definition { unit, name, order } => {
                let names: Vec<_> = values.iter().map(|_| self.local()).collect();
                let last_unbound = order.iter().rposition(Option::is_none);
                let partial = last_unbound.is_some();
                let mut unbound = Vec::new();
                let arranged: Vec<_> = order
                    .iter()
                    .enumerate()
                    .map(|(position, slot)| {
                        if let Some(index) = slot {
                            let argument = &names[*index];
                            if partial {
                                format!("{argument}.clone()")
                            } else {
                                argument.clone()
                            }
                        } else {
                            let parameter = self.local();
                            unbound.push(parameter.clone());
                            if Some(position) == last_unbound {
                                parameter
                            } else {
                                format!("{parameter}.clone()")
                            }
                        }
                    })
                    .collect();
                let call = if let Some(tail) = tail.filter(|tail| tail.unit == *unit && !partial) {
                    tail.emitted.set(true);
                    if arranged.is_empty() {
                        "continue;".to_owned()
                    } else {
                        format!(
                            "({},) = ({},);\ncontinue;",
                            tail.parameters.join(", "),
                            arranged.join(", ")
                        )
                    }
                } else {
                    let call = self.apply(*unit, name, &arranged, result, span)?;
                    self.curry(call, &names, &unbound, result, name)?
                };
                if values.is_empty() {
                    return Ok(call);
                }
                let mut block = String::from("{\n");
                for (name, value) in names.iter().zip(values) {
                    writeln!(block, "let {name} = {value};").unwrap();
                }
                writeln!(block, "{call}\n}}").unwrap();
                Ok(block)
            }
        }
    }

    fn value_reference(&mut self, id: usize, args: &[String]) -> String {
        let value = if let Some(empty) = self.generalized_empty(id) {
            empty.to_owned()
        } else {
            self.pending.insert(id);
            format!("VALUE_{id}.with(|cell| cell.get().unwrap().clone())")
        };
        self.invoke_callable(&value, args)
    }

    fn invoke_callable(&mut self, function: &str, arguments: &[String]) -> String {
        if arguments.is_empty() {
            return function.to_owned();
        }
        let value = self.local();
        let mut block = format!("{{\nlet {value} = {function};\n");
        let arguments = arguments
            .iter()
            .map(|argument| {
                let name = self.local();
                writeln!(block, "let {name} = {argument};").unwrap();
                name
            })
            .collect::<Vec<_>>();
        let applied = arguments.iter().fold(value, |function, argument| {
            format!("({function}).invoke(source_file, {argument})")
        });
        writeln!(block, "{applied}\n}}").unwrap();
        block
    }

    fn curry(
        &mut self,
        mut body: String,
        supplied: &[String],
        unbound: &[String],
        term: &Term,
        function: &Identifier,
    ) -> Result<String> {
        let mut result = term;
        let mut domains = Vec::with_capacity(unbound.len());
        for _ in unbound {
            let Term::Arrow(domain, image) = result else {
                return Err(unsupported("the type of a partial application"));
            };
            let mut generics = self.function_generics.clone();
            let domain = self.ty(&domain.surface_type(), &mut generics)?;
            domains.push(if generics.len() == self.function_generics.len() {
                domain
            } else {
                "_".into()
            });
            result = image;
        }
        let function = function.to_string();
        for (index, (name, domain)) in unbound.iter().zip(domains).enumerate().rev() {
            let captures: String = if index == 0 {
                String::new()
            } else {
                supplied
                    .iter()
                    .chain(&unbound[..index])
                    .map(|name| format!("let {name} = {name}.clone();\n"))
                    .collect()
            };
            body = format!(
                "{{\n{captures}Callable::new({function:?}, move |source_file: &str, {name}: {domain}| {{\n{body}\n}})\n}}"
            );
        }
        Ok(body)
    }

    fn apply(
        &mut self,
        unit: usize,
        name: &Identifier,
        args: &[String],
        result: &Term,
        span: Span,
    ) -> Result<String> {
        match &self.units[unit].statement {
            Statement::Type { name: owner, .. } => {
                if self.units[unit].path.starts_with(BUILTIN_ROOT)
                    && let Some(constructor) = builtin_constructor(&owner.identifier, name, args)
                {
                    return Ok(constructor);
                }
                let &(id, variant) = self
                    .constructors
                    .get(name)
                    .ok_or_else(|| unsupported(name))?;
                if id != unit {
                    return Err(unsupported(format!("ambiguous constructor {name}")));
                }
                self.pending.insert(unit);
                Ok(format!("Rc::new(T{unit}::V{variant}({}))", args.join(", ")))
            }
            Statement::PrimitiveFunction { parameters, .. } => {
                self.uses_letter_ranges |=
                    matches!(name.name.as_ref(), "harflik" | "harf-rakamlık");
                super::primitive::primitive(name, args, parameters, result, span.start)
            }
            Statement::Function { .. } => {
                if self.units[unit].path.strip_prefix(BUILTIN_ROOT).ok()
                    == Some(Path::new("temel/liste.kip"))
                    && let Some(call) = list_operation(name, args)
                {
                    return Ok(call);
                }
                self.pending.insert(unit);
                let args = std::iter::once("source_file")
                    .chain(args.iter().map(String::as_str))
                    .collect::<Vec<_>>()
                    .join(", ");
                Ok(format!("{}({args})", function_name(unit, name)))
            }
            _ => Err(unsupported(name)),
        }
    }

    fn branches(
        &mut self,
        clauses: &[Clause],
        subject: Option<&str>,
        locals: &Locals,
        tail: Option<&SelfTailCall<'_>>,
    ) -> Result<String> {
        if let [clause] = clauses
            && matches!(clause.pattern.kind, PatternKind::Wildcard)
        {
            return self.emit_expression(&clause.body, locals, tail);
        }
        let mut out = String::new();
        let subject = subject.ok_or_else(|| unsupported("a clause without a subject"))?;
        let borrowed = self.local();
        writeln!(out, "let {borrowed} = &{subject};").unwrap();
        for clause in clauses {
            let mut frame = locals.clone();
            let mut checks = Vec::new();
            let mut bindings = String::new();
            self.pattern(
                &clause.pattern,
                &borrowed,
                &mut frame,
                &mut checks,
                &mut bindings,
            )?;
            let body = self.emit_expression(&clause.body, &frame, tail)?;
            if checks.is_empty() {
                writeln!(out, "{{\n{bindings}{body}\n}}").unwrap();
                return Ok(out);
            }
            writeln!(
                out,
                "if {} {{\n{bindings}{body}\n}} else",
                checks.join("\n    && ")
            )
            .unwrap();
        }
        out.push_str("{ unreachable!(\"Kip match considered exhaustive\") }");
        Ok(out)
    }

    fn pattern(
        &mut self,
        pattern: &Pattern,
        subject: &str,
        locals: &mut Locals,
        tests: &mut Vec<String>,
        bindings: &mut String,
    ) -> Result<()> {
        match &pattern.kind {
            PatternKind::Wildcard => (),
            PatternKind::Variable(name) => {
                let local = self.local();
                writeln!(bindings, "let {local} = (*{subject}).clone();").unwrap();
                locals.insert(name.clone(), local);
            }
            PatternKind::Literal(value) => tests.push(format!("*{subject} == {}", literal(value))),
            PatternKind::List(patterns) => {
                let mut tail = subject.to_owned();
                for item in patterns {
                    let head = self.local();
                    let next = self.local();
                    tests.push(format!("let Some(({head}, {next})) = {tail}.split_first()"));
                    self.pattern(item, &head, locals, tests, bindings)?;
                    tail = next;
                }
                tests.push(format!("{tail}.split_first().is_none()"));
            }
            PatternKind::Constructor(name, children) => {
                let &(unit, variant) = self
                    .constructors
                    .get(name)
                    .ok_or_else(|| unsupported(name))?;
                let variables: Vec<_> = children.iter().map(|_| self.local()).collect();
                let Statement::Type {
                    name: owner,
                    constructors,
                    ..
                } = &self.units[unit].statement
                else {
                    unreachable!()
                };
                let expected: Vec<_> = constructors[variant]
                    .fields
                    .iter()
                    .map(|field| field.annotation.case)
                    .collect();
                let actual: Vec<_> = children.iter().map(|child| child.annotation.case).collect();
                let ordered = argument_order(&expected, &actual)
                    .unwrap_or_else(|| (0..children.len()).collect());
                let fields: Vec<_> = ordered
                    .iter()
                    .map(|&index| variables[index].as_str())
                    .collect();
                if self.units[unit].path.starts_with(BUILTIN_ROOT)
                    && let Some(test) = builtin_pattern(&owner.identifier, name, subject, &fields)
                {
                    tests.push(test);
                } else {
                    self.pending.insert(unit);
                    let fields = fields.join(", ");
                    tests.push(format!(
                        "let T{unit}::V{variant}({fields}) = {subject}.as_ref()"
                    ));
                }
                for (child, variable) in children.iter().zip(&variables) {
                    self.pattern(child, variable, locals, tests, bindings)?;
                }
            }
        }
        Ok(())
    }

    fn ty(&mut self, ty: &Type, generics: &mut Generics) -> Result<String> {
        match &ty.kind {
            TypeKind::Primitive(kind) => Ok(match kind {
                PrimitiveType::Integer => "Integer",
                PrimitiveType::Float => "f64",
                PrimitiveType::String => "Rc<str>",
                PrimitiveType::Character => "char",
            }
            .to_owned()),
            TypeKind::Variable(name) | TypeKind::Rigid(name) => {
                let next = generics.len();
                Ok(generics
                    .entry(name.clone())
                    .or_insert_with(|| format!("A{next}"))
                    .clone())
            }
            TypeKind::Named(name) => self.named_type(name, &[]),
            TypeKind::Application(head, items) => {
                let TypeKind::Named(name) = &head.kind else {
                    return Err(unsupported("a higher-kinded type"));
                };
                let items = items
                    .iter()
                    .map(|item| self.ty(item, generics))
                    .collect::<Result<Vec<_>>>()?;
                self.named_type(name, &items)
            }
            TypeKind::Function(domain, result) => {
                let domain = self.ty(domain, generics)?;
                let result = self.ty(result, generics)?;
                Ok(format!("Callable<{domain}, {result}>"))
            }
        }
    }

    fn named_type(&mut self, name: &Identifier, items: &[String]) -> Result<String> {
        let id = *self
            .types
            .get(name)
            .ok_or_else(|| unsupported(format!("type {name}")))?;
        if self.units[id].path.starts_with(BUILTIN_ROOT) {
            match (name.name.as_ref(), items) {
                ("doğruluk", []) => return Ok("bool".into()),
                ("bitim", []) => return Ok("()".into()),
                ("olasılık", [item]) => return Ok(format!("Option<{item}>")),
                ("liste", [item]) => return Ok(format!("List<{item}>")),
                ("çift", [left, right]) => return Ok(format!("({left}, {right})")),
                ("küme", [element]) => return Ok(format!("Set<{element}>")),
                ("sözlük", [key, value]) => return Ok(format!("Dictionary<{key}, {value}>")),
                _ => {}
            }
        }
        self.pending.insert(id);
        if items.is_empty() {
            Ok(format!("Rc<T{id}>"))
        } else {
            Ok(format!("Rc<T{id}<{}>>", items.join(", ")))
        }
    }

    fn local(&mut self) -> String {
        let id = self.next_local;
        self.next_local += 1;
        format!("v{id}")
    }
}

// Lower the bundled definitions to equivalent iterations over typed lists.
fn list_operation(name: &Identifier, args: &[String]) -> Option<String> {
    match (name.qualifiers.as_slice(), name.name.as_ref(), args) {
        ([], "birleşim", [left, right]) => Some(format!("{left}.append(&{right})")),
        ([], "ters", [list]) => Some(format!("{list}.reversed()")),
        ([], "filtre", [list, predicate]) => Some(format!(
            "{list}.filter(|item| {predicate}.invoke(source_file, (*item).clone()))"
        )),
        ([], "herhangi", [list, predicate]) => Some(format!(
            "{list}.any(|item| {predicate}.invoke(source_file, (*item).clone()))"
        )),
        _ => None,
    }
}

fn unknown_name(reference: &Expression, identifier: &Identifier) -> String {
    format!(
        "fail_unknown({}, {:?})",
        reference.annotation.span.start,
        identifier.to_string(),
    )
}

fn known_value(bindings: &[EpochBinding]) -> Option<usize> {
    let mut alternatives = bindings
        .iter()
        .filter(|range| range.binding != Binding::Unknown);
    let Binding::Value(id) = alternatives.next()?.binding else {
        return None;
    };
    alternatives
        .all(|range| range.binding == Binding::Value(id))
        .then_some(id)
}

fn signatures_agree(left: &Definition<'_>, right: &Definition<'_>) -> bool {
    left.name == right.name
        && left.kind == right.kind
        && left.effect == right.effect
        && left.domains.len() == right.domains.len()
        && left
            .domains
            .iter()
            .zip(&right.domains)
            .all(|(left, right)| same_type(left, right))
        && match (left.result, right.result) {
            (Some(left), Some(right)) => same_type(left, right),
            (None, None) => true,
            _ => false,
        }
}

fn same_type(left: &Type, right: &Type) -> bool {
    left.annotation.case == right.annotation.case
        && match (&left.kind, &right.kind) {
            (TypeKind::Application(left, a), TypeKind::Application(right, b)) => {
                same_type(left, right)
                    && a.len() == b.len()
                    && a.iter().zip(b).all(|(a, b)| same_type(a, b))
            }
            (TypeKind::Function(a, b), TypeKind::Function(c, d)) => {
                same_type(a, c) && same_type(b, d)
            }
            (a, b) => a == b,
        }
}

fn retarget(target: &CallTarget, unit: usize) -> CallTarget {
    let CallTarget::Definition { name, order, .. } = target else {
        unreachable!("only a definition can be retargeted")
    };
    CallTarget::Definition {
        unit,
        name: name.clone(),
        order: order.clone(),
    }
}

fn primitive_list_element(ty: &Type) -> Option<PrimitiveType> {
    let TypeKind::Application(head, items) = &ty.kind else {
        return None;
    };
    let [element] = items.as_slice() else {
        return None;
    };
    if !matches!(&head.kind, TypeKind::Named(name) if name.qualifiers.is_empty() && name.name.as_ref() == "liste")
    {
        return None;
    }
    match element.kind {
        TypeKind::Primitive(primitive) => Some(primitive),
        _ => None,
    }
}

fn primitive_matches(ty: &Type, input: PrimitiveType) -> bool {
    match ty.kind {
        TypeKind::Primitive(expected) => expected == input,
        TypeKind::Variable(_) | TypeKind::Rigid(_) => true,
        _ => false,
    }
}

fn list_matches(ty: &Type, element: Option<PrimitiveType>) -> Option<bool> {
    let list = Identifier::simple("liste");
    match &ty.kind {
        TypeKind::Variable(_) | TypeKind::Rigid(_) => Some(true),
        TypeKind::Named(name) => Some(name.matches(&list)),
        TypeKind::Application(head, fields) => {
            if !matches!(&head.kind, TypeKind::Named(name) if name.matches(&list)) {
                return Some(false);
            }
            Some(match (fields.as_slice(), element) {
                ([ty], Some(element)) => primitive_matches(ty, element),
                _ => true,
            })
        }
        _ => Some(false),
    }
}

// These shapes are a property of the expression itself. A checker-selected
// result cannot establish a shape when another overload may run.
fn literal_matches(ty: &Type, expression: &Expression) -> Option<bool> {
    if matches!(ty.kind, TypeKind::Rigid(_) | TypeKind::Variable(_)) {
        return Some(true);
    }
    match &expression.kind {
        ExpressionKind::Ascribe(_, value) => literal_matches(ty, value),
        ExpressionKind::Literal(value) => Some(primitive_matches(ty, value.primitive_type())),
        ExpressionKind::List(items) => match &ty.kind {
            TypeKind::Named(name) => Some(name.matches(&Identifier::simple("liste"))),
            TypeKind::Application(head, fields) => {
                if !matches!(&head.kind, TypeKind::Named(name) if name.matches(&Identifier::simple("liste")))
                {
                    return Some(false);
                }
                match (fields.as_slice(), items.first()) {
                    ([element], Some(value)) => literal_matches(element, value),
                    _ => Some(true),
                }
            }
            _ => Some(false),
        },
        _ => None,
    }
}

fn declare_generics(generics: &Generics) -> String {
    if generics.is_empty() {
        return String::new();
    }
    let parameters = generic_names(generics)
        .into_iter()
        .map(|name| format!("{name}: Clone + KipKey + 'static"))
        .collect::<Vec<_>>();
    format!("<{}>", parameters.join(", "))
}

fn generic_names(generics: &Generics) -> Vec<&str> {
    let mut names: Vec<_> = generics.values().map(String::as_str).collect();
    names.sort_unstable_by_key(|name| (name.len(), *name));
    names
}

pub(super) fn function_name(unit: usize, name: &Identifier) -> String {
    let spelling: String = name
        .to_string()
        .chars()
        .map(|ch| match ch {
            ch if ch.is_ascii_alphanumeric() => ch,
            'ç' => 'c',
            'ğ' => 'g',
            'ı' => 'i',
            'ö' => 'o',
            'ş' => 's',
            'ü' => 'u',
            _ => '_',
        })
        .collect();
    format!("k_{spelling}_{unit}")
}

fn literal(literal: &Literal) -> String {
    match literal {
        Literal::Integer(n) => n.to_string().parse::<i64>().map_or_else(
            |_| format!("Integer::parse({:?}).unwrap()", n.to_string()),
            |n| format!("Integer::from({n}i64)"),
        ),
        Literal::String(s) => format!("Rc::<str>::from({s:?})"),
        Literal::Character(ch) => format!("{ch:?}"),
        Literal::Float(f) => format!("f64::from_bits({})", f.to_bits()),
    }
}

fn builtin_constructor(owner: &Identifier, name: &Identifier, args: &[String]) -> Option<String> {
    match (owner.name.as_ref(), name.name.as_ref(), args) {
        ("doğruluk", "doğru", []) => Some("true".into()),
        ("doğruluk", "yanlış", []) => Some("false".into()),
        ("bitim", "bitimlik", []) => Some("()".into()),
        ("olasılık", "yokluk", []) => Some("None".into()),
        ("olasılık", "varlığı", [value]) => Some(format!("Some({value})")),
        ("liste", "boş", []) => Some("List::new()".into()),
        ("liste", "eki", [head, tail]) => Some(format!("List::cons({head}, {tail})")),
        ("çift", "ikilisi", [left, right]) => Some(format!("({left}, {right})")),
        _ => None,
    }
}

fn builtin_pattern(
    owner: &Identifier,
    name: &Identifier,
    subject: &str,
    fields: &[&str],
) -> Option<String> {
    match (owner.name.as_ref(), name.name.as_ref(), fields) {
        ("doğruluk", "doğru", []) => Some(format!("*{subject}")),
        ("doğruluk", "yanlış", []) => Some(format!("!*{subject}")),
        ("bitim", "bitimlik", []) => Some("true".into()),
        ("olasılık", "yokluk", []) => Some(format!("{subject}.is_none()")),
        ("olasılık", "varlığı", [value]) => Some(format!("let Some({value}) = {subject}")),
        ("liste", "boş", []) => Some(format!("{subject}.split_first().is_none()")),
        ("liste", "eki", [head, tail]) => Some(format!(
            "let Some(({head}, {tail})) = {subject}.split_first()"
        )),
        ("çift", "ikilisi", [left, right]) => Some(format!("let ({left}, {right}) = {subject}")),
        _ => None,
    }
}
