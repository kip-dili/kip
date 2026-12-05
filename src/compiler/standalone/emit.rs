use std::cell::Cell;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::fmt::Write as _;
use std::path::Path;

use crate::ast::{
    Case, Clause, Expression, ExpressionKind, Identifier, Literal, Pattern, PatternKind,
    PrimitiveType, Statement, Type, TypeKind, argument_order,
};
use crate::engine::BUILTIN_ROOT;
use crate::names::{infinitive_stem, reference_names};
use crate::runtime::ArgumentSyntax;
use crate::source::Span;
use crate::typecheck::{CallTarget, Term};

use super::decision::{self, Compatibility, Dag, Node};
use super::dispatch::{Binding, Definition, DefinitionId, DefinitionKind, EpochBinding};
use super::families::{CapturedFamily, scalar_plan};
use super::invocation::{Leaf, plan_known};
use super::scalar_joins::{ScalarJoin, forwarding_call};
use super::shapes::{Atom, Shape};
use super::{Emitter, Result, unsupported};

type Locals = HashMap<Identifier, String>;
type Generics = BTreeMap<Identifier, String>;

struct SelfTailCall<'a> {
    unit: usize,
    parameters: &'a [String],
    group: &'a [usize],
    family_join: bool,
    emitted: Cell<bool>,
}

enum CallableLayout {
    Captured(usize),
    Join { unit: usize, families: Vec<usize> },
}

pub(super) struct TailArm {
    value_names: Vec<String>,
    parameter_types: Vec<String>,
    return_type: String,
    body: String,
}

struct ListDispatch {
    decision: Dag,
    element_types: Vec<Option<PrimitiveType>>,
    name: String,
}

#[derive(Clone, Copy)]
pub(super) enum JoinLayout {
    Scalar(usize),
    Nominal(usize),
}

impl JoinLayout {
    fn rust_name(self) -> String {
        match self {
            Self::Scalar(id) => format!("ScalarJoin{id}"),
            Self::Nominal(id) => format!("NominalJoin{id}"),
        }
    }
}

struct JoinedDispatch {
    operands: Vec<(usize, JoinLayout)>,
    variants: Vec<(Vec<String>, JoinedOutcome)>,
}

enum JoinedOutcome {
    Call(CallTarget),
    NoMatch(String),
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

    pub(super) fn discarded_capture(&self, expression: &Expression) -> bool {
        if let ExpressionKind::Ascribe(_, value) = &expression.kind {
            return self.discarded_capture(value);
        }
        let Some(name) = expression.reference_name() else {
            return false;
        };
        let Some(catalog) = &self.catalog else {
            return false;
        };
        let Binding::Functions(options) = catalog.resolve(expression, self.scope, None) else {
            return false;
        };
        infinitive_stem(&name.name).is_some()
            || !options.into_iter().any(|id| {
                let option = catalog.definition(id);
                option.domains.is_empty()
                    && (expression.annotation.case != Case::Instrumental
                        || option.kind == DefinitionKind::Constructor)
            })
    }

    fn generalized_empty(&self, id: usize) -> Option<&'static str> {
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

    pub(super) fn generalized_value(&self, id: usize) -> bool {
        let Some(term) = self.checked[id].ty.as_ref() else {
            return false;
        };
        if !generalized(term) {
            return false;
        }
        if self.generalized_empty(id).is_some() {
            return true;
        }
        let Statement::Value { value, .. } = &self.units[id].statement else {
            return false;
        };
        let Some(identifier) = value.reference_name() else {
            return false;
        };
        let Some(catalog) = &self.catalog else {
            return false;
        };
        match catalog.resolve(value, id, None) {
            Binding::Value(_) => true,
            Binding::Functions(ids) => {
                let [id] = ids.as_slice() else { return false };
                let definition = catalog.definition(*id);
                // Capturing a single known function has no effect. The
                // resulting typed closure calls it only when applied.
                if !definition.domains.is_empty() || infinitive_stem(&identifier.name).is_some() {
                    return true;
                }
                definition.kind == DefinitionKind::Constructor
            }
            Binding::Unknown => false,
        }
    }

    fn global_bindings(&self, reference: &Expression) -> Vec<EpochBinding> {
        self.global_bindings_at(reference, self.scope)
    }

    fn global_bindings_at(&self, reference: &Expression, scope: usize) -> Vec<EpochBinding> {
        let Some(catalog) = &self.catalog else {
            return Vec::new();
        };
        if !matches!(self.units[scope].statement, Statement::Function { .. }) {
            return vec![EpochBinding {
                epochs: scope..scope + 1,
                binding: catalog.resolve(reference, scope, None),
            }];
        }
        let active = DefinitionId {
            unit: scope,
            constructor: None,
        };
        catalog
            .epoch_ranges(reference, Some(active))
            .into_iter()
            .filter_map(|mut range| {
                range.epochs.start = range.epochs.start.max(scope + 1);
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
        let syntax = arguments
            .iter()
            .map(|argument| {
                ArgumentSyntax::from_expression(argument, |name| locals.contains_key(name))
            })
            .collect::<Vec<_>>();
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
            let exact = options
                .iter()
                .copied()
                .filter(|&id| catalog.definition(id).domains.len() == arguments.len())
                .collect::<Vec<_>>();
            let Leaf::Direct { id, order } =
                plan_known(catalog, &exact, &syntax, |id, domain, arg| {
                    compatible(catalog.definition(id).domains[domain], arg)
                })?
            else {
                return None;
            };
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
        arguments: &[Expression],
        locals: &Locals,
        bindings: &[EpochBinding],
    ) -> Option<ListDispatch> {
        let catalog = self.catalog.as_ref()?;
        let mut candidates = None;
        for binding in bindings {
            let options = match &binding.binding {
                Binding::Functions(options) => options,
                Binding::Unknown => continue,
                Binding::Value(_) => return None,
            };
            if candidates.is_some_and(|prior| prior != options) {
                return None;
            }
            candidates = Some(options);
        }
        let candidates = candidates?;
        let elements = arguments
            .iter()
            .map(|argument| primitive_list_element(self.parameter_type_of(argument, locals)?))
            .collect::<Vec<_>>();
        if elements.iter().all(Option::is_none) {
            return None;
        }
        let shapes: Vec<_> = arguments
            .iter()
            .map(|arg| self.observed_shape(arg, locals))
            .collect();
        let syntax: Vec<_> = arguments
            .iter()
            .map(|arg| ArgumentSyntax::from_expression(arg, |name| locals.contains_key(name)))
            .collect();
        let matrix = candidates
            .iter()
            .map(|&id| {
                let definition = catalog.definition(id);
                if definition.domains.len() < arguments.len() {
                    return Some(Vec::new());
                }
                definition
                    .domains
                    .iter()
                    .map(|domain| {
                        shapes
                            .iter()
                            .zip(&elements)
                            .enumerate()
                            .map(|(index, (shape, element))| {
                                if let Some(element) = element {
                                    let empty =
                                        Shape::list(None).compatibility(domain).as_bool()?;
                                    let nonempty = Shape::list(Some((*element).into()))
                                        .compatibility(domain)
                                        .as_bool()?;
                                    if empty == nonempty {
                                        Some(Compatibility::Known(empty))
                                    } else {
                                        empty.then_some(Compatibility::Observation(index))
                                    }
                                } else {
                                    shape
                                        .compatibility(domain)
                                        .as_bool()
                                        .map(Compatibility::Known)
                                }
                            })
                            .collect::<Option<Vec<_>>>()
                    })
                    .collect::<Option<Vec<_>>>()
            })
            .collect::<Option<Vec<_>>>()?;
        let decision = decision::build(catalog, candidates, &syntax, &matrix).ok()?;
        let mut result = None;
        for node in &decision.nodes {
            match node {
                Node::Leaf(Leaf::Direct { id, .. }) => {
                    let result_type = catalog.definition(*id).result?;
                    if result.is_some_and(|previous| !same_type(previous, result_type)) {
                        return None;
                    }
                    result = Some(result_type);
                }
                Node::Leaf(Leaf::Partial { .. }) => return None,
                _ => {}
            }
        }
        result?;
        Some(ListDispatch {
            decision,
            element_types: elements,
            name: catalog.definition(*candidates.first()?).name.to_string(),
        })
    }

    fn parameter_type_of(&self, expression: &Expression, locals: &Locals) -> Option<&Type> {
        let local = reference_names(expression)
            .iter()
            .find_map(|name| locals.get(name))?;
        self.parameter_types.get(local)
    }

    fn emit_list_dispatch(
        &mut self,
        dispatch: &ListDispatch,
        node: usize,
        values: &[String],
        result: &Term,
        tail: Option<&SelfTailCall<'_>>,
        span: Span,
    ) -> Result<String> {
        match &dispatch.decision.nodes[node] {
            Node::Leaf(Leaf::Direct { id, order }) => {
                let catalog = self
                    .catalog
                    .as_ref()
                    .expect("list dispatch uses the catalog");
                let definition = catalog.definition(*id);
                let mut arguments = values.to_vec();
                for (slot, &argument) in order.iter().enumerate() {
                    if let Some(actual) = dispatch.element_types[argument]
                        && let Some(expected) = primitive_list_element(definition.domains[slot])
                        && expected != actual
                    {
                        // The selector can only match this element type when
                        // the list is empty. The Rust specialization needs
                        // the same empty list at its own element type.
                        arguments[argument] = "List::new()".into();
                    }
                }
                let target = CallTarget::Definition {
                    unit: id.unit,
                    name: definition.name.clone(),
                    order: order.iter().copied().map(Some).collect(),
                };
                self.lower_call(&target, result, &arguments, &Locals::new(), tail, span)
            }
            Node::Leaf(Leaf::NoMatch) => Ok(format!(
                "fail_no_matching_function({}, {:?})",
                span.start, dispatch.name,
            )),
            Node::Leaf(Leaf::Partial { .. }) => {
                unreachable!("the list dispatcher has exact leaves")
            }
            Node::Test {
                observation,
                if_false,
                if_true,
            } => {
                let if_true =
                    self.emit_list_dispatch(dispatch, *if_true, values, result, tail, span)?;
                let if_false =
                    self.emit_list_dispatch(dispatch, *if_false, values, result, tail, span)?;
                Ok(format!(
                    "if {}.split_first().is_none() {{\n{if_true}\n}} else {{\n{if_false}\n}}",
                    values[*observation],
                ))
            }
        }
    }

    pub(super) fn observed_shape(&self, expression: &Expression, locals: &Locals) -> Shape {
        match &expression.kind {
            ExpressionKind::Ascribe(_, value) => return self.observed_shape(value, locals),
            ExpressionKind::List(items) => {
                return Shape::list(items.first().map(|head| self.observed_shape(head, locals)));
            }
            _ => {}
        }
        if let Some(ty) = self.parameter_type_of(expression, locals)
            && let TypeKind::Primitive(kind) = ty.kind
        {
            return kind.into();
        }

        let reference = match &expression.kind {
            ExpressionKind::Reference { .. } => Some((expression, &[][..])),
            ExpressionKind::Apply {
                function,
                arguments,
            } if function.reference_name().is_some() => {
                Some((function.as_ref(), arguments.as_slice()))
            }
            _ => None,
        };
        let Some((callee, arguments)) = reference else {
            return Shape::from_expression(expression);
        };
        if reference_names(callee)
            .iter()
            .any(|name| locals.contains_key(name))
        {
            return Shape::UNKNOWN;
        }
        let bindings = self.global_bindings(callee);
        if let Some(id) = known_value(&bindings) {
            if arguments.is_empty() {
                if self.captured_families.contains_key(&id) {
                    return Atom::Callable.into();
                }
                return self
                    .value_shapes
                    .get(&id)
                    .cloned()
                    .unwrap_or(Shape::UNKNOWN);
            }
            return Shape::UNKNOWN;
        }
        let shapes: Vec<_> = arguments
            .iter()
            .map(|arg| self.observed_shape(arg, locals))
            .collect();
        let Some(CallTarget::Definition { unit, name, order }) =
            self.exact_target(callee, arguments, locals, &bindings, |domain, index| {
                shapes[index].compatibility(domain).as_bool()
            })
        else {
            return Shape::UNKNOWN;
        };
        self.definition_shape(unit, name, order, &shapes)
    }

    fn definition_shape(
        &self,
        unit: usize,
        name: Identifier,
        order: Vec<Option<usize>>,
        arguments: &[Shape],
    ) -> Shape {
        let source = self.units[unit];
        if let Some(layout) = self.function_join(unit) {
            return Shape::union(
                self.join_variants(layout)
                    .into_iter()
                    .map(|(_, shape)| shape),
            );
        }
        if let Some(kind) = verified_scalar_result(&source.statement) {
            return kind.into();
        }
        match &source.statement {
            Statement::Type { name: owner, .. } => Atom::Constructor {
                name,
                owner: owner.identifier.clone(),
                fields: order
                    .into_iter()
                    .flatten()
                    .map(|index| arguments[index].clone())
                    .collect(),
            }
            .into(),
            Statement::PrimitiveFunction { result, .. }
                if source.path.starts_with(BUILTIN_ROOT) =>
            {
                match &result.kind {
                    TypeKind::Primitive(kind) => (*kind).into(),
                    TypeKind::Application(head, _) => match &head.kind {
                        TypeKind::Named(name)
                            if name.qualifiers.is_empty() && name.name.as_ref() == "küme" =>
                        {
                            Atom::Set.into()
                        }
                        TypeKind::Named(name)
                            if name.qualifiers.is_empty() && name.name.as_ref() == "sözlük" =>
                        {
                            Atom::Dictionary.into()
                        }
                        _ => Shape::UNKNOWN,
                    },
                    _ => Shape::UNKNOWN,
                }
            }
            _ => Shape::UNKNOWN,
        }
    }

    fn observed_scalar(&self, expression: &Expression, locals: &Locals) -> Option<PrimitiveType> {
        let shape = self.observed_shape(expression, locals);
        let [Atom::Primitive(kind)] = shape.alternatives()? else {
            return None;
        };
        Some(*kind)
    }

    fn argument_matches(
        &self,
        domain: &Type,
        expression: &Expression,
        locals: &Locals,
    ) -> Option<bool> {
        self.observed_shape(expression, locals)
            .compatibility(domain)
            .as_bool()
    }

    pub(super) fn join_layout_of(
        &self,
        expression: &Expression,
        locals: &Locals,
    ) -> Option<JoinLayout> {
        let expression = without_ascription(expression);
        let (callee, arguments) = if expression.reference_name().is_some() {
            (expression, &[][..])
        } else {
            forwarding_call(expression)?
        };
        if reference_names(callee)
            .iter()
            .any(|name| locals.contains_key(name))
        {
            return None;
        }
        let bindings = self.global_bindings(callee);
        if arguments.is_empty()
            && let Some(id) = known_value(&bindings)
        {
            return self.value_joins.get(&id).copied();
        }
        let shapes: Vec<_> = arguments
            .iter()
            .map(|arg| self.observed_shape(arg, locals))
            .collect();
        let CallTarget::Definition { unit, .. } =
            self.exact_target(callee, arguments, locals, &bindings, |domain, index| {
                shapes[index].compatibility(domain).as_bool()
            })?
        else {
            return None;
        };
        self.function_join(unit)
    }

    fn function_join(&self, unit: usize) -> Option<JoinLayout> {
        if self.scalar_joins.contains_key(&unit) {
            Some(JoinLayout::Scalar(unit))
        } else if self.nominal_joins.contains_key(&unit) {
            Some(JoinLayout::Nominal(unit))
        } else {
            None
        }
    }

    fn join_variants(&self, layout: JoinLayout) -> Vec<(String, Shape)> {
        match layout {
            JoinLayout::Scalar(id) => self.scalar_joins[&id]
                .kinds
                .iter()
                .map(|&kind| (scalar_variant(kind).0.to_owned(), kind.into()))
                .collect(),
            JoinLayout::Nominal(id) => self.nominal_joins[&id]
                .variants
                .iter()
                .map(|(&owner, constructors)| {
                    let catalog = self.catalog.as_ref().unwrap();
                    let alternatives = constructors.iter().map(|&id| {
                        let definition = catalog.definition(id);
                        Shape::from(Atom::Constructor {
                            owner: definition.owner.unwrap().clone(),
                            name: definition.name.clone(),
                            fields: Vec::new(),
                        })
                    });
                    (format!("Owner{owner}"), Shape::union(alternatives))
                })
                .collect(),
        }
    }

    fn join_type_hints(&self, layout: JoinLayout) -> Vec<(String, Type)> {
        match layout {
            JoinLayout::Scalar(id) => self.scalar_joins[&id]
                .kinds
                .iter()
                .map(|&kind| {
                    (
                        scalar_variant(kind).0.to_owned(),
                        Term::Primitive(kind).surface_type(),
                    )
                })
                .collect(),
            JoinLayout::Nominal(id) => self.nominal_joins[&id]
                .variants
                .keys()
                .map(|&owner| {
                    let Statement::Type { name, .. } = &self.units[owner].statement else {
                        unreachable!()
                    };
                    (
                        format!("Owner{owner}"),
                        Term::Named(name.identifier.clone(), Vec::new()).surface_type(),
                    )
                })
                .collect(),
        }
    }

    fn nominal_join_type(&mut self, id: usize) -> String {
        let mut declaration = format!("\n#[derive(Clone)]\nenum NominalJoin{id} {{\n");
        let owners = self.nominal_joins[&id]
            .variants
            .keys()
            .copied()
            .collect::<Vec<_>>();
        for &owner in &owners {
            let source = self.units[owner];
            let Statement::Type { name, .. } = &source.statement else {
                unreachable!()
            };
            let ty = match (
                source.path.starts_with(BUILTIN_ROOT),
                name.identifier.name.as_ref(),
            ) {
                (true, "doğruluk") => "bool".to_owned(),
                (true, "bitim") => "()".to_owned(),
                _ => {
                    self.pending.insert(owner);
                    format!("Rc<T{owner}>")
                }
            };
            writeln!(declaration, "Owner{owner}({ty}),").unwrap();
        }
        writeln!(
            declaration,
            "}}\nimpl KipKey for NominalJoin{id} {{\nfn kip_key(&self) -> String {{\nmatch self {{"
        )
        .unwrap();
        for owner in owners {
            writeln!(declaration, "Self::Owner{owner}(value) => value.kip_key(),").unwrap();
        }
        declaration.push_str("}\n}\n}\n");
        declaration
    }

    fn joined_call_targets(
        &self,
        reference: &Expression,
        arguments: &[Expression],
        locals: &Locals,
        bindings: &[EpochBinding],
    ) -> Option<JoinedDispatch> {
        let operands = arguments
            .iter()
            .enumerate()
            .filter_map(|(index, argument)| {
                self.join_layout_of(argument, locals)
                    .map(|layout| (index, layout))
            })
            .collect::<Vec<_>>();
        if operands.is_empty() {
            return None;
        }
        let shapes: Vec<_> = arguments
            .iter()
            .map(|arg| self.observed_shape(arg, locals))
            .collect();
        let mut alternatives = vec![(Vec::new(), shapes)];
        for &(index, layout) in &operands {
            let variants = self.join_variants(layout);
            if alternatives.len().checked_mul(variants.len())? > 16_384 {
                return None;
            }
            alternatives = alternatives
                .into_iter()
                .flat_map(|(tags, shapes)| {
                    variants.iter().map(move |(tag, shape)| {
                        let mut tags = tags.clone();
                        tags.push(tag.clone());
                        let mut shapes = shapes.clone();
                        shapes[index] = shape.clone();
                        (tags, shapes)
                    })
                })
                .collect();
        }
        let mut output = None;
        let variants = alternatives
            .into_iter()
            .map(|(tags, shapes)| {
                let target = self.exact_target(
                    reference,
                    arguments,
                    locals,
                    bindings,
                    |domain, argument| shapes[argument].compatibility(domain).as_bool(),
                );
                let Some(target) = target else {
                    let name = self.no_match_for_shapes(arguments, locals, bindings, &shapes)?;
                    return Some((tags, JoinedOutcome::NoMatch(name)));
                };
                let CallTarget::Definition { unit, .. } = &target else {
                    return None;
                };
                let source = &self.units[*unit];
                let result = match &source.statement {
                    Statement::PrimitiveFunction { result, .. }
                        if source.path.starts_with(BUILTIN_ROOT) =>
                    {
                        result.clone()
                    }
                    Statement::Function { .. } => {
                        Term::Primitive(verified_scalar_result(&source.statement)?).surface_type()
                    }
                    _ => return None,
                };
                if output
                    .as_ref()
                    .is_some_and(|output| !same_type(output, &result))
                {
                    return None;
                }
                output = Some(result);
                Some((tags, JoinedOutcome::Call(target)))
            })
            .collect::<Option<Vec<_>>>()?;
        Some(JoinedDispatch { operands, variants })
    }

    pub(super) fn definition(&mut self, id: usize) -> Result<String> {
        match &self.units[id].statement {
            Statement::Value { name, value, .. } => {
                if let Some(layout) = self.value_joins.get(&id) {
                    let ty = layout.rust_name();
                    return Ok(format!(
                        "\nstd::thread_local! {{ static VALUE_{id}: std::cell::OnceCell<{ty}> = const {{ std::cell::OnceCell::new() }}; }}\n"
                    ));
                }
                if let Some(family) = self.captured_families.get(&id) {
                    let fields = family
                        .shapes
                        .iter()
                        .map(|kind| scalar_variant(*kind).1)
                        .collect::<Vec<_>>();
                    let name = self
                        .catalog
                        .as_ref()
                        .unwrap()
                        .definition(family.candidates[0])
                        .name
                        .to_string();
                    return Ok(format!(
                        "\n#[derive(Clone)]\nstruct Captured{id}({});\n\
                        impl KipKey for Captured{id} {{ fn kip_key(&self) -> String {{ primitive_support::function_key({name:?}) }} }}\n\
                        std::thread_local! {{ static VALUE_{id}: std::cell::OnceCell<Captured{id}> = const {{ std::cell::OnceCell::new() }}; }}\n",
                        fields.join(", "),
                    ));
                }
                let term = self.checked[id]
                    .ty
                    .as_ref()
                    .ok_or_else(|| unsupported(&name.identifier))?;
                let mut generics = Generics::new();
                let ty = self.ty(&term.surface_type(), &mut generics)?;
                if self.replayable_values.contains(&id) {
                    self.function_generics.clone_from(&generics);
                    let body = self.expression(value, &Locals::new())?;
                    let generics = declare_generics(&generics);
                    return Ok(format!(
                        "\nfn value_{id}{generics}(source_file: &str) -> {ty} {{\n{body}\n}}\n"
                    ));
                }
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
                let verified = if self.catalog.is_some() {
                    verified_scalar_result(&self.units[id].statement)
                } else {
                    None
                };
                let result = if let Some(kind) = verified {
                    inferred = Term::Primitive(kind).surface_type();
                    &inferred
                } else if let Some(result) = result {
                    result
                } else {
                    let ty = self.checked[id]
                        .ty
                        .as_ref()
                        .ok_or_else(|| unsupported("an inferred return type"))?;
                    inferred = ty.surface_type();
                    &inferred
                };
                let scalar_join = self.scalar_joins.get(&id).cloned();
                let output_join = self.function_join(id);
                let family_layout = self.returned_families(id);
                let result = match &family_layout {
                    Some(CallableLayout::Captured(family)) => format!("Captured{family}"),
                    Some(CallableLayout::Join { .. }) => format!("FamilyJoin{id}"),
                    None => match output_join {
                        Some(layout) => layout.rust_name(),
                        None => self.ty(result, &mut generics)?,
                    },
                };
                let group = self.tail_groups.members(id).unwrap_or_default().to_vec();
                let tail = SelfTailCall {
                    unit: id,
                    parameters: &parameter_names,
                    group: &group,
                    family_join: matches!(&family_layout, Some(CallableLayout::Join { .. })),
                    emitted: Cell::new(false),
                };
                self.function_generics.clone_from(&generics);
                let body = if let Some(join) = &scalar_join {
                    self.scalar_join_body(id, &clauses[0].body, &locals, join)?
                } else {
                    self.branches(
                        clauses,
                        parameter_names.first().map(String::as_str),
                        &locals,
                        Some(&tail),
                    )?
                };
                let generics = declare_generics(&generics);
                let mutable = if group.is_empty() && tail.emitted.get() {
                    "mut "
                } else {
                    ""
                };
                let args = std::iter::once("source_file: &str".to_owned())
                    .chain(
                        parameter_names
                            .iter()
                            .zip(&parameter_types)
                            .map(|(name, ty)| format!("{mutable}{name}: {ty}")),
                    )
                    .collect::<Vec<_>>()
                    .join(", ");
                let body = if let Some(&leader) = group.first() {
                    let call = format!(
                        "run_tail_{leader}(source_file, TailGroup{leader}::F{id}({}))",
                        parameter_names.join(", ")
                    );
                    self.pending.extend(group);
                    self.tail_arms.entry(leader).or_default().insert(
                        id,
                        TailArm {
                            value_names: parameter_names,
                            parameter_types,
                            return_type: result.clone(),
                            body,
                        },
                    );
                    call
                } else if tail.emitted.get() {
                    format!("loop {{\nbreak {{\n{body}\n}};\n}}")
                } else {
                    body
                };
                let declaration =
                    if let Some(CallableLayout::Join { unit, families }) = &family_layout {
                        family_join_type(*unit, families)
                    } else if self.nominal_joins.contains_key(&id) {
                        self.nominal_join_type(id)
                    } else {
                        scalar_join
                            .as_ref()
                            .map_or_else(String::new, |join| scalar_join_type(id, join))
                    };
                Ok(format!(
                    "{declaration}\n// Kip function {}\nfn {}{generics}({args}) -> {result} {{\n{body}\n}}\n",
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
                let family = self.family_of_expression(function, locals);
                let homogeneous = self
                    .called_expression_type(function, locals)
                    .and_then(|ty| homogeneous_application(&ty, arguments.len()));
                let function = self.expression(function, locals)?;
                let args = self.arguments(arguments, locals)?;
                if let Some(layout) = family {
                    return self.invoke_family_layout(
                        layout,
                        &function,
                        arguments,
                        &args,
                        locals,
                        expression.annotation.span,
                    );
                }
                if let Some(partial) = homogeneous {
                    let callee = self.local();
                    let application = self.invoke_case_ordered(
                        &callee,
                        arguments,
                        &args,
                        locals,
                        (expression.annotation.span, partial),
                    );
                    return Ok(format!("{{\nlet {callee} = {function};\n{application}\n}}"));
                }
                Ok(self.invoke_callable(&function, &args))
            }
            ExpressionKind::Match { scrutinee, clauses } => {
                let join = self.join_layout_of(scrutinee, locals);
                let value = self.expression(scrutinee, locals)?;
                let local = self.local();
                if let Some(join) = join {
                    let mut block = format!("{{\nlet {local} = {value};\nmatch {local} {{\n");
                    let ty = join.rust_name();
                    for (variant, hint) in self.join_type_hints(join) {
                        let binding = self.local();
                        self.parameter_types.insert(binding.clone(), hint);
                        let body = self.branches(clauses, Some(&binding), locals, tail)?;
                        writeln!(block, "{ty}::{variant}({binding}) => {{\n{body}\n}},").unwrap();
                    }
                    block.push_str("}\n}");
                    return Ok(block);
                }
                if let Some(ty) = self.erased_argument_type(scrutinee, locals) {
                    self.parameter_types.insert(local.clone(), ty);
                }
                let branch = self.branches(clauses, Some(&local), locals, tail)?;
                Ok(format!("{{\nlet {local} = {value};\n{branch}\n}}"))
            }
            ExpressionKind::Sequence(first, second) => {
                let (value, frame, binding) =
                    if let ExpressionKind::Bind { name, value } = &first.kind {
                        let ty = self
                            .erased_argument_type(value, locals)
                            .or_else(|| self.called_expression_type(value, locals));
                        let value = self.expression(value, locals)?;
                        let mut frame = locals.clone();
                        let binding = self.local();
                        if let Some(ty) = ty {
                            self.parameter_types.insert(binding.clone(), ty);
                        }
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

    fn scalar_join_body(
        &mut self,
        id: usize,
        expression: &Expression,
        locals: &Locals,
        join: &ScalarJoin,
    ) -> Result<String> {
        let (_, arguments) = forwarding_call(expression).expect("a scalar forwarding join");
        let values = self.arguments(arguments, locals)?;
        let mut body = String::from("match evaluation_epoch() {\n");
        for variant in &join.alternatives {
            let definition = self.catalog.as_ref().unwrap().definition(variant.target);
            let target = CallTarget::Definition {
                unit: variant.target.unit,
                name: definition.name.clone(),
                order: variant.order.iter().copied().map(Some).collect(),
            };
            let arm = self.lower_call(
                &target,
                &Term::Primitive(variant.kind),
                &values,
                locals,
                None,
                expression.annotation.span,
            )?;
            let variant_name = scalar_variant(variant.kind).0;
            writeln!(
                body,
                "{}..={} => ScalarJoin{id}::{variant_name}({arm}),",
                variant.epochs.start,
                variant.epochs.end - 1
            )
            .unwrap();
        }
        body.push_str("_ => unreachable!(),\n}");
        Ok(body)
    }

    pub(super) fn capture_family(
        &mut self,
        id: usize,
        family: &CapturedFamily<'_>,
    ) -> Result<String> {
        let values = self.arguments(family.expressions, &Locals::new())?;
        Ok(format!("Captured{id}({})", values.join(", ")))
    }

    fn returned_families(&self, unit: usize) -> Option<CallableLayout> {
        let Statement::Function {
            parameters,
            clauses,
            ..
        } = &self.units[unit].statement
        else {
            return None;
        };
        let locals = parameters
            .iter()
            .map(|parameter| parameter.name.identifier.clone())
            .collect::<HashSet<_>>();
        let mut families = Vec::new();
        for clause in clauses {
            let mut locals = locals.clone();
            record_pattern_names(&clause.pattern, &mut locals);
            self.collect_returned_families(unit, &clause.body, &locals, &mut families)?;
        }
        families.sort_unstable();
        families.dedup();
        match families.as_slice() {
            [] => None,
            [id] => Some(CallableLayout::Captured(*id)),
            _ => Some(CallableLayout::Join { unit, families }),
        }
    }

    fn collect_returned_families(
        &self,
        unit: usize,
        expression: &Expression,
        locals: &HashSet<Identifier>,
        families: &mut Vec<usize>,
    ) -> Option<()> {
        match &expression.kind {
            ExpressionKind::Ascribe(_, value) => {
                self.collect_returned_families(unit, value, locals, families)
            }
            ExpressionKind::Sequence(first, value) => {
                let mut locals = locals.clone();
                if let ExpressionKind::Bind { name, .. } = &first.kind {
                    locals.insert(name.identifier.clone());
                }
                self.collect_returned_families(unit, value, &locals, families)
            }
            ExpressionKind::Match { clauses, .. } => {
                for clause in clauses {
                    let mut locals = locals.clone();
                    record_pattern_names(&clause.pattern, &mut locals);
                    self.collect_returned_families(unit, &clause.body, &locals, families)?;
                }
                Some(())
            }
            ExpressionKind::Reference { .. } => {
                if reference_names(expression)
                    .iter()
                    .any(|name| locals.contains(name))
                {
                    return None;
                }
                let id = known_value(&self.global_bindings_at(expression, unit))?;
                self.captured_families
                    .contains_key(&id)
                    .then(|| families.push(id))
            }
            _ => None,
        }
    }

    fn family_of_expression(
        &self,
        expression: &Expression,
        locals: &Locals,
    ) -> Option<CallableLayout> {
        let expression = without_ascription(expression);
        if expression.reference_name().is_some() {
            if reference_names(expression)
                .iter()
                .any(|name| locals.contains_key(name))
            {
                return None;
            }
            let id = known_value(&self.global_bindings(expression))?;
            return self
                .captured_families
                .contains_key(&id)
                .then_some(CallableLayout::Captured(id));
        }
        let (callee, arguments) = forwarding_call(expression)?;
        if reference_names(callee)
            .iter()
            .any(|name| locals.contains_key(name))
        {
            return None;
        }
        let bindings = self.global_bindings(callee);
        let CallTarget::Definition { unit, .. } =
            self.exact_target(callee, arguments, locals, &bindings, |ty, i| {
                self.argument_matches(ty, &arguments[i], locals)
            })?
        else {
            return None;
        };
        self.returned_families(unit)
    }

    fn invoke_family_layout(
        &mut self,
        layout: CallableLayout,
        receiver: &str,
        arguments: &[Expression],
        values: &[String],
        locals: &Locals,
        span: Span,
    ) -> Result<String> {
        match layout {
            CallableLayout::Captured(id) => {
                self.invoke_family(id, receiver, arguments, values, locals, span)
            }
            CallableLayout::Join { unit, families } => {
                let callee = self.local();
                let mut block = format!("{{\nlet {callee} = {receiver};\n");
                let names = values
                    .iter()
                    .map(|value| {
                        let name = self.local();
                        writeln!(block, "let {name} = {value};").unwrap();
                        name
                    })
                    .collect::<Vec<_>>();
                writeln!(block, "match {callee} {{").unwrap();
                for id in families {
                    let arm = self.invoke_family(id, &callee, arguments, &names, locals, span)?;
                    writeln!(block, "FamilyJoin{unit}::Captured{id}({callee}) => {arm},").unwrap();
                }
                block.push_str("}\n}");
                Ok(block)
            }
        }
    }

    fn invoke_family(
        &mut self,
        id: usize,
        receiver: &str,
        arguments: &[Expression],
        values: &[String],
        locals: &Locals,
        span: Span,
    ) -> Result<String> {
        let family = &self.captured_families[&id];
        let mut shapes = family.shapes.clone();
        for argument in arguments {
            shapes.push(self.observed_scalar(argument, locals).ok_or_else(|| {
                unsupported("the argument layout of an overloaded partial application")
            })?);
        }
        let mut syntax = family.syntax.clone();
        syntax.extend(arguments.iter().map(|argument| {
            ArgumentSyntax::from_expression(argument, |name| locals.contains_key(name))
        }));
        let catalog = self.catalog.as_ref().unwrap();
        let Leaf::Direct { id: target, order } =
            scalar_plan(catalog, &family.candidates, &syntax, &shapes)
        else {
            return Err(unsupported(
                "an overloaded partial application without an exact scalar target",
            ));
        };
        let target = CallTarget::Definition {
            unit: target.unit,
            name: catalog.definition(target).name.clone(),
            order: order.into_iter().map(Some).collect(),
        };
        let closure = self.local();
        let supplied = (0..shapes.len() - values.len())
            .map(|i| format!("{closure}.{i}.clone()"))
            .chain(values.iter().cloned())
            .collect::<Vec<_>>();
        let result = &self.checked[id]
            .ty
            .as_ref()
            .ok_or_else(|| unsupported("an unchecked partial application"))?;
        let call = self.lower_call(&target, result, &supplied, locals, None, span)?;
        Ok(format!("{{\nlet {closure} = {receiver};\n{call}\n}}"))
    }

    fn call(
        &mut self,
        reference: &Expression,
        arguments: &[Expression],
        locals: &Locals,
        tail: Option<&SelfTailCall<'_>>,
        span: Span,
    ) -> Result<String> {
        if arguments.is_empty()
            && let Some(tail) = tail
            && let Some(join) = self.nominal_joins.get(&tail.unit)
            && let Some(arms) = join.returns_at(reference)
        {
            let arms = arms.to_vec();
            let unit = tail.unit;
            let mut block = String::from("match evaluation_epoch() {\n");
            for arm in arms {
                let constructor = self.catalog.as_ref().unwrap().definition(arm.constructor);
                let name = constructor.name.clone();
                let result = Term::Named(constructor.owner.unwrap().clone(), Vec::new());
                let owner = arm.constructor.unit;
                let value = self.apply(owner, &name, &[], &result, span)?;
                writeln!(
                    block,
                    "{}..={} => NominalJoin{unit}::Owner{owner}({value}),",
                    arm.epochs.start,
                    arm.epochs.end - 1
                )
                .unwrap();
            }
            block.push_str("_ => unreachable!(),\n}");
            return Ok(block);
        }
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
        if !arguments.is_empty()
            && known_value(&bindings)
                .and_then(|id| self.value_shapes.get(&id))
                .and_then(Shape::alternatives)
                .is_some_and(|shape| {
                    !shape.is_empty() && shape.iter().all(|atom| !matches!(atom, Atom::Callable))
                })
        {
            return Ok(format!("fail_expected_function({})", span.start));
        }
        let values = self.arguments(arguments, locals)?;
        if let CallTarget::Local(name) = &selected.target
            && let Some(local) = locals.get(name)
            && let Some(ty) = self.parameter_types.get(local)
            && let Some(partial) = homogeneous_application(ty, arguments.len())
        {
            return Ok(self.invoke_case_ordered(
                &local.clone(),
                arguments,
                &values,
                locals,
                (span, partial),
            ));
        }
        let result = if let Some(id) = known_value(&bindings) {
            if !arguments.is_empty() && self.captured_families.contains_key(&id) {
                let receiver = self.value_reference(id, &[]);
                self.invoke_family(id, &receiver, arguments, &values, locals, span)?
            } else {
                let value = self.value_reference(id, &values);
                if let Some(tail) = tail.filter(|tail| tail.family_join)
                    && arguments.is_empty()
                    && self.captured_families.contains_key(&id)
                {
                    format!("FamilyJoin{}::Captured{id}({value})", tail.unit)
                } else {
                    value
                }
            }
        } else if let Some(JoinedDispatch { operands, variants }) =
            self.joined_call_targets(reference, arguments, locals, &bindings)
        {
            let mut block = String::from("{\n");
            let evaluated = values
                .iter()
                .map(|value| {
                    let local = self.local();
                    writeln!(block, "let {local} = {value};").unwrap();
                    local
                })
                .collect::<Vec<_>>();
            let joined = operands
                .iter()
                .map(|(index, _)| evaluated[*index].as_str())
                .collect::<Vec<_>>();
            writeln!(block, "match ({},) {{", joined.join(", ")).unwrap();
            for (tags, outcome) in variants {
                let patterns = tags
                    .iter()
                    .zip(&operands)
                    .map(|(tag, (index, layout))| {
                        format!("{}::{tag}({})", layout.rust_name(), evaluated[*index])
                    })
                    .collect::<Vec<_>>();
                let arm = match outcome {
                    JoinedOutcome::Call(target) => {
                        self.lower_call(&target, &selected.result, &evaluated, locals, tail, span)?
                    }
                    JoinedOutcome::NoMatch(name) => {
                        format!("fail_no_matching_function({}, {name:?})", span.start)
                    }
                };
                writeln!(block, "({},) => {arm},", patterns.join(", ")).unwrap();
            }
            block.push_str("}\n}");
            block
        } else if let Some(target) =
            self.exact_target(reference, arguments, locals, &bindings, |domain, index| {
                self.argument_matches(domain, &arguments[index], locals)
            })
        {
            if let Some(code) = self.adapted_call(&target, arguments, &values, locals)? {
                code
            } else {
                self.lower_call(&target, &selected.result, &values, locals, tail, span)?
            }
        } else if let Some(name) = self.definite_no_match(arguments, locals, &bindings) {
            let mut block = String::from("{\n");
            for value in &values {
                writeln!(block, "let _ = {value};").unwrap();
            }
            writeln!(
                block,
                "fail_no_matching_function({}, {name:?})\n}}",
                span.start
            )
            .unwrap();
            block
        } else if !arguments.is_empty()
            && let Some(dispatch) = self.list_dispatch(arguments, locals, &bindings)
        {
            let mut block = String::from("{\n");
            let evaluated = values
                .iter()
                .map(|value| {
                    let local = self.local();
                    writeln!(block, "let {local} = {value};").unwrap();
                    local
                })
                .collect::<Vec<_>>();
            let arm = self.emit_list_dispatch(
                &dispatch,
                dispatch.decision.root,
                &evaluated,
                &selected.result,
                tail,
                span,
            )?;
            writeln!(block, "{arm}\n}}").unwrap();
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

    fn adapted_call(
        &mut self,
        target: &CallTarget,
        arguments: &[Expression],
        values: &[String],
        locals: &Locals,
    ) -> Result<Option<String>> {
        let CallTarget::Definition { unit, order, .. } = target else {
            return Ok(None);
        };
        let Statement::Function {
            parameters,
            clauses,
            ..
        } = &self.units[*unit].statement
        else {
            return Ok(None);
        };
        if self.adapting.contains(unit) || self.nominal_joins.contains_key(unit) {
            return Ok(None);
        }
        let mut adapted = false;
        let types = parameters
            .iter()
            .zip(order)
            .map(|(parameter, &index)| {
                if let Some(index) = index
                    && let Some(actual) = self.erased_argument_type(&arguments[index], locals)
                    && changed_instantiation(&parameter.ty, &actual)
                {
                    adapted = true;
                    actual
                } else {
                    parameter.ty.clone()
                }
            })
            .collect::<Vec<_>>();
        if !adapted {
            return Ok(None);
        }
        let names: Vec<_> = values.iter().map(|_| self.local()).collect();
        let arranged: Vec<_> = order
            .iter()
            .map(|index| names[index.unwrap()].as_str())
            .collect();
        let mut frame = Locals::new();
        for ((parameter, ty), name) in parameters.iter().zip(types).zip(&arranged) {
            frame.insert(parameter.name.identifier.clone(), (*name).to_owned());
            self.parameter_types.insert((*name).to_owned(), ty);
        }
        let mut block = String::from("{\n");
        for (name, value) in names.iter().zip(values) {
            writeln!(block, "let {name} = {value};").unwrap();
        }
        let scope = std::mem::replace(&mut self.scope, *unit);
        self.adapting.insert(*unit);
        let body = self.branches(clauses, arranged.first().copied(), &frame, None);
        self.adapting.remove(unit);
        self.scope = scope;
        writeln!(block, "{}\n}}", body?).unwrap();
        Ok(Some(block))
    }

    fn erased_argument_type(&self, expression: &Expression, locals: &Locals) -> Option<Type> {
        if let Some(ty) = self.parameter_type_of(expression, locals) {
            return Some(ty.clone());
        }
        let shape = self.observed_shape(expression, locals);
        match shape.alternatives()? {
            [Atom::Primitive(kind)] => Some(Term::Primitive(*kind).surface_type()),
            [
                Atom::Constructor {
                    owner,
                    name,
                    fields,
                },
            ] if owner.name.as_ref() == "olasılık" && name.name.as_ref() == "varlığı" => {
                let [Atom::Primitive(kind)] = fields.first()?.alternatives()? else {
                    return None;
                };
                Some(Term::Named(owner.clone(), vec![Term::Primitive(*kind)]).surface_type())
            }
            [Atom::Constructor { owner, .. }]
                if self.types.get(owner).is_some_and(|id| {
                    matches!(&self.units[*id].statement, Statement::Type { parameters, .. } if parameters.is_empty())
                }) =>
            {
                Some(Term::Named(owner.clone(), Vec::new()).surface_type())
            }
            [Atom::Constructor { .. } | Atom::Set | Atom::Dictionary] => {
                // A stored value already has one concrete Rust layout.
                let expression = without_ascription(expression);
                if expression.reference_name().is_some() {
                    let id = known_value(&self.global_bindings(expression))?;
                    let term = self.checked[id].ty.as_ref()?;
                    return (!generalized(term)).then(|| term.surface_type());
                }
                let (reference, arguments) = forwarding_call(expression)?;
                let selected = self.calls.get(&std::ptr::from_ref(reference).addr())?;
                let CallTarget::Definition { unit, .. } = selected.target else {
                    return None;
                };
                let bindings = self.global_bindings(reference);
                let CallTarget::Definition { unit: observed, .. } =
                    self.exact_target(reference, arguments, locals, &bindings, |ty, index| {
                        self.argument_matches(ty, &arguments[index], locals)
                    })?
                else {
                    return None;
                };
                (unit == observed && !generalized(&selected.result))
                    .then(|| selected.result.surface_type())
            }
            _ => None,
        }
    }

    fn called_expression_type(&self, expression: &Expression, locals: &Locals) -> Option<Type> {
        if let Some(ty) = self.parameter_type_of(expression, locals) {
            return Some(ty.clone());
        }
        let expression = without_ascription(expression);
        let reference = expression
            .reference_name()
            .map(|_| expression)
            .or_else(|| forwarding_call(expression).map(|(callee, _)| callee))?;
        let selected = self.calls.get(&std::ptr::from_ref(reference).addr())?;
        (!generalized(&selected.result)).then(|| selected.result.surface_type())
    }

    fn definite_no_match(
        &self,
        arguments: &[Expression],
        locals: &Locals,
        bindings: &[EpochBinding],
    ) -> Option<String> {
        let shapes: Vec<_> = arguments
            .iter()
            .map(|arg| self.observed_shape(arg, locals))
            .collect();
        self.no_match_for_shapes(arguments, locals, bindings, &shapes)
    }

    fn no_match_for_shapes(
        &self,
        arguments: &[Expression],
        locals: &Locals,
        bindings: &[EpochBinding],
        shapes: &[Shape],
    ) -> Option<String> {
        if arguments.is_empty() {
            return None;
        }
        let catalog = self.catalog.as_ref()?;
        let syntax: Vec<_> = arguments
            .iter()
            .map(|arg| ArgumentSyntax::from_expression(arg, |name| locals.contains_key(name)))
            .collect();
        let mut name = None;
        for entry in bindings {
            let options = match &entry.binding {
                Binding::Unknown => continue,
                Binding::Functions(options) => options,
                Binding::Value(_) => return None,
            };
            if plan_known(catalog, options, &syntax, |id, domain, arg| {
                shapes[arg]
                    .compatibility(catalog.definition(id).domains[domain])
                    .as_bool()
            })? != Leaf::NoMatch
            {
                return None;
            }
            let candidate = catalog.definition(*options.first()?).name;
            if name.is_some_and(|name| name != candidate) {
                return None;
            }
            name = Some(candidate);
        }
        name.map(ToString::to_string)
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
                let group = tail.filter(|tail| !partial && tail.group.binary_search(unit).is_ok());
                let call = if let Some(tail) = group {
                    let group = tail.group[0];
                    format!(
                        "state = TailGroup{group}::F{unit}({});\ncontinue;",
                        arranged.join(", ")
                    )
                } else if let Some(tail) = tail.filter(|tail| tail.unit == *unit && !partial) {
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
                    let (cases, kind) = if names.is_empty() && !unbound.is_empty() {
                        match &self.units[*unit].statement {
                            Statement::Function {
                                parameters, result, ..
                            } => {
                                let formals = parameters
                                    .iter()
                                    .map(|p| p.ty.annotation.case as u8)
                                    .collect();
                                let kind = if !result
                                    .as_ref()
                                    .is_some_and(|ty| matches!(ty.kind, TypeKind::Function(..)))
                                    && !self.checked[*unit]
                                        .ty
                                        .as_ref()
                                        .is_some_and(|ty| matches!(ty, Term::Arrow(..)))
                                {
                                    homogeneous_parameters(parameters)
                                } else {
                                    None
                                };
                                (formals, kind)
                            }
                            Statement::PrimitiveFunction { parameters, .. } => (
                                parameters
                                    .iter()
                                    .map(|p| p.ty.annotation.case as u8)
                                    .collect(),
                                homogeneous_parameters(parameters),
                            ),
                            _ => (Vec::new(), None),
                        }
                    } else {
                        (Vec::new(), None)
                    };
                    self.curry(call, &names, &unbound, result, name, (&cases, kind))?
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
        } else if self.replayable_values.contains(&id) {
            self.pending.insert(id);
            format!("value_{id}(source_file)")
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

    fn invoke_case_ordered(
        &mut self,
        callee: &str,
        arguments: &[Expression],
        values: &[String],
        locals: &Locals,
        (span, partial): (Span, bool),
    ) -> String {
        let cases = arguments
            .iter()
            .map(|argument| {
                let syntax =
                    ArgumentSyntax::from_expression(argument, |name| locals.contains_key(name));
                format!(
                    "case_order::Syntax {{ primary: {}, available: {}, flexible: {} }}",
                    syntax.primary(),
                    syntax.available(),
                    syntax.flexible()
                )
            })
            .collect::<Vec<_>>()
            .join(", ");
        let names: Vec<_> = arguments.iter().map(|_| self.local()).collect();
        let applied = names.iter().fold(callee.to_owned(), |function, argument| {
            format!("({function}).invoke(source_file, {argument})")
        });
        let names = names.join(", ");
        let values = values.join(", ");
        let start = span.start;
        let cases_var = self.local();
        let values_var = self.local();
        let body = if partial {
            format!(
                "let [{names}] = {values_var}.clone();\nlet continuation = {applied};\n{callee}.retain_partial(continuation, &{cases_var}, &{values_var}, {start})"
            )
        } else {
            format!(
                "if let Some(result) = {callee}.finish_cases(source_file, &{cases_var}, &{values_var}, {start}) {{ result }} else {{\n\
                 let [{names}] = {callee}.case_order({cases_var}, {values_var}, {start});\n{applied}\n}}"
            )
        };
        format!("{{\nlet {cases_var} = [{cases}];\nlet {values_var} = [{values}];\n{body}\n}}")
    }

    fn curry(
        &mut self,
        mut body: String,
        supplied: &[String],
        unbound: &[String],
        term: &Term,
        function: &Identifier,
        (cases, homogeneous): (&[u8], Option<PrimitiveType>),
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
        let homogeneous = homogeneous.map_or_else(String::new, |kind| {
            let input = scalar_variant(kind).1;
            let arity = cases.len();
            let bindings = unbound.join(", ");
            format!(
                ".with_homogeneous(homogeneous::Homogeneous::new(&{cases:?}, move |source_file: &str, ordered: Vec<{input}>| {{\n\
                 let [{bindings}] = <[{input}; {arity}]>::try_from(ordered).unwrap_or_else(|_| unreachable!());\n\
                 Box::new({body})\n}}))"
            )
        });
        for (index, (name, domain)) in unbound.iter().zip(domains).enumerate().rev() {
            let homogeneous = if index == 0 { homogeneous.as_str() } else { "" };
            let cases = if index == 0 { cases } else { &[] };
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
                "{{\n{captures}Callable::new({function:?}, &{cases:?}, move |source_file: &str, {name}: {domain}| {{\n{body}\n}}){homogeneous}\n}}"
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
            Statement::Type {
                name: owner,
                constructors,
                ..
            } => {
                if self.units[unit].path.starts_with(BUILTIN_ROOT)
                    && let Some(constructor) = builtin_constructor(&owner.identifier, name, args)
                {
                    return Ok(constructor);
                }
                let variant = constructors
                    .iter()
                    .position(|constructor| &constructor.name.identifier == name)
                    .ok_or_else(|| unsupported(name))?;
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
        if let Some(ty) = self.parameter_types.get(subject).cloned() {
            self.parameter_types.insert(borrowed.clone(), ty);
        }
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
            if checks.iter().any(|check| check == "false") {
                continue;
            }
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
                if let Some(ty) = self.parameter_types.get(subject).cloned() {
                    self.parameter_types.insert(local.clone(), ty);
                }
                locals.insert(name.clone(), local);
            }
            PatternKind::Literal(value) => {
                if self.parameter_types.get(subject).is_some_and(|ty| {
                    matches!(ty.kind, TypeKind::Primitive(kind) if kind != value.primitive_type())
                }) {
                    tests.push("false".into());
                } else {
                    tests.push(format!("*{subject} == {}", literal(value)));
                }
            }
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
                let actual = self
                    .parameter_types
                    .get(subject)
                    .and_then(nominal_owner)
                    .and_then(|name| self.types.get(name))
                    .copied();
                let (unit, variant) = if let Some(unit) = actual
                    && let Statement::Type { constructors, .. } = &self.units[unit].statement
                {
                    let Some(variant) = constructors.iter().position(|constructor| {
                        name.matches(&constructor.name.identifier)
                            && children.len() == constructor.fields.len()
                    }) else {
                        tests.push("false".into());
                        return Ok(());
                    };
                    (unit, variant)
                } else {
                    *self
                        .constructors
                        .get(name)
                        .ok_or_else(|| unsupported(name))?
                };
                let variables: Vec<_> = children.iter().map(|_| self.local()).collect();
                let Statement::Type {
                    name: owner,
                    parameters,
                    constructors,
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
                let substitution = self
                    .parameter_types
                    .get(subject)
                    .and_then(|ty| {
                        let TypeKind::Application(_, actual) = &ty.kind else {
                            return None;
                        };
                        Some(
                            parameters
                                .iter()
                                .zip(actual)
                                .filter_map(|(parameter, value)| {
                                    let TypeKind::Variable(name) = &parameter.kind else {
                                        return None;
                                    };
                                    Some((name.clone(), value.clone()))
                                })
                                .collect::<HashMap<_, _>>(),
                        )
                    })
                    .unwrap_or_default();
                for (field, ty) in fields.iter().zip(&constructors[variant].fields) {
                    self.parameter_types
                        .insert((*field).to_owned(), substitute_type(ty, &substitution));
                }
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

pub(super) fn tail_group(output: &mut String, group: usize, arms: BTreeMap<usize, TailArm>) {
    writeln!(output, "\nenum TailGroup{group} {{").unwrap();
    for (unit, arm) in &arms {
        writeln!(output, "F{unit}({}),", arm.parameter_types.join(", ")).unwrap();
    }
    let result = &arms[&group].return_type;
    writeln!(
        output,
        "}}\nfn run_tail_{group}(source_file: &str, mut state: TailGroup{group}) -> {result} {{\n\
         loop {{\nreturn match state {{"
    )
    .unwrap();
    for (unit, arm) in arms {
        writeln!(
            output,
            "TailGroup{group}::F{unit}({}) => {{\n{}\n}},",
            arm.value_names.join(", "),
            arm.body
        )
        .unwrap();
    }
    output.push_str("};\n}\n}\n");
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

fn nominal_owner(ty: &Type) -> Option<&Identifier> {
    match &ty.kind {
        TypeKind::Named(name) => Some(name),
        TypeKind::Application(head, _) => nominal_owner(head),
        _ => None,
    }
}

fn substitute_type(ty: &Type, substitutions: &HashMap<Identifier, Type>) -> Type {
    let kind = match &ty.kind {
        TypeKind::Variable(name) | TypeKind::Rigid(name) => substitutions
            .get(name)
            .map_or_else(|| ty.kind.clone(), |ty| ty.kind.clone()),
        TypeKind::Application(head, items) => TypeKind::Application(
            Box::new(substitute_type(head, substitutions)),
            items
                .iter()
                .map(|item| substitute_type(item, substitutions))
                .collect(),
        ),
        TypeKind::Function(input, output) => TypeKind::Function(
            Box::new(substitute_type(input, substitutions)),
            Box::new(substitute_type(output, substitutions)),
        ),
        _ => ty.kind.clone(),
    };
    Type {
        annotation: ty.annotation,
        kind,
    }
}

fn changed_instantiation(formal: &Type, actual: &Type) -> bool {
    let (TypeKind::Application(expected, formal), TypeKind::Application(observed, actual)) =
        (&formal.kind, &actual.kind)
    else {
        return false;
    };
    matches!((&expected.kind, &observed.kind), (TypeKind::Named(left), TypeKind::Named(right)) if left == right)
        && formal.iter().zip(actual).any(|(formal, actual)| {
            matches!(formal.kind, TypeKind::Primitive(_))
                && matches!(actual.kind, TypeKind::Primitive(_))
                && formal.kind != actual.kind
        })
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

fn generalized(term: &Term) -> bool {
    match term {
        Term::Variable(_) | Term::Generic(_) | Term::Rigid(_) => true,
        Term::Named(_, arguments) => arguments.iter().any(generalized),
        Term::Arrow(domain, result) => generalized(domain) || generalized(result),
        Term::Primitive(_) => false,
    }
}

pub(super) fn literal_branch_result(clauses: &[Clause]) -> Option<PrimitiveType> {
    fn result(expression: &Expression) -> Option<PrimitiveType> {
        match &expression.kind {
            ExpressionKind::Literal(value) => Some(value.primitive_type()),
            ExpressionKind::Ascribe(_, value) | ExpressionKind::Sequence(_, value) => result(value),
            ExpressionKind::Match { clauses, .. } => literal_branch_result(clauses),
            _ => None,
        }
    }
    let first = result(&clauses.first()?.body)?;
    clauses
        .iter()
        .skip(1)
        .all(|clause| result(&clause.body) == Some(first))
        .then_some(first)
}

fn without_ascription(mut expression: &Expression) -> &Expression {
    while let ExpressionKind::Ascribe(_, value) = &expression.kind {
        expression = value;
    }
    expression
}

fn verified_scalar_result(statement: &Statement) -> Option<PrimitiveType> {
    let Statement::Function {
        parameters,
        clauses,
        ..
    } = statement
    else {
        return None;
    };
    if let Some(kind) = literal_branch_result(clauses) {
        return Some(kind);
    }
    let [clause] = clauses.as_slice() else {
        return None;
    };
    if !matches!(clause.pattern.kind, PatternKind::Wildcard) {
        return None;
    }
    let body = without_ascription(&clause.body);
    body.reference_name()?;
    let names = reference_names(body);
    let parameter = names.iter().find_map(|name| {
        parameters
            .iter()
            .find(|parameter| &parameter.name.identifier == name)
    })?;
    match parameter.ty.kind {
        TypeKind::Primitive(kind) => Some(kind),
        _ => None,
    }
}

fn scalar_variant(kind: PrimitiveType) -> (&'static str, &'static str) {
    match kind {
        PrimitiveType::Integer => ("Integer", "Integer"),
        PrimitiveType::Float => ("Float", "f64"),
        PrimitiveType::String => ("Text", "Rc<str>"),
        PrimitiveType::Character => ("Character", "char"),
    }
}

fn family_join_type(unit: usize, families: &[usize]) -> String {
    let mut declaration = format!("\n#[derive(Clone)]\nenum FamilyJoin{unit} {{\n");
    for family in families {
        writeln!(declaration, "Captured{family}(Captured{family}),").unwrap();
    }
    writeln!(
        declaration,
        "}}\nimpl KipKey for FamilyJoin{unit} {{\nfn kip_key(&self) -> String {{\nmatch self {{"
    )
    .unwrap();
    for family in families {
        writeln!(
            declaration,
            "Self::Captured{family}(value) => value.kip_key(),"
        )
        .unwrap();
    }
    declaration.push_str("}\n}\n}\n");
    declaration
}

fn record_pattern_names(pattern: &Pattern, names: &mut HashSet<Identifier>) {
    match &pattern.kind {
        PatternKind::Variable(name) => {
            names.insert(name.clone());
        }
        PatternKind::Constructor(_, children) | PatternKind::List(children) => {
            for child in children {
                record_pattern_names(child, names);
            }
        }
        _ => {}
    }
}

fn scalar_join_type(id: usize, join: &ScalarJoin) -> String {
    let mut declaration = format!("\n#[derive(Clone)]\nenum ScalarJoin{id} {{\n");
    for &kind in &join.kinds {
        let (variant, ty) = scalar_variant(kind);
        writeln!(declaration, "{variant}({ty}),").unwrap();
    }
    writeln!(
        declaration,
        "}}\nimpl KipKey for ScalarJoin{id} {{\nfn kip_key(&self) -> String {{\nmatch self {{"
    )
    .unwrap();
    for &kind in &join.kinds {
        let (variant, _) = scalar_variant(kind);
        writeln!(declaration, "Self::{variant}(value) => value.kip_key(),").unwrap();
    }
    declaration.push_str("}\n}\n}\n");
    declaration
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

fn homogeneous_application(mut ty: &Type, arity: usize) -> Option<bool> {
    let mut first = None;
    let mut count = 0;
    while let TypeKind::Function(domain, result) = &ty.kind {
        let TypeKind::Primitive(kind) = domain.kind else {
            return None;
        };
        if *first.get_or_insert(kind) != kind {
            return None;
        }
        count += 1;
        ty = result;
    }
    (arity != 0 && arity <= count).then_some(arity < count)
}

fn homogeneous_parameters(parameters: &[crate::ast::Parameter]) -> Option<PrimitiveType> {
    if parameters.len() < 2 {
        return None;
    }
    let TypeKind::Primitive(kind) = parameters.first()?.ty.kind else {
        return None;
    };
    parameters[1..]
        .iter()
        .all(|parameter| parameter.ty.kind == TypeKind::Primitive(kind))
        .then_some(kind)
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

pub(super) fn literal(literal: &Literal) -> String {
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
