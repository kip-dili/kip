//! Emit residual dispatch for values whose runtime layouts remain ambiguous.
//!
//! Compile-time lookup produces the program's Rust types, functions and
//! numeric call tables.

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::fmt::Write as _;
use std::os::unix::ffi::OsStrExt as _;
use std::path::Path;

use crate::ast::{
    Case, Clause, Expression, ExpressionKind, Identifier, Pattern, PatternKind, Statement, Type,
    TypeKind,
};
use crate::engine::{BUILTIN_ROOT, Language, SourceStatement};
use crate::names::{infinitive_stem, reference_names};
use crate::runtime::ArgumentSyntax;

use super::Result;
use super::dispatch::{Binding, Catalog, DefinitionId, DefinitionKind, EpochBinding};
use super::dynamic_lookup::{LookupId, LookupTable, Target};
use super::dynamic_primitives::{self, Constructors};
use super::dynamic_values::{self, Layouts};
use super::list_regions::ListRegions;
use super::membership::Regions as MembershipRegions;
use super::scalar_codegen::Scalars;
use super::static_calls::{StaticCalls, inline_argument_variant};

type Locals = HashMap<Identifier, Local>;

#[derive(Clone)]
struct Local {
    place: String,
    may_be_callable: bool,
}

impl Local {
    fn unknown(place: String) -> Self {
        Self {
            place,
            may_be_callable: true,
        }
    }
}

enum PlannedLookup {
    Fixed(Target),
    Epoch(LookupId),
}

pub(in crate::compiler) fn rust(
    prelude: &[SourceStatement],
    input: &[SourceStatement],
    checked: &[crate::typecheck::Checked],
    entry: &Path,
    language: Language,
) -> Result<String> {
    debug_assert_eq!(prelude.len() + input.len(), checked.len());
    let units: Vec<_> = prelude.iter().chain(input).collect();
    let scalars = Scalars::generate(&units, checked);
    let last_declaration = units
        .iter()
        .rposition(|unit| {
            matches!(
                unit.statement,
                Statement::Value { .. }
                    | Statement::Function { .. }
                    | Statement::PrimitiveFunction { .. }
                    | Statement::Type { .. }
            )
        })
        .unwrap_or_default();
    let last_early_call =
        units
            .iter()
            .take(last_declaration + 1)
            .rposition(|unit| match &unit.statement {
                Statement::Value { value, .. } | Statement::Expression(value) => {
                    !matches!(value.kind, ExpressionKind::Literal(_))
                }
                _ => false,
            });
    let catalog = Catalog::new(&units);
    let layouts = Layouts::collect(&units);
    let membership = MembershipRegions::analyze(&units, &catalog, &layouts);
    let list_regions = ListRegions::analyze(&units, &catalog, &layouts, scalars.predicates());
    let mut compiler = Compiler {
        units: &units,
        catalog,
        layouts,
        membership,
        list_regions,
        lookup: LookupTable::default(),
        static_calls: StaticCalls::default(),
        callable_families: BTreeSet::new(),
        scalars: &scalars,
        scalar_entries: BTreeSet::new(),
        last_declaration,
        last_early_call,
        local: 0,
        active: None,
        epoch: 0,
    };
    let mut source = super::program_header(entry, language);
    source.push_str("\nmod argument_buffer {\n");
    source.push_str(include_str!("../../argument_buffer.rs"));
    source.push_str("\n}\n");
    source.push_str(include_str!("dynamic_support.rs"));
    compiler.layouts.emit(&mut source);
    let main = compiler.entry(&mut source);
    let scalar_predicates = compiler.definitions(&mut source)?;
    scalars.emit(&mut source, &compiler.scalar_entries, &scalar_predicates);
    compiler.lookup.emit(&mut source);
    source.push_str(&main);
    Ok(source)
}

struct Compiler<'a> {
    units: &'a [&'a SourceStatement],
    catalog: Catalog<'a>,
    layouts: Layouts,
    membership: MembershipRegions,
    list_regions: ListRegions,
    lookup: LookupTable,
    static_calls: StaticCalls,
    callable_families: BTreeSet<usize>,
    scalars: &'a Scalars,
    scalar_entries: BTreeSet<usize>,
    last_declaration: usize,
    last_early_call: Option<usize>,
    local: usize,
    active: Option<DefinitionId>,
    epoch: usize,
}

impl Compiler<'_> {
    fn entry(&mut self, output: &mut String) -> String {
        let mut body = String::from("fn main() {\n");
        let mut values = Vec::new();
        let mut source_ids = HashMap::new();
        for (unit, source) in self.units.iter().enumerate() {
            let (expression, initialize) = match &source.statement {
                Statement::Value { value, .. } => (value, true),
                Statement::Expression(expression) => (expression, false),
                _ => continue,
            };
            self.epoch = unit;
            let file = source_ids.entry(source.path.as_ref()).or_insert_with(|| {
                let path = source.path.to_string_lossy();
                let data = source.path.as_os_str().as_bytes();
                writeln!(
                    output,
                    "const FILE_{unit}: (&str, &str) = ({path:?}, {:?});",
                    source.source
                )
                .unwrap();
                let data = if source.path.starts_with(BUILTIN_ROOT) {
                    &[][..]
                } else {
                    data
                };
                writeln!(output, "const PATH_{unit}: &[u8] = &{data:?};").unwrap();
                unit
            });
            writeln!(body,
                "CURRENT_SOURCE.with(|s| s.set((FILE_{file}, {unit})));\n\
                 let source_file = std::path::Path::new(<std::ffi::OsStr as std::os::unix::ffi::OsStrExt>::from_bytes(PATH_{file}));"
            ).unwrap();
            let value = self.evaluate(expression, &Locals::new());
            if initialize {
                values.push(unit);
                writeln!(output, "std::thread_local! {{ static VALUE_{unit}: std::cell::OnceCell<Datum> = const {{ std::cell::OnceCell::new() }}; }}").unwrap();
                writeln!(
                    body,
                    "VALUE_{unit}.with(|cell| assert!(cell.set({value}).is_ok()));"
                )
                .unwrap();
            } else {
                writeln!(body, "let _ = {value};").unwrap();
            }
        }
        body.push_str("}\n");
        output.push_str("fn get_value(unit: usize) -> Datum {\nmatch unit {\n");
        for unit in values {
            writeln!(
                output,
                "{unit} => VALUE_{unit}.with(|cell| cell.get().unwrap().clone()),"
            )
            .unwrap();
        }
        output.push_str("_ => unreachable!(),\n}\n}\n");
        body
    }

    fn definitions(&mut self, output: &mut String) -> Result<BTreeSet<usize>> {
        let mut definitions = BTreeSet::new();
        loop {
            let discovered: BTreeSet<_> =
                self.lookup.families().iter().flatten().copied().collect();
            let pending: Vec<_> = discovered.difference(&definitions).copied().collect();
            if pending.is_empty() {
                break;
            }
            for &id in &pending {
                if self.catalog.definition(id).kind == DefinitionKind::Function {
                    self.user_body(output, id);
                }
            }
            definitions.extend(pending);
        }
        let keys: BTreeMap<_, _> = definitions
            .iter()
            .enumerate()
            .map(|(key, &id)| (id, key))
            .collect();
        // Only materialized callables and their partial applications use the
        // runtime scorer. Direct call plans already contain the score outcome.
        let scored: BTreeSet<_> = self
            .callable_families
            .iter()
            .copied()
            .chain(self.static_calls.partial_families())
            .flat_map(|family| &self.lookup.families()[family])
            .copied()
            .collect();
        let entered: BTreeSet<_> = scored
            .iter()
            .copied()
            .chain(
                self.static_calls
                    .tail_targets()
                    .filter(|&id| self.catalog.definition(id).kind == DefinitionKind::Function),
            )
            .collect();
        output.push_str("const DEFINITIONS: &[DefinitionInfo] = &[\n");
        for id in &definitions {
            let value = self.catalog.definition(*id);
            writeln!(
                output,
                "DefinitionInfo {{ name: {:?}, arity: {}, constructor: {} }},",
                value.name.to_string(),
                value.domains.len(),
                value.kind == DefinitionKind::Constructor,
            )
            .unwrap();
        }
        output.push_str(
            "];\nfn family_choices(family: usize) -> &'static [usize] {\nmatch family {\n",
        );
        for (family, ids) in self.lookup.families().iter().enumerate() {
            let ids = ids.iter().map(|id| keys[id]).collect::<Vec<_>>();
            writeln!(output, "{family} => &{ids:?},").unwrap();
        }
        let count = self.lookup.families().len();
        writeln!(output, "_ => unreachable!(),\n}}\n}}\n\
            fn new_callable(family: usize) -> Datum {{\n\
            std::thread_local! {{ static SAVED: [Rc<Saved>; {count}] = std::array::from_fn(|family| Rc::new(Saved {{ family, viable: None, captured: Captured::Empty }})); }}\n\
            SAVED.with(|saved| Datum::Callable(saved[family].clone()))\n}}\n").unwrap();
        let constructors = Constructors {
            boolean: "Datum::boolean",
            unit: "Datum::unit",
            optional: "Datum::optional",
            list: "Datum::list",
            pair: "Datum::pair",
        };
        let mut entry = String::from(
            "fn enter(source_file: &std::path::Path, id: usize, args: ArgumentBuffer<Datum>, site: usize) -> Outcome {\nmatch id {\n",
        );
        let mut scores = String::from(
            "fn score(id: usize, args: &[Supplied], order: &mut [usize]) -> Option<u32> {\nmatch id {\n",
        );
        let mut letters = false;
        for (&id, &key) in &keys {
            let definition = self.catalog.definition(id);
            match definition.kind {
                DefinitionKind::Function if entered.contains(&id) => {
                    let (unpack, array) = entry_arguments(definition.domains.len());
                    writeln!(
                        entry,
                        "{key} => {{ {unpack} body_{}(source_file, {array}, site) }},",
                        id.unit
                    )
                    .unwrap();
                }
                DefinitionKind::Function => {}
                DefinitionKind::Primitive => {
                    let name = definition.name;
                    let body =
                        dynamic_primitives::body(name, definition.domains.len(), &constructors)?;
                    letters |= matches!(name.name.as_ref(), "harflik" | "harf-rakamlık");
                    writeln!(output, "fn primitive_{key}(source_file: &std::path::Path, args: ArgumentBuffer<Datum>, site: usize) -> Datum {{\n{body}\n}}").unwrap();
                    if entered.contains(&id) {
                        writeln!(
                            entry,
                            "{key} => Outcome::Return(primitive_{key}(source_file, args, site)),"
                        )
                        .unwrap();
                    }
                }
                DefinitionKind::Constructor if entered.contains(&id) => {
                    let arity = definition.domains.len();
                    let (unpack, array) = if arity == 0 {
                        (String::new(), "[]".to_owned())
                    } else {
                        entry_arguments(arity)
                    };
                    let value = self.layouts.construct(self.layouts.tag(id), &array);
                    writeln!(entry, "{key} => {{ {unpack} Outcome::Return({value}) }},").unwrap();
                }
                DefinitionKind::Constructor => {}
            }
            if scored.contains(&id) {
                self.score_function(output, &mut scores, id, key);
            }
        }
        entry.push_str("_ => unreachable!(),\n}\n}\n");
        scores.push_str("_ => unreachable!(),\n}\n}\n");
        output.push_str(&entry);
        output.push_str(&scores);
        self.static_calls.emit(
            output,
            &keys,
            &self.catalog,
            &self.layouts,
            self.lookup.families(),
        );
        self.membership.emit(output, &definitions);
        let scalar_predicates = self.list_regions.emit(
            output,
            &definitions,
            &keys,
            &scored,
            self.scalars.predicates(),
        );
        if letters {
            output.push_str("const LETTER_RANGES: &[(u32, u32)] = &[\n");
            crate::runtime::emit::letter_ranges(output);
            output.push_str("];\n");
        }
        Ok(scalar_predicates)
    }

    fn score_function(
        &self,
        output: &mut String,
        dispatch: &mut String,
        id: DefinitionId,
        key: usize,
    ) {
        let definition = self.catalog.definition(id);
        let domains: Vec<_> = definition
            .domains
            .iter()
            .map(|parameter| parameter.annotation.case as u8)
            .collect();
        writeln!(dispatch, "{key} => score_{key}(args, order),").unwrap();
        writeln!(
            output,
            "fn score_{key}(args: &[Supplied], order: &mut [usize]) -> Option<u32> {{"
        )
        .unwrap();
        output.push_str("let compatible = |slot, value: &Datum| match slot {\n");
        for (slot, parameter) in definition.domains.iter().enumerate() {
            writeln!(
                output,
                "{slot} => {},",
                self.layouts.shape_test(parameter, "value")
            )
            .unwrap();
        }
        output.push_str("_ => false,\n};\n");
        writeln!(output,
            "let score = case_order::arrange(&{domains:?}, args, order, |case| *case, |arg| arg.syntax, |slot, _, _, arg| compatible(slot, &arg.value));"
        ).unwrap();
        if definition.kind == DefinitionKind::Constructor {
            writeln!(output, "score.or_else(|| {{\n\
                if args.len() != {} || !args.iter().enumerate().all(|(slot, arg)| compatible(slot, &arg.value)) {{ return None; }}\n\
                for (index, slot) in order.iter_mut().enumerate() {{ *slot = index; }}\n\
                Some(8)\n}})\n}}", domains.len()).unwrap();
        } else {
            output.push_str("score\n}\n");
        }
    }

    fn user_body(&mut self, output: &mut String, id: DefinitionId) {
        let Statement::Function {
            parameters,
            clauses,
            name,
            ..
        } = &self.units[id.unit].statement
        else {
            unreachable!()
        };
        if self.scalars.has_entry(id.unit)
            && self.last_early_call.is_none_or(|early| early < id.unit)
        {
            // A function declared after the last early call can only be
            // entered at an epoch covered by scalar certification.
            self.scalar_entries.insert(id.unit);
            writeln!(
                output,
                "fn body_{}(source_file: &std::path::Path, args: [Datum; {}], site: usize) -> Outcome {{\n\
                 Outcome::Return(direct_scalar::try_{}(&args).unwrap_or_else(|| fail_no_matching_function(site, {:?})))\n}}",
                id.unit,
                parameters.len(),
                id.unit,
                name.identifier.to_string(),
            )
            .unwrap();
            return;
        }
        self.active = Some(id);
        let mut locals = Locals::new();
        let names: Vec<_> = parameters
            .iter()
            .map(|parameter| {
                let local = self.local();
                locals.insert(
                    parameter.name.identifier.clone(),
                    Local {
                        place: local.clone(),
                        may_be_callable: admits_callable(&parameter.ty),
                    },
                );
                local
            })
            .collect();
        let body = self.branches(
            clauses,
            names.first().map(String::as_str),
            &locals,
            "site",
            true,
        );
        let specialized = if self.membership.contains(id) {
            format!(
                "if evaluation_epoch() > {} && let [list, Datum::Integer(needle)] = &args && let Some(result) = membership_{}(list, needle) {{ return Outcome::Return(Datum::boolean(result)); }}\n",
                self.last_declaration, id.unit,
            )
        } else if let Some(arity) = self.list_regions.arity(id) {
            let (parameters, arguments) = if arity == 1 {
                ("list", "list")
            } else {
                ("list, other", "source_file, list, other")
            };
            format!(
                "if evaluation_epoch() > {} && let [{parameters}] = &args && let Some(result) = list_region_{}({arguments}) {{ return Outcome::Return(result); }}\n",
                self.last_declaration, id.unit,
            )
        } else if self.scalars.has_entry(id.unit) {
            self.scalar_entries.insert(id.unit);
            format!(
                "if evaluation_epoch() > {} && let Some(result) = direct_scalar::try_{}(&args) {{ return Outcome::Return(result); }}\n",
                self.last_declaration, id.unit,
            )
        } else {
            String::new()
        };
        writeln!(
            output,
            "fn body_{}(source_file: &std::path::Path, args: [Datum; {}], site: usize) -> Outcome {{\n\
             {specialized}\
             let [{}] = args;\n\
             {body}\n}}", id.unit, parameters.len(), names.join(", "),
        ).unwrap();
        self.active = None;
    }

    fn evaluate(&mut self, expression: &Expression, locals: &Locals) -> String {
        match &expression.kind {
            ExpressionKind::Literal(value) => dynamic_values::literal(value),
            ExpressionKind::List(items) => {
                let values = items
                    .iter()
                    .map(|item| self.evaluate(item, locals))
                    .collect::<Vec<_>>();
                format!("Datum::list(vec![{}])", values.join(", "))
            }
            ExpressionKind::Ascribe(_, value) => self.evaluate(value, locals),
            ExpressionKind::Reference { identifier, .. } => {
                let Some(local) = local_reference(expression, locals) else {
                    return format!(
                        "force(source_file, {})",
                        self.outcome(expression, locals, false)
                    );
                };
                let place = &local.place;
                if !local.may_be_callable || infinitive_stem(&identifier.name).is_some() {
                    return format!("{place}.clone()");
                }
                let instrumental = expression.annotation.case == Case::Instrumental;
                let site = expression.annotation.span.start;
                format!("evaluate_bare(source_file, &{place}, {instrumental}, {site})")
            }
            _ => format!(
                "force(source_file, {})",
                self.outcome(expression, locals, false)
            ),
        }
    }

    fn outcome(&mut self, expression: &Expression, locals: &Locals, tail: bool) -> String {
        let start = expression.annotation.span.start;
        match &expression.kind {
            ExpressionKind::Literal(_) | ExpressionKind::List(_) => {
                format!("Outcome::Return({})", self.evaluate(expression, locals))
            }
            ExpressionKind::Ascribe(_, value) => self.outcome(value, locals, tail),
            ExpressionKind::Reference { identifier, .. } => {
                if let Some(call) = self.static_bare(expression, locals, tail) {
                    return call;
                }
                let value = self.reference(expression, locals);
                if infinitive_stem(&identifier.name).is_some()
                    || local_reference(expression, locals)
                        .is_some_and(|local| !local.may_be_callable)
                {
                    return format!("Outcome::Return({value})");
                }
                let instrumental = expression.annotation.case == Case::Instrumental;
                format!(
                    "match {value} {{ Datum::Callable(saved) if saved.evaluates_bare({instrumental}) => dispatch(saved, ArgumentBuffer::Empty, {start}), value => Outcome::Return(value) }}"
                )
            }
            ExpressionKind::Apply {
                function,
                arguments,
            } => {
                if let Some(call) =
                    self.static_application(function, arguments, locals, start, tail)
                {
                    return call;
                }
                let callee = if function.reference_name().is_some() {
                    self.reference(function, locals)
                } else {
                    self.evaluate(function, locals)
                };
                let supplied = arguments.iter().map(|argument| {
                    let value = self.evaluate(argument, locals);
                    let syntax = ArgumentSyntax::from_expression(argument, |name| locals.contains_key(name));
                    format!("Supplied {{ value: {value}, syntax: Syntax {{ primary: {}, available: {}, flexible: {} }} }}",
                        syntax.primary(), syntax.available(), syntax.flexible(),
                    )
                }).collect::<Vec<_>>().join(", ");
                format!(
                    "{{\nlet Datum::Callable(saved) = {callee} else {{ fail_expected_function({start}) }};\n\
                         dispatch(saved, ArgumentBuffer::collect([{supplied}].into_iter()), {start})\n}}"
                )
            }
            ExpressionKind::Sequence(first, second) => {
                if let ExpressionKind::Bind { name, value } = &first.kind {
                    let value = self.evaluate(value, locals);
                    let binding = self.local();
                    let mut locals = locals.clone();
                    locals.insert(name.identifier.clone(), Local::unknown(binding.clone()));
                    let next = self.outcome(second, &locals, tail);
                    format!("{{\nlet {binding} = {value};\n{next}\n}}")
                } else {
                    let first = self.evaluate(first, locals);
                    let second = self.outcome(second, locals, tail);
                    format!("{{\nlet _ = {first};\n{second}\n}}")
                }
            }
            ExpressionKind::Match { scrutinee, clauses } => {
                let value = self.evaluate(scrutinee, locals);
                let name = self.local();
                let branches =
                    self.branches(clauses, Some(&name), locals, &start.to_string(), tail);
                format!("{{\nlet {name} = {value};\n{branches}\n}}")
            }
            ExpressionKind::Bind { .. } => format!("fail_binding({start})"),
        }
    }

    fn reference(&mut self, expression: &Expression, locals: &Locals) -> String {
        let identifier = expression.reference_name().unwrap();
        if let Some(local) = local_reference(expression, locals) {
            return format!("{}.clone()", local.place);
        }
        let offset = expression.annotation.span.start;
        let name = identifier.to_string();
        match self.plan_lookup(expression) {
            PlannedLookup::Fixed(Target::Unknown) => format!("fail_unknown({offset}, {name:?})"),
            PlannedLookup::Fixed(Target::Value(unit)) => format!("get_value({unit})"),
            PlannedLookup::Fixed(Target::Family(family)) => self.new_callable(family.0),
            PlannedLookup::Epoch(lookup) => {
                self.callable_families
                    .extend(
                        self.lookup
                            .arms(lookup)
                            .iter()
                            .filter_map(|arm| match arm.target {
                                Target::Family(family) => Some(family.0),
                                Target::Unknown | Target::Value(_) => None,
                            }),
                    );
                format!(
                    "resolve(lookup_{}(evaluation_epoch()), {offset}, {name:?})",
                    lookup.0,
                )
            }
        }
    }

    fn new_callable(&mut self, family: usize) -> String {
        self.callable_families.insert(family);
        format!("new_callable({family})")
    }

    fn plan_lookup(&mut self, expression: &Expression) -> PlannedLookup {
        let Some(active) = self.active else {
            let binding = self.catalog.resolve(expression, self.epoch, None);
            return PlannedLookup::Fixed(self.lookup_target(binding));
        };
        let ranges = self
            .catalog
            .epoch_ranges(expression, Some(active))
            .into_iter()
            .filter_map(|mut arm| {
                arm.epochs.start = arm.epochs.start.max(active.unit + 1);
                arm.epochs.end = arm.epochs.end.min(self.units.len());
                self.units
                    .get(arm.epochs.clone())?
                    .iter()
                    .any(|unit| {
                        matches!(
                            unit.statement,
                            Statement::Value { .. } | Statement::Expression(_)
                        )
                    })
                    .then_some(arm)
            })
            .collect::<Vec<EpochBinding>>();
        let Some(first) = ranges.first() else {
            return PlannedLookup::Fixed(Target::Unknown);
        };
        if ranges.iter().all(|arm| arm.binding == first.binding) {
            PlannedLookup::Fixed(self.lookup_target(first.binding.clone()))
        } else {
            PlannedLookup::Epoch(self.lookup.intern_ranges(ranges))
        }
    }

    fn lookup_target(&mut self, binding: Binding) -> Target {
        match binding {
            Binding::Unknown => Target::Unknown,
            Binding::Value(unit) => Target::Value(unit),
            Binding::Functions(candidates) => {
                Target::Family(self.lookup.intern_family(&candidates))
            }
        }
    }

    fn global_families(
        &mut self,
        expression: &Expression,
        locals: &Locals,
    ) -> Option<(Option<LookupId>, Vec<usize>)> {
        expression.reference_name()?;
        if local_reference(expression, locals).is_some() {
            return None;
        }
        match self.plan_lookup(expression) {
            PlannedLookup::Fixed(Target::Family(family)) => Some((None, vec![family.0])),
            PlannedLookup::Fixed(_) => None,
            PlannedLookup::Epoch(lookup) => {
                let families = self
                    .lookup
                    .arms(lookup)
                    .iter()
                    .map(|arm| match arm.target {
                        Target::Family(family) => Some(family.0),
                        _ => None,
                    })
                    .collect::<Option<BTreeSet<_>>>()?;
                (!families.is_empty()).then(|| (Some(lookup), families.into_iter().collect()))
            }
        }
    }

    fn static_application(
        &mut self,
        callee: &Expression,
        arguments: &[Expression],
        locals: &Locals,
        site: usize,
        tail: bool,
    ) -> Option<String> {
        let (lookup, families) = self.global_families(callee, locals)?;
        let syntax: Vec<_> = arguments
            .iter()
            .map(|argument| {
                ArgumentSyntax::from_expression(argument, |name| locals.contains_key(name))
            })
            .collect();
        let mut plans = Vec::new();
        for family in families {
            let candidates = &self.lookup.families()[family];
            let plan = self.static_calls.intern(
                family,
                candidates,
                &syntax,
                &self.catalog,
                &self.layouts,
                tail,
            )?;
            plans.push((family, plan));
        }
        let arguments = arguments
            .iter()
            .map(|argument| self.evaluate(argument, locals))
            .collect::<Vec<_>>()
            .join(", ");
        let Some(lookup) = lookup else {
            return Some(format!(
                "static_call_{}::<{tail}>(source_file, [{arguments}], {site})",
                plans[0].1
            ));
        };
        let name = callee.reference_name()?.to_string();
        let start = callee.annotation.span.start;
        let mut code = format!(
            "{{\nlet LookupTarget::Family(family) = lookup_{}(evaluation_epoch()) else {{ fail_unknown({start}, {name:?}) }};\n\
             let args = [{arguments}];\nmatch family {{\n",
            lookup.0,
        );
        for (family, plan) in plans {
            writeln!(
                code,
                "{family} => static_call_{plan}::<{tail}>(source_file, args, {site}),"
            )
            .unwrap();
        }
        code.push_str("_ => unreachable!(),\n}\n}");
        Some(code)
    }

    fn static_bare(
        &mut self,
        reference: &Expression,
        locals: &Locals,
        tail: bool,
    ) -> Option<String> {
        let (lookup, families) = self.global_families(reference, locals)?;
        let name = reference.reference_name()?;
        let force = infinitive_stem(&name.name).is_none();
        let instrumental = reference.annotation.case == Case::Instrumental;
        let name = name.to_string();
        let site = reference.annotation.span.start;
        let mut code = if let Some(lookup) = lookup {
            format!(
                "{{\nlet LookupTarget::Family(family) = lookup_{}(evaluation_epoch()) else {{ fail_unknown({site}, {name:?}) }};\nmatch family {{\n",
                lookup.0,
            )
        } else {
            String::new()
        };
        for family in families {
            let candidates = &self.lookup.families()[family];
            let evaluates = force
                && candidates.iter().any(|&id| {
                    let definition = self.catalog.definition(id);
                    definition.domains.is_empty()
                        && (!instrumental || definition.kind == DefinitionKind::Constructor)
                });
            let result = if evaluates {
                let plan = self.static_calls.intern(
                    family,
                    candidates,
                    &[],
                    &self.catalog,
                    &self.layouts,
                    tail,
                )?;
                format!("static_call_{plan}::<{tail}>(source_file, [], {site})")
            } else {
                format!("Outcome::Return({})", self.new_callable(family))
            };
            if lookup.is_none() {
                return Some(result);
            }
            writeln!(code, "{family} => {result},").unwrap();
        }
        code.push_str("_ => unreachable!(),\n}\n}");
        Some(code)
    }

    fn branches(
        &mut self,
        clauses: &[Clause],
        subject: Option<&str>,
        locals: &Locals,
        site: &str,
        tail: bool,
    ) -> String {
        let mut output = String::new();
        for clause in clauses {
            let mut locals = locals.clone();
            let mut tests = Vec::new();
            let mut captures = String::new();
            if let Some(subject) = subject {
                let subject = format!("&{subject}");
                self.pattern(
                    &clause.pattern,
                    &subject,
                    &mut locals,
                    &mut tests,
                    &mut captures,
                );
            } else if !matches!(clause.pattern.kind, PatternKind::Wildcard) {
                continue;
            }
            if tests.iter().any(|condition| condition == "false") {
                continue;
            }
            let body = self.outcome(&clause.body, &locals, tail);
            if tests.is_empty() {
                writeln!(output, "{{\n{captures}{body}\n}}").unwrap();
                return output;
            }
            writeln!(
                output,
                "if {} {{\n{captures}{body}\n}} else",
                tests.join(" &&\n")
            )
            .unwrap();
        }
        writeln!(output, "{{ fail_no_matching_clause({site}) }}").unwrap();
        output
    }

    fn pattern(
        &mut self,
        pattern: &Pattern,
        subject: &str,
        locals: &mut Locals,
        tests: &mut Vec<String>,
        captures: &mut String,
    ) {
        match &pattern.kind {
            PatternKind::Wildcard => {}
            PatternKind::Variable(name) => {
                let local = self.local();
                writeln!(captures, "let {local} = {subject};").unwrap();
                locals.insert(name.clone(), Local::unknown(format!("(*{local})")));
            }
            PatternKind::Literal(value) => {
                let (variant, _) = dynamic_values::primitive_layout(value.primitive_type());
                let value = super::literal(value);
                tests.push(format!(
                    "matches!({subject}, Datum::{variant}(actual) if *actual == {value})"
                ));
            }
            PatternKind::Constructor(name, children) => {
                let cases = children
                    .iter()
                    .map(|child| child.annotation.case)
                    .collect::<Vec<_>>();
                let layouts = self.layouts.pattern_layouts(name, &cases);
                if layouts.is_empty() {
                    tests.push("false".to_owned());
                    return;
                }
                let node = self.local();
                tests.push(format!("let Some({node}) = ({subject}).node()"));
                if children.is_empty() {
                    let choices = layouts
                        .iter()
                        .map(|(tag, _)| tag.to_string())
                        .collect::<Vec<_>>()
                        .join(" | ");
                    tests.push(format!("matches!({node}.tag, {choices})"));
                    return;
                }
                let variables: Vec<_> = children.iter().map(|_| self.local()).collect();
                let mut projection = format!(
                    "let Some([{}]) = (match {node}.tag {{",
                    variables.join(", ")
                );
                for (tag, fields) in layouts {
                    let fields = fields
                        .iter()
                        .map(|field| format!("&{node}.fields[{field}]"))
                        .collect::<Vec<_>>();
                    write!(projection, "{tag} => Some([{}]),", fields.join(", ")).unwrap();
                }
                projection.push_str("_ => None })");
                tests.push(projection);
                for (child, variable) in children.iter().zip(variables) {
                    self.pattern(child, &variable, locals, tests, captures);
                }
            }
            PatternKind::List(children) => {
                let mut rest = subject.to_owned();
                for child in children {
                    let node = self.local();
                    let first = self.local();
                    let tail = self.local();
                    tests.push(format!("let Some({node}) = ({rest}).node() && {node}.cons"));
                    tests.push(format!("let [{first}, {tail}] = {node}.fields"));
                    self.pattern(child, &first, locals, tests, captures);
                    rest = tail;
                }
                tests.push(format!("({rest}).node().is_some_and(|node| node.empty)"));
            }
        }
    }

    fn local(&mut self) -> String {
        let local = self.local;
        self.local += 1;
        format!("local_{local}")
    }
}

fn entry_arguments(arity: usize) -> (String, String) {
    // Tail producers use the buffer variant for the supplied arity.
    match inline_argument_variant(arity) {
        Some("Empty") => (
            "let ArgumentBuffer::Empty = args else { unreachable!() };".into(),
            "[]".into(),
        ),
        Some(variant) => (
            format!("let ArgumentBuffer::{variant}(values) = args else {{ unreachable!() }};"),
            "values".into(),
        ),
        None => (String::new(), format!("args.into_array::<{arity}>()")),
    }
}

fn local_reference<'a>(expression: &Expression, locals: &'a Locals) -> Option<&'a Local> {
    reference_names(expression)
        .iter()
        .find_map(|name| locals.get(name))
}

fn admits_callable(ty: &Type) -> bool {
    // A function body can rely on the shape checked by its call selector.
    match &ty.kind {
        TypeKind::Primitive(_) | TypeKind::Named(_) => false,
        TypeKind::Application(head, _) => admits_callable(head),
        TypeKind::Variable(_) | TypeKind::Rigid(_) | TypeKind::Function(..) => true,
    }
}
