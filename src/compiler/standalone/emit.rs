use std::cell::Cell;
use std::collections::{BTreeMap, HashMap};
use std::fmt::Write as _;
use std::path::Path;

use crate::ast::{
    Clause, Expression, ExpressionKind, Identifier, Literal, Pattern, PatternKind, PrimitiveType,
    Statement, Type, TypeKind, argument_order,
};
use crate::engine::BUILTIN_ROOT;
use crate::typecheck::{CallTarget, Term};

use super::{Emitter, Result, unsupported};

type Locals = HashMap<Identifier, String>;
type Generics = BTreeMap<Identifier, String>;

struct SelfTailCall<'a> {
    unit: usize,
    parameters: &'a [String],
    emitted: Cell<bool>,
}

impl Emitter<'_> {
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
                for (index, constructor) in constructors.iter().enumerate() {
                    let fields = constructor
                        .fields
                        .iter()
                        .map(|field| self.ty(field, &mut generics))
                        .collect::<Result<Vec<_>>>()?;
                    writeln!(variants, "V{index}({}),", fields.join(", ")).unwrap();
                }
                if !generics.is_empty() {
                    let names = generic_names(&generics).join(", ");
                    writeln!(
                        variants,
                        "Marker(std::marker::PhantomData<fn() -> ({names},)>),"
                    )
                    .unwrap();
                }
                let generics = declare_generics(&generics);
                Ok(format!(
                    "\n// Kip type {}\nenum T{id}{generics} {{\n{variants}}}\n",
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
            ExpressionKind::Reference { .. } => self.call(expression, &[], locals, tail),
            ExpressionKind::Apply {
                function,
                arguments,
            } => {
                if matches!(function.kind, ExpressionKind::Reference { .. }) {
                    return self.call(function, arguments, locals, tail);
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
        let values = self.arguments(arguments, locals)?;
        match &selected.target {
            CallTarget::Local(name) => {
                let local = locals
                    .get(name)
                    .ok_or_else(|| unsupported(format!("local {name}")))?;
                if values.is_empty() {
                    Ok(format!("{local}.clone()"))
                } else {
                    Ok(self.invoke_callable(&format!("{local}.clone()"), &values))
                }
            }
            CallTarget::Value(name) => {
                let id = self.values.get(name).ok_or_else(|| unsupported(name))?;
                let message = format!("value {name} must be initialized");
                let value =
                    format!("VALUE_{id}.with(|cell| cell.get().expect({message:?}).clone())");
                Ok(self.invoke_callable(&value, &values))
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
                    let call = self.apply(*unit, name, &arranged, &selected.result)?;
                    self.curry(call, &names, &unbound, &selected.result)?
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
            format!("({function})(source_file, {argument})")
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
    ) -> Result<String> {
        let mut result = term;
        let mut domains = Vec::with_capacity(unbound.len());
        for _ in unbound {
            let Term::Arrow(domain, image) = result else {
                return Err(unsupported("the type of a partial application"));
            };
            let mut generics = Generics::new();
            let domain = self.ty(&domain.surface_type(), &mut generics)?;
            domains.push(if generics.is_empty() {
                domain
            } else {
                "_".into()
            });
            result = image;
        }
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
                "{{\n{captures}Rc::new(move |source_file: &str, {name}: {domain}| {{\n{body}\n}}) as Rc<dyn Fn(&str, _) -> _>\n}}"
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
                let input = parameters.first().map(|parameter| &parameter.ty.kind);
                primitive(name, args, input, result)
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
                Ok(format!("Rc<dyn Fn(&str, {domain}) -> {result}>"))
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
            "{list}.filter(|item| {predicate}(source_file, (*item).clone()))"
        )),
        ([], "herhangi", [list, predicate]) => Some(format!(
            "{list}.any(|item| {predicate}(source_file, (*item).clone()))"
        )),
        _ => None,
    }
}

fn declare_generics(generics: &Generics) -> String {
    if generics.is_empty() {
        return String::new();
    }
    let parameters = generic_names(generics)
        .into_iter()
        .map(|name| format!("{name}: Clone + 'static"))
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

fn primitive(
    name: &Identifier,
    args: &[String],
    input: Option<&TypeKind>,
    result: &Term,
) -> Result<String> {
    let spelling = name.to_string();
    match (spelling.as_str(), args) {
        ("eşitlik", [a, b]) => Ok(format!("{a} == {b}")),
        ("fark", [a, b]) if matches!(input, Some(TypeKind::Primitive(PrimitiveType::Integer))) => {
            Ok(format!("&{a} - &{b}"))
        }
        ("toplam", [a, b])
            if matches!(input, Some(TypeKind::Primitive(PrimitiveType::Integer))) =>
        {
            Ok(format!("&{a} + &{b}"))
        }
        ("fark", [a, b]) => Ok(format!("{a} - {b}")),
        ("toplam", [a, b]) => Ok(format!("{a} + {b}")),
        ("küçüklük", [a, b]) => Ok(format!("{a} < {b}")),
        ("küçük-eşitlik", [a, b]) => Ok(format!("{a} <= {b}")),
        ("büyüklük", [a, b]) => Ok(format!("{a} > {b}")),
        ("büyük-eşitlik", [a, b]) => Ok(format!("{a} >= {b}")),
        ("tam-sayı-hal", [value]) => Ok(format!("Integer::parse({value}.trim())")),
        ("satırlar", [value]) => Ok(format!(
            "List::from_vec({value}.split_terminator('\\n').map(Rc::<str>::from).collect())"
        )),
        ("kelimeler", [value]) => Ok(format!(
            "List::from_vec({value}.split_whitespace().map(Rc::<str>::from).collect())"
        )),
        ("oku", [path]) => Ok(format!("read_text(source_file, &{path})")),
        ("yaz", [value]) if matches!(result, Term::Named(name, _) if name.name.as_ref() == "bitim") => {
            Ok(format!("println!(\"{{}}\", {value})"))
        }
        _ => Err(unsupported(format!("primitive {name}"))),
    }
}
