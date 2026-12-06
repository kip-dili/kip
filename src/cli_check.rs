//! Check an entry module without running it.

use std::collections::HashMap;
use std::ffi::OsString;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use serde_json::{Value, json};

use crate::ast::{Case, Expression, ExpressionKind, Identifier, Statement};
use crate::engine::{Engine, Error, ErrorKind, Language, SourceStatement};
use crate::lexer::LexErrorKind;
use crate::parser::ParseErrorKind;
use crate::source::{LineIndex, Span};
use crate::typecheck::{
    CallTarget, Checked, OverloadFailure, Rejection, ResolvedCall, Term, TypeErrorKind,
};

const HELP: &str = "Usage: kip check [--json] [--no-prelude] [-I DIR] [--lang tr|en] FILE\n\
     Check a Kip module and its imports without running them.\n\
     --json writes one structured report with diagnostic codes, locations, and overload information.";

#[derive(Default)]
struct Options {
    input: PathBuf,
    include_dirs: Vec<PathBuf>,
    language: Language,
    no_prelude: bool,
    json: bool,
}

pub(crate) fn main(arguments: impl IntoIterator<Item = OsString>) -> ExitCode {
    let options = match options(arguments.into_iter()) {
        Ok(Some(options)) => options,
        Ok(None) => return ExitCode::SUCCESS,
        Err(error) => {
            eprintln!("kip check: {error}");
            return ExitCode::from(2);
        }
    };
    let mut inspection = Inspection::default();
    inspection.error = inspection.check(&options).err();
    if options.json {
        let mut output = io::stdout().lock();
        let report = inspection.report(options.language);
        let written = serde_json::to_writer(&mut output, &report)
            .map_err(io::Error::other)
            .and_then(|()| writeln!(output));
        if let Err(error) = written {
            eprintln!("kip check: {error}");
            return ExitCode::from(2);
        }
    } else if let Some(error) = &inspection.error {
        eprintln!("{}", error.localized(options.language));
    }
    if inspection.error.is_none() {
        ExitCode::SUCCESS
    } else {
        ExitCode::FAILURE
    }
}

fn options(mut args: impl Iterator<Item = OsString>) -> Result<Option<Options>, String> {
    let mut options = Options::default();
    let mut positional = false;
    while let Some(arg) = args.next() {
        if !positional {
            match arg.to_str() {
                Some("-h" | "--help") => {
                    println!("{HELP}");
                    return Ok(None);
                }
                Some("--") => positional = true,
                Some("--json") => options.json = true,
                Some("--no-prelude") => options.no_prelude = true,
                Some("-I") => options
                    .include_dirs
                    .push(args.next().ok_or("-I requires a directory")?.into()),
                Some("--lang") => {
                    options.language = match args.next().as_deref().and_then(|arg| arg.to_str()) {
                        Some("tr") => Language::Turkish,
                        Some("en") => Language::English,
                        _ => return Err("--lang requires tr or en".into()),
                    };
                }
                Some(arg) if arg.starts_with("-I") => options.include_dirs.push(arg[2..].into()),
                Some(arg) if arg.starts_with('-') => return Err(format!("unknown option {arg:?}")),
                _ => {
                    set_input(&mut options.input, arg)?;
                }
            }
        } else {
            set_input(&mut options.input, arg)?;
        }
    }
    if options.input.as_os_str().is_empty() {
        return Err("expected an input file (see --help)".into());
    }
    Ok(Some(options))
}

fn set_input(input: &mut PathBuf, path: OsString) -> Result<(), String> {
    if !input.as_os_str().is_empty() {
        return Err("expected one input file".into());
    }
    *input = path.into();
    Ok(())
}

#[derive(Default)]
struct Inspection {
    prelude: Vec<SourceStatement>,
    input: Vec<SourceStatement>,
    checked: Vec<Checked>,
    overload_failures: Vec<OverloadFailure>,
    error: Option<Error>,
}

impl Inspection {
    fn check(&mut self, options: &Options) -> Result<(), Error> {
        let mut engine = Engine::new(io::empty(), io::sink()).map_err(|error| Error {
            path: options.input.clone(),
            kind: ErrorKind::Io(error),
            source: None,
        })?;
        engine.include_dirs.clone_from(&options.include_dirs);
        engine.language = options.language;
        if !options.no_prelude {
            self.prelude = engine.prepare_prelude()?;
            let prelude = engine.check_with_report(&self.prelude, 0);
            if let Some(error) = prelude.error {
                self.overload_failures = prelude.overload_failures;
                return Err(error);
            }
        }
        self.input = engine.prepare_file(&options.input)?;
        let report = engine.check_with_report(&self.input, self.prelude.len());
        self.checked = report.checked;
        self.overload_failures = report.overload_failures;
        report.error.map_or(Ok(()), Err)
    }

    fn report(&self, language: Language) -> Value {
        let mut sources = Sources {
            units: self.prelude.iter().chain(&self.input).collect(),
            lines: HashMap::new(),
        };
        let diagnostics = self
            .error
            .iter()
            .map(|error| diagnostic(error, &self.overload_failures, &mut sources, language))
            .collect::<Vec<_>>();
        let mut calls = Vec::new();
        for (index, (unit, checked)) in self.input.iter().zip(&self.checked).enumerate() {
            let mut collect = SuccessfulCalls {
                unit: self.prelude.len() + index,
                sources: &mut sources,
                calls: checked.calls.iter().map(|call| (call.site, call)).collect(),
                stems: checked
                    .references
                    .iter()
                    .map(|reference| (reference.span, &reference.name))
                    .collect(),
                output: &mut calls,
            };
            match &unit.statement {
                Statement::Expression(expression)
                | Statement::Value {
                    value: expression, ..
                } => {
                    collect.expression(expression, &[]);
                }
                Statement::Function { clauses, .. } => {
                    for clause in clauses {
                        collect.expression(&clause.body, &[]);
                    }
                }
                _ => (),
            }
        }
        json!({"version": 1, "ok": self.error.is_none(), "diagnostics": diagnostics, "calls": calls})
    }
}

struct Sources<'a> {
    units: Vec<&'a SourceStatement>,
    lines: HashMap<&'a Path, LineIndex>,
}

impl Sources<'_> {
    fn location(&mut self, id: usize, span: Span) -> Option<Value> {
        let unit = self.units.get(id)?;
        let path = unit.path.as_path();
        let index = self
            .lines
            .entry(path)
            .or_insert_with(|| LineIndex::new(&unit.source));
        Some(location(path, Some((&unit.source, index, span))))
    }

    fn cases(&self, id: usize, declaration: Span) -> Vec<Case> {
        match self.units.get(id).map(|unit| &unit.statement) {
            Some(
                Statement::Function { parameters, .. }
                | Statement::PrimitiveFunction { parameters, .. },
            ) => parameters
                .iter()
                .map(|parameter| parameter.ty.annotation.case)
                .collect(),
            Some(Statement::Type { constructors, .. }) => constructors
                .iter()
                .find(|constructor| constructor.name.annotation.span == declaration)
                .map(|constructor| {
                    constructor
                        .fields
                        .iter()
                        .map(|field| field.annotation.case)
                        .collect()
                })
                .unwrap_or_default(),
            _ => Vec::new(),
        }
    }
}

struct SuccessfulCalls<'a, 'b> {
    unit: usize,
    sources: &'b mut Sources<'a>,
    calls: HashMap<usize, &'a ResolvedCall>,
    stems: HashMap<Span, &'a Identifier>,
    output: &'b mut Vec<Value>,
}

impl SuccessfulCalls<'_, '_> {
    fn expression(&mut self, expression: &Expression, arguments: &[Expression]) {
        match &expression.kind {
            ExpressionKind::Reference { .. } => self.reference(expression, arguments),
            ExpressionKind::Apply {
                function,
                arguments,
            } => {
                self.expression(function, arguments);
                for argument in arguments {
                    self.expression(argument, &[]);
                }
            }
            ExpressionKind::List(items) => {
                for item in items {
                    self.expression(item, &[]);
                }
            }
            ExpressionKind::Bind { value, .. } | ExpressionKind::Ascribe(_, value) => {
                self.expression(value, &[]);
            }
            ExpressionKind::Sequence(left, right) => {
                self.expression(left, &[]);
                self.expression(right, &[]);
            }
            ExpressionKind::Match { scrutinee, clauses } => {
                self.expression(scrutinee, &[]);
                for clause in clauses {
                    self.expression(&clause.body, &[]);
                }
            }
            ExpressionKind::Literal(_) => (),
        }
    }

    fn reference(&mut self, expression: &Expression, arguments: &[Expression]) {
        let site = std::ptr::from_ref(expression).addr();
        let Some(call) = self.calls.get(&site) else {
            return;
        };
        let CallTarget::Definition {
            unit,
            declaration,
            name,
            order,
        } = &call.target
        else {
            return;
        };
        let parameters = self.sources.cases(*unit, *declaration);
        debug_assert_eq!(parameters.len(), order.len());
        let mapping = mapping(&parameters, order, |index, inferred| {
            let argument = &arguments[index];
            let span = argument.annotation.span;
            let head = match &argument.kind {
                ExpressionKind::Apply { function, .. } => function.annotation.span,
                _ => span,
            };
            json!({
                "index": index,
                "location": self.sources.location(self.unit, span),
                "written_case": case_name(argument.annotation.case),
                "inferred_case": case_name(inferred),
                "stem": self.stems.get(&head).map(ToString::to_string),
            })
        });
        self.output.push(json!({
            "location": self.sources.location(self.unit, expression.annotation.span),
            "written_case": case_name(expression.annotation.case),
            "target": name.to_string(),
            "declaration": self.sources.location(*unit, *declaration),
            "result_type": term_text(&call.result),
            "mapping": mapping,
        }));
    }
}

fn mapping(
    cases: &[Case],
    order: &[Option<usize>],
    mut argument: impl FnMut(usize, Case) -> Value,
) -> Vec<Value> {
    cases
        .iter()
        .zip(order)
        .enumerate()
        .map(|(parameter, (&case, &index))| {
            json!({
                "parameter": parameter,
                "case": case_name(case),
                "argument": index.map(|index| argument(index, case)),
            })
        })
        .collect()
}

fn diagnostic(
    error: &Error,
    failures: &[OverloadFailure],
    sources: &mut Sources<'_>,
    language: Language,
) -> Value {
    let lines = error.source.as_deref().map(LineIndex::new);
    let locate = |span| {
        location(
            &error.path,
            error
                .source
                .as_deref()
                .zip(lines.as_ref())
                .zip(span)
                .map(|((source, lines), span)| (source, lines, span)),
        )
    };
    let (code, related, details) = match &error.kind {
        ErrorKind::Io(error) if error.kind() == io::ErrorKind::NotFound => {
            ("source.file_not_found", None, Value::Null)
        }
        ErrorKind::Io(_) => ("source.io", None, Value::Null),
        ErrorKind::ModuleMissing(relative) | ErrorKind::ImportMissing { relative, .. } => (
            "source.module_not_found",
            None,
            json!({"module": relative.display().to_string()}),
        ),
        ErrorKind::Parse(error) => (parse_code(&error.kind), None, parse_details(&error.kind)),
        ErrorKind::Type(error) => (
            type_code(&error.kind),
            error.related,
            type_details(&error.kind),
        ),
        ErrorKind::Evaluate(_) => ("runtime.evaluation", None, Value::Null),
    };
    let overload_failures = failures.iter().map(|failure| {
        let candidates = failure.candidates.iter().map(|candidate| {
            let (reason, cause) = match &candidate.reason {
                Rejection::Arity => ("too_many_arguments", Value::Null),
                Rejection::Cases => ("case_mismatch", Value::Null),
                Rejection::AmbiguousAccusative => ("ambiguous_accusative", Value::Null),
                Rejection::EffectfulInfinitive => ("effectful_infinitive_form", Value::Null),
                Rejection::PureContext => ("effectful_call_in_pure_context", Value::Null),
                Rejection::Type { argument, error } => {
                    let (reason, span) = if let Some(index) = argument {
                        let argument = failure.arguments[*index].0;
                        let span = if argument.start <= error.span.start && error.span.end <= argument.end {
                            error.span
                        } else {
                            argument
                        };
                        ("argument_check_failed", span)
                    } else {
                        ("result_type_mismatch", failure.span)
                    };
                    (reason, json!({
                        "code": type_code(&error.kind),
                        "message": error.to_string(),
                        "argument": argument,
                        "location": locate(Some(span)),
                        "details": type_details(&error.kind),
                    }))
                }
            };
            json!({
                "target": candidate.name.to_string(),
                "declaration": candidate.unit.and_then(|unit| sources.location(unit, candidate.declaration)),
                "signature": term_text(&candidate.signature),
                "parameter_cases": candidate.cases.iter().copied().map(case_name).collect::<Vec<_>>(),
                "mapping": candidate.order.as_ref().map(|order| {
                    mapping(&candidate.cases, order, |index, inferred| {
                        let (span, case) = failure.arguments[index];
                        json!({
                            "index": index,
                            "location": locate(Some(span)),
                            "written_case": case_name(case),
                            "inferred_case": case_name(inferred),
                        })
                    })
                }),
                "reason": reason,
                "cause": cause,
            })
        }).collect::<Vec<_>>();
        json!({
            "name": failure.name.to_string(),
            "location": locate(Some(failure.span)),
            "arguments": failure.arguments.iter().map(|&(span, case)| {
                json!({"location": locate(Some(span)), "written_case": case_name(case)})
            }).collect::<Vec<_>>(),
            "candidates": candidates,
        })
    }).collect::<Vec<_>>();
    json!({
        "code": code,
        "message": error.localized(language).to_string(),
        "location": locate(error.check_span()),
        "related": related.into_iter().map(|span| locate(Some(span))).collect::<Vec<_>>(),
        "details": details,
        "overload_failures": overload_failures,
    })
}

fn location(path: &Path, source: Option<(&str, &LineIndex, Span)>) -> Value {
    let range = source.map(|(source, lines, span)| {
        let endpoint = |byte: usize| {
            let byte = source.floor_char_boundary(byte.min(source.len()));
            let position = lines.position(source, byte);
            json!({"byte": byte, "line": position.line, "character": position.character})
        };
        json!({"start": endpoint(span.start), "end": endpoint(span.end)})
    });
    json!({"path": path.display().to_string(), "range": range})
}

fn case_name(case: Case) -> &'static str {
    match case {
        Case::Nominative => "nominative",
        Case::Accusative => "accusative",
        Case::Dative => "dative",
        Case::Locative => "locative",
        Case::Ablative => "ablative",
        Case::Genitive => "genitive",
        Case::Instrumental => "instrumental",
        Case::Conditional => "conditional",
        Case::Possessive => "possessive",
    }
}

fn parse_code(kind: &ParseErrorKind) -> &'static str {
    match kind {
        ParseErrorKind::Lex(error) => match error.kind {
            LexErrorKind::UnterminatedComment => "lex.unterminated_comment",
            LexErrorKind::UnterminatedLiteral(_) => "lex.unterminated_literal",
            LexErrorKind::InvalidEscape(_) => "lex.invalid_escape",
            LexErrorKind::InvalidLiteralCharacter(_) => "lex.invalid_literal_character",
            LexErrorKind::EmptyNumericSuffix => "lex.empty_numeric_suffix",
            LexErrorKind::InvalidNumber => "lex.invalid_number",
        },
        ParseErrorKind::Expected(_) => "parse.expected",
        ParseErrorKind::UnrecognizedWord { .. } => "parse.unrecognized_word",
        ParseErrorKind::NoNominative => "parse.no_nominative",
        ParseErrorKind::ImportCase => "parse.import_case",
        ParseErrorKind::InvalidConstructorSeparator => "parse.invalid_constructor_separator",
        ParseErrorKind::RepeatedPatternBinder(_) => "parse.repeated_pattern_binder",
        ParseErrorKind::RepeatedArgument => "parse.repeated_argument",
        ParseErrorKind::AmbiguousApplication { .. } => "parse.ambiguous_application",
    }
}

fn parse_details(kind: &ParseErrorKind) -> Value {
    match kind {
        ParseErrorKind::Expected(expected) => json!({"expected": expected}),
        ParseErrorKind::UnrecognizedWord { word, suggestions } => {
            json!({"word": word, "suggestions": suggestions})
        }
        ParseErrorKind::RepeatedPatternBinder(name) => json!({"name": name.to_string()}),
        ParseErrorKind::AmbiguousApplication { name, arities } => {
            json!({"name": name.to_string(), "arities": arities})
        }
        _ => Value::Null,
    }
}

fn type_code(kind: &TypeErrorKind) -> &'static str {
    match kind {
        TypeErrorKind::UnknownName(_) => "type.unknown_name",
        TypeErrorKind::UndefinedType(_) => "type.undefined_type",
        TypeErrorKind::NoOverload(_) => "type.no_overload",
        TypeErrorKind::NoConstructor(_) => "type.no_constructor",
        TypeErrorKind::Ascription { .. } => "type.ascription",
        TypeErrorKind::Argument { .. } => "type.argument",
        TypeErrorKind::Pattern { .. } => "type.pattern",
        TypeErrorKind::IncompatibleBranches => "type.incompatible_branches",
        TypeErrorKind::Nonexhaustive(_) => "type.nonexhaustive",
        TypeErrorKind::PureEffect => "type.pure_effect",
        TypeErrorKind::InvalidBinding => "type.invalid_binding",
        TypeErrorKind::InvalidReturnCase => "type.invalid_return_case",
        TypeErrorKind::UnimplementedPrimitive(_) => "type.unimplemented_primitive",
    }
}

fn type_details(kind: &TypeErrorKind) -> Value {
    match kind {
        TypeErrorKind::Ascription { expected, found }
        | TypeErrorKind::Argument { expected, found } => {
            json!({"expected": term_text(expected), "found": term_text(found)})
        }
        TypeErrorKind::Pattern {
            constructor,
            expected,
            found,
        } => {
            json!({
                "constructor": constructor.to_string(),
                "expected": term_text(expected),
                "found": term_text(found),
            })
        }
        TypeErrorKind::UnknownName(name)
        | TypeErrorKind::UndefinedType(name)
        | TypeErrorKind::NoOverload(name)
        | TypeErrorKind::NoConstructor(name)
        | TypeErrorKind::UnimplementedPrimitive(name) => json!({"name": name.to_string()}),
        TypeErrorKind::Nonexhaustive(missing) => json!({"missing": missing}),
        _ => Value::Null,
    }
}

fn term_text(term: &Term) -> String {
    match term {
        Term::Arrow(domain, image) => {
            let domain_text = term_text(domain);
            let image_text = term_text(image);
            if matches!(domain.as_ref(), Term::Arrow(..)) {
                format!("({domain_text}) -> {image_text}")
            } else {
                format!("{domain_text} -> {image_text}")
            }
        }
        _ => term.to_string(),
    }
}
