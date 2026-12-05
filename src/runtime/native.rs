//! Runtime interface for ahead-of-time generated Kip programs.
#[cfg(all(
    kip_frontend,
    target_arch = "x86_64",
    target_os = "linux",
    not(kipc_sdk_only)
))]
mod emit;

#[cfg(all(
    kip_frontend,
    target_arch = "x86_64",
    target_os = "linux",
    not(kipc_sdk_only)
))]
pub(crate) use emit::{linked_rust, prelude_rust, rust, standalone_rust};

use std::ffi::OsString;
use std::io::{StdinLock, StdoutLock};
use std::path::PathBuf;
use std::process::ExitCode;
use std::sync::Arc;

use crate::source::{Language, display_location};

use super::*;

// The compiler checks for this exported marker in candidate runtime archives.
#[cfg(all(kip_frontend, target_arch = "x86_64", target_os = "linux"))]
pub static SDK_MARKER: &str = concat!("kipc-sdk:", env!("KIPC_SDK_ID"), ":");

pub type ValueRef = Rc<Value>;
pub type NativeResult<T> = std::result::Result<T, EvalError>;
pub type Function = fn(&mut dyn Machine, &[ValueRef], Span) -> NativeResult<Next>;

pub struct Next(pub(super) Flow);

impl Next {
    pub fn value(value: ValueRef) -> Self {
        Self(Flow::Value(value))
    }
}

pub struct CompiledArgument(Argument);
pub struct Arguments(ArgumentBuffer<Argument>);

pub fn argument(
    value: ValueRef,
    primary: Case,
    available: u16,
    flexible: bool,
) -> CompiledArgument {
    CompiledArgument(Argument {
        value,
        cases: ArgumentCases { primary, available },
        flexible,
    })
}

#[inline]
pub fn arguments<const N: usize>(values: [CompiledArgument; N]) -> Arguments {
    let mut values = values.into_iter().map(|item| item.0);
    Arguments(match N {
        0 => ArgumentBuffer::Empty,
        1 => ArgumentBuffer::One([values.next().unwrap()]),
        2 => ArgumentBuffer::Two([values.next().unwrap(), values.next().unwrap()]),
        3 => ArgumentBuffer::Three([
            values.next().unwrap(),
            values.next().unwrap(),
            values.next().unwrap(),
        ]),
        _ => ArgumentBuffer::Heap(values.collect()),
    })
}

pub trait Machine {
    fn global(
        &mut self,
        metadata: fn() -> &'static [Identifier],
        slot: Option<usize>,
        span: Span,
    ) -> NativeResult<ValueRef>;
    fn call(&mut self, function: &FunctionValue, args: Arguments, span: Span)
    -> NativeResult<Next>;
    fn force(&mut self, next: Next) -> NativeResult<ValueRef>;
}

impl<I: BufRead, O: Write> Machine for Runtime<I, O> {
    fn global(
        &mut self,
        metadata: fn() -> &'static [Identifier],
        slot: Option<usize>,
        span: Span,
    ) -> NativeResult<ValueRef> {
        self.resolve_cached_global(span, slot, || {
            let names = metadata();
            (&names[0], names)
        })
    }

    fn call(
        &mut self,
        function: &FunctionValue,
        args: Arguments,
        span: Span,
    ) -> NativeResult<Next> {
        let mut args = args.0;
        if let ArgumentBuffer::Two([left, right]) = &args
            && left.cases.primary != right.cases.primary
            && function.supplied.is_empty()
            && matches!(
                function.options[0].implementation,
                Implementation::Primitive
            )
            && let Some((definition, swap)) = exact_binary_primitive(
                function,
                (left.cases.primary, right.cases.primary),
                (&left.value, &right.value),
            )
        {
            let ArgumentBuffer::Two([left, right]) =
                std::mem::replace(&mut args, ArgumentBuffer::Empty)
            else {
                unreachable!("checked binary operands");
            };
            let inputs = if swap {
                [right.value, left.value]
            } else {
                [left.value, right.value]
            };
            return self
                .primitive(&definition.name, &inputs, span)
                .map(Next::value);
        }
        select_call(function, args, function.name(), span).map(Next)
    }

    fn force(&mut self, next: Next) -> NativeResult<ValueRef> {
        Runtime::force(self, next.0)
    }
}

pub fn callable(value: &Value, span: Span) -> NativeResult<&FunctionValue> {
    match value {
        Value::Function(function) => Ok(function),
        _ => Err(EvalError {
            span,
            kind: EvalErrorKind::ExpectedFunction,
        }),
    }
}

#[inline]
pub fn bare(
    value: ValueRef,
    case: Case,
    infinitive: bool,
    identifier: fn() -> &'static Identifier,
    span: Span,
) -> NativeResult<Next> {
    if let Value::Function(function) = value.as_ref()
        && function.evaluates_bare_case(case, infinitive)
    {
        select_call(function, ArgumentBuffer::Empty, identifier(), span).map(Next)
    } else {
        Ok(Next::value(value))
    }
}

#[inline]
pub fn bare_value(
    machine: &mut dyn Machine,
    value: ValueRef,
    case: Case,
    infinitive: bool,
    identifier: fn() -> &'static Identifier,
    span: Span,
) -> NativeResult<ValueRef> {
    if let Value::Function(function) = value.as_ref()
        && function.evaluates_bare_case(case, infinitive)
    {
        let next = select_call(function, ArgumentBuffer::Empty, identifier(), span)?;
        machine.force(Next(next))
    } else {
        Ok(value)
    }
}

pub fn binding_error(span: Span) -> NativeResult<Next> {
    Err(EvalError {
        span,
        kind: EvalErrorKind::BindingOutsideSequence,
    })
}

pub fn no_clause(span: Span) -> NativeResult<Next> {
    Err(EvalError {
        span,
        kind: EvalErrorKind::NoMatchingClause,
    })
}

pub fn captures(
    pattern: &Pattern,
    bindings: &[(Identifier, usize)],
    subject: Option<&ValueRef>,
    frame: &mut [Option<ValueRef>],
) -> bool {
    if matches!(pattern.kind, PatternKind::Wildcard) {
        return true;
    }
    subject.is_some_and(|subject| {
        match_pattern_with(pattern, subject, &mut |name, value| {
            let (_, slot) = bindings
                .iter()
                .find(|(bound, _)| bound == name)
                .expect("compiled capture has a frame slot");
            frame[*slot] = Some(Rc::clone(value));
        })
    })
}

pub fn identifier(qualifiers: &[&str], name: &str) -> Identifier {
    Identifier {
        qualifiers: qualifiers.iter().map(|part| Arc::from(*part)).collect(),
        name: Arc::from(name),
    }
}

pub fn integer(text: &str) -> Literal {
    Literal::Integer(text.parse().expect("generated integer literal"))
}

pub fn literal(value: Literal) -> ValueRef {
    literal_value(value)
}

pub fn make_list(items: Vec<ValueRef>) -> ValueRef {
    list(items)
}

fn path(bytes: &[u8]) -> PathBuf {
    #[cfg(unix)]
    {
        use std::os::unix::ffi::OsStringExt;
        PathBuf::from(OsString::from_vec(bytes.to_vec()))
    }
    #[cfg(not(unix))]
    {
        PathBuf::from(OsString::from(String::from_utf8_lossy(bytes).as_ref()))
    }
}

pub struct Program {
    runtime: Runtime<StdinLock<'static>, StdoutLock<'static>>,
    path: PathBuf,
    text: &'static str,
}

pub struct ProgramError {
    path: PathBuf,
    text: &'static str,
    error: EvalError,
}

impl ProgramError {
    fn localized(&self, language: Language) -> impl fmt::Display + '_ {
        struct Localized<'a>(&'a ProgramError, Language);
        impl fmt::Display for Localized<'_> {
            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                let error = self.0;
                if self.1 == Language::English {
                    return f.write_str(&error.error.english());
                }
                display_location(f, &error.path, Some((error.text, error.error.span)))?;
                error.error.fmt(f)
            }
        }
        Localized(self, language)
    }
}

impl Program {
    pub fn run(
        entry: &'static [u8],
        language: Language,
        initialize: fn(&mut Self) -> std::result::Result<(), ProgramError>,
    ) -> ExitCode {
        let mut runtime = Runtime::new(std::io::stdin().lock(), std::io::stdout().lock());
        runtime.args = std::iter::once(path(entry).to_string_lossy().into_owned())
            .chain(
                std::env::args_os()
                    .skip(1)
                    .map(|value| value.to_string_lossy().into_owned()),
            )
            .collect();
        let mut program = Self {
            runtime,
            path: path(entry),
            text: "",
        };
        match initialize(&mut program) {
            Ok(()) => ExitCode::SUCCESS,
            Err(error) => {
                eprintln!("{}", error.localized(language));
                ExitCode::FAILURE
            }
        }
    }

    pub fn source(&mut self, filename: &'static [u8], text: &'static str, bundled: bool) {
        self.path = path(filename);
        self.text = text;
        self.runtime.current_file =
            (!bundled && self.path.is_absolute()).then(|| self.path.clone());
    }

    pub fn function(&mut self, name: Identifier, arguments: Vec<Type>, body: Function) {
        self.runtime.register(Definition {
            name,
            arguments,
            implementation: Implementation::Native(body),
        });
    }

    #[cfg(not(kip_frontend))]
    pub fn invalidate_globals(&mut self) {
        // Preserve the cache invalidation of a pruned declaration.
        self.runtime.cached_globals.clear();
    }

    pub fn primitive(&mut self, name: Identifier, arguments: Vec<Type>) {
        self.runtime.register(Definition {
            name,
            arguments,
            implementation: Implementation::Primitive,
        });
    }

    pub fn constructor(&mut self, name: Identifier, ty: Identifier, arguments: Vec<Type>) {
        self.runtime.register(Definition {
            name,
            arguments,
            implementation: Implementation::Constructor(ty),
        });
    }

    pub fn evaluate(&mut self, body: Function) -> std::result::Result<ValueRef, ProgramError> {
        body(&mut self.runtime, &[], Span::default())
            .and_then(|next| self.runtime.force(next.0))
            .map_err(|error| ProgramError {
                path: self.path.clone(),
                text: self.text,
                error,
            })
    }

    pub fn value(
        &mut self,
        name: Identifier,
        body: Function,
    ) -> std::result::Result<(), ProgramError> {
        let value = self.evaluate(body)?;
        self.runtime.set_value(name, value);
        Ok(())
    }
}
