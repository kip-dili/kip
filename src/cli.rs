use std::env;
use std::ffi::OsString;
use std::io::{self, BufRead, IsTerminal, Write};
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use crate::ast::{Case, ExpressionKind};
use crate::codegen::{javascript, javascript_modules};
use crate::engine::{Engine, Error, ErrorKind, Language};
use crate::names::{infinitive_stem, reference_names};
use crate::parser::Parser;
use crate::render::Renderer;
use crate::typecheck::FunctionHeader;

#[derive(Debug, Default, Clone, Copy)]
enum Mode {
    #[default]
    Repl,
    Test,
    Exec,
    JavaScript,
    JavaScriptModules,
    Build,
}

#[derive(Default)]
struct Options {
    mode: Mode,
    no_prelude: bool,
    include_dirs: Vec<PathBuf>,
    files: Vec<String>,
    out_dir: Option<PathBuf>,
    language: Language,
}

pub fn main(playground: bool) -> ExitCode {
    let mut arguments = env::args_os().skip(1).peekable();
    if !playground {
        match arguments.peek().and_then(|argument| argument.to_str()) {
            Some("compile") => {
                arguments.next();
                return compile_command(arguments);
            }
            Some("fmt") => {
                arguments.next();
                return crate::formatter::main(arguments);
            }
            Some("check") => {
                arguments.next();
                return crate::cli_check::main(arguments);
            }
            _ => (),
        }
    }
    let options = match options(
        playground,
        arguments.map(|argument| argument.into_string().unwrap()),
    ) {
        Ok(Some(options)) => options,
        Ok(None) => return ExitCode::SUCCESS,
        Err(error) => {
            eprintln!("{error}");
            return ExitCode::FAILURE;
        }
    };
    let language = options.language;
    match run(options) {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            if let Some(error) = error.downcast_ref::<Error>() {
                eprintln!("{}", error.localized(language));
            } else {
                eprintln!("{error}");
            }
            ExitCode::FAILURE
        }
    }
}

#[cfg(all(target_arch = "x86_64", target_os = "linux"))]
fn compile_command(arguments: impl Iterator<Item = OsString>) -> ExitCode {
    crate::compiler::main(arguments)
}

#[cfg(not(all(target_arch = "x86_64", target_os = "linux")))]
fn compile_command(_: impl Iterator<Item = OsString>) -> ExitCode {
    eprintln!("kip compile requires an x86-64 Linux host");
    ExitCode::FAILURE
}

fn run(options: Options) -> Result<(), Box<dyn std::error::Error>> {
    let input = io::stdin();
    let output = io::stdout();
    let interactive = input.is_terminal() && output.is_terminal();
    let mut engine = Engine::new(input.lock(), output.lock())?;
    engine.include_dirs = options.include_dirs;
    engine.language = options.language;
    let needs_file = options
        .language
        .text("En az bir dosya gerekli.", "Expected at least one file.");
    if matches!(options.mode, Mode::JavaScript | Mode::JavaScriptModules) {
        let entry = options.files.last().ok_or(needs_file)?;
        let mut statements = if options.no_prelude {
            Vec::new()
        } else {
            engine.prepare_prelude()?
        };
        for file in &options.files {
            statements.extend(engine.prepare_file(Path::new(file))?);
        }
        engine.check_statements(&statements)?;
        if matches!(options.mode, Mode::JavaScript) {
            engine
                .runtime
                .output()
                .write_all(javascript(&statements, entry).as_bytes())?;
        } else {
            let destination = options
                .out_dir
                .ok_or("--codegen js-modules requires --outdir")?;
            javascript_modules(&destination, &statements, entry)?;
        }
        return Ok(());
    }
    if !options.no_prelude {
        engine.prelude()?;
    }
    match options.mode {
        Mode::Test | Mode::Repl => {
            if matches!(options.mode, Mode::Test) && options.files.is_empty() {
                return Err(needs_file.into());
            }
            for file in &options.files {
                engine.file(Path::new(file), true)?;
            }
            if matches!(options.mode, Mode::Repl) {
                repl(&mut engine, interactive)?;
            }
        }
        Mode::Exec => {
            let Some(entry) = options.files.first().cloned() else {
                return Err(needs_file.into());
            };
            engine.runtime.args = options.files;
            engine.file(Path::new(&entry), false)?;
        }
        Mode::Build => {
            if options.files.is_empty() {
                return Err(options
                    .language
                    .text(
                        "En az bir dosya veya dizin bekleniyor.",
                        "Expected at least one file or directory.",
                    )
                    .into());
            }
            for path in &options.files {
                let mut files = Vec::new();
                collect_sources(Path::new(path), true, &mut files)?;
                files.sort_unstable();
                for file in files {
                    engine.build_file(&file)?;
                }
            }
        }
        Mode::JavaScript | Mode::JavaScriptModules => unreachable!(),
    }
    Ok(())
}

fn options(
    playground: bool,
    mut arguments: impl Iterator<Item = String>,
) -> Result<Option<Options>, Box<dyn std::error::Error>> {
    let mode = if playground { Mode::Exec } else { Mode::Repl };
    let mut options = Options {
        mode,
        ..Options::default()
    };
    while let Some(argument) = arguments.next() {
        match argument.as_str() {
            "-h" | "--help" => {
                println!(
                    "Kip\n  kip [--exec | --test | --codegen js|js-modules] [--no-prelude] [-I DIR] [FILE...]"
                );
                if !playground {
                    println!("  kip compile [OPTIONS] FILE");
                    println!("  kip fmt [--check] [FILE...]");
                    println!("  kip check [--json] [OPTIONS] FILE");
                }
                return Ok(None);
            }
            "-V" | "--version" => {
                println!("Kip {}", env!("CARGO_PKG_VERSION"));
                return Ok(None);
            }
            "--exec" => options.mode = Mode::Exec,
            "--test" => options.mode = Mode::Test,
            "--build" => options.mode = Mode::Build,
            "--codegen" => {
                options.mode = match arguments.next().as_deref() {
                    Some("js") => Mode::JavaScript,
                    Some("js-modules") => Mode::JavaScriptModules,
                    _ => return Err("Expected js or js-modules after --codegen".into()),
                }
            }
            "--outdir" => {
                options.out_dir = Some(
                    arguments
                        .next()
                        .ok_or("Missing directory after --outdir")?
                        .into(),
                )
            }
            "--no-prelude" => options.no_prelude = true,
            "--lang" => {
                let lang = arguments.next().ok_or("Missing language after --lang")?;
                options.language = match lang.as_str() {
                    "tr" => Language::Turkish,
                    "en" => Language::English,
                    _ => return Err(format!("Unknown language: {lang}").into()),
                };
            }
            "-I" => options
                .include_dirs
                .push(arguments.next().ok_or("Missing directory after -I")?.into()),
            "--" => {
                options.files.extend(arguments);
                break;
            }
            text if text.starts_with("-I") => options.include_dirs.push(text[2..].into()),
            text if text.starts_with('-') => return Err(format!("Unknown option: {text}").into()),
            _ => {
                options.files.push(argument);
                if matches!(options.mode, Mode::Exec) {
                    options.files.extend(arguments);
                    break;
                }
            }
        }
    }
    Ok(Some(options))
}

fn repl<I: BufRead, O: Write>(engine: &mut Engine<I, O>, interactive: bool) -> io::Result<()> {
    let language = engine.language;
    let mut line = String::new();
    if interactive {
        writeln!(engine.runtime.output(), "Kip {}", env!("CARGO_PKG_VERSION"))?;
    }
    loop {
        write!(engine.runtime.output(), "Kip> ")?;
        engine.runtime.output().flush()?;
        line.clear();
        if engine.runtime.input().read_line(&mut line)? == 0 {
            return Ok(());
        }
        let source = line.trim();
        match source {
            "" => continue,
            ":çık" | ":quit" => return Ok(()),
            ":modules" => {
                let paths: Vec<_> = engine
                    .modules()
                    .iter()
                    .map(|path| path.display().to_string())
                    .collect();
                for path in paths {
                    writeln!(engine.runtime.output(), "{path}")?;
                }
            }
            _ if source.starts_with(":up ") || source.starts_with(":name ") => {
                let word = source
                    .split_once(' ')
                    .map(|(_, word)| word)
                    .unwrap_or_default();
                for analysis in engine.dictionary.analyze(word) {
                    writeln!(engine.runtime.output(), "{analysis}")?;
                }
            }
            _ if source.starts_with(":down ") => {
                for surface in engine.dictionary.generate(&source[6..]) {
                    writeln!(engine.runtime.output(), "{surface}")?;
                }
            }
            ":functions" => {
                let mut signatures = engine
                    .checker
                    .all_headers()
                    .map(|header| {
                        repl_signature(
                            &mut Renderer::new(&mut engine.names),
                            header,
                            header.infinitive,
                        )
                    })
                    .collect::<Vec<_>>();
                signatures.sort_unstable();
                for signature in signatures {
                    writeln!(engine.runtime.output(), "{signature}")?;
                }
            }
            ":types" => {
                let mut types = engine
                    .context
                    .types
                    .keys()
                    .map(ToString::to_string)
                    .collect::<Vec<_>>();
                types.sort_unstable();
                for ty in types {
                    writeln!(engine.runtime.output(), "{ty}")?;
                }
            }
            _ if source.starts_with(":parse ") => {
                let source = &source[7..];
                let result = Parser::new(source).and_then(|mut parser| {
                    if source.ends_with('.') {
                        let mut context = engine.context.clone();
                        let statement = parser.next_statement(&mut engine.names, &mut context)?;
                        Ok(statement
                            .as_ref()
                            .map(crate::cli_debug::statement)
                            .unwrap_or_default())
                    } else {
                        let expression =
                            parser.expression(&mut engine.names, &mut engine.context)?;
                        Ok(crate::cli_debug::expression(&expression))
                    }
                });
                match result {
                    Ok(debug) => writeln!(engine.runtime.output(), "{debug}")?,
                    Err(error) => {
                        write_parse_error(engine.runtime.output(), source, &error, language)?
                    }
                }
            }
            _ if source.starts_with(":t ") => {
                type_command(engine, &source[3..])?;
            }
            _ if source.starts_with(":steps ") => {
                let source = &source[7..];
                let parsed = Parser::new(source)
                    .and_then(|parser| parser.expression(&mut engine.names, &mut engine.context));
                match parsed {
                    Ok(expression) => {
                        let head = match &expression.kind {
                            ExpressionKind::Apply { function, .. } => function.as_ref(),
                            _ => &expression,
                        };
                        if head
                            .reference_name()
                            .is_some_and(|identifier| infinitive_stem(&identifier.name).is_some())
                        {
                            continue;
                        }
                        match engine.runtime.trace(&expression, &mut engine.names) {
                            Ok(lines) => {
                                writeln!(engine.runtime.output(), "{}", lines.join("\n\n"))?
                            }
                            Err(error) if language == Language::English => {
                                writeln!(engine.runtime.output(), "{}", error.english())?
                            }
                            Err(error) => writeln!(engine.runtime.output(), "{error}")?,
                        }
                    }
                    Err(error) => {
                        write_parse_error(engine.runtime.output(), source, &error, language)?
                    }
                }
            }
            _ if source.ends_with('.') => {
                if let Err(error) = engine.statements(source, Path::new("Kip"), true) {
                    writeln!(engine.runtime.output(), "{}", error.localized(language))?;
                }
            }
            _ => match engine.expression(source) {
                Ok(value) if !matches!(value.as_ref(), crate::runtime::Value::Constructor { name, .. } if name.name.as_ref() == "bitimlik") =>
                {
                    let rendered = Renderer::new(&mut engine.names).value(&value);
                    writeln!(engine.runtime.output(), "{rendered}")?;
                }
                Ok(_) => (),
                Err(error) => match &error.kind {
                    ErrorKind::Parse(parse) => {
                        write_parse_error(engine.runtime.output(), source, parse, language)?
                    }
                    _ => writeln!(engine.runtime.output(), "{}", error.localized(language))?,
                },
            },
        }
    }
}

fn type_command<I: BufRead, O: Write>(engine: &mut Engine<I, O>, source: &str) -> io::Result<()> {
    let language = engine.language;
    let parsed = Parser::new(source)
        .and_then(|parser| parser.expression(&mut engine.names, &mut engine.context));
    match parsed {
        Err(error) => return write_parse_error(engine.runtime.output(), source, &error, language),
        Ok(expression) => {
            if let ExpressionKind::Reference { identifier, .. } = &expression.kind {
                let names = reference_names(&expression);
                let headers = names
                    .iter()
                    .flat_map(|name| engine.checker.headers(name))
                    .collect::<Vec<_>>();
                if !headers.is_empty() {
                    let infinitive = infinitive_stem(&identifier.name).is_some();
                    let ambiguous = !infinitive
                        && headers.len() > 1
                        && headers.iter().any(|header| header.infinitive);
                    if ambiguous {
                        let width = source.chars().count();
                        writeln!(
                            engine.runtime.output(),
                            "Tip hatası: ifade belirsiz. (satır 1, sütun 1 - satır 1, sütun {})",
                            width + 1
                        )?;
                        writeln!(engine.runtime.output(), "{source}\n{}", "^".repeat(width))?;
                        return Ok(());
                    }
                    let mut shown = std::collections::HashSet::new();
                    for header in headers {
                        let signature = repl_signature(
                            &mut Renderer::new(&mut engine.names),
                            header,
                            infinitive || header.infinitive,
                        );
                        if shown.insert(signature.clone()) {
                            writeln!(engine.runtime.output(), "{signature}")?;
                        }
                    }
                    return Ok(());
                }
            }
        }
    }
    match engine.expression_type(source) {
        Ok(result) => {
            if let Some(ty) = result.ty {
                let rendered = Renderer::new(&mut engine.names).type_text(
                    &ty.surface_type(),
                    Case::Nominative,
                    false,
                );
                let prefix = language.text("İfadenin tipi", "Expression type is");
                writeln!(engine.runtime.output(), "{prefix} {rendered}")?;
            }
        }
        Err(error) => writeln!(engine.runtime.output(), "{}", error.localized(language))?,
    }
    Ok(())
}

fn repl_signature(
    renderer: &mut Renderer<'_, '_>,
    header: &FunctionHeader,
    infinitive: bool,
) -> String {
    let signature = renderer.signature(&header.name, &header.parameters, infinitive);
    let (arguments, rendered_name) = signature
        .rsplit_once(' ')
        .map_or(("", signature.as_str()), |(args, name)| (args, name));
    let name = if infinitive {
        rendered_name.to_owned()
    } else {
        header.name.to_string()
    };
    let result = header.result.as_ref().map_or_else(
        || "dizge".into(),
        |ty| {
            renderer.type_text(
                ty,
                Case::Nominative,
                !matches!(ty.kind, crate::ast::TypeKind::Application(..)),
            )
        },
    );
    if arguments.is_empty() {
        format!("({name} {result})")
    } else {
        format!("{arguments} ({name} {result})")
    }
}

fn write_parse_error(
    out: &mut impl Write,
    source: &str,
    error: &crate::parser::ParseError,
    language: Language,
) -> io::Result<()> {
    let lines = crate::source::LineIndex::new(source);
    let position = lines.position(source, error.span.start);
    let row = source.lines().nth(position.line).unwrap_or_default();
    let line = position.line + 1;
    let column = position.character + 1;
    let end = lines.position(source, error.span.end);
    let width = end.character.saturating_sub(position.character).max(1);
    let heading = language.text("Sözdizim hatası", "Parse error");
    let message = match language {
        Language::Turkish => error.to_string(),
        Language::English => error.english(),
    };
    writeln!(
        out,
        "{heading}:\nKip:{line}:{column}:\n  |\n{line} | {row}\n  | {}{}\n{message}",
        " ".repeat(position.character),
        "^".repeat(width)
    )
}

fn collect_sources(path: &Path, explicit: bool, files: &mut Vec<PathBuf>) -> io::Result<()> {
    let metadata = std::fs::metadata(path)?;
    if metadata.is_dir() {
        for entry in std::fs::read_dir(path)? {
            let entry = entry?;
            let file_type = entry.file_type()?;
            if !file_type.is_symlink() {
                collect_sources(&entry.path(), false, files)?;
            }
        }
    } else if metadata.is_file()
        && (explicit || path.extension().is_some_and(|extension| extension == "kip"))
    {
        files.push(path.to_owned());
    }
    Ok(())
}
