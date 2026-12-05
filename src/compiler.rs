//! Command-line driver for Kip's native compiler on x86-64 Linux.
mod standalone;

use std::ffi::OsStr;
use std::fs;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, ExitCode};

use crate::engine::{Engine, Error, Language};
use crate::runtime::emit;

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

const HELP: &str = "Usage: kipc [--no-prelude] [-I DIR] [-o FILE] [--emit=rust|standalone-rust|typed-rust] [--lang tr|en] FILE\n\
     Compile a Kip module to an x86-64 Linux executable.\n\
     --emit=rust and --emit=standalone-rust write self-contained Rust. Omit -o for stdout.\n\
     --emit=typed-rust writes specialized Rust for the experimental typed subset.\n\
     KIPC_RUSTC selects the Rust compiler used to build an executable.";

#[derive(Clone, Copy, Default, PartialEq, Eq)]
enum Format {
    #[default]
    Executable,
    StandaloneRust,
    TypedRust,
}

#[derive(Default)]
struct Options {
    input: PathBuf,
    output: Option<PathBuf>,
    include_dirs: Vec<PathBuf>,
    no_prelude: bool,
    format: Format,
    language: Language,
}

pub fn main() -> ExitCode {
    match options() {
        Ok(None) => ExitCode::SUCCESS,
        Ok(Some(options)) => match compile(&options) {
            Ok(()) => ExitCode::SUCCESS,
            Err(error) => {
                if let Some(error) = error.downcast_ref::<Error>() {
                    eprintln!("{}", error.localized(options.language));
                } else {
                    eprintln!("kipc: {error}");
                }
                ExitCode::FAILURE
            }
        },
        Err(error) => {
            eprintln!("kipc: {error}");
            ExitCode::FAILURE
        }
    }
}

fn options() -> Result<Option<Options>> {
    let mut result = Options::default();
    let mut args = std::env::args_os().skip(1);
    let mut positional = false;
    while let Some(arg) = args.next() {
        if !positional {
            match arg.to_str() {
                Some("-h" | "--help") => {
                    println!("{HELP}");
                    return Ok(None);
                }
                Some("-V" | "--version") => {
                    println!("kipc {}", env!("CARGO_PKG_VERSION"));
                    return Ok(None);
                }
                Some("--") => {
                    positional = true;
                    continue;
                }
                Some("--no-prelude") => {
                    result.no_prelude = true;
                    continue;
                }
                Some("--emit=rust" | "--emit=standalone-rust") => {
                    result.format = Format::StandaloneRust;
                    continue;
                }
                Some("--emit=typed-rust") => {
                    result.format = Format::TypedRust;
                    continue;
                }
                Some("-o" | "--output") => {
                    result.output = Some(args.next().ok_or("-o requires an output path")?.into());
                    continue;
                }
                Some("-I") => {
                    result
                        .include_dirs
                        .push(args.next().ok_or("-I requires a directory")?.into());
                    continue;
                }
                Some("--lang") => {
                    result.language = match args.next().as_deref().and_then(OsStr::to_str) {
                        Some("tr") => Language::Turkish,
                        Some("en") => Language::English,
                        _ => return Err("--lang requires tr or en".into()),
                    };
                    continue;
                }
                Some(arg) if arg.starts_with('-') => {
                    return Err(format!("unknown option {arg:?}").into());
                }
                _ => (),
            }
        }
        if !result.input.as_os_str().is_empty() {
            return Err("expected one input file".into());
        }
        result.input = arg.into();
    }
    if result.input.as_os_str().is_empty() {
        return Err("expected an input file (see --help)".into());
    }
    Ok(Some(result))
}

fn compile(options: &Options) -> Result<()> {
    let mut engine = Engine::new(io::empty(), io::sink())?;
    engine.language = options.language;
    engine.include_dirs.clone_from(&options.include_dirs);
    let mut prelude = if options.no_prelude {
        Vec::new()
    } else {
        let prelude = engine.prepare_prelude()?;
        engine.check_statements(&prelude)?;
        prelude
    };
    let input = engine.prepare_file(&options.input)?;
    engine.check_statements(&input)?;
    let rust = if options.format == Format::TypedRust {
        standalone::rust(&prelude, &input, &options.input, options.language)?
    } else {
        let prelude_count = prelude.len();
        prelude.extend(input);
        let reachable = emit::reachable_names(&prelude);
        let typed = standalone::specializations(&prelude, prelude_count, &reachable);
        emit::standalone_rust(
            &prelude,
            &options.input,
            options.language,
            &reachable,
            typed.as_ref(),
        )
    };
    if options.format != Format::Executable && options.output.is_none() {
        io::stdout().lock().write_all(rust.as_bytes())?;
        return Ok(());
    }
    let output = options.output.clone().unwrap_or_else(|| {
        options
            .input
            .with_extension(if options.input.extension() == Some(OsStr::new("kip")) {
                ""
            } else {
                "out"
            })
    });
    let absolute_input = fs::canonicalize(&options.input)?;
    if fs::canonicalize(&output).is_ok_and(|path| path == absolute_input) {
        return Err("output path resolves to the input file".into());
    }
    let parent = output
        .parent()
        .filter(|parent| !parent.as_os_str().is_empty())
        .unwrap_or(Path::new("."));
    let directory = tempfile::Builder::new()
        .prefix(".kipc-")
        .tempdir_in(parent)?;
    let source = directory.path().join("program.rs");
    fs::write(&source, rust)?;
    let deliverable = if options.format == Format::Executable {
        let executable = directory.path().join("program");
        build_executable(&source, &executable)?;
        executable
    } else {
        source
    };
    fs::rename(deliverable, &output)?;
    Ok(())
}

fn build_executable(source: &Path, output: &Path) -> Result<()> {
    let rustc = std::env::var_os("KIPC_RUSTC").unwrap_or_else(|| {
        let built = Path::new(env!("KIPC_BUILT_RUSTC"));
        if built.is_file() {
            built.as_os_str().to_owned()
        } else {
            "rustc".into()
        }
    });
    let status = Command::new(&rustc)
        .args([
            "--crate-name",
            "kip_program",
            "--edition=2024",
            "-O",
            "--target",
            env!("KIPC_TARGET"),
        ])
        .arg(source)
        .arg("-o")
        .arg(output)
        .status()
        .map_err(|error| format!("could not start Rust code generator {rustc:?}: {error}"))?;
    if !status.success() {
        return Err(format!("native code generation failed ({status})").into());
    }
    Ok(())
}
