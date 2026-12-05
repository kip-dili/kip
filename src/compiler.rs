//! Command-line driver for Kip's native compiler on x86-64 Linux.
mod sdk;
mod standalone;

use sdk::Sdk;
use std::ffi::{OsStr, OsString};
use std::fs::{self, OpenOptions};
use std::hash::{DefaultHasher, Hash, Hasher};
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, ExitCode};

use crate::engine::{Engine, Error, Language, SourceStatement};
use crate::runtime::native;

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

const HELP: &str = "Usage: kipc [--no-prelude] [-I DIR] [-o FILE] [--emit=rust|standalone-rust|typed-rust] [--runtime PATH] [--lang tr|en] FILE\n\
     Compile a Kip module to an x86-64 Linux executable.\n\
     --emit=rust writes the generated Rust source. Omit -o to emit it on stdout.\n\
     --emit=standalone-rust writes self-contained Rust for use with rustc alone.\n\
     --emit=typed-rust writes specialized Rust for the experimental typed subset.\n\
     --runtime selects the matching libkip.rlib or its Cargo profile directory.\n\
     KIPC_RUNTIME and KIPC_RUSTC override the default link-time runtime and compiler.";

#[derive(Clone, Copy, Default, PartialEq, Eq)]
enum Format {
    #[default]
    Executable,
    LinkedRust,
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
    runtime: Option<PathBuf>,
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
                Some("--emit=rust") => {
                    result.format = Format::LinkedRust;
                    continue;
                }
                Some("--emit=standalone-rust") => {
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
                Some("--runtime") => {
                    result.runtime = Some(args.next().ok_or("--runtime requires a path")?.into());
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
    let emit_rust = || {
        if options.format == Format::TypedRust {
            return standalone::rust(&prelude, &input);
        }
        let units: Vec<_> = prelude.iter().chain(&input).cloned().collect();
        Ok(if options.format == Format::StandaloneRust {
            native::standalone_rust(&units, &options.input, options.language)
        } else {
            native::rust(&units, &options.input, options.language)
        })
    };
    if options.format != Format::Executable && options.output.is_none() {
        let rust = emit_rust()?;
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
    let deliverable = if options.format != Format::Executable {
        fs::write(&source, emit_rust()?)?;
        source
    } else {
        let executable = directory.path().join("program");
        let linker = Linker::new(options)?;
        let cached = linker.prelude(&prelude)?;
        let rust = if let Some((_, slots)) = &cached {
            native::linked_rust(&input, &options.input, options.language, Some(*slots))
        } else {
            prelude.extend(input);
            native::rust(&prelude, &options.input, options.language)
        };
        fs::write(&source, rust)?;
        let mut command = linker.command("kip_program", &source, &executable);
        if let Some((library, _)) = cached {
            extern_library(&mut command, "kip_prelude", &library);
        }
        linker.run(&mut command)?;
        executable
    };
    fs::rename(deliverable, &output)?;
    Ok(())
}

struct Linker {
    rustc: OsString,
    sdk: Sdk,
}

impl Linker {
    fn new(options: &Options) -> Result<Self> {
        let rustc = std::env::var_os("KIPC_RUSTC").unwrap_or_else(|| {
            let built = Path::new(env!("KIPC_BUILT_RUSTC"));
            if built.is_file() {
                built.as_os_str().to_owned()
            } else {
                "rustc".into()
            }
        });
        let sdk = Sdk::locate(options, &rustc)?;
        Ok(Self { rustc, sdk })
    }

    fn command(&self, crate_name: &str, source: &Path, output: &Path) -> Command {
        let mut command = Command::new(&self.rustc);
        command
            .args([
                "--crate-name",
                crate_name,
                "--edition=2024",
                "-O",
                "--target",
                env!("KIPC_TARGET"),
            ])
            .arg(source)
            .arg("-o")
            .arg(output);
        for directory in &self.sdk.dependencies {
            let mut dependency = OsString::from("dependency=");
            dependency.push(directory);
            command.arg("-L").arg(dependency);
        }
        extern_library(&mut command, "kip", &self.sdk.library);
        command
    }

    fn run(&self, command: &mut Command) -> Result<()> {
        let status = command.status().map_err(|error| {
            format!(
                "could not start Rust code generator {:?}: {error}",
                self.rustc
            )
        })?;
        if !status.success() {
            return Err(format!("native code generation failed ({status})").into());
        }
        Ok(())
    }

    fn prelude(&self, units: &[SourceStatement]) -> Result<Option<(PathBuf, usize)>> {
        let Ok(cache) = sdk::cache_dir() else {
            return Ok(None);
        };
        if units.is_empty() {
            return Ok(None);
        }
        let (source, slots) = native::prelude_rust(units);
        let version = Command::new(&self.rustc).arg("-vV").output()?;
        if !version.status.success() {
            return Err("could not identify the Rust compiler for the prelude".into());
        }

        let mut key = DefaultHasher::new();
        "kipc-prelude-edition2024-opt2".hash(&mut key);
        source.hash(&mut key);
        version.stdout.hash(&mut key);
        fs::read(&self.sdk.library)?.hash(&mut key);
        let directory = cache.join(format!("prelude-{:016x}", key.finish()));
        if fs::create_dir_all(&directory).is_err() {
            return Ok(None);
        }
        let library = directory.join("libkip_prelude.rlib");
        if library.is_file() {
            return Ok(Some((library, slots)));
        }

        let lock = OpenOptions::new()
            .create(true)
            .truncate(false)
            .write(true)
            .open(directory.join("build.lock"))?;
        lock.lock()?;
        // Another invocation may have populated the cache while waiting.
        if !library.is_file() {
            let staging = tempfile::tempdir_in(&directory)?;
            let input = staging.path().join("prelude.rs");
            let output = staging.path().join("libkip_prelude.rlib");
            fs::write(&input, source)?;
            self.run(
                self.command("kip_prelude", &input, &output)
                    .args(["--crate-type", "rlib"]),
            )?;
            fs::rename(output, &library)?;
        }
        Ok(Some((library, slots)))
    }
}

fn extern_library(command: &mut Command, name: &str, library: &Path) {
    let mut argument = OsString::from(format!("{name}="));
    argument.push(library);
    command.arg("--extern").arg(argument);
}
