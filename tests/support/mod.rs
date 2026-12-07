pub mod cli;
pub mod lsp;

use std::env;
use std::ffi::OsString;
use std::fs;
use std::io;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, ExitStatus};
use std::thread;
use std::time::{Duration, Instant};

use tempfile::TempDir;

pub type TestResult<T = ()> = Result<T, Box<dyn std::error::Error>>;

pub struct Suite {
    kip: OsString,
    lsp: OsString,
    node: OsString,
    cache: TempDir,
}

impl Suite {
    pub fn new() -> io::Result<Self> {
        Ok(Self {
            kip: binary("KIP_BIN", env!("CARGO_BIN_EXE_kip")),
            lsp: binary("KIP_LSP_BIN", env!("CARGO_BIN_EXE_kip-lsp")),
            node: binary("NODE_BIN", "node"),
            cache: tempfile::tempdir()?,
        })
    }

    fn command(&self, binary: &OsString, cwd: &Path) -> Command {
        let mut command = Command::new(binary);
        command.current_dir(cwd).env("KIP_RANDOM_SEED", "12345");
        // An isolated cache shared by the subprocesses in this suite.
        command.env("KIP_CACHE_DIR", self.cache.path());
        command
    }
}

fn binary(variable: &str, default: &str) -> OsString {
    let Some(value) = env::var_os(variable) else {
        return default.into();
    };
    // Resolve relative overrides before a subprocess enters its temporary directory.
    let path = Path::new(&value);
    if path.is_relative() && (path.components().count() > 1 || path.is_file()) {
        return std::path::absolute(path)
            .expect("current test directory")
            .into_os_string();
    }
    value
}

fn project_root() -> &'static Path {
    Path::new(env!("CARGO_MANIFEST_DIR"))
}

pub fn fixture_paths(group: &str, extension: &str) -> io::Result<Vec<PathBuf>> {
    let directory = Path::new("tests").join(group);
    let mut paths = Vec::new();
    for entry in fs::read_dir(project_root().join(&directory))? {
        let entry = entry?;
        let path = directory.join(entry.file_name());
        if path.extension().is_some_and(|value| value == extension) && entry.file_type()?.is_file()
        {
            paths.push(path);
        }
    }
    paths.sort_unstable();
    Ok(paths)
}

fn read_optional(path: &Path) -> io::Result<Option<String>> {
    match fs::read_to_string(path) {
        Ok(content) => Ok(Some(content)),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(error),
    }
}

fn copy_tree(source: &Path, target: &Path) -> io::Result<()> {
    fs::create_dir_all(target)?;
    for entry in fs::read_dir(source)? {
        let entry = entry?;
        let kind = entry.file_type()?;
        let output = target.join(entry.file_name());
        if kind.is_dir() {
            copy_tree(&entry.path(), &output)?;
        } else if kind.is_file()
            && !entry
                .path()
                .extension()
                .is_some_and(|ext| ext == "iz" || ext == "tmp")
        {
            fs::copy(entry.path(), output)?;
        }
    }
    Ok(())
}

struct ChildProcess(Child);

impl ChildProcess {
    fn wait(&mut self, timeout: Duration) -> io::Result<ExitStatus> {
        let start = Instant::now();
        loop {
            if let Some(status) = self.0.try_wait()? {
                return Ok(status);
            }
            if start.elapsed() >= timeout {
                return Err(io::Error::new(
                    io::ErrorKind::TimedOut,
                    "process did not exit",
                ));
            }
            thread::sleep(Duration::from_millis(5));
        }
    }
}

impl Drop for ChildProcess {
    fn drop(&mut self) {
        if !matches!(self.0.try_wait(), Ok(Some(_))) {
            let _ = self.0.kill();
            let _ = self.0.wait();
        }
    }
}
