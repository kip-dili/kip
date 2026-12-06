use std::ffi::OsString;
use std::fs;
use std::io::{Read, Seek, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};
use std::time::Duration;

use tempfile::TempDir;

use super::{ChildProcess, Suite, TestResult, copy_tree, project_root, read_optional};

struct Fixture<'a> {
    suite: &'a Suite,
    path: &'a Path,
    workspace: TempDir,
    environment: Vec<(String, String)>,
}

impl<'a> Fixture<'a> {
    fn new(suite: &'a Suite, path: &'a Path) -> TestResult<Self> {
        let workspace = tempfile::tempdir()?;
        let group = path.parent().expect("fixture is in a test group");
        copy_tree(&project_root().join(group), &workspace.path().join(group))?;
        copy_tree(&project_root().join("lib"), &workspace.path().join("lib"))?;
        let env_path = project_root().join(path.with_extension("env"));
        let mut environment = Vec::new();
        let env_text = read_optional(&env_path)?.unwrap_or_default();
        for (line, text) in split_lines(&env_text).enumerate() {
            let text = text.trim_start();
            if text.is_empty() || text.starts_with('#') {
                continue;
            }
            let (key, value) = text.split_once('=').ok_or_else(|| {
                format!("{}:{}: expected KEY=VALUE", env_path.display(), line + 1)
            })?;
            let key = key.trim();
            if key.is_empty() {
                return Err(
                    format!("{}:{}: empty environment key", env_path.display(), line + 1).into(),
                );
            }
            environment.push((key.to_owned(), value.to_owned()));
        }
        Ok(Self {
            suite,
            path,
            workspace,
            environment,
        })
    }

    fn sibling(&self, extension: &str) -> PathBuf {
        project_root().join(self.path.with_extension(extension))
    }

    fn command(&self, binary: &OsString) -> Command {
        let mut command = self.suite.command(binary, self.workspace.path());
        command.envs(self.environment.iter().map(|(key, value)| (key, value)));
        command
    }

    fn kip(&self) -> Command {
        self.command(&self.suite.kip)
    }

    fn node(&self) -> Command {
        self.command(&self.suite.node)
    }
}

pub fn golden(suite: &Suite, path: &Path, should_succeed: bool) -> TestResult {
    let fixture = Fixture::new(suite, path)?;
    let input = read_optional(&fixture.sibling("in"))?.unwrap_or_default();
    let mut command = fixture.kip();
    let args = if should_succeed {
        read_optional(&fixture.sibling("args"))?
    } else {
        None
    };
    match args {
        Some(args) => command
            .arg("--exec")
            .arg(path)
            .args(args.split_whitespace()),
        None => command.arg("--test").arg(path),
    };
    let output = run(&mut command, &input)?;
    if should_succeed {
        let stdout = successful_output(output)?;
        if let Some(expected) = read_optional(&fixture.sibling("out"))? {
            compare_lines(lines(&expected), lines(&stdout))?;
        }
    } else {
        if output.status.success() {
            return Err("execution succeeded but failure was expected".into());
        }
        if let Some(expected) = read_optional(&fixture.sibling("err"))? {
            let needle = expected.trim_end_matches(['\r', '\n', ' ', '\t']);
            let actual = format!(
                "{}{}",
                String::from_utf8(output.stdout)?,
                String::from_utf8(output.stderr)?
            );
            if !actual.contains(needle) {
                return Err(
                    format!("Expected error substring:\n{needle}\nActual:\n{actual}").into(),
                );
            }
        }
    }
    Ok(())
}

pub fn repl(suite: &Suite, path: &Path) -> TestResult {
    let fixture = Fixture::new(suite, path)?;
    let mut input = fs::read_to_string(project_root().join(path))?;
    if let Some(extra) = read_optional(&fixture.sibling("in"))? {
        if !input.is_empty() && !input.ends_with('\n') {
            input.push('\n');
        }
        input.push_str(&extra);
    }
    let stdout = successful_output(run(&mut fixture.kip(), &input)?)?;
    if let Some(expected) = read_optional(&fixture.sibling("out"))? {
        let normalized = repl_lines(&stdout);
        compare_lines(
            lines(&expected),
            normalized.iter().map(String::as_str).collect(),
        )?;
    }
    Ok(())
}

pub fn javascript(suite: &Suite, path: &Path, modules: bool) -> TestResult {
    let fixture = Fixture::new(suite, path)?;
    let input = read_optional(&fixture.sibling("in"))?.unwrap_or_default();
    let args = if modules {
        String::new()
    } else {
        read_optional(&fixture.sibling("args"))?.unwrap_or_default()
    };
    let expected = successful_output(run(
        fixture
            .kip()
            .arg("--exec")
            .arg(path)
            .args(args.split_whitespace()),
        &input,
    )?)?;
    let mut codegen = fixture.kip();
    let entry = if modules {
        let output = fixture.workspace.path().join("modules");
        codegen
            .args(["--codegen", "js-modules", "--outdir"])
            .arg(&output);
        output.join("entry.mjs")
    } else {
        codegen.args(["--codegen", "js"]);
        fixture.workspace.path().join("generated.mjs")
    };
    codegen.args(["--no-prelude", "lib/giriş.kip"]).arg(path);
    let generated = successful_output(run(&mut codegen, "")?)?;
    if !modules {
        fs::write(&entry, generated)?;
    }
    let actual = successful_output(run(
        fixture.node().arg(entry).args(args.split_whitespace()),
        &input,
    )?)?;
    compare_lines(lines(&expected), lines(&actual))
}

fn run(command: &mut Command, input: &str) -> TestResult<Output> {
    // File-backed streams let the child consume or emit arbitrary amounts without a pipe deadlock.
    let mut stdin = tempfile::tempfile()?;
    stdin.write_all(input.as_bytes())?;
    stdin.rewind()?;
    let mut stdout = tempfile::tempfile()?;
    let mut stderr = tempfile::tempfile()?;
    command
        .stdin(Stdio::from(stdin))
        .stdout(stdout.try_clone()?)
        .stderr(stderr.try_clone()?);
    let mut child = ChildProcess(
        command
            .spawn()
            .map_err(|error| format!("Could not start {command:?}: {error}"))?,
    );
    let status = child
        .wait(Duration::from_secs(45))
        .map_err(|error| format!("{command:?}: {error}"))?;
    stdout.rewind()?;
    stderr.rewind()?;
    let mut output = Output {
        status,
        stdout: Vec::new(),
        stderr: Vec::new(),
    };
    stdout.read_to_end(&mut output.stdout)?;
    stderr.read_to_end(&mut output.stderr)?;
    Ok(output)
}

fn successful_output(output: Output) -> TestResult<String> {
    let stdout = String::from_utf8(output.stdout)?;
    if output.status.success() {
        Ok(stdout)
    } else {
        Err(format!(
            "Process exited with {}:\n{stdout}{}",
            output.status,
            String::from_utf8(output.stderr)?
        )
        .into())
    }
}

fn lines(text: &str) -> Vec<&str> {
    split_lines(text).filter(|line| !line.is_empty()).collect()
}

fn split_lines(text: &str) -> impl Iterator<Item = &str> {
    text.split_terminator('\n')
        .map(|line| line.strip_suffix('\r').unwrap_or(line))
}

fn compare_lines(expected: Vec<&str>, actual: Vec<&str>) -> TestResult {
    if expected == actual {
        Ok(())
    } else {
        Err(format!(
            "Expected output:\n{}\nActual output:\n{}",
            expected.join("\n"),
            actual.join("\n")
        )
        .into())
    }
}

fn repl_lines(text: &str) -> Vec<String> {
    split_lines(text)
        .filter_map(|line| {
            let mut clean = String::new();
            let mut chars = line.chars().peekable();
            while let Some(ch) = chars.next() {
                if ch == '\x1b' && chars.next_if_eq(&'[').is_some() {
                    chars.by_ref().find(|&ch| ch == 'm');
                } else {
                    clean.push(ch);
                }
            }
            let clean = clean.strip_prefix("Kip> ").unwrap_or(&clean);
            let box_chars = "┌┐└┘─│";
            let banner = clean.starts_with(|ch| box_chars.contains(ch))
                && clean.chars().all(|ch| ch == ' ' || box_chars.contains(ch))
                || clean.contains("Kip ") && clean.contains(|ch| box_chars.contains(ch));
            (!clean.is_empty() && !banner).then(|| clean.to_owned())
        })
        .collect()
}
