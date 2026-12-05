mod support;

use std::path::{Path, PathBuf};
use std::sync::Arc;

use libtest_mimic::{Arguments, Failed, Trial};
use support::{Suite, TestResult, fixture_paths};

type FixtureTest = fn(&Suite, &Path) -> TestResult;

fn main() -> std::process::ExitCode {
    let args = Arguments::from_args();
    match trials() {
        Ok(trials) => libtest_mimic::run(&args, trials).exit_code(),
        Err(error) => {
            eprintln!("Could not discover Kip integration tests: {error}");
            std::process::ExitCode::FAILURE
        }
    }
}

fn trials() -> TestResult<Vec<Trial>> {
    let suite = Arc::new(Suite::new()?);
    let mut tests = Vec::new();
    let groups: [(&str, &str, &str, FixtureTest); 5] = [
        ("succeed", "succeed", "kip", |suite, path| {
            support::cli::golden(suite, path, true)
        }),
        ("fail", "fail", "kip", |suite, path| {
            support::cli::golden(suite, path, false)
        }),
        ("repl", "repl", "repl", support::cli::repl),
        ("js", "succeed", "kip", |suite, path| {
            support::cli::javascript(suite, path, false)
        }),
        ("lsp", "lsp", "kip", support::lsp::fixture),
    ];
    for (name, directory, extension, run) in groups {
        tests.extend(
            fixture_paths(directory, extension)?
                .into_iter()
                .map(|path| trial(name, path, &suite, run)),
        );
    }
    tests.push(trial(
        "js-modules",
        PathBuf::from("tests/succeed/tam-sayı-toplamı.kip"),
        &suite,
        |suite, path| support::cli::javascript(suite, path, true),
    ));
    Ok(tests)
}

fn trial(group: &str, path: PathBuf, suite: &Arc<Suite>, run: FixtureTest) -> Trial {
    let name = format!("{group}::{}", path.file_name().unwrap().to_string_lossy());
    let suite = Arc::clone(suite);
    Trial::test(name, move || {
        run(&suite, &path).map_err(|error| Failed::from(error.to_string()))
    })
}
