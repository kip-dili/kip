use std::fs;
use std::io::Write as _;
use std::process::{Command, Stdio};

#[test]
fn fmt_checks_and_updates_files_and_accepts_stdin() -> Result<(), Box<dyn std::error::Error>> {
    let kip = env!("CARGO_BIN_EXE_kip");
    let input = "\"🙂  \"    yaz .  \n";
    let expected = "\"🙂  \" yaz.\n";
    let directory = tempfile::tempdir()?;
    let file = directory.path().join("örnek.kip");
    fs::write(&file, input)?;
    let check = || {
        Command::new(kip)
            .args(["fmt", "--check"])
            .arg(&file)
            .output()
    };
    let output = check()?;
    assert_eq!(output.status.code(), Some(1));
    assert_eq!(
        String::from_utf8(output.stdout)?.trim(),
        file.display().to_string()
    );
    assert_eq!(fs::read_to_string(&file)?, input);

    assert!(Command::new(kip).arg("fmt").arg(&file).status()?.success());
    assert_eq!(fs::read_to_string(&file)?, expected);
    assert!(check()?.status.success());

    let mut child = Command::new(kip)
        .arg("fmt")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()?;
    child.stdin.take().unwrap().write_all(input.as_bytes())?;
    let output = child.wait_with_output()?;
    assert!(output.status.success());
    assert_eq!(output.stdout, expected.as_bytes());
    Ok(())
}

#[test]
fn fmt_leaves_a_malformed_file_intact() -> Result<(), Box<dyn std::error::Error>> {
    let directory = tempfile::tempdir()?;
    let file = directory.path().join("malformed.kip");
    let input = "\"🙂\" \"unterminated";
    fs::write(&file, input)?;
    let output = Command::new(env!("CARGO_BIN_EXE_kip"))
        .arg("fmt")
        .arg(&file)
        .output()?;
    assert_eq!(output.status.code(), Some(1));
    assert!(String::from_utf8(output.stderr)?.contains(":1:5:"));
    assert_eq!(fs::read_to_string(&file)?, input);
    Ok(())
}
