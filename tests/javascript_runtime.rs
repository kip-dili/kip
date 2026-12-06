use std::fs;
use std::io::{BufRead, BufReader, Write};
use std::path::Path;
use std::process::{Command, Output, Stdio};
use std::sync::mpsc;
use std::time::{Duration, Instant};

fn kip(directory: &Path) -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_kip"));
    command
        .env("KIP_CACHE_DIR", directory.join("cache"))
        .current_dir(directory);
    command
}

fn node(script: &Path) -> Command {
    let mut command = Command::new(std::env::var_os("NODE_BIN").unwrap_or_else(|| "node".into()));
    command.arg(script);
    command
}

fn stdout(output: Output) -> Vec<u8> {
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    output.stdout
}

fn emit(directory: &Path) -> Command {
    let script = directory.join("program.mjs");
    let output = kip(directory)
        .args(["--codegen", "js", "program.kip"])
        .output()
        .unwrap();
    fs::write(&script, stdout(output)).unwrap();
    node(&script)
}

fn interpret(directory: &Path) -> Vec<u8> {
    stdout(
        kip(directory)
            .args(["--exec", "program.kip"])
            .output()
            .unwrap(),
    )
}

fn assert_javascript_modes(root: &Path, expected: &[u8]) {
    assert_eq!(stdout(emit(root).output().unwrap()), expected);
    let modules = root.join("modules");
    stdout(
        kip(root)
            .args(["--codegen", "js-modules", "--outdir"])
            .arg(&modules)
            .arg("program.kip")
            .output()
            .unwrap(),
    );
    assert_eq!(
        stdout(node(&modules.join("entry.mjs")).output().unwrap()),
        expected
    );
}

#[test]
fn javascript_reuses_nested_match_tables_with_the_current_scope() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    fs::write(
        root.join("yardımcı.kip"),
        "(bu tam-sayının) (işaret tam-sayısı),\n\
           (bunla 0'ın eşitliği) doğruysa, 77;\n\
           değilse, ((bunla 1'in eşitliği) doğruysa, 88; değilse, budur).\n",
    )
    .unwrap();
    fs::write(
        root.join("program.kip"),
        "yardımcıyı yükle.\n\
         (0'ın işaretini) yaz.\n\
         (2'nin işaretini) yaz.\n\
         (1'in işaretini) yaz.\n\
         (3'ün işaretini) yaz.\n\
         ((4'ün işareti) dörtse, 55; değilse, 99) yaz.\n",
    )
    .unwrap();
    let expected = b"77\n2\n88\n3\n55\n";
    assert_eq!(interpret(root), expected);
    assert_javascript_modes(root, expected);
}

#[test]
fn javascript_numeric_conversions_match_the_interpreter() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    let mut source =
        String::from("(-1.0'ın karekökünün tabanını) yaz.\n(-1.0'ın karekökünün tavanını) yaz.\n");
    for (ty, inputs) in [
        (
            "tam-sayı-hal",
            &[
                "+42",
                "\u{85}-2",
                "\u{feff}42",
                "-1__2_",
                "+_1",
                "9223372036854775808",
            ][..],
        ),
        (
            "ondalık-sayı-hal",
            &[
                "0x10",
                "0b11",
                "-0",
                "1.e2",
                "-.5",
                "+NaN",
                "-Inf",
                "iNfInItY",
                "1e400",
                "\u{feff}3",
            ][..],
        ),
    ] {
        for input in inputs {
            source.push_str(&format!(
                "(\"{input}\"'nin {ty}i) n'nin varlığıysa, n'yi yaz; yokluksa, \"yok\"u yaz.\n"
            ));
        }
    }
    fs::write(root.join("program.kip"), source).unwrap();
    assert_javascript_modes(root, &interpret(root));
}

#[test]
fn javascript_patterns_respect_the_constructor_field_cases() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    fs::write(
        root.join("program.kip"),
        "Bir kayıt ya bir tam-sayıdan bir tam-sayıyla biçimi olabilir.\n\
         (bu kayıtla) (işaret tam-sayısı), bu ikinciyle ilkten biçimiyse, ikincidir.\n\
         (bu kayıtla) (deneme tam-sayısı), bu ikinciyle ilk biçimiyse, ikincidir.\n\
         (bu kayıtla) (karar tam-sayısı), bu ikinciyle ilkin biçimiyse, ikincidir.\n\
         ((3'ten 7'yle biçimiyle) işaretini) yaz.\n\
         ((3'ten 7'yle biçimiyle) denemeyi) yaz.\n\
         ((3'ten 7'yle biçimiyle) kararını) yaz.\n\
         Bir somun ya bir tam-sayıyla bir tam-sayıyla parçası olabilir.\n\
         (bu somunla) (boyut tam-sayısı), bu ilk'le ikinciyle parçasıysa, ilktir.\n\
         ((3'le 7'yle parçasıyla) boyutunu) yaz.\n\
         (bu tam-sayı listesinin) (sonuç tam-sayısı), bu boşsa, 0; kuyruk başın ekiyse, baş.\n\
         ([7]'nin sonucunu) yaz.\n",
    )
    .unwrap();
    let expected = b"7\n7\n3\n3\n7\n";
    assert_eq!(interpret(root), expected);
    assert_javascript_modes(root, expected);
}

#[test]
fn javascript_dispatch_preserves_nominative_fallback_priority() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    fs::write(
        root.join("program.kip"),
        "(bu tam-sayıyla) (şu dizgenin) (o dizge) (deneme tam-sayısı), 11'dir.\n\
         (bu dizgeyle) (şu dizgenin) (o tam-sayı) (deneme tam-sayısı), 22'dir.\n\
         (bu tam-sayı) (şu dizge) (o dizgenin) (sonuç tam-sayısı), bu şu onun denemesidir.\n\
         (1 \"bir\" \"iki\"'nin sonucunu) yaz.\n",
    )
    .unwrap();
    let expected = b"11\n";
    assert_eq!(interpret(root), expected);
    assert_javascript_modes(root, expected);
}

#[test]
fn javascript_equality_rejects_nonliteral_primitive_operands() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    fs::write(
        root.join("program.kip"),
        "(bu doğrulukla) (şu doğruluğun) (eşitlik doğruluğu), yerleşiktir.\n\
         ((1'le 1'in eşitliğiyle) (2'le 2'nin eşitliğinin) eşitliği) doğruysa, \"aynı\"yı yaz; yanlışsa, \"ayrı\"yı yaz.\n",
    )
    .unwrap();
    for output in [
        kip(root).args(["--exec", "program.kip"]).output().unwrap(),
        emit(root).output().unwrap(),
    ] {
        assert!(!output.status.success());
        assert!(output.stdout.is_empty());
        assert!(String::from_utf8_lossy(&output.stderr).contains("eşitlik"));
    }
}

#[test]
fn javascript_reads_lines_before_eof_and_keeps_utf8_and_carriage_returns() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    fs::write(
        root.join("program.kip"),
        "çalıştırmak,\n\
          \"hazır\"ı yazıp,\n\
          isim için okuyup, ismi yazıp,\n\
          cevap için okuyup, cevabı yazıp,\n\
          sözcük için okuyup, sözcüğü yazmaktır.\n\
         çalıştır.\n",
    )
    .unwrap();

    let mut process = emit(root)
        .stdout(Stdio::piped())
        .stdin(Stdio::piped())
        .spawn()
        .unwrap();
    let mut input = process.stdin.take().unwrap();
    let mut output = BufReader::new(process.stdout.take().unwrap());
    let (send, receive) = mpsc::channel();
    let reader = std::thread::spawn(move || {
        loop {
            let mut line = Vec::new();
            if output.read_until(b'\n', &mut line).unwrap() == 0 || send.send(line).is_err() {
                break;
            }
        }
    });
    let mut next = || {
        receive
            .recv_timeout(Duration::from_secs(5))
            .unwrap_or_else(|error| {
                let _ = process.kill();
                let _ = process.wait();
                panic!("JavaScript program stopped responding: {error}");
            })
    };
    assert_eq!(next(), "hazır\n".as_bytes());
    let first = "\u{feff}Ayşe\r\n".as_bytes();
    input.write_all(&first[..1]).unwrap();
    assert_eq!(
        receive.recv_timeout(Duration::from_millis(30)),
        Err(mpsc::RecvTimeoutError::Timeout)
    );
    input.write_all(&first[1..]).unwrap();
    assert_eq!(next(), first);
    input.write_all("yarım".as_bytes()).unwrap();
    drop(input);
    assert_eq!(next(), "yarım\n".as_bytes());
    assert_eq!(next(), b"\n");
    assert!(process.wait().unwrap().success());
    reader.join().unwrap();

    let mut process = node(&root.join("program.mjs"))
        .stdout(Stdio::piped())
        .stdin(Stdio::piped())
        .spawn()
        .unwrap();
    let mut input = process.stdin.take().unwrap();
    input.write_all(b"first\nsecond\nthird\n").unwrap();
    let deadline = Instant::now() + Duration::from_secs(5);
    while process.try_wait().unwrap().is_none() {
        if Instant::now() >= deadline {
            let _ = process.kill();
            let _ = process.wait();
            panic!("JavaScript program waited for EOF after its final read");
        }
        std::thread::sleep(Duration::from_millis(10));
    }
    assert_eq!(
        stdout(process.wait_with_output().unwrap()),
        "hazır\nfirst\nsecond\nthird\n".as_bytes()
    );
    drop(input);
}
