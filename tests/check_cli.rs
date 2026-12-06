use std::fs;
use std::path::Path;
use std::process::Command;

use serde_json::{Value, json};

fn check(directory: &Path, filename: &str, expected_status: i32) -> Value {
    let output = Command::new(env!("CARGO_BIN_EXE_kip"))
        .args(["check", "--json", filename])
        .env("KIP_CACHE_DIR", directory.join("cache"))
        .current_dir(directory)
        .output()
        .unwrap();
    assert_eq!(
        output.status.code(),
        Some(expected_status),
        "{}",
        String::from_utf8_lossy(&output.stdout)
    );
    assert!(output.stderr.is_empty(), "{:?}", output.stderr);
    let report: Value = serde_json::from_slice(&output.stdout).unwrap();
    assert_eq!(report["version"], 1);
    assert_eq!(report["ok"], expected_status == 0);
    report
}

#[test]
fn reports_the_actual_case_and_type_rejections() {
    let directory = tempfile::tempdir().unwrap();
    let source = concat!(
        "(bu tam-sayının) dene, bu.\n",
        "(bu tam-sayıyla) dene, bu.\n",
        "(\"a\"'yla) dene.\n",
    );
    fs::write(directory.path().join("örnek.kip"), source).unwrap();
    let report = check(directory.path(), "örnek.kip", 1);
    let error = &report["diagnostics"][0];
    assert_eq!(error["code"], "type.no_overload");
    assert_eq!(
        error["location"]["range"]["start"]["byte"],
        source.rfind("dene").unwrap()
    );
    let candidates = error["overload_failures"][0]["candidates"]
        .as_array()
        .unwrap();
    assert_eq!(candidates.len(), 2);
    let exact = &candidates[0];
    assert_eq!(exact["parameter_cases"], json!(["instrumental"]));
    assert_eq!(exact["reason"], "argument_check_failed");
    assert_eq!(exact["declaration"]["range"]["start"]["line"], 1);
    assert_eq!(
        exact["mapping"][0]["argument"]["inferred_case"],
        "instrumental"
    );
    assert_eq!(exact["cause"]["code"], "type.argument");
    assert_eq!(
        exact["cause"]["details"],
        json!({"expected": "tam-sayı", "found": "dizge"})
    );
    assert_eq!(candidates[1]["parameter_cases"], json!(["genitive"]));
    assert_eq!(candidates[1]["reason"], "case_mismatch");
    assert!(candidates[1]["mapping"].is_null());
}

#[test]
fn reports_written_cases_when_no_candidate_exists() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(
        directory.path().join("örnek.kip"),
        "(1'in çıkarımını) yaz.\n",
    )
    .unwrap();
    let report = check(directory.path(), "örnek.kip", 1);
    let diagnostic = &report["diagnostics"][0];
    assert_eq!(diagnostic["code"], "type.unknown_name");
    let call = diagnostic["overload_failures"]
        .as_array()
        .unwrap()
        .iter()
        .find(|call| call["candidates"] == json!([]))
        .unwrap();
    assert_eq!(call["arguments"][0]["written_case"], "genitive");
}

#[test]
fn reports_checked_argument_order_without_running_any_effects() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(
        directory.path().join("örnek.kip"),
        concat!(
            "(1'in 3'le farkını) yaz.\n\"./yazı.tmp\"ye \"selam kip\"i yaz.\n",
            include_str!("succeed/etki-yazmak.kip")
        ),
    )
    .unwrap();
    let report = check(directory.path(), "örnek.kip", 0);
    assert_eq!(report["diagnostics"], json!([]));
    assert!(!directory.path().join("yazı.tmp").exists());
    let calls = report["calls"].as_array().unwrap();
    let call = calls.iter().find(|call| call["target"] == "fark").unwrap();
    assert_eq!(call["result_type"], "tam-sayı");
    let declaration = Path::new("<kip>").join("temel").join("tam-sayı.kip");
    assert_eq!(
        call["declaration"]["path"],
        declaration.display().to_string()
    );
    let order = call["mapping"]
        .as_array()
        .unwrap()
        .iter()
        .map(|slot| {
            let argument = &slot["argument"];
            (
                argument["index"].as_u64().unwrap(),
                argument["written_case"].as_str().unwrap(),
                argument["inferred_case"].as_str().unwrap(),
            )
        })
        .collect::<Vec<_>>();
    assert_eq!(
        order,
        [
            (1, "instrumental", "instrumental"),
            (0, "genitive", "genitive")
        ]
    );
    assert!(calls.iter().any(|call| {
        let argument = &call["mapping"][0]["argument"];
        call["target"] == "yaz"
            && argument["stem"] == "x"
            && argument["written_case"] == "nominative"
            && argument["inferred_case"] == "accusative"
    }));
}

#[test]
fn keeps_the_imported_source_and_utf16_locations() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("örnek.kip"), "denizi yükle.\n").unwrap();
    let imported = directory.path().join("deniz.kip");

    let missing = check(directory.path(), "örnek.kip", 1);
    let diagnostic = &missing["diagnostics"][0];
    assert_eq!(diagnostic["code"], "source.module_not_found");
    assert_eq!(diagnostic["details"]["module"], "deniz.kip");
    assert_eq!(diagnostic["location"]["range"]["start"]["byte"], 0);

    let prefix = "(* 🐈 *) ";
    fs::write(&imported, format!("{prefix}dizge olarak 5'i yaz.\n")).unwrap();
    let report = check(directory.path(), "örnek.kip", 1);
    let diagnostic = &report["diagnostics"][0];
    assert_eq!(diagnostic["code"], "type.ascription");
    assert_eq!(
        diagnostic["location"]["path"],
        imported.canonicalize().unwrap().display().to_string()
    );
    assert_eq!(
        diagnostic["related"][0]["range"]["start"],
        json!({"line": 0, "character": prefix.encode_utf16().count(), "byte": prefix.len()})
    );
}
