use std::fs;
use std::path::Path;
use std::process::Command;

fn kip(directory: &Path, args: &[&str]) -> String {
    let output = Command::new(env!("CARGO_BIN_EXE_kip"))
        .args(args)
        .env("KIP_CACHE_DIR", directory.join("cache"))
        .current_dir(directory)
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8(output.stdout).unwrap()
}

#[test]
fn overloads_can_start_at_the_same_offset_in_different_files() {
    const INTEGER: &str = "(bu tam-sayıyla) (deneme tam-sayısı), 11'dir.\n";
    const TEXT: &str = "(bu dizgeyle)     (deneme tam-sayısı), 22'dir.\n";
    const CALLS: &str = "(5'le denemeyi) yaz.\n(\"a\"'yla denemeyi) yaz.\n";
    assert_eq!(INTEGER.find("deneme"), TEXT.find("deneme"));

    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    fs::write(root.join("sayı.kip"), INTEGER).unwrap();
    fs::write(root.join("söz.kip"), TEXT).unwrap();
    fs::write(root.join("çağrı.kip"), CALLS).unwrap();
    fs::write(
        root.join("program.kip"),
        format!("sayıyı yükle.\nsözü yükle.\n{CALLS}"),
    )
    .unwrap();

    assert_eq!(kip(root, &["--exec", "program.kip"]), "11\n22\n");
    let separate = kip(root, &["--test", "sayı.kip", "söz.kip", "çağrı.kip"]);
    assert!(separate.ends_with("11\n22\n"), "{separate}");

    let report: serde_json::Value =
        serde_json::from_str(&kip(root, &["check", "--json", "program.kip"])).unwrap();
    let declarations: Vec<_> = report["calls"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|call| call["target"] == "deneme")
        .map(|call| {
            let path = Path::new(call["declaration"]["path"].as_str().unwrap());
            path.file_name().unwrap().to_str().unwrap()
        })
        .collect();
    assert_eq!(declarations, ["sayı.kip", "söz.kip"]);
}
