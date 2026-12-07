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
fn cached_imports_are_rechecked_when_a_nearer_module_appears() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    fs::create_dir(root.join("alt")).unwrap();
    fs::write(root.join("veri.kip"), "deneme, 11.\n").unwrap();
    fs::write(root.join("alt/program.kip"), "veriyi yükle.\n").unwrap();
    fs::write(
        root.join("başlangıç.kip"),
        "alt/programı yükle.\ndenemeyi yaz.\n",
    )
    .unwrap();

    // Build the dependency separately so the next build can reuse its sidecar.
    kip(root, &["--build", "alt/program.kip"]);
    assert!(root.join("alt/program.iz").is_file());
    kip(root, &["--build", "başlangıç.kip"]);
    assert!(root.join("başlangıç.iz").is_file());
    assert_eq!(kip(root, &["--exec", "başlangıç.kip"]), "11\n");

    fs::write(root.join("alt/veri.kip"), "deneme, 22.\n").unwrap();
    assert_eq!(kip(root, &["--exec", "başlangıç.kip"]), "22\n");
}

#[cfg(unix)]
#[test]
fn cached_imports_are_rechecked_when_a_symlink_is_retargeted() {
    use std::os::unix::fs::symlink;

    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    fs::write(root.join("bir.kip"), "deneme, 11.\n").unwrap();
    fs::write(root.join("iki.kip"), "deneme, 22.\n").unwrap();
    fs::write(root.join("program.kip"), "veriyi yükle.\ndenemeyi yaz.\n").unwrap();
    symlink("bir.kip", root.join("veri.kip")).unwrap();
    kip(root, &["--build", "program.kip"]);
    assert!(root.join("program.iz").is_file());
    assert_eq!(kip(root, &["--exec", "program.kip"]), "11\n");

    fs::remove_file(root.join("veri.kip")).unwrap();
    symlink("iki.kip", root.join("veri.kip")).unwrap();
    assert_eq!(kip(root, &["--exec", "program.kip"]), "22\n");
}

#[test]
fn explicit_build_checks_non_kip_sources_without_a_sidecar() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    let path = root.join("program.iz");
    let valid = "5'i yaz.\n";
    fs::write(&path, valid).unwrap();
    assert!(kip(root, &["--build", "program.iz"]).is_empty());
    assert_eq!(fs::read_to_string(&path).unwrap(), valid);

    let invalid = "dizge olarak 5'i yaz.\n";
    fs::write(&path, invalid).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_kip"))
        .args(["--build", "program.iz"])
        .env("KIP_CACHE_DIR", root.join("cache"))
        .current_dir(root)
        .output()
        .unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("Tip ataması"));
    assert_eq!(fs::read_to_string(&path).unwrap(), invalid);
}

#[cfg(unix)]
#[test]
fn build_preserves_a_symlink_target_with_the_cache_extension() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    let target = root.join("program.iz");
    let text = "5'i yaz.\n";
    fs::write(&target, text).unwrap();
    std::os::unix::fs::symlink("program.iz", root.join("program.kip")).unwrap();

    assert!(kip(root, &["--build", "program.kip"]).is_empty());
    assert_eq!(fs::read_to_string(&target).unwrap(), text);
    assert_eq!(kip(root, &["--exec", "program.kip"]), "5\n");
}
