#![cfg(all(target_arch = "x86_64", target_os = "linux"))]

use std::fs;
use std::process::Command;

#[test]
fn native_emitter_keeps_scalar_dependencies_and_drops_unused_bodies()
-> Result<(), Box<dyn std::error::Error>> {
    let workspace = tempfile::tempdir()?;
    let source = "\
(bu doğruluğun) (özel-dal tam-sayısı),
  bu doğruysa, 48263;
  değilse, 48270.

(bu tam-sayının) (özel-sınama tam-sayısı),
  (bunla 0'ın eşitliğinin) özel-dalıdır.

(bu tam-sayının) (atıl-sonuç tam-sayısı), 93072.

(0'ın özel-sınamasını) yaz.
";
    fs::write(workspace.path().join("scalar.kip"), source)?;
    let output = Command::new(env!("CARGO_BIN_EXE_kip"))
        .current_dir(workspace.path())
        .env("KIP_CACHE_DIR", workspace.path().join("cache"))
        .args(["compile", "--emit=rust", "scalar.kip"])
        .output()?;
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let rust = String::from_utf8(output.stdout)?;
    assert!(rust.contains("mod direct_scalar {"));
    assert!(rust.contains("Integer::from(48263i64)"));
    assert!(!rust.contains("Integer::from(93072i64)"));
    assert_eq!(rust.matches("pub(super) fn try_").count(), 1);
    Ok(())
}
