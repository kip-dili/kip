use std::path::Path;
use std::process::Command;

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rustc-check-cfg=cfg(kip_frontend)");
    println!("cargo:rustc-cfg=kip_frontend");

    if std::env::var("CARGO_CFG_TARGET_ARCH").as_deref() != Ok("x86_64")
        || std::env::var("CARGO_CFG_TARGET_OS").as_deref() != Ok("linux")
    {
        return;
    }

    // Prefer the Rust compiler that built kipc when it is still available.
    let rustc = std::env::var_os("RUSTC").expect("Cargo sets RUSTC");
    let output = Command::new(rustc)
        .args(["--print", "sysroot"])
        .output()
        .expect("query Rust compiler sysroot");
    assert!(output.status.success(), "rustc --print sysroot failed");
    let sysroot = std::str::from_utf8(&output.stdout)
        .expect("UTF-8 sysroot")
        .trim();
    let rustc = Path::new(sysroot)
        .join("bin")
        .join(format!("rustc{}", std::env::consts::EXE_SUFFIX));
    println!("cargo:rustc-env=KIPC_BUILT_RUSTC={}", rustc.display());
    println!(
        "cargo:rustc-env=KIPC_TARGET={}",
        std::env::var("TARGET").unwrap()
    );
}
