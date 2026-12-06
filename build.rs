use std::fs::{self, File};
use std::hash::{DefaultHasher, Hash, Hasher};
use std::io::{BufWriter, Write};
use std::path::PathBuf;

#[allow(dead_code)] // The library also uses the runtime-only state index.
#[path = "src/morphology/table.rs"]
mod morphology_table;

use std::path::Path;
use std::process::Command;

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-changed=src/morphology/table.rs");
    println!("cargo:rerun-if-changed=vendor/trmorph.fst");
    encode_morphology();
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

fn encode_morphology() {
    let bytes = fs::read("vendor/trmorph.fst").expect("read bundled Foma dictionary");
    let table = morphology_table::Table::from_gzip(bytes.as_slice())
        .expect("decode bundled Foma dictionary");
    let directory = PathBuf::from(std::env::var_os("OUT_DIR").expect("Cargo sets OUT_DIR"));
    let file = File::create(directory.join("trmorph.bin")).expect("create bundled table");
    let mut output = BufWriter::new(file);
    table.encode(&mut output).expect("encode bundled table");
    output.flush().expect("flush bundled table");
    let mut fingerprint = DefaultHasher::new();
    bytes.hash(&mut fingerprint);
    println!(
        "cargo:rustc-env=KIP_TRMORPH_FINGERPRINT={:016x}",
        fingerprint.finish()
    );
}
