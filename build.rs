use std::fmt::Write as _;
use std::fs;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::path::{Path, PathBuf};
use std::process::Command;

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-env-changed=KIP_INTERNAL_RUNTIME_SDK");
    println!("cargo:rustc-check-cfg=cfg(kipc_sdk_only)");
    println!("cargo:rustc-check-cfg=cfg(kip_frontend)");
    println!("cargo:rustc-cfg=kip_frontend");

    if std::env::var("CARGO_CFG_TARGET_ARCH").as_deref() != Ok("x86_64")
        || std::env::var("CARGO_CFG_TARGET_OS").as_deref() != Ok("linux")
    {
        return;
    }
    let sdk_only = std::env::var_os("KIP_INTERNAL_RUNTIME_SDK").is_some();
    if sdk_only {
        println!("cargo:rustc-cfg=kipc_sdk_only");
    }

    // Generated programs must use the same Rust compiler as the runtime rlib.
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

    let root = PathBuf::from(std::env::var_os("CARGO_MANIFEST_DIR").unwrap());
    let out = PathBuf::from(std::env::var_os("OUT_DIR").unwrap());
    let mut files: Vec<_> = [
        "Cargo.toml",
        "Cargo.lock",
        "build.rs",
        "tests/integration.rs",
        "vendor/TRmorph-LICENSE",
    ]
    .into_iter()
    .map(PathBuf::from)
    .collect();
    for dir in ["src", "lib", "vendor"] {
        println!("cargo:rerun-if-changed={dir}");
        collect(&root, Path::new(dir), &mut files);
    }
    files.sort_unstable();
    let mut fingerprint = DefaultHasher::new();
    let mut bundle = String::from("&[\n");
    for file in files {
        let absolute = root.join(&file);
        println!("cargo:rerun-if-changed={}", file.display());
        file.hash(&mut fingerprint);
        fs::read(&absolute).unwrap().hash(&mut fingerprint);
        writeln!(bundle, "({file:?}, include_bytes!({absolute:?})),").unwrap();
    }
    bundle.push_str("]\n");
    if !sdk_only {
        fs::write(out.join("kipc-sdk.rs"), bundle).unwrap();
    }
    println!("cargo:rustc-env=KIPC_SDK_ID={:016x}", fingerprint.finish());
}

fn collect(root: &Path, relative: &Path, files: &mut Vec<PathBuf>) {
    for entry in fs::read_dir(root.join(relative)).unwrap() {
        let entry = entry.unwrap();
        let path = relative.join(entry.file_name());
        let kind = entry.file_type().unwrap();
        if kind.is_dir() {
            collect(root, &path, files);
        } else if kind.is_file()
            && path.extension().is_some_and(|extension| {
                matches!(extension.to_str(), Some("rs" | "mjs" | "kip" | "fst"))
            })
        {
            files.push(path);
        }
    }
}
