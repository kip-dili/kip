//! Locate a link-time SDK or materialize one for a Cargo-installed compiler.

use std::ffi::OsStr;
use std::fs;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::path::{Path, PathBuf};
use std::process::Command;

use super::{Options, Result};

const RUNTIME_SOURCES: &[(&str, &[u8])] = include!(concat!(env!("OUT_DIR"), "/kipc-sdk.rs"));

pub(super) struct Sdk {
    pub(super) library: PathBuf,
    pub(super) dependencies: Vec<PathBuf>,
}

impl Sdk {
    fn from_library(library: PathBuf) -> Self {
        let directory = library.parent().expect("library path has a parent");
        let (profile, target_dependencies) = if directory.file_name() == Some(OsStr::new("deps")) {
            (
                directory.parent().unwrap_or(Path::new("")),
                directory.to_owned(),
            )
        } else {
            (directory, directory.join("deps"))
        };
        let mut dependencies = vec![target_dependencies];
        // Explicit Cargo targets keep procedural macros in the host profile.
        if let Some(target) = profile.parent()
            && target.file_name() == Some(OsStr::new(env!("KIPC_TARGET")))
            && let (Some(root), Some(profile_name)) = (target.parent(), profile.file_name())
        {
            dependencies.push(root.join(profile_name).join("deps"));
        }
        Self {
            library,
            dependencies,
        }
    }

    pub(super) fn locate(options: &Options, rustc: &OsStr) -> Result<Self> {
        if let Some(path) = options
            .runtime
            .clone()
            .or_else(|| std::env::var_os("KIPC_RUNTIME").map(PathBuf::from))
        {
            let library = if path.is_dir() {
                path.join("libkip.rlib")
            } else {
                path
            };
            if !library.is_file() {
                return Err(format!("runtime library not found at {}", library.display()).into());
            }
            if !matches_runtime(&library) {
                return Err(format!(
                    "Kip runtime at {} is from a different build",
                    library.display()
                )
                .into());
            }
            return Ok(Self::from_library(library));
        }
        let executable = std::env::current_exe()?;
        let directory = executable
            .parent()
            .ok_or("cannot locate the compiler directory")?;
        let library = directory.join("libkip.rlib");
        if matches_runtime(&library) {
            return Ok(Self::from_library(library));
        }
        if let Ok(entries) = fs::read_dir(directory.join("deps")) {
            let mut libraries = entries
                .filter_map(|entry| entry.ok())
                .map(|entry| entry.path())
                .filter(|path| {
                    path.file_name()
                        .and_then(OsStr::to_str)
                        .is_some_and(|name| name.starts_with("libkip-") && name.ends_with(".rlib"))
                });
            if let Some(library) = libraries.find(|path| matches_runtime(path)) {
                return Ok(Self::from_library(library));
            }
        }
        Self::build(rustc)
    }
}

impl Sdk {
    fn build(rustc: &OsStr) -> Result<Self> {
        let output = Command::new(rustc).arg("-vV").output()?;
        if !output.status.success() {
            return Err("could not identify the Rust compiler for the Kip runtime".into());
        }
        let mut key = DefaultHasher::new();
        env!("KIPC_SDK_ID").hash(&mut key);
        output.stdout.hash(&mut key);
        let cache = cache_dir()?.join(format!("{:016x}", key.finish()));
        let target = cache.join("target");
        let library = target.join(env!("KIPC_TARGET")).join("release/libkip.rlib");
        if library.is_file() {
            return Ok(Self::from_library(library));
        }

        fs::create_dir_all(&cache)?;
        let source = cache.join("source");
        if !source.is_dir() {
            let staging = tempfile::tempdir_in(&cache)?;
            for (name, data) in RUNTIME_SOURCES {
                let file = staging.path().join(name);
                if let Some(parent) = file.parent() {
                    fs::create_dir_all(parent)?;
                }
                fs::write(file, data)?;
            }
            if let Err(error) = fs::rename(staging.path(), &source)
                && !source.is_dir()
            {
                return Err(error.into());
            }
        }

        // Cargo locks the shared target directory if two compiler invocations
        // need the same SDK concurrently.
        let cargo = Path::new(rustc)
            .parent()
            .map(|directory| directory.join("cargo"))
            .filter(|cargo| cargo.is_file())
            .unwrap_or_else(|| PathBuf::from("cargo"));
        let output = Command::new(cargo)
            .args(["build", "--locked", "--release", "--lib", "--manifest-path"])
            .arg(source.join("Cargo.toml"))
            .args(["--target", env!("KIPC_TARGET")])
            .arg("--target-dir")
            .arg(target)
            .env("RUSTC", rustc)
            .env("KIP_INTERNAL_RUNTIME_SDK", "1")
            .output()?;
        if !output.status.success() {
            return Err(format!(
                "could not build the Kip runtime SDK\n{}",
                String::from_utf8_lossy(&output.stderr)
            )
            .into());
        }
        Ok(Self::from_library(library))
    }
}

fn matches_runtime(library: &Path) -> bool {
    let marker = crate::runtime::native::SDK_MARKER.as_bytes();
    fs::read(library).is_ok_and(|bytes| {
        bytes
            .windows(marker.len())
            .any(|candidate| candidate == marker)
    })
}

pub(super) fn cache_dir() -> Result<PathBuf> {
    let directory = std::env::var_os("KIPC_CACHE_DIR")
        .map(PathBuf::from)
        .or_else(|| std::env::var_os("XDG_CACHE_HOME").map(|base| PathBuf::from(base).join("kipc")))
        .or_else(|| std::env::var_os("HOME").map(|base| PathBuf::from(base).join(".cache/kipc")))
        .ok_or("set KIPC_CACHE_DIR or pass --runtime to locate the Kip runtime SDK")?;
    Ok(std::path::absolute(directory)?)
}
