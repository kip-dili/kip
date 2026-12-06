use std::fs::{self, File, OpenOptions};
use std::io::{self, BufReader, BufWriter, Write};
use std::path::Path;
use std::sync::atomic::{AtomicU64, Ordering};

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};

#[derive(Deserialize, Serialize)]
pub(crate) struct EditorSnapshot {
    pub version: String,
    pub source: String,
    pub index: Value,
}

pub(crate) fn read_editor(path: &Path) -> Option<EditorSnapshot> {
    #[derive(Deserialize)]
    struct CacheFile {
        editor: Option<EditorSnapshot>,
    }
    let file = File::open(path).ok()?;
    serde_json::from_reader::<_, CacheFile>(BufReader::new(file))
        .ok()?
        .editor
}

pub(crate) fn write_editor(path: &Path, editor: EditorSnapshot) -> io::Result<()> {
    with_module_lock(path, || {
        // Module and editor records use separate fields in the same sidecar.
        let mut sections = File::open(path)
            .ok()
            .and_then(|file| {
                serde_json::from_reader::<_, Map<String, Value>>(BufReader::new(file)).ok()
            })
            .unwrap_or_default();
        sections.insert(
            "editor".to_owned(),
            serde_json::to_value(editor).map_err(io::Error::other)?,
        );
        write_json(path, &sections)
    })
}

pub(crate) fn with_module_lock<T>(
    path: &Path,
    update: impl FnOnce() -> io::Result<T>,
) -> io::Result<T> {
    // The cache file itself is replaced atomically. Lock the stable sibling so
    // readers always see a complete snapshot and updates cannot lose a section.
    let lock = OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(path.with_extension("iz.lock"))?;
    match lock.lock() {
        Ok(()) => update(),
        Err(error) if error.kind() == io::ErrorKind::Unsupported => update(),
        Err(error) => Err(error),
    }
}

pub fn write_json(path: &Path, value: &impl serde::Serialize) -> io::Result<()> {
    static WRITES: AtomicU64 = AtomicU64::new(0);
    let suffix = WRITES.fetch_add(1, Ordering::Relaxed);
    let temporary = path.with_extension(format!("{}.{suffix}.tmp", std::process::id()));
    let mut file = BufWriter::new(
        OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(&temporary)?,
    );
    let result = serde_json::to_writer(&mut file, value)
        .map_err(io::Error::other)
        .and_then(|()| file.flush());
    drop(file);
    let result = result.and_then(|()| fs::rename(&temporary, path));
    if result.is_err() {
        let _ = fs::remove_file(temporary);
    }
    result
}
