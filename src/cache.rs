use std::fs::{self, OpenOptions};
use std::io::{self, BufWriter, Write};
use std::path::Path;
use std::sync::atomic::{AtomicU64, Ordering};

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
