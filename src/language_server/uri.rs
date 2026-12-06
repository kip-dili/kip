use std::fmt::Write as _;
use std::path::{Path, PathBuf};

/// Convert local and Windows network file URIs into paths. Editor-only URIs
/// such as `untitled:` have no filesystem path.
pub(super) fn file_path(uri: &str) -> Option<PathBuf> {
    let encoded = uri.strip_prefix("file://")?;
    let (authority, path) = encoded.split_at(encoded.find('/')?);
    let local = authority.is_empty() || authority.eq_ignore_ascii_case("localhost");
    let path = percent_decode(path.as_bytes())?;
    #[cfg(windows)]
    let path = if !local {
        let mut network = b"//".to_vec();
        network.extend_from_slice(authority.as_bytes());
        network.extend_from_slice(&path);
        network
    } else if path.get(2) == Some(&b':') {
        path[1..].to_vec()
    } else {
        path
    };
    #[cfg(not(windows))]
    if !local {
        return None;
    }
    if path.contains(&0) {
        return None;
    }
    #[cfg(unix)]
    {
        use std::os::unix::ffi::OsStringExt;
        Some(std::ffi::OsString::from_vec(path).into())
    }
    #[cfg(not(unix))]
    Some(String::from_utf8(path).ok()?.into())
}

pub(super) fn file_uri(path: &Path) -> String {
    #[cfg(unix)]
    let path = {
        use std::os::unix::ffi::OsStrExt;
        path.as_os_str().as_bytes()
    };
    #[cfg(not(unix))]
    let text = path.to_string_lossy().replace('\\', "/");
    #[cfg(not(unix))]
    let path = text.as_bytes();

    let prefix = if cfg!(windows) && path.starts_with(b"//") {
        "file:"
    } else if path.starts_with(b"/") {
        "file://"
    } else {
        "file:///"
    };
    let mut uri = String::with_capacity(prefix.len() + path.len());
    uri.push_str(prefix);
    for &byte in path {
        if byte.is_ascii_alphanumeric() || b"-._~/:".contains(&byte) {
            uri.push(char::from(byte));
        } else {
            write!(uri, "%{byte:02X}").unwrap();
        }
    }
    uri
}

fn percent_decode(mut encoded: &[u8]) -> Option<Vec<u8>> {
    let mut path = Vec::with_capacity(encoded.len());
    while let Some((&byte, tail)) = encoded.split_first() {
        if byte == b'%' {
            let [hi, lo, rest @ ..] = tail else {
                return None;
            };
            let hi = char::from(*hi).to_digit(16)? as u8;
            let lo = char::from(*lo).to_digit(16)? as u8;
            path.push((hi << 4) | lo);
            encoded = rest;
        } else {
            path.push(byte);
            encoded = tail;
        }
    }
    Some(path)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn file_uri_round_trips_reserved_and_unicode_characters() {
        let path = if cfg!(windows) {
            Path::new("C:/proje/Türkçe % #.kip")
        } else {
            Path::new("/proje/Türkçe % #.kip")
        };
        let uri = file_uri(path);
        assert!(uri.ends_with("/T%C3%BCrk%C3%A7e%20%25%20%23.kip"));
        assert_eq!(file_path(&uri).as_deref(), Some(path));
        assert!(file_path("untitled:Untitled-1").is_none());
        assert!(file_path("file:///tmp/invalid%ax.kip").is_none());
    }
}
