//! Between the URIs of the protocol and the paths of the file system.
//!
//! `lsp_types::Uri` has no notion of a file path, so both directions go through `url::Url`.

use std::fmt::Write as _;
use std::path::{Path, PathBuf};

use lsp_types::Uri;
use url::Url;

/// The path of the file `uri` names, or `None` when it names no file: a buffer that was never
/// saved, or another scheme's view of a file, such as an old revision of it.
pub(crate) fn file_path(uri: &Uri) -> Option<PathBuf> {
    let url = Url::parse(uri.as_str()).ok()?;
    if url.scheme() != "file" {
        return None;
    }
    url.to_file_path().ok()
}

/// The `file:` URI of `path`, or `None` for a path no URI can be made of, such as a relative
/// one.
pub(crate) fn from_path(path: &Path) -> Option<Uri> {
    let url = Url::from_file_path(path).ok()?;
    // `Url` leaves some characters of a path as they are, `[` and `|` among them, which `Uri`
    // refuses. It has already escaped `%`, so an escape it wrote is kept.
    let mut escaped = String::new();
    for byte in url.as_str().bytes() {
        if byte.is_ascii_alphanumeric() || b"-._~!$&'()*+,;=:@/%".contains(&byte) {
            escaped.push(char::from(byte));
        } else {
            write!(escaped, "%{byte:02X}").ok()?;
        }
    }
    escaped.parse().ok()
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    #[test]
    fn a_path_survives_the_round_trip() {
        for name in [
            "a b", "a[1]", "a|b", "a^b", "a{b}", "a`b", "a\\b", "100%", "%41", "a#b?c", "é",
        ] {
            let path = PathBuf::from(format!("/tmp/{name}/Main.zel"));
            let uri = from_path(&path);
            assert_eq!(uri.as_ref().and_then(file_path), Some(path), "{name}");
        }
    }

    #[test]
    fn another_scheme_names_no_file() {
        let uri: Option<Uri> = "git:/tmp/Main.zel".parse().ok();
        assert!(uri.is_some());
        assert_eq!(uri.as_ref().and_then(file_path), None);
    }
}
