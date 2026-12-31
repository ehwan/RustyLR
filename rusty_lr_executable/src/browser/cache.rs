//! Cache one immutable browser bundle and one atomically replaced file per
//! canonical source path. IDs are local change detectors, not credentials.
use super::{PlaygroundTarget, Source};
use serde::Serialize;
use sha3::{Digest, Sha3_256};
use std::{
    fs,
    io::{self, ErrorKind, Write},
    path::{Path, PathBuf},
};

const VIEWER: &[u8] = include_bytes!("viewer.js");
const VIEWER_NAME: &str = include_str!("viewer-name.txt");
const HEADER: &str = "<!doctype html>\n<!-- RustyLR Playground v1 -->\n";

#[derive(Serialize)]
struct Document<'a> {
    schema: u8,
    name: String,
    grammar: &'a str,
    targets: &'a [PlaygroundTarget],
}

fn digest(bytes: &[u8]) -> String {
    let hash = Sha3_256::digest(bytes);
    format!(
        "{:032x}",
        u128::from_be_bytes(hash[..16].try_into().unwrap())
    )
}

// Never use a shared temporary directory for executable files that a
// browser will load by a predictable name. The override is an existing,
// trusted directory chosen by the person running the compiler.
fn cache_dir(create: bool) -> io::Result<PathBuf> {
    let env = |key| {
        std::env::var_os(key)
            .filter(|s| !s.is_empty())
            .map(PathBuf::from)
    };
    if let Some(dir) = env("RUSTYLR_REPORT_DIR") {
        return if create { dir.canonicalize() } else { Ok(dir) };
    }
    #[cfg(windows)]
    let root = env("LOCALAPPDATA");
    #[cfg(not(windows))]
    let root = env("XDG_CACHE_HOME")
        .filter(|p| p.is_absolute())
        .or_else(|| env("HOME").map(|p| p.join(".cache")));
    let dir = root
        .filter(|p| p.is_absolute())
        .ok_or_else(|| io::Error::other("no user cache directory"))?
        .join("rustylr")
        .join("playground");
    if !create {
        return Ok(dir);
    }
    let mut builder = fs::DirBuilder::new();
    builder.recursive(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::DirBuilderExt;
        builder.mode(0o700);
    }
    builder.create(&dir)?;
    dir.canonicalize()
}

// A different viewer build gets a new name, preserving older links. Do
// not overwrite an existing script or silently link to different bytes.
fn check_viewer(path: &Path) -> io::Result<()> {
    let meta = fs::symlink_metadata(path)?;
    if meta.is_file() && meta.len() == VIEWER.len() as u64 && fs::read(path)? == VIEWER {
        return Ok(());
    }
    Err(io::Error::new(
        ErrorKind::InvalidData,
        "unexpected Playground viewer in cache",
    ))
}

fn ensure_viewer(dir: &Path) -> io::Result<()> {
    let path = dir.join(VIEWER_NAME);
    match check_viewer(&path) {
        Err(e) if e.kind() == ErrorKind::NotFound => (),
        result => return result,
    }
    // Concurrent first builds may race. Publish a finished file exactly
    // once, then validate the winner before exposing any report URLs.
    let mut tmp = tempfile::NamedTempFile::new_in(dir)?;
    tmp.write_all(VIEWER)?;
    tmp.flush()?;
    match tmp.persist_noclobber(&path) {
        Ok(_) => Ok(()),
        Err(e) if e.error.kind() == ErrorKind::AlreadyExists => check_viewer(&path),
        Err(e) => Err(e.error),
    }
}

fn file_url(path: &Path) -> io::Result<String> {
    let path = path
        .to_str()
        .ok_or_else(|| io::Error::other("non-UTF-8 path"))?;
    #[cfg(windows)]
    let native = path
        .strip_prefix(r"\\?\")
        .unwrap_or(path)
        .replace('\\', "/");
    #[cfg(windows)]
    let path = native.as_str();
    // For Windows browsers, a mounted WSL drive must
    // use the Windows path. Other Linux paths remain local to Linux.
    let url_path = drive_path(path, std::env::var_os("WSL_DISTRO_NAME").is_some());
    let mut url = String::from("file://");
    for b in url_path.bytes() {
        if b.is_ascii_alphanumeric() || b"/-_.~:".contains(&b) {
            url.push(b as char);
        } else {
            url.push_str(&format!("%{b:02X}"));
        }
    }
    Ok(url)
}

fn drive_path(path: &str, wsl: bool) -> String {
    let drive = |p: &str| p.as_bytes().first().is_some_and(u8::is_ascii_alphabetic);
    if wsl
        && let Some(p) = path.strip_prefix("/mnt/")
        && drive(p)
        && p.as_bytes().get(1) == Some(&b'/')
    {
        return format!("/{}:{}", p[..1].to_ascii_uppercase(), &p[1..]);
    }
    if drive(path) && path[1..].starts_with(":/") {
        return format!("/{path}");
    }
    path.to_owned()
}

pub(super) fn publish(
    file: Source<'_>,
    grammar: &str,
    targets: &[PlaygroundTarget],
) -> io::Result<Option<String>> {
    let dir = cache_dir(!targets.is_empty())?;
    let name = match file {
        Source::Path(name) => Path::new(name)
            .file_name()
            .unwrap_or_default()
            .to_string_lossy()
            .into_owned(),
        Source::Sample(id) => format!("{}.rustylr", id.rsplit('/').next().unwrap_or("sample")),
    };
    let key = match file {
        Source::Path(name) => {
            let path = Path::new(name).canonicalize()?;
            if !path.is_file() {
                return Ok(None);
            }
            digest(path.as_os_str().as_encoded_bytes())
        }
        Source::Sample(id) => format!("sample-{}", digest(id.as_bytes())),
    };
    let path = dir.join(format!("rustylr-{key}.html"));
    // Refresh an existing document even if the last conflict disappeared.
    // A clean first build needs no cache entry.
    let exists = match fs::symlink_metadata(&path) {
        Ok(meta) if meta.is_file() => {
            use std::io::Read;
            let mut prefix = [0u8; HEADER.len()];
            fs::File::open(&path)?.read_exact(&mut prefix)?;
            if prefix != HEADER.as_bytes() {
                return Err(io::Error::other("unexpected file at report path"));
            }
            true
        }
        Ok(_) => return Err(io::Error::other("expected a regular report file")),
        Err(e) if e.kind() == ErrorKind::NotFound => false,
        Err(e) => return Err(e),
    };
    if targets.is_empty() && !exists {
        return Ok(None);
    }
    ensure_viewer(&dir)?;
    let url = file_url(&path)?;
    let data = serde_json::to_string(&Document {
        schema: 1,
        name,
        grammar,
        targets,
    })?
    .replace('<', "\\u003c");
    let revision = digest(format!("{VIEWER_NAME}\n{data}").as_bytes());
    let mut tmp = tempfile::NamedTempFile::new_in(&dir)?;
    write!(
        tmp,
        r#"{HEADER}<html lang="en"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'self' 'wasm-unsafe-eval'; style-src 'nonce-{revision}'; worker-src blob:; img-src data:; base-uri 'none'">
<title>RustyLR Playground</title></head><body data-revision="{revision}">
<script id="rustylr-document" type="application/json">{data}</script>
<p id="missing">If the Playground does not load, compile again to restore its viewer.</p>
<script src="{VIEWER_NAME}" nonce="{revision}"></script></body></html>
"#
    )?;
    tmp.flush()?;
    tmp.persist(path)?;
    // Browsers reuse the old document for fragment-only navigation. A new
    // revision must read the replaced file even in a tab showing the last run.
    Ok(Some(format!("{url}?v={revision}#v1/{revision}")))
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn report_paths() {
        assert_eq!(drive_path("/mnt/c/A B", true), "/C:/A B");
        assert_eq!(drive_path("/mnt/c/A B", false), "/mnt/c/A B");
        assert_eq!(drive_path("D:/A B", false), "/D:/A B");
        assert_eq!(
            file_url(Path::new("/tmp/A #✓%.html")).unwrap(),
            "file:///tmp/A%20%23%E2%9C%93%25.html"
        );
    }
}
