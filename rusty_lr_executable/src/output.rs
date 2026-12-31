use std::fs::{self, File};
use std::io::{self, ErrorKind, Read, Write};
#[cfg(unix)]
use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};

/// Compare only regular files. Opening a pipe could block waiting for a writer.
pub(super) fn matches(path: &Path, contents: &[u8]) -> io::Result<bool> {
    if !fs::metadata(path)?.is_file() {
        return Err(io::Error::other("expected a regular file"));
    }
    // One extra byte detects trailing data without reading an arbitrarily large file.
    let mut existing = Vec::new();
    File::open(path)?
        .take(contents.len() as u64 + 1)
        .read_to_end(&mut existing)?;
    Ok(existing == contents)
}

/// Write a complete file next to its destination before replacing it.
pub(super) fn write(path: &Path, contents: &[u8]) -> io::Result<()> {
    // Windows accepts writes to NUL but does not provide file metadata for it.
    #[cfg(windows)]
    if path.as_os_str().eq_ignore_ascii_case("NUL") {
        return fs::write(path, contents);
    }

    let permissions = match fs::metadata(path) {
        // Preserve direct writes to streams such as pipes and devices.
        Ok(metadata) if !metadata.is_file() => return fs::write(path, contents),
        Ok(metadata) => Some(metadata.permissions()),
        Err(e) if e.kind() == ErrorKind::NotFound => None,
        Err(e) => return Err(e),
    };
    prepare(path, contents, permissions)?.commit()
}

struct Pending {
    file: tempfile::NamedTempFile,
    target: PathBuf,
}

impl Pending {
    fn commit(self) -> io::Result<()> {
        self.file.persist(self.target)?;
        Ok(())
    }
}

fn prepare(
    path: &Path,
    contents: &[u8],
    permissions: Option<fs::Permissions>,
) -> io::Result<Pending> {
    if let Some(permissions) = &permissions {
        // Rename checks the directory's permissions. Also require write access
        // to the old file, without truncating it.
        if permissions.readonly() {
            return Err(ErrorKind::PermissionDenied.into());
        }
        File::options().write(true).open(path)?;
    }

    let target = resolve_target(path)?;
    let parent = target.parent().ok_or(ErrorKind::InvalidInput)?;
    let mut builder = tempfile::Builder::new();
    builder.prefix(".rustylr-");
    #[cfg(unix)]
    if permissions.is_none() {
        // Match File::create, including the process umask, for a new parser.
        builder.permissions(fs::Permissions::from_mode(0o666));
    }
    let mut file = builder.tempfile_in(parent)?;
    file.write_all(contents)?;
    #[cfg(unix)]
    if let Some(permissions) = permissions {
        // Copy access bits only. Never transfer setuid or setgid to a new file.
        file.as_file()
            .set_permissions(fs::Permissions::from_mode(permissions.mode() & 0o777))?;
    }
    file.as_file().sync_all()?;
    Ok(Pending { file, target })
}

// Rename replaces a final symlink. Follow it first, even when the last
// target is missing. Relative links start in the directory of each link.
fn resolve_target(path: &Path) -> io::Result<PathBuf> {
    let mut target = path.to_owned();
    for _ in 0..=40 {
        match fs::symlink_metadata(&target) {
            Ok(metadata) if metadata.is_symlink() => {
                let link = fs::read_link(&target)?;
                target.pop();
                target.push(link);
            }
            Ok(_) => return Ok(target),
            Err(e) if e.kind() == ErrorKind::NotFound => return Ok(target),
            Err(e) => return Err(e),
        }
    }
    Err(io::Error::other("too many symbolic links in output path"))
}

#[cfg(feature = "verification")]
pub(super) fn write_pair(
    input: &Path,
    output: &Path,
    rust: &[u8],
    certificate: &Path,
    evidence: &[u8],
) -> io::Result<()> {
    // Resolve directory and dangling symlink aliases even for new outputs.
    fn destination(path: &Path) -> io::Result<PathBuf> {
        let target = resolve_target(path)?;
        let name = target.file_name().ok_or(ErrorKind::InvalidInput)?;
        let parent = target.parent().ok_or(ErrorKind::InvalidInput)?;
        Ok(fs::canonicalize(if parent.as_os_str().is_empty() {
            Path::new(".")
        } else {
            parent
        })?
        .join(name))
    }
    fn permissions(path: &Path) -> io::Result<Option<fs::Permissions>> {
        match fs::metadata(path) {
            Ok(m) if m.is_file() => Ok(Some(m.permissions())),
            Ok(_) => Err(io::Error::other("expected a regular output file")),
            Err(e) if e.kind() == ErrorKind::NotFound => Ok(None),
            Err(e) => Err(e),
        }
    }
    let output = destination(output)?;
    let certificate = destination(certificate)?;
    let old_rust = permissions(&output)?;
    let old_cert = permissions(&certificate)?;
    let same_name = output == certificate
        || (cfg!(any(windows, target_os = "macos"))
            && output.parent() == certificate.parent()
            && output
                .file_name()
                .unwrap()
                .eq_ignore_ascii_case(certificate.file_name().unwrap()));
    if same_name
        || (old_rust.is_some() && same_file::is_same_file(&output, input)?)
        || (old_cert.is_some() && same_file::is_same_file(&certificate, input)?)
        || (old_rust.is_some()
            && old_cert.is_some()
            && same_file::is_same_file(&output, &certificate)?)
    {
        return Err(io::Error::new(
            ErrorKind::InvalidInput,
            "use separate files for the grammar, generated Rust and certificate",
        ));
    }

    // Finish both temporary files before replacing either destination.
    // The two renames can be interrupted independently.
    let new_certificate = old_cert.is_none();
    let code = prepare(&output, rust, old_rust)?;
    let proof = prepare(&certificate, evidence, old_cert)?;
    code.commit()?;
    if new_certificate {
        // Even if the filesystem aliases two previously absent Unicode
        // names, publishing the certificate must never replace the parser.
        proof.file.persist_noclobber(proof.target)?;
        Ok(())
    } else {
        proof.commit()
    }
}
