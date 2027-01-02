//! Shared executable discovery for code generation and the CLI's status command.
use crate::grammar::Grammar;
use std::fs;
use std::io::{self, Error, ErrorKind};
use std::path::{Path, PathBuf};

pub fn executable_name() -> &'static str {
    if cfg!(windows) {
        "rustylr-verify.exe"
    } else {
        "rustylr-verify"
    }
}

pub fn install_dir() -> Option<PathBuf> {
    // A relative HOME must never turn discovery into a search of the project.
    std::env::home_dir()
        .filter(|home| home.is_absolute())
        .map(|home| home.join(".rustylr").join("verify"))
}

pub fn release_tag() -> String {
    let (major, minor, patch) = crate::target_rusty_lr_version();
    format!("v{major}.{minor}.{patch}")
}

pub const RECEIPT: &str = "install.json";

pub struct Installation {
    pub tag: String,
    pub certificate_version: u64,
    pub sha256: String,
}

impl Installation {
    pub fn compatible(&self) -> bool {
        // The stdin protocol can change even within one certificate format.
        self.tag == release_tag() && self.certificate_version == Grammar::CERTIFICATE_VERSION
    }

    pub fn executable(dir: &Path) -> io::Result<PathBuf> {
        let path = dir.join(executable_name());
        if !path.symlink_metadata().is_ok_and(|m| m.is_file()) {
            return Err(Error::other(format!(
                "Broken verifier installation at {}. Run `rustylr verify install` to repair it.",
                path.display()
            )));
        }
        Ok(path)
    }

    pub fn read(dir: &Path) -> io::Result<Option<Self>> {
        let path = dir.join(RECEIPT);
        let invalid = || {
            Error::new(
                ErrorKind::InvalidData,
                format!(
                    "Invalid verifier receipt at {}. Run `rustylr verify install` to repair it.",
                    path.display()
                ),
            )
        };
        match path.symlink_metadata() {
            Ok(meta) if !meta.is_file() => {
                return Err(Error::other(format!(
                    "Expected a regular file at {}",
                    path.display()
                )));
            }
            Ok(meta) if meta.len() > 4096 => return Err(invalid()),
            Ok(_) => (),
            Err(e) if e.kind() == ErrorKind::NotFound => return Ok(None),
            Err(e) => return Err(e),
        }
        let data: serde_json::Value =
            serde_json::from_slice(&fs::read(&path)?).map_err(|_| invalid())?;
        let get = |key: &str| data[key].as_str().map(str::to_owned).ok_or_else(invalid);
        Ok(Some(Self {
            tag: get("tag")?,
            certificate_version: data["certificate_version"].as_u64().ok_or_else(invalid)?,
            sha256: get("sha256")?,
        }))
    }

    // A service account can inherit another user's inaccessible HOME.
    // Explicit management operations still need to report access errors.
    pub fn discover(dir: &Path) -> io::Result<Option<Self>> {
        match Self::read(dir) {
            Err(e)
                if matches!(
                    e.kind(),
                    ErrorKind::PermissionDenied | ErrorKind::NotADirectory
                ) =>
            {
                Ok(None)
            }
            result => result,
        }
    }
}

// Never discover a binary by looking next to an input grammar or in the
// editor's current directory. An explicit setting overrides every fallback.
pub fn locate_verifier(cli: bool) -> io::Result<PathBuf> {
    let missing = |detail: &str| {
        let install = if cli {
            "Keep both executables together or add the verifier directory to PATH."
        } else {
            "Add the verifier directory to PATH or set RUSTYLR_VERIFY to its absolute path."
        };
        Error::new(
            ErrorKind::NotFound,
            format!(
                "{detail} Run `rustylr verify install`, download the matching bundle from https://github.com/ehwan/RustyLR/releases \
                 or build rustylr-verify from source (https://github.com/ehwan/RustyLR/blob/main/verification/README.md#install-the-verifier). \
                 {install}"
            ),
        )
    };
    if let Some(value) = std::env::var_os("RUSTYLR_VERIFY") {
        let path = PathBuf::from(value);
        if !path.is_absolute() {
            return Err(Error::new(
                ErrorKind::InvalidInput,
                "RUSTYLR_VERIFY must be an absolute path",
            ));
        }
        return if path.try_exists()? {
            Ok(path)
        } else {
            Err(missing(&format!(
                "No rustylr-verify at {}. Update RUSTYLR_VERIFY or unset it to resume automatic discovery.",
                path.display()
            )))
        };
    }
    let name = executable_name();
    let exe = std::env::current_exe().ok();
    if cli && let Some(exe) = &exe {
        let companion = exe.with_file_name(name);
        // A broken symlink is a broken installation. Do not silently run a
        // different verifier from PATH when the companion cannot execute.
        match companion.symlink_metadata() {
            Ok(_) => return Ok(companion),
            Err(err) if err.kind() == ErrorKind::NotFound => (),
            Err(err) => return Err(err),
        }
    }
    // Keep source builds convenient without trusting a developer-machine
    // path baked into a CLI installed on another computer.
    let checkout = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    if exe.is_some_and(|exe| exe.starts_with(checkout)) {
        let local = checkout.join("verification/.lake/build/bin").join(name);
        if local.try_exists()? {
            return Ok(local);
        }
    }
    let managed = install_dir();
    let mut incompatible = None;
    if let Some(dir) = &managed
        && let Some(installation) = Installation::discover(dir)?
    {
        if installation.compatible() {
            return Installation::executable(dir);
        }
        incompatible = Some(format!(
            "Installed verifier {} (certificate v{}) does not match {} (certificate v{}). Use a CLI for the required release or set RUSTYLR_VERIFY.",
            installation.tag,
            installation.certificate_version,
            release_tag(),
            Grammar::CERTIFICATE_VERSION
        ));
    }
    if let Some(paths) = std::env::var_os("PATH") {
        // The user may have added the same verifier to PATH through an alias.
        let excluded = incompatible
            .as_ref()
            .and_then(|_| managed.as_ref()?.join(name).canonicalize().ok());
        for dir in std::env::split_paths(&paths).filter(|dir| dir.is_absolute()) {
            let path = dir.join(name);
            if !path.is_file() {
                continue;
            }
            if incompatible.is_some() && managed.as_ref() == Some(&dir)
                || excluded
                    .as_ref()
                    .is_some_and(|p| path.canonicalize().as_ref().ok() == Some(p))
            {
                continue;
            }
            return Ok(path);
        }
    }
    Err(missing(
        incompatible
            .as_deref()
            .unwrap_or("Could not find rustylr-verify."),
    ))
}
