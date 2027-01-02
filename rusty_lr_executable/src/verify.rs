//! Run and manage the Lean verifier. Only installation needs the network.
use crate::arg::{VerifyArgs, VerifyCommand};
use rusty_lr_parser::grammar::Grammar;
use rusty_lr_parser::verify::{
    Installation, RECEIPT, executable_name, install_dir, locate_verifier, release_tag,
};
use sha2::{Digest, Sha256};
use std::fs::{self, File};
use std::io::{self, Error, ErrorKind, Read};
use std::path::Path;
use std::process::{Command, ExitCode, Stdio};

pub(super) fn run(options: VerifyArgs) -> io::Result<ExitCode> {
    if let Some(command) = options.command {
        manage(command)?;
        return Ok(ExitCode::SUCCESS);
    }

    let verifier = locate_verifier(true)?;
    let mut command = Command::new(&verifier);
    // Lean owns the verification modes and their argument validation.
    if let Some(file) = options.file {
        command.arg("--").arg(file);
    } else {
        command.args(options.args);
    }
    // Inherit all three streams so stdin certificates and JSON pipelines work.
    let status = command
        .status()
        .map_err(|e| Error::other(format!("Cannot run {}: {e}", verifier.display())))?;
    Ok(status
        .code()
        .and_then(|code| u8::try_from(code).ok())
        .map_or(ExitCode::FAILURE, ExitCode::from))
}

fn manage(command: VerifyCommand) -> io::Result<()> {
    let dir =
        install_dir().ok_or_else(|| Error::other("Cannot determine an absolute home directory"))?;
    match command {
        VerifyCommand::Install => install(&dir),
        VerifyCommand::Status => status(&dir),
        VerifyCommand::Uninstall => uninstall(&dir),
    }
}

fn status(dir: &Path) -> io::Result<()> {
    let installed = installation_status(dir);
    match locate_verifier(true) {
        Ok(selected) => println!("CLI selection: {}", selected.display()),
        Err(err)
            if err.kind() == ErrorKind::NotFound
                && std::env::var_os("RUSTYLR_VERIFY").is_none() =>
        {
            println!("No verifier selected. Run `rustylr verify install`.");
        }
        Err(err) => return Err(err),
    }
    installed
}

fn installation_status(dir: &Path) -> io::Result<()> {
    let path = dir.join(executable_name());
    match Installation::discover(dir)? {
        None => println!("No user installation at {}", path.display()),
        Some(found) => {
            println!(
                "User installation {} (certificate v{}) at {}",
                found.tag,
                found.certificate_version,
                path.display()
            );
            if !found.compatible() {
                println!(
                    "Incompatible with {} (certificate v{}). Run `rustylr verify install` to replace it.",
                    release_tag(),
                    Grammar::CERTIFICATE_VERSION
                );
            }
            check_digest(&Installation::executable(dir)?, &found.sha256)?;
        }
    }
    Ok(())
}

fn platform() -> io::Result<(&'static str, &'static str, &'static str)> {
    if cfg!(all(
        target_arch = "x86_64",
        target_os = "linux",
        target_env = "gnu"
    )) {
        Ok(("linux-x86_64", "tar.gz", "x86_64-unknown-linux-gnu"))
    } else if cfg!(all(target_arch = "x86_64", windows)) {
        // The distributed verifier runs as a separate process, even for MSVC builds.
        Ok(("windows-x86_64", "zip", "x86_64-pc-windows-gnullvm"))
    } else {
        Err(Error::other(
            "Prebuilt verifiers support Linux x86-64 (glibc) and Windows x64. See https://github.com/ehwan/RustyLR/blob/main/verification/README.md#install-the-verifier for source builds.",
        ))
    }
}

// Use Windows' zip-capable tar, even with a GNU tar earlier on PATH.
fn tool(name: &str) -> Command {
    #[cfg(windows)]
    if let Some(root) = std::env::var_os("SystemRoot") {
        return Command::new(
            Path::new(&root)
                .join("System32")
                .join(format!("{name}.exe")),
        );
    }
    Command::new(name)
}

fn download(dir: &Path, tag: &str, file: &str) -> io::Result<()> {
    let url = format!("https://github.com/ehwan/RustyLR/releases/download/{tag}/{file}");
    // Ignore user curl configuration. Restrict the original URL and all redirects to HTTPS.
    let result = tool("curl")
        .args([
            "-q",
            "--fail",
            "--location",
            "--proto",
            "=https",
            "--proto-redir",
            "=https",
            "--silent",
            "--show-error",
            "--connect-timeout",
            "30",
            "--max-time",
            "600",
        ])
        .arg(url)
        .stdout(File::create(dir.join(file))?)
        .status()
        .map_err(|e| Error::other(format!("Cannot run curl to download {file}: {e}")))?;
    if !result.success() {
        return Err(Error::other(format!(
            "Could not download {file} for {tag}. Check https://github.com/ehwan/RustyLR/releases/tag/{tag} for a matching binary release."
        )));
    }
    Ok(())
}

fn check_digest(path: &Path, expected: &str) -> io::Result<()> {
    let mut file = File::open(path)
        .map_err(|e| Error::other(format!("Cannot open {}: {e}", path.display())))?;
    let mut hash = Sha256::new();
    let mut block = [0; 64 * 1024];
    loop {
        let n = file.read(&mut block)?;
        if n == 0 {
            break;
        }
        hash.update(&block[..n]);
    }
    let actual: String = hash.finalize().iter().map(|b| format!("{b:02x}")).collect();
    if !actual.eq_ignore_ascii_case(expected) {
        return Err(Error::other(format!(
            "SHA-256 mismatch for {}",
            path.display()
        )));
    }
    Ok(())
}

fn archive_digest<'a>(sums: &'a str, name: &str) -> io::Result<&'a str> {
    let mut matches = sums
        .lines()
        .filter_map(|line| line.split_once("  "))
        .filter(|(_, file)| *file == name);
    match (matches.next(), matches.next()) {
        (Some((digest, _)), None)
            if digest.len() == 64 && digest.bytes().all(|b| b.is_ascii_hexdigit()) =>
        {
            Ok(digest)
        }
        _ => Err(Error::other(format!(
            "Expected exactly one SHA-256 checksum for {name}"
        ))),
    }
}

// Stream only the requested member to a path we chose. Never let archive paths,
// links or permissions control what is written in the user's home directory.
fn extract(archive: &Path, bundle: &str, member: &str, dest: &Path) -> io::Result<()> {
    let status = tool("tar")
        .env_remove("TAR_OPTIONS")
        .arg("-xOf")
        .arg(archive)
        .arg(format!("{bundle}/{member}"))
        .stdout(File::create_new(dest)?)
        .status()
        .map_err(|e| Error::other(format!("Cannot run tar to read {member}: {e}")))?;
    if !status.success() {
        return Err(Error::other(format!(
            "Cannot extract {member} from {}",
            archive.display()
        )));
    }
    Ok(())
}

fn install(dir: &Path) -> io::Result<()> {
    let (platform, suffix, target) = platform()?;
    destination(dir, true)?;
    let tag = release_tag();
    let bundle = format!("rustylr-{tag}-{platform}");
    let name = format!("{bundle}.{suffix}");
    let parent = dir.parent().unwrap();
    fs::create_dir_all(parent)?;
    let temp = tempfile::Builder::new()
        .prefix(".install-")
        .tempdir_in(parent)?;
    let work = temp.path();
    eprintln!("Downloading {name}...");
    download(work, &tag, "SHA256SUMS")?;
    let sums = fs::read_to_string(work.join("SHA256SUMS"))?;
    let expected = archive_digest(&sums, &name)?;
    download(work, &tag, &name)?;
    let archive = work.join(name);
    check_digest(&archive, expected)?;

    let manifest = work.join("BUILD.json");
    extract(&archive, &bundle, "BUILD.json", &manifest)?;
    let build: serde_json::Value = serde_json::from_slice(&fs::read(manifest)?)?;
    if build["tag"] != tag || build["rusty_lr"] != tag[1..] || build["target"] != target {
        return Err(Error::other(format!(
            "BUILD.json does not match {tag} for {target}"
        )));
    }
    let exe = executable_name();
    let digest = build["sha256"][exe]
        .as_str()
        .ok_or_else(|| Error::other(format!("Missing SHA-256 for {exe} in BUILD.json")))?;
    let staging = work.join("new");
    fs::create_dir(&staging)?;
    let verifier = staging.join(exe);
    extract(&archive, &bundle, exe, &verifier)?;
    check_digest(&verifier, digest)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        fs::set_permissions(&verifier, fs::Permissions::from_mode(0o755))?;
    }
    // Test this exact file with the running generator before touching the previous installation.
    fs::write(
        work.join("test.rustylr"),
        "%%\n%tokentype char; %start S; S: 'x';\n",
    )?;
    let test = Command::new(std::env::current_exe()?)
        .current_dir(work)
        .env("RUSTYLR_VERIFY", &verifier)
        .args([
            "--require-verification",
            "--no-format",
            "test.rustylr",
            "test.rs",
        ])
        .stdout(Stdio::null())
        .status()?;
    if !test.success() {
        return Err(Error::other(
            "The downloaded verifier failed a test generation",
        ));
    }
    let receipt = serde_json::json!({
        "tag": tag,
        "certificate_version": Grammar::CERTIFICATE_VERSION,
        "sha256": digest,
    });
    fs::write(staging.join(RECEIPT), serde_json::to_vec_pretty(&receipt)?)?;
    replace(dir, &staging)?;
    println!(
        "Installed rustylr-verify {tag} at {}",
        dir.join(exe).display()
    );
    Ok(())
}

enum Destination {
    Empty,
    Managed,
    Damaged,
}

// Check before downloading and again at replacement. Uninstall leaves other
// files in place, but replacing the directory would remove them.
fn destination(dir: &Path, replacing: bool) -> io::Result<Destination> {
    for path in [dir.parent().unwrap(), dir] {
        match path.symlink_metadata() {
            Ok(meta) if meta.is_dir() => (),
            Ok(_) => {
                return Err(Error::other(format!(
                    "Expected a directory at {}",
                    path.display()
                )));
            }
            Err(e) if e.kind() == ErrorKind::NotFound => return Ok(Destination::Empty),
            Err(e) => return Err(e),
        }
    }
    let state = match Installation::read(dir) {
        Ok(Some(_)) => Destination::Managed,
        Ok(None) => Destination::Empty,
        Err(e) if e.kind() == ErrorKind::InvalidData && replacing => Destination::Damaged,
        Err(e) => return Err(e),
    };
    for entry in fs::read_dir(dir)? {
        let entry = entry?;
        let name = entry.file_name();
        if name == executable_name() && matches!(state, Destination::Empty) {
            return Err(Error::other(format!(
                "Refusing to modify an unmanaged verifier in {}",
                dir.display()
            )));
        }
        let known = name == RECEIPT || name == executable_name();
        if !known && !replacing {
            continue;
        }
        if !known || !entry.file_type()?.is_file() {
            return Err(Error::other(format!(
                "Unexpected file in verifier installation: {}",
                entry.path().display()
            )));
        }
    }
    Ok(state)
}

fn replace(dir: &Path, staging: &Path) -> io::Result<()> {
    // Keep the old pair together until both new files can be published.
    let state = destination(dir, true)?;
    if matches!(state, Destination::Empty) {
        // Windows cannot rename a directory over an existing empty directory.
        if dir.try_exists()? {
            fs::remove_dir(dir)?;
        }
        return fs::rename(staging, dir);
    }
    let previous = tempfile::Builder::new()
        .prefix(".previous-")
        .tempdir_in(dir.parent().unwrap())?;
    let backup = previous.path().join("verify");
    fs::rename(dir, &backup)?;
    if let Err(e) = fs::rename(staging, dir) {
        if let Err(restore) = fs::rename(&backup, dir) {
            let _ = previous.keep();
            return Err(Error::other(format!(
                "Cannot install ({e}) or restore ({restore}). Previous installation kept at {}",
                backup.display()
            )));
        }
        return Err(e);
    }
    if matches!(state, Destination::Damaged) {
        // Without an intact receipt, ownership of the displaced files is uncertain.
        let _ = previous.keep();
        eprintln!(
            "Previous files with a damaged receipt preserved at {}",
            backup.display()
        );
    }
    Ok(())
}

fn uninstall(dir: &Path) -> io::Result<()> {
    if matches!(destination(dir, false)?, Destination::Empty) {
        println!("No user installation at {}", dir.display());
        return Ok(());
    }
    let path = dir.join(executable_name());
    match fs::remove_file(&path) {
        Err(e) if e.kind() == ErrorKind::NotFound => (),
        result => result?,
    }
    fs::remove_file(dir.join(RECEIPT))?;
    match fs::remove_dir(dir) {
        Err(e) if e.kind() == ErrorKind::DirectoryNotEmpty => (),
        result => result?,
    }
    println!("Removed the user installation at {}", path.display());
    Ok(())
}
