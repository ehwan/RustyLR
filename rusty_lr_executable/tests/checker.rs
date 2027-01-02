//! Exercise the real installer and tar with a local stand-in for GitHub.
#![cfg(all(target_os = "linux", target_arch = "x86_64", target_env = "gnu"))]

use rusty_lr_parser::checker::{RECEIPT, release_tag};
use sha2::{Digest, Sha256};
use std::fs;
use std::os::unix::fs::{PermissionsExt, symlink};
use std::path::Path;
use std::process::Command;

const CHECKER: &str = r#"#!/bin/sh
test "$#" -eq 1 && test "$1" = --with-grammar-input || exit 1
cat >/dev/null
echo 'Certified grammar input and generation'
"#;

fn cli(home: &Path) -> Command {
    let mut cmd = Command::new(home.join("rustylr"));
    cmd.current_dir(home)
        .env_remove("RUSTYLR_CHECKER")
        .env("HOME", home)
        .env(
            "PATH",
            std::env::join_paths([home.join("tools"), "/usr/bin".into(), "/bin".into()]).unwrap(),
        );
    cmd
}

fn run(cmd: &mut Command, code: i32) -> String {
    let output = cmd.output().unwrap();
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(output.status.code(), Some(code), "{cmd:?}\n{text}");
    text
}

fn setup() -> tempfile::TempDir {
    let home = tempfile::tempdir().unwrap();
    // Run outside the checkout so the local Lake build cannot mask discovery.
    let bin = env!("CARGO_BIN_EXE_rustylr");
    let copy = home.path().join("rustylr");
    if fs::hard_link(bin, &copy).is_err() {
        fs::copy(bin, &copy).unwrap();
    }
    fs::create_dir(home.path().join("tools")).unwrap();
    let curl = home.path().join("tools/curl");
    fs::write(
        &curl,
        r#"#!/bin/sh
for url; do :; done
case "$url" in
  "https://github.com/ehwan/RustyLR/releases/download/$TAG/"*) cat "$HOME/$(basename "$url")" ;;
  *) exit 1 ;;
esac
"#
        .replace("$TAG", &release_tag()),
    )
    .unwrap();
    fs::set_permissions(curl, fs::Permissions::from_mode(0o755)).unwrap();
    home
}

fn digest(bytes: &[u8]) -> String {
    Sha256::digest(bytes)
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect()
}

fn bundle(home: &Path, checker: &str) {
    let tag = release_tag();
    let dir = format!("rustylr-{tag}-linux-x86_64");
    let root = home.join(&dir);
    fs::create_dir_all(&root).unwrap();
    fs::write(root.join("rustylr-check"), checker).unwrap();
    let build = serde_json::json!({
        "tag": tag, "rusty_lr": &tag[1..], "target": "x86_64-unknown-linux-gnu",
        "sha256": {"rustylr-check": digest(checker.as_bytes())}
    });
    fs::write(root.join("BUILD.json"), build.to_string()).unwrap();
    archive(home, &dir);
}

fn archive(home: &Path, dir: &str) {
    let file = format!("{dir}.tar.gz");
    run(
        Command::new("tar")
            .current_dir(home)
            .args(["-czf", &file, dir]),
        0,
    );
    let hash = digest(&fs::read(home.join(&file)).unwrap());
    fs::write(home.join("SHA256SUMS"), format!("{hash}  {file}\n")).unwrap();
}

#[test]
fn install_discover_update_and_remove() {
    let home = setup();
    let root = home.path();
    let checker = |op, code| run(cli(root).args(["checker", op]), code);
    let dir = root.join(".rustylr/checker");
    let exe = dir.join("rustylr-check");
    let fallback = root.join("tools/rustylr-check");
    let grammar = "example.rustylr";
    fs::write(root.join(grammar), "%%\n%tokentype char; %start S; S: 'x';").unwrap();
    let generate = |code| run(cli(root).args(["--require-verification", grammar]), code);

    assert!(checker("status", 0).contains("No user installation"));
    assert!(!dir.exists());
    let good = CHECKER;
    bundle(root, good);
    checker("install", 0);
    fs::write(&fallback, "broken PATH entry").unwrap();
    assert!(checker("status", 0).contains(&format!("CLI selection: {}", exe.display())));
    generate(0);
    // Rejected downloads and failed test generations leave the working copy intact.
    let sums = root.join("SHA256SUMS");
    let list = fs::read_to_string(&sums).unwrap();
    fs::write(&sums, list.repeat(2)).unwrap();
    assert!(checker("install", 1).contains("exactly one"));
    fs::write(sums, format!("{}{}", "0".repeat(64), &list[64..])).unwrap();
    assert!(checker("install", 1).contains("SHA-256 mismatch"));
    for bad in ["#!/bin/sh\nexit 1\n", "#!/bin/sh\ncat >/dev/null\n"] {
        bundle(root, bad);
        assert!(checker("install", 1).contains("failed a test generation"));
    }
    assert_eq!(fs::read_to_string(&exe).unwrap(), good);
    generate(0);

    let mut receipt: serde_json::Value =
        serde_json::from_slice(&fs::read(dir.join(RECEIPT)).unwrap()).unwrap();
    receipt["certificate_version"] = 0.into();
    fs::write(dir.join(RECEIPT), receipt.to_string()).unwrap();
    let report = checker("status", 0);
    assert!(
        report.contains("Incompatible")
            && report.contains(&format!("CLI selection: {}", fallback.display()))
    );
    fs::remove_file(&fallback).unwrap();
    assert!(generate(1).contains("does not match"));
    assert!(run(cli(root).arg(grammar), 0).contains("skipped verification"));
    symlink(&dir, root.join("alias")).unwrap();
    assert!(
        run(
            cli(root)
                .env(
                    "PATH",
                    std::env::join_paths([dir.clone(), root.join("alias")]).unwrap()
                )
                .args(["--require-verification", grammar]),
            1
        )
        .contains("does not match")
    );

    bundle(root, good);
    checker("install", 0);
    generate(0);
    fs::write(&exe, "corrupt").unwrap();
    assert!(checker("status", 1).contains("SHA-256 mismatch"));
    let companion = root.join("rustylr-check");
    fs::write(&companion, "companion").unwrap();
    assert!(checker("status", 1).contains(&format!("CLI selection: {}", companion.display())));
    checker("install", 0);
    assert!(checker("status", 0).contains(&format!("CLI selection: {}", companion.display())));
    let other = root.join("explicit");
    fs::write(&other, "override").unwrap();
    let report = run(
        cli(root)
            .env("RUSTYLR_CHECKER", &other)
            .args(["checker", "status"]),
        0,
    );
    assert!(report.contains(&format!("CLI selection: {}", other.display())));
    fs::write(dir.join("keep"), "unrelated").unwrap();
    run(
        cli(root)
            .env("RUSTYLR_CHECKER", &other)
            .args(["checker", "uninstall"]),
        0,
    );
    checker("uninstall", 0);
    assert!(!exe.exists() && !dir.join(RECEIPT).exists());
    assert!(dir.join("keep").exists() && other.exists() && companion.exists());
    let result = checker("install", 1);
    assert!(result.contains("keep") && !result.contains("Downloading"));
}

#[test]
fn repair_a_damaged_receipt_without_deleting_the_previous_files() {
    let home = setup();
    let root = home.path();
    let dir = root.join(".rustylr/checker");
    fs::create_dir_all(&dir).unwrap();
    fs::write(dir.join(RECEIPT), "{").unwrap();
    fs::write(dir.join("rustylr-check"), "unknown").unwrap();
    assert!(run(cli(root).args(["checker", "uninstall"]), 1).contains("to repair"));
    bundle(root, CHECKER);
    assert!(run(cli(root).args(["checker", "install"]), 0).contains("preserved"));
    run(cli(root).args(["checker", "status"]), 0);
    let saved = fs::read_dir(dir.parent().unwrap())
        .unwrap()
        .map(|e| e.unwrap().path())
        .find(|path| {
            path.file_name()
                .unwrap()
                .to_string_lossy()
                .starts_with(".previous-")
        })
        .unwrap();
    assert_eq!(
        fs::read_to_string(saved.join("checker/rustylr-check")).unwrap(),
        "unknown"
    );
}

#[test]
fn inaccessible_home_does_not_hide_path() {
    let home = setup();
    let root = home.path();
    let blocked = root.join("blocked");
    fs::create_dir(&blocked).unwrap();
    fs::set_permissions(&blocked, fs::Permissions::from_mode(0)).unwrap();
    let fallback = root.join("tools/rustylr-check");
    fs::write(&fallback, "selected").unwrap();
    let report = run(
        cli(root).env("HOME", &blocked).args(["checker", "status"]),
        0,
    );
    fs::set_permissions(&blocked, fs::Permissions::from_mode(0o700)).unwrap();
    assert!(report.contains(&format!("CLI selection: {}", fallback.display())));
    let report = run(
        cli(root)
            .env("HOME", "/dev/null")
            .args(["checker", "status"]),
        0,
    );
    assert!(report.contains(&format!("CLI selection: {}", fallback.display())));
}

#[test]
fn reject_a_bundle_for_a_different_release_or_executable() {
    let home = setup();
    let root = home.path();
    let tag = release_tag();
    let dir = format!("rustylr-{tag}-linux-x86_64");
    let manifest = root.join(&dir).join("BUILD.json");
    for (field, bad, reason) in [
        ("tag", serde_json::json!("v0.0.1"), "does not match"),
        ("target", serde_json::json!("arm"), "does not match"),
        (
            "sha256",
            serde_json::json!({"rustylr-check": "0".repeat(64)}),
            "SHA-256 mismatch",
        ),
    ] {
        bundle(root, "#!/bin/sh\nexit 0\n");
        let mut build: serde_json::Value =
            serde_json::from_slice(&fs::read(&manifest).unwrap()).unwrap();
        build[field] = bad;
        fs::write(&manifest, build.to_string()).unwrap();
        archive(root, &dir);
        assert!(run(cli(root).args(["checker", "install"]), 1).contains(reason));
        assert!(!root.join(".rustylr/checker").exists());
    }
}

#[test]
fn never_modify_a_redirected_or_unmanaged_installation() {
    let home = setup();
    let root = home.path();
    let dir = root.join(".rustylr/checker");
    let external = root.join("external");
    fs::create_dir_all(&external).unwrap();
    fs::write(external.join("rustylr-check"), "manual").unwrap();
    fs::create_dir(dir.parent().unwrap()).unwrap();
    symlink(&external, &dir).unwrap();
    for op in ["install", "uninstall"] {
        assert!(run(cli(root).args(["checker", op]), 1).contains("Expected a directory"));
    }
    fs::remove_file(&dir).unwrap();
    fs::rename(external, &dir).unwrap();
    assert!(run(cli(root).args(["checker", "uninstall"]), 1).contains("unmanaged"));
    assert_eq!(
        fs::read_to_string(dir.join("rustylr-check")).unwrap(),
        "manual"
    );
}
