use std::fs;
use std::path::PathBuf;
use std::process::{Command, Output};
use std::time::{SystemTime, UNIX_EPOCH};

struct Fixture {
    dir: PathBuf,
}

impl Fixture {
    fn new(name: &str) -> Self {
        let stamp = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let dir =
            std::env::temp_dir().join(format!("rustylr-{name}-{}-{stamp}", std::process::id()));
        fs::create_dir(&dir).unwrap();
        let fixture = Self { dir };
        fs::write(
            fixture.dir.join("input.rustylr"),
            "%%\n%tokentype char; %start S; S: 'a';",
        )
        .unwrap();
        fixture
    }

    fn run(&self, args: &[&str]) -> Output {
        Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .current_dir(&self.dir)
            .args(args)
            .output()
            .unwrap()
    }
}

impl Drop for Fixture {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.dir);
    }
}

#[test]
fn output_write_errors_fail_generation() {
    let fixture = Fixture::new("write-error");
    fs::create_dir(fixture.dir.join("dest-dir")).unwrap();
    for path in ["dest-dir", "missing/parser.rs"] {
        let result = fixture.run(&["input.rustylr", path]);
        assert_eq!(result.status.code(), Some(1), "{result:?}");
        let stderr = String::from_utf8_lossy(&result.stderr);
        assert!(stderr.contains("Error writing output file"), "{result:?}");
        assert!(stderr.contains(path), "{result:?}");
    }
    assert!(fixture.dir.join("dest-dir").is_dir());
    assert!(!fixture.dir.join("missing").exists());
}

#[test]
fn missing_state_never_creates_or_overwrites_output() {
    let fixture = Fixture::new("missing-state");
    let modes: &[&[&str]] = &[&["--analyze"], &["--check"], &[]];
    let destinations: &[&[&str]] = &[&["input.rustylr"], &["input.rustylr", "parser.rs"]];
    let outputs = [
        fixture.dir.join("out.tab.rs"),
        fixture.dir.join("parser.rs"),
    ];
    for (option, label) in [("--state", "State"), ("--analysis-state", "Analysis state")] {
        for mode in modes {
            for destination in destinations {
                let args = [*mode, &[option, "999999"], *destination].concat();
                let check = || {
                    let result = fixture.run(&args);
                    assert_eq!(result.status.code(), Some(1), "{args:?} {result:?}");
                    let message = format!("{label} 999999 does not exist.");
                    assert!(
                        String::from_utf8_lossy(&result.stderr).contains(&message),
                        "{result:?}"
                    );
                    assert!(!String::from_utf8_lossy(&result.stdout).contains(&message));
                };

                check();
                for path in &outputs {
                    assert!(!path.exists(), "{args:?} created {path:?}");
                    fs::write(path, "original").unwrap();
                }
                check();
                for path in &outputs {
                    assert_eq!(fs::read(path).unwrap(), b"original", "{args:?} {path:?}");
                    fs::remove_file(path).unwrap();
                }
            }
        }
    }
}

#[test]
fn valid_state_still_prints_and_generates() {
    let fixture = Fixture::new("valid-state");
    let result = fixture.run(&["input.rustylr", "parser.rs", "--state", "0"]);
    assert_eq!(result.status.code(), Some(0), "{result:?}");
    assert!(String::from_utf8_lossy(&result.stdout).contains("State 0:"));
    assert!(!fs::read(fixture.dir.join("parser.rs")).unwrap().is_empty());
}

#[test]
fn argument_and_grammar_errors_precede_state_lookup() {
    let fixture = Fixture::new("state-errors");
    fs::write(
        fixture.dir.join("input.rustylr"),
        "%%\n%tokentype char; %start S; S: S;",
    )
    .unwrap();
    for option in ["--state", "--analysis-state"] {
        let malformed = fixture.run(&[option, "abc", "input.rustylr"]);
        assert_eq!(malformed.status.code(), Some(2), "{malformed:?}");
        assert!(String::from_utf8_lossy(&malformed.stderr).contains(option));

        let invalid = fixture.run(&[option, "999999", "input.rustylr"]);
        assert_eq!(invalid.status.code(), Some(1), "{invalid:?}");
        let text = String::from_utf8_lossy(&invalid.stdout).to_string()
            + &String::from_utf8_lossy(&invalid.stderr);
        assert!(text.contains("cannot derive a finite token sequence"));
        assert!(!text.contains("999999 does not exist."));
    }
    let both = fixture.run(&["--state", "0", "--analysis-state", "0", "input.rustylr"]);
    assert_eq!(both.status.code(), Some(2), "{both:?}");
    assert!(!fixture.dir.join("out.tab.rs").exists());
}

#[cfg(target_os = "linux")]
#[test]
fn partial_write_keeps_the_old_parser_and_cleans_up() {
    let fixture = Fixture::new("partial-write");
    let output = fixture.dir.join("parser.rs");
    let normal = fixture.run(&["input.rustylr", "parser.rs"]);
    assert!(normal.status.success(), "{normal:?}");
    assert!(fs::metadata(&output).unwrap().len() > 1024);
    fs::remove_file(&output).unwrap();

    for existing in [false, true] {
        if existing {
            fs::write(&output, b"original").unwrap();
        }
        // Limit only the CLI process. Ignoring SIGXFSZ turns the short write into
        // an I/O error so the normal cleanup path runs.
        let result = Command::new("sh")
            .current_dir(&fixture.dir)
            .args(["-c", r#"trap '' XFSZ && ulimit -f 1 && exec "$@""#, "sh"])
            .args([env!("CARGO_BIN_EXE_rustylr"), "input.rustylr", "parser.rs"])
            .output()
            .unwrap();
        assert_eq!(result.status.code(), Some(1), "{result:?}");
        assert!(String::from_utf8_lossy(&result.stderr).contains("Error writing output file"));
        if existing {
            assert_eq!(fs::read(&output).unwrap(), b"original");
        } else {
            assert!(!output.exists());
        }
        assert_eq!(
            fs::read_dir(&fixture.dir).unwrap().count(),
            1 + usize::from(existing)
        );
    }
}

#[test]
fn replacement_preserves_the_old_contents_at_other_hard_links() {
    let fixture = Fixture::new("replace");
    let output = fixture.dir.join("out.tab.rs");
    let alias = fixture.dir.join("previous.rs");
    fs::write(&output, "original").unwrap();
    fs::hard_link(&output, &alias).unwrap();
    let result = fixture.run(&["input.rustylr"]);
    assert!(result.status.success(), "{result:?}");
    assert_eq!(fs::read(alias).unwrap(), b"original");
    assert!(
        fs::read_to_string(output)
            .unwrap()
            .contains("Generated Codes Begin")
    );
}

#[cfg(unix)]
#[test]
fn output_permissions_follow_creation_mode_and_preserve_existing_access() {
    use std::os::unix::fs::PermissionsExt;
    let fixture = Fixture::new("permissions");
    let output = fixture.dir.join("parser.rs");
    let mode = |path: &std::path::Path| fs::metadata(path).unwrap().permissions().mode() & 0o7777;
    let result = fixture.run(&["input.rustylr", "parser.rs"]);
    assert!(result.status.success(), "{result:?}");
    assert_eq!(mode(&output), mode(&fixture.dir.join("input.rustylr")));

    fs::set_permissions(&output, fs::Permissions::from_mode(0o4750)).unwrap();
    let result = fixture.run(&["input.rustylr", "parser.rs"]);
    assert!(result.status.success(), "{result:?}");
    assert_eq!(mode(&output), 0o750);

    fs::set_permissions(&output, fs::Permissions::from_mode(0o444)).unwrap();
    let before = fs::read(&output).unwrap();
    let checked = fixture.run(&["--check", "input.rustylr", "parser.rs"]);
    assert!(checked.status.success(), "{checked:?}");
    let result = fixture.run(&["input.rustylr", "parser.rs", "--no-format"]);
    assert_eq!(result.status.code(), Some(1), "{result:?}");
    assert_eq!(fs::read(&output).unwrap(), before);
    assert_eq!(mode(&output), 0o444);
}

#[cfg(unix)]
#[test]
fn symlinks_keep_pointing_to_the_replaced_or_new_parser() {
    use std::os::unix::fs::symlink;
    let fixture = Fixture::new("symlinks");
    let subdir = fixture.dir.join("generated");
    fs::create_dir(&subdir).unwrap();
    let link = fixture.dir.join("parser.rs");
    let next = subdir.join("current");
    let target = subdir.join("actual.rs");
    symlink(&next, &link).unwrap();
    symlink("actual.rs", &next).unwrap();

    let missing = fixture.run(&["--check", "input.rustylr", "parser.rs"]);
    assert_eq!(missing.status.code(), Some(1), "{missing:?}");
    assert!(!target.exists());
    assert_eq!(fs::read_link(&link).unwrap(), next);

    for existing in [false, true] {
        if existing {
            fs::write(&target, "old").unwrap();
        }
        let result = fixture.run(&["input.rustylr", "parser.rs"]);
        assert!(result.status.success(), "{result:?}");
        assert_eq!(fs::read_link(&link).unwrap(), next);
        assert_eq!(fs::read_link(&next).unwrap(), PathBuf::from("actual.rs"));
        assert!(
            fs::read_to_string(&target)
                .unwrap()
                .contains("Generated Codes Begin")
        );
    }

    fs::remove_file(&target).unwrap();
    symlink("current", &target).unwrap();
    let result = fixture.run(&["input.rustylr", "parser.rs"]);
    assert_eq!(result.status.code(), Some(1), "{result:?}");
    assert_eq!(fs::read_link(&target).unwrap(), PathBuf::from("current"));
}

#[cfg(target_os = "linux")]
#[test]
fn pipe_output_is_written_directly() {
    let fixture = Fixture::new("pipe");
    // The captured stdout is a pipe behind a procfs symlink.
    let result = fixture.run(&["input.rustylr", "/proc/self/fd/1"]);
    assert!(result.status.success(), "{result:?}");
    assert!(String::from_utf8_lossy(&result.stdout).contains("Generated Codes Begin"));
}

#[cfg(windows)]
#[test]
fn windows_null_device_accepts_output() {
    let fixture = Fixture::new("nul");
    let result = fixture.run(&["input.rustylr", "NUL"]);
    assert!(result.status.success(), "{result:?}");
}

#[cfg(windows)]
#[test]
fn failed_replacement_keeps_the_locked_parser_and_cleans_up() {
    use std::os::windows::fs::OpenOptionsExt;
    let fixture = Fixture::new("locked");
    let output = fixture.dir.join("parser.rs");
    fs::write(&output, "original").unwrap();
    // Share reads and writes but deny deletion, so only the final rename fails.
    let _lock = fs::File::options()
        .read(true)
        .share_mode(0x01 | 0x02)
        .open(&output)
        .unwrap();
    let result = fixture.run(&["input.rustylr", "parser.rs"]);
    assert_eq!(result.status.code(), Some(1), "{result:?}");
    assert!(String::from_utf8_lossy(&result.stderr).contains("Error writing output file"));
    assert_eq!(fs::read(output).unwrap(), b"original");
    assert_eq!(fs::read_dir(&fixture.dir).unwrap().count(), 2);
}

#[test]
fn analysis_state_preserves_generation_and_denied_conflict_errors() {
    let fixture = Fixture::new("analysis-state");
    let source = include_str!("../../example/diagnostics/multiple.rustylr");
    let path = fixture.dir.join("input.rustylr");
    fs::write(&path, source).unwrap();
    let args = ["--optimize", "balanced", "input.rustylr", "parser.rs"];
    let dest = fixture.dir.join("parser.rs");
    assert!(fixture.run(&args).status.success());
    let expected = fs::read(&dest).unwrap();
    fs::write(&dest, "original").unwrap();
    let inspect = [&args[..], &["-c", "--analysis-state", "16"]].concat();
    let generated = fixture.run(&inspect);
    assert!(generated.status.success(), "{generated:?}");
    assert!(String::from_utf8_lossy(&generated.stdout).contains("Analysis state 16:"));
    assert_eq!(fs::read(&dest).unwrap(), expected);

    let checked = fixture.run(&[&inspect[..], &["--check"]].concat());
    assert!(checked.status.success(), "{checked:?}");
    assert_eq!(checked.stdout, generated.stdout);
    assert!(!String::from_utf8_lossy(&checked.stdout).contains("shift_reduce_conflict"));
    let reported = fixture.run(&[&args[..], &["--check"]].concat());
    assert!(reported.status.success(), "{reported:?}");
    assert!(String::from_utf8_lossy(&reported.stdout).contains("shift_reduce_conflict"));

    fs::write(path, source.replace("%%", "%% %deny conflicts;")).unwrap();
    fs::write(&dest, "original").unwrap();
    let denied = fixture.run(&inspect);
    assert_eq!(denied.status.code(), Some(1), "{denied:?}");
    let text = String::from_utf8_lossy(&denied.stdout).to_string()
        + &String::from_utf8_lossy(&denied.stderr);
    assert!(text.contains("because of `%deny conflicts;`"), "{text}");
    assert!(
        !text.contains("Analysis state 16:") && !text.contains("--analysis-state"),
        "{text}"
    );
    assert_eq!(fs::read(dest).unwrap(), b"original");
}

#[test]
fn check_compares_the_exact_generation_output_without_replacing_it() {
    let fixture = Fixture::new("check");
    let path = fixture.dir.join("parser.rs");
    let args = [
        "-c",
        "--no-format",
        "--layout",
        "sparse",
        "--optimize",
        "none",
        "input.rustylr",
        "parser.rs",
    ];
    let generated = fixture.run(&args);
    assert!(generated.status.success(), "{generated:?}");
    let expected = fs::read(&path).unwrap();
    // A successful check must neither rewrite in place nor replace the file.
    fs::File::options()
        .write(true)
        .open(&path)
        .unwrap()
        .set_modified(UNIX_EPOCH)
        .unwrap();
    let before = fs::metadata(&path).unwrap().modified().unwrap();
    let check = [&["--check", "--state", "0"][..], &args].concat();
    let result = fixture.run(&check);
    assert_eq!(result.status.code(), Some(0), "{result:?}");
    assert!(String::from_utf8_lossy(&result.stdout).contains("State 0:"));
    assert_eq!(fs::metadata(&path).unwrap().modified().unwrap(), before);

    let different = fixture.run(&["--check", "input.rustylr", "parser.rs"]);
    assert_eq!(different.status.code(), Some(1), "{different:?}");
    assert_eq!(fs::read(&path).unwrap(), expected);

    let mut stale = expected;
    stale.push(0xff);
    fs::write(&path, &stale).unwrap();
    let result = fixture.run(&check);
    assert_eq!(result.status.code(), Some(1), "{result:?}");
    assert!(String::from_utf8_lossy(&result.stderr).contains("out of date: parser.rs"));
    assert_eq!(fs::read(&path).unwrap(), stale);
}

#[test]
fn check_distinguishes_missing_and_unreadable_output() {
    let fixture = Fixture::new("check-read");
    let default = fixture.dir.join("out.tab.rs");
    let check = ["--check", "input.rustylr"];
    let missing = fixture.run(&check);
    assert_eq!(missing.status.code(), Some(1), "{missing:?}");
    assert!(String::from_utf8_lossy(&missing.stderr).contains("missing: out.tab.rs"));
    assert!(!default.exists());

    assert!(fixture.run(&["input.rustylr"]).status.success());
    assert!(fixture.run(&check).status.success());
    fs::create_dir(fixture.dir.join("dest-dir")).unwrap();
    let unreadable = fixture.run(&["--check", "input.rustylr", "dest-dir"]);
    assert_eq!(unreadable.status.code(), Some(1), "{unreadable:?}");
    assert!(
        String::from_utf8_lossy(&unreadable.stderr).contains("Error reading output file: dest-dir")
    );
    assert!(fixture.dir.join("dest-dir").is_dir());
}

#[test]
fn check_rejects_invalid_arguments_and_reports_grammar_errors_first() {
    let fixture = Fixture::new("check-errors");
    let path = fixture.dir.join("parser.rs");
    fs::write(&path, "original").unwrap();
    for args in [
        &["--check"][..],
        &["--check", "--analyze", "input.rustylr", "parser.rs"],
    ] {
        let result = fixture.run(args);
        assert_eq!(result.status.code(), Some(2), "{result:?}");
    }
    fs::write(
        fixture.dir.join("input.rustylr"),
        "%%\n%tokentype char; %start S; S: S;",
    )
    .unwrap();
    let result = fixture.run(&["--check", "input.rustylr", "parser.rs"]);
    assert_eq!(result.status.code(), Some(1), "{result:?}");
    let text = String::from_utf8_lossy(&result.stdout).to_string()
        + &String::from_utf8_lossy(&result.stderr);
    assert!(
        text.contains("cannot derive a finite token sequence"),
        "{text}"
    );
    assert!(!text.contains("out of date"));
    assert_eq!(fs::read(path).unwrap(), b"original");
    assert!(!fixture.dir.join("out.tab.rs").exists());
}
