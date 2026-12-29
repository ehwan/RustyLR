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
    let cases: &[&[&str]] = &[
        &["--analyze", "--state", "999999", "input.rustylr"],
        &[
            "--analyze",
            "--state",
            "999999",
            "input.rustylr",
            "parser.rs",
        ],
        &["--state", "999999", "input.rustylr"],
        &["--state", "999999", "input.rustylr", "parser.rs"],
    ];
    let outputs = [
        fixture.dir.join("out.tab.rs"),
        fixture.dir.join("parser.rs"),
    ];
    for args in cases {
        let check = || {
            let result = fixture.run(args);
            assert_eq!(result.status.code(), Some(1), "{args:?} {result:?}");
            let message = "State 999999 does not exist.";
            assert!(String::from_utf8_lossy(&result.stderr).contains(message));
            assert!(!String::from_utf8_lossy(&result.stdout).contains(message));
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
    let malformed = fixture.run(&["--state", "abc", "input.rustylr"]);
    assert_eq!(malformed.status.code(), Some(2), "{malformed:?}");
    assert!(String::from_utf8_lossy(&malformed.stderr).contains("--state"));

    let invalid = fixture.run(&["--state", "999999", "input.rustylr"]);
    assert_eq!(invalid.status.code(), Some(1), "{invalid:?}");
    let text = String::from_utf8_lossy(&invalid.stdout).to_string()
        + &String::from_utf8_lossy(&invalid.stderr);
    assert!(text.contains("cannot derive a finite token sequence"));
    assert!(!text.contains("State 999999"));
    assert!(!fixture.dir.join("out.tab.rs").exists());
}
