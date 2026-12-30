use std::fs;
use std::path::Path;
use std::process::{Command, Output};

const INPUT: &str = "%%\n%tokentype char; %start S; S(usize): xs='a'+ { xs.len() };";
const EXPLAIN: &str = "--explain-optimization";

fn run(dir: &Path, args: &[&str], code: i32) -> Output {
    let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
        .current_dir(dir)
        .args(args)
        .output()
        .unwrap();
    assert_eq!(result.status.code(), Some(code), "{result:?}");
    result
}

#[test]
fn explanation_agrees_across_modes_and_preserves_output() {
    let dir = tempfile::tempdir().unwrap();
    let dir = dir.path();
    let output = dir.join("out.tab.rs");
    fs::write(dir.join("input"), INPUT).unwrap();
    let stdout = |args: &[&str]| String::from_utf8(run(dir, args, 0).stdout).unwrap();

    let report = stdout(&["--analyze", EXPLAIN, "input"]);
    assert!(!output.exists());
    assert!(report.contains("shared packed direct tables"), "{report}");
    assert!(report.contains("left recursion, count only"), "{report}");
    assert!(report.contains("Folded terminal shifts    2"), "{report}");
    assert!(!stdout(&["input"]).contains("Estimated lookup bytes"));
    let original = fs::read(&output).unwrap();
    assert!(stdout(&[EXPLAIN, "input"]).ends_with(&report));
    assert_eq!(fs::read(&output).unwrap(), original);
    assert!(stdout(&["--check", EXPLAIN, "input"]).ends_with(&report));
    let listing = stdout(&["--analyze", EXPLAIN, "--state", "0", "input"]);
    assert!(listing.starts_with(&report) && listing.contains("State 0:"));

    fs::write(&output, "stale").unwrap();
    run(dir, &["--check", EXPLAIN, "input"], 1);
    assert_eq!(fs::read(&output).unwrap(), b"stale");
}

#[test]
fn explains_overrides_and_compares_layouts_even_when_forced() {
    let dir = tempfile::tempdir().unwrap();
    let dir = dir.path();
    fs::write(dir.join("input"), format!("{INPUT}\n%optimize size;")).unwrap();
    let report = |options: &[&str]| {
        let mut args = vec!["--analyze", EXPLAIN, "input"];
        args.extend(options);
        let out = String::from_utf8(run(dir, &args, 0).stdout).unwrap();
        assert!(
            out.contains("DirectDense 168, DenseFlat 134, SparseFlat 144 (before row sharing)"),
            "{out}"
        );
        out
    };
    let size = report(&["--dense-limit", "1"]);
    assert!(size.contains("auto (--dense-limit ignored in size mode)"));
    assert!(
        size.contains("SparseFlat (size mode with automatic layout)"),
        "{size}"
    );
    assert!(size.contains("SparseFlat without packed tables (size mode)"));
    assert!(!size.contains("Packed lookup bytes"));

    let sparse = report(&["--optimize", "speed", "--layout", "sparse"]);
    assert!(sparse.contains("SparseFlat plus separate packed direct tables (explicit layout)"));
    assert!(sparse.contains("Packed lookup bytes       168"));
    let dense = report(&["--layout", "dense", "--dense-limit", "0"]);
    assert!(dense.contains("--dense-limit ignored"));
    assert!(dense.contains("DirectDense without packed tables (size mode)"));

    // Auto can share the direct tables even if the flat layout would use row spans.
    let auto = report(&["--optimize", "balanced", "--dense-limit", "0"]);
    assert!(
        auto.contains("DenseFlat (DirectDense exceeds 0 bytes")
            && auto.contains("below 2.5x SparseFlat")
    );
    assert!(auto.contains("shared packed direct tables"));
}

#[test]
fn invalid_options_and_denied_conflicts_produce_no_report() {
    let dir = tempfile::tempdir().unwrap();
    let dir = dir.path();
    run(dir, &[EXPLAIN], 2);
    run(dir, &[EXPLAIN, "--no-optimization", "input"], 2);
    fs::write(
        dir.join("input"),
        "%%\n%deny conflicts; %tokentype char; %start S; S: S S | 'a';",
    )
    .unwrap();
    let result = run(dir, &[EXPLAIN, "--no-conflict", "input"], 1);
    assert!(!String::from_utf8_lossy(&result.stdout).contains("Estimated lookup bytes"));
    assert!(!dir.join("out.tab.rs").exists());
}
