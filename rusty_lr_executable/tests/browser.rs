//! End-to-end checks for the shipped CLI, with no network or shared cache.
use serde_json::{Value, json};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};
const MULTIPLE: &str = include_str!("../../example/diagnostics/multiple.rustylr");
const THREE: &str = include_str!("../../example/diagnostics/three.rustylr");

fn run(dir: &Path, args: &[&str]) -> String {
    let out = Command::new(env!("CARGO_BIN_EXE_rustylr"))
        .current_dir(dir)
        .env("RUSTYLR_REPORT_DIR", dir)
        .args(args)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    String::from_utf8(out.stdout).unwrap()
}

fn files(dir: &Path, suffix: &str) -> Vec<PathBuf> {
    fs::read_dir(dir)
        .unwrap()
        .map(|f| f.unwrap().path())
        .filter(|p| p.extension().is_some_and(|s| s == suffix))
        .collect()
}

fn document(dir: &Path) -> Value {
    let list = files(dir, "html");
    assert_eq!(list.len(), 1);
    let page = fs::read_to_string(&list[0]).unwrap();
    assert!(page.len() < 12000);
    let script = page
        .split_once("type=\"application/json\">")
        .unwrap()
        .1
        .split_once("</script>")
        .unwrap()
        .0;
    assert!(!script.contains('<'));
    serde_json::from_str(script).unwrap()
}

fn urls(text: &str) -> Vec<&str> {
    text.split_whitespace()
        .filter(|s| s.starts_with("file:///"))
        .collect()
}

#[test]
fn reuse_source_path_replace_snapshot_and_invalidate_old_links() {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path().join("reports #1");
    fs::create_dir(&dir).unwrap();
    let path = dir.join("g.rustylr");
    let source = format!("// </script>\n{MULTIPLE}");
    fs::write(&path, &source).unwrap();
    let args = ["--playground-links", "always", "g.rustylr", "g.rs"];
    let plain = run(&dir, &["g.rustylr", "plain.rs"]);
    assert!(urls(&plain).is_empty() && files(&dir, "html").is_empty());
    let first = run(&dir, &args);
    let url = urls(&first)[0];
    assert!(url.contains("reports%20%231/") && url.contains("#v1/"));
    assert!(first.find("Parse order").unwrap() < first.find(url).unwrap());
    assert!(first.find(url).unwrap() < first.find("help: Specify").unwrap());
    let doc = document(&dir);
    assert_eq!(doc["grammar"], source);
    assert_eq!(doc["targets"][0]["input"], "1n+n+n");
    assert_eq!(doc["targets"][0]["conflict"]["fork"], 7);
    assert_eq!(
        fs::read(dir.join("g.rs")).unwrap(),
        fs::read(dir.join("plain.rs")).unwrap()
    );
    let viewer = files(&dir, "js").pop().unwrap();
    let time = fs::metadata(&viewer).unwrap().modified().unwrap();
    fs::write(&path, THREE).unwrap();
    let second = run(
        &dir,
        &["--playground-links", "always", "./g.rustylr", "other.rs"],
    );
    let pairs = urls(&second);
    assert_eq!(pairs.len(), 3);
    for (n, new) in pairs.iter().enumerate() {
        assert_eq!(new.split('?').next(), url.split('?').next());
        assert_ne!(new.split('#').next(), url.split('#').next());
        assert_ne!(new.split('/').nth_back(1), url.split('/').nth_back(1));
        assert!(new.ends_with(&format!("/{}", n + 1)));
    }
    let doc = document(&dir);
    assert_eq!(doc["grammar"], THREE);
    assert_eq!(doc["targets"][2]["conflict"]["branches"], json!([1, 2]));
    assert_eq!(files(&dir, "js").len(), 1);
    assert_eq!(time, fs::metadata(&viewer).unwrap().modified().unwrap());
    fs::write(&path, "%%\n%tokentype char; %start S; S: 'p';").unwrap();
    assert!(urls(&run(&dir, &args)).is_empty());
    assert_eq!(document(&dir)["targets"], json!([]));
}

#[test]
fn same_basename_in_other_directory_and_machine_output() {
    let tmp = tempfile::tempdir().unwrap();
    let d = tmp.path();
    for folder in ["a", "b"] {
        fs::create_dir(d.join(folder)).unwrap();
        let name = format!("{folder}/same.rustylr");
        fs::write(d.join(&name), THREE).unwrap();
        run(d, &["--playground-links", "always", &name, "out.rs"]);
    }
    assert_eq!(files(d, "html").len(), 2);
    assert_eq!(files(d, "js").len(), 1);
    let sample = "diagnostics/multiple";
    let output = run(
        d,
        &[
            "playground",
            "--sample",
            sample,
            "--json",
            "--playground-links",
            "always",
        ],
    );
    assert!(serde_json::from_str::<Value>(&output).is_ok());
    assert!(
        urls(&run(
            d,
            &["--playground-links", "never", "a/same.rustylr", "out.rs"]
        ))
        .is_empty()
    );
    assert!(
        urls(&run(
            d,
            &[
                "--playground-links",
                "always",
                "--check",
                "a/same.rustylr",
                "out.rs"
            ]
        ))
        .is_empty()
    );
    assert_eq!(files(d, "html").len(), 2);
}

#[test]
fn console_and_analysis_share_the_typed_targets() {
    let tmp = tempfile::tempdir().unwrap();
    let d = tmp.path();
    fs::write(d.join("m.rustylr"), MULTIPLE).unwrap();
    let check = |args: &[&str]| {
        let mut params = vec!["--playground-links", "always"];
        params.extend_from_slice(args);
        assert!(!urls(&run(d, &params)).is_empty());
        let doc = document(d);
        doc["targets"].as_array().unwrap().last().unwrap().clone()
    };
    assert_eq!(
        check(&["playground", "m.rustylr", "--diagram", "--rule", "Expr"]),
        json!({"op":"diagram","rule":"Expr"})
    );
    assert_eq!(
        check(&["--analyze", "--analysis-state", "6", "m.rustylr"]),
        json!({"op":"state","analysis":true,"level":"none","index":6})
    );
    assert_eq!(
        check(&["--analyze", "--optimize", "balanced", "m.rustylr"]),
        json!({"op":"analyze","level":"balanced"})
    );
    assert_eq!(
        check(&[
            "--analyze",
            "--optimize",
            "size",
            "--explain-optimization",
            "m.rustylr"
        ]),
        json!({"op":"optimization","level":"size"})
    );
    assert_eq!(
        check(&[
            "playground",
            "m.rustylr",
            "2pbcy",
            "--replay",
            "balanced",
            "--mode",
            "batch"
        ]),
        json!({"op":"replay","input":"2pbcy","start":"S","level":"balanced","mode":"batch"})
    );
}

#[test]
fn skip_suppressed_incomplete_or_unavailable_replays() {
    let tmp = tempfile::tempdir().unwrap();
    let d = tmp.path();
    let path = d.join("g.rustylr");
    for src in [
        MULTIPLE.replace("%%", "%%\n%allow shift_reduce_conflict('+');"),
        "%%\n%tokentype char; %optimize none; %start S; S: E '!' '?'; E: E '+' E | 'n';".to_owned(),
    ] {
        fs::write(&path, src).unwrap();
        assert!(urls(&run(d, &["g.rustylr", "--playground-links", "always"])).is_empty());
    }
    fs::write(path, MULTIPLE).unwrap();
    assert!(
        urls(&run(
            d,
            &["g.rustylr", "--playground-links", "always", "-c"]
        ))
        .is_empty()
    );
    assert!(files(d, "html").is_empty());
    assert!(files(d, "js").is_empty());
}

#[test]
fn concurrent_writers_publish_complete_documents_and_restore_a_missing_viewer() {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path();
    fs::write(dir.join("g.rustylr"), THREE).unwrap();
    let generate = || {
        run(
            dir,
            &["--analyze", "--playground-links", "always", "g.rustylr"],
        )
    };
    std::thread::scope(|scope| {
        let tasks: Vec<_> = (0..4).map(|_| scope.spawn(generate)).collect();
        for task in tasks {
            assert_eq!(urls(&task.join().unwrap()).len(), 4);
        }
    });
    assert_eq!(document(dir)["targets"].as_array().unwrap().len(), 4);
    let viewer = files(dir, "js").pop().unwrap();
    let contents = fs::read(&viewer).unwrap();
    fs::remove_file(&viewer).unwrap();
    assert_eq!(urls(&generate()).len(), 4);
    assert_eq!(fs::read(&viewer).unwrap(), contents);
    fs::write(&viewer, "unrelated").unwrap();
    let output = generate();
    assert!(output.contains("grammar is ambiguous") && urls(&output).is_empty());
    assert_eq!(fs::read(&viewer).unwrap(), b"unrelated");
}
