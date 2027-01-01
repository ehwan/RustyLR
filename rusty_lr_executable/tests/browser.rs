//! End-to-end checks for the shipped CLI, with no network or shared cache.
use serde_json::{Value, json};
use std::{
    fs,
    io::Write,
    path::{Path, PathBuf},
    process::{Command, Stdio},
};
const MULTIPLE: &str = include_str!("../../example/diagnostics/multiple.rustylr");
const THREE: &str = include_str!("../../example/diagnostics/three.rustylr");
const PALETTE: &str = "%%
%optimize none;
%tokentype char;
%start Top;
%start Alt;
Top: Red '!' 'x' | Green '!' 'y' | Blue '!' 'z';
Red: 'λ';
Green: 'λ';
Blue: 'λ';
Alt: 't' 'a' 'i' | Half 'a' 'u';
Half: 't';";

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
fn lookahead_targets_are_keyed_by_cell_and_ordered_actions() {
    let tmp = tempfile::tempdir().unwrap();
    let d = tmp.path();
    fs::write(d.join("custom.rustylr"), PALETTE).unwrap();
    let plain = run(d, &["--analyze", "custom.rustylr"]);
    assert_eq!(
        plain,
        run(d, &["--analyze", "--compact-lookahead", "custom.rustylr"])
    );
    assert!(plain.contains("These alternatives"));
    let summary = run(
        d,
        &[
            "--analyze",
            "--compact-lookahead",
            "--playground-links",
            "always",
            "custom.rustylr",
        ],
    );
    assert!(summary.contains("reduce Half") && summary.contains(" / shift"));
    assert_eq!(summary.matches("k <= 2").count(), 4);
    assert!(!summary.contains("These alternatives") && !summary.contains("Backtrace for"));
    let doc = document(d);
    let targets = doc["targets"].as_array().unwrap();
    assert_eq!(urls(&summary).len(), 5);
    assert_eq!(targets[4]["op"], "analyze");
    let output = run(
        d,
        &[
            "playground",
            "custom.rustylr",
            "--analyze",
            "--json",
            "--playground-links",
            "always",
        ],
    );
    let json: Value = serde_json::from_str(&output).unwrap();
    let pairs = json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .flat_map(|r| r["lookahead"].as_array().into_iter().flatten())
        .collect::<Vec<_>>();
    assert_eq!(pairs.len(), 4);
    for (i, pair) in pairs.iter().enumerate() {
        assert_eq!(targets[i]["op"], "lookahead");
        assert_eq!(targets[i]["selection"], pair["selection"]);
        assert_eq!(pair["result"], json!({"kind":"bounded","tokens":2}));
    }
    assert_eq!(
        targets[1]["selection"]["state"],
        targets[3]["selection"]["state"]
    );
    assert_ne!(
        targets[1]["selection"]["actions"],
        targets[3]["selection"]["actions"]
    );
    assert_eq!(doc, document(d));
    run(
        d,
        &[
            "playground",
            "custom.rustylr",
            "--analyze",
            "--playground-links",
            "always",
        ],
    );
    assert_eq!(document(d)["targets"][4], targets[3]);

    // The viewer no longer matches its content-addressed name. Even forced
    // links must fall back to the full text if publication fails.
    fs::write(&files(d, "js")[0], "broken").unwrap();
    assert_eq!(
        plain,
        run(
            d,
            &[
                "--analyze",
                "--compact-lookahead",
                "--playground-links",
                "always",
                "custom.rustylr"
            ]
        )
    );
}

#[test]
fn unreachable_warnings_open_the_written_rule_even_after_optimization() {
    let tmp = tempfile::tempdir().unwrap();
    let d = tmp.path();
    let grammar = "%%\n%tokentype char; %start Root; %start Other;
        Root: 'a'; Other: 'x'; Lost: 'b' Leaf; Leaf: 'c';";
    let file = d.join("unreachable.rustylr");
    let args = [
        "--playground-links",
        "always",
        "unreachable.rustylr",
        "out.rs",
    ];
    fs::write(&file, grammar).unwrap();
    let output = run(d, &args);
    assert_eq!(urls(&output).len(), 2);
    for (name, url) in ["Lost", "Leaf"].iter().zip(urls(&output)) {
        let before = &output[..output.find(url).unwrap()];
        assert!(
            before
                .rsplit_once("Unreachable non-terminal")
                .unwrap()
                .1
                .contains(name)
        );
    }
    let doc = document(d);
    assert_eq!(
        doc["targets"][1],
        json!({"op":"diagram","rule":"Leaf","graph":"near","start":"Root"})
    );
    fs::write(
        &file,
        grammar.replace("%%", "%%\n%allow nonterm_unreachable(Lost);"),
    )
    .unwrap();
    let output = run(d, &args);
    assert_eq!(urls(&output).len(), 1);
    assert_eq!(document(d)["targets"][0]["rule"], "Leaf");
    assert!(!output.contains("nonterm_unreachable(Lost)"));
}

#[test]
fn failures_and_denied_conflicts_do_not_publish_partial_reports() {
    let tmp = tempfile::tempdir().unwrap();
    let d = tmp.path();
    for source in [
        PALETTE.replace("%%", "%%\n%deny conflicts;"),
        "%% %tokentype char; %start S; S: Missing;".into(),
    ] {
        fs::write(d.join("g.rustylr"), source).unwrap();
        let out = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .current_dir(d)
            .env("RUSTYLR_REPORT_DIR", d)
            .args([
                "--playground-links",
                "always",
                "--compact-lookahead",
                "g.rustylr",
                "out.rs",
            ])
            .output()
            .unwrap();
        assert!(!out.status.success());
        let text = format!(
            "{}{}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        assert!(text.contains("error") && urls(&text).is_empty());
        assert!(files(d, "html").is_empty() && files(d, "rs").is_empty());
    }
}

#[test]
fn preserve_uncertainty_and_mixed_evidence() {
    let tmp = tempfile::tempdir().unwrap();
    let d = tmp.path();
    let path = d.join("g.rustylr");
    let args = [
        "--compact-lookahead",
        "--playground-links",
        "always",
        "g.rustylr",
    ];
    fs::write(
        &path,
        MULTIPLE.replace("%%", "%%\n%allow shift_reduce_conflict('+');"),
    )
    .unwrap();
    let text = run(d, &args);
    assert_eq!(urls(&text).len(), 3);
    assert!(text.contains("64-token limit") && text.contains("unknown result"));
    let doc = document(d);
    assert!(
        doc["targets"]
            .as_array()
            .unwrap()
            .iter()
            .all(|t| t["op"] == "lookahead")
    );
    fs::write(
        &path,
        include_str!("../../example/diagnostics/sampled.rustylr"),
    )
    .unwrap();
    let text = run(d, &args);
    assert!(text.contains("grammar is ambiguous") && text.contains("These alternatives"));
    // The third example is a confirmed ambiguity in this mixed group.
    assert!(text.contains("example (case 3)") && text.contains("Lookahead 2"));
}

#[test]
fn step_context_and_nested_replay_links_share_one_input() {
    let tmp = tempfile::tempdir().unwrap();
    let d = tmp.path();
    fs::write(d.join("custom.rustylr"), PALETTE).unwrap();
    let session = |links, replay| {
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_rustylr"));
        cmd.current_dir(d).env("RUSTYLR_REPORT_DIR", d).args([
            "playground",
            "custom.rustylr",
            "λ!y",
            "--start",
            "Top",
            "--playground-links",
            links,
        ]);
        if replay {
            cmd.args(["--replay", "size", "--mode", "batch"]);
        }
        let mut child = cmd
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let commands = if replay {
            "events\ngoto 3\nlink\nquit\n"
        } else {
            "events\ngoto 7\nlink\nlink context\nreplay size batch\nevents\ngoto 3\nlink\nquit\nlink\nquit\n"
        };
        child
            .stdin
            .take()
            .unwrap()
            .write_all(commands.as_bytes())
            .unwrap();
        let output = child.wait_with_output().unwrap();
        assert!(output.status.success());
        String::from_utf8(output.stdout).unwrap()
    };
    for mode in ["auto", "never"] {
        let text = session(mode, false);
        assert!(text.contains("goto 7 | Restore") && text.contains("blocked by"));
        assert!(urls(&text).is_empty() && files(d, "html").is_empty());
    }
    let text = session("always", false);
    let all = urls(&text);
    assert!(
        all.iter()
            .all(|url| url.starts_with(all[0]) && !url.contains("λ!y"))
    );
    assert_eq!(
        all.iter()
            .filter(|s| s.contains("/step/7/restore."))
            .count(),
        3
    );
    assert!(all.iter().any(|s| s.contains("/context/7/restore.")));
    assert_eq!(
        all.iter()
            .filter(|s| s.contains("/replay/size/batch/3/2.Prune."))
            .count(),
        2
    );
    let doc = document(d);
    assert_eq!(doc["targets"].as_array().unwrap().len(), 1);
    assert_eq!(doc["targets"][0]["input"], "λ!y");
    let replay = session("always", true);
    assert!(
        urls(&replay)
            .last()
            .unwrap()
            .contains("/replay/size/batch/3/2.Prune.")
    );
    assert_ne!(urls(&replay)[0], all[0]);
    assert_eq!(document(d)["targets"][0]["op"], "replay");
}

#[test]
fn skip_suppressed_incomplete_or_unavailable_replays() {
    let tmp = tempfile::tempdir().unwrap();
    let d = tmp.path();
    let path = d.join("g.rustylr");
    for src in [
        PALETTE.replace(
            "%%",
            "%%\n%allow reduce_reduce_conflict('!'); %allow shift_reduce_conflict('a');",
        ),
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

#[test]
fn profile_links_reopen_generated_and_weighted_reports() {
    let temp = tempfile::tempdir().unwrap();
    let dir = temp.path();
    let mut args = vec![
        "playground",
        "--sample",
        "guided/profile",
        "--profile",
        "--playground-links",
        "always",
    ];
    let search = run(dir, &args);
    assert!(search.contains("Open profile in Playground"));
    assert_eq!(
        document(dir)["targets"][0],
        json!({"op":"profile","start":"S","inputs":[],"weights":null})
    );
    args.extend(["--case", "ixp", "--case", "", "--weights", "2,1,0"]);
    let cases = run(dir, &args);
    assert_ne!(urls(&cases), urls(&search));
    let manual = document(dir);
    assert_eq!(
        manual["targets"][0],
        json!({"op":"profile","start":"S","inputs":["ix","ixp",""],"weights":[2,1,0]})
    );
    args.push("--json");
    assert!(serde_json::from_str::<Value>(&run(dir, &args)).is_ok());
    assert_eq!(document(dir), manual);
    args.pop();
    args.extend(["--preview", "--occurrence", "1"]);
    run(dir, &args);
    assert_eq!(
        document(dir)["targets"][0],
        json!({
            "op":"profile", "start":"S", "inputs":["ix","ixp",""], "weights":[2,1,0],
            "preview":"Spec+", "occurrence":1
        })
    );
}
