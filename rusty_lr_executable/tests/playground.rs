use std::fs;
use std::io::Write;
use std::process::{Command, Stdio};

fn session(source: &str, args: &[&str], commands: &str, expected: i32) -> String {
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("input.rustylr"), source).unwrap();
    let output = dir.path().join("out.tab.rs");
    fs::write(&output, "preserve").unwrap();
    let mut child = Command::new(env!("CARGO_BIN_EXE_rustylr"))
        .current_dir(dir.path())
        .args(["playground", "input.rustylr"])
        .args(args)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(commands.as_bytes())
        .unwrap();
    let result = child.wait_with_output().unwrap();
    assert_eq!(result.status.code(), Some(expected), "{result:?}");
    assert_eq!(fs::read(output).unwrap(), b"preserve");
    assert_eq!(
        fs::read_to_string(dir.path().join("input.rustylr")).unwrap(),
        source
    );
    assert_eq!(fs::read_dir(dir.path()).unwrap().count(), 2);
    String::from_utf8(result.stdout).unwrap() + &String::from_utf8(result.stderr).unwrap()
}

#[test]
fn state_inspection_leaves_a_checkpoint_available_for_replay() {
    let grammar = include_str!("../../example/diagnostics/multiple.rustylr");
    let text = session(
        grammar,
        &["2pbcy"],
        "run\nstep\nstep\nstate\nrun\nrun\nrun\ntree\n",
        0,
    );
    assert!(text.contains("token 3 'c'"));
    assert!(text.contains("checkpoints: 1"));
    assert!(text.contains("Short -> A 'b' • 'c' 'x'"));
    assert!(text.contains("token 4 'y'"));
    assert!(text.contains("expected: 'x'"));
    assert!(text.contains("Rejected on this branch"));
    assert!(text.contains("restore step 4, choice 2"));
    assert!(text.contains("B [1..2]"));
    let (_, eof) = text.split_once("token 5 EOF").unwrap();
    assert!(eof.contains("checkpoints: 0"));
    assert!(eof.contains("Accepted by the grammar (syntax only)"));
}

#[test]
fn rust_items_actions_and_token_patterns_stay_inert() {
    let grammar = r#"
        compile_error!("must not compile");
        %%
        %tokentype MissingType;
        %token number MissingType::Number(_);
        %start S;
        S(i32): number { panic!("must not execute") };
    "#;
    let text = session(grammar, &["number"], "run\n\n", 0);
    assert!(text.contains("Syntax only"));
    assert!(text.contains("Accepted by the grammar"));
    let text = session(grammar, &["42"], "", 1);
    assert!(text.contains("unknown %token name"));
    let others = include_str!("../../example/diagnostics/others.rustylr");
    assert!(session(others, &["num num <Others>"], "end\n", 0).contains("Accepted"));
}

#[test]
fn unicode_scalars_and_utf8_bytes_use_different_token_indices() {
    let chars = "%%\n%tokentype char; %start S; S: ['α'-'ω'] .;";
    let text = session(chars, &["λ!"], "\nrun\nstep\n", 0);
    assert!(text.contains("token 1 '!'"));
    assert!(text.contains("token 2 EOF"));
    let bytes = r#"%%
        %tokentype u8; %start S; S: b"\xCE\xBB";
    "#;
    let text = session(bytes, &["λ"], "\nrun\nstep\n", 0);
    assert!(text.contains("token 1 0xBB"));
    assert!(text.contains("token 2 EOF"));
}

#[test]
fn all_literal_values_covered_removes_unreachable_fallback() {
    for grammar in [
        r"%%
        %tokentype char; %start S; S: . | ['\0'-'\u{d7ff}' '\u{e000}'-'\u{10ffff}'];",
        r"%%
        %tokentype u8; %start S; S: . | [b'\x00'-b'\xff'];",
    ] {
        let text = session(grammar, &[""], "step\n", 0);
        assert!(text.contains("token 0 EOF"), "{text}");
        assert!(!text.contains("<Others>"), "{text}");
    }
}

#[test]
fn start_selection_and_empty_input() {
    let grammar = "%%\n%tokentype char; %start A; %start B; A: 'x'; B: ;";
    for args in [&[""][..], &["", "--start", "Unknown"]] {
        assert!(session(grammar, args, "", 1).contains("choose --start from: A, B"));
    }
    let text = session(grammar, &["", "--start", "B"], "run\n", 0);
    assert!(text.contains("start B"));
    assert!(text.contains("Accepted by the grammar"));
}

#[test]
fn blocked_input_is_inspectable_without_running_error_recovery() {
    let grammar = include_str!("../../example/diagnostics/recovery.rustylr");
    let text = session(grammar, &["p!x"], "run\nback\nquit\n", 0);
    assert!(text.contains("token 1 '!'"));
    assert!(text.contains("expected: (none)"));
    assert!(text.contains("Rejected on this branch"));
    assert!(!text.contains("Accepted"));
}

#[test]
fn precedence_and_policy_checks_apply_before_debugging() {
    let source = "%%\n%tokentype char; %start E; %deny conflicts; E: E '-' E | 'n';";
    let text = session(source, &["n-n-n"], "", 1);
    assert!(!text.contains("Syntax only"));
    let resolved = source.replace("%deny conflicts;", "%deny conflicts; %left '-';");
    let text = session(&resolved, &["n-n-n"], "run\n\n", 0);
    assert!(text.contains("Accepted"));
    assert!(!text.contains("checkpoints: 1"));
}

#[test]
fn enforces_branch_limit_instead_of_silently_truncating() {
    for width in [64, 65] {
        let names = (0..width).map(|i| format!("N{i}")).collect::<Vec<_>>();
        let alternatives = names
            .iter()
            .map(|n| format!("{n} 'b'"))
            .collect::<Vec<_>>()
            .join(" | ");
        let definitions = names
            .iter()
            .map(|n| format!("{n}: 'a';"))
            .collect::<String>();
        let grammar = format!(
            "%%\n%tokentype char; %start S; %allow reduce_reduce_conflict('b'); S: {alternatives}; {definitions}"
        );
        if width == 64 {
            let text = session(&grammar, &["ab"], "end\n", 0);
            assert!(text.contains("Accepted"));
        } else {
            let text = session(&grammar, &["ab"], "", 1);
            assert!(text.contains("More than 64 branches"));
        }
    }
}

#[test]
fn navigate_by_branch_choice_step_and_state() {
    let source = include_str!("../../example/diagnostics/multiple.rustylr");
    let text = session(
        source,
        &["2pbcy"],
        "branches\nrun\nchoose 2\nback\ngoto 1\nbreak 7\nrun\nnext 8\nbranch 2\ndiagram Short\nquit\n",
        0,
    );
    assert!(text.contains("branch 1 | reject"));
    assert!(text.contains("branch 2 | accept"));
    assert!(text.contains("restore step 4, choice 2"));
    assert!(text.contains("Breakpoint at state 7."));
    assert!(text.contains("step 2/16 | shift"));
    assert!(text.contains("Short → B 'b' 'c' 'y'"));
    assert!(text.contains("Accepted by the grammar"));
}

#[test]
fn eof_choices_and_nested_restores_preserve_their_entire_path() {
    let source = "%start S; S: A A; A: B | C; B: 'x'; C: 'x';";
    let result = session(source, &["xx", "--json"], "", 0);
    let trace: serde_json::Value = serde_json::from_str(&result).unwrap();
    let branches = trace["branches"].as_array().unwrap();
    assert_eq!(branches.len(), 4);
    for (i, b) in branches.iter().enumerate() {
        assert_eq!(b["accepted"], true);
        assert_eq!(b["path"][0]["choice"], i / 2);
        assert_eq!(b["path"][1]["choice"], i % 2);
        let step = &trace["steps"][b["end"].as_u64().unwrap() as usize];
        assert_eq!(step["pos"], 2);
        assert_eq!(step["stack"].as_array().unwrap().len(), 1);
    }
    for step in trace["steps"].as_array().unwrap() {
        if step["type"] == "restore" {
            let fork = &trace["steps"][step["fork"].as_u64().unwrap() as usize];
            for key in ["stack", "state", "pos", "expected"] {
                assert_eq!(step[key], fork[key]);
            }
        }
    }
}

#[test]
fn grammar_and_state_views_do_not_require_input() {
    let source = "%% %tokentype char; %start S; S: 'λ' { panic!() } | ;";
    let output = session(source, &["--diagram"], "", 0);
    assert_eq!(output, "S → 'λ'\nS → ε\n");
    let listing = session(source, &["--state", "1"], "", 0);
    assert!(listing.contains("Production Rules:"));
    assert!(listing.contains("S -> • 'λ'"));
    assert!(session(source, &["--state", "10000"], "", 1).contains("does not exist"));
}

#[test]
fn limits_are_reported_before_rendering_partial_results() {
    let source = format!("%start S; S: {}'x'{};", "(".repeat(70), ")".repeat(70));
    assert!(session(&source, &["--diagram"], "", 1).contains("nested"));
    let input = "x".repeat(257);
    assert!(session("%start S; S: 'x'+;", &[&input, "--json"], "", 1).contains("256 input tokens"));
    assert!(session(&" ".repeat(1024 * 1024 + 1), &["--diagram"], "", 1).contains("1 MiB"));
}

#[test]
fn input_free_analysis_applies_policy_and_maps_the_original_file() {
    let source = "compile_error!(\"inert\");\n%%\n%tokentype char;\n%start S;\nS: S '+' S | 'x';";
    let text = session(source, &["--analyze"], "", 0);
    assert!(
        text.contains("warning at line 5: Shift/Reduce conflict"),
        "{text}"
    );
    assert!(text.contains("grammar is ambiguous"));
    let allowed = source.replace("%start", "%allow shift_reduce_conflict('+'); %start");
    let text = session(&allowed, &["--analyze", "--json"], "", 0);
    let value: serde_json::Value = serde_json::from_str(&text).unwrap();
    assert!(value["states"].as_u64().unwrap() > 0);
    assert_eq!(value["diagnostics"], serde_json::json!([]));
    let denied = source.replace("%start", "%deny conflicts; %start");
    assert!(session(&denied, &["--analyze"], "", 1).contains("%deny conflicts"));
}

#[test]
fn context_links_replay_prefix_stacks_and_only_pending_checkpoints() {
    let source = "%start Word; Word: A 'b' 'x' | B 'b' 'y'; A: 'a'; B: 'a';";
    let text = session(
        source,
        &["aby"],
        "feed\nfeed\ncontext\ngoto 7\ngoto 9\ncontext\nquit\n",
        0,
    );
    assert!(text.contains("Current stack | 'x'\nAll paths after 2 tokens | 'x', 'y'"));
    assert!(text.contains("goto 7 | restore step 3, choice 2 | token 1"));
    assert!(text.contains("step 7/12 | restore step 3, choice 2"));
    assert!(text.contains("Current stack | 'y'\nAll paths after 2 tokens | 'x', 'y'"));
    assert!(text.contains("Pending checkpoints | 0"));
}

#[test]
fn comparing_tables_never_executes_actions_or_changes_the_playback_table() {
    let source = r#"
        compile_error!("never compile this");
        %%
        %tokentype char;
        %optimize speed;
        %start Expr;
        Expr: Expr '+' Expr | 'x' { panic!("never run this") };
    "#;
    let report = session(source, &["--optimization", "size"], "", 0);
    assert!(report.contains("Final LR tables | none → size"));
    assert!(report.contains("reduce Expr -> Expr '+' Expr | shift"));
    let listing = session(source, &["--optimization", "size", "--state", "1"], "", 0);
    let transcript = session(
        source,
        &["x+x+x"],
        "feed\noptimization size\nstate 1 size\nfeed\n",
        0,
    );
    assert!(transcript.contains(&report));
    assert!(transcript.contains(&listing));
    assert!(transcript.contains("step 4/"));
    assert!(transcript.contains("shift '+'"));
    assert!(
        session(
            source,
            &["--optimization", "size", "--state", "9999"],
            "",
            1
        )
        .contains("does not exist")
    );
    let denied = source.replace("%start Expr;", "%start Expr; %deny conflicts;");
    assert!(!session(&denied, &["--optimization", "speed"], "", 1).contains("Final LR tables"));
}

#[test]
fn replay_keeps_each_operation_and_returns_to_the_original_cursor() {
    let source = "%start S; S: A 'b' 'x' | B 'b' 'y'; A: 'a'; B: 'a';";
    let text = session(
        source,
        &["aby"],
        "feed\nreplay size\nfeed\nfeed\nplay\nback\ngoto 1\nquit\ncontext\nquit\n",
        0,
    );
    assert!(text.contains("Syntax replay · S"));
    assert!(text.contains("none · step 1 · branch 1"));
    assert!(text.contains("size · step 1 · branch 1"));
    assert!(text.contains("│ Shift 'a'"));
    assert!(text.contains("Restore Step 3 · Choice 2"));
    assert!(text.contains("All paths after 1 token | 'b'"));
    assert_eq!(text.matches("Frame 1/").count(), 2);
    let text = session(source, &["aby", "--replay", "balanced"], "play\n", 0);
    assert!(text.contains("Accept EOF"));
    assert!(text.contains("Reject 'y'"));
}

#[test]
fn sample_inputs_are_overridable_without_files() {
    let invoke = |args: &[&str]| {
        let dir = tempfile::tempdir().unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .current_dir(dir.path())
            .args(["playground", "--sample"])
            .args(args)
            .arg("--json")
            .output()
            .unwrap();
        assert_eq!(fs::read_dir(dir.path()).unwrap().count(), 0);
        output
    };
    let out = invoke(&["guided/backtracking", "abx", "--replay", "balanced"]);
    assert!(out.status.success());
    let data: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(data["tokens"][2], "'x'");
    assert_eq!(data["before"]["restores"], 1);
    let empty = invoke(&["guided/parentheses", ""]);
    assert!(empty.status.success());
    let data: serde_json::Value = serde_json::from_slice(&empty.stdout).unwrap();
    assert_eq!(data["chars"], serde_json::json!([]));
    assert_eq!(data["branches"][0]["accepted"], true);
    assert_eq!(invoke(&["missing"]).status.code(), Some(1));
    for invalid in [
        &["calculator", "--replay", "none"][..],
        &["calculator", "--replay", "size", "--optimization", "speed"],
        &["calculator", "--replay", "speed", "--state", "1"],
    ] {
        assert_eq!(invoke(invalid).status.code(), Some(2));
    }
}

#[test]
fn replay_modes_plan_without_executing_grammar_code() {
    let grammar = r#"compile_error!("never compiled"); %%
        %tokentype char; %start Word;
        Word: A 'b' 'x' | B 'b' 'y';
        A: 'a'; B: 'a' { panic!("never executed") };"#;
    let run = |mode| {
        let text = session(
            grammar,
            &["aby", "--replay", "balanced", "--mode", mode, "--json"],
            "",
            0,
        );
        serde_json::from_str::<serde_json::Value>(&text).unwrap()
    };
    let all = run("paths");
    assert!(all.get("planning").is_none());
    let single = run("incremental");
    assert_eq!(single["planning"]["window"], 0);
    assert_eq!(single["before"]["restores"], 1);
    let batch = run("batch");
    assert_eq!(batch["planning"]["window"], 8);
    let before = &batch["before"];
    assert_eq!(before["restores"], 0);
    assert_eq!(before["pruned"], 1);
    let steps = before["steps"].as_array().unwrap();
    assert_eq!(steps[2]["kind"], "Prune");
    assert_eq!(steps[2]["pos"], 1);
    assert_eq!(steps[2]["blocked_at"], 2);
    assert_eq!(steps[2]["stack"], steps[1]["stack"]);
    assert_eq!(steps[3]["rule"], 3);
    assert_eq!(before["accepted"], 1);
    let output = session(
        grammar,
        &["aby"],
        "replay speed batch\nplay\nquit\ncontext\nquit\n",
        0,
    );
    assert!(output.contains("Prune Reduce A → 'a' · blocked by 'y' at token 2"));
    assert!(output.contains("All paths after 0 tokens"));
    session(grammar, &["aby", "--mode", "batch"], "", 2);
    session(
        grammar,
        &["aby", "--replay", "size", "--mode", "unknown"],
        "",
        2,
    );
}

#[test]
fn current_token_planning_discards_reductions_without_a_shift() {
    let grammar = "%start S; S: X X; X: A | B; A: 'a'; B: 'a';";
    let text = session(
        grammar,
        &["a", "--replay", "size", "--mode", "incremental", "--json"],
        "",
        0,
    );
    let data: serde_json::Value = serde_json::from_str(&text).unwrap();
    let before = &data["before"];
    assert_eq!(before["pruned"], 2);
    assert_eq!(before["reductions"], 0);
    assert_eq!(before["restores"], 0);
    assert_eq!(before["accepted"], 0);
    assert_eq!(before["steps"][2]["blocked_at"], 1);
    assert_eq!(before["steps"][4]["kind"], "Reject");
}

#[test]
fn list_folds_depend_on_input_driver_and_acceptance_api() {
    let source = "%start S; S: Item+; Item: '(' 'a' ')';";
    let input = "(a)(a)(a)";
    let replay = |level, mode| {
        let text = session(
            source,
            &[input, "--replay", level, "--mode", mode, "--json"],
            "",
            0,
        );
        let data: serde_json::Value = serde_json::from_str(&text).unwrap();
        assert_eq!(data["before"]["folds"], 0);
        let t = &data["after"];
        assert_eq!(t["accepted"], 1);
        assert_eq!(t["shifts"], 9);
        assert_eq!(
            t["folds"].as_u64().unwrap() + t["reductions"].as_u64().unwrap(),
            7
        );
        t["steps"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|s| s["kind"] == "Fold")
            .map(|s| (s["pos"].as_u64().unwrap(), s["fold"].as_u64().unwrap()))
            .collect::<Vec<_>>()
    };
    for mode in ["first", "batch", "incremental"] {
        assert_eq!(replay("size", mode), [(3, 2), (6, 3), (9, 3)]);
        for level in ["balanced", "speed"] {
            let expected = if mode == "first" {
                vec![]
            } else {
                vec![(9, 3)]
            };
            assert_eq!(replay(level, mode), expected);
        }
    }
    assert!(replay("balanced", "paths").is_empty());
    let text = session(
        source,
        &[input],
        "replay balanced first\nplay\nquit\nquit\n",
        0,
    );
    assert!(text.contains("First result"));
    assert!(text.contains("direct EOF"));
    assert!(text.contains("direct input"));
}

#[test]
fn first_result_still_backtracks_until_acceptance() {
    let immediate = "%start S; S:A 'b' 'x'|B 'b' 'y'|C 'b' 'y'; A:'a'; B:'a'; C:'a';";
    let nested = "%start S; S: X 'b' 'x'|Y 'b' 'y'|B 'b' 'z'; X:A; Y:A; A:'a'; B:'a';";
    for (grammar, input, count, restores) in [
        (immediate, "aby", 1, 0),
        (immediate, "abz", 0, 2),
        (nested, "aby", 1, 1),
    ] {
        let text = session(
            grammar,
            &[input, "--replay", "balanced", "--mode", "first", "--json"],
            "",
            0,
        );
        let data: serde_json::Value = serde_json::from_str(&text).unwrap();
        assert_eq!(data["before"]["accepted"], count);
        assert_eq!(data["before"]["restores"], restores);
    }
}

#[test]
fn certificate_inspection_rejects_old_versions_and_malformed_input() {
    let dir = tempfile::tempdir().unwrap();
    let cert = dir.path().join("bad.json");
    let args = ["--inspect-certificate", cert.to_str().unwrap()];
    assert!(
        session(
            "%start S; S: 'a';",
            &["--inspect-certificate", dir.path().to_str().unwrap()],
            "",
            1
        )
        .contains("regular certificate file")
    );
    for contents in [
        r#"[["version",1]]"#,
        "[]",
        r#"[["version",2]]"#,
        r#"[["version",3]]"#,
        r#"[["version",4]]"#,
    ] {
        fs::write(&cert, contents).unwrap();
        session("%start S; S: 'a';", &args, "", 1);
    }
}

#[test]
#[ignore = "requires the Lean verifier from the same revision"]
fn counted_certificate_inspection_checks_the_compact_dimensions() {
    let dir = tempfile::tempdir().unwrap();
    let source = "%% %tokentype u8; %start S; S: [b'0'-b'9']{2,128}! b';'!;";
    fs::write(dir.path().join("input.rustylr"), source).unwrap();
    let cert = dir.path().join("evidence.json");
    let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
        .current_dir(dir.path())
        .args([
            "--emit-certificate",
            "evidence.json",
            "input.rustylr",
            "parser.rs",
        ])
        .output()
        .unwrap();
    assert!(result.status.success(), "{result:?}");
    let args = ["--inspect-certificate", cert.to_str().unwrap()];
    let inspection = session(source, &args, "", 0);
    assert!(inspection.contains("Counted repetition"), "{inspection}");
    let mut records: Vec<serde_json::Value> =
        serde_json::from_slice(&fs::read(&cert).unwrap()).unwrap();
    let i = records.len() - 2;
    assert_eq!(records[i][0], "counted");
    records[i][1]["actions"].as_array_mut().unwrap().pop();
    fs::write(&cert, serde_json::to_vec(&records).unwrap()).unwrap();
    assert!(session(source, &args, "", 1).contains("Malformed counted repetition"));
    records.remove(i);
    fs::write(&cert, serde_json::to_vec(&records).unwrap()).unwrap();
    assert!(session(source, &args, "", 1).contains("Expected the counted record"));
}

#[test]
#[ignore = "requires the Lean verifier from the same revision"]
fn generator_files_match_their_build_and_report_disconnected_snapshots() {
    let dir = tempfile::tempdir().unwrap();
    let source = include_str!("../../example/calculator/src/parser.rustylr");
    fs::write(dir.path().join("input.rustylr"), source).unwrap();
    let cert = dir.path().join("evidence.json");
    for level in ["none", "balanced", "speed", "size"] {
        let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .current_dir(dir.path())
            .args([
                "--optimize",
                level,
                "--emit-certificate",
                "evidence.json",
                "input.rustylr",
                "parser.rs",
            ])
            .output()
            .unwrap();
        assert!(result.status.success(), "{result:?}");
        let mut args = vec!["--inspect-certificate", cert.to_str().unwrap()];
        if level != "none" {
            args.extend(["--optimization", level]);
        }
        assert!(session(source, &args, "", 0).contains(&format!("match the {level} build")));
        assert!(
            session(
                &source.replace("left + right", "left - right"),
                &args,
                "",
                1
            )
            .contains("grammar snapshot differs")
        );
        let mut records: serde_json::Value =
            serde_json::from_slice(&fs::read(&cert).unwrap()).unwrap();
        let records = records.as_array_mut().unwrap();
        let classifier = records[1][1]["classifier"].take();
        fs::write(&cert, serde_json::to_vec(&records).unwrap()).unwrap();
        assert!(session(source, &args, "", 1).contains("grammar snapshot differs"));
        records[1][1]["classifier"] = classifier;
        let last = records.len() - 1;
        let packing = records[last][1]["packing"].take();
        records[last][1]["packing"] = serde_json::json!("changed");
        fs::write(&cert, serde_json::to_vec(&records).unwrap()).unwrap();
        assert!(session(source, &args, "", 1).contains("Packing differs"));
        records[last][1]["packing"] = packing;
        records[last][1]["source"]["states"][0]["shifts"] = serde_json::Value::Null;
        fs::write(&cert, serde_json::to_vec(&records).unwrap()).unwrap();
        assert!(session(source, &args, "", 1).contains("disconnected"));
        records[last - 1][1]["output"][0]["shifts"] = serde_json::Value::Null;
        fs::write(&cert, serde_json::to_vec(&records).unwrap()).unwrap();
        assert!(session(source, &args, "", 1).contains("state 0 differs"));
    }
}

#[test]
fn profile_asks_only_at_competing_successes_and_leaves_sources_alone() {
    let grammar = "%start S; S: Spec+ End { panic!(\"never run\"); }; Spec: 'i' | 'x'; End: 'p' | 'x' 'a' | 'x' | ;";
    let text = session(
        grammar,
        &[
            "ix",
            "--profile",
            "--case",
            "ixp",
            "--case",
            "ixa",
            "--weights",
            "0,40,60",
            "--ask",
        ],
        "2\n",
        0,
    );
    assert_eq!(text.matches("Which successful path").count(), 1);
    assert!(text.contains("Spec+ → Spec+?"));
    assert!(text.contains("Another priority uses fewer weighted steps"));
    assert!(text.contains("\"example_branch\":2"));
    let unweighted = session(grammar, &["ix", "--profile"], "", 0);
    assert!(unweighted.contains("No workload assumed"));
    assert!(!unweighted.contains("Which successful path"));
    let one = session(grammar, &["ixa", "--profile", "--ask"], "", 0);
    assert!(!one.contains("Which successful path"));
    assert!(one.contains("First failure at token 2"));
    assert!(
        session(grammar, &["ix", "--profile", "--weights", "1,2"], "", 1)
            .contains("one integer weight")
    );
    assert!(
        session(grammar, &["ix", "--profile", "--ask", "--json"], "", 2).contains("cannot be used")
    );
}

#[test]
fn profile_without_a_positional_input_finds_verified_examples() {
    let grammar = "%start S; S: 'a' 'x' | P 'a' 'y' | 'a' | P 'a'; P: ;";
    let text = session(grammar, &["--profile", "--ask"], "1\n", 0);
    assert!(text.contains("Shift only · \"ax\""));
    assert!(text.contains("Reduce only · \"ay\""));
    assert!(text.contains("Both · \"a\""));
    assert_eq!(text.matches("Which successful path").count(), 1);
    let text = session(grammar, &["--profile", "", "--json"], "", 0);
    let json: serde_json::Value = serde_json::from_str(&text).unwrap();
    assert!(json.get("search").is_none());
    assert_eq!(json["samples"][0]["input"], "");
    assert!(session(grammar, &["--profile", "--weights", "10"], "", 1).contains("explicit inputs"));
    let one_sided = session(
        "%start S; S: 'a' | P 'a' 'y'; P: ;",
        &["--profile", "--ask"],
        "",
        0,
    );
    assert!(one_sided.contains("Both · not found within search limits"));
    assert!(!one_sided.contains("Which successful path"));
}

#[test]
fn profile_shortcuts_use_the_action_and_preserve_input_order() {
    let lazy = "%start S; S: Spec+? End; Spec: 'i' | 'x'; End: 'p' | 'x' 'a' | 'x' | ;";
    let summary = session(lazy, &["--profile", "--ask"], "invalid\ns\n", 0);
    assert!(summary.contains("Enter the number of a successful path"));
    assert!(summary.contains("To try Shift first, test Spec+? → Spec+"));
    assert!(summary.contains("\"example_branch\":2"));
    assert!(summary.contains("Spec+? [\"i\", \"x\"] [0..2)"));
    assert!(!summary.contains("S(Spec+? ["));
    let details = session(lazy, &["--profile", "--details"], "", 0);
    assert!(details.contains("S(Spec+? ["));
    let manual = ["ix", "--profile", "--case", "ix", "--ask"];
    let both = session(lazy, &manual, "r\ns\n", 0);
    assert!(both.contains("current order already tries Reduce"));
    assert!(both.contains("Preferences differ"));
    let stopped = session(lazy, &manual, "q\n", 0);
    assert_eq!(stopped.matches("Which successful path").count(), 1);
    assert!(!stopped.contains("Local expectation"));
    let skipped = session(lazy, &manual, "\n\n", 0);
    assert_eq!(skipped.matches("Which successful path").count(), 2);
    assert!(!skipped.contains("Local expectation"));
}

#[test]
fn profile_tree_flattens_list_blocks_without_changing_steps_or_user_recursion() {
    let grammar = "%start S; S: Spec+; Spec: 'i' | 'x';";
    let shown = session(grammar, &["ix"], "end\ntree\nquit\n", 0);
    assert!(shown.contains(r#"  Spec+ ["i", "x"] [0..2] step 7"#));
    assert!(shown.contains("\n    Spec [1..2] step 5"));
    assert!(!shown.contains("Spec+ [1..2]"));
    let raw = session(grammar, &["ix"], "end\ntree raw\nquit\n", 0);
    assert!(raw.contains("\n    Spec+ [1..2] step 6\n      Spec [1..2] step 5"));
    let explicit = session("%start S; S: S 'x' | 'x';", &["xx"], "end\ntree\nquit\n", 0);
    assert!(explicit.contains("\n  S [0..1] step"));
}

#[test]
fn profile_preview_rebuilds_the_grammar_and_preserves_the_same_inputs() {
    use serde_json::{Value, json};
    let grammar = "%start S; S: Spec+ End; Spec: 'i' | 'x'; End: 'p' | 'x' 'a' | 'x' | ;";
    let args = [
        "ix",
        "--profile",
        "--case",
        "ixp",
        "--case",
        "ixa",
        "--case",
        "ix!",
        "--case",
        "i",
        "--weights",
        "0,40,60,0,0",
    ];
    let mut preview = args.to_vec();
    preview.push("--preview");
    let text = session(grammar, &preview, "", 0);
    assert!(text.contains("Spec+ → Spec+?"));
    assert!(text.contains("840 → 860 (+20)"));
    assert!(text.contains("Edited order by original result number · [2, 1]"));
    assert!(text.contains("rejected · furthest token 2"));
    preview.push("--json");
    let report: Value = serde_json::from_str(&session(grammar, &preview, "", 0)).unwrap();
    let edit = &report["preview"];
    assert_eq!(edit["weighted"], json!({"first":[840,860],"all":[920,920]}));
    let comparisons = edit["comparisons"].as_array().unwrap();
    assert_eq!(comparisons.len(), 5);
    assert_eq!(comparisons[0]["change"], "reordered");
    assert_eq!(comparisons[0]["order"], json!([2, 1]));
    assert_eq!(comparisons[3]["change"], "both_reject");
    assert_eq!(comparisons[4]["change"], "same");
    // Check both columns against fresh runs of the actual grammars, including
    // the unaffected input, a rejection and the case with zero weight.
    for (column, source) in [
        ("before", grammar.to_string()),
        ("after", grammar.replace("Spec+", "Spec+?")),
    ] {
        let mut check = args.to_vec();
        check.push("--json");
        let actual: Value = serde_json::from_str(&session(&source, &check, "", 0)).unwrap();
        assert!(actual.get("preview").is_none());
        for (i, row) in comparisons.iter().enumerate() {
            let sample = &actual["samples"][i];
            for field in ["first", "all"] {
                assert_eq!(row[column][field], sample[field]);
            }
            assert_eq!(
                row[column]["results"].as_array().unwrap().len(),
                sample["accepted"].as_u64().unwrap() as usize
            );
        }
    }
    let generated: Value = serde_json::from_str(&session(
        grammar,
        &["--profile", "--preview=Spec+", "--json"],
        "",
        0,
    ))
    .unwrap();
    assert_eq!(
        generated["preview"]["comparisons"]
            .as_array()
            .unwrap()
            .len(),
        3
    );
    assert_eq!(generated["preview"]["weighted"], Value::Null);
}

#[test]
fn profile_preview_limits_edits_and_accounts_for_duplicate_results() {
    let source =
        "%start S; S: '🦀' Spec+ End | '🦑' Spec+ End; Spec: 'i' | 'x'; End: 'x' | 'x' | ;";
    let args = [
        "🦀ix",
        "--profile",
        "--case",
        "🦑ix",
        "--preview=Spec+",
        "--occurrence",
        "2",
        "--json",
    ];
    let out = session(source, &args, "", 0);
    let data: serde_json::Value = serde_json::from_str(&out).unwrap();
    let p = &data["preview"];
    let offset = source.rfind("Spec+").unwrap();
    assert_eq!(
        p["edits"],
        serde_json::json!([{"line":1,"column":source[..offset].encode_utf16().count(),"byte":offset}])
    );
    assert_eq!(p["comparisons"][0]["change"], "same");
    assert_eq!(p["comparisons"][1]["order"], serde_json::json!([2, 3, 1]));
    assert_eq!(p["comparisons"][1]["first_changed"], true);
    for n in ["0", "3"] {
        let msg = session(
            source,
            &["🦀ix", "--profile", "--preview", "--occurrence", n],
            "",
            1,
        );
        assert!(msg.contains("occurrence from 1 to 2"));
    }
    assert!(session(source, &["🦀ix", "--profile", "--preview=Other+"], "", 1).contains("No hint"));
    assert!(
        session("%start S; S:'x';", &["x", "--profile", "--preview"], "", 1)
            .contains("No written list hint")
    );
    assert!(
        session(source, &["🦀ix", "--profile", "--occurrence", "1"], "", 2).contains("--preview")
    );
}

#[test]
fn profile_preview_distinguishes_later_results_and_scoped_work() {
    use serde_json::{Value, json};
    // An independent success comes first. Trying a different list order
    // only permutes results two and three, with no change to either count.
    let source = "%start S; S: Prefix 'i' 'x' | Other Spec+ End; Prefix: ; Other: ; Spec: 'i' | 'x'; End: 'x' | ;";
    let args = ["ix", "--profile", "--preview"];
    let text = session(source, &args, "", 0);
    assert!(text.contains("Later results reordered"));
    let report: Value = serde_json::from_str(&session(
        source,
        &["ix", "--profile", "--preview", "--json"],
        "",
        0,
    ))
    .unwrap();
    let row = &report["preview"]["comparisons"][0];
    assert_eq!(row["first_changed"], false);
    assert_eq!(row["order"], json!([1, 3, 2]));
    for key in ["first", "all"] {
        assert_eq!(row["before"][key], row["after"][key]);
    }

    // Two callers share the same reduction. Changing only one of the
    // occurrences splits the table and changes exhaustive work.
    let source = "%start S; S: Spec+ 'x' ';' | Spec+ 'x' '[' 'x' ']'; Spec: 'i' | 'x';";
    let run = |scope: &[&str]| {
        let mut args = vec!["ixx[x]", "--profile", "--preview", "--json"];
        args.extend_from_slice(scope);
        let data: Value = serde_json::from_str(&session(source, &args, "", 0)).unwrap();
        data["preview"]["comparisons"][0].clone()
    };
    let all = run(&[]);
    let one = run(&["--occurrence", "2"]);
    assert_eq!(one["change"], "same");
    assert_eq!(all["change"], "same");
    assert_eq!(one["before"], all["before"]);
    assert_eq!(one["before"]["all"], all["after"]["all"]);
    assert_ne!(one["after"]["all"], all["after"]["all"]);
    let edited = source.replace("| Spec+", "| Spec+?");
    let check: Value =
        serde_json::from_str(&session(&edited, &["ixx[x]", "--profile", "--json"], "", 0)).unwrap();
    for key in ["first", "all"] {
        assert_eq!(one["after"][key], check["samples"][0][key]);
    }
}

#[test]
fn profile_preview_round_trips_greedy_and_lazy_lists() {
    use serde_json::{Value, json};
    for end in ["+", "*"] {
        let parse = |suffix: &str| {
            let grammar =
                format!("%start S; S: Spec{end}{suffix} End; Spec: 'i' | 'x'; End: 'x' | ;");
            let data: Value = serde_json::from_str(&session(
                &grammar,
                &["ix", "--profile", "--preview", "--json"],
                "",
                0,
            ))
            .unwrap();
            data["preview"].clone()
        };
        let forward = parse("");
        let reverse = parse("?");
        assert_eq!(forward["before"], format!("Spec{end}"));
        assert_eq!(forward["after"], format!("Spec{end}?"));
        for (a, b) in [("before", "after"), ("after", "before")] {
            assert_eq!(forward[a], reverse[b]);
            assert_eq!(forward["comparisons"][0][a], reverse["comparisons"][0][b]);
        }
        assert_eq!(forward["comparisons"][0]["order"], json!([2, 1]));
    }
}

#[test]
fn profile_preview_exports_file_byte_offsets_with_a_bom() {
    let source = "\u{feff}// Spec+ 🦀\r\n%start S;\r\nS: Spec+ End; Spec: 'i' | 'x'; End: 'x' | ;";
    let result = session(source, &["ix", "--profile", "--preview", "--json"], "", 0);
    let data: serde_json::Value = serde_json::from_str(&result).unwrap();
    let location = &data["preview"]["edits"][0];
    assert_eq!(location["byte"], source.rfind("Spec+").unwrap());
    assert_eq!(location["line"], 3);
    assert_eq!(location["column"], 3);
    assert_eq!(location, &data["sites"][0]["list"]["occurrences"][0]);
}
