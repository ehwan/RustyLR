use std::fs;
use std::path::Path;
use std::process::Command;

const ORIGINAL: &str = "S: A 'b' 'x' | B 'b' 'y'; A: 'p'; B: 'p';";
const EXPR: &str = "S: S '+' S | 'n';";
const SAVE: &str = "--save-conflicts";
const CHECK: &str = "--check-conflicts";

fn run(dir: &Path, args: &[&str], code: i32) -> String {
    let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
        .current_dir(dir)
        .args(args)
        .output()
        .unwrap();
    let text = String::from_utf8(result.stdout).unwrap() + &String::from_utf8_lossy(&result.stderr);
    assert_eq!(result.status.code(), Some(code), "{args:?} {text}");
    assert!(!dir.join("out.tab.rs").exists());
    text
}

fn grammar(dir: &Path, rules: &str) {
    fs::write(
        dir.join("g"),
        format!("%%\n%optimize none; %tokentype char; %start S;\n{rules}"),
    )
    .unwrap();
}

#[test]
fn grammar_warnings_are_independent_of_conflict_policy() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    let src = "%deny conflicts; %left '+'; S: 'a' | | 'b' '+' $sep(Item, ',', +); Item: 'x'?;";
    grammar(d, src);
    let run_check = || run(d, &["--analyze", "-c", "-r", "g"], 0);
    let output = run_check();
    for name in [
        "empty_alternative",
        "nullable_list_item",
        "unused_precedence",
    ] {
        assert_eq!(output.matches(&format!("[{name}]")).count(), 1, "{output}");
    }
    grammar(
        d,
        &format!(
            "%allow empty_alternative(S); %allow nullable_list_item; %allow unused_precedence('+'); {src}"
        ),
    );
    let output = run_check();
    assert!(!output.contains("warning["), "{output}");
}

#[test]
fn precedence_ties_and_unused_exceptions_follow_surviving_cells() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    let args = ["--analyze", "-c", "-r", "g"];
    grammar(d, &format!("%deny conflicts; %precedence '+'; {EXPR}"));
    let text = run(d, &args, 1);
    assert!(text.contains("shift_reduce_conflict"), "{text}");
    for (directive, stale) in [("precedence", false), ("left", true)] {
        grammar(
            d,
            &format!(
                "%deny conflicts; %{directive} '+'; %allow shift_reduce_conflict('+'); {EXPR}"
            ),
        );
        let text = run(d, &args, 0);
        assert_eq!(
            text.matches("[unused_conflict_allow]").count(),
            usize::from(stale),
            "{text}"
        );
        assert!(!text.contains("[unused_precedence]"), "{text}");
    }
}

#[test]
fn ignores_state_numbers_locations_and_rule_order_but_catches_same_count_replacement() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    grammar(d, ORIGINAL);
    let before = run(d, &[SAVE, "first", "g"], 0);
    let baseline = fs::read(d.join("first")).unwrap();
    grammar(
        d,
        "\n// unrelated alternative\nC: 'a' 'c'; B: 'p';\nS: C | B 'b' 'y' | A 'b' 'x';\nA: 'p';",
    );
    fs::rename(d.join("g"), d.join("other")).unwrap();
    let after = run(d, &["--analyze", SAVE, "second", "other"], 0);
    let state = |text: &str| {
        text.split_once("--analysis-state ")
            .unwrap()
            .1
            .split_once('`')
            .unwrap()
            .0
            .parse::<usize>()
            .unwrap()
    };
    assert_ne!(state(&before), state(&after));
    assert_eq!(baseline, fs::read(d.join("second")).unwrap());
    assert!(run(d, &["-c", CHECK, "first", "other"], 0).contains("0 new, 0 resolved, 1 existing"));

    // Two contexts report the same pair with different evidence.
    grammar(
        d,
        "S: '1' A 'b' 'x' | '1' B 'b' 'y' | '2' A 'b' | '2' B 'b' | '1' 'p' 'z';
        A: 'p'; B: 'p';",
    );
    let duplicate = run(d, &[CHECK, "first", "g"], 0);
    assert_eq!(duplicate.matches("[reduce_reduce_conflict]").count(), 2);
    assert!(duplicate.contains("0 new, 0 resolved, 1 existing"));

    grammar(d, &ORIGINAL.replace("'p'", "'q'"));
    let diff = run(d, &["-c", CHECK, "first", "g"], 1);
    assert!(
        diff.contains("New reduce/reduce on 'b': A -> 'q' and B -> 'q'"),
        "{diff}"
    );
    assert!(diff.contains("Resolved reduce/reduce on 'b': A -> 'p' and B -> 'p'"));
    assert!(diff.contains("1 new, 1 resolved, 0 existing"));
    assert_eq!(baseline, fs::read(d.join("first")).unwrap());
}

#[test]
fn counts_unique_pairs_across_groups_even_when_examples_are_sampled() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    fs::write(
        d.join("g"),
        include_str!("../../example/diagnostics/sampled.rustylr"),
    )
    .unwrap();
    run(d, &[SAVE, "base", "g"], 0);
    let mut json: serde_json::Value =
        serde_json::from_slice(&fs::read(d.join("base")).unwrap()).unwrap();
    let entries = json["conflicts"].as_array_mut().unwrap();
    assert_eq!(entries.len(), 6);
    entries.reverse();
    entries[0]["reductions"].as_array_mut().unwrap().reverse();
    entries.push(entries[0].clone());
    fs::write(d.join("base"), json.to_string()).unwrap();
    assert!(run(d, &[CHECK, "base", "g"], 0).contains("0 new, 0 resolved, 6 existing"));
    grammar(d, "S: A 't' 'x' | B 't' 'y'; B: 'p'; A: 'p';");
    assert!(run(d, &[CHECK, "base", "g"], 0).contains("0 new, 5 resolved, 1 existing"));
}

#[test]
fn filters_each_lookahead_and_obeys_deny_even_for_known_conflicts() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    let targets = include_str!("../../example/diagnostics/targets.rustylr");
    fs::write(d.join("g"), targets).unwrap();
    run(d, &["-c", SAVE, "base", "g"], 0);
    fs::write(
        d.join("g"),
        targets.replace(
            "%%",
            "%%\n%allow reduce_reduce_conflict('c'); %deny ambiguity;",
        ),
    )
    .unwrap();
    let diff = run(d, &["-c", CHECK, "base", "g"], 0);
    assert!(diff.contains("Resolved reduce/reduce on 'c'"), "{diff}");
    assert!(diff.contains("0 new, 1 resolved, 1 existing"));

    grammar(d, EXPR);
    assert!(run(d, &["-c", CHECK, "base", "g"], 1).contains("New shift/reduce on '+'"));
    run(d, &["-c", SAVE, "base", "g"], 0);
    let baseline = fs::read(d.join("base")).unwrap();
    for policy in ["%deny conflicts;", "%deny ambiguity;"] {
        grammar(d, &format!("{policy} {EXPR}"));
        for mode in [SAVE, CHECK] {
            assert!(run(d, &["-c", mode, "base", "g"], 1).contains(policy));
            assert_eq!(baseline, fs::read(d.join("base")).unwrap());
        }
    }
    for directive in ["%left '+';", "%allow shift_reduce_conflict('+');"] {
        grammar(d, &format!("%deny conflicts; {directive} {EXPR}"));
        assert!(run(d, &[CHECK, "base", "g"], 0).contains("0 new, 1 resolved, 0 existing"));
    }
}

#[test]
fn compares_all_members_of_abbreviated_terminal_classes() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    let source = "%%\n%tokentype char; %start S;
        S: A ['a' 'c' 'e' 'g' 'i' 'k'] | B ['a' 'c' 'e' 'g' 'i' 'k'];
        A: 'p' 'q'; B: 'p' 'q';";
    fs::write(d.join("g"), source).unwrap();
    run(d, &[SAVE, "base", "g"], 0);
    fs::write(d.join("g"), source.replace("'e'", "'f'")).unwrap();
    let diff = run(d, &["-c", CHECK, "base", "g"], 1);
    assert!(diff.contains("1 new, 1 resolved, 0 existing"), "{diff}");
    assert!(diff.contains("['a', 'c', 'f', 'g', 'i', 'k']"));
}

#[test]
fn rejects_invalid_inputs_without_overwriting_files() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    grammar(d, EXPR);
    let source = fs::read(d.join("g")).unwrap();
    run(d, &[CHECK, "base", "g"], 1);
    run(d, &[SAVE, "./g", "g"], 1);
    assert_eq!(source, fs::read(d.join("g")).unwrap());
    run(d, &[SAVE, "base", "--state", "9999", "g"], 1);
    run(d, &[SAVE, "base", CHECK, "other", "g"], 2);
    for mode in [SAVE, CHECK] {
        run(d, &[mode, "base"], 2);
        run(d, &[mode, "base", "--check", "g"], 2);
        run(d, &[mode, "base", "g", "parser.rs"], 2);
    }
    assert!(!d.join("base").exists());
    for invalid in ["{", "{}", r#"{"version":2,"conflicts":[]}"#] {
        fs::write(d.join("base"), invalid).unwrap();
        assert!(run(d, &[CHECK, "base", "g"], 1).contains("Cannot check conflicts"));
        assert_eq!(fs::read_to_string(d.join("base")).unwrap(), invalid);
    }
}

const TRACK: &str = "--track-ambiguity";

fn read_baseline(dir: &Path) -> serde_json::Value {
    serde_json::from_slice(&fs::read(dir.join("base")).unwrap()).unwrap()
}

#[test]
fn tracking_is_opt_in_and_detects_a_new_witness_for_an_existing_pair() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    let finite = "S: A 'b' 'x' | B 'b' 'y'; A: 'p' 'q'; B: 'p' 'q';";
    grammar(d, finite);
    assert!(run(d, &[SAVE, "base", "g"], 0).contains("k <= 2"));
    let original = read_baseline(d);
    assert_eq!(original["version"], 1);
    assert!(original.get("confirmed_ambiguities").is_none());
    assert!(run(d, &[TRACK, CHECK, "base", "g"], 1).contains("--save-conflicts"));
    assert_eq!(read_baseline(d), original);
    run(d, &[TRACK, SAVE, "base", "g"], 0);
    let saved = read_baseline(d);
    assert_eq!(saved["version"], 2);
    assert_eq!(saved["conflicts"], original["conflicts"]);
    assert_eq!(saved["confirmed_ambiguities"], serde_json::json!([]));

    grammar(d, &finite.replace("'y'", "'x'"));
    let ordinary = run(d, &[CHECK, "base", "g"], 0);
    assert!(ordinary.contains("'p' 'q' 'b' 'x'"));
    assert!(!ordinary.contains("Newly confirmed"));
    let diff = run(d, &["-c", TRACK, CHECK, "base", "g"], 1);
    assert!(
        diff.contains(
            "Newly confirmed ambiguity: reduce/reduce on 'b': A -> 'p' 'q' and B -> 'p' 'q'"
        ),
        "{diff}"
    );
    assert!(diff.contains("0 new, 0 resolved, 1 existing"));
    assert_eq!(saved, read_baseline(d));

    run(d, &[TRACK, SAVE, "base", "g"], 0);
    let known = read_baseline(d);
    assert_eq!(known["confirmed_ambiguities"], known["conflicts"]);
    grammar(d, "B: 'p' 'q'; S: B 'b' 'z' | A 'b' 'z'; A: 'p' 'q';");
    run(d, &[TRACK, CHECK, "base", "g"], 0);
    grammar(d, finite);
    run(d, &[TRACK, CHECK, "base", "g"], 0);

    grammar(d, EXPR);
    let new = run(d, &[TRACK, CHECK, "base", "g"], 1);
    assert!(new.contains("New shift/reduce on '+'"));
    assert!(!new.contains("Newly confirmed ambiguity:"));
}

#[test]
fn evidence_is_specific_to_the_lookahead_and_respects_suppression_and_denial() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    let targets = include_str!("../../example/diagnostics/targets.rustylr");
    fs::write(d.join("g"), targets).unwrap();
    run(d, &["-c", TRACK, SAVE, "base", "g"], 0);
    let saved = read_baseline(d);
    let pairs = saved["confirmed_ambiguities"].as_array().unwrap();
    assert_eq!(pairs.len(), 1);
    assert_eq!(pairs[0]["lookahead"], "'c'");
    fs::write(d.join("g"), targets.replace("'y'", "'x'")).unwrap();
    let diff = run(d, &["-c", TRACK, CHECK, "base", "g"], 1);
    assert!(diff.contains("Newly confirmed ambiguity: reduce/reduce on 'b'"));
    assert!(diff.contains("in existing conflicts: 1"));

    for policy in ["%deny ambiguity;", "%deny conflicts;"] {
        fs::write(d.join("g"), targets.replace("%%", &format!("%%\n{policy}"))).unwrap();
        for command in [SAVE, CHECK] {
            assert!(run(d, &["-c", TRACK, command, "base", "g"], 1).contains(policy));
            assert_eq!(read_baseline(d), saved);
        }
    }
    fs::write(
        d.join("g"),
        targets.replace(
            "%%",
            "%%\n%allow reduce_reduce_conflict('c'); %deny ambiguity;",
        ),
    )
    .unwrap();
    run(d, &["-c", TRACK, SAVE, "base", "g"], 0);
    let filtered = read_baseline(d);
    assert_eq!(filtered["confirmed_ambiguities"], serde_json::json!([]));
    assert_eq!(filtered["conflicts"].as_array().unwrap().len(), 1);
}

#[test]
fn records_confirmations_beyond_the_display_sample_but_never_assumes_unchecked_pairs() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    grammar(
        d,
        "S: A 'b' | B 'b' | C 'b' | D 'b' | E 'b' | F 'b' | G 'b' | H 'b' | I 'b';
        A: 'p'; B: 'p'; C: 'p'; D: 'p'; E: 'p'; F: 'p'; G: 'p'; H: 'p'; I: 'p';",
    );
    let report = run(d, &[TRACK, SAVE, "base", "g"], 0);
    assert_eq!(report.matches("example (case ").count(), 3);
    let mut json = read_baseline(d);
    assert_eq!(json["conflicts"].as_array().unwrap().len(), 36);
    let pairs = json["confirmed_ambiguities"].as_array_mut().unwrap();
    assert_eq!(pairs.len(), 32);
    pairs.pop();
    pairs[0]["reductions"].as_array_mut().unwrap().reverse();
    fs::write(d.join("base"), json.to_string()).unwrap();
    let diff = run(d, &["-c", TRACK, CHECK, "base", "g"], 1);
    assert!(diff.contains("in existing conflicts: 1"), "{diff}");
}

#[test]
fn tracks_only_replayed_pairs_in_cells_with_both_shifts_and_reductions() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    let source = "S: A 'b' 'y' | B 'b' 'w' | 'p' 'b' 'z' | 'p' 'b' 'x'; A: 'p'; B: 'p';";
    grammar(d, source);
    run(d, &[TRACK, SAVE, "base", "g"], 0);
    grammar(d, &source.replace("'y'", "'x'"));
    let diff = run(d, &["-c", TRACK, CHECK, "base", "g"], 1);
    assert!(
        diff.contains("shift in S -> 'p' 'b' 'x', reduce A -> 'p'"),
        "{diff}"
    );
    assert!(diff.contains("in existing conflicts: 1"));
    assert!(diff.contains("0 new, 0 resolved, 4 existing"));

    // Neither shift participated in this ambiguity.
    grammar(d, &source.replace("'w'", "'y'"));
    let diff = run(d, &["-c", TRACK, CHECK, "base", "g"], 1);
    assert!(
        diff.contains("reduce/reduce on 'b': A -> 'p' and B -> 'p'"),
        "{diff}"
    );
    assert!(!diff.contains("shift/reduce"));
    run(d, &[TRACK, SAVE, "base", "g"], 0);
    run(d, &[TRACK, CHECK, "base", "g"], 0);
}

#[test]
fn ignores_unbounded_unknown_merge_only_and_resolved_conflicts() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    fs::write(
        d.join("g"),
        include_str!("../../example/diagnostics/multiple.rustylr"),
    )
    .unwrap();
    run(d, &[TRACK, SAVE, "base", "g"], 0);
    let saved = read_baseline(d);
    let pairs = saved["confirmed_ambiguities"].as_array().unwrap();
    assert_eq!(pairs.len(), 1);
    assert_eq!(pairs[0]["lookahead"], "'+'");
    fs::write(
        d.join("g"),
        include_str!("../../example/diagnostics/context-priority.rustylr"),
    )
    .unwrap();
    run(d, &[TRACK, SAVE, "base", "g"], 0);
    assert_eq!(
        read_baseline(d)["confirmed_ambiguities"],
        serde_json::json!([])
    );
    grammar(d, &format!("%left '+'; {EXPR}"));
    run(d, &[TRACK, SAVE, "base", "g"], 0);
    assert_eq!(
        read_baseline(d)["confirmed_ambiguities"],
        serde_json::json!([])
    );
}

#[test]
fn requires_a_baseline_command_and_well_formed_evidence() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    grammar(d, EXPR);
    run(d, &[TRACK, "g"], 2);
    run(d, &[TRACK, "--analyze", "g"], 2);
    run(d, &[TRACK, SAVE, "base", CHECK, "base", "g"], 2);
    for invalid in [
        r#"{"version":1,"conflicts":[],"confirmed_ambiguities":[]}"#,
        r#"{"version":1,"conflicts":[],"confirmed_ambiguities":null}"#,
        r#"{"version":2,"conflicts":[],"confirmed_ambiguities":null}"#,
        r#"{"version":2,"conflicts":[],"confirmed_ambiguities":[{"kind":"reduce_reduce","lookahead":"$","reductions":["A","B"]}]}"#,
        r#"{"version":3,"conflicts":[],"confirmed_ambiguities":[]}"#,
    ] {
        fs::write(d.join("base"), invalid).unwrap();
        assert!(run(d, &[TRACK, CHECK, "base", "g"], 1).contains("Cannot check conflicts"));
        assert_eq!(fs::read_to_string(d.join("base")).unwrap(), invalid);
    }
}

#[test]
fn a_known_shared_shift_witness_does_not_hide_a_later_production() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    // The prefix includes a nonterminal placeholder and an empty production.
    let source = "S: P E X; P: 'p' 'q'; E: ;
        X: A 'b' 'x' | A 'b' 'w' | 'p' 'b' 'x' | 'p' 'b' 'z' 'z'; A: 'p';";
    grammar(d, source);
    run(d, &[TRACK, SAVE, "base", "g"], 0);
    grammar(d, &source.replace("'w'", "'z' 'z'"));
    let diff = run(d, &[TRACK, CHECK, "base", "g"], 1);
    assert!(
        diff.contains("shift in X -> 'p' 'b' 'z' 'z', reduce A -> 'p'"),
        "{diff}"
    );
    assert!(diff.contains("in existing conflicts: 1"));
    let ordinary = run(d, &[CHECK, "base", "g"], 0);
    assert_eq!(
        diff.split("Conflicts:").last(),
        ordinary.split("Conflicts:").last()
    );
    run(d, &[TRACK, SAVE, "base", "g"], 0);
    assert_eq!(
        read_baseline(d)["confirmed_ambiguities"]
            .as_array()
            .unwrap()
            .len(),
        2
    );
    run(d, &[TRACK, CHECK, "base", "g"], 0);
}

#[test]
fn mixed_cells_follow_shift_reduce_policy_and_becoming_a_pure_conflict_counts_once() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    let mixed = "S: A 'b' 'y' | B 'b' 'y' | 'p' 'b' 'x'; A: 'p'; B: 'p';";
    for policy in [
        "%allow reduce_reduce_conflict('b');",
        "%allow shift_reduce_conflict('x');",
    ] {
        grammar(d, &format!("{policy} {mixed}"));
        run(d, &[TRACK, SAVE, "base", "g"], 0);
        run(d, &[TRACK, CHECK, "base", "g"], 0);
        grammar(d, &format!("{policy} %deny ambiguity; {mixed}"));
        assert!(run(d, &["-c", TRACK, CHECK, "base", "g"], 1).contains("%deny ambiguity;"));
    }
    grammar(
        d,
        &format!("%allow shift_reduce_conflict('b'); %deny ambiguity; {mixed}"),
    );
    run(d, &[TRACK, SAVE, "base", "g"], 0);
    run(d, &[TRACK, CHECK, "base", "g"], 0);
    assert_eq!(
        read_baseline(d)["confirmed_ambiguities"],
        serde_json::json!([])
    );

    grammar(d, &mixed.replace("B 'b' 'y'", "B 'b' 'z'"));
    run(d, &[TRACK, SAVE, "base", "g"], 0);
    grammar(d, &mixed.replace(" | 'p' 'b' 'x'", ""));
    let diff = run(d, &["-c", TRACK, CHECK, "base", "g"], 1);
    assert!(diff.contains("New reduce/reduce on 'b'"));
    assert!(!diff.contains("Newly confirmed ambiguity:"));
}
