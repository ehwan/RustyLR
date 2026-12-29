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
