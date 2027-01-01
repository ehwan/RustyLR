use std::fs;
use std::process::Command;

#[test]
fn analyze_reports_conflicts_without_emitting_parser_code() {
    let dir = std::env::temp_dir().join(format!("rustylr-analyze-{}", std::process::id()));
    fs::create_dir(&dir).unwrap();
    let input = dir.join("input.rustylr");
    let output = dir.join("out.tab.rs");
    fs::write(&output, "original").unwrap();
    for (mode, extra, success) in [
        ("", "", true),
        ("%deny conflicts;", "", false),
        ("", "--no-conflict", true),
    ] {
        fs::write(&input,format!("%%\n{mode} %optimize none; %tokentype char; %start S; S: A ',' ':' ';' | B ',' ':' '.'; A: 'x' 'y'; B: 'x' 'y';")).unwrap();
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_rustylr"));
        cmd.current_dir(&dir)
            .args(["--analyze", "--state", "0"])
            .arg(&input);
        if !extra.is_empty() {
            cmd.arg(extra);
        }
        let result = cmd.output().unwrap();
        let text = String::from_utf8_lossy(&result.stdout).to_string()
            + &String::from_utf8_lossy(&result.stderr);
        assert_eq!(result.status.success(), success, "{text}");
        assert_eq!(text.contains("k <= 3"), extra.is_empty(), "{text}");
        if extra.is_empty() {
            assert!(text.contains("Both branches can then shift ':'"), "{text}");
            assert!(
                text.contains("`A` expects ';' and `B` expects '.'."),
                "{text}"
            );
            assert!(!text.contains("Parse order:"), "{text}");
        }
        if success {
            assert!(text.contains("State 0:"), "{text}");
        }
        assert_eq!(fs::read_to_string(&output).unwrap(), "original");
    }
    fs::remove_file(input).unwrap();
    fs::remove_file(output).unwrap();
    fs::remove_dir(dir).unwrap();
}

#[test]
fn unknown_reports_the_prefix_limit_and_respects_suppression() {
    let input =
        std::env::temp_dir().join(format!("rustylr-lookahead-{}.rustylr", std::process::id()));
    for allow in ["", "%allow reduce_reduce_conflict('b');"] {
        fs::write(
            &input,
            format!(
                "%%\n%optimize none; %tokentype char; %start S; {allow}
            S: A Run 'x' | B Run 'y'; A: 'p'; B: 'p';
            Run: Block Block Block Block Block Block Block Block;
            Block: 'b' 'b' 'b' 'b' 'b' 'b' 'b' 'b';"
            ),
        )
        .unwrap();
        let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .args(["--analyze", "--no-backtrace"])
            .arg(&input)
            .output()
            .unwrap();
        let text = String::from_utf8_lossy(&result.stdout).to_string()
            + &String::from_utf8_lossy(&result.stderr);
        assert!(result.status.success(), "{text}");
        for phrase in [
            "The analysis could not determine a lookahead bound",
            "64-token limit",
            "1. Reduce to `A`",
            "2. Reduce to `B`",
        ] {
            assert_eq!(text.contains(phrase), allow.is_empty(), "{text}");
        }
        assert!(!text.contains("no fixed lookahead"), "{text}");
        assert!(!text.contains("Parse order:"), "{text}");
    }
    fs::remove_file(input).unwrap();
}

#[test]
fn recursive_merge_note_respects_visibility_and_conflict_policy() {
    let input = std::env::temp_dir().join(format!("rustylr-merge-{}.rustylr", std::process::id()));
    for (allow, hide, success, visible) in [
        ("%allow shift_reduce_conflict('+');", false, true, true),
        ("%allow shift_reduce_conflict('+');", true, true, false),
        (
            "%allow shift_reduce_conflict('+'); %allow recursive_merge(E);",
            false,
            true,
            false,
        ),
        ("%allow recursive_merge(E);", false, false, false),
    ] {
        fs::write(
            &input,
            format!("%%\n%tokentype char; %start E; %deny ambiguity; {allow}\n%merge E; E: E '+' E | 'n';"),
        )
        .unwrap();
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_rustylr"));
        cmd.arg("--analyze").arg(&input);
        if hide {
            cmd.arg("--no-conflict");
        }
        let result = cmd.output().unwrap();
        let text = String::from_utf8_lossy(&result.stdout).to_string()
            + &String::from_utf8_lossy(&result.stderr);
        assert_eq!(result.status.success(), success, "{text}");
        assert_eq!(text.contains("note[recursive_merge]"), visible, "{text}");
        if !success {
            assert!(text.contains("because of `%deny ambiguity;`"), "{text}");
        }
    }
    fs::remove_file(input).unwrap();
}

#[test]
fn conflict_policy_is_independent_of_note_visibility() {
    let input = std::env::temp_dir().join(format!("rustylr-deny-{}.rustylr", std::process::id()));
    let bounded = "S: A 'b' 'x' | B 'b' 'y'; A:'p' 'q'; B:'p' 'q';";
    let ambiguous = "S: S '+' S | 'n';";
    for (policy, rules, success, expected) in [
        ("%deny conflicts;", bounded, false, "at most 2 tokens"),
        (
            "%deny ambiguity; %deny conflicts;",
            ambiguous,
            false,
            "because of `%deny conflicts;`",
        ),
        (
            "%deny conflicts; %deny ambiguity;",
            bounded,
            false,
            "because of `%deny conflicts;`",
        ),
        (
            "%deny conflicts;",
            "S: 'a'* 'a'*;",
            false,
            "1. (shift 'a' in",
        ),
        (
            "%deny ambiguity;",
            "S: 'a'*? 'a'*;",
            false,
            "1. (reduce `'a'*?",
        ),
        ("%deny ambiguity;", bounded, true, ""),
        ("%deny ambiguity;", ambiguous, false, "grammar is ambiguous"),
        (
            "%lalr; %deny ambiguity;",
            ambiguous,
            false,
            "grammar is ambiguous",
        ),
        (
            "%lalr; %deny conflicts;",
            bounded,
            false,
            "because of `%deny conflicts;`",
        ),
        (
            "%lalr; %deny conflicts; %allow shift_reduce_conflict('+');",
            ambiguous,
            true,
            "no longer supported",
        ),
        (
            "%deny conflicts; %allow shift_reduce_conflict('+');",
            ambiguous,
            true,
            "",
        ),
        ("%deny conflicts; %left '+';", ambiguous, true, ""),
        (
            "%deny typo;",
            bounded,
            false,
            "Expected conflicts or ambiguity",
        ),
    ] {
        fs::write(
            &input,
            format!("%%\n%tokentype char; %start S; {policy} {rules}"),
        )
        .unwrap();
        let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .args(["--analyze", "--no-conflict"])
            .arg(&input)
            .output()
            .unwrap();
        let text = String::from_utf8_lossy(&result.stdout).to_string()
            + &String::from_utf8_lossy(&result.stderr);
        assert_eq!(result.status.success(), success, "{policy} {text}");
        assert!(text.contains(expected), "{policy} {text}");
    }
    fs::remove_file(input).unwrap();
}

#[test]
fn retired_directive_warns_without_creating_conflicts() {
    let dir = tempfile::tempdir().unwrap();
    let input = dir.path().join("legacy.rustylr");
    let grammar = include_str!("../../example/diagnostics/context-priority.rustylr");
    for policy in ["conflicts", "ambiguity"] {
        fs::write(
            &input,
            grammar.replace("%deny conflicts;", &format!("%lalr; %deny {policy};")),
        )
        .unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .args(["--analyze", "--no-conflict", "--playground-links", "never"])
            .arg(&input)
            .output()
            .unwrap();
        let text = String::from_utf8_lossy(&output.stdout).to_string()
            + &String::from_utf8_lossy(&output.stderr);
        assert!(output.status.success(), "{policy} {text}");
        assert_eq!(text.matches("no longer supported").count(), 1, "{text}");
        assert!(
            text.contains("automatically applies verified state merges"),
            "{text}"
        );
    }
    fs::write(
        &input,
        "%%\n%lalr; %tokentype char; %start S; %deny conflicts; S: A | B; A: 'c'; B: 'c';",
    )
    .unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_rustylr"))
        .args(["--analyze", "--no-conflict", "--playground-links", "never"])
        .arg(&input)
        .output()
        .unwrap();
    let text = String::from_utf8_lossy(&output.stdout).to_string()
        + &String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success(), "{text}");
    assert!(text.contains("because of `%deny conflicts;`"), "{text}");
    assert_eq!(text.matches("no longer supported").count(), 1, "{text}");
}

#[test]
fn conflicts_show_the_order_of_alternatives() {
    for (grammar, phrases) in [
        (
            "order.rustylr",
            [
                "1. (shift 'a' in",
                "Read 'a' or finish this pattern here",
                "1. (reduce `'b'+?",
                "Finish this pattern here or read the next 'b'",
            ],
        ),
        (
            "three.rustylr",
            [
                "`C`: `S(C(",
                "1. Reduce to `A`",
                "2. Reduce to `B`",
                "3. Reduce to `C`",
            ],
        ),
    ] {
        let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .current_dir(concat!(
                env!("CARGO_MANIFEST_DIR"),
                "/../example/diagnostics"
            ))
            .args(["--analyze", "--no-backtrace", grammar])
            .output()
            .unwrap();
        let text = String::from_utf8_lossy(&result.stdout).to_string()
            + &String::from_utf8_lossy(&result.stderr);
        assert!(result.status.success(), "{text}");
        assert!(!text.contains("DFS"), "{text}");
        assert!(
            !text.contains("(shift first)") && !text.contains("(reduce first)"),
            "{text}"
        );
        assert_eq!(
            text.contains("Parse order:"),
            grammar == "order.rustylr",
            "{text}"
        );
        for phrase in phrases {
            assert!(text.contains(phrase), "{text}");
        }
    }
}

#[test]
fn substitution_typo_reports_the_spelling_without_failing_analysis() {
    let dir = tempfile::tempdir().unwrap();
    let input = dir.path().join("typo.rustylr");
    for allow in ["", "%allow substitution_typo(tokentpye);"] {
        fs::write(
            &input,
            format!("%%\n%tokentype char; %start Word; {allow}\nWord($tokentpye): 'a';"),
        )
        .unwrap();
        let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .args(["--analyze", "--no-conflict"])
            .arg(&input)
            .output()
            .unwrap();
        let text = String::from_utf8_lossy(&result.stdout).to_string()
            + &String::from_utf8_lossy(&result.stderr);
        assert!(result.status.success(), "{text}");
        for expected in [
            "warning[substitution_typo]",
            "typo.rustylr:3:6",
            "Did you mean `$tokentype`?",
        ] {
            assert_eq!(text.contains(expected), allow.is_empty(), "{text}");
        }
    }
}

#[test]
fn forwarded_lists_report_the_type_and_respect_scoped_suppression() {
    let dir = tempfile::tempdir().unwrap();
    let input = dir.path().join("list.rustylr");
    for allow in ["", "%allow list_allocator(Word);"] {
        fs::write(
            &input,
            format!("%%\n%tokentype char; %start Word; {allow}\nWord(Vec<char>): ['a'-'z']+;"),
        )
        .unwrap();
        let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .args(["--analyze", "--no-conflict"])
            .arg(&input)
            .output()
            .unwrap();
        let text = String::from_utf8_lossy(&result.stdout).to_string()
            + &String::from_utf8_lossy(&result.stderr);
        assert!(result.status.success(), "{text}");
        for expected in [
            "warning[list_allocator]",
            "list.rustylr:3:6",
            "Vec<char, $allocator>",
            "Word(_)",
        ] {
            assert_eq!(text.contains(expected), allow.is_empty(), "{text}");
        }
    }
}

#[test]
fn analyze_explains_incompatible_inferred_alternatives() {
    let dir = tempfile::tempdir().unwrap();
    let input = dir.path().join("infer.rustylr");
    fs::write(&input,"%%\n%tokentype char; %start Entry;\nEntry(_) : '('! Name ')' | Name;\nName(char): ['a'-'z'];").unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
        .arg("--analyze")
        .arg(&input)
        .output()
        .unwrap();
    assert!(!result.status.success());
    let text = String::from_utf8_lossy(&result.stdout).to_string()
        + &String::from_utf8_lossy(&result.stderr);
    for expected in [
        "infer.rustylr:3:6",
        "alternative 1 returns `(char, char)`",
        "alternative 2 returns `char`",
        "`')'!`",
    ] {
        assert!(text.contains(expected), "{text}");
    }
}

#[test]
fn binding_shadow_labels_both_names_once_and_respects_allow() {
    let dir = tempfile::tempdir().unwrap();
    let input = dir.path().join("pair.rustylr");
    for allow in ["", "%allow binding_shadow(Pair);", "%allow binding_shadow;"] {
        fs::write(
            &input,
            format!("%%\n%tokentype char; %start Pair; {allow}\nPair((char, char)): x='a'\n    x='b' {{ (x, $2) }};"),
        ).unwrap();
        let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .args(["--analyze", "--no-conflict"])
            .arg(&input)
            .output()
            .unwrap();
        let text = String::from_utf8_lossy(&result.stdout).to_string()
            + &String::from_utf8_lossy(&result.stderr);
        assert!(result.status.success(), "{text}");
        assert_eq!(
            text.matches("warning[binding_shadow]").count(),
            usize::from(allow.is_empty()),
            "{text}"
        );
        for expected in [
            "pair.rustylr:4:5",
            "previous binding here",
            "name bound again here",
            "%allow binding_shadow(Pair);",
        ] {
            assert_eq!(text.contains(expected), allow.is_empty(), "{text}");
        }
    }
}
