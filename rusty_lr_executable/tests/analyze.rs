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
        ("%glr;", "", true),
        ("", "", false),
        ("%glr;", "--no-conflict", true),
    ] {
        fs::write(&input,format!("%%\n{mode} %nooptim; %tokentype char; %start S; S: A ',' ':' ';' | B ',' ':' '.'; A: 'x' 'y'; B: 'x' 'y';")).unwrap();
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
                text.contains("expects ';'") && text.contains("expects '.'"),
                "{text}"
            );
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
    for allow in ["", "%allow reduce_reduce_conflict_glr('b');"] {
        fs::write(
            &input,
            format!(
                "%%\n%glr; %nooptim; %tokentype char; %start S; {allow}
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
        for phrase in ["Lookahead: unknown", "64-token limit", "DFS tries reduce"] {
            assert_eq!(text.contains(phrase), allow.is_empty(), "{text}");
        }
        assert!(!text.contains("no fixed lookahead"), "{text}");
    }
    fs::remove_file(input).unwrap();
}
