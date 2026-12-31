use std::fs;
use std::process::Command;

const MULTIPLE: &str = include_str!("../../example/diagnostics/multiple.rustylr");

fn analyze(source: &str, args: &[&str]) -> String {
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("input.rustylr"), source).unwrap();
    let output = dir.path().join("out.tab.rs");
    fs::write(&output, "original").unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
        .current_dir(dir.path())
        .args(["--analyze", "--no-backtrace", "--no-conflict-resolve"])
        .args(args)
        .arg("input.rustylr")
        .output()
        .unwrap();
    assert!(result.status.success(), "{result:?}");
    assert_eq!(fs::read(output).unwrap(), b"original");
    String::from_utf8(result.stdout).unwrap()
}

#[test]
fn conflict_state_precedes_bypass_and_chain_compression() {
    // The file specifies none. The override must apply to both the report and the lookup.
    let inspect = |flag, index| analyze(MULTIPLE, &["--optimize", "balanced", flag, index]);
    let report = inspect("--analysis-state", "20");
    assert!(report.contains("state 20 before compression"), "{report}");
    assert!(report.contains("--analysis-state 20"), "{report}");
    let (_, row) = report.split_once("Analysis state 20:").unwrap();
    assert!(
        row.contains("'d' => { C -> 'p'\n              D -> 'p' }"),
        "{row}"
    );
    assert!(
        row.contains("From States: {\n    Analysis state 18\n    Analysis state 19\n}"),
        "{row}"
    );

    let runtime = inspect("--state", "15");
    let (_, row) = runtime.split_once("State 15:").unwrap();
    assert!(
        row.contains("'d' => { C -> 'p'\n              D -> 'p' }"),
        "{row}"
    );
    assert!(
        row.contains("From States: {\n    State 13\n    State 14\n}"),
        "{row}"
    );
    assert!(inspect("--state", "20").contains("eof => { S -> '3' Nested }"));

    // Analysis indices remain valid beyond the last runtime row.
    assert!(inspect("--analysis-state", "49").contains("Analysis state 48"));
    assert!(inspect("--analysis-state", "2").contains("Expr => Analysis state 4"));
    // These rows disappear altogether from the runtime table.
    assert!(inspect("--analysis-state", "3").contains("Expr -> 'n' •"));
    assert!(inspect("--analysis-state", "11").contains("'c' => Analysis state 12"));
    assert!(inspect("--state", "9").contains("'b' -> 'c' -> 'x' => State 10"));
}

#[test]
fn distinct_lookahead_bounds_survive_a_runtime_state_merge() {
    // Precedence removes the shift of z. Both states after p have the same
    // actions, but only the second context needs another token after t.
    let source = "%%
        %tokentype char; %start S; %left 'z';
        S: '1' X 't' 'x'     | '1' Y 't' 'y'     | '1' 'p' 'q' 'z' | '1' Z 'z'
         | '2' X 't' 'u' 'x' | '2' Y 't' 'u' 'y' | '2' Z 'z';
        X: 'p' %prec 'z';
        Y: 'p' %prec 'z';
        Z: 'p' 'q' %prec 'z';";
    let report = analyze(source, &[]);
    let index = |k| {
        let (_, rest) = report.split_once(&format!("k <= {k}, state ")).unwrap();
        let (id, _) = rest.split_once(" before compression").unwrap();
        assert!(
            report.contains(&format!("--analysis-state {id}`")),
            "{report}"
        );
        id
    };
    let (first, second) = (index(2), index(3));
    assert_ne!(first, second);

    let item = "S -> '1' 'p' • 'q' 'z'";
    for (id, has_item) in [(first, true), (second, false)] {
        let row = analyze(source, &["-c", "--analysis-state", id]);
        assert!(row.contains(&format!("Analysis state {id}:")), "{row}");
        assert_eq!(row.contains(item), has_item, "{row}");
        assert!(
            row.contains("'t' => { X -> 'p'\n              Y -> 'p' }"),
            "{row}"
        );
        let (_, incoming) = row.split_once("From States: {").unwrap();
        let (incoming, _) = incoming.split_once('}').unwrap();
        assert_eq!(incoming.matches("Analysis state ").count(), 1, "{row}");
    }
    let merged = analyze(source, &["-c", "--state", "3"]);
    assert!(
        merged.contains("'t' => { X -> 'p'\n              Y -> 'p' }"),
        "{merged}"
    );
    assert!(merged.contains(item), "{merged}");
    assert!(
        merged.contains("From States: {\n    State 2\n    State 11\n}"),
        "{merged}"
    );
}

#[test]
fn similar_states_are_in_the_selected_automaton() {
    let lalr = include_str!("../../example/diagnostics/lalr.rustylr");
    let lr = lalr.replace("%lalr;", "");
    let args = ["-c", "--analysis-state", "3"];
    let separate = analyze(&lr, &args);
    assert!(
        separate.contains("Similar States: {\n    Analysis state 9\n}"),
        "{separate}"
    );
    let merged = analyze(lalr, &args);
    assert!(!merged.contains("Similar States:"), "{merged}");
    assert!(
        merged.contains("'d' => { A -> 'c'\n              B -> 'c' }"),
        "{merged}"
    );
}
