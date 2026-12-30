use super::super::{
    code_action::code_actions_in, diagnostics::compile_and_get_diagnostics_in, position::Source,
};
use lsp_types::{CodeActionOrCommand, Diagnostic, DiagnosticSeverity};

fn preview(diagnostic: &Diagnostic) -> &str {
    diagnostic.data.as_ref().unwrap()["rustylr_impact"]
        .as_str()
        .unwrap()
}

fn analyze(text: &str) -> Vec<Diagnostic> {
    compile_and_get_diagnostics_in(&Source::new(text))
}

#[test]
fn one_fix_covers_the_document_even_when_requested_at_a_single_hint() {
    let text = "%%\n%optimize none; %tokentype char; %start S; %deny ambiguity;
        S: A 't' 'a' | B 't' 'b' | C 't' | D 't' | E 't' | 'r' 't';
        A: 'p'; B: 'p'; C: 'q'; D: 'q'; E: 'r';";
    let source = Source::new(text);
    let diagnostics = compile_and_get_diagnostics_in(&source);
    let hint = diagnostics
        .iter()
        .find(|d| d.severity == Some(DiagnosticSeverity::HINT))
        .unwrap();
    let impact =
        "2 conflict groups, including confirmed ambiguity in 1 (exception to %deny ambiguity)";
    assert_eq!(preview(hint), impact);
    assert!(hint.message.contains("Reduce to `C` at 4:"));
    assert!(hint.message.contains("`D` at 4:"));
    let matching: Vec<_> = diagnostics
        .iter()
        .filter(|d| {
            d.data.as_ref().unwrap()["rustylr_allow"] == "%allow reduce_reduce_conflict('t');"
        })
        .cloned()
        .collect();
    assert_eq!(matching.len(), 2);
    for requested in [vec![hint.clone()], matching] {
        let actions = code_actions_in(
            &source,
            "file:///test.rustylr".parse().unwrap(),
            None,
            hint.range,
            requested,
        );
        let [CodeActionOrCommand::CodeAction(action)] = &actions[..] else {
            panic!("{actions:?}")
        };
        assert_eq!(
            action.title,
            format!("Hide {impact} — `%allow reduce_reduce_conflict('t');`")
        );
        assert_eq!(action.is_preferred, Some(false));
        let edit = &action
            .edit
            .as_ref()
            .unwrap()
            .changes
            .as_ref()
            .unwrap()
            .values()
            .next()
            .unwrap()[0];
        let remaining = analyze(&text.replacen("%%\n", &format!("%%\n{}", edit.new_text), 1));
        assert_eq!(remaining.len(), 1);
        assert!(remaining[0].message.contains("Shift/Reduce"));
    }
}

#[test]
fn partial_scope_uses_the_current_allowances_and_the_matched_lookahead() {
    let text = "%%\n%optimize none; %tokentype char; %start S; %deny ambiguity;
        S: A 'b' 'x' | B 'b' 'y' | A 'c' | B 'c' | C 'b' 'a' | D 'b' 'd';
        A: 'p'; B: 'p'; C: 'q'; D: 'q';";
    let d = analyze(text);
    assert_eq!(d.len(), 2);
    let b = d
        .iter()
        .find(|d| d.severity == Some(DiagnosticSeverity::HINT))
        .unwrap();
    assert_eq!(preview(b), "1 conflict group and part of 1 more");
    assert!(
        b.message
            .contains("other lookaheads remain, including confirmed ambiguity")
    );
    let c = d
        .iter()
        .find(|d| d.severity == Some(DiagnosticSeverity::ERROR))
        .unwrap();
    assert_eq!(
        preview(c),
        "part of 1 conflict group, including confirmed ambiguity (exception to %deny ambiguity)"
    );
    assert!(!c.message.contains("remain, including confirmed ambiguity"));
    assert!(analyze(&text.replace("%%", "%% %allow reduce_reduce_conflict;")).is_empty());
    let filtered = text.replace("%%", "%% %allow reduce_reduce_conflict('b');");
    let d = analyze(&filtered);
    assert_eq!(d.len(), 1);
    assert_eq!(
        preview(&d[0]),
        "1 conflict group, including confirmed ambiguity (exception to %deny ambiguity)"
    );
    let denied = analyze(&text.replace("%%", "%% %deny conflicts;"));
    assert!(
        denied
            .iter()
            .all(|d| preview(d).ends_with("(exception to %deny conflicts)"))
    );
}

#[test]
fn ambiguities_beyond_the_display_limit_are_attributed_to_their_lookahead() {
    let text = "%%\n%optimize none; %tokentype char; %start S; %deny ambiguity;
        S: A 'a' | B 'a' | A 'b' | B 'b' | A 'c' | B 'c' | A 'd' | B 'd'
          | C 'd' 'x' | D 'd' 'y';
        A: 'p'; B: 'p'; C: 'q'; D: 'q';";
    for mode in ["", "%lalr;"] {
        let d = analyze(&text.replace("%%", &format!("%% {mode}")));
        let group = d
            .iter()
            .find(|d| d.severity == Some(DiagnosticSeverity::ERROR))
            .unwrap();
        assert!(!group.message.contains("case 4"));
        assert!(
            group
                .message
                .contains("other lookaheads remain, including confirmed ambiguity")
        );
        let hint = d
            .iter()
            .find(|d| d.severity == Some(DiagnosticSeverity::HINT))
            .unwrap();
        assert_eq!(
            preview(hint),
            "1 conflict group and part of 1 more, including confirmed ambiguity in 1 (exception to %deny ambiguity)"
        );
    }
}

#[test]
fn mixed_cells_keep_reduce_pair_evidence_under_the_shift_reduce_policy() {
    let text = "%%\n%optimize none; %tokentype char; %start S;
        S: A 'b' 'y' | B 'b' 'y' | 'p' 'b' 'x' | C 'b' 'v' | D 'b' 'w';
        A: 'p'; B: 'p'; C: 'q'; D: 'q';";
    let d = analyze(text);
    // Both primary reductions get a copy of the same shift/reduce group.
    assert_eq!(d.len(), 3);
    assert_ne!(d[0].range, d[1].range);
    for diagnostic in &d[..2] {
        assert_eq!(
            preview(diagnostic),
            "1 conflict group, including confirmed ambiguity"
        );
        assert_eq!(
            diagnostic.data.as_ref().unwrap()["rustylr_allow"],
            "%allow shift_reduce_conflict('b');"
        );
    }
    assert_eq!(preview(&d[2]), "1 conflict group");
    let filtered = analyze(&text.replace("%%", "%% %allow shift_reduce_conflict('b');"));
    assert_eq!(filtered.len(), 1);
    assert_eq!(preview(&filtered[0]), "1 conflict group");
}

#[test]
fn examples_are_capped_without_capping_the_scope() {
    let text = "%%\n%optimize none; %tokentype char; %start S;
        S: A 't' | B 't' | C 't' | D 't' | E 't' | F 't' | G 't' | H 't' | I 't' | J 't';
        A:'a'; B:'a'; C:'c'; D:'c'; E:'e'; F:'e'; G:'g'; H:'g'; I:'i'; J:'i';";
    let d = analyze(text);
    assert_eq!(d.len(), 5);
    for diagnostic in &d {
        assert_eq!(
            preview(diagnostic),
            "5 conflict groups, including confirmed ambiguity in 5"
        );
        assert!(diagnostic.message.ends_with("… and 1 more"));
    }
    assert!(!d[0].message.contains("Reduce to `A` at"));
    assert!(d[4].message.contains("Reduce to `A` at"));
}

#[test]
fn merged_class_names_can_also_match_a_user_token() {
    let text = "%%\n%tokentype Token; %start S;
        %token p Token::P; %token q Token::Q;
        %token x Token::X; %token y Token::Y; %token TerminalClass1 Token::Z;
        S: A [x y] | B [x y] | C TerminalClass1 | D TerminalClass1;
        A: p p; B: p p; C: q q; D: q q;";
    let d = analyze(text);
    assert_eq!(d.len(), 2, "{d:?}");
    for diagnostic in d {
        assert_eq!(
            diagnostic.data.as_ref().unwrap()["rustylr_allow"],
            "%allow reduce_reduce_conflict(TerminalClass1);"
        );
        assert_eq!(
            preview(&diagnostic),
            "2 conflict groups, including confirmed ambiguity in 2"
        );
    }
    assert!(
        analyze(&text.replace("%%", "%% %allow reduce_reduce_conflict(TerminalClass1);"))
            .is_empty()
    );
}

#[test]
fn recovery_and_lalr_merge_do_not_imply_ambiguity() {
    for (text, expected) in [
        (
            include_str!("../../../../example/diagnostics/recovery.rustylr"),
            "1 conflict group",
        ),
        (
            include_str!("../../../../example/diagnostics/lalr.rustylr"),
            "part of 1 conflict group",
        ),
    ] {
        let d = analyze(&text.replace("%%", "%% %deny ambiguity;"));
        assert_eq!(preview(&d[0]), expected);
    }
}

#[test]
fn unchecked_lookaheads_do_not_inherit_confirmations_or_deny_exceptions() {
    // Nine reductions give 36 pairs. The first lookahead exhausts the
    // group budget, leaving 't' unchecked even though 'a' is ambiguous.
    let text = "%%\n%optimize none; %tokentype char; %start S; %deny ambiguity;
        S: A 'a' | B 'a' | C 'a' | D 'a' | E 'a' | F 'a' | G 'a' | H 'a' | I 'a'
         | A 't' | B 't' | C 't' | D 't' | E 't' | F 't' | G 't' | H 't' | I 't'
         | X 't' 'x' | Y 't' 'y';
        A:'p'; B:'p'; C:'p'; D:'p'; E:'p'; F:'p'; G:'p'; H:'p'; I:'p';
        X:'q'; Y:'q';";
    let d = analyze(text);
    let hint = d
        .iter()
        .find(|d| d.severity == Some(DiagnosticSeverity::HINT))
        .unwrap();
    assert_eq!(
        preview(hint),
        "1 conflict group and part of 1 more (incomplete group analysis)"
    );
    assert!(
        hint.message
            .contains("remain, including confirmed ambiguity")
    );
    let fresh = analyze(&text.replace("%%", "%% %allow reduce_reduce_conflict('a');"));
    assert!(
        fresh
            .iter()
            .all(|d| preview(d).contains("exception to %deny ambiguity"))
    );
}
