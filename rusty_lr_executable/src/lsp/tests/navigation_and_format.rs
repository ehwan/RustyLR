use super::super::diagnostics::compile_and_get_diagnostics;
use super::super::formatter::{directive_edits, format_reduce_action, formatting};
use super::super::goto_definition::find_definition;
use super::super::grammar::split_stream;
use super::super::position::{offset_to_position, position_to_offset};
use super::super::references::find_references;
use lsp_types::{DiagnosticSeverity, TextEdit};
use proc_macro2::TokenStream;
use std::str::FromStr;

fn apply_edits(content: &str, edits: Vec<TextEdit>) -> String {
    let mut edits: Vec<_> = edits
        .into_iter()
        .map(|edit| {
            (
                position_to_offset(content, edit.range.start),
                position_to_offset(content, edit.range.end),
                edit.new_text,
            )
        })
        .collect();
    edits.sort_by_key(|(start, _, _)| *start);
    let mut out = String::new();
    let mut cursor = 0;
    for (start, end, text) in edits {
        out.push_str(&content[cursor..start]);
        out.push_str(&text);
        cursor = end;
    }
    out.push_str(&content[cursor..]);
    out
}

#[test]
fn goto_definition_and_references_cover_terminals_nonterminals_prec_and_error() {
    let grammar = r#"
#[derive(Debug, Clone)]
pub enum Token { Num(i32), Plus, Minus }
%%
%tokentype Token;
%start E;
%left plus;
%left minus;
%token num Token::Num(_);
%token plus Token::Plus;
%token minus Token::Minus;
E(_) : E plus num {{ 0 }}
     | minus E %prec minus
     | error
     ;
"#;

    // Definition of `plus` & `minus`
    let plus_def = find_definition(
        grammar,
        offset_to_position(grammar, grammar.find("plus num").unwrap()),
    )
    .unwrap();
    assert_eq!(
        plus_def.start,
        offset_to_position(grammar, grammar.find("%token plus").unwrap() + 7)
    );

    let prec_def = find_definition(
        grammar,
        offset_to_position(grammar, grammar.find("%prec minus").unwrap() + 6),
    )
    .unwrap();
    assert_eq!(
        prec_def.start,
        offset_to_position(grammar, grammar.find("%token minus").unwrap() + 7)
    );

    // References for terminal, non-terminal, precedence/error, and no action leak
    let minus_refs = find_references(
        grammar,
        offset_to_position(grammar, grammar.find("%prec minus").unwrap() + 6),
    )
    .unwrap();
    assert_eq!(minus_refs.len(), 4);
    for r in minus_refs {
        assert_eq!(
            &grammar[position_to_offset(grammar, r.start)..position_to_offset(grammar, r.end)],
            "minus"
        );
    }

    let e_refs = find_references(
        grammar,
        offset_to_position(grammar, grammar.find("%start E").unwrap() + 7),
    )
    .unwrap();
    assert_eq!(e_refs.len(), 4);

    let err_refs = find_references(
        grammar,
        offset_to_position(grammar, grammar.find("error").unwrap()),
    )
    .unwrap();
    assert_eq!(err_refs.len(), 1);

    assert!(
        find_references(
            grammar,
            offset_to_position(grammar, grammar.find("{ 0 }").unwrap() + 2),
        )
        .is_none()
    );
}

#[test]
fn diagnostics_split_stream_conflicts_counterexamples_and_allow_data() {
    let basic = "#[derive(Debug, Clone)]\npub enum Token { Num(i32), Plus }\n%%\n%tokentype Token;\n%start E;\n%token num Token::Num(_);\n%token plus Token::Plus;\nE(_) : E plus num {{ 0 }} | num {{ 0 }};\n";
    let (separator, macro_ts) = split_stream(TokenStream::from_str(basic).unwrap()).unwrap();
    assert!(basic[..separator.start].contains("enum Token"));
    assert_eq!(&basic[separator], "%%");
    assert!(macro_ts.to_string().contains("tokentype") && macro_ts.to_string().contains("start E"));

    let bad_diags = compile_and_get_diagnostics("%%\n%start E;\nE : num plus error ;\n");
    assert!(
        bad_diags
            .iter()
            .any(|d| d.message.contains("not defined") || d.message.contains("error"))
    );

    // Shift/Reduce conflict counterexample
    let sr_diags = compile_and_get_diagnostics(
        "#[derive(Debug, Clone)]\npub enum Token { Num(i32), Plus }\n%%\n%tokentype Token;\n%start E;\n%token num Token::Num(_);\n%token plus Token::Plus;\nE(i32) : E plus E {{ 0 }} | num {{ 0 }};\n",
    );
    let sr = sr_diags
        .iter()
        .find(|d| d.message.contains("Shift/Reduce conflict"))
        .unwrap();
    assert!(
        sr.message
            .contains("Shift/Reduce conflict on `plus`: grammar is ambiguous")
    );
    assert!(sr.message.contains("example: `E plus E plus E`"));
    assert!(sr.message.contains("Parse order"), "{}", sr.message);
    assert!(!sr.message.contains("backtrace") && !sr.message.contains("item trace"));

    // Reduce/Reduce conflict counterexample
    let rr_diags = compile_and_get_diagnostics(
        "#[derive(Debug, Clone)]\npub enum Token { Num(i32) }\n%%\n%optimize none;\n%tokentype Token;\n%start S;\n%token num Token::Num(_);\nS(i32) : A { A } | B { B }; A(i32) : num {{ 0 }}; B(i32) : num {{ 0 }};\n",
    );
    let rr = rr_diags
        .iter()
        .find(|d| d.message.contains("Reduce/Reduce conflict"))
        .unwrap();
    assert!(
        rr.message
            .contains("Reduce/Reduce conflict on `eof`: grammar is ambiguous")
    );
    assert!(
        rr.message.contains("example: `num`")
            && rr.message.contains("1. Reduce to `A`")
            && rr.message.contains("2. Reduce to `B`")
            && !rr.message.contains("Parse order:")
    );

    // GLR ambiguity warning + %allow quick fix
    let glr_diags = compile_and_get_diagnostics(
        "%%\n%tokentype char;\n%start E;\nE(i32) : E '+' e2=E { E + e2 } | E '*' e2=E { E * e2 } | '1' {{ 1 }};\n",
    );
    let glr_info = glr_diags
        .iter()
        .find(|d| {
            d.severity == Some(DiagnosticSeverity::WARNING)
                && d.message.contains("Shift/Reduce conflict on '*'")
        })
        .unwrap();
    // Repeating one production adds no information, but different rules
    // still need to be identifiable when a group contains both cases.
    for detail in [
        "1. Reduce: `(E '*' E) '*' E`",
        "2. Shift: `E '*' (E '*' E)`",
        "1. (reduce `E -> E '+' E`)",
        "2. (shift '*' in `E -> E '*' E`)",
    ] {
        assert!(glr_info.message.contains(detail), "{}", glr_info.message);
    }
    assert_eq!(
        glr_info.data.as_ref().unwrap()["rustylr_allow"],
        "%allow shift_reduce_conflict('*');"
    );

    // Unambiguous LR(2) lookahead diagnosis
    let lr2_diags = compile_and_get_diagnostics(
        "%%\n%tokentype char;\n%start S;\n%deny conflicts; S : A ',' ';' | B ',' '.';\nA : 'x' 'y';\nB : 'x' 'y';\n",
    );
    let lr2 = lr2_diags
        .iter()
        .find(|d| d.severity == Some(DiagnosticSeverity::ERROR))
        .unwrap();
    assert!(lr2.message.contains("k <= 2"));
    assert!(lr2.message.contains("expects ';'") && lr2.message.contains("expects '.'"));

    let lazy = compile_and_get_diagnostics("%%\n%tokentype char; %start S; S: 'a'*? ';';");
    assert!(lazy.is_empty());
}

#[test]
fn formatter_rules_directives_actions_and_comment_preservation() {
    let mock = r#"
#[derive(Debug, Clone)]
pub enum Token { Num(i32), Plus }
%%
%tokentype
    Token;
%start    E;
%error
    ParserState;
%allow
    unused_terminals([
        'a'-'z'
        '+'
    ]);
%left    plus   "spaced literal";
%token n Token::Num(_);
%token plus   Token::Plus;

E(i32):left=E plus n { left }
| n {
    n
}
;
"#;
    let formatted = apply_edits(mock, formatting(mock));
    assert!(formatted.contains("%token n Token::Num(_);"));
    assert!(formatted.contains("%tokentype Token;"));
    assert!(formatted.contains("%error ParserState;"));
    assert!(formatted.contains("%allow unused_terminals([ 'a'-'z' '+' ]);"));
    assert!(formatted.contains("%left plus \"spaced literal\";"));
    assert!(
        formatted
            .contains("E(i32)\n    : left=E plus n { left }\n    | n {\n        n\n    }\n    ;")
    );

    assert_eq!(
        format_reduce_action(
            "{\n                if n > 0 {\n                    n\n                } else {\n                    0\n                }\n            }",
            "\n"
        ),
        "{\n        if n > 0 {\n            n\n        } else {\n            0\n        }\n    }"
    );

    let ml = "%%\n%tokentype\n    [u8; 32];\n%error\n    &'a   str;\n%start\n    E;\n";
    let ml_f = apply_edits(ml, directive_edits(ml));
    assert!(
        ml_f.contains("%tokentype [u8; 32];")
            && ml_f.contains("%error &'a str;")
            && ml_f.contains("%start E;")
    );

    // Comment preservation across grammar rules, actions, directives, and parser.rustylr fixture
    let rule_cmt =
        "%%\n%tokentype Token;\n%token a Token::A;\nRule(i32): a {{ 1 }}\n// | a {{ 2 }}\n;\n";
    assert!(
        apply_edits(rule_cmt, formatting(rule_cmt))
            .contains("Rule(i32): a {{ 1 }}\n// | a {{ 2 }}\n;")
    );

    let act_cmt = "%%\n%tokentype Token;\n%token a Token::A;\nRule(i32): a {\n    // keep this comment\n    { 1 }\n}\n;\n";
    assert!(apply_edits(act_cmt, formatting(act_cmt)).contains(
        "Rule(i32)\n    : a {\n        // keep this comment\n        { 1 }\n    }\n    ;"
    ));

    let dir_cmt = "%%\n%tokentype\n    // token type comment\n    Token;\n";
    assert!(
        apply_edits(dir_cmt, directive_edits(dir_cmt))
            .contains("%tokentype\n    // token type comment\n    Token;")
    );

    let semi1 = "%%\n%token num Token::Num(_); // comment; here\n";
    assert_eq!(apply_edits(semi1, formatting(semi1)), semi1);
    let semi2 = "%%\n%token num Token::Num(_) /* comment; here */ ;\n";
    assert_eq!(apply_edits(semi2, formatting(semi2)), semi2);

    let fixture = include_str!("../../../../rusty_lr_parser/src/parser/parser.rustylr");
    let fixture_fmt = apply_edits(fixture, formatting(fixture));
    assert!(fixture_fmt.contains("// Keep the option contextual"));
    assert!(super::super::grammar::parse_args(&fixture_fmt).is_ok());
}

#[test]
fn grammar_safety_diagnostics() {
    for (body, message) in [
        ("A: A;", "cannot derive a finite token sequence"),
        (
            "%left 'p'; A: X; X: B X 'x' | 'p'; B: %prec 'p';",
            "Nullable reduce cycle cannot be expanded safely",
        ),
        ("A: A | 'x';", "without consuming input"),
        ("A: B | 'x'; B: A;", "without consuming input"),
    ] {
        let source = format!("%%\n%tokentype char;\n%start A;\n{body}\n");
        let diagnostics = compile_and_get_diagnostics(&source);
        assert!(
            diagnostics
                .iter()
                .any(|d| d.severity == Some(DiagnosticSeverity::ERROR)
                    && d.message.contains(message)),
            "{diagnostics:?}"
        );
    }
}

#[test]
fn reduction_order_appears_once_in_plain_text() {
    let ds = compile_and_get_diagnostics(
        "%%\n%tokentype char; %start S; S:A ',' ';' | B ',' '.'; A:'x' 'y'; B:'x' 'y';",
    );
    let note = ds
        .iter()
        .find(|d| d.message.contains("Reduce/Reduce conflict"))
        .unwrap();
    assert_eq!(note.message.matches("1. Reduce to `A`").count(), 1);
    assert_eq!(note.message.matches("2. Reduce to `B`").count(), 1);
    assert!(!note.message.contains("Parse order:"));
    assert!(note.message.contains("k <= 2"), "{}", note.message);
    assert!(note.message.contains("expects ';'") && note.message.contains("expects '.'"));
    assert!(!note.message.contains("unambiguous"));
}

fn conflict_message(grammar: &str) -> String {
    let diagnostics = compile_and_get_diagnostics(&format!(
        "%%\n%optimize none; %tokentype char; %start S; {grammar}"
    ));
    diagnostics
        .iter()
        .find(|d| d.message.contains("conflict on"))
        .unwrap_or_else(|| panic!("{diagnostics:?}"))
        .message
        .clone()
}

#[test]
fn lookahead_refines_incoming_stacks_together() {
    // Both prefixes reach the same conflict. Mixing the two histories would
    // make both branches appear to accept either 'x' or 'y'.
    let swapped = conflict_message(
        "S: 'a' C 'b' 'x' | 'a' D 'b' 'y' | 'c' C 'b' 'y' | 'c' D 'b' 'x'; C: 'z' A; D: 'z' B; A: 'p'; B: 'p';",
    );
    assert!(swapped.contains("k <= 2"), "{swapped}");

    // The shortest representative alone would underestimate the upper bound.
    let longer = conflict_message(
        "S: 'a' C 'b' 'x' | 'a' D 'b' 'y' | 'c' C 'b' 'u' 'x' | 'c' D 'b' 'u' 'y'; C: 'z' A; D: 'z' B; A: 'p'; B: 'p';",
    );
    assert!(longer.contains("k <= 3"), "{longer}");
    assert!(!longer.contains("next token distinguishes"));
}

#[test]
fn lookahead_counts_terminals_beyond_example_search_depth() {
    let run = "'b' ".repeat(11);
    let message = conflict_message(&format!("S: A {run} 'x' | B {run} 'y'; A: 'p'; B: 'p';"));
    assert!(message.contains("k <= 12"), "{message}");
    assert!(message.contains("expects 'x'") && message.contains("expects 'y'"));
    let sr = conflict_message("S: 'p' 'b' 'x' | A 'b' 'y'; A: 'p';");
    assert!(
        sr.contains("k <= 2")
            && sr.contains("Parse order:\n  1. (reduce `A -> 'p'`)")
            && !sr.contains("(reduce first)"),
        "{sr}"
    );
    let nullable = conflict_message("S: A X 'b' 'x' | B Y 'b' 'y'; A: 'p'; B: 'p'; X: ; Y: ;");
    assert!(nullable.contains("k <= 2"), "{nullable}");
}

#[test]
fn lookahead_distinguishes_unbounded_input_from_incomplete_search() {
    for body in ["X 't' |", "'t' X |", "'t' X 'v' |"] {
        let message = conflict_message(&format!(
            "S: A 'b' X 'x' | B 'b' X 'y'; A: 'p'; B: 'p'; X: {body};"
        ));
        assert!(message.contains("no fixed lookahead"), "{message}");
        assert!(message.contains("('t')") && !message.contains("Parse order:"));
        assert!(message.contains("1. Reduce to `A`\n2. Reduce to `B`"));
        assert!(!message.contains("k <=") && !message.contains("unambiguous"));
    }
    let sr = conflict_message("S: 'p' 'b' X 'x' | A 'b' X 'y'; A:'p'; X:'t' X 'v' | ;");
    assert!(
        sr.contains("no fixed lookahead") && sr.contains("before shift"),
        "{sr}"
    );

    let run = "'b' ".repeat(65);
    let message = conflict_message(&format!("S: A {run} 'x' | B {run} 'y'; A: 'p'; B: 'p';"));
    assert!(
        message.contains("The analysis could not determine a lookahead bound"),
        "{message}"
    );
    assert!(message.contains("64-token limit"), "{message}");
    assert!(message.contains("does not imply ambiguity"), "{message}");
    assert!(!message.contains("no fixed lookahead"));
}

#[test]
fn lookahead_can_repeat_entry_and_unwind_at_different_rates() {
    // Neither branch can consume infinitely many b's from any *fixed* entry.
    let message = conflict_message("S: A 'x' | B 'y'; A:'a' A 'b' 'b' | 'p'; B: 'a' B 'b' | 'p';");
    assert!(message.contains("no fixed lookahead"), "{message}");
    assert!(message.contains("('a')^n 'p'") && message.contains("('b' 'b')"));
    assert!(message.contains("('b')"));
}

#[test]
fn lookahead_keeps_deep_histories_correlated() {
    // The deciding state lies below the bounded stack search. Joining
    // independent histories would manufacture a common 't' loop.
    let run = "'z' ".repeat(160);
    let grammar = |first: &str| {
        format!(
            "S: 'a' C 'b' 'x' T 'u' | 'a' D 'b' {first} T 'w' |
            'c' C 'b' 'y' T 'v' | 'c' D 'b' 'x' T 'v';
         C: {run} A; D: {run} B; A: 'p'; B: 'p'; T: T 't' | ;"
        )
    };
    let fake = conflict_message(&grammar("'y'"));
    assert!(fake.contains("k <= 2"), "{fake}");
    assert!(!fake.contains("unknown") && !fake.contains("stack entries"));
    let real = conflict_message(&grammar("'x'"));
    assert!(!real.contains("unknown") && !real.contains("stack entries"));
    assert!(
        real.contains("no fixed lookahead") && real.contains("tokens omitted"),
        "{real}"
    );
}

#[test]
fn lookahead_requires_accepting_exits_after_precedence_resolution() {
    // Under %left the only exit from the second 't' loop is pruned.
    let grammar = "S: A 'b' X 'x' | B 'b' Y 'y' | B 'b' 'z'; A:'p'; B:'p';
                   X: X 't' | 't'; Y: Y 't' | 't' | Y E 'y'; E: %prec 'y';";
    let dead = conflict_message(&format!("%left 'y'; {grammar}"));
    assert!(
        dead.contains("k <= 2") && dead.contains("expects 'z'"),
        "{dead}"
    );
    let live = conflict_message(&format!("%right 'y'; {grammar}"));
    assert!(live.contains("no fixed lookahead"), "{live}");
}

#[test]
fn multiple_conflicts_keep_details_and_individual_quick_fixes() {
    let source = include_str!("../../../../example/diagnostics/multiple.rustylr");
    let diagnostics = compile_and_get_diagnostics(source);
    assert_eq!(diagnostics.len(), 4);
    for (token, detail, severity) in [
        ('+', "2. Shift:", DiagnosticSeverity::WARNING),
        ('b', "expects 'x'", DiagnosticSeverity::HINT),
        ('d', "('a')^n", DiagnosticSeverity::INFORMATION),
        ('q', "64-token limit", DiagnosticSeverity::INFORMATION),
    ] {
        let d = diagnostics
            .iter()
            .find(|d| d.message.contains(&format!("conflict on '{token}'")))
            .unwrap();
        assert_eq!(d.severity, Some(severity));
        assert!(d.message.contains(detail), "{}", d.message);
        // The editor uses the file's optimization level (none). Only
        // lookahead reports cite a state, including unknown results.
        if let Some((prefix, _)) = d.message.split_once(" before compression") {
            let (_, index) = prefix.rsplit_once("state ").unwrap();
            assert!(d.message.contains(&format!("--analysis-state {index}`")));
        } else {
            assert_eq!(token, '+');
            assert!(!d.message.contains("--analysis-state"));
        }
        let directive = d.data.as_ref().unwrap()["rustylr_allow"].as_str().unwrap();
        let remaining =
            compile_and_get_diagnostics(&source.replace("%%", &format!("%% {directive}")));
        assert_eq!(remaining.len(), 3);
        assert!(remaining.iter().all(|other| other.data != d.data));
    }
}

#[test]
fn state_hints_require_a_successful_grammar_check() {
    // An unrelated denied ambiguity prevents inspection of the d conflict.
    let source = include_str!("../../../../example/diagnostics/multiple.rustylr")
        .replace("%optimize none;", "%optimize balanced; %deny ambiguity;");
    for (allow, inspectable) in [("", false), ("%allow shift_reduce_conflict('+');", true)] {
        let diagnostics =
            compile_and_get_diagnostics(&source.replace("%%", &format!("%% {allow}")));
        let d = diagnostics
            .iter()
            .find(|d| d.message.contains("conflict on 'd'"))
            .unwrap();
        assert_eq!(d.severity, Some(DiagnosticSeverity::INFORMATION));
        let (prefix, _) = d.message.split_once(" before compression").unwrap();
        let (_, index) = prefix.rsplit_once("state ").unwrap();
        assert_eq!(
            d.message.contains("--analysis-state"),
            inspectable,
            "{}",
            d.message
        );
        if inspectable {
            assert!(
                d.message.contains(&format!("--analysis-state {index}`")),
                "{}",
                d.message
            );
        }
    }
}

#[test]
fn eof_quick_fix_round_trips_without_hiding_other_conflicts() {
    let source = "%%\n%optimize none; %tokentype char; %start S;
        S: A | B | C 'q' | D 'q';
        A: 'a'; B: 'a'; C: 'c'; D: 'c';";
    let diagnostics = compile_and_get_diagnostics(source);
    assert_eq!(diagnostics.len(), 2);
    let eof = diagnostics
        .iter()
        .find(|d| d.message.contains("`eof`"))
        .unwrap();
    let directive = eof.data.as_ref().unwrap()["rustylr_allow"]
        .as_str()
        .unwrap();
    assert_eq!(directive, "%allow reduce_reduce_conflict($);");
    let remaining = compile_and_get_diagnostics(&source.replace("%%", &format!("%% {directive}")));
    assert_eq!(remaining.len(), 1);
    assert!(remaining[0].message.contains("conflict on 'q'"));
}

#[test]
fn later_ambiguity_displaces_a_bounded_example() {
    let source = include_str!("../../../../example/diagnostics/sampled.rustylr");
    let d = compile_and_get_diagnostics(source);
    assert_eq!(d.len(), 1);
    assert_eq!(d[0].severity, Some(DiagnosticSeverity::WARNING));
    let case = d[0].message.split_once("example (case 3)").unwrap().1;
    assert!(case.contains("`B`: `B('p')") && case.contains("`C`: `C('p')"));
    assert!(!d[0].message.contains("case 4"));
}

#[test]
fn complement_quick_fix_uses_grammar_syntax() {
    let source = include_str!("../../../../example/diagnostics/others.rustylr");
    let d = compile_and_get_diagnostics(source);
    assert_eq!(d.len(), 1);
    let fix = d[0].data.as_ref().unwrap()["rustylr_allow"]
        .as_str()
        .unwrap();
    assert_eq!(fix, "%allow reduce_reduce_conflict([^num]);");
    assert!(compile_and_get_diagnostics(&source.replace("%%", &format!("%% {fix}"))).is_empty());
}

#[test]
fn productive_tokens_after_shared_shifts() {
    let source = include_str!("../../../../example/diagnostics/pruned.rustylr");
    let d = compile_and_get_diagnostics(source);
    assert!(d[0].message.contains("k <= 3"));
    assert!(d[0].message.contains("expects 'z'"), "{}", d[0].message);
}

#[test]
fn unexamined_pairs_are_not_classified_as_bounded() {
    let mut source = "%%\n%optimize none; %tokentype char; %start S; S: ".to_string();
    for c in 'A'..='I' {
        if c != 'A' {
            source.push_str(" | ");
        }
        source.push_str(&format!("R{c} 't' '{c}'"));
    }
    source.push(';');
    for c in 'A'..='I' {
        source.push_str(&format!("R{c}: 'p';"));
    }
    let diags = compile_and_get_diagnostics(&source);
    assert_eq!(diags.len(), 1);
    assert_eq!(diags[0].severity, Some(DiagnosticSeverity::INFORMATION));
    assert!(
        diags[0]
            .message
            .contains("Some action pairs could not be checked")
    );
}

#[test]
fn retired_directive_warns_at_its_name_and_is_not_suggested() {
    use super::super::completion::{DIRECTIVES, keyword_documentation};
    let grammar = include_str!("../../../../example/diagnostics/context-priority.rustylr");
    let source = grammar.replace("%%", "%%\n%lalr;");
    let diagnostics = compile_and_get_diagnostics(&source);
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    let diagnostic = &diagnostics[0];
    assert_eq!(diagnostic.severity, Some(DiagnosticSeverity::WARNING));
    assert!(diagnostic.message.contains("no longer supported"));
    assert!(
        diagnostic
            .message
            .contains("automatically applies verified state merges")
    );
    assert_eq!(diagnostic.range.start, lsp_types::Position::new(1, 1));
    assert_eq!(diagnostic.range.end, lsp_types::Position::new(1, 5));
    assert!(!DIRECTIVES.contains(&"%lalr"));
    assert!(keyword_documentation("%lalr").is_none());
    assert!(compile_and_get_diagnostics(grammar).is_empty());
    let muted = source.replace("%%", "%%\n%allow deprecated_directive;");
    assert!(compile_and_get_diagnostics(&muted).is_empty());
    let repeated = source.replace("%%", "%%\n%lalr;");
    let warnings = compile_and_get_diagnostics(&repeated);
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    for (line, warning) in [1, 2].into_iter().zip(warnings) {
        assert_eq!(warning.severity, Some(DiagnosticSeverity::WARNING));
        assert_eq!(warning.range.start, lsp_types::Position::new(line, 1));
        assert_eq!(warning.range.end, lsp_types::Position::new(line, 5));
    }
}

#[test]
fn a_denied_conflict_does_not_hide_a_directive_warning() {
    let diagnostics = compile_and_get_diagnostics(
        "%%\n%lalr; %tokentype char; %start S; %deny conflicts; S: A | B; A: 'c'; B: 'c';",
    );
    assert_eq!(
        diagnostics
            .iter()
            .filter(|d| d.severity == Some(DiagnosticSeverity::WARNING)
                && d.message.contains("no longer supported"))
            .count(),
        1,
        "{diagnostics:?}"
    );
    assert!(
        diagnostics
            .iter()
            .any(|d| d.severity == Some(DiagnosticSeverity::ERROR)
                && d.message.contains("%deny conflicts")),
        "{diagnostics:?}"
    );
}

#[test]
fn same_reductions_in_different_contexts_have_independent_evidence() {
    let src = include_str!("../../../../example/diagnostics/contexts.rustylr");
    for mode in ["%deny conflicts;", ""] {
        let diagnostics = compile_and_get_diagnostics(&src.replace("%%", &format!("%% {mode}")));
        for term in ["'b'", "'c'"] {
            let matching: Vec<_> = diagnostics
                .iter()
                .filter(|d| d.message.contains(&format!("conflict on {term}")))
                .collect();
            assert!(!matching.is_empty());
            for d in matching {
                let bounded = term == "'b'";
                assert_eq!(d.message.contains("k <= 2"), bounded);
                assert_eq!(d.message.contains("ambiguous"), !bounded);
                let expected = if !mode.is_empty() {
                    DiagnosticSeverity::ERROR
                } else if bounded {
                    DiagnosticSeverity::HINT
                } else {
                    DiagnosticSeverity::WARNING
                };
                assert_eq!(d.severity, Some(expected));
            }
        }
    }
}

#[test]
fn suppressing_one_token_does_not_hide_its_siblings() {
    let src = include_str!("../../../../example/diagnostics/targets.rustylr");
    let d = compile_and_get_diagnostics(src);
    assert_eq!(d.len(), 1);
    let fix = d[0].data.as_ref().unwrap()["rustylr_allow"]
        .as_str()
        .unwrap();
    assert_eq!(fix, "%allow reduce_reduce_conflict('c');");
    let remaining = compile_and_get_diagnostics(&src.replace("%%", &format!("%% {fix}")));
    assert_eq!(remaining.len(), 1);
    assert_eq!(remaining[0].severity, Some(DiagnosticSeverity::HINT));
    assert!(remaining[0].message.contains("k <= 2"));
    for (target, grammar) in [
        ("'b'", src.to_string()),
        ("$", src.replace("A 'b' 'x' | B 'b' 'y'", "A | B")),
    ] {
        let filtered = grammar.replace(
            "%%",
            &format!("%% %allow reduce_reduce_conflict({target});"),
        );
        let remaining = compile_and_get_diagnostics(&filtered);
        assert_eq!(remaining.len(), 1);
        assert_eq!(remaining[0].severity, Some(DiagnosticSeverity::WARNING));
        assert!(remaining[0].message.contains("conflict on 'c'"));
        assert!(!remaining[0].message.contains("k <="));
        assert!(
            compile_and_get_diagnostics(
                &filtered.replace("%%", "%% %allow reduce_reduce_conflict;")
            )
            .is_empty()
        );
    }
}

#[test]
fn a_shared_nonterminal_needs_a_common_terminal_expansion() {
    let src = include_str!("../../../../example/diagnostics/precedence.rustylr");
    let original = "%precedence 'z';\n%precedence 'x' 'y';";
    assert!(src.contains(original));
    for (order, expected) in [
        (original, DiagnosticSeverity::HINT),
        (
            "%precedence 'x' 'y';\n%precedence 'z';",
            DiagnosticSeverity::WARNING,
        ),
    ] {
        let source = src.replace(original, order);
        let d = compile_and_get_diagnostics(&source);
        let conflict = d
            .iter()
            .find(|d| d.message.contains("Reduce/Reduce conflict on 'b'"))
            .unwrap();
        assert_eq!(conflict.severity, Some(expected), "{}", conflict.message);
        assert_eq!(
            conflict.message.contains("k <= 3"),
            expected == DiagnosticSeverity::HINT
        );
    }
}

#[test]
fn three_way_conflict_compares_actions_without_claiming_multiple_winners() {
    let src = include_str!("../../../../example/diagnostics/three.rustylr");
    let d = compile_and_get_diagnostics(src);
    assert_eq!(d.len(), 1);
    let message = &d[0].message;
    assert!(message.contains("1. Reduce to `A`\n2. Reduce to `B`\n3. Reduce to `C`"));
    let last_pair = message.split_once("example (case 3)").unwrap().1;
    assert!(last_pair.contains("`B`: `S(B(") && last_pair.contains("`C`: `S(C("));
    assert!(!message.contains("Parse order:"));
    assert!(message.contains("Another branch may succeed"));
    assert!(!message.contains("chosen"));
}

#[test]
fn deny_preserves_suppression_and_raises_severity() {
    let src = "%%\n%deny ambiguity; %tokentype char; %start E; E: E '+' E | 'n';";
    let ds = compile_and_get_diagnostics(src);
    let d = ds
        .iter()
        .find(|d| d.message.contains("grammar is ambiguous"))
        .unwrap();
    assert_eq!(d.severity, Some(DiagnosticSeverity::ERROR));
    assert!(d.message.contains("Parse order"));
    assert!(d.data.is_some());
    let allowed = src.replace("%%", "%% %allow shift_reduce_conflict('+');");
    assert!(compile_and_get_diagnostics(&allowed).is_empty());
}

#[test]
fn counted_diagnostics_and_formatting() {
    let src = "%%\n%tokentype char; %start S;\nS: 'x'{8} | 'y'{2,4}? | 'z' {{ 8 }};";
    let ds = compile_and_get_diagnostics(src);
    let warning = ds.iter().find(|d| d.message.contains("{{ 8 }}")).unwrap();
    assert_eq!(warning.severity, Some(DiagnosticSeverity::WARNING));
    assert_eq!(
        &src[position_to_offset(src, warning.range.start)
            ..position_to_offset(src, warning.range.end)],
        "{8}"
    );
    let formatted = apply_edits(src, formatting(src));
    assert!(
        formatted.contains("'y'{2,4}?") && formatted.contains("'z' {{ 8 }}"),
        "{formatted}"
    );
    let bad = src.replace("{8}", "{9,3}");
    assert!(
        compile_and_get_diagnostics(&bad)
            .iter()
            .any(|d| d.message.contains("lower repetition bound"))
    );
}

#[test]
fn repetition_fixes_preserve_trivia_and_parse_as_the_selected_interpretation() {
    use super::super::grammar::parse_args;
    use lsp_types::{CodeActionKind, CodeActionOrCommand, Uri};
    use rusty_lr_parser::PatternArgs;

    let uri: Uri = "file:///counted.rustylr".parse().unwrap();
    for (group, explicit, count) in [
        ("{ 8 }", "{ 8,8 }", 8),
        ("{0}", "{0,0}", 0),
        ("{256}", "{256,256}", 256),
        (
            "{ /* 2 /* 99 */ 😀 */ 0_8 // 42 }\r\n  }",
            "{ /* 2 /* 99 */ 😀 */ 0_8,0_8 // 42 }\r\n  }",
            8,
        ),
    ] {
        let src = format!(
            "%%\r\n%tokentype char; %start A; %start Digit;\r\nDigit: '0';\r\nA: Digit /* 한😀 */ {group};"
        );
        let diagnostics = compile_and_get_diagnostics(&src);
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
        let actions = super::code_actions(&src, uri.clone(), None, diagnostics.clone());
        assert_eq!(actions.len(), 3, "{actions:?}");
        for action in actions {
            let CodeActionOrCommand::CodeAction(action) = action else {
                panic!()
            };
            assert_eq!(action.kind, Some(CodeActionKind::QUICKFIX));
            assert_eq!(action.diagnostics.as_ref(), Some(&diagnostics));
            assert_eq!(
                action.is_preferred,
                Some(action.title.starts_with("Insert"))
            );
            let edits = action.edit.unwrap().changes.unwrap().remove(&uri).unwrap();
            let fixed = apply_edits(&src, edits);
            let remaining = compile_and_get_diagnostics(&fixed);
            assert!(remaining.is_empty(), "{fixed}: {remaining:?}");
            let args = parse_args(&fixed).unwrap();
            let rule = &args.rules[1].rule_lines[0];
            if action.title.contains("numeric reduce action") {
                assert_eq!(fixed, src.replace(group, &format!("{{{group}}}")));
                assert!(matches!(rule.tokens[0].1, PatternArgs::Ident(_)));
                assert!(rule.reduce_action.is_some());
            } else {
                let PatternArgs::Counted { bounds, .. } = rule.tokens[0].1 else {
                    panic!()
                };
                assert_eq!(bounds.inclusive(), (count, count));
                assert!(rule.reduce_action.is_none());
                if action.title.contains("fixed repetition") {
                    assert_eq!(fixed, src.replace(group, explicit));
                    assert!(!bounds.is_single_literal());
                } else {
                    assert_eq!(
                        fixed,
                        src.replace("%%", "%%\r\n%allow ambiguous_repetition(A);")
                    );
                    assert!(bounds.is_single_literal());
                }
            }
        }
    }
}

#[test]
fn repetition_fixes_are_per_occurrence_and_allow_is_per_nonterminal() {
    use lsp_types::{CodeActionOrCommand, Uri};
    let uri: Uri = "file:///counted.rustylr".parse().unwrap();
    let src = "%%\n%tokentype char; %start S;\nS: 'a'{8} | 'b'{8} | 'c'{8,8} | 'd' {{8}};";
    let mut warnings = compile_and_get_diagnostics(src);
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    warnings.push(warnings[0].clone());
    let actions = super::code_actions(src, uri.clone(), None, warnings);
    assert_eq!(actions.len(), 5);
    let mut results = Vec::new();
    let mut titles = std::collections::HashSet::new();
    for action in actions {
        let CodeActionOrCommand::CodeAction(action) = action else {
            panic!()
        };
        assert!(titles.insert(action.title.clone()));
        let edits = action.edit.unwrap().changes.unwrap().remove(&uri).unwrap();
        let fixed = apply_edits(src, edits);
        if action.title.starts_with("Insert") {
            assert!(compile_and_get_diagnostics(&fixed).is_empty());
        } else {
            assert_eq!(compile_and_get_diagnostics(&fixed).len(), 1, "{fixed}");
            results.push(fixed);
        }
    }
    for symbol in ["'a'", "'b'"] {
        for replacement in ["{{8}}", "{8,8}"] {
            assert!(results.contains(
                &src.replace(&format!("{symbol}{{8}}"), &format!("{symbol}{replacement}"))
            ));
        }
    }
}

#[test]
fn invalid_bounds_and_other_numeric_blocks_have_no_repetition_fixes() {
    let uri: lsp_types::Uri = "file:///counted.rustylr".parse().unwrap();
    for alternative in [
        "'a'{257}",
        "'a'{9,3}",
        "'a'{1,}",
        "'a'{8,8}",
        "'a'{8}?",
        "'a'{8} 'b'",
        "'a' {{8}}",
        "'a' {8u8}",
        "'a' {8 + 1}",
        "{8}",
    ] {
        let src = format!("%%\n%tokentype char; %start A;\nA: {alternative};");
        let diagnostics = compile_and_get_diagnostics(&src);
        let actions = super::code_actions(&src, uri.clone(), None, diagnostics);
        assert!(actions.is_empty(), "{src}: {actions:?}");
    }
}

fn renamed(text: &str, needle: &str, new: &str) -> String {
    let source = super::super::Source::new(text);
    let pos = source.position(text.find(needle).unwrap());
    let edits = super::super::rename::edits(&source, pos, new).unwrap();
    apply_edits(text, edits)
}

#[test]
fn rename_preserves_rust_bindings_and_only_expands_grammar_substitutions() {
    let text = r#"macro_rules! old { ($old:ident) => {} }
%%
%tokentype Token;
%token old Token::old(n);
%token other Wrapper($old);
%start Root;
%left old;
%allow old(old);
%allow unused_terminals([old-other]);
Root(i32): old %prec old {
    let $old = old else { unreachable!() };
    log!("{old}", @old, $1, @1, "$old"); // $old
    n
} | old=other x=old %prec old { old + x }
  | (old other | other old) [old-other]-other {{ 0 }};
"#;
    let expected = r#"macro_rules! old { ($old:ident) => {} }
%%
%tokentype Token;
%token num Token::old(n);
%token other Wrapper($num);
%start Root;
%left num;
%allow old(num);
%allow unused_terminals([num-other]);
Root(i32): old=num %prec num {
    let $num = old else { unreachable!() };
    log!("{old}", @old, $1, @1, "$old"); // $old
    n
} | old=other x=num %prec old { old + x }
  | (num other | other num) [num-other]-other {{ 0 }};
"#;
    for needle in ["old Token", "old = old", "old-other"] {
        assert_eq!(renamed(text, needle, "num"), expected);
    }
}

#[test]
fn rename_tracks_start_merge_types_and_whole_implicit_patterns() {
    let text = r#"%%
%tokentype char;
%start Expr;
%error Vec<$Expr>;
%merge Expr { let _: $Expr = left; left };
%allow ambiguous_repetition(Expr);
Expr(char): 'a' | (Expr)! 'x' { let _ = @Expr; $2 };
List(Vec<$Expr, $allocator>): $sep(Expr, ',') { Expr }
    | (Expr)+ { Expr } | xs=Expr{2,3} { xs } | [',']! Expr*;
"#;
    let expected = r#"%%
%tokentype char;
%start Atom;
%error Vec<$Atom>;
%merge Atom { let _: $Atom = left; left };
%allow ambiguous_repetition(Atom);
Atom(char): 'a' | Expr=(Atom)! 'x' { let _ = @Expr; $2 };
List(Vec<$Atom, $allocator>): Expr=$sep(Atom, ',') { Expr }
    | Expr=(Atom)+ { Expr } | xs=Atom{2,3} { xs } | [',']! Atom*;
"#;
    for needle in ["Expr;", "Expr>", "Expr {", "Expr,", "Expr(char)"] {
        assert_eq!(renamed(text, needle, "Atom"), expected);
    }
    let text = "%% %tokentype char; %start S; %precedence unary; S: '-' %prec unary;";
    assert_eq!(renamed(text, "unary;", "neg"), text.replace("unary", "neg"));
}

#[test]
fn rename_refuses_capture_reserved_names_and_partial_or_ambiguous_input() {
    use super::super::{Source, rename::edits};
    let text = "%% %tokentype T; %start S; %token x X; %left x; %precedence unary; S: y=x %prec x { ($free, y) } | missing;";
    let source = Source::new(text);
    let pos = source.position(text.find("x X").unwrap());
    for name in [
        "",
        "_",
        "a b",
        "x ",
        "X/* */",
        "9",
        "x::y",
        "fn",
        "gen",
        "r#struct",
        "error",
        "eof",
        "Augmented",
        "tokentype",
        "allocator",
        "location",
        "errortype",
        "moduleprefix",
        "__token0",
        "S",
        "unary",
        "missing",
        "free",
        "y",
    ] {
        assert!(edits(&source, pos, name).is_err(), "{name}");
    }
    assert!(edits(&source, pos, "x").unwrap().is_empty());
    for needle in ["y=x", "y)", "free", "missing", "X;", "token", " x X"] {
        assert!(edits(&source, source.position(text.find(needle).unwrap()), "new").is_err());
    }
    for suffix in [
        " %right x;",
        " %token x Y;",
        " x: x;",
        " %token oops;",
        " S: (",
    ] {
        assert!(edits(&Source::new(format!("{text}{suffix}")), pos, "new").is_err());
    }
}

#[test]
fn rename_keeps_local_precedence_and_rejects_rounded_positions() {
    use super::super::{Source, rename::edits};
    let text = "%% %tokentype T; %start S; %token 𐐀 X; %token z Z; %left z; S: 𐐀 y=z %prec y;";
    let source = Source::new(text);
    let pos = source.position(text.find('𐐀').unwrap());
    assert!(edits(&source, pos, "y").is_err());
    assert!(
        edits(
            &source,
            source.position(text.rfind('y').unwrap()),
            "replacement"
        )
        .is_err()
    );
    let mut interior = pos;
    interior.character += 1;
    assert!(edits(&source, interior, "replacement").is_err());
    assert_eq!(renamed(text, "𐐀 X", "word"), text.replace('𐐀', "word"));
}

#[test]
fn list_fix_only_replaces_the_declared_type_on_standalone_starts() {
    use lsp_types::{CodeActionOrCommand, Uri};
    let uri: Uri = "file:///word.rustylr".parse().unwrap();
    let src = "/* %% */\r\n%%\r\n%tokentype char; %start Word;\r\n/*한😀*/ Word( /* list */ Vec < char > /* end */ ): ['a'-'z']+;";
    let diagnostics = compile_and_get_diagnostics(src);
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    let warning = &diagnostics[0];
    assert!(warning.message.contains("Vec<char, $allocator>"));
    let actions = super::code_actions(src, uri.clone(), None, diagnostics.clone());
    assert_eq!(actions.len(), 2, "{actions:?}");
    for action in actions {
        let CodeActionOrCommand::CodeAction(action) = action else {
            panic!()
        };
        let edits = action.edit.unwrap().changes.unwrap().remove(&uri).unwrap();
        let fixed = apply_edits(src, edits);
        assert!(compile_and_get_diagnostics(&fixed).is_empty(), "{fixed}");
        if action.is_preferred == Some(true) {
            assert_eq!(fixed, src.replace("Vec < char >", "_"));
        } else {
            assert!(fixed.contains("%allow list_allocator(Word);\r\n"));
        }
    }
    for unsafe_src in [
        src.replace("< char", "< /* keep */ char"),
        src.replace("< char", "<\r\n char"),
        format!("use custom::Vec;\r\n{src}"),
        format!("{src}\r\nOther($Word): Word;"),
        format!("{src}\r\nOther(usize): 'a' {{ std::mem::size_of::<$Word>() }};"),
        format!("{src}\r\nIncomplete("),
    ] {
        let ds = compile_and_get_diagnostics(&unsafe_src);
        let actions = super::code_actions(&unsafe_src, uri.clone(), None, ds);
        assert!(
            actions.iter().all(
                |a| matches!(a, CodeActionOrCommand::CodeAction(c) if c.title.starts_with("Insert"))
            ),
            "{unsafe_src}: {actions:?}"
        );
    }
}

#[test]
fn grammar_warnings_have_precise_ranges_and_scoped_suppressions() {
    use lsp_types::{CodeActionOrCommand, Uri};
    for (code, body, marked, target) in [
        ("empty_alternative", "S: 'a' | | 'b';", "| |", "S"),
        (
            "valueless_reference",
            "S(char): A 'b' { $1 }; A:'a';",
            "$1",
            "S",
        ),
        (
            "empty_terminal_set",
            r"S: [^'\0'-'\u{10ffff}'];",
            r"[^'\0'-'\u{10ffff}']",
            "S",
        ),
        ("mixed_case_range", "S: ['A'-'z'];", "'A'-'z'", "S"),
        (
            "overlapping_set_items",
            "S: ['a'-'f' 'c'-'m'];",
            "'c'-'m'",
            "S",
        ),
        (
            "ambiguous_binding",
            "S((char,char)): T T { (T,$2) }; T(char): ['a'-'b'];",
            "T",
            "S",
        ),
        (
            "unused_binding",
            "S((char,char)): l=T r=T { (l,l) }; T(char): ['a'-'b'];",
            "r",
            "S",
        ),
        (
            "unused_conflict_allow",
            "%allow shift_reduce_conflict('+'); S: 'n' '+' 'n';",
            "'+'",
            "shift_reduce_conflict",
        ),
        (
            "unused_associativity",
            "%allow shift_reduce_conflict_resolved; %left '+'; %right Neg; S: S '+' S | '-' S %prec Neg | 'n';",
            "right",
            "Neg",
        ),
        (
            "unused_precedence_symbol",
            "%allow shift_reduce_conflict_resolved; %left '+' '-'; S: S '+' S | '-' 'n' | 'n';",
            "'-'",
            "'-'",
        ),
        (
            "unused_prec_override",
            "%allow shift_reduce_conflict_resolved; %left '+'; S: S '+' S | 'n' %prec '+';",
            "'+'",
            "S",
        ),
        (
            "nullable_list_item",
            "S: $sep(Item, ',', +); Item: 'a'?;",
            "Item",
            "S",
        ),
        (
            "unused_precedence",
            "%left '+'; S: 'a' '+' 'a';",
            "left",
            "'+'",
        ),
    ] {
        let src = format!("%%\r\n%tokentype char; %start S;\r\n/*🦀*/ {body}");
        let diagnostics = compile_and_get_diagnostics(&src);
        let [warning] = diagnostics.as_slice() else {
            panic!("{diagnostics:?}")
        };
        assert_eq!(warning.severity, Some(DiagnosticSeverity::WARNING));
        assert_eq!(
            warning.code,
            Some(lsp_types::NumberOrString::String(code.into()))
        );
        let start = position_to_offset(&src, warning.range.start);
        let end = position_to_offset(&src, warning.range.end);
        assert_eq!(&src[start..end], marked);
        if code == "unused_prec_override" {
            assert_eq!(start, src.rfind(marked).unwrap());
        }
        let uri: Uri = "file:///test.rustylr".parse().unwrap();
        let actions = super::code_actions(&src, uri.clone(), None, diagnostics);
        let [CodeActionOrCommand::CodeAction(action)] = actions.as_slice() else {
            panic!("{actions:?}")
        };
        let edits = action
            .edit
            .clone()
            .unwrap()
            .changes
            .unwrap()
            .remove(&uri)
            .unwrap();
        let fixed = apply_edits(&src, edits);
        assert_eq!(
            fixed,
            src.replace("%%", &format!("%%\r\n%allow {code}({target});"))
        );
        assert!(compile_and_get_diagnostics(&fixed).is_empty());
    }
}

#[test]
fn grammar_warnings_link_the_exact_declarations_and_conflicting_items() {
    use super::super::{diagnostics::compile_and_get_diagnostics_in, position::Source};
    use lsp_types::Uri;
    let uri: Uri = "file:///related.rustylr".parse().unwrap();
    for (body, primary, other) in [
        ("S(char): A 'b' { $1 }; A:'a';", "$1", vec![("A:", 1)]),
        ("S: ['a'-'f' 'c'-'m'];", "'c'-'m'", vec![("'a'-'f'", 7)]),
        (
            "S((char,char)): T T { (T,$2) }; T(char): ['a'-'b'];",
            "T,$2",
            vec![("T T", 1), ("T {", 1)],
        ),
        (
            "S: T T { let _=@T; }; T: ['a'-'b'];",
            "T;",
            vec![("T T", 1), ("T {", 1)],
        ),
    ] {
        let src = format!("%%\r\n%tokentype char; %start S;\r\n/*🦀*/ {body}");
        let source = Source::document(uri.clone(), src.clone());
        let diagnostics = compile_and_get_diagnostics_in(&source);
        let [warning] = diagnostics.as_slice() else {
            panic!("{diagnostics:?}")
        };
        let offset = src.find(primary).unwrap();
        let len = if primary.starts_with('T') {
            1
        } else {
            primary.len()
        };
        assert_eq!(warning.range, source.range(offset..offset + len), "{body}");
        let related = warning.related_information.as_ref().unwrap();
        assert_eq!(related.len(), other.len());
        for (note, (pattern, width)) in related.iter().zip(other) {
            let start = src.find(pattern).unwrap();
            assert_eq!(
                note.location,
                lsp_types::Location::new(uri.clone(), source.range(start..start + width)),
                "{body}"
            );
        }
    }
}

#[test]
fn binding_shadow_links_each_rebinding_and_offers_one_scoped_fix() {
    use super::super::{diagnostics::compile_and_get_diagnostics_in, position::Source};
    use lsp_types::{CodeActionOrCommand, Uri};
    let uri: Uri = "file:///pair.rustylr".parse().unwrap();
    let src = "%%\r\n%tokentype char; %start S;\r\nS: /*🦀*/ x='a' x='b' x='c';";
    let source = Source::document(uri.clone(), src.to_string());
    let warnings = compile_and_get_diagnostics_in(&source);
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    let ranges: Vec<_> = src
        .match_indices("x=")
        .map(|(i, _)| source.range(i..i + 1))
        .collect();
    for (warning, pair) in warnings.iter().zip(ranges.windows(2)) {
        assert_eq!(warning.severity, Some(DiagnosticSeverity::WARNING));
        assert_eq!(
            warning.code,
            Some(lsp_types::NumberOrString::String("binding_shadow".into()))
        );
        assert_eq!(warning.range, pair[1]);
        let related = warning.related_information.as_ref().unwrap();
        assert_eq!(related.len(), 1);
        assert_eq!(
            related[0].location,
            lsp_types::Location::new(uri.clone(), pair[0])
        );
    }
    let actions = super::code_actions(src, uri.clone(), None, warnings);
    assert_eq!(actions.len(), 1);
    let CodeActionOrCommand::CodeAction(action) = actions.into_iter().next().unwrap() else {
        panic!()
    };
    let edits = action.edit.unwrap().changes.unwrap().remove(&uri).unwrap();
    let fixed = apply_edits(src, edits);
    assert_eq!(fixed, src.replace("%%", "%%\r\n%allow binding_shadow(S);"));
    assert!(compile_and_get_diagnostics(&fixed).is_empty());
}
