use super::code_action::code_actions;
use super::completion_trigger_characters;
use super::goto_definition::find_definition;
use super::inlay_hint::inlay_hints;
use super::position::{offset_to_position, position_to_offset, range_to_lsp_range};
use super::references::find_references;
use super::semantic_tokens::semantic_tokens;
use lsp_types::{
    CodeActionOrCommand, Diagnostic, DiagnosticSeverity, InlayHintLabel, InlayHintTooltip,
    Position, Range,
};
use serde_json::json;

mod allow;
mod completion;
mod hover;
mod lifecycle;
mod navigation_and_format;
mod positions;

#[test]
fn position_utf8_utf16_roundtrip_and_completion_triggers() {
    let content = "hello\nworld\n안녕 하세요\n😀 hello";
    for (offset, expected_line, expected_char) in [
        (0, 0, 0),
        (6, 1, 0),
        (12, 2, 0),
        (15, 2, 1),
        (29, 3, 0),
        (33, 3, 2),
    ] {
        let pos = offset_to_position(content, offset);
        assert_eq!((pos.line, pos.character), (expected_line, expected_char));
        assert_eq!(position_to_offset(content, pos), offset);
    }

    let triggers = completion_trigger_characters();
    assert!(triggers.contains(&" ".to_string()));
    assert!(triggers.contains(&"(".to_string()));
}

#[test]
fn semantic_tokens_cover_directives_symbols_bindings_and_vars() {
    let grammar = r#"
#[derive(Debug, Clone)]
pub enum Token {
    Num(i32),
    Plus,
    Comma,
}

%%

%tokentype Token;
%start List;

%left plus minus;
%allow reduce_reduce_conflict($);

%token num Token::Num(_);
%token plus Token::Plus;
%token comma Token::Comma;

E(i32) : left=E plus num { $1 + $3 }
       | data=error { let _ = @data; 0 }
       | num %prec minus { 0 }
       ;
List(Vec<i32>) : $sep(E, comma, +) { E };
"#;
    let decoded = positions::decode(grammar);

    for kw in ["%tokentype", "%start", "%token", "%left", "%prec"] {
        assert!(decoded.contains(&(kw.to_string(), 2)));
    }
    for term in ["num", "plus", "comma", "minus", "error", "$"] {
        assert!(decoded.contains(&(term.to_string(), 0)));
    }
    for nt in ["E", "List"] {
        assert!(decoded.contains(&(nt.to_string(), 1)));
    }
    for binding in ["left", "data"] {
        assert!(decoded.contains(&(binding.to_string(), 3)));
    }
    for var in ["$1", "$3", "$sep"] {
        assert!(decoded.contains(&(var.to_string(), 4)));
    }
}

#[test]
fn code_actions_create_and_deduplicate_allow_quick_fixes() {
    let uri: lsp_types::Uri = "file:///test.rustylr".parse().unwrap();
    let make_diag = |allow: &str| Diagnostic {
        range: Range::default(),
        severity: Some(DiagnosticSeverity::WARNING),
        code: None,
        code_description: None,
        source: Some("rusty_lr".to_string()),
        message: "unused".to_string(),
        related_information: None,
        tags: None,
        data: Some(json!({ "rustylr_allow": allow })),
    };

    let actions = code_actions(
        "mod x {}\n%%\n%start E;\n",
        uri.clone(),
        None,
        vec![make_diag("%allow unused_terminals(num);")],
    );
    assert_eq!(actions.len(), 1);
    let CodeActionOrCommand::CodeAction(action) = &actions[0] else {
        panic!("expected code action");
    };
    assert_eq!(action.title, "Insert `%allow unused_terminals(num);`");
    let text_edit = action
        .edit
        .as_ref()
        .unwrap()
        .changes
        .as_ref()
        .unwrap()
        .values()
        .next()
        .unwrap()
        .first()
        .unwrap();
    assert_eq!(text_edit.range.start, Position::new(2, 0));
    assert_eq!(text_edit.new_text, "%allow unused_terminals(num);\n");

    let dup_diag = make_diag("%allow nonterm_unreachable(E);");
    assert_eq!(
        code_actions(
            "%%\n%start E;\n",
            uri,
            None,
            vec![dup_diag.clone(), dup_diag]
        )
        .len(),
        1
    );
}

#[test]
fn inlay_hints_cover_top_level_patterns_and_reduce_action_tooltips() {
    let grammar = r#"
#[derive(Debug, Clone)]
pub enum Token {
    Num(i32),
    Plus,
    Comma,
}

%%

%tokentype Token;
%start List;

%token num Token::Num(_);
%token plus Token::Plus;
%token comma Token::Comma;

E(i32) : left=E plus num {{ 0 }}
       | num {{ 0 }}
       ;
List(Vec<i32>) : $sep(E, comma, +) { E };
"#;
    let hints = inlay_hints(
        grammar,
        Range::new(Position::new(0, 0), Position::new(100, 0)),
    );
    let labels: Vec<_> = hints
        .iter()
        .map(|h| match &h.label {
            InlayHintLabel::String(s) => s.as_str(),
            InlayHintLabel::LabelParts(_) => "",
        })
        .collect();
    assert!(labels.contains(&": i32"));
    assert!(labels.contains(&": Token"));
    assert!(labels.contains(&": Vec<i32, A>"));

    let reduce_hints: Vec<_> = hints
        .iter()
        .filter(|h| matches!(&h.label, InlayHintLabel::String(l) if l == "ReduceAction"))
        .collect();
    assert!(!reduce_hints.is_empty());
    for h in reduce_hints {
        let Some(InlayHintTooltip::MarkupContent(markup)) = &h.tooltip else {
            panic!("expected MarkupContent tooltip");
        };
        assert!(
            markup
                .value
                .contains("Discarding a value still preserves rejection")
        );
        assert!(markup.value.contains("#reduceaction-optional"));
    }

    // Nested $sep children must not receive separate inlay hints.
    let sep_start = grammar.find("List(Vec<i32>)").unwrap();
    let sep_end = grammar[sep_start..].find(';').unwrap() + sep_start;
    let sep_hints = inlay_hints(
        grammar,
        Range::new(
            offset_to_position(grammar, sep_start),
            offset_to_position(grammar, sep_end),
        ),
    );
    let sep_labels: Vec<_> = sep_hints
        .iter()
        .map(|h| match &h.label {
            InlayHintLabel::String(s) => s.as_str(),
            InlayHintLabel::LabelParts(_) => "",
        })
        .collect();
    assert_eq!(sep_labels, vec![": Vec<i32, A>", "ReduceAction"]);
}

#[test]
fn grammar_navigation_covers_nested_patterns_and_respects_scope() {
    let content = r#"
%%
%tokentype char;
%start E;
%token a 'a';
%token z 'z';
%left a;
E : (a+ | a* | a? | a!) $sep(a, z, +) [a-z] [a z]-z %prec a;
"#;
    for name in ["a", "z"] {
        let decl = content.find(&format!("%token {name}")).unwrap() + 7;
        let expected = range_to_lsp_range(content, decl..decl + name.len());
        let offsets: Vec<_> = content
            .match_indices(name)
            .filter(|(offset, _)| {
                let prev = content[..*offset].chars().next_back();
                let next = content[*offset + name.len()..].chars().next();
                !prev.is_some_and(|c| c.is_alphanumeric() || c == '\'')
                    && !next.is_some_and(|c| c.is_alphanumeric() || c == '\'')
            })
            .map(|(offset, _)| offset)
            .collect();
        let expected_refs: Vec<_> = offsets
            .iter()
            .map(|&o| range_to_lsp_range(content, o..o + name.len()))
            .collect();
        for offset in offsets {
            let pos = offset_to_position(content, offset);
            assert_eq!(find_definition(content, pos), Some(expected));
            let mut actual = find_references(content, pos).unwrap();
            actual.sort_by_key(|r| (r.start.line, r.start.character));
            assert_eq!(actual, expected_refs);
        }
    }

    let scoped = "\n%%\n%tokentype char;\n%start E;\n%token a 'a';\n%allow a;\nE : a=a { a };\n";
    let decl = scoped.find("%token a").unwrap() + 7;
    let expected = range_to_lsp_range(scoped, decl..decl + 1);
    for offset in [
        scoped.find("%allow a").unwrap() + 7,
        scoped.find("a=a").unwrap(),
    ] {
        let pos = offset_to_position(scoped, offset);
        assert_eq!(find_definition(scoped, pos), Some(expected));
        assert_eq!(find_references(scoped, pos), None);
    }
    let usage = scoped.find("a=a").unwrap() + 2;
    assert_eq!(
        find_references(scoped, offset_to_position(scoped, usage)),
        Some(vec![expected, range_to_lsp_range(scoped, usage..usage + 1)])
    );
    for offset in [usage + 1, scoped.find("{ a }").unwrap() + 2] {
        let pos = offset_to_position(scoped, offset);
        assert_eq!(find_definition(scoped, pos), None);
        assert_eq!(find_references(scoped, pos), None);
    }

    for invalid in ["", "%% E : (", "%% %start E; E : missing;"] {
        let pos = offset_to_position(invalid, invalid.find("missing").unwrap_or(0));
        assert_eq!(find_definition(invalid, pos), None);
        assert_eq!(find_references(invalid, pos), None);
    }
}

#[test]
fn recursive_merge_note_targets_the_declaration_and_offers_a_scoped_fix() {
    let src = "%%\n%tokentype char; %start E; %allow shift_reduce_conflict('+');\n%merge E;\nE: E '+' E | 'n';";
    let ds = super::diagnostics::compile_and_get_diagnostics(src);
    assert_eq!(ds.len(), 1);
    let note = &ds[0];
    assert_eq!(note.severity, Some(DiagnosticSeverity::INFORMATION));
    assert_eq!(
        note.range,
        Range::new(Position::new(2, 7), Position::new(2, 8))
    );
    assert!(note.message.contains("parse()"));
    let fix = "%allow recursive_merge(E);";
    assert_eq!(note.data, Some(json!({ "rustylr_allow": fix })));
    let fixed = src.replace("%%", &format!("%%\n{fix}"));
    assert!(super::diagnostics::compile_and_get_diagnostics(&fixed).is_empty());
}

#[test]
fn merge_editor_support_uses_the_grammar_action_span() {
    let src = "%%\n%tokentype char;\n%start E;\n%merge E { lhs + rhs };\nE(i32): 'e' {{0}};";
    let hints = inlay_hints(src, range_to_lsp_range(src, 0..src.len()));
    assert!(
        hints
            .iter()
            .any(|h| matches!(&h.label,InlayHintLabel::String(s) if s=="MergeAction"))
    );
    assert_eq!(
        semantic_tokens(src)
            .unwrap()
            .data
            .iter()
            .filter(|t| t.token_type == 3)
            .count(),
        2
    );
    let bad = src.replace("%merge E", "%merge Missing");
    let ds = super::diagnostics::compile_and_get_diagnostics(&bad);
    assert!(
        ds.iter()
            .any(|d| d.message.contains("defined nonterminal") && d.range.start.line == 3)
    );
}

#[test]
fn allocator_in_list_type_hints() {
    let grammar = r#"
%%
%tokentype char;
%start S;
S(usize): allocator='x'+ { allocator.len() };
"#;
    // Both the declaration and its use are semantic value bindings.
    let tokens = semantic_tokens(grammar).unwrap();
    assert_eq!(tokens.data.iter().filter(|t| t.token_type == 3).count(), 2);
    let hints = inlay_hints(
        grammar,
        Range::new(Position::new(0, 0), Position::new(100, 0)),
    );
    assert!(
        hints
            .iter()
            .any(|h| matches!(&h.label,InlayHintLabel::String(s) if s==": Vec<char, A>")),
        "{hints:?}"
    );
}

#[test]
fn allocator_dependent_token_type_reports_the_directive() {
    let source = "%%\n%tokentype Token<$allocator>;\n%start S; %token x Token::X; S: x;";
    let diagnostics = super::diagnostics::compile_and_get_diagnostics(source);
    assert_eq!(diagnostics.len(), 1);
    let error = &diagnostics[0];
    assert_eq!(error.severity, Some(DiagnosticSeverity::ERROR));
    assert!(error.message.contains("%tokentype") && error.message.contains("$allocator"));
    assert_eq!(
        error.range,
        Range::new(Position::new(1, 1), Position::new(1, 10))
    );
}

#[test]
fn counted_bounds_are_not_rust_actions() {
    let grammar =
        "%%\n%tokentype char; %start S;\nS(usize): xs='x'{2,4}? { xs.len() } | 'y' {{ 8 }};";
    let numbers: Vec<_> = positions::decode(grammar)
        .into_iter()
        .filter(|(_, kind)| *kind == 6)
        .map(|(s, _)| s)
        .collect();
    assert_eq!(numbers, ["2", "4"]);
    let hints = inlay_hints(
        grammar,
        Range::new(Position::default(), Position::new(4, 0)),
    );
    assert!(hints.iter().any(
        |h| matches!(&h.label,InlayHintLabel::String(s) if s==": Vec<char, A>")
            && h.position == offset_to_position(grammar, grammar.find('?').unwrap() + 1)
    ));
    assert_eq!(
        hints
            .iter()
            .filter(|h| matches!(&h.label,InlayHintLabel::String(s) if s=="ReduceAction"))
            .count(),
        2
    );
}

#[test]
fn numeric_action_warning_points_to_the_ambiguous_group() {
    let src = "%%\n%tokentype char; %start S; S: 'a' { 8 } | 'b'{8,8} | 'c'{8} 'd';";
    let diagnostics = super::diagnostics::compile_and_get_diagnostics(src);
    let warnings: Vec<_> = diagnostics
        .iter()
        .filter(|d| d.severity == Some(DiagnosticSeverity::WARNING))
        .collect();
    assert_eq!(warnings.len(), 1, "{diagnostics:?}");
    let warning = warnings[0];
    let start = src.find("{ 8 }").unwrap();
    assert_eq!(warning.range, range_to_lsp_range(src, start..start + 5));
    assert!(warning.message.contains("{{ 8 }}"), "{warning:?}");
    assert_eq!(
        warning.data,
        Some(json!({ "rustylr_allow": "%allow ambiguous_repetition(S);" }))
    );
    let fixed = src.replace("{ 8 }", "{{ 8 }}");
    assert!(
        !super::diagnostics::compile_and_get_diagnostics(&fixed)
            .iter()
            .any(|d| d.severity == Some(DiagnosticSeverity::WARNING))
    );
}

#[test]
fn trailing_is_contextual_and_preserves_the_list_hint() {
    let src = "%%\n%tokentype char; %start S;\ntrailing(char): 'a';\nS: xs=$sep(trailing, ',', *, trailing) { xs.len(); };";
    let kinds: Vec<_> = positions::decode(src)
        .into_iter()
        .filter_map(|(s, k)| (s == "trailing").then_some(k))
        .collect();
    assert_eq!(kinds, [1, 1, 2]);
    let hints = inlay_hints(src, Range::new(Position::new(3, 0), Position::new(4, 0)));
    assert_eq!(hints.len(), 2, "{hints:?}");
    assert!(hints.iter().any(
        |h| matches!(&h.label, InlayHintLabel::String(s) if s==": Vec<char, A>")
            && h.position == offset_to_position(src, src.rfind(") {").unwrap() + 1)
    ));
    let diagnostics = super::diagnostics::compile_and_get_diagnostics(src);
    assert!(
        !diagnostics
            .iter()
            .any(|d| d.severity == Some(DiagnosticSeverity::ERROR)),
        "{diagnostics:?}"
    );
}

#[test]
fn trailing_diagnostics_point_to_the_option_or_invalid_list() {
    for (pattern, target, message) in [
        ("$sep('a', ',', *, tail)", "tail", "Expected 'trailing'"),
        (
            "$sep('a'?, ',', trailing)",
            "$sep('a'?, ',', trailing)",
            "item",
        ),
        (
            "$sep('a', ','?, +, trailing)",
            "$sep('a', ','?, +, trailing)",
            "separator",
        ),
    ] {
        let src = format!("%%\n%tokentype char; %start S;\nS: {pattern};");
        let start = src.find(target).unwrap();
        let diagnostics = super::diagnostics::compile_and_get_diagnostics(&src);
        assert!(
            diagnostics
                .iter()
                .any(|d| d.severity == Some(DiagnosticSeverity::ERROR)
                    && d.message.contains(message)
                    && d.range
                        == Range::new(
                            offset_to_position(&src, start),
                            offset_to_position(&src, start + target.len())
                        )),
            "{diagnostics:?}"
        );
    }
}

#[test]
fn substitution_typo_highlights_the_reference_and_respects_allow() {
    let src = "macro_rules! m { ($Exrp:ty) => {} }\r\n%%\r\n%tokentype char; %start Expr;\r\nExpr(char): 'a' { m!($Exrp); /* 🌱 */ let _: ($Exrp,) = ($1,); $1 };";
    let diagnostics = super::diagnostics::compile_and_get_diagnostics(src);
    let [warning] = diagnostics.as_slice() else {
        panic!("{diagnostics:?}")
    };
    assert_eq!(warning.severity, Some(DiagnosticSeverity::WARNING));
    assert_eq!(
        warning.code,
        Some(lsp_types::NumberOrString::String(
            "substitution_typo".into()
        ))
    );
    assert!(positions::decode(src).contains(&("$Exrp".into(), 4)));
    let start = src.rfind("$Exrp").unwrap();
    assert_eq!(warning.range, range_to_lsp_range(src, start..start + 5));
    assert!(warning.message.contains("Did you mean `$Expr`?"));
    assert_eq!(
        warning.data,
        Some(json!({
            "rustylr_allow": "%allow substitution_typo(Exrp);",
            "rustylr_substitution": {"name":"Exrp", "candidate":"Expr"}
        }))
    );
    for clean in [
        src.replace("%%", "%%\r\n%allow substitution_typo(Exrp);"),
        src.replace("($Exrp,)", "($Expr,)"),
    ] {
        assert!(super::diagnostics::compile_and_get_diagnostics(&clean).is_empty());
    }
}

#[test]
fn substitution_fixes_require_a_unique_candidate_and_exact_versioned_text() {
    use super::diagnostics::compile_and_get_diagnostics;
    let uri: lsp_types::Uri = "file:///typo.rustylr".parse().unwrap();
    let src = "%%\r\n%tokentype char; %start 模块型;\r\n模块型(char): 'a' { /*🌱*/ let _: $模块名 = $1; $1 };";
    let warnings = compile_and_get_diagnostics(src);
    assert_eq!(warnings.len(), 1);
    let fixes = |source: &str, version, warnings| {
        code_actions(source, uri.clone(), version, warnings)
            .into_iter()
            .map(|fix| {
                let CodeActionOrCommand::CodeAction(action) = fix else {
                    panic!()
                };
                (action.title, action.is_preferred)
            })
            .collect::<Vec<_>>()
    };
    let allow = (
        "Insert `%allow substitution_typo(模块名);`".into(),
        Some(false),
    );
    let actions = fixes(src, Some(5), warnings.clone());
    assert_eq!(
        actions[0],
        ("Replace `$模块名` with `$模块型`".into(), Some(true))
    );
    assert_eq!(fixes(src, None, warnings.clone()), [allow.clone()]);
    let stale = src.replace("$模块名", "$模块图");
    assert_eq!(fixes(&stale, Some(6), warnings), [allow.clone()]);
    let comment = src.replace("$模块名", "$ /*keep*/ 模块名");
    assert_eq!(
        fixes(&comment, Some(7), compile_and_get_diagnostics(&comment)),
        [allow]
    );
    let mixed = format!("{src}\r\n%start S; S: 'b'{{8}};");
    let actions = fixes(&mixed, Some(8), compile_and_get_diagnostics(&mixed));
    assert_eq!(actions.len(), 5, "{actions:?}");
    assert_eq!(actions.iter().filter(|(_, p)| *p == Some(true)).count(), 2);

    let excluded = r#"%%
        %tokentype char; %start Expr; %start Expp;
        Expr: 'a' {
            m!($Epxr); let _ = "$Epxr"; /* $Epxr */
            let _: $Exrp = (); let _: $unknown = ();
        };
        Expp: 'b';
    "#;
    assert!(compile_and_get_diagnostics(excluded).is_empty());
}

#[test]
fn substitution_fixes_check_dependencies_without_changing_warnings() {
    use super::diagnostics::compile_and_get_diagnostics;
    let uri: lsp_types::Uri = "file:///types.rustylr".parse().unwrap();
    // The token type is resolved first, before Expr can enter the active stack.
    for src in [
        "%% %tokentype $A; %token t T; %start A; %start Expr; A($Exrp): t; Expr($A): t;",
        "%% %tokentype $A; %token t T; %start A; %start Expr; Expr($A): t; A($Exrp): t;",
        "%% %tokentype $A; %start A; %token t T::T; A($locatoin): t; %location Vec<T,$allocator>;",
        "%% %tokentype $moduleprefix; %moduleprefix $eror; %start A; %token t T; A: t;",
    ] {
        let diagnostics = compile_and_get_diagnostics(src);
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
        assert_eq!(diagnostics[0].severity, Some(DiagnosticSeverity::WARNING));
        let data = diagnostics[0].data.as_ref().unwrap();
        assert!(data.get("rustylr_substitution").is_none());
        assert!(data.get("rustylr_allow").is_some());
        let actions = code_actions(src, uri.clone(), Some(1), diagnostics);
        let [CodeActionOrCommand::CodeAction(allow)] = actions.as_slice() else {
            panic!("{actions:?}")
        };
        assert!(allow.title.starts_with("Insert `%allow substitution_typo"));
    }
    for src in [
        "%% %tokentype char; %start A; A($eror): 'a' { let _: $A = $A; };",
        "%% %tokentype char; %start A; A(char): 'a'; %merge A { let _: $eror = (); left };",
        "%% %tokentype $A; %token t T; %start A; A($eror): t;",
        "%% %tokentype char; %error Vec<T,$allocator>; %start A; A($eror): 'a';",
    ] {
        let warnings = compile_and_get_diagnostics(src);
        assert_eq!(warnings.len(), 1);
        let actions = code_actions(src, uri.clone(), Some(1), warnings);
        let CodeActionOrCommand::CodeAction(fix) = &actions[0] else {
            panic!()
        };
        assert_eq!(fix.title, "Replace `$eror` with `$error`");
    }
}

#[test]
fn unsupported_production_modifier_reports_the_available_choices() {
    let text = "%%\n%tokentype char; %start S; S: 'a' %keep { };";
    let diagnostics = super::diagnostics::compile_and_get_diagnostics(text);
    let d = diagnostics
        .iter()
        .find(|d| d.message.contains("Expected %prec or %dprec"))
        .expect("unknown production modifier");
    assert_eq!(
        d.range.start,
        super::position::offset_to_position(text, text.find("keep").unwrap())
    );
}
