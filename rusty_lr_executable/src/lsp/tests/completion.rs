use super::super::completion::{
    LocationType, completions, location_type_for_offset, location_type_for_rule_line,
};
use super::super::position::Source;
use super::super::position::{offset_to_position, position_to_offset};
use lsp_types::{CompletionItem, CompletionResponse, CompletionTextEdit, Documentation, Position};
use std::collections::BTreeSet;

const MOCK_GRAMMAR: &str = r#"
#[derive(Debug, Clone)]
pub enum Token {
    Num(i32),
    Plus,
}

%%

%tokentype Token;
%start E;

%token num Token::Num(_);
%token plus Token::Plus;

E(i32) : left=E plus num { $ }
       | num { num }
       ;

Boxed(box $tokentype) : num { num };
"#;

fn labels(response: CompletionResponse) -> BTreeSet<String> {
    match response {
        CompletionResponse::Array(items) => items.into_iter().map(|i| i.label).collect(),
        _ => BTreeSet::new(),
    }
}

fn items(response: CompletionResponse) -> Vec<CompletionItem> {
    match response {
        CompletionResponse::Array(items) => items,
        _ => Vec::new(),
    }
}

fn markdown_value(item: &CompletionItem) -> &str {
    let Some(Documentation::MarkupContent(markup)) = item.documentation.as_ref() else {
        panic!("expected markdown documentation");
    };
    &markup.value
}

#[test]
fn completes_symbols_and_directives() {
    let pos = offset_to_position(MOCK_GRAMMAR, MOCK_GRAMMAR.find("plus num").unwrap());
    let syms = labels(completions(MOCK_GRAMMAR, pos));
    for expected in ["E", "num", "plus", "error"] {
        assert!(syms.contains(expected));
    }

    let dirs = labels(completions("%%\n%", Position::new(1, 1)));
    assert!(dirs.contains("%token") && dirs.contains("%start"));

    // Unhandled directive space yields empty completions
    let unhandled = "%%\n%token ";
    assert!(
        labels(completions(
            unhandled,
            offset_to_position(unhandled, unhandled.len())
        ))
        .is_empty()
    );
}

#[test]
fn classifies_rule_line_action_and_nonterminal_header_without_overlap() {
    let grammar = r#"
#[derive(Debug, Clone)]
pub enum Token { Num(i32), Plus }
%%
%tokentype Token;
%start Expr;
%token num Token::Num(_);
%token plus Token::Plus;
Expr : num {{ 0 }}
     | plus
     ;
"#;
    let source = Source::new(grammar);
    let args = source.analysis().unwrap();
    let rule = &args.rules[0];
    let action_start = grammar.find("{{ 0 }}").unwrap();
    let action_end = action_start + "{{ 0 }}".len();

    assert_eq!(
        location_type_for_rule_line(&rule.rule_lines[0], grammar.find("Expr :").unwrap() + 5),
        LocationType::ProductionLine
    );
    assert_eq!(
        location_type_for_rule_line(&rule.rule_lines[0], action_start - 1),
        LocationType::ProductionLine
    );
    assert_eq!(
        location_type_for_rule_line(&rule.rule_lines[0], action_start),
        LocationType::ReduceAction
    );
    assert_eq!(
        location_type_for_rule_line(&rule.rule_lines[0], grammar.find('0').unwrap()),
        LocationType::ReduceAction
    );
    assert_eq!(
        location_type_for_rule_line(&rule.rule_lines[0], action_end),
        LocationType::Outside
    );
    assert_eq!(
        location_type_for_rule_line(&rule.rule_lines[1], grammar.find('|').unwrap()),
        LocationType::ProductionLine
    );
    assert_eq!(
        location_type_for_rule_line(&rule.rule_lines[1], grammar.rfind(';').unwrap()),
        LocationType::Outside
    );

    let header = "#[derive(Debug, Clone)]\npub enum Token { Num(i32) }\n%%\n%tokentype Token;\n%start Expr;\n%token num Token::Num(_);\nExpr($tokentype) : num { num };\nBad(%) : num { num };\n";
    let source = Source::new(header);
    let h_args = source.analysis().unwrap();
    let type_off = header.find("$tokentype").unwrap() + 1;
    assert_eq!(
        location_type_for_offset(h_args, type_off),
        LocationType::NonTerminalDefinition
    );
    let type_labels = labels(completions(header, offset_to_position(header, type_off)));
    assert!(
        type_labels.contains("$tokentype")
            && type_labels.contains("$Expr")
            && type_labels.contains("$num")
    );

    let pct_off = header.find("Bad(%").unwrap() + 5;
    let pct_labels = labels(completions(header, offset_to_position(header, pct_off)));
    assert!(
        !pct_labels.contains("%token")
            && !pct_labels.contains("%start")
            && !pct_labels.contains("%prec")
    );
}

#[test]
fn completes_dollar_helpers_in_actions_vs_production_lines() {
    let action_off = MOCK_GRAMMAR.find("$ }").unwrap() + 1;
    let action_labels = labels(completions(
        MOCK_GRAMMAR,
        offset_to_position(MOCK_GRAMMAR, action_off),
    ));
    for expected in [
        "$num",
        "$plus",
        "$1",
        "$error",
        "$errortype",
        "$moduleprefix",
        "$tokentype",
        "$E",
    ] {
        assert!(action_labels.contains(expected));
    }
    for forbidden in ["$left", "$sep", "error"] {
        assert!(!action_labels.contains(forbidden));
    }

    let prod = "#[derive(Debug, Clone)]\npub enum Token { Num(i32), Comma }\n%%\n%tokentype Token;\n%start List;\n%token num Token::Num(_);\n%token comma Token::Comma;\nList(Vec<i32>) : $sep(num, comma, +) { num };\n";
    let prod_labels = labels(completions(
        prod,
        offset_to_position(prod, prod.find("$sep").unwrap() + 1),
    ));
    assert!(prod_labels.contains("$sep"));
    assert!(
        !prod_labels.contains("error")
            && !prod_labels.contains("$tokentype")
            && !prod_labels.contains("$1")
    );
}

#[test]
fn valueless_slots_keep_location_completions_and_do_not_renumber_values() {
    for prefix in ["$", "@"] {
        let src = format!(
            "%%\n%tokentype char; %start S; S: blank=A B 'c' {{ {prefix} }}; A: 'a'; B(_): 'b';"
        );
        let offset = src.find(&format!("{prefix} }}")).unwrap() + 1;
        let names = labels(completions(&src, offset_to_position(&src, offset)));
        assert!(
            names.contains(&format!("{prefix}2")) && names.contains(&format!("{prefix}3")),
            "{names:?}"
        );
        assert_eq!(
            names.contains(&format!("{prefix}1")),
            prefix == "@",
            "{names:?}"
        );
        if prefix == "@" {
            assert!(names.contains("@blank"));
        }
    }
}

#[test]
fn completes_start_and_allow_directive_targets() {
    let start_g = "#[derive(Debug, Clone)]\npub enum Token { Num(i32) }\n%%\n%tokentype Token;\n%start ;\n%token num Token::Num(_);\nExpr : num { num };\nTerm : num { num };\n";
    let s_labels = labels(completions(
        start_g,
        offset_to_position(start_g, start_g.find("%start ").unwrap() + 7),
    ));
    assert!(s_labels.contains("Expr") && s_labels.contains("Term"));
    assert!(
        !s_labels.contains("num") && !s_labels.contains("%token") && !s_labels.contains("error")
    );

    let allow_space = "%%\n%allow ";
    let a_labels = labels(completions(
        allow_space,
        offset_to_position(allow_space, allow_space.len()),
    ));
    assert!(
        a_labels.contains("unused_terminals")
            && a_labels.contains("substitution_typo")
            && a_labels.contains("list_allocator")
            && a_labels.contains("nonterm_unreachable")
            && !a_labels.contains("%token")
    );

    let term_g = "#[derive(Debug, Clone)]\npub enum Token { Num(i32), Plus }\n%%\n%allow unused_terminals(\n%tokentype Token;\n%start Expr;\n%token num Token::Num(_);\n%token plus Token::Plus;\nExpr : num { num };\n";
    let t_labels = labels(completions(
        term_g,
        offset_to_position(
            term_g,
            term_g.find("unused_terminals(").unwrap() + "unused_terminals(".len(),
        ),
    ));
    assert!(
        t_labels.contains("num")
            && t_labels.contains("plus")
            && !t_labels.contains("Expr")
            && !t_labels.contains("error")
    );

    let nt_g = "#[derive(Debug, Clone)]\npub enum Token { Num(i32) }\n%%\n%allow nonterm_unreachable(\n%tokentype Token;\n%start Expr;\n%token num Token::Num(_);\nExpr : num { num };\nTerm : num { num };\n";
    let nt_labels = labels(completions(
        nt_g,
        offset_to_position(
            nt_g,
            nt_g.find("nonterm_unreachable(").unwrap() + "nonterm_unreachable(".len(),
        ),
    ));
    assert!(
        nt_labels.contains("Expr")
            && nt_labels.contains("Term")
            && !nt_labels.contains("num")
            && !nt_labels.contains("$")
    );

    for name in [
        "optional_expanded",
        "recursive_merge",
        "binding_shadow",
        "empty_alternative",
        "nullable_list_item",
        "valueless_reference",
        "empty_terminal_set",
        "mixed_case_range",
        "overlapping_set_items",
        "ambiguous_binding",
        "unused_binding",
        "unused_prec_override",
    ] {
        let source = nt_g.replace("nonterm_unreachable", name);
        let prefix = format!("{name}(");
        let offset = source.find(&prefix).unwrap() + prefix.len();
        let targets = labels(completions(&source, offset_to_position(&source, offset)));
        assert_eq!(targets, nt_labels);
        assert!(a_labels.contains(name));
    }

    let conf_g = "#[derive(Debug, Clone)]\npub enum Token { Num(i32), Plus }\n%%\n%allow shift_reduce_conflict(\n%tokentype Token;\n%start Expr;\n%token num Token::Num(_);\n%token plus Token::Plus;\nExpr : num { num };\n";
    let c_labels = labels(completions(
        conf_g,
        offset_to_position(
            conf_g,
            conf_g.find("shift_reduce_conflict(").unwrap() + "shift_reduce_conflict(".len(),
        ),
    ));
    assert!(
        c_labels.contains("num")
            && c_labels.contains("plus")
            && c_labels.contains("error")
            && c_labels.contains("$")
            && !c_labels.contains("Expr")
    );

    let pref_g = "#[derive(Debug, Clone)]\npub enum Token { Num(i32), Plus }\n%%\n%allow unused_terminals(pl\n%tokentype Token;\n%start Expr;\n%token num Token::Num(_);\n%token plus Token::Plus;\nExpr : num { num };\n";
    let pref_items = items(completions(
        pref_g,
        offset_to_position(
            pref_g,
            pref_g.find("unused_terminals(pl").unwrap() + "unused_terminals(pl".len(),
        ),
    ));
    let plus = pref_items.iter().find(|i| i.label == "plus").unwrap();
    let Some(CompletionTextEdit::Edit(edit)) = &plus.text_edit else {
        panic!("expected text edit");
    };
    assert_eq!(
        &pref_g[position_to_offset(pref_g, edit.range.start)
            ..position_to_offset(pref_g, edit.range.end)],
        "pl"
    );
}

#[test]
fn unused_precedence_targets_include_literals_and_precedence_only_names() {
    for name in [
        "unused_precedence",
        "unused_associativity",
        "unused_precedence_symbol",
    ] {
        let source = &format!(
            "%%\n%tokentype char; %start E;\n%left '+' '-'; %precedence Unary;\n%allow {name}(Unary);\nE: 'x';"
        );
        let offset = source.find("(Unary").unwrap() + 1;
        let targets = labels(completions(source, offset_to_position(source, offset)));
        assert!(
            targets.contains("'+'") && targets.contains("'-'") && targets.contains("Unary"),
            "{targets:?}"
        );
        assert!(!targets.contains("E"));
        let incomplete = source.replace("(Unary);", "(");
        let editing = labels(completions(
            &incomplete,
            offset_to_position(&incomplete, offset),
        ));
        assert_eq!(targets, editing);
    }
}

#[test]
fn unused_conflict_allow_targets_only_conflict_kinds() {
    let src = "%%\n%tokentype char; %start S;\n%allow unused_conflict_allow(\nS: 'a';";
    let offset = src.find("allow(").unwrap() + "allow(".len();
    let kinds = labels(completions(src, offset_to_position(src, offset)));
    assert_eq!(kinds.len(), 2, "{kinds:?}");
    assert!(kinds.contains("shift_reduce_conflict") && kinds.contains("reduce_reduce_conflict"));
}

#[test]
fn completion_items_include_markdown_and_action_docs() {
    let pos = offset_to_position(MOCK_GRAMMAR, MOCK_GRAMMAR.find("plus num").unwrap());
    let sym_items = items(completions(MOCK_GRAMMAR, pos));

    let term = markdown_value(sym_items.iter().find(|i| i.label == "plus").unwrap());
    assert!(term.contains("Rust type: `Token`") && term.contains("%token plus Token::Plus;"));

    let nt = markdown_value(sym_items.iter().find(|i| i.label == "E").unwrap());
    assert!(
        nt.contains("Rust type: `i32`")
            && nt.contains("E(i32)\n : E plus num")
            && !nt.contains("left=E")
            && !nt.contains("{ $ }")
    );

    let boxed = markdown_value(sym_items.iter().find(|i| i.label == "Boxed").unwrap());
    assert!(
        boxed.contains("Rust type: `Token` (boxed)") && boxed.contains("Boxed(box $tokentype)")
    );

    let subst = "#[derive(Debug, Clone)]\npub enum Token { Num(i32) }\n%%\n%moduleprefix ::my_prefix;\n%location $moduleprefix::Span;\n%error $moduleprefix::Reason;\n%tokentype $moduleprefix::Token;\n%start Expr;\n%token num Token::Num(_);\nExpr : num { let _ = ; let _ = @0; 0 };\n";
    let act_items = items(completions(
        subst,
        offset_to_position(subst, subst.find("let _ = ;").unwrap() + 8),
    ));
    assert!(!act_items.iter().any(|i| i.label == "shift"));
    assert!(!act_items.iter().any(|i| i.label == "lookahead"));
    for (label, detail) in [("Err", "Result::Err(::my_prefix::Reason)")] {
        let item = act_items.iter().find(|i| i.label == label).unwrap();
        assert_eq!(item.detail.as_deref(), Some(detail));
        assert!(markdown_value(item).contains(detail));
    }
    let loc_items = items(completions(
        subst,
        offset_to_position(subst, subst.find("@0").unwrap() + 1),
    ));
    let at0 = loc_items.iter().find(|i| i.label == "@0").unwrap();
    assert_eq!(at0.detail.as_deref(), Some("@0: &::my_prefix::Span"));

    // Mapped symbols, $1, and @1 inside reduce action
    let mapped = "#[derive(Debug, Clone)]\npub enum Token { Num(i32), Plus }\n%%\n%tokentype Token;\n%start Expr;\n%token num Token::Num(_);\n%token plus Token::Plus;\nExpr(i32) : left=Expr plus right=Expr {  };\n";
    let m_items = items(completions(
        mapped,
        offset_to_position(mapped, mapped.find("{  }").unwrap() + 2),
    ));
    assert_eq!(
        m_items
            .iter()
            .find(|i| i.label == "left")
            .unwrap()
            .detail
            .as_deref(),
        Some("left: i32")
    );
    assert_eq!(
        m_items
            .iter()
            .find(|i| i.label == "right")
            .unwrap()
            .detail
            .as_deref(),
        Some("right: i32")
    );

    let d_g = mapped.replacen("{  }", "{ $ }", 1);
    let d_items = items(completions(
        &d_g,
        offset_to_position(&d_g, d_g.find("{ $").unwrap() + 3),
    ));
    assert_eq!(
        d_items
            .iter()
            .find(|i| i.label == "$1")
            .unwrap()
            .detail
            .as_deref(),
        Some("$1: i32")
    );

    let l_g = mapped.replacen("{  }", "{ @ }", 1);
    let l_items = items(completions(
        &l_g,
        offset_to_position(&l_g, l_g.find("{ @").unwrap() + 3),
    ));
    assert!(
        markdown_value(l_items.iter().find(|i| i.label == "@1").unwrap()).contains("^^^^^^^^^")
    );
}

#[test]
fn deny_offers_only_conflict_policies() {
    let src = "%%\n%deny ";
    let choices = labels(completions(src, offset_to_position(src, src.len())));
    assert_eq!(
        choices,
        BTreeSet::from(["conflicts".into(), "ambiguity".into()])
    );
}

#[test]
fn merge_action_has_owned_bindings_and_a_shared_location() {
    let src = "%%\n%tokentype char;\n%start E;\n%merge E { lhs+rhs };\nE(i32): 'e' {{0}};";
    let pos = offset_to_position(src, src.find("lhs").unwrap());
    let names = labels(completions(src, pos));
    for label in ["lhs", "rhs"] {
        assert!(names.contains(label), "{names:?}");
    }
    assert!(!names.contains("lookahead"));
    assert!(!names.contains("data") && !names.contains("Err"));
    let pos = offset_to_position(src, src.find("%merge E").unwrap() + 7);
    assert!(labels(completions(src, pos)).contains("E"));
}

#[test]
fn allocator_completions_distinguish_type_and_value() {
    let source = "%%\n%tokentype char;\n%start S;\nS(Vec<char, $allocator>): xs='x'+ { let _ = allocator; xs };";
    for (offset, label) in [
        (source.find("$allocator").unwrap(), "$allocator"),
        (source.rfind("allocator").unwrap(), "allocator"),
    ] {
        let entries = items(completions(source, offset_to_position(source, offset + 1)));
        let item = entries
            .iter()
            .find(|i| i.label == label)
            .expect("allocator completion");
        assert!(markdown_value(item).contains("#allocator-type-optional"));
        assert!(!entries.iter().any(|i| i.label == "%allocator"));
    }
}

#[test]
fn token_type_omits_allocator_even_while_typing() {
    for source in [
        "%%\n%tokentype Token<$allocator>;",
        "%%\n%tokentype\nToken<$",
    ] {
        let offset = source.find('$').unwrap() + 1;
        let names = labels(completions(source, offset_to_position(source, offset)));
        assert!(!names.contains("$allocator"));
        assert!(names.contains("$location"));
    }
}

#[test]
fn explicit_allocator_binding_takes_precedence() {
    let source = "%%\n%tokentype char; %start S; S(box char): allocator='x' { allocator };";
    let offset = source.rfind("allocator").unwrap() + 1;
    let entries = items(completions(source, offset_to_position(source, offset)));
    let mut matches = entries.iter().filter(|item| item.label == "allocator");
    assert_eq!(
        matches.next().unwrap().detail.as_deref(),
        Some("allocator: char")
    );
    assert!(matches.next().is_none());
}

#[test]
fn counted_completion_inserts_a_suffix_and_preserves_the_symbol() {
    let src = "%%\n%tokentype char; %start S; S: 'd' ;";
    let pos = offset_to_position(src, src.rfind(';').unwrap() - 1);
    let choices = items(completions(src, pos));
    for suffix in ["{8}", "{2,4}", "{2,4}?"] {
        let item = choices.iter().find(|i| i.label == suffix).unwrap();
        let Some(CompletionTextEdit::Edit(edit)) = &item.text_edit else {
            panic!()
        };
        assert_eq!((edit.range.start, edit.range.end), (pos, pos));
    }
}

#[test]
fn completes_trailing_only_in_sep_options() {
    for (body, offer) in [
        ("$sep('a', ',', |);", true),
        ("$sep('a', ',', +?, tra|);", true),
        ("$sep(('a' 'b'), ',', *, |", true),
        ("$sep($sep('a', ',', +), ';', *?, |);", true),
        ("$sep('a', |);", false),
        ("$sep('a', ',', +) |;", false),
        ("'a' { f(x, |) };", false),
    ] {
        let src = format!("%%\n%tokentype char; %start S;\nS: {body}");
        let cursor = src.find('|').unwrap();
        let src = src.replace('|', "");
        let choices = items(completions(&src, offset_to_position(&src, cursor)));
        let item = choices.iter().find(|i| i.label == "trailing");
        assert_eq!(item.is_some(), offer, "{body}");
        if let Some(item) = item {
            assert!(markdown_value(item).contains("one final separator"));
            assert_eq!(choices.len(), 1);
        }
    }
}

#[test]
fn repeated_sep_probes_are_bounded_and_do_not_replace_document_analysis() {
    use super::super::{catch_lsp_panic, completion::completions_in, grammar::REQUEST_PARSES};
    let text = "%%\n%tokentype char; %start S;\nS: $sep('a', ',', +, tra);";
    let source = Source::new(text);
    let cursor = source.position(text.find("tra").unwrap() + 3);
    let before = REQUEST_PARSES.get();
    let query = || labels(catch_lsp_panic(|| completions_in(&source, cursor)).unwrap());
    assert!(query().contains("trailing"));
    let after = REQUEST_PARSES.get();
    assert!(after > before);
    assert!(query().contains("trailing"));
    assert_eq!(REQUEST_PARSES.get(), after);
    // The actual document has no complete trailing option.
    assert!(source.symbols().patterns.trailing.is_empty());
    let other = source.position(text.find("',',").unwrap());
    assert!(!labels(completions_in(&source, other)).contains("trailing"));
    assert!(query().contains("trailing"));
}

#[test]
fn cached_pattern_extents_and_directives_survive_span_invalidation() {
    use super::super::{catch_lsp_panic, completion::completions_in, hover::hover_in};
    use lsp_types::HoverContents;
    let rhs = "('a' 'b') ['c'-'z'] - ['e'] '0'! $sep('1', ',', +, trailing)";
    let text = format!(
        "// 😀\r\n%%\n%tokentype char;\n%start S;\n%left minus;\n%allow reduce_reduce_conflict($);\n%merge S {{ lhs }};\nS(i32): {rhs} {{{{ 0 }}}};"
    );
    let source = Source::new(&text);
    let at = |needle: &str| source.position(text.find(needle).unwrap());
    for (needle, expected) in [
        ("lhs", "lhs: i32"),
        ("minus", "%left minus;"),
        ("$)", "End-of-input terminal"),
        ("'1'", "Pattern `$sep('1', ',', +, trailing)`"),
    ] {
        let info = catch_lsp_panic(|| hover_in(&source, at(needle)))
            .unwrap()
            .unwrap();
        let HoverContents::Markup(markup) = info.contents else {
            panic!()
        };
        assert!(markup.value.contains(expected), "{}", markup.value);
    }
    let choices = items(catch_lsp_panic(|| completions_in(&source, at(rhs))).unwrap());
    let definition = markdown_value(choices.iter().find(|i| i.label == "S").unwrap());
    assert!(definition.contains(rhs), "{definition}");
}

#[test]
fn production_completions_only_offer_supported_modifiers() {
    let text = "%%\n%tokentype char; %start S; S: 'a' %dprec 1 { };";
    let cursor = text.find("%dprec").unwrap() + 1;
    let items = labels(completions(text, offset_to_position(text, cursor)));
    assert!(items.contains("%prec") && items.contains("%dprec"));
    assert!(!items.contains("%keep"));
}
