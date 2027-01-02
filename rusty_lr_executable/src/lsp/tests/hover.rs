use super::super::hover::hover;
use super::super::position::{offset_to_position, range_to_lsp_range};
use lsp_types::HoverContents;

const MOCK_GRAMMAR: &str = r#"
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

E(i32) : value=num {{ 0 }};
List(Vec<i32>) : $sep(E, comma, +) { E };
"#;

fn hover_markup(content: &str, offset: usize) -> String {
    let h = hover(content, offset_to_position(content, offset)).expect("expected hover");
    let HoverContents::Markup(m) = h.contents else {
        panic!("expected markup hover");
    };
    m.value
}

#[test]
fn hovers_keywords_and_symbol_definitions() {
    let kw = hover_markup(MOCK_GRAMMAR, MOCK_GRAMMAR.find("%token num").unwrap() + 1);
    assert!(kw.contains("Defines a terminal symbol"));
    assert!(kw.contains("first matching `%token` declaration"));

    let tok = hover_markup(
        MOCK_GRAMMAR,
        MOCK_GRAMMAR.find("%token num").unwrap() + "%token ".len(),
    );
    assert!(tok.contains("**Terminal `num`**"));
    assert!(tok.contains("Defined by `%token`"));
    assert!(tok.contains("```rustylr\n%token num Token::Num(_);\n```"));

    let start = hover_markup(
        MOCK_GRAMMAR,
        MOCK_GRAMMAR.find("%start List").unwrap() + "%start ".len(),
    );
    assert!(start.contains("**Start symbol `List`**"));
    assert!(start.contains("```rustylr\n%start List;\n```"));
    assert!(start.contains("List(Vec<i32>)"));

    let nt = hover_markup(MOCK_GRAMMAR, MOCK_GRAMMAR.find("List(Vec<i32>)").unwrap());
    assert!(nt.contains("**Non-terminal `List`**"));
    assert!(nt.contains("Defined by production rule"));
    assert!(nt.contains("Final type: `Vec"));
}

#[test]
fn hovers_directive_operands_plain_and_multiline() {
    let grammar = r#"
#[derive(Debug, Clone)]
pub enum Token { Num(i32) }
struct Span;
%%
%location Span;
%tokentype Token;
%start Expr;
%token num Token::Num(_);
Expr : num { num };
"#;

    let loc = hover_markup(
        grammar,
        grammar.find("%location Span").unwrap() + "%location ".len(),
    );
    assert!(loc.contains("Sets the source-location type"));
    assert!(loc.contains("report_span(@left, @right)"));

    let tt = hover_markup(
        grammar,
        grammar.find("%tokentype Token").unwrap() + "%tokentype ".len(),
    );
    assert!(tt.contains("Sets the Rust type used as the parser's input terminal token type"));

    let multiline =
        "%tokentype\n    Token;\n%start Expr;\n%token num Token::Num(_);\nExpr : num { num };\n";
    let full = format!("#[derive(Debug, Clone)]\npub enum Token {{ Num(i32) }}\n%%\n{multiline}");
    let ml = hover_markup(&full, full.find("Token;").unwrap());
    assert!(ml.contains("Sets the Rust type used as the parser's input terminal token type"));
}

#[test]
fn hovers_patterns_identifier_sep_inner_and_lazy() {
    let e_line = MOCK_GRAMMAR.find("E(i32) : value=num").unwrap();
    let id_offset = MOCK_GRAMMAR[e_line..].find("num").unwrap() + e_line;
    let id_m = hover_markup(MOCK_GRAMMAR, id_offset);
    assert!(id_m.contains("Final type: `Token`"));
    assert!(id_m.contains("**Terminal `num`**"));
    assert!(!id_m.contains("Pattern `num`"));

    for offset in [
        MOCK_GRAMMAR.find("$sep").unwrap() + 1,
        MOCK_GRAMMAR[MOCK_GRAMMAR.find("$sep").unwrap()..]
            .find("comma")
            .unwrap()
            + MOCK_GRAMMAR.find("$sep").unwrap()
            + 1,
    ] {
        let m = hover_markup(MOCK_GRAMMAR, offset);
        assert!(m.contains("Pattern `$sep(E, comma, +)`"));
        assert!(m.contains("Final type: `Vec<i32, A>`"));
        assert!(m.contains("**Non-terminal `E`**"));
        assert!(m.contains("**Terminal `comma`**"));
        assert!(m.contains("Pattern helper for separated repetition"));
        assert_eq!(m.matches("**Non-terminal `E`**").count(), 1);
    }

    let lazy_grammar =
        "%%\n%tokentype char;\n%start S;\nS : 'a'*? 'b'+? 'c'?? $sep('d', ',', +?) ;\n";
    for (snippet, expected) in [
        ("'a'*?", "`A*?`"),
        ("'b'+?", "`A+?`"),
        ("'c'??", "`A??`"),
        ("$sep('d', ',', +?)", "lazy / reduce-first"),
    ] {
        let offset = lazy_grammar.find(snippet).unwrap() + snippet.len() - 1;
        assert!(hover_markup(lazy_grammar, offset).contains(expected));
    }
}

#[test]
fn hovers_reduce_action_builtins_and_outside_action_guard() {
    let grammar = r#"
#[derive(Debug, Clone)]
pub enum Token { Num(i32) }
%%

%error MyError;
%location Span;
%tokentype Token;
%start Expr;
%token num Token::Num(_);
Expr : num {
    let _ = (@1, @0, @$);
    let _ = $errortype;
    Err(MyError)?;
    0
};
"#;
    let outside = "#[derive(Debug, Clone)]\npub enum Token { Num(i32) }\nconst data: i32 = 0;\n%%\n%error MyError;\n%tokentype Token;\n%start Expr;\n%token num Token::Num(_);\nExpr : num %prec num { let _ = $errortype; let _ = $sep; 0 };\n";
    assert!(
        hover(
            outside,
            offset_to_position(outside, outside.find("data:").unwrap())
        )
        .is_none()
    );
    assert!(
        hover(
            outside,
            offset_to_position(outside, outside.find("$sep").unwrap())
        )
        .is_none()
    );
    assert!(
        hover_markup(outside, outside.find("%prec").unwrap()).contains("Overrides the precedence")
    );
    assert!(
        hover_markup(outside, outside.find("$errortype").unwrap())
            .contains("alias for the configured reduce-action error type")
    );

    let err_m = hover_markup(grammar, grammar.find("Err(").unwrap());
    assert!(err_m.contains("Result::Err(MyError)") && err_m.contains("%error MyError;"));

    let s1 = hover_markup(grammar, grammar.find("@1").unwrap());
    assert!(
        s1.contains("@1: Span") && s1.contains("Expr : num"),
        "s1={s1:?}"
    );
    assert!(hover_markup(grammar, grammar.find("@0").unwrap()).contains("@0: &Span"));
    assert!(hover_markup(grammar, grammar.find("@$").unwrap()).contains("@$: &Span"));

    // Default error type without and with %moduleprefix
    let def_err = "#[derive(Debug, Clone)]\npub enum Token { Num(i32) }\n%%\n%tokentype Token;\n%start Expr;\n%token num Token::Num(_);\nExpr : num { Err(Default::default())?; 0 };\n";
    let def_m = hover_markup(def_err, def_err.find("Err(").unwrap());
    assert!(
        def_m.contains("Result::Err(::rusty_lr::DefaultReduceActionError)")
            && !def_m.contains("moduleprefix")
    );

    let pref_err = def_err.replace("%tokentype", "%moduleprefix ::my_prefix;\n%tokentype");
    let pref_m = hover_markup(&pref_err, pref_err.find("Err(").unwrap());
    assert!(
        pref_m.contains("Result::Err(::my_prefix::DefaultReduceActionError)")
            && !pref_m.contains("moduleprefix")
    );
}

#[test]
fn hovers_substituted_types_mapped_symbols_and_dollar_names() {
    let subst = r#"
#[derive(Debug, Clone)]
pub enum Token { Num(i32) }
%%
%moduleprefix ::my_prefix;
%location $moduleprefix::Span;
%error $moduleprefix::Reason;
%tokentype $moduleprefix::Token;
%start Expr;
%token num Token::Num(_);
Expr : num { let _ = @$; Err(Default::default())?; 0 };
"#;
    let lm = hover_markup(subst, subst.find("@$").unwrap());
    assert!(lm.contains("@$: &::my_prefix::Span") && !lm.contains("$location"));
    let em = hover_markup(subst, subst.find("Err(").unwrap());
    assert!(
        em.contains("Result::Err(::my_prefix::Reason)") && !em.contains("$moduleprefix::Reason")
    );

    let mapped = r#"
#[derive(Debug, Clone)]
pub enum Token { Num(i32), Plus }
%%
%tokentype Token;
%start Expr;
%token num Token::Num(_);
%token plus Token::Plus;
Expr(i32) : left=Expr plus right=Expr { let _ = $1; let _ = @2; let $num = left; left + right };
"#;
    let lm2 = hover_markup(mapped, mapped.find("left + right").unwrap());
    assert!(
        lm2.contains("left: i32")
            && lm2.contains("Semantic value bound")
            && lm2.contains("Expr : left=Expr plus right=Expr")
    );
    let rm2 = hover_markup(mapped, mapped.find("+ right").unwrap() + 2);
    assert!(rm2.contains("right: i32"));
    assert!(hover_markup(mapped, mapped.find("$1").unwrap()).contains("$1: i32"));
    assert!(hover_markup(mapped, mapped.find("@2").unwrap()).contains("@2:"));

    let dnum = hover_markup(mapped, mapped.find("$num").unwrap());
    assert!(dnum.contains("$num") && dnum.contains("Token::Num(_)") && dnum.contains("substitut"));
}

#[test]
fn hovers_precedence_symbol_and_reduce_action_braces() {
    let grammar = r#"
#[derive(Debug, Clone)]
pub enum Token { Num(i32), Plus }
%%
%tokentype Token;
%start Expr;
%left plus minus;
%token num Token::Num(_);
%token plus Token::Plus;
Expr : Expr plus Expr
     | num %prec minus { 0 }
     | num plus num {{ 0 }}
     ;
"#;
    let pm = hover_markup(grammar, grammar.find("minus").unwrap());
    assert!(
        pm.contains("Precedence Symbol `minus`")
            && pm.contains("```rustylr\n%left plus minus;\n```")
    );

    let s_start = grammar.find("{ 0 }").unwrap();
    let s_end = s_start + 4;
    let d_start = grammar.find("{{ 0 }}").unwrap();
    let d_end = grammar.find("}}").unwrap();

    for (cursor, expected_range) in [
        (s_start, s_start..s_start + 1),
        (s_end, s_end..s_end + 1),
        (d_start, d_start..d_start + 2),
        (d_start + 1, d_start..d_start + 2),
        (d_end, d_end..d_end + 2),
    ] {
        let h = hover(grammar, offset_to_position(grammar, cursor)).unwrap();
        let HoverContents::Markup(m) = h.contents else {
            panic!("expected markup hover");
        };
        assert!(
            m.value.contains("### Reduce Action") && m.value.contains("#reduceaction-optional")
        );
        assert_eq!(
            h.range.unwrap(),
            range_to_lsp_range(grammar, expected_range)
        );
    }
}

#[test]
fn eof_suppression_target_is_a_terminal() {
    let grammar = "%%\n%tokentype char; %start S; %allow reduce_reduce_conflict($); S: 'a';";
    assert!(hover_markup(grammar, grammar.find('$').unwrap()).contains("End-of-input terminal"));
}

#[test]
fn deny_explains_ambiguity_policy() {
    let src = "%%\n%deny ambiguity;\n%tokentype char; %start S; S: 'a';";
    for word in ["deny", "ambiguity"] {
        assert!(hover_markup(src, src.find(word).unwrap()).contains("confirmed ambiguity"));
    }
}

#[test]
fn merge_hover_distinguishes_read_only_and_owned_inputs() {
    let src =
        "%%\n%tokentype char;\n%start E;\n%merge E { let _ = @$; lhs+rhs };\nE(i32): 'e' {{0}};";
    for (word, detail) in [
        ("lhs", "lhs: i32"),
        ("rhs", "rhs: i32"),
        ("@$", "@$: &"),
        ("%merge", "Merge actions"),
    ] {
        let doc = hover_markup(src, src.find(word).unwrap() + 1);
        assert!(doc.contains(detail) && !doc.contains("&mut"), "{doc}");
    }
}

#[test]
fn merge_hover_handles_incomplete_rules_elsewhere() {
    let src = "%%\n%tokentype char;\n%start Missing;\n%merge E { lhs };\nE(box i32): 'e' {{0}};";
    let doc = hover_markup(src, src.find("lhs").unwrap() + 1);
    assert!(doc.contains("lhs: i32"), "{doc}");
}

#[test]
fn allocator_type_and_action_handle_have_distinct_docs() {
    let source = "%%\n%tokentype char;\n%start S;\nS(Vec<char, $allocator>): xs='x'+ { let _ = allocator; xs };";
    let ty = hover_markup(source, source.find("$allocator").unwrap() + 1);
    assert!(ty.contains("Vec<char, $allocator>") && ty.contains("Context::new_in"));
    let binding = hover_markup(source, source.rfind("allocator").unwrap() + 1);
    assert!(binding.contains("allocator (A)") && binding.contains("#allocator-type-optional"));
}

#[test]
fn allocator_hover_respects_the_token_type_and_named_bindings() {
    let source = "%%\n%tokentype Token<$allocator>; %start S; S: ;";
    let ty = hover_markup(source, source.find("$allocator").unwrap() + 1);
    assert!(ty.contains("%tokentype"));
    let source = "%%\n%tokentype char; %start S; S(box char): allocator='x' { allocator };";
    let binding = hover_markup(source, source.rfind("allocator").unwrap() + 1);
    assert!(binding.contains("allocator: char"), "{binding}");
}

#[test]
fn counted_hover_reports_order_and_result() {
    let src = "%%\n%tokentype char; %start S; S(usize): xs='x'{2,4}? {xs.len()};";
    let markup = hover_markup(src, src.find("2,4").unwrap());
    assert!(
        markup.contains("shortest first") && markup.contains("Vec<char, A>"),
        "{markup}"
    );
}

#[test]
fn sep_options_explain_which_list_accepts_a_separator() {
    let grammar = "%%\n%tokentype char; %start S;\nS: $sep('a', ',', +?, trailing) $sep('b', ';');";
    let text = hover_markup(grammar, grammar.find("trailing").unwrap());
    for expected in [
        "one or more",
        "lazy / reduce-first",
        "may end with one separator",
        "Vec<char, A>",
    ] {
        assert!(text.contains(expected), "{text}");
    }
    assert!(
        hover_markup(grammar, grammar.rfind("$sep").unwrap())
            .contains("trailing separator is not allowed")
    );
}

#[test]
fn rust_locals_hide_value_help_but_not_production_locations_or_positions() {
    use super::super::completion::completions;
    use lsp_types::CompletionResponse;
    let src = "%%\n%tokentype char; %start S; S(char): x='a' { /* 한글😀 */ let f = |r#x: char| { let _=(@x, $1); x }; f(x) };";
    let at = |i| offset_to_position(src, i);
    let offers_x = |i| {
        let CompletionResponse::Array(items) = completions(src, at(i)) else {
            panic!()
        };
        items.iter().any(|item| item.label == "x")
    };
    let local = src.find("; x }").unwrap() + 2;
    let outer = src.rfind("(x)").unwrap() + 1;
    assert!(hover(src, at(src.find("r#x").unwrap() + 2)).is_none());
    assert!(hover(src, at(local)).is_none());
    assert!(!offers_x(local + 1));
    assert!(offers_x(outer + 1));
    assert!(hover_markup(src, outer).contains("x: char"));
    for name in ["@x", "$1"] {
        assert!(hover(src, at(src.find(name).unwrap() + 1)).is_some());
    }
}

#[test]
fn inferred_action_results_reach_editor_queries() {
    let src = "%%\n%tokentype char; %start S; Info(_): xs='x'* { (xs.len(), [true,false]) }; S(_): i=Info { ($1) };";
    let doc = hover_markup(src, src.find("Info(").unwrap());
    assert!(doc.contains("usize") && doc.contains("bool"), "{doc}");
    let hints = super::inlay_hints(src, range_to_lsp_range(src, 0..src.len()));
    assert!(
        hints
            .iter()
            .any(|h| matches!(&h.label, super::InlayHintLabel::String(s)
        if s.contains("usize") && s.contains("bool"))),
        "{hints:?}"
    );
    let tokens = super::semantic_tokens(src).unwrap();
    assert_eq!(tokens.data.iter().filter(|t| t.token_type == 4).count(), 1);
    assert_eq!(tokens.data.iter().filter(|t| t.token_type == 3).count(), 2);
    let diagnostics = super::super::diagnostics::compile_and_get_diagnostics(src);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn inferred_tuple_type_reaches_hover_and_inlay_hints() {
    let src = "%%\n%tokentype char; %start S;\nPair(_): 'a' ','! 'b';\nS(_): p=Pair { ($1) };";
    let hover = hover_markup(src, src.find("Pair(").unwrap());
    assert!(hover.contains("(char , char ,)"), "{hover}");
    let hints = super::inlay_hints(src, super::range_to_lsp_range(src, 0..src.len()));
    assert!(hints.iter().any(|h| matches!(&h.label, super::InlayHintLabel::String(s) if s.contains("(char , char ,)"))), "{hints:?}");
    let tokens = super::semantic_tokens(src).unwrap();
    assert_eq!(tokens.data.iter().filter(|t| t.token_type == 4).count(), 1);
    assert_eq!(tokens.data.iter().filter(|t| t.token_type == 3).count(), 1);
}

#[test]
fn valueless_reference_hover_distinguishes_an_inferred_value() {
    let src = "%%\n%tokentype char; %start S; S: A B { ($1,$2) }; A: 'a'; B(_): 'b';";
    let missing = hover_markup(src, src.find("$1").unwrap() + 1);
    assert!(
        missing.contains("no semantic value") && missing.contains("`@1`"),
        "{missing}"
    );
    let inferred = hover_markup(src, src.find("$2").unwrap() + 1);
    assert!(inferred.contains("Final type: `char`"), "{inferred}");
}

#[test]
fn grammar_warning_hover_explains_what_can_be_suppressed() {
    for (name, section) in [
        ("empty_alternative", "#production-rules"),
        ("nullable_list_item", "#repetition-and-lists"),
        ("unused_precedence", "#operator-precedence"),
        ("valueless_reference", "#result-types"),
        ("empty_terminal_set", "#terminal-sets"),
        ("mixed_case_range", "#terminal-sets"),
        ("overlapping_set_items", "#terminal-sets"),
        ("ambiguous_binding", "#named-variables"),
        ("unused_binding", "#named-variables"),
        ("unused_conflict_allow", "#diagnostic-suppression"),
        ("unused_associativity", "#operator-precedence"),
        ("unused_precedence_symbol", "#operator-precedence"),
        ("unused_prec_override", "#explicit-precedence-prec"),
    ] {
        let src = format!("%%\n%allow {name};\n%tokentype char; %start S; S: 'a';");
        let help = hover_markup(&src, src.find(name).unwrap() + 1);
        assert!(
            help.contains(section) && help.contains(&format!("%allow {name}(")),
            "{help}"
        );
    }
}

#[test]
fn binding_shadow_explains_the_suppression_target() {
    let src = "%%\n%allow binding_shadow(S);\n%tokentype char; %start S; S: 'x';";
    let help = hover_markup(src, src.find("binding_shadow").unwrap() + 2);
    assert!(help.contains("%allow binding_shadow(Pair);") && help.contains("#named-variables"));
}

fn sets_markup(text: &str, offset: usize) -> String {
    use super::super::{hover::hover_in, position::Source};
    let source = Source::new(text).with_grammar_sets(true);
    let doc = hover_in(&source, source.position(offset)).unwrap();
    let HoverContents::Markup(markup) = doc.contents else {
        panic!()
    };
    markup.value
}

#[test]
fn grammar_sets_combine_reachable_contexts_of_all_starts() {
    let text = "%%\n%tokentype char;\n%start S;\n%start T;\n\
                S: A B;\nT: A 'z';\nA: | 'a';\nB: | 'b';\nDead: A 'd';";
    for offset in [text.find("A:").unwrap(), text.find("A B").unwrap()] {
        let doc = sets_markup(text, offset);
        assert!(doc.contains("LR lookahead depends on the state"));
        assert!(
            doc.contains("Nullable = yes\n- FIRST = `'a'`\n- FOLLOW = `$`, `'b'`, `'z'`\n"),
            "{doc}"
        );
        assert!(!doc.contains("VirtualStart"));
    }
    for offset in [text.find("S;").unwrap(), text.find("S:").unwrap()] {
        let doc = sets_markup(text, offset);
        assert!(
            doc.contains("Nullable = yes\n- FIRST = `'a'`, `'b'`\n- FOLLOW = `$`\n"),
            "{doc}"
        );
    }
    let doc = sets_markup(text, text.find("T;").unwrap());
    assert!(
        doc.contains("Nullable = no\n- FIRST = `'a'`, `'z'`\n- FOLLOW = `$`\n"),
        "{doc}"
    );
    assert!(!sets_markup(text, text.find("Dead:").unwrap()).contains("FIRST"));
}

#[test]
fn grammar_sets_reach_a_fixed_point_through_recursion_and_empty_rules() {
    let text = "%%\n%tokentype char;\n%start S;\n\
                S: E E A;\nE: ;\nA: B 'a' | ;\nB: A 'b' | 'c';";
    let doc = sets_markup(text, text.find("E:").unwrap());
    assert!(
        doc.contains("Nullable = yes\n- FIRST = ∅\n- FOLLOW = `$`, `'b'`, `'c'`\n"),
        "{doc}"
    );
    let doc = sets_markup(text, text.find("A:").unwrap());
    assert!(
        doc.contains("Nullable = yes\n- FIRST = `'b'`, `'c'`\n- FOLLOW = `$`, `'b'`\n"),
        "{doc}"
    );
    let doc = sets_markup(text, text.find("B:").unwrap());
    assert!(
        doc.contains("Nullable = no\n- FIRST = `'b'`, `'c'`\n- FOLLOW = `'a'`\n"),
        "{doc}"
    );
}

#[test]
fn grammar_sets_use_expanded_patterns_and_literal_ranges() {
    let text = r#"%%
%tokentype u8;
%start S;
S: $sep(Item, b',', *, trailing) b']';
Item: (b"ab" | [b'0'-b'9']{1,3})!;
"#;
    let doc = sets_markup(text, text.find("Item:").unwrap());
    assert!(
        doc.contains("FIRST = `b'0'-b'9'`, `b'a'`\n- FOLLOW = `b','`, `b']'`\n"),
        "{doc}"
    );
    let doc = sets_markup(text, text.find("S:").unwrap());
    assert!(
        doc.contains("Nullable = no\n- FIRST = `b'0'-b'9'`, `b']'`, `b'a'`\n"),
        "{doc}"
    );
    assert!(!sets_markup(text, text.find("Item,").unwrap()).contains("FIRST"));

    let text = r"%% %tokentype u8; %start S; S: . | [b'\0'-b'\xff'];";
    let doc = sets_markup(text, text.find("S:").unwrap());
    assert!(
        doc.contains("FIRST = `b'") && !doc.contains("<Others>"),
        "{doc}"
    );
}

#[test]
fn grammar_sets_distinguish_special_symbols_and_escape_markdown() {
    let text = "%% %tokentype Token; %token a A; %token b B; %start S; S: [^a] | error;";
    let doc = sets_markup(text, text.find("S:").unwrap());
    assert!(
        doc.contains("FIRST = `error`, `<Others>`, `b`\n- FOLLOW = `$`\n"),
        "{doc}"
    );
    assert!(!doc.contains("__rustylr"));
    let text = "%% %tokentype char; %start S; S: '$' | '`';";
    let doc = sets_markup(text, text.find("S:").unwrap());
    assert!(
        doc.contains("FIRST = `'$'`, ``'`'``\n- FOLLOW = `$`\n"),
        "{doc}"
    );
}

#[test]
fn grammar_sets_skip_unresolved_invalid_and_recovered_inputs() {
    for suffix in ["%start ;", "%start S;", "S: 'b';", "T: Missing;"] {
        let text = format!("%%\n%tokentype char;\n%start S;\nS: 'a';\n{suffix}");
        let doc = sets_markup(&text, text.find("S:").unwrap());
        assert!(
            doc.contains("Non-terminal `S`") && !doc.contains("FIRST"),
            "{doc}"
        );
    }
}

#[test]
fn grammar_sets_bound_work_and_rendering_separately() {
    let grammar = |n| {
        let mut text = "%%\n%tokentype Token;\n%start S;\n".to_owned();
        for i in 0..n {
            text.push_str(&format!("%token t{i} T{i};\n"));
        }
        text.push_str("S: .;");
        sets_markup(&text, text.find("S:").unwrap())
    };
    let doc = grammar(125);
    assert!(doc.contains("`t6` … (+118 more)\n- FOLLOW = `$`"), "{doc}");
    assert!(!grammar(126).contains("FIRST"));
    let id = "漢".repeat(90);
    let text = format!("%%\n%tokentype Token;\n%token {id} T;\n%start S;\nS: .;");
    let doc = sets_markup(&text, text.find("S:").unwrap());
    assert!(
        doc.contains("`<Others>` … (+1 more)") && !doc.contains(&id),
        "{doc}"
    );
}
