use super::*;
use crate::error::{Info, ParseError, Warning};
use crate::terminal_info::TerminalName;

#[test]
fn type_inference_simple_identity_multi_step_repetition_and_cycle() {
    for input in [
        quote! { %tokentype char; %start Expr; Expr(_) : 'a' { $1 }; },
        quote! { %tokentype char; %start Expr; Expr(_) : 'a'; },
    ] {
        let g = build_grammar_only(input);
        assert_eq!(
            g.nonterminals[g.nonterminals_index["Expr"]]
                .ruletype
                .as_ref()
                .unwrap()
                .to_string(),
            "char"
        );
    }

    let multi = build_grammar_only(quote! {
        %tokentype char; %start Expr;
        Expr(_) : Term { $1 };
        Term(_) : 'a' { $1 };
    });
    for name in ["Expr", "Term"] {
        assert_eq!(
            multi.nonterminals[multi.nonterminals_index[name]]
                .ruletype
                .as_ref()
                .unwrap()
                .to_string(),
            "char"
        );
    }

    let rep = build_grammar_only(quote! {
        %tokentype char; %start Expr;
        Expr(_) : Items;
        Items(_) : Atom+;
        Atom(_) : 'a';
    });
    for name in ["Expr", "Items"] {
        assert_eq!(
            rep.nonterminals[rep.nonterminals_index[name]]
                .ruletype
                .as_ref()
                .unwrap()
                .to_string(),
            quote! { Vec<char> }.to_string()
        );
    }
    for nt in &rep.nonterminals {
        if let Some(ty) = &nt.ruletype {
            assert!(!ty.to_string().contains("__rustylr_placeholder_"));
        }
    }

    let circ = Grammar::parse_args(quote! {
        %tokentype char; %start Expr;
        Expr(_) : Term { $1 };
        Term(_) : Expr { $1 };
    })
    .unwrap();
    assert!(matches!(
        Grammar::from_grammar_args(circ),
        Err(ParseError::TypeInferenceFailed(_))
    ));
}

#[test]
fn warnings_infos_and_diagnostic_suppression() {
    let g = build_full(quote! {
        %tokentype char;
        %start Expr;
        %left '+';
        Expr : Expr '+' Expr | 'a';
        UnusedNonTerm : 'b' 'c';
    });
    assert!(
        g.warnings
            .iter()
            .any(|w| matches!(w, Warning::NonTermUnreachable { .. }))
    );
    assert!(g.infos.iter().any(|i| matches!(
        i,
        Info::ShiftReduceConflictResolvedReduce { .. }
            | Info::ShiftReduceConflictResolvedShift { .. }
    )));

    // Global & targeted %allow nonterm_unreachable
    let args = Grammar::parse_args(quote! {
        %tokentype char; %start Expr; %allow nonterm_unreachable;
        Expr : 'a'; Unused : 'b';
    })
    .unwrap();
    let span_mgr = args.span_manager.clone();
    let mut g_all = Grammar::from_grammar_args(args).unwrap();
    g_all.optimize(25);
    let w = g_all
        .warnings
        .iter()
        .find(|w| matches!(w, Warning::NonTermUnreachable { .. }))
        .unwrap();
    assert!(w.to_compile_warning(&g_all, &span_mgr).is_empty());

    let args = Grammar::parse_args(quote! {
        %tokentype char; %start Expr; %allow nonterm_unreachable(Unused1);
        Expr : 'a'; Unused1 : 'b'; Unused2 : 'c';
    })
    .unwrap();
    let span_mgr = args.span_manager.clone();
    let mut g_targ = Grammar::from_grammar_args(args).unwrap();
    g_targ.optimize(25);
    let w1 = g_targ.warnings.iter().find(|w| matches!(w, Warning::NonTermUnreachable { nonterm_name } if nonterm_name.value() == "Unused1")).unwrap();
    let w2 = g_targ.warnings.iter().find(|w| matches!(w, Warning::NonTermUnreachable { nonterm_name } if nonterm_name.value() == "Unused2")).unwrap();
    assert!(g_targ.is_warning_allowed(w1) && w1.to_compile_warning(&g_targ, &span_mgr).is_empty());
    assert!(
        !g_targ.is_warning_allowed(w2) && !w2.to_compile_warning(&g_targ, &span_mgr).is_empty()
    );

    // Invalid diagnostic name
    let bad = Grammar::parse_args(quote! {
        %tokentype char; %start Expr; %allow invalid_diagnostic_name; Expr : 'a';
    })
    .unwrap();
    assert!(matches!(
        Grammar::from_grammar_args(bad),
        Err(ParseError::InvalidAllowDiagnostic { ref name, .. }) if name == "invalid_diagnostic_name"
    ));

    // %allow unused_terminals (partial vs complete vs terminal set)
    for (allow_clause, expect_allowed) in [
        (quote! { %allow unused_terminals(TokB); }, false),
        (
            quote! { %allow unused_terminals(TokB); %allow unused_terminals(TokC); },
            true,
        ),
        (quote! { %allow unused_terminals([ TokB TokC ]); }, true),
    ] {
        let mut g_u = build_grammar_only(quote! {
            %tokentype Token; %start Expr;
            #allow_clause
            %token TokA Token::TokA; %token TokB Token::TokB; %token TokC Token::TokC;
            Expr : TokA;
        });
        g_u.optimize(25);
        let w = g_u
            .warnings
            .iter()
            .find(|w| matches!(w, Warning::UnusedTerminals { .. }))
            .unwrap();
        assert_eq!(g_u.is_warning_allowed(w), expect_allowed);
    }

    // Range target in terminals_merged & unused_terminals
    let mut g_r = build_grammar_only(quote! {
        %tokentype char; %start Expr; %allow terminals_merged('b'-'d');
        Expr : 'a' | [ 'b'-'d' ];
    });
    g_r.optimize(25);
    let info = g_r
        .infos
        .iter()
        .find(|i| matches!(i, Info::TerminalsMerged { .. }))
        .unwrap();
    assert!(g_r.is_info_allowed(info));

    let g_ur = build_grammar_only(quote! {
        %tokentype char; %start Expr; %allow unused_terminals('b'-'d'); Expr : 'a';
    });
    assert!(
        g_ur.terminals
            .iter()
            .any(|t| matches!(t.name, TerminalName::CharRange('b', 'd')))
    );
}
