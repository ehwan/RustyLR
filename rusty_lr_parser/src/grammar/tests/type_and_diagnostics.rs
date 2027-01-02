use super::*;
use crate::error::{Info, ParseError, Warning};
use crate::terminal_info::TerminalName;

#[test]
fn empty_alternative_requires_two_bars_and_no_action_or_modifiers() {
    let source = "%tokentype char; %start S; %left '+'; S: 'a' | | 'b';";
    let grammar = build_grammar_only(source.parse().unwrap());
    let w = grammar
        .warnings
        .iter()
        .find(|w| w.name() == "empty_alternative")
        .unwrap();
    let loc = w.locations()[0];
    assert_eq!(
        &source[grammar.span_manager.get_byterange(&loc).unwrap()],
        "| |"
    );
    assert_eq!(w.suggestion(&grammar), "%allow empty_alternative(S);");
    assert_eq!(
        w.to_compile_warning(&grammar, &grammar.span_manager)
            .to_string()
            .matches("deprecated")
            .count(),
        1
    );
    let grammar = build_grammar_only(quote! {
        %tokentype char; %start S; %precedence Low;
        S: | 'a' | { } | 'b' | %prec Low | 'c' | %dprec 1 | 'd' | ;
        Empty: ;
    });
    assert!(
        !grammar
            .warnings
            .iter()
            .any(|w| w.name() == "empty_alternative")
    );
}

#[test]
fn nullable_list_item_tracks_written_occurrences_and_forward_references() {
    let source = "%tokentype char; %start A; %start B; %allow nullable_list_item(A);
        A: $sep(Item, ',', +) ($sep(Item, ',', +) 'x')!;
        B: $sep(Item, ',', +?) $sep(Item, ',') $sep(('x' Item), ',', +);
        Item: Inner; Inner: 'x'?;";
    let g = build_grammar_only(source.parse().unwrap());
    let warnings: Vec<_> = g
        .warnings
        .iter()
        .filter(|w| w.name() == "nullable_list_item")
        .collect();
    assert_eq!(warnings.len(), 3);
    for (i, w) in warnings.iter().enumerate() {
        assert_eq!(g.is_warning_allowed(w), i < 2);
        let loc = g.span_manager.get_byterange(&w.locations()[0]).unwrap();
        assert_eq!(loc.start, source.match_indices("Item").nth(i).unwrap().0);
        assert_eq!(&source[loc], "Item");
    }
    assert_eq!(warnings[2].suggestion(&g), "%allow nullable_list_item(B);");
}

#[test]
fn unused_precedence_tracks_comparisons_even_if_reports_are_hidden() {
    for mode in [quote! {}, quote! {%optimize none;}] {
        let g = build_full(quote! {
            %tokentype char; %start E; #mode
            %allow shift_reduce_conflict_resolved;
            %left '+' '-'; %precedence Unary; %right Other;
            E: E '+' E | '-' E %prec Unary | 'n';
        });
        let suggestions: Vec<_> = g
            .warnings
            .iter()
            .filter(|w| w.name() == "unused_precedence")
            .map(|w| w.suggestion(&g))
            .collect();
        assert_eq!(suggestions, ["%allow unused_precedence(Other);"]);

        // An equal non-associative level is compared but discards neither branch.
        let g = build_full(quote! {
            %tokentype char; %start E; #mode
            %allow shift_reduce_conflict('+'); %precedence '+';
            E: E '+' E | 'n';
        });
        assert!(!g.warnings.iter().any(|w| w.name() == "unused_precedence"));
    }
}

#[test]
fn unused_precedence_is_one_warning_per_level_in_declaration_order() {
    let mut g = build_full(quote! {
        %tokentype u8; %start S;
        %left b'+' b'-'; %right b'*'; %precedence Named;
        %allow unused_precedence(b'-'); %allow unused_precedence(Named);
        S: b'a' b'+' b'-' b'*' %prec Named;
    });
    // Rebuilding for state inspection must not append a second set of warnings.
    g.build_grammar_with_analysis_state(Some(0));
    let warnings: Vec<_> = g
        .warnings
        .iter()
        .filter(|w| w.name() == "unused_precedence")
        .map(|w| (w.suggestion(&g), g.is_warning_allowed(w)))
        .collect();
    assert_eq!(
        warnings,
        [
            ("%allow unused_precedence(b'+');".into(), true),
            ("%allow unused_precedence(b'*');".into(), false),
            ("%allow unused_precedence(Named);".into(), true),
        ]
    );
}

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
            quote! { Vec<char,__RustyLRAllocator> }.to_string()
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

#[test]
fn shift_reduce_labels_combine_only_actions_at_the_same_source_span() {
    let labels = |input| {
        let grammar = build_full(input);
        let conflict = grammar
            .infos
            .iter()
            .find(|info| info.is_glr_conflict())
            .unwrap();
        grammar.render_info(conflict).labels
    };

    let expr = labels(quote! {
        %tokentype char; %start Expr;
        Expr: Expr '+' Expr | 'n';
    });
    assert_eq!(expr.len(), 1);
    assert!(expr[0].is_primary);
    assert_eq!(expr[0].message, "Finish `Expr` here or read the next '+'");

    // Distinct generated rules point back to the same repetition.
    let pattern = labels(quote! {
        %tokentype char; %start Name;
        Name: .+ '.' .+;
    });
    assert_eq!(pattern.len(), 1);
    assert!(pattern[0].is_primary);
    assert_eq!(pattern[0].message, "Read '.' or finish this pattern here");

    let separate = labels(quote! {
        %optimize none; %tokentype char; %start S;
        S: 'p' 'b' 'x' | A 'b' 'y';
        A: 'p';
    });
    assert_eq!(separate.len(), 2);
    assert_ne!(separate[0].location, separate[1].location);
    assert!(
        separate
            .iter()
            .any(|l| l.is_primary && l.message == "Finish `A` here")
    );
    assert!(
        separate
            .iter()
            .any(|l| !l.is_primary && l.message == "Read 'b' here")
    );
}

#[test]
fn shift_reduce_order_stays_in_the_body_even_without_an_example() {
    let grammar = build_full(quote! {
        %optimize none; %tokentype char; %start S;
        S: 'g' 'a'+ 'a'+ | 'l' 'b'+? 'b'+;
    });
    let mut orders = Vec::new();
    for mut info in grammar.infos.iter().cloned() {
        if let Info::ShiftReduceConflictGLR {
            counterexamples, ..
        } = &mut info
        {
            counterexamples.clear();
            let report = grammar.render_info(&info);
            assert!(!report.title.contains("first"));
            orders.push(report.notes[0].clone());
        }
    }
    orders.sort();
    assert_eq!(
        orders,
        [
            "Parse order: reduce before shifting 'b'.",
            "Parse order: shift 'a' before reducing.",
        ]
    );
}

#[test]
fn reduction_examples_refer_to_the_whole_group_without_repeating_its_order() {
    let grammar = build_full(quote! {
        %optimize none; %tokentype char; %start S;
        S(i32): 'p' {{1}} | 'p' {{2}} | 'p' {{3}};
    });
    let conflict = grammar.infos.iter().find(|i| i.is_glr_conflict()).unwrap();
    let report = grammar.render_info(conflict);
    let notes = report.notes.join("\n");
    let last = notes.split_once("example (case 3)").unwrap().1;
    assert!(last.contains("Rule #2:") && last.contains("Rule #3:"));
    assert!(!last.contains("Rule #1:"));
    assert!(!notes.contains("Parse order:") && !notes.contains("Reduce to"));
}

#[test]
fn unbounded_lookahead_identifies_the_pair_in_a_larger_group() {
    let grammar = build_full(quote! {
        %optimize none; %tokentype char; %start S;
        S: A 'x' | B 'y' | C 'z';
        A: 'a' A 'b' | 'p';
        B: 'a' B 'b' | 'p';
        C: 'a' C 'b' | 'p';
    });
    let conflict = grammar.infos.iter().find(|i| i.is_glr_conflict()).unwrap();
    let notes = grammar.render_info(conflict).notes.join("\n");
    assert!(
        notes.contains("for `B` and `C`: no fixed lookahead"),
        "{notes}"
    );
    assert!(!notes.contains("Parse order:"));
}

#[test]
fn build_summaries_keep_source_labels_and_local_results() {
    let cases: &[(&str, &[(&str, &str)])] = &[
        (
            include_str!("../../../../example/diagnostics/multiple.rustylr"),
            &[
                ("ambiguous | Reduce first", "2. Shift:"),
                ("k <= 3 | A before B", "expects 'x'"),
                ("no fixed lookahead | C before D", "('a')^n"),
                (
                    "unknown (64-token limit) | F before G",
                    "prefix search reached its 64-token limit",
                ),
            ],
        ),
        (
            include_str!("../../../../example/diagnostics/sampled.rustylr"),
            &[("ambiguous", "`C`: `C('p')")],
        ),
        (
            include_str!("../../../../example/diagnostics/pruned.rustylr"),
            &[("k <= 3", "expects 'z'")],
        ),
        (
            include_str!("../../../../example/diagnostics/order.rustylr"),
            &[
                ("on 'a' | ambiguous | Shift first", "1. (shift 'a' in"),
                ("on 'b' | ambiguous | Reduce first", "1. (reduce `'b'+?"),
            ],
        ),
        (
            include_str!("../../../../example/diagnostics/grouped.rustylr"),
            &[("sampled pairs: k <= 3, k <= 2", "Lookahead (case 3)")],
        ),
        (
            include_str!("../../../../example/diagnostics/stack.rustylr"),
            &[("stack limit of 128", "128 parser stack entries")],
        ),
        (
            include_str!("../../../../example/diagnostics/end-of-input.rustylr"),
            &[("shared EOF", "end of input")],
        ),
        (
            include_str!("../../../../example/diagnostics/recovery.rustylr"),
            &[("special token", "parser-only token")],
        ),
        (
            include_str!("../../../../example/diagnostics/work-limits.rustylr"),
            &[
                ("pair work limit", "work limit for this pair"),
                ("table work limit", "shared by all conflicts"),
            ],
        ),
    ];
    for (src, expected) in cases {
        let g = build_full(src.strip_prefix("%%").unwrap().parse().unwrap());
        let diagnostics: Vec<_> = g
            .infos
            .iter()
            .filter(|i| i.is_glr_conflict())
            .map(|info| {
                let brief = g.render_build_info(info);
                let full = g.render_info(info);
                assert!(!full.format_plain(true).contains("DFS"));
                assert!(!brief.title.contains("DFS"));
                assert!(
                    full.labels
                        .iter()
                        .all(|label| !label.message.contains("DFS"))
                );
                if matches!(info, Info::ReduceReduceConflictGLR { .. }) {
                    let notes = full.notes.join("\n");
                    assert!(!notes.contains("Parse order:") && !notes.contains("Reduce to"));
                    assert!(!full.title.contains("earlier rule first"));
                }
                assert_eq!(brief.level, full.level);
                assert_eq!(brief.labels, full.labels);
                assert_eq!(brief.allow_suggestion, full.allow_suggestion);
                assert_eq!(brief.code, full.code);
                assert!(!brief.format_plain(true).contains(['\r', '\n']));
                (brief.title, full.format_plain(false))
            })
            .collect();
        for &(summary, detail) in *expected {
            assert!(
                diagnostics
                    .iter()
                    .any(|(short, long)| short.contains(summary) && long.contains(detail)),
                "{summary}: {diagnostics:?}"
            );
        }
    }
}

#[test]
fn build_reports_prioritize_visible_conflicts_and_offer_working_suppressions() {
    use DiagnosticLevel::{Help, Note, Warning};
    let mut src = include_str!("../../../../example/diagnostics/multiple.rustylr")
        .strip_prefix("%%")
        .unwrap()
        .to_string();
    for (count, level, expected) in [
        (4, Warning, "ambiguous"),
        (3, Note, "no fixed lookahead"),
        (2, Note, "unknown (64-token limit)"),
        (1, Help, "k <= 3"),
    ] {
        let mut g = build_full(src.parse().unwrap());
        // A lower-severity group may precede the first ambiguity.
        if count == 4 {
            g.infos.reverse();
        }
        let mut reports = g.render_build_conflicts(false);
        assert_eq!(reports.len(), 1);
        let report = reports.pop().unwrap();
        assert_eq!(report.level, level);
        assert!(
            report.format_build_conflict(" | ").contains(expected),
            "{}",
            report.title
        );
        if count == 4 {
            assert!(
                report
                    .title
                    .contains("4 conflict groups (1 warning, 2 notes, 1 hint)")
            );
        }
        let all = g.render_build_conflicts(true);
        assert_eq!(all.len(), count);
        assert!(all.iter().all(|d| {
            d.format_build_conflict(" | ")
                .contains(d.allow_suggestion.as_ref().unwrap())
        }));
        let allow = report.allow_suggestion.clone().unwrap();
        assert!(report.format_build_conflict(" | ").contains(&allow));
        src = format!("{allow} {src}");
    }
    let g = build_full(src.parse().unwrap());
    assert!(g.render_build_conflicts(false).is_empty());
    assert!(g.render_build_conflicts(true).is_empty());
}

#[test]
fn quantifier_order_does_not_suppress_ambiguity() {
    let g = build_full(
        include_str!("../../../../example/diagnostics/order.rustylr")
            .strip_prefix("%%")
            .unwrap()
            .parse()
            .unwrap(),
    );
    let reports = g.render_build_conflicts(true);
    assert_eq!(reports.len(), 2);
    assert!(reports.iter().all(|r| r.level == DiagnosticLevel::Warning));
    assert!(
        reports[0]
            .format_build_conflict(" | ")
            .contains("shift_reduce_conflict('a')")
    );
    assert!(
        reports[1]
            .format_build_conflict(" | ")
            .contains("shift_reduce_conflict('b')")
    );
}

#[test]
fn build_summary_recounts_after_partial_suppression() {
    for (src, count) in [
        (
            include_str!("../../../../example/diagnostics/contexts.rustylr"),
            2,
        ),
        (
            include_str!("../../../../example/diagnostics/targets.rustylr"),
            1,
        ),
    ] {
        let src = src.strip_prefix("%%").unwrap();
        let g = build_full(src.parse().unwrap());
        assert_eq!(g.render_build_conflicts(true).len(), count);
        let report = g.render_build_conflicts(false).pop().unwrap();
        assert_eq!(report.level, DiagnosticLevel::Warning);
        let fix = report.allow_suggestion.unwrap();
        assert_eq!(fix, "%allow reduce_reduce_conflict('c');");
        let g = build_full(format!("{src} {fix}").parse().unwrap());
        let reports = g.render_build_conflicts(true);
        assert_eq!(reports.len(), 1);
        assert_eq!(reports[0].level, DiagnosticLevel::Help);
        assert!(reports[0].title.contains("k <= 2"));
    }
}

#[test]
fn recursive_merge_requires_a_surviving_self_conflict() {
    for extra in [quote! {}, quote! { %optimize none; }] {
        let g = build_full(quote! {
            %tokentype char; %start E; %merge E; #extra
            %allow shift_reduce_conflict; %deny conflicts; %deny ambiguity;
            E: E ['+' '-'] E | E '*' E | 'n';
        });
        let notes: Vec<_> = g
            .infos
            .iter()
            .filter(|i| matches!(i, Info::RecursiveMerge { .. }))
            .collect();
        assert_eq!(notes.len(), 1);
        assert_eq!(notes[0].suggestion(&g), "%allow recursive_merge(E);");
        assert!(!g.is_info_allowed(notes[0]));
        let report = g.render_build_info(notes[0]);
        assert_eq!(report.level, crate::grammar::DiagnosticLevel::Note);
        let message = report.format_build_conflict(" | ");
        assert!(message.contains("parse()"));
        assert!(message.contains("remove `%merge E`"));
        assert!(message.contains("%allow recursive_merge(E);"));
        assert!(g.render_conflict_errors().is_empty());
        assert!(g.render_build_conflicts(true).is_empty());
    }

    for grammar in [
        quote! { %left '+'; %merge E; E: E '+' E | 'n'; },
        quote! { %right '+'; %merge E; E: E '+' E | 'n'; },
        quote! { %merge E; E: E E | 'n'; },
        quote! { %merge Atom; E: E '+' E | Atom; Atom: 'n'; },
    ] {
        let g = build_full(quote! { %tokentype char; %start E; #grammar });
        assert!(
            !g.infos
                .iter()
                .any(|i| matches!(i, Info::RecursiveMerge { .. }))
        );
    }
}

#[test]
fn recursive_merge_allowances_are_independent_of_conflicts() {
    for (allow, visible) in [
        (
            quote! { %allow recursive_merge(E); },
            vec!["%allow recursive_merge(F);"],
        ),
        (quote! { %allow recursive_merge; }, vec![]),
    ] {
        let g = build_full(quote! {
            %tokentype char; %start E; %start F;
            %merge E; %merge F; %deny conflicts; #allow
            E: E '+' E | 'n';
            F: F '*' F | 'x';
        });
        let notes: Vec<_> = g
            .infos
            .iter()
            .filter(|i| matches!(i, Info::RecursiveMerge { .. }) && !g.is_info_allowed(i))
            .map(|i| i.suggestion(&g))
            .collect();
        assert_eq!(notes, visible);
        assert_eq!(g.render_conflict_errors().len(), 2);
    }
}

#[test]
fn merge_requires_a_unique_nonterminal_and_an_action_for_owned_inputs() {
    for (input, expected) in [
        (
            quote! {%tokentype char; %start S; %merge S { $1 }; S(char):'s';},
            "no production positions",
        ),
        (
            quote! {%tokentype char; %start S; %merge S { let _=@1; lhs }; S(char):'s';},
            "no production positions",
        ),
        (
            quote! {%tokentype char; %start S; %merge Missing; S:'s';},
            "defined nonterminal",
        ),
        (
            quote! {%tokentype Token; %token t Token::T; %start S; %merge t; S:t;},
            "defined nonterminal",
        ),
        (
            quote! {%tokentype char; %start S; %merge S; %merge S; S:'x';},
            "duplicate",
        ),
        (
            quote! {%tokentype char; %start S; %merge S; S(_):'x';},
            "requires an action",
        ),
    ] {
        let args = Grammar::parse_args(input).unwrap();
        let Err(ParseError::InvalidMerge { message, .. }) = Grammar::from_grammar_args(args) else {
            panic!("expected merge diagnostic")
        };
        assert!(message.contains(expected), "{message}");
    }
}

#[test]
fn merge_inputs_are_live_until_the_last_observer() {
    let mut g = build_grammar_only(quote! {
        %tokentype char; %start S;
        %merge S {lhs} ; %merge A {lhs}; %merge B {rhs};
        S(char): A B! {A};
        A(_): 'a';
        B(_): 'b';
    });
    g.optimize(25);
    for name in ["S", "A", "B"] {
        let nt = &g.nonterminals[g.nonterminals_index[name]];
        assert!(nt.is_protected() && nt.ruletype.is_some());
        assert_eq!(g.merges[name].local_only, name == "B");
    }
}

#[test]
fn merge_only_value_in_optional_repetition_survives_normalization() {
    let g = build_full(quote! {
        %tokentype char; %start S;
        %merge A { lhs };
        S: A!*;
        A(char): 'a';
    });
    assert!(g.merges["A"].local_only);
    assert!(g.nonterminals[g.nonterminals_index["A"]].ruletype.is_some());
}

#[test]
fn trailing_separator_conflicts_only_when_the_boundary_overlaps() {
    let build = |suffix| {
        build_full(quote! {
            %tokentype char; %start S; %deny conflicts;
            S: '(' $sep('a', ',', *, trailing) #suffix ')';
        })
    };
    assert!(build(quote! {}).render_conflict_errors().is_empty());
    for (suffix, terminal) in [(quote! { ','? }, "','"), (quote! { 'a'? }, "'a'")] {
        let g = build(suffix);
        let reports = g.render_conflict_errors();
        assert!(
            reports
                .iter()
                .any(|r| r.format_build_conflict(" ").contains(terminal))
        );
        assert!(
            g.infos
                .iter()
                .any(|i| i.is_glr_conflict() && i.suggestion(&g).contains("shift_reduce_conflict"))
        );
    }
}

#[test]
fn inferred_results_follow_only_the_values_used_by_the_tail() {
    let g = build_grammar_only(quote! {
        %tokentype char; %start Raw; %location core::ops::Range<usize>;
        Raw(_): x='a' { let r#x = true; x } | x='b' { let x = false; r#x };
        Shadow(_): x='a' { let x=x; let y={ let x=true; x }; (y, x) };
        Recursive(_): e=Recursive '+' { let _old=e; 1u8 } | 'a' { 2u8 };
        Annotated(_): 'a' { let n: usize = f(); n };
        Pair(_): x='a' { let p=(x, @1); (p.0, @x) };
        Split(_): x='a' { let (x,y,_) = (true, x, opaque()); (x, y) };
        Unpack(_): pair=Pair { let (x,loc) = pair; (loc, x) };
        Loc(_): q=Empty { @q };
        Empty: ;
        Query(_): xs='a'+? ys='a'* { (xs.len(), ys.is_empty()) };
        Fields(_): x='a' { (x as u16, [true, false], "word", b"abcd", b'x', -2i8, 1.2f32, 'a') };
        Branch(_): x='a' { if x == 'a' { x != 'b' } else { false } };
        Cases(_): x='a' { match x { 'a' => 1u32, _ => 2u32 } };
        Mixed(_): x='a' { x as u8 } | 'b' { 0u8 };
        Reversed(_): 'a' { 0u8 } | x='b' { x as u8 };
        Maybe(_): x='a' { let y = x; let z = ::core::option::Option::Some(y); z }
                | { let absent = ::core::option::Option::None; absent };
    });
    for (name, ty) in [
        ("Raw", quote!(::core::primitive::bool)),
        ("Shadow", quote!((::core::primitive::bool, char,))),
        ("Recursive", quote!(::core::primitive::u8)),
        ("Annotated", quote!(usize)),
        ("Pair", quote!((char, core::ops::Range<usize>,))),
        ("Split", quote!((::core::primitive::bool, char,))),
        ("Unpack", quote!((core::ops::Range<usize>, char,))),
        ("Loc", quote!(core::ops::Range<usize>)),
        (
            "Query",
            quote!((::core::primitive::usize, ::core::primitive::bool,)),
        ),
        (
            "Fields",
            quote!((
                u16,
                [::core::primitive::bool; 2],
                &'static ::core::primitive::str,
                &'static [::core::primitive::u8; 4],
                ::core::primitive::u8,
                ::core::primitive::i8,
                ::core::primitive::f32,
                ::core::primitive::char,
            )),
        ),
        ("Branch", quote!(::core::primitive::bool)),
        ("Cases", quote!(::core::primitive::u32)),
        ("Mixed", quote!(::core::primitive::u8)),
        ("Reversed", quote!(::core::primitive::u8)),
        ("Maybe", quote!(::core::option::Option<char>)),
    ] {
        let actual = g.nonterminal_type(name).unwrap().0.unwrap();
        assert_eq!(
            syn::parse2::<syn::Type>(actual.clone()).unwrap(),
            syn::parse2::<syn::Type>(ty).unwrap(),
            "{name}"
        );
    }
}

#[test]
fn numeric_evidence_and_diverging_branches_do_not_require_pure_actions() {
    let g = build_grammar_only(quote! {
        %tokentype u8; %start Product;
        Product(_): x=b'a' y=b'b' { (x + y) * 3 };
        Method(_): n=Byte { n.wrapping_mul(2).saturating_add(other()?) };
        Byte(u16): b'a' { 1u16 };
        Seed(_): xs=b'a'+ { xs.into_iter().fold(1i64, |a,b| { log(b); a - b as i64 }) };
        Opt(_): v=b'a'? { (v.is_none(), v.map_or(3u32, extend)) };
        Early(_): x=b'a' { if valid(x) { x } else { return Err(bad()); } };
        Exit(_): b'a' { return Err(bad()); } | b'b' { 7u16 };
        Qualified(_): x=b'a' { if good(x) { -3i8 } else { -2i8 } };
        Total(_): n=Total b'+' d=Byte { n.wrapping_add(d) } | b'a' { 0u16 };
        Count(_): b'a' { 1u32 } | n=Count b'b' { n + 1 };
        Defaults(_): b'a' {{ 1 }} | b'b' { 2u16 };
        Floats(_): b'a' { if test() { 0.0 } else { 3.5f32 } };
        Fields(_): x=b'a' { let Token::Id(id)=read(x) else { return Err(bad()) }; id as u64 };
        Match(_): x=b'a' { match f(x) { Some(x) => x as u16, _ => 0 } };
        Names(_): x=b'a' { let (a, Some(b))=f() else { return Err(bad()) }; x + 1 };
    });
    for (name, expected) in [
        ("Product", quote!(u8)),
        ("Method", quote!(u16)),
        ("Seed", quote!(::core::primitive::i64)),
        (
            "Opt",
            quote!((::core::primitive::bool, ::core::primitive::u32,)),
        ),
        ("Early", quote!(u8)),
        ("Exit", quote!(::core::primitive::u16)),
        ("Qualified", quote!(::core::primitive::i8)),
        ("Total", quote!(::core::primitive::u16)),
        ("Count", quote!(::core::primitive::u32)),
        ("Defaults", quote!(::core::primitive::u16)),
        ("Floats", quote!(::core::primitive::f32)),
        ("Fields", quote!(u64)),
        ("Match", quote!(u16)),
        ("Names", quote!(u8)),
    ] {
        let actual = g.nonterminal_type(name).unwrap().0.unwrap();
        assert_eq!(actual.to_string(), expected.to_string(), "{name}");
    }
}

#[test]
fn recursive_results_must_preserve_the_seed_type() {
    let g = build_grammar_only(quote! {
        %tokentype char; %start Flags;
        Flags(_): x=Flags '+' { (x.0 << 1u8, !x.1) } | 'f' { (1u32, false) };
        Array(_): x=Array '+' { [x[0] + x[1usize]; 12] } | 'a' { [1u64; 12] };
        First(_): 'b' { let i=0usize; b"abc"[i] };
        Signed(_): 'a' { if cond() { -(1 + 2) } else { 3 } } | 'b' { 0i16 };
        Float(_): 'a' { -1.0 } | 'b' { 0.5f32 };
        Or(_): x='a'? { x.unwrap_or_else(|| compute()) };
        Val(_): x=Array? { x.unwrap_or_default() };
        Bit(_): 'a' { !false & true };
    });
    for (name, expected) in [
        (
            "Flags",
            quote!((::core::primitive::u32, ::core::primitive::bool,)),
        ),
        ("Array", quote!([::core::primitive::u64; 12])),
        ("First", quote!(::core::primitive::u8)),
        ("Signed", quote!(::core::primitive::i16)),
        ("Float", quote!(::core::primitive::f32)),
        ("Or", quote!(char)),
        ("Val", quote!([::core::primitive::u64; 12])),
        ("Bit", quote!(::core::primitive::bool)),
    ] {
        let actual = g.nonterminal_type(name).unwrap().0.unwrap();
        assert_eq!(actual.to_string(), expected.to_string(), "{name}");
    }
    for rules in [
        "S(_): 'a' { [1u8; 3] } | x=S '+' { [x[0]; 4] };",
        "S(_): 'a' { [1u8; SIZE] };",
        "S(_): 'a' { [1u8; 2][..] };",
        "S(_): 'a' { [1u8; 2][opaque()] };",
        "S(_): 'a' { [1u8; 2][1u32] };",
        "S(_): 'a' { !0.1f32 };",
        "S(_): 'a' { 1u8 << bad() };",
        "S(_): 'a' { -1 } | 'b' { 0u8 };",
        "S(_): 'a' { -1.0 } | 'b' { 0i32 };",
        "S(_): 'a' { let x = opaque(); x.unwrap_or(1u8) };",
        "S(_): x='a'? { let x = opaque(); x.unwrap() };",
    ] {
        assert!(
            inference_report(rules).title.starts_with("Cannot infer"),
            "{rules}"
        );
    }
}

#[test]
fn opaque_or_ambiguous_results_still_require_a_type() {
    for rhs in [
        "{ let r#x = unknown(); x }",
        "{ let x = unknown(); r#x }",
        "{ let x: _ = 1; x }",
        "{ #[cfg(any())] let x = true; x }",
        "{ let (x,) = f(); x }",
        "{ let ref x = x; x }",
        "{ let Token::Ident(x)=f() else { return Err(bad()) }; x }",
        "{ let (y, Some(x))=f() else { return Err(bad()) }; y }",
        "{ let pattern!()=f(); x }",
        "{ match f() { pattern!() => x } }",
        "{ match f() { Some(x) => x, _ => 0u8 } }",
        "{ if test() { 1 } else { 2 } }",
        "{ if test() { 1.0 } else { 2u8 } }",
        "{ if test() { 1 } else { 2.0f32 } }",
        "{ @$ }",
        "{{ 42 }}",
        "{ -1 }",
        "{ [] }",
        "{ [1u8, 2u16] }",
        "{ x as _ }",
        "{ if pred() { 1u32 } else { 1u8 } }",
        "{ if let Some(x)=f() { x } else { x } }",
        "{ match f() { Some(x) => x, _ => x } }",
        "{ match x { _ if let Some(x)=f() => ::core::option::Option::Some(x), _ => ::core::option::Option::None } }",
        "{ let x = custom(); x.len() }",
        "{ x.len() }",
        "{ x.other() }",
        "{ x + x }",
        "{ 2 + 3 }",
        "{ 1u32 + 2u8 }",
        "{ 1f32 + 2 }",
        "{ 1u32 + 2.0 }",
        "{ x.wrapping_add(1) }",
        "{ return Err(bad()); }",
        "{ let y = x; Some(y) }",
    ] {
        let rules = format!("S(_): x='a' {rhs};");
        assert!(
            inference_report(&rules).title.starts_with("Cannot infer"),
            "{rules}"
        );
    }
    for rules in [
        "S(_): xs=Custom { xs.len() }; Custom(Vec<char>): 'a' { make() };",
        "S(_): xs='a'+ { let xs=make(); xs.is_empty() };",
        "S(_): xs='a'+ { xs.capacity() };",
        "S(_): xs='a'+ { xs.into_iter().fold(0, step) };",
        "S(_): x=Custom { x + 1 }; Custom(MyNumber): 'a' { make() };",
        "S(_): x=Custom { x.into_iter().fold(0u32, step) }; Custom(Vec<char>): 'a' { make() };",
        "S(_): n=S 'x' { n + 1 } | 'a' {{ 1 }};",
        "S(_): 'a' {{ 1 }} | 'b' {{ 2 }};",
        "S(_): 'a' {{ 1 }} | 'b' { false };",
        "S(_): n=S 'x' { n + 1u8 } | 'a' { 0u16 };",
        "S(_): n=S 'x' { arbitrary(n) } | 'a' { 0u16 };",
    ] {
        assert!(
            inference_report(rules).title.starts_with("Cannot infer"),
            "{rules}"
        );
    }
    let mismatch = inference_report("S(_): n=S 'x' { (n,n) } | 'a' { 0u16 };");
    assert!(
        mismatch.title.contains("alternatives disagree"),
        "{}",
        mismatch.title
    );
}

#[test]
fn inferred_types_have_bounded_expansion_and_recursion() {
    let methods = ".wrapping_add(1)".repeat(140);
    let chain = format!("S(_): 'a' {{ 1u32{methods} }};");
    assert!(inference_report(&chain).title.contains("inference limit"));

    let mut chain = String::from("S(_): x='a' {");
    for _ in 0..40 {
        chain.push_str("let x = (x,x);");
    }
    chain.push_str("x };");
    assert!(inference_report(&chain).title.contains("inference limit"));
    let double = "let x=(x,x);".repeat(7);
    let chain = format!(
        "S(_): x=A {{ {double} x }}; A(_): x=B {{ {double} x }}; B(_): x='a' {{ {double} x }};"
    );
    assert!(inference_report(&chain).title.contains("inference limit"));

    // Even simple identity productions can double a type via a generated
    // tuple helper on each link in the chain.
    let mut helpers = String::from("S(_): V0;");
    for i in 1..=16 {
        helpers.push_str(&format!("V{}(_): (V{i} V{i})+;", i - 1));
    }
    helpers.push_str("V16(_): 'a';");
    assert!(inference_report(&helpers).title.contains("inference limit"));

    let mut options = String::from("S(_): V0;");
    for i in 1..=110 {
        options.push_str(&format!(
            "V{}(_): x=V{i} {{ ::core::option::Option::Some(x) }};",
            i - 1
        ));
    }
    options.push_str("V110(_): 'a';");
    assert!(inference_report(&options).title.contains("inference limit"));
}

#[test]
fn structural_inference_requires_known_values_and_consistent_alternatives() {
    for rules in [
        quote!(S(_): 'a' 'b' | 'c';),
        quote!(S(_): 'a' 'b' | 'c' { ($1,) };),
        quote!(S(_): 'a' { ($1,) } | 'b' {{ 0 }};),
        quote!(S(_): 'a' { ($1,) } | 'b' { ($1, $1) };),
        quote!(S(_): x='a' { let x = 1; (x,) };),
        quote!(S(_): x='a' { macro_call!(x) };),
        quote!(S(_): x='a' { Some(x) } | { None };),
        quote!(S(_): Some='a' { Some($1) };),
        quote!(S(_): x='a' { other::Some(x) };),
        quote!(S(_): { ::core::option::Option::None };),
        quote!(S(_): 'a' { ($1,) } | { ::core::option::Option::None };),
        quote!(S(_): A { (A,) }; A(_): S { (S) };),
        quote!(S(_): A { (A,) }; A: 'a';),
    ] {
        let args = Grammar::parse_args(quote!(%tokentype char; %start S; #rules)).unwrap();
        assert!(
            matches!(
                Grammar::from_grammar_args(args),
                Err(ParseError::TypeInferenceFailed(_))
            ),
            "{rules}"
        );
    }

    // The rightmost binding wins, and a positional reference still reaches
    // the previous value. Only the declared type is copied, even for aliases.
    let g = build_grammar_only(quote! {
        %tokentype char; %start S;
        S(_): x='a' x=A { (x, $1) };
        A(MyType): 'b' { make() };
    });
    assert_eq!(
        g.nonterminal_type("S").unwrap().0.unwrap().to_string(),
        quote!((MyType, char,)).to_string()
    );

    let g = build_grammar_only(quote! {
        %tokentype char; %start S;
        S(_): S 'b' { compute(S) } | 'a';
    });
    assert_eq!(
        g.nonterminal_type("S").unwrap().0.unwrap().to_string(),
        "char"
    );
}

#[test]
fn list_allocator_only_warns_on_direct_matching_list_results() {
    for rhs in [
        quote!('a'+),
        quote!('a'*),
        quote!('a'{2,4}),
        quote!($sep('a', ',', trailing)),
        quote!(x='a'+ { x } | 'b'*),
        quote!('('! A+ ')'!),
    ] {
        let g = build_grammar_only(quote! {
            %tokentype char; %start S; %allow list_allocator(S);
            S(Vec<char>): #rhs;
            A(_): 'a';
        });
        let w = g
            .warnings
            .iter()
            .find(|w| w.name() == "list_allocator")
            .unwrap();
        assert!(g.is_warning_allowed(w));
        assert!(w.short_message(&g).contains("Vec<char, $allocator>"));
    }
    for rules in [
        quote!(S(Vec<char, $allocator>): 'a'+;),
        quote!(S(Vec<char, Custom>): 'a'+;),
        quote!(S(Vec<u8>): 'a'+;),
        quote!(S(my::Vec<char>): 'a'+;),
        quote!(S(Alias): 'a'+;),
        quote!(S(Vec<char>): 'a'+ { $1.into_iter().collect() };),
        quote!(S(Vec<char>): 'a'+ | 'b' { Vec::new() };),
        quote!(S(Vec<char>): A; A(Vec<char, $allocator>): 'a'+;),
        quote!(S(Vec<char>): x=A 'b'+ { x }; A(Vec<char>): 'a' { make() };),
        quote!(S($A): 'a'+; A(Vec<char>): 'a' { make() };),
    ] {
        let g = build_grammar_only(quote!(%tokentype char; %start S; #rules));
        assert!(
            !g.warnings.iter().any(|w| w.name() == "list_allocator"),
            "{rules}"
        );
    }
}

fn inference_report(rules: &str) -> RenderedDiagnostic {
    let input = format!("%tokentype char; %start S; {rules}");
    let args = Grammar::parse_args(input.parse().unwrap()).unwrap();
    let spans = args.span_manager.clone();
    let Err((ParseError::TypeInferenceFailed(location), Some(report))) =
        Grammar::from_grammar_args_with_diagnostics(args)
    else {
        panic!("expected inference failure for {rules}")
    };
    assert_eq!(report.primary_locations(), [location]);
    assert_eq!(&input[spans.get_byterange(&location).unwrap()], "(_)");
    assert_eq!(report.level, DiagnosticLevel::Error);
    assert!(report.allow_suggestion.is_none());
    let message = report.format_plain(false);
    assert!(!message.contains("__"), "{message}");
    *report
}

#[test]
fn inference_reports_known_results_in_source_order() {
    let report = inference_report("S(_): '('! Name ')' | Name; Name(char): ['a'-'z'];");
    assert_eq!(
        report.labels[1].message,
        "alternative 1 returns `(char, char)`"
    );
    assert_eq!(report.labels[2].message, "alternative 2 returns `char`");
    assert!(report.format_plain(false).contains("`')'!`"));
    for rules in [
        "S(_): 'a' 'b' | 'b';",
        "S(_): '(' 'a' ')' | 'a';",
        "S(_): '('! 'a' r=')' | 'a';",
        "S(_): '('! 'a' ')' | 'b';",
        "S(_): '('! 'a' ']' | 'a';",
        "S(_): '('! 'a' ')' { ($2, $3) } | 'b' { ($1,) };",
    ] {
        assert!(
            !inference_report(rules)
                .format_plain(false)
                .contains("discard"),
            "{rules}"
        );
    }
}

#[test]
fn inference_distinguishes_constrained_and_diverging_alternatives_from_unknowns() {
    let report = inference_report(
        "S(_): 'a' {{ 1 }} | 'b' { 2u16 } | 'c' { return Err(e()); } | 'd' { opaque() };",
    );
    assert!(report.title.contains("Rust expression"));
    assert!(report.labels[1].message.contains("unsuffixed integer"));
    assert!(report.labels[2].message.contains("u16"));
    assert!(report.labels[3].message.contains("exits the action"));
    assert!(report.labels[4].message.contains("cannot determine"));
    let mismatch = inference_report("S(_): 'a' {{ 1 }} | 'b' { false };");
    assert!(mismatch.title.contains("alternatives disagree"));
    let floats = inference_report("S(_): 'a' { 1.0 } | 'b' { 2.0 };");
    assert!(floats.format_plain(false).contains("numeric suffix"));
    let first = inference_report("S(_): a=A b=B { a + b }; A: 'a'; B(_): B;");
    assert!(first.title.contains("carries no value"));
    let unknown = inference_report("S(_): b=B { opaque() + b }; B(_): B;");
    assert!(unknown.title.contains("Rust expression"));
}

#[test]
fn inference_traces_used_dependencies_and_distinguishes_missing_evidence() {
    let chain = "S(_): '('! Name ')' | Name; Name(_): 'x' 'y' | ['a'-'z']; Other(_): Other;";
    let report = inference_report(chain);
    assert!(report.title.contains("Name(_)"));
    assert_eq!(
        report.labels[1].message,
        "`S` needs the result type of `Name`"
    );
    assert!(report.format_plain(false).contains("(char, char)"));
    assert!(!report.format_plain(false).contains("Other"));
    let reordered = inference_report("Other(_): Other; S(_): Name; Name(_): 'x' 'y' | 'a';");
    assert!(reordered.title.contains("Other(_)"));
    let cycle = inference_report("S(_): A+; A(_): B; B(_): A;");
    assert!(cycle.title.contains("starting type"));
    assert!(cycle.format_plain(false).contains("A -> B -> A"));
    let none = inference_report("S(_): { ::core::option::Option::None };");
    assert!(none.title.contains("typed `Some`"));
    let action = inference_report("S(_): 'a' 'b' | 'c' { convert($1) };");
    assert!(action.title.contains("Rust expression"));
    assert_eq!(
        action.labels[1].message,
        "alternative 1 returns `(char, char)`"
    );
    assert!(!action.labels[2].message.contains("returns"));
    let lists = inference_report("S(_): 'x'+ 'b' | 'c';");
    assert!(lists.format_plain(false).contains("Vec<char, $allocator>"));
}

#[test]
fn inference_distinguishes_valueless_symbols_and_recursive_results() {
    let valueless = inference_report("S(_): A { (A,) }; A: 'a';");
    assert!(valueless.title.contains("carries no value"));
    let recursive = inference_report("S(_): 'a' 'b' | S;");
    assert!(recursive.format_plain(false).contains("(char, char)"));
    assert!(recursive.format_plain(false).contains("S -> S"));
    let ignored = inference_report("S(_): A 'a' { transform($2) }; A(_): A;");
    assert!(ignored.title.contains("Rust expression"));
    assert!(!ignored.format_plain(false).contains("cycle"));
}

#[test]
fn inference_keeps_the_spelling_that_prevented_a_match() {
    let report = inference_report("S(_): 'a' 'b' | Pair; Pair((char, char)): 'c' { ($1, $1) };");
    assert!(report.labels[1].message.contains("(char, char,)"));
    assert!(report.labels[2].message.contains("(char, char)"));
    assert!(report.format_plain(false).contains("spelling"));
}

#[test]
fn inference_only_suggests_discarding_a_matching_literal_delimiter() {
    for (rules, hint) in [
        ("S(_): '(' 'a' ')'! | 'a';", "'('!"),
        ("S(_): 'a' | '['! 'a' ']';", "']'!"),
        ("S(_): '{'! 'a' '}' | 'a';", "'}'!"),
    ] {
        assert!(inference_report(rules).format_plain(false).contains(hint));
    }
    let args = Grammar::parse_args(quote! {
        %tokentype u8; %start S; S(_): b'('! b'a' b')' | b'a';
    })
    .unwrap();
    let Err((_, Some(report))) = Grammar::from_grammar_args_with_diagnostics(args) else {
        panic!("expected mismatched byte tuple")
    };
    assert!(report.format_plain(false).contains("b')'!"));
}

#[test]
fn inference_does_not_treat_a_late_tuple_as_an_identity_seed() {
    let report = inference_report("S(_): B | C { foo() }; B(_): 'a' 'b'; C: 'c';");
    assert!(report.title.contains("Rust expression"));
    assert!(report.labels[1].message.contains("(char, char)"));
    let unqualified = inference_report("S(_): x='a' { Some(x) } | { None };");
    assert!(unqualified.title.contains("Rust expression"));
    assert!(!unqualified.labels[1].message.contains("returns"));
}

#[test]
fn inference_does_not_follow_a_placeholder_like_identifier_to_a_typed_rule() {
    let report = inference_report(
        "S(_): 'a' 'b' | A; A(Vec<__rustylr_placeholder_B>): 'a' { make() }; B(char): 'b';",
    );
    assert!(
        report
            .title
            .contains("an alternative has no known result type")
    );
    assert!(report.labels[1].message.contains("(char, char)"));
    assert!(!report.title.contains("Rust expression"));
    assert!(!report.format_plain(false).contains("depends on"));
}

#[test]
fn inference_uses_the_first_available_identity_in_each_round() {
    // The Rust actions and alternatives need not type-check here. Distinct
    // seed types expose exactly which identity inference chose.
    for (rules, expected) in [
        ("S(_): A | B; B(_): 'b'; A(_): X;", "usize"),
        ("B(_): 'b'; A(_): X; S(_): A | B;", "usize"),
        ("S(_): A | B; A(_): Delay; Delay(_): X; B(_): 'b';", "char"),
        ("S(_): A | B; A(_): S; B(_): 'b';", "char"),
        ("S(_): A | B; A(_): 'a' 'a'; B(_): C; C(_): 'b';", "char"),
    ] {
        let input = format!("%tokentype char; %start S; {rules} X(usize): 'x' {{ 0usize }};");
        let g = build_grammar_only(input.parse().unwrap());
        assert_eq!(
            g.nonterminal_type("S").unwrap().0.unwrap().to_string(),
            expected,
            "{rules}"
        );
    }
}

#[test]
fn inference_keeps_the_first_exact_placeholder_owner() {
    let g = build_grammar_only(quote! {
        %tokentype char; %start S;
        S(_): Alias;
        Alias($B): 'a';
        B(_): 'b' 'c';
    });
    assert_eq!(
        g.nonterminal_type("S").unwrap().0.unwrap().to_string(),
        "char"
    );
}

#[test]
fn inference_retries_nested_types_as_each_dependency_resolves() {
    let g = build_grammar_only(quote! {
        %tokentype char; %start S;
        S(_): x=Wrapper { ::core::option::Option::Some(x) }
            | { ::core::option::Option::None };
        Wrapper(($A, [$B; 2])): 'w' { make() };
        A(_): 'a' 'a';
        B(_): C;
        C(_): 'b' 'b';
    });
    let pair = quote!((char, char,));
    assert_eq!(
        g.nonterminal_type("S").unwrap().0.unwrap().to_string(),
        quote!(::core::option::Option<(#pair, [#pair; 2])>).to_string()
    );
}

#[test]
fn inference_reports_the_remaining_dependency_after_partial_substitution() {
    let report = inference_report(
        "S(_): Wrapper; Wrapper(($A, $B)): 'w' { make() }; A(_): 'a' 'a'; B(_): 'b' { opaque() };",
    );
    assert!(report.title.contains("B(_)"));
    assert!(report.title.contains("Rust expression"));
    assert_eq!(report.labels[1].message, "`S` needs the result type of `B`");
}

#[test]
fn retired_directive_is_only_a_warning_at_every_optimization_level() {
    for mode in [
        quote! {},
        quote! {%optimize none;},
        quote! {%optimize size;},
        quote! {%optimize speed;},
    ] {
        let source = quote! {
            #mode %tokentype char; %start S; %deny conflicts;
            S : 'a' A 'd' | 'b' A 'e' | 'a' B 'e' | 'b' B 'd';
            A: 'c' %dprec 2;
            B: 'c' %dprec 1;
        };
        let plain = build_full(source.clone());
        let legacy = build_full(quote! {%lalr; #source});
        assert_eq!(
            plain.emit_compiletime().to_string(),
            legacy.emit_compiletime().to_string()
        );
        assert_eq!(plain.optimization, legacy.optimization);
        let warnings: Vec<_> = legacy
            .warnings
            .iter()
            .filter(|w| w.name() == "deprecated_directive")
            .collect();
        assert_eq!(warnings.len(), 1);
        assert!(warnings[0].short_message(&legacy).contains("ignored"));
        assert!(
            !plain
                .warnings
                .iter()
                .any(|w| w.name() == "deprecated_directive")
        );
        let muted = build_full(quote! {%allow deprecated_directive; %lalr; #source});
        assert!(muted.is_warning_allowed(warnings[0]));
    }
}
