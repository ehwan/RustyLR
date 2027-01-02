use super::*;
use crate::error::{Info, ParseError};
use crate::nonterminal_info::ReduceAction;
use crate::parser::args::TableLayout;
use crate::terminal_info::TerminalName;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::nonterminal::NonTerminalType;
use rusty_lr_core::parser::state::IntermediateState;
use rusty_lr_core::parser::table::{FoldAction, IntermediateShift};

#[cfg(feature = "certificate-data")]
#[test]
fn tagged_stack_plan_records_occurrences_and_storage() {
    use serde_json::json;

    let g = build_full(quote! {
        %tokentype box Token; %start Pair; %location Span;
        %token item Token::Item(_); %token bar Token::Bar; %token other Token::Other;
        Pair(Output<Option<Token> , usize>): lhs=item bar! rhs=item { pair(lhs, rhs, @2) }
                                          | x=other { pair(x, $1, @x) };
    });
    let header = g.certificate_header();
    let (code, stack) = g.emit_compiletime_with_stack_plans();
    assert_eq!(code.to_string(), g.emit_compiletime().to_string());
    assert_eq!(g.certificate_header(), header);
    // The second action introduces a named alias for a positional read.
    let plans = stack["entries"].as_array().unwrap();
    assert_eq!(plans.len(), 1);
    let discard = json!({"bind": null, "keep": false});
    assert_eq!(
        plans[0],
        json!({
            "rule": 0, "origins": [2, 1, 0], "plan": {
                "data": [
                    {"bind": ["rhs", ["Token", true]], "keep": false},
                    discard,
                    {"bind": ["lhs", ["Token", true]], "keep": true}
                ],
                "locations": [
                    discard, {"bind": ["__rustylr_location_1", ["Span", false]], "keep": false}, discard
                ],
                "moved": false,
                "result": ["Output < Option < Token >, usize >", false],
                "conditional": false
            }
        })
    );
}

#[cfg(feature = "certificate-data")]
#[test]
fn tagged_stack_plan_keeps_spans_for_valueless_names() {
    // Marker can refer to a Rust constant. The two-token alternatives
    // prevent the grammar optimizer from replacing Marker with a token.
    let g = build_full(quote! {
        %tokentype char; %start S; %location Span;
        S(usize): Marker n='b' { Marker + n as usize }
                | n='c' Marker { Marker + n as usize + @Marker.start };
        Marker: 'a'! 'm'! | 'd'! 'q'!;
    });
    let (_, stack) = g.emit_compiletime_with_stack_plans();
    let entries = stack["entries"].as_array().unwrap();
    assert_eq!(entries.len(), 1);
    assert_eq!(entries[0]["rule"], 1);
    let plan = &entries[0]["plan"];
    assert_eq!(
        plan["data"][0],
        serde_json::json!({"bind":null, "keep":false})
    );
    assert_eq!(plan["locations"][0]["bind"][0], "__rustylr_location_Marker");
}

#[cfg(feature = "certificate-data")]
#[test]
fn tagged_stack_plans_exclude_columns_and_non_reused_slots() {
    let rules = quote! {
        %tokentype char; %start Tree;
        Tree(Node): l=Tree r=Tree '+'! { join(l,r) } | x='x' { leaf(x) };
    };
    let g = build_full(quote!(%optimize speed; #rules));
    let (code, plans) = g.emit_compiletime_with_stack_plans();
    assert!(code.to_string().contains("__typed_Tree_0"));
    assert_eq!(plans["entries"].as_array().unwrap().len(), 2);
    assert_eq!(g.emit_compiletime_with_stack_plans().1, plans);
    let plain = build_full(quote!(%optimize none; #rules));
    assert_eq!(
        plain.emit_compiletime_with_stack_plans().1["entries"],
        serde_json::json!([])
    );
}

#[test]
fn shift_reduce_order_and_codegen_validity() {
    use rusty_lr_core::production::ShiftReduceOrder;

    let g_simple = build_grammar_only(quote! {
        %tokentype Token; %start Expr; %token a Token::A(_);
        Expr(i32) : a {{ 1 }};
    });
    let code = g_simple.emit_fixture();
    assert!(syn::parse2::<syn::File>(code.clone()).is_ok());
    assert!(code.to_string().contains("Empty"));

    let mut grammar = build_grammar_only(quote! {
        %tokentype char; %start S;
        S : Rep 'a' | Unit;
        Rep : 'a' | 'a' Rep;
        Unit : 'b';
    });
    let rep_idx = grammar.nonterminals_index["Rep"];
    grammar.nonterminals[rep_idx].rules[0].shift_reduce_order = Some(ShiftReduceOrder::ShiftFirst);
    let unit_idx = grammar.nonterminals_index["Unit"];
    grammar.nonterminals[unit_idx].rules[0].shift_reduce_order =
        Some(ShiftReduceOrder::ReduceFirst);
    grammar.optimize(10);
    assert!(grammar.nonterminals_index.contains_key("Unit"));
    grammar.builder = grammar.create_builder().unwrap();
    grammar.build_grammar();

    let a_term = grammar.terminals_index[&TerminalName::CharRange('a', 'a')];
    let a_class = grammar.terminal_class_id[a_term];
    let a_sym = TerminalSymbol::Terminal(a_class);
    assert!(
        grammar
            .states
            .iter()
            .any(|s| s.shift_first_terms.binary_search(&a_sym).is_ok())
    );
    let emitted = grammar.emit_compiletime().to_string();
    let packed = ((a_class as u32) | (1u32 << 31)).to_string();
    assert!(emitted.contains(&packed) && emitted.contains("ShiftThenReduce"));
}

#[test]
fn identity_unit_reduce_emission_and_bypass() {
    let build_no_opt_pass = |input: proc_macro2::TokenStream| {
        let mut grammar = build_grammar_only(input);
        grammar.builder = grammar.create_builder().unwrap();
        grammar.build_grammar();
        grammar
    };

    // Issue #90: Statement -> LetStatement keeps its reduce function
    let g_keep = build_no_opt_pass(quote! {
        %tokentype Token; %start Program;
        %token LET Token::Let; %token IDENT Token::Ident(_); %token SEMI Token::Semi;
        Program(Vec<Statement>) : statements=Statement* { statements };
        Statement(Statement) : SEMI! { Statement::Empty } | statement=LetStatement { statement };
        LetStatement(LetStatement) : LET! name=IDENT SEMI! {
            let Token::Ident(name) = name else { unreachable!() };
            Statement::Let(name)
        };
    });
    let code_keep = g_keep.emit_fixture().to_string();
    assert!(code_keep.contains("fn reduce_Statement_1"));
    assert!(code_keep.contains("2usize => Self :: reduce_Statement_1"));

    // Matching type can be bypassed unless %optimize none;
    let g_bypass = build_no_opt_pass(quote! {
        %tokentype Token; %start Program; %token ITEM Token::Item(_);
        Program(Node) : item=Item { item };
        Item(Node) : ITEM { Node };
    });
    let code_bypass = g_bypass.emit_fixture().to_string();
    assert!(!code_bypass.contains("fn reduce_Program_0"));

    let g_noopt = build_full(quote! {
        %optimize none; %tokentype Token; %start Program; %token ITEM Token::Item(_);
        Program(Node) : item=Item { item };
        Item(Node) : ITEM { Node };
    });
    assert!(!g_noopt.optimize);
    let code_noopt = g_noopt.emit_compiletime().to_string();
    assert!(code_noopt.contains("fn reduce_Program_0"));
    assert!(code_noopt.contains("0usize => Self :: reduce_Program_0"));
}

#[test]
fn glr_epsilon_self_loop_expansion_and_errors() {
    let rules = quote! {
        %optimize none; %tokentype char; %start Expr;
        Expr(Ast) : 't' { Ast::True } | '!'? left=Expr '&' right=Expr { Ast::And(Box::new(left), Box::new(right)) };
    };
    let suppressed = build_full(quote! { %allow optional_expanded(Expr); #rules });
    let expansion = suppressed
        .infos
        .iter()
        .find(|i| matches!(i, Info::GlrOptionalExpanded { .. }))
        .unwrap();
    assert!(suppressed.is_info_allowed(expansion));

    let mut g = build_grammar_only(rules);
    g.builder = g.create_builder().unwrap();
    let exp = g
        .infos
        .iter()
        .find_map(|i| match i {
            Info::GlrOptionalExpanded { before, after, .. } => Some((before, after)),
            _ => None,
        })
        .unwrap();
    assert_eq!(exp.0, "Expr -> '!'? Expr '&' Expr");
    assert_eq!(
        exp.1,
        &vec![
            "Expr -> Expr '&' Expr".to_string(),
            "Expr -> '!' Expr '&' Expr".to_string()
        ]
    );
    g.build_grammar();

    let mut used_opt = build_grammar_only(quote! {
        %tokentype char; %start Expr;
        Expr(Ast) : 't' { Ast::True } | opt='!'? left=Expr '&' right=Expr { let _ = opt; Ast::And(Box::new(left), Box::new(right)) };
    });
    used_opt.optimize(25);
    assert!(matches!(
        used_opt.create_builder(),
        Err(ParseError::GlrNullableReduceCycle { ref nullable_rule, ref reason, ref help, .. })
        if nullable_rule == "'!'? ->" && reason.contains("`opt`") && help.contains("Rewrite")
    ));

    let mut star = build_grammar_only(quote! {
        %tokentype char; %start Expr;
        Expr(Ast) : 't' { Ast::True } | '!'* left=Expr '&' right=Expr { Ast::And(Box::new(left), Box::new(right)) };
    });
    star.optimize(25);
    assert!(matches!(
        star.create_builder(),
        Err(ParseError::GlrNullableReduceCycle { ref reason, ref help, .. })
        if reason.contains("zero-or-more repetition helper") && help.contains("non-empty list helper")
    ));
}

#[test]
fn linear_shift_chain_topologies_and_nooptim() {
    let make_linear = |term: usize, target: usize, push: bool| IntermediateState {
        shift_goto_map_term: vec![(
            TerminalSymbol::Terminal(term),
            IntermediateShift::new(target, push),
        )],
        shift_goto_map_nonterm: vec![],
        reduce_map: vec![],
        shift_first_terms: vec![],
        chain: None,
        ruleset: vec![],
    };
    let states = vec![
        IntermediateState {
            shift_goto_map_term: vec![(
                TerminalSymbol::VirtualStart(0),
                IntermediateShift::new(1, false),
            )],
            shift_goto_map_nonterm: vec![],
            reduce_map: vec![],
            shift_first_terms: vec![],
            chain: None,
            ruleset: vec![],
        },
        IntermediateState {
            shift_goto_map_term: vec![
                (
                    TerminalSymbol::Terminal(0),
                    IntermediateShift::new(2, false),
                ),
                (
                    TerminalSymbol::Terminal(9),
                    IntermediateShift::new(4, false),
                ),
            ],
            shift_goto_map_nonterm: vec![],
            reduce_map: vec![],
            shift_first_terms: vec![],
            chain: None,
            ruleset: vec![],
        },
        make_linear(1, 3, true),
        make_linear(2, 4, false),
        make_linear(3, 5, false),
        make_linear(4, 6, true),
        IntermediateState {
            shift_goto_map_term: vec![],
            shift_goto_map_nonterm: vec![],
            reduce_map: vec![],
            shift_first_terms: vec![],
            chain: None,
            ruleset: vec![],
        },
        make_linear(5, 8, false),
        make_linear(6, 7, true),
    ];
    let compressed = Grammar::compress_linear_shift_chains(states);
    assert_eq!(compressed.len(), 6);
    assert!(compressed[0].chain.is_none() && compressed[1].chain.is_none());
    let ca = compressed[2].chain.as_ref().unwrap();
    assert_eq!(
        ca.steps,
        vec![
            (TerminalSymbol::Terminal(1), true),
            (TerminalSymbol::Terminal(2), false)
        ]
    );
    assert_eq!(ca.target, 3);
    assert!(compressed[2].shift_goto_map_term.is_empty());
    let cb = compressed[3].chain.as_ref().unwrap();
    assert_eq!(
        cb.steps,
        vec![
            (TerminalSymbol::Terminal(3), false),
            (TerminalSymbol::Terminal(4), true)
        ]
    );
    assert_eq!(cb.target, 4);
    let cc = compressed[5].chain.as_ref().unwrap();
    assert_eq!(
        cc.steps,
        vec![
            (TerminalSymbol::Terminal(5), false),
            (TerminalSymbol::Terminal(6), true)
        ]
    );
    assert_eq!(cc.target, 5);

    let opt = build_full(quote! { %tokentype char; %start S; S : "true" | "false" | "null"; });
    let noopt = build_full(
        quote! { %optimize none; %tokentype char; %start S; S : "true" | "false" | "null"; },
    );
    assert!(opt.states.iter().any(|s| s.chain.is_some()));
    assert!(noopt.states.iter().all(|s| s.chain.is_none()));
    assert!(opt.states.len() < noopt.states.len());
    assert!(
        opt.emit_compiletime()
            .to_string()
            .contains("const HAS_CHAINS : bool = true")
    );
    assert!(
        noopt
            .emit_compiletime()
            .to_string()
            .contains("const HAS_CHAINS : bool = false")
    );
}

#[test]
fn pattern_desugaring_structured_actions_and_ident_lookup() {
    use crate::nonterminal_info::Rule;
    use crate::parser::location::{Located, Location};
    use crate::symbol::MappedSymbol;

    for input in [
        quote! {
            %tokentype char; %start Root;
            Root : 'a'+ 'b'* 'c'? ('d' 'e') ('f' 'g'! 'h') ('i'! 'j') $sep('k', ',', +) $sep('l', ',', *);
        },
        quote! {
            %tokentype char; %start Root;
            Root : 'a'+ 'b'* 'c'? $sep('d', ',', +) $sep('e', ',', *);
        },
    ] {
        let g = build_grammar_only(input);
        for nt in g.nonterminals.iter().filter(|nt| nt.is_auto_generated()) {
            for r in &nt.rules {
                if let Some(a) = &r.reduce_action {
                    assert!(!a.is_custom() && a.is_pure_pattern());
                }
            }
        }
    }

    let make_tok = |name: Option<&str>| MappedSymbol {
        symbol: rusty_lr_core::Symbol::Terminal(TerminalSymbol::Terminal(0)),
        mapto: name.map(|s| Located::new(s.to_string(), Location::CallSite)),
        location: Location::CallSite,
        reduce_action_chains: Vec::new(),
    };
    let make_rule = |tokens, reduce_action| Rule {
        tokens,
        reduce_action,
        separator_location: Location::CallSite,
        prec: None,
        dprec: None,
        shift_reduce_order: None,
        #[cfg(feature = "playground-bindings")]
        syntax: Default::default(),
        is_used: true,
    };
    let vp = make_rule(
        vec![
            make_tok(Some("acc")),
            make_tok(None),
            make_tok(Some("item")),
        ],
        Some(ReduceAction::VecPush {
            vec_idx: 0,
            elem_idx: 2,
        }),
    );
    assert!(vp.reduce_action_contains_ident("acc") && vp.reduce_action_contains_ident("item"));
    assert!(!vp.reduce_action_contains_ident("__rustylr_data_1"));

    let tuple = make_rule(
        vec![make_tok(None), make_tok(Some("mid")), make_tok(None)],
        Some(ReduceAction::Tuple(vec![0, 2])),
    );
    assert!(tuple.reduce_action_contains_ident("__rustylr_data_0"));
    assert!(!tuple.reduce_action_contains_ident("mid"));
    assert!(tuple.reduce_action_contains_ident("__rustylr_data_2"));
}

#[test]
fn reduce_only_state_bypass_push_safety_hardening() {
    use crate::parser::location::{Located, Location};
    use rusty_lr_core::production::{Precedence, ShiftReduceOrder};

    let mut g = build_grammar_only(quote! {
        %tokentype char; %start Root;
        Root : Valueless | SameType | DiffType;
        Valueless : 'a'!;
        SameType(char) : x='a' { x };
        DiffType(usize) : x='a' { x as usize };
    });
    for c in &mut g.terminal_classes {
        c.data_used = true;
    }
    let val_idx = g.nonterminals_index["Valueless"];
    let same_idx = g.nonterminals_index["SameType"];
    let diff_idx = g.nonterminals_index["DiffType"];
    let val_rule = g.nonterminals[val_idx].rules[0].clone();
    let same_rule = g.nonterminals[same_idx].rules[0].clone();

    assert_eq!(
        g.reduce_only_state_bypass_push(val_idx, &val_rule),
        Some(false)
    );
    g.nonterminals[val_idx].ruletype = Some(quote! { () });
    assert_eq!(g.reduce_only_state_bypass_push(val_idx, &val_rule), None);
    g.nonterminals[val_idx].ruletype = None;

    assert!(matches!(
        same_rule.reduce_action,
        Some(ReduceAction::Identity(0))
    ));
    assert_eq!(
        g.reduce_only_state_bypass_push(same_idx, &same_rule),
        Some(true)
    );

    let mut diff_rule = g.nonterminals[diff_idx].rules[0].clone();
    diff_rule.reduce_action = Some(ReduceAction::Identity(0));
    assert_eq!(g.reduce_only_state_bypass_push(diff_idx, &diff_rule), None);

    let mut chained = same_rule.clone();
    chained.tokens[0].reduce_action_chains.push(0);
    assert_eq!(g.reduce_only_state_bypass_push(same_idx, &chained), None);

    let mut with_prec = same_rule.clone();
    with_prec.prec = Some(Located::new(Precedence::Fixed(1), Location::CallSite));
    assert_eq!(g.reduce_only_state_bypass_push(same_idx, &with_prec), None);

    let mut with_dprec = same_rule.clone();
    with_dprec.dprec = Some(Located::new(1, Location::CallSite));
    assert_eq!(g.reduce_only_state_bypass_push(same_idx, &with_dprec), None);

    let mut with_order = same_rule.clone();
    with_order.shift_reduce_order = Some(ShiftReduceOrder::ShiftFirst);
    assert_eq!(g.reduce_only_state_bypass_push(same_idx, &with_order), None);

    for action in [
        ReduceAction::VecInit(0),
        ReduceAction::VecPush {
            vec_idx: 0,
            elem_idx: 0,
        },
        ReduceAction::VecEmpty,
        ReduceAction::OptionSome(0),
        ReduceAction::OptionNone,
        ReduceAction::Tuple(vec![0]),
        ReduceAction::new_custom(quote! { x }),
    ] {
        let mut r = same_rule.clone();
        r.reduce_action = Some(action);
        assert_eq!(g.reduce_only_state_bypass_push(same_idx, &r), None);
    }
}

fn collect_folds(g: &Grammar) -> Vec<FoldAction> {
    g.states
        .iter()
        .flat_map(|s| {
            s.shift_goto_map_term
                .iter()
                .map(|(_, t)| t.fold)
                .chain(s.shift_goto_map_nonterm.iter().map(|(_, t)| t.fold))
        })
        .filter(|f| *f != FoldAction::None)
        .collect()
}

#[test]
fn pattern_reduce_folding_and_codegen() {
    let opt = build_full(quote! {
        %tokentype char; %start Root;
        Root(usize)
            : '1' xs='a'+ ';' { xs.len() }
            | '2' xs=$sep('a', ',', +) ';' { xs.len() }
            | '3' x='a'? ';' { usize::from(x.is_some()) }
            | '4' 'b'+ ';' {{ 0 }}
            ;
    });
    let noopt = build_full(quote! {
        %optimize none; %tokentype char; %start Root;
        Root(usize)
            : '1' xs='a'+ ';' { xs.len() }
            | '2' xs=$sep('a', ',', +) ';' { xs.len() }
            | '3' x='a'? ';' { usize::from(x.is_some()) }
            | '4' 'b'+ ';' {{ 0 }}
            ;
    });
    let folds = collect_folds(&opt);
    assert!(folds.iter().any(|f| matches!(f, FoldAction::Init { .. })));
    assert!(
        folds
            .iter()
            .any(|f| matches!(f, FoldAction::AppendLoop { pop_extra: 0, .. }))
    );
    assert!(
        folds
            .iter()
            .any(|f| matches!(f, FoldAction::AppendLoop { pop_extra: 1, .. }))
    );
    assert!(
        folds
            .iter()
            .any(|f| matches!(f, FoldAction::AppendEmptyLoop { pop_extra: 0, .. }))
    );
    assert!(opt.states.len() < noopt.states.len());
    assert!(collect_folds(&noopt).is_empty());
    let opt_code = opt.emit_compiletime().to_string();
    assert!(
        opt_code.contains("fn fold_init")
            && opt_code.contains("fn fold_append")
            && opt_code.contains("const HAS_TERMINAL_FOLDS : bool = true")
    );
    let noopt_code = noopt.emit_compiletime().to_string();
    assert!(
        !noopt_code.contains("fn fold_init")
            && noopt_code.contains("const HAS_TERMINAL_FOLDS : bool = false")
    );
}

// Start with a real separated-list loop. Exercise the optimizer on the
// two broken inputs directly, in addition to rejecting bad output in Lean.
#[test]
fn append_fold_requires_lookahead_coverage_and_no_separator_recovery() {
    let mut g = build_full(quote! {
        %tokentype char; %start Root;
        Root(usize) : xs=$sep('a', ',', +) ';' { xs.len() } | 'x' {{ 0 }};
    });
    let start = g.nonterminals_index[utils::AUGMENTED_NAME];
    let mut d = rusty_lr_core::builder::DiagnosticCollector::metadata_only();
    let mut rows: Vec<IntermediateState<_, _>> = g
        .builder
        .build(start, &mut d)
        .unwrap()
        .states
        .into_iter()
        .map(Into::into)
        .collect();
    for row in &mut rows {
        for (symbol, edge) in &mut row.shift_goto_map_term {
            if let TerminalSymbol::Terminal(i) = *symbol {
                edge.push = g.terminal_classes[i].data_used;
            }
        }
    }
    let mut folded = rows.clone();
    g.fold_pattern_reduce_states(&mut folded);
    let (source, index) = folded
        .iter()
        .enumerate()
        .find_map(|(i, row)| {
            row.shift_goto_map_term
                .iter()
                .position(|(_, edge)| {
                    matches!(edge.fold, FoldAction::AppendLoop { pop_extra: 1, .. })
                })
                .map(|j| (i, j))
        })
        .expect("expected a separated append");
    let target = rows[source].shift_goto_map_term[index].1.state;
    for recovery in [false, true] {
        let mut changed = rows.clone();
        if recovery {
            g.error_used = true;
            let shifts = &mut changed[source].shift_goto_map_term;
            shifts.push((TerminalSymbol::Error, IntermediateShift::new(0, false)));
            shifts.sort_by_key(|(t, _)| *t);
        } else {
            let rule = changed[target].reduce_map[0].1[0];
            changed[target].reduce_map = vec![(TerminalSymbol::VirtualStart(99), vec![rule])];
        }
        g.fold_pattern_reduce_states(&mut changed);
        assert_eq!(
            changed[source].shift_goto_map_term[index].1.fold,
            FoldAction::None
        );
    }
}

#[test]
fn linear_shift_chain_protects_folded_shifts_and_coexists() {
    let make_state = |term: usize, shift: IntermediateShift<usize>| IntermediateState {
        shift_goto_map_term: vec![(TerminalSymbol::Terminal(term), shift)],
        shift_goto_map_nonterm: vec![],
        reduce_map: vec![],
        shift_first_terms: vec![],
        chain: None,
        ruleset: vec![],
    };
    for fold in [
        FoldAction::Init { rule: 1 },
        FoldAction::InitEmpty { rule: 4 },
        FoldAction::AppendLoop {
            rule: 2,
            pop_extra: 2,
        },
        FoldAction::AppendEmptyLoop {
            rule: 3,
            pop_extra: 2,
        },
    ] {
        let states = vec![
            IntermediateState {
                shift_goto_map_term: vec![(
                    TerminalSymbol::VirtualStart(0),
                    IntermediateShift::new(1, false),
                )],
                shift_goto_map_nonterm: vec![],
                reduce_map: vec![],
                shift_first_terms: vec![],
                chain: None,
                ruleset: vec![],
            },
            make_state(0, IntermediateShift::new(2, false)),
            make_state(1, IntermediateShift::new(3, true)),
            make_state(2, IntermediateShift::new(4, false)),
            make_state(3, IntermediateShift::with_fold(5, true, fold)),
            IntermediateState {
                shift_goto_map_term: vec![],
                shift_goto_map_nonterm: vec![],
                reduce_map: vec![],
                shift_first_terms: vec![],
                chain: None,
                ruleset: vec![],
            },
        ];
        let compressed = Grammar::compress_linear_shift_chains(states);
        assert_eq!(compressed.len(), 5);
        assert!(compressed[3].chain.is_none());
        assert_eq!(
            compressed[3].shift_goto_map_term,
            vec![(
                TerminalSymbol::Terminal(3),
                IntermediateShift::with_fold(4, true, fold)
            )]
        );
    }

    let opt = build_full(quote! {
        %tokentype char; %start Root;
        LitChain(char): "key" c='w' { c };
        Abc: "abc";
        Root(usize)
            : "run" 'r'!+ ';' {{ 0 }}
            | "begin" xs=$sep('x', "->", +) "end" { xs.len() }
            | "sep3" xs=$sep('y', "==>", +) "done" { xs.len() }
            | "kw" xs=LitChain+ ';' { xs.len() }
            | "loop" Abc+ ';' {{ 0 }}
            ;
    });
    assert!(opt.states.iter().any(|s| s.chain.is_some()));
    assert!(!collect_folds(&opt).is_empty());
    for s in opt.states.iter().filter(|s| s.chain.is_some()) {
        assert!(
            s.shift_goto_map_term.is_empty()
                && s.shift_goto_map_nonterm.is_empty()
                && s.reduce_map.is_empty()
        );
    }
    let code = opt.emit_compiletime().to_string();
    assert!(
        code.contains("const HAS_CHAINS : bool = true")
            && code.contains("const HAS_TERMINAL_FOLDS : bool = true")
    );
}

#[test]
fn valueless_repetitions_plus_left_vs_plus_right() {
    let opt = build_full(quote! {
        %tokentype char; %start Root;
        Elem : '(' 'a' ')';
        Root : '1' 'a'!+ ';' | '2' 'a'!* ';' | '3' Elem+ ';' | '4' Elem* ';'
             | '5' $sep('a'!, ',', +) ';' | '6' $sep('a'!, ':', *) ';'
             | '7' $sep(Elem, ',', +) ';' | '8' $sep(Elem, ':', *) ';';
    });
    let noopt = build_full(quote! {
        %optimize none; %tokentype char; %start Root;
        Elem : '(' 'a' ')';
        Root : '1' 'a'!+ ';' | '2' 'a'!* ';' | '3' Elem+ ';' | '4' Elem* ';'
             | '5' $sep('a'!, ',', +) ';' | '6' $sep('a'!, ':', *) ';'
             | '7' $sep(Elem, ',', +) ';' | '8' $sep(Elem, ':', *) ';';
    });
    assert!(
        noopt
            .nonterminals
            .iter()
            .any(|nt| nt.nonterm_type == Some(NonTerminalType::PlusRight))
    );
    assert!(
        !noopt
            .nonterminals
            .iter()
            .any(|nt| nt.nonterm_type == Some(NonTerminalType::PlusLeft))
    );
    assert!(
        !opt.nonterminals
            .iter()
            .any(|nt| nt.nonterm_type == Some(NonTerminalType::PlusRight))
    );
    assert!(
        opt.nonterminals
            .iter()
            .any(|nt| nt.nonterm_type == Some(NonTerminalType::PlusLeft))
    );

    let folds = collect_folds(&opt);
    assert!(
        folds
            .iter()
            .any(|f| matches!(f, FoldAction::InitEmpty { .. }))
    );
    assert!(
        folds
            .iter()
            .any(|f| matches!(f, FoldAction::AppendEmptyLoop { pop_extra: 0, .. }))
    );
    assert!(
        folds
            .iter()
            .any(|f| matches!(f, FoldAction::AppendEmptyLoop { pop_extra: 1, .. }))
    );
    assert!(opt.states.len() < noopt.states.len());
    assert!(collect_folds(&noopt).is_empty());
    let code = opt.emit_compiletime().to_string();
    assert!(!code.contains("fn fold_init") && !code.contains("fn fold_append"));
    assert!(
        code.contains("const HAS_TERMINAL_FOLDS : bool = true")
            && !code.contains("shift_nonterm_folds")
    );
}

#[test]
fn u8_and_char_lut_emission_and_u16_widening() {
    let mut u8_g = build_full(quote! {
        %tokentype u8; %start Root;
        Digit : [b'0'-b'9']; Alpha : [b'a'-b'z'];
        Root : b'\x00' Digit+ b'+' Alpha+ b'\xff' | b"true";
    });
    let u8_code = u8_g.emit_compiletime().to_string();
    assert!(u8_code.contains("static BYTE_TO_CLASS : [u8 ; 256]"));
    assert!(u8_code.contains("Self :: from_usize (BYTE_TO_CLASS [* terminal as usize] as usize)"));

    let lut_prefix = "static BYTE_TO_CLASS : [u8 ; 256] = [";
    let start = u8_code.find(lut_prefix).unwrap() + lut_prefix.len();
    let end = u8_code[start..].find(']').unwrap() + start;
    let lut: Vec<usize> = u8_code[start..end]
        .split(',')
        .map(|e| e.trim().trim_end_matches("u8").parse::<usize>().unwrap())
        .collect();
    assert_eq!(lut.len(), 256);
    assert_eq!(lut[0x01], u8_g.other_terminal_class_id);
    assert_ne!(lut[0x00], u8_g.other_terminal_class_id);
    assert_ne!(lut[0xff], u8_g.other_terminal_class_id);

    while u8_g.terminal_classes.len() < 256 {
        u8_g.terminal_classes.push(TerminalClassDefinition {
            terminals: Vec::new(),
            multiterm_counter: 0,
            ranges: Vec::new(),
            data_used: false,
        });
    }
    assert!(
        u8_g.emit_fixture()
            .to_string()
            .contains("static BYTE_TO_CLASS : [u8 ; 256]")
    );
    u8_g.terminal_classes.push(TerminalClassDefinition {
        terminals: Vec::new(),
        multiterm_counter: 0,
        ranges: Vec::new(),
        data_used: false,
    });
    assert!(
        u8_g.emit_fixture()
            .to_string()
            .contains("static BYTE_TO_CLASS : [u16 ; 256]")
    );

    let mut char_g = build_full(quote! {
        %tokentype char; %start Root;
        Digit : ['0'-'9']; Alpha : ['a'-'z'];
        Root : Digit+ '+' Alpha+;
    });
    let char_code = char_g.emit_compiletime().to_string();
    assert!(!char_code.contains("BYTE_TO_CLASS"));
    assert!(char_code.contains("static ASCII_TO_CLASS : [u8 ; 128]"));
    assert!(!char_code.contains("match terminal"));

    let uni_code = build_full(quote! {
        %tokentype char; %start Root;
        Digit : ['0'-'9']; Hangul : ['가'-'힣']; Mixed : ['a'-'é'];
        Root : Digit Hangul Mixed;
    })
    .emit_compiletime()
    .to_string();
    assert!(
        uni_code.contains("static ASCII_TO_CLASS : [u8 ; 128]")
            && uni_code.contains("match terminal")
    );

    while char_g.terminal_classes.len() < 257 {
        char_g.terminal_classes.push(TerminalClassDefinition {
            terminals: Vec::new(),
            multiterm_counter: 0,
            ranges: Vec::new(),
            data_used: false,
        });
    }
    assert!(
        char_g
            .emit_fixture()
            .to_string()
            .contains("static ASCII_TO_CLASS : [u16 ; 128]")
    );
}

#[test]
fn per_transition_push_and_noop_reduce_deduplication() {
    let collect_a_pushes = |g: &Grammar| -> Vec<bool> {
        let a_class = g
            .terminal_classes
            .iter()
            .enumerate()
            .find(|(id, def)| {
                *id != g.other_terminal_class_id
                    && def
                        .ranges
                        .iter()
                        .any(|&(s, e)| (b'a' as u32) >= s && (b'a' as u32) <= e)
            })
            .map(|(id, _)| id)
            .unwrap();
        let mut pushes = Vec::new();
        for s in &g.states {
            for (t, target) in &s.shift_goto_map_term {
                if *t == TerminalSymbol::Terminal(a_class) {
                    pushes.push(target.push);
                }
            }
            if let Some(chain) = &s.chain {
                for &(t, push) in &chain.steps {
                    if t == TerminalSymbol::Terminal(a_class) {
                        pushes.push(push);
                    }
                }
            }
        }
        pushes
    };

    let opt = build_full(
        quote! { %tokentype u8; %start Root; Root(u8) : b'k' x=b'a' { x } | b'd' b'a' {{ 0 }}; },
    );
    let noopt = build_full(
        quote! { %optimize none; %tokentype u8; %start Root; Root(u8) : b'k' x=b'a' { x } | b'd' b'a' {{ 0 }}; },
    );
    let opt_p = collect_a_pushes(&opt);
    assert!(opt_p.contains(&true) && opt_p.contains(&false));
    let noopt_p = collect_a_pushes(&noopt);
    assert!(!noopt_p.is_empty() && noopt_p.iter().all(|&p| p));
    assert!(
        opt.emit_compiletime()
            .to_string()
            .contains("| & __Data :: < __RustyLRAllocator > :: Empty")
    );

    let g = build_full(quote! {
        %tokentype u8; %start Root;
        Root(usize) : b'v' xs=b'a'+ { xs.len() } | b'o' opt=b'a'? { usize::from(opt.is_some()) }
                    | b't' pair=(b'a' b'c') { (pair.0 + pair.1) as usize } | b'd' b'a' {{ 0 }};
    });
    let p = collect_a_pushes(&g);
    assert!(p.contains(&true) && p.contains(&false));

    // No-op reduce deduplication by RHS length
    let dedup = build_full(quote! {
        %optimize none; %tokentype u8; %start Root;
        Root : EmptyA | EmptyB | UnitA | UnitB | PairA | PairB | WithAction | Valued;
        EmptyA : ; EmptyB : ; UnitA : b'x'; UnitB : b'y'; PairA : b'a' b'b'; PairB : b'c' b'd';
        WithAction : b'e' b'f' { check()?; };
        Valued(u8) : v=b'v' { v };
    });
    let code = dedup.emit_compiletime().to_string();
    for skipped in [
        "fn reduce_EmptyA_0",
        "fn reduce_EmptyB_0",
        "fn reduce_UnitA_0",
        "fn reduce_UnitB_0",
        "fn reduce_PairA_0",
        "fn reduce_PairB_0",
    ] {
        assert!(!code.contains(skipped));
    }
    assert!(
        code.contains("# [inline] fn reduce_WithAction_0")
            && code.contains("# [inline] fn reduce_Valued_0")
    );
    assert!(code.contains("data_stack . push_value (Self :: Empty) ?"));

    // A final unit action is still chained into the immediately following
    // parent reduction, even when the parent has no action of its own.
    let chained = build_full(quote! {
        %tokentype u8; %start Root;
        Root : b'(' Step; Step : b'z' { check()?; };
    })
    .emit_compiletime()
    .to_string();
    assert!(chained.contains("fn reduce_Root_0") && chained.contains("custom_reduce_action_0"));
}

#[test]
fn conflict_capability_uses_final_action_cells() {
    let has_conflicts = |rules| {
        let code = build_full(rules).emit_compiletime().to_string();
        code.contains("const HAS_CONFLICTS : bool = true")
    };
    // Even one possible reduction is a choice when a shift shares its cell.
    assert!(has_conflicts(quote! {
        %tokentype char; %start E;
        E : E '+' E | 'n';
    }));
    assert!(!has_conflicts(quote! {
        %tokentype char; %start E; %left '+';
        E : E '+' E | 'n';
    }));
    // This grammar has no competing shifts, only two reductions at EOF.
    assert!(has_conflicts(quote! {
        %optimize none; %tokentype char; %start S;
        S : A | B; A : 'a'; B : 'a';
    }));
}

#[test]
fn sparse_ranks_share_key_sets_and_count_conflicts_once() {
    use TerminalSymbol::*;
    let mut g = build_full(quote! { %tokentype char; %start S; S : 'a'; });
    g.resolved_layout = ResolvedTableLayout::SparseFlat;
    let shift = IntermediateShift::new(0, false);
    let width = g.terminal_classes.len() + 3;
    // The action kind and target may differ even when every key is shared.
    for (i, state) in g.states.iter_mut().enumerate() {
        state.shift_goto_map_term = vec![
            (Terminal(0), shift),
            (Error, shift),
            (VirtualStart(0), shift),
        ];
        state.reduce_map = vec![(Eof, vec![0])];
        if i == 0 {
            state.reduce_map.insert(0, (Error, vec![0]));
        }
    }
    let (offsets, ranks) = g.sparse_terminal_ranks().unwrap();
    assert_eq!(offsets, vec![0; g.states.len()]);
    assert_eq!(ranks.len(), width);
    assert_eq!(ranks[0], 0);
    assert!(ranks[1..width - 3].iter().all(|&r| r == u8::MAX));
    assert_eq!(&ranks[width - 3..], &[1, 2, 3]);
    assert!(g.emit_fixture().to_string().contains("ranks : Some"));

    // One occupied cell per state cannot amortize the offsets.
    for state in &mut g.states {
        state.shift_goto_map_term.clear();
        state.reduce_map = vec![(Eof, vec![0])];
    }
    assert!(g.sparse_terminal_ranks().is_none());
}

#[test]
fn sparse_rank_width_and_offset_limits() {
    use TerminalSymbol::*;
    let mut g = build_full(quote! { %tokentype char; %start S; S : 'a'; });
    g.resolved_layout = ResolvedTableLayout::SparseFlat;
    // 252 ordinary classes plus error, EOF and one virtual start.
    let empty_class = || TerminalClassDefinition {
        terminals: Vec::new(),
        multiterm_counter: 0,
        ranges: Vec::new(),
        data_used: false,
    };
    g.terminal_classes.resize_with(252, empty_class);
    // Vary the first nine keys to produce distinct, densely populated rows.
    // The storage budget must not be the reason the index is rejected.
    let row = |mask: usize| IntermediateState {
        shift_goto_map_term: (0..252)
            .filter(|&i| i >= 9 || mask & (1 << i) == 0)
            .map(Terminal)
            .chain([Error, Eof, VirtualStart(0)])
            .map(|term| (term, IntermediateShift::new(0, false)))
            .collect(),
        shift_goto_map_nonterm: vec![],
        reduce_map: vec![],
        shift_first_terms: vec![],
        chain: None,
        ruleset: vec![],
    };

    g.states = vec![row(0), row(1)];
    let (offsets, ranks) = g.sparse_terminal_ranks().unwrap();
    assert_eq!(ranks[254], 254);
    assert_eq!(ranks[offsets[1] as usize], u8::MAX);
    g.terminal_classes.push(empty_class());
    assert!(g.sparse_terminal_ranks().is_none());
    g.terminal_classes.pop();

    // 257 distinct maps exactly fill the 65,535-byte payload. Another
    // reference to an existing map still fits, but a new map must fall back.
    g.states.extend((2..257).map(row));
    g.states.push(row(256));
    let (offsets, ranks) = g.sparse_terminal_ranks().unwrap();
    assert_eq!(ranks.len(), u16::MAX as usize);
    assert_eq!(offsets[256], 256 * 255);
    assert_eq!(offsets[257], offsets[256]);
    g.states.push(row(257));
    assert!(g.sparse_terminal_ranks().is_none());
}

#[test]
fn all_layouts_are_static_and_only_lossless_cells_are_shared() {
    let shares_direct = |parser: proc_macro2::TokenStream| {
        let code = parser.to_string();
        let packed = code.contains("PackedActions <");
        assert!(code.contains("StaticTables <"));
        assert_eq!(
            code.contains("const __ROWS"),
            code.contains("const DIRECT :")
        );
        assert_ne!(packed, code.contains("FlatActions <"));
        assert!(!code.contains("OnceLock") && !code.contains("IntermediateTables"));
        packed
    };
    let mut g = build_full(quote! { %tokentype u8; %start S; S : b'a'!+ b"hello"; });
    assert!(shares_direct(g.emit_compiletime()));
    g.layout = TableLayout::Sparse;
    g.resolved_layout = g.resolve_table_layout();
    assert!(!shares_direct(g.emit_compiletime()));
    assert!(
        g.explain_optimization()
            .contains("SparseFlat plus separate packed direct tables (explicit layout)")
    );

    // Zero is a missing packed goto, even though the decoded layout can
    // distinguish a non-pushing transition to state zero from a miss.
    g.layout = TableLayout::Auto;
    g.states[0].shift_goto_map_nonterm = vec![(0, IntermediateShift::new(0, false))];
    g.resolved_layout = g.resolve_table_layout();
    assert!(!shares_direct(g.emit_fixture()));
    #[cfg(feature = "verification-tests")]
    assert!(
        g.verify_emission().is_err(),
        "a hand-edited state has no valid compression witness"
    );
    assert!(g.explain_optimization().contains("goto zero would be lost"));
    for input in [
        quote! { %tokentype u8; %start S; S : S b'+' S | b'a'; },
        quote! { %tokentype u8; %start S; S : b'a' | error; },
        quote! { %optimize size; %tokentype u8; %start S; S : b'a'; },
        quote! { %optimize none; %tokentype u8; %start S; S : b'a'; },
    ] {
        assert!(!shares_direct(build_full(input).emit_compiletime()));
    }
}

#[test]
fn table_layout_selection_repr_and_capability_consts() {
    let mut g = build_full(quote! { %tokentype u8; %start Root; Root : b'a'!+ b"hello"; });
    g.resolved_layout = ResolvedTableLayout::SparseFlat;
    let sc = g.emit_compiletime().to_string();
    assert!(sc.contains("# [repr (u8)] pub enum TerminalClasses"));
    assert!(sc.contains("# [repr (u8)] pub enum NonTerminals"));
    assert!(
        sc.contains("const HAS_CHAINS : bool = true")
            && sc.contains("const HAS_TERMINAL_FOLDS : bool = true")
    );

    for dense in [
        ResolvedTableLayout::DenseFlat,
        ResolvedTableLayout::DirectDense,
    ] {
        g.resolved_layout = dense;
        assert!(g.sparse_terminal_ranks().is_none());
        let dc = g.emit_compiletime().to_string();
        assert!(dc.contains("# [repr (usize)] pub enum TerminalClasses"));
        assert!(dc.contains("# [repr (usize)] pub enum NonTerminals"));
    }
    g.resolved_layout = ResolvedTableLayout::DirectDense;
    assert!(g.emit_compiletime().to_string().contains("PackedActions <"));

    g.resolved_layout = ResolvedTableLayout::SparseFlat;
    while g.terminal_classes.len() < 260 {
        g.terminal_classes.push(TerminalClassDefinition {
            terminals: Vec::new(),
            multiterm_counter: 0,
            ranges: Vec::new(),
            data_used: false,
        });
    }
    assert!(
        g.emit_fixture()
            .to_string()
            .contains("# [repr (u16)] pub enum TerminalClasses")
    );

    assert!(g.sparse_terminal_ranks().is_none());

    let plain =
        build_full(quote! { %optimize none; %tokentype u8; %start Root; Root : b'a' b'b'; })
            .emit_compiletime()
            .to_string();
    assert!(
        plain.contains("const HAS_CONFLICTS : bool = false")
            && plain.contains("const HAS_CHAINS : bool = false")
            && plain.contains("const HAS_TERMINAL_FOLDS : bool = false")
            && plain.contains("const ELIDE_NOOP_LOCATION_STACK : bool = <")
    );

    // 3-tier layout selection
    let build_layout =
        |input: proc_macro2::TokenStream, layout: TableLayout, dense_limit: usize| {
            let mut args = Grammar::parse_args(input).unwrap();
            args.layout = layout;
            args.dense_limit = dense_limit;
            let mut gr = Grammar::from_grammar_args(args).unwrap();
            gr.optimize(100);
            gr.builder = gr.create_builder().unwrap();
            gr.build_grammar();
            gr
        };

    assert_eq!(
        build_layout(
            quote! { %tokentype u8; %start Root; Root : b'a' b'b'; },
            TableLayout::Auto,
            32_768
        )
        .resolved_layout,
        ResolvedTableLayout::DirectDense
    );
    assert_eq!(
        build_layout(
            quote! { %tokentype u8; %start Root; Root : b'a' b'b'; },
            TableLayout::Sparse,
            32_768
        )
        .resolved_layout,
        ResolvedTableLayout::SparseFlat
    );
    assert_ne!(
        build_layout(
            quote! { %tokentype u8; %start Root; Root : b'a' b'b'; },
            TableLayout::Auto,
            0
        )
        .resolved_layout,
        ResolvedTableLayout::DirectDense
    );

    let mut rules = proc_macro2::TokenStream::new();
    let mut alts = proc_macro2::TokenStream::new();
    for i in 0u8..40 {
        let b1 = proc_macro2::Literal::byte_character(b'!' + i);
        let b2 = proc_macro2::Literal::byte_character(b'I' + i);
        let nt = quote::format_ident!("R{}", i);
        rules.extend(quote! { #nt : #b1 #b2; });
        if i > 0 {
            alts.extend(quote! { | });
        }
        alts.extend(quote! { #nt });
    }
    let large = quote! { %optimize none; %tokentype u8; %start Root; #rules Root : #alts; };
    assert_eq!(
        build_layout(large.clone(), TableLayout::Dense, 32_768).resolved_layout,
        ResolvedTableLayout::DenseFlat
    );
    assert_ne!(
        build_layout(large, TableLayout::Auto, 32_768).resolved_layout,
        ResolvedTableLayout::DirectDense
    );
}

#[test]
fn grammar_ir_unit_chain_positional_pruning_and_pure_terminal_merge() {
    // (a) Positional `$1` and `@1` in an eliminated unit rule, plus mixed-binding guard.
    let g_pos = build_full(quote! {
        %tokentype char; %location std::ops::Range<usize>; %start Root;
        Root(usize) : w=Wrap { w };
        Wrap(usize) : 'a' { ($1 as usize) + @1.start };
    });
    assert!(!g_pos.nonterminals_index.contains_key("Wrap"));
    assert_eq!(g_pos.custom_reduce_actions.len(), 1);
    assert_eq!(
        g_pos.custom_reduce_actions[0]
            .input_type
            .as_ref()
            .map(|(n, _)| n.as_str()),
        Some("__rustylr_data_0")
    );
    assert_eq!(
        g_pos.custom_reduce_actions[0].input_location.as_deref(),
        Some("__rustylr_location_0")
    );
    let pos_code = g_pos.emit_compiletime();
    assert!(syn::parse2::<syn::File>(pos_code.clone()).is_ok());
    let pos_str = pos_code.to_string();
    assert!(
        pos_str.contains("mut __rustylr_data_0") && pos_str.contains("mut __rustylr_location_0")
    );

    let g_mixed = build_full(quote! {
        %tokentype char; %start Root;
        Root(usize) : w=Wrap { w };
        Wrap(usize) : a='a' { ($1 as usize) + (a as usize) };
    });
    assert!(g_mixed.nonterminals_index.contains_key("Wrap"));

    // (b) Transitive 3-hop unit chain (`A -> B -> C -> 'a'`) eliminated in a single optimize(1) pass.
    let mut g_chain = build_grammar_only(quote! {
        %tokentype char; %start Root;
        Root(usize) : a=A { a };
        A(usize) : b=B { b + 1 };
        B(usize) : c=C { c + 2 };
        C(usize) : lookahead='a' { lookahead as usize };
    });
    g_chain.optimize(1);
    assert!(!g_chain.nonterminals_index.contains_key("A"));
    assert!(!g_chain.nonterminals_index.contains_key("B"));
    assert!(!g_chain.nonterminals_index.contains_key("C"));
    let root_idx = g_chain.nonterminals_index["Root"];
    let chains = &g_chain.nonterminals[root_idx].rules[0].tokens[0].reduce_action_chains;
    assert_eq!(chains.len(), 3);
    // Bottom-up execution order: C -> B -> A
    assert!(
        g_chain.custom_reduce_actions[chains[0]]
            .body
            .body
            .to_string()
            .contains("lookahead")
    );
    assert!(
        g_chain.custom_reduce_actions[chains[1]]
            .body
            .body
            .to_string()
            .contains("c + 2")
    );
    assert!(
        g_chain.custom_reduce_actions[chains[2]]
            .body
            .body
            .to_string()
            .contains("b + 1")
    );

    // (c) Dead custom_reduce_actions pruning when a %dprec-shadowed rule is marked unused.
    let g_dead_action = build_full(quote! {
        %tokentype char; %start Root;
        Root(usize) : A {{ 1 }} | B {{ 2 }};
        A(usize) : 'a' 'b' %dprec 2 { 1 };
        B(usize) : 'a' u=Unit %dprec 1 { u };
        Unit(usize) : ch='b' { ch as usize };
    });
    assert!(g_dead_action.custom_reduce_actions.is_empty());
    let dead_code = g_dead_action.emit_compiletime();
    assert!(syn::parse2::<syn::File>(dead_code.clone()).is_ok());
    assert!(!dead_code.to_string().contains("custom_reduce_action_0"));

    // (d) Pure pattern action (`Tuple`) terminal merging + data_used preservation.
    let g_pure = build_full(quote! {
        %tokentype char; %start Root;
        Root((char, char)) : p=('a' 'x' | 'b' 'x') { p };
    });
    let a_class = g_pure.terminal_class_id[g_pure.get_terminal_index_from_char('a')];
    let b_class = g_pure.terminal_class_id[g_pure.get_terminal_index_from_char('b')];
    assert_eq!(a_class, b_class);
    assert!(g_pure.terminal_classes[a_class].data_used);

    // (e) Post-pruning data liveness refresh strips ruletype observed only by pruned dead rule,
    //     without duplicating UnusedNonTermData warnings across pre- and post-loop passes.
    let g_refresh = build_full(quote! {
        %tokentype char; %start Root;
        Root(usize) : Helper 'x' AlwaysUnused 'y' {{ 0 }};
        Dead(usize) : h=Helper 'z' { h };
        Helper(usize) : 'a' ch='b' { ch as usize };
        AlwaysUnused(usize) : 'c' ch='d' { ch as usize };
    });
    let helper_idx = g_refresh.nonterminals_index["Helper"];
    let always_idx = g_refresh.nonterminals_index["AlwaysUnused"];
    assert!(g_refresh.nonterminals[helper_idx].ruletype.is_none());
    assert!(g_refresh.nonterminals[always_idx].ruletype.is_none());
    let unused_helper_warnings = g_refresh
        .warnings
        .iter()
        .filter(|w| matches!(w, crate::error::Warning::UnusedNonTermData { nonterm_name } if nonterm_name.value() == "Helper"))
        .count();
    let unused_always_warnings = g_refresh
        .warnings
        .iter()
        .filter(|w| matches!(w, crate::error::Warning::UnusedNonTermData { nonterm_name } if nonterm_name.value() == "AlwaysUnused"))
        .count();
    assert_eq!(unused_helper_warnings, 1);
    assert_eq!(unused_always_warnings, 1);
}

#[test]
fn inlining_retains_only_observable_unit_boundaries() {
    let g = build_full(quote! {
        %tokentype char; %start S;
        S: 'p' X 'b' | 'q' Y 'b' | 'r' Z;
        X: Alias;
        Y: Alias;
        Alias: Inner;
        Inner: 'a' { check()?; };
        Z: 'a' { check_other()?; };
    });

    // The same 'a' is safe in disjoint contexts. Both paths through
    // Alias must run the inner action before shifting 'b'.
    for name in ["Inner", "Z"] {
        assert!(!g.nonterminals_index.contains_key(name), "{name}");
    }
    let action_count = |name: &str| {
        let nt = &g.nonterminals[g.nonterminals_index[name]];
        nt.rules
            .iter()
            .flat_map(|r| &r.tokens)
            .map(|t| t.reduce_action_chains.len())
            .sum::<usize>()
    };
    assert_eq!(action_count("S"), 1);
    for name in ["X", "Y"] {
        assert_eq!(action_count(name), 1);
    }
}

#[test]
fn terminal_merging_preserves_safe_subsets_and_disjoint_reductions() {
    let g = build_full(quote! {
        %tokentype char; %start S; %start Other;
        S: 'a' | 'b' | 'z' 'a' | 'z' 'b' | 'z' 'c' | 'c' | 'z' S { () };
        Other: 'm' | 'q' Pair | 'x' 't' | 'n';
        Pair: 'j' 'k';
    });
    let class = |ch| g.terminal_class_id[g.get_terminal_index_from_char(ch)];
    assert_eq!(class('a'), class('b'));
    assert_ne!(class('a'), class('c'));
    assert_eq!(class('m'), class('n'));
}

#[test]
fn minimization_preserves_action_boundaries_and_unions_diagnostic_items() {
    use rusty_lr_core::production::LR0ItemRef;

    let make_state = |term_shifts: Vec<(TerminalSymbol<usize>, IntermediateShift<usize>)>,
                      nonterm_shifts: Vec<(usize, IntermediateShift<usize>)>,
                      reduce_map: Vec<(TerminalSymbol<usize>, Vec<usize>)>,
                      shift_first_terms: Vec<TerminalSymbol<usize>>,
                      ruleset: Vec<LR0ItemRef>| {
        IntermediateState {
            shift_goto_map_term: term_shifts,
            shift_goto_map_nonterm: nonterm_shifts,
            reduce_map,
            shift_first_terms,
            chain: None,
            ruleset,
        }
    };

    // Two bisimilar states (1 and 2) converge to identical target state 3 and reduce identically.
    let states = vec![
        make_state(
            vec![
                (TerminalSymbol::Terminal(0), IntermediateShift::new(1, true)),
                (TerminalSymbol::Terminal(1), IntermediateShift::new(2, true)),
            ],
            vec![],
            vec![],
            vec![],
            vec![],
        ),
        make_state(
            vec![(
                TerminalSymbol::Terminal(2),
                IntermediateShift::new(3, false),
            )],
            vec![],
            vec![(TerminalSymbol::Eof, vec![0])],
            vec![],
            vec![LR0ItemRef {
                production_idx: 0,
                dot: 1,
            }],
        ),
        make_state(
            vec![(
                TerminalSymbol::Terminal(2),
                IntermediateShift::new(3, false),
            )],
            vec![],
            vec![(TerminalSymbol::Eof, vec![0])],
            vec![],
            vec![LR0ItemRef {
                production_idx: 1,
                dot: 1,
            }],
        ),
        make_state(
            vec![],
            vec![],
            vec![(TerminalSymbol::Eof, vec![2])],
            vec![],
            vec![],
        ),
    ];

    let minimized = Grammar::minimize_equivalent_states(states);
    assert_eq!(minimized.len(), 3);
    // Diagnostic items are outside the logical row certificate.
    let merged = minimized[0].shift_goto_map_term[0].1.state;
    assert_eq!(minimized[merged].ruleset.len(), 2);

    // Exercise the minimizer itself on near-identical rows. Real grammars
    // need not put all these distinctions in the same candidate class.
    let t = TerminalSymbol::Terminal(0);
    let base = make_state(
        vec![(t, IntermediateShift::new(1, true))],
        vec![],
        vec![(TerminalSymbol::Eof, vec![0])],
        vec![],
        vec![],
    );
    // The identical root must remain a singleton.
    let mut guarded = vec![base; 6];
    guarded[2].shift_goto_map_term[0].1.push = false;
    guarded[3].shift_goto_map_term[0].1.fold = FoldAction::Init { rule: 0 };
    guarded[4].shift_first_terms.push(t);
    guarded[5].reduce_map[0].1[0] = 1;
    assert_eq!(Grammar::minimize_equivalent_states(guarded).len(), 6);
}

#[test]
fn glr_terminal_repetition_folds_check_conflicts() {
    let build = |body: proc_macro2::TokenStream| {
        build_full(quote! {
            %tokentype char; %start S; #body
        })
    };
    let safe = build(quote! {S: 'a'!+? ';';});
    assert_eq!(safe.glr_foldable.len(), 1);
    let folds = collect_folds(&safe);
    assert!(
        folds
            .iter()
            .any(|f| matches!(f, FoldAction::InitEmpty { .. }))
    );
    assert!(
        folds
            .iter()
            .any(|f| matches!(f, FoldAction::AppendEmptyLoop { pop_extra: 0, .. }))
    );
    assert!(
        safe.emit_compiletime()
            .to_string()
            .contains("HAS_TERMINAL_FOLDS : bool = true")
    );
    let mixed = build(quote! {
        S: 's' 'a'!+ ';' | 'l' 'b'!+? 'b' | 'g' 'c'!+ 'c'
         | 'x' 'd'!+ 'e' | 'x' 'd' 'd' 'f';
    });
    // 'd' only conflicts after rotation. Restoring it must keep 'a' eligible.
    assert_eq!(mixed.glr_foldable.len(), 1);
    assert_eq!(
        mixed.nonterminals[*mixed.glr_foldable.first().unwrap()].pretty_name,
        "'a'+"
    );
    assert!(
        collect_folds(&mixed)
            .iter()
            .any(|f| matches!(f, FoldAction::AppendEmptyLoop { .. }))
    );
    let resolved = build(quote! {
        %left '+';
        S: 's' 'a'!+ ';' | Expr;
        Expr: Expr '+' Expr | 'x';
    });
    assert_eq!(resolved.glr_foldable.len(), 1);
    // A precedence decision removes the shift into this helper from the state.
    let resolved_entry = build(quote! {
        %left 'a';
        S: 'p' 'q' 'a'!+ ';' | Alt 'a' 'x';
        Alt: 'p' 'q' %prec 'a';
    });
    assert!(resolved_entry.glr_foldable.is_empty());
    assert!(
        resolved_entry
            .explain_optimization()
            .contains("conflict resolved by precedence")
    );
    for body in [
        quote! { %location std::ops::Range<usize>; S:'a'!+ ';' | error ';'; },
        quote! { %location ::core::ops::Range<u32>; S:'a'!* ';'; },
        quote! {%location std::ops::Range<MyIndex>; S:'a'!+ ';';},
        quote! {%location custom::Range<usize>; S:'a'!+ ';';},
        quote! { S:'a'!+ ';' | 'b' error ';'; },
    ] {
        let g = build(body.clone());
        assert!(
            collect_folds(&g)
                .iter()
                .any(|f| matches!(f, FoldAction::AppendEmptyLoop { .. })),
            "{body}"
        );
    }
    for body in [
        quote! {%optimize none; S:'a'!+ ';';},
        quote! {S:'a'!+ ';' | 'a' error ';';},
        quote! {S:'a'!+ error ';';},
        quote! {S:'a'!+ 'a';},
        quote! {S:'a'!+? 'a';},
        // The original grammar shifts the second 'a' in both alternatives.
        // Left recursion would require a premature reduction after the first.
        quote! {S:'a'!+ 'b' | 'a' 'a' 'c';},
    ] {
        let g = build(body.clone());
        assert!(g.glr_foldable.is_empty(), "{body}");
        assert!(collect_folds(&g).is_empty());
        assert!(
            g.nonterminals
                .iter()
                .any(|nt| nt.nonterm_type == Some(NonTerminalType::PlusRight)
                    && nt.rules[0].shift_reduce_order.is_some()),
            "{body}"
        );
    }
}

#[test]
fn glr_nonterminal_repetitions_require_safe_items_and_boundaries() {
    use NonTerminalType::{PlusLeft, PlusRight};
    let build = |body| build_full(quote! {%tokentype char; %start S; #body});
    for body in [
        quote! {Item: '(' ')'; S: Item+ ';';},
        quote! {Item: '(' ')'; S: Item*? ';';},
        quote! {%location custom::Span; Item: '(' ')'; S: Item+ ';';},
        quote! {Item: '(' ')'; S: $sep(Item, ',', *) ';';},
        quote! {Item: '(' ')' { check()?; }; S: Item+ ';';},
    ] {
        let g = build(body.clone());
        assert!(
            g.nonterminals
                .iter()
                .any(|n| n.nonterm_type == Some(PlusLeft)),
            "{body}"
        );
        assert!(g.glr_foldable.is_empty(), "{body}");
        assert!(collect_folds(&g).is_empty(), "{body}");
    }
    for body in [
        quote! {%optimize none; Item: '(' ')'; S: Item+ ';';},
        quote! {Item: '(' ')'; S: Item+ Item+ ';';},
        quote! {Item: '(' ')'; S: Item+ ';' | Item error ';';},
        // Only the trial table would have a conflict on '('.
        quote! {%deny conflicts; Item: '(' ')'; S: Item+ 'x' | Item '(' 'y';},
        // The separator guarantees progress but Item can still be empty.
        quote! {Item: | '(' ')'; S: $sep(Item, ',', +) ';';},
        quote! {Item(usize): '(' ')' {{ 1 }}; S(usize): Item!+ ';' {{ 0 }} | 'x' v=Item { v };},
    ] {
        let g = build(body.clone());
        assert!(
            g.nonterminals
                .iter()
                .any(|n| n.nonterm_type == Some(PlusRight)
                    && n.rules[0].shift_reduce_order.is_some()),
            "{body}"
        );
    }
}

#[test]
fn planned_list_folds_are_local_to_eligible_nonterminal_rules() {
    let build = |body| build_full(quote! {%tokentype char; %start S; #body});
    for (body, valued, extra) in [
        (
            quote! { %location custom::Span; Item(usize): '(' ')' {{1}}; S(Vec<usize>): xs=Item+ ';' {xs}; },
            true,
            0,
        ),
        (quote! {Item: '(' ')'; S: Item+ ';';}, false, 0),
        (quote! {Item: '(' ')'; S: $sep(Item, ',', *) ';';}, false, 1),
        (
            quote! {Item: '(' ')'; S: $sep(Item, ',', *, trailing) ';';},
            false,
            1,
        ),
        (
            quote! {Item(usize): '(' ')' {{1}}; S(Vec<usize>): xs=$sep(Item, ',', +, trailing) ';' {xs};},
            true,
            1,
        ),
        (
            quote! {Item(usize): '(' ')' {{1}}; S(Vec<usize>): xs=Item+ ';' {xs};},
            true,
            0,
        ),
        (
            quote! {Item(usize): '(' ')' {{1}}; S(Vec<usize>): xs=$sep(Item, ',', +) ';' {xs};},
            true,
            1,
        ),
    ] {
        let g = build(body);
        let folds: Vec<_> = (0..g.builder.rules.len())
            .filter_map(|id| {
                let (nt, local) = g.rule_id_to_indices(id).unwrap();
                g.planned_list_fold(nt, &g.nonterminals[nt].rules[local], id)
            })
            .collect();
        let plan = g.list_fold_plan();
        assert_eq!(plan.rules.len(), g.builder.rules.len());
        assert_eq!(
            plan.rules
                .iter()
                .copied()
                .filter(|f| f.rule().is_some())
                .collect::<Vec<_>>(),
            folds
        );
        assert_eq!(folds.len(), 2);
        assert!(folds.iter().any(|f| match f {
            FoldAction::Init { .. } => valued,
            FoldAction::InitEmpty { .. } => !valued,
            _ => false,
        }));
        assert!(folds.iter().any(|f| match f {
            FoldAction::AppendLoop { pop_extra, .. } => valued && *pop_extra == extra,
            FoldAction::AppendEmptyLoop { pop_extra, .. } => !valued && *pop_extra == extra,
            _ => false,
        }));
        let code = g.emit_compiletime().to_string();
        assert!(code.contains("fn planned_list_fold"));
        assert!(code.contains("const HAS_LIST_FOLDS"));
        assert_eq!(code.contains("fn fold_append"), valued);
        assert!(collect_folds(&g).is_empty());
    }
    for body in [
        quote! { S: 'a'!+ ';'; },
        quote! { S: Item ';'; Item: '(' ')'; },
        quote! { %optimize none; Item(usize): '(' ')' {{1}}; S(Vec<usize>): xs=Item+ ';' {xs}; },
        quote! { Item(usize): {0} | '(' ')' {{1}}; S(Vec<usize>): xs=$sep(Item, ',', +) ';' {xs}; },
        // Unit elimination transfers the custom action to the list rule.
        quote! { Item(usize): Inner { validate()? }; Inner: '(' ')'; S(Vec<usize>): xs=Item+ ';' {xs}; },
    ] {
        let g = build(body.clone());
        let code = g.emit_compiletime().to_string();
        assert!(
            g.list_fold_plan()
                .rules
                .iter()
                .all(|f| *f == FoldAction::None)
        );
        assert!(!code.contains("fn planned_list_fold"), "{body}");
        assert!(!code.contains("const HAS_LIST_FOLDS"), "{body}");
    }
}

#[test]
fn glr_nonterminal_lists_append_in_place_only_with_optimizations() {
    for (mode, expected) in [(quote! {}, true), (quote! {%optimize none;}, false)] {
        let grammar = build_full(quote! {
            #mode %tokentype char; %start S;
            S(Vec<String>): items=$sep(Item, ',', +) { items };
            Item(String): '(' c=['a'-'z'] ')' { c.to_string() };
        });
        let code = grammar.emit_compiletime();
        assert_eq!(code.to_string().contains("__rustylr_items"), expected);
        syn::parse2::<syn::File>(code).unwrap();
    }
}

#[test]
fn productivity_pruning_retains_conflict_winners() {
    use crate::error::Warning;

    for (rules, keep) in [
        (
            quote! { S: A 't' | B 't' | X 't' Dead | 'z';
            A: 'p'; B: 'p'; X: 'p' %dprec 2; },
            true,
        ),
        (
            quote! { %right 't'; S: A 't' | B 't' | 'p' 't' Dead | 'z';
            A: 'p' %prec 't'; B: 'p' %prec 't'; },
            true,
        ),
        (quote! { S: 'p' 't' Dead | 'z'; }, false),
    ] {
        // The extra unit forces another fixed-point iteration.
        let grammar = build_full(quote! {
            %tokentype char; %start S; %start Control;
            #rules
            Dead: 'z' Dead;
            Control: Unit 'c';
            Unit: 'u';
        });
        assert_eq!(grammar.nonterminals_index.contains_key("Dead"), keep);
        assert_eq!(
            grammar
                .warnings
                .iter()
                .filter(|w| matches!(w,
                    Warning::NonTermUnproductive { nonterm_name } if nonterm_name.value() == "Dead"
                ))
                .count(),
            1
        );
    }
}

#[test]
fn unproductive_starts_are_invalid_before_optimization() {
    for opt in [quote! {}, quote! {%optimize none;}] {
        for body in [
            quote! {A:A;},
            quote! {A:B C; B:A; C: ;},
            quote! {%start Other; Other:'x'; A:A;},
        ] {
            let args = Grammar::parse_args(quote! {
                %tokentype char; #opt %start A; #body
            })
            .unwrap();
            let mut grammar = Grammar::from_grammar_args(args).unwrap();
            grammar.optimize(25);
            assert!(matches!(grammar.create_builder(),
                    Err(ParseError::UnproductiveStart { name, .. }) if name=="A"));
        }
        build_full(quote! {%tokentype char; #opt %start A; A: B B; B: ;});
    }
}

#[test]
fn reduction_cycles_require_a_common_lookahead_and_surviving_actions() {
    for opt in [quote! {}, quote! {%optimize none;}] {
        let build = |body: proc_macro2::TokenStream| {
            let mut g = build_grammar_only(quote! {
                %tokentype char; %start S; #opt #body
            });
            g.optimize(25);
            g.create_builder().map(|_| ())
        };
        for body in [
            quote! {S:A; A:A | 'x';},
            quote! {A:A | 'x'; S:A;},
            quote! {S:A; A:A B | 'x'; B: ;},
            quote! {S:X; X:A Y 'x' | 'p'; Y:B X 'y' | 'q'; A: ; B: ;},
            quote! {S:A; A:B C | 'x'; B:A; C: ;},
            quote! {S:A %dprec 1; A:A %dprec 2 | 'x';},
            quote! {S:A 'y'; A:B | 'x'; B:A;},
        ] {
            assert!(
                matches!(build(body.clone()), Err(ParseError::ReductionCycle { .. })),
                "{body}"
            );
        }
        build(quote! {S:A %dprec 2; A:A %dprec 1 | 'x';}).unwrap();
        build(quote! {S:A; A:A 'x' | ;}).unwrap();
        build(quote! {S:A; A:'x' A | ;}).unwrap();
        build(quote! {S:A | B; A:'x'; B:'x';}).unwrap();
        build(quote! {S:A | 'x'; A:A;}).unwrap();
        let err = build(quote! {S:A; A:B | 'x'; B:A;}).unwrap_err();
        assert!(err.short_message().contains("B -> A"));
    }
}

#[test]
fn nullable_prefix_can_force_stack_growth_after_precedence_resolution() {
    let mut g = build_grammar_only(quote! {
        %tokentype char; %start S; %left 'p';
        S:X; X:A X 'x' | 'p'; A: %prec 'p';
    });
    g.optimize(25);
    assert!(matches!(
        g.create_builder(),
        Err(ParseError::GlrNullableReduceCycle { .. })
    ));
}

#[test]
fn optimization_policy_in_grammars() {
    use crate::Optimization;
    let size = build_full(quote! { %optimize size; %tokentype char; %start Root; Root: 'x'; });
    assert_eq!(size.optimization, Optimization::Size);
    assert_eq!(size.resolved_layout, ResolvedTableLayout::SparseFlat);
    let default = build_grammar_only(quote! { %tokentype char; %start Root; Root: 'x'; });
    assert_eq!(default.optimization, Optimization::Balanced);
    assert!(
        Grammar::parse_args(quote! { %optimize fast; %tokentype char; %start Root; Root: 'x'; })
            .map_or(true, |args| !args.error_recovered.is_empty())
    );
}

#[test]
fn nonempty_reductions_can_reuse_the_first_semantic_slot() {
    let generate = |options: proc_macro2::TokenStream| {
        build_full(quote! {
            #options
            %tokentype char;
            %start Root;
            Root(String): a='a' b='b' { format!("{}{}", a, b) } | { String::new() };
        })
        .emit_compiletime()
        .to_string()
    };
    let code = generate(quote! {});
    let (_, arms) = code.split_once("fn reduce_Root_0").unwrap();
    let (pair, empty) = arms.split_once("fn reduce_Root_1").unwrap();
    assert!(pair.contains("__take__terminals :: < true >"));
    assert!(!pair.contains("__data_stack . push"));
    assert!(empty.contains("__data_stack . push"));
    assert!(!generate(quote! { %optimize none; }).contains("__take__terminals"));
}

#[test]
fn private_list_accumulators_require_agreement_and_total_steps() {
    let emit = |body| {
        let g = build_full(quote! { %tokentype u8; %start Root; #body });
        let code = g.emit_compiletime();
        syn::parse2::<syn::File>(code.clone()).unwrap();
        code.to_string()
    };
    let fold = quote! {
        Root(u64): xs=b'a'+ { xs.into_iter().fold(9u64, |a,b| a.wrapping_mul(7).wrapping_add(b as u64)) };
    };
    let code = emit(fold.clone());
    assert!(code.contains("__step"));
    // Keep the source iterator and Vec input in a separate type check.
    assert_eq!(code.matches("__check_action_").count(), 1);
    assert!(code.contains("Vec < u8 , __RustyLRAllocator >"));
    assert!(code.contains("xs . into_iter () . fold"));
    let plain = emit(quote!(%optimize none; #fold));
    assert!(plain.contains("Vec < u8 , __RustyLRAllocator >"));
    assert!(!plain.contains("__check_action_") && !plain.contains("__step"));
    let chain = emit(quote! {
        Root(usize): b'[' Size b']' { Size };
        Size(usize): xs=b'a'* { xs.len() };
    });
    assert!(chain.contains("__RUSTYLR_COUNT_"));
    assert_eq!(chain.matches("__check_action_").count(), 1);
    for body in [
        quote! { Root(u8): xs=b'a'+ {xs.into_iter().fold(0u8,|a,b|a+b)}; },
        quote! { Root(u8): xs=b'a'+ {xs.into_iter().fold(0u8,|a,b|a.wrapping_add(data.value))}; },
        quote! { Root(u8): xs=b'a'+ {xs.into_iter().fold(0u8,|a,b|a.wrapping_add(f(b)))}; },
        quote! { Root(usize): b'x' xs=b'a'+ {xs.len()} | b'y' xs=b'a'* {xs.capacity()}; },
        quote! { Root(u8): b'x' xs=b'a'+ {xs.into_iter().fold(0u8,|a,b|a.wrapping_sub(b))}
        | b'y' xs=b'a'+ {xs.into_iter().fold(1u8,|a,b|a.wrapping_sub(b))}; },
        quote! { Root(u8): xs=b'a'+ { let n=xs.len(); let h=xs.into_iter().fold(0u8,|a,b|a.wrapping_add(b)); h+n as u8 }; },
        quote! { Root(usize): xs=b'a'+ { let n=xs.len(); let x=r#xs.capacity(); n+x }; },
        quote! { Root(usize): xs=b'a'+ { let n=xs.len(); println!("{xs:?}"); n }; },
        quote! { Root(u8): base=Seed xs=b'a'+ { xs.into_iter().fold(base,|a,b|a.wrapping_mul(b)) }; Seed(u8): b'!' {{7}}; },
        quote! { Root(u8): base=Seed xs=b'a'+ { xs.into_iter().fold(base,|a,b|a.wrapping_add(b.wrapping_mul(2))) }; Seed(u8): b'!' {{7}}; },
    ] {
        let code = emit(body.clone());
        assert!(
            code.contains("Vec < u8 , __RustyLRAllocator >")
                && !code.contains("__step")
                && !code.contains("__RUSTYLR_COUNT_"),
            "{body}"
        );
    }
    assert!(
        emit(quote! {
            Root(usize): xs=Item+ {xs.len()};
            Item(String): b'a' {String::new()};
        })
        .contains("Vec < String , __RustyLRAllocator >")
    );
}

#[test]
fn count_queries_cover_the_entire_action_or_retain_the_list() {
    let emit = |rules| {
        let g = build_full(quote! { %tokentype char; %start S; #rules });
        g.emit_compiletime().to_string()
    };
    for rules in [
        quote!(S(_): xs='a'+ { ((xs)).len() };),
        quote!(S(_): xs='a'+ { (xs.len(), r#xs.len(), xs.is_empty()) };),
        quote!(S(_): xs='a'* ys='b'+ { (xs.is_empty(), ys.len(), xs.len()) };),
        quote!(S(usize): xs='a'* { check()?; if xs.is_empty() { 7 } else { 2 * xs.len() } };),
        quote!(S(usize): xs='a'+ { let n=xs.len(); sum(n, xs.len()) };),
        quote!(S(usize): 'a'+ { $1.len() + $1.len() };),
        quote!(S(usize): named='a'+ { $1.len() + $1.len() };),
        quote!(S(usize): xs=Byte+ { xs.len() }; Byte(_): 'a' { 0u8 };),
        quote!(S(usize): x='x' xs='a'+ {
            let Some(n) = value(x) else { unreachable!() };
            n.wrapping_add(xs.len())
        };),
        quote!(S(usize): '<' x=Span '>' { x }; Span(usize): xs='a'+ { xs.len() + xs.len() };),
    ] {
        let code = emit(rules.clone());
        assert!(code.contains("__RUSTYLR_COUNT_"), "{rules}");
    }
    let both = emit(quote! {
        S(usize): 'x' a='a'+ { a.len() } | 'y' b='a'+ { b.is_empty() as usize };
    });
    assert!(both.contains("__xs . len ()") && both.contains("__xs . is_empty ()"));
    let independent = emit(quote! {
        S(_): xs='a'+ ys='b'+ { (xs.len(), ys.len()) };
    });
    assert_eq!(independent.matches("const __RUSTYLR_COUNT_").count(), 1);

    for rules in [
        quote!(S(usize): xs=Item+ {xs.len()}; Item(Vec<u8,$allocator>): 'a' {make()};),
        quote!(S((usize,usize)): xs='a'+ { (xs.len(), xs.capacity()) };),
        quote!(S((usize,usize)): xs='a'+ { (xs.len(), r#xs.capacity()) };),
        quote!(S((usize,String)): xs='a'+ { (xs.len(), format!("{xs:?}")) };),
        quote!(S(usize): xs='a'+ { println!("{xs:?}"); xs.len() };),
        quote!(S(usize): xs='a'+ { let n=dbg!(xs.len()); n+xs.len() };),
        quote!(S((usize,Vec<char,$allocator>)): xs='a'+ { (xs.len(), xs) };),
        quote!(S((usize,usize)): xs='a'+ { (xs.len(), $1.len()) };),
        quote!(S(usize): xs='a'+ { xs.push('a'); xs.len() };),
        quote!(S(usize): xs='a'+ { let f=move || xs.len(); f() };),
        quote!(S(usize): xs='a'+ { use my::Ext; xs.len() };),
        quote!(S(usize): xs='a'+ { use_ext!(); xs.len() };),
        quote!(S(usize): xs='a'+ { let Some(n) = read() else { inspect!(xs) }; n + xs.len() };),
        quote!(S(usize): xs='a'+ { let Some(n) = read() else { panic!("{xs:?}") }; n + xs.len() };),
        quote!(S(usize): xs='a'+ { let Some(xs) = read() else { unreachable!() }; xs.len() };),
        quote!(S(usize): xs='a'+ { let n=xs.len(); let xs=make(); n + xs.len() };),
        quote!(S(usize): xs='a'+ { #[cfg(foo)] xs.clear(); xs.len() };),
        quote!(S(usize): xs='a'+ { xs.len() } | 'q' ys='a'+ { ys.capacity() };),
        quote!(S(usize): xs='a'+ { xs.len() } | 'q' ys='a'+ { ys.into_iter().fold(0usize, |a,b| a.wrapping_add(b as usize)) };),
    ] {
        assert!(!emit(rules.clone()).contains("__RUSTYLR_COUNT_"), "{rules}");
    }
}

#[test]
fn scalar_consumers_compose_and_preserve_their_seeds() {
    for body in [
        quote! { Root(usize): xs=b'a'+ b',' ys=b'b'* {
            let x=xs.len(); let y=ys.len(); x+y
        }; },
        quote! { Root(u8): xs=b'a'+ b',' ys=b'a'+ {
            let x=xs.into_iter().fold(1u8, |a,b|a.wrapping_add(b));
            let y=ys.into_iter().fold(2u8, |a,b|a.wrapping_add(b)); x.wrapping_add(y)
        }; },
        quote! { Root(u8): base=Seed xs=b'a'* {
            xs.into_iter().fold(base, |a,b|a.wrapping_add(b))
        }; Seed(u8): b'!' {{7}}; },
    ] {
        let g = build_full(quote! { %tokentype u8; %start Root; #body });
        let code = g.emit_compiletime();
        syn::parse2::<syn::File>(code.clone()).unwrap();
        let report = g.explain_optimization();
        assert!(!report.contains("recursion, Vec"), "{body}\n{report}");
        assert_eq!(code.to_string().matches("__check_action_").count(), 1);
    }
}

#[test]
fn optional_fold_seed_requires_an_unmodified_optional_and_literal_fallback() {
    for (seed, scalar) in [
        (quote!(base.unwrap_or(7)), true),
        (quote!(base.unwrap_or(data.seed)), false),
        (quote!(base.unwrap_or_else(|| 7)), false),
        (quote!(base.map(|x| x).unwrap_or(7)), false),
    ] {
        let g = build_full(quote! {
            %tokentype u8; %start Root;
            Root(u8): base=Seed? xs=Item+ b';' {xs.into_iter().fold(#seed,|a,b|a.wrapping_add(b))};
            Seed(u8): b'+' b':' {{42}};
            Item(u8): x=b'0' {x};
        });
        let code = g.emit_compiletime().to_string();
        assert_eq!(code.contains("__step"), scalar, "{seed}");
    }
}

#[test]
fn grouped_optional_accumulators_require_compatible_consumers() {
    for (body, scalar) in [
        (quote!(xs.map_or(false, |v| !v.is_empty())), true),
        (quote!(xs.map_or(false, |v| v.len() != 1)), true),
        (quote!(xs.map_or(false, |xs| !(xs.len() == 1))), true),
        (
            quote!(xs.map_or(false, |v| v.len() != 1 && r#xs.is_some())),
            false,
        ),
        (quote!(xs.map_or(false, |v| check!(v.len()))), false),
        (
            quote!(xs.map_or(false, |v| {
                let Some(n) = read() else { inspect!(xs) };
                v.len() == n
            })),
            false,
        ),
    ] {
        let g = build_full(quote! {
            %tokentype char; %start S;
            S(bool): xs=('('! 'a'+ ')'!)? ';' { #body };
        });
        let code = g.emit_compiletime().to_string();
        assert_eq!(code.contains("__RUSTYLR_COUNT_"), scalar, "{body}");
    }
    for (body, scalar) in [
        (quote! {xs.map_or(9usize,|v|v.len())}, true),
        (quote! {let n = xs.map_or(9usize, |v| v.len()); n}, true),
        (
            quote! {let n = xs.map_or(9usize, |v| v.len()); use my::Take; n},
            false,
        ),
        (
            quote! {use_ext!(); let n = xs.map_or(9usize, |v| v.len()); n},
            false,
        ),
        (
            quote! {xs.map_or(0usize, |v| { use my::Take; v.len() })},
            false,
        ),
        (quote! {xs.map_or(9usize,|v|v.capacity())}, false),
        (quote! {xs.map_or(data.seed,|v|v.len())}, false),
        (
            quote! {xs.map_or(9usize,|v|v.into_iter().fold(0usize,|a,b|a.wrapping_add(b as usize)))},
            true,
        ),
        (
            quote! {xs.map_or(9usize,|v|v.into_iter().fold(0usize,|a,b|a.wrapping_add(data.x)))},
            false,
        ),
    ] {
        let g = build_full(quote! {
            %tokentype u8; %start S;
            S(usize): xs=(b'('! b'a'+ b')'!)? b';' { #body };
        });
        let code = g.emit_compiletime().to_string();
        assert_eq!(
            code.contains("__RUSTYLR_COUNT_") || code.contains("__step"),
            scalar,
            "{body}"
        );
    }
    let g = build_full(quote! {
        %tokentype u8; %start S;
        S(usize): xs=(b'a'+ | b'b'+) b';' { xs.len() };
    });
    assert!(
        !g.emit_compiletime()
            .to_string()
            .contains("__RUSTYLR_COUNT_")
    );
}

#[test]
fn compact_modes_skip_optional_dispatch_tables() {
    for (directive, enabled) in [
        (quote!(%optimize none;), false),
        (quote!(%optimize size;), false),
        (quote!(%optimize balanced;), true),
        (quote!(%optimize speed;), true),
    ] {
        let g = build_full(
            quote! {#directive %tokentype char; %start Root; Root(usize): xs='x'+ '!' { xs.len() }; },
        );
        let code = g.emit_compiletime().to_string();
        assert_eq!(code.contains("fn default_reduction"), enabled);
        assert_eq!(code.contains("const DIRECT "), enabled);
    }
}

#[test]
fn removed_optimization_spelling_points_to_replacement() {
    let args =
        Grammar::parse_args(quote! { %nooptim; %tokentype char; %start Root; Root: 'a'; }).unwrap();
    assert!(
        args.error_recovered
            .iter()
            .any(|error| error.message.contains("%optimize none;"))
    );
}

#[test]
fn scalar_run_requires_an_action_free_append() {
    let small = |action: proc_macro2::TokenStream| {
        let g = build_full(quote! {
            %tokentype u8;
            %start S;

            S(usize): b'"' seq=Unit* b'"' {seq.len()};
            Unit(u8): c=[b'a'-b'z'] { #action } | b'\\' escaped=b'n' {escaped};
        });
        let source = g.emit_compiletime().to_string();
        source.contains(":: COUNTER") && source.contains(") += __n")
    };
    assert!(small(quote!(c)));
    assert!(!small(quote!(check()?; c)));
}

#[test]
fn discarded_entry_requires_a_stack_neutral_loop_without_recovery() {
    let has_entry = |rules: proc_macro2::TokenStream| {
        let g = build_full(quote! {
            %tokentype Token;
            %start S;
            %token item Token::Item;
            %token done Token::Done;
            #rules
        });
        g.emit_compiletime()
            .to_string()
            .contains("needs_drop :: < Self :: Term >")
    };
    assert!(has_entry(quote!(S(usize): item+! done! {{1}};)));
    assert!(!has_entry(
        quote!(S(usize): items=item+ done! {items.len()};)
    ));
    assert!(!has_entry(
        quote!(S(usize): item+! done! {{1}} | error done! {{2}};)
    ));
}

#[test]
fn generated_alias_docs_describe_each_resolved_start() {
    let grammar = build_full(quote! {
        %tokentype char;
        %start Pair;
        %start Maybe;
        %start Empty;

        %location core::ops::Range<usize>;
        %error Mark<'`'>;
        Pair(_): 'a' 'b';
        Maybe(_): xs=Pair+ { ::core::option::Option::Some(xs) }
            | { ::core::option::Option::None };
        Empty: ;
    });
    let file = syn::parse2::<syn::File>(grammar.emit_compiletime()).unwrap();
    let docs = |name: &str| {
        let alias = file
            .items
            .iter()
            .find_map(|item| match item {
                syn::Item::Type(ty) if ty.ident == name => Some(ty),
                _ => None,
            })
            .unwrap();
        alias
            .attrs
            .iter()
            .filter_map(|attr| {
                if attr.path().is_ident("doc")
                    && let syn::Expr::Lit(value) = &attr.meta.require_name_value().unwrap().value
                    && let syn::Lit::Str(text) = &value.lit
                {
                    Some(text.value())
                } else {
                    None
                }
            })
            .collect::<Vec<_>>()
            .join("\n")
    };

    let pair = docs("PairContext");
    assert!(pair.contains("PairContext::new().parse(input)"));
    assert!(pair.contains("`char` tokens or a `&str`"));
    assert!(pair.contains("**Value** `(char, char,)`"));
    assert!(pair.contains("**Location** `core::ops::Range<usize>`"));
    let maybe = docs("MaybeContext");
    assert!(
        maybe.contains("`::core::option::Option<Vec<(char, char,), $allocator>>`"),
        "{maybe}"
    );
    assert!(!maybe.contains("__"));
    assert!(docs("EmptyContext").contains("**Value** `()`"));
    assert!(docs("PairDfsContext").contains("[`PairContext`]"));
    assert!(docs("ParseError").contains("[`SyntaxError`]"));
    assert!(docs("SyntaxError").contains("``Mark<'`'>``"));
}

#[test]
fn explained_packed_actions_match_emission() {
    for (rules, why, packed, shared) in [
        (quote!(S: 'a';), "shared packed direct tables", true, true),
        (
            quote!(S: S S | 'a';),
            "separate packed direct tables (conflicting actions)",
            true,
            false,
        ),
        (
            quote!(S: 'a' | error ';';),
            "separate packed direct tables (error recovery)",
            true,
            false,
        ),
        (
            quote!(S: S S | 'a' | error ';';),
            "without packed tables (conflicting actions with error recovery)",
            false,
            false,
        ),
        (
            quote!(%optimize none; S: 'a';),
            "without packed tables (optimization disabled)",
            false,
            false,
        ),
    ] {
        let g = build_full(quote!(%tokentype char; %start S; #rules));
        let explanation = g.explain_optimization();
        assert!(explanation.contains(why), "{rules}\n{explanation}");
        assert_eq!(explanation.contains("Packed lookup bytes"), packed);
        let emitted = g.emit_compiletime().to_string();
        assert_eq!(emitted.contains("const DIRECT :"), packed, "{rules}");
        assert_eq!(emitted.contains(":: PackedActions"), shared, "{rules}");
        assert_eq!(emitted.contains(":: FlatActions"), !shared, "{rules}");
    }
}

#[test]
fn explanation_distinguishes_repetition_barriers_and_storage() {
    for (rules, why) in [
        (
            quote!(S: 'a'!+ 'a';),
            "conflicting actions in a repetition state",
        ),
        (
            quote!(S: 'a'!+ error ';';),
            "error recovery inside the repetition",
        ),
        (
            quote!(S: 'a'!+ 'b' | 'a' 'a' 'c';),
            "left-recursive trial failed safety checks",
        ),
        (
            quote!(%location MyLoc; S: 'a'!+ ';';),
            "Folded terminal shifts",
        ),
        (
            quote!(%optimize none; S: 'a'!+ ';';),
            "Required normalization still runs",
        ),
        (
            quote!(%merge S { lhs }; S(usize): xs='a'+ {xs.len()};),
            "%merge disables scalar list storage",
        ),
        (
            quote!(S: Item+ ';'; Item: '(' 'a' ')';),
            "Reductions eligible for list folding    2",
        ),
        (quote!(S(_): 'a'+;), "another rule requires the list value"),
        (
            quote!(S(usize): xs='a'+ {xs.capacity()};),
            "action is not a supported count or integer fold",
        ),
    ] {
        let g = build_full(quote!(%tokentype char; %start S; #rules));
        let text = g.explain_optimization();
        assert!(text.contains(why), "{rules}\n{text}");
    }
    let fold = build_full(quote! {
        %tokentype u8; %start S;
        S(u8): xs=b'a'+ {xs.into_iter().fold(0u8, |a,b| a.wrapping_add(b))};
    });
    assert!(
        fold.explain_optimization()
            .contains("left recursion, integer fold")
    );
    let token = build_full(quote! {
        %tokentype Token; %token item Token::Item; %start S;
        S(usize): xs=item+ {xs.len()};
    });
    assert!(
        token
            .explain_optimization()
            .contains("count for Copy tokens when queries borrow, Vec otherwise")
    );
}

#[test]
fn unused_value_construction_propagates_to_its_inputs() {
    let grammar = quote! {
        %tokentype char; %start Root;
        Root : Pair! 'x';
        Pair((u32, u32)) : n=Number '!' { (n, n) };
        Number(u32) : ch='a' 'b' { ch as u32 };
    };
    let live = build_full(quote! { %optimize none; #grammar });
    let dead = build_full(grammar);
    for name in ["Pair", "Number"] {
        let get = |g: &Grammar| {
            let nt = &g.nonterminals[g.nonterminals_index[name]];
            (nt.ruletype.is_some(), nt.rules[0].reduce_action.is_some())
        };
        assert_eq!(get(&live), (true, true));
        assert_eq!(get(&dead), (false, false));
    }
    assert!(dead.terminal_classes.iter().all(|t| !t.data_used));
}

#[test]
fn recursive_value_demand_needs_an_observer() {
    for (root, observed) in [
        (quote! { Root: A! 'z'; }, false),
        (quote! { Root: A! 'z'; %start A; }, true),
        (quote! { Root: x=A 'z' { check(x)?; }; }, true),
        (quote! { Root: x=A 'z' { let _ = x; }; }, true),
    ] {
        let mut g = build_grammar_only(quote! {
            %tokentype char; %start Root;
            #root
            A(char): b=B 'a' { b } | c='c' { (c) };
            B(char): a=A 'b' { a };
        });
        g.optimize(0);
        for name in ["A", "B"] {
            let nt = &g.nonterminals[g.nonterminals_index[name]];
            assert_eq!(nt.ruletype.is_some(), observed, "{root}");
            assert!(
                nt.rules
                    .iter()
                    .all(|r| r.reduce_action.is_some() == observed)
            );
        }
        let c = g.terminal_class_id[g.get_terminal_index_from_char('c')];
        assert_eq!(g.terminal_classes[c].data_used, observed);
    }
    // Although the value is dead, rustc still checks the recursive
    // alternative and the original type of its seed.
    let g = build_full(quote! {
        %tokentype char; %start S;
        S: A! 'z';
        A(char): a=A 'b' { (a) } | 'a' { "wrong" };
    });
    assert!(g.terminal_classes.iter().all(|c| !c.data_used));
    let code = g.emit_compiletime().to_string();
    assert_eq!(code.matches("__check_action_").count(), 2);
    assert!(code.contains("\"wrong\""));
}

#[test]
fn recursive_rejections_keep_their_inputs_and_original_result_type() {
    let mut g = build_grammar_only(quote! {
        %tokentype char; %start S;
        S: Check! 'z';
        Check(u32): a=A 'q' { check(a)?; Default::default() };
        A(char): a=A 'b' { a } | 'a';
    });
    // optimize(0) already runs the liveness pass twice.
    g.optimize(0);
    let nt = &g.nonterminals[g.nonterminals_index["Check"]];
    assert!(nt.ruletype.is_none());
    let Some(ReduceAction::Custom(a)) = &nt.rules[0].reduce_action else {
        panic!()
    };
    assert_eq!(a.discarded_type.as_ref().unwrap().to_string(), "u32");
    assert!(g.nonterminals[g.nonterminals_index["A"]].ruletype.is_some());
    assert_eq!(
        g.warnings
            .iter()
            .filter(|w| w.name() == "unused_nonterm_data")
            .count(),
        1
    );
}

#[test]
fn local_merges_still_observe_their_inputs_and_recursive_results() {
    for (rules, local) in [
        (quote! { M(char): A | 'm'; A(char): 'a'; }, true),
        (quote! { M(char): M 'b'! | A; A(char): 'a'; }, false),
        (quote! { M(char): A | 'm'; A(char): M 'b'! | 'a'; }, false),
    ] {
        let mut g = build_grammar_only(quote! {
            %tokentype char; %start S; %merge M { lhs };
            S: M! 'z';
            #rules
        });
        g.optimize(0);
        assert_eq!(g.merges["M"].local_only, local, "{rules}");
        for name in ["M", "A"] {
            assert!(
                g.nonterminals[g.nonterminals_index[name]]
                    .ruletype
                    .is_some()
            );
        }
    }
}

#[test]
fn each_inlined_chain_keeps_the_inputs_of_its_observers() {
    let g = build_full(quote! {
        %tokentype char; %start Root;
        Root((char, bool)) : 'k'! Item | 'd' Item! { ('!', false) };
        Item((char, bool)) : c=Check { (c, true) };
        Check(char) : ch='a' { validate(ch)?; ch };
    });
    let rules = &g.nonterminals[g.nonterminals_index["Root"]].rules;
    let kept = &rules[0].tokens[1].reduce_action_chains;
    let discarded = &rules[1].tokens[1].reduce_action_chains;
    assert_eq!(kept.len(), 2);
    assert_eq!(discarded, &kept[..1]);
    assert!(
        g.custom_reduce_actions[discarded[0]]
            .body
            .contains_ident("validate")
    );
    assert!(g.rule_token_data_observed(&rules[1], 1));
}

#[test]
fn a_required_inner_helper_restarts_demand_after_an_ignored_input() {
    let mut g = build_grammar_only(quote! {
        %tokentype char; %start Root;
        Root(u32): 'k'! Outer | 'd' Outer! { 0u32 };
        Outer(u32): Inner { 7u32 };
        Inner(u32): ch='a' { check(ch)?; 3u32 };
    });
    for _ in 0..2 {
        g.optimize(10);
        let rules = &g.nonterminals[g.nonterminals_index["Root"]].rules;
        let kept = &rules[0].tokens[1].reduce_action_chains;
        let discarded = &rules[1].tokens[1].reduce_action_chains;
        assert_eq!(kept.len(), 2);
        assert_eq!(discarded, &kept[..1]);
        assert!(g.custom_reduce_actions[kept[1]].input_type.is_none());
        assert!(
            g.custom_reduce_actions[kept[0]]
                .body
                .contains_ident("check")
        );
        let class = g.terminal_class_id[g.get_terminal_index_from_char('a')];
        assert!(g.terminal_classes[class].data_used);
    }
}

#[test]
fn only_value_construction_can_wait_for_the_goto_push_flag() {
    for (prefix, skippable) in [(quote! {}, true), (quote! { check()?; }, false)] {
        let g = build_full(quote! {
            %tokentype char; %start Keep; %start Ignore;
            Keep((char, bool)): 'a' c='b' { #prefix (c, true) };
            Ignore: Keep;
        });
        let nt = g.nonterminals_index["Keep"];
        let pushes: std::collections::BTreeSet<_> = g
            .states
            .iter()
            .flat_map(|s| &s.shift_goto_map_nonterm)
            .filter_map(|(lhs, target)| (*lhs == nt).then_some(target.push))
            .collect();
        assert_eq!(pushes, [false, true].into());
        let code = g.emit_compiletime().to_string();
        assert_eq!(code.contains("if __push_data { let __res ="), skippable);
    }
}

#[test]
fn possible_rejection_does_not_retain_unread_children() {
    let g = build_full(quote! {
        %tokentype char; %start S;
        S: Item!;
        Item(i32): a=A b=B { check()?; 7201 };
        A(u32): 'x' {{ 7202 }};
        B(u32): 'y' {{ 7203 }};
    });
    let code = g.emit_compiletime().to_string();
    assert_eq!(code.matches("__check_action_").count(), 2, "{code}");
    for n in ["7201", "7202", "7203"] {
        assert_eq!(code.matches(n).count(), 1);
    }
    let kept = &g.nonterminals[g.nonterminals_index["Item"]];
    assert!(kept.ruletype.is_none());
    assert!(
        matches!(&kept.rules[0].reduce_action, Some(ReduceAction::Custom(a)) if !a.can_skip_if_unused())
    );
}
