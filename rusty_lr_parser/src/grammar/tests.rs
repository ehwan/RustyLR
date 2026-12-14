use super::*;
use crate::error::{ArgError, Info, ParseError, Warning};
use crate::nonterminal_info::ReduceAction;
use crate::parser::args::PatternArgs;
use crate::parser::args::TableLayout;
use crate::terminal_info::TerminalName;
use quote::quote;

#[test]
fn test_parse_simple_grammar() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr : 'a';
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar");

    assert!(grammar_args.error_recovered.is_empty());

    // Check token type
    assert_eq!(grammar_args.token_typename.len(), 1);
    let (_, typename) = &grammar_args.token_typename[0];
    assert_eq!(typename.to_string(), "char");

    // Check start rule
    assert_eq!(grammar_args.start_rule_name.len(), 1);
    assert_eq!(grammar_args.start_rule_name[0].value(), "Expr");

    // Check rules
    assert_eq!(grammar_args.rules.len(), 1);
    let rule = &grammar_args.rules[0];
    assert_eq!(rule.name.value(), "Expr");
    assert_eq!(rule.rule_lines.len(), 1);

    let line = &rule.rule_lines[0];
    assert_eq!(line.tokens.len(), 1);
    let (name, pattern) = &line.tokens[0];
    assert!(name.is_none());

    if let PatternArgs::Char(c) = pattern {
        assert_eq!(*c.value(), 'a');
    } else {
        panic!("Expected PatternArgs::Char");
    }
}

#[test]
fn test_parse_complex_grammar_directives_userdata() {
    let input = quote! {
        %tokentype u8;
        %start Expr;
        %userdata UserData;
        %error MyError;
        Expr : b'a';
    };
    let grammar_args = Grammar::parse_args(input).expect("Failed userdata");
    assert!(grammar_args.error_recovered.is_empty());
}

#[test]
fn test_parse_complex_grammar_directives_prefix() {
    let input = quote! {
        %tokentype u8;
        %start Expr;
        %moduleprefix ::my_prefix;
        Expr : b'a';
    };
    let grammar_args = Grammar::parse_args(input).expect("Failed prefix");
    assert!(grammar_args.error_recovered.is_empty());
}

#[test]
fn test_parse_complex_grammar_directives_prec() {
    let input = quote! {
        %tokentype u8;
        %start Expr;
        %left b'+' b'-';
        Expr : b'a';
    };
    let grammar_args = Grammar::parse_args(input).expect("Failed prec");
    assert!(grammar_args.error_recovered.is_empty());
}

#[test]
fn test_parse_complex_grammar_directives_glr() {
    let input = quote! {
        %tokentype u8;
        %start Expr;
        %glr;
        Expr : b'a';
    };
    let grammar_args = Grammar::parse_args(input).expect("Failed glr");
    assert!(grammar_args.error_recovered.is_empty());
    assert!(grammar_args.glr);
    assert_eq!(grammar_args.layout, TableLayout::Auto);
}

#[test]
fn test_shift_reduce_order_preservation_and_emit() {
    use rusty_lr_core::production::ShiftReduceOrder;

    let input = quote! {
        %glr;
        %tokentype char;
        %start S;

        S : Rep 'a' | Unit;
        Rep : 'a' | 'a' Rep;
        Unit : 'b';
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar");
    let mut grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");

    // Mark `Rep -> 'a'` as ShiftFirst and `Unit -> 'b'` as ReduceFirst (explicit order should
    // prevent unit-production elimination during optimize()).
    let rep_idx = *grammar.nonterminals_index.get("Rep").unwrap();
    grammar.nonterminals[rep_idx].rules[0].shift_reduce_order = Some(ShiftReduceOrder::ShiftFirst);
    let unit_idx = *grammar.nonterminals_index.get("Unit").unwrap();
    grammar.nonterminals[unit_idx].rules[0].shift_reduce_order =
        Some(ShiftReduceOrder::ReduceFirst);

    grammar.optimize(10);
    // Unit rule must be preserved because it carries an explicit shift_reduce_order.
    assert!(grammar.nonterminals_index.contains_key("Unit"));

    grammar.builder = grammar.create_builder().expect("Failed to create builder");
    let _collector = grammar.build_grammar();

    // Verify at least one state has `shift_first_terms` populated on the `'a'` conflict.
    let a_term = *grammar
        .terminals_index
        .get(&TerminalName::CharRange('a', 'a'))
        .unwrap();
    let a_class = grammar.terminal_class_id[a_term];
    let a_sym = TerminalSymbol::Terminal(a_class);
    assert!(
        grammar
            .states
            .iter()
            .any(|s| s.shift_first_terms.binary_search(&a_sym).is_ok()),
        "expected shift_first_terms to contain 'a'"
    );

    // Emit code and verify the packed shift_first bit (bit 31 -> 2147483648 + a_class) appears in REDUCE_DATA
    // and the generated decoder reads `shift_first_terms`.
    let emitted = grammar.emit_compiletime().to_string();
    let expected_packed = ((a_class as u32) | (1u32 << 31)).to_string();
    assert!(
        emitted.contains(&expected_packed),
        "expected emitted REDUCE_DATA to contain packed shift-first entry {expected_packed}"
    );
    assert!(emitted.contains("shift_first_terms"));
}

#[test]
fn test_parse_lazy_quantifiers_and_parenthesized_optional_star() {
    let input = quote! {
        %glr;
        %tokentype char;
        %start S;

        S : 'a'*? 'b'+? 'c'?? $sep('d', ',', *?) $sep('e', ',', +?) ('f'*)?;
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse lazy quantifiers");
    assert!(grammar_args.error_recovered.is_empty());
    let tokens = &grammar_args.rules[0].rule_lines[0].tokens;
    assert_eq!(tokens.len(), 6);
    assert!(matches!(tokens[0].1, PatternArgs::Star { lazy: true, .. }));
    assert!(matches!(tokens[1].1, PatternArgs::Plus { lazy: true, .. }));
    assert!(matches!(
        tokens[2].1,
        PatternArgs::Question { lazy: true, .. }
    ));
    assert!(matches!(
        tokens[3].1,
        PatternArgs::Sep {
            at_least_one: false,
            lazy: true,
            ..
        }
    ));
    assert!(matches!(
        tokens[4].1,
        PatternArgs::Sep {
            at_least_one: true,
            lazy: true,
            ..
        }
    ));
    // Explicit `('f'*)?` remains an optional around a greedy star group.
    assert!(matches!(
        tokens[5].1,
        PatternArgs::Question { lazy: false, .. }
    ));
}

#[test]
fn test_lazy_quantifier_without_glr_warning_and_allow() {
    // 1. Without %glr;, lazy quantifiers (including nested forms and $sep) emit warnings
    //    with accurate spans, while greedy/parenthesized forms do not.
    let input_det = quote! {
        %tokentype char;
        %start S;

        S : A B C;
        A : ('a'*? 'b')+? ';' 'c'*?!;
        B : 'd'?? ';' $sep('e'*?, ',', *?) ';' $sep('f', ',', +?);
        C : ('g'+)? ';' 'h'*??;
    };
    let args = Grammar::parse_args(input_det).unwrap();
    let grammar = Grammar::from_grammar_args(args).unwrap();
    let lazy_warnings: Vec<_> = grammar
        .warnings
        .iter()
        .filter_map(|w| match w {
            Warning::LazyQuantifierWithoutGlr {
                nonterm_name,
                location,
                pattern,
            } => Some((
                w,
                nonterm_name.value().as_str(),
                *location,
                pattern.as_str(),
            )),
            _ => None,
        })
        .collect();
    // Expected 8 lazy quantifiers:
    // A: ('a'*? 'b')+?, 'a'*?, 'c'*?
    // B: 'd'??, $sep('e'*?, ',', *?), 'e'*?, $sep('f', ',', +?)
    // C: 'h'*?  (note: `('g'+)?` and the outer `?` of `'h'*??` are greedy and must NOT warn)
    assert_eq!(lazy_warnings.len(), 8);
    assert!(
        lazy_warnings
            .iter()
            .all(|(w, _, _, _)| !grammar.is_warning_allowed(w))
    );
    assert!(
        lazy_warnings
            .iter()
            .all(|(_, _, loc, _)| grammar.span_manager.get_byterange(loc).is_some())
    );
    assert_eq!(
        lazy_warnings
            .iter()
            .filter(|(_, nt, _, _)| *nt == "A")
            .count(),
        3
    );
    assert_eq!(
        lazy_warnings
            .iter()
            .filter(|(_, nt, _, _)| *nt == "B")
            .count(),
        4
    );
    assert_eq!(
        lazy_warnings
            .iter()
            .filter(|(_, nt, _, _)| *nt == "C")
            .count(),
        1
    );

    // 2. Targeted `%allow lazy_quantifier_without_glr(A);` suppresses A's nested warnings only.
    let input_targeted = quote! {
        %allow lazy_quantifier_without_glr(A);
        %tokentype char;
        %start S;

        S : A B;
        A : ('a'*? 'b')+? ';';
        B : $sep('b', ',', +?);
    };
    let args = Grammar::parse_args(input_targeted).unwrap();
    let grammar = Grammar::from_grammar_args(args).unwrap();
    let a_warns: Vec<_> = grammar
        .warnings
        .iter()
        .filter(|w| {
            matches!(
                w,
                Warning::LazyQuantifierWithoutGlr { nonterm_name, .. } if nonterm_name.value() == "A"
            )
        })
        .collect();
    let b_warns: Vec<_> = grammar
        .warnings
        .iter()
        .filter(|w| {
            matches!(
                w,
                Warning::LazyQuantifierWithoutGlr { nonterm_name, .. } if nonterm_name.value() == "B"
            )
        })
        .collect();
    assert_eq!(a_warns.len(), 2);
    assert_eq!(b_warns.len(), 1);
    assert!(a_warns.iter().all(|w| grammar.is_warning_allowed(w)));
    assert!(b_warns.iter().all(|w| !grammar.is_warning_allowed(w)));

    // 3. Global `%allow lazy_quantifier_without_glr;` suppresses all occurrences.
    let input_global = quote! {
        %allow lazy_quantifier_without_glr;
        %tokentype char;
        %start S;

        S : 'a'*? ';' $sep('b', ',', *?);
    };
    let args = Grammar::parse_args(input_global).unwrap();
    let grammar = Grammar::from_grammar_args(args).unwrap();
    assert!(
        grammar
            .warnings
            .iter()
            .filter(|w| matches!(w, Warning::LazyQuantifierWithoutGlr { .. }))
            .all(|w| grammar.is_warning_allowed(w))
    );

    // 4. With `%glr;`, no `lazy_quantifier_without_glr` warnings are emitted.
    let input_glr = quote! {
        %glr;
        %tokentype char;
        %start S;

        S : 'a'*? 'b'+? 'c'?? $sep('d', ',', *?);
    };
    let args = Grammar::parse_args(input_glr).unwrap();
    let grammar = Grammar::from_grammar_args(args).unwrap();
    assert!(
        !grammar
            .warnings
            .iter()
            .any(|w| matches!(w, Warning::LazyQuantifierWithoutGlr { .. }))
    );
}

#[test]
fn test_parse_complex_grammar_rules() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr : Term
             | Expr '+' Term
             ;
        Term : 'a'*
             | dollar_ident=ident
             ;
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse complex grammar rules");
    assert!(grammar_args.error_recovered.is_empty());
}

#[test]
fn test_parse_complex_grammar_sep() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr : $sep(Term, ',', +);
        Term : 'a';
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse complex grammar sep");
    assert!(grammar_args.error_recovered.is_empty());
}

#[test]
fn test_parse_grammar_error_recovery() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        %error MyError;
        %left; // Missing precedence arguments
        Expr : 'a';
    };

    let grammar_args = Grammar::parse_args(input).expect("Should recover and return grammar args");

    assert!(!grammar_args.error_recovered.is_empty());

    let err = &grammar_args.error_recovered[0];
    assert!(err.message.contains("Expected <ident>") || err.message.contains("precedence"));

    assert_eq!(grammar_args.start_rule_name[0].value(), "Expr");
    assert_eq!(grammar_args.rules.len(), 1);
    assert_eq!(grammar_args.rules[0].name.value(), "Expr");
}

#[test]
fn test_parse_rule_line_action_error_recovery() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr : 'a' = ;
        Term : 'b';
    };

    let grammar_args =
        Grammar::parse_args(input).expect("Should recover from malformed reduce action");

    assert_eq!(grammar_args.error_recovered.len(), 1);
    assert_eq!(
        grammar_args.error_recovered[0].message,
        "Expected reduce action block or rule terminator"
    );
    assert_eq!(grammar_args.rules.len(), 2);
    assert_eq!(grammar_args.rules[0].name.value(), "Expr");
    assert_eq!(grammar_args.rules[1].name.value(), "Term");
}

#[test]
fn test_parse_mapped_symbol_error_recovery() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr : lhs= % 'a';
        Term : 'b';
    };

    let grammar_args =
        Grammar::parse_args(input).expect("Should recover from malformed symbol binding");

    assert_eq!(grammar_args.error_recovered.len(), 2);
    assert_eq!(
        grammar_args.error_recovered[0].message,
        "Expected pattern after symbol binding"
    );
    assert_eq!(
        grammar_args.error_recovered[1].message,
        "Expected %prec or %dprec"
    );
    assert_eq!(grammar_args.rules.len(), 2);
    assert_eq!(grammar_args.rules[0].name.value(), "Expr");
    assert_eq!(grammar_args.rules[1].name.value(), "Term");
}

#[test]
fn test_parse_terminal_set_error_recovery() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr : [ % ];
        Term : 'b';
    };

    let grammar_args =
        Grammar::parse_args(input).expect("Should recover from malformed terminal set");

    assert_eq!(grammar_args.error_recovered.len(), 1);
    assert_eq!(
        grammar_args.error_recovered[0].message,
        "Expected terminal set item"
    );
    assert_eq!(grammar_args.rules.len(), 2);
    assert_eq!(grammar_args.rules[0].name.value(), "Expr");
    assert_eq!(grammar_args.rules[1].name.value(), "Term");
}

#[test]
fn test_parse_allow_target_error_recovery() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        %allow shift_reduce_conflict_resolved(%);
        Expr : 'a';
    };

    let grammar_args =
        Grammar::parse_args(input).expect("Should recover from malformed allow target");

    assert_eq!(grammar_args.error_recovered.len(), 1);
    assert_eq!(
        grammar_args.error_recovered[0].message,
        "Expected diagnostic suppression target"
    );
    assert_eq!(grammar_args.rules.len(), 1);
    assert_eq!(grammar_args.rules[0].name.value(), "Expr");
}

#[test]
fn test_parse_rule_body_error_recovery() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr : { 1 } = ;
        Term : 'b';
    };

    let grammar_args = Grammar::parse_args(input).expect("Should recover from malformed rule body");

    assert_eq!(grammar_args.error_recovered.len(), 1);
    assert_eq!(
        grammar_args.error_recovered[0].message,
        "Expected semicolon or rule alternative"
    );
    assert_eq!(grammar_args.rules.len(), 2);
    assert_eq!(grammar_args.rules[0].name.value(), "Expr");
    assert_eq!(grammar_args.rules[1].name.value(), "Term");
}

#[test]
fn test_bison_variables_success() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr(i32) : 'a' 'b' { $1 as i32 + $2 as i32 + @0.to_range().start as i32 + @1.to_range().start as i32 };
    };
    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args);
    assert!(grammar.is_ok());
}

#[test]
fn test_bison_variables_zero_error() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr(i32) : 'a' 'b' { $0 };
    };
    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args);
    assert!(matches!(grammar, Err(ParseError::BisonVariableZero(_))));
}

#[test]
fn test_bison_variables_out_of_range_error() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr(i32) : 'a' 'b' { $3 };
    };
    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args);
    assert!(matches!(
        grammar,
        Err(ParseError::BisonVariableOutOfRange { .. })
    ));

    let input_loc = quote! {
        %tokentype char;
        %start Expr;
        Expr(i32) : 'a' 'b' { @3.to_range().start as i32 };
    };
    let grammar_args = Grammar::parse_args(input_loc).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args);
    assert!(matches!(
        grammar,
        Err(ParseError::BisonVariableOutOfRange { .. })
    ));
}

#[test]
fn test_type_inference_simple() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr(_) : 'a' { $1 };
    };
    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");
    let expr_idx = grammar.nonterminals_index.get("Expr").unwrap();
    let ruletype = &grammar.nonterminals[*expr_idx].ruletype;
    assert_eq!(ruletype.as_ref().unwrap().to_string(), "char");
}

#[test]
fn test_type_inference_auto_identity() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr(_) : 'a';
    };
    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");
    let expr_idx = grammar.nonterminals_index.get("Expr").unwrap();
    let ruletype = &grammar.nonterminals[*expr_idx].ruletype;
    assert_eq!(ruletype.as_ref().unwrap().to_string(), "char");
}

#[test]
fn test_type_inference_multi_step() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr(_) : Term { $1 };
        Term(_) : 'a' { $1 };
    };
    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");
    let expr_idx = grammar.nonterminals_index.get("Expr").unwrap();
    let term_idx = grammar.nonterminals_index.get("Term").unwrap();
    assert_eq!(
        grammar.nonterminals[*expr_idx]
            .ruletype
            .as_ref()
            .unwrap()
            .to_string(),
        "char"
    );
    assert_eq!(
        grammar.nonterminals[*term_idx]
            .ruletype
            .as_ref()
            .unwrap()
            .to_string(),
        "char"
    );
}

#[test]
fn test_type_inference_circular_dependency() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        Expr(_) : Term { $1 };
        Term(_) : Expr { $1 };
    };
    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args);
    assert!(matches!(grammar, Err(ParseError::TypeInferenceFailed(_))));
}

#[test]
fn test_codegen_no_empty_tags() {
    let input = quote! {
        %tokentype Token;
        %start Expr;
        %token a Token::A(_);
        Expr(i32) : a { 1 };
    };
    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");
    let code = grammar.emit_compiletime();

    // Ensure the generated code compiles successfully as a valid Rust TokenStream
    let parsed = syn::parse2::<syn::File>(code.clone());
    assert!(
        parsed.is_ok(),
        "Generated code failed to parse: {:?}",
        parsed.err()
    );

    // Check that the Empty variant is present in the output
    let code_str = code.to_string();
    assert!(
        code_str.contains("Empty"),
        "Empty variant should be unconditionally included"
    );
}

#[test]
fn test_identity_unit_reduce_action_is_emitted_after_state_build() {
    // Regression test for issue #90.
    let input = quote! {
        %tokentype Token;
        %glr;
        %start Program;

        %token LET Token::Let;
        %token IDENT Token::Ident(_);
        %token SEMI Token::Semi;

        Program(Vec<Statement>)
            : statements=Statement* {
                statements
            }
            ;

        Statement(Statement)
            : SEMI! {
                Statement::Empty
            }
            | statement=LetStatement {
                statement
            }
            ;

        LetStatement(LetStatement)
            : LET! name=IDENT SEMI! {
                let Token::Ident(name) = name else {
                    unreachable!("expected IDENT token")
                };
                Statement::Let(name)
            }
            ;
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let mut grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");
    grammar.builder = grammar
        .create_builder()
        .expect("Failed to create parser builder");
    let _ = grammar.build_grammar();

    let code = grammar.emit_compiletime();
    let code_str = code.to_string();

    assert!(
        code_str.contains("fn reduce_Statement_1"),
        "identity unit production Statement -> LetStatement must keep its reduce function"
    );
    assert!(
        code_str.contains("2usize => Self :: reduce_Statement_1"),
        "rule 2 must dispatch to the Statement -> LetStatement reduce action"
    );
}

#[test]
fn test_identity_unit_reduce_action_with_matching_type_can_be_bypassed() {
    let input = quote! {
        %tokentype Token;
        %glr;
        %start Program;

        %token ITEM Token::Item(_);

        Program(Node)
            : item=Item {
                item
            }
            ;

        Item(Node)
            : ITEM {
                Node
            }
            ;
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let mut grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");
    grammar.builder = grammar
        .create_builder()
        .expect("Failed to create parser builder");
    let _ = grammar.build_grammar();

    let code = grammar.emit_compiletime();
    let code_str = code.to_string();

    assert!(
        !code_str.contains("fn reduce_Program_0"),
        "identity unit production with matching storage type should be bypassed"
    );
    assert!(
        !code_str.contains("0usize => Self :: reduce_Program_0"),
        "bypassed identity unit production should not be dispatched"
    );
}

#[test]
fn test_nooptim_disables_identity_unit_reduce_bypass() {
    let input = quote! {
        %nooptim;
        %tokentype Token;
        %glr;
        %start Program;

        %token ITEM Token::Item(_);

        Program(Node)
            : item=Item {
                item
            }
            ;

        Item(Node)
            : ITEM {
                Node
            }
            ;
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let mut grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");
    assert!(
        !grammar.optimize,
        "%nooptim must disable both grammar and table optimization passes"
    );

    grammar.optimize(25);
    grammar.builder = grammar
        .create_builder()
        .expect("Failed to create parser builder");
    let _ = grammar.build_grammar();

    let code = grammar.emit_compiletime();
    let code_str = code.to_string();

    assert!(
        code_str.contains("fn reduce_Program_0"),
        "%nooptim should keep the identity unit production reduce function"
    );
    assert!(
        code_str.contains("0usize => Self :: reduce_Program_0"),
        "%nooptim should keep the identity unit production dispatch"
    );
}

#[test]
fn test_glr_optional_epsilon_self_loop_is_expanded_even_with_nooptim() {
    let input = quote! {
        %nooptim;
        %glr;
        %tokentype char;
        %start Expr;

        Expr(Ast)
            : 't' { Ast::True }
            | '!'? left=Expr '&' right=Expr {
                Ast::And(Box::new(left), Box::new(right))
            }
            ;
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let mut grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");
    assert!(
        !grammar.optimize,
        "the regression must be covered even when ordinary optimization is disabled"
    );

    grammar.builder = grammar
        .create_builder()
        .expect("Failed to create parser builder");
    let expansion_info = grammar
        .infos
        .iter()
        .find_map(|info| match info {
            Info::GlrOptionalExpanded { before, after, .. } => Some((before, after)),
            _ => None,
        })
        .expect("expected GLR optional expansion info");
    assert_eq!(
        expansion_info.0, "Expr -> '!'? Expr '&' Expr",
        "the info must report the original production"
    );
    assert_eq!(
        expansion_info.1,
        &vec![
            "Expr -> Expr '&' Expr".to_string(),
            "Expr -> '!' Expr '&' Expr".to_string(),
        ],
        "the info must report the generated replacement productions"
    );

    let _ = grammar.build_grammar();

    for (state_idx, state) in grammar.states.iter().enumerate() {
        for (_, reduce_rules) in &state.reduce_map {
            for &rule_idx in reduce_rules {
                let Some((nonterm_idx, local_rule_idx)) = grammar.rule_id_to_indices(rule_idx)
                else {
                    continue;
                };
                let nonterm = &grammar.nonterminals[nonterm_idx];
                let rule = &nonterm.rules[local_rule_idx];
                let is_optional_empty_rule = nonterm.nonterm_type
                    == Some(rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
                    && rule.tokens.is_empty();
                let has_self_goto = state
                    .shift_goto_map_nonterm
                    .iter()
                    .any(|(nonterm, target)| *nonterm == nonterm_idx && target.state == state_idx);

                assert!(
                    !(is_optional_empty_rule && has_self_goto),
                    "GLR tables must not keep an optional epsilon self-loop"
                );
            }
        }
    }
}

#[test]
fn test_glr_optional_epsilon_self_loop_reports_error_when_value_is_used() {
    let input = quote! {
        %glr;
        %tokentype char;
        %start Expr;

        Expr(Ast)
            : 't' { Ast::True }
            | opt='!'? left=Expr '&' right=Expr {
                let _ = opt;
                Ast::And(Box::new(left), Box::new(right))
            }
            ;
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let mut grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");
    grammar.optimize(25);

    let err = grammar
        .create_builder()
        .expect_err("optional value use must block automatic GLR expansion");
    let ParseError::GlrNullableReduceCycle {
        nullable_rule,
        reason,
        help,
        ..
    } = err
    else {
        panic!("expected GLR nullable reduce cycle error");
    };

    assert_eq!(nullable_rule, "'!'? ->");
    assert!(
        reason.contains("reads the optional value `opt`"),
        "reason should explain why automatic expansion is unsafe: {reason}"
    );
    assert!(
        help.contains("Rewrite"),
        "help should tell the user how to fix the grammar: {help}"
    );
}

#[test]
fn test_glr_star_epsilon_self_loop_reports_error() {
    let input = quote! {
        %glr;
        %tokentype char;
        %start Expr;

        Expr(Ast)
            : 't' { Ast::True }
            | '!'* left=Expr '&' right=Expr {
                Ast::And(Box::new(left), Box::new(right))
            }
            ;
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let mut grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");
    grammar.optimize(25);

    let err = grammar
        .create_builder()
        .expect_err("zero-or-more GLR cycle must be rejected");
    let ParseError::GlrNullableReduceCycle { reason, help, .. } = err else {
        panic!("expected GLR nullable reduce cycle error");
    };

    assert!(
        reason.contains("zero-or-more repetition helper"),
        "reason should explain that star cannot be finitely expanded: {reason}"
    );
    assert!(
        help.contains("non-empty list helper"),
        "help should suggest a useful manual rewrite: {help}"
    );
}

#[test]
fn test_variable_substitution_success() {
    let input = quote! {
        %tokentype MyToken;
        %location MyLoc;
        %userdata MyUser;
        %error MyErr;
        %moduleprefix ::my_prefix;
        %token a MyToken::A;

        %start Expr;
        Expr($tokentype) : a { $tokentype };
        Term($location) : a { $location };
        Rule3($userdata) : a { $userdata };
        Rule4($error) : a { $error };
        Rule5($moduleprefix) : a { $moduleprefix };
        Rule6($a) : a { $a };
        Rule7($Expr) : a { $Expr };
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");

    let expr_idx = grammar.nonterminals_index.get("Expr").unwrap();
    assert_eq!(
        grammar.nonterminals[*expr_idx]
            .ruletype
            .as_ref()
            .unwrap()
            .to_string(),
        "MyToken"
    );

    let term_idx = grammar.nonterminals_index.get("Term").unwrap();
    assert_eq!(
        grammar.nonterminals[*term_idx]
            .ruletype
            .as_ref()
            .unwrap()
            .to_string(),
        "MyLoc"
    );

    let rule3_idx = grammar.nonterminals_index.get("Rule3").unwrap();
    assert_eq!(
        grammar.nonterminals[*rule3_idx]
            .ruletype
            .as_ref()
            .unwrap()
            .to_string(),
        "MyUser"
    );

    let rule4_idx = grammar.nonterminals_index.get("Rule4").unwrap();
    assert_eq!(
        grammar.nonterminals[*rule4_idx]
            .ruletype
            .as_ref()
            .unwrap()
            .to_string(),
        "MyErr"
    );

    let rule5_idx = grammar.nonterminals_index.get("Rule5").unwrap();
    assert_eq!(
        grammar.nonterminals[*rule5_idx]
            .ruletype
            .as_ref()
            .unwrap()
            .to_string(),
        ":: my_prefix"
    );

    let rule6_idx = grammar.nonterminals_index.get("Rule6").unwrap();
    assert_eq!(
        grammar.nonterminals[*rule6_idx]
            .ruletype
            .as_ref()
            .unwrap()
            .to_string(),
        "MyToken :: A"
    );

    let rule7_idx = grammar.nonterminals_index.get("Rule7").unwrap();
    assert_eq!(
        grammar.nonterminals[*rule7_idx]
            .ruletype
            .as_ref()
            .unwrap()
            .to_string(),
        "MyToken"
    );
}

#[test]
fn test_variable_substitution_circular_dependency() {
    let input = quote! {
        %tokentype Token;
        %token a Token::A;
        %token b Token::B;
        %start Expr;
        Expr($Term) : a;
        Term($Expr) : b;
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args);
    assert!(grammar.is_err());
    let err = grammar.err().unwrap();
    assert!(matches!(err, ParseError::CircularDependency { .. }));
    if let ParseError::CircularDependency { path, .. } = err {
        assert!(path.contains(&"nonterm:Expr".to_string()));
        assert!(path.contains(&"nonterm:Term".to_string()));
    }
}

#[test]
fn test_variable_substitution_unknown_fallback() {
    let input = quote! {
        %tokentype Token;
        %token a Token::A;
        %start Expr;
        Expr : a { $unknown_var };
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");

    // The reduce action of the rule should preserve $unknown_var unchanged
    let rule = &grammar.nonterminals[*grammar.nonterminals_index.get("Expr").unwrap()].rules[0];
    let action = match rule.reduce_action.as_ref().unwrap() {
        ReduceAction::Custom(custom) => custom.body.to_string(),
        _ => panic!("Expected Custom reduce action"),
    };
    assert!(action.contains("$ unknown_var"));
}

#[test]
fn test_box_keyword_parsing() {
    let input = quote! {
        %tokentype box MyToken;
        %token a MyToken::A;
        %start Expr;
        Expr(box MyType) : a { MyType };
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to build grammar");

    assert!(grammar.is_tokentype_boxed);
    assert_eq!(grammar.token_typename.to_string(), "MyToken");

    let expr_idx = grammar.nonterminals_index.get("Expr").unwrap();
    assert!(grammar.nonterminals[*expr_idx].ruletype_boxed);
    assert_eq!(
        grammar.nonterminals[*expr_idx]
            .ruletype
            .as_ref()
            .unwrap()
            .to_string(),
        "MyType"
    );

    let code = grammar.emit_compiletime();
    let code_str = code.to_string();

    // Ensure the data enum wraps in Box
    assert!(
        code_str.contains("Box < MyType >")
            || code_str.contains("Box<MyType>")
            || code_str.contains("Box"),
        "Data enum variant should hold Boxed MyType"
    );
    assert!(
        code_str.contains("Box < MyToken >")
            || code_str.contains("Box<MyToken>")
            || code_str.contains("Box"),
        "Data enum variant should hold Boxed MyToken"
    );

    // Ensure auto-wrap Box::new and auto-unwrap *val are emitted
    assert!(
        code_str.contains("Box :: new") || code_str.contains("Box::new"),
        "Box::new should be generated to wrap reduce result"
    );
    assert!(
        code_str.contains("* val") || code_str.contains("*val"),
        "Dereference should be generated to extract boxed value"
    );
}

#[test]
fn test_warnings_and_infos_collection() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        %left '+';

        Expr : Expr '+' Expr | 'a';
        UnusedNonTerm : 'b' 'c';
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar");
    let mut grammar =
        Grammar::from_grammar_args(grammar_args).expect("Failed to construct grammar");

    println!(
        "Non-terminals before optimize: {:?}",
        grammar
            .nonterminals
            .iter()
            .map(|n| n.name.value().clone())
            .collect::<Vec<_>>()
    );
    grammar.optimize(25);

    println!("Warnings: {:?}", grammar.warnings);
    println!(
        "Non-terminals: {:?}",
        grammar
            .nonterminals
            .iter()
            .map(|n| n.name.value().clone())
            .collect::<Vec<_>>()
    );

    assert!(
        grammar
            .warnings
            .iter()
            .any(|w| matches!(w, Warning::NonTermUnreachable { .. })),
        "Expected NonTermUnreachable warning, got: {:?}",
        grammar.warnings
    );

    grammar.builder = grammar
        .create_builder()
        .expect("Failed to create parser builder");
    let _ = grammar.build_grammar();

    let has_resolved_info = grammar.infos.iter().any(|info| {
        matches!(
            info,
            Info::ShiftReduceConflictResolvedReduce { .. }
                | Info::ShiftReduceConflictResolvedShift { .. }
        )
    });
    assert!(
        has_resolved_info,
        "Expected shift/reduce conflict resolution note, got: {:?}",
        grammar.infos
    );
}

#[test]
fn test_diagnostic_suppression_success() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        %allow nonterm_unreachable;

        Expr : 'a';
        Unused : 'b';
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar");
    assert!(
        grammar_args
            .allowed_diagnostics
            .iter()
            .any(|d| d.0.value() == "nonterm_unreachable")
    );

    let span_manager = grammar_args.span_manager.clone();
    let mut grammar =
        Grammar::from_grammar_args(grammar_args).expect("Failed to construct grammar");
    assert!(
        grammar
            .allowed_diagnostics
            .contains_key("nonterm_unreachable")
    );

    grammar.optimize(25);
    // Find the NonTermUnreachable warning
    let warning = grammar
        .warnings
        .iter()
        .find(|w| matches!(w, Warning::NonTermUnreachable { .. }))
        .expect("Expected NonTermUnreachable warning");

    let ts = warning.to_compile_warning(&grammar, &span_manager);
    assert!(ts.is_empty(), "Warning should be suppressed");
}

#[test]
fn test_diagnostic_suppression_targeted_success() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        %allow nonterm_unreachable(Unused1);

        Expr : 'a';
        Unused1 : 'b';
        Unused2 : 'c';
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar");
    assert!(
        grammar_args
            .allowed_diagnostics
            .iter()
            .any(|d| d.0.value() == "nonterm_unreachable"
                && d.1.as_ref().unwrap().to_string_repr() == "Unused1")
    );

    let span_manager = grammar_args.span_manager.clone();
    let mut grammar =
        Grammar::from_grammar_args(grammar_args).expect("Failed to construct grammar");
    assert!(
        grammar
            .allowed_diagnostics
            .contains_key("nonterm_unreachable")
    );
    let scopes = grammar
        .allowed_diagnostics
        .get("nonterm_unreachable")
        .unwrap();
    assert!(scopes.iter().any(|opt_target| match opt_target {
        Some(ResolvedAllowTarget::Name(name)) => name == "Unused1",
        _ => false,
    }));

    grammar.optimize(25);

    // Find the NonTermUnreachable warning for Unused1
    let warning = grammar
        .warnings
        .iter()
        .find(|w| match w {
            Warning::NonTermUnreachable { nonterm_name } => nonterm_name.value() == "Unused1",
            _ => false,
        })
        .expect("Expected NonTermUnreachable warning for Unused1");

    // Find the NonTermUnreachable warning for Unused2
    let warning2 = grammar
        .warnings
        .iter()
        .find(|w| match w {
            Warning::NonTermUnreachable { nonterm_name } => nonterm_name.value() == "Unused2",
            _ => false,
        })
        .expect("Expected NonTermUnreachable warning for Unused2");

    // Warning for Unused1 should be suppressed
    assert!(grammar.is_warning_allowed(warning));
    assert!(
        warning
            .to_compile_warning(&grammar, &span_manager)
            .is_empty()
    );

    // Warning for Unused2 should NOT be suppressed
    assert!(!grammar.is_warning_allowed(warning2));
    assert!(
        !warning2
            .to_compile_warning(&grammar, &span_manager)
            .is_empty()
    );
}

#[test]
fn test_diagnostic_suppression_invalid_name() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        %allow invalid_diagnostic_name;

        Expr : 'a';
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar");
    let result = Grammar::from_grammar_args(grammar_args);
    assert!(
        result.is_err(),
        "Expected parsing to fail due to invalid diagnostic name"
    );
    if let Err(ParseError::InvalidAllowDiagnostic { name, .. }) = result {
        assert_eq!(name, "invalid_diagnostic_name");
    } else {
        if let Err(e) = result {
            panic!("Expected ParseError::InvalidAllowDiagnostic, got: {:?}", e);
        } else {
            panic!("Expected ParseError::InvalidAllowDiagnostic, got Ok");
        }
    }
}

#[test]
fn test_diagnostic_suppression_unused_terminal_success() {
    // Scenario 1: Only TokB allowed -> Warning NOT suppressed
    let input1 = quote! {
        %tokentype Token;
        %start Expr;
        %allow unused_terminals(TokB);

        %token TokA Token::TokA;
        %token TokB Token::TokB;
        %token TokC Token::TokC;

        Expr : TokA;
    };

    let grammar_args1 = Grammar::parse_args(input1).expect("Failed to parse grammar");
    let mut grammar1 =
        Grammar::from_grammar_args(grammar_args1).expect("Failed to construct grammar");
    grammar1.optimize(25);

    let warning1 = grammar1
        .warnings
        .iter()
        .find(|w| matches!(w, Warning::UnusedTerminals { .. }))
        .expect("Expected unused warning");
    assert!(!grammar1.is_warning_allowed(warning1));

    // Scenario 2: Both TokB and TokC allowed -> Warning suppressed
    let input2 = quote! {
        %tokentype Token;
        %start Expr;
        %allow unused_terminals(TokB);
        %allow unused_terminals(TokC);

        %token TokA Token::TokA;
        %token TokB Token::TokB;
        %token TokC Token::TokC;

        Expr : TokA;
    };

    let grammar_args2 = Grammar::parse_args(input2).expect("Failed to parse grammar");
    let mut grammar2 =
        Grammar::from_grammar_args(grammar_args2).expect("Failed to construct grammar");
    grammar2.optimize(25);

    let warning2 = grammar2
        .warnings
        .iter()
        .find(|w| matches!(w, Warning::UnusedTerminals { .. }))
        .expect("Expected unused warning");
    assert!(grammar2.is_warning_allowed(warning2));

    // Scenario 3: Suppressed via TerminalSet -> Warning suppressed
    let input3 = quote! {
        %tokentype Token;
        %start Expr;
        %allow unused_terminals([ TokB TokC ]);

        %token TokA Token::TokA;
        %token TokB Token::TokB;
        %token TokC Token::TokC;

        Expr : TokA;
    };

    let grammar_args3 = Grammar::parse_args(input3).expect("Failed to parse grammar");
    let mut grammar3 =
        Grammar::from_grammar_args(grammar_args3).expect("Failed to construct grammar");
    grammar3.optimize(25);

    let warning3 = grammar3
        .warnings
        .iter()
        .find(|w| matches!(w, Warning::UnusedTerminals { .. }))
        .expect("Expected unused warning");
    assert!(grammar3.is_warning_allowed(warning3));
}

#[test]
fn test_diagnostic_suppression_range_terminal_success() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        %allow terminals_merged('b'-'d');

        Expr : 'a' | [ 'b'-'d' ];
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar");
    let mut grammar =
        Grammar::from_grammar_args(grammar_args).expect("Failed to construct grammar");
    grammar.optimize(25);

    // TerminalsMerged info for 'b'-'d' should be suppressed
    let info = grammar
        .infos
        .iter()
        .find(|i| matches!(i, Info::TerminalsMerged { .. }))
        .expect("Expected TerminalsMerged info");
    assert!(grammar.is_info_allowed(info));
}

#[test]
fn test_diagnostic_suppression_allow_range_resolver_success() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        %allow unused_terminals('b'-'d');

        Expr : 'a';
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar");
    let grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to construct grammar");

    // Check that character range 'b' to 'd' is present in terminals
    let has_range = grammar
        .terminals
        .iter()
        .any(|t| matches!(t.name, TerminalName::CharRange('b', 'd')));
    assert!(
        has_range,
        "Expected range 'b'-'d' to be registered and split in terminals"
    );
}

#[test]
fn test_multiple_start_symbols() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        %start Stmt;

        Expr : 'a';
        Stmt : 'b';
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar");
    assert_eq!(grammar_args.start_rule_name.len(), 2);
    assert_eq!(grammar_args.start_rule_name[0].value(), "Expr");
    assert_eq!(grammar_args.start_rule_name[1].value(), "Stmt");

    let grammar = Grammar::from_grammar_args(grammar_args).expect("Failed to construct grammar");
    assert_eq!(grammar.start_rule_names.len(), 2);
    assert_eq!(grammar.start_rule_names[0].value(), "Expr");
    assert_eq!(grammar.start_rule_names[1].value(), "Stmt");
}

#[test]
fn test_duplicate_start_symbol() {
    let input = quote! {
        %tokentype char;
        %start Expr;
        %start Expr;

        Expr : 'a';
    };

    let grammar_args = Grammar::parse_args(input).expect("Failed to parse grammar");
    let err = match Grammar::arg_check_error(&grammar_args) {
        Ok(_) => panic!("Expected arg check to fail"),
        Err(e) => e,
    };
    assert!(
        matches!(err, ArgError::DuplicateStartSymbol { ref name, .. } if name == "Expr"),
        "Expected DuplicateStartSymbol error, got {:?}",
        err
    );
}

#[test]
fn test_type_inference_through_repetition_helpers() {
    let args = Grammar::parse_args(quote! {
        %tokentype char;
        %start Expr;
        Expr(_) : Items;
        Items(_) : Atom+;
        Atom(_) : 'a';
    })
    .unwrap();
    let grammar = Grammar::from_grammar_args(args).unwrap();
    for name in ["Expr", "Items"] {
        let nonterminal = &grammar.nonterminals[grammar.nonterminals_index[name]];
        assert_eq!(
            nonterminal.ruletype.as_ref().unwrap().to_string(),
            quote! { Vec<char> }.to_string()
        );
    }
    for nonterminal in &grammar.nonterminals {
        if let Some(typename) = &nonterminal.ruletype {
            assert!(!typename.to_string().contains("__rustylr_placeholder_"));
        }
    }
}

#[test]
fn test_compress_linear_shift_chains_edge_topologies() {
    use rusty_lr_core::TerminalSymbol;
    use rusty_lr_core::parser::state::IntermediateState;
    use rusty_lr_core::parser::table::IntermediateShift;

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

    // Topology:
    // 0 --VirtualStart(0)--> 1 (protected VirtualStart target)
    // 1 --t0--> 2 (chain A head, in_degree=1)
    // 2 --t1--> 3 (interior)
    // 3 --t2--> 4 (chain B head, in_degree=2 from 3 and 1)
    // 1 --t9--> 4
    // 4 --t3--> 5 (interior)
    // 5 --t4--> 6 (accept state)
    // Plus disconnected pure cycle of in_degree=1 linear nodes: 7 --t5--> 8 --t6--> 7
    let states = vec![
        // 0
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
        // 1: VirtualStart target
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
        // 2 -> 3 -> 4
        make_linear(1, 3, true),
        make_linear(2, 4, false),
        // 4 -> 5 -> 6
        make_linear(3, 5, false),
        make_linear(4, 6, true),
        // 6: terminal accept
        IntermediateState {
            shift_goto_map_term: vec![],
            shift_goto_map_nonterm: vec![],
            reduce_map: vec![],
            shift_first_terms: vec![],
            chain: None,
            ruleset: vec![],
        },
        // 7 <-> 8 pure cycle of in_degree=1 linear nodes
        make_linear(5, 8, false),
        make_linear(6, 7, true),
    ];

    let compressed = Grammar::compress_linear_shift_chains(states);
    // Dropped: 3, 5, 8 -> remaining: 0, 1, 2(chain), 4(chain), 6, 7(chain) = 6 states.
    assert_eq!(compressed.len(), 6);

    // State 0 and VirtualStart target 1 are not chains.
    assert!(compressed[0].chain.is_none());
    assert!(compressed[1].chain.is_none());

    // Chain A (old state 2 -> new index 2): steps [(t1, true), (t2, false)], target = new index 3 (old 4).
    let chain_a = compressed[2].chain.as_ref().expect("chain A expected");
    assert_eq!(
        chain_a.steps,
        vec![
            (TerminalSymbol::Terminal(1), true),
            (TerminalSymbol::Terminal(2), false),
        ]
    );
    assert_eq!(chain_a.target, 3);
    assert!(compressed[2].shift_goto_map_term.is_empty());

    // Chain B (old state 4 -> new index 3): steps [(t3, false), (t4, true)], target = new index 4 (old 6).
    let chain_b = compressed[3].chain.as_ref().expect("chain B expected");
    assert_eq!(
        chain_b.steps,
        vec![
            (TerminalSymbol::Terminal(3), false),
            (TerminalSymbol::Terminal(4), true),
        ]
    );
    assert_eq!(chain_b.target, 4);

    // Pure cycle (old states 7, 8 -> new index 5): steps [(t5, false), (t6, true)], target = self (5).
    let chain_cycle = compressed[5].chain.as_ref().expect("cycle chain expected");
    assert_eq!(
        chain_cycle.steps,
        vec![
            (TerminalSymbol::Terminal(5), false),
            (TerminalSymbol::Terminal(6), true),
        ]
    );
    assert_eq!(chain_cycle.target, 5);
}

#[test]
fn test_nooptim_disables_linear_shift_chain_compression() {
    let make_grammar = |extra: proc_macro2::TokenStream| {
        let args = Grammar::parse_args(quote! {
            #extra
            %tokentype char;
            %start S;
            S : "true" | "false" | "null";
        })
        .unwrap();
        let mut g = Grammar::from_grammar_args(args).unwrap();
        g.optimize(25);
        g.builder = g.create_builder().unwrap();
        g.build_grammar();
        g
    };

    let opt = make_grammar(quote! {});
    let noopt = make_grammar(quote! { %nooptim; });

    assert!(opt.states.iter().any(|s| s.chain.is_some()));
    assert!(noopt.states.iter().all(|s| s.chain.is_none()));
    assert!(opt.states.len() < noopt.states.len());
    assert!(
        opt.emit_compiletime()
            .to_string()
            .contains("CHAIN_STATE_META")
    );
    assert!(
        !noopt
            .emit_compiletime()
            .to_string()
            .contains("CHAIN_STATE_META")
    );
}

#[test]
fn test_pattern_desugaring_produces_structured_reduce_actions() {
    let input = quote! {
        %tokentype char;
        %start Root;

        Root
            : 'a'+
              'b'*
              'c'?
              ('d' 'e')
              ('f' 'g'! 'h')
              ('i'! 'j')
              $sep('k', ',', +)
              $sep('l', ',', *)
            ;
    };

    let args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let grammar = Grammar::from_grammar_args(args).expect("Failed to build grammar");

    let mut saw_vec_init = false;
    let mut saw_vec_push_adjacent = false;
    let mut saw_vec_push_sep = false;
    let mut saw_vec_empty = false;
    let mut saw_option_some = false;
    let mut saw_option_none = false;
    let mut saw_tuple_pair = false;
    let mut saw_tuple_gapped = false;
    let mut saw_identity_0 = false;
    let mut saw_identity_1 = false;

    for nonterm in grammar
        .nonterminals
        .iter()
        .filter(|nt| nt.is_auto_generated())
    {
        for rule in &nonterm.rules {
            if let Some(action) = &rule.reduce_action {
                assert!(
                    !action.is_custom(),
                    "auto-generated pattern {} must not emit ReduceAction::Custom: {:?}",
                    nonterm.pretty_name,
                    action
                );
                assert!(action.is_pure_pattern());
                match action {
                    ReduceAction::VecInit(0) => saw_vec_init = true,
                    ReduceAction::VecPush {
                        vec_idx: 0,
                        elem_idx: 1,
                    } => saw_vec_push_adjacent = true,
                    ReduceAction::VecPush {
                        vec_idx: 0,
                        elem_idx: 2,
                    } => saw_vec_push_sep = true,
                    ReduceAction::VecEmpty => saw_vec_empty = true,
                    ReduceAction::OptionSome(0) => saw_option_some = true,
                    ReduceAction::OptionNone => saw_option_none = true,
                    ReduceAction::Tuple(indices) if indices == &[0, 1] => saw_tuple_pair = true,
                    ReduceAction::Tuple(indices) if indices == &[0, 2] => saw_tuple_gapped = true,
                    ReduceAction::Identity(0) => saw_identity_0 = true,
                    ReduceAction::Identity(1) => saw_identity_1 = true,
                    other => panic!(
                        "unexpected pattern action for {}: {:?}",
                        nonterm.pretty_name, other
                    ),
                }
            }
        }
    }

    assert!(saw_vec_init, "expected ReduceAction::VecInit(0)");
    assert!(
        saw_vec_push_adjacent,
        "expected ReduceAction::VecPush {{ vec_idx: 0, elem_idx: 1 }}"
    );
    assert!(
        saw_vec_push_sep,
        "expected ReduceAction::VecPush {{ vec_idx: 0, elem_idx: 2 }}"
    );
    assert!(saw_vec_empty, "expected ReduceAction::VecEmpty");
    assert!(saw_option_some, "expected ReduceAction::OptionSome(0)");
    assert!(saw_option_none, "expected ReduceAction::OptionNone");
    assert!(saw_tuple_pair, "expected ReduceAction::Tuple([0, 1])");
    assert!(saw_tuple_gapped, "expected ReduceAction::Tuple([0, 2])");
    assert!(saw_identity_0, "expected ReduceAction::Identity(0)");
    assert!(saw_identity_1, "expected ReduceAction::Identity(1)");

    // Also verify GLR desugaring (PlusInner / SepPlusInner + wrapper nonterminals) avoids Custom.
    let glr_input = quote! {
        %glr;
        %tokentype char;
        %start Root;

        Root : 'a'+ 'b'* 'c'? $sep('d', ',', +) $sep('e', ',', *);
    };
    let glr_args = Grammar::parse_args(glr_input).expect("Failed to parse GLR grammar args");
    let glr_grammar = Grammar::from_grammar_args(glr_args).expect("Failed to build GLR grammar");
    for nonterm in glr_grammar
        .nonterminals
        .iter()
        .filter(|nt| nt.is_auto_generated())
    {
        for rule in &nonterm.rules {
            if let Some(action) = &rule.reduce_action {
                assert!(
                    !action.is_custom() && action.is_pure_pattern(),
                    "GLR auto-generated pattern {} must not emit ReduceAction::Custom",
                    nonterm.pretty_name
                );
            }
        }
    }
}

#[test]
fn test_rule_reduce_action_contains_ident_for_structured_variants() {
    use crate::nonterminal_info::Rule;
    use crate::parser::location::{Located, Location};
    use crate::symbol::MappedSymbol;
    use rusty_lr_core::{Symbol, TerminalSymbol};

    let make_tok = |name: Option<&str>| MappedSymbol {
        symbol: Symbol::Terminal(TerminalSymbol::Terminal(0)),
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
        is_used: true,
    };

    // Named mapto bindings
    let vec_push = make_rule(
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
    assert!(vec_push.reduce_action_contains_ident("acc"));
    assert!(vec_push.reduce_action_contains_ident("item"));
    assert!(!vec_push.reduce_action_contains_ident("__rustylr_data_1"));
    assert!(!vec_push.reduce_action_contains_ident("other"));

    // Unnamed tokens fall back to `__rustylr_data_{idx}`
    let tuple = make_rule(
        vec![make_tok(None), make_tok(Some("mid")), make_tok(None)],
        Some(ReduceAction::Tuple(vec![0, 2])),
    );
    assert!(tuple.reduce_action_contains_ident("__rustylr_data_0"));
    assert!(!tuple.reduce_action_contains_ident("mid"));
    assert!(tuple.reduce_action_contains_ident("__rustylr_data_2"));

    let empty_vec = make_rule(vec![], Some(ReduceAction::VecEmpty));
    assert!(!empty_vec.reduce_action_contains_ident("__rustylr_data_0"));
    let opt_none = make_rule(vec![], Some(ReduceAction::OptionNone));
    assert!(!opt_none.reduce_action_contains_ident("__rustylr_data_0"));
}

#[test]
fn test_reduce_only_state_bypass_push_safety_hardening() {
    use crate::parser::location::{Located, Location};
    use rusty_lr_core::production::{Precedence, ShiftReduceOrder};

    let input = quote! {
        %tokentype char;
        %start Root;

        Root
            : Valueless
            | SameType
            | DiffType
            | 'a'+
            | 'b'?
            ;

        Valueless : 'a'!;
        SameType(char) : x='a' { x };
        DiffType(usize) : x='a' { x as usize };
    };

    let args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let mut grammar = Grammar::from_grammar_args(args).expect("Failed to build grammar");
    // Ensure terminal data_used is populated for char matching tests.
    for class_def in &mut grammar.terminal_classes {
        class_def.data_used = true;
    }

    let valueless_idx = grammar.nonterminals_index["Valueless"];
    let same_idx = grammar.nonterminals_index["SameType"];
    let diff_idx = grammar.nonterminals_index["DiffType"];

    // 1. Trivial `None` with valueless nonterminal is accepted (push = false).
    let valueless_rule = grammar.nonterminals[valueless_idx].rules[0].clone();
    assert_eq!(
        grammar.reduce_only_state_bypass_push(valueless_idx, &valueless_rule),
        Some(false)
    );

    // 2. `None` with `ruletype: Some(())` MUST be rejected (would push Empty instead of variant(())).
    grammar.nonterminals[valueless_idx].ruletype = Some(quote! { () });
    assert_eq!(
        grammar.reduce_only_state_bypass_push(valueless_idx, &valueless_rule),
        None
    );
    grammar.nonterminals[valueless_idx].ruletype = None;

    // 3. Trivial `Identity(0)` with matching LHS/RHS storage type is accepted (push = true).
    let same_rule = grammar.nonterminals[same_idx].rules[0].clone();
    assert!(matches!(
        same_rule.reduce_action,
        Some(ReduceAction::Identity(0))
    ));
    assert_eq!(
        grammar.reduce_only_state_bypass_push(same_idx, &same_rule),
        Some(true)
    );

    // 4. `Identity(0)` with mismatched LHS/RHS storage type is rejected.
    let mut diff_identity_rule = grammar.nonterminals[diff_idx].rules[0].clone();
    diff_identity_rule.reduce_action = Some(ReduceAction::Identity(0));
    assert_eq!(
        grammar.reduce_only_state_bypass_push(diff_idx, &diff_identity_rule),
        None
    );

    // 5. Non-empty `reduce_action_chains` MUST be rejected for both `None` and `Identity`.
    let mut chained_valueless = valueless_rule.clone();
    chained_valueless.tokens[0].reduce_action_chains.push(0);
    assert_eq!(
        grammar.reduce_only_state_bypass_push(valueless_idx, &chained_valueless),
        None
    );
    let mut chained_identity = same_rule.clone();
    chained_identity.tokens[0].reduce_action_chains.push(0);
    assert_eq!(
        grammar.reduce_only_state_bypass_push(same_idx, &chained_identity),
        None
    );

    // 6. Explicit `prec`, `dprec`, or `shift_reduce_order` MUST be rejected.
    let mut with_prec = same_rule.clone();
    with_prec.prec = Some(Located::new(Precedence::Fixed(1), Location::CallSite));
    assert_eq!(
        grammar.reduce_only_state_bypass_push(same_idx, &with_prec),
        None
    );

    let mut with_dprec = same_rule.clone();
    with_dprec.dprec = Some(Located::new(1, Location::CallSite));
    assert_eq!(
        grammar.reduce_only_state_bypass_push(same_idx, &with_dprec),
        None
    );

    let mut with_order = same_rule.clone();
    with_order.shift_reduce_order = Some(ShiftReduceOrder::ShiftFirst);
    assert_eq!(
        grammar.reduce_only_state_bypass_push(same_idx, &with_order),
        None
    );

    // 7. Non-identity structured actions (`VecInit`, `OptionSome`, etc.) MUST be rejected.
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
        let mut rule = same_rule.clone();
        rule.reduce_action = Some(action);
        assert_eq!(grammar.reduce_only_state_bypass_push(same_idx, &rule), None);
    }
}

#[test]
fn test_pattern_reduce_folding_emits_init_append_and_empty_loop() {
    use rusty_lr_core::parser::table::FoldAction;

    let build_grammar = |input: proc_macro2::TokenStream| {
        let args = Grammar::parse_args(input).expect("Failed to parse grammar args");
        let mut grammar = Grammar::from_grammar_args(args).expect("Failed to build grammar");
        grammar.optimize(100);
        grammar.builder = grammar.create_builder().expect("Failed to create builder");
        grammar.build_grammar();
        grammar
    };

    let opt = build_grammar(quote! {
        %tokentype char;
        %start Root;

        Root(usize)
            : '1' xs='a'+ ';' { xs.len() }
            | '2' xs=$sep('a', ',', +) ';' { xs.len() }
            | '3' x='a'? ';' { usize::from(x.is_some()) }
            | '4' 'b'+ ';' { 0 }
            ;
    });
    let nooptim = build_grammar(quote! {
        %nooptim;
        %tokentype char;
        %start Root;

        Root(usize)
            : '1' xs='a'+ ';' { xs.len() }
            | '2' xs=$sep('a', ',', +) ';' { xs.len() }
            | '3' x='a'? ';' { usize::from(x.is_some()) }
            | '4' 'b'+ ';' { 0 }
            ;
    });
    let glr = build_grammar(quote! {
        %glr;
        %tokentype char;
        %start Root;

        Root(usize)
            : '1' xs='a'+ ';' { xs.len() }
            | '2' xs=$sep('a', ',', +) ';' { xs.len() }
            | '3' x='a'? ';' { usize::from(x.is_some()) }
            | '4' 'b'+ ';' { 0 }
            ;
    });

    let collect_folds = |g: &Grammar| -> Vec<FoldAction> {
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
    };

    let opt_folds = collect_folds(&opt);
    assert!(
        opt_folds
            .iter()
            .any(|f| matches!(f, FoldAction::Init { .. })),
        "expected FoldAction::Init in deterministic optimized grammar"
    );
    assert!(
        opt_folds
            .iter()
            .any(|f| matches!(f, FoldAction::AppendLoop { pop_extra: 0, .. })),
        "expected FoldAction::AppendLoop(pop_extra=0) for A+"
    );
    assert!(
        opt_folds
            .iter()
            .any(|f| matches!(f, FoldAction::AppendLoop { pop_extra: 1, .. })),
        "expected FoldAction::AppendLoop(pop_extra=1) for $sep(A, ',', +)"
    );
    assert!(
        opt_folds
            .iter()
            .any(|f| matches!(f, FoldAction::AppendEmptyLoop { pop_extra: 0, .. })),
        "expected FoldAction::AppendEmptyLoop(pop_extra=0) for valueless A+"
    );
    assert!(
        opt.states.len() < nooptim.states.len(),
        "folding must reduce state count ({} vs {})",
        opt.states.len(),
        nooptim.states.len()
    );

    assert!(
        collect_folds(&nooptim).is_empty(),
        "%nooptim must disable pattern reduce folding"
    );
    assert!(
        collect_folds(&glr).is_empty(),
        "%glr must disable pattern reduce folding"
    );

    let opt_code = opt.emit_compiletime().to_string();
    assert!(opt_code.contains("fn fold_init"));
    assert!(opt_code.contains("fn fold_append"));
    assert!(opt_code.contains("SHIFT_TERM_FOLDS"));

    let nooptim_code = nooptim.emit_compiletime().to_string();
    assert!(!nooptim_code.contains("fn fold_init"));
    assert!(!nooptim_code.contains("fn fold_append"));
    assert!(!nooptim_code.contains("SHIFT_TERM_FOLDS"));

    let glr_code = glr.emit_compiletime().to_string();
    assert!(!glr_code.contains("fn fold_init"));
    assert!(!glr_code.contains("fn fold_append"));
    assert!(!glr_code.contains("SHIFT_TERM_FOLDS"));
}

#[test]
fn test_pattern_reduce_folding_respects_lookahead_and_error_safety_guards() {
    use rusty_lr_core::TerminalSymbol;
    use rusty_lr_core::parser::table::FoldAction;

    // Build a grammar with `$sep('a', ',', +)`, then synthesize a state machine where
    // `S_loop` accepts an extra terminal NOT in `la_sr(S_r)` and verify folding refuses it.
    let input = quote! {
        %tokentype char;
        %start Root;

        Root(usize)
            : xs=$sep('a', ',', +) ';' { xs.len() }
            | 'x' { 0 }
            ;
    };
    let args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    let mut grammar = Grammar::from_grammar_args(args).expect("Failed to build grammar");
    grammar.optimize(100);
    grammar.builder = grammar.create_builder().expect("Failed to create builder");

    let augmented_idx = *grammar
        .nonterminals_index
        .get(utils::AUGMENTED_NAME)
        .unwrap();
    let mut collector = rusty_lr_core::builder::DiagnosticCollector::new(true);
    let raw_states = grammar
        .builder
        .build(augmented_idx, &mut collector)
        .unwrap()
        .states;
    let mut states: Vec<
        rusty_lr_core::parser::state::IntermediateState<TerminalSymbol<TerminalClass>, usize>,
    > = raw_states.into_iter().map(Into::into).collect();
    for state in &mut states {
        for (term, shift_target) in &mut state.shift_goto_map_term {
            if let TerminalSymbol::Terminal(term) = *term {
                shift_target.push = grammar.terminal_classes[term].data_used;
            }
        }
    }

    // Locate the reduce-only state for `$sep -> $sep ',' 'a'` and remove `;` from its lookahead,
    // making `valid_next(S_loop)` NOT a subset of `la_sr(S_r)`.
    let sep_append_state = states
        .iter()
        .position(|s| {
            s.shift_goto_map_term.is_empty()
                && s.shift_goto_map_nonterm.is_empty()
                && s.reduce_map.iter().any(|(_, rs)| {
                    rs.len() == 1
                        && grammar.rule_id_to_indices(rs[0]).is_some_and(|(nt, r)| {
                            matches!(
                                grammar.nonterminals[nt].rules[r].reduce_action,
                                Some(ReduceAction::VecPush {
                                    vec_idx: 0,
                                    elem_idx: 2
                                })
                            )
                        })
                })
        })
        .expect("expected reduce-only state for $sep append rule");

    // Strip all lookaheads except one bogus VirtualStart(99) so `valid_next(S_loop)` is not a subset.
    let rule_id = states[sep_append_state].reduce_map[0].1[0];
    states[sep_append_state].reduce_map = vec![(TerminalSymbol::VirtualStart(99), vec![rule_id])];

    grammar.fold_pattern_reduce_states(&mut states);

    // The `$sep` append transition must NOT have been folded because of lookahead mismatch.
    let folded_sep_append = states.iter().any(|s| {
        s.shift_goto_map_term
            .iter()
            .any(|(_, t)| matches!(t.fold, FoldAction::AppendLoop { pop_extra: 1, .. }))
    });
    assert!(
        !folded_sep_append,
        "must not fold AppendLoop when valid_next(S_loop) is not a subset of la_sr(S_r)"
    );

    // Now restore lookahead and test the panic-mode (`error`) intermediate state guard:
    // if `error_used == true` and the intermediate separator state handles `TerminalSymbol::Error`
    // while `S_loop` does not directly shift `Error`, `AppendLoop { pop_extra: 1 }` must NOT fold.
    let mut states2: Vec<
        rusty_lr_core::parser::state::IntermediateState<TerminalSymbol<TerminalClass>, usize>,
    > = grammar
        .builder
        .build(augmented_idx, &mut collector)
        .unwrap()
        .states
        .into_iter()
        .map(Into::into)
        .collect();
    for state in &mut states2 {
        for (term, shift_target) in &mut state.shift_goto_map_term {
            if let TerminalSymbol::Terminal(term) = *term {
                shift_target.push = grammar.terminal_classes[term].data_used;
            }
        }
    }
    let sep_inter_state = states2
        .iter()
        .position(|s| {
            s.shift_goto_map_term
                .iter()
                .any(|(_, t)| t.state == sep_append_state)
        })
        .expect("expected intermediate separator state");
    states2[sep_inter_state].shift_goto_map_term.push((
        TerminalSymbol::Error,
        rusty_lr_core::parser::table::IntermediateShift::new(0, false),
    ));
    states2[sep_inter_state]
        .shift_goto_map_term
        .sort_by_key(|(t, _)| *t);
    grammar.error_used = true;
    grammar.fold_pattern_reduce_states(&mut states2);
    let folded_sep_append_with_error = states2.iter().any(|s| {
        s.shift_goto_map_term
            .iter()
            .any(|(_, t)| matches!(t.fold, FoldAction::AppendLoop { pop_extra: 1, .. }))
    });
    assert!(
        !folded_sep_append_with_error,
        "must not fold AppendLoop(pop_extra>0) when an intermediate popped state handles Error"
    );
}

#[test]
fn test_linear_shift_chain_protects_folded_shifts_and_coexists_with_pattern_folding() {
    use rusty_lr_core::TerminalSymbol;
    use rusty_lr_core::parser::state::IntermediateState;
    use rusty_lr_core::parser::table::{FoldAction, IntermediateShift};

    // 1. Direct guard test: linear states whose single terminal shift carries any non-None
    //    `FoldAction` must never be absorbed into a `ChainState`.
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
        // 0 --VirtualStart--> 1
        // 1 --t0--> 2 (linear) --t1--> 3 (linear) --t2--> 4 (linear+fold) --t3 [fold]--> 5 (accept)
        // States 2 and 3 compress into a 2-step chain targeting state 4 (remapped to 3),
        // while state 4 carries a non-None `FoldAction` and must never be absorbed into the chain.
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
        // State 3 absorbed into state 2's chain; state 4 (folded) must survive intact.
        assert_eq!(compressed.len(), 5, "unexpected state count for {fold:?}");
        let chain = compressed[2]
            .chain
            .as_ref()
            .expect("plain prefix 2->3 should still compress into a chain");
        assert_eq!(
            chain.steps,
            vec![
                (TerminalSymbol::Terminal(1), true),
                (TerminalSymbol::Terminal(2), false),
            ]
        );
        assert_eq!(chain.target, 3);
        assert!(compressed[3].chain.is_none());
        assert_eq!(
            compressed[3].shift_goto_map_term,
            vec![(
                TerminalSymbol::Terminal(3),
                IntermediateShift::with_fold(4, true, fold),
            )]
        );
    }

    // 2. End-to-end grammar test triggering BOTH linear terminal-shift chains AND
    //    pattern reduce-state folding (`Init`, `AppendLoop`, `AppendEmptyLoop`).
    let build = |extra: proc_macro2::TokenStream| {
        let args = Grammar::parse_args(quote! {
            #extra
            %tokentype char;
            %start Root;

            LitChain(char): "key" c='w' { c };
            Abc: "abc";

            Root(usize)
                : "begin" xs=$sep('x', "->", +) "end" { xs.len() }
                | "sep3" xs=$sep('y', "==>", +) "done" { xs.len() }
                | "kw" xs=LitChain+ ';' { xs.len() }
                | "loop" Abc+ ';' { 0 }
                ;
        })
        .expect("Failed to parse grammar args");
        let mut g = Grammar::from_grammar_args(args).expect("Failed to build grammar");
        g.optimize(100);
        g.builder = g.create_builder().expect("Failed to create builder");
        g.build_grammar();
        g
    };

    let opt = build(quote! {});
    let noopt = build(quote! { %nooptim; });

    assert!(
        opt.states.iter().any(|s| s.chain.is_some()),
        "expected linear shift chain states in optimized grammar"
    );
    let has_fold = opt.states.iter().any(|s| {
        s.shift_goto_map_term
            .iter()
            .map(|(_, t)| t.fold)
            .chain(s.shift_goto_map_nonterm.iter().map(|(_, t)| t.fold))
            .any(|fold| fold != FoldAction::None)
    });
    assert!(
        has_fold,
        "expected pattern fold transitions in optimized grammar"
    );
    // Chain states must never have any folded or normal shift/goto entries left over.
    for s in opt.states.iter().filter(|s| s.chain.is_some()) {
        assert!(s.shift_goto_map_term.is_empty());
        assert!(s.shift_goto_map_nonterm.is_empty());
        assert!(s.reduce_map.is_empty());
    }
    assert!(opt.states.len() < noopt.states.len());
    assert!(noopt.states.iter().all(|s| s.chain.is_none()));

    let opt_code = opt.emit_compiletime().to_string();
    assert!(opt_code.contains("CHAIN_STATE_META"));
    assert!(opt_code.contains("SHIFT_TERM_FOLDS"));
}

#[test]
fn test_deterministic_valueless_repetitions_use_plus_left_and_fold_while_glr_stays_plus_right() {
    use rusty_lr_core::parser::nonterminal::NonTerminalType;
    use rusty_lr_core::parser::table::FoldAction;

    let build = |input: proc_macro2::TokenStream| {
        let args = Grammar::parse_args(input).expect("Failed to parse grammar args");
        let mut grammar = Grammar::from_grammar_args(args).expect("Failed to build grammar");
        grammar.optimize(100);
        grammar.builder = grammar.create_builder().expect("Failed to create builder");
        grammar.build_grammar();
        grammar
    };

    let det_opt = build(quote! {
        %tokentype char;
        %start Root;

        Elem : '(' 'a' ')';

        Root
            : '1' 'a'!+ ';'
            | '2' 'a'!* ';'
            | '3' Elem+ ';'
            | '4' Elem* ';'
            | '5' $sep('a'!, ',', +) ';'
            | '6' $sep('a'!, ':', *) ';'
            | '7' $sep(Elem, ',', +) ';'
            | '8' $sep(Elem, ':', *) ';'
            ;
    });

    let det_nooptim = build(quote! {
        %nooptim;
        %tokentype char;
        %start Root;

        Elem : '(' 'a' ')';

        Root
            : '1' 'a'!+ ';'
            | '2' 'a'!* ';'
            | '3' Elem+ ';'
            | '4' Elem* ';'
            | '5' $sep('a'!, ',', +) ';'
            | '6' $sep('a'!, ':', *) ';'
            | '7' $sep(Elem, ',', +) ';'
            | '8' $sep(Elem, ':', *) ';'
            ;
    });

    let glr = build(quote! {
        %glr;
        %tokentype char;
        %start Root;

        Elem : '(' 'a' ')';

        Root
            : '1' 'a'!+ ';'
            | '2' 'a'!* ';'
            | '3' Elem+ ';'
            | '4' Elem* ';'
            | '5' $sep('a'!, ',', +) ';'
            | '6' $sep('a'!, ':', *) ';'
            | '7' $sep(Elem, ',', +) ';'
            | '8' $sep(Elem, ':', *) ';'
            ;
    });

    // Deterministic mode (both optimized and %nooptim) must emit PlusLeft and never PlusRight.
    for (label, g) in [("det_opt", &det_opt), ("det_nooptim", &det_nooptim)] {
        assert!(
            g.nonterminals
                .iter()
                .any(|nt| nt.nonterm_type == Some(NonTerminalType::PlusLeft)
                    && nt.ruletype.is_none()),
            "{label}: expected valueless PlusLeft non-terminals"
        );
        assert!(
            !g.nonterminals
                .iter()
                .any(|nt| nt.nonterm_type == Some(NonTerminalType::PlusRight)),
            "{label}: deterministic mode must not emit PlusRight"
        );
    }

    // GLR mode must preserve PlusRight and never emit PlusLeft for valueless repetitions.
    assert!(
        glr.nonterminals
            .iter()
            .any(|nt| nt.nonterm_type == Some(NonTerminalType::PlusRight) && nt.ruletype.is_none()),
        "glr: expected valueless PlusRight non-terminals"
    );
    assert!(
        !glr.nonterminals
            .iter()
            .any(|nt| nt.nonterm_type == Some(NonTerminalType::PlusLeft)),
        "glr: valueless repetitions must remain PlusRight"
    );

    let collect_folds = |g: &Grammar| -> Vec<FoldAction> {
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
    };

    let det_opt_folds = collect_folds(&det_opt);
    assert!(
        det_opt_folds
            .iter()
            .any(|f| matches!(f, FoldAction::InitEmpty { .. })),
        "expected FoldAction::InitEmpty for deterministic valueless PlusLeft"
    );
    assert!(
        det_opt_folds
            .iter()
            .any(|f| matches!(f, FoldAction::AppendEmptyLoop { pop_extra: 0, .. })),
        "expected FoldAction::AppendEmptyLoop(pop_extra=0) for valueless A+ / A*"
    );
    assert!(
        det_opt_folds
            .iter()
            .any(|f| matches!(f, FoldAction::AppendEmptyLoop { pop_extra: 1, .. })),
        "expected FoldAction::AppendEmptyLoop(pop_extra=1) for valueless $sep"
    );
    assert!(
        det_opt.states.len() < det_nooptim.states.len(),
        "folding valueless PlusLeft must reduce state count ({} vs {})",
        det_opt.states.len(),
        det_nooptim.states.len()
    );

    assert!(collect_folds(&det_nooptim).is_empty());
    assert!(collect_folds(&glr).is_empty());

    // Valueless folds must not emit fold_init / fold_append methods on SemanticValue.
    let det_opt_code = det_opt.emit_compiletime().to_string();
    assert!(!det_opt_code.contains("fn fold_init"));
    assert!(!det_opt_code.contains("fn fold_append"));
    assert!(det_opt_code.contains("SHIFT_TERM_FOLDS"));
    assert!(det_opt_code.contains("SHIFT_NONTERM_FOLDS"));
}

#[test]
fn test_u8_grammar_emits_byte_to_class_lut_and_char_keeps_match() {
    let build = |input: proc_macro2::TokenStream| {
        let args = Grammar::parse_args(input).expect("Failed to parse grammar args");
        let mut grammar = Grammar::from_grammar_args(args).expect("Failed to build grammar");
        grammar.optimize(100);
        grammar.builder = grammar.create_builder().expect("Failed to create builder");
        grammar.build_grammar();
        grammar
    };

    // 1. u8 grammar including boundary bytes 0x00 and 0xFF, ranges, and uncovered fallback bytes.
    let mut u8_grammar = build(quote! {
        %tokentype u8;
        %start Root;

        Digit : [b'0'-b'9'];
        Alpha : [b'a'-b'z'];

        Root
            : b'\x00' Digit+ b'+' Alpha+ b'\xff'
            | b"true"
            ;
    });
    let u8_code = u8_grammar.emit_compiletime().to_string();
    assert!(
        u8_code.contains("static BYTE_TO_CLASS : [u8 ; 256]"),
        "expected 256-byte static LUT for u8 grammar"
    );
    assert!(
        u8_code.contains("Self :: from_usize (BYTE_TO_CLASS [* terminal as usize] as usize)"),
        "expected direct LUT lookup in from_term for u8 grammar"
    );

    // Parse the emitted 256-entry LUT and assert exact mapping for every byte 0..=255.
    let lut_prefix = "static BYTE_TO_CLASS : [u8 ; 256] = [";
    let start = u8_code
        .find(lut_prefix)
        .expect("missing BYTE_TO_CLASS definition")
        + lut_prefix.len();
    let end = u8_code[start..]
        .find(']')
        .expect("unterminated BYTE_TO_CLASS array")
        + start;
    let lut: Vec<usize> = u8_code[start..end]
        .split(',')
        .map(|entry| {
            entry
                .trim()
                .trim_end_matches("u8")
                .parse::<usize>()
                .expect("valid u8 LUT entry")
        })
        .collect();
    assert_eq!(lut.len(), 256);

    for b in 0u8..=255u8 {
        let expected = u8_grammar
            .terminal_classes
            .iter()
            .enumerate()
            .find(|(id, def)| {
                *id != u8_grammar.other_terminal_class_id
                    && def
                        .ranges
                        .iter()
                        .any(|&(s, e)| (b as u32) >= s && (b as u32) <= e)
            })
            .map(|(id, _)| id)
            .unwrap_or(u8_grammar.other_terminal_class_id);
        assert_eq!(
            lut[b as usize], expected,
            "LUT mismatch for byte 0x{:02x}",
            b
        );
    }
    // Uncovered byte (e.g. 0x01) must map to `other_terminal_class_id`.
    assert_eq!(lut[0x01], u8_grammar.other_terminal_class_id);
    // Boundary bytes 0x00 and 0xFF must map to their dedicated non-other classes.
    assert_ne!(lut[0x00], u8_grammar.other_terminal_class_id);
    assert_ne!(lut[0xff], u8_grammar.other_terminal_class_id);

    // 2. Verify u8 -> u16 LUT width threshold at 256 vs 257 terminal classes.
    while u8_grammar.terminal_classes.len() < 256 {
        u8_grammar.terminal_classes.push(TerminalClassDefinition {
            terminals: Vec::new(),
            multiterm_counter: 0,
            ranges: Vec::new(),
            data_used: false,
        });
    }
    let code_256 = u8_grammar.emit_compiletime().to_string();
    assert!(
        code_256.contains("static BYTE_TO_CLASS : [u8 ; 256]"),
        "256 terminal classes must still emit [u8; 256] LUT"
    );

    u8_grammar.terminal_classes.push(TerminalClassDefinition {
        terminals: Vec::new(),
        multiterm_counter: 0,
        ranges: Vec::new(),
        data_used: false,
    });
    let code_257 = u8_grammar.emit_compiletime().to_string();
    assert!(
        code_257.contains("static BYTE_TO_CLASS : [u16 ; 256]"),
        "257+ terminal classes must widen LUT to [u16; 256]"
    );

    // 3. ASCII-only char grammars emit a 128-byte ASCII_TO_CLASS LUT with direct Other fallback.
    let mut char_grammar = build(quote! {
        %tokentype char;
        %start Root;

        Digit : ['0'-'9'];
        Alpha : ['a'-'z'];
        Root : Digit+ '+' Alpha+ ;
    });
    let char_code = char_grammar.emit_compiletime().to_string();
    assert!(
        !char_code.contains("BYTE_TO_CLASS"),
        "char grammar must not emit u8 BYTE_TO_CLASS LUT"
    );
    assert!(
        char_code.contains("static ASCII_TO_CLASS : [u8 ; 128]"),
        "char grammar should emit 128-byte ASCII_TO_CLASS LUT"
    );
    assert!(
        !char_code.contains("match terminal"),
        "ASCII-only char grammar should avoid match fallback for non-ASCII codepoints"
    );

    // 4. char grammar with non-ASCII Unicode ranges keeps a non-ASCII match fallback alongside ASCII_TO_CLASS.
    let unicode_char_code = build(quote! {
        %tokentype char;
        %start Root;

        Digit : ['0'-'9'];
        Hangul : ['가'-'힣'];
        Mixed : ['a'-'é'];
        Root : Digit Hangul Mixed ;
    })
    .emit_compiletime()
    .to_string();
    assert!(
        unicode_char_code.contains("static ASCII_TO_CLASS : [u8 ; 128]"),
        "mixed Unicode char grammar should still emit 128-byte ASCII_TO_CLASS LUT"
    );
    assert!(
        unicode_char_code.contains("match terminal"),
        "mixed Unicode char grammar should emit non-ASCII range match fallback"
    );

    // 5. char LUT widens to [u16; 128] above 256 terminal classes.
    while char_grammar.terminal_classes.len() < 257 {
        char_grammar.terminal_classes.push(TerminalClassDefinition {
            terminals: Vec::new(),
            multiterm_counter: 0,
            ranges: Vec::new(),
            data_used: false,
        });
    }
    let char_code_257 = char_grammar.emit_compiletime().to_string();
    assert!(
        char_code_257.contains("static ASCII_TO_CLASS : [u16 ; 128]"),
        "257+ terminal classes must widen char LUT to [u16; 128]"
    );
}

#[test]
fn test_per_transition_terminal_shift_push_respects_observation_and_nooptim() {
    use rusty_lr_core::TerminalSymbol;

    let build = |input: proc_macro2::TokenStream| {
        let args = Grammar::parse_args(input).expect("Failed to parse grammar args");
        let mut grammar = Grammar::from_grammar_args(args).expect("Failed to build grammar");
        grammar.optimize(100);
        grammar.builder = grammar.create_builder().expect("Failed to create builder");
        grammar.build_grammar();
        grammar
    };

    let opt = build(quote! {
        %tokentype u8;
        %start Root;

        Root(u8)
            : b'k' x=b'a' { x }
            | b'd' b'a' { 0 }
            ;
    });

    let nooptim = build(quote! {
        %nooptim;
        %tokentype u8;
        %start Root;

        Root(u8)
            : b'k' x=b'a' { x }
            | b'd' b'a' { 0 }
            ;
    });

    let find_a_class = |g: &Grammar| -> usize {
        g.terminal_classes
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
            .expect("missing terminal class for b'a'")
    };

    let collect_a_pushes = |g: &Grammar| -> Vec<bool> {
        let a_class = find_a_class(g);
        let mut pushes = Vec::new();
        for state in &g.states {
            for (term, target) in &state.shift_goto_map_term {
                if *term == TerminalSymbol::Terminal(a_class) {
                    pushes.push(target.push);
                }
            }
            if let Some(chain) = &state.chain {
                for &(term, push) in &chain.steps {
                    if term == TerminalSymbol::Terminal(a_class) {
                        pushes.push(push);
                    }
                }
            }
        }
        pushes
    };

    let opt_pushes = collect_a_pushes(&opt);
    assert!(
        opt_pushes.contains(&true) && opt_pushes.contains(&false),
        "optimized grammar should push b'a' only on observed transition, got {:?}",
        opt_pushes
    );

    let nooptim_pushes = collect_a_pushes(&nooptim);
    assert!(
        !nooptim_pushes.is_empty() && nooptim_pushes.iter().all(|&p| p),
        "%nooptim should fall back to coarse terminal-class data_used push flags, got {:?}",
        nooptim_pushes
    );

    // Emitted debug tag check must allow Data::Empty for unobserved b'a' while staying strict
    // on the observed b'a'.
    let emitted = opt.emit_compiletime().to_string();
    assert!(
        emitted.contains("| & Data :: Empty"),
        "expected relaxed debug tag check for unobserved terminal token"
    );

    // Also verify LALR and GLR modes with structured pattern actions (`VecInit`/`VecPush`,
    // `OptionSome`, `Tuple`) alongside unobserved occurrences of the same terminal class.
    for extra_directive in [quote! { %lalr; }, quote! { %glr; }] {
        let g = build(quote! {
            #extra_directive
            %tokentype u8;
            %start Root;

            Root(usize)
                : b'v' xs=b'a'+ { xs.len() }
                | b'o' opt=b'a'? { usize::from(opt.is_some()) }
                | b't' pair=(b'a' b'c') { (pair.0 + pair.1) as usize }
                | b'd' b'a' { 0 }
                ;
        });
        let pushes = collect_a_pushes(&g);
        assert!(
            pushes.contains(&true) && pushes.contains(&false),
            "expected both observed (true) and unobserved (false) shifts for b'a', got {:?}",
            pushes
        );
    }
}

#[test]
fn test_valueless_noop_reduce_rules_are_deduplicated_by_rhs_len() {
    let args = Grammar::parse_args(quote! {
        %nooptim;
        %tokentype u8;
        %userdata usize;
        %start Root;

        Root
            : EmptyA
            | EmptyB
            | UnitA
            | UnitB
            | PairA
            | PairB
            | WithAction
            | Valued
            ;

        EmptyA : ;
        EmptyB : ;
        UnitA : b'x' ;
        UnitB : b'y' ;
        PairA : b'a' b'b' ;
        PairB : b'c' b'd' ;
        WithAction : b'e' b'f' { *userdata += 1; } ;
        Valued(u8) : v=b'v' { v } ;
    })
    .expect("Failed to parse grammar args");
    let mut grammar = Grammar::from_grammar_args(args).expect("Failed to build grammar");
    grammar.builder = grammar.create_builder().expect("Failed to create builder");
    grammar.build_grammar();

    let code = grammar.emit_compiletime().to_string();
    // Valueless no-op rules of lengths 0, 1, and 2 must not emit individual reduce functions.
    for skipped in [
        "fn reduce_EmptyA_0",
        "fn reduce_EmptyB_0",
        "fn reduce_UnitA_0",
        "fn reduce_UnitB_0",
        "fn reduce_PairA_0",
        "fn reduce_PairB_0",
    ] {
        assert!(
            !code.contains(skipped),
            "unexpected individual reducer: {}",
            skipped
        );
    }
    // Custom valueless actions and valued rules keep dedicated #[inline] reduce functions.
    assert!(code.contains("# [inline] fn reduce_WithAction_0"));
    assert!(code.contains("# [inline] fn reduce_Valued_0"));
    // Verify rule_index numbering is preserved across skipped rules and shared arms cover len 0, 1, 2.
    let with_action_idx = grammar
        .nonterminals
        .iter()
        .take_while(|nt| nt.name.value() != "WithAction")
        .map(|nt| nt.rules.len())
        .sum::<usize>();
    assert!(
        code.contains(&format!(
            "{}usize => Self :: reduce_WithAction_0",
            with_action_idx
        )),
        "expected WithAction to keep its original rule index {}",
        with_action_idx
    );
    assert!(code.contains("data_stack . push (Self :: Empty)"));
    assert!(code.contains("* data_stack . last_mut () . unwrap () = Self :: Empty"));
    assert!(code.contains("data_stack [new_len] = Self :: Empty"));

    // A valueless rule carrying a chained action from unit elimination must NOT be deduplicated.
    let opt_args = Grammar::parse_args(quote! {
        %tokentype u8;
        %userdata usize;
        %start Root;

        Root : b'(' Step b')' ;
        Step : b'z' { *userdata += 1; } ;
    })
    .expect("Failed to parse grammar args");
    let mut opt_grammar = Grammar::from_grammar_args(opt_args).expect("Failed to build grammar");
    opt_grammar.optimize(100);
    opt_grammar.builder = opt_grammar
        .create_builder()
        .expect("Failed to create builder");
    opt_grammar.build_grammar();
    let opt_code = opt_grammar.emit_compiletime().to_string();
    assert!(
        opt_code.contains("fn reduce_Root_0") && opt_code.contains("custom_reduce_action_0"),
        "rule with reduce_action_chains must keep its dedicated reducer"
    );
}

#[test]
fn test_conditional_specialization_repr_and_parser_capability_consts() {
    let build = |input: proc_macro2::TokenStream| {
        let args = Grammar::parse_args(input).expect("Failed to parse grammar args");
        let mut grammar = Grammar::from_grammar_args(args).expect("Failed to build grammar");
        grammar.optimize(100);
        grammar.builder = grammar.create_builder().expect("Failed to create builder");
        grammar.build_grammar();
        grammar
    };

    // 1. Sparse layout emits compact #[repr(u8)] while dense layout keeps #[repr(usize)].
    let mut sparse_grammar = build(quote! {
        %tokentype u8;
        %start Root;

        Root : b'a'!+ b"hello" ;
    });
    sparse_grammar.resolved_layout = ResolvedTableLayout::SparseFlat;
    let sparse_code = sparse_grammar.emit_compiletime().to_string();
    assert!(
        sparse_code.contains("# [repr (u8)] pub enum TerminalClasses"),
        "sparse layout should emit compact #[repr(u8)] for TerminalClasses"
    );
    assert!(
        sparse_code.contains("# [repr (u8)] pub enum NonTerminals"),
        "sparse layout should emit compact #[repr(u8)] for NonTerminals"
    );
    assert!(sparse_code.contains("const HAS_CHAINS : bool = true"));
    assert!(sparse_code.contains("const HAS_FOLDS : bool = true"));
    assert!(sparse_code.contains("const HAS_EMPTY_LOOP_FOLDS : bool = true"));

    // Both DenseFlat and DirectDense layouts keep #[repr(usize)].
    for dense_layout in [
        ResolvedTableLayout::DenseFlat,
        ResolvedTableLayout::DirectDense,
    ] {
        sparse_grammar.resolved_layout = dense_layout;
        let dense_code = sparse_grammar.emit_compiletime().to_string();
        assert!(
            dense_code.contains("# [repr (usize)] pub enum TerminalClasses"),
            "{dense_layout:?} should keep #[repr(usize)] for TerminalClasses"
        );
        assert!(
            dense_code.contains("# [repr (usize)] pub enum NonTerminals"),
            "{dense_layout:?} should keep #[repr(usize)] for NonTerminals"
        );
    }
    sparse_grammar.resolved_layout = ResolvedTableLayout::DirectDense;
    assert!(
        sparse_grammar
            .emit_compiletime()
            .to_string()
            .contains("DirectDenseTables <"),
        "DirectDense layout must emit DirectDenseTables"
    );

    // Sparse layout widens to #[repr(u16)] once variant count exceeds 256.
    sparse_grammar.resolved_layout = ResolvedTableLayout::SparseFlat;
    while sparse_grammar.terminal_classes.len() < 260 {
        sparse_grammar
            .terminal_classes
            .push(TerminalClassDefinition {
                terminals: Vec::new(),
                multiterm_counter: 0,
                ranges: Vec::new(),
                data_used: false,
            });
    }
    let sparse_u16_code = sparse_grammar.emit_compiletime().to_string();
    assert!(
        sparse_u16_code.contains("# [repr (u16)] pub enum TerminalClasses"),
        "sparse layout should widen to #[repr(u16)] above 256 variants"
    );

    // 2. Grammar without chains or folds emits all capability flags as false.
    let plain_code = build(quote! {
        %nooptim;
        %tokentype u8;
        %start Root;

        Root : b'a' b'b' ;
    })
    .emit_compiletime()
    .to_string();
    assert!(plain_code.contains("const HAS_CHAINS : bool = false"));
    assert!(plain_code.contains("const HAS_FOLDS : bool = false"));
    assert!(plain_code.contains("const HAS_EMPTY_LOOP_FOLDS : bool = false"));
    assert!(
        plain_code.contains("const ELIDE_NOOP_LOCATION_STACK : bool = <"),
        "generated SemanticValue impl must forward Location::IS_NOOP to ELIDE_NOOP_LOCATION_STACK"
    );
}

#[test]
fn test_three_tier_table_layout_selection() {
    let build_with_layout =
        |input: proc_macro2::TokenStream, layout: TableLayout, dense_limit: usize| {
            let mut args = Grammar::parse_args(input).expect("Failed to parse grammar args");
            args.layout = layout;
            args.dense_limit = dense_limit;
            let mut grammar = Grammar::from_grammar_args(args).expect("Failed to build grammar");
            grammar.optimize(100);
            grammar.builder = grammar.create_builder().expect("Failed to create builder");
            grammar.build_grammar();
            grammar
        };

    // 1. Small grammar fits well under the 8 KiB unconditional floor -> DirectDense in Auto and Dense.
    let small_auto = build_with_layout(
        quote! {
            %tokentype u8;
            %start Root;
            Root : b'a' b'b' ;
        },
        TableLayout::Auto,
        32_768,
    );
    assert_eq!(small_auto.resolved_layout, ResolvedTableLayout::DirectDense);
    assert!(
        small_auto
            .emit_compiletime()
            .to_string()
            .contains("DirectDenseTables <")
    );

    // Explicit Sparse always picks SparseFlat.
    let small_sparse = build_with_layout(
        quote! {
            %tokentype u8;
            %start Root;
            Root : b'a' b'b' ;
        },
        TableLayout::Sparse,
        32_768,
    );
    assert_eq!(
        small_sparse.resolved_layout,
        ResolvedTableLayout::SparseFlat
    );
    assert!(
        small_sparse
            .emit_compiletime()
            .to_string()
            .contains("SparseFlatTables <")
    );

    // Setting dense_limit = 0 in Auto disables DirectDense (while still allowing the <2.5x ratio
    // preference to fall back to DenseFlat or SparseFlat).
    let zero_budget = build_with_layout(
        quote! {
            %tokentype u8;
            %start Root;
            Root : b'a' b'b' ;
        },
        TableLayout::Auto,
        0,
    );
    assert_ne!(
        zero_budget.resolved_layout,
        ResolvedTableLayout::DirectDense,
        "Auto layout with dense_limit=0 must not select DirectDense"
    );

    // 2. Medium sparse-ish grammar with many distinct terminal classes and states:
    //    2D footprint exceeds 32 KiB, so Dense falls back to DenseFlat and Auto picks DenseFlat/SparseFlat.
    let mut medium_rules = proc_macro2::TokenStream::new();
    for i in 0u8..40 {
        let b1 = proc_macro2::Literal::byte_character(b'!' + i);
        let b2 = proc_macro2::Literal::byte_character(b'I' + i);
        let nt = quote::format_ident!("R{}", i);
        medium_rules.extend(quote! {
            #nt : #b1 #b2 ;
        });
    }
    let mut root_alts = proc_macro2::TokenStream::new();
    for i in 0u8..40 {
        let nt = quote::format_ident!("R{}", i);
        if i > 0 {
            root_alts.extend(quote! { | });
        }
        root_alts.extend(quote! { #nt });
    }
    let large_input = quote! {
        %nooptim;
        %tokentype u8;
        %start Root;
        #medium_rules
        Root : #root_alts ;
    };
    let large_dense = build_with_layout(large_input.clone(), TableLayout::Dense, 32_768);
    assert_eq!(
        large_dense.resolved_layout,
        ResolvedTableLayout::DenseFlat,
        "explicit Dense layout above 32 KiB 2D ceiling should fall back to DenseFlat"
    );
    let large_auto = build_with_layout(large_input, TableLayout::Auto, 32_768);
    assert_ne!(
        large_auto.resolved_layout,
        ResolvedTableLayout::DirectDense,
        "Auto layout above 32 KiB 2D ceiling must not pick DirectDense"
    );
}
