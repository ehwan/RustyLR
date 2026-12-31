use super::*;
use crate::error::{ArgError, ParseError};
use crate::nonterminal_info::ReduceAction;
use crate::parser::args::{PatternArgs, TableLayout};
use std::collections::BTreeMap;

#[test]
fn grammar_allocation_error_has_no_input_span() {
    use crate::error::ParseArgError;
    use crate::parser::location::Location;
    let err = ParseArgError::Allocation(rusty_lr_core::parser::AllocationError);
    assert_eq!(err.location(), Location::CallSite);
    assert_eq!(err.short_message(), "parser allocation failed");
}

#[test]
fn grammar_stack_ranges_preserve_error_positions_and_eof() {
    use crate::parser::location::Location::Range;

    // Input positions include empty spans. Only failures without a source
    // position (such as allocation failure) use CallSite.
    for (input, expected) in [
        (quote! {}, Range(0, 0)),
        (quote! { ? }, Range(0, 1)),
        (quote! { S: }, Range(2, 2)),
    ] {
        let Err((err, spans)) = Grammar::parse_args(input) else {
            panic!("expected a grammar error");
        };
        assert_eq!(err.location(), expected);
        if expected == Range(0, 0) {
            assert!(spans.get_byterange(&expected).is_none());
            assert_eq!(
                spans.get_span_in_location(&expected).byte_range(),
                proc_macro2::Span::call_site().byte_range(),
            );
        }
    }
    let args = Grammar::parse_args(quote! { %start S; S: [%]; }).unwrap();
    assert_eq!(args.error_recovered.len(), 1);
    assert_eq!(args.error_recovered[0].location, Range(7, 8));
}

#[test]
fn grammar_stack_ranges_preserve_compound_and_split_tokens() {
    use crate::parser::location::Location::Range;

    // The lexer splits the separator pattern into tokens and retains the
    // action body as a single token.
    let args = Grammar::parse_args(quote! {
        %start S; S: x=$sep('a', ',', +, trailing) { x };
    })
    .unwrap();
    assert!(args.error_recovered.is_empty());
    let rule = &args.rules[0].rule_lines[0];
    assert_eq!(rule.separator_location, Range(5, 6));
    assert_eq!(rule.tokens[0].0.as_ref().unwrap().location(), Range(6, 7));
    assert!(matches!(
        &rule.tokens[0].1,
        PatternArgs::Sep {
            location: Range(8, 19),
            trailing: Some(Range(17, 18)),
            ..
        }
    ));
    assert_eq!(args.span_manager.spans.len(), 21);
}

#[test]
fn directives_rules_sep_and_box() {
    let simple = Grammar::parse_args(quote! {
        %tokentype char;
        %start Expr;
        Expr : 'a';
    })
    .unwrap();
    assert!(simple.error_recovered.is_empty());
    assert_eq!(simple.token_typename[0].1.to_string(), "char");
    assert_eq!(simple.start_rule_name[0].value(), "Expr");
    assert!(matches!(
        simple.rules[0].rule_lines[0].tokens[0].1,
        PatternArgs::Char(ref c) if *c.value() == 'a'
    ));

    for input in [
        quote! { %tokentype u8; %start Expr; %error MyError; Expr : b'a'; },
        quote! { %tokentype u8; %start Expr; %moduleprefix ::my_prefix; Expr : b'a'; },
        quote! { %tokentype u8; %start Expr; %left b'+' b'-'; Expr : b'a'; },
        quote! { %tokentype char; %start Expr; Expr : Term | Expr '+' Term; Term : 'a'* | dollar_ident=ident; },
        quote! { %tokentype char; %start Expr; Expr : $sep(Term, ',', +); Term : 'a'; },
    ] {
        let args = Grammar::parse_args(input).unwrap();
        assert!(args.error_recovered.is_empty());
    }

    assert_eq!(simple.layout, TableLayout::Auto);

    let boxed = build_grammar_only(quote! {
        %tokentype box MyToken;
        %token a MyToken::A;
        %start Expr;
        Expr(box MyType) : a { MyType };
    });
    assert!(boxed.is_tokentype_boxed);
    assert_eq!(boxed.token_typename.to_string(), "MyToken");
    let expr = &boxed.nonterminals[boxed.nonterminals_index["Expr"]];
    assert!(expr.ruletype_boxed);
    assert_eq!(expr.ruletype.as_ref().unwrap().to_string(), "MyType");
    let code = boxed.emit_compiletime().to_string();
    assert!(code.contains("Box"));
    assert!(code.contains("try_box_in"));
    assert!(code.contains("* val") || code.contains("*val"));
}

#[test]
fn lazy_quantifiers_work_by_default() {
    let args = Grammar::parse_args(quote! {
        %tokentype char;
        %start S;
        S : 'a'*? 'b'+? 'c'?? $sep('d', ',', *?) $sep('e', ',', +?) ('f'*)?;
    })
    .unwrap();
    assert!(args.error_recovered.is_empty());
    let tokens = &args.rules[0].rule_lines[0].tokens;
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
    assert!(matches!(
        tokens[5].1,
        PatternArgs::Question { lazy: false, .. }
    ));

    let default = build_grammar_only(quote! {
        %tokentype char; %start S;
        S : 'a'*? 'b'+? 'c'?? $sep('d', ',', *?);
    });
    assert!(default.warnings.is_empty());
}

#[test]
fn grammar_parse_error_recovery() {
    let cases = [
        (
            quote! { %tokentype char; %start Expr; %error MyError; %left; Expr : 'a'; },
            1,
            "precedence",
        ),
        (
            quote! { %tokentype char; %start Expr; Expr : 'a' = ; Term : 'b'; },
            2,
            "Expected reduce action block or rule terminator",
        ),
        (
            quote! { %tokentype char; %start Expr; Expr : lhs= % 'a'; Term : 'b'; },
            2,
            "Expected pattern after symbol binding",
        ),
        (
            quote! { %tokentype char; %start Expr; Expr : [ % ]; Term : 'b'; },
            2,
            "Expected terminal set item",
        ),
        (
            quote! { %tokentype char; %start Expr; %allow shift_reduce_conflict_resolved(%); Expr : 'a'; },
            1,
            "Expected diagnostic suppression target",
        ),
        (
            quote! { %tokentype char; %start Expr; Expr : { 1 } = ; Term : 'b'; },
            2,
            "Expected semicolon or rule alternative",
        ),
    ];
    for (input, expected_rules, expected_msg_substr) in cases {
        let args = Grammar::parse_args(input).unwrap();
        assert!(!args.error_recovered.is_empty());
        assert!(
            args.error_recovered
                .iter()
                .any(|e| e.message.contains(expected_msg_substr)
                    || e.message.contains("Expected <ident>")),
            "missing {expected_msg_substr:?} in {:?}",
            args.error_recovered
                .iter()
                .map(|e| &e.message)
                .collect::<Vec<_>>()
        );
        assert_eq!(args.rules.len(), expected_rules);
    }
}

#[test]
fn bison_and_symbol_variable_substitutions() {
    // Valid Bison variables
    let ok = Grammar::parse_args(quote! {
        %tokentype char;
        %start Expr;
        Expr(i32) : 'a' 'b' { $1 as i32 + $2 as i32 + @0.to_range().start as i32 + @1.to_range().start as i32 };
    })
    .unwrap();
    assert!(Grammar::from_grammar_args(ok).is_ok());

    // $0 and out-of-range errors
    let zero =
        Grammar::parse_args(quote! { %tokentype char; %start Expr; Expr(i32) : 'a' 'b' { $0 }; })
            .unwrap();
    assert!(matches!(
        Grammar::from_grammar_args(zero),
        Err(ParseError::BisonVariableZero(_))
    ));

    for bad in [
        quote! { %tokentype char; %start Expr; Expr(i32) : 'a' 'b' { $3 }; },
        quote! { %tokentype char; %start Expr; Expr(i32) : 'a' 'b' { @3.to_range().start as i32 }; },
    ] {
        let args = Grammar::parse_args(bad).unwrap();
        assert!(matches!(
            Grammar::from_grammar_args(args),
            Err(ParseError::BisonVariableOutOfRange { .. })
        ));
    }

    // Symbol variable substitution
    let vars = build_grammar_only(quote! {
        %tokentype MyToken;
        %location MyLoc;
        %error MyErr;
        %moduleprefix ::my_prefix;
        %token a MyToken::A;
        %start Expr;
        Expr($tokentype) : a { $tokentype };
        Term($location) : a { $location };
        Rule4($error) : a { $error };
        Rule5($moduleprefix) : a { $moduleprefix };
        Rule6($a) : a { $a };
        Rule7($Expr) : a { $Expr };
    });
    for (nt, expected) in [
        ("Expr", "MyToken"),
        ("Term", "MyLoc"),
        ("Rule4", "MyErr"),
        ("Rule5", ":: my_prefix"),
        ("Rule6", "MyToken :: A"),
        ("Rule7", "MyToken"),
    ] {
        let idx = vars.nonterminals_index[nt];
        assert_eq!(
            vars.nonterminals[idx]
                .ruletype
                .as_ref()
                .unwrap()
                .to_string(),
            expected
        );
    }

    // Circular dependency
    let circ = Grammar::parse_args(quote! {
        %tokentype Token; %token a Token::A; %token b Token::B; %start Expr;
        Expr($Term) : a;
        Term($Expr) : b;
    })
    .unwrap();
    match Grammar::from_grammar_args(circ) {
        Err(ParseError::CircularDependency { path, .. }) => {
            assert!(path.contains(&"nonterm:Expr".to_string()));
            assert!(path.contains(&"nonterm:Term".to_string()));
        }
        Err(e) => panic!("expected CircularDependency, got {e:?}"),
        Ok(_) => panic!("expected CircularDependency, got Ok"),
    }

    // Unknown variable fallback
    let unk = build_grammar_only(quote! {
        %tokentype Token; %token a Token::A; %start Expr;
        Expr : a { $unknown_var };
    });
    let rule = &unk.nonterminals[unk.nonterminals_index["Expr"]].rules[0];
    let ReduceAction::Custom(custom) = rule.reduce_action.as_ref().unwrap() else {
        panic!("expected Custom action");
    };
    assert!(custom.body.to_string().contains("$ unknown_var"));
}

#[test]
fn multiple_and_duplicate_start_symbols() {
    let multi = build_grammar_only(quote! {
        %tokentype char; %start Expr; %start Stmt;
        Expr : 'a'; Stmt : 'b';
    });
    assert_eq!(multi.start_rule_names.len(), 2);
    assert_eq!(multi.start_rule_names[0].value(), "Expr");
    assert_eq!(multi.start_rule_names[1].value(), "Stmt");

    let dup = Grammar::parse_args(quote! {
        %tokentype char; %start Expr; %start Expr; Expr : 'a';
    })
    .unwrap();
    let err = Grammar::arg_check_error(&dup).unwrap_err();
    assert!(matches!(err, ArgError::DuplicateStartSymbol { ref name, .. } if name == "Expr"));
}

#[test]
fn allocator_is_a_type_variable() {
    let grammar = build_grammar_only(quote! {
        %tokentype char;
        %start S;
        S(Ast<$allocator>): x='x'+ {Ast(x)};
    });
    let name = grammar.nonterminals[grammar.nonterminals_index["S"]]
        .ruletype
        .as_ref()
        .unwrap();
    assert!(name.to_string().contains("__RustyLRAllocator"));
}

#[test]
fn token_type_is_independent_of_context_allocator() {
    for definition in [
        quote! { %tokentype Token<$allocator>; },
        quote! { %tokentype box Token<Pair<($allocator, usize)>>; },
        quote! { %tokentype $location; %location Token<$allocator>; },
    ] {
        let args = Grammar::parse_args(quote! {
            #definition
            %start S;
            %token x Token::X;
            S: x;
        })
        .unwrap();
        let directive = args.token_typename[0].0;
        assert!(matches!(
            Grammar::from_grammar_args(args),
            Err(ParseError::AllocatorInTokenType(loc)) if loc == directive
        ));
    }

    build_grammar_only(quote! {
        %tokentype Token<Global>;
        %error Vec<char, $allocator>;
        %start S;
        %token x Token::X;
        S: x;
    });
}

#[test]
fn counted_suffix_is_distinct_from_a_rust_action() {
    use crate::error::Warning;
    let grammar = build_grammar_only(quote! {
        %tokentype char; %start S;
        S: 'a'{8} | 'b' { 2 } | 'c'{3,3} | 'd'{1,2}? | 'e'{2} 'f'
          | 'x'{4}! | ('y'{5}) | 'g' { 2 + 1 } | 'h' {{8}}
          | 'i'{3} { let _ = 1; } | 'j' %dprec 2 { 4 } | { 7 };
    });
    let counts: Vec<_> = grammar
        .warnings
        .iter()
        .filter_map(|w| {
            if let Warning::AmbiguousRepetition { count, .. } = w {
                assert!(
                    w.short_message(&grammar)
                        .contains(&format!("{{{{ {count} }}}}"))
                );
                Some(*count)
            } else {
                None
            }
        })
        .collect();
    assert_eq!(counts, [8, 2]);
    let g = build_grammar_only(quote! {
        %tokentype char; %start S; %allow ambiguous_repetition(S);
        S: 'a'{8};
    });
    assert!(
        g.warnings
            .iter()
            .any(|w| w.name() == "ambiguous_repetition" && g.is_warning_allowed(w))
    );
}

#[test]
fn invalid_counts_are_diagnosed_before_expansion() {
    for bounds in [
        "{,3}",
        "{4,2}",
        "{2,}",
        "{2,3,4}",
        "{257}",
        "{999999999999999999999999999999999}",
    ] {
        let src = format!("%tokentype char; %start S; S: 'a'{bounds};");
        let args = Grammar::parse_args(src.parse().unwrap()).unwrap();
        assert_eq!(args.error_recovered.len(), 1, "{bounds}");
        let range = args
            .span_manager
            .get_byterange(&args.error_recovered[0].location)
            .unwrap();
        assert_eq!(&src[range], bounds);
    }
}

#[test]
fn numeric_action_migration_help_survives_missing_action_errors() {
    let args = Grammar::parse_args(quote! {
        %tokentype char; %start S; S(usize): 'x'! {8};
    })
    .unwrap();
    let err = Grammar::from_grammar_args(args).err().unwrap();
    assert!(err.short_message().contains("{{ 8 }}"));
}

#[test]
fn sep_options_are_contextual_and_do_not_repurpose_a_comma() {
    let args = Grammar::parse_args(quote! {
        %tokentype char; %start S;
        S: $sep(trailing, ',') $sep(trailing, ',',) $sep(trailing, ',', trailing)
           $sep(trailing, ',', *?, trailing) $sep(trailing, ',', +, trailing)
           $sep(trailing, ',', +?, trailing);
        trailing: 'a';
    })
    .unwrap();
    assert!(args.error_recovered.is_empty());
    let options: Vec<_> = args.rules[0].rule_lines[0]
        .tokens
        .iter()
        .map(|(_, p)| {
            let PatternArgs::Sep {
                at_least_one,
                lazy,
                trailing,
                ..
            } = p
            else {
                panic!()
            };
            assert_eq!(p.to_string().ends_with(", trailing)"), trailing.is_some());
            (*at_least_one, *lazy, trailing.is_some())
        })
        .collect();
    assert_eq!(
        options,
        [
            (false, false, false),
            (false, false, false),
            (false, false, true),
            (false, true, true),
            (true, false, true),
            (true, true, true)
        ]
    );
    for invalid in [
        quote! { $sep('a', ',', +, typo) },
        quote! { $sep('a', ',', +,) },
        quote! { $sep('a', ',', trailing, trailing) },
        quote! { $sep('a', ',', *, trailing, trailing) },
    ] {
        let result = Grammar::parse_args(quote! {%tokentype char; %start S; S: #invalid;});
        assert!(
            result.is_err() || !result.unwrap().error_recovered.is_empty(),
            "{invalid}"
        );
    }
}

#[test]
fn trailing_requires_consuming_operands_even_through_forward_references() {
    for config in [quote! {}, quote! {%optimize none;}] {
        for (body, operand) in [
            (
                quote! { S: $sep(Item, ',', +, trailing); Item: Inner; Inner: | 'a'; },
                "item",
            ),
            (
                quote! { S: ($sep('a', Sep, trailing) '!')!; Sep: ','{0,1}; },
                "separator",
            ),
        ] {
            let args =
                Grammar::parse_args(quote! { %tokentype char; %start S; #config #body }).unwrap();
            assert!(
                matches!(Grammar::from_grammar_args(args), Err(ParseError::NullableSepOperand{kind, ..}) if kind == operand)
            );
        }
        build_grammar_only(
            quote! { %tokentype char; %start S; #config S: $sep('a'?, ',', +) $sep('a', ','?, *); },
        );
    }
}

#[test]
fn substitution_typos_use_original_spans_and_preserve_tokens() {
    let source = r#"
        %tokentype Token;
        %error Option<$tokentpe>;
        %token number Token::Number(_);
        %token other $nubmer;
        %start Expr;
        Expr(($allocatr, $allocatr)) : number {
            let _: Option<$Exrp> = None;
            let _: $error = None;
            let _: $errot = None;
            let _: $模块名 = None;
        };
        模块型 : other;
        %merge Expr { let _: $locaton = (); left };
    "#;
    let grammar = build_grammar_only(source.parse().unwrap());
    let mut found = BTreeMap::new();
    for warning in &grammar.warnings {
        if let Warning::SubstitutionTypo { name, candidate } = warning {
            let rendered = grammar.render_warning(warning);
            let range = grammar
                .span_manager
                .get_byterange(&rendered.primary_locations()[0])
                .unwrap();
            assert_eq!(range.start, source[..range.end].rfind('$').unwrap());
            assert_eq!(&source[range.clone()], format!("${name}"));
            assert!(rendered.title.contains(&format!("`${candidate}`")));
            assert!(found.insert(range.start, candidate.as_str()).is_none());
        }
    }
    assert_eq!(
        found.into_values().collect::<Vec<_>>(),
        [
            "tokentype",
            "number",
            "allocator",
            "allocator",
            "Expr",
            "error",
            "模块型",
            "location"
        ]
    );
    let nt = &grammar.nonterminals[grammar.nonterminals_index["Expr"]];
    let Some(ReduceAction::Custom(action)) = &nt.rules[0].reduce_action else {
        panic!()
    };
    assert!(action.body.to_string().contains("$ Exrp"));
}

#[test]
fn substitution_typos_require_a_unique_match_outside_macro_tokens() {
    let grammar = build_grammar_only(quote! {
        %tokentype Token<$allocatr>; %start Expr;
        %token card Token::Card;
        %token cart Token::Cart;
        %token cr Token::Cr;
        %token crates Token::Crates;
        Expr: card {
            macro_rules! m { ($tokentpye:ty $(, $Exrp:expr)*) => { $( $Exrp )* }; }
            m!($Exrp, ($tokentpye));
            m![$Exrp];
            m! { $Exrp }
            #[attr($Exrp)]
            let _ = "$Exrp";
            let _ = ($crate, $cap, $ca, $car, $unknown_var, $1, @$);
            let _: $Expr = $card;
        };
    });
    assert!(
        !grammar
            .warnings
            .iter()
            .any(|w| matches!(w, Warning::SubstitutionTypo { .. }))
    );
}

#[test]
fn substitution_typo_suppression_targets_the_unresolved_spelling() {
    for (allow, expected) in [
        ("", 2),
        ("%allow substitution_typo;", 0),
        ("%allow substitution_typo(Exrp);", 1),
        ("%allow substitution_typo(Expr);", 2),
    ] {
        let source =
            format!("%tokentype char; %start Expr; {allow} Expr: 'a' {{ $Exrp; $tokentpye }};");
        let args = Grammar::parse_args(source.parse().unwrap()).unwrap();
        let spans = args.span_manager.clone();
        let grammar = Grammar::from_grammar_args(args).unwrap();
        assert_eq!(
            grammar
                .warnings
                .iter()
                .filter(|w| !w.to_compile_warning(&grammar, &spans).is_empty())
                .count(),
            expected
        );
    }
}

#[test]
fn binding_shadow_tracks_only_explicit_names_per_alternative() {
    let grammar = build_grammar_only(quote! {
        %tokentype char; %start S;
        S: x=('a' | 'b')+ y='c' x='d'? x=$sep('e', ',') { let x = $1; let _ = (@x, @1, x); }
         | x='f' A A { let x = $2; let _ = x; }
         | A='g' A | A A='h'
         | _='i' _='j' | ('k' 'k')+ ('k' 'k')+
         | r#type='l' r#type='m' | r#value='n' value='o';
        A: x='p';
    });
    let warnings: Vec<_> = grammar
        .warnings
        .iter()
        .filter(|w| w.name() == "binding_shadow")
        .collect();
    assert_eq!(warnings.len(), 4, "{warnings:?}");
    assert_eq!(warnings[0].locations()[0], warnings[1].locations()[1]);
    for (warning, name) in warnings.iter().zip(["x", "x", "r#type", "value"]) {
        assert!(
            warning
                .short_message(&grammar)
                .contains(&format!("`{name}`"))
        );
        let report = grammar.render_warning(warning);
        assert_eq!(report.primary_locations(), &warning.locations()[..1]);
        assert_eq!(report.labels.len(), 2);
        let tokens = warning
            .to_compile_warning(&grammar, &grammar.span_manager)
            .to_string();
        assert_eq!(tokens.matches("deprecated").count(), 1, "{tokens}");
    }
}

#[test]
fn binding_shadow_suppression_targets_the_enclosing_nonterminal() {
    for (allow, remaining) in [
        (quote! { %allow binding_shadow; }, 0),
        (quote! { %allow binding_shadow(S); }, 1),
        (quote! { %allow binding_shadow(x); }, 2),
    ] {
        let grammar = build_grammar_only(quote! {
            %tokentype char; %start S; #allow
            S(char): x=A x='b' { x } | x { 'e' };
            A(char): x='c' x='d' { $1 };
            x: 'e';
        });
        let warnings: Vec<_> = grammar
            .warnings
            .iter()
            .filter(|w| w.name() == "binding_shadow")
            .collect();
        assert_eq!(warnings.len(), 2);
        assert_eq!(
            warnings[0].suggestion(&grammar),
            "%allow binding_shadow(S);"
        );
        assert_eq!(
            warnings
                .iter()
                .filter(|w| !grammar.is_warning_allowed(w))
                .count(),
            remaining
        );
        for warning in warnings {
            assert_eq!(
                warning
                    .to_compile_warning(&grammar, &grammar.span_manager)
                    .is_empty(),
                grammar.is_warning_allowed(warning)
            );
        }
    }
}

#[test]
fn binding_shadow_macro_note_points_to_the_previous_name() {
    let src = "%tokentype char; %start S;\nS: x='a'\n   x='b';";
    let grammar = build_grammar_only(src.parse().unwrap());
    let warning = grammar
        .warnings
        .iter()
        .find(|w| w.name() == "binding_shadow")
        .unwrap();
    let tokens = warning.to_compile_warning(&grammar, &grammar.span_manager);
    assert!(
        tokens.to_string().contains("Previous binding at 2:4"),
        "{tokens}"
    );
    let primary = tokens.into_iter().next().unwrap().span().start();
    assert_eq!((primary.line, primary.column), (3, 3));
}

#[test]
fn production_modifiers_are_limited_to_precedence_and_priority() {
    let ok = Grammar::parse_args(quote! {
        %tokentype Token; %start S; %token keep Token::Word;
        S(Token): keep %dprec 1 { keep };
    })
    .unwrap();
    assert!(ok.error_recovered.is_empty());
    Grammar::arg_check_error(&ok).unwrap();
    let old = Grammar::parse_args(quote! {
        %tokentype char; %start S; S: 'x' %keep { };
    })
    .unwrap();
    assert_eq!(old.error_recovered[0].message, "Expected %prec or %dprec");
}

#[test]
fn positional_error_can_be_reported_against_the_original_span_table() {
    let args = Grammar::parse_args(quote! {
        %tokentype char; %start S; S: 'x' { let _ = @2; };
    })
    .unwrap();
    let spans = args.span_manager.clone();
    let error = Grammar::from_grammar_args(args).err().unwrap();
    assert!(matches!(error, ParseError::BisonVariableOutOfRange { .. }));
    assert!(
        error
            .to_compile_error(&spans)
            .to_string()
            .contains("compile_error")
    );
}

#[test]
fn recovery_drops_only_discarded_nested_diagnostics() {
    let src = "A: 'a'{4,2}; S: ('b'{5,3} x=); B: 'c'{7,1}; T: [ % ];";
    let args = Grammar::parse_args(src.parse().unwrap()).unwrap();
    let errors = &args.error_recovered;
    assert_eq!(args.rules.len(), 4);
    assert_eq!(errors.len(), 4);
    let source = |i: usize| {
        &src[args
            .span_manager
            .get_byterange(&errors[i].location)
            .unwrap()]
    };
    assert_eq!(source(0), "{4,2}");
    // Recovery pops the inner count error and replaces the whole group.
    assert!(errors[1].message.contains("GROUP"));
    assert_eq!(source(2), "{7,1}");
    assert!(errors[3].message.contains("terminal set"));
}
