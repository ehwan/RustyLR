use super::*;
use crate::error::{ArgError, ParseError};
use crate::nonterminal_info::ReduceAction;
use crate::parser::args::{PatternArgs, TableLayout};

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
        quote! { %tokentype u8; %start Expr; %userdata UserData; %error MyError; Expr : b'a'; },
        quote! { %tokentype u8; %start Expr; %moduleprefix ::my_prefix; Expr : b'a'; },
        quote! { %tokentype u8; %start Expr; %left b'+' b'-'; Expr : b'a'; },
        quote! { %tokentype char; %start Expr; Expr : Term | Expr '+' Term; Term : 'a'* | dollar_ident=ident; },
        quote! { %tokentype char; %start Expr; Expr : $sep(Term, ',', +); Term : 'a'; },
    ] {
        let args = Grammar::parse_args(input).unwrap();
        assert!(args.error_recovered.is_empty());
    }

    let glr = Grammar::parse_args(quote! {
        %tokentype u8; %start Expr; %glr; Expr : b'a';
    })
    .unwrap();
    assert!(glr.glr);
    assert_eq!(glr.layout, TableLayout::Auto);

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
    assert!(code.contains("Box :: new") || code.contains("Box::new"));
    assert!(code.contains("* val") || code.contains("*val"));
}

#[test]
fn lazy_quantifiers_parse_and_glr_warnings() {
    let args = Grammar::parse_args(quote! {
        %glr;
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

    // Without %glr;, emits 8 warnings with spans; greedy/outer optional forms do not warn.
    let det = build_grammar_only(quote! {
        %tokentype char;
        %start S;
        S : A B C;
        A : ('a'*? 'b')+? ';' 'c'*?!;
        B : 'd'?? ';' $sep('e'*?, ',', *?) ';' $sep('f', ',', +?);
        C : ('g'+)? ';' 'h'*??;
    });
    let lazy_warns: Vec<_> = det
        .warnings
        .iter()
        .filter_map(|w| match w {
            Warning::LazyQuantifierWithoutGlr {
                nonterm_name,
                location,
                ..
            } => Some((w, nonterm_name.value().as_str(), *location)),
            _ => None,
        })
        .collect();
    assert_eq!(lazy_warns.len(), 8);
    assert!(lazy_warns.iter().all(|(w, _, loc)| {
        !det.is_warning_allowed(w) && det.span_manager.get_byterange(loc).is_some()
    }));

    // Targeted & global %allow suppression, and %glr; silence
    let targeted = build_grammar_only(quote! {
        %allow lazy_quantifier_without_glr(A);
        %tokentype char;
        %start S;
        S : A B;
        A : ('a'*? 'b')+? ';';
        B : $sep('b', ',', +?);
    });
    for w in &targeted.warnings {
        if let Warning::LazyQuantifierWithoutGlr { nonterm_name, .. } = w {
            assert_eq!(targeted.is_warning_allowed(w), nonterm_name.value() == "A");
        }
    }

    let global = build_grammar_only(quote! {
        %allow lazy_quantifier_without_glr;
        %tokentype char;
        %start S;
        S : 'a'*? ';' $sep('b', ',', *?);
    });
    assert!(global.warnings.iter().all(|w| global.is_warning_allowed(w)));

    let glr_g = build_grammar_only(quote! {
        %glr;
        %tokentype char;
        %start S;
        S : 'a'*? 'b'+? 'c'?? $sep('d', ',', *?);
    });
    assert!(
        !glr_g
            .warnings
            .iter()
            .any(|w| matches!(w, Warning::LazyQuantifierWithoutGlr { .. }))
    );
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
    });
    for (nt, expected) in [
        ("Expr", "MyToken"),
        ("Term", "MyLoc"),
        ("Rule3", "MyUser"),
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
