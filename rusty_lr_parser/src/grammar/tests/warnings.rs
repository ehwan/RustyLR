use super::*;

fn count(grammar: &Grammar, name: &str) -> usize {
    grammar.warnings.iter().filter(|w| w.name() == name).count()
}

#[test]
fn positional_values_check_the_source_type_before_inlining() {
    let g = build_grammar_only(quote! {
        %tokentype char; %start S;
        S(char): A 'b' { $1.to_ascii_uppercase() };
        A: 'a';
    });
    let w = g
        .warnings
        .iter()
        .find(|w| w.name() == "valueless_reference")
        .unwrap();
    assert_eq!(w.suggestion(&g), "%allow valueless_reference(S);");
    assert_eq!(w.locations().len(), 2);
    assert_eq!(
        w.to_compile_warning(&g, &g.span_manager)
            .to_string()
            .matches("deprecated")
            .count(),
        1
    );

    for body in [
        quote! { S(char): A { $1 }; A(_): 'a'; },
        quote! { S(char): A { $1 }; A(char): 'a'; },
        quote! { S: A { let _ = @1; }; A: 'a'; },
        quote! { S: A { let _ = stringify!($1); }; A: 'a'; },
    ] {
        let g = build_grammar_only(quote! { %tokentype char; %start S; #body });
        assert_eq!(count(&g, "valueless_reference"), 0, "{body}");
    }
}

#[test]
fn empty_sets_use_the_final_set_and_the_actual_token_domain() {
    for (decl, body, expected) in [
        (quote! {u8}, quote! {S: [^b'\x00'-b'\xff'];}, 1),
        (
            quote! {u8},
            quote! {S: [^b'\x00'-b'\x7f' b'\x80'-b'\xff'];},
            1,
        ),
        // The entire domain occurs, but only 255 bytes are excluded.
        (quote! {u8}, quote! {S: [^b'\x00'-b'\xfe'] b'\xff';}, 0),
        (quote! {char}, quote! {S: [^'\0'-'\u{10ffff}'];}, 1),
        (quote! {char}, quote! {S: 'a' | [];}, 1),
        (quote! {char}, quote! {S: 'a' | ['a']-['a'];}, 1),
        (quote! {u8}, quote! {S: b'x' | [b'a']-[^b'b'];}, 1),
        (quote! {char}, quote! {S: ['a' 'b']-[^'b' 'c'];}, 0),
        (
            quote! {Tok},
            quote! {%token a Tok::A; %token b Tok::B; S: [^a b];},
            0,
        ),
    ] {
        let g = build_grammar_only(quote! { %tokentype #decl; %start S; #body });
        assert_eq!(count(&g, "empty_terminal_set"), expected, "{body}");
    }
}

#[test]
fn empty_sets_do_not_become_undefined_symbols_or_recursive_rules() {
    for mode in [quote! {}, quote! {%optimize none;}] {
        for body in [
            quote! {S: [b'a']-[^b'b'] | b'x';},
            quote! {S: [] | b'x' | b'x';},
            quote! {S: []?;},
            quote! {S: M | b'x'; M: [];},
        ] {
            let g = build_full(quote! {%tokentype u8; %start S; #mode #body});
            assert_eq!(count(&g, "empty_terminal_set"), 1, "{mode} {body}");
        }
        let mut invalid = build_grammar_only(quote! {
            %tokentype u8; %start S; #mode S: [b'a']-[^b'b'];
        });
        invalid.optimize(10);
        assert!(matches!(
            invalid.create_builder(),
            Err(ParseError::UnproductiveStart { .. })
        ));
    }
}

#[test]
fn range_diagnostics_see_source_items_before_union_and_difference() {
    for (body, mixed, overlap) in [
        (quote! { %tokentype u8; S: ([b'A'-b'z'] b'!')+; }, 1, 0),
        (quote! { %tokentype char; S: ['A'-'Z' 'a'-'z']; }, 0, 0),
        (quote! { %tokentype char; S: ['A'-'z']-['['-'\x60']; }, 0, 0),
        (quote! { %tokentype char; S: ['a' '\x61' 'a']; }, 0, 2),
        (quote! { %tokentype char; S: [^'a'-'f' 'c'-'m']; }, 0, 1),
        (
            quote! { %tokentype Tok; %token a Tok::A; %token b Tok::B; %token c Tok::C; S: [a-c b]; },
            0,
            1,
        ),
    ] {
        let g = build_grammar_only(quote! { %start S; #body });
        assert_eq!(count(&g, "mixed_case_range"), mixed, "{body}");
        assert_eq!(count(&g, "overlapping_set_items"), overlap, "{body}");
    }
}

#[test]
fn repeated_names_need_a_named_read_and_implicit_binding() {
    for (body, ambiguous, shadow) in [
        (quote! { T T { (T,$2) } }, 1, 0),
        (quote! { T='a' T { (T,$2) } }, 1, 0),
        (quote! { T T { let _ = @T; ($1,$2) } }, 1, 0),
        (quote! { T T { ($1,$2) } }, 0, 0),
        (quote! { T T { let T=$1; (T,$2) } }, 0, 0),
        (quote! { T T { let id=|T| T; (id(T), $1) } }, 1, 0),
        (quote! { T T { let id=|T| T; (id($2), $1) } }, 0, 0),
        (quote! { T T { let T=T; (T,$1) } }, 1, 0),
        (
            quote! { T T { #[allow(unused_mut)] let mut T=$1; (T,$2) } },
            0,
            0,
        ),
        (quote! { T T { #[cfg(any())] let T=$1; (T,$2) } }, 0, 0),
        (quote! { T T { fn T() -> char { 'x' } (T(),$2) } }, 0, 0),
        (quote! { T T { use other::T; (T,$2) } }, 0, 0),
        (quote! { T T { let _=stringify!(T); ($1,$2) } }, 0, 0),
        (quote! { x=T x=T { (x,$2) } }, 0, 1),
    ] {
        let g = build_grammar_only(quote! {
            %tokentype char; %start S;
            S((char,char)): #body; T(char): ['a'-'b'];
        });
        assert_eq!(count(&g, "ambiguous_binding"), ambiguous, "{body}");
        assert_eq!(count(&g, "binding_shadow"), shadow, "{body}");
        assert_eq!(count(&g, "unused_binding"), 0, "{body}");
    }
}

#[test]
fn alias_uses_include_locations_captures_positions_and_precedence() {
    for (body, unused) in [
        (quote! { S((char,char)): l=T r=T { (l,l) }; }, 1),
        (quote! { S((char,char)): l=T r=T { ($1,$2) }; }, 0),
        (quote! { S(char): l=T r=T { let _=@r; l }; }, 0),
        (quote! { S(char): l=T r=T { let _=@2; l }; }, 0),
        (quote! { S(String): l=T r=T { format!("{l}{r}") }; }, 0),
        (quote! { S(char): l=T _r=T { l }; }, 0),
        (quote! { S(char): l=T r=T { (|r| r)(l) }; }, 1),
        (
            quote! { S(char): l=T r=T { if let Some(r)=Some(l) {r} else {r} }; },
            0,
        ),
        (quote! { S(char): a=T; }, 0),
        (quote! { %left '+'; S(char): l=T op='+' %prec op { l }; }, 0),
    ] {
        let g = build_grammar_only(quote! {
            %tokentype char; %start S; #body T(char): ['a'-'b'];
        });
        assert_eq!(count(&g, "unused_binding"), unused, "{body}");
    }
}

#[test]
fn exceptions_ignore_conflict_free_states_even_when_their_cores_match() {
    for flags in [quote! {}, quote! {%optimize none;}] {
        let g = build_full(quote! {
            %tokentype char; %start S; #flags %deny conflicts;
            %allow reduce_reduce_conflict(['d' 'e']);
            S:'a' A 'd'|'b' A 'e'|'a' B 'e'|'b' B 'd';
            A:'c'; B:'c';
        });
        assert_eq!(count(&g, "unused_conflict_allow"), 1);
        assert!(g.render_conflict_errors().is_empty());
    }
    let g = build_full(quote! {
        %tokentype char; %start S; %allow shift_reduce_conflict;
        %allow reduce_reduce_conflict($);
        %allow unused_conflict_allow(reduce_reduce_conflict);
        S:'n';
    });
    let w = g
        .warnings
        .iter()
        .find(|w| w.name() == "unused_conflict_allow")
        .unwrap();
    assert_eq!(count(&g, "unused_conflict_allow"), 1);
    assert!(g.is_warning_allowed(w));
}

#[test]
fn equal_precedence_without_associativity_keeps_the_conflict() {
    for mode in [quote! {}, quote! {%optimize none;}] {
        for (flags, errors, stale) in [
            (quote! {%precedence '+';}, 1, 0),
            (
                quote! {%precedence '+'; %allow shift_reduce_conflict('+');},
                0,
                0,
            ),
            (quote! {%left '+'; %allow shift_reduce_conflict('+');}, 0, 1),
        ] {
            let g = build_full(quote! {
                %tokentype char; %start S; #mode %deny conflicts; #flags
                S: S '+' S | 'n';
            });
            assert_eq!(g.render_conflict_errors().len(), errors, "{mode} {flags}");
            assert_eq!(count(&g, "unused_conflict_allow"), stale, "{mode} {flags}");
        }
    }
}

#[test]
fn merged_alternatives_are_not_evidence_of_a_compared_override() {
    let g = build_full(quote! {
        %tokentype char; %start S; %left '+';
        S: 'x' %prec '+' | 'y' %prec '+';
    });
    assert_eq!(count(&g, "unused_precedence"), 1);
    assert_eq!(count(&g, "unused_associativity"), 0);
    assert_eq!(count(&g, "unused_precedence_symbol"), 0);
    assert_eq!(count(&g, "unused_prec_override"), 0);
}

#[test]
fn conflict_exceptions_are_checked_per_target_after_priority() {
    for (rules, stale) in [
        (quote! {S: 'a' | 'a';}, 1),
        (quote! {S: 'a' %dprec 1 | 'a';}, 2),
    ] {
        let g = build_full(quote! {
            %tokentype char; %start S; %deny conflicts;
            %allow reduce_reduce_conflict($);
            %allow reduce_reduce_conflict('a');
            #rules
        });
        assert_eq!(count(&g, "unused_conflict_allow"), stale);
        assert!(g.render_conflict_errors().is_empty());
    }
}

#[test]
fn precedence_warnings_prefer_unused_levels_then_members_over_overrides() {
    for mode in [quote! {}, quote! {%optimize none;}] {
        let mut g = build_full(quote! {
            %tokentype char; %start S; #mode
            %allow shift_reduce_conflict_resolved;
            %allow unused_associativity(Neg);
            %allow unused_precedence_symbol('-');
            %allow unused_prec_override(S);
            %left '+' '-'; %right Neg; %left Dead;
            S: S '+' S | '-' S %prec Neg | 'n' %prec Neg | 'x' %prec '-' | 'y' %prec Dead;
        });
        g.build_grammar_with_analysis_state(Some(0));
        for name in [
            "unused_associativity",
            "unused_precedence_symbol",
            "unused_prec_override",
            "unused_precedence",
        ] {
            assert_eq!(count(&g, name), 1, "{mode} {name}");
            let w = g.warnings.iter().find(|w| w.name() == name).unwrap();
            assert_eq!(
                g.is_warning_allowed(w),
                name != "unused_precedence",
                "{name}"
            );
        }
        let g = build_full(quote! {
            %tokentype char; %start S; #mode
            %left '+' '-';
            S: S op='+' S %prec op | S '-' S | 'n';
        });
        for name in [
            "unused_precedence",
            "unused_associativity",
            "unused_precedence_symbol",
            "unused_prec_override",
        ] {
            assert_eq!(count(&g, name), 0, "{mode} {name}");
        }
    }
}
