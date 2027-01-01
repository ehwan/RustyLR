//! Compare observable results, leaving the order of ties between builds open.
mod delivery {
    use std::ops::Range;
    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %error ();
        %start S;
        %allow shift_reduce_conflict('x');
        %allow reduce_reduce_conflict('x');
        %allow reduce_reduce_conflict($);
        S(((u8, Range<usize>),[u8;2])): 'p' a=A b=A { ((a+b,@a),[a, b]) };
        A(u8): Pad 'x' {{1}}
             | 'x' {{2}}
             | 'x' {{2}};
        Pad: Reject | Pair;
        Reject: { Err(())? };
        Pair: first=Empty last=Empty {
            assert_eq!(@first, @last);
            assert_eq!(@$, &@first);
        };
        Empty: ;
    }

    #[test]
    fn every_split_preserves_successes_duplicates_and_restored_state() {
        let input = [('p', 1..2), ('x', 7..8), ('x', 13..14)];
        let ctx = || SContext::new();
        let expected: Vec<_> = ctx()
            .parse_all_with_locations(input.clone())
            .unwrap()
            .map(Result::unwrap)
            .collect();
        assert_eq!(expected.len(), 9);
        for ((sum, span), data) in &expected {
            assert_eq!(*span, 7..8);
            assert_eq!(data.len(), 2);
            assert_eq!(*sum, data[0] + data[1]);
        }
        assert_eq!(
            expected.iter().filter(|(_, data)| data == &[2, 2]).count(),
            4
        );
        for split in 0..=input.len() {
            let (head, tail) = input.split_at(split);
            let mut c = ctx();
            for (ch, loc) in head.iter().cloned() {
                c.feed_location(ch, loc).unwrap();
                c.debug_check();
            }
            assert_eq!(
                c.clone()
                    .parse_with_locations(tail.iter().cloned())
                    .unwrap(),
                expected[0]
            );
            let all: Vec<_> = c
                .clone()
                .parse_all_with_locations(tail.iter().cloned())
                .unwrap()
                .map(Result::unwrap)
                .collect();
            assert_eq!(all, expected);
            c.feed_many_with_locations(tail.iter().cloned()).unwrap();
            c.debug_check();
            assert_eq!(
                c.accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .collect::<Vec<_>>(),
                expected
            );
        }
    }
}

mod boundaries {
    use std::ops::Range;
    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %start S;
        S(Range<usize>): 'p' Group { @Group };
        Group: left=Gap 'z' Gap 'x' right=Gap {
            assert_eq!(@left, 2..2);
            assert_eq!(@right, 8..8);
            assert_eq!(@$, &(5..8));
        } | Gap 'y' Gap { assert_eq!(@$, &(7..8)); };
        Gap: 'a'*! Empty;
        Empty: ;
    }

    #[test]
    fn zero_width_tokens_contribute_but_empty_derivations_do_not() {
        let mut c = SContext::new();
        assert_eq!(
            c.parse_with_locations([('p', 1..2), ('z', 5..5), ('x', 7..8)])
                .unwrap(),
            5..8
        );
        c.reset();
        assert_eq!(
            c.parse_with_locations([('p', 1..2), ('y', 7..8)]).unwrap(),
            7..8
        );
    }
}

mod merge {
    use std::ops::Range;
    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %start S;
        %allow shift_reduce_conflict('x');
        %merge A { assert_eq!(@$, &(7..8)); lhs + rhs };
        S((u32, Range<usize>)): 'p' A { (A, @A) };
        A(u32): 'x' {{ 1 }} | e=Empty 'x' { assert_eq!(@e, 2..2); 2 };
        Empty: ;
    }

    #[test]
    fn leading_empty_cannot_change_a_merged_span() {
        let result = SContext::new()
            .parse_with_locations([('p', 1..2), ('x', 7..8)])
            .unwrap();
        assert_eq!(result, (3, 7..8));
    }
}

mod checks {
    use std::ops::Range;
    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %start S;
        %allow unused_nonterm_data(Payload);
        %allow unused_nonterm_data(Number);
        S: Payload!;
        Payload((char,Range<usize>,u32)): v='x' n=Number { ($1, @v, n) };
        Number(u32): 'n' {{ 7 }};
    }

    #[test]
    fn discarded_bodies_can_still_use_their_original_parameters() {
        SContext::new().parse("xn").unwrap();
    }
}

mod discarded_empty_action {
    use std::ops::Range;

    // Opaque even without explicit inputs or references to parser variables.
    macro_rules! reject {
        () => {{ Err::<u8, _>("opaque")? }};
    }

    // A zero-child action with a constant success value can still reject.
    macro_rules! check {
        ($where:expr) => {{
            if $where > 2 {
                return Err("limit");
            }
            7
        }};
    }

    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %error &'static str;
        %start S;
        %allow unused_nonterm_data(Check);
        %allow unused_nonterm_data(Hidden);
        S: 'a' Check! 'b' | 'c' Hidden! 'd';
        Hidden(u8): { reject!() };
        Check(u8): { check!(@$.start) };
    }

    #[test]
    fn preserve_rejection_from_a_discarded_empty_reduction() {
        let input = [('a', 1..2), ('b', 5..6)];
        SContext::new().parse_with_locations(input).unwrap();
        let error = SContext::new()
            .parse_with_locations([('a', 1..3), ('b', 5..6)])
            .unwrap_err();
        let branch = &error.as_syntax().unwrap().branch_errors[0];
        assert_eq!(branch.reduce_action_error(), Some(&"limit"));
        let error = SContext::new()
            .parse_with_locations([('c', 1..2), ('d', 2..3)])
            .unwrap_err();
        assert_eq!(
            error.as_syntax().unwrap().branch_errors[0].reduce_action_error(),
            Some(&"opaque")
        );
    }
}

mod inlined {
    use std::mem::size_of_val;

    rusty_lr::lr1! {
        %tokentype char;
        %start Mut;
        %start Coerce;
        %start Untyped;
        %start Many;
        %start Callback;
        %start Skip;
        %allow unused_nonterm_data(CallbackPair);
        %allow unused_nonterm_data(Items);
        %allow unused_nonterm_data(N);
        %error ();
        Callback(std::rc::Rc<dyn Fn(u32) -> u32>): 'f' { std::rc::Rc::new(|x| x.pow(2)) };
        Skip: CallbackPair!;
        CallbackPair(std::rc::Rc<dyn Fn(u32) -> u32>): 'c' 'p' { std::rc::Rc::new(|x| x.pow(2)) };
        Mut(Vec<u32>): V { $1.push(2); $1 };
        V(Vec<u32>): 'x' { vec![1] };
        // A slice reference is a fat pointer. Bypassing the coercion
        // would expose a thin array reference to the parent.
        Coerce(usize): Slice { size_of_val(&Slice) };
        Slice(&'static [u8]): a=Array { a };
        Array(&'static [u8; 1]): 'a' { &[1] };
        Untyped: Effect;
        Effect: c=['e' 'r'] { if c == 'r' { return Err(()); } 77 };
        Many: Items+!;
        Items(_): n=N { n };
        N(char): v=['n' 'r'] { if v == 'r' { return Err(()); } v };
    }

    #[test]
    fn preserve_binding_types_and_discarded_rejections() {
        let square = CallbackContext::new().parse("f").unwrap();
        assert_eq!(square(3), 9);
        SkipContext::new().parse("cp").unwrap();
        assert_eq!(MutContext::new().parse("x").unwrap(), [1, 2]);
        assert_eq!(
            CoerceContext::new().parse("a").unwrap(),
            std::mem::size_of::<&[u8]>()
        );
        UntypedContext::new().parse("e").unwrap();
        assert!(UntypedContext::new().parse("r").is_err());
        ManyContext::new().parse("nnn").unwrap();
        assert!(ManyContext::new().parse("nrn").is_err());
    }
}

mod unwind {
    use std::ops::Range;
    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %start S;
        S(Range<usize>): 'p' Empty 'x' 'y' { @Empty }
                       | 'p' error ';' { @error };
        Empty: ;
    }

    #[test]
    fn recovery_counts_empty_slots_without_extending_the_unwound_span() {
        let mut c = SContext::new();
        let input = [('p', 1..2), ('x', 7..8), (';', 11..12)];
        assert_eq!(c.parse_with_locations(input).unwrap(), 7..8);
    }
}

mod recovered_span {
    use std::ops::Range;

    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %start S;
        %start M;
        %allow reduce_reduce_conflict('p');
        %merge M {
            assert_eq!(lhs.0, rhs.0);
            assert_eq!(lhs.1, rhs.1);
            (lhs.0, lhs.1, format!("({}{})", lhs.2, rhs.2))
        };
        M((Range<usize>, Range<usize>, String))
            : A 'p' Group { (Group, @Group, "a".into()) }
            | B 'p' Group { (Group, @Group, "b".into()) }
            | C 'p' Group { (Group, @Group, "c".into()) }
            ;
        A: ;
        B: ;
        C: ;
        S((Range<usize>, Range<usize>)): 'p' Group { (Group, @Group) };
        Group(Range<usize>): error 'x' { @error };
    }

    #[test]
    fn only_discarded_input_extends_a_recovery_span() {
        for (discarded, error, group) in [
            (vec![], 2..2, 11..12),
            (vec![7..8], 7..8, 7..12),
            (vec![5..5, 7..8], 5..8, 5..12),
        ] {
            let mut input = vec![('p', 1..2)];
            input.extend(discarded.into_iter().map(|span| ('?', span)));
            input.push(('x', 11..12));
            let mut whole = None;
            for split in 0..=input.len() {
                let mut ctx = SContext::new();
                ctx.feed_many_with_locations(input[..split].iter().cloned())
                    .unwrap();
                ctx.debug_check();
                let value = ctx
                    .parse_with_locations(input[split..].iter().cloned())
                    .unwrap();
                assert_eq!(value, (error.clone(), group.clone()));

                // Check both the spans and the fold during recovery replay.
                // Split zero supplies the reference without specifying a tie order.
                let mut ctx = MContext::new();
                ctx.feed_many_with_locations(input[..split].iter().cloned())
                    .unwrap();
                ctx.debug_check();
                let (err_span, group_span, fold) = ctx
                    .parse_with_locations(input[split..].iter().cloned())
                    .unwrap();
                assert_eq!((err_span, group_span), (error.clone(), group.clone()));
                let mut leaves: Vec<_> = fold.chars().filter(char::is_ascii_lowercase).collect();
                leaves.sort_unstable();
                assert_eq!(leaves, ['a', 'b', 'c']);
                assert_eq!(
                    whole.get_or_insert_with(|| fold.clone()),
                    &fold,
                    "split {split}"
                );
            }
        }
    }
}

// Expansion moves the choice to a marker before the present alternative.
// The two readings must retain different child spans across input splits.
macro_rules! expanded_choice {
    ($name:ident, [$($options:tt)*], [$($optional:tt)+], $first:expr) => {
        mod $name {
            use std::ops::Range;
            rusty_lr::lr1! {
                $($options)*
                %tokentype char;
                %location Range<usize>;
                %start E;
                // Unrelated operator resolution must not suppress this choice.
                %start Sum;
                %left '+';
                Sum: 'n' | Sum '+' Sum;
                %allow shift_reduce_conflict;
                %allow reduce_reduce_conflict;
                E((bool, Range<usize>, Range<usize>))
                    : 't' { (false, @0.clone(), @0.clone()) }
                    | '!' 't' { (true, @0.clone(), @0.clone()) }
                    | Empty '!' 't' { (true, @0.clone(), @0.clone()) }
                    | '!' $($optional)+ l=E '&' E { (l.0, @l, @0.clone()) };
                // Explicit priority may select this production over another
                // ordinary reduction, but must never prune a prefix choice.
                Empty: %dprec 1;
            }

            #[test]
            fn preference_survives_expansion() {
                // Only taking the first prefix accepts this input.
                EContext::new().parse("!!t&t").unwrap();
                let input = [('!', 1..2), ('t', 5..6), ('&', 8..9), ('t', 9..10)];
                let atom = (true, 1..6, 1..10);
                let present = (false, 5..6, 1..10);
                // One atom shifts immediately. The other first reduces Empty.
                let expected = if $first {
                    [atom.clone(), atom, present]
                } else {
                    [present, atom.clone(), atom]
                };
                assert_eq!(EContext::new().parse_with_locations(input.clone()).unwrap(), expected[0]);
                for i in 0..=input.len() {
                    let mut c = EContext::new();
                    c.feed_many_with_locations(input[..i].iter().cloned()).unwrap();
                    let values: Vec<_> = c.parse_all_with_locations(input[i..].iter().cloned())
                        .unwrap().map(Result::unwrap).collect();
                    assert_eq!(values, expected);
                }
            }
        }
    };
}

expanded_choice!(expanded_greedy, [], [?], false);
expanded_choice!(expanded_lazy, [%optimize none; %left '!';], [??], true);

mod recursive_optional {
    rusty_lr::lr1! {
        %tokentype char;
        %start Direct;
        %start Indirect;
        %allow shift_reduce_conflict;
        %allow reduce_reduce_conflict;
        Direct: 't' | Direct? Direct '&' Direct;
        Indirect: 't' | Prefix?? Indirect '&' Indirect;
        Prefix: Indirect ';';
    }

    #[test]
    fn a_recursive_item_can_start_with_the_same_choice() {
        for input in ["t&t", "tt&t"] {
            DirectContext::new().parse(input).unwrap();
        }
        for input in ["t&t", "t;t&t"] {
            IndirectContext::new().parse(input).unwrap();
        }
    }
}

mod competing_optionals {
    rusty_lr::lr1! {
        %tokentype char;
        %optimize none;
        %start S;
        %start Lazy;
        %allow shift_reduce_conflict;
        %allow reduce_reduce_conflict;
        Lazy(u8): prefix=Pre?? F { prefix.is_some() as u8 } | F {{ 2 }};
        F: 't' | '!'? F '&' F;
        S(bool): prefix=Pre? E { prefix.is_some() } | E ';' { false };
        Pre(char): '!';
        E: 't' | '!' 't' | '!'? E '&' E;
    }

    #[test]
    fn expansion_does_not_reverse_an_existing_greedy_choice() {
        let values = SContext::new()
            .parse_all("!t")
            .unwrap()
            .map(Result::unwrap)
            .collect::<Vec<_>>();
        assert_eq!(values, [true, false]);
        assert_eq!(LazyContext::new().parse("!t&t").unwrap(), 0);
    }
}

// Compare both LR constructions. If the marker hid the shift from
// precedence resolution, the second spelling would start to succeed.
macro_rules! precedence_before_expansion {
    ($name:ident, [$($mode:tt)*]) => {
        mod $name {
            rusty_lr::lr1! {
                $($mode)*
                %tokentype char;
                %start E;
                %start F;
                %start Shared;
                %start Root;
                %start Pair;
                %start Prefix;
                %start Finite;
                %start Competitors;
                %start Line;
                %start Separate;
                %allow nonterm_unproductive(Never);
                %allow shift_reduce_conflict;
                %allow reduce_reduce_conflict;
                %left '!';
                %left '&';
                E: 't' | N '!' 't' | '!'? E '&' E;
                N: %prec '&';
                F: 't' | High '~' 't' | P? F '&' F;
                P: Empty '~';
                Empty: ;
                High: %dprec 1;
                // The competing reductions meet only after shifting '!'.
                Shared: Empty 't' | '!' High 't' 'x' | '!'?? Shared '&' Shared;
                // The same lazy prefix also occurs in a safe production,
                // reachable from the very same start as the unsafe one.
                Root(bool): 'a' s=Safe { s } | 'b' Shared { false }
                    | 'c' Low Nested { false } | 'c' High '!' 'z' { false };
                // On '!' the reduction of Empty loses to High. Thus Low
                // cannot complete and N cannot compete with Safe here.
                Low: Empty;
                Nested: Safe | N '!' 'q';
                Safe(bool): 't' { false } | '!' 't' { true }
                    | '!'?? left=Safe '&' right=Safe { left || right };
                // On 'x' the choices in Pair and Tail must move together
                // to keep High and Empty in conflict. Tail also occurs
                // after 'c'. On 'q' only the unmarked path is safe.
                Pair(bool): 'a' v=Tail { v } | 'c' v=Tail { v }
                    | 'a' '!'?? v=Atom Empty 'x' { !v }
                    | 'a' '!'?? Empty 'q' 'y' { false }
                    | 'a' '!'?? v=Atom 'p' { !v }
                    | 'a' '!' High 'q' 'x' { false };
                Tail(bool): '!'?? v=Atom High 'x' 'p' { !v };
                Atom(bool): 't' { true } | '!' 't' { false };
                // Both interpretations of '!' could otherwise unwind to
                // the very same error action and recover the line twice.
                Line(char): InLine ';' { InLine } | error ';' { 'r' };
                InLine(char): 't' { 't' } | '!' 't' { 'A' }
                    | '!'?? a=InLine '&' InLine { a.to_ascii_lowercase() };
                Separate(bool): Safe ';' { Safe } | Empty 'r' error ';' { false };
                // Neither losing production can be restored by removing a
                // winning alternative that eventually encounters Never.
                Competitors: Empty 'x' | High 'x' Never | '!' 't' | N '!' Never | 'w';
                // The dead alternative must not contribute 'q' to FIRST(End)
                // when checking the viability of an optional marker.
                Finite(bool): 't' { false } | '!' 't' { true }
                    | '!'?? l=Finite '&' r=Finite { l || r }
                    | Empty End { false } | '!' High 'q' Never { false };
                End: 'w' | 'q' Never;
                Never: 't' Never;
                // Here P can reduce Empty before it shifts '~', but it
                // cannot return to the decision without consuming '~'.
                Prefix(bool): 't' { false } | '~' 't' { true }
                    | P?? left=Prefix '&' right=Prefix { left || right };
            }
            #[test]
            fn dead_competitors_still_resolve_conflicts() {
                CompetitorsContext::new().parse("w").unwrap();
                for input in ["x", "!t"] {
                    assert!(CompetitorsContext::new().parse(input).is_err(), "{input}");
                }
            }

            #[test]
            fn precedence_still_sees_the_original_actions() {
                EContext::new().parse("!t&t").unwrap();
                assert!(EContext::new().parse("!!t&t").is_err());
                assert!(SharedContext::new().parse("!t&t").is_err());
                SharedContext::new().parse("!tx").unwrap();
                for s in ["b!t&t", "c!t&t", "c!q"] {
                    assert!(RootContext::new().parse(s).is_err(), "{s}");
                }
                for s in ["ct&t", "c!z"] {
                    assert!(!RootContext::new().parse(s).unwrap(), "{s}");
                }
                let input = "a!t&t";
                assert!(RootContext::new().parse(input).unwrap());
                for cut in 0..=input.len() {
                    let mut c = RootContext::new();
                    c.feed_many(&input[..cut]).unwrap();
                    let all: Vec<_> = c.parse_all(&input[cut..]).unwrap()
                        .map(Result::unwrap).collect();
                    assert_eq!(all, [true, false], "split {cut}");
                }
                let readings: Vec<_> = FContext::new().parse_all("~t&t").unwrap()
                    .map(Result::unwrap).collect();
                assert_eq!(readings.len(), 1);
            }

            #[test]
            fn preserve_recovery_multiplicity_without_disabling_other_choices() {
                let s = "!;";
                for i in 0..=s.len() {
                    let mut c = LineContext::new();
                    c.feed_many(&s[..i]).unwrap();
                    let all: Vec<_> = c.parse_all(&s[i..]).unwrap()
                        .map(Result::unwrap).collect();
                    assert_eq!(all, ['r']);
                }
                assert!(SeparateContext::new().parse("!t&t;").unwrap());
                assert!(!SeparateContext::new().parse("r?;").unwrap());
            }

            #[test]
            fn shared_decisions_move_together() {
                for s in ["a!txp", "c!txp", "a!tp"] {
                    let actual: Vec<_> = PairContext::new().parse_all(s).unwrap()
                        .map(Result::unwrap).collect();
                    assert_eq!(actual, [true, false], "{s}");
                }
                for s in ["a!tx", "a!qy"] {
                    assert!(PairContext::new().parse(s).is_err(), "{s}");
                }
                assert!(!PairContext::new().parse("a!qx").unwrap());
                assert!(FiniteContext::new().parse("!t&t").unwrap());
                assert!(FiniteContext::new().parse("!qtt").is_err());
                assert!(!FiniteContext::new().parse("!w&t").unwrap());
                let actual: Vec<_> = PrefixContext::new().parse_all("~t&t").unwrap()
                    .map(Result::unwrap).collect();
                assert_eq!(actual, [true, false]);
            }
        }
    };
}
precedence_before_expansion!(priorities_lr, [%optimize none;]);
precedence_before_expansion!(priorities_optimized, []);

// Neither winning action can complete. Removing its context before
// priority resolution would expose two successful parses instead.
macro_rules! dead_priority_winners {
    ($mode:ident) => {
        mod $mode {
            rusty_lr::lr1! {
                %optimize $mode;
                %tokentype char;
                %start Dynamic;
                %start Static;
                %allow nonterm_unproductive(Dead);
                %right 'u';
                Dynamic: A 't' | B 't' | X 't' Dead | 'z';
                A: 'p';
                B: 'p';
                X: 'p' %dprec 2;
                Static: C 'u' | D 'u' | 'p' 'u' Dead | 'z';
                C: 'p' %prec 'u';
                D: 'p' %prec 'u';
                Dead: 'z' Dead;
            }

            #[test]
            fn dead_winners_still_suppress_both_reductions() {
                assert!(DynamicContext::new().parse("pt").is_err());
                assert!(StaticContext::new().parse("pu").is_err());
                let dynamic = DynamicContext::new().parse_all("z").unwrap();
                assert_eq!(dynamic.map(Result::unwrap).count(), 1);
                let fixed = StaticContext::new().parse_all("z").unwrap();
                assert_eq!(fixed.map(Result::unwrap).count(), 1);
            }
        }
    };
}
dead_priority_winners!(none);
dead_priority_winners!(balanced);
dead_priority_winners!(speed);
dead_priority_winners!(size);

// The same P? occurs alone and inside each longer prefix. The value of
// P is dead, so liveness may remove OptionSome before normalization.
mod nested_optional_multiplicity {
    macro_rules! check {
        ($mode:ident, $($opts:tt)*) => {
            mod $mode {
                rusty_lr::lr1! {
                    %tokentype char;
                    %start E;
                    %allow shift_reduce_conflict;
                    %allow reduce_reduce_conflict;
                    %allow optional_expanded;
                    %allow unused_nonterm_data;
                    $($opts)*
                    P(u8): '!' {{ 1 }} | E {{ 2 }};
                    E: 't' | P? E 'a' | (P?)? E 'b'
                        | ((P?)?)? E 'c' | (((P?)?)?)? E 'd';
                }

                #[test]
                fn preserve_each_empty_derivation() {
                    // Each nested level can be the first absent choice.
                    // Consuming '!' instead requires all levels present.
                    for (depth, suffix) in (1..).zip(['a', 'b', 'c', 'd']) {
                        for (prefix, count) in [("t", depth), ("!t", 1)] {
                            let input = format!("{prefix}{suffix}");
                            let actual = EContext::new()
                                .parse_all(input.as_str())
                                .unwrap()
                                .map(Result::unwrap)
                                .count();
                            assert_eq!(actual, count, "{input}");
                        }
                    }
                    let count = EContext::new().parse_all("tbd").unwrap().map(Result::unwrap).count();
                    assert_eq!(count, 2 * 4);
                }
            }
        };
    }

    check!(lr,);
    check!(baseline, %optimize none;);
}

mod nested_optional_rejection {
    rusty_lr::lr1! {
        %tokentype char;
        %error &'static str;
        %start E;
        %allow reduce_reduce_conflict;
        %allow shift_reduce_conflict;
        %allow optional_expanded;
        E: 't' | ((P?)?)? E 'x';
        P: '!' { Err("bad prefix")? };
    }

    #[test]
    fn reject_before_shifting_the_sibling() {
        let mut c = EContext::new();
        c.feed('!').unwrap();
        let error = c.feed('t').unwrap_err();
        assert!(
            error
                .as_syntax()
                .unwrap()
                .branch_errors
                .iter()
                .any(|branch| { branch.reduce_action_error() == Some(&"bad prefix") })
        );
        assert!(EContext::new().parse("!tx").is_err());
    }
}
