//! Compare observable results, leaving the order of ties between builds open.
mod delivery {
    use std::ops::Range;
    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %userdata Vec<u8>;
        %error ();
        %start S;
        %allow shift_reduce_conflict('x');
        %allow reduce_reduce_conflict('x');
        %allow reduce_reduce_conflict($);
        S((u8, Range<usize>)): 'p' a=A b=A { (a+b, @a) };
        A(u8): Pad 'x' { data.push(1); 1 }
             | 'x' { data.push(2); 2 }
             | 'x' { data.push(2); 2 };
        Pad: Reject | Pair;
        Reject: { data.push(9); if data.last() == Some(&9) { return Err(()); } };
        Pair: first=Empty last=Empty {
            assert_eq!(@first, @last);
            assert_eq!(@$, &@first);
        };
        Empty: ;
    }

    #[test]
    fn every_split_preserves_successes_duplicates_and_restored_state() {
        let input = [('p', 1..2), ('x', 7..8), ('x', 13..14)];
        let ctx = || SContext::new(Vec::new());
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
        let mut c = SContext::new(());
        assert_eq!(
            c.parse_with_locations([('p', 1..2), ('z', 5..5), ('x', 7..8)])
                .unwrap()
                .0,
            5..8
        );
        c.reset(());
        assert_eq!(
            c.parse_with_locations([('p', 1..2), ('y', 7..8)])
                .unwrap()
                .0,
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
        let result = SContext::new(())
            .parse_with_locations([('p', 1..2), ('x', 7..8)])
            .unwrap();
        assert_eq!(result.0, (3, 7..8));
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
        SContext::new(()).parse("xn").unwrap();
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
        ($state:ident, $where:expr) => {{
            *$state += $where;
            if $where > 2 {
                return Err("limit");
            }
            7
        }};
    }

    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %userdata usize;
        %error &'static str;
        %start S;
        %allow unused_nonterm_data(Check);
        %allow unused_nonterm_data(Hidden);
        S: 'a' Check! 'b' | 'c' Hidden! 'd';
        Hidden(u8): { reject!() };
        Check(u8): { check!(data, @$.start) };
    }

    #[test]
    fn preserve_state_and_rejection_from_a_discarded_empty_reduction() {
        let input = [('a', 1..2), ('b', 5..6)];
        assert_eq!(SContext::new(0).parse_with_locations(input).unwrap().1, 2);
        let error = SContext::new(0)
            .parse_with_locations([('a', 1..3), ('b', 5..6)])
            .unwrap_err();
        let branch = &error.as_syntax().unwrap().branch_errors[0];
        assert_eq!(branch.reduce_action_error(), Some(&"limit"));
        assert_eq!(*branch.userdata(), 3);
        let error = SContext::new(0)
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
        %userdata usize;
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
        Effect: 'e' { *data += 1; 77 };
        Many: Items+!;
        Items(_): n=N { n };
        N(char): v='n' { *data += 1; v };
    }

    #[test]
    fn preserve_binding_types_and_branch_updates() {
        let (square, _) = CallbackContext::new(0).parse("f").unwrap();
        assert_eq!(square(3), 9);
        SkipContext::new(0).parse("cp").unwrap();
        assert_eq!(MutContext::new(0).parse("x").unwrap().0, [1, 2]);
        assert_eq!(
            CoerceContext::new(0).parse("a").unwrap().0,
            std::mem::size_of::<&[u8]>()
        );
        assert_eq!(UntypedContext::new(0).parse("e").unwrap().1, 1);
        assert_eq!(ManyContext::new(0).parse("nnn").unwrap().1, 3);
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
        let mut c = SContext::new(());
        let input = [('p', 1..2), ('x', 7..8), (';', 11..12)];
        assert_eq!(c.parse_with_locations(input).unwrap().0, 7..8);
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
            assert_eq!(lhs, rhs);
            (lhs.0, lhs.1, lhs.2+rhs.2)
        };
        M((Range<usize>, Range<usize>, u8)): A 'p' Group { (Group, @Group, 1) }
                                         | B 'p' Group { (Group, @Group, 1) };
        A: ;
        B: ;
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
            for split in 0..=input.len() {
                let mut ctx = SContext::new(());
                ctx.feed_many_with_locations(input[..split].iter().cloned())
                    .unwrap();
                ctx.debug_check();
                let value = ctx
                    .parse_with_locations(input[split..].iter().cloned())
                    .unwrap()
                    .0;
                assert_eq!(value, (error.clone(), group.clone()));

                // A and B park two recovery attempts. Replaying the second
                // for the merge must produce the same two spans.
                let mut ctx = MContext::new(());
                ctx.feed_many_with_locations(input[..split].iter().cloned())
                    .unwrap();
                ctx.debug_check();
                let merged = ctx
                    .parse_with_locations(input[split..].iter().cloned())
                    .unwrap()
                    .0;
                assert_eq!(merged, (error.clone(), group.clone(), 2));
            }
        }
    }
}
