mod interleaved {
    use std::ops::Range;

    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %userdata Vec<u8>;
        %start S;
        %allow reduce_reduce_conflict(';');
        %allow shift_reduce_conflict(';');
        %allow reduce_reduce_conflict($);
        %merge A {
            let _: &rusty_lr::TerminalSymbol<char> = lookahead;
            let _: &Range<usize> = @$;
            assert_eq!(@$, &(10..11));
            assert!(matches!(lookahead, rusty_lr::TerminalSymbol::Terminal(';')));
            let mut values=lhs_data;
            values.extend(rhs_data);
            (lhs+rhs,values)
        };
        S(u32): A ';' { A } | B ';' {{ 8 }} | D ';' {{ 16 }};
        A(u32): X {{ 1 }} | Y {{ 2 }} | Z {{ 4 }};
        X: 'x' {data.push(1);};
        B: 'x' {data.push(8);};
        Y: 'x' {data.push(2);};
        D: 'x' {data.push(16);};
        Z: 'x' {data.push(4);};
    }

    #[test]
    fn only_matching_alternatives_run_before_the_parent() {
        let mut ctx = SContext::new(vec![]);
        ctx.feed_location('x', 10..11).unwrap();
        assert!(ctx.can_feed(&';'));
        assert!(ctx.userdata().is_empty());
        ctx.feed_location(';', 11..12).unwrap();
        ctx.debug_check();
        assert_eq!(ctx.userdata(), &[1, 2, 4]);
        #[cfg(feature = "tree")]
        {
            let trees = ctx.to_tree_list();
            assert!(trees.to_string().contains("Packed"));
            assert!(
                trees
                    .iter()
                    .any(|t| matches!(t,rusty_lr::tree::Tree::Packed(xs) if xs.len()==3))
            );
        }
        let all = ctx
            .clone()
            .accept_all()
            .unwrap()
            .map(Result::unwrap)
            .collect::<Vec<_>>();
        assert_eq!(all, [(7, vec![1, 2, 4]), (8, vec![8]), (16, vec![16])]);
        assert_eq!(ctx.discard_branch(), Some(vec![1, 2, 4]));
        ctx.debug_check();
        assert_eq!(ctx.accept().unwrap(), all[1]);
    }
}

mod nested {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %allow reduce_reduce_conflict($);
        %merge S { lhs+rhs };
        %merge Inner { lhs*rhs };
        S(u32): A {{ 1 }} | Inner { Inner } | D {{ 8 }};
        A: 'x';
        Inner(u32): B {{ 2 }} | C {{ 3 }};
        B: 'x';
        C: 'x';
        D: 'x';
    }

    #[test]
    fn same_span_different_symbols_finish_inside_out() {
        let mut ctx = SContext::new(());
        ctx.feed('x').unwrap();
        assert_eq!(
            ctx.accept_all()
                .unwrap()
                .map(Result::unwrap)
                .collect::<Vec<_>>(),
            [(15, ())]
        );
    }
}

mod merge_only {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %userdata usize;
        %merge A { let sum: $userdata = lhs+rhs+lhs_data+rhs_data; (lhs, sum) };
        %allow reduce_reduce_conflict('x');
        %allow reduce_reduce_conflict($);
        %allow reduce_reduce_conflict('y');
        S: A!+;
        A(box usize): L {{ 1 }} | R {{ 2 }} | 'y' {{ 7 }};
        L: 'x';
        R: 'x';
    }
    #[test]
    fn singleton_skips_the_action() {
        let mut ctx = SContext::new(42);
        ctx.feed('y').unwrap();
        assert_eq!(ctx.accept().unwrap(), ((), 42));
    }

    #[test]
    fn unused_values_still_participate_in_user_data_folds() {
        let mut ctx = SContext::new(0);
        for _ in 0..12 {
            ctx.feed('x').unwrap();
            ctx.debug_check();
        }
        assert_eq!(
            ctx.accept_all()
                .unwrap()
                .map(Result::unwrap)
                .collect::<Vec<_>>(),
            [((), 3 * (4096 - 1))]
        );
    }
}

mod recovery {
    rusty_lr::lr1! {
        %optimize none;
        %tokentype char;
        %userdata Vec<u8>;
        %start S;
        %merge S { let mut d=lhs_data; d.extend(rhs_data); d };
        %allow reduce_reduce_conflict('b');
        S: A 'b' error ';' | B 'b' error ';' | B 'b' 'c';
        A: 'a' {data.push(1);};
        B: 'a' {data.push(2);};
    }
    #[test]
    fn recovery_is_considered_only_after_all_normal_paths_fail() {
        for (input, values) in [("abc", vec![2]), ("ab!;", vec![1, 2])] {
            let mut ctx = SContext::new(vec![]);
            for c in input.chars() {
                ctx.feed(c).unwrap();
                ctx.debug_check();
            }
            assert_eq!(
                ctx.accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .collect::<Vec<_>>(),
                [((), values)]
            );
        }
    }
}

mod same_position_shift {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %merge M { lhs + rhs };
        %allow reduce_reduce_conflict(';');
        %allow shift_reduce_conflict(';');
        S(usize): M ';' { M } | 'x' ';' {{ 4 }};
        M(usize): A {{ 1 }} | B {{ 2 }};
        A: 'x';
        B: 'x';
    }

    #[test]
    fn pending_reduction_joins_the_merge_and_the_shift_keeps_its_dfs_slot() {
        let mut ctx = SContext::new(());
        let results: Vec<_> = ctx.parse_all("x;").unwrap().map(Result::unwrap).collect();
        assert_eq!(results, [(3, ()), (4, ())]);
    }
}

mod dangling_else {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %allow shift_reduce_conflict('e');
        %allow reduce_reduce_conflict('e');
        %allow reduce_reduce_conflict($);
        %merge S { lhs + rhs };
        S(usize): 'i' a=S { a } | 'i' a=S 'e' b=S { a * b } | 'x' {{ 1 }}
            | 'j' a=S { a } | 'j' b=Wrapped { 10 * b };
        Wrapped(usize): S { S };
    }

    #[test]
    fn a_reduction_after_skipped_shifts_still_joins_the_merge() {
        // Two inner ifs leave shifts pending before the choice at 'j'.
        // Each of the three else attachments has both weights, 1 and 10.
        let mut ctx = SContext::new(());
        ctx.feed_many("ijiix").unwrap();
        ctx.feed('e').unwrap();
        ctx.debug_check();
        assert_eq!(ctx.clone().parse("x").unwrap().0, 33);
        let results: Vec<_> = ctx.parse_all("x").unwrap().map(Result::unwrap).collect();
        assert_eq!(results, [(33, ())]);
    }

    #[test]
    fn skipped_shifts_remain_available_for_later_else_tokens() {
        // Each else binds to one of the remaining ifs in nesting order.
        // The number of attachments for k else tokens is C(6, k).
        let mut ctx = SContext::new(());
        ctx.feed_many("iiiiiix").unwrap();
        for (k, expected) in [1, 6, 15, 20, 15, 6, 1].into_iter().enumerate() {
            if k != 0 {
                ctx.feed_many("ex").unwrap();
            }
            ctx.debug_check();
            let mut copy = ctx.clone();
            assert_eq!(copy.accept().unwrap().0, expected);
            let results: Vec<_> = ctx
                .clone()
                .accept_all()
                .unwrap()
                .map(Result::unwrap)
                .collect();
            assert_eq!(results, [(expected, ())]);
        }
    }
}

mod same_position_recovery {
    rusty_lr::lr1! {
        %optimize none;
        %tokentype char;
        %userdata Vec<u8>;
        %start S;
        %merge M { let mut d=lhs_data; d.extend(rhs_data); d };
        %allow reduce_reduce_conflict('b');
        S: M ';' | B 'b' 'c';
        M: A 'b' error | B 'b' error;
        A: 'a' {data.push(1);};
        B: 'a' {data.push(2);};
    }

    #[test]
    fn both_synthetic_shifts_reach_the_merge_before_retrying_the_semicolon() {
        let mut ctx = SContext::new(vec![]);
        let results: Vec<_> = ctx.parse_all("ab;").unwrap().map(Result::unwrap).collect();
        assert_eq!(results, [((), vec![1, 2])]);
    }
}

mod rejected {
    rusty_lr::lr1! {
        %tokentype char;
        %error &'static str;
        %start S;
        %merge A { lhs+rhs };
        %allow reduce_reduce_conflict($);
        S: A { assert_eq!(A,3); Err("parent")? };
        A(u8): X {{1}} | Y {{2}} | Z {Err("child")?};
        X:'x';
        Y:'x';
        Z:'x';
    }
    #[test]
    fn rejected_candidates_report_once_and_the_parent_cannot_retry() {
        let mut ctx = SContext::new(());
        ctx.feed('x').unwrap();
        let err = ctx.accept().unwrap_err().into_syntax().unwrap();
        assert!(ctx.is_invalid());
        assert_eq!(
            err.branch_errors
                .iter()
                .map(|e| *e.reduce_action_error().unwrap())
                .collect::<Vec<_>>(),
            ["child", "parent"]
        );
    }
}

mod empty {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %merge S;
        %allow reduce_reduce_conflict($);
        S: A | B;
        A:;
        B:;
    }
    #[test]
    fn structural_merge_includes_zero_width_eof() {
        assert_eq!(
            SContext::new(())
                .accept_all()
                .unwrap()
                .map(Result::unwrap)
                .count(),
            1
        );
    }
}

mod checkpoint_order {
    use std::{cell::Cell, rc::Rc};

    #[derive(Clone, Debug)]
    pub struct State {
        reject: u16,
        reject_parent: bool,
        seen: Rc<Cell<u16>>,
    }
    impl State {
        fn visit(&self, bit: u16) -> Result<(), ()> {
            let previous = self.seen.get();
            assert_eq!(previous & bit, 0, "alternative executed twice");
            self.seen.set(previous | bit);
            if self.reject & bit == 0 {
                Ok(())
            } else {
                Err(())
            }
        }
    }
    rusty_lr::lr1! {
        %optimize none;
        %tokentype char;
        %start Root;
        %userdata State;
        %error ();
        %allow reduce_reduce_conflict('b');
        %allow reduce_reduce_conflict('c');
        %merge Outer { (lhs|rhs,lhs_data) };
        %merge Inner { (lhs|rhs,lhs_data) };
        Root(u16): Outer '!' { if data.reject_parent {return Err(());} Outer }
                  | P B2 'c' 'd' '!' {{2}}
                  | Q 'b' 'c' 'd' '!' {{8}}
                  | R C2 'c' 'd' '!' {{32}}
                  | U 'b' 'c' 'd' '!' {{128}};
        Outer(u16): P B1 'c' 'd' {{1}} | P B3 'c' 'd' {{4}}
                   | Inner 'd' {Inner} | T 'b' 'c' 'd' {{512}};
        Inner(box u16): R C1 'c' {{16}} | R C3 'c' {{64}} | Z 'b' 'c' {{256}};
        P:'a';
        Q:'a' {data.visit(8)?;};
        R:'a';
        U:'a' {data.visit(128)?;};
        Z:'a' {data.visit(256)?;};
        T:'a' {data.visit(512)?;};
        B1:'b' {data.visit(1)?;};
        B2:'b' {data.visit(2)?;};
        B3:'b' {data.visit(4)?;};
        C1:'b' {data.visit(16)?;};
        C2:'b' {data.visit(32)?;};
        C3:'b' {data.visit(64)?;};
    }

    #[test]
    fn nested_replay_preserves_every_unmerged_position() {
        // Bits follow the grammar's DFS priority. The first surviving
        // participant determines the position of the entire result.
        let skips = 2 | 8 | 32 | 128;
        for reject in 0u16..1024 {
            for reject_parent in [true, false] {
                let survivors = 1023 & !reject;
                let group = survivors & !skips;
                let mut expected = Vec::new();
                for n in 0..10 {
                    let bit = 1 << n;
                    if survivors & skips & bit != 0 {
                        expected.push(bit);
                    } else if !reject_parent && group != 0 && group.trailing_zeros() == n {
                        expected.push(group);
                    }
                }
                for limit in [1, usize::MAX] {
                    let seen = Rc::new(Cell::new(0));
                    let mut ctx = RootContext::new(State {
                        reject,
                        reject_parent,
                        seen: seen.clone(),
                    });
                    let live = "abcd!".chars().all(|c| ctx.feed(c).is_ok());
                    ctx.debug_check();
                    let results: Vec<_> = if live {
                        ctx.accept_all()
                            .map(|iter| iter.map(Result::unwrap))
                            .ok()
                            .into_iter()
                            .flatten()
                            .take(limit)
                            .map(|v| v.0)
                            .collect()
                    } else {
                        vec![]
                    };
                    assert_eq!(
                        results,
                        expected[..limit.min(expected.len())],
                        "mask {reject} parent rejection {reject_parent}"
                    );
                    if reject == 0 && !reject_parent && limit == 1 {
                        assert_eq!(seen.get() & skips, 0);
                    }
                }
            }
        }
    }
}

mod separate_prefixes {
    rusty_lr::lr1! {
        %optimize none;
        %tokentype char;
        %start S;
        %merge M {lhs+rhs};
        %allow reduce_reduce_conflict('x');
        %allow reduce_reduce_conflict(';');
        S(u8): P M ';' {M} | Q M ';' {M+10};
        P:;
        Q:;
        M(u8): 'x' {{1}} | 'x' {{2}};
    }
    #[test]
    fn identical_suffixes_with_distinct_prefixes_stay_separate() {
        let mut ctx = SContext::new(());
        ctx.feed('x').unwrap();
        ctx.feed(';').unwrap();
        assert_eq!(
            ctx.accept_all()
                .unwrap()
                .map(Result::unwrap)
                .collect::<Vec<_>>(),
            [(3, ()), (13, ())]
        );
    }
}

mod recursive {
    rusty_lr::lr1! {
        %tokentype char;
        %start E;
        %merge E { lhs + rhs };
        %allow shift_reduce_conflict('x');
        E(usize): left=E right=E { left * right } | 'x' {{ 1 }};
    }

    #[test]
    fn recursive_spans_count_each_binary_tree_once() {
        let mut ctx = EContext::new(());
        for expected in [1, 1, 2, 5, 14, 42, 132, 429, 1430] {
            ctx.feed('x').unwrap();
            ctx.debug_check();
            assert_eq!(
                ctx.clone()
                    .accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .collect::<Vec<_>>(),
                [(expected, ())]
            );
        }
    }
}

mod recursive_infix {
    rusty_lr::lr1! {
        %tokentype char;
        %start Expr;
        %allow shift_reduce_conflict('+');
        %allow recursive_merge(Expr);
        %merge Expr { lhs + rhs };
        Expr(usize): left=Expr '+' right=Expr { left * right } | 'n' {{ 1 }};
    }

    #[test]
    fn first_result_counts_both_groupings_in_the_syntax_example() {
        let mut ctx = ExprContext::new(());
        assert_eq!(ctx.parse("n+n+n").unwrap().0, 2);
    }
}

mod identifiers {
    rusty_lr::lr1! {
        %tokentype char;
        %start Statement;
        %merge Name {
            let mut choices = lhs;
            choices.extend(rhs);
            choices
        };
        %allow reduce_reduce_conflict(';');
        Statement(Vec<&'static str>) : Name ';' { Name };
        Name(Vec<&'static str>) : Variable { vec!["variable"] }
                               | TypeName { vec!["type"] };
        Variable : 'x';
        TypeName : 'x';
    }

    #[test]
    fn syntax_example_keeps_both_interpretations() {
        let mut ctx = StatementContext::new(());
        ctx.feed('x').unwrap();
        ctx.feed(';').unwrap();
        let (mut names, ()) = ctx.accept().unwrap();
        names.sort();
        assert_eq!(names, ["type", "variable"]);
    }
}

mod forwarded_action {
    macro_rules! parser {
        ($action:tt) => {
            rusty_lr::lr1! {
                %tokentype char;
                %start S;
                %userdata u32;
                %merge S $action;
                %allow reduce_reduce_conflict($);
                S(u32): 'x' {{1}} | 'x' {{2}};
            }
        };
    }

    parser!({
        assert!(lookahead.to_term().is_none());
        let _ = @$;
        (lhs + rhs, lhs_data + rhs_data)
    });

    #[test]
    fn action_from_macro_invocation_sees_the_generated_bindings() {
        let mut ctx = SContext::new(1);
        ctx.feed('x').unwrap();
        assert_eq!(ctx.accept().unwrap(), (3, 2));
    }
}

// A value kept only for merge must be gone before its parent action runs,
// even when the entire prefix executes without visiting the general planner.
mod singleton_release {
    use std::{cell::Cell, rc::Rc};

    #[derive(Clone, Debug)]
    pub struct Held(Rc<Cell<usize>>);
    impl Drop for Held {
        fn drop(&mut self) {
            self.0.set(self.0.get() + 1);
        }
    }

    fn unexpected_replay() {
        panic!("unrelated branch was replayed")
    }

    fn unexpected_merge() -> (Held, (Rc<Cell<usize>>, usize)) {
        panic!("a singleton cannot invoke merge")
    }

    rusty_lr::lr1! {
        %tokentype char;
        // Keep P and Q distinct so an unrelated checkpoint stays live.
        %optimize none;
        %userdata (Rc<Cell<usize>>, usize);
        %start S;
        %error &'static str;
        %allow reduce_reduce_conflict('n');
        %allow reduce_reduce_conflict('e');
        %merge Name { unexpected_merge() };
        S: Outer+ | P Outer+ ';' | Q Outer+ '.';
        P: 'p' { assert_eq!(data.1, 0); };
        Q: 'p' { unexpected_replay(); };
        Outer: Middle { assert_eq!(data.0.get(), data.1); };
        Middle: Name! { assert_eq!(data.0.get(), data.1); };
        Name(Held): 'n' { data.1 += 1; Held(data.0.clone()) }
                  | 'e' { Err("forced")? };
    }

    mod conflict_free {
        use super::{Cell, Held, Rc, unexpected_merge};

        rusty_lr::lr1! {
            %tokentype char;
            %userdata (Rc<Cell<usize>>, usize);
            %start S;
            %merge Name { unexpected_merge() };
            S: Name! { assert_eq!(data.0.get(), 1); data.1 += 1; };
            Name(Held): 'n' { Held(data.0.clone()) };
        }

        const _: () = assert!(!<Parser as rusty_lr::parser::Parser>::HAS_CONFLICTS);

        #[test]
        fn eof_releases_singleton_before_the_parent_action() {
            let dropped = Rc::new(Cell::new(0));
            let mut ctx = SContext::new((dropped.clone(), 0));
            ctx.feed('n').unwrap();
            assert_eq!(dropped.get(), 0);
            let results = ctx
                .accept_all()
                .unwrap()
                .map(Result::unwrap)
                .collect::<Vec<_>>();
            assert_eq!(results, [((), (dropped.clone(), 1))]);
            assert_eq!(dropped.get(), 1);
        }
    }

    #[test]
    fn singleton_releases_each_value_before_parent() {
        let dropped = Rc::new(Cell::new(0));
        let mut ctx = SContext::new((dropped.clone(), 0));
        for n in 0..32 {
            ctx.feed('n').unwrap();
            assert_eq!(ctx.checkpoint_count(), 0);
            assert_eq!(dropped.get(), n);
            ctx.debug_check();
        }
        ctx.accept().unwrap();
        assert_eq!(dropped.get(), 32);
    }

    #[test]
    fn unrelated_checkpoint_does_not_delay_singleton_release() {
        let dropped = Rc::new(Cell::new(0));
        let mut ctx = SContext::new((dropped.clone(), 0));
        for c in "pnn;".chars() {
            ctx.feed(c).unwrap();
            ctx.debug_check();
            if c != 'p' {
                assert_eq!(ctx.checkpoint_count(), 1, "after {c}");
            }
        }
        assert_eq!(dropped.get(), 2);
        ctx.accept().unwrap();
    }

    #[test]
    fn rejected_forced_reduction_consumes_the_branch() {
        let dropped = Rc::new(Cell::new(0));
        let mut ctx = SContext::new((dropped.clone(), 0));
        ctx.feed('n').unwrap();
        ctx.feed('e').unwrap();
        let err = ctx.feed('n').unwrap_err().into_syntax().unwrap();
        assert!(ctx.is_invalid());
        assert_eq!(err.branch_errors.len(), 1);
        assert_eq!(err.branch_errors[0].reduce_action_error(), Some(&"forced"));
        assert_eq!(dropped.get(), 1);
    }
}

mod forced_suffix {
    use std::{cell::Cell, rc::Rc};

    rusty_lr::lr1! {
        %optimize none;
        %tokentype char;
        %start S;
        %allow reduce_reduce_conflict('u');
        %allow reduce_reduce_conflict('x');
        %userdata Rc<Cell<usize>>;
        %merge Choice { (lhs+rhs, lhs_data) };
        S(usize): Choice ';' {Choice};
        Choice(usize): P Tail {Tail} | Q Tail {2*Tail};
        P: 'a' {()};
        Q: 'a' {()};
        Tail(usize): 'u' Tail { data.set(data.get()+1); 1+Tail }
                   | 'x' { data.set(data.get()+1); 1 };
    }

    #[test]
    fn shared_prefix_replays_long_forced_suffix_exactly_once() {
        for n in [0, 1, 16, 256, 1024] {
            let reductions = Rc::new(Cell::new(0));
            let mut ctx = SContext::new(reductions.clone());
            ctx.feed('a').unwrap();
            for _ in 0..n {
                ctx.feed('u').unwrap();
            }
            ctx.feed('x').unwrap();
            assert_eq!(ctx.checkpoint_count(), 1);
            assert!(ctx.can_feed(&';'));
            ctx.feed(';').unwrap();
            ctx.debug_check();
            assert_eq!(ctx.checkpoint_count(), 0);
            assert_eq!(
                ctx.accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .map(|(v, _)| v)
                    .collect::<Vec<_>>(),
                [3 * (n + 1)]
            );
            assert_eq!(reductions.get(), 2 * (n + 1));
        }
    }
}

// A multi-step forced prefix ends at a merge while a sibling is live.
// Its value is discarded by S, so both sides must be present until the fold.
mod live_merge_only {
    rusty_lr::lr1! {
        %tokentype char;
        %optimize none;
        %start S;
        %allow reduce_reduce_conflict('x');
        %userdata Vec<u8>;
        %merge Choice {
            let mut trace=lhs_data;
            trace.extend(rhs_data);
            trace.push(lhs+rhs);
            (lhs,trace)
        };
        S: Choice! ';';
        Choice(u8): A Tail {Tail} | B Tail {2*Tail};
        Tail(u8): Leaf { Leaf+1 };
        Leaf(u8): 'x' {{ 1 }};
        A:'a' {data.push(1);};
        B:'a' {data.push(2);};
    }
    #[test]
    fn preserve_merge_only_value_after_several_forced_steps() {
        for retry in [false, true] {
            let mut ctx = SContext::new(vec![]);
            ctx.feed('a').unwrap();
            ctx.feed('x').unwrap();
            assert_eq!(ctx.checkpoint_count(), 1);
            assert!(ctx.can_feed(&';'));
            assert_eq!(ctx.userdata(), &[1]);
            if retry {
                assert!(ctx.clone().feed('!').is_err());
                ctx.debug_check();
            }
            ctx.feed(';').unwrap();
            ctx.debug_check();
            assert_eq!(
                ctx.accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .collect::<Vec<_>>(),
                [((), vec![1, 2, 6])]
            );
        }
    }
}
