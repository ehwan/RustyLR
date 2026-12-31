mod recursive {
    use std::{cell::Cell, rc::Rc};

    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %userdata (Vec<u8>, Rc<Cell<usize>>);
        %allow reduce_reduce_conflict($);
        S(usize)
            : 'x' s=S { data.0.push(1); data.1.set(data.1.get()+1); s+1 }
            | 'x' s=S { data.0.push(2); data.1.set(data.1.get()+1); s+2 }
            | 'x' {{ 0 }};
    }

    #[test]
    fn eof_replay_keeps_independent_actions_and_duplicate_values() {
        const {
            assert!(
                <Data as rusty_lr::parser::semantic_value::SemanticValue>::HAS_SHARED_REDUCTIONS
            )
        };
        let calls = Rc::new(Cell::new(0));
        let mut ctx = SContext::new((vec![], calls.clone()));
        let mut results = ctx.parse_all("xxxx").unwrap().map(Result::unwrap);
        assert_eq!(calls.get(), 3);
        let (first, (path, _)) = results.next().unwrap();
        assert_eq!(path, [1, 1, 1]);
        assert_eq!(calls.get(), 3);
        let (_, (next_path, _)) = results.next().unwrap();
        assert_eq!(next_path, [1, 1, 2]);
        drop(results);
        assert_eq!(calls.get(), 4);

        ctx.reset(Default::default());
        let (value, (single_path, _)) = ctx.parse("xxxx").unwrap();
        assert_eq!((value, single_path), (first, path));
        ctx.reset(Default::default());
        let values: Vec<_> = ctx
            .parse_all("xxx")
            .unwrap()
            .map(|item| {
                let (value, (path, _)) = item.unwrap();
                (value, path)
            })
            .collect();
        assert_eq!(
            values,
            [
                (2, vec![1, 1]),
                (3, vec![1, 2]),
                (3, vec![2, 1]),
                (4, vec![2, 2])
            ]
        );
    }
}

mod epsilon {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %userdata Vec<u8>;
        %error u8;
        %allow shift_reduce_conflict('x');
        %allow reduce_reduce_conflict('x');

        S(u8): A 'x' '!' { A } | 'x' '!' {{ 3 }};
        A(u8): { data.push(1); if data.len() == 1 { return Err(1); } 1 }
             | { data.push(2); 2 };
    }

    #[test]
    fn rejection_leaves_sibling_and_shift_available() {
        let mut ctx = SContext::new(vec![]);
        let results: Vec<_> = ctx.parse_all("x!").unwrap().map(Result::unwrap).collect();
        assert_eq!(results, [(2, vec![2]), (3, vec![])]);
    }
}

mod checkpoint_locations {
    use std::ops::Range;

    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %start S;
        %error &'static str;
        %allow reduce_reduce_conflict(';');
        S((Range<usize>, Range<usize>)): 'p' a=A ';' { (a, @a) };
        A(Range<usize>)
            : 'x' {
                let owned: Range<usize> = @1;
                if owned.start > 0 { return Err("reject unit"); }
                owned
            }
            | 'x' { assert_eq!(@$, &@1); @1 }
            | { if @$.start > 0 { return Err("reject empty"); } 0..0 }
            | { @$.clone() };
    }

    #[test]
    fn rejection_preserves_unit_and_empty_spans_for_the_next_branch() {
        for child in [false, true] {
            let mut ctx = SContext::new(());
            ctx.feed_location('p', 3..5).unwrap();
            if child {
                ctx.feed_location('x', 9..11).unwrap();
            }
            ctx.feed_location(';', 15..16).unwrap();
            ctx.debug_check();
            let span = if child { 9..11 } else { 5..5 };
            let results: Vec<_> = ctx.accept_all().unwrap().map(Result::unwrap).collect();
            assert_eq!(results, [((span.clone(), span), ())]);
        }
    }
}

mod mixed_widths {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %allow reduce_reduce_conflict($);
        // The alternatives on 'z' enable sharing for this parser. On 'x'
        // the planner must still inspect the pop counts in the current cell.
        S(usize): 'x' s=S { 2*s } | 'x' 'x' s=S { 2*s+1 } | 'x' {{ 1 }}
                | 'z' {{ 0 }} | 'z' {{ 1 }};
    }

    #[test]
    fn different_pop_counts_keep_distinct_continuations() {
        let mut ctx = SContext::new(());
        let values: Vec<_> = ctx
            .parse_all("xxxx")
            .unwrap()
            .map(|r| r.unwrap().0)
            .collect();
        assert_eq!(values, [8, 5, 6]);
    }
}

mod merged {
    use std::ops::Range;
    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %start S;
        %allow reduce_reduce_conflict(';');
        %merge A { assert_eq!(@$, &(10..12)); lhs * 10 + rhs };
        S(u32): A ';' { A };
        A(u32): 'x' {{ 1 }} | 'x' {{ 2 }} | 'x' {{ 3 }};
    }

    #[test]
    fn merge_visits_each_participant_at_the_original_span() {
        let mut ctx = SContext::new(());
        ctx.feed_location('x', 10..12).unwrap();
        ctx.feed_location(';', 12..13).unwrap();
        ctx.debug_check();
        #[cfg(feature = "tree")]
        assert!(
            ctx.to_tree_list()
                .iter()
                .any(|tree| matches!(tree, rusty_lr::tree::Tree::Packed(xs) if xs.len() == 3))
        );
        let values: Vec<_> = ctx.accept_all().unwrap().map(Result::unwrap).collect();
        assert_eq!(values, [(123, ())]);
    }
}

mod recovery {
    use std::ops::Range;
    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %start S;
        %userdata Vec<u8>;
        %allow reduce_reduce_conflict(error);
        S((u8, Range<usize>)): a=A error ';' { (a, @a.clone()) };
        A(u8): 'x' { data.push(1); 1 } | 'x' { data.push(2); 2 };
    }

    #[test]
    fn recovery_resumes_the_other_reduction_with_its_own_data_and_location() {
        let mut ctx = SContext::new(vec![]);
        ctx.feed_location('x', 20..23).unwrap();
        assert!(ctx.try_can_panic().unwrap());
        assert!(ctx.userdata().is_empty());
        ctx.feed_location('?', 23..24).unwrap();
        ctx.feed_location(';', 24..25).unwrap();
        ctx.debug_check();
        let values: Vec<_> = ctx.accept_all().unwrap().map(Result::unwrap).collect();
        assert_eq!(values, [((1, 20..23), vec![1]), ((2, 20..23), vec![2])]);
    }
}

mod preferences {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %allow shift_reduce_conflict('a');
        %allow reduce_reduce_conflict($);
        S((usize, u8))
            : 'g' head='a'+ 'a' 'a'*! Choice { (head.len(), Choice) }
            | 'l' head='a'+? 'a' 'a'*! Choice { (head.len(), Choice) };
        Choice(u8): '!' {{ 1 }} | '!' {{ 2 }};
    }

    #[test]
    fn exhaust_each_shared_choice_before_changing_the_split() {
        for (input, splits) in [("gaaaa!", [3, 2, 1]), ("laaaa!", [1, 2, 3])] {
            let mut ctx = SContext::new(());
            let expected = splits.into_iter().flat_map(|n| [(n, 1), (n, 2)]);
            assert!(
                ctx.parse_all(input)
                    .unwrap()
                    .map(|r| r.unwrap().0)
                    .eq(expected)
            );
        }
    }
}
