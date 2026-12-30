mod eof_choices {
    use std::cell::Cell;
    use std::rc::Rc;

    rusty_lr::lr1! {
        %tokentype char;
        %allow reduce_reduce_conflict($);
        %userdata Rc<Cell<usize>>;
        %start S;
        S(u8): A {{ 7 }} | B {{ 7 }} | C {{ 7 }};
        A: 'x' { data.set(data.get()+1); };
        B: 'x' { data.set(data.get()+1); };
        C: 'x' { data.set(data.get()+1); };
    }

    #[test]
    fn parse_all_owns_the_lazy_search_across_reset() {
        let calls = Rc::new(Cell::new(0));
        let mut ctx = SContext::new(calls.clone());
        let mut results = ctx.parse_all("x").unwrap().map(Result::unwrap);
        assert!(ctx.is_invalid());
        assert_eq!(calls.get(), 1);
        ctx.reset(Rc::default());
        assert_eq!(results.next().unwrap().0, ctx.parse(['x']).unwrap().0);
        assert_eq!(calls.get(), 1);
        assert_eq!(results.next().unwrap().0, 7);
        drop(results);
        assert_eq!(calls.get(), 2);
    }

    #[test]
    fn eof_alternatives_are_lazy_and_preserve_duplicates() {
        let calls = Rc::new(Cell::new(0));
        let mut ctx = SContext::new(calls.clone());
        ctx.feed('x').unwrap();
        assert_eq!(ctx.checkpoint_count(), 0);
        let mut fork = ctx.clone();
        let mut results = ctx.accept_all().unwrap().map(Result::unwrap);
        assert!(ctx.is_invalid());
        #[cfg(not(debug_assertions))]
        assert!(
            ctx.accept_all()
                .err()
                .unwrap()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );
        drop(ctx);
        assert_eq!(calls.get(), 1);
        assert_eq!(results.next().unwrap().0, 7);
        assert_eq!(calls.get(), 1);
        assert_eq!(results.next().unwrap().0, 7);
        assert_eq!(calls.get(), 2);
        drop(results);
        assert_eq!(Rc::strong_count(&calls), 2);
        assert_eq!(calls.get(), 2);
        let all: Vec<_> = fork
            .accept_all()
            .unwrap()
            .map(Result::unwrap)
            .map(|p| p.0)
            .collect();
        assert_eq!(all, [7, 7, 7]);
        assert_eq!(calls.get(), 5);
    }
}

mod nested {
    rusty_lr::lr1! {
        %tokentype char;
        %allow reduce_reduce_conflict($);
        %allow reduce_reduce_conflict('x');
        %userdata Vec<u8>;
        %error &'static str;
        %start S;
        S(usize): Choice+ {
            if data.contains(&2) || data.iter().sum::<u8>() % 2 == 0 { return Err("rejected"); }
            data.len()
        };
        Choice: A | B;
        A: 'x' { data.push(0); };
        B: 'x' { data.push(1); };
    }

    #[test]
    fn semantic_failure_consumes_every_eof_path() {
        let mut ctx = SContext::new(vec![2]);
        ctx.feed('x').unwrap();
        let error = ctx.accept_all().err().unwrap().into_syntax().unwrap();
        assert_eq!(error.branch_errors.len(), 2);
        assert!(
            error
                .branch_errors
                .iter()
                .all(|e| e.reduce_action_error() == Some(&"rejected"))
        );
        #[cfg(not(debug_assertions))]
        assert!(
            ctx.accept_all()
                .err()
                .unwrap()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );
    }

    #[test]
    fn action_errors_without_recovery_preserve_buffered_choices() {
        // The initial 2 rejects every path at EOF. DFS must replay earlier
        // tokens and report each branch's data in the original search order.
        let mut ctx = SContext::new(vec![2]);
        let error = ctx.parse("xxx").unwrap_err().into_syntax().unwrap();
        assert_eq!(error.input_index, 3);
        assert_eq!(error.branch_errors.len(), 8);
        for (i, branch) in error.branch_errors.iter().enumerate() {
            let i = i as u8;
            assert_eq!(branch.reduce_action_error(), Some(&"rejected"));
            assert_eq!(branch.userdata(), &[2, i >> 2, (i >> 1) & 1, i & 1]);
        }
    }

    #[test]
    fn replay_and_eof_choices_survive_semantic_pruning() {
        for len in 1..=9 {
            let mut ctx = SContext::new(vec![]);
            for _ in 0..len {
                ctx.feed('x').unwrap();
            }
            let first = ctx.clone().accept().unwrap();
            let results: Vec<_> = ctx.accept_all().unwrap().map(Result::unwrap).collect();
            assert_eq!(results[0], first);
            // For this grammar each conflict tries A before B, including at EOF.
            // Check the traversal order as well as the multiset of surviving paths.
            let expected: Vec<_> = (0..1usize << len)
                .filter(|i| i.count_ones() % 2 == 1)
                .map(|i| (len, (0..len).rev().map(|j| ((i >> j) & 1) as u8).collect()))
                .collect();
            assert_eq!(results, expected);
        }
    }
}

mod prefixes {
    use std::{cell::RefCell, rc::Rc};

    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %userdata Rc<RefCell<Vec<u8>>>;
        %error ();
        %allow reduce_reduce_conflict('x');
        %allow reduce_reduce_conflict($);

        S(u8): a=Bit b=Bit c=Bit {
            let path = 4 * a + 2 * b + c;
            data.borrow_mut().push(path);
            if path == 2 { return Err(()); }
            path / 2
        };
        Bit(u8): 'x' {{ 0 }} | 'x' {{ 1 }};
    }

    #[test]
    fn stopping_after_replay_skips_unvisited_actions() {
        // The value ignores the last bit, so both EOF choices can yield duplicates.
        // To find the third success DFS replays a buffered token and rejects 010.
        let expected = [0, 0, 1, 2, 2, 3, 3];
        let mut ctx = SContext::new(Rc::default());
        assert_eq!(ctx.parse("xxx").unwrap().0, expected[0]);
        // One extra request also checks exhaustion after the last success.
        for limit in 0..=expected.len() + 1 {
            let visits = Rc::new(RefCell::new(Vec::new()));
            ctx.reset(visits.clone());
            let results = ctx.parse_all("xxx").unwrap();
            assert_eq!(*visits.borrow(), [0]);
            let values: Vec<_> = results.take(limit).map(|r| r.unwrap().0).collect();
            let count = limit.min(expected.len());
            assert_eq!(values, expected[..count]);
            // parse_all finds path 000 even for take(0). A failed reduction
            // counts as work but does not count toward the requested limit.
            let attempts = count.max(1) + usize::from(count >= 3);
            assert_eq!(
                *visits.borrow(),
                [0, 1, 2, 3, 4, 5, 6, 7][..attempts],
                "take({limit})"
            );
            assert_eq!(Rc::strong_count(&visits), 1);
        }
    }
}

mod recovery {
    rusty_lr::lr1! {
        %optimize none;
        %allow reduce_reduce_conflict('b');
        %tokentype char;
        %userdata Vec<char>;
        %location std::ops::Range<usize>;
        %start S;
        S(std::ops::Range<usize>): A 'b' error ';' { @error } | B 'b' error ';' { @error };
        A(()): 'a' { data.push('A'); };
        B(()): 'a' { data.push('B'); };
    }

    #[test]
    fn parse_all_with_locations_preserves_spans_and_branch_order() {
        let input = [('a', 1..2), ('b', 2..3), ('!', 3..6), (';', 6..7)];
        let mut ctx = SContext::new(Vec::new());
        let first = ctx.parse_with_locations(input.clone()).unwrap();
        ctx.reset(Vec::new());
        ctx.feed_location('a', 1..2).unwrap();
        let results: Vec<_> = ctx
            .parse_all_with_locations(input.into_iter().skip(1))
            .unwrap()
            .map(Result::unwrap)
            .collect();
        assert_eq!(results[0], first);
        assert_eq!(results, [(3..6, vec!['A']), (3..6, vec!['B'])]);

        ctx.reset(Vec::new());
        let error = ctx
            .parse_all_with_locations([('x', 8..9)])
            .err()
            .unwrap()
            .into_syntax()
            .unwrap();
        assert_eq!((error.input_index, error.location), (0, 8..9));
        assert!(ctx.is_invalid());
    }

    #[test]
    fn cloned_branches_keep_their_own_data_and_recover() {
        let mut ctx = SContext::new(Vec::new());
        ctx.feed_location('a', 0..1).unwrap();
        ctx.feed_location('b', 1..2).unwrap();
        let active = ctx.userdata()[0];
        ctx.userdata_mut().push('*');
        let err = ctx
            .clone()
            .accept_all()
            .err()
            .unwrap()
            .into_syntax()
            .unwrap();
        assert_eq!(err.branch_errors.len(), 2);
        ctx.debug_check();
        ctx.feed_location('!', 2..3).unwrap();
        ctx.feed_location(';', 3..4).unwrap();
        let mut results: Vec<_> = ctx.accept_all().unwrap().map(Result::unwrap).collect();
        results.sort_by_key(|(_, data)| data[0]);
        let mut expected = [(2..3, vec!['A']), (2..3, vec!['B'])];
        expected[usize::from(active == 'B')].1.push('*');
        assert_eq!(results, expected);
    }
}
