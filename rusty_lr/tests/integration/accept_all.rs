mod eof_choices {
    use std::cell::Cell;
    thread_local! { static CALLS: Cell<usize> = const { Cell::new(0) }; }

    rusty_lr::lr1! {
        %tokentype char;
        %allow reduce_reduce_conflict($);
        %start S;
        S(u8): A {{ 7 }} | B {{ 7 }} | C {{ 7 }};
        A: 'x' { CALLS.set(CALLS.get()+1); };
        B: 'x' { CALLS.set(CALLS.get()+1); };
        C: 'x' { CALLS.set(CALLS.get()+1); };
    }

    #[test]
    fn parse_all_owns_the_lazy_search_across_reset() {
        CALLS.set(0);
        let calls = &CALLS;
        let mut ctx = SContext::new();
        let mut results = ctx.parse_all("x").unwrap().map(Result::unwrap);
        assert!(ctx.is_invalid());
        assert_eq!(calls.get(), 1);
        ctx.reset();
        assert_eq!(results.next().unwrap(), 7);
        assert_eq!(calls.get(), 1);
        assert_eq!(results.next().unwrap(), 7);
        drop(results);
        assert_eq!(calls.get(), 2);
    }

    #[test]
    fn eof_alternatives_are_lazy_and_preserve_duplicates() {
        CALLS.set(0);
        let calls = &CALLS;
        let mut ctx = SContext::new();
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
        assert_eq!(results.next().unwrap(), 7);
        assert_eq!(calls.get(), 1);
        assert_eq!(results.next().unwrap(), 7);
        assert_eq!(calls.get(), 2);
        drop(results);
        assert_eq!(calls.get(), 2);
        let all: Vec<_> = fork.accept_all().unwrap().map(Result::unwrap).collect();
        assert_eq!(all, [7, 7, 7]);
        assert_eq!(calls.get(), 5);
    }
}

mod nested {
    rusty_lr::lr1! {
        %tokentype char;
        %allow reduce_reduce_conflict($);
        %allow reduce_reduce_conflict('x');
        %allow reduce_reduce_conflict('!');
        %error Vec<u8>;
        %start S;
        S((usize, Vec<u8>)): bits=Choice+ {
            let bits: Vec<_> = bits.into_iter().collect();
            if bits.contains(&2) || bits.iter().sum::<u8>() % 2 == 0 { return Err(bits); }
            (bits.len(), bits)
        };
        Choice(u8): A | B;
        A(u8): 'x' {{0}} | '!' {{2}};
        B(u8): 'x' {{1}} | '!' {{2}};
    }

    #[test]
    fn semantic_failure_consumes_every_eof_path() {
        let mut ctx = SContext::new();
        ctx.feed('!').unwrap();
        let error = ctx.accept_all().err().unwrap().into_syntax().unwrap();
        assert_eq!(error.branch_errors.len(), 2);
        assert!(
            error
                .branch_errors
                .iter()
                .all(|e| e.reduce_action_error() == Some(&vec![2]))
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
        // Each rejected path carries its own choices in the error.
        let mut ctx = SContext::new();
        let error = ctx.parse("!xx").unwrap_err().into_syntax().unwrap();
        assert_eq!(error.input_index, 3);
        assert_eq!(error.branch_errors.len(), 8);
        for (i, branch) in error.branch_errors.iter().enumerate() {
            let i = i as u8;
            assert_eq!(
                branch.reduce_action_error(),
                Some(&vec![2, (i >> 1) & 1, i & 1])
            );
        }
    }

    #[test]
    fn replay_and_eof_choices_survive_semantic_pruning() {
        for len in 1..=9 {
            let mut ctx = SContext::new();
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
    use std::cell::RefCell;
    thread_local! {static VISITS:RefCell<Vec<u8>>=const{RefCell::new(Vec::new())};}

    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %error ();
        %allow reduce_reduce_conflict('x');
        %allow reduce_reduce_conflict($);

        S(u8): a=Bit b=Bit c=Bit {
            let path = 4 * a + 2 * b + c;
            VISITS.with_borrow_mut(|v|v.push(path));
            if path == 2 { return Err(()); }
            path / 2
        };
        Bit(u8): 'x' {{ 0 }} | 'x' {{ 1 }};
    }

    #[cfg(feature = "profile")]
    #[test]
    fn profile_preserves_lazy_order_duplicates_and_rejections() {
        use rusty_lr::profile::measure;
        let run = |limit| {
            measure(|| {
                SContext::new()
                    .parse_all("xxx")
                    .unwrap()
                    .take(limit)
                    .map(Result::unwrap)
                    .collect::<Vec<_>>()
            })
        };
        let (prefix, short) = run(2);
        assert_eq!(prefix, [0, 0]);
        assert!(short.rejected.is_empty());
        assert!(short.sites.values().all(|w| w.replayed == 0));
        let (values, full) = run(8);
        assert_eq!(values, [0, 0, 1, 2, 2, 3, 3]);
        assert_eq!(full.rejected.values().sum::<usize>(), 1);
        assert!(full.no_action.is_empty());
        assert_eq!(full.sites.values().map(|w| w.forks).sum::<usize>(), 7);
        assert_eq!(full.sites.values().map(|w| w.replayed).sum::<usize>(), 4);
        assert!(full.sites.values().all(|w| w.example.unwrap().lhs == "Bit"));
        assert_eq!(full.hotspots()[0].1.replayed, 2);
        assert!(
            full.sites
                .values()
                .any(|w| w.resumes > 0 && w.replayed == 0)
        );
        assert_eq!(full.sites.values().map(|w| w.resumes).sum::<usize>(), 7);
        let (_, outer) = measure(|| {
            let _ = run(8);
            let panic = std::panic::catch_unwind(|| measure(|| panic!("inner measurement")));
            assert!(panic.is_err());
            assert!(SContext::new().parse("x").is_err());
        });
        assert!(!outer.no_action.is_empty());
        assert!(outer.rejected.is_empty());
        assert!(outer.sites.is_empty());
    }

    #[test]
    fn stopping_after_replay_skips_unvisited_actions() {
        // The value ignores the last bit, so both EOF choices can yield duplicates.
        // To find the third success DFS replays a buffered token and rejects 010.
        let expected = [0, 0, 1, 2, 2, 3, 3];
        let mut ctx = SContext::new();
        assert_eq!(ctx.parse("xxx").unwrap(), expected[0]);
        // One extra request also checks exhaustion after the last success.
        for limit in 0..=expected.len() + 1 {
            VISITS.with_borrow_mut(Vec::clear);
            ctx.reset();
            let results = ctx.parse_all("xxx").unwrap();
            assert_eq!(VISITS.with_borrow(Clone::clone), [0]);
            let values: Vec<_> = results.take(limit).map(Result::unwrap).collect();
            let count = limit.min(expected.len());
            assert_eq!(values, expected[..count]);
            // parse_all finds path 000 even for take(0). A failed reduction
            // counts as work but does not count toward the requested limit.
            let attempts = count.max(1) + usize::from(count >= 3);
            assert_eq!(
                VISITS.with_borrow(Clone::clone),
                [0, 1, 2, 3, 4, 5, 6, 7][..attempts],
                "take({limit})"
            );
        }
    }
}

mod recovery {
    rusty_lr::lr1! {
        %optimize none;
        %allow reduce_reduce_conflict('b');
        %tokentype char;
        %location std::ops::Range<usize>;
        %start S;
        S(($location, Vec<char>)): A 'b' error ';' { (@error, A) } | B 'b' error ';' { (@error, B) };
        A(Vec<char>): 'a' { vec!['A'] };
        B(Vec<char>): 'a' { vec!['B'] };
    }

    #[test]
    fn parse_all_with_locations_preserves_spans_and_branch_order() {
        let input = [('a', 1..2), ('b', 2..3), ('!', 3..6), (';', 6..7)];
        let mut ctx = SContext::new();
        let first = ctx.parse_with_locations(input.clone()).unwrap();
        ctx.reset();
        ctx.feed_location('a', 1..2).unwrap();
        let results: Vec<_> = ctx
            .parse_all_with_locations(input.into_iter().skip(1))
            .unwrap()
            .map(Result::unwrap)
            .collect();
        assert_eq!(results[0], first);
        assert_eq!(results, [(3..6, vec!['A']), (3..6, vec!['B'])]);

        ctx.reset();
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
    fn cloned_branches_recover_independently() {
        let mut ctx = SContext::new();
        ctx.feed_location('a', 0..1).unwrap();
        ctx.feed_location('b', 1..2).unwrap();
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
        let expected = [(2..3, vec!['A']), (2..3, vec!['B'])];
        assert_eq!(results, expected);
    }
}

#[cfg(feature = "profile")]
mod profile_actions {
    use rusty_lr::profile::measure;

    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %error ();
        S: A 'b';
        A: ch='a' { if ch == 'a' { return Err(()); } };
    }

    #[test]
    fn profile_distinguishes_one_action_rejection_from_a_syntax_miss() {
        for incremental in [false, true] {
            for (input, rejects, misses) in [("ab", 1, 0), ("!", 0, 1)] {
                let (result, stats) = measure(|| {
                    let mut ctx = SContext::new();
                    if incremental {
                        for ch in input.chars() {
                            if ctx.feed(ch).is_err() {
                                return false;
                            }
                        }
                        ctx.accept().is_ok()
                    } else {
                        ctx.parse(input).is_ok()
                    }
                });
                assert!(!result);
                assert_eq!(stats.rejected.values().sum::<usize>(), rejects);
                assert_eq!(stats.no_action.values().sum::<usize>(), misses);
                for &(_, rule) in stats.rejected.keys() {
                    if let Some(reduction) = rule {
                        assert_eq!(reduction.lhs, "A");
                    }
                }
                assert!(stats.sites.is_empty());
            }
        }
    }
}
