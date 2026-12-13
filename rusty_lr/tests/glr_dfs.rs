use std::cell::Cell;
use std::collections::BTreeSet;
use std::rc::Rc;

use rusty_lr::lr1;

mod ambiguous_expr_and_discard_branch {
    use super::*;

    lr1! {
        %glr;
        %tokentype char;
        %userdata Vec<&'static str>;
        %start E;

        Digit(String): d=['0'-'9'] { d.to_string() };

        E(String)
            : left=E '+' right=E {
                data.push("+");
                format!("({}+{})", left, right)
            }
            | left=E '*' right=E {
                data.push("*");
                format!("({}*{})", left, right)
            }
            | Digit
            ;
    }

    #[test]
    fn dfs_enumerates_exact_same_parse_set_as_bfs_via_discard_branch() {
        let input = "1+2*3+4";

        // Collect all BFS results as reference.
        let mut bfs = EBfsContext::new(Vec::new());
        for ch in input.chars() {
            bfs.feed(ch).unwrap();
        }
        let bfs_results: BTreeSet<(String, Vec<&'static str>)> =
            bfs.accept_all().unwrap().collect();
        assert_eq!(bfs_results.len(), 5);

        // Enumerate every branch from DFS by cloning before accept() and calling discard_branch().
        let mut dfs = EDfsContext::new(Vec::new());
        for ch in input.chars() {
            dfs.feed(ch).unwrap();
            dfs.debug_check();
        }

        // Before EOF, there can be multiple branches at the last token, and EOF itself can
        // branch further; test mid-parse discard_branch() exhaustiveness.
        let mut mid_parse_states = 0usize;
        let mut dfs_results: BTreeSet<(String, Vec<&'static str>)> = BTreeSet::new();
        while !dfs.is_empty() {
            let mut fork = dfs.clone();
            let (expr, ud) = fork.accept().unwrap();
            dfs_results.insert((expr, ud));

            let discarded = dfs.discard_branch();
            assert!(discarded.is_some());
            dfs.debug_check();
            mid_parse_states += 1;
        }
        // After exhaustion, discard_branch returns None and feed/accept report consumed.
        assert!(dfs.discard_branch().is_none());
        assert!(dfs.is_empty());
        assert!(dfs.feed('+').unwrap_err().is_consumed_context());
        assert!(dfs.accept().unwrap_err().is_consumed_context());

        // Every accepted result from DFS must be in the BFS parse set.
        assert!(mid_parse_states >= 1);
        for res in &dfs_results {
            assert!(
                bfs_results.contains(res),
                "unexpected DFS result: {:?}",
                res
            );
        }

        // Single-shot accept() on a fresh DFS context returns one valid parse and consumes it.
        let mut single = EDfsContext::new(Vec::new());
        for ch in input.chars() {
            single.feed(ch).unwrap();
            single.debug_check();
        }
        let one = single.accept().unwrap();
        assert!(bfs_results.contains(&one));
        assert!(single.is_empty());
        assert!(single.accept().unwrap_err().is_consumed_context());
        assert!(single.discard_branch().is_none());
    }
}

mod delayed_disambiguation {
    use super::*;

    lr1! {
        %glr;
        %nooptim;
        %tokentype char;
        %userdata Vec<&'static str>;
        %start S;

        S(&'static str)
            : A 'b' 'c' 'x' { "branch_A" }
            | B 'b' 'c' 'y' { "branch_B" }
            | C 'b' 'c' 'z' { "branch_C" }
            ;

        A(()): 'a' { data.push("reduce_A"); };
        B(()): 'a' { data.push("reduce_B"); };
        C(()): 'a' { data.push("reduce_C"); };
    }

    #[test]
    fn backtracks_across_multiple_buffered_tokens_to_matching_branch() {
        for (tail, expected_val, expected_tag) in [
            ('x', "branch_A", "reduce_A"),
            ('y', "branch_B", "reduce_B"),
            ('z', "branch_C", "reduce_C"),
        ] {
            let mut dfs = SDfsContext::new(Vec::new());
            for ch in ['a', 'b', 'c', tail] {
                dfs.feed(ch).unwrap();
                dfs.debug_check();
            }
            let (val, ud) = dfs.accept().unwrap();
            assert_eq!(val, expected_val);
            assert_eq!(ud, vec![expected_tag]);
        }
    }

    #[test]
    fn discard_branch_walks_all_three_branches_at_shared_prefix() {
        let mut dfs = SDfsContext::new(Vec::new());
        for ch in ['a', 'b', 'c'] {
            dfs.feed(ch).unwrap();
            dfs.debug_check();
        }

        let mut seen = Vec::new();
        while !dfs.is_empty() {
            let ud = dfs.discard_branch().unwrap();
            dfs.debug_check();
            seen.push(ud);
        }
        assert!(dfs.discard_branch().is_none());
        seen.sort();
        assert_eq!(
            seen,
            vec![vec!["reduce_A"], vec!["reduce_B"], vec!["reduce_C"]]
        );
    }
}

mod clone_counting {
    use super::*;

    #[derive(Debug, PartialEq, Eq)]
    pub struct TrackedToken {
        pub kind: char,
        pub clones: Rc<Cell<usize>>,
    }

    impl Clone for TrackedToken {
        fn clone(&self) -> Self {
            self.clones.set(self.clones.get() + 1);
            TrackedToken {
                kind: self.kind,
                clones: Rc::clone(&self.clones),
            }
        }
    }

    #[derive(Debug, PartialEq, Eq)]
    pub struct TrackedValue {
        pub tag: &'static str,
        pub clones: Rc<Cell<usize>>,
    }

    impl Clone for TrackedValue {
        fn clone(&self) -> Self {
            self.clones.set(self.clones.get() + 1);
            TrackedValue {
                tag: self.tag,
                clones: Rc::clone(&self.clones),
            }
        }
    }

    #[derive(Debug)]
    pub struct TrackedUserData {
        pub value_clones: Rc<Cell<usize>>,
        pub ud_clones: Rc<Cell<usize>>,
        pub log: Vec<&'static str>,
    }

    impl Clone for TrackedUserData {
        fn clone(&self) -> Self {
            self.ud_clones.set(self.ud_clones.get() + 1);
            TrackedUserData {
                value_clones: Rc::clone(&self.value_clones),
                ud_clones: Rc::clone(&self.ud_clones),
                log: self.log.clone(),
            }
        }
    }

    lr1! {
        %glr;
        %nooptim;
        %tokentype TrackedToken;
        %userdata TrackedUserData;
        %start S;

        %token tok_d TrackedToken { kind: 'd', .. };
        %token tok_a TrackedToken { kind: 'a', .. };
        %token tok_b TrackedToken { kind: 'b', .. };
        %token tok_x TrackedToken { kind: 'x', .. };
        %token tok_y TrackedToken { kind: 'y', .. };
        %token tok_p TrackedToken { kind: '+', .. };

        S(TrackedValue)
            : Det
            | Amb
            | Suppress
            ;

        // Pure deterministic path inside a GLR grammar.
        Det(TrackedValue)
            : tok_d Det {
                data.log.push("det_step");
                Det
            }
            | tok_d {
                data.log.push("det_base");
                TrackedValue { tag: "det", clones: Rc::clone(&data.value_clones) }
            }
            ;

        // 2-way R/R conflict resolved later by 'x' or 'y'.
        Amb(TrackedValue)
            : Left tok_b tok_x { Left }
            | Right tok_b tok_y { Right }
            ;

        Left(TrackedValue): tok_a {
            data.log.push("left");
            TrackedValue { tag: "left", clones: Rc::clone(&data.value_clones) }
        };
        Right(TrackedValue): tok_a {
            data.log.push("right");
            TrackedValue { tag: "right", clones: Rc::clone(&data.value_clones) }
        };

        // S/R conflict where reduce suppresses shift via `*shift = false`.
        Suppress(TrackedValue)
            : Suppress tok_p Suppress {
                *shift = false;
                data.log.push("suppress_reduce");
                TrackedValue { tag: "sup", clones: Rc::clone(&data.value_clones) }
            }
            | tok_x {
                TrackedValue { tag: "x", clones: Rc::clone(&data.value_clones) }
            }
            ;
    }

    fn tok(kind: char, counter: &Rc<Cell<usize>>) -> TrackedToken {
        TrackedToken {
            kind,
            clones: Rc::clone(counter),
        }
    }

    #[test]
    fn deterministic_path_performs_zero_clones() {
        let term_clones = Rc::new(Cell::new(0));
        let value_clones = Rc::new(Cell::new(0));
        let ud_clones = Rc::new(Cell::new(0));

        let mut dfs = SDfsContext::new(TrackedUserData {
            value_clones: Rc::clone(&value_clones),
            ud_clones: Rc::clone(&ud_clones),
            log: Vec::new(),
        });

        for _ in 0..8 {
            dfs.feed(tok('d', &term_clones)).unwrap();
            assert_eq!(dfs.checkpoint_count(), 0);
            dfs.debug_check();
        }
        let (val, ud) = dfs.accept().unwrap();
        assert_eq!(val.tag, "det");
        assert_eq!(ud.log.len(), 8);

        assert_eq!(
            value_clones.get(),
            0,
            "no Data clones on deterministic path"
        );
        assert_eq!(
            ud_clones.get(),
            0,
            "no UserData clones on deterministic path"
        );
        #[cfg(not(feature = "tree"))]
        assert_eq!(term_clones.get(), 0, "no Term clones on deterministic path");
    }

    #[test]
    fn backtracking_to_last_alternative_moves_without_extra_clones_and_drains_buffer() {
        let term_clones = Rc::new(Cell::new(0));
        let value_clones = Rc::new(Cell::new(0));
        let ud_clones = Rc::new(Cell::new(0));

        let mut dfs = SDfsContext::new(TrackedUserData {
            value_clones: Rc::clone(&value_clones),
            ud_clones: Rc::clone(&ud_clones),
            log: Vec::new(),
        });

        // 'a' shifts deterministically; conflict occurs when lookahead 'b' arrives.
        dfs.feed(tok('a', &term_clones)).unwrap();
        assert_eq!(dfs.checkpoint_count(), 0);
        assert_eq!(ud_clones.get(), 0);

        dfs.feed(tok('b', &term_clones)).unwrap();
        assert_eq!(dfs.checkpoint_count(), 1);
        // Only 1 userdata clone was made for the first alternative; the 2nd stays owned in checkpoint.
        assert_eq!(ud_clones.get(), 1);
        dfs.debug_check();

        // Feed 'y': forces backtrack from Left to Right (the LAST alternative).
        let ud_clones_before_backtrack = ud_clones.get();
        #[cfg(not(feature = "tree"))]
        let term_clones_before_backtrack = term_clones.get();
        let value_clones_before_backtrack = value_clones.get();
        dfs.feed(tok('y', &term_clones)).unwrap();
        dfs.debug_check();

        // Last alternative popped the only checkpoint and MOVED node data, userdata, and buffered
        // input tokens without any additional clones!
        assert_eq!(dfs.checkpoint_count(), 0);
        assert_eq!(
            ud_clones.get(),
            ud_clones_before_backtrack,
            "last checkpoint alternative must move userdata without cloning"
        );
        #[cfg(not(feature = "tree"))]
        assert_eq!(
            term_clones.get(),
            term_clones_before_backtrack,
            "last checkpoint alternative must move buffered tokens and exclusive node data without cloning"
        );
        assert_eq!(value_clones.get(), value_clones_before_backtrack);

        let (val, ud) = dfs.accept().unwrap();
        assert_eq!(val.tag, "right");
        assert_eq!(ud.log, vec!["right"]);
        assert_eq!(value_clones.get(), 0);
    }

    #[test]
    fn shift_suppression_immediately_drops_checkpoint() {
        let term_clones = Rc::new(Cell::new(0));
        let value_clones = Rc::new(Cell::new(0));
        let ud_clones = Rc::new(Cell::new(0));

        let mut dfs = SDfsContext::new(TrackedUserData {
            value_clones: Rc::clone(&value_clones),
            ud_clones: Rc::clone(&ud_clones),
            log: Vec::new(),
        });

        for ch in ['x', '+', 'x', '+', 'x'] {
            dfs.feed(tok(ch, &term_clones)).unwrap();
            // Because `*shift = false` removes the only pending shift, no checkpoint remains!
            assert_eq!(dfs.checkpoint_count(), 0);
            dfs.debug_check();
        }
        // After `*shift = false` dropped the checkpoint, the final `'x'` and `accept()` must not
        // buffer inputs or perform extra clones.
        let term_clones_before_accept = term_clones.get();
        let ud_clones_before_accept = ud_clones.get();
        let (val, ud) = dfs.accept().unwrap();
        assert_eq!(val.tag, "sup");
        assert_eq!(ud.log, vec!["suppress_reduce", "suppress_reduce"]);
        assert_eq!(term_clones.get(), term_clones_before_accept);
        assert_eq!(ud_clones.get(), ud_clones_before_accept);
    }
}

mod dynamic_precedence_and_semantic_pruning {
    use super::*;

    lr1! {
        %glr;
        %tokentype char;
        %userdata Vec<&'static str>;
        %error String;
        %start E;

        Digit(i32): d=['0'-'9'] { d.to_digit(10).unwrap() as i32 };

        E(i32)
            : left=E '+' right=E {
                match lookahead.to_term() {
                    Some('*') => return Err("defer add for mul".to_string()),
                    _ => {
                        *shift = false;
                        data.push("add");
                        left + right
                    }
                }
            }
            | left=E '*' right=E {
                *shift = false;
                data.push("mul");
                left * right
            }
            | Digit
            ;
    }

    #[test]
    fn dynamic_precedence_matches_bfs_exactly() {
        for input in ["1+2*3+4", "2*3+4*5", "1+2+3*4*5+6"] {
            let mut bfs = EBfsContext::new(Vec::new());
            let mut dfs = EContext::new(Vec::new());

            for ch in input.chars() {
                bfs.feed(ch).unwrap();
                dfs.feed(ch).unwrap();
                dfs.debug_check();
            }

            let bfs_all: Vec<_> = bfs.accept_all().unwrap().collect();
            assert_eq!(bfs_all.len(), 1);
            let dfs_one = dfs.accept().unwrap();
            assert_eq!(dfs_one, bfs_all[0]);
        }
    }
}

mod error_and_reuse_bfs_parity {
    use super::*;

    lr1! {
        %glr;
        %tokentype char;
        %userdata &'static str;
        %error &'static str;
        %start S;

        // Branch A expects ')' after 'a'; Branch B expects ';' after 'a'.
        S(&'static str)
            : A ')' { "A_ok" }
            | B ';' { "B_ok" }
            ;

        A(()): 'a' { *data = "A"; };
        B(()): 'a' { *data = "B"; };
    }

    #[test]
    fn no_action_failure_reports_all_branches_and_restores_both_for_future_feed() {
        let mut bfs = SBfsContext::new("init");
        let mut dfs = SDfsContext::new("init");

        // Feed 'a': branches into A (expects ')') and B (expects ';').
        // Wait: R/R happens on the next lookahead after 'a', so let's test on invalid '+'.
        bfs.feed('a').unwrap();
        dfs.feed('a').unwrap();
        dfs.debug_check();

        // Feed invalid '+': both A and B fail at '+' with NoAction (in fact at state after 'a').
        let bfs_err = bfs.feed('+').unwrap_err();
        let dfs_err = dfs.feed('+').unwrap_err();
        dfs.debug_check();

        assert!(!dfs_err.is_consumed_context());
        assert_eq!(dfs_err.branch_errors.len(), bfs_err.branch_errors.len());
        assert!(!dfs.is_empty());

        // Context is still reusable! Feeding ';' (only valid for B) succeeds on both.
        bfs.feed(';').unwrap();
        dfs.feed(';').unwrap();
        dfs.debug_check();

        assert_eq!(dfs.accept().unwrap(), bfs.accept().unwrap());
    }

    mod multi_branch_restore_after_fork {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %userdata &'static str;
            %error &'static str;
            %start S;

            // Fork happens on 'b' (reducing A vs B), then at next token A expects ')' and B expects ';'.
            S(&'static str)
                : A 'b' ')' { "A_ok" }
                | B 'b' ';' { "B_ok" }
                ;

            A(()): 'a' { *data = "A"; };
            B(()): 'a' { *data = "B"; };
        }

        #[test]
        fn failed_feed_restores_all_no_action_branches_at_k_so_second_branch_succeeds_next() {
            let mut bfs = SBfsContext::new("init");
            let mut dfs = SDfsContext::new("init");

            for ch in ['a', 'b'] {
                bfs.feed(ch).unwrap();
                dfs.feed(ch).unwrap();
                dfs.debug_check();
            }
            assert_eq!(dfs.checkpoint_count(), 1);

            // Feed invalid '+' at position 2: both A and B reach position 2 and get NoAction.
            let bfs_err = bfs.feed('+').unwrap_err();
            let dfs_err = dfs.feed('+').unwrap_err();
            dfs.debug_check();

            let mut bfs_uds: Vec<_> = bfs_err
                .branch_errors
                .iter()
                .map(|e| *e.userdata())
                .collect();
            let mut dfs_uds: Vec<_> = dfs_err
                .branch_errors
                .iter()
                .map(|e| *e.userdata())
                .collect();
            bfs_uds.sort();
            dfs_uds.sort();
            assert_eq!(dfs_uds, bfs_uds);
            assert_eq!(dfs_uds, vec!["A", "B"]);

            // Both branches are restored at position 2 (FreshLookahead), so ';' (Branch B) succeeds!
            bfs.feed(';').unwrap();
            dfs.feed(';').unwrap();
            dfs.debug_check();

            assert_eq!(dfs.accept().unwrap(), ("B_ok", "B"));
            assert_eq!(bfs.accept().unwrap(), ("B_ok", "B"));
        }

        #[test]
        fn accept_eof_no_action_leaves_context_reusable() {
            let mut dfs = SDfsContext::new("init");
            dfs.feed('a').unwrap();
            dfs.feed('b').unwrap();

            // Premature EOF fails with NoAction for both A and B, leaving context reusable.
            let err = dfs.accept().unwrap_err();
            assert!(!err.is_consumed_context());
            assert_eq!(err.branch_errors.len(), 2);
            assert!(!dfs.is_empty());
            dfs.debug_check();

            // Feeding ';' afterwards succeeds on Branch B!
            dfs.feed(';').unwrap();
            assert_eq!(dfs.accept().unwrap(), ("B_ok", "B"));
        }
    }

    mod mixed_reduce_error_and_no_action {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %userdata &'static str;
            %error &'static str;
            %start S;

            // Fork on 'b':
            // - A reduces 'a' -> 'b' -> on 'x', FailA reduces and returns Err!
            // - B reduces 'a' -> 'b' -> expects 'y' (so on 'x', B gets NoAction!).
            S(&'static str)
                : A 'b' FailA 'x' { "A_ok" }
                | B 'b' 'y' { "B_ok" }
                ;

            A(()): 'a' { *data = "A"; };
            B(()): 'a' { *data = "B"; };
            FailA(()): "" {
                *data = "A_failed";
                if true {
                    return Err("semantic_reject");
                }
            };
        }

        #[test]
        fn mixed_reduce_error_consumes_only_failed_branch_and_keeps_no_action_branch_alive() {
            let mut bfs = SBfsContext::new("init");
            let mut dfs = SDfsContext::new("init");

            for ch in ['a', 'b'] {
                bfs.feed(ch).unwrap();
                dfs.feed(ch).unwrap();
                dfs.debug_check();
            }

            // Feed 'x': Branch A fails via ReduceAction, Branch B fails via NoAction.
            let bfs_err = bfs.feed('x').unwrap_err();
            let dfs_err = dfs.feed('x').unwrap_err();
            dfs.debug_check();

            assert!(!dfs_err.is_consumed_context());
            assert_eq!(dfs_err.branch_errors.len(), 2);
            assert_eq!(dfs_err.branch_errors.len(), bfs_err.branch_errors.len());
            assert!(
                dfs_err
                    .branch_errors
                    .iter()
                    .any(|e| e.reduce_action_error() == Some(&"semantic_reject"))
            );
            assert!(
                dfs_err
                    .branch_errors
                    .iter()
                    .any(|e| e.reduce_action_error().is_none() && *e.userdata() == "B")
            );

            // Branch B was restored, so feeding 'y' succeeds on both!
            bfs.feed('y').unwrap();
            dfs.feed('y').unwrap();
            dfs.debug_check();
            assert_eq!(dfs.accept().unwrap(), ("B_ok", "B"));
            assert_eq!(bfs.accept().unwrap(), ("B_ok", "B"));
        }
    }

    mod all_reduce_errors_consume_context {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %userdata &'static str;
            %error &'static str;
            %start S;

            S(&'static str)
                : A 'b' FailA 'x' { "A" }
                | B 'b' FailB 'x' { "B" }
                ;

            A(()): 'a' { *data = "A"; };
            B(()): 'a' { *data = "B"; };
            FailA(()): "" {
                if true {
                    return Err("err_A");
                }
            };
            FailB(()): "" {
                if true {
                    return Err("err_B");
                }
            };
        }

        #[test]
        fn all_reduce_action_failures_consume_context_matching_bfs() {
            let mut bfs = SBfsContext::new("init");
            let mut dfs = SDfsContext::new("init");

            for ch in ['a', 'b'] {
                bfs.feed(ch).unwrap();
                dfs.feed(ch).unwrap();
            }

            let bfs_err = bfs.feed('x').unwrap_err();
            let dfs_err = dfs.feed('x').unwrap_err();
            assert!(!dfs_err.is_consumed_context());
            assert_eq!(dfs_err.branch_errors.len(), 2);
            assert_eq!(dfs_err.branch_errors.len(), bfs_err.branch_errors.len());

            // Both contexts are now consumed.
            assert!(dfs.is_empty());
            assert!(dfs.feed('x').unwrap_err().is_consumed_context());
            assert!(bfs.feed('x').unwrap_err().is_consumed_context());
            assert!(dfs.accept().unwrap_err().is_consumed_context());
        }
    }
}

mod panic_mode_recovery {
    use super::*;

    mod sync_reduce_chain {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %location std::ops::Range<usize>;
            %userdata Vec<std::ops::Range<usize>>;
            %start S;

            S(&'static str): error Tail {
                data.push(@error.clone());
                "recovered"
            };

            Tail(()): Empty 's' { () };
            Empty(()): "" { () };
        }

        #[test]
        fn dfs_recovery_feeds_sync_token_through_reduce_chain_matching_bfs() {
            let mut bfs = SBfsContext::new(Vec::new());
            let mut dfs = SDfsContext::new(Vec::new());

            bfs.feed_location('s', 0..1).unwrap();
            dfs.feed_location('s', 0..1).unwrap();
            dfs.debug_check();

            assert_eq!(dfs.accept().unwrap(), bfs.accept().unwrap());
        }
    }

    mod lazy_multi_candidate_panic_recovery {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %location std::ops::Range<usize>;
            %userdata Vec<&'static str>;
            %start S;

            // Fork on 'b' into A vs B.
            // On unexpected '!' at pos 2, BOTH A and B hit NoAction and enter panic mode:
            // - A recovers with `error ';'` then expects 'x'
            // - B recovers with `error ';'` then expects 'y'
            // Feeding '!' (absorbed), ';', then 'y' fails A and lazily backtracks to B's PanicRecovery!
            S(&'static str)
                : A 'b' error ';' 'x' {
                    data.push("A_recovered");
                    "A"
                }
                | B 'b' error ';' 'y' {
                    data.push("B_recovered");
                    "B"
                }
                ;

            A(()): 'a' { data.push("A"); };
            B(()): 'a' { data.push("B"); };
        }

        #[test]
        fn lazy_panic_recovery_backtracks_to_second_recovery_candidate_matching_bfs() {
            let mut bfs = SBfsContext::new(Vec::new());
            let mut dfs = SDfsContext::new(Vec::new());

            let tokens = [
                ('a', 0..1),
                ('b', 1..2),
                ('!', 2..3),
                (';', 3..4),
                ('y', 4..5),
            ];
            for (ch, loc) in tokens {
                bfs.feed_location(ch, loc.clone()).unwrap();
                dfs.feed_location(ch, loc).unwrap();
                dfs.debug_check();
            }

            let dfs_res = dfs.accept().unwrap();
            let bfs_res = bfs.accept().unwrap();
            assert_eq!(dfs_res, ("B", vec!["B", "B_recovered"]));
            assert_eq!(dfs_res, bfs_res);
        }
    }

    mod no_panic_when_semantic_error_occurred {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %error &'static str;
            %start S;

            S(&'static str)
                : 'a' Bad 'x' { "ok" }
                | error 'x' { "recovered" }
                ;

            Bad(()): "" {
                if true {
                    return Err("semantic_err");
                }
            };
        }

        #[test]
        fn semantic_failure_does_not_trigger_panic_mode_matching_bfs() {
            let mut bfs = SBfsContext::with_default_userdata();
            let mut dfs = SDfsContext::with_default_userdata();

            bfs.feed('a').unwrap();
            dfs.feed('a').unwrap();

            // 'x' is grammatically feedable (via Bad), so ReduceAction failure must NOT trigger panic mode.
            let bfs_err = bfs.feed('x').unwrap_err();
            let dfs_err = dfs.feed('x').unwrap_err();
            assert!(
                bfs_err
                    .branch_errors
                    .iter()
                    .any(|e| e.reduce_action_error() == Some(&"semantic_err"))
            );
            assert!(
                dfs_err
                    .branch_errors
                    .iter()
                    .any(|e| e.reduce_action_error() == Some(&"semantic_err"))
            );
            assert!(dfs.is_empty());
        }
    }
}

mod queries_can_feed_and_expected_token {
    use super::*;

    lr1! {
        %glr;
        %nooptim;
        %tokentype char;
        %userdata usize;
        %start S;

        S(&'static str)
            : A 'b' 'x' { "A" }
            | B 'b' 'y' { "B" }
            | C 'b' { "C" }
            ;

        A(()): 'a' { *data += 1; };
        B(()): 'a' { *data += 10; };
        C(()): 'a' { *data += 100; };
    }

    #[test]
    fn can_feed_can_accept_and_expected_token_cover_unvisited_checkpoints_without_side_effects() {
        let mut bfs = SBfsContext::new(0);
        let mut dfs = SDfsContext::new(0);

        for ch in ['a', 'b'] {
            bfs.feed(ch).unwrap();
            dfs.feed(ch).unwrap();
        }

        let userdata_before = *dfs.userdata();

        // Active branch alone only expects one of {'x', 'y', EOF}, but checkpoints cover all 3!
        for ch in ['a', 'b', 'x', 'y', 'z'] {
            assert_eq!(
                dfs.can_feed(&ch),
                bfs.can_feed(&ch),
                "can_feed mismatch for {:?}",
                ch
            );
        }
        assert!(dfs.can_feed(&'x'));
        assert!(dfs.can_feed(&'y'));
        assert!(!dfs.can_feed(&'z'));
        assert_eq!(dfs.can_accept(), bfs.can_accept());
        assert!(dfs.can_accept());
        assert_eq!(dfs.expected_token(), bfs.expected_token());

        // Pure-CFG queries must NOT mutate active userdata or execute reduce actions.
        assert_eq!(*dfs.userdata(), userdata_before);

        // Consumed context returns false / empty.
        let _ = dfs.accept().unwrap();
        assert!(!dfs.can_feed(&'x'));
        assert!(!dfs.can_accept());
        assert!(!dfs.can_panic());
        assert!(dfs.expected_token().0.is_empty());
    }
}

#[cfg(feature = "tree")]
mod tree_feature_tests {
    use super::*;

    lr1! {
        %glr;
        %nooptim;
        %tokentype char;
        %start S;

        S(&'static str)
            : A 'b' 'x' { "A" }
            | B 'b' 'y' { "B" }
            ;

        A(()): 'a' {};
        B(()): 'a' {};
    }

    #[test]
    fn to_tree_list_tracks_active_branch_across_backtrack() {
        let mut dfs = SDfsContext::with_default_userdata();
        dfs.feed('a').unwrap();
        dfs.feed('b').unwrap();
        let before = format!("{:?}", dfs.to_tree_list());
        assert!(!before.is_empty());

        dfs.feed('y').unwrap();
        dfs.debug_check();
        let after = format!("{:?}", dfs.to_tree_list());
        assert!(after.contains("B"), "expected B in tree list: {}", after);
        assert_eq!(dfs.accept().unwrap().0, "B");
    }
}

mod nested_checkpoints_and_shift_allowed_or {
    use super::*;

    mod nested_four_way {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %userdata Vec<&'static str>;
            %start S;

            // 1st fork on 'b' (P1 vs P2), 2nd fork on 'd' (Q1 vs Q2), disambiguated at end by '1'..'4'.
            S(&'static str)
                : P1 'b' Q1 'd' '1' { "P1_Q1" }
                | P1 'b' Q2 'd' '2' { "P1_Q2" }
                | P2 'b' Q1 'd' '3' { "P2_Q1" }
                | P2 'b' Q2 'd' '4' { "P2_Q2" }
                ;

            P1(()): 'a' { data.push("P1"); };
            P2(()): 'a' { data.push("P2"); };
            Q1(()): 'c' { data.push("Q1"); };
            Q2(()): 'c' { data.push("Q2"); };
        }

        #[test]
        fn nested_checkpoints_backtrack_cleanly_to_every_combination() {
            for (end, expected_val, expected_ud) in [
                ('1', "P1_Q1", vec!["P1", "Q1"]),
                ('2', "P1_Q2", vec!["P1", "Q2"]),
                ('3', "P2_Q1", vec!["P2", "Q1"]),
                ('4', "P2_Q2", vec!["P2", "Q2"]),
            ] {
                let mut dfs = SDfsContext::new(Vec::new());
                for ch in ['a', 'b', 'c', 'd', end] {
                    dfs.feed(ch).unwrap();
                    dfs.debug_check();
                }
                let (val, ud) = dfs.accept().unwrap();
                assert_eq!(val, expected_val);
                assert_eq!(ud, expected_ud);
            }
        }
    }

    mod multi_reduce_partial_shift_suppress {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %userdata Vec<&'static str>;
            %error &'static str;
            %start S;

            // At lookahead 'b' after 'a':
            // - Reduce R1: suppresses shift (`*shift = false`) and returns Err
            // - Reduce R2: leaves `*shift` as true, returns Err
            // - Shift 'b': must STILL be allowed because `shift_allowed |= pass` from R2!
            S(&'static str)
                : R1 'b' 'x' { "R1" }
                | R2 'b' 'y' { "R2" }
                | 'a' 'b' 'z' { "SHIFT" }
                ;

            R1(()): 'a' {
                *shift = false;
                data.push("R1");
                if true {
                    return Err("r1_err");
                }
            };
            R2(()): 'a' {
                data.push("R2");
                if true {
                    return Err("r2_err");
                }
            };
        }

        #[test]
        fn shift_remains_allowed_when_any_sibling_reduction_allows_shift_matching_bfs() {
            let mut bfs = SBfsContext::new(Vec::new());
            let mut dfs = SDfsContext::new(Vec::new());

            for ch in ['a', 'b', 'z'] {
                bfs.feed(ch).unwrap();
                dfs.feed(ch).unwrap();
                dfs.debug_check();
            }
            assert_eq!(dfs.accept().unwrap(), ("SHIFT", vec![]));
            assert_eq!(bfs.accept().unwrap(), ("SHIFT", vec![]));
        }
    }

    mod can_panic_via_checkpoint {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %start S;

            // Fork on 'b': A has no error rule after 'b', while B has `error ';'`.
            // Regardless of which branch is active, can_panic() must return true (matching BFS).
            S(&'static str)
                : A 'b' 'x' { "A" }
                | B 'b' error ';' { "B_err" }
                ;

            A(()): 'a' {};
            B(()): 'a' {};
        }

        #[test]
        fn can_panic_checks_unvisited_checkpoints_matching_bfs() {
            let mut bfs = SBfsContext::with_default_userdata();
            let mut dfs = SDfsContext::with_default_userdata();

            for ch in ['a', 'b'] {
                bfs.feed(ch).unwrap();
                dfs.feed(ch).unwrap();
                dfs.debug_check();
            }
            assert!(bfs.can_panic());
            assert_eq!(dfs.can_panic(), bfs.can_panic());
        }
    }
}

mod multiple_start_symbols_and_traits {
    use super::*;

    lr1! {
        %glr;
        %tokentype char;
        %start First;
        %start Second;

        First(&'static str): 'a' { "first" };
        Second(&'static str): 'b' { "second" };
    }

    #[test]
    fn emits_dfs_context_for_every_start_symbol_with_debug_and_clone() {
        assert_eq!(
            std::any::TypeId::of::<FirstContext>(),
            std::any::TypeId::of::<FirstDfsContext>()
        );
        assert_eq!(
            std::any::TypeId::of::<SecondContext>(),
            std::any::TypeId::of::<SecondDfsContext>()
        );

        let mut bfs1 = FirstBfsContext::with_default_userdata();
        bfs1.feed('a').unwrap();
        assert_eq!(bfs1.accept().unwrap().0, "first");

        let mut bfs2 = SecondBfsContext::with_default_userdata();
        bfs2.feed('b').unwrap();
        assert_eq!(bfs2.accept().unwrap().0, "second");

        let mut c1: FirstDfsContext = FirstContext::with_default_userdata();
        let mut c1_clone = c1.clone();
        c1.feed('a').unwrap();
        let dbg_active = format!("{:?}", c1);
        assert!(dbg_active.contains("DfsContext"));
        assert_eq!(c1.accept().unwrap().0, "first");
        let dbg_consumed = format!("{:?}", c1);
        assert!(dbg_consumed.contains("consumed"));

        c1_clone.feed('a').unwrap();
        assert_eq!(c1_clone.accept().unwrap().0, "first");

        let mut c2: SecondDfsContext = SecondContext::with_default_userdata();
        c2.feed('b').unwrap();
        assert_eq!(c2.accept().unwrap().0, "second");
    }
}

mod greedy_and_lazy_quantifiers {
    use super::*;

    mod star_comment {
        use super::*;

        lr1! {
            %glr;
            %tokentype char;
            %start LazyComment;
            %start GreedyComment;

            LazyComment((String, String))
                : "/*" body=.*? "*/" tail=.* {
                    (body.into_iter().collect(), tail.into_iter().collect())
                };
            GreedyComment((String, String))
                : "/*" body=.* "*/" tail=.* {
                    (body.into_iter().collect(), tail.into_iter().collect())
                };
        }

        #[test]
        fn star_lazy_vs_greedy_and_bfs_equivalence() {
            let input = "/* a * b */ c /* d */";

            let mut lazy_dfs = LazyCommentContext::with_default_userdata();
            let mut greedy_dfs = GreedyCommentContext::with_default_userdata();
            let mut lazy_bfs = LazyCommentBfsContext::with_default_userdata();
            let mut greedy_bfs = GreedyCommentBfsContext::with_default_userdata();

            for ch in input.chars() {
                lazy_dfs.feed(ch).unwrap();
                greedy_dfs.feed(ch).unwrap();
                lazy_bfs.feed(ch).unwrap();
                greedy_bfs.feed(ch).unwrap();
                lazy_dfs.debug_check();
                greedy_dfs.debug_check();
            }

            assert_eq!(
                lazy_dfs.accept().unwrap().0,
                (" a * b ".to_string(), " c /* d */".to_string())
            );
            assert_eq!(
                greedy_dfs.accept().unwrap().0,
                (" a * b */ c /* d ".to_string(), "".to_string())
            );

            // BFS still yields the exact same full parse set for both lazy and greedy.
            let mut lazy_all: Vec<_> = lazy_bfs.accept_all().unwrap().map(|(v, _)| v).collect();
            let mut greedy_all: Vec<_> = greedy_bfs.accept_all().unwrap().map(|(v, _)| v).collect();
            lazy_all.sort();
            greedy_all.sort();
            assert_eq!(lazy_all, greedy_all);
            assert_eq!(lazy_all.len(), 2);
        }
    }

    mod plus_edge_cases {
        use super::*;

        lr1! {
            %glr;
            %tokentype char;
            %start LazyCommentEnd;
            %start GreedyCommentEnd;
            %start LazySplit;
            %start GreedySplit;
            %start LazyValueless;
            %start GreedyValueless;

            End: '*' '/';

            // Multi-token suffix hidden behind a non-terminal (`End`)
            LazyCommentEnd((String, String))
                : "/*" body=.+? End tail=.* {
                    (body.into_iter().collect(), tail.into_iter().collect())
                };
            GreedyCommentEnd((String, String))
                : "/*" body=.+ End tail=.* {
                    (body.into_iter().collect(), tail.into_iter().collect())
                };

            // Consecutive quantifiers on the same terminal
            LazySplit((usize, usize))
                : first='a'+? second='a'+ { (first.len(), second.len()) };
            GreedySplit((usize, usize))
                : first='a'+ second='a'+ { (first.len(), second.len()) };

            // Valueless (`!`) repetitions
            LazyValueless(usize)
                : 'a'!+? rest='a'+ { rest.len() };
            GreedyValueless(usize)
                : 'a'!+ rest='a'+ { rest.len() };
        }

        #[test]
        fn plus_lazy_vs_greedy_across_suffix_and_consecutive_quantifiers() {
            let input = "/* a * b */ c /* d */";
            let mut lazy_end = LazyCommentEndDfsContext::with_default_userdata();
            let mut greedy_end = GreedyCommentEndDfsContext::with_default_userdata();
            for ch in input.chars() {
                lazy_end.feed(ch).unwrap();
                greedy_end.feed(ch).unwrap();
            }
            assert_eq!(
                lazy_end.accept().unwrap().0,
                (" a * b ".to_string(), " c /* d */".to_string())
            );
            assert_eq!(
                greedy_end.accept().unwrap().0,
                (" a * b */ c /* d ".to_string(), "".to_string())
            );

            let mut lazy_split = LazySplitDfsContext::with_default_userdata();
            let mut greedy_split = GreedySplitDfsContext::with_default_userdata();
            let mut lazy_val = LazyValuelessDfsContext::with_default_userdata();
            let mut greedy_val = GreedyValuelessDfsContext::with_default_userdata();
            for ch in "aaaa".chars() {
                lazy_split.feed(ch).unwrap();
                greedy_split.feed(ch).unwrap();
                lazy_val.feed(ch).unwrap();
                greedy_val.feed(ch).unwrap();
            }
            assert_eq!(lazy_split.accept().unwrap().0, (1, 3));
            assert_eq!(greedy_split.accept().unwrap().0, (3, 1));
            assert_eq!(lazy_val.accept().unwrap().0, 3);
            assert_eq!(greedy_val.accept().unwrap().0, 1);
        }
    }

    mod question_and_sep {
        use super::*;

        lr1! {
            %glr;
            %tokentype char;
            %start LazyOpt;
            %start GreedyOpt;
            %start LazyOptBacktrack;
            %start LazySep;
            %start GreedySep;
            %start LazySepStar;
            %start GreedySepStar;

            LazyOpt((Option<char>, usize))
                : opt='a'?? rest='a'* { (opt, rest.len()) };
            GreedyOpt((Option<char>, usize))
                : opt='a'? rest='a'* { (opt, rest.len()) };

            // Must backtrack from None to Some('a') when followed by 'b'
            LazyOptBacktrack(Option<char>)
                : opt='a'?? 'b' { opt };

            LazySep((usize, usize))
                : first=$sep('a', ',', +?) ',' second=$sep('a', ',', +) {
                    (first.len(), second.len())
                };
            GreedySep((usize, usize))
                : first=$sep('a', ',', +) ',' second=$sep('a', ',', +) {
                    (first.len(), second.len())
                };

            LazySepStar((usize, usize))
                : first=$sep('a', ',', *?) second=$sep('a', ',', *) {
                    (first.len(), second.len())
                };
            GreedySepStar((usize, usize))
                : first=$sep('a', ',', *) second=$sep('a', ',', *) {
                    (first.len(), second.len())
                };
        }

        #[test]
        fn question_and_sep_lazy_vs_greedy() {
            let mut lazy_opt = LazyOptDfsContext::with_default_userdata();
            let mut greedy_opt = GreedyOptDfsContext::with_default_userdata();
            for ch in "aa".chars() {
                lazy_opt.feed(ch).unwrap();
                greedy_opt.feed(ch).unwrap();
            }
            assert_eq!(lazy_opt.accept().unwrap().0, (None, 2));
            assert_eq!(greedy_opt.accept().unwrap().0, (Some('a'), 1));

            let mut opt_bt = LazyOptBacktrackDfsContext::with_default_userdata();
            for ch in "ab".chars() {
                opt_bt.feed(ch).unwrap();
            }
            assert_eq!(opt_bt.accept().unwrap().0, Some('a'));

            let mut lazy_sep = LazySepDfsContext::with_default_userdata();
            let mut greedy_sep = GreedySepDfsContext::with_default_userdata();
            for ch in "a,a,a,a".chars() {
                lazy_sep.feed(ch).unwrap();
                greedy_sep.feed(ch).unwrap();
            }
            assert_eq!(lazy_sep.accept().unwrap().0, (1, 3));
            assert_eq!(greedy_sep.accept().unwrap().0, (3, 1));

            let mut lazy_sep_star = LazySepStarDfsContext::with_default_userdata();
            let mut greedy_sep_star = GreedySepStarDfsContext::with_default_userdata();
            for ch in "a,a".chars() {
                lazy_sep_star.feed(ch).unwrap();
                greedy_sep_star.feed(ch).unwrap();
            }
            assert_eq!(lazy_sep_star.accept().unwrap().0, (0, 2));
            assert_eq!(greedy_sep_star.accept().unwrap().0, (2, 0));
        }
    }

    mod deterministic_compatibility {
        use super::*;

        lr1! {
            %allow lazy_quantifier_without_glr;
            %tokentype char;
            %start Det;

            Det((Vec<char>, Vec<char>, Option<char>, Vec<char>, Option<Vec<char>>))
                : a='a'*? ';' b='b'+? ';' c='c'?? ';' d=$sep('d', ',', +?) ';' e=('e'+)? {
                    (a, b, c, d, e)
                };
        }

        #[test]
        fn deterministic_parser_accepts_lazy_quantifiers_and_parenthesized_optional_star() {
            let mut ctx = DetContext::with_default_userdata();
            for ch in "aa;bb;c;d,d;ee".chars() {
                ctx.feed(ch).unwrap();
            }
            let (res, _) = ctx.accept().unwrap();
            assert_eq!(
                res,
                (
                    vec!['a', 'a'],
                    vec!['b', 'b'],
                    Some('c'),
                    vec!['d', 'd'],
                    Some(vec!['e', 'e']),
                )
            );
        }
    }

    mod adversarial_shift_first_scenarios {
        use super::*;

        // 1. Same LR state, opposite ShiftReduceOrder on different lookahead terminals ('a' vs 'b'),
        //    plus shared `PlusInner` across valued `'a'+` and unused-value `'a'+?`, plus `'a'*?!`.
        mod per_terminal_and_shared_inner {
            use super::*;

            lr1! {
                %glr;
                %tokentype char;
                %start MixedState;
                %start SharedInner;
                %start ExclLazy;

                // After ['a' 'b']+, lookahead 'a' comes from greedy `+` (ShiftFirst),
                // while lookahead 'b' comes from lazy `+?` (ReduceFirst) in the same state.
                MixedState((&'static str, usize, usize))
                    : head=['a' 'b']+ 'a' tail=['a' 'b']* { ("greedy", head.len(), tail.len()) }
                    | head=['a' 'b']+? 'b' tail=['a' 'b']* { ("lazy", head.len(), tail.len()) }
                    ;

                // Valued `'a'+` and unused-value `'a'+?` share the same `PlusInner` core.
                SharedInner(usize)
                    : xs='a'+ 'x' { xs.len() }
                    | 'a'+? tail='a'+ 'y' { tail.len() }
                    ;

                // Exclamation over lazy quantifier (`'a'*?!`) propagates lazy order to valueless right-recursion.
                ExclLazy(usize)
                    : 'a'*?! tail='a'* { tail.len() }
                    ;
            }

            #[test]
            fn per_terminal_order_shared_inner_and_exclamation_lazy() {
                // "aaaa": lookahead 'a' is ShiftFirst -> greedy consumes "aaa" + 'a' + "" -> ("greedy", 3, 0)
                let mut m1 = MixedStateDfsContext::with_default_userdata();
                for ch in "aaaa".chars() {
                    m1.feed(ch).unwrap();
                }
                assert_eq!(m1.accept().unwrap().0, ("greedy", 3, 0));

                // "aaba": on index 1 ('a'), ShiftFirst shifts 'a' into head ("aa");
                // on index 2 ('b'), ReduceFirst immediately reduces head ("aa", len 2), shifts 'b', tail="a" (len 1).
                let mut m2 = MixedStateDfsContext::with_default_userdata();
                for ch in "aaba".chars() {
                    m2.feed(ch).unwrap();
                }
                assert_eq!(m2.accept().unwrap().0, ("lazy", 2, 1));

                let mut s1 = SharedInnerDfsContext::with_default_userdata();
                for ch in "aaax".chars() {
                    s1.feed(ch).unwrap();
                }
                assert_eq!(s1.accept().unwrap().0, 3);

                let mut s2 = SharedInnerDfsContext::with_default_userdata();
                for ch in "aaaay".chars() {
                    s2.feed(ch).unwrap();
                }
                assert_eq!(s2.accept().unwrap().0, 3);

                let mut e1 = ExclLazyDfsContext::with_default_userdata();
                for ch in "aaa".chars() {
                    e1.feed(ch).unwrap();
                }
                // Lazy `'a'*?!` stops at 0 'a's first, leaving all 3 'a's to `tail`.
                assert_eq!(e1.accept().unwrap().0, 3);
            }
        }

        // 2. ShiftFirst + ReduceError during backtrack + discard_branch + queries before/after replay.
        mod shift_first_with_reduce_error_and_queries {
            use super::*;

            lr1! {
                %glr;
                %nooptim;
                %tokentype char;
                %userdata Vec<&'static str>;
                %error &'static str;
                %start S;

                // Greedy `'a'+` shifts greedily, then fails semantic check on `head > 2` when reducing `Head`,
                // forcing DFS to backtrack across buffered tokens to shorter splits during replay.
                S((usize, usize))
                    : head=Head tail=Tail {
                        data.push("ok");
                        (head, tail)
                    };

                Head(usize): xs='a'+ {
                    if xs.len() > 2 {
                        data.push("head_too_long");
                        return Err("head_too_long");
                    }
                    xs.len()
                };

                Tail(usize): xs='a'+ { xs.len() };
            }

            #[test]
            fn shift_first_backtracks_on_reduce_error_and_preserves_queries() {
                let mut dfs = SDfsContext::new(Vec::new());
                let mut bfs = SBfsContext::new(Vec::new());

                for ch in "aaaa".chars() {
                    dfs.feed(ch).unwrap();
                    bfs.feed(ch).unwrap();
                    dfs.debug_check();
                    assert_eq!(dfs.can_feed(&'a'), bfs.can_feed(&'a'));
                    assert_eq!(dfs.can_feed(&'z'), bfs.can_feed(&'z'));
                    assert_eq!(dfs.can_accept(), bfs.can_accept());
                    assert_eq!(dfs.expected_token(), bfs.expected_token());
                }

                // Active branch shifted all 4 'a's into `'a'+`; on accept() it backtracks past
                // (3, 1) (which fails Head with Err("head_too_long")) and succeeds on (2, 2).
                let (first, log) = dfs.clone().accept().unwrap();
                assert_eq!(first, (2, 2));
                assert_eq!(log, vec!["ok"]);

                // Discard the 4-'a' active branch: replay hits Err("head_too_long") on (3, 1) and
                // automatically advances to (2, 2), then the next discard_branch() advances to (1, 3).
                dfs.discard_branch().unwrap();
                assert_eq!(dfs.clone().accept().unwrap().0, (2, 2));
                dfs.discard_branch().unwrap();
                assert_eq!(dfs.clone().accept().unwrap().0, (1, 3));
                dfs.discard_branch().unwrap();
                assert!(dfs.is_empty());
            }
        }

        // 3. ShiftFirst + panic-mode `error` recovery and `can_panic()` parity with BFS.
        mod shift_first_with_panic_recovery {
            use super::*;

            lr1! {
                %glr;
                %tokentype char;
                %start S;

                S(usize)
                    : xs='a'+ 'b' ';' { xs.len() }
                    | xs='a'+ error ';' { xs.len() }
                    ;
            }

            #[test]
            fn shift_first_panic_recovery_and_can_panic_match_bfs() {
                let mut dfs = SDfsContext::with_default_userdata();
                let mut bfs = SBfsContext::with_default_userdata();

                // Feed "aaa" (greedy shifts all 'a's), then invalid 'x' triggers panic recovery
                // across the live ShiftFirst checkpoints, absorbing 'x' until ';'.
                for ch in ['a', 'a', 'a'] {
                    dfs.feed(ch).unwrap();
                    bfs.feed(ch).unwrap();
                    assert_eq!(dfs.can_panic(), bfs.can_panic());
                    assert!(dfs.can_panic());
                }

                dfs.feed('x').unwrap();
                bfs.feed('x').unwrap();
                dfs.feed(';').unwrap();
                bfs.feed(';').unwrap();

                let dfs_res = dfs.accept().unwrap().0;
                let bfs_all: Vec<_> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
                assert!(bfs_all.contains(&dfs_res));
                assert_eq!(dfs_res, 3);
            }
        }

        // 4. Tree flattening for GLR `P+` / `P+?` (`NonTerminalType::Plus`).
        #[cfg(feature = "tree")]
        mod tree_flattening_plus_wrapper {
            use super::*;

            lr1! {
                %glr;
                %tokentype char;
                %start S;

                S(usize): xs='a'+? tail='a'+ { xs.len() + tail.len() };
            }

            #[test]
            fn glr_plus_wrapper_flattens_tree_cleanly() {
                let mut dfs = SDfsContext::with_default_userdata();
                for ch in "aaa".chars() {
                    dfs.feed(ch).unwrap();
                }
                let rendered = format!("{}", dfs.to_tree_list());
                assert!(rendered.contains("'a'+?"), "unexpected tree:\n{rendered}");
                assert!(
                    !rendered.contains("PlusInner"),
                    "internal PlusInner should be flattened in tree output:\n{rendered}"
                );
            }
        }
    }
}
