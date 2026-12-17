use std::sync::atomic::{AtomicUsize, Ordering};

use rusty_lr::{Location, lr1};

mod ambiguous_and_dprec {
    use super::*;

    lr1! {
        %glr;
        %allow shift_reduce_conflict_glr('a');
        %tokentype char;
        %start S;

        S(String)
            : S S { format!("({}{})", $1, $2) }
            | 'a' { "a".to_string() }
            ;
    }

    mod dprec_grammar {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %tokentype char;
            %start S;

            S(i32)
                : 'x' %dprec 1 { 1 }
                | 'x' %dprec 2 { 2 }
                ;
        }
    }

    #[test]
    fn ambiguous_trees_state_stacks_errors_and_dprec() {
        let init = SBfsContext::with_default_userdata();
        let counts: Vec<_> = init.state_stacks().map(|s| s.count()).collect();
        assert_eq!(counts, [1]);

        let mut ambig = SBfsContext::with_default_userdata();
        for ch in "aaa".chars() {
            ambig.feed(ch).unwrap();
        }
        let mut results: Vec<_> = ambig.accept_all().unwrap().map(|(v, _)| v).collect();
        results.sort();
        assert_eq!(results, ["((aa)a)", "(a(aa))"]);

        let mut die = SContext::with_default_userdata();
        assert!(die.feed('b').is_err());

        let mut bfs = dprec_grammar::SBfsContext::with_default_userdata();
        bfs.feed('x').unwrap();
        assert_eq!(bfs.accept().unwrap(), (2, ()));

        let mut dfs = dprec_grammar::SContext::with_default_userdata();
        dfs.feed('x').unwrap();
        dfs.debug_check();
        assert_eq!(dfs.accept().unwrap(), (2, ()));
    }
}

mod userdata_and_issue_89 {
    mod userdata_branches {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %allow reduce_reduce_conflict_glr($);
            %tokentype char;
            %userdata Vec<&'static str>;
            %start S;

            S(i32): A;
            A(i32)
                : 'a' { data.push("left"); 1 }
                | 'a' { data.push("right"); 2 }
                ;
        }
    }

    /// Regression test for <https://github.com/ehwan/RustyLR/issues/89>:
    /// GLR parser panicked on `(A B)?` when shift and empty-reduce were both active.
    mod issue_89_optional_empty_branch {
        use rusty_lr::lr1;

        #[derive(Debug, Clone, PartialEq, Eq)]
        pub enum Token {
            Amp,
            SelfKw,
            Bool,
            Ident,
            Colon,
        }

        #[derive(Debug, Clone, PartialEq, Eq)]
        pub enum Param {
            RefSelf,
            RefBool,
        }

        lr1! {
            %glr;
            %tokentype Token;
            %start Param;

            %token amp     Token::Amp;
            %token self_kw Token::SelfKw;
            %token bool_kw Token::Bool;
            %token ident   Token::Ident;
            %token colon   Token::Colon;

            Param(Param)
                : amp self_kw { Param::RefSelf }
                | (ident colon)? amp bool_kw { Param::RefBool }
                ;
        }
    }

    #[test]
    fn userdata_cloning_and_issue_89_optional_empty_branch() {
        let mut ud_ctx = userdata_branches::SBfsContext::new(Vec::new());
        ud_ctx.feed('a').unwrap();
        let mut results: Vec<_> = ud_ctx.accept_all().unwrap().collect();
        results.sort_by_key(|(v, _)| *v);
        assert_eq!(results, [(1, vec!["left"]), (2, vec!["right"])]);

        use issue_89_optional_empty_branch::*;
        let cases: &[(&[Token], Param)] = &[
            (&[Token::Amp, Token::SelfKw], Param::RefSelf),
            (&[Token::Amp, Token::Bool], Param::RefBool),
            (
                &[Token::Ident, Token::Colon, Token::Amp, Token::Bool],
                Param::RefBool,
            ),
        ];
        for (tokens, expected) in cases {
            let mut bfs = ParamBfsContext::with_default_userdata();
            let mut dfs = ParamContext::with_default_userdata();
            for tok in *tokens {
                bfs.feed(tok.clone()).unwrap();
                dfs.feed(tok.clone()).unwrap();
                dfs.debug_check();
            }
            let bfs_res: Vec<_> = bfs.accept_all().unwrap().collect();
            assert_eq!(bfs_res, vec![(expected.clone(), ())]);
            assert_eq!(dfs.accept().unwrap(), (expected.clone(), ()));
        }
    }
}

mod can_feed_probes {
    use super::*;

    lr1! {
        %glr;
        %nooptim;
        %tokentype char;
        %start S;

        S(&'static str): A 'x' { "x" } | B 'y' { "y" } | Empty { "empty" };
        A(()): Empty { () };
        B(()): Empty { () };
        Empty(()): "" { () };
    }

    #[test]
    fn repeated_probes_preserve_branches_and_reuse_reduce_chain_planning() {
        for terminal in [None, Some('x'), Some('y')] {
            let mut ctx = SBfsContext::with_default_userdata();
            let stacks: Vec<Vec<_>> = ctx.state_stacks().map(|s| s.collect()).collect();
            for _ in 0..8 {
                assert!(ctx.can_accept());
                assert!(ctx.can_feed(&'x'));
                assert!(ctx.can_feed(&'y'));
                assert!(!ctx.can_feed(&'z'));
                let cur: Vec<Vec<_>> = ctx.state_stacks().map(|s| s.collect()).collect();
                assert_eq!(cur, stacks);
                ctx.debug_check();
            }
            if let Some(ch) = terminal {
                ctx.feed(ch).unwrap();
                ctx.debug_check();
                assert!(ctx.can_accept());
                assert!(!ctx.can_feed(&'x'));
                assert!(!ctx.can_feed(&'y'));
            }
            let expected = match terminal {
                Some('x') => "x",
                Some('y') => "y",
                None => "empty",
                _ => unreachable!(),
            };
            assert_eq!(ctx.accept().unwrap(), (expected, ()));
            assert!(!ctx.can_accept());
            assert!(!ctx.can_feed(&'x'));
        }

        let mut dfs = SContext::with_default_userdata();
        assert!(dfs.can_feed(&'x'));
        assert!(dfs.can_feed(&'y'));
        assert!(!dfs.can_feed(&'z'));
        assert!(dfs.can_accept());
        dfs.feed('y').unwrap();
        dfs.debug_check();
        assert_eq!(dfs.accept().unwrap(), ("y", ()));
    }
}

mod error_lifecycle_and_cleanup {
    mod recovery_sync_chain {
        use rusty_lr::lr1;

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
    }

    mod accept_and_noaction {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %tokentype char;
            %start S;
            S(char): 'x' { 'x' };
        }
    }

    mod semantic_error_no_recovery {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %userdata Vec<&'static str>;
            %error &'static str;
            %start Item;

            Item(char)
                : Rejected 'y' { Rejected }
                | error 'y' { data.push("recovered"); '?' }
                ;
            Rejected(char): 'x' {
                data.push("rejected branch");
                if true { return Err("rejected token"); }
                'x'
            };
        }
    }

    mod partial_errors {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %allow shift_reduce_conflict_glr('y');
            %nooptim;
            %tokentype char;
            %error &'static str;
            %start S;

            S(&'static str): A 'y' { "reduce path" } | 'x' 'y' { "shift path" };
            A(char): 'x' {
                if true { return Err("bad reduce path"); }
                'x'
            };
        }
    }

    mod multi_branch_reduce_errors {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %allow reduce_reduce_conflict_glr('y');
            %nooptim;
            %tokentype char;
            %error &'static str;
            %start S;

            S(&'static str): A 'y' { "a" } | B 'y' { "b" };
            A(char): 'x' { if true { return Err("bad a"); } 'a' };
            B(char): 'x' { if true { return Err("bad b"); } 'b' };
        }
    }

    mod mixed_failure_reuse {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %error &'static str;
            %start S;

            S(&'static str): A 'q' { "a" } | A_eof { "a_eof" } | B 'r' { "b" };
            A(()): X 'p' { if true { return Err("bad reduce"); } () };
            A_eof(()): X 'p' 'z' { () };
            B(()): Y 'p' { () };
            X(()): 'x' { () };
            Y(()): 'x' { () };
        }
    }

    mod mixed_accept_reuse {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %error &'static str;
            %start S;

            S(&'static str): A { "a" } | B 'r' { "b" };
            A(()): X 'p' { if true { return Err("bad reduce"); } () };
            B(()): Y 'p' { () };
            X(()): 'x' { () };
            Y(()): 'x' { () };
        }
    }

    mod recovery_partial_errors {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %allow reduce_reduce_conflict_glr(error);
            %nooptim;
            %tokentype char;
            %error &'static str;
            %start S;

            S(&'static str): Good error 's' { "recovered" } | Bad error 's' { "bad" };
            Good(()): "" { () };
            Bad(()): "" { if true { return Err("bad recovery branch"); } () };
        }
    }

    mod failed_sibling_cleanup {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %allow reduce_reduce_conflict_glr('x');
            %nooptim;
            %tokentype char;
            %error &'static str;
            %start S;

            S(&'static str): Good GoodTail { "good" } | Bad BadTail { "bad" };
            Good(()): "" { () };
            GoodTail(()): 'x' { () };
            Bad(()): "" { () };
            BadTail(()): BadReduce 'x' { () };
            BadReduce(()): "" { if true { return Err("bad nested branch"); } () };
        }
    }

    mod no_action_sibling_cleanup {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %start S;

            S(&'static str): A 'q' { "a" } | B 'r' { "b" };
            A(()): X 'p' { () };
            B(()): Y 'p' { () };
            X(()): 'x' { () };
            Y(()): 'x' { () };
        }
    }

    mod panic_popped_cleanup {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %start S;

            S(&'static str): 'a' error 's' { "recovered" } | 'a' 'b' 'c' { "abc" };
        }
    }

    #[test]
    fn glr_error_lifecycle_no_action_reuse_and_reduce_consumption() {
        // Recovery feeds sync token through reduce chain
        let mut rec_bfs = recovery_sync_chain::SBfsContext::new(Vec::new());
        rec_bfs.feed_location('s', 0..1).unwrap();
        let (val, spans) = rec_bfs.accept().unwrap();
        assert_eq!(val, "recovered");
        assert_eq!(spans, [0..0]);
        let mut rec_dfs = recovery_sync_chain::SContext::new(Vec::new());
        rec_dfs.feed_location('s', 0..1).unwrap();
        rec_dfs.debug_check();
        assert_eq!(rec_dfs.accept().unwrap(), (val, spans));

        // accept() success consumes; feed()/accept() NoAction is reusable
        let mut ok = accept_and_noaction::SContext::with_default_userdata();
        ok.feed('x').unwrap();
        assert_eq!(ok.accept().unwrap(), ('x', ()));
        assert!(ok.feed('x').unwrap_err().is_consumed_context());
        assert!(!ok.can_accept());

        let mut reuse_feed = accept_and_noaction::SContext::with_default_userdata();
        let err = reuse_feed.feed('y').unwrap_err();
        assert_eq!(err.branch_errors.len(), 1);
        assert!(err.branch_errors[0].reduce_action_error().is_none());
        assert!(!err.is_consumed_context());
        reuse_feed.feed('x').unwrap();
        assert_eq!(reuse_feed.accept().unwrap(), ('x', ()));

        let mut reuse_acc = accept_and_noaction::SContext::with_default_userdata();
        let err = reuse_acc.accept().unwrap_err();
        assert!(!err.is_consumed_context());
        assert!(!reuse_acc.can_accept());
        reuse_acc.feed('x').unwrap();
        assert_eq!(reuse_acc.accept().unwrap(), ('x', ()));

        // ReduceAction error does not enter panic-mode recovery
        let mut sem = semantic_error_no_recovery::ItemContext::new(Vec::new());
        sem.feed('x').unwrap();
        let err = sem.feed('y').unwrap_err();
        assert_eq!(err.branch_errors.len(), 1);
        assert_eq!(
            err.branch_errors[0].reduce_action_error(),
            Some(&"rejected token")
        );
        assert_eq!(err.branch_errors[0].userdata(), &vec!["rejected branch"]);
        assert!(sem.userdata_all().all(|u| u.is_empty()));
        assert!(sem.feed('y').unwrap_err().is_consumed_context());
        assert!(sem.accept().unwrap_err().is_consumed_context());

        // Multiple branch reduce errors stay grouped per branch
        let mut multi = multi_branch_reduce_errors::SContext::with_default_userdata();
        multi.feed('x').unwrap();
        let err = multi.feed('y').unwrap_err();
        assert_eq!(err.branch_errors.len(), 2);
        let mut msgs: Vec<_> = err
            .branch_errors
            .iter()
            .map(|b| *b.reduce_action_error().unwrap())
            .collect();
        msgs.sort();
        assert_eq!(msgs, ["bad a", "bad b"]);
        assert!(!err.is_consumed_context());
        assert!(multi.feed('y').unwrap_err().is_consumed_context());
        assert!(multi.accept().unwrap_err().is_consumed_context());
    }

    #[test]
    fn glr_partial_errors_branch_restoration_and_gss_node_cleanup() {
        // FeedSuccess::errors on pruned shift/reduce sibling
        let mut partial = partial_errors::SBfsContext::with_default_userdata();
        assert!(partial.feed('x').unwrap().errors.is_none());
        let errors = partial.feed('y').unwrap().errors.unwrap();
        assert_eq!(errors.branch_errors.len(), 1);
        assert_eq!(
            errors.branch_errors[0].reduce_action_error(),
            Some(&"bad reduce path")
        );
        assert_eq!(partial.accept().unwrap(), ("shift path", ()));

        // Mixed ReduceAction + NoAction restores NoAction branch on feed() and accept()
        let mut mf = mixed_failure_reuse::SContext::with_default_userdata();
        mf.feed('x').unwrap();
        mf.feed('p').unwrap();
        let err = mf.feed('q').unwrap_err();
        assert!(!err.is_consumed_context());
        assert_eq!(
            err.branch_errors
                .iter()
                .filter(|b| b.reduce_action_error() == Some(&"bad reduce"))
                .count(),
            1
        );
        assert!(mf.can_feed(&'r'));
        mf.feed('r').unwrap();
        assert_eq!(mf.accept().unwrap(), ("b", ()));

        let mut ma = mixed_accept_reuse::SContext::with_default_userdata();
        ma.feed('x').unwrap();
        ma.feed('p').unwrap();
        let err = ma.accept().unwrap_err();
        assert!(!err.is_consumed_context());
        assert_eq!(err.branch_errors.len(), 2);
        assert!(ma.can_feed(&'r'));
        ma.feed('r').unwrap();
        assert_eq!(ma.accept().unwrap(), ("b", ()));

        // Recovery branch partial error
        let mut rec = recovery_partial_errors::SBfsContext::with_default_userdata();
        let errors = rec.feed('x').unwrap().errors.unwrap();
        assert_eq!(
            errors.branch_errors[0].reduce_action_error(),
            Some(&"bad recovery branch")
        );
        rec.debug_check();
        rec.feed('s').unwrap();
        rec.debug_check();
        assert_eq!(rec.accept().unwrap(), ("recovered", ()));

        // Failed reduce sibling cleanup
        let mut sib = failed_sibling_cleanup::SBfsContext::with_default_userdata();
        let errors = sib.feed('x').unwrap().errors.unwrap();
        assert_eq!(
            errors.branch_errors[0].reduce_action_error(),
            Some(&"bad nested branch")
        );
        sib.debug_check();
        assert_eq!(sib.accept().unwrap(), ("good", ()));

        // NoAction sibling cleanup
        let mut na = no_action_sibling_cleanup::SBfsContext::with_default_userdata();
        na.feed('x').unwrap();
        na.feed('p').unwrap();
        na.debug_check();
        assert!(na.feed('q').unwrap().errors.is_some());
        na.debug_check();
        assert_eq!(na.accept().unwrap(), ("a", ()));

        // Panic mode popped node cleanup (BFS + DFS)
        let mut p_bfs = panic_popped_cleanup::SBfsContext::with_default_userdata();
        let mut p_dfs = panic_popped_cleanup::SContext::with_default_userdata();
        for ch in ['a', 'b'] {
            p_bfs.feed(ch).unwrap();
            p_dfs.feed(ch).unwrap();
        }
        assert!(p_bfs.can_panic());
        assert!(p_dfs.can_panic());
        for ch in ['x', 's'] {
            p_bfs.feed(ch).unwrap();
            p_dfs.feed(ch).unwrap();
            p_bfs.debug_check();
            p_dfs.debug_check();
        }
        assert_eq!(p_bfs.accept().unwrap(), ("recovered", ()));
        assert_eq!(p_dfs.accept().unwrap(), ("recovered", ()));
    }
}

mod conflict_free_zero_clone {
    use super::*;

    static DATA_CLONES: AtomicUsize = AtomicUsize::new(0);
    static WATCHED_LOCATION_CLONES: AtomicUsize = AtomicUsize::new(0);

    #[derive(Debug, PartialEq, Eq)]
    struct CloneWatchedValue(&'static str);

    impl Clone for CloneWatchedValue {
        fn clone(&self) -> Self {
            DATA_CLONES.fetch_add(1, Ordering::SeqCst);
            Self(self.0)
        }
    }

    #[derive(Debug, PartialEq, Eq)]
    struct CloneWatchedLocation {
        reduced: bool,
    }

    impl Clone for CloneWatchedLocation {
        fn clone(&self) -> Self {
            if self.reduced {
                WATCHED_LOCATION_CLONES.fetch_add(1, Ordering::SeqCst);
            }
            Self {
                reduced: self.reduced,
            }
        }
    }

    impl Location for CloneWatchedLocation {
        fn new<'a>(_stack: impl Iterator<Item = &'a Self> + Clone, len: usize) -> Self
        where
            Self: 'a,
        {
            Self { reduced: len > 0 }
        }
    }

    lr1! {
        %glr;
        %nooptim;
        %tokentype char;
        %location CloneWatchedLocation;
        %start S;

        S(CloneWatchedValue): Pair 'c' { Pair };
        Pair(CloneWatchedValue): Item 'b' { Item };
        Item(CloneWatchedValue): 'a' { CloneWatchedValue("item") };
    }

    #[test]
    fn glr_conflict_free_reduce_does_not_clone_semantic_or_location_stacks() {
        DATA_CLONES.store(0, Ordering::SeqCst);
        WATCHED_LOCATION_CLONES.store(0, Ordering::SeqCst);

        let mut bfs = SBfsContext::with_default_userdata();
        let mut dfs = SContext::with_default_userdata();
        for ch in ['a', 'b', 'c'] {
            bfs.feed_location(ch, CloneWatchedLocation { reduced: false })
                .unwrap();
            dfs.feed_location(ch, CloneWatchedLocation { reduced: false })
                .unwrap();
            dfs.debug_check();
        }
        assert_eq!(bfs.accept().unwrap().0, CloneWatchedValue("item"));
        assert_eq!(dfs.accept().unwrap().0, CloneWatchedValue("item"));
        assert_eq!(DATA_CLONES.load(Ordering::SeqCst), 0);
        assert_eq!(WATCHED_LOCATION_CLONES.load(Ordering::SeqCst), 0);
    }
}

/// Cross-mode equivalence comparing Deterministic LR, BFS GLR, and DFS GLR.
mod three_way_equivalence {
    macro_rules! def_expr {
        ($m:ident, $($extra:tt)*) => {
            mod $m {
                use rusty_lr::lr1;
                lr1! {
                    $($extra)*
                    %tokentype char;
                    %userdata Vec<&'static str>;
                    %start Expr;
                    %left '+'; %left '*'; %right '^';

                    Digit(i32): d=['0'-'9'] { d.to_digit(10).unwrap() as i32 };
                    Expr(i32)
                        : left=Expr '+' right=Expr { data.push("add"); left + right }
                        | left=Expr '*' right=Expr { data.push("mul"); left * right }
                        | left=Expr '^' right=Expr { data.push("pow"); left.pow(right as u32) }
                        | '(' Expr ')' { Expr }
                        | Digit
                        ;
                }
            }
        };
    }
    def_expr!(det_expr,);
    def_expr!(glr_expr, %glr;);

    #[derive(Debug, Clone, PartialEq, Eq)]
    pub enum Token {
        Num(i32),
        Semi,
        Junk,
    }

    macro_rules! def_recovery {
        ($m:ident, $($extra:tt)*) => {
            mod $m {
                use super::Token;
                use rusty_lr::lr1;
                lr1! {
                    $($extra)*
                    %tokentype Token;
                    %userdata Vec<std::ops::Range<usize>>;
                    %location std::ops::Range<usize>;
                    %start Items;
                    %allow unused_terminals(junk);
                    %token num Token::Num(_);
                    %token semi Token::Semi;
                    %token junk Token::Junk;

                    Items(Vec<i32>): items=Item* { items };
                    Item(i32)
                        : num semi { let Token::Num(n) = num else { unreachable!() }; n }
                        | error semi { data.push(@error.clone()); -1 }
                        ;
                }
            }
        };
    }
    def_recovery!(det_rec,);
    def_recovery!(glr_rec, %glr;);

    macro_rules! def_patterns {
        ($m:ident, $($extra:tt)*) => {
            mod $m {
                use rusty_lr::lr1;
                lr1! {
                    $($extra)*
                    %tokentype char;
                    %start Csv;
                    Digit(i32): d=['0'-'9'] { d.to_digit(10).unwrap() as i32 };
                    Signed(i32): sign='-'? Digit { if sign.is_some() { -Digit } else { Digit } };
                    Csv(i32): values=$sep(Signed, ',', +) { values.into_iter().sum() };
                }
            }
        };
    }
    def_patterns!(det_pat,);
    def_patterns!(glr_pat, %glr;);

    #[test]
    fn deterministic_bfs_and_dfs_agree_on_expr_recovery_and_patterns() {
        for sample in [
            "2+3*4+5",
            "2^3^2",
            "(1+2)*(3+4)",
            "9+8*7+6^2",
            "2+*",
            "(1+2",
            "",
        ] {
            let r_det = (|| {
                let mut ctx = det_expr::ExprContext::new(Vec::new());
                for ch in sample.chars() {
                    ctx.feed(ch).map_err(|_| ())?;
                }
                ctx.accept().map_err(|_| ())
            })();
            let r_bfs = (|| {
                let mut ctx = glr_expr::ExprBfsContext::new(Vec::new());
                for ch in sample.chars() {
                    ctx.feed(ch).map_err(|_| ())?;
                    ctx.debug_check();
                }
                ctx.accept().map_err(|_| ())
            })();
            let r_dfs = (|| {
                let mut ctx = glr_expr::ExprContext::new(Vec::new());
                for ch in sample.chars() {
                    ctx.feed(ch).map_err(|_| ())?;
                    ctx.debug_check();
                }
                ctx.accept().map_err(|_| ())
            })();
            assert_eq!(r_det, r_bfs, "expr det vs bfs on {sample:?}");
            assert_eq!(r_det, r_dfs, "expr det vs dfs on {sample:?}");
        }

        let rec_samples: &[&[(Token, std::ops::Range<usize>)]] = &[
            &[
                (Token::Num(7), 0..1),
                (Token::Semi, 1..2),
                (Token::Junk, 2..3),
                (Token::Junk, 3..4),
                (Token::Semi, 4..5),
                (Token::Num(42), 5..6),
                (Token::Semi, 6..7),
            ],
            &[(Token::Junk, 0..1)],
            &[],
        ];
        for tokens in rec_samples {
            let r_det = (|| {
                let mut ctx = det_rec::ItemsContext::new(Vec::new());
                for (tok, loc) in *tokens {
                    ctx.feed_location(tok.clone(), loc.clone())
                        .map_err(|_| ())?;
                }
                ctx.accept().map_err(|_| ())
            })();
            let r_bfs = (|| {
                let mut ctx = glr_rec::ItemsBfsContext::new(Vec::new());
                for (tok, loc) in *tokens {
                    ctx.feed_location(tok.clone(), loc.clone())
                        .map_err(|_| ())?;
                    ctx.debug_check();
                }
                ctx.accept().map_err(|_| ())
            })();
            let r_dfs = (|| {
                let mut ctx = glr_rec::ItemsContext::new(Vec::new());
                for (tok, loc) in *tokens {
                    ctx.feed_location(tok.clone(), loc.clone())
                        .map_err(|_| ())?;
                    ctx.debug_check();
                }
                ctx.accept().map_err(|_| ())
            })();
            assert_eq!(r_det, r_bfs);
            assert_eq!(r_det, r_dfs);
        }

        for sample in ["-1,2,3", "9", "-4,-5,0,9", "", "1,", ",1"] {
            let r_det = (|| {
                let mut ctx = det_pat::CsvContext::with_default_userdata();
                for ch in sample.chars() {
                    ctx.feed(ch).map_err(|_| ())?;
                }
                ctx.accept().map_err(|_| ())
            })();
            let r_bfs = (|| {
                let mut ctx = glr_pat::CsvBfsContext::with_default_userdata();
                for ch in sample.chars() {
                    ctx.feed(ch).map_err(|_| ())?;
                    ctx.debug_check();
                }
                ctx.accept().map_err(|_| ())
            })();
            let r_dfs = (|| {
                let mut ctx = glr_pat::CsvContext::with_default_userdata();
                for ch in sample.chars() {
                    ctx.feed(ch).map_err(|_| ())?;
                    ctx.debug_check();
                }
                ctx.accept().map_err(|_| ())
            })();
            assert_eq!(r_det, r_bfs, "pat det vs bfs on {sample:?}");
            assert_eq!(r_det, r_dfs, "pat det vs dfs on {sample:?}");
        }
    }
}

// The common goto on T is spurious. After priority resolution X requires
// lookahead y while Y requires x. No input has two successful branches.
#[deny(deprecated)]
mod disjoint_after_precedence {
    rusty_lr::lr1! {
        %glr;
        %tokentype char;
        %start S;
        %left 'z';
        %left 'x' 'y';
        S(char): X T { 'A' } | Y T { 'B' } | A 'b' 'x' 'u' { 'A' } | B 'b' 'y' 'v' { 'B' };
        X: A 'b' %prec 'z'; Y: B 'b' %prec 'z';
        A: 'p' 'q'; B: 'p' 'q'; T: 'x' 's' | 'y' 's';
    }

    #[test]
    fn only_one_branch_accepts_each_sentence() {
        for (word, result) in [
            ("pqbxs", 'B'),
            ("pqbys", 'A'),
            ("pqbxu", 'A'),
            ("pqbyv", 'B'),
        ] {
            let mut ctx = SBfsContext::with_default_userdata();
            for ch in word.chars() {
                ctx.feed(ch).unwrap();
            }
            let values: Vec<_> = ctx.accept_all().unwrap().map(|v| v.0).collect();
            assert_eq!(values, [result]);
        }
    }
}
