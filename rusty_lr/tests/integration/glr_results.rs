use std::sync::atomic::{AtomicUsize, Ordering};

use rusty_lr::{Location, lr1};

mod ambiguous_and_dprec {
    use super::*;

    lr1! {
        %allow shift_reduce_conflict('a');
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
        let init = SContext::with_default_userdata();
        assert_eq!(init.state_stack().count(), 1);

        let mut ambig = SContext::with_default_userdata();
        for ch in "aaa".chars() {
            ambig.feed(ch).unwrap();
        }
        let mut results: Vec<_> = ambig
            .accept_all()
            .unwrap()
            .map(Result::unwrap)
            .map(|(v, _)| v)
            .collect();
        results.sort();
        assert_eq!(results, ["((aa)a)", "(a(aa))"]);

        let mut die = SContext::with_default_userdata();
        assert!(die.feed('b').is_err());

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
            %allow reduce_reduce_conflict($);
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
        let mut ud_ctx = userdata_branches::SContext::new(Vec::new());
        ud_ctx.feed('a').unwrap();
        let mut results: Vec<_> = ud_ctx.accept_all().unwrap().map(Result::unwrap).collect();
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
            let mut dfs = ParamContext::with_default_userdata();
            for tok in *tokens {
                dfs.feed(tok.clone()).unwrap();
                dfs.debug_check();
            }
            assert_eq!(
                dfs.accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .collect::<Vec<_>>(),
                [(expected.clone(), ())]
            );
        }
    }
}

mod can_feed_probes {
    use super::*;

    lr1! {
        %optimize none;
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
            let mut ctx = SContext::with_default_userdata();
            let stack = ctx.state_stack().collect::<Vec<_>>();
            for _ in 0..8 {
                assert!(ctx.can_accept());
                assert!(ctx.can_feed(&'x'));
                assert!(ctx.can_feed(&'y'));
                assert!(!ctx.can_feed(&'z'));
                let cur = ctx.state_stack().collect::<Vec<_>>();
                assert_eq!(cur, stack);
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
    }
}

mod error_lifecycle_and_cleanup {
    mod recovery_sync_chain {
        use rusty_lr::lr1;

        lr1! {
            %optimize none;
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
            %tokentype char;
            %start S;
            S(char): 'x' { 'x' };
        }
    }

    mod semantic_error_no_recovery {
        use rusty_lr::lr1;

        lr1! {
            %optimize none;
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
            %allow shift_reduce_conflict('y');
            %optimize none;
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
            %allow reduce_reduce_conflict('y');
            %optimize none;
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
            %optimize none;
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
            %optimize none;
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
            %allow reduce_reduce_conflict(error);
            %optimize none;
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
            %allow reduce_reduce_conflict('x');
            %optimize none;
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
            %optimize none;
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
            %optimize none;
            %tokentype char;
            %start S;

            S(&'static str): 'a' error 's' { "recovered" } | 'a' 'b' 'c' { "abc" };
        }
    }

    #[test]
    fn glr_error_lifecycle_no_action_reuse_and_reduce_consumption() {
        // Recovery feeds sync token through reduce chain
        let mut rec = recovery_sync_chain::SContext::new(Vec::new());
        rec.feed_location('s', 0..1).unwrap();
        let (val, spans) = rec.accept().unwrap();
        assert_eq!(val, "recovered");
        assert_eq!(spans, [0..0]);

        // Success and failure both invalidate the context.
        let mut ok = accept_and_noaction::SContext::with_default_userdata();
        ok.feed('x').unwrap();
        assert_eq!(ok.accept().unwrap(), ('x', ()));
        #[cfg(not(debug_assertions))]
        assert!(
            ok.feed('x')
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );
        assert!(!ok.can_accept());

        let mut reuse_feed = accept_and_noaction::SContext::with_default_userdata();
        let err = reuse_feed.feed('y').unwrap_err().into_syntax().unwrap();
        assert_eq!(err.branch_errors.len(), 1);
        assert!(err.branch_errors[0].reduce_action_error().is_none());
        assert!(!err.is_invalid_context());
        assert!(reuse_feed.is_invalid());

        let mut reuse_acc = accept_and_noaction::SContext::with_default_userdata();
        let err = reuse_acc.accept().unwrap_err().into_syntax().unwrap();
        assert!(!err.is_invalid_context());
        assert!(!reuse_acc.can_accept());
        assert!(reuse_acc.is_invalid());

        // ReduceAction error does not enter panic-mode recovery
        let mut sem = semantic_error_no_recovery::ItemContext::new(Vec::new());
        sem.feed('x').unwrap();
        let err = sem.feed('y').unwrap_err().into_syntax().unwrap();
        assert_eq!(err.branch_errors.len(), 1);
        assert_eq!(
            err.branch_errors[0].reduce_action_error(),
            Some(&"rejected token")
        );
        assert_eq!(err.branch_errors[0].userdata(), &vec!["rejected branch"]);
        assert!(sem.userdata_all().all(|u| u.is_empty()));
        #[cfg(not(debug_assertions))]
        assert!(
            sem.feed('y')
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );
        #[cfg(not(debug_assertions))]
        assert!(
            sem.accept()
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );

        // Multiple branch reduce errors stay grouped per branch
        let mut multi = multi_branch_reduce_errors::SContext::with_default_userdata();
        multi.feed('x').unwrap();
        let err = multi.feed('y').unwrap_err().into_syntax().unwrap();
        assert_eq!(err.branch_errors.len(), 2);
        let mut msgs: Vec<_> = err
            .branch_errors
            .iter()
            .map(|b| *b.reduce_action_error().unwrap())
            .collect();
        msgs.sort();
        assert_eq!(msgs, ["bad a", "bad b"]);
        assert!(!err.is_invalid_context());
        #[cfg(not(debug_assertions))]
        assert!(
            multi
                .feed('y')
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );
        #[cfg(not(debug_assertions))]
        assert!(
            multi
                .accept()
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );
    }

    #[test]
    fn glr_partial_errors_branch_diagnostics_and_gss_node_cleanup() {
        // A rejected reduction leaves its sibling shift available.
        let mut partial = partial_errors::SContext::with_default_userdata();
        partial.feed('x').unwrap();
        partial.feed('y').unwrap();
        assert_eq!(partial.accept().unwrap(), ("shift path", ()));

        // Mixed ReduceAction + NoAction reports both failures on feed() and accept()
        let mut mf = mixed_failure_reuse::SContext::with_default_userdata();
        mf.feed('x').unwrap();
        mf.feed('p').unwrap();
        let err = mf.clone().feed('q').unwrap_err().into_syntax().unwrap();
        assert!(!err.is_invalid_context());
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
        let err = ma
            .clone()
            .accept_all()
            .err()
            .unwrap()
            .into_syntax()
            .unwrap();
        assert!(!err.is_invalid_context());
        assert_eq!(err.branch_errors.len(), 2);
        assert!(ma.can_feed(&'r'));
        ma.feed('r').unwrap();
        assert_eq!(ma.accept().unwrap(), ("b", ()));

        // Recovery branch partial error
        let mut rec = recovery_partial_errors::SContext::with_default_userdata();
        rec.feed('x').unwrap();
        rec.debug_check();
        rec.feed('s').unwrap();
        rec.debug_check();
        assert_eq!(rec.accept().unwrap(), ("recovered", ()));

        // Failed reduce sibling cleanup
        let mut sib = failed_sibling_cleanup::SContext::with_default_userdata();
        sib.feed('x').unwrap();
        sib.debug_check();
        assert_eq!(sib.accept().unwrap(), ("good", ()));

        // NoAction sibling cleanup
        let mut na = no_action_sibling_cleanup::SContext::with_default_userdata();
        na.feed('x').unwrap();
        na.feed('p').unwrap();
        na.debug_check();
        na.feed('q').unwrap();
        na.debug_check();
        assert_eq!(na.accept().unwrap(), ("a", ()));

        // Panic mode popped node cleanup
        let mut p_dfs = panic_popped_cleanup::SContext::with_default_userdata();
        for ch in ['a', 'b'] {
            p_dfs.feed(ch).unwrap();
        }
        assert!(p_dfs.can_panic());
        for ch in ['x', 's'] {
            p_dfs.feed(ch).unwrap();
            p_dfs.debug_check();
        }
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
        watched: bool,
    }

    impl Clone for CloneWatchedLocation {
        fn clone(&self) -> Self {
            if self.watched {
                WATCHED_LOCATION_CLONES.fetch_add(1, Ordering::SeqCst);
            }
            Self {
                watched: self.watched,
            }
        }
    }

    impl Location for CloneWatchedLocation {
        fn join(&self, _: &Self) -> Self {
            Self { watched: true }
        }

        fn empty_after(_: Option<&Self>) -> Self {
            Self { watched: false }
        }
    }

    lr1! {
        %optimize none;
        %tokentype char;
        %location CloneWatchedLocation;
        %start S;

        S(CloneWatchedValue): Pair 'c' { Pair };
        Pair(CloneWatchedValue): Item 'b' { Item };
        Item(CloneWatchedValue): leaf=Leaf {
            assert!(@$.watched);
            leaf
        };
        Leaf(CloneWatchedValue): 'a' {
            assert!(@$.watched);
            CloneWatchedValue("item")
        } | 'x' {
            let owned: CloneWatchedLocation = @1;
            assert!(owned.watched);
            CloneWatchedValue("item")
        };
    }

    #[test]
    fn glr_conflict_free_reduce_does_not_clone_semantic_or_location_stacks() {
        for (token, expected) in [('a', 0), ('x', 1)] {
            for batch in [false, true] {
                let mut ctx = SContext::with_default_userdata();
                ctx.feed_location(token, CloneWatchedLocation { watched: true })
                    .unwrap();
                // Ignore any input buffering. Both paths now reduce Leaf
                // and Item. Only the owned @1 binding needs a copy.
                DATA_CLONES.store(0, Ordering::SeqCst);
                WATCHED_LOCATION_CLONES.store(0, Ordering::SeqCst);
                let tail = ['b', 'c'].map(|t| (t, CloneWatchedLocation { watched: false }));
                if batch {
                    ctx.feed_many_with_locations(tail).unwrap();
                } else {
                    for (t, span) in tail {
                        ctx.feed_location(t, span).unwrap();
                        ctx.debug_check();
                    }
                }
                assert_eq!(ctx.accept().unwrap().0, CloneWatchedValue("item"));
                assert_eq!(DATA_CLONES.load(Ordering::SeqCst), 0);
                assert_eq!(WATCHED_LOCATION_CLONES.load(Ordering::SeqCst), expected);
            }
        }
    }
}

mod single_result {
    mod glr_expr {
        use rusty_lr::lr1;
        lr1! {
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

    #[derive(Debug, Clone, PartialEq, Eq)]
    pub enum Token {
        Num(i32),
        Semi,
        Junk,
    }

    mod glr_rec {
        use super::Token;
        use rusty_lr::lr1;
        lr1! {
            %tokentype Token;
            %userdata Vec<std::ops::Range<usize>>;
            %location std::ops::Range<usize>;
            %start Items;
            %allow unused_terminals(junk);
            %token num Token::Num(_);
            %token semi Token::Semi;
            %token junk Token::Junk;

            Items(Vec<i32, $allocator>): items=Item* { items };
            Item(i32)
                : num semi { let Token::Num(n) = num else { unreachable!() }; n }
                | error semi { data.push(@error.clone()); -1 }
                ;
        }
    }

    mod glr_pat {
        use rusty_lr::lr1;
        lr1! {
            %tokentype char;
            %start Csv;
            Digit(i32): d=['0'-'9'] { d.to_digit(10).unwrap() as i32 };
            Signed(i32): sign='-'? Digit { if sign.is_some() { -Digit } else { Digit } };
            Csv(i32): values=$sep(Signed, ',', +) { values.into_iter().sum() };
        }
    }

    #[test]
    fn first_and_all_agree_on_expr_recovery_and_patterns() {
        for sample in [
            "2+3*4+5",
            "2^3^2",
            "(1+2)*(3+4)",
            "9+8*7+6^2",
            "2+*",
            "(1+2",
            "",
        ] {
            let results = (|| {
                let mut ctx = glr_expr::ExprContext::new(Vec::new());
                for ch in sample.chars() {
                    ctx.feed(ch).map_err(|_| ())?;
                    ctx.debug_check();
                }
                let first = ctx.clone().accept().map_err(|_| ());
                let all = ctx
                    .accept_all()
                    .map(|iter| iter.map(Result::unwrap))
                    .map(|items| items.collect::<Vec<_>>())
                    .map_err(|_| ());
                assert_eq!(all, first.clone().map(|item| vec![item]));
                first
            })();
            assert_eq!(results.is_err(), matches!(sample, "2+*" | "(1+2" | ""));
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
            let results = (|| {
                let mut ctx = glr_rec::ItemsContext::new(Vec::new());
                for (tok, loc) in *tokens {
                    ctx.feed_location(tok.clone(), loc.clone())
                        .map_err(|_| ())?;
                    ctx.debug_check();
                }
                let first = ctx.clone().accept().map_err(|_| ());
                let all = ctx
                    .accept_all()
                    .map(|iter| iter.map(Result::unwrap))
                    .map(|items| items.collect::<Vec<_>>())
                    .map_err(|_| ());
                assert_eq!(all, first.clone().map(|item| vec![item]));
                first
            })();
            assert_eq!(results.is_err(), tokens.len() == 1);
        }

        for sample in ["-1,2,3", "9", "-4,-5,0,9", "", "1,", ",1"] {
            let results = (|| {
                let mut ctx = glr_pat::CsvContext::with_default_userdata();
                for ch in sample.chars() {
                    ctx.feed(ch).map_err(|_| ())?;
                    ctx.debug_check();
                }
                let first = ctx.clone().accept().map_err(|_| ());
                let all = ctx
                    .accept_all()
                    .map(|iter| iter.map(Result::unwrap))
                    .map(|items| items.collect::<Vec<_>>())
                    .map_err(|_| ());
                assert_eq!(all, first.clone().map(|item| vec![item]));
                first
            })();
            assert_eq!(results.is_err(), matches!(sample, "" | "1," | ",1"));
        }
    }
}

// The common goto on T is spurious. After priority resolution X requires
// lookahead y while Y requires x. No input has two successful branches.
#[deny(deprecated)]
mod disjoint_after_precedence {
    rusty_lr::lr1! {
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
            let mut ctx = SContext::with_default_userdata();
            for ch in word.chars() {
                ctx.feed(ch).unwrap();
            }
            let values: Vec<_> = ctx
                .accept_all()
                .unwrap()
                .map(Result::unwrap)
                .map(|v| v.0)
                .collect();
            assert_eq!(values, [result]);
        }
    }
}
