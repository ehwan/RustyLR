mod precedence {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %right 'a' 'b';
        S: A 'a' | B 'b';
        A: B %prec 'a' | 'x';
        B: A %prec 'b';
    }

    #[test]
    fn reductions_on_different_lookaheads_cannot_form_a_cycle() {
        let mut ctx = SContext::new(()).unwrap();
        ctx.feed('x').unwrap();
        let (terms, _) = ctx.expected_token_str().unwrap();
        assert_eq!(terms.collect::<Vec<_>>(), ["'a'", "'b'"]);
        for token in ['a', 'b'] {
            assert!(ctx.can_feed(&token).unwrap());
            ctx.try_clone().unwrap().parse([token]).unwrap();
        }
        assert!(!ctx.can_accept().unwrap());
    }
}

mod lalr {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %lalr;
        S: 'p' A 'a' | 'p' A 'b' | 'p' B 'c' | 'q' A 'a' | 'q' B 'b';
        A: 'x' %dprec 1;
        B: 'x' %dprec 2;
    }

    #[test]
    fn a_reduction_must_lead_to_a_shift_on_its_own_lookahead() {
        use rusty_lr::parser::terminalclass::TerminalClass;
        for (prefix, allowed) in [("px", ['a', 'c']), ("qx", ['a', 'b'])] {
            let mut ctx = SContext::new(()).unwrap();
            ctx.feed_many(prefix).unwrap();
            let (terms, _) = ctx.expected_token().unwrap();
            assert_eq!(terms, allowed.map(|t| TerminalClasses::from_term(&t)));
            for token in ['a', 'b', 'c'] {
                let viable = ctx.try_clone().unwrap().parse([token]).is_ok();
                assert_eq!(ctx.can_feed(&token).unwrap(), viable);
                assert_eq!(terms.contains(&TerminalClasses::from_term(&token)), viable);
            }
        }
    }
}

mod deep {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        S(usize): 'x' tail=S { tail + 1 } | 'x' { 1 };
    }

    #[test]
    fn expected_eof_after_deep_right_recursion() {
        let mut ctx = SContext::new(()).unwrap();
        let input = "x".repeat(20_000);
        ctx.feed_many(input.as_str()).unwrap();
        let (terms, _) = ctx.expected_token_str().unwrap();
        assert_eq!(terms.collect::<Vec<_>>(), ["'x'", "eof"]);
        assert!(ctx.can_accept().unwrap());
        assert_eq!(ctx.accept().unwrap().0, input.len());
    }
}

mod checkpoint {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %userdata usize;
        %allow reduce_reduce_conflict('x');
        S: A R ';' 'a' | B R ';' 'b';
        A: 's' { *data = 1; } | 't';
        B: 's' { *data = 2; } | 'u';
        R: 'x' R | 'x';
    }

    #[test]
    fn replay_handles_deep_reductions_without_running_actions() {
        let mut ctx = SContext::new(0).unwrap();
        ctx.feed('s').unwrap();
        for _ in 0..20_000 {
            ctx.feed('x').unwrap();
        }
        ctx.feed(';').unwrap();
        assert_eq!(ctx.checkpoint_count(), 1);
        let before = *ctx.userdata();
        assert!(ctx.can_feed(&'b').unwrap());
        assert!(ctx.can_feed(&'a').unwrap());
        assert!(!ctx.can_accept().unwrap());
        let (terms, _) = ctx.expected_token_str().unwrap();
        assert_eq!(terms.collect::<Vec<_>>(), ["'a'", "'b'"]);
        assert_eq!(*ctx.userdata(), before);
        assert_eq!(ctx.checkpoint_count(), 1);
        ctx.debug_check().unwrap();
        assert_eq!(ctx.parse("b").unwrap().1, 2);
    }
}

mod recovery {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %optimize none;
        %allow reduce_reduce_conflict('p');
        %allow reduce_reduce_conflict(error);
        S: A 'p' error ';' | B 'p' error '!' 'b'
         | A error ';' | B error '!' 'b';
        A: 'x';
        B: 'x';
    }

    #[test]
    fn pending_recovery_can_retry_or_absorb_the_same_token() {
        // On "x" the conflict happens during the error shift. On "xp"
        // the second branch is already waiting when recovery starts.
        for prefix in ["x", "xp"] {
            let mut ctx = SContext::new(()).unwrap();
            ctx.feed_many(prefix).unwrap();
            assert!(ctx.can_panic().unwrap());
            ctx.feed('!').unwrap();
            assert_eq!(ctx.checkpoint_count(), 1);
            let (terms, _) = ctx.expected_token_str().unwrap();
            assert_eq!(terms.collect::<Vec<_>>(), ["';'", "'b'"]);
            assert!(ctx.can_feed(&';').unwrap());
            assert!(ctx.can_feed(&'b').unwrap());
            assert!(!ctx.can_feed(&'!').unwrap());
            ctx.try_clone().unwrap().parse(";").unwrap();
            ctx.parse("b").unwrap();
        }
    }
}
