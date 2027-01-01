#![cfg(feature = "derive")]

mod buffered {
    use rusty_lr::parser::terminalclass::TerminalClass;
    use std::cell::RefCell;

    thread_local! { static CALLS: RefCell<Vec<char>> = const { RefCell::new(Vec::new()) }; }
    fn visit(c: char) {
        CALLS.with_borrow_mut(|v| v.push(c));
    }

    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        %start Recovery;
        %optimize none;
        %error &'static str;
        %allow shift_reduce_conflict(b'x');
        %allow reduce_reduce_conflict(error);
        %allow reduce_reduce_conflict(b'p');
        S: A b'x' b'p' b'a' | B b'x' b'p' N Tail
         | C b'x' b'q' b'c' | C b'x' error b'z' | D b'x' b'p' b'd'
         | b's' b'x' b'p' b'u' | b'r' N error b'z' | b'e' D
         | A b'x' b'f' b'f' | B b'x' b'f' [^b'f'];
        A: b's' { visit('A'); };
        B: b's' { visit('B'); };
        C: b's' { visit('C'); };
        D: b's' { visit('D'); if true { return Err("rejected D"); } };
        N: { visit('N'); };
        Tail: { visit('T'); } | b'b';
        Recovery: A error b'a' | B error b'!' b'b'
                | A b'p' error b'a' | B b'p' error b'!' b'b';
    }

    fn prefix() -> SContext {
        let mut ctx = SContext::new();
        for &byte in b"sxp" {
            ctx.feed(byte).unwrap();
        }
        assert_eq!(ctx.checkpoint_count(), 1);
        assert_eq!(CALLS.take(), ['A']);
        ctx
    }

    #[test]
    fn only_unvisited_choices_replay_the_whole_suffix() {
        let mut ctx = prefix();
        let stack: Vec<_> = ctx.state_stack().collect();
        // B exposes Tail via the empty N. C cannot replay p, even though
        // starting recovery on that earlier token would have exposed z.
        // D can replay syntactically but its action will reject on x.
        // Only the pending shift of x makes u available.
        for _ in 0..2 {
            let expected = ctx.expected_token();
            assert_eq!(ctx.try_expected_token().unwrap(), expected);
            let terms = expected.0;
            assert!(ctx.expected_token_str().1.eq(["N", "Tail"]));
            assert!(ctx.can_accept() && ctx.try_can_accept().unwrap());
            assert!(terms.contains(&TerminalClasses::EOF));
            assert_eq!(terms.len(), 5);
            for byte in 0..=u8::MAX {
                let viable = b"abdu".contains(&byte);
                assert_eq!(ctx.can_feed(&byte), viable);
                assert_eq!(ctx.try_can_feed(&byte).unwrap(), viable);
                assert_eq!(terms.contains(&TerminalClasses::from_term(&byte)), viable);
            }
            assert!(ctx.state_stack().eq(stack.iter().copied()));
            assert_eq!(ctx.checkpoint_count(), 1);
            assert!(CALLS.take().is_empty());
        }
        assert!(ctx.discard_branch());
        assert_eq!(CALLS.take(), ['B']);
        assert!(!ctx.can_feed(&b'a'));
        assert!(ctx.can_feed(&b'd'));
        assert!(ctx.can_feed(&b'u'));
        assert!(ctx.can_accept());
        assert!(CALLS.take().is_empty());
        ctx.accept().unwrap();
        assert_eq!(CALLS.take(), ['N', 'T']);
    }

    #[test]
    fn eof_query_cannot_predict_action_rejection() {
        let mut ctx = SContext::new();
        ctx.feed_many("es").unwrap();
        assert!(ctx.can_accept());
        assert_eq!(ctx.expected_token().0, [TerminalClasses::EOF]);
        assert!(CALLS.take().is_empty());
        let err = ctx.accept().unwrap_err().into_syntax().unwrap();
        assert!(err.action_errors().copied().eq(["rejected D"]));
        assert!(err.expected.is_none());
        assert_eq!(CALLS.take(), ['D']);
    }

    #[test]
    fn failure_excludes_earlier_replay_misses_and_rejections() {
        let mut ctx = prefix();
        assert!(ctx.can_feed(&b'd'));
        assert!(CALLS.take().is_empty());
        let err = ctx.feed(b'd').unwrap_err().into_syntax().unwrap();
        assert_eq!(err.input_index, 3);
        assert_eq!(err.branch_errors.len(), 3);
        assert!(
            err.expected_token_str()
                .unwrap()
                .eq(["b'a'", "b'b'", "b'u'", "eof"])
        );
        assert_eq!(CALLS.take(), ['B', 'C', 'D']);
    }

    #[test]
    fn synthetic_error_and_reachable_fallback_have_distinct_roles() {
        let mut ctx = SContext::new();
        ctx.feed(b'r').unwrap();
        assert_eq!(ctx.expected_token().0, [TerminalClasses::ERROR]);
        assert!(ctx.can_panic());
        assert!(!ctx.can_accept());
        assert!(!(0..=u8::MAX).any(|b| ctx.can_feed(&b)));
        assert!(CALLS.take().is_empty());
        let err = ctx.clone().accept().unwrap_err().into_syntax().unwrap();
        assert!(err.expected.unwrap().is_empty());
        assert!(CALLS.take().is_empty());
        ctx.parse("z").unwrap();
        assert_eq!(CALLS.take(), ['N']);

        ctx.reset();
        // A only matches f. The fallback exists solely on the saved B.
        for &byte in b"sxf" {
            ctx.feed(byte).unwrap();
        }
        assert_eq!(CALLS.take(), ['A']);
        assert_eq!(ctx.checkpoint_count(), 1);
        let fallback = TerminalClasses::from_term(&0);
        assert_eq!(fallback.as_str(), "<Others>");
        assert!(ctx.can_feed(&0) && ctx.expected_token().0.contains(&fallback));
        assert!(CALLS.take().is_empty());
        let err = ctx.accept().unwrap_err().into_syntax().unwrap();
        assert!(err.expected.unwrap().contains(&fallback));
        assert_eq!(CALLS.take(), ['B', 'C', 'D']);
    }

    #[test]
    fn saved_recovery_retries_once_without_running_the_saved_action() {
        // "s" forks on error. "sp" saves an entire recovery candidate.
        // A absorbs !, whereas B must shift it and can no longer expect it.
        for input in ["s!", "sp!"] {
            let mut ctx = RecoveryContext::new();
            for b in input.bytes() {
                ctx.feed(b).unwrap();
            }
            assert_eq!(ctx.checkpoint_count(), 1);
            let calls = CALLS.take();
            assert!(ctx.expected_token_str().0.eq(["b'a'", "b'b'"]));
            assert!(ctx.can_feed(&b'b'));
            assert!(!ctx.can_feed(&b'!') && !ctx.can_accept());
            assert!(CALLS.take().is_empty());
            ctx.parse("b").unwrap();
            assert_eq!([calls, CALLS.take()].concat(), ['A', 'B']);
        }
    }
}

mod nested {
    use rusty_lr::parser::terminalclass::TerminalClass;

    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        %allow reduce_reduce_conflict(b'x');
        %allow reduce_reduce_conflict(b'p');
        S: A b'x' L b'p' b'a' | A b'x' R b'p' b'b'
         | B b'x' L b'p' b'c' | B b'x' R b'p';
        A: b's'; B: b's'; L: b't'; R: b't';
    }

    #[test]
    fn older_checkpoint_forks_again_inside_the_buffer() {
        let mut ctx = SContext::new();
        for &byte in b"sxtp" {
            ctx.feed(byte).unwrap();
        }
        assert_eq!(ctx.checkpoint_count(), 2);
        // No actions or recovery, so feeding a copy is an independent
        // check of the query, even after the first alternative is gone.
        for remaining in (1..=4).rev() {
            let expected = ctx.expected_token().0;
            assert_eq!(expected.len(), remaining);
            assert_eq!(ctx.can_accept(), ctx.clone().accept().is_ok());
            assert_eq!(expected.contains(&TerminalClasses::EOF), ctx.can_accept());
            for byte in 0..=u8::MAX {
                let viable = ctx.clone().feed(byte).is_ok();
                assert_eq!(ctx.can_feed(&byte), viable);
                assert_eq!(
                    expected.contains(&TerminalClasses::from_term(&byte)),
                    viable
                );
                if remaining == 4 {
                    assert_eq!(viable, b"abc".contains(&byte));
                }
            }
            let err = ctx.clone().feed(b'!').unwrap_err().into_syntax().unwrap();
            assert_eq!(err.expected.unwrap(), expected);
            assert!(ctx.discard_branch());
        }
        assert!(ctx.is_invalid());
        assert!(ctx.expected_token().0.is_empty() && !ctx.can_accept());
    }
}

mod no_completion {
    use rusty_lr::parser::terminalclass::TerminalClass;

    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        %optimize none;
        %left b'y';
        S: b'a' Y b'y' | b'b';
        Y: b't' | Y E b'y';
        E: %prec b'y';
    }

    #[test]
    fn a_shift_does_not_promise_an_accepting_suffix() {
        let mut ctx = SContext::new();
        assert!(ctx.can_feed(&b'a'));
        // Left associativity always chooses the empty E before y.
        // After aty the whole stack repeats on the only possible byte.
        for (byte, next) in [(b'a', b't'), (b't', b'y'), (b'y', b'y')] {
            ctx.feed(byte).unwrap();
            let class = TerminalClasses::from_term(&next);
            assert_eq!(ctx.expected_token().0, [class]);
            assert!(!ctx.can_accept());
            assert!(ctx.clone().accept().is_err());
            for b in 0..=u8::MAX {
                assert_eq!(ctx.can_feed(&b), b == next);
                assert_eq!(ctx.clone().feed(b).is_ok(), b == next);
            }
        }
        let stack: Vec<_> = ctx.state_stack().collect();
        ctx.feed(b'y').unwrap();
        assert!(ctx.state_stack().eq(stack));
        assert!(!ctx.can_accept());
        ctx.reset();
        ctx.parse("b").unwrap();
    }
}
