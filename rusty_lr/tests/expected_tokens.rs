#![cfg(feature = "derive")]

mod deterministic {
    use rusty_lr::parser::terminalclass::TerminalClass;

    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        S: "abcdefgh" 'i'*;
    }

    #[test]
    fn chain_fold_and_eof_use_the_live_stack() {
        for prefix in ["", "a", "abcd", "abcdefg", "abcdefgh", "abcdefghiiii"] {
            let mut ctx = SContext::new();
            ctx.feed_many(prefix).unwrap();
            let expected = ctx.expected_token().0;
            assert_eq!(ctx.try_expected_token().unwrap().0, expected);
            let err = ctx.feed('!').unwrap_err().into_syntax().unwrap();
            assert!(ctx.is_invalid());
            assert_eq!(err.expected_tokens(), Some(expected.as_slice()), "{prefix}");
            assert_eq!(err.input_index, prefix.len());
            assert_eq!(expected.contains(&TerminalClasses::EOF), prefix.len() >= 8);
            let err = SContext::new()
                .parse(format!("{prefix}!").as_str())
                .unwrap_err()
                .into_syntax()
                .unwrap();
            assert_eq!(err.expected.unwrap(), expected);
        }
    }

    // Debug builds assert on reuse of a consumed context.
    #[cfg(not(debug_assertions))]
    #[test]
    fn invalid_context_has_no_expected_tokens() {
        let mut ctx = SContext::new();
        ctx.parse("abcdefgh").unwrap();
        let err = ctx.accept().unwrap_err().into_syntax().unwrap();
        assert!(err.is_invalid_context());
        assert!(err.expected.is_none());
    }

    #[test]
    fn eof_error_outlives_context() {
        let err = SContext::new()
            .parse("abc")
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(err.input_index, 3);
        assert!(err.expected_token_str().unwrap().eq(["'d'"]));
        assert!(err.to_string().ends_with(", expected 'd'"));
        let _: &SyntaxError = &err;
    }
}

mod replay {
    use std::cell::RefCell;
    thread_local! { static VISITS: RefCell<Vec<char>>=const{RefCell::new(Vec::new())}; }
    fn visit(c: char) {
        VISITS.with_borrow_mut(|v| v.push(c))
    }

    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %optimize none;
        %allow reduce_reduce_conflict('x');
        %error &'static str;
        S: A 'x' 'a' | R 'b' | C 'x' 'c' | D 'x' 'a';
        A: 's' { visit('A'); };
        B: 's' { visit('B'); };
        C: 's' { visit('C'); if true { return Err("early"); } };
        D: 's' { visit('D'); };
        R: B 'x' { visit('R'); if true { return Err("target"); } };
    }

    #[test]
    fn only_actual_no_action_branches_contribute() {
        use rusty_lr::parser::{ErrorKind, Report};
        for lookahead in [Some('!'), None, Some('b')] {
            VISITS.with_borrow_mut(Vec::clear);
            let mut ctx = SContext::new();
            ctx.feed('s').unwrap();
            ctx.feed('x').unwrap();
            assert!(ctx.checkpoint_count() > 0);
            assert!(ctx.can_feed(&'c'));
            assert_eq!(VISITS.with_borrow(Clone::clone), ['A']);
            let err = match lookahead {
                Some(ch) => ctx.parse([ch]).unwrap_err(),
                None => ctx.accept_all().err().unwrap(),
            };
            if lookahead == Some('b') {
                assert_eq!(err.kind(), ErrorKind::Mixed);
                assert!(err.action_errors().copied().eq(["target"]));
                let text = Report(&err).to_string();
                assert!(text.contains("target") && text.contains("expected 'a'"));
                assert!(!text.contains("early"));
                // An empty set contributes no invented expectations.
                let mut empty = err.clone();
                if let rusty_lr::parser::Failure::Syntax(d) = &mut empty {
                    d.expected.as_mut().unwrap().clear();
                }
                let text = Report(&empty).to_string();
                assert!(text.contains("syntax error") && !text.contains("expected"));
            }
            let err = err.into_syntax().unwrap();
            assert_eq!(err.input_index, 2);
            assert!(ctx.is_invalid());
            // C rejects the earlier buffered x. R can reject the current b.
            // A and D have the same expectation and must not duplicate it.
            if lookahead == Some('b') {
                assert!(err.expected_token_str().unwrap().eq(["'a'"]));
                assert_eq!(VISITS.with_borrow(Clone::clone), ['A', 'B', 'R', 'C', 'D']);
                assert!(
                    err.branch_errors
                        .iter()
                        .any(|b| b.reduce_action_error() == Some(&"target"))
                );
            } else {
                assert!(err.expected_token_str().unwrap().eq(["'a'", "'b'"]));
                assert_eq!(VISITS.with_borrow(Clone::clone), ['A', 'B', 'C', 'D']);
            }
            assert_eq!(err.branch_errors.len(), 3);
        }
    }
}

mod recovery_gate {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %optimize none;
        %allow reduce_reduce_conflict('b');
        %error &'static str;
        S(char): A 'b' ['w' 'x'] { 'A' } | B 'b' 'y' { 'B' }
               | B 'b' Bad ['w' 'z'] { '!' } | error ['y' 'z'] { '?' };
        A: 'a';
        B: 'a';
        Bad: { Err::<(), _>("rejected")? };
    }

    #[test]
    fn only_paths_reaching_the_current_token_decide_recovery() {
        // B has a plan for z. Even when its action rejects, A cannot recover.
        let err = SContext::new()
            .parse("abz")
            .unwrap_err()
            .into_syntax()
            .unwrap();
        // Diagnostics may omit failed paths. Only A can report NoAction.
        let reported_a = err
            .branch_errors
            .iter()
            .any(|e| e.reduce_action_error().is_none());
        let expected = err.expected_token_str().map(|it| it.collect::<Vec<_>>());
        assert_eq!(expected, reported_a.then_some(vec!["'w'", "'x'"]));

        // Replaying B stops on x (syntax) or w (action) before the final y.
        // Both candidates miss '?' and must contribute a recovered result.
        for (input, want) in [
            ("aby", "B"),
            ("abw", "A"),
            ("abxy", "?"),
            ("abwy", "?"),
            ("ab?y", "??"),
        ] {
            for cut in 0..=input.len() {
                let mut ctx = SContext::new();
                ctx.feed_many(&input[..cut]).unwrap();
                let results = ctx
                    .parse_all(&input[cut..])
                    .unwrap_or_else(|e| panic!("{input} split at {cut} failed with {e}"));
                assert!(
                    results.map(Result::unwrap).eq(want.chars()),
                    "{input} split at {cut}"
                );
            }
        }
    }
}

mod recovery {
    use std::cell::Cell;
    thread_local! { static CALLS: Cell<usize> = const { Cell::new(0) }; }

    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %optimize none;
        %error &'static str;
        S: 'q' A error 'z' | 'u' 'v';
        A: c=['a' 'r'] {
            CALLS.set(CALLS.get() + 1);
            if c=='r' { return Err("reject");}
        } | 'b';
    }

    #[test]
    fn recovery_reports_only_the_final_failure() {
        CALLS.set(0);
        let calls = &CALLS;
        let mut ctx = SContext::new();
        let err = ctx.parse("qa").unwrap_err().into_syntax().unwrap();
        assert!(
            err.expected.unwrap().is_empty(),
            "synthetic error cannot be fed"
        );
        assert_eq!(calls.get(), 0);
        ctx.reset();
        let err = ctx.parse("u!").unwrap_err().into_syntax().unwrap();
        assert!(err.expected_token_str().unwrap().eq(["'v'"]));
        assert_eq!(calls.get(), 0);

        ctx.reset();
        let err = ctx.parse("qa!").unwrap_err().into_syntax().unwrap();
        // The recovery shift absorbs '!'. EOF starts a fresh failure.
        assert_eq!(err.input_index, 3);
        assert_eq!(err.branch_errors.len(), 1);
        assert!(err.expected_token_str().unwrap().eq(["'z'"]));
        assert_eq!(calls.get(), 1);

        ctx.reset();
        let err = ctx.parse("qr!").unwrap_err().into_syntax().unwrap();
        assert_eq!(err.branch_errors[0].reduce_action_error(), Some(&"reject"));
        assert!(err.expected.is_none());
        assert_eq!(calls.get(), 2);
    }
}

mod locations {
    rusty_lr::lr1! {
        %tokentype u8;
        %location std::ops::Range<usize>;
        %start S;
        %allow empty_terminal_set(S);
        S: b'a' [^b'\x00'-b'\xff'] | b'b' b'c';
    }

    #[test]
    fn empty_set_is_distinct_from_unavailable() {
        use rusty_lr::parser::terminalclass::TerminalClass;
        let mut ctx = SContext::new();
        ctx.feed_location(b'a', 2..3).unwrap();
        assert!(TerminalClasses::EMPTY_FALLBACK.is_some());
        assert!(ctx.expected_token().0.is_empty());
        assert!(!ctx.can_accept() && !(0..=u8::MAX).any(|b| ctx.can_feed(&b)));
        ctx.reset();
        let err = ctx
            .parse_with_locations([(b'a', 2..3), (b'!', 4..6)])
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(err.location, 4..6);
        assert!(err.expected.unwrap().is_empty());
        ctx.reset();
        ctx.feed_location(b'b', 0..1).unwrap();
        let err = ctx
            .accept_location(8..8)
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(err.location, 8..8);
        assert!(err.expected_token_str().unwrap().eq(["b'c'"]));
    }
}

mod parked {
    rusty_lr::lr1! {
        %tokentype char;
        %optimize none;
        %start S;
        %merge M;
        %error &'static str;
        %allow reduce_reduce_conflict('x');
        S: M ';' 'z' | 'r' error 'z';
        M: A 'x' 'a' | B 'x' 'b'
         | A 'x' 'p' error 'f' | B 'x' 'p' 'c'
         | A 'x' 't' 'd' | B 'x' 't' Reject error 'e';
        Reject: "" { if true { return Err("recovery"); } } | 'y';
        A: 's';
        B: 's';
    }

    #[test]
    fn a_parked_action_rejection_replaces_the_original_syntax_failures() {
        let mut ctx = SContext::new();
        for ch in "sxt".chars() {
            ctx.feed(ch).unwrap();
        }
        assert!(ctx.checkpoint_count() > 0);
        let err = ctx.feed('!').unwrap_err().into_syntax().unwrap();
        assert_eq!(err.branch_errors.len(), 1);
        assert_eq!(
            err.branch_errors[0].reduce_action_error(),
            Some(&"recovery")
        );
        assert!(err.expected.is_none());
    }

    #[test]
    fn failed_parked_recovery_candidates_are_scoped_to_one_position() {
        let mut ctx = SContext::new();
        ctx.feed('s').unwrap();
        ctx.feed('x').unwrap();
        assert!(ctx.checkpoint_count() > 0);
        let expected = ctx.expected_token().0;
        assert_eq!(ctx.try_expected_token().unwrap().0, expected);
        let err = ctx.feed('!').unwrap_err().into_syntax().unwrap();
        assert_eq!(err.branch_errors.len(), 2);
        assert_eq!(err.expected.unwrap(), expected);

        // B cannot unwind after p. A recovers, so B's c must not leak
        // into a later failure in the very same call to feed_many.
        ctx.reset();
        for token in "sxp".chars() {
            ctx.feed(token).unwrap();
        }
        let err = ctx.feed_many("!f;?").unwrap_err().into_syntax().unwrap();
        assert_eq!(err.input_index, 6);
        assert!(err.expected_token_str().unwrap().eq(["'z'"]));
    }
}

mod forced {
    use std::cell::Cell;
    thread_local! { static CALLS: Cell<usize> = const { Cell::new(0) }; }
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        S: 'p' A 'a' | 'p' A 'b' | 'p' B 'c' | 'q' A 'a' | 'q' B 'b';
        A: 'x' %dprec 1;
        B: 'x' %dprec 2 { CALLS.set(CALLS.get()+1); };
    }

    #[test]
    fn caller_specific_priority_preserves_the_original_lookaheads() {
        CALLS.set(0);
        // A higher priority in another caller must not discard A on 'b'.
        SContext::new().parse("pxb").unwrap();
        assert_eq!(CALLS.get(), 0);
        let err = SContext::new()
            .parse("qxc")
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(err.input_index, 2);
        assert!(err.expected_token_str().unwrap().eq(["'a'", "'b'"]));
        assert_eq!(CALLS.get(), 0);
        SContext::new().parse("qxb").unwrap();
        assert_eq!(CALLS.get(), 1);
    }
}

mod alternatives {
    use std::cell::Cell;
    thread_local! { static CALLS: Cell<usize> = const { Cell::new(0) }; }

    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %allow reduce_reduce_conflict($);
        S: A | B;
        A: 'a' { CALLS.set(CALLS.get()+1); };
        B: 'a' { CALLS.set(CALLS.get()+1); };
    }

    #[test]
    fn parse_all_detaches_without_probing_later_results() {
        CALLS.set(0);
        let calls = &CALLS;
        let mut ctx = SContext::new();
        let mut results = ctx.parse_all("a").unwrap();
        assert_eq!(calls.get(), 1);
        ctx.reset();
        results.next().unwrap().unwrap();
        assert_eq!(calls.get(), 1);
        results.next().unwrap().unwrap();
        assert_eq!(calls.get(), 2);
        assert!(results.next().is_none());
    }
}

// Recovery must not mix a failed attempt with failures from later tokens.
// A merge parks the alternatives in reverse order before trying the leader.
macro_rules! recovery_order {
    ($module:ident, $($merge:tt)*) => {
        mod $module {
            rusty_lr::lr1! {
                %tokentype char;
                %start S;
                %optimize none;
                %allow reduce_reduce_conflict('x');
                $($merge)*
                S: M ';';
                M: A 'x' 'a' | B 'x' 'b' | C 'x' 'c'
                    | A 'x' 'p' 'a' | B 'x' 'p' error 'f' | C 'x' 'p' 'c';
                A: 's'; B: 's'; C: 's';
            }

            #[test]
fn exhausted_recovery_reports_each_path() {
                let mut ctx = SContext::new();
                for ch in "sx".chars() {
                    ctx.feed(ch).unwrap();
                }
                let before = ctx.expected_token().0;
                let err = ctx.feed('!').unwrap_err().into_syntax().unwrap();
assert_eq!(err.branch_errors.len(),3);
                assert_eq!(err.expected.unwrap(), before);
                assert!(ctx.is_invalid());
                ctx.debug_check();
            }

            #[test]
            fn only_failures_at_the_reported_position_contribute() {
                let mut ctx = SContext::new();
                for ch in "sxp!".chars() {
                    ctx.feed(ch).unwrap();
                }
                ctx.debug_check();
                let err = ctx.accept().unwrap_err().into_syntax().unwrap();
                assert_eq!(err.input_index, 4);
                assert!(err.expected_token_str().unwrap().eq(["'f'"]));
            }
        }
    };
}
recovery_order!(lazy_recovery,);
recovery_order!(merge_recovery, %merge M;);
