mod byte_fallback {
    use rusty_lr::parser::terminalclass::TerminalClass;

    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        %allow empty_terminal_set(S);
        S: b'a' [b'\x00'-b'\xff']
         | b'b' [^b'\x00'-b'\xff']
         | b'c' [^b'a']
         | b"def" [^b'\x00'-b'\xff'] b"gh";
    }

    #[test]
    fn expected_classes_have_a_concrete_byte() {
        for prefix in ["a", "b", "c", "def"] {
            let mut ctx = SContext::new();
            ctx.feed_many(prefix).unwrap();
            let mut reachable = Vec::new();
            for byte in 0..=u8::MAX {
                let viable = ctx.try_clone().unwrap().feed(byte).is_ok();
                assert_eq!(ctx.can_feed(&byte), viable);
                if viable {
                    reachable.push(TerminalClasses::from_term(&byte));
                }
            }
            reachable.sort_unstable();
            reachable.dedup();
            assert_eq!(ctx.expected_token().0, reachable, "{prefix}");
            assert!(
                ctx.expected_token_str()
                    .0
                    .eq(reachable.iter().map(TerminalClass::as_str))
            );
        }
    }
}

mod merged_byte_fallback {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        // Declare Z separately so it can merge with the fallback.
        %allow unused_terminals(b'Z');
        S: [^b'\x00'-b'Y' b'['-b'\xff'];
    }

    #[test]
    fn merged_class_keeps_its_explicit_byte() {
        let mut ctx = SContext::new();
        assert!(ctx.expected_token_str().0.eq(["b'Z'"]));
        ctx.parse([b'Z']).unwrap();
    }
}

mod scalar_fallback {
    rusty_lr::lr1! {
        %tokentype char;
        %optimize none;
        %start S;
        %allow empty_terminal_set(S);
        S: 'x' | 'x' [^'\0'-'\u{d7ff}' '\u{e000}'-'\u{10ffff}']
         | 'y' ['\0'-'\u{10ffff}'];
    }

    #[test]
    fn surrogates_are_not_possible_inputs() {
        let mut ctx = SContext::new();
        ctx.feed('x').unwrap();
        assert!(ctx.expected_token_str().0.eq(["eof"]));
        ctx.accept().unwrap();
        for boundary in ['\u{d7ff}', '\u{e000}', char::MAX] {
            ctx.reset();
            ctx.parse(['y', boundary]).unwrap();
        }
    }
}

mod last_scalar {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        S: [^'\0'-'\u{10fffe}'];
    }

    #[test]
    fn one_remaining_scalar_keeps_the_fallback() {
        let mut ctx = SContext::new();
        assert!(ctx.expected_token_str().0.eq(["<Others>"]));
        ctx.parse([char::MAX]).unwrap();
    }
}

mod named_fallback {
    #[derive(Clone, Debug)]
    pub enum Token {
        A,
        B,
        C,
    }

    rusty_lr::lr1! {
        %tokentype Token;
        %token r#type Token::A;
        %token b Token::B;
        %start S;
        S: r#type | b [^r#type b];
    }

    #[test]
    fn fallback_uses_the_public_label() {
        let mut ctx = SContext::new();
        assert!(ctx.expected_token_str().0.any(|t| t == "r#type"));
        ctx.parse([Token::A]).unwrap();
        ctx.reset();
        ctx.feed(Token::B).unwrap();
        assert!(ctx.expected_token_str().0.eq(["<Others>"]));
        let class = ctx.expected_token().0[0];
        assert_eq!(format!("{class}"), "<Others>");
        assert_eq!(format!("{class:?}"), "<Others>");
        ctx.parse([Token::C]).unwrap();
    }
}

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
        let mut ctx = SContext::new();
        ctx.feed('x').unwrap();
        let (terms, _) = ctx.expected_token_str();
        assert_eq!(terms.collect::<Vec<_>>(), ["'a'", "'b'"]);
        for token in ['a', 'b'] {
            assert!(ctx.can_feed(&token));
            ctx.try_clone().unwrap().parse([token]).unwrap();
        }
        assert!(!ctx.can_accept());
    }
}

mod caller_priorities {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        S: 'p' A 'a' | 'p' A 'b' | 'p' B 'c' | 'q' A 'a' | 'q' B 'b';
        A: 'x' %dprec 1;
        B: 'x' %dprec 2;
    }

    #[test]
    fn a_reduction_must_lead_to_a_shift_on_its_own_lookahead() {
        use rusty_lr::parser::terminalclass::TerminalClass;
        for (prefix, allowed) in [("px", "abc"), ("qx", "ab")] {
            let mut ctx = SContext::new();
            ctx.feed_many(prefix).unwrap();
            let (terms, _) = ctx.expected_token();
            assert_eq!(
                terms,
                allowed
                    .chars()
                    .map(|t| TerminalClasses::from_term(&t))
                    .collect::<Vec<_>>()
            );
            for token in ['a', 'b', 'c'] {
                let viable = ctx.try_clone().unwrap().parse([token]).is_ok();
                assert_eq!(ctx.can_feed(&token), viable);
                assert_eq!(terms.contains(&TerminalClasses::from_term(&token)), viable);
            }
        }
    }
}

mod deep {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        S(usize): 'x' tail=S { tail + 1 } | 'x' {{ 1 }};
    }

    #[test]
    fn expected_eof_after_deep_right_recursion() {
        let mut ctx = SContext::new();
        let input = "x".repeat(20_000);
        ctx.feed_many(input.as_str()).unwrap();
        let (terms, _) = ctx.expected_token_str();
        assert_eq!(terms.collect::<Vec<_>>(), ["'x'", "eof"]);
        assert!(ctx.can_accept());
        assert_eq!(ctx.accept().unwrap(), input.len());
    }
}

mod checkpoint {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %allow reduce_reduce_conflict('x');
        S(usize): A R ';' 'a' {A} | B R ';' 'b' {B};
        A(usize): 's' {{1}} | 't' {{1}};
        B(usize): 's' {{2}} | 'u' {{2}};
        R: 'x' R | 'x';
    }

    #[test]
    fn replay_handles_deep_reductions_without_running_actions() {
        let mut ctx = SContext::new();
        ctx.feed('s').unwrap();
        for _ in 0..20_000 {
            ctx.feed('x').unwrap();
        }
        ctx.feed(';').unwrap();
        assert_eq!(ctx.checkpoint_count(), 1);
        assert!(ctx.can_feed(&'b'));
        assert!(ctx.can_feed(&'a'));
        assert!(!ctx.can_accept());
        let (terms, _) = ctx.expected_token_str();
        assert_eq!(terms.collect::<Vec<_>>(), ["'a'", "'b'"]);
        assert_eq!(ctx.checkpoint_count(), 1);
        ctx.debug_check();
        assert_eq!(ctx.parse("b").unwrap(), 2);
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
            let mut ctx = SContext::new();
            ctx.feed_many(prefix).unwrap();
            assert!(ctx.can_panic());
            ctx.feed('!').unwrap();
            assert_eq!(ctx.checkpoint_count(), 1);
            let (terms, _) = ctx.expected_token_str();
            assert_eq!(terms.collect::<Vec<_>>(), ["';'", "'b'"]);
            assert!(ctx.can_feed(&';'));
            assert!(ctx.can_feed(&'b'));
            assert!(!ctx.can_feed(&'!'));
            ctx.try_clone().unwrap().parse(";").unwrap();
            ctx.parse("b").unwrap();
        }
    }
}
