#![cfg(all(feature = "derive", feature = "repair"))]

use rusty_lr::parser::nondeterministic::TokenEdit::{Delete, Insert};

mod calls {
    use super::*;
    use std::ops::Range;

    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %start Call;
        Call: Word '(' $sep(Word, ',') ')' ';';
        Word: ['a'-'z' 'π']+;
    }

    #[test]
    fn check_the_entire_suffix_and_eof_before_feeding() {
        let mut ctx = CallContext::new(());
        let prefix = "add(π,x";
        ctx.feed_many_with_locations(prefix.char_indices().map(|(i, c)| (c, i..i + c.len_utf8())))
            .unwrap();
        let choices = [',', ')', ';'];
        assert_eq!(ctx.cfg_repairs(&[';'], &choices), [Insert(&')')]);
        assert!(ctx.cfg_repairs(&[';', '!'], &choices).is_empty());
        assert!(ctx.cfg_repairs(&[], &choices).is_empty());
        // A viable lookahead suppresses suggestions even with an error later.
        assert!(ctx.cfg_repairs(&[')', '!'], &choices).is_empty());
        let end = prefix.len();
        ctx.feed_location(')', end..end).unwrap();
        assert_eq!(ctx.cfg_repairs(&[], &choices), [Insert(&';')]);
        ctx.feed_location(';', end..end + 1).unwrap();
        assert!(ctx.cfg_repairs(&[], &choices).is_empty());
        assert_eq!(ctx.cfg_repairs(&['界'], &choices), [Delete]);
        let err = ctx.feed_location('界', end + 1..end + 4).unwrap_err();
        assert_eq!(err.input_index(), Some(prefix.chars().count() + 2));
        assert_eq!(err.location(), Some(&(end + 1..end + 4)));
        assert!(ctx.cfg_repairs(&['界'], &choices).is_empty());
        ctx.reset(());
        ctx.feed_many("add(π,").unwrap();
        assert_eq!(ctx.cfg_repairs(&[',', 'x', ')', ';'], &choices), [Delete]);
        ctx.parse("x);").unwrap();
        assert!(ctx.cfg_repairs(&['!'], &choices).is_empty());
    }
}

mod branches {
    use super::*;
    use std::{cell::RefCell, rc::Rc};

    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %optimize none;
        %allow reduce_reduce_conflict('p');
        %userdata Rc<RefCell<Vec<char>>>;
        %error &'static str;
        S: A 'p' 'a' '!' | B 'p' 'b' '!' | C 'p' 'c' '!'
         | 'd' { data.borrow_mut().push('D'); if true { return Err("at EOF"); } };
        A: 's' { data.borrow_mut().push('A'); };
        B: 's' { data.borrow_mut().push('B'); };
        C: 's' { data.borrow_mut().push('C'); if true { return Err("reject"); } };
    }

    #[test]
    fn semantic_rejection_is_not_a_blocked_lookahead() {
        let calls = Rc::new(RefCell::new(Vec::new()));
        let mut ctx = SContext::new(calls.clone());
        ctx.feed('d').unwrap();
        assert!(ctx.cfg_repairs(&[], &['!']).is_empty());
        assert!(calls.borrow().is_empty());
        let err = ctx.accept().unwrap_err();
        assert!(err.action_errors().copied().eq(["at EOF"]));
        assert_eq!(*calls.borrow(), ['D']);
        assert!(ctx.cfg_repairs(&['!'], &[]).is_empty());
    }

    #[test]
    fn saved_branches_are_simulated_without_running_actions() {
        let calls = Rc::new(RefCell::new(Vec::new()));
        let mut ctx = SContext::new(calls.clone());
        ctx.feed_many("sp").unwrap();
        assert_eq!(*calls.borrow(), ['A']);
        let checkpoints = ctx.checkpoint_count();
        assert!(checkpoints > 0);
        let choices = ['c', 'a', 'b', 'a'];
        assert_eq!(
            ctx.cfg_repairs(&['!'], &choices),
            choices.each_ref().map(Insert)
        );
        // Even a checkpoint that will reject during replay is CFG-viable.
        assert!(ctx.cfg_repairs(&['c', '!'], &choices).is_empty());
        assert_eq!(ctx.checkpoint_count(), checkpoints);
        assert_eq!(*calls.borrow(), ['A']);
        ctx.debug_check();
        let err = ctx.parse("c!").unwrap_err();
        // C rejects the buffered 'p', before the reported failure on 'c'.
        assert_eq!(err.input_index(), Some(2));
        assert!(err.action_errors().next().is_none());
        assert_eq!(*calls.borrow(), ['A', 'B', 'C']);
        assert!(ctx.cfg_repairs(&['!'], &choices).is_empty());
    }
}

mod custom {
    use super::*;

    #[derive(Debug, PartialEq)]
    pub enum Token {
        Name(String),
        End,
        Extra,
    }
    impl Clone for Token {
        fn clone(&self) -> Self {
            panic!("a query must borrow tokens")
        }
    }

    rusty_lr::lr1! {
        %tokentype Token;
        %token name Token::Name(_);
        %token end Token::End;
        %start S;
        S: name end | [^name end] end | ;
    }

    #[test]
    fn preserve_concrete_tokens_even_in_the_same_class_or_fallback() {
        let ctx = SContext::new(());
        let names = [
            Token::Name("x".into()),
            Token::End,
            Token::Name("y".into()),
            Token::Extra,
        ];
        let edits = ctx.try_cfg_repairs(&[Token::End], &names).unwrap();
        drop(ctx);
        assert_eq!(
            edits,
            [
                Delete,
                Insert(&names[0]),
                Insert(&names[2]),
                Insert(&names[3])
            ]
        );
    }
}

mod recovery {
    use super::*;

    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %userdata bool;
        %optimize none;
        %allow reduce_reduce_conflict(error);
        S: 'x' ';' | A error ';' { *data = true; } | B error '!' 'b';
        A: 'x';
        B: 'x';
    }

    #[test]
    fn suggestions_do_not_start_or_replace_panic_recovery() {
        let mut ctx = SContext::new(false);
        ctx.feed('x').unwrap();
        assert!(ctx.can_panic());
        assert_eq!(ctx.cfg_repairs(&['!', ';'], &[';']), [Delete]);
        assert!(ctx.cfg_repairs(&['!', '?', ';'], &[';']).is_empty());
        assert!(!ctx.userdata());
        ctx.feed('!').unwrap();
        // Recovery through A absorbed '!', while B can retry and shift it.
        assert_eq!(ctx.checkpoint_count(), 1);
        assert_eq!(
            ctx.cfg_repairs(&[], &[';', 'b']),
            [Insert(&';'), Insert(&'b')]
        );
        assert_eq!(ctx.checkpoint_count(), 1);
        assert!(ctx.parse(";").unwrap().1);
    }
}

mod oracle {
    use super::*;

    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        %allow reduce_reduce_conflict(b'p');
        S: A b'p' b'a' b'x'* b'!' | B b'p' b'b' b'x'* b'!' | b"abcdef" b'x'* b'!';
        A: b's';
        B: b's';
    }

    #[test]
    fn edits_match_real_parses_across_chains_folds_and_forks() {
        let choices = b"spabcdefx!";
        for prefix in ["", "s", "sp", "abc", "abcdef", "abcdefxxx"] {
            let mut ctx = SContext::new(());
            ctx.feed_many(prefix).unwrap();
            for suffix in [
                "", "!", "a!", "b!", "pax!", "x!", "xx!", "ef!", "efx", "?!", "?x!", "??!",
            ] {
                let rest = suffix.as_bytes();
                let accepts = |input: &[u8]| ctx.try_clone().unwrap().parse(input).is_ok();
                let mut expected = Vec::new();
                let mut probe = ctx.try_clone().unwrap();
                let blocked = match rest.first() {
                    Some(&token) => probe.feed(token).is_err(),
                    None => probe.accept().is_err(),
                };
                if blocked {
                    if !rest.is_empty() && accepts(&rest[1..]) {
                        expected.push(Delete);
                    }
                    for token in choices {
                        if accepts(&[std::slice::from_ref(token), rest].concat()) {
                            expected.push(Insert(token));
                        }
                    }
                }
                assert_eq!(
                    ctx.cfg_repairs(rest, choices),
                    expected,
                    "{prefix} | {suffix}"
                );
            }
        }
    }
}
