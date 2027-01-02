#![cfg(feature = "derive")]

use rusty_lr::parser::Parser as _;
use rusty_lr::parser::table::ParserTables as _;
use std::cell::RefCell;

thread_local! { static CALLS: RefCell<Vec<char>> = const { RefCell::new(Vec::new()) }; }

fn visit(c: char) {
    CALLS.with_borrow_mut(|v| v.push(c));
}

// The 'a' and 'p' contexts differ only at EOF. The eager driver must
// distinguish 'b', and resolving priority again would lose ace and bcd.
macro_rules! paired {
    ($name:ident, $($options:tt)*) => {
        mod $name {
            rusty_lr::lr1! {
                $($options)*
                %tokentype char;
                %start S;
                %error &'static str;
                %deny conflicts;
                S(u16): 'a' r=R 'd' { r } | 'b' r=R 'e' { r }
                    | 'p' r=R 'd' { r } | 'p' r=R { r }
                    | 'a' A 'd' {{1}} | 'b' A 'e' {{2}}
                    | 'a' B 'e' {{3}} | 'b' B 'd' {{4}};
                R(u16): 'x' r=R { crate::visit('r'); r+1 }
                       | 'x' { crate::visit('x'); 10 }
                       // Recursive successors keep the original LR builder
                       // from sharing the completed rows before this pass.
                       | 'x' 'z' r=R { r+1 }
                       | 'x' 'z' {{20}}
                       | 'y' r=R { r+1 }
                       | y='y' { crate::visit(y); if y == 'y' { return Err("rejected"); } 30 };
                A: 'c' %dprec 2;
                B: 'c' %dprec 1;
            }
        }
    };
}

paired!(reference, %optimize none;);
paired!(balanced,);
paired!(speed, %optimize speed;);
paired!(size, %optimize size;);

#[test]
fn eager_drivers_preserve_priority_and_do_not_run_dead_actions() {
    assert!(!reference::Parser::PLAN_REDUCTIONS);
    macro_rules! check {
        ($name:ident) => {{
            use $name::{Parser, SContext};
            assert!(!Parser::PLAN_REDUCTIONS && !Parser::HAS_CONFLICTS);
            assert!(
                Parser::get_tables().state_count() < reference::Parser::get_tables().state_count()
            );
            for (word, answer) in [("acd", 1), ("bce", 2), ("ace", 3), ("bcd", 4)] {
                assert_eq!(SContext::new().parse(word).unwrap(), answer);
            }
            for (word, answer) in [("px", 10), ("pxd", 10), ("pxxz", 21)] {
                assert_eq!(SContext::new().parse(word).unwrap(), answer);
            }
            let _ = CALLS.take();
            for word in ["ax", "ay", "bx", "pxe", "pye"] {
                let err = SContext::new()
                    .parse(word)
                    .unwrap_err()
                    .into_syntax()
                    .unwrap();
                assert!(
                    err.branch_errors
                        .iter()
                        .all(|e| e.reduce_action_error().is_none())
                );
                assert!(CALLS.take().is_empty(), "unexpected action on {word}");
            }
            for (prefix, bad, good) in [("a", 'e', 'd'), ("b", 'd', 'e')] {
                for len in [0, 1, 5, 33, 256] {
                    for last in ["x", "xz", "y"] {
                        let body = format!("{prefix}{}{last}", "x".repeat(len));
                        let mut original = reference::SContext::new();
                        original.feed_many(body.as_str()).unwrap();
                        let (terms, nonterms) = original.expected_token_str();
                        let expected: Vec<_> = terms.collect();
                        let expected_nonterms: Vec<_> = nonterms.collect();
                        let _ = CALLS.take();
                        let mut ctx = SContext::new();
                        for ch in body.chars() {
                            ctx.feed(ch).unwrap();
                        }
                        let (terms, nonterms) = ctx.expected_token_str();
                        assert_eq!(terms.collect::<Vec<_>>(), expected);
                        assert_eq!(nonterms.collect::<Vec<_>>(), expected_nonterms);
                        assert!(!ctx.can_feed(&bad));
                        let failure = ctx.feed(bad).unwrap_err().into_syntax().unwrap();
                        assert_eq!(failure.input_index, body.len());
                        assert!(
                            CALLS.take().is_empty(),
                            "unexpected action on {body}{bad}: {failure:?}"
                        );
                        assert_eq!(
                            failure.expected_token_str().unwrap().collect::<Vec<_>>(),
                            expected,
                            "{body}{bad}"
                        );
                        let bad_word = format!("{body}{bad}");
                        let failure = SContext::new()
                            .parse(bad_word.as_str())
                            .unwrap_err()
                            .into_syntax()
                            .unwrap();
                        assert_eq!(failure.input_index, body.len());
                        assert!(
                            CALLS.take().is_empty(),
                            "unexpected action on {body}{bad}: {failure:?}"
                        );
                        assert_eq!(
                            failure.expected_token_str().unwrap().collect::<Vec<_>>(),
                            expected,
                            "{body}{bad}"
                        );
                        let word = format!("{body}{good}");
                        let base = reference::SContext::new().parse(word.as_str()).ok();
                        let trace = CALLS.take();
                        assert_eq!(SContext::new().parse(word.as_str()).ok(), base);
                        assert_eq!(CALLS.take(), trace);
                        if last == "y" {
                            assert!(base.is_none());
                        } else {
                            assert_eq!(base, Some(len as u16 + if last == "x" { 10 } else { 20 }));
                        }
                    }
                }
            }
        }};
    }
    check!(balanced);
    check!(speed);
    check!(size);
}

mod recovered {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %location std::ops::Range<usize>;
        %error &'static str;
        S(usize): 'a' R 'd' {{1}} | 'b' R 'e' {{2}} | 'a' error 'e' { @error.start };
        R: 'x' R | c='x' { crate::visit(c); if c == 'x' { return Err("rejected"); } };
    }
}

#[test]
fn syntax_miss_recovers_from_the_original_prefix_and_rejection_stays_semantic() {
    assert!(!recovered::Parser::PLAN_REDUCTIONS && recovered::Parser::ERROR_USED);
    let mut ctx = recovered::SContext::new();
    let run = |s: &'static str| s.chars().enumerate().map(|(i, c)| (c, i..i + 1));
    assert_eq!(ctx.parse_with_locations(run("axxxe")).unwrap(), 1);
    assert!(CALLS.take().is_empty());
    ctx.reset();
    let err = ctx
        .parse_with_locations(run("axxxd"))
        .unwrap_err()
        .into_syntax()
        .unwrap();
    assert!(
        err.branch_errors
            .iter()
            .any(|e| e.reduce_action_error() == Some(&"rejected"))
    );
    assert_eq!(CALLS.take(), ['x']);
}

mod alternatives {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %error &'static str;
        %allow reduce_reduce_conflict('!');
        S(u8): 'a' R 'd' {{1}} | 'b' R 'e' {{2}}
            | A '!' Tail {{0}} | B '!' Tail {{7}} | C '!' Tail {{7}};
        Tail: | "01234567";
        R: 'x' R | 'x' { crate::visit('x'); };
        A: c='w' { crate::visit('A'); if c == 'w' { return Err("reject"); } };
        B: 'w' { crate::visit('B'); };
        C: 'w' { crate::visit('C'); };
    }
}

#[test]
fn separate_conflict_keeps_lazy_order_rejection_and_duplicates() {
    assert!(!alternatives::Parser::PLAN_REDUCTIONS && alternatives::Parser::HAS_CONFLICTS);
    let mut ctx = alternatives::SContext::new();
    let mut answers = ctx.parse_all("w!").unwrap();
    assert_eq!(answers.next().unwrap().unwrap(), 7);
    assert_eq!(CALLS.take(), ['A', 'B']);
    assert_eq!(answers.next().unwrap().unwrap(), 7);
    assert_eq!(CALLS.take(), ['C']);
    assert!(answers.next().is_none());
    drop(answers);
    ctx.reset();
    assert_eq!(ctx.parse("w!").unwrap(), 7);
    assert_eq!(CALLS.take(), ['A', 'B']);
    let word = "w!01234567";
    for split in 0..=word.len() {
        ctx.reset();
        let (prefix, suffix) = word.split_at(split);
        ctx.feed_many(prefix).unwrap();
        let mut answers = ctx.parse_all(suffix).unwrap();
        assert_eq!(answers.next().unwrap().unwrap(), 7);
        assert_eq!(CALLS.take(), ['A', 'B'], "split at {split}");
        assert_eq!(answers.next().unwrap().unwrap(), 7);
        assert_eq!(CALLS.take(), ['C'], "split at {split}");
        assert!(answers.next().is_none());
    }
}

#[cfg(feature = "witness")]
#[test]
fn witnesses_follow_live_actions_without_replaying_rust() {
    use rusty_lr::parser::nondeterministic::WitnessError;
    let mut ctx = alternatives::SContext::new();
    let mut first_only = ctx.parse_all_with_witness("w!").unwrap();
    assert_eq!(CALLS.take(), ['A', 'B']);
    let first = first_only.next().unwrap().unwrap();
    assert_eq!(first.value, 7);
    assert_eq!(
        first.witness.to_string(),
        r#"{"version":1,"start":0,"slots":[1]}"#
    );
    drop(first_only);
    assert!(CALLS.take().is_empty());

    let word = "w!01234567";
    for split in 0..=word.len() {
        ctx.reset();
        ctx.begin_witness().unwrap();
        let (prefix, suffix) = word.split_at(split);
        ctx.feed_many(prefix).unwrap();
        ctx.feed_many("").unwrap();
        let mut answers = ctx.parse_all_with_witness(suffix).unwrap();
        ctx.reset();
        let first = answers.next().unwrap().unwrap();
        assert_eq!(first.value, 7);
        assert_eq!(first.witness.slots, [1]);
        assert_eq!(CALLS.take(), ['A', 'B'], "split at {split}");
        let second = answers.next().unwrap().unwrap();
        assert_eq!(second.value, 7);
        assert_eq!(second.witness.slots, [2]);
        assert_eq!(CALLS.take(), ['C']);
        assert!(answers.next().is_none());
    }
    ctx.feed('w').unwrap();
    assert!(matches!(
        ctx.begin_witness(),
        Err(WitnessError::MissingPrefix)
    ));
    assert!(matches!(
        recovered::SContext::new().begin_witness(),
        Err(WitnessError::Recovery)
    ));
    assert!(matches!(
        semantic_merge::SContext::new().begin_witness(),
        Err(WitnessError::Merge)
    ));
}

#[cfg(feature = "witness")]
mod strict {
    use rusty_lr::parser::nondeterministic::WitnessError;
    use std::error::Error;

    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %allow reduce_reduce_conflict('!');
        S(u8): 'a' error 'b' {{ 0 }} | 'a' 'b' {{ 1 }}
             | A '!' error 'b' {{ 2 }} | B '!' error 'b' {{ 3 }}
             | A '!' 'x' {{ 4 }} | B '!' 'x' {{ 5 }};
        A: 'w';
        B: 'w';
    }

    mod merged {
        rusty_lr::lr1! {
            %tokentype char;
            %start T;
            %merge T { lhs + rhs };
            T(usize): 'a' {{1}} | error 'a' {{2}};
        }
    }

    #[test]
    fn strict_recording_never_repairs_a_word_and_reset_restores_recovery() {
        assert!(matches!(
            merged::TContext::new().begin_witness(),
            Err(WitnessError::Merge)
        ));
        for word in ["a?b", "w!?b"] {
            let mut ctx = SContext::new();
            ctx.begin_strict_witness().unwrap();
            let err = ctx.parse_with_witness(word).unwrap_err();
            let WitnessError::Parse(inner) = &err else {
                panic!("expected a syntax error");
            };
            assert_eq!(err.to_string(), inner.to_string());
            assert_eq!(
                err.source().map(ToString::to_string),
                inner.source().map(ToString::to_string)
            );
            ctx.reset();
            assert!(matches!(ctx.begin_witness(), Err(WitnessError::Recovery)));
            assert!(ctx.parse(word).is_ok());
        }
        let mut ctx = SContext::new();
        ctx.begin_strict_witness().unwrap();
        ctx.feed_many("w!").unwrap();
        // Single feeds cannot prune either branch by previewing '?'.
        let mut broken = ctx.try_clone().unwrap();
        let mut second = ctx.try_clone().unwrap();
        assert!(second.try_discard_branch().unwrap());
        let error = broken.feed('?').unwrap_err().into_syntax().unwrap();
        assert_eq!(error.input_index, 2);
        assert_eq!(second.parse_with_witness("x").unwrap().value, 5);
        let results = ctx
            .parse_all_with_witness("x")
            .unwrap()
            .map(|a| {
                let a = a.unwrap();
                (a.value, a.witness.slots)
            })
            .collect::<Vec<_>>();
        assert_eq!(results, [(4, vec![0]), (5, vec![1])]);
        let mut ctx = SContext::new();
        ctx.feed('a').unwrap();
        assert!(matches!(
            ctx.begin_witness(),
            Err(WitnessError::MissingPrefix)
        ));
        assert!(matches!(
            ctx.begin_strict_witness(),
            Err(WitnessError::MissingPrefix)
        ));
    }
}

mod nullable {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %start Bare;
        S(usize): 'a' n=R 'd' { n } | 'b' n=R 'e' { n };
        Bare(usize): R;
        R(usize): 'x' n=R { n+1 } | { crate::visit('0'); 0 };
    }
}

#[test]
fn empty_reduction_checks_the_exposed_caller_including_eof() {
    assert!(!nullable::Parser::PLAN_REDUCTIONS);
    for depth in [1, 2, 9, 32, 257] {
        let body = "x".repeat(depth);
        let mut bare = nullable::BareContext::new();
        bare.feed_many(body.as_str()).unwrap();
        assert!(bare.can_accept());
        assert!(!bare.can_feed(&'d') && !bare.can_feed(&'e'));
        assert!(CALLS.take().is_empty());
        assert_eq!(bare.accept().unwrap(), depth);
        assert_eq!(CALLS.take(), ['0']);
        for (head, good, bad) in [('a', 'd', 'e'), ('b', 'e', 'd')] {
            let mut ctx = nullable::SContext::new();
            let prefix = format!("{head}{body}");
            ctx.feed_many(prefix.as_str()).unwrap();
            assert!(ctx.can_feed(&good));
            assert!(!ctx.can_feed(&bad));
            assert!(!ctx.can_accept());
            assert!(ctx.accept().is_err());
            assert!(CALLS.take().is_empty());
            ctx.reset();
            assert!(ctx.parse(format!("{prefix}{bad}").as_str()).is_err());
            assert!(CALLS.take().is_empty());
            ctx.reset();
            assert_eq!(
                ctx.parse(format!("{prefix}{good}").as_str()).unwrap(),
                depth
            );
            assert_eq!(CALLS.take(), ['0']);
        }
    }
}

// Reducing the last atom reaches a shared operator row through a goto.
// The compiled prefix may have consumed the atom before it hands the
// delimiter to the direct loop. Its action must never be replayed.
mod precedence {
    rusty_lr::lr1! {
        %optimize speed;
        %tokentype char;
        %start Expr;
        %error &'static str;
        %left '+' '-';
        %left '*' '/';
        %precedence UNARY;
        WS: ' '*!;
        Atom(u16): WS 'n' WS { crate::visit('n'); 1 };
        Expr(u16): Atom { Atom }
            | WS '(' e=Expr ')' WS { e }
            | a=Expr '+' b=Expr {
                crate::visit('+');
                if b == 1 { return Err("operator"); }
                a+b
            }
            | a=Expr '-' b=Expr { a+b }
            | a=Expr '*' b=Expr { a+b }
            | a=Expr '/' b=Expr { a+b }
            | WS '-' e=Expr %prec UNARY { e };
    }
}

#[test]
fn an_existing_reduction_can_enter_an_operator_cell_without_replay() {
    use precedence::{ExprContext, Parser};
    use rusty_lr::parser::semantic_value::SemanticValue as _;
    assert!(!Parser::PLAN_REDUCTIONS);
    assert!(precedence::Data::COMPILED_BATCH);
    for (word, accepted, plus) in [
        ("n+n)", false, false),
        ("(n+n", false, false),
        ("(n+n)", false, true),
        ("n+n", false, true),
        ("(n+n*n)", true, true),
    ] {
        for split in 0..=word.len() {
            let mut ctx = ExprContext::new();
            let (a, b) = word.split_at(split);
            let result = ctx.feed_many(a).and_then(|_| ctx.parse(b));
            let trace = CALLS.take();
            assert_eq!(result.is_ok(), accepted, "{word} at {split}");
            if let Err(f) = result {
                let failure = f.into_syntax().unwrap();
                assert_eq!(
                    failure
                        .branch_errors
                        .iter()
                        .any(|e| e.reduce_action_error() == Some(&"operator")),
                    plus,
                    "{word} at {split}"
                );
            }
            assert_eq!(
                trace.iter().filter(|&&c| c == '+').count(),
                usize::from(plus)
            );
            let atoms = trace.iter().filter(|&&c| c == 'n').count();
            // The planner can skip the last atom on an impossible path.
            assert!(atoms <= word.matches('n').count());
            if plus {
                assert_eq!(atoms, word.matches('n').count());
            }
        }
    }
}

mod semantic_merge {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %merge R { lhs + rhs };
        S(u16): 'a' r=R 'd' { r } | 'b' r=R 'e' { r };
        R(u16): 'x' r=R { r+1 } | 'x' {{1}};
    }
}

#[test]
fn semantic_merge_keeps_the_original_stack_identities() {
    assert!(!semantic_merge::Parser::PLAN_REDUCTIONS);
    assert_eq!(semantic_merge::SContext::new().parse("axxd").unwrap(), 2);
}

mod discarded {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        S(u8): 'a' A 'd' 'x' {{1}} | 'a' B 'd' 'y' {{2}}
             | 'b' A 'e' 'x' {{3}} | 'b' B 'd' 'y' {{4}}
             | 'p' R 'd' {{5}} | 'q' R 'e' {{6}};
        A: 'c' %dprec 2;
        B: 'c' %dprec 1;
        R: 'r' R | 'r';
    }
}

#[test]
fn partial_merge_does_not_restore_a_discarded_reduction() {
    use discarded::{Parser, SContext};
    assert!(!Parser::PLAN_REDUCTIONS);
    for (word, answer) in [
        ("acdx", 1),
        ("bcex", 3),
        ("bcdy", 4),
        ("prrd", 5),
        ("qrre", 6),
    ] {
        assert_eq!(SContext::new().parse(word).unwrap(), answer);
    }
    assert!(SContext::new().parse("acdy").is_err());
}

mod scanner {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        %optimize speed;
        S(u8): b'a' W b'1' {{1}} | b'b' W b'2' {{2}} | b'c' W b'3' {{3}} | b'd' W b'4' {{4}}
             | b'e' W b'5' {{5}} | b'f' W b'6' {{6}} | b'g' W b'7' {{7}} | b'h' W b'8' {{8}};
        W: b'x' W | ;
    }
}

#[test]
fn ignored_byte_loops_keep_the_distinct_callers_and_class_boundaries() {
    use rusty_lr::parser::semantic_value::SemanticValue as _;
    assert!(scanner::Data::COMPILED_BATCH);
    for i in 0u8..8 {
        let mut ctx = scanner::SContext::new();
        ctx.feed(b'a' + i).unwrap();
        ctx.feed_many(&b"xx"[..]).unwrap();
        for &key in b"xx" {
            ctx.feed(key).unwrap();
        }
        for byte in [b'w', b'y', b'1' + (i + 1) % 8] {
            assert!(!ctx.can_feed(&byte));
            let err = ctx.clone().feed(byte).unwrap_err().into_syntax().unwrap();
            assert_eq!(err.input_index, 5);
        }
        ctx.feed(b'1' + i).unwrap();
        assert_eq!(ctx.accept().unwrap(), i + 1);
    }
}
