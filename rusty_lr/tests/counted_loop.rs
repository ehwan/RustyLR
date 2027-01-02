#![cfg(feature = "derive")]

use rusty_lr::parser::{Parser, semantic_value::SemanticValue, table::ParserTables};

mod field {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Field;
        Field(Vec<u8, $allocator>): xs=[b'0'-b'9']{2,128} b';'! { xs };
    }
}

#[test]
fn boundaries_survive_clones_chunks_and_eof() {
    let input: Vec<_> = (0..128).map(|i| b'0' + (i % 10) as u8).collect();
    let mut ctx = field::FieldContext::new();
    let mut height = 0;
    for n in 0..=128 {
        ctx.try_debug_check().unwrap();
        assert_eq!(ctx.can_feed(&b'5'), n < 128);
        assert_eq!(ctx.can_feed(&b';'), n >= 2);
        assert!(!ctx.can_accept());
        assert_eq!(ctx.clone().accept().unwrap_err().input_index(), Some(n));
        let mut branch = ctx.try_clone().unwrap();
        branch.feed_many([] as [u8; 0]).unwrap();
        if n < 2 {
            assert_eq!(branch.feed(b';').unwrap_err().input_index(), Some(n));
        } else {
            branch.feed_many(b";".iter().copied()).unwrap();
            let all = branch
                .accept_all()
                .unwrap()
                .collect::<Result<Vec<_>, _>>()
                .unwrap();
            assert_eq!(all, [&input[..n]]);
        }
        if n == 1 {
            height = ctx.state_stack().count();
        }
        if n > 0 {
            assert_eq!(ctx.state_stack().count(), height);
        }
        if n < 128 {
            if n % 2 == 0 {
                ctx.feed(input[n]).unwrap();
            } else {
                ctx.feed_many_with_locations([(input[n], Default::default())])
                    .unwrap();
            }
        }
    }
    assert_eq!(ctx.feed(b'9').unwrap_err().input_index(), Some(128));
    assert!(ctx.is_invalid());
    ctx.try_reset().unwrap();
    assert_eq!(ctx.parse(b"34;".as_slice()).unwrap(), b"34");
    assert!(field::Parser::get_tables().state_count() < 16);
}

mod prefix {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        S(Vec<u8, $allocator>): v=[b'0'-b'9']{5,256} b';'! {v};
    }
}

#[test]
fn a_compressed_prefix_resumes_and_preserves_different_digits() {
    let digits: Vec<_> = (0..256).map(|i| b'0' + (i % 10) as u8).collect();
    let mut ctx = prefix::SContext::new();
    for n in 0..=256 {
        assert!(!ctx.can_accept());
        assert_eq!(ctx.can_feed(&b'5'), n < 256);
        assert_eq!(ctx.can_feed(&b';'), n >= 5);
        let mut copy = ctx.try_clone().unwrap();
        if n < 5 {
            let mut short = ctx.try_clone().unwrap();
            assert_eq!(short.feed(b';').unwrap_err().input_index(), Some(n));
            copy.feed_many(&digits[n..5]).unwrap();
        }
        assert_eq!(copy.parse(b";").unwrap(), &digits[..n.max(5)]);
        if n < 256 {
            ctx.feed(digits[n]).unwrap();
        }
    }
    assert_eq!(ctx.feed(b'7').unwrap_err().input_index(), Some(256));
    assert!(prefix::Data::COMPILED_BATCH);
    assert!(!prefix::Parser::HAS_CHAINS);
    assert!(prefix::Parser::get_tables().state_count() < 12);
}

mod runtime {
    pub use rusty_lr::*;
    pub type DefaultLocation = core::ops::Range<usize>;
}

mod prefixed {
    rusty_lr::lr1! {
        %moduleprefix crate::runtime;
        %tokentype u8;
        %start S;
        S((Vec<u8, $allocator>, $location)): xs=[b'0'-b'9']{2,64} b';'! { (xs, @xs) };
    }
}

#[test]
fn a_runtime_prefix_can_supply_a_nontrivial_default_location() {
    let mut ctx = prefixed::SContext::new();
    ctx.feed_many_with_locations([(b'1', 3..4), (b'2', 7..8), (b';', 9..10)])
        .unwrap();
    assert_eq!(ctx.accept().unwrap(), (b"12".to_vec(), 3..8));
}

mod ignored {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        S: [b'0'-b'9']{17,32}! b';'!;
    }
}

#[test]
fn discarding_a_run_leaves_the_delimiter_and_first_excess_token_pending() {
    for digit in [b'0', b'7'] {
        let mut input = [digit; 34];
        for n in [0, 1, 2, 15, 16, 17, 18, 31, 32, 33] {
            input[n] = b';';
            for chunk in 0..=n {
                let mut ctx = ignored::SContext::new();
                let ok = ctx.feed_many(&input[..chunk]);
                if chunk > 32 {
                    assert_eq!(ok.unwrap_err().input_index(), Some(32));
                    continue;
                }
                ok.unwrap();
                assert_eq!(ctx.can_feed(&b';'), chunk >= 17);
                let result = ctx.parse(&input[chunk..=n]);
                if (17..=32).contains(&n) {
                    result.unwrap();
                } else {
                    assert_eq!(result.unwrap_err().input_index(), Some(n.min(32)));
                }
            }
            input[n] = digit;
        }
    }
}

mod scalars {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        S(Vec<char, $allocator>): xs=['α'-'ω' '한' '😉']{5,256} ';'! {xs};
    }
}

#[test]
fn a_multibyte_prefix_counts_scalars_across_chunks() {
    let mut ctx = scalars::SContext::new();
    ctx.feed_many("한😉α").unwrap();
    assert_eq!(
        ctx.try_clone()
            .unwrap()
            .parse("ω;")
            .unwrap_err()
            .input_index(),
        Some(4)
    );
    assert_eq!(ctx.parse("ωβ;").unwrap(), ['한', '😉', 'α', 'ω', 'β']);
    ctx.try_reset().unwrap();
    assert_eq!(
        ctx.parse("한😉αωβ;".chars()).unwrap(),
        ['한', '😉', 'α', 'ω', 'β']
    );
}

mod groups {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Groups;
        Groups(Vec<Vec<u8, $allocator>, $allocator>): rows=$sep(Row, b',', +) b';'! { rows };
        Row(Vec<u8, $allocator>): xs=[b'0'-b'9']{1,32} { xs };
    }
}

#[test]
fn separator_resets_the_field_and_keeps_the_order() {
    let input = b"10,9,12345678901234567890123456789012,3;";
    for k in 0..=input.len() {
        let mut ctx = groups::GroupsContext::new();
        ctx.feed_many(&input[..k]).unwrap();
        ctx.feed_many(&input[k..]).unwrap();
        assert_eq!(
            ctx.accept().unwrap(),
            [
                b"10".as_slice(),
                b"9",
                b"12345678901234567890123456789012",
                b"3"
            ]
        );
    }
    let mut ctx = groups::GroupsContext::new();
    assert_eq!(
        ctx.parse(b"12,;".as_slice()).unwrap_err().input_index(),
        Some(3)
    );
}

mod text {
    rusty_lr::lr1! {
        %tokentype char;
        %start Text;
        Text(Vec<char, $allocator>): s=['α'-'ω' '한' '😉']{2,32} ';'! {s};
    }
}

#[test]
fn count_unicode_scalars_and_report_the_logical_index() {
    let mut ctx = text::TextContext::new();
    assert_eq!(ctx.parse("ωβ😉한;").unwrap(), ['ω', 'β', '😉', '한']);
    ctx.reset();
    let text = "😉".repeat(33);
    let err = ctx.parse(text.as_str()).unwrap_err();
    assert_eq!(err.input_index(), Some(32));
}

mod reject {
    use std::cell::Cell;
    thread_local!(pub static CALLS:Cell<usize> = const{Cell::new(0)});
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        %error &'static str;
        S(Vec<u8, $allocator>): x=G b';'! {x};
        G(Vec<u8, $allocator>): xs=[b'0'-b'9']{2,128} {
            CALLS.set(CALLS.get()+1);
            if xs[0] == b'0' {return Err("zero")}
            xs
        };
    }
}

#[test]
fn queries_do_not_run_the_continuation() {
    let mut ctx = reject::SContext::new();
    ctx.feed_many(b"01".as_slice()).unwrap();
    assert!(ctx.can_feed(&b';'));
    let _ = ctx.expected_token_str();
    assert_eq!(reject::CALLS.get(), 0);
    let e = ctx.feed(b';').unwrap_err();
    assert_eq!(e.input_index(), Some(2));
    assert_eq!(e.action_errors().copied().collect::<Vec<_>>(), ["zero"]);
    assert_eq!(reject::CALLS.get(), 1);
    assert!(ctx.is_invalid());
}

mod split {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        %error &'static str;
        %allow shift_reduce_conflict(b'0'-b'9');
        S(usize): a=[b'0'-b'9']{2,128} [b'0'-b'9']{1,16}! {
            if a.len()==4 {return Err("skip")}
            a.len()
        };
    }
}

mod optional {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        S(Vec<u8, $allocator>): [b'0'-b'9']{0,128};
    }
}

#[test]
fn the_empty_path_and_the_loop_both_end_at_eof() {
    for n in [0, 1, 2, 3, 4, 127, 128, 129] {
        let input = vec![b'1'; n];
        let mut ctx = optional::SContext::new();
        if n > 128 {
            assert_eq!(
                ctx.parse(input.as_slice()).unwrap_err().input_index(),
                Some(128)
            );
            continue;
        }
        ctx.feed_many(input.as_slice()).unwrap();
        assert!(ctx.can_accept());
        assert_eq!(ctx.can_feed(&b'2'), n < 128);
        assert_eq!(ctx.try_clone().unwrap().accept().unwrap(), input);
        assert_eq!(ctx.accept().unwrap(), input);
    }
}

mod shared {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        S((Vec<u8, $allocator>, Vec<u8, $allocator>)):
            a=[b'0'-b'9']{2,128} b':'! b=[b'0'-b'9']{2,128} b';'! {(a,b)};
    }
}

#[test]
fn a_wrong_delimiter_can_fail_after_the_field_has_returned() {
    let mut ctx = shared::SContext::new();
    assert_eq!(
        ctx.parse(b"12:345;".as_slice()).unwrap(),
        (b"12".to_vec(), b"345".to_vec())
    );
    for (prefix, wrong, expected) in [
        (b"12".as_slice(), b';', "b':'"),
        (b"12:34".as_slice(), b':', "b';'"),
    ] {
        ctx.reset();
        ctx.feed_many(prefix).unwrap();
        assert!(ctx.can_feed(&b'8'));
        assert!(!ctx.can_feed(&wrong));
        let mut branch = ctx.clone();
        let err = ctx.feed(wrong).unwrap_err();
        let other = branch.parse([wrong]).unwrap_err();
        for e in [err, other] {
            assert_eq!(e.input_index(), Some(prefix.len()));
            let terms = e
                .as_syntax()
                .unwrap()
                .expected_token_str()
                .unwrap()
                .collect::<Vec<_>>();
            assert_eq!(terms, [expected]);
        }
    }
}

#[test]
fn competing_exits_keep_dfs_rejections_and_order() {
    let mut ctx = split::SContext::new();
    let values = ctx
        .parse_all(b"12345".as_slice())
        .unwrap()
        .collect::<Result<Vec<_>, _>>()
        .unwrap();
    assert_eq!(values, [3, 2]);
}
