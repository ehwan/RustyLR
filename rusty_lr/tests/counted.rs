#![cfg(feature = "derive")]

mod digits {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Number;
        %start Color;
        %start Constant;
        %start Empty;
        %start Discard;
        %start Pairs;
        Digit(u8): d=[b'0'-b'9'] { d - b'0' };
        Hex(u8): [b'0'-b'9' b'a'-b'f' b'A'-b'F'];
        Number(Vec<u8,$allocator>): Digit{2,4};
        Color(Vec<u8,$allocator>): Hex{8} { Hex };
        Constant(usize): Digit {{ 8 }};
        Empty(Vec<u8,$allocator>): Digit{0,0};
        Discard: Digit{2,4}! b'.';
        Pairs(Vec<(u8,u8),$allocator>): (Digit Digit){1,2};
    }

    #[test]
    fn counts_items_and_returns_values_in_order() {
        for (input, expected) in [
            ("12", vec![1, 2]),
            ("007", vec![0, 0, 7]),
            ("1234", vec![1, 2, 3, 4]),
        ] {
            let all: Vec<_> = NumberContext::new(())
                .parse_all(input)
                .unwrap()
                .map(Result::unwrap)
                .collect();
            assert_eq!(all, [(expected, ())]);
        }
        for input in ["", "1", "12345", "1a2"] {
            assert!(NumberContext::new(()).parse(input).is_err());
        }
        assert_eq!(
            ColorContext::new(()).parse("deadBEEF").unwrap().0,
            b"deadBEEF"
        );
        for input in ["deadbee", "deadBEEF0", "1234567g"] {
            assert!(ColorContext::new(()).parse(input).is_err());
        }
        assert_eq!(ConstantContext::new(()).parse("1").unwrap().0, 8);
        assert!(EmptyContext::new(()).parse("").unwrap().0.is_empty());
        assert!(EmptyContext::new(()).parse("1").is_err());
        DiscardContext::new(()).parse("123.").unwrap();
        assert!(DiscardContext::new(()).parse("1.").is_err());
        assert_eq!(
            PairsContext::new(()).parse("1234").unwrap().0,
            [(1, 2), (3, 4)]
        );
    }

    #[test]
    fn queries_and_failures_respect_both_bounds() {
        let mut c = NumberContext::new(());
        for n in 0..=4 {
            assert_eq!(c.can_accept(), n >= 2);
            assert_eq!(c.can_feed(&b'0'), n < 4);
            if n < 4 {
                c.feed(b'0').unwrap();
            }
        }
        assert!(c.expected_token_str().0.eq(["eof"]));
        let err = c.feed(b'5').unwrap_err().into_syntax().unwrap();
        assert_eq!(err.input_index, 4);
        assert!(err.expected_token_str().unwrap().eq(["eof"]));
    }
}

mod splits {
    rusty_lr::lr1! {
        %tokentype u8;
        %allow shift_reduce_conflict(b'0'-b'9');
        %start Greedy; %start Lazy; %start One;
        %location std::ops::Range<usize>;
        %userdata (Vec<u8>, usize);
        %error &'static str;
        D(u8): d=[b'0'-b'9'] { data.0.push(d); let _=lookahead.to_term(); d };
        Greedy(usize): xs=D{2,4} D+! {
            if xs.len()==data.1 { data.0.clear(); return Err("rejected") }
            assert_eq!(@xs,10..10+xs.len()*2);
            xs.len()
        };
        Lazy(usize): xs=D{2,4}? D+! { xs.len() };
        One(usize): xs=D{0,4} D! { xs.len() };
    }
    #[test]
    fn backtracks_before_identical_suffix_and_restores_actions_and_spans() {
        for n in 1..=5 {
            let s = "1".repeat(n);
            let mut c = OneContext::new((vec![], 0));
            c.feed_many(s.as_str()).unwrap();
            let before = c.userdata().clone();
            assert!(c.can_accept());
            assert_eq!(c.can_feed(&b'1'), n < 5);
            assert_eq!(c.userdata(), &before);
            let all: Vec<_> = c.accept_all().unwrap().map(|p| p.unwrap().0).collect();
            assert_eq!(all, [n - 1]);
        }
        let located = || {
            "12345"
                .bytes()
                .enumerate()
                .map(|(i, b)| (b, 10 + 2 * i..12 + 2 * i))
        };
        for (reject, expected) in [(0, vec![4, 3, 2]), (4, vec![3, 2])] {
            let mut c = GreedyContext::new((vec![], reject));
            assert_eq!(c.parse_with_locations(located()).unwrap().0, expected[0]);
            c.reset((vec![], reject));
            let results: Vec<_> = c
                .parse_all_with_locations(located())
                .unwrap()
                .map(|p| {
                    let (n, (seen, _)) = p.unwrap();
                    assert_eq!(seen, b"12345");
                    n
                })
                .collect();
            assert_eq!(results, expected);
        }
        let lazy: Vec<_> = LazyContext::new((vec![], 0))
            .parse_all("12345")
            .unwrap()
            .map(|p| p.unwrap().0)
            .collect();
        assert_eq!(lazy, [2, 3, 4]);
    }
}

mod recovery {
    rusty_lr::lr1! {
        %tokentype char; %start S;
        %optimize none;
        %location std::ops::Range<usize>;
        S((usize,std::ops::Range<usize>)): ds=['0'-'9']{2,4} ';' { (ds.len(),@ds) }
            | error ';' { (0,@error) };
    }
    #[test]
    fn syntax_recovery_at_the_delimiter() {
        for (s, n) in [("1;", 0), ("12;", 2), ("1234;", 4), ("12345;", 0)] {
            let tokens = s.chars().enumerate().map(|(i, c)| (c, i..i + 1));
            assert_eq!(
                SContext::new(()).parse_with_locations(tokens).unwrap().0,
                (n, 0..s.len() - 1)
            );
        }
    }
}

mod wide {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Greedy; %start Lazy; %start Sequence; %start Narrow;
        %allow shift_reduce_conflict(b'a');
        Greedy(usize): xs=b'a'{2,32} b'a'+! {xs.len()};
        Lazy(usize): xs=b'a'{0,19}? b'a'+! {xs.len()};
        Sequence(Vec<u8,$allocator>): xs=[b'0'-b'9']{2,128} {xs};
        Narrow(usize): xs=b'z'{15,16} {xs.len()};
    }

    #[test]
    fn wide_ranges_have_one_path_per_length_in_dfs_order() {
        let s = "a".repeat(33);
        let greedy: Vec<_> = GreedyContext::new(())
            .parse_all(s.as_str())
            .unwrap()
            .map(|r| r.unwrap().0)
            .collect();
        let lazy: Vec<_> = LazyContext::new(())
            .parse_all(s.as_str())
            .unwrap()
            .map(|r| r.unwrap().0)
            .collect();
        assert_eq!(greedy, (2..=32).rev().collect::<Vec<_>>());
        assert_eq!(lazy, (0..=19).collect::<Vec<_>>());
        for n in 0..=129 {
            let input: Vec<_> = (0..n).map(|i| b'0' + (i % 10) as u8).collect();
            let got = SequenceContext::new(()).parse(input.as_slice());
            if (2..=128).contains(&n) {
                assert_eq!(got.unwrap().0, input)
            } else {
                assert!(got.is_err())
            }
        }
        for n in 14..=17 {
            let r = NarrowContext::new(()).parse("z".repeat(n).as_str());
            assert_eq!(r.ok().map(|v| v.0), (15..=16).contains(&n).then_some(n));
        }
    }
}

mod discarded {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        %userdata usize;
        %allow unused_nonterm_data(D);
        S: D{2,4}! b'.';
        D(u8): d=[b'0'-b'9'] { *data+=1; d };
    }

    #[test]
    fn discarded_items_still_run_typed_actions() {
        assert_eq!(SContext::new(0).parse("123.").unwrap().1, 3);
    }
}

mod nested {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        %allow shift_reduce_conflict(b'0'-b'9');
        S(Vec<Vec<u8,$allocator>,$allocator>): xs=[b'0'-b'9']{1,2}{2} {xs};
    }

    #[test]
    fn nested_counts_preserve_item_boundaries() {
        let matches: Vec<_> = SContext::new(())
            .parse_all("123")
            .unwrap()
            .map(|r| r.unwrap().0)
            .collect();
        assert_eq!(
            matches,
            [
                vec![b"12".to_vec(), b"3".to_vec()],
                vec![b"1".to_vec(), b"23".to_vec()]
            ]
        );
    }
}
