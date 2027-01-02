#![cfg(feature = "derive")]

mod lists {
    use std::ops::Range;

    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %deny conflicts;
        %start Sep;
        %start Args; %start Nonempty; %start Strict; %start Discard;
        Item(char): x=['a'-'b'] { x };
        Sep(usize): ',' {{1}};
        Args((Vec<char, $allocator>, Range<usize>)):
            '(' xs=$sep(Item, Sep, *, trailing) ')' { (xs, @xs) };
        Nonempty(Vec<char, $allocator>): '(' $sep(Item, Sep, +, trailing) ')' { Item };
        Strict(Vec<char, $allocator>): '(' $sep(Item, Sep,) ')' { Item };
        Discard: '(' $sep(Item, Sep, trailing)! ')';
    }

    #[test]
    fn the_final_separator_extends_the_list_span_across_a_chunk_boundary() {
        let mut ctx = ArgsContext::new();
        ctx.feed_many_with_locations([('(', 0..1), ('a', 2..3), (',', 4..5), ('b', 6..7)])
            .unwrap();
        for (tail, end) in [
            (vec![(')', 12..13)], 7),
            (vec![(',', 9..11), (')', 12..13)], 11),
        ] {
            let (items, span) = ctx.clone().parse_with_locations(tail).unwrap();
            assert_eq!(items, ['a', 'b']);
            assert_eq!(span, 2..end);
        }
    }

    #[test]
    fn a_separator_always_follows_an_item() {
        // Keep the separator value live independently of its use in the list.
        assert_eq!(SepContext::new().parse(",").unwrap(), 1);
        for (input, values) in [
            ("()", ""),
            ("(a)", "a"),
            ("(a,b)", "ab"),
            ("(a,)", "a"),
            ("(a,b,)", "ab"),
        ] {
            let tokens = input
                .chars()
                .enumerate()
                .map(|(i, c)| (c, 10 + 2 * i..12 + 2 * i));
            let results: Vec<_> = ArgsContext::new()
                .parse_all_with_locations(tokens)
                .unwrap()
                .map(Result::unwrap)
                .collect();
            assert_eq!(
                results,
                [(values.chars().collect(), 12..10 + 2 * (input.len() - 1))],
                "{input}"
            );
            let plus = NonemptyContext::new().parse(input);
            if values.is_empty() {
                assert!(plus.is_err());
            } else {
                assert_eq!(plus.unwrap(), values.chars().collect::<Vec<_>>());
            }
            assert_eq!(
                StrictContext::new().parse(input).is_err(),
                input.ends_with(",)")
            );
            let discarded: Vec<_> = DiscardContext::new()
                .parse_all(input)
                .unwrap()
                .map(Result::unwrap)
                .collect();
            assert_eq!(discarded, [()]);
        }
        for input in ["(,)", "(,a)", "(a,,b)", "(a,,)", "(a,b,,)", "(ab)"] {
            assert!(ArgsContext::new().parse(input).is_err(), "{input}");
            assert!(NonemptyContext::new().parse(input).is_err(), "{input}");
            assert!(DiscardContext::new().parse(input).is_err(), "{input}");
        }
    }
}

mod empty_fields {
    rusty_lr::lr1! {
        %tokentype char;
        %start Fields;
        %deny conflicts;
        %allow nullable_list_item(Fields);
        Fields(_): $sep(Field, ',', +);
        Field(String): letters=['a'-'z']* { letters.into_iter().collect() };
    }

    #[test]
    fn a_final_separator_starts_an_empty_field() {
        for (input, expected) in [
            ("", &[""][..]),
            (",", &["", ""]),
            ("a,", &["a", ""]),
            ("a,,b", &["a", "", "b"]),
        ] {
            assert_eq!(FieldsContext::new().parse(input).unwrap(), expected);
        }
    }
}

mod splits {
    rusty_lr::lr1! {
        %tokentype char;
        %optimize none;
        %allow shift_reduce_conflict([',' 'a']);
        %start Greedy; %start Lazy; %start Next;
        Greedy(bool): $sep('a', ',', +, trailing) rest=','? { rest.is_some() };
        Lazy(bool): $sep('a', ',', +?, trailing) rest=','? { rest.is_some() };
        Next(usize): xs=$sep('a', ',', *?, trailing) 'a'? { xs.len() };
    }

    #[test]
    fn overlapping_follow_keeps_each_split_once_in_dfs_order() {
        let greedy: Vec<_> = GreedyContext::new()
            .parse_all("a,")
            .unwrap()
            .map(Result::unwrap)
            .collect();
        let lazy: Vec<_> = LazyContext::new()
            .parse_all("a,")
            .unwrap()
            .map(Result::unwrap)
            .collect();
        assert_eq!(greedy, [false, true]);
        assert_eq!(lazy, [true, false]);
        assert!(!GreedyContext::new().parse("a,").unwrap());
        assert!(LazyContext::new().parse("a,").unwrap());
        let next: Vec<_> = NextContext::new()
            .parse_all("a,a")
            .unwrap()
            .map(Result::unwrap)
            .collect();
        assert_eq!(next, [1, 2]);
    }
}

mod folds {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Count; %start Discard; %start Multi;
        %deny conflicts;
        Count(usize): xs=$sep(b'a', b',', trailing) { xs.len() };
        Discard: $sep(b'a'!, b',', +, trailing);
        Multi(Vec<u8, $allocator>): xs=$sep(b'a', b"->", +, trailing) { xs };
    }

    #[test]
    fn optimized_lists_consume_exactly_one_complete_separator() {
        for count in [0, 1, 2, 128] {
            let input = "a,".repeat(count);
            for sample in [input.as_str(), input.trim_end_matches(',')] {
                assert_eq!(CountContext::new().parse(sample).unwrap(), count);
                assert_eq!(DiscardContext::new().parse(sample).is_ok(), count > 0);
            }
        }
        assert_eq!(MultiContext::new().parse("a->a->").unwrap(), b"aa");
        for input in ["->", "a-", "a->->"] {
            assert!(MultiContext::new().parse(input).is_err());
        }
    }
}

mod shared_list {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Values; %start Strict; %start Count;
        Values(Vec<u8, $allocator>): $sep(b'a', b',', *, trailing);
        Strict(Vec<u8, $allocator>): $sep(b'a', b',');
        Count(usize): xs=$sep(b'a', b',', trailing) { xs.len() };
    }

    #[test]
    fn a_bypassed_vector_result_still_prevents_count_only_storage() {
        for (input, values) in [("", ""), ("a", "a"), ("a,a", "aa"), ("a,a,", "aa")] {
            assert_eq!(
                ValuesContext::new().parse(input).unwrap(),
                values.as_bytes()
            );
            assert_eq!(CountContext::new().parse(input).unwrap(), values.len());
            let strict = StrictContext::new().parse(input);
            if input.ends_with(',') {
                assert!(strict.is_err());
            } else {
                assert_eq!(strict.unwrap(), values.as_bytes());
            }
        }
    }
}
