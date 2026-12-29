#![cfg(feature = "derive")]

mod lists {
    use std::ops::Range;

    rusty_lr::lr1! {
        %tokentype char;
        %userdata Vec<(char, Range<usize>)>;
        %location Range<usize>;
        %deny conflicts;
        %start Sep;
        %start Args; %start Nonempty; %start Strict; %start Discard;
        Item(char): x=['a'-'b'] { data.push((x, @x)); x };
        Sep(usize): c=',' { data.push((c, @c)); data.len() };
        Args((Vec<char, $allocator>, Range<usize>)):
            '(' xs=$sep(Item, Sep, *, trailing) ')' { (xs, @xs) };
        Nonempty(Vec<char, $allocator>): '(' $sep(Item, Sep, +, trailing) ')' { Item };
        Strict(Vec<char, $allocator>): '(' $sep(Item, Sep,) ')' { Item };
        Discard: '(' $sep(Item, Sep, trailing)! ')';
    }

    #[cfg(feature = "tree")]
    #[test]
    fn tree_includes_the_final_separator() {
        let mut ctx = ArgsContext::new(vec![]);
        ctx.feed_many("(a,b,)").unwrap();
        let tree = ctx.to_tree_list().to_string();
        assert_eq!(
            tree.lines().filter(|line| line.ends_with(" ,")).count(),
            2,
            "{tree}"
        );
    }

    #[test]
    fn a_separator_always_follows_an_item() {
        // Keep the separator value live independently of its use in the list.
        assert_eq!(SepContext::new(vec![]).parse(",").unwrap().0, 1);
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
            let expected: Vec<_> = tokens
                .clone()
                .filter(|(c, _)| !matches!(c, '(' | ')'))
                .collect();
            let results: Vec<_> = ArgsContext::new(vec![])
                .parse_all_with_locations(tokens)
                .unwrap()
                .map(Result::unwrap)
                .collect();
            assert_eq!(
                results,
                [(
                    (values.chars().collect(), 12..10 + 2 * (input.len() - 1)),
                    expected
                )],
                "{input}"
            );
            let plus = NonemptyContext::new(vec![]).parse(input);
            if values.is_empty() {
                assert!(plus.is_err());
            } else {
                assert_eq!(plus.unwrap().0, values.chars().collect::<Vec<_>>());
            }
            assert_eq!(
                StrictContext::new(vec![]).parse(input).is_err(),
                input.ends_with(",)")
            );
            let discarded: Vec<_> = DiscardContext::new(vec![])
                .parse_all(input)
                .unwrap()
                .map(|p| p.unwrap().1.into_iter().map(|(c, _)| c).collect::<String>())
                .collect();
            assert_eq!(discarded, [&input[1..input.len() - 1]]);
        }
        for input in ["(,)", "(,a)", "(a,,b)", "(a,,)", "(a,b,,)", "(ab)"] {
            assert!(ArgsContext::new(vec![]).parse(input).is_err(), "{input}");
            assert!(
                NonemptyContext::new(vec![]).parse(input).is_err(),
                "{input}"
            );
            assert!(DiscardContext::new(vec![]).parse(input).is_err(), "{input}");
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
        let greedy: Vec<_> = GreedyContext::new(())
            .parse_all("a,")
            .unwrap()
            .map(|r| r.unwrap().0)
            .collect();
        let lazy: Vec<_> = LazyContext::new(())
            .parse_all("a,")
            .unwrap()
            .map(|r| r.unwrap().0)
            .collect();
        assert_eq!(greedy, [false, true]);
        assert_eq!(lazy, [true, false]);
        assert!(!GreedyContext::new(()).parse("a,").unwrap().0);
        assert!(LazyContext::new(()).parse("a,").unwrap().0);
        let next: Vec<_> = NextContext::new(())
            .parse_all("a,a")
            .unwrap()
            .map(|r| r.unwrap().0)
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
                assert_eq!(CountContext::new(()).parse(sample).unwrap().0, count);
                assert_eq!(DiscardContext::new(()).parse(sample).is_ok(), count > 0);
            }
        }
        assert_eq!(MultiContext::new(()).parse("a->a->").unwrap().0, b"aa");
        for input in ["->", "a-", "a->->"] {
            assert!(MultiContext::new(()).parse(input).is_err());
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
                ValuesContext::new(()).parse(input).unwrap().0,
                values.as_bytes()
            );
            assert_eq!(CountContext::new(()).parse(input).unwrap().0, values.len());
            let strict = StrictContext::new(()).parse(input);
            if input.ends_with(',') {
                assert!(strict.is_err());
            } else {
                assert_eq!(strict.unwrap().0, values.as_bytes());
            }
        }
    }
}
