mod bytes {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Record;
        Record(u8): [b'\x80'-b'\xff']+! b':' x=[b'a'-b'z'] { x };
    }

    #[test]
    fn slices_arrays_and_generic_iterators() {
        use rusty_lr::parser::semantic_value::SemanticValue;
        assert!(Data::HAS_BYTE_RUNS);
        let mut ctx = RecordContext::with_default_userdata().unwrap();
        let mut bytes = vec![0xff; 80];
        bytes.extend(b":x");
        assert_eq!(ctx.parse(bytes.as_slice()).unwrap().0, b'x');
        ctx.reset(()).unwrap();
        ctx.feed_many(&bytes[..32]).unwrap();
        ctx.feed_many(&[0x80; 16]).unwrap();
        assert_eq!(ctx.parse(b":z").unwrap().0, b'z');
        ctx.reset(()).unwrap();
        ctx.feed_many(&bytes[..64]).unwrap();
        let error = ctx
            .feed_many(b"\xff\xff!")
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(error.input_index, 66);
        assert!(ctx.is_invalid());
        ctx.reset(()).unwrap();
        fn generic(ctx: &mut RecordContext, input: impl IntoIterator<Item = u8>) {
            ctx.feed_many(input).unwrap();
        }
        generic(&mut ctx, bytes);
        assert_eq!(ctx.accept().unwrap().0, b'x');
    }
}

mod text {
    rusty_lr::lr1! {
        %tokentype char;
        %optimize speed;
        %start Record;
        Record(char): [' ' '\t' '\n' '\r']*! '한' ['a'-'z']+! c=['🦀' 'ç'] { c };
    }

    #[test]
    fn utf8_chunks_preserve_scalar_positions_and_results() {
        use rusty_lr::parser::semantic_value::SemanticValue;
        assert!(Data::HAS_BYTE_RUNS);
        let s = format!("{}한{}🦀", " \t\r\n".repeat(17), "abcd".repeat(17));
        let mut ctx = RecordContext::with_default_userdata().unwrap();
        let expected = ctx.parse(s.chars()).unwrap();
        assert_eq!(expected.0, '🦀');
        for split in s.char_indices().map(|(i, _)| i).chain([s.len()]) {
            ctx.reset(()).unwrap();
            ctx.feed_many(&s[..split]).unwrap();
            assert_eq!(ctx.parse(&s[split..]).unwrap(), expected);
        }
        for suffix in ["", "?", "🦀!", "한"] {
            let invalid = format!("{}{suffix}", s.trim_end_matches('🦀'));
            ctx.reset(()).unwrap();
            let a = ctx
                .parse(invalid.chars())
                .unwrap_err()
                .into_syntax()
                .unwrap();
            ctx.reset(()).unwrap();
            let b = ctx
                .parse(invalid.as_str())
                .unwrap_err()
                .into_syntax()
                .unwrap();
            assert_eq!(a.input_index, b.input_index);
            assert_eq!(a.term, b.term);
            assert_eq!(
                a.states().collect::<Vec<_>>(),
                b.states().collect::<Vec<_>>()
            );
        }
    }
}

mod ambiguous {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %allow shift_reduce_conflict('a');
        S(usize): left='a'* 'a'*! { left.len() };
    }
    #[test]
    fn borrowed_text_keeps_alternatives() {
        let mut ctx = SContext::with_default_userdata().unwrap();
        ctx.feed_many("aaa").unwrap();
        let a = ctx
            .accept_all()
            .unwrap()
            .map(Result::unwrap)
            .collect::<Vec<_>>();
        ctx.reset(()).unwrap();
        ctx.feed_many("aaa".chars()).unwrap();
        assert_eq!(
            a,
            ctx.accept_all()
                .unwrap()
                .map(Result::unwrap)
                .collect::<Vec<_>>()
        );
        assert_eq!(a.len(), 4);
    }
}

mod collected {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Words;
        Words(Vec<u8, $allocator>): s=[b'a'-b'z' b'A'-b'Z' b'0'-b'9' b'_']+ b';' { s };
    }

    #[test]
    fn collected_values_keep_order_across_chunks() {
        use rusty_lr::parser::semantic_value::SemanticValue;
        assert!(Data::HAS_BYTE_RUNS);
        let word = b"aZ_09".repeat(19);
        let mut input = word.clone();
        input.push(b';');
        let mut ctx = WordsContext::with_default_userdata().unwrap();
        for at in 0..=input.len() {
            ctx.reset(()).unwrap();
            ctx.feed_many(&input[..at]).unwrap();
            assert_eq!(ctx.parse(&input[at..]).unwrap().0, word);
        }
        ctx.reset(()).unwrap();
        assert_eq!(
            ctx.parse_all(&input)
                .unwrap()
                .map(Result::unwrap)
                .collect::<Vec<_>>(),
            [(word, ())]
        );
    }
}

mod separated {
    rusty_lr::lr1! {
        %tokentype char;
        %optimize speed;
        %start Numbers;
        Numbers(Vec<char, $allocator>): xs=$sep(['0'-'9'], ',', +) ';' { xs };
    }

    #[test]
    fn only_consume_complete_separator_pairs() {
        use rusty_lr::parser::semantic_value::SemanticValue;
        assert!(Data::HAS_BYTE_RUNS);
        let mut ctx = NumbersContext::with_default_userdata().unwrap();
        let prefix = "1,2,3,4,5,6,7,8,9,0,";
        ctx.feed_many(prefix).unwrap();
        assert_eq!(
            ctx.parse("5;").unwrap().0,
            "12345678905".chars().collect::<Vec<_>>()
        );
        for suffix in ["", ";", ",", "🦀", "2!"] {
            let text = format!("{prefix}{suffix}");
            ctx.reset(()).unwrap();
            let expected = ctx.parse(text.chars()).unwrap_err().into_syntax().unwrap();
            ctx.reset(()).unwrap();
            let actual = ctx.parse(text.as_str()).unwrap_err().into_syntax().unwrap();
            assert_eq!(actual.term, expected.term);
            assert_eq!(actual.input_index, expected.input_index);
            assert!(actual.states().eq(expected.states()));
        }
    }
}

mod quoted {
    rusty_lr::lr1! {
        %tokentype char;
        %start Quoted;
        Quoted(Vec<char, $allocator>): '"' s=[^'"' '\\']+ '"' { s };
    }

    #[test]
    fn other_class_includes_whole_utf8_scalars() {
        use rusty_lr::parser::semantic_value::SemanticValue;
        assert!(Data::HAS_BYTE_RUNS);
        let mut ctx = QuotedContext::with_default_userdata().unwrap();
        for n in [1, 2, 4, 7, 8, 9, 15, 16, 17, 31, 32, 33, 65] {
            let s: String = "a한3🦀é".chars().cycle().take(n).collect();
            let input = format!("\"{s}\"");
            ctx.reset(()).unwrap();
            assert_eq!(ctx.parse(&input).unwrap().0, s.chars().collect::<Vec<_>>());
            ctx.reset(()).unwrap();
            let error = ctx
                .parse(&format!("\"{s}\\"))
                .unwrap_err()
                .into_syntax()
                .unwrap();
            assert_eq!(error.input_index, n + 1);
        }
    }
}

mod excluded_scalar {
    rusty_lr::lr1! {
        %tokentype char;
        %start Text;
        Text: [^'🦀']*! '🦀';
    }

    #[test]
    fn a_non_ascii_delimiter_cannot_be_skipped() {
        let mut ctx = TextContext::with_default_userdata().unwrap();
        let prefix = "abc한".repeat(32);
        ctx.parse(&format!("{prefix}🦀")).unwrap();
        ctx.reset(()).unwrap();
        let err = ctx
            .parse(&format!("{prefix}🦀a"))
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(err.input_index, prefix.chars().count() + 1);
    }
}

mod right_recursive {
    rusty_lr::lr1! {
        %tokentype char;
        %start Record;
        Record: WS 'x';
        WS: | ' ' WS | '\n' WS | '\t' WS;
    }

    #[test]
    fn require_the_real_terminator_before_skipping_recursion() {
        use rusty_lr::parser::semantic_value::SemanticValue;
        assert!(Data::HAS_BYTE_RUNS);
        let ws = " \t\n".repeat(37);
        let mut fast = RecordContext::with_default_userdata().unwrap();
        let mut slow = RecordContext::with_default_userdata().unwrap();
        for stop in ["x", "!", "한", "", "x?"] {
            let s = format!("{ws}{stop}");
            for split in s.char_indices().map(|(i, _)| i).chain([s.len()]) {
                let (a, b) = s.split_at(split);
                fast.reset(()).unwrap();
                slow.reset(()).unwrap();
                match (fast.feed_many(a), a.chars().try_for_each(|c| slow.feed(c))) {
                    (Ok(()), Ok(())) => {
                        assert!(fast.state_stack().eq(slow.state_stack()));
                        assert_eq!(
                            format!("{:?}", fast.parse(b)),
                            format!("{:?}", slow.parse(b.chars()))
                        );
                    }
                    (a, b) => assert_eq!(format!("{a:?}"), format!("{b:?}")),
                }
            }
        }
    }
}

mod literal_chain {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Keyword;
        Keyword(usize): b"transaction" { 1 } | b"transformation" { 2 };
    }

    #[test]
    fn mismatches_and_partial_keywords_keep_the_chain_offset() {
        use rusty_lr::parser::semantic_value::SemanticValue;
        assert!(Data::HAS_BYTE_RUNS);
        for (word, expected) in [("transaction", 1), ("transformation", 2)] {
            for i in 0..=word.len() {
                let bytes = word.as_bytes();
                let mut ctx = KeywordContext::with_default_userdata().unwrap();
                ctx.feed_many(&bytes[..i]).unwrap();
                assert_eq!(ctx.parse(&bytes[i..]).unwrap().0, expected);
                let mut bad = bytes.to_vec();
                bad.insert(i, b'?');
                ctx.reset(()).unwrap();
                let actual = ctx.parse(&bad).unwrap_err().into_syntax().unwrap();
                ctx.reset(()).unwrap();
                let reference = ctx
                    .parse(bad.iter().copied())
                    .unwrap_err()
                    .into_syntax()
                    .unwrap();
                assert_eq!(actual.input_index, i);
                assert_eq!(format!("{actual:?}"), format!("{reference:?}"));
            }
        }
    }
}

mod mapped_items {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Number;
        %userdata Vec<u8>;
        %error &'static str;
        Number(Vec<u8, $allocator>): digits=Digit+ b';' { digits };
        Digit(u8): d=[b'0'-b'9'] {
            data.push(d);
            if d == b'8' { return Err("eight"); }
            d - b'0'
        };
    }

    #[test]
    fn reductions_see_each_item_once_and_keep_the_last_pending() {
        use rusty_lr::parser::semantic_value::SemanticValue;
        assert!(Data::HAS_BYTE_RUNS);
        let mut ctx = NumberContext::with_default_userdata().unwrap();
        let text = b"1234567".repeat(13);
        ctx.feed_many(&text).unwrap();
        let (digits, log) = ctx.parse(b";").unwrap();
        assert_eq!(log, text);
        assert_eq!(digits, text.iter().map(|b| b - b'0').collect::<Vec<_>>());
        for pos in 0..text.len() {
            let mut bad = text.clone();
            bad[pos] = b'8';
            bad.push(b';');
            ctx.reset(Vec::new()).unwrap();
            let error = ctx.parse(&bad).unwrap_err().into_syntax().unwrap();
            assert_eq!(error.input_index, pos + 1);
            ctx.reset(Vec::new()).unwrap();
            let reference = bad
                .iter()
                .try_for_each(|&b| ctx.feed(b))
                .unwrap_err()
                .into_syntax()
                .unwrap();
            assert_eq!(format!("{error:?}"), format!("{reference:?}"));
        }
    }
}

mod delimiters {
    use rusty_lr::parser::semantic_value::SemanticValue;

    rusty_lr::lr1! {
        %tokentype char;
        %start Rows;
        Rows(usize): rows=Row+ { rows.len() };
        Row(usize): [^'\n' ';']*! ['\n' ';'] { 1 };
    }

    #[test]
    fn empty_and_short_runs_preserve_delimiters_and_splits() {
        assert!(Data::HAS_BYTE_RUNS);
        let text = "\n;abcd\n가;é🦀\nword;\n";
        let mut batch = RowsContext::with_default_userdata().unwrap();
        let mut single = RowsContext::with_default_userdata().unwrap();
        for (i, _) in text.char_indices().chain([(text.len(), '\0')]) {
            let (head, tail) = text.split_at(i);
            batch.reset(()).unwrap();
            single.reset(()).unwrap();
            batch.feed_many(head).unwrap();
            for ch in head.chars() {
                single.feed(ch).unwrap();
            }
            assert!(batch.state_stack().eq(single.state_stack()));
            assert_eq!(
                batch.parse(tail).unwrap(),
                single.parse(tail.chars()).unwrap()
            );
        }
        batch.reset(()).unwrap();
        let err = batch.parse("ab;🦀x").unwrap_err().into_syntax().unwrap();
        assert_eq!(err.input_index, 5);
    }
}
