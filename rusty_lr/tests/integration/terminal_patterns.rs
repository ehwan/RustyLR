// Keep the ranges disjoint. Each must resolve to a single terminal so that
// lowering skips the intermediate terminal-set nonterminal.
mod characters {
    use rusty_lr::lr1;

    lr1! {
        %tokentype char;
        %start Fields;
        Fields((Vec<char, $allocator>, Vec<char, $allocator>, Option<char>))
            : word=['a'-'z']+ digits=['0'-'9']*? mark=['!']? { (word, digits, mark) }
            ;
    }

    #[test]
    fn range_and_singleton_quantifiers() {
        for (input, expected) in [
            ("abc12!", (vec!['a', 'b', 'c'], vec!['1', '2'], Some('!'))),
            ("x", (vec!['x'], vec![], None)),
        ] {
            let mut ctx = FieldsContext::with_default_userdata();
            for c in input.chars() {
                ctx.feed(c).unwrap();
            }
            assert_eq!(ctx.accept().unwrap().0, expected);
        }
    }
}

mod bytes {
    use rusty_lr::lr1;

    lr1! {
        %tokentype u8;
        %start List;
        List(Vec<u8, $allocator>) : $sep([b'0'-b'9'], b',', +);
    }

    #[test]
    fn separated_byte_range() {
        let mut ctx = ListContext::with_default_userdata();
        for &b in b"1,2,3" {
            ctx.feed(b).unwrap();
        }
        assert_eq!(ctx.accept().unwrap().0, b"123");
    }
}

mod named {
    use rusty_lr::lr1;

    #[derive(Clone, Debug, PartialEq, Eq)]
    pub enum Token {
        Type,
    }

    lr1! {
        %tokentype Token;
        %token r#type Token::Type;
        %location std::ops::Range<usize>;
        %start Types;
        %start Repeated;
        Repeated(Vec<Token, $allocator>) : r#type+;
        Types((Token, Vec<Token, $allocator>, std::ops::Range<usize>))
            : r#type tail=[r#type]* { (r#type, tail, @r#type) }
            ;
    }

    #[test]
    fn raw_terminal_repetition() {
        let mut ctx = RepeatedContext::with_default_userdata();
        ctx.feed(Token::Type).unwrap();
        ctx.feed(Token::Type).unwrap();
        assert_eq!(ctx.accept().unwrap().0, vec![Token::Type, Token::Type]);
    }

    #[test]
    fn raw_terminal_identifier() {
        let mut ctx = TypesContext::with_default_userdata();
        ctx.feed_location(Token::Type, 0..4).unwrap();
        ctx.feed_location(Token::Type, 5..9).unwrap();
        assert_eq!(
            ctx.accept().unwrap().0,
            (Token::Type, vec![Token::Type], 0..4)
        );
    }
}

mod unused_pattern {
    use rusty_lr::lr1;

    #[derive(Clone, Debug)]
    pub enum Token {
        Num(u8),
    }

    lr1! {
        %tokentype Token;
        %token zero Token::Num(0);
        %token number Token::Num(_);
        %allow unused_terminals(zero);
        %start Number;
        Number: number;
    }

    #[test]
    fn unused_pattern_still_shadows_later_patterns() {
        assert!(NumberContext::new(()).parse([Token::Num(0)]).is_err());
        assert!(NumberContext::new(()).parse([Token::Num(1)]).is_ok());
    }
}

mod binding_shadow {
    use std::ops::Range;
    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %start Pair;
        %start Positions;
        %allow binding_shadow(Pair);
        %allow binding_shadow(Positions);
        Pair((char, char)): x='a' x='b' { (x, $2) } | x='c' y='d' { (x, $2) };
        Positions((char, char, Range<usize>, Range<usize>))
            : r#type='a' r#type='b' { ($1, r#type, @1, @r#type) }
            | x='c' x='d' { ($1, $2, @1, @2) };
    }

    #[test]
    fn explicit_names_keep_the_last_value_and_location() {
        assert_eq!(PairContext::new(()).parse("ab").unwrap().0, ('b', 'b'));
        assert_eq!(PairContext::new(()).parse("cd").unwrap().0, ('c', 'd'));
        for (left, right) in [('a', 'b'), ('c', 'd')] {
            let (positions, ()) = PositionsContext::new(())
                .parse_with_locations([(left, 1..2), (right, 4..5)])
                .unwrap();
            assert_eq!(positions, (left, right, 1..2, 4..5));
        }
    }
}
