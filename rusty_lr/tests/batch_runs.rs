#![cfg(feature = "derive")]

use rusty_lr::parser::{Parser, nondeterministic::DfsContext};

// Reuse the generated grammar and actions without its direct tables.
// Even single-token feeds on the generated context can use a compiled loop.
struct Scalar<P>(core::marker::PhantomData<P>);

impl<P: Parser> Parser for Scalar<P> {
    const DIRECT: Option<rusty_lr::parser::table::DirectTables> = None;
    const ERROR_USED: bool = P::ERROR_USED;
    const HAS_CONFLICTS: bool = P::HAS_CONFLICTS;
    const HAS_CHAINS: bool = P::HAS_CHAINS;
    const HAS_TERMINAL_FOLDS: bool = P::HAS_TERMINAL_FOLDS;

    type Term = P::Term;
    type TermClass = P::TermClass;
    type NonTerm = P::NonTerm;
    type StateIndex = P::StateIndex;
    type ReduceRules = P::ReduceRules;
    type Tables = P::Tables;

    fn get_tables() -> &'static Self::Tables {
        P::get_tables()
    }

    fn __assert_rusty_lr_parser_version_compatible() {
        P::__assert_rusty_lr_parser_version_compatible()
    }
}

// These deterministic grammars have at most one reduction per cell.
type Reference<P, D, S> = DfsContext<Scalar<P>, D, S, <P as Parser>::StateIndex, 1>;

mod ignored_runs {
    rusty_lr::lr1! {
        %tokentype char;
        %optimize speed;
        %start Record;
        Record(char): [' ' '\t' '\n' '\r']*! '한' ['a'-'z']+! c=['🦀' 'ç'] { c };
    }

    #[test]
    fn ignored_iterator_runs_stop_at_the_first_none() {
        let text = " \n\t  한abcdefghijklç";
        #[cfg(not(feature = "tree"))]
        {
            use rusty_lr::parser::semantic_value::SemanticValue;
            assert!(Data::HAS_BYTE_RUNS && Data::COMPILED_BATCH);
        }
        let expected = super::Reference::<Parser, Data, RecordExtracter>::new(())
            .parse(text.chars())
            .unwrap();
        assert_eq!(expected.0, 'ç');
        for (split, _) in text.char_indices().chain([(text.len(), '\0')]) {
            let (left, right) = text.split_at(split);
            let mut chars = left.chars();
            let mut ended = false;
            let mut ctx = RecordContext::new(());
            ctx.feed_many(core::iter::from_fn(|| {
                assert!(!ended, "polled after the end of the chunk");
                let next = chars.next();
                ended = next.is_none();
                next
            }))
            .unwrap();
            assert!(ended);
            assert_eq!(ctx.parse(right.chars()).unwrap(), expected);
            let mut ctx = RecordContext::new(());
            ctx.feed_many(left).unwrap();
            assert_eq!(ctx.parse(right.chars()).unwrap(), expected);
        }
        let mut ctx = RecordContext::new(());
        let error = ctx
            .parse("   한abcdefgh?ç".chars())
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(error.input_index, 12);
    }
}

mod deep {
    #[derive(Clone, Copy, Debug)]
    pub enum Token {
        Begin,
        Item(u8),
    }
    rusty_lr::lr1! {
        %tokentype Token;
        %token begin Token::Begin;
        %token item Token::Item(_);
        %start Root;
        %userdata Vec<u8>;
        Root(usize): begin! Chain {Chain};
        Chain(usize): d=item tail=Chain {
            let Token::Item(v) = d else { unreachable!() };
            data.push(v);
            tail + 1
        } | d=item {
            let Token::Item(v) = d else { unreachable!() };
            data.push(v);
            1
        };
    }

    #[test]
    fn eof_reduces_repeated_shifts_in_reverse_order() {
        #[cfg(not(feature = "tree"))]
        {
            use rusty_lr::parser::semantic_value::SemanticValue;
            assert!(Data::COMPILED_BATCH);
        }
        for n in [3, 80] {
            let expected = (0..n).rev().collect::<Vec<_>>();
            for split in 0..=n {
                let mut ctx = RootContext::new(vec![]);
                ctx.feed(Token::Begin).unwrap();
                for i in 0..split {
                    ctx.feed(Token::Item(i)).unwrap();
                }
                let (len, actions) = ctx.parse((split..n).map(Token::Item)).unwrap();
                assert_eq!(len, n as usize);
                assert_eq!(actions, expected);
            }
        }
    }
}

mod unit_goto {
    #[derive(Clone, Copy, Debug)]
    pub enum Token {
        Number(i32),
        Add,
        Mul,
        End,
    }
    use Token::*;

    rusty_lr::lr1! {
        %tokentype Token;
        %token number Token::Number(_);
        %token plus Token::Add;
        %token times Token::Mul;
        %token end Token::End;
        %start Start;
        %userdata Vec<char>;
        %error &'static str;
        Start(i32): value=Sum end! { value } | plus! value=Chain { value };
        Chain(i32): x=number tail=Chain {
                let Token::Number(n) = x else { unreachable!() };
                data.push('r');
                n + tail
            }
            | x=number {
                let Token::Number(n) = x else { unreachable!() };
                data.push('n');
                n
            };
        Sum(i32): l=Sum plus! r=Product { data.push('+'); l+r }
            | x=Product {
                data.push('s');
                if x < 0 { return Err("negative"); }
                x
            };
        Product(i32): l=Product times! r=number {
                let Token::Number(y) = r else { unreachable!() };
                data.push('*');
                l*y
            }
            | x=number {
                let Token::Number(y) = x else { unreachable!() };
                data.push('p');
                y
            };
    }

    #[test]
    fn repeated_value_shifts_keep_the_last_token_at_eof() {
        let input = [Add, Number(1), Number(2), Number(4), Number(8)];
        let expected = super::Reference::<Parser, Data, StartExtracter>::new(vec![])
            .parse(input)
            .unwrap();
        assert_eq!(expected, (15, vec!['n', 'r', 'r', 'r']));
        for split in 0..=input.len() {
            let mut ctx = StartContext::new(vec![]);
            for &token in &input[..split] {
                ctx.feed(token).unwrap();
            }
            assert_eq!(ctx.parse(input[split..].iter().copied()).unwrap(), expected);
        }
    }

    #[test]
    fn conditional_unit_reductions_preserve_actions() {
        #[cfg(not(feature = "tree"))]
        {
            use rusty_lr::parser::semantic_value::SemanticValue;
            assert!(Data::COMPILED_BATCH);
        }
        let input = [Number(2), Mul, Number(3), Add, Number(4), End];
        let expected = super::Reference::<Parser, Data, StartExtracter>::new(vec![])
            .parse(input)
            .unwrap();
        assert_eq!(expected, (10, vec!['p', '*', 's', 'p', '+']));
        for split in 0..=input.len() {
            let mut ctx = StartContext::new(vec![]);
            for &token in &input[..split] {
                ctx.feed(token).unwrap();
            }
            assert_eq!(ctx.parse(input[split..].iter().copied()).unwrap(), expected);
        }

        // A rejection in the second action must keep its real origin,
        // lookahead and branch-local user data.
        for input in [vec![Number(-1), End], vec![Number(-1), Mul, Number(2), Add]] {
            let reference = super::Reference::<Parser, Data, StartExtracter>::new(vec![])
                .parse(input.iter().copied())
                .unwrap_err()
                .into_syntax()
                .unwrap();
            assert_eq!(reference.input_index, input.len() - 1);
            let mut ctx = StartContext::new(vec![]);
            let actions = if input.len() == 2 { "ps" } else { "p*s" };
            let plain = ctx.parse(input).unwrap_err().into_syntax().unwrap();
            assert_eq!(
                plain.branch_errors[0].userdata().iter().collect::<String>(),
                actions
            );
            assert_eq!(format!("{plain:?}"), format!("{reference:?}"));
            assert!(ctx.is_invalid());
        }
    }
}

mod separators {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Values;
        Values(Vec<u8, $allocator>): xs=$sep([b'0'-b'9'], b',', +) b';'! { xs }
            | b'!'! xs=[b'0'-b'9']+ b';'! { xs };
    }

    #[test]
    fn iterator_and_slice_keep_pending_separators() {
        #[cfg(not(feature = "tree"))]
        {
            use rusty_lr::parser::semantic_value::SemanticValue;
            assert!(Data::COMPILED_BATCH && Data::HAS_BYTE_RUNS);
        }
        for input in [
            "1,2;",
            "1,2?",
            "1,2;?",
            "1,2,3,4,5;",
            "1,2,3,4,5,6,7,8,9,0,1,2,3,4,5,6,7,8,9,0;",
            "1,2,3,4,5,6,7,8,9,0,1,2,3,4,5,6,7,8,9,;",
            "1,2,3,4,",
            "1,2,3,4,,5;",
            "1,2,3,4,;",
            "!1234567890;",
            "!1234567890?",
            "!1234",
        ] {
            let expected =
                super::Reference::<Parser, Data, ValuesExtracter>::new(()).parse(input.bytes());
            for split in 0..=input.len() {
                let (head, tail) = input.split_at(split);
                let mut ctx = ValuesContext::new(());
                let mut bytes = head.bytes();
                let mut ended = false;
                let actual = ctx
                    .feed_many(core::iter::from_fn(|| {
                        assert!(!ended, "polled past a pending separator");
                        let next = bytes.next();
                        ended = next.is_none();
                        next
                    }))
                    .and_then(|()| ctx.parse(tail.as_bytes()));
                match (&expected, &actual) {
                    (Ok(left), Ok(right)) => assert_eq!(left, right),
                    (Err(left), Err(right)) => {
                        assert_eq!(format!("{left:?}"), format!("{right:?}"))
                    }
                    _ => panic!("different result for {input:?} at {split}"),
                }
            }
        }
    }
}

mod run_exit {
    rusty_lr::lr1! {
        %tokentype u8;
        %optimize speed;
        %start Rows;
        %userdata Vec<usize>;
        %error &'static str;
        Rows(usize): rows=Row+ { rows.len() };
        Row(usize): List b';'! { 1 };
        List: xs=$sep([b'0'-b'9'], b',', +) {
            assert_eq!(lookahead.to_term(), Some(&b';'));
            data.push(xs.len());
            if xs.len() == 2 { return Err("two items"); }
        };
    }

    #[test]
    fn delimiter_rejection_keeps_the_origin_and_lookahead() {
        #[cfg(not(feature = "tree"))]
        {
            use rusty_lr::parser::semantic_value::SemanticValue;
            assert!(Data::COMPILED_BATCH && Data::HAS_BYTE_RUNS);
        }
        let input = "1,2,3;4,5;6;";
        let reference = super::Reference::<Parser, Data, RowsExtracter>::new(vec![])
            .parse(input.bytes())
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(reference.input_index, 9);
        assert_eq!(reference.branch_errors[0].userdata(), &[3, 2]);
        for split in 0..=input.len() {
            let (head, tail) = input.split_at(split);
            let mut ctx = RowsContext::new(vec![]);
            let err = ctx
                .feed_many(head.as_bytes())
                .and_then(|()| ctx.parse(tail.bytes()))
                .unwrap_err()
                .into_syntax()
                .unwrap();
            assert_eq!(
                format!("{err:?}"),
                format!("{reference:?}"),
                "split at {split}"
            );
            assert!(ctx.is_invalid());
        }
    }
}

mod counted_text {
    // Distinct escapes put this scanner on the compact driver, with
    // a length-only cycle for ordinary characters and a separate exit.
    rusty_lr::lr1! {
        %tokentype char;
        %start Text;
        Text(usize): xs=Item* '"'! { xs.len() };
        Item(char): c=[^'"' '\\'] { c }
           | '\\' 'a' { 'a' } | '\\' 'b' { 'b' } | '\\' 'c' { 'c' }
           | '\\' 'd' { 'd' } | '\\' 'e' { 'e' } | '\\' 'f' { 'f' }
           | '\\' 'g' { 'g' } | '\\' 'h' { 'h' } | '\\' 'i' { 'i' }
           | '\\' 'j' { 'j' } | '\\' 'k' { 'k' } | '\\' 'l' { 'l' }
           | '\\' 'm' { 'm' } | '\\' 'n' { 'n' } | '\\' 'o' { 'o' };
    }

    #[test]
    fn pending_character_counts_scalars_across_chunks() {
        #[cfg(not(feature = "tree"))]
        {
            use rusty_lr::parser::semantic_value::SemanticValue;
            assert!(Data::COMPILED_BATCH && Data::HAS_BYTE_RUNS);
            let table = <Parser as rusty_lr::parser::Parser>::DIRECT.unwrap();
            // Enough live cells to select the compact driver.
            assert!(table.actions.iter().filter(|&&action| action != 0).count() > 256);
        }
        let run = "é한🦀x".repeat(17);
        let input = format!("{run}\\a{run}\"");
        type Reference = super::Reference<Parser, Data, TextExtracter>;
        let expected = Reference::new(()).parse(input.chars()).unwrap();
        assert_eq!(expected.0, 2 * run.chars().count() + 1);
        for (split, _) in input.char_indices() {
            let (head, tail) = input.split_at(split);
            let mut scalar = Reference::new(());
            scalar.feed_many(head.chars()).unwrap();
            let mut fast = TextContext::new(());
            fast.feed_many(head).unwrap();
            assert!(
                fast.state_stack().eq(scalar.state_stack()),
                "split at {split}"
            );
            assert_eq!(fast.parse(tail).unwrap(), expected);
        }
        let mut fast = TextContext::new(());
        fast.feed('a').unwrap();
        let bad = format!("{run}\\z");
        let err = fast.parse(bad.as_str()).unwrap_err().into_syntax().unwrap();
        assert_eq!(err.input_index, run.chars().count() + 2);
    }
}

// E has two possible gotos. Each is already consumed by A or B before
// the lookahead shifts, so neither may start another unit reduction.
mod empty_suffix {
    #[derive(Debug, Clone, Copy)]
    pub enum Token {
        Left,
        Right,
        End,
    }
    rusty_lr::lr1! {
        %tokentype Token;
        %token left Token::Left;
        %token right Token::Right;
        %token end Token::End;
        %optimize speed;
        %start S;
        %userdata Vec<char>;
        S(usize): a=A end! { a } | b=B end! { b };
        A(usize): left! e=E { data.push('a'); e+1 };
        B(usize): right! e=E { data.push('b'); e+2 };
        E(usize): { data.push('e'); 10 };
    }
    #[test]
    fn empty_suffix_preserves_each_predecessor() {
        for (token, n, action) in [(Token::Left, 11, 'a'), (Token::Right, 12, 'b')] {
            let mut ctx = SContext::new(vec![]);
            assert_eq!(
                ctx.parse([token, Token::End]).unwrap(),
                (n, vec!['e', action])
            );
        }
    }
}

mod ignored_items {
    #[derive(Clone, Copy, Debug)]
    pub enum Token {
        Plus,
        Star,
        Item,
        End,
    }

    rusty_lr::lr1! {
        %tokentype Token;
        %token plus Token::Plus;
        %token star Token::Star;
        %token item Token::Item;
        %token end Token::End;
        %start Sequence;
        Sequence(u8): plus item+! end { 1 } | star item*! end { 2 };
    }

    #[test]
    fn shared_item_class_preserves_each_loop_and_its_exit() {
        use Token::*;
        #[cfg(not(feature = "tree"))]
        {
            use rusty_lr::parser::semantic_value::SemanticValue;
            const { assert!(Data::COMPILED_BATCH) };
        }
        for (tag, expected) in [(Plus, 1), (Star, 2)] {
            for count in [0, 1, 2, 127] {
                let mut fast = SequenceContext::new(());
                let mut reference = super::Reference::<Parser, Data, SequenceExtracter>::new(());
                for token in core::iter::once(tag).chain(core::iter::repeat_n(Item, count)) {
                    fast.feed(token).unwrap();
                    reference.feed(token).unwrap();
                    assert!(fast.state_stack().eq(reference.state_stack()));
                }
                let error = fast.clone().feed(Plus).unwrap_err().into_syntax().unwrap();
                assert_eq!(error.input_index, count + 1);
                if count == 0 && matches!(tag, Plus) {
                    assert!(fast.feed(End).is_err());
                } else {
                    fast.feed(End).unwrap();
                    assert_eq!(fast.accept().unwrap(), (expected, ()));
                    assert_eq!(reference.parse([End]).unwrap(), (expected, ()));
                }
            }
        }
    }
}
