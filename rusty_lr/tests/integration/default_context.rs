use std::marker::PhantomData;

use rusty_lr::lr1;

mod default_trait {
    use super::*;

    #[derive(Clone, Debug, PartialEq)]
    pub struct Counter(u32);

    impl Default for Counter {
        fn default() -> Self {
            Self(41)
        }
    }

    lr1! {
        %tokentype char;
        %userdata Counter;
        %start Expr;
        %start Letter;

        Expr(u32): '+' { data.0 += 1; data.0 };
        Letter(char): c='a' { c };
    }

    #[derive(Default)]
    struct Session {
        expr: ExprContext,
        letter: LetterContext,
    }

    #[test]
    fn default_initializes_each_start_with_its_own_userdata() {
        let input = "+";
        let expected = (42, Counter(42));
        assert_eq!(ExprContext::default().parse(input).unwrap(), expected);

        let mut session = Session::default();
        assert_eq!(session.expr.parse(input).unwrap(), expected);
        assert_eq!(session.letter.parse("a").unwrap(), ('a', Counter(41)));
    }
}

mod clone_trait {
    use super::*;

    struct CloneProbe<T>(PhantomData<T>);

    impl<T> CloneProbe<T> {
        const fn new() -> Self {
            Self(PhantomData)
        }
    }

    trait IsClone {
        fn is_clone(&self) -> bool {
            true
        }
    }
    impl<T: Clone> IsClone for &CloneProbe<T> {}

    trait IsNotClone {
        fn is_clone(&self) -> bool {
            false
        }
    }
    impl<T> IsNotClone for CloneProbe<T> {}

    macro_rules! implements_clone {
        ($ty:ty) => {
            (&&CloneProbe::<$ty>::new()).is_clone()
        };
    }

    mod non_clone_storage {
        use rusty_lr::lr1;

        pub struct NotClone;

        lr1! {
            %tokentype char;
            %start S;
            S(NotClone): { NotClone };
        }
    }

    mod clone_storage {
        use rusty_lr::lr1;

        #[derive(Clone)]
        pub struct CloneValue;

        lr1! {
            %tokentype char;
            %start S;
            S(CloneValue): { CloneValue };
        }
    }

    #[test]
    fn context_clone_follows_storage_and_userdata_bounds() {
        assert!(!implements_clone!(non_clone_storage::NotClone));
        assert!(!implements_clone!(non_clone_storage::Data));
        assert!(!implements_clone!(non_clone_storage::SContext));

        assert!(implements_clone!(clone_storage::CloneValue));
        assert!(implements_clone!(clone_storage::Data));
        assert!(implements_clone!(clone_storage::SContext));
        let mut ctx = clone_storage::SContext::with_default_userdata();
        let mut cloned = ctx.clone();
        let _ = ctx.accept().unwrap();
        let _ = cloned.accept().unwrap();

        assert!(implements_clone!(clone_storage::SDfsContext));
        assert_eq!(
            std::any::TypeId::of::<clone_storage::SContext>(),
            std::any::TypeId::of::<clone_storage::SDfsContext>()
        );

        let mut dfs: clone_storage::SDfsContext = clone_storage::SContext::with_default_userdata();
        let mut dfs_cloned = dfs.clone();
        let _ = dfs.accept().unwrap();
        let _ = dfs_cloned.accept().unwrap();
    }
}

mod precedence_and_malformed {
    use super::*;

    lr1! {
        %tokentype char;
        %userdata Vec<&'static str>;
        %start Expr;

        %left '+';
        %left '*';
        %right '^';

        Digit(i32): d=['0'-'9'] { d.to_digit(10).unwrap() as i32 };

        Expr(i32)
            : left=Expr '+' right=Expr {
                data.push("add");
                left + right
            }
            | left=Expr '*' right=Expr {
                data.push("mul");
                left * right
            }
            | left=Expr '^' right=Expr {
                data.push("pow");
                left.pow(right as u32)
            }
            | '(' Expr ')' { Expr }
            | Digit
            ;
    }

    mod nonassoc_expr {
        use rusty_lr::lr1;

        lr1! {
            %tokentype char;
            %start Expr;
            %precedence '=';

            Atom(&'static str): 'a' { "a" };
            Expr(&'static str): Expr '=' Expr { "eq" } | Atom;
        }
    }

    fn parse(input: &str) -> (i32, Vec<&'static str>) {
        let mut ctx = ExprContext::new(Vec::new());
        for ch in input.chars() {
            ctx.feed(ch).unwrap();
        }
        ctx.accept().unwrap()
    }

    #[test]
    fn precedence_associativity_and_malformed_inputs() {
        let init = ExprContext::new(Vec::new());
        assert_eq!(init.state_stack().count(), 1);

        assert_eq!(parse("2+3*4+5").0, 19);
        assert_eq!(parse("2^3^2").0, 512);
        assert_eq!(parse("2+3*4").1, ["mul", "add"]);

        let mut bad = ExprContext::new(Vec::new());
        bad.feed('2').unwrap();
        bad.feed('+').unwrap();
        assert!(bad.feed('*').is_err());

        let mut incomplete = nonassoc_expr::ExprContext::with_default_userdata();
        for ch in "a=a=".chars() {
            incomplete.feed(ch).unwrap();
        }
        assert!(incomplete.accept().is_err());
    }
}

mod pattern_operators {
    use super::*;

    lr1! {
        %tokentype char;
        %start Csv;

        Digit(i32): d=['0'-'9'] { d.to_digit(10).unwrap() as i32 };

        Signed(i32): sign='-'? Digit {
            if sign.is_some() { -Digit } else { Digit }
        };

        Csv(i32): values=$sep(Signed, ',', +) {
            values.into_iter().sum()
        };
    }

    #[test]
    fn optional_and_separated_patterns_valid_and_invalid() {
        let mut ctx = CsvContext::with_default_userdata();
        for ch in "-1,2,3".chars() {
            ctx.feed(ch).unwrap();
        }
        assert_eq!(ctx.accept().unwrap(), (4, ()));

        let empty = CsvContext::with_default_userdata();
        let mut empty = empty;
        assert!(empty.accept().is_err());

        let mut trailing = CsvContext::with_default_userdata();
        trailing.feed('1').unwrap();
        trailing.feed(',').unwrap();
        assert!(trailing.accept().is_err());
    }
}

mod recovery_and_userdata {
    use super::*;

    #[derive(Debug, Clone, PartialEq, Eq)]
    pub enum Token {
        Num(i32),
        Semi,
        Junk,
    }

    lr1! {
        %tokentype Token;
        %userdata Vec<std::ops::Range<usize>>;
        %location std::ops::Range<usize>;
        %start Items;
        %allow unused_terminals(junk);

        %token num Token::Num(_);
        %token semi Token::Semi;
        %token junk Token::Junk;

        Items(Vec<i32, $allocator>): items=Item* { items };

        Item(i32)
            : num semi {
                let Token::Num(n) = num else { unreachable!() };
                n
            }
            | error semi {
                data.push(@error.clone());
                -1
            }
            ;
    }

    mod sync_reduce_chain {
        use rusty_lr::lr1;

        lr1! {
            %optimize none;
            %tokentype char;
            %location std::ops::Range<usize>;
            %userdata Vec<std::ops::Range<usize>>;
            %start S;

            S(&'static str): error Tail {
                data.push(@error.clone());
                "recovered"
            };
            Tail(()): Empty 's' { () };
            Empty(()): "" { () };
        }
    }

    #[test]
    fn panic_mode_recovery_reduce_chain_sync_and_missing_sync() {
        let mut ctx = ItemsContext::new(Vec::new());
        ctx.feed_location(Token::Num(7), 0..1).unwrap();
        ctx.feed_location(Token::Semi, 1..2).unwrap();
        ctx.feed_location(Token::Junk, 2..3).unwrap();
        ctx.feed_location(Token::Junk, 3..4).unwrap();
        ctx.feed_location(Token::Semi, 4..5).unwrap();
        let (items, spans) = ctx.accept().unwrap();
        assert_eq!(items, [7, -1]);
        assert_eq!(spans, [2..4]);

        let mut no_sync = ItemsContext::new(Vec::new());
        no_sync.feed_location(Token::Junk, 0..1).unwrap();
        assert!(no_sync.accept().is_err());

        let mut chain = sync_reduce_chain::SContext::new(Vec::new());
        chain.feed_location('s', 0..1).unwrap();
        let (val, spans) = chain.accept().unwrap();
        assert_eq!(val, "recovered");
        assert_eq!(spans, [0..0]);
    }
}

mod recursion_and_cycles {
    use super::*;

    lr1! {
        %lalr;
        %tokentype char;
        %start List;

        Elem(char): ch=['a'-'c'] { ch };
        List(Vec<char>)
            : List Elem {
                let mut list = List;
                list.push(Elem);
                list
            }
            | "" { Vec::new() }
            ;
    }

    mod cycle {
        use rusty_lr::lr1;

        lr1! {
            %lalr;
            %tokentype char;
            %start S;

            S(String): A;
            A(String): 'a' B { format!("a{}", B) } | 'x' { "x".to_string() };
            B(String): 'b' A { format!("b{}", A) } | 'y' { "y".to_string() };
        }
    }

    #[test]
    fn nullable_left_recursion_and_productive_cycles() {
        let mut list = ListContext::with_default_userdata();
        for ch in "abca".chars() {
            list.feed(ch).unwrap();
        }
        assert_eq!(list.accept().unwrap(), (vec!['a', 'b', 'c', 'a'], ()));

        for (input, expected) in [("abx", "abx"), ("ay", "ay")] {
            let mut s = cycle::SContext::with_default_userdata();
            for ch in input.chars() {
                s.feed(ch).unwrap();
            }
            assert_eq!(s.accept().unwrap(), (expected.to_string(), ()));
        }
    }
}

mod reduce_action_errors_and_lifecycle {
    use super::*;

    lr1! {
        %tokentype char;
        %error &'static str;
        %start Number;

        Digit(u32): d=['0'-'9'] { d.to_digit(10).unwrap() };
        Number(u32): digits=Digit+ {
            let value = digits.into_iter().fold(0, |acc, digit| acc * 10 + digit);
            if value <= 255 { value } else { return Err("number is larger than u8"); }
        };
    }

    mod err_userdata {
        use rusty_lr::lr1;

        lr1! {
            %optimize none;
            %tokentype char;
            %userdata Vec<&'static str>;
            %error &'static str;
            %start S;

            S(()): A 'y' { () };
            A(()): 'x' {
                data.push("reduced a");
                if true {
                    return Err("bad a");
                }
                ()
            };
        }
    }

    #[test]
    fn reduce_action_rejection_and_context_consumption_vs_reuse() {
        let mut ok = NumberContext::with_default_userdata();
        for ch in "255".chars() {
            ok.feed(ch).unwrap();
        }
        assert_eq!(ok.accept().unwrap(), (255, ()));

        let mut too_large = NumberContext::with_default_userdata();
        for ch in "256".chars() {
            too_large.feed(ch).unwrap();
        }
        assert!(too_large.accept().is_err());

        // Even an early EOF ends the parse.
        let mut reuse = NumberContext::with_default_userdata();
        let too_early = reuse.accept().unwrap_err().into_syntax().unwrap();
        assert_eq!(too_early.branch_errors[0].reduce_action_error(), None);
        assert!(!too_early.is_invalid_context());
        assert!(reuse.is_invalid());
        let mut reuse = NumberContext::with_default_userdata();
        reuse.feed('7').unwrap();
        assert_eq!(reuse.accept().unwrap(), (7, ()));
        #[cfg(not(debug_assertions))]
        assert!(
            reuse
                .feed('8')
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );

        // ReduceAction error moves userdata out and consumes context.
        let mut ctx = err_userdata::SContext::new(vec!["seed"]);
        ctx.feed('x').unwrap();
        let err = ctx.feed('y').unwrap_err().into_syntax().unwrap();
        assert_eq!(
            err.branch_errors[0].reduce_action_error().unwrap(),
            &"bad a"
        );
        assert_eq!(err.branch_errors[0].userdata(), &vec!["seed", "reduced a"]);
        assert!(ctx.userdata_all().next().is_none());
        assert!(!ctx.can_feed(&'y'));
        assert!(!ctx.can_accept());

        assert!(ctx.is_invalid());
        #[cfg(not(debug_assertions))]
        {
            let consumed = ctx.feed('y').unwrap_err().into_syntax().unwrap();
            assert!(consumed.is_invalid_context());
            assert!(consumed.branch_errors.is_empty());
        }
    }
}
