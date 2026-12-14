use rusty_lr::{Location, lr1};

/// Custom non-trivial `Location` that records the exact merge structure of every
/// `Location::new(stack, len)` call so tests can verify 100% identical merge history
/// between `%nooptim;` and optimized (folded) parsers.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum TraceLoc {
    Token(usize),
    Empty(Option<Box<TraceLoc>>),
    Merge(Vec<TraceLoc>),
}

impl Default for TraceLoc {
    fn default() -> Self {
        TraceLoc::Token(0)
    }
}

impl Location for TraceLoc {
    fn new<'a>(mut stack: impl Iterator<Item = &'a Self> + Clone, len: usize) -> Self
    where
        Self: 'a,
    {
        if len == 0 {
            TraceLoc::Empty(stack.next().cloned().map(Box::new))
        } else {
            let mut items: Vec<TraceLoc> = stack.take(len).cloned().collect();
            items.reverse();
            TraceLoc::Merge(items)
        }
    }
}

/// Differential test across terminal & non-terminal `A+`, `A*`, `A?`, `$sep(A, D, +)`,
/// `$sep(A, D, *)`, custom `Location` merge trees, `expected_token`, `can_feed`,
/// `can_accept`, `NoAction` retry, `Clone`, and `#[cfg(feature = "tree")]`.
mod patterns_differential {
    use super::*;

    #[derive(Clone, Debug, PartialEq, Eq)]
    pub enum Tok {
        Tag(u8),
        Letter(char),
        Comma,
        Semi,
        LBracket,
        RBracket,
        Other(char),
    }

    impl std::fmt::Display for Tok {
        fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            write!(f, "{:?}", self)
        }
    }

    fn lex(s: &str) -> Vec<Tok> {
        s.chars()
            .map(|c| match c {
                '0'..='9' => Tok::Tag(c as u8 - b'0'),
                'a'..='z' => Tok::Letter(c),
                ',' => Tok::Comma,
                ';' => Tok::Semi,
                '[' => Tok::LBracket,
                ']' => Tok::RBracket,
                other => Tok::Other(other),
            })
            .collect()
    }

    macro_rules! define_pattern_grammar {
        ($mod_name:ident, $($extra:tt)*) => {
            mod $mod_name {
                use super::*;

                lr1! {
                    $($extra)*
                    %tokentype Tok;
                    %token T0 Tok::Tag(0);
                    %token T1 Tok::Tag(1);
                    %token T2 Tok::Tag(2);
                    %token T3 Tok::Tag(3);
                    %token T4 Tok::Tag(4);
                    %token T5 Tok::Tag(5);
                    %token T6 Tok::Tag(6);
                    %token T7 Tok::Tag(7);
                    %token T8 Tok::Tag(8);
                    %token T9 Tok::Tag(9);
                    %token Letter Tok::Letter(_);
                    %token Comma Tok::Comma;
                    %token Semi Tok::Semi;
                    %token LBracket Tok::LBracket;
                    %token RBracket Tok::RBracket;
                    %location TraceLoc;
                    %start Root;

                    Item((char, TraceLoc)):
                        LBracket c=Letter RBracket {
                            let Tok::Letter(ch) = c else { unreachable!() };
                            (ch, (@$).clone())
                        }
                        ;

                    Root((String, TraceLoc)):
                        // 1. Terminal A+
                        T1 xs=Letter+ Semi {
                            let s: String = xs.into_iter().map(|t| match t { Tok::Letter(c) => c, _ => unreachable!() }).collect();
                            (format!("tplus:{}", s), (@$).clone())
                        }
                        // 2. Terminal A*
                        | T2 xs=Letter* Semi {
                            let s: String = xs.into_iter().map(|t| match t { Tok::Letter(c) => c, _ => unreachable!() }).collect();
                            (format!("tstar:{}", s), (@$).clone())
                        }
                        // 3. Terminal A?
                        | T3 x=Letter? Semi {
                            let c = x.map(|t| match t { Tok::Letter(c) => c, _ => unreachable!() });
                            (format!("topt:{:?}", c), (@$).clone())
                        }
                        // 4. Terminal $sep(A, D, +)
                        | T4 xs=$sep(Letter, Comma, +) Semi {
                            let s: String = xs.into_iter().map(|t| match t { Tok::Letter(c) => c, _ => unreachable!() }).collect();
                            (format!("tsep+:{}", s), (@$).clone())
                        }
                        // 5. Terminal $sep(A, D, *)
                        | T5 xs=$sep(Letter, Comma, *) Semi {
                            let s: String = xs.into_iter().map(|t| match t { Tok::Letter(c) => c, _ => unreachable!() }).collect();
                            (format!("tsep*:{}", s), (@$).clone())
                        }
                        // 6. NonTerminal A+
                        | T6 xs=Item+ Semi {
                            let s: String = xs.into_iter().map(|(c, _)| c).collect();
                            (format!("ntplus:{}", s), (@$).clone())
                        }
                        // 7. NonTerminal A*
                        | T7 xs=Item* Semi {
                            let s: String = xs.into_iter().map(|(c, _)| c).collect();
                            (format!("ntstar:{}", s), (@$).clone())
                        }
                        // 8. NonTerminal A?
                        | T8 x=Item? Semi {
                            (format!("ntopt:{:?}", x.map(|(c, _)| c)), (@$).clone())
                        }
                        // 9. NonTerminal $sep(A, D, +)
                        | T9 xs=$sep(Item, Comma, +) Semi {
                            let s: String = xs.into_iter().map(|(c, _)| c).collect();
                            (format!("ntsep+:{}", s), (@$).clone())
                        }
                        // 0. NonTerminal $sep(A, D, *)
                        | T0 xs=$sep(Item, Comma, *) Semi {
                            let s: String = xs.into_iter().map(|(c, _)| c).collect();
                            (format!("ntsep*:{}", s), (@$).clone())
                        }
                        ;
                }
            }
        };
    }

    define_pattern_grammar!(opt,);
    define_pattern_grammar!(nooptim, %nooptim;);

    fn expected_terms_opt(ctx: &opt::RootContext) -> Vec<&'static str> {
        let mut v: Vec<_> = ctx.expected_token_str().0.collect();
        v.sort();
        v
    }

    fn expected_terms_nooptim(ctx: &nooptim::RootContext) -> Vec<&'static str> {
        let mut v: Vec<_> = ctx.expected_token_str().0.collect();
        v.sort();
        v
    }

    fn probe_tokens() -> [Tok; 8] {
        [
            Tok::Letter('a'),
            Tok::Letter('b'),
            Tok::Comma,
            Tok::Semi,
            Tok::LBracket,
            Tok::RBracket,
            Tok::Other('!'),
            Tok::Tag(1),
        ]
    }

    fn assert_contexts_match(opt_ctx: &opt::RootContext, nooptim_ctx: &nooptim::RootContext) {
        assert_eq!(opt_ctx.can_accept(), nooptim_ctx.can_accept());
        assert_eq!(
            expected_terms_opt(opt_ctx),
            expected_terms_nooptim(nooptim_ctx)
        );
        for tok in probe_tokens() {
            assert_eq!(
                opt_ctx.can_feed(&tok),
                nooptim_ctx.can_feed(&tok),
                "can_feed({tok:?}) diverged"
            );
        }
    }

    fn run_differential(input: &str) {
        let mut opt_ctx = opt::RootContext::with_default_userdata();
        let mut nooptim_ctx = nooptim::RootContext::with_default_userdata();
        assert_contexts_match(&opt_ctx, &nooptim_ctx);

        for (i, tok) in lex(input).into_iter().enumerate() {
            let loc = TraceLoc::Token(i + 1);
            let r_opt = opt_ctx.feed_location(tok.clone(), loc.clone());
            let r_nooptim = nooptim_ctx.feed_location(tok.clone(), loc);
            assert_eq!(
                r_opt.is_ok(),
                r_nooptim.is_ok(),
                "feed({tok:?}) at idx {i} in {input:?}: opt={r_opt:?}, nooptim={r_nooptim:?}"
            );
            assert_contexts_match(&opt_ctx, &nooptim_ctx);
            if r_opt.is_err() {
                return;
            }
        }

        let a_opt = opt_ctx.accept();
        let a_nooptim = nooptim_ctx.accept();
        assert_eq!(a_opt.is_ok(), a_nooptim.is_ok(), "accept for {input:?}");
        if let (Ok((val_opt, _)), Ok((val_nooptim, _))) = (a_opt, a_nooptim) {
            assert_eq!(
                val_opt, val_nooptim,
                "value+location mismatch for {input:?}"
            );
            #[cfg(feature = "tree")]
            {
                assert_eq!(
                    format!("{}", opt_ctx.to_tree_list()),
                    format!("{}", nooptim_ctx.to_tree_list()),
                    "tree Display mismatch for {input:?}"
                );
                assert_eq!(
                    format!("{:?}", opt_ctx.to_tree_list()),
                    format!("{:?}", nooptim_ctx.to_tree_list()),
                    "tree Debug mismatch for {input:?}"
                );
            }
        }
    }

    #[test]
    fn valid_and_invalid_patterns_match_nooptim() {
        let cases = [
            // Terminal A+
            "1a;",
            "1ab;",
            "1abcde;",
            "1;",
            "1a!",
            "1ab!",
            "1a",
            // Terminal A*
            "2;",
            "2a;",
            "2abcd;",
            "2a!",
            "2ab!",
            // Terminal A?
            "3;",
            "3a;",
            "3ab;",
            "3a!",
            // Terminal $sep(A, ',', +)
            "4a;",
            "4a,b;",
            "4a,b,c,d;",
            "4;",
            "4a,;",
            "4a,b,;",
            "4a!",
            "4a,!",
            "4a,b!",
            // Terminal $sep(A, ',', *)
            "5;",
            "5a;",
            "5a,b;",
            "5a,b,c;",
            "5,a;",
            "5a,;",
            "5a,b,!",
            // NonTerminal A+
            "6[a];",
            "6[a][b];",
            "6[a][b][c];",
            "6;",
            "6[a]!",
            "6[a][b]!",
            // NonTerminal A*
            "7;",
            "7[a];",
            "7[a][b][c];",
            "7[a]!",
            // NonTerminal A?
            "8;",
            "8[a];",
            "8[a][b];",
            "8[a]!",
            // NonTerminal $sep(A, ',', +)
            "9[a];",
            "9[a],[b];",
            "9[a],[b],[c];",
            "9;",
            "9[a],;",
            "9[a],!",
            "9[a],[b]!",
            // NonTerminal $sep(A, ',', *)
            "0;",
            "0[a];",
            "0[a],[b];",
            "0[a],[b],[c];",
            "0,[a];",
            "0[a],;",
            "0[a],[b],!",
        ];

        for case in cases {
            run_differential(case);
        }
    }

    #[test]
    fn noaction_retry_and_clone_match_nooptim() {
        let mut opt_ctx = opt::RootContext::with_default_userdata();
        let mut nooptim_ctx = nooptim::RootContext::with_default_userdata();

        // Feed `4a` then bad token `!`, retry with `,`, bad token `!`, retry with `b`, `;`.
        let steps: &[(char, bool)] = &[
            ('4', true),
            ('a', true),
            ('!', false),
            (',', true),
            ('!', false),
            ('b', true),
            ('!', false),
            (',', true),
            ('c', true),
            (';', true),
        ];

        for (i, &(ch, expected_ok)) in steps.iter().enumerate() {
            let tok = lex(&ch.to_string()).into_iter().next().unwrap();
            let loc = TraceLoc::Token(i + 1);
            let r_opt = opt_ctx.feed_location(tok.clone(), loc.clone());
            let r_nooptim = nooptim_ctx.feed_location(tok, loc);
            assert_eq!(r_opt.is_ok(), expected_ok);
            assert_eq!(r_nooptim.is_ok(), expected_ok);
            assert_contexts_match(&opt_ctx, &nooptim_ctx);

            // Cloning mid-parse (including mid-fold loop) must produce identical continuations.
            if ch == 'b' {
                let mut opt_clone = opt_ctx.clone();
                let mut nooptim_clone = nooptim_ctx.clone();
                opt_clone
                    .feed_location(Tok::Semi, TraceLoc::Token(99))
                    .unwrap();
                nooptim_clone
                    .feed_location(Tok::Semi, TraceLoc::Token(99))
                    .unwrap();
                assert_eq!(
                    opt_clone.accept().unwrap().0,
                    nooptim_clone.accept().unwrap().0
                );
            }
        }

        assert_eq!(opt_ctx.accept().unwrap().0, nooptim_ctx.accept().unwrap().0);
    }
}

/// Valueless left-recursive patterns (`AppendEmptyLoop`), including when the element terminal
/// is ALSO used in a valued branch (`data_used == true`).
mod valueless_left_recursive {
    use super::*;

    macro_rules! define_grammar {
        ($mod_name:ident, $($extra:tt)*) => {
            mod $mod_name {
                use super::*;

                lr1! {
                    $($extra)*
                    %tokentype char;
                    %start Root;

                    Root(String):
                        // Uses `a` as valued so `terminal_classes['a'].data_used == true`.
                        'v' c='a' ';' { format!("val:{}", c) }
                        // Valueless `a+`: `optimize()` strips ruletype to `None` -> `AppendEmptyLoop`!
                        | 'p' 'a'+ ';' { "plus_ok".to_string() }
                        // Valueless `$sep('a', ',', +)` -> `AppendEmptyLoop { pop_extra: 1 }`!
                        | 's' $sep('a', ',', +) ';' { "sep_ok".to_string() }
                        ;
                }
            }
        };
    }

    define_grammar!(opt,);
    define_grammar!(nooptim, %nooptim;);

    #[test]
    fn valueless_append_empty_loop_matches_nooptim() {
        let inputs = [
            "va;",
            "pa;",
            "paa;",
            "paaaaa;",
            "p;",
            "pa!",
            "paa!",
            "sa;",
            "sa,a;",
            "sa,a,a,a;",
            "s;",
            "sa,;",
            "sa,a,!",
        ];
        for input in inputs {
            let mut opt_ctx = opt::RootContext::with_default_userdata();
            let mut nooptim_ctx = nooptim::RootContext::with_default_userdata();
            let mut failed = false;
            for ch in input.chars() {
                assert_eq!(opt_ctx.can_feed(&ch), nooptim_ctx.can_feed(&ch));
                let r1 = opt_ctx.feed(ch);
                let r2 = nooptim_ctx.feed(ch);
                assert_eq!(r1.is_ok(), r2.is_ok(), "input={input:?} ch={ch:?}");
                if r1.is_err() {
                    failed = true;
                    break;
                }
            }
            if !failed {
                assert_eq!(opt_ctx.can_accept(), nooptim_ctx.can_accept());
                let a1 = opt_ctx.accept();
                let a2 = nooptim_ctx.accept();
                assert_eq!(a1.is_ok(), a2.is_ok());
                if let (Ok((v1, _)), Ok((v2, _))) = (a1, a2) {
                    assert_eq!(v1, v2);
                }
            }
        }
    }
}

/// Panic-mode (`error`) recovery inside and around `A+`, `$sep`, and `A?`.
mod error_recovery_differential {
    use super::*;

    macro_rules! define_grammar {
        ($mod_name:ident, $($extra:tt)*) => {
            mod $mod_name {
                use super::*;

                lr1! {
                    $($extra)*
                    %tokentype char;
                    %location std::ops::Range<usize>;
                    %userdata Vec<std::ops::Range<usize>>;
                    %start Root;

                    Root(String):
                        // Recovery around `a+`
                        '1' xs='a'+ ';' { format!("1:{}", xs.into_iter().collect::<String>()) }
                        | '1' error ';' {
                            data.push(@error.clone());
                            "1:err".to_string()
                        }
                        // Recovery right after `a+`
                        | '2' xs='a'+ error ';' {
                            data.push(@error.clone());
                            format!("2:err:{}", xs.into_iter().collect::<String>())
                        }
                        | '2' xs='a'+ ';' { format!("2:{}", xs.into_iter().collect::<String>()) }
                        // Recovery around `$sep(a, ',', +)`
                        | '3' xs=$sep('a', ',', +) ';' { format!("3:{}", xs.into_iter().collect::<String>()) }
                        | '3' error ';' {
                            data.push(@error.clone());
                            "3:err".to_string()
                        }
                        // Recovery around `a?`
                        | '4' x='a'? ';' { format!("4:{:?}", x) }
                        | '4' error ';' {
                            data.push(@error.clone());
                            "4:err".to_string()
                        }
                        ;
                }
            }
        };
    }

    define_grammar!(opt,);
    define_grammar!(nooptim, %nooptim;);

    #[test]
    fn error_panic_recovery_matches_nooptim() {
        let inputs = [
            "1aaa;", "1ax;", "1aax;", "1aaaxxx;", "2aaa;", "2ax;", "2aaxxx;", "3a,a,a;", "3a,x;",
            "3a,a,x;", "3a,ax;", "3ax;", "4;", "4a;", "4ax;", "4x;",
        ];
        for input in inputs {
            let mut opt_ctx = opt::RootContext::new(Vec::new());
            let mut nooptim_ctx = nooptim::RootContext::new(Vec::new());
            for (i, ch) in input.chars().enumerate() {
                assert_eq!(opt_ctx.can_panic(), nooptim_ctx.can_panic());
                let loc = i..(i + 1);
                let r1 = opt_ctx.feed_location(ch, loc.clone());
                let r2 = nooptim_ctx.feed_location(ch, loc);
                assert_eq!(r1.is_ok(), r2.is_ok(), "input={input:?} ch={ch:?}");
            }
            let (v1, d1) = opt_ctx.accept().unwrap();
            let (v2, d2) = nooptim_ctx.accept().unwrap();
            assert_eq!(v1, v2, "value mismatch for {input:?}");
            assert_eq!(d1, d2, "error location mismatch for {input:?}");
        }
    }
}

/// `%precedence` (non-associative) interaction with patterns.
mod nonassoc_differential {
    use super::*;

    macro_rules! define_grammar {
        ($mod_name:ident, $($extra:tt)*) => {
            mod $mod_name {
                use super::*;

                lr1! {
                    $($extra)*
                    %tokentype char;
                    %start Expr;

                    %precedence '=';

                    Letter(char): c=['a'-'z'] { c };
                    Atom(String): xs=Letter+ { xs.into_iter().collect() };

                    Expr(String):
                        l=Expr '=' r=Expr { format!("({}={})", l, r) }
                        | Atom
                        ;
                }
            }
        };
    }

    define_grammar!(opt,);
    define_grammar!(nooptim, %nooptim;);

    #[test]
    fn nonassoc_with_folded_plus_matches_nooptim() {
        let inputs = ["a", "abc", "a=b", "ab=cd", "a=b=c", "ab=cd=ef", "a=", "=a"];
        for input in inputs {
            let mut opt_ctx = opt::ExprContext::with_default_userdata();
            let mut nooptim_ctx = nooptim::ExprContext::with_default_userdata();
            let mut failed = false;
            for ch in input.chars() {
                assert_eq!(opt_ctx.can_feed(&ch), nooptim_ctx.can_feed(&ch));
                let r1 = opt_ctx.feed(ch);
                let r2 = nooptim_ctx.feed(ch);
                assert_eq!(r1.is_ok(), r2.is_ok(), "input={input:?} ch={ch:?}");
                if r1.is_err() {
                    failed = true;
                    break;
                }
            }
            if !failed {
                let a1 = opt_ctx.accept();
                let a2 = nooptim_ctx.accept();
                assert_eq!(a1.is_ok(), a2.is_ok(), "accept for {input:?}");
                if let (Ok((v1, _)), Ok((v2, _))) = (a1, a2) {
                    assert_eq!(v1, v2);
                }
            }
        }
    }
}

/// `userdata` mutations and `ReduceAction` errors inside elements of `A+` and `$sep(A, ',', +)`.
mod userdata_and_reduce_error_differential {
    use super::*;

    macro_rules! define_grammar {
        ($mod_name:ident, $($extra:tt)*) => {
            mod $mod_name {
                use super::*;

                lr1! {
                    $($extra)*
                    %tokentype char;
                    %userdata Vec<char>;
                    %error String;
                    %start Root;

                    Elem(char):
                        c=['a'-'z'] {
                            data.push(c);
                            if c == 'x' {
                                return Err(format!("boom at {}", data.len()));
                            }
                            c
                        }
                        ;

                    Root(String):
                        '1' xs=Elem+ ';' { xs.into_iter().collect() }
                        | '2' xs=$sep(Elem, ',', +) ';' { xs.into_iter().collect() }
                        ;
                }
            }
        };
    }

    define_grammar!(opt,);
    define_grammar!(nooptim, %nooptim;);

    #[test]
    fn reduce_action_error_and_userdata_match_nooptim() {
        let inputs = [
            "1abc;",
            "1x;",
            "1ax;",
            "1abxc;",
            "2a,b,c;",
            "2x;",
            "2a,x;",
            "2a,b,x,c;",
        ];
        for input in inputs {
            let mut opt_ctx = opt::RootContext::new(Vec::new());
            let mut nooptim_ctx = nooptim::RootContext::new(Vec::new());
            let mut errored = false;
            for ch in input.chars() {
                let r1 = opt_ctx.feed(ch);
                let r2 = nooptim_ctx.feed(ch);
                match (r1, r2) {
                    (Ok(()), Ok(())) => {
                        assert_eq!(opt_ctx.userdata(), nooptim_ctx.userdata());
                    }
                    (
                        Err(opt::ParseError::ReduceAction(e1)),
                        Err(nooptim::ParseError::ReduceAction(e2)),
                    ) => {
                        assert_eq!(e1.source, e2.source, "error source for {input:?}");
                        assert_eq!(e1.userdata, e2.userdata, "error userdata for {input:?}");
                        assert_eq!(e1.term, e2.term);
                        // Subsequent feed must report ConsumedContext in both.
                        assert!(matches!(
                            opt_ctx.feed(';'),
                            Err(opt::ParseError::ConsumedContext(_))
                        ));
                        assert!(matches!(
                            nooptim_ctx.feed(';'),
                            Err(nooptim::ParseError::ConsumedContext(_))
                        ));
                        errored = true;
                        break;
                    }
                    (other1, other2) => {
                        panic!(
                            "mismatch on {input:?} ch={ch:?}: opt={other1:?} nooptim={other2:?}"
                        );
                    }
                }
            }
            if !errored {
                let (v1, d1) = opt_ctx.accept().unwrap();
                let (v2, d2) = nooptim_ctx.accept().unwrap();
                assert_eq!(v1, v2);
                assert_eq!(d1, d2);
            }
        }
    }
}

/// Nested patterns (`$sep(A, D+, +)` and `(A?)+`), boxed token/nonterminal types, and LALR(1).
mod nested_boxed_and_lalr_differential {
    use super::*;

    macro_rules! define_nested_boxed {
        ($mod_name:ident, $($extra:tt)*) => {
            mod $mod_name {
                use super::*;

                lr1! {
                    $($extra)*
                    %lalr;
                    %tokentype box char;
                    %location std::ops::Range<usize>;
                    %start Root;

                    BoxedItem(box String):
                        c=['a'-'z'] { c.to_string() }
                        ;

                    Root((Vec<String>, std::ops::Range<usize>)):
                        '1' xs=$sep(BoxedItem, ','+, +) ';' { (xs, (@$).clone()) }
                        | '2' xs=('a'+)? ';' {
                            (
                                xs.map(|v| vec![v.into_iter().collect()])
                                    .unwrap_or_default(),
                                (@$).clone(),
                            )
                        }
                        ;
                }
            }
        };
    }

    define_nested_boxed!(opt,);
    define_nested_boxed!(nooptim, %nooptim;);

    #[test]
    fn nested_sep_and_boxed_lalr_match_nooptim() {
        let inputs = [
            "1a;",
            "1a,b;",
            "1a,,,b,c,,d;",
            "1a,;",
            "1a,,!",
            "2;",
            "2a;",
            "2aaa;",
            "2a!",
        ];
        for input in inputs {
            let mut opt_ctx = opt::RootContext::with_default_userdata();
            let mut nooptim_ctx = nooptim::RootContext::with_default_userdata();
            let mut failed = false;
            for (i, ch) in input.chars().enumerate() {
                let loc = i..(i + 1);
                let r1 = opt_ctx.feed_location(ch, loc.clone());
                let r2 = nooptim_ctx.feed_location(ch, loc);
                assert_eq!(r1.is_ok(), r2.is_ok(), "input={input:?} ch={ch:?}");
                if r1.is_err() {
                    failed = true;
                    break;
                }
            }
            if !failed {
                let a1 = opt_ctx.accept();
                let a2 = nooptim_ctx.accept();
                assert_eq!(a1.is_ok(), a2.is_ok(), "accept for {input:?}");
                if let (Ok((v1, _)), Ok((v2, _))) = (a1, a2) {
                    assert_eq!(v1, v2, "value+loc mismatch for {input:?}");
                }
            }
        }
    }
}

/// Verify that `error` recovery inside a separated list (including after separator `,`)
/// behaves identically between optimized and `%nooptim;` parsers.
mod sep_intermediate_error_differential {
    use super::*;

    macro_rules! define_sep_error_grammar {
        ($mod_name:ident, $($extra:tt)*) => {
            mod $mod_name {
                use super::*;

                lr1! {
                    $($extra)*
                    %tokentype char;
                    %location std::ops::Range<usize>;
                    %userdata Vec<std::ops::Range<usize>>;
                    %start Root;

                    Item(char): '(' c='a' ')' { c };

                    Root(String):
                        xs=$sep(Item, ',', +) ';' { format!("ok:{}", xs.into_iter().collect::<String>()) }
                        | xs=$sep(Item, ',', +) ',' error ';' {
                            data.push(@error.clone());
                            format!("err_after_comma:{}", xs.into_iter().collect::<String>())
                        }
                        ;
                }
            }
        };
    }

    define_sep_error_grammar!(opt,);
    define_sep_error_grammar!(nooptim, %nooptim;);

    #[test]
    fn sep_intermediate_error_matches_nooptim() {
        let inputs = ["(a);", "(a),(a),(a);", "(a),x;", "(a),(a),x;", "(a),(a)x;"];
        for input in inputs {
            let mut o = opt::RootContext::new(Vec::new());
            let mut n = nooptim::RootContext::new(Vec::new());
            let mut failed = false;
            for (i, ch) in input.chars().enumerate() {
                assert_eq!(
                    o.can_panic(),
                    n.can_panic(),
                    "can_panic for {input:?} at {i}"
                );
                let loc = i..(i + 1);
                let ro = o.feed_location(ch, loc.clone());
                let rn = n.feed_location(ch, loc);
                assert_eq!(ro.is_ok(), rn.is_ok(), "input={input:?} ch={ch:?}");
                if rn.is_err() {
                    failed = true;
                    break;
                }
            }
            if !failed {
                let ao = o.accept();
                let an = n.accept();
                assert_eq!(ao.is_ok(), an.is_ok());
                if let (Ok((vo, do_)), Ok((vn, dn))) = (ao, an) {
                    assert_eq!(vo, vn, "value mismatch for {input:?}");
                    assert_eq!(do_, dn, "error span mismatch for {input:?}");
                }
            }
        }
    }
}

/// Verify deterministic grammars that combine linear terminal-shift chains AND pattern
/// reduce-state folding (`Init`, `AppendLoop`, `AppendEmptyLoop`, multi-token separators,
/// and chain-headed loops) match `%nooptim;` across `feed`, `can_feed`, `can_accept`,
/// `expected_token`, locations, and `accept`.
mod chain_and_fold_interaction_differential {
    use super::*;

    macro_rules! define_chain_fold_grammar {
        ($mod_name:ident, $($extra:tt)*) => {
            mod $mod_name {
                use super::*;

                lr1! {
                    $($extra)*
                    %tokentype char;
                    %location std::ops::Range<usize>;
                    %start Root;

                    LitChain(char): "key" c='w' { c };
                    Abc: "abc";

                    Root((String, std::ops::Range<usize>))
                        : "begin" xs=$sep('x', "->", +) "end" {
                            (format!("sep:{}", xs.into_iter().collect::<String>()), (@xs).clone())
                        }
                        | "sep3" xs=$sep('y', "==>", +) "done" {
                            (format!("sep3:{}", xs.into_iter().collect::<String>()), (@xs).clone())
                        }
                        | "kw" xs=LitChain+ ';' {
                            (format!("kw:{}", xs.into_iter().collect::<String>()), (@xs).clone())
                        }
                        | "loop" Abc+ ';' {
                            ("loop".to_string(), (@$).clone())
                        }
                        ;
                }
            }
        };
    }

    define_chain_fold_grammar!(opt,);
    define_chain_fold_grammar!(nooptim, %nooptim;);

    #[test]
    fn linear_shift_chains_and_pattern_folding_match_nooptim() {
        let inputs = [
            "beginxend",
            "beginx->x->xend",
            "beginx->x->end",
            "beginx-xend",
            "sep3ydone",
            "sep3y==>y==>ydone",
            "sep3y==>y==done",
            "sep3y=>ydone",
            "kwkeyw;",
            "kwkeywkeywkeyw;",
            "kwkeyx;",
            "loopabc;",
            "loopabcabcabc;",
            "loopabcab;",
        ];

        let probe_chars = [
            'a', 'b', 'c', 'd', 'e', 'g', 'i', 'k', 'l', 'n', 'o', 'p', 's', 'w', 'x', 'y', '3',
            '-', '=', '>', ';',
        ];

        for input in inputs {
            let mut o = opt::RootContext::with_default_userdata();
            let mut n = nooptim::RootContext::with_default_userdata();
            let mut failed = false;

            for (i, ch) in input.chars().enumerate() {
                assert_eq!(
                    o.can_accept(),
                    n.can_accept(),
                    "can_accept mismatch for {input:?} before step {i}"
                );
                let (ot, _) = o.expected_token_str();
                let (nt, _) = n.expected_token_str();
                assert_eq!(
                    ot.collect::<Vec<_>>(),
                    nt.collect::<Vec<_>>(),
                    "expected_token mismatch for {input:?} before step {i}"
                );
                for probe in probe_chars {
                    assert_eq!(
                        o.can_feed(&probe),
                        n.can_feed(&probe),
                        "can_feed({probe:?}) mismatch for {input:?} before step {i}"
                    );
                }

                let loc = i..(i + 1);
                let ro = o.feed_location(ch, loc.clone());
                let rn = n.feed_location(ch, loc);
                assert_eq!(ro.is_ok(), rn.is_ok(), "input={input:?} step={i} ch={ch:?}");
                if rn.is_err() {
                    failed = true;
                    break;
                }
            }

            if !failed {
                assert_eq!(o.can_accept(), n.can_accept(), "final can_accept {input:?}");
                let ao = o.accept();
                let an = n.accept();
                assert_eq!(ao.is_ok(), an.is_ok(), "accept result for {input:?}");
                if let (Ok((vo, _)), Ok((vn, _))) = (ao, an) {
                    assert_eq!(vo, vn, "value+loc mismatch for {input:?}");
                }
            }
        }
    }
}

/// Verify `%tokentype char` 128-byte ASCII LUT + non-ASCII fallback (including ranges
/// crossing the 0x7F/0x80 boundary) and explicit `@name`/`@$` bindings when `DefaultLocation`
/// elides `location_stack` operations across deterministic, GLR DFS, and GLR BFS contexts.
mod char_ascii_lut_and_noop_location_elision {
    use super::*;

    mod det {
        use super::*;

        lr1! {
            %tokentype char;
            %start Root;

            Digit(char): d=['0'-'9'] { let _ = @d; d };
            Mixed(char): m=['a'-'é'] { let _ = @$; m };
            Hangul(char): h=['가'-'힣'] { let _ = @h; h };

            Root(String):
                Digit Mixed Hangul ';' { let _ = @1; format!("{}{}{}", $1, $2, $3) }
                | "kw" error ';' { let _ = @error; "recovered".to_string() }
                ;
        }
    }

    mod glr {
        use super::*;

        lr1! {
            %glr;
            %tokentype char;
            %start Root;

            Digit(char): d=['0'-'9'] { let _ = @d; d };
            Mixed(char): m=['a'-'é'] { let _ = @$; m };
            Hangul(char): h=['가'-'힣'] { let _ = @h; h };

            Root(String):
                Digit Mixed Hangul ';' { let _ = @1; format!("{}{}{}", $1, $2, $3) }
                | "kw" error ';' { let _ = @error; "recovered".to_string() }
                ;
        }
    }

    #[test]
    fn char_ascii_lut_unicode_fallback_and_noop_location_bindings_work() {
        let valid_inputs = [
            ("5a가;", "5a가"),
            ("9~힣;", "9~힣"),
            ("0\u{0080}한;", "0\u{0080}한"),
            ("3é글;", "3é글"),
            ("kw€!;", "recovered"),
        ];

        for (input, expected) in valid_inputs {
            let mut det_ctx = det::RootContext::with_default_userdata();
            let mut dfs_ctx = glr::RootDfsContext::with_default_userdata();
            let mut bfs_ctx = glr::RootBfsContext::with_default_userdata();
            for ch in input.chars() {
                det_ctx
                    .feed(ch)
                    .unwrap_or_else(|e| panic!("det {input:?} {ch:?}: {e:?}"));
                dfs_ctx
                    .feed(ch)
                    .unwrap_or_else(|e| panic!("dfs {input:?} {ch:?}: {e:?}"));
                bfs_ctx
                    .feed(ch)
                    .unwrap_or_else(|e| panic!("bfs {input:?} {ch:?}: {e:?}"));
            }
            assert_eq!(det_ctx.accept().unwrap().0, expected);
            assert_eq!(dfs_ctx.accept().unwrap().0, expected);
            let bfs_res: Vec<String> = bfs_ctx
                .accept_all()
                .unwrap()
                .into_iter()
                .map(|(v, _)| v)
                .collect();
            assert_eq!(bfs_res, vec![expected.to_string()]);
        }

        // Non-matching non-ASCII codepoint ('€', U+20AC) must fall through to Other and fail.
        for bad in ["5€가;", "5a€;", "€a가;"] {
            let mut det_ctx = det::RootContext::with_default_userdata();
            let mut failed = false;
            for ch in bad.chars() {
                if det_ctx.feed(ch).is_err() {
                    failed = true;
                    break;
                }
            }
            assert!(failed, "expected {bad:?} to fail");
        }
    }
}
