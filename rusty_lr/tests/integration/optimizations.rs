use std::collections::BTreeSet;

use rusty_lr::parser::Parser as ParserTrait;
use rusty_lr::parser::table::ParserTables;
use rusty_lr::{Location, lr1};

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Default)]
pub struct CustomSpan {
    pub start: usize,
    pub end: usize,
}

impl Location for CustomSpan {
    fn join(&self, other: &Self) -> Self {
        Self {
            start: self.start.min(other.start),
            end: self.end.max(other.end),
        }
    }

    fn empty_after(previous: Option<&Self>) -> Self {
        let pos = previous.map_or(0, |s| s.end);
        Self {
            start: pos,
            end: pos,
        }
    }
}

// A noncommutative join that retains every input token in source order,
// independent of unit reductions and list recursion direction.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct TraceLoc {
    tokens: Vec<usize>,
    start: usize,
    end: usize,
}

impl TraceLoc {
    fn token(i: usize) -> Self {
        Self {
            tokens: vec![i],
            // Leave gaps so an empty child on the wrong side is observable.
            start: 10 * i + 3,
            end: 10 * i + 5,
        }
    }
}

impl Location for TraceLoc {
    fn join(&self, other: &Self) -> Self {
        let mut tokens = self.tokens.clone();
        tokens.extend_from_slice(&other.tokens);
        Self {
            tokens,
            start: self.start,
            end: other.end,
        }
    }

    fn empty_after(previous: Option<&Self>) -> Self {
        let pos = previous.map_or(0, |s| s.end);
        Self {
            tokens: vec![],
            start: pos,
            end: pos,
        }
    }
}

fn count_chain_states<P: ParserTrait>() -> usize {
    let tables = P::get_tables();
    let mut count = 0;
    for s in 0..tables.state_count() {
        if tables.is_chain_state(s) {
            assert!(!tables.is_accept(s), "chain state {s} must not accept");
            count += 1;
        }
    }
    count
}

mod static_tables {
    use super::*;
    use rusty_lr::parser::table::{FoldAction, Index};

    lr1! {
        %tokentype u8;
        %start Root;
        Root : b'a'!+ b"hello";
    }

    #[test]
    fn packed_lookups_match_serialized_rows() {
        let tables = Parser::get_tables();
        let rows = &Parser::__ROWS;
        let direct = Parser::DIRECT.unwrap();
        assert!(std::ptr::eq(direct.actions, tables.actions.direct.actions));
        assert!(std::ptr::eq(direct.gotos, tables.actions.direct.gotos));
        assert!(count_chain_states::<Parser>() > 0);
        assert!(!rows.shift_term_folds.is_empty());
        for state in 0..tables.state_count() {
            let range = |offsets: &[u32]| offsets[state] as usize..offsets[state + 1] as usize;
            let terms = range(rows.shift_term_offsets);
            let gotos = range(rows.shift_nonterm_offsets);
            let reductions = &rows.reduce_data[range(rows.reduce_offsets)];
            assert_eq!(
                tables.is_accept(state),
                !tables.is_chain_state(state)
                    && terms.is_empty()
                    && gotos.is_empty()
                    && reductions.is_empty()
            );
            let mut shifts = tables.expected_shift_term(state);
            for slot in terms {
                let raw = rows.shift_term_data[slot];
                let class = TerminalClasses::from_usize((raw & 0x7fff) as usize);
                assert_eq!(shifts.next(), Some(class));
                let (target, fold) = tables
                    .term_action(state, class)
                    .unwrap()
                    .shift_with_fold()
                    .unwrap();
                assert_eq!(Some(target), tables.shift_goto_class(state, class));
                assert_eq!(target.state.into_usize(), ((raw >> 15) & 0xffff) as usize);
                assert_eq!(target.push, raw >> 31 != 0);
                let expected = rows
                    .shift_term_folds
                    .chunks_exact(2)
                    .find(|pair| pair[0] as usize == slot)
                    .map_or(FoldAction::None, |pair| FoldAction::from_packed(pair[1]));
                assert_eq!(fold, expected);
            }
            assert!(shifts.next().is_none());
            let mut nonterms = tables.expected_shift_nonterm(state);
            for &raw in &rows.shift_nonterm_data[gotos] {
                let nt = NonTerminals::from_usize((raw & 0x7fff) as usize);
                assert_eq!(nonterms.next(), Some(nt));
                let target = tables.shift_goto_nonterm(state, nt).unwrap();
                assert_eq!(target.state.into_usize(), ((raw >> 15) & 0xffff) as usize);
                assert_eq!(target.push, raw >> 31 != 0);
            }
            assert!(nonterms.next().is_none());
            let mut rules = tables.expected_reduce_rule(state);
            for cell in reductions.chunks_exact(3) {
                let class = TerminalClasses::from_usize(cell[0] as usize);
                let rule = cell[2] as usize;
                assert_eq!(rules.next().unwrap().into_usize(), rule);
                assert_eq!(tables.reduce(state, class).unwrap().into_usize(), rule);
                assert_eq!(tables.rule(rule).lhs as u32, rows.rule_names[rule]);
                assert_eq!(tables.rule(rule).len as u32, rows.rule_lengths[rule]);
            }
            assert!(rules.next().is_none());
        }
        assert!(RootContext::new(()).parse(b"aahello").is_ok());
        assert!(RootContext::new(()).parse(b"aahell!").is_err());
    }
}

mod static_conflicts_and_recovery {
    use super::*;
    use rusty_lr::parser::table::{Index, ReduceRules};
    use rusty_lr::parser::terminalclass::TerminalClass;

    lr1! {
        %optimize size;
        %tokentype char;
        %start Root;
        %allow reduce_reduce_conflict('b');
        Root(u8): a=A 'b' error ';' { a } | b=B 'b' error ';' { b } | 'z' {{ 3 }};
        A(u8): 'a' {{ 1 }} | 'x' {{ 4 }};
        B(u8): 'a' {{ 2 }} | 'y' {{ 5 }};
    }

    #[test]
    fn sparse_alternatives_survive_recovery_in_order() {
        assert!(Parser::HAS_CONFLICTS && Parser::ERROR_USED && Parser::DIRECT.is_none());
        let tables = Parser::get_tables();
        let b = TerminalClasses::from_term(&'b');
        let state = (0..tables.state_count())
            .find(|&s| tables.reduce(s, b).is_some_and(|r| r.to_iter().len() == 2))
            .unwrap();
        let rules = tables.reduce(state, b).unwrap();
        let lhs: Vec<_> = rules
            .to_iter()
            .map(|i| tables.rule(i.into_usize()).lhs)
            .collect();
        assert_eq!(lhs, [NonTerminals::A, NonTerminals::B]);
        let mut ctx = RootContext::new(());
        let values: Vec<_> = ctx
            .parse_all("ab!;")
            .unwrap()
            .map(Result::unwrap)
            .map(|r| r.0)
            .collect();
        assert_eq!(values, [1, 2]);
        ctx.reset(());
        assert_eq!(ctx.parse("z").unwrap().0, 3);
    }
}

mod linear_shift_chains {
    use super::*;

    mod token_enum {
        use super::*;

        #[derive(Debug, Clone, PartialEq, Eq)]
        pub enum Tok {
            KwLet,
            KwMut,
            Ident(String),
            Colon,
            KwType,
            Eq,
            Num(i64),
            Semi,
            Other,
        }

        macro_rules! def_tok_grammar {
            ($m:ident, $($extra:tt)*) => {
                mod $m {
                    use super::Tok;
                    use rusty_lr::lr1;
                    lr1! {
                        $($extra)*
                        %tokentype Tok;
                        %userdata Vec<String>;
                        %start Stmt;

                        %token kw_let  Tok::KwLet;
                        %token kw_mut  Tok::KwMut;
                        %token ident   Tok::Ident(_);
                        %token colon   Tok::Colon;
                        %token kw_type Tok::KwType;
                        %token eq      Tok::Eq;
                        %token num     Tok::Num(_);
                        %token semi    Tok::Semi;

                        Stmt((String, i64))
                            : kw_let kw_mut id=ident colon kw_type eq val=num semi {
                                let Tok::Ident(name) = id else { unreachable!() };
                                let Tok::Num(n) = val else { unreachable!() };
                                data.push(format!("mut:{name}={n}"));
                                (name, n)
                            }
                            | kw_let id=ident eq val=num semi {
                                let Tok::Ident(name) = id else { unreachable!() };
                                let Tok::Num(n) = val else { unreachable!() };
                                data.push(format!("let:{name}={n}"));
                                (name, n)
                            }
                            ;
                    }
                }
            };
        }
        def_tok_grammar!(opt,);
        def_tok_grammar!(noopt, %optimize none;);

        #[test]
        fn token_enum_chains_match_nooptim_with_valued_tokens_and_mid_chain_recovery() {
            assert!(count_chain_states::<opt::Parser>() > 0);
            assert_eq!(count_chain_states::<noopt::Parser>(), 0);
            assert!(
                opt::Parser::get_tables().state_count() < noopt::Parser::get_tables().state_count()
            );

            let probes = [
                Tok::KwLet,
                Tok::KwMut,
                Tok::Ident("probe".into()),
                Tok::Colon,
                Tok::KwType,
                Tok::Eq,
                Tok::Num(0),
                Tok::Semi,
                Tok::Other,
            ];
            let sequences = [
                vec![
                    Tok::KwLet,
                    Tok::KwMut,
                    Tok::Ident("counter".into()),
                    Tok::Colon,
                    Tok::KwType,
                    Tok::Eq,
                    Tok::Num(42),
                    Tok::Semi,
                ],
                vec![
                    Tok::KwLet,
                    Tok::Ident("answer".into()),
                    Tok::Eq,
                    Tok::Num(99),
                    Tok::Semi,
                ],
            ];

            for seq in sequences {
                let mut o = opt::StmtContext::new(Vec::new());
                let mut n = noopt::StmtContext::new(Vec::new());
                for tok in &seq {
                    assert_eq!(o.can_accept(), n.can_accept());
                    assert_eq!(o.can_panic(), n.can_panic());
                    for p in &probes {
                        assert_eq!(o.can_feed(p), n.can_feed(p));
                    }
                    assert_eq!(
                        o.expected_token_str().0.collect::<Vec<_>>(),
                        n.expected_token_str().0.collect::<Vec<_>>()
                    );
                    assert!(o.clone().feed(Tok::Other).is_err());
                    assert!(n.clone().feed(Tok::Other).is_err());
                    assert!(o.clone().accept().is_err());
                    assert!(n.clone().accept().is_err());

                    let mut o_clone = o.clone();
                    let mut n_clone = n.clone();
                    o_clone.feed(tok.clone()).unwrap();
                    n_clone.feed(tok.clone()).unwrap();
                    assert_eq!(o_clone.can_accept(), n_clone.can_accept());

                    o.feed(tok.clone()).unwrap();
                    n.feed(tok.clone()).unwrap();

                    #[cfg(feature = "tree")]
                    assert_eq!(
                        format!("{:?}", o.to_tree_list()),
                        format!("{:?}", n.to_tree_list())
                    );
                }
                assert_eq!(o.accept().unwrap(), n.accept().unwrap());
            }
        }
    }

    mod char_and_u8_literals {
        use super::*;

        macro_rules! def_char {
            ($m:ident, $($extra:tt)*) => {
                mod $m {
                    use rusty_lr::lr1;
                    lr1! {
                        $($extra)*
                        %tokentype char;
                        %userdata Vec<&'static str>;
                        %start Root;

                        Root(String): p=Prefix v=Val { format!("{}:{}", p, v) } | v=Val { v };
                        Prefix(&'static str): '!' { data.push("prefix:!"); "bang" } | '?' { data.push("prefix:?"); "quest" };
                        Val(String)
                            : "true" { data.push("true"); "T".into() }
                            | "false" { data.push("false"); "F".into() }
                            | "null" { data.push("null"); "N".into() }
                            | "for" { data.push("for"); "FOR".into() }
                            | "format" { data.push("format"); "FORMAT".into() }
                            ;
                    }
                }
            };
        }
        def_char!(opt_char,);
        def_char!(noopt_char, %optimize none;);

        macro_rules! def_u8 {
            ($m:ident, $($extra:tt)*) => {
                mod $m {
                    use rusty_lr::lr1;
                    lr1! {
                        $($extra)*
                        %tokentype u8;
                        %start Val;
                        Val(&'static str)
                            : b"true" { "T" } | b"false" { "F" } | b"null" { "N" }
                            | b"for" { "FOR" } | b"format" { "FORMAT" }
                            ;
                    }
                }
            };
        }
        def_u8!(opt_u8,);
        def_u8!(noopt_u8, %optimize none;);

        #[test]
        fn eager_batches_resume_in_compressed_states() {
            assert!(opt_char::Parser::DIRECT.is_some());
            assert!(noopt_char::Parser::DIRECT.is_none());
            for input in ["!false", "?true", "format", "null"] {
                for split in 0..=input.len() {
                    let mut ctx = opt_char::RootContext::new(Vec::new());
                    ctx.feed_many(input[..split].chars()).unwrap();
                    ctx.debug_check();
                    let mut check = ctx.clone();
                    for ch in input[split..].chars() {
                        check.feed(ch).unwrap();
                    }
                    ctx.feed_many(input[split..].chars()).unwrap();
                    ctx.debug_check();
                    assert_eq!(
                        ctx.state_stack().collect::<Vec<_>>(),
                        check.state_stack().collect::<Vec<_>>()
                    );
                    assert_eq!(ctx.accept().unwrap(), check.accept().unwrap());
                }
            }
            let mut ctx = opt_char::RootContext::new(Vec::new());
            ctx.feed_many("!fa".chars()).unwrap();
            assert!(ctx.clone().accept().is_err());
            let mut remaining = "lxse".chars();
            assert!(ctx.feed_many(&mut remaining).is_err());
            assert_eq!(remaining.as_str(), "se");
            assert!(ctx.is_invalid());
            ctx.debug_check();
        }

        #[test]
        fn char_and_u8_literal_chains_match_nooptim() {
            assert!(count_chain_states::<opt_char::Parser>() > 0);
            assert_eq!(count_chain_states::<noopt_char::Parser>(), 0);
            assert!(
                opt_char::Parser::get_tables().state_count()
                    < noopt_char::Parser::get_tables().state_count()
            );

            let probes: Vec<char> = "trufalseno!mxyz".chars().collect();
            for input in [
                "true", "false", "null", "for", "format", "!true", "!false", "!null", "!for",
                "!format", "tru", "forma", "forx", "trxe", "!falsx", "",
            ] {
                let mut o = opt_char::RootContext::new(Vec::new());
                let mut n = noopt_char::RootContext::new(Vec::new());
                let mut failed = false;
                for ch in input.chars() {
                    assert_eq!(o.can_accept(), n.can_accept());
                    for &p in &probes {
                        assert_eq!(o.can_feed(&p), n.can_feed(&p));
                    }
                    assert_eq!(
                        o.expected_token_str().0.collect::<Vec<_>>(),
                        n.expected_token_str().0.collect::<Vec<_>>()
                    );
                    let or = o.feed(ch);
                    let nr = n.feed(ch);
                    assert_eq!(or.is_ok(), nr.is_ok());
                    if or.is_err() {
                        failed = true;
                        break;
                    }
                }
                if !failed {
                    let (oa, na) = (o.accept(), n.accept());
                    assert_eq!(oa.is_ok(), na.is_ok());
                    if let (Ok(ov), Ok(nv)) = (oa, na) {
                        assert_eq!(ov, nv);
                    }
                }
            }

            assert!(count_chain_states::<opt_u8::Parser>() > 0);
            assert_eq!(count_chain_states::<noopt_u8::Parser>(), 0);
            for input in [
                b"true".as_slice(),
                b"false",
                b"null",
                b"for",
                b"format",
                b"fals",
                b"forz",
                b"nulx",
            ] {
                let mut o = opt_u8::ValContext::with_default_userdata();
                let mut n = noopt_u8::ValContext::with_default_userdata();
                let mut failed = false;
                for &b in input {
                    for &p in b"trufalsenomxyz" {
                        assert_eq!(o.can_feed(&p), n.can_feed(&p));
                    }
                    let or = o.feed(b);
                    let nr = n.feed(b);
                    assert_eq!(or.is_ok(), nr.is_ok());
                    if or.is_err() {
                        failed = true;
                        break;
                    }
                }
                if !failed {
                    assert_eq!(o.accept().ok(), n.accept().ok());
                }
            }
        }
    }

    mod panic_recovery {
        use super::*;

        #[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
        pub enum Stmt {
            Alpha(CustomSpan),
            Beta(CustomSpan),
            Recovered(CustomSpan),
            Synced(CustomSpan),
        }

        macro_rules! def_chain_panic {
            ($m:ident, $($extra:tt)*) => {
                mod $m {
                    use super::{CustomSpan, Stmt};
                    use rusty_lr::lr1;
                    lr1! {
                        $($extra)*
                        %tokentype char;
                        %location CustomSpan;
                        %start Program;
                        Program(Vec<Stmt, $allocator>): items=$sep(Item, ';', +) { items };
                        Item(Stmt)
                            : "abcdef" { Stmt::Alpha(*@$) }
                            | "ghijkl" { Stmt::Beta(*@$) }
                            | error { Stmt::Recovered(@error) }
                            ;
                    }
                }
            };
        }
        def_chain_panic!(plain_opt,);
        def_chain_panic!(plain_noopt, %optimize none;);

        macro_rules! def_err_then_chain {
            ($m:ident, $($extra:tt)*) => {
                mod $m {
                    use super::{CustomSpan, Stmt};
                    use rusty_lr::lr1;
                    lr1! {
                        $($extra)*
                        %tokentype char;
                        %location CustomSpan;
                        %start Doc;
                        Doc(Vec<Stmt, $allocator>): items=Rec+ { items };
                        Rec(Stmt): "true" ';' { Stmt::Alpha(*@$) } | error "sync" { Stmt::Synced(@error) };
                    }
                }
            };
        }
        def_err_then_chain!(etc_opt,);
        def_err_then_chain!(etc_noopt, %optimize none;);

        macro_rules! def_glr_panic {
            ($m:ident, $($extra:tt)*) => {
                mod $m {
                    use super::{CustomSpan, Stmt};
                    use rusty_lr::lr1;
                    lr1! {
                        $($extra)*
                        %tokentype char;
                        %location CustomSpan;
                        %start Program;
                        Program(Vec<Stmt, $allocator>): items=$sep(Item, ';', +) { items };
                        Item(Stmt)
                            : A "abcdef" { Stmt::Alpha(*@$) }
                            | B "abcdxy" { Stmt::Beta(*@$) }
                            | error { Stmt::Recovered(@error) }
                            ;
                        A(()): 'p' { () } | '1' { () };
                        B(()): 'p' { () } | '2' { () };
                    }
                }
            };
        }
        def_glr_panic!(glr_opt,);
        def_glr_panic!(glr_noopt, %optimize none;);

        #[test]
        fn mid_chain_and_error_then_chain_panic_recovery_match_nooptim() {
            // Nonzero sub-offset panic recovery
            let tables = plain_opt::Parser::get_tables();
            assert!(count_chain_states::<plain_opt::Parser>() >= 2);
            assert_eq!(count_chain_states::<plain_noopt::Parser>(), 0);

            let mut o = plain_opt::ProgramContext::with_default_userdata();
            let mut n = plain_noopt::ProgramContext::with_default_userdata();
            let mut saw_nonzero_offset = false;
            for (idx, ch) in "abc!;ghijkl;ghij?;abcdef".chars().enumerate() {
                if ch == '!' || ch == '?' {
                    let top = o.state();
                    assert!(tables.is_chain_state(top));
                    let pushes = o.state_stack().take_while(|&s| s == top).count();
                    assert!(pushes >= 3);
                    saw_nonzero_offset = true;
                }
                assert_eq!(o.can_panic(), n.can_panic());
                let span = CustomSpan {
                    start: idx,
                    end: idx + 1,
                };
                o.feed_location(ch, span).unwrap();
                n.feed_location(ch, span).unwrap();
            }
            assert!(saw_nonzero_offset);
            assert_eq!(o.accept().unwrap(), n.accept().unwrap());

            // Error followed immediately by chain
            assert!(count_chain_states::<etc_opt::Parser>() > 0);
            assert_eq!(count_chain_states::<etc_noopt::Parser>(), 0);
            for input in ["true;xxxsynctrue;", "tr!synctrue;", "tr!abcsyncfalse?sync"] {
                let mut o = etc_opt::DocContext::with_default_userdata();
                let mut n = etc_noopt::DocContext::with_default_userdata();
                for (idx, ch) in input.chars().enumerate() {
                    let span = CustomSpan {
                        start: idx,
                        end: idx + 1,
                    };
                    let or = o.feed_location(ch, span);
                    let nr = n.feed_location(ch, span);
                    assert_eq!(or.is_ok(), nr.is_ok());
                    if or.is_err() {
                        break;
                    }
                }
                assert_eq!(o.accept().ok(), n.accept().ok());
            }

            // GLR nonzero sub-offset mid-chain panic recovery
            let glr_tables = glr_opt::Parser::get_tables();
            assert!(count_chain_states::<glr_opt::Parser>() >= 2);
            assert_eq!(count_chain_states::<glr_noopt::Parser>(), 0);

            for input in [
                "pabcd!;pabcdef;pabc?;pabcdxy",
                "1abcd!;2abcdxy;pabcd!;1abcdef",
            ] {
                let mut o_dfs = glr_opt::ProgramDfsContext::with_default_userdata();
                let mut n_dfs = glr_noopt::ProgramDfsContext::with_default_userdata();
                let mut saw_glr_offset = false;

                for (idx, ch) in input.chars().enumerate() {
                    if ch == '!' || ch == '?' {
                        let top = o_dfs.state();
                        assert!(glr_tables.is_chain_state(top));
                        assert!(o_dfs.state_stack().take_while(|&s| s == top).count() >= 3);
                        saw_glr_offset = true;
                    }
                    assert_eq!(o_dfs.can_panic(), n_dfs.can_panic());
                    let span = CustomSpan {
                        start: 10 * idx + 3,
                        end: 10 * idx + 5,
                    };
                    o_dfs.feed_location(ch, span).unwrap();
                    n_dfs.feed_location(ch, span).unwrap();
                    o_dfs.debug_check();
                }
                assert!(saw_glr_offset);
                let od = o_dfs.clone().accept().unwrap();
                let nd = n_dfs.clone().accept().unwrap();
                let ob: BTreeSet<_> = o_dfs.accept_all().unwrap().map(Result::unwrap).collect();
                let nb: BTreeSet<_> = n_dfs.accept_all().unwrap().map(Result::unwrap).collect();
                assert_eq!(od, nd);
                assert_eq!(ob, nb);
                assert!(ob.contains(&od));
            }
        }
    }

    mod glr_chains {
        use super::*;

        macro_rules! def_glr {
            ($m:ident, $($extra:tt)*) => {
                mod $m {
                    use rusty_lr::lr1;
                    lr1! {
                        $($extra)*
                        %allow reduce_reduce_conflict('s');
                        %allow reduce_reduce_conflict('f');
                        %tokentype char;
                        %userdata Vec<&'static str>;
                        %error &'static str;
                        %start S;

                        S(String)
                            : A "true" { data.push("A:true"); "A:true".into() }
                            | B "trim" { data.push("B:trim"); "B:trim".into() }
                            | C "false" { data.push("C:false"); "C:false".into() }
                            | A "same" { data.push("A:same"); "A:same".into() }
                            | B "same" { data.push("B:same"); "B:same".into() }
                            | D "fail" {
                                data.push("D:fail");
                                if !data.is_empty() { return Err("semantic_fail"); }
                                String::new()
                            }
                            | B "fail" { data.push("B:fail"); "B:fail".into() }
                            ;
                        A(()): 'x' { data.push("rA:x"); } | '1' { data.push("rA:1"); };
                        B(()): 'x' { data.push("rB:x"); } | '2' { data.push("rB:2"); };
                        C(()): 'x' { data.push("rC:x"); } | '3' { data.push("rC:3"); };
                        D(()): 'x' { data.push("rD:x"); } | '4' { data.push("rD:4"); };
                    }
                }
            };
        }
        def_glr!(opt,);
        def_glr!(noopt, %optimize none;);

        #[test]
        fn glr_chains_backtracking_and_mid_chain_restore_match_nooptim() {
            assert!(count_chain_states::<opt::Parser>() > 0);
            assert_eq!(count_chain_states::<noopt::Parser>(), 0);

            let probes: Vec<char> = "xtruimfalsenqz".chars().collect();
            for input in ["xtrue", "xtrim", "xfalse", "xsame", "xfail", "xtrz", "xtr"] {
                let mut o_dfs = opt::SDfsContext::new(Vec::new());
                let mut n_dfs = noopt::SDfsContext::new(Vec::new());

                let mut failed = false;
                for ch in input.chars() {
                    assert_eq!(o_dfs.can_accept(), n_dfs.can_accept());
                    for &p in &probes {
                        let od = o_dfs.can_feed(&p);
                        assert_eq!(od, n_dfs.can_feed(&p));
                    }
                    let r_od = o_dfs.feed(ch);
                    let r_nd = n_dfs.feed(ch);
                    assert_eq!(r_od.is_ok(), r_nd.is_ok());
                    o_dfs.debug_check();
                    if r_od.is_err() {
                        failed = true;
                        break;
                    }
                }
                if !failed {
                    let b_opt: Result<BTreeSet<_>, _> = o_dfs
                        .clone()
                        .accept_all()
                        .map(|iter| iter.map(Result::unwrap))
                        .map(|it| it.collect());
                    let b_noopt: Result<BTreeSet<_>, _> = n_dfs
                        .clone()
                        .accept_all()
                        .map(|iter| iter.map(Result::unwrap))
                        .map(|it| it.collect());
                    if let (Ok(bo), Ok(bn)) = (b_opt, b_noopt) {
                        assert_eq!(bo, bn);
                        let mut d_opt = BTreeSet::new();
                        while !o_dfs.is_invalid() {
                            if let Ok(res) = o_dfs.clone().accept() {
                                d_opt.insert(res);
                            }
                            o_dfs.discard_branch();
                        }
                        assert_eq!(d_opt, bo);
                    } else {
                        assert!(o_dfs.accept().is_err());
                        assert!(n_dfs.accept().is_err());
                    }
                }
            }

            // Mid-chain NoAction reports all branches
            let mut o_dfs = opt::SDfsContext::new(Vec::new());
            let mut n_dfs = noopt::SDfsContext::new(Vec::new());
            for ch in "xtr".chars() {
                o_dfs.feed(ch).unwrap();
                n_dfs.feed(ch).unwrap();
            }
            assert!(o_dfs.clone().feed('?').is_err());
            assert!(n_dfs.clone().feed('?').is_err());
            for ch in "im".chars() {
                o_dfs.feed(ch).unwrap();
                n_dfs.feed(ch).unwrap();
            }
            assert_eq!(o_dfs.accept().unwrap(), n_dfs.accept().unwrap());
        }
    }
}

mod pattern_reduce_folding {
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
            write!(f, "{self:?}")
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

    macro_rules! def_pattern_grammar {
        ($m:ident, $($extra:tt)*) => {
            mod $m {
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

                    Item((char, TraceLoc)): LBracket c=Letter RBracket {
                        let Tok::Letter(ch) = c else { unreachable!() };
                        (ch, (@$).clone())
                    };

                    Root((String, TraceLoc))
                        : T1 xs=Letter+ Semi {
                            let s: String = xs.into_iter().map(|t| match t { Tok::Letter(c) => c, _ => unreachable!() }).collect();
                            (format!("tplus:{s}"), @xs)
                        }
                        | T2 xs=Letter* Semi {
                            let s: String = xs.into_iter().map(|t| match t { Tok::Letter(c) => c, _ => unreachable!() }).collect();
                            (format!("tstar:{s}"), @xs)
                        }
                        | T3 x=Letter? Semi {
                            let c = x.map(|t| match t { Tok::Letter(c) => c, _ => unreachable!() });
                            (format!("topt:{c:?}"), (@$).clone())
                        }
                        | T4 xs=$sep(Letter, Comma, +) Semi {
                            let s: String = xs.into_iter().map(|t| match t { Tok::Letter(c) => c, _ => unreachable!() }).collect();
                            (format!("tsep+:{s}"), (@$).clone())
                        }
                        | T5 xs=$sep(Letter, Comma, *) Semi {
                            let s: String = xs.into_iter().map(|t| match t { Tok::Letter(c) => c, _ => unreachable!() }).collect();
                            (format!("tsep*:{s}"), (@$).clone())
                        }
                        | T6 xs=Item+ Semi {
                            let s: String = xs.into_iter().map(|(c, _)| c).collect();
                            (format!("ntplus:{s}"), (@$).clone())
                        }
                        | T7 xs=Item* Semi {
                            let s: String = xs.into_iter().map(|(c, _)| c).collect();
                            (format!("ntstar:{s}"), (@$).clone())
                        }
                        | T8 x=Item? Semi {
                            (format!("ntopt:{:?}", x.map(|(c, _)| c)), (@$).clone())
                        }
                        | T9 xs=$sep(Item, Comma, +) Semi {
                            let s: String = xs.into_iter().map(|(c, _)| c).collect();
                            (format!("ntsep+:{s}"), (@$).clone())
                        }
                        | T0 xs=$sep(Item, Comma, *) Semi {
                            let s: String = xs.into_iter().map(|(c, _)| c).collect();
                            (format!("ntsep*:{s}"), (@$).clone())
                        }
                        ;
                }
            }
        };
    }
    def_pattern_grammar!(pat_opt,);
    def_pattern_grammar!(pat_noopt, %optimize none;);

    // A terminal shift can fold a list or optional pattern before the
    // reference parser sees its next token. Expose only those pending
    // wrappers. Keep whole user subtrees and their left-to-right order.
    #[cfg(feature = "tree")]
    fn frontier<N: rusty_lr::parser::nonterminal::NonTerminal>(
        trees: &[rusty_lr::tree::Tree<Tok, N>],
    ) -> Vec<String> {
        use rusty_lr::parser::nonterminal::NonTerminalType::{Optional, PlusLeft, PlusRight};
        use rusty_lr::tree::Tree;

        let mut visible = Vec::new();
        for tree in trees {
            match tree {
                Tree::NonTerminal(node)
                    if matches!(
                        node.nonterm.nonterm_type(),
                        Some(PlusLeft | PlusRight | Optional)
                    ) =>
                {
                    visible.extend(frontier(&node.tokens));
                }
                _ => visible.push(tree.to_string()),
            }
        }
        visible
    }

    fn assert_pat_match(o: &pat_opt::RootContext, n: &pat_noopt::RootContext) {
        assert_eq!(o.can_accept(), n.can_accept());
        let mut ov: Vec<_> = o.expected_token_str().0.collect();
        let mut nv: Vec<_> = n.expected_token_str().0.collect();
        ov.sort();
        nv.sort();
        assert_eq!(ov, nv);
        for tok in [
            Tok::Letter('a'),
            Tok::Comma,
            Tok::Semi,
            Tok::LBracket,
            Tok::RBracket,
            Tok::Other('!'),
            Tok::Tag(1),
        ] {
            assert_eq!(o.can_feed(&tok), n.can_feed(&tok));
        }
    }

    #[test]
    fn direct_reductions_preserve_values_and_source_order() {
        assert!(pat_opt::Parser::DIRECT.is_some());
        for input in [
            "1abc;",
            "2;",
            "3;",
            "4a,b,c;",
            "5;",
            "6[a][b];",
            "7;",
            "8[c];",
            "9[a],[b];",
            "0;",
        ] {
            let tokens = lex(input);
            let mut direct = pat_opt::RootContext::with_default_userdata();
            let mut planned = direct.clone();
            for (i, token) in tokens.iter().enumerate() {
                planned
                    .feed_location(token.clone(), TraceLoc::token(i))
                    .unwrap();
            }
            direct
                .feed_many_with_locations(
                    tokens
                        .into_iter()
                        .enumerate()
                        .map(|(i, t)| (t, TraceLoc::token(i))),
                )
                .unwrap();
            direct.debug_check();
            assert_eq!(
                direct
                    .accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .collect::<Vec<_>>(),
                vec![planned.accept().unwrap()]
            );
        }
    }

    #[test]
    fn patterns_noaction_probe_and_clone_match_nooptim() {
        let cases = [
            "1a;",
            "1abcde;",
            "1;",
            "1a!",
            "1a",
            "2;",
            "2abcd;",
            "2a!",
            "3;",
            "3a;",
            "3ab;",
            "4a;",
            "4a,b,c;",
            "4;",
            "4a,;",
            "4a!",
            "5;",
            "5a,b;",
            "5,a;",
            "5a,;",
            "6[a];",
            "6[a][b];",
            "6;",
            "6[a]!",
            "7;",
            "7[a][b];",
            "8;",
            "8[a];",
            "8[a][b];",
            "9[a];",
            "9[a],[b];",
            "9;",
            "9[a],;",
            "0;",
            "0[a],[b];",
            "0,[a];",
            "0[a],[b],!",
        ];
        for input in cases {
            let mut o = pat_opt::RootContext::with_default_userdata();
            let mut n = pat_noopt::RootContext::with_default_userdata();
            assert_pat_match(&o, &n);
            let mut failed = false;
            for (i, tok) in lex(input).into_iter().enumerate() {
                let loc = TraceLoc::token(i + 1);
                let ro = o.feed_location(tok.clone(), loc.clone());
                let rn = n.feed_location(tok, loc);
                assert_eq!(ro.is_ok(), rn.is_ok(), "input={input:?} idx={i}");
                assert_pat_match(&o, &n);
                if ro.is_err() {
                    failed = true;
                    break;
                }
                #[cfg(feature = "tree")]
                {
                    let (opt, reference) = (o.to_tree_list(), n.to_tree_list());
                    if o.can_accept() {
                        assert_eq!(opt.to_string(), reference.to_string(), "{input} at {i}");
                    } else {
                        assert_eq!(frontier(&opt), frontier(&reference), "{input} at {i}");
                    }
                }
            }
            if !failed {
                let ao = o.accept();
                let an = n.accept();
                assert_eq!(ao.is_ok(), an.is_ok(), "accept {input:?}");
                if let (Ok((vo, _)), Ok((vn, _))) = (ao, an) {
                    assert_eq!(vo, vn);
                }
            }
        }

        // NoAction probe & mid-fold clone
        let mut o = pat_opt::RootContext::with_default_userdata();
        let mut n = pat_noopt::RootContext::with_default_userdata();
        for (i, &(ch, ok)) in [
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
        ]
        .iter()
        .enumerate()
        {
            let tok = lex(&ch.to_string()).into_iter().next().unwrap();
            let loc = TraceLoc::token(i + 1);
            if !ok {
                assert!(!o.can_feed(&tok));
                assert!(!n.can_feed(&tok));
                continue;
            }
            assert_eq!(o.feed_location(tok.clone(), loc.clone()).is_ok(), ok);
            assert_eq!(n.feed_location(tok, loc).is_ok(), ok);
            assert_pat_match(&o, &n);
            if ch == 'b' {
                let mut oc = o.clone();
                let mut nc = n.clone();
                oc.feed_location(Tok::Semi, TraceLoc::token(99)).unwrap();
                nc.feed_location(Tok::Semi, TraceLoc::token(99)).unwrap();
                assert_eq!(oc.accept().unwrap().0, nc.accept().unwrap().0);
            }
        }
        assert_eq!(o.accept().unwrap().0, n.accept().unwrap().0);
    }

    mod edge_cases {
        macro_rules! def_nonassoc {
            ($m:ident, $($extra:tt)*) => {
                mod $m {
                    use rusty_lr::lr1;
                    lr1! {
                        $($extra)*
                        %tokentype char;
                        %start Expr;
                        %precedence '=';
                        Letter(char): c=['a'-'z'] { c };
                        Atom(String): xs=Letter+ { xs.into_iter().collect() };
                        Expr(String): l=Expr '=' r=Expr { format!("({}={})", l, r) } | Atom;
                    }
                }
            };
        }
        def_nonassoc!(na_opt,);
        def_nonassoc!(na_noopt, %optimize none;);

        macro_rules! def_reduce_err {
            ($m:ident, $($extra:tt)*) => {
                mod $m {
                    use rusty_lr::lr1;
                    lr1! {
                        $($extra)*
                        %tokentype char;
                        %userdata Vec<char>;
                        %error String;
                        %start Root;
                        Elem(char): c=['a'-'z'] {
                            data.push(c);
                            if c == 'x' { return Err(format!("boom at {}", data.len())); }
                            c
                        };
                        Root(String): '1' xs=Elem+ ';' { xs.into_iter().collect() } | '2' xs=$sep(Elem, ',', +) ';' { xs.into_iter().collect() };
                    }
                }
            };
        }
        def_reduce_err!(re_opt,);
        def_reduce_err!(re_noopt, %optimize none;);

        macro_rules! def_nested_boxed {
            ($m:ident, $($extra:tt)*) => {
                mod $m {
                    use rusty_lr::lr1;
                    lr1! {
                        $($extra)*
                        %lalr;
                        %tokentype box char;
                        %location std::ops::Range<usize>;
                        %start Root;
                        BoxedItem(box String): c=['a'-'z'] { c.to_string() };
                        Root((Vec<String, $allocator>, std::ops::Range<usize>))
                            : '1' xs=$sep(BoxedItem, ','+, +) ';' { (xs, (@$).clone()) }
                            | '2' xs=('a'+)? ';' { ({let mut items=Vec::new_in(allocator); if let Some(v)=xs { items.push(v.into_iter().collect()); } items}, (@$).clone()) }
                            ;
                    }
                }
            };
        }
        def_nested_boxed!(nb_opt,);
        def_nested_boxed!(nb_noopt, %optimize none;);

        macro_rules! def_recovery_and_chain {
            ($m:ident, $($extra:tt)*) => {
                mod $m {
                    use rusty_lr::lr1;
                    lr1! {
                        $($extra)*
                        %tokentype char;
                        %location std::ops::Range<usize>;
                        %userdata Vec<std::ops::Range<usize>>;
                        %start Root;
                        Item(char): '(' c='a' ')' { c };
                        LitChain(char): "key" c='w' { c };
                        Abc: "abc";
                        Root((String, Vec<std::ops::Range<usize>>))
                            : '1' xs='a'+ ';' { (format!("1:{}", xs.into_iter().collect::<String>()), vec![(@$).clone()]) }
                            | '1' error ';' { data.push(@error.clone()); ("1:err".into(), vec![(@$).clone()]) }
                            | '2' xs='a'+ error ';' { data.push(@error.clone()); (format!("2:err:{}", xs.into_iter().collect::<String>()), vec![(@$).clone()]) }
                            | '2' xs='a'+ ';' { (format!("2:{}", xs.into_iter().collect::<String>()), vec![(@$).clone()]) }
                            | '3' xs=$sep(Item, ',', +) ';' { (format!("3:{}", xs.into_iter().collect::<String>()), vec![(@xs).clone()]) }
                            | '3' xs=$sep(Item, ',', +) ',' error ';' { data.push(@error.clone()); (format!("3:err:{}", xs.into_iter().collect::<String>()), vec![(@$).clone()]) }
                            | "begin" xs=$sep('x', "->", +) "end" { (format!("sep:{}", xs.into_iter().collect::<String>()), vec![(@xs).clone()]) }
                            | "kw" xs=LitChain+ ';' { (format!("kw:{}", xs.into_iter().collect::<String>()), vec![(@xs).clone()]) }
                            | "loop" Abc+ ';' { ("loop".into(), vec![(@$).clone()]) }
                            ;
                    }
                }
            };
        }
        def_recovery_and_chain!(rc_opt,);
        def_recovery_and_chain!(rc_noopt, %optimize none;);

        #[test]
        fn nonassoc_reduce_errors_nested_boxed_recovery_and_chain_coexistence_match_nooptim() {
            // nonassoc
            for input in ["a", "abc", "a=b", "ab=cd", "a=b=c", "ab=cd=ef", "a=", "=a"] {
                let mut o = na_opt::ExprContext::with_default_userdata();
                let mut n = na_noopt::ExprContext::with_default_userdata();
                let mut failed = false;
                for ch in input.chars() {
                    let (ro, rn) = (o.feed(ch), n.feed(ch));
                    assert_eq!(ro.is_ok(), rn.is_ok());
                    if ro.is_err() {
                        failed = true;
                        break;
                    }
                }
                if !failed {
                    assert_eq!(o.accept().ok(), n.accept().ok());
                }
            }

            // ReduceAction error + userdata
            for input in ["1abc;", "1x;", "1abxc;", "2a,b,c;", "2x;", "2a,b,x,c;"] {
                let mut o = re_opt::RootContext::new(Vec::new());
                let mut n = re_noopt::RootContext::new(Vec::new());
                let mut errored = false;
                for ch in input.chars() {
                    match (o.feed(ch), n.feed(ch)) {
                        (Ok(()), Ok(())) => assert_eq!(o.userdata(), n.userdata()),
                        (Err(e1), Err(e2)) => {
                            let [a] = e1.as_syntax().unwrap().branch_errors.as_slice() else {
                                panic!("{e1:?}")
                            };
                            let [b] = e2.as_syntax().unwrap().branch_errors.as_slice() else {
                                panic!("{e2:?}")
                            };
                            assert!(a.reduce_action_error().is_some());
                            assert_eq!(a.reduce_action_error(), b.reduce_action_error());
                            assert_eq!(a.userdata(), b.userdata());
                            #[cfg(not(debug_assertions))]
                            assert!(
                                o.feed(';')
                                    .unwrap_err()
                                    .into_syntax()
                                    .unwrap()
                                    .is_invalid_context()
                            );
                            #[cfg(not(debug_assertions))]
                            assert!(
                                n.feed(';')
                                    .unwrap_err()
                                    .into_syntax()
                                    .unwrap()
                                    .is_invalid_context()
                            );
                            errored = true;
                            break;
                        }
                        other => panic!("mismatch on {input:?}: {other:?}"),
                    }
                }
                if !errored {
                    assert_eq!(o.accept().unwrap(), n.accept().unwrap());
                }
            }

            // Nested $sep & boxed LALR
            for input in [
                "1a;",
                "1a,,,b,c;",
                "1a,;",
                "1a,,!",
                "2;",
                "2a;",
                "2aaa;",
                "2a!",
            ] {
                let mut o = nb_opt::RootContext::with_default_userdata();
                let mut n = nb_noopt::RootContext::with_default_userdata();
                let mut failed = false;
                for (i, ch) in input.chars().enumerate() {
                    let (ro, rn) = (
                        o.feed_location(ch, i..(i + 1)),
                        n.feed_location(ch, i..(i + 1)),
                    );
                    assert_eq!(ro.is_ok(), rn.is_ok());
                    if ro.is_err() {
                        failed = true;
                        break;
                    }
                }
                if !failed {
                    assert_eq!(o.accept().ok(), n.accept().ok());
                }
            }

            // Panic recovery around patterns + chain/fold coexistence
            for input in [
                "1aaa;",
                "1aax;",
                "2aaa;",
                "2aaxxx;",
                "3(a),(a);",
                "3(a),(a),x;",
                "3(a),(a)x;",
                "beginx->x->xend",
                "beginx->x->end",
                "kwkeywkeyw;",
                "kwkeyx;",
                "loopabcabc;",
                "loopabcab;",
            ] {
                let mut o = rc_opt::RootContext::new(Vec::new());
                let mut n = rc_noopt::RootContext::new(Vec::new());
                let mut failed = false;
                for (i, ch) in input.chars().enumerate() {
                    assert_eq!(o.can_panic(), n.can_panic());
                    let (ro, rn) = (
                        o.feed_location(ch, i..(i + 1)),
                        n.feed_location(ch, i..(i + 1)),
                    );
                    assert_eq!(ro.is_ok(), rn.is_ok(), "input={input:?} ch={ch:?}");
                    if ro.is_err() {
                        failed = true;
                        break;
                    }
                }
                if !failed {
                    assert_eq!(o.accept().ok(), n.accept().ok(), "accept {input:?}");
                }
            }
        }
    }

    mod char_ascii_lut_and_noop_loc {
        mod glr {
            use rusty_lr::lr1;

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

        #[test]
        fn char_ascii_lut_unicode_fallback_and_noop_location_bindings_work() {
            for (input, expected) in [
                ("5a가;", "5a가"),
                ("9~힣;", "9~힣"),
                ("0\u{0080}한;", "0\u{0080}한"),
                ("3é글;", "3é글"),
                ("kw€!;", "recovered"),
            ] {
                let mut dfs = glr::RootDfsContext::with_default_userdata();
                for ch in input.chars() {
                    dfs.feed(ch).unwrap();
                }
                let res: Vec<_> = dfs
                    .accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .map(|(v, _)| v)
                    .collect();
                assert_eq!(res, [expected]);
            }

            for bad in ["5€가;", "5a€;", "€a가;"] {
                let mut d = glr::RootContext::with_default_userdata();
                assert!(bad.chars().any(|ch| d.feed(ch).is_err()));
            }
        }
    }
}

mod valueless_left_recursion {
    macro_rules! def_valueless {
        ($m:ident, $($extra:tt)*) => {
            mod $m {
                use rusty_lr::lr1;
                lr1! {
                    $($extra)*
                    %tokentype char;
                    %location std::ops::Range<usize>;
                    %start Root;
                    Item: '(' 'a' ')';
                    Root((&'static str, std::ops::Range<usize>, std::ops::Range<usize>)):
                        '1' 'a'!+ ';' { ("t+", (@2).clone(), (@$).clone()) }
                        | '2' 'a'!* ';' { ("t*", (@2).clone(), (@$).clone()) }
                        | '3' Item+ ';' { ("NT+", (@2).clone(), (@$).clone()) }
                        | '4' Item* ';' { ("NT*", (@2).clone(), (@$).clone()) }
                        | '5' $sep('a'!, ',', +) ';' { ("sep_t+", (@2).clone(), (@$).clone()) }
                        | '6' $sep('a'!, ',', *) ';' { ("sep_t*", (@2).clone(), (@$).clone()) }
                        | '7' $sep(Item, ',', +) ';' { ("sep_NT+", (@2).clone(), (@$).clone()) }
                        | '8' $sep(Item, ',', *) ';' { ("sep_NT*", (@2).clone(), (@$).clone()) }
                        ;
                }
            }
        };
    }
    def_valueless!(opt,);
    def_valueless!(noopt, %optimize none;);

    mod stripped_and_recovery {
        macro_rules! def_rec {
            ($m:ident, $($extra:tt)*) => {
                mod $m {
                    use rusty_lr::lr1;
                    lr1! {
                        $($extra)*
                        %tokentype char;
                        %location std::ops::Range<usize>;
                        %userdata Vec<std::ops::Range<usize>>;
                        %start Root;
                        Item: '(' 'a' ')';
                        Root((&'static str, std::ops::Range<usize>)):
                            'v' c='a' ';' { let _ = c; ("val", (@$).clone()) }
                            | '1' 'a'+ ';' { ("plus", (@$).clone()) }
                            | '2' 'a'* ';' { ("star", (@$).clone()) }
                            | '3' $sep('a', ',', +) ';' { ("sep+", (@$).clone()) }
                            | '4' $sep('a', ',', *) ';' { ("sep*", (@$).clone()) }
                            | '5' 'a'!+ ';' { ("5:ok", (@$).clone()) }
                            | '5' error ';' { data.push(@error.clone()); ("5:err", (@$).clone()) }
                            | '6' 'a'!+ error ';' { data.push(@error.clone()); ("6:err_after", (@$).clone()) }
                            | '7' $sep(Item, ',', +) ';' { ("7:ok", (@$).clone()) }
                            | '7' $sep(Item, ',', +) ',' error ';' { data.push(@error.clone()); ("7:err_after_comma", (@$).clone()) }
                            | '8' Item* ';' { ("8:ok", (@$).clone()) }
                            | '8' error ';' { data.push(@error.clone()); ("8:err", (@$).clone()) }
                            ;
                    }
                }
            };
        }
        def_rec!(opt,);
        def_rec!(noopt, %optimize none;);

        pub fn check_all() {
            for input in [
                "va;",
                "1a;",
                "1aaaa;",
                "2;",
                "2aaa;",
                "3a,a,a;",
                "4;",
                "4a,a,a;",
                "5a;",
                "5aaaxxx;",
                "6aaxxx;",
                "7(a),(a);",
                "7(a),(a),xxx;",
                "8;",
                "8(a)(a);",
                "8(a)(x);",
            ] {
                let mut o = opt::RootContext::new(Vec::new());
                let mut n = noopt::RootContext::new(Vec::new());
                for (i, ch) in input.chars().enumerate() {
                    assert_eq!(o.can_panic(), n.can_panic());
                    o.feed_location(ch, i..(i + 1)).unwrap();
                    n.feed_location(ch, i..(i + 1)).unwrap();
                }
                #[cfg(feature = "tree")]
                assert_eq!(
                    format!("{}", o.to_tree_list()),
                    format!("{}", n.to_tree_list())
                );
                assert_eq!(o.accept().unwrap(), n.accept().unwrap(), "input={input:?}");
            }
        }
    }

    mod o1_stack {
        use rusty_lr::lr1;
        lr1! {
            %tokentype char;
            %location std::ops::Range<usize>;
            %start Root;
            Root(std::ops::Range<usize>):
                '1' 'a'!+ ';' { (@$).clone() }
                | '2' 'a'!* ';' { (@$).clone() }
                | '3' $sep('a'!, ',', +) ';' { (@$).clone() }
                ;
        }
    }

    #[test]
    fn o1_stack_depth_20k_for_valueless_repetitions() {
        const N: usize = 20_000;

        // t+ ('1') and t* ('2')
        for prefix in ['1', '2'] {
            let mut ctx = o1_stack::RootContext::with_default_userdata();
            ctx.feed_location(prefix, 0..1).unwrap();
            for i in 0..N {
                ctx.feed_location('a', (i + 1)..(i + 2)).unwrap();
                assert!(ctx.state_stack().count() <= 4);
            }
            ctx.feed_location(';', (N + 1)..(N + 2)).unwrap();
            let (loc, _) = ctx.accept().unwrap();
            assert_eq!(loc, 0..(N + 2));
        }

        // $sep(t!, ',', +) ('3')
        let mut ctx = o1_stack::RootContext::with_default_userdata();
        let mut pos = 0;
        ctx.feed_location('3', pos..(pos + 1)).unwrap();
        pos += 1;
        for i in 0..N {
            if i > 0 {
                ctx.feed_location(',', pos..(pos + 1)).unwrap();
                pos += 1;
                assert!(ctx.state_stack().count() <= 4);
            }
            ctx.feed_location('a', pos..(pos + 1)).unwrap();
            pos += 1;
            assert!(ctx.state_stack().count() <= 4);
        }
        ctx.feed_location(';', pos..(pos + 1)).unwrap();
        let (loc, _) = ctx.accept().unwrap();
        assert_eq!(loc, 0..(pos + 1));
    }

    #[test]
    fn long_nonterminal_repetitions_bound_stack_and_preserve_locations() {
        const N: usize = 20_000;
        // Both quantifiers share the same nonempty core, with or without a separator.
        for (prefix, is_sep) in [('3', false), ('4', false), ('7', true), ('8', true)] {
            let mut ctx = opt::RootContext::with_default_userdata();
            let mut pos = 0;
            ctx.feed_location(prefix, pos..(pos + 1)).unwrap();
            pos += 1;
            for i in 0..N {
                if is_sep && i > 0 {
                    ctx.feed_location(',', pos..(pos + 1)).unwrap();
                    pos += 1;
                    assert!(ctx.state_stack().count() <= 7);
                }
                for ch in ['(', 'a', ')'] {
                    ctx.feed_location(ch, pos..(pos + 1)).unwrap();
                    pos += 1;
                    assert!(ctx.state_stack().count() <= 7);
                }
            }
            ctx.feed_location(';', pos..(pos + 1)).unwrap();
            let ((_, items, loc), _) = ctx.accept().unwrap();
            assert_eq!(items, 1..pos);
            assert_eq!(loc, 0..(pos + 1));
        }
    }

    mod item_boundaries {
        use rusty_lr::lr1;

        lr1! {
            %tokentype char;
            %start Root;
            %location std::ops::Range<usize>;
            %allow shift_reduce_conflict('(');
            Root(usize)
                : 'g' Item+ Item+ ';' { @2.end }
                | 'l' Item+? Item+ ';' { @2.end }
                | 'r' Pair+ ';' {{ 0 }}
                | 'r' Pair error ';' { @error.start }
                ;
            Item: '(' ')';
            Pair: '[' ']';
        }

        #[test]
        fn keep_dfs_splits_and_intermediate_recovery_points() {
            for (input, expected) in [("g()()()();", 7), ("l()()()();", 3), ("r[][]!;", 3)] {
                let mut ctx = RootContext::with_default_userdata();
                for (i, ch) in input.chars().enumerate() {
                    ctx.feed_location(ch, i..i + 1).unwrap();
                }
                assert_eq!(ctx.accept().unwrap().0, expected, "{input}");
            }
        }
    }

    mod item_lifetime {
        use rusty_lr::lr1;
        use std::rc::{Rc, Weak};

        lr1! {
            %tokentype char;
            %start Root;
            %userdata Weak<u8>;
            %error &'static str;
            Root(u8): Item!+ ';' {{ 0 }} | 'x' v=Item { *v };
            Item(Rc<u8>): '(' ')' {
                if data.upgrade().is_some() {
                    return Err("previous item still alive");
                }
                let v = Rc::new(1);
                *data = Rc::downgrade(&v);
                v
            };
        }

        #[test]
        fn discarding_an_item_does_not_drop_it_before_the_next_action() {
            let mut ctx = RootContext::with_default_userdata();
            for ch in "()()".chars() {
                ctx.feed(ch).unwrap();
            }
            let error = ctx.feed(';').unwrap_err().into_syntax().unwrap();
            assert_eq!(
                error.branch_errors[0].reduce_action_error(),
                Some(&"previous item still alive")
            );
        }
    }

    mod item_actions {
        use rusty_lr::lr1;
        lr1! {
            %tokentype char;
            %start Root;
            %userdata Vec<usize>;
            %location std::ops::Range<usize>;
            Root: Item+ ';';
            Item: '(' ')' { data.push(@1.start); };
        }

        #[test]
        fn item_actions_run_once_in_input_order() {
            let mut ctx = RootContext::with_default_userdata();
            for (i, ch) in "()".repeat(32).chars().chain([';']).enumerate() {
                ctx.feed_location(ch, i..i + 1).unwrap();
                assert!(ctx.state_stack().count() <= 6);
            }
            let (_, starts) = ctx.accept().unwrap();
            assert_eq!(starts, (0..64).step_by(2).collect::<Vec<_>>());
        }
    }

    #[test]
    fn differential_probe_recovery_and_stripped_patterns() {
        let cases = [
            "1a;",
            "1aaaaa;",
            "1;",
            "1aax",
            "2;",
            "2aaaaa;",
            "2aax",
            "3(a);",
            "3(a)(a)(a);",
            "3;",
            "3(a)(x)",
            "4;",
            "4(a)(a);",
            "4x",
            "5a;",
            "5a,a,a;",
            "5;",
            "5a,;",
            "5ax",
            "6;",
            "6a,a;",
            "6,a;",
            "7(a);",
            "7(a),(a),(a);",
            "7;",
            "7(a),;",
            "8;",
            "8(a),(a);",
            "8,(a);",
        ];
        for input in cases {
            let mut o = opt::RootContext::with_default_userdata();
            let mut n = noopt::RootContext::with_default_userdata();
            let mut failed = false;
            for (i, ch) in input.chars().enumerate() {
                assert_eq!(o.can_accept(), n.can_accept());
                let loc = i..(i + 1);
                let ro = o.feed_location(ch, loc.clone());
                let rn = n.feed_location(ch, loc.clone());
                assert_eq!(ro.is_ok(), rn.is_ok());
                if ro.is_err() {
                    failed = true;
                    break;
                }
            }
            if !failed {
                #[cfg(feature = "tree")]
                if input.ends_with(';') {
                    assert_eq!(
                        format!("{}", o.to_tree_list()),
                        format!("{}", n.to_tree_list())
                    );
                }
                assert_eq!(o.accept().ok(), n.accept().ok());
            }
        }

        // NoAction probe matching noopt
        let mut o = opt::RootContext::with_default_userdata();
        let mut n = noopt::RootContext::with_default_userdata();
        let mut pos = 0;
        for &(ch, ok) in &[
            ('7', true),
            ('(', true),
            ('a', true),
            (')', true),
            ('x', false),
            (',', true),
            ('x', false),
            ('(', true),
            ('a', true),
            (')', true),
            ('x', false),
            (';', true),
        ] {
            let loc = pos..(pos + 1);
            if !ok {
                assert!(!o.can_feed(&ch));
                assert!(!n.can_feed(&ch));
                continue;
            }
            assert_eq!(o.feed_location(ch, loc.clone()).is_ok(), ok);
            assert_eq!(n.feed_location(ch, loc.clone()).is_ok(), ok);
            if ok {
                pos += 1;
            }
        }
        let vo = o.accept().unwrap().0;
        assert_eq!(vo, n.accept().unwrap().0);

        stripped_and_recovery::check_all();
    }
}

mod grammar_ir_unit_and_merge_equivalence {
    use super::*;

    mod opt {
        use super::CustomSpan;
        use rusty_lr::lr1;
        lr1! {
            %tokentype char;
            %location CustomSpan;
            %userdata Vec<String>;
            %start Root;

            Root((usize, usize, (char, char)))
                : w=Wrap a=A p=('p' 'x' | 'q' 'x') { (w, a, p) }
                ;
            Wrap(usize)
                : 'w' {
                    data.push(format!("wrap:{}-{}", @1.start, @1.end));
                    ($1 as usize) * 10 + @1.start
                }
                ;
            A(usize)
                : b=B {
                    data.push("A".into());
                    b + 1
                }
                ;
            B(usize)
                : c=C {
                    data.push("B".into());
                    c + 2
                }
                ;
            C(usize)
                : ch='a' {
                    data.push("C".into());
                    ch as usize
                }
                ;
        }
    }

    mod noopt {
        use super::CustomSpan;
        use rusty_lr::lr1;
        lr1! {
            %optimize none;
            %tokentype char;
            %location CustomSpan;
            %userdata Vec<String>;
            %start Root;

            Root((usize, usize, (char, char)))
                : w=Wrap a=A p=('p' 'x' | 'q' 'x') { (w, a, p) }
                ;
            Wrap(usize)
                : 'w' {
                    data.push(format!("wrap:{}-{}", @1.start, @1.end));
                    ($1 as usize) * 10 + @1.start
                }
                ;
            A(usize)
                : b=B {
                    data.push("A".into());
                    b + 1
                }
                ;
            B(usize)
                : c=C {
                    data.push("B".into());
                    c + 2
                }
                ;
            C(usize)
                : ch='a' {
                    data.push("C".into());
                    ch as usize
                }
                ;
        }
    }

    #[test]
    fn runtime_positional_unit_chain_and_pure_tuple_merge_match_nooptim() {
        for input in ["wapx", "waqx"] {
            let mut o = opt::RootContext::new(Vec::new());
            let mut n = noopt::RootContext::new(Vec::new());
            for (idx, ch) in input.chars().enumerate() {
                let loc = CustomSpan {
                    start: idx,
                    end: idx + 1,
                };
                o.feed_location(ch, loc).unwrap();
                n.feed_location(ch, loc).unwrap();
            }
            let (o_val, o_log) = o.accept().unwrap();
            let (n_val, n_log) = n.accept().unwrap();
            assert_eq!(o_val, n_val);
            assert_eq!(o_log, n_log);
            assert_eq!(o_log, vec!["wrap:0-1", "C", "B", "A"]);
        }
    }
}

mod state_minimization_equivalence {
    use super::ParserTables;

    mod plain_opt {
        use rusty_lr::lr1;
        lr1! {
            %tokentype char;
            %start Root;
            Root(usize)
                : 'a' x='x' 'z' { (x as usize) + 1 }
                | 'b' y='x' 'z' { (y as usize) + 2 }
                | 'a' x='y' 'z' { (x as usize) + 3 }
                ;
        }
    }

    mod plain_noopt {
        use rusty_lr::lr1;
        lr1! {
            %optimize none;
            %tokentype char;
            %start Root;
            Root(usize)
                : 'a' x='x' 'z' { (x as usize) + 1 }
                | 'b' y='x' 'z' { (y as usize) + 2 }
                | 'a' x='y' 'z' { (x as usize) + 3 }
                ;
        }
    }

    mod glr_opt {
        use rusty_lr::lr1;
        lr1! {
            %allow reduce_reduce_conflict($);
            %tokentype char;
            %start Root;
            Root(usize)
                : 'a' Mid {{ 1 }}
                | 'b' Mid {{ 2 }}
                | 'a' 'x' 'z' {{ 10 }}
                ;
            Mid : 'x' 'z' | 'x' 'w';
        }
    }

    mod glr_noopt {
        use rusty_lr::lr1;
        lr1! {
            %allow reduce_reduce_conflict($);
            %optimize none;
            %tokentype char;
            %start Root;
            Root(usize)
                : 'a' Mid {{ 1 }}
                | 'b' Mid {{ 2 }}
                | 'a' 'x' 'z' {{ 10 }}
                ;
            Mid : 'x' 'z' | 'x' 'w';
        }
    }

    #[test]
    fn minimized_runtime_matches_nooptim_with_and_without_conflicts() {
        use rusty_lr::parser::Parser as ParserTrait;

        assert!(
            plain_opt::Parser::get_tables().state_count()
                < plain_noopt::Parser::get_tables().state_count()
        );

        for input in ["axz", "bxz", "ayz"] {
            let mut o = plain_opt::RootContext::with_default_userdata();
            let mut n = plain_noopt::RootContext::with_default_userdata();
            for ch in input.chars() {
                assert_eq!(o.can_feed(&ch), n.can_feed(&ch));
                o.feed(ch).unwrap();
                n.feed(ch).unwrap();
            }
            assert_eq!(o.accept().unwrap(), n.accept().unwrap());
        }

        for input in ["axz", "bxz", "axw"] {
            let mut od = glr_opt::RootDfsContext::with_default_userdata();
            let mut nd = glr_noopt::RootDfsContext::with_default_userdata();
            for ch in input.chars() {
                od.feed(ch).unwrap();
                nd.feed(ch).unwrap();
            }
            assert_eq!(od.clone().accept().unwrap(), nd.clone().accept().unwrap());
            let mut ob_vals: Vec<_> = od
                .accept_all()
                .unwrap()
                .map(Result::unwrap)
                .map(|(v, _)| v)
                .collect();
            let mut nb_vals: Vec<_> = nd
                .accept_all()
                .unwrap()
                .map(Result::unwrap)
                .map(|(v, _)| v)
                .collect();
            ob_vals.sort_unstable();
            nb_vals.sort_unstable();
            assert_eq!(ob_vals, nb_vals);
        }
    }
}

mod glr_terminal_repetitions {
    use rusty_lr::lr1;
    lr1! {
        %tokentype char;
        %start Root;
        Prefix(usize): 'p' {{ 42 }};
        Root(usize): Prefix 'a'!+ ';' { Prefix }
                   | 's' 'a'!* ';' {{ 0 }};
    }

    #[test]
    #[cfg(feature = "tree")]
    fn tree_retains_all_folded_terminals() {
        let mut dfs = RootContext::with_default_userdata();
        for t in "paaa".chars() {
            dfs.feed(t).unwrap();
        }
        let tree = dfs.to_tree_list().to_string();
        assert_eq!(
            tree.lines().filter(|line| line.ends_with(" a")).count(),
            3,
            "{tree}"
        );
    }

    #[test]
    fn repeated_shifts_bound_the_stack_and_preserve_lookahead() {
        for (prefix, n, expected) in [('p', 1, 42), ('p', 10000, 42), ('s', 0, 0), ('s', 10000, 0)]
        {
            let mut dfs = RootContext::with_default_userdata();
            dfs.feed(prefix).unwrap();
            assert_eq!(dfs.can_feed(&';'), prefix == 's');
            for _ in 0..n {
                dfs.feed('a').unwrap();
                assert!(dfs.state_stack().count() <= 4);
            }
            assert!(!dfs.can_feed(&'p'));
            dfs.feed(';').unwrap();
            assert_eq!(dfs.accept().unwrap().0, expected);
        }
    }
}

mod glr_valueless_overlap {
    use rusty_lr::lr1;
    lr1! {
        %allow shift_reduce_conflict('a');
        %tokentype char;
        %start Root;
        Root(usize): 'g' 'a'!+ tail='a'+ { tail.len() }
                   | 'l' 'a'!+? tail='a'+ { tail.len() }
                   | Left 'x' { Left }
                   | Right 'y' { Right };
        Left(usize): First 'b'!+ { First };
        Right(usize): Second 'b'!+ { Second };
        First(usize): 'p' 'q' {{ 1 }};
        Second(usize): 'p' 'q' {{ 2 }};
    }

    #[test]
    fn overlapping_valueless_repetitions_preserve_dfs_order_and_all_splits() {
        for (input, expected) in [("gaaaa", 1), ("laaaa", 3)] {
            let mut dfs = RootContext::with_default_userdata();
            for t in input.chars() {
                dfs.feed(t).unwrap();
            }
            assert_eq!(dfs.clone().accept().unwrap().0, expected);
            let mut splits: Vec<_> = dfs
                .accept_all()
                .unwrap()
                .map(Result::unwrap)
                .map(|(n, _)| n)
                .collect();
            splits.sort_unstable();
            assert_eq!(splits, [1, 2, 3]);
        }
    }

    #[test]
    fn folded_loop_survives_checkpoints_and_shared_prefixes() {
        let mut dfs = RootContext::with_default_userdata();
        for t in "pqbbbbbbbbbbbbbbbb".chars() {
            dfs.feed(t).unwrap();
        }
        assert_eq!(dfs.checkpoint_count(), 1);
        assert!(dfs.state_stack().count() <= 4);
        #[cfg(feature = "tree")]
        {
            let trees = dfs.to_tree_list();
            assert_eq!(
                trees
                    .to_string()
                    .lines()
                    .filter(|line| line.ends_with(" b"))
                    .count(),
                16
            );
        }
        for (suffix, value) in [('x', 1), ('y', 2)] {
            let mut d = dfs.clone();
            assert!(d.can_feed(&suffix));
            d.feed(suffix).unwrap();
            assert_eq!(d.accept().unwrap().0, value);
        }
    }
}

mod glr_repetition_recovery {
    macro_rules! grammar {
        ($name:ident, $($flags:tt)*) => {
            mod $name {
                rusty_lr::lr1! {
                    $($flags)*
                    %tokentype char;
                    %location std::ops::Range<usize>;
                    %start Root;
                    Root((usize, std::ops::Range<usize>)):
                        'a'!+ ';' { (1, @1.clone()) }
                      | 'a' error ';' { (2, @error.clone()) }
                      | 's' 'b'!* ';' { (3, @2.clone()) }
                      | 's' error ';' { (4, @error.clone()) }
                      | 'c'!+ error ';' { (5, @error.clone()) };
                }
            }
        }
    }
    grammar!(optimized,);
    grammar!(reference, %optimize none;);

    #[test]
    fn keep_recovery_points_and_merge_ranges_across_folded_runs() {
        for input in [
            "a;", "aax;", "aaaaxxx;", "s;", "sb;", "sbbbb;", "sbbbbxx;", "cccx;",
        ] {
            let mut d = optimized::RootContext::with_default_userdata();
            let mut rd = reference::RootContext::with_default_userdata();
            for (i, t) in input.chars().enumerate() {
                assert_eq!(d.can_panic(), rd.can_panic(), "{input} at {i}");
                let loc = 3 * i..3 * i + 1;
                d.feed_location(t, loc.clone()).unwrap();
                rd.feed_location(t, loc.clone()).unwrap();
                if t == 'b' {
                    assert!(d.state_stack().count() <= 3);
                }
            }
            let expected = rd.accept().unwrap();
            if input == "aax;" {
                assert_eq!(expected.0.0, 2);
            }
            if input == "sbbbb;" {
                assert_eq!(expected.0.1, 3..13);
            }
            assert_eq!(d.accept().unwrap(), expected, "{input}");
        }
    }
}

mod glr_list_folds {
    macro_rules! grammar {
        ($name:ident, $($flags:tt)*) => {
            mod $name {
                rusty_lr::lr1! {
                    $($flags)*
                    %tokentype char;
                    %location std::ops::Range<usize>;
                    %start Root;
                    Root((usize, Vec<char, $allocator>, std::ops::Range<usize>)):
                        First xs=$sep(['a'-'c'], ',', +) 'x' { (First, xs, @2.clone()) }
                      | Second xs=$sep(['a'-'c'], ',', +) 'y' { (Second, xs, @2.clone()) }
                      | 's' $sep('a'!, ',', *) ';' { (3, Vec::new_in(allocator), @2.clone()) }
                      | 'v' xs=['a'-'c']+ tail='!'? ';' { (usize::from(tail.is_some()),xs,@2.clone()) };
                    First(usize): 'p' 'q' {{ 1 }};
                    Second(usize): 'p' 'q' {{ 2 }};
                }
            }
        }
    }
    grammar!(optimized,);
    grammar!(reference, %optimize none;);
    #[test]
    fn replay_lists_after_rejected_separator_and_keep_values_and_ranges() {
        for input in [
            "pqa,b,cx",
            "pqa,b,cy",
            "pqa,b,,cy",
            "s;",
            "sa,a,a,a,a,a;",
            "vabc;",
            "vcba!;",
        ] {
            let mut d = optimized::RootContext::with_default_userdata();
            let mut rd = reference::RootContext::with_default_userdata();
            for (i, t) in input.chars().enumerate() {
                for next in "abc,xy;".chars() {
                    assert_eq!(d.can_feed(&next), rd.can_feed(&next), "{input} {i} {next}");
                }
                let loc = 2 * i..2 * i + 1;
                if !rd.can_feed(&t) {
                    assert!(!d.can_feed(&t));
                    continue;
                }
                let ok = rd.feed_location(t, loc.clone()).is_ok();
                assert_eq!(d.feed_location(t, loc.clone()).is_ok(), ok);
                if input.starts_with('s') {
                    assert!(d.state_stack().count() <= 4);
                }
            }
            #[cfg(feature = "tree")]
            assert_eq!(
                d.to_tree_list().to_string(),
                rd.to_tree_list().to_string(),
                "{input}"
            );
            assert_eq!(d.accept().unwrap(), rd.accept().unwrap(), "{input}");
        }
    }
}

mod glr_nonterminal_append {
    macro_rules! grammar {
        ($name:ident, $($flags:tt)*) => {
            mod $name {
                rusty_lr::lr1! {
                    $($flags)*
                    %tokentype char;
                    %userdata Vec<char>;
                    %location std::ops::Range<usize>;
                    %start Root;
                    Root((usize,Vec<String, $allocator>,std::ops::Range<usize>)):
                        Left xs=$sep(Item, ',', +) 'x' { (1,xs,@2.clone()) }
                      | Right xs=$sep(Item, ',', +) 'y' { (2,xs,@2.clone()) }
                      | 's' xs=Item+ ';' { (3,xs,@2.clone()) };
                    Left: 'p' 'q';
                    Right: 'p' 'q';
                    Item(String): '(' c=['a'-'z'] ')' { data.push(c); c.to_string() };
                }
            }
        }
    }
    grammar!(optimized,);
    grammar!(reference, %optimize none;);

    #[test]
    fn preserve_list_values_actions_and_spans_after_replay() {
        for input in ["pq(a),(b),(c)x", "pq(a),(b),(c)y", "s(a)(b)(c);"] {
            let mut d = optimized::RootContext::new(Vec::new());
            let mut rd = reference::RootContext::new(Vec::new());
            for (i, c) in input.chars().enumerate() {
                let span = 2 * i..2 * i + 1;
                d.feed_location(c, span.clone()).unwrap();
                rd.feed_location(c, span.clone()).unwrap();
            }
            #[cfg(feature = "tree")]
            assert_eq!(d.to_tree_list().to_string(), rd.to_tree_list().to_string());
            let expected = rd.accept().unwrap();
            assert_eq!(expected.1, ['a', 'b', 'c']);
            assert_eq!(expected.0.1, ["a", "b", "c"]);
            assert_eq!(d.accept().unwrap(), expected);
        }
    }
}

mod planned_list_folds {
    #[test]
    fn only_nonterminal_folds_need_a_plan_slot() {
        use rusty_lr::parser::nondeterministic::DfsContext;
        let _: DfsContext<_, _, _, _, 1, 0> =
            super::glr_terminal_repetitions::RootContext::with_default_userdata();
        let _: DfsContext<_, _, _, _, 1, 1> = prefix::RootContext::with_default_userdata();
    }

    mod prefix {
        rusty_lr::lr1! {
            %tokentype char;
            %start Root;
            %userdata Vec<char>;
            %error &'static str;
            Root(Vec<char, $allocator>): '[' xs=Item+ End ']' { xs };
            Item(char): '(' v=Middle {
                data.push('i');
                if v == 'x' { return Err("item"); }
                v
            };
            Middle(char): '<' v=Inner { data.push('m'); v };
            Inner(char): ':' c=['a'-'z'] { data.push(c); c };
            End: { data.push('e'); };
        }
    }

    #[test]
    fn forced_prefix_reaches_a_list_fold_and_an_empty_rule() {
        let mut ctx = prefix::RootContext::with_default_userdata();
        for c in "[(<:a(<:b]".chars() {
            assert!(ctx.can_feed(&c));
            ctx.feed(c).unwrap();
        }
        assert_eq!(
            ctx.accept().unwrap(),
            (vec!['a', 'b'], "amibmie".chars().collect())
        );
    }

    #[test]
    fn rejected_prefix_reports_state_below_the_whole_item() {
        let mut ctx = prefix::RootContext::with_default_userdata();
        ctx.feed('[').unwrap();
        let before_item = ctx.state();
        for c in "(<:x".chars() {
            ctx.feed(c).unwrap();
        }
        let err = ctx.feed(']').unwrap_err().into_syntax().unwrap();
        assert_eq!(err.branch_errors[0].state(), before_item);
        assert_eq!(err.branch_errors[0].reduce_action_error(), Some(&"item"));
        assert_eq!(err.branch_errors[0].userdata(), &['x', 'm', 'i']);
    }

    macro_rules! conflict_after_prefix {
        ($name:ident, $($flags:tt)*) => {
            mod $name {
                rusty_lr::lr1! {
                    %tokentype char;
                    %start Root;
                    %allow shift_reduce_conflict('+');
                    $($flags)*
                    Root(Vec<usize, $allocator>): xs=Item+ ';' { xs };
                    Item(usize): v=E ',' { v };
                    E(usize): a=E '+' b=E { a * 10 + b } | '(' 'x' {{ 1 }};
                }
            }
        };
    }
    conflict_after_prefix!(planned,);
    conflict_after_prefix!(ordinary, %optimize none;);

    #[test]
    fn conflict_after_forced_reduction_preserves_both_parses() {
        let mut opt = planned::RootContext::with_default_userdata();
        let mut plain = ordinary::RootContext::with_default_userdata();
        // The second '+' forces the atom reduction before a shift/reduce
        // conflict. Both continuations need the pending goto on the stack.
        for c in "(x+(x+(x,;".chars() {
            assert!(opt.can_feed(&c));
            opt.feed(c).unwrap();
            plain.feed(c).unwrap();
        }
        let expected = plain
            .accept_all()
            .unwrap()
            .map(Result::unwrap)
            .map(|(v, _)| v)
            .collect::<Vec<_>>();
        let actual = opt
            .accept_all()
            .unwrap()
            .map(Result::unwrap)
            .map(|(v, _)| v)
            .collect::<Vec<_>>();
        assert_eq!(actual, expected);
        assert_eq!(actual.len(), 2);
        assert!(actual.contains(&vec![111]));
        assert!(actual.contains(&vec![21]));
    }

    mod shared {
        rusty_lr::lr1! {
            %tokentype char;
            %location std::ops::Range<usize>;
            %start Root;
            %allow reduce_reduce_conflict(')');
            Root((Vec<usize, $allocator>, std::ops::Range<usize>))
                : xs=$sep(Item, ',', +) ';' { (xs, @1.clone()) }
                | 'u' Ignored+ ';' { (Vec::new_in(allocator), @2.clone()) };
            Item(usize): '(' v=Choice ')' { v };
            Ignored: '(' Choice ')';
            Choice(usize): 'x' 'y' {{ 1 }} | 'x' 'y' {{ 2 }};
        }
    }

    #[test]
    fn append_across_a_checkpoint_preserves_all_siblings() {
        // The conflict on ')' splits the stack before Item reduces on the next feed.
        // The leaf owns the item, but its list and separator can still be in a parent.
        for (input, expected_span) in [("(xy),(xy);", 0..9), ("u(xy)(xy);", 1..9)] {
            let mut ctx = shared::RootContext::with_default_userdata();
            for (i, c) in input.chars().enumerate() {
                assert!(ctx.can_feed(&c));
                ctx.feed_location(c, i..i + 1).unwrap();
            }
            let results: Vec<_> = ctx
                .accept_all()
                .unwrap()
                .map(Result::unwrap)
                .map(|((xs, span), _)| {
                    assert_eq!(span, expected_span);
                    xs
                })
                .collect();
            if input.starts_with('u') {
                assert_eq!(results, vec![Vec::<usize>::new(); 4]);
            } else {
                assert_eq!(results, [vec![1, 1], vec![1, 2], vec![2, 1], vec![2, 2]]);
            }
        }
    }

    mod fallible {
        rusty_lr::lr1! {
            %tokentype char;
            %start Root;
            %userdata Vec<char>;
            %error &'static str;
            Root(Vec<char, $allocator>): xs=Item+ ';' { xs };
            Item(char): '(' c=['a'-'z'] ')' {
                data.push(c);
                if c=='x' { return Err("rejected"); }
                c
            };
        }
    }

    #[test]
    fn probe_and_rejection_leave_item_action_timing_unchanged() {
        for last in ['b', 'x'] {
            let mut ctx = fallible::RootContext::with_default_userdata();
            for c in ['(', 'a', ')', '(', last, ')'] {
                ctx.feed(c).unwrap();
            }
            let before = ctx.state_stack().collect::<Vec<_>>();
            assert!(!ctx.can_feed(&')'));
            assert!(ctx.clone().feed(')').is_err());
            assert_eq!(ctx.state_stack().collect::<Vec<_>>(), before);
            assert_eq!(ctx.userdata(), &['a']);
            if last == 'x' {
                let err = ctx.feed(';').unwrap_err().into_syntax().unwrap();
                assert_eq!(
                    err.branch_errors[0].reduce_action_error(),
                    Some(&"rejected")
                );
                assert_eq!(err.branch_errors[0].userdata(), &['a', 'x']);
            } else {
                ctx.feed(';').unwrap();
                assert_eq!(ctx.accept().unwrap(), (vec!['a', 'b'], vec!['a', 'b']));
            }
        }
    }
}

mod reduction_slots {
    use rusty_lr::lr1;
    use std::rc::{Rc, Weak};

    lr1! {
        %tokentype box char;
        %location std::ops::Range<usize>;
        %start Root;
        %userdata Weak<String>;
        %error &'static str;

        Root(String): pair=Pair ';' { pair };
        Pair(String): first=Word ':' last=['a'-'z'] {
            assert_eq!(@first, 0..2);
            assert_eq!(@last, 3..4);
            assert!(Rc::ptr_eq(&first, &data.upgrade().unwrap()));
            if last == 'x' { return Err("reject"); }
            format!("{first}{last}")
        };
        Word(box Rc<String>): a='a' b='b' {
            let word = Rc::new(format!("{}{}", a, b));
            *data = Rc::downgrade(&word);
            word
        };
    }

    #[test]
    fn boxed_inputs_are_released_after_success_or_rejection() {
        for input in ["ab:c;", "ab:x;"] {
            let mut ctx = RootContext::new(Weak::new());
            let tokens = input.chars().enumerate().map(|(i, ch)| (ch, i..i + 1));
            let result = ctx.feed_many_with_locations(tokens);
            if input == "ab:x;" {
                let err = result.unwrap_err().into_syntax().unwrap();
                assert_eq!(err.location(), &(4..5));
                assert_eq!(err.branch_errors[0].reduce_action_error(), Some(&"reject"));
                assert!(err.branch_errors[0].userdata().upgrade().is_none());
                assert!(ctx.is_invalid());
            } else {
                result.unwrap();
                let (value, weak) = ctx.accept().unwrap();
                assert_eq!(value, "abc");
                assert!(weak.upgrade().is_none());
            }
        }
    }
}

mod list_accumulators {
    use rusty_lr::lr1;

    lr1! {
        %tokentype u8;
        %start Root;
        %userdata Vec<u8>;
        %error &'static str;
        %location std::ops::Range<usize>;

        Root(u64): b'[' n=Count b']' { n }
            | b'(' v=$sep(Item, b',', *) b')' {
                v.into_iter().fold(251u8, |a,b| a.wrapping_mul(11).wrapping_add(b)) as u64
            }
            | b'+' xs=b'a'+ b';' { xs.into_iter().fold(0u64,|a,b|a.wrapping_add(b as u64)) };
        Count(u64): xs=b'b'* { xs.len() as u64 };
        Item(u8): c=[b'0'-b'9'] {
            assert_eq!(@c.end - @c.start, 1);
            data.push(c);
            if c==b'9' { return Err("reject"); }
            c - b'0'
        };
    }

    #[test]
    fn scalar_lists_keep_item_order_empty_seed_and_locations() {
        for (input, expected) in [
            ("[]", 0),
            ("[bbbb]", 4),
            ("()", 251),
            (
                "(1,2,3)",
                [1, 2, 3]
                    .into_iter()
                    .fold(251u8, |a, b| a.wrapping_mul(11).wrapping_add(b)) as u64,
            ),
            ("+aaaa;", 4 * b'a' as u64),
        ] {
            let mut planned = RootContext::new(Vec::new());
            let mut direct = planned.clone();
            let tokens = input.bytes().enumerate().map(|(i, c)| (c, i..i + 1));
            for (t, loc) in tokens.clone() {
                planned.feed_location(t, loc).unwrap();
            }
            direct.feed_many_with_locations(tokens).unwrap();
            direct.debug_check();
            let result = planned.accept().unwrap();
            assert_eq!(result.0, expected);
            assert_eq!(
                result.1,
                input.bytes().filter(u8::is_ascii_digit).collect::<Vec<_>>()
            );
            assert_eq!(
                direct
                    .accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .collect::<Vec<_>>(),
                vec![result]
            );
        }
        let mut ctx = RootContext::new(Vec::new());
        let err = ctx
            .feed_many_with_locations("(1,9)".bytes().enumerate().map(|(i, c)| (c, i..i + 1)))
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(err.branch_errors[0].reduce_action_error(), Some(&"reject"));
        assert_eq!(err.branch_errors[0].userdata(), b"19");
    }
}

mod list_checkpoint {
    use rusty_lr::lr1;
    lr1! {
        %tokentype u8;
        %allow shift_reduce_conflict(b'a');
        %start Root;
        Root(usize): n=Count b'a'*! { n };
        Count(usize): xs=b'a'* { xs.len() };
    }

    #[test]
    fn checkpoints_keep_independent_partial_counts() {
        let mut ctx = RootContext::with_default_userdata();
        ctx.feed_many(*b"aaa").unwrap();
        let mut copy = ctx.clone();
        assert_eq!(copy.accept().unwrap().0, 3);
        assert_eq!(
            ctx.accept_all()
                .unwrap()
                .map(Result::unwrap)
                .map(|(n, _)| n)
                .collect::<Vec<_>>(),
            vec![3, 2, 1, 0]
        );
    }
}

mod semantic_slot_ownership {
    use rusty_lr::lr1;
    use std::cell::RefCell;
    use std::rc::Rc;

    #[derive(Clone, Debug)]
    pub struct Value(char, Rc<RefCell<Vec<char>>>, [u8; 128]);

    impl Drop for Value {
        fn drop(&mut self) {
            self.1.borrow_mut().push(self.0);
        }
    }

    lr1! {
        %tokentype char;
        %start Root;
        %userdata Rc<RefCell<Vec<char>>>;
        %error &'static str;
        Root(Value): pair=Pair ';' {pair};
        Pair(Value): left=Item right=Boxed {
            assert_eq!(left.2[0], 1);
            assert_eq!(right.2[0], 2);
            match right.0 {
                'x' => return Err("rejected"),
                'p' => panic!("unwind action"),
                _ => left,
            }
        };
        Item(Value): 'a' '1' {Value('a',data.clone(),[1;128])};
        Boxed(box Value): c=['b' 'x' 'p'] '2' {Value(c,data.clone(),[2;128])};
    }

    #[test]
    fn large_payloads_drop_once_on_success_error_and_unwind() {
        for ch in ['b', 'x', 'p'] {
            let drops = Rc::new(RefCell::new(Vec::new()));
            let run = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                let mut ctx = RootContext::new(drops.clone());
                let result = ctx.feed_many(['a', '1', ch, '2', ';']);
                if ch == 'x' {
                    let err = result.unwrap_err().into_syntax().unwrap();
                    assert_eq!(
                        err.branch_errors[0].reduce_action_error(),
                        Some(&"rejected")
                    );
                } else {
                    result.unwrap();
                    let (v, _) = ctx.accept().unwrap();
                    assert_eq!(v.0, 'a');
                    assert_eq!(&*drops.borrow(), &['b']);
                }
            }));
            assert_eq!(run.is_err(), ch == 'p');
            let mut observed = drops.borrow().clone();
            observed.sort();
            assert_eq!(observed, ['a', ch]);
        }
    }
}

mod local_list_folds {
    use rusty_lr::lr1;

    lr1! {
        %tokentype u8;
        %start Root;
        %userdata Vec<u8>;
        Root(u8): seed=Seed xs=$sep(Item, b',', *) {
            xs.into_iter().fold(seed, |a,b| a.wrapping_add(b))
        } | b'[' xs=$sep(Item,b',',*) b']' ys=$sep(Item,b',',*) b';' {
            data.push(100);
            let x = xs.into_iter().fold(251u8, |a,b| a.wrapping_add(b));
            data.push(x);
            let y = ys.into_iter().fold(9u8, |a,b| a.wrapping_add(b));
            data.push(y);
            x.wrapping_sub(y)
        };
        Seed(u8): b'!' b'+' { data.push(99); 255 };
        Item(u8): c=[b'0'-b'9'] { data.push(c); c-b'0' };
    }

    #[test]
    fn seeded_sums_and_surrounding_actions_keep_their_order() {
        for (text, expected, trace) in [
            ("!+", 255, vec![99]),
            ("!+8,9", 16, vec![99, b'8', b'9']),
            ("[];", 242, vec![100, 251, 9]),
            ("[8,9]3,4;", 252, vec![b'8', b'9', b'3', b'4', 100, 12, 16]),
        ] {
            let mut planned = RootContext::new(vec![]);
            let mut eager = planned.clone();
            for c in text.bytes() {
                planned.feed(c).unwrap();
            }
            eager.feed_many(text.bytes()).unwrap();
            let result = planned.accept().unwrap();
            assert_eq!(result, (expected, trace));
            assert_eq!(
                eager
                    .accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .collect::<Vec<_>>(),
                vec![result]
            );
        }
    }
}

mod optional_sum_seed {
    macro_rules! grammar {
        ($id:ident, $($opt:tt)*) => {
            mod $id {
                use rusty_lr::lr1;
                lr1! {
                    %tokentype u8;
                    %start Root;
                    %userdata Vec<u8>;
                    $($opt)*
                    Root(u8): seed=Seed? xs=$sep(Item,b',',+) b';' {
                        xs.into_iter().fold(seed.unwrap_or(17), |a,b|a.wrapping_add(b))
                    };
                    Seed(u8): b'+' b':' {data.push(42); 254};
                    Item(u8): d=[b'0'-b'9'] {data.push(d); d-b'0'};
                }
            }
        };
    }
    grammar!(fast,);
    grammar!(plain,%optimize none;);

    #[test]
    fn forwarding_keeps_first_item_and_applies_seed_once() {
        for (s, expected) in [("0;", 17), ("8,7;", 32), ("+:9;", 7), ("+:1,9,3;", 11)] {
            let mut eager = fast::RootContext::new(vec![]);
            let mut planned = fast::RootContext::new(vec![]);
            let mut ordinary = plain::RootContext::new(vec![]);
            eager.feed_many(s.bytes()).unwrap();
            for t in s.bytes() {
                planned.feed(t).unwrap();
                ordinary.feed(t).unwrap();
            }
            let reference = ordinary.accept().unwrap();
            assert_eq!(reference.0, expected);
            assert_eq!(planned.accept().unwrap(), reference);
            assert_eq!(eager.accept().unwrap(), reference);
        }
    }
}

mod optional_list_consumers {
    use rusty_lr::lr1;
    lr1! {
        %tokentype u8;
        %start S;
        S(u8): values=(b'('! $sep(Digit,b',',*) b')'!)? b';' {
            let sum = values.map_or(42u8,|xs|xs.into_iter().fold(250u8,|a,b|a.wrapping_add(b)));
            sum
        };
        Digit(u8): d=[b'0'-b'9'] {d-b'0'};
    }

    #[test]
    fn absent_and_present_empty_lists_have_distinct_results() {
        for (input, expected) in [(";", 42), ("();", 250), ("(3);", 253), ("(4,5);", 3)] {
            let mut regular = SContext::new(());
            for token in input.bytes() {
                regular.feed(token).unwrap();
            }
            assert_eq!(regular.accept().unwrap().0, expected);
            assert_eq!(SContext::new(()).parse(input.bytes()).unwrap().0, expected);
        }
    }
}

mod counted_tokens {
    use rusty_lr::lr1;
    #[derive(Clone, Copy, Debug)]
    pub enum Token {
        Open,
        Item,
        Close,
        End,
    }
    lr1! {
        %tokentype Token;
        %token open Token::Open;
        %token item Token::Item;
        %token close Token::Close;
        %token end Token::End;
        %start S;
        S(usize): xs=(open! item+ close!)? end! {xs.map_or(9usize,|v|v.len())}
        | xs=item+ end! {1usize.wrapping_add(xs.len())};
    }
    #[test]
    fn counts_are_shared_across_direct_and_optional_uses() {
        use Token::*;
        for (input, expected) in [
            (vec![End], 9),
            (vec![Open, Item, Item, Close, End], 2),
            (vec![Item, Item, End], 3),
        ] {
            assert_eq!(SContext::new(()).parse(input).unwrap().0, expected);
        }
    }
}

mod retained_tokens {
    use rusty_lr::lr1;
    use std::rc::Rc;
    #[derive(Debug, Clone)]
    pub enum Token {
        Value(Rc<()>),
        End,
    }
    lr1! {
        %tokentype Token;
        %token value Token::Value(_);
        %token end Token::End;
        %start S;
        S(usize): xs=value+ end! {xs.len()};
    }

    #[test]
    fn length_only_non_copy_tokens_live_until_their_consumer() {
        let value = Rc::new(());
        let mut ctx = SContext::new(());
        let first = Token::Value(value.clone());
        assert!(matches!(&first, Token::Value(v) if Rc::ptr_eq(&value,v)));
        ctx.feed_many([first, Token::Value(value.clone()), Token::End])
            .unwrap();
        let references = Rc::strong_count(&value);
        assert!(references >= 3);
        let mut copy = ctx.clone();
        assert_eq!(Rc::strong_count(&value), 2 * references - 1);
        assert_eq!(copy.accept().unwrap().0, 2);
        assert_eq!(Rc::strong_count(&value), references);
        assert_eq!(ctx.accept().unwrap().0, 2);
        assert_eq!(Rc::strong_count(&value), 1);
    }
}

mod incremental_numbers {
    macro_rules! grammar {
        ($name:ident, $level:ident) => {
            mod $name {
                rusty_lr::lr1! {
                    %optimize $level;
                    %tokentype u8;
                    %start S;
                    %userdata Vec<u8>;
                    %error &'static str;
                    S(u32): WS n=Number b';' { n } | WS b'(' s=S b')' { s };
                    WS: b' '*!;
                    Number(u32): d=[b'0'-b'9'] { data.push(d); (d-b'0') as u32 }
                        | n=Number d=[b'0'-b'9'] {
                            data.push(d);
                            if d == b'9' { return Err("rejected digit"); }
                            n*10 + (d-b'0') as u32
                        };
                }
            }
        };
    }
    grammar!(fast, speed);
    grammar!(plain, none);

    #[test]
    fn split_numbers_preserve_actions_and_diagnostics() {
        use rusty_lr::parser::semantic_value::SemanticValue;
        assert!(fast::Data::COMPILED_BATCH);
        assert!(!plain::Data::COMPILED_BATCH);
        for input in [
            "1234;", "(123;)", "  123;", "1", "12!", "  (12;", "193;", "129;", "((193;))", "12",
            "12 ", "12345;",
        ] {
            let reference = plain::SContext::new(Vec::new()).parse(input.as_bytes());
            // State numbers belong to the generated tables. Compare the
            // reported state against a single chunk with the same tables.
            let whole = fast::SContext::new(Vec::new()).parse(input.as_bytes());
            let bytes = input.as_bytes();
            for i in 0..=bytes.len() {
                for j in i..=bytes.len() {
                    let mut ctx = fast::SContext::new(Vec::new());
                    let result = ctx
                        .feed_many(&bytes[..i])
                        .and_then(|_| ctx.feed_many(&bytes[i..j]))
                        .and_then(|_| bytes[j..].iter().try_for_each(|&t| ctx.feed(t)))
                        .and_then(|_| ctx.accept());
                    if let Ok(expected) = &reference {
                        // The returned user data records every action in order.
                        assert_eq!(&result.unwrap(), expected, "{input} at {i}, {j}");
                    } else {
                        let a = reference.as_ref().unwrap_err().as_syntax().unwrap();
                        let b = result.unwrap_err().into_syntax().unwrap();
                        assert_eq!(a.input_index, b.input_index, "{input} at {i}, {j}");
                        assert_eq!(a.term, b.term);
                        let bulk = whole.as_ref().unwrap_err().as_syntax().unwrap();
                        assert_eq!(b.branch_errors.len(), 1);
                        assert_eq!(b.branch_errors[0].state(), bulk.branch_errors[0].state());
                        let (a, b) = (&a.branch_errors[0], &b.branch_errors[0]);
                        assert_eq!(a.userdata(), b.userdata());
                        assert_eq!(a.reduce_action_error(), b.reduce_action_error());
                    }
                }
            }
        }
    }

    mod unicode {
        rusty_lr::lr1! {
            %optimize speed;
            %tokentype char;
            %start S;
            S(String): s=Letters '!' { s };
            Letters(String): ch=['α'-'ω'] { ch.to_string() }
                | mut_s=Letters ch=['α'-'ω'] { let mut s=mut_s; s.push(ch); s };
        }

        #[test]
        fn resume_inside_multibyte_text() {
            let mut ctx = SContext::new(());
            ctx.feed_many("αβ").unwrap();
            ctx.feed('γ').unwrap();
            ctx.feed_many("δε!").unwrap();
            assert_eq!(ctx.accept().unwrap().0, "αβγδε");
        }
    }
}

mod speed_batches {
    mod recursive {
        rusty_lr::lr1! {
            %optimize speed;
            %tokentype u8;
            %start Expr;
            %left b'+';
            Expr([u64; 12]): b'x' { [1; 12] } | l=Expr b'+' r=Expr { [l[0] + r[0]; 12] };
        }
    }
    mod compact {
        rusty_lr::lr1! {
            %optimize speed;
            %tokentype u8;
            %start Word;
            Word(usize): xs=b'a'+ b';' { xs.len() };
        }
    }
    #[test]
    fn stack_and_dispatch_survive_chunk_boundaries_and_failure() {
        use rusty_lr::parser::semantic_value::SemanticValue;
        assert!(recursive::Data::TYPED_STACK);
        assert!(compact::Data::COMPILED_BATCH);
        let mut ctx = recursive::ExprContext::new(());
        let tokens = (0..139)
            .map(|i| if i % 2 == 0 { b'x' } else { b'+' })
            .collect::<Vec<_>>();
        for chunk in [1, 31, 32, 55, 139] {
            ctx.reset(());
            for part in tokens.chunks(chunk) {
                ctx.feed_many(part.iter().copied()).unwrap();
            }
            assert_eq!(ctx.accept().unwrap().0, [70; 12]);
        }
        let mut word = compact::WordContext::new(());
        assert_eq!(word.parse("aaa;".bytes()).unwrap().0, 3);
        word.reset(());
        assert_eq!(
            word.parse("aaax".bytes())
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .input_index,
            3
        );
    }
}

mod shared_unit_tail {
    rusty_lr::lr1! {
        %tokentype char;
        %start Root;
        %allow reduce_reduce_conflict('b');
        Root(u8): X 'b' 'c' {{ 1 }} | Y 'b' 'c' {{ 2 }};
        X: A;
        Y: A;
        A: 'a';
    }
    #[test]
    fn resolving_a_shared_unit_chain_preserves_both_alternatives() {
        let mut ctx = RootContext::new(());
        ctx.feed_many("abc".chars()).unwrap();
        assert_eq!(
            ctx.accept_all()
                .unwrap()
                .map(Result::unwrap)
                .collect::<Vec<_>>(),
            [(1, ()), (2, ())]
        );
    }
}

mod speed_replay_boundaries {
    rusty_lr::lr1! {
        %optimize speed;
        %tokentype u8;
        %start Expr;
        %left b'+';
        %error &'static str;
        Expr([u64; 12]): b'x' { [1; 12] }
            | b'(' v=Expr b')' { v }
            | lookahead=Expr b'+' r=Expr {
                if lookahead[0] + r[0] == 37 { return Err("limit"); }
                [lookahead[0] + r[0]; 12]
            };
    }
    #[test]
    fn group_boundaries_and_rejected_reductions_match_single_steps() {
        let good = "x+".repeat(20) + "(x+x)";
        let bad = "x+".repeat(37) + "x";
        for (text, valid) in [(good, true), (bad, false)] {
            for split in [1, 32, 40, 41, 42, 43, text.len()] {
                let mut ctx = ExprContext::new(());
                let mut single = ExprContext::new(());
                let expected = text.bytes().try_for_each(|t| single.feed(t));
                let actual = ctx
                    .feed_many(text[..split].bytes())
                    .and_then(|_| ctx.feed_many(text[split..].bytes()));
                if valid {
                    expected.unwrap();
                    actual.unwrap();
                    assert_eq!(ctx.accept().unwrap(), single.accept().unwrap());
                } else {
                    let (a, b) = (
                        actual.unwrap_err().into_syntax().unwrap(),
                        expected.unwrap_err().into_syntax().unwrap(),
                    );
                    assert_eq!(a.input_index, b.input_index);
                    assert_eq!(a.branch_errors[0].state(), b.branch_errors[0].state());
                    assert_eq!(a.branch_errors[0].reduce_action_error(), Some(&"limit"));
                }
            }
        }
    }
}
mod speed_chain_chunks {
    rusty_lr::lr1! {
        %optimize speed;
        %tokentype char;
        %start Word;
        Word(u8): "abcdef" {{1}} | "az" {{2}};
    }
    #[test]
    fn resume_each_literal_offset() {
        for (text, expected) in [("abcdef", 1), ("az", 2)] {
            for split in 0..=text.len() {
                let mut ctx = WordContext::new(());
                ctx.feed_many(text[..split].chars()).unwrap();
                assert_eq!(ctx.parse(text[split..].chars()).unwrap().0, expected);
            }
        }
    }
}

mod unit_reduction_location {
    use rusty_lr::lr1;

    lr1! {
        %tokentype char;
        %start S;
        %location std::ops::Range<usize>;

        S(std::ops::Range<usize>): A 'x' { A } | B 'y' { @B.clone() };
        A(std::ops::Range<usize>): 's' { @$.clone() };
        B: lookahead='t' {
            assert_eq!(lookahead, 't');
            assert_eq!(@0, &@lookahead);
            assert_eq!(@0, @$);
        };
    }

    #[test]
    fn unit_actions_read_their_own_location() {
        for (first, last, expected) in [('s', 'x', 0..1), ('t', 'y', 0..1)] {
            let mut ctx = SContext::new(());
            let (span, _) = ctx
                .parse_with_locations([(first, 0..1), (last, 1..2)])
                .unwrap();
            assert_eq!(span, expected);
        }
    }
}

mod unit_boundaries {
    // Run the same checks against the source grammar and the optimized parser.
    macro_rules! cases {
        ($mode:ident) => {
            mod $mode {
                rusty_lr::lr1! {
                    %optimize $mode;
                    %tokentype char;
                    %userdata String;
                    %error &'static str;
                    %allow reduce_reduce_conflict(['y' 'c']);
                    %allow reduce_reduce_conflict($);
                    %start Language;
                    %start Reject;
                    %start Priority;
                    %start Checked;
                    %start Recover;
                    %start Flip;
                    %start Term;

                    // These priorities apply in separate states after C and D.
                    Language: High 'c' 'x' | Low 'c' 'y';
                    High: C %dprec 2;
                    Low: D %dprec 1;
                    C: 'p';
                    D: 'p';

                    Priority: A 'y' %dprec 1 { data.push('L'); }
                            | B 'y' %dprec 2 { data.push('R'); };
                    Reject: A 'y' %dprec 1 { data.push('L'); }
                          | B 'y' %dprec 2 { if data.is_empty() { return Err("rejected"); } };
                    A: 'x';
                    B: 'x';

                    // Alias can absorb Inner, but the action must run before
                    // Check and survive the loss of Recover's first alternative.
                    Checked: Alias Check { data.push('S'); };
                    Recover: Alias 'b' 'c' | error ';';
                    Alias: Inner;
                    Inner: 'a' { data.push('A'); };
                    Check: 'b' 'c' {
                        if data.is_empty() { return Err("missing prefix"); }
                        data.push('B');
                    };

                    Flip: F 'y' { data.push('L'); } | G 'y' { data.push('R'); };
                    G: 'w';
                    F: 'w';
                    Term: 'u' | 'z' 'u' | 'z' 'v' | 'v' | 'z' Term { data.push('!'); };
                }

                #[test]
                fn priorities_only_compete_in_the_original_cell() {
                    for input in ["pcx", "pcy"] {
                        LanguageContext::new(String::new()).parse(input).unwrap();
                    }
                    let results: Vec<_> = PriorityContext::new(String::new())
                        .parse_all("xy")
                        .unwrap()
                        .map(|r| r.unwrap().1)
                        .collect();
                    assert_eq!(results, ["L", "R"]);
                    let (_, log) = RejectContext::new(String::new()).parse("xy").unwrap();
                    assert_eq!(log, "L");
                }

                #[test]
                fn a_sibling_can_observe_an_earlier_action() {
                    let (_, log) = CheckedContext::new(String::new()).parse("abc").unwrap();
                    assert_eq!(log, "ABS");
                }

                #[test]
                fn recovery_keeps_effects_of_completed_reductions() {
                    let (_, log) = RecoverContext::new(String::new()).parse("ab;").unwrap();
                    assert_eq!(log, "A");
                }

                #[test]
                fn alternatives_keep_their_relative_order() {
                    let results: Vec<_> = FlipContext::new(String::new())
                        .parse_all("wy")
                        .unwrap()
                        .map(|r| r.unwrap().1)
                        .collect();
                    assert_eq!(results, ["R", "L"]);
                }

                #[test]
                fn terminal_classes_do_not_reorder_competing_reductions() {
                    for (input, expected) in [("zu", ["!", ""]), ("zv", ["", "!"])] {
                        let results: Vec<_> = TermContext::new(String::new())
                            .parse_all(input)
                            .unwrap()
                            .map(|r| r.unwrap().1)
                            .collect();
                        assert_eq!(results, expected);
                    }
                }
            }
        };
    }
    cases!(none);
    cases!(balanced);
}

mod unit_location {
    use super::TraceLoc;

    rusty_lr::lr1! {
        %tokentype char;
        %location TraceLoc;
        %start S;
        S(TraceLoc): A { @A }
            | left=Empty 'b' right=Empty {
                assert_eq!(@left, TraceLoc::default());
                @right
            }
            | 'c' error ';' { @error };
        A: 'a';
        Empty: ;
    }

    #[test]
    fn a_single_child_preserves_its_location() {
        let (span, _) = SContext::new(())
            .parse_with_locations([('a', TraceLoc::token(7))])
            .unwrap();
        assert_eq!(span, TraceLoc::token(7));
    }

    #[test]
    fn empty_spans_start_after_the_previous_token_even_across_gaps() {
        let parse = |s: &str| {
            SContext::new(())
                .parse_with_locations(s.chars().enumerate().map(|(i, t)| (t, TraceLoc::token(i))))
                .unwrap()
                .0
        };
        assert_eq!(
            parse("b"),
            TraceLoc {
                tokens: vec![],
                start: 5,
                end: 5
            }
        );
        // Nothing was popped. Absorb the two unexpected tokens into
        // the error span, starting immediately after the prefix.
        assert_eq!(
            parse("caa;"),
            TraceLoc {
                tokens: vec![1, 2],
                start: 5,
                end: 25
            }
        );
    }
}

mod unit_before_choice {
    use std::cell::Cell;
    use std::rc::Rc;

    rusty_lr::lr1! {
        %tokentype char;
        %userdata Rc<Cell<usize>>;
        %start S;
        %allow reduce_reduce_conflict($);
        S(u8): Shared {{ 1 }} | Shared {{ 2 }};
        Shared: 'x' { data.set(data.get() + 1); };
    }

    #[test]
    fn a_shared_unit_action_runs_once_before_the_choice() {
        let count = Rc::new(Cell::new(0));
        let results: Vec<_> = SContext::new(count.clone())
            .parse_all("x")
            .unwrap()
            .map(|r| r.unwrap().0)
            .collect();
        assert_eq!(results, [1, 2]);
        assert_eq!(count.get(), 1);
    }
}
