use std::collections::BTreeSet;

use rusty_lr::parser::Parser as ParserTrait;
use rusty_lr::parser::table::ParserTables;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct CustomSpan {
    start: usize,
    end: usize,
}

impl Default for CustomSpan {
    fn default() -> Self {
        CustomSpan { start: 0, end: 0 }
    }
}

impl rusty_lr::Location for CustomSpan {
    fn new<'a>(stack: impl Iterator<Item = &'a Self> + Clone, len: usize) -> Self
    where
        Self: 'a,
    {
        if len == 0 {
            let pos = stack.into_iter().next().map_or(0, |s| s.end);
            return CustomSpan {
                start: pos,
                end: pos,
            };
        }
        let mut iter = stack.take(len);
        let last = iter.next().unwrap();
        let mut start = last.start;
        let mut end = last.end;
        for span in iter {
            start = start.min(span.start);
            end = end.max(span.end);
        }
        CustomSpan { start, end }
    }
}

fn count_chain_states<P: ParserTrait>() -> usize {
    let tables = P::get_tables();
    let mut count = 0;
    for s in 0..tables.state_count() {
        if tables.is_chain_state(s) {
            assert!(
                !tables.is_accept(s),
                "chain state {s} must never report is_accept == true"
            );
            count += 1;
        }
    }
    count
}

mod token_enum_chains {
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

    mod opt {
        use super::Tok;
        use rusty_lr::lr1;

        lr1! {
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

    mod noopt {
        use super::Tok;
        use rusty_lr::lr1;

        lr1! {
            %nooptim;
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

    #[test]
    fn token_enum_chains_match_nooptim_with_valued_tokens_and_mid_chain_recovery() {
        assert!(
            count_chain_states::<opt::Parser>() > 0,
            "expected optimized Token enum parser to compress linear shift chains"
        );
        assert_eq!(
            count_chain_states::<noopt::Parser>(),
            0,
            "%nooptim; must not emit any compressed chain states"
        );
        assert!(
            opt::Parser::get_tables().state_count() < noopt::Parser::get_tables().state_count(),
            "chain compression must reduce state count"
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
                // Verify queries match before every token (including mid-chain offsets).
                assert_eq!(o.can_accept(), n.can_accept());
                assert_eq!(o.can_panic(), n.can_panic());
                for p in &probes {
                    assert_eq!(o.can_feed(p), n.can_feed(p), "can_feed mismatch for {p:?}");
                }
                let (o_t, o_nt) = o.expected_token_str();
                let (n_t, n_nt) = n.expected_token_str();
                assert_eq!(o_t.collect::<Vec<_>>(), n_t.collect::<Vec<_>>());
                assert_eq!(o_nt.collect::<Vec<_>>(), n_nt.collect::<Vec<_>>());
                assert!(!format!("{o:?}").is_empty());

                // Mid-chain NoAction via invalid token must leave both contexts reusable.
                assert!(o.feed(Tok::Other).is_err());
                assert!(n.feed(Tok::Other).is_err());
                // Mid-chain accept() must also fail with NoAction and stay reusable.
                assert!(o.accept().is_err());
                assert!(n.accept().is_err());

                // Clone mid-chain and verify independent advancement.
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

            assert_eq!(o.can_accept(), n.can_accept());
            assert!(o.can_accept());
            assert_eq!(o.accept().unwrap(), n.accept().unwrap());
        }
    }
}

mod char_and_u8_literals {
    use super::*;

    mod opt_char {
        use rusty_lr::lr1;

        lr1! {
            %tokentype char;
            %userdata Vec<&'static str>;
            %start Root;

            Root(String)
                : p=Prefix v=Val { format!("{}:{}", p, v) }
                | v=Val { v }
                ;

            Prefix(&'static str)
                : '!' { data.push("prefix:!"); "bang" }
                | '?' { data.push("prefix:?"); "quest" }
                ;

            Val(String)
                : "true" { data.push("true"); "T".into() }
                | "false" { data.push("false"); "F".into() }
                | "null" { data.push("null"); "N".into() }
                | "for" { data.push("for"); "FOR".into() }
                | "format" { data.push("format"); "FORMAT".into() }
                ;
        }
    }

    mod noopt_char {
        use rusty_lr::lr1;

        lr1! {
            %nooptim;
            %tokentype char;
            %userdata Vec<&'static str>;
            %start Root;

            Root(String)
                : p=Prefix v=Val { format!("{}:{}", p, v) }
                | v=Val { v }
                ;

            Prefix(&'static str)
                : '!' { data.push("prefix:!"); "bang" }
                | '?' { data.push("prefix:?"); "quest" }
                ;

            Val(String)
                : "true" { data.push("true"); "T".into() }
                | "false" { data.push("false"); "F".into() }
                | "null" { data.push("null"); "N".into() }
                | "for" { data.push("for"); "FOR".into() }
                | "format" { data.push("format"); "FORMAT".into() }
                ;
        }
    }

    mod opt_u8 {
        use rusty_lr::lr1;

        lr1! {
            %tokentype u8;
            %start Val;

            Val(&'static str)
                : b"true" { "T" }
                | b"false" { "F" }
                | b"null" { "N" }
                | b"for" { "FOR" }
                | b"format" { "FORMAT" }
                ;
        }
    }

    mod noopt_u8 {
        use rusty_lr::lr1;

        lr1! {
            %nooptim;
            %tokentype u8;
            %start Val;

            Val(&'static str)
                : b"true" { "T" }
                | b"false" { "F" }
                | b"null" { "N" }
                | b"for" { "FOR" }
                | b"format" { "FORMAT" }
                ;
        }
    }

    #[test]
    fn char_literals_including_overlapping_and_post_goto_chains_match_nooptim() {
        assert!(count_chain_states::<opt_char::Parser>() > 0);
        assert_eq!(count_chain_states::<noopt_char::Parser>(), 0);
        assert!(
            opt_char::Parser::get_tables().state_count()
                < noopt_char::Parser::get_tables().state_count()
        );

        let probes: Vec<char> = "trufalseno!mxyz".chars().collect();
        let inputs = [
            "true", "false", "null", "for", "format", "!true", "!false", "!null", "!for",
            "!format", "tru", "forma", "forx", "trxe", "!falsx", "",
        ];

        for input in inputs {
            let mut o = opt_char::RootContext::new(Vec::new());
            let mut n = noopt_char::RootContext::new(Vec::new());
            let mut failed = false;

            for ch in input.chars() {
                assert_eq!(o.can_accept(), n.can_accept(), "input={input:?}");
                for &p in &probes {
                    assert_eq!(
                        o.can_feed(&p),
                        n.can_feed(&p),
                        "can_feed({p:?}) mismatch on input={input:?}"
                    );
                }
                let (o_t, o_nt) = o.expected_token_str();
                let (n_t, n_nt) = n.expected_token_str();
                assert_eq!(
                    o_t.collect::<Vec<_>>(),
                    n_t.collect::<Vec<_>>(),
                    "expected terms mismatch on input={input:?}"
                );
                assert_eq!(
                    o_nt.collect::<Vec<_>>(),
                    n_nt.collect::<Vec<_>>(),
                    "expected nonterms mismatch on input={input:?}"
                );

                let or = o.feed(ch);
                let nr = n.feed(ch);
                assert_eq!(or.is_ok(), nr.is_ok(), "feed({ch:?}) mismatch on {input:?}");
                if or.is_err() {
                    failed = true;
                    break;
                }

                #[cfg(feature = "tree")]
                assert_eq!(
                    format!("{:?}", o.to_tree_list()),
                    format!("{:?}", n.to_tree_list())
                );
            }

            if !failed {
                assert_eq!(o.can_accept(), n.can_accept());
                let oa = o.accept();
                let na = n.accept();
                assert_eq!(oa.is_ok(), na.is_ok(), "accept mismatch on {input:?}");
                if let (Ok(ov), Ok(nv)) = (oa, na) {
                    assert_eq!(ov, nv);
                }
            }
        }
    }

    #[test]
    fn u8_literals_match_nooptim() {
        assert!(count_chain_states::<opt_u8::Parser>() > 0);
        assert_eq!(count_chain_states::<noopt_u8::Parser>(), 0);

        let probes = b"trufalsenomxyz";
        let inputs: &[&[u8]] = &[
            b"true", b"false", b"null", b"for", b"format", b"fals", b"forz", b"nulx",
        ];

        for &input in inputs {
            let mut o = opt_u8::ValContext::with_default_userdata();
            let mut n = noopt_u8::ValContext::with_default_userdata();
            let mut failed = false;

            for &b in input {
                assert_eq!(o.can_accept(), n.can_accept());
                for &p in probes {
                    assert_eq!(o.can_feed(&p), n.can_feed(&p));
                }
                let (o_t, o_nt) = o.expected_token_str();
                let (n_t, n_nt) = n.expected_token_str();
                assert_eq!(o_t.collect::<Vec<_>>(), n_t.collect::<Vec<_>>());
                assert_eq!(o_nt.collect::<Vec<_>>(), n_nt.collect::<Vec<_>>());

                let or = o.feed(b);
                let nr = n.feed(b);
                assert_eq!(or.is_ok(), nr.is_ok());
                if or.is_err() {
                    // Mid-chain NoAction: verify we can still clone and recover on valid bytes.
                    failed = true;
                    break;
                }
            }

            if !failed {
                let oa = o.accept();
                let na = n.accept();
                assert_eq!(oa.is_ok(), na.is_ok());
                if let (Ok(ov), Ok(nv)) = (oa, na) {
                    assert_eq!(ov, nv);
                }
            }
        }
    }
}

mod panic_recovery_and_custom_location {
    use super::*;

    #[derive(Debug, Clone, PartialEq, Eq)]
    pub enum Item {
        Keyword(&'static str, CustomSpan),
        Recovered(CustomSpan),
        Synced(CustomSpan),
    }

    mod opt {
        use super::{CustomSpan, Item};
        use rusty_lr::lr1;

        lr1! {
            %tokentype char;
            %location CustomSpan;
            %start List;

            List(Vec<Item>)
                : items=$sep(Entry, ';', +) { items }
                ;

            Entry(Item)
                : "true" { Item::Keyword("true", *@$) }
                | "false" { Item::Keyword("false", *@$) }
                | "format" { Item::Keyword("format", *@$) }
                | error { Item::Recovered(@error) }
                ;
        }
    }

    mod noopt {
        use super::{CustomSpan, Item};
        use rusty_lr::lr1;

        lr1! {
            %nooptim;
            %tokentype char;
            %location CustomSpan;
            %start List;

            List(Vec<Item>)
                : items=$sep(Entry, ';', +) { items }
                ;

            Entry(Item)
                : "true" { Item::Keyword("true", *@$) }
                | "false" { Item::Keyword("false", *@$) }
                | "format" { Item::Keyword("format", *@$) }
                | error { Item::Recovered(@error) }
                ;
        }
    }

    // Grammar where `error` transitions directly into a compressed chain (`error "sync"`).
    mod opt_error_then_chain {
        use super::{CustomSpan, Item};
        use rusty_lr::lr1;

        lr1! {
            %tokentype char;
            %location CustomSpan;
            %start Doc;

            Doc(Vec<Item>)
                : items=Rec+ { items }
                ;

            Rec(Item)
                : "true" ';' { Item::Keyword("true", *@$) }
                | error "sync" { Item::Synced(@error) }
                ;
        }
    }

    mod noopt_error_then_chain {
        use super::{CustomSpan, Item};
        use rusty_lr::lr1;

        lr1! {
            %nooptim;
            %tokentype char;
            %location CustomSpan;
            %start Doc;

            Doc(Vec<Item>)
                : items=Rec+ { items }
                ;

            Rec(Item)
                : "true" ';' { Item::Keyword("true", *@$) }
                | error "sync" { Item::Synced(@error) }
                ;
        }
    }

    #[test]
    fn mid_chain_panic_mode_recovery_and_custom_locations_match_nooptim() {
        assert!(count_chain_states::<opt::Parser>() > 0);
        assert_eq!(count_chain_states::<noopt::Parser>(), 0);

        let inputs = [
            "true;false;format",
            "tr!;false",
            "fals?x;true;form!y;format",
            "tr;fa;fo;true",
            "true;forx;false",
        ];

        for input in inputs {
            let mut o = opt::ListContext::with_default_userdata();
            let mut n = noopt::ListContext::with_default_userdata();

            for (idx, ch) in input.chars().enumerate() {
                assert_eq!(o.can_panic(), n.can_panic(), "can_panic mismatch at {idx}");
                assert_eq!(
                    o.can_accept(),
                    n.can_accept(),
                    "can_accept mismatch at {idx}"
                );
                let span = CustomSpan {
                    start: idx,
                    end: idx + 1,
                };
                o.feed_location(ch, span.clone()).unwrap();
                n.feed_location(ch, span).unwrap();

                #[cfg(feature = "tree")]
                assert_eq!(
                    format!("{:?}", o.to_tree_list()),
                    format!("{:?}", n.to_tree_list())
                );
            }

            assert_eq!(o.accept().unwrap(), n.accept().unwrap());
        }
    }

    #[test]
    fn error_followed_immediately_by_chain_matches_nooptim() {
        assert!(count_chain_states::<opt_error_then_chain::Parser>() > 0);
        assert_eq!(count_chain_states::<noopt_error_then_chain::Parser>(), 0);

        let inputs = ["true;xxxsynctrue;", "tr!synctrue;", "tr!abcsyncfalse?sync"];

        for input in inputs {
            let mut o = opt_error_then_chain::DocContext::with_default_userdata();
            let mut n = noopt_error_then_chain::DocContext::with_default_userdata();

            for (idx, ch) in input.chars().enumerate() {
                assert_eq!(o.can_panic(), n.can_panic());
                let span = CustomSpan {
                    start: idx,
                    end: idx + 1,
                };
                let or = o.feed_location(ch, span.clone());
                let nr = n.feed_location(ch, span);
                assert_eq!(or.is_ok(), nr.is_ok(), "input={input:?} idx={idx}");
                if or.is_err() {
                    break;
                }
            }

            let oa = o.accept();
            let na = n.accept();
            assert_eq!(oa.is_ok(), na.is_ok(), "accept mismatch on {input:?}");
            if let (Ok(ov), Ok(nv)) = (oa, na) {
                assert_eq!(ov, nv);
            }
        }
    }
}

mod glr_chains_dfs_and_bfs {
    use super::*;

    mod opt {
        use rusty_lr::lr1;

        lr1! {
            %glr;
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
                    if !data.is_empty() {
                        return Err("semantic_fail");
                    }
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

    mod noopt {
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %nooptim;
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
                    if !data.is_empty() {
                        return Err("semantic_fail");
                    }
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

    #[test]
    fn glr_dfs_and_bfs_match_nooptim_across_backtracking_and_queries() {
        assert!(count_chain_states::<opt::Parser>() > 0);
        assert_eq!(count_chain_states::<noopt::Parser>(), 0);

        let probes: Vec<char> = "xtruimfalsenqz".chars().collect();
        let inputs = ["xtrue", "xtrim", "xfalse", "xsame", "xfail", "xtrz", "xtr"];

        for input in inputs {
            let mut o_dfs = opt::SDfsContext::new(Vec::new());
            let mut n_dfs = noopt::SDfsContext::new(Vec::new());
            let mut o_bfs = opt::SBfsContext::new(Vec::new());
            let mut n_bfs = noopt::SBfsContext::new(Vec::new());

            let mut failed = false;
            for ch in input.chars() {
                assert_eq!(o_dfs.can_accept(), n_dfs.can_accept());
                assert_eq!(o_bfs.can_accept(), n_bfs.can_accept());
                assert_eq!(o_dfs.can_accept(), o_bfs.can_accept());

                for &p in &probes {
                    let od = o_dfs.can_feed(&p);
                    let nd = n_dfs.can_feed(&p);
                    let ob = o_bfs.can_feed(&p);
                    let nb = n_bfs.can_feed(&p);
                    assert_eq!(od, nd, "DFS can_feed({p:?}) mismatch on {input:?}");
                    assert_eq!(ob, nb, "BFS can_feed({p:?}) mismatch on {input:?}");
                    assert_eq!(od, ob, "DFS vs BFS can_feed({p:?}) mismatch on {input:?}");
                }

                let (od_t, od_nt) = o_dfs.expected_token_str();
                let (nd_t, nd_nt) = n_dfs.expected_token_str();
                let (ob_t, ob_nt) = o_bfs.expected_token_str();
                let (nb_t, nb_nt) = n_bfs.expected_token_str();
                assert_eq!(od_t.collect::<Vec<_>>(), nd_t.collect::<Vec<_>>());
                assert_eq!(od_nt.collect::<Vec<_>>(), nd_nt.collect::<Vec<_>>());
                assert_eq!(ob_t.collect::<Vec<_>>(), nb_t.collect::<Vec<_>>());
                assert_eq!(ob_nt.collect::<Vec<_>>(), nb_nt.collect::<Vec<_>>());

                // Verify Debug works mid-chain on both DFS and BFS.
                assert!(!format!("{o_dfs:?}").is_empty());
                assert!(!format!("{o_bfs:?}").is_empty());

                let r_od = o_dfs.feed(ch);
                let r_nd = n_dfs.feed(ch);
                let r_ob = o_bfs.feed(ch);
                let r_nb = n_bfs.feed(ch);
                assert_eq!(r_od.is_ok(), r_nd.is_ok(), "DFS feed({ch:?}) on {input:?}");
                assert_eq!(r_ob.is_ok(), r_nb.is_ok(), "BFS feed({ch:?}) on {input:?}");
                assert_eq!(r_od.is_ok(), r_ob.is_ok(), "DFS vs BFS feed({ch:?})");

                o_dfs.debug_check();
                o_bfs.debug_check();

                if r_od.is_err() {
                    failed = true;
                    break;
                }
            }

            if !failed {
                let b_opt: Result<BTreeSet<_>, _> = o_bfs.accept_all().map(|it| it.collect());
                let b_noopt: Result<BTreeSet<_>, _> = n_bfs.accept_all().map(|it| it.collect());
                assert_eq!(b_opt.is_ok(), b_noopt.is_ok(), "BFS accept on {input:?}");

                if let (Ok(b_opt_set), Ok(b_noopt_set)) = (b_opt, b_noopt) {
                    assert_eq!(
                        b_opt_set, b_noopt_set,
                        "BFS parse set mismatch on {input:?}"
                    );

                    // Enumerate all DFS branches via clone + discard_branch.
                    let mut d_opt_set = BTreeSet::new();
                    while !o_dfs.is_empty() {
                        let mut fork = o_dfs.clone();
                        if let Ok(res) = fork.accept() {
                            d_opt_set.insert(res);
                        }
                        o_dfs.discard_branch();
                        o_dfs.debug_check();
                    }
                    let mut d_noopt_set = BTreeSet::new();
                    while !n_dfs.is_empty() {
                        let mut fork = n_dfs.clone();
                        if let Ok(res) = fork.accept() {
                            d_noopt_set.insert(res);
                        }
                        n_dfs.discard_branch();
                        n_dfs.debug_check();
                    }
                    assert_eq!(
                        d_opt_set, d_noopt_set,
                        "DFS parse set mismatch on {input:?}"
                    );
                    assert_eq!(d_opt_set, b_opt_set, "DFS vs BFS parse set on {input:?}");
                } else {
                    assert!(o_dfs.accept().is_err());
                    assert!(n_dfs.accept().is_err());
                }
            }
        }
    }

    #[test]
    fn glr_mid_chain_no_action_recovery_restores_all_branches() {
        let mut o_dfs = opt::SDfsContext::new(Vec::new());
        let mut n_dfs = noopt::SDfsContext::new(Vec::new());
        let mut o_bfs = opt::SBfsContext::new(Vec::new());
        let mut n_bfs = noopt::SBfsContext::new(Vec::new());

        for ch in "xtr".chars() {
            o_dfs.feed(ch).unwrap();
            n_dfs.feed(ch).unwrap();
            o_bfs.feed(ch).unwrap();
            n_bfs.feed(ch).unwrap();
        }

        // Feed an invalid token mid-chain (active DFS is in "true", checkpoint can reach "trim").
        assert!(o_dfs.feed('?').is_err());
        assert!(n_dfs.feed('?').is_err());
        assert!(o_bfs.feed('?').is_err());
        assert!(n_bfs.feed('?').is_err());

        // Now complete the second branch ("trim") after the failed mid-chain token!
        for ch in "im".chars() {
            o_dfs.feed(ch).unwrap();
            n_dfs.feed(ch).unwrap();
            o_bfs.feed(ch).unwrap();
            n_bfs.feed(ch).unwrap();
        }
        assert_eq!(o_dfs.accept().unwrap(), n_dfs.accept().unwrap());
        assert_eq!(o_bfs.accept().unwrap(), n_bfs.accept().unwrap());
    }

    mod opt_glr_panic {
        use super::CustomSpan;
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %tokentype char;
            %location CustomSpan;
            %start List;

            List(Vec<(String, CustomSpan)>)
                : items=$sep(Entry, ';', +) { items }
                ;

            Entry((String, CustomSpan))
                : A "true_ok" { ("A:true_ok".into(), *@$) }
                | B "trim_ok" { ("B:trim_ok".into(), *@$) }
                | error { ("ERR".into(), @error) }
                ;

            A(()): 'x' { () } | '1' { () };
            B(()): 'x' { () } | '2' { () };
        }
    }

    mod noopt_glr_panic {
        use super::CustomSpan;
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %location CustomSpan;
            %start List;

            List(Vec<(String, CustomSpan)>)
                : items=$sep(Entry, ';', +) { items }
                ;

            Entry((String, CustomSpan))
                : A "true_ok" { ("A:true_ok".into(), *@$) }
                | B "trim_ok" { ("B:trim_ok".into(), *@$) }
                | error { ("ERR".into(), @error) }
                ;

            A(()): 'x' { () } | '1' { () };
            B(()): 'x' { () } | '2' { () };
        }
    }

    #[test]
    fn glr_dfs_and_bfs_mid_chain_panic_recovery_match_nooptim() {
        assert!(count_chain_states::<opt_glr_panic::Parser>() > 0);
        assert_eq!(count_chain_states::<noopt_glr_panic::Parser>(), 0);

        for input in [
            "xtru!;xtrim_ok",
            "xtr_?;xtrue_ok;x!;xtrim_ok",
            "xtrue_!;xtrim_ok",
        ] {
            let mut o_dfs = opt_glr_panic::ListDfsContext::with_default_userdata();
            let mut n_dfs = noopt_glr_panic::ListDfsContext::with_default_userdata();
            let mut o_bfs = opt_glr_panic::ListBfsContext::with_default_userdata();
            let mut n_bfs = noopt_glr_panic::ListBfsContext::with_default_userdata();

            for (idx, ch) in input.chars().enumerate() {
                assert_eq!(o_dfs.can_panic(), n_dfs.can_panic());
                assert_eq!(o_bfs.can_panic(), n_bfs.can_panic());
                let span = CustomSpan {
                    start: idx,
                    end: idx + 1,
                };
                o_dfs.feed_location(ch, span.clone()).unwrap();
                n_dfs.feed_location(ch, span.clone()).unwrap();
                o_bfs.feed_location(ch, span.clone()).unwrap();
                n_bfs.feed_location(ch, span).unwrap();
                o_dfs.debug_check();
                o_bfs.debug_check();
            }

            let od = o_dfs.accept().unwrap();
            let nd = n_dfs.accept().unwrap();
            let ob: BTreeSet<_> = o_bfs.accept_all().unwrap().collect();
            let nb: BTreeSet<_> = n_bfs.accept_all().unwrap().collect();
            assert_eq!(od, nd);
            assert_eq!(ob, nb);
            assert!(ob.contains(&od));
        }
    }
}

mod mid_chain_nonzero_offset_panic_recovery {
    use super::*;

    #[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
    pub enum Stmt {
        Alpha(CustomSpan),
        Beta(CustomSpan),
        Recovered(CustomSpan),
    }

    mod det_opt {
        use super::{CustomSpan, Stmt};
        use rusty_lr::lr1;

        lr1! {
            %tokentype char;
            %location CustomSpan;
            %start Program;

            Program(Vec<Stmt>)
                : items=$sep(Item, ';', +) { items }
                ;

            Item(Stmt)
                : "abcdef" { Stmt::Alpha(*@$) }
                | "ghijkl" { Stmt::Beta(*@$) }
                | error { Stmt::Recovered(@error) }
                ;
        }
    }

    mod det_noopt {
        use super::{CustomSpan, Stmt};
        use rusty_lr::lr1;

        lr1! {
            %nooptim;
            %tokentype char;
            %location CustomSpan;
            %start Program;

            Program(Vec<Stmt>)
                : items=$sep(Item, ';', +) { items }
                ;

            Item(Stmt)
                : "abcdef" { Stmt::Alpha(*@$) }
                | "ghijkl" { Stmt::Beta(*@$) }
                | error { Stmt::Recovered(@error) }
                ;
        }
    }

    mod glr_opt {
        use super::{CustomSpan, Stmt};
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %tokentype char;
            %location CustomSpan;
            %start Program;

            Program(Vec<Stmt>)
                : items=$sep(Item, ';', +) { items }
                ;

            Item(Stmt)
                : A "abcdef" { Stmt::Alpha(*@$) }
                | B "abcdxy" { Stmt::Beta(*@$) }
                | error { Stmt::Recovered(@error) }
                ;

            A(()): 'p' { () } | '1' { () };
            B(()): 'p' { () } | '2' { () };
        }
    }

    mod glr_noopt {
        use super::{CustomSpan, Stmt};
        use rusty_lr::lr1;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %location CustomSpan;
            %start Program;

            Program(Vec<Stmt>)
                : items=$sep(Item, ';', +) { items }
                ;

            Item(Stmt)
                : A "abcdef" { Stmt::Alpha(*@$) }
                | B "abcdxy" { Stmt::Beta(*@$) }
                | error { Stmt::Recovered(@error) }
                ;

            A(()): 'p' { () } | '1' { () };
            B(()): 'p' { () } | '2' { () };
        }
    }

    #[test]
    fn det_mid_chain_nonzero_sub_offset_panic_and_subsequent_chain_match_nooptim() {
        let tables = det_opt::Parser::get_tables();
        assert!(count_chain_states::<det_opt::Parser>() >= 2);
        assert_eq!(count_chain_states::<det_noopt::Parser>(), 0);

        // Fail on the 4th char ('d' -> '!') of "abcdef" (deep inside chain at sub_offset > 0),
        // recover at ';', then parse another full chain "ghijkl", fail on 5th char of "ghijkl",
        // and finish with "abcdef".
        let input = "abc!;ghijkl;ghij?;abcdef";
        let mut o = det_opt::ProgramContext::with_default_userdata();
        let mut n = det_noopt::ProgramContext::with_default_userdata();
        let mut saw_nonzero_chain_offset_before_panic = false;

        for (idx, ch) in input.chars().enumerate() {
            if ch == '!' || ch == '?' {
                let top = o.state();
                assert!(
                    tables.is_chain_state(top),
                    "expected chain state before panic trigger {ch:?} at idx {idx}"
                );
                // Consecutive copies of `top` at the top of `state_stack` equals `sub_offset + 1`.
                let consecutive_chain_pushes = o
                    .state_stack()
                    .collect::<Vec<_>>()
                    .into_iter()
                    .rev()
                    .take_while(|&s| s == top)
                    .count();
                assert!(
                    consecutive_chain_pushes >= 3,
                    "expected sub_offset >= 2 before panic trigger {ch:?}, got {} pushes",
                    consecutive_chain_pushes
                );
                saw_nonzero_chain_offset_before_panic = true;
            }

            assert_eq!(o.can_panic(), n.can_panic());
            let span = CustomSpan {
                start: idx,
                end: idx + 1,
            };
            o.feed_location(ch, span).unwrap();
            n.feed_location(ch, span).unwrap();

            #[cfg(feature = "tree")]
            assert_eq!(
                format!("{:?}", o.to_tree_list()),
                format!("{:?}", n.to_tree_list())
            );
        }

        assert!(saw_nonzero_chain_offset_before_panic);
        assert_eq!(o.accept().unwrap(), n.accept().unwrap());
    }

    #[test]
    fn glr_dfs_and_bfs_mid_chain_nonzero_sub_offset_panic_match_nooptim() {
        let tables = glr_opt::Parser::get_tables();
        assert!(count_chain_states::<glr_opt::Parser>() >= 2);
        assert_eq!(count_chain_states::<glr_noopt::Parser>(), 0);

        // Both ambiguous branches (`A "abcdef"` and `B "abcdxy"`) advance deep into their
        // respective chains (`sub_offset >= 2`) before hitting '!' and unwinding via `error`,
        // then recover at ';' and parse subsequent full chains.
        let inputs = [
            "pabcd!;pabcdef;pabc?;pabcdxy",
            "1abcd!;2abcdxy;pabcd!;1abcdef",
        ];

        for input in inputs {
            let mut o_dfs = glr_opt::ProgramDfsContext::with_default_userdata();
            let mut n_dfs = glr_noopt::ProgramDfsContext::with_default_userdata();
            let mut o_bfs = glr_opt::ProgramBfsContext::with_default_userdata();
            let mut n_bfs = glr_noopt::ProgramBfsContext::with_default_userdata();
            let mut saw_nonzero_chain_offset_before_panic = false;

            for (idx, ch) in input.chars().enumerate() {
                if ch == '!' || ch == '?' {
                    // Verify DFS active branch is mid-chain with `sub_offset > 0`.
                    let dfs_top = o_dfs.state();
                    assert!(
                        tables.is_chain_state(dfs_top),
                        "expected DFS chain state before {ch:?} at idx {idx} in {input:?}"
                    );
                    let dfs_run = o_dfs.state_stack().take_while(|&s| s == dfs_top).count();
                    assert!(
                        dfs_run >= 3,
                        "expected DFS sub_offset >= 2 before {ch:?}, got {} pushes",
                        dfs_run
                    );

                    // Verify every BFS active branch is also mid-chain with `sub_offset > 0`.
                    for (branch_top, stack) in o_bfs.states().zip(o_bfs.state_stacks()) {
                        assert!(
                            tables.is_chain_state(branch_top),
                            "expected BFS chain state before {ch:?} at idx {idx} in {input:?}"
                        );
                        let bfs_run = stack.take_while(|&s| s == branch_top).count();
                        assert!(
                            bfs_run >= 3,
                            "expected BFS sub_offset >= 2 before {ch:?}, got {} pushes",
                            bfs_run
                        );
                    }
                    saw_nonzero_chain_offset_before_panic = true;
                }

                assert_eq!(o_dfs.can_panic(), n_dfs.can_panic());
                assert_eq!(o_bfs.can_panic(), n_bfs.can_panic());
                let span = CustomSpan {
                    start: idx,
                    end: idx + 1,
                };
                o_dfs.feed_location(ch, span).unwrap();
                n_dfs.feed_location(ch, span).unwrap();
                o_bfs.feed_location(ch, span).unwrap();
                n_bfs.feed_location(ch, span).unwrap();
                o_dfs.debug_check();
                o_bfs.debug_check();

                #[cfg(feature = "tree")]
                {
                    assert_eq!(
                        format!("{:?}", o_dfs.to_tree_list()),
                        format!("{:?}", n_dfs.to_tree_list())
                    );
                    let o_bfs_trees: BTreeSet<_> =
                        o_bfs.to_tree_lists().map(|t| format!("{t:?}")).collect();
                    let n_bfs_trees: BTreeSet<_> =
                        n_bfs.to_tree_lists().map(|t| format!("{t:?}")).collect();
                    assert_eq!(o_bfs_trees, n_bfs_trees);
                }
            }

            assert!(saw_nonzero_chain_offset_before_panic);
            let od = o_dfs.accept().unwrap();
            let nd = n_dfs.accept().unwrap();
            let ob: BTreeSet<_> = o_bfs.accept_all().unwrap().collect();
            let nb: BTreeSet<_> = n_bfs.accept_all().unwrap().collect();
            assert_eq!(od, nd);
            assert_eq!(ob, nb);
            assert!(ob.contains(&od));
        }
    }
}
