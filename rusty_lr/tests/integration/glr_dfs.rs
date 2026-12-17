use std::cell::Cell;
use std::collections::BTreeSet;
use std::rc::Rc;

use rusty_lr::lr1;

mod ambiguous_and_discard_branch {
    use super::*;

    lr1! {
        %glr;
        %allow shift_reduce_conflict_glr('*');
        %allow shift_reduce_conflict_glr('+');
        %tokentype char;
        %userdata Vec<&'static str>;
        %start E;

        Digit(String): d=['0'-'9'] { d.to_string() };
        E(String)
            : left=E '+' right=E { data.push("+"); format!("({}+{})", left, right) }
            | left=E '*' right=E { data.push("*"); format!("({}*{})", left, right) }
            | Digit
            ;
    }

    #[test]
    fn dfs_enumerates_exact_same_parse_set_as_bfs_via_discard_branch() {
        let input = "1+2*3+4";

        let mut bfs = EBfsContext::new(Vec::new());
        for ch in input.chars() {
            bfs.feed(ch).unwrap();
        }
        let bfs_results: BTreeSet<(String, Vec<&'static str>)> =
            bfs.accept_all().unwrap().collect();
        assert_eq!(bfs_results.len(), 5);

        let mut dfs = EDfsContext::new(Vec::new());
        for ch in input.chars() {
            dfs.feed(ch).unwrap();
            dfs.debug_check();
        }

        let mut dfs_results: BTreeSet<(String, Vec<&'static str>)> = BTreeSet::new();
        while !dfs.is_empty() {
            let mut fork = dfs.clone();
            dfs_results.insert(fork.accept().unwrap());
            assert!(dfs.discard_branch().is_some());
            dfs.debug_check();
        }
        assert!(dfs.discard_branch().is_none());
        assert!(dfs.is_empty());
        assert!(dfs.feed('+').unwrap_err().is_consumed_context());
        assert!(dfs.accept().unwrap_err().is_consumed_context());
        for res in &dfs_results {
            assert!(bfs_results.contains(res), "unexpected DFS result: {res:?}");
        }

        let mut single = EDfsContext::new(Vec::new());
        for ch in input.chars() {
            single.feed(ch).unwrap();
        }
        assert!(bfs_results.contains(&single.accept().unwrap()));
        assert!(single.is_empty());
        assert!(single.discard_branch().is_none());
    }
}

mod delayed_and_nested_backtracking {
    use super::*;

    lr1! {
        %glr;
        %nooptim;
        %tokentype char;
        %userdata Vec<&'static str>;
        %start S;

        S(&'static str)
            : A 'b' 'c' 'x' { "branch_A" }
            | B 'b' 'c' 'y' { "branch_B" }
            | C 'b' 'c' 'z' { "branch_C" }
            ;
        A(()): 'a' { data.push("reduce_A"); };
        B(()): 'a' { data.push("reduce_B"); };
        C(()): 'a' { data.push("reduce_C"); };
    }

    mod nested_four_way {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %userdata Vec<&'static str>;
            %start S;

            S(&'static str)
                : P1 'b' Q1 'd' '1' { "P1_Q1" }
                | P1 'b' Q2 'd' '2' { "P1_Q2" }
                | P2 'b' Q1 'd' '3' { "P2_Q1" }
                | P2 'b' Q2 'd' '4' { "P2_Q2" }
                ;
            P1(()): 'a' { data.push("P1"); };
            P2(()): 'a' { data.push("P2"); };
            Q1(()): 'c' { data.push("Q1"); };
            Q2(()): 'c' { data.push("Q2"); };
        }
    }

    #[test]
    fn buffered_token_and_nested_checkpoint_backtracking() {
        for (tail, expected_val, expected_tag) in [
            ('x', "branch_A", "reduce_A"),
            ('y', "branch_B", "reduce_B"),
            ('z', "branch_C", "reduce_C"),
        ] {
            let mut dfs = SDfsContext::new(Vec::new());
            for ch in ['a', 'b', 'c', tail] {
                dfs.feed(ch).unwrap();
                dfs.debug_check();
            }
            let (val, ud) = dfs.accept().unwrap();
            assert_eq!(val, expected_val);
            assert_eq!(ud, vec![expected_tag]);
        }

        let mut walk = SDfsContext::new(Vec::new());
        for ch in ['a', 'b', 'c'] {
            walk.feed(ch).unwrap();
        }
        let mut seen = Vec::new();
        while !walk.is_empty() {
            seen.push(walk.discard_branch().unwrap());
            walk.debug_check();
        }
        seen.sort();
        assert_eq!(seen, [vec!["reduce_A"], vec!["reduce_B"], vec!["reduce_C"]]);

        for (end, expected_val, expected_ud) in [
            ('1', "P1_Q1", vec!["P1", "Q1"]),
            ('2', "P1_Q2", vec!["P1", "Q2"]),
            ('3', "P2_Q1", vec!["P2", "Q1"]),
            ('4', "P2_Q2", vec!["P2", "Q2"]),
        ] {
            let mut dfs = nested_four_way::SDfsContext::new(Vec::new());
            for ch in ['a', 'b', 'c', 'd', end] {
                dfs.feed(ch).unwrap();
                dfs.debug_check();
            }
            assert_eq!(dfs.accept().unwrap(), (expected_val, expected_ud));
        }
    }
}

mod clone_counting {
    use super::*;

    #[derive(Debug, PartialEq, Eq)]
    pub struct TrackedToken {
        pub kind: char,
        pub clones: Rc<Cell<usize>>,
    }

    impl Clone for TrackedToken {
        fn clone(&self) -> Self {
            self.clones.set(self.clones.get() + 1);
            TrackedToken {
                kind: self.kind,
                clones: Rc::clone(&self.clones),
            }
        }
    }

    #[derive(Debug, PartialEq, Eq)]
    pub struct TrackedValue {
        pub tag: &'static str,
        pub clones: Rc<Cell<usize>>,
    }

    impl Clone for TrackedValue {
        fn clone(&self) -> Self {
            self.clones.set(self.clones.get() + 1);
            TrackedValue {
                tag: self.tag,
                clones: Rc::clone(&self.clones),
            }
        }
    }

    #[derive(Debug)]
    pub struct TrackedUserData {
        pub value_clones: Rc<Cell<usize>>,
        pub ud_clones: Rc<Cell<usize>>,
        pub log: Vec<&'static str>,
    }

    impl Clone for TrackedUserData {
        fn clone(&self) -> Self {
            self.ud_clones.set(self.ud_clones.get() + 1);
            TrackedUserData {
                value_clones: Rc::clone(&self.value_clones),
                ud_clones: Rc::clone(&self.ud_clones),
                log: self.log.clone(),
            }
        }
    }

    lr1! {
        %glr;
        %left tok_p;
        %nooptim;
        %tokentype TrackedToken;
        %userdata TrackedUserData;
        %start S;

        %token tok_d TrackedToken { kind: 'd', .. };
        %token tok_a TrackedToken { kind: 'a', .. };
        %token tok_b TrackedToken { kind: 'b', .. };
        %token tok_x TrackedToken { kind: 'x', .. };
        %token tok_y TrackedToken { kind: 'y', .. };
        %token tok_p TrackedToken { kind: '+', .. };

        S(TrackedValue): Det | Amb | LeftAssoc;

        Det(TrackedValue)
            : tok_d Det { data.log.push("det_step"); Det }
            | tok_d {
                data.log.push("det_base");
                TrackedValue { tag: "det", clones: Rc::clone(&data.value_clones) }
            }
            ;

        Amb(TrackedValue)
            : Left tok_b tok_x { Left }
            | Right tok_b tok_y { Right }
            ;
        Left(TrackedValue): tok_a {
            data.log.push("left");
            TrackedValue { tag: "left", clones: Rc::clone(&data.value_clones) }
        };
        Right(TrackedValue): tok_a {
            data.log.push("right");
            TrackedValue { tag: "right", clones: Rc::clone(&data.value_clones) }
        };

        LeftAssoc(TrackedValue)
            : LeftAssoc tok_p LeftAssoc {
                data.log.push("left_reduce");
                TrackedValue { tag: "left_assoc", clones: Rc::clone(&data.value_clones) }
            }
            | tok_x {
                TrackedValue { tag: "x", clones: Rc::clone(&data.value_clones) }
            }
            ;
    }

    fn tok(kind: char, counter: &Rc<Cell<usize>>) -> TrackedToken {
        TrackedToken {
            kind,
            clones: Rc::clone(counter),
        }
    }

    #[test]
    fn deterministic_path_and_static_precedence_perform_zero_clones() {
        let term_clones = Rc::new(Cell::new(0));
        let value_clones = Rc::new(Cell::new(0));
        let ud_clones = Rc::new(Cell::new(0));

        let mut dfs = SDfsContext::new(TrackedUserData {
            value_clones: Rc::clone(&value_clones),
            ud_clones: Rc::clone(&ud_clones),
            log: Vec::new(),
        });
        for _ in 0..8 {
            dfs.feed(tok('d', &term_clones)).unwrap();
            assert_eq!(dfs.checkpoint_count(), 0);
            dfs.debug_check();
        }
        let (val, ud) = dfs.accept().unwrap();
        assert_eq!(val.tag, "det");
        assert_eq!(ud.log.len(), 8);
        assert_eq!(value_clones.get(), 0);
        assert_eq!(ud_clones.get(), 0);
        #[cfg(not(feature = "tree"))]
        assert_eq!(term_clones.get(), 0);

        let mut assoc = SDfsContext::new(TrackedUserData {
            value_clones: Rc::clone(&value_clones),
            ud_clones: Rc::clone(&ud_clones),
            log: Vec::new(),
        });
        for ch in ['x', '+', 'x', '+', 'x'] {
            assoc.feed(tok(ch, &term_clones)).unwrap();
            assert_eq!(assoc.checkpoint_count(), 0);
            assoc.debug_check();
        }
        let term_before = term_clones.get();
        let ud_before = ud_clones.get();
        let (val, ud) = assoc.accept().unwrap();
        assert_eq!(val.tag, "left_assoc");
        assert_eq!(ud.log, vec!["left_reduce", "left_reduce"]);
        assert_eq!(term_clones.get(), term_before);
        assert_eq!(ud_clones.get(), ud_before);
    }

    #[test]
    fn backtracking_to_last_alternative_moves_without_extra_clones_and_drains_buffer() {
        let term_clones = Rc::new(Cell::new(0));
        let value_clones = Rc::new(Cell::new(0));
        let ud_clones = Rc::new(Cell::new(0));

        let mut dfs = SDfsContext::new(TrackedUserData {
            value_clones: Rc::clone(&value_clones),
            ud_clones: Rc::clone(&ud_clones),
            log: Vec::new(),
        });

        dfs.feed(tok('a', &term_clones)).unwrap();
        assert_eq!(dfs.checkpoint_count(), 0);
        dfs.feed(tok('b', &term_clones)).unwrap();
        assert_eq!(dfs.checkpoint_count(), 1);
        assert_eq!(ud_clones.get(), 1);
        dfs.debug_check();

        let ud_before = ud_clones.get();
        #[cfg(not(feature = "tree"))]
        let term_before = term_clones.get();
        let value_before = value_clones.get();

        dfs.feed(tok('y', &term_clones)).unwrap();
        dfs.debug_check();

        assert_eq!(dfs.checkpoint_count(), 0);
        assert_eq!(ud_clones.get(), ud_before);
        #[cfg(not(feature = "tree"))]
        assert_eq!(term_clones.get(), term_before);
        assert_eq!(value_clones.get(), value_before);

        let (val, ud) = dfs.accept().unwrap();
        assert_eq!(val.tag, "right");
        assert_eq!(ud.log, vec!["right"]);
        assert_eq!(value_clones.get(), 0);
    }
}

mod static_precedence {
    use super::*;

    lr1! {
        %glr;
        %left '+';
        %left '*';
        %tokentype char;
        %userdata Vec<&'static str>;
        %error String;
        %start E;

        Digit(i32): d=['0'-'9'] { d.to_digit(10).unwrap() as i32 };
        E(i32)
            : left=E '+' right=E { data.push("add"); left + right }
            | left=E '*' right=E { data.push("mul"); left * right }
            | Digit
            ;
    }

    #[test]
    fn static_precedence_matches_bfs_exactly() {
        for input in ["1+2*3+4", "2*3+4*5", "1+2+3*4*5+6"] {
            let mut bfs = EBfsContext::new(Vec::new());
            let mut dfs = EContext::new(Vec::new());
            for ch in input.chars() {
                bfs.feed(ch).unwrap();
                dfs.feed(ch).unwrap();
                dfs.debug_check();
            }
            let bfs_all: Vec<_> = bfs.accept_all().unwrap().collect();
            assert_eq!(bfs_all.len(), 1);
            assert_eq!(dfs.accept().unwrap(), bfs_all[0]);
        }
    }
}

mod error_and_recovery_bfs_parity {
    use super::*;

    mod fork_noaction_restore {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %userdata &'static str;
            %error &'static str;
            %start S;

            S(&'static str): A 'b' ')' { "A_ok" } | B 'b' ';' { "B_ok" };
            A(()): 'a' { *data = "A"; };
            B(()): 'a' { *data = "B"; };
        }
    }

    mod mixed_reduce_and_noaction {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %userdata &'static str;
            %error &'static str;
            %start S;

            S(&'static str): A 'b' FailA 'x' { "A_ok" } | B 'b' 'y' { "B_ok" };
            A(()): 'a' { *data = "A"; };
            B(()): 'a' { *data = "B"; };
            FailA(()): "" {
                *data = "A_failed";
                if true { return Err("semantic_reject"); }
            };
        }
    }

    mod all_reduce_errors {
        use super::*;

        lr1! {
            %glr;
            %allow reduce_reduce_conflict_glr('b');
            %nooptim;
            %tokentype char;
            %userdata &'static str;
            %error &'static str;
            %start S;

            S(&'static str): A 'b' FailA 'x' { "A" } | B 'b' FailB 'x' { "B" };
            A(()): 'a' { *data = "A"; };
            B(()): 'a' { *data = "B"; };
            FailA(()): "" { if true { return Err("err_A"); } };
            FailB(()): "" { if true { return Err("err_B"); } };
        }
    }

    mod multi_candidate_panic {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %location std::ops::Range<usize>;
            %userdata Vec<&'static str>;
            %start S;

            S(&'static str)
                : A 'b' error ';' 'x' { data.push("A_recovered"); "A" }
                | B 'b' error ';' 'y' { data.push("B_recovered"); "B" }
                ;
            A(()): 'a' { data.push("A"); };
            B(()): 'a' { data.push("B"); };
        }
    }

    mod semantic_no_panic {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %error &'static str;
            %start S;

            S(&'static str): 'a' Bad 'x' { "ok" } | error 'x' { "recovered" };
            Bad(()): "" { if true { return Err("semantic_err"); } };
        }
    }

    mod rejected_reductions {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %userdata Vec<&'static str>;
            %error &'static str;
            %start S;

            S(&'static str): R1 'b' 'x' { "R1" } | R2 'b' 'y' { "R2" } | 'a' 'b' 'z' { "SHIFT" };
            R1(()): 'a' { data.push("R1"); if true { return Err("r1_err"); } };
            R2(()): 'a' { data.push("R2"); if true { return Err("r2_err"); } };
        }
    }

    #[test]
    fn no_action_and_reduce_error_branch_restoration_match_bfs() {
        // Fork + NoAction restores all branches on feed() and accept()
        let mut bfs = fork_noaction_restore::SBfsContext::new("init");
        let mut dfs = fork_noaction_restore::SDfsContext::new("init");
        for ch in ['a', 'b'] {
            bfs.feed(ch).unwrap();
            dfs.feed(ch).unwrap();
            dfs.debug_check();
        }
        assert_eq!(dfs.checkpoint_count(), 1);
        let bfs_err = bfs.feed('+').unwrap_err();
        let dfs_err = dfs.feed('+').unwrap_err();
        dfs.debug_check();
        let mut bfs_uds: Vec<_> = bfs_err
            .branch_errors
            .iter()
            .map(|e| *e.userdata())
            .collect();
        let mut dfs_uds: Vec<_> = dfs_err
            .branch_errors
            .iter()
            .map(|e| *e.userdata())
            .collect();
        bfs_uds.sort();
        dfs_uds.sort();
        assert_eq!(dfs_uds, bfs_uds);
        assert_eq!(dfs_uds, vec!["A", "B"]);
        bfs.feed(';').unwrap();
        dfs.feed(';').unwrap();
        assert_eq!(dfs.accept().unwrap(), ("B_ok", "B"));
        assert_eq!(bfs.accept().unwrap(), ("B_ok", "B"));

        let mut eof_dfs = fork_noaction_restore::SDfsContext::new("init");
        eof_dfs.feed('a').unwrap();
        eof_dfs.feed('b').unwrap();
        let err = eof_dfs.accept().unwrap_err();
        assert!(!err.is_consumed_context());
        assert_eq!(err.branch_errors.len(), 2);
        eof_dfs.feed(';').unwrap();
        assert_eq!(eof_dfs.accept().unwrap(), ("B_ok", "B"));

        // Mixed ReduceAction + NoAction keeps NoAction branch alive
        let mut m_bfs = mixed_reduce_and_noaction::SBfsContext::new("init");
        let mut m_dfs = mixed_reduce_and_noaction::SDfsContext::new("init");
        for ch in ['a', 'b'] {
            m_bfs.feed(ch).unwrap();
            m_dfs.feed(ch).unwrap();
        }
        let err = m_dfs.feed('x').unwrap_err();
        assert_eq!(
            err.branch_errors.len(),
            m_bfs.feed('x').unwrap_err().branch_errors.len()
        );
        assert!(
            err.branch_errors
                .iter()
                .any(|e| e.reduce_action_error() == Some(&"semantic_reject"))
        );
        assert!(
            err.branch_errors
                .iter()
                .any(|e| e.reduce_action_error().is_none() && *e.userdata() == "B")
        );
        m_bfs.feed('y').unwrap();
        m_dfs.feed('y').unwrap();
        assert_eq!(m_dfs.accept().unwrap(), ("B_ok", "B"));
        assert_eq!(m_bfs.accept().unwrap(), ("B_ok", "B"));

        // All ReduceAction errors consume context
        let mut a_bfs = all_reduce_errors::SBfsContext::new("init");
        let mut a_dfs = all_reduce_errors::SDfsContext::new("init");
        for ch in ['a', 'b'] {
            a_bfs.feed(ch).unwrap();
            a_dfs.feed(ch).unwrap();
        }
        assert_eq!(
            a_dfs.feed('x').unwrap_err().branch_errors.len(),
            a_bfs.feed('x').unwrap_err().branch_errors.len()
        );
        assert!(a_dfs.is_empty());
        assert!(a_dfs.feed('x').unwrap_err().is_consumed_context());
        assert!(a_bfs.feed('x').unwrap_err().is_consumed_context());
    }

    #[test]
    fn lazy_panic_recovery_semantic_no_panic_and_shift_fallback_match_bfs() {
        let mut p_bfs = multi_candidate_panic::SBfsContext::new(Vec::new());
        let mut p_dfs = multi_candidate_panic::SDfsContext::new(Vec::new());
        for (ch, loc) in [
            ('a', 0..1),
            ('b', 1..2),
            ('!', 2..3),
            (';', 3..4),
            ('y', 4..5),
        ] {
            p_bfs.feed_location(ch, loc.clone()).unwrap();
            p_dfs.feed_location(ch, loc).unwrap();
            p_dfs.debug_check();
        }
        let res = p_dfs.accept().unwrap();
        assert_eq!(res, ("B", vec!["B", "B_recovered"]));
        assert_eq!(res, p_bfs.accept().unwrap());

        let mut s_bfs = semantic_no_panic::SBfsContext::with_default_userdata();
        let mut s_dfs = semantic_no_panic::SDfsContext::with_default_userdata();
        s_bfs.feed('a').unwrap();
        s_dfs.feed('a').unwrap();
        let bfs_err = s_bfs.feed('x').unwrap_err();
        let dfs_err = s_dfs.feed('x').unwrap_err();
        assert!(
            bfs_err
                .branch_errors
                .iter()
                .any(|e| e.reduce_action_error() == Some(&"semantic_err"))
        );
        assert!(
            dfs_err
                .branch_errors
                .iter()
                .any(|e| e.reduce_action_error() == Some(&"semantic_err"))
        );
        assert!(s_dfs.is_empty());

        let mut sh_bfs = rejected_reductions::SBfsContext::new(Vec::new());
        let mut sh_dfs = rejected_reductions::SDfsContext::new(Vec::new());
        for ch in ['a', 'b', 'z'] {
            sh_bfs.feed(ch).unwrap();
            sh_dfs.feed(ch).unwrap();
            sh_dfs.debug_check();
        }
        assert_eq!(sh_dfs.accept().unwrap(), ("SHIFT", vec![]));
        assert_eq!(sh_bfs.accept().unwrap(), ("SHIFT", vec![]));
    }
}

mod queries_trees_and_starts {
    use super::*;

    lr1! {
        %glr;
        %nooptim;
        %tokentype char;
        %userdata usize;
        %start S;

        S(&'static str)
            : A 'b' 'x' { "A" }
            | B 'b' 'y' { "B" }
            | C 'b' { "C" }
            ;
        A(()): 'a' { *data += 1; };
        B(()): 'a' { *data += 10; };
        C(()): 'a' { *data += 100; };
    }

    mod panic_query {
        use super::*;

        lr1! {
            %glr;
            %nooptim;
            %tokentype char;
            %start S;

            S(&'static str): A 'b' 'x' { "A" } | B 'b' error ';' { "B_err" };
            A(()): 'a' {};
            B(()): 'a' {};
        }
    }

    mod multi_start {
        use super::*;

        lr1! {
            %glr;
            %tokentype char;
            %start First;
            %start Second;

            First(&'static str): 'a' { "first" };
            Second(&'static str): 'b' { "second" };
        }
    }

    #[test]
    fn cfg_queries_cover_unvisited_checkpoints_without_side_effects() {
        let mut bfs = SBfsContext::new(0);
        let mut dfs = SDfsContext::new(0);
        for ch in ['a', 'b'] {
            bfs.feed(ch).unwrap();
            dfs.feed(ch).unwrap();
        }
        let ud_before = *dfs.userdata();
        for ch in ['a', 'b', 'x', 'y', 'z'] {
            assert_eq!(dfs.can_feed(&ch), bfs.can_feed(&ch));
        }
        assert!(dfs.can_feed(&'x'));
        assert!(dfs.can_feed(&'y'));
        assert!(!dfs.can_feed(&'z'));
        assert_eq!(dfs.can_accept(), bfs.can_accept());
        assert!(dfs.can_accept());
        assert_eq!(dfs.expected_token(), bfs.expected_token());
        assert_eq!(*dfs.userdata(), ud_before);

        #[cfg(feature = "tree")]
        {
            let before = format!("{:?}", dfs.to_tree_list());
            assert!(!before.is_empty());
            let mut fork = dfs.clone();
            fork.feed('y').unwrap();
            let after = format!("{:?}", fork.to_tree_list());
            assert!(after.contains("B"), "expected B in tree list: {after}");
        }

        let _ = dfs.accept().unwrap();
        assert!(!dfs.can_feed(&'x'));
        assert!(!dfs.can_accept());
        assert!(!dfs.can_panic());
        assert!(dfs.expected_token().0.is_empty());

        let mut p_bfs = panic_query::SBfsContext::with_default_userdata();
        let mut p_dfs = panic_query::SDfsContext::with_default_userdata();
        for ch in ['a', 'b'] {
            p_bfs.feed(ch).unwrap();
            p_dfs.feed(ch).unwrap();
        }
        assert!(p_bfs.can_panic());
        assert_eq!(p_dfs.can_panic(), p_bfs.can_panic());
    }

    #[test]
    fn emits_dfs_context_for_every_start_symbol_with_debug_and_clone() {
        assert_eq!(
            std::any::TypeId::of::<multi_start::FirstContext>(),
            std::any::TypeId::of::<multi_start::FirstDfsContext>()
        );
        assert_eq!(
            std::any::TypeId::of::<multi_start::SecondContext>(),
            std::any::TypeId::of::<multi_start::SecondDfsContext>()
        );

        let mut c1: multi_start::FirstDfsContext =
            multi_start::FirstContext::with_default_userdata();
        let mut c1_clone = c1.clone();
        c1.feed('a').unwrap();
        assert!(format!("{c1:?}").contains("DfsContext"));
        assert_eq!(c1.accept().unwrap().0, "first");
        assert!(format!("{c1:?}").contains("consumed"));
        c1_clone.feed('a').unwrap();
        assert_eq!(c1_clone.accept().unwrap().0, "first");

        let mut c2 = multi_start::SecondContext::with_default_userdata();
        c2.feed('b').unwrap();
        assert_eq!(c2.accept().unwrap().0, "second");
    }
}

mod greedy_and_lazy_quantifiers {
    use super::*;

    mod star_plus_opt_sep {
        use super::*;

        lr1! {
            %glr;
            %allow shift_reduce_conflict_glr('*');
            %allow shift_reduce_conflict_glr('a');
            %allow shift_reduce_conflict_glr(',');
            %tokentype char;
            %start LazyComment;
            %start GreedyComment;
            %start LazyCommentEnd;
            %start GreedyCommentEnd;
            %start LazySplit;
            %start GreedySplit;
            %start LazyValueless;
            %start GreedyValueless;
            %start LazyOpt;
            %start GreedyOpt;
            %start LazyOptBacktrack;
            %start LazySep;
            %start GreedySep;
            %start LazySepStar;
            %start GreedySepStar;

            End: '*' '/';

            LazyComment((String, String)): "/*" body=.*? "*/" tail=.* {
                (body.into_iter().collect(), tail.into_iter().collect())
            };
            GreedyComment((String, String)): "/*" body=.* "*/" tail=.* {
                (body.into_iter().collect(), tail.into_iter().collect())
            };

            LazyCommentEnd((String, String)): "/*" body=.+? End tail=.* {
                (body.into_iter().collect(), tail.into_iter().collect())
            };
            GreedyCommentEnd((String, String)): "/*" body=.+ End tail=.* {
                (body.into_iter().collect(), tail.into_iter().collect())
            };

            LazySplit((usize, usize)): first='a'+? second='a'+ { (first.len(), second.len()) };
            GreedySplit((usize, usize)): first='a'+ second='a'+ { (first.len(), second.len()) };

            LazyValueless(usize): 'a'!+? rest='a'+ { rest.len() };
            GreedyValueless(usize): 'a'!+ rest='a'+ { rest.len() };

            LazyOpt((Option<char>, usize)): opt='a'?? rest='a'* { (opt, rest.len()) };
            GreedyOpt((Option<char>, usize)): opt='a'? rest='a'* { (opt, rest.len()) };
            LazyOptBacktrack(Option<char>): opt='a'?? 'b' { opt };

            LazySep((usize, usize)): first=$sep('a', ',', +?) ',' second=$sep('a', ',', +) {
                (first.len(), second.len())
            };
            GreedySep((usize, usize)): first=$sep('a', ',', +) ',' second=$sep('a', ',', +) {
                (first.len(), second.len())
            };

            LazySepStar((usize, usize)): first=$sep('a', ',', *?) second=$sep('a', ',', *) {
                (first.len(), second.len())
            };
            GreedySepStar((usize, usize)): first=$sep('a', ',', *) second=$sep('a', ',', *) {
                (first.len(), second.len())
            };
        }
    }

    mod det_lazy_compat {
        use super::*;

        lr1! {
            %allow lazy_quantifier_without_glr;
            %tokentype char;
            %start Det;

            Det((Vec<char>, Vec<char>, Option<char>, Vec<char>, Option<Vec<char>>))
                : a='a'*? ';' b='b'+? ';' c='c'?? ';' d=$sep('d', ',', +?) ';' e=('e'+)? {
                    (a, b, c, d, e)
                };
        }
    }

    mod per_terminal_and_shared_inner {
        use super::*;

        lr1! {
            %glr;
            %allow shift_reduce_conflict_glr('a');
            %allow shift_reduce_conflict_glr('b');
            %tokentype char;
            %start MixedState;
            %start SharedInner;
            %start ExclLazy;

            MixedState((&'static str, usize, usize))
                : head=['a' 'b']+ 'a' tail=['a' 'b']* { ("greedy", head.len(), tail.len()) }
                | head=['a' 'b']+? 'b' tail=['a' 'b']* { ("lazy", head.len(), tail.len()) }
                ;
            SharedInner(usize)
                : xs='a'+ 'x' { xs.len() }
                | 'a'+? tail='a'+ 'y' { tail.len() }
                ;
            ExclLazy(usize): 'a'*?! tail='a'* { tail.len() };
        }
    }

    mod shift_first_backtrack_and_panic {
        use super::*;

        lr1! {
            %glr;
            %allow shift_reduce_conflict_glr('a');
            %nooptim;
            %tokentype char;
            %userdata Vec<&'static str>;
            %error &'static str;
            %start S;

            S((usize, usize)): head=Head tail=Tail { data.push("ok"); (head, tail) };
            Head(usize): xs='a'+ {
                if xs.len() > 2 {
                    data.push("head_too_long");
                    return Err("head_too_long");
                }
                xs.len()
            };
            Tail(usize): xs='a'+ { xs.len() };
        }

        pub mod panic_grammar {
            use rusty_lr::lr1;

            lr1! {
                %glr;
                %tokentype char;
                %start S;

                S(usize)
                    : xs='a'+ 'b' ';' { xs.len() }
                    | xs='a'+ error ';' { xs.len() }
                    ;
            }
        }
    }

    #[cfg(feature = "tree")]
    mod tree_plus_wrapper {
        use super::*;

        lr1! {
            %glr;
            %tokentype char;
            %start S;

            S(usize): xs='a'+? tail='a'+ { xs.len() + tail.len() };
        }
    }

    fn feed_all<C>(ctx: &mut C, input: &str, mut f: impl FnMut(&mut C, char)) {
        for ch in input.chars() {
            f(ctx, ch);
        }
    }

    #[test]
    fn greedy_vs_lazy_quantifiers_and_bfs_equivalence() {
        use star_plus_opt_sep::*;

        let comment = "/* a * b */ c /* d */";
        let mut l_dfs = LazyCommentContext::with_default_userdata();
        let mut g_dfs = GreedyCommentContext::with_default_userdata();
        let mut l_bfs = LazyCommentBfsContext::with_default_userdata();
        let mut g_bfs = GreedyCommentBfsContext::with_default_userdata();
        for ch in comment.chars() {
            l_dfs.feed(ch).unwrap();
            g_dfs.feed(ch).unwrap();
            l_bfs.feed(ch).unwrap();
            g_bfs.feed(ch).unwrap();
        }
        assert_eq!(
            l_dfs.accept().unwrap().0,
            (" a * b ".into(), " c /* d */".into())
        );
        assert_eq!(
            g_dfs.accept().unwrap().0,
            (" a * b */ c /* d ".into(), "".into())
        );
        let mut l_all: Vec<_> = l_bfs.accept_all().unwrap().map(|(v, _)| v).collect();
        let mut g_all: Vec<_> = g_bfs.accept_all().unwrap().map(|(v, _)| v).collect();
        l_all.sort();
        g_all.sort();
        assert_eq!(l_all, g_all);
        assert_eq!(l_all.len(), 2);

        let mut le = LazyCommentEndDfsContext::with_default_userdata();
        let mut ge = GreedyCommentEndDfsContext::with_default_userdata();
        feed_all(&mut le, comment, |c, ch| c.feed(ch).unwrap());
        feed_all(&mut ge, comment, |c, ch| c.feed(ch).unwrap());
        assert_eq!(
            le.accept().unwrap().0,
            (" a * b ".into(), " c /* d */".into())
        );
        assert_eq!(
            ge.accept().unwrap().0,
            (" a * b */ c /* d ".into(), "".into())
        );

        let mut ls = LazySplitDfsContext::with_default_userdata();
        let mut gs = GreedySplitDfsContext::with_default_userdata();
        let mut lv = LazyValuelessDfsContext::with_default_userdata();
        let mut gv = GreedyValuelessDfsContext::with_default_userdata();
        for ch in "aaaa".chars() {
            ls.feed(ch).unwrap();
            gs.feed(ch).unwrap();
            lv.feed(ch).unwrap();
            gv.feed(ch).unwrap();
        }
        assert_eq!(ls.accept().unwrap().0, (1, 3));
        assert_eq!(gs.accept().unwrap().0, (3, 1));
        assert_eq!(lv.accept().unwrap().0, 3);
        assert_eq!(gv.accept().unwrap().0, 1);

        let mut lo = LazyOptDfsContext::with_default_userdata();
        let mut go = GreedyOptDfsContext::with_default_userdata();
        for ch in "aa".chars() {
            lo.feed(ch).unwrap();
            go.feed(ch).unwrap();
        }
        assert_eq!(lo.accept().unwrap().0, (None, 2));
        assert_eq!(go.accept().unwrap().0, (Some('a'), 1));

        let mut obt = LazyOptBacktrackDfsContext::with_default_userdata();
        feed_all(&mut obt, "ab", |c, ch| c.feed(ch).unwrap());
        assert_eq!(obt.accept().unwrap().0, Some('a'));

        let mut lsep = LazySepDfsContext::with_default_userdata();
        let mut gsep = GreedySepDfsContext::with_default_userdata();
        feed_all(&mut lsep, "a,a,a,a", |c, ch| c.feed(ch).unwrap());
        feed_all(&mut gsep, "a,a,a,a", |c, ch| c.feed(ch).unwrap());
        assert_eq!(lsep.accept().unwrap().0, (1, 3));
        assert_eq!(gsep.accept().unwrap().0, (3, 1));

        let mut lss = LazySepStarDfsContext::with_default_userdata();
        let mut gss = GreedySepStarDfsContext::with_default_userdata();
        feed_all(&mut lss, "a,a", |c, ch| c.feed(ch).unwrap());
        feed_all(&mut gss, "a,a", |c, ch| c.feed(ch).unwrap());
        assert_eq!(lss.accept().unwrap().0, (0, 2));
        assert_eq!(gss.accept().unwrap().0, (2, 0));

        let mut det = det_lazy_compat::DetContext::with_default_userdata();
        feed_all(&mut det, "aa;bb;c;d,d;ee", |c, ch| c.feed(ch).unwrap());
        assert_eq!(
            det.accept().unwrap().0,
            (
                vec!['a', 'a'],
                vec!['b', 'b'],
                Some('c'),
                vec!['d', 'd'],
                Some(vec!['e', 'e']),
            )
        );
    }

    #[test]
    fn per_terminal_shift_order_shift_first_backtrack_panic_and_tree() {
        use per_terminal_and_shared_inner::*;

        let mut m1 = MixedStateDfsContext::with_default_userdata();
        feed_all(&mut m1, "aaaa", |c, ch| c.feed(ch).unwrap());
        assert_eq!(m1.accept().unwrap().0, ("greedy", 3, 0));

        let mut m2 = MixedStateDfsContext::with_default_userdata();
        feed_all(&mut m2, "aaba", |c, ch| c.feed(ch).unwrap());
        assert_eq!(m2.accept().unwrap().0, ("lazy", 2, 1));

        let mut s1 = SharedInnerDfsContext::with_default_userdata();
        feed_all(&mut s1, "aaax", |c, ch| c.feed(ch).unwrap());
        assert_eq!(s1.accept().unwrap().0, 3);

        let mut s2 = SharedInnerDfsContext::with_default_userdata();
        feed_all(&mut s2, "aaaay", |c, ch| c.feed(ch).unwrap());
        assert_eq!(s2.accept().unwrap().0, 3);

        let mut e1 = ExclLazyDfsContext::with_default_userdata();
        feed_all(&mut e1, "aaa", |c, ch| c.feed(ch).unwrap());
        assert_eq!(e1.accept().unwrap().0, 3);

        // ShiftFirst + ReduceError backtrack + queries + discard_branch
        let mut dfs = shift_first_backtrack_and_panic::SDfsContext::new(Vec::new());
        let mut bfs = shift_first_backtrack_and_panic::SBfsContext::new(Vec::new());
        for ch in "aaaa".chars() {
            dfs.feed(ch).unwrap();
            bfs.feed(ch).unwrap();
            dfs.debug_check();
            assert_eq!(dfs.can_feed(&'a'), bfs.can_feed(&'a'));
            assert_eq!(dfs.can_feed(&'z'), bfs.can_feed(&'z'));
            assert_eq!(dfs.can_accept(), bfs.can_accept());
            assert_eq!(dfs.expected_token(), bfs.expected_token());
        }
        assert_eq!(dfs.clone().accept().unwrap(), ((2, 2), vec!["ok"]));
        dfs.discard_branch().unwrap();
        assert_eq!(dfs.clone().accept().unwrap().0, (2, 2));
        dfs.discard_branch().unwrap();
        assert_eq!(dfs.clone().accept().unwrap().0, (1, 3));
        dfs.discard_branch().unwrap();
        assert!(dfs.is_empty());

        // ShiftFirst + panic recovery
        let mut p_dfs =
            shift_first_backtrack_and_panic::panic_grammar::SDfsContext::with_default_userdata();
        let mut p_bfs =
            shift_first_backtrack_and_panic::panic_grammar::SBfsContext::with_default_userdata();
        for ch in ['a', 'a', 'a'] {
            p_dfs.feed(ch).unwrap();
            p_bfs.feed(ch).unwrap();
            assert_eq!(p_dfs.can_panic(), p_bfs.can_panic());
            assert!(p_dfs.can_panic());
        }
        for ch in ['x', ';'] {
            p_dfs.feed(ch).unwrap();
            p_bfs.feed(ch).unwrap();
        }
        let res = p_dfs.accept().unwrap().0;
        let bfs_all: Vec<_> = p_bfs.accept_all().unwrap().map(|(v, _)| v).collect();
        assert!(bfs_all.contains(&res));
        assert_eq!(res, 3);

        #[cfg(feature = "tree")]
        {
            let mut tree_ctx = tree_plus_wrapper::SDfsContext::with_default_userdata();
            feed_all(&mut tree_ctx, "aaa", |c, ch| c.feed(ch).unwrap());
            let rendered = format!("{}", tree_ctx.to_tree_list());
            assert!(rendered.contains("'a'+?"), "unexpected tree:\n{rendered}");
            assert!(
                !rendered.contains("PlusInner"),
                "PlusInner leaked:\n{rendered}"
            );
        }
    }
}

mod forced_prefix {
    use super::*;

    lr1! {
        %glr;
        %nooptim;
        %tokentype char;
        %location std::ops::Range<usize>;
        %userdata Vec<&'static str>;
        %start S;

        S(char): Left 'b' 'x' { 'x' } | Right 'b' 'y' { 'y' };
        Left(()): Prefix { data.push("left"); };
        Right(()): Prefix { data.push("right"); };
        Prefix(()): Atom { data.push("prefix"); };
        Atom(()): 'a' { data.push("atom"); };
    }

    #[test]
    fn reductions_before_a_conflict_run_once_and_survive_backtracking() {
        let mut dfs = SDfsContext::new(Vec::new());
        dfs.feed_location('a', 0..1).unwrap();
        let before: Vec<_> = dfs.state_stack().collect();
        assert!(dfs.feed_location('x', 1..2).is_err());
        assert_eq!(dfs.state_stack().collect::<Vec<_>>(), before);
        assert!(dfs.userdata().is_empty());

        dfs.feed_location('b', 1..2).unwrap();
        dfs.debug_check();
        assert_eq!(dfs.checkpoint_count(), 1);
        let (last, expected) = match dfs.userdata().as_slice() {
            ["atom", "prefix", "left"] => ('y', "right"),
            ["atom", "prefix", "right"] => ('x', "left"),
            other => panic!("unexpected reductions: {other:?}"),
        };
        dfs.feed_location(last, 2..3).unwrap();
        dfs.debug_check();
        assert_eq!(dfs.checkpoint_count(), 0);
        assert_eq!(
            dfs.accept().unwrap(),
            (last, vec!["atom", "prefix", expected])
        );
    }
}

mod compact_linear_plan {
    use super::*;

    lr1! {
        %glr;
        %nooptim;
        %tokentype char;
        %userdata Vec<&'static str>;
        %start S;

        S(usize): 'a' Group 'd' { Group };
        Group(usize): Pair Empty { data.push("group"); Pair + 1 };
        Pair(usize): 'b' 'c' { data.push("pair"); 2 };
        Empty(()): "" { data.push("empty"); };
    }

    #[test]
    fn linear_plan_preserves_empty_reductions_and_retry_order() {
        let mut dfs = SDfsContext::new(Vec::new());
        let mut bfs = SBfsContext::new(Vec::new());
        for ch in "abc".chars() {
            dfs.feed(ch).unwrap();
            bfs.feed(ch).unwrap();
        }
        let stack = dfs.state_stack().collect::<Vec<_>>();
        assert!(dfs.accept().is_err());
        assert_eq!(dfs.state_stack().collect::<Vec<_>>(), stack);
        assert!(dfs.userdata().is_empty());
        dfs.feed('d').unwrap();
        bfs.feed('d').unwrap();
        dfs.debug_check();
        assert_eq!(dfs.checkpoint_count(), 0);
        assert_eq!(dfs.userdata().as_slice(), ["pair", "empty", "group"]);
        let mut cloned = dfs.clone();
        let expected = bfs.accept().unwrap();
        assert_eq!(dfs.accept().unwrap(), expected);
        assert_eq!(cloned.accept().unwrap(), expected);
    }
}

mod reduce_then_shift {
    use super::*;

    lr1! {
        %glr;
        %nooptim;
        %tokentype char;
        %userdata usize;
        %error &'static str;
        %start S;

        S(usize): Item ';' { Item } | error ';' { 0 };
        Item(usize): 'a' {
            *data += 1;
            if *data == 1 { return Err("rejected"); }
            *data
        };
    }

    #[test]
    fn single_reduction_before_shift_reports_semantic_failure_once() {
        let mut dfs = SDfsContext::new(0);
        dfs.feed('a').unwrap();
        let err = dfs.feed(';').unwrap_err();
        assert_eq!(err.branch_errors.len(), 1);
        assert_eq!(
            err.branch_errors[0].reduce_action_error(),
            Some(&"rejected")
        );
        assert_eq!(*err.branch_errors[0].userdata(), 1);
        assert!(dfs.feed(';').unwrap_err().is_consumed_context());

        let mut accepted = SDfsContext::new(1);
        accepted.feed('a').unwrap();
        accepted.feed(';').unwrap();
        accepted.debug_check();
        assert_eq!(accepted.accept().unwrap(), (2, 2));
    }
}

mod planned_error_shift {
    use super::*;

    lr1! {
        %glr;
        %nooptim;
        %tokentype char;
        %userdata usize;
        %start S;
        S(usize): Prefix error ';' { Prefix };
        Prefix(usize): 'a' { *data += 1; *data };
    }

    #[test]
    fn recovery_commits_the_prefix_action_once() {
        let mut dfs = SDfsContext::new(0);
        let mut bfs = SBfsContext::new(0);
        for token in "axx;".chars() {
            assert_eq!(dfs.can_panic(), bfs.can_panic());
            dfs.feed(token).unwrap();
            bfs.feed(token).unwrap();
            dfs.debug_check();
            assert_eq!(dfs.userdata(), bfs.userdata());
        }
        assert_eq!(dfs.accept().unwrap(), (1, 1));
        assert_eq!(bfs.accept().unwrap(), (1, 1));
    }
}

#[deny(deprecated)]
mod conflict_diagnostics {
    rusty_lr::lr1_with_diagnostics! {
        %glr;
        %tokentype char;
        %userdata ();
        %start S;
        %allow reduce_reduce_conflict_glr(',');
        S(bool): A ',' ';' { true } | B ',' '.' { false };
        A: 'x' 'y';
        B: 'x' 'y';
    }

    #[test]
    fn suppressed_diagnostic_preserves_both_branches() {
        for (input, expected) in [("xy,;", true), ("xy,.", false)] {
            let mut context = SContext::new(());
            for ch in input.chars() {
                context.feed(ch).unwrap();
            }
            assert_eq!(context.accept().unwrap(), (expected, ()));
        }
    }
}

// A proven lookahead bound is a hint, even under strict Rust lint settings.
#[deny(deprecated)]
mod bounded_conflict_hint {
    rusty_lr::lr1! {
        %glr;
        %tokentype char;
        %start S;
        S: A ',' ';' | B ',' '.';
        A: 'x' 'y';
        B: 'x' 'y';
    }
}

#[deny(deprecated)]
mod acknowledged_ambiguity {
    rusty_lr::lr1! {
        %glr;
        %tokentype char;
        %start E;
        %allow shift_reduce_conflict_glr('+');
        E: E '+' E | 'n';
    }
}

mod independent_shift {
    use super::*;
    lr1! {
        %glr;
        %deny ambiguity;
        %tokentype char;
        %userdata bool;
        %error &'static str;
        %start S;
        S(char): A 'b' 'x' { 'x' } | 'q' 'a' 'b' 'y' { 'y' };
        A(()): 'q' 'a' { if *data { return Err("rejected"); } };
    }

    #[test]
    fn pending_shift_survives_successful_and_rejected_reductions() {
        for reject in [false, true] {
            let mut dfs = SContext::new(reject);
            let mut bfs = SBfsContext::new(reject);
            for ch in "qab".chars() {
                dfs.feed(ch).unwrap();
                bfs.feed(ch).unwrap();
            }
            assert_eq!(dfs.checkpoint_count(), usize::from(!reject));
            assert!(dfs.can_feed(&'y'));
            dfs.feed('y').unwrap();
            bfs.feed('y').unwrap();
            assert_eq!(dfs.accept().unwrap(), ('y', reject));
            assert_eq!(bfs.accept().unwrap(), ('y', reject));
        }
    }
}
