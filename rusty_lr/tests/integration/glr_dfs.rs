use std::cell::Cell;
use std::collections::BTreeSet;
use std::rc::Rc;

use rusty_lr::lr1;

mod ambiguous_and_discard_branch {
    use super::*;

    lr1! {
        %allow shift_reduce_conflict('*');
        %allow shift_reduce_conflict('+');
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
    fn batches_keep_checkpoint_order_across_calls() {
        let mut batch = EContext::new(Vec::new()).unwrap();
        batch.feed_many("1+2*".chars()).unwrap();
        assert!(batch.checkpoint_count() > 0);
        batch.feed_many("3+4".chars()).unwrap();
        let mut regular = EContext::new(Vec::new()).unwrap();
        for t in "1+2*3+4".chars() {
            regular.feed(t).unwrap();
        }
        assert!(
            batch
                .accept_all()
                .unwrap()
                .map(Result::unwrap)
                .eq(regular.accept_all().unwrap().map(Result::unwrap))
        );
    }

    #[test]
    fn eager_feeds_keep_alternatives_until_the_token_fails() {
        let mut eager = EContext::new(Vec::new()).unwrap();
        let mut regular = EContext::new(Vec::new()).unwrap();
        for ch in "1+2*3".chars() {
            eager.feed(ch).unwrap();
            regular.feed(ch).unwrap();
        }
        assert!(eager.checkpoint_count() > 0);
        let mut failed = eager.clone();
        assert!(failed.feed('4').is_err());
        assert!(failed.is_invalid());
        assert_eq!(failed.checkpoint_count(), 0);
        failed.debug_check().unwrap();
        assert!(
            eager
                .accept_all()
                .unwrap()
                .map(Result::unwrap)
                .eq(regular.accept_all().unwrap().map(Result::unwrap))
        );
    }

    #[test]
    fn discard_branch_visits_only_valid_results() {
        let input = "1+2*3+4";

        let mut all = EContext::new(Vec::new()).unwrap();
        for ch in input.chars() {
            all.feed(ch).unwrap();
        }
        let all_results: BTreeSet<(String, Vec<&'static str>)> =
            all.accept_all().unwrap().map(Result::unwrap).collect();
        assert_eq!(all_results.len(), 5);

        let mut dfs = EDfsContext::new(Vec::new()).unwrap();
        for ch in input.chars() {
            dfs.feed(ch).unwrap();
            dfs.debug_check().unwrap();
        }

        let mut dfs_results: BTreeSet<(String, Vec<&'static str>)> = BTreeSet::new();
        while !dfs.is_invalid() {
            let mut fork = dfs.clone();
            dfs_results.insert(fork.accept().unwrap());
            assert!(dfs.discard_branch().unwrap().is_some());
            dfs.debug_check().unwrap();
        }
        assert!(dfs.discard_branch().unwrap().is_none());
        assert!(dfs.is_invalid());
        #[cfg(not(debug_assertions))]
        assert!(
            dfs.feed('+')
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );
        #[cfg(not(debug_assertions))]
        assert!(
            dfs.accept()
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );
        for res in &dfs_results {
            assert!(all_results.contains(res), "unexpected DFS result: {res:?}");
        }

        let mut single = EDfsContext::new(Vec::new()).unwrap();
        for ch in input.chars() {
            single.feed(ch).unwrap();
        }
        assert!(all_results.contains(&single.accept().unwrap()));
        assert!(single.is_invalid());
        assert!(single.discard_branch().unwrap().is_none());
    }
}

mod delayed_and_nested_backtracking {
    use super::*;

    lr1! {
        %optimize none;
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
            %optimize none;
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
            let mut dfs = SDfsContext::new(Vec::new()).unwrap();
            for ch in ['a', 'b', 'c', tail] {
                dfs.feed(ch).unwrap();
                dfs.debug_check().unwrap();
            }
            let (val, ud) = dfs.accept().unwrap();
            assert_eq!(val, expected_val);
            assert_eq!(ud, vec![expected_tag]);
        }

        let mut walk = SDfsContext::new(Vec::new()).unwrap();
        for ch in ['a', 'b', 'c'] {
            walk.feed(ch).unwrap();
        }
        let mut seen = Vec::new();
        while !walk.is_invalid() {
            seen.push(walk.discard_branch().unwrap().unwrap());
            walk.debug_check().unwrap();
        }
        seen.sort();
        assert_eq!(seen, [vec!["reduce_A"], vec!["reduce_B"], vec!["reduce_C"]]);

        for (end, expected_val, expected_ud) in [
            ('1', "P1_Q1", vec!["P1", "Q1"]),
            ('2', "P1_Q2", vec!["P1", "Q2"]),
            ('3', "P2_Q1", vec!["P2", "Q1"]),
            ('4', "P2_Q2", vec!["P2", "Q2"]),
        ] {
            let mut dfs = nested_four_way::SDfsContext::new(Vec::new()).unwrap();
            for ch in ['a', 'b', 'c', 'd', end] {
                dfs.feed(ch).unwrap();
                dfs.debug_check().unwrap();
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
        %left tok_p;
        %optimize none;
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
        })
        .unwrap();
        for _ in 0..8 {
            dfs.feed(tok('d', &term_clones)).unwrap();
            assert_eq!(dfs.checkpoint_count(), 0);
            dfs.debug_check().unwrap();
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
        })
        .unwrap();
        for ch in ['x', '+', 'x', '+', 'x'] {
            assoc.feed(tok(ch, &term_clones)).unwrap();
            assert_eq!(assoc.checkpoint_count(), 0);
            assoc.debug_check().unwrap();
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
        })
        .unwrap();

        dfs.feed(tok('a', &term_clones)).unwrap();
        assert_eq!(dfs.checkpoint_count(), 0);
        dfs.feed(tok('b', &term_clones)).unwrap();
        assert_eq!(dfs.checkpoint_count(), 1);
        assert_eq!(ud_clones.get(), 1);
        dfs.debug_check().unwrap();

        let ud_before = ud_clones.get();
        #[cfg(not(feature = "tree"))]
        let term_before = term_clones.get();
        let value_before = value_clones.get();

        dfs.feed(tok('y', &term_clones)).unwrap();
        dfs.debug_check().unwrap();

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
    fn static_precedence_has_one_result() {
        for input in ["1+2*3+4", "2*3+4*5", "1+2+3*4*5+6"] {
            let mut dfs = EContext::new(Vec::new()).unwrap();
            for ch in input.chars() {
                dfs.feed(ch).unwrap();
                dfs.debug_check().unwrap();
            }
            let results: Vec<_> = dfs
                .clone()
                .accept_all()
                .unwrap()
                .map(Result::unwrap)
                .collect();
            assert_eq!(results.len(), 1);
            assert_eq!(dfs.accept().unwrap(), results[0]);
        }
    }
}

mod error_and_recovery {
    use super::*;

    mod fork_noaction_restore {
        use super::*;

        lr1! {
            %optimize none;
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
            %optimize none;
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
            %allow reduce_reduce_conflict('b');
            %optimize none;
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
            %optimize none;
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
            %optimize none;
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
            %optimize none;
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
    fn no_action_and_reduce_error_branch_diagnostics() {
        // Fork + NoAction reports all branches on feed() and accept()
        let mut dfs = fork_noaction_restore::SDfsContext::new("init").unwrap();
        for ch in ['a', 'b'] {
            dfs.feed(ch).unwrap();
            dfs.debug_check().unwrap();
        }
        assert_eq!(dfs.checkpoint_count(), 1);
        let dfs_err = dfs.clone().feed('+').unwrap_err().into_syntax().unwrap();
        dfs.debug_check().unwrap();
        let mut dfs_uds: Vec<_> = dfs_err
            .branch_errors
            .iter()
            .map(|e| *e.userdata())
            .collect();
        dfs_uds.sort();
        assert_eq!(dfs_uds, vec!["A", "B"]);
        dfs.feed(';').unwrap();
        assert_eq!(dfs.accept().unwrap(), ("B_ok", "B"));

        let mut eof_dfs = fork_noaction_restore::SDfsContext::new("init").unwrap();
        eof_dfs.feed('a').unwrap();
        eof_dfs.feed('b').unwrap();
        let err = eof_dfs
            .clone()
            .accept_all()
            .err()
            .unwrap()
            .into_syntax()
            .unwrap();
        assert!(!err.is_invalid_context());
        assert_eq!(err.branch_errors.len(), 2);
        eof_dfs.feed(';').unwrap();
        assert_eq!(eof_dfs.accept().unwrap(), ("B_ok", "B"));

        // Mixed ReduceAction + NoAction reports both failures
        let mut m_dfs = mixed_reduce_and_noaction::SDfsContext::new("init").unwrap();
        for ch in ['a', 'b'] {
            m_dfs.feed(ch).unwrap();
        }
        let err = m_dfs.clone().feed('x').unwrap_err().into_syntax().unwrap();
        assert_eq!(err.branch_errors.len(), 2);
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
        m_dfs.feed('y').unwrap();
        assert_eq!(m_dfs.accept().unwrap(), ("B_ok", "B"));

        // All ReduceAction errors consume context
        let mut a_dfs = all_reduce_errors::SDfsContext::new("init").unwrap();
        for ch in ['a', 'b'] {
            a_dfs.feed(ch).unwrap();
        }
        assert_eq!(
            a_dfs
                .feed('x')
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .branch_errors
                .len(),
            2
        );
        assert!(a_dfs.is_invalid());
        #[cfg(not(debug_assertions))]
        assert!(
            a_dfs
                .feed('x')
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );
    }

    #[test]
    fn lazy_panic_recovery_semantic_no_panic_and_shift_fallback() {
        let mut p_dfs = multi_candidate_panic::SDfsContext::new(Vec::new()).unwrap();
        for (ch, loc) in [
            ('a', 0..1),
            ('b', 1..2),
            ('!', 2..3),
            (';', 3..4),
            ('y', 4..5),
        ] {
            p_dfs.feed_location(ch, loc).unwrap();
            p_dfs.debug_check().unwrap();
        }
        let res = p_dfs.accept().unwrap();
        assert_eq!(res, ("B", vec!["B", "B_recovered"]));

        let mut s_dfs = semantic_no_panic::SDfsContext::with_default_userdata().unwrap();
        s_dfs.feed('a').unwrap();
        let dfs_err = s_dfs.feed('x').unwrap_err().into_syntax().unwrap();
        assert!(
            dfs_err
                .branch_errors
                .iter()
                .any(|e| e.reduce_action_error() == Some(&"semantic_err"))
        );
        assert!(s_dfs.is_invalid());

        let mut sh_dfs = rejected_reductions::SDfsContext::new(Vec::new()).unwrap();
        for ch in ['a', 'b', 'z'] {
            sh_dfs.feed(ch).unwrap();
            sh_dfs.debug_check().unwrap();
        }
        assert_eq!(sh_dfs.accept().unwrap(), ("SHIFT", vec![]));
    }
}

mod queries_trees_and_starts {
    use super::*;

    lr1! {
        %optimize none;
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
            %optimize none;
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
            %tokentype char;
            %start First;
            %start Second;

            First(&'static str): 'a' { "first" };
            Second(&'static str): 'b' { "second" };
        }
    }

    #[test]
    fn cfg_queries_cover_unvisited_checkpoints_without_side_effects() {
        let mut dfs = SDfsContext::new(0).unwrap();
        for ch in ['a', 'b'] {
            dfs.feed(ch).unwrap();
        }
        let ud_before = *dfs.userdata();
        assert!(dfs.can_feed(&'x').unwrap());
        assert!(dfs.can_feed(&'y').unwrap());
        assert!(!dfs.can_feed(&'z').unwrap());
        assert!(dfs.can_accept().unwrap());
        assert_eq!(*dfs.userdata(), ud_before);

        #[cfg(feature = "tree")]
        {
            let before = format!("{:?}", dfs.to_tree_list().unwrap());
            assert!(!before.is_empty());
            let mut fork = dfs.clone();
            fork.feed('y').unwrap();
            let after = format!("{:?}", fork.to_tree_list().unwrap());
            assert!(after.contains("B"), "expected B in tree list: {after}");
        }

        let _ = dfs.accept().unwrap();
        assert!(!dfs.can_feed(&'x').unwrap());
        assert!(!dfs.can_accept().unwrap());
        assert!(!dfs.can_panic().unwrap());
        assert!(dfs.expected_token().unwrap().0.is_empty());

        let mut p_dfs = panic_query::SDfsContext::with_default_userdata().unwrap();
        for ch in ['a', 'b'] {
            p_dfs.feed(ch).unwrap();
        }
        assert!(p_dfs.can_panic().unwrap());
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
            multi_start::FirstContext::with_default_userdata().unwrap();
        let mut c1_clone = c1.clone();
        c1.feed('a').unwrap();
        assert!(format!("{c1:?}").contains("DfsContext"));
        assert_eq!(c1.accept().unwrap().0, "first");
        assert!(format!("{c1:?}").contains("consumed"));
        c1_clone.feed('a').unwrap();
        assert_eq!(c1_clone.accept().unwrap().0, "first");

        let mut c2 = multi_start::SecondContext::with_default_userdata().unwrap();
        c2.feed('b').unwrap();
        assert_eq!(c2.accept().unwrap().0, "second");
    }
}

mod greedy_and_lazy_quantifiers {
    use super::*;

    mod star_plus_opt_sep {
        use super::*;

        lr1! {
            %allow shift_reduce_conflict('*');
            %allow shift_reduce_conflict('a');
            %allow shift_reduce_conflict(',');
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

    mod lazy_patterns {
        use super::*;

        lr1! {
            %tokentype char;
            %start Patterns;

            Patterns((Vec<char, $allocator>, Vec<char, $allocator>, Option<char>, Vec<char, $allocator>, Option<Vec<char, $allocator>>))
                : a='a'*? ';' b='b'+? ';' c='c'?? ';' d=$sep('d', ',', +?) ';' e=('e'+)? {
                    (a, b, c, d, e)
                };
        }
    }

    mod per_terminal_and_shared_inner {
        use super::*;

        lr1! {
            %allow shift_reduce_conflict('a');
            %allow shift_reduce_conflict('b');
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
            %allow shift_reduce_conflict('a');
            %optimize none;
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
            %tokentype char;
            %start S;

            %allow shift_reduce_conflict('a');
            S(usize): xs='a'+? tail='a'+ { xs.len() + tail.len() };
        }
    }

    fn feed_all<C>(ctx: &mut C, input: &str, mut f: impl FnMut(&mut C, char)) {
        for ch in input.chars() {
            f(ctx, ch);
        }
    }

    #[test]
    fn greedy_vs_lazy_quantifiers_have_the_same_alternatives() {
        use star_plus_opt_sep::*;

        let comment = "/* a * b */ c /* d */";
        let mut l_dfs = LazyCommentContext::with_default_userdata().unwrap();
        let mut g_dfs = GreedyCommentContext::with_default_userdata().unwrap();
        for ch in comment.chars() {
            l_dfs.feed(ch).unwrap();
            g_dfs.feed(ch).unwrap();
        }
        assert_eq!(
            l_dfs.clone().accept().unwrap().0,
            (" a * b ".into(), " c /* d */".into())
        );
        assert_eq!(
            g_dfs.clone().accept().unwrap().0,
            (" a * b */ c /* d ".into(), "".into())
        );
        let mut l_all: Vec<_> = l_dfs
            .accept_all()
            .unwrap()
            .map(Result::unwrap)
            .map(|(v, _)| v)
            .collect();
        let mut g_all: Vec<_> = g_dfs
            .accept_all()
            .unwrap()
            .map(Result::unwrap)
            .map(|(v, _)| v)
            .collect();
        l_all.sort();
        g_all.sort();
        assert_eq!(l_all, g_all);
        assert_eq!(l_all.len(), 2);

        let mut le = LazyCommentEndDfsContext::with_default_userdata().unwrap();
        let mut ge = GreedyCommentEndDfsContext::with_default_userdata().unwrap();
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

        let mut ls = LazySplitDfsContext::with_default_userdata().unwrap();
        let mut gs = GreedySplitDfsContext::with_default_userdata().unwrap();
        let mut lv = LazyValuelessDfsContext::with_default_userdata().unwrap();
        let mut gv = GreedyValuelessDfsContext::with_default_userdata().unwrap();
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

        let mut lo = LazyOptDfsContext::with_default_userdata().unwrap();
        let mut go = GreedyOptDfsContext::with_default_userdata().unwrap();
        for ch in "aa".chars() {
            lo.feed(ch).unwrap();
            go.feed(ch).unwrap();
        }
        assert_eq!(lo.accept().unwrap().0, (None, 2));
        assert_eq!(go.accept().unwrap().0, (Some('a'), 1));

        let mut obt = LazyOptBacktrackDfsContext::with_default_userdata().unwrap();
        feed_all(&mut obt, "ab", |c, ch| c.feed(ch).unwrap());
        assert_eq!(obt.accept().unwrap().0, Some('a'));

        let mut lsep = LazySepDfsContext::with_default_userdata().unwrap();
        let mut gsep = GreedySepDfsContext::with_default_userdata().unwrap();
        feed_all(&mut lsep, "a,a,a,a", |c, ch| c.feed(ch).unwrap());
        feed_all(&mut gsep, "a,a,a,a", |c, ch| c.feed(ch).unwrap());
        assert_eq!(lsep.accept().unwrap().0, (1, 3));
        assert_eq!(gsep.accept().unwrap().0, (3, 1));

        let mut lss = LazySepStarDfsContext::with_default_userdata().unwrap();
        let mut gss = GreedySepStarDfsContext::with_default_userdata().unwrap();
        feed_all(&mut lss, "a,a", |c, ch| c.feed(ch).unwrap());
        feed_all(&mut gss, "a,a", |c, ch| c.feed(ch).unwrap());
        assert_eq!(lss.accept().unwrap().0, (0, 2));
        assert_eq!(gss.accept().unwrap().0, (2, 0));

        let mut patterns = lazy_patterns::PatternsContext::with_default_userdata().unwrap();
        feed_all(&mut patterns, "aa;bb;c;d,d;ee", |c, ch| c.feed(ch).unwrap());
        assert_eq!(
            patterns.accept().unwrap().0,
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

        let mut m1 = MixedStateDfsContext::with_default_userdata().unwrap();
        feed_all(&mut m1, "aaaa", |c, ch| c.feed(ch).unwrap());
        assert_eq!(m1.accept().unwrap().0, ("greedy", 3, 0));

        let mut m2 = MixedStateDfsContext::with_default_userdata().unwrap();
        feed_all(&mut m2, "aaba", |c, ch| c.feed(ch).unwrap());
        assert_eq!(m2.accept().unwrap().0, ("lazy", 2, 1));

        let mut s1 = SharedInnerDfsContext::with_default_userdata().unwrap();
        feed_all(&mut s1, "aaax", |c, ch| c.feed(ch).unwrap());
        assert_eq!(s1.accept().unwrap().0, 3);

        let mut s2 = SharedInnerDfsContext::with_default_userdata().unwrap();
        feed_all(&mut s2, "aaaay", |c, ch| c.feed(ch).unwrap());
        assert_eq!(s2.accept().unwrap().0, 3);

        let mut e1 = ExclLazyDfsContext::with_default_userdata().unwrap();
        feed_all(&mut e1, "aaa", |c, ch| c.feed(ch).unwrap());
        assert_eq!(e1.accept().unwrap().0, 3);

        // ShiftFirst + ReduceError backtrack + queries + discard_branch
        let mut dfs = shift_first_backtrack_and_panic::SDfsContext::new(Vec::new()).unwrap();
        for ch in "aaaa".chars() {
            dfs.feed(ch).unwrap();
            dfs.debug_check().unwrap();
        }
        assert_eq!(dfs.clone().accept().unwrap(), ((2, 2), vec!["ok"]));
        dfs.discard_branch().unwrap().unwrap();
        assert_eq!(dfs.clone().accept().unwrap().0, (2, 2));
        dfs.discard_branch().unwrap().unwrap();
        assert_eq!(dfs.clone().accept().unwrap().0, (1, 3));
        dfs.discard_branch().unwrap().unwrap();
        assert!(dfs.is_invalid());

        // ShiftFirst + panic recovery
        let mut p_dfs =
            shift_first_backtrack_and_panic::panic_grammar::SDfsContext::with_default_userdata()
                .unwrap();
        for ch in ['a', 'a', 'a'] {
            p_dfs.feed(ch).unwrap();
            assert!(p_dfs.can_panic().unwrap());
        }
        for ch in ['x', ';'] {
            p_dfs.feed(ch).unwrap();
        }
        let res = p_dfs.clone().accept().unwrap().0;
        let all: Vec<_> = p_dfs
            .accept_all()
            .unwrap()
            .map(Result::unwrap)
            .map(|(v, _)| v)
            .collect();
        assert!(all.contains(&res));
        assert_eq!(res, 3);

        #[cfg(feature = "tree")]
        {
            let mut tree_ctx = tree_plus_wrapper::SDfsContext::with_default_userdata().unwrap();
            feed_all(&mut tree_ctx, "aaa", |c, ch| c.feed(ch).unwrap());
            let rendered = format!("{}", tree_ctx.to_tree_list().unwrap());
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
        %optimize none;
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
        let mut dfs = SDfsContext::new(Vec::new()).unwrap();
        dfs.feed_location('a', 0..1).unwrap();
        let before: Vec<_> = dfs.state_stack().collect();
        assert!(dfs.clone().feed_location('x', 1..2).is_err());
        assert_eq!(dfs.state_stack().collect::<Vec<_>>(), before);
        assert!(dfs.userdata().is_empty());

        dfs.feed_location('b', 1..2).unwrap();
        dfs.debug_check().unwrap();
        assert_eq!(dfs.checkpoint_count(), 1);
        let (last, expected) = match dfs.userdata().as_slice() {
            ["atom", "prefix", "left"] => ('y', "right"),
            ["atom", "prefix", "right"] => ('x', "left"),
            other => panic!("unexpected reductions: {other:?}"),
        };
        dfs.feed_location(last, 2..3).unwrap();
        dfs.debug_check().unwrap();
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
        %optimize none;
        %tokentype char;
        %userdata Vec<&'static str>;
        %start S;

        S(usize): 'a' Group 'd' { Group };
        Group(usize): Pair Empty { data.push("group"); Pair + 1 };
        Pair(usize): 'b' 'c' { data.push("pair"); 2 };
        Empty(()): "" { data.push("empty"); };
    }

    const _: () = assert!(!<Parser as rusty_lr::parser::Parser>::HAS_CONFLICTS);

    #[test]
    fn linear_plan_preserves_empty_reductions_and_probe_order() {
        let mut dfs = SDfsContext::new(Vec::new()).unwrap();
        for ch in "abc".chars() {
            dfs.feed(ch).unwrap();
        }
        let stack = dfs.state_stack().collect::<Vec<_>>();
        let err = dfs.clone().feed('a').unwrap_err().into_syntax().unwrap();
        assert_eq!(err.branch_errors.len(), 1);
        assert!(err.branch_errors[0].reduce_action_error().is_none());
        assert_eq!(dfs.state_stack().collect::<Vec<_>>(), stack);
        assert!(dfs.clone().accept().is_err());
        assert_eq!(dfs.state_stack().collect::<Vec<_>>(), stack);
        assert_eq!(dfs.checkpoint_count(), 0);
        assert!(dfs.userdata().is_empty());
        dfs.feed('d').unwrap();
        dfs.debug_check().unwrap();
        assert_eq!(dfs.checkpoint_count(), 0);
        assert_eq!(dfs.userdata().as_slice(), ["pair", "empty", "group"]);
        let mut cloned = dfs.clone();
        let expected = (3, vec!["pair", "empty", "group"]);
        assert_eq!(dfs.accept().unwrap(), expected);
        assert_eq!(cloned.accept().unwrap(), expected);
    }
}

mod forced_lalr_reductions {
    use super::*;
    use rusty_lr::parser::Parser as ParserTrait;
    use rusty_lr::parser::table::ParserTables;
    use rusty_lr::parser::terminalclass::TerminalClass;

    lr1! {
        %lalr;
        %optimize balanced;
        %tokentype char;
        %userdata Vec<&'static str>;
        %start S;

        S(char): 'a' Group 'x' { 'x' } | 'b' Group 'y' { 'y' };
        Group(()): Item Empty { data.push("group"); };
        Item(()): 'c' { data.push("item"); };
        Empty(()): "" { data.push("empty"); };
    }

    const _: () = assert!(!<Parser as rusty_lr::parser::Parser>::HAS_CONFLICTS);

    #[test]
    fn defaults_respect_missing_cells_and_report_the_index() {
        let mut ctx = SContext::new(Vec::new()).unwrap();
        ctx.feed_many("ac".chars()).unwrap();
        ctx.feed_many([]).unwrap();
        let class = <Parser as ParserTrait>::TermClass::from_term;
        let state = ctx.state();
        let tables = Parser::get_tables();
        for ch in ['x', 'y'] {
            let rule = Parser::default_reduction(state, class(&ch)).unwrap();
            assert_eq!(rule, *tables.reduce(state, class(&ch)).unwrap() as usize);
        }
        assert!(Parser::default_reduction(state, class(&'a')).is_none());
        let mut suffix = "ax".chars();
        let error = ctx
            .feed_many(&mut suffix)
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(error.branch_errors[0].state(), state);
        assert!(error.branch_errors[0].userdata().is_empty());
        assert_eq!(error.input_index, 2);
        assert!(ctx.is_invalid());
        ctx.debug_check().unwrap();
    }

    #[test]
    fn batch_continues_a_prefix_and_checks_eof() {
        let mut ctx = SContext::new(Vec::new()).unwrap();
        ctx.feed('a').unwrap();
        assert_eq!(
            ctx.parse("cx".chars()).unwrap(),
            ('x', vec!["item", "empty", "group"])
        );
        assert!(
            SContext::new(Vec::new())
                .unwrap()
                .parse("ac".chars())
                .is_err()
        );
    }

    #[test]
    fn eager_syntax_failure_keeps_committed_actions_in_the_error() {
        let mut dfs = SContext::new(Vec::new()).unwrap();
        dfs.feed('a').unwrap();
        dfs.feed('c').unwrap();
        assert!(!dfs.can_feed(&'y').unwrap());
        assert!(dfs.userdata().is_empty());

        let err = dfs.feed('y').unwrap_err().into_syntax().unwrap();
        assert!(!err.is_invalid_context());
        assert_eq!(err.branch_errors.len(), 1);
        assert!(err.branch_errors[0].reduce_action_error().is_none());
        assert_eq!(err.branch_errors[0].userdata(), &["item", "empty", "group"]);
        assert!(dfs.is_invalid());
        #[cfg(not(debug_assertions))]
        assert!(
            dfs.feed('x')
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );
        dfs.debug_check().unwrap();
    }

    #[test]
    fn can_feed_checks_the_full_lalr_chain_without_running_actions() {
        for (prefix, valid, invalid) in [('a', 'x', 'y'), ('b', 'y', 'x')] {
            let mut dfs = SDfsContext::new(Vec::new()).unwrap();
            dfs.feed(prefix).unwrap();
            dfs.feed('c').unwrap();
            let stack = dfs.state_stack().collect::<Vec<_>>();

            // The merged LALR state permits either lookahead on Item. Only
            // the goto after Group reveals which terminal can actually shift.
            let class = <Parser as ParserTrait>::TermClass::from_term(&invalid);
            assert!(Parser::get_tables().reduce(dfs.state(), class).is_some());
            assert!(!dfs.can_feed(&invalid).unwrap());
            assert!(dfs.userdata().is_empty());
            assert_eq!(dfs.state_stack().collect::<Vec<_>>(), stack);
            dfs.debug_check().unwrap();

            dfs.feed(valid).unwrap();
            dfs.debug_check().unwrap();
            assert_eq!(
                dfs.accept().unwrap(),
                (valid, vec!["item", "empty", "group"])
            );
        }
    }
}

mod reduce_then_shift {
    use super::*;

    lr1! {
        %optimize none;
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

    const _: () = assert!(!<Parser as rusty_lr::parser::Parser>::HAS_CONFLICTS);

    #[test]
    fn single_reduction_before_shift_reports_semantic_failure_once() {
        let mut dfs = SDfsContext::new(0).unwrap();
        dfs.feed('a').unwrap();
        let err = dfs.feed(';').unwrap_err().into_syntax().unwrap();
        assert_eq!(err.branch_errors.len(), 1);
        assert_eq!(
            err.branch_errors[0].reduce_action_error(),
            Some(&"rejected")
        );
        assert_eq!(*err.branch_errors[0].userdata(), 1);
        assert!(dfs.is_invalid());
        assert_eq!(dfs.checkpoint_count(), 0);
        #[cfg(not(debug_assertions))]
        assert!(
            dfs.feed(';')
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );

        let mut accepted = SDfsContext::new(1).unwrap();
        accepted.feed('a').unwrap();
        accepted.feed(';').unwrap();
        accepted.debug_check().unwrap();
        assert_eq!(accepted.accept().unwrap(), (2, 2));
    }
}

mod planned_error_shift {
    use super::*;

    lr1! {
        %optimize none;
        %tokentype char;
        %userdata usize;
        %start S;
        S(usize): Prefix error ';' { Prefix };
        Prefix(usize): 'a' { *data += 1; *data };
    }

    const _: () = assert!(!<Parser as rusty_lr::parser::Parser>::HAS_CONFLICTS);

    #[test]
    fn missing_prefix_leaves_no_recovery_target() {
        let mut dfs = SContext::new(7).unwrap();
        assert!(!dfs.can_panic().unwrap());
        let err = dfs.feed('x').unwrap_err().into_syntax().unwrap();
        assert_eq!(err.branch_errors.len(), 1);
        assert_eq!(*err.branch_errors[0].userdata(), 7);
        assert!(err.branch_errors[0].reduce_action_error().is_none());
        assert!(dfs.is_invalid());
        assert_eq!(dfs.checkpoint_count(), 0);
        #[cfg(not(debug_assertions))]
        assert!(
            dfs.accept()
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .is_invalid_context()
        );
    }

    #[test]
    fn recovery_commits_the_prefix_action_once() {
        let mut dfs = SDfsContext::new(0).unwrap();
        for token in "axx;".chars() {
            dfs.feed(token).unwrap();
            assert_eq!(dfs.checkpoint_count(), 0);
            dfs.debug_check().unwrap();
        }
        let mut discarded = dfs.clone();
        assert_eq!(discarded.discard_branch().unwrap(), Some(1));
        assert_eq!(discarded.discard_branch().unwrap(), None);
        assert!(discarded.is_invalid());
        assert_eq!(dfs.accept().unwrap(), (1, 1));
    }
}

#[deny(deprecated)]
mod conflict_diagnostics {
    rusty_lr::lr1_with_diagnostics! {
        %tokentype char;
        %userdata ();
        %start S;
        %allow reduce_reduce_conflict(',');
        S(bool): A ',' ';' { true } | B ',' '.' { false };
        A: 'x' 'y';
        B: 'x' 'y';
    }

    #[test]
    fn suppressed_diagnostic_preserves_both_branches() {
        for (input, expected) in [("xy,;", true), ("xy,.", false)] {
            let mut context = SContext::new(()).unwrap();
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
        %tokentype char;
        %start E;
        %allow shift_reduce_conflict('+');
        E: E '+' E | 'n';
    }
}

mod independent_shift {
    use super::*;
    lr1! {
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
            let mut dfs = SContext::new(reject).unwrap();
            for ch in "qab".chars() {
                dfs.feed(ch).unwrap();
            }
            assert_eq!(dfs.checkpoint_count(), usize::from(!reject));
            assert!(dfs.can_feed(&'y').unwrap());
            dfs.feed('y').unwrap();
            assert_eq!(dfs.accept().unwrap(), ('y', reject));
        }
    }
}

#[cfg(debug_assertions)]
#[test]
#[should_panic(expected = "invalid parser context")]
fn feeding_after_failure_is_a_programming_error() {
    rusty_lr::lr1! {
        %tokentype char;
        %start Root;
        Root: 'a';
    }
    let mut ctx = RootContext::with_default_userdata().unwrap();
    assert!(ctx.feed('x').is_err());
    let _ = ctx.feed('a');
}

mod located_batches {
    rusty_lr::lr1! {
        %tokentype char;
        %location std::ops::Range<usize>;
        %userdata usize;
        %start Root;
        Root: 'a' 'b';
    }
    #[test]
    fn reset_and_explicit_eof() {
        let mut ctx = RootContext::with_stack_capacity(1, 20).unwrap();
        ctx.feed_location('a', 1..2).unwrap();
        let err = ctx
            .parse_with_locations([('x', 5..6)])
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!((err.input_index, err.location), (1, 5..6));
        assert!(ctx.is_invalid());
        ctx.reset(2).unwrap();
        ctx.feed_many_with_locations([('a', 3..4)]).unwrap();
        let err = ctx
            .accept_location(9..9)
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!((err.input_index, err.location), (1, 9..9));
        ctx.reset(3).unwrap();
        let err = ctx
            .accept_all_location(6..6)
            .err()
            .unwrap()
            .into_syntax()
            .unwrap();
        assert_eq!((err.input_index, err.location), (0, 6..6));
        ctx.reset(4).unwrap();
        ctx.feed_location('a', 0..1).unwrap();
        ctx.reset(5).unwrap();
        assert_eq!(
            ctx.parse_with_locations([('a', 0..1), ('b', 2..3)])
                .unwrap()
                .1,
            5
        );
    }
}

mod deterministic_recovery {
    use super::*;

    lr1! {
        %tokentype char;
        %start S;
        %userdata Vec<char>;
        %error &'static str;

        S(usize): '!' rows=Row+ { rows.len() };
        Row(u8): Item ';' {data.push(';'); 1} | error ';' {data.push('?'); 0};
        Item(()): 'a' 'b' c=['c' 'd'] {
            data.push(c);
            if c == 'd' {return Err("rejected");}
        };
    }

    const _: () = assert!(<Parser as rusty_lr::parser::Parser>::DIRECT.is_some());

    #[test]
    fn batches_recover_at_the_same_prefix_as_regular_feeds() {
        for input in [
            "!abc;axxx;abc;",
            "!;abc;",
            "!abxxxx;;",
            "!abc;x;x;",
            "!abc;ab;",
        ] {
            let mut eager = SContext::new(vec![]).unwrap();
            let mut planned = SContext::new(vec![]).unwrap();
            for ch in input.chars() {
                planned.feed(ch).unwrap();
                eager.feed(ch).unwrap();
                eager.debug_check().unwrap();
                assert!(planned.state_stack().eq(eager.state_stack()));
                assert_eq!(planned.userdata(), eager.userdata());
            }
            let expected = planned.accept().unwrap();
            assert_eq!(eager.accept().unwrap(), expected);
            assert_eq!(
                SContext::new(vec![]).unwrap().parse(input.chars()).unwrap(),
                expected
            );
        }
    }

    #[test]
    fn action_errors_do_not_enter_recovery_and_missing_prefix_consumes_eager_context() {
        for input in ["!abd;", "x"] {
            let mut eager = SContext::new(vec![]).unwrap();
            let mut planned = SContext::new(vec![]).unwrap();
            let actual = eager
                .feed_many(input.chars())
                .unwrap_err()
                .into_syntax()
                .unwrap();
            let expected = input
                .chars()
                .try_for_each(|ch| planned.feed(ch))
                .unwrap_err()
                .into_syntax()
                .unwrap();
            assert!(eager.is_invalid());
            let a = &actual.branch_errors[0];
            let b = &expected.branch_errors[0];
            assert_eq!(a.state(), b.state());
            assert_eq!(a.userdata(), b.userdata());
            assert_eq!(a.reduce_action_error(), b.reduce_action_error());
            assert_eq!(a.reduce_action_error().is_some(), input.starts_with('!'));
        }
    }
}

mod deep_eof_reductions {
    use super::*;

    lr1! {
        %tokentype u8;
        %start Start;
        %userdata Vec<u8>;
        %error &'static str;

        Start(usize): b'!' x=Chain {x} | b'?' x=Chain b';' {x};
        Chain(usize): d=[b'a'-b'z'] tail=Chain {
            data.push(d);
            if d == b'x' {return Err("rejected");}
            tail + 1
        } | d=[b'a'-b'z'] {data.push(d); 1};
    }

    #[test]
    fn runs_preserve_action_order_and_invalid_eof_terminates() {
        for len in [28, 30, 31, 32, 33, 500, 2000] {
            let input = b"abc".iter().copied().cycle().take(len).collect::<Vec<_>>();
            let expected = (len, input.iter().copied().rev().collect::<Vec<_>>());
            let mut ctx = StartContext::new(vec![]).unwrap();
            ctx.feed(b'!').unwrap();
            ctx.feed_many(input.iter().copied()).unwrap();
            assert_eq!(ctx.clone().accept().unwrap(), expected);
            assert_eq!(
                ctx.accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .collect::<Vec<_>>(),
                [expected.clone()]
            );
            let mut unfinished = StartContext::new(vec![]).unwrap();
            unfinished.feed(b'?').unwrap();
            unfinished.feed_many(input).unwrap();
            assert!(unfinished.clone().accept().is_err());
            assert!(unfinished.userdata().is_empty());
            unfinished.feed(b';').unwrap();
            assert_eq!(unfinished.accept().unwrap(), expected);
        }
    }

    #[test]
    fn rejecting_a_run_reports_the_state_under_the_rejected_rhs() {
        let mut ctx = StartContext::new(vec![]).unwrap();
        ctx.feed_many(*b"!aaaa").unwrap();
        let base = ctx.state();
        ctx.feed(b'x').unwrap();
        ctx.feed_many([b'b'; 64]).unwrap();
        let error = ctx.accept().unwrap_err().into_syntax().unwrap();
        assert!(ctx.is_invalid());
        let branch = &error.branch_errors[0];
        assert_eq!(branch.reduce_action_error(), Some(&"rejected"));
        assert_eq!(branch.state(), base);
        assert_eq!(branch.userdata().len(), 65);
        assert_eq!(branch.userdata().last(), Some(&b'x'));
    }
}

mod pruned_batch {
    use super::*;

    lr1! {
        %allow reduce_reduce_conflict('b');
        %optimize none;
        %tokentype char;
        %userdata Rc<Cell<usize>>;
        %start S;

        S(char): A 'b' 'c' { 'c' } | B 'b' 'd' { 'd' };
        A(()): 'a' { data.set(data.get() + 1); };
        B(()): 'a' { data.set(data.get() + 1); };
    }

    #[test]
    fn prune_only_when_the_following_token_is_in_this_batch() {
        for input in ["abc", "abd"] {
            for split in 0..=input.len() {
                let calls = Rc::new(Cell::new(0));
                let mut ctx = SContext::new(calls.clone()).unwrap();
                ctx.feed_many(input[..split].chars()).unwrap();
                ctx.debug_check().unwrap();
                if split == 2 {
                    assert_eq!(ctx.checkpoint_count(), 1);
                }
                ctx.feed_many(input[split..].chars()).unwrap();
                ctx.debug_check().unwrap();
                let results = ctx
                    .accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .map(|v| v.0)
                    .collect::<Vec<_>>();
                assert_eq!(results, vec![input.chars().last().unwrap()]);
                assert_eq!(calls.get(), if split == 2 { 2 } else { 1 });
            }
        }
    }

    #[test]
    fn failure_consumes_the_context_and_reads_one_extra_token() {
        let mut ctx = SContext::new(Rc::new(Cell::new(0))).unwrap();
        let mut tokens = "abaaa".chars();
        assert!(ctx.feed_many(&mut tokens).is_err());
        assert_eq!(tokens.as_str(), "a");
        assert!(ctx.is_invalid());
    }
}

mod batch_chain_lookahead {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %allow reduce_reduce_conflict('b');
        %location std::ops::Range<usize>;
        S(char): A "bxyz" { 'x' } | B "buvw" { 'u' };
        A: 'a';
        B: 'a';
    }
    #[test]
    fn chain_offsets_and_locations_match_single_feeds() {
        for input in ["abxyz", "abuvw"] {
            let mut batch = SContext::new(()).unwrap();
            let mut single = SContext::new(()).unwrap();
            for t in input.chars() {
                single.feed(t).unwrap();
            }
            batch
                .feed_many_with_locations(input.chars().enumerate().map(|(i, t)| (t, i..i + 1)))
                .unwrap();
            assert_eq!(batch.accept().unwrap(), single.accept().unwrap());
        }
    }
}

mod nested_batch_choices {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %optimize none;
        %allow reduce_reduce_conflict('b');
        S(u8): X 'b' 'c' { 1 } | Y 'b' 'c' { 2 } | B 'b' 'd' { 3 };
        X: A;
        Y: A;
        A: 'a';
        B: 'a';
    }
    #[test]
    fn retain_nested_choices_and_lazy_replay_across_reset() {
        let mut ctx = SContext::new(()).unwrap();
        ctx.feed_many("abc".chars()).unwrap();
        let results = ctx.accept_all().unwrap().map(Result::unwrap);
        ctx.reset(()).unwrap();
        assert_eq!(ctx.parse("abd".chars()).unwrap().0, 3);
        let mut single = SContext::new(()).unwrap();
        for t in "abc".chars() {
            single.feed(t).unwrap();
        }
        let expected = single
            .accept_all()
            .unwrap()
            .map(Result::unwrap)
            .collect::<Vec<_>>();
        assert_eq!(expected, [(1, ()), (2, ())]);
        assert!(results.eq(expected));
    }
}

mod forced_prefix_and_recovery {
    use super::*;

    lr1! {
        %tokentype char;
        %start Rows;
        %userdata Vec<char>;
        %error char;
        Rows: Row+;
        Row: x=['a' 'b'] ';' {
            data.push(x);
            if x == 'b' {
                return Err(x);
            }
        } | error ';' { data.push('?'); };
    }

    #[test]
    fn reduction_on_error_uses_the_original_token_and_preserves_the_branch() {
        let mut ctx = RowsContext::new(vec![]).unwrap();
        let input = "a;xx;a;";
        for split in 0..=input.len() {
            ctx.reset(vec![]).unwrap();
            ctx.feed_many(&input[..split]).unwrap();
            ctx.debug_check().unwrap();
            let (_, log) = ctx.parse(&input[split..]).unwrap();
            assert_eq!(log, ['a', '?', 'a']);
            ctx.debug_check().unwrap();
        }

        for input in ["a;b;?", "a;b;a", "a;b;"] {
            ctx.reset(vec![]).unwrap();
            let error = ctx.parse(input).unwrap_err().into_syntax().unwrap();
            assert_eq!(error.input_index, 4);
            assert_eq!(error.branch_errors.len(), 1);
            assert_eq!(error.branch_errors[0].userdata(), &['a', 'b']);
            assert_eq!(error.branch_errors[0].reduce_action_error(), Some(&'b'));
            assert!(ctx.is_invalid());
            ctx.debug_check().unwrap();
        }
    }
}

mod repeated_conflicts {
    use super::*;

    lr1! {
        %tokentype char;
        %start S;
        S(usize): xs='a'+ "abc" {xs.len()} | xs='a'*? "axy" {xs.len()+100};
    }

    #[test]
    fn a_split_before_the_next_token_retains_both_reductions() {
        let mut ctx = SContext::new(()).unwrap();
        for (input, expected) in [("aaaaabc", 4), ("aaaaaxy", 104), ("axy", 100)] {
            for split in 0..=input.len() {
                ctx.reset(()).unwrap();
                ctx.feed_many(&input[..split]).unwrap();
                ctx.debug_check().unwrap();
                let all = ctx
                    .parse_all(&input[split..])
                    .unwrap()
                    .map(Result::unwrap)
                    .collect::<Vec<_>>();
                assert_eq!(all, [(expected, ())], "{input} split at {split}");
                ctx.debug_check().unwrap();
            }
        }
    }
}

mod delayed_choice {
    use super::*;

    lr1! {
        %tokentype char;
        %start S;
        %optimize none;
        %userdata Rc<Cell<usize>>;
        %allow reduce_reduce_conflict('b');
        S(char): A "bcdex" { 'x' } | B "bcdey" { 'y' };
        A: 'a' { data.set(data.get() + 1); };
        B: 'a' { data.set(data.get() + 1); };
    }

    #[test]
    fn forced_suffix_rules_out_an_action_before_forking() {
        for input in ["abcdex", "abcdey"] {
            let calls = Rc::new(Cell::new(0));
            let mut ctx = SContext::new(calls.clone()).unwrap();
            ctx.feed_many(input).unwrap();
            ctx.debug_check().unwrap();
            assert_eq!(ctx.checkpoint_count(), 0);
            let all = ctx
                .accept_all()
                .unwrap()
                .map(Result::unwrap)
                .map(|r| r.0)
                .collect::<Vec<_>>();
            assert_eq!(all, [input.chars().last().unwrap()]);
            assert_eq!(calls.get(), 1);
        }
    }

    #[test]
    fn an_incomplete_suffix_keeps_the_checkpoint() {
        let calls = Rc::new(Cell::new(0));
        let mut ctx = SContext::new(calls.clone()).unwrap();
        ctx.feed_many("abcde").unwrap();
        assert_eq!(ctx.checkpoint_count(), 1);
        assert_eq!(calls.get(), 1);
        assert_eq!(ctx.clone().parse("x").unwrap().0, 'x');
        assert_eq!(ctx.parse("y").unwrap().0, 'y');
        ctx.debug_check().unwrap();
    }
}

mod owned_repetition {
    use super::*;

    #[derive(Clone, Debug)]
    pub enum Token {
        Item(String),
        End,
    }

    lr1! {
        %tokentype Token;
        %token item Token::Item(_);
        %token end Token::End;
        %start Row;
        Row(Vec<Token, $allocator>): item+! end! xs=item+ end! { xs };
    }

    #[test]
    fn leaving_a_discarded_loop_keeps_the_first_unmatched_token() {
        use Token::*;
        let tokens = [
            Item("a".into()),
            Item("b".into()),
            Item("c".into()),
            End,
            Item("x".into()),
            Item("y".into()),
            End,
        ];
        for split in 0..=tokens.len() {
            let mut ctx = RowContext::new(()).unwrap();
            ctx.feed_many(tokens[..split].iter().cloned()).unwrap();
            let (row, ()) = ctx.parse(tokens[split..].iter().cloned()).unwrap();
            assert!(matches!(row.as_slice(), [Item(x), Item(y)] if x == "x" && y == "y"));
            ctx.debug_check().unwrap();
        }
    }
}

mod preview_before_merge {
    use super::*;
    fn unexpected() {
        panic!("the suffix rules out this branch")
    }

    lr1! {
        %tokentype char;
        %start S;
        %optimize none;
        %allow reduce_reduce_conflict('b');
        %merge A { lhs + rhs };
        S(usize): A 'b' Tail "de" { A } | Other 'b' Tail "df" { 0 };
        Tail: 'c';
        A(usize): X { 1 } | Y { 2 };
        X: 'a';
        Other: 'a' { unexpected(); };
        Y: 'a';
    }

    #[test]
    fn an_impossible_sibling_does_not_split_a_live_merge() {
        let mut ctx = SContext::new(()).unwrap();
        let all = ctx
            .parse_all("abcde")
            .unwrap()
            .map(Result::unwrap)
            .collect::<Vec<_>>();
        assert_eq!(all, [(3, ())]);
        ctx.debug_check().unwrap();
    }
}

mod consecutive_reductions {
    use super::*;

    lr1! {
        %optimize speed;
        %tokentype char;
        %userdata (u8, Vec<u8>);
        %error u8;
        %start Sequence;

        Sequence: Item ';';
        Item: 'x' Tail {
            data.1.push(2);
            if data.0 == 2 { return Err(2); }
        };
        Tail: {
            data.1.push(1);
            if data.0 == 1 { return Err(1); }
        };
    }

    #[test]
    fn rejection_uses_the_correct_predecessor_and_stops_the_pair() {
        let mut ctx = SequenceContext::new((0, vec![])).unwrap();
        assert_eq!(ctx.parse("x;").unwrap().1.1, [1, 2]);
        let states = [1, 2].map(|reject| {
            ctx.reset((reject, vec![])).unwrap();
            let failure = ctx.parse("x;").unwrap_err().into_syntax().unwrap();
            assert_eq!(failure.input_index, 1);
            let branch = &failure.branch_errors[0];
            assert_eq!(branch.reduce_action_error(), Some(&reject));
            assert_eq!(branch.userdata().1, &([1, 2][..reject as usize]));
            branch.state()
        });
        assert_ne!(states[0], states[1]);
    }
}

mod separated_owned_repetition {
    use super::*;

    #[derive(Clone, Debug)]
    pub enum Token {
        Item(String),
        Comma,
        End,
    }

    lr1! {
        %tokentype Token;
        %token item Token::Item(_);
        %token comma Token::Comma;
        %token end Token::End;
        %start Row;
        Row(Vec<String>): xs=$sep(item, comma, +) end! {
            xs.into_iter().map(|token| {
                let Token::Item(name) = token else { unreachable!() };
                name
            }).collect()
        };
    }

    #[test]
    fn split_a_list_before_or_after_a_separator() {
        use Token::*;
        let mut tokens = vec![Item("0".into())];
        for n in 1..6 {
            tokens.extend([Comma, Item(n.to_string())]);
        }
        tokens.push(End);
        for split in 0..=tokens.len() {
            let mut ctx = RowContext::new(()).unwrap();
            ctx.feed_many(tokens[..split].iter().cloned()).unwrap();
            ctx.debug_check().unwrap();
            let (items, ()) = ctx.parse(tokens[split..].iter().cloned()).unwrap();
            assert_eq!(items, ["0", "1", "2", "3", "4", "5"]);
        }
        tokens.remove(tokens.len() - 2);
        for split in 0..tokens.len() {
            let mut ctx = RowContext::new(()).unwrap();
            ctx.feed_many(tokens[..split].iter().cloned()).unwrap();
            let error = ctx
                .parse(tokens[split..].iter().cloned())
                .unwrap_err()
                .into_syntax()
                .unwrap();
            assert_eq!(error.input_index, tokens.len() - 1);
            assert!(matches!(
                error.term,
                rusty_lr::TerminalSymbol::Terminal(End)
            ));
        }
        tokens.pop();
        let mut ctx = RowContext::new(()).unwrap();
        assert_eq!(
            ctx.parse(tokens.into_iter())
                .unwrap_err()
                .into_syntax()
                .unwrap()
                .input_index,
            10
        );
    }
}

mod replay_after_success {
    use super::*;

    lr1! {
        %tokentype char;
        %optimize none;
        %userdata Rc<Cell<usize>>;
        %error u8;
        %start S;
        %allow reduce_reduce_conflict('b');
        S(u8): A 'b' { data.set(data.get()+1); 1 }
             | B 'b' { data.set(data.get()+1); if data.get() > 0 { return Err(2) } 2 }
             | C 'b' { data.set(data.get()+1); 3 };
        A: 'a';
        B: 'a';
        C: 'a';
    }

    #[test]
    fn a_rejected_eof_alternative_does_not_end_iteration() {
        let visits = Rc::new(Cell::new(0));
        let mut ctx = SContext::new(visits.clone()).unwrap();
        let mut results = ctx.parse_all("ab").unwrap().map(Result::unwrap);
        assert_eq!(results.next().unwrap().0, 1);
        assert_eq!(visits.get(), 1);
        assert_eq!(results.next().unwrap().0, 3);
        assert_eq!(visits.get(), 3);
        assert!(results.next().is_none());
        assert!(results.next().is_none());
        ctx.debug_check().unwrap();
    }
}

mod typed_chain {
    use super::*;

    lr1! {
        %optimize speed;
        %tokentype u8;
        %start Expr;
        %left b'+';
        Expr([u64; 12]): x=b'x' { [(x - b'w') as u64; 12] }
            | b'['! value=b'y' b']'! { [value as u64; 12] }
            | l=Expr b'+'! r=Expr { [l[0] + r[0]; 12] };
    }

    #[test]
    fn incremental_columns_match_batches_at_every_boundary() {
        let input = b"x+[y]+x";
        for split in 0..=input.len() {
            let mut stream = ExprContext::new(()).unwrap();
            for &t in &input[..split] {
                stream.feed(t).unwrap();
                stream.debug_check().unwrap();
            }
            let mut batch = ExprContext::new(()).unwrap();
            batch.feed_many(&input[..split]).unwrap();
            assert_eq!(format!("{stream:?}"), format!("{batch:?}"));
            assert_eq!(stream.can_accept().unwrap(), batch.can_accept().unwrap());
            assert_eq!(
                stream.expected_token().unwrap(),
                batch.expected_token().unwrap()
            );

            let mut copy = stream.clone();
            let expected = ([b'y' as u64 + 2; 12], ());
            for &t in &input[split..] {
                batch.feed(t).unwrap();
            }
            assert_eq!(batch.accept().unwrap(), expected);
            assert_eq!(stream.parse(&input[split..]).unwrap(), expected);
            copy.feed_many_with_locations(input[split..].iter().map(|&t| (t, Default::default())))
                .unwrap();
            assert_eq!(
                copy.accept_all()
                    .unwrap()
                    .map(Result::unwrap)
                    .collect::<Vec<_>>(),
                [expected]
            );
        }
    }

    #[test]
    fn typed_columns_restore_a_partially_consumed_chain() {
        use rusty_lr::parser::semantic_value::{PayloadStack, SemanticValue};
        assert!(Data::TYPED_STACK);
        assert!(<Parser as rusty_lr::parser::Parser>::HAS_CHAINS);
        assert!(Data::payloads(std::alloc::Global).has_runs());
        let mut input = b"x+".repeat(20);
        input.extend_from_slice(b"[y]");
        for split in 40..=43 {
            let mut ctx = ExprContext::new(()).unwrap();
            ctx.feed_many(input[..split].iter().copied()).unwrap();
            ctx.debug_check().unwrap();
            let (sum, ()) = ctx.parse(input[split..].iter().copied()).unwrap();
            assert_eq!(sum, [20 + b'y' as u64; 12]);
        }
        for index in [41, 42] {
            let mut malformed = input.clone();
            malformed[index] = b'x';
            let mut ctx = ExprContext::new(()).unwrap();
            let failure = ctx
                .parse(malformed.into_iter())
                .unwrap_err()
                .into_syntax()
                .unwrap();
            assert_eq!(failure.input_index, index);
        }
    }
}

mod reusable_root {
    use super::*;
    use std::sync::Arc;

    #[derive(Clone, Debug)]
    pub enum Token {
        Value(Arc<usize>),
        End,
    }

    lr1! {
        %tokentype Token;
        %start Row;
        %token value Token::Value(_);
        %token end Token::End;
        %userdata bool;

        Row(usize): v=value end! {
            let Token::Value(v) = v else { unreachable!() };
            if *data {
                let mut child = RowContext::new(false).unwrap();
                child.parse([Token::Value(v), Token::End]).unwrap().0 + 1
            } else {
                *v
            }
        };
    }

    #[test]
    fn independent_roots_release_values_on_success_and_failure() {
        use rusty_lr::parser::semantic_value::SemanticValue;
        assert!(Data::COMPILED_BATCH);
        let run = || {
            let value = Arc::new(9);
            for _ in 0..3 {
                let mut a = RowContext::new(true).unwrap();
                a.feed(Token::Value(value.clone())).unwrap();
                let live = Arc::strong_count(&value);
                let mut b = RowContext::new(false).unwrap();
                let err = b
                    .parse([Token::Value(value.clone())])
                    .unwrap_err()
                    .into_syntax()
                    .unwrap();
                assert_eq!(err.input_index, 1);
                drop(b);
                assert_eq!(Arc::strong_count(&value), live);
                let mut c = RowContext::new(false).unwrap();
                assert_eq!(c.state_stack().count(), 1);
                assert_eq!(a.parse([Token::End]).unwrap(), (10, true));
                a.reset(false).unwrap();
                assert_eq!(
                    a.parse([Token::Value(value.clone()), Token::End]).unwrap(),
                    (9, false)
                );
                c.feed(Token::Value(value.clone())).unwrap();
                drop(c);
                assert_eq!(Arc::strong_count(&value), 1);
            }
        };
        let worker = std::thread::spawn(run);
        run();
        worker.join().unwrap();
    }
}

mod tentative_reduction {
    use super::*;

    lr1! {
        %tokentype char;
        %start S;
        %userdata Vec<char>;
        %error ();
        %allow shift_reduce_conflict('b');
        %allow shift_reduce_conflict('z');

        S(char)
            : Pair 'b' { 'r' }
            | 'q' 'a' 'b' { 's' }
            | Empty 'z' { 'r' }
            | 'z' { 's' }
            ;
        Pair: 'q' 'a' {
            data.push('p');
            if data[0] == '!' {return Err(());}
        };
        Empty: {
            data.push('e');
            if data[0] == '!' {return Err(());}
        };
    }

    #[test]
    fn a_trial_keeps_the_original_stack_and_userdata_for_the_shift() {
        for (input, tag) in [("qab", 'p'), ("z", 'e')] {
            for reject in [false, true] {
                let initial = if reject { vec!['!'] } else { vec![] };
                let mut ctx = SContext::new(initial.clone()).unwrap();
                for token in input.chars() {
                    ctx.feed(token).unwrap();
                    ctx.debug_check().unwrap();
                }
                assert_eq!(ctx.checkpoint_count(), usize::from(!reject));
                let mut expected = vec![];
                if !reject {
                    expected.push(('r', vec![tag]));
                }
                expected.push(('s', initial.clone()));
                assert_eq!(
                    ctx.accept_all()
                        .unwrap()
                        .map(Result::unwrap)
                        .collect::<Vec<_>>(),
                    expected
                );
                ctx.reset(initial).unwrap();
                assert_eq!(
                    ctx.parse_all(input)
                        .unwrap()
                        .map(Result::unwrap)
                        .collect::<Vec<_>>(),
                    expected
                );
                ctx.debug_check().unwrap();
            }
        }
    }
}

mod incremental_owned_values {
    use super::*;
    use std::sync::Arc;

    #[derive(Debug, Clone)]
    pub enum Token {
        Number(Arc<usize>),
        Plus,
    }
    lr1! {
        %tokentype Token;
        %token number Token::Number(_);
        %token plus Token::Plus;
        %start Sum;
        %left plus;
        %error usize;
        Sum((Arc<usize>, [usize; 16]))
            : n=number {
                let Token::Number(v) = n else {unreachable!()};
                if *v == 0 {return Err(0);}
                (v, [1; 16])
            }
            | a=Sum plus! b=Sum { (a.0, [a.1[0] + b.1[0]; 16]) }
            ;
    }

    #[test]
    fn streaming_columns_release_owned_values_on_every_exit() {
        use rusty_lr::parser::semantic_value::SemanticValue;
        assert!(Data::TYPED_STACK);
        let value = Arc::new(3);
        let zero = Arc::new(0);
        let mut ctx = SumContext::new(()).unwrap();
        ctx.feed(Token::Number(value.clone())).unwrap();
        let owners = Arc::strong_count(&value);
        let mut copy = ctx.clone();
        assert_eq!(Arc::strong_count(&value), 2 * owners - 1);
        ctx.reset(()).unwrap();
        assert_eq!(Arc::strong_count(&value), owners);
        copy.feed(Token::Plus).unwrap();
        copy.feed(Token::Number(value.clone())).unwrap();
        let ((first, counts), ()) = copy.accept().unwrap();
        assert_eq!(counts, [2; 16]);
        assert!(Arc::ptr_eq(&value, &first));
        drop(first);
        assert_eq!(Arc::strong_count(&value), 1);

        ctx.feed(Token::Number(value.clone())).unwrap();
        ctx.discard_branch().unwrap().unwrap();
        assert_eq!(Arc::strong_count(&value), 1);
        ctx.reset(()).unwrap();
        ctx.feed(Token::Number(value.clone())).unwrap();
        ctx.feed(Token::Plus).unwrap();
        ctx.feed(Token::Number(zero.clone())).unwrap();
        let err = ctx.feed(Token::Plus).unwrap_err().into_syntax().unwrap();
        assert_eq!(err.input_index, 3);
        assert_eq!(err.branch_errors[0].reduce_action_error(), Some(&0));
        assert!(ctx.is_invalid());
        ctx.debug_check().unwrap();
        assert_eq!(Arc::strong_count(&value), 1);
        assert_eq!(Arc::strong_count(&zero), 1);

        ctx.reset(()).unwrap();
        ctx.feed(Token::Number(value.clone())).unwrap();
        drop(ctx);
        assert_eq!(Arc::strong_count(&value), 1);
    }
}

mod operator_gotos {
    use super::*;

    lr1! {
        %tokentype char;
        %optimize speed;
        %start S;
        %userdata Vec<char>;
        S(i32): e=Expr '!'! { e };
        Expr(i32)
            : a=Expr '+'! b=Term { data.push('+'); a+b }
            | v=Term { v }
            ;
        Term(i32)
            : a=Term '*'! b=Atom { data.push('*'); a*b }
            | v=Atom { v }
            ;
        Atom(i32)
            : 'x' { data.push('x'); 2 }
            | '('! e=Expr ')'! { e }
            ;
    }

    #[test]
    fn operator_and_base_gotos_keep_the_same_action_order_across_batches() {
        for (input, result, trace) in [
            ("x+x*x!", 6, "xxx*+"),
            ("x*(x+x)!", 8, "xxx+*"),
            ("x*x+x*x!", 8, "xx*xx*+"),
        ] {
            for split in 0..=input.len() {
                let mut ctx = SContext::with_default_userdata().unwrap();
                ctx.feed_many(&input[..split]).unwrap();
                let (value, actions) = ctx.parse(&input[split..]).unwrap();
                assert_eq!(value, result);
                assert_eq!(actions.into_iter().collect::<String>(), trace);
            }
        }
    }
}
