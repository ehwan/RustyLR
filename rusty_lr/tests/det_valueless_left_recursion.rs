use rusty_lr::lr1;

/// Verify O(1) LR stack depth on 20,000+ repeated tokens for deterministic valueless
/// `t+`, `t*`, `$sep(t, d, +)`, `NT+`, and `$sep(NT, d, +)`.
mod o1_stack_depth {
    use super::*;

    lr1! {
        %tokentype char;
        %location std::ops::Range<usize>;
        %start Root;

        Item: '(' 'a' ')';

        Root(std::ops::Range<usize>):
            '1' 'a'!+ ';' { (@$).clone() }
            | '2' 'a'!* ';' { (@$).clone() }
            | '3' $sep('a'!, ',', +) ';' { (@$).clone() }
            | '4' Item+ ';' { (@$).clone() }
            | '5' $sep(Item, ',', +) ';' { (@$).clone() }
            ;
    }

    #[test]
    fn valueless_t_plus_o1_stack_depth_25000() {
        const N: usize = 25_000;
        let mut ctx = RootContext::with_default_userdata();
        ctx.feed_location('1', 0..1).unwrap();
        let mut max_depth = ctx.state_stack.len();
        for i in 0..N {
            ctx.feed_location('a', (i + 1)..(i + 2)).unwrap();
            let depth = ctx.state_stack.len();
            max_depth = max_depth.max(depth);
            assert!(
                depth <= 4,
                "state_stack grew to {depth} at iteration {i} (expected O(1) <= 4)"
            );
        }
        ctx.feed_location(';', (N + 1)..(N + 2)).unwrap();
        let (loc, _) = ctx.accept().unwrap();
        assert_eq!(loc, 0..(N + 2));
        assert!(max_depth <= 4);
    }

    #[test]
    fn valueless_t_star_o1_stack_depth_25000() {
        const N: usize = 25_000;
        let mut ctx = RootContext::with_default_userdata();
        ctx.feed_location('2', 0..1).unwrap();
        let mut max_depth = ctx.state_stack.len();
        for i in 0..N {
            ctx.feed_location('a', (i + 1)..(i + 2)).unwrap();
            let depth = ctx.state_stack.len();
            max_depth = max_depth.max(depth);
            assert!(
                depth <= 4,
                "state_stack grew to {depth} at iteration {i} (expected O(1) <= 4)"
            );
        }
        ctx.feed_location(';', (N + 1)..(N + 2)).unwrap();
        let (loc, _) = ctx.accept().unwrap();
        assert_eq!(loc, 0..(N + 2));
        assert!(max_depth <= 4);
    }

    #[test]
    fn valueless_sep_t_plus_o1_stack_depth_25000() {
        const N: usize = 25_000;
        let mut ctx = RootContext::with_default_userdata();
        let mut pos = 0usize;
        ctx.feed_location('3', pos..(pos + 1)).unwrap();
        pos += 1;
        let mut max_depth = ctx.state_stack.len();
        for i in 0..N {
            if i > 0 {
                ctx.feed_location(',', pos..(pos + 1)).unwrap();
                pos += 1;
                let depth = ctx.state_stack.len();
                max_depth = max_depth.max(depth);
                assert!(
                    depth <= 4,
                    "state_stack grew to {depth} on comma at iteration {i} (expected O(1) <= 4)"
                );
            }
            ctx.feed_location('a', pos..(pos + 1)).unwrap();
            pos += 1;
            let depth = ctx.state_stack.len();
            max_depth = max_depth.max(depth);
            assert!(
                depth <= 4,
                "state_stack grew to {depth} on item at iteration {i} (expected O(1) <= 4)"
            );
        }
        ctx.feed_location(';', pos..(pos + 1)).unwrap();
        pos += 1;
        let (loc, _) = ctx.accept().unwrap();
        assert_eq!(loc, 0..pos);
        assert!(max_depth <= 4);
    }

    #[test]
    fn valueless_nt_plus_and_sep_o1_stack_depth_20000() {
        const N: usize = 20_000;

        // NT+
        let mut ctx = RootContext::with_default_userdata();
        let mut pos = 0usize;
        ctx.feed_location('4', pos..(pos + 1)).unwrap();
        pos += 1;
        for i in 0..N {
            for ch in ['(', 'a', ')'] {
                ctx.feed_location(ch, pos..(pos + 1)).unwrap();
                pos += 1;
                assert!(
                    ctx.state_stack.len() <= 6,
                    "NT+ state_stack grew to {} at iteration {i}",
                    ctx.state_stack.len()
                );
            }
        }
        ctx.feed_location(';', pos..(pos + 1)).unwrap();
        pos += 1;
        let (loc, _) = ctx.accept().unwrap();
        assert_eq!(loc, 0..pos);

        // $sep(NT, ',', +)
        let mut ctx = RootContext::with_default_userdata();
        let mut pos = 0usize;
        ctx.feed_location('5', pos..(pos + 1)).unwrap();
        pos += 1;
        for i in 0..N {
            if i > 0 {
                ctx.feed_location(',', pos..(pos + 1)).unwrap();
                pos += 1;
                assert!(
                    ctx.state_stack.len() <= 7,
                    "$sep(NT, ',', +) state_stack grew to {} on comma at iteration {i}",
                    ctx.state_stack.len()
                );
            }
            for ch in ['(', 'a', ')'] {
                ctx.feed_location(ch, pos..(pos + 1)).unwrap();
                pos += 1;
                assert!(
                    ctx.state_stack.len() <= 7,
                    "$sep(NT, ',', +) state_stack grew to {} at iteration {i}",
                    ctx.state_stack.len()
                );
            }
        }
        ctx.feed_location(';', pos..(pos + 1)).unwrap();
        pos += 1;
        let (loc, _) = ctx.accept().unwrap();
        assert_eq!(loc, 0..pos);
    }
}

/// Differential tests comparing default (optimized) vs `%nooptim;` vs `%glr;`
/// across valueless `t+`, `t*`, `NT+`, `NT*`, `$sep(t, d, +)`, `$sep(t, d, *)`,
/// `$sep(NT, d, +)`, and `$sep(NT, d, *)`.
mod differential_opt_nooptim_glr {
    use super::*;

    macro_rules! define_valueless_grammar {
        ($mod_name:ident, $($extra:tt)*) => {
            mod $mod_name {
                use super::*;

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

    define_valueless_grammar!(opt,);
    define_valueless_grammar!(nooptim, %nooptim;);
    define_valueless_grammar!(glr, %glr;);

    fn sorted_expected_opt(ctx: &opt::RootContext) -> Vec<&'static str> {
        let mut v: Vec<_> = ctx.expected_token_str().0.collect();
        v.sort();
        v
    }

    fn sorted_expected_nooptim(ctx: &nooptim::RootContext) -> Vec<&'static str> {
        let mut v: Vec<_> = ctx.expected_token_str().0.collect();
        v.sort();
        v
    }

    fn sorted_expected_glr(ctx: &glr::RootContext) -> Vec<&'static str> {
        let mut v: Vec<_> = ctx.expected_token_str().0.collect();
        v.sort();
        v
    }

    fn probe_chars() -> [char; 8] {
        ['a', ',', ';', '(', ')', '1', 'x', '8']
    }

    fn assert_queries_match(
        opt_ctx: &opt::RootContext,
        nooptim_ctx: &nooptim::RootContext,
        glr_ctx: &glr::RootContext,
        input: &str,
        step: usize,
    ) {
        assert_eq!(
            opt_ctx.can_accept(),
            nooptim_ctx.can_accept(),
            "opt vs nooptim can_accept at step {step} in {input:?}"
        );
        assert_eq!(
            opt_ctx.can_accept(),
            glr_ctx.can_accept(),
            "opt vs glr can_accept at step {step} in {input:?}"
        );
        assert_eq!(
            opt_ctx.can_panic(),
            nooptim_ctx.can_panic(),
            "opt vs nooptim can_panic at step {step} in {input:?}"
        );
        assert_eq!(
            opt_ctx.can_panic(),
            glr_ctx.can_panic(),
            "opt vs glr can_panic at step {step} in {input:?}"
        );
        assert_eq!(
            sorted_expected_opt(opt_ctx),
            sorted_expected_nooptim(nooptim_ctx),
            "opt vs nooptim expected_token at step {step} in {input:?}"
        );
        assert_eq!(
            sorted_expected_opt(opt_ctx),
            sorted_expected_glr(glr_ctx),
            "opt vs glr expected_token at step {step} in {input:?}"
        );
        for ch in probe_chars() {
            assert_eq!(
                opt_ctx.can_feed(&ch),
                nooptim_ctx.can_feed(&ch),
                "opt vs nooptim can_feed({ch:?}) at step {step} in {input:?}"
            );
            assert_eq!(
                opt_ctx.can_feed(&ch),
                glr_ctx.can_feed(&ch),
                "opt vs glr can_feed({ch:?}) at step {step} in {input:?}"
            );
        }
    }

    fn run_three_way(input: &str) {
        let mut opt_ctx = opt::RootContext::with_default_userdata();
        let mut nooptim_ctx = nooptim::RootContext::with_default_userdata();
        let mut glr_ctx = glr::RootContext::with_default_userdata();

        assert_queries_match(&opt_ctx, &nooptim_ctx, &glr_ctx, input, 0);

        for (i, ch) in input.chars().enumerate() {
            let loc = i..(i + 1);
            let r_opt = opt_ctx.feed_location(ch, loc.clone());
            let r_nooptim = nooptim_ctx.feed_location(ch, loc.clone());
            let r_glr = glr_ctx.feed_location(ch, loc);

            assert_eq!(
                r_opt.is_ok(),
                r_nooptim.is_ok(),
                "opt vs nooptim feed({ch:?}) at {i} in {input:?}: opt={r_opt:?}, nooptim={r_nooptim:?}"
            );
            assert_eq!(
                r_opt.is_ok(),
                r_glr.is_ok(),
                "opt vs glr feed({ch:?}) at {i} in {input:?}: opt={r_opt:?}, glr={r_glr:?}"
            );
            assert_queries_match(&opt_ctx, &nooptim_ctx, &glr_ctx, input, i + 1);

            if r_opt.is_err() {
                assert!(matches!(r_opt, Err(opt::ParseError::NoAction(_))));
                assert!(matches!(r_nooptim, Err(nooptim::ParseError::NoAction(_))));
                return;
            }
        }

        #[cfg(feature = "tree")]
        if input.ends_with(';') {
            // Compare flattened repetition trees across opt, nooptim, and glr before `accept()`
            // consumes the GLR DFS branch. Shifting `;` has already reduced the entire repetition
            // (`PlusLeft` vs `PlusRight` / `Star`).
            let tree_opt = format!("{}", opt_ctx.to_tree_list());
            let tree_nooptim = format!("{}", nooptim_ctx.to_tree_list());
            let tree_glr = format!("{}", glr_ctx.to_tree_list());
            assert_eq!(
                tree_opt, tree_nooptim,
                "opt vs nooptim pre-accept tree Display mismatch for {input:?}"
            );
            assert_eq!(
                tree_opt, tree_glr,
                "opt vs glr pre-accept tree Display mismatch for {input:?}"
            );
            assert_eq!(
                format!("{:?}", opt_ctx.to_tree_list()),
                format!("{:?}", nooptim_ctx.to_tree_list()),
                "opt vs nooptim pre-accept tree Debug mismatch for {input:?}"
            );
            assert_eq!(
                format!("{:?}", opt_ctx.to_tree_list()),
                format!("{:?}", glr_ctx.to_tree_list()),
                "opt vs glr pre-accept tree Debug mismatch for {input:?}"
            );
        }

        let a_opt = opt_ctx.accept();
        let a_nooptim = nooptim_ctx.accept();
        let a_glr = glr_ctx.accept();
        assert_eq!(
            a_opt.is_ok(),
            a_nooptim.is_ok(),
            "accept opt vs nooptim for {input:?}"
        );
        assert_eq!(
            a_opt.is_ok(),
            a_glr.is_ok(),
            "accept opt vs glr for {input:?}"
        );

        if let (Ok((v_opt, _)), Ok((v_nooptim, _)), Ok((v_glr, _))) = (a_opt, a_nooptim, a_glr) {
            assert_eq!(v_opt, v_nooptim, "opt vs nooptim value+loc for {input:?}");
            assert_eq!(v_opt, v_glr, "opt vs glr value+loc for {input:?}");

            #[cfg(feature = "tree")]
            {
                assert_eq!(
                    format!("{}", opt_ctx.to_tree_list()),
                    format!("{}", nooptim_ctx.to_tree_list()),
                    "opt vs nooptim post-accept tree Display mismatch for {input:?}"
                );
                assert_eq!(
                    format!("{:?}", opt_ctx.to_tree_list()),
                    format!("{:?}", nooptim_ctx.to_tree_list()),
                    "opt vs nooptim post-accept tree Debug mismatch for {input:?}"
                );
            }
        }
    }

    #[test]
    fn three_way_differential_all_valueless_patterns() {
        let cases = [
            // 1: t!+
            "1a;",
            "1aa;",
            "1aaa;",
            "1aaaaa;",
            "1;",
            "1a",
            "1ax",
            "1aax",
            // 2: t!*
            "2;",
            "2a;",
            "2aa;",
            "2aaa;",
            "2aaaaa;",
            "2x",
            "2ax",
            "2aax",
            // 3: NT+
            "3(a);",
            "3(a)(a);",
            "3(a)(a)(a);",
            "3(a)(a)(a)(a);",
            "3;",
            "3(a)",
            "3(a)x",
            "3(a)(x)",
            // 4: NT*
            "4;",
            "4(a);",
            "4(a)(a);",
            "4(a)(a)(a);",
            "4x",
            "4(a)x",
            // 5: $sep(t!, ',', +)
            "5a;",
            "5a,a;",
            "5a,a,a;",
            "5a,a,a,a;",
            "5;",
            "5a,;",
            "5a,a,;",
            "5a,x",
            "5ax",
            // 6: $sep(t!, ',', *)
            "6;",
            "6a;",
            "6a,a;",
            "6a,a,a;",
            "6,a;",
            "6a,;",
            "6a,a,x",
            // 7: $sep(NT, ',', +)
            "7(a);",
            "7(a),(a);",
            "7(a),(a),(a);",
            "7(a),(a),(a),(a);",
            "7;",
            "7(a),;",
            "7(a),(a),;",
            "7(a),x",
            "7(a)x",
            // 8: $sep(NT, ',', *)
            "8;",
            "8(a);",
            "8(a),(a);",
            "8(a),(a),(a);",
            "8,(a);",
            "8(a),;",
            "8(a),(a),x",
        ];

        for case in cases {
            run_three_way(case);
        }
    }

    #[test]
    fn noaction_retry_matches_nooptim_and_glr() {
        let mut opt_ctx = opt::RootContext::with_default_userdata();
        let mut nooptim_ctx = nooptim::RootContext::with_default_userdata();
        let mut glr_ctx = glr::RootContext::with_default_userdata();

        let steps: &[(char, bool)] = &[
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
        ];

        let mut pos = 0usize;
        for (idx, &(ch, expected_ok)) in steps.iter().enumerate() {
            let loc = pos..(pos + 1);
            let r_opt = opt_ctx.feed_location(ch, loc.clone());
            let r_nooptim = nooptim_ctx.feed_location(ch, loc.clone());
            let r_glr = glr_ctx.feed_location(ch, loc);
            assert_eq!(r_opt.is_ok(), expected_ok, "step {idx} ch={ch:?}");
            assert_eq!(r_nooptim.is_ok(), expected_ok, "step {idx} ch={ch:?}");
            assert_eq!(r_glr.is_ok(), expected_ok, "step {idx} ch={ch:?}");
            assert_queries_match(&opt_ctx, &nooptim_ctx, &glr_ctx, "retry", idx + 1);
            if expected_ok {
                pos += 1;
            }
        }

        #[cfg(feature = "tree")]
        {
            assert_eq!(
                format!("{}", opt_ctx.to_tree_list()),
                format!("{}", nooptim_ctx.to_tree_list())
            );
            assert_eq!(
                format!("{}", opt_ctx.to_tree_list()),
                format!("{}", glr_ctx.to_tree_list())
            );
        }

        let (v_opt, _) = opt_ctx.accept().unwrap();
        let (v_nooptim, _) = nooptim_ctx.accept().unwrap();
        let (v_glr, _) = glr_ctx.accept().unwrap();
        assert_eq!(v_opt, v_nooptim);
        assert_eq!(v_opt, v_glr);
        #[cfg(feature = "tree")]
        {
            assert_eq!(
                format!("{}", opt_ctx.to_tree_list()),
                format!("{}", nooptim_ctx.to_tree_list())
            );
        }
    }
}

/// Differential tests for `error` panic-mode recovery around valueless left-recursive
/// repetitions (optimized vs `%nooptim;`).
mod panic_mode_recovery {
    use super::*;

    macro_rules! define_recovery_grammar {
        ($mod_name:ident, $($extra:tt)*) => {
            mod $mod_name {
                use super::*;

                lr1! {
                    $($extra)*
                    %tokentype char;
                    %location std::ops::Range<usize>;
                    %userdata Vec<std::ops::Range<usize>>;
                    %start Root;

                    Item: '(' 'a' ')';

                    Root((&'static str, std::ops::Range<usize>)):
                        // Recovery around t!+
                        '1' 'a'!+ ';' { ("1:ok", (@$).clone()) }
                        | '1' error ';' {
                            data.push(@error.clone());
                            ("1:err", (@$).clone())
                        }
                        // Recovery right after t!+
                        | '2' 'a'!+ ';' { ("2:ok", (@$).clone()) }
                        | '2' 'a'!+ error ';' {
                            data.push(@error.clone());
                            ("2:err_after", (@$).clone())
                        }
                        // Recovery around $sep(t!, ',', +)
                        | '3' $sep('a'!, ',', +) ';' { ("3:ok", (@$).clone()) }
                        | '3' error ';' {
                            data.push(@error.clone());
                            ("3:err", (@$).clone())
                        }
                        // Recovery after separator comma in $sep(Item, ',', +)
                        | '4' $sep(Item, ',', +) ';' { ("4:ok", (@$).clone()) }
                        | '4' $sep(Item, ',', +) ',' error ';' {
                            data.push(@error.clone());
                            ("4:err_after_comma", (@$).clone())
                        }
                        // Recovery around NT*
                        | '5' Item* ';' { ("5:ok", (@$).clone()) }
                        | '5' error ';' {
                            data.push(@error.clone());
                            ("5:err", (@$).clone())
                        }
                        ;
                }
            }
        };
    }

    define_recovery_grammar!(opt,);
    define_recovery_grammar!(nooptim, %nooptim;);

    #[test]
    fn panic_mode_recovery_matches_nooptim() {
        let inputs = [
            "1a;",
            "1aaa;",
            "1x;",
            "1ax;",
            "1aaaxxx;",
            "2a;",
            "2aaa;",
            "2ax;",
            "2aaxxx;",
            "3a;",
            "3a,a,a;",
            "3a,x;",
            "3a,a,x;",
            "3a,ax;",
            "3x;",
            "4(a);",
            "4(a),(a),(a);",
            "4(a),x;",
            "4(a),(a),xxx;",
            "5;",
            "5(a);",
            "5(a)(a);",
            "5(a)x;",
            "5(a)(x);",
            "5x;",
        ];

        for input in inputs {
            let mut opt_ctx = opt::RootContext::new(Vec::new());
            let mut nooptim_ctx = nooptim::RootContext::new(Vec::new());
            for (i, ch) in input.chars().enumerate() {
                assert_eq!(
                    opt_ctx.can_panic(),
                    nooptim_ctx.can_panic(),
                    "can_panic mismatch for {input:?} at {i}"
                );
                let loc = i..(i + 1);
                let r_opt = opt_ctx.feed_location(ch, loc.clone());
                let r_nooptim = nooptim_ctx.feed_location(ch, loc);
                assert_eq!(
                    r_opt.is_ok(),
                    r_nooptim.is_ok(),
                    "feed({ch:?}) mismatch for {input:?} at {i}: opt={r_opt:?}, nooptim={r_nooptim:?}"
                );
            }
            let (v_opt, d_opt) = opt_ctx.accept().unwrap();
            let (v_nooptim, d_nooptim) = nooptim_ctx.accept().unwrap();
            assert_eq!(v_opt, v_nooptim, "value+loc mismatch for {input:?}");
            assert_eq!(d_opt, d_nooptim, "error span mismatch for {input:?}");
            #[cfg(feature = "tree")]
            {
                assert_eq!(
                    format!("{}", opt_ctx.to_tree_list()),
                    format!("{}", nooptim_ctx.to_tree_list()),
                    "tree Display mismatch for {input:?}"
                );
            }
        }
    }
}

/// Differential test for unused valued patterns (`'a'+`, `$sep('a', ',', +)`) whose
/// ruletypes are stripped by `optimize()` (so they also fold via `InitEmpty` + `AppendEmptyLoop`).
mod stripped_valueless_patterns {
    use super::*;

    macro_rules! define_grammar {
        ($mod_name:ident, $($extra:tt)*) => {
            mod $mod_name {
                use super::*;

                lr1! {
                    $($extra)*
                    %tokentype char;
                    %location std::ops::Range<usize>;
                    %start Root;

                    Root((&'static str, std::ops::Range<usize>)):
                        // Keep `a` data_used == true via a separate valued rule.
                        'v' c='a' ';' { let _ = c; ("val", (@$).clone()) }
                        | '1' 'a'+ ';' { ("plus", (@$).clone()) }
                        | '2' 'a'* ';' { ("star", (@$).clone()) }
                        | '3' $sep('a', ',', +) ';' { ("sep+", (@$).clone()) }
                        | '4' $sep('a', ',', *) ';' { ("sep*", (@$).clone()) }
                        ;
                }
            }
        };
    }

    define_grammar!(opt,);
    define_grammar!(nooptim, %nooptim;);

    #[test]
    fn stripped_valueless_patterns_match_nooptim_including_tree() {
        let inputs = [
            "va;", "1a;", "1aa;", "1aaaa;", "2;", "2a;", "2aaa;", "3a;", "3a,a;", "3a,a,a;", "4;",
            "4a;", "4a,a,a;",
        ];

        for input in inputs {
            let mut opt_ctx = opt::RootContext::with_default_userdata();
            let mut nooptim_ctx = nooptim::RootContext::with_default_userdata();
            for (i, ch) in input.chars().enumerate() {
                let loc = i..(i + 1);
                opt_ctx.feed_location(ch, loc.clone()).unwrap();
                nooptim_ctx.feed_location(ch, loc).unwrap();
            }
            let (v_opt, _) = opt_ctx.accept().unwrap();
            let (v_nooptim, _) = nooptim_ctx.accept().unwrap();
            assert_eq!(v_opt, v_nooptim, "mismatch for {input:?}");
            #[cfg(feature = "tree")]
            {
                assert_eq!(
                    format!("{}", opt_ctx.to_tree_list()),
                    format!("{}", nooptim_ctx.to_tree_list()),
                    "tree Display mismatch for {input:?}"
                );
            }
        }
    }
}
