mod bindings {
    use std::ops::Range;

    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %start Capture;
        %start Last;
        %start Raw;
        %allow binding_shadow(Last);
        Capture(String): r#value='a' width=Width { format!("{value:}>width$}") };
        Width(usize): 'b' {{ 4 }};
        Last((char, Range<usize>)): r#x='a' x='b' { (r#x, @x) };
        Raw(String): 'a'! Inner;
        Inner(String): item='b' { format!("{item}") };
    }

    #[test]
    fn raw_names_and_implicit_format_captures_survive_optimization() {
        let (formatted, _) = CaptureContext::new(()).parse("ab").unwrap();
        assert_eq!(formatted, "}}}a");
        let (last, _) = LastContext::new(())
            .parse_with_locations([('a', 1..2), ('b', 4..5)])
            .unwrap();
        assert_eq!(last, ('b', 4..5));
        assert_eq!(RawContext::new(()).parse("ab").unwrap().0, "b");
    }
}

mod discarded {
    macro_rules! reject_x {
        ($value:expr) => {
            if $value == 'x' {
                return Err("macro");
            }
        };
    }

    rusty_lr::lr1! {
        %tokentype char;
        %userdata Vec<char>;
        %error &'static str;
        %start Root;
        %start Choice;
        %allow unused_nonterm_data;
        Choice((char, bool)): 'k'! Item | 'd' Item! { ('!', false) };
        Item((char, bool)): c=Record { (c, true) };
        Record(char): ch='a' { data.push(ch); ch };
        Root: Pair! '!';
        Pair((u32, u32)): n=Check ':' { (n, n) };
        Check(u32): ch=['a'-'z'] '?' {
            data.push(ch);
            reject_x!(ch);
            if ch == 'y' { Err("question mark")?; }
            Default::default()
        };
    }

    #[test]
    fn both_callers_keep_the_effectful_part_of_the_chain() {
        for (input, value) in [("ka", ('a', true)), ("da", ('!', false))] {
            assert_eq!(
                ChoiceContext::new(Vec::new()).parse(input).unwrap(),
                (value, vec!['a'])
            );
        }
    }

    #[test]
    fn discarding_the_outer_value_preserves_inner_effects_and_type_context() {
        let parse = |s: &str| RootContext::new(Vec::new()).parse(s);
        assert_eq!(parse("a?:!").unwrap().1, ['a']);
        for (s, expected) in [("x?:!", "macro"), ("y?:!", "question mark")] {
            let error = parse(s).unwrap_err();
            let branch = &error.as_syntax().unwrap().branch_errors[0];
            assert_eq!(branch.reduce_action_error(), Some(&expected));
            assert_eq!(branch.userdata(), &[s.chars().next().unwrap()]);
        }
    }
}
