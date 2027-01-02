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
        Inner(String): data='b' { format!("{data}") };
    }

    #[test]
    fn raw_names_and_implicit_format_captures_survive_optimization() {
        let formatted = CaptureContext::new().parse("ab").unwrap();
        assert_eq!(formatted, "}}}a");
        let last = LastContext::new()
            .parse_with_locations([('a', 1..2), ('b', 4..5)])
            .unwrap();
        assert_eq!(last, ('b', 4..5));
        assert_eq!(RawContext::new().parse("ab").unwrap(), "b");
    }
}

mod scopes {
    // A spurious named alias would move the String out of $1 before the
    // action even starts. None of these x's is the grammar value.
    rusty_lr::lr1! {
        %tokentype char;
        %start Closure;
        %start Arm;
        %start Chain;
        %start Loop;
        %start Tuple;
        %start Guard;
        %start Restore;
        %start Function;
        Closure(String): x=Word { let id = |x: String| x; id($1) };
        Arm(String): x=Word { match Ok::<_, String>($1) { Ok(x) | Err(x) => x } };
        Chain(String): x=Word {
            if let Some(x) = Some($1) && !x.is_empty() { x } else { String::new() }
        };
        Loop(String): x=Word { let mut s=String::new(); for x in [$1] { s=x; } s };
        Tuple(String): x=Word { let (r#x,): (String,) = ($1,); x };
        Guard(String): x=Word {
            match Some($1) {
                ref y if let Some(x) = y && x == "a" => x.clone(),
                _ => String::new()
            }
        };
        Restore(String): x=Word { let _ = |x: String| x; x };
        Function(String): x=Word { fn id(x: String) -> String { x } id($1) };
        Word(String): c='a' { c.to_string() };
    }

    #[test]
    fn local_patterns_leave_the_owned_positional_argument_available() {
        for value in [
            ClosureContext::new().parse("a"),
            ArmContext::new().parse("a"),
            ChainContext::new().parse("a"),
            LoopContext::new().parse("a"),
            TupleContext::new().parse("a"),
            GuardContext::new().parse("a"),
            RestoreContext::new().parse("a"),
            FunctionContext::new().parse("a"),
        ] {
            assert_eq!(value.unwrap(), "a");
        }
    }
}

mod interpolated {
    macro_rules! define {
        ($param:ident) => {
            rusty_lr::lr1! {
                %tokentype char;
                %start Closure;
                %start Local;
                Closure(char): x='a' { let read = |$param: char| x; read('b') };
                Local(char): x='a' { let $param = 'b'; x };
            }
        };
    }
    define!(x);

    #[test]
    fn an_interpolated_pattern_does_not_hide_a_path_from_the_definition() {
        assert_eq!(ClosureContext::new().parse("a").unwrap(), 'a');
        assert_eq!(LocalContext::new().parse("a").unwrap(), 'a');
    }
}

mod interpolated_body {
    macro_rules! define {
        ($($body:tt)*) => {
            rusty_lr::lr1! {
                %tokentype char;
                %start Root;
                Root(String): x=Word { $($body)* };
                Word(String): c='a' { c.to_string() };
            }
        }
    }
    define!(let x = $1; x);

    #[test]
    fn declaration_and_use_can_both_come_from_the_macro_caller() {
        assert_eq!(RootContext::new().parse("a").unwrap(), "a");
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
        %error &'static str;
        %start Root;
        %start Choice;
        %allow unused_nonterm_data;
        Choice((char, bool)): 'k'! Item | 'd' Item! { ('!', false) };
        Item((char, bool)): c=Record { (c, true) };
        Record(char): ch=['a' 'x'] { reject_x!(ch); ch };
        Root: Pair! '!';
        Pair((u32, u32)): n=Check ':' { (n, n) };
        Check(u32): ch=['a'-'z'] '?' {

            reject_x!(ch);
            if ch == 'y' { Err("question mark")?; }
            Default::default()
        };
    }

    #[test]
    fn both_callers_keep_rejection() {
        for s in ["kx", "dx"] {
            assert!(ChoiceContext::new().parse(s).is_err());
        }
        for (input, value) in [("ka", ('a', true)), ("da", ('!', false))] {
            assert_eq!(ChoiceContext::new().parse(input).unwrap(), value);
        }
    }

    #[test]
    fn discarding_the_outer_value_preserves_inner_effects_and_type_context() {
        let parse = |s: &str| RootContext::new().parse(s);
        parse("a?:!").unwrap();
        for (s, expected) in [("x?:!", "macro"), ("y?:!", "question mark")] {
            let error = parse(s).unwrap_err();
            let branch = &error.as_syntax().unwrap().branch_errors[0];
            assert_eq!(branch.reduce_action_error(), Some(&expected));
        }
    }
}
