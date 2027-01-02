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

mod interpolated_values {
    macro_rules! define {
        ($literal:expr, $ty:ty) => {
            rusty_lr::lr1! {
                %tokentype char;
                %start Value;
                %start Cast;
                %start Size;
                Value(_): 'a' { $literal };
                Cast(_): c='b' { c as $ty };
                Size(_): xs='c'+ { (xs).len() };
            }
        };
    }
    define!(3u32, u16);

    #[test]
    fn infer_through_interpolated_fragments_and_parentheses() {
        assert_eq!(ValueContext::new().parse("a").unwrap(), 3u32);
        assert_eq!(CastContext::new().parse("b").unwrap(), u16::from(b'b'));
        assert_eq!(SizeContext::new().parse("ccc").unwrap(), 3usize);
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

mod inferred {
    use std::ops::Range;

    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %error &'static str;
        %start Fields;
        %start Number;
        %start Maybe;
        %start Local;
        %start Recursive;
        %start Steps;
        %start Score;
        %start Total;
        %start Qualified;
        %start Mixed;
        %start Defaulted;
        %start Bits;
        %start Cells;
        %start Signed;
        %start Entry;
        %allow unused_binding;
        Fields(_): x='a' { let pair=(x, @x); (pair.0, pair.1, b"ok", [true, false], 'a') };
        Number(_): x=['a' 'b'] { check(x)? as u16 };
        Maybe(_): x='a' { let v = x; ::core::option::Option::Some(v) }
                | { ::core::option::Option::None };
        Local(_): x='a' { let r#x = true; x } | x='b' { let x = false; r#x };
        Recursive(_): previous=Recursive '+' { let _old = previous; 1u8 } | 'a' { 0u8 };
        Steps(_): v=['a' 'b'] { if v == 'a' { 3 + check(v)?.wrapping_add(2) as u16 } else { return Err("stop"); } };
        Score(_): xs=['0'-'9']+ { xs.into_iter().fold(0u16, |a, b| a.wrapping_mul(10).wrapping_add((b as u16).wrapping_sub(48))) };
        Total(_): n=Total '+' { let (value, plus)=(n, 2u8); value.wrapping_add(plus) }
                | 'x' { 1u8 };
        Measure(::core::primitive::u32): 'a' { 4u32 };
        Qualified(_): n=Measure { (n + (1), 1.5f32 * 2.0) };
        Mixed(_): x='a' { x as u8 } | 'b' { 0u8 };
        Defaulted(_): x='a' {
            let Some(x) = x.to_digit(16) else { return Err("digit") };
            match x.checked_add(1) { Some(y) => y as u16, None => 0 }
        } | 'b' {{ 7 }};
        Bits(_): x=Bits '+' { (x.0 << 1u8, !x.1) } | 'x' { (1u32, false) };
        Cells(_): x=Cells '+' { [x[0] + x[1]; 12] } | 'c' { [1u64; 12] };
        Signed(_): 'a' { -(1 + 2) } | 'b' { 0i16 };
        Entry(_): x=Cells? ';' { x.unwrap_or_default() };
    }

    fn check(x: char) -> Result<u8, &'static str> {
        if x == 'a' { Ok(7) } else { Err("bad") }
    }

    #[test]
    fn recursive_tuples_and_arrays_retain_their_result_types() {
        assert_eq!(BitsContext::new().parse("x+++").unwrap(), (8u32, true));
        assert_eq!(CellsContext::new().parse("c++").unwrap(), [4u64; 12]);
        assert_eq!(SignedContext::new().parse("a").unwrap(), -3i16);
        assert_eq!(EntryContext::new().parse(";").unwrap(), [0u64; 12]);
        assert_eq!(EntryContext::new().parse("c+;").unwrap(), [2u64; 12]);
    }

    #[test]
    fn inferred_result_types_do_not_change_evaluation() {
        let fields: (char, Range<usize>, &'static [u8; 2], [bool; 2], char) = FieldsContext::new()
            .parse_with_locations([('a', 2..5)])
            .unwrap();
        assert_eq!(fields, ('a', 2..5, b"ok", [true, false], 'a'));
        let n: u16 = NumberContext::new().parse("a").unwrap();
        assert_eq!(n, 7);
        let err = NumberContext::new().parse("b").unwrap_err();
        assert_eq!(
            err.as_syntax().unwrap().branch_errors[0].reduce_action_error(),
            Some(&"bad")
        );
        assert_eq!(MaybeContext::new().parse("a").unwrap(), Some('a'));
        assert_eq!(MaybeContext::new().parse("").unwrap(), None);
        assert!(LocalContext::new().parse("a").unwrap());
        assert!(!LocalContext::new().parse("b").unwrap());
        assert_eq!(RecursiveContext::new().parse("a++").unwrap(), 1u8);
        assert_eq!(StepsContext::new().parse("a").unwrap(), 12u16);
        assert!(StepsContext::new().parse("b").is_err());
        assert_eq!(ScoreContext::new().parse("123").unwrap(), 123u16);
        assert_eq!(TotalContext::new().parse("x+++").unwrap(), 7u8);
        assert_eq!(QualifiedContext::new().parse("a").unwrap(), (5u32, 3.0f32));
        assert_eq!(MixedContext::new().parse("a").unwrap(), b'a');
        assert_eq!(MixedContext::new().parse("b").unwrap(), 0u8);
        assert_eq!(DefaultedContext::new().parse("a").unwrap(), 11u16);
        assert_eq!(DefaultedContext::new().parse("b").unwrap(), 7u16);
    }
}

mod recursive_query {
    rusty_lr::lr1! {
        %tokentype char;
        %start Count;
        Count(usize): xs='a'+ {
            let n = xs.len();
            if n > 1 { CountContext::new().parse("a").unwrap() } else { n }
        };
    }

    #[test]
    fn layout_does_not_depend_on_the_parser_used_in_an_action() {
        assert_eq!(CountContext::new().parse("aaa").unwrap(), 1);
    }
}

mod blanket_query {
    // The parser also stores states, locations and values in vectors.
    // Only the user's expressions may dispatch to the extension trait.
    trait Score {
        fn len(self) -> usize;
    }

    impl<T, A: std::alloc::Allocator> Score for Vec<T, A> {
        fn len(self) -> usize {
            100 + Vec::len(&self)
        }
    }

    rusty_lr::lr1! {
        %tokentype u8;
        %start ScoreInput;
        ScoreInput(usize): xs=[b'a'-b'z']+ b'!' { xs.len() };
    }

    #[test]
    fn consuming_queries_do_not_apply_to_internal_stacks() {
        let mut ctx = ScoreInputContext::new();
        assert_eq!(ctx.parse(&b"alphabet!"[..]).unwrap(), 108);
    }
}

mod queries {
    use std::ops::Range;

    // A count is Copy. Its inherent by-value methods must still win over
    // extension methods that were never applicable to an owned Vec.
    #[allow(dead_code)]
    trait CopyQueries: Sized {
        fn len(self) -> usize {
            999
        }
        fn is_empty(self) -> bool {
            true
        }
    }
    impl<T: Copy> CopyQueries for T {}

    // The generated actions are generic over the allocator. A trait
    // limited to Global must not participate in their method lookup.
    #[allow(dead_code)]
    trait GlobalOnly {
        fn len(self, other: usize) -> usize;
    }
    impl GlobalOnly for Vec<char> {
        fn len(self, other: usize) -> usize {
            other
        }
    }

    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %error &'static str;
        %start Stats;
        %start Decision;
        %start Counts;
        %start Multiple;
        %allow shift_reduce_conflict('a');
        Stats(_): xs='a'* ',' ys='b'+ {
            let n = r#xs.len();
            (n, xs.is_empty(), ys.len(), @ys)
        };
        Decision(usize): xs='a'+ c=['b' 'c' 'd'] {
            if c == 'c' { return Err("before"); }
            let n = xs.len();
            check(c)?;
            n + xs.len()
        };
        Counts((usize,usize)): first='a'+? second='a'+ {
            if first.len() == 2 { return Err("skip one split"); }
            (first.len(), second.len())
        };
        Multiple(_): xs=('('! 'z'+ ')'!)? ';' {
            xs.map_or(false, |v| !v.is_empty() && v.len() != 1)
        };
    }

    fn check(c: char) -> Result<(), &'static str> {
        if c == 'd' { Err("after") } else { Ok(()) }
    }

    #[test]
    fn optional_queries_keep_the_tag_and_boolean_operators() {
        for (input, expected) in [(";", false), ("(z);", false), ("(zz);", true)] {
            assert_eq!(MultipleContext::new().parse(input).unwrap(), expected);
        }
    }

    #[test]
    fn queries_preserve_locations_rejection_and_result_order() {
        let fields = StatsContext::new()
            .parse_with_locations([(',', 0..1), ('b', 1..2), ('b', 3..4)])
            .unwrap();
        assert_eq!(fields, (0, true, 2, 1..4));
        assert_eq!(DecisionContext::new().parse("aaab").unwrap(), 6);
        for (s, reason) in [("ac", "before"), ("ad", "after")] {
            let e = DecisionContext::new().parse(s).unwrap_err();
            assert_eq!(
                e.as_syntax().unwrap().branch_errors[0].reduce_action_error(),
                Some(&reason)
            );
        }
        assert_eq!(CountsContext::new().parse("aaaaa").unwrap(), (1, 4));
        let results: Vec<_> = CountsContext::new()
            .parse_all("aaaaa")
            .unwrap()
            .map(Result::unwrap)
            .collect();
        assert_eq!(results, [(1, 4), (3, 2), (4, 1)]);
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
