#![cfg(feature = "derive")]

rusty_lr::lr1! {
    %tokentype char;
    %start Pair;
    %start Maybe;
    %start Nested;
    Pair(_): Letter ','! Letter | x='1' y='2' { (y, (x)) };
    Letter(_): ['a'-'z'] { ($1) };
    Maybe(_): { ::core::option::Option::None }
        | p=Pair { ::core::option::Option::Some(p) };
    Nested(_): xs=$sep(Letter, ',') ';' n=Maybe { ((xs,), n) };
}

#[test]
fn inferred_values_survive_lowering() {
    assert_eq!(PairContext::new().parse("a,b").unwrap(), ('a', 'b'));
    assert_eq!(MaybeContext::new().parse("").unwrap(), None);
    assert_eq!(MaybeContext::new().parse("12").unwrap(), Some(('2', '1')));
    let ((xs,), n) = NestedContext::new().parse("x,y;a,b").unwrap();
    assert_eq!(xs, ['x', 'y']);
    assert_eq!(n, Some(('a', 'b')));
}

mod storage {
    macro_rules! width {
        ("a b") => {
            [u8; 3]
        };
        ("ab") => {
            [u8; 2]
        };
    }

    rusty_lr::lr1! {
        %tokentype char;
        %start Sizes;
        Sizes((usize, usize)): a=A b=B { (a.len(), b.len()) };
        A(width!("a b")): 'x' 'y' { [1; 3] };
        B(width!("ab")): 'x' 'y' { [2; 2] };
    }

    #[test]
    fn distinct_literals_in_type_macros_need_distinct_variants() {
        assert_eq!(SizesContext::new().parse("xyxy").unwrap(), (3, 2));
    }
}
