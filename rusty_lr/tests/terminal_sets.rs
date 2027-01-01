#![cfg(feature = "derive")]
#![deny(deprecated)]

rusty_lr::lr1! {
    %tokentype u8;
    %start Difference;
    %start Left;
    %start Right;
    %start Both;
    Difference: [b'a' b'b']-[b'b' b'c'];
    Left: [^b'a' b'b']-[b'b' b'c'];
    Right: [b'a' b'b']-[^b'b' b'c'];
    Both: [^b'a' b'b']-[^b'b' b'c'];
}

#[test]
fn set_difference_obeys_both_complements_for_every_byte() {
    for byte in 0..=u8::MAX {
        let a = matches!(byte, b'a' | b'b');
        let b = matches!(byte, b'b' | b'c');
        assert_eq!(
            DifferenceContext::new().parse([byte]).is_ok(),
            a && !b,
            "{byte}"
        );
        assert_eq!(LeftContext::new().parse([byte]).is_ok(), !a && !b, "{byte}");
        assert_eq!(RightContext::new().parse([byte]).is_ok(), a && b, "{byte}");
        assert_eq!(BothContext::new().parse([byte]).is_ok(), !a && b, "{byte}");
    }
}

mod disjoint {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        %optimize none;
        %allow empty_terminal_set(S);
        S: [b'a']-[^b'b'] | b'x';
    }

    #[test]
    fn an_empty_intersection_never_shadows_the_other_alternative() {
        for byte in 0..=u8::MAX {
            assert_eq!(
                SContext::new().parse([byte]).is_ok(),
                byte == b'x',
                "{byte}"
            );
        }
    }
}
