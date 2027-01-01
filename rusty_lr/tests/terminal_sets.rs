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

macro_rules! empty_set_priority {
    ($module:ident, $mode:ident) => {
        mod $module {
            rusty_lr::lr1! {
                %tokentype char;
                %start S;
                %optimize $mode;
                %allow empty_terminal_set(Missing);
                %allow nonterm_unproductive(Missing);
                %allow nonterm_unproductive(Never);
                %left '!';
                S: Empty 'x' | High 'x' Never | '!' 't' | Win '!' Never
                    | Missing Missing | Missing? 'w';
                Win: %prec '!';
                Empty: ;
                High: %dprec 1;
                Missing: ['x'] - ['x'];
                Never: 't' Never;
            }

            #[test]
            fn empty_set_pruning_keeps_independent_priority_competitors() {
                SContext::new().parse("w").unwrap();
                for input in ["", "x", "xx", "xw", "xt", "!t"] {
                    assert!(SContext::new().parse(input).is_err(), "{input}");
                }
            }
        }
    };
}

empty_set_priority!(unoptimized, none);
empty_set_priority!(optimized, balanced);
