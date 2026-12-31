#![cfg(all(feature = "derive", feature = "source"))]

use rusty_lr::parser::{ErrorKind, Report, SpannedError};
use std::ops::Range;

mod number {
    use super::*;

    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %error SpannedError<&'static str>;
        %start Value;
        Value(u8): digits=['0'-'9']+ {
            digits.into_iter().collect::<String>().parse()
                .map_err(|_| SpannedError::new(@$.clone(), "out of range"))?
        };
    }
}

#[test]
fn action_and_eof_are_independent() {
    let mut ctx = number::ValueContext::new_in((), &std::alloc::System);
    assert_eq!(
        ctx.parse_with_locations([('2', 0..1), ('5', 1..2), ('5', 2..3)])
            .unwrap()
            .0,
        255
    );
    ctx.reset(());
    let input = "256";
    let err = ctx
        .parse_with_locations(input.char_indices().map(|(i, c)| (c, i..i + c.len_utf8())))
        .unwrap_err();
    assert_eq!(err.kind(), ErrorKind::Action);
    assert_eq!(err.location(), Some(&(3..3)));
    let action = err.action_errors().next().unwrap();
    assert_eq!(action.span, 0..3);
    assert_eq!(action.error, "out of range");
    assert_eq!(
        Report(&err).to_string(),
        "token 3 (end of input) — out of range"
    );
    assert_eq!(
        action
            .with_source("input", input)
            .with_label("expected u8")
            .to_string(),
        "error: out of range\n  ┌─ input:1:1\n1 │ 256\n  │ ^^^ expected u8"
    );
}

mod choices {
    use super::*;
    #[derive(Clone, Debug, PartialEq)]
    pub struct Position(pub Range<usize>);
    impl rusty_lr::Location for Position {
        fn join(&self, other: &Self) -> Self {
            Self(self.0.join(&other.0))
        }

        fn empty_after(previous: Option<&Self>) -> Self {
            Self(Range::empty_after(previous.map(|p| &p.0)))
        }
    }

    rusty_lr::lr1! {
        %tokentype char;
        %location Position;
        %error SpannedError<&'static str, Position>;
        %start S;
        %allow reduce_reduce_conflict($);
        S: A | B;
        A: first='가' 'x' { if first == '가' { return Err(SpannedError::new(@first.clone(), "first")); } };
        B: '가' last='x' { if last == 'x' { return Err(SpannedError::new(@last.clone(), "last")); } };
    }
}

#[test]
fn each_rejection_keeps_the_selected_child_location() {
    use choices::Position;
    let input = "가x";
    let tokens = input
        .char_indices()
        .map(|(i, c)| (c, Position(i..i + c.len_utf8())));
    let err = choices::SContext::new(())
        .parse_with_locations(tokens)
        .unwrap_err();
    assert_eq!(err.location(), Some(&Position(4..4)));
    assert_eq!(err.action_errors().count(), 2);
    let mut reasons = Vec::new();
    for action in err.action_errors() {
        let problem = SpannedError::new(action.span.0.clone(), action.error);
        let text = problem.with_source("file", input).to_string();
        reasons.push(action.error);
        match action.error {
            "first" => assert_eq!(text, "error: first\n  ┌─ file:1:1\n1 │ 가x\n  │ ^^"),
            "last" => assert_eq!(text, "error: last\n  ┌─ file:1:3\n1 │ 가x\n  │   ^"),
            _ => panic!(),
        }
    }
    assert!(reasons.contains(&"first") && reasons.contains(&"last"));
}

#[test]
fn lookahead_is_an_explicit_byte_range() {
    let mut ctx = number::ValueContext::new(());
    let error = ctx.parse_with_locations([('x', 4..5)]).unwrap_err();
    assert_eq!(error.input_index(), Some(0));
    let problem = SpannedError::new(error.location().unwrap().clone(), Report(&error));
    assert!(
        problem
            .with_source("file", "    x")
            .to_string()
            .ends_with("\n  ┌─ file:1:5\n1 │     x\n  │     ^")
    );
    let allocation: number::ParseError = rusty_lr::parser::AllocationError.into();
    assert_eq!(allocation.location(), None);
}

fn excerpt(input: &str, span: Range<usize>) -> String {
    SpannedError::new(span, "bad")
        .with_source("file", input)
        .to_string()
}

#[test]
fn display_cells_tabs_and_line_breaks() {
    let prefix = "a\r\n가\t👩‍💻e\u{301}";
    let input = format!("{prefix}😀\r\nend");
    let start = prefix.len();
    assert_eq!(
        excerpt(&input, start..start + 4),
        "error: bad\n  ┌─ file:2:8\n2 │ 가  👩‍💻e\u{301}😀\n  │        ^^"
    );
    assert!(excerpt(&input, start..input.len()).ends_with("^^…"));
    assert!(excerpt("x\ty", 1..2).ends_with("\n1 │ x   y\n  │  ^^^"));
    assert_eq!(excerpt("a\r\nb", 1..2), excerpt("a\r\nb", 2..3));
    assert_eq!(
        excerpt("\n\n\n\n\n\n\n\n\n!\n", 9..10),
        "error: bad\n   ┌─ file:10:1\n10 │ !\n   │ ^"
    );
}

#[test]
fn point_ranges_and_invalid_byte_boundaries() {
    assert_eq!(excerpt("", 0..0), "error: bad\n  ┌─ file:1:1\n1 │ \n  │ ^");
    assert_eq!(
        excerpt("가", 3..3),
        "error: bad\n  ┌─ file:1:3\n1 │ 가\n  │   ^"
    );
    assert_eq!(
        excerpt("a\r\n", 3..3),
        "error: bad\n  ┌─ file:2:1\n2 │ \n  │ ^"
    );
    for range in [1..3, 0..2, Range { start: 3, end: 0 }, 3..4, 0..usize::MAX] {
        assert_eq!(excerpt("가", range), "error: bad");
    }
}

#[test]
fn control_characters_do_not_reach_the_terminal() {
    let problem = SpannedError::new(1..2, "a\nb");
    let text = problem
        .with_source("f\r", "\x1b!")
        .with_label("\twhy")
        .to_string();
    assert_eq!(text, "error: a b\n  ┌─ f :1:2\n1 │ �!\n  │  ^  why");
}

mod quotient {
    use super::*;
    rusty_lr::lr1! {
        %tokentype char;
        %location Range<usize>;
        %error SpannedError<&'static str>;
        %start Quotient;
        Term(i32): d=['0'-'9'] { d.to_digit(10).unwrap() as i32 };
        Checked(i32): d=['0'-'9'] { assert_eq!(@1, 2..3); d.to_digit(10).unwrap() as i32 };
        Quotient(i32)
            : a=Term '/' b=Term {
                if b == 0 { return Err(SpannedError::new(@b, "division by zero")); }
                a / b
            }
            | a=Term '%' b=Checked {
                if b == 0 { return Err(SpannedError::new(@3, "remainder by zero")); }
                a % b
            };
    }
}

#[test]
fn parent_can_report_a_child_after_unit_production_elimination() {
    for input in ["1/0", "1%0"] {
        let tokens = input.char_indices().map(|(i, c)| (c, i..i + c.len_utf8()));
        let err = quotient::QuotientContext::new(())
            .parse_with_locations(tokens)
            .unwrap_err();
        assert_eq!(err.location(), Some(&(3..3)));
        assert_eq!(err.action_errors().next().unwrap().span, 2..3);
    }
}
