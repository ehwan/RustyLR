#![cfg(feature = "derive")]

use rusty_lr::parser::{ErrorKind, Report};

mod typed {
    #[derive(Debug, Clone)]
    pub enum Token {
        Number,
        Plus,
    }

    // These names remain available to the grammar.
    pub struct Report;
    pub struct ErrorKind;

    rusty_lr::lr1! {
        %tokentype Token;
        %token number Token::Number;
        %token plus Token::Plus;
        %start S;
        S: number plus number;
    }
}

#[test]
fn standard_error_needs_no_token_display() {
    use typed::Token::*;
    fn parse() -> Result<(), Box<dyn std::error::Error>> {
        typed::SContext::new(()).parse([Plus])?;
        Ok(())
    }
    let _ = (typed::Report, typed::ErrorKind);
    let err = parse()
        .unwrap_err()
        .downcast::<typed::ParseError>()
        .unwrap();
    assert_eq!(err.kind(), ErrorKind::Syntax);
    assert_eq!(err.input_index(), Some(0));
    assert!(matches!(err.term().unwrap().to_term(), Some(Plus)));
    assert!(Report(&*err).to_string().contains("token 0 (plus)"));
    assert!(err.to_string().contains("expected number"));

    let mut ctx = typed::SContext::new(());
    ctx.feed(Number).unwrap();
    let err = ctx.parse([Plus]).unwrap_err();
    assert_eq!(err.kind(), ErrorKind::UnexpectedEof);
    assert_eq!(err.input_index(), Some(2));
    assert!(err.term().unwrap().is_eof());
    assert!(err.to_string().contains("end of input"));
}

mod ambiguous {
    rusty_lr::lr1! {
        %tokentype char;
        %allow reduce_reduce_conflict($);
        %allow reduce_reduce_conflict('x');
        %userdata String;
        %location core::ops::Range<usize>;
        %error String;
        %start S;
        S: Choice+ {
            if !data.is_empty() {
                return Err(format!("reject {}\n{}!", &data[6..], "가".repeat(120)));
            }
        };
        Choice: A | B;
        A: 'x' { data.push('a'); };
        B: 'x' { data.push('b'); };
    }
}

#[test]
fn reporting_keeps_every_branch_and_hides_userdata() {
    let mut ctx = ambiguous::SContext::new("secret".into());
    let error = ctx
        .parse_with_locations([('x', 4..5), ('x', 5..6), ('x', 6..7)])
        .unwrap_err();
    assert_eq!(error.kind(), ErrorKind::Action);
    assert_eq!(error.input_index(), Some(3));
    assert_eq!(error.location(), Some(&(7..7)));
    assert!(error.term().unwrap().is_eof());
    let mut report = Report(error);
    let summary = report.to_string();
    assert_eq!(summary, format!("{report:?}"));
    assert!(summary.contains("… (+7 more rejections)"));
    assert!(!summary.contains('\n'));
    let full = format!("{report:#}");
    let branches = &report.0.as_syntax().unwrap().branch_errors;
    assert_eq!(branches.len(), 8);
    let mut rest = full.as_str();
    for (branch, reason) in branches.iter().zip(report.0.action_errors()) {
        assert!(branch.userdata().starts_with("secret"));
        assert_eq!(branch.reduce_action_error(), Some(reason));
        rest = rest.split_once(reason).unwrap().1;
    }
    assert_eq!(report.0.action_errors().count(), 8);
    for text in [
        summary,
        full,
        report.0.to_string(),
        format!("{:?}", report.0),
        format!("{:#?}", report.0),
    ] {
        assert!(!text.contains("secret"));
    }
    if let rusty_lr::parser::Failure::Syntax(diagnostic) = &mut report.0 {
        diagnostic.branch_errors.truncate(1);
        if let rusty_lr::parser::nondeterministic::ParseErrorBranch::ReduceAction {
            source, ..
        } = &mut diagnostic.branch_errors[0]
        {
            source.clear();
        }
    }
    assert!(report.to_string().ends_with("action rejected"));
}

mod opaque {
    #[derive(Clone)]
    pub enum Token {
        X,
    }
    pub struct Reason;
    #[derive(Clone)]
    pub struct PrivateData;

    rusty_lr::lr1! {
        %tokentype Token;
        %token x Token::X;
        %userdata PrivateData;
        %error Reason;
        %start S;
        S: x { if true { return Err(Reason); } };
    }
}

#[test]
fn report_only_needs_display_on_the_reason() {
    use rusty_lr::parser::{
        Failure,
        nondeterministic::{ParseError, ParseErrorBranch},
    };
    struct Message;
    impl std::fmt::Display for Message {
        fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            f.write_str("rejected")
        }
    }
    let diagnostic = ParseError {
        term: rusty_lr::TerminalSymbol::Terminal(opaque::Token::X),
        location: (),
        input_index: 0,
        branch_errors: (0..8)
            .map(|state| ParseErrorBranch::ReduceAction {
                state,
                source: Message,
                userdata: opaque::PrivateData,
            })
            .collect::<Vec<_>>(),
        expected: None::<Vec<opaque::TerminalClasses>>,
        invalid_context: false,
    };
    let report = Report(Failure::Syntax(diagnostic));
    let _: &dyn std::error::Error = &report;
    let text = report.to_string();
    assert_eq!(text, "token 0 (x) — rejected (+7 more rejections)");
    assert_eq!(report.0.action_errors().count(), 8);
    assert_eq!(format!("{report:#}").matches(": rejected").count(), 8);
}

#[test]
fn inspection_and_display_need_no_payload_formatters() {
    let err = opaque::SContext::new(opaque::PrivateData)
        .parse([opaque::Token::X])
        .err()
        .unwrap();
    assert_eq!(err.kind(), ErrorKind::Action);
    assert_eq!(err.action_errors().count(), 1);
    assert!(err.to_string().contains("action rejected"));
}

mod unit {
    rusty_lr::lr1! {
        %tokentype char;
        %error ();
        %start S;
        S: 'x' { if true { return Err(()); } };
    }
}

#[test]
fn unit_errors_still_support_debug_and_display() {
    let err = unit::SContext::new(()).parse("x").unwrap_err();
    assert!(err.action_errors().copied().eq([()]));
    assert!(format!("{err}").contains("action rejected"));
    assert!(format!("{err:?}").contains("action error"));
}

#[cfg(debug_assertions)]
#[test]
#[should_panic(expected = "reset(data)")]
fn reuse_after_success_suggests_reset() {
    use typed::Token::*;
    let mut ctx = typed::SContext::new(());
    ctx.parse([Number, Plus, Number]).unwrap();
    let _ = ctx.accept();
}

#[cfg(not(debug_assertions))]
#[test]
fn reuse_after_success_or_failure_suggests_reset() {
    use typed::Token::*;
    let mut ctx = typed::SContext::new(());
    for input in [vec![Number, Plus, Number], vec![Plus]] {
        let _ = ctx.parse(input);
        let err = ctx.parse([Number]).unwrap_err();
        assert_eq!(err.kind(), ErrorKind::InvalidContext);
        assert!(err.input_index().is_none() && err.term().is_none() && err.location().is_none());
        assert_eq!(err.action_errors().count(), 0);
        for text in [
            format!("{err}"),
            format!("{err:?}"),
            Report(&err).to_string(),
        ] {
            assert!(text.contains("reset(data)"));
        }
        ctx.reset(());
    }
    ctx.parse([Number, Plus, Number]).unwrap();
}
