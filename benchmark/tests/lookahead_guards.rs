//! Non-timed checks for the generated wide and scannerless drivers.
use rusty_lr::parser::Parser as _;
use rusty_lr_bench::parsers::{calc_range_loc, json, large_dsl_sparse};
use rusty_lr_bench::tokens::DslToken;

#[test]
fn a_guarded_delimiter_preserves_locations_in_both_drivers() {
    use calc_range_loc::ExprContext;
    for depth in [0, 1, 20, 200] {
        let input = format!("{}1+2{}", "(".repeat(depth), ")".repeat(depth));
        let items = input.bytes().enumerate().map(|(i, b)| (b, i..i + 1));
        let mut ctx = ExprContext::new();
        for (b, span) in items.clone() {
            ctx.feed_location(b, span).unwrap();
        }
        assert!(!ctx.can_feed(&b')'));
        assert_eq!(ctx.clone().accept().unwrap(), 5);
        assert_eq!(
            ExprContext::new()
                .parse_with_locations(items.clone())
                .unwrap(),
            5
        );
        let span = input.len()..input.len() + 1;
        let extra = items.chain(std::iter::once((b')', span.clone())));
        for failure in [
            ctx.feed_location(b')', span.clone()).unwrap_err(),
            ExprContext::new().parse_with_locations(extra).unwrap_err(),
        ] {
            let error = failure.into_syntax().unwrap();
            assert_eq!(error.input_index, input.len());
            assert_eq!(error.location(), &span);
        }
    }
}

// A guarded reduction is a batch miss. Only a checked continuation
// may recover its rule from the ordinary direct table.
#[test]
fn wide_actions_mask_only_the_guarded_reductions() {
    use large_dsl_sparse::Parser;
    let direct = Parser::DIRECT.unwrap();
    assert!(Parser::PLAN_REDUCTIONS && Parser::XOR_CONTINUATIONS);
    let mut offsets = vec![None; direct.goto_width];
    assert_eq!(Parser::BATCH_ACTIONS.len(), direct.actions.len());
    let mut marked = 0;
    for (i, (&action, &batch)) in direct.actions.iter().zip(Parser::BATCH_ACTIONS).enumerate() {
        let guard = Parser::plan_reduction(i / direct.width, i % direct.width);
        if action >> 31 == 0 {
            assert!(!guard);
            assert_eq!(action, batch);
            continue;
        }
        assert_eq!(batch == 0, guard);
        if !guard {
            let lhs = (action >> 12 & 0x3ff) as usize;
            let offset = (batch >> 12 & 0x3ff) as usize;
            assert_eq!(*offsets[lhs].get_or_insert(offset), offset);
            assert_eq!(batch & !(0x3ff << 12), action & !(0x3ff << 12));
        }
        marked += usize::from(guard);
    }
    assert!(marked > 0);
}

#[test]
fn pending_wide_gotos_report_the_failing_delimiter() {
    use DslToken::*;
    let mut probes = 0;
    for sample in rusty_lr_bench::inputs::large_dsl_sparse_inputs() {
        let mut ctx = large_dsl_sparse::ScriptContext::new();
        for (i, &token) in sample.data.iter().take(180).enumerate() {
            for close in [RParen, RBracket, From, Semi, End, Else, Comma, As] {
                let viable = ctx.can_feed(&close);
                let result = ctx.clone().feed(close);
                assert_eq!(result.is_ok(), viable, "{} at {i}, {close:?}", sample.name);
                if let Err(failure) = result {
                    let error = failure.into_syntax().unwrap();
                    assert_eq!(error.input_index, i);
                    assert!(error.expected_token_str().is_some());
                    probes += 1;
                }
            }
            ctx.feed(token).unwrap();
        }
    }
    assert!(probes > 0);
}

#[test]
fn a_widened_whitespace_stop_still_checks_the_caller() {
    for (head, good, bad) in [
        ("[true", "]", "}"),
        ("{\"k\":true", "}", "]"),
        ("[", "3]", ":"),
    ] {
        for depth in [1, 4, 127] {
            let prefix = format!("{head}{}", " \r\n\t".repeat(depth));
            let mut ctx = json::JsonContext::new();
            ctx.feed_many(prefix.as_bytes()).unwrap();
            let expected: Vec<_> = ctx.expected_token_str().0.collect();
            assert!(!ctx.can_feed(&bad.as_bytes()[0]));
            let good_word = format!("{prefix}{good}");
            assert!(json::JsonContext::new().parse(good_word.as_bytes()).is_ok());
            let bad_word = format!("{prefix}{bad}");
            for failure in [
                ctx.feed(bad.as_bytes()[0]).unwrap_err(),
                json::JsonContext::new()
                    .parse(bad_word.as_bytes())
                    .unwrap_err(),
                json::JsonContext::new()
                    .parse(bad_word.bytes())
                    .unwrap_err(),
            ] {
                let error = failure.into_syntax().unwrap();
                assert_eq!(error.input_index, prefix.len());
                assert_eq!(
                    error.expected_token_str().unwrap().collect::<Vec<_>>(),
                    expected
                );
            }
        }
    }
}
