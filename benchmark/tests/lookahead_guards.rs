//! Non-timed checks for the generated wide and scannerless drivers.
use rusty_lr::parser::Parser as _;
use rusty_lr_bench::parsers::{calc_range_loc, json, large_dsl_sparse};
use rusty_lr_bench::tokens::DslToken;

#[test]
fn a_wrong_delimiter_preserves_locations_in_both_drivers() {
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

// Exercise the emitted Rust arrays, including every possible predecessor,
// after the generator and Lean have checked the placement recipe.
#[test]
fn class_continuations_preserve_every_reduction_and_goto() {
    use large_dsl_sparse::Parser;
    use rusty_lr::parser::table::ParserTables as _;
    let direct = Parser::DIRECT.unwrap();
    assert!(!Parser::PLAN_REDUCTIONS && Parser::CLASS_CONTINUATIONS);
    assert!(!Parser::XOR_CONTINUATIONS);
    let tables = Parser::get_tables();
    let n = tables.state_count();
    let stored = direct.gotos.len() / direct.goto_width;
    assert!(stored < n);
    assert_eq!(Parser::BATCH_ACTIONS.len(), n * direct.width);
    assert_eq!(direct.actions.len(), Parser::BATCH_ACTIONS.len());
    for state in stored..n {
        assert!(tables.expected_shift_nonterm(state).next().is_none());
    }
    let mut offsets = vec![None; direct.goto_width * direct.width];
    let mut tested = 0;
    for (i, (&action, &batch)) in direct.actions.iter().zip(Parser::BATCH_ACTIONS).enumerate() {
        let class = i % direct.width;
        assert!(!Parser::plan_reduction(i / direct.width, class));
        if action >> 31 == 0 {
            assert_eq!(action, batch);
            continue;
        }
        assert_eq!(batch >> 31, 1);
        assert_eq!(batch & 255, action & 0xfff);
        assert_eq!((batch >> 25) & 63, (action >> 22) & 511);
        let lhs = (action >> 12 & 0x3ff) as usize;
        let offset = (batch >> 8 & 0x1ffff) as usize;
        let key = lhs * direct.width + class;
        assert_eq!(*offsets[key].get_or_insert(offset), offset);
        for (base, row) in direct.gotos.chunks_exact(direct.goto_width).enumerate() {
            let goto = row[lhs];
            if goto != 0 {
                let next = Parser::BATCH_ACTIONS[(goto as usize & 0x7fff) * direct.width + class];
                assert_eq!(
                    Parser::CONTINUATIONS[base + offset],
                    u64::from(goto) | (u64::from(next) << 16)
                );
                tested += 1;
            }
        }
    }
    assert!(tested > Parser::CONTINUATIONS.len());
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
fn whitespace_stops_preserve_the_callers_expected_tokens() {
    assert!(!json::Parser::PLAN_REDUCTIONS);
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

#[test]
fn repeated_byte_shifts_preserve_the_stack_at_chunk_boundaries() {
    // Include top-level whitespace that terminates at EOF, both byte
    // classes in each order, and transitions back to ordinary dispatch.
    for (head, tail) in [
        ("", "true"),
        ("true", ""),
        ("[", "]"),
        ("[true", ",null]"),
        ("[false,", "true]"),
        ("{", "}"),
        ("{\"a\"", ":0}"),
        ("{\"a\":1", "}"),
    ] {
        let word = format!("{head}\t \r\n  \t{tail}");
        let bytes = word.as_bytes();
        let expected = json::JsonContext::new().parse(bytes).unwrap();
        for i in head.len()..=bytes.len() - tail.len() {
            let mut ctx = json::JsonContext::new();
            ctx.feed_many(&bytes[..i]).unwrap();
            ctx.feed_many(&bytes[i..i]).unwrap();
            assert_eq!(ctx.parse(&bytes[i..]).unwrap(), expected, "{word:?} at {i}");
        }
        let mut ctx = json::JsonContext::new();
        ctx.feed_many(head.as_bytes()).unwrap();
        for b in b"\t ".iter().copied().cycle().take(1025) {
            ctx.feed(b).unwrap();
        }
        let index = head.len() + 1025;
        let error = ctx.clone().feed(0).unwrap_err().into_syntax().unwrap();
        assert_eq!(error.input_index, index);
        assert_eq!(ctx.parse(tail.as_bytes()).unwrap(), expected);
    }
}
