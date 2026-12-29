//! Exercise the unmodified scannerless JSON grammar with real chunk boundaries.

use rusty_lr::parser::semantic_value::SemanticValue;
use rusty_lr_bench::parsers::json::{Data, JsonContext};

#[test]
fn batches_match_incremental_json_at_every_boundary() {
    assert!(Data::HAS_BYTE_RUNS);
    let ws = " \t\r\n".repeat(17);
    let text = "a한🦀".repeat(12);
    let digits = "7".repeat(40);
    let input = format!(
        r#"{}[true,{}false,null,"{}\n\u0001",1{}e-3]{}"#,
        ws, ws, text, digits, ws
    );
    let bytes = input.as_bytes();
    let mut fast = JsonContext::with_default_userdata();
    let mut slow = JsonContext::with_default_userdata();
    // Count UTF-8 bytes and the two escapes according to the grammar.
    let chars = text.len() as u64 + 2;
    let number = digits.len() as u64 + 2; // Leading digit and exponent digit.
    let expected = (
        (11 + 13 + 17 + (chars * 7 + 5) + (number * 11 + 7)) * 5 + 3,
        (),
    );
    assert_eq!(slow.parse(bytes.iter().copied()).unwrap(), expected);
    slow.reset(());
    for &b in bytes {
        slow.feed(b).unwrap();
    }
    assert_eq!(slow.accept().unwrap(), expected);
    assert_eq!(
        fast.parse_all(bytes)
            .unwrap()
            .map(Result::unwrap)
            .collect::<Vec<_>>(),
        [expected]
    );
    for i in 0..=bytes.len() {
        let (prefix, suffix) = bytes.split_at(i);
        fast.reset(());
        slow.reset(());
        fast.feed_many(prefix).unwrap();
        for &b in prefix {
            slow.feed(b).unwrap();
        }
        assert!(fast.state_stack().eq(slow.state_stack()), "split at {i}");
        assert_eq!(fast.parse(suffix).unwrap(), expected);
        let mut bad = prefix.to_vec();
        bad.push(0);
        fast.reset(());
        let error = fast.parse(&bad).unwrap_err();
        let reference = slow.feed(0).unwrap_err();
        let rusty_lr::parser::Failure::Syntax(error) = error else {
            panic!("unexpected allocation failure")
        };
        let rusty_lr::parser::Failure::Syntax(reference) = reference else {
            panic!("unexpected allocation failure")
        };
        assert_eq!(error.input_index, i);
        assert_eq!(error.term, reference.term);
        assert!(error.states().eq(reference.states()), "invalid byte at {i}");
    }
}
