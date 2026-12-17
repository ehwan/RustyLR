pub mod parser;

fn main() {
    let mut context = parser::EContext::with_default_userdata();

    let input = "1+2*3+4";
    for ch in input.chars() {
        println!("feed: {}, possible: {}", ch, context.can_feed(&ch));
        match context.feed(ch) {
            Ok(()) => {
                println!("checkpoints: {}", context.checkpoint_count());
            }
            Err(e) => {
                println!("Error: {}", e);
                return;
            }
        }
        context.debug_check();
    }
    let result = match context.accept() {
        Ok((result, _)) => result,
        Err(e) => {
            println!("Error: {}", e);
            return;
        }
    };
    println!("Result: {}", result);

    let mut context = parser::DifferenceContext::with_default_userdata();
    for ch in "7-3-1".chars() {
        context.feed(ch).unwrap();
    }
    for (result, _) in context.accept_all().unwrap() {
        println!("7-3-1 = {result}");
    }
}

#[test]
fn both_groupings() {
    let mut context = parser::DifferenceContext::with_default_userdata();
    for ch in "7-3-1".chars() {
        context.feed(ch).unwrap();
    }
    let mut results: Vec<_> = context.accept_all().unwrap().map(|p| p.0).collect();
    results.sort_unstable();
    assert_eq!(results, [3, 5]);
}

#[test]
fn test_multiple_start_symbols() {
    for (input, expected) in [("12+34", 46), ("  1 + 2 * 3 * 4 + 5 * 6 + 7 ", 62)] {
        let mut context = parser::EContext::with_default_userdata();
        for ch in input.chars() {
            context.feed(ch).unwrap();
            context.debug_check();
        }
        assert_eq!(
            context.accept_all().unwrap().collect::<Vec<_>>(),
            [(expected, ())]
        );
    }

    let mut number = parser::NumberContext::with_default_userdata();
    for ch in " 567 ".chars() {
        number.feed(ch).unwrap();
    }
    assert_eq!(number.accept().unwrap().0, 567);
}
