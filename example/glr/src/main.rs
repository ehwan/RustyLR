pub mod parser;

fn main() -> Result<(), parser::ParseError> {
    let mut context = parser::EContext::try_new()?;
    let result = context.parse("1+2*3+4")?;
    println!("1+2*3+4 = {result}");

    let mut context = parser::DifferenceContext::try_new()?;
    for item in context.parse_all("7-3-1")? {
        let result = item?;
        println!("7-3-1 = {result}");
    }
    Ok(())
}

#[test]
fn both_groupings() {
    let mut context = parser::DifferenceContext::default();
    let results = context.parse_all("7-3-1").unwrap().map(Result::unwrap);
    let mut values: Vec<_> = results.collect();
    values.sort_unstable();
    assert_eq!(values, [3, 5]);
}

#[test]
fn test_multiple_start_symbols() {
    for (input, expected) in [("12+34", 46), ("  1 + 2 * 3 * 4 + 5 * 6 + 7 ", 62)] {
        let mut context = parser::EContext::default();
        assert!(
            context
                .parse_all(input)
                .unwrap()
                .map(Result::unwrap)
                .eq([expected])
        );
    }

    let mut number = parser::NumberContext::default();
    assert_eq!(number.parse(" 567 ").unwrap(), 567);
}
