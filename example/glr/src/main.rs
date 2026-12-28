pub mod parser;

fn main() -> Result<(), parser::ParseError> {
    let mut context = parser::EContext::with_default_userdata()?;
    let (result, _) = context.parse("1+2*3+4")?;
    println!("1+2*3+4 = {result}");

    let mut context = parser::DifferenceContext::with_default_userdata()?;
    for item in context.parse_all("7-3-1")? {
        let (result, _) = item?;
        println!("7-3-1 = {result}");
    }
    Ok(())
}

#[test]
fn both_groupings() {
    let mut context = parser::DifferenceContext::with_default_userdata().unwrap();
    let results = context.parse_all("7-3-1").unwrap().map(Result::unwrap);
    let mut values: Vec<_> = results.map(|(value, _)| value).collect();
    values.sort_unstable();
    assert_eq!(values, [3, 5]);
}

#[test]
fn test_multiple_start_symbols() {
    for (input, expected) in [("12+34", 46), ("  1 + 2 * 3 * 4 + 5 * 6 + 7 ", 62)] {
        let mut context = parser::EContext::with_default_userdata().unwrap();
        assert!(
            context
                .parse_all(input)
                .unwrap()
                .map(Result::unwrap)
                .eq([(expected, ())])
        );
    }

    let mut number = parser::NumberContext::with_default_userdata().unwrap();
    assert_eq!(number.parse(" 567 ").unwrap().0, 567);
}
