pub mod parser_expanded;
use parser_expanded as parser;

fn main() {
    let input = "  1 +  -20 *   (3 + 4 )   ";

    let mut context = parser::EContext::new(0).unwrap();
    let (result, userdata) = context.parse(input).expect("Invalid expression");
    println!("result: {result}");
    println!("userdata: {userdata}");

    context.reset(0).unwrap();
    let error = context
        .parse("1+2**(3+4)")
        .unwrap_err()
        .into_syntax()
        .unwrap();
    eprintln!("error at token {}: {error}", error.input_index);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_calculator_u8_success() {
        let input = "  1 +  -20 *   (3 + 4 )   ";
        let mut context = parser::EContext::new(0).unwrap();
        let (result, _) = context.parse(input).unwrap();
        assert_eq!(result, -139.0);
    }

    #[test]
    fn test_calculator_u8_invalid_input() {
        let error_input = "1+2**(3+4)";
        let mut context = parser::EContext::new(0).unwrap();

        let error = context
            .parse(error_input)
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(error.input_index, 4);
    }
}
