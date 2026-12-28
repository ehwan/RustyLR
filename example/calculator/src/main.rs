mod parser_expanded;

use parser_expanded as parser;

fn main() {
    use parser::Token;
    let input = vec![
        Token::Num(1),
        Token::Plus,
        Token::Num(2),
        Token::Star,
        Token::LParen,
        Token::Num(3),
        Token::Plus,
        Token::Num(4),
        Token::RParen,
    ];

    let mut context = parser::EContext::new(0).unwrap();
    let (res, userdata) = context.parse(input).expect("Invalid expression");
    println!("{}", res);
    println!("userdata: {}", userdata);
}

#[cfg(test)]
mod tests {
    use super::*;
    use parser::Token;

    #[test]
    fn test_calculator_success() {
        let input = vec![
            Token::Num(1),
            Token::Plus,
            Token::Num(2),
            Token::Star,
            Token::LParen,
            Token::Num(3),
            Token::Plus,
            Token::Num(4),
            Token::RParen,
        ];

        let mut context = parser::EContext::new(0).unwrap();
        let (res, userdata) = context.parse(input).unwrap();
        assert_eq!(res, 15);
        assert_eq!(userdata, 2);
    }
}
