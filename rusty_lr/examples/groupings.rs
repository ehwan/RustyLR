//! Compare the results of enumeration, merging and precedence on the same input.
macro_rules! grammar {
    ($name:ident, $($policy:tt)*) => {
        mod $name {
            rusty_lr::lr1! {
                %tokentype char;
                %start Expr;
                $($policy)*

                // Each left grouping can pair with each right grouping.
                Expr(usize)
                    : left=Expr '+' right=Expr { left * right }
                    | 'n' {{ 1 }}
                    ;
            }

            pub(super) fn values(input: &str) -> Vec<usize> {
                ExprContext::default()
                    .parse_all(input)
                    .unwrap()
                    .map(Result::unwrap)
                    .collect()
            }
        }
    };
}

grammar!(enumerate, %allow shift_reduce_conflict('+'););
grammar!(merged,
    %allow shift_reduce_conflict('+');
    %allow recursive_merge(Expr);
    %merge Expr { lhs + rhs };
);
grammar!(left, %left '+';);

fn main() {
    for input in ["n+n+n", "n+n+n+n"] {
        println!("{input}");
        println!("  enumerate {:?}", enumerate::values(input));
        println!("  merge     {:?}", merged::values(input));
        println!("  left      {:?}", left::values(input));
    }
}

#[test]
fn merging_sums_the_multiplicity_of_equal_results() {
    for terms in 1..=7 {
        let input = vec!["n"; terms].join("+");
        let all = enumerate::values(&input);
        assert_eq!(all.len(), [1, 1, 2, 5, 14, 42, 132][terms - 1]);
        assert!(all.iter().all(|&value| value == 1));
        assert_eq!(merged::values(&input), [all.len()]);
        assert_eq!(left::values(&input), [1]);
    }
}
