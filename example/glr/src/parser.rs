use rusty_lr::lr1;

lr1! {
    %tokentype char;
    %start E;
    %start Number;
    %start Difference;
    %allow shift_reduce_conflict('-');

    WS0: ' '*;

    Digit(char): ch=['0'-'9'] { ch };

    Number(i32): WS0 Digit+ WS0 { Digit.into_iter().collect::<String>().parse().unwrap() };

    %left '+';
    %left '*';

    // Both groupings of a subtraction chain are intentional.
    Difference(i32): a=Difference '-' b=Difference { a - b } | Number;

    E(i32): E '+' e2=E { E + e2 }
    | E '*' e2=E { E * e2 }
    | Number
    ;
}
