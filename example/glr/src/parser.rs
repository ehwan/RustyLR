use rusty_lr::lr1;

lr1! {
    %glr;
    %tokentype char;
    %start E;
    %start Number;

    WS0: ' '*;

    Digit(char): ch=['0'-'9'] { ch };

    Number(i32): WS0 Digit+ WS0 { Digit.into_iter().collect::<String>().parse().unwrap() };

    %left '+';
    %left '*';

    E(i32): E '+' e2=E { E + e2 }
    | E '*' e2=E { E * e2 }
    | Number
    ;
}
