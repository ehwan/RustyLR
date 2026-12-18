%left plus
%left star
%%
Program: Statements { result = $1; };
Statements: Stmt | Statements Stmt { $$ = $1 * 31 + $2; };
Block: %empty { $$ = 7; } | Block Stmt { $$ = $1 * 13 + $2; };
Stmt: kw_let ident eq Expr semi { $$ = $2 * 11 + $4; }
    | kw_return Expr semi { $$ = $2 + 23; }
    | lbrace Block rbrace { $$ = $2; }
    | error semi { $$ = 999; yyerrok; };
Expr: Expr plus Expr { $$ = $1 + $3; }
    | Expr star Expr { $$ = $1 * $3; }
    | lparen Expr rparen { $$ = $2; } | ident | num;
