%code {
static int classify(unsigned c) { return c >= '0' && c <= '9' ? DIGIT : c; }
static uint64_t divide(uint64_t a, uint64_t b) {
    if (!b || (a == (uint64_t)INT64_MIN && b == UINT64_MAX)) return a;
    return (int64_t)a / (int64_t)b;
}
}
%token DIGIT
%left '+' '-'
%left '*' '/'
%precedence UMINUS
%%
Start: Expr { result = $1; };
WS: %empty | WS ' ';
Digits: DIGIT { $$ = $1 - '0'; }
      | Digits DIGIT { $$ = 10 * $1 + $2 - '0'; };
Number: WS Digits WS { $$ = $2; };
Expr: Number { $$ = $1;
    /* span */
    }
    | WS '(' Expr ')' WS { $$ = $3; }
    | Expr '+' Expr { $$ = $1 + $3; }
    | Expr '-' Expr { $$ = $1 - $3; }
    | Expr '*' Expr { $$ = $1 * $3; }
    | Expr '/' Expr { $$ = divide($1, $3); }
    | WS '-' Expr %prec UMINUS { $$ = -$3; };
