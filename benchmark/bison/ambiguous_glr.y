%glr-parser
%expect 6
%code {
#include "trees.h"
}
%%
Start: tag_expr Expr { result = $2; }
     | tag_backtrack Segments { result = one($2); };
Expr: Expr plus Expr %merge <join> { $$ = combine($1, $3, '+'); }
    | Expr star Expr %merge <join> { $$ = combine($1, $3, '*'); }
    | num %merge <join> { $$ = one($1); };
Segments: Segment | Segments Segment { $$ = $1 * 31 + $2; };
Segment: Nonempty tok_a tok_b { $$ = $1 * 10 + 1; }
       | Maybe tok_a tok_c { $$ = $1 * 10 + 2; };
Nonempty: tok_a { $$ = 1; } | Nonempty tok_a { $$ = $1 + 1; };
Maybe: %empty { $$ = 0; } | Maybe tok_a { $$ = $1 + 1; };
