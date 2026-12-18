%code {
#include "ast.h"
}
%left plus minus
%left star slash
%%
Module: Items { result = fold(0, NODE($1), 31); destroy(NODE($1)); };
Items: Item | Items Item { $$ = append($1, $2); };
Item: kw_fn ident lparen Params rparen Ret Block { $$ = make('F', $2, $4, $6, $7); }
    | kw_raw lbracket Raw rbracket semi { $$ = make('R', 0, $3, 0, 0); };
Raw: Any { $$ = make('W', $1, 0, 0, 0); } | Raw Any { $$ = append($1, make('W', $2, 0, 0, 0)); };
Any: kw_fn | kw_let | kw_if | kw_else | kw_return | kw_raw | ident | str_lit
    | int_lit | lparen | rparen | lbrace | rbrace | lbracket | comma | semi
    | colon | arrow | eq | plus | minus | star | slash;
Ret: %empty { $$ = 0; } | arrow ident { $$ = make('N', $2, 0, 0, 0); };
Params: %empty { $$ = 0; } | ParamList;
ParamList: Param | ParamList comma Param { $$ = append($1, $3); };
Param: ident colon ident { $$ = make('P', $1, make('N', $3, 0, 0, 0), 0, 0); };
Block: lbrace Statements rbrace { $$ = $2; };
Statements: %empty { $$ = 0; } | Statements Stmt { $$ = append($1, $2); };
Stmt: kw_let ident Annotation eq Expr semi { $$ = make('L', $2, $3, $5, 0); }
    | kw_return MaybeExpr semi { $$ = make('T', 0, $2, 0, 0); }
    | kw_if Expr Block Else { $$ = make('I', 0, $2, $3, $4); }
    | Expr semi { $$ = make('E', 0, $1, 0, 0); };
Annotation: %empty { $$ = 0; } | colon ident { $$ = make('N', $2, 0, 0, 0); };
MaybeExpr: %empty { $$ = 0; } | Expr;
Else: %empty { $$ = 0; } | kw_else Block { $$ = $2; };
Args: %empty { $$ = 0; } | ExprList;
ExprList: Expr | ExprList comma Expr { $$ = append($1, $3); };
Expr: Expr plus Expr { $$ = make('B', '+', $1, $3, 0); }
    | Expr minus Expr { $$ = make('B', '-', $1, $3, 0); }
    | Expr star Expr { $$ = make('B', '*', $1, $3, 0); }
    | Expr slash Expr { $$ = make('B', '/', $1, $3, 0); }
    | ident lparen Args rparen { $$ = make('C', $1, $3, 0, 0); }
    | ident { $$ = make('N', $1, 0, 0, 0); }
    | str_lit { $$ = make('S', $1, 0, 0, 0); }
    | int_lit { $$ = make('V', $1, 0, 0, 0); }
    | lparen Expr rparen { $$ = $2; };
