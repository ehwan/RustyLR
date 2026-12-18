%left plus minus
%left star slash
%%
Program: Items { result = $1; };
Items: Item | Items Item { $$ = $1 * 31 + $2; };
Item: create or_kw replace table ident lparen Columns rparen semi { $$ = $5 * 17 + $7 + 101; }
    | drop_kw if_kw exists view ident semi { $$ = $5 * 19 + 202; }
    | Attrs pub_kw async_kw unsafe_kw fn_kw ident lparen Params rparen Ret Block
        { $$ = $6 + $1 + $8 + $10 + $11 + 303; }
    | Pub Async Unsafe fn_kw ident lparen Params rparen Ret Block
        { $$ = $5 + $1 + $2 + $3 + $7 + $9 + $10 + 404; };
Pub: %empty { $$ = 0; } | pub_kw { $$ = 1; };
Async: %empty { $$ = 0; } | async_kw { $$ = 2; };
Unsafe: %empty { $$ = 0; } | unsafe_kw { $$ = 4; };
Ret: %empty { $$ = 0; } | arrow ty { $$ = $2; };
Attrs: Attr | Attrs Attr { $$ = $1 + $2; };
Attr: hash lbracket ident rbracket { $$ = $3 + 7; };
Columns: Column | Columns comma Column { $$ = $1 + $3; };
Column: ident colon ty { $$ = $1 * 3 + $3; };
Params: %empty { $$ = 0; } | ParamList;
ParamList: Param | ParamList comma Param { $$ = $1 + $3; };
Param: ident colon ty { $$ = $1 * 5 + $3; };
Block: lbrace Statements rbrace { $$ = $2; };
Statements: %empty { $$ = 1; } | Statements Stmt { $$ = $1 * 13 + $2; };
Stmt: let_kw Mut ident Annotation eq Expr semi { $$ = $3 + $2 + $4 + $6; }
    | return_kw MaybeExpr semi { $$ = $2 + 53; }
    | if_kw Expr Block Else { $$ = $2 + $3 + $4 + 71; }
    | Expr semi { $$ = $1 + 11; }
    | Block { $$ = $1 + 23; };
Mut: %empty { $$ = 0; } | mut_kw { $$ = 1; };
Annotation: %empty { $$ = 0; } | colon ty { $$ = $2; };
MaybeExpr: %empty { $$ = 0; } | Expr;
Else: %empty { $$ = 0; } | else_kw Block { $$ = $2; };
Args: %empty { $$ = 0; } | ArgList;
ArgList: Expr | ArgList comma Expr { $$ = $1 + $3; };
Expr: Expr plus Expr { $$ = $1 + $3; }
    | Expr minus Expr { $$ = $1 - $3; }
    | Expr star Expr { $$ = $1 * $3; }
    | Expr slash Expr { $$ = $3 ? $1 / $3 : $1; }
    | ident lparen Args rparen { $$ = $1 * 29 + $3; }
    | ident | int_lit | lparen Expr rparen { $$ = $2; };
