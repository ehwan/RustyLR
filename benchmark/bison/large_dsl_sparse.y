%left pipe
%left kw_or
%left kw_and
%left eqeq neq lt le gt ge kw_is kw_in
%left plus minus
%left star slash percent
%right kw_not
%%
Script: Items { result = $1; };
Items: TopItem | Items TopItem { $$ = $1 * 31 + $2; };
TopItem: SelectStmt semi { $$ = $1 + 11; }
    | InsertStmt semi { $$ = $1 + 13; }
    | UpdateStmt semi { $$ = $1 + 17; }
    | DeleteStmt semi { $$ = $1 + 19; }
    | CreateTableStmt semi { $$ = $1 + 23; }
    | CreateIndexStmt semi { $$ = $1 + 29; }
    | FnDecl { $$ = $1 + 31; }
    | StructDecl { $$ = $1 + 37; }
    | EnumDecl { $$ = $1 + 41; };

SelectStmt: kw_select Distinct Projs From Where Group Having Order Limit
    { $$ = $2 + $3 + $4 + $5 + $6 + $7 + $8 + $9; };
Distinct: %empty { $$ = 0; } | kw_distinct { $$ = 1; };
Projs: Proj | Projs comma Proj { $$ = $1 + $3; };
Proj: star { $$ = 1; } | Expr Alias { $$ = $1 + $2; };
Alias: %empty { $$ = 0; } | kw_as ident { $$ = $2; };
From: %empty { $$ = 0; } | kw_from TableRef Joins { $$ = $2 + $3; };
TableRef: ident Alias { $$ = $1 + $2; }
    | lparen SelectStmt rparen kw_as ident { $$ = $2 + $5; };
Joins: %empty { $$ = 0; } | Joins JoinClause { $$ = $1 + $2; };
JoinClause: JoinKind TableRef kw_on Expr { $$ = $1 + $2 + $4; };
JoinKind: kw_join { $$ = 1; }
    | kw_inner kw_join { $$ = 2; }
    | kw_left kw_join { $$ = 3; }
    | kw_left kw_outer kw_join { $$ = 4; }
    | kw_right kw_join { $$ = 5; }
    | kw_right kw_outer kw_join { $$ = 6; };
Where: %empty { $$ = 0; } | kw_where Expr { $$ = $2 + 101; };
Group: %empty { $$ = 0; } | kw_group kw_by Exprs { $$ = $3 + 202; };
Having: %empty { $$ = 0; } | kw_having Expr { $$ = $2 + 303; };
Order: %empty { $$ = 0; } | kw_order kw_by Orders { $$ = $3 + 404; };
Orders: OrderItem | Orders comma OrderItem { $$ = $1 + $3; };
OrderItem: Expr Direction { $$ = $1 + $2; };
Direction: %empty { $$ = 0; } | kw_asc { $$ = 1; } | kw_desc { $$ = 2; };
Limit: %empty { $$ = 0; } | kw_limit int_lit Offset { $$ = $2 + $3; };
Offset: %empty { $$ = 0; } | kw_offset int_lit { $$ = $2; };

InsertStmt: kw_insert kw_into ident Columns kw_values Rows { $$ = $3 + $4 + $6; };
Columns: %empty { $$ = 0; } | lparen Names rparen { $$ = $2; };
Names: ident { $$ = 1; } | Names comma ident { $$ = $1 + 1; };
Rows: Row | Rows comma Row { $$ = $1 + $3; };
Row: lparen Exprs rparen { $$ = $2; };
UpdateStmt: kw_update ident kw_set Assigns Where { $$ = $2 + $4 + $5; };
Assigns: Assign | Assigns comma Assign { $$ = $1 + $3; };
Assign: ident eq Expr { $$ = $1 + $3; };
DeleteStmt: kw_delete kw_from ident Where { $$ = $3 + $4; };
CreateTableStmt: kw_create kw_table ident lparen Cols rparen { $$ = $3 + $5; };
Cols: Col | Cols comma Col { $$ = $1 + $3; };
Col: ident TypeExpr Constraints { $$ = $1 + $2 + $3; };
Constraints: %empty { $$ = 0; } | Constraints Constraint { $$ = $1 + $2; };
Constraint: kw_primary kw_key { $$ = 1; } | kw_not kw_null { $$ = 2; }
    | kw_unique { $$ = 3; } | kw_default Expr { $$ = $2 + 4; };
CreateIndexStmt: kw_create Unique kw_index ident kw_on ident lparen Names rparen
    { $$ = $2 + $4 + $6 + $8; };
Unique: %empty { $$ = 0; } | kw_unique { $$ = 1; };

FnDecl: kw_fn ident lparen Params rparen Ret Block { $$ = $2 + $4 + $6 + $7; };
Params: %empty { $$ = 0; } | ParamList;
ParamList: Param | ParamList comma Param { $$ = $1 + $3; };
Param: Mut ident colon TypeExpr { $$ = $1 + $2 + $4; };
Mut: %empty { $$ = 0; } | kw_mut { $$ = 1; };
Ret: %empty { $$ = 0; } | arrow TypeExpr { $$ = $2; };
StructDecl: kw_struct ident lbrace Fields rbrace { $$ = $2 + $4; };
Fields: %empty { $$ = 0; } | FieldList;
FieldList: Field | FieldList comma Field { $$ = $1 + $3; };
Field: ident colon TypeExpr { $$ = $1 + $3; };
EnumDecl: kw_enum ident lbrace Variants rbrace { $$ = $2 + $4; };
Variants: Variant | Variants comma Variant { $$ = $1 + $3; };
Variant: ident Payload { $$ = $1 + $2; };
Payload: %empty { $$ = 0; } | lparen Types rparen { $$ = $2; };
Types: TypeExpr | Types comma TypeExpr { $$ = $1 + $3; };
TypeExpr: ident | lbracket TypeExpr semi int_lit rbracket { $$ = $2 + $4; }
    | lparen Types rparen { $$ = $2; };

Block: lbrace Statements rbrace { $$ = $2; };
Statements: %empty { $$ = 1; } | Statements Stmt { $$ = $1 * 13 + $2; };
Stmt: kw_let Mut ident Annotation eq Expr semi { $$ = $2 + $3 + $4 + $6; }
    | kw_if Expr Block ElseBlock { $$ = $2 + $3 + $4; }
    | kw_while Expr Block { $$ = $2 + $3 + 19; }
    | kw_for ident kw_in Expr Block { $$ = $2 + $4 + $5; }
    | kw_match Expr lbrace Arms rbrace { $$ = $2 + $4; }
    | kw_return MaybeExpr semi { $$ = $2 + 47; }
    | Expr semi { $$ = $1 + 7; };
Annotation: %empty { $$ = 0; } | colon TypeExpr { $$ = $2; };
ElseBlock: %empty { $$ = 0; } | kw_else Block { $$ = $2; };
MaybeExpr: %empty { $$ = 0; } | Expr;
Arms: Arm | Arms comma Arm { $$ = $1 + $3; };
Arm: Pattern fat_arrow Expr { $$ = $1 + $3; };
Pattern: ident | int_lit | Pattern pipe Pattern { $$ = $1 + $3; };

Exprs: Expr | Exprs comma Expr { $$ = $1 + $3; };
Args: %empty { $$ = 0; } | Exprs;
Expr: Expr kw_or Expr { $$ = $1 + $3 + 1; }
    | Expr kw_and Expr { $$ = $1 + $3 + 2; }
    | Expr eqeq Expr { $$ = $1 + $3 + 3; }
    | Expr neq Expr { $$ = $1 + $3 + 4; }
    | Expr lt Expr { $$ = $1 + $3 + 5; }
    | Expr le Expr { $$ = $1 + $3 + 6; }
    | Expr gt Expr { $$ = $1 + $3 + 7; }
    | Expr ge Expr { $$ = $1 + $3 + 8; }
    | Expr plus Expr { $$ = $1 + $3; }
    | Expr minus Expr { $$ = $1 - $3; }
    | Expr star Expr { $$ = $1 * $3; }
    | Expr slash Expr { $$ = $3 ? $1 / $3 : $1; }
    | Expr percent Expr { $$ = $3 ? $1 % $3 : $1; }
    | kw_not Expr { $$ = ~$2; }
    | Expr kw_is Not kw_null { $$ = $1 + $3; }
    | Expr kw_in lparen Exprs rparen { $$ = $1 + $4; }
    | kw_case Whens ElseExpr kw_end { $$ = $2 + $3; }
    | Postfix;
Not: %empty { $$ = 0; } | kw_not { $$ = 1; };
Whens: When | Whens When { $$ = $1 + $2; };
When: kw_when Expr kw_then Expr { $$ = $2 + $4; };
ElseExpr: %empty { $$ = 0; } | kw_else Expr { $$ = $2; };
Postfix: Postfix dot ident { $$ = $1 * 7 + $3; }
    | Postfix lbracket Expr rbracket { $$ = $1 + $3 + 3; }
    | Postfix lparen Args rparen { $$ = $1 + $3; } | Atom;
Atom: ident | int_lit | str_lit | kw_true { $$ = 1; }
    | kw_false { $$ = 0; } | kw_null { $$ = 2; }
    | lparen Expr rparen { $$ = $2; }
    | lbracket Args rbracket { $$ = $2 + 5; };
