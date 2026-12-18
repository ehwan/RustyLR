%%
Start: tag_right RightRec { result = $2; } | tag_layered List { result = $2; };
RightRec: item RightRec { $$ = $1 + $2; } | item;
List: L0 | List semi L0 { $$ = $1 + $3; };
L0: L0 op0 L1 { $$ = $1 + $3 + 1; } | L1 { $$ = $1 + 1; };
L1: L1 op1 L2 { $$ = $1 + $3 + 2; } | L2 { $$ = $1 + 2; };
L2: L2 op2 L3 { $$ = $1 + $3 + 3; } | L3 { $$ = $1 + 3; };
L3: L3 op3 L4 { $$ = $1 + $3 + 4; } | L4 { $$ = $1 + 4; };
L4: L4 op4 L5 { $$ = $1 + $3 + 5; } | L5 { $$ = $1 + 5; };
L5: item;
