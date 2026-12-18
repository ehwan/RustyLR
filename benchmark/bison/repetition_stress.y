%%
Start: tag_vtp Items { result = $2; }
     | tag_utp PlainItems { result = 1001; }
     | tag_uts MaybeItems { result = 1002; }
     | tag_unp Plains { result = 1003; }
     | tag_uns MaybePlains { result = 1004; }
     | tag_usep Separated { result = 1005; }
     | tag_uact CountedList
     | tag_ntp Wrapped { result = $2; }
     | tag_sept SepItems { result = $2; }
     | tag_sepnt MaybeSepWrap { result = $2; }
     | tag_opt Entries { result = $2; }
     | tag_chain Chains { result = $2; };
Items: item | Items item { $$ = $1 + $2; };
PlainItems: item | PlainItems item;
MaybeItems: %empty | MaybeItems item;
Plain: lparen item rparen;
Plains: Plain | Plains Plain;
MaybePlains: %empty | MaybePlains Plain;
Separated: Plain | Separated comma Plain;
Counted: lparen item rparen { ++result; };
CountedList: Counted | CountedList Counted;
Wrap: lparen item rparen { $$ = $2 + 1; } | num;
Wrapped: Wrap | Wrapped Wrap { $$ = $1 + $2; };
SepItems: item | SepItems comma item { $$ = $1 + $3; };
MaybeSepWrap: %empty { $$ = 0; } | SepWrap;
SepWrap: Wrap | SepWrap comma Wrap { $$ = $1 + $3; };
Entries: Entry | Entries Entry { $$ = $1 + $2; };
Entry: item A B { $$ = $1 + $2 + $3; };
A: %empty { $$ = 0; } | opt_a { $$ = 10; };
B: %empty { $$ = 0; } | opt_b { $$ = 100; };
Chains: Chain | Chains Chain { $$ = $1 + $2; };
Chain: kw1 kw2 kw3 kw4 kw5 kw6 { $$ = 6; };
