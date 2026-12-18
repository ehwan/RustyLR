%glr-parser
%expect 2
%expect-rr 2
%code {
#include "alternatives.h"
#define STR(x) ((const char *)(uintptr_t)(x))
static bool check_types;
static const char *types[64];
static size_t type_count;
#define BEGIN_PARSE check_types = strict; type_count = 0;
static bool is_type(const char *s) {
    for (size_t i = 0; i < type_count; ++i)
        if (!strcmp(types[i], s)) return true;
    return false;
}
static uint64_t hash_name(const char *s) {
    uint64_t h = 0;
    while (*s) h = h * 7 + (unsigned char)*s++;
    return h;
}
}
%left plus
%left star
%%
Program: Statements { result = $1; };
Statements: Stmt | Statements Stmt { $$ = combine($1, $2); };
Stmt: kw_typedef ident semi %merge <join> {
        if (type_count == 64) abort();
        types[type_count++] = STR($2);
        $$ = one(strlen(STR($2)) + 1001);
    }
    | TypeName star ident semi %merge <join> {
        $$ = one(strlen(STR($1)) * 17 + strlen(STR($3)) + 2002);
    }
    | Expr semi %merge <join> { $$ = one($1 + 3003); };
TypeName: ident %?{ !check_types || is_type(STR($1)) } { $$ = $1; };
Expr: Expr plus Expr { $$ = $1 + $3 + 1; }
    | Expr star Expr { $$ = $1 * $3 + 3; }
    | lparen TypeName rparen Expr { $$ = strlen(STR($2)) * 13 + $4; }
    | lparen Expr rparen { $$ = $2; }
    | ident %?{ !check_types || !is_type(STR($1)) } { $$ = hash_name(STR($1)); }
    | int_lit;
