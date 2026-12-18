%token OTHER NONZERO HEX
%code {
/* One token per byte. Keep the literal letters used by keywords and escapes. */
static int classify(unsigned c) {
    if (c >= '1' && c <= '9') return NONZERO;
    if ((c >= 'A' && c <= 'F' && c != 'E') || c == 'c' || c == 'd') return HEX;
    switch (c) {
    case '{': case '}': case '[': case ']': case ':': case ',':
    case '"': case '\\': case '/': case '.': case '-': case '+':
    case '0': case 'E': case 'a': case 'b': case 'e': case 'f':
    case 'l': case 'n': case 'r': case 's': case 't': case 'u':
    case ' ': case '\n': case '\r': case '\t': return c;
    default: return c >= 32 && c != 127 ? OTHER : YYUNDEF;
    }
}
}
%%
Json: Element { result = $1; };
Value: Object { $$ = $1 * 3 + 1; }
     | Array { $$ = $1 * 5 + 3; }
     | String { $$ = $1 * 7 + 5; }
     | Number { $$ = $1 * 11 + 7; }
     | 't' 'r' 'u' 'e' { $$ = 11; }
     | 'f' 'a' 'l' 's' 'e' { $$ = 13; }
     | 'n' 'u' 'l' 'l' { $$ = 17; };
Object: '{' WS '}' { $$ = 1; } | '{' Members '}' { $$ = $2; };
Members: Member | Members ',' Member { $$ = $1 + $3; };
Member: WS String WS ':' Element { $$ = $2 * 13 + $5; };
Array: '[' WS ']' { $$ = 1; } | '[' Elements ']' { $$ = $2; };
Elements: Element | Elements ',' Element { $$ = $1 + $3; };
Element: WS Value WS { $$ = $2; };
String: '"' Characters '"' { $$ = $2; };
Characters: %empty { $$ = 0; } | Characters Character { $$ = $1 + 1; };
Character: '\\' Escape | OTHER | HEX | NONZERO | '0'
         | '{' | '}' | '[' | ']' | ':' | ',' | '/' | '.' | '-' | '+'
         | 'E' | 'a' | 'b' | 'e' | 'f' | 'l' | 'n' | 'r' | 's' | 't' | 'u' | ' ';
Escape: '"' | '\\' | '/' | 'b' | 'f' | 'n' | 'r' | 't' | 'u' Hex Hex Hex Hex;
Hex: Digit | HEX | 'E' | 'a' | 'b' | 'e' | 'f';
Number: Integer Fraction Exponent { $$ = $1 + $2 + $3; };
Integer: Digit { $$ = 1; } | NONZERO Digits { $$ = 1 + $2; }
       | '-' Digit { $$ = 2; } | '-' NONZERO Digits { $$ = 2 + $3; };
Digits: Digit { $$ = 1; } | Digits Digit { $$ = $1 + 1; };
Digit: '0' | NONZERO;
Fraction: %empty { $$ = 0; } | '.' Digits { $$ = $2; };
Exponent: %empty { $$ = 0; } | 'e' Digits { $$ = $2; } | 'E' Digits { $$ = $2; }
        | 'e' '+' Digits { $$ = $3; } | 'e' '-' Digits { $$ = $3; }
        | 'E' '+' Digits { $$ = $3; } | 'E' '-' Digits { $$ = $3; };
WS: %empty | ' ' WS | '\n' WS | '\r' WS | '\t' WS;
