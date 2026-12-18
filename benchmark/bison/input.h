#include <stdbool.h>
#include <stdint.h>
#include <stddef.h>
#include <stdlib.h>

#ifdef BYTES
static const uint8_t *input;
#else
static const struct token { int kind; uint64_t value; } *input;
#endif
static size_t pos, length;
static uint64_t result;
static void yyerror(const char *message) { (void)message; }

static int yylex(void) {
    if (pos == length) return 0;
#ifdef TRACK
    yylloc.first_column = pos;
    yylloc.last_column = pos + 1;
#endif
#ifdef BYTES
    unsigned c = input[pos++];
    yylval = c;
    return classify(c);
#else
    yylval = input[pos].value;
    return input[pos++].kind;
#endif
}
