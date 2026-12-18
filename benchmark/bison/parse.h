/* Called serially, once per complete parse. No per-token FFI. */
size_t ENTRY(const void *data, size_t len, uint64_t *results, size_t capacity, bool strict) {
    if (!capacity) abort();
    input = data;
    length = len;
    pos = result = 0;
#ifdef BEGIN_PARSE
    BEGIN_PARSE
#endif
    int status = yyparse();
#ifdef BYTES
    /* The rejection fixtures must reach EOF on both sides. */
    if (status == 1 && pos == length && yychar == 0) return 0;
#endif
    if (status || pos != length) abort();
#ifdef END_PARSE
    END_PARSE
#else
    results[0] = result;
    return 1;
#endif
}
size_t STATES(void) { return YYNSTATES; }
