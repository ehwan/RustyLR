#include <string.h>

/* GLR can share semantic values. Keep immutable vectors until yyparse returns.
   These cases deliberately materialize every value, including duplicates. */
typedef struct values {
    struct values *prev;
    size_t n;
    uint64_t v[];
} Values;
static Values *head;
static Values *alloc_values(size_t n) {
    if (n > 1024) abort();
    Values *p = malloc(sizeof(Values) + n * sizeof(uint64_t));
    if (!p) abort();
    p->prev = head;
    head = p;
    p->n = n;
    return p;
}
static uint64_t one(uint64_t v) {
    Values *p = alloc_values(1);
    p->v[0] = v;
    return (uintptr_t)p;
}
static uint64_t join(uint64_t x, uint64_t y) {
    Values *a = (Values *)(uintptr_t)x, *b = (Values *)(uintptr_t)y;
    Values *p = alloc_values(a->n + b->n);
    memcpy(p->v, a->v, a->n * sizeof(uint64_t));
    memcpy(p->v + a->n, b->v, b->n * sizeof(uint64_t));
    return (uintptr_t)p;
}
static uint64_t combine(uint64_t x, uint64_t y) {
    Values *a = (Values *)(uintptr_t)x, *b = (Values *)(uintptr_t)y;
    Values *p = alloc_values(a->n * b->n);
    size_t k = 0;
    for (size_t i = 0; i < a->n; ++i)
        for (size_t j = 0; j < b->n; ++j) {
            uint64_t l = a->v[i], r = b->v[j];
            p->v[k++] = l * 31 + r;
        }
    return (uintptr_t)p;
}
static size_t finish(uint64_t *out, size_t capacity) {
    Values *p = (Values *)(uintptr_t)result;
    size_t n = p->n;
    if (n > capacity) abort();
    memcpy(out, p->v, n * sizeof(uint64_t));
    while (head) {
        Values *prev = head->prev;
        free(head);
        head = prev;
    }
    return n;
}
#define END_PARSE return finish(results, capacity);
