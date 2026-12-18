#include <string.h>

/* Different GLR paths can present the same subtree multiple times to %merge.
   Identify a grouping by its preorder shape (0 leaf, 1 branch). The fixed
   infix stream determines the labels. Equal values with different shapes
   must survive. Our largest expression has eight operands, hence 15 bits. */
typedef struct { uint64_t value; unsigned shape; } Tree;
typedef struct trees {
    struct trees *prev;
    size_t n;
    unsigned bits;
    Tree items[];
} Trees;
static Trees *head;
static Trees *create(size_t n, unsigned bits) {
    if (bits > 15 || n > 2048) abort();
    Trees *p = malloc(sizeof(Trees) + n * sizeof(Tree));
    if (!p) abort();
    p->prev = head;
    head = p;
    p->bits = bits;
    p->n = n;
    return p;
}
static uint64_t one(uint64_t v) {
    Trees *p = create(1, 1);
    p->items[0] = (Tree){v, 0};
    return (uintptr_t)p;
}
static uint64_t join(uint64_t x, uint64_t y) {
    Trees *a = (Trees *)(uintptr_t)x, *b = (Trees *)(uintptr_t)y;
    if (a->bits != b->bits) abort();
    Trees *p = create(a->n + b->n, a->bits);
    static bool seen[1 << 15];
    memcpy(p->items, a->items, a->n * sizeof(Tree));
    p->n = a->n;
    for (size_t i = 0; i < a->n; ++i) seen[a->items[i].shape] = true;
    for (size_t i = 0; i < b->n; ++i)
        if (!seen[b->items[i].shape]) p->items[p->n++] = b->items[i];
    for (size_t i = 0; i < a->n; ++i) seen[a->items[i].shape] = false;
    return (uintptr_t)p;
}
static uint64_t combine(uint64_t x, uint64_t y, char op) {
    Trees *a = (Trees *)(uintptr_t)x, *b = (Trees *)(uintptr_t)y;
    Trees *p = create(a->n * b->n, a->bits + b->bits + 1);
    size_t k = 0;
    for (size_t i = 0; i < a->n; ++i)
        for (size_t j = 0; j < b->n; ++j) {
            Tree l = a->items[i], r = b->items[j];
            uint64_t v = op == '+' ? l.value + r.value + 1 : l.value * r.value + 3;
            unsigned shape = 1 | (l.shape << 1) | (r.shape << (1 + a->bits));
            p->items[k++] = (Tree){v, shape};
        }
    return (uintptr_t)p;
}
static size_t finish(uint64_t *out, size_t capacity) {
    Trees *p = (Trees *)(uintptr_t)result;
    size_t n = p->n;
    if (n > capacity) abort();
    for (size_t i = 0; i < n; ++i) out[i] = p->items[i].value;
    while (head) {
        Trees *prev = head->prev;
        free(head);
        head = prev;
    }
    return n;
}
#define END_PARSE return finish(results, capacity);
