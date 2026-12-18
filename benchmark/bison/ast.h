#include <string.h>

/* A native C tree. Names borrow the prebuilt input. Siblings form the
   statement, argument, parameter and item lists in source order. */
typedef struct node {
    uint64_t kind, value;
    struct node *a, *b, *c, *next, *tail;
} Node;
#define NODE(x) ((Node *)(uintptr_t)(x))
#define LEN(x) ((x) ? strlen((const char *)(uintptr_t)(x)) : 0)

static uint64_t make(char kind, uint64_t value, uint64_t a, uint64_t b, uint64_t c) {
    Node *p = malloc(sizeof(Node));
    if (!p) abort();
    *p = (Node){kind, value, NODE(a), NODE(b), NODE(c), NULL, p};
    return (uintptr_t)p;
}
static uint64_t append(uint64_t list, uint64_t item) {
    if (!list) return item;
    NODE(list)->tail->next = NODE(item);
    NODE(list)->tail = NODE(item);
    return list;
}
static uint64_t checksum(Node *p);
static uint64_t fold(uint64_t h, Node *list, uint64_t factor) {
    for (; list; list = list->next) h = h * factor + checksum(list);
    return h;
}
static uint64_t checksum(Node *p) {
    if (!p) return 0;
    uint64_t x = p->value;
    switch (p->kind) {
    case 'F': {
        uint64_t h = LEN(x);
        for (Node *q = p->a; q; q = q->next)
            h = h * 31 + LEN(q->value) + LEN(q->a->value);
        if (p->b) h = h * 31 + LEN(p->b->value);
        return fold(h, p->c, 31);
    }
    case 'R': return fold(0, p->a, 1) * 97;
    case 'L': return LEN(x) + (p->a ? LEN(p->a->value) : 0) + checksum(p->b);
    case 'T': return 17 + checksum(p->a);
    case 'I': return fold(fold(checksum(p->a) + 29, p->b, 13), p->c, 17);
    case 'E': return 3 + checksum(p->a);
    case 'B': return x + checksum(p->a) * 7 + checksum(p->b) * 11;
    case 'C': return fold(LEN(x), p->a, 19);
    case 'N': return LEN(x) + 5;
    case 'S': return LEN(x) + 9;
    case 'W': return 1;
    default: return x;
    }
}
static void destroy(Node *p) {
    while (p) {
        Node *next = p->next;
        destroy(p->a);
        destroy(p->b);
        destroy(p->c);
        free(p);
        p = next;
    }
}
