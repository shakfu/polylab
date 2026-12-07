/* lambda.c -- untyped lambda calculus interpreter.
 *
 * Syntax:  \x y. body    abstraction (multiple binders allowed)
 *          f a b         application, left-associative
 *          (t)           grouping
 *          42            Church numeral literal
 *          NAME          a definition from DEFS, expanded at parse time
 *
 * Terms are stored with de Bruijn indices, so substitution cannot capture.
 * Reduction is normal order (leftmost-outermost), which finds a normal form
 * whenever one exists.
 *
 * Build: cc -std=c99 -Wall -O2 -o lambda lambda.c
 * Run:   ./lambda                  run the built-in demo
 *        ./lambda 'PLUS 2 3' ...   evaluate each argument
 */
#include <ctype.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define MAX_STEPS 1000000L

typedef enum { VAR, LAM, APP } Kind;

typedef struct Term {
    Kind k;
    int idx;            /* VAR: de Bruijn index */
    struct Term *a, *b; /* LAM: a = body. APP: a = function, b = argument */
} Term;

/* Terms are immutable and shared; memory is never freed (demo program). */
static Term *mk(Kind k, int idx, Term *a, Term *b) {
    Term *t = malloc(sizeof *t);
    if (!t) { perror("malloc"); exit(1); }
    t->k = k; t->idx = idx; t->a = a; t->b = b;
    return t;
}
static Term *var(int i)          { return mk(VAR, i, NULL, NULL); }
static Term *lam(Term *body)     { return mk(LAM, 0, body, NULL); }
static Term *app(Term *f, Term *x) { return mk(APP, 0, f, x); }

/* ---------- substitution and reduction ---------- */

/* Add d to every free variable index >= cutoff c. */
static Term *shift(Term *t, int d, int c) {
    switch (t->k) {
    case VAR: return t->idx >= c ? var(t->idx + d) : t;
    case LAM: return lam(shift(t->a, d, c + 1));
    default:  return app(shift(t->a, d, c), shift(t->b, d, c));
    }
}

/* Replace variable j with s in t. */
static Term *subst(Term *t, int j, Term *s) {
    switch (t->k) {
    case VAR: return t->idx == j ? s : t;
    case LAM: return lam(subst(t->a, j + 1, shift(s, 1, 0)));
    default:  return app(subst(t->a, j, s), subst(t->b, j, s));
    }
}

/* (\. body) arg  ->  body[0 := arg] */
static Term *beta(Term *body, Term *arg) {
    return shift(subst(body, 0, shift(arg, 1, 0)), -1, 0);
}

/* One normal-order step. Returns NULL if t is in normal form. */
static Term *step(Term *t) {
    Term *r;
    switch (t->k) {
    case VAR: return NULL;
    case LAM: return (r = step(t->a)) ? lam(r) : NULL;
    default:
        if (t->a->k == LAM) return beta(t->a->a, t->b);
        if ((r = step(t->a))) return app(r, t->b);
        if ((r = step(t->b))) return app(t->a, r);
        return NULL;
    }
}

/* Reduce to normal form. *steps receives the count; -1 if the limit hit. */
static Term *normalize(Term *t, long *steps) {
    Term *r;
    for (*steps = 0; *steps < MAX_STEPS; (*steps)++) {
        if (!(r = step(t))) return t;
        t = r;
    }
    *steps = -1;
    return t;
}

/* ---------- printing ---------- */

/* Binder at depth d is named a, b, ..., z, a1, b1, ... */
static void print_name(int d) {
    if (d < 0) { printf("?"); return; }
    putchar('a' + d % 26);
    if (d >= 26) printf("%d", d / 26);
}

static void print_term(Term *t, int depth) {
    switch (t->k) {
    case VAR:
        print_name(depth - 1 - t->idx);
        break;
    case LAM:
        printf("\\");
        print_name(depth++);
        for (t = t->a; t->k == LAM; t = t->a) {   /* merge \a.\b. into \a b. */
            putchar(' ');
            print_name(depth++);
        }
        putchar('.');
        print_term(t, depth);
        break;
    default:
        if (t->a->k == LAM) { putchar('('); print_term(t->a, depth); putchar(')'); }
        else print_term(t->a, depth);
        putchar(' ');
        if (t->b->k == VAR) print_term(t->b, depth);
        else { putchar('('); print_term(t->b, depth); putchar(')'); }
    }
}

/* Church numeral \f x. f (f ... x) -> n, else -1. */
static int church_num(Term *t) {
    int n = 0;
    if (t->k != LAM || t->a->k != LAM) return -1;
    for (t = t->a->a; t->k == APP; t = t->b, n++)
        if (t->a->k != VAR || t->a->idx != 1) return -1;
    return (t->k == VAR && t->idx == 0) ? n : -1;
}

/* Church boolean: \t f.t -> 1, \t f.f -> 0, else -1. */
static int church_bool(Term *t) {
    if (t->k != LAM || t->a->k != LAM || t->a->a->k != VAR) return -1;
    return t->a->a->idx == 1;
}

/* ---------- parser ---------- */

typedef struct { const char *name; const char *src; Term *term; } Def;

static Def DEFS[] = {
    {"I",      "\\x.x", 0},
    {"K",      "\\x y.x", 0},
    {"S",      "\\x y z.x z (y z)", 0},
    {"TRUE",   "\\t f.t", 0},
    {"FALSE",  "\\t f.f", 0},
    {"NOT",    "\\p.p FALSE TRUE", 0},
    {"AND",    "\\p q.p q p", 0},
    {"OR",     "\\p q.p p q", 0},
    {"SUCC",   "\\n f x.f (n f x)", 0},
    {"PLUS",   "\\m n f x.m f (n f x)", 0},
    {"MULT",   "\\m n f.m (n f)", 0},
    {"POW",    "\\b e.e b", 0},
    {"PRED",   "\\n f x.n (\\g h.h (g f)) (\\u.x) (\\u.u)", 0},
    {"SUB",    "\\m n.n PRED m", 0},
    {"ISZERO", "\\n.n (\\x.FALSE) TRUE", 0},
    {"LEQ",    "\\m n.ISZERO (SUB m n)", 0},
    {"PAIR",   "\\a b s.s a b", 0},
    {"FST",    "\\p.p TRUE", 0},
    {"SND",    "\\p.p FALSE", 0},
    {"Y",      "\\f.(\\x.f (x x)) (\\x.f (x x))", 0},
    {"FACT",   "Y (\\r n.ISZERO n 1 (MULT n (r (PRED n))))", 0},
    {"OMEGA",  "(\\x.x x) (\\x.x x)", 0},
};
#define NDEFS (sizeof DEFS / sizeof DEFS[0])

#define MAX_BOUND 256
#define MAX_IDENT 64

static const char *src;              /* cursor into input */
static char bound[MAX_BOUND][MAX_IDENT]; /* names of enclosing binders */
static int nbound;

static void fail(const char *msg) {
    fprintf(stderr, "parse error: %s at \"%s\"\n", msg, src);
    exit(1);
}

static void skip_ws(void) { while (isspace((unsigned char)*src)) src++; }

static int is_ident(char c) { return isalnum((unsigned char)c) || c == '_'; }

static void read_ident(char *out) {
    int n = 0;
    skip_ws();
    if (!is_ident(*src)) fail("expected identifier");
    while (is_ident(*src)) {
        if (n == MAX_IDENT - 1) fail("identifier too long");
        out[n++] = *src++;
    }
    out[n] = '\0';
}

static Term *parse_term(void);

static Term *numeral(long n) {
    Term *body = var(0);
    while (n-- > 0) body = app(var(1), body);
    return lam(lam(body));
}

static Term *lookup(const char *name) {
    int i;
    for (i = nbound - 1; i >= 0; i--)     /* innermost binder wins */
        if (strcmp(bound[i], name) == 0) return var(nbound - 1 - i);
    for (i = 0; i < (int)NDEFS; i++)      /* definitions are closed terms */
        if (DEFS[i].term && strcmp(DEFS[i].name, name) == 0) return DEFS[i].term;
    fprintf(stderr, "unbound identifier: %s\n", name);
    exit(1);
}

/* atom := ident | numeral | '(' term ')'   Returns NULL if no atom here. */
static Term *parse_atom(void) {
    char id[MAX_IDENT];
    skip_ws();
    if (*src == '(') {
        Term *t;
        src++;
        t = parse_term();
        skip_ws();
        if (*src != ')') fail("expected ')'");
        src++;
        return t;
    }
    if (isdigit((unsigned char)*src)) {
        char *end;
        long n = strtol(src, &end, 10);
        if (n > 10000) fail("numeral too large");
        src = end;
        return numeral(n);
    }
    if (is_ident(*src)) { read_ident(id); return lookup(id); }
    return NULL;
}

/* term := '\' ident+ '.' term | atom+ */
static Term *parse_term(void) {
    Term *t, *x;
    skip_ws();
    if (*src == '\\') {
        int n = 0;
        src++;
        do {
            if (nbound == MAX_BOUND) fail("too many nested binders");
            read_ident(bound[nbound++]);
            n++;
            skip_ws();
        } while (*src != '.');
        src++;
        t = parse_term();
        while (n--) { t = lam(t); nbound--; }
        return t;
    }
    if (!(t = parse_atom())) fail("expected term");
    for (;;) {
        skip_ws();
        if (*src == '\\') return app(t, parse_term()); /* trailing lambda */
        if (!(x = parse_atom())) return t;
        t = app(t, x);
    }
}

static Term *parse(const char *s) {
    Term *t;
    src = s;
    nbound = 0;
    t = parse_term();
    skip_ws();
    if (*src) fail("unexpected input");
    return t;
}

/* ---------- driver ---------- */

static void eval(const char *s) {
    long steps;
    int n, b;
    Term *t = normalize(parse(s), &steps);

    printf("%-24s => ", s);
    if (steps < 0) {
        printf("no normal form within %ld steps\n", MAX_STEPS);
        return;
    }
    print_term(t, 0);
    if ((n = church_num(t)) == 0) printf("   [0 | false]"); /* same term */
    else if (n > 0) printf("   [%d]", n);
    else if ((b = church_bool(t)) >= 0) printf("   [%s]", b ? "true" : "false");
    printf("   (%ld steps)\n", steps);
}

int main(int argc, char **argv) {
    static const char *demo[] = {
        "S K K",           /* SKK = I */
        "NOT TRUE",
        "AND TRUE FALSE",
        "OR FALSE TRUE",
        "SUCC 2",
        "PLUS 2 3",
        "MULT 3 4",
        "POW 2 3",
        "PRED 5",
        "SUB 7 3",
        "LEQ 2 5",
        "SND (PAIR 1 2)",
        "FACT 3",
        "FACT 4",
        "K I OMEGA",       /* normal order discards the divergent argument */
        "OMEGA",           /* no normal form */
    };
    int i;

    for (i = 0; i < (int)NDEFS; i++) DEFS[i].term = parse(DEFS[i].src);

    if (argc > 1)
        for (i = 1; i < argc; i++) eval(argv[i]);
    else
        for (i = 0; i < (int)(sizeof demo / sizeof demo[0]); i++) eval(demo[i]);
    return 0;
}
