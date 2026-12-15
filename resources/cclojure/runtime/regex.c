/* Regular expressions with java.util.regex's syntax and matching rules: a
 * backtracking matcher over UTF-8 text, a character being a code point.
 *
 * Supported: alternation, groups (capturing, (?:…), named (?<n>…), atomic
 * (?>…)), lookahead and lookbehind (bounded), greedy, lazy and possessive
 * quantifiers (* + ? {n} {n,} {n,m}), backreferences (\1, \k<n>), inline
 * flags ((?imsxduU-…) and (?…:X)), anchors (^ $ \A \z \Z \G \b \B), classes
 * with ranges, nesting, intersection (&&) and negation, \d \s \w \h \v \R
 * and their negations, \p{…}/\P{…} (POSIX, java.lang.Character and Unicode
 * general categories), escapes (\t \n \r \f \a \e \0oct \xhh \x{h…} \uhhhh
 * \cX \Q…\E).
 *
 * The pattern is parsed into a tree, compiled into instructions, and run
 * by a backtracking machine with an explicit stack. */
#include "cclj.h"
#include "unicode.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* ----------------------------------------------------------- Unicode */

static int range_index(const uint32_t *starts, int n, uint32_t cp) {
  int lo = 0, hi = n - 1;
  while (lo < hi) {
    int mid = (lo + hi + 1) / 2;
    if (starts[mid] <= cp) lo = mid; else hi = mid - 1;
  }
  return lo;
}
int rt_uc_prop(uint32_t cp) { return cp > 0x10FFFF ? 0 : rt_uc_props[range_index(rt_uc_start, RT_UC_N, cp)]; }
int rt_uc_category(uint32_t cp) { return rt_uc_prop(cp) & 31; }
uint32_t rt_uc_lower(uint32_t cp) {
  return cp > 0x10FFFF ? cp : (uint32_t)((int32_t)cp + rt_lc_delta[range_index(rt_lc_start, RT_LC_N, cp)]);
}
uint32_t rt_uc_upper(uint32_t cp) {
  return cp > 0x10FFFF ? cp : (uint32_t)((int32_t)cp + rt_ucase_delta[range_index(rt_ucase_start, RT_UCASE_N, cp)]);
}

/* The upper case of cp, at out; its length. One character but for a few: ß is SS. */
int rt_uc_upper_full(uint32_t cp, uint32_t out[3]) {
  if (cp >= 0xDF)
    for (size_t i = 0; i < sizeof rt_upper_special / sizeof *rt_upper_special && rt_upper_special[i][0] <= cp; i++)
      if (rt_upper_special[i][0] == cp) {
        int n = 0;
        while (n < 3 && rt_upper_special[i][n + 1]) { out[n] = rt_upper_special[i][n + 1]; n++; }
        return n;
      }
  out[0] = rt_uc_upper(cp);
  return 1;
}

/* Character.getType constants */
enum { UNASSIGNED = 0, UPPERCASE_LETTER, LOWERCASE_LETTER, TITLECASE_LETTER, MODIFIER_LETTER, OTHER_LETTER,
       NON_SPACING_MARK, ENCLOSING_MARK, COMBINING_SPACING_MARK, DECIMAL_DIGIT_NUMBER, LETTER_NUMBER,
       OTHER_NUMBER, SPACE_SEPARATOR, LINE_SEPARATOR, PARAGRAPH_SEPARATOR, CONTROL, FORMAT,
       CAT17, PRIVATE_USE, SURROGATE, DASH_PUNCTUATION, START_PUNCTUATION, END_PUNCTUATION,
       CONNECTOR_PUNCTUATION, OTHER_PUNCTUATION, MATH_SYMBOL, CURRENCY_SYMBOL, MODIFIER_SYMBOL,
       OTHER_SYMBOL, INITIAL_QUOTE_PUNCTUATION, FINAL_QUOTE_PUNCTUATION };
#define CAT(c) (1u << (c))
#define CAT_L (CAT(UPPERCASE_LETTER) | CAT(LOWERCASE_LETTER) | CAT(TITLECASE_LETTER) | CAT(MODIFIER_LETTER) | CAT(OTHER_LETTER))
#define CAT_M (CAT(NON_SPACING_MARK) | CAT(ENCLOSING_MARK) | CAT(COMBINING_SPACING_MARK))
#define CAT_N (CAT(DECIMAL_DIGIT_NUMBER) | CAT(LETTER_NUMBER) | CAT(OTHER_NUMBER))
#define CAT_Z (CAT(SPACE_SEPARATOR) | CAT(LINE_SEPARATOR) | CAT(PARAGRAPH_SEPARATOR))
#define CAT_C (CAT(CONTROL) | CAT(FORMAT) | CAT(PRIVATE_USE) | CAT(SURROGATE) | CAT(UNASSIGNED))
#define CAT_P (CAT(DASH_PUNCTUATION) | CAT(START_PUNCTUATION) | CAT(END_PUNCTUATION) | CAT(CONNECTOR_PUNCTUATION) | \
               CAT(OTHER_PUNCTUATION) | CAT(INITIAL_QUOTE_PUNCTUATION) | CAT(FINAL_QUOTE_PUNCTUATION))
#define CAT_S (CAT(MATH_SYMBOL) | CAT(CURRENCY_SYMBOL) | CAT(MODIFIER_SYMBOL) | CAT(OTHER_SYMBOL))

/* ------------------------------------------------------------ UTF-8 */

static inline uint32_t dec(const unsigned char *s, int64_t i, int64_t len, int *n) {
  uint32_t c = s[i];
  if (c < 0x80 || i + 1 >= len) { *n = 1; return c; }
  if (c < 0xE0) { *n = 2; return ((c & 0x1F) << 6) | (s[i + 1] & 0x3F); }
  if (c < 0xF0) { if (i + 2 >= len) { *n = 1; return c; } *n = 3; return ((c & 0x0F) << 12) | ((s[i + 1] & 0x3F) << 6) | (s[i + 2] & 0x3F); }
  if (i + 3 >= len) { *n = 1; return c; }
  *n = 4;
  return ((c & 0x07) << 18) | ((s[i + 1] & 0x3F) << 12) | ((s[i + 2] & 0x3F) << 6) | (s[i + 3] & 0x3F);
}
static inline int64_t back1(const unsigned char *s, int64_t i) {   /* start of the code point before i */
  i--;
  while (i > 0 && (s[i] & 0xC0) == 0x80) i--;
  return i;
}

/* ------------------------------------------------------------ flags */

/* java.util.regex.Pattern's flag values */
enum { F_D = 1, F_I = 2, F_X = 4, F_M = 8, F_LIT = 16, F_S = 32, F_U = 64, F_UU = 256 };

static int flag_bit(uint32_t c) {
  switch (c) {
  case 'i': return F_I; case 'm': return F_M; case 's': return F_S; case 'x': return F_X;
  case 'd': return F_D; case 'u': return F_U; case 'U': return F_UU | F_U;
  }
  return 0;
}

/* -------------------------------------------------- character classes */

/* A class is a tree: ranges and predicates, unions and intersections,
 * each node possibly negated. */
enum { C_RANGE, C_PRED, C_UNION, C_INTER };
enum { P_CAT, P_UPPER, P_LOWER, P_WHITE, P_ALPHA, P_IDEO, P_LETTER_DIGIT, P_JAVA_DIGIT, P_JAVA_LETTER,
       P_JAVA_SPACE, P_WORD_U, P_ANY };
typedef struct CNode { uint8_t kind, neg, pred; uint32_t lo, hi, mask; struct CNode *a, *b; } CNode;

static bool cls_has(const CNode *n, uint32_t c) {
  bool r;
  switch (n->kind) {
  case C_RANGE: r = c >= n->lo && c <= n->hi; break;
  case C_UNION: r = cls_has(n->a, c) || (n->b && cls_has(n->b, c)); break;
  case C_INTER: r = cls_has(n->a, c) && cls_has(n->b, c); break;
  default: {
    int p = rt_uc_prop(c), cat = p & 31;
    switch (n->pred) {
    case P_CAT: r = (n->mask >> cat) & 1; break;
    case P_UPPER: r = (p >> 5) & 1; break;
    case P_LOWER: r = (p >> 6) & 1; break;
    case P_WHITE: r = (p >> 7) & 1; break;
    case P_ALPHA: r = (p >> 8) & 1; break;
    case P_IDEO: r = (p >> 9) & 1; break;
    case P_LETTER_DIGIT: r = ((CAT_L | CAT(DECIMAL_DIGIT_NUMBER)) >> cat) & 1; break;
    case P_JAVA_DIGIT: r = cat == DECIMAL_DIGIT_NUMBER; break;
    case P_JAVA_LETTER: r = (CAT_L >> cat) & 1; break;
    case P_JAVA_SPACE: r = ((CAT_Z >> cat) & 1); break;
    case P_WORD_U: r = ((p >> 8) & 1) || ((CAT_M | CAT(DECIMAL_DIGIT_NUMBER) | CAT(CONNECTOR_PUNCTUATION)) >> cat & 1)
                       || c == 0x200C || c == 0x200D; break;
    default: r = true;
    }
  }
  }
  return n->neg ? !r : r;
}

/* ------------------------------------------------------------ program */

typedef struct Arena { struct Arena *next; _Alignas(16) char data[]; } Arena;

enum { O_CHAR, O_ANY, O_CLASS, O_SPLIT, O_JMP, O_SAVE, O_ASSERT, O_BACKREF, O_LOOK, O_ATOMIC, O_MARK, O_CHECK, O_MATCH };
enum { A_BOL, A_EOL, A_BOLM, A_EOLM, A_BEGIN, A_END, A_WORDB, A_NWORDB, A_PREVEND };
enum { L_AHEAD = 0, L_BEHIND = 1, L_NEG = 2 };
typedef struct { uint8_t op, kind; uint16_t flags; int32_t x, y, a, b; } Inst;

struct ReProg {
  Inst *code; int n, cap;
  CNode **classes; int nclasses, cclasses;
  int ngroups, nregs;
  char **names; int *name_groups; int nnames;
  int lit;            /* the first byte every match starts with, or -1 */
  Arena *keep;        /* the class nodes */
};

/* ------------------------------------------------------------ parser */

enum { N_EMPTY, N_CHAR, N_ANY, N_CLASS, N_CAT, N_ALT, N_REP, N_GROUP, N_NCGROUP, N_LOOK, N_ATOMIC, N_ASSERT, N_BACKREF };
typedef struct Node {
  uint8_t type, lazy, poss, kind;
  uint16_t flags;
  uint32_t c;
  int cls, group, min, max;
  struct Node *a, *b;
} Node;
#define INF (-1)


typedef struct {
  const uint32_t *p;   /* the pattern's code points */
  int n, i;
  int flags;
  int ngroups;
  ReProg *prog;
  Arena *arena;
  jmp_buf err;
  const char *msg;
  int err_at;
  char msgbuf[160];
} P;

static void *palloc(P *p, size_t n) {
  Arena *a = calloc(1, sizeof(Arena) + n);
  if (!a) abort();
  a->next = p->arena; p->arena = a;
  return a->data;
}
static Node *node(P *p, int type) { Node *n = palloc(p, sizeof(Node)); n->type = (uint8_t)type; n->flags = (uint16_t)p->flags; return n; }
static Node *cat2(P *p, Node *a, Node *b) {
  if (!a) return b;
  if (!b) return a;
  Node *n = node(p, N_CAT); n->a = a; n->b = b; return n;
}

static void perr(P *p, const char *msg, int at) {
  p->msg = msg; p->err_at = at;
  longjmp(p->err, 1);
}

static bool more(P *p) { return p->i < p->n; }
static uint32_t peek(P *p) { return p->i < p->n ? p->p[p->i] : 0; }
static uint32_t next(P *p) { return p->i < p->n ? p->p[p->i++] : 0; }

/* in (?x) mode: white space and #-comments between the pattern's tokens */
static void skip_comments(P *p) {
  if (!(p->flags & F_X)) return;
  for (;;) {
    uint32_t c = peek(p);
    if (c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' || c == 0x0B) { p->i++; continue; }
    if (c == '#' && more(p)) { while (more(p) && peek(p) != '\n' && peek(p) != '\r') p->i++; continue; }
    return;
  }
}

static CNode *cnode(P *p, int kind) {
  Arena *a = calloc(1, sizeof(Arena) + sizeof(CNode));
  if (!a) abort();
  a->next = p->prog->keep; p->prog->keep = a;
  CNode *c = (CNode *)a->data;
  c->kind = (uint8_t)kind;
  return c;
}
static CNode *crange(P *p, uint32_t lo, uint32_t hi) { CNode *c = cnode(p, C_RANGE); c->lo = lo; c->hi = hi; return c; }
static CNode *cpred(P *p, int pred, uint32_t mask) { CNode *c = cnode(p, C_PRED); c->pred = (uint8_t)pred; c->mask = mask; return c; }
static CNode *cunion(P *p, CNode *a, CNode *b) {
  if (!a) return b;
  if (!b) return a;
  CNode *c = cnode(p, C_UNION); c->a = a; c->b = b; return c;
}
static CNode *cneg(CNode *c) { c->neg = !c->neg; return c; }
static CNode *cstr(P *p, const char *ranges) {  /* "a-zA-Z_" style */
  CNode *r = NULL;
  for (const char *s = ranges; *s; s++) {
    if (s[1] == '-' && s[2]) { r = cunion(p, r, crange(p, (unsigned char)s[0], (unsigned char)s[2])); s += 2; }
    else r = cunion(p, r, crange(p, (unsigned char)*s, (unsigned char)*s));
  }
  return r;
}

static int add_class(P *p, CNode *c) {
  ReProg *g = p->prog;
  if (g->nclasses == g->cclasses) {
    g->cclasses = g->cclasses ? g->cclasses * 2 : 8;
    g->classes = realloc(g->classes, sizeof(CNode *) * (size_t)g->cclasses);
  }
  g->classes[g->nclasses] = c;
  return g->nclasses++;
}

/* The class of an escape \d \s \w \h \v (and negations), or NULL. */
static CNode *escape_class(P *p, uint32_t e) {
  bool u = p->flags & F_UU;
  CNode *c = NULL;
  switch (e | 0x20) {
  case 'd': c = u ? cpred(p, P_JAVA_DIGIT, 0) : crange(p, '0', '9'); break;
  case 's': c = u ? cpred(p, P_WHITE, 0) : cstr(p, " \t\n\x0B\f\r"); break;
  case 'w': c = u ? cpred(p, P_WORD_U, 0) : cstr(p, "a-zA-Z_0-9"); break;
  case 'h':
    c = cunion(p, cstr(p, " \t"), cunion(p, crange(p, 0xA0, 0xA0), cunion(p, crange(p, 0x1680, 0x1680),
        cunion(p, crange(p, 0x180E, 0x180E), cunion(p, crange(p, 0x2000, 0x200A), cunion(p, crange(p, 0x202F, 0x202F),
        cunion(p, crange(p, 0x205F, 0x205F), crange(p, 0x3000, 0x3000))))))));
    break;
  case 'v':
    c = cunion(p, crange(p, 0x0A, 0x0D), cunion(p, crange(p, 0x85, 0x85), crange(p, 0x2028, 0x2029)));
    break;
  default: return NULL;
  }
  if (e >= 'A' && e <= 'Z') {   /* \D \S \W \H \V: wrap so the negation applies to the whole */
    CNode *w = cnode(p, C_UNION); w->a = c; w->neg = 1; c = w;
  }
  return c;
}

/* \p{name}: POSIX classes, java.lang.Character's, Unicode categories */
static CNode *property(P *p, const char *name, int at) {
  static const struct { const char *n; const char *ranges; } posix[] = {
    {"Lower", "a-z"}, {"Upper", "A-Z"}, {"ASCII", "\x01-\x7f"}, {"Alpha", "a-zA-Z"}, {"Digit", "0-9"},
    {"Alnum", "a-zA-Z0-9"}, {"Punct", "!-/:-@[-`{-~"}, {"Graph", "!-~"}, {"Print", " -~"},
    {"Blank", " \t"}, {"Cntrl", "\x01-\x1f\x7f"}, {"XDigit", "0-9a-fA-F"}, {"Space", " \t\n\x0B\f\r"}, {NULL, NULL}};
  static const struct { const char *n; uint32_t mask; } cats[] = {
    {"L", CAT_L}, {"Lu", CAT(UPPERCASE_LETTER)}, {"Ll", CAT(LOWERCASE_LETTER)}, {"Lt", CAT(TITLECASE_LETTER)},
    {"Lm", CAT(MODIFIER_LETTER)}, {"Lo", CAT(OTHER_LETTER)}, {"M", CAT_M}, {"Mn", CAT(NON_SPACING_MARK)},
    {"Me", CAT(ENCLOSING_MARK)}, {"Mc", CAT(COMBINING_SPACING_MARK)}, {"N", CAT_N}, {"Nd", CAT(DECIMAL_DIGIT_NUMBER)},
    {"Nl", CAT(LETTER_NUMBER)}, {"No", CAT(OTHER_NUMBER)}, {"Z", CAT_Z}, {"Zs", CAT(SPACE_SEPARATOR)},
    {"Zl", CAT(LINE_SEPARATOR)}, {"Zp", CAT(PARAGRAPH_SEPARATOR)}, {"C", CAT_C}, {"Cc", CAT(CONTROL)},
    {"Cf", CAT(FORMAT)}, {"Co", CAT(PRIVATE_USE)}, {"Cs", CAT(SURROGATE)}, {"Cn", CAT(UNASSIGNED)},
    {"P", CAT_P}, {"Pd", CAT(DASH_PUNCTUATION)}, {"Ps", CAT(START_PUNCTUATION)}, {"Pe", CAT(END_PUNCTUATION)},
    {"Pc", CAT(CONNECTOR_PUNCTUATION)}, {"Po", CAT(OTHER_PUNCTUATION)}, {"Pi", CAT(INITIAL_QUOTE_PUNCTUATION)},
    {"Pf", CAT(FINAL_QUOTE_PUNCTUATION)}, {"S", CAT_S}, {"Sm", CAT(MATH_SYMBOL)}, {"Sc", CAT(CURRENCY_SYMBOL)},
    {"Sk", CAT(MODIFIER_SYMBOL)}, {"So", CAT(OTHER_SYMBOL)}, {"LC", CAT(UPPERCASE_LETTER) | CAT(LOWERCASE_LETTER) | CAT(TITLECASE_LETTER)},
    {"LD", CAT_L | CAT(DECIMAL_DIGIT_NUMBER)}, {NULL, 0}};
  static const struct { const char *n; int pred; } java[] = {
    {"javaLowerCase", P_LOWER}, {"javaUpperCase", P_UPPER}, {"javaWhitespace", P_WHITE}, {"javaAlphabetic", P_ALPHA},
    {"javaIdeographic", P_IDEO}, {"javaLetterOrDigit", P_LETTER_DIGIT}, {"javaDigit", P_JAVA_DIGIT},
    {"javaLetter", P_JAVA_LETTER}, {"javaSpaceChar", P_JAVA_SPACE},
    {"IsAlphabetic", P_ALPHA}, {"IsIdeographic", P_IDEO}, {"IsLetter", P_JAVA_LETTER}, {"IsLowercase", P_LOWER},
    {"IsUppercase", P_UPPER}, {"IsWhite_Space", P_WHITE}, {"IsWhiteSpace", P_WHITE}, {"IsDigit", P_JAVA_DIGIT},
    {"IsAll", P_ANY}, {NULL, 0}};
  bool u = p->flags & F_UU;
  for (int i = 0; posix[i].n; i++)
    if (!strcmp(name, posix[i].n) || (!strncmp(name, "Is", 2) && !strcmp(name + 2, posix[i].n) && false)) {
      if (u) {   /* (?U): the Unicode versions */
        if (!strcmp(name, "Lower")) return cpred(p, P_LOWER, 0);
        if (!strcmp(name, "Upper")) return cpred(p, P_UPPER, 0);
        if (!strcmp(name, "Alpha")) return cpred(p, P_ALPHA, 0);
        if (!strcmp(name, "Digit")) return cpred(p, P_JAVA_DIGIT, 0);
        if (!strcmp(name, "Space")) return cpred(p, P_WHITE, 0);
        if (!strcmp(name, "Alnum")) return cunion(p, cpred(p, P_ALPHA, 0), cpred(p, P_JAVA_DIGIT, 0));
      }
      return cstr(p, posix[i].ranges);
    }
  for (int i = 0; java[i].n; i++) if (!strcmp(name, java[i].n)) return cpred(p, java[i].pred, 0);
  const char *cat = name;
  if (!strncmp(cat, "Is", 2)) cat += 2;
  else if (!strncmp(cat, "gc=", 3)) cat += 3;
  else if (!strncmp(cat, "general_category=", 17)) cat += 17;
  for (int i = 0; cats[i].n; i++) if (!strcmp(cat, cats[i].n)) return cpred(p, P_CAT, cats[i].mask);
  if (!strcmp(cat, "Latin") || !strcmp(name, "IsLatin")) return cstr(p, "A-Za-z");  /* approximate */
  snprintf(p->msgbuf, sizeof p->msgbuf, "Unknown character property name {%s}", name);
  perr(p, p->msgbuf, at);
  return NULL;
}

static uint32_t hexval(uint32_t c) {
  if (c >= '0' && c <= '9') return c - '0';
  if (c >= 'a' && c <= 'f') return c - 'a' + 10;
  if (c >= 'A' && c <= 'F') return c - 'A' + 10;
  return 99;
}
static uint32_t hexn(P *p, int k) {
  uint32_t v = 0;
  for (int j = 0; j < k; j++) {
    uint32_t h = hexval(peek(p));
    if (h > 15) perr(p, k == 2 ? "Illegal hexadecimal escape sequence" : "Illegal Unicode escape sequence", p->i);
    v = v * 16 + h; p->i++;
  }
  return v;
}

/* After a backslash: a literal code point (returns it), or a class (*cls),
 * or -1 when the escape is something else (left for the caller). */
static int64_t escape_char(P *p, CNode **cls, bool in_class) {
  int at = p->i;
  uint32_t e = next(p);
  if (!e && p->i > p->n - 0 && at >= p->n) perr(p, "Unexpected internal error", at);
  *cls = NULL;
  switch (e) {
  case 't': return '\t';
  case 'n': return '\n';
  case 'r': return '\r';
  case 'f': return '\f';
  case 'a': return 7;
  case 'e': return 27;
  case '0': {
    uint32_t v = 0; int k = 0;
    while (k < 3 && peek(p) >= '0' && peek(p) <= '7' && (v * 8 + (peek(p) - '0')) <= 0377) { v = v * 8 + (next(p) - '0'); k++; }
    if (!k) perr(p, "Illegal octal escape sequence", p->i);
    return v;
  }
  case 'x':
    if (peek(p) == '{') {
      p->i++;
      uint32_t v = 0; int k = 0;
      while (more(p) && peek(p) != '}') { uint32_t h = hexval(next(p)); if (h > 15) perr(p, "Illegal hexadecimal escape sequence", p->i); v = v * 16 + h; k++; }
      if (!k || next(p) != '}' || v > 0x10FFFF) perr(p, "Illegal hexadecimal escape sequence", p->i);
      return v;
    }
    return hexn(p, 2);
  case 'u': {
    uint32_t v = hexn(p, 4);
    if (v >= 0xD800 && v <= 0xDBFF && peek(p) == '\\' && p->i + 1 < p->n && p->p[p->i + 1] == 'u') {
      int save = p->i;
      p->i += 2;
      uint32_t lo = hexn(p, 4);
      if (lo >= 0xDC00 && lo <= 0xDFFF) return 0x10000 + ((v - 0xD800) << 10) + (lo - 0xDC00);
      p->i = save;
    }
    return v;
  }
  case 'c': {
    if (!more(p)) perr(p, "Illegal control escape sequence", p->i);
    return next(p) ^ 64;
  }
  case 'p': case 'P': {
    char name[64]; int k = 0;
    if (peek(p) == '{') {
      p->i++;
      while (more(p) && peek(p) != '}' && k < 63) name[k++] = (char)next(p);
      if (next(p) != '}') perr(p, "Unclosed character family", p->i);
    } else if (more(p)) name[k++] = (char)next(p);
    else perr(p, "Illegal character family", p->i);
    name[k] = 0;
    CNode *c = property(p, name, p->i - 1);
    if (e == 'P') { CNode *w = cnode(p, C_UNION); w->a = c; w->neg = 1; c = w; }
    *cls = c;
    return -2;
  }
  }
  if ((*cls = escape_class(p, e))) return -2;
  if (e >= '1' && e <= '9') { p->i--; return -1; }
  if ((e >= 'a' && e <= 'z') || (e >= 'A' && e <= 'Z')) {
    if (in_class && e == 'b') perr(p, "Illegal/unsupported escape sequence", p->i - 1);
    p->i--;
    return -1;
  }
  return e;   /* \ before a non-letter: the character itself */
}

static CNode *parse_class(P *p);

/* one item of a class: a char, a range, an escape class, a nested class */
static CNode *class_item(P *p) {
  skip_comments(p);
  uint32_t c = peek(p);
  if (c == '[') { p->i++; return parse_class(p); }
  uint32_t lo;
  if (c == '\\') {
    p->i++;
    if (peek(p) == 'Q') {   /* \Q…\E inside a class: each char */
      p->i++;
      CNode *r = NULL;
      while (more(p) && !(peek(p) == '\\' && p->i + 1 < p->n && p->p[p->i + 1] == 'E')) { uint32_t q = next(p); r = cunion(p, r, crange(p, q, q)); }
      if (more(p)) p->i += 2;
      return r ? r : cnode(p, C_UNION);
    }
    CNode *cls;
    int64_t v = escape_char(p, &cls, true);
    if (v == -2) return cls;
    if (v < 0) perr(p, "Illegal/unsupported escape sequence", p->i);
    lo = (uint32_t)v;
  } else {
    p->i++;
    lo = c;
  }
  skip_comments(p);
  if (peek(p) == '-' && p->i + 1 < p->n && p->p[p->i + 1] != ']' && p->p[p->i + 1] != '[') {
    int at = p->i;
    p->i++;
    skip_comments(p);
    uint32_t hi;
    if (peek(p) == '\\') {
      p->i++;
      CNode *cls;
      int64_t v = escape_char(p, &cls, true);
      if (v < 0) perr(p, "Illegal character range", at);
      hi = (uint32_t)v;
    } else hi = next(p);
    if (hi < lo) perr(p, "Illegal character range", p->i - 1);
    return crange(p, lo, hi);
  }
  return crange(p, lo, lo);
}

/* after '[': the class up to its ']' */
static CNode *parse_class(P *p) {
  int start = p->i - 1;
  bool neg = false;
  if (peek(p) == '^') { neg = true; p->i++; }
  CNode *acc = NULL;        /* the union so far */
  CNode *inter = NULL;      /* the left side of an && */
  bool first = true;
  for (;;) {
    skip_comments(p);
    if (!more(p)) perr(p, "Unclosed character class", p->n - 1);
    uint32_t c = peek(p);
    if (c == ']' && !first) { p->i++; break; }
    if (c == '&' && p->i + 1 < p->n && p->p[p->i + 1] == '&') {
      p->i += 2;
      CNode *left = inter ? (acc ? ({ CNode *x = cnode(p, C_INTER); x->a = inter; x->b = acc; x; }) : inter) : acc;
      inter = left ? left : cnode(p, C_UNION);
      acc = NULL;
      first = false;
      continue;
    }
    acc = cunion(p, acc, class_item(p));
    first = false;
  }
  CNode *r;
  if (inter) {
    if (acc) { r = cnode(p, C_INTER); r->a = inter; r->b = acc; }
    else r = inter;
  } else r = acc ? acc : cnode(p, C_UNION);
  (void)start;
  /* wrap so a negation applies to all of it */
  CNode *w = cnode(p, C_UNION); w->a = r;
  if (neg) w->neg = 1;
  return w;
}

static Node *parse_alt(P *p);

static int parse_int(P *p) {
  int v = 0, k = 0;
  while (peek(p) >= '0' && peek(p) <= '9') { v = v * 10 + (int)(next(p) - '0'); if (v > 100000000) v = 100000000; k++; }
  return k ? v : -1;
}

static int group_by_name(P *p, const char *name) {
  for (int i = 0; i < p->prog->nnames; i++) if (!strcmp(p->prog->names[i], name)) return p->prog->name_groups[i];
  return -1;
}

static void read_name(P *p, char *name, size_t cap) {
  size_t k = 0;
  if (!((peek(p) >= 'a' && peek(p) <= 'z') || (peek(p) >= 'A' && peek(p) <= 'Z')))
    perr(p, "capturing group name does not start with a Latin letter", p->i);
  while (more(p) && peek(p) != '>') {
    uint32_t c = next(p);
    if (!((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')))
      perr(p, "named capturing group is missing trailing '>'", p->i - 1);
    if (k + 1 < cap) name[k++] = (char)c;
  }
  if (next(p) != '>') perr(p, "named capturing group is missing trailing '>'", p->i);
  name[k] = 0;
}

static Node *parse_atom(P *p) {
  skip_comments(p);
  int at = p->i;
  uint32_t c = next(p);
  switch (c) {
  case '(': {
    int saved = p->flags;
    Node *n;
    if (peek(p) == '?') {
      p->i++;
      uint32_t k = next(p);
      if (k == ':') { n = node(p, N_NCGROUP); n->a = parse_alt(p); }
      else if (k == '>') { n = node(p, N_ATOMIC); n->a = parse_alt(p); }
      else if (k == '=' || k == '!') { n = node(p, N_LOOK); n->kind = (uint8_t)(L_AHEAD | (k == '!' ? L_NEG : 0)); n->a = parse_alt(p); }
      else if (k == '<' && (peek(p) == '=' || peek(p) == '!')) {
        uint32_t k2 = next(p);
        n = node(p, N_LOOK); n->kind = (uint8_t)(L_BEHIND | (k2 == '!' ? L_NEG : 0)); n->a = parse_alt(p);
      } else if (k == '<') {
        char name[64];
        read_name(p, name, sizeof name);
        if (group_by_name(p, name) >= 0) {
          snprintf(p->msgbuf, sizeof p->msgbuf, "Named capturing group <%s> is already defined", name);
          perr(p, p->msgbuf, p->i - 1);
        }
        ReProg *g = p->prog;
        g->names = realloc(g->names, sizeof(char *) * (size_t)(g->nnames + 1));
        g->name_groups = realloc(g->name_groups, sizeof(int) * (size_t)(g->nnames + 1));
        g->names[g->nnames] = strdup(name);
        g->name_groups[g->nnames++] = ++p->ngroups;
        n = node(p, N_GROUP); n->group = p->ngroups; n->a = parse_alt(p);
      } else {
        /* inline flags: (?imsx-imsx) or (?imsx-imsx:X) */
        p->i--;
        bool on = true;
        int flags = p->flags;
        for (;;) {
          uint32_t f = next(p);
          if (f == '-') { on = false; continue; }
          if (f == ')') { p->flags = flags; return NULL; }   /* applies to the rest of the group */
          if (f == ':') {
            p->flags = flags;
            n = node(p, N_NCGROUP); n->a = parse_alt(p);
            break;
          }
          int b = flag_bit(f);
          if (!b) perr(p, "Unknown inline modifier", p->i - 1);
          if (on) flags |= b; else flags &= ~b;
        }
      }
    } else {
      n = node(p, N_GROUP); n->group = ++p->ngroups; n->a = parse_alt(p);
    }
    if (next(p) != ')') perr(p, "Unclosed group", p->n);
    p->flags = saved;
    return n;
  }
  case '[': { Node *n = node(p, N_CLASS); n->cls = add_class(p, parse_class(p)); return n; }
  case '.': return node(p, N_ANY);
  case '^': { Node *n = node(p, N_ASSERT); n->kind = (p->flags & F_M) ? A_BOLM : A_BOL; return n; }
  case '$': { Node *n = node(p, N_ASSERT); n->kind = (p->flags & F_M) ? A_EOLM : A_EOL; return n; }
  case '*': case '+': case '?':
    snprintf(p->msgbuf, sizeof p->msgbuf, "Dangling meta character '%c'", (char)c);
    perr(p, p->msgbuf, at);
    return NULL;
  case '\\': {
    if (!more(p)) perr(p, "Unescaped trailing backslash", p->n);
    uint32_t e = peek(p);
    if (e == 'Q') {   /* \Q…\E: literal text */
      p->i++;
      Node *r = NULL;
      while (more(p) && !(peek(p) == '\\' && p->i + 1 < p->n && p->p[p->i + 1] == 'E')) {
        Node *ch = node(p, N_CHAR); ch->c = next(p); r = cat2(p, r, ch);
      }
      if (more(p)) p->i += 2;
      if (r && r->type == N_CAT) r->kind = 1;
      return r ? r : node(p, N_EMPTY);
    }
    if (e == 'E') { p->i++; return node(p, N_EMPTY); }
    CNode *cls;
    int64_t v = escape_char(p, &cls, false);
    if (v == -2) { Node *n = node(p, N_CLASS); n->cls = add_class(p, cls); return n; }
    if (v >= 0) { Node *n = node(p, N_CHAR); n->c = (uint32_t)v; return n; }
    e = next(p);
    Node *n;
    switch (e) {
    case 'b': n = node(p, N_ASSERT); n->kind = A_WORDB; return n;
    case 'B': n = node(p, N_ASSERT); n->kind = A_NWORDB; return n;
    case 'A': n = node(p, N_ASSERT); n->kind = A_BEGIN; return n;
    case 'z': n = node(p, N_ASSERT); n->kind = A_END; return n;
    case 'Z': n = node(p, N_ASSERT); n->kind = A_EOL; n->flags &= (uint16_t)~F_M; return n;
    case 'G': n = node(p, N_ASSERT); n->kind = A_PREVEND; return n;
    case 'R': {   /* \r\n or one of the line break characters, atomically */
      Node *crlf = cat2(p, node(p, N_CHAR), node(p, N_CHAR));
      crlf->a->c = '\r'; crlf->b->c = '\n';
      Node *one = node(p, N_CLASS);
      one->cls = add_class(p, cunion(p, crange(p, 0x0A, 0x0D), cunion(p, crange(p, 0x85, 0x85), crange(p, 0x2028, 0x2029))));
      Node *alt = node(p, N_ALT); alt->a = crlf; alt->b = one;
      Node *at2 = node(p, N_ATOMIC); at2->a = alt;
      return at2;
    }
    case 'k': {
      if (next(p) != '<') perr(p, "\\k is not followed by '<' for named capturing group", p->i - 1);
      char name[64];
      read_name(p, name, sizeof name);
      int g = group_by_name(p, name);
      if (g < 0) {
        snprintf(p->msgbuf, sizeof p->msgbuf, "named capturing group <%s> does not exist", name);
        perr(p, p->msgbuf, p->i - 1);
      }
      n = node(p, N_BACKREF); n->group = g; return n;
    }
    }
    if (e >= '1' && e <= '9') {
      int g = (int)(e - '0');
      /* more digits while the group exists, as Java reads them */
      while (peek(p) >= '0' && peek(p) <= '9' && g * 10 + (int)(peek(p) - '0') <= p->ngroups) g = g * 10 + (int)(next(p) - '0');
      n = node(p, N_BACKREF); n->group = g; return n;
    }
    perr(p, "Illegal/unsupported escape sequence", p->i - 1);
    return NULL;
  }
  default: { Node *n = node(p, N_CHAR); n->c = c; return n; }
  }
}

static Node *parse_quant(P *p, Node *a) {
  {
    skip_comments(p);
    uint32_t c = peek(p);
    int min, max;
    int at = p->i;
    if (c == '*') { min = 0; max = INF; p->i++; }
    else if (c == '+') { min = 1; max = INF; p->i++; }
    else if (c == '?') { min = 0; max = 1; p->i++; }
    else if (c == '{') {
      p->i++;
      min = parse_int(p);
      if (min < 0) perr(p, "Illegal repetition", p->i);
      max = min;
      if (peek(p) == ',') {
        p->i++;
        max = peek(p) == '}' ? INF : parse_int(p);
        if (max == -1 && peek(p) != '}') perr(p, "Unclosed counted closure", p->i);
      }
      if (next(p) != '}') perr(p, "Unclosed counted closure", p->i - 1);
      if (max != INF && max < min) perr(p, "Illegal repetition range", p->i - 1);
    } else return a;
    Node *r = node(p, N_REP);
    r->a = a; r->min = min; r->max = max;
    if (peek(p) == '?') { r->lazy = 1; p->i++; }
    else if (peek(p) == '+') { r->poss = 1; p->i++; }
    return r;
  }
}

static Node *parse_seq(P *p) {
  Node *seq = NULL;
  for (;;) {
    skip_comments(p);
    if (!more(p) || peek(p) == '|' || peek(p) == ')') return seq ? seq : node(p, N_EMPTY);
    Node *a = parse_atom(p);
    if (!a) continue;   /* (?flags) */
    if (a->type == N_CAT && a->kind == 1) { seq = cat2(p, seq, a->a); a = a->b; }
    seq = cat2(p, seq, parse_quant(p, a));
  }
}

static Node *parse_alt(P *p) {
  Node *a = parse_seq(p);
  while (peek(p) == '|' && more(p)) {
    p->i++;
    Node *n = node(p, N_ALT); n->a = a; n->b = parse_seq(p);
    a = n;
  }
  return a;
}

/* ------------------------------------------------------------ compiler */

static int emit(ReProg *g, int op) {
  if (g->n == g->cap) { g->cap = g->cap ? g->cap * 2 : 64; g->code = realloc(g->code, sizeof(Inst) * (size_t)g->cap); }
  memset(&g->code[g->n], 0, sizeof(Inst));
  g->code[g->n].op = (uint8_t)op;
  return g->n++;
}

/* min and max length in code points (max -1: unbounded) */
static void lengths(Node *n, int *mn, int *mx) {
  int a, b, c, d;
  switch (n->type) {
  case N_CHAR: case N_ANY: case N_CLASS: *mn = *mx = 1; return;
  case N_CAT:
    lengths(n->a, &a, &b); lengths(n->b, &c, &d);
    *mn = a + c; *mx = (b < 0 || d < 0) ? -1 : b + d; return;
  case N_ALT:
    lengths(n->a, &a, &b); lengths(n->b, &c, &d);
    *mn = a < c ? a : c; *mx = (b < 0 || d < 0) ? -1 : (b > d ? b : d); return;
  case N_REP:
    lengths(n->a, &a, &b);
    *mn = a * n->min; *mx = (n->max == INF || b < 0) ? (b == 0 ? 0 : -1) : b * n->max; return;
  case N_GROUP: case N_NCGROUP: case N_ATOMIC: lengths(n->a, mn, mx); return;
  case N_BACKREF: *mn = 0; *mx = -1; return;
  default: *mn = *mx = 0;
  }
}

static bool nullable(Node *n) { int a, b; lengths(n, &a, &b); return a == 0; }

static void compile(P *p, Node *n);

static void compile_rep(P *p, Node *n) {
  ReProg *g = p->prog;
  for (int i = 0; i < n->min; i++) compile(p, n->a);
  if (n->max == INF) {
    bool check = nullable(n->a);
    int reg = check ? g->nregs++ : -1;
    int loop = emit(g, O_SPLIT);
    int body = g->n;
    if (check) { int m = emit(g, O_MARK); g->code[m].x = reg; }
    compile(p, n->a);
    int k_at = -1;
    if (check) { k_at = emit(g, O_CHECK); g->code[k_at].x = reg; }
    int j = emit(g, O_JMP); g->code[j].x = loop;
    int end = g->n;
    if (check) g->code[k_at].y = end;
    g->code[loop].x = n->lazy ? end : body;
    g->code[loop].y = n->lazy ? body : end;
  } else {
    int k = n->max - n->min;
    int *splits = malloc(sizeof(int) * (size_t)(k ? k : 1));
    for (int i = 0; i < k; i++) {
      splits[i] = emit(g, O_SPLIT);
      int body = g->n;
      compile(p, n->a);
      g->code[splits[i]].x = body;   /* fixed below for lazy */
    }
    int end = g->n;
    for (int i = 0; i < k; i++) {
      int body = splits[i] + 1;
      g->code[splits[i]].x = n->lazy ? end : body;
      g->code[splits[i]].y = n->lazy ? body : end;
    }
    free(splits);
  }
}

static void compile(P *p, Node *n) {
  ReProg *g = p->prog;
  int i;
  switch (n->type) {
  case N_EMPTY: return;
  case N_CHAR: i = emit(g, O_CHAR); g->code[i].x = (int32_t)n->c; g->code[i].flags = n->flags; return;
  case N_ANY: i = emit(g, O_ANY); g->code[i].flags = n->flags; return;
  case N_CLASS: i = emit(g, O_CLASS); g->code[i].x = n->cls; g->code[i].flags = n->flags; return;
  case N_CAT: compile(p, n->a); compile(p, n->b); return;
  case N_ALT: {
    int s = emit(g, O_SPLIT);
    g->code[s].x = g->n;
    compile(p, n->a);
    int j = emit(g, O_JMP);
    g->code[s].y = g->n;
    compile(p, n->b);
    g->code[j].x = g->n;
    return;
  }
  case N_REP:
    if (n->poss) {
      i = emit(g, O_ATOMIC);
      Node copy = *n; copy.poss = 0;
      compile_rep(p, &copy);
      emit(g, O_MATCH);
      g->code[i].x = i + 1; g->code[i].y = g->n;
      return;
    }
    compile_rep(p, n);
    return;
  case N_GROUP:
    i = emit(g, O_SAVE); g->code[i].x = 2 * n->group;
    compile(p, n->a);
    i = emit(g, O_SAVE); g->code[i].x = 2 * n->group + 1;
    return;
  case N_NCGROUP: compile(p, n->a); return;
  case N_ATOMIC:
    i = emit(g, O_ATOMIC);
    compile(p, n->a);
    emit(g, O_MATCH);
    g->code[i].x = i + 1; g->code[i].y = g->n;
    return;
  case N_LOOK: {
    int mn = 0, mx = 0;
    if (n->kind & L_BEHIND) {
      lengths(n->a, &mn, &mx);
    }
    i = emit(g, O_LOOK);
    g->code[i].kind = n->kind;
    compile(p, n->a);
    emit(g, O_MATCH);
    g->code[i].x = i + 1; g->code[i].y = g->n; g->code[i].a = mn; g->code[i].b = mx;
    return;
  }
  case N_ASSERT: i = emit(g, O_ASSERT); g->code[i].kind = n->kind; g->code[i].flags = n->flags; return;
  case N_BACKREF:
    if (n->group > p->ngroups) { emit(g, O_CLASS); g->code[g->n - 1].x = -1; return; }   /* never matches */
    i = emit(g, O_BACKREF); g->code[i].x = n->group; g->code[i].flags = n->flags;
    return;
  }
}

static void free_arena(P *p) {
  while (p->arena) { Arena *a = p->arena; p->arena = a->next; free(a); }
}

void rt_re_free(ReProg *g) {
  if (!g) return;
  free(g->code); free(g->classes);
  for (int i = 0; i < g->nnames; i++) free(g->names[i]);
  free(g->names); free(g->name_groups);
  while (g->keep) { Arena *a = g->keep; g->keep = a->next; free(a); }
  free(g);
}

/* Compiles the UTF-8 pattern src[0..len); on a syntax error returns NULL
 * with the message in err (as PatternSyntaxException.getMessage has it). */
ReProg *rt_re_compile(const char *src, int64_t len, int flags, char *err, size_t errlen) {
  P p;
  memset(&p, 0, sizeof p);
  uint32_t *cps = malloc(sizeof(uint32_t) * (size_t)(len + 1));
  int n = 0;
  for (int64_t i = 0; i < len;) { int k; cps[n++] = dec((const unsigned char *)src, i, len, &k); i += k; }
  p.p = cps; p.n = n; p.flags = flags;
  ReProg *g = calloc(1, sizeof(ReProg));
  p.prog = g;
  if (setjmp(p.err)) {
    /* the index counts UTF-16 units in Java; for BMP text, code points */
    int at = p.err_at < 0 ? -1 : p.err_at;
    snprintf(err, errlen, "%s near index %d\n%.*s", p.msg, at, (int)len, src);
    if (at >= 0 && at < n) {
      size_t k = strlen(err);
      if (k + (size_t)at + 3 < errlen) {
        err[k++] = '\n';
        for (int j = 0; j < at; j++) err[k++] = ' ';
        err[k++] = '^';
        err[k] = 0;
      }
    }
    free_arena(&p);
    free(cps);
    rt_re_free(g);
    return NULL;
  }
  Node *root;
  if (flags & F_LIT) {
    root = node(&p, N_EMPTY);
    for (int k = 0; k < n; k++) { Node *ch = node(&p, N_CHAR); ch->c = cps[k]; root = cat2(&p, root, ch); }
    p.i = n;
  } else root = parse_alt(&p);
  if (more(&p)) perr(&p, "Unmatched closing ')'", p.i - 1 >= 0 ? p.i - 1 : 0);
  g->ngroups = p.ngroups;
  int i = emit(g, O_SAVE); g->code[i].x = 0;
  compile(&p, root);
  i = emit(g, O_SAVE); g->code[i].x = 1;
  emit(g, O_MATCH);
  /* a literal first byte, to skip to */
  g->lit = -1;
  /* a CHAR right after the SAVE runs first in every attempt */
  if (g->code[1].op == O_CHAR && !(g->code[1].flags & F_I) && g->code[1].x < 0x80) g->lit = g->code[1].x;
  free_arena(&p);
  free(cps);
  return g;
}

int rt_re_ngroups(ReProg *g) { return g->ngroups; }
int rt_re_group_index(ReProg *g, const char *name) {
  for (int i = 0; i < g->nnames; i++) if (!strcmp(g->names[i], name)) return g->name_groups[i];
  return -1;
}
int rt_re_nnames(ReProg *g) { return g->nnames; }
const char *rt_re_name(ReProg *g, int i, int *group) { *group = g->name_groups[i]; return g->names[i]; }

/* ------------------------------------------------------------ matcher */

typedef struct { int kind; int x; int64_t v; } BT;   /* kind 0: state (pc, pos); 1: slot; 2: register */

typedef struct {
  ReProg *g;
  const unsigned char *s;
  int64_t len, prevend;
  int64_t *slots, *regs;
  BT *bt; int nbt, cbt;
  bool whole;             /* matches(): the main match must end at len */
} M;

static void push(M *m, int kind, int x, int64_t v) {
  if (m->nbt == m->cbt) {
    m->cbt = m->cbt ? m->cbt * 2 : 256;
    m->bt = realloc(m->bt, sizeof(BT) * (size_t)m->cbt);
    if (!m->bt) rt_error("java.lang.OutOfMemoryError", "regex backtracking stack");
  }
  m->bt[m->nbt].kind = kind; m->bt[m->nbt].x = x; m->bt[m->nbt].v = v;
  m->nbt++;
}

static bool is_lt(uint32_t c, int flags) {   /* a line terminator */
  if (flags & F_D) return c == '\n';
  return c == '\n' || c == '\r' || c == 0x85 || c == 0x2028 || c == 0x2029;
}

static bool is_word(uint32_t c, int flags) {
  if (flags & F_UU) {
    int p = rt_uc_prop(c), cat = p & 31;
    return ((p >> 8) & 1) || ((CAT_M | CAT(DECIMAL_DIGIT_NUMBER) | CAT(CONNECTOR_PUNCTUATION)) >> cat & 1) || c == 0x200C || c == 0x200D;
  }
  return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_';
}

static bool eq_ci(uint32_t a, uint32_t b, int flags) {
  if (a == b) return true;
  if (flags & F_U) return rt_uc_upper(a) == rt_uc_upper(b) || rt_uc_lower(rt_uc_upper(a)) == rt_uc_lower(rt_uc_upper(b));
  if (a < 128 && b < 128) {
    if (a >= 'A' && a <= 'Z') a += 32;
    if (b >= 'A' && b <= 'Z') b += 32;
    return a == b;
  }
  return false;
}

/* With (?i), a character is in the class when it or its other case is;
 * the class's own negation applies after that, as Java builds it. */
static bool class_match(M *m, const Inst *in, uint32_t c) {
  if (in->x < 0) return false;
  CNode *k = m->g->classes[in->x];
  if (!(in->flags & F_I)) return cls_has(k, c);
  bool neg = k->neg;
  k->neg = 0;
  bool r = cls_has(k, c);
  if (!r) {
    if (in->flags & F_U) {
      uint32_t u = rt_uc_upper(c), l = rt_uc_lower(c);
      r = (u != c && cls_has(k, u)) || (l != c && cls_has(k, l)) || cls_has(k, rt_uc_lower(u));
    } else if (c < 128) {
      uint32_t o = (c >= 'a' && c <= 'z') ? c - 32 : (c >= 'A' && c <= 'Z') ? c + 32 : c;
      r = o != c && cls_has(k, o);
    }
  }
  k->neg = neg;
  return neg ? !r : r;
}

static bool assert_ok(M *m, const Inst *in, int64_t pos) {
  const unsigned char *s = m->s;
  int64_t len = m->len;
  int fl = in->flags;
  int n;
  switch (in->kind) {
  case A_BEGIN: return pos == 0;
  case A_END: return pos == len;
  case A_PREVEND: return pos == m->prevend;
  case A_BOL: return pos == 0;
  case A_BOLM: {
    if (pos >= len) return false;
    if (pos == 0) return true;
    uint32_t prev = dec(s, back1(s, pos), len, &n);
    if (!is_lt(prev, fl)) return false;
    if (prev == '\r' && s[pos] == '\n' && !(fl & F_D)) return false;
    return true;
  }
  case A_EOL: case A_EOLM: {
    bool multi = in->kind == A_EOLM;
    if (pos == len) return true;
    uint32_t c = dec(s, pos, len, &n);
    if (fl & F_D) return c == '\n' && (multi || pos + 1 == len);
    if (!multi) {
      int64_t rest = len - pos;
      if (c == '\r' && rest == 2 && s[pos + 1] == '\n') return true;
      if (n != rest) return false;
    }
    if (c == '\n') return !(pos > 0 && s[pos - 1] == '\r');
    return c == '\r' || c == 0x85 || c == 0x2028 || c == 0x2029;
  }
  case A_WORDB: case A_NWORDB: {
    bool l = pos > 0 && is_word(dec(s, back1(s, pos), len, &n), fl);
    bool r = pos < len && is_word(dec(s, pos, len, &n), fl);
    return (l != r) == (in->kind == A_WORDB);
  }
  }
  return false;
}

static bool run(M *m, int pc, int64_t pos, int64_t *end, bool sub, int64_t end_at);

/* Runs the sub-program at pc from pos: its end in *end. Captures it sets
 * stay; the outer stack gets entries that undo them on backtracking. */
static bool run_sub(M *m, int pc, int64_t pos, int64_t *end, int64_t end_at, bool keep) {
  int ns = 2 * (m->g->ngroups + 1);
  int64_t saved[64], *snap = ns <= 64 ? saved : malloc(sizeof(int64_t) * (size_t)ns);
  memcpy(snap, m->slots, sizeof(int64_t) * (size_t)ns);
  bool ok = run(m, pc, pos, end, true, end_at);
  if (ok && keep) {
    for (int i = 0; i < ns; i++) if (m->slots[i] != snap[i]) push(m, 1, i, snap[i]);
  } else {
    memcpy(m->slots, snap, sizeof(int64_t) * (size_t)ns);
  }
  if (snap != saved) free(snap);
  return ok;
}

static bool run(M *m, int pc, int64_t pos, int64_t *end, bool sub, int64_t end_at) {
  const Inst *code = m->g->code;
  const unsigned char *s = m->s;
  int64_t len = m->len;
  int base = m->nbt;
  for (;;) {
    const Inst *in = &code[pc];
    int n;
    switch (in->op) {
    case O_CHAR: {
      if (pos >= len) goto fail;
      uint32_t c = dec(s, pos, len, &n);
      if (c == (uint32_t)in->x || ((in->flags & F_I) && eq_ci(c, (uint32_t)in->x, in->flags))) { pos += n; pc++; continue; }
      goto fail;
    }
    case O_ANY: {
      if (pos >= len) goto fail;
      uint32_t c = dec(s, pos, len, &n);
      if (!(in->flags & F_S) && is_lt(c, in->flags)) goto fail;
      pos += n; pc++; continue;
    }
    case O_CLASS: {
      if (pos >= len) goto fail;
      uint32_t c = dec(s, pos, len, &n);
      if (!class_match(m, in, c)) goto fail;
      pos += n; pc++; continue;
    }
    case O_SPLIT: push(m, 0, in->y, pos); pc = in->x; continue;
    case O_JMP: pc = in->x; continue;
    case O_SAVE: push(m, 1, in->x, m->slots[in->x]); m->slots[in->x] = pos; pc++; continue;
    case O_MARK: push(m, 2, in->x, m->regs[in->x]); m->regs[in->x] = pos; pc++; continue;
    case O_CHECK: pc = m->regs[in->x] == pos ? in->y : pc + 1; continue;
    case O_ASSERT: if (!assert_ok(m, in, pos)) goto fail; pc++; continue;
    case O_BACKREF: {
      int64_t a = m->slots[2 * in->x], b = m->slots[2 * in->x + 1];
      if (a < 0 || b < 0) goto fail;
      if (!(in->flags & F_I)) {
        if (pos + (b - a) > len || memcmp(s + a, s + pos, (size_t)(b - a))) goto fail;
        pos += b - a; pc++; continue;
      }
      int64_t i = a, j = pos;
      while (i < b) {
        int k1, k2;
        if (j >= len) goto fail;
        uint32_t c1 = dec(s, i, len, &k1), c2 = dec(s, j, len, &k2);
        if (!eq_ci(c1, c2, in->flags)) goto fail;
        i += k1; j += k2;
      }
      pos = j; pc++; continue;
    }
    case O_ATOMIC: {
      int64_t e;
      if (!run_sub(m, in->x, pos, &e, -1, true)) goto fail;
      pos = e; pc = in->y; continue;
    }
    case O_LOOK: {
      int64_t e;
      bool ok = false, neg = in->kind & L_NEG;
      if (in->kind & L_BEHIND) {
        int64_t start = pos;
        for (int k = 0; k < in->a && start > 0; k++) start = back1(s, start);
        int count = 0;
        { int64_t t = pos; while (t > start) { t = back1(s, t); count++; } }
        if (count >= in->a) {
          for (int k = in->a; in->b < 0 || k <= in->b; k++) {
            if (run_sub(m, in->x, start, &e, pos, !neg)) { ok = true; break; }
            if (start == 0) break;
            start = back1(s, start);
          }
        }
      } else {
        ok = run_sub(m, in->x, pos, &e, -1, !neg);
      }
      if (ok == neg) goto fail;
      pc = in->y; continue;
    }
    case O_MATCH:
      if (sub) { if (end_at >= 0 && pos != end_at) goto fail; }
      else if (m->whole && pos != len) goto fail;
      *end = pos;
      /* a sub-run keeps nothing to come back to; the main run neither */
      if (sub) {
        /* undo entries of captures stay applied: drop the stack to base */
        m->nbt = base;
      } else m->nbt = base;
      return true;
    }
  fail:
    for (;;) {
      if (m->nbt == base) return false;
      BT *b = &m->bt[--m->nbt];
      if (b->kind == 1) m->slots[b->x] = b->v;
      else if (b->kind == 2) m->regs[b->x] = b->v;
      else { pc = b->x; pos = b->v; break; }
    }
  }
}

/* Finds a match from byte offset `from` (RE_MATCHES: one over all of the
 * text from there; RE_LOOKING_AT: one that starts there). caps gets 2 * (groups + 1) offsets, -1 for a group that did not
 * take part. */
bool rt_re_exec(ReProg *g, const char *text, int64_t len, int64_t from, int mode, int64_t prevend, int64_t *caps) {
  bool whole = mode == RE_MATCHES, once = mode != RE_FIND;
  M m;
  memset(&m, 0, sizeof m);
  m.g = g; m.s = (const unsigned char *)text; m.len = len; m.whole = whole; m.prevend = prevend;
  int ns = 2 * (g->ngroups + 1);
  m.slots = caps;
  int64_t regs[16];
  m.regs = g->nregs <= 16 ? regs : malloc(sizeof(int64_t) * (size_t)g->nregs);
  bool found = false;
  for (int64_t start = from; start <= len;) {
    if (g->lit >= 0 && !once) {
      const void *q = memchr(text + start, g->lit, (size_t)(len - start));
      if (!q) break;
      start = (const char *)q - text;
    }
    for (int i = 0; i < ns; i++) caps[i] = -1;
    for (int i = 0; i < g->nregs; i++) m.regs[i] = -1;
    int64_t e;
    if (run(&m, 0, start, &e, false, -1)) { found = true; break; }
    if (once || start == len) break;
    int n;
    dec(m.s, start, len, &n);
    start += n;
  }
  if (m.regs != regs) free(m.regs);
  free(m.bt);
  return found;
}
