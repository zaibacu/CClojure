/* edn.c - clojure.edn: reading data at run time; and java.util.Date, the
 * value of #inst.
 *
 * The reader follows clojure.lang.EdnReader, its error messages included.
 * It reads from a string or a PushbackReader; from a reader it takes the
 * characters of one form and no more, so forms can be read one by one. */
#include "cclj.h"
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

typedef struct {
  Str *str; int64_t pos, prev;   /* reading a string */
  V in;                          /* or a PushbackReader */
  V opts;
} Rd;

static void fail(const char *fmt, ...) __attribute__((noreturn));
static void fail(const char *fmt, ...) {
  char tmp[600];
  va_list ap;
  va_start(ap, fmt);
  vsnprintf(tmp, sizeof tmp, fmt, ap);
  va_end(ap);
  rt_error("java.lang.RuntimeException", "%s", tmp);
}

/* ---------------------------------------------------------- characters */

static int64_t rd(Rd *r) {
  if (!r->str) return rt_to_i64(rt_io_read_char(r->in));
  r->prev = r->pos;
  if (r->pos >= r->str->len) return -1;
  const unsigned char *p = (const unsigned char *)r->str->data + r->pos;
  uint32_t c = *p;
  int k = c < 0x80 ? 1 : c < 0xE0 ? 2 : c < 0xF0 ? 3 : 4;
  if (k > 1) {
    c &= 0xFFu >> (k + 1);
    for (int i = 1; i < k && r->pos + i < r->str->len; i++) c = (c << 6) | (p[i] & 63);
  }
  r->pos += k;
  return c;
}
static void unrd(Rd *r, int64_t c) {
  if (c < 0) return;
  if (r->str) r->pos = r->prev; else rt_io_unread_char(r->in, FIX(c));
}

/* Character.isWhitespace, and the comma */
static bool is_ws(int64_t c) {
  if (c < 0x80) return c == ' ' || c == ',' || (c >= 9 && c <= 13) || (c >= 28 && c <= 31);
  return c == 0x1680 || (c >= 0x2000 && c <= 0x200A && c != 0x2007) || c == 0x2028 || c == 0x2029 ||
         c == 0x205F || c == 0x3000;
}
static bool is_digit(int64_t c) { return c >= '0' && c <= '9'; }
static bool is_macro(int64_t c) { return c > 0 && c < 128 && strchr("\";^()[]{}\\#", (int)c); }
static bool is_terminating(int64_t c) { return c != '#' && is_macro(c); }
static bool non_constituent(int64_t c) { return c == '@' || c == '`' || c == '~'; }

/* Text being gathered; collected memory, so an error leaks nothing. */
typedef struct { char *p; size_t len, cap; int64_t ncp; char init[128]; } Tok;
static void tok_init(Tok *t) { t->p = t->init; t->len = 0; t->cap = sizeof t->init; t->ncp = 0; }
static void tok_put(Tok *t, uint32_t c) {
  if (t->len + 5 > t->cap) {
    char *np = (char *)rt_parr_new(PA_BYTE, (int64_t)t->cap * 2);
    np = (char *)((PArr *)np)->data;
    memcpy(np, t->p, t->len);
    t->p = np; t->cap *= 2;
  }
  char *p = t->p + t->len;
  if (c < 0x80) { p[0] = (char)c; t->len += 1; }
  else if (c < 0x800) { p[0] = (char)(0xC0 | c >> 6); p[1] = (char)(0x80 | (c & 63)); t->len += 2; }
  else if (c < 0x10000) {
    p[0] = (char)(0xE0 | c >> 12); p[1] = (char)(0x80 | (c >> 6 & 63)); p[2] = (char)(0x80 | (c & 63));
    t->len += 3;
  } else {
    p[0] = (char)(0xF0 | c >> 18); p[1] = (char)(0x80 | (c >> 12 & 63)); p[2] = (char)(0x80 | (c >> 6 & 63));
    p[3] = (char)(0x80 | (c & 63));
    t->len += 4;
  }
  t->ncp++;
  t->p[t->len] = 0;
}
static const char *chr(int64_t c, char *buf) {
  Tok t; tok_init(&t); t.p[0] = 0;
  if (c >= 0) tok_put(&t, (uint32_t)c);
  memcpy(buf, t.p, t.len + 1);
  return buf;
}

/* -------------------------------------------------------------- tokens */

static void read_token(Rd *r, int64_t first, bool lead, Tok *t) {
  char q[8];
  tok_init(t);
  if (lead && non_constituent(first)) fail("Invalid leading character: %s", chr(first, q));
  tok_put(t, (uint32_t)first);
  for (;;) {
    int64_t c = rd(r);
    if (c < 0 || is_ws(c) || is_terminating(c)) { unrd(r, c); return; }
    if (non_constituent(c)) fail("Invalid constituent character: %s", chr(c, q));
    tok_put(t, (uint32_t)c);
  }
}

static bool name_ok(const char *s) { return *s && !is_digit((unsigned char)*s); }
/* [\D&&[^/]].* before the last /, then / or [\D&&[^/]][^/]* */
static bool symbol_shape(const char *s) {
  size_t n = strlen(s);
  if (!strcmp(s, "/")) return true;
  const char *slash = strrchr(s, '/');
  if (!slash) return name_ok(s);
  if (slash == s || !name_ok(s) || *s == '/') return false;
  if (slash[1]) return name_ok(slash + 1);
  return n >= 3 && slash[-1] == '/';          /* ns// : the symbol / of ns */
}

/* A symbol or keyword, or NIL */
static V match_symbol(const char *s) {
  bool kw = *s == ':';
  if (!(kw && symbol_shape(s + 1)) && !symbol_shape(s)) return NIL;
  size_t n = strlen(s);
  if (s[n - 1] == ':' || strstr(s + 1, "::") || !strncmp(s, "::", 2)) return NIL;
  const char *slash = strrchr(s, '/');
  if (slash && slash > s && slash[1] && slash[-1] == ':') return NIL;
  const char *t = s + kw;
  const char *split = strcmp(t, "/") ? strchr(t, '/') : NULL;      /* Symbol.intern: at the first / */
  if (!split) return kw ? rt_keyword(NULL, t) : rt_symbol(NULL, t);
  V ns = rt_str_from(t, split - t);
  return kw ? rt_keyword(rt_cstr(ns), split + 1) : rt_symbol(rt_cstr(ns), split + 1);
}

static int digit_of(int64_t c) {
  if (c >= '0' && c <= '9') return (int)c - '0';
  if (c >= 'a' && c <= 'z') return (int)c - 'a' + 10;
  if (c >= 'A' && c <= 'Z') return (int)c - 'A' + 10;
  return 99;
}

/* digits in `base`; `big`: an N followed. Else a BigInt only if it must be */
static V int_of(const char *digits, const char *end, int base, bool neg, bool big) {
  for (const char *p = digits; p < end; p++)
    if (digit_of(*p) >= base)
      rt_error("java.lang.NumberFormatException", "For input string: \"%.*s\"%s", (int)(end - digits), digits,
               base == 10 ? "" : rt_cstr(rt_str_n(2, (V[]){rt_str_from(" under radix ", 13), FIX(base)})));
  return rt_big_lit(rt_cstr(rt_str_from(digits, end - digits)), base, neg, big ? BIG_INT : -1);
}

static const char *skip_digits(const char *p) { while (is_digit(*p)) p++; return p; }

/* LispReader.matchNumber */
static V match_number(const char *s) {
  const char *p = s, *e;
  size_t n = strlen(s);
  bool neg = *p == '-';
  if (*p == '+' || *p == '-') p++;
  if (!is_digit(*p)) return NIL;
  e = skip_digits(p);
  const char *end = s + n;
  bool big = end[-1] == 'N';
  const char *iend = big ? end - 1 : end;
  if (*p == '0' && (p[1] == 'x' || p[1] == 'X')) {
    if (iend == p + 2) return NIL;
    for (const char *q = p + 2; q < iend; q++) if (digit_of(*q) > 15) return NIL;
    return int_of(p + 2, iend, 16, neg, big);
  }
  if (e == iend) {
    if (*p == '0' && e - p > 1) {
      for (const char *q = p; q < e; q++) if (*q > '7') return NIL;   /* 08 */
      return int_of(p, e, 8, neg, big);
    }
    return int_of(p, e, 10, neg, big);
  }
  if ((*e == 'r' || *e == 'R') && *p != '0' && e - p <= 2) {
    /* the JVM reads 36rHIN as digits, then an N it takes for BigInt */
    for (const char *q = e + 1; q < end; q++) if (digit_of(*q) > 35) return NIL;
    int base = atoi(p);
    if (e + 1 == end) return NIL;
    if (base < 2 || base > 36) rt_error("java.lang.NumberFormatException", "Radix out of range");
    return int_of(e + 1, end, base, neg, false);
  }
  if (*e == '/') {
    const char *d = e + 1;
    if (!is_digit(*d) || skip_digits(d) != end) return NIL;
    return rt_div(int_of(p, e, 10, neg, false), int_of(d, end, 10, false, false));
  }
  if (*e == '.') e = skip_digits(e + 1);
  if (*e == 'e' || *e == 'E') {
    const char *q = e + 1;
    if (*q == '+' || *q == '-') q++;
    if (!is_digit(*q)) return NIL;
    e = skip_digits(q);
  }
  if (*e == 'M' && e + 1 == end) return rt_dec_lit(rt_cstr(rt_str_from(s, end - 1 - s)));
  if (e != end) return NIL;
  return rt_from_double(strtod(s, NULL));
}

static V read_number(Rd *r, int64_t first) {
  Tok t; tok_init(&t);
  tok_put(&t, (uint32_t)first);
  for (;;) {
    int64_t c = rd(r);
    if (c < 0 || is_ws(c) || is_macro(c)) { unrd(r, c); break; }
    tok_put(&t, (uint32_t)c);
  }
  V v = match_number(t.p);
  if (!v) rt_error("java.lang.NumberFormatException", "Invalid number: %s", t.p);
  return v;
}

static V interpret_token(const char *s) {
  if (!strcmp(s, "nil")) return NIL;
  if (!strcmp(s, "true")) return TRUE_V;
  if (!strcmp(s, "false")) return FALSE_V;
  V v = match_symbol(s);
  if (!v) fail("Invalid token: %s", s);
  return v;
}

/* --------------------------------------------------------------- forms */

/* what a comment or #_ reads as: nothing */
static Obj no_form_obj = {T_FALSE, 0, 2};
#define NO_FORM (&no_form_obj)

static V read_form(Rd *r, bool eof_error, V eof_value);
static V read_required(Rd *r) { return read_form(r, true, NIL); }

/* up to 4 hex (or 3 octal) digits after the first, in a string */
static uint32_t read_escape(Rd *r, int64_t first, int base, int len, bool exact) {
  char q[8];
  int d = digit_of(first);
  if (d >= base) rt_error("java.lang.IllegalArgumentException", "Invalid digit: %s", chr(first, q));
  uint32_t v = (uint32_t)d;
  int i = 1;
  for (; i < len; i++) {
    int64_t c = rd(r);
    if (c < 0 || is_ws(c) || is_macro(c)) { unrd(r, c); break; }
    d = digit_of(c);
    if (d >= base) rt_error("java.lang.IllegalArgumentException", "Invalid digit: %s", chr(c, q));
    v = v * (uint32_t)base + (uint32_t)d;
  }
  if (i != len && exact)
    rt_error("java.lang.IllegalArgumentException", "Invalid character length: %d, should be: %d", i, len);
  return v;
}

static V read_string(Rd *r) {
  Tok t; tok_init(&t);
  char q[8];
  uint32_t high = 0;                         /* a \uD83D waiting for its \uDE00 */
  for (int64_t c = rd(r); c != '"'; c = rd(r)) {
    if (c < 0) fail("EOF while reading string");
    bool unit = false;
    if (c == '\\') {
      c = rd(r);
      switch (c) {
      case -1: fail("EOF while reading string");
      case 't': c = '\t'; break;
      case 'r': c = '\r'; break;
      case 'n': c = '\n'; break;
      case 'b': c = '\b'; break;
      case 'f': c = '\f'; break;
      case '\\': case '"': break;
      case 'u':
        c = rd(r);
        if (digit_of(c) > 15) fail("Invalid unicode escape: \\u%s", chr(c, q));
        c = read_escape(r, c, 16, 4, true);
        unit = true;
        break;
      default:
        if (!is_digit(c)) fail("Unsupported escape character: \\%s", chr(c, q));
        c = read_escape(r, c, 8, 3, false);
        if (c > 0377) fail("Octal escape sequence must be in range [0, 377].");
      }
    }
    if (high) {
      if (unit && c >= 0xDC00 && c < 0xE000) {
        tok_put(&t, 0x10000 + ((high - 0xD800) << 10) + (uint32_t)(c - 0xDC00));
        high = 0;
        continue;
      }
      tok_put(&t, high);
      high = 0;
    }
    if (unit && c >= 0xD800 && c < 0xDC00) high = (uint32_t)c; else tok_put(&t, (uint32_t)c);
  }
  if (high) tok_put(&t, high);
  return rt_str_from(t.p, (int64_t)t.len);
}

/* the digits of a \u or \o character token */
static uint32_t token_digits(const char *tok, int base) {
  uint32_t v = 0;
  for (const char *p = tok + 1; *p; p++) {
    if (digit_of(*p) >= base) rt_error("java.lang.IllegalArgumentException", "Invalid digit: %c", *p);
    v = v * (uint32_t)base + (uint32_t)digit_of(*p);
  }
  return v;
}

static V read_char(Rd *r) {
  static const struct { const char *name; uint32_t c; } names[] = {
    {"newline", '\n'}, {"space", ' '}, {"tab", '\t'}, {"backspace", '\b'}, {"formfeed", '\f'}, {"return", '\r'}};
  int64_t c = rd(r);
  if (c < 0) fail("EOF while reading character");
  Tok t;
  read_token(r, c, false, &t);
  if (t.ncp == 1) return rt_char((uint32_t)c);
  for (size_t i = 0; i < sizeof names / sizeof *names; i++) if (!strcmp(t.p, names[i].name)) return rt_char(names[i].c);
  if (t.p[0] == 'u') {
    if (t.len != 5) rt_error("java.lang.IllegalArgumentException", "Invalid unicode character: \\%s", t.p);
    uint32_t v = token_digits(t.p, 16);
    if (v >= 0xD800 && v <= 0xDFFF) fail("Invalid character constant: \\%s", t.p);
    return rt_char(v);
  }
  if (t.p[0] == 'o') {
    if (t.len > 4) fail("Invalid octal escape sequence length: %d", (int)t.len - 1);
    uint32_t v = token_digits(t.p, 8);
    if (v > 0377) fail("Octal escape sequence must be in range [0, 377].");
    return rt_char(v);
  }
  fail("Unsupported character: \\%s", t.p);
}

/* The forms up to `close`, as a GC-scanned array of n */
static Array *read_delimited(Rd *r, int64_t close, int64_t *n) {
  int64_t cap = 8;
  Array *a = (Array *)rt_object_array(FIX(cap));
  *n = 0;
  for (;;) {
    int64_t c = rd(r);
    while (is_ws(c)) c = rd(r);
    if (c < 0) fail("EOF while reading");
    if (c == close) return a;
    unrd(r, c);
    V v = read_form(r, true, NO_FORM);
    if (v == NO_FORM) continue;
    if (*n == cap) {
      Array *b = (Array *)rt_object_array(FIX(cap * 2));
      memcpy(b->items, a->items, sizeof(V) * (size_t)cap);
      a = b; cap *= 2;
    }
    a->items[(*n)++] = v;
  }
}

static V duplicate(V k) {
  V s = rt_pr_str_n(1, &k);
  rt_error("java.lang.IllegalArgumentException", "Duplicate key: %s",
           rt_type(k) == T_STRING ? rt_cstr(k) : rt_cstr(s));
}

static V make_map(Array *a, int64_t n) {
  V m = rt_hash_map_n(0, NULL);
  for (int64_t i = 0; i < n; i += 2) {
    m = rt_assoc(m, a->items[i], a->items[i + 1]);
    if (rt_count_c(m) != i / 2 + 1) duplicate(a->items[i]);
  }
  return m;
}

static V read_set(Rd *r) {
  int64_t n;
  Array *a = read_delimited(r, '}', &n);
  V s = rt_hash_set_n(0, NULL);
  for (int64_t i = 0; i < n; i++) {
    s = rt_conj(s, a->items[i]);
    if (rt_count_c(s) != i + 1) duplicate(a->items[i]);
  }
  return s;
}

/* ^meta form: the metadata is dropped, as everywhere */
static V read_meta(Rd *r) {
  V m = read_required(r);
  int t = rt_type(m);
  if (t != T_SYMBOL && t != T_STRING && t != T_KEYWORD && t != T_AMAP && t != T_HMAP)
    rt_error("java.lang.IllegalArgumentException", "Metadata must be Symbol,Keyword,String or Map");
  V o = read_required(r);
  if (rt_type(o) != T_SYMBOL && !TRUTHY(rt_coll_p(o)))
    rt_error("java.lang.IllegalArgumentException", "Metadata can only be applied to IMetas");
  return o;
}

/* #:ns{...} */
static V read_ns_map(Rd *r) {
  V sym = read_required(r);
  if (rt_type(sym) != T_SYMBOL || ((Named *)sym)->ns)
    fail("Namespaced map must specify a valid namespace: %s", rt_cstr(rt_pr_str_n(1, &sym)));
  const char *ns = rt_cstr(((Named *)sym)->name);
  int64_t c = rd(r);
  while (is_ws(c)) c = rd(r);
  if (c != '{') fail("Namespaced map must specify a map");
  int64_t n;
  Array *a = read_delimited(r, '}', &n);
  if (n & 1) fail("Namespaced map literal must contain an even number of forms");
  for (int64_t i = 0; i < n; i += 2) {
    V k = a->items[i];
    int t = rt_type(k);
    if (t != T_KEYWORD && t != T_SYMBOL) continue;
    Named *nk = (Named *)k;
    const char *kns = !nk->ns ? ns : !strcmp(rt_cstr(nk->ns), "_") ? NULL : rt_cstr(nk->ns);
    a->items[i] = t == T_KEYWORD ? rt_keyword(kns, rt_cstr(nk->name)) : rt_symbol(kns, rt_cstr(nk->name));
  }
  return make_map(a, n);
}

static V read_tagged(Rd *r) {
  V tag = read_required(r);
  if (rt_type(tag) != T_SYMBOL) fail("Reader tag must be a symbol");
  V o = read_required(r);
  V f = rt_get2(rt_get2(r->opts, rt_keyword(NULL, "readers")), tag);
  if (f) return rt_call(f, 1, &o);
  const char *nm = ((Named *)tag)->ns ? "" : rt_cstr(((Named *)tag)->name);
  if (!strcmp(nm, "inst")) return rt_inst_read(o);
  if (!strcmp(nm, "uuid")) {
    if (rt_type(o) != T_STRING) rt_error("java.lang.AssertionError", "Assert failed: (string? form)");
    return rt_uuid_from_string(o);
  }
  f = rt_get2(r->opts, rt_keyword(NULL, "default"));
  if (f) return rt_call(f, 2, (V[]){tag, o});
  fail("No reader function for tag %s", rt_cstr(rt_str_n(1, &tag)));
}

static V read_dispatch(Rd *r) {
  char q[8];
  int64_t c = rd(r);
  switch (c) {
  case -1: fail("EOF while reading character");
  case '^': return read_meta(r);
  case '{': return read_set(r);
  case ':': return read_ns_map(r);
  case '<': fail("Unreadable form");
  case '_': read_required(r); return NO_FORM;
  case '#': {
    V s = read_required(r);
    V t = rt_pr_str_n(1, &s);
    if (rt_type(s) != T_SYMBOL) fail("Invalid token: ##%s", rt_cstr(t));
    if (!strcmp(rt_cstr(t), "Inf")) return rt_from_double(1.0 / 0.0);
    if (!strcmp(rt_cstr(t), "-Inf")) return rt_from_double(-1.0 / 0.0);
    if (!strcmp(rt_cstr(t), "NaN")) return rt_from_double(strtod("nan", NULL));
    fail("Unknown symbolic value: ##%s", rt_cstr(t));
  }
  }
  if (c >= 0 && TRUTHY(rt_char_is(FIX(1), rt_char((uint32_t)c)))) { unrd(r, c); return read_tagged(r); }
  fail("No dispatch macro for: %s", chr(c, q));
}

/* One form. At the end of the input: an error, or eof_value. With NO_FORM
   as eof_value (inside a collection) a comment or #_ is returned as such,
   for the closing delimiter may follow it. */
static V read_form(Rd *r, bool eof_error, V eof_value) {
  for (;;) {
    int64_t c = rd(r);
    while (is_ws(c)) c = rd(r);
    if (c < 0) {
      if (eof_error) fail("EOF while reading");
      return eof_value;
    }
    if (is_digit(c)) return read_number(r, c);
    int64_t n;
    V v = NO_FORM;
    switch (c) {
    case '"': return read_string(r);
    case ';':
      while (c >= 0 && c != '\n' && c != '\r') c = rd(r);
      break;
    case '^': return read_meta(r);
    case '\\': return read_char(r);
    case '(': {
      Array *a = read_delimited(r, ')', &n);
      return n ? rt_list_from_array((int)n, a->items) : EMPTY_V;
    }
    case '[': { Array *a = read_delimited(r, ']', &n); return rt_vec_from_array(n, a->items); }
    case '{': {
      Array *a = read_delimited(r, '}', &n);
      if (n & 1) fail("Map literal must contain an even number of forms");
      return make_map(a, n);
    }
    case ')': case ']': case '}': fail("Unmatched delimiter: %c", (int)c);
    case '#': v = read_dispatch(r); break;
    default:
      if (c == '+' || c == '-') {
        int64_t c2 = rd(r);
        unrd(r, c2);
        if (is_digit(c2)) return read_number(r, c);
      }
      Tok t;
      read_token(r, c, true, &t);
      return interpret_token(t.p);
    }
    if (v != NO_FORM || eof_value == NO_FORM) return v;
  }
}

static V read_top(Rd *r) {
  static Obj none = {T_FALSE, 0, 3};
  V eof = rt_get3(r->opts, rt_keyword(NULL, "eof"), (V)&none);
  return read_form(r, eof == (V)&none, eof);
}

V rt_edn_read_string(V opts, V s) {
  if (rt_type(s) != T_STRING)
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.lang.String", rt_type_name(s));
  Rd r = {.str = (Str *)s, .opts = opts};
  return read_top(&r);
}
V rt_edn_read(V opts, V in) {
  Rd r = {.in = in, .opts = opts};
  return read_top(&r);
}

/* ------------------------------------------------------ java.util.Date */

/* A Date is a host object of class java.util.Date whose payload is its
   milliseconds since 1970 (UTC). Its calendar is GregorianCalendar's:
   Julian before 15 October 1582. */

V rt_inst(V ms) { return rt_hobj_new(rt_str_from("java.util.Date", 14), rt_from_i64(rt_to_i64(ms))); }

static int64_t floordiv(int64_t a, int64_t b) { return a / b - (a % b != 0 && (a < 0) != (b < 0)); }

/* days since 1970-01-01 of a civil date, and back (years start in March) */
static int64_t days_of(int64_t y, int m, int d) {
  bool greg = y > 1582 || (y == 1582 && (m > 10 || (m == 10 && d >= 15)));
  y -= m <= 2;
  int64_t doy = (153 * (m + (m > 2 ? -3 : 9)) + 2) / 5 + d - 1;
  int64_t n = 365 * y + floordiv(y, 4) + doy;
  return greg ? n - floordiv(y, 100) + floordiv(y, 400) - 719468 : n - 719470;
}
static void civil_of(int64_t days, int64_t *y, int *m, int *d) {
  int64_t year, doy;
  if (days >= -141427) {                                /* 1582-10-15 */
    int64_t z = days + 719468, era = floordiv(z, 146097), doe = z - era * 146097;
    int64_t yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365;
    year = yoe + era * 400; doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
  } else {
    int64_t z = days + 719470, era = floordiv(z, 1461), doe = z - era * 1461;
    int64_t yoe = (doe - doe / 1460) / 365;
    year = yoe + era * 4; doy = doe - 365 * yoe;
  }
  int64_t mp = (5 * doy + 2) / 153;
  *d = (int)(doy - (153 * mp + 2) / 5 + 1);
  *m = (int)(mp < 10 ? mp + 3 : mp - 9);
  *y = year + (*m <= 2);
}

static bool num(const char **p, int n, int *out) {
  int v = 0;
  for (int i = 0; i < n; i++) { if (!is_digit((*p)[i])) return false; v = v * 10 + ((*p)[i] - '0'); }
  *p += n; *out = v;
  return true;
}
/* sep then n digits, if sep is next */
static bool part(const char **p, char sep, int n, int *out, bool *more) {
  if (!*more || **p != sep) { *more = false; return true; }
  (*p)++;
  return num(p, n, out);
}

/* clojure.instant/read-instant-date */
V rt_inst_read(V o) {
  if (rt_type(o) != T_STRING) rt_error("java.lang.ClassCastException", "#inst needs a string, got %s", o ? rt_type_name(o) : "nil");
  const char *s = rt_cstr(o), *p = s;
  int y, mo = 1, d = 1, h = 0, mi = 0, sec = 0, ms = 0, oh = 0, om = 0, sign = 1;
  bool more = true, ok = strlen(s) == (size_t)((Str *)o)->len && num(&p, 4, &y);
  if (ok && *p == '-' && !(is_digit(p[1]) && is_digit(p[2]) && p[3] == ':')) ok = part(&p, '-', 2, &mo, &more); else more = false;
  if (ok && more && *p == '-' && !(is_digit(p[1]) && is_digit(p[2]) && p[3] == ':')) ok = part(&p, '-', 2, &d, &more); else more = false;
  ok = ok && part(&p, 'T', 2, &h, &more) && part(&p, ':', 2, &mi, &more) && part(&p, ':', 2, &sec, &more);
  if (ok && more && *p == '.') {
    const char *q = ++p;
    while (is_digit(*p)) p++;
    ok = p > q;
    for (int i = 0; i < 3; i++) ms = ms * 10 + (q + i < p ? q[i] - '0' : 0);
  }
  if (ok && *p == 'Z') p++;
  else if (ok && (*p == '+' || *p == '-')) {
    sign = *p++ == '-' ? -1 : 1;
    ok = num(&p, 2, &oh) && *p++ == ':' && num(&p, 2, &om);
  }
  if (!ok || *p) fail("Unrecognized date/time syntax: %s", s);
  static const int mdays[] = {31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31};
  if (mo < 1 || mo > 12) fail("failed: (<= 1 months 12)");
  bool leap = y % 4 == 0 && (y % 100 != 0 || y % 400 == 0);
  if (d < 1 || d > mdays[mo - 1] + (mo == 2 && leap)) fail("failed: (<= 1 days (days-in-month months (leap-year? years)))");
  if (h > 23) fail("failed: (<= 0 hours 23)");
  if (mi > 59) fail("failed: (<= 0 minutes 59)");
  if (sec > (mi == 59 ? 60 : 59)) fail("failed: (<= 0 seconds (if (= minutes 59) 60 59))");
  if (oh > 23) fail("failed: (<= 0 offset-hours 23)");
  if (om > 59) fail("failed: (<= 0 offset-minutes 59)");
  int64_t t = days_of(y, mo, d) * 86400 + h * 3600 + mi * 60 + sec - sign * (oh * 3600 + om * 60);
  return rt_inst(rt_from_i64(t * 1000 + ms));
}

/* what pr prints: #inst "2020-01-02T03:04:05.006-00:00" */
V rt_inst_pr(V x) {
  int64_t t = rt_to_i64(rt_hobj_payload(x)), y;
  int64_t days = floordiv(t, 86400000), ms = t - days * 86400000;
  int m, d;
  civil_of(days, &y, &m, &d);
  char b[80];
  snprintf(b, sizeof b, "#inst \"%04lld-%02d-%02dT%02d:%02d:%02d.%03d-00:00\"", (long long)y, m, d, (int)(ms / 3600000),
           (int)(ms / 60000 % 60), (int)(ms / 1000 % 60), (int)(ms % 1000));
  return rt_str_from(b, (int64_t)strlen(b));
}

/* Date.toString, in the local time zone */
V rt_inst_str(V x) {
  time_t t = (time_t)floordiv(rt_to_i64(rt_hobj_payload(x)), 1000);
  struct tm tm;
  localtime_r(&t, &tm);
  static const char *const wd[] = {"Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"};
  static const char *const mn[] = {"Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"};
  char b[80];
  snprintf(b, sizeof b, "%s %s %02d %02d:%02d:%02d %s %04d", wd[tm.tm_wday], mn[tm.tm_mon], tm.tm_mday, tm.tm_hour,
           tm.tm_min, tm.tm_sec, tm.tm_zone, tm.tm_year + 1900);
  return rt_str_from(b, (int64_t)strlen(b));
}
