/* str.c - strings, symbols, keywords, chars, regex, printing and IO. */
#include "cclj.h"
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <math.h>

/* ---------------------------------------------------------------- Buf */

void buf_put(Buf *b, const char *s, size_t n) {
  if (b->len + n + 1 > b->cap) {
    size_t nc = b->cap ? b->cap * 2 : 64;
    while (nc < b->len + n + 1) nc *= 2;
    b->data = realloc(b->data, nc);
    b->cap = nc;
  }
  memcpy(b->data + b->len, s, n);
  b->len += n;
  b->data[b->len] = 0;
}
void buf_puts(Buf *b, const char *s) { buf_put(b, s, strlen(s)); }
void buf_putc(Buf *b, char c) { buf_put(b, &c, 1); }
static V buf_to_str(Buf *b) {
  V s = rt_str_from(b->data ? b->data : "", (int64_t)b->len);
  free(b->data);
  b->data = NULL; b->len = b->cap = 0;
  return s;
}

/* ------------------------------------------------------------ strings */

static Str *str_alloc(int64_t len, bool perm) {
  size_t sz = sizeof(Str) + (size_t)len + 1;
  Str *s = perm ? rt_alloc_perm(sz) : rt_alloc(sz);
  s->h.tag = T_STRING; s->len = len; s->ncp = -1;
  return s;
}
V rt_str_from(const char *p, int64_t len) {
  Str *s = str_alloc(len, false);
  memcpy(s->data, p, (size_t)len);
  return (V)s;
}
V rt_str_cstr(const char *p) { return rt_str_from(p, (int64_t)strlen(p)); }
V rt_str_perm(const char *p, int64_t len) {
  Str *s = str_alloc(len, true);
  memcpy(s->data, p, (size_t)len);
  return (V)s;
}
static Str *as_str(V v, const char *op) {
  if (rt_type(v) != T_STRING) {
    Buf b = {0};
    rt_print_to(&b, v, true);
    rt_error("java.lang.ClassCastException", "%s: expected a string, got %s", op, b.data ? b.data : "nil");
  }
  return (Str *)v;
}
const char *rt_cstr(V s) { return as_str(s, "string op")->data; }

/* ----------------------------------------------------- symbols/keywords */

typedef struct { V *items; size_t cap, n; } Intern;
static Intern kw_tab, sym_tab;

static uint32_t hstr(const char *s) {
  uint32_t h = 2166136261u;
  while (*s) { h ^= (uint8_t)*s++; h *= 16777619u; }
  return h;
}
static bool named_is(V v, const char *ns, const char *name) {
  Named *n = (Named *)v;
  if ((ns == NULL) != (n->ns == NIL)) return false;
  if (ns && strcmp(((Str *)n->ns)->data, ns)) return false;
  return !strcmp(((Str *)n->name)->data, name);
}
static pthread_mutex_t intern_lock = PTHREAD_MUTEX_INITIALIZER;

/* Interned names are permanent (malloc'd), so the lock is never held while
   collecting. */
static V intern_locked(Intern *t, uint32_t tag, const char *ns, const char *name);
static V intern(Intern *t, uint32_t tag, const char *ns, const char *name) {
  pthread_mutex_lock(&intern_lock);
  V v = intern_locked(t, tag, ns, name);
  pthread_mutex_unlock(&intern_lock);
  return v;
}
static V intern_locked(Intern *t, uint32_t tag, const char *ns, const char *name) {
  if ((t->n + 1) * 2 > t->cap) {
    size_t oc = t->cap;
    V *old = t->items;
    t->cap = oc ? oc * 2 : 256;
    t->items = calloc(t->cap, sizeof(V));
    for (size_t i = 0; i < oc; i++) {
      if (!old[i]) continue;
      Named *n = (Named *)old[i];
      uint32_t h = hstr(((Str *)n->name)->data) ^ (n->ns ? hstr(((Str *)n->ns)->data) * 31 : 0);
      size_t j = h & (t->cap - 1);
      while (t->items[j]) j = (j + 1) & (t->cap - 1);
      t->items[j] = old[i];
    }
    free(old);
  }
  uint32_t h = hstr(name) ^ (ns ? hstr(ns) * 31 : 0);
  size_t j = h & (t->cap - 1);
  while (t->items[j]) {
    if (named_is(t->items[j], ns, name)) return t->items[j];
    j = (j + 1) & (t->cap - 1);
  }
  Named *n = rt_alloc_perm(sizeof(Named));
  n->h.tag = tag;
  n->ns = ns ? rt_str_perm(ns, (int64_t)strlen(ns)) : NIL;
  n->name = rt_str_perm(name, (int64_t)strlen(name));
  t->items[j] = (V)n;
  t->n++;
  return (V)n;
}
V rt_keyword(const char *ns, const char *name) { return intern(&kw_tab, T_KEYWORD, ns, name); }
V rt_symbol(const char *ns, const char *name) { return intern(&sym_tab, T_SYMBOL, ns, name); }

static V make_named(V a, V b, bool kw) {
  const char *ns = b ? (a ? rt_cstr(a) : NULL) : NULL;
  const char *name;
  if (b) name = rt_cstr(b);
  else {
    int t = rt_type(a);
    if (t == T_KEYWORD || t == T_SYMBOL) {
      Named *n = (Named *)a;
      return kw ? rt_keyword(n->ns ? rt_cstr(n->ns) : NULL, rt_cstr(n->name))
                : rt_symbol(n->ns ? rt_cstr(n->ns) : NULL, rt_cstr(n->name));
    }
    if (t == T_NIL) return NIL;
    const char *full = rt_cstr(a);
    const char *slash = strchr(full, '/');
    if (slash && slash != full && slash[1]) {
      char *nsb = strndup(full, (size_t)(slash - full));
      V r = kw ? rt_keyword(nsb, slash + 1) : rt_symbol(nsb, slash + 1);
      free(nsb);
      return r;
    }
    name = full;
  }
  return kw ? rt_keyword(ns, name) : rt_symbol(ns, name);
}
V rt_keyword1(V a) { return make_named(a, NIL, true); }
V rt_keyword2(V a, V b) { return make_named(a, b, true); }
V rt_symbol1(V a) { return make_named(a, NIL, false); }
V rt_symbol2(V a, V b) { return make_named(a, b, false); }
V rt_name(V a) {
  int t = rt_type(a);
  if (t == T_STRING) return a;
  if (t == T_KEYWORD || t == T_SYMBOL) return ((Named *)a)->name;
  if (t == T_FUTURE) return rt_thread_name(a);       /* (.getName thread) */
  rt_error("java.lang.ClassCastException", "name: not a named thing");
}
V rt_namespace(V a) {
  int t = rt_type(a);
  if (t == T_KEYWORD || t == T_SYMBOL) return ((Named *)a)->ns;
  rt_error("java.lang.ClassCastException", "namespace: not a named thing");
}
static int64_t gensym_counter = 1000;
V rt_gensym1(V prefix) {
  char tmp[256];
  snprintf(tmp, sizeof tmp, "%s%lld", prefix ? rt_cstr(prefix) : "G__", (long long)__atomic_fetch_add(&gensym_counter, 1, __ATOMIC_RELAXED));
  return rt_symbol(NULL, tmp);
}
V rt_gensym0(void) { return rt_gensym1(NIL); }

/* --------------------------------------------------------------- chars */

static Char ascii_chars[128];
void rt_init_chars(void) {
  for (uint32_t cp = 0; cp < 128; cp++) { ascii_chars[cp].h.tag = T_CHAR; ascii_chars[cp].cp = cp; }
}
V rt_char(uint32_t cp) {
  if (cp < 128) return (V)&ascii_chars[cp];
  Char *c = NEW(Char, T_CHAR);
  c->cp = cp;
  return (V)c;
}
static void put_utf8(Buf *b, uint32_t cp) {
  char t[4];
  if (cp < 0x80) { buf_putc(b, (char)cp); return; }
  if (cp < 0x800) { t[0] = (char)(0xC0 | (cp >> 6)); t[1] = (char)(0x80 | (cp & 0x3F)); buf_put(b, t, 2); return; }
  if (cp < 0x10000) {
    t[0] = (char)(0xE0 | (cp >> 12)); t[1] = (char)(0x80 | ((cp >> 6) & 0x3F)); t[2] = (char)(0x80 | (cp & 0x3F));
    buf_put(b, t, 3);
    return;
  }
  t[0] = (char)(0xF0 | (cp >> 18)); t[1] = (char)(0x80 | ((cp >> 12) & 0x3F));
  t[2] = (char)(0x80 | ((cp >> 6) & 0x3F)); t[3] = (char)(0x80 | (cp & 0x3F));
  buf_put(b, t, 4);
}
V rt_to_char(V v) {
  if (rt_type(v) == T_CHAR) return v;
  return rt_char((uint32_t)rt_to_i64(v));
}
V rt_char_code(V v) { return FIX(((Char *)rt_to_char(v))->cp); }
V rt_char_is(V which, V c) {
  if (rt_type(c) != T_CHAR) rt_error("java.lang.ClassCastException", "expected a character");
  uint32_t cp = ((Char *)c)->cp;
  bool r = false;
  switch (FIXVAL(which)) {
  case 0: r = cp < 128 && isdigit((int)cp); break;
  case 1: r = cp < 128 ? isalpha((int)cp) : cp > 0xBF; break;
  case 2: r = cp < 128 && (isspace((int)cp) || (cp >= 0x1C && cp <= 0x1F)); break;
  case 3: r = cp < 128 ? isupper((int)cp) : false; break;
  case 4: r = cp < 128 ? islower((int)cp) : false; break;
  case 5: r = cp < 128 ? isalnum((int)cp) : cp > 0xBF; break;
  }
  return BOOL(r);
}

/* ------------------------------------------------------------ printing */

/* Java's Double.toString; `tagged` selects Clojure's ##Inf / ##NaN printing */
static void print_double_x(Buf *b, double d, bool tagged) {
  if (isnan(d)) { buf_puts(b, tagged ? "##NaN" : "NaN"); return; }
  if (isinf(d)) { buf_puts(b, d > 0 ? (tagged ? "##Inf" : "Infinity") : (tagged ? "##-Inf" : "-Infinity")); return; }
  if (d == 0) { buf_puts(b, signbit(d) ? "-0.0" : "0.0"); return; }
  /* shortest representation that round-trips, of at least two digits: when
     one digit would do, Java picks the closest two (4.9E-324, not 5.0E-324) */
  char tmp[64];
  int prec;
  for (prec = 2; prec <= 17; prec++) {
    snprintf(tmp, sizeof tmp, "%.*e", prec - 1, d);
    if (strtod(tmp, NULL) == d) break;
  }
  /* tmp = [-]D.DDDDe[+-]XX ; extract digits and exponent */
  char digits[32];
  int nd = 0, exp10;
  const char *p = tmp;
  bool neg = false;
  if (*p == '-') { neg = true; p++; }
  for (; *p && *p != 'e'; p++) if (isdigit((unsigned char)*p)) digits[nd++] = *p;
  exp10 = atoi(p + 1);
  while (nd > 1 && digits[nd - 1] == '0') nd--;
  digits[nd] = 0;
  if (neg) buf_putc(b, '-');
  double ad = fabs(d);
  if (ad >= 1e-3 && ad < 1e7) {
    if (exp10 >= 0) {
      for (int i = 0; i <= exp10; i++) buf_putc(b, i < nd ? digits[i] : '0');
      buf_putc(b, '.');
      if (nd > exp10 + 1) buf_put(b, digits + exp10 + 1, (size_t)(nd - exp10 - 1));
      else buf_putc(b, '0');
    } else {
      buf_puts(b, "0.");
      for (int i = 0; i < -exp10 - 1; i++) buf_putc(b, '0');
      buf_put(b, digits, (size_t)nd);
    }
  } else {
    buf_putc(b, digits[0]);
    buf_putc(b, '.');
    if (nd > 1) buf_put(b, digits + 1, (size_t)(nd - 1));
    else buf_putc(b, '0');
    char e[16];
    snprintf(e, sizeof e, "E%d", exp10);
    buf_puts(b, e);
  }
}

static void print_double(Buf *b, double d) { print_double_x(b, d, true); }

/* str / format %s use toString, which differs from printing only for doubles */
/* (str v): Java's toString. A string, character or number is its text; a
   collection prints readably, as Clojure's collections' toString does
   ("[1 \"x\"]"). */
static void to_string(Buf *b, V v) {
  switch (rt_type(v)) {
  case T_DOUBLE: print_double_x(b, ((Double *)v)->d, false); return;
  case T_SBUF: buf_put(b, ((SBuf *)v)->data, (size_t)((SBuf *)v)->len); return;
  case T_FILE: { Str *p = (Str *)((File *)v)->path; buf_put(b, p->data, (size_t)p->len); return; }
  case T_HOBJ: {
    V f = rt_hobj_opt(((HObj *)v)->cls, rt_keyword(NULL, "str"));
    if (f) { V r = rt_call(f, 1, &v); rt_print_to(b, r, false); return; }
    char q[200]; snprintf(q, sizeof q, "%s@%x", rt_cstr(((HObj *)v)->cls), (unsigned)rt_hash32(v)); buf_puts(b, q);
    return;
  }
  case T_STREAM:
    if (((Stream *)v)->kind == 3 /* SK_SINK */) {
      Str *t = (Str *)rt_io_sink_string((Stream *)v);
      buf_put(b, t->data, (size_t)t->len);
      return;
    }
    { char q[160]; snprintf(q, sizeof q, "%s@%x", ((Stream *)v)->cls, (unsigned)rt_hash32(v)); buf_puts(b, q); }
    return;
  case T_REGEX: { Str *src = (Str *)((Regex *)v)->src; buf_put(b, src->data, (size_t)src->len); return; }
  case T_FUTURE: if (rt_thread_text(b, v)) return; rt_print_to(b, v, true); return;
  case T_UUID: { char t[37]; rt_uuid_text(v, t); buf_puts(b, t); return; }
  case T_INSTANCE: rt_print_instance(b, v, false); return;
  case T_TYPE: buf_puts(b, ((TypeObj *)v)->cname); return;
  case T_STRING: case T_CHAR: case T_EXC: case T_NIL: case T_TRUE: case T_FALSE: case T_LONG:
  case T_RATIO: case T_KEYWORD: case T_SYMBOL:
    rt_print_to(b, v, false); return;
  default: rt_print_to(b, v, true); return;
  }
}

static void print_str_readably(Buf *b, Str *s) {
  buf_putc(b, '"');
  for (int64_t i = 0; i < s->len; i++) {
    char c = s->data[i];
    switch (c) {
    case '"': buf_puts(b, "\\\""); break;
    case '\\': buf_puts(b, "\\\\"); break;
    case '\n': buf_puts(b, "\\n"); break;
    case '\t': buf_puts(b, "\\t"); break;
    case '\r': buf_puts(b, "\\r"); break;
    case '\b': buf_puts(b, "\\b"); break;
    case '\f': buf_puts(b, "\\f"); break;
    default: buf_putc(b, c);
    }
  }
  buf_putc(b, '"');
}

static void print_named(Buf *b, V v) {
  Named *n = (Named *)v;
  if (v->tag == T_KEYWORD) buf_putc(b, ':');
  if (n->ns) { buf_put(b, ((Str *)n->ns)->data, (size_t)((Str *)n->ns)->len); buf_putc(b, '/'); }
  buf_put(b, ((Str *)n->name)->data, (size_t)((Str *)n->name)->len);
}

static void print_seq(Buf *b, V s, bool r, const char *open, const char *close) {
  buf_puts(b, open);
  bool first = true;
  for (s = rt_seq(s); s; s = rt_next(s)) {
    if (!first) buf_putc(b, ' ');
    first = false;
    rt_print_to(b, rt_first(s), r);
  }
  buf_puts(b, close);
}

void rt_print_to(Buf *b, V v, bool r) {
  char tmp[64];
  switch (rt_type(v)) {
  case T_NIL: buf_puts(b, "nil"); return;
  case T_TRUE: buf_puts(b, "true"); return;
  case T_FALSE: buf_puts(b, "false"); return;
  case T_LONG: snprintf(tmp, sizeof tmp, "%lld", (long long)rt_to_i64(v)); buf_puts(b, tmp); return;
  case T_DOUBLE: print_double(b, ((Double *)v)->d); return;
  case T_RATIO:
    snprintf(tmp, sizeof tmp, "%lld/%lld", (long long)((Ratio *)v)->num, (long long)((Ratio *)v)->den);
    buf_puts(b, tmp);
    return;
  case T_CHAR: {
    uint32_t cp = ((Char *)v)->cp;
    if (!r) { put_utf8(b, cp); return; }
    switch (cp) {
    case '\n': buf_puts(b, "\\newline"); return;
    case ' ': buf_puts(b, "\\space"); return;
    case '\t': buf_puts(b, "\\tab"); return;
    case '\r': buf_puts(b, "\\return"); return;
    case '\b': buf_puts(b, "\\backspace"); return;
    case '\f': buf_puts(b, "\\formfeed"); return;
    }
    buf_putc(b, '\\');
    put_utf8(b, cp);
    return;
  }
  case T_STRING:
    if (r) print_str_readably(b, (Str *)v);
    else buf_put(b, ((Str *)v)->data, (size_t)((Str *)v)->len);
    return;
  case T_KEYWORD: case T_SYMBOL: print_named(b, v); return;
  case T_EMPTY: case T_CONS: case T_LAZY: case T_VSEQ: case T_RSEQ: print_seq(b, v, r, "(", ")"); return;
  case T_VECTOR: print_seq(b, v, r, "[", "]"); return;
  case T_UUID: { char t[37]; rt_uuid_text(v, t); buf_puts(b, "#uuid \""); buf_puts(b, t); buf_puts(b, "\""); return; }
  case T_INSTANCE: rt_print_instance(b, v, r); return;
  case T_TYPE: buf_puts(b, ((TypeObj *)v)->cname); return;
  case T_PROTOCOL: {
    Named *n = (Named *)((Protocol *)v)->name;
    buf_puts(b, "{:on-interface ");
    if (n->ns) { buf_puts(b, rt_cstr(n->ns)); buf_putc(b, '.'); }
    buf_puts(b, rt_cstr(n->name));
    buf_puts(b, "}");
    return;
  }
  case T_HOBJ: {
    V f = rt_hobj_opt(((HObj *)v)->cls, rt_keyword(NULL, "print"));
    if (f) { V r = rt_call(f, 1, &v); rt_print_to(b, r, false); return; }
    char q[60];
    buf_puts(b, "#object[");
    buf_puts(b, rt_cstr(((HObj *)v)->cls));
    snprintf(q, sizeof q, " %p ", (void *)v); buf_puts(b, q);
    rt_print_to(b, rt_str_n(1, &v), true);
    buf_puts(b, "]");
    return;
  }
  case T_FILE: {
    buf_puts(b, "#object[java.io.File ");
    char q[40]; snprintf(q, sizeof q, "%p ", (void *)v); buf_puts(b, q);
    rt_print_to(b, ((File *)v)->path, true);
    buf_puts(b, "]");
    return;
  }
  case T_MATCHER: {
    Matcher *m = (Matcher *)v;
    char q[80];
    snprintf(q, sizeof q, "#object[java.util.regex.Matcher %p \"java.util.regex.Matcher[pattern=", (void *)v);
    buf_puts(b, q);
    Str *p = (Str *)((Regex *)m->re)->src;
    buf_put(b, p->data, (size_t)p->len);
    snprintf(q, sizeof q, " region=%lld,%lld lastmatch=", (long long)rt_to_i64(rt_matcher_region_start(v)), (long long)rt_to_i64(rt_matcher_region_end(v)));
    buf_puts(b, q);
    if (m->first >= 0) buf_put(b, ((Str *)m->str)->data + m->first, (size_t)(m->last - m->first));
    buf_puts(b, "]\"]");
    return;
  }
  case T_STREAM: {
    char q[200];
    const char *c = ((Stream *)v)->cls;
    snprintf(q, sizeof q, "#object[%s %p \"%s@%x\"]", c, (void *)v, c, (unsigned)rt_hash32(v));
    buf_puts(b, q);
    return;
  }
  case T_ARRAY: case T_PARR: {
    char q[128];
    const char *sig = rt_type(v) == T_ARRAY ? "[Ljava.lang.Object;" : rt_parr_sig(v);
    snprintf(q, sizeof q, "#object[\"%s\" %p \"%s@%x\"]", sig, (void *)v, sig, (unsigned)rt_hash32(v));
    buf_puts(b, q);
    return;
  }
  case T_SBUF: {
    SBuf *sb = (SBuf *)v;
    if (!r) { buf_put(b, sb->data, (size_t)sb->len); return; }
    snprintf(tmp, sizeof tmp, "#object[java.lang.StringBuilder %p ", (void *)v);
    buf_puts(b, tmp);
    Str *s = (Str *)rt_str_from(sb->data, sb->len);
    print_str_readably(b, s);
    buf_putc(b, ']');
    return;
  }
  case T_POINTER: {
    char tmp[64];
    snprintf(tmp, sizeof tmp, "#object[cclojure.c.Pointer %p]", ((Pointer *)v)->p);
    buf_puts(b, tmp);
    return;
  }
  case T_SET: print_seq(b, v, r, "#{", "}"); return;
  case T_QUEUE:
    /* Clojure has no print method for queues: the JVM's object form */
  {
    char q[128];
    snprintf(q, sizeof q, "#object[clojure.lang.PersistentQueue %p \"clojure.lang.PersistentQueue@%x\"]",
             (void *)v, (unsigned)rt_hash32(v));
    buf_puts(b, q);
    return;
  }
  case T_AMAP: case T_HMAP: {
    buf_putc(b, '{');
    bool first = true;
    for (V s = rt_seq(v); s; s = rt_next(s)) {
      if (!first) buf_puts(b, ", ");
      first = false;
      V e = rt_first(s);
      rt_print_to(b, rt_key(e), r);
      buf_putc(b, ' ');
      rt_print_to(b, rt_val(e), r);
    }
    buf_putc(b, '}');
    return;
  }
  case T_FN:
    buf_puts(b, "#object[");
    buf_puts(b, ((Fn *)v)->name ? ((Fn *)v)->name : "fn");
    buf_puts(b, "]");
    return;
  case T_ATOM: case T_VOLATILE: case T_REF:
    buf_puts(b, v->tag == T_ATOM ? "#object[clojure.lang.Atom {:status :ready, :val "
                : v->tag == T_REF ? "#object[clojure.lang.Ref {:status :ready, :val "
                : "#object[clojure.lang.Volatile {:status :ready, :val ");
    rt_print_to(b, rt_deref(v), true);
    buf_puts(b, "}]");
    return;
  case T_AGENT:
    buf_puts(b, "#object[clojure.lang.Agent {:status :ready, :val ");
    rt_print_to(b, rt_deref(v), true);
    buf_puts(b, "}]");
    return;
  case T_FUTURE:
    rt_print_future(b, v);
    return;
  case T_DELAY:
    if (((Lazy *)v)->realized == LAZY_DONE) {
      buf_puts(b, "#object[clojure.lang.Delay {:status :ready, :val ");
      rt_print_to(b, ((Lazy *)v)->val, true);
      buf_puts(b, "}]");
    } else buf_puts(b, "#object[clojure.lang.Delay {:status :pending, :val nil}]");
    return;
  case T_REDUCED:
    buf_puts(b, "#object[clojure.lang.Reduced {:status :ready, :val ");
    rt_print_to(b, ((Reduced *)v)->val, true);
    buf_puts(b, "}]");
    return;
  case T_REGEX:
    buf_puts(b, "#\"");
    buf_put(b, ((Str *)((Regex *)v)->src)->data, (size_t)((Str *)((Regex *)v)->src)->len);
    buf_putc(b, '"');
    return;
  case T_EXC: {
    Exc *e = (Exc *)v;
    buf_puts(b, "#error {:cause ");
    rt_print_to(b, e->msg, true);
    if (e->data) { buf_puts(b, ", :data "); rt_print_to(b, e->data, true); }
    buf_puts(b, ", :via [{:type ");
    buf_puts(b, e->cls);
    buf_puts(b, "}]}");
    return;
  }
  }
  buf_puts(b, "#<unknown>");
}

/* ----------------------------------------------------------------- output */

/* with-out-str captures output in a per-thread stack of buffers */
static void out_write(const char *s, size_t n) {
  if (rt_out_depth > 0) { buf_put(&rt_self->out_stack[rt_out_depth - 1], s, n); return; }
  V o = rt_cur_out();
  if (o != rt_out_root) { rt_io_write_utf8(o, s, n); return; }
  rt_blocking_enter();                 /* a full pipe blocks */
  fwrite(s, 1, n, stdout);
  rt_blocking_leave();
}
void rt_flush_all(void) {
  bool running = rt_self && rt_self->state == RT_RUNNING;
  if (running) rt_blocking_enter();
  fflush(stdout);
  if (running) rt_blocking_leave();
}

V rt_push_out(void) {
  if (rt_out_depth == RT_MAX_OUT) rt_error("java.lang.IllegalStateException", "with-out-str nested too deeply");
  Buf *b = &rt_self->out_stack[rt_out_depth++];
  b->len = 0;
  if (b->data) b->data[0] = 0;
  return NIL;
}
V rt_pop_out(void) {
  if (!rt_out_depth) return rt_str_from("", 0);
  Buf *b = &rt_self->out_stack[--rt_out_depth];
  V s = rt_str_from(b->data ? b->data : "", (int64_t)b->len);
  b->len = 0;
  return s;
}

static void print_args(Buf *b, int n, V *a, bool r) {
  for (int i = 0; i < n; i++) {
    if (i) buf_putc(b, ' ');
    rt_print_to(b, a[i], r);
  }
}
static V emit_args(int n, V *a, bool r, bool nl) {
  Buf b = {0};
  print_args(&b, n, a, r);
  if (nl) buf_putc(&b, '\n');
  if (b.len) out_write(b.data, b.len);
  free(b.data);
  return NIL;
}
V rt_println_n(int n, V *a) { return emit_args(n, a, false, true); }
V rt_print_n(int n, V *a) { return emit_args(n, a, false, false); }
V rt_prn_n(int n, V *a) { return emit_args(n, a, true, true); }
V rt_pr_n(int n, V *a) { return emit_args(n, a, true, false); }
V rt_newline(void) { out_write("\n", 1); return NIL; }
V rt_flush(void) {
  if (rt_out_depth) return NIL;
  V o = rt_cur_out();
  if (o == rt_out_root) rt_flush_all(); else rt_io_flush(o);
  return NIL;
}
V rt_print_err_n(int n, V *a) {
  fflush(stdout);
  Buf b = {0};
  print_args(&b, n, a, false);
  buf_putc(&b, '\n');
  V e = rt_cur_err();
  if (e == rt_err_root) fwrite(b.data, 1, b.len, stderr); else rt_io_write_utf8(e, b.data, b.len);
  free(b.data);
  return NIL;
}
static V args_str(int n, V *a, bool r, bool nl) {
  Buf b = {0};
  print_args(&b, n, a, r);
  if (nl) buf_putc(&b, '\n');
  return buf_to_str(&b);
}
V rt_pr_str_n(int n, V *a) { return args_str(n, a, true, false); }
V rt_prn_str_n(int n, V *a) { return args_str(n, a, true, true); }
V rt_print_str_n(int n, V *a) { return args_str(n, a, false, false); }
V rt_println_str_n(int n, V *a) { return args_str(n, a, false, true); }

V rt_str_n(int n, V *a) {
  if (n == 1 && rt_type(a[0]) == T_STRING) return a[0];
  Buf b = {0};
  for (int i = 0; i < n; i++)
    if (a[i] != NIL) to_string(&b, a[i]);
  return buf_to_str(&b);
}

V rt_read_line(void) {
  fflush(stdout);
  return rt_io_read_line(rt_cur_in());
}
V rt_slurp(V path) {
  if (rt_type(path) == T_STREAM) return rt_io_slurp(path);
  if (rt_type(path) == T_FILE) path = ((File *)path)->path;
  FILE *f = fopen(rt_cstr(path), "rb");
  if (!f) rt_error("java.io.FileNotFoundException", "%s (No such file or directory)", rt_cstr(path));
  Buf b = {0};
  char tmp[8192];
  size_t n;
  rt_blocking_enter();
  while ((n = fread(tmp, 1, sizeof tmp, f)) > 0) buf_put(&b, tmp, n);
  fclose(f);
  rt_blocking_leave();
  return buf_to_str(&b);
}
static V spit_mode(V path, V content, const char *mode) {
  if (rt_type(path) == T_STREAM) {
    rt_io_write_str(path, rt_str_n(1, &content));
    rt_io_close(path);
    return NIL;
  }
  if (rt_type(path) == T_FILE) path = ((File *)path)->path;
  FILE *f = fopen(rt_cstr(path), mode);
  if (!f) rt_error("java.io.FileNotFoundException", "%s (cannot open)", rt_cstr(path));
  Str *t = (Str *)rt_str_n(1, &content);
  fwrite(t->data, 1, (size_t)t->len, f);
  fclose(f);
  return NIL;
}
V rt_spit(V path, V content) { return spit_mode(path, content, "wb"); }
V rt_spit_append(V path, V content) { return spit_mode(path, content, "ab"); }

/* -------------------------------------------------------------- format */

static void group_digits(Buf *b, const char *num) {
  const char *p = num;
  if (*p == '-' || *p == '+') buf_putc(b, *p++);
  const char *dot = strchr(p, '.');
  size_t intlen = dot ? (size_t)(dot - p) : strlen(p);
  for (size_t i = 0; i < intlen; i++) {
    buf_putc(b, p[i]);
    if ((intlen - i - 1) % 3 == 0 && i + 1 < intlen) buf_putc(b, ',');
  }
  if (dot) buf_puts(b, dot);
}

V rt_format_n(int n, V *a) {
  if (n < 1) rt_error("clojure.lang.ArityException", "Wrong number of args (0) passed to: clojure.core/format");
  const char *f = rt_cstr(a[0]);
  Buf b = {0};
  int ai = 1;
  for (const char *p = f; *p; p++) {
    if (*p != '%') { buf_putc(&b, *p); continue; }
    p++;
    char flags[8] = {0};
    int nf = 0;
    while (*p && strchr("-+ 0,#(", *p) && nf < 7) flags[nf++] = *p++;
    int width = -1, prec = -1;
    if (isdigit((unsigned char)*p)) { width = 0; while (isdigit((unsigned char)*p)) width = width * 10 + (*p++ - '0'); }
    if (*p == '.') { p++; prec = 0; while (isdigit((unsigned char)*p)) prec = prec * 10 + (*p++ - '0'); }
    char conv = *p;
    if (!conv) break;
    if (conv == '%') { buf_putc(&b, '%'); continue; }
    if (conv == 'n') { buf_putc(&b, '\n'); continue; }
    if (ai >= n) rt_error("java.util.MissingFormatArgumentException", "Format specifier '%%%c'", conv);
    V arg = a[ai++];
    bool comma = strchr(flags, ',') != NULL;
    char cflags[8] = {0};
    int ncf = 0;
    for (int i = 0; i < nf; i++) if (flags[i] != ',' && flags[i] != '(') cflags[ncf++] = flags[i];
    char spec[48], out[512];
    Buf piece = {0};
    switch (conv) {
    case 'd': {
      if (rt_type(arg) != T_LONG) rt_error("java.util.IllegalFormatConversionException", "d != %s", rt_cstr(((Named *)rt_type_of(arg))->name));
      snprintf(out, sizeof out, "%lld", (long long)rt_to_i64(arg));
      if (comma) { group_digits(&piece, out); } else buf_puts(&piece, out);
      if (strchr(cflags, '+') && rt_to_i64(arg) >= 0) { Buf t = {0}; buf_putc(&t, '+'); buf_puts(&t, piece.data); free(piece.data); piece = t; }
      break;
    }
    case 'f': case 'e': case 'g': case 'E': case 'G': {
      if (rt_type(arg) == T_LONG) rt_error("java.util.IllegalFormatConversionException", "%c != java.lang.Long", conv);
      snprintf(spec, sizeof spec, "%%%s.%d%c", strchr(cflags, '+') ? "+" : "", prec < 0 ? 6 : prec, conv);
      snprintf(out, sizeof out, spec, rt_to_double(arg));
      if (comma) group_digits(&piece, out); else buf_puts(&piece, out);
      break;
    }
    case 'x': case 'X': case 'o':
      snprintf(spec, sizeof spec, "%%ll%c", conv);
      snprintf(out, sizeof out, spec, (long long)rt_to_i64(arg));
      buf_puts(&piece, out);
      break;
    case 'c':
      put_utf8(&piece, ((Char *)rt_to_char(arg))->cp);
      break;
    case 'b': case 'B':
      buf_puts(&piece, arg == NIL || arg == FALSE_V ? "false" : "true");
      break;
    case 's': case 'S':
      if (arg == NIL) buf_puts(&piece, "null");
      else to_string(&piece, arg);
      if (prec >= 0 && piece.len > (size_t)prec) { piece.len = (size_t)prec; piece.data[prec] = 0; }
      if (conv == 'S') for (size_t i = 0; i < piece.len; i++) piece.data[i] = (char)toupper((unsigned char)piece.data[i]);
      break;
    default:
      rt_error("java.util.UnknownFormatConversionException", "Conversion = '%c'", conv);
    }
    const char *body = piece.data ? piece.data : "";
    int len = (int)strlen(body);
    if (width > len) {
      bool left = strchr(cflags, '-') != NULL;
      bool zero = strchr(cflags, '0') != NULL && !left && strchr("dfeEgGxXo", conv);
      if (left) { buf_puts(&b, body); for (int i = len; i < width; i++) buf_putc(&b, ' '); }
      else if (zero) {
        const char *q = body;
        if (*q == '-' || *q == '+') buf_putc(&b, *q++);
        for (int i = len; i < width; i++) buf_putc(&b, '0');
        buf_puts(&b, q);
      } else { for (int i = len; i < width; i++) buf_putc(&b, ' '); buf_puts(&b, body); }
    } else buf_puts(&b, body);
    free(piece.data);
  }
  return buf_to_str(&b);
}

/* -------------------------------------------------------- StringBuilder */

static SBuf *as_sb(V v) {
  if (rt_type(v) != T_SBUF) rt_error("java.lang.ClassCastException", "expected a StringBuilder");
  return (SBuf *)v;
}

static void sb_put(SBuf *sb, const char *p, int64_t n) {
  if (sb->len + n > sb->cap) {
    int64_t cap = sb->cap * 2 > sb->len + n ? sb->cap * 2 : sb->len + n + 16;
    char *d = rt_alloc((size_t)cap);
    if (sb->len) memcpy(d, sb->data, (size_t)sb->len);
    sb->data = d;
    sb->cap = cap;
  }
  memcpy(sb->data + sb->len, p, (size_t)n);
  sb->len += n;
  for (int64_t i = 0; i < n; i++) if ((p[i] & 0xC0) != 0x80) sb->ncp++;
}

V rt_sb_new(V init) {
  SBuf *sb = NEW(SBuf, T_SBUF);
  int64_t cap = rt_type(init) == T_LONG ? rt_to_i64(init) : 16;
  if (cap < 0) rt_error("java.lang.NegativeArraySizeException", "%lld", (long long)cap);
  sb->cap = cap > 16 ? cap : 16;
  sb->data = rt_alloc((size_t)sb->cap);
  if (rt_type(init) == T_STRING) sb_put(sb, ((Str *)init)->data, ((Str *)init)->len);
  else if (init != NIL && rt_type(init) != T_LONG) rt_sb_append((V)sb, init);
  return (V)sb;
}

V rt_sb_append(V v, V x) {
  SBuf *sb = as_sb(v);
  switch (rt_type(x)) {
  case T_NIL: sb_put(sb, "null", 4); break;
  case T_STRING: sb_put(sb, ((Str *)x)->data, ((Str *)x)->len); break;
  default: {
    Buf b = {0};
    to_string(&b, x);
    sb_put(sb, b.data ? b.data : "", (int64_t)b.len);
    free(b.data);
  }
  }
  return v;
}

V rt_sb_length(V v) { return FIX(as_sb(v)->ncp); }

/* .setLength: cut to n characters, or pad with U+0000 to n */
V rt_sb_set_length(V v, V nv) {
  SBuf *sb = as_sb(v);
  int64_t n = rt_to_i64(nv);
  if (n < 0) rt_error("java.lang.StringIndexOutOfBoundsException", "length %lld", (long long)n);
  if (n >= sb->ncp) {
    while (sb->ncp < n) sb_put(sb, "", 1);
  } else {
    int64_t i = 0, c = 0;
    while (i < sb->len && c < n) {
      i++;
      while (i < sb->len && (sb->data[i] & 0xC0) == 0x80) i++;
      c++;
    }
    sb->len = i;
    sb->ncp = n;
  }
  return NIL;
}

V rt_sb_p(V x) { return BOOL(rt_type(x) == T_SBUF); }

/* ----------------------------------------------------- string functions */

static int64_t byte_offset(Str *s, int64_t cp_index) {
  if (s->ncp == s->len || s->ncp < 0) {
    rt_count_c((V)s);
    if (s->ncp == s->len) return cp_index;
  }
  int64_t i = 0, c = 0;
  while (i < s->len && c < cp_index) {
    i++;
    while (i < s->len && (s->data[i] & 0xC0) == 0x80) i++;
    c++;
  }
  return i;
}
static int64_t cp_index_of(Str *s, int64_t byte_off) {
  int64_t c = 0;
  for (int64_t i = 0; i < byte_off; i++) if ((s->data[i] & 0xC0) != 0x80) c++;
  return c;
}

V rt_subs3(V sv, V start, V end) {
  Str *s = as_str(sv, "subs");
  int64_t n = rt_count_c(sv), a = rt_to_i64(start), e = rt_to_i64(end);
  if (a < 0 || e > n || a > e)
    rt_error("java.lang.StringIndexOutOfBoundsException", "begin %lld, end %lld, length %lld", (long long)a, (long long)e, (long long)n);
  int64_t ba = byte_offset(s, a), be = byte_offset(s, e);
  return rt_str_from(s->data + ba, be - ba);
}
V rt_subs2(V s, V start) { return rt_subs3(s, start, rt_count(s)); }

static V map_bytes(V sv, int (*f)(int)) {
  Str *s = as_str(sv, "case");
  Str *r = (Str *)rt_str_from(s->data, s->len);
  for (int64_t i = 0; i < r->len; i++)
    if (!(r->data[i] & 0x80)) r->data[i] = (char)f((unsigned char)r->data[i]);
  return (V)r;
}
V rt_str_upper(V s) { return map_bytes(s, toupper); }
V rt_str_lower(V s) { return map_bytes(s, tolower); }
V rt_str_capitalize(V sv) {
  Str *s = as_str(sv, "capitalize");
  if (s->len == 0) return sv;
  Str *r = (Str *)rt_str_lower(sv);
  if (!(r->data[0] & 0x80)) r->data[0] = (char)toupper((unsigned char)r->data[0]);
  return (V)r;
}
static bool ws(char c) { return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' || c == '\v' || (c >= 0x1c && c <= 0x1f); }
V rt_str_trim(V sv) {
  Str *s = as_str(sv, "trim");
  int64_t a = 0, e = s->len;
  while (a < e && ws(s->data[a])) a++;
  while (e > a && ws(s->data[e - 1])) e--;
  return rt_str_from(s->data + a, e - a);
}
V rt_str_triml(V sv) {
  Str *s = as_str(sv, "triml");
  int64_t a = 0;
  while (a < s->len && ws(s->data[a])) a++;
  return rt_str_from(s->data + a, s->len - a);
}
V rt_str_trimr(V sv) {
  Str *s = as_str(sv, "trimr");
  int64_t e = s->len;
  while (e > 0 && ws(s->data[e - 1])) e--;
  return rt_str_from(s->data, e);
}
V rt_str_trim_newline(V sv) {
  Str *s = as_str(sv, "trim-newline");
  int64_t e = s->len;
  while (e > 0 && (s->data[e - 1] == '\n' || s->data[e - 1] == '\r')) e--;
  return rt_str_from(s->data, e);
}
V rt_str_blank_p(V sv) {
  if (sv == NIL) return TRUE_V;
  Str *s = as_str(sv, "blank?");
  for (int64_t i = 0; i < s->len; i++) if (!ws(s->data[i])) return FALSE_V;
  return TRUE_V;
}
V rt_str_starts_with(V sv, V pv) {
  Str *s = as_str(sv, "starts-with?"), *p = as_str(pv, "starts-with?");
  return BOOL(p->len <= s->len && !memcmp(s->data, p->data, (size_t)p->len));
}
V rt_str_ends_with(V sv, V pv) {
  Str *s = as_str(sv, "ends-with?"), *p = as_str(pv, "ends-with?");
  return BOOL(p->len <= s->len && !memcmp(s->data + s->len - p->len, p->data, (size_t)p->len));
}
static int64_t find_bytes(Str *s, Str *p, int64_t from) {
  if (p->len == 0) return from <= s->len ? from : -1;
  for (int64_t i = from; i + p->len <= s->len; i++)
    if (!memcmp(s->data + i, p->data, (size_t)p->len)) return i;
  return -1;
}
V rt_str_includes(V sv, V pv) {
  Str *p = rt_type(pv) == T_CHAR ? (Str *)rt_str_n(1, &pv) : as_str(pv, "includes?");
  return BOOL(find_bytes(as_str(sv, "includes?"), p, 0) >= 0);
}
V rt_str_index_of3(V sv, V pv, V from) {
  Str *s = as_str(sv, "index-of");
  Str *p = rt_type(pv) == T_CHAR ? (Str *)rt_str_n(1, &pv) : as_str(pv, "index-of");
  int64_t i = find_bytes(s, p, byte_offset(s, rt_to_i64(from)));
  return i < 0 ? NIL : FIX(cp_index_of(s, i));
}
V rt_str_index_of2(V s, V p) { return rt_str_index_of3(s, p, FIX(0)); }
V rt_str_last_index_of(V sv, V pv) {
  Str *s = as_str(sv, "last-index-of");
  Str *p = rt_type(pv) == T_CHAR ? (Str *)rt_str_n(1, &pv) : as_str(pv, "last-index-of");
  for (int64_t i = s->len - p->len; i >= 0; i--)
    if (!memcmp(s->data + i, p->data, (size_t)p->len)) return FIX(cp_index_of(s, i));
  return NIL;
}
V rt_str_join2(V sep, V coll) {
  Buf b = {0};
  bool first = true;
  for (V s = rt_seq(coll); s; s = rt_next(s)) {
    if (!first && sep) to_string(&b, sep);
    first = false;
    V x = rt_first(s);
    if (x) to_string(&b, x);   /* (str x), as clojure.string/join has it */
  }
  return buf_to_str(&b);
}
V rt_str_join1(V coll) { return rt_str_join2(NIL, coll); }
V rt_str_reverse(V sv) {
  Str *s = as_str(sv, "reverse");
  Str *r = (Str *)rt_str_from(s->data, s->len);
  int64_t j = s->len;
  for (int64_t i = 0; i < s->len;) {
    int64_t k = i + 1;
    while (k < s->len && (s->data[k] & 0xC0) == 0x80) k++;
    j -= (k - i);
    memcpy(r->data + j, s->data + i, (size_t)(k - i));
    i = k;
  }
  return (V)r;
}
V rt_str_escape(V sv, V cmap) {
  V s = rt_seq(sv);
  Buf b = {0};
  for (; s; s = rt_next(s)) {
    V c = rt_first(s);
    V args[1] = {c};
    V r = rt_call(cmap, 1, args);
    to_string(&b, r ? r : c);
  }
  return buf_to_str(&b);
}

/* --------------------------------------------------------------- regex */

/* java.util.regex: Pattern (T_REGEX), Matcher (T_MATCHER), and what
 * clojure.core and clojure.string build on them. The engine is regex.c;
 * offsets are bytes of the UTF-8 text inside, code points outside. */

static V compile_regex(V src, int flags) {
  Str *s = as_str(src, "re-pattern");
  char err[1024];
  ReProg *g = rt_re_compile(s->data, s->len, flags, err, sizeof err);
  if (!g) rt_error("java.util.regex.PatternSyntaxException", "%s", err);
  Regex *x = rt_alloc_perm(sizeof(Regex));
  x->h.tag = T_REGEX;
  x->src = rt_str_perm(s->data, s->len);
  x->prog = g;
  x->ngroups = rt_re_ngroups(g);
  x->flags = flags;
  return (V)x;
}
V rt_re_pattern(V s) { return rt_type(s) == T_REGEX ? s : compile_regex(s, 0); }
V rt_re_pattern2(V s, V flags) { return compile_regex(s, (int)rt_to_i64(flags)); }
V rt_pattern_p(V x) { return BOOL(rt_type(x) == T_REGEX); }
V rt_matcher_p(V x) { return BOOL(rt_type(x) == T_MATCHER); }

static Regex *as_regex(V re) {
  if (rt_type(re) != T_REGEX)
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.util.regex.Pattern", rt_type_name(re));
  return (Regex *)re;
}
V rt_re_flags(V re) { return FIX(as_regex(re)->flags); }

/* Pattern.quote: \Q…\E, with each \E inside broken up */
V rt_re_quote(V sv) {
  Str *s = as_str(sv, "quote");
  Buf b = {0};
  buf_puts(&b, "\\Q");
  for (int64_t i = 0; i < s->len; i++) {
    if (s->data[i] == '\\' && i + 1 < s->len && s->data[i + 1] == 'E') { buf_puts(&b, "\\E\\\\E\\Q"); i++; continue; }
    buf_putc(&b, s->data[i]);
  }
  buf_puts(&b, "\\E");
  return buf_to_str(&b);
}
V rt_re_quote_replacement(V sv) {
  Str *s = as_str(sv, "quoteReplacement");
  Buf b = {0};
  for (int64_t i = 0; i < s->len; i++) {
    if (s->data[i] == '\\' || s->data[i] == '$') buf_putc(&b, '\\');
    buf_putc(&b, s->data[i]);
  }
  return b.data ? buf_to_str(&b) : sv;
}

/* --- matchers */

static Matcher *as_matcher(V m) {
  if (rt_type(m) != T_MATCHER)
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.util.regex.Matcher", rt_type_name(m));
  return (Matcher *)m;
}
static int nslots(Matcher *m) { return 2 * (((Regex *)m->re)->ngroups + 1); }
static void m_reset(Matcher *m) {
  Str *s = (Str *)m->str;
  m->from = 0; m->to = s->len;
  m->first = -1; m->last = 0; m->oldlast = -1; m->append = 0;
  for (int i = 0; i < nslots(m); i++) m->caps[i] = -1;
}
V rt_re_matcher(V re, V sv) {
  Regex *x = as_regex(re);
  as_str(sv, "re-matcher");
  Matcher *m = rt_alloc(sizeof(Matcher) + sizeof(int64_t) * (size_t)(2 * (x->ngroups + 1)));
  m->h.tag = T_MATCHER;
  m->re = re; m->str = sv;
  m_reset(m);
  return (V)m;
}
V rt_matcher_reset1(V mv) { m_reset(as_matcher(mv)); return mv; }
V rt_matcher_reset2(V mv, V sv) {
  Matcher *m = as_matcher(mv);
  as_str(sv, "reset");
  m->str = sv;
  m_reset(m);
  return mv;
}
V rt_matcher_pattern(V mv) { return as_matcher(mv)->re; }

/* runs the pattern over the region; true and the groups set on a match */
static bool m_run(Matcher *m, int64_t from, int mode) {
  Str *s = (Str *)m->str;
  Regex *x = (Regex *)m->re;
  int64_t prev = m->oldlast < 0 ? from : m->oldlast;
  bool ok = rt_re_exec(x->prog, s->data + m->from, m->to - m->from, from - m->from, mode, prev - m->from, m->caps);
  if (ok) {
    for (int i = 0; i < nslots(m); i++) if (m->caps[i] >= 0) m->caps[i] += m->from;
    m->first = m->caps[0]; m->last = m->caps[1];
    m->oldlast = m->last;
  } else {
    m->first = -1;
    for (int i = 0; i < nslots(m); i++) m->caps[i] = -1;
  }
  return ok;
}
static bool m_find(Matcher *m) {
  Str *s = (Str *)m->str;
  int64_t next = m->last;
  if (next == m->first) {   /* after an empty match: one character on */
    if (next < s->len) { next++; while (next < s->len && (s->data[next] & 0xC0) == 0x80) next++; }
    else next++;
  }
  if (next < m->from) next = m->from;
  if (next > m->to) { m->first = -1; for (int i = 0; i < nslots(m); i++) m->caps[i] = -1; return false; }
  return m_run(m, next, RE_FIND);
}
V rt_matcher_find1(V mv) { return BOOL(m_find(as_matcher(mv))); }
V rt_matcher_find2(V mv, V fromv) {
  Matcher *m = as_matcher(mv);
  Str *s = (Str *)m->str;
  int64_t from = rt_to_i64(fromv);
  if (from < 0 || from > rt_count_c(m->str)) rt_error("java.lang.IndexOutOfBoundsException", "Illegal start index");
  m_reset(m);
  return BOOL(m_run(m, byte_offset(s, from), RE_FIND));
}
V rt_matcher_matches(V mv) { Matcher *m = as_matcher(mv); return BOOL(m_run(m, m->from, RE_MATCHES)); }
V rt_matcher_looking_at(V mv) { Matcher *m = as_matcher(mv); return BOOL(m_run(m, m->from, RE_LOOKING_AT)); }

V rt_matcher_region(V mv, V fromv, V tov) {
  Matcher *m = as_matcher(mv);
  Str *s = (Str *)m->str;
  int64_t n = rt_count_c(m->str), a = rt_to_i64(fromv), e = rt_to_i64(tov);
  if (a < 0 || a > n) rt_error("java.lang.IndexOutOfBoundsException", "start");
  if (e < 0 || e > n) rt_error("java.lang.IndexOutOfBoundsException", "end");
  if (a > e) rt_error("java.lang.IndexOutOfBoundsException", "start > end");
  m_reset(m);
  m->from = byte_offset(s, a); m->to = byte_offset(s, e);
  return mv;
}
V rt_matcher_region_start(V mv) { Matcher *m = as_matcher(mv); return FIX(cp_index_of((Str *)m->str, m->from)); }
V rt_matcher_region_end(V mv) { Matcher *m = as_matcher(mv); return FIX(cp_index_of((Str *)m->str, m->to)); }
V rt_matcher_group_count(V mv) { return FIX(((Regex *)as_matcher(mv)->re)->ngroups); }

/* a group's number from a number or a name */
static int group_of(Matcher *m, V g) {
  Regex *x = (Regex *)m->re;
  if (rt_type(g) == T_STRING) {
    int k = rt_re_group_index(x->prog, rt_cstr(g));
    if (k < 0) rt_error("java.lang.IllegalArgumentException", "No group with name <%s>", rt_cstr(g));
    return k;
  }
  int64_t k = rt_to_i64(g);
  if (k < 0 || k > x->ngroups) rt_error("java.lang.IndexOutOfBoundsException", "No group %lld", (long long)k);
  return (int)k;
}
V rt_matcher_group2(V mv, V g) {
  Matcher *m = as_matcher(mv);
  if (m->first < 0) rt_error("java.lang.IllegalStateException", "No match found");
  int k = group_of(m, g);
  int64_t a = m->caps[2 * k], b = m->caps[2 * k + 1];
  if (a < 0 || b < 0) return NIL;
  return rt_str_from(((Str *)m->str)->data + a, b - a);
}
V rt_matcher_group1(V mv) { return rt_matcher_group2(mv, FIX(0)); }
static V m_bound(V mv, V g, int which) {
  Matcher *m = as_matcher(mv);
  if (m->first < 0) rt_error("java.lang.IllegalStateException", "No match found");
  int k = group_of(m, g);
  int64_t o = m->caps[2 * k + which];
  return FIX(o < 0 ? -1 : cp_index_of((Str *)m->str, o));
}
V rt_matcher_start2(V m, V g) { return m_bound(m, g, 0); }
V rt_matcher_start1(V m) { return m_bound(m, FIX(0), 0); }
V rt_matcher_end2(V m, V g) { return m_bound(m, g, 1); }
V rt_matcher_end1(V m) { return m_bound(m, FIX(0), 1); }

/* clojure.core/re-groups */
V rt_re_groups(V mv) {
  Matcher *m = as_matcher(mv);
  int n = ((Regex *)m->re)->ngroups;
  if (n == 0) return rt_matcher_group1(mv);
  if (m->first < 0) rt_error("java.lang.IllegalStateException", "No match found");
  V items[n + 1];
  for (int i = 0; i <= n; i++) items[i] = rt_matcher_group2(mv, FIX(i));
  return rt_vec_from_array(n + 1, items);
}
V rt_re_find_m(V mv) { return m_find(as_matcher(mv)) ? rt_re_groups(mv) : NIL; }

V rt_re_find(V re, V sv) {
  if (rt_type(re) == T_MATCHER && sv == NIL) return rt_re_find_m(re);
  return rt_re_find_m(rt_re_matcher(re, sv));
}
V rt_re_matches(V re, V sv) {
  V m = rt_re_matcher(re, sv);
  return m_run((Matcher *)m, 0, RE_MATCHES) ? rt_re_groups(m) : NIL;
}
V rt_re_seq(V re, V sv) {
  V m = rt_re_matcher(re, sv);
  V out = rt_vec_from_array(0, NULL);
  while (m_find((Matcher *)m)) out = rt_conj(out, rt_re_groups(m));
  return rt_seq(out);
}

/* Pattern.split */
V rt_re_split(V re, V sv, V limitv) {
  Str *s = as_str(sv, "split");
  int64_t limit = limitv ? rt_to_i64(limitv) : 0;
  V mv = rt_re_matcher(re, sv);
  Matcher *m = (Matcher *)mv;
  V out = rt_vec_from_array(0, NULL);
  int64_t index = 0, n = 0;
  while (m_find(m)) {
    if (limit <= 0 || n < limit - 1) {
      if (index == 0 && m->first == 0 && m->first == m->last) continue;   /* no leading empty string */
      out = rt_conj(out, rt_str_from(s->data + index, m->first - index)); n++;
      index = m->last;
    } else break;
  }
  if (index == 0) return rt_vec_from_array(1, (V[]){sv});
  out = rt_conj(out, rt_str_from(s->data + index, s->len - index)); n++;
  if (limit == 0)
    while (n > 0 && ((Str *)rt_nth2(out, FIX(n - 1)))->len == 0) { out = rt_pop(out); n--; }
  return out;
}

/* Matcher.appendReplacement's reading of a replacement string */
static void append_replacement(Buf *b, Str *r, Matcher *m) {
  Str *s = (Str *)m->str;
  Regex *x = (Regex *)m->re;
  for (int64_t i = 0; i < r->len; i++) {
    char c = r->data[i];
    if (c == '\\') {
      if (++i >= r->len) rt_error("java.lang.IllegalArgumentException", "character to be escaped is missing");
      buf_putc(b, r->data[i]);
      continue;
    }
    if (c != '$') { buf_putc(b, c); continue; }
    if (++i >= r->len) rt_error("java.lang.IllegalArgumentException", "Illegal group reference: group index is missing");
    int g;
    if (r->data[i] == '{') {
      int64_t j = ++i;
      while (i < r->len && r->data[i] != '}') {
        char d = r->data[i];
        if (!((d >= 'a' && d <= 'z') || (d >= 'A' && d <= 'Z') || (d >= '0' && d <= '9'))) break;
        i++;
      }
      if (i == j) rt_error("java.lang.IllegalArgumentException", "named capturing group has 0 length name");
      if (i >= r->len || r->data[i] != '}') rt_error("java.lang.IllegalArgumentException", "named capturing group is missing trailing '}'");
      char name[128];
      int64_t k = i - j < 127 ? i - j : 127;
      memcpy(name, r->data + j, (size_t)k); name[k] = 0;
      if (name[0] >= '0' && name[0] <= '9') rt_error("java.lang.IllegalArgumentException", "capturing group name {%s} starts with digit character", name);
      g = rt_re_group_index(x->prog, name);
      if (g < 0) rt_error("java.lang.IllegalArgumentException", "No group with name {%s}", name);
    } else {
      if (r->data[i] < '0' || r->data[i] > '9') rt_error("java.lang.IllegalArgumentException", "Illegal group reference");
      g = r->data[i] - '0';
      if (g > x->ngroups) rt_error("java.lang.IndexOutOfBoundsException", "No group %d", g);
      while (i + 1 < r->len && r->data[i + 1] >= '0' && r->data[i + 1] <= '9') {
        int ng = g * 10 + (r->data[i + 1] - '0');
        if (ng > x->ngroups) break;
        g = ng; i++;
      }
    }
    int64_t a = m->caps[2 * g], e = m->caps[2 * g + 1];
    if (a >= 0 && e >= 0) buf_put(b, s->data + a, (size_t)(e - a));
  }
}

/* replaceAll / replaceFirst; repl is a replacement string, or a function
 * of the match (re-groups) whose result is taken literally */
static V re_replace(V re, V sv, V repl, bool all) {
  Str *s = as_str(sv, "replace");
  V mv = rt_re_matcher(re, sv);
  Matcher *m = (Matcher *)mv;
  Buf b = {0};
  int64_t copied = 0;
  bool any = false;
  while (m_find(m)) {
    any = true;
    buf_put(&b, s->data + copied, (size_t)(m->first - copied));
    if (rt_type(repl) == T_STRING) append_replacement(&b, (Str *)repl, m);
    else {
      V g = rt_re_groups(mv);
      V r = rt_call(repl, 1, &g);
      to_string(&b, r);
    }
    copied = m->last;
    if (!all) break;
  }
  if (!any) return sv;
  buf_put(&b, s->data + copied, (size_t)(s->len - copied));
  return buf_to_str(&b);
}
V rt_re_replace_all(V re, V s, V repl) { return re_replace(re, s, repl, true); }
V rt_re_replace_first(V re, V s, V repl) { return re_replace(re, s, repl, false); }

V rt_str_split3(V sv, V sep, V limitv) {
  if (rt_type(sep) == T_REGEX) return rt_re_split(sep, sv, limitv);
  Str *s = as_str(sv, "split");
  int64_t limit = limitv ? rt_to_i64(limitv) : 0;
  V out = rt_vec_from_array(0, NULL);
  int64_t start = 0, pos = 0;
  Str *p = as_str(sep, "split");
  int64_t i;
  while ((limit <= 0 || rt_count_c(out) < limit - 1) && p->len && (i = find_bytes(s, p, pos)) >= 0) {
    out = rt_conj(out, rt_str_from(s->data + start, i - start));
    start = pos = i + p->len;
  }
  out = rt_conj(out, rt_str_from(s->data + start, s->len - start));
  if (limit == 0) {
    int64_t n = rt_count_c(out);
    while (n > 1 && ((Str *)rt_nth2(out, FIX(n - 1)))->len == 0) { out = rt_pop(out); n--; }
    if (s->len == 0) return rt_vec_from_array(1, (V[]){sv});
  }
  return out;
}
V rt_str_split2(V s, V sep) { return rt_str_split3(s, sep, NIL); }
V rt_str_split_lines(V sv) {
  V parts = rt_str_split2(sv, rt_str_cstr("\n"));
  V out = rt_vec_from_array(0, NULL);
  for (V s = rt_seq(parts); s; s = rt_next(s)) {
    Str *p = (Str *)rt_first(s);
    int64_t n = p->len;
    if (n && p->data[n - 1] == '\r') n--;
    out = rt_conj(out, rt_str_from(p->data, n));
  }
  return out;
}

static V replace_impl(V sv, V match, V repl, bool all) {
  Str *s = as_str(sv, "replace");
  if (rt_type(match) == T_REGEX) return re_replace(match, sv, repl, all);
  Buf b = {0};
  V ms = rt_type(match) == T_CHAR ? rt_str_n(1, &match) : match;
  V rs = rt_type(repl) == T_CHAR ? rt_str_n(1, &repl) : repl;
  Str *p = as_str(ms, "replace"), *r = as_str(rs, "replace");
  int64_t pos = 0, i;
  while (p->len && (i = find_bytes(s, p, pos)) >= 0) {
    buf_put(&b, s->data + pos, (size_t)(i - pos));
    buf_put(&b, r->data, (size_t)r->len);
    pos = i + p->len;
    if (!all) break;
  }
  buf_put(&b, s->data + pos, (size_t)(s->len - pos));
  return buf_to_str(&b);
}
V rt_str_replace(V s, V m, V r) { return replace_impl(s, m, r, true); }
V rt_str_replace_first(V s, V m, V r) { return replace_impl(s, m, r, false); }
