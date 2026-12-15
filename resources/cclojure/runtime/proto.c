/* proto.c - defrecord, deftype, reify and protocols.
 *
 * A type (TypeObj) has a name (user.Point), its fields and a kind. An
 * instance points to its type and holds its data: a record keeps a map
 * (with the fields first) and behaves as a map; a deftype keeps a vector of
 * field values. A reify has no data but carries its own methods, since they
 * close over the locals where it was made.
 *
 * A protocol has its method names and a table of implementations: for each
 * type that extends it, a vector of functions by method index. The key of a
 * type is its TypeObj, or for the built-in types a symbol naming the Java
 * class or interface (java.lang.String, clojure.lang.IPersistentMap, ...), or
 * the symbol nil. Dispatch looks at the value's own class, then the classes
 * and interfaces it has on the JVM, then java.lang.Object; the result is
 * cached per type. */
#include "cclj.h"
#include <stdio.h>
#include <string.h>

static V impl_vector(Protocol *p, V fns);
static Protocol *as_protocol(V p, const char *op);
static V lookup(Protocol *p, V x);

/* -------------------------------------------------------------- types */

/* the JVM class name: my-app.core/Point -> my_app.core.Point */
static const char *class_name_of(V name) {
  Named *n = (Named *)name;
  const char *ns = n->ns ? rt_cstr(n->ns) : "user";
  const char *nm = rt_cstr(n->name);
  size_t len = strlen(ns) + strlen(nm) + 2;
  char *s = rt_alloc_perm(len);
  snprintf(s, len, "%s.%s", ns, nm);
  for (char *p = s; *p; p++) if (*p == '-') *p = '_';
  return s;
}

V rt_make_type(V name, V basis, V kind) {
  TypeObj *t = NEW(TypeObj, T_TYPE);
  t->name = name;
  t->basis = rt_vec(basis);
  t->kind = rt_to_i64(kind);
  t->cname = class_name_of(name);
  return (V)t;
}

static TypeObj *as_type(V t, const char *op) {
  if (rt_type(t) != T_TYPE) rt_error("java.lang.ClassCastException", "%s: not a record or type", op);
  return (TypeObj *)t;
}

const char *rt_instance_class(V v) { return ((TypeObj *)((Instance *)v)->type)->cname; }

static V make_instance(V type, V data, V impls) {
  Instance *i = NEW(Instance, T_INSTANCE);
  i->type = type;
  i->data = data;
  i->impls = impls;
  return (V)i;
}

V rt_record_with(V r, V map) { return make_instance(((Instance *)r)->type, map, NIL); }

/* (new* Type field-values...) and (Type. ...) */
V rt_new_n(int n, V *a) {
  TypeObj *t = as_type(a[0], "new");
  int64_t nf = rt_count_c(t->basis);
  if (n - 1 != nf)
    rt_error("java.lang.IllegalArgumentException", "No matching ctor found for class %s (%d args, wants %lld)",
             t->cname, n - 1, (long long)nf);
  if (t->kind == TYPE_RECORD) {
    V m = rt_hash_map_n(0, NULL);
    for (int i = 0; i < nf; i++) m = rt_assoc(m, rt_nth2(t->basis, FIX(i)), a[i + 1]);
    return make_instance(a[0], m, NIL);
  }
  return make_instance(a[0], rt_vec_from_array(nf, a + 1), NIL);
}

/* map->Point: the fields from m (nil when missing) first, then its other keys */
V rt_map_to_record(V type, V m) {
  TypeObj *t = as_type(type, "map->");
  V r = rt_hash_map_n(0, NULL);
  int64_t nf = rt_count_c(t->basis);
  for (int i = 0; i < nf; i++) {
    V k = rt_nth2(t->basis, FIX(i));
    r = rt_assoc(r, k, rt_get2(m, k));
  }
  for (V s = rt_seq(m); s; s = rt_next(s)) {
    V e = rt_first(s);
    r = rt_assoc(r, rt_key(e), rt_val(e));
  }
  return make_instance(type, r, NIL);
}

V rt_record_p(V v) { return BOOL(rt_is_record(v)); }

V rt_instance_of(V type, V x) {
  return BOOL(rt_type(x) == T_INSTANCE && ((Instance *)x)->type == type);
}

/* (.-field x) */
V rt_field(V x, V k) {
  if (rt_type(x) == T_INSTANCE) {
    Instance *i = (Instance *)x;
    TypeObj *t = (TypeObj *)i->type;
    if (t->kind == TYPE_RECORD) return rt_get2(i->data, k);
    int64_t nf = rt_count_c(t->basis);
    for (int64_t j = 0; j < nf; j++)
      if (rt_nth2(t->basis, FIX(j)) == k) return rt_nth2(i->data, FIX(j));
    rt_error("java.lang.IllegalArgumentException", "No matching field found: %s for class %s",
             rt_cstr(((Named *)k)->name), t->cname);
  }
  return rt_get2(x, k);
}

/* impls: {protocol {:method fn}} */
V rt_reify(V type, V impls) {
  V own = rt_hash_map_n(0, NULL);
  for (V s = rt_seq(impls); s; s = rt_next(s)) {
    V e = rt_first(s);
    own = rt_assoc(own, rt_key(e), impl_vector(as_protocol(rt_key(e), "reify"), rt_val(e)));
  }
  return make_instance(type, NIL, own);
}

bool rt_instance_equiv(V a, V b) {
  if (rt_type(b) != T_INSTANCE || ((Instance *)a)->type != ((Instance *)b)->type) return false;
  if (!rt_is_record(a)) return a == b;
  return rt_equiv(((Instance *)a)->data, ((Instance *)b)->data);
}

/* ---------------------------------------------------------- protocols */

/* Built-in protocols standing for the Java interfaces a deftype or reify
   may implement: Object (toString), IDeref (deref), IFn (invoke). */
enum { BP_OBJECT, BP_IDEREF, BP_IFN, BP_N };
static V builtin_protocols[BP_N];

V rt_make_protocol(V name, V methods) {
  Protocol *p = NEW(Protocol, T_PROTOCOL);
  p->name = name;
  p->methods = rt_vec(methods);
  p->impls = rt_hash_map_n(0, NULL);
  return (V)p;
}

V rt_builtin_protocol(V which) {
  static const char *const names[BP_N][2] = {
    {"java.lang.Object", "toString"}, {"clojure.lang.IDeref", "deref"}, {"clojure.lang.IFn", "invoke"}};
  int64_t i = rt_to_i64(which);
  V p = __atomic_load_n(&builtin_protocols[i], __ATOMIC_ACQUIRE);
  if (p) return p;
  static bool rooted;
  if (!__atomic_exchange_n(&rooted, true, __ATOMIC_SEQ_CST)) rt_gc_add_root(builtin_protocols, sizeof builtin_protocols);
  V np = rt_make_protocol(rt_symbol(NULL, names[i][0]), rt_vector_n(1, (V[]){rt_symbol(NULL, names[i][1])}));
  V expected = NIL;
  if (__atomic_compare_exchange_n(&builtin_protocols[i], &expected, np, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST))
    return np;
  return expected;
}
V rt_object_protocol(void) { return rt_builtin_protocol(FIX(BP_OBJECT)); }

static Protocol *as_protocol(V p, const char *op) {
  if (rt_type(p) != T_PROTOCOL) rt_error("java.lang.IllegalArgumentException", "%s: not a protocol", op);
  return (Protocol *)p;
}

static const char *protocol_name(Protocol *p) {
  Named *n = (Named *)p->name;
  static __thread char buf[256];
  snprintf(buf, sizeof buf, "#'%s/%s", n->ns ? rt_cstr(n->ns) : "user", rt_cstr(n->name));
  return buf;
}

/* {:method fn ...} as a vector of functions by method index */
static V impl_vector(Protocol *p, V fns) {
  int64_t nm = rt_count_c(p->methods);
  V *impl = rt_alloc(sizeof(V) * (size_t)(nm ? nm : 1));
  for (V s = rt_seq(fns); s; s = rt_next(s)) {
    V e = rt_first(s), k = rt_key(e);
    int64_t i = 0;
    while (i < nm && !(rt_type(k) == T_KEYWORD &&
                       rt_equiv(((Named *)k)->name, ((Named *)rt_nth2(p->methods, FIX(i)))->name)))
      i++;
    if (i == nm)
      rt_error("java.lang.IllegalArgumentException", "%s is not a method of protocol %s",
               rt_cstr(rt_str_n(1, &k)), protocol_name(p));
    impl[i] = rt_val(e);
  }
  return rt_vec_from_array(nm, impl);
}

/* (extend key proto {:method fn ...}): replaces key's implementation.
   Updates are compare-and-set, so concurrent extends don't lose one. */
V rt_extend(V key, V proto, V fns) {
  Protocol *p = as_protocol(proto, "extend");
  V vec = impl_vector(p, fns);
  for (;;) {
    V old = __atomic_load_n(&p->impls, __ATOMIC_ACQUIRE);
    V nv = rt_assoc(old, key, vec);
    if (__atomic_compare_exchange_n(&p->impls, &old, nv, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)) break;
  }
  return NIL;
}

/* Java classes and interfaces of a built-in value, after its own class and
   before java.lang.Object. */
static const char *const *supertypes(V x) {
  static const char *const number[] = {"java.lang.Number", "java.lang.Comparable", NULL};
  static const char *const comparable[] = {"java.lang.Comparable", NULL};
  static const char *const string[] = {"java.lang.CharSequence", "java.lang.Comparable", NULL};
  static const char *const named[] = {"clojure.lang.Named", "clojure.lang.IFn", "java.lang.Comparable", NULL};
  static const char *const list[] = {"clojure.lang.IPersistentList", "clojure.lang.ISeq", "clojure.lang.Sequential",
                                     "clojure.lang.IPersistentCollection", "clojure.lang.Seqable",
                                     "java.util.List", "java.util.Collection", "java.lang.Iterable", NULL};
  static const char *const seq[] = {"clojure.lang.ISeq", "clojure.lang.Sequential",
                                    "clojure.lang.IPersistentCollection", "clojure.lang.Seqable",
                                    "java.util.List", "java.util.Collection", "java.lang.Iterable", NULL};
  static const char *const vector[] = {"clojure.lang.IPersistentVector", "clojure.lang.APersistentVector",
                                       "clojure.lang.Sequential", "clojure.lang.Associative", "clojure.lang.ILookup",
                                       "clojure.lang.IPersistentCollection", "clojure.lang.Seqable",
                                       "clojure.lang.IFn", "java.util.List", "java.util.Collection",
                                       "java.lang.Iterable", "java.lang.Comparable", NULL};
  static const char *const map[] = {"clojure.lang.IPersistentMap", "clojure.lang.APersistentMap",
                                    "clojure.lang.Associative", "clojure.lang.ILookup",
                                    "clojure.lang.IPersistentCollection", "clojure.lang.Seqable",
                                    "clojure.lang.IFn", "java.util.Map", "java.lang.Iterable", NULL};
  static const char *const record[] = {"clojure.lang.IRecord", "clojure.lang.IPersistentMap",
                                       "clojure.lang.Associative", "clojure.lang.ILookup",
                                       "clojure.lang.IPersistentCollection", "clojure.lang.Seqable",
                                       "java.util.Map", "java.lang.Iterable", NULL};
  static const char *const set[] = {"clojure.lang.IPersistentSet", "clojure.lang.APersistentSet",
                                    "clojure.lang.IPersistentCollection", "clojure.lang.Seqable",
                                    "clojure.lang.IFn", "java.util.Set", "java.util.Collection",
                                    "java.lang.Iterable", NULL};
  static const char *const fn[] = {"clojure.lang.Fn", "clojure.lang.AFn", "clojure.lang.IFn",
                                   "java.lang.Runnable", "java.util.concurrent.Callable", NULL};
  static const char *const deref[] = {"clojure.lang.IDeref", "clojure.lang.IRef", NULL};
  static const char *const pending[] = {"clojure.lang.IDeref", "clojure.lang.IPending", NULL};
  static const char *const none[] = {NULL};
  switch (rt_type(x)) {
  case T_LONG: case T_DOUBLE: case T_RATIO: return number;
  case T_TRUE: case T_FALSE: case T_CHAR: return comparable;
  case T_STRING: return string;
  case T_KEYWORD: case T_SYMBOL: return named;
  case T_EMPTY: return list;
  case T_CONS: return ((Cons *)x)->count < 0 ? seq : list;
  case T_LAZY: case T_VSEQ: case T_RSEQ: return seq;
  case T_VECTOR: return vector;
  case T_AMAP: case T_HMAP: return map;
  case T_SET: return set;
  case T_FN: return fn;
  case T_ATOM: case T_REF: case T_AGENT: return deref;
  case T_DELAY: case T_FUTURE: return pending;
  case T_INSTANCE: return rt_is_record(x) ? record : none;
  }
  return none;
}

/* class keys are symbols naming the class: java.lang.String */
static V class_key(const char *full) { return rt_symbol(NULL, full); }

/* The implementation vector of protocol p for x, or NIL. */
static V find_impl(Protocol *p, V impls, V x) {
  if (x == NIL) return rt_get3(impls, rt_symbol(NULL, "nil"), NIL);
  V found;
  if (rt_type(x) == T_INSTANCE && (found = rt_get3(impls, ((Instance *)x)->type, NIL))) return found;
  if (rt_type(x) == T_EXC) {
    /* the exception's class, then whatever class in its hierarchy is extended */
    if ((found = rt_get3(impls, class_key(((Exc *)x)->cls), NIL))) return found;
    for (V s = rt_seq(impls); s; s = rt_next(s)) {
      V k = rt_key(rt_first(s));
      if (rt_type(k) == T_SYMBOL && !((Named *)k)->ns && strchr(rt_cstr(((Named *)k)->name), '.') &&
          strcmp(rt_cstr(((Named *)k)->name), "java.lang.Object") != 0 &&
          rt_exc_matches(x, rt_cstr(((Named *)k)->name)))
        return rt_val(rt_first(s));
    }
  } else if (rt_type(x) != T_INSTANCE) {
    if ((found = rt_get3(impls, class_key(rt_type_name(x)), NIL))) return found;
  }
  for (const char *const *t = supertypes(x); *t; t++)
    if ((found = rt_get3(impls, class_key(*t), NIL))) return found;
  return rt_get3(impls, class_key("java.lang.Object"), NIL);
}

/* What caches a lookup for x: its type, or its tag. */
static V cache_key(V x) {
  switch (rt_type(x)) {
  case T_INSTANCE: return ((Instance *)x)->type;
  case T_EXC: return NIL;                 /* class names vary: not cached */
  case T_PARR: case T_HOBJ: return NIL;
  case T_CONS: return FIX(((Cons *)x)->count < 0 ? 1000 : T_CONS);
  }
  return FIX(rt_type(x));
}

/* An entry of a protocol's dispatch cache: what `key` dispatches to, as
   long as the protocol's table is still `impls`. Entries are immutable and
   replaced whole, so a reader never sees a torn one. */
typedef struct { Obj h; V key; V impls; V impl; } CacheEntry;

static inline unsigned cache_slot(V key) {
  uintptr_t h = (uintptr_t)key;
  h ^= h >> 4; h ^= h >> 9;
  return (unsigned)(h & (RT_PROTO_CACHE - 1));
}

static V lookup(Protocol *p, V x) {
  if (rt_type(x) == T_INSTANCE) {
    V own = ((Instance *)x)->impls;
    if (own) {
      V v = rt_get3(own, (V)p, NIL);
      if (v) return v;
    }
  }
  V impls = __atomic_load_n(&p->impls, __ATOMIC_ACQUIRE);
  V key = cache_key(x);
  if (key == NIL) return find_impl(p, impls, x);
  unsigned i = cache_slot(key);
  CacheEntry *e = (CacheEntry *)__atomic_load_n(&p->cache[i], __ATOMIC_ACQUIRE);
  if (e && e->key == key && e->impls == impls) return e->impl;
  V found = find_impl(p, impls, x);
  CacheEntry *ne = NEW(CacheEntry, T_VBUF);   /* internal: never seen by Clojure code */
  ne->key = key; ne->impls = impls; ne->impl = found;
  __atomic_store_n(&p->cache[i], (V)ne, __ATOMIC_RELEASE);
  return found;
}

static void no_impl(Protocol *p, V idx, V x) {
  V m = rt_nth2(p->methods, idx);
  rt_error("java.lang.IllegalArgumentException", "No implementation of method: :%s of protocol: %s found for class: %s",
           rt_cstr(((Named *)m)->name), protocol_name(p), x == NIL ? "nil" : rt_type_name(x));
}

/* The function implementing method idx of protocol p for x. */
V rt_protocol_fn(V proto, V idx, V x) {
  Protocol *p = (Protocol *)proto;
  V impl = lookup(p, x);
  V f = impl ? rt_nth2(impl, idx) : NIL;
  if (!f) no_impl(p, idx, x);
  return f;
}

V rt_satisfies_p(V proto, V x) { return BOOL(lookup(as_protocol(proto, "satisfies?"), x) != NIL); }

V rt_extends_p(V proto, V key) {
  return BOOL(rt_get3(as_protocol(proto, "extends?")->impls, key, NIL) != NIL);
}

/* ------------------------------------------------------------ printing */

V rt_instance_to_string(V x) {
  V p = rt_object_protocol();
  V impl = lookup((Protocol *)p, x);
  V f = impl ? rt_nth2(impl, FIX(0)) : NIL;
  return f ? rt_call(f, 1, &x) : NIL;
}

void rt_print_instance(Buf *b, V v, bool readably) {
  Instance *i = (Instance *)v;
  TypeObj *t = (TypeObj *)i->type;
  if (t->kind == TYPE_RECORD) {
    buf_putc(b, '#');
    buf_puts(b, t->cname);
    rt_print_to(b, i->data, readably);
    return;
  }
  V s = rt_instance_to_string(v);
  char addr[32];
  snprintf(addr, sizeof addr, "0x%llx", (unsigned long long)(uintptr_t)v);
  if (s && !readably) { rt_print_to(b, s, false); return; }
  buf_puts(b, "#object[");
  buf_puts(b, t->kind == TYPE_REIFY ? "clojure.lang.reify" : t->cname);
  buf_putc(b, ' ');
  buf_puts(b, addr);
  buf_puts(b, " \"");
  if (s) rt_print_to(b, s, false);
  else { buf_puts(b, t->cname); buf_putc(b, '@'); buf_puts(b, addr + 2); }
  buf_puts(b, "\"]");
}

/* (deref x), (x args...) on a deftype or reify implementing IDeref / IFn */
V rt_instance_deref(V x) {
  V impl = lookup((Protocol *)rt_builtin_protocol(FIX(BP_IDEREF)), x);
  if (!impl || !rt_nth2(impl, FIX(0)))
    rt_error("java.lang.ClassCastException", "%s cannot be cast to clojure.lang.IDeref", rt_type_name(x));
  return rt_call(rt_nth2(impl, FIX(0)), 1, &x);
}

V rt_instance_invoke(V x, int argc, V *argv) {
  V impl = lookup((Protocol *)rt_builtin_protocol(FIX(BP_IFN)), x);
  if (!impl || !rt_nth2(impl, FIX(0)))
    rt_error("java.lang.ClassCastException", "%s cannot be cast to clojure.lang.IFn", rt_type_name(x));
  V *args = rt_alloc(sizeof(V) * (size_t)(argc + 1));
  args[0] = x;
  for (int i = 0; i < argc; i++) args[i + 1] = argv[i];
  return rt_call(rt_nth2(impl, FIX(0)), argc + 1, args);
}
