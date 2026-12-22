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
 * cached per type.
 *
 * A deftype or reify may also implement Java interfaces (ILookup,
 * IPersistentMap, Sorted, IFn, Object, ...). Their methods are kept by name
 * (IMethods, see RT_IMETHODS), and the core functions call them: get calls
 * valAt, conj calls cons, and so on. The interfaces also say what the type
 * is (map?, sorted?, ...), and so how it prints, compares and hashes when
 * it doesn't say itself. */
#include "cclj.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdarg.h>
#include <pthread.h>

static V impl_vector(Protocol *p, V fns);
static Protocol *as_protocol(V p, const char *op);
static V lookup(Protocol *p, V x);

/* -------------------------------------------------------------- types */

/* the JVM class name: my-app.core/Point -> my_app.core.Point. The types
   of clojure.core itself (sorted maps, ...) are clojure.lang's. */
static const char *class_name_of(V name) {
  Named *n = (Named *)name;
  const char *ns = n->ns ? rt_cstr(n->ns) : "user";
  if (!strcmp(ns, "clojure.core")) ns = "clojure.lang";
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
  /* a record's hash begins with that of its class's name, the namespace munged and the name not */
  const char *nm = rt_cstr(((Named *)name)->name);
  size_t len = strlen(t->cname);
  char *full = malloc(len + 1);
  if (!full) abort();
  memcpy(full, t->cname, len + 1);
  memcpy(full + len - strlen(nm), nm, strlen(nm));
  t->hash = rt_name_hash(full);
  free(full);
  return (V)t;
}

/* -------------------------------------------------- Java interfaces */

static const char *const imethod_names[IM_N] = {
#define RT_IM_NAME(n) #n,
  RT_IMETHODS(RT_IM_NAME)
};

static const struct { const char *name; int64_t flags; } iface_flags[] = {
  {"clojure.lang.ILookup", IF_LOOKUP}, {"clojure.lang.Counted", IF_COUNTED},
  {"clojure.lang.Seqable", IF_SEQABLE}, {"clojure.lang.IPersistentCollection", IF_COLL | IF_SEQABLE},
  {"clojure.lang.Associative", IF_ASSOC}, {"clojure.lang.IPersistentMap", IF_MAP},
  {"clojure.lang.MapEquivalence", IF_MAPEQUIV}, {"clojure.lang.IPersistentSet", IF_SET},
  {"clojure.lang.IPersistentStack", IF_STACK}, {"clojure.lang.Indexed", IF_INDEXED},
  {"clojure.lang.Reversible", IF_REVERSIBLE}, {"clojure.lang.Sorted", IF_SORTED},
  {"clojure.lang.IFn", IF_FN}, {"clojure.lang.IDeref", IF_DEREF}, {"clojure.lang.Sequential", IF_SEQUENTIAL},
  {"clojure.lang.ISeq", IF_SEQ}, {"clojure.lang.IPersistentList", IF_LIST},
  {"clojure.lang.IPersistentVector", IF_VECTOR}, {"clojure.lang.IAtom", IF_ATOM},
  {"clojure.lang.IPending", IF_PENDING}, {"java.util.Set", IF_JSET}, {"java.util.Map", IF_JMAP},
  {"java.lang.Comparable", IF_COMPARABLE},
};

static int imethod_index(V k) {
  if (rt_type(k) != T_KEYWORD && rt_type(k) != T_SYMBOL) return -1;
  const char *nm = rt_cstr(((Named *)k)->name);
  for (int i = 0; i < IM_N; i++) if (!strcmp(nm, imethod_names[i])) return i;
  return -1;
}

/* {:method fn} as IMethods: those the core functions call by index, the
   rest by name, for (.method x ...) */
static IMethods *imethods_of(V fns, IMethods *base) {
  IMethods *ms = NEW(IMethods, T_VBUF);
  if (base) { memcpy(ms->m, base->m, sizeof ms->m); ms->other = base->other; }
  for (V s = rt_seq(fns); s; s = rt_next(s)) {
    V e = rt_first(s);
    int i = imethod_index(rt_key(e));
    if (i >= 0) ms->m[i] = rt_val(e);
    else if (rt_type(rt_key(e)) == T_KEYWORD || rt_type(rt_key(e)) == T_SYMBOL) {
      V k = rt_keyword(NULL, rt_cstr(((Named *)rt_key(e))->name));
      ms->other = rt_assoc(ms->other ? ms->other : rt_hash_map_n(0, NULL), k, rt_val(e));
    }
  }
  return ms;
}

/* instance x's method of a name not among the indexed ones, or NIL */
static V other_imethod(V x, V name) {
  if (rt_type(x) != T_INSTANCE) return NIL;
  Instance *in = (Instance *)x;
  IMethods *ms = in->methods ? in->methods : rt_itype(x)->methods;
  if (!ms || !ms->other) return NIL;
  return rt_get3(ms->other, rt_keyword(NULL, rt_cstr(((Named *)name)->name)), NIL);
}

static void set_ifaces(TypeObj *t, V ifaces) {
  int64_t flags = 0;
  V all = t->ifaces ? t->ifaces : rt_vector_n(0, NULL);
  for (V s = rt_seq(ifaces); s; s = rt_next(s)) {
    V i = rt_first(s);
    if (rt_type(i) != T_SYMBOL) continue;     /* (protocol-iface* P) of no known protocol */
    const char *nm = rt_cstr(((Named *)i)->name);
    for (size_t j = 0; j < sizeof iface_flags / sizeof *iface_flags; j++)
      if (!strcmp(nm, iface_flags[j].name)) flags |= iface_flags[j].flags;
    all = rt_conj(all, rt_symbol(NULL, nm));
  }
  t->ifaces = all;
  t->flags |= flags;
}

/* (implement* Type '[interfaces...] {:method fn}): interfaces are full
   names, with those they extend */
V rt_implement(V type, V ifaces, V fns) {
  TypeObj *t = (TypeObj *)type;
  set_ifaces(t, ifaces);
  t->methods = imethods_of(fns, t->methods);
  return NIL;
}

/* A reify form's type: made the first time the form runs. */
static V reify_types;   /* {name type} */
static pthread_mutex_t reify_lock = PTHREAD_MUTEX_INITIALIZER;
V rt_reify_type(V name, V ifaces) {
  V types = __atomic_load_n(&reify_types, __ATOMIC_ACQUIRE);
  V t = types ? rt_get3(types, name, NIL) : NIL;
  if (t) return t;
  pthread_mutex_lock(&reify_lock);
  if (!reify_types) { rt_gc_add_root(&reify_types, sizeof reify_types); reify_types = rt_hash_map_n(0, NULL); }
  t = rt_get3(reify_types, name, NIL);
  if (!t) {
    t = rt_make_type(name, rt_vector_n(0, NULL), FIX(TYPE_REIFY));
    set_ifaces((TypeObj *)t, ifaces);
    __atomic_store_n(&reify_types, rt_assoc(reify_types, name, t), __ATOMIC_RELEASE);
  }
  pthread_mutex_unlock(&reify_lock);
  return t;
}

/* (m x args...) on instance x, which must implement m (of interface iface) */
V rt_icall(V x, int m, const char *iface, int argc, ...) {
  V f = rt_imethod(x, m);
  if (!f)
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class %s (no method %s)",
             rt_instance_class(x), iface, imethod_names[m]);
  V args[8];
  args[0] = x;
  va_list ap;
  va_start(ap, argc);
  for (int i = 0; i < argc && i < 7; i++) args[i + 1] = va_arg(ap, V);
  va_end(ap);
  return rt_call(f, argc + 1, args);
}

/* (.method x args...) */
/* (set! (.-f x) v) of a deftype's mutable field */
V rt_set_field(V x, V k, V v) {
  if (rt_type(x) == T_INSTANCE) {
    TypeObj *t = rt_itype(x);
    if (t->kind != TYPE_RECORD) {
      int64_t nf = rt_count_c(t->basis);
      for (int64_t j = 0; j < nf; j++)
        if (rt_nth2(t->basis, FIX(j)) == k) return rt_set_field_at(x, FIX(j), v);
    }
  }
  rt_error("java.lang.IllegalArgumentException", "No matching field found: %s for class %s",
           rt_cstr(((Named *)k)->name), x == NIL ? "nil" : rt_type_name(x));
  return NIL;
}

/* whether instance x has interface method `name` (a symbol) */
V rt_has_imethod_p(V x, V name) {
  int i = imethod_index(name);
  return BOOL(rt_type(x) == T_INSTANCE && ((i >= 0 && rt_imethod(x, i)) || other_imethod(x, name)));
}

/* (.m x args) of a Clojure interface method on a value of the runtime's own
   (a map, a vector, a fn): what the core function does, as the JVM's
   classes implement those interfaces. *ok false: not one of them */
static V builtin_imethod(const char *m, V x, V args, bool *ok) {
  V a[3] = {NIL, NIL, NIL};
  int n = 0;
  for (V s = rt_seq(args); s && n < 3; s = rt_next(s)) a[n++] = rt_first(s);
  if (rt_seq(args) && rt_count_c(args) > 3) { *ok = false; return NIL; }
  *ok = true;
#define M(s, k) (!strcmp(m, s) && n == (k))
  if (M("valAt", 1) || M("get", 1)) return rt_get2(x, a[0]);
  if (M("valAt", 2)) return rt_get3(x, a[0], a[1]);
  if (M("entryAt", 1)) return rt_find(x, a[0]);
  if (M("containsKey", 1)) return rt_contains_p(x, a[0]);
  if (M("count", 0) || M("size", 0)) return rt_count(x);
  if (M("seq", 0)) return rt_seq(x);
  if (M("cons", 1)) return rt_conj(x, a[0]);
  if (M("empty", 0)) return rt_empty(x);
  if (M("equiv", 1)) return rt_eq(x, a[0]);
  if (M("assoc", 2) || M("assocN", 2)) return rt_assoc(x, a[0], a[1]);
  if (M("without", 1)) return rt_dissoc(x, a[0]);
  if (M("disjoin", 1)) return rt_disj(x, a[0]);
  if (M("nth", 1)) return rt_nth2(x, a[0]);
  if (M("nth", 2)) return rt_nth3(x, a[0], a[1]);
  if (M("peek", 0)) return rt_peek(x);
  if (M("pop", 0)) return rt_pop(x);
  if (M("first", 0)) return rt_first(x);
  if (M("next", 0)) return rt_next(x);
  if (M("more", 0)) return rt_rest(x);
  if (M("meta", 0)) return rt_meta(x);
  if (M("withMeta", 1)) return rt_with_meta(x, a[0]);
  if (M("deref", 0)) return rt_deref(x);
  if (M("applyTo", 1)) return rt_apply_n(2, (V[]){x, a[0]});
  if (!strcmp(m, "invoke")) return rt_apply_n(2, (V[]){x, args});
#undef M
  *ok = false;
  return NIL;
}

V rt_imethod_call(V x, V name, V args) {
  if (rt_type(x) != T_INSTANCE && x != NIL) {
    bool ok;
    V r = builtin_imethod(rt_cstr(((Named *)name)->name), x, args, &ok);
    if (ok) return r;
  }
  int i = imethod_index(name);
  V f = (rt_type(x) == T_INSTANCE && i >= 0) ? rt_imethod(x, i) : NIL;
  if (!f) f = other_imethod(x, name);
  if (!f && rt_type(x) == T_INSTANCE && !rt_seq(args)) {
    /* (.f x): a field of its type */
    TypeObj *t = rt_itype(x);
    V k = rt_keyword(NULL, rt_cstr(((Named *)name)->name));
    if (t->kind == TYPE_RECORD) { if (rt_contains_p(((Instance *)x)->data, k) == TRUE_V) return rt_get2(((Instance *)x)->data, k); }
    else for (int64_t j = 0; j < rt_count_c(t->basis); j++)
      if (rt_nth2(t->basis, FIX(j)) == k) return rt_field_at(x, FIX(j));
  }
  if (!f)
    rt_error("java.lang.IllegalArgumentException", "No matching method %s found for class %s",
             rt_cstr(((Named *)name)->name), x == NIL ? "nil" : rt_type_name(x));
  return rt_apply_n(3, (V[]){f, x, args});
}

V rt_next_method(V x) {
  V f = rt_type(x) == T_INSTANCE ? rt_imethod(x, IM_next) : NIL;
  return f ? rt_call(f, 1, (V[]){x}) : rt_next(x);
}

V rt_sorted_seq(V sc, V asc) { return rt_icall(sc, IM_seq, "clojure.lang.Sorted", 1, asc); }
V rt_sorted_seq_from(V sc, V k, V asc) { return rt_icall(sc, IM_seqFrom, "clojure.lang.Sorted", 2, k, asc); }
V rt_sorted_entry_key(V sc, V e) { return rt_icall(sc, IM_entryKey, "clojure.lang.Sorted", 1, e); }
V rt_sorted_comparator(V sc) { return rt_icall(sc, IM_comparator, "clojure.lang.Sorted", 0); }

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

V rt_field_at(V x, V i) {
  V *leaf = rt_vec_leaf(((Instance *)x)->data, FIXVAL(i));
  return __atomic_load_n(&leaf[FIXVAL(i) & 31], __ATOMIC_ACQUIRE);
}

/* (set! f v) of a mutable field (^:volatile-mutable, ^:unsynchronized-mutable)
   in a method of its type: the field vector is the instance's own, made by
   its constructor and never handed out, so it changes in place */
V rt_set_field_at(V x, V i, V v) {
  V *leaf = rt_vec_leaf(((Instance *)x)->data, FIXVAL(i));
  __atomic_store_n(&leaf[FIXVAL(i) & 31], v, __ATOMIC_RELEASE);
  return v;
}

V rt_record_with(V r, V map) { return make_instance(((Instance *)r)->type, map, NIL); }

/* (new* Type field-values...) and (Type. ...) */
V rt_new_n(int n, V *a) {
  TypeObj *t = as_type(a[0], "new");
  int64_t nf = rt_count_c(t->basis);
  if (n - 1 != nf)
    rt_error("java.lang.IllegalArgumentException", "No matching ctor found for class %s (%d args, wants %lld)",
             t->cname, n - 1, (long long)nf);
  if (t->kind == TYPE_RECORD && nf <= 8) {      /* the fields' keys are distinct: one array map */
    V kvs[16];
    for (int i = 0; i < nf; i++) { kvs[2 * i] = rt_vec_nth(t->basis, i); kvs[2 * i + 1] = a[i + 1]; }
    return make_instance(a[0], rt_amap_distinct((int)nf, kvs), NIL);
  }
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

/* impls: {protocol {:method fn}}; fns: the interface methods {:method fn} */
V rt_reify(V type, V impls, V fns) {
  V own = NIL;
  if (rt_seq(impls)) {
    own = rt_hash_map_n(0, NULL);
    for (V s = rt_seq(impls); s; s = rt_next(s)) {
      V e = rt_first(s);
      own = rt_assoc(own, rt_key(e), impl_vector(as_protocol(rt_key(e), "reify"), rt_val(e)));
    }
  }
  Instance *i = (Instance *)make_instance(type, NIL, own);
  if (rt_seq(fns)) i->methods = imethods_of(fns, NULL);
  return (V)i;
}

/* = on a deftype / reify: its own equiv (a collection) or equals, else by
   what it is (a map, a set, a sequence), else identity */
bool rt_instance_equiv(V a, V b) {
  if (rt_is_record(a)) {
    if (rt_type(b) != T_INSTANCE || ((Instance *)a)->type != ((Instance *)b)->type) return false;
    return rt_equiv(((Instance *)a)->data, ((Instance *)b)->data);
  }
  int64_t f = rt_itype(a)->flags;
  V m = (f & IF_COLL) ? rt_imethod(a, IM_equiv) : NIL;
  if (!m) m = rt_imethod(a, IM_equals);
  if (m) return TRUTHY(rt_call(m, 2, (V[]){a, b}));
  if (f & (IF_MAP | IF_JMAP)) return rt_map_equiv(a, b);
  if (f & (IF_SET | IF_JSET)) return rt_set_equiv(a, b);
  if (f & IF_SEQUENTIAL) return rt_seq_equiv(a, b);
  return a == b;
}

static uint32_t mix_ptr(V v) {
  uint64_t x = (uint64_t)(uintptr_t)v;
  x ^= x >> 33; x *= 0xff51afd7ed558ccdull; x ^= x >> 33;
  return (uint32_t)x;
}

uint32_t rt_instance_hash(V v) {
  if (rt_is_record(v)) return rt_itype(v)->hash ^ rt_hash32(rt_record_map(v));
  V m = rt_imethod(v, IM_hasheq);
  return m ? (uint32_t)rt_to_i64(rt_call(m, 1, &v)) : rt_instance_java_hash(v);
}
uint32_t rt_instance_java_hash(V v) {
  if (rt_is_record(v)) return rt_java_hash32(rt_record_map(v));
  V m = rt_imethod(v, IM_hashCode);
  if (m) return (uint32_t)rt_to_i64(rt_call(m, 1, &v));
  if (rt_iflags(v) & (IF_MAP | IF_JMAP | IF_SET | IF_JSET | IF_SEQUENTIAL)) return (uint32_t)rt_to_i64(rt_coll_java_hash(v));
  return mix_ptr(v);   /* Object.hashCode, as on the JVM */
}

/* (coll-hash* x): the hash Clojure's own maps, sets and sequences with
   x's entries / elements have: a collection type's hasheq */
static V coll_hash(V v, bool java) {
  int64_t f = rt_iflags(v);
  uint32_t h = 0, n = 0;
  if (f & (IF_MAP | IF_JMAP)) {          /* as a hash map */
    for (V s = rt_seq(v); s; s = rt_next(s), n++) {
      V e = rt_first(s), k = rt_key(e), x = rt_val(e);
      h += java ? rt_java_hash32(k) ^ rt_java_hash32(x) : rt_mix_coll(31u * (31u + rt_hash32(k)) + rt_hash32(x), 2);
    }
  } else if (f & (IF_SET | IF_JSET)) {
    for (V s = rt_seq(v); s; s = rt_next(s), n++) h += java ? rt_java_hash32(rt_first(s)) : rt_hash32(rt_first(s));
  } else if (f & IF_SEQUENTIAL) return FIX((int32_t)rt_ordered_hash(v, java));
  else return FIX((int32_t)mix_ptr(v));
  return FIX((int32_t)(java ? h : rt_mix_coll(h, n)));
}
V rt_coll_hash(V v) { return coll_hash(v, false); }
V rt_coll_java_hash(V v) { return coll_hash(v, true); }

int rt_instance_compare(V a, V b) {
  if (rt_type(a) == T_INSTANCE) {
    V m = rt_imethod(a, IM_compareTo);
    if (m) return (int)rt_to_i64(rt_call(m, 2, (V[]){a, b}));
  }
  rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.lang.Comparable",
           rt_type_name(a));
}

/* ---------------------------------------------------------- protocols */

V rt_make_protocol(V name, V methods) {
  Protocol *p = NEW(Protocol, T_PROTOCOL);
  p->name = name;
  p->methods = rt_vec(methods);
  p->impls = rt_hash_map_n(0, NULL);
  return (V)p;
}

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
#define C "clojure.lang."
#define U "java.util."
#define IFN C "IFn", "java.lang.Runnable", "java.util.concurrent.Callable"
#define COLL_IFACES C "IPersistentCollection", C "Seqable", C "IObj", C "IMeta", C "IHashEq", "java.lang.Iterable"
  static const char *const number[] = {"java.lang.Number", "java.lang.Comparable", NULL};
  static const char *const comparable[] = {"java.lang.Comparable", NULL};
  static const char *const string[] = {"java.lang.CharSequence", "java.lang.Comparable", NULL};
  static const char *const keyword[] = {C "Named", IFN, C "IHashEq", "java.lang.Comparable", NULL};
  static const char *const symbol[] = {C "Named", IFN, C "IObj", C "IMeta", C "IHashEq", "java.lang.Comparable", NULL};
  static const char *const list[] = {C "IPersistentList", C "IPersistentStack", C "ISeq", C "Sequential", C "Counted",
                                     U "List", U "Collection", COLL_IFACES, NULL};
  static const char *const seq[] = {C "ISeq", C "Sequential", U "List", U "Collection", COLL_IFACES, NULL};
  static const char *const lazy[] = {C "ISeq", C "Sequential", C "IPending", U "List", U "Collection", COLL_IFACES, NULL};
  static const char *const queue[] = {C "IPersistentList", C "IPersistentStack", C "Sequential", C "Counted",
                                      U "Collection", COLL_IFACES, NULL};
  static const char *const vector[] = {C "IPersistentVector", C "APersistentVector", C "IPersistentStack",
                                       C "Sequential", C "Associative", C "ILookup", C "Indexed", C "Counted",
                                       C "Reversible", IFN, C "IReduceInit", C "IKVReduce", U "List", U "Collection",
                                       "java.lang.Comparable", COLL_IFACES, NULL};
  static const char *const map[] = {C "IPersistentMap", C "APersistentMap", C "Associative", C "ILookup", C "Counted",
                                    C "MapEquivalence", IFN, C "IKVReduce", U "Map", COLL_IFACES, NULL};
  static const char *const record[] = {C "IRecord", C "IPersistentMap", C "Associative", C "ILookup", C "Counted",
                                       U "Map", COLL_IFACES, NULL};
  static const char *const set[] = {C "IPersistentSet", C "APersistentSet", C "Counted", IFN, U "Set",
                                    U "Collection", COLL_IFACES, NULL};
  static const char *const fn[] = {C "Fn", C "AFn", IFN, C "IObj", C "IMeta", U "Comparator", NULL};
  static const char *const atom[] = {C "IAtom2", C "IAtom", C "IRef", C "IDeref", C "IReference", C "IMeta", NULL};
  static const char *const ref[] = {C "IRef", C "IDeref", C "IReference", C "IMeta", NULL};
  static const char *const deref[] = {C "IDeref", NULL};
  static const char *const pending[] = {C "IDeref", C "IPending", NULL};
  static const char *const uuid[] = {"java.lang.Comparable", NULL};
  static const char *const var[] = {C "IRef", C "IDeref", C "IReference", C "IMeta", IFN, NULL};
#define CLOSEABLE "java.io.Closeable", "java.lang.AutoCloseable", NULL
  static const char *const streams[][6] = {
    {"java.io.InputStream", CLOSEABLE}, {"java.io.OutputStream", "java.io.Flushable", CLOSEABLE},
    {"java.io.Reader", "java.lang.Readable", CLOSEABLE}, {"java.io.Writer", "java.io.Flushable", "java.lang.Appendable", CLOSEABLE}};
#undef CLOSEABLE
  static const char *const none[] = {NULL};
  static const char *const reified[] = {C "IObj", C "IMeta", NULL};
#undef C
#undef U
#undef IFN
#undef COLL_IFACES
  switch (rt_type(x)) {
  case T_LONG: case T_DOUBLE: case T_RATIO: case T_BIG: case T_DEC: return number;
  case T_TRUE: case T_FALSE: case T_CHAR: return comparable;
  case T_UUID: case T_FILE: return uuid;
  case T_VAR: return var;
  case T_STREAM: {
    int d = ((Stream *)x)->dir;
    return d & S_CHAN ? none : streams[d & S_IN ? 0 : d & S_OUT ? 1 : d & S_READER ? 2 : 3];
  }
  case T_STRING: return string;
  case T_KEYWORD: return keyword;
  case T_SYMBOL: return symbol;
  case T_EMPTY: return list;
  case T_CONS: return ((Cons *)x)->count < 0 ? seq : list;
  case T_LAZY: return lazy;
  case T_VSEQ: case T_RSEQ: return seq;
  case T_QUEUE: return queue;
  case T_VECTOR: return vector;
  case T_AMAP: case T_HMAP: return map;
  case T_SET: return set;
  case T_FN: return fn;
  case T_ATOM: return atom;
  case T_REF: case T_AGENT: return ref;
  case T_VOLATILE: return deref;
  case T_DELAY: case T_FUTURE: return pending;
  case T_INSTANCE: return rt_is_record(x) ? record : rt_is_reify(x) ? reified : none;
  }
  return none;
}

/* class keys are symbols naming the class: java.lang.String */
static V class_key(const char *full) { return rt_symbol(NULL, full); }

/* What {class impl} has for x's class or one it extends but Object, or NIL */
static V find_specific(V impls, V x) {
  V found;
  if (rt_type(x) == T_INSTANCE) {
    TypeObj *t = rt_itype(x);
    if ((found = rt_get3(impls, (V)t, NIL))) return found;
    /* by its class name, as clojure.lang.PersistentTreeMap, then its interfaces */
    if ((found = rt_get3(impls, class_key(t->cname), NIL))) return found;
    for (V s = rt_seq(t->ifaces); s; s = rt_next(s))
      if ((found = rt_get3(impls, rt_first(s), NIL))) return found;
  }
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
  return NIL;
}

/* The implementation vector for x in a protocol's table, or NIL. */
static V find_impl(V impls, V x) {
  if (x == NIL) return rt_get3(impls, rt_symbol(NULL, "nil"), NIL);
  V found = find_specific(impls, x);
  return found ? found : rt_get3(impls, class_key("java.lang.Object"), NIL);
}

/* (instance? k x) for the class or interface the symbol k names */
static V class_instance_slow(V k, V x) {
  if (!strcmp(rt_cstr(((Named *)k)->name), "java.lang.Object")) return TRUE_V;
  const char *name = rt_cstr(((Named *)k)->name);
  if (rt_type(x) == T_EXC) return BOOL(rt_exc_matches(x, name));
  if (rt_type(x) == T_INSTANCE) {
    TypeObj *t = rt_itype(x);
    if (!strcmp(t->cname, name)) return TRUE_V;
    for (V s = rt_seq(t->ifaces); s; s = rt_next(s)) {
      V i = rt_first(s);
      if (rt_type(i) == T_SYMBOL && !strcmp(rt_cstr(((Named *)i)->name), name)) return TRUE_V;
    }
  } else if (!strcmp(rt_type_name(x), name)) return TRUE_V;
  for (const char *const *t = supertypes(x); *t; t++) if (!strcmp(*t, name)) return TRUE_V;
  return FALSE_V;
}

/* What caches a lookup for x: its type, or what decides its class name
   and supertypes; NIL for what is not cached. Keys are compared by
   identity: a type, a host class's name object, or a fixnum. */
static V cache_key(V x) {
  switch (rt_type(x)) {
  case T_INSTANCE: return ((Instance *)x)->type;
  case T_EXC: case T_STREAM: return NIL;             /* class names vary: not cached */
  case T_HOBJ: { V c = ((HObj *)x)->cls; return IS_OBJ(c) ? c : NIL; }
  case T_BIG: return FIX(T_NTYPES + (int)x->aux);      /* two classes */
  case T_PARR: return FIX(2000 + (int)x->aux);         /* by element kind */
  case T_CONS: return FIX(((Cons *)x)->count < 0 ? 1000 : T_CONS);
  case T_VECTOR: return FIX(x->aux == RT_MAP_ENTRY ? 1001 : T_VECTOR);
  case T_TRANSIENT: {
    Transient *t = (Transient *)x;
    return FIX(t->kind != TR_COLL ? 1010 : rt_type(t->coll) == T_SET ? 1011 : rt_type(t->coll) == T_AMAP ? 1012 : 1013);
  }
  }
  return FIX(rt_type(x));
}

/* An entry of a dispatch cache: what `key` finds in `impls`. Entries are
   immutable and replaced whole, so a reader never sees a torn one; an
   entry keeps its table and key alive, so neither address is reused for
   another while it is cached. */
typedef struct { Obj h; V key; V impls; V impl; } CacheEntry;

static inline unsigned cache_hash(V key) {
  uintptr_t h = (uintptr_t)key;
  h ^= h >> 4; h ^= h >> 9;
  return (unsigned)h;
}
static inline unsigned cache_slot(V key) { return cache_hash(key) & (RT_PROTO_CACHE - 1); }

/* x's method in {class method}: for its own class, else a class or interface
   it has, as find_impl; those for Object and :default only if `objects` */
static V class_method(V methods, V x, bool objects) {
  V f;
  if ((f = find_specific(methods, x)) || !objects) return f;
  f = rt_get3(methods, class_key("java.lang.Object"), NIL);
  return f ? f : rt_get3(methods, rt_keyword(NULL, "default"), NIL);
}

/* (instance? k x) by its class (`class-instance?*`, which `.method` calls of
   classes written in Clojure test once per class having the method): the
   answer depends on x's class only, so it is cached by (class key, k) and
   names are compared once per pair, not on every call */
#define INSTANCE_CACHE 512
static V instance_cache[INSTANCE_CACHE];
static pthread_once_t instance_cache_once = PTHREAD_ONCE_INIT;
static void instance_cache_init(void) { rt_gc_add_root(instance_cache, sizeof instance_cache); }

V rt_class_instance_p(V k, V x) {
  if (x == NIL) return FALSE_V;
  V key = cache_key(x);
  if (key == NIL) return class_instance_slow(k, x);
  pthread_once(&instance_cache_once, instance_cache_init);
  unsigned i = (cache_hash(key) ^ (cache_hash(k) * 31u)) & (INSTANCE_CACHE - 1);
  CacheEntry *e = (CacheEntry *)__atomic_load_n(&instance_cache[i], __ATOMIC_ACQUIRE);
  if (e && e->key == key && e->impls == k) return e->impl;
  V r = class_instance_slow(k, x);
  CacheEntry *ne = NEW(CacheEntry, T_VBUF);
  ne->key = key; ne->impls = k; ne->impl = r;
  __atomic_store_n(&instance_cache[i], (V)ne, __ATOMIC_RELEASE);
  return r;
}

/* the class part of rt_class_method, by (table, class key); without it
   each lookup interns the name of every class x has */
#define CLASS_CACHE 64
static V class_cache[CLASS_CACHE];
static pthread_once_t class_cache_once = PTHREAD_ONCE_INIT;
static void class_cache_init(void) { rt_gc_add_root(class_cache, sizeof class_cache); }

/* `objects(x)` must depend only on x's class (its cache key) */
V rt_class_method(V methods, V x, bool (*objects)(V)) {
  V f;
  if (x == NIL) return rt_get3(methods, NIL, NIL);
  if (IS_OBJ(x) && x->tag != T_VAR && ((x->flags & HAS_META) || x->tag == T_INSTANCE)) {   /* ^{:type k} */
    static V type_kw;
    if (!type_kw) type_kw = rt_keyword(NULL, "type");                 /* interned: always the same */
    V m = rt_meta(x);
    V k = m != NIL ? rt_get2(m, type_kw) : NIL;
    if (rt_type(k) == T_KEYWORD && (f = rt_get3(methods, k, NIL))) return f;
  }
  V key = cache_key(x);
  if (key == NIL) return class_method(methods, x, objects(x));
  pthread_once(&class_cache_once, class_cache_init);
  unsigned i = (cache_hash(key) ^ cache_hash(methods)) & (CLASS_CACHE - 1);
  CacheEntry *e = (CacheEntry *)__atomic_load_n(&class_cache[i], __ATOMIC_ACQUIRE);
  if (e && e->key == key && e->impls == methods) return e->impl;
  f = class_method(methods, x, objects(x));
  CacheEntry *ne = NEW(CacheEntry, T_VBUF);
  ne->key = key; ne->impls = methods; ne->impl = f;
  __atomic_store_n(&class_cache[i], (V)ne, __ATOMIC_RELEASE);
  return f;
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
  if (key == NIL) return find_impl(impls, x);
  /* The type's slot, or one of the next three: which slot a type has comes
     from its address, and two types called in turn that shared the only one
     would throw each other out at every call. */
  unsigned slot = cache_slot(key), i = slot, free = RT_PROTO_CACHE;
  for (int way = 0; way < 4; way++) {
    i = (slot + way) & (RT_PROTO_CACHE - 1);
    CacheEntry *e = (CacheEntry *)__atomic_load_n(&p->cache[i], __ATOMIC_ACQUIRE);
    if (e && e->key == key && e->impls == impls) return e->impl;
    if (free == RT_PROTO_CACHE && (!e || e->impls != impls)) free = i;
  }
  i = free == RT_PROTO_CACHE ? slot : free;
  V found = find_impl(impls, x);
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
  V f = rt_imethod(x, IM_toString);
  return f ? rt_call(f, 1, &x) : NIL;
}

static void print_items(Buf *b, V v, const char *open, const char *close, bool readably, bool entries) {
  buf_puts(b, open);
  bool first = true;
  for (V s = rt_seq(v); s; s = rt_next(s)) {
    if (!first) buf_puts(b, entries ? ", " : " ");
    first = false;
    V e = rt_first(s);
    if (entries) {
      rt_print_to(b, rt_key(e), readably);
      buf_putc(b, ' ');
      rt_print_to(b, rt_val(e), readably);
    } else rt_print_to(b, e, readably);
  }
  buf_puts(b, close);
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
  /* collections print as Clojure's do */
  if (t->flags & (IF_MAP | IF_JMAP)) { print_items(b, v, "{", "}", readably, true); return; }
  if (t->flags & (IF_SET | IF_JSET)) { print_items(b, v, "#{", "}", readably, false); return; }
  if (t->flags & IF_VECTOR) { print_items(b, v, "[", "]", readably, false); return; }
  if (t->flags & (IF_SEQ | IF_LIST)) { print_items(b, v, "(", ")", readably, false); return; }
  if (t->kind == TYPE_DEFTYPE && !strcmp(t->cname, "clojure.lang.TaggedLiteral")) {   /* #tag form */
    buf_putc(b, '#');
    rt_print_to(b, rt_field_at(v, FIX(0)), readably);
    buf_putc(b, ' ');
    rt_print_to(b, rt_field_at(v, FIX(1)), readably);
    return;
  }
  char addr[32];
  snprintf(addr, sizeof addr, "0x%x", rt_ident32(v));
  buf_puts(b, "#object[");
  buf_puts(b, t->kind == TYPE_REIFY ? "clojure.lang.reify" : t->cname);
  buf_putc(b, ' ');
  buf_puts(b, addr);
  buf_putc(b, ' ');
  V s = rt_instance_to_string(v);
  if (!s) {
    Buf q = {0};
    buf_puts(&q, t->cname); buf_putc(&q, '@'); buf_puts(&q, addr + 2);
    s = rt_str_from(q.data, (int64_t)q.len);
    free(q.data);
  }
  rt_print_plain(b, s, readably);
  buf_putc(b, ']');
}

/* (str v): its toString, else Object's: class@address. The library's own
   collections are their printed text. */
void rt_str_instance(Buf *b, V v) {
  TypeObj *t = (TypeObj *)((Instance *)v)->type;
  V s = rt_instance_to_string(v);
  if (s) { rt_print_plain(b, s, false); return; }
  if (t->kind == TYPE_DEFTYPE && !strncmp(t->cname, "clojure.lang.", 13) && strcmp(t->cname, "clojure.lang.TaggedLiteral")) {
    rt_print_instance(b, v, true);
    return;
  }
  char q[24];
  snprintf(q, sizeof q, "@%llx", (unsigned long long)(uintptr_t)v);
  buf_puts(b, t->cname);
  buf_puts(b, q);
}

/* (deref x), (x args...) on a deftype or reify implementing IDeref / IFn */
V rt_instance_deref(V x) {
  V f = rt_imethod(x, IM_deref);
  if (!f) rt_error("java.lang.ClassCastException", "class %s cannot be cast to class clojure.lang.IDeref", rt_type_name(x));
  return rt_call(f, 1, &x);
}

V rt_instance_invoke(V x, int argc, V *argv) {
  V f = rt_imethod(x, IM_invoke);
  if (!f) rt_error("java.lang.ClassCastException", "class %s cannot be cast to class clojure.lang.IFn", rt_type_name(x));
  V *args = rt_alloc(sizeof(V) * (size_t)(argc + 1));
  args[0] = x;
  for (int i = 0; i < argc; i++) args[i + 1] = argv[i];
  return rt_call(f, argc + 1, args);
}

/* ------------------------------------------- the sorted collections' tree */

/* A node of the prelude's AVL tree: [key val left right height], one
   allocation; read with the tn-*  prims. */
V rt_tnode(V k, V v, V l, V r) {
  Array *a = rt_alloc(sizeof(Array) + 5 * sizeof(V));
  a->h.tag = T_ARRAY; a->n = 5;
  int64_t hl = l ? FIXVAL(((Array *)l)->items[4]) : 0, hr = r ? FIXVAL(((Array *)r)->items[4]) : 0;
  a->items[0] = k; a->items[1] = v; a->items[2] = l; a->items[3] = r;
  a->items[4] = FIX((hl > hr ? hl : hr) + 1);
  return (V)a;
}

/* (hash-ordered-coll c), (hash-unordered-coll c): as the hash of a sequence
   / set of c's elements (a map's hash is that of its entries, unordered) */
V rt_hash_ordered(V c) { return FIX((int32_t)rt_ordered_hash(c, false)); }
V rt_hash_unordered(V c) {
  uint32_t h = 0, n = 0;
  for (V s = rt_seq(c); s; s = rt_next(s), n++) h += rt_hash32(rt_first(s));
  return FIX((int32_t)rt_mix_coll(h, n));
}

/* (equals* a b): a.equals(b), the host's own equality: a type's equals
   method, else identity for a type; = for everything else */
V rt_host_equals(V a, V b) {
  if (rt_type(a) == T_INSTANCE && !rt_is_record(a)) {
    V m = rt_imethod(a, IM_equals);
    return m ? BOOL(TRUTHY(rt_call(m, 2, (V[]){a, b}))) : BOOL(a == b);
  }
  return BOOL(rt_equiv(a, b));
}
