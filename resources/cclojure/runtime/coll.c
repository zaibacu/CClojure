/* coll.c - sequences, lists, vectors, maps, sets, lazy seqs, atoms. */
#include "cclj.h"
#include <pthread.h>
#include <stdlib.h>
#include <string.h>

static void bad_type(const char *op, V v) __attribute__((noreturn));
static void bad_type(const char *op, V v) {
  rt_error("java.lang.IllegalArgumentException", "%s not supported on type: %s", op,
           v ? rt_type_name(v) : "nil");
}

/* ------------------------------------------------------------- vectors */

static VBuf *vbuf_new(int64_t cap) {
  if (cap < 4) cap = 4;
  VBuf *b = rt_alloc(sizeof(VBuf) + sizeof(V) * (size_t)cap);
  b->h.tag = T_VBUF; b->cap = cap; b->fill = 0; b->edit = NIL;
  return b;
}
static V vec_new(int64_t count, VBuf *tail, V root, int64_t shift) {
  Vector *v = NEW(Vector, T_VECTOR);
  v->count = count; v->buf = tail; v->root = root; v->shift = shift;
  return (V)v;
}
/* a vector of no more than 32 items: all in the tail */
static V vec_make(VBuf *b, int64_t n) { return vec_new(n, b, NIL, 5); }
static V empty_vector(void) { return vec_make(vbuf_new(4), 0); }

/* -- the trie. A node (or leaf) is a VBuf of 32; fill 32 so that no conj
   claims a slot in a leaf that becomes a tail again (pop). */
static VBuf *vnode_new(V edit) {
  VBuf *n = vbuf_new(32);
  n->fill = 32; n->edit = edit;
  return n;
}
/* node as edit's to change: itself if it is (edit not NIL), else a copy
   that is (a new node for NULL) */
static VBuf *vnode_editable(VBuf *n, V edit) {
  if (n && edit != NIL && n->edit == edit) return n;
  VBuf *c = vnode_new(edit);
  if (n) memcpy(c->items, n->items, sizeof(V) * 32);
  return c;
}
static V new_path(V edit, int64_t level, V node) {
  if (level == 0) return node;
  VBuf *r = vnode_new(edit);
  r->items[0] = new_path(edit, level - 5, node);
  return (V)r;
}
static V push_tail(V edit, int64_t count, int64_t level, VBuf *parent, V leaf) {
  int64_t sub = ((count - 1) >> level) & 31;
  V child = parent ? parent->items[sub] : NIL;
  VBuf *r = vnode_editable(parent, edit);
  r->items[sub] = level == 5 ? leaf
                : child ? push_tail(edit, count, level - 5, (VBuf *)child, leaf)
                        : new_path(edit, level - 5, leaf);
  return (V)r;
}
/* the full tail of a vector of count items into its trie (root, shift) */
static void vec_push_tail(V edit, int64_t count, V *root, int64_t *shift, VBuf *tail) {
  if ((count >> 5) > ((int64_t)1 << *shift)) {        /* the root is full: one level more */
    VBuf *r = vnode_new(edit);
    r->items[0] = *root;
    r->items[1] = new_path(edit, *shift, (V)tail);
    *root = (V)r; *shift += 5;
  } else *root = push_tail(edit, count, *shift, (VBuf *)*root, (V)tail);
}
static V do_assoc(V edit, int64_t level, VBuf *node, int64_t i, V x) {
  VBuf *r = vnode_editable(node, edit);
  if (level == 0) r->items[i & 31] = x;
  else {
    int64_t sub = (i >> level) & 31;
    r->items[sub] = do_assoc(edit, level - 5, (VBuf *)r->items[sub], i, x);
  }
  return (V)r;
}
/* the trie without its last leaf, for a vector of count items; NIL when
   nothing is left */
static V pop_tail(V edit, int64_t count, int64_t level, VBuf *node) {
  int64_t sub = ((count - 2) >> level) & 31;
  if (level > 5) {
    V child = pop_tail(edit, count, level - 5, (VBuf *)node->items[sub]);
    if (child == NIL && sub == 0) return NIL;
    VBuf *r = vnode_editable(node, edit);
    r->items[sub] = child;
    return (V)r;
  }
  if (sub == 0) return NIL;
  VBuf *r = vnode_editable(node, edit);
  r->items[sub] = NIL;
  return (V)r;
}
/* after pop_tail: a root with a single child gives way to it */
static void trim_root(V *root, int64_t *shift) {
  if (*root == NIL) *shift = 5;
  else if (*shift > 5 && ((VBuf *)*root)->items[1] == NIL) {
    *root = ((VBuf *)*root)->items[0];
    *shift -= 5;
  }
}

/* A vector of n items: leaves of 32 copied, the trie built in place (its
   nodes are the vector's until it is returned) */
V rt_vec_from_array(int64_t n, V *items) {
  if (n <= 32) {
    VBuf *b = vbuf_new(n);
    if (n) memcpy(b->items, items, sizeof(V) * (size_t)n);
    b->fill = n;
    return vec_make(b, n);
  }
  Vector *v = (Vector *)vec_new(n, NULL, NIL, 5);
  int64_t toff = rt_vec_tailoff(n);
  for (int64_t at = 0; at < toff; at += 32) {
    VBuf *leaf = vnode_new((V)v);
    memcpy(leaf->items, items + at, sizeof(V) * 32);
    vec_push_tail((V)v, at + 32, &v->root, &v->shift, leaf);
  }
  VBuf *tail = vbuf_new(32);
  memcpy(tail->items, items + toff, sizeof(V) * (size_t)(n - toff));
  tail->fill = n - toff;
  v->buf = tail;
  return (V)v;
}

/* conj appends in place to the tail when this vector owns its end (no other
   version has claimed the slot), so building vectors is cheap while older
   versions stay valid (they only see their first `count` items). A full
   tail goes into the trie, which copies one path. */
static V vec_conj(V vv, V x) {
  Vector *v = (Vector *)vv;
  int64_t n = v->count, tn = n - rt_vec_tailoff(n);
  VBuf *b = v->buf;
  if (tn < 32) {
    int64_t f = tn;
    if (tn < b->cap && __atomic_load_n(&b->fill, __ATOMIC_RELAXED) == tn &&
        __atomic_compare_exchange_n(&b->fill, &f, tn + 1, false, __ATOMIC_ACQ_REL, __ATOMIC_RELAXED)) {
      b->items[tn] = x;
      return vec_new(n + 1, b, v->root, v->shift);
    }
    VBuf *nb = vbuf_new(tn < 4 ? 8 : tn >= 16 ? 32 : tn * 2);
    memcpy(nb->items, b->items, sizeof(V) * (size_t)tn);
    nb->items[tn] = x;
    nb->fill = tn + 1;
    return vec_new(n + 1, nb, v->root, v->shift);
  }
  V root = v->root;
  int64_t shift = v->shift;
  vec_push_tail(NIL, n, &root, &shift, b);
  VBuf *nb = vbuf_new(32);
  nb->items[0] = x;
  nb->fill = 1;
  return vec_new(n + 1, nb, root, shift);
}
static V vec_assoc(V vv, int64_t i, V x) {
  Vector *v = (Vector *)vv;
  if (i == v->count) return vec_conj(vv, x);
  if (i < 0 || i > v->count) rt_error("java.lang.IndexOutOfBoundsException", "Index %lld out of bounds for length %lld", (long long)i, (long long)v->count);
  int64_t toff = rt_vec_tailoff(v->count);
  if (i >= toff) {
    int64_t tn = v->count - toff;
    VBuf *nb = vbuf_new(tn < 4 ? 8 : tn >= 16 ? 32 : tn * 2);
    memcpy(nb->items, v->buf->items, sizeof(V) * (size_t)tn);
    nb->items[i - toff] = x;
    nb->fill = tn;
    return vec_new(v->count, nb, v->root, v->shift);
  }
  return vec_new(v->count, v->buf, do_assoc(NIL, v->shift, (VBuf *)v->root, i, x), v->shift);
}
static V vec_pop(V vv) {
  Vector *v = (Vector *)vv;
  int64_t n = v->count;
  if (!n) rt_error("java.lang.IllegalStateException", "Can't pop empty vector");
  if (n == 1) return empty_vector();
  if (n - rt_vec_tailoff(n) > 1) return vec_new(n - 1, v->buf, v->root, v->shift);   /* the tail, shared */
  VBuf *tail = rt_vleaf(n, v->shift, v->root, v->buf, n - 2);
  V root = pop_tail(NIL, n, v->shift, (VBuf *)v->root);
  int64_t shift = v->shift;
  trim_root(&root, &shift);
  return vec_new(n - 1, tail, root, shift);
}
static V vseq_make(V vec, int64_t i, int tag) {
  VSeq *s = NEW(VSeq, (uint32_t)tag);
  s->vec = vec; s->i = i; s->end = ((Vector *)vec)->count;
  return (V)s;
}
static V vseq_of(V vec, int64_t i, int64_t end, V more) {
  VSeq *s = NEW(VSeq, T_VSEQ);
  s->vec = vec; s->i = i; s->end = end; s->more = more;
  return (V)s;
}
/* past a VSeq's last item: its more, as rest (a seq-able) or next (a seq) */
static V vseq_after(VSeq *s, bool next) {
  if (next) return rt_seq(s->more);
  return s->more != NIL ? s->more : EMPTY_V;
}

/* ------------------------------------------------------ chunked seqs */


V rt_chunked_seq_p(V s) { return BOOL(rt_type(s) == T_VSEQ); }
static int64_t chunk_end(VSeq *s) {
  int64_t b = (s->i / RT_CHUNK + 1) * RT_CHUNK;
  return b < s->end ? b : s->end;
}
/* the first chunk: a seq of its items alone, which count and nth read
   directly */
V rt_chunk_first(V sv) {
  VSeq *s = (VSeq *)sv;
  return vseq_of(s->vec, s->i, chunk_end(s), NIL);
}
V rt_chunk_rest(V sv) {
  VSeq *s = (VSeq *)sv;
  int64_t e = chunk_end(s);
  return e < s->end ? vseq_of(s->vec, e, s->end, s->more) : vseq_after(s, false);
}
V rt_chunk_next(V sv) { return rt_seq(rt_chunk_rest(sv)); }
/* a chunk being filled: a vector no one else sees until rt_chunk */
V rt_chunk_buffer(V n) {
  int64_t cap = rt_to_i64(n);
  VBuf *b = vbuf_new(cap > 0 ? cap : 1);
  return vec_make(b, 0);
}
V rt_chunk_append(V bv, V x) {
  Vector *v = (Vector *)bv;
  if (v->count >= 32) {                             /* past a chunk: as a vector grows */
    *v = *(Vector *)vec_conj(bv, x);
    return NIL;
  }
  if (v->count == v->buf->cap) {
    VBuf *nb = vbuf_new(v->buf->cap * 2 > 32 ? 32 : v->buf->cap * 2);
    memcpy(nb->items, v->buf->items, sizeof(V) * (size_t)v->count);
    v->buf = nb;
  }
  v->buf->items[v->count++] = x;
  v->buf->fill = v->count;
  return NIL;
}
V rt_chunk(V b) { return b; }
/* range's next chunk: up to 32 numbers from start by step while they are
   before end (step 0: start, while it is not end); empty at the end. As
   Clojure's LongRange, longs stop where the next would overflow. */
V rt_range_chunk(V start, V end, V step) {
  VBuf *b = vbuf_new(RT_CHUNK);
  int64_t n = 0;
  if (rt_type(start) == T_LONG && rt_type(end) == T_LONG && rt_type(step) == T_LONG) {
    int64_t x = rt_to_i64(start), e = rt_to_i64(end), d = rt_to_i64(step);
    while (n < RT_CHUNK && (d > 0 ? x < e : d < 0 ? x > e : x != e)) {
      b->items[n++] = rt_from_i64(x);
      if (__builtin_add_overflow(x, d, &x)) break;
    }
    b->fill = n;
    return vec_make(b, n);
  }
  {
    int dir = rt_pos_p(step) == TRUE_V ? 1 : rt_neg_p(step) == TRUE_V ? -1 : 0;
    V x = start;
    while (n < RT_CHUNK && (dir > 0 ? rt_lt(x, end) == TRUE_V : dir < 0 ? rt_lt(end, x) == TRUE_V
                                                               : rt_numeq(x, end) != TRUE_V)) {
      b->items[n++] = x;
      if (n < RT_CHUNK) x = rt_add(x, step);
    }
  }
  b->fill = n;
  return vec_make(b, n);
}
V rt_chunk_cons(V chunk, V rest) {
  if (rt_type(chunk) == T_VSEQ) {                   /* a chunk-first */
    VSeq *c = (VSeq *)chunk;
    return vseq_of(c->vec, c->i, c->end, rest);
  }
  int64_t n = ((Vector *)chunk)->count;
  return n ? vseq_of(chunk, 0, n, rest) : rest;
}

/* -------------------------------------------------------------- lists */

static V list_cons(V x, V rest, int64_t count) {
  Cons *c = NEW(Cons, T_CONS);
  c->first = x; c->rest = rest; c->count = count;
  return (V)c;
}

V rt_list_n(int n, V *a) {
  V l = EMPTY_V;
  for (int i = n - 1; i >= 0; i--) l = list_cons(a[i], l, n - i);
  return l;
}

static bool is_seq_type(V c) {
  int t = rt_type(c);
  return t == T_CONS || t == T_EMPTY || t == T_LAZY || t == T_VSEQ || t == T_RSEQ;
}

V rt_cons(V x, V coll) {
  if (coll == NIL) return list_cons(x, EMPTY_V, 1);
  if (is_seq_type(coll)) return list_cons(x, coll, -1);
  V s = rt_seq(coll);
  return list_cons(x, s ? s : EMPTY_V, -1);
}

/* ---------------------------------------------------------------- lazy */

/* A lazy seq or delay is computed once: the first thread to claim it
   (NEW -> BUSY) computes it, others wait. If the computation throws,
   rt_throw puts it back to NEW (rt_release_realizing), so a later access
   tries again. */
static pthread_mutex_t lazy_mu = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t lazy_cv = PTHREAD_COND_INITIALIZER;
static int lazy_waiters;

static void lazy_wake(void) {
  if (__atomic_load_n(&lazy_waiters, __ATOMIC_SEQ_CST) == 0) return;
  pthread_mutex_lock(&lazy_mu);
  pthread_cond_broadcast(&lazy_cv);
  pthread_mutex_unlock(&lazy_mu);
}

static void lazy_wait(Lazy *l) {
  rt_blocking_enter();
  pthread_mutex_lock(&lazy_mu);
  __atomic_fetch_add(&lazy_waiters, 1, __ATOMIC_SEQ_CST);
  while (__atomic_load_n(&l->realized, __ATOMIC_SEQ_CST) == LAZY_BUSY) pthread_cond_wait(&lazy_cv, &lazy_mu);
  __atomic_fetch_sub(&lazy_waiters, 1, __ATOMIC_SEQ_CST);
  pthread_mutex_unlock(&lazy_mu);
  rt_blocking_leave();
}

static bool realizing_here(Lazy *l) {
  rt_thread *t = rt_self;
  for (int i = 0; i < t->nrealizing; i++) if (t->realizing[i] == l) return true;
  return false;
}

void rt_release_realizing(int depth) {
  rt_thread *t = rt_self;
  bool any = false;
  while (t->nrealizing > depth) {
    Lazy *l = t->realizing[--t->nrealizing];
    __atomic_store_n(&l->realized, LAZY_NEW, __ATOMIC_SEQ_CST);
    any = true;
  }
  if (any) lazy_wake();
}

static V realize(Lazy *l, bool seq) {
  for (;;) {
    int64_t s = __atomic_load_n(&l->realized, __ATOMIC_ACQUIRE);
    if (s == LAZY_DONE) return l->val;
    if (s == LAZY_NEW) {
      int64_t expect = LAZY_NEW;
      if (!__atomic_compare_exchange_n(&l->realized, &expect, LAZY_BUSY, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST))
        continue;
      rt_thread *t = rt_self;
      if (t->nrealizing == t->realizing_cap) {
        t->realizing_cap = t->realizing_cap ? t->realizing_cap * 2 : 64;
        t->realizing = realloc(t->realizing, sizeof(Lazy *) * (size_t)t->realizing_cap);
        if (!t->realizing) abort();
      }
      t->realizing[t->nrealizing++] = l;
      V v = rt_call(l->fn, 0, NULL);
      if (seq) v = rt_seq(v);
      l->val = v;
      l->fn = NIL;
      t->nrealizing--;
      __atomic_store_n(&l->realized, LAZY_DONE, __ATOMIC_SEQ_CST);
      lazy_wake();
      return v;
    }
    if (realizing_here(l)) {            /* asked for itself while computing */
      V v = rt_call(l->fn, 0, NULL);
      return seq ? rt_seq(v) : v;
    }
    lazy_wait(l);
  }
}

V rt_make_lazy(V fn) {
  Lazy *l = NEW(Lazy, T_LAZY);
  l->fn = fn;
  return (V)l;
}
static V lazy_sval(V lv) { return realize((Lazy *)lv, true); }
V rt_make_delay(V fn) {
  Lazy *l = NEW(Lazy, T_DELAY);
  l->fn = fn;
  return (V)l;
}
V rt_force(V d) {
  if (rt_type(d) != T_DELAY) return d;
  return realize((Lazy *)d, false);
}
V rt_realized_p(V d) {
  int t = rt_type(d);
  if (t == T_LAZY || t == T_DELAY) return BOOL(__atomic_load_n(&((Lazy *)d)->realized, __ATOMIC_ACQUIRE) == LAZY_DONE);
  if (t == T_FUTURE) return BOOL(rt_future_realized(d));
  if (t == T_INSTANCE) return BOOL(TRUTHY(rt_icall(d, IM_isRealized, "clojure.lang.IPending", 0)));
  return TRUE_V;
}

/* ----------------------------------------------------------------- maps */

#define AMAP_MAX 8
static Obj hsub_marker = {T_NIL, 0, 0xC0DE};
#define HSUB ((V)&hsub_marker)

static inline bool keq(V a, V b) { return a == b || rt_equiv(a, b); }

static AMap *amap_new(int64_t n) {
  AMap *m = rt_alloc(sizeof(AMap) + sizeof(V) * 2 * (size_t)n);
  m->h.tag = T_AMAP; m->count = n;
  return m;
}
static int64_t amap_index(AMap *m, V k) {
  for (int64_t i = 0; i < m->count; i++) if (m->kvs[2 * i] == k) return i;
  for (int64_t i = 0; i < m->count; i++) if (keq(m->kvs[2 * i], k)) return i;
  return -1;
}

static HNode *hnode_new(uint32_t n) {
  HNode *nd = rt_alloc(sizeof(HNode) + sizeof(V) * 2 * n);
  nd->h.tag = T_HNODE; nd->n = n; nd->edit = NIL; nd->h.aux = n;
  return nd;
}
/* a transient's node, with room for cap entries (h.aux) so that it can
   take more in place */
static HNode *hnode_new_t(V edit, uint32_t n, uint32_t cap) {
  HNode *nd = rt_alloc(sizeof(HNode) + sizeof(V) * 2 * cap);
  nd->h.tag = T_HNODE; nd->n = n; nd->edit = edit; nd->h.aux = cap;
  return nd;
}
static HColl *hcoll_new(uint32_t h, uint32_t n) {
  HColl *c = rt_alloc(sizeof(HColl) + sizeof(V) * 2 * n);
  c->h.tag = T_HCOLL; c->hash = h; c->n = n;
  return c;
}

static V node_assoc(V node, int shift, uint32_t h, V k, V v, int *added);

static V make_pair_node(int shift, V k1, V v1, uint32_t h1, V k2, V v2, uint32_t h2) {
  if (h1 == h2 || shift >= 35) {
    HColl *c = hcoll_new(h1, 2);
    c->kvs[0] = k1; c->kvs[1] = v1; c->kvs[2] = k2; c->kvs[3] = v2;
    return (V)c;
  }
  int added;
  V n = (V)hnode_new(0);
  n = node_assoc(n, shift, h1, k1, v1, &added);
  return node_assoc(n, shift, h2, k2, v2, &added);
}

static V node_assoc(V node, int shift, uint32_t h, V k, V v, int *added) {
  if (node->tag == T_HCOLL) {
    HColl *c = (HColl *)node;
    if (c->hash == h) {
      for (uint32_t i = 0; i < c->n; i++)
        if (keq(c->kvs[2 * i], k)) {
          if (c->kvs[2 * i + 1] == v) return node;
          HColl *nc = hcoll_new(h, c->n);
          memcpy(nc->kvs, c->kvs, sizeof(V) * 2 * c->n);
          nc->kvs[2 * i + 1] = v;
          return (V)nc;
        }
      HColl *nc = hcoll_new(h, c->n + 1);
      memcpy(nc->kvs, c->kvs, sizeof(V) * 2 * c->n);
      nc->kvs[2 * c->n] = k; nc->kvs[2 * c->n + 1] = v;
      *added = 1;
      return (V)nc;
    }
    /* different hash: push the collision node one level down */
    HNode *wrap = hnode_new(1);
    wrap->bitmap = 1u << ((c->hash >> shift) & 31);
    wrap->slots[0] = HSUB; wrap->slots[1] = node;
    return node_assoc((V)wrap, shift, h, k, v, added);
  }
  HNode *nd = (HNode *)node;
  uint32_t bit = 1u << ((h >> shift) & 31);
  uint32_t idx = (uint32_t)__builtin_popcount(nd->bitmap & (bit - 1));
  if (!(nd->bitmap & bit)) {
    HNode *nn = hnode_new(nd->n + 1);
    nn->bitmap = nd->bitmap | bit;
    memcpy(nn->slots, nd->slots, sizeof(V) * 2 * idx);
    nn->slots[2 * idx] = k; nn->slots[2 * idx + 1] = v;
    memcpy(nn->slots + 2 * idx + 2, nd->slots + 2 * idx, sizeof(V) * 2 * (nd->n - idx));
    *added = 1;
    return (V)nn;
  }
  V ek = nd->slots[2 * idx], ev = nd->slots[2 * idx + 1];
  V repl;
  if (ek == HSUB) {
    V child = node_assoc(ev, shift + 5, h, k, v, added);
    if (child == ev) return node;
    repl = child;
  } else if (keq(ek, k)) {
    if (ev == v) return node;
    HNode *nn = hnode_new(nd->n);
    nn->bitmap = nd->bitmap;
    memcpy(nn->slots, nd->slots, sizeof(V) * 2 * nd->n);
    nn->slots[2 * idx + 1] = v;
    return (V)nn;
  } else {
    *added = 1;
    repl = make_pair_node(shift + 5, ek, ev, rt_hash32(ek), k, v, h);
  }
  HNode *nn = hnode_new(nd->n);
  nn->bitmap = nd->bitmap;
  memcpy(nn->slots, nd->slots, sizeof(V) * 2 * nd->n);
  nn->slots[2 * idx] = HSUB; nn->slots[2 * idx + 1] = repl;
  return (V)nn;
}

static bool node_get(V node, int shift, uint32_t h, V k, V *out) {
  for (;;) {
    if (node->tag == T_HCOLL) {
      HColl *c = (HColl *)node;
      if (c->hash != h) return false;
      for (uint32_t i = 0; i < c->n; i++)
        if (keq(c->kvs[2 * i], k)) { *out = c->kvs[2 * i + 1]; return true; }
      return false;
    }
    HNode *nd = (HNode *)node;
    uint32_t bit = 1u << ((h >> shift) & 31);
    if (!(nd->bitmap & bit)) return false;
    uint32_t idx = (uint32_t)__builtin_popcount(nd->bitmap & (bit - 1));
    V ek = nd->slots[2 * idx];
    if (ek == HSUB) { node = nd->slots[2 * idx + 1]; shift += 5; continue; }
    if (keq(ek, k)) { *out = nd->slots[2 * idx + 1]; return true; }
    return false;
  }
}

/* returns NIL when the node becomes empty */
static V node_dissoc(V node, int shift, uint32_t h, V k, int *removed) {
  if (node->tag == T_HCOLL) {
    HColl *c = (HColl *)node;
    if (c->hash != h) return node;
    for (uint32_t i = 0; i < c->n; i++)
      if (keq(c->kvs[2 * i], k)) {
        *removed = 1;
        if (c->n == 1) return NIL;
        HColl *nc = hcoll_new(h, c->n - 1);
        memcpy(nc->kvs, c->kvs, sizeof(V) * 2 * i);
        memcpy(nc->kvs + 2 * i, c->kvs + 2 * i + 2, sizeof(V) * 2 * (c->n - i - 1));
        return (V)nc;
      }
    return node;
  }
  HNode *nd = (HNode *)node;
  uint32_t bit = 1u << ((h >> shift) & 31);
  if (!(nd->bitmap & bit)) return node;
  uint32_t idx = (uint32_t)__builtin_popcount(nd->bitmap & (bit - 1));
  V ek = nd->slots[2 * idx];
  if (ek == HSUB) {
    V child = nd->slots[2 * idx + 1];
    V nc = node_dissoc(child, shift + 5, h, k, removed);
    if (nc == child) return node;
    if (nc != NIL) {
      HNode *nn = hnode_new(nd->n);
      nn->bitmap = nd->bitmap;
      memcpy(nn->slots, nd->slots, sizeof(V) * 2 * nd->n);
      nn->slots[2 * idx + 1] = nc;
      return (V)nn;
    }
  } else if (!keq(ek, k)) {
    return node;
  } else {
    *removed = 1;
  }
  if (nd->n == 1) return NIL;
  HNode *nn = hnode_new(nd->n - 1);
  nn->bitmap = nd->bitmap & ~bit;
  memcpy(nn->slots, nd->slots, sizeof(V) * 2 * idx);
  memcpy(nn->slots + 2 * idx, nd->slots + 2 * idx + 2, sizeof(V) * 2 * (nd->n - idx - 1));
  return (V)nn;
}

typedef void (*kv_fn)(void *ctx, V k, V v);
static void node_each(V node, kv_fn f, void *ctx) {
  if (node->tag == T_HCOLL) {
    HColl *c = (HColl *)node;
    for (uint32_t i = 0; i < c->n; i++) f(ctx, c->kvs[2 * i], c->kvs[2 * i + 1]);
    return;
  }
  HNode *nd = (HNode *)node;
  for (uint32_t i = 0; i < nd->n; i++) {
    if (nd->slots[2 * i] == HSUB) node_each(nd->slots[2 * i + 1], f, ctx);
    else f(ctx, nd->slots[2 * i], nd->slots[2 * i + 1]);
  }
}
static void map_each(V m, kv_fn f, void *ctx) {
  if (m->tag == T_AMAP) {
    AMap *a = (AMap *)m;
    for (int64_t i = 0; i < a->count; i++) f(ctx, a->kvs[2 * i], a->kvs[2 * i + 1]);
    return;
  }
  HMap *hm = (HMap *)m;
  if (hm->has_nil) f(ctx, NIL, hm->nil_val);
  if (hm->root) node_each(hm->root, f, ctx);
}

static HMap *hmap_copy(HMap *m) {
  HMap *n = NEW(HMap, T_HMAP);
  *n = *m;
  return n;
}
static V hmap_assoc(V mv, V k, V v) {
  HMap *m = (HMap *)mv;
  if (k == NIL) {
    if (m->has_nil && m->nil_val == v) return mv;
    HMap *n = hmap_copy(m);
    if (!n->has_nil) n->count++;
    n->has_nil = true; n->nil_val = v;
    return (V)n;
  }
  int added = 0;
  V root = m->root ? m->root : (V)hnode_new(0);
  V nr = node_assoc(root, 0, rt_hash32(k), k, v, &added);
  if (nr == m->root) return mv;
  HMap *n = hmap_copy(m);
  n->root = nr; n->count += added;
  return (V)n;
}

/* ------------------------------------- transient maps: edits in place */

/* An entry put into node, changing in place the nodes edit owns: those it
   made. Any other node on the path is copied once, and the copy is edit's. */
static V node_assoc_t(V edit, V node, int shift, uint32_t h, V k, V v, int *added) {
  if (node->tag == T_HCOLL) return node_assoc(node, shift, h, k, v, added);
  HNode *nd = (HNode *)node;
  uint32_t bit = 1u << ((h >> shift) & 31);
  uint32_t idx = (uint32_t)__builtin_popcount(nd->bitmap & (bit - 1));
  if (!(nd->bitmap & bit)) {
    *added = 1;
    if (nd->edit == edit && nd->h.aux > nd->n) {     /* room in it: in place */
      memmove(nd->slots + 2 * idx + 2, nd->slots + 2 * idx, sizeof(V) * 2 * (nd->n - idx));
      nd->slots[2 * idx] = k; nd->slots[2 * idx + 1] = v;
      nd->bitmap |= bit; nd->n++;
      return node;
    }
    uint32_t cap = nd->n < 2 ? 4 : nd->n * 2;       /* as Clojure's: twice as many */
    if (cap > 32) cap = 32;
    HNode *nn = hnode_new_t(edit, nd->n + 1, cap);
    nn->bitmap = nd->bitmap | bit;
    memcpy(nn->slots, nd->slots, sizeof(V) * 2 * idx);
    nn->slots[2 * idx] = k; nn->slots[2 * idx + 1] = v;
    memcpy(nn->slots + 2 * idx + 2, nd->slots + 2 * idx, sizeof(V) * 2 * (nd->n - idx));
    return (V)nn;
  }
  V ek = nd->slots[2 * idx], ev = nd->slots[2 * idx + 1];
  if (ek != HSUB && keq(ek, k) && ev == v) return node;
  if (nd->edit != edit) {
    HNode *nn = hnode_new(nd->n);
    nn->edit = edit;
    nn->bitmap = nd->bitmap;
    memcpy(nn->slots, nd->slots, sizeof(V) * 2 * nd->n);
    nd = nn;
  }
  if (ek == HSUB) nd->slots[2 * idx + 1] = node_assoc_t(edit, ev, shift + 5, h, k, v, added);
  else if (keq(ek, k)) nd->slots[2 * idx + 1] = v;
  else {
    *added = 1;
    nd->slots[2 * idx] = HSUB;
    nd->slots[2 * idx + 1] = make_pair_node(shift + 5, ek, ev, rt_hash32(ek), k, v, h);
  }
  return (V)nd;
}
/* An entry put into m, a hash map no one else sees yet */
static void hmap_put_t(V edit, HMap *m, V k, V v) {
  if (k == NIL) {
    if (!m->has_nil) m->count++;
    m->has_nil = true; m->nil_val = v;
    return;
  }
  int added = 0;
  if (!m->root) m->root = (V)hnode_new_t(edit, 0, 4);
  m->root = node_assoc_t(edit, m->root, 0, rt_hash32(k), k, v, &added);
  m->count += added;
}

static V map_get(V m, V k, V nf) {
  if (m->tag == T_AMAP) {
    int64_t i = amap_index((AMap *)m, k);
    return i < 0 ? nf : ((AMap *)m)->kvs[2 * i + 1];
  }
  HMap *hm = (HMap *)m;
  if (k == NIL) return hm->has_nil ? hm->nil_val : nf;
  V out;
  if (hm->root && node_get(hm->root, 0, rt_hash32(k), k, &out)) return out;
  return nf;
}
static bool map_has(V m, V k) {
  static Obj sentinel = {T_FALSE, 0, 2};
  return map_get(m, k, (V)&sentinel) != (V)&sentinel;
}

static V map_assoc(V m, V k, V v) {
  if (m->tag == T_AMAP) {
    AMap *a = (AMap *)m;
    int64_t i = amap_index(a, k);
    if (i >= 0) {
      if (a->kvs[2 * i + 1] == v) return m;
      AMap *n = amap_new(a->count);
      memcpy(n->kvs, a->kvs, sizeof(V) * 2 * (size_t)a->count);
      n->kvs[2 * i + 1] = v;
      return (V)n;
    }
    if (a->count < AMAP_MAX) {
      AMap *n = amap_new(a->count + 1);
      memcpy(n->kvs, a->kvs, sizeof(V) * 2 * (size_t)a->count);
      n->kvs[2 * a->count] = k; n->kvs[2 * a->count + 1] = v;
      return (V)n;
    }
    V h = (V)NEW(HMap, T_HMAP);
    for (int64_t j = 0; j < a->count; j++) h = hmap_assoc(h, a->kvs[2 * j], a->kvs[2 * j + 1]);
    return hmap_assoc(h, k, v);
  }
  return hmap_assoc(m, k, v);
}

static V map_dissoc(V m, V k) {
  if (m->tag == T_AMAP) {
    AMap *a = (AMap *)m;
    int64_t i = amap_index(a, k);
    if (i < 0) return m;
    AMap *n = amap_new(a->count - 1);
    memcpy(n->kvs, a->kvs, sizeof(V) * 2 * (size_t)i);
    memcpy(n->kvs + 2 * i, a->kvs + 2 * i + 2, sizeof(V) * 2 * (size_t)(a->count - i - 1));
    return (V)n;
  }
  HMap *hm = (HMap *)m;
  if (k == NIL) {
    if (!hm->has_nil) return m;
    HMap *n = hmap_copy(hm);
    n->has_nil = false; n->nil_val = NIL; n->count--;
    return (V)n;
  }
  if (!hm->root) return m;
  int removed = 0;
  V nr = node_dissoc(hm->root, 0, rt_hash32(k), k, &removed);
  if (!removed) return m;
  HMap *n = hmap_copy(hm);
  n->root = nr; n->count--;
  return (V)n;
}

static V empty_map(void) { return (V)amap_new(0); }
static V empty_hmap(void) { return (V)NEW(HMap, T_HMAP); }
static int64_t map_count(V m) { return m->tag == T_AMAP ? ((AMap *)m)->count : ((HMap *)m)->count; }

/* a map entry is a 2-vector marked as one (map-entry?, clojure.lang.MapEntry) */
V rt_map_entry(V k, V v) {
  V kv[2] = {k, v};
  V e = rt_vec_from_array(2, kv);
  e->aux = RT_MAP_ENTRY;
  return e;
}
V rt_map_entry_p(V x) { return BOOL(rt_type(x) == T_VECTOR && x->aux == RT_MAP_ENTRY); }

typedef struct { V *items; int64_t i; } Collect;
static void collect_entry(void *ctx, V k, V v) { Collect *c = ctx; c->items[c->i++] = rt_map_entry(k, v); }
static void collect_key(void *ctx, V k, V v) { (void)v; Collect *c = ctx; c->items[c->i++] = k; }
static void collect_val(void *ctx, V k, V v) { (void)k; Collect *c = ctx; c->items[c->i++] = v; }

static V map_seq_with(V m, kv_fn f) {
  int64_t n = map_count(m);
  if (!n) return NIL;
  Array *arr = rt_alloc(sizeof(Array) + sizeof(V) * (size_t)n);
  arr->h.tag = T_ARRAY; arr->n = n;
  Collect c = {arr->items, 0};
  map_each(m, f, &c);
  return vseq_make(rt_vec_from_array(n, arr->items), 0, T_VSEQ);
}

typedef struct { uint32_t h; bool java; } HashSum;
static void hash_entry(void *ctx, V k, V v) {
  HashSum *s = ctx;
  if (s->java) s->h += rt_java_hash32(k) ^ rt_java_hash32(v);
  else s->h += rt_mix_coll(31u * (31u + rt_hash32(k)) + rt_hash32(v), 2);       /* the entry as a vector */
}
static void hash_key(void *ctx, V k, V v) {
  (void)v;
  HashSum *s = ctx;
  s->h += s->java ? rt_java_hash32(k) : rt_hash32(k);
}
uint32_t rt_unordered_hash(V v, bool java) {
  HashSum s = {0, java};
  bool set = v->tag == T_SET;
  V m = set ? ((Set *)v)->map : v;
  map_each(m, set ? hash_key : hash_entry, &s);
  return java ? s.h : rt_mix_coll(s.h, (uint32_t)map_count(m));
}

/* ----------------------------------------------------------------- sets */

static V set_make(V map) {
  Set *s = NEW(Set, T_SET);
  s->map = map;
  return (V)s;
}
static V set_conj(V s, V x) {
  V m = ((Set *)s)->map;
  if (map_has(m, x)) return s;
  return set_make(map_assoc(m, x, x));
}

/* an array map of n entries from kvs, keys known to be distinct, n <= 8 */
V rt_amap_distinct(int n, V *kvs) {
  AMap *m = amap_new(n);
  memcpy(m->kvs, kvs, sizeof(V) * 2 * (size_t)n);
  return (V)m;
}
V rt_amap_at(void *mem, int n, V *a) {
  memset(mem, 0, RT_AMAP_AT_SIZE(n));
  AMap *m = mem;
  m->h.tag = T_AMAP; m->count = n / 2;
  memcpy(m->kvs, a, sizeof(V) * (size_t)n);
  return (V)m;
}
V rt_hash_map_n(int n, V *a) {
  if (n & 1) rt_error("java.lang.IllegalArgumentException", "No value supplied for key: %s", "?");
  if (n / 2 <= AMAP_MAX) return rt_array_map_n(n, a);    /* one map, as assoc after assoc would end */
  V m = empty_map();
  for (int i = 0; i < n; i += 2) m = map_assoc(m, a[i], a[i + 1]);
  return m;
}
/* A literal's keys that are equal at run time: an error, as on the JVM
   (the functions, hash-map and hash-set, keep the last instead) */
static void duplicate_key(int n, V *a, int step) __attribute__((noreturn));
static void duplicate_key(int n, V *a, int step) {
  for (int i = step; i < n; i += step)
    for (int j = 0; j < i; j += step)
      if (keq(a[j], a[i]))
        rt_error("java.lang.IllegalArgumentException", "Duplicate key: %s", rt_cstr(rt_pr_str_n(1, a + i)));
  abort();
}
V rt_map_lit_n(int n, V *a) {
  V m = rt_hash_map_n(n, a);
  if (map_count(m) != n / 2) duplicate_key(n, a, 2);
  return m;
}
V rt_set_lit_n(int n, V *a) {
  V s = rt_hash_set_n(n, a);
  if (map_count(((Set *)s)->map) != n) duplicate_key(n, a, 1);
  return s;
}
/* array-map: in the order given, however many */
V rt_array_map_n(int n, V *a) {
  if (n & 1) rt_error("java.lang.IllegalArgumentException", "No value supplied for key: %s", rt_cstr(rt_pr_str_n(1, a + n - 1)));
  AMap *m = amap_new(n / 2);
  m->count = 0;
  for (int i = 0; i < n; i += 2) {
    int64_t at = amap_index(m, a[i]);
    if (at < 0) { at = m->count++; m->kvs[2 * at] = a[i]; }
    m->kvs[2 * at + 1] = a[i + 1];
  }
  return (V)m;
}
/* (hash-map ...): in hash order from the first entry on, as on the JVM */
V rt_hash_map_fn(int n, V *a) {
  if (n & 1) rt_error("java.lang.IllegalArgumentException", "No value supplied for key: %s", rt_cstr(rt_pr_str_n(1, a + n - 1)));
  if (!n) return empty_map();
  V m = empty_hmap();
  for (int i = 0; i < n; i += 2) m = map_assoc(m, a[i], a[i + 1]);
  return m;
}
V rt_hash_set_n(int n, V *a) {
  V s = set_make(empty_hmap());
  for (int i = 0; i < n; i++) s = set_conj(s, a[i]);
  return s;
}
V rt_set(V c) {
  if (rt_type(c) == T_SET) return rt_put_meta(c, NIL);
  HMap *m = (HMap *)empty_hmap();
  V s = set_make((V)m);                           /* its nodes are s's to change, until returned */
  for (RtCur q = rt_cur_of(c); rt_cur_more(&q); rt_cur_step(&q)) {
    V x = rt_cur_get(&q);
    if (!map_has((V)m, x)) hmap_put_t(s, m, x, x);
  }
  return s;
}

/* ------------------------------------------------------------ seq ops */

static V string_seq(V s) {
  Str *st = (Str *)s;
  if (st->len == 0) return NIL;
  V v = empty_vector();
  const unsigned char *p = (const unsigned char *)st->data, *e = p + st->len;
  while (p < e) {
    uint32_t cp = *p++;
    if (cp >= 0xC0) {
      int extra = cp >= 0xF0 ? 3 : cp >= 0xE0 ? 2 : 1;
      cp &= (0x3F >> extra);
      while (extra-- && p < e) cp = (cp << 6) | (*p++ & 0x3F);
    }
    v = vec_conj(v, rt_char(cp));
  }
  return vseq_make(v, 0, T_VSEQ);
}

static V queue_seq(V c);

V rt_seq(V c) {
  switch (rt_type(c)) {
  case T_QUEUE: return queue_seq(c);
  case T_PARR: return rt_parr_seq(c);
  case T_NIL: case T_EMPTY: return NIL;
  case T_CONS: case T_VSEQ: case T_RSEQ: return c;
  case T_LAZY: return lazy_sval(c);
  case T_VECTOR: return ((Vector *)c)->count ? vseq_make(c, 0, T_VSEQ) : NIL;
  case T_AMAP: case T_HMAP: return map_seq_with(c, collect_entry);
  case T_INSTANCE:
    if (rt_is_record(c)) return rt_seq(rt_record_map(c));
    if (rt_imethod(c, IM_seq)) return rt_icall(c, IM_seq, "clojure.lang.Seqable", 0);
    break;
  case T_SET: return map_seq_with(((Set *)c)->map, collect_key);
  case T_STRING: return string_seq(c);
  case T_ARRAY: {
    Array *a = (Array *)c;
    return a->n ? vseq_make(rt_vec_from_array(a->n, a->items), 0, T_VSEQ) : NIL;
  }
  }
  rt_error("java.lang.IllegalArgumentException", "Don't know how to create ISeq from: %s", rt_type_name(c));
}

V rt_first(V c) {
  switch (rt_type(c)) {
  case T_NIL: case T_EMPTY: return NIL;
  case T_CONS: return ((Cons *)c)->first;
  case T_VSEQ: case T_RSEQ: return rt_vec_nth(((VSeq *)c)->vec, ((VSeq *)c)->i);
  case T_VECTOR: return ((Vector *)c)->count ? rt_vec_nth(c, 0) : NIL;
  case T_INSTANCE: if (rt_iflags(c) & IF_SEQ) return rt_icall(c, IM_first, "clojure.lang.ISeq", 0); break;
  }
  V s = rt_seq(c);
  return s ? rt_first(s) : NIL;
}

V rt_rest(V c) {
  switch (rt_type(c)) {
  case T_NIL: case T_EMPTY: return EMPTY_V;
  case T_CONS: { V r = ((Cons *)c)->rest; return r ? r : EMPTY_V; }
  case T_VSEQ: {
    VSeq *s = (VSeq *)c;
    return s->i + 1 < s->end ? vseq_of(s->vec, s->i + 1, s->end, s->more) : vseq_after(s, false);
  }
  case T_RSEQ: {
    VSeq *s = (VSeq *)c;
    return s->i > 0 ? vseq_make(s->vec, s->i - 1, T_RSEQ) : EMPTY_V;
  }
  case T_INSTANCE: if (rt_iflags(c) & IF_SEQ) return rt_icall(c, IM_more, "clojure.lang.ISeq", 0); break;
  }
  V s = rt_seq(c);
  return s ? rt_rest(s) : EMPTY_V;
}

V rt_next(V c) {
  switch (rt_type(c)) {
  case T_CONS: return rt_seq(((Cons *)c)->rest);
  case T_VSEQ: {
    VSeq *s = (VSeq *)c;
    return s->i + 1 < s->end ? vseq_of(s->vec, s->i + 1, s->end, s->more) : vseq_after(s, true);
  }
  case T_INSTANCE: if (rt_iflags(c) & IF_SEQ) return rt_icall(c, IM_next, "clojure.lang.ISeq", 0); break;
  }
  return rt_seq(rt_rest(c));
}
V rt_second(V c) { return rt_first(rt_next(c)); }

static V tr_view(V x);

int64_t rt_count_c(V c) {
  switch (rt_type(c)) {
  case T_NIL: case T_EMPTY: return 0;
  case T_VECTOR: return ((Vector *)c)->count;
  case T_AMAP: case T_HMAP: return map_count(c);
  case T_INSTANCE:
    if (rt_is_record(c)) return map_count(rt_record_map(c));
    if (rt_imethod(c, IM_count)) return rt_to_i64(rt_icall(c, IM_count, "clojure.lang.Counted", 0));
    if (!rt_imethod(c, IM_seq)) bad_type("count", c);
    break;
  case T_SET: return map_count(((Set *)c)->map);
  case T_STRING: {
    Str *s = (Str *)c;
    if (s->ncp < 0) {
      int64_t n = 0;
      for (int64_t i = 0; i < s->len; i++) if ((s->data[i] & 0xC0) != 0x80) n++;
      s->ncp = n;
    }
    return s->ncp;
  }
  case T_VSEQ: if (((VSeq *)c)->more == NIL) return ((VSeq *)c)->end - ((VSeq *)c)->i; break;
  case T_RSEQ: return ((VSeq *)c)->i + 1;
  case T_ARRAY: return ((Array *)c)->n;
  case T_SBUF: return ((SBuf *)c)->ncp;
  case T_QUEUE: return ((Queue *)c)->count;
  case T_TRANSIENT: return ((Transient *)c)->kind == TR_VECTOR ? ((Transient *)c)->count : rt_count_c(tr_view(c));
  case T_PARR: return ((PArr *)c)->n;
  case T_CONS: if (((Cons *)c)->count > 0) return ((Cons *)c)->count; break;
  case T_LAZY: case T_FN: break;
  default: bad_type("count", c);
  }
  int64_t n = 0;
  V s = rt_seq(c);
  while (s) {
    if (rt_type(s) == T_CONS && ((Cons *)s)->count > 0) return n + ((Cons *)s)->count;
    if (rt_type(s) == T_VSEQ) {                     /* a chunk at a time */
      VSeq *v = (VSeq *)s;
      n += v->end - v->i;
      s = rt_seq(v->more);
      continue;
    }
    n++;
    s = rt_next(s);
  }
  return n;
}
V rt_count(V c) { return FIX(rt_count_c(c)); }

/* A live transient as a collection to read: over the same items, so valid
   until the transient changes. */
static V tr_view(V x) {
  Transient *t = (Transient *)x;
  if (t->kind == TR_DONE) rt_error("java.lang.IllegalAccessError", "Transient used after persistent! call");
  return t->kind == TR_VECTOR ? vec_new(t->count, t->buf, t->root, t->shift) : t->coll;
}

static V nth_impl(V c, V iv, V nf, bool has_nf) {
  int64_t i = rt_to_i64(iv);
  switch (rt_type(c)) {
  case T_NIL: return has_nf ? nf : NIL;
  case T_VECTOR: {
    Vector *v = (Vector *)c;
    if (i >= 0 && i < v->count) return rt_vec_nth(c, i);
    break;
  }
  case T_ARRAY: {
    Array *a = (Array *)c;
    if (i >= 0 && i < a->n) return a->items[i];
    break;
  }
  case T_PARR:
    if (i >= 0 && i < ((PArr *)c)->n) return rt_parr_get(c, i);
    break;
  case T_STRING: {
    if (i >= 0 && i < rt_count_c(c)) {
      Str *s = (Str *)c;
      if (s->ncp == s->len) return rt_char((unsigned char)s->data[i]);
      return rt_first(rt_subs3(c, FIX(i), FIX(i + 1)));
    }
    if (has_nf) return nf;
    /* as String.charAt */
    rt_error("java.lang.StringIndexOutOfBoundsException", "Index %lld out of bounds for length %lld",
             (long long)i, (long long)rt_count_c(c));
  }
  case T_TRANSIENT: {
    Transient *t = (Transient *)c;
    if (t->kind == TR_VECTOR && i >= 0 && i < t->count)
      return rt_vleaf(t->count, t->shift, t->root, t->buf, i)->items[i & 31];
    if (t->kind != TR_VECTOR) { tr_view(c); bad_type("nth", c); }
    break;
  }
  case T_AMAP: case T_HMAP: case T_SET: bad_type("nth", c);
  case T_INSTANCE:
    if (rt_imethod(c, IM_nth))
      return has_nf ? rt_icall(c, IM_nth, "clojure.lang.Indexed", 2, iv, nf)
                    : rt_icall(c, IM_nth, "clojure.lang.Indexed", 1, iv);
    if (!(rt_iflags(c) & IF_SEQUENTIAL)) bad_type("nth", c);
    /* fall through: by its seq */
  case T_VSEQ:                                        /* a chunk */
    if (rt_type(c) == T_VSEQ && i >= 0 && i < ((VSeq *)c)->end - ((VSeq *)c)->i)
      return rt_vec_nth(((VSeq *)c)->vec, ((VSeq *)c)->i + i);
    /* fall through */
  default: {
    if (i >= 0) {
      int64_t k = i;
      for (V s = rt_seq(c); s;) {
        if (rt_type(s) == T_VSEQ) {                   /* a chunk at a time */
          VSeq *v = (VSeq *)s;
          if (k < v->end - v->i) return rt_vec_nth(v->vec, v->i + k);
          k -= v->end - v->i;
          s = rt_seq(v->more);
          continue;
        }
        if (k == 0) return rt_first(s);
        k--;
        s = rt_next(s);
      }
    }
  }
  }
  if (has_nf) return nf;
  rt_error("java.lang.IndexOutOfBoundsException", "Index %lld out of bounds", (long long)i);
}
V rt_nth2(V c, V i) { return nth_impl(c, i, NIL, false); }
V rt_nth3(V c, V i, V nf) { return nth_impl(c, i, nf, true); }

V rt_empty_p(V c) {
  switch (rt_type(c)) {
  case T_VECTOR: case T_AMAP: case T_HMAP: case T_SET: case T_STRING: case T_TRANSIENT: return BOOL(rt_count_c(c) == 0);
  case T_INSTANCE:
    if (rt_is_record(c) || rt_imethod(c, IM_count)) return BOOL(rt_count_c(c) == 0);
    break;
  }
  return BOOL(rt_seq(c) == NIL);
}
V rt_not_empty(V c) { return TRUTHY(rt_empty_p(c)) ? NIL : c; }

/* ---------------------------------------------------------- queues */

static V queue_make(int64_t count, V front, V rear) {
  Queue *q = NEW(Queue, T_QUEUE);
  q->count = count; q->front = front; q->rear = rear;
  return (V)q;
}
V rt_queue_empty(void) {                       /* PersistentQueue/EMPTY: one object */
  static V empty;
  V q = __atomic_load_n(&empty, __ATOMIC_ACQUIRE);
  if (q) return q;
  q = queue_make(0, NIL, NIL);
  V none = NULL;
  if (!__atomic_compare_exchange_n(&empty, &none, q, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)) return none;
  rt_gc_add_root(&empty, sizeof empty);
  return q;
}

static V queue_conj(V c, V x) {
  Queue *q = (Queue *)c;
  if (q->front == NIL) return queue_make(q->count + 1, list_cons(x, EMPTY_V, 1), NIL);
  return queue_make(q->count + 1, q->front, vec_conj(q->rear ? q->rear : empty_vector(), x));
}

static V queue_pop(V c) {
  Queue *q = (Queue *)c;
  if (q->front == NIL) return c;
  V f = rt_next(q->front);
  if (f == NIL) return queue_make(q->count - 1, rt_seq(q->rear), NIL);
  return queue_make(q->count - 1, f, q->rear);
}

/* the front's elements, then the rear's */
static V queue_seq(V c) {
  Queue *q = (Queue *)c;
  if (q->count == 0) return NIL;
  if (q->rear == NIL) return q->front;
  int64_t n = rt_count_c(q->rear);
  V tail = EMPTY_V;
  for (int64_t i = n - 1; i >= 0; i--) tail = list_cons(rt_nth2(q->rear, FIX(i)), tail, n - i);
  V front = rt_vec(q->front);
  int64_t m = rt_count_c(front);
  for (int64_t i = m - 1; i >= 0; i--) tail = list_cons(rt_nth2(front, FIX(i)), tail, n + m - i);
  return tail;
}

V rt_conj1(V c) { return c == NIL ? rt_vec_from_array(0, NULL) : c; }
static V conj_plain(V c, V x) {
  switch (rt_type(c)) {
  case T_NIL: return list_cons(x, EMPTY_V, 1);
  case T_VECTOR: return vec_conj(c, x);
  case T_EMPTY: return list_cons(x, EMPTY_V, 1);
  case T_CONS: {
    int64_t n = ((Cons *)c)->count;
    return list_cons(x, c, n > 0 ? n + 1 : -1);
  }
  case T_LAZY: case T_VSEQ: case T_RSEQ: return list_cons(x, c, -1);
  case T_QUEUE: return queue_conj(c, x);
  case T_SET: return set_conj(c, x);
  case T_INSTANCE:
    if (rt_is_record(c)) return rt_record_with(c, rt_conj(rt_record_map(c), x));
    return rt_icall(c, IM_cons, "clojure.lang.IPersistentCollection", 1, x);
  case T_AMAP: case T_HMAP: {
    if (x == NIL) return c;
    if (rt_type(x) == T_VECTOR) {
      Vector *e = (Vector *)x;
      if (e->count != 2) rt_error("java.lang.IllegalArgumentException", "Vector arg to map conj must be a pair");
      return map_assoc(c, e->buf->items[0], e->buf->items[1]);
    }
    for (V s = rt_seq(x); s; s = rt_next(s)) {
      V e = rt_first(s);
      c = map_assoc(c, rt_key(e), rt_val(e));
    }
    return c;
  }
  }
  bad_type("conj", c);
}
V rt_conj(V c, V x) {
  /* a Cons or another seq starts a new one, without */
  if (rt_type(c) == T_CONS ? ((Cons *)c)->count < 0 : rt_type(c) == T_VSEQ || rt_type(c) == T_RSEQ) return conj_plain(c, x);
  return rt_keep_meta(c, conj_plain(c, x));
}
V rt_conj_n(int n, V *a) {
  if (n == 0) return rt_vec_from_array(0, NULL);
  V c = a[0];
  if (n == 1) return rt_conj1(c);
  for (int i = 1; i < n; i++) c = rt_conj(c, a[i]);
  return c;
}

V rt_vector_n(int n, V *a) { return rt_vec_from_array(n, a); }
V rt_vector_at(void *mem, int n, V *a) {
  memset(mem, 0, RT_VECTOR_AT_SIZE(n));
  Vector *v = mem;
  VBuf *b = (VBuf *)((char *)mem + RT_HDR16(Vector));
  b->h.tag = T_VBUF; b->cap = n; b->fill = n; b->edit = NIL;
  memcpy(b->items, a, sizeof(V) * (size_t)n);                /* n <= 32: all in the tail */
  v->h.tag = T_VECTOR; v->buf = b; v->count = n; v->root = NIL; v->shift = 5;
  return (V)v;
}
static void tr_push(Transient *t, V x);
V rt_vec(V c) {
  if (rt_type(c) == T_VECTOR) return rt_put_meta(c, NIL);
  V t = rt_transient(empty_vector());              /* its nodes change in place */
  for (RtCur q = rt_cur_of(c); rt_cur_more(&q); rt_cur_step(&q)) tr_push((Transient *)t, rt_cur_get(&q));
  return rt_persistent(t);
}

V rt_get3(V m, V k, V nf) {
  switch (rt_type(m)) {
  case T_AMAP: case T_HMAP: return map_get(m, k, nf);
  case T_INSTANCE:
    if (rt_is_record(m)) return map_get(rt_record_map(m), k, nf);
    if (rt_imethod(m, IM_valAt)) return rt_icall(m, IM_valAt, "clojure.lang.ILookup", 2, k, nf);
    if ((rt_iflags(m) & IF_SET) && TRUTHY(rt_icall(m, IM_contains, "clojure.lang.IPersistentSet", 1, k)))
      return rt_icall(m, IM_get, "clojure.lang.IPersistentSet", 1, k);
    return nf;
  case T_SET: {
    V mm = ((Set *)m)->map;
    if (mm->tag == T_AMAP) {
      int64_t i = amap_index((AMap *)mm, k);
      return i < 0 ? nf : ((AMap *)mm)->kvs[2 * i];
    }
    return map_get(mm, k, nf);
  }
  case T_VECTOR: {
    if (rt_type(k = rt_num_norm(k)) != T_LONG) return nf;
    int64_t i = rt_to_i64(k);
    Vector *v = (Vector *)m;
    return (i >= 0 && i < v->count) ? rt_vec_nth(m, i) : nf;
  }
  case T_TRANSIENT: return rt_get3(tr_view(m), k, nf);
  case T_STRING: {
    if (rt_type(k = rt_num_norm(k)) != T_LONG) return nf;
    int64_t i = rt_to_i64(k);
    return (i >= 0 && i < rt_count_c(m)) ? rt_nth2(m, k) : nf;
  }
  case T_ARRAY: {
    if (rt_type(k = rt_num_norm(k)) != T_LONG) return nf;
    int64_t i = rt_to_i64(k);
    return (i >= 0 && i < ((Array *)m)->n) ? ((Array *)m)->items[i] : nf;
  }
  case T_PARR: {
    if (rt_type(k = rt_num_norm(k)) != T_LONG) return nf;
    int64_t i = rt_to_i64(k);
    return (i >= 0 && i < ((PArr *)m)->n) ? rt_parr_get(m, i) : nf;
  }
  }
  return nf;
}
V rt_get2(V m, V k) { return rt_get3(m, k, NIL); }
/* Keywords are interned: in a small map, or a record's, one is found by its
   address or is not there. */
V rt_kw_get3(V m, V k, V nf) {
  V a = rt_is_record(m) ? rt_record_map(m) : m;
  if (IS_OBJ(a) && a->tag == T_AMAP) {
    AMap *am = (AMap *)a;
    for (int64_t i = 0; i < am->count; i++) if (am->kvs[2 * i] == k) return am->kvs[2 * i + 1];
    return nf;
  }
  return rt_get3(m, k, nf);
}
V rt_kw_get2(V m, V k) { return rt_kw_get3(m, k, NIL); }

static V assoc_plain(V m, V k, V v) {
  switch (rt_type(m)) {
  case T_NIL: return map_assoc(empty_map(), k, v);
  case T_AMAP: case T_HMAP: return map_assoc(m, k, v);
  case T_INSTANCE:
    if (rt_is_record(m)) return rt_record_with(m, map_assoc(rt_record_map(m), k, v));
    return rt_icall(m, IM_assoc, "clojure.lang.Associative", 2, k, v);
  case T_VECTOR:
    if (rt_type(k = rt_num_norm(k)) != T_LONG) rt_error("java.lang.IllegalArgumentException", "Key must be integer");
    return vec_assoc(m, rt_to_i64(k), v);
  }
  bad_type("assoc", m);
}
V rt_assoc(V m, V k, V v) {
  return rt_keep_meta(m, assoc_plain(m, k, v));
}
V rt_assoc_n(int n, V *a) {
  if (n < 3 || !(n & 1)) rt_error("java.lang.IllegalArgumentException", "assoc expects even number of arguments after map/vector");
  V m = a[0];
  for (int i = 1; i < n; i += 2) m = rt_assoc(m, a[i], a[i + 1]);
  return m;
}
static V dissoc_plain(V m, V k) {
  switch (rt_type(m)) {
  case T_NIL: return NIL;
  case T_AMAP: case T_HMAP: return map_dissoc(m, k);
  case T_INSTANCE:
    if (rt_is_record(m)) {
      /* without one of its fields, a record is a plain map */
      V nm = map_dissoc(rt_record_map(m), k);
      V basis = ((TypeObj *)((Instance *)m)->type)->basis;
      for (int64_t i = 0; i < rt_count_c(basis); i++)
        if (rt_equiv(rt_nth2(basis, FIX(i)), k)) return nm;
      return rt_record_with(m, nm);
    }
    return rt_icall(m, IM_without, "clojure.lang.IPersistentMap", 1, k);
  }
  bad_type("dissoc", m);
}
V rt_dissoc(V m, V k) {
  return rt_keep_meta(m, dissoc_plain(m, k));
}
V rt_dissoc_n(int n, V *a) {
  V m = a[0];
  for (int i = 1; i < n; i++) m = rt_dissoc(m, a[i]);
  return m;
}
static V disj_plain(V s, V k) {
  if (s == NIL) return NIL;
  if (rt_type(s) == T_INSTANCE) return rt_icall(s, IM_disjoin, "clojure.lang.IPersistentSet", 1, k);
  if (rt_type(s) != T_SET) bad_type("disj", s);
  V m = ((Set *)s)->map;
  V nm = map_dissoc(m, k);
  return nm == m ? s : set_make(nm);
}
V rt_disj(V s, V k) {
  return rt_keep_meta(s, disj_plain(s, k));
}
V rt_disj_n(int n, V *a) {
  V s = a[0];
  for (int i = 1; i < n; i++) s = rt_disj(s, a[i]);
  return s;
}
V rt_contains_p(V m, V k) {
  switch (rt_type(m)) {
  case T_NIL: return FALSE_V;
  case T_AMAP: case T_HMAP: return BOOL(map_has(m, k));
  case T_INSTANCE:
    if (rt_is_record(m)) return BOOL(map_has(rt_record_map(m), k));
    if (rt_imethod(m, IM_containsKey)) return BOOL(TRUTHY(rt_icall(m, IM_containsKey, "clojure.lang.Associative", 1, k)));
    if (rt_imethod(m, IM_contains)) return BOOL(TRUTHY(rt_icall(m, IM_contains, "clojure.lang.IPersistentSet", 1, k)));
    break;
  case T_TRANSIENT: return rt_contains_p(tr_view(m), k);
  case T_SET: return BOOL(map_has(((Set *)m)->map, k));
  case T_VECTOR: case T_STRING: case T_ARRAY: case T_PARR: {
    if (rt_type(k = rt_num_norm(k)) != T_LONG) return FALSE_V;
    int64_t i = rt_to_i64(k);
    return BOOL(i >= 0 && i < rt_count_c(m));
  }
  }
  rt_error("java.lang.IllegalArgumentException", "contains? not supported on type: %s",
           rt_type_name(m));
}
V rt_find(V m, V k) {
  if (rt_is_record(m)) m = rt_record_map(m);
  else if (rt_type(m) == T_INSTANCE) return rt_icall(m, IM_entryAt, "clojure.lang.Associative", 1, k);
  if (rt_type(m) == T_TRANSIENT) m = tr_view(m);
  int t = rt_type(m);
  if ((t == T_AMAP || t == T_HMAP) && map_has(m, k)) return rt_map_entry(k, map_get(m, k, NIL));
  if (t == T_VECTOR && TRUTHY(rt_contains_p(m, k))) return rt_map_entry(k, rt_nth2(m, k));
  return NIL;
}
V rt_keys(V m) {
  if (m == NIL) return NIL;
  if (rt_is_record(m)) m = rt_record_map(m);
  int t = rt_type(m);
  if (t == T_AMAP || t == T_HMAP) return map_seq_with(m, collect_key);
  V r = NIL, *tail = &r;
  for (V s = rt_seq(m); s; s = rt_next(s)) {
    V c = list_cons(rt_key(rt_first(s)), EMPTY_V, -1);
    *tail = c; tail = &((Cons *)c)->rest;
  }
  return r;
}
V rt_vals(V m) {
  if (m == NIL) return NIL;
  if (rt_is_record(m)) m = rt_record_map(m);
  int t = rt_type(m);
  if (t == T_AMAP || t == T_HMAP) return map_seq_with(m, collect_val);
  V r = NIL, *tail = &r;
  for (V s = rt_seq(m); s; s = rt_next(s)) {
    V c = list_cons(rt_val(rt_first(s)), EMPTY_V, -1);
    *tail = c; tail = &((Cons *)c)->rest;
  }
  return r;
}
V rt_key(V e) {
  if (rt_type(e) != T_VECTOR || ((Vector *)e)->count != 2) bad_type("key", e);
  return ((Vector *)e)->buf->items[0];
}
V rt_val(V e) {
  if (rt_type(e) != T_VECTOR || ((Vector *)e)->count != 2) bad_type("val", e);
  return ((Vector *)e)->buf->items[1];
}

V rt_peek(V c) {
  switch (rt_type(c)) {
  case T_NIL: return NIL;
  case T_VECTOR: { Vector *v = (Vector *)c; return v->count ? rt_vec_nth(c, v->count - 1) : NIL; }
  case T_EMPTY: return NIL;
  case T_CONS: return ((Cons *)c)->first;
  case T_QUEUE: return rt_first(((Queue *)c)->front);
  case T_INSTANCE: return rt_icall(c, IM_peek, "clojure.lang.IPersistentStack", 0);
  }
  bad_type("peek", c);
}
static V pop_plain(V c) {
  switch (rt_type(c)) {
  case T_NIL: return NIL;
  case T_VECTOR: return vec_pop(c);
  case T_EMPTY: rt_error("java.lang.IllegalStateException", "Can't pop empty list");
  case T_CONS: { V r = ((Cons *)c)->rest; return r ? r : EMPTY_V; }
  case T_QUEUE: return queue_pop(c);
  case T_INSTANCE: return rt_icall(c, IM_pop, "clojure.lang.IPersistentStack", 0);
  }
  bad_type("pop", c);
}
V rt_pop(V c) {
  return rt_type(c) == T_CONS ? pop_plain(c) : rt_keep_meta(c, pop_plain(c));
}
/* -------------------------------------------------------- transients
 *
 * They change in place and the operations return the same object (but see
 * tr_map_put), so a program that drops the results, against the advice,
 * gets what it gets on the JVM. */

static void cannot_cast(V x, const char *cls) __attribute__((noreturn));
static void cannot_cast(V x, const char *cls) {
  if (x == NIL) rt_error("java.lang.NullPointerException", "Cannot invoke \"%s\" because it is null", cls);
  rt_error("java.lang.ClassCastException", "class %s cannot be cast to class %s", rt_type_name(x), cls);
}

V rt_transient_p(V x) { return BOOL(rt_type(x) == T_TRANSIENT); }
/* clojure.lang.IEditableCollection: what transient takes */
V rt_editable_p(V c) {
  switch (rt_type(c)) {
  case T_VECTOR: return BOOL(c->aux != RT_MAP_ENTRY);
  case T_AMAP: case T_HMAP: case T_SET: return TRUE_V;
  }
  return FALSE_V;
}
V rt_transient(V c) {
  Transient *t;
  switch (rt_type(c)) {
  case T_VECTOR:
    if (c->aux == RT_MAP_ENTRY) break;
    t = NEW(Transient, T_TRANSIENT);
    t->kind = TR_VECTOR; t->buf = ((Vector *)c)->buf; t->count = ((Vector *)c)->count;
    t->root = ((Vector *)c)->root; t->shift = ((Vector *)c)->shift;
    return (V)t;
  case T_AMAP: case T_HMAP: case T_SET:
    t = NEW(Transient, T_TRANSIENT);
    t->kind = TR_COLL; t->coll = rt_put_meta(c, NIL);
    if (c->tag == T_AMAP) t->count = ((AMap *)c)->count > 8 ? ((AMap *)c)->count : 8;
    return (V)t;
  }
  cannot_cast(c, "clojure.lang.IEditableCollection");
}
static Transient *tr_open(V x, const char *cls) {
  if (rt_type(x) != T_TRANSIENT) cannot_cast(x, cls);
  Transient *t = (Transient *)x;
  if (t->kind == TR_DONE) rt_error("java.lang.IllegalAccessError", "Transient used after persistent! call");
  return t;
}
V rt_persistent(V x) {
  Transient *t = tr_open(x, "clojure.lang.ITransientCollection");
  V r = tr_view(x);
  t->kind = TR_DONE; t->coll = NIL; t->buf = NULL; t->root = NIL;
  return r;
}

/* the transient's tail made its own (edit), the same items */
static VBuf *tr_tail(Transient *t) {
  if (t->buf->edit == (V)t) return t->buf;
  int64_t tn = t->count - rt_vec_tailoff(t->count);
  VBuf *b = vbuf_new(32);
  b->edit = (V)t;
  memcpy(b->items, t->buf->items, sizeof(V) * (size_t)tn);
  b->fill = tn;
  return t->buf = b;
}
static void tr_push(Transient *t, V x) {
  int64_t n = t->count, tn = n - rt_vec_tailoff(n);
  VBuf *b = t->buf;
  if (tn < 32) {
    /* a tail shared with the vector it came from: claim the slot after the
       last item, as conj does, unless another version did. The slots
       claimed are ours alone, so (into v xs) does not copy v's tail. */
    int64_t f = tn;
    if (b->edit != (V)t && tn < b->cap && __atomic_load_n(&b->fill, __ATOMIC_RELAXED) == tn &&
        __atomic_compare_exchange_n(&b->fill, &f, tn + 1, false, __ATOMIC_ACQ_REL, __ATOMIC_RELAXED)) {
      b->items[tn] = x;
      t->count = n + 1;
      return;
    }
    b = tr_tail(t);
    b->items[tn] = x;
    b->fill = tn + 1;
    t->count = n + 1;
    return;
  }
  vec_push_tail((V)t, n, &t->root, &t->shift, b);   /* nodes that are the transient's change in place */
  VBuf *nb = vbuf_new(32);
  nb->edit = (V)t;
  nb->items[0] = x;
  nb->fill = 1;
  t->buf = nb;
  t->count = n + 1;
}

/* An entry put into a transient map. An array map that is full goes on as
   another transient, a hash map, and stays as it is itself: the one case
   where the result matters, on the JVM and here. */
static V tr_map_put(V x, V k, V v) {
  Transient *t = (Transient *)x;
  if (t->coll->tag != T_AMAP) {
    if (!t->owned) { t->coll = (V)hmap_copy((HMap *)t->coll); t->owned = true; }
    hmap_put_t(x, (HMap *)t->coll, k, v);
    return x;
  }
  AMap *a = (AMap *)t->coll;
  int64_t i = amap_index(a, k);
  if (i < 0 && a->count >= t->count) {
    Transient *h = NEW(Transient, T_TRANSIENT);
    V m = empty_hmap();
    for (int64_t j = 0; j < a->count; j++) m = map_assoc(m, a->kvs[2 * j], a->kvs[2 * j + 1]);
    h->kind = TR_COLL; h->coll = map_assoc(m, k, v); h->owned = true;
    return (V)h;
  }
  AMap *n = amap_new(a->count + (i < 0));
  memcpy(n->kvs, a->kvs, sizeof(V) * 2 * (size_t)a->count);
  if (i < 0) { i = a->count; n->kvs[2 * i] = k; }
  n->kvs[2 * i + 1] = v;
  t->coll = (V)n;
  return x;
}

V rt_conj_b1(V t) { return t; }
V rt_conj_b(V x, V v) {
  Transient *t = tr_open(x, "clojure.lang.ITransientCollection");
  if (t->kind == TR_VECTOR) tr_push(t, v);
  else if (rt_type(t->coll) == T_SET) {
    V m = ((Set *)t->coll)->map;
    if (m->tag != T_HMAP) t->coll = conj_plain(t->coll, v);
    else if (!map_has(m, v)) {
      if (!t->owned) { t->coll = set_make((V)hmap_copy((HMap *)m)); t->owned = true; }
      hmap_put_t(x, (HMap *)((Set *)t->coll)->map, v, v);
    }
  }
  else if (rt_type(v) == T_VECTOR) {
    Vector *e = (Vector *)v;
    if (e->count != 2) rt_error("java.lang.IllegalArgumentException", "Vector arg to map conj must be a pair");
    return tr_map_put(x, e->buf->items[0], e->buf->items[1]);
  } else
    for (V s = rt_seq(v); s; s = rt_next(s)) { V e = rt_first(s); x = tr_map_put(x, rt_key(e), rt_val(e)); }
  return x;
}
V rt_assoc_b(V x, V k, V v) {
  Transient *t = tr_open(x, "clojure.lang.ITransientAssociative");
  if (t->kind == TR_VECTOR) {
    if (rt_type(k = rt_num_norm(k)) != T_LONG) rt_error("java.lang.IllegalArgumentException", "Key must be integer");
    int64_t i = rt_to_i64(k);
    if (i == t->count) tr_push(t, v);
    else {
      if (i < 0 || i > t->count) rt_error("java.lang.IndexOutOfBoundsException", "Index %lld out of bounds for length %lld", (long long)i, (long long)t->count);
      int64_t toff = rt_vec_tailoff(t->count);
      if (i >= toff) tr_tail(t)->items[i - toff] = v;
      else t->root = do_assoc(x, t->shift, (VBuf *)t->root, i, v);
    }
  } else if (rt_type(t->coll) == T_SET) cannot_cast(x, "clojure.lang.ITransientAssociative");
  else return tr_map_put(x, k, v);
  return x;
}
V rt_assoc_b_n(int n, V *a) {
  if (n < 3) rt_error("clojure.lang.ArityException", "Wrong number of args (%d) passed to: clojure.core/assoc!", n);
  V t = a[0];
  /* as the JVM's: a last key without a value has nil */
  for (int i = 1; i < n; i += 2) t = rt_assoc_b(t, a[i], i + 1 < n ? a[i + 1] : NIL);
  return t;
}
V rt_dissoc_b(V x, V k) {
  Transient *t = tr_open(x, "clojure.lang.ITransientMap");
  if (t->kind == TR_VECTOR || rt_type(t->coll) == T_SET) cannot_cast(x, "clojure.lang.ITransientMap");
  if (t->coll->tag == T_AMAP) {                  /* the last entry takes its place, as the JVM's */
    AMap *a = (AMap *)t->coll;
    int64_t i = amap_index(a, k), last = a->count - 1;
    if (i < 0) return x;
    AMap *n = amap_new(last);
    memcpy(n->kvs, a->kvs, sizeof(V) * 2 * (size_t)last);
    if (i < last) { n->kvs[2 * i] = a->kvs[2 * last]; n->kvs[2 * i + 1] = a->kvs[2 * last + 1]; }
    t->coll = (V)n;
  } else t->coll = map_dissoc(t->coll, k);
  return x;
}
V rt_dissoc_b_n(int n, V *a) {
  V t = a[0];
  for (int i = 1; i < n; i++) rt_dissoc_b(t, a[i]);
  return t;
}
V rt_disj_b(V x, V k) {
  Transient *t = tr_open(x, "clojure.lang.ITransientSet");
  if (t->kind == TR_VECTOR || rt_type(t->coll) != T_SET) cannot_cast(x, "clojure.lang.ITransientSet");
  t->coll = disj_plain(t->coll, k);
  return x;
}
V rt_disj_b_n(int n, V *a) {
  V t = a[0];
  for (int i = 1; i < n; i++) rt_disj_b(t, a[i]);
  return t;
}
V rt_pop_b(V x) {
  Transient *t = tr_open(x, "clojure.lang.ITransientVector");
  if (t->kind != TR_VECTOR) cannot_cast(x, "clojure.lang.ITransientVector");
  int64_t n = t->count;
  if (!n) rt_error("java.lang.IllegalStateException", "Can't pop empty vector");
  int64_t tn = n - rt_vec_tailoff(n);
  if (n == 1 || tn > 1) {
    t->count = n - 1;
    if (t->buf->edit == x) { t->buf->items[tn - 1] = NIL; t->buf->fill = tn - 1; }
    return x;
  }
  t->buf = rt_vleaf(n, t->shift, t->root, t->buf, n - 2);
  t->root = pop_tail(x, n, t->shift, (VBuf *)t->root);
  trim_root(&t->root, &t->shift);
  t->count = n - 1;
  return x;
}

V rt_subvec3(V v, V s, V e) {
  if (rt_type(v) != T_VECTOR) bad_type("subvec", v);
  int64_t a = rt_to_i64(s), b = rt_to_i64(e), n = ((Vector *)v)->count;
  if (a < 0 || b > n || a > b) rt_error("java.lang.IndexOutOfBoundsException", "subvec %lld %lld out of bounds", (long long)a, (long long)b);
  Vector *x = (Vector *)v;
  if (a == 0 && b == n) return rt_put_meta(v, NIL);
  if (a == 0 && b > 32) {
    /* a prefix shares the trie (whose items past b it never reads) and takes
       the leaf of its last item as its tail */
    VBuf *tail = rt_vleaf(n, x->shift, x->root, x->buf, b - 1);
    return vec_new(b, tail, x->root, x->shift);
  }
  V *items = rt_alloc(sizeof(V) * (size_t)(b - a ? b - a : 1));
  for (int64_t i = a; i < b; i++) items[i - a] = rt_vec_nth(v, i);
  return rt_vec_from_array(b - a, items);
}
V rt_subvec2(V v, V s) { return rt_subvec3(v, s, rt_count(v)); }

static V empty_plain(V c) {
  switch (rt_type(c)) {
  case T_VECTOR: return empty_vector();
  case T_AMAP: return empty_map();
  case T_HMAP: return empty_hmap();
  case T_INSTANCE:
    if (rt_is_record(c))
      rt_error("java.lang.UnsupportedOperationException", "Can't create empty: %s", rt_instance_class(c));
    if (rt_imethod(c, IM_empty)) return rt_icall(c, IM_empty, "clojure.lang.IPersistentCollection", 0);
    break;
  case T_SET: return set_make(empty_hmap());
  case T_QUEUE: return rt_queue_empty();
  case T_EMPTY: case T_CONS: case T_LAZY: case T_VSEQ: case T_RSEQ: return EMPTY_V;
  }
  return NIL;
}
V rt_empty(V c) {
  return rt_keep_meta(c, empty_plain(c));
}
V rt_rseq(V c) {
  if (rt_type(c) == T_INSTANCE) return rt_icall(c, IM_rseq, "clojure.lang.Reversible", 0);
  if (rt_type(c) != T_VECTOR) bad_type("rseq", c);
  int64_t n = ((Vector *)c)->count;
  return n ? vseq_make(c, n - 1, T_RSEQ) : NIL;
}

/* -------------------------------------------------------------- arrays */

V rt_into_array(V c) {
  int64_t n = rt_count_c(c);
  Array *a = rt_alloc(sizeof(Array) + sizeof(V) * (size_t)n);
  a->h.tag = T_ARRAY; a->n = n;
  int64_t i = 0;
  if (rt_type(c) == T_VECTOR)
    for (int64_t at = 0; at < n; at += 32)
      memcpy(a->items + at, rt_vec_leaf(c, at), sizeof(V) * (size_t)(n - at < 32 ? n - at : 32));
  else for (RtCur q = rt_cur_of(c); rt_cur_more(&q) && i < n; rt_cur_step(&q)) a->items[i++] = rt_cur_get(&q);
  return (V)a;
}
V rt_object_array(V nv) {
  /* (object-array size-or-seq) */
  if (rt_type(nv) != T_LONG) return rt_into_array(nv);
  int64_t n = rt_to_i64(nv);
  Array *a = rt_alloc(sizeof(Array) + sizeof(V) * (size_t)n);
  a->h.tag = T_ARRAY; a->n = n;
  return (V)a;
}
static Array *as_array(V a) {
  if (a == NIL) rt_error("java.lang.NullPointerException", "Cannot load from null array");
  if (rt_type(a) != T_ARRAY) rt_error("java.lang.IllegalArgumentException", "Argument is not an array");
  return (Array *)a;
}
V rt_aget(V a, V i) {
  if (rt_type(a) == T_PARR) return rt_parr_get(a, rt_to_i64(i));
  Array *arr = as_array(a);
  int64_t k = rt_to_i64(i);
  if (k < 0 || k >= arr->n) rt_error("java.lang.ArrayIndexOutOfBoundsException", "Index %lld out of bounds for length %lld", (long long)k, (long long)arr->n);
  return arr->items[k];
}
V rt_aset(V a, V i, V v) {
  if (rt_type(a) == T_PARR) return rt_parr_set(a, rt_to_i64(i), v);
  Array *arr = as_array(a);
  int64_t k = rt_to_i64(i);
  if (k < 0 || k >= arr->n) rt_error("java.lang.ArrayIndexOutOfBoundsException", "Index %lld out of bounds for length %lld", (long long)k, (long long)arr->n);
  arr->items[k] = v;
  return v;
}
V rt_alength(V a) { return FIX(rt_type(a) == T_PARR ? ((PArr *)a)->n : as_array(a)->n); }

/* ---------------------------------------------------------------- sort */

#define sort_cmp (rt_self->sort_cmp)
static void merge_sort(V *a, V *tmp, int64_t n) {
  if (n < 2) return;
  if (n <= 12) {
    for (int64_t i = 1; i < n; i++) {
      V x = a[i];
      int64_t j = i - 1;
      while (j >= 0 && rt_fn_compare(sort_cmp, a[j], x) > 0) { a[j + 1] = a[j]; j--; }
      a[j + 1] = x;
    }
    return;
  }
  int64_t m = n / 2;
  merge_sort(a, tmp, m);
  merge_sort(a + m, tmp, n - m);
  int64_t i = 0, j = m, k = 0;
  while (i < m && j < n) tmp[k++] = rt_fn_compare(sort_cmp, a[j], a[i]) < 0 ? a[j++] : a[i++];
  while (i < m) tmp[k++] = a[i++];
  while (j < n) tmp[k++] = a[j++];
  memcpy(a, tmp, sizeof(V) * (size_t)n);
}
V rt_sort2(V cmp, V c) {
  Array *a = (Array *)rt_into_array(c);
  if (a->n == 0) return EMPTY_V;
  Array *t = (Array *)rt_object_array(FIX(a->n));
  V saved = sort_cmp;
  sort_cmp = cmp;
  merge_sort(a->items, t->items, a->n);
  sort_cmp = saved;
  return rt_keep_meta(c, rt_list_n((int)a->n, a->items));
}
V rt_sort1(V c) { return rt_sort2(NIL, c); }
V rt_shuffle(V c) {
  Array *a = (Array *)rt_into_array(c);
  for (int64_t i = a->n - 1; i > 0; i--) {
    int64_t j = (int64_t)(drand48() * (double)(i + 1));
    V t = a->items[i]; a->items[i] = a->items[j]; a->items[j] = t;
  }
  return rt_vec_from_array(a->n, a->items);
}

/* -------------------------------------------------------------- reduce */

V rt_reduced(V v) { Reduced *r = NEW(Reduced, T_REDUCED); r->val = v; return (V)r; }
V rt_reduced_p(V v) { return BOOL(rt_type(v) == T_REDUCED); }
V rt_unreduced(V v) { return rt_type(v) == T_REDUCED ? ((Reduced *)v)->val : v; }

V rt_reduce3(V f, V acc, V coll) {
  V args[2];
  if (rt_type(coll) == T_INSTANCE && rt_imethod(coll, IM_reduce))   /* IReduceInit */
    return rt_call(rt_imethod(coll, IM_reduce), 3, (V[]){coll, f, acc});
  if (rt_type(coll) == T_VECTOR) {
    int64_t n = ((Vector *)coll)->count;
    for (int64_t at = 0; at < n; at += 32) {            /* a leaf at a time */
      V *leaf = rt_vec_leaf(coll, at);
      for (int64_t j = 0; j < 32 && at + j < n; j++) {
        args[0] = acc; args[1] = leaf[j];
        acc = rt_call(f, 2, args);
        if (rt_type(acc) == T_REDUCED) return ((Reduced *)acc)->val;
      }
    }
    return acc;
  }
  V s = rt_seq(coll);
  coll = NIL;
  while (s) {
    if (rt_type(s) == T_VSEQ) {                       /* a chunk at a time */
      VSeq *c = (VSeq *)s;
      V *leaf = NULL;
      for (int64_t i = c->i; i < c->end; i++) {
        if (!leaf || !(i & 31)) leaf = rt_vec_leaf(c->vec, i);
        args[0] = acc; args[1] = leaf[i & 31];
        acc = rt_call(f, 2, args);
        if (rt_type(acc) == T_REDUCED) return ((Reduced *)acc)->val;
      }
      s = rt_seq(c->more);
      continue;
    }
    args[0] = acc; args[1] = rt_first(s);
    acc = rt_call(f, 2, args);
    if (rt_type(acc) == T_REDUCED) return ((Reduced *)acc)->val;
    s = rt_next(s);
  }
  return acc;
}

V rt_reduce2(V f, V coll) {
  V s = rt_seq(coll);
  coll = NIL;
  if (!s) return rt_call(f, 0, NULL);
  V init = rt_first(s);
  return rt_reduce3(f, init, rt_next(s));
}

V rt_reduce_kv(V f, V acc, V m) {
  if (m == NIL) return acc;
  if (rt_type(m) == T_INSTANCE && rt_imethod(m, IM_kvreduce))      /* IKVReduce */
    return rt_call(rt_imethod(m, IM_kvreduce), 3, (V[]){m, f, acc});
  if (rt_type(m) == T_VECTOR) {
    Vector *v = (Vector *)m;
    for (int64_t i = 0; i < v->count; i++) {
      V args[3] = {acc, FIX(i), rt_vec_nth(m, i)};
      acc = rt_call(f, 3, args);
      if (rt_type(acc) == T_REDUCED) return ((Reduced *)acc)->val;
    }
    return acc;
  }
  for (V s = rt_seq(m); s; s = rt_next(s)) {
    V e = rt_first(s);
    V args[3] = {acc, rt_key(e), rt_val(e)};
    acc = rt_call(f, 3, args);
    if (rt_type(acc) == T_REDUCED) return ((Reduced *)acc)->val;
  }
  return acc;
}

/* --------------------------------------------------------------- atoms */

V rt_atom(V v) { Atom *a = NEW(Atom, T_ATOM); a->val = v; return (V)a; }
V rt_volatile(V v) { Atom *a = NEW(Atom, T_VOLATILE); a->val = v; return (V)a; }
static Atom *as_atom(V a) {
  int t = rt_type(a);
  if (t != T_ATOM && t != T_VOLATILE) bad_type("atom operation", a);
  return (Atom *)a;
}
static inline V atom_get(Atom *a) { return __atomic_load_n(&a->val, __ATOMIC_ACQUIRE); }
static inline bool atom_cas(Atom *a, V old, V nv) {
  return __atomic_compare_exchange_n(&a->val, &old, nv, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);
}
V rt_agent_deref(V a);
static void validate(Atom *a, V v) {
  if (a->validator && !TRUTHY(rt_call(a->validator, 1, &v)))
    rt_error("java.lang.IllegalStateException", "Invalid reference state");
}
V rt_deref(V r) {
  switch (rt_type(r)) {
  case T_ATOM: case T_VOLATILE: case T_REF: return atom_get((Atom *)r);
  case T_DELAY: return rt_force(r);
  case T_FUTURE: return rt_deref_future(r);
  case T_INSTANCE: return rt_instance_deref(r);
  case T_AGENT: return rt_agent_deref(r);
  case T_REDUCED: return ((Reduced *)r)->val;
  case T_VAR: return rt_var_get(r);
  }
  bad_type("deref", r);
}
#define IATOM "clojure.lang.IAtom"
V rt_reset(V a, V v) {
  if (rt_type(a) == T_INSTANCE) return rt_icall(a, IM_reset, IATOM, 1, v);
  Atom *at = as_atom(a); validate(at, v);
  V old = __atomic_exchange_n(&at->val, v, __ATOMIC_SEQ_CST);
  if (at->watches) rt_notify_watches(a, old, v);
  return v; }
V rt_vreset(V a, V v) { as_atom(a)->val = v; return v; }
V rt_reset_vals(V a, V v) {
  if (rt_type(a) == T_INSTANCE) return rt_icall(a, IM_resetVals, "clojure.lang.IAtom2", 1, v);
  Atom *at = as_atom(a);
  validate(at, v);
  V old = __atomic_exchange_n(&at->val, v, __ATOMIC_SEQ_CST);
  if (at->watches) rt_notify_watches(a, old, v);
  return rt_map_entry(old, v);
}
/* (f old args...) */
static V swap_compute(int n, V *a, V old) {
  Atom *at = as_atom(a[0]);
  V *args = rt_alloc(sizeof(V) * (size_t)(n - 1));
  args[0] = old;
  for (int i = 2; i < n; i++) args[i - 1] = a[i];
  V nv = rt_call(a[1], n - 1, args);
  validate(at, nv);
  return nv;
}
/* swap! retries until no other thread changed the atom meanwhile, so f may
   run more than once (as in Clojure). */
/* (swap! x f args...) on an IAtom: x.swap(f, a, b, more) as on the JVM */
static V iatom_swap(int m, int n, V *a) {
  if (n <= 5) {
    V f = rt_imethod(a[0], m);
    if (!f) rt_icall(a[0], m, IATOM, 0);   /* throws */
    return rt_call(f, n, a);
  }
  V more = rt_list_from_array(n - 4, a + 4);
  return rt_icall(a[0], m, IATOM, 4, a[1], a[2], a[3], more);
}
V rt_swap_n(int n, V *a) {
  if (n < 2) rt_error("clojure.lang.ArityException", "Wrong number of args (%d) passed to: clojure.core/swap!", n);
  if (rt_type(a[0]) == T_INSTANCE) return iatom_swap(IM_swap, n, a);
  Atom *at = as_atom(a[0]);
  for (;;) {
    V old = atom_get(at);
    V nv = swap_compute(n, a, old);
    if (at->h.tag == T_VOLATILE) { at->val = nv; return nv; }
    if (atom_cas(at, old, nv)) { if (at->watches) rt_notify_watches(a[0], old, nv); return nv; }
  }
}
V rt_swap_vals_n(int n, V *a) {
  if (n < 2) rt_error("clojure.lang.ArityException", "Wrong number of args (%d) passed to: clojure.core/swap-vals!", n);
  if (rt_type(a[0]) == T_INSTANCE) return iatom_swap(IM_swapVals, n, a);
  Atom *at = as_atom(a[0]);
  for (;;) {
    V old = atom_get(at);
    V nv = swap_compute(n, a, old);
    if (atom_cas(at, old, nv)) { if (at->watches) rt_notify_watches(a[0], old, nv); return rt_map_entry(old, nv); }
  }
}
V rt_cas(V a, V old, V nv) {
  if (rt_type(a) == T_INSTANCE) return rt_icall(a, IM_compareAndSet, IATOM, 2, old, nv);
  Atom *at = as_atom(a);
  if (atom_get(at) != old) return FALSE_V;
  validate(at, nv);
  bool ok = atom_cas(at, old, nv);
  if (ok && at->watches) rt_notify_watches(a, old, nv);
  return BOOL(ok);
}
V rt_set_validator(V a, V f) { as_atom(a)->validator = f; return NIL; }

/* Watches of an atom or a ref: {key fn}, each called (f key ref old new)
   after a change, on the thread that made it */
static Atom *as_watchable(V r) {
  int t = rt_type(r);
  if (t != T_ATOM && t != T_REF) bad_type("add-watch", r);
  return (Atom *)r;
}
static void watches_update(Atom *a, V k, V f, bool add) {
  for (;;) {
    V old = __atomic_load_n(&a->watches, __ATOMIC_ACQUIRE);
    V m = old ? old : rt_hash_map_n(0, NULL);
    V nm = add ? rt_assoc(m, k, f) : rt_dissoc(m, k);
    if (__atomic_compare_exchange_n(&a->watches, &old, nm, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)) return;
  }
}
V rt_add_watch(V r, V k, V f) { watches_update(as_watchable(r), k, f, true); return r; }
V rt_remove_watch(V r, V k) { watches_update(as_watchable(r), k, NIL, false); return r; }
void rt_notify_watches(V r, V old, V nv) {
  V w = __atomic_load_n(&((Atom *)r)->watches, __ATOMIC_ACQUIRE);
  if (!w) return;
  for (V s = rt_seq(w); s != NIL; s = rt_next(s)) {
    V e = rt_first(s);
    V args[4] = {rt_key(e), r, old, nv};
    rt_call(rt_val(e), 4, args);
  }
}
