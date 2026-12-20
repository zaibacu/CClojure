/* C interop: converting between Clojure values and C types for wrappers of
   C functions (cclojure.c/defn, cclojure.c/expr), and the pointer and memory
   functions of cclojure.c. */
#include "cclj.h"
#include <errno.h>
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* An integer argument for a C parameter of a type with range [lo, hi]. */
int64_t rt_c_range(V v, int64_t lo, int64_t hi, const char *type) {
  v = rt_num_norm(v);
  if (rt_type(v) != T_LONG && rt_type(v) != T_CHAR) {
    if (rt_type(v) == T_DOUBLE || rt_type(v) == T_RATIO) return rt_c_range(rt_from_i64(rt_to_i64(v)), lo, hi, type);
    rt_error("java.lang.ClassCastException", "Cannot pass %s as C %s", v ? "a non-number" : "nil", type);
  }
  int64_t n = rt_to_i64(v);
  if (n < lo || n > hi)
    rt_error("java.lang.IllegalArgumentException", "Value out of range for C %s: %lld", type, (long long)n);
  return n;
}

V rt_c_from_u64(uint64_t n) {
  if (n > (uint64_t)INT64_MAX)
    rt_error("java.lang.ArithmeticException", "C unsigned value %llu does not fit in a long", (unsigned long long)n);
  return rt_from_i64((int64_t)n);
}

/* NUL-terminated bytes of a string argument (nil -> NULL). The string stays
   alive while the C function runs: the caller's argument refers to it. */
const char *rt_c_string(V v) {
  if (v == NIL) return NULL;
  if (rt_type(v) != T_STRING) rt_error("java.lang.ClassCastException", "Cannot pass a non-string as a C string");
  return rt_cstr(v);
}

V rt_c_from_string(const char *s) { return s ? rt_str_cstr(s) : NIL; }

void *rt_c_pointer(V v) {
  if (v == NIL) return NULL;
  if (rt_type(v) == T_POINTER) return ((Pointer *)v)->p;
  if (rt_type(v) == T_STRING) return (void *)rt_cstr(v);
  rt_error("java.lang.ClassCastException", "Cannot pass a value of type %s as a C pointer",
           rt_cstr(rt_str_n(1, (V[]){rt_type_of(v)})));
}

/* A function pointer argument: must not be NULL. */
void *rt_c_fn_pointer(V v) {
  void *p = rt_c_pointer(v);
  if (!p) rt_error("java.lang.NullPointerException", "Cannot call a NULL function pointer");
  return p;
}

V rt_c_from_pointer(void *p) {
  if (!p) return NIL;
  Pointer *x = NEW(Pointer, T_POINTER);
  x->p = p;
  return (V)x;
}

static void *non_null(V p, const char *what) {
  void *q = rt_c_pointer(p);
  if (!q) rt_error("java.lang.NullPointerException", "%s of a NULL pointer", what);
  return q;
}

/* Zeroed C memory (not garbage collected: release it with free). */
V rt_c_malloc(V n) {
  int64_t size = rt_c_range(n, 0, INT64_MAX, "size_t");
  void *p = calloc(1, size ? (size_t)size : 1);
  if (!p) rt_error("java.lang.OutOfMemoryError", "malloc of %lld bytes failed", (long long)size);
  return rt_c_from_pointer(p);
}

V rt_c_free(V p) { free(rt_c_pointer(p)); return NIL; }

V rt_c_string_at1(V p) { return rt_str_cstr(non_null(p, "string")); }
V rt_c_string_at2(V p, V len) {
  return rt_str_from(non_null(p, "string"), rt_c_range(len, 0, INT64_MAX, "size_t"));
}

V rt_c_null_p(V v) { return BOOL(v == NIL || (rt_type(v) == T_POINTER && !((Pointer *)v)->p)); }
V rt_c_pointer_p(V v) { return BOOL(rt_type(v) == T_POINTER); }
V rt_c_address(V p) { return rt_from_i64((int64_t)(intptr_t)rt_c_pointer(p)); }
V rt_c_offset(V p, V n) { return rt_c_from_pointer((char *)non_null(p, "offset") + rt_to_i64(n)); }
V rt_c_errno(void) { return rt_from_i64(errno); }

/* Memory access: type is a keyword naming a C type. */
enum { K_I8, K_U8, K_I16, K_U16, K_I32, K_U32, K_I64, K_U64, K_FLOAT, K_DOUBLE, K_PTR };

static int mem_type(V type) {
  static const struct { const char *name; int k; } names[] = {
    {"int8", K_I8}, {"char", K_I8}, {"byte", K_I8}, {"uint8", K_U8},
    {"int16", K_I16}, {"short", K_I16}, {"uint16", K_U16},
    {"int32", K_I32}, {"int", K_I32}, {"uint32", K_U32},
    {"int64", K_I64}, {"long", K_I64}, {"uint64", K_U64}, {"size_t", K_U64},
    {"float", K_FLOAT}, {"double", K_DOUBLE}, {"pointer", K_PTR}};
  if (rt_type(type) == T_KEYWORD) {
    const char *n = rt_cstr(((Named *)type)->name);
    for (size_t i = 0; i < sizeof names / sizeof names[0]; i++)
      if (!strcmp(n, names[i].name)) return names[i].k;
  }
  rt_error("java.lang.IllegalArgumentException", "Unknown C memory type: %s",
           rt_cstr(rt_str_n(1, (V[]){type})));
}

V rt_c_peek(V type, V p, V off) {
  int k = mem_type(type);
  char *a = (char *)non_null(p, "peek") + (off ? rt_to_i64(off) : 0);
  switch (k) {
  case K_I8: { int8_t x; memcpy(&x, a, sizeof x); return rt_from_i64(x); }
  case K_U8: { uint8_t x; memcpy(&x, a, sizeof x); return rt_from_i64(x); }
  case K_I16: { int16_t x; memcpy(&x, a, sizeof x); return rt_from_i64(x); }
  case K_U16: { uint16_t x; memcpy(&x, a, sizeof x); return rt_from_i64(x); }
  case K_I32: { int32_t x; memcpy(&x, a, sizeof x); return rt_from_i64(x); }
  case K_U32: { uint32_t x; memcpy(&x, a, sizeof x); return rt_from_i64(x); }
  case K_I64: { int64_t x; memcpy(&x, a, sizeof x); return rt_from_i64(x); }
  case K_U64: { uint64_t x; memcpy(&x, a, sizeof x); return rt_c_from_u64(x); }
  case K_FLOAT: { float x; memcpy(&x, a, sizeof x); return rt_from_double(x); }
  case K_DOUBLE: { double x; memcpy(&x, a, sizeof x); return rt_from_double(x); }
  default: { void *x; memcpy(&x, a, sizeof x); return rt_c_from_pointer(x); }
  }
}

V rt_c_poke(V type, V p, V off, V val) {
  int k = mem_type(type);
  char *a = (char *)non_null(p, "poke!") + rt_to_i64(off);
  switch (k) {
#define STORE(T, lo, hi, name) { T x = (T)rt_c_range(val, lo, hi, name); memcpy(a, &x, sizeof x); break; }
  case K_I8: STORE(int8_t, INT8_MIN, INT8_MAX, "int8_t")
  case K_U8: STORE(uint8_t, 0, UINT8_MAX, "uint8_t")
  case K_I16: STORE(int16_t, INT16_MIN, INT16_MAX, "int16_t")
  case K_U16: STORE(uint16_t, 0, UINT16_MAX, "uint16_t")
  case K_I32: STORE(int32_t, INT32_MIN, INT32_MAX, "int32_t")
  case K_U32: STORE(uint32_t, 0, UINT32_MAX, "uint32_t")
  case K_I64: STORE(int64_t, INT64_MIN, INT64_MAX, "int64_t")
  case K_U64: STORE(uint64_t, 0, INT64_MAX, "uint64_t")
#undef STORE
  case K_FLOAT: { float x = (float)rt_to_double(val); memcpy(a, &x, sizeof x); break; }
  case K_DOUBLE: { double x = rt_to_double(val); memcpy(a, &x, sizeof x); break; }
  default: { void *x = rt_c_pointer(val); memcpy(a, &x, sizeof x); break; }
  }
  return NIL;
}

/* ------------------------------------------------------------ callbacks */

/* Callback slots are taken and freed under cb_lock; no allocation or
   exception happens while it is held. */
static pthread_mutex_t cb_lock = PTHREAD_MUTEX_INITIALIZER;
static CallbackTable *tables;

V rt_c_callback(CallbackTable *t, V f) {
  if (f == NIL) rt_error("java.lang.NullPointerException", "Cannot make a %s callback of nil", t->name);
  pthread_mutex_lock(&cb_lock);
  if (!t->registered) {
    rt_gc_add_root(t->fns, sizeof(V) * (size_t)t->nslots);
    t->next = tables;
    tables = t;
    t->registered = true;
  }
  for (int i = 0; i < t->nslots; i++)
    if (t->fns[i] == NIL) {
      t->fns[i] = f;
      pthread_mutex_unlock(&cb_lock);
      return rt_c_from_pointer(t->trampolines[i]);
    }
  pthread_mutex_unlock(&cb_lock);
  rt_error("java.lang.IllegalStateException",
           "All %d %s callbacks are in use: release them with cclojure.c/release, "
           "or declare the type with ^{:slots n}", t->nslots, t->name);
}

bool rt_handle_release(void *h);

/* Releases a callback, or a handle (cclojure.c/handle). */
V rt_c_release(V p) {
  void *q = rt_c_pointer(p);
  if (((uintptr_t)q & 7) == 4 && rt_handle_release(q)) return NIL;
  pthread_mutex_lock(&cb_lock);
  for (CallbackTable *t = tables; t; t = t->next)
    for (int i = 0; i < t->nslots; i++)
      if (t->trampolines[i] == q) {
        bool twice = t->fns[i] == NIL;
        t->fns[i] = NIL;
        pthread_mutex_unlock(&cb_lock);
        if (twice) rt_error("java.lang.IllegalStateException", "%s callback released twice", t->name);
        return NIL;
      }
  pthread_mutex_unlock(&cb_lock);
  if (((uintptr_t)q & 7) == 4)
    rt_error("java.lang.IllegalStateException", "Handle released twice (or not made by cclojure.c/handle)");
  rt_error("java.lang.IllegalArgumentException",
           "Not a callback or a handle (cclojure.c/callback or cclojure.c/handle did not make it)");
}

void rt_c_rethrow(void) {
  V e = rt_c_pending;
  rt_c_pending = NIL;
  rt_throw(e);
}

struct foreign_call { CallbackTable *t; int slot; void (*call)(V, void *); void *frame; };

static void run_foreign(void *p) {
  struct foreign_call *c = p;
  V f = c->t->fns[c->slot];
  if (f == NIL) rt_error("java.lang.IllegalStateException", "%s callback called after release", c->t->name);
  c->call(f, c->frame);
}

/* Runs a callback from its trampoline.
   - On a thread running Clojure code that called into C (it is in a
     blocking region): runs it there. An exception is kept in rt_c_pending
     and the trampoline returns 0; it is rethrown once the C call returns.
   - On any other thread (one C created, or one waiting between library
     calls): the thread enters like a library call; an exception is
     printed. */
void rt_c_invoke(CallbackTable *t, int slot, void (*call)(V f, void *frame), void *frame) {
  rt_thread *self = rt_self;
  int state = self ? __atomic_load_n(&self->state, __ATOMIC_SEQ_CST) : RT_IDLE;
  if (self && state != RT_IDLE && state != RT_IDLE_GC) {
    bool blocked = state != RT_RUNNING;
    if (blocked) rt_blocking_leave();
    V f = t->fns[slot];
    rt_handler h;
    rt_push_handler(&h);
    if (_setjmp(h.jb) == 0) {
      if (f == NIL) rt_error("java.lang.IllegalStateException", "%s callback called after release", t->name);
      call(f, frame);
      rt_pop_handler(&h);
    } else {
      if (rt_c_pending == NIL) rt_c_pending = rt_exc;   /* the first one wins */
      rt_exc = NIL;
    }
    if (blocked) rt_blocking_enter();
    return;
  }
  struct foreign_call c = {t, slot, call, frame};
  if (!rt_lib_call(run_foreign, &c, NULL)) {
    fflush(stdout);
    fprintf(stderr, "Exception in %s callback: %s\n", t->name, rt_lib_error());
    fflush(stderr);
  }
}

/* ------------------------------------------------------------------ */
/* Handles: Clojure values given to C as opaque pointers               */
/* ------------------------------------------------------------------ */
/* A handle is a slot of a table that the collector scans, so the value
   stays alive until the handle is released, wherever C keeps it. The table
   grows by chunks that never move or go away; a slot's generation changes
   when it is released, so a stale handle is detected and not taken for the
   value that reuses the slot. A handle is (generation << 32) | (slot << 3)
   | 4: never NULL, nor an aligned address. */
#define HCHUNK 256
#define HMAX_CHUNKS 65536
typedef struct {
  V vals[HCHUNK];              /* the collector's root; NIL when free */
  uint32_t gen[HCHUNK];
  uint32_t next[HCHUNK];       /* free list */
} HandleChunk;
static HandleChunk *hchunks[HMAX_CHUNKS];
static uint32_t hslots, hfree = UINT32_MAX;
static pthread_mutex_t hlock = PTHREAD_MUTEX_INITIALIZER;

void *rt_handle_new(V v) {
  if (v == NIL) return NULL;
  pthread_mutex_lock(&hlock);
  uint32_t i = hfree;
  if (i != UINT32_MAX) {
    hfree = hchunks[i / HCHUNK]->next[i % HCHUNK];
  } else {
    if (hslots == (uint32_t)HMAX_CHUNKS * HCHUNK) {
      pthread_mutex_unlock(&hlock);
      rt_error("java.lang.IllegalStateException", "Too many handles: release them with cclojure.c/release");
    }
    i = hslots++;
    if (i % HCHUNK == 0) {
      HandleChunk *c = calloc(1, sizeof *c);
      if (!c) { pthread_mutex_unlock(&hlock); rt_error("java.lang.OutOfMemoryError", "handle table"); }
      for (int k = 0; k < HCHUNK; k++) c->gen[k] = 1;
      rt_gc_add_root(c->vals, sizeof c->vals);
      hchunks[i / HCHUNK] = c;
    }
  }
  HandleChunk *c = hchunks[i / HCHUNK];
  c->vals[i % HCHUNK] = v;
  uintptr_t h = ((uintptr_t)c->gen[i % HCHUNK] << 32) | ((uintptr_t)i << 3) | 4;
  pthread_mutex_unlock(&hlock);
  return (void *)h;
}

/* The slot of live handle h, or -1. Called with hlock held. */
static int64_t handle_slot(void *h) {
  uintptr_t x = (uintptr_t)h;
  if ((x & 7) != 4) return -1;
  uint32_t i = (uint32_t)(x & 0xffffffffu) >> 3;
  if (i >= hslots) return -1;
  HandleChunk *c = hchunks[i / HCHUNK];
  if (c->gen[i % HCHUNK] != (uint32_t)(x >> 32) || c->vals[i % HCHUNK] == NIL) return -1;
  return i;
}

V rt_handle_get(void *h) {
  if (!h) return NIL;
  pthread_mutex_lock(&hlock);
  int64_t i = handle_slot(h);
  V v = i < 0 ? NIL : hchunks[i / HCHUNK]->vals[i % HCHUNK];
  pthread_mutex_unlock(&hlock);
  if (i < 0) rt_error("java.lang.IllegalStateException", "Not a live handle (released, or not made by cclojure.c/handle)");
  return v;
}

/* Releases h; false if it is not a live handle. Needs no attached thread:
   a host may call it from anywhere. */
bool rt_handle_release(void *h) {
  if (!h) return true;
  pthread_mutex_lock(&hlock);
  int64_t i = handle_slot(h);
  if (i >= 0) {
    HandleChunk *c = hchunks[i / HCHUNK];
    c->vals[i % HCHUNK] = NIL;
    c->gen[i % HCHUNK] = c->gen[i % HCHUNK] == UINT32_MAX ? 1 : c->gen[i % HCHUNK] + 1;
    c->next[i % HCHUNK] = hfree;
    hfree = (uint32_t)i;
  }
  pthread_mutex_unlock(&hlock);
  return i >= 0;
}

V rt_c_handle(V v) {
  if (v == NIL) rt_error("java.lang.NullPointerException", "Cannot make a handle of nil");
  return rt_c_from_pointer(rt_handle_new(v));
}
V rt_c_handle_value(V p) { return rt_handle_get(rt_c_pointer(p)); }
V rt_c_handle_p(V p) {
  if (rt_type(p) != T_POINTER) return BOOL(false);
  pthread_mutex_lock(&hlock);
  bool live = handle_slot(((Pointer *)p)->p) >= 0;
  pthread_mutex_unlock(&hlock);
  return BOOL(live);
}
