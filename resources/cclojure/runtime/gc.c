/* gc.c - conservative, non-moving, stop-the-world mark & sweep collector,
 * and the registry of threads running Clojure code (mutators).
 *
 * Small objects live in 64 KiB pages split into fixed size classes; each page
 * starts with its own header so allocation needs no lookup. A thread
 * allocates from pages it owns, without locking; claiming a page takes the
 * heap lock. Large objects get their own aligned block.
 *
 * To collect, a thread stops all others: each must reach a safepoint (it
 * polls rt_gc_requested at function entry, loop back edges and allocation)
 * or be in a blocking region (a C call, a wait). Stopped threads have saved
 * their registers and stack top. Roots are every thread's stack, registers
 * and rt_thread struct, plus registered ranges (globals and constants of
 * the generated program, runtime statics). Every word of a reachable object
 * is treated as a potential pointer, and interior pointers keep an object
 * alive. */
#define RT_SELF_FRESH          /* attaches or detaches threads: rt_self read anew each time */
#include "cclj.h"
#include <pthread.h>
#include <sched.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#ifdef __APPLE__
#include <sys/sysctl.h>
#endif

#define PAGE_SHIFT 16
#define PAGE_SIZE ((size_t)1 << PAGE_SHIFT)
#define MAX_OBJS 4096
#define BITWORDS (MAX_OBJS / 64)

#define size_classes rt_class_sizes          /* cclj.h */
#define NCLASSES ((int)(sizeof(size_classes) / sizeof(size_classes[0])))
#define MAX_SMALL RT_MAX_SMALL
/* a run: up to this many bytes of free slots, zeroed when claimed */
#define RUN_BYTES 2048

typedef struct Page {
  char *objs;            /* first object */
  uint32_t objsize;      /* size class (small) or byte size (large) */
  uint32_t nobjs;
  int large;
  size_t total;          /* bytes of the block */
  struct Page *next;     /* all pages / all large objects */
  rt_thread *owner;      /* the thread allocating from it (small pages) */
  /* for each 64 objects: allocated, marked, and holding no pointers
     (marked, never scanned); together, as marking reads all three */
  struct { uint64_t alloc, mark, leaf; } bits[BITWORDS];
} Page;

#define HDR_SIZE ((sizeof(Page) + 15) & ~(size_t)15)

static Page *small_pages[NCLASSES];   /* list head, in allocation order */
static Page *small_tail[NCLASSES];
static Page *scan_cur[NCLASSES];      /* next page to look at for free slots */
static Page *large_list;
static uint8_t class_of_16[MAX_SMALL / 16 + 1];

/* page table: page index -> Page*, a two-level radix table over 48-bit
   addresses (the top level by the index's high 16 bits, each second level
   by its low 16 bits), so a lookup is two loads */
#define PT_BITS 16
static Page **pt_top[1 << PT_BITS];

static uintptr_t heap_lo = UINTPTR_MAX, heap_hi = 0;
static size_t bytes_since_gc, heap_live, gc_threshold = 32u << 20;
/* the allocation budget between collections adapts (gc_adapt): it grows
   while collecting takes more than 5% of the time and shrinks back when it
   takes under 1%, between gc_floor (or twice what is live) and gc_cap */
static size_t gc_floor = 32u << 20, gc_cap = 512u << 20;
static bool gc_fixed;                                /* CCLJ_GC_THRESHOLD_MB given */
static long gc_stress;   /* CCLJ_GC_STRESS=n: collect every n allocations (per thread) */
static size_t total_heap;
static int gc_disabled = 1;

/* threads */
#if defined(__APPLE__) && defined(__aarch64__) && !defined(CCLJ_NO_TSD)
/* used: read only from inline assembly (cclj.h), which LTO does not see, so
   it would otherwise drop it or make it local to this file */
__attribute__((used)) unsigned long rt_self_key;
void rt_self_set(rt_thread *t) { pthread_setspecific((pthread_key_t)rt_self_key, t); }
/* made before anything runs: no thread is attached until it is set. The
   inline read must see what pthread_setspecific stores. */
__attribute__((constructor)) static void rt_self_init(void) {
  pthread_key_t k;
  if (pthread_key_create(&k, NULL)) { fprintf(stderr, "cclojure: no pthread key\n"); abort(); }
  rt_self_key = (unsigned long)k;
  static char probe;
  pthread_setspecific(k, &probe);
  bool same = (void *)rt_self_get() == (void *)&probe;
  pthread_setspecific(k, NULL);
  if (!same || rt_self_get() != NULL) {
    fprintf(stderr, "cclojure: this system's thread-specific data is not as expected; "
                    "build with -DCCLJ_NO_TSD\n");
    abort();
  }
}
#else
__thread rt_thread *rt_self;
#endif
volatile int rt_gc_requested;
static pthread_mutex_t world = PTHREAD_MUTEX_INITIALIZER;     /* thread list, collections */
static pthread_cond_t world_cv = PTHREAD_COND_INITIALIZER;
static pthread_mutex_t heap_lock = PTHREAD_MUTEX_INITIALIZER; /* pages, large objects, roots */
static rt_thread *threads;
static int next_thread_id;

typedef struct { void *start; size_t n; } Root;
static Root *roots;
static size_t nroots, roots_cap;


static void oom(void);
static void pt_insert(uintptr_t key, Page *p) {
  if (key >> (2 * PT_BITS)) { fprintf(stderr, "cclj: heap address beyond 48 bits\n"); abort(); }
  Page ***top = &pt_top[key >> PT_BITS];
  if (!*top && !(*top = calloc((size_t)1 << PT_BITS, sizeof(Page *)))) oom();
  (*top)[key & ((1u << PT_BITS) - 1)] = p;
}
static inline Page *pt_lookup(uintptr_t key) {
  if (key >> (2 * PT_BITS)) return NULL;
  Page **second = pt_top[key >> PT_BITS];
  return second ? second[key & ((1u << PT_BITS) - 1)] : NULL;
}
static void pt_remove(uintptr_t key) {
  Page **second = pt_top[key >> PT_BITS];
  if (second) second[key & ((1u << PT_BITS) - 1)] = NULL;
}
#define PKEY(addr) (((uintptr_t)(addr)) >> PAGE_SHIFT)

static void register_block(Page *p, char *base, size_t total) {
  for (uintptr_t a = (uintptr_t)base; a < (uintptr_t)base + total; a += PAGE_SIZE) pt_insert(PKEY(a), p);
  if ((uintptr_t)base < heap_lo) heap_lo = (uintptr_t)base;
  if ((uintptr_t)base + total > heap_hi) heap_hi = (uintptr_t)base + total;
  total_heap += total;
}

static void oom(void) { fprintf(stderr, "cclj: out of memory\n"); exit(70); }

static Page *new_small_page(int cls) {
  char *base;
  if (posix_memalign((void **)&base, PAGE_SIZE, PAGE_SIZE)) oom();
  Page *p = (Page *)base;
  memset(p, 0, sizeof(Page));
  p->objs = base + HDR_SIZE;
  p->objsize = size_classes[cls];
  p->nobjs = (uint32_t)((PAGE_SIZE - HDR_SIZE) / p->objsize);
  if (p->nobjs > MAX_OBJS) p->nobjs = MAX_OBJS;
  p->total = PAGE_SIZE;
  if (small_tail[cls]) small_tail[cls]->next = p; else small_pages[cls] = p;
  small_tail[cls] = p;
  register_block(p, base, PAGE_SIZE);
  return p;
}

/* index of the first free slot at or after i, or nobjs */
static inline uint32_t find_free(Page *p, uint32_t i) {
  while (i < p->nobjs) {
    uint64_t w = ~p->bits[i >> 6].alloc >> (i & 63);
    if (w) { i += (uint32_t)__builtin_ctzll(w); return i < p->nobjs ? i : p->nobjs; }
    i = (i | 63) + 1;
  }
  return p->nobjs;
}

static void init_classes(void) {
  int c = 0;
  for (size_t s = 0; s <= MAX_SMALL / 16; s++) {
    while (size_classes[c] < s * 16) c++;
    class_of_16[s] = (uint8_t)c;
  }
}

static pthread_once_t gc_once = PTHREAD_ONCE_INIT;
static void gc_init_once(void) {
  init_classes();
  const char *e = getenv("CCLJ_GC_THRESHOLD_MB");
  if (e) { gc_threshold = gc_floor = (size_t)atol(e) << 20; gc_fixed = true; }
  const char *cap = getenv("CCLJ_GC_MAX_BUDGET_MB");
  if (cap) gc_cap = (size_t)atol(cap) << 20;
  gc_disabled = getenv("CCLJ_NO_GC") != NULL;
  const char *st = getenv("CCLJ_GC_STRESS");
  if (st) gc_stress = atol(st) > 0 ? atol(st) : 1;
}

void rt_gc_init(void *sb) {
  (void)sb;
  pthread_once(&gc_once, gc_init_once);
}

/* ------------------------------------------------------------- threads */

static rt_thread *new_thread_struct(void) {
  pthread_once(&gc_once, gc_init_once);
  rt_thread *t = calloc(1, sizeof(rt_thread));
  if (!t) oom();
  t->allocs_until_gc = gc_stress;
  t->rand_state[0] = (unsigned short)(time(NULL) ^ (uintptr_t)t);
  t->rand_state[1] = (unsigned short)((uintptr_t)t >> 16);
  t->rand_state[2] = (unsigned short)clock();
  return t;
}

/* with the world lock held */
static void link_thread(rt_thread *t) {
  t->id = next_thread_id++;
  t->next = threads;
  if (threads) threads->prev = t;
  threads = t;
}

static void unlink_thread(rt_thread *t) {
  if (t->prev) t->prev->next = t->next; else threads = t->next;
  if (t->next) t->next->prev = t->prev;
}

rt_thread *rt_thread_attach(void *stack_bottom) {
  rt_thread *t = new_thread_struct();
  t->stack_bottom = stack_bottom;
  t->state = RT_RUNNING;
  pthread_mutex_lock(&world);
  while (rt_gc_requested) pthread_cond_wait(&world_cv, &world);   /* not mid-collection */
  link_thread(t);
  pthread_mutex_unlock(&world);
  rt_self_set(t);
  return t;
}

/* A thread about to be created: registered (its struct, holding `start`,
   is scanned) but idle until it begins. */
rt_thread *rt_thread_prepare(V start) {
  rt_thread *t = new_thread_struct();
  t->start = start;
  t->state = RT_IDLE;
  pthread_mutex_lock(&world);
  link_thread(t);
  pthread_mutex_unlock(&world);
  return t;
}

/* A prepared thread whose creation failed. */
void rt_thread_discard(rt_thread *t) {
  pthread_mutex_lock(&world);
  unlink_thread(t);
  pthread_cond_broadcast(&world_cv);
  pthread_mutex_unlock(&world);
  free(t);
}

void rt_thread_resume(void *stack_bottom) {
  rt_thread *t = rt_self;
  t->stack_bottom = stack_bottom;
  for (;;) {
    int idle = RT_IDLE;
    if (__atomic_compare_exchange_n(&t->state, &idle, RT_RUNNING, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)) return;
    pthread_mutex_lock(&world);                 /* a collection has claimed us: wait */
    while (__atomic_load_n(&t->state, __ATOMIC_SEQ_CST) == RT_IDLE_GC) pthread_cond_wait(&world_cv, &world);
    pthread_mutex_unlock(&world);
  }
}

void rt_thread_begin(rt_thread *t, void *stack_bottom) {
  rt_self_set(t);
  rt_thread_resume(stack_bottom);
}

/* Attached, but not running Clojure code: holds no values on its stack. */
void rt_thread_idle(void) {
  __atomic_store_n(&rt_self->state, RT_IDLE, __ATOMIC_SEQ_CST);
}

int rt_thread_objects(V *out, int max) {
  int n = 0;
  rt_blocking_enter();                  /* a collection may hold the lock */
  pthread_mutex_lock(&world);
  for (rt_thread *t = threads; t && n < max; t = t->next)
    if (t->jthread) out[n++] = t->jthread;
  pthread_mutex_unlock(&world);
  rt_blocking_leave();
  return n;
}

void rt_thread_detach(void) {
  rt_thread *t = rt_self;
  if (!t) return;
  pthread_mutex_lock(&world);
  unlink_thread(t);
  pthread_cond_broadcast(&world_cv);          /* a collector may be waiting for us */
  pthread_mutex_unlock(&world);
  for (int i = 0; i < RT_MAX_OUT; i++) free(t->out_stack[i].data);
  free(t->realizing);
  if (t->altstack) {                          /* off it before it is freed */
    stack_t ss = {0};
    ss.ss_flags = SS_DISABLE;
    sigaltstack(&ss, NULL);
    free(t->altstack);
  }
  free(t);
  rt_self_set(NULL);
}

void __attribute__((noinline)) rt_blocking_enter(void) {
  rt_thread *t = rt_self;
  volatile char here = 0;
  _setjmp(t->regs);                           /* callee-saved registers */
  t->stack_top = (char *)&here;
  __atomic_store_n(&t->state, RT_BLOCKED, __ATOMIC_SEQ_CST);
}

void rt_blocking_leave(void) {
  rt_thread *t = rt_self;
  for (;;) {
    int blocked = RT_BLOCKED;
    if (__atomic_compare_exchange_n(&t->state, &blocked, RT_RUNNING, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)) return;
    pthread_mutex_lock(&world);                 /* stopped for a collection: wait */
    while (__atomic_load_n(&t->state, __ATOMIC_SEQ_CST) == RT_BLOCKED_GC) pthread_cond_wait(&world_cv, &world);
    pthread_mutex_unlock(&world);
  }
}

void __attribute__((noinline)) rt_safepoint(void) {
  rt_thread *t = rt_self;
  if (!t) return;
  volatile char here = 0;
  _setjmp(t->regs);
  t->stack_top = (char *)&here;
  pthread_mutex_lock(&world);
  if (rt_gc_requested) {
    __atomic_store_n(&t->state, RT_PARKED, __ATOMIC_SEQ_CST);
    pthread_cond_broadcast(&world_cv);
    while (rt_gc_requested) pthread_cond_wait(&world_cv, &world);
    __atomic_store_n(&t->state, RT_RUNNING, __ATOMIC_SEQ_CST);
  }
  pthread_mutex_unlock(&world);
}

void rt_gc_add_root(void *start, size_t n) {
  pthread_mutex_lock(&heap_lock);
  if (nroots == roots_cap) {
    roots_cap = roots_cap ? roots_cap * 2 : 64;
    roots = realloc(roots, roots_cap * sizeof(Root));
    if (!roots) oom();
  }
  roots[nroots].start = start;
  roots[nroots].n = n;
  nroots++;
  pthread_mutex_unlock(&heap_lock);
}

/* A page of size class cls with free slots, now owned by this thread. */
static Page *claim_page(int cls) {
  pthread_mutex_lock(&heap_lock);
  Page *p = scan_cur[cls];
  while (p && (p->owner || find_free(p, 0) >= p->nobjs)) p = p->next;
  if (p) {
    scan_cur[cls] = p->next;
  } else {
    p = new_small_page(cls);
    scan_cur[cls] = NULL;
  }
  p->owner = rt_self;
  size_t used = 0;
  for (int w = 0; w < BITWORDS; w++) used += (size_t)__builtin_popcountll(p->bits[w].alloc);
  bytes_since_gc += (p->nobjs - used) * p->objsize;
  pthread_mutex_unlock(&heap_lock);
  return p;
}

/* (heap-stats* k): 0 live bytes after the last collection, 1 the heap's
 * size, 2 the number of threads attached to the runtime */
V rt_heap_stats(V k) {
  pthread_mutex_lock(&heap_lock);
  int64_t r = 0;
  switch (FIXVAL(k)) {
  case 0: r = (int64_t)(heap_live + bytes_since_gc); break;
  case 1: r = (int64_t)total_heap; break;
  default: for (rt_thread *t = threads; t; t = t->next) r++; break;
  }
  pthread_mutex_unlock(&heap_lock);
  return FIX(r);
}

void *rt_alloc_perm(size_t n) {
  void *p = calloc(1, n ? n : 1);
  if (!p) oom();
  return p;
}

static void *alloc_obj(size_t n, bool leaf);
void *rt_alloc(size_t n) { return alloc_obj(n, false); }
void *rt_alloc_leaf(size_t n) { return alloc_obj(n, true); }

/* The slow path of rt_alloc_small: a collection if one is due, then the
   thread's next run of free slots of class cls: those from the next free
   one on to the next allocated one, within one bitmap word and RUN_BYTES.
   They are marked allocated (and leaf or not) and zeroed now; the ones not
   used by the next collection are free again (unmarked). The first is
   returned. A thread polls for collections here, at least every RUN_BYTES
   it allocates. With CCLJ_GC_STRESS, runs are of one slot, so every
   allocation comes here. */
void *rt_alloc_run(int cls, int leaf) {
  rt_thread *t = rt_self;
  RT_POLL();
  if (gc_stress && --t->allocs_until_gc <= 0 && !gc_disabled) { t->allocs_until_gc = gc_stress; rt_gc_collect(); }
  else if (bytes_since_gc > gc_threshold && !gc_disabled) rt_gc_collect();
  Page *p = t->cur_page[leaf][cls];
  uint32_t i = t->cur_idx[leaf][cls];
  for (;;) {
    if (!p) { p = claim_page(cls); i = 0; }
    i = find_free(p, i);
    if (i < p->nobjs) break;
    p = NULL;                                   /* full: stays owned until the next collection */
  }
  uint32_t b = i & 63;
  uint64_t after = p->bits[i >> 6].alloc >> b;  /* bit 0: slot i, free */
  uint32_t len = after ? (uint32_t)__builtin_ctzll(after) : 64 - b;
  if (len > p->nobjs - i) len = p->nobjs - i;
  uint32_t cap = gc_stress ? 1 : RUN_BYTES / p->objsize;
  if (cap < 1) cap = 1;
  if (len > cap) len = cap;
  uint64_t mask = (len == 64 ? ~(uint64_t)0 : (((uint64_t)1 << len) - 1)) << b;
  p->bits[i >> 6].alloc |= mask;
  if (leaf) p->bits[i >> 6].leaf |= mask; else p->bits[i >> 6].leaf &= ~mask;
  char *o = p->objs + (size_t)i * p->objsize;
  memset(o, 0, (size_t)len * p->objsize);
  t->cur_page[leaf][cls] = p;
  t->cur_idx[leaf][cls] = i + len;
  t->bump[leaf][cls] = o + p->objsize;
  t->bump_end[leaf][cls] = o + (size_t)len * p->objsize;
  return o;
}

static void *alloc_obj(size_t n, bool leaf) {
  if (n == 0) n = 16;
  if (n <= MAX_SMALL) return rt_alloc_small(class_of_16[(n + 15) >> 4], leaf);
  rt_thread *t = rt_self;
  RT_POLL();
  if (gc_stress && --t->allocs_until_gc <= 0 && !gc_disabled) { t->allocs_until_gc = gc_stress; rt_gc_collect(); }
  else if (bytes_since_gc > gc_threshold && !gc_disabled) rt_gc_collect();
  pthread_mutex_lock(&heap_lock);
  size_t total = HDR_SIZE + ((n + 15) & ~(size_t)15);
  char *base;
  if (posix_memalign((void **)&base, PAGE_SIZE, total)) oom();
  Page *p = (Page *)base;
  memset(p, 0, sizeof(Page));
  p->objs = base + HDR_SIZE;
  p->objsize = (uint32_t)(total - HDR_SIZE);
  p->nobjs = 1;
  p->large = 1;
  p->total = total;
  p->bits[0].alloc = 1;
  p->bits[0].leaf = leaf;
  p->next = large_list;
  large_list = p;
  register_block(p, base, total);
  memset(p->objs, 0, total - HDR_SIZE);
  bytes_since_gc += total;
  pthread_mutex_unlock(&heap_lock);
  return p->objs;
}

/* ---------------------------------------------------------------- mark */

/* ---------------------------------------------- marking, in parallel

   The collecting thread scans the roots onto its mark stack, then it and
   the helper threads (CCLJ_GC_THREADS markers in all; by default as many
   as there are cores, up to 8; on macOS, performance cores) mark what
   they reach. A mark bit is set
   atomically, and only the marker that set it scans the object. Each
   marker has a stack of its own; one with work to spare, while another
   has none, moves a chunk of it to a shared pool, where idle markers take
   it from. Marking ends when every marker is idle and the pool empty. */

typedef struct { void **items; size_t n, cap; } MStack;
#define MCHUNK 256
typedef struct MChunk { struct MChunk *next; int n; void *items[MCHUNK]; } MChunk;

static MStack main_ms;
static pthread_mutex_t mark_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t mark_cv = PTHREAD_COND_INITIALIZER;      /* work in the pool, or done */
static pthread_cond_t helpers_cv = PTHREAD_COND_INITIALIZER;   /* a marking begins, or a helper left one */
static MChunk *pool;
static int nmarkers = 1, idle_markers, helpers_active, nhelpers = -1;
static bool mark_done;
static unsigned mark_gen;

static inline void push(MStack *s, void *o) {
  if (s->n == s->cap) {
    s->cap = s->cap ? s->cap * 2 : 4096;
    s->items = realloc(s->items, s->cap * sizeof(void *));
    if (!s->items) oom();
  }
  s->items[s->n++] = o;
}

static inline void mark_candidate(MStack *s, uintptr_t w) {
  if (w < heap_lo || w >= heap_hi) return;
  Page *p = pt_lookup(PKEY(w));
  if (!p) return;
  if (w < (uintptr_t)p->objs) return;
  size_t off = w - (uintptr_t)p->objs;
  size_t idx = p->large ? (off < p->objsize ? 0 : (size_t)-1) : off / p->objsize;
  if (idx >= p->nobjs) return;
  uint64_t bit = (uint64_t)1 << (idx & 63);
  uint64_t *mw = &p->bits[idx >> 6].mark;
  if (!(p->bits[idx >> 6].alloc & bit) || (__atomic_load_n(mw, __ATOMIC_RELAXED) & bit)) return;
  if (__atomic_fetch_or(mw, bit, __ATOMIC_RELAXED) & bit) return;     /* another marker has it */
  if (!(p->bits[idx >> 6].leaf & bit)) push(s, p->objs + idx * p->objsize);
}

/* no_sanitize: a conservative scan reads every word of a stack, the
   AddressSanitizer's redzones between locals among them */
static void __attribute__((no_sanitize("address"))) scan_range(MStack *s, void *lo, void *hi) {
  uintptr_t a = ((uintptr_t)lo + 7) & ~(uintptr_t)7;
  for (; a + sizeof(void *) <= (uintptr_t)hi; a += sizeof(void *)) mark_candidate(s, *(uintptr_t *)a);
}

/* a chunk of s's work to the pool, if a marker is waiting for some */
static void share(MStack *s) {
  if (s->n < 16 || !__atomic_load_n(&idle_markers, __ATOMIC_RELAXED)) return;
  int k = s->n / 2 < MCHUNK ? (int)(s->n / 2) : MCHUNK;       /* half of it, the oldest */
  MChunk *c = malloc(sizeof(MChunk));
  if (!c) oom();
  c->n = k;
  memcpy(c->items, s->items, sizeof(void *) * (size_t)k);
  memmove(s->items, s->items + k, sizeof(void *) * (s->n - k));
  s->n -= k;
  pthread_mutex_lock(&mark_lock);
  c->next = pool; pool = c;
  pthread_cond_signal(&mark_cv);
  pthread_mutex_unlock(&mark_lock);
}

/* Objects taken from the mark stack go through a small queue: each is
   prefetched when it enters and scanned when it leaves, so that its cache
   miss overlaps the scanning of those before it. */
#define PF_QUEUE 16
static void drain(MStack *s) {
  char *q[PF_QUEUE];
  int head = 0, n = 0;
  unsigned since_share = 0;
  for (;;) {
    while (n < PF_QUEUE && s->n) {
      char *o = s->items[--s->n];
      __builtin_prefetch(o);
      q[(head + n) % PF_QUEUE] = o;
      n++;
    }
    if (!n) return;
    char *o = q[head];
    head = (head + 1) % PF_QUEUE; n--;
    Page *p = pt_lookup(PKEY(o));
    scan_range(s, o, o + p->objsize);
    if (nmarkers > 1 && ++since_share >= 16) { since_share = 0; share(s); }
  }
}

/* a marker's part: its own work, then the pool's, until all are idle */
static void mark_work(MStack *s) {
  for (;;) {
    drain(s);
    if (nmarkers == 1) return;
    pthread_mutex_lock(&mark_lock);
    MChunk *c = NULL;
    for (;;) {
      if (mark_done) break;
      if (pool) { c = pool; pool = c->next; break; }
      if (++idle_markers == nmarkers) {
        mark_done = true;
        pthread_cond_broadcast(&mark_cv);
        break;
      }
      pthread_cond_wait(&mark_cv, &mark_lock);
      idle_markers--;
    }
    pthread_mutex_unlock(&mark_lock);
    if (!c) return;
    for (int i = 0; i < c->n; i++) push(s, c->items[i]);
    free(c);
  }
}

static void *helper_main(void *arg) {
  (void)arg;
  MStack s = {0};
  unsigned seen = 0;
  pthread_mutex_lock(&mark_lock);
  for (;;) {
    while (mark_gen == seen) pthread_cond_wait(&helpers_cv, &mark_lock);
    seen = mark_gen;
    helpers_active++;
    pthread_mutex_unlock(&mark_lock);
    mark_work(&s);
    pthread_mutex_lock(&mark_lock);
    helpers_active--;
    pthread_cond_broadcast(&helpers_cv);
  }
  return NULL;
}

/* With the roots on main_ms: marks all they reach, with the helpers. */
static void mark_all(void) {
  if (nhelpers < 0) {
    const char *e = getenv("CCLJ_GC_THREADS");
    long ncpu = sysconf(_SC_NPROCESSORS_ONLN);
#ifdef __APPLE__
    int perf = 0;                                /* marking is memory bound: the performance cores */
    size_t len = sizeof perf;
    if (sysctlbyname("hw.perflevel0.physicalcpu", &perf, &len, NULL, 0) == 0 && perf > 0) ncpu = perf;
#endif
    long want = e ? atol(e) : (ncpu < 8 ? ncpu : 8);
    nhelpers = 0;
    for (long i = 1; i < want; i++) {
      pthread_t th;
      pthread_attr_t at;
      pthread_attr_init(&at);
      pthread_attr_setdetachstate(&at, PTHREAD_CREATE_DETACHED);
      if (pthread_create(&th, &at, helper_main, NULL) == 0) nhelpers++;
      pthread_attr_destroy(&at);
    }
  }
  pthread_mutex_lock(&mark_lock);
  nmarkers = 1 + nhelpers;
  idle_markers = 0;
  mark_done = false;
  pool = NULL;
  if (nhelpers) { mark_gen++; pthread_cond_broadcast(&helpers_cv); }
  pthread_mutex_unlock(&mark_lock);
  mark_work(&main_ms);
  pthread_mutex_lock(&mark_lock);
  while (helpers_active || (nhelpers && !mark_done)) pthread_cond_wait(&helpers_cv, &mark_lock);
  pthread_mutex_unlock(&mark_lock);
}

static void scan_between(MStack *s, char *a, char *b) {
  if (!a || !b) return;
  if (a < b) scan_range(s, a, b); else scan_range(s, b, a);
}

static void __attribute__((noinline)) scan_stack(void) {
  volatile char here = 0;
  scan_between(&main_ms, (char *)&here, rt_self->stack_bottom);
}

/* --------------------------------------------------------------- sweep */

static int gc_profile = -1;
static uint64_t dead_count[T_NTYPES + 1], dead_bytes[T_NTYPES + 1];
static uint64_t live_count[T_NTYPES + 1], live_bytes[T_NTYPES + 1];   /* at the last collection */
static void profile_page(Page *p) {
  for (int w = 0; w < BITWORDS; w++) {
    uint64_t l = p->bits[w].alloc & p->bits[w].mark;
    while (l) {
      int b = __builtin_ctzll(l); l &= l - 1;
      Obj *o = (Obj *)(p->objs + (size_t)(w * 64 + b) * p->objsize);
      int t = o->tag < T_NTYPES ? o->tag : T_NTYPES;
      live_count[t]++; live_bytes[t] += p->objsize;
    }
    uint64_t d = p->bits[w].alloc & ~p->bits[w].mark;
    while (d) {
      int b = __builtin_ctzll(d); d &= d - 1;
      Obj *o = (Obj *)(p->objs + (size_t)(w * 64 + b) * p->objsize);
      int t = o->tag < T_NTYPES ? o->tag : T_NTYPES;
      dead_count[t]++; dead_bytes[t] += p->objsize;
    }
  }
}
static void report_by_type(const char *title, uint64_t *count, uint64_t *bytes);
static void profile_report(void) {
  report_by_type("garbage", dead_count, dead_bytes);
  report_by_type("live at the last collection", live_count, live_bytes);
}
static void report_by_type(const char *title, uint64_t *count, uint64_t *bytes) {
  static const char *names[] = {"(raw)","false","true","long","double","ratio","char","string","keyword","symbol","empty","cons","lazy","delay","vector","vbuf","vseq","rseq","amap","hmap","hnode","hcoll","set","fn","atom","volatile","exc","regex","reduced","array","pointer","future","agent","ref","sbuf","queue","parr","stream","file","matcher","hobj","uuid","var","type","instance","protocol","big","dec","transient","(raw)"};
  uint64_t tc = 0, tb = 0;
  for (int t = 0; t <= T_NTYPES; t++) { tc += count[t]; tb += bytes[t]; }
  fprintf(stderr, "%s by type (%llu objects, %lluK):\n", title, (unsigned long long)tc, (unsigned long long)(tb >> 10));
  for (;;) {
    int best = -1;
    for (int t = 0; t <= T_NTYPES; t++) if (count[t] && (best < 0 || bytes[t] > bytes[best])) best = t;
    if (best < 0) break;
    fprintf(stderr, "  %-10s %10llu objs %8lluK %5.1f%%\n", best < (int)(sizeof names / sizeof *names) ? names[best] : "?",
            (unsigned long long)count[best], (unsigned long long)(bytes[best] >> 10), 100.0 * bytes[best] / (tb ? tb : 1));
    count[best] = 0;
  }
}
static void sweep(void) {
  heap_live = 0;
  if (gc_profile < 0) { gc_profile = getenv("CCLJ_GC_PROFILE") != NULL; if (gc_profile) atexit(profile_report); }
  if (gc_profile) { memset(live_count, 0, sizeof live_count); memset(live_bytes, 0, sizeof live_bytes); }
  for (int c = 0; c < NCLASSES; c++) {
    for (Page *p = small_pages[c]; p; p = p->next) {
      size_t live = 0;
      if (gc_profile) profile_page(p);
      for (int w = 0; w < BITWORDS; w++) {
        p->bits[w].alloc = p->bits[w].mark;
        live += (size_t)__builtin_popcountll(p->bits[w].mark);
        p->bits[w].mark = 0;
      }
      heap_live += live * p->objsize;
    }
    scan_cur[c] = small_pages[c];
    for (Page *p = small_pages[c]; p; p = p->next) p->owner = NULL;
  }
  for (rt_thread *t = threads; t; t = t->next)       /* their runs' unused slots are free now */
    for (int l = 0; l < 2; l++)
      for (int c = 0; c < NCLASSES; c++) {
        t->cur_page[l][c] = NULL; t->cur_idx[l][c] = 0;
        t->bump[l][c] = t->bump_end[l][c] = NULL;
      }
  Page **pp = &large_list;
  while (*pp) {
    Page *p = *pp;
    if (p->bits[0].mark & 1) {
      p->bits[0].mark = 0;
      heap_live += p->total;
      if (gc_profile) { Obj *o = (Obj *)p->objs; int t = o->tag < T_NTYPES ? o->tag : T_NTYPES; live_count[t]++; live_bytes[t] += p->total; }
      pp = &p->next;
    } else {
      *pp = p->next;
      for (uintptr_t a = (uintptr_t)p; a < (uintptr_t)p + p->total; a += PAGE_SIZE) pt_remove(PKEY(a));
      total_heap -= p->total;
      free(p);
    }
  }
}

static double gc_total_ms, gc_last_end_ms;
static int gc_count;

static void gc_adapt(double t0, double dt) {
  size_t floor = heap_live * 2 > gc_floor ? heap_live * 2 : gc_floor;
  double between = gc_last_end_ms > 0 ? t0 - gc_last_end_ms : 0;
  if (gc_fixed || between <= 0) { if (floor > gc_threshold) gc_threshold = floor; return; }
  if (dt > 0.05 * (between + dt) && gc_threshold < gc_cap) gc_threshold *= 2;
  else if (dt < 0.01 * (between + dt) && gc_threshold / 2 >= floor) gc_threshold /= 2;
  if (gc_threshold > gc_cap) gc_threshold = gc_cap;
  if (gc_threshold < floor) gc_threshold = floor;
}
static double now_ms(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return ts.tv_sec * 1e3 + ts.tv_nsec / 1e6;
}

/* Claims every other thread: returns once each is parked at a safepoint,
   blocked (now BLOCKED_GC) or idle (now IDLE_GC). With the world lock held. */
static void stop_world(rt_thread *self) {
  for (;;) {
    bool all = true;
    for (rt_thread *t = threads; t; t = t->next) {
      if (t == self) continue;
      int s = __atomic_load_n(&t->state, __ATOMIC_SEQ_CST);
      if (s == RT_BLOCKED || s == RT_IDLE) {
        int want = s == RT_BLOCKED ? RT_BLOCKED_GC : RT_IDLE_GC;
        if (!__atomic_compare_exchange_n(&t->state, &s, want, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST))
          all = false;                          /* it just left: look again */
      } else if (s == RT_RUNNING) {
        all = false;
      }
    }
    if (all) return;
    struct timespec ts;
    clock_gettime(CLOCK_REALTIME, &ts);
    ts.tv_nsec += 100000;                       /* blocking regions don't signal: poll */
    if (ts.tv_nsec >= 1000000000) { ts.tv_sec++; ts.tv_nsec -= 1000000000; }
    pthread_cond_timedwait(&world_cv, &world, &ts);
  }
}

static void restart_world(void) {
  for (rt_thread *t = threads; t; t = t->next) {
    int s = __atomic_load_n(&t->state, __ATOMIC_SEQ_CST);
    if (s == RT_BLOCKED_GC) __atomic_store_n(&t->state, RT_BLOCKED, __ATOMIC_SEQ_CST);
    else if (s == RT_IDLE_GC) __atomic_store_n(&t->state, RT_IDLE, __ATOMIC_SEQ_CST);
  }
  rt_gc_requested = 0;
  pthread_cond_broadcast(&world_cv);
}

void __attribute__((noinline)) rt_gc_collect(void) {
  rt_thread *self = rt_self;
  pthread_mutex_lock(&world);
  if (rt_gc_requested) {                        /* another thread is collecting */
    pthread_mutex_unlock(&world);
    rt_safepoint();
    return;
  }
  rt_gc_requested = 1;
  stop_world(self);
  double t0 = now_ms();
  jmp_buf regs;
  _setjmp(regs);                         /* spill callee-saved registers */
  scan_range(&main_ms, &regs, (char *)&regs + sizeof(regs));
  scan_stack();
  for (rt_thread *t = threads; t; t = t->next) {
    scan_range(&main_ms, t, (char *)t + sizeof(rt_thread));          /* incl. saved registers */
    if (t != self && (t->state == RT_PARKED || t->state == RT_BLOCKED_GC))
      scan_between(&main_ms, t->stack_top, t->stack_bottom);
  }
  for (size_t i = 0; i < nroots; i++) scan_range(&main_ms, roots[i].start, (char *)roots[i].start + roots[i].n);
  mark_all();
  double t_mark = now_ms() - t0;
  sweep();
  bytes_since_gc = 0;
  double dt = now_ms() - t0;
  gc_adapt(t0, dt);
  gc_last_end_ms = t0 + dt;
  gc_total_ms += dt;
  gc_count++;
  if (getenv("CCLJ_GC_VERBOSE"))
    fprintf(stderr, "[gc #%d] %.2fms (mark %.2fms, total %.1fms) live=%zuK heap=%zuK next=%zuK\n", gc_count, dt,
            t_mark, gc_total_ms, heap_live >> 10, total_heap >> 10, gc_threshold >> 10);
  restart_world();
  pthread_mutex_unlock(&world);
}

size_t rt_gc_heap_bytes(void) { return total_heap; }
