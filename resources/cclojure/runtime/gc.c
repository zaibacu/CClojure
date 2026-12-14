/* gc.c - conservative, non-moving mark & sweep collector.
 *
 * Small objects live in 64 KiB pages split into fixed size classes; each page
 * starts with its own header so allocation needs no lookup. Large objects get
 * their own aligned block. Roots are the C stack (from the frame of main down
 * to the collector, registers spilled via setjmp) plus registered ranges
 * (globals and constants of the generated program, runtime statics).
 * Every word of a reachable object is treated as a potential pointer, and
 * interior pointers keep an object alive. */
#include "cclj.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define PAGE_SHIFT 16
#define PAGE_SIZE ((size_t)1 << PAGE_SHIFT)
#define MAX_OBJS 4096
#define BITWORDS (MAX_OBJS / 64)

static const uint32_t size_classes[] = {
  16, 32, 48, 64, 80, 96, 112, 128, 160, 192, 224, 256, 320, 384, 448, 512,
  640, 768, 1024, 1280, 1536, 2048, 2560, 3072, 4096, 5120, 6144, 8192
};
#define NCLASSES ((int)(sizeof(size_classes) / sizeof(size_classes[0])))
#define MAX_SMALL 8192

typedef struct Page {
  char *objs;            /* first object */
  uint32_t objsize;      /* size class (small) or byte size (large) */
  uint32_t nobjs;
  int large;
  size_t total;          /* bytes of the block */
  struct Page *next;     /* all pages / all large objects */
  uint64_t alloc_bits[BITWORDS];
  uint64_t mark_bits[BITWORDS];
} Page;

#define HDR_SIZE ((sizeof(Page) + 15) & ~(size_t)15)

static Page *small_pages[NCLASSES];   /* list head, in allocation order */
static Page *small_tail[NCLASSES];
static Page *cur_page[NCLASSES];      /* allocation cursor */
static uint32_t cur_idx[NCLASSES];
static Page *large_list;
static uint8_t class_of_16[MAX_SMALL / 16 + 1];

/* page table: page index -> Page*, open addressing */
static Page **ptab;
static uintptr_t *pkeys;
static size_t ptab_cap, ptab_count;
#define PT_EMPTY ((uintptr_t)0)
#define PT_TOMB ((uintptr_t)1)

static uintptr_t heap_lo = UINTPTR_MAX, heap_hi = 0;
static size_t bytes_since_gc, heap_live, gc_threshold = 32u << 20;
static long gc_stress, allocs_until_gc;   /* CCLJ_GC_STRESS=n: collect every n allocations */
static size_t total_heap;
static char *stack_bottom;
static int gc_disabled = 1;

typedef struct { void *start; size_t n; } Root;
static Root *roots;
static size_t nroots, roots_cap;

static void **mstack;
static size_t msp, mcap;

static inline uint32_t phash(uintptr_t k) { k *= 0x9E3779B97F4A7C15ull; return (uint32_t)(k >> 32); }

static void pt_insert(uintptr_t key, Page *p);
static void pt_grow(void) {
  size_t oc = ptab_cap;
  Page **ot = ptab; uintptr_t *ok = pkeys;
  ptab_cap = oc ? oc * 2 : 1024;
  ptab = calloc(ptab_cap, sizeof(Page *));
  pkeys = calloc(ptab_cap, sizeof(uintptr_t));
  ptab_count = 0;
  for (size_t i = 0; i < oc; i++) if (ok[i] > PT_TOMB) pt_insert(ok[i], ot[i]);
  free(ot); free(ok);
}
static void pt_insert(uintptr_t key, Page *p) {
  if ((ptab_count + 1) * 2 > ptab_cap) pt_grow();
  size_t m = ptab_cap - 1, i = phash(key) & m;
  while (pkeys[i] > PT_TOMB) i = (i + 1) & m;
  pkeys[i] = key; ptab[i] = p; ptab_count++;
}
static inline Page *pt_lookup(uintptr_t key) {
  if (!ptab_cap) return NULL;
  size_t m = ptab_cap - 1, i = phash(key) & m;
  for (;;) {
    uintptr_t k = pkeys[i];
    if (k == key) return ptab[i];
    if (k == PT_EMPTY) return NULL;
    i = (i + 1) & m;
  }
}
static void pt_remove(uintptr_t key) {
  size_t m = ptab_cap - 1, i = phash(key) & m;
  for (;;) {
    uintptr_t k = pkeys[i];
    if (k == key) { pkeys[i] = PT_TOMB; ptab[i] = NULL; return; }
    if (k == PT_EMPTY) return;
    i = (i + 1) & m;
  }
}
/* keys are page index + 2 so they never collide with the sentinels */
#define PKEY(addr) ((((uintptr_t)(addr)) >> PAGE_SHIFT) + 2)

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
    uint64_t w = ~p->alloc_bits[i >> 6] >> (i & 63);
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

void *rt_gc_set_stack_bottom(void *sb) {
  void *old = stack_bottom;
  stack_bottom = (char *)sb;
  return old;
}

void rt_gc_init(void *sb) {
  stack_bottom = (char *)sb;
  init_classes();
  const char *e = getenv("CCLJ_GC_THRESHOLD_MB");
  if (e) gc_threshold = (size_t)atol(e) << 20;
  gc_disabled = getenv("CCLJ_NO_GC") != NULL;
  const char *st = getenv("CCLJ_GC_STRESS");
  if (st) allocs_until_gc = gc_stress = atol(st) > 0 ? atol(st) : 1;
}

void rt_gc_add_root(void *start, size_t n) {
  if (nroots == roots_cap) {
    roots_cap = roots_cap ? roots_cap * 2 : 64;
    roots = realloc(roots, roots_cap * sizeof(Root));
    if (!roots) oom();
  }
  roots[nroots].start = start;
  roots[nroots].n = n;
  nroots++;
}

void *rt_alloc_perm(size_t n) {
  void *p = calloc(1, n ? n : 1);
  if (!p) oom();
  return p;
}

void *rt_alloc(size_t n) {
  if (n == 0) n = 16;
  if (gc_stress && --allocs_until_gc <= 0 && !gc_disabled) { allocs_until_gc = gc_stress; rt_gc_collect(); }
  else if (bytes_since_gc > gc_threshold && !gc_disabled) rt_gc_collect();
  if (n <= MAX_SMALL) {
    int cls = class_of_16[(n + 15) >> 4];
    Page *p = cur_page[cls];
    uint32_t i = cur_idx[cls];
    for (;;) {
      if (!p) { p = new_small_page(cls); i = 0; }
      i = find_free(p, i);
      if (i < p->nobjs) break;
      p = p->next;
      i = 0;
    }
    p->alloc_bits[i >> 6] |= (uint64_t)1 << (i & 63);
    cur_page[cls] = p;
    cur_idx[cls] = i + 1;
    void *o = p->objs + (size_t)i * p->objsize;
    memset(o, 0, p->objsize);
    bytes_since_gc += p->objsize;
    return o;
  }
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
  p->alloc_bits[0] = 1;
  p->next = large_list;
  large_list = p;
  register_block(p, base, total);
  memset(p->objs, 0, total - HDR_SIZE);
  bytes_since_gc += total;
  return p->objs;
}

/* ---------------------------------------------------------------- mark */

static inline void push(void *o) {
  if (msp == mcap) {
    mcap = mcap ? mcap * 2 : 4096;
    mstack = realloc(mstack, mcap * sizeof(void *));
    if (!mstack) oom();
  }
  mstack[msp++] = o;
}

static inline void mark_candidate(uintptr_t w) {
  if (w < heap_lo || w >= heap_hi) return;
  Page *p = pt_lookup(PKEY(w));
  if (!p) return;
  if (w < (uintptr_t)p->objs) return;
  size_t off = w - (uintptr_t)p->objs;
  size_t idx = p->large ? (off < p->objsize ? 0 : (size_t)-1) : off / p->objsize;
  if (idx >= p->nobjs) return;
  uint64_t bit = (uint64_t)1 << (idx & 63);
  if (!(p->alloc_bits[idx >> 6] & bit) || (p->mark_bits[idx >> 6] & bit)) return;
  p->mark_bits[idx >> 6] |= bit;
  push(p->objs + idx * p->objsize);
}

static void scan_range(void *lo, void *hi) {
  uintptr_t a = ((uintptr_t)lo + 7) & ~(uintptr_t)7;
  for (; a + sizeof(void *) <= (uintptr_t)hi; a += sizeof(void *)) mark_candidate(*(uintptr_t *)a);
}

static void drain(void) {
  while (msp) {
    char *o = mstack[--msp];
    Page *p = pt_lookup(PKEY(o));
    scan_range(o, o + p->objsize);
  }
}

static void __attribute__((noinline)) scan_stack(void) {
  volatile char here = 0;
  char *top = (char *)&here;
  if (top < stack_bottom) scan_range(top, stack_bottom);
  else scan_range(stack_bottom, top);
}

/* --------------------------------------------------------------- sweep */

static void sweep(void) {
  heap_live = 0;
  for (int c = 0; c < NCLASSES; c++) {
    for (Page *p = small_pages[c]; p; p = p->next) {
      size_t live = 0;
      for (int w = 0; w < BITWORDS; w++) {
        p->alloc_bits[w] = p->mark_bits[w];
        live += (size_t)__builtin_popcountll(p->mark_bits[w]);
        p->mark_bits[w] = 0;
      }
      heap_live += live * p->objsize;
    }
    cur_page[c] = small_pages[c];
    cur_idx[c] = 0;
  }
  Page **pp = &large_list;
  while (*pp) {
    Page *p = *pp;
    if (p->mark_bits[0] & 1) {
      p->mark_bits[0] = 0;
      heap_live += p->total;
      pp = &p->next;
    } else {
      *pp = p->next;
      for (uintptr_t a = (uintptr_t)p; a < (uintptr_t)p + p->total; a += PAGE_SIZE) pt_remove(PKEY(a));
      total_heap -= p->total;
      free(p);
    }
  }
}

static double gc_total_ms;
static int gc_count;
#include <time.h>
static double now_ms(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return ts.tv_sec * 1e3 + ts.tv_nsec / 1e6;
}

void rt_gc_collect(void) {
  double t0 = now_ms();
  jmp_buf regs;
  _setjmp(regs);                         /* spill callee-saved registers */
  scan_range(&regs, (char *)&regs + sizeof(regs));
  scan_stack();
  for (size_t i = 0; i < nroots; i++) scan_range(roots[i].start, (char *)roots[i].start + roots[i].n);
  drain();
  sweep();
  bytes_since_gc = 0;
  size_t want = heap_live * 2;
  if (want > gc_threshold) gc_threshold = want;
  double dt = now_ms() - t0;
  gc_total_ms += dt;
  gc_count++;
  if (getenv("CCLJ_GC_VERBOSE"))
    fprintf(stderr, "[gc #%d] %.2fms (total %.1fms) live=%zuK heap=%zuK next=%zuK\n", gc_count, dt, gc_total_ms,
            heap_live >> 10, total_heap >> 10, gc_threshold >> 10);
}

size_t rt_gc_heap_bytes(void) { return total_heap; }
