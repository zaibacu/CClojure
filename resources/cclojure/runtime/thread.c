/* thread.c - Clojure's concurrency on POSIX threads: futures, promises,
 * java.lang.Thread, agents, monitors (locking), refs (dosync) and
 * thread-local dynamic bindings.
 *
 * Every wait happens inside a blocking region, so a thread waiting for a
 * future never holds up a collection. */
#include "cclj.h"
#include <errno.h>
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

/* One lock and condition for futures, promises, threads and agents. */
static pthread_mutex_t sync_mu = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t sync_cv = PTHREAD_COND_INITIALIZER;

/* Takes a mutex; waits for it (if it must) in a blocking region. */
static void lock_blocking(pthread_mutex_t *m) {
  if (pthread_mutex_trylock(m) == 0) return;
  rt_blocking_enter();
  pthread_mutex_lock(m);
  rt_blocking_leave();
}

static void sync_lock(void) { lock_blocking(&sync_mu); }
static void sync_unlock(void) { pthread_mutex_unlock(&sync_mu); }
static void sync_wait(void) {
  rt_blocking_enter();
  pthread_cond_wait(&sync_cv, &sync_mu);
  rt_blocking_leave();
}
/* false on timeout */
static bool sync_wait_until(const struct timespec *deadline) {
  rt_blocking_enter();
  int r = pthread_cond_timedwait(&sync_cv, &sync_mu, deadline);
  rt_blocking_leave();
  return r != ETIMEDOUT;
}
static void sync_signal(void) { pthread_cond_broadcast(&sync_cv); }

static struct timespec deadline_after(int64_t ms) {
  struct timespec ts;
  clock_gettime(CLOCK_REALTIME, &ts);
  if (ms < 0) ms = 0;
  ts.tv_sec += ms / 1000;
  ts.tv_nsec += (ms % 1000) * 1000000;
  if (ts.tv_nsec >= 1000000000) { ts.tv_sec++; ts.tv_nsec -= 1000000000; }
  return ts;
}

/* ------------------------------------------------------------- spawning */

static size_t thread_stack_size(void) {
  const char *e = getenv("CCLJ_THREAD_STACK_MB");
  size_t mb = e ? (size_t)atol(e) : 64;
  return (mb ? mb : 1) << 20;
}

/* Starts a detached thread running entry(start); start stays reachable
   (through the prepared rt_thread) until the thread has it on its stack. */
static void spawn(V start, void *(*entry)(void *)) {
  rt_thread *t = rt_thread_prepare(start);
  pthread_attr_t attr;
  pthread_attr_init(&attr);
  pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);
  pthread_attr_setstacksize(&attr, thread_stack_size());
  pthread_t th;
  int err = pthread_create(&th, &attr, entry, t);
  pthread_attr_destroy(&attr);
  if (err) {
    rt_thread_discard(t);
    rt_error("java.lang.OutOfMemoryError", "unable to create native thread: %s", strerror(err));
  }
}

/* Called first by a new thread: returns what it should run. */
static V thread_begin(rt_thread *t, void *stack_bottom) {
  rt_thread_begin(t, stack_bottom);
  t->stack_size = thread_stack_size();
  rt_install_altstack(t);
  V start = t->start;
  t->start = NIL;
  return start;
}

/* ------------------------------------------- futures, promises, threads */

enum { F_FUTURE, F_PROMISE, F_THREAD };
enum { F_PENDING, F_DONE, F_FAILED, F_CANCELLED };

typedef struct {
  Obj h;
  int kind, state;
  V fn, val, bindings;
  int started, alive, daemon, id;
} Future;

static int live_threads;          /* started non-daemon Threads */
static int next_thread_name;

static Future *new_future(int kind, V fn) {
  Future *f = NEW(Future, T_FUTURE);
  f->kind = kind;
  f->fn = fn;
  return f;
}

static Future *as_future(V v, const char *op) {
  if (rt_type(v) != T_FUTURE)
    rt_error("java.lang.ClassCastException", "%s: not a future, promise or thread", op);
  return (Future *)v;
}

static void print_uncaught(Future *f, V e) {
  char *d = rt_describe_exception(e);
  fflush(stdout);
  fprintf(stderr, "Exception in thread \"Thread-%d\" %s\n", f->id, d);
  fflush(stderr);
  free(d);
}

static void *future_main(void *arg) {
  rt_thread *t = arg;
  Future *f = (Future *)thread_begin(t, __builtin_frame_address(0));
  t->current = (V)f;
  t->bindings = f->bindings;
  V val = NIL;
  volatile int state = F_DONE;
  rt_handler h;
  rt_push_handler(&h);
  if (_setjmp(h.jb) == 0) {
    val = rt_call(f->fn, 0, NULL);
    rt_pop_handler(&h);
  } else {
    val = rt_exc;
    rt_exc = NIL;
    state = F_FAILED;
    if (f->kind == F_THREAD) print_uncaught(f, val);
  }
  sync_lock();
  if (f->state == F_PENDING) { f->val = val; f->state = state; }
  f->alive = 0;
  if (f->kind == F_THREAD && !f->daemon) live_threads--;
  sync_signal();
  sync_unlock();
  rt_thread_detach();
  return NULL;
}

/* future-call: runs f on a new thread, with this thread's bindings. */
V rt_future_call(V fn) {
  Future *f = new_future(F_FUTURE, fn);
  f->bindings = rt_self->bindings;
  f->started = f->alive = 1;
  spawn((V)f, future_main);
  return (V)f;
}

V rt_promise(void) { return (V)new_future(F_PROMISE, NIL); }

V rt_deliver(V p, V v) {
  Future *f = as_future(p, "deliver");
  sync_lock();
  bool first = f->state == F_PENDING;
  if (first) { f->val = v; f->state = F_DONE; sync_signal(); }
  sync_unlock();
  return first ? p : NIL;
}

bool rt_future_realized(V v) {
  Future *f = (Future *)v;
  return __atomic_load_n(&f->state, __ATOMIC_ACQUIRE) != F_PENDING;
}

static V future_result(Future *f) {
  switch (f->state) {
  case F_DONE: return f->val;
  case F_CANCELLED: rt_throw(rt_make_exception("java.util.concurrent.CancellationException", NIL));
  default: {
    char *d = rt_describe_exception(f->val);
    V msg = rt_str_cstr(d);
    free(d);
    V e = rt_make_exception("java.util.concurrent.ExecutionException", msg);
    ((Exc *)e)->cause = f->val;
    rt_throw(e);
  }
  }
}

V rt_deref_future(V v) {
  Future *f = (Future *)v;
  if (f->kind == F_THREAD) rt_error("java.lang.ClassCastException", "class java.lang.Thread cannot be cast to class clojure.lang.IDeref");
  if (!rt_future_realized(v)) {
    sync_lock();
    while (f->state == F_PENDING) sync_wait();
    sync_unlock();
  }
  return future_result(f);
}

V rt_deref_timeout(V r, V ms, V timeout_val) {
  if (rt_type(r) != T_FUTURE || ((Future *)r)->kind == F_THREAD)
    rt_error("java.lang.ClassCastException", "deref with a timeout needs a future or a promise");
  Future *f = (Future *)r;
  if (!rt_future_realized(r)) {
    struct timespec deadline = deadline_after(rt_to_i64(ms));
    sync_lock();
    while (f->state == F_PENDING)
      if (!sync_wait_until(&deadline)) break;
    bool pending = f->state == F_PENDING;
    sync_unlock();
    if (pending) return timeout_val;
  }
  return future_result(f);
}

V rt_future_p(V v) { return BOOL(rt_type(v) == T_FUTURE && ((Future *)v)->kind == F_FUTURE); }
V rt_future_done_p(V v) { return BOOL(rt_future_realized((V)as_future(v, "future-done?"))); }
V rt_future_cancelled_p(V v) { return BOOL(as_future(v, "future-cancelled?")->state == F_CANCELLED); }

/* The thread keeps running (threads cannot be interrupted here); its result
   is dropped. */
V rt_future_cancel(V v) {
  Future *f = as_future(v, "future-cancel");
  sync_lock();
  bool ok = f->kind == F_FUTURE && f->state == F_PENDING;
  if (ok) { f->state = F_CANCELLED; sync_signal(); }
  sync_unlock();
  return BOOL(ok);
}

/* java.lang.Thread */
V rt_thread_new(V fn) {
  Future *f = new_future(F_THREAD, fn);
  sync_lock();
  f->id = next_thread_name++;
  sync_unlock();
  return (V)f;
}

static Future *as_thread(V v) {
  Future *f = as_future(v, "Thread");
  if (f->kind != F_THREAD) rt_error("java.lang.ClassCastException", "not a java.lang.Thread");
  return f;
}

V rt_thread_start(V v) {
  Future *f = as_thread(v);
  sync_lock();
  if (f->started) { sync_unlock(); rt_error("java.lang.IllegalThreadStateException", "Thread already started"); }
  f->started = f->alive = 1;
  if (!f->daemon) live_threads++;
  sync_unlock();
  spawn(v, future_main);
  return NIL;
}

V rt_thread_join1(V v) {
  Future *f = as_thread(v);
  sync_lock();
  while (f->alive) sync_wait();
  sync_unlock();
  return NIL;
}

V rt_thread_join2(V v, V ms) {
  Future *f = as_thread(v);
  struct timespec deadline = deadline_after(rt_to_i64(ms));
  sync_lock();
  while (f->alive)
    if (!sync_wait_until(&deadline)) break;
  sync_unlock();
  return NIL;
}

V rt_thread_alive_p(V v) { return BOOL(as_thread(v)->alive); }

V rt_thread_set_daemon(V v, V on) {
  Future *f = as_thread(v);
  if (f->started) rt_error("java.lang.IllegalThreadStateException", "Thread already started");
  f->daemon = TRUTHY(on);
  return NIL;
}

V rt_thread_name(V v) {
  Future *f = as_future(v, "getName");
  char name[48];
  if (f->kind != F_THREAD) snprintf(name, sizeof name, "clojure-agent-send-off-pool-%d", f->id);
  else if (f->id < 0) snprintf(name, sizeof name, "main");
  else snprintf(name, sizeof name, "Thread-%d", f->id);
  return rt_str_cstr(name);
}

/* The Thread running this code: made on first use for threads that did not
   start as a Thread (main, futures, C threads). */
V rt_current_thread(void) {
  rt_thread *t = rt_self;
  if (t->current == NIL || ((Future *)t->current)->kind != F_THREAD) {
    Future *f = new_future(F_THREAD, NIL);
    f->started = f->alive = 1;
    f->daemon = 1;
    if (t->id == 0) f->id = -1;
    else { sync_lock(); f->id = next_thread_name++; sync_unlock(); }
    if (t->current == NIL) t->current = (V)f;
    return (V)f;
  }
  return t->current;
}

/* At the end of a program, like the JVM: wait for non-daemon Threads. */
void rt_wait_for_threads(void) {
  sync_lock();
  while (live_threads > 0) sync_wait();
  sync_unlock();
}

void rt_print_future(Buf *b, V v) {
  Future *f = (Future *)v;
  if (f->kind == F_THREAD) {
    char name[48];
    V n = rt_thread_name(v);
    buf_puts(b, "#object[java.lang.Thread \"");
    buf_puts(b, rt_cstr(n));
    buf_puts(b, "\"]");
    return;
  }
  buf_puts(b, f->kind == F_FUTURE ? "#object[clojure.core$future_call$reify {:status "
                                  : "#object[clojure.core$promise$reify {:status ");
  int s = __atomic_load_n(&f->state, __ATOMIC_ACQUIRE);
  if (s == F_DONE) { buf_puts(b, ":ready, :val "); rt_print_to(b, f->val, true); }
  else if (s == F_FAILED) buf_puts(b, ":failed, :val nil");
  else if (s == F_PENDING) buf_puts(b, ":pending, :val nil");
  else buf_puts(b, s == F_CANCELLED ? ":cancelled, :val nil" : ":failed, :val nil");
  buf_puts(b, "}]");
}

/* --------------------------------------------------------------- agents */

/* Actions run one at a time, in order, on a thread started when the queue
   becomes non-empty; it exits when the queue is empty. */
typedef struct { Obj h; V state; V front, back; V error; int running; } Agent;

V rt_agent(V state) {
  Agent *a = NEW(Agent, T_AGENT);
  a->state = state;
  return (V)a;
}

static Agent *as_agent(V v) {
  if (rt_type(v) != T_AGENT) rt_error("java.lang.ClassCastException", "not an agent");
  return (Agent *)v;
}

V rt_agent_deref(V v) { return __atomic_load_n(&((Agent *)v)->state, __ATOMIC_ACQUIRE); }

/* with sync_mu held: next action or nil */
static V agent_dequeue(Agent *a) {
  if (a->front == NIL) {
    for (V s = a->back; s; s = rt_next(s)) a->front = rt_cons(rt_first(s), a->front);
    a->back = NIL;
  }
  if (a->front == NIL) return NIL;
  V action = rt_first(a->front);
  a->front = rt_next(a->front);
  return action;
}

static void *agent_main(void *arg) {
  rt_thread *t = arg;
  Agent *a = (Agent *)thread_begin(t, __builtin_frame_address(0));
  for (;;) {
    sync_lock();
    V action = agent_dequeue(a);
    if (action == NIL) { a->running = 0; sync_signal(); sync_unlock(); break; }
    sync_unlock();
    /* action: [f args bindings] */
    V f = rt_nth2(action, FIX(0)), args = rt_nth2(action, FIX(1));
    t->bindings = rt_nth2(action, FIX(2));
    rt_handler h;
    rt_push_handler(&h);
    if (_setjmp(h.jb) == 0) {
      V nv = rt_apply_n(2, (V[]){f, rt_cons(rt_agent_deref((V)a), args)});
      __atomic_store_n(&a->state, nv, __ATOMIC_RELEASE);
      rt_pop_handler(&h);
      sync_lock();
      sync_signal();
      sync_unlock();
    } else {
      V e = rt_exc;
      rt_exc = NIL;
      sync_lock();
      a->error = e;
      a->front = a->back = NIL;
      a->running = 0;
      sync_signal();
      sync_unlock();
      break;
    }
  }
  t->bindings = NIL;
  rt_thread_detach();
  return NULL;
}

/* (send agent f & args), (send-off ...) */
V rt_send_n(int n, V *argv) {
  if (n < 2) rt_error("clojure.lang.ArityException", "Wrong number of args (%d) passed to: clojure.core/send", n);
  Agent *a = as_agent(argv[0]);
  V action = rt_vector_n(3, (V[]){argv[1], rt_list_from_array(n - 2, argv + 2), rt_self->bindings});
  sync_lock();
  if (a->error != NIL) {
    sync_unlock();
    V e = rt_make_exception("java.lang.RuntimeException", rt_str_cstr("Agent is failed, needs restart"));
    ((Exc *)e)->cause = a->error;
    rt_throw(e);
  }
  a->back = rt_cons(action, a->back);
  bool start = !a->running;
  a->running = 1;
  sync_unlock();
  if (start) spawn(argv[0], agent_main);
  return argv[0];
}

/* Waits until the agents have run every action sent to them. */
V rt_await_n(int n, V *agents) {
  for (int i = 0; i < n; i++) as_agent(agents[i]);
  sync_lock();
  for (int i = 0; i < n; i++) {
    Agent *a = (Agent *)agents[i];
    while (a->running && a->error == NIL) sync_wait();
  }
  sync_unlock();
  return NIL;
}

V rt_agent_error(V v) { return as_agent(v)->error; }

V rt_restart_agent(V v, V state) {
  Agent *a = as_agent(v);
  sync_lock();
  if (a->error == NIL) { sync_unlock(); rt_error("java.lang.RuntimeException", "Agent does not need a restart"); }
  a->error = NIL;
  __atomic_store_n(&a->state, state, __ATOMIC_RELEASE);
  sync_unlock();
  return state;
}

/* ------------------------------------------------------------- monitors */

/* (locking x ...) locks a monitor associated with x's identity. Objects
   never move, so the address identifies them. A monitor is reentrant, and
   has a condition for Object.wait / notify: its mutex is held once, the
   owner and depth say who holds the monitor how many times, so that wait
   can release it whole. */
typedef struct Monitor {
  uintptr_t key;
  pthread_mutex_t mu;
  pthread_cond_t cv;
  rt_thread *owner;
  long depth;
  struct Monitor *next;
} Monitor;
#define NMON 1024
static Monitor *monitors[NMON];
static pthread_mutex_t monitors_mu = PTHREAD_MUTEX_INITIALIZER;

static Monitor *monitor_of(V x) {
  if (x == NIL) rt_error("java.lang.NullPointerException", "Cannot lock nil");
  uintptr_t key = (uintptr_t)x;
  size_t i = (size_t)((key * 0x9E3779B97F4A7C15ull) >> 54) % NMON;
  pthread_mutex_lock(&monitors_mu);
  Monitor *m = monitors[i];
  while (m && m->key != key) m = m->next;
  if (!m) {
    m = calloc(1, sizeof *m);
    if (!m) abort();
    m->key = key;
    pthread_mutex_init(&m->mu, NULL);
    pthread_cond_init(&m->cv, NULL);
    m->next = monitors[i];
    monitors[i] = m;
  }
  pthread_mutex_unlock(&monitors_mu);
  return m;
}

V rt_monitor_enter(V x) {
  Monitor *m = monitor_of(x);
  if (m->owner == rt_self) { m->depth++; return NIL; }
  lock_blocking(&m->mu);
  m->owner = rt_self;
  m->depth = 1;
  return NIL;
}

static Monitor *owned_monitor(V x, const char *what) {
  Monitor *m = monitor_of(x);
  if (m->owner != rt_self)
    rt_error("java.lang.IllegalMonitorStateException", "current thread is not owner (%s)", what);
  return m;
}

V rt_monitor_exit(V x) {
  Monitor *m = owned_monitor(x, "unlock");
  if (--m->depth == 0) {
    m->owner = NULL;
    pthread_mutex_unlock(&m->mu);
  }
  return NIL;
}

/* (.wait x) / (.wait x ms): Object.wait, inside (locking x ...). The
   monitor is released whole while waiting, and taken back after. */
V rt_monitor_wait(V x, V ms) {
  Monitor *m = owned_monitor(x, "wait");
  int64_t t = ms == NIL ? 0 : rt_to_i64(ms);
  if (t < 0) rt_error("java.lang.IllegalArgumentException", "timeout value is negative");
  long depth = m->depth;
  m->owner = NULL;
  m->depth = 0;
  rt_blocking_enter();
  if (t == 0) {
    pthread_cond_wait(&m->cv, &m->mu);
  } else {
    struct timespec d;
    clock_gettime(CLOCK_REALTIME, &d);
    d.tv_sec += t / 1000;
    d.tv_nsec += (t % 1000) * 1000000;
    if (d.tv_nsec >= 1000000000) { d.tv_sec++; d.tv_nsec -= 1000000000; }
    pthread_cond_timedwait(&m->cv, &m->mu, &d);
  }
  rt_blocking_leave();
  m->owner = rt_self;
  m->depth = depth;
  return NIL;
}

V rt_monitor_notify(V x) { pthread_cond_signal(&owned_monitor(x, "notify")->cv); return NIL; }
V rt_monitor_notify_all(V x) { pthread_cond_broadcast(&owned_monitor(x, "notifyAll")->cv); return NIL; }

/* ----------------------------------------------------------------- refs */

/* Transactions run one at a time under a global lock: serializable, but
   without concurrency between transactions. */
static pthread_mutex_t stm_mu;
static pthread_once_t stm_once = PTHREAD_ONCE_INIT;
static void stm_init(void) {
  pthread_mutexattr_t a;
  pthread_mutexattr_init(&a);
  pthread_mutexattr_settype(&a, PTHREAD_MUTEX_RECURSIVE);
  pthread_mutex_init(&stm_mu, &a);
}

V rt_ref(V v) {
  Atom *r = NEW(Atom, T_REF);
  r->val = v;
  return (V)r;
}

static Atom *as_ref(V v) {
  if (rt_type(v) != T_REF) rt_error("java.lang.ClassCastException", "not a ref");
  if (rt_self->tx_depth == 0) rt_error("java.lang.IllegalStateException", "No transaction running");
  return (Atom *)v;
}

V rt_sync_call(V f) {
  pthread_once(&stm_once, stm_init);
  lock_blocking(&stm_mu);
  rt_thread *t = rt_self;
  t->tx_depth++;
  rt_handler h;
  rt_push_handler(&h);
  if (_setjmp(h.jb) == 0) {
    V v = rt_call(f, 0, NULL);
    rt_pop_handler(&h);
    t->tx_depth--;
    pthread_mutex_unlock(&stm_mu);
    return v;
  }
  t->tx_depth--;
  pthread_mutex_unlock(&stm_mu);
  rt_throw(rt_exc);
}

static V ref_store(Atom *r, V v) {
  if (r->validator && !TRUTHY(rt_call(r->validator, 1, &v)))
    rt_error("java.lang.IllegalStateException", "Invalid reference state");
  __atomic_store_n(&r->val, v, __ATOMIC_RELEASE);
  return v;
}

V rt_ref_set(V r, V v) { return ref_store(as_ref(r), v); }

/* (alter ref f & args), (commute ref f & args) */
V rt_alter_n(int n, V *argv) {
  if (n < 2) rt_error("clojure.lang.ArityException", "Wrong number of args (%d) passed to: clojure.core/alter", n);
  Atom *r = as_ref(argv[0]);
  V args = rt_cons(r->val, rt_list_from_array(n - 2, argv + 2));
  return ref_store(r, rt_apply_n(2, (V[]){argv[1], args}));
}

V rt_ensure(V r) { return as_ref(r)->val; }

/* ------------------------------------------------------------- bindings */

V rt_push_bindings(V map) {
  rt_thread *t = rt_self;
  V cur = t->bindings ? t->bindings : rt_hash_map_n(0, NULL);
  for (V s = rt_seq(map); s; s = rt_next(s)) {
    V e = rt_first(s);
    cur = rt_assoc(cur, rt_key(e), rt_val(e));
  }
  t->binding_stack = rt_cons(t->bindings, t->binding_stack);
  t->bindings = cur;
  return NIL;
}

V rt_pop_bindings(void) {
  rt_thread *t = rt_self;
  if (t->binding_stack == NIL) rt_error("java.lang.IllegalStateException", "Pop without matching push");
  t->bindings = rt_first(t->binding_stack);
  t->binding_stack = rt_next(t->binding_stack);
  return NIL;
}

V rt_get_thread_bindings(void) { return rt_self->bindings ? rt_self->bindings : rt_hash_map_n(0, NULL); }

static Obj unbound = {T_FALSE, 0xB0B0};

V rt_dyn_get_slow(V sym, V root) {
  V v = rt_get3(rt_self->bindings, sym, (V)&unbound);
  return v == (V)&unbound ? root : v;
}

V rt_dyn_set(V sym, V v) {
  rt_thread *t = rt_self;
  if (t->bindings == NIL || rt_get3(t->bindings, sym, (V)&unbound) == (V)&unbound)
    rt_error("java.lang.IllegalStateException", "Can't change/establish root binding of: %s with set",
             rt_cstr(((Named *)sym)->name));
  t->bindings = rt_assoc(t->bindings, sym, v);
  return v;
}

V rt_available_processors(void) {
  long n = sysconf(_SC_NPROCESSORS_ONLN);
  return FIX(n > 0 ? n : 1);
}
