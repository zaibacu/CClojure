/* core.c - startup, exceptions, function calls, numbers, equality, hashing. */
#include "cclj.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdarg.h>
#include <math.h>
#include <time.h>
#include <limits.h>
#include <errno.h>
#include <pthread.h>
#include <signal.h>
#include <unistd.h>
#include <sys/mman.h>

Obj rt_true_obj = {T_TRUE, 0};
Obj rt_false_obj = {T_FALSE, 0};
Obj rt_empty_obj = {T_EMPTY, 0};

V rt_command_line_args;
static V core_roots[4];

void rt_flush_all(void);
void rt_init_chars(void);

static V shutdown_hooks;          /* vector of hooks (atoms holding the fn) */
static int64_t start_ms;          /* when the runtime started, ms since the epoch */

/* Once per process, on an attached thread. */
static bool runtime_ready;
void rt_init(int argc, char **argv, void *stack_bottom) {
  if (runtime_ready) return;
  runtime_ready = true;
  rt_gc_init(stack_bottom);
  rt_init_chars();
  rt_io_init();
  { struct timespec ts; clock_gettime(CLOCK_REALTIME, &ts); start_ms = (int64_t)ts.tv_sec * 1000 + ts.tv_nsec / 1000000; }
  rt_gc_add_root(&shutdown_hooks, sizeof(V));
  rt_gc_add_root(&rt_command_line_args, sizeof(V));
  rt_gc_add_root(core_roots, sizeof(core_roots));
  V args = NIL;
  for (int i = argc - 1; i >= 1; i--) args = rt_cons(rt_str_cstr(argv[i]), args);
  rt_command_line_args = args;
}

/* ---------------------------------------------------------- main thread */

static struct { int argc; char **argv; void (*program)(void); char *stack_lo, *stack_hi; } start;

static void write_err(const char *s) { ssize_t r = write(2, s, strlen(s)); (void)r; }

static void on_fault(int sig, siginfo_t *si, void *ctx) {
  (void)ctx;
  char *a = (char *)si->si_addr;
  rt_thread *t = rt_self;
  fflush(stdout);
  if (t && t->stack_size && a < t->stack_bottom && a >= t->stack_bottom - t->stack_size - (16 << 20)) {
    write_err("Exception in thread \"");
    if (t->id == 0) write_err("main");
    else { char n[32]; snprintf(n, sizeof n, "Thread-%d", t->id - 1); write_err(n); }
    write_err("\" java.lang.StackOverflowError\n");
  } else {
    write_err(sig == SIGBUS ? "cclj: bus error\n" : "cclj: segmentation fault\n");
  }
  _exit(1);
}

/* Each thread handles a stack overflow on its own alternate signal stack. */
void rt_install_altstack(rt_thread *t) {
  size_t size = 64 * 1024;
  t->altstack = malloc(size);
  stack_t ss = {0};
  ss.ss_sp = t->altstack;
  ss.ss_size = size;
  sigaltstack(&ss, NULL);
}

static void install_fault_handler(void) {
  rt_install_altstack(rt_self);
  struct sigaction sa;
  memset(&sa, 0, sizeof sa);
  sa.sa_sigaction = on_fault;
  sa.sa_flags = SA_SIGINFO | SA_ONSTACK;
  sigaction(SIGSEGV, &sa, NULL);
  sigaction(SIGBUS, &sa, NULL);
}

static void *program_thread(void *unused) {
  (void)unused;
  rt_thread *t = rt_thread_attach(__builtin_frame_address(0));
  t->stack_size = (size_t)(start.stack_hi - start.stack_lo);
  install_fault_handler();
  rt_init(start.argc, start.argv, __builtin_frame_address(0));
  start.program();
  rt_wait_for_threads();
  rt_exit(0);
  return NULL;
}

/* ---------------------------------------------------- foreign threads */

/* A C thread that enters Clojure code (a library call, a callback) stays
   attached until it exits; between calls it is idle. */
static pthread_key_t foreign_key;
static pthread_once_t foreign_once = PTHREAD_ONCE_INIT;
static void foreign_exit(void *t) { rt_self = t; rt_thread_detach(); }
static void foreign_key_init(void) { pthread_key_create(&foreign_key, foreign_exit); }

void rt_foreign_enter(void *stack_bottom) {
  if (!rt_self) {
    pthread_once(&foreign_once, foreign_key_init);
    rt_thread_attach(stack_bottom);
    pthread_setspecific(foreign_key, rt_self);
  } else {
    rt_thread_resume(stack_bottom);
  }
}

void rt_foreign_leave(void) { rt_thread_idle(); }

int rt_main(int argc, char **argv, void (*program)(void)) {
  start.argc = argc; start.argv = argv; start.program = program;
  const char *e = getenv("CCLJ_STACK_MB");
  size_t mb = e ? (size_t)atol(e) : 512;
  if (mb < 1) mb = 1;
  size_t size = mb << 20;
  char *stack = NULL;
  if (posix_memalign((void **)&stack, 1 << 16, size)) { perror("cclj: stack"); return 70; }
  /* guard page at the low end (the stack grows down) */
  size_t page = (size_t)sysconf(_SC_PAGESIZE);
  mprotect(stack, page, 0);
  start.stack_lo = stack;
  start.stack_hi = stack + size;
  pthread_attr_t attr;
  pthread_attr_init(&attr);
  pthread_attr_setstack(&attr, stack, size);
  pthread_t t;
  if (pthread_create(&t, &attr, program_thread, NULL)) { perror("cclj: thread"); return 70; }
  pthread_join(t, NULL);
  return 0;
}

/* Shutdown hooks (Runtime.addShutdownHook): run when the process exits,
 * concurrently, each on a thread of its own; exit waits for them. */
static bool shutting_down;
static pthread_mutex_t hooks_lock = PTHREAD_MUTEX_INITIALIZER;

V rt_add_shutdown_hook(V f) {
  pthread_mutex_lock(&hooks_lock);
  if (shutting_down) { pthread_mutex_unlock(&hooks_lock); rt_error("java.lang.IllegalStateException", "Shutdown in progress"); }
  V h = rt_atom(f);
  shutdown_hooks = rt_conj(shutdown_hooks ? shutdown_hooks : rt_vec_from_array(0, NULL), h);
  pthread_mutex_unlock(&hooks_lock);
  return h;
}

V rt_remove_shutdown_hook(V h) {
  pthread_mutex_lock(&hooks_lock);
  if (shutting_down) { pthread_mutex_unlock(&hooks_lock); rt_error("java.lang.IllegalStateException", "Shutdown in progress"); }
  V kept = rt_vec_from_array(0, NULL);
  bool found = false;
  for (V s = rt_seq(shutdown_hooks); s; s = rt_next(s))
    if (rt_first(s) == h) found = true; else kept = rt_conj(kept, rt_first(s));
  shutdown_hooks = kept;
  pthread_mutex_unlock(&hooks_lock);
  return BOOL(found);
}

static void run_shutdown_hooks(void) {
  pthread_mutex_lock(&hooks_lock);
  bool again = shutting_down;
  shutting_down = true;
  V hooks = shutdown_hooks;
  shutdown_hooks = NIL;
  pthread_mutex_unlock(&hooks_lock);
  if (again || hooks == NIL || !rt_self) return;
  V threads = NIL;
  for (V s = rt_seq(hooks); s; s = rt_next(s)) {
    V t = rt_thread_new(rt_deref(rt_first(s)));
    rt_thread_set_daemon(t, TRUE_V);
    rt_thread_start(t);
    threads = rt_cons(t, threads);
  }
  for (V s = threads; s; s = rt_next(s)) rt_thread_join1(rt_first(s));
}

void rt_exit(int code) {
  run_shutdown_hooks();
  rt_flush_all();
  exit(code);
}

V rt_start_time_ms(void) { return rt_from_i64(start_ms); }

/* ------------------------------------------------------------ exceptions */

V rt_ex_info3(V msg, V data, V cause) {
  Exc *e = NEW(Exc, T_EXC);
  e->msg = msg; e->data = data ? data : rt_hash_map_n(0, NULL); e->cause = cause;
  e->cls = "clojure.lang.ExceptionInfo";
  return (V)e;
}
V rt_ex_info(V msg, V data) { return rt_ex_info3(msg, data, NIL); }

V rt_make_exception(const char *cls, V msg) {
  Exc *e = NEW(Exc, T_EXC);
  e->msg = msg; e->data = NIL; e->cause = NIL; e->cls = cls;
  return (V)e;
}
V rt_ex_message(V e) { return rt_type(e) == T_EXC ? ((Exc *)e)->msg : NIL; }
V rt_ex_data(V e) { return rt_type(e) == T_EXC ? ((Exc *)e)->data : NIL; }
V rt_ex_cause(V e) { return rt_type(e) == T_EXC ? ((Exc *)e)->cause : NIL; }

static const char *simple_name(const char *c) {
  const char *d = strrchr(c, '.');
  return d ? d + 1 : c;
}

/* The JVM exception classes the runtime knows, each with its superclass
   (by simple name). catch clauses match on simple names along this chain.
   A class not listed is a RuntimeException, or an Error if its name says so. */
static const struct { const char *cls, *parent; } exc_classes[] = {
  {"java.lang.Throwable", NULL},
  {"java.lang.Exception", "Throwable"},
  {"java.lang.Error", "Throwable"},
  {"java.lang.RuntimeException", "Exception"},
  {"clojure.lang.ExceptionInfo", "RuntimeException"},
  {"java.lang.IllegalArgumentException", "RuntimeException"},
  {"clojure.lang.ArityException", "IllegalArgumentException"},
  {"java.lang.NumberFormatException", "IllegalArgumentException"},
  {"java.lang.IllegalStateException", "RuntimeException"},
  {"java.lang.IndexOutOfBoundsException", "RuntimeException"},
  {"java.lang.ArrayIndexOutOfBoundsException", "IndexOutOfBoundsException"},
  {"java.lang.StringIndexOutOfBoundsException", "IndexOutOfBoundsException"},
  {"java.lang.ClassCastException", "RuntimeException"},
  {"java.lang.ArithmeticException", "RuntimeException"},
  {"java.lang.NullPointerException", "RuntimeException"},
  {"java.lang.UnsupportedOperationException", "RuntimeException"},
  {"java.lang.ReflectiveOperationException", "Exception"},
  {"java.lang.ClassNotFoundException", "ReflectiveOperationException"},
  {"java.lang.InterruptedException", "Exception"},
  {"java.lang.IllegalThreadStateException", "IllegalArgumentException"},
  {"java.lang.VirtualMachineError", "Error"},
  {"java.lang.StackOverflowError", "VirtualMachineError"},
  {"java.lang.OutOfMemoryError", "VirtualMachineError"},
  {"java.lang.InternalError", "VirtualMachineError"},
  {"java.lang.UnknownError", "VirtualMachineError"},
  {"java.lang.LinkageError", "Error"},
  {"java.lang.AssertionError", "Error"},
  {"java.io.IOException", "Exception"},
  {"java.io.EOFException", "IOException"},
  {"java.io.FileNotFoundException", "IOException"},
  {"java.io.InterruptedIOException", "IOException"},
  {"java.io.UncheckedIOException", "RuntimeException"},
  {"java.util.zip.ZipException", "IOException"},
  {"java.io.SyncFailedException", "IOException"},
  {"java.util.zip.DataFormatException", "Exception"},
  {"java.nio.BufferUnderflowException", "RuntimeException"},
  {"java.nio.BufferOverflowException", "RuntimeException"},
  {"java.nio.ReadOnlyBufferException", "UnsupportedOperationException"},
  {"java.nio.file.FileSystemException", "IOException"},
  {"java.nio.file.FileAlreadyExistsException", "FileSystemException"},
  {"java.nio.file.NoSuchFileException", "FileSystemException"},
  {"java.nio.file.DirectoryNotEmptyException", "FileSystemException"},
  {"java.nio.file.AccessDeniedException", "FileSystemException"},
  {"java.nio.file.AtomicMoveNotSupportedException", "FileSystemException"},
  {"java.nio.file.InvalidPathException", "IllegalArgumentException"},
  {"java.nio.BufferUnderflowException", "RuntimeException"},
  {"java.nio.BufferOverflowException", "RuntimeException"},
  {"java.util.zip.DataFormatException", "Exception"},
  {"java.nio.channels.ClosedChannelException", "IOException"},
  {"java.nio.channels.OverlappingFileLockException", "IllegalStateException"},
  {"java.nio.channels.NonWritableChannelException", "IllegalStateException"},
  {"java.nio.channels.NonReadableChannelException", "IllegalStateException"},
  {"java.nio.channels.UnresolvedAddressException", "IllegalArgumentException"},
  {"java.nio.charset.CharacterCodingException", "IOException"},
  {"java.nio.charset.MalformedInputException", "CharacterCodingException"},
  {"java.nio.charset.UnmappableCharacterException", "CharacterCodingException"},
  {"java.nio.charset.UnsupportedCharsetException", "IllegalArgumentException"},
  {"java.nio.charset.IllegalCharsetNameException", "IllegalArgumentException"},
  {"java.lang.NegativeArraySizeException", "RuntimeException"},
  {"java.lang.IllegalMonitorStateException", "RuntimeException"},
  {"java.net.SocketException", "IOException"},
  {"java.net.ConnectException", "SocketException"},
  {"java.net.SocketTimeoutException", "InterruptedIOException"},
  {"java.net.UnknownHostException", "IOException"},
  {"java.net.URISyntaxException", "Exception"},
  {"java.net.http.HttpTimeoutException", "IOException"},
  {"java.net.http.HttpConnectTimeoutException", "HttpTimeoutException"},
  {"java.util.NoSuchElementException", "RuntimeException"},
  {"java.util.ConcurrentModificationException", "RuntimeException"},
  {"java.util.concurrent.TimeoutException", "Exception"},
  {"java.util.concurrent.ExecutionException", "Exception"},
  {"java.util.concurrent.CompletionException", "RuntimeException"},
  {"java.util.concurrent.CancellationException", "IllegalStateException"},
  {"java.util.concurrent.RejectedExecutionException", "RuntimeException"},
  {"java.time.DateTimeException", "RuntimeException"},
  {"java.time.format.DateTimeParseException", "DateTimeException"},
  {"java.time.temporal.UnsupportedTemporalTypeException", "DateTimeException"},
  {"java.time.zone.ZoneRulesException", "DateTimeException"},
  {"java.security.GeneralSecurityException", "Exception"},
  {"javax.crypto.BadPaddingException", "GeneralSecurityException"},
  {"java.security.NoSuchAlgorithmException", "GeneralSecurityException"},
  {"java.security.KeyException", "GeneralSecurityException"},
  {"java.security.InvalidKeyException", "KeyException"},
  {"java.security.InvalidAlgorithmParameterException", "GeneralSecurityException"},
  {"java.security.InvalidParameterException", "IllegalArgumentException"},
  {"javax.crypto.AEADBadTagException", "BadPaddingException"},
  {"java.sql.SQLException", "Exception"},
  {"java.sql.SQLNonTransientException", "SQLException"},
  {"java.sql.SQLIntegrityConstraintViolationException", "SQLNonTransientException"},
};
#define N_EXC_CLASSES ((int)(sizeof exc_classes / sizeof exc_classes[0]))

/* index in exc_classes of a class given by full or simple name, or -1 */
static int exc_class_index(const char *name) {
  const char *s = simple_name(name);
  for (int i = 0; i < N_EXC_CLASSES; i++)
    if (!strcmp(simple_name(exc_classes[i].cls), s)) return i;
  return -1;
}

/* The superclass (simple name) of a class (simple name), NULL above Throwable. */
static const char *exc_parent(const char *simple) {
  int i = exc_class_index(simple);
  if (i >= 0) return exc_classes[i].parent;
  if (!strcmp(simple, "Object")) return NULL;
  return strstr(simple, "Error") ? "Error" : "RuntimeException";
}

bool rt_exc_matches(V e, const char *cls) {
  const char *want = simple_name(cls);
  if (!strcmp(want, "Throwable") || !strcmp(want, "Object")) return true;
  /* a thrown value that is not an exception: as Clojure wraps one */
  const char *have = rt_type(e) == T_EXC ? simple_name(((Exc *)e)->cls) : "RuntimeException";
  for (int depth = 0; have && depth < 32; depth++, have = exc_parent(have))
    if (!strcmp(want, have)) return true;
  return false;
}

/* A stable copy of an exception class name: the table's, or one interned
   for the life of the program. */
static const char *exc_class_intern(const char *name) {
  for (int i = 0; i < N_EXC_CLASSES; i++)
    if (!strcmp(exc_classes[i].cls, name)) return exc_classes[i].cls;
  static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
  static struct interned { struct interned *next; char name[]; } *names;
  pthread_mutex_lock(&lock);
  struct interned *n = names;
  while (n && strcmp(n->name, name)) n = n->next;
  if (!n) {
    n = malloc(sizeof *n + strlen(name) + 1);
    strcpy(n->name, name);
    n->next = names;
    names = n;
  }
  pthread_mutex_unlock(&lock);
  return n->name;
}

/* (exception-instance?* x cls): whether x is an exception of class cls (a
   string, full or simple name) or of a subclass. */
V rt_exc_instance_p(V e, V cls) {
  return BOOL(rt_type(e) == T_EXC && rt_exc_matches(e, rt_cstr(cls)));
}

/* (make-exception* cls msg cause): a new exception of class cls, a string
   holding a full class name ("java.io.IOException"); a simple name the
   runtime knows ("IOException") is completed. */
V rt_make_exception3(V cls, V msg, V cause) {
  const char *name = rt_cstr(cls);
  if (!strchr(name, '.')) { int i = exc_class_index(name); if (i >= 0) name = exc_classes[i].cls; }
  Exc *e = (Exc *)rt_make_exception(exc_class_intern(name), msg);
  e->cause = cause;
  return (V)e;
}

/* (exception-class* e): the full class name of an exception, as a string;
   nil for anything else. */
V rt_exc_class(V e) {
  return rt_type(e) == T_EXC ? rt_str_cstr(((Exc *)e)->cls) : NIL;
}

/* "class: message data" of a thrown value, as the JVM prints it. */
static void describe_exception(Buf *b, V e) {
  if (rt_type(e) == T_EXC) {
    Exc *x = (Exc *)e;
    buf_puts(b, x->cls);
    if (x->msg) { buf_puts(b, ": "); rt_print_to(b, x->msg, false); }
    if (x->data && !strcmp(x->cls, "clojure.lang.ExceptionInfo")) { buf_puts(b, " "); rt_print_to(b, x->data, true); }
  } else {
    buf_puts(b, "(thrown value) ");
    rt_print_to(b, e, true);
  }
}

static void print_uncaught(V e) {
  rt_flush_all();
  Buf b = {0};
  buf_puts(&b, "Exception in thread \"main\" ");
  describe_exception(&b, e);
  buf_putc(&b, '\n');
  fwrite(b.data, 1, b.len, stderr);
  free(b.data);
}

/* ------------------------------------------------------------- embedding

   A library built from Clojure code is called from a C host that owns main(),
   the threads and the stacks. Every exported function goes through
   rt_lib_call, which
   - serializes callers: the runtime is single-threaded, so one call runs at a
     time (a recursive lock, so a callback from Clojure into C may call back
     into the library);
   - initializes the runtime and the library's namespaces on first use;
   - makes the collector scan the stack from here down: values held by the
     host between calls are C values (numbers, copied strings), never V;
   - catches whatever the call throws and keeps its description for
     rt_lib_error. */

static pthread_mutex_t lib_init_lock = PTHREAD_MUTEX_INITIALIZER;
static enum { LIB_NEW, LIB_READY, LIB_FAILED } lib_state;
static char *lib_init_error;
static __thread char *lib_error;

static char *copy_buf(Buf *b) {
  char *s = malloc(b->len + 1);
  if (!s) abort();
  memcpy(s, b->data ? b->data : "", b->len);
  s[b->len] = 0;
  free(b->data);
  return s;
}

char *rt_describe_exception(V e) {
  Buf b = {0};
  describe_exception(&b, e);
  return copy_buf(&b);
}

/* Initializes the runtime and the library once; other threads wait. */
static void lib_init(void (*init)(void)) {
  if (__atomic_load_n(&lib_state, __ATOMIC_ACQUIRE) == LIB_READY) return;
  if (!init && __atomic_load_n(&runtime_ready, __ATOMIC_ACQUIRE)) return;   /* a callback */
  rt_blocking_enter();
  pthread_mutex_lock(&lib_init_lock);
  rt_blocking_leave();
  rt_handler h;
  rt_push_handler(&h);
  if (_setjmp(h.jb) == 0) {
    rt_init(0, NULL, NULL);
    if (lib_state == LIB_NEW && init) {
      lib_state = LIB_FAILED;           /* until init returns */
      init();
      __atomic_store_n(&lib_state, LIB_READY, __ATOMIC_RELEASE);
    } else if (lib_state == LIB_FAILED) {
      rt_error("java.lang.IllegalStateException", "library initialization failed: %s",
               lib_init_error ? lib_init_error : "(in progress)");
    }
    rt_pop_handler(&h);
    pthread_mutex_unlock(&lib_init_lock);
  } else {
    if (lib_state == LIB_FAILED && !lib_init_error) lib_init_error = rt_describe_exception(rt_exc);
    pthread_mutex_unlock(&lib_init_lock);
    rt_throw(rt_exc);
  }
}

/* An exported function of a library built from Clojure code: runs fn(arg)
   on the calling thread, which becomes a Clojure thread for the call.
   Calls from several threads run in parallel. Whatever fn throws is caught
   and described by rt_lib_error. */
bool __attribute__((noinline)) rt_lib_call(void (*fn)(void *), void *arg, void (*init)(void)) {
  volatile char marker = 0;
  /* entering from: a C thread (or one idle between calls); C code that
     Clojure code called (a blocking region); Clojure code itself */
  int state = rt_self ? __atomic_load_n(&rt_self->state, __ATOMIC_SEQ_CST) : RT_IDLE;
  bool foreign = state == RT_IDLE || state == RT_IDLE_GC;
  bool blocked = state == RT_BLOCKED || state == RT_BLOCKED_GC;
  if (foreign) rt_foreign_enter((void *)&marker);
  else if (blocked) rt_blocking_leave();
  rt_thread *t = rt_self;
  t->lib_depth++;
  free(lib_error);
  lib_error = NULL;
  volatile bool ok = true;
  rt_handler h;
  rt_push_handler(&h);
  if (_setjmp(h.jb) == 0) {
    lib_init(init);
    if (fn) fn(arg);
    rt_pop_handler(&h);
  } else {
    ok = false;
    lib_error = rt_describe_exception(rt_exc);
    rt_exc = NIL;
  }
  rt_flush_all();
  t->lib_depth--;
  if (foreign) rt_foreign_leave();
  else if (blocked) rt_blocking_enter();
  return ok;
}

/* Description of the exception thrown by this thread's last call into the
   library, or NULL if it returned normally. */
const char *rt_lib_error(void) { return lib_error; }

int32_t rt_lib_to_i32(V v) {
  int64_t n = rt_to_i64(v);
  if (n < INT32_MIN || n > INT32_MAX) {
    Buf b = {0};
    rt_print_to(&b, v, false);
    char *s = copy_buf(&b);
    char msg[128];
    snprintf(msg, sizeof msg, "Value out of range for int: %s", s);
    free(s);
    rt_error("java.lang.IllegalArgumentException", "%s", msg);
  }
  return (int32_t)n;
}

/* malloc'd copy of (str v); NULL for nil. */
char *rt_lib_to_cstr(V v) {
  if (v == NIL) return NULL;
  if (rt_type(v) != T_STRING) v = rt_str_n(1, &v);
  return strdup(rt_cstr(v));
}

void rt_throw(V e) {
  rt_exc = e;
  rt_handler *h = rt_handlers;
  if (!h) { print_uncaught(e); exit(1); }
  rt_handlers = h->prev;
  while (rt_out_depth > h->out_depth) rt_pop_out();
  rt_release_realizing(h->realizing);
  _longjmp(h->jb, 1);
}

void rt_error(const char *cls, const char *fmt, ...) {
  char tmp[1024];
  va_list ap;
  va_start(ap, fmt);
  vsnprintf(tmp, sizeof tmp, fmt, ap);
  va_end(ap);
  rt_throw(rt_make_exception(cls, rt_str_cstr(tmp)));
}

/* ------------------------------------------------------------- functions */

V rt_make_fn(FnCode code, const char *name, int nfree) {
  Fn *f = rt_alloc(sizeof(Fn) + sizeof(V) * (size_t)nfree);
  f->h.tag = T_FN; f->code = code; f->name = name; f->nfree = nfree;
  return (V)f;
}

const char *rt_type_name(V v) {
  static const char *names[T_NTYPES] = {
    "nil", "java.lang.Boolean", "java.lang.Boolean", "java.lang.Long", "java.lang.Double",
    "clojure.lang.Ratio", "java.lang.Character", "java.lang.String", "clojure.lang.Keyword",
    "clojure.lang.Symbol", "clojure.lang.PersistentList$EmptyList", "clojure.lang.PersistentList",
    "clojure.lang.LazySeq", "clojure.lang.Delay", "clojure.lang.PersistentVector", "VBuf",
    "clojure.lang.APersistentVector$Seq", "clojure.lang.APersistentVector$RSeq",
    "clojure.lang.PersistentArrayMap", "clojure.lang.PersistentHashMap", "HNode", "HColl",
    "clojure.lang.PersistentHashSet", "clojure.lang.AFunction", "clojure.lang.Atom",
    "clojure.lang.Volatile", "clojure.lang.ExceptionInfo", "java.util.regex.Pattern",
    "clojure.lang.Reduced", "[Ljava.lang.Object;", "cclojure.c.Pointer",
    "clojure.core$future_call$reify", "clojure.lang.Agent", "clojure.lang.Ref",
    "java.lang.StringBuilder", "clojure.lang.PersistentQueue", "[?", "java.io.Stream", "java.io.File", "java.util.regex.Matcher", "?", "java.util.UUID",
    "java.lang.Class", "?", "clojure.lang.PersistentArrayMap"};
  int t = rt_type(v);
  if (t == T_CONS && ((Cons *)v)->count < 0) return "clojure.lang.Cons";
  if (t == T_EXC) return ((Exc *)v)->cls;
  if (t == T_INSTANCE) return rt_instance_class(v);
  if (t == T_PARR) return rt_parr_sig(v);
  if (t == T_STREAM) return ((Stream *)v)->cls;
  if (t == T_HOBJ) return rt_cstr(((HObj *)v)->cls);
  return names[t];
}

V rt_type_of(V v) {
  if (v == NIL) return NIL;
  if (rt_type(v) == T_INSTANCE) return ((Instance *)v)->type;   /* = the type's var */
  return rt_symbol(NULL, rt_type_name(v));
}

void rt_arity_error(V f, int argc) {
  const char *name = (IS_OBJ(f) && f->tag == T_FN && ((Fn *)f)->name) ? ((Fn *)f)->name : "fn";
  rt_error("clojure.lang.ArityException", "Wrong number of args (%d) passed to: %s", argc, name);
}

V rt_call_other(V f, int argc, V *argv) {
  switch (rt_type(f)) {
  case T_INSTANCE:
    if (!rt_is_record(f)) {
      /* the callee owns argv (the shared argument buffer): copy it out */
      V *args = rt_alloc(sizeof(V) * (size_t)(argc ? argc : 1));
      for (int i = 0; i < argc; i++) { args[i] = argv[i]; argv[i] = NIL; }
      return rt_instance_invoke(f, argc, args);
    }
    break;
  case T_KEYWORD:
    if (argc == 1) return rt_get2(argv[0], f);
    if (argc == 2) return rt_get3(argv[0], f, argv[1]);
    break;
  case T_AMAP: case T_HMAP: case T_SET:
    if (argc == 1) return rt_get2(f, argv[0]);
    if (argc == 2) return rt_get3(f, argv[0], argv[1]);
    break;
  case T_VECTOR:
    if (argc == 1) return rt_nth2(f, argv[0]);
    break;
  case T_SYMBOL:
    if (argc == 1) return rt_get2(argv[0], f);
    if (argc == 2) return rt_get3(argv[0], f, argv[1]);
    break;
  default: {
    Buf b = {0};
    rt_print_to(&b, f, true);
    buf_putc(&b, 0);
    rt_error("java.lang.ClassCastException", "%s cannot be cast to clojure.lang.IFn: %s", rt_type_name(f), b.data);
  }
  }
  rt_error("clojure.lang.ArityException", "Wrong number of args (%d) passed to: %s", argc, rt_type_name(f));
}

V rt_list_from_array(int n, V *items) {
  V l = EMPTY_V;
  for (int i = n - 1; i >= 0; i--) {
    Cons *c = NEW(Cons, T_CONS);
    c->first = items[i]; c->rest = l; c->count = n - i;
    l = (V)c;
  }
  return n ? l : NIL;
}

V rt_apply_n(int argc, V *argv) {
  if (argc < 2) rt_error("clojure.lang.ArityException", "Wrong number of args (%d) passed to: apply", argc);
  V f = argv[0];
  int64_t fixed = argc - 2;
  V tail = argv[argc - 1];
  int64_t n = fixed;
  for (V s = rt_seq(tail); s; s = rt_next(s)) n++;
  V *args = rt_alloc(sizeof(V) * (size_t)(n ? n : 1));
  for (int64_t i = 0; i < fixed; i++) args[i] = argv[i + 1];
  int64_t i = fixed;
  for (V s = rt_seq(tail); s; s = rt_next(s)) args[i++] = rt_first(s);
  return rt_call(f, (int)n, args);
}

/* --------------------------------------------------------------- numbers */

V rt_from_i64(int64_t n) {
  if (n >= FIX_MIN && n <= FIX_MAX) return FIX(n);
  Long *l = NEW(Long, T_LONG);
  l->v = n;
  return (V)l;
}
V rt_from_double(double d) {
  Double *x = NEW(Double, T_DOUBLE);
  x->d = d;
  return (V)x;
}

static int64_t gcd64(int64_t a, int64_t b) {
  if (a < 0) a = -a;
  if (b < 0) b = -b;
  while (b) { int64_t t = a % b; a = b; b = t; }
  return a;
}
static V make_ratio(int64_t n, int64_t d) {
  if (d == 0) rt_error("java.lang.ArithmeticException", "Divide by zero");
  if (d < 0) { n = -n; d = -d; }
  int64_t g = gcd64(n, d);
  if (g > 1) { n /= g; d /= g; }
  if (d == 1) return rt_from_i64(n);
  Ratio *r = NEW(Ratio, T_RATIO);
  r->num = n; r->den = d;
  return (V)r;
}

static void not_number(V v) __attribute__((noreturn));
static void not_number(V v) {
  Buf b = {0};
  rt_print_to(&b, v, true);
  buf_putc(&b, 0);
  rt_error("java.lang.ClassCastException", "%s cannot be cast to java.lang.Number: %s", rt_type_name(v), b.data);
}

/* numeric category: 0 long, 1 ratio, 2 double */
static inline int ncat(V v) {
  if (IS_FIX(v)) return 0;
  switch (rt_type(v)) {
  case T_LONG: return 0;
  case T_RATIO: return 1;
  case T_DOUBLE: return 2;
  }
  not_number(v);
}

int64_t rt_to_i64(V v) {
  if (IS_FIX(v)) return FIXVAL(v);
  switch (rt_type(v)) {
  case T_LONG: return ((Long *)v)->v;
  case T_DOUBLE: return (int64_t)((Double *)v)->d;
  case T_RATIO: return ((Ratio *)v)->num / ((Ratio *)v)->den;
  case T_CHAR: return ((Char *)v)->cp;
  }
  not_number(v);
}
double rt_to_double(V v) {
  if (IS_FIX(v)) return (double)FIXVAL(v);
  switch (rt_type(v)) {
  case T_LONG: return (double)((Long *)v)->v;
  case T_DOUBLE: return ((Double *)v)->d;
  case T_RATIO: return (double)((Ratio *)v)->num / (double)((Ratio *)v)->den;
  }
  not_number(v);
}
static void ratio_parts(V v, int64_t *n, int64_t *d) {
  if (rt_type(v) == T_RATIO) { *n = ((Ratio *)v)->num; *d = ((Ratio *)v)->den; }
  else { *n = rt_to_i64(v); *d = 1; }
}
static void overflow(void) __attribute__((noreturn));
static void overflow(void) { rt_error("java.lang.ArithmeticException", "long overflow"); }

#define CHK(e) do { if (e) overflow(); } while (0)

V rt_add_slow(V a, V b) {
  int c = ncat(a) > ncat(b) ? ncat(a) : ncat(b);
  if (c == 2) return rt_from_double(rt_to_double(a) + rt_to_double(b));
  if (c == 0) { int64_t r; CHK(__builtin_add_overflow(rt_to_i64(a), rt_to_i64(b), &r)); return rt_from_i64(r); }
  int64_t an, ad, bn, bd, x, y, n, d;
  ratio_parts(a, &an, &ad); ratio_parts(b, &bn, &bd);
  CHK(__builtin_mul_overflow(an, bd, &x)); CHK(__builtin_mul_overflow(bn, ad, &y));
  CHK(__builtin_add_overflow(x, y, &n)); CHK(__builtin_mul_overflow(ad, bd, &d));
  return make_ratio(n, d);
}
V rt_neg(V a) {
  switch (ncat(a)) {
  case 2: return rt_from_double(-rt_to_double(a));
  case 1: return make_ratio(-((Ratio *)a)->num, ((Ratio *)a)->den);
  default: { int64_t v = rt_to_i64(a); CHK(v == INT64_MIN); return rt_from_i64(-v); }
  }
}
V rt_sub_slow(V a, V b) {
  int c = ncat(a) > ncat(b) ? ncat(a) : ncat(b);
  if (c == 2) return rt_from_double(rt_to_double(a) - rt_to_double(b));
  if (c == 0) { int64_t r; CHK(__builtin_sub_overflow(rt_to_i64(a), rt_to_i64(b), &r)); return rt_from_i64(r); }
  return rt_add_slow(a, rt_neg(b));
}
V rt_mul(V a, V b) {
  int c = ncat(a) > ncat(b) ? ncat(a) : ncat(b);
  if (c == 2) return rt_from_double(rt_to_double(a) * rt_to_double(b));
  if (c == 0) { int64_t r; CHK(__builtin_mul_overflow(rt_to_i64(a), rt_to_i64(b), &r)); return rt_from_i64(r); }
  int64_t an, ad, bn, bd, n, d;
  ratio_parts(a, &an, &ad); ratio_parts(b, &bn, &bd);
  int64_t g1 = gcd64(an, bd), g2 = gcd64(bn, ad);
  if (g1 > 1) { an /= g1; bd /= g1; }
  if (g2 > 1) { bn /= g2; ad /= g2; }
  CHK(__builtin_mul_overflow(an, bn, &n)); CHK(__builtin_mul_overflow(ad, bd, &d));
  return make_ratio(n, d);
}
V rt_div(V a, V b) {
  int c = ncat(a) > ncat(b) ? ncat(a) : ncat(b);
  if (c == 2) {
    double y = rt_to_double(b);
    if (y == 0.0 && ncat(b) != 2) rt_error("java.lang.ArithmeticException", "Divide by zero");
    return rt_from_double(rt_to_double(a) / y);
  }
  int64_t an, ad, bn, bd, n, d;
  ratio_parts(a, &an, &ad); ratio_parts(b, &bn, &bd);
  if (bn == 0) rt_error("java.lang.ArithmeticException", "Divide by zero");
  CHK(__builtin_mul_overflow(an, bd, &n)); CHK(__builtin_mul_overflow(ad, bn, &d));
  return make_ratio(n, d);
}

int rt_numcmp_slow(V a, V b) {
  int c = ncat(a) > ncat(b) ? ncat(a) : ncat(b);
  if (c == 0) { int64_t x = rt_to_i64(a), y = rt_to_i64(b); return (x > y) - (x < y); }
  if (c == 1) {
    int64_t an, ad, bn, bd;
    ratio_parts(a, &an, &ad); ratio_parts(b, &bn, &bd);
    __int128 x = (__int128)an * bd, y = (__int128)bn * ad;
    return (x > y) - (x < y);
  }
  double x = rt_to_double(a), y = rt_to_double(b);
  return (x > y) - (x < y);
}
V rt_numeq(V a, V b) {
  if (ncat(a) == 2 || ncat(b) == 2) return BOOL(rt_to_double(a) == rt_to_double(b));
  return BOOL(rt_numcmp(a, b) == 0);
}

#define ARITY_ATLEAST(n, k, name) \
  if ((n) < (k)) rt_error("clojure.lang.ArityException", "Wrong number of args (%d) passed to: clojure.core/" name, n)

V rt_add_n(int n, V *a) { V r = FIX(0); for (int i = 0; i < n; i++) r = rt_add(r, a[i]); if (n == 1) ncat(a[0]); return r; }
V rt_mul_n(int n, V *a) { V r = FIX(1); for (int i = 0; i < n; i++) r = rt_mul(r, a[i]); return r; }
V rt_sub_n(int n, V *a) {
  ARITY_ATLEAST(n, 1, "-");
  if (n == 1) return rt_neg(a[0]);
  V r = a[0];
  for (int i = 1; i < n; i++) r = rt_sub(r, a[i]);
  return r;
}
V rt_div_n(int n, V *a) {
  ARITY_ATLEAST(n, 1, "/");
  if (n == 1) return rt_div(FIX(1), a[0]);
  V r = a[0];
  for (int i = 1; i < n; i++) r = rt_div(r, a[i]);
  return r;
}
#define CMP_N(fname, op, nm)                                          \
  V fname(int n, V *a) {                                              \
    ARITY_ATLEAST(n, 1, nm);                                          \
    if (n == 1) { ncat(a[0]); return TRUE_V; }                        \
    for (int i = 0; i + 1 < n; i++)                                   \
      if (!(rt_numcmp(a[i], a[i + 1]) op 0)) return FALSE_V;          \
    return TRUE_V;                                                    \
  }
CMP_N(rt_lt_n, <, "<")
CMP_N(rt_gt_n, >, ">")
CMP_N(rt_lte_n, <=, "<=")
CMP_N(rt_gte_n, >=, ">=")
V rt_numeq_n(int n, V *a) {
  ARITY_ATLEAST(n, 1, "==");
  for (int i = 0; i + 1 < n; i++) if (!TRUTHY(rt_numeq(a[i], a[i + 1]))) return FALSE_V;
  return TRUE_V;
}
V rt_max_n(int n, V *a) {
  ARITY_ATLEAST(n, 1, "max");
  V r = a[0];
  for (int i = 1; i < n; i++) {
    if (ncat(a[i]) == 2 && isnan(rt_to_double(a[i]))) return a[i];
    if (rt_numcmp(a[i], r) > 0) r = a[i];
  }
  return r;
}
V rt_min_n(int n, V *a) {
  ARITY_ATLEAST(n, 1, "min");
  V r = a[0];
  for (int i = 1; i < n; i++) {
    if (ncat(a[i]) == 2 && isnan(rt_to_double(a[i]))) return a[i];
    if (rt_numcmp(a[i], r) < 0) r = a[i];
  }
  return r;
}

static void need_int(V a, const char *op) {
  if (ncat(a) != 0) rt_error("java.lang.IllegalArgumentException", "%s requires integer arguments", op);
}
V rt_quot(V a, V b) {
  if (ncat(a) == 2 || ncat(b) == 2) {
    double y = rt_to_double(b);
    if (y == 0) rt_error("java.lang.ArithmeticException", "Divide by zero");
    return rt_from_double(trunc(rt_to_double(a) / y));
  }
  need_int(a, "quot"); need_int(b, "quot");
  int64_t y = rt_to_i64(b);
  if (y == 0) rt_error("java.lang.ArithmeticException", "Divide by zero");
  int64_t x = rt_to_i64(a);
  if (x == INT64_MIN && y == -1) overflow();
  return rt_from_i64(x / y);
}
V rt_rem(V a, V b) {
  if (ncat(a) == 2 || ncat(b) == 2) {
    double y = rt_to_double(b);
    if (y == 0) rt_error("java.lang.ArithmeticException", "Divide by zero");
    return rt_from_double(fmod(rt_to_double(a), y));
  }
  need_int(a, "rem"); need_int(b, "rem");
  int64_t y = rt_to_i64(b);
  if (y == 0) rt_error("java.lang.ArithmeticException", "Divide by zero");
  if (y == -1) return FIX(0);
  return rt_from_i64(rt_to_i64(a) % y);
}
V rt_mod(V a, V b) {
  if (ncat(a) == 2 || ncat(b) == 2) {
    double x = rt_to_double(a), y = rt_to_double(b);
    if (y == 0) rt_error("java.lang.ArithmeticException", "Divide by zero");
    double m = fmod(x, y);
    if (m != 0 && ((m < 0) != (y < 0))) m += y;
    return rt_from_double(m);
  }
  need_int(a, "mod"); need_int(b, "mod");
  int64_t y = rt_to_i64(b);
  if (y == 0) rt_error("java.lang.ArithmeticException", "Divide by zero");
  if (y == -1) return FIX(0);
  int64_t m = rt_to_i64(a) % y;
  if (m != 0 && ((m < 0) != (y < 0))) m += y;
  return rt_from_i64(m);
}
V rt_zero_p(V a) { return BOOL(rt_numcmp(a, FIX(0)) == 0 && !(ncat(a) == 2 && isnan(rt_to_double(a)))); }
V rt_pos_p(V a) { return BOOL(rt_numcmp(a, FIX(0)) > 0); }
V rt_neg_p(V a) { return BOOL(rt_numcmp(a, FIX(0)) < 0); }
V rt_even_p(V a) {
  if (ncat(a) != 0) rt_error("java.lang.IllegalArgumentException", "Argument must be an integer");
  return BOOL((rt_to_i64(a) & 1) == 0);
}
V rt_odd_p(V a) { return BOOL(!TRUTHY(rt_even_p(a))); }
V rt_abs(V a) { return rt_numcmp(a, FIX(0)) < 0 ? rt_neg(a) : a; }
V rt_number_p(V a) { int t = rt_type(a); return BOOL(t == T_LONG || t == T_DOUBLE || t == T_RATIO); }
V rt_integer_p(V a) { return BOOL(rt_type(a) == T_LONG); }
V rt_double_p(V a) { return BOOL(rt_type(a) == T_DOUBLE); }
V rt_ratio_p(V a) { return BOOL(rt_type(a) == T_RATIO); }
V rt_rational_p(V a) { return BOOL(rt_type(a) == T_RATIO || rt_type(a) == T_LONG); }
V rt_nan_p(V a) { return BOOL(isnan(rt_to_double(a))); }
V rt_to_long(V a) {
  if (rt_type(a) == T_DOUBLE) {
    double d = ((Double *)a)->d;
    if (isnan(d)) return FIX(0);
    if (d >= 9.2233720368547758e18) return rt_from_i64(INT64_MAX);
    if (d <= -9.2233720368547758e18) return rt_from_i64(INT64_MIN);
  }
  if (rt_type(a) == T_CHAR) return FIX(((Char *)a)->cp);
  return rt_from_i64(rt_to_i64(a));
}
V rt_to_dbl(V a) { return rt_type(a) == T_DOUBLE ? a : rt_from_double(rt_to_double(a)); }
V rt_numerator(V a) { int64_t n, d; ratio_parts(a, &n, &d); return rt_from_i64(n); }
V rt_denominator(V a) { int64_t n, d; ratio_parts(a, &n, &d); return rt_from_i64(d); }

static int64_t bits(V a) {
  if (ncat(a) != 0) rt_error("java.lang.IllegalArgumentException", "bit operation not supported for: %s", rt_type_name(a));
  return rt_to_i64(a);
}
V rt_bit_and(V a, V b) { return rt_from_i64(bits(a) & bits(b)); }
V rt_bit_or(V a, V b) { return rt_from_i64(bits(a) | bits(b)); }
V rt_bit_xor(V a, V b) { return rt_from_i64(bits(a) ^ bits(b)); }
V rt_bit_not(V a) { return rt_from_i64(~bits(a)); }
V rt_bit_shl(V a, V b) { return rt_from_i64((int64_t)((uint64_t)bits(a) << (bits(b) & 63))); }
V rt_bit_shr(V a, V b) { return rt_from_i64(bits(a) >> (bits(b) & 63)); }
V rt_ubit_shr(V a, V b) { return rt_from_i64((int64_t)((uint64_t)bits(a) >> (bits(b) & 63))); }
V rt_bit_test(V a, V b) { return BOOL((bits(a) >> (bits(b) & 63)) & 1); }

V rt_rand0(void) { return rt_from_double(erand48(rt_self->rand_state)); }
V rt_rand1(V n) { return rt_from_double(erand48(rt_self->rand_state) * rt_to_double(n)); }
V rt_rand_int(V n) { return rt_from_i64((int64_t)(erand48(rt_self->rand_state) * rt_to_double(n))); }

V rt_math1(V which, V x) {
  double d = rt_to_double(x), r;
  switch (FIXVAL(which)) {
  case 0: r = sqrt(d); break;
  case 1: r = floor(d); break;
  case 2: r = ceil(d); break;
  case 3: r = sin(d); break;
  case 4: r = cos(d); break;
  case 5: r = tan(d); break;
  case 6: r = exp(d); break;
  case 7: r = log(d); break;
  case 8: r = log10(d); break;
  case 9: r = fabs(d); break;
  case 10: r = atan(d); break;
  case 11: r = asin(d); break;
  case 12: r = acos(d); break;
  case 13: r = cbrt(d); break;
  case 14: r = rint(d); break;
  case 15: r = (d > 0) - (d < 0); break;
  default: r = d;
  }
  return rt_from_double(r);
}
V rt_math_pow(V a, V b) { return rt_from_double(pow(rt_to_double(a), rt_to_double(b))); }
V rt_math_atan2(V a, V b) { return rt_from_double(atan2(rt_to_double(a), rt_to_double(b))); }
V rt_math_round(V a) {
  if (ncat(a) == 0) return a;
  return rt_from_i64((int64_t)floor(rt_to_double(a) + 0.5));
}

static bool parse_i64(const char *s, int64_t *out) {
  if (!*s) return false;
  const char *p = s;
  if (*p == '+' || *p == '-') p++;
  if (!*p) return false;
  for (const char *q = p; *q; q++) if (*q < '0' || *q > '9') return false;
  char *end;
  errno = 0;
  long long v = strtoll(s, &end, 10);
  if (*end || errno == ERANGE) return false;
  *out = v;
  return true;
}
static bool parse_dbl(const char *s, double *out) {
  if (!*s) return false;
  for (const char *q = s; *q; q++)
    if (!strchr("0123456789+-.eE", *q) && strncmp(q, "Infinity", 8) && strncmp(q, "NaN", 3)) return false;
  char *end;
  double d = strtod(s, &end);
  if (*end) return false;
  *out = d;
  return true;
}
V rt_parse_long(V s) {
  if (rt_type(s) != T_STRING) rt_error("java.lang.IllegalArgumentException", "Expected string, got %s", rt_type_name(s));
  int64_t v;
  return parse_i64(rt_cstr(s), &v) ? rt_from_i64(v) : NIL;
}
V rt_parse_double(V s) {
  if (rt_type(s) != T_STRING) rt_error("java.lang.IllegalArgumentException", "Expected string, got %s", rt_type_name(s));
  double d;
  return parse_dbl(rt_cstr(s), &d) ? rt_from_double(d) : NIL;
}
V rt_parse_int_strict(V s) {
  int64_t v;
  if (rt_type(s) != T_STRING || !parse_i64(rt_cstr(s), &v))
    rt_error("java.lang.NumberFormatException", "For input string: \"%s\"", rt_type(s) == T_STRING ? rt_cstr(s) : "?");
  return rt_from_i64(v);
}
V rt_parse_double_strict(V s) {
  double d;
  const char *c = rt_type(s) == T_STRING ? rt_cstr(s) : "?";
  while (*c == ' ') c++;
  if (rt_type(s) != T_STRING || !parse_dbl(c, &d))
    rt_error("java.lang.NumberFormatException", "For input string: \"%s\"", rt_type(s) == T_STRING ? rt_cstr(s) : "?");
  return rt_from_double(d);
}

/* --------------------------------------------------- equality and hashing */

static bool is_sequential(V v) {
  switch (rt_type(v)) {
  case T_EMPTY: case T_CONS: case T_LAZY: case T_VECTOR: case T_VSEQ: case T_RSEQ: case T_QUEUE: return true;
  }
  return false;
}
static bool is_map(V v) { int t = rt_type(v); return t == T_AMAP || t == T_HMAP; }

bool rt_equiv(V a, V b) {
  if (a == b) return true;
  int ta = rt_type(a), tb = rt_type(b);
  if (ta == T_NIL || tb == T_NIL) return false;
  switch (ta) {
  case T_LONG:
    return tb == T_LONG && rt_to_i64(a) == rt_to_i64(b);
  case T_DOUBLE:
    return tb == T_DOUBLE && ((Double *)a)->d == ((Double *)b)->d;
  case T_RATIO:
    return tb == T_RATIO && ((Ratio *)a)->num == ((Ratio *)b)->num && ((Ratio *)a)->den == ((Ratio *)b)->den;
  case T_CHAR:
    return tb == T_CHAR && ((Char *)a)->cp == ((Char *)b)->cp;
  case T_FILE:
    return tb == T_FILE && rt_equiv(((File *)a)->path, ((File *)b)->path);
  case T_UUID:
    return tb == T_UUID && ((Uuid *)a)->msb == ((Uuid *)b)->msb && ((Uuid *)a)->lsb == ((Uuid *)b)->lsb;
  case T_INSTANCE:
    return rt_instance_equiv(a, b);
  case T_HOBJ:
    return tb == T_HOBJ && rt_equiv(((HObj *)a)->cls, ((HObj *)b)->cls) && rt_equiv(((HObj *)a)->payload, ((HObj *)b)->payload);
  case T_STRING:
    return tb == T_STRING && ((Str *)a)->len == ((Str *)b)->len &&
           !memcmp(((Str *)a)->data, ((Str *)b)->data, (size_t)((Str *)a)->len);
  case T_KEYWORD: case T_SYMBOL:
    return ta == tb && rt_equiv(((Named *)a)->ns, ((Named *)b)->ns) && rt_equiv(((Named *)a)->name, ((Named *)b)->name);
  case T_SET: {
    if (tb != T_SET || rt_count_c(a) != rt_count_c(b)) return false;
    for (V s = rt_seq(a); s; s = rt_next(s))
      if (!TRUTHY(rt_contains_p(b, rt_first(s)))) return false;
    return true;
  }
  case T_AMAP: case T_HMAP: {
    if (!is_map(b) || rt_count_c(a) != rt_count_c(b)) return false;
    static Obj sentinel = {T_FALSE, 1};
    for (V s = rt_seq(a); s; s = rt_next(s)) {
      V e = rt_first(s);
      V bv = rt_get3(b, rt_key(e), (V)&sentinel);
      if (bv == (V)&sentinel || !rt_equiv(rt_val(e), bv)) return false;
    }
    return true;
  }
  case T_POINTER:
    return tb == T_POINTER && ((Pointer *)a)->p == ((Pointer *)b)->p;
  case T_EXC: case T_FN: case T_ATOM: case T_VOLATILE: case T_REGEX: case T_MATCHER: case T_DELAY:
    return false;
  }
  if (is_sequential(a)) {
    if (!is_sequential(b)) return false;
    if (ta == T_VECTOR && tb == T_VECTOR) {
      Vector *x = (Vector *)a, *y = (Vector *)b;
      if (x->count != y->count) return false;
      for (int64_t i = 0; i < x->count; i++)
        if (!rt_equiv(x->buf->items[i], y->buf->items[i])) return false;
      return true;
    }
    V sa = rt_seq(a), sb = rt_seq(b);
    while (sa && sb) {
      if (!rt_equiv(rt_first(sa), rt_first(sb))) return false;
      sa = rt_next(sa); sb = rt_next(sb);
    }
    return sa == NIL && sb == NIL;
  }
  return false;
}

V rt_eq_n(int n, V *a) {
  ARITY_ATLEAST(n, 1, "=");
  for (int i = 0; i + 1 < n; i++) if (!rt_equiv(a[i], a[i + 1])) return FALSE_V;
  return TRUE_V;
}
V rt_not_eq_n(int n, V *a) { return BOOL(!TRUTHY(rt_eq_n(n, a))); }

static uint32_t mix64(uint64_t x) {
  x ^= x >> 33; x *= 0xff51afd7ed558ccdull; x ^= x >> 33; x *= 0xc4ceb9fe1a85ec53ull; x ^= x >> 33;
  return (uint32_t)x;
}
static uint32_t hash_bytes(const char *s, int64_t n) {
  uint32_t h = 2166136261u;
  for (int64_t i = 0; i < n; i++) { h ^= (uint8_t)s[i]; h *= 16777619u; }
  return h;
}

uint32_t rt_hash32(V v) {
  switch (rt_type(v)) {
  case T_NIL: return 0;
  case T_TRUE: return 1231;
  case T_FALSE: return 1237;
  case T_LONG: return mix64((uint64_t)rt_to_i64(v));
  case T_DOUBLE: {
    double d = ((Double *)v)->d;
    if (d == 0) d = 0;  /* -0.0 */
    uint64_t u; memcpy(&u, &d, 8);
    return mix64(u ^ 0x5bd1e995u);
  }
  case T_RATIO: return mix64((uint64_t)((Ratio *)v)->num * 31 + (uint64_t)((Ratio *)v)->den);
  case T_CHAR: return mix64(((Char *)v)->cp + 0x10000u);
  case T_POINTER: return mix64((uint64_t)(uintptr_t)((Pointer *)v)->p ^ 0x9e3779b9u);
  case T_FILE: return rt_hash32(((File *)v)->path) ^ 1234321u;
  case T_HOBJ: return rt_hash32(((HObj *)v)->payload) * 31u + rt_hash32(((HObj *)v)->cls);
  case T_INSTANCE:
    if (rt_is_record(v)) return rt_hash32(rt_record_map(v)) * 31u + rt_hash32(((TypeObj *)((Instance *)v)->type)->name);
    return mix64((uint64_t)(uintptr_t)v);
  case T_TYPE: case T_PROTOCOL: return mix64((uint64_t)(uintptr_t)v);
  case T_UUID: {  /* UUID.hashCode */
    uint64_t x = (uint64_t)(((Uuid *)v)->msb ^ ((Uuid *)v)->lsb);
    return (uint32_t)(x >> 32) ^ (uint32_t)x;
  }
  case T_STRING: {
    if (v->aux) return v->aux;
    uint32_t h = hash_bytes(((Str *)v)->data, ((Str *)v)->len);
    if (!h) h = 1;
    v->aux = h;
    return h;
  }
  case T_KEYWORD: case T_SYMBOL: {
    if (v->aux) return v->aux;
    uint32_t h = rt_hash32(((Named *)v)->name) * 31 + rt_hash32(((Named *)v)->ns);
    h += v->tag == T_KEYWORD ? 0x9e3779b9u : 0;
    if (!h) h = 1;
    v->aux = h;
    return h;
  }
  case T_AMAP: case T_HMAP: {
    uint32_t h = 0;
    for (V s = rt_seq(v); s; s = rt_next(s)) {
      V e = rt_first(s);
      h += rt_hash32(rt_key(e)) ^ rt_hash32(rt_val(e));
    }
    return h;
  }
  case T_SET: {
    uint32_t h = 0;
    for (V s = rt_seq(v); s; s = rt_next(s)) h += rt_hash32(rt_first(s));
    return h;
  }
  }
  if (is_sequential(v)) {
    uint32_t h = 1;
    for (V s = rt_seq(v); s; s = rt_next(s)) h = 31 * h + rt_hash32(rt_first(s));
    return h;
  }
  return mix64((uint64_t)(uintptr_t)v);
}
V rt_hash(V v) { return FIX((int32_t)rt_hash32(v)); }

/* ---------------------------------------------------------- comparison */

static int cmp_str(V a, V b) {
  Str *x = (Str *)a, *y = (Str *)b;
  int64_t n = x->len < y->len ? x->len : y->len;
  int c = memcmp(x->data, y->data, (size_t)n);
  if (c) return c < 0 ? -1 : 1;
  return (x->len > y->len) - (x->len < y->len);
}

int rt_compare_c(V a, V b) {
  if (a == b) return 0;
  if (a == NIL) return -1;
  if (b == NIL) return 1;
  int ta = rt_type(a), tb = rt_type(b);
  if ((ta == T_LONG || ta == T_DOUBLE || ta == T_RATIO) && (tb == T_LONG || tb == T_DOUBLE || tb == T_RATIO))
    return rt_numcmp(a, b);
  if (ta == T_STRING && tb == T_STRING) return cmp_str(a, b);
  if ((ta == T_KEYWORD || ta == T_SYMBOL) && ta == tb) {
    Named *x = (Named *)a, *y = (Named *)b;
    if (x->ns != y->ns) {
      if (!x->ns) return -1;
      if (!y->ns) return 1;
      int c = cmp_str(x->ns, y->ns);
      if (c) return c;
    }
    return cmp_str(x->name, y->name);
  }
  if (ta == T_CHAR && tb == T_CHAR) {
    uint32_t x = ((Char *)a)->cp, y = ((Char *)b)->cp;
    return (x > y) - (x < y);
  }
  if ((ta == T_TRUE || ta == T_FALSE) && (tb == T_TRUE || tb == T_FALSE)) return (ta == T_TRUE) - (tb == T_TRUE);
  if (ta == T_VECTOR && tb == T_VECTOR) {
    Vector *x = (Vector *)a, *y = (Vector *)b;
    if (x->count != y->count) return x->count < y->count ? -1 : 1;
    for (int64_t i = 0; i < x->count; i++) {
      int c = rt_compare_c(x->buf->items[i], y->buf->items[i]);
      if (c) return c;
    }
    return 0;
  }
  if (ta == T_UUID && tb == T_UUID) {
    Uuid *x = (Uuid *)a, *y = (Uuid *)b;
    if (x->msb != y->msb) return x->msb < y->msb ? -1 : 1;
    return (x->lsb > y->lsb) - (x->lsb < y->lsb);
  }
  if (ta == T_HOBJ && tb == T_HOBJ && rt_equiv(((HObj *)a)->cls, ((HObj *)b)->cls)) {
    V cmp = rt_hobj_opt(((HObj *)a)->cls, rt_keyword(NULL, "compare"));
    if (cmp) { V args[2] = {a, b}; return (int)rt_to_i64(rt_call(cmp, 2, args)); }
    return rt_compare_c(((HObj *)a)->payload, ((HObj *)b)->payload);
  }
  if (ta == T_HOBJ && tb == T_HOBJ)
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class %s", rt_type_name(b), rt_type_name(a));
  rt_error("java.lang.ClassCastException", "%s cannot be cast to java.lang.Comparable", rt_type_name(ta == tb ? a : b));
}

/* --- java.util.UUID */
#if defined(__APPLE__)
#include <sys/random.h>
#endif
void rt_secure_random(void *buf, size_t n) {
  unsigned char *p = buf;
  while (n) {
    size_t k = n < 256 ? n : 256;
    if (getentropy(p, k) != 0) rt_error("java.lang.RuntimeException", "no secure random source: %s", strerror(errno));
    p += k; n -= k;
  }
}
V rt_uuid_new(int64_t msb, int64_t lsb) {
  Uuid *u = NEW(Uuid, T_UUID);
  u->msb = msb; u->lsb = lsb;
  return (V)u;
}
V rt_uuid(V msb, V lsb) { return rt_uuid_new(rt_to_i64(msb), rt_to_i64(lsb)); }
static Uuid *as_uuid(V u) {
  if (rt_type(u) != T_UUID)
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.util.UUID", rt_type_name(u));
  return (Uuid *)u;
}
V rt_uuid_msb(V u) { return rt_from_i64(as_uuid(u)->msb); }
V rt_uuid_lsb(V u) { return rt_from_i64(as_uuid(u)->lsb); }
V rt_uuid_p(V x) { return BOOL(rt_type(x) == T_UUID); }
static V uuid_from_bytes(unsigned char b[16], int version) {
  b[6] = (unsigned char)((b[6] & 0x0f) | (version << 4));
  b[8] = (unsigned char)((b[8] & 0x3f) | 0x80);
  uint64_t m = 0, l = 0;
  for (int i = 0; i < 8; i++) m = (m << 8) | b[i];
  for (int i = 8; i < 16; i++) l = (l << 8) | b[i];
  return rt_uuid_new((int64_t)m, (int64_t)l);
}
V rt_random_uuid(void) {
  unsigned char b[16];
  rt_secure_random(b, 16);
  return uuid_from_bytes(b, 4);
}
void rt_uuid_md5(const unsigned char *data, size_t n, unsigned char out[16]);
V rt_name_uuid(V bytes) {
  unsigned char d[16];
  if (rt_type(bytes) != T_PARR || bytes->aux != PA_BYTE)
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class [B", rt_type_name(bytes));
  rt_uuid_md5(((PArr *)bytes)->data, (size_t)((PArr *)bytes)->n, d);
  return uuid_from_bytes(d, 3);
}
void rt_uuid_text(V u, char out[37]) {
  Uuid *x = as_uuid(u);
  uint64_t m = (uint64_t)x->msb, l = (uint64_t)x->lsb;
  snprintf(out, 37, "%08llx-%04llx-%04llx-%04llx-%012llx",
           (unsigned long long)(m >> 32), (unsigned long long)((m >> 16) & 0xffff),
           (unsigned long long)(m & 0xffff), (unsigned long long)(l >> 48),
           (unsigned long long)(l & 0xffffffffffffULL));
}
/* Long.parseLong(s, begin, end, 16): ok is false where it throws */
static int64_t uuid_part(const char *s, int64_t b, int64_t e, bool *ok) {
  if (b >= e) { *ok = false; return 0; }
  bool neg = false;
  if (s[b] == '-' || s[b] == '+') { neg = s[b] == '-'; b++; if (b >= e) { *ok = false; return 0; } }
  uint64_t v = 0, lim = neg ? (uint64_t)1 << 63 : ((uint64_t)1 << 63) - 1;
  for (int64_t i = b; i < e; i++) {
    int c = (unsigned char)s[i], d;
    if (c >= '0' && c <= '9') d = c - '0';
    else if (c >= 'a' && c <= 'f') d = c - 'a' + 10;
    else if (c >= 'A' && c <= 'F') d = c - 'A' + 10;
    else { *ok = false; return 0; }
    if (v > (lim - (uint64_t)d) / 16) { *ok = false; return 0; }
    v = v * 16 + (uint64_t)d;
  }
  return neg ? (int64_t)(0 - v) : (int64_t)v;
}
/* UUID.fromString; NULL where it throws, with the message in *why */
static V uuid_parse(V sv, const char **why) {
  if (rt_type(sv) != T_STRING) { *why = NULL; return NULL; }
  Str *s = (Str *)sv;
  const char *p = s->data;
  int64_t n = s->len;
  if (n > 36) { *why = "UUID string too large"; return NULL; }
  int64_t d[5]; int nd = 0;
  for (int64_t i = 0; i < n; i++) if (p[i] == '-') { if (nd == 5) break; d[nd++] = i; }
  *why = "Invalid UUID string: ";
  if (nd != 4) return NULL;
  bool ok = true;
  uint64_t m = (uint64_t)uuid_part(p, 0, d[0], &ok) & 0xffffffffULL;
  m = (m << 16) | ((uint64_t)uuid_part(p, d[0] + 1, d[1], &ok) & 0xffff);
  m = (m << 16) | ((uint64_t)uuid_part(p, d[1] + 1, d[2], &ok) & 0xffff);
  uint64_t l = ((uint64_t)uuid_part(p, d[2] + 1, d[3], &ok) & 0xffff) << 48;
  l |= (uint64_t)uuid_part(p, d[3] + 1, n, &ok) & 0xffffffffffffULL;
  if (!ok) { *why = "Error at index"; return NULL; }
  return rt_uuid_new((int64_t)m, (int64_t)l);
}
V rt_parse_uuid(V s) {
  const char *why;
  V u = uuid_parse(s, &why);
  if (!u && s == NIL) rt_error("java.lang.NullPointerException", "Cannot invoke \"String.length()\" because \"name\" is null");
  if (!u && rt_type(s) != T_STRING)
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.lang.String", rt_type_name(s));
  return u ? u : NIL;
}
V rt_uuid_from_string(V s) {
  const char *why;
  V u = uuid_parse(s, &why);
  if (u) return u;
  if (rt_type(s) != T_STRING) rt_error("java.lang.NullPointerException", "Cannot invoke \"String.length()\" because \"name\" is null");
  if (why[0] == 'I') rt_error("java.lang.IllegalArgumentException", "Invalid UUID string: %s", rt_cstr(s));
  if (why[0] == 'E') rt_error("java.lang.NumberFormatException", "Error parsing UUID string: %s", rt_cstr(s));
  rt_error("java.lang.IllegalArgumentException", "%s", why);
  return NIL;
}

/* --- host objects */
V rt_hobj_new(V cls, V payload) {
  HObj *o = NEW(HObj, T_HOBJ);
  o->cls = cls; o->payload = payload;
  return (V)o;
}
V rt_hobj_class(V x) { return rt_type(x) == T_HOBJ ? ((HObj *)x)->cls : NIL; }
V rt_hobj_payload(V x) {
  if (rt_type(x) != T_HOBJ) rt_error("java.lang.ClassCastException", "%s is not a host object", rt_type_name(x));
  return ((HObj *)x)->payload;
}
#define HOBJ_MAX 128
static V hobj_classes[HOBJ_MAX], hobj_opts[HOBJ_MAX];
static int hobj_n;
static pthread_mutex_t hobj_lock = PTHREAD_MUTEX_INITIALIZER;
V rt_hobj_register(V cls, V opts) {
  pthread_mutex_lock(&hobj_lock);
  if (!hobj_n) { rt_gc_add_root(hobj_classes, sizeof hobj_classes); rt_gc_add_root(hobj_opts, sizeof hobj_opts); }
  int i;
  for (i = 0; i < hobj_n; i++) if (rt_equiv(hobj_classes[i], cls)) break;
  if (i == HOBJ_MAX) { pthread_mutex_unlock(&hobj_lock); rt_error("java.lang.IllegalStateException", "too many host classes"); }
  hobj_classes[i] = cls; hobj_opts[i] = opts;
  if (i == hobj_n) hobj_n++;
  pthread_mutex_unlock(&hobj_lock);
  return cls;
}
V rt_hobj_opt(V cls, V key) {
  for (int i = 0; i < hobj_n; i++) if (rt_equiv(hobj_classes[i], cls)) return rt_get2(hobj_opts[i], key);
  return NIL;
}
V rt_compare(V a, V b) { return FIX(rt_compare_c(a, b)); }

/* Comparator semantics of clojure fns: number result, or boolean "less than". */
int rt_fn_compare(V f, V a, V b) {
  if (f == NIL) return rt_compare_c(a, b);
  V args[2] = {a, b};
  V r = rt_call(f, 2, args);
  int t = rt_type(r);
  if (t == T_TRUE) return -1;
  if (t == T_FALSE || t == T_NIL) {
    V args2[2] = {b, a};
    return TRUTHY(rt_call(f, 2, args2)) ? 1 : 0;
  }
  int64_t c = rt_to_i64(r);
  return (c > 0) - (c < 0);
}

/* ------------------------------------------------------------ predicates */

V rt_string_p(V v) { return BOOL(rt_type(v) == T_STRING); }
V rt_keyword_p(V v) { return BOOL(rt_type(v) == T_KEYWORD); }
V rt_symbol_p(V v) { return BOOL(rt_type(v) == T_SYMBOL); }
V rt_char_p(V v) { return BOOL(rt_type(v) == T_CHAR); }
V rt_boolean_p(V v) { return BOOL(v == TRUE_V || v == FALSE_V); }
V rt_fn_p(V v) { return BOOL(rt_type(v) == T_FN); }
V rt_ifn_p(V v) {
  int t = rt_type(v);
  return BOOL(t == T_FN || t == T_KEYWORD || t == T_SYMBOL || t == T_AMAP || t == T_HMAP || t == T_SET || t == T_VECTOR);
}
V rt_map_p(V v) { return BOOL(is_map(v) || rt_is_record(v)); }
V rt_vector_p(V v) { return BOOL(rt_type(v) == T_VECTOR); }
V rt_list_p(V v) { int t = rt_type(v); return BOOL(t == T_EMPTY || (t == T_CONS && ((Cons *)v)->count > 0)); }
V rt_seq_p(V v) {
  int t = rt_type(v);
  return BOOL(t == T_EMPTY || t == T_CONS || t == T_LAZY || t == T_VSEQ || t == T_RSEQ);
}
V rt_set_p(V v) { return BOOL(rt_type(v) == T_SET); }
V rt_coll_p(V v) { return BOOL(is_sequential(v) || is_map(v) || rt_is_record(v) || rt_type(v) == T_SET); }
V rt_sequential_p(V v) { return BOOL(is_sequential(v)); }
V rt_associative_p(V v) { return BOOL(is_map(v) || rt_is_record(v) || rt_type(v) == T_VECTOR); }
V rt_counted_p(V v) {
  int t = rt_type(v);
  return BOOL(t == T_VECTOR || is_map(v) || rt_is_record(v) || t == T_SET || t == T_EMPTY || t == T_QUEUE ||
              (t == T_CONS && ((Cons *)v)->count > 0));
}
V rt_seqable_p(V v) {
  int t = rt_type(v);
  return BOOL(t == T_NIL || t == T_STRING || t == T_ARRAY || t == T_PARR || TRUTHY(rt_coll_p(v)));
}
V rt_atom_p(V v) { return BOOL(rt_type(v) == T_ATOM); }

V rt_current_time_millis(void) {
  struct timespec ts;
  clock_gettime(CLOCK_REALTIME, &ts);
  return rt_from_i64((int64_t)ts.tv_sec * 1000 + ts.tv_nsec / 1000000);
}
V rt_nano_time(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return rt_from_i64((int64_t)ts.tv_sec * 1000000000 + ts.tv_nsec);
}
V rt_system_exit(V code) { rt_exit((int)rt_to_i64(code)); }
V rt_getenv(V name) {
  const char *v = getenv(rt_cstr(name));
  return v ? rt_str_cstr(v) : NIL;
}
V rt_sleep(V ms) { return rt_thread_sleep(ms); }
V rt_command_line(void) { return rt_command_line_args; }

V rt_floor_div(V a, V b) {
  int64_t x = rt_to_i64(a), y = rt_to_i64(b);
  if (y == 0) rt_error("java.lang.ArithmeticException", "/ by zero");
  int64_t q = x / y;
  if ((x % y != 0) && ((x < 0) != (y < 0))) q--;
  return rt_from_i64(q);
}
