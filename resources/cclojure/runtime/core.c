/* core.c - startup, exceptions, function calls, numbers, equality, hashing. */
#define RT_SELF_FRESH          /* attaches or detaches threads: rt_self read anew each time */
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
#if defined(RT_DEBUG) && defined(__has_include)
#if __has_include(<execinfo.h>)
#include <execinfo.h>
#define HAVE_BACKTRACE
#endif
#endif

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

#ifdef RT_DEBUG
/* Calls out(arg, text) with a line for each of a thread's frames, as the JVM
   prints a stack trace; calls from the same line in a row are one line. After
   `lines` of them come only the outermost `last` frames, or with last = 0
   none, nor are then more than 10000 frames looked at (an exception is made
   often, deep in a recursion too). Allocates nothing: a crash may have left
   the heap locked. */
static void frames_text(const rt_frame *f, long lines, long last, void (*out)(void *, const char *), void *arg) {
  long depth = 0, i = 0, n = 0;
  if (last) for (const rt_frame *g = f; g; g = g->prev) depth++;
  while (f) {
    if (last ? n == lines && depth - i > last : n == lines || i >= 10000) {
      if (!last) { out(arg, "\t...\n"); return; }
      char s[64];
      snprintf(s, sizeof s, "\t... %ld more\n", depth - i - last);
      out(arg, s);
      for (; depth - i > last; i++) f = f->prev;
    }
    n++;
    const rt_frame *g = f;
    long same = 0;
    for (; g && g->name == f->name && g->line == f->line && (last || i < 10000); g = g->prev) { same++; i++; }
    char s[512], at[160];
    if (!f->file) snprintf(at, sizeof at, "native");
    else if (!f->line) snprintf(at, sizeof at, "%.150s", f->file);
    else snprintf(at, sizeof at, "%.140s:%d", f->file, f->line);
    if (same > 1) snprintf(s, sizeof s, "\tat %.240s (%s), %ld times\n", f->name, at, same);
    else snprintf(s, sizeof s, "\tat %.240s (%s)\n", f->name, at);
    out(arg, s);
    f = g;
  }
}
static void frames_err(void *unused, const char *s) { (void)unused; write_err(s); }
static void frames_buf(void *b, const char *s) { buf_puts(b, s); }

static V frames_here(void) {
  if (!rt_self || !rt_self->frames) return NIL;
  Buf b = {0};
  frames_text(rt_self->frames, 100, 0, frames_buf, &b);
  V s = rt_str_cstr(b.data);
  free(b.data);
  return s;
}

__attribute__((used)) void cclj_stack(void) {
  if (rt_self) frames_text(rt_self->frames, 1000, 10, frames_err, NULL);
}
__attribute__((used)) void cclj_p(V v) {
  Buf b = {0};
  rt_print_to(&b, v, true);
  buf_putc(&b, '\n');
  fwrite(b.data, 1, b.len, stderr);
  free(b.data);
}

static void thread_name_err(void) {
  if (!rt_self) write_err("a thread not running Clojure code");
  else if (rt_self->id == 0) write_err("thread \"main\"");
  else { char n[48]; snprintf(n, sizeof n, "thread \"Thread-%d\"", rt_self->id - 1); write_err(n); }
}

/* What was running when the process crashed, and then the crash itself,
   for a core dump or the system's report. */
static void crash_report(int sig, siginfo_t *si) {
  static volatile sig_atomic_t crashed;
  if (!__sync_bool_compare_and_swap(&crashed, 0, 1)) {       /* in here, or on another thread */
    signal(sig, SIG_DFL);
    raise(sig);
    return;
  }
  char s[160];
  const char *what = sig == SIGSEGV ? "segmentation fault" : sig == SIGBUS ? "bus error" : sig == SIGABRT ? "aborted"
                   : sig == SIGILL ? "illegal instruction" : sig == SIGFPE ? "arithmetic fault" : "trap";
  if (sig == SIGSEGV || sig == SIGBUS) snprintf(s, sizeof s, "cclj: %s at address %p in ", what, si->si_addr);
  else snprintf(s, sizeof s, "cclj: %s in ", what);
  write_err(s);
  thread_name_err();
  write_err("\nClojure stack:\n");
  if (rt_self && rt_self->frames) frames_text(rt_self->frames, 60, 10, frames_err, NULL);
  else write_err("\t(none)\n");
#ifdef HAVE_BACKTRACE
  void *pc[64];
  int n = backtrace(pc, 64);
  write_err("C stack:\n");
  backtrace_symbols_fd(pc, n, 2);
#endif
  signal(sig, SIG_DFL);
  raise(sig);
}
#endif

static void on_fault(int sig, siginfo_t *si, void *ctx) {
  (void)ctx;
  char *a = (char *)si->si_addr;
  rt_thread *t = rt_self;
#ifdef RT_DEBUG
  if (sig != SIGSEGV && sig != SIGBUS) { crash_report(sig, si); return; }
#endif
  fflush(stdout);
  if (t && t->stack_size && a < t->stack_bottom && a >= t->stack_bottom - t->stack_size - (16 << 20)) {
    write_err("Exception in thread \"");
    if (t->id == 0) write_err("main");
    else { char n[32]; snprintf(n, sizeof n, "Thread-%d", t->id - 1); write_err(n); }
    write_err("\" java.lang.StackOverflowError\n");
#ifdef RT_DEBUG
    frames_text(t->frames, 60, 10, frames_err, NULL);
#endif
  } else {
#ifdef RT_DEBUG
    crash_report(sig, si);
    return;
#endif
    write_err(sig == SIGBUS ? "cclj: bus error\n" : "cclj: segmentation fault\n");
  }
  _exit(1);
}

/* A --sanitize build. Leaks are not errors: the collector frees what it
   allocates. ASAN_OPTIONS and UBSAN_OPTIONS add to these. */
#ifdef RT_ASAN
__attribute__((used, visibility("default"))) const char *__asan_default_options(void) {
  return "detect_leaks=0";
}
__attribute__((used, visibility("default"))) const char *__ubsan_default_options(void) {
  return "print_stacktrace=1";
}
#endif

/* Each thread handles a stack overflow on its own alternate signal stack.
   With AddressSanitizer, the one it gives each thread: it unmaps the signal
   stack a thread has when the thread ends, whatever installed it. */
void rt_install_altstack(rt_thread *t) {
#ifdef RT_ASAN
  (void)t;
  return;
#endif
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
#ifdef RT_DEBUG
  static const int more[] = {SIGABRT, SIGILL, SIGFPE, SIGTRAP};
  for (int i = 0; i < 4; i++) sigaction(more[i], &sa, NULL);
#endif
}

#ifdef RT_DEBUG
/* In a C program that uses a library: only the signals it leaves alone. */
static void install_lib_fault_handler(void) {
  static const int sigs[] = {SIGSEGV, SIGBUS, SIGABRT, SIGILL, SIGFPE, SIGTRAP};
  struct sigaction sa, old;
  memset(&sa, 0, sizeof sa);
  sa.sa_sigaction = on_fault;
  sa.sa_flags = SA_SIGINFO | SA_ONSTACK;
  for (int i = 0; i < 6; i++)
    if (!sigaction(sigs[i], NULL, &old) && !(old.sa_flags & SA_SIGINFO) && old.sa_handler == SIG_DFL) sigaction(sigs[i], &sa, NULL);
}
#endif

/* ------------------------------------------------------- exit signals */

/* SIGINT (Ctrl+C), SIGTERM and SIGHUP end an executable as they end a JVM:
   the shutdown hooks run (Runtime.addShutdownHook), then the process exits
   with 128 + the signal. They are blocked in every thread (the mask is set
   before the program's thread starts, and threads inherit it; a child process
   clears it before exec) and taken by one thread waiting for them. A second
   signal while the hooks run ends the process at once. A signal the process
   started out ignoring (nohup, a background job) stays ignored. */
static volatile sig_atomic_t rt_started;      /* the runtime is up: hooks can run */
static int exit_signal;

static void *exit_runner(void *unused) {
  (void)unused;
  rt_foreign_enter(__builtin_frame_address(0));  /* a Clojure thread, to run the hooks */
  rt_exit(128 + exit_signal);
  return NULL;
}

static void *exit_signal_thread(void *arg) {
  sigset_t set = *(sigset_t *)arg;
  bool exiting = false;
  for (;;) {
    int sig;
    if (sigwait(&set, &sig)) continue;
    if (exiting) { write_err("cclj: exiting now, not waiting for the shutdown hooks\n"); _exit(128 + sig); }
    if (!rt_started) _exit(128 + sig);
    exiting = true;
    exit_signal = sig;
    pthread_attr_t a;
    pthread_attr_init(&a);
    pthread_attr_setstacksize(&a, 8 << 20);
    pthread_attr_setdetachstate(&a, PTHREAD_CREATE_DETACHED);
    pthread_t t;
    if (pthread_create(&t, &a, exit_runner, NULL)) _exit(128 + sig);
  }
  return NULL;
}

static void install_exit_signals(void) {
  static sigset_t set;
  static const int sigs[] = {SIGINT, SIGTERM, SIGHUP};
  sigemptyset(&set);
  for (int i = 0; i < 3; i++) {
    struct sigaction old;
    if (!sigaction(sigs[i], NULL, &old) && old.sa_handler != SIG_IGN) sigaddset(&set, sigs[i]);
  }
  pthread_sigmask(SIG_BLOCK, &set, NULL);
  pthread_t t;
  if (pthread_create(&t, NULL, exit_signal_thread, &set) == 0) pthread_detach(t);
  else pthread_sigmask(SIG_UNBLOCK, &set, NULL);        /* no one to take them: as before */
}

static void *program_thread(void *unused) {
  (void)unused;
  rt_thread *t = rt_thread_attach(__builtin_frame_address(0));
  t->stack_size = (size_t)(start.stack_hi - start.stack_lo);
  install_fault_handler();
  rt_init(start.argc, start.argv, __builtin_frame_address(0));
  rt_started = 1;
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
static void foreign_exit(void *t) { rt_self_set(t); rt_thread_detach(); }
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
  install_exit_signals();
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

/* false when another thread is already exiting */
static bool run_shutdown_hooks(void) {
  pthread_mutex_lock(&hooks_lock);
  bool again = shutting_down;
  shutting_down = true;
  V hooks = shutdown_hooks;
  shutdown_hooks = NIL;
  pthread_mutex_unlock(&hooks_lock);
  if (again) return false;
  if (hooks == NIL || !rt_self) return true;
  V threads = NIL;
  for (V s = rt_seq(hooks); s; s = rt_next(s)) {
    V t = rt_thread_new(rt_deref(rt_first(s)));
    rt_thread_set_daemon(t, TRUE_V);
    rt_thread_start(t);
    threads = rt_cons(t, threads);
  }
  for (V s = threads; s; s = rt_next(s)) rt_thread_join1(rt_first(s));
  return true;
}

/* As the JVM's: the first exit's status is the process's; one called while
   it runs (the main program ending while a signal's exit runs the hooks)
   waits for the process to end. */
void rt_exit(int code) {
  if (!run_shutdown_hooks()) {
    if (rt_self) rt_blocking_enter();
    for (;;) pause();
  }
  rt_flush_all();
  exit(code);
}

V rt_start_time_ms(void) { return rt_from_i64(start_ms); }

/* ------------------------------------------------------------ exceptions */

V rt_ex_info3(V msg, V data, V cause) {
  Exc *e = NEW(Exc, T_EXC);
  e->msg = msg; e->data = data ? data : rt_hash_map_n(0, NULL); e->cause = cause;
  e->cls = "clojure.lang.ExceptionInfo";
#ifdef RT_DEBUG
  e->trace = frames_here();
#endif
  return (V)e;
}
V rt_ex_info(V msg, V data) { return rt_ex_info3(msg, data, NIL); }

V rt_make_exception(const char *cls, V msg) {
  Exc *e = NEW(Exc, T_EXC);
  e->msg = msg; e->data = NIL; e->cause = NIL; e->cls = cls;
#ifdef RT_DEBUG
  e->trace = frames_here();
#endif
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
  {"java.util.IllegalFormatException", "IllegalArgumentException"},
  {"java.util.IllegalFormatConversionException", "IllegalFormatException"},
  {"java.util.MissingFormatArgumentException", "IllegalFormatException"},
  {"java.util.UnknownFormatConversionException", "IllegalFormatException"},
  {"java.lang.VirtualMachineError", "Error"},
  {"java.lang.StackOverflowError", "VirtualMachineError"},
  {"java.lang.OutOfMemoryError", "VirtualMachineError"},
  {"java.lang.InternalError", "VirtualMachineError"},
  {"java.lang.UnknownError", "VirtualMachineError"},
  {"java.lang.LinkageError", "Error"},
  {"java.lang.AssertionError", "Error"},
  {"java.io.IOException", "Exception"},
  {"java.io.EOFException", "IOException"},
  {"javax.imageio.IIOException", "IOException"},
  {"java.awt.FontFormatException", "Exception"},
  {"java.io.FileNotFoundException", "IOException"},
  {"java.io.UnsupportedEncodingException", "IOException"},
  {"java.io.InterruptedIOException", "IOException"},
  {"java.io.UncheckedIOException", "RuntimeException"},
  {"java.util.zip.ZipException", "IOException"},
  {"java.io.SyncFailedException", "IOException"},
  {"java.util.zip.DataFormatException", "Exception"},
  {"java.nio.BufferUnderflowException", "RuntimeException"},
  {"java.nio.BufferOverflowException", "RuntimeException"},
  {"java.lang.IllegalAccessError", "Error"},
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
  {"java.net.BindException", "SocketException"},
  {"java.net.NoRouteToHostException", "SocketException"},
  {"java.net.ProtocolException", "IOException"},
  {"javax.net.ssl.SSLException", "IOException"},
  {"javax.net.ssl.SSLHandshakeException", "SSLException"},
  {"javax.naming.NamingException", "Exception"},
  {"javax.naming.NameNotFoundException", "NamingException"},
  {"javax.naming.CommunicationException", "NamingException"},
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
  {"java.security.KeyStoreException", "GeneralSecurityException"},
  {"java.security.UnrecoverableKeyException", "GeneralSecurityException"},
  {"java.security.cert.CertificateException", "GeneralSecurityException"},
  {"java.security.InvalidAlgorithmParameterException", "GeneralSecurityException"},
  {"java.security.InvalidParameterException", "IllegalArgumentException"},
  {"javax.crypto.AEADBadTagException", "BadPaddingException"},
  {"javax.crypto.IllegalBlockSizeException", "GeneralSecurityException"},
  {"javax.crypto.NoSuchPaddingException", "GeneralSecurityException"},
  {"java.sql.SQLException", "Exception"},
  {"java.sql.SQLNonTransientException", "SQLException"},
  {"java.sql.SQLIntegrityConstraintViolationException", "SQLNonTransientException"},
  {"java.sql.SQLTransientException", "SQLException"},
  {"java.sql.SQLTransientConnectionException", "SQLTransientException"},
  {"java.sql.SQLTimeoutException", "SQLTransientException"},
  {"java.sql.SQLTransactionRollbackException", "SQLTransientException"},
  {"java.sql.SQLNonTransientConnectionException", "SQLNonTransientException"},
  {"java.sql.SQLSyntaxErrorException", "SQLNonTransientException"},
  {"java.sql.SQLFeatureNotSupportedException", "SQLNonTransientException"},
  {"org.sqlite.SQLiteException", "SQLException"},         /* sqlite-jdbc's, as limestone's SQLite host throws it */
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
void rt_exc_text(Buf *b, V e) {
  if (rt_type(e) == T_EXC) {
    Exc *x = (Exc *)e;
    buf_puts(b, x->cls);
    if (x->msg) { buf_puts(b, ": "); rt_print_plain(b, x->msg, false); }
    if (x->data && !strcmp(x->cls, "clojure.lang.ExceptionInfo")) { buf_puts(b, " "); rt_print_to(b, x->data, true); }
  } else {
    buf_puts(b, "(thrown value) ");
    rt_print_to(b, e, true);
  }
}

V rt_exc_trace(V e) {
#ifdef RT_DEBUG
  if (rt_type(e) == T_EXC) return ((Exc *)e)->trace;
#endif
  (void)e;
  return NIL;
}

static void exc_report(Buf *b, V e) {
  rt_exc_text(b, e);
#ifdef RT_DEBUG
  for (int causes = 0; rt_type(e) == T_EXC; causes++) {
    buf_putc(b, '\n');
    if (((Exc *)e)->trace) buf_puts(b, rt_cstr(((Exc *)e)->trace));
    if (b->data[b->len - 1] == '\n') b->len--;              /* the caller ends the line */
    e = ((Exc *)e)->cause;
    if (e == NIL || causes == 20) break;
    buf_puts(b, "\nCaused by: ");
    rt_exc_text(b, e);
  }
#endif
}

static void print_uncaught(V e) {
  static __thread bool printing;
  if (printing) rt_print_table(NIL);     /* a print-method threw in here */
  printing = true;
  rt_flush_all();
  Buf b = {0};
  buf_puts(&b, "Exception in thread \"main\" ");
  exc_report(&b, e);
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
  rt_exc_text(&b, e);
  return copy_buf(&b);
}

char *rt_report_exception(V e) {
  Buf b = {0};
  exc_report(&b, e);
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
#ifdef RT_DEBUG
    install_lib_fault_handler();
#endif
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
    if (lib_state == LIB_FAILED && !lib_init_error) lib_init_error = rt_report_exception(rt_exc);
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
    lib_error = rt_report_exception(rt_exc);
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
    rt_print_plain(&b, v, false);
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
  rt_self->bindings = h->bindings; rt_self->binding_stack = h->binding_stack;
#ifdef RT_DEBUG
  rt_self->frames = h->frames;
#endif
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

V rt_make_fn_at(void *mem, FnCode code, const char *name, int nfree) {
  Fn *f = mem;
  memset(f, 0, RT_FN_AT_SIZE(nfree));
  f->h.tag = T_FN; f->code = code; f->name = name; f->nfree = nfree;
  return (V)f;
}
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
    "java.lang.StringBuilder", "clojure.lang.PersistentQueue", "[?", "java.io.Stream", "java.io.File", "java.util.regex.Matcher", "?", "java.util.UUID", "clojure.lang.Var",
    "java.lang.Class", "?", "clojure.lang.PersistentArrayMap", "clojure.lang.BigInt", "java.math.BigDecimal", "?"};
  int t = rt_type(v);
  if (t == T_CONS && ((Cons *)v)->count < 0) return "clojure.lang.Cons";
  if (t == T_BIG && v->aux == BIG_JAVA) return "java.math.BigInteger";
  if (t == T_EXC) return ((Exc *)v)->cls;
  if (t == T_INSTANCE) return rt_instance_class(v);
  if (t == T_VECTOR && v->aux == RT_MAP_ENTRY) return "clojure.lang.MapEntry";
  if (t == T_PARR) return rt_parr_sig(v);
  if (t == T_STREAM) return ((Stream *)v)->cls;
  if (t == T_HOBJ) return rt_cstr(((HObj *)v)->cls);
  if (t == T_TRANSIENT) {
    Transient *x = (Transient *)v;
    return x->kind != TR_COLL ? "clojure.lang.PersistentVector$TransientVector"
         : rt_type(x->coll) == T_SET ? "clojure.lang.PersistentHashSet$TransientHashSet"
         : rt_type(x->coll) == T_AMAP ? "clojure.lang.PersistentArrayMap$TransientArrayMap"
                                      : "clojure.lang.PersistentHashMap$TransientHashMap";
  }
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
    if (rt_imethod(f, IM_invoke)) {
      /* the callee owns argv (the shared argument buffer): copy it out */
      V *args = rt_alloc(sizeof(V) * (size_t)(argc ? argc : 1));
      for (int i = 0; i < argc; i++) { args[i] = argv[i]; argv[i] = NIL; }
      return rt_instance_invoke(f, argc, args);
    }
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class clojure.lang.IFn", rt_type_name(f));
  case T_VAR:
    return rt_call(rt_var_get(f), argc, argv);
  case T_KEYWORD:
    if (argc == 1) return rt_get2(argv[0], f);
    if (argc == 2) return rt_get3(argv[0], f, argv[1]);
    break;
  case T_AMAP: case T_HMAP: case T_SET:
    if (argc == 1) return rt_get2(f, argv[0]);
    if (argc == 2) return rt_get3(f, argv[0], argv[1]);
    break;
  case T_TRANSIENT:
    if (((Transient *)f)->kind != TR_VECTOR) {
      if (argc == 1) return rt_get2(f, argv[0]);
      if (argc == 2) return rt_get3(f, argv[0], argv[1]);
      break;
    }                                             /* fall through */
  case T_VECTOR:
    if (argc == 1) return rt_nth2(f, argv[0]);
    break;
  case T_SYMBOL:
    if (argc == 1) return rt_get2(argv[0], f);
    if (argc == 2) return rt_get3(argv[0], f, argv[1]);
    break;
  default: {
    Buf b = {0};
    rt_print_plain(&b, f, true);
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

/* how many items c has, if walking it runs no code (no lazy seq to
   realize), else -1 */
static int64_t known_len(V c) {
  switch (rt_type(c)) {
  case T_NIL: case T_EMPTY: return 0;
  case T_VECTOR: return ((Vector *)c)->count;
  case T_CONS: return ((Cons *)c)->count > 0 ? ((Cons *)c)->count : -1;     /* a list */
  case T_VSEQ: return ((VSeq *)c)->more == NIL ? ((VSeq *)c)->end - ((VSeq *)c)->i : -1;
  }
  return -1;
}
/* apply's arguments: the `fixed` ones, then tail's items; their count in *n */
static V *apply_args(int64_t fixed, V *fx, V tail, int64_t *n) {
  int64_t k = known_len(tail);
  if (k >= 0) k += fixed;
  else {
    k = fixed;
    for (RtCur q = rt_cur_of(tail); rt_cur_more(&q); rt_cur_step(&q)) k++;
  }
  V *args = rt_alloc(sizeof(V) * (size_t)(k ? k : 1));
  for (int64_t i = 0; i < fixed; i++) args[i] = fx[i];
  int64_t i = fixed;
  for (RtCur q = rt_cur_of(tail); rt_cur_more(&q); rt_cur_step(&q)) args[i++] = rt_cur_get(&q);
  *n = k;
  return args;
}
V rt_apply_n(int argc, V *argv) {
  if (argc < 2) rt_error("clojure.lang.ArityException", "Wrong number of args (%d) passed to: apply", argc);
  int64_t n;
  V *args = apply_args(argc - 2, argv + 1, argv[argc - 1], &n);
  return rt_call(argv[0], (int)n, args);
}
V rt_apply_tail(V f, int argc, V *argv) {
  if (argc < 1) rt_error("clojure.lang.ArityException", "Wrong number of args (%d) passed to: apply", argc + 1);
  int64_t fixed = argc - 1, k = known_len(argv[fixed]), n;
  V *args;
  if (k >= 0) {                     /* nothing runs that could reuse argv, the shared buffer */
    n = fixed + k;
    args = rt_alloc(sizeof(V) * (size_t)(n ? n : 1));
    for (int64_t i = 0; i < fixed; i++) args[i] = argv[i];
    int64_t i = fixed;
    for (RtCur q = rt_cur_of(argv[fixed]); rt_cur_more(&q); rt_cur_step(&q)) args[i++] = rt_cur_get(&q);
  } else {                          /* realizing the seq may: argv copied first */
    V *saved = rt_alloc(sizeof(V) * (size_t)argc);
    for (int i = 0; i < argc; i++) saved[i] = argv[i];
    args = apply_args(fixed, saved, saved[fixed], &n);
  }
  for (int i = 0; i < argc; i++) argv[i] = NIL;
  RT_MUSTTAIL return rt_tailcall(f, (int)n, args);
}

/* --------------------------------------------------------------- numbers */

V rt_from_i64(int64_t n) {
  if (n >= FIX_MIN && n <= FIX_MAX) return FIX(n);
  Long *l = NEW_LEAF(Long, T_LONG);
  l->v = n;
  return (V)l;
}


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
  case 15: r = d > 0 ? 1 : d < 0 ? -1 : d; break;     /* -0.0 and NaN as they are */
  default: r = d;
  }
  return rt_from_double(r);
}
V rt_math_pow(V a, V b) { return rt_from_double(pow(rt_to_double(a), rt_to_double(b))); }
V rt_math_atan2(V a, V b) { return rt_from_double(atan2(rt_to_double(a), rt_to_double(b))); }
V rt_math_round(V a) {
  if (rt_type(a) == T_LONG) return a;
  double d = rt_to_double(a), f = floor(d);
  if (isnan(d)) return FIX(0);
  if (d - f >= 0.5) f += 1;                /* not floor(d + 0.5): that sum rounds */
  if (f >= 9223372036854775807.0) return rt_from_i64(INT64_MAX);
  if (f <= -9223372036854775808.0) return rt_from_i64(INT64_MIN);
  return rt_from_i64((int64_t)f);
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
  const char *word = s + (*s == '+' || *s == '-');
  if (strcmp(word, "Infinity") && strcmp(word, "NaN"))
    for (const char *q = s; *q; q++)
      if (!strchr("0123456789+-.eE", *q)) return false;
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
  case T_INSTANCE: return (rt_iflags(v) & IF_SEQUENTIAL) != 0;
  }
  return false;
}
static bool is_map(V v) { int t = rt_type(v); return t == T_AMAP || t == T_HMAP; }

/* = of map a and b: b a map (a deftype one only if it holds itself equal
   to maps, MapEquivalence, as on the JVM) with the same entries */
bool rt_map_equiv(V a, V b) {
  int64_t fb = rt_iflags(b);
  if (!(is_map(b) || (fb & IF_MAPEQUIV) || ((fb & IF_JMAP) && !(fb & IF_MAP)))) return false;
  if (rt_count_c(a) != rt_count_c(b)) return false;
  static Obj sentinel = {T_FALSE, 0, 1};
  for (V s = rt_seq(a); s; s = rt_next(s)) {
    V e = rt_first(s);
    V bv = rt_get3(b, rt_key(e), (V)&sentinel);
    if (bv == (V)&sentinel || !rt_equiv(rt_val(e), bv)) return false;
  }
  return true;
}
bool rt_set_equiv(V a, V b) {
  if (!(rt_type(b) == T_SET || (rt_iflags(b) & (IF_SET | IF_JSET)))) return false;
  if (rt_count_c(a) != rt_count_c(b)) return false;
  for (V s = rt_seq(a); s; s = rt_next(s))
    if (!TRUTHY(rt_contains_p(b, rt_first(s)))) return false;
  return true;
}
bool rt_seq_equiv(V a, V b) {
  if (!is_sequential(b)) return false;
  V sa = rt_seq(a), sb = rt_seq(b);
  while (sa && sb) {
    if (!rt_equiv(rt_first(sa), rt_first(sb))) return false;
    sa = rt_next(sa); sb = rt_next(sb);
  }
  return sa == NIL && sb == NIL;
}

bool rt_equiv(V a, V b) {
  if (a == b) return true;
  int ta = rt_type(a), tb = rt_type(b);
  if (ta == T_NIL || tb == T_NIL) return false;
  switch (ta) {
  case T_LONG:
    if (tb == T_LONG) return rt_to_i64(a) == rt_to_i64(b);
    return tb == T_BIG && rt_num_equiv(a, b);
  case T_DOUBLE:
    return tb == T_DOUBLE && ((Double *)a)->d == ((Double *)b)->d;
  case T_RATIO: case T_BIG: case T_DEC:
    return rt_is_num(b) && rt_num_equiv(a, b);
  case T_CHAR:
    return tb == T_CHAR && ((Char *)a)->cp == ((Char *)b)->cp;
  case T_FILE:
    return tb == T_FILE && rt_equiv(((File *)a)->path, ((File *)b)->path);
  case T_UUID:
    return tb == T_UUID && ((Uuid *)a)->msb == ((Uuid *)b)->msb && ((Uuid *)a)->lsb == ((Uuid *)b)->lsb;
  case T_VAR:
    return tb == T_VAR && ((Var *)a)->cell == ((Var *)b)->cell;
  case T_INSTANCE:
    return rt_instance_equiv(a, b);
  case T_HOBJ:
    return tb == T_HOBJ && rt_equiv(((HObj *)a)->cls, ((HObj *)b)->cls) && rt_equiv(((HObj *)a)->payload, ((HObj *)b)->payload);
  case T_STRING:
    return tb == T_STRING && ((Str *)a)->len == ((Str *)b)->len &&
           !memcmp(((Str *)a)->data, ((Str *)b)->data, (size_t)((Str *)a)->len);
  case T_KEYWORD: case T_SYMBOL:
    return ta == tb && rt_equiv(((Named *)a)->ns, ((Named *)b)->ns) && rt_equiv(((Named *)a)->name, ((Named *)b)->name);
  case T_SET: return rt_set_equiv(a, b);
  case T_AMAP: case T_HMAP: return rt_map_equiv(a, b);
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
        if (!rt_equiv(rt_vec_nth(a, i), rt_vec_nth(b, i))) return false;
      return true;
    }
    return rt_seq_equiv(a, b);
  }
  return false;
}

V rt_eq_n(int n, V *a) {
  ARITY_ATLEAST(n, 1, "=");
  for (int i = 0; i + 1 < n; i++) if (!rt_equiv(a[i], a[i + 1])) return FALSE_V;
  return TRUE_V;
}
V rt_not_eq_n(int n, V *a) { return BOOL(!TRUTHY(rt_eq_n(n, a))); }

/* Hash values are Clojure's: clojure.lang.Murmur3 over Java's hash codes.
   Programs store and share them (a key's partition, say), and the order of
   hash maps and sets follows from them. */
static inline uint32_t rotl(uint32_t x, int n) { return x << n | x >> (32 - n); }
static inline uint32_t mix_k1(uint32_t k) { return rotl(k * 0xcc9e2d51u, 15) * 0x1b873593u; }
static inline uint32_t mix_h1(uint32_t h, uint32_t k) { return rotl(h ^ k, 13) * 5 + 0xe6546b64u; }
static inline uint32_t fmix(uint32_t h, uint32_t len) {
  h ^= len;
  h ^= h >> 16; h *= 0x85ebca6bu; h ^= h >> 13; h *= 0xc2b2ae35u;
  return h ^ h >> 16;
}
static uint32_t murmur_int(uint32_t x) { return x ? fmix(mix_h1(0, mix_k1(x)), 4) : 0; }
static uint32_t murmur_long(int64_t x) {
  return x ? fmix(mix_h1(mix_h1(0, mix_k1((uint32_t)x)), mix_k1((uint32_t)((uint64_t)x >> 32))), 8) : 0;
}
/* Murmur3.mixCollHash: the end of every collection's hash */
uint32_t rt_mix_coll(uint32_t h, uint32_t n) { return fmix(mix_h1(0, mix_k1(h)), n); }
V rt_mix_collection_hash(V h, V n) { return FIX((int32_t)rt_mix_coll((uint32_t)rt_to_i64(h), (uint32_t)rt_to_i64(n))); }
static uint32_t combine(uint32_t seed, uint32_t h) {
  return seed ^ (h + 0x9e3779b9u + (seed << 6) + (uint32_t)((int32_t)seed >> 2));
}
V rt_hash_combine(V a, V b) { return FIX((int32_t)combine((uint32_t)rt_to_i64(a), rt_java_hash32(b))); }
static uint32_t fold64(uint64_t x) { return (uint32_t)(x ^ x >> 32); }
static uint32_t ptr_hash(V v) { return (uint32_t)(((uint64_t)(uintptr_t)v * 0x9E3779B97F4A7C15u) >> 33); }

/* the UTF-16 units of a string's bytes at *p: one, or two in *second */
static inline uint32_t next_unit(const unsigned char **p, uint32_t *second) {
  uint32_t c = *(*p)++;
  *second = 0;
  if (c < 0x80) return c;
  int extra = c >= 0xF0 ? 3 : c >= 0xE0 ? 2 : 1;
  c &= 0x3Fu >> extra;
  while (extra--) c = c << 6 | (*(*p)++ & 0x3Fu);
  if (c < 0x10000) return c;
  *second = 0xDC00 + ((c - 0x10000) & 0x3FF);
  return 0xD800 + ((c - 0x10000) >> 10);
}
static uint32_t string_hash(V v) {        /* String.hashCode */
  if (v->aux) return v->aux;
  const unsigned char *p = (const unsigned char *)((Str *)v)->data, *e = p + ((Str *)v)->len;
  uint32_t h = 0, second;
  while (p < e) {
    h = 31 * h + next_unit(&p, &second);
    if (second) h = 31 * h + second;
  }
  v->aux = h;
  return h;
}
static uint32_t murmur_chars(const char *s, size_t len) {      /* Murmur3.hashUnencodedChars */
  const unsigned char *p = (const unsigned char *)s, *e = p + len;
  uint32_t h = 0, n = 0, held = 0;
  while (p < e) {
    uint32_t u[2];
    u[0] = next_unit(&p, &u[1]);
    for (int i = 0; i < (u[1] ? 2 : 1); i++, n++) {
      if (n & 1) h = mix_h1(h, mix_k1(held | u[i] << 16));
      else held = u[i];
    }
  }
  if (n & 1) h ^= mix_k1(held);
  return fmix(h, 2 * n);
}
/* of the symbol of this name, with no namespace */
uint32_t rt_name_hash(const char *name) { return combine(murmur_chars(name, strlen(name)), 0); }
static uint32_t double_hash(double d) {
  uint64_t u;
  if (d != d) u = 0x7ff8000000000000u;
  else memcpy(&u, &d, 8);
  return fold64(u);
}

/* a host object's: what its class registered, else its payload's */
static uint32_t hobj_hash(V v) {
  V f = rt_hobj_opt(((HObj *)v)->cls, rt_keyword(NULL, "hash"));
  if (f != NIL) return (uint32_t)rt_to_i64(rt_call(f, 1, &v));
  V p = ((HObj *)v)->payload;
  return rt_type(p) == T_LONG ? fold64((uint64_t)rt_to_i64(p)) : rt_hash32(p) * 31u + string_hash(((HObj *)v)->cls);
}

/* hash: Util.hasheq */
uint32_t rt_hash32(V v) {
  switch (rt_type(v)) {
  case T_LONG: return murmur_long(rt_to_i64(v));
  case T_BIG: case T_DEC: {
    V n = rt_num_plain(v);
    return rt_type(n) == T_LONG ? murmur_long(rt_to_i64(n)) : rt_num_hash(n);
  }
  case T_DOUBLE: { double d = ((Double *)v)->d; return d == 0 ? 0 : double_hash(d); }
  case T_STRING: return murmur_int(string_hash(v));
  case T_KEYWORD: case T_SYMBOL: {
    if (v->aux) return v->aux;
    V ns = ((Named *)v)->ns;
    uint32_t h = combine(murmur_chars(((Str *)((Named *)v)->name)->data, (size_t)((Str *)((Named *)v)->name)->len), ns == NIL ? 0 : string_hash(ns));
    if (v->tag == T_KEYWORD) h += 0x9e3779b9u;
    v->aux = h;
    return h;
  }
  case T_INSTANCE: return rt_instance_hash(v);
  case T_AMAP: case T_HMAP: case T_SET: return rt_unordered_hash(v, false);
  case T_VECTOR: {
    Vector *x = (Vector *)v;
    uint32_t h = 1;
    for (int64_t i = 0; i < x->count; i++) h = 31 * h + rt_hash32(rt_vec_nth(v, i));
    return rt_mix_coll(h, (uint32_t)x->count);
  }
  }
  if (is_sequential(v)) return rt_ordered_hash(v, false);
  return rt_java_hash32(v);
}

/* .hashCode: Java's */
uint32_t rt_java_hash32(V v) {
  switch (rt_type(v)) {
  case T_NIL: return 0;
  case T_TRUE: return 1231;
  case T_FALSE: return 1237;
  case T_LONG: return fold64((uint64_t)rt_to_i64(v));
  case T_DOUBLE: return double_hash(((Double *)v)->d);
  case T_RATIO: case T_BIG: case T_DEC: return rt_num_hash(v);
  case T_CHAR: return ((Char *)v)->cp;
  case T_STRING: return string_hash(v);
  case T_FILE: return string_hash(((File *)v)->path) ^ 1234321u;
  case T_UUID: return fold64((uint64_t)(((Uuid *)v)->msb ^ ((Uuid *)v)->lsb));
  case T_HOBJ: return hobj_hash(v);
  case T_INSTANCE: return rt_instance_java_hash(v);
  case T_POINTER: return ptr_hash((V)((Pointer *)v)->p);
  case T_VAR: return ptr_hash((V)((Var *)v)->cell);
  case T_KEYWORD: case T_SYMBOL: {
    V ns = ((Named *)v)->ns;
    return combine(string_hash(((Named *)v)->name), ns == NIL ? 0 : string_hash(ns)) + (v->tag == T_KEYWORD ? 0x9e3779b9u : 0);
  }
  case T_AMAP: case T_HMAP: case T_SET: return rt_unordered_hash(v, true);
  }
  if (is_sequential(v)) return rt_ordered_hash(v, true);
  return ptr_hash(v);                     /* Object's: the object itself */
}

/* of the elements of v, in order: as a vector's */
uint32_t rt_ordered_hash(V v, bool java) {
  uint32_t h = 1, n = 0;
  for (V s = rt_seq(v); s; s = rt_next(s), n++) h = 31 * h + (java ? rt_java_hash32(rt_first(s)) : rt_hash32(rt_first(s)));
  return java ? h : rt_mix_coll(h, n);
}
V rt_java_hash(V v) {
  if (v == NIL) rt_error("java.lang.NullPointerException", "hashCode: target is nil");
  return FIX((int32_t)rt_java_hash32(v));
}
V rt_hash(V v) { return FIX((int32_t)rt_hash32(v)); }

/* ---------------------------------------------------------- comparison */

/* The UTF-16 unit at p; for a character outside the BMP the first, or the second. */
static int utf16_unit(const unsigned char *p, bool second) {
  if (*p < 0x80) return *p;
  if (*p < 0xE0) return (p[0] & 0x1F) << 6 | (p[1] & 63);
  if (*p < 0xF0) return (p[0] & 0x0F) << 12 | (p[1] & 63) << 6 | (p[2] & 63);
  int cp = (p[0] & 7) << 18 | (p[1] & 63) << 12 | (p[2] & 63) << 6 | (p[3] & 63);
  return second ? 0xDC00 + (cp & 0x3FF) : 0xD800 + ((cp - 0x10000) >> 10);
}
/* String.compareTo: the difference of the first UTF-16 units that differ, else of the lengths. */
static int cmp_str(V a, V b) {
  const unsigned char *x = (const unsigned char *)((Str *)a)->data, *y = (const unsigned char *)((Str *)b)->data;
  int64_t m = ((Str *)a)->len, k = ((Str *)b)->len, n = m < k ? m : k, i = 0;
  while (i < n && x[i] == y[i]) i++;
  if (i < n) {
    while (i > 0 && ((x[i] & 0xC0) == 0x80 || (y[i] & 0xC0) == 0x80)) i--;    /* to where the characters start */
    int c = utf16_unit(x + i, false) - utf16_unit(y + i, false);
    return c ? c : utf16_unit(x + i, true) - utf16_unit(y + i, true);
  }
  const unsigned char *rest = m > k ? x : y, *end = rest + (m > k ? m : k);
  int units = 0;
  for (rest += i; rest < end; rest++) units += (*rest & 0xC0) != 0x80 ? (*rest >= 0xF0 ? 2 : 1) : 0;
  return m > k ? units : -units;
}

int rt_compare_c(V a, V b) {
  if (a == b) return 0;
  if (a == NIL) return -1;
  if (b == NIL) return 1;
  int ta = rt_type(a), tb = rt_type(b);
  if (rt_is_num(a) && rt_is_num(b))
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
  if (ta == T_FILE && tb == T_FILE) return cmp_str(((File *)a)->path, ((File *)b)->path);
  if (ta == T_CHAR && tb == T_CHAR) {
    uint32_t x = ((Char *)a)->cp, y = ((Char *)b)->cp;
    return (int)x - (int)y;
  }
  if ((ta == T_TRUE || ta == T_FALSE) && (tb == T_TRUE || tb == T_FALSE)) return (ta == T_TRUE) - (tb == T_TRUE);
  if (ta == T_VECTOR && tb == T_VECTOR) {
    Vector *x = (Vector *)a, *y = (Vector *)b;
    if (x->count != y->count) return x->count < y->count ? -1 : 1;
    for (int64_t i = 0; i < x->count; i++) {
      int c = rt_compare_c(rt_vec_nth(a, i), rt_vec_nth(b, i));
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
  if (ta == T_INSTANCE) return rt_instance_compare(a, b);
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
static V uuid_of_text(V sv, const char **why) {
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
  V u = uuid_of_text(s, &why);
  if (!u && s == NIL) rt_error("java.lang.NullPointerException", "Cannot invoke \"String.length()\" because \"name\" is null");
  if (!u && rt_type(s) != T_STRING)
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.lang.String", rt_type_name(s));
  return u ? u : NIL;
}
V rt_uuid_from_string(V s) {
  const char *why;
  V u = uuid_of_text(s, &why);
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
/* for the few JVM classes that are mutable: java.sql.Timestamp.setNanos */
V rt_hobj_reset(V x, V payload) {
  rt_hobj_payload(x);
  ((HObj *)x)->payload = payload;
  return NIL;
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
  return BOOL(t == T_FN || t == T_KEYWORD || t == T_SYMBOL || t == T_AMAP || t == T_HMAP || t == T_SET || t == T_VECTOR ||
              (rt_iflags(v) & IF_FN));
}
V rt_map_p(V v) { return BOOL(is_map(v) || rt_is_record(v) || (rt_iflags(v) & IF_MAP)); }
V rt_vector_p(V v) { return BOOL(rt_type(v) == T_VECTOR || (rt_iflags(v) & IF_VECTOR)); }
V rt_list_p(V v) {
  int t = rt_type(v);
  return BOOL(t == T_EMPTY || (t == T_CONS && ((Cons *)v)->count > 0) || (rt_iflags(v) & IF_LIST));
}
V rt_seq_p(V v) {
  int t = rt_type(v);
  return BOOL(t == T_EMPTY || t == T_CONS || t == T_LAZY || t == T_VSEQ || t == T_RSEQ || (rt_iflags(v) & IF_SEQ));
}
V rt_set_p(V v) { return BOOL(rt_type(v) == T_SET || (rt_iflags(v) & IF_SET)); }
V rt_coll_p(V v) {
  return BOOL(is_sequential(v) || is_map(v) || rt_is_record(v) || rt_type(v) == T_SET || (rt_iflags(v) & IF_COLL));
}
V rt_sequential_p(V v) { return BOOL(is_sequential(v)); }
V rt_associative_p(V v) {
  return BOOL(is_map(v) || rt_is_record(v) || rt_type(v) == T_VECTOR || (rt_iflags(v) & IF_ASSOC));
}
V rt_counted_p(V v) {
  int t = rt_type(v);
  return BOOL(t == T_VECTOR || is_map(v) || rt_is_record(v) || t == T_SET || t == T_EMPTY || t == T_QUEUE || t == T_TRANSIENT ||
              (t == T_CONS && ((Cons *)v)->count > 0) || (rt_iflags(v) & IF_COUNTED));
}
V rt_sorted_p(V v) { return BOOL(rt_iflags(v) & IF_SORTED); }
V rt_reversible_p(V v) { return BOOL(rt_type(v) == T_VECTOR || (rt_iflags(v) & IF_REVERSIBLE)); }
V rt_indexed_p(V v) { return BOOL(rt_type(v) == T_VECTOR || (rt_iflags(v) & IF_INDEXED)); }
/* whether the string names in full one of the exception classes above */
V rt_exc_class_p(V name) {
  if (rt_type(name) == T_STRING)
    for (int i = 0; i < N_EXC_CLASSES; i++)
      if (!strcmp(exc_classes[i].cls, rt_cstr(name))) return TRUE_V;
  return FALSE_V;
}
/* a class: a type, or the symbol (class x) gives for a built-in value */
V rt_class_p(V v) {
  if (rt_type(v) == T_TYPE) return TRUE_V;
  return BOOL(rt_type(v) == T_SYMBOL && !((Named *)v)->ns && strchr(rt_cstr(((Named *)v)->name), '.'));
}
/* Metadata. An object that has some is a copy of it, one word longer. */
static size_t meta_offset(V x) {        /* the object's size without it; 0: it can have none */
  switch (rt_type(x)) {
  case T_VECTOR: return sizeof(Vector);
  case T_HMAP: return sizeof(HMap);
  case T_AMAP: return sizeof(AMap) + sizeof(V) * 2 * (size_t)((AMap *)x)->count;
  case T_SET: return sizeof(Set);
  case T_CONS: return sizeof(Cons);
  case T_VSEQ: case T_RSEQ: return sizeof(VSeq);
  case T_QUEUE: return sizeof(Queue);
  case T_SYMBOL: return sizeof(Named);
  case T_FN: return sizeof(Fn) + sizeof(V) * (size_t)((Fn *)x)->nfree;
  case T_INSTANCE: return rt_is_record(x) || rt_is_reify(x) ? sizeof(Instance) : 0;
  }
  return 0;
}
V rt_meta(V x) {
  if (!IS_OBJ(x)) return NIL;
  if (x->tag == T_VAR) {                  /* a var's: its value's, and its name */
    V m = rt_meta(rt_var_get(x));
    V k = rt_keyword(NULL, "name");
    if (m != NIL && rt_get2(m, k) != NIL) return m;
    Named *sym = (Named *)((Var *)x)->sym;
    m = rt_assoc(m == NIL ? rt_hash_map_n(0, NULL) : m, rt_keyword(NULL, "ns"), sym->ns == NIL ? NIL : rt_symbol(NULL, rt_cstr(sym->ns)));
    return rt_assoc(m, k, rt_symbol(NULL, rt_cstr(sym->name)));
  }
  if (x->flags & HAS_META) return *(V *)((char *)x + meta_offset(x));
  V f = x->tag == T_INSTANCE ? rt_imethod(x, IM_meta) : NIL;
  return f ? rt_call(f, 1, &x) : NIL;
}
V rt_put_meta(V x, V m) {
  size_t n = IS_OBJ(x) ? meta_offset(x) : 0;
  if (!n || (m == NIL && !(x->flags & HAS_META))) return x;
  V y = rt_alloc(n + (m == NIL ? 0 : sizeof(V)));
  memcpy(y, x, n);
  y->flags &= (uint16_t)~HAS_META;
  if (m != NIL) {
    y->flags |= HAS_META;
    *(V *)((char *)y + n) = m;
  }
  return y;
}
V rt_with_meta(V x, V m) {
  if (m != NIL && !TRUTHY(rt_map_p(m)))
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class clojure.lang.IPersistentMap", rt_type_name(m));
  if (rt_type(x) == T_LAZY) {           /* its elements, as a seq */
    V s = rt_seq(x);
    return s ? rt_with_meta(s, m) : EMPTY_V;
  }
  if (rt_type(x) == T_EMPTY) return x;  /* there is one (): it has none */
  V f = rt_type(x) == T_INSTANCE ? rt_imethod(x, IM_withMeta) : NIL;
  if (f) return rt_call(f, 2, (V[]){x, m});
  if (x == NIL) rt_error("java.lang.NullPointerException", "Cannot invoke \"clojure.lang.IObj.withMeta(clojure.lang.IPersistentMap)\" because \"x\" is null");
  if (!meta_offset(x)) rt_error("java.lang.ClassCastException", "class %s cannot be cast to class clojure.lang.IObj", rt_type_name(x));
  return rt_put_meta(x, m);
}
V rt_seqable_p(V v) {
  int t = rt_type(v);
  return BOOL(t == T_NIL || t == T_STRING || t == T_ARRAY || t == T_PARR || TRUTHY(rt_coll_p(v)));
}
V rt_atom_p(V v) { return BOOL(rt_type(v) == T_ATOM); }
V rt_volatile_p(V v) { return BOOL(rt_type(v) == T_VOLATILE); }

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
extern char **environ;
/* (System/getenv): the environment as a map */
V rt_getenv_all(void) {
  V m = rt_hash_map_n(0, NULL);
  for (char **e = environ; *e; e++) {
    const char *eq = strchr(*e, '=');
    if (!eq) continue;
    m = rt_assoc(m, rt_str_from(*e, eq - *e), rt_str_cstr(eq + 1));
  }
  return m;
}
V rt_getenv(V name) {
  const char *v = getenv(rt_cstr(name));
  return v ? rt_str_cstr(v) : NIL;
}
V rt_sleep(V ms) { return rt_thread_sleep(ms); }
V rt_sleep2(V ms, V nanos) {             /* to the nearest millisecond, as the JDK up to 20 */
  int64_t m = rt_to_i64(ms), n = rt_to_i64(nanos);
  if (n < 0 || n > 999999) rt_error("java.lang.IllegalArgumentException", "nanosecond timeout value out of range");
  return rt_thread_sleep(rt_from_i64(m + (n >= 500000 || (n && !m))));
}
V rt_command_line(void) { return rt_command_line_args; }

V rt_floor_div(V a, V b) {
  int64_t x = rt_to_i64(a), y = rt_to_i64(b);
  if (y == 0) rt_error("java.lang.ArithmeticException", "/ by zero");
  int64_t q = x / y;
  if ((x % y != 0) && ((x < 0) != (y < 0))) q--;
  return rt_from_i64(q);
}

/* ---- requiring-resolve of a symbol known only at run time ---------------
   Programs that use it register the public globals of each namespace when
   it is initialized; a lookup finds the global by ns/name. */
typedef struct { const char *ns, *name; V *cell; } VarEntry;
static VarEntry *var_table;
static size_t var_n, var_cap;
static pthread_mutex_t var_mu = PTHREAD_MUTEX_INITIALIZER;

void rt_register_vars(const char *ns, int n, const char *const *names, V *const *cells) {
  pthread_mutex_lock(&var_mu);
  if (var_n + n > var_cap) {
    var_cap = (var_n + n) * 2 + 64;
    var_table = realloc(var_table, var_cap * sizeof *var_table);
  }
  for (int i = 0; i < n; i++) var_table[var_n++] = (VarEntry){ns, names[i], cells[i]};
  pthread_mutex_unlock(&var_mu);
}

V rt_resolve_var(V sym) {
  if (rt_type(sym) != T_SYMBOL)
    rt_error("java.lang.ClassCastException", "requiring-resolve: not a symbol");
  V nsv = ((Named *)sym)->ns;
  if (nsv == NIL)
    rt_error("java.lang.IllegalArgumentException", "Not a qualified symbol: %s", rt_cstr(((Named *)sym)->name));
  const char *ns = rt_cstr(nsv), *name = rt_cstr(((Named *)sym)->name);
  V *cell = NULL;
  pthread_mutex_lock(&var_mu);
  for (size_t i = 0; i < var_n && !cell; i++)
    if (!strcmp(var_table[i].ns, ns) && !strcmp(var_table[i].name, name)) cell = var_table[i].cell;
  pthread_mutex_unlock(&var_mu);
  return cell ? *cell : NIL;
}

/* (resolve sym) of a symbol known only at run time: the var of a public
   global of the program's namespaces, or nil */
V rt_find_var(V sym) {
  if (rt_type(sym) != T_SYMBOL || ((Named *)sym)->ns == NIL) return NIL;
  const char *ns = rt_cstr(((Named *)sym)->ns), *name = rt_cstr(((Named *)sym)->name);
  V *cell = NULL;
  pthread_mutex_lock(&var_mu);
  for (size_t i = 0; i < var_n && !cell; i++)
    if (!strcmp(var_table[i].ns, ns) && !strcmp(var_table[i].name, name)) cell = var_table[i].cell;
  pthread_mutex_unlock(&var_mu);
  return cell ? rt_var_new(cell, sym, 0) : NIL;
}

/* (ns-publics ns): {name var} of the public globals of program namespace ns */
V rt_ns_publics(V ns) {
  const char *n = rt_cstr(((Named *)ns)->name);
  V m = rt_hash_map_n(0, NULL);
  pthread_mutex_lock(&var_mu);
  size_t count = var_n;
  VarEntry *copy = malloc((count ? count : 1) * sizeof *copy);
  if (!copy) abort();
  memcpy(copy, var_table, count * sizeof *copy);
  pthread_mutex_unlock(&var_mu);
  for (size_t i = 0; i < count; i++)
    if (!strcmp(copy[i].ns, n))
      m = rt_assoc(m, rt_symbol(NULL, copy[i].name), rt_var_new(copy[i].cell, rt_symbol(copy[i].ns, copy[i].name), 0));
  free(copy);
  return m;
}
/* (all-ns): the program's namespaces that have public globals, as symbols */
V rt_all_ns(void) {
  V s = rt_hash_set_n(0, NULL);
  pthread_mutex_lock(&var_mu);
  for (size_t i = 0; i < var_n; i++) s = rt_conj(s, rt_symbol(NULL, var_table[i].ns));
  pthread_mutex_unlock(&var_mu);
  return s;
}

/* ---- vars: #'x is the cell of global x ---------------------------------- */
V rt_var_new(V *cell, V sym, int dynamic) {
  Var *v = NEW(Var, T_VAR);
  v->cell = cell; v->sym = sym; v->h.aux = (uint32_t)dynamic;
  return (V)v;
}
V rt_var_get(V v) {
  Var *x = (Var *)v;
  return x->h.aux ? rt_dyn_get(x->sym, *x->cell) : *x->cell;
}
V rt_var_p(V v) { return BOOL(rt_type(v) == T_VAR); }

/* (with-local-vars ...) and anonymous vars: a cell of their own, in a box */
V rt_local_var(V val) {
  V box = rt_volatile(val);
  return rt_var_new(&((Atom *)box)->val, rt_symbol(NULL, "--unnamed--"), 0);
}
/* the root of var v becomes val (alter-var-root of a var that is a value, var-set) */
V rt_var_set_root(V v, V val) {
  if (rt_type(v) != T_VAR) rt_error("java.lang.ClassCastException", "%s cannot be cast to class clojure.lang.Var", rt_type_name(v));
  __atomic_store_n(((Var *)v)->cell, val, __ATOMIC_RELEASE);
  return val;
}
/* (.sym v): the qualified symbol a Var was made with */
V rt_var_sym(V v) {
  if (rt_type(v) != T_VAR) rt_error("java.lang.ClassCastException", "not a Var");
  return ((Var *)v)->sym;
}
V rt_var_thread_bound_p(V v) {
  if (rt_type(v) != T_VAR || !((Var *)v)->h.aux) return FALSE_V;
  static int unbound;
  return BOOL(rt_dyn_get_slow(((Var *)v)->sym, (V)&unbound) != (V)&unbound);
}

/* what a host keeps on an exception of its own: java.sql.SQLException's
   SQLState and error code, say */
V rt_exc_fields(V e) { return rt_type(e) == T_EXC ? ((Exc *)e)->fields : NIL; }
V rt_set_exc_fields(V e, V fields) {
  if (rt_type(e) != T_EXC) rt_error("java.lang.ClassCastException", "%s is not an exception", rt_type_name(e));
  ((Exc *)e)->fields = fields;
  return e;
}
