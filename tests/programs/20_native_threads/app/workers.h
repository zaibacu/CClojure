#include <stdint.h>

typedef int64_t (*work_fn)(int64_t x);

/* Starts nthreads POSIX threads; each calls f(i) for i in [0, per_thread)
   and the results are summed. */
int64_t run_workers(int nthreads, int per_thread, work_fn f);
/* Sleeps ms milliseconds, then returns x. */
int64_t slow_identity(int64_t x, int ms);
