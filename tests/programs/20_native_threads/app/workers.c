#include "workers.h"
#include <pthread.h>
#include <unistd.h>

struct job { work_fn f; int n; int64_t sum; };

static void *worker(void *p) {
  struct job *j = p;
  for (int i = 0; i < j->n; i++) j->sum += j->f(i);
  return NULL;
}

int64_t run_workers(int nthreads, int per_thread, work_fn f) {
  pthread_t th[64];
  struct job jobs[64];
  if (nthreads > 64) nthreads = 64;
  for (int i = 0; i < nthreads; i++) {
    jobs[i] = (struct job){f, per_thread, 0};
    pthread_create(&th[i], NULL, worker, &jobs[i]);
  }
  int64_t total = 0;
  for (int i = 0; i < nthreads; i++) {
    pthread_join(th[i], NULL);
    total += jobs[i].sum;
  }
  return total;
}

int64_t slow_identity(int64_t x, int ms) {
  usleep((useconds_t)ms * 1000);
  return x;
}
