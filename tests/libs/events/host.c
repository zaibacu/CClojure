/* C host of the events test library: calls Clojure functions through plain
   C function pointers, from several threads, and passes its own. */
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include "events.h"

typedef int64_t (*long_fn)(int64_t);

static int64_t host_inc(int64_t x) { return x + 1; }

static void *worker(void *arg) {
  long_fn f = (long_fn)arg;
  int64_t *sum = calloc(1, sizeof *sum);
  for (int i = 0; i < 300; i++) *sum += f(1000);
  return sum;
}

static const char *err(void) { return events_last_error() ? events_last_error() : "(none)"; }

int main(void) {
  long_fn triple = (long_fn)events_make_scaler(3);
  printf("triple(14) = %lld\n", (long long)triple(14));
  printf("apply-twice host_inc 5 = %lld\n", (long long)events_apply_twice((void *)host_inc, 5));
  printf("apply-twice triple 2 = %lld\n", (long long)events_apply_twice((void *)triple, 2));
  printf("sum-mapped host_inc 10 = %lld\n", (long long)events_sum_mapped((void *)host_inc, 10));

  long_fn thrower = (long_fn)events_make_thrower();
  int64_t r = events_apply_twice((void *)thrower, 1);
  printf("apply-twice thrower = %lld, error: %s\n", (long long)r, err());
  fflush(stdout);
  printf("thrower(1) called directly = %lld\n", (long long)thrower(1));   /* error goes to stderr */

  long_fn summer = (long_fn)events_make_summer();
  pthread_t t[4];
  for (int i = 0; i < 4; i++) pthread_create(&t[i], NULL, worker, (void *)summer);
  for (int i = 0; i < 4; i++) {
    void *sum;
    pthread_join(t[i], &sum);
    printf("thread %d: %lld\n", i, (long long)*(int64_t *)sum);
    free(sum);
  }

  events_release((void *)triple);
  printf("release: %s\n", err());
  events_release((void *)triple);
  printf("release again: %s\n", err());
  printf("released triple(1) = %lld\n", (long long)triple(1));   /* error goes to stderr */
  return 0;
}
