/* C host of the counter test library. */
#include <pthread.h>
#include <stdio.h>
#include "counter.h"

static void show_error(const char *what) {
  const char *e = counter_last_error();
  printf("%s -> %s\n", what, e ? e : "(no error)");
}

/* Each worker thread allocates heavily through the library; the runtime
   serializes the calls. */
struct job { const char *key; long long sum; const char *error; };

static void *worker(void *arg) {
  struct job *j = arg;
  for (int i = 0; i < 200; i++) {
    counter_incr(j->key);
    j->sum += counter_churn(2000);
    if (counter_last_error()) { j->error = "call failed"; return NULL; }
  }
  return NULL;
}

int main(void) {
  printf("init: %d\n", counter_init());
  printf("version %s\n", counter_version());
  long long a1 = counter_incr("a"), a2 = counter_incr("a"), b1 = counter_incr("b");
  printf("incr: %lld %lld %lld\n", a1, a2, b1);
  char *s = counter_summary(); printf("summary %s\n", s); counter_free(s);
  printf("keys %d\n", counter_count_keys());
  counter_reset_all();
  printf("keys after reset %d\n", counter_count_keys());
  printf("twice %lld scale %g\n", (long long)counter_twice(21), counter_scale(1.5, 3));
  printf("ratio %g\n", counter_ratio(1, 4));
  counter_ratio(1, 0); show_error("ratio 1/0");
  counter_to_int(5000000000LL); show_error("to-int 5e9");
  printf("to-int 7 = %d\n", counter_to_int(7)); show_error("to-int 7");
  counter_fail("boom"); show_error("fail");
  s = counter_shout("hi there"); printf("shout [%s]\n", s); counter_free(s);
  s = counter_shout(NULL); printf("shout nil returns %s\n", s ? s : "NULL"); printf("shout nil error reported: %s\n", counter_last_error() ? "yes" : "no");
  printf("all-positive %d %d\n", counter_all_positive_p(1, 2, 3), counter_all_positive_p(1, -2, 3));

  pthread_t t[4];
  struct job jobs[4] = {{"w"}, {"x"}, {"y"}, {"z"}};
  for (int i = 0; i < 4; i++) pthread_create(&t[i], NULL, worker, &jobs[i]);
  for (int i = 0; i < 4; i++) pthread_join(t[i], NULL);
  for (int i = 0; i < 4; i++)
    printf("worker %s checksum %lld %s\n", jobs[i].key, jobs[i].sum, jobs[i].error ? jobs[i].error : "ok");
  s = counter_summary(); printf("summary %s\n", s); counter_free(s);
  return 0;
}
