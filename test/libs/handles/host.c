/* C host of the handles test library: keeps Clojure values as opaque
   handles, across calls, collections and threads. */
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include "handles.h"

static const char *err(void) { return handles_last_error() ? handles_last_error() : "(none)"; }

static void show(handles_handle h) {
  char *s = handles_describe(h);
  printf("%s\n", s ? s : err());
  handles_free(s);
}

static void *worker(void *arg) {
  handles_handle xs = arg;
  int64_t *sum = calloc(1, sizeof *sum);
  for (int i = 0; i < 200; i++) {
    handles_handle more = handles_numbers(100);     /* garbage for the collector */
    *sum += handles_total(xs) + handles_total(more);
    handles_release_handle(more);
  }
  return sum;
}

int main(void) {
  handles_handle store = handles_new_store();
  handles_put(store, "a", 1);
  handles_put(store, "b", 2);
  handles_handle before = handles_snapshot(store);
  handles_put(store, "a", 10);
  printf("a = %lld, z = %lld\n", (long long)handles_lookup(store, "a"), (long long)handles_lookup(store, "z"));
  show(store);
  show(before);

  handles_handle xs = handles_numbers(1000);
  pthread_t t[4];
  for (int i = 0; i < 4; i++) pthread_create(&t[i], NULL, worker, xs);
  for (int i = 0; i < 4; i++) {
    void *sum;
    pthread_join(t[i], &sum);
    printf("thread %d: %lld\n", i, (long long)*(int64_t *)sum);
    free(sum);
  }
  printf("total = %lld\n", (long long)handles_total(xs));

  handles_handle none = handles_maybe(false);
  printf("nil is NULL: %d, nil-handle?: %d\n", none == NULL, handles_nil_handle_p(NULL));
  handles_handle some = handles_maybe(true);
  show(some);

  handles_release_handle(before);
  int64_t r = handles_total(before);
  printf("after release: %lld, error: %s\n", (long long)r, err());
  handles_release_handle(before);   /* again: ignored */
  handles_release_handle(NULL);
  printf("a = %lld, error: %s\n", (long long)handles_lookup(store, "a"), err());

  handles_release_handle(store);
  handles_release_handle(xs);
  handles_release_handle(some);
  return 0;
}
