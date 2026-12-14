#include <stdio.h>
#include <stdlib.h>
#include "stats.h"

static int calls;

double stats_mean(const double *xs, size_t n) {
  double s = 0;
  for (size_t i = 0; i < n; i++) s += xs[i];
  return n ? s / n : 0;
}

char *stats_describe(const double *xs, size_t n) {
  char *buf = malloc(64);
  snprintf(buf, 64, "%zu values, mean %.2f", n, stats_mean(xs, n));
  return buf;
}

void stats_count_call(void) { calls++; }
int stats_calls(void) { return calls; }

V stats_sum_list(V coll) {
  V acc = FIX(0);
  for (V s = rt_seq(coll); s; s = rt_next(s)) acc = rt_add(acc, rt_first(s));
  return acc;
}
