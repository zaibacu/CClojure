#include "events.h"

void each_word(const char *s, word_fn f) {
  char buf[64];
  int i = 0, n = 0;
  for (const char *p = s;; p++) {
    if (*p == ' ' || !*p) {
      if (i) { buf[i] = 0; f(n++, buf); i = 0; }
      if (!*p) break;
    } else if (i < 63) {
      buf[i++] = *p;
    }
  }
}

int count_if(const double *xs, int n, pred_fn pred) {
  int c = 0;
  for (int i = 0; i < n; i++) c += pred(xs[i]);
  return c;
}

static long_fn handler;
void set_handler(long_fn f) { handler = f; }
int64_t fire_handler(int64_t x) { return handler ? handler(x) : -1; }

static int64_t doubler(int64_t x) { return 2 * x; }
long_fn get_doubler(void) { return doubler; }
