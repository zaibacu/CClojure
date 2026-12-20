/* A C event registry that keeps opaque user data, as C libraries do. */
#include "registry.h"
#include "cclj.h"

static struct { listener_fn f; void *data; } listeners[8];
static int nlisteners;
static void *kept_handle;

int add_listener(listener_fn f, void *data) {
  listeners[nlisteners].f = f;
  listeners[nlisteners].data = data;
  return nlisteners++;
}

void fire(int64_t event) {
  for (int i = 0; i < nlisteners; i++) listeners[i].f(listeners[i].data, event);
}

void *listener_data(int i) { return listeners[i].data; }

/* A handle passed with ^handle is C's: this code releases it. */
void keep(void *h) { kept_handle = h; }
void *kept(void) { return kept_handle; }
int drop_kept(void) {
  int ok = rt_handle_release(kept_handle);
  kept_handle = 0;
  return ok;
}
