#include <stdint.h>

typedef void (*listener_fn)(void *data, int64_t event);

int add_listener(listener_fn f, void *data);
void fire(int64_t event);
void *listener_data(int i);
void keep(void *h);
void *kept(void);
int drop_kept(void);
