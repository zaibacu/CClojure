#include <stdbool.h>
#include <stdint.h>

typedef void (*word_fn)(int index, const char *word);
typedef bool (*pred_fn)(double x);
typedef int64_t (*long_fn)(int64_t x);

void each_word(const char *s, word_fn f);
int count_if(const double *xs, int n, pred_fn pred);
void set_handler(long_fn f);
int64_t fire_handler(int64_t x);
long_fn get_doubler(void);
