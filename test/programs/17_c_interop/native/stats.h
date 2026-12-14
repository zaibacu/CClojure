#include <stddef.h>
#include "cclj.h"

double stats_mean(const double *xs, size_t n);
char *stats_describe(const double *xs, size_t n);   /* malloc'd */
void stats_count_call(void);
int stats_calls(void);
V stats_sum_list(V coll);   /* written against the cclojure runtime API */
