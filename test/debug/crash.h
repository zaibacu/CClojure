#include <stdlib.h>
static int poke(void *p) { return *(volatile int *)p; }
static int boom(long n) { return poke((void *)(n * 8)); }
static void die(void) { abort(); }
