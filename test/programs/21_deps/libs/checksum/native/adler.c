#include "adler.h"
#include <string.h>

uint32_t adler32_of(const char *s) {
  uint32_t a = 1, b = 0;
  for (size_t i = 0; i < strlen(s); i++) {
    a = (a + (unsigned char)s[i]) % 65521;
    b = (b + a) % 65521;
  }
  return (b << 16) | a;
}
