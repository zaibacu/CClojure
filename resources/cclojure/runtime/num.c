/* num.c - numbers: clojure.lang.Numbers' rules over longs, big integers
 * (clojure.lang.BigInt and java.math.BigInteger, which differ only in their
 * class), ratios, java.math.BigDecimal and doubles.
 *
 * Inside this file an "integer" is a normalized V: a T_LONG when the value
 * fits 64 bits, else a T_BIG. A 1N or a BigInteger of a small value is a
 * T_BIG too, which z_norm turns into the long. */
#include "cclj.h"
#include <ctype.h>
#include <limits.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define ARITH "java.lang.ArithmeticException"
#define NFE "java.lang.NumberFormatException"

static void div_by_zero(void) __attribute__((noreturn));
static void div_by_zero(void) { rt_error(ARITH, "Divide by zero"); }

/* ------------------------------------------------- magnitudes: arrays of
   32-bit limbs, the least significant first */

typedef uint32_t limb;
#define MAX_LIMBS ((int64_t)1 << 26)           /* BigInteger's limit: 2^31 bits */

static void too_big(void) __attribute__((noreturn));
static void too_big(void) { rt_error(ARITH, "BigInteger would overflow supported range"); }

static int64_t mag_trim(const limb *a, int64_t n) { while (n > 0 && !a[n - 1]) n--; return n; }

static int mag_cmp(const limb *a, int64_t na, const limb *b, int64_t nb) {
  if (na != nb) return na < nb ? -1 : 1;
  for (int64_t i = na - 1; i >= 0; i--) if (a[i] != b[i]) return a[i] < b[i] ? -1 : 1;
  return 0;
}
/* r (max(na,nb)+1 limbs) = a + b */
static void mag_add(const limb *a, int64_t na, const limb *b, int64_t nb, limb *r) {
  if (na < nb) { const limb *t = a; a = b; b = t; int64_t m = na; na = nb; nb = m; }
  uint64_t c = 0;
  int64_t i = 0;
  for (; i < nb; i++) { c += (uint64_t)a[i] + b[i]; r[i] = (limb)c; c >>= 32; }
  for (; i < na; i++) { c += a[i]; r[i] = (limb)c; c >>= 32; }
  r[i] = (limb)c;
}
/* r (na limbs, may be a) = a - b, a >= b */
static void mag_sub(const limb *a, int64_t na, const limb *b, int64_t nb, limb *r) {
  int64_t c = 0, i = 0;
  for (; i < nb; i++) { c += (int64_t)a[i] - b[i]; r[i] = (limb)c; c >>= 32; }
  for (; i < na; i++) { c += a[i]; r[i] = (limb)c; c >>= 32; }
}
/* r += a, carrying on as far as it must */
static void mag_add_to(limb *r, const limb *a, int64_t na) {
  uint64_t c = 0;
  int64_t i = 0;
  for (; i < na; i++) { c += (uint64_t)r[i] + a[i]; r[i] = (limb)c; c >>= 32; }
  for (; c; i++) { c += r[i]; r[i] = (limb)c; c >>= 32; }
}
static void mag_mul_plain(const limb *a, int64_t na, const limb *b, int64_t nb, limb *r) {
  memset(r, 0, sizeof(limb) * (size_t)(na + nb));
  for (int64_t i = 0; i < na; i++) {
    uint64_t c = 0, x = a[i];
    if (!x) continue;
    for (int64_t j = 0; j < nb; j++) { c += x * b[j] + r[i + j]; r[i + j] = (limb)c; c >>= 32; }
    r[i + nb] = (limb)c;
  }
}
#define KARATSUBA 48
/* r (na+nb limbs) = a * b. `tmp` has room for the recursion: 8n + 512. */
static void mag_mul_k(const limb *a, const limb *b, int64_t n, limb *r, limb *tmp) {
  if (n < KARATSUBA) { mag_mul_plain(a, n, b, n, r); return; }
  int64_t h = n / 2, m = n - h;                  /* low halves of h, high of m >= h */
  limb *sa = tmp, *sb = tmp + m + 1, *mid = sb + m + 1, *rest = mid + 2 * (m + 1);
  mag_mul_k(a, b, h, r, tmp);
  mag_mul_k(a + h, b + h, m, r + 2 * h, tmp);
  mag_add(a + h, m, a, h, sa);
  mag_add(b + h, m, b, h, sb);
  mag_mul_k(sa, sb, m + 1, mid, rest);
  mag_sub(mid, 2 * (m + 1), r, 2 * h, mid);
  mag_sub(mid, 2 * (m + 1), r + 2 * h, 2 * m, mid);
  mag_add_to(r + h, mid, mag_trim(mid, 2 * (m + 1)));
}
static void mag_mul(const limb *a, int64_t na, const limb *b, int64_t nb, limb *r) {
  if (na < nb) { const limb *t = a; a = b; b = t; int64_t m = na; na = nb; nb = m; }
  if (nb < KARATSUBA) { mag_mul_plain(a, na, b, nb, r); return; }
  /* a in pieces as long as b */
  limb *tmp = malloc(sizeof(limb) * (size_t)(8 * nb + 512 + 3 * nb));
  limb *prod = tmp + 8 * nb + 512, *pad = prod + 2 * nb;
  memset(r, 0, sizeof(limb) * (size_t)(na + nb));
  for (int64_t i = 0; i < na; i += nb) {
    const limb *piece = a + i;
    if (na - i < nb) {
      memset(pad, 0, sizeof(limb) * (size_t)nb);
      memcpy(pad, piece, sizeof(limb) * (size_t)(na - i));
      piece = pad;
    }
    mag_mul_k(piece, b, nb, prod, tmp);
    mag_add_to(r + i, prod, mag_trim(prod, 2 * nb));
  }
  free(tmp);
}
/* a /= d; the remainder */
static limb mag_div1(limb *a, int64_t n, limb d) {
  uint64_t r = 0;
  for (int64_t i = n - 1; i >= 0; i--) { r = r << 32 | a[i]; a[i] = (limb)(r / d); r %= d; }
  return (limb)r;
}
/* Knuth's algorithm D: q (na-nb+1 limbs) = a / b, r (na+1 limbs, the first nb
   of use) = the remainder; na >= nb >= 2, b's top limb not 0 */
static void mag_divmod(const limb *a, int64_t na, const limb *b, int64_t nb, limb *q, limb *r) {
  int s = __builtin_clz(b[nb - 1]);
  limb *v = malloc(sizeof(limb) * (size_t)nb);
  for (int64_t i = nb - 1; i >= 0; i--) v[i] = b[i] << s | (s && i ? b[i - 1] >> (32 - s) : 0);
  r[na] = s ? a[na - 1] >> (32 - s) : 0;
  for (int64_t i = na - 1; i >= 0; i--) r[i] = a[i] << s | (s && i ? a[i - 1] >> (32 - s) : 0);
  uint64_t v1 = v[nb - 1], v2 = v[nb - 2];
  for (int64_t j = na - nb; j >= 0; j--) {
    uint64_t top = (uint64_t)r[j + nb] << 32 | r[j + nb - 1], qh = top / v1, rh = top % v1;
    while (qh >> 32 || qh * v2 > (rh << 32 | r[j + nb - 2])) { qh--; rh += v1; if (rh >> 32) break; }
    uint64_t c = 0;
    int64_t borrow = 0;
    for (int64_t i = 0; i < nb; i++) {
      c += qh * v[i];
      borrow += (int64_t)r[i + j] - (limb)c;
      r[i + j] = (limb)borrow;
      c >>= 32; borrow >>= 32;
    }
    borrow += (int64_t)r[j + nb] - (int64_t)c;
    r[j + nb] = (limb)borrow;
    if (borrow < 0) {
      qh--;
      uint64_t k = 0;
      for (int64_t i = 0; i < nb; i++) { k += (uint64_t)r[i + j] + v[i]; r[i + j] = (limb)k; k >>= 32; }
      r[j + nb] += (limb)k;
    }
    q[j] = (limb)qh;
  }
  if (s) for (int64_t i = 0; i < nb; i++) r[i] = r[i] >> s | r[i + 1] << (32 - s);
  free(v);
}

/* ------------------------------------------------------------- integers */

typedef struct { int sign; int64_t n; const limb *d; limb small[2]; } Z;

static void z_open(V v, Z *z) {
  if (rt_type(v) == T_BIG) { Big *b = (Big *)v; z->sign = b->sign; z->n = b->n; z->d = b->d; return; }
  int64_t x = rt_to_i64(v);
  uint64_t u = x < 0 ? 0 - (uint64_t)x : (uint64_t)x;
  z->sign = (x > 0) - (x < 0);
  z->small[0] = (limb)u; z->small[1] = (limb)(u >> 32);
  z->n = z->small[1] ? 2 : z->small[0] ? 1 : 0;
  z->d = z->small;
}
static Big *big_alloc(int64_t n) {
  if (n > MAX_LIMBS) too_big();
  Big *b = rt_alloc_leaf(sizeof(Big) + sizeof(limb) * (size_t)n);
  b->h.tag = T_BIG; b->h.aux = BIG_INT; b->n = n;
  return b;
}
static bool big_fits(const Big *b, int64_t *out) {
  if (b->n > 2) return false;
  uint64_t u = (b->n > 0 ? b->d[0] : 0) | (uint64_t)(b->n > 1 ? b->d[1] : 0) << 32;
  if (u > (uint64_t)INT64_MAX + (b->sign < 0)) return false;
  *out = b->sign < 0 ? (int64_t)(0 - u) : (int64_t)u;
  return true;
}
static V z_norm(V v) {
  int64_t x;
  return rt_type(v) == T_BIG && big_fits((Big *)v, &x) ? rt_from_i64(x) : v;
}
/* b, just filled in, with a sign: normalized */
static V z_done(Big *b, int sign) {
  b->n = mag_trim(b->d, b->n);
  b->sign = b->n ? sign : 0;
  return z_norm((V)b);
}
/* the integer v as an object of one of the two classes */
static V z_as(V v, uint32_t kind) {
  if (rt_type(v) == T_BIG && v->aux == kind) return v;
  Z z; z_open(v, &z);
  Big *b = big_alloc(z.n);
  b->h.aux = kind; b->sign = z.sign;
  memcpy(b->d, z.d, sizeof(limb) * (size_t)z.n);
  return (V)b;
}
static V as_int(V v) { return z_as(v, BIG_INT); }
static V as_java(V v) { return z_as(v, BIG_JAVA); }

static V z_i128(__int128 x) {
  if (x >= INT64_MIN && x <= INT64_MAX) return rt_from_i64((int64_t)x);
  unsigned __int128 u = x < 0 ? 0 - (unsigned __int128)x : (unsigned __int128)x;
  Big *b = big_alloc(4);
  for (int i = 0; i < 4; i++) b->d[i] = (limb)(u >> (32 * i));
  return z_done(b, x < 0 ? -1 : 1);
}
static int z_sign(V v) {
  if (rt_type(v) == T_BIG) return ((Big *)v)->sign;
  int64_t x = rt_to_i64(v);
  return (x > 0) - (x < 0);
}
static int z_cmp(V a, V b) {
  if (rt_type(a) == T_LONG && rt_type(b) == T_LONG) { int64_t x = rt_to_i64(a), y = rt_to_i64(b); return (x > y) - (x < y); }
  Z x, y; z_open(a, &x); z_open(b, &y);
  if (x.sign != y.sign) return x.sign < y.sign ? -1 : 1;
  return x.sign * mag_cmp(x.d, x.n, y.d, y.n);
}
static V z_neg(V a) {
  if (rt_type(a) == T_LONG) return z_i128(-(__int128)rt_to_i64(a));
  Big *b = (Big *)z_as(a, BIG_INT);
  if ((V)b == a) { Big *c = big_alloc(b->n); memcpy(c->d, b->d, sizeof(limb) * (size_t)b->n); c->sign = b->sign; b = c; }
  return z_done(b, -b->sign);
}
static V z_abs(V a) { return z_sign(a) < 0 ? z_neg(a) : a; }

static V z_addsub(V a, V b, int bsign) {
  if (rt_type(a) == T_LONG && rt_type(b) == T_LONG)
    return z_i128((__int128)rt_to_i64(a) + (__int128)bsign * rt_to_i64(b));
  Z x, y; z_open(a, &x); z_open(b, &y);
  y.sign *= bsign;
  if (x.sign * y.sign >= 0) {
    Big *r = big_alloc((x.n > y.n ? x.n : y.n) + 1);
    mag_add(x.d, x.n, y.d, y.n, r->d);
    return z_done(r, x.sign ? x.sign : y.sign);
  }
  int c = mag_cmp(x.d, x.n, y.d, y.n);
  if (!c) return FIX(0);
  Z *hi = c > 0 ? &x : &y, *lo = c > 0 ? &y : &x;
  Big *r = big_alloc(hi->n);
  mag_sub(hi->d, hi->n, lo->d, lo->n, r->d);
  return z_done(r, hi->sign);
}
static V z_add(V a, V b) { return z_addsub(a, b, 1); }
static V z_sub(V a, V b) { return z_addsub(a, b, -1); }
static V z_mul(V a, V b) {
  if (rt_type(a) == T_LONG && rt_type(b) == T_LONG) return z_i128((__int128)rt_to_i64(a) * rt_to_i64(b));
  Z x, y; z_open(a, &x); z_open(b, &y);
  if (!x.n || !y.n) return FIX(0);
  Big *r = big_alloc(x.n + y.n);
  mag_mul(x.d, x.n, y.d, y.n, r->d);
  return z_done(r, x.sign * y.sign);
}
/* truncated towards zero; b not 0 */
static V z_divmod(V a, V b, V *rem) {
  if (rt_type(a) == T_LONG && rt_type(b) == T_LONG) {
    __int128 x = rt_to_i64(a), y = rt_to_i64(b);
    if (rem) *rem = z_i128(x % y);
    return z_i128(x / y);
  }
  Z x, y; z_open(a, &x); z_open(b, &y);
  if (mag_cmp(x.d, x.n, y.d, y.n) < 0) { if (rem) *rem = z_norm(a); return FIX(0); }
  Big *q = big_alloc(x.n - y.n + 1 + (y.n == 1)), *r;
  if (y.n == 1) {
    memcpy(q->d, x.d, sizeof(limb) * (size_t)x.n);
    r = big_alloc(1);
    r->d[0] = mag_div1(q->d, x.n, y.d[0]);
  } else {
    r = big_alloc(x.n + 1);
    mag_divmod(x.d, x.n, y.d, y.n, q->d, r->d);
    r->n = y.n;
  }
  if (rem) *rem = z_done(r, x.sign);
  return z_done(q, x.sign * y.sign);
}
static V z_div(V a, V b) { return z_divmod(a, b, NULL); }
static V z_rem(V a, V b) { V r; z_divmod(a, b, &r); return r; }

static V z_gcd(V a, V b) {
  a = z_abs(a); b = z_abs(b);
  while (z_sign(b)) {
    if (rt_type(a) == T_LONG && rt_type(b) == T_LONG) {
      int64_t x = rt_to_i64(a), y = rt_to_i64(b);
      while (y) { int64_t t = x % y; x = y; y = t; }
      return rt_from_i64(x);
    }
    V r = z_rem(a, b);
    a = b; b = r;
  }
  return a;
}
static int64_t mag_bits(const limb *d, int64_t n) { return n ? 32 * n - __builtin_clz(d[n - 1]) : 0; }

static V z_pow(V a, int64_t e) {
  Z z; z_open(a, &z);
  if (z.n && mag_bits(z.d, z.n) > 1 && (double)(mag_bits(z.d, z.n) - 1) * (double)e > 2147483648.0) too_big();
  V r = FIX(1);
  a = z_norm(a);
  for (; e; e >>= 1) {
    if (e & 1) r = z_mul(r, a);
    if (e > 1) a = z_mul(a, a);
  }
  return r;
}
static V pow10z(int64_t k) {
  static const int64_t small[19] = {
    1, 10, 100, 1000, 10000, 100000, 1000000, 10000000, 100000000, 1000000000, 10000000000, 100000000000,
    1000000000000, 10000000000000, 100000000000000, 1000000000000000, 10000000000000000, 100000000000000000,
    1000000000000000000};
  return k < 19 ? rt_from_i64(small[k]) : z_pow(FIX(10), k);
}
/* v * 2^k; for k < 0 rounded down, as BigInteger.shiftRight */
static V z_shift(V v, int64_t k) {
  Z z; z_open(v, &z);
  if (!z.n) return FIX(0);
  int64_t limbs = (k < 0 ? -k : k) / 32;
  int bits = (int)((k < 0 ? -k : k) % 32);
  if (k >= 0) {
    if (limbs > MAX_LIMBS) too_big();
    Big *r = big_alloc(z.n + limbs + 1);
    uint64_t c = 0;
    for (int64_t i = 0; i < z.n; i++) { c |= (uint64_t)z.d[i] << bits; r->d[i + limbs] = (limb)c; c >>= 32; }
    r->d[z.n + limbs] = (limb)c;
    return z_done(r, z.sign);
  }
  if (limbs >= z.n) return z.sign < 0 ? FIX(-1) : FIX(0);
  Big *r = big_alloc(z.n - limbs);
  bool lost = false;
  for (int64_t i = 0; i < limbs; i++) lost |= z.d[i] != 0;
  if (bits) lost |= z.d[limbs] << (32 - bits) != 0;
  for (int64_t i = limbs; i < z.n; i++)
    r->d[i - limbs] = z.d[i] >> bits | (bits && i + 1 < z.n ? z.d[i + 1] << (32 - bits) : 0);
  V q = z_done(r, z.sign);
  return z.sign < 0 && lost ? z_sub(q, FIX(1)) : q;
}

/* the i-th limb of a two's complement of endless length */
static limb z_word(const Z *z, int64_t i) {
  if (i >= z->n) return z->sign < 0 ? 0xffffffffu : 0;
  if (z->sign >= 0) return z->d[i];
  int64_t low = 0;
  while (!z->d[low]) low++;
  return i < low ? 0 : i == low ? 0u - z->d[i] : ~z->d[i];
}
static V z_from_words(limb *w, int64_t n) {       /* n >= 1 limbs of two's complement */
  bool neg = w[n - 1] >> 31;
  Big *r = big_alloc(n);
  uint64_t c = 1;
  for (int64_t i = 0; i < n; i++) {
    if (neg) { c += (limb)~w[i]; r->d[i] = (limb)c; c >>= 32; } else r->d[i] = w[i];
  }
  return z_done(r, neg ? -1 : 1);
}
static int64_t z_bit_length(V v) {
  Z z; z_open(v, &z);
  if (z.sign < 0) { V m = z_sub(z_neg(z_norm(v)), FIX(1)); z_open(m, &z); }
  return mag_bits(z.d, z.n);
}
static int64_t z_low64(V v) {                     /* BigInteger.longValue */
  Z z; z_open(v, &z);
  uint64_t u = (z.n > 0 ? z.d[0] : 0) | (uint64_t)(z.n > 1 ? z.d[1] : 0) << 32;
  return (int64_t)(z.sign < 0 ? 0 - u : u);
}
static double z_to_double(V v) {
  Z z; z_open(v, &z);
  if (z.n <= 2) return z.sign * (double)((z.n > 0 ? z.d[0] : 0) | (uint64_t)(z.n > 1 ? z.d[1] : 0) << 32);
  int lead = __builtin_clz(z.d[z.n - 1]);
  uint64_t top = (uint64_t)z.d[z.n - 1] << 32 | z.d[z.n - 2];
  uint64_t rest = z.d[z.n - 3];
  if (lead) { top = top << lead | rest >> (32 - lead); rest = (limb)(rest << lead); }
  for (int64_t i = 0; !rest && i < z.n - 3; i++) rest = z.d[i];
  int64_t e = 32 * (z.n - 2) - lead;
  if (e > 2000) return z.sign * (double)INFINITY;
  return z.sign * ldexp((double)(top | (rest != 0)), (int)e);      /* the last bit stands for what is lost */
}

/* digits (and a minus) in `radix`, malloc'ed */
static char *z_text(V v, int radix) {
  Z z; z_open(v, &z);
  if (z.n <= 2 && radix == 10) {
    char *t = malloc(24);
    uint64_t u = (z.n > 0 ? z.d[0] : 0) | (uint64_t)(z.n > 1 ? z.d[1] : 0) << 32;
    snprintf(t, 24, "%s%llu", z.sign < 0 ? "-" : "", (unsigned long long)u);
    return t;
  }
  limb chunk = (limb)radix;
  int per = 1;
  while ((uint64_t)chunk * (uint64_t)radix <= UINT32_MAX) { chunk *= (limb)radix; per++; }
  size_t cap = (size_t)(z.n * 32 / (31 - __builtin_clz((unsigned)radix))) + (size_t)per + 3;
  char *t = malloc(cap), *p = t + cap - 1;
  *p = 0;
  limb *m = malloc(sizeof(limb) * (size_t)(z.n ? z.n : 1));
  memcpy(m, z.d, sizeof(limb) * (size_t)z.n);
  int64_t n = z.n;
  if (!n) *--p = '0';
  while (n) {
    limb r = mag_div1(m, n, chunk);
    n = mag_trim(m, n);
    for (int i = 0; n ? i < per : r != 0; i++) { *--p = "0123456789abcdefghijklmnopqrstuvwxyz"[r % (limb)radix]; r /= (limb)radix; }
  }
  if (z.sign < 0) *--p = '-';
  memmove(t, p, (size_t)(t + cap - p));
  free(m);
  return t;
}
static int digit_val(char c) {
  if (c >= '0' && c <= '9') return c - '0';
  if (c >= 'a' && c <= 'z') return c - 'a' + 10;
  if (c >= 'A' && c <= 'Z') return c - 'A' + 10;
  return 99;
}
/* n digits, known to be such */
static V z_parse(const char *s, int64_t n, int radix, bool neg) {
  while (n && *s == '0') { s++; n--; }
  if (!n) return FIX(0);
  int per = 1;
  for (uint64_t x = (uint64_t)radix; x * (uint64_t)radix <= UINT32_MAX; x *= (uint64_t)radix) per++;
  if (n / per > MAX_LIMBS) too_big();
  Big *b = big_alloc(n / per + 1);
  int64_t used = 0;
  while (n) {
    int k = (int)(n % per ? n % per : per);
    uint64_t c = 0, mul = 1;
    for (int i = 0; i < k; i++) { c = c * (uint64_t)radix + (uint64_t)digit_val(*s++); mul *= (uint64_t)radix; }
    n -= k;
    for (int64_t i = 0; i < used; i++) { c += b->d[i] * mul; b->d[i] = (limb)c; c >>= 32; }
    if (c) b->d[used++] = (limb)c;
  }
  return z_done(b, neg ? -1 : 1);
}

/* s with other scripts' decimal digits as 0 to 9 */
static const char *ascii_digits(V s, const char *method) {
  if (s == NIL) rt_error("java.lang.NullPointerException", "Cannot invoke \"String.%s()\" because \"val\" is null", method);
  if (rt_type(s) != T_STRING) rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.lang.String", rt_type_name(s));
  const unsigned char *p = (const unsigned char *)rt_cstr(s);
  const unsigned char *q = p;
  while (*q && *q < 0x80) q++;
  if (!*q) return (const char *)p;
  char *out = rt_alloc(strlen((const char *)p) + 1), *o = out;
  while (*p) {
    int n = *p < 0x80 ? 1 : *p < 0xE0 ? 2 : *p < 0xF0 ? 3 : 4;
    uint32_t cp = n == 1 ? *p : n == 2 ? *p & 0x1Fu : n == 3 ? *p & 0x0Fu : *p & 7u;
    for (int i = 1; i < n; i++) cp = cp << 6 | (p[i] & 0x3Fu);
    int64_t d = n > 1 ? FIXVAL(rt_char_digit(rt_char(cp), FIX(10))) : -1;
    if (d >= 0) *o++ = (char)('0' + d); else { memcpy(o, p, (size_t)n); o += n; }
    p += n;
  }
  *o = 0;
  return out;
}

/* new BigInteger(s, radix) */
static V parse_biginteger(V str, int64_t radix) {
  static const int per_group[] = {0, 0, 30, 19, 15, 13, 11, 11, 10, 9, 9, 8, 8, 8, 8, 7, 7, 7, 7, 7, 7, 7,
                                  6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 5};
  const char *s = ascii_digits(str, "length");
  if (radix < 2 || radix > 36) rt_error(NFE, "Radix out of range");
  if (!*s) rt_error(NFE, "Zero length BigInteger");
  const char *minus = strrchr(s, '-'), *plus = strrchr(s, '+');
  if ((minus && (minus != s || plus)) || (plus && plus != s)) rt_error(NFE, "Illegal embedded sign character");
  if (minus || plus) s++;
  if (!*s) rt_error(NFE, "Zero length BigInteger");
  while (*s == '0' && s[1]) s++;
  int64_t n = (int64_t)strlen(s);
  for (int64_t i = 0; i < n; i++)
    if (digit_val(s[i]) >= radix) {             /* the group of digits Java was at */
      int per = per_group[radix];
      int64_t first = n % per ? n % per : per;
      int64_t from = i < first ? 0 : first + (i - first) / per * per, len = i < first ? first : per;
      char under[32] = "";
      if (radix != 10) snprintf(under, sizeof under, " under radix %d", (int)radix);
      rt_error(NFE, "For input string: \"%.*s\"%s", (int)len, s + from, under);
    }
  return z_parse(s, n, (int)radix, minus != NULL);
}

/* ------------------------------------------------------------- decimals */

enum { R_UP, R_DOWN, R_CEILING, R_FLOOR, R_HALF_UP, R_HALF_DOWN, R_HALF_EVEN, R_UNNECESSARY };
typedef struct { int64_t precision; int mode; } MC;     /* precision 0: exact */

static V dec_new(V unscaled, int64_t scale) {
  if (scale > INT32_MAX || scale < INT32_MIN) {
    if (z_sign(unscaled)) rt_error(ARITH, scale > 0 ? "Underflow" : "Overflow");
    scale = scale > 0 ? INT32_MAX : INT32_MIN;
  }
  Dec *d = NEW(Dec, T_DEC);
  d->unscaled = z_norm(unscaled); d->scale = scale;
  return (V)d;
}
#define DU(v) (((Dec *)(v))->unscaled)
#define DS(v) (((Dec *)(v))->scale)

static int64_t digits_of(V z) {
  if (rt_type(z) == T_LONG) {
    int64_t x = rt_to_i64(z);
    uint64_t u = x < 0 ? 0 - (uint64_t)x : (uint64_t)x;
    int n = 1;
    while (u >= 10) { u /= 10; n++; }
    return n;
  }
  Z o; z_open(z, &o);
  int64_t n = (int64_t)((double)(mag_bits(o.d, o.n) - 1) * 0.30102999566398119521) + 1;   /* or one more */
  V p = pow10z(n);
  return z_cmp(z_abs(z), p) < 0 ? n : n + 1;
}

/* a / b, rounded; *exact when there was nothing to round */
static V z_div_round(V a, V b, int mode, bool *exact) {
  V r, q = z_divmod(a, b, &r);
  if (exact) *exact = !z_sign(r);
  if (!z_sign(r)) return q;
  int sign = z_sign(a) * z_sign(b), half = 0;
  if (mode >= R_HALF_UP && mode <= R_HALF_EVEN) half = z_cmp(z_abs(z_mul(r, FIX(2))), z_abs(b));
  bool away;
  switch (mode) {
  case R_UP: away = true; break;
  case R_DOWN: away = false; break;
  case R_CEILING: away = sign > 0; break;
  case R_FLOOR: away = sign < 0; break;
  case R_HALF_UP: away = half >= 0; break;
  case R_HALF_DOWN: away = half > 0; break;
  case R_HALF_EVEN: away = half > 0 || (half == 0 && (z_low64(q) & 1)); break;
  default: rt_error(ARITH, "Rounding necessary");
  }
  return away ? z_add(q, FIX(sign)) : q;
}
static V dec_set_scale(V d, int64_t scale, int mode) {
  int64_t up = scale - DS(d);
  if (!up) return d;
  if (!z_sign(DU(d))) return dec_new(FIX(0), scale);
  if (up > 0) return dec_new(z_mul(DU(d), pow10z(up)), scale);
  if (-up > digits_of(DU(d)) + 1)               /* less than a tenth: any such will do */
    return dec_new(z_div_round(FIX(z_sign(DU(d))), FIX(100), mode, NULL), scale);
  return dec_new(z_div_round(DU(d), pow10z(-up), mode, NULL), scale);
}
static V dec_round(V d, MC mc) {
  if (mc.precision > 0)
    for (int64_t drop; (drop = digits_of(DU(d)) - mc.precision) > 0;)
      d = dec_new(z_div_round(DU(d), pow10z(drop), mc.mode, NULL), DS(d) - drop);
  return d;
}
/* Without trailing zeros, as long as the scale is above `least` */
static V dec_strip_to(V d, int64_t least) {
  V u = DU(d);
  int64_t scale = DS(d), step = 1;
  if (!z_sign(u)) return d;
  while (scale > least && step > 0) {
    V r, q;
    if (step > scale - least) { step /= 2; continue; }
    q = z_divmod(u, pow10z(step), &r);
    if (z_sign(r)) { step /= 2; continue; }
    u = q; scale -= step; step *= 2;
  }
  return scale == DS(d) ? d : dec_new(u, scale);
}
static V dec_strip(V d) { return z_sign(DU(d)) ? dec_strip_to(d, (int64_t)INT32_MIN) : dec_new(FIX(0), 0); }

static int64_t clamp32(int64_t s) { return s > INT32_MAX ? INT32_MAX : s < INT32_MIN ? INT32_MIN : s; }

static V dec_add(V a, V b, int bsign, MC mc) {
  int64_t s = DS(a) > DS(b) ? DS(a) : DS(b);
  bool za = !z_sign(DU(a)), zb = !z_sign(DU(b));
  if (mc.precision > 0 && (za || zb)) {          /* the other one, its scale as near s as it may be */
    if (za && zb) return dec_new(FIX(0), s);
    V r = dec_round(za ? (bsign < 0 ? dec_new(z_neg(DU(b)), DS(b)) : b) : a, mc);
    if (DS(r) > s) return dec_strip_to(r, s);
    int64_t room = mc.precision - digits_of(DU(r)), want = s - DS(r);
    return dec_set_scale(r, DS(r) + (room < want ? room : want), R_UNNECESSARY);
  }
  V x = DS(a) < s && !za ? z_mul(DU(a), pow10z(s - DS(a))) : DU(a);
  V y = DS(b) < s && !zb ? z_mul(DU(b), pow10z(s - DS(b))) : DU(b);
  return dec_round(dec_new(z_addsub(x, y, bsign), s), mc);
}
static V dec_mul(V a, V b, MC mc) { return dec_round(dec_new(z_mul(DU(a), DU(b)), DS(a) + DS(b)), mc); }

static int dec_cmp(V a, V b) {
  int sa = z_sign(DU(a)), sb = z_sign(DU(b));
  if (sa != sb) return sa < sb ? -1 : 1;
  if (!sa) return 0;
  if (DS(a) != DS(b)) {                          /* by magnitude first: the scales may be far apart */
    int64_t ma = digits_of(DU(a)) - DS(a), mb = digits_of(DU(b)) - DS(b);
    if (ma != mb) return ma < mb ? -sa : sa;
  }
  int64_t s = DS(a) > DS(b) ? DS(a) : DS(b);
  return z_cmp(z_mul(DU(a), pow10z(s - DS(a))), z_mul(DU(b), pow10z(s - DS(b))));
}

static void zero_divisor(V a) {
  rt_error(ARITH, z_sign(DU(a)) ? "Division by zero" : "Division undefined");
}
/* how often p (2 or 5) divides z, and what is left of it */
static int64_t factor_out(V *z, int p) {
  int64_t n = 0, step = 1;
  while (step > 0) {
    V r, q = z_divmod(*z, z_pow(FIX(p), step), &r);
    if (z_sign(r)) { step /= 2; continue; }
    *z = q; n += step; step *= 2;
  }
  return n;
}
static V dec_div_exact(V a, V b) {
  if (!z_sign(DU(b))) zero_divisor(a);
  int64_t want = DS(a) - DS(b);
  if (!z_sign(DU(a))) return dec_new(FIX(0), clamp32(want));
  V g = z_gcd(DU(a), DU(b)), n = z_div(DU(a), g), d = z_div(DU(b), g), left = z_abs(d);
  int64_t twos = factor_out(&left, 2), fives = factor_out(&left, 5), k = twos > fives ? twos : fives;
  if (z_cmp(left, FIX(1))) rt_error(ARITH, "Non-terminating decimal expansion; no exact representable decimal result.");
  return dec_new(z_div(z_mul(n, pow10z(k)), d), want + k);
}
static V dec_div(V a, V b, MC mc) {
  if (mc.precision <= 0) return dec_div_exact(a, b);
  if (!z_sign(DU(b))) zero_divisor(a);
  int64_t want = DS(a) - DS(b);
  if (!z_sign(DU(a))) return dec_new(FIX(0), clamp32(want));
  int64_t k = mc.precision + digits_of(DU(b)) - digits_of(DU(a));
  V n, d, q;
  for (;; k--) {                                 /* a quotient of that many digits, or one more */
    n = k > 0 ? z_mul(DU(a), pow10z(k)) : DU(a);
    d = k < 0 ? z_mul(DU(b), pow10z(-k)) : DU(b);
    if (digits_of(z_div(n, d)) <= mc.precision) break;
  }
  bool exact;
  q = z_div_round(n, d, mc.mode, &exact);
  if (digits_of(q) > mc.precision) { q = z_div(q, FIX(10)); k--; }          /* 9.99 up to 10.0 */
  if (!exact) return dec_new(q, want + k);
  Dec tmp = {{T_DEC, 0}, q, want + k};
  V r = dec_strip_to((V)&tmp, want);
  return dec_new(DU(r), DS(r));
}
static V dec_div_scale(V a, V b, int64_t scale, int mode) {
  if (!z_sign(DU(b))) zero_divisor(a);
  int64_t k = scale + DS(b) - DS(a);
  V n = k > 0 ? z_mul(DU(a), pow10z(k)) : DU(a), d = k < 0 ? z_mul(DU(b), pow10z(-k)) : DU(b);
  return dec_new(z_div_round(n, d, mode, NULL), scale);
}
static V dec_quot_exact(V a, V b) {
  if (!z_sign(DU(b))) zero_divisor(a);
  int64_t want = clamp32(DS(a) - DS(b)), s = DS(a) > DS(b) ? DS(a) : DS(b);
  int64_t ma = digits_of(DU(a)) - DS(a), mb = digits_of(DU(b)) - DS(b);
  V q = ma < mb ? FIX(0) : z_div(z_mul(DU(a), pow10z(s - DS(a))), z_mul(DU(b), pow10z(s - DS(b))));
  if (!z_sign(q)) return dec_new(FIX(0), want);
  V r = dec_new(q, 0);
  return want > 0 ? dec_set_scale(r, want, R_UNNECESSARY) : dec_strip_to(r, want);
}
static V dec_quot(V a, V b, MC mc) {
  V abs_a = dec_new(z_abs(DU(a)), DS(a)), abs_b = dec_new(z_abs(DU(b)), DS(b));
  if (mc.precision <= 0 || dec_cmp(abs_a, abs_b) < 0) return dec_quot_exact(a, b);
  static const MC exact = {0, R_UNNECESSARY};
  int64_t want = clamp32(DS(a) - DS(b));
  V r = dec_div(a, b, (MC){mc.precision, R_DOWN});
  if (DS(r) < 0) {
    V left = dec_add(a, dec_mul(r, b, exact), -1, exact);
    if (dec_cmp(dec_new(z_abs(DU(left)), DS(left)), abs_b) >= 0) rt_error(ARITH, "Division impossible");
  } else if (DS(r) > 0) r = dec_set_scale(r, 0, R_DOWN);
  int64_t room = mc.precision - digits_of(DU(r));
  if (want > DS(r) && room > 0) return dec_set_scale(r, DS(r) + (room < want - DS(r) ? room : want - DS(r)), R_UNNECESSARY);
  return dec_strip_to(r, want);
}
static V dec_rem(V a, V b, MC mc) {
  static const MC exact = {0, R_UNNECESSARY};
  return dec_add(a, dec_mul(dec_quot(a, b, mc), b, exact), -1, exact);
}
static V dec_to_z(V d) { return DU(dec_set_scale(d, 0, R_DOWN)); }

static void buf_zeros(Buf *b, int64_t n) { while (n-- > 0) buf_putc(b, '0'); }

/* BigDecimal.toString, or toPlainString */
static void dec_text(Buf *b, V d, bool plain) {
  char *t = z_text(DU(d), 10);
  const char *u = t;
  if (*u == '-') { buf_putc(b, '-'); u++; }
  int64_t n = (int64_t)strlen(u), s = DS(d), adjusted = n - 1 - s;
  if (s == 0) buf_puts(b, u);
  else if (s > 0 && (plain || adjusted >= -6)) {
    if (n > s) { buf_put(b, u, (size_t)(n - s)); buf_putc(b, '.'); buf_puts(b, u + n - s); }
    else { buf_puts(b, "0."); buf_zeros(b, s - n); buf_puts(b, u); }
  } else if (plain) {
    buf_puts(b, u);
    if (*u != '0') buf_zeros(b, -s);
  } else {
    buf_putc(b, u[0]);
    if (n > 1) { buf_putc(b, '.'); buf_puts(b, u + 1); }
    if (adjusted) { char e[24]; snprintf(e, sizeof e, "E%+lld", (long long)adjusted); buf_puts(b, e); }
  }
  free(t);
}
static void no_message(void) __attribute__((noreturn));
static void no_message(void) { rt_throw(rt_make_exception(NFE, NIL)); }

/* new BigDecimal(s) */
static V parse_decimal(const char *s) {
  const char *p = s;
  bool neg = *p == '-', point = false;
  if (!*p) no_message();
  if (*p == '-' || *p == '+') p++;
  Buf b = {0};
  int64_t scale = 0, exponent = 0;
  const char *wrong = NULL;
  for (; *p; p++) {
    if (*p >= '0' && *p <= '9') { buf_putc(&b, *p); scale += point; }
    else if (*p == '.') { if (point) { wrong = "Character array contains more than one decimal point."; break; } point = true; }
    else if (*p == 'e' || *p == 'E') {
      p++;
      bool eneg = *p == '-';
      if (*p == '-' || *p == '+') p++;
      if (!*p) wrong = "";
      while (*p == '0' && p[1]) p++;
      if (strlen(p) > 10) { wrong = "Too many nonzero exponent digits."; break; }
      for (; *p; p++) {
        if (*p < '0' || *p > '9') { wrong = "Not a digit."; break; }
        exponent = exponent * 10 + (*p - '0');
      }
      if (exponent > INT32_MAX && !wrong) wrong = "Exponent overflow.";
      if (eneg) exponent = -exponent;
      break;
    } else {
      int n = (unsigned char)*p < 0x80 ? 1 : (unsigned char)*p < 0xE0 ? 2 : (unsigned char)*p < 0xF0 ? 3 : 4;
      free(b.data);
      rt_error(NFE, "Character %.*s is neither a decimal digit number, decimal point, nor \"e\" notation exponential mark.", n, p);
    }
  }
  if (!wrong && !b.len) wrong = "No digits found.";
  if (wrong) { free(b.data); if (!*wrong) no_message(); rt_error(NFE, "%s", wrong); }
  scale -= exponent;
  if (scale > INT32_MAX || scale < INT32_MIN) { free(b.data); rt_error(NFE, "Scale out of range."); }
  char *digits = rt_alloc(b.len);                /* z_parse may throw */
  int64_t n = (int64_t)b.len;
  memcpy(digits, b.data, b.len);
  free(b.data);
  return dec_new(z_parse(digits, n, 10, neg), scale);
}
static double dec_to_double(V d) {
  static const double p10[] = {1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14, 1e15,
                               1e16, 1e17, 1e18, 1e19, 1e20, 1e21, 1e22};
  V u = DU(d);
  int64_t s = DS(d);
  if (rt_type(u) == T_LONG && llabs((long long)rt_to_i64(u)) < (1ll << 53) && s >= -22 && s <= 22) {
    double x = (double)rt_to_i64(u);             /* both exact: one rounding */
    return s >= 0 ? x / p10[s] : x * p10[-s];
  }
  Buf b = {0};
  dec_text(&b, d, false);
  double x = strtod(b.data, NULL);
  free(b.data);
  return x;
}
/* new BigDecimal(x): its exact value */
static V dec_of_double(double x) {
  if (!isfinite(x)) rt_error(NFE, "Infinite or NaN");
  int e;
  double m = frexp(x, &e);
  if (m == 0) return dec_new(FIX(0), 0);
  int64_t u = (int64_t)ldexp(m, 53);
  e -= 53;
  while (!(u & 1)) { u /= 2; e++; }
  if (e >= 0) return dec_new(z_shift(rt_from_i64(u), e), 0);
  return dec_new(z_mul(rt_from_i64(u), z_pow(FIX(5), -e)), -e);
}
/* BigDecimal.valueOf(x): the digits it prints as */
static V dec_value_of(V x) { return parse_decimal(rt_cstr(rt_str_n(1, &x))); }

/* ------------------------------------------------------------- printing */

void rt_big_text(Buf *b, V v) { char *t = z_text(v, 10); buf_puts(b, t); free(t); }
void rt_dec_text(Buf *b, V v) { dec_text(b, v, false); }
/* for format: BigInteger's digits in a radix; a decimal's digits, value
   0.ddd * 10^*point, without a sign */
char *rt_big_digits(V v, int radix) { return z_text(v, radix); }
char *rt_dec_digits(V v, int64_t *point) {
  char *t = z_text(z_abs(DU(v)), 10);
  *point = (int64_t)strlen(t) - DS(v);
  return t;
}
bool rt_dec_negative(V v) { return z_sign(DU(v)) < 0; }

/* ------------------------------------------------------------- the tower */

enum { C_LONG, C_BIG, C_RATIO, C_DEC, C_DOUBLE };     /* of two kinds the later one wins */

static void not_number(V v) __attribute__((noreturn));
static void not_number(V v) {
  if (v == NIL) rt_error("java.lang.NullPointerException", "Cannot use nil as a number");   /* as the JVM's unboxing */
  Buf b = {0};
  rt_print_plain(&b, v, true);
  buf_putc(&b, 0);
  rt_error("java.lang.ClassCastException", "%s cannot be cast to java.lang.Number: %s", rt_type_name(v), b.data);
}
static inline int ncat(V v) {
  if (IS_FIX(v)) return C_LONG;
  switch (rt_type(v)) {
  case T_LONG: return C_LONG;
  case T_BIG: return C_BIG;
  case T_RATIO: return C_RATIO;
  case T_DEC: return C_DEC;
  case T_DOUBLE: return C_DOUBLE;
  }
  not_number(v);
}
static inline int ncat2(V a, V b) { int x = ncat(a), y = ncat(b); return x > y ? x : y; }

V rt_num_norm(V v) { return z_norm(v); }

static V num_of(V v) { return rt_type(v) == T_RATIO ? ((Ratio *)v)->num : z_norm(v); }
static V den_of(V v) { return rt_type(v) == T_RATIO ? ((Ratio *)v)->den : FIX(1); }

/* n / d in lowest terms: a whole one is a BigInt, or of two longs a long */
static V ratio_of(V n, V d, bool longs) {
  if (!z_sign(d)) div_by_zero();
  if (z_sign(d) < 0) { n = z_neg(n); d = z_neg(d); }
  V g = z_gcd(n, d);
  if (z_cmp(g, FIX(1))) { n = z_div(n, g); d = z_div(d, g); }
  if (!z_cmp(d, FIX(1))) return longs && rt_type(n) == T_LONG ? n : as_int(n);
  Ratio *r = NEW(Ratio, T_RATIO);
  r->num = n; r->den = d;
  return (V)r;
}
static V to_dec(V v) {
  static const MC exact = {0, R_UNNECESSARY};
  switch (ncat(v)) {
  case C_DEC: return v;
  case C_RATIO: return dec_div(dec_new(num_of(v), 0), dec_new(den_of(v), 0), exact);
  case C_DOUBLE: return dec_of_double(((Double *)v)->d);
  default: return dec_new(z_norm(v), 0);
  }
}

static int mode_of(V v) {
  static const char *const names[] = {"UP", "DOWN", "CEILING", "FLOOR", "HALF_UP", "HALF_DOWN", "HALF_EVEN", "UNNECESSARY"};
  if (rt_type(v) == T_SYMBOL)
    for (int i = 0; i < 8; i++) if (!strcmp(rt_cstr(((Named *)v)->name), names[i])) return i;
  if (rt_type(v) == T_LONG) {                    /* BigDecimal/ROUND_HALF_UP */
    int64_t i = rt_to_i64(v);
    if (i >= 0 && i < 8) return (int)i;
    rt_error("java.lang.IllegalArgumentException", "Invalid rounding mode");
  }
  rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.math.RoundingMode", rt_type_name(v));
}
/* a MathContext: [precision mode] */
static MC mc_of(V v) {
  if (v == NIL) return (MC){0, R_HALF_UP};
  if (rt_type(v) != T_VECTOR) rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.math.MathContext", rt_type_name(v));
  int64_t p = rt_to_i64(rt_nth2(v, FIX(0)));
  if (p < 0) rt_error("java.lang.IllegalArgumentException", "Digits < 0");
  return (MC){p, mode_of(rt_nth2(v, FIX(1)))};
}
/* *math-context*, which only a binding changes (with-precision) */
static MC cur_mc(void) {
  static V sym;
  V bs = rt_self->bindings;
  if (bs == NIL) return (MC){0, R_UNNECESSARY};
  V s = __atomic_load_n(&sym, __ATOMIC_ACQUIRE);
  if (!s) {
    s = rt_symbol("clojure.core", "*math-context*");
    rt_gc_add_root(&sym, sizeof sym);
    __atomic_store_n(&sym, s, __ATOMIC_RELEASE);
  }
  return mc_of(rt_get3(bs, s, NIL));
}

/* Ratio.doubleValue: the quotient to 16 decimal digits, half even */
static double small_ratio_to_double(int64_t num, int64_t den) {
  uint64_t n = num < 0 ? 0 - (uint64_t)num : (uint64_t)num, d = (uint64_t)den;
  char whole[24], t[40];
  int got = 0, exponent = 0, whole_n = snprintf(whole, sizeof whole, "%llu", (unsigned long long)(n / d));
  unsigned __int128 rest = n % d;
  if (n / d == 0) whole_n = 0;
  uint64_t q = 0;
  unsigned next = 0;
  bool more = false;
  for (int i = 0; i < whole_n; i++) {
    unsigned c = (unsigned)(whole[i] - '0');
    if (got < 16) { q = q * 10 + c; got++; }
    else { if (got++ == 16) next = c; else more |= c != 0; exponent++; }
  }
  while (got < 17 && rest) {
    rest *= 10;
    unsigned c = (unsigned)(rest / d);
    rest %= d;
    if (got == 0 && c == 0) { exponent--; continue; }
    if (got++ < 16) { q = q * 10 + c; exponent--; } else next = c;
  }
  more |= rest != 0;
  if (next > 5 || (next == 5 && (more || (q & 1)))) q++;
  snprintf(t, sizeof t, "%s%llue%d", num < 0 ? "-" : "", (unsigned long long)q, exponent);
  return strtod(t, NULL);
}
static double ratio_to_double(V v) {
  V n = num_of(v), d = den_of(v);
  if (rt_type(n) == T_LONG && rt_type(d) == T_LONG) return small_ratio_to_double(rt_to_i64(n), rt_to_i64(d));
  return dec_to_double(dec_div(dec_new(n, 0), dec_new(d, 0), (MC){16, R_HALF_EVEN}));
}

/* Number.longValue: what does not fit loses its high bits */
int64_t rt_to_i64(V v) {
  if (IS_FIX(v)) return FIXVAL(v);
  switch (rt_type(v)) {
  case T_LONG: return ((Long *)v)->v;
  case T_DOUBLE: return (int64_t)((Double *)v)->d;
  case T_BIG: return z_low64(v);
  case T_RATIO: return z_low64(z_div(num_of(v), den_of(v)));
  case T_DEC: return z_low64(dec_to_z(v));
  case T_CHAR: return ((Char *)v)->cp;
  }
  not_number(v);
}
double rt_to_double_slow(V v) {
  if (IS_FIX(v)) return (double)FIXVAL(v);
  switch (rt_type(v)) {
  case T_LONG: return (double)((Long *)v)->v;
  case T_DOUBLE: return ((Double *)v)->d;
  case T_BIG: return z_to_double(v);
  case T_RATIO: return ratio_to_double(v);
  case T_DEC: return dec_to_double(v);
  }
  not_number(v);
}
/* RT.longCast of a number that is no double: false when it does not fit */
bool rt_long_fits(V v, int64_t *out) {
  if (rt_type(v) == T_DEC) {                     /* the JVM goes by way of a double */
    double d = dec_to_double(v);
    if (!(d >= -9.2233720368547758e18 && d < 9.2233720368547758e18)) return false;
    *out = (int64_t)d;
    return true;
  }
  V z = rt_type(v) == T_RATIO ? z_div(num_of(v), den_of(v)) : z_norm(v);
  if (rt_type(z) != T_LONG) return false;
  *out = rt_to_i64(z);
  return true;
}

static void overflow(void) __attribute__((noreturn));
static void overflow(void) { rt_error(ARITH, "long overflow"); }
#define CHK(e) do { if (e) overflow(); } while (0)

static V add_sub(V a, V b, int bsign) {
  switch (ncat2(a, b)) {
  case C_LONG: {
    int64_t r, x = rt_to_i64(a), y = rt_to_i64(b);
    CHK(bsign > 0 ? __builtin_add_overflow(x, y, &r) : __builtin_sub_overflow(x, y, &r));
    return rt_from_i64(r);
  }
  case C_BIG: return as_int(z_addsub(z_norm(a), z_norm(b), bsign));
  case C_RATIO:
    return ratio_of(z_addsub(z_mul(num_of(a), den_of(b)), z_mul(num_of(b), den_of(a)), bsign), z_mul(den_of(a), den_of(b)), false);
  case C_DEC: return dec_add(to_dec(a), to_dec(b), bsign, cur_mc());
  }
  return rt_from_double(rt_to_double(a) + bsign * rt_to_double(b));
}
V rt_add_slow(V a, V b) { return add_sub(a, b, 1); }
/* As the JVM's generic minus (Numbers.minus(Object, Object)): x + (- y),
   with y negated as what it is. That is x - y but where (- y) is no
   number of y's kind: Long/MIN_VALUE, whose negation overflows (whatever x
   is), and a long 0, whose negation is 0, so x + 0, not x - 0, for a
   double x (-0.0 - 0 is 0.0). Typed longs and doubles subtract (the JVM's
   primitive minus). */
V rt_sub_slow(V a, V b) {
  if (rt_type(b) == T_LONG && rt_to_i64(b) == INT64_MIN) rt_neg(b);       /* throws */
  if (ncat2(a, b) == C_DOUBLE)
    return rt_from_double(rt_type(b) == T_LONG && rt_to_i64(b) == 0 ? rt_to_double(a) + 0.0
                                                                     : rt_to_double(a) - rt_to_double(b));
  return add_sub(a, b, -1);
}
V rt_neg(V a) {
  switch (ncat(a)) {
  case C_LONG: { int64_t v = rt_to_i64(a); CHK(v == INT64_MIN); return rt_from_i64(-v); }
  case C_BIG: return as_int(z_neg(z_norm(a)));
  case C_RATIO: { Ratio *r = NEW(Ratio, T_RATIO); r->num = z_neg(num_of(a)); r->den = den_of(a); return (V)r; }
  case C_DEC: return dec_round(dec_new(z_neg(DU(a)), DS(a)), cur_mc());
  }
  return rt_from_double(-rt_to_double(a));
}
V rt_mul_slow(V a, V b) {
  switch (ncat2(a, b)) {
  case C_LONG: { int64_t r; CHK(__builtin_mul_overflow(rt_to_i64(a), rt_to_i64(b), &r)); return rt_from_i64(r); }
  case C_BIG: return as_int(z_mul(z_norm(a), z_norm(b)));
  case C_RATIO: return ratio_of(z_mul(num_of(a), num_of(b)), z_mul(den_of(a), den_of(b)), false);
  case C_DEC: return dec_mul(to_dec(a), to_dec(b), cur_mc());
  }
  return rt_from_double(rt_to_double(a) * rt_to_double(b));
}
static bool is_zero(V a) {
  switch (ncat(a)) {
  case C_RATIO: return false;
  case C_DEC: return !z_sign(DU(a));
  case C_DOUBLE: return ((Double *)a)->d == 0;
  }
  return !z_sign(a);
}
V rt_div(V a, V b) {
  int c = ncat2(a, b);
  if (c == C_DOUBLE) {
    double y = rt_to_double(b);
    if (y == 0.0 && ncat(b) != C_DOUBLE) div_by_zero();
    return rt_from_double(rt_to_double(a) / y);
  }
  if (is_zero(b)) div_by_zero();
  if (c == C_DEC) return dec_div(to_dec(a), to_dec(b), cur_mc());
  return ratio_of(z_mul(num_of(a), den_of(b)), z_mul(den_of(a), num_of(b)), c == C_LONG);
}

/* +' -' *' inc' dec': two longs that overflow give a BigInt */
static V promoted(V z) { return rt_type(z) == T_LONG ? z : as_int(z); }
V rt_add_p(V a, V b) { return ncat2(a, b) == C_LONG ? promoted(z_add(a, b)) : rt_add(a, b); }
V rt_sub_p(V a, V b) { return ncat2(a, b) == C_LONG ? promoted(z_sub(a, b)) : rt_sub(a, b); }
V rt_mul_p(V a, V b) { return ncat2(a, b) == C_LONG ? promoted(z_mul(a, b)) : rt_mul(a, b); }
V rt_neg_p_(V a) { return ncat(a) == C_LONG ? promoted(z_neg(a)) : rt_neg(a); }

int rt_numcmp_slow(V a, V b) {
  switch (ncat2(a, b)) {
  case C_LONG: case C_BIG: return z_cmp(a, b);
  case C_RATIO: return z_cmp(z_mul(num_of(a), den_of(b)), z_mul(num_of(b), den_of(a)));
  case C_DEC: return dec_cmp(to_dec(a), to_dec(b));
  }
  double x = rt_to_double(a), y = rt_to_double(b);
  return (x > y) - (x < y);
}
V rt_numeq(V a, V b) {
  if (ncat2(a, b) == C_DOUBLE) return BOOL(rt_to_double(a) == rt_to_double(b));
  return BOOL(rt_numcmp(a, b) == 0);
}
/* = : of the same category (integers, ratios, decimals, floating) */
bool rt_num_equiv(V a, V b) {
  int x = ncat(a), y = ncat(b);
  if (x == C_BIG) x = C_LONG;
  if (y == C_BIG) y = C_LONG;
  if (x != y) return false;
  if (x == C_RATIO) return !z_cmp(num_of(a), num_of(b)) && !z_cmp(den_of(a), den_of(b));
  return TRUTHY(rt_numeq(a, b));
}
/* BigInteger.hashCode, of any integer */
static uint32_t big_hash(V n) {
  Z z; z_open(n, &z);
  uint32_t h = 0;
  for (int64_t i = z.n; i-- > 0;) h = h * 31 + z.d[i];
  return h * (uint32_t)z.sign;
}
/* what `hash` takes an integer or a BigDecimal as: a long if it can be one,
   a decimal without its trailing zeros */
V rt_num_plain(V v) { return ncat(v) == C_DEC ? (z_sign(DU(v)) ? dec_strip(v) : FIX(0)) : z_norm(v); }
uint32_t rt_num_hash(V v) {               /* hashCode */
  switch (ncat(v)) {
  case C_RATIO: return big_hash(num_of(v)) ^ big_hash(den_of(v));
  case C_DEC: return big_hash(DU(v)) * 31 + (uint32_t)DS(v);
  }
  V n = z_norm(v);
  if (rt_type(n) == T_LONG) {
    uint64_t x = (uint64_t)rt_to_i64(n);
    return (uint32_t)(x ^ x >> 32);
  }
  return big_hash(n);
}

#define FOLD_N(fname, op, unit)                        \
  V fname(int n, V *a) {                               \
    if (!n) return FIX(unit);                          \
    V r = a[0];                                        \
    if (n == 1) ncat(r);                               \
    for (int i = 1; i < n; i++) r = op(r, a[i]);       \
    return r;                                          \
  }
FOLD_N(rt_add_n, rt_add, 0)
FOLD_N(rt_mul_n, rt_mul, 1)
FOLD_N(rt_add_p_n, rt_add_p, 0)
FOLD_N(rt_mul_p_n, rt_mul_p, 1)
#define LESS_N(fname, one, op, nm)                     \
  V fname(int n, V *a) {                               \
    ARITY_ATLEAST(n, 1, nm);                           \
    if (n == 1) return one;                            \
    V r = a[0];                                        \
    for (int i = 1; i < n; i++) r = op(r, a[i]);       \
    return r;                                          \
  }
LESS_N(rt_sub_n, rt_neg(a[0]), rt_sub, "-")
LESS_N(rt_sub_p_n, rt_neg_p_(a[0]), rt_sub_p, "-'")
LESS_N(rt_div_n, rt_div(FIX(1), a[0]), rt_div, "/")
#define CMP_N(fname, op, nm)                                          \
  V fname(int n, V *a) {                                              \
    ARITY_ATLEAST(n, 1, nm);                                          \
    if (n == 1) { ncat(a[0]); return TRUE_V; }                        \
    for (int i = 0; i + 1 < n; i++)                                   \
      if (!(rt_numcmp(a[i], a[i + 1]) op 0)) return FALSE_V;          \
    return TRUE_V;                                                    \
  }
CMP_N(rt_lt_n, <, "<")
CMP_N(rt_gt_n, >, ">")
CMP_N(rt_lte_n, <=, "<=")
CMP_N(rt_gte_n, >=, ">=")
V rt_numeq_n(int n, V *a) {
  ARITY_ATLEAST(n, 1, "==");
  for (int i = 0; i + 1 < n; i++) if (!TRUTHY(rt_numeq(a[i], a[i + 1]))) return FALSE_V;
  return TRUE_V;
}
static bool is_nan(V a) { return rt_type(a) == T_DOUBLE && isnan(((Double *)a)->d); }
/* of two equal ones the later */
static V extreme(int n, V *a, int sign) {
  V r = a[0];
  ncat(r);
  for (int i = 1; i < n; i++) {
    if (is_nan(r)) return r;
    if (is_nan(a[i]) || sign * rt_numcmp(r, a[i]) <= 0) r = a[i];
  }
  return r;
}
V rt_max_n(int n, V *a) { ARITY_ATLEAST(n, 1, "max"); return extreme(n, a, 1); }
V rt_min_n(int n, V *a) { ARITY_ATLEAST(n, 1, "min"); return extreme(n, a, -1); }

V rt_quot(V a, V b) {
  int c = ncat2(a, b);
  if (is_zero(b)) div_by_zero();
  switch (c) {
  case C_LONG: {
    int64_t x = rt_to_i64(a), y = rt_to_i64(b);
    if (y == -1) return rt_from_i64((int64_t)(0 - (uint64_t)x));   /* Java's /: MIN_VALUE / -1 is MIN_VALUE */
    return rt_from_i64(x / y);
  }
  case C_BIG: return as_int(z_div(z_norm(a), z_norm(b)));
  case C_RATIO: return as_int(z_div(z_mul(num_of(a), den_of(b)), z_mul(den_of(a), num_of(b))));
  case C_DEC: return dec_quot(to_dec(a), to_dec(b), cur_mc());
  }
  return rt_from_double(trunc(rt_to_double(a) / rt_to_double(b)));
}
V rt_rem(V a, V b) {
  int c = ncat2(a, b);
  if (is_zero(b)) div_by_zero();
  switch (c) {
  case C_LONG: { int64_t y = rt_to_i64(b); return y == -1 ? FIX(0) : rt_from_i64(rt_to_i64(a) % y); }
  case C_BIG: return as_int(z_rem(z_norm(a), z_norm(b)));
  case C_RATIO: return rt_sub(a, rt_mul(rt_quot(a, b), b));
  case C_DEC: return dec_rem(to_dec(a), to_dec(b), cur_mc());
  }
  return rt_from_double(fmod(rt_to_double(a), rt_to_double(b)));
}
V rt_mod(V a, V b) {
  if (ncat2(a, b) == C_LONG) {
    int64_t y = rt_to_i64(b);
    if (y == 0) div_by_zero();
    if (y == -1) return FIX(0);
    int64_t m = rt_to_i64(a) % y;
    if (m != 0 && ((m < 0) != (y < 0))) m += y;
    return rt_from_i64(m);
  }
  V m = rt_rem(a, b);
  return is_zero(m) || (rt_numcmp(a, FIX(0)) > 0) == (rt_numcmp(b, FIX(0)) > 0) ? m : rt_add(m, b);
}
V rt_zero_p(V a) { return BOOL(is_zero(a)); }
V rt_pos_p(V a) { return BOOL(rt_numcmp(a, FIX(0)) > 0); }
V rt_neg_p(V a) { return BOOL(rt_numcmp(a, FIX(0)) < 0); }
V rt_even_p(V a) {
  if (rt_type(a) != T_LONG && rt_type(a) != T_BIG)
    rt_error("java.lang.IllegalArgumentException", "Argument must be an integer: %s", rt_cstr(rt_str_n(1, &a)));
  return BOOL((rt_to_i64(a) & 1) == 0);
}
V rt_odd_p(V a) { return BOOL(!TRUTHY(rt_even_p(a))); }
V rt_abs(V a) { return rt_numcmp(a, FIX(0)) < 0 ? rt_neg(a) : a; }
bool rt_is_num(V a) {
  int t = rt_type(a);
  return t == T_LONG || t == T_DOUBLE || t == T_RATIO || t == T_BIG || t == T_DEC;
}
V rt_number_p(V a) { return BOOL(rt_is_num(a)); }
V rt_integer_p(V a) { return BOOL(rt_type(a) == T_LONG || rt_type(a) == T_BIG); }
V rt_int_p(V a) { return BOOL(rt_type(a) == T_LONG); }
V rt_double_p(V a) { return BOOL(rt_type(a) == T_DOUBLE); }
V rt_ratio_p(V a) { return BOOL(rt_type(a) == T_RATIO); }
V rt_decimal_p(V a) { return BOOL(rt_type(a) == T_DEC); }
V rt_big_p(V kind, V a) { return BOOL(rt_type(a) == T_BIG && a->aux == (uint32_t)FIXVAL(kind)); }
V rt_rational_p(V a) { return BOOL(rt_is_num(a) && rt_type(a) != T_DOUBLE); }
V rt_nan_p(V a) { return BOOL(isnan(rt_to_double(a))); }
V rt_to_long(V a) {
  if (rt_type(a) == T_DOUBLE) {
    double d = ((Double *)a)->d;
    if (isnan(d)) return FIX(0);
    if (d >= 9.2233720368547758e18) return rt_from_i64(INT64_MAX);
    if (d <= -9.2233720368547758e18) return rt_from_i64(INT64_MIN);
  }
  if (rt_type(a) == T_CHAR) return FIX(((Char *)a)->cp);
  return rt_from_i64(rt_to_i64(a));
}
V rt_to_dbl(V a) { return rt_type(a) == T_DOUBLE ? a : rt_from_double(rt_to_double(a)); }
static V need_ratio(V a) {
  if (rt_type(a) != T_RATIO) rt_error("java.lang.ClassCastException", "class %s cannot be cast to class clojure.lang.Ratio", rt_type_name(a));
  return a;
}
V rt_numerator(V a) { return as_java(num_of(need_ratio(a))); }
V rt_denominator(V a) { return as_java(den_of(need_ratio(a))); }

static int64_t bits(V a) {
  if (rt_type(a) != T_LONG) rt_error("java.lang.IllegalArgumentException", "bit operation not supported for: class %s", rt_type_name(a));
  return rt_to_i64(a);
}
V rt_bit_and(V a, V b) { return rt_from_i64(bits(a) & bits(b)); }
V rt_bit_or(V a, V b) { return rt_from_i64(bits(a) | bits(b)); }
V rt_bit_xor(V a, V b) { return rt_from_i64(bits(a) ^ bits(b)); }
V rt_bit_not(V a) { return rt_from_i64(~bits(a)); }
V rt_bit_shl(V a, V b) { return rt_from_i64((int64_t)((uint64_t)bits(a) << (bits(b) & 63))); }
V rt_bit_shr(V a, V b) { return rt_from_i64(bits(a) >> (bits(b) & 63)); }
V rt_ubit_shr(V a, V b) { return rt_from_i64((int64_t)((uint64_t)bits(a) >> (bits(b) & 63))); }
V rt_bit_test(V a, V b) { return BOOL((bits(a) >> (bits(b) & 63)) & 1); }

/* -------------------------------------------------------- making big ones */

/* literals, and what the reader has found to be one */
V rt_big_lit(const char *digits, int radix, bool neg, int kind) {
  V z = z_parse(digits, (int64_t)strlen(digits), radix, neg);
  return kind < 0 ? promoted(z) : z_as(z, (uint32_t)kind);
}
V rt_dec_lit(const char *s) { return parse_decimal(s); }

static V to_z(V x) {                             /* bigint's and biginteger's argument */
  switch (rt_type(x)) {
  case T_BIG: case T_LONG: return x;
  case T_DEC: return dec_to_z(x);
  case T_DOUBLE: return dec_to_z(dec_value_of(x));
  case T_RATIO: return z_div(num_of(x), den_of(x));
  }
  return parse_biginteger(x, 10);
}
V rt_bigint(V x) { return as_int(to_z(x)); }
V rt_biginteger(V x) { return as_java(to_z(x)); }
V rt_bigdec(V x) {
  switch (rt_type(x)) {
  case T_DOUBLE: return dec_value_of(x);
  case T_STRING: return parse_decimal(ascii_digits(x, "toCharArray"));
  }
  return to_dec(x);
}
V rt_rationalize(V x) {
  if (rt_type(x) == T_DOUBLE) x = dec_value_of(x);
  if (rt_type(x) != T_DEC) { ncat(x); return x; }
  if (DS(x) < 0) return as_int(z_mul(DU(x), pow10z(-DS(x))));
  return ratio_of(DU(x), pow10z(DS(x)), false);
}
/* new BigDecimal(x), new BigDecimal(unscaled, scale) */
V rt_new_decimal(V x, V scale) {
  if (scale != NIL) return rt_type(scale) == T_VECTOR ? dec_round(rt_new_decimal(x, NIL), mc_of(scale)) : dec_new(to_z(x), rt_to_i64(scale));
  switch (rt_type(x)) {
  case T_DOUBLE: return dec_of_double(((Double *)x)->d);
  case T_LONG: case T_BIG: return dec_new(z_norm(x), 0);
  }
  return parse_decimal(ascii_digits(x, "toCharArray"));
}
V rt_decimal_value_of(V x, V scale) {
  if (scale != NIL) return dec_new(to_z(x), rt_to_i64(scale));
  return rt_type(x) == T_DOUBLE ? dec_value_of(x) : to_dec(x);
}
static V from_bytes(V b, int sign) {             /* sign 0: two's complement, else of a magnitude */
  int64_t n = ((PArr *)b)->n;
  const unsigned char *p = (const unsigned char *)rt_bytes_data(b);
  if (!n && !sign) rt_error(NFE, "Zero length BigInteger");
  int64_t words = n / 4 + 2;
  limb *w = rt_alloc(sizeof(limb) * (size_t)words);
  memset(w, !sign && p[0] >> 7 ? 0xff : 0, sizeof(limb) * (size_t)words);
  for (int64_t i = 0; i < n; i++) {
    int at = (int)(i % 4) * 8;
    w[i / 4] = (w[i / 4] & ~((limb)0xff << at)) | (limb)p[n - 1 - i] << at;
  }
  V z = z_from_words(w, words);
  return sign < 0 ? z_neg(z) : z;
}
/* new BigInteger(string), (bytes), (string, radix), (signum, magnitude) */
V rt_new_biginteger(V x, V y) {
  if (rt_type(x) == T_PARR && y == NIL) return as_java(from_bytes(x, 0));
  if (rt_type(y) == T_PARR) {
    int64_t s = rt_to_i64(x);
    V z = from_bytes(y, s < 0 ? -1 : 1);
    if (s < -1 || s > 1) rt_error(NFE, "Invalid signum value");
    if (!s && z_sign(z)) rt_error(NFE, "signum-magnitude mismatch");
    return as_java(z);
  }
  return as_java(parse_biginteger(x, y == NIL ? 10 : rt_to_i64(y)));
}
V rt_big_bytes(V x) {                            /* BigInteger.toByteArray */
  Z z; z_open(x, &z);
  int64_t n = z_bit_length(x) / 8 + 1;
  V a = rt_parr_new(PA_BYTE, n);
  unsigned char *p = (unsigned char *)rt_bytes_data(a);
  for (int64_t i = 0; i < n; i++) p[n - 1 - i] = (unsigned char)(z_word(&z, i / 4) >> (i % 4 * 8));
  return a;
}

/* ------------------------------ the methods of BigInteger and BigDecimal */

static void no_method(const char *m, V x) __attribute__((noreturn));
static void no_method(const char *m, V x) {
  if (x == NIL) rt_error("java.lang.NullPointerException", "Cannot invoke \"%s\" on null", m);
  rt_error("java.lang.IllegalArgumentException", "No matching method %s found for class %s", m, rt_type_name(x));
}
static V need_java(V x, const char *m) {
  if (rt_type(x) != T_BIG || x->aux != BIG_JAVA) no_method(m, x);
  return z_norm(x);
}
static V need_dec(V x, const char *m) { if (rt_type(x) != T_DEC) no_method(m, x); return x; }
static V java_mod(V a, V m) {
  if (z_sign(m) <= 0) rt_error(ARITH, "BigInteger: modulus not positive");
  V r = z_rem(a, m);
  return z_sign(r) < 0 ? z_add(r, m) : r;
}
static V mod_inverse(V a, V m) {
  if (z_sign(m) <= 0) rt_error(ARITH, "BigInteger: modulus not positive");
  if (!z_cmp(m, FIX(1))) return FIX(0);
  V r0 = m, r1 = java_mod(a, m), t0 = FIX(0), t1 = FIX(1);
  while (z_sign(r1)) {
    V r, q = z_divmod(r0, r1, &r), t = z_sub(t0, z_mul(q, t1));
    r0 = r1; r1 = r; t0 = t1; t1 = t;
  }
  if (z_cmp(r0, FIX(1))) rt_error(ARITH, "BigInteger not invertible.");
  return java_mod(t0, m);
}
static V mod_pow(V a, V e, V m) {
  if (z_sign(m) <= 0) rt_error(ARITH, "BigInteger: modulus not positive");
  if (z_sign(e) < 0) { a = mod_inverse(a, m); e = z_neg(e); }
  V r = java_mod(FIX(1), m);
  a = java_mod(a, m);
  Z z; z_open(e, &z);
  for (int64_t i = mag_bits(z.d, z.n) - 1; i >= 0; i--) {
    r = z_rem(z_mul(r, r), m);
    if (z.d[i / 32] >> (i % 32) & 1) r = z_rem(z_mul(r, a), m);
  }
  return r;
}
static V bit_op(int op, V a, V b) {
  Z x, y; z_open(a, &x); z_open(b, &y);
  int64_t n = (x.n > y.n ? x.n : y.n) + 1;
  limb *w = rt_alloc(sizeof(limb) * (size_t)n);
  /* z_word looks for the lowest limb of a negative each time: take them once */
  uint64_t cx = 1, cy = 1;
  for (int64_t i = 0; i < n; i++) {
    limb p = i < x.n ? x.d[i] : 0, q = i < y.n ? y.d[i] : 0;
    if (x.sign < 0) { cx += (limb)~p; p = (limb)cx; cx >>= 32; }
    if (y.sign < 0) { cy += (limb)~q; q = (limb)cy; cy >>= 32; }
    w[i] = op == BN_AND ? p & q : op == BN_OR ? p | q : p ^ q;
  }
  return z_from_words(w, n);
}

static int64_t small_int(V v) { int64_t n = rt_to_i64(v); return clamp32(n); }

/* (.op a b c d), nil for what is not given */
V rt_bn(int op, V a, V b, V c, V d) {
  bool dec = rt_type(a) == T_DEC;
#define JAVA(name, e) { if (!dec) { V x = need_java(a, name), y = need_java(b, name); (void)x; (void)y; return as_java(e); } break; }
#define J1(name, e) { V x = need_java(a, name); (void)x; return e; }
#define D1(name, e) { need_dec(a, name); return e; }
#define D2(name) need_dec(a, name); need_dec(b, name)
  switch (op) {
  case BN_ADD: JAVA("add", z_add(x, y));
  case BN_SUB: JAVA("subtract", z_sub(x, y));
  case BN_MUL: JAVA("multiply", z_mul(x, y));
  case BN_DIV:
    if (!dec) {
      V x = need_java(a, "divide"), y = need_java(b, "divide");
      if (!z_sign(y)) rt_error(ARITH, "BigInteger divide by zero");
      return as_java(z_div(x, y));
    }
    break;
  case BN_REM:
    if (!dec) {
      V x = need_java(a, "remainder"), y = need_java(b, "remainder");
      if (!z_sign(y)) rt_error(ARITH, "BigInteger divide by zero");
      return as_java(z_rem(x, y));
    }
    break;
  case BN_MOD: JAVA("mod", java_mod(x, y));
  case BN_GCD: JAVA("gcd", z_gcd(x, y));
  case BN_AND: JAVA("and", bit_op(BN_AND, x, y));
  case BN_OR: JAVA("or", bit_op(BN_OR, x, y));
  case BN_XOR: JAVA("xor", bit_op(BN_XOR, x, y));
  case BN_NOT: J1("not", as_java(z_sub(z_neg(x), FIX(1))));
  case BN_MODPOW: { V m = need_java(c, "modPow"); JAVA("modPow", mod_pow(x, y, m)); }
  case BN_MODINV: JAVA("modInverse", mod_inverse(x, y));
  case BN_SHL: J1("shiftLeft", as_java(z_shift(x, small_int(b))));
  case BN_SHR: J1("shiftRight", as_java(z_shift(x, -small_int(b))));
  case BN_BITLEN: J1("bitLength", rt_from_i64(z_bit_length(x)));
  case BN_BITCOUNT: {                             /* the bits that differ from the sign */
    V x = need_java(a, "bitCount");
    if (z_sign(x) < 0) x = z_sub(z_neg(x), FIX(1));
    Z z; z_open(x, &z);
    int64_t n = 0;
    for (int64_t i = 0; i < z.n; i++) n += __builtin_popcount(z.d[i]);
    return rt_from_i64(n);
  }
  case BN_TESTBIT: {
    V x = need_java(a, "testBit");
    int64_t n = rt_to_i64(b);
    if (n < 0) rt_error(ARITH, "Negative bit address");
    Z z; z_open(x, &z);
    return BOOL(z_word(&z, n / 32) >> (n % 32) & 1);
  }
  case BN_TEXT: {
    if (rt_type(a) != T_BIG) no_method("toString", a);
    int64_t radix = rt_to_i64(b);
    char *t = z_text(a, radix < 2 || radix > 36 ? 10 : (int)radix);
    V s = rt_str_cstr(t);
    free(t);
    return s;
  }
  case BN_POW: {
    int64_t e = rt_to_i64(b);
    if (!dec) {
      V x = need_java(a, "pow");
      if (e < 0) rt_error(ARITH, "Negative exponent");
      return as_java(z_pow(x, e));
    }
    if (e < 0 || e > 999999999) rt_error(ARITH, "Invalid operation");
    return dec_new(z_pow(DU(a), e), DS(a) * e);
  }
  case BN_NEG:
    if (dec) return dec_new(z_neg(DU(a)), DS(a));
    J1("negate", as_java(z_neg(x)));
  case BN_ABS:
    if (dec) return z_sign(DU(a)) < 0 ? dec_new(z_neg(DU(a)), DS(a)) : a;
    if (rt_type(a) == T_BIG && a->aux == BIG_JAVA) return as_java(z_abs(z_norm(a)));
    return rt_abs(a);
  case BN_SIGNUM:
    if (dec) return FIX(z_sign(DU(a)));
    J1("signum", FIX(z_sign(x)));
  case BN_SCALE: D1("scale", rt_from_i64(DS(a)));
  case BN_PRECISION: D1("precision", rt_from_i64(digits_of(DU(a))));
  case BN_UNSCALED: D1("unscaledValue", as_java(DU(a)));
  case BN_SETSCALE: D1("setScale", dec_set_scale(a, rt_to_i64(b), c == NIL ? R_UNNECESSARY : mode_of(c)));
  case BN_STRIP: D1("stripTrailingZeros", dec_strip(a));
  case BN_PLAIN: {
    need_dec(a, "toPlainString");
    Buf t = {0};
    dec_text(&t, a, true);
    V s = rt_str_from(t.data, (int64_t)t.len);
    free(t.data);
    return s;
  }
  case BN_POINTLEFT: case BN_POINTRIGHT: {
    need_dec(a, op == BN_POINTLEFT ? "movePointLeft" : "movePointRight");
    int64_t n = rt_to_i64(b);
    if (!n) return a;
    V r = dec_new(DU(a), DS(a) + (op == BN_POINTLEFT ? n : -n));
    return DS(r) < 0 ? dec_set_scale(r, 0, R_UNNECESSARY) : r;
  }
  case BN_SCALE10: D1("scaleByPowerOfTen", dec_new(DU(a), DS(a) - rt_to_i64(b)));
  case BN_ROUND: D1("round", dec_round(a, mc_of(b)));
  case BN_TOBIG: D1("toBigInteger", as_java(dec_to_z(a)));
  }
  /* the operations both have, on decimals: c a MathContext, if any */
  static const MC exact = {0, R_UNNECESSARY};
  switch (op) {
  case BN_ADD: D2("add"); return dec_add(a, b, 1, c == NIL ? exact : mc_of(c));
  case BN_SUB: D2("subtract"); return dec_add(a, b, -1, c == NIL ? exact : mc_of(c));
  case BN_MUL: D2("multiply"); return dec_mul(a, b, c == NIL ? exact : mc_of(c));
  case BN_REM: D2("remainder"); return dec_rem(a, b, c == NIL ? exact : mc_of(c));
  case BN_QUOT: D2("divideToIntegralValue"); return dec_quot(a, b, c == NIL ? exact : mc_of(c));
  case BN_DIV:
    D2("divide");
    if (d != NIL) return dec_div_scale(a, b, rt_to_i64(c), mode_of(d));
    if (c == NIL) return dec_div_exact(a, b);
    return rt_type(c) == T_VECTOR ? dec_div(a, b, mc_of(c)) : dec_div_scale(a, b, DS(a), mode_of(c));
  }
  no_method("of BigInteger", a);
}
