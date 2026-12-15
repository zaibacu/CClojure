/* jdk.c - static methods of java.lang.Math, Double, Long, Integer and
 * Character, java.util.Base64, and numbers read from and written to byte
 * arrays (java.nio.ByteBuffer's work). Results and exceptions are the
 * JDK's. */
#include "cclj.h"
#include <float.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* ---------------------------------------------------------------- Math */

V rt_math2(V which, V x) {
  double d = rt_to_double(x), r;
  switch (FIXVAL(which)) {
  case 0: r = sinh(d); break;
  case 1: r = cosh(d); break;
  case 2: r = tanh(d); break;
  case 3: r = d * 0.017453292519943295; break;      /* toRadians */
  case 4: r = d * 57.29577951308232; break;         /* toDegrees */
  case 5: r = nextafter(d, INFINITY); break;
  case 6: r = nextafter(d, -INFINITY); break;
  default:                                          /* ulp */
    if (isnan(d)) r = d;
    else if (isinf(d)) r = INFINITY;
    else { d = fabs(d); r = d == 1.7976931348623157e308 ? d - nextafter(d, 0) : nextafter(d, INFINITY) - d; }
  }
  return rt_from_double(r);
}
V rt_math_hypot(V a, V b) { return rt_from_double(hypot(rt_to_double(a), rt_to_double(b))); }
V rt_math_scalb(V a, V n) {
  int64_t k = rt_to_i64(n);
  return rt_from_double(ldexp(rt_to_double(a), k > 5000 ? 5000 : k < -5000 ? -5000 : (int)k));
}
V rt_math_exponent(V a) {
  double d = rt_to_double(a);
  if (isnan(d) || isinf(d)) return FIX(1024);
  return d == 0 || fabs(d) < 2.2250738585072014e-308 ? FIX(-1023) : FIX(ilogb(d));
}

V rt_infinite_p(V x) { return BOOL(isinf(rt_to_double(x))); }
V rt_finite_p(V x) { return BOOL(isfinite(rt_to_double(x))); }

V rt_double_bits(V x) {
  double d = rt_to_double(x);
  int64_t n;
  if (isnan(d)) return rt_from_i64(0x7ff8000000000000LL);
  memcpy(&n, &d, 8);
  return rt_from_i64(n);
}
V rt_bits_double(V x) { int64_t n = rt_to_i64(x); double d; memcpy(&d, &n, 8); return rt_from_double(d); }
V rt_float_bits(V x) {
  float f = (float)rt_to_double(x);
  int32_t n;
  if (isnan(f)) return FIX(0x7fc00000);
  memcpy(&n, &f, 4);
  return FIX(n);
}
V rt_bits_float(V x) { int32_t n = (int32_t)rt_to_i64(x); float f; memcpy(&f, &n, 4); return rt_from_double((double)f); }

/* ----------------------------------------------------- Long and Integer */

/* bits: 64 for Long's methods, 32 for Integer's */
V rt_int_bits(V which, V bits, V x) {
  bool wide = FIXVAL(bits) == 64;
  int64_t n = rt_to_i64(x);
  if (!wide && (n < INT32_MIN || n > INT32_MAX))
    rt_error("java.lang.ArithmeticException", "integer overflow");
  uint64_t u = wide ? (uint64_t)n : (uint32_t)n;
  switch (FIXVAL(which)) {
  case 0: return FIX(u ? __builtin_clzll(u) - (wide ? 0 : 32) : FIXVAL(bits));
  case 1: return FIX(u ? __builtin_ctzll(u) : FIXVAL(bits));
  default: return FIX(__builtin_popcountll(u));
  }
}
/* toHexString, toOctalString, toBinaryString: shift bits a digit */
V rt_int_digits(V shift, V bits, V x) {
  int64_t n = rt_to_i64(x);
  if (FIXVAL(bits) == 32 && (n < INT32_MIN || n > INT32_MAX))
    rt_error("java.lang.ArithmeticException", "integer overflow");
  uint64_t u = FIXVAL(bits) == 64 ? (uint64_t)n : (uint32_t)n;
  char tmp[66], *p = tmp + 65;
  int s = (int)FIXVAL(shift);
  *p = 0;
  do { *--p = "0123456789abcdef"[u & ((1u << s) - 1)]; u >>= s; } while (u);
  return rt_str_from(p, tmp + 65 - p);
}
V rt_long_compare(V a, V b) {
  int64_t x = rt_to_i64(a), y = rt_to_i64(b);
  return FIX((x > y) - (x < y));
}

/* Long/parseLong and Integer/parseInt: no spaces, ASCII digits */
V rt_parse_radix(V s, V radix, V bits) {
  int64_t base = rt_to_i64(radix);
  const char *e = "java.lang.NumberFormatException";
  if (s == NIL) rt_error(e, "Cannot parse null string: null");
  const char *str = rt_cstr(s), *p = str;
  if (base < 2 || base > 36) rt_error(e, "radix %lld %s", (long long)base,
                                      base < 2 ? "less than Character.MIN_RADIX" : "greater than Character.MAX_RADIX");
  bool neg = *p == '-', wide = FIXVAL(bits) == 64;
  if (*p == '-' || *p == '+') p++;
  uint64_t max = wide ? (uint64_t)INT64_MAX : (uint64_t)INT32_MAX, v = 0;
  if (neg) max++;
  bool ok = *p != 0;
  for (; ok && *p; p++) {
    int d = *p >= '0' && *p <= '9' ? *p - '0' : *p >= 'a' && *p <= 'z' ? *p - 'a' + 10 : *p >= 'A' && *p <= 'Z' ? *p - 'A' + 10 : 99;
    if (d >= base || v > (max - (uint64_t)d) / (uint64_t)base) ok = false;
    else v = v * (uint64_t)base + (uint64_t)d;
  }
  if (!ok) {
    if (base == 10) rt_error(e, "For input string: \"%s\"", str);
    rt_error(e, "For input string: \"%s\" under radix %lld", str, (long long)base);
  }
  return rt_from_i64(neg ? (int64_t)(0 - v) : (int64_t)v);
}

/* ----------------------------------------------------------- Character */

static uint32_t cp_of(V c) {
  if (rt_type(c) == T_CHAR) return ((Char *)c)->cp;
  if (rt_type(c) == T_LONG) return (uint32_t)rt_to_i64(c);      /* a code point */
  rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.lang.Character",
           c ? rt_type_name(c) : "nil");
}
V rt_char_type(V c) { return FIX(rt_uc_category(cp_of(c))); }
V rt_char_space_p(V c) { int t = rt_uc_category(cp_of(c)); return BOOL(t >= 12 && t <= 14); }
V rt_char_control_p(V c) { uint32_t cp = cp_of(c); return BOOL(cp <= 0x1F || (cp >= 0x7F && cp <= 0x9F)); }
V rt_char_digit(V c, V radix) {
  uint32_t cp = cp_of(c);
  int64_t base = rt_to_i64(radix), d = -1;
  if (base < 2 || base > 36) return FIX(-1);
  if (cp >= 0xFF21 && cp <= 0xFF3A) cp -= 0xFF21 - 'A';          /* full width letters */
  else if (cp >= 0xFF41 && cp <= 0xFF5A) cp -= 0xFF41 - 'a';
  if (cp >= '0' && cp <= '9') d = cp - '0';
  else if (cp >= 'a' && cp <= 'z') d = cp - 'a' + 10;
  else if (cp >= 'A' && cp <= 'Z') d = cp - 'A' + 10;
  else if (cp >= 128 && rt_uc_category(cp) == 9) {
    /* digits come in runs of ten starting at a zero */
    uint32_t z = cp;
    while (z > 0 && rt_uc_category(z - 1) == 9) z--;
    d = (cp - z) % 10;
  }
  return FIX(d < base ? d : -1);
}
V rt_code_point_str(V n) {
  int64_t cp = rt_to_i64(n);
  if (cp < 0 || cp > 0x10FFFF)
    rt_error("java.lang.IllegalArgumentException", "Not a valid Unicode code point: 0x%llX", (unsigned long long)(uint32_t)cp);
  return rt_str_n(1, (V[]){rt_char((uint32_t)cp)});
}

/* -------------------------------------------------------- byte arrays */

static PArr *bytes_arg(V a) {
  if (a == NIL) rt_error("java.lang.NullPointerException", "array is null");
  if (rt_type(a) != T_PARR || a->aux != PA_BYTE)
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class [B", rt_type_name(a));
  return (PArr *)a;
}
static unsigned char *at(PArr *a, int64_t i, int64_t n) {
  if (i < 0 || n < 0 || i > a->n - n)
    rt_error("java.lang.IndexOutOfBoundsException", "Index %lld out of bounds for length %lld", (long long)i, (long long)a->n);
  return a->data + i;
}

/* (bytes-get* b i n little?): the n-byte (1, 2, 4, 8) signed integer at i */
V rt_bytes_get(V b, V i, V nv, V little) {
  int n = (int)rt_to_i64(nv);
  unsigned char *p = at(bytes_arg(b), rt_to_i64(i), n);
  uint64_t v = 0;
  bool le = TRUTHY(little);
  for (int k = 0; k < n; k++) v = (v << 8) | p[le ? n - 1 - k : k];
  int s = 64 - 8 * n;
  return rt_from_i64((int64_t)(v << s) >> s);
}
/* (bytes-put* b i n little? x): the low n bytes of x */
V rt_bytes_put(V b, V i, V nv, V little, V x) {
  int n = (int)rt_to_i64(nv);
  unsigned char *p = at(bytes_arg(b), rt_to_i64(i), n);
  uint64_t v = (uint64_t)rt_to_i64(x);
  bool le = TRUTHY(little);
  for (int k = 0; k < n; k++, v >>= 8) p[le ? k : n - 1 - k] = (unsigned char)v;
  return NIL;
}

/* (utf8-error* b): the index of the first malformed byte, or nil */
V rt_utf8_error(V b) {
  PArr *a = bytes_arg(b);
  const unsigned char *s = a->data;
  for (int64_t i = 0; i < a->n;) {
    unsigned c = s[i];
    int k = c < 0x80 ? 1 : c >= 0xC2 && c < 0xE0 ? 2 : c >= 0xE0 && c < 0xF0 ? 3 : c >= 0xF0 && c < 0xF5 ? 4 : 0;
    if (!k || i + k > a->n) return rt_from_i64(i);
    for (int j = 1; j < k; j++) if ((s[i + j] & 0xC0) != 0x80) return rt_from_i64(i);
    if ((c == 0xE0 && s[i + 1] < 0xA0) || (c == 0xED && s[i + 1] > 0x9F) || (c == 0xF0 && s[i + 1] < 0x90) ||
        (c == 0xF4 && s[i + 1] > 0x8F)) return rt_from_i64(i);
    i += k;
  }
  return NIL;
}

/* -------------------------------------------------------------- Base64 */

static const char b64std[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
static const char b64url[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_";

/* (base64-encode* b url? pad?) */
V rt_base64_encode(V b, V url, V pad) {
  PArr *a = bytes_arg(b);
  const char *t = TRUTHY(url) ? b64url : b64std;
  const unsigned char *s = a->data;
  int64_t n = a->n, o = 0;
  PArr *out = (PArr *)rt_parr_new(PA_BYTE, (n + 2) / 3 * 4);
  unsigned char *d = out->data;
  int64_t i = 0;
  for (; i + 2 < n; i += 3) {
    uint32_t v = (uint32_t)s[i] << 16 | (uint32_t)s[i + 1] << 8 | s[i + 2];
    d[o++] = (unsigned char)t[v >> 18]; d[o++] = (unsigned char)t[v >> 12 & 63];
    d[o++] = (unsigned char)t[v >> 6 & 63]; d[o++] = (unsigned char)t[v & 63];
  }
  if (i < n) {
    uint32_t v = (uint32_t)s[i] << 16 | (i + 1 < n ? (uint32_t)s[i + 1] << 8 : 0);
    d[o++] = (unsigned char)t[v >> 18]; d[o++] = (unsigned char)t[v >> 12 & 63];
    if (i + 1 < n) d[o++] = (unsigned char)t[v >> 6 & 63]; else if (TRUTHY(pad)) d[o++] = '=';
    if (TRUTHY(pad)) d[o++] = '=';
  }
  return rt_str_from((char *)d, o);
}

/* (base64-decode* s url?): java.util.Base64's basic decoder: padding may be
   left out, but not be wrong; no other character is allowed */
V rt_base64_decode(V str, V url) {
  const char *e = "java.lang.IllegalArgumentException";
  if (str == NIL) rt_error("java.lang.NullPointerException", "src is null");
  const char *t = TRUTHY(url) ? b64url : b64std;
  const unsigned char *s = (const unsigned char *)rt_cstr(str);
  int64_t n = ((Str *)str)->len, o = 0, i = 0;
  PArr *tmp = (PArr *)rt_parr_new(PA_BYTE, n / 4 * 3 + 3);
  uint32_t v = 0;
  int k = 0;
  if (n == 1) rt_error(e, "Input byte[] should at least have 2 bytes for base64 bytes");
  for (; i < n && s[i] != '='; i++) {
    const char *q = s[i] ? strchr(t, s[i]) : NULL;
    if (!q) rt_error(e, "Illegal base64 character %x", s[i]);
    v = v << 6 | (uint32_t)(q - t);
    if (++k == 4) {
      tmp->data[o++] = (unsigned char)(v >> 16); tmp->data[o++] = (unsigned char)(v >> 8); tmp->data[o++] = (unsigned char)v;
      k = 0; v = 0;
    }
  }
  if (i < n) {                               /* padding: xx== or xxx= */
    if (k < 2 || (k == 2 && (i + 1 >= n || s[i + 1] != '='))) rt_error(e, "Input byte array has wrong 4-byte ending unit");
    i += k == 2 ? 2 : 1;
    if (i < n) rt_error(e, "Input byte array has incorrect ending byte at %lld", (long long)i);
  }
  if (k == 1) rt_error(e, "Last unit does not have enough valid bits");
  if (k == 2) tmp->data[o++] = (unsigned char)(v >> 4);
  if (k == 3) { tmp->data[o++] = (unsigned char)(v >> 10); tmp->data[o++] = (unsigned char)(v >> 2); }
  return rt_arrays_copy_of((V)tmp, rt_from_i64(o));
}

/* ------------------------------------------------------------- strings */

/* byte offset of character i, or -1 past the end */
static int64_t char_off(Str *s, int64_t i) {
  if (i < 0) return -1;
  if (rt_count_c((V)s) == s->len) return i <= s->len ? i : -1;      /* ASCII */
  int64_t b = 0;
  for (; i > 0 && b < s->len; i--) do b++; while (b < s->len && (s->data[b] & 0xC0) == 0x80);
  return i ? -1 : b;
}
/* (region-matches* s i other j n): String.regionMatches */
V rt_str_region_matches(V sv, V i, V ov, V j, V nv) {
  Str *s = (Str *)sv, *o = (Str *)ov;
  if (rt_type(sv) != T_STRING || rt_type(ov) != T_STRING) { rt_cstr(sv); rt_cstr(ov); }
  int64_t n = rt_to_i64(nv), a = char_off(s, rt_to_i64(i)), b = char_off(o, rt_to_i64(j));
  if (a < 0 || b < 0) return FALSE_V;
  while (n-- > 0) {
    if (a >= s->len || b >= o->len) return FALSE_V;
    do { if (s->data[a++] != o->data[b++]) return FALSE_V; }
    while (a < s->len && b < o->len && (s->data[a] & 0xC0) == 0x80 && (o->data[b] & 0xC0) == 0x80);
    if ((a < s->len && (s->data[a] & 0xC0) == 0x80) || (b < o->len && (o->data[b] & 0xC0) == 0x80)) return FALSE_V;
  }
  return TRUE_V;
}

/* (chars->string* chars off len) */
V rt_chars_str(V a, V offv, V lenv) {
  if (rt_type(a) != T_PARR || a->aux != PA_CHAR)
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class [C", a ? rt_type_name(a) : "nil");
  int64_t off = rt_to_i64(offv), n = rt_to_i64(lenv);
  if (off < 0 || n < 0 || off > ((PArr *)a)->n - n)
    rt_error("java.lang.StringIndexOutOfBoundsException", "offset %lld, count %lld, length %lld", (long long)off,
             (long long)n, (long long)((PArr *)a)->n);
  V sb = rt_sb_new(NIL);
  for (int64_t i = 0; i < n; i++) rt_sb_append(sb, rt_parr_get(a, off + i));
  return rt_str_n(1, &sb);
}

/* System/identityHashCode: objects don't move */
V rt_identity_hash(V x) {
  if (x == NIL) return FIX(0);
  uint64_t h = (uint64_t)(uintptr_t)x * 0x9E3779B97F4A7C15u;
  return FIX((int64_t)(h >> 33));
}

/* StrictMath.log: the algorithm Java specifies (fdlibm's), whose last digit
   the C library's log does not always share. The argument is f * 2^k with f
   near 1; log(1 + f) comes from a polynomial in s = f / (2 + f). */
V rt_strict_log(V v) {
#pragma STDC FP_CONTRACT OFF
  static const double ln2_hi = 6.93147180369123816490e-01, ln2_lo = 1.90821492927058770002e-10,
    L1 = 6.666666666666735130e-01, L2 = 3.999999999940941908e-01, L3 = 2.857142874366239149e-01,
    L4 = 2.222219843214978396e-01, L5 = 1.818357216161805012e-01, L6 = 1.531383769920937332e-01,
    L7 = 1.479819860511658591e-01;
  double x = rt_to_double(v);
  if (isnan(x) || x < 0) return rt_from_double(NAN);
  if (x == 0) return rt_from_double(-INFINITY);
  if (isinf(x)) return rt_from_double(x);
  int k = 0;
  if (x < DBL_MIN) { k = -54; x *= 18014398509481984.0; }
  uint64_t bits;
  memcpy(&bits, &x, 8);
  int32_t hx = (int32_t)(bits >> 32);
  k += (hx >> 20) - 1023;
  hx &= 0xFFFFF;
  int32_t i = (hx + 0x95F64) & 0x100000;
  bits = (uint64_t)(uint32_t)(hx | (i ^ 0x3FF00000)) << 32 | (bits & 0xFFFFFFFFu);   /* x or x/2 */
  memcpy(&x, &bits, 8);
  k += i >> 20;
  double f = x - 1.0, dk = k, R;
  if ((0xFFFFF & (2 + hx)) < 3) {                       /* |f| < 2^-20 */
    if (f == 0) return rt_from_double(k == 0 ? 0.0 : dk * ln2_hi + dk * ln2_lo);
    R = f * f * (0.5 - 0.33333333333333333 * f);
    return rt_from_double(k == 0 ? f - R : dk * ln2_hi - ((R - dk * ln2_lo) - f));
  }
  double s = f / (2.0 + f), z = s * s, w = z * z;
  double t1 = w * (L2 + w * (L4 + w * L6)), t2 = z * (L1 + w * (L3 + w * (L5 + w * L7)));
  R = t2 + t1;
  if (((hx - 0x6147A) | (0x6B851 - hx)) > 0) {
    double hfsq = 0.5 * f * f;
    return rt_from_double(k == 0 ? f - (hfsq - s * (hfsq + R))
                                 : dk * ln2_hi - ((hfsq - (s * (hfsq + R) + dk * ln2_lo)) - f));
  }
  return rt_from_double(k == 0 ? f - s * (f - R) : dk * ln2_hi - ((s * (f - R) - dk * ln2_lo) - f));
}
