/* Primitive arrays (byte[], int[], double[], ...) and the array functions of
 * System and java.util.Arrays that work on them and on object arrays.
 *
 * A primitive array is a PArr: its element kind in h.aux, its elements
 * stored unboxed. It holds no pointers, so the collector does not scan it.
 * A char is a code point (uint32), as elsewhere in cclojure. */
#include "cclj.h"
#include <float.h>
#include <math.h>
#include <stdio.h>
#include <string.h>

static const int pa_size[PA_NKINDS] = {1, 1, 2, 4, 4, 8, 4, 8};
static const char *pa_sig[PA_NKINDS] = {"[Z", "[B", "[S", "[C", "[I", "[J", "[F", "[D"};
static const char *pa_java[PA_NKINDS] = {"boolean", "byte", "short", "char", "int", "long", "float", "double"};

const char *rt_parr_sig(V a) { return pa_sig[((PArr *)a)->h.aux]; }

static int kind_of(V k) { return (int)FIXVAL(k); }

V rt_parr_new(int kind, int64_t n) {
  if (n < 0) rt_error("java.lang.NegativeArraySizeException", "%lld", (long long)n);
  PArr *a = rt_alloc_leaf(sizeof(PArr) + (size_t)n * (size_t)pa_size[kind]);
  a->h.tag = T_PARR; a->h.aux = (uint32_t)kind; a->n = n;
  return (V)a;
}

static void out_of_range(const char *what, V x) {
  rt_error("java.lang.IllegalArgumentException", "Value out of range for %s: %s", what,
           rt_cstr(rt_str_n(1, &x)));
}

#define is_num rt_is_num

/* The long of x for a checked cast: chars give their code. */
static int64_t cast_long(V x) {
  if (x == NIL) rt_error("java.lang.NullPointerException", "Cannot use nil as a number");
  if (rt_type(x) == T_CHAR) return ((Char *)x)->cp;
  if (rt_type(x) == T_DOUBLE) {
    double d = ((Double *)x)->d;
    if (!(d >= -9.2233720368547758e18 && d < 9.2233720368547758e18)) out_of_range("long", x);
    return (int64_t)d;
  }
  if (!is_num(x)) rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.lang.Number",
                           rt_cstr(rt_str_n(1, (V[]){rt_type_of(x)})));
  int64_t n;
  if (!rt_long_fits(x, &n)) out_of_range("long", x);
  return n;
}

/* (byte x), (short x), (int x), (char x), (float x): Clojure's checked casts */
V rt_cast_byte(V x) { int64_t n = cast_long(x); if (n < -128 || n > 127) out_of_range("byte", x); return FIX(n); }
V rt_cast_short(V x) { int64_t n = cast_long(x); if (n < -32768 || n > 32767) out_of_range("short", x); return FIX(n); }
V rt_cast_int(V x) {
  if (rt_type(x) == T_DOUBLE) {
    double d = ((Double *)x)->d;
    if (d < -2147483648.0 || d > 2147483647.0) rt_error("java.lang.ArithmeticException", "integer overflow");
    return FIX((int64_t)(int32_t)d);  /* NaN gives 0 */
  }
  int64_t n = cast_long(x);
  if (n < INT32_MIN || n > INT32_MAX) rt_error("java.lang.ArithmeticException", "integer overflow");
  return FIX(n);
}
V rt_cast_long(V x) {
  if (rt_type(x) == T_LONG) return x;
  return rt_from_i64(cast_long(x));
}
V rt_cast_char(V x) {
  if (rt_type(x) == T_CHAR) return x;
  int64_t n = cast_long(x);
  if (n < 0 || n > 0x10FFFF) out_of_range("char", x);
  return rt_char((uint32_t)n);
}
V rt_cast_float(V x) {
  double d = rt_to_double(x);
  if (fabs(d) > FLT_MAX) out_of_range("float", x);
  return rt_type(x) == T_DOUBLE ? x : rt_from_double(d);
}

/* Java's narrowing: a double goes to int (saturating, NaN 0) first */
static int64_t narrow_long(V x) {
  if (rt_type(x) == T_CHAR) return ((Char *)x)->cp;
  if (rt_type(x) == T_DOUBLE) {
    double d = ((Double *)x)->d;
    if (isnan(d)) return 0;
    if (d >= 9.2233720368547758e18) return INT64_MAX;
    if (d <= -9.2233720368547758e18) return INT64_MIN;
    return (int64_t)d;
  }
  return rt_to_i64(x);
}
static int32_t narrow_int(V x) {
  if (rt_type(x) == T_DOUBLE) {
    double d = ((Double *)x)->d;
    if (isnan(d)) return 0;
    if (d >= 2147483647.0) return INT32_MAX;
    if (d <= -2147483648.0) return INT32_MIN;
    return (int32_t)d;
  }
  return (int32_t)narrow_long(x);
}
V rt_unchecked_byte(V x) { return FIX((int8_t)narrow_int(x)); }
V rt_unchecked_short(V x) { return FIX((int16_t)narrow_int(x)); }
V rt_unchecked_int(V x) { return FIX(narrow_int(x)); }
V rt_unchecked_char(V x) { return rt_type(x) == T_CHAR ? x : rt_char((uint16_t)narrow_int(x)); }

/* ------------------------------------------------------------ elements */

static V pa_get(PArr *a, int64_t i) {
  unsigned char *p = a->data + i * pa_size[a->h.aux];
  switch (a->h.aux) {
  case PA_BOOLEAN: return BOOL(*p);
  case PA_BYTE: return FIX(*(int8_t *)p);
  case PA_SHORT: { int16_t v; memcpy(&v, p, 2); return FIX(v); }
  case PA_CHAR: { uint32_t v; memcpy(&v, p, 4); return rt_char(v); }
  case PA_INT: { int32_t v; memcpy(&v, p, 4); return FIX(v); }
  case PA_LONG: { int64_t v; memcpy(&v, p, 8); return rt_from_i64(v); }
  case PA_FLOAT: { float v; memcpy(&v, p, 4); return rt_from_double(v); }
  default: { double v; memcpy(&v, p, 8); return rt_from_double(v); }
  }
}

/* Stores x at i: checked (aset, fill: the casts above) or not (the array
 * constructors, which narrow as Number.byteValue() and friends do). */
static void pa_put(PArr *a, int64_t i, V x, bool checked) {
  unsigned char *p = a->data + i * pa_size[a->h.aux];
  switch (a->h.aux) {
  case PA_BOOLEAN:
    if (checked && x != TRUE_V && x != FALSE_V) rt_error("java.lang.IllegalArgumentException", "argument type mismatch");
    *p = TRUTHY(x); return;
  case PA_BYTE: *(int8_t *)p = (int8_t)FIXVAL(checked ? rt_cast_byte(x) : rt_unchecked_byte(x)); return;
  case PA_SHORT: { int16_t v = (int16_t)FIXVAL(checked ? rt_cast_short(x) : rt_unchecked_short(x)); memcpy(p, &v, 2); return; }
  case PA_CHAR: {
    if (rt_type(x) != T_CHAR && !(checked ? false : is_num(x)))
      rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.lang.Character",
               rt_cstr(rt_str_n(1, (V[]){rt_type_of(x)})));
    uint32_t v = ((Char *)rt_cast_char(x))->cp; memcpy(p, &v, 4); return;
  }
  case PA_INT: { int32_t v = (int32_t)FIXVAL(checked ? rt_cast_int(x) : rt_unchecked_int(x)); memcpy(p, &v, 4); return; }
  case PA_LONG: { int64_t v = narrow_long(x); memcpy(p, &v, 8); return; }
  case PA_FLOAT: { float v = (float)rt_to_double(checked ? rt_cast_float(x) : x); memcpy(p, &v, 4); return; }
  default: { double v = rt_to_double(x); memcpy(p, &v, 8); return; }
  }
}

static PArr *as_parr(V a) {
  if (rt_type(a) != T_PARR) rt_error("java.lang.IllegalArgumentException", "Argument is not an array");
  return (PArr *)a;
}

static void bounds(int64_t i, int64_t n) {
  if (i < 0 || i >= n)
    rt_error("java.lang.ArrayIndexOutOfBoundsException", "Index %lld out of bounds for length %lld",
             (long long)i, (long long)n);
}

V rt_parr_get(V a, int64_t i) { PArr *p = (PArr *)a; bounds(i, p->n); return pa_get(p, i); }
V rt_parr_set(V a, int64_t i, V x) { PArr *p = (PArr *)a; bounds(i, p->n); pa_put(p, i, x, true); return x; }

/* (byte-array size-or-seq), (byte-array size init-or-seq), ... */
V rt_parr1(V kind, V size_or_seq) {
  if (rt_type(size_or_seq) == T_LONG) return rt_parr_new(kind_of(kind), rt_to_i64(size_or_seq));
  int64_t n = rt_count_c(size_or_seq);
  PArr *a = (PArr *)rt_parr_new(kind_of(kind), n);
  int64_t i = 0;
  for (V s = rt_seq(size_or_seq); s && i < n; s = rt_next(s)) pa_put(a, i++, rt_first(s), false);
  return (V)a;
}
V rt_parr2(V kind, V size, V init_or_seq) {
  PArr *a = (PArr *)rt_parr_new(kind_of(kind), rt_to_i64(size));
  if (is_num(init_or_seq) || rt_type(init_or_seq) == T_CHAR || init_or_seq == TRUE_V || init_or_seq == FALSE_V) {
    for (int64_t i = 0; i < a->n; i++) pa_put(a, i, init_or_seq, false);
  } else {
    int64_t i = 0;
    for (V s = rt_seq(init_or_seq); s && i < a->n; s = rt_next(s)) pa_put(a, i++, rt_first(s), false);
  }
  return (V)a;
}

V rt_bytes_p(V x) { return BOOL(rt_type(x) == T_PARR && x->aux == PA_BYTE); }
/* (array-kind* x): :byte, :int, ... for a primitive array, :object for an
 * object array, nil for anything else */
V rt_parr_kind(V x) {
  if (rt_type(x) == T_ARRAY) return rt_keyword(NULL, "object");
  return rt_type(x) == T_PARR ? rt_keyword(NULL, pa_java[x->aux]) : NIL;
}

V rt_parr_seq(V a) {
  PArr *p = (PArr *)a;
  if (!p->n) return NIL;
  V v = rt_vec_from_array(0, NULL);
  for (int64_t i = 0; i < p->n; i++) v = rt_conj(v, pa_get(p, i));
  return rt_seq(v);
}

/* ------------------------------------------------- copying and filling */

static int64_t alen(V a, const char *what) {
  if (a == NIL) rt_error("java.lang.NullPointerException", "Cannot read the array length because \"%s\" is null", what);
  if (rt_type(a) == T_ARRAY) return ((Array *)a)->n;
  if (rt_type(a) == T_PARR) return ((PArr *)a)->n;
  rt_error("java.lang.ArrayStoreException", "arraycopy: %s type %s is not an array", what,
           rt_cstr(rt_str_n(1, (V[]){rt_type_of(a)})));
}
static const char *aname(V a, char *buf, size_t n) {
  if (rt_type(a) == T_ARRAY) snprintf(buf, n, "object array[%lld]", (long long)((Array *)a)->n);
  else snprintf(buf, n, "%s[%lld]", pa_java[a->aux], (long long)((PArr *)a)->n);
  return buf;
}

/* System/arraycopy, with the JVM's messages */
V rt_arraycopy(V src, V sp, V dst, V dp, V len) {
  int64_t ns = alen(src, "src"), nd = alen(dst, "dest");
  int64_t s = rt_to_i64(sp), d = rt_to_i64(dp), n = rt_to_i64(len);
  char b1[64], b2[64];
  if (rt_type(src) != rt_type(dst) || (rt_type(src) == T_PARR && src->aux != dst->aux)) {
    const char *t1 = rt_type(src) == T_ARRAY ? "object array" : pa_java[src->aux];
    const char *t2 = rt_type(dst) == T_ARRAY ? "object array" : pa_java[dst->aux];
    rt_error("java.lang.ArrayStoreException", "arraycopy: type mismatch: can not copy %s[] into %s[]", t1, t2);
  }
  const char *e = "java.lang.ArrayIndexOutOfBoundsException";
  if (n < 0) rt_error(e, "arraycopy: length %lld is negative", (long long)n);
  if (s < 0) rt_error(e, "arraycopy: source index %lld out of bounds for %s", (long long)s, aname(src, b1, 64));
  if (d < 0) rt_error(e, "arraycopy: destination index %lld out of bounds for %s", (long long)d, aname(dst, b2, 64));
  if (s + n > ns) rt_error(e, "arraycopy: last source index %lld out of bounds for %s", (long long)(s + n), aname(src, b1, 64));
  if (d + n > nd) rt_error(e, "arraycopy: last destination index %lld out of bounds for %s", (long long)(d + n), aname(dst, b2, 64));
  if (rt_type(src) == T_ARRAY) memmove(((Array *)dst)->items + d, ((Array *)src)->items + s, sizeof(V) * (size_t)n);
  else {
    int z = pa_size[src->aux];
    memmove(((PArr *)dst)->data + d * z, ((PArr *)src)->data + s * z, (size_t)(n * z));
  }
  return NIL;
}

static V new_like(V a, int64_t n) {
  if (n < 0) rt_error("java.lang.NegativeArraySizeException", "%lld", (long long)n);
  if (rt_type(a) == T_ARRAY) return rt_object_array(FIX(n));
  return rt_parr_new((int)a->aux, n);
}

V rt_aclone(V a) {
  int64_t n = alen(a, "array");
  V r = new_like(a, n);
  rt_arraycopy(a, FIX(0), r, FIX(0), FIX(n));
  return r;
}

/* java.util.Arrays/copyOf and copyOfRange */
V rt_arrays_copy_of(V a, V nv) {
  int64_t n = rt_to_i64(nv), len = alen(a, "original");
  V r = new_like(a, n);
  rt_arraycopy(a, FIX(0), r, FIX(0), FIX(len < n ? len : n));
  return r;
}
V rt_arrays_copy_of_range(V a, V fv, V tv) {
  int64_t from = rt_to_i64(fv), to = rt_to_i64(tv), len = alen(a, "original");
  int64_t n = to - from;
  if (n < 0) rt_error("java.lang.IllegalArgumentException", "%lld > %lld", (long long)from, (long long)to);
  V r = new_like(a, n);
  rt_arraycopy(a, fv, r, FIX(0), FIX(len - from < n ? len - from : n));
  return r;
}

/* java.util.Arrays/fill: (fill a v), (fill a from to v) */
V rt_arrays_fill4(V a, V fv, V tv, V x) {
  int64_t len = alen(a, "a"), from = rt_to_i64(fv), to = rt_to_i64(tv);
  if (from > to) rt_error("java.lang.IllegalArgumentException", "fromIndex(%lld) > toIndex(%lld)", (long long)from, (long long)to);
  if (from < 0) rt_error("java.lang.ArrayIndexOutOfBoundsException", "Array index out of range: %lld", (long long)from);
  if (to > len) rt_error("java.lang.ArrayIndexOutOfBoundsException", "Array index out of range: %lld", (long long)to);
  if (rt_type(a) == T_ARRAY) for (int64_t i = from; i < to; i++) ((Array *)a)->items[i] = x;
  else for (int64_t i = from; i < to; i++) pa_put((PArr *)a, i, x, true);
  return NIL;
}
V rt_arrays_fill2(V a, V x) { return rt_arrays_fill4(a, FIX(0), FIX(alen(a, "a")), x); }

/* java.util.Arrays/equals */
V rt_arrays_equals(V a, V b) {
  if (a == b) return TRUE_V;
  if (a == NIL || b == NIL) return FALSE_V;
  if (rt_type(a) != rt_type(b)) return FALSE_V;
  if (rt_type(a) == T_ARRAY) {
    Array *x = (Array *)a, *y = (Array *)b;
    if (x->n != y->n) return FALSE_V;
    for (int64_t i = 0; i < x->n; i++) if (!rt_equiv(x->items[i], y->items[i])) return FALSE_V;
    return TRUE_V;
  }
  PArr *x = as_parr(a), *y = as_parr(b);
  if (x->h.aux != y->h.aux || x->n != y->n) return FALSE_V;
  if (x->h.aux == PA_FLOAT || x->h.aux == PA_DOUBLE) {  /* NaN equals NaN, 0.0 not -0.0 */
    for (int64_t i = 0; i < x->n; i++) {
      double p = rt_to_double(pa_get(x, i)), q = rt_to_double(pa_get(y, i));
      if (!(isnan(p) ? isnan(q) : (p == q && signbit(p) == signbit(q)))) return FALSE_V;
    }
    return TRUE_V;
  }
  return BOOL(memcmp(x->data, y->data, (size_t)(x->n * pa_size[x->h.aux])) == 0);
}

/* The bytes of a byte array, for C */
unsigned char *rt_bytes_data(V a) {
  PArr *p = as_parr(a);
  if (p->h.aux != PA_BYTE) rt_error("java.lang.ClassCastException", "expected a byte array");
  return p->data;
}
