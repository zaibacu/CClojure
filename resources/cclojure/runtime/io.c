/* Streams, as java.io has them: input streams and output streams of bytes,
 * readers and writers of characters (decoded from and encoded to bytes in
 * UTF-8, ISO-8859-1 or US-ASCII), and java.io.File.
 *
 * A Stream is one of:
 *   SK_FD      a file descriptor: a file, a pipe, a socket, stdin (unbuffered)
 *   SK_STDIO   stdout or stderr, through C's stdio (output only)
 *   SK_BYTES   reads a byte array (ByteArrayInputStream)
 *   SK_SINK    collects bytes: ByteArrayOutputStream, or StringWriter
 *   SK_BUFIN   a buffer over an input stream (BufferedInputStream)
 *   SK_BUFOUT  a buffer over an output stream (BufferedOutputStream)
 *   SK_DECODE  a reader: decodes an input stream, or reads a string
 *   SK_ENCODE  a writer: encodes onto an output stream, buffered
 *   SK_PUSH    a reader that can push back a character (PushbackReader)
 *   SK_FN      a stream of Clojure functions {:read :write :flush :close :available}
 *
 * Buffers are byte arrays (PArr) of the collector, held by the stream. */
#include <dirent.h>
#include "cclj.h"
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <strings.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/stat.h>
#include <unistd.h>

enum { SK_FD, SK_STDIO, SK_BYTES, SK_SINK, SK_BUFIN, SK_BUFOUT, SK_DECODE, SK_ENCODE, SK_PUSH, SK_FN };
enum { CS_UTF8, CS_LATIN1, CS_ASCII };
#define BUFSZ 8192

static unsigned char *bytes_of(V arr) {
  return rt_type(arr) == T_STRING ? (unsigned char *)((Str *)arr)->data : ((PArr *)arr)->data;
}
static int64_t cap_of(V arr) { return ((PArr *)arr)->n; }

static Stream *mk(int kind, int dir, const char *cls) {
  Stream *s = NEW(Stream, T_STREAM);
  s->kind = (uint8_t)kind; s->dir = (uint8_t)dir; s->cls = cls;
  s->fd = -1; s->pushback = -1; s->inner = NIL; s->arr = NIL; s->fns = NIL;
  return s;
}

static void io_error(const char *msg) { rt_error("java.io.IOException", "%s", msg); }

static Stream *as_stream(V x, int dirs, const char *want) {
  if (rt_type(x) != T_STREAM || !(((Stream *)x)->dir & dirs)) {
    if (x == NIL) rt_error("java.lang.NullPointerException", "Cannot invoke \"%s\" because the stream is null", want);
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class java.io.%s",
             rt_cstr(rt_str_n(1, (V[]){rt_type_of(x)})), want);
  }
  return (Stream *)x;
}

static void ensure_open(Stream *s) {
  if (s->closed) io_error(s->kind == SK_FD ? "Stream Closed" : "Stream closed");
}

static V fn_of(Stream *s, const char *k) { return rt_get2(s->fns, rt_keyword(NULL, k)); }

/* ---------------------------------------------------------- byte layer */

static int64_t s_read(Stream *s, V arr, int64_t off, int64_t len);
static void s_write(Stream *s, const unsigned char *p, int64_t n);
static void s_flush(Stream *s);

static int64_t fd_read(int fd, unsigned char *p, int64_t n) {
  ssize_t r;
  rt_blocking_enter();
  do r = read(fd, p, (size_t)n); while (r < 0 && errno == EINTR);
  int e = errno;
  rt_blocking_leave();
  if (r < 0) io_error(strerror(e));
  return r == 0 ? -1 : r;
}

static void fd_write(int fd, const unsigned char *p, int64_t n) {
  rt_blocking_enter();
  while (n > 0) {
    ssize_t r = write(fd, p, (size_t)n);
    if (r < 0) {
      if (errno == EINTR) continue;
      int e = errno;
      rt_blocking_leave();
      io_error(e == EPIPE ? "Broken pipe" : strerror(e));
    }
    p += r; n -= r;
  }
  rt_blocking_leave();
}

/* Reads up to len bytes into arr at off: the count, or -1 at the end.
 * Blocks until there is at least one byte (or the end). */
static int64_t s_read(Stream *s, V arr, int64_t off, int64_t len) {
  if (len == 0) return 0;
  switch (s->kind) {
  case SK_FD: ensure_open(s); return fd_read(s->fd, bytes_of(arr) + off, len);
  case SK_BYTES: {
    if (s->pos >= s->lim) return -1;
    int64_t n = s->lim - s->pos < len ? s->lim - s->pos : len;
    memcpy(bytes_of(arr) + off, bytes_of(s->arr) + s->pos, (size_t)n);
    s->pos += n;
    return n;
  }
  case SK_BUFIN: {
    ensure_open(s);
    if (s->pos >= s->lim) {
      if (len >= cap_of(s->arr)) return s_read((Stream *)s->inner, arr, off, len);
      int64_t n = s_read((Stream *)s->inner, s->arr, 0, cap_of(s->arr));
      if (n < 0) return -1;
      s->pos = 0; s->lim = n;
    }
    int64_t n = s->lim - s->pos < len ? s->lim - s->pos : len;
    memcpy(bytes_of(arr) + off, bytes_of(s->arr) + s->pos, (size_t)n);
    s->pos += n;
    return n;
  }
  case SK_FN: {
    ensure_open(s);
    V r = rt_call(fn_of(s, "read"), 3, (V[]){arr, FIX(off), FIX(len)});
    return rt_to_i64(r);
  }
  }
  rt_error("java.lang.UnsupportedOperationException", "not an input stream");
}

static void sink_put(Stream *s, const unsigned char *p, int64_t n) {
  if (s->lim + n > cap_of(s->arr)) {
    int64_t c = cap_of(s->arr) * 2;
    if (c < s->lim + n) c = s->lim + n;
    V na = rt_parr_new(PA_BYTE, c);
    memcpy(bytes_of(na), bytes_of(s->arr), (size_t)s->lim);
    s->arr = na;
  }
  memcpy(bytes_of(s->arr) + s->lim, p, (size_t)n);
  s->lim += n;
}

/* Writes n bytes: all of them, or throws. */
static void s_write(Stream *s, const unsigned char *p, int64_t n) {
  switch (s->kind) {
  case SK_FD: ensure_open(s); fd_write(s->fd, p, n); return;
  case SK_STDIO:
    rt_blocking_enter();
    fwrite(p, 1, (size_t)n, s->fp);
    rt_blocking_leave();
    return;
  case SK_SINK: sink_put(s, p, n); return;
  case SK_BUFOUT: case SK_ENCODE: {
    if (s->kind == SK_ENCODE) ensure_open(s);   /* BufferedOutputStream does not check */
    int64_t cap = cap_of(s->arr);
    if (s->lim + n > cap) {
      s_flush(s);
      if (n >= cap) { s_write((Stream *)s->inner, p, n); return; }
    }
    memcpy(bytes_of(s->arr) + s->lim, p, (size_t)n);
    s->lim += n;
    return;
  }
  case SK_FN: {
    ensure_open(s);
    V a = rt_parr_new(PA_BYTE, n);
    memcpy(bytes_of(a), p, (size_t)n);
    rt_call(fn_of(s, "write"), 3, (V[]){a, FIX(0), FIX(n)});
    return;
  }
  }
  rt_error("java.lang.UnsupportedOperationException", "not an output stream");
}

/* Writes out a buffer's bytes, without flushing what is under it. */
static void s_drain(Stream *s) {
  if ((s->kind == SK_BUFOUT || s->kind == SK_ENCODE) && s->lim > 0) {
    int64_t n = s->lim;
    s->lim = 0;
    s_write((Stream *)s->inner, bytes_of(s->arr), n);
  }
}

static void s_flush(Stream *s) {
  switch (s->kind) {
  case SK_STDIO:
    rt_blocking_enter();
    fflush(s->fp);
    rt_blocking_leave();
    return;
  case SK_BUFOUT: case SK_ENCODE:
    ensure_open(s);
    s_drain(s);
    s_flush((Stream *)s->inner);
    return;
  case SK_FN: {
    V f = fn_of(s, "flush");
    if (f != NIL) rt_call(f, 0, NULL);
    return;
  }
  }
}

/* ------------------------------------------------------------ decoding */

/* Whether a reader's buffer has a byte at pos, reading more when not. */
static bool have(Stream *s) {
  if (s->pos < s->lim) return true;
  if (s->inner == NIL) return false;   /* over a string */
  int64_t n = s_read((Stream *)s->inner, s->arr, 0, cap_of(s->arr));
  if (n <= 0) return false;
  s->pos = 0; s->lim = n;
  return true;
}

/* The next code point, or -1 at the end. Malformed UTF-8 reads as U+FFFD,
 * one for each maximal ill-formed subpart, as Java's decoder does. */
static int64_t dec_next(Stream *s) {
  if (s->pushback >= 0) { int64_t c = s->pushback; s->pushback = -1; return c; }
  if (s->kind == SK_PUSH) return rt_to_i64(rt_io_read_char(s->inner));
  if (!have(s)) return -1;
  uint32_t c = bytes_of(s->arr)[s->pos++];
  if (s->charset == CS_LATIN1) return c;
  if (s->charset == CS_ASCII) return c < 128 ? c : 0xFFFD;
  if (c < 0x80) return c;
  int n;
  uint32_t lo = 0x80, hi = 0xBF, cp;
  if (c >= 0xC2 && c <= 0xDF) { n = 2; cp = c & 0x1F; }
  else if (c >= 0xE0 && c <= 0xEF) { n = 3; cp = c & 0x0F; if (c == 0xE0) lo = 0xA0; }
  else if (c >= 0xF0 && c <= 0xF4) { n = 4; cp = c & 0x07; if (c == 0xF0) lo = 0x90; if (c == 0xF4) hi = 0x8F; }
  else return 0xFFFD;
  for (int i = 1; i < n; i++) {
    if (!have(s)) return 0xFFFD;
    unsigned char d = bytes_of(s->arr)[s->pos];
    if (d < lo || d > hi) return 0xFFFD;
    lo = 0x80; hi = 0xBF;
    cp = (cp << 6) | (d & 0x3F);
    s->pos++;
  }
  return (cp >= 0xD800 && cp <= 0xDFFF) ? 0xFFFD : cp;
}

static void put_utf8(Buf *b, uint32_t c) {
  char t[4];
  int n;
  if (c < 0x80) { t[0] = (char)c; n = 1; }
  else if (c < 0x800) { t[0] = (char)(0xC0 | c >> 6); t[1] = (char)(0x80 | (c & 63)); n = 2; }
  else if (c < 0x10000) { t[0] = (char)(0xE0 | c >> 12); t[1] = (char)(0x80 | ((c >> 6) & 63)); t[2] = (char)(0x80 | (c & 63)); n = 3; }
  else { t[0] = (char)(0xF0 | c >> 18); t[1] = (char)(0x80 | ((c >> 12) & 63)); t[2] = (char)(0x80 | ((c >> 6) & 63)); t[3] = (char)(0x80 | (c & 63)); n = 4; }
  buf_put(b, t, (size_t)n);
}

/* --------------------------------------------------------- constructors */

V rt_io_fd_stream(V fd, V dir, V own) {
  int d = (int)FIXVAL(dir);
  Stream *s = mk(SK_FD, d, d == S_IN ? "java.io.FileInputStream" : "java.io.FileOutputStream");
  s->fd = (int)rt_to_i64(fd);
  s->own = TRUTHY(own);
  return (V)s;
}

/* (fd-stream* fd dir own? class-name inner): a stream on a descriptor that
 * closes `inner` (a stream) when it is closed */
V rt_io_fd_stream5(V fd, V dir, V own, V cls, V inner) {
  Stream *s = (Stream *)rt_io_fd_stream(fd, dir, own);
  if (cls != NIL) s->cls = strdup(rt_cstr(cls));
  s->inner = inner;
  return (V)s;
}

V rt_io_closed_p(V x) {
  Stream *s = as_stream(x, S_IN | S_OUT | S_READER | S_WRITER, "Closeable");
  while (!s->closed && s->inner != NIL && (s->kind == SK_BUFIN || s->kind == SK_BUFOUT)) s = (Stream *)s->inner;
  return BOOL(s->closed);
}

static const char *path_of(V p) {
  if (rt_type(p) == T_FILE) p = ((File *)p)->path;
  if (rt_type(p) != T_STRING) rt_error("java.lang.IllegalArgumentException", "Cannot open <%s> as a file",
                                       rt_cstr(rt_pr_str_n(1, &p)));
  return rt_cstr(p);
}

/* (open-file* path mode): mode 0 read (FileInputStream), 1 write, 2 append */
V rt_io_open(V path, V mode) {
  const char *p = path_of(path);
  int m = (int)FIXVAL(mode);
  int flags = m == 0 ? O_RDONLY : (O_WRONLY | O_CREAT | (m == 2 ? O_APPEND : O_TRUNC));
  rt_blocking_enter();
  int fd = open(p, flags | O_CLOEXEC, 0666);
  int e = errno;
  struct stat st;
  bool dir = fd >= 0 && fstat(fd, &st) == 0 && S_ISDIR(st.st_mode);
  if (dir) close(fd);
  rt_blocking_leave();
  if (dir) rt_error("java.io.FileNotFoundException", "%s (Is a directory)", p);
  if (fd < 0) rt_error("java.io.FileNotFoundException", "%s (%s)", p, strerror(e));
  return rt_io_fd_stream(FIX(fd), FIX(m == 0 ? S_IN : S_OUT), TRUE_V);
}

/* (bytes-input-stream* arr off len) */
V rt_io_bytes_in(V arr, V off, V len) {
  Stream *s = mk(SK_BYTES, S_IN, "java.io.ByteArrayInputStream");
  s->arr = arr;
  s->pos = rt_to_i64(off);
  s->lim = s->pos + rt_to_i64(len);
  return (V)s;
}

/* (sink* capacity writer?): a ByteArrayOutputStream, or a StringWriter */
V rt_io_sink(V cap, V writer) {
  int64_t c = rt_to_i64(cap);
  if (c < 0) rt_error("java.lang.IllegalArgumentException", "Negative initial size: %lld", (long long)c);
  Stream *s = mk(SK_SINK, TRUTHY(writer) ? S_WRITER : S_OUT,
                 TRUTHY(writer) ? "java.io.StringWriter" : "java.io.ByteArrayOutputStream");
  s->arr = rt_parr_new(PA_BYTE, c ? c : 1);
  return (V)s;
}
V rt_io_sink_bytes(V x) {
  if (rt_type(x) == T_BIG) return rt_big_bytes(x);     /* (.toByteArray x) */
  Stream *s = as_stream(x, S_OUT | S_WRITER, "ByteArrayOutputStream");
  V a = rt_parr_new(PA_BYTE, s->lim);
  memcpy(bytes_of(a), bytes_of(s->arr), (size_t)s->lim);
  return a;
}
V rt_io_sink_size(V x) { return FIX(as_stream(x, S_OUT | S_WRITER, "ByteArrayOutputStream")->lim); }
V rt_io_sink_reset(V x) { as_stream(x, S_OUT | S_WRITER, "ByteArrayOutputStream")->lim = 0; return NIL; }

V rt_io_string_reader(V str) {
  if (rt_type(str) != T_STRING) str = rt_str_n(1, &str);
  Stream *s = mk(SK_DECODE, S_READER, "java.io.StringReader");
  s->arr = str;
  s->lim = ((Str *)str)->len;
  return (V)s;
}

static int charset_of(V cs) {
  if (cs == NIL) return CS_UTF8;
  const char *n = rt_cstr(rt_type(cs) == T_STRING ? cs : rt_name(cs));
  if (!strcasecmp(n, "utf-8") || !strcasecmp(n, "utf8")) return CS_UTF8;
  if (!strcasecmp(n, "iso-8859-1") || !strcasecmp(n, "latin1") || !strcasecmp(n, "iso8859_1")) return CS_LATIN1;
  if (!strcasecmp(n, "us-ascii") || !strcasecmp(n, "ascii")) return CS_ASCII;
  rt_error("java.io.UnsupportedEncodingException", "%s", n);
}

/* (reader* input-stream charset): a BufferedReader over an InputStreamReader */
V rt_io_reader(V in, V cs) {
  as_stream(in, S_IN, "InputStream");
  Stream *s = mk(SK_DECODE, S_READER, "java.io.BufferedReader");
  s->charset = (uint8_t)charset_of(cs);
  s->inner = in;
  s->arr = rt_parr_new(PA_BYTE, BUFSZ);
  return (V)s;
}

/* (writer* output-stream charset): a BufferedWriter over an OutputStreamWriter */
V rt_io_writer(V out, V cs) {
  as_stream(out, S_OUT, "OutputStream");
  Stream *s = mk(SK_ENCODE, S_WRITER, "java.io.BufferedWriter");
  s->charset = (uint8_t)charset_of(cs);
  s->inner = out;
  s->arr = rt_parr_new(PA_BYTE, BUFSZ);
  return (V)s;
}

V rt_io_buffered(V x) {
  Stream *in = as_stream(x, S_IN | S_OUT, "InputStream");
  bool input = in->dir == S_IN;
  Stream *s = mk(input ? SK_BUFIN : SK_BUFOUT, in->dir,
                 input ? "java.io.BufferedInputStream" : "java.io.BufferedOutputStream");
  s->inner = x;
  s->arr = rt_parr_new(PA_BYTE, BUFSZ);
  return (V)s;
}

V rt_io_pushback(V r) {
  as_stream(r, S_READER, "Reader");
  Stream *s = mk(SK_PUSH, S_READER, "java.io.PushbackReader");
  s->inner = r;
  return (V)s;
}

/* (fn-stream* dir fns class-name): dir :input-stream, :output-stream, :reader or :writer */
V rt_io_fn_stream(V dir, V fns, V cls) {
  const char *d = rt_cstr(rt_name(dir));
  int k = !strcmp(d, "input-stream") ? S_IN : !strcmp(d, "output-stream") ? S_OUT
        : !strcmp(d, "reader") ? S_READER : S_WRITER;
  Stream *s = mk(SK_FN, k, strdup(rt_cstr(cls)));
  s->fns = fns;
  return (V)s;
}

/* :input-stream, :output-stream, :reader or :writer; nil for anything else */
V rt_io_kind(V x) {
  if (rt_type(x) != T_STREAM) return NIL;
  if (((Stream *)x)->dir & S_CHAN)
    return rt_keyword(NULL, strstr(((Stream *)x)->cls, "RandomAccess") ? "random-access" : "channel");
  switch (((Stream *)x)->dir) {
  case S_IN: return rt_keyword(NULL, "input-stream");
  case S_OUT: return rt_keyword(NULL, "output-stream");
  case S_READER: return rt_keyword(NULL, "reader");
  default: return rt_keyword(NULL, "writer");
  }
}

/* The descriptor under a stream (through buffers), or -1; a closed one throws */
V rt_io_fd(V x) {
  if (rt_type(x) != T_STREAM) return FIX(-1);
  Stream *s = (Stream *)x;
  if (s->kind == SK_BUFIN || s->kind == SK_BUFOUT) return rt_io_fd(s->inner);
  return FIX(s->kind == SK_FD && !s->closed ? s->fd : -1);
}

/* -------------------------------------------------------- byte streams */

V rt_io_read_byte(V x) {
  Stream *s = as_stream(x, S_IN, "InputStream");
  if (s->kind == SK_BYTES) return FIX(s->pos < s->lim ? bytes_of(s->arr)[s->pos++] : -1);
  if (s->kind == SK_BUFIN && s->pos < s->lim && !s->closed) return FIX(bytes_of(s->arr)[s->pos++]);
  V one = rt_parr_new(PA_BYTE, 1);
  int64_t n = s_read(s, one, 0, 1);
  return FIX(n <= 0 ? -1 : bytes_of(one)[0]);
}

/* (read-bytes* in arr off len): what InputStream.read(b, off, len) returns */
V rt_io_read(V x, V arr, V off, V len) {
  Stream *s = as_stream(x, S_IN, "InputStream");
  int64_t o = rt_to_i64(off), n = rt_to_i64(len);
  if (o < 0 || n < 0 || o + n > ((PArr *)arr)->n)
    rt_error("java.lang.IndexOutOfBoundsException", "Range [%lld, %lld + %lld) out of bounds for length %lld",
             (long long)o, (long long)o, (long long)n, (long long)((PArr *)arr)->n);
  return FIX(s_read(s, arr, o, n));
}

V rt_io_write_byte(V x, V b) {
  Stream *s = as_stream(x, S_OUT, "OutputStream");
  unsigned char c = (unsigned char)rt_to_i64(b);
  s_write(s, &c, 1);
  return NIL;
}

V rt_io_write(V x, V arr, V off, V len) {
  Stream *s = as_stream(x, S_OUT, "OutputStream");
  int64_t o = rt_to_i64(off), n = rt_to_i64(len);
  if (o < 0 || n < 0 || o + n > ((PArr *)arr)->n)
    rt_error("java.lang.IndexOutOfBoundsException", "Range [%lld, %lld + %lld) out of bounds for length %lld",
             (long long)o, (long long)o, (long long)n, (long long)((PArr *)arr)->n);
  s_write(s, bytes_of(arr) + o, n);
  return NIL;
}

V rt_io_available(V x) {
  Stream *s = as_stream(x, S_IN, "InputStream");
  switch (s->kind) {
  case SK_BYTES: return FIX(s->lim - s->pos);
  case SK_BUFIN: ensure_open(s); return FIX(s->lim - s->pos + FIXVAL(rt_io_available(s->inner)));
  case SK_FD: {
    ensure_open(s);
    int n = 0;
    if (ioctl(s->fd, FIONREAD, &n) == 0) return FIX(n);
    struct stat st;
    if (fstat(s->fd, &st) == 0 && S_ISREG(st.st_mode)) {
      off_t p = lseek(s->fd, 0, SEEK_CUR);
      return FIX(p >= 0 && st.st_size > p ? st.st_size - p : 0);
    }
    return FIX(0);
  }
  case SK_FN: { V f = fn_of(s, "available"); return f == NIL ? FIX(0) : rt_call(f, 0, NULL); }
  }
  return FIX(0);
}

V rt_io_flush(V x) {
  if (rt_type(x) == T_STREAM) s_flush((Stream *)x);
  return NIL;
}

/* .close: of a stream, and through it of what it wraps */
V rt_io_close(V x) {
  if (rt_type(x) != T_STREAM) rt_error("java.lang.IllegalArgumentException", "No matching method close found for %s",
                                       rt_cstr(rt_str_n(1, (V[]){rt_type_of(x)})));
  Stream *s = (Stream *)x;
  if (s->kind == SK_STDIO) { s_flush(s); return NIL; }
  if (s->closed) return NIL;
  switch (s->kind) {
  case SK_FD:
    s->closed = 1;
    if (s->own && s->fd >= 0) { rt_blocking_enter(); close(s->fd); rt_blocking_leave(); }
    if (s->inner != NIL) rt_io_close(s->inner);
    break;
  case SK_BUFOUT: case SK_ENCODE: {
    rt_handler h;
    rt_push_handler(&h);
    if (!RT_SETJMP(h.jb)) { s_flush(s); rt_pop_handler(&h); }
    else { V e = rt_exc; s->closed = 1; rt_io_close(s->inner); rt_throw(e); }
    s->closed = 1;
    rt_io_close(s->inner);
    break;
  }
  case SK_BUFIN: case SK_PUSH: s->closed = 1; rt_io_close(s->inner); break;
  case SK_DECODE: s->closed = 1; if (s->inner != NIL) rt_io_close(s->inner); break;
  case SK_FN: { s->closed = 1; V f = fn_of(s, "close"); if (f != NIL) rt_call(f, 0, NULL); break; }
  default: break;   /* closing a byte array stream does nothing */
  }
  return NIL;
}

/* ------------------------------------------------------- char streams */

static void reader_open(Stream *s) {
  if (s->closed) io_error("Stream closed");
}

V rt_io_read_char(V x) {
  Stream *s = as_stream(x, S_READER, "Reader");
  reader_open(s);
  if (s->kind == SK_FN) return rt_call(fn_of(s, "read"), 0, NULL);
  int64_t c = dec_next(s);
  if (s->skip_lf) { s->skip_lf = 0; if (c == '\n') c = dec_next(s); }
  return FIX(c);
}

V rt_io_unread_char(V x, V c) {
  Stream *s = as_stream(x, S_READER, "Reader");
  reader_open(s);
  if (s->kind != SK_PUSH) rt_error("java.lang.IllegalArgumentException", "not a PushbackReader");
  if (s->pushback >= 0) io_error("Pushback buffer overflow");
  s->pushback = rt_type(c) == T_CHAR ? ((Char *)c)->cp : rt_to_i64(c);
  return NIL;
}

/* BufferedReader.readLine: the line without its end (\n, \r or \r\n), or
 * nil at the end of the input. */
V rt_io_read_line(V x) {
  Stream *s = as_stream(x, S_READER, "Reader");
  reader_open(s);
  Buf b = {0};
  bool any = false;
  for (;;) {
    /* a fast path: a run of ASCII bytes in the buffer */
    if (s->kind == SK_DECODE && s->pushback < 0 && !s->skip_lf && s->charset != CS_ASCII) {
      unsigned char *d = bytes_of(s->arr);
      int64_t i = s->pos;
      while (i < s->lim && d[i] < 0x80 && d[i] != '\n' && d[i] != '\r') i++;
      if (i > s->pos) { buf_put(&b, (char *)d + s->pos, (size_t)(i - s->pos)); s->pos = i; any = true; }
    }
    int64_t c = s->kind == SK_FN ? rt_to_i64(rt_call(fn_of(s, "read"), 0, NULL)) : dec_next(s);
    if (s->skip_lf) { s->skip_lf = 0; if (c == '\n') continue; }
    if (c < 0) break;
    if (c == '\n') { any = true; break; }
    if (c == '\r') { s->skip_lf = 1; any = true; break; }
    any = true;
    put_utf8(&b, (uint32_t)c);
  }
  V r = any ? rt_str_from(b.data ? b.data : "", (int64_t)b.len) : NIL;
  free(b.data);
  return r;
}

/* Writes the UTF-8 text p[0..n) to a writer (or an output stream, as UTF-8). */
void rt_io_write_utf8(V x, const char *p, size_t n) {
  Stream *s = as_stream(x, S_WRITER | S_OUT, "Writer");
  if (s->kind == SK_FN && s->dir == S_WRITER) {
    rt_call(fn_of(s, "write"), 1, (V[]){rt_str_from(p, (int64_t)n)});
    return;
  }
  if (s->kind == SK_ENCODE && s->charset != CS_UTF8) {
    const unsigned char *q = (const unsigned char *)p, *end = q + n;
    while (q < end) {
      uint32_t c = *q;
      int k = c < 0x80 ? 1 : c < 0xE0 ? 2 : c < 0xF0 ? 3 : 4;
      if (k > 1) {
        c &= (0xFF >> (k + 1));
        for (int i = 1; i < k && q + i < end; i++) c = (c << 6) | (q[i] & 63);
      }
      q += k;
      unsigned char o = (s->charset == CS_LATIN1 ? c < 256 : c < 128) ? (unsigned char)c : '?';
      s_write(s, &o, 1);
    }
    return;
  }
  s_write(s, (const unsigned char *)p, (int64_t)n);
}

/* (write-str* w x): the text of a string or a character, or a code point */
V rt_io_write_str(V w, V x) {
  if (rt_type(x) == T_STRING) { rt_io_write_utf8(w, ((Str *)x)->data, (size_t)((Str *)x)->len); return NIL; }
  Buf b = {0};
  if (rt_type(x) == T_LONG) put_utf8(&b, (uint32_t)rt_to_i64(x));
  else rt_print_plain(&b, x, false);
  rt_io_write_utf8(w, b.data, b.len);
  free(b.data);
  return NIL;
}

/* Everything left in a reader (or an input stream, as UTF-8), as a string */
V rt_io_slurp(V x) {
  Stream *s = as_stream(x, S_IN | S_READER, "Reader");
  Buf b = {0};
  if (s->dir == S_IN) {
    V tmp = rt_parr_new(PA_BYTE, BUFSZ);
    int64_t n;
    while ((n = s_read(s, tmp, 0, BUFSZ)) >= 0) buf_put(&b, (char *)bytes_of(tmp), (size_t)n);
  } else {
    int64_t c;
    while ((c = FIXVAL(rt_io_read_char(x))) >= 0) put_utf8(&b, (uint32_t)c);
  }
  V r = rt_str_from(b.data ? b.data : "", (int64_t)b.len);
  free(b.data);
  return r;
}

/* The text a StringWriter or ByteArrayOutputStream holds */
V rt_io_sink_string(Stream *s) { return rt_str_from((char *)bytes_of(s->arr), s->lim); }

/* ------------------------------------------------ Java's generic methods */

/* .write: (.write out b), (.write out bytes), (.write w s) */
V rt_io_write_any(V x, V a) {
  if (rt_io_kind(x) != NIL && ((Stream *)x)->dir == S_WRITER) return rt_io_write_str(x, a);
  if (rt_type(a) == T_PARR) return rt_io_write(x, a, FIX(0), FIX(((PArr *)a)->n));
  return rt_io_write_byte(x, a);
}
/* (.write out bytes off len), (.write w s off len) */
V rt_io_write_any4(V x, V a, V off, V len) {
  if (rt_type(a) == T_STRING) {
    int64_t o = rt_to_i64(off), n = rt_to_i64(len);
    return rt_io_write_str(x, rt_subs3(a, FIX(o), FIX(o + n)));
  }
  return rt_io_write(x, a, off, len);
}
/* .read: a byte (input stream) or a character (reader), -1 at the end */
V rt_io_read_any(V x) {
  if (rt_io_kind(x) != NIL && ((Stream *)x)->dir == S_READER) return rt_io_read_char(x);
  return rt_io_read_byte(x);
}

/* String.getBytes(charset): unmappable characters as ? */
V rt_str_get_bytes(V s, V cs) {
  int c = charset_of(cs);
  Str *t = (Str *)(rt_type(s) == T_STRING ? s : rt_str_n(1, &s));
  if (c == CS_UTF8) {
    V a = rt_parr_new(PA_BYTE, t->len);
    memcpy(bytes_of(a), t->data, (size_t)t->len);
    return a;
  }
  Stream *sink = (Stream *)rt_io_sink(FIX(t->len), FALSE_V);
  Stream *w = mk(SK_ENCODE, S_WRITER, "java.io.OutputStreamWriter");
  w->charset = (uint8_t)c; w->inner = (V)sink; w->arr = rt_parr_new(PA_BYTE, BUFSZ);
  rt_io_write_utf8((V)w, t->data, (size_t)t->len);
  s_drain(w);
  return rt_io_sink_bytes((V)sink);
}

/* new String(bytes, charset): malformed input as U+FFFD */
V rt_bytes_to_str(V arr, V cs) {
  V in = rt_io_bytes_in(arr, FIX(0), FIX(((PArr *)arr)->n));
  Stream *r = (Stream *)rt_io_reader(in, cs);
  return rt_io_slurp((V)r);
}

/* InputStream.readAllBytes */
V rt_io_read_all(V x) {
  Stream *s = as_stream(x, S_IN, "InputStream");
  Stream *sink = (Stream *)rt_io_sink(FIX(BUFSZ), FALSE_V);
  V tmp = rt_parr_new(PA_BYTE, BUFSZ);
  int64_t n;
  while ((n = s_read(s, tmp, 0, BUFSZ)) >= 0) sink_put(sink, bytes_of(tmp), n);
  return rt_io_sink_bytes((V)sink);
}

/* ---------------------------------------------- *in*, *out* and *err* */

V rt_in_root, rt_out_root, rt_err_root, rt_stdin_stream;
V rt_sym_in, rt_sym_out, rt_sym_err;

void rt_io_init(void) {
  static V roots[7];
  Stream *in = mk(SK_FD, S_IN, "java.io.BufferedInputStream");
  in->fd = 0;
  Stream *r = (Stream *)rt_io_reader((V)in, NIL);
  r->cls = "clojure.lang.LineNumberingPushbackReader";
  Stream *out = mk(SK_STDIO, S_WRITER, "java.io.PrintWriter");
  out->fp = stdout;
  Stream *err = mk(SK_STDIO, S_WRITER, "java.io.PrintWriter");
  err->fp = stderr;
  rt_stdin_stream = (V)in;
  rt_in_root = (V)r; rt_out_root = (V)out; rt_err_root = (V)err;
  rt_sym_in = rt_symbol("clojure.core", "*in*");
  rt_sym_out = rt_symbol("clojure.core", "*out*");
  rt_sym_err = rt_symbol("clojure.core", "*err*");
  roots[0] = rt_in_root; roots[1] = rt_out_root; roots[2] = rt_err_root; roots[3] = rt_stdin_stream;
  roots[4] = rt_sym_in; roots[5] = rt_sym_out; roots[6] = rt_sym_err;
  rt_gc_add_root(roots, sizeof roots);
}

V rt_cur_in(void) { return rt_dyn_get(rt_sym_in, rt_in_root); }
V rt_cur_out(void) { return rt_dyn_get(rt_sym_out, rt_out_root); }
V rt_cur_err(void) { return rt_dyn_get(rt_sym_err, rt_err_root); }
V rt_stdin(void) { return rt_stdin_stream; }

/* --------------------------------------------------------- java.io.File */

V rt_file_new(V path) {
  if (rt_type(path) != T_STRING) rt_error("java.lang.NullPointerException", "Cannot create a File from null");
  File *f = NEW(File, T_FILE);
  f->path = path;
  return (V)f;
}
/* (list-files* dir): the files in a directory as files under it, in no
   certain order; nil for what is no directory or cannot be read */
V rt_file_list(V dir) {
  const char *path = path_of(dir);
  DIR *d = opendir(path);
  if (!d) return NIL;
  size_t n = strlen(path);
  V out = rt_vector_n(0, NULL);
  struct dirent *e;
  while ((e = readdir(d))) {
    if (!strcmp(e->d_name, ".") || !strcmp(e->d_name, "..")) continue;
    size_t k = strlen(e->d_name);
    char *p = malloc(n + k + 2);
    if (!p) abort();
    snprintf(p, n + k + 2, "%s%s%s", path, n && path[n - 1] == '/' ? "" : "/", e->d_name);
    V f = rt_file_new(rt_str_cstr(p));
    free(p);
    out = rt_conj(out, f);
  }
  closedir(d);
  return out;
}

V rt_file_p(V x) { return BOOL(rt_type(x) == T_FILE); }
V rt_file_path(V x) {
  if (rt_type(x) != T_FILE) rt_error("java.lang.ClassCastException", "not a java.io.File");
  return ((File *)x)->path;
}
