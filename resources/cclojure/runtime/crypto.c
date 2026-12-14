/* java.security and javax.crypto, as the JDK's providers have them:
 * MessageDigest (MD2, MD5, SHA-1, SHA-2, SHA-3, SHAKE), Mac (Hmac*),
 * Cipher AES/GCM/NoPadding, KeyGenerator, SecretKeyFactory PBKDF2WithHmac*,
 * MessageDigest.isEqual and SecureRandom. Keys, data and results are byte
 * arrays (PArr); errors are the JDK's exceptions and messages. */
#include "cclj.h"
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>

/* Generated from their definitions (dev scratch: cube and square roots of
   primes, |sin|, the JDK's MD2 table) */
static const uint32_t K256[64] = {
  0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5,
  0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
  0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3,
  0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
  0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc,
  0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
  0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7,
  0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
  0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13,
  0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
  0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3,
  0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
  0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5,
  0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
  0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208,
  0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2};
static const uint64_t K512[80] = {
  0x428a2f98d728ae22, 0x7137449123ef65cd, 0xb5c0fbcfec4d3b2f, 0xe9b5dba58189dbbc,
  0x3956c25bf348b538, 0x59f111f1b605d019, 0x923f82a4af194f9b, 0xab1c5ed5da6d8118,
  0xd807aa98a3030242, 0x12835b0145706fbe, 0x243185be4ee4b28c, 0x550c7dc3d5ffb4e2,
  0x72be5d74f27b896f, 0x80deb1fe3b1696b1, 0x9bdc06a725c71235, 0xc19bf174cf692694,
  0xe49b69c19ef14ad2, 0xefbe4786384f25e3, 0x0fc19dc68b8cd5b5, 0x240ca1cc77ac9c65,
  0x2de92c6f592b0275, 0x4a7484aa6ea6e483, 0x5cb0a9dcbd41fbd4, 0x76f988da831153b5,
  0x983e5152ee66dfab, 0xa831c66d2db43210, 0xb00327c898fb213f, 0xbf597fc7beef0ee4,
  0xc6e00bf33da88fc2, 0xd5a79147930aa725, 0x06ca6351e003826f, 0x142929670a0e6e70,
  0x27b70a8546d22ffc, 0x2e1b21385c26c926, 0x4d2c6dfc5ac42aed, 0x53380d139d95b3df,
  0x650a73548baf63de, 0x766a0abb3c77b2a8, 0x81c2c92e47edaee6, 0x92722c851482353b,
  0xa2bfe8a14cf10364, 0xa81a664bbc423001, 0xc24b8b70d0f89791, 0xc76c51a30654be30,
  0xd192e819d6ef5218, 0xd69906245565a910, 0xf40e35855771202a, 0x106aa07032bbd1b8,
  0x19a4c116b8d2d0c8, 0x1e376c085141ab53, 0x2748774cdf8eeb99, 0x34b0bcb5e19b48a8,
  0x391c0cb3c5c95a63, 0x4ed8aa4ae3418acb, 0x5b9cca4f7763e373, 0x682e6ff3d6b2b8a3,
  0x748f82ee5defb2fc, 0x78a5636f43172f60, 0x84c87814a1f0ab72, 0x8cc702081a6439ec,
  0x90befffa23631e28, 0xa4506cebde82bde9, 0xbef9a3f7b2c67915, 0xc67178f2e372532b,
  0xca273eceea26619c, 0xd186b8c721c0c207, 0xeada7dd6cde0eb1e, 0xf57d4f7fee6ed178,
  0x06f067aa72176fba, 0x0a637dc5a2c898a6, 0x113f9804bef90dae, 0x1b710b35131c471b,
  0x28db77f523047d84, 0x32caab7b40c72493, 0x3c9ebe0a15c9bebc, 0x431d67c49c100d4c,
  0x4cc5d4becb3e42b6, 0x597f299cfc657e2a, 0x5fcb6fab3ad6faec, 0x6c44198c4a475817};
static const uint32_t IV256[8] = {
  0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
  0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19};
static const uint32_t IV224[8] = {
  0xc1059ed8, 0x367cd507, 0x3070dd17, 0xf70e5939,
  0xffc00b31, 0x68581511, 0x64f98fa7, 0xbefa4fa4};
static const uint64_t IV512[8] = {
  0x6a09e667f3bcc908, 0xbb67ae8584caa73b, 0x3c6ef372fe94f82b, 0xa54ff53a5f1d36f1,
  0x510e527fade682d1, 0x9b05688c2b3e6c1f, 0x1f83d9abfb41bd6b, 0x5be0cd19137e2179};
static const uint64_t IV384[8] = {
  0xcbbb9d5dc1059ed8, 0x629a292a367cd507, 0x9159015a3070dd17, 0x152fecd8f70e5939,
  0x67332667ffc00b31, 0x8eb44a8768581511, 0xdb0c2e0d64f98fa7, 0x47b5481dbefa4fa4};
static const uint32_t MD5_T[64] = {
  0xd76aa478, 0xe8c7b756, 0x242070db, 0xc1bdceee,
  0xf57c0faf, 0x4787c62a, 0xa8304613, 0xfd469501,
  0x698098d8, 0x8b44f7af, 0xffff5bb1, 0x895cd7be,
  0x6b901122, 0xfd987193, 0xa679438e, 0x49b40821,
  0xf61e2562, 0xc040b340, 0x265e5a51, 0xe9b6c7aa,
  0xd62f105d, 0x02441453, 0xd8a1e681, 0xe7d3fbc8,
  0x21e1cde6, 0xc33707d6, 0xf4d50d87, 0x455a14ed,
  0xa9e3e905, 0xfcefa3f8, 0x676f02d9, 0x8d2a4c8a,
  0xfffa3942, 0x8771f681, 0x6d9d6122, 0xfde5380c,
  0xa4beea44, 0x4bdecfa9, 0xf6bb4b60, 0xbebfbc70,
  0x289b7ec6, 0xeaa127fa, 0xd4ef3085, 0x04881d05,
  0xd9d4d039, 0xe6db99e5, 0x1fa27cf8, 0xc4ac5665,
  0xf4292244, 0x432aff97, 0xab9423a7, 0xfc93a039,
  0x655b59c3, 0x8f0ccc92, 0xffeff47d, 0x85845dd1,
  0x6fa87e4f, 0xfe2ce6e0, 0xa3014314, 0x4e0811a1,
  0xf7537e82, 0xbd3af235, 0x2ad7d2bb, 0xeb86d391};
static const uint8_t MD2_S[256] = {
  0x29, 0x2e, 0x43, 0xc9,
  0xa2, 0xd8, 0x7c, 0x01,
  0x3d, 0x36, 0x54, 0xa1,
  0xec, 0xf0, 0x06, 0x13,
  0x62, 0xa7, 0x05, 0xf3,
  0xc0, 0xc7, 0x73, 0x8c,
  0x98, 0x93, 0x2b, 0xd9,
  0xbc, 0x4c, 0x82, 0xca,
  0x1e, 0x9b, 0x57, 0x3c,
  0xfd, 0xd4, 0xe0, 0x16,
  0x67, 0x42, 0x6f, 0x18,
  0x8a, 0x17, 0xe5, 0x12,
  0xbe, 0x4e, 0xc4, 0xd6,
  0xda, 0x9e, 0xde, 0x49,
  0xa0, 0xfb, 0xf5, 0x8e,
  0xbb, 0x2f, 0xee, 0x7a,
  0xa9, 0x68, 0x79, 0x91,
  0x15, 0xb2, 0x07, 0x3f,
  0x94, 0xc2, 0x10, 0x89,
  0x0b, 0x22, 0x5f, 0x21,
  0x80, 0x7f, 0x5d, 0x9a,
  0x5a, 0x90, 0x32, 0x27,
  0x35, 0x3e, 0xcc, 0xe7,
  0xbf, 0xf7, 0x97, 0x03,
  0xff, 0x19, 0x30, 0xb3,
  0x48, 0xa5, 0xb5, 0xd1,
  0xd7, 0x5e, 0x92, 0x2a,
  0xac, 0x56, 0xaa, 0xc6,
  0x4f, 0xb8, 0x38, 0xd2,
  0x96, 0xa4, 0x7d, 0xb6,
  0x76, 0xfc, 0x6b, 0xe2,
  0x9c, 0x74, 0x04, 0xf1,
  0x45, 0x9d, 0x70, 0x59,
  0x64, 0x71, 0x87, 0x20,
  0x86, 0x5b, 0xcf, 0x65,
  0xe6, 0x2d, 0xa8, 0x02,
  0x1b, 0x60, 0x25, 0xad,
  0xae, 0xb0, 0xb9, 0xf6,
  0x1c, 0x46, 0x61, 0x69,
  0x34, 0x40, 0x7e, 0x0f,
  0x55, 0x47, 0xa3, 0x23,
  0xdd, 0x51, 0xaf, 0x3a,
  0xc3, 0x5c, 0xf9, 0xce,
  0xba, 0xc5, 0xea, 0x26,
  0x2c, 0x53, 0x0d, 0x6e,
  0x85, 0x28, 0x84, 0x09,
  0xd3, 0xdf, 0xcd, 0xf4,
  0x41, 0x81, 0x4d, 0x52,
  0x6a, 0xdc, 0x37, 0xc8,
  0x6c, 0xc1, 0xab, 0xfa,
  0x24, 0xe1, 0x7b, 0x08,
  0x0c, 0xbd, 0xb1, 0x4a,
  0x78, 0x88, 0x95, 0x8b,
  0xe3, 0x63, 0xe8, 0x6d,
  0xe9, 0xcb, 0xd5, 0xfe,
  0x3b, 0x00, 0x1d, 0x39,
  0xf2, 0xef, 0xb7, 0x0e,
  0x66, 0x58, 0xd0, 0xe4,
  0xa6, 0x77, 0x72, 0xf8,
  0xeb, 0x75, 0x4b, 0x0a,
  0x31, 0x44, 0x50, 0xb4,
  0x8f, 0xed, 0x1f, 0x1a,
  0xdb, 0x99, 0x8d, 0x33,
  0x9f, 0x11, 0x83, 0x14};

/* ------------------------------------------------------------ digests */

enum { H_MD2, H_MD5, H_SHA1, H_SHA224, H_SHA256, H_SHA384, H_SHA512, H_SHA512_224, H_SHA512_256,
       H_SHA3_224, H_SHA3_256, H_SHA3_384, H_SHA3_512, H_SHAKE128, H_SHAKE256, H_N };
static const struct { int blk, out; } HI[H_N] = {
  {16, 16}, {64, 16}, {64, 20}, {64, 28}, {64, 32}, {128, 48}, {128, 64}, {128, 28}, {128, 32},
  {144, 28}, {136, 32}, {104, 48}, {72, 64}, {168, 32}, {136, 64}};

typedef struct {
  int alg;
  union { uint32_t w[8]; uint64_t d[25]; struct { uint8_t x[48], c[16]; } m2; } s;
  uint8_t buf[200];
  size_t n;
  uint64_t total;
} Hash;

static inline uint32_t rol32(uint32_t x, int n) { return (x << n) | (x >> (32 - n)); }
static inline uint32_t ror32(uint32_t x, int n) { return (x >> n) | (x << (32 - n)); }
static inline uint64_t rol64(uint64_t x, int n) { return (x << n) | (x >> (64 - n)); }
static inline uint64_t ror64(uint64_t x, int n) { return (x >> n) | (x << (64 - n)); }
static inline uint32_t be32(const uint8_t *p) { return (uint32_t)p[0] << 24 | (uint32_t)p[1] << 16 | (uint32_t)p[2] << 8 | p[3]; }
static inline uint32_t le32(const uint8_t *p) { return (uint32_t)p[3] << 24 | (uint32_t)p[2] << 16 | (uint32_t)p[1] << 8 | p[0]; }
static inline uint64_t be64(const uint8_t *p) { return (uint64_t)be32(p) << 32 | be32(p + 4); }
static inline uint64_t le64(const uint8_t *p) { return (uint64_t)le32(p + 4) << 32 | le32(p); }

static void md2_block(Hash *h, const uint8_t *p, bool sum) {
  uint8_t *x = h->s.m2.x, *c = h->s.m2.c;
  for (int j = 0; j < 16; j++) { x[16 + j] = p[j]; x[32 + j] = x[16 + j] ^ x[j]; }
  unsigned t = 0;
  for (int j = 0; j < 18; j++) {
    for (int k = 0; k < 48; k++) t = x[k] ^= MD2_S[t];
    t = (t + (unsigned)j) & 0xff;
  }
  if (sum) {
    uint8_t l = c[15];
    for (int j = 0; j < 16; j++) l = c[j] ^= MD2_S[p[j] ^ l];
  }
}

static void md5_block(uint32_t *s, const uint8_t *p) {
  static const uint8_t R[4][4] = {{7, 12, 17, 22}, {5, 9, 14, 20}, {4, 11, 16, 23}, {6, 10, 15, 21}};
  uint32_t m[16], a = s[0], b = s[1], c = s[2], d = s[3];
  for (int i = 0; i < 16; i++) m[i] = le32(p + 4 * i);
  for (int i = 0; i < 64; i++) {
    uint32_t f; int g;
    if (i < 16) { f = (b & c) | (~b & d); g = i; }
    else if (i < 32) { f = (d & b) | (~d & c); g = (5 * i + 1) & 15; }
    else if (i < 48) { f = b ^ c ^ d; g = (3 * i + 5) & 15; }
    else { f = c ^ (b | ~d); g = (7 * i) & 15; }
    f += a + MD5_T[i] + m[g];
    a = d; d = c; c = b;
    b += rol32(f, R[i >> 4][i & 3]);
  }
  s[0] += a; s[1] += b; s[2] += c; s[3] += d;
}

static void sha1_block(uint32_t *s, const uint8_t *p) {
  uint32_t w[80], a = s[0], b = s[1], c = s[2], d = s[3], e = s[4];
  for (int t = 0; t < 16; t++) w[t] = be32(p + 4 * t);
  for (int t = 16; t < 80; t++) w[t] = rol32(w[t - 3] ^ w[t - 8] ^ w[t - 14] ^ w[t - 16], 1);
  for (int t = 0; t < 80; t++) {
    uint32_t f, k;
    if (t < 20) { f = (b & c) | (~b & d); k = 0x5a827999; }
    else if (t < 40) { f = b ^ c ^ d; k = 0x6ed9eba1; }
    else if (t < 60) { f = (b & c) | (b & d) | (c & d); k = 0x8f1bbcdc; }
    else { f = b ^ c ^ d; k = 0xca62c1d6; }
    uint32_t tmp = rol32(a, 5) + f + e + k + w[t];
    e = d; d = c; c = rol32(b, 30); b = a; a = tmp;
  }
  s[0] += a; s[1] += b; s[2] += c; s[3] += d; s[4] += e;
}

static void sha256_block(uint32_t *s, const uint8_t *p) {
  uint32_t w[64], v[8];
  for (int t = 0; t < 16; t++) w[t] = be32(p + 4 * t);
  for (int t = 16; t < 64; t++) {
    uint32_t s0 = ror32(w[t - 15], 7) ^ ror32(w[t - 15], 18) ^ (w[t - 15] >> 3);
    uint32_t s1 = ror32(w[t - 2], 17) ^ ror32(w[t - 2], 19) ^ (w[t - 2] >> 10);
    w[t] = s1 + w[t - 7] + s0 + w[t - 16];
  }
  memcpy(v, s, sizeof v);
  for (int t = 0; t < 64; t++) {
    uint32_t t1 = v[7] + (ror32(v[4], 6) ^ ror32(v[4], 11) ^ ror32(v[4], 25)) + ((v[4] & v[5]) ^ (~v[4] & v[6])) + K256[t] + w[t];
    uint32_t t2 = (ror32(v[0], 2) ^ ror32(v[0], 13) ^ ror32(v[0], 22)) + ((v[0] & v[1]) ^ (v[0] & v[2]) ^ (v[1] & v[2]));
    memmove(v + 1, v, 7 * sizeof *v);
    v[4] += t1; v[0] = t1 + t2;
  }
  for (int i = 0; i < 8; i++) s[i] += v[i];
}

static void sha512_block(uint64_t *s, const uint8_t *p) {
  uint64_t w[80], v[8];
  for (int t = 0; t < 16; t++) w[t] = be64(p + 8 * t);
  for (int t = 16; t < 80; t++) {
    uint64_t s0 = ror64(w[t - 15], 1) ^ ror64(w[t - 15], 8) ^ (w[t - 15] >> 7);
    uint64_t s1 = ror64(w[t - 2], 19) ^ ror64(w[t - 2], 61) ^ (w[t - 2] >> 6);
    w[t] = s1 + w[t - 7] + s0 + w[t - 16];
  }
  memcpy(v, s, sizeof v);
  for (int t = 0; t < 80; t++) {
    uint64_t t1 = v[7] + (ror64(v[4], 14) ^ ror64(v[4], 18) ^ ror64(v[4], 41)) + ((v[4] & v[5]) ^ (~v[4] & v[6])) + K512[t] + w[t];
    uint64_t t2 = (ror64(v[0], 28) ^ ror64(v[0], 34) ^ ror64(v[0], 39)) + ((v[0] & v[1]) ^ (v[0] & v[2]) ^ (v[1] & v[2]));
    memmove(v + 1, v, 7 * sizeof *v);
    v[4] += t1; v[0] = t1 + t2;
  }
  for (int i = 0; i < 8; i++) s[i] += v[i];
}

static void keccakf(uint64_t *st) {
  static const uint64_t RC[24] = {
    0x0000000000000001ULL, 0x0000000000008082ULL, 0x800000000000808aULL, 0x8000000080008000ULL,
    0x000000000000808bULL, 0x0000000080000001ULL, 0x8000000080008081ULL, 0x8000000000008009ULL,
    0x000000000000008aULL, 0x0000000000000088ULL, 0x0000000080008009ULL, 0x000000008000000aULL,
    0x000000008000808bULL, 0x800000000000008bULL, 0x8000000000008089ULL, 0x8000000000008003ULL,
    0x8000000000008002ULL, 0x8000000000000080ULL, 0x000000000000800aULL, 0x800000008000000aULL,
    0x8000000080008081ULL, 0x8000000000008080ULL, 0x0000000080000001ULL, 0x8000000080008008ULL};
  static const int rotc[24] = {1, 3, 6, 10, 15, 21, 28, 36, 45, 55, 2, 14, 27, 41, 56, 8, 25, 43, 62, 18, 39, 61, 20, 44};
  static const int piln[24] = {10, 7, 11, 17, 18, 3, 5, 16, 8, 21, 24, 4, 15, 23, 19, 13, 12, 2, 20, 14, 22, 9, 6, 1};
  uint64_t bc[5], t;
  for (int r = 0; r < 24; r++) {
    for (int i = 0; i < 5; i++) bc[i] = st[i] ^ st[i + 5] ^ st[i + 10] ^ st[i + 15] ^ st[i + 20];
    for (int i = 0; i < 5; i++) {
      t = bc[(i + 4) % 5] ^ rol64(bc[(i + 1) % 5], 1);
      for (int j = 0; j < 25; j += 5) st[j + i] ^= t;
    }
    t = st[1];
    for (int i = 0; i < 24; i++) { int j = piln[i]; bc[0] = st[j]; st[j] = rol64(t, rotc[i]); t = bc[0]; }
    for (int j = 0; j < 25; j += 5) {
      for (int i = 0; i < 5; i++) bc[i] = st[j + i];
      for (int i = 0; i < 5; i++) st[j + i] ^= (~bc[(i + 1) % 5]) & bc[(i + 2) % 5];
    }
    st[0] ^= RC[r];
  }
}

static void h_compress(Hash *h, const uint8_t *p) {
  switch (h->alg) {
  case H_MD2: md2_block(h, p, true); break;
  case H_MD5: md5_block(h->s.w, p); break;
  case H_SHA1: sha1_block(h->s.w, p); break;
  case H_SHA224: case H_SHA256: sha256_block(h->s.w, p); break;
  case H_SHA384: case H_SHA512: case H_SHA512_224: case H_SHA512_256: sha512_block(h->s.d, p); break;
  default:
    for (int i = 0; i < HI[h->alg].blk / 8; i++) h->s.d[i] ^= le64(p + 8 * i);
    keccakf(h->s.d);
  }
}

static void h_update(Hash *h, const uint8_t *p, size_t n) {
  size_t blk = (size_t)HI[h->alg].blk;
  h->total += n;
  if (h->n) {
    size_t k = blk - h->n;
    if (k > n) k = n;
    memcpy(h->buf + h->n, p, k);
    h->n += k; p += k; n -= k;
    if (h->n < blk) return;
    h_compress(h, h->buf);
    h->n = 0;
  }
  for (; n >= blk; p += blk, n -= blk) h_compress(h, p);
  memcpy(h->buf, p, n);
  h->n = n;
}

static void h_final(Hash *h, uint8_t *out) {
  int a = h->alg, out_n = HI[a].out;
  size_t blk = (size_t)HI[a].blk;
  if (a == H_MD2) {
    uint8_t pad = (uint8_t)(16 - h->n), c[16];
    memset(h->buf + h->n, pad, pad);
    md2_block(h, h->buf, true);
    memcpy(c, h->s.m2.c, 16);
    md2_block(h, c, false);
    memcpy(out, h->s.m2.x, 16);
    return;
  }
  if (a >= H_SHA3_224) {
    memset(h->buf + h->n, 0, blk - h->n);
    h->buf[h->n] = a >= H_SHAKE128 ? 0x1f : 0x06;
    h->buf[blk - 1] |= 0x80;
    h_compress(h, h->buf);
    for (int i = 0; i < out_n; i++) out[i] = (uint8_t)(h->s.d[i / 8] >> (8 * (i % 8)));
    return;
  }
  uint64_t bits = h->total * 8;
  size_t lenbytes = blk == 128 ? 16 : 8;
  h->buf[h->n++] = 0x80;
  if (h->n > blk - lenbytes) {
    memset(h->buf + h->n, 0, blk - h->n);
    h_compress(h, h->buf);
    h->n = 0;
  }
  memset(h->buf + h->n, 0, blk - h->n);
  for (int i = 0; i < 8; i++) {
    uint8_t b = (uint8_t)(bits >> (8 * i));
    if (a == H_MD5) h->buf[blk - 8 + i] = b; else h->buf[blk - 1 - i] = b;
  }
  h_compress(h, h->buf);
  for (int i = 0; i < out_n; i++) {
    if (a == H_MD5) out[i] = (uint8_t)(h->s.w[i / 4] >> (8 * (i % 4)));
    else if (blk == 64) out[i] = (uint8_t)(h->s.w[i / 4] >> (24 - 8 * (i % 4)));
    else out[i] = (uint8_t)(h->s.d[i / 8] >> (56 - 8 * (i % 8)));
  }
}

static uint64_t IV512_224[8], IV512_256[8];
static void h_init(Hash *h, int alg);
static void iv512t(uint64_t *iv, const char *name) {
  Hash h;
  h_init(&h, H_SHA512);
  for (int i = 0; i < 8; i++) h.s.d[i] ^= 0xa5a5a5a5a5a5a5a5ULL;
  h_update(&h, (const uint8_t *)name, strlen(name));
  uint8_t out[64];
  h_final(&h, out);
  for (int i = 0; i < 8; i++) iv[i] = be64(out + 8 * i);
}
static pthread_once_t iv_once = PTHREAD_ONCE_INIT;
static void init_ivs(void) { iv512t(IV512_224, "SHA-512/224"); iv512t(IV512_256, "SHA-512/256"); }

static void h_init(Hash *h, int alg) {
  memset(h, 0, sizeof *h);
  h->alg = alg;
  switch (alg) {
  case H_MD5: case H_SHA1: {
    static const uint32_t iv[5] = {0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476, 0xc3d2e1f0};
    memcpy(h->s.w, iv, sizeof iv);
    break;
  }
  case H_SHA224: memcpy(h->s.w, IV224, sizeof IV224); break;
  case H_SHA256: memcpy(h->s.w, IV256, sizeof IV256); break;
  case H_SHA384: memcpy(h->s.d, IV384, sizeof IV384); break;
  case H_SHA512: memcpy(h->s.d, IV512, sizeof IV512); break;
  case H_SHA512_224: pthread_once(&iv_once, init_ivs); memcpy(h->s.d, IV512_224, sizeof IV512_224); break;
  case H_SHA512_256: pthread_once(&iv_once, init_ivs); memcpy(h->s.d, IV512_256, sizeof IV512_256); break;
  default: break;
  }
}

void rt_uuid_md5(const unsigned char *data, size_t n, unsigned char out[16]) {
  Hash h;
  h_init(&h, H_MD5);
  h_update(&h, data, n);
  h_final(&h, out);
}

/* ------------------------------------------------------------ names */

typedef struct { const char *name; int alg; } Name;
#define OID2(n) "2.16.840.1.101.3.4.2." #n
static const Name DIGESTS[] = {
  {"MD2", H_MD2}, {"1.2.840.113549.2.2", H_MD2}, {"MD5", H_MD5}, {"1.2.840.113549.2.5", H_MD5},
  {"SHA-1", H_SHA1}, {"SHA", H_SHA1}, {"SHA1", H_SHA1}, {"1.3.14.3.2.26", H_SHA1},
  {"SHA-224", H_SHA224}, {"SHA224", H_SHA224}, {OID2(4), H_SHA224},
  {"SHA-256", H_SHA256}, {"SHA256", H_SHA256}, {OID2(1), H_SHA256},
  {"SHA-384", H_SHA384}, {"SHA384", H_SHA384}, {OID2(2), H_SHA384},
  {"SHA-512", H_SHA512}, {"SHA512", H_SHA512}, {OID2(3), H_SHA512},
  {"SHA-512/224", H_SHA512_224}, {"SHA512/224", H_SHA512_224}, {OID2(5), H_SHA512_224},
  {"SHA-512/256", H_SHA512_256}, {"SHA512/256", H_SHA512_256}, {OID2(6), H_SHA512_256},
  {"SHA3-224", H_SHA3_224}, {OID2(7), H_SHA3_224}, {"SHA3-256", H_SHA3_256}, {OID2(8), H_SHA3_256},
  {"SHA3-384", H_SHA3_384}, {OID2(9), H_SHA3_384}, {"SHA3-512", H_SHA3_512}, {OID2(10), H_SHA3_512},
  {"SHAKE128-256", H_SHAKE128}, {"SHAKE128", H_SHAKE128}, {"SHAKE256-512", H_SHAKE256}, {NULL, 0}};
static const Name MACS[] = {
  {"HmacMD5", H_MD5}, {"HmacSHA1", H_SHA1}, {"1.2.840.113549.2.7", H_SHA1},
  {"HmacSHA224", H_SHA224}, {"1.2.840.113549.2.8", H_SHA224},
  {"HmacSHA256", H_SHA256}, {"1.2.840.113549.2.9", H_SHA256},
  {"HmacSHA384", H_SHA384}, {"1.2.840.113549.2.10", H_SHA384},
  {"HmacSHA512", H_SHA512}, {"1.2.840.113549.2.11", H_SHA512},
  {"HmacSHA512/224", H_SHA512_224}, {"1.2.840.113549.2.12", H_SHA512_224},
  {"HmacSHA512/256", H_SHA512_256}, {"1.2.840.113549.2.13", H_SHA512_256},
  {"HmacSHA3-224", H_SHA3_224}, {OID2(13), H_SHA3_224}, {"HmacSHA3-256", H_SHA3_256}, {OID2(14), H_SHA3_256},
  {"HmacSHA3-384", H_SHA3_384}, {OID2(15), H_SHA3_384}, {"HmacSHA3-512", H_SHA3_512}, {OID2(16), H_SHA3_512},
  {NULL, 0}};
static const Name KDFS[] = {
  {"PBKDF2WithHmacSHA1", H_SHA1}, {"1.2.840.113549.1.5.12", H_SHA1}, {"PBKDF2WithHmacSHA224", H_SHA224},
  {"PBKDF2WithHmacSHA256", H_SHA256}, {"PBKDF2WithHmacSHA384", H_SHA384}, {"PBKDF2WithHmacSHA512", H_SHA512},
  {"PBKDF2WithHmacSHA512/224", H_SHA512_224}, {"PBKDF2WithHmacSHA512/256", H_SHA512_256}, {NULL, 0}};
enum { K_AES = 100, K_DES, K_DESEDE, K_CHACHA, K_ARCFOUR, K_BLOWFISH, K_RC2 };
static const Name KEYGENS[] = {
  {"AES", K_AES}, {"2.16.840.1.101.3.4.1", K_AES}, {"DES", K_DES}, {"DESede", K_DESEDE}, {"TripleDES", K_DESEDE},
  {"ChaCha20", K_CHACHA}, {"ARCFOUR", K_ARCFOUR}, {"RC4", K_ARCFOUR}, {"Blowfish", K_BLOWFISH}, {"RC2", K_RC2},
  {NULL, 0}};

static int lookup(const Name *t, V name) {
  const char *s = rt_cstr(name);
  if (!strncasecmp(s, "OID.", 4)) s += 4;
  for (; t->name; t++) if (!strcasecmp(t->name, s)) return t->alg;
  return -1;
}

static PArr *bytes_arg(V x) {
  if (rt_type(x) != T_PARR || x->aux != PA_BYTE) {
    if (x == NIL) rt_error("java.lang.NullPointerException", "Cannot read the array length because the array is null");
    rt_error("java.lang.ClassCastException", "class %s cannot be cast to class [B", rt_type_name(x));
  }
  return (PArr *)x;
}
static V bytes_of(const uint8_t *p, size_t n) {
  V a = rt_parr_new(PA_BYTE, (int64_t)n);
  if (n) memcpy(((PArr *)a)->data, p, n);
  return a;
}
static int digest_alg(V name) {
  if (rt_type(name) != T_STRING) rt_error("java.lang.NullPointerException", "null algorithm name");
  int a = lookup(DIGESTS, name);
  if (a < 0) rt_error("java.security.NoSuchAlgorithmException", "%s MessageDigest not available", rt_cstr(name));
  return a;
}

V rt_crypto_digest(V alg, V data) {
  int a = digest_alg(alg);
  PArr *d = bytes_arg(data);
  Hash h;
  uint8_t out[64];
  h_init(&h, a);
  h_update(&h, d->data, (size_t)d->n);
  h_final(&h, out);
  return bytes_of(out, (size_t)HI[a].out);
}

/* ------------------------------------------------------------ HMAC */

typedef struct { Hash in, out; } Hmac;

static void hmac_init(Hmac *m, int alg, const uint8_t *key, size_t n) {
  size_t blk = (size_t)HI[alg].blk;
  uint8_t k[200] = {0}, pad[200];
  if (n > blk) {
    Hash h;
    h_init(&h, alg);
    h_update(&h, key, n);
    h_final(&h, k);
  } else if (n) memcpy(k, key, n);
  for (size_t i = 0; i < blk; i++) pad[i] = k[i] ^ 0x36;
  h_init(&m->in, alg);
  h_update(&m->in, pad, blk);
  for (size_t i = 0; i < blk; i++) pad[i] = k[i] ^ 0x5c;
  h_init(&m->out, alg);
  h_update(&m->out, pad, blk);
}
/* the MAC of p under a keyed m, which is kept for the next message */
static void hmac_run(const Hmac *m, const uint8_t *p, size_t n, uint8_t *out) {
  Hash in = m->in, o = m->out;
  uint8_t d[64];
  h_update(&in, p, n);
  h_final(&in, d);
  h_update(&o, d, (size_t)HI[o.alg].out);
  h_final(&o, out);
}

/* new SecretKeySpec(key, alg) */
static PArr *secret_key(V key) {
  if (key == NIL) rt_error("java.lang.IllegalArgumentException", "Missing argument");
  PArr *k = bytes_arg(key);
  if (!k->n) rt_error("java.lang.IllegalArgumentException", "Empty key");
  return k;
}

V rt_crypto_hmac(V alg, V key, V data) {
  if (rt_type(alg) != T_STRING) rt_error("java.lang.NullPointerException", "null algorithm name");
  int a = lookup(MACS, alg);
  if (a < 0) rt_error("java.security.NoSuchAlgorithmException", "Algorithm %s not available", rt_cstr(alg));
  PArr *k = secret_key(key), *d = bytes_arg(data);
  Hmac m;
  uint8_t out[64];
  hmac_init(&m, a, k->data, (size_t)k->n);
  hmac_run(&m, d->data, (size_t)d->n, out);
  return bytes_of(out, (size_t)HI[a].out);
}

/* MessageDigest.isEqual */
V rt_crypto_equal(V a, V b) {
  if (a == b) return TRUE_V;
  if (a == NIL || b == NIL) return FALSE_V;
  PArr *x = bytes_arg(a), *y = bytes_arg(b);
  if (!y->n) return BOOL(!x->n);
  int64_t r = x->n ^ y->n;                  /* in time that depends on a's length only */
  for (int64_t i = 0; i < x->n; i++) {
    int64_t j = (int64_t)((uint64_t)(i - y->n) >> 63) * i;
    r |= x->data[i] ^ y->data[j];
  }
  return BOOL(r == 0);
}

/* ------------------------------------------------------------ PBKDF2 */

V rt_crypto_pbkdf2(V alg, V pass, V salt, V iters, V bits) {
  if (rt_type(alg) != T_STRING) rt_error("java.lang.NullPointerException", "null algorithm name");
  int a = lookup(KDFS, alg);
  if (a < 0) rt_error("java.security.NoSuchAlgorithmException", "%s SecretKeyFactory not available", rt_cstr(alg));
  if (salt == NIL) rt_error("java.lang.NullPointerException", "the salt parameter must be non-null");
  PArr *s = bytes_arg(salt);
  if (!s->n) rt_error("java.lang.IllegalArgumentException", "the salt parameter must not be empty");
  int64_t it = rt_to_i64(iters), kb = rt_to_i64(bits);
  if (it <= 0 || it > INT32_MAX) rt_error("java.lang.IllegalArgumentException", "invalid iterationCount value");
  if (kb <= 0 || kb > INT32_MAX) rt_error("java.lang.IllegalArgumentException", "invalid keyLength value");
  Str *pw = (Str *)pass;
  if (rt_type(pass) != T_STRING) rt_error("java.lang.NullPointerException", "Cannot invoke \"String.toCharArray()\" because \"passphrase\" is null");
  size_t n = (size_t)(kb / 8), hl = (size_t)HI[a].out;
  V res = rt_parr_new(PA_BYTE, (int64_t)n);
  uint8_t *out = ((PArr *)res)->data;
  uint8_t *msg = malloc((size_t)s->n + 4);
  memcpy(msg, s->data, (size_t)s->n);
  Hmac m;
  hmac_init(&m, a, (const uint8_t *)pw->data, (size_t)pw->len);
  rt_blocking_enter();
  for (uint32_t blk = 1; (size_t)(blk - 1) * hl < n; blk++) {
    uint8_t u[64], t[64];
    msg[s->n] = (uint8_t)(blk >> 24); msg[s->n + 1] = (uint8_t)(blk >> 16);
    msg[s->n + 2] = (uint8_t)(blk >> 8); msg[s->n + 3] = (uint8_t)blk;
    hmac_run(&m, msg, (size_t)s->n + 4, u);
    memcpy(t, u, hl);
    for (int64_t i = 1; i < it; i++) {
      hmac_run(&m, u, hl, u);
      for (size_t j = 0; j < hl; j++) t[j] ^= u[j];
    }
    size_t off = (size_t)(blk - 1) * hl, k = n - off < hl ? n - off : hl;
    memcpy(out + off, t, k);
  }
  rt_blocking_leave();
  free(msg);
  return res;
}

/* ------------------------------------------------------------ AES-GCM */

static uint8_t SBOX[256];
static pthread_once_t aes_once = PTHREAD_ONCE_INIT;
static uint8_t xt(uint8_t x) { return (uint8_t)((x << 1) ^ ((x & 0x80) ? 0x1b : 0)); }
static void aes_tables(void) {
  /* the inverse in GF(2^8) through the generator 3, then the affine map */
  uint8_t p = 1, q = 1;
  do {
    p = p ^ xt(p);                                    /* p *= 3 */
    q ^= q << 1; q ^= q << 2; q ^= q << 4;            /* q /= 3 */
    if (q & 0x80) q ^= 0x09;
    uint8_t x = q ^ (uint8_t)((q << 1) | (q >> 7)) ^ (uint8_t)((q << 2) | (q >> 6)) ^
                (uint8_t)((q << 3) | (q >> 5)) ^ (uint8_t)((q << 4) | (q >> 4));
    SBOX[p] = x ^ 0x63;
  } while (p != 1);
  SBOX[0] = 0x63;
}

typedef struct { uint8_t rk[240]; int rounds; } Aes;

static void aes_key(Aes *a, const uint8_t *key, int n) {
  pthread_once(&aes_once, aes_tables);
  int nk = n / 4, total = 4 * (nk + 7);
  a->rounds = nk + 6;
  memcpy(a->rk, key, (size_t)n);
  uint8_t rcon = 1;
  for (int i = nk; i < total; i++) {
    uint8_t t[4];
    memcpy(t, a->rk + 4 * (i - 1), 4);
    if (i % nk == 0) {
      uint8_t f = t[0];
      t[0] = SBOX[t[1]] ^ rcon; t[1] = SBOX[t[2]]; t[2] = SBOX[t[3]]; t[3] = SBOX[f];
      rcon = xt(rcon);
    } else if (nk > 6 && i % nk == 4) {
      for (int j = 0; j < 4; j++) t[j] = SBOX[t[j]];
    }
    for (int j = 0; j < 4; j++) a->rk[4 * i + j] = a->rk[4 * (i - nk) + j] ^ t[j];
  }
}

static void aes_block(const Aes *a, const uint8_t *in, uint8_t *out) {
  uint8_t s[16], t[16];
  for (int i = 0; i < 16; i++) s[i] = in[i] ^ a->rk[i];
  for (int r = 1; r <= a->rounds; r++) {
    for (int c = 0; c < 4; c++)                  /* SubBytes and ShiftRows */
      for (int row = 0; row < 4; row++) t[4 * c + row] = SBOX[s[4 * ((c + row) & 3) + row]];
    if (r < a->rounds)
      for (int c = 0; c < 4; c++) {              /* MixColumns */
        uint8_t *x = t + 4 * c, a0 = x[0], a1 = x[1], a2 = x[2], a3 = x[3], e = a0 ^ a1 ^ a2 ^ a3;
        x[0] ^= e ^ xt(a0 ^ a1); x[1] ^= e ^ xt(a1 ^ a2); x[2] ^= e ^ xt(a2 ^ a3); x[3] ^= e ^ xt(a3 ^ a0);
      }
    for (int i = 0; i < 16; i++) s[i] = t[i] ^ a->rk[16 * r + i];
  }
  memcpy(out, s, 16);
}

typedef struct { uint64_t hi, lo; } U128;
static U128 load128(const uint8_t *p) { return (U128){be64(p), be64(p + 8)}; }
static void store128(U128 x, uint8_t *p) {
  for (int i = 0; i < 8; i++) { p[i] = (uint8_t)(x.hi >> (56 - 8 * i)); p[8 + i] = (uint8_t)(x.lo >> (56 - 8 * i)); }
}
static U128 gmul(U128 x, U128 y) {
  U128 z = {0, 0}, v = y;
  for (int i = 0; i < 128; i++) {
    uint64_t bit = i < 64 ? (x.hi >> (63 - i)) & 1 : (x.lo >> (127 - i)) & 1;
    uint64_t mask = 0 - bit;
    z.hi ^= v.hi & mask; z.lo ^= v.lo & mask;
    uint64_t carry = 0 - (v.lo & 1);
    v.lo = (v.lo >> 1) | (v.hi << 63);
    v.hi = (v.hi >> 1) ^ (0xe100000000000000ULL & carry);
  }
  return z;
}
static U128 ghash(U128 h, U128 y, const uint8_t *p, size_t n) {
  for (size_t i = 0; i < n; i += 16) {
    uint8_t b[16] = {0};
    memcpy(b, p + i, n - i < 16 ? n - i : 16);
    U128 x = load128(b);
    y.hi ^= x.hi; y.lo ^= x.lo;
    y = gmul(y, h);
  }
  return y;
}
static void gctr(const Aes *a, const uint8_t icb[16], const uint8_t *in, uint8_t *out, size_t n) {
  uint8_t cb[16], ks[16];
  memcpy(cb, icb, 16);
  for (size_t i = 0; i < n; i += 16) {
    aes_block(a, cb, ks);
    size_t k = n - i < 16 ? n - i : 16;
    for (size_t j = 0; j < k; j++) out[i + j] = in[i + j] ^ ks[j];
    uint32_t c = be32(cb + 12) + 1;
    cb[12] = (uint8_t)(c >> 24); cb[13] = (uint8_t)(c >> 16); cb[14] = (uint8_t)(c >> 8); cb[15] = (uint8_t)c;
  }
}

/* Cipher "AES/GCM/NoPadding", init with SecretKeySpec(key, "AES") and
   GCMParameterSpec(tag-bits, iv), then doFinal */
V rt_crypto_aes_gcm(V encrypt, V key, V iv, V tag_bits, V data) {
  PArr *k = secret_key(key);
  int64_t tl = rt_to_i64(tag_bits);
  if (tl < 0) rt_error("java.lang.IllegalArgumentException", "Length argument is negative");
  if (iv == NIL) rt_error("java.lang.IllegalArgumentException", "src array is null");
  PArr *v = bytes_arg(iv), *d = bytes_arg(data);
  if (!v->n) rt_error("java.security.InvalidAlgorithmParameterException", "IV is empty");
  if (tl != 128 && tl != 120 && tl != 112 && tl != 104 && tl != 96)
    rt_error("java.security.InvalidAlgorithmParameterException", "Unsupported TLen value.  Must be one of {128, 120, 112, 104, 96}");
  if (k->n != 16 && k->n != 24 && k->n != 32)
    rt_error("java.security.InvalidKeyException", "Invalid key length (%lld).", (long long)k->n);
  size_t tn = (size_t)tl / 8, n = (size_t)d->n;
  bool enc = TRUTHY(encrypt);
  if (!enc && n < tn)
    rt_error("javax.crypto.AEADBadTagException", "Input data too short to contain an expected tag length of %zubytes", tn);
  Aes a;
  aes_key(&a, k->data, (int)k->n);
  uint8_t z[16] = {0}, hb[16], j0[16], e[16];
  aes_block(&a, z, hb);
  U128 h = load128(hb);
  if (v->n == 12) {
    memcpy(j0, v->data, 12);
    j0[12] = j0[13] = j0[14] = 0; j0[15] = 1;
  } else {
    U128 y = ghash(h, (U128){0, 0}, v->data, (size_t)v->n);
    y.lo ^= (uint64_t)v->n * 8;
    store128(gmul(y, h), j0);
  }
  uint8_t icb[16];
  memcpy(icb, j0, 16);
  uint32_t c = be32(icb + 12) + 1;
  icb[12] = (uint8_t)(c >> 24); icb[13] = (uint8_t)(c >> 16); icb[14] = (uint8_t)(c >> 8); icb[15] = (uint8_t)c;
  size_t cn = enc ? n : n - tn;
  const uint8_t *ct;
  V res;
  uint8_t *out;
  if (enc) {
    res = rt_parr_new(PA_BYTE, (int64_t)(n + tn));
    out = ((PArr *)res)->data;
    gctr(&a, icb, d->data, out, n);
    ct = out;
  } else {
    res = NIL; out = NULL;
    ct = d->data;
  }
  U128 s = ghash(h, (U128){0, 0}, ct, cn);
  s.lo ^= (uint64_t)cn * 8;
  s = gmul(s, h);
  uint8_t sb[16];
  store128(s, sb);
  gctr(&a, j0, sb, e, 16);
  if (enc) {
    memcpy(out + n, e, tn);
    return res;
  }
  uint8_t diff = 0;
  for (size_t i = 0; i < tn; i++) diff |= e[i] ^ d->data[cn + i];
  if (diff) rt_error("javax.crypto.AEADBadTagException", "Tag mismatch");
  res = rt_parr_new(PA_BYTE, (int64_t)cn);
  gctr(&a, icb, d->data, ((PArr *)res)->data, cn);
  return res;
}

/* ------------------------------------------------------------ keys, random */

V rt_crypto_random_bytes(V n) {
  V a = rt_parr_new(PA_BYTE, rt_to_i64(n));
  rt_secure_random(((PArr *)a)->data, (size_t)((PArr *)a)->n);
  return a;
}
V rt_crypto_random_long(void) {
  int64_t x;
  rt_secure_random(&x, sizeof x);
  return rt_from_i64(x);
}

static void odd_parity(uint8_t *p, size_t n) {
  for (size_t i = 0; i < n; i++) {
    uint8_t b = p[i] & 0xfe, ones = 0;
    for (int j = 1; j < 8; j++) ones += (b >> j) & 1;
    p[i] = b | (uint8_t)!(ones & 1);
  }
}

/* KeyGenerator.getInstance(alg).init(bits).generateKey().getEncoded() */
V rt_crypto_generate_key(V alg, V bits_v) {
  if (rt_type(alg) != T_STRING) rt_error("java.lang.NullPointerException", "null algorithm name");
  int a = lookup(KEYGENS, alg);
  if (a < 0) a = lookup(MACS, alg);
  if (a < 0) rt_error("java.security.NoSuchAlgorithmException", "%s KeyGenerator not available", rt_cstr(alg));
  int64_t bits = rt_to_i64(bits_v);
  bits = (int32_t)bits;                                   /* (int bits) */
  const char *IPE = "java.security.InvalidParameterException";
  size_t n;
  switch (a) {
  case K_AES:
    if (bits != 128 && bits != 192 && bits != 256) rt_error(IPE, "Wrong keysize: must be equal to 128, 192 or 256");
    n = (size_t)bits / 8; break;
  case K_DES:
    if (bits != 56) rt_error(IPE, "Wrong keysize: must be equal to 56");
    n = 8; break;
  case K_DESEDE:
    if (bits != 112 && bits != 168) rt_error(IPE, "Wrong keysize: must be equal to 112 or 168");
    n = 24; break;
  case K_CHACHA:
    if (bits != 256) rt_error(IPE, "Key length for ChaCha20 must be 256 bits");
    n = 32; break;
  case K_ARCFOUR: case K_RC2:
    if (bits < 40 || bits > 1024) rt_error(IPE, "Key length for %s must be between 40 and 1024 bits", a == K_RC2 ? "RC2" : "ARCFOUR");
    n = (size_t)(bits + 7) / 8; break;
  case K_BLOWFISH:
    if (bits % 8 || bits < 32 || bits > 448) rt_error(IPE, "Keysize must be multiple of 8, and can only range from 32 to 448 (inclusive)");
    n = (size_t)bits / 8; break;
  default:                                                /* Hmac* */
    if (bits < 40) rt_error(IPE, "Key length must be at least 40 bits");
    n = (size_t)(bits + 7) / 8;
  }
  V r = rt_crypto_random_bytes(rt_from_i64((int64_t)n));
  uint8_t *p = ((PArr *)r)->data;
  if (a == K_DES) odd_parity(p, 8);
  if (a == K_DESEDE) {
    if (bits == 112) memcpy(p + 16, p, 8);
    odd_parity(p, 24);
  }
  return r;
}
