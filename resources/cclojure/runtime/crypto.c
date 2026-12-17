/* java.security and javax.crypto, as the JDK's providers have them:
 * MessageDigest (MD2, MD5, SHA-1, SHA-2, SHA-3, SHAKE), Mac (Hmac*),
 * Cipher AES/GCM/NoPadding, Blowfish/ECB and RSA/ECB, KeyGenerator, SecretKeyFactory PBKDF2WithHmac*,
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

/* --------------------------------------------------------- Blowfish (ECB) */

/* pi's fraction in hexadecimal: the P array, then the four S boxes */
static const uint32_t BLOWFISH[1042] = {
  0x243f6a88, 0x85a308d3, 0x13198a2e, 0x03707344, 0xa4093822, 0x299f31d0, 0x082efa98, 0xec4e6c89,
  0x452821e6, 0x38d01377, 0xbe5466cf, 0x34e90c6c, 0xc0ac29b7, 0xc97c50dd, 0x3f84d5b5, 0xb5470917,
  0x9216d5d9, 0x8979fb1b, 0xd1310ba6, 0x98dfb5ac, 0x2ffd72db, 0xd01adfb7, 0xb8e1afed, 0x6a267e96,
  0xba7c9045, 0xf12c7f99, 0x24a19947, 0xb3916cf7, 0x0801f2e2, 0x858efc16, 0x636920d8, 0x71574e69,
  0xa458fea3, 0xf4933d7e, 0x0d95748f, 0x728eb658, 0x718bcd58, 0x82154aee, 0x7b54a41d, 0xc25a59b5,
  0x9c30d539, 0x2af26013, 0xc5d1b023, 0x286085f0, 0xca417918, 0xb8db38ef, 0x8e79dcb0, 0x603a180e,
  0x6c9e0e8b, 0xb01e8a3e, 0xd71577c1, 0xbd314b27, 0x78af2fda, 0x55605c60, 0xe65525f3, 0xaa55ab94,
  0x57489862, 0x63e81440, 0x55ca396a, 0x2aab10b6, 0xb4cc5c34, 0x1141e8ce, 0xa15486af, 0x7c72e993,
  0xb3ee1411, 0x636fbc2a, 0x2ba9c55d, 0x741831f6, 0xce5c3e16, 0x9b87931e, 0xafd6ba33, 0x6c24cf5c,
  0x7a325381, 0x28958677, 0x3b8f4898, 0x6b4bb9af, 0xc4bfe81b, 0x66282193, 0x61d809cc, 0xfb21a991,
  0x487cac60, 0x5dec8032, 0xef845d5d, 0xe98575b1, 0xdc262302, 0xeb651b88, 0x23893e81, 0xd396acc5,
  0x0f6d6ff3, 0x83f44239, 0x2e0b4482, 0xa4842004, 0x69c8f04a, 0x9e1f9b5e, 0x21c66842, 0xf6e96c9a,
  0x670c9c61, 0xabd388f0, 0x6a51a0d2, 0xd8542f68, 0x960fa728, 0xab5133a3, 0x6eef0b6c, 0x137a3be4,
  0xba3bf050, 0x7efb2a98, 0xa1f1651d, 0x39af0176, 0x66ca593e, 0x82430e88, 0x8cee8619, 0x456f9fb4,
  0x7d84a5c3, 0x3b8b5ebe, 0xe06f75d8, 0x85c12073, 0x401a449f, 0x56c16aa6, 0x4ed3aa62, 0x363f7706,
  0x1bfedf72, 0x429b023d, 0x37d0d724, 0xd00a1248, 0xdb0fead3, 0x49f1c09b, 0x075372c9, 0x80991b7b,
  0x25d479d8, 0xf6e8def7, 0xe3fe501a, 0xb6794c3b, 0x976ce0bd, 0x04c006ba, 0xc1a94fb6, 0x409f60c4,
  0x5e5c9ec2, 0x196a2463, 0x68fb6faf, 0x3e6c53b5, 0x1339b2eb, 0x3b52ec6f, 0x6dfc511f, 0x9b30952c,
  0xcc814544, 0xaf5ebd09, 0xbee3d004, 0xde334afd, 0x660f2807, 0x192e4bb3, 0xc0cba857, 0x45c8740f,
  0xd20b5f39, 0xb9d3fbdb, 0x5579c0bd, 0x1a60320a, 0xd6a100c6, 0x402c7279, 0x679f25fe, 0xfb1fa3cc,
  0x8ea5e9f8, 0xdb3222f8, 0x3c7516df, 0xfd616b15, 0x2f501ec8, 0xad0552ab, 0x323db5fa, 0xfd238760,
  0x53317b48, 0x3e00df82, 0x9e5c57bb, 0xca6f8ca0, 0x1a87562e, 0xdf1769db, 0xd542a8f6, 0x287effc3,
  0xac6732c6, 0x8c4f5573, 0x695b27b0, 0xbbca58c8, 0xe1ffa35d, 0xb8f011a0, 0x10fa3d98, 0xfd2183b8,
  0x4afcb56c, 0x2dd1d35b, 0x9a53e479, 0xb6f84565, 0xd28e49bc, 0x4bfb9790, 0xe1ddf2da, 0xa4cb7e33,
  0x62fb1341, 0xcee4c6e8, 0xef20cada, 0x36774c01, 0xd07e9efe, 0x2bf11fb4, 0x95dbda4d, 0xae909198,
  0xeaad8e71, 0x6b93d5a0, 0xd08ed1d0, 0xafc725e0, 0x8e3c5b2f, 0x8e7594b7, 0x8ff6e2fb, 0xf2122b64,
  0x8888b812, 0x900df01c, 0x4fad5ea0, 0x688fc31c, 0xd1cff191, 0xb3a8c1ad, 0x2f2f2218, 0xbe0e1777,
  0xea752dfe, 0x8b021fa1, 0xe5a0cc0f, 0xb56f74e8, 0x18acf3d6, 0xce89e299, 0xb4a84fe0, 0xfd13e0b7,
  0x7cc43b81, 0xd2ada8d9, 0x165fa266, 0x80957705, 0x93cc7314, 0x211a1477, 0xe6ad2065, 0x77b5fa86,
  0xc75442f5, 0xfb9d35cf, 0xebcdaf0c, 0x7b3e89a0, 0xd6411bd3, 0xae1e7e49, 0x00250e2d, 0x2071b35e,
  0x226800bb, 0x57b8e0af, 0x2464369b, 0xf009b91e, 0x5563911d, 0x59dfa6aa, 0x78c14389, 0xd95a537f,
  0x207d5ba2, 0x02e5b9c5, 0x83260376, 0x6295cfa9, 0x11c81968, 0x4e734a41, 0xb3472dca, 0x7b14a94a,
  0x1b510052, 0x9a532915, 0xd60f573f, 0xbc9bc6e4, 0x2b60a476, 0x81e67400, 0x08ba6fb5, 0x571be91f,
  0xf296ec6b, 0x2a0dd915, 0xb6636521, 0xe7b9f9b6, 0xff34052e, 0xc5855664, 0x53b02d5d, 0xa99f8fa1,
  0x08ba4799, 0x6e85076a, 0x4b7a70e9, 0xb5b32944, 0xdb75092e, 0xc4192623, 0xad6ea6b0, 0x49a7df7d,
  0x9cee60b8, 0x8fedb266, 0xecaa8c71, 0x699a17ff, 0x5664526c, 0xc2b19ee1, 0x193602a5, 0x75094c29,
  0xa0591340, 0xe4183a3e, 0x3f54989a, 0x5b429d65, 0x6b8fe4d6, 0x99f73fd6, 0xa1d29c07, 0xefe830f5,
  0x4d2d38e6, 0xf0255dc1, 0x4cdd2086, 0x8470eb26, 0x6382e9c6, 0x021ecc5e, 0x09686b3f, 0x3ebaefc9,
  0x3c971814, 0x6b6a70a1, 0x687f3584, 0x52a0e286, 0xb79c5305, 0xaa500737, 0x3e07841c, 0x7fdeae5c,
  0x8e7d44ec, 0x5716f2b8, 0xb03ada37, 0xf0500c0d, 0xf01c1f04, 0x0200b3ff, 0xae0cf51a, 0x3cb574b2,
  0x25837a58, 0xdc0921bd, 0xd19113f9, 0x7ca92ff6, 0x94324773, 0x22f54701, 0x3ae5e581, 0x37c2dadc,
  0xc8b57634, 0x9af3dda7, 0xa9446146, 0x0fd0030e, 0xecc8c73e, 0xa4751e41, 0xe238cd99, 0x3bea0e2f,
  0x3280bba1, 0x183eb331, 0x4e548b38, 0x4f6db908, 0x6f420d03, 0xf60a04bf, 0x2cb81290, 0x24977c79,
  0x5679b072, 0xbcaf89af, 0xde9a771f, 0xd9930810, 0xb38bae12, 0xdccf3f2e, 0x5512721f, 0x2e6b7124,
  0x501adde6, 0x9f84cd87, 0x7a584718, 0x7408da17, 0xbc9f9abc, 0xe94b7d8c, 0xec7aec3a, 0xdb851dfa,
  0x63094366, 0xc464c3d2, 0xef1c1847, 0x3215d908, 0xdd433b37, 0x24c2ba16, 0x12a14d43, 0x2a65c451,
  0x50940002, 0x133ae4dd, 0x71dff89e, 0x10314e55, 0x81ac77d6, 0x5f11199b, 0x043556f1, 0xd7a3c76b,
  0x3c11183b, 0x5924a509, 0xf28fe6ed, 0x97f1fbfa, 0x9ebabf2c, 0x1e153c6e, 0x86e34570, 0xeae96fb1,
  0x860e5e0a, 0x5a3e2ab3, 0x771fe71c, 0x4e3d06fa, 0x2965dcb9, 0x99e71d0f, 0x803e89d6, 0x5266c825,
  0x2e4cc978, 0x9c10b36a, 0xc6150eba, 0x94e2ea78, 0xa5fc3c53, 0x1e0a2df4, 0xf2f74ea7, 0x361d2b3d,
  0x1939260f, 0x19c27960, 0x5223a708, 0xf71312b6, 0xebadfe6e, 0xeac31f66, 0xe3bc4595, 0xa67bc883,
  0xb17f37d1, 0x018cff28, 0xc332ddef, 0xbe6c5aa5, 0x65582185, 0x68ab9802, 0xeecea50f, 0xdb2f953b,
  0x2aef7dad, 0x5b6e2f84, 0x1521b628, 0x29076170, 0xecdd4775, 0x619f1510, 0x13cca830, 0xeb61bd96,
  0x0334fe1e, 0xaa0363cf, 0xb5735c90, 0x4c70a239, 0xd59e9e0b, 0xcbaade14, 0xeecc86bc, 0x60622ca7,
  0x9cab5cab, 0xb2f3846e, 0x648b1eaf, 0x19bdf0ca, 0xa02369b9, 0x655abb50, 0x40685a32, 0x3c2ab4b3,
  0x319ee9d5, 0xc021b8f7, 0x9b540b19, 0x875fa099, 0x95f7997e, 0x623d7da8, 0xf837889a, 0x97e32d77,
  0x11ed935f, 0x16681281, 0x0e358829, 0xc7e61fd6, 0x96dedfa1, 0x7858ba99, 0x57f584a5, 0x1b227263,
  0x9b83c3ff, 0x1ac24696, 0xcdb30aeb, 0x532e3054, 0x8fd948e4, 0x6dbc3128, 0x58ebf2ef, 0x34c6ffea,
  0xfe28ed61, 0xee7c3c73, 0x5d4a14d9, 0xe864b7e3, 0x42105d14, 0x203e13e0, 0x45eee2b6, 0xa3aaabea,
  0xdb6c4f15, 0xfacb4fd0, 0xc742f442, 0xef6abbb5, 0x654f3b1d, 0x41cd2105, 0xd81e799e, 0x86854dc7,
  0xe44b476a, 0x3d816250, 0xcf62a1f2, 0x5b8d2646, 0xfc8883a0, 0xc1c7b6a3, 0x7f1524c3, 0x69cb7492,
  0x47848a0b, 0x5692b285, 0x095bbf00, 0xad19489d, 0x1462b174, 0x23820e00, 0x58428d2a, 0x0c55f5ea,
  0x1dadf43e, 0x233f7061, 0x3372f092, 0x8d937e41, 0xd65fecf1, 0x6c223bdb, 0x7cde3759, 0xcbee7460,
  0x4085f2a7, 0xce77326e, 0xa6078084, 0x19f8509e, 0xe8efd855, 0x61d99735, 0xa969a7aa, 0xc50c06c2,
  0x5a04abfc, 0x800bcadc, 0x9e447a2e, 0xc3453484, 0xfdd56705, 0x0e1e9ec9, 0xdb73dbd3, 0x105588cd,
  0x675fda79, 0xe3674340, 0xc5c43465, 0x713e38d8, 0x3d28f89e, 0xf16dff20, 0x153e21e7, 0x8fb03d4a,
  0xe6e39f2b, 0xdb83adf7, 0xe93d5a68, 0x948140f7, 0xf64c261c, 0x94692934, 0x411520f7, 0x7602d4f7,
  0xbcf46b2e, 0xd4a20068, 0xd4082471, 0x3320f46a, 0x43b7d4b7, 0x500061af, 0x1e39f62e, 0x97244546,
  0x14214f74, 0xbf8b8840, 0x4d95fc1d, 0x96b591af, 0x70f4ddd3, 0x66a02f45, 0xbfbc09ec, 0x03bd9785,
  0x7fac6dd0, 0x31cb8504, 0x96eb27b3, 0x55fd3941, 0xda2547e6, 0xabca0a9a, 0x28507825, 0x530429f4,
  0x0a2c86da, 0xe9b66dfb, 0x68dc1462, 0xd7486900, 0x680ec0a4, 0x27a18dee, 0x4f3ffea2, 0xe887ad8c,
  0xb58ce006, 0x7af4d6b6, 0xaace1e7c, 0xd3375fec, 0xce78a399, 0x406b2a42, 0x20fe9e35, 0xd9f385b9,
  0xee39d7ab, 0x3b124e8b, 0x1dc9faf7, 0x4b6d1856, 0x26a36631, 0xeae397b2, 0x3a6efa74, 0xdd5b4332,
  0x6841e7f7, 0xca7820fb, 0xfb0af54e, 0xd8feb397, 0x454056ac, 0xba489527, 0x55533a3a, 0x20838d87,
  0xfe6ba9b7, 0xd096954b, 0x55a867bc, 0xa1159a58, 0xcca92963, 0x99e1db33, 0xa62a4a56, 0x3f3125f9,
  0x5ef47e1c, 0x9029317c, 0xfdf8e802, 0x04272f70, 0x80bb155c, 0x05282ce3, 0x95c11548, 0xe4c66d22,
  0x48c1133f, 0xc70f86dc, 0x07f9c9ee, 0x41041f0f, 0x404779a4, 0x5d886e17, 0x325f51eb, 0xd59bc0d1,
  0xf2bcc18f, 0x41113564, 0x257b7834, 0x602a9c60, 0xdff8e8a3, 0x1f636c1b, 0x0e12b4c2, 0x02e1329e,
  0xaf664fd1, 0xcad18115, 0x6b2395e0, 0x333e92e1, 0x3b240b62, 0xeebeb922, 0x85b2a20e, 0xe6ba0d99,
  0xde720c8c, 0x2da2f728, 0xd0127845, 0x95b794fd, 0x647d0862, 0xe7ccf5f0, 0x5449a36f, 0x877d48fa,
  0xc39dfd27, 0xf33e8d1e, 0x0a476341, 0x992eff74, 0x3a6f6eab, 0xf4f8fd37, 0xa812dc60, 0xa1ebddf8,
  0x991be14c, 0xdb6e6b0d, 0xc67b5510, 0x6d672c37, 0x2765d43b, 0xdcd0e804, 0xf1290dc7, 0xcc00ffa3,
  0xb5390f92, 0x690fed0b, 0x667b9ffb, 0xcedb7d9c, 0xa091cf0b, 0xd9155ea3, 0xbb132f88, 0x515bad24,
  0x7b9479bf, 0x763bd6eb, 0x37392eb3, 0xcc115979, 0x8026e297, 0xf42e312d, 0x6842ada7, 0xc66a2b3b,
  0x12754ccc, 0x782ef11c, 0x6a124237, 0xb79251e7, 0x06a1bbe6, 0x4bfb6350, 0x1a6b1018, 0x11caedfa,
  0x3d25bdd8, 0xe2e1c3c9, 0x44421659, 0x0a121386, 0xd90cec6e, 0xd5abea2a, 0x64af674e, 0xda86a85f,
  0xbebfe988, 0x64e4c3fe, 0x9dbc8057, 0xf0f7c086, 0x60787bf8, 0x6003604d, 0xd1fd8346, 0xf6381fb0,
  0x7745ae04, 0xd736fccc, 0x83426b33, 0xf01eab71, 0xb0804187, 0x3c005e5f, 0x77a057be, 0xbde8ae24,
  0x55464299, 0xbf582e61, 0x4e58f48f, 0xf2ddfda2, 0xf474ef38, 0x8789bdc2, 0x5366f9c3, 0xc8b38e74,
  0xb475f255, 0x46fcd9b9, 0x7aeb2661, 0x8b1ddf84, 0x846a0e79, 0x915f95e2, 0x466e598e, 0x20b45770,
  0x8cd55591, 0xc902de4c, 0xb90bace1, 0xbb8205d0, 0x11a86248, 0x7574a99e, 0xb77f19b6, 0xe0a9dc09,
  0x662d09a1, 0xc4324633, 0xe85a1f02, 0x09f0be8c, 0x4a99a025, 0x1d6efe10, 0x1ab93d1d, 0x0ba5a4df,
  0xa186f20f, 0x2868f169, 0xdcb7da83, 0x573906fe, 0xa1e2ce9b, 0x4fcd7f52, 0x50115e01, 0xa70683fa,
  0xa002b5c4, 0x0de6d027, 0x9af88c27, 0x773f8641, 0xc3604c06, 0x61a806b5, 0xf0177a28, 0xc0f586e0,
  0x006058aa, 0x30dc7d62, 0x11e69ed7, 0x2338ea63, 0x53c2dd94, 0xc2c21634, 0xbbcbee56, 0x90bcb6de,
  0xebfc7da1, 0xce591d76, 0x6f05e409, 0x4b7c0188, 0x39720a3d, 0x7c927c24, 0x86e3725f, 0x724d9db9,
  0x1ac15bb4, 0xd39eb8fc, 0xed545578, 0x08fca5b5, 0xd83d7cd3, 0x4dad0fc4, 0x1e50ef5e, 0xb161e6f8,
  0xa28514d9, 0x6c51133c, 0x6fd5c7e7, 0x56e14ec4, 0x362abfce, 0xddc6c837, 0xd79a3234, 0x92638212,
  0x670efa8e, 0x406000e0, 0x3a39ce37, 0xd3faf5cf, 0xabc27737, 0x5ac52d1b, 0x5cb0679e, 0x4fa33742,
  0xd3822740, 0x99bc9bbe, 0xd5118e9d, 0xbf0f7315, 0xd62d1c7e, 0xc700c47b, 0xb78c1b6b, 0x21a19045,
  0xb26eb1be, 0x6a366eb4, 0x5748ab2f, 0xbc946e79, 0xc6a376d2, 0x6549c2c8, 0x530ff8ee, 0x468dde7d,
  0xd5730a1d, 0x4cd04dc6, 0x2939bbdb, 0xa9ba4650, 0xac9526e8, 0xbe5ee304, 0xa1fad5f0, 0x6a2d519a,
  0x63ef8ce2, 0x9a86ee22, 0xc089c2b8, 0x43242ef6, 0xa51e03aa, 0x9cf2d0a4, 0x83c061ba, 0x9be96a4d,
  0x8fe51550, 0xba645bd6, 0x2826a2f9, 0xa73a3ae1, 0x4ba99586, 0xef5562e9, 0xc72fefd3, 0xf752f7da,
  0x3f046f69, 0x77fa0a59, 0x80e4a915, 0x87b08601, 0x9b09e6ad, 0x3b3ee593, 0xe990fd5a, 0x9e34d797,
  0x2cf0b7d9, 0x022b8b51, 0x96d5ac3a, 0x017da67d, 0xd1cf3ed6, 0x7c7d2d28, 0x1f9f25cf, 0xadf2b89b,
  0x5ad6b472, 0x5a88f54c, 0xe029ac71, 0xe019a5e6, 0x47b0acfd, 0xed93fa9b, 0xe8d3c48d, 0x283b57cc,
  0xf8d56629, 0x79132e28, 0x785f0191, 0xed756055, 0xf7960e44, 0xe3d35e8c, 0x15056dd4, 0x88f46dba,
  0x03a16125, 0x0564f0bd, 0xc3eb9e15, 0x3c9057a2, 0x97271aec, 0xa93a072a, 0x1b3f6d9b, 0x1e6321f5,
  0xf59c66fb, 0x26dcf319, 0x7533d928, 0xb155fdf5, 0x03563482, 0x8aba3cbb, 0x28517711, 0xc20ad9f8,
  0xabcc5167, 0xccad925f, 0x4de81751, 0x3830dc8e, 0x379d5862, 0x9320f991, 0xea7a90c2, 0xfb3e7bce,
  0x5121ce64, 0x774fbe32, 0xa8b6e37e, 0xc3293d46, 0x48de5369, 0x6413e680, 0xa2ae0810, 0xdd6db224,
  0x69852dfd, 0x09072166, 0xb39a460a, 0x6445c0dd, 0x586cdecf, 0x1c20c8ae, 0x5bbef7dd, 0x1b588d40,
  0xccd2017f, 0x6bb4e3bb, 0xdda26a7e, 0x3a59ff45, 0x3e350a44, 0xbcb4cdd5, 0x72eacea8, 0xfa6484bb,
  0x8d6612ae, 0xbf3c6f47, 0xd29be463, 0x542f5d9e, 0xaec2771b, 0xf64e6370, 0x740e0d8d, 0xe75b1357,
  0xf8721671, 0xaf537d5d, 0x4040cb08, 0x4eb4e2cc, 0x34d2466a, 0x0115af84, 0xe1b00428, 0x95983a1d,
  0x06b89fb4, 0xce6ea048, 0x6f3f3b82, 0x3520ab82, 0x011a1d4b, 0x277227f8, 0x611560b1, 0xe7933fdc,
  0xbb3a792b, 0x344525bd, 0xa08839e1, 0x51ce794b, 0x2f32c9b7, 0xa01fbac9, 0xe01cc87e, 0xbcc7d1f6,
  0xcf0111c3, 0xa1e8aac7, 0x1a908749, 0xd44fbd9a, 0xd0dadecb, 0xd50ada38, 0x0339c32a, 0xc6913667,
  0x8df9317c, 0xe0b12b4f, 0xf79e59b7, 0x43f5bb3a, 0xf2d519ff, 0x27d9459c, 0xbf97222c, 0x15e6fc2a,
  0x0f91fc71, 0x9b941525, 0xfae59361, 0xceb69ceb, 0xc2a86459, 0x12baa8d1, 0xb6c1075e, 0xe3056a0c,
  0x10d25065, 0xcb03a442, 0xe0ec6e0e, 0x1698db3b, 0x4c98a0be, 0x3278e964, 0x9f1f9532, 0xe0d392df,
  0xd3a0342b, 0x8971f21e, 0x1b0a7441, 0x4ba3348c, 0xc5be7120, 0xc37632d8, 0xdf359f8d, 0x9b992f2e,
  0xe60b6f47, 0x0fe3f11d, 0xe54cda54, 0x1edad891, 0xce6279cf, 0xcd3e7e6f, 0x1618b166, 0xfd2c1d05,
  0x848fd2c5, 0xf6fb2299, 0xf523f357, 0xa6327623, 0x93a83531, 0x56cccd02, 0xacf08162, 0x5a75ebb5,
  0x6e163697, 0x88d273cc, 0xde966292, 0x81b949d0, 0x4c50901b, 0x71c65614, 0xe6c6c7bd, 0x327a140a,
  0x45e1d006, 0xc3f27b9a, 0xc9aa53fd, 0x62a80f00, 0xbb25bfe2, 0x35bdd2f6, 0x71126905, 0xb2040222,
  0xb6cbcf7c, 0xcd769c2b, 0x53113ec0, 0x1640e3d3, 0x38abbd60, 0x2547adf0, 0xba38209c, 0xf746ce76,
  0x77afa1c5, 0x20756060, 0x85cbfe4e, 0x8ae88dd8, 0x7aaaf9b0, 0x4cf9aa7e, 0x1948c25c, 0x02fb8a8c,
  0x01c36ae4, 0xd6ebe1f9, 0x90d4f869, 0xa65cdea0, 0x3f09252d, 0xc208e69f, 0xb74e6132, 0xce77e25b,
  0x578fdfe3, 0x3ac372e6};

static inline uint32_t bf_f(const uint32_t *k, uint32_t x) {
  const uint32_t *s = k + 18;
  return ((s[x >> 24] + s[256 + (x >> 16 & 255)]) ^ s[512 + (x >> 8 & 255)]) + s[768 + (x & 255)];
}
static void bf_block(const uint32_t *k, bool enc, uint32_t *lp, uint32_t *rp) {
  uint32_t l = *lp, r = *rp;
  for (int i = 0; i < 16; i++) {
    l ^= k[enc ? i : 17 - i];
    r ^= bf_f(k, l);
    uint32_t t = l; l = r; r = t;
  }
  *lp = r ^ k[enc ? 17 : 0];
  *rp = l ^ k[enc ? 16 : 1];
}
static inline void put32(uint8_t *p, uint32_t x) { p[0] = (uint8_t)(x >> 24); p[1] = (uint8_t)(x >> 16); p[2] = (uint8_t)(x >> 8); p[3] = (uint8_t)x; }

/* The key schedule, as bytes: what Cipher.init works out, for rt_crypto_blowfish */
V rt_crypto_blowfish_key(V key) {
  PArr *kb = secret_key(key);
  if (kb->n > 56) rt_error("java.security.InvalidKeyException", "Key too long (> 448 bits)");
  uint32_t k[1042], l = 0, r = 0;
  memcpy(k, BLOWFISH, sizeof k);
  for (int i = 0; i < 72; i++) k[i / 4] ^= (uint32_t)kb->data[i % kb->n] << (24 - 8 * (i % 4));
  for (int i = 0; i < 1042; i += 2) {
    bf_block(k, true, &l, &r);
    k[i] = l; k[i + 1] = r;
  }
  return bytes_of((const uint8_t *)k, sizeof k);
}
V rt_crypto_blowfish(V encrypt, V schedule, V data) {
  uint32_t k[1042];
  memcpy(k, bytes_arg(schedule)->data, sizeof k);
  PArr *d = bytes_arg(data);
  if (d->n % 8) rt_error("javax.crypto.IllegalBlockSizeException", "Input length not multiple of 8 bytes");
  V res = rt_parr_new(PA_BYTE, d->n);
  uint8_t *out = ((PArr *)res)->data;
  bool enc = TRUTHY(encrypt);
  for (int64_t i = 0; i < d->n; i += 8) {
    uint32_t l = be32(d->data + i), r = be32(d->data + i + 4);
    bf_block(k, enc, &l, &r);
    put32(out + i, l); put32(out + i + 4, r);
  }
  return res;
}

/* ------------------------------------- RSA: powers modulo an odd number, primes
 *
 * Numbers are little-endian arrays of 64-bit words, as long as the modulus.
 * Montgomery's multiplication, and a power by windows of four bits whose
 * table is read in full each time: the time depends on the sizes alone. */

#define MP_MAX 256                               /* words: 16384 bits, the JDK's most */
typedef unsigned __int128 u128;

static void mp_load(uint64_t *w, int n, const uint8_t *p, size_t len) {
  memset(w, 0, sizeof *w * (size_t)n);
  for (size_t i = 0; i < len && i / 8 < (size_t)n; i++) w[i / 8] |= (uint64_t)p[len - 1 - i] << (i % 8 * 8);
}
static void mp_store(const uint64_t *w, uint8_t *p, size_t len) {
  for (size_t i = 0; i < len; i++) p[len - 1 - i] = (uint8_t)(w[i / 8] >> (i % 8 * 8));
}
/* r = a - m when a (with a word `top` above) is m or more, else a */
static void mp_reduce(uint64_t *r, const uint64_t *a, uint64_t top, const uint64_t *m, int n) {
  uint64_t t[MP_MAX], borrow = 0;
  for (int i = 0; i < n; i++) {
    u128 d = (u128)a[i] - m[i] - borrow;
    t[i] = (uint64_t)d; borrow = (uint64_t)(d >> 64) & 1;
  }
  uint64_t keep = 0 - (uint64_t)(top < borrow);
  for (int i = 0; i < n; i++) r[i] = (a[i] & keep) | (t[i] & ~keep);
}
static uint64_t mont_inv(uint64_t m0) {           /* -1/m0 mod 2^64 */
  uint64_t x = m0;
  for (int i = 0; i < 6; i++) x *= 2 - m0 * x;
  return 0 - x;
}
static void mont_mul(uint64_t *r, const uint64_t *a, const uint64_t *b, const uint64_t *m, uint64_t inv, int n) {
  uint64_t t[MP_MAX + 2] = {0};
  for (int i = 0; i < n; i++) {
    uint64_t c = 0;
    for (int j = 0; j < n; j++) { u128 x = (u128)a[j] * b[i] + t[j] + c; t[j] = (uint64_t)x; c = (uint64_t)(x >> 64); }
    u128 x = (u128)t[n] + c; t[n] = (uint64_t)x; t[n + 1] = (uint64_t)(x >> 64);
    uint64_t q = t[0] * inv;
    x = (u128)q * m[0] + t[0]; c = (uint64_t)(x >> 64);
    for (int j = 1; j < n; j++) { x = (u128)q * m[j] + t[j] + c; t[j - 1] = (uint64_t)x; c = (uint64_t)(x >> 64); }
    x = (u128)t[n] + c; t[n - 1] = (uint64_t)x; t[n] = t[n + 1] + (uint64_t)(x >> 64);
  }
  mp_reduce(r, t, t[n], m, n);
}
/* one = R mod m, rr = R^2 mod m, where R = 2^(64 n) */
static void mont_setup(uint64_t *one, uint64_t *rr, const uint64_t *m, int n) {
  uint64_t x[MP_MAX] = {1};                       /* 1 < m: double it, reduced */
  for (int i = 0; i < 128 * n; i++) {
    uint64_t top = x[n - 1] >> 63;
    for (int j = n - 1; j > 0; j--) x[j] = x[j] << 1 | x[j - 1] >> 63;
    x[0] <<= 1;
    mp_reduce(x, x, top, m, n);
    if (i == 64 * n - 1) memcpy(one, x, sizeof *x * (size_t)n);
  }
  memcpy(rr, x, sizeof *x * (size_t)n);
}
/* r = base^exp, base and r in Montgomery's form */
static void mont_pow(uint64_t *r, const uint64_t *base, const uint64_t *e, int en, const uint64_t *one,
                     const uint64_t *m, uint64_t inv, int n) {
  uint64_t *tab = malloc(sizeof *tab * 16 * (size_t)n), x[MP_MAX], y[MP_MAX];
  if (!tab) rt_error("java.lang.OutOfMemoryError", "Java heap space");
  memcpy(tab, one, sizeof *x * (size_t)n);
  for (int i = 1; i < 16; i++) mont_mul(tab + i * n, tab + (i - 1) * n, base, m, inv, n);
  memcpy(x, one, sizeof *x * (size_t)n);
  for (int i = en * 16 - 1; i >= 0; i--) {
    for (int k = 0; k < 4; k++) mont_mul(x, x, x, m, inv, n);
    uint64_t d = e[i / 16] >> (i % 16 * 4) & 15;
    memset(y, 0, sizeof *y * (size_t)n);
    for (uint64_t k = 0; k < 16; k++) {
      uint64_t take = 0 - (uint64_t)(k == d);
      for (int j = 0; j < n; j++) y[j] |= tab[k * (uint64_t)n + (uint64_t)j] & take;
    }
    mont_mul(x, x, y, m, inv, n);
  }
  memcpy(r, x, sizeof *x * (size_t)n);
  free(tab);
}

/* base^exp mod m, all unsigned and big-endian; m odd, base less than m; as
   long as m is */
V rt_crypto_modpow(V base, V exp, V mod) {
  PArr *b = bytes_arg(base), *e = bytes_arg(exp), *mb = bytes_arg(mod);
  int n = (int)((mb->n + 7) / 8), en = (int)((e->n + 7) / 8);
  if (n < 1 || n > MP_MAX || en > MP_MAX || !(mb->data[mb->n - 1] & 1))
    rt_error("java.lang.ArithmeticException", "unsupported modulus");
  uint64_t m[MP_MAX], x[MP_MAX], ew[MP_MAX], one[MP_MAX], rr[MP_MAX], unit[MP_MAX] = {1};
  mp_load(m, n, mb->data, (size_t)mb->n);
  mp_load(x, n, b->data, (size_t)b->n);
  mp_load(ew, en, e->data, (size_t)e->n);
  uint64_t inv = mont_inv(m[0]);
  mont_setup(one, rr, m, n);
  mont_mul(x, x, rr, m, inv, n);
  mont_pow(x, x, ew, en, one, m, inv, n);
  mont_mul(x, x, unit, m, inv, n);
  V res = rt_parr_new(PA_BYTE, mb->n);
  mp_store(x, ((PArr *)res)->data, (size_t)mb->n);
  return res;
}

static bool mp_prime(const uint64_t *m, int n, int rounds) {       /* Miller and Rabin's test */
  uint64_t d[MP_MAX], one[MP_MAX], rr[MP_MAX], minus[MP_MAX], x[MP_MAX], inv = mont_inv(m[0]);
  size_t size = sizeof *m * (size_t)n;
  memcpy(d, m, size);
  d[0] &= ~1ULL;
  int s = 0;
  while (!(d[0] & 1)) {
    for (int j = 0; j < n; j++) d[j] = d[j] >> 1 | (j + 1 < n ? d[j + 1] << 63 : 0);
    s++;
  }
  mont_setup(one, rr, m, n);
  uint64_t borrow = 0;
  for (int j = 0; j < n; j++) { u128 t = (u128)m[j] - one[j] - borrow; minus[j] = (uint64_t)t; borrow = (uint64_t)(t >> 64) & 1; }
  for (int i = 0; i < rounds; i++) {
    rt_secure_random(x, size);
    x[n - 1] >>= 2;                                /* less than m, whose two top bits are set */
    x[0] |= 2;
    mont_pow(x, x, d, n, one, m, inv, n);          /* a random number is random in either form */
    bool ok = !memcmp(x, one, size) || !memcmp(x, minus, size);
    for (int k = 1; k < s && !ok; k++) {
      mont_mul(x, x, x, m, inv, n);
      ok = !memcmp(x, minus, size);
    }
    if (!ok) return false;
  }
  return true;
}

/* A random prime of so many bits, its two top bits set (the product of two
   such has all its bits): probably prime, wrongly with a chance below 2^-100 */
V rt_crypto_prime(V bits_v) {
  int bits = (int)rt_to_i64(bits_v), n = (bits + 63) / 64, top = (bits - 1) % 64;
  if (bits < 128 || n > MP_MAX) rt_error("java.lang.IllegalArgumentException", "unsupported prime size");
  uint64_t m[MP_MAX];
  for (;;) {
    rt_secure_random(m, sizeof *m * (size_t)n);
    if (top < 63) m[n - 1] &= (2ULL << top) - 1;
    m[n - 1] |= 1ULL << top;
    if (top) m[n - 1] |= 1ULL << (top - 1); else m[n - 2] |= 1ULL << 63;
    m[0] |= 1;
    bool small = false;
    for (uint64_t p = 3; p < 2000 && !small; p += 2) {
      uint64_t r = 0;
      for (int j = n - 1; j >= 0; j--) r = (uint64_t)(((u128)r << 64 | m[j]) % p);
      small = !r;
    }
    if (!small && mp_prime(m, n, 50)) break;
  }
  V res = rt_parr_new(PA_BYTE, (bits + 7) / 8);
  mp_store(m, ((PArr *)res)->data, (size_t)(bits + 7) / 8);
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
