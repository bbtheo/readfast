// Decompresses gzip files (RFC 1951 and 1952). R does this with a decoder that takes a byte
// at a time, on the main thread. This one keeps 56 or more bits at hand, looks codes up in
// tables that also hold the match lengths, copies matches 16 bytes at a time, and does not
// call R, so that several files can be decompressed at the same time.
#include "engine.h"
#include <algorithm>
#include <cstdlib>
#include <new>
#if defined(RF_HAVE_AVX2)
#include <immintrin.h>
#endif

namespace rf {

// ---- checksum ----
struct CrcTable {
  uint32_t t[8][256];
  CrcTable() {
    for (uint32_t i = 0; i < 256; i++) {
      uint32_t c = i;
      for (int k = 0; k < 8; k++) c = c & 1 ? c >> 1 ^ 0xedb88320u : c >> 1;
      t[0][i] = c;
    }
    for (uint32_t i = 0; i < 256; i++)
      for (int k = 1; k < 8; k++) t[k][i] = t[k - 1][i] >> 8 ^ t[0][t[k - 1][i] & 255];
  }
};
static const CrcTable CRC;

static uint32_t crc_bytes(uint32_t c, const char* p, size_t n) {
  for (; n >= 8; p += 8, n -= 8) {
    const uint64_t x = load8(p) ^ c;
    c = CRC.t[7][x & 255] ^ CRC.t[6][x >> 8 & 255] ^ CRC.t[5][x >> 16 & 255] ^ CRC.t[4][x >> 24 & 255] ^
        CRC.t[3][x >> 32 & 255] ^ CRC.t[2][x >> 40 & 255] ^ CRC.t[1][x >> 48 & 255] ^ CRC.t[0][x >> 56];
  }
  for (; n; p++, n--) c = c >> 8 ^ CRC.t[0][(c ^ (uint8_t)*p) & 255];
  return c;
}

#if defined(RF_HAVE_AVX2)
// Folds 64 bytes at a time (Gopal et al., Fast CRC Computation Using PCLMULQDQ, Intel 2009).
#define RF_CLMUL __attribute__((target("pclmul,sse4.1")))
RF_CLMUL static inline __m128i fold(__m128i x, __m128i k, const char* p) {
  return _mm_xor_si128(_mm_xor_si128(_mm_clmulepi64_si128(x, k, 0x00), _mm_clmulepi64_si128(x, k, 0x11)),
                       _mm_loadu_si128((const __m128i*)p));
}
RF_CLMUL static uint32_t crc_fold(uint32_t c, const char* p, size_t n) {   // n: a multiple of 16, at least 64
  const __m128i far = _mm_set_epi64x(0x1c6e41596, 0x154442bd4), near = _mm_set_epi64x(0x0ccaa009e, 0x1751997d0);
  __m128i x[4];
  char s[64];
  memcpy(s, p, 64);
  const uint32_t first = load4(s) ^ c;
  memcpy(s, &first, 4);
  for (int k = 0; k < 4; k++) x[k] = _mm_loadu_si128((const __m128i*)(s + 16 * k));
  for (p += 64, n -= 64; n >= 64; p += 64, n -= 64)
    for (int k = 0; k < 4; k++) x[k] = fold(x[k], far, p + 16 * k);
  __m128i a = x[0];
  for (int k = 1; k < 4; k++) { _mm_storeu_si128((__m128i*)s, x[k]); a = fold(a, near, s); }
  for (; n; p += 16, n -= 16) a = fold(a, near, p);
  _mm_storeu_si128((__m128i*)s, a);
  return crc_bytes(0, s, 16);   // what is left has the same remainder as the data
}
#endif

static uint32_t crc32(uint32_t c, const char* p, size_t n) {
#if defined(RF_HAVE_AVX2)
  static const bool fast = __builtin_cpu_supports("pclmul") && __builtin_cpu_supports("sse4.1");
  if (fast && n >= 64) {
    const size_t k = n & ~(size_t)15;
    c = crc_fold(c, p, k);
    p += k;
    n -= k;
  }
#endif
  return crc_bytes(c, p, n);
}

// ---- codes ----
// Table entries: bits 0-7 how many bits to drop, 8-15 the length of the code itself, 16-30 the
// literal, or the smallest length or distance. Bit 31 marks a literal.
static const uint32_t LITERAL = 0x80000000u, SPECIAL = 0x8000u;   // SPECIAL: see below
static const uint32_t LINK = 0x4000u, STOP = 0x2000u;             // else the code does not exist
static const int LBITS = 10, DBITS = 8;
static const size_t LROOM = 2400, DROOM = 600;   // zlib's enough.c gives 2342 or less, and 402

static const uint16_t LEN0[31] = {3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31,
                                  35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258};
static const uint8_t LENX[31] = {0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0};
static const uint16_t DIST0[32] = {1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193, 257, 385, 513, 769,
                                   1025, 1537, 2049, 3073, 4097, 6145, 8193, 12289, 16385, 24577};
static const uint8_t DISTX[32] = {0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7, 8, 8, 9, 9, 10, 10,
                                  11, 11, 12, 12, 13, 13};

static uint32_t literal_entry(int s, int len) {
  if (s < 256) return LITERAL | (uint32_t)s << 16 | (uint32_t)len;
  if (s == 256) return SPECIAL | STOP | (uint32_t)len;
  if (s > 285) return SPECIAL;
  return (uint32_t)LEN0[s - 257] << 16 | (uint32_t)len << 8 | (uint32_t)(len + LENX[s - 257]);
}
static uint32_t distance_entry(int s, int len) {
  if (s > 29) return SPECIAL;
  return (uint32_t)DIST0[s] << 16 | (uint32_t)len << 8 | (uint32_t)(len + DISTX[s]);
}
static uint32_t length_entry(int s, int len) { return (uint32_t)s << 16 | (uint32_t)len; }

static const char* const BAD = "The compressed data are damaged.";

// Fills a table for codes of the given lengths. Codes longer than `bits` continue in further
// tables behind the first one.
template <class F> static void build(uint32_t* t, size_t room, int bits, const uint8_t* len, int n, F entry) {
  int count[16] = {}, at[17] = {};
  for (int s = 0; s < n; s++) count[len[s]]++;
  count[0] = 0;
  int longest = 15;
  while (longest && !count[longest]) longest--;
  int left = 1;   // codes of this length that no shorter code has used up
  for (int l = 1; l <= 15; l++) {
    left = left * 2 - count[l];
    if (left < 0) throw Error{BAD};
    at[l + 1] = at[l] + count[l];
  }
  if (left > 0 && longest > 1) throw Error{BAD};
  uint16_t sorted[320];
  for (int s = 0; s < n; s++) if (len[s]) sorted[at[len[s]]++] = (uint16_t)s;
  const size_t main = (size_t)1 << bits;
  std::fill(t, t + main, SPECIAL);
  size_t end = main;
  uint32_t code = 0;   // with the first bit lowest, as in the file
  const uint16_t* s = sorted;
  for (int l = 1; l <= longest; l++) {
    for (; count[l]; count[l]--) {
      if (l <= bits) {
        const uint32_t e = entry(*s++, l);
        for (size_t i = code; i < main; i += (size_t)1 << l) t[i] = e;
      } else {
        uint32_t& link = t[code & (main - 1)];
        if (!(link & LINK)) {   // a table for all codes that begin like this one
          int more = l - bits;
          for (int free = 1 << more; bits + more < longest; more++) {
            if ((free -= count[bits + more]) <= 0) break;
            free *= 2;
          }
          if (end + ((size_t)1 << more) > room) throw Error{BAD};
          std::fill(t + end, t + end + ((size_t)1 << more), SPECIAL);
          link = (uint32_t)end << 16 | SPECIAL | LINK | (uint32_t)more;
          end += (size_t)1 << more;
        }
        const uint32_t e = entry(*s++, l - bits);
        uint32_t* sub = t + (link >> 16);
        for (size_t i = code >> bits, z = (size_t)1 << (link & 31); i < z; i += (size_t)1 << (l - bits)) sub[i] = e;
      }
      uint32_t top = 1u << (l - 1);   // add one, from the other end
      while (code & top) top >>= 1;
      code = top ? (code & (top - 1)) + top : 0;
    }
  }
}

// ---- files ----
struct Inflater {
  static const size_t IN = 256 << 10, OUT = 512 << 10, WINDOW = 32768, SLACK = 320;
  const std::function<size_t(char*, size_t)>& get;
  const std::function<bool(const char*, size_t)>& put;
  std::unique_ptr<char[]> ibuf{new char[8 + IN + 64]()}, obuf{new char[WINDOW + OUT + SLACK]};
  const char *in = ibuf.get() + 8, *ie = in;       // what is left of the input
  bool last = false, more = true;                  // the end of the file is in the buffer; put() wants more
  uint64_t bb = 0;                                 // bits at hand
  uint32_t nb = 0;
  char *o = obuf.get() + WINDOW, *from = o;        // write here; not passed on from here
  char* const oe = obuf.get() + WINDOW + OUT;
  uint64_t total = 0;                              // of this member
  uint32_t crc = 0xffffffffu;
  uint32_t lt[LROOM], dt[DROOM];

  Inflater(const std::function<size_t(char*, size_t)>& g, const std::function<bool(const char*, size_t)>& p) : get(g), put(p) {}

  void fill() {   // 64 zeros follow the end of the file, and align() may go back 8 bytes
    size_t n = (size_t)(ie - in);
    if (last) { if (in > ie + 8) throw Error{"The compressed file ends too early."}; return; }
    char* const b = ibuf.get() + 8;
    memmove(b - 8, in - 8, n + 8);
    in = b;
    while (n < IN) {
      size_t g = get(b + n, IN - n);
      if (!g) { last = true; break; }
      n += g;
    }
    ie = in + n;
    memset(b + n, 0, 64);
  }
  void flush() {
    const size_t n = (size_t)(o - from);
    crc = crc32(crc, from, n);
    total += n;
    if (n && more) more = put(from, n);
    if (o - obuf.get() > (ptrdiff_t)WINDOW) memmove(obuf.get(), o - WINDOW, WINDOW);
    from = o = obuf.get() + WINDOW;
  }
  void refill() {   // to 56 bits or more
    bb |= load8(in) << nb;
    in += (63 - nb) >> 3;
    nb |= 56;
  }
  uint32_t bits(int n) {
    if (ie - in < 32) fill();
    refill();
    uint32_t x = (uint32_t)(bb & (((uint64_t)1 << n) - 1));
    bb >>= n; nb -= (uint32_t)n;
    return x;
  }
  void align() {   // back to whole bytes
    in -= (nb - (nb & 7)) >> 3;
    bb = 0; nb = 0;
    if (in > ie) throw Error{"The compressed file ends too early."};
  }
  // The next byte, when aligned.
  bool empty() { if (in >= ie) fill(); return in >= ie; }
  uint32_t byte() {
    if (empty()) throw Error{"The compressed file ends too early."};
    return (uint8_t)*in++;
  }
  uint32_t word() {
    uint32_t x = 0;
    for (int k = 0; k < 4; k++) x |= byte() << 8 * k;
    return x;
  }

  bool header() {   // false: no more members
    if (empty() || byte() != 0x1f || empty() || byte() != 0x8b) return false;
    if (byte() != 8) throw Error{BAD};
    const uint32_t flags = byte();
    if (flags & 0xe0) throw Error{BAD};
    for (int k = 0; k < 6; k++) byte();
    if (flags & 4) { uint32_t n = byte(); n |= byte() << 8; while (n--) byte(); }
    for (uint32_t f : {8, 16}) if (flags & f) while (byte()) {}
    if (flags & 2) { byte(); byte(); }
    return true;
  }

  void stored() {
    align();
    uint32_t w = word();
    size_t n = w & 0xffff;
    if (n != (~w >> 16 & 0xffff)) throw Error{BAD};
    while (n) {
      if (o >= oe) flush();   // block() may end one byte behind oe
      if (empty()) throw Error{"The compressed file ends too early."};
      size_t k = std::min(n, std::min((size_t)(ie - in), (size_t)(oe - o)));
      memcpy(o, in, k);
      o += k; in += k; n -= k;
    }
  }

  void tables(int kind) {
    uint8_t len[320] = {};
    if (kind == 1) {
      std::fill(len, len + 144, (uint8_t)8);
      std::fill(len + 144, len + 256, (uint8_t)9);
      std::fill(len + 256, len + 280, (uint8_t)7);
      std::fill(len + 280, len + 288, (uint8_t)8);
      build(lt, LROOM, LBITS, len, 288, literal_entry);
      std::fill(len, len + 32, (uint8_t)5);
      build(dt, DROOM, DBITS, len, 32, distance_entry);
      return;
    }
    static const uint8_t order[19] = {16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15};
    const int nl = (int)bits(5) + 257, nd = (int)bits(5) + 1, nc = (int)bits(4) + 4;
    if (nl > 286 || nd > 30) throw Error{BAD};
    uint8_t cl[19] = {};
    for (int i = 0; i < nc; i++) cl[order[i]] = (uint8_t)bits(3);
    uint32_t ct[128];
    build(ct, 128, 7, cl, 19, length_entry);
    for (int i = 0; i < nl + nd;) {
      if (ie - in < 32) fill();
      refill();
      const uint32_t e = ct[bb & 127];
      if (e & SPECIAL) throw Error{BAD};
      bb >>= e & 255; nb -= e & 255;
      const uint32_t s = e >> 16;
      if (s < 16) { len[i++] = (uint8_t)s; continue; }
      if (s == 16 && !i) throw Error{BAD};
      const uint8_t v = s == 16 ? len[i - 1] : 0;
      int k = s == 16 ? 3 + (int)bits(2) : s == 17 ? 3 + (int)bits(3) : 11 + (int)bits(7);
      if (i + k > nl + nd) throw Error{BAD};
      while (k--) len[i++] = v;
    }
    if (!len[256]) throw Error{BAD};
    build(lt, LROOM, LBITS, len, nl, literal_entry);
    build(dt, DROOM, DBITS, len + nl, nd, distance_entry);
  }

  void block() {
    // Copies in registers, or the compiler would write them back at every step.
    uint64_t b = bb;
    uint32_t n = nb;
    const char* i = in;
    char* q = o;
    auto fill_bits = [&] { b |= load8(i) << n; i += (63 - n) >> 3; n |= 56; };
    for (;;) {
      if (__builtin_expect(q >= oe || ie - i < 32, 0)) {
        in = i; o = q;
        if (q >= oe) { flush(); if (!more) return; }
        if (ie - in < 32) fill();
        i = in; q = o;
      }
      fill_bits();
      uint32_t e = lt[b & ((1u << LBITS) - 1)];
      if (e & LITERAL) {   // at most two more fit in the bits at hand, with a length behind them
        b >>= e & 255; n -= e & 255;
        *q++ = (char)(e >> 16);
        e = lt[b & ((1u << LBITS) - 1)];
        if (e & LITERAL) {
          b >>= e & 255; n -= e & 255;
          *q++ = (char)(e >> 16);
          e = lt[b & ((1u << LBITS) - 1)];
          if (e & LITERAL) {
            b >>= e & 255; n -= e & 255;
            *q++ = (char)(e >> 16);
            continue;
          }
        }
      }
      if (__builtin_expect(e & SPECIAL, 0)) {
        if (e & LINK) {
          b >>= LBITS; n -= LBITS;
          e = lt[(e >> 16) + (b & ((1u << (e & 31)) - 1))];
          if (e & LITERAL) {
            b >>= e & 255; n -= e & 255;
            *q++ = (char)(e >> 16);
            continue;
          }
        }
        if (e & SPECIAL) {
          if (!(e & STOP)) throw Error{BAD};
          b >>= e & 255; n -= e & 255;
          break;
        }
      }
      const size_t len = (e >> 16) + (size_t)((b & (((uint64_t)1 << (e & 255)) - 1)) >> (e >> 8 & 255));
      b >>= e & 255; n -= e & 255;
      fill_bits();
      e = dt[b & ((1u << DBITS) - 1)];
      if (__builtin_expect(e & SPECIAL, 0)) {
        if (!(e & LINK)) throw Error{BAD};
        b >>= DBITS; n -= DBITS;
        e = dt[(e >> 16) + (b & ((1u << (e & 31)) - 1))];
        if (e & SPECIAL) throw Error{BAD};
      }
      const size_t dist = (e >> 16 & 0x7fff) + (size_t)((b & (((uint64_t)1 << (e & 255)) - 1)) >> (e >> 8 & 255));
      b >>= e & 255; n -= e & 255;
      if (__builtin_expect(dist > (uint64_t)(q - from) + total, 0)) throw Error{BAD};
      const char* s = q - dist;
      char* const z = q + len;
      if (dist >= 16) do { memcpy(q, s, 16); q += 16; s += 16; } while (q < z);
      else if (dist >= 8) do { memcpy(q, s, 8); q += 8; s += 8; } while (q < z);
      else if (dist == 1) memset(q, *s, len);
      else do *q++ = *s++; while (q < z);
      q = z;
    }
    in = i; o = q; bb = b; nb = n;
  }

  void all() {
    bool any = false;
    while (more && header()) {
      any = true;
      total = 0;
      crc = 0xffffffffu;
      bool final = false;
      while (!final && more) {
        final = bits(1);
        const uint32_t kind = bits(2);
        if (kind == 3) throw Error{BAD};
        if (kind == 0) stored(); else { tables((int)kind); block(); }
      }
      if (!more) return;
      flush();
      align();
      const uint32_t want = word(), size = word();
      if (more && (want != ~crc || size != (uint32_t)total)) throw Error{BAD};
    }
    if (!any) throw Error{BAD};
  }
};

void gunzip(const std::function<size_t(char*, size_t)>& get, const std::function<bool(const char*, size_t)>& put) {
  std::unique_ptr<Inflater> f(new Inflater(get, put));
  f->all();
}

}  // namespace rf
