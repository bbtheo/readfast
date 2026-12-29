// SIMD kernels. Included by kernels_base.cpp and kernels_avx2.cpp, which define
// RF_NS (namespace) and optionally RF_AVX2. Only plain static functions here: an inline
// function shared with other files could leak AVX2 code into the baseline build.
namespace rf {
namespace RF_NS {

// ---- 64 bytes at a time ----
#if defined(RF_AVX2)
struct V64 { __m256i a, b; };
static inline V64 load64(const char* p) {
  return {_mm256_loadu_si256((const __m256i*)p), _mm256_loadu_si256((const __m256i*)(p + 32))};
}
static inline uint64_t eq(const V64& v, char c) {
  __m256i x = _mm256_set1_epi8(c);
  return (uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(v.a, x)) |
         ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(v.b, x)) << 32);
}
static inline uint64_t eq2(const V64& v, char c, char d) {
  __m256i x = _mm256_set1_epi8(c), y = _mm256_set1_epi8(d);
  return (uint32_t)_mm256_movemask_epi8(_mm256_or_si256(_mm256_cmpeq_epi8(v.a, x), _mm256_cmpeq_epi8(v.a, y))) |
         ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_or_si256(_mm256_cmpeq_epi8(v.b, x), _mm256_cmpeq_epi8(v.b, y))) << 32);
}
#elif defined(__SSE2__)
struct V64 { __m128i v[4]; };
static inline V64 load64(const char* p) {
  V64 r;
  for (int i = 0; i < 4; i++) r.v[i] = _mm_loadu_si128((const __m128i*)(p + 16 * i));
  return r;
}
static inline uint64_t eq(const V64& v, char c) {
  __m128i x = _mm_set1_epi8(c);
  uint64_t m = 0;
  for (int i = 0; i < 4; i++)
    m |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v.v[i], x)) << (16 * i);
  return m;
}
static inline uint64_t eq2(const V64& v, char c, char d) { return eq(v, c) | eq(v, d); }
#elif defined(__ARM_NEON) && defined(__aarch64__)
struct V64 { uint8x16_t v[4]; };
static inline V64 load64(const char* p) {
  V64 r;
  for (int i = 0; i < 4; i++) r.v[i] = vld1q_u8((const uint8_t*)p + 16 * i);
  return r;
}
static inline uint64_t mask64(uint8x16_t a, uint8x16_t b, uint8x16_t c, uint8x16_t d) {
  static const uint8_t bits[16] = {1, 2, 4, 8, 16, 32, 64, 128, 1, 2, 4, 8, 16, 32, 64, 128};
  const uint8x16_t w = vld1q_u8(bits);
  uint8x16_t x = vpaddq_u8(vandq_u8(a, w), vandq_u8(b, w));
  uint8x16_t y = vpaddq_u8(vandq_u8(c, w), vandq_u8(d, w));
  x = vpaddq_u8(x, y);
  x = vpaddq_u8(x, x);
  return vgetq_lane_u64(vreinterpretq_u64_u8(x), 0);
}
static inline uint64_t eq(const V64& v, char c) {
  uint8x16_t x = vdupq_n_u8((uint8_t)c);
  return mask64(vceqq_u8(v.v[0], x), vceqq_u8(v.v[1], x), vceqq_u8(v.v[2], x), vceqq_u8(v.v[3], x));
}
static inline uint64_t eq2(const V64& v, char c, char d) { return eq(v, c) | eq(v, d); }
#else
struct V64 { uint64_t v[8]; };
static inline V64 load64(const char* p) { V64 r; memcpy(r.v, p, 64); return r; }
static inline uint64_t eq(const V64& v, char c) {
  const uint64_t L = 0x7f7f7f7f7f7f7f7fULL, pat = 0x0101010101010101ULL * (uint8_t)c;
  uint64_t m = 0;
  for (int i = 0; i < 8; i++) {
    uint64_t x = v.v[i] ^ pat;
    x = ~(((x & L) + L) | x | L);  // 0x80 in every byte that was equal
    m |= (((x >> 7) * 0x0102040810204080ULL) >> 56) << (8 * i);
  }
  return m;
}
static inline uint64_t eq2(const V64& v, char c, char d) { return eq(v, c) | eq(v, d); }
#endif

static inline uint64_t prefix_xor(uint64_t x) {
  x ^= x << 1; x ^= x << 2; x ^= x << 4; x ^= x << 8; x ^= x << 16; x ^= x << 32;
  return x;
}

// ---- counting pass ----
// Counts rows that start in p[0, len). A row starts right after an unquoted newline, so
// p[-1] must be readable. Works out both possible quote states at once.
static void count(const char* p, size_t len, const Dialect& d, bool skip_blank, Count* out) {
  const char q = d.quote;
  uint64_t rows0 = 0, rows1 = 0, bad0 = 0, bad1 = 0, nul = 0, crlf = 0, anyq = 0,
           blank0 = 0, blank1 = 0;
  uint64_t in = 0;                              // ~0 while an odd number of quotes has been seen
  // Carries: the previous byte ended a row. If we start inside quotes it cannot have.
  uint64_t nl0 = (uint8_t)p[-1] == (uint8_t)d.eol, nl1 = 0;
  uint64_t cr_c = p[-1] == '\r';                // carry: previous byte was \r
  uint64_t sep_c = nl0 | (p[-1] == d.delim) | (q && p[-1] == q);
  uint64_t cl0 = 0, cl1 = 0;                    // carry: previous byte closed a quoted field
  for (size_t i = 0; i < len; i += 64) {
    V64 v = load64(p + i);
    uint64_t valid = len - i >= 64 ? ~(uint64_t)0 : (((uint64_t)1 << (len - i)) - 1);
    uint64_t nl = eq(v, d.eol), cr = d.eol == '\n' ? eq(v, '\r') : 0;
    uint64_t qm = q ? eq(v, q) & valid : 0;
    nul |= eq(v, 0) & valid;
    crlf |= ((cr << 1) | cr_c) & nl;
    cr_c = cr >> 63;
    uint64_t s0, s1;
    if (!qm && !(cl0 | cl1)) {
      uint64_t u0 = nl & ~in, u1 = nl & in;
      s0 = (u0 << 1) | nl0; nl0 = u0 >> 63;
      s1 = (u1 << 1) | nl1; nl1 = u1 >> 63;
      if (q) sep_c = (nl | eq(v, d.delim)) >> 63;
    } else {
      anyq = 1;
      uint64_t st = prefix_xor(qm) ^ in;        // state after each byte
      in = (uint64_t)((int64_t)st >> 63);
      uint64_t u0 = nl & ~st, u1 = nl & st;
      s0 = (u0 << 1) | nl0; nl0 = u0 >> 63;
      s1 = (u1 << 1) | nl1; nl1 = u1 >> 63;
      uint64_t sep = nl | eq(v, d.delim) | qm;
      uint64_t before = (sep << 1) | sep_c;     // an opening quote must follow one of these
      uint64_t after = sep | cr;                // a closing quote must be followed by one of these
      sep_c = sep >> 63;
      uint64_t up = qm & st, dn = qm & ~st;
      bad0 |= (up & ~before) | (((dn << 1) | cl0) & ~after & valid);
      bad1 |= (dn & ~before) | (((up << 1) | cl1) & ~after & valid);
      cl0 = dn >> 63;
      cl1 = up >> 63;
    }
    s0 &= valid; s1 &= valid;
    blank0 |= s0 & (nl | cr); blank1 |= s1 & (nl | cr);
    if (skip_blank) {
      s0 &= ~nl; s1 &= ~nl;
      uint64_t c = (s0 | s1) & cr;
      while (c) {                               // row starting with \r: blank only if \n follows
        int b = __builtin_ctzll(c);
        c &= c - 1;
        if (p[i + b + 1] == '\n') { s0 &= ~((uint64_t)1 << b); s1 &= ~((uint64_t)1 << b); }
      }
    }
    rows0 += (uint64_t)__builtin_popcountll(s0);
    rows1 += (uint64_t)__builtin_popcountll(s1);
  }
  if (cl0 | cl1) {                              // quote on the very last byte: look at the next one
    char c = p[len];
    bool ok = c == d.eol || c == d.delim || c == q || c == '\r';
    if (!ok) { bad0 |= cl0; bad1 |= cl1; }
  }
  out->rows[0] = rows0; out->rows[1] = rows1;
  out->bad[0] = bad0 != 0; out->bad[1] = bad1 != 0;
  out->blank[0] = blank0 != 0; out->blank[1] = blank1 != 0;
  out->odd = in != 0;
  out->any_quote = anyq != 0; out->crlf = crlf != 0; out->nul = nul != 0;
}

// ---- separator index ----
static inline uint32_t* emit(uint64_t m, uint32_t at, uint32_t* out) {
  int n = __builtin_popcountll(m);
  for (int k = 0; k < 8; k++) { out[k] = at + (uint32_t)__builtin_ctzll(m | ((uint64_t)1 << 63)); m &= m - 1; }
  if (__builtin_expect(n > 8, 0)) {
    for (int k = 8; k < 16; k++) { out[k] = at + (uint32_t)__builtin_ctzll(m | ((uint64_t)1 << 63)); m &= m - 1; }
    for (int k = 16; k < n; k++) { out[k] = at + (uint32_t)__builtin_ctzll(m); m &= m - 1; }
  }
  return out + n;
}

static uint32_t* index(const char* p, size_t len, uint32_t base, const Dialect& d, bool quotes,
                       uint64_t* inq, uint32_t* out) {
  if (!quotes) {
    for (size_t i = 0; i < len; i += 64)
      out = emit(eq2(load64(p + i), d.delim, d.eol), base + (uint32_t)i, out);
    return out;
  }
  uint64_t in = *inq;
  for (size_t i = 0; i < len; i += 64) {
    V64 v = load64(p + i);
    uint64_t q = eq(v, d.quote);
    uint64_t st = prefix_xor(q) ^ in;
    in = (uint64_t)((int64_t)st >> 63);
    out = emit(eq2(v, d.delim, d.eol) & ~st, base + (uint32_t)i, out);
  }
  *inq = in;
  return out;
}

// ---- JSON structure ----
static void marks(const char* p, size_t blocks, uint64_t (*out)[4]) {
  for (size_t i = 0; i < blocks; i++) {
    V64 v = load64(p + 64 * i);
    out[i][0] = eq(v, '"');
    out[i][1] = eq(v, '\\');
    out[i][2] = eq2(v, '{', '[');
    out[i][3] = eq2(v, '}', ']');
  }
}

// 1 if a == b, for bytes. Written as arithmetic on purpose: for a comparison GCC emits
// `sete %cl`, which keeps the rest of the register. That made every row wait for the
// result of the previous row and cost a factor of four.
static inline uint32_t same(char a, char b) {
  return ((uint32_t)(uint8_t)(a ^ b) - 1u) >> 31;
}
// 1 if a < b, for numbers below 2^31.
static inline uint32_t below(uint32_t a, uint32_t b) { return (a - b) >> 31; }
// 1 if a field starts like 007. Its second character is a separator when it has only one.
static inline uint32_t lead_zero(const char* p) {
  return same(p[0], '0') & below((uint32_t)(uint8_t)(p[1] - '0'), 10);
}

// ---- integers ----
static const uint64_t ZEROS = 0x3030303030303030ULL;

// Up to 8 digits, already moved to the top bytes with zero bytes below them.
static inline uint32_t digits8(uint64_t t) {
  t = (t * 10 + (t >> 8)) & 0x00ff00ff00ff00ffULL;
  t = (t * 100 + (t >> 16)) & 0x0000ffff0000ffffULL;
  return (uint32_t)(t * 10000 + (t >> 32));
}
static inline bool all_digits(uint64_t t) {
  return !(((t + 0x7676767676767676ULL) | t) & 0x8080808080808080ULL);
}

static size_t ints1(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                   const Dialect& d, bool lz_ok, int32_t* out) {
  for (size_t r = 0; r < n; r++, ix += stride) {
    const char* s = buf + (uint32_t)(ix[-1] + 1);
    const char* e = buf + ix[0];
    if (cr) e -= same(e[-1], '\r');
    uint32_t len = (uint32_t)(e - s);
    if (len == 0 && d.empty_na) { out[r] = NA.i; continue; }
    uint64_t w = load8(s);
    uint32_t neg = same((char)w, '-');
    uint32_t nd = len - neg;
    if (nd - 1 < 8) {
      w = load8(s + neg);   // no branch: signs are often random
      int sh = (int)(64 - 8 * nd);
      uint64_t t = (w ^ ZEROS) << sh;
      if (all_digits(t) && ((w & 0xff) != '0' || nd == 1 || lz_ok)) {
        int32_t v = (int32_t)digits8(t);
        out[r] = (v ^ -(int32_t)neg) + (int32_t)neg;
        continue;
      }
    } else if (nd == 9 || nd == 10) {
      const char* p = s + neg;
      uint32_t hi = nd - 8;
      uint64_t a = (load8(p) ^ ZEROS) << (64 - 8 * hi), b = load8(p + hi) ^ ZEROS;
      if (all_digits(a) && all_digits(b) && *p != '0') {
        uint64_t v = (uint64_t)digits8(a) * 100000000u + digits8(b);
        if (v <= INT32_MAX) { out[r] = neg ? -(int32_t)v : (int32_t)v; continue; }
        return r;
      }
    }
    if (slow_int(s, e, d, lz_ok, out + r)) return r;
  }
  return n;
}

#if defined(RF_AVX2)
// Four rows at a time. Returns false, having written nothing, when a field is anything but
// a plain integer of at most 8 characters or a missing value.
static inline bool ints4(const char* buf, const uint32_t* ix, size_t stride, bool cr,
                         __m256i na_text, bool empty_na, bool lz_ok, int32_t* out) {
  const uint32_t *i0 = ix, *i1 = ix + stride, *i2 = i1 + stride, *i3 = i2 + stride;
  const char *b = buf - 8 - cr;
  const char *e0 = b + *i0, *e1 = b + *i1, *e2 = b + *i2, *e3 = b + *i3;
  // Each pair of neighbouring separators gives a length.
  __m256i pair = _mm256_setr_epi64x((int64_t)load8((const char*)(i0 - 1)), (int64_t)load8((const char*)(i1 - 1)),
                                    (int64_t)load8((const char*)(i2 - 1)), (int64_t)load8((const char*)(i3 - 1)));
  const __m256i one = _mm256_set1_epi64x(1), low32 = _mm256_set1_epi64x(0xffffffff);
  __m256i start = _mm256_and_si256(_mm256_add_epi64(pair, one), low32);
  __m256i len = _mm256_sub_epi64(_mm256_srli_epi64(pair, 32), start);
  if (cr) {
    if (((e0[8] ^ '\r') | (e1[8] ^ '\r') | (e2[8] ^ '\r') | (e3[8] ^ '\r')) != 0) return false;
    len = _mm256_sub_epi64(len, one);
  }
  __m256i text = _mm256_setr_epi64x((int64_t)load8(e0), (int64_t)load8(e1), (int64_t)load8(e2), (int64_t)load8(e3));
  __m256i sh = _mm256_sub_epi64(_mm256_set1_epi64x(64), _mm256_slli_epi64(len, 3));
  __m256i w = _mm256_srlv_epi64(text, sh);            // first character in the lowest byte
  const __m256i byte = _mm256_set1_epi64x(0xff), zero = _mm256_setzero_si256();
  __m256i neg = _mm256_cmpeq_epi64(_mm256_and_si256(w, byte), _mm256_set1_epi64x('-'));
  __m256i dg = _mm256_xor_si256(w, _mm256_and_si256(neg, _mm256_set1_epi64x('-' ^ '0')));
  dg = _mm256_sllv_epi64(_mm256_xor_si256(dg, _mm256_set1_epi8('0')), sh);
  __m256i isna = _mm256_cmpeq_epi64(w, na_text), empty = _mm256_cmpeq_epi64(len, zero);
  __m256i miss = _mm256_or_si256(isna, empty);
  __m256i bad = _mm256_subs_epu8(dg, _mm256_set1_epi8(9));
  __m256i nd = _mm256_add_epi64(len, neg);            // digits: one less than len when negative
  bad = _mm256_or_si256(bad, _mm256_cmpgt_epi64(one, nd));
  __m256i first = _mm256_and_si256(_mm256_srlv_epi64(w, _mm256_and_si256(neg, _mm256_set1_epi64x(8))), byte);
  __m256i lead0 = _mm256_and_si256(_mm256_cmpeq_epi64(first, _mm256_set1_epi64x('0')), _mm256_cmpgt_epi64(nd, one));
  if (!lz_ok) bad = _mm256_or_si256(bad, lead0);
  bad = _mm256_andnot_si256(miss, bad);
  bad = _mm256_or_si256(bad, _mm256_cmpgt_epi64(len, _mm256_set1_epi64x(8)));
  if (!empty_na) bad = _mm256_or_si256(bad, empty);
  if (!_mm256_testz_si256(bad, bad)) return false;
  __m256i t = _mm256_maddubs_epi16(dg, _mm256_set1_epi16(0x010a));
  t = _mm256_madd_epi16(t, _mm256_set1_epi32(0x00010064));
  t = _mm256_madd_epi16(_mm256_or_si256(t, _mm256_srli_epi64(t, 16)), _mm256_set1_epi32(0x00012710));
  t = _mm256_sub_epi32(_mm256_xor_si256(t, neg), neg);
  t = _mm256_blendv_epi8(t, _mm256_set1_epi32(NA.i), miss);
  t = _mm256_permutevar8x32_epi32(t, _mm256_setr_epi32(0, 2, 4, 6, 0, 0, 0, 0));
  _mm_storeu_si128((__m128i*)out, _mm256_castsi256_si128(t));
  return true;
}

// The first NA string as a number, for comparison with a whole field.
static inline uint64_t na_word(const NaSet& na) {
  if (!na.n || na.len[0] > 7) return ~(uint64_t)0;
  uint64_t w = 0;
  memcpy(&w, na.s[0], na.len[0]);
  return w;
}
#endif

static size_t ints(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                   const Dialect& d, bool lz_ok, int32_t* out) {
  size_t r = 0;
#if defined(RF_AVX2)
  const __m256i na_text = _mm256_set1_epi64x((int64_t)na_word(d.na));
  int misses = 0;
  while (r + 4 <= n) {
    if (ints4(buf, ix + r * stride, stride, cr, na_text, d.empty_na, lz_ok, out + r)) {
      misses = 0;
      r += 4;
      continue;
    }
    // Columns the fast code cannot handle, such as 10-digit numbers, should not pay for it.
    size_t m = ++misses < 4 ? 4 : n - r < 256 ? n - r : 256;
    size_t k = ints1(buf, ix + r * stride, stride, m, cr, d, lz_ok, out + r);
    r += k;
    if (k < m) return r;
  }
#endif
  return r + ints1(buf, ix + r * stride, stride, n - r, cr, d, lz_ok, out + r);
}

// ---- doubles ----
#if defined(RF_AVX2)
alignas(16) static const int8_t DOT[17][16] = {
#define RF_S(p, i) (int8_t)((i) > (p) ? (i) : (i) == 0 ? -128 : (i) - 1)
#define RF_R(p) {RF_S(p,0),RF_S(p,1),RF_S(p,2),RF_S(p,3),RF_S(p,4),RF_S(p,5),RF_S(p,6),RF_S(p,7),\
                 RF_S(p,8),RF_S(p,9),RF_S(p,10),RF_S(p,11),RF_S(p,12),RF_S(p,13),RF_S(p,14),RF_S(p,15)}
  RF_R(0), RF_R(1), RF_R(2), RF_R(3), RF_R(4), RF_R(5), RF_R(6), RF_R(7), RF_R(8), RF_R(9),
  RF_R(10), RF_R(11), RF_R(12), RF_R(13), RF_R(14), RF_R(15),
  {0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15}
#undef RF_R
#undef RF_S
};
// Divisors by 16 - position of the mark; plus 32 for negative numbers. Keeping the sign
// here avoids gathering four signs through memory, which stalls store forwarding.
static const double SCALE[64] = {
  1, 1, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14, 1e15,
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
  -1, -1, -1e1, -1e2, -1e3, -1e4, -1e5, -1e6, -1e7, -1e8, -1e9, -1e10, -1e11, -1e12, -1e13, -1e14, -1e15};

// The last `len` (1 to 16) bytes before e, digits with at most one decimal mark.
// *dot = position of the mark in the 16 bytes, 16 when absent.
static inline bool block16(const char* e, uint32_t len, __m128i vdec, uint64_t* m, uint32_t* dot) {
  const __m128i iota = _mm_setr_epi8(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15);
  __m128i x = _mm_loadu_si128((const __m128i*)(e - 16));
  __m128i keep = _mm_cmpgt_epi8(iota, _mm_set1_epi8((char)(15 - (int)len)));
  __m128i isdot = _mm_and_si128(_mm_cmpeq_epi8(x, vdec), keep);
  uint32_t dm = (uint32_t)_mm_movemask_epi8(isdot);
  __m128i dig = _mm_and_si128(_mm_sub_epi8(x, _mm_set1_epi8('0')), _mm_andnot_si128(isdot, keep));
  if (!_mm_testz_si128(_mm_subs_epu8(dig, _mm_set1_epi8(9)), _mm_set1_epi8(-1)) || (dm & (dm - 1)))
    return false;
  uint32_t p = (uint32_t)__builtin_ctz(dm | 0x10000);
  dig = _mm_shuffle_epi8(dig, _mm_load_si128((const __m128i*)DOT[p]));
  const __m128i m10 = _mm_set1_epi16(0x010a);          // 10, 1
  const __m128i m100 = _mm_set1_epi32(0x00010064);     // 100, 1
  const __m128i m1e4 = _mm_set1_epi32(0x00012710);     // 10000, 1
  __m128i t = _mm_maddubs_epi16(dig, m10);
  t = _mm_madd_epi16(t, m100);
  t = _mm_packus_epi32(t, t);
  t = _mm_madd_epi16(t, m1e4);
  uint64_t two = (uint64_t)_mm_cvtsi128_si64(t);
  *m = (two & 0xffffffffu) * 100000000u + (two >> 32);
  *dot = p;
  return true;
}
#endif

static size_t dbls1(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                   const Dialect& d, bool lz_ok, double* out) {
#if defined(RF_AVX2)
  const __m128i vdec = _mm_set1_epi8(d.dec);
#endif
  for (size_t r = 0; r < n; r++, ix += stride) {
    const char* s = buf + (uint32_t)(ix[-1] + 1);
    const char* e = buf + ix[0];
    if (cr) e -= same(e[-1], '\r');
    if (s == e && d.empty_na) { out[r] = NA.d; continue; }
#if defined(RF_AVX2)
    const char* p = s;
    uint64_t neg = same(*p, '-');
    p += neg;
    uint32_t len = (uint32_t)(e - p);
    uint64_t m;
    uint32_t dot;
    uint32_t lead0 = lead_zero(p);
    if (len - 1 < 16) {
      if ((!lead0 || lz_ok) && block16(e, len, vdec, &m, &dot) && len > (dot < 16) &&
          m <= MAX_EXACT) {
        out[r] = (double)(int64_t)m / SCALE[16 - dot + 32 * neg];
        continue;
      }
    } else if (len - 17 < 16 && (!lead0 || lz_ok)) {
      // Full precision output such as 0.12345678901234567: mark in the first part.
      uint64_t hi;
      uint32_t none;
      if (block16(e, 16, vdec, &m, &none) && none == 16 &&
          block16(e - 16, len - 16, vdec, &hi, &dot) && dot < 16 && hi < 1000) {
        m += hi * 10000000000000000ULL;
        out[r] = make_double(m, -(int64_t)(31 - dot), neg != 0, false, s, e, d.dec);
        continue;
      }
    }
#endif
    if (slow_dbl(s, e, d, lz_ok, out + r)) return r;
  }
  return n;
}

#if defined(RF_AVX2)
static inline __m256i two128(const void* a, const void* b) {
  return _mm256_inserti128_si256(_mm256_castsi128_si256(_mm_loadu_si128((const __m128i*)a)),
                                 _mm_loadu_si128((const __m128i*)b), 1);
}

struct Pair { __m256i digits, minus, bad; };   // pairs of 4 digits; where the sign was; errors

// Two fields of at most 16 characters, right aligned in the two halves of x.
// n has the length of each in every byte of its half.
static inline Pair pair16(__m256i x, __m256i n, __m256i vdec, bool lz_ok, uint32_t* p0, uint32_t* p1) {
  const __m256i iota = _mm256_setr_epi8(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15,
                                        0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15);
  Pair r;
  __m256i first = _mm256_sub_epi8(_mm256_set1_epi8(16), n);            // index of the first character
  __m256i front = _mm256_cmpgt_epi8(first, iota);                      // whatever precedes the field
  r.minus = _mm256_and_si256(_mm256_cmpeq_epi8(first, iota), _mm256_cmpeq_epi8(x, _mm256_set1_epi8('-')));
  __m256i junk = _mm256_or_si256(front, r.minus);
  __m256i dot = _mm256_andnot_si256(junk, _mm256_cmpeq_epi8(x, vdec));
  __m256i dg = _mm256_andnot_si256(junk, _mm256_sub_epi8(x, _mm256_set1_epi8('0')));
  uint32_t m = (uint32_t)_mm256_movemask_epi8(dot);
  *p0 = (uint32_t)__builtin_ctz(m | 0x10000);
  *p1 = (uint32_t)__builtin_ctz((m >> 16) | 0x10000);
  // Close the gap at the mark. A second mark stays behind and fails the digit test.
  __m256i d = _mm256_shuffle_epi8(dg, two128(DOT[*p0], DOT[*p1]));
  r.bad = _mm256_subs_epu8(d, _mm256_set1_epi8(9));
  if (!lz_ok) {   // a 0 right behind the junk, with another digit after it
    __m256i start = _mm256_andnot_si256(junk, _mm256_alignr_epi8(junk, _mm256_set1_epi8(-1), 15));
    __m256i zero = _mm256_cmpeq_epi8(x, _mm256_set1_epi8('0'));
    __m256i next = _mm256_srli_si256(_mm256_andnot_si256(dot, _mm256_set1_epi8(-1)), 1);
    r.bad = _mm256_or_si256(r.bad, _mm256_and_si256(_mm256_and_si256(start, zero), next));
  }
  r.digits = _mm256_madd_epi16(_mm256_maddubs_epi16(d, _mm256_set1_epi16(0x010a)), _mm256_set1_epi32(0x00010064));
  return r;
}

// Four rows at a time. Returns false when a field is longer than 16 characters, has more
// than 15 or 16 digits, or is not a plain decimal number or empty.
static inline bool dbls4(const char* buf, const uint32_t* ix, size_t stride, bool cr, __m256i vdec,
                         bool empty_na, bool lz_ok, double* out) {
  const uint32_t *i0 = ix, *i1 = ix + stride, *i2 = i1 + stride, *i3 = i2 + stride;
  const char* b = buf - 16 - cr;
  const char *e0 = b + *i0, *e1 = b + *i1, *e2 = b + *i2, *e3 = b + *i3;
  __m256i pair = _mm256_setr_epi64x((int64_t)load8((const char*)(i0 - 1)), (int64_t)load8((const char*)(i1 - 1)),
                                    (int64_t)load8((const char*)(i2 - 1)), (int64_t)load8((const char*)(i3 - 1)));
  const __m256i one = _mm256_set1_epi64x(1), low32 = _mm256_set1_epi64x(0xffffffff);
  __m256i len = _mm256_sub_epi64(_mm256_srli_epi64(pair, 32), _mm256_and_si256(_mm256_add_epi64(pair, one), low32));
  if (cr) {
    if (((e0[16] ^ '\r') | (e1[16] ^ '\r') | (e2[16] ^ '\r') | (e3[16] ^ '\r')) != 0) return false;
    len = _mm256_sub_epi64(len, one);
  }
  __m256i bad = _mm256_cmpgt_epi64(len, _mm256_set1_epi64x(16));
  // Rows 0 and 2 go together, and 1 and 3, so that unpacking restores the order.
  const __m256i spread = _mm256_setr_epi8(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                                          0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
  uint32_t p0, p1, p2, p3;
  Pair x = pair16(two128(e0, e2), _mm256_shuffle_epi8(len, spread), vdec, lz_ok, &p0, &p2);
  Pair y = pair16(two128(e1, e3), _mm256_shuffle_epi8(_mm256_srli_si256(len, 8), spread), vdec, lz_ok, &p1, &p3);
  bad = _mm256_or_si256(bad, _mm256_or_si256(x.bad, y.bad));
  __m256i t = _mm256_madd_epi16(_mm256_packus_epi32(x.digits, y.digits), _mm256_set1_epi32(0x00012710));
  __m256i m = _mm256_add_epi64(_mm256_mul_epu32(t, _mm256_set1_epi64x(100000000)), _mm256_srli_epi64(t, 32));
  bad = _mm256_or_si256(bad, _mm256_srli_epi64(m, 52));
  if (!_mm256_testz_si256(bad, bad)) return false;
  // Exact conversion of integers below 2^52, then one correctly rounded division.
  const __m256i magic = _mm256_set1_epi64x(0x4330000000000000);
  __m256d v = _mm256_sub_pd(_mm256_castsi256_pd(_mm256_or_si256(m, magic)), _mm256_castsi256_pd(magic));
  v = _mm256_div_pd(v, _mm256_setr_pd(SCALE[16 - p0], SCALE[16 - p1], SCALE[16 - p2], SCALE[16 - p3]));
  __m256i minus = _mm256_or_si256(_mm256_unpacklo_epi64(x.minus, y.minus), _mm256_unpackhi_epi64(x.minus, y.minus));
  const __m256i zero = _mm256_setzero_si256();
  __m256i sign = _mm256_andnot_si256(_mm256_cmpeq_epi64(minus, zero), _mm256_set1_epi64x(INT64_MIN));
  _mm256_storeu_pd(out, _mm256_or_pd(v, _mm256_castsi256_pd(sign)));
  int zeros = _mm256_movemask_pd(_mm256_castsi256_pd(_mm256_cmpeq_epi64(m, zero)));
  while (zeros) {   // 0, but also an empty field, "-" or "."
    int k = __builtin_ctz((unsigned)zeros);
    zeros &= zeros - 1;
    const uint32_t* i = ix + (size_t)k * stride;
    const char *s = buf + (uint32_t)(i[-1] + 1), *e = buf + *i - cr;
    if (s == e) {
      if (!empty_na) return false;
      out[k] = NA.d;
    } else if (below(9, (uint8_t)(e[-1] - '0')) && (e - s == 1 || below(9, (uint8_t)(e[-2] - '0')))) {
      return false;
    }
  }
  return true;
}
#endif

static size_t dbls(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                   const Dialect& d, bool lz_ok, double* out) {
  size_t r = 0;
#if defined(RF_AVX2)
  const __m256i vdec = _mm256_set1_epi8(d.dec);
  int misses = 0;
  while (r + 4 <= n) {
    if (dbls4(buf, ix + r * stride, stride, cr, vdec, d.empty_na, lz_ok, out + r)) {
      misses = 0;
      r += 4;
      continue;
    }
    size_t m = ++misses < 4 ? 4 : n - r < 256 ? n - r : 256;
    size_t k = dbls1(buf, ix + r * stride, stride, m, cr, d, lz_ok, out + r);
    r += k;
    if (k < m) return r;
  }
#endif
  return r + dbls1(buf, ix + r * stride, stride, n - r, cr, d, lz_ok, out + r);
}

}  // namespace RF_NS
}  // namespace rf
