// SIMD kernels. Included by kernels_base.cpp and kernels_avx2.cpp, which define
// RF_NS (namespace) and optionally RF_AVX2. Only plain static functions here: an inline
// function shared with other files could leak AVX2 code into the baseline build.
namespace rf {
namespace RF_NS {

// For the bodies of loops, so that the compiler can set up their constants in front of the loop.
#define RF_INLINE static inline __attribute__((always_inline))
// For less common variants of a loop, which would take registers from it. These must not have
// vectors as arguments: GCC on Windows does not align them.
#define RF_APART static __attribute__((noinline))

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
           blank0 = 0, blank1 = 0, indent = 0;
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
    if (!q) indent |= s0 & (eq2(v, ' ', '\t') | cr);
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
  out->indent = indent != 0;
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

// 9 to 16 digits at p. False if there is anything else.
static inline bool digits16(const char* p, uint32_t nd, uint64_t* v) {
  const uint32_t hi = nd - 8;
  const uint64_t a = (load8(p) ^ ZEROS) << (64 - 8 * hi), b = load8(p + hi) ^ ZEROS;
  if (!all_digits(a) || !all_digits(b)) return false;
  *v = (uint64_t)digits8(a) * 100000000u + digits8(b);
  return true;
}

// The loops for missing values that would pass for a number or date, such as -999: every
// field has to be compared with them first.
#define RF_CAREFUL_IF(when, slow)                                    \
  if (__builtin_expect(when, 0)) {                    \
    for (size_t r = 0; r < n; r++, ix += stride) {          \
      const char* s = buf + (uint32_t)(ix[-1] + 1);         \
      const char* e = buf + ix[0];                          \
      if (cr) e -= same(e[-1], '\r');                       \
      if (slow) return r;                                   \
    }                                                       \
    return n;                                               \
  }

#define RF_CAREFUL(slow) RF_CAREFUL_IF(d.na.value, slow)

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
      uint64_t v;
      if (s[neg] != '0' && digits16(s + neg, nd, &v)) {
        if (v <= INT32_MAX) { out[r] = neg ? -(int32_t)v : (int32_t)v; continue; }
        return r;
      }
    }
    if (slow_int(s, e, d, lz_ok, out + r)) return r;
  }
  return n;
}

// The first NA string as a number, for comparison with a whole field.
static inline uint64_t na_word(const NaSet& na) {
  if (!na.n || na.len[0] > 7) return 0x100;   // has a NUL byte in front of another one, so no field equals it
  uint64_t w = 0;
  memcpy(&w, na.s[0], na.len[0]);
  return w;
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

#endif

#if defined(RF_AVX2)
RF_INLINE __m256i two128(const void* a, const void* b) {
  return _mm256_inserti128_si256(_mm256_castsi128_si256(_mm_loadu_si128((const __m128i*)a)),
                                 _mm_loadu_si128((const __m128i*)b), 1);
}
RF_INLINE __m256i four64(const char* a, const char* b, const char* c, const char* d) {
  return _mm256_setr_epi64x((int64_t)load8(a), (int64_t)load8(b), (int64_t)load8(c), (int64_t)load8(d));
}
RF_INLINE bool none(__m256i x) { return _mm256_testz_si256(x, x); }

// The ends and lengths of four fields. With cr they should all end in \r, which is left out.
// Returns false if one of them does not.
struct Four { const char *e0, *e1, *e2, *e3; __m256i len; };
RF_INLINE bool four(const char* buf, const uint32_t* ix, size_t stride, bool cr, Four* f) {
  const uint32_t *i0 = ix, *i1 = ix + stride, *i2 = i1 + stride, *i3 = i2 + stride;
  const char* b = buf - cr;
  f->e0 = b + *i0; f->e1 = b + *i1; f->e2 = b + *i2; f->e3 = b + *i3;
  const __m256i pair = four64((const char*)(i0 - 1), (const char*)(i1 - 1), (const char*)(i2 - 1), (const char*)(i3 - 1));
  const __m256i one = _mm256_set1_epi64x(1), low32 = _mm256_set1_epi64x(0xffffffff);
  f->len = _mm256_sub_epi64(_mm256_srli_epi64(pair, 32), _mm256_and_si256(_mm256_add_epi64(pair, one), low32));
  if (cr) {
    if (((*f->e0 ^ '\r') | (*f->e1 ^ '\r') | (*f->e2 ^ '\r') | (*f->e3 ^ '\r')) != 0) return false;
    f->len = _mm256_sub_epi64(f->len, one);
  }
  return true;
}

// The first `len` bytes of w, with zeros behind them.
RF_INLINE __m256i head(__m256i w, __m256i len) {
  const __m256i k = _mm256_sub_epi64(_mm256_set1_epi64x(64), _mm256_slli_epi64(len, 3));
  return _mm256_srlv_epi64(_mm256_sllv_epi64(w, k), k);
}

// Four whole numbers of at most 16 characters. False if there is anything else but missing values.
RF_INLINE bool whole4(const char* buf, const uint32_t* ix, size_t stride, bool cr, __m256i na_text,
                          bool lz_ok, __m256i* value, __m256i* missing) {
  Four f;
  if (!four(buf, ix, stride, cr, &f)) return false;
  const __m256i iota = _mm256_setr_epi8(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15,
                                        0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15);
  const __m256i zero = _mm256_setzero_si256(), ones = _mm256_set1_epi8(-1);
  __m256i sum[2], minus[2], wrong[2];
  for (int k = 0; k < 2; k++) {   // rows 0 and 2, then 1 and 3
    const __m256i x = k ? two128(f.e1 - 16, f.e3 - 16) : two128(f.e0 - 16, f.e2 - 16);
    const __m256i n = _mm256_shuffle_epi8(k ? _mm256_srli_si256(f.len, 8) : f.len, zero);
    const __m256i first = _mm256_sub_epi8(_mm256_set1_epi8(16), n);
    const __m256i neg = _mm256_and_si256(_mm256_cmpeq_epi8(first, iota), _mm256_cmpeq_epi8(x, _mm256_set1_epi8('-')));
    const __m256i junk = _mm256_or_si256(_mm256_cmpgt_epi8(first, iota), neg);   // in front of the digits
    const __m256i dg = _mm256_andnot_si256(junk, _mm256_sub_epi8(x, _mm256_set1_epi8('0')));
    __m256i bad = _mm256_or_si256(_mm256_subs_epu8(dg, _mm256_set1_epi8(9)), _mm256_srli_si256(junk, 15));
    if (!lz_ok) {   // a first digit 0 with another one behind it
      const __m256i start = _mm256_andnot_si256(junk, _mm256_alignr_epi8(junk, ones, 15));
      bad = _mm256_or_si256(bad, _mm256_and_si256(_mm256_and_si256(start, _mm256_cmpeq_epi8(dg, zero)), _mm256_srli_si256(ones, 1)));
    }
    sum[k] = _mm256_madd_epi16(_mm256_maddubs_epi16(dg, _mm256_set1_epi16(0x010a)), _mm256_set1_epi32(0x00010064));
    minus[k] = neg;
    wrong[k] = bad;
  }
  __m256i bad = _mm256_or_si256(_mm256_unpacklo_epi64(wrong[0], wrong[1]), _mm256_unpackhi_epi64(wrong[0], wrong[1]));
  bad = _mm256_or_si256(bad, _mm256_cmpgt_epi64(f.len, _mm256_set1_epi64x(16)));
  *missing = _mm256_cmpeq_epi64(f.len, zero);
  if (__builtin_expect(!none(_mm256_andnot_si256(*missing, bad)), 0)) {
    const __m256i text = _mm256_srlv_epi64(four64(f.e0 - 8, f.e1 - 8, f.e2 - 8, f.e3 - 8),
                                           _mm256_sub_epi64(_mm256_set1_epi64x(64), _mm256_slli_epi64(f.len, 3)));
    *missing = _mm256_or_si256(*missing, _mm256_and_si256(_mm256_cmpeq_epi64(text, na_text), _mm256_cmpgt_epi64(_mm256_set1_epi64x(8), f.len)));
    if (!none(_mm256_andnot_si256(*missing, bad))) return false;
  }
  const __m256i t = _mm256_madd_epi16(_mm256_packus_epi32(sum[0], sum[1]), _mm256_set1_epi32(0x00012710));
  const __m256i v = _mm256_add_epi64(_mm256_mul_epu32(t, _mm256_set1_epi64x(100000000)), _mm256_srli_epi64(t, 32));
  __m256i neg = _mm256_or_si256(_mm256_unpacklo_epi64(minus[0], minus[1]), _mm256_unpackhi_epi64(minus[0], minus[1]));
  neg = _mm256_xor_si256(_mm256_cmpeq_epi64(neg, zero), ones);
  *value = _mm256_sub_epi64(_mm256_xor_si256(v, neg), neg);
  return true;
}

// Integers of more than 8 characters, such as unix times. Stops at the first four rows that do
// not fit and returns how many it has done.
RF_APART size_t ints_wide(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                          const Dialect& d, bool lz_ok, int32_t* out) {
  const __m256i na_text = _mm256_set1_epi64x((int64_t)na_word(d.na));
  size_t r = 0;
  for (; r + 4 <= n; r += 4) {
    __m256i v, missing;
    if (!whole4(buf, ix + r * stride, stride, cr, na_text, lz_ok, &v, &missing)) break;
    const __m256i most = _mm256_set1_epi64x(INT32_MAX), least = _mm256_set1_epi64x(-(int64_t)INT32_MAX);
    const __m256i over = _mm256_or_si256(_mm256_cmpgt_epi64(v, most), _mm256_cmpgt_epi64(least, v));
    if (!none(_mm256_andnot_si256(missing, over))) break;
    v = _mm256_blendv_epi8(v, _mm256_set1_epi32(NA.i), missing);
    v = _mm256_permutevar8x32_epi32(v, _mm256_setr_epi32(0, 2, 4, 6, 0, 0, 0, 0));
    _mm_storeu_si128((__m128i*)(out + r), _mm256_castsi256_si128(v));
  }
  return r;
}
#endif

static size_t ints(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                   const Dialect& d, bool lz_ok, int32_t* out) {
  RF_CAREFUL(slow_int(s, e, d, lz_ok, out + r))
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
    size_t k = ints_wide(buf, ix + r * stride, stride, n - r, cr, d, lz_ok, out + r);
    if (k) { misses = 0; r += k; continue; }
    // Columns the fast code cannot handle should not pay for it.
    size_t m = ++misses < 4 ? 4 : n - r < 256 ? n - r : 256;
    k = ints1(buf, ix + r * stride, stride, m, cr, d, lz_ok, out + r);
    r += k;
    if (k < m) return r;
  }
#endif
  return r + ints1(buf, ix + r * stride, stride, n - r, cr, d, lz_ok, out + r);
}

static size_t i64s(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                   const Dialect& d, bool lz_ok, int64_t* out) {
  RF_CAREFUL(slow_i64(s, e, d, lz_ok, out + r))
  size_t r = 0;
#if defined(RF_AVX2)
  const __m256i na_text = _mm256_set1_epi64x((int64_t)na_word(d.na));
  int misses = 0;
#endif
  while (r < n) {
    size_t m = n - r;
#if defined(RF_AVX2)
    if (m >= 4) {
      __m256i v, missing;
      if (whole4(buf, ix + r * stride, stride, cr, na_text, lz_ok, &v, &missing)) {
        _mm256_storeu_si256((__m256i*)(out + r), _mm256_blendv_epi8(v, _mm256_set1_epi64x(INT64_MIN), missing));
        misses = 0;
        r += 4;
        continue;
      }
      m = ++misses < 4 ? 4 : m < 256 ? m : 256;
    }
#endif
    for (; m; m--, r++) {
      const uint32_t* i = ix + r * stride;
      const char* s = buf + (uint32_t)(i[-1] + 1);
      const char* e = buf + i[0];
      if (cr) e -= same(e[-1], '\r');
      const uint32_t neg = same(*s, '-'), nd = (uint32_t)(e - s) - neg;
      uint64_t v;
      if (nd - 9 < 8 && (s[neg] != '0' || lz_ok) && digits16(s + neg, nd, &v)) out[r] = neg ? -(int64_t)v : (int64_t)v;
      else if (slow_i64(s, e, d, lz_ok, out + r)) return r;
    }
  }
  return n;
}

// ---- dates and datetimes ----
#if defined(RF_AVX2)
// Four dates YYYY-MM-DD as days since 1970 in the lower half of each number, and what is not
// right about them. mark: the 11th byte of each.
RF_INLINE __m256i days4(const char* s0, const char* s1, const char* s2, const char* s3,
                            __m256i* bad, __m256i* mark) {
  const __m256i pick = _mm256_setr_epi8(0, 1, 2, 3, 5, 6, 8, 9, 4, 7, 10, -1, -1, -1, -1, -1,
                                        0, 1, 2, 3, 5, 6, 8, 9, 4, 7, 10, -1, -1, -1, -1, -1);
  const __m256i a = _mm256_shuffle_epi8(two128(s0, s2), pick), b = _mm256_shuffle_epi8(two128(s1, s3), pick);
  const __m256i digits = _mm256_xor_si256(_mm256_unpacklo_epi64(a, b), _mm256_set1_epi8('0'));
  const __m256i rest = _mm256_unpackhi_epi64(a, b), zero = _mm256_setzero_si256();
  __m256i wrong = _mm256_or_si256(_mm256_subs_epu8(digits, _mm256_set1_epi8(9)),
                                  _mm256_and_si256(_mm256_xor_si256(rest, _mm256_set1_epi8('-')), _mm256_set1_epi64x(0xffff)));
  *mark = _mm256_srli_epi64(rest, 16);
  // 16 bits each: century, year in it, month, day.
  const __m256i v = _mm256_maddubs_epi16(digits, _mm256_set1_epi16(0x010a));
  const __m256i in_y = _mm256_set1_epi64x(0xffff0000), in_m = _mm256_set1_epi64x(0xffff00000000);
  const __m256i y = _mm256_blendv_epi8(v, _mm256_slli_epi64(v, 16), _mm256_cmpeq_epi16(v, zero));   // 1900: look at 19
  const __m256i leap = _mm256_slli_epi64(_mm256_and_si256(_mm256_cmpeq_epi16(_mm256_and_si256(y, _mm256_set1_epi16(3)), zero), in_y), 16);
  // Tables by month. Adding 0x70 sets the top bit from 16 on, which gives 0 like 13 to 15.
  const __m256i m = _mm256_or_si256(_mm256_adds_epu8(_mm256_and_si256(v, in_m), _mm256_set1_epi8(0x70)), _mm256_set1_epi64x((int64_t)0xffffff00ffffffff));
  const __m256i length = _mm256_setr_epi8(0, 31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31, 0, 0, 0,
                                          0, 31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31, 0, 0, 0);
  const __m256i before = _mm256_setr_epi8(0, 1, 2, 0, 1, 1, 2, 2, 3, 4, 4, 5, 5, 0, 0, 0,   // days before it, + 31 - 30 * month
                                          0, 1, 2, 0, 1, 1, 2, 2, 3, 4, 4, 5, 5, 0, 0, 0);
  const __m256i feb = _mm256_and_si256(leap, _mm256_cmpeq_epi16(v, _mm256_set1_epi16(2)));    // -1 where February has 29 days
  const __m256i last = _mm256_sub_epi16(_mm256_shuffle_epi8(length, m), feb);
  const __m256i day = _mm256_srli_epi64(v, 16);
  wrong = _mm256_or_si256(wrong, _mm256_and_si256(in_m, _mm256_or_si256(_mm256_cmpgt_epi16(day, last), _mm256_cmpeq_epi16(day, zero))));
  *bad = wrong;
  const __m256i early = _mm256_and_si256(leap, _mm256_cmpgt_epi16(_mm256_set1_epi16(3), v));  // -1 before the leap day
  __m256i sum = _mm256_madd_epi16(v, _mm256_set1_epi64x(0x0001001e016d0000));                 // 365 years; 30 months + days
  sum = _mm256_add_epi32(sum, _mm256_mul_epu32(_mm256_and_si256(v, _mm256_set1_epi64x(0xffff)), _mm256_set1_epi64x(36524)));
  sum = _mm256_add_epi32(sum, _mm256_madd_epi16(_mm256_srli_epi16(v, 2), _mm256_set1_epi64x(0x00010001)));
  sum = _mm256_add_epi32(sum, _mm256_shuffle_epi8(before, m));
  sum = _mm256_sub_epi32(sum, _mm256_srli_epi64(early, 47));                                 // 1 where so
  return _mm256_add_epi32(_mm256_add_epi32(sum, _mm256_srli_epi64(sum, 32)), _mm256_set1_epi64x(0xffffffff & (-719528 - 31)));
}

// Clock times HH:MM:SS in the lowest 8 bytes, as seconds.
RF_INLINE __m256i clock4(__m256i text, __m256i* bad) {
  const __m256i x = _mm256_xor_si256(text, _mm256_set1_epi64x((int64_t)load8("00:00:00")));
  // Hours, tens of minutes, minutes, seconds.
  const __m256i v = _mm256_maddubs_epi16(x, _mm256_set1_epi64x(0x010a00010a00010a));
  *bad = _mm256_or_si256(_mm256_subs_epu8(x, _mm256_set1_epi64x(0x0909000909000909)),
                         _mm256_cmpgt_epi16(v, _mm256_set1_epi64x(0x003c000900320017)));
  const __m256i t = _mm256_madd_epi16(v, _mm256_set1_epi64x(0x0001003c003c0e10));
  return _mm256_add_epi64(_mm256_and_si256(t, _mm256_set1_epi64x(0xffffffff)), _mm256_srli_epi64(t, 32));
}

// Four offsets +HH:MM as the seconds to add to get UTC.
RF_INLINE __m256i offset4(__m256i text, __m256i* bad) {
  const __m256i sign = _mm256_and_si256(text, _mm256_set1_epi64x(0xff));
  const __m256i plus = _mm256_cmpeq_epi64(sign, _mm256_set1_epi64x('+')), minus = _mm256_cmpeq_epi64(sign, _mm256_set1_epi64x('-'));
  const __m256i x = _mm256_andnot_si256(_mm256_set1_epi64x(0xff), _mm256_xor_si256(text, _mm256_set1_epi64x(0x30303a303000)));
  const __m256i v = _mm256_maddubs_epi16(x, _mm256_set1_epi64x(0x010a00010a00));              // tens of hours, hours, minutes
  const __m256i t = _mm256_madd_epi16(v, _mm256_set1_epi64x(0x003c0e100e10));
  const __m256i hours = _mm256_and_si256(t, _mm256_set1_epi64x(0xffffffff));
  const __m256i wrong = _mm256_or_si256(_mm256_subs_epu8(x, _mm256_set1_epi64x((int64_t)0xffff0909000909ff)),
                                        _mm256_cmpgt_epi32(t, _mm256_set1_epi64x((int64_t)59 * 60 << 32 | 15 * 3600)));
  *bad = _mm256_or_si256(wrong, _mm256_xor_si256(_mm256_or_si256(plus, minus), _mm256_set1_epi8(-1)));
  return _mm256_sub_epi64(_mm256_xor_si256(_mm256_add_epi64(hours, _mm256_srli_epi64(t, 32)), plus), plus);
}

// Four rows of dates YYYY-MM-DD, or of datetimes with at most 8 characters behind the seconds.
// The fields may all be in quotes. False if anything else is there but missing values.
RF_INLINE bool times4(const char* buf, const uint32_t* ix, size_t stride, bool cr, char quote,
                          __m256i na_text, bool clock, double* out) {
  Four f;
  if (!four(buf, ix, stride, cr, &f)) return false;
  const uint32_t *i0 = ix, *i1 = ix + stride, *i2 = i1 + stride, *i3 = i2 + stride;
  const bool q = quote && buf[(uint32_t)(i0[-1] + 1)] == quote;
  const char *s0 = buf + (uint32_t)(i0[-1] + 1) + q, *s1 = buf + (uint32_t)(i1[-1] + 1) + q,
             *s2 = buf + (uint32_t)(i2[-1] + 1) + q, *s3 = buf + (uint32_t)(i3[-1] + 1) + q;
  if (q) {
    if (((s0[-1] ^ quote) | (s1[-1] ^ quote) | (s2[-1] ^ quote) | (s3[-1] ^ quote) |
         (f.e0[-1] ^ quote) | (f.e1[-1] ^ quote) | (f.e2[-1] ^ quote) | (f.e3[-1] ^ quote)) != 0) return false;
    f.len = _mm256_sub_epi64(f.len, _mm256_set1_epi64x(2));
  }
  const __m256i zero = _mm256_setzero_si256();
  __m256i bad, mark, missing = _mm256_cmpeq_epi64(f.len, zero);
  const __m256i days = days4(s0, s1, s2, s3, &bad, &mark);
  __m256d value;
  if (!clock) {
    bad = _mm256_or_si256(bad, _mm256_xor_si256(f.len, _mm256_set1_epi64x(10)));
    value = _mm256_cvtepi32_pd(_mm256_castsi256_si128(_mm256_permutevar8x32_epi32(days, _mm256_setr_epi32(0, 2, 4, 6, 0, 0, 0, 0))));
  } else {
    bad = _mm256_or_si256(bad, _mm256_andnot_si256(_mm256_cmpeq_epi64(mark, _mm256_set1_epi64x('T')), _mm256_xor_si256(mark, _mm256_set1_epi64x(' '))));
    // HH:MM alone gets :00 behind it.
    const __m256i brief = _mm256_cmpeq_epi64(f.len, _mm256_set1_epi64x(16));
    const __m256i text = _mm256_blendv_epi8(four64(s0 + 11, s1 + 11, s2 + 11, s3 + 11), _mm256_set1_epi64x(0x30303a0000000000),
                                            _mm256_slli_epi64(brief, 40));
    __m256i wrong, sec = clock4(text, &wrong);
    bad = _mm256_or_si256(bad, wrong);
    sec = _mm256_add_epi64(sec, _mm256_mul_epi32(days, _mm256_set1_epi64x(86400)));
    __m256d frac = _mm256_setzero_pd();
    __m256i more = _mm256_sub_epi64(f.len, _mm256_set1_epi64x(19));     // characters behind the seconds
    more = _mm256_andnot_si256(_mm256_or_si256(missing, brief), more);
    if (!none(more)) {
      bad = _mm256_or_si256(bad, _mm256_or_si256(_mm256_cmpgt_epi64(zero, more), _mm256_cmpgt_epi64(more, _mm256_set1_epi64x(8))));
      const __m256i raw = four64(s0 + 19, s1 + 19, s2 + 19, s3 + 19);
      if (none(_mm256_andnot_si256(missing, _mm256_xor_si256(more, _mm256_set1_epi64x(6)))) && (s0[19] == '+' || s0[19] == '-')) {
        const __m256i off = offset4(raw, &wrong);
        bad = _mm256_or_si256(bad, wrong);
        sec = _mm256_add_epi64(sec, off);
      } else {
        // .fff and Z, both optional. Blank whatever is behind the field, and the Z.
        const __m256i k = _mm256_sub_epi64(_mm256_set1_epi64x(64), _mm256_slli_epi64(more, 3));
        __m256i t = _mm256_sllv_epi64(raw, k);
        const __m256i z = _mm256_and_si256(_mm256_cmpeq_epi8(t, _mm256_set1_epi8('Z')), _mm256_set1_epi64x((int64_t)0xff00000000000000));
        t = _mm256_srlv_epi64(_mm256_andnot_si256(z, t), k);
        const __m256i point = _mm256_and_si256(t, _mm256_set1_epi64x(0xff)), digits = _mm256_srli_epi64(t, 8);
        const __m256i is_mark = _mm256_or_si256(_mm256_cmpeq_epi64(point, _mm256_set1_epi64x('.')), _mm256_cmpeq_epi64(point, _mm256_set1_epi64x(',')));
        const __m256i blank = _mm256_cmpeq_epi8(digits, zero);
        const __m256i x = _mm256_andnot_si256(blank, _mm256_xor_si256(digits, _mm256_set1_epi8('0')));
        wrong = _mm256_or_si256(_mm256_subs_epu8(x, _mm256_set1_epi8(9)), _mm256_cmpeq_epi64(digits, zero));
        wrong = _mm256_or_si256(wrong, _mm256_xor_si256(is_mark, _mm256_set1_epi8(-1)));
        bad = _mm256_or_si256(bad, _mm256_andnot_si256(_mm256_cmpeq_epi64(t, zero), wrong));
        // The digits stand to the left, so this is the fraction times 10^8 for any number of them.
        __m256i v = _mm256_madd_epi16(_mm256_maddubs_epi16(x, _mm256_set1_epi16(0x010a)), _mm256_set1_epi32(0x00010064));
        v = _mm256_madd_epi16(_mm256_or_si256(v, _mm256_srli_epi64(v, 16)), _mm256_set1_epi64x(0x00012710));
        frac = _mm256_div_pd(_mm256_cvtepi32_pd(_mm256_castsi256_si128(_mm256_permutevar8x32_epi32(v, _mm256_setr_epi32(0, 2, 4, 6, 0, 0, 0, 0)))),
                             _mm256_set1_pd(1e8));
      }
    }
    const __m256d magic = _mm256_set1_pd(6755399441055744.0);   // 1.5 * 2^52: exact for whole numbers
    value = _mm256_sub_pd(_mm256_castsi256_pd(_mm256_add_epi64(sec, _mm256_castpd_si256(magic))), magic);
    value = _mm256_add_pd(value, frac);
  }
  if (__builtin_expect(!none(_mm256_andnot_si256(missing, bad)), 0)) {
    if (q) return false;
    const __m256i text = _mm256_andnot_si256(_mm256_cmpgt_epi64(f.len, _mm256_set1_epi64x(7)), head(four64(s0, s1, s2, s3), f.len));
    missing = _mm256_or_si256(missing, _mm256_cmpeq_epi64(text, na_text));
    if (!none(_mm256_andnot_si256(missing, bad))) return false;
  }
  _mm256_storeu_pd(out, _mm256_blendv_pd(value, _mm256_set1_pd(NA.d), _mm256_castsi256_pd(missing)));
  return true;
}
#endif

RF_INLINE size_t times_loop(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                            const Dialect& d, const bool clock, double* out) {
  size_t r = 0;
#if defined(RF_AVX2)
  const __m256i na_text = _mm256_set1_epi64x((int64_t)na_word(d.na));
  int misses = 0;
#endif
  while (r < n) {
    size_t m = n - r;
#if defined(RF_AVX2)
    if (m >= 4) {
      if (times4(buf, ix + r * stride, stride, cr, d.quote, na_text, clock, out + r)) { misses = 0; r += 4; continue; }
      m = ++misses < 4 ? 4 : m < 256 ? m : 256;
    }
#endif
    for (; m; m--, r++) {
      const uint32_t* i = ix + r * stride;
      const char* s = buf + (uint32_t)(i[-1] + 1);
      const char* e = buf + i[0];
      if (cr) e -= same(e[-1], '\r');
      if (!(clock ? parse_dttm : parse_date)(s, e, out + r) && slow_time(s, e, d, clock, out + r)) return r;
    }
  }
  return n;
}

static size_t times(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                    const Dialect& d, bool clock, double* out) {
  RF_CAREFUL(slow_time(s, e, d, clock, out + r))
  return clock ? times_loop(buf, ix, stride, n, cr, d, true, out) : times_loop(buf, ix, stride, n, cr, d, false, out);
}

// ---- logicals ----
// With no_values only missing ones will do.
static size_t bools(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                    const Dialect& d, bool no_values, int32_t* out) {
  RF_CAREFUL_IF(d.na.logical, slow_bool(s, e, d, no_values, out + r))
  static const char* const words[6] = {"TRUE\0\0\0", "true\0\0\0", "True\0\0\0", "FALSE\0\0", "false\0\0", "False\0\0"};
  const uint64_t na_text = na_word(d.na);
  size_t r = 0;
#if defined(RF_AVX2)
  const __m256i na4 = _mm256_set1_epi64x((int64_t)na_text), zero = _mm256_setzero_si256();
  __m256i word[6];
  for (int k = 0; k < 6; k++) word[k] = _mm256_set1_epi64x((int64_t)load8(words[k]));
  int misses = 0;
#endif
  while (r < n) {
    size_t m = n - r;
#if defined(RF_AVX2)
    if (m >= 4) {
      Four f;
      const uint32_t *i0 = ix + r * stride, *i1 = i0 + stride, *i2 = i1 + stride, *i3 = i2 + stride;
      if (four(buf, i0, stride, cr, &f)) {
        const __m256i w = head(four64(buf + (uint32_t)(i0[-1] + 1), buf + (uint32_t)(i1[-1] + 1),
                                      buf + (uint32_t)(i2[-1] + 1), buf + (uint32_t)(i3[-1] + 1)), f.len);
        __m256i yes = _mm256_or_si256(_mm256_cmpeq_epi64(w, word[0]), _mm256_or_si256(_mm256_cmpeq_epi64(w, word[1]), _mm256_cmpeq_epi64(w, word[2])));
        __m256i no = _mm256_or_si256(_mm256_cmpeq_epi64(w, word[3]), _mm256_or_si256(_mm256_cmpeq_epi64(w, word[4]), _mm256_cmpeq_epi64(w, word[5])));
        __m256i missing = _mm256_cmpeq_epi64(w, na4);
        if (d.empty_na) missing = _mm256_or_si256(missing, _mm256_cmpeq_epi64(f.len, zero));
        const __m256i value = no_values ? zero : _mm256_or_si256(yes, no);
        if (_mm256_testc_si256(_mm256_or_si256(missing, value), _mm256_set1_epi8(-1))) {
          __m256i v = _mm256_blendv_epi8(_mm256_srli_epi64(yes, 63), _mm256_set1_epi32(NA.i), missing);
          v = _mm256_permutevar8x32_epi32(v, _mm256_setr_epi32(0, 2, 4, 6, 0, 0, 0, 0));
          _mm_storeu_si128((__m128i*)(out + r), _mm256_castsi256_si128(v));
          misses = 0;
          r += 4;
          continue;
        }
      }
      m = ++misses < 4 ? 4 : m < 256 ? m : 256;
    }
#endif
    for (; m; m--, r++) {
      const uint32_t* i = ix + r * stride;
      const char* s = buf + (uint32_t)(i[-1] + 1);
      const char* e = buf + i[0];
      if (cr) e -= same(e[-1], '\r');
      const uint32_t len = (uint32_t)(e - s);
      if (len < 8) {   // no branch on the value, which is often random
        const uint64_t w = load8(s) & (((uint64_t)1 << (8 * len)) - 1);
        const int yes = (w == load8(words[0])) | (w == load8(words[1])) | (w == load8(words[2]));
        const int no = (w == load8(words[3])) | (w == load8(words[4])) | (w == load8(words[5]));
        const int missing = (w == na_text) | ((len == 0) & d.empty_na);
        if (missing | ((yes | no) & !no_values)) { out[r] = missing ? NA.i : yes; continue; }
      }
      if (slow_bool(s, e, d, no_values, out + r)) return r;
    }
  }
  return n;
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

#if !defined(RF_AVX2)
// Reads up to 16 digits at p. Returns how many there are.
static inline uint32_t digit_run(const char* p, uint64_t* v) {
  uint32_t n[2] = {0, 0};
  uint64_t part[2] = {0, 0};
  for (int k = 0; k < 2; k++) {
    const uint64_t x = load8(p + 8 * k) ^ ZEROS;
    const uint64_t stop = (((x & 0x7f7f7f7f7f7f7f7fULL) + 0x7676767676767676ULL) | x) & 0x8080808080808080ULL;
    n[k] = stop ? (uint32_t)__builtin_ctzll(stop) >> 3 : 8;
    if (n[k]) part[k] = digits8(x << (64 - 8 * n[k]));
    if (stop) break;
  }
  *v = part[0] * (uint64_t)POW10[n[1]] + part[1];
  return n[0] + n[1];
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
#else
    const uint32_t neg = same(*s, '-');
    const char* p = s + neg;
    uint64_t whole, part = 0;
    const uint32_t before = digit_run(p, &whole);
    uint32_t after = 0;
    p += before;
    if (p < e && *p == d.dec) { after = digit_run(p + 1, &part); p += 1 + after; }
    if (p == e && before + after - 1 < 18 && (!lead_zero(s + neg) || lz_ok)) {
      const uint64_t m = whole * (uint64_t)POW10[after] + part;
      if (m <= MAX_EXACT) {
        const double v = (double)(int64_t)m / POW10[after];
        out[r] = neg ? -v : v;
        continue;
      }
    }
#endif
    if (slow_dbl(s, e, d, lz_ok, out + r)) return r;
  }
  return n;
}

#if defined(RF_AVX2)
struct Pair { __m256i digits, minus, bad; };   // pairs of 4 digits; where the sign was; errors

// Two fields right aligned in the two halves of x: 16 characters, of which one more may be in front.
// n has the length of each in every byte of its half.
RF_INLINE Pair pair16(__m256i x, __m256i n, __m256i vdec, bool lz_ok, const bool longer, uint32_t* p0, uint32_t* p1) {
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
    const __m256i edge = longer ? _mm256_cmpgt_epi8(first, _mm256_set1_epi8(-1)) : _mm256_set1_epi8(-1);
    __m256i start = _mm256_andnot_si256(junk, _mm256_alignr_epi8(junk, edge, 15));
    __m256i zero = _mm256_cmpeq_epi8(x, _mm256_set1_epi8('0'));
    __m256i next = _mm256_srli_si256(_mm256_andnot_si256(dot, _mm256_set1_epi8(-1)), 1);
    r.bad = _mm256_or_si256(r.bad, _mm256_and_si256(_mm256_and_si256(start, zero), next));
  }
  r.digits = _mm256_madd_epi16(_mm256_maddubs_epi16(d, _mm256_set1_epi16(0x010a)), _mm256_set1_epi32(0x00010064));
  return r;
}

// Four rows at a time. Returns false when a field is longer than 16 characters, has more
// than 15 or 16 digits, or is not a plain decimal number or empty. With `longer`, fields may
// have 17 characters, like 1706704200.123456, if the first one is a digit.
RF_INLINE bool dbls4(const char* buf, const uint32_t* ix, size_t stride, bool cr, __m256i vdec,
                         bool empty_na, bool lz_ok, const bool longer, double* out) {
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
  __m256i bad = _mm256_cmpgt_epi64(len, _mm256_set1_epi64x(16 + longer));
  // Rows 0 and 2 go together, and 1 and 3, so that unpacking restores the order.
  const __m256i spread = _mm256_setr_epi8(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                                          0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
  uint32_t p0, p1, p2, p3;
  Pair x = pair16(two128(e0, e2), _mm256_shuffle_epi8(len, spread), vdec, lz_ok, longer, &p0, &p2);
  Pair y = pair16(two128(e1, e3), _mm256_shuffle_epi8(_mm256_srli_si256(len, 8), spread), vdec, lz_ok, longer, &p1, &p3);
  bad = _mm256_or_si256(bad, _mm256_or_si256(x.bad, y.bad));
  __m256i t = _mm256_madd_epi16(_mm256_packus_epi32(x.digits, y.digits), _mm256_set1_epi32(0x00012710));
  __m256i m = _mm256_add_epi64(_mm256_mul_epu32(t, _mm256_set1_epi64x(100000000)), _mm256_srli_epi64(t, 32));
  if (longer) {   // the digit in front counts 10^15, provided that the mark is among the others
    const __m256i has = _mm256_cmpeq_epi64(len, _mm256_set1_epi64x(17));
    const __m256i lead = _mm256_and_si256(has, _mm256_setr_epi64x((uint8_t)(e0[-1] - '0'), (uint8_t)(e1[-1] - '0'),
                                                                  (uint8_t)(e2[-1] - '0'), (uint8_t)(e3[-1] - '0')));
    const __m256i at = _mm256_setr_epi64x(p0, p1, p2, p3), zero = _mm256_setzero_si256();
    __m256i no = _mm256_or_si256(_mm256_cmpgt_epi64(lead, _mm256_set1_epi64x(9)), _mm256_cmpeq_epi64(at, _mm256_set1_epi64x(16)));
    if (!lz_ok) no = _mm256_or_si256(no, _mm256_andnot_si256(_mm256_cmpeq_epi64(at, zero), _mm256_cmpeq_epi64(lead, zero)));
    bad = _mm256_or_si256(bad, _mm256_and_si256(no, has));
    const __m256i high = _mm256_mul_epu32(lead, _mm256_set1_epi64x(10000000));
    m = _mm256_add_epi64(m, _mm256_mul_epu32(high, _mm256_set1_epi64x(100000000)));
  }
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

#if defined(RF_AVX2)
RF_APART size_t dbls_longer(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                            const Dialect& d, bool lz_ok, double* out) {
  const __m256i vdec = _mm256_set1_epi8(d.dec);
  size_t r = 0;
  while (r + 4 <= n && dbls4(buf, ix + r * stride, stride, cr, vdec, d.empty_na, lz_ok, true, out + r)) r += 4;
  return r;
}
#endif

static size_t dbls(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                   const Dialect& d, bool lz_ok, double* out) {
  RF_CAREFUL(slow_dbl(s, e, d, lz_ok, out + r))
  size_t r = 0;
#if defined(RF_AVX2)
  const __m256i vdec = _mm256_set1_epi8(d.dec);
  int misses = 0;
  while (r + 4 <= n) {
    if (dbls4(buf, ix + r * stride, stride, cr, vdec, d.empty_na, lz_ok, false, out + r)) {
      misses = 0;
      r += 4;
      continue;
    }
    size_t k = dbls_longer(buf, ix + r * stride, stride, n - r, cr, d, lz_ok, out + r);
    if (k) { misses = 0; r += k; continue; }
    size_t m = ++misses < 4 ? 4 : n - r < 256 ? n - r : 256;
    k = dbls1(buf, ix + r * stride, stride, m, cr, d, lz_ok, out + r);
    r += k;
    if (k < m) return r;
  }
#endif
  return r + dbls1(buf, ix + r * stride, stride, n - r, cr, d, lz_ok, out + r);
}

}  // namespace RF_NS
}  // namespace rf
