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
static inline uint64_t eq3(const V64& v, char c, char d, char e) {
  __m256i x = _mm256_set1_epi8(c), y = _mm256_set1_epi8(d), z = _mm256_set1_epi8(e);
  auto any = [&](__m256i a) {
    return (uint32_t)_mm256_movemask_epi8(_mm256_or_si256(_mm256_or_si256(_mm256_cmpeq_epi8(a, x),
                                          _mm256_cmpeq_epi8(a, y)), _mm256_cmpeq_epi8(a, z)));
  };
  return any(v.a) | ((uint64_t)any(v.b) << 32);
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
static inline uint64_t eq3(const V64& v, char c, char d, char e) { return eq(v, c) | eq(v, d) | eq(v, e); }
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
static inline uint64_t eq3(const V64& v, char c, char d, char e) { return eq(v, c) | eq(v, d) | eq(v, e); }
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
static inline uint64_t eq3(const V64& v, char c, char d, char e) { return eq(v, c) | eq(v, d) | eq(v, e); }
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
  // Up to the first quote, \r or NUL only newlines matter. If we start inside quotes, no row
  // starts here at all.
  size_t i0 = 0;
  const char cr0 = d.eol == '\n' ? '\r' : 0;
  const size_t plain = p[-1] == '\r' ? 0 : len;   // else \r\n may start before p
  for (; i0 + 512 <= plain; i0 += 512) {
    uint64_t c = nl0, n = 0, blank = 0, other = 0;
    for (size_t k = i0; k < i0 + 512; k += 64) {
      V64 v = load64(p + k);
      const uint64_t nl = eq(v, d.eol), s = (nl << 1) | c;
      c = nl >> 63;
      other |= eq3(v, 0, q, cr0);
      if (!q) other |= s & eq2(v, ' ', '\t');   // for `indent`
      blank |= s & nl;
      n += (uint64_t)__builtin_popcountll(skip_blank ? s & ~nl : s);
    }
    if (other) break;
    rows0 += n;
    blank0 |= blank;
    nl0 = c;
  }
  const char before0 = p[(ptrdiff_t)i0 - 1];
  uint64_t cr_c = !i0 && before0 == '\r';       // carry: previous byte was \r, which the loop above never passes as such
  uint64_t sep_c = nl0 | (before0 == d.delim) | (q && before0 == q);
  uint64_t cl0 = 0, cl1 = 0;                    // carry: previous byte closed a quoted field
  for (size_t i = i0; i < len; i += 64) {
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
  if (cr_c && p[len] == d.eol) crlf = 1;        // also the end that Buf::pad() adds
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

// ---- quotes in odd places ----
// Which of the 64 bytes at p are inside quotes, by the rules of step() in delim.cpp. The common
// case, in which every quote either opens a field, closes one or is doubled, takes no loop.
// q and sep tell where the quotes and the separators are.
RF_INLINE uint64_t inside(const char* p, const V64& v, uint64_t q, uint64_t sep, const Dialect& d, uint8_t* st) {
  const uint8_t s = *st;
  if (!q && s >= 2) return ~(uint64_t)0;
  const bool trim = d.trim && d.delim != ' ';
  // A field can start behind a separator, and behind blanks that follow one.
  const uint64_t blank = trim ? eq(v, ' ') : 0;
  const uint64_t first = (sep << 1) | (s == 0), skip = blank + (first & blank);
  const uint8_t last = (sep >> 63) || skip < blank ? 0 : 1;   // state behind the block, if outside quotes
  if (!q) { *st = last; return 0; }
  const uint64_t start = first | (skip & ~blank);
  auto ends = [&](char c) { return c == d.delim || c == d.eol || c == '\r'; };
  const uint64_t m = prefix_xor(q) ^ (s == 2 ? ~(uint64_t)0 : 0), up = q & m, dn = q & ~m;
  uint64_t odd = (up & ~(start | (dn << 1) | (s == 3))) | ((dn << 1) & ~(sep | q | eq(v, '\r')));
  if (dn >> 63) odd |= !(ends(p[64]) || p[64] == d.quote);
  if (!odd) {
    *st = m >> 63 ? 2 : dn >> 63 && p[64] == d.quote ? 3 : last;
    return m;
  }
  bool in = s >= 2, half = false;
  uint64_t turn = 0;           // the quotes that open or close a field
  if (s == 3) q &= q - 1;
  while (q) {
    const int b = __builtin_ctzll(q);
    q &= q - 1;
    if (in) {
      const char* c = p + b + 1;
      if (*c == d.quote) { if (b == 63) half = true; else q &= q - 1; continue; }
      if (trim) for (int k = 1; *c == ' ' && k < 32; k++) c++;
      if (!ends(*c)) continue;
    } else if (!((start >> b) & 1)) continue;
    turn |= (uint64_t)1 << b;
    in = !in;
  }
  *st = in ? (half ? 3 : 2) : last;
  return prefix_xor(turn) ^ (s >= 2 ? ~(uint64_t)0 : 0);
}

static uint32_t* index_odd(const char* p, size_t len, uint32_t base, const Dialect& d, uint8_t* st,
                           uint32_t* out) {
  for (size_t i = 0; i < len; i += 64) {
    V64 v = load64(p + i);
    const uint64_t sep = eq2(v, d.delim, d.eol);
    out = emit(sep & ~inside(p + i, v, eq(v, d.quote), sep, d, st), base + (uint32_t)i, out);
  }
  return out;
}

static void tally(const char* p, size_t len, const Dialect& d, bool skip_blank, uint8_t* st, Tally* t) {
  uint64_t fresh = *st == 0 && p[-1] == d.eol, rows = 0, blanks = 0, n = 0, most = 0;
  bool any = false;
  for (size_t i = 0; i < len; i += 64) {
    V64 v = load64(p + i);
    const uint64_t valid = len - i >= 64 ? ~(uint64_t)0 : (((uint64_t)1 << (len - i)) - 1);
    const uint64_t eol = eq(v, d.eol), cr = d.eol == '\n' ? eq(v, '\r') : 0;
    const uint64_t delim = eq(v, d.delim), q = d.quote ? eq(v, d.quote) & valid : 0;
    const uint64_t out = ~inside(p + i, v, q, eol | delim, d, st), nl = eol & out;
    const uint64_t s = ((nl << 1) | fresh) & valid;
    fresh = nl >> 63;
    // A line is blank if its first byte is \n, or \r with \n behind it.
    uint64_t blank = s & eol, c = s & cr;
    for (; c; c &= c - 1) if (p[i + (size_t)__builtin_ctzll(c) + 1] == '\n') blank |= c & (0 - c);
    blanks |= blank;
    rows += (uint64_t)__builtin_popcountll(skip_blank ? s & ~blank : s);
    uint64_t in_row = delim & out & valid;
    for (uint64_t m = nl & valid; m; m &= m - 1) {
      const uint64_t before = in_row & (m ^ (m - 1));
      n += (uint64_t)__builtin_popcountll(before);
      in_row ^= before;
      if (any) most = n > most ? n : most; else t->head = n;
      any = true;
      n = 0;
    }
    n += (uint64_t)__builtin_popcountll(in_row);
  }
  t->eol = any;
  t->most = most;
  t->tail = any ? n : 0;
  if (!any) t->head = n;
  t->rows = rows;
  t->blank = blanks != 0;
}

static uint32_t unescape(char* to, const char* p, uint32_t len, char quote) {
  const char* const e = p + len;
  char* t = to;
  while (p < e) {
    uint64_t q = eq(load64(p), quote);
    uint32_t n = 64, from = 0;
    if (e - p < 64) { n = (uint32_t)(e - p); q &= ~(uint64_t)0 >> (64 - n); }
    // All quotes of the block from one mask. Looking for each anew would make every one wait for the last.
    while (q) {
      const uint32_t k = (uint32_t)__builtin_ctzll(q) + 1;   // up to a quote, and with it
      memcpy(t, p + from, 16);
      if (k - from > 16) memcpy(t + 16, p + from + 16, 48);
      t += k - from;
      q &= q - 1;
      const uint64_t twice = k < 64 ? (q >> k) & 1 : e - p > 64 && p[64] == quote;
      q &= ~(twice << (k & 63));
      from = k + (uint32_t)twice;
    }
    if (from < n) { memcpy(t, p + from, 64); t += n - from; from = n; }
    p += from;
  }
  return (uint32_t)(t - to);
}

// ---- JSON structure ----
// The commas and brackets. A bit more turns [ into { and ] into }.
static inline uint64_t structure(const V64& v) {
#if defined(RF_AVX2)
  const __m256i comma = _mm256_set1_epi8(','), open = _mm256_set1_epi8('{'), close = _mm256_set1_epi8('}'), bit = _mm256_set1_epi8(0x20);
  const __m256i a = _mm256_or_si256(v.a, bit), b = _mm256_or_si256(v.b, bit);
  const __m256i x = _mm256_or_si256(_mm256_cmpeq_epi8(v.a, comma), _mm256_or_si256(_mm256_cmpeq_epi8(a, open), _mm256_cmpeq_epi8(a, close)));
  const __m256i y = _mm256_or_si256(_mm256_cmpeq_epi8(v.b, comma), _mm256_or_si256(_mm256_cmpeq_epi8(b, open), _mm256_cmpeq_epi8(b, close)));
  return (uint32_t)_mm256_movemask_epi8(x) | ((uint64_t)(uint32_t)_mm256_movemask_epi8(y) << 32);
#elif defined(__SSE2__)
  const __m128i comma = _mm_set1_epi8(','), open = _mm_set1_epi8('{'), close = _mm_set1_epi8('}'), bit = _mm_set1_epi8(0x20);
  uint64_t m = 0;
  for (int i = 0; i < 4; i++) {
    const __m128i a = _mm_or_si128(v.v[i], bit);
    const __m128i x = _mm_or_si128(_mm_cmpeq_epi8(v.v[i], comma), _mm_or_si128(_mm_cmpeq_epi8(a, open), _mm_cmpeq_epi8(a, close)));
    m |= (uint64_t)(uint32_t)_mm_movemask_epi8(x) << (16 * i);
  }
  return m;
#elif defined(__ARM_NEON) && defined(__aarch64__)
  const uint8x16_t comma = vdupq_n_u8(','), open = vdupq_n_u8('{'), close = vdupq_n_u8('}'), bit = vdupq_n_u8(0x20);
  uint8x16_t x[4];
  for (int i = 0; i < 4; i++) {
    const uint8x16_t a = vorrq_u8(v.v[i], bit);
    x[i] = vorrq_u8(vceqq_u8(v.v[i], comma), vorrq_u8(vceqq_u8(a, open), vceqq_u8(a, close)));
  }
  return mask64(x[0], x[1], x[2], x[3]);
#else
  return eq(v, ',') | eq2(v, '{', '[') | eq2(v, '}', ']');
#endif
}

static uint32_t* tokens(const char* p, size_t len, uint32_t base, bool* backslash, uint32_t* out) {
  uint64_t in = 0, carry = 0, any = 0;
  for (size_t i = 0; i < len; i += 64) {
    const V64 v = load64(p + i);
    const uint64_t valid = len - i >= 64 ? ~(uint64_t)0 : ((uint64_t)1 << (len - i)) - 1;
    const uint64_t bs = eq(v, '\\');
    any |= bs;
    const uint64_t q = eq(v, '"') & ~escaped(bs, &carry);
    const uint64_t st = prefix_xor(q) ^ in;       // from an opening quote to just before the closing one
    in = (uint64_t)((int64_t)st >> 63);
    out = emit((q | bs | structure(v)) & ~st & valid, base + (uint32_t)i, out);
  }
  *backslash = any != 0;
  return out;
}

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

// For missing values that would pass for a value, such as FALSE among logicals: every field has
// to be compared with them first.
#define RF_CAREFUL_IF(when, slow)                           \
  if (__builtin_expect(when, 0)) {                          \
    for (size_t r = 0; r < n; r++, ix += stride) {          \
      const char* s = buf + (uint32_t)(ix[-1] + 1);         \
      const char* e = buf + ix[0];                          \
      if (cr) e -= same(e[-1], '\r');                       \
      if (slow) return r;                                   \
    }                                                       \
    return n;                                               \
  }

// Leaves out blanks and one pair of quotes around a field. False if there are none.
static inline bool strip(const char*& s, const char*& e, const Dialect& d) {
  const char *a = s, *z = e;
  if (d.trim) { while (a < z && *a == ' ') a++; while (a < z && z[-1] == ' ') z--; }
  if (d.quote && z - a >= 2 && *a == d.quote && z[-1] == d.quote) { a++; z--; }
  if (a == s && z == e) return false;
  s = a; e = z;
  return true;
}
// slow_int(), with a quick attempt for short numbers in quotes or blanks.
RF_APART int bare_int(const char* s, const char* e, const Dialect& d, bool lz_ok, int32_t* out) {
  const char *a = s, *z = e;
  if (strip(a, z, d)) {
    const uint32_t neg = same(*a, '-'), nd = (uint32_t)(z - a) - neg;
    if (nd - 1 < 8) {
      const uint64_t w = load8(a + neg), t = (w ^ ZEROS) << (64 - 8 * nd);
      if (all_digits(t) && ((w & 0xff) != '0' || nd == 1 || lz_ok)) {
        const int32_t v = (int32_t)digits8(t);
        *out = (v ^ -(int32_t)neg) + (int32_t)neg;
        return 0;
      }
    }
  }
  return slow_int(s, e, d, lz_ok, out);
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
      uint64_t v;
      if (s[neg] != '0' && digits16(s + neg, nd, &v)) {
        if (v <= INT32_MAX) { out[r] = neg ? -(int32_t)v : (int32_t)v; continue; }
      }
    }
    if (bare_int(s, e, d, lz_ok, out + r)) return r;
  }
  return n;
}

// The first short NA string as a number, for comparison with a whole field.
static inline uint64_t na_word(const NaSet& na) {
  return na.nword ? na.word[0] : 0x100;   // has a NUL byte in front of another one, so no field equals it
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

// Moves the end of a field of at most 32 characters in front of its quotes and the blanks around
// it, and returns the length that is left. The same as strip_field().
RF_INLINE uint32_t undress(const char*& e, uint32_t len, __m256i quote, uint32_t quotes, uint32_t blanks) {
  const __m256i x = _mm256_loadu_si256((const __m256i*)(e - 32));
  const uint64_t q = (uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(x, quote)) & quotes;
  const uint64_t text = ~((uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(x, _mm256_set1_epi8(' '))) & blanks) &
                        ((uint64_t)0xffffffff << (32 - len)) & 0xffffffff;
  if (!text) return 0;
  const uint32_t a = (uint32_t)__builtin_ctzll(text), b = 63 - (uint32_t)__builtin_clzll(text);
  const uint32_t both = (uint32_t)((q >> a) & (q >> b)) & below(a, b);
  e -= 31 - b + both;
  return b + 1 - a - 2 * both;
}
// Whether one of four fields has a quote or a blank at an end. If not, there is no need to try.
static inline bool dressed(const char* buf, const uint32_t* ix, size_t stride, bool cr, const Dialect& d) {
  uint32_t any = 0;
  for (int k = 0; k < 4; k++, ix += stride) {
    const char a = buf[(uint32_t)(ix[-1] + 1)], z = *(buf + ix[0] - 1 - cr);
    any |= (d.quote && a == d.quote) | (d.trim && (a == ' ' || z == ' '));
  }
  return any;
}
RF_INLINE bool four_bare(const char* buf, const uint32_t* ix, size_t stride, bool cr, const Dialect& d, Four* f) {
  if (!four(buf, ix, stride, cr, f)) return false;
  if (!none(_mm256_cmpgt_epi64(f->len, _mm256_set1_epi64x(32)))) return false;
  const char c = d.quote;
  const uint32_t *i1 = ix + stride, *i2 = i1 + stride, *i3 = i2 + stride;
  const char *s0 = buf + (uint32_t)(ix[-1] + 1), *s1 = buf + (uint32_t)(i1[-1] + 1),
             *s2 = buf + (uint32_t)(i2[-1] + 1), *s3 = buf + (uint32_t)(i3[-1] + 1);
  if (c && ((*s0 ^ c) | (*s1 ^ c) | (*s2 ^ c) | (*s3 ^ c) | (f->e0[-1] ^ c) | (f->e1[-1] ^ c) | (f->e2[-1] ^ c) | (f->e3[-1] ^ c)) == 0 &&
      none(_mm256_cmpgt_epi64(_mm256_set1_epi64x(2), f->len))) {   // the usual case: quotes and nothing else
    f->e0--; f->e1--; f->e2--; f->e3--;
    f->len = _mm256_sub_epi64(f->len, _mm256_set1_epi64x(2));
    return true;
  }
  // Right-aligned: blanks in front only. If one is elsewhere it stays among the digits, which rejects the four.
  if (d.trim && none(_mm256_cmpgt_epi64(f->len, _mm256_set1_epi64x(16))) &&
      !((f->e0[-1] == ' ') | (f->e1[-1] == ' ') | (f->e2[-1] == ' ') | (f->e3[-1] == ' ')) &&
      !(c && ((f->e0[-1] == c) | (f->e1[-1] == c) | (f->e2[-1] == c) | (f->e3[-1] == c)))) {
    const __m256i iota = _mm256_setr_epi8(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15,
                                          0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15);
    const __m256i zero = _mm256_setzero_si256(), blank = _mm256_set1_epi8(' ');
    __m256i sum[2];
    for (int k = 0; k < 2; k++) {
      const __m256i x = k ? two128(f->e1 - 16, f->e3 - 16) : two128(f->e0 - 16, f->e2 - 16);
      const __m256i n = _mm256_shuffle_epi8(k ? _mm256_srli_si256(f->len, 8) : f->len, zero);
      const __m256i in = _mm256_cmpgt_epi8(_mm256_add_epi8(iota, n), _mm256_set1_epi8(15));
      const __m256i m = _mm256_and_si256(_mm256_cmpeq_epi8(x, blank), in);
      const __m256i s = _mm256_sad_epu8(_mm256_sub_epi8(zero, m), zero);
      sum[k] = _mm256_add_epi64(s, _mm256_unpackhi_epi64(s, s));
    }
    f->len = _mm256_sub_epi64(f->len, _mm256_unpacklo_epi64(sum[0], sum[1]));
    return true;
  }
  const __m128i n = _mm256_castsi256_si128(_mm256_permutevar8x32_epi32(f->len, _mm256_setr_epi32(0, 2, 4, 6, 0, 0, 0, 0)));
  const __m256i quote = _mm256_set1_epi8(d.quote);
  const uint32_t quotes = d.quote ? ~0u : 0, blanks = d.trim ? ~0u : 0;
  const uint32_t n0 = undress(f->e0, (uint32_t)_mm_cvtsi128_si32(n), quote, quotes, blanks);
  const uint32_t n1 = undress(f->e1, (uint32_t)_mm_extract_epi32(n, 1), quote, quotes, blanks);
  const uint32_t n2 = undress(f->e2, (uint32_t)_mm_extract_epi32(n, 2), quote, quotes, blanks);
  const uint32_t n3 = undress(f->e3, (uint32_t)_mm_extract_epi32(n, 3), quote, quotes, blanks);
  f->len = _mm256_setr_epi64x(n0, n1, n2, n3);
  return true;
}

// Which of four texts of at most 7 characters, with zeros behind them, are NA strings.
RF_INLINE __m256i na4(__m256i text, const NaSet& na) {
  __m256i is = _mm256_setzero_si256();
  for (int k = 0; k < na.nword; k++) is = _mm256_or_si256(is, _mm256_cmpeq_epi64(text, _mm256_set1_epi64x((int64_t)na.word[k])));
  return is;
}
// The last `len` bytes in front of each end. Nothing if there are more than 8.
RF_INLINE __m256i tail(const char* e0, const char* e1, const char* e2, const char* e3, __m256i len) {
  return _mm256_srlv_epi64(four64(e0 - 8, e1 - 8, e2 - 8, e3 - 8),
                           _mm256_sub_epi64(_mm256_set1_epi64x(64), _mm256_slli_epi64(len, 3)));
}

// The first `len` bytes of w, with zeros behind them.
RF_INLINE __m256i head(__m256i w, __m256i len) {
  const __m256i k = _mm256_sub_epi64(_mm256_set1_epi64x(64), _mm256_slli_epi64(len, 3));
  return _mm256_srlv_epi64(_mm256_sllv_epi64(w, k), k);
}

// Four whole numbers of at most 16 characters. False if there is anything else but missing values.
// With `bare`, there may be blanks and quotes around them.
RF_INLINE bool whole4(const char* buf, const uint32_t* ix, size_t stride, bool cr, const Dialect& d,
                          bool lz_ok, const bool bare, __m256i* value, __m256i* missing) {
  Four f;
  if (!(bare ? four_bare(buf, ix, stride, cr, d, &f) : four(buf, ix, stride, cr, &f))) return false;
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
    *missing = _mm256_or_si256(*missing, na4(tail(f.e0, f.e1, f.e2, f.e3, f.len), d.na));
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
RF_INLINE size_t ints_loop(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                           const Dialect& d, bool lz_ok, const bool bare, int32_t* out) {
  size_t r = 0;
  for (; r + 4 <= n; r += 4) {
    __m256i v, missing;
    if (bare && r % 64 == 60 && !dressed(buf, ix + r * stride, stride, cr, d)) break;   // plain again: back to ints4()
    if (!whole4(buf, ix + r * stride, stride, cr, d, lz_ok, bare, &v, &missing)) break;
    const __m256i most = _mm256_set1_epi64x(INT32_MAX), least = _mm256_set1_epi64x(-(int64_t)INT32_MAX);
    const __m256i over = _mm256_or_si256(_mm256_cmpgt_epi64(v, most), _mm256_cmpgt_epi64(least, v));
    if (!none(_mm256_andnot_si256(missing, over))) break;
    v = _mm256_blendv_epi8(v, _mm256_set1_epi32(NA.i), missing);
    v = _mm256_permutevar8x32_epi32(v, _mm256_setr_epi32(0, 2, 4, 6, 0, 0, 0, 0));
    _mm_storeu_si128((__m128i*)(out + r), _mm256_castsi256_si128(v));
  }
  return r;
}
RF_APART size_t ints_bare(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                          const Dialect& d, bool lz_ok, int32_t* out) {
  return dressed(buf, ix, stride, cr, d) ? ints_loop(buf, ix, stride, n, cr, d, lz_ok, true, out) : 0;
}
RF_APART size_t ints_wide(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                          const Dialect& d, bool lz_ok, int32_t* out) {
  const size_t r = ints_loop(buf, ix, stride, n, cr, d, lz_ok, false, out);
  return r ? r : ints_bare(buf, ix, stride, n, cr, d, lz_ok, out);
}
RF_APART size_t i64s_bare(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                          const Dialect& d, bool lz_ok, int64_t* out) {
  if (!dressed(buf, ix, stride, cr, d)) return 0;
  size_t r = 0;
  for (__m256i v, missing; r + 4 <= n && !(r % 64 == 60 && !dressed(buf, ix + r * stride, stride, cr, d)) &&
                           whole4(buf, ix + r * stride, stride, cr, d, lz_ok, true, &v, &missing); r += 4)
    _mm256_storeu_si256((__m256i*)(out + r), _mm256_blendv_epi8(v, _mm256_set1_epi64x(INT64_MIN), missing));
  return r;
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
  size_t r = 0;
#if defined(RF_AVX2)
  int misses = 0;
#endif
  while (r < n) {
    size_t m = n - r;
#if defined(RF_AVX2)
    if (m >= 4) {
      __m256i v, missing;
      if (whole4(buf, ix + r * stride, stride, cr, d, lz_ok, false, &v, &missing)) {
        _mm256_storeu_si256((__m256i*)(out + r), _mm256_blendv_epi8(v, _mm256_set1_epi64x(INT64_MIN), missing));
        misses = 0;
        r += 4;
        continue;
      }
      const size_t k = i64s_bare(buf, ix + r * stride, stride, m, cr, d, lz_ok, out + r);
      if (k) { misses = 0; r += k; continue; }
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
                          const NaSet& na, bool clock, double* out) {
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
    missing = _mm256_or_si256(missing, na4(text, na));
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
  int misses = 0;
#endif
  while (r < n) {
    size_t m = n - r;
#if defined(RF_AVX2)
    if (m >= 4) {
      if (times4(buf, ix + r * stride, stride, cr, d.quote, d.na, clock, out + r)) { misses = 0; r += 4; continue; }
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
  return clock ? times_loop(buf, ix, stride, n, cr, d, true, out) : times_loop(buf, ix, stride, n, cr, d, false, out);
}

// ---- logicals ----
// With no_values only missing ones will do.
static size_t bools(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                    const Dialect& d, bool no_values, int32_t* out) {
  RF_CAREFUL_IF(d.na.logical, slow_bool(s, e, d, no_values, out + r))
  static const char* const words[6] = {"TRUE\0\0\0", "true\0\0\0", "True\0\0\0", "FALSE\0\0", "false\0\0", "False\0\0"};
  const uint64_t na_text = na_word(d.na);
  uint64_t text[6];
  for (int k = 0; k < 6; k++) text[k] = load8(words[k]);
  size_t r = 0;
#if defined(RF_AVX2)
  const __m256i na4 = _mm256_set1_epi64x((int64_t)na_text), zero = _mm256_setzero_si256();
  __m256i word[6];
  for (int k = 0; k < 6; k++) word[k] = _mm256_set1_epi64x((int64_t)text[k]);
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
        const int yes = (w == text[0]) | (w == text[1]) | (w == text[2]);
        const int no = (w == text[3]) | (w == text[4]) | (w == text[5]);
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

RF_APART int bare_dbl(const char* s, const char* e, const Dialect& d, bool lz_ok, double* out) {
#if !defined(RF_AVX2)
  const char *a = s, *z = e;
  if (strip(a, z, d) && a < z) {
    const uint32_t neg = same(*a, '-');
    const char* p = a + neg;
    uint64_t whole, part = 0;
    const uint32_t before = digit_run(p, &whole);
    uint32_t after = 0;
    p += before;
    if (p < z && *p == d.dec) { after = digit_run(p + 1, &part); p += 1 + after; }
    if (p == z && before + after - 1 < 18 && (!lead_zero(a + neg) || lz_ok)) {
      const uint64_t m = whole * (uint64_t)POW10[after] + part;
      if (m <= MAX_EXACT) {
        const double v = (double)(int64_t)m / POW10[after];
        *out = neg ? -v : v;
        return 0;
      }
    }
  }
#endif
  return slow_dbl(s, e, d, lz_ok, out);
}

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
    // Up to 19 digits, and an exponent. Whole numbers above 2^53 are left to slow_dbl().
    if (before + after - 1 < 18 && (p != e || p != s + neg + before) && !lead_zero(s + neg)) {
      for (uint32_t c; after - 16 < 3 && (c = (uint32_t)(uint8_t)(*p - '0')) < 10; p++, after++) part = part * 10 + c;
      int64_t q = 0;
      if (p < e && (*p | 0x20) == 'e') {
        const bool minus = p[1] == '-';
        const char* const x = p + 1 + (minus || p[1] == '+');
        for (p = x; p < e && p < x + 3 && (uint8_t)(*p - '0') < 10; p++) q = q * 10 + (*p - '0');
        if (p == x) p = nullptr;
        if (minus) q = -q;
      }
      if (p == e && before + after < 20) {
        out[r] = make_double(whole * (uint64_t)POW10[after] + part, q - after, neg != 0, false, s, e, d.dec);
        continue;
      }
    }
#endif
    if (bare_dbl(s, e, d, lz_ok, out + r)) return r;
  }
  return n;
}

#if defined(RF_AVX2)
struct Pair { __m256i digits, minus, bad; };   // pairs of 4 digits; where the sign was; errors

// Two fields right aligned in the two halves of x. n has the length of each in every byte of its half.
RF_INLINE Pair pair16(__m256i x, __m256i n, __m256i vdec, bool lz_ok, uint32_t* p0, uint32_t* p1) {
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
// than 15 or 16 digits, or is not a plain decimal number or empty. With `bare`, there may be
// blanks and quotes around them, and any of the short NA strings.
RF_INLINE bool dbls4(const char* buf, const uint32_t* ix, size_t stride, bool cr, __m256i vdec,
                         const Dialect& d, bool lz_ok, const bool bare, double* out) {
  Four f;
  if (!(bare ? four_bare(buf, ix, stride, cr, d, &f) : four(buf, ix, stride, cr, &f))) return false;
  const char *e0 = f.e0 - 16, *e1 = f.e1 - 16, *e2 = f.e2 - 16, *e3 = f.e3 - 16;
  const __m256i len = f.len;
  __m256i bad = _mm256_cmpgt_epi64(len, _mm256_set1_epi64x(16));
  // Rows 0 and 2 go together, and 1 and 3, so that unpacking restores the order.
  const __m256i spread = _mm256_setr_epi8(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                                          0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
  uint32_t p0, p1, p2, p3;
  Pair x = pair16(two128(e0, e2), _mm256_shuffle_epi8(len, spread), vdec, lz_ok, &p0, &p2);
  Pair y = pair16(two128(e1, e3), _mm256_shuffle_epi8(_mm256_srli_si256(len, 8), spread), vdec, lz_ok, &p1, &p3);
  __m256i t = _mm256_madd_epi16(_mm256_packus_epi32(x.digits, y.digits), _mm256_set1_epi32(0x00012710));
  __m256i m = _mm256_add_epi64(_mm256_mul_epu32(t, _mm256_set1_epi64x(100000000)), _mm256_srli_epi64(t, 32));
  bad = _mm256_or_si256(bad, _mm256_srli_epi64(m, 52));
  int missing = 0;
  if (!none(_mm256_or_si256(bad, _mm256_or_si256(x.bad, y.bad)))) {
    if (!bare) return false;
    bad = _mm256_or_si256(bad, _mm256_or_si256(_mm256_unpacklo_epi64(x.bad, y.bad), _mm256_unpackhi_epi64(x.bad, y.bad)));
    const __m256i na = na4(tail(e0 + 16, e1 + 16, e2 + 16, e3 + 16, len), d.na);
    if (!none(_mm256_andnot_si256(na, bad))) return false;
    missing = _mm256_movemask_pd(_mm256_castsi256_pd(na));
  }
  // Exact conversion of integers below 2^52, then one correctly rounded division.
  const __m256i magic = _mm256_set1_epi64x(0x4330000000000000);
  __m256d v = _mm256_sub_pd(_mm256_castsi256_pd(_mm256_or_si256(m, magic)), _mm256_castsi256_pd(magic));
  v = _mm256_div_pd(v, _mm256_setr_pd(SCALE[16 - p0], SCALE[16 - p1], SCALE[16 - p2], SCALE[16 - p3]));
  __m256i minus = _mm256_or_si256(_mm256_unpacklo_epi64(x.minus, y.minus), _mm256_unpackhi_epi64(x.minus, y.minus));
  const __m256i zero = _mm256_setzero_si256();
  __m256i sign = _mm256_andnot_si256(_mm256_cmpeq_epi64(minus, zero), _mm256_set1_epi64x(INT64_MIN));
  _mm256_storeu_pd(out, _mm256_or_pd(v, _mm256_castsi256_pd(sign)));
  int zeros = _mm256_movemask_pd(_mm256_castsi256_pd(_mm256_cmpeq_epi64(m, zero))) | missing;
  while (zeros) {   // 0, but also an empty field, "-" or "."
    int k = __builtin_ctz((unsigned)zeros);
    zeros &= zeros - 1;
    const uint32_t* i = ix + (size_t)k * stride;
    const char *s = buf + (uint32_t)(i[-1] + 1), *e = buf + *i - cr;
    if (bare) {
      e = (k & 2 ? (k & 1 ? e3 : e2) : (k & 1 ? e1 : e0)) + 16;
      int64_t n[4];
      _mm256_storeu_si256((__m256i*)n, len);
      s = e - n[k];
    }
    if (s == e || missing >> k & 1) {
      out[k] = NA.d;
    } else if (below(9, (uint8_t)(e[-1] - '0')) && (e - s == 1 || below(9, (uint8_t)(e[-2] - '0')))) {
      if (!bare) return false;
      const __m256i na = na4(tail(e0 + 16, e1 + 16, e2 + 16, e3 + 16, len), d.na);
      if (!(_mm256_movemask_pd(_mm256_castsi256_pd(na)) >> k & 1)) return false;
      out[k] = NA.d;
    }
  }
  return true;
}
#endif

#if defined(RF_AVX2)
RF_APART size_t dbls_bare(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                          const Dialect& d, bool lz_ok, double* out) {
  if (!dressed(buf, ix, stride, cr, d)) return 0;
  const __m256i vdec = _mm256_set1_epi8(d.dec);
  size_t r = 0;
  while (r + 4 <= n && !(r % 64 == 60 && !dressed(buf, ix + r * stride, stride, cr, d)) &&
         dbls4(buf, ix + r * stride, stride, cr, vdec, d, lz_ok, true, out + r)) r += 4;
  return r;
}

// For numbers with the mark `at` characters after the start of the last 23 (23: there is none),
// the power of ten to divide by. Index less by the exponent, if any.
static const double DIVIDE[46] = {
  1e22, 1e21, 1e20, 1e19, 1e18, 1e17, 1e16, 1e15, 1e14, 1e13, 1e12, 1e11, 1e10, 1e9, 1e8, 1e7, 1e6, 1e5, 1e4, 1e3, 1e2, 1e1, 1,
  1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1};
static const double TIMES[46] = {
  1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
  1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14, 1e15, 1e16, 1e17, 1e18, 1e19, 1e20, 1e21, 1e22, 0};

// Like dbls4(), for up to 19 digits, and with `sci` also for exponents of two digits, as in
// 1.5e-07. The 23 characters behind the sign come in two parts: the last 16, and those in front.
// *plain counts the fours in a row that dbls4() could have done.
RF_INLINE bool wide4(const char* buf, const uint32_t* ix, size_t stride, bool cr, const Dialect& dia,
                     bool lz_ok, const bool sci, uint32_t* plain, double* out) {
  Four f;
  if (!four(buf, ix, stride, cr, &f)) return false;
  const uint32_t *i0 = ix, *i1 = ix + stride, *i2 = i1 + stride, *i3 = i2 + stride;
  const __m256i text = four64(buf + (uint32_t)(i0[-1] + 1), buf + (uint32_t)(i1[-1] + 1),
                              buf + (uint32_t)(i2[-1] + 1), buf + (uint32_t)(i3[-1] + 1));
  const __m256i zero = _mm256_setzero_si256(), ones = _mm256_set1_epi8(-1), nine = _mm256_set1_epi8(9);
  const __m256i vdec = _mm256_set1_epi8(dia.dec), low32 = _mm256_set1_epi64x(0xffffffff), low8 = _mm256_set1_epi64x(0xff);
  const __m256i neg = _mm256_cmpeq_epi64(_mm256_and_si256(text, low8), _mm256_set1_epi64x('-'));
  __m256i n = _mm256_add_epi64(f.len, neg);                       // characters behind the sign
  const __m256i is_na = na4(head(text, f.len), dia.na);
  __m256i missing = is_na, odd = _mm256_or_si256(is_na, _mm256_cmpgt_epi64(f.len, _mm256_set1_epi64x(16)));
  missing = _mm256_or_si256(missing, _mm256_cmpeq_epi64(f.len, zero));
  __m256i bad = zero, power = zero, with_exp = zero;
  if (!lz_ok) {   // a first digit 0 with another one behind it
    const __m256i two = _mm256_srlv_epi64(text, _mm256_and_si256(neg, _mm256_set1_epi64x(8)));
    const __m256i x = _mm256_and_si256(_mm256_xor_si256(two, _mm256_set1_epi8('0')), _mm256_set1_epi64x(0xffff));
    bad = _mm256_cmpeq_epi64(_mm256_subs_epu8(x, _mm256_set1_epi64x(0x0900)), zero);
  }
  if (sci) {
    const __m256i x = _mm256_xor_si256(_mm256_srli_epi64(four64(f.e0 - 8, f.e1 - 8, f.e2 - 8, f.e3 - 8), 32),
                                       _mm256_set1_epi64x(0x30302b65));   // e+00
    const __m256i sign = _mm256_and_si256(x, _mm256_set1_epi64x(0xff00));
    const __m256i minus = _mm256_cmpeq_epi64(sign, _mm256_set1_epi64x(('+' ^ '-') << 8));
    __m256i is = _mm256_cmpeq_epi64(_mm256_subs_epu8(_mm256_and_si256(x, _mm256_set1_epi64x(0xffff00df)), _mm256_set1_epi64x(0x09090000)), zero);
    is = _mm256_and_si256(is, _mm256_or_si256(minus, _mm256_cmpeq_epi64(sign, zero)));
    is = _mm256_and_si256(is, _mm256_cmpgt_epi64(n, _mm256_set1_epi64x(4)));
    odd = _mm256_or_si256(odd, is);
    with_exp = is;
    n = _mm256_sub_epi64(n, _mm256_and_si256(is, _mm256_set1_epi64x(4)));
    const unsigned k = (unsigned)_mm256_movemask_pd(_mm256_castsi256_pd(is));
    f.e0 -= (k & 1) * 4; f.e1 -= (k & 2) * 2; f.e2 -= k & 4; f.e3 -= (k & 8) / 2;
    power = _mm256_and_si256(is, _mm256_srli_epi64(_mm256_maddubs_epi16(x, _mm256_set1_epi64x(0x010a0000)), 16));
    power = _mm256_sub_epi64(_mm256_xor_si256(power, minus), minus);
  }
  *plain = (*plain + 1) & (uint32_t)-(int32_t)none(odd);
  bad = _mm256_or_si256(bad, _mm256_cmpgt_epi64(n, _mm256_set1_epi64x(23)));

  // The last 16. Rows 0 and 2 go together, and 1 and 3.
  const __m256i iota = _mm256_setr_epi8(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15,
                                        0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15);
  __m256i dots[2], sum[2], wrong[2];
  uint32_t mark[2];
  for (int k = 0; k < 2; k++) {
    const __m256i x = k ? two128(f.e1 - 16, f.e3 - 16) : two128(f.e0 - 16, f.e2 - 16);
    const __m256i len = _mm256_shuffle_epi8(k ? _mm256_srli_si256(n, 8) : n, zero);
    const __m256i front = _mm256_cmpgt_epi8(_mm256_sub_epi8(_mm256_set1_epi8(16), len), iota);
    dots[k] = _mm256_andnot_si256(front, _mm256_cmpeq_epi8(x, vdec));
    const uint32_t m = mark[k] = (uint32_t)_mm256_movemask_epi8(dots[k]);
    const __m256i d = _mm256_shuffle_epi8(_mm256_andnot_si256(front, _mm256_sub_epi8(x, _mm256_set1_epi8('0'))),
                                          two128(DOT[__builtin_ctz(m | 0x10000)], DOT[__builtin_ctz((m >> 16) | 0x10000)]));
    wrong[k] = _mm256_subs_epu8(d, nine);
    sum[k] = _mm256_madd_epi16(_mm256_maddubs_epi16(d, _mm256_set1_epi16(0x010a)), _mm256_set1_epi32(0x00010064));
  }
  bad = _mm256_or_si256(bad, _mm256_or_si256(_mm256_unpacklo_epi64(wrong[0], wrong[1]), _mm256_unpackhi_epi64(wrong[0], wrong[1])));
  const __m256i t = _mm256_madd_epi16(_mm256_packus_epi32(sum[0], sum[1]), _mm256_set1_epi32(0x00012710));
  __m256i m = _mm256_add_epi64(_mm256_mul_epu32(t, _mm256_set1_epi64x(100000000)), _mm256_srli_epi64(t, 32));

  // Those in front, as 8 digits. If the mark is one of them, the digits before it move up.
  const __m256i x = four64(f.e0 - 24, f.e1 - 24, f.e2 - 24, f.e3 - 24);
  const __m256i keep = _mm256_sllv_epi64(ones, _mm256_sub_epi64(_mm256_set1_epi64x(24 * 8), _mm256_slli_epi64(n, 3)));
  const __m256i dot = _mm256_and_si256(_mm256_cmpeq_epi8(x, vdec), keep), no_dot = _mm256_cmpeq_epi64(dot, zero);
  const __m256i bit = _mm256_and_si256(dot, _mm256_sub_epi64(zero, dot));                       // the lowest one
  __m256i d = _mm256_and_si256(_mm256_xor_si256(x, _mm256_set1_epi8('0')), keep);
  d = _mm256_andnot_si256(_mm256_sub_epi64(_mm256_slli_epi64(bit, 8), bit), d);
  const __m256i up = _mm256_and_si256(d, _mm256_andnot_si256(no_dot, _mm256_add_epi64(bit, ones)));
  d = _mm256_add_epi64(_mm256_sub_epi64(d, up), _mm256_slli_epi64(up, 8));
  const __m256i s = _mm256_madd_epi16(_mm256_maddubs_epi16(d, _mm256_set1_epi16(0x010a)), _mm256_set1_epi32(0x00010064));
  const __m256i high = _mm256_srli_epi64(s, 32);
  // No more than 921, so that all digits together stay below 2^63.
  bad = _mm256_or_si256(bad, _mm256_or_si256(_mm256_subs_epu8(d, nine), _mm256_and_si256(s, low32)));
  bad = _mm256_or_si256(bad, _mm256_cmpgt_epi64(high, _mm256_set1_epi64x(921)));
  // One mark at most, and at least one digit.
  const __m256i no_dot16 = _mm256_cmpeq_epi64(_mm256_or_si256(_mm256_unpacklo_epi64(dots[0], dots[1]), _mm256_unpackhi_epi64(dots[0], dots[1])), zero);
  bad = _mm256_or_si256(bad, _mm256_andnot_si256(_mm256_or_si256(no_dot, no_dot16), ones));
  bad = _mm256_or_si256(bad, _mm256_cmpgt_epi64(_mm256_set1_epi64x(2), _mm256_sub_epi64(n, _mm256_and_si256(no_dot, no_dot16))));
  if (__builtin_expect(!none(_mm256_andnot_si256(missing, bad)), 0)) return false;
  // The last 16 have only 15 digits when the mark is there.
  const __m256i unit = _mm256_blendv_epi8(_mm256_set1_epi64x(1000000000000000), _mm256_set1_epi64x(10000000000000000), no_dot16);
  m = _mm256_add_epi64(m, _mm256_add_epi64(_mm256_mul_epu32(high, unit), _mm256_slli_epi64(_mm256_mul_epu32(high, _mm256_srli_epi64(unit, 32)), 32)));

  const uint32_t at = (uint32_t)_mm256_movemask_epi8(dot), a = mark[0], b = mark[1];
#define RF_AT(front, back) __builtin_ctz(((front) & 0xff) >> 1 | (back) << 7 | 1u << 23)
  int64_t p0 = RF_AT(at, a & 0xffff), p1 = RF_AT(at >> 8, b & 0xffff), p2 = RF_AT(at >> 16, a >> 16), p3 = RF_AT(at >> 24, b >> 16);
#undef RF_AT
  unsigned redo = 0;                         // what has to be done one by one
  int64_t q[4] = {p0, p1, p2, p3};           // 22 more than the exponent
  if (sci) {
    // 22 where no power is needed. Without a mark p is 23, but should be 22 too.
    int64_t e[4];
    _mm256_storeu_si256((__m256i*)e, power);
    p0 += e[0] - (p0 == 23); p1 += e[1] - (p1 == 23); p2 += e[2] - (p2 == 23); p3 += e[3] - (p3 == 23);
    redo = (unsigned)((uint64_t)p0 > 44) | (unsigned)((uint64_t)p1 > 44) << 1 | (unsigned)((uint64_t)p2 > 44) << 2 | (unsigned)((uint64_t)p3 > 44) << 3;
    q[0] = p0; q[1] = p1; q[2] = p2; q[3] = p3;
    if (redo) { p0 = (redo & 1) ? 45 : p0; p1 = (redo & 2) ? 45 : p1; p2 = (redo & 4) ? 45 : p2; p3 = (redo & 8) ? 45 : p3; }
  }
  const __m256d by = _mm256_setr_pd(DIVIDE[p0], DIVIDE[p1], DIVIDE[p2], DIVIDE[p3]);
  __m256d v;
  const __m256i many = _mm256_andnot_si256(missing, _mm256_srli_epi64(m, 52));
  if (none(many)) {
    const __m256i magic = _mm256_set1_epi64x(0x4330000000000000);
    v = _mm256_div_pd(_mm256_sub_pd(_mm256_castsi256_pd(_mm256_or_si256(m, magic)), _mm256_castsi256_pd(magic)), by);
  } else {
    // Whole numbers above 2^53 lose digits as double. An exponent does not count as whole.
    const __m256i whole = _mm256_andnot_si256(_mm256_or_si256(missing, with_exp), _mm256_and_si256(no_dot, no_dot16));
    if (!none(_mm256_and_si256(whole, _mm256_cmpgt_epi64(m, _mm256_set1_epi64x((int64_t)MAX_EXACT))))) big_whole = true;
    // More digits than a double holds: m = h + l exactly, and the quotient is v1 plus a small c.
    const __m256i lift = _mm256_set1_epi64x(0x4530000000000000), magic = _mm256_set1_epi64x(0x4330000000000000);
    const __m256d h1 = _mm256_sub_pd(_mm256_castsi256_pd(_mm256_or_si256(_mm256_srli_epi64(m, 32), lift)), _mm256_castsi256_pd(lift));
    const __m256d l1 = _mm256_sub_pd(_mm256_castsi256_pd(_mm256_or_si256(_mm256_and_si256(m, low32), magic)), _mm256_castsi256_pd(magic));
    const __m256d h = _mm256_add_pd(h1, l1), l = _mm256_sub_pd(l1, _mm256_sub_pd(h, h1));
    const __m256d v1 = _mm256_div_pd(h, by);
    const __m256d c = _mm256_div_pd(_mm256_add_pd(_mm256_fnmadd_pd(v1, by, h), l), by);
    // c is right to 2^-51 of itself. See whether that could make a difference to the sum.
    const __m256d slack = _mm256_mul_pd(c, _mm256_set1_pd(0x1p-50));
    v = _mm256_add_pd(v1, _mm256_add_pd(c, slack));
    redo |= (unsigned)_mm256_movemask_pd(_mm256_cmp_pd(v, _mm256_add_pd(v1, _mm256_sub_pd(c, slack)), _CMP_NEQ_UQ));
    if (sci) redo |= (unsigned)_mm256_movemask_pd(_mm256_castsi256_pd(_mm256_cmpgt_epi64(many, zero))) &
                     ((p0 > 22) | (p1 > 22) << 1 | (p2 > 22) << 2 | (p3 > 22) << 3);
  }
  if (sci) v = _mm256_mul_pd(v, _mm256_setr_pd(TIMES[p0], TIMES[p1], TIMES[p2], TIMES[p3]));
  v = _mm256_or_pd(v, _mm256_castsi256_pd(_mm256_slli_epi64(neg, 63)));
  _mm256_storeu_pd(out, _mm256_blendv_pd(v, _mm256_set1_pd(NA.d), _mm256_castsi256_pd(missing)));
  redo &= ~(unsigned)_mm256_movemask_pd(_mm256_castsi256_pd(missing));
  if (__builtin_expect(redo != 0, 0)) {
    uint64_t w[4];
    _mm256_storeu_si256((__m256i*)w, m);
    for (; redo; redo &= redo - 1) {
      const int k = __builtin_ctz(redo);
      const uint32_t* i = ix + (size_t)k * stride;
      const char *b = buf + (uint32_t)(i[-1] + 1), *e = buf + *i - cr;
      out[k] = make_double(w[k], q[k] - (sci || q[k] < 23 ? 22 : 23), *b == '-', false, b, e, dia.dec);
    }
  }
  return true;
}

// Stops at the first four rows that do not fit and returns how many it has done. Also stops after
// a while without anything that needs it.
RF_INLINE size_t wide_loop(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                           const Dialect& d, bool lz_ok, const bool sci, double* out) {
  size_t r = 0;
  for (uint32_t plain = 0; r + 4 <= n && plain < 8; r += 4)
    if (!wide4(buf, ix + r * stride, stride, cr, d, lz_ok, sci, &plain, out + r)) break;
  return r;
}
RF_APART size_t dbls_sci(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                         const Dialect& d, bool lz_ok, double* out) {
  return wide_loop(buf, ix, stride, n, cr, d, lz_ok, true, out);
}
RF_APART size_t dbls_wide(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                          const Dialect& d, bool lz_ok, double* out) {
  size_t r = wide_loop(buf, ix, stride, n, cr, d, lz_ok, false, out);
  if (!r) r = dbls_sci(buf, ix, stride, n, cr, d, lz_ok, out);
  return r ? r : dbls_bare(buf, ix, stride, n, cr, d, lz_ok, out);
}
#endif

static size_t dbls(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                   const Dialect& d, bool lz_ok, double* out) {
  size_t r = 0;
#if defined(RF_AVX2)
  const __m256i vdec = _mm256_set1_epi8(d.dec);
  int misses = 0;
  while (r + 4 <= n) {
    if (dbls4(buf, ix + r * stride, stride, cr, vdec, d, lz_ok, false, out + r)) {
      misses = 0;
      r += 4;
      continue;
    }
    size_t k = dbls_wide(buf, ix + r * stride, stride, n - r, cr, d, lz_ok, out + r);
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
