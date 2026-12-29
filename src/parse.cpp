// Scalar field parsing: the slow paths, and everything whose speed does not
// depend on SIMD.
#include "common.h"
#include <cstdlib>
#include <cmath>
#include <string>
#include "pow5.h"

namespace rf {

NaVals NA;

const double POW10[23] = {1e0,  1e1,  1e2,  1e3,  1e4,  1e5,  1e6,  1e7,
                          1e8,  1e9,  1e10, 1e11, 1e12, 1e13, 1e14, 1e15,
                          1e16, 1e17, 1e18, 1e19, 1e20, 1e21, 1e22};

static inline double from_bits(uint64_t b) { double d; memcpy(&d, &b, 8); return d; }

// Eisel-Lemire: w * 10^q, correctly rounded. Returns false in the rare cases it
// cannot decide, which the caller hands to strtod().
static bool eisel_lemire(uint64_t w, int64_t q, uint64_t* bits) {
  if (w == 0 || q < -342) { *bits = 0; return true; }
  if (q > 308) { *bits = (uint64_t)0x7FF << 52; return true; }
  int lz = __builtin_clzll(w);
  w <<= lz;
  const uint64_t* p5 = POW5[q + 342];
  unsigned __int128 first = (unsigned __int128)w * p5[0];
  uint64_t hi = (uint64_t)(first >> 64), lo = (uint64_t)first;
  const uint64_t mask = ~(uint64_t)0 >> 55;
  if ((hi & mask) == mask) {
    uint64_t hi2 = (uint64_t)(((unsigned __int128)w * p5[1]) >> 64);
    lo += hi2;
    if (hi2 > lo) hi++;
  }
  if (lo == ~(uint64_t)0 && (q < -27 || q > 55)) return false;
  int up = (int)(hi >> 63);
  uint64_t m = hi >> (up + 9);
  int64_t e = ((217706 * q) >> 16) + 63 + up - lz + 1023;
  if (e <= 0) {  // subnormal
    if (-e + 1 >= 64) { *bits = 0; return true; }
    m >>= -e + 1;
    m += m & 1;
    m >>= 1;
    *bits = m;   // a carry into bit 52 is exactly the smallest normal number
    return true;
  }
  if (lo <= 1 && q >= -4 && q <= 23 && (m & 3) == 1 && (m << (up + 9)) == hi) m &= ~(uint64_t)1;
  m += m & 1;
  m >>= 1;
  if (m >= ((uint64_t)2 << 52)) { m = (uint64_t)1 << 52; e++; }
  if (e >= 0x7FF) { *bits = (uint64_t)0x7FF << 52; return true; }
  *bits = (m & ~((uint64_t)1 << 52)) | ((uint64_t)e << 52);
  return true;
}

static double via_strtod(const char* s, const char* e, char dec) {
  char small[128];
  size_t n = (size_t)(e - s);
  if (n < sizeof small) {
    memcpy(small, s, n);
    small[n] = 0;
    if (dec != '.') if (char* c = (char*)memchr(small, dec, n)) *c = '.';
    return strtod(small, nullptr);
  }
  std::string big(s, e);
  if (dec != '.') { size_t c = big.find(dec); if (c != std::string::npos) big[c] = '.'; }
  return strtod(big.c_str(), nullptr);
}

double make_double(uint64_t m, int64_t q, bool neg, bool truncated,
                   const char* s, const char* e, char dec) {
  double d;
  if (!truncated && m <= MAX_EXACT && q >= -22 && q <= 22) {
    d = q < 0 ? (double)m / POW10[-q] : (double)m * POW10[q];
  } else {
    uint64_t b, b2;
    bool ok = eisel_lemire(m, q, &b);
    if (ok && truncated) ok = eisel_lemire(m + 1, q, &b2) && b == b2;
    if (!ok) return via_strtod(s, e, dec);
    d = from_bits(b);
  }
  return neg ? -d : d;
}

static inline bool is_digit(char c) { return (unsigned char)(c - '0') < 10; }

static bool word(const char* s, size_t n, const char* w) {  // ASCII case-insensitive
  for (size_t i = 0; i < n; i++)
    if ((s[i] | 0x20) != w[i]) return false;
  return w[n] == 0;
}

bool parse_num(const char* s, const char* e, char dec, Num* out) {
  const char* p = s;
  if (p == e) return false;
  bool neg = *p == '-';
  if (neg || *p == '+') p++;
  if (p == e) return false;
  if (!is_digit(*p) && *p != dec) {
    size_t n = (size_t)(e - p);
    double v;
    if (word(p, n, "inf") || word(p, n, "infinity")) v = INFINITY;
    else if (word(p, n, "nan")) v = NAN;
    else return false;
    out->is_int = out->whole = out->lead_zero = false;
    out->d = neg ? -v : v;
    return true;
  }
  out->lead_zero = e - p > 1 && p[0] == '0' && is_digit(p[1]);
  uint64_t m = 0;
  int64_t q = 0;
  int sig = 0;           // significant digits kept in m (at most 19)
  bool digits = false, trunc = false;
  for (; p < e && is_digit(*p); p++) {
    digits = true;
    if (sig < 19) { m = m * 10 + (uint64_t)(*p - '0'); sig += m != 0; }
    else { q++; trunc |= *p != '0'; }
  }
  bool plain = p == e;
  if (p < e && *p == dec) {
    for (p++; p < e && is_digit(*p); p++) {
      digits = true;
      if (sig < 19) { m = m * 10 + (uint64_t)(*p - '0'); sig += m != 0; q--; }
      else trunc |= *p != '0';
    }
  }
  if (!digits) return false;
  if (p < e && (*p | 0x20) == 'e') {
    p++;
    bool en = p < e && *p == '-';
    if (p < e && (*p == '-' || *p == '+')) p++;
    if (p == e || !is_digit(*p)) return false;
    int64_t x = 0;
    for (; p < e && is_digit(*p); p++) if (x < 100000) x = x * 10 + (*p - '0');
    q += en ? -x : x;
  }
  if (p != e) return false;
  out->whole = plain;
  out->is_int = plain && q == 0 && m <= (uint64_t)INT64_MAX;
  if (out->is_int) {
    out->i = neg ? -(int64_t)m : (int64_t)m;
    out->d = (double)out->i;
  } else {
    out->d = make_double(m, q, neg, trunc, s, e, dec);
  }
  return true;
}

// ---- dates ----
static const int CUM[2][13] = {{0, 31, 59, 90, 120, 151, 181, 212, 243, 273, 304, 334, 365},
                               {0, 31, 60, 91, 121, 152, 182, 213, 244, 274, 305, 335, 366}};

static inline bool two(const char* p, int* v) {
  unsigned a = (unsigned char)(p[0] - '0'), b = (unsigned char)(p[1] - '0');
  *v = (int)(a * 10 + b);
  return a < 10 && b < 10;
}

// YYYY-MM-DD at p (10 readable bytes) to days since 1970-01-01.
static inline bool ymd(const char* p, int64_t* days) {
  int c, y, m, d;
  if (p[4] != '-' || p[7] != '-') return false;
  const int ok = (int)two(p, &c) + (int)two(p + 2, &y) + (int)two(p + 5, &m) + (int)two(p + 8, &d);
  if (ok != 4) return false;
  y += c * 100;
  if (m < 1 || m > 12) return false;
  int leap = (y % 4 == 0) & ((y % 100 != 0) | (y % 400 == 0));
  if (d < 1 || d > CUM[leap][m] - CUM[leap][m - 1]) return false;
  int y1 = y - 1;  // whole years before this one
  int64_t before = (int64_t)y1 * 365 + (y > 0 ? y1 / 4 - y1 / 100 + y1 / 400 : -1);
  *days = before + CUM[leap][m - 1] + d - 1 - 719162;
  return true;
}

bool parse_date(const char* s, const char* e, double* out) {
  int64_t d;
  if (e - s != 10 || !ymd(s, &d)) return false;
  *out = (double)d;
  return true;
}

// YYYY-MM-DD, then optionally [T ]HH:MM[:SS[.fff]] and Z or +HH[:MM]. Seconds since epoch, UTC.
bool parse_dttm(const char* s, const char* e, double* out) {
  int64_t days;
  if (e - s < 10 || !ymd(s, &days)) return false;
  const char* p = s + 10;
  int64_t sec = days * 86400;
  if (p == e) { *out = (double)sec; return true; }
  int h, m, x = 0;
  if ((*p != 'T' && *p != ' ') || e - p < 6) return false;
  if (!two(p + 1, &h) || p[3] != ':' || !two(p + 4, &m) || h > 23 || m > 59) return false;
  p += 6;
  double frac = 0;
  if (p < e && *p == ':') {
    if (e - p < 3 || !two(p + 1, &x) || x > 60) return false;
    p += 3;
    if (p < e && (*p == '.' || *p == ',')) {
      uint64_t f = 0;
      int n = 0;
      const char* p0 = ++p;
      for (; p < e && is_digit(*p); p++) if (n < 15) { f = f * 10 + (uint64_t)(*p - '0'); n++; }
      if (p == p0) return false;
      frac = (double)f / POW10[n];
    }
  }
  sec += h * 3600 + m * 60 + x;
  if (p < e) {
    if (*p == 'Z') p++;
    else if (*p == '+' || *p == '-') {
      int sign = *p == '-' ? 1 : -1, oh, om = 0;
      if (e - p < 3 || !two(p + 1, &oh)) return false;
      p += 3;
      if (p < e && *p == ':') p++;
      if (p < e) { if (e - p < 2 || !two(p, &om)) return false; p += 2; }
      if (oh > 15 || om > 59) return false;
      sec += sign * (oh * 3600 + om * 60);
    }
    if (p != e) return false;
  }
  *out = (double)sec + frac;
  return true;
}

bool parse_bool(const char* s, const char* e, int32_t* out) {
  if (e - s == 4) {
    uint32_t w = load4(s);
    if (w == load4("TRUE") || w == load4("true") || w == load4("True")) { *out = 1; return true; }
  } else if (e - s == 5) {
    uint32_t w = load4(s);
    if ((w == load4("FALS") && s[4] == 'E') ||
        ((w == load4("fals") || w == load4("Fals")) && s[4] == 'e')) { *out = 0; return true; }
  }
  return false;
}

bool strip_field(const char*& s, const char*& e, const Dialect& d, bool* quoted) {
  *quoted = false;
  if (d.trim) {
    while (s < e && *s == ' ') s++;
    while (s < e && e[-1] == ' ') e--;
  }
  if (d.quote && e - s >= 2 && *s == d.quote && e[-1] == d.quote) {
    *quoted = true;
    s++;
    e--;
    return false;
  }
  if (s == e) return d.empty_na;
  return d.na.has(s, (size_t)(e - s));
}

// For typed columns a quoted "NA" or "" counts as missing too.
static inline bool typed_na(const char*& s, const char*& e, const Dialect& d) {
  bool q;
  if (strip_field(s, e, d, &q)) return true;
  if (!q) return s == e;
  return s == e || d.na.has(s, (size_t)(e - s));
}

Type num_type(const Num& n, bool big_char) {
  if (big_char && (n.is_int ? n.i > (int64_t)MAX_EXACT || n.i < -(int64_t)MAX_EXACT : n.whole)) return T_STR;
  if (!n.is_int) return T_DBL;
  return n.i > INT32_MAX || n.i <= INT32_MIN ? T_I64 : T_INT;
}

Type classify(const char* s, const char* e, const Dialect& d) {
  bool q;
  if (strip_field(s, e, d, &q)) return T_NA;
  if (s == e) return q ? T_STR : T_NA;
  if (q && d.na.has(s, (size_t)(e - s))) return T_NA;
  Num n;
  if (parse_num(s, e, d.dec, &n)) {
    if (n.lead_zero) return T_STR;
    return num_type(n, d.big_char);
  }
  int32_t b;
  double x;
  if (parse_bool(s, e, &b)) return T_BOOL;
  if (parse_date(s, e, &x)) return T_DATE;
  if (parse_dttm(s, e, &x)) return T_DTTM;
  return T_STR;
}

int slow_int(const char* s, const char* e, const Dialect& d, bool lz_ok, int32_t* out) {
  if (typed_na(s, e, d)) { *out = NA.i; return 0; }
  Num n;
  if (!parse_num(s, e, d.dec, &n) || !n.is_int || (n.lead_zero && !lz_ok)) return 1;
  if (n.i > INT32_MAX || n.i <= INT32_MIN) return 1;
  *out = (int32_t)n.i;
  return 0;
}

int slow_dbl(const char* s, const char* e, const Dialect& d, bool lz_ok, double* out) {
  if (typed_na(s, e, d)) { *out = NA.d; return 0; }
  Num n;
  if (!parse_num(s, e, d.dec, &n) || (n.lead_zero && !lz_ok)) return 1;
  *out = n.d;
  return 0;
}

int slow_i64(const char* s, const char* e, const Dialect& d, bool lz_ok, int64_t* out) {
  if (typed_na(s, e, d)) { *out = INT64_MIN; return 0; }
  Num n;
  if (!parse_num(s, e, d.dec, &n) || !n.is_int || (n.lead_zero && !lz_ok)) return 1;
  *out = n.i;
  return 0;
}

}  // namespace rf
