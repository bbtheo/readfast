// Shared types. No R headers here: worker threads must never touch the R API.
#ifndef READFAST_COMMON_H
#define READFAST_COMMON_H
#include <cstddef>
#include <cstdint>
#include <cstring>

#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ != __ORDER_LITTLE_ENDIAN__
#error "readfast needs a little-endian processor"
#endif

namespace rf {

// Column types, ordered so that join() below stays readable.
enum Type : uint8_t {
  T_NA = 0,   // only missing values seen so far (becomes logical)
  T_BOOL,
  T_INT,      // fits in int32
  T_I64,      // whole number that does not fit in int32
  T_DBL,
  T_DATE,
  T_DTTM,
  T_STR,
  T_SKIP
};

// Smallest type that can hold values of both types.
inline Type join(Type a, Type b) {
  if (a == b || b == T_NA) return a;
  if (a == T_NA) return b;
  if (a >= T_INT && a <= T_DBL && b >= T_INT && b <= T_DBL) return a > b ? a : b;
  if ((a == T_DATE && b == T_DTTM) || (a == T_DTTM && b == T_DATE)) return T_DTTM;
  return T_STR;
}

static const uint64_t MAX_EXACT = (uint64_t)1 << 53;  // largest contiguous integer in a double

inline uint64_t load8(const char* p) { uint64_t x; memcpy(&x, p, 8); return x; }
inline uint32_t load4(const char* p) { uint32_t x; memcpy(&x, p, 4); return x; }
inline uint16_t load2(const char* p) { uint16_t x; memcpy(&x, p, 2); return x; }
__extension__ typedef unsigned __int128 u128;   // without the word, -pedantic warns

// Values the workers need from R, copied once on the main thread.
struct NaVals { int32_t i; double d; };
extern NaVals NA;

bool parse_bool(const char* s, const char* e, int32_t* out);

// Strings that mean "missing".
struct NaSet {
  int n = 0;
  const char* s[32];
  uint32_t len[32];
  uint64_t lenmask = 0;  // bit k set when some NA string has length k (k < 64)
  int nword = 0;
  uint64_t word[32];     // those of at most 7 characters as numbers, for comparison with a whole field
  // Those that can also be read as a number or a date, such as -999, with their values.
  bool value = false;
  int nint = 0, nnum = 0, ndate = 0, ndttm = 0;
  int64_t ints[32];
  double num[32], date[32], dttm[32];
  void read_values(char dec);   // once the decimal mark is known
  bool logical = false;  // one of them could also be read as TRUE or FALSE
  void add(const char* p, char quote = '"') {
    s[n] = p;
    len[n] = (uint32_t)strlen(p);
    if (len[n] < 64) lenmask |= (uint64_t)1 << len[n];
    // A blank or a quote in one of them needs a closer look at how the field is written.
    if (len[n] < 8 && !strchr(p, ' ') && !(quote && strchr(p, quote))) { word[nword] = 0; memcpy(word + nword++, p, len[n]); }
    if (strchr("+-.,0123456789", *p) && strpbrk(p, "0123456789")) value = true;
    int32_t b;
    if (parse_bool(p, p + len[n], &b)) logical = true;
    n++;
  }
  bool has(const char* p, size_t l) const {
    if (l < 64 && !((lenmask >> l) & 1)) return false;
    for (int i = 0; i < n; i++)
      if (len[i] == l && memcmp(s[i], p, l) == 0) return true;
    return false;
  }
};

// Everything a field parser needs to know about the dialect.
struct Dialect {
  char delim = ',';
  char quote = '"';     // '\0' disables quoting
  char dec = '.';
  char eol = '\n';
  bool trim = true;
  bool empty_na = true; // an unquoted empty field is missing
  bool big_char = false;  // whole numbers a double cannot hold exactly become text
  NaSet na;
};

// Per-chunk result of the counting pass, for both possible start states:
// index 0 = chunk starts outside quotes, index 1 = inside.
struct Count {
  uint64_t rows[2];
  bool bad[2];       // quotes in places RFC 4180 does not allow
  bool blank[2];     // blank lines
  bool odd;          // odd number of quotes in the chunk
  bool any_quote, crlf, nul;
  bool indent;       // rows that start with white space (only looked for without quotes)
};

// Result of tally(): rows that start in a piece of text, and whether one is a blank line.
struct Tally {
  uint64_t rows;
  bool blank, eol;           // eol: a line ends in this piece
  uint64_t head, most, tail; // delimiters before the first line end, in the fullest whole line, after the last one
  void add(const Tally& b) { // b comes right behind this piece
    rows += b.rows;
    blank |= b.blank;
    if (!eol) { head += b.head; most = b.most; tail = b.tail; eol = b.eol; }
    else if (!b.eol) tail += b.head;
    else {
      most = b.most > most ? b.most : most;
      most = tail + b.head > most ? tail + b.head : most;
      tail = b.tail;
    }
  }
};

struct Kernels {
  const char* name;
  void (*count)(const char* p, size_t len, const Dialect& d, bool skip_blank, Count* out);
  // Append positions (relative to base) of separators in p[0, len); len % 64 == 0.
  // inq carries the in-quote state (0 or ~0) between calls. Returns new end of `out`.
  uint32_t* (*index)(const char* p, size_t len, uint32_t base, const Dialect& d,
                     bool quotes, uint64_t* inq, uint32_t* out);
  // For text with quotes in odd places. *st is the state of step() in delim.cpp, at p and then
  // behind the last block. index_odd() is like index().
  uint32_t* (*index_odd)(const char* p, size_t len, uint32_t base, const Dialect& d, uint8_t* st,
                         uint32_t* out);
  void (*tally)(const char* p, size_t len, const Dialect& d, bool skip_blank, uint8_t* st, Tally* out);
  // Copies p[0, len) to `to` with doubled quotes made single, and returns the new length. Reads
  // up to 64 bytes behind the end of p and may write as many behind the end of `to`.
  uint32_t (*unescape)(char* to, const char* p, uint32_t len, char quote);
  // Column loops. Field r spans (ix[r*stride - 1], ix[r*stride]). They stop at the first
  // field the fast path and the slow path both reject and return its row, else n.
  size_t (*ints)(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                 const Dialect& d, bool lz_ok, int32_t* out);
  size_t (*dbls)(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                 const Dialect& d, bool lz_ok, double* out);
  // Whole numbers of any size, with INT64_MIN for missing ones.
  size_t (*i64s)(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                 const Dialect& d, bool lz_ok, int64_t* out);
  // Dates, or with `clock` datetimes.
  size_t (*times)(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                  const Dialect& d, bool clock, double* out);
  size_t (*bools)(const char* buf, const uint32_t* ix, size_t stride, size_t n, bool cr,
                  const Dialect& d, bool no_values, int32_t* out);
  // For each 64-byte block: quotes, backslashes, [ or {, ] or }.
  void (*marks)(const char* p, size_t blocks, uint64_t (*out)[4]);
  // Positions, relative to base, of the closing quotes of JSON strings and of commas, brackets
  // and (wrongly) backslashes outside them in p[0, len), which starts outside a string. Returns
  // the end of `out`, which needs room for 16 more.
  uint32_t* (*tokens)(const char* p, size_t len, uint32_t base, bool* backslash, uint32_t* out);
};
extern const Kernels* K;      // best set for this CPU
extern const Kernels kernels_base;
#if defined(__x86_64__) && (defined(__GNUC__) || defined(__clang__))
#define RF_HAVE_AVX2 1
extern const Kernels kernels_avx2;
#endif

// JSON: the characters behind a backslash that counts, given the backslashes among 64 bytes.
static inline uint64_t escaped(uint64_t bs, uint64_t* carry) {
  if (!bs) { uint64_t r = *carry; *carry = 0; return r; }
  const uint64_t even = 0x5555555555555555ULL;
  bs &= ~*carry;
  uint64_t follows = bs << 1 | *carry;
  unsigned long long seq;
  *carry = __builtin_add_overflow((unsigned long long)(bs & ~even & ~follows), (unsigned long long)bs, &seq);
  return (even ^ (uint64_t)(seq << 1)) & follows;
}

// ---- scalar parsing (parse.cpp) ----
struct Num {
  bool is_int;     // no decimal point or exponent, and fits in int64
  bool whole;      // digits only, whatever the size
  bool lead_zero;  // written like 007, which is an identifier rather than a number
  int64_t i;
  double d;
};
extern const double POW10[23];
bool parse_num(const char* s, const char* e, char dec, Num* out);
double make_double(uint64_t m, int64_t exp10, bool neg, bool truncated,
                   const char* s, const char* e, char dec);
bool parse_date(const char* s, const char* e, double* out);
bool parse_dttm(const char* s, const char* e, double* out);

// Strips blanks and surrounding quotes. Returns true when the field is missing.
// *quoted is set when it was quoted.
bool strip_field(const char*& s, const char*& e, const Dialect& d, bool* quoted);
bool is_na(const char* s, const char* e, const Dialect& d);   // whether it is missing in a typed column
Type num_type(const Num& n, bool big_char);
Type classify(const char* s, const char* e, const Dialect& d);

// parse_date() and parse_dttm() may read up to 28 bytes from s, whatever e is.
// Slow paths for the column loops: 0 = value (or NA) stored, 1 = not this type.
int slow_bool(const char* s, const char* e, const Dialect& d, bool no_values, int32_t* out);
int slow_int(const char* s, const char* e, const Dialect& d, bool lz_ok, int32_t* out);
int slow_dbl(const char* s, const char* e, const Dialect& d, bool lz_ok, double* out);
// Set by dbls() when it meets a whole number above 2^53.
// Whoever calls dbls() looks at it and sets it back to false.
extern thread_local bool big_whole;
int slow_i64(const char* s, const char* e, const Dialect& d, bool lz_ok, int64_t* out);
int slow_time(const char* s, const char* e, const Dialect& d, bool clock, double* out);

}  // namespace rf
#endif
