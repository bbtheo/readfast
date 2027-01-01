// JSON: one object per line, an array of objects, or objects one after another.
// Each object is a row and each key a column. Nested values are kept as JSON text.
#include "engine.h"
#include <algorithm>

namespace rf {

static inline bool ws(char c) { return c == ' ' || c == '\n' || c == '\t' || c == '\r'; }
static inline const char* skip_ws(const char* p) { while (ws(*p)) p++; return p; }

// First " or \ at or after p. The buffer padding stops it: callers check against the end.
static inline const char* quote_or_escape(const char* p, const char* e) {
  const uint64_t L = 0x0101010101010101ULL, H = 0x8080808080808080ULL;
  for (; p < e; p += 8) {
    uint64_t x = load8(p), a = x ^ (L * '"'), b = x ^ (L * '\\');
    uint64_t m = (((a - L) & ~a) | ((b - L) & ~b)) & H;
    if (m) return p + (__builtin_ctzll(m) >> 3);
  }
  return e;
}

// p is just past the opening quote. Returns the closing quote, or e if there is none.
static inline const char* string_end(const char* p, const char* e) {
  for (;;) {
    p = quote_or_escape(p, e);
    if (p >= e) return e;
    if (*p == '"') return p;
    p += 2;
  }
}

// Past the end of the value at p, or nullptr if it is cut off at e.
static const char* skip_value(const char* p, const char* e) {
  if (p >= e) return nullptr;
  if (*p == '"') {
    p = string_end(p + 1, e);
    return p < e ? p + 1 : nullptr;
  }
  if (*p != '{' && *p != '[') {
    while (p < e && *p != ',' && *p != '}' && *p != ']' && !ws(*p)) p++;
    return p;
  }
  size_t depth = 0;
  while (p < e) {
    char c = *p;
    if (c == '"') { p = string_end(p + 1, e); if (p >= e) return nullptr; }
    else if (c == '{' || c == '[') depth++;
    else if ((c == '}' || c == ']') && --depth == 0) return p + 1;
    p++;
  }
  return nullptr;
}

static int hex4(const char* p, const char* e) {
  if (e - p < 4) return -1;
  int v = 0;
  for (int i = 0; i < 4; i++) {
    char c = p[i];
    int x = c >= '0' && c <= '9' ? c - '0' : (c | 0x20) >= 'a' && (c | 0x20) <= 'f' ? (c | 0x20) - 'a' + 10 : -1;
    if (x < 0) return -1;
    v = v * 16 + x;
  }
  return v;
}

// What the bytes 0x80 to 0x9F stand for in a latin1 file.
static const uint16_t CP1252[32] = {0x20AC, 0x81, 0x201A, 0x192, 0x201E, 0x2026, 0x2020, 0x2021, 0x2C6, 0x2030, 0x160, 0x2039, 0x152, 0x8D, 0x17D, 0x8F,
                             0x90, 0x2018, 0x2019, 0x201C, 0x201D, 0x2022, 0x2013, 0x2014, 0x2DC, 0x2122, 0x161, 0x203A, 0x153, 0x9D, 0x17E, 0x178};

// Messages with names from a latin1 file, for R in UTF-8.
std::string utf8(const std::string& x, bool latin1) {
  if (!latin1) return x;
  std::string y;
  for (char k : x) {
    uint32_t c = (unsigned char)k;
    if (c >= 0x80 && c < 0xA0) c = CP1252[c - 0x80];
    if (c < 0x80) y += (char)c;
    else if (c < 0x800) { y += (char)(0xC0 | c >> 6); y += (char)(0x80 | (c & 63)); }
    else { y += (char)(0xE0 | c >> 12); y += (char)(0x80 | (c >> 6 & 63)); y += (char)(0x80 | (c & 63)); }
  }
  return y;
}
// Never longer than the text it came from.
char* unescape(const char* p, const char* e, char* out, bool latin1) {
  while (p < e) {
    const uint64_t x = load8(p) ^ 0x5c5c5c5c5c5c5c5cULL, m = (x - 0x0101010101010101ULL) & ~x & 0x8080808080808080ULL;
    size_t n = m ? (size_t)__builtin_ctzll(m) >> 3 : 8;   // characters in front of a backslash
    n = std::min(n, (size_t)(e - p));
    memcpy(out, p, 8);
    p += n; out += n;
    if (!m || p >= e) continue;
    if (p + 1 >= e) { *out++ = *p++; continue; }
    char c = p[1];
    p += 2;
    switch (c) {
      case 'n': *out++ = '\n'; break;
      case 't': *out++ = '\t'; break;
      case 'r': *out++ = '\r'; break;
      case 'b': *out++ = '\b'; break;
      case 'f': *out++ = '\f'; break;
      case 'u': {
        const char* from = p - 2;
        int u = hex4(p, e);
        if (u < 0) { *out++ = '\\'; *out++ = 'u'; break; }
        p += 4;
        uint32_t x = (uint32_t)u;
        if (x >= 0xD800 && x < 0xDC00 && e - p >= 6 && p[0] == '\\' && p[1] == 'u') {
          int lo = hex4(p + 2, e);
          if (lo >= 0xDC00 && lo < 0xE000) { x = 0x10000 + ((x - 0xD800) << 10) + (uint32_t)(lo - 0xDC00); p += 6; }
        }
        if (x >= 0xD800 && x < 0xE000) x = 0xFFFD;   // half of a pair
        if (x == 0) break;                           // R strings cannot hold NUL
        if (x < 0x80) *out++ = (char)x;
        else if (latin1) {
          const uint16_t* k = std::find(CP1252, CP1252 + 32, x);
          if (x >= 0xA0 && x < 0x100) *out++ = (char)x;
          else if (k < CP1252 + 32) *out++ = (char)(0x80 + (k - CP1252));
          else for (int k = 0; from < p; k++) { *out++ = k % 6 > 1 ? (char)(*from | 0x20) : *from; from++; }   // stays an escape, in small letters
        }
        else if (x < 0x800) { *out++ = (char)(0xC0 | x >> 6); *out++ = (char)(0x80 | (x & 63)); }
        else if (x < 0x10000) { *out++ = (char)(0xE0 | x >> 12); *out++ = (char)(0x80 | (x >> 6 & 63)); *out++ = (char)(0x80 | (x & 63)); }
        else { *out++ = (char)(0xF0 | x >> 18); *out++ = (char)(0x80 | (x >> 12 & 63)); *out++ = (char)(0x80 | (x >> 6 & 63)); *out++ = (char)(0x80 | (x & 63)); }
        break;
      }
      default: *out++ = c;   // \" \\ \/
    }
  }
  return out;
}

bool Engine::detect_json(const char* p, size_t n, bool eof, File* f) {
  const char *e = p + n, *s = skip_ws(p);
  const bool asked = json();
  if (s >= e) {
    if (!eof && asked) return false;
    if (asked) { f->start = f->size; f->format = F_NDJSON; }
    return true;
  }
  if (*s == '[') {
    const char* t = skip_ws(s + 1);
    if (*t != '{' && *t != ']') {
      if (asked) throw Error{"Only JSON made of objects can become a data frame: one object per line, or an array of objects."};
      return true;
    }
    f->start += (uint64_t)(s + 1 - p);
    f->format = F_JSON;
    f->array = true;
  } else if (*s == '{') {
    const char* t = skip_ws(s + 1);
    if (*t != '"' && *t != '}' && !asked) return true;
    const char* nl = (const char*)memchr(s, '\n', (size_t)(e - s));
    const char* z = skip_value(s, e);
    if (!z && !nl && !eof) return false;
    f->start += (uint64_t)(s - p);
    // One object per line, unless the first one spans lines or shares its line.
    bool lines = z && (!nl || z <= nl);
    if (lines) for (const char* q = z; q < e && *q != '\n'; q++) lines &= ws(*q);
    f->format = lines ? F_NDJSON : F_JSON;
  } else {
    if (asked) throw Error{"This does not look like JSON: it should start with { or [."};
    return true;
  }
  return true;
}

// ---- finding the records ----
namespace {
const int LEVELS = 1024;
struct Level { uint32_t n, first, last; };
struct Scan {
  bool in_string, odd;
  int delta, lo;               // change of depth; lowest relative depth with an object
  std::vector<Level> level;    // objects opened at relative depth lo + k
};
}

// from: depth at p, if known. Objects at a depth of LEVELS or more are not noted.
static void scan(const char* p, size_t len, bool in_string, bool esc, Scan* o, int from = 0) {
  Level lv[(size_t)LEVELS * 2] = {};
  int depth = from, lo = LEVELS, hi = -LEVELS;
  uint64_t in = in_string ? ~(uint64_t)0 : 0, carry = esc, m[32][4];
  for (size_t b = 0; b < len; b += sizeof m / 4 / 8 * 64) {
    size_t blocks = std::min<size_t>(32, (len - b + 63) / 64);
    K->marks(p + b, blocks, m);
    for (size_t i = 0; i < blocks; i++) {
      size_t at = b + 64 * i;
      uint64_t valid = len - at >= 64 ? ~(uint64_t)0 : ((uint64_t)1 << (len - at)) - 1;
      uint64_t x = m[i][0] & ~escaped(m[i][1] & valid, &carry) & valid;
      x ^= x << 1; x ^= x << 2; x ^= x << 4; x ^= x << 8; x ^= x << 16; x ^= x << 32;
      x ^= in;
      in = (uint64_t)((int64_t)x >> 63);
      uint64_t open = m[i][2] & ~x & valid, ops = open | (m[i][3] & ~x & valid);
      while (ops) {
        int k = __builtin_ctzll(ops);
        ops &= ops - 1;
        if (!(open >> k & 1)) { depth--; continue; }
        if (p[at + (size_t)k] == '{' && depth > -LEVELS && depth < LEVELS) {
          Level& l = lv[(size_t)(depth + LEVELS)];
          if (!l.n++) l.first = (uint32_t)(at + (size_t)k);
          l.last = (uint32_t)(at + (size_t)k);
          lo = std::min(lo, depth);
          hi = std::max(hi, depth);
        }
        depth++;
      }
    }
  }
  o->in_string = in_string;
  o->odd = (in != 0) != in_string;
  o->delta = depth - from;
  o->lo = lo - from;
  o->level.clear();
  if (lo <= hi) o->level.assign(lv + lo + LEVELS, lv + hi + LEVELS + 1);
}

// Whether the chunk probably starts inside a string, judged by what surrounds its first quote.
static bool guess_inside(const char* p, size_t len) {
  size_t i = 0;
  while (i < len && (p[i] != '"' || p[(ptrdiff_t)i - 1] == '\\')) i++;
  if (i >= len) return false;
  size_t k = i + 1;
  while (k < len && ws(p[k])) k++;
  if (k < len && (p[k] == ':' || p[k] == '}' || p[k] == ']')) return true;
  if (k < len && p[k] == ',') { k++; while (k < len && ws(p[k])) k++; return k < len && (p[k] == '"' || p[k] == '{' || p[k] == '['
      || p[k] == '-' || (p[k] >= '0' && p[k] <= '9') || p[k] == 'n' || p[k] == 't' || p[k] == 'f'); }
  return false;
}

// How many of the lines that start in the first len bytes have nothing but white space. Empty
// lines do not count: K->count() has left those out.
static size_t blank_lines(Buf& b, const Source& s, size_t len) {
  size_t n = 0, i = 0;
  auto next = [&](size_t k) {   // start of the line after the one with byte k
    const char* q = (const char*)memchr(b.p + k, '\n', len - k);
    return q ? (size_t)(q - b.p) + 1 : len;
  };
  for (i = b.p[-1] == '\n' ? 0 : next(0); i < len; i = i < len ? next(i) : i) {
    size_t k = i;
    for (;; k++) {
      if (k >= b.avail && !b.eof) b.more(s, b.avail + 16384, '\n');   // a very long run of blanks
      if (b.p[k] != ' ' && b.p[k] != '\t' && b.p[k] != '\r') break;
    }
    n += b.p[k] == '\n' && k > i && !(k == i + 1 && b.p[i] == '\r');
    i = k;
  }
  return n;
}

void Engine::count_json() {
  const size_t C = opt.chunk, n = chunks.size();
  std::vector<Count> cnt(n);
  std::vector<Scan> sc;
  std::vector<char> esc(n);
  for (const File& f : files) if (f.format == F_JSON) { sc.resize(n); break; }
  const auto look = [&](Worker& w, size_t i) {
    const Chunk& c = chunks[i];
    const File& f = files[c.file];
    const Source& s = open(w, c.file);
    w.buf.load(s, c.off, C + 64, f.start, '\n');
    const char* p = w.buf.p;
    const size_t len = std::min(C, w.buf.avail);
    const bool lines = f.format == F_NDJSON;
    if (lines) K->count(p, len, d, true, &cnt[i]);
    if (lines ? cnt[i].nul : memchr(p, 0, len) != nullptr)
      throw Error{format("There is a NUL byte near byte %llu.", (unsigned long long)c.off)};
    if (lines) {
      if (cnt[i].indent) cnt[i].rows[0] -= blank_lines(w.buf, s, len);
      return;
    }
    size_t back = (size_t)std::min<uint64_t>(LEAD, c.off - f.start), k = 0;
    while (k < back && p[-1 - (ptrdiff_t)k] == '\\') k++;
    if (k == LEAD) {   // a very long run of backslashes
      char x;
      for (uint64_t at = c.off - k; at > f.start; at--, k++) { s.read(at - 1, &x, 1); if (x != '\\') break; }
    }
    esc[i] = k & 1;
    scan(p, len, c.off > f.start && guess_inside(p, len), esc[i], &sc[i]);
  };
  bool in = false;
  int64_t depth = 0;
  Worker w;
  uint64_t rows = 0;
  size_t i = 0;
  while (i < n && rows < opt.n_max) {
    const size_t b0 = i, b1 = batch_end(i, rows);
    each_chunk(b0, b1, look);
    for (; i < b1; i++) {
      Chunk& c = chunks[i];
      const File& f = files[c.file];
      if (f.format == F_NDJSON) { rows += c.total = (uint32_t)cnt[i].rows[0]; continue; }
      named(c.file, [&] {
        if (c.off == f.start) { in = false; depth = 0; }
        if (sc[i].in_string != in || depth >= LEVELS) {   // guessed wrong, or too deep to note what follows
          w.buf.load(open(w, c.file), c.off, C + 64, f.start, '\n');
          scan(w.buf.p, std::min(C, w.buf.avail), in, esc[i], &sc[i], (int)depth);
        }
        int64_t k = -depth - sc[i].lo;
        if (k >= 0 && k < (int64_t)sc[i].level.size()) {
          const Level& l = sc[i].level[(size_t)k];
          rows += c.total = l.n;
          c.first = l.first;
          c.last = l.last;
        }
        depth += sc[i].delta;
        in ^= sc[i].odd;
        if (i + 1 == f.chunk0 + f.nchunk && (in || depth > (f.array ? -1 : 0)))
          throw Error{"The JSON is incomplete: the file ends inside a value."};
      });
    }
  }
  chunks.resize(i);
  number_rows();
}

// Loads a chunk so that every record starting in it is complete. Returns the first one, and
// in *stop the end of the last one.
const char* Engine::load_records(Worker& w, const Chunk& c, size_t span, const char** stop) {
  const Source& src = open(w, c.file);
  const File& f = files[c.file];
  size_t ce = (size_t)std::min<uint64_t>(span, src.size - c.off);
  w.buf.load(src, c.off, ce + 16384, f.start, '\n');
  for (;;) {
    const char *p = w.buf.p, *e = p + w.buf.avail;
    const char* z = f.format == F_NDJSON ? (const char*)memchr(p + ce - 1, '\n', (size_t)(e - p) - ce + 1)
                                         : skip_value(p + c.last, e);
    if (stop) *stop = z ? z : e;
    if (z || w.buf.eof) break;
    w.buf.more(src, w.buf.avail + 16384, '\n');
    if (w.buf.avail > 0x7fffff00u) throw Error{"A single JSON record is larger than 2 GB."};
  }
  const char* p = w.buf.p;
  if (f.format == F_JSON) return p + c.first;
  if (p[-1] != '\n') p = (const char*)memchr(p, '\n', w.buf.avail) + 1;
  return p;
}

// ---- schema ----
int Engine::json_column(const std::string& raw, bool add) {
  auto it = keys_.find(raw);
  if (it != keys_.end()) return it->second;
  const std::string padded = raw + std::string(8, '\0');
  std::string name(raw.size() + 8, '\0');
  name.resize((size_t)(unescape(padded.data(), padded.data() + raw.size(), &name[0], opt.latin1) - name.data()));
  auto known = names_.find(name);   // perhaps by another spelling
  const int j = known == names_.end() ? (int)cols.size() : known->second;
  if (known == names_.end()) {
    if (!add) return -1;
    names_[name] = j;
    cols.emplace_back();
    cols.back().name = name;
    if (all_type != T_NA) { cols.back().type = all_type; cols.back().forced = true; }
    quoted_.push_back(raw + "\"" + std::string(16, '\0'));
  }
  keys_[raw] = j;
  return j;
}

namespace {
enum Kind : uint8_t { J_NULL, J_TRUE, J_FALSE, J_NUM, J_STRING, J_NESTED };
struct Value { Kind kind; const char *s, *e; };
}

static std::string excerpt(const char* p, const char* e) {
  std::string x(p, std::min<size_t>(30, (size_t)std::max<ptrdiff_t>(0, e - p)));
  for (char& c : x) if ((unsigned char)c < 32) c = ' ';
  size_t i = 0;
  while (i < x.size()) {   // to the first byte that is not UTF-8
    const unsigned char c = (unsigned char)x[i];
    size_t n = c < 0x80 ? 1 : c < 0xC2 ? 9 : c < 0xE0 ? 2 : c < 0xF0 ? 3 : c < 0xF5 ? 4 : 9, k = 1;
    while (k < n && i + k < x.size() && ((unsigned char)x[i + k] & 0xC0) == 0x80) k++;
    if (k < n && i + k == x.size() && n < 9) { x.resize(i); break; }   // cut in the middle of a character
    if (k < n) return utf8(x, true);
    i += n;
  }
  return x;
}
[[noreturn]] static void bad_json(uint64_t row, const char* p, const char* e) {
  throw Error{format("Invalid JSON in record %llu near: %s", (unsigned long long)(row + 1), excerpt(p, e).c_str())};
}

// Reads the value at p and returns the position after it.
static inline const char* value(const char* p, const char* e, uint64_t row, Value* v) {
  char c = *p;
  if (c == '"') {
    v->kind = J_STRING;
    v->s = p + 1;
    v->e = string_end(p + 1, e);
    if (v->e >= e) bad_json(row, p, e);
    return v->e + 1;
  }
  v->s = p;
  if (c == '-' || (unsigned char)(c - '0') < 10) {
    v->kind = J_NUM;
    for (p++; (unsigned char)(*p - '0') < 10 || *p == '.' || (*p | 0x20) == 'e' || *p == '-' || *p == '+';) p++;
    v->e = p;
    return p;
  }
  if (c == '{' || c == '[') {
    v->kind = J_NESTED;
    p = skip_value(p, e);
    if (!p) bad_json(row, v->s, e);
    v->e = p;
    return p;
  }
  if (load4(p) == load4("null")) { v->kind = J_NULL; v->e = p + 4; return p + 4; }
  if (load4(p) == load4("true")) { v->kind = J_TRUE; v->e = p + 4; return p + 4; }
  if (load4(p) == load4("fals") && p[4] == 'e') { v->kind = J_FALSE; v->e = p + 5; return p + 5; }
  bad_json(row, p, e);
}

// T_SKIP: not a number, but it started like one.
static Type kind_type(const Value& v, bool big_char) {
  Num n;
  double x;
  switch (v.kind) {
    case J_NULL: return T_NA;
    case J_TRUE: case J_FALSE: return T_BOOL;
    case J_NUM:
      if (!parse_num(v.s, v.e, '.', &n)) return T_SKIP;
      return num_type(n, big_char);
    case J_STRING:
      if (parse_date(v.s, v.e, &x)) return T_DATE;
      if (parse_dttm(v.s, v.e, &x)) return T_DTTM;
      return T_STR;
    default: return T_STR;
  }
}

// Calls f(key start, key end, value) for every member of the object at p.
template <class F> static const char* members(const char* p, const char* e, uint64_t row, F f) {
  p = skip_ws(p);
  if (*p != '{') bad_json(row, p, e);
  p = skip_ws(p + 1);
  if (*p == '}') return p + 1;
  for (;;) {
    if (*p != '"') bad_json(row, p, e);
    const char *k = p + 1, *z = string_end(k, e);
    if (z >= e) bad_json(row, p, e);
    p = skip_ws(z + 1);
    if (*p != ':') bad_json(row, p, e);
    Value v;
    p = value(skip_ws(p + 1), e, row, &v);
    f(k, z, v);
    p = skip_ws(p);
    if (*p == ',') { p = skip_ws(p + 1); continue; }
    if (*p == '}') return p + 1;
    bad_json(row, p, e);
  }
}

static inline const char* next_record(const char* p, bool lines) {
  while (ws(*p) || (!lines && (*p == ',' || *p == ']' || *p == '['))) p++;
  return p;
}
// With one record per line, rows were counted by lines, so nothing may follow the record.
static inline void end_of_line(const char* p, const char* e, uint64_t row) {
  if (*p == ',') p++;
  while (ws(*p) && *p != '\n') p++;
  if (*p != '\n') bad_json(row, p, e);
}

void Engine::infer_json() {
  const size_t n = chunks.size(), m = std::min<size_t>(n, 48);
  Worker w;
  for (size_t k = 0; k < m; k++) {
    const Chunk& c = chunks[n <= m ? k : k * (n - 1) / (m - 1)];
    if (!c.nrow) continue;
    named(c.file, [&] {
      const uint64_t row0 = c.row0 - files[c.file].row0;
      const bool lines = files[c.file].format == F_NDJSON;
      const char* p = load_records(w, c, opt.chunk);
      const char* e = w.buf.p + w.buf.avail;
      uint32_t rows = n <= 8 || !k ? c.nrow : std::min(c.nrow, 100u);
      for (uint32_t r = 0; r < rows; r++) {
        p = members(next_record(p, lines), e, row0 + r, [&](const char* a, const char* z, const Value& v) {
          Col& q = cols[(size_t)json_column(std::string(a, z))];
          const Type t = kind_type(v, d.big_char);
          if (t == T_SKIP) bad_json(row0 + r, v.s, e);
          q.widen(t);
          if (v.kind != J_NULL && r < 400) q.saw(hash_bytes(v.s, (size_t)(v.e - v.s)), k);
        });
        if (lines) { end_of_line(p, e, row0 + r); p += *p == ','; }
      }
    });
  }
}

bool Engine::merge_extra() {
  bool again = false;
  std::vector<std::pair<uint64_t, std::string>> found;
  std::unordered_map<std::string, Type> type;
  for (auto& w : workers_)
    for (auto& x : w->extra) {
      auto it = type.find(x.first);
      if (it == type.end()) type[x.first] = x.second.type;
      else it->second = join(it->second, x.second.type);
      found.emplace_back(x.second.row, x.first);
    }
  std::sort(found.begin(), found.end());
  for (auto& f : found) {
    if (keys_.count(f.second)) continue;
    const int j = json_column(f.second, extend);
    if (j < 0) continue;   // nobody wants it
    Col& c = cols[(size_t)j];
    if (c.type == T_SKIP) { c.active = false; continue; }
    if (!c.forced) c.type = join(c.type, type[f.second]);
    c.active = again = true;
    c.dest = nullptr;    // the vector of an earlier pass is gone
    c.inexact = false;
    c.nbad = 0;
    c.bad_row = UINT64_MAX;
  }
  return again;
}

// ---- reading ----
// What a number may consist of. Whether it is one is seen when it is converted.
static inline bool number_like(const char* p, const char* e) {
  while (p < e && ((unsigned char)(*p - '0') < 10 || *p == '.' || (*p | 0x20) == 'e' || *p == '-' || *p == '+')) p++;
  return p == e;
}

void Engine::index_keys(Worker& w) {
  if (w.nkeys == keys_.size() && w.names.size() == cols.size() + 1) return;
  size_t n = 16;
  while (n < 2 * keys_.size()) n *= 2;
  w.keys.assign(n, Worker::Key{0, nullptr, 0});
  for (auto& k : keys_) {
    const std::string padded = k.first + std::string(8, '\0');
    const uint64_t h = hash_bytes(padded.data(), k.first.size());
    size_t i = (size_t)h & (n - 1);
    while (w.keys[i].raw) i = (i + 1) & (n - 1);
    w.keys[i] = Worker::Key{h, &k.first, (uint32_t)k.second};
  }
  w.nkeys = keys_.size();
  w.names.assign(1, Worker::Name());
  w.names[0].follow = 1;
  for (size_t j = 0; j < cols.size(); j++) {
    const char* k = quoted_[j].data();
    const uint32_t n = (uint32_t)quoted_[j].size() - 16, back = n > 8 ? n - 8 : 0;
    const uint64_t mask = n < 8 ? ((uint64_t)1 << 8 * n) - 1 : ~(uint64_t)0;
    w.names.push_back(Worker::Name{load8(k) & mask, load8(k + back) & mask, mask, n, back, k, (uint32_t)j + 2});
  }
}

// The records are walked from one quote, comma or bracket to the next. That gives the place of
// every value; the values themselves are then converted column by column, some rows at a time.
void Engine::read_json(Worker& w, const Chunk& c) {
  const char* stop;
  const char* p = load_records(w, c, opt.chunk, &stop);
  const char* const buf = w.buf.p;
  const bool lines = files[c.file].format == F_NDJSON;
  const char* e = buf + w.buf.avail;
  const size_t nc = cols.size(), len = (size_t)std::max<ptrdiff_t>(0, stop - p);
  if (w.ntokens < len + 84) w.tokens.reset(new uint32_t[w.ntokens = len + 84]);   // one per byte at most
  bool backslash = false;
  const uint32_t* t = w.tokens.get();
  uint32_t* z = K->tokens(p, len, (uint32_t)(p - buf), &backslash, w.tokens.get());
  for (int k = 0; k < 4; k++) z[k] = (uint32_t)w.buf.avail;
  index_keys(w);

  // Row i of the current rows of a column is at at[2i] + 1 up to at[2i + 1]: {0, 1} if there is
  // no value, {1, 2} for null. In front of a string is its quote.
  const uint32_t rows = std::min<uint32_t>(c.nrow, (uint32_t)std::max<size_t>(16, std::min<size_t>(256, 8192 / (nc + 1)) & ~(size_t)3));
  const size_t stride = 2 * rows + 16;   // not a power of two, which would leave most of the cache unused
  if (w.at.size() < (nc + 1) * stride) w.at.resize((nc + 1) * stride);
  struct Slot { Type type, cur; bool active, forced, number, any, odd; uint8_t fits; char* dest; uint32_t* at; };
  std::vector<Slot> slot(nc);
  size_t used = 1;   // the first is for columns nobody wants
  for (size_t j = 0; j < nc; j++) {
    Col& k = cols[j];
    const bool number = k.type >= T_INT && k.type <= T_DBL, time = k.type == T_DATE || k.type == T_DTTM;
    const int fits = !k.active || k.type == T_STR ? 255 : 1 << J_NULL | (number ? 1 << J_NUM : time ? 1 << J_STRING : k.type == T_BOOL ? 1 << J_TRUE | 1 << J_FALSE : 0) | (k.forced ? 1 << J_STRING : 0);
    slot[j] = Slot{k.type, (Type)k.cur.load(), k.active, k.forced, k.active && number, false, false, (uint8_t)fits, nullptr, w.at.data()};
    if (!k.active) continue;
    slot[j].at = w.at.data() + stride * used++;
    if (k.type == T_STR) w.str[j].begin(k.dict.get(), k.lazy.get(), c.row0, c.nrow);
    else slot[j].dest = (char*)k.dest + c.row0 * (k.type <= T_INT ? 4 : 8);
  }
  auto clear = [&](uint32_t* at) { for (uint32_t i = 0; i < 2 * rows; i += 2) { at[i] = 0; at[i + 1] = 1; } };
  for (size_t j = 0; j < used; j++) clear(w.at.data() + stride * j);
  Dialect dj = d;
  dj.empty_na = true;

  auto set_na = [&](const Slot& s, uint32_t r) {
    if (s.type <= T_INT) ((int32_t*)s.dest)[r] = NA.i;
    else if (s.type == T_I64 && (opt.big == BIG_INT64 || s.forced)) { int64_t v = INT64_MIN; memcpy(s.dest + 8 * (size_t)r, &v, 8); }
    else ((double*)s.dest)[r] = NA.d;
  };
  // As many of the n values from row r on as fit the type.
  auto convert = [&](size_t j, const uint32_t* at, uint32_t r, uint32_t n) -> uint32_t {
    const Slot& s = slot[j];
    const uint32_t* ix = at + 1;
    int32_t* di = (int32_t*)s.dest + r;
    double* dd = (double*)s.dest + r;
    switch (s.type) {
      case T_INT: return (uint32_t)K->ints(buf, ix, 2, n, false, dj, s.forced, di);
      case T_DBL:
        n = (uint32_t)K->dbls(buf, ix, 2, n, false, dj, s.forced, dd);
        if (!big_whole) return n;
        big_whole = false;
        if (s.forced) return n;
        if (!d.big_char) { cols[j].inexact = true; return n; }
        for (uint32_t i = 0; i < n; i++) {   // such numbers make the column text
          if (!(dd[i] >= (double)MAX_EXACT || dd[i] <= -(double)MAX_EXACT)) continue;
          Num x;
          if (parse_num(buf + at[2 * i] + 1, buf + at[2 * i + 1], '.', &x) && num_type(x, true) == T_STR) return i;
        }
        return n;
      case T_DATE: case T_DTTM: return (uint32_t)K->times(buf, ix, 2, n, false, dj, s.type == T_DTTM, dd);
      case T_I64: {
        const bool raw = opt.big == BIG_INT64 || s.forced;
        w.scratch.resize(std::max<size_t>(w.scratch.size(), n));
        int64_t* x = raw ? (int64_t*)dd : (int64_t*)w.scratch.data();
        n = (uint32_t)K->i64s(buf, ix, 2, n, false, dj, s.forced, x);
        if (raw) return n;
        for (uint32_t i = 0; i < n; i++) {
          if (x[i] == INT64_MIN) { dd[i] = NA.d; continue; }
          if (x[i] > (int64_t)MAX_EXACT || x[i] < -(int64_t)MAX_EXACT) {
            if (opt.big == BIG_CHAR) return i;
            if (!cols[j].inexact) cols[j].inexact = true;
          }
          dd[i] = (double)x[i];
        }
        return n;
      }
      case T_BOOL:
        for (uint32_t i = 0; i < n; i++, at += 2) {
          const char *a = buf + at[0] + 1, *b = buf + at[1];
          if (at[1] <= 2) di[i] = NA.i;
          else if (buf[at[0]] != '"') di[i] = *a == 't';
          else if (!parse_bool(a, b, di + i)) return i;
        }
        return n;
      default:   // T_NA
        for (uint32_t i = 0; i < n; i++) di[i] = NA.i;
        return n;
    }
  };
  // The first m rows from row r0 of the chunk on.
  auto flush = [&](uint32_t r0, uint32_t m) {
    uint64_t bad_row = UINT64_MAX;
    const char* bad = nullptr;
    for (size_t j = 0; j < nc; j++) {
      Slot& s = slot[j];
      if (!s.active) continue;
      if (s.type == T_STR) w.str[j].push(buf, s.at, m, backslash, opt.latin1);
      else if (!s.any) for (uint32_t i = 0; i < m; i++) set_na(s, r0 + i);
      else for (uint32_t i = 0; i < m; i++) {
        const uint32_t* at = s.at + 2 * (size_t)i;
        const bool wide = s.cur != s.type && !s.forced;   // already known to need another pass
        if (wide && s.cur == T_STR) break;
        if (!wide && !s.odd && (i += convert(j, at, r0 + i, m - i)) >= m) break;
        at = s.at + 2 * (size_t)i;
        Value v;
        v.s = buf + at[0] + 1; v.e = buf + at[1];
        const char x = *v.s;
        v.kind = at[1] <= 2 ? J_NULL : v.s[-1] == '"' ? J_STRING : x == 't' ? J_TRUE : x == 'f' ? J_FALSE : x == '{' || x == '[' ? J_NESTED : J_NUM;
        if (v.kind == J_NUM && !number_like(v.s, v.e)) { if (i < bad_row) { bad_row = i; bad = v.s; } break; }
        const bool no_time = v.kind == J_STRING && v.s == v.e && s.type >= T_DATE;   // convert() would take "" as missing
        if (!wide && s.odd && (s.fits >> v.kind & 1) && !no_time && convert(j, at, r0 + i, 1)) continue;
        const uint64_t all = c.row0 + r0 + i;
        if (s.forced) {
          Col& q = cols[j];
          set_na(s, r0 + i);
          q.nbad++;
          uint64_t was = q.bad_row;
          while (all < was && !q.bad_row.compare_exchange_weak(was, all)) {}
          continue;
        }
        const Type k = kind_type(v, d.big_char);
        if (k == T_SKIP) { if (i < bad_row) { bad_row = i; bad = v.s; } break; }
        const Type u = join(s.cur, k);
        s.cur = u == s.type && !wide ? T_STR : u;
      }
      if (s.any) clear(s.at);
      s.any = s.odd = false;
    }
    if (bad) bad_json(c.row0 + r0 + bad_row - files[c.file].row0, bad, e);
  };

  // Walks over one record and notes where its values are. False if something is wrong, at *bad.
  Worker::Name* const names = w.names.data();
  auto walk = [&](const char*& p, const uint32_t*& tok, uint32_t i, uint64_t all, const char** bad) -> bool {
    const uint32_t* t = tok;
    const char* q = skip_ws(p + 1);
    if (*q == '}') { p = q + 1; tok = t + 1; return true; }
    for (Worker::Name* name = names;;) {
      if (*q != '"') { *bad = q; return false; }
      const char *k = q + 1, *key_end = k;
      size_t j = name->follow;   // 1 + the column; later 0 if there is none
      const Worker::Name* x = names + (j <= nc ? j : 0);
      if (__builtin_expect(j > nc || (((load8(k) ^ x->first) | (load8(k + x->back) ^ x->last)) & x->mask) || (x->n > 16 && memcmp(k + 8, x->text + 8, x->n - 16)), 0)) {
        const size_t n = (size_t)(buf + *t - k), most = w.keys.size() - 1;
        const uint64_t h = hash_bytes(k, n);
        j = 0;
        for (size_t y = (size_t)h & most; w.keys[y].raw; y = (y + 1) & most)
          if (w.keys[y].h == h && w.keys[y].raw->size() == n && !memcmp(w.keys[y].raw->data(), k, n)) { j = w.keys[y].col + 1; break; }
        if (j) name->follow = (uint32_t)j;
        key_end = k + n;
        q = key_end + 1;
      } else q = k + x->n;
      t++;
      if (*q != ':') { q = skip_ws(q); if (*q != ':') { *bad = q; return false; } }
      q++;
      if ((unsigned char)*q <= ' ') q = skip_ws(q);

      // The value goes from s to z; next is what should follow it.
      const char *s = q, *z, *next;
      const char c = *q;
      Kind kind;
      Slot* const y = j ? &slot[j - 1] : nullptr;
      bool odd;
      if (c == '"') {
        kind = J_STRING;
        s++;
        z = buf + t[0];
        next = buf + t[1];
        t++;
        odd = s == z;
        if (z + 1 != next && skip_ws(z + 1) != next) { *bad = z + 1; return false; }
      } else if (c == '-' || (unsigned char)(c - '0') < 10) {
        kind = J_NUM;
        z = next = buf + t[0];
        while (ws(z[-1])) z--;
        odd = (unsigned char)(z[-1] - '0') > 9;
        if ((!y || !y->number) && !number_like(s, z)) { *bad = s; return false; }
      } else {
        odd = false;
        if (c == '{' || c == '[') {
          kind = J_NESTED;
          for (size_t depth = 0;; t++) {
            const char b = buf[*t];
            if (b == '{' || b == '[') depth++;
            else if ((b == '}' || b == ']') && --depth == 0) break;
            else if (b == '\\' || *t >= w.buf.avail) { *bad = s; return false; }
          }
          z = buf + *t++ + 1;
        }
        else if (load4(q) == load4("null")) { kind = J_NULL; z = q + 4; }
        else if (load4(q) == load4("true")) { kind = J_TRUE; z = q + 4; }
        else if (load4(q) == load4("fals") && q[4] == 'e') { kind = J_FALSE; z = q + 5; }
        else { *bad = q; return false; }
        next = buf + t[0];
        if (z != next && skip_ws(z) != next) { *bad = z; return false; }
      }

      if (y) {
        name = names + j;
        uint32_t* at = y->at + 2 * (size_t)i;
        if (at[1] == 1) {   // of repeated keys the first counts
          at[0] = kind == J_NULL ? 1 : (uint32_t)(s - buf) - 1;
          at[1] = kind == J_NULL ? 2 : (uint32_t)(z - buf);
          y->any = true;
          y->odd |= odd | !(y->fits >> kind & 1);
        }
      } else if (extend || memchr(k, '\\', (size_t)(key_end - k))) {   // or another spelling of a selected key
        const Type u = kind_type(Value{kind, s, z}, d.big_char);
        if (u == T_SKIP) { *bad = s; return false; }
        auto old = w.extra.emplace(std::string(k, key_end), Worker::Extra{u, all});
        if (!old.second) { old.first->second.type = join(old.first->second.type, u); old.first->second.row = std::min(all, old.first->second.row); }
      }
      q = next + 1;
      t++;
      if (*next == ',') { if (*q != '"') q = skip_ws(q); continue; }
      if (*next != '}') { *bad = next; return false; }
      p = q;
      tok = t;
      return true;
    }
  };

  for (uint32_t r0 = 0; r0 < c.nrow; r0 += rows) {
    const uint32_t m = std::min(rows, c.nrow - r0);
    const char* bad = nullptr;   // where a record goes wrong
    uint32_t i = 0;
    for (; i < m; i++) {
      p = next_record(p, lines);
      if (*p != '{') { bad = p; break; }
      while (buf + *t < p) t++;
      if (buf + *t != p) { bad = p; break; }
      t++;
      if (!walk(p, t, i, c.row0 + r0 + i, &bad)) break;
      if (lines) {
        if (*p == ',') p++;
        while (ws(*p) && *p != '\n') p++;
        if (*p != '\n') { bad = p; break; }
      }
    }
    // The index of a very long record can be four times its size. flush() needs memory as well.
    if (len > (4 << 20) && r0 + m >= c.nrow) { w.tokens.reset(); w.ntokens = 0; }
    flush(r0, i);
    if (bad) bad_json(c.row0 + r0 + i - files[c.file].row0, bad, e);
  }
  for (size_t j = 0; j < nc; j++) {
    if (!slot[j].active) continue;
    if (slot[j].type == T_STR) w.str[j].end();
    else if (!slot[j].forced) cols[j].widen(slot[j].cur);
  }
}

}  // namespace rf
