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
static inline const char* string_end(const char* p, const char* e, bool* esc) {
  *esc = false;
  for (;;) {
    p = quote_or_escape(p, e);
    if (p >= e) return e;
    if (*p == '"') return p;
    *esc = true;
    p += 2;
  }
}

// Past the end of the value at p, or nullptr if it is cut off at e.
static const char* skip_value(const char* p, const char* e) {
  bool esc;
  if (p >= e) return nullptr;
  if (*p == '"') {
    p = string_end(p + 1, e, &esc);
    return p < e ? p + 1 : nullptr;
  }
  if (*p != '{' && *p != '[') {
    while (p < e && *p != ',' && *p != '}' && *p != ']' && !ws(*p)) p++;
    return p;
  }
  size_t depth = 0;
  while (p < e) {
    char c = *p;
    if (c == '"') { p = string_end(p + 1, e, &esc); if (p >= e) return nullptr; }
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

static void unescape(const char* p, const char* e, std::string& out) {
  out.clear();
  while (p < e) {
    if (*p != '\\' || p + 1 >= e) { out += *p++; continue; }
    char c = p[1];
    p += 2;
    switch (c) {
      case 'n': out += '\n'; break;
      case 't': out += '\t'; break;
      case 'r': out += '\r'; break;
      case 'b': out += '\b'; break;
      case 'f': out += '\f'; break;
      case 'u': {
        int u = hex4(p, e);
        if (u < 0) { out += "\\u"; break; }
        p += 4;
        uint32_t x = (uint32_t)u;
        if (x >= 0xD800 && x < 0xDC00 && e - p >= 6 && p[0] == '\\' && p[1] == 'u') {
          int lo = hex4(p + 2, e);
          if (lo >= 0xDC00 && lo < 0xE000) { x = 0x10000 + ((x - 0xD800) << 10) + (uint32_t)(lo - 0xDC00); p += 6; }
        }
        if (x >= 0xD800 && x < 0xE000) x = 0xFFFD;   // half of a pair
        if (x == 0) break;                           // R strings cannot hold NUL
        if (x < 0x80) out += (char)x;
        else if (x < 0x800) { out += (char)(0xC0 | x >> 6); out += (char)(0x80 | (x & 63)); }
        else if (x < 0x10000) { out += (char)(0xE0 | x >> 12); out += (char)(0x80 | (x >> 6 & 63)); out += (char)(0x80 | (x & 63)); }
        else { out += (char)(0xF0 | x >> 18); out += (char)(0x80 | (x >> 12 & 63)); out += (char)(0x80 | (x >> 6 & 63)); out += (char)(0x80 | (x & 63)); }
        break;
      }
      default: out += c;   // \" \\ \/
    }
  }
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
static uint64_t escaped(uint64_t bs, uint64_t& carry) {   // bytes that follow an active backslash
  if (!bs) { uint64_t r = carry; carry = 0; return r; }
  const uint64_t even = 0x5555555555555555ULL;
  bs &= ~carry;
  uint64_t follows = bs << 1 | carry;
  uint64_t odd = bs & ~even & ~follows;
  unsigned long long seq;
  carry = __builtin_add_overflow((unsigned long long)odd, (unsigned long long)bs, &seq);
  return (even ^ (uint64_t)(seq << 1)) & follows;
}

namespace {
const int LEVELS = 1024;
struct Level { uint32_t n, first, last; };
struct Scan {
  bool in_string, odd;
  int delta, lo;               // change of depth; lowest relative depth with an object
  std::vector<Level> level;    // objects opened at relative depth lo + k
};
}

static void scan(const char* p, size_t len, bool in_string, bool esc, Scan* o) {
  Level lv[(size_t)LEVELS * 2] = {};
  int depth = 0, lo = LEVELS, hi = -LEVELS;
  uint64_t in = in_string ? ~(uint64_t)0 : 0, carry = esc, m[32][4];
  for (size_t b = 0; b < len; b += sizeof m / 4 / 8 * 64) {
    size_t blocks = std::min<size_t>(32, (len - b + 63) / 64);
    K->marks(p + b, blocks, m);
    for (size_t i = 0; i < blocks; i++) {
      size_t at = b + 64 * i;
      uint64_t valid = len - at >= 64 ? ~(uint64_t)0 : ((uint64_t)1 << (len - at)) - 1;
      uint64_t x = m[i][0] & ~escaped(m[i][1] & valid, carry) & valid;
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
  o->delta = depth;
  o->lo = lo;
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
        if (sc[i].in_string != in) {   // guessed wrong
          w.buf.load(open(w, c.file), c.off, C + 64, f.start, '\n');
          scan(w.buf.p, std::min(C, w.buf.avail), in, esc[i], &sc[i]);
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

// Loads a chunk so that every record starting in it is complete. Returns the first one.
const char* Engine::load_records(Worker& w, const Chunk& c, size_t span) {
  const Source& src = open(w, c.file);
  const File& f = files[c.file];
  size_t ce = (size_t)std::min<uint64_t>(span, src.size - c.off);
  w.buf.load(src, c.off, ce + 16384, f.start, '\n');
  for (;;) {
    const char *p = w.buf.p, *e = p + w.buf.avail;
    bool ok = f.format == F_NDJSON ? memchr(p + ce - 1, '\n', (size_t)(e - p) - ce + 1) != nullptr
                                     : skip_value(p + c.last, e) != nullptr;
    if (ok || w.buf.eof) break;
    w.buf.more(src, w.buf.avail + 16384, '\n');
    if (w.buf.avail > 0x7fffff00u) throw Error{"A single JSON record is larger than 2 GB."};
  }
  const char* p = w.buf.p;
  if (f.format == F_JSON) return p + c.first;
  if (p[-1] != '\n') p = (const char*)memchr(p, '\n', w.buf.avail) + 1;
  return p;
}

// ---- schema ----
int Engine::json_column(const std::string& raw) {
  auto it = keys_.find(raw);
  if (it != keys_.end()) return it->second;
  std::string name;
  unescape(raw.data(), raw.data() + raw.size(), name);
  int j = -1;
  escapes_ |= name != raw;     // then a column may have several spellings
  for (size_t k = 0; escapes_ && k < cols.size() && j < 0; k++) if (cols[k].name == name) j = (int)k;
  if (j < 0) {
    j = (int)cols.size();
    cols.emplace_back();
    cols.back().name = name;
    quoted_.push_back(raw + "\"" + std::string(16, '\0'));
  }
  keys_[raw] = j;
  return j;
}

namespace {
enum Kind : uint8_t { J_NULL, J_TRUE, J_FALSE, J_NUM, J_STRING, J_NESTED };
struct Value { Kind kind; bool esc; const char *s, *e; };
}

static std::string excerpt(const char* p, const char* e) {
  std::string x(p, std::min<size_t>(30, (size_t)std::max<ptrdiff_t>(0, e - p)));
  for (char& c : x) if ((unsigned char)c < 32) c = ' ';
  return x;
}
[[noreturn]] static void bad_json(uint64_t row, const char* p, const char* e) {
  throw Error{format("Invalid JSON in record %llu near: %s", (unsigned long long)(row + 1), excerpt(p, e).c_str())};
}

// Reads the value at p and returns the position after it.
static inline const char* value(const char* p, const char* e, uint64_t row, Value* v) {
  v->esc = false;
  char c = *p;
  if (c == '"') {
    v->kind = J_STRING;
    v->s = p + 1;
    v->e = string_end(p + 1, e, &v->esc);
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

static Type kind_type(const Value& v, uint64_t row, const char* e, bool big_char) {
  Num n;
  double x;
  switch (v.kind) {
    case J_NULL: return T_NA;
    case J_TRUE: case J_FALSE: return T_BOOL;
    case J_NUM:
      if (!parse_num(v.s, v.e, '.', &n)) bad_json(row, v.s, e);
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
    bool esc;
    if (*p != '"') bad_json(row, p, e);
    const char *k = p + 1, *z = string_end(k, e, &esc);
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
          q.widen(kind_type(v, row0 + r, e, d.big_char));
          if (v.kind != J_NULL && r < 400) q.saw(hash_bytes(v.s, (size_t)(v.e - v.s)), k);
        });
        if (lines) { end_of_line(p, e, row0 + r); p += *p == ','; }
      }
    });
  }
}

bool Engine::merge_extra() {
  if (!extend) return false;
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
    const size_t before = cols.size(), j = (size_t)json_column(f.second);
    Col& c = cols[j];
    if (j < before && c.type == T_SKIP) continue;   // another spelling of a column nobody wants
    if (!c.forced && all_type != T_NA) { c.type = all_type; c.forced = true; }
    if (!c.forced) c.type = join(c.type, type[f.second]);
    c.active = true;
    c.dest = nullptr;    // the vector of an earlier pass is gone
    c.inexact = false;
    c.nbad = 0;
    c.bad_row = UINT64_MAX;
  }
  return !found.empty();
}

// ---- reading ----
static inline bool same(const char* p, const char* k, size_t n) {
  if (n <= 8) return !((load8(p) ^ load8(k)) << (64 - 8 * n));
  if (n <= 16) return load8(p) == load8(k) && load8(p + n - 8) == load8(k + n - 8);
  return memcmp(p, k, n) == 0;
}

void Engine::read_json(Worker& w, const Chunk& c, ChunkOut* o) {
  const char* p = load_records(w, c, opt.chunk);
  const char* const buf = w.buf.p;
  const bool lines = files[c.file].format == F_NDJSON;
  const char* e = buf + w.buf.avail;
  const size_t nc = cols.size();
  struct Slot { Type type, cur; bool active, forced; char* dest; uint32_t seen; };
  std::vector<Slot> slot(nc);
  size_t nactive = 0;
  for (size_t j = 0; j < nc; j++) {
    Col& k = cols[j];
    slot[j] = Slot{k.type, (Type)k.cur.load(), k.active, k.forced, nullptr, 0};
    if (!k.active) continue;
    nactive++;
    if (k.type == T_STR) w.str[j].begin(o->str.empty() ? nullptr : &o->str[j], k.lazy.get(), &mu_, c.row0, c.nrow);
    else slot[j].dest = (char*)k.dest + c.row0 * (k.type <= T_INT ? 4 : 8);
  }
  std::string tmp;
  tmp.reserve(256);

  auto set_na = [&](size_t j, uint32_t r) {
    const Slot& s = slot[j];
    if (s.type == T_STR) w.str[j].push_na();
    else if (s.type <= T_INT) ((int32_t*)s.dest)[r] = NA.i;
    else if (s.type == T_I64 && (opt.big == BIG_INT64 || s.forced)) { int64_t v = INT64_MIN; memcpy(s.dest + 8 * (size_t)r, &v, 8); }
    else ((double*)s.dest)[r] = NA.d;
  };
  // Stores v as the column's type. False when it does not fit.
  auto store = [&](size_t j, uint32_t r, const Value& v) -> bool {
    const Slot& s = slot[j];
    if (v.kind == J_NULL) { set_na(j, r); return true; }
    if (s.type == T_STR) {
      if (v.esc) { unescape(v.s, v.e, tmp); size_t n = tmp.size(); tmp.append(16, '\0'); w.str[j].push(tmp.data(), (uint32_t)n); }
      else w.str[j].push(v.s, (uint32_t)(v.e - v.s));
      return true;
    }
    const bool text = v.kind == J_STRING;
    const uint32_t ix[2] = {(uint32_t)(v.s - buf) - 1, (uint32_t)(v.e - buf)};
    int32_t* di = (int32_t*)s.dest + r;
    double* dd = (double*)s.dest + r;
    if (s.type == T_INT || s.type == T_DBL) {
      if (v.kind != J_NUM && !(text && s.forced)) return false;
      if (s.type == T_INT) return K->ints(buf, ix + 1, 1, 1, false, d, s.forced, di) == 1;
      if (K->dbls(buf, ix + 1, 1, 1, false, d, s.forced, dd) != 1) return false;
      if (big_whole) { big_whole = false; if (!s.forced) { if (d.big_char) return false; cols[j].inexact = true; } }
      return true;
    }
    switch (s.type) {
      case T_BOOL:
        if (v.kind == J_TRUE || v.kind == J_FALSE) { *di = v.kind == J_TRUE; return true; }
        return text && s.forced && parse_bool(v.s, v.e, di);
      case T_I64: {
        int64_t x;
        if ((v.kind != J_NUM && !(text && s.forced)) || !K->i64s(buf, ix + 1, 1, 1, false, d, s.forced, &x)) return false;
        if (opt.big == BIG_INT64 || s.forced) { memcpy(dd, &x, 8); return true; }
        if (x > (int64_t)MAX_EXACT || x < -(int64_t)MAX_EXACT) {
          if (opt.big == BIG_CHAR) return false;
          if (!cols[j].inexact) cols[j].inexact = true;
        }
        *dd = (double)x;
        return true;
      }
      case T_DATE: return text && parse_date(v.s, v.e, dd);
      case T_DTTM: return text && parse_dttm(v.s, v.e, dd);
      default: return false;
    }
  };

  for (uint32_t r = 0; r < c.nrow; r++) {
    const uint64_t all = c.row0 + r, row = all - files[c.file].row0;   // row in the result, in the file
    p = next_record(p, lines);
    if (*p != '{') bad_json(row, p, e);
    p = skip_ws(p + 1);
    size_t got = 0, expect = 0;
    if (*p == '}') p++;
    else for (;;) {
      if (*p != '"') bad_json(row, p, e);
      const char* k = p + 1;
      size_t j = nc;
      for (size_t t = expect; t < std::min(nc, expect + 3); t++) {   // keys usually come in order
        size_t n = quoted_[t].size() - 16;
        if (same(k, quoted_[t].data(), n)) { j = t; p = k + n; break; }
      }
      if (j == nc) {
        bool esc;
        const char* z = string_end(k, e, &esc);
        if (z >= e) bad_json(row, k, e);
        p = z + 1;
        auto it = keys_.find(std::string(k, z));
        if (it != keys_.end()) j = (size_t)it->second;
        else if (extend) {
          const char* q = skip_ws(p);
          if (*q != ':') bad_json(row, q, e);
          Value v;
          value(skip_ws(q + 1), e, row, &v);
          Type t = kind_type(v, row, e, d.big_char);
          auto x = w.extra.emplace(std::string(k, z), Worker::Extra{t, all});
          if (!x.second) { x.first->second.type = join(x.first->second.type, t); x.first->second.row = std::min(all, x.first->second.row); }
        }
      }
      p = skip_ws(p);
      if (*p != ':') bad_json(row, p, e);
      Value v;
      p = value(skip_ws(p + 1), e, row, &v);
      if (j < nc) {
        expect = j + 1;
        Slot& s = slot[j];
        if (s.active && s.seen != r + 1) {   // of repeated keys the first counts
          s.seen = r + 1;
          got++;
          if (s.cur != s.type && !s.forced) {   // already known to need another pass
            if (s.cur != T_STR) s.cur = join(s.cur, kind_type(v, row, e, d.big_char));
          } else if (!store(j, r, v)) {
            Col& q = cols[j];
            if (s.forced) {
              set_na(j, r);
              q.nbad++;
              uint64_t was = q.bad_row;
              while (all < was && !q.bad_row.compare_exchange_weak(was, all)) {}
            } else {
              Type t = join(s.type, kind_type(v, row, e, d.big_char));
              s.cur = t == s.type ? T_STR : t;
            }
          }
        }
      }
      p = skip_ws(p);
      if (*p == ',') { p = skip_ws(p + 1); continue; }
      if (*p == '}') { p++; break; }
      bad_json(row, p, e);
    }
    if (lines) { end_of_line(p, e, row); p += *p == ','; }
    if (got < nactive)
      for (size_t j = 0; j < nc; j++) if (slot[j].active && slot[j].seen != r + 1) set_na(j, r);
  }
  for (size_t j = 0; j < nc; j++) {
    if (!slot[j].active) continue;
    if (slot[j].type == T_STR) w.str[j].end();
    else if (!slot[j].forced) cols[j].widen(slot[j].cur);
  }
}

}  // namespace rf
