// Delimited text: dialect detection, counting, splitting into fields, type inference.
#include "engine.h"
#include <algorithm>

namespace rf {

static const size_t TAIL = 4096;   // read past the end of a chunk to finish its last row
static const size_t INFER_WORTH = 64 << 10;   // work of guessing types in one place, in bytes to parse
static inline size_t up64(size_t n) { return (n + 63) & ~(size_t)63; }

// ---- one byte at a time ----
// A quote opens a field only at its start, and closes it only in front of a separator, so
// 5" pipe and "he said "hi" to me" both survive. States: 0 start of field, 1 unquoted,
// 2 quoted, 3 quoted and the next byte is the second half of "".
// inside() in kernels.h does the same for 64 bytes at once.
// Returns 1 at a delimiter and 2 at the end of a line.
static inline int step(const char* p, const Dialect& d, uint8_t& st) {
  char c = *p;
  if (st >= 2) {
    if (st == 3) { st = 2; return 0; }
    if (c == d.quote) {
      char n = p[1];
      if (n == d.quote) { st = 3; return 0; }
      if (d.trim && d.delim != ' ') for (int k = 1; n == ' ' && k < 32; k++) n = p[1 + k];
      if (n == d.delim || n == d.eol || n == '\r') st = 1;
    }
    return 0;
  }
  if (c == d.delim) { st = 0; return 1; }
  if (c == d.eol) { st = 0; return 2; }
  if (st == 0) {
    if (d.quote && c == d.quote) st = 2;
    else if (!(c == ' ' && d.trim)) st = 1;
  }
  return 0;
}

// The state at p[n], if that is not inside quotes and the quotes in p[0, n) are all in the usual
// places. `was` is the state at p.
static uint8_t outside(const char* p, size_t n, uint8_t was, const Dialect& d) {
  const char* z = p + n;
  if (n && z[-1] == d.quote && d.quote) return *z == d.quote ? 3 : 1;
  for (; z > p; z--) {
    if (z[-1] == d.delim || z[-1] == d.eol) return 0;
    if (z[-1] != ' ' || !d.trim) return 1;
  }
  return was;
}

typedef std::pair<const char*, const char*> Text;
struct Row {
  const Text *b, *e;
  size_t size() const { return (size_t)(e - b); }
  const Text& operator[](size_t j) const { return b[j]; }
  const Text& back() const { return e[-1]; }
  const Text* begin() const { return b; }
  const Text* end() const { return e; }
};
struct Rows {
  std::vector<Text> f;            // fields of all rows
  std::vector<size_t> to;         // where each row ends in f
  bool open = false;              // the text ends inside quotes
  size_t size() const { return to.size(); }
  Row operator[](size_t i) const { return {f.data() + (i ? to[i - 1] : 0), f.data() + to[i]}; }
};

// Splits up to max_rows complete rows of [p, e). `last`: e is the end of the file.
static Rows split_rows(const char* p, const char* e, bool last, const Dialect& d, size_t max_rows) {
  Rows rows;
  size_t from = 0;                // first field of this row
  uint8_t st = 0;
  const char* s = p;
  auto finish = [&](const char* q) {
    const char* z = q > s && q[-1] == '\r' ? q - 1 : q;
    if (rows.f.size() == from && z == s) { s = q + 1; return; }  // blank line
    rows.f.emplace_back(s, z);
    rows.to.push_back(from = rows.f.size());
    s = q + 1;
  };
  for (; p < e && rows.size() < max_rows; p++) {
    if (st == 1) {                // nothing else ends an unquoted field
      while (p < e && *p != d.delim && *p != d.eol) p++;
      if (p == e) break;
    }
    int k = step(p, d, st);
    if (k == 1) { rows.f.emplace_back(s, p); s = p + 1; }
    else if (k == 2) finish(p);
  }
  if (p == e && last && rows.size() < max_rows && (s < e || rows.f.size() > from)) finish(e);
  rows.open = st >= 2;
  return rows;
}

static std::string field_text(const char* s, const char* e, const Dialect& d) {
  bool q;
  strip_field(s, e, d, &q);
  std::string x;
  for (; s < e; s++) {
    x += *s;
    if (q && *s == d.quote && s + 1 < e && s[1] == d.quote) s++;
  }
  return x;
}

// Most common field count over the rows (ignoring the first one if there are others), and
// how many rows have it.
static void common_width(const Rows& rows, size_t* width, double* share) {
  std::unordered_map<size_t, size_t> n;
  size_t best = 0, from = rows.size() > 2 ? 1 : 0;
  *width = 1;
  for (size_t i = from; i < rows.size(); i++) {
    size_t k = ++n[rows[i].size()];
    if (k > best || (k == best && rows[i].size() > *width)) { best = k; *width = rows[i].size(); }
  }
  *share = rows.size() > from ? (double)best / (double)(rows.size() - from) : 0;
}

// A time of day, H:MM, HH:MM or with :SS. These are kept as text.
static bool is_clock(const char* s, const char* e) {
  const ptrdiff_t n = e - s;
  if (n < 4 || n > 8 || n == 6) return false;
  for (ptrdiff_t left = n; left; left--, s++)   // a colon in front of every last three characters
    if (left % 3 == 0 ? *s != ':' || s[1] > '5' : (unsigned char)(*s - '0') > 9) return false;
  s = e - n;
  return n % 3 == 1 || (s[0] - '0') * 10 + s[1] - '0' < 24;
}
// Whether every row but the first is one datetime or time of day, or missing, so that the spaces
// and colons in it are not delimiters.
static bool one_time(const Rows& rows, const Dialect& d) {
  double x;
  for (size_t i = rows.size() > 1; i < rows.size(); i++) {
    const char *s = rows[i][0].first, *e = rows[i].back().second;
    if (!parse_dttm(s, e, &x) && !is_clock(s, e) && !d.na.has(s, (size_t)(e - s))) return false;
  }
  return rows.size() > 0;
}

// The first end of a line in [p, e) that is not inside quotes, or e. The delimiter may not be known yet.
static const char* line_end(const char* p, const char* e, const Dialect& d, bool quotes, bool cr = true) {
  auto edge = [&](char c) { return c == d.delim || (c && strchr("\r\n ,\t;|:", c)); };
  bool in = false;
  for (const char* s = p; s < e; s++) {
    if (quotes && *s == d.quote) {
      if (!in) in = s == p || edge(s[-1]);
      else if (s[1] == d.quote) s++;   // a pair
      else in = !edge(s[1]);
    } else if (!in && (*s == '\n' || (cr && *s == '\r'))) return s;
  }
  return e;
}

// Returns where a file starts, after a byte order mark, skipped lines and comment lines.
uint64_t Engine::top(const Source& s, Buf& b, bool first) {
  uint64_t at = 0;
  // A small file is read whole, so that its rows can be counted before it is closed.
  const bool whole = !first && s.size <= opt.chunk && !json() && opt.n_max >= MAX_EXACT;
  b.load(s, 0, whole ? opt.chunk : 4096, 0, '\n');
  if (opt.probe && file_kind(b.p, b.avail) != 1) throw Error{"not a plain file"};
  if (b.avail >= 3 && !memcmp(b.p, "\xef\xbb\xbf", 3)) at = 3;
  else if (b.avail >= 2 && (!memcmp(b.p, "\xff\xfe", 2) || !memcmp(b.p, "\xfe\xff", 2)))
    throw Error{"The file is UTF-16. Convert it to UTF-8 first, for example with iconv()."};
  if (!json()) {
    bool lf, cr;
    const bool com = !opt.comment.empty() && b.avail - at >= opt.comment.size() &&
                     !memcmp(b.p + at, opt.comment.data(), opt.comment.size());
    const bool quotes = d.quote && !opt.skip && !com && opt.format != F_LINES;   // else the first line has none
    for (;;) {
      const char *r = (const char*)memchr(b.p, '\r', b.avail), *l = (const char*)memchr(b.p, '\n', b.avail);
      const char* e = b.p + b.avail;
      lf = l;
      cr = r;
      // A \n near the top that is not inside quotes settles it.
      if (l && (!r || (l - b.p < 4096 && (!quotes || line_end(b.p + at, e, d, true, false) < e)))) break;
      // Else this is an old Mac file, perhaps with a \n in a field, or the first line is long.
      if (r) {
        const char* q = line_end(b.p + at, e, d, quotes);
        while (q + 2 < e && *q == '\r' && q[1] == '\r') q++;   // \r\r\n, or empty lines
        if (q + 1 < e || (b.eof && q < e)) { lf = *q == '\n' || (q + 1 < e && q[1] == '\n'); break; }
      }
      if (b.eof || b.avail >= (1u << 20)) break;
      b.more(s, b.avail * 3, '\n');
    }
    if (first) { if (cr && !lf) d.eol = '\r'; }
    else if (d.eol == '\r' ? lf : cr && !lf) throw Error{"The line ends differ from those of the first file."};
  }

  uint64_t left = opt.skip;
  bool fresh = true;
  for (;;) {
    if (at >= s.size) return s.size;
    if (!left && opt.comment.empty()) return at;
    if (fresh || at < b.off || at + 4096 > b.off + b.avail) if (!(b.eof && at >= b.off && !fresh))
      b.load(s, at, 65536, 0, d.eol);
    fresh = false;
    const char* p = b.p + (at - b.off);
    bool com = !left && !opt.comment.empty() && b.avail - (at - b.off) >= opt.comment.size() &&
               !memcmp(p, opt.comment.data(), opt.comment.size());
    if (!left && !com) return at;
    for (;;) {   // to the next line
      const char* q = (const char*)memchr(p, d.eol, (size_t)(b.p + b.avail - p));
      if (q) { at = b.off + (uint64_t)(q - b.p) + 1; break; }
      if (b.eof) { at = s.size; break; }
      b.load(s, b.off + b.avail, 65536, 0, d.eol);
      p = b.p;
    }
    if (left) left--;
  }
}

// Length of the header row and any blank lines above it.
static size_t past_header(const char* p, const char* e, const Dialect& d) {
  uint8_t st = 0;
  const char* q = p;
  while (q < e && (*q == d.eol || (*q == '\r' && q[1] == d.eol))) q++;
  while (q < e && step(q, d, st) != 2) q++;
  return std::min<size_t>((size_t)(q - p) + 1, (size_t)(e - p));
}

// The first file with anything in it decides about format, delimiter, header and names.
void Engine::detect() {
  Worker w;
  const Options o = opt;
  const Dialect d0 = d;
  uint32_t i = 0;
  const uint32_t n = (uint32_t)files.size();
  for (; i < n; i++) {
    opt = o;
    d = d0;
    named(i, [&] { detect_first(w, i); });
    if (!cols.empty() || files[i].start < files[i].size) break;
  }
  d.na.read_values(d.dec);
  if (i < n) count_small(w.buf, files[i]);
  std::vector<uint32_t> rest;
  for (uint32_t k = i + 1; k < n; k++) rest.push_back(k);
  if (!rest.empty()) each_file(rest, [&](Worker& v, uint32_t k) { detect_other(v, k, i); count_small(v.buf, files[k]); });
}

// Counts the rows of a file that is in the buffer from its first row to its end.
void Engine::count_small(const Buf& b, File& f) {
  if (json() || opt.fill || d.eol != '\n' || !b.eof || f.start < b.off || f.start >= f.size || f.size > opt.chunk) return;
  const char* p = b.p + (f.start - b.off);
  if (p[-1] != d.eol) return;
  K->count(p, (size_t)(f.size - f.start), d, cols.size() > 1, &f.count);
  f.counted = !f.count.nul && !f.count.any_quote;   // else the usual way, which reports or untangles it
}

void Engine::detect_other(Worker& w, uint32_t file, uint32_t first) {
  const Source& s = open(w, file);
  File& f = files[file];
  Buf& b = w.buf;
  if (!s.size) return;
  const uint64_t at = f.start = top(s, b, false);
  if (at >= s.size || opt.format == F_LINES) return;
  if (json()) {
    for (size_t want = 16384;; want *= 4) {
      b.load(s, at, want, at, d.eol);
      if (detect_json(b.p, b.avail, b.eof, &f)) return;
    }
  }
  if (at < b.off || at >= b.off + b.avail) b.load(s, at, 4096, 0, d.eol);
  if (!top_.empty() && b.off + b.avail - at >= top_.size() && !memcmp(b.p + (at - b.off), top_.data(), top_.size())) {
    f.start = at + top_.size();   // the usual case
    return;
  }
  Rows rows;
  const char *p, *e;
  for (;;) {
    p = b.p + (at - b.off);
    e = b.p + b.avail;
    rows = split_rows(p, e, b.eof, d, 1);
    if (rows.size() || b.eof) break;
    b.more(s, b.avail * 3, d.eol);
  }
  if (!rows.size()) { f.start = s.size; return; }
  if (!header_) return;
  f.start = at + past_header(p, e, d);

  std::vector<std::string> names;
  for (const Text& t : rows[0]) names.push_back(field_text(t.first, t.second, d));
  if (names == head_) return;
  const char* other = files[first].name.c_str();
  std::unordered_map<std::string, uint32_t> where;
  for (uint32_t j = 0; j < names.size(); j++) where[names[j]] = j;
  for (const std::string& x : head_)
    if (!where.count(x)) throw Error{format("There is no column \"%s\", but %s has it.", utf8(x, opt.latin1).c_str(), other)};
  for (const std::string& x : names)
    if (std::find(head_.begin(), head_.end(), x) == head_.end())
      throw Error{format("There is a column \"%s\" that %s does not have.", utf8(x, opt.latin1).c_str(), other)};
  if (where.size() != names.size() || names.size() != head_.size() || head_.size() != cols.size())
    throw Error{format("The columns are in a different order than in %s, and cannot be matched by name.", other)};
  for (const std::string& x : head_) f.pos.push_back(where[x]);
}

void Engine::detect_first(Worker& worker, uint32_t file) {
  const Source& s = open(worker, file);
  File& f = files[file];
  Buf& b = worker.buf;
  size_t want = 128 << 10;
  if (!s.size) return;
  const uint64_t start = f.start = top(s, b, true);
  if (start >= s.size) return;

  // A sample from the top: at least a few complete lines.
  Rows rows;
  for (;; want *= 4) {
    b.load(s, start, want, start, d.eol);
    if (opt.format == F_AUTO || json()) {
      if (!detect_json(b.p, b.avail, b.eof, &f)) continue;
      if (f.format != F_AUTO) {
        opt.format = f.format;
        const bool big = d.big_char;
        d = Dialect();
        d.big_char = big;
        d.quote = 0;
        d.trim = false;
        d.empty_na = false;
        return;
      }
    }
    if (b.eof || want > ((size_t)64 << 20)) break;
    size_t lines = 0;
    for (const char* q = b.p; lines < 3 && (q = (const char*)memchr(q, d.eol, (size_t)(b.p + b.avail - q))); q++) lines++;
    // The first row must be there in full, also if it has line ends inside quotes.
    if (lines >= 3 && (b.avail > (8u << 20) || line_end(b.p, b.p + b.avail, d, d.quote && opt.format != F_LINES) < b.p + b.avail)) break;
  }
  const char *p = b.p, *e = p + b.avail;
  if (memchr(p, 0, b.avail))
    throw Error{"The file contains NUL bytes. It is probably binary, compressed or UTF-16."};

  if (opt.format == F_LINES) {
    cols.emplace_back();
    cols[0].name = "line";
    cols[0].type = T_STR;
    cols[0].forced = true;
    d.quote = 0;
    d.delim = d.eol;
    d.trim = false;
    d.empty_na = false;
    d.na = NaSet();
    opt.fill = false;   // or every line would become a column
    return;
  }
  opt.format = F_DELIM;

  if (opt.delim_auto) {
    static const char usual[] = {',', '\t', ';', '|', ' ', ':'}, comma_last[] = {'\t', ';', '|', ',', ' ', ':'};
    const bool dec_comma = !opt.dec_auto && d.dec == ',';
    const char (&cand)[6] = dec_comma ? comma_last : usual;
    double top = 0;
    size_t tw = 1;
    bool found = false;   // with fill, rows may differ, so one that splits the header and most rows will do
    char keep = ',';      // if nothing splits the rows
    if (dec_comma) for (char c : {'|', '\t', ';'}) if (keep == ',' || !memchr(p, c, b.avail)) keep = c;
    for (char c : cand) {
      if ((c == ' ' || c == ':') && (top > 0.8 || found)) continue;
      if (!memchr(p, c, b.avail) || c == d.quote) continue;
      Dialect t = d;
      t.delim = c;
      Rows r = split_rows(p, e, b.eof, t, 200);
      size_t w;
      double sh;
      common_width(r, &w, &sh);
      const bool blank = c == ' ' || c == ':';
      if (w < 2 && (!opt.fill || blank || r[0].size() < 2)) continue;
      // Whether every comma is between two digits, as in 1,5 but not as in 1,2,3 or 1,2024-01-31.
      auto numbers = [](const Row& row) {
        for (size_t i = 1; i < row.size(); i++) {
          const char* s = row[i].first;
          if ((unsigned char)(s[-2] - '0') > 9 || (unsigned char)(*s - '0') > 9) return false;
          while ((unsigned char)(*s - '0') <= 9) s++;
          if (*s == ',' || *s == '-') return false;
        }
        return true;
      };
      bool decimal = c == ',' && numbers(r[0]);
      if (dec_comma && c == ',') {   // only if nothing else splits the rows
        bool all = decimal;
        for (size_t i = 1; i < r.size() && all && sh > 0.98; i++) all = numbers(r[i]);
        if (top > 0.5 || found || r[0].size() + 1 < w || all) continue;
        decimal |= r[0].size() < w;   // the header may lack a name for row names. A blank can still win
      }
      if (opt.fill && !blank) {
        size_t k = 0;
        for (size_t i = 1; i < r.size(); i++) k += r[i].size() > 1;
        const bool most = !r.open && !decimal && r[0].size() > 1 && k && k * 2 >= r.size() - 1;
        found |= most;
        if (w < 2 && !most) continue;
        if (w < 2) w = r[0].size();
      }
      // The header must split as well, though it may lack a name for row names.
      if (r[0].size() == 1 || r[0].size() + 1 < w || (dec_comma && decimal)) sh *= 0.5;
      if (blank) {
        bool odd = sh < 0.95 || one_time(r, t);
        for (size_t i = 0; d.quote && i < r.size(); i++) for (const Text& x : r[i]) {   // "a" :b is split at the colon
          const char* z = x.first - 1;
          while (*z == ' ') z--;
          odd |= *x.first == ':' && *z == d.quote;
        }
        for (const Text& x : r[0]) {   // a quote inside a quoted name, as in "a b",c d
          if (!d.quote || *x.first != d.quote) continue;
          const char* z = x.second;
          while (z[-1] == ' ') z--;
          for (const char* s = x.first + 1; s + 1 < z && !odd; s++) if (*s == d.quote && *++s != d.quote) odd = true;
        }
        if (odd) continue;
      }
      if (sh > top + 0.02 || (sh > top - 0.02 && w > tw && !blank)) {
        top = std::max(sh, top);
        tw = w;
        keep = c;
        rows = std::move(r);
      }
    }
    d.delim = keep;
  }
  // More rows only where they could show a decimal comma.
  const size_t look = opt.dec_auto && d.delim != ',' ? 1000 : 200;
  if (!rows.size() || look > 200) rows = split_rows(p, e, b.eof, d, look);
  if (!rows.size()) { f.start = s.size; return; }

  size_t w;
  double sh;
  common_width(rows, &w, &sh);
  size_t h = rows[0].size();

  if (opt.dec_auto && d.delim != ',') {   // 1,5 as in most of Europe
    size_t comma = 0, dot = 0;
    for (size_t i = 1; i < rows.size(); i++)
      for (auto& f : rows[i]) {
        const char *s = f.first, *z = f.second;
        bool q;
        Num x;
        if (strip_field(s, z, d, &q) || s == z) continue;
        if (memchr(s, ',', (size_t)(z - s)) && parse_num(s, z, ',', &x)) comma++;
        else if (memchr(s, '.', (size_t)(z - s)) && parse_num(s, z, '.', &x)) dot++;
      }
    if (comma && !dot) d.dec = ',';
  }

  bool& header = header_;
  header = opt.header == 1;
  if (opt.header < 0) {
    // A header is a row of text above columns that are not all text.
    bool all_text = true, clash = false;
    std::vector<Type> top;
    for (const Text& f : rows[0]) {
      top.push_back(classify(f.first, f.second, d));
      // A time of day is no name if there is one below it as well.
      const size_t j = top.size() - 1;
      const bool time = is_clock(f.first, f.second) && (rows.size() < 2 || (j < rows[1].size() && is_clock(rows[1][j].first, rows[1][j].second)));
      all_text &= (top.back() == T_STR && !time) || top.back() == T_NA;
    }
    for (size_t j = 0; j < h && !all_text && !clash; j++) {
      if (top[j] != T_STR) continue;
      Type t = T_NA;
      size_t off = h + 1 == w ? 1 : 0;
      for (size_t i = 1; i < rows.size() && t != T_STR; i++)
        if (j + off < rows[i].size())
          t = join(t, classify(rows[i][j + off].first, rows[i][j + off].second, d));
      clash = t != T_STR && t != T_NA;
    }
    header = all_text || clash;
  }

  if (b.eof && rows.open && rows.size() == 1) header = false;   // then count() tells which quote is never closed

  const size_t last = rows.size() - 1;
  if (rows[last].size()) row_bytes = (uint64_t)(rows[last].back().second - p) / (last + 1) + 1;

  size_t ncol = rows.size() > 1 ? w : h;
  std::vector<std::string> names;
  if (header) {
    for (const Text& t : rows[0]) names.push_back(field_text(t.first, t.second, d));
    head_ = names;
    if (h + 1 == ncol) {
      // Either unnamed row names in front, or every line ends in a delimiter.
      bool trailing = true;
      for (size_t i = 1; i < rows.size(); i++)
        if (rows[i].size() == ncol) trailing &= rows[i].back().first == rows[i].back().second;
      if (!trailing) names.insert(names.begin(), "");
    } else if (h > ncol) {
      ncol = h;
    }
    const size_t n = past_header(p, e, d);
    f.start += n;
    if (n < (size_t)(e - p)) top_.assign(p, n);
  } else if (h > ncol) {
    ncol = h;
  }
  // Going from one column to the next has a price, so each needs a fair number of rows in a piece.
  if (opt.chunk >= 131072) opt.chunk = std::max(opt.chunk, std::min<size_t>(ncol * 256, 256 << 10) / 64 * 64);
  names.resize(std::max(ncol, names.size()));
  for (size_t j = 0; j < ncol; j++) {
    cols.emplace_back();
    cols.back().name = names[j].empty() ? "V" + std::to_string(j + 1) : names[j];
  }
}

// ---- counting ----
// What is known about a chunk before it is known in which state it starts.
struct Piece {
  Count n;               // right if there are no quotes in odd places
  uint8_t end[2];        // state behind it, if outside quotes, after starting in state 0 or 1
  bool quote;            // starts with a quote
  // For fill = TRUE and for chunks with quotes in odd places, from the likely state outside quotes and from 2.
  static const uint8_t LOST = 4;
  bool tallied;
  uint8_t from, to[2];
  Tally t[2];
};

void Engine::count() {
  layout();
  if (json()) { count_json(); return; }
  if (chunks.empty()) return;
  const size_t C = opt.chunk;
  const bool skip = cols.size() > 1;
  std::vector<Piece> piece(chunks.size());
  uint8_t st = 0;
  size_t i = 0, n = chunks.size(), known = 0;
  for (const File& f : files) if (f.counted) { piece[f.chunk0].n = f.count; known++; }
  // With n_max, stop reading once there are enough rows. But fill needs to see all of them.
  const size_t batch = opt.n_max == UINT64_MAX || opt.fill ? n : std::max<size_t>(1, 32 * 131072 / std::max<size_t>(C, 131072));
  Tally all = {};
  uint64_t most = 0;           // delimiters in the fullest row
  uint64_t rows = 0;
  auto load = [&](Worker& w, const Chunk& c) {
    w.buf.load(open(w, c.file), c.off, C + 64, files[c.file].start, d.eol);
    return std::min(C, w.buf.avail);
  };
  for (size_t b0 = 0; b0 < n && (rows < opt.n_max || opt.fill); b0 += batch) {
    size_t b1 = std::min(n, b0 + batch);
    if (known < n) each_chunk(b0, b1, [&](Worker& w, size_t k) {
      const Chunk& c = chunks[k];
      if (files[c.file].counted) return;
      Piece& x = piece[k];
      const size_t len = load(w, c);
      const char* p = w.buf.p;
      K->count(p, len, d, skip, &x.n);
      if (x.n.nul)
        throw Error{format("There is a NUL byte near byte %llu. The file is probably binary, "
                           "compressed or UTF-16.", (unsigned long long)c.off)};
      if (!d.quote && !opt.fill) return;
      for (uint8_t s = 0; s < 2; s++) x.end[s] = outside(p, len, s, d);
      x.quote = *p == d.quote;
      if (!opt.fill && (!x.n.bad[0] || !x.n.bad[1])) return;
      // Both states, until they are the same. If that takes long, it did not start inside quotes.
      x.tallied = true;
      x.from = x.to[0] = outside(p - LEAD, LEAD, 1, d);
      x.to[1] = x.n.any_quote ? 2 : Piece::LOST;
      for (size_t at = 0; at < len; at += 4096) {
        const size_t m = std::min<size_t>(4096, len - at);
        const bool same = x.to[0] == x.to[1];
        Tally t[2] = {};
        K->tally(p + at, m, d, skip, &x.to[0], &t[0]);
        if (same) { t[1] = t[0]; x.to[1] = x.to[0]; }
        else if (at < 16384) K->tally(p + at, m, d, skip, &x.to[1], &t[1]);
        else x.to[1] = Piece::LOST;
        for (int h = 0; h < 2; h++) x.t[h].add(t[h]);
      }
    });
    for (; i < b1; i++) {
      Chunk& c = chunks[i];
      const File& f = files[c.file];
      const Piece& x = piece[i];
      if (c.off == f.start) st = 0;
      c.state = st;
      crlf_ |= x.n.crlf;
      const bool in = st == 2;
      const bool odd = x.n.bad[in] || (st == 1 && x.quote);
      c.quotes = odd ? Q_ODD : x.n.any_quote || in ? Q_FAST : Q_NONE;
      if (odd || opt.fill) {
        Tally t = {};
        if (in && !x.n.any_quote) {}   // nothing but text
        else if (x.tallied && (in ? x.to[1] != Piece::LOST : st == x.from)) { t = x.t[in]; st = x.to[in]; }
        else named(c.file, [&] {
          Worker& w = *workers_[0];
          const size_t len = load(w, c);
          K->tally(w.buf.p, len, d, skip, &st, &t);
        });
        c.total = (uint32_t)t.rows;
        c.blank = t.blank;
        if (c.off == f.start) all = Tally();
        all.add(t);
        most = std::max(most, std::max(all.head, std::max(all.most, all.tail)));
      } else {
        c.total = (uint32_t)x.n.rows[in];
        c.blank = x.n.blank[in];
        if (d.quote) st = in != x.n.odd ? 2 : x.end[st != 0];
      }
      if (st >= 2 && i + 1 == f.chunk0 + f.nchunk && rows < opt.n_max) named(c.file, [&] { unclosed(f); });
      rows += c.total;
    }
  }
  // Nothing behind the last row wanted matters any more.
  for (size_t k = 0, r = 0; k < i; r += chunks[k++].total) if (r >= opt.n_max) { i = k; break; }
  crlf_ |= i < n;              // the last row may end in a chunk that nobody has looked at
  chunks.resize(i);
  if (opt.fill) {              // the widest row decides the number of columns
    while (cols.size() < most + 1) {
      cols.emplace_back();
      cols.back().name = "V" + std::to_string(cols.size());
    }
    if (!skip && most) { count(); return; }   // blank lines are no longer rows
  }
  number_rows();
}

// Tells where the quoted field starts that goes on until the end of the file.
void Engine::unclosed(const File& f) {
  Worker& w = *workers_[0];
  for (size_t i = f.chunk0 + f.nchunk; i-- > f.chunk0;) {
    const Chunk& c = chunks[i];
    w.buf.load(open(w, c.file), c.off, opt.chunk + 64, f.start, d.eol);
    uint8_t st = c.state;
    uint64_t at = UINT64_MAX;
    for (const char *p = w.buf.p, *e = p + std::min(opt.chunk, w.buf.avail); p < e; p++) {
      const uint8_t was = st;
      step(p, d, st);
      if (st == 2 && was < 2) at = c.off + (uint64_t)(p - w.buf.p);
    }
    if (at != UINT64_MAX)
      throw Error{format("The quoted field that starts at byte %llu is never closed. If quotes are "
                         "ordinary characters in this file, use quote = \"\".",
                         (unsigned long long)at + 1)};
  }
}

// Finds the separators of all rows that start in the first `span` bytes of a chunk.
Fields Engine::split(Worker& w, const Chunk& c, size_t span, bool known) {
  const Source& src = open(w, c.file);
  const File& file = files[c.file];
  const size_t ce = (size_t)std::min<uint64_t>(span, src.size - c.off);
  w.buf.load(src, c.off, ce + TAIL, file.start, d.eol);
  size_t done = up64(ce);
  if (w.idx.size() < done + 256) w.idx.resize(done + done / 8 + 256);
  uint32_t* ix = w.idx.data() + 1;
  uint64_t inq = c.state == 2 ? ~(uint64_t)0 : 0;
  uint8_t st = c.state;
  uint32_t* end;
  if (c.quotes == Q_ODD) end = K->index_odd(w.buf.p, done, 0, d, &st, ix);
  else {
    end = K->index(w.buf.p, done, 0, d, c.quotes == Q_FAST, &inq, ix);
    if (d.quote) st = inq ? 2 : outside(w.buf.p, done, st, d);
  }
  // The last row ends at the first newline at or after ce - 1.
  uint32_t* q = end;
  while (q > ix && q[-1] + 1 >= ce) q--;
  for (;;) {
    while (q < end && w.buf.p[*q] != d.eol) q++;
    if (q < end) { end = q + 1; break; }
    if (done + 128 > w.buf.avail) {
      if (w.buf.eof) {
        if (done > w.buf.avail) throw Error{"Unexpected end of file inside a quoted field."};
      } else {
        w.buf.more(src, w.buf.avail + TAIL, d.eol);
        if (w.buf.avail > 0x7fffff00u) throw Error{"A single row is larger than 2 GB. Is a quote unbalanced?"};
      }
    }
    size_t at = (size_t)(end - ix);
    if (w.idx.size() < at + 256) {
      w.idx.resize(w.idx.size() * 2 + 256);
      ix = w.idx.data() + 1;
    }
    q = ix + at;
    // The next chunk may have quotes in odd places, even if this one does not.
    const char* p = w.buf.p + done;
    end = d.quote ? K->index_odd(p, 64, (uint32_t)done, d, &st, q) : K->index(p, 64, (uint32_t)done, d, false, &inq, q);
    done += 64;
  }

  Fields f;
  f.buf = w.buf.p;
  f.cr = (crlf_ || !known) && d.eol == '\n';   // with \r as line end, the byte before an empty field can be one
  if (w.buf.p[-1] == d.eol && c.state == 0) ix[-1] = ~(uint32_t)0;   // so that ix[-1] + 1 == 0
  else {
    while (ix < end && w.buf.p[*ix] != d.eol) ix++;
    ix++;
    if (ix > end) ix = end;
  }
  f.ix = ix;
  f.end = end;

  const size_t ncol = cols.size(), n = (size_t)(end - ix);
  size_t rows = n / ncol;
  bool ok = n % ncol == 0;
  if (known) ok &= !c.blank || ncol == 1;
  if (known) ok &= rows == c.total;
  if (ok) {
    unsigned bad = 0;
    for (size_t k = ncol - 1; k < n; k += ncol) bad |= (unsigned)(f.buf[ix[k]] != d.eol);
    if (!known) for (size_t k = 0; k < n; k += ncol)
      for (size_t j = 0; j + 1 < ncol; j++) bad |= (unsigned)(f.buf[ix[k + j]] == d.eol);
    ok = !bad;
  }
  f.nrow = (uint32_t)rows;
  if (!ok) regularize(w, &f, known ? c.row0 - file.row0 : UINT64_MAX);
  if (known) {
    if (f.nrow != c.total) throw Error{"The file changed while it was being read."};
    f.nrow = c.nrow;
  }
  return f;
}

// Rewrites a chunk with blank lines or too short rows into a regular one.
void Engine::regularize(Worker& w, Fields* f, uint64_t row0) {
  const size_t ncol = cols.size();
  const char* const buf = f->buf;
  const size_t from = f->ix[-1] + 1, bytes = f->end[-1] + 1 - from;
  Buf& t = w.alt;
  Index& ix = w.idx2;
  t.avail = 0;
  t.reserve(bytes);
  memset(t.mem, d.eol, LEAD);
  if (ix.size() < w.idx.size()) ix.resize(w.idx.size());
  size_t nt = 0, ni = 1;                 // used in t and ix
  uint32_t rows = 0;
  ix[0] = ~(uint32_t)0;
  // Copies the text up to separator z, which starts at separator k.
  auto copy = [&](const uint32_t* k, const uint32_t* z, size_t extra) {
    const uint32_t s = k[-1] + 1, shift = (uint32_t)nt - s;
    const size_t len = *z - s, n = (size_t)(z - k), left = (size_t)(f->end - z);
    // Room for this, for what is still to come, and for `extra` fields.
    if (ni + n + left + extra + 1 > ix.size()) ix.resize((ni + n + left + extra) * 3 / 2);
    t.avail = nt;
    t.reserve(nt + len + (f->end[-1] - *z) + extra + 1);
    memcpy(t.p + nt, buf + s, len);
    nt += len;
    uint32_t* o = ix.data() + ni;
    for (size_t i = 0; i < n; i++) o[i] = k[i] + shift;
    ni += n;
  };
  const uint32_t *k = f->ix, *good = k;  // the rows from `good` to k are fine as they are
  auto flush = [&] {
    if (good == k) return;
    copy(good, k - 1, 0);
    ix[ni++] = (uint32_t)nt;
    t.p[nt++] = d.eol;
  };
  while (k < f->end) {
    const uint32_t* z = k;
    while (buf[*z] != d.eol) z++;
    const size_t nf = (size_t)(z - k) + 1;
    const uint32_t s = k[-1] + 1;
    uint32_t e = *z;
    if (e > s && buf[e - 1] == '\r') e--;
    const bool blank = ncol > 1 && nf == 1 && s == e;
    if (nf == ncol && !blank) { k = z + 1; rows++; continue; }
    flush();
    good = z + 1;
    if (blank) { k = z + 1; continue; }
    if (!(nf < ncol && opt.fill)) {
      if (row0 == UINT64_MAX) { k = z + 1; continue; }   // sampling: the real pass reports it
      throw Error{format("Row %llu has %llu field%s, but %llu %s expected. %s",
                         (unsigned long long)(row0 + rows + 1), (unsigned long long)nf, nf == 1 ? "" : "s",
                         (unsigned long long)ncol, ncol == 1 ? "was" : "were",
                         "Use fill = TRUE to pad short rows with missing values, or check delim and quote.")};
    }
    copy(k, z, ncol - nf);
    nt -= *z - e;                        // without the \r
    for (size_t m = nf; m < ncol; m++) { ix[ni++] = (uint32_t)nt; t.p[nt++] = d.delim; }
    ix[ni++] = (uint32_t)nt;
    t.p[nt++] = d.eol;
    rows++;
    k = z + 1;
  }
  flush();
  memset(t.p + nt, d.eol, PAD);
  t.avail = nt;
  f->buf = t.p;
  f->ix = ix.data() + 1;
  f->end = ix.data() + ni;
  f->nrow = rows;
}

// ---- values ----
#define FIELD(ix)                                          \
  const char* s = f.buf + (uint32_t)((ix)[-1] + 1);        \
  const char* e = f.buf + (ix)[0];                         \
  if (cr) e -= e[-1] == '\r';

// Missing values such as -999 have been read as numbers or dates. Only where the value is that
// of one of them does the text have to be looked at.
template <class T, class U>
static __attribute__((noinline)) void drop_na(const Fields& f, const uint32_t* ix, size_t stride, size_t n, bool cr,
                    const Dialect& d, const U* na, int nna, T missing, T* v) {
  for (int k = 0; k < nna; k++) {
    const T x = (T)na[k];
    if ((U)x != na[k]) continue;   // out of range
    for (size_t r = 0; r < n; r += 8) {
      const size_t m = std::min<size_t>(8, n - r);
      unsigned hit = 0;
      if (m == 8) for (int i = 0; i < 8; i++) hit |= (unsigned)(v[r + i] == x);
      else for (size_t i = 0; i < m; i++) hit |= (unsigned)(v[r + i] == x);
      if (__builtin_expect(!hit, 1)) continue;
      for (size_t i = r; i < r + m; i++) {
        if (v[i] != x) continue;
        FIELD(ix + i * stride)
        if (is_na(s, e, d)) v[i] = missing;
      }
    }
  }
}

static bool loses_digits(const char* s, const char* e, const Dialect& d) {
  bool q;
  Num n;
  return !strip_field(s, e, d, &q) && parse_num(s, e, d.dec, &n) && num_type(n, true) == T_STR;
}

// Parses rows [from, nrow) of column j as type t. Returns the first row that does not fit.
size_t Engine::typed(Type t, const Fields& f, size_t j, size_t from, bool lz, void* dest, Col* col) {
  const size_t stride = cols.size(), n = f.nrow;
  const uint32_t* ix = f.ix + from * stride + j;
  const bool cr = f.cr && j + 1 == stride;
  size_t r = from;
  switch (t) {
    case T_INT: {
      int32_t* v = (int32_t*)dest + from;
      const size_t k = K->ints(f.buf, ix, stride, n - from, cr, d, lz, v);
      drop_na(f, ix, stride, k, cr, d, d.na.ints, d.na.nint, NA.i, v);
      return from + k;
    }
    case T_DBL: {
      double* v = (double*)dest;
      const size_t end = from + K->dbls(f.buf, ix, stride, n - from, cr, d, lz, v + from);
      drop_na(f, ix, stride, end - from, cr, d, d.na.num, d.na.nnum, NA.d, v + from);
      if (big_whole) {
        big_whole = false;
        if (d.big_char ? !lz : col && !col->forced)
          for (; r < end; r++, ix += stride) {
            if (!(v[r] >= (double)MAX_EXACT || v[r] <= -(double)MAX_EXACT)) continue;
            FIELD(ix)
            if (!loses_digits(s, e, d)) continue;
            if (d.big_char) return r;   // such numbers make the column text
            col->inexact = true;
            break;
          }
      }
      return end;
    }
    case T_I64: {
      int64_t* v = (int64_t*)dest;   // written as integers, then turned into doubles in place
      const size_t end = from + K->i64s(f.buf, ix, stride, n - from, cr, d, lz, v + from);
      drop_na(f, ix, stride, end - from, cr, d, d.na.ints, d.na.nint, INT64_MIN, v + from);
      if (opt.big == BIG_INT64 || (col && col->forced)) return end;
      for (; r < end; r++) {
        int64_t x;
        memcpy(&x, v + r, 8);
        double y = x == INT64_MIN ? NA.d : (double)x;
        if (x != INT64_MIN && (x > (int64_t)MAX_EXACT || x < -(int64_t)MAX_EXACT)) {
          if (opt.big == BIG_CHAR) return r;
          if (col && !col->inexact) col->inexact = true;
        }
        memcpy(v + r, &y, 8);
      }
      return end;
    }
    case T_BOOL:
      return from + K->bools(f.buf, ix, stride, n - from, cr, d, false, (int32_t*)dest + from);
    case T_DATE:
    case T_DTTM: {
      double* v = (double*)dest + from;
      const size_t k = K->times(f.buf, ix, stride, n - from, cr, d, t == T_DTTM, v);
      if (t == T_DTTM) drop_na(f, ix, stride, k, cr, d, d.na.dttm, d.na.ndttm, NA.d, v);
      else drop_na(f, ix, stride, k, cr, d, d.na.date, d.na.ndate, NA.d, v);
      return from + k;
    }
    default:   // T_NA
      if (d.empty_na) return from + K->bools(f.buf, ix, stride, n - from, cr, d, true, (int32_t*)dest + from);
      for (; r < n; r++, ix += stride) {
        FIELD(ix)
        const bool blank = !d.empty_na && (s == e || (d.trim && std::count(s, e, ' ') == e - s));
        if (!is_na(s, e, d)) return r;
        if (blank && col && !col->blank) col->blank = true;
        ((int32_t*)dest)[r] = NA.i;
      }
      return n;
  }
}

// Works out which type rows [from, nrow) need, given that the rows before fit `t`.
Type Engine::infer_col(Worker& w, Col& c, const Fields& f, size_t j, size_t from, Type t) {
  if (w.scratch.size() < f.nrow) w.scratch.resize((size_t)f.nrow + f.nrow / 4);
  const size_t stride = cols.size();
  while (from < f.nrow && t != T_STR) {
    from = typed(t, f, j, from, false, w.scratch.data(), nullptr);
    if (from >= f.nrow) break;
    const uint32_t* ix = f.ix + from * stride + j;
    const bool cr = f.cr && j + 1 == stride;
    FIELD(ix)
    Type u = join(t, classify(s, e, d));
    t = u == t ? T_STR : u;
  }
  c.widen(t);
  return t;
}

void Engine::read_delim(Worker& w, const Chunk& c) {
  const size_t first = (size_t)(&c - chunks.data()) * ((cols.size() + 7) / 8);
  const uint8_t* last = was_.empty() ? nullptr : &was_[first];
  auto fit = [&](size_t i) { return last && cols[i].kept && !(last[i / 8] >> i % 8 & 1); };
  auto odd = [&](size_t i) { odd_[first + i / 8] |= (uint8_t)(1 << i % 8); };
  bool all = last;       // no new values in any column
  for (size_t i = 0; all && i < cols.size(); i++) all = !cols[i].active || fit(i);
  Fields f = {};
  if (!all) f = split(w, c, opt.chunk, true);
  for (size_t i = 0; i < cols.size(); i++) {
    Col& k = cols[i];
    const size_t j = files[c.file].at(i);   // its place in this file
    if (!k.active) continue;
    if (fit(i)) { convert(w, i, c); continue; }
    if (k.type == T_STR) {
      StrCol& s = w.str[i];
      s.begin(k.dict.get(), k.lazy.get(), c.row0, f.nrow);
      strings(s, f, j);
      s.end();
      continue;
    }
    char* dest = (char*)k.dest + c.row0 * (k.type <= T_INT ? 4 : 8);
    if (!k.forced) {
      Type cur = (Type)k.cur.load(std::memory_order_relaxed);
      size_t r = 0;
      if (k.type == T_NA) {   // fields that are missing in a text column too, so not a quoted "NA"
        const uint32_t* ix = f.ix + j;
        const bool cr = f.cr && j + 1 == cols.size();
        for (; r < f.nrow; r++, ix += cols.size()) {
          FIELD(ix)
          if (s == e ? !d.empty_na : *s == d.quote || (d.trim && (*s == ' ' || e[-1] == ' ')) || !d.na.has(s, (size_t)(e - s))) break;
          ((int32_t*)dest)[r] = NA.i;
        }
        if (r < f.nrow) odd(i);
      }
      if (cur == T_STR) continue;
      if (cur == k.type || k.type == T_NA || (k.type == T_INT && cur <= T_DBL) || k.type == T_I64 || k.type == T_DATE)
        r = typed(k.type, f, j, r, false, dest, &k);
      if (r < f.nrow) { odd(i); infer_col(w, k, f, j, r, k.type); }
      continue;
    }
    for (size_t r = 0; (r = typed(k.type, f, j, r, true, dest, &k)) < f.nrow; r++) {
      if (k.type <= T_INT) ((int32_t*)dest)[r] = NA.i;
      else if (k.type == T_I64) { int64_t v = INT64_MIN; memcpy(dest + 8 * r, &v, 8); }
      else ((double*)dest)[r] = NA.d;
      k.nbad++;
      uint64_t at = c.row0 + r, was = k.bad_row;
      while (at < was && !k.bad_row.compare_exchange_weak(was, at)) {}
    }
  }
}

void Engine::infer() {
  if (json()) infer_json(); else if (!chunks.empty()) look(false);
}

// Looks at a sample of the rows, for the types of all columns, or again for the text of the
// columns marked as late. The result must not depend on which thread is first.
void Engine::look(bool again) {
  // A wrong guess costs another look at that column, so there is no need to be thorough.
  const size_t n = chunks.size(), m = std::min<size_t>(n, 48);
  each(0, m, nthreads(m * INFER_WORTH), [&](Worker& w, size_t k) {
    const size_t i = n == m ? k : k * (n - 1) / (m - 1);
    Fields f;
    named(chunks[i].file, [&] {
      f = split(w, chunks[i], n > 8 && !k ? opt.chunk : std::min(opt.chunk, std::max<size_t>(16384, opt.chunk / 8)), false);
    });
    std::vector<uint64_t> seen;
    for (size_t q = 0; q < cols.size(); q++) {
      Col& c = cols[q];
      const size_t j = files[chunks[i].file].at(q);
      if (c.type == T_SKIP || (again && !c.late)) continue;
      const Type before = c.forced ? c.type : (Type)c.cur.load();
      const Type t = c.forced || before == T_STR ? before : infer_col(w, c, f, j, 0, before);
      if (t != T_STR) {
        // Nothing but missing values: this stretch has been dealt with as well.
        if (t == T_NA) { std::lock_guard<std::mutex> g(mu_); c.looked++; }
        continue;
      }
      const uint32_t* ix = f.ix + j;
      const bool cr = f.cr && j + 1 == cols.size();
      seen.clear();
      for (uint32_t r = 0; r < std::min(f.nrow, 400u); r++, ix += cols.size()) {
        FIELD(ix)
        if (s < e && !d.na.has(s, (size_t)(e - s))) seen.push_back(hash_bytes(s, (size_t)(e - s)));
      }
      std::lock_guard<std::mutex> g(mu_);
      for (uint64_t h : seen) c.saw(h, k);
      c.looked++;
    }
  });
  if (again) return;
  // Where only some stretches showed that a column is text, which ones were seen after that
  // depends on the order.
  bool more = false;
  for (Col& c : cols) {
    c.late = !c.forced && c.cur == T_STR && c.looked < m && nrow >= 10000;
    if (c.late) { c.sample.clear(); more = true; }
  }
  if (more) look(true);
}

}  // namespace rf
