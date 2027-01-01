#include "engine.h"
#include <algorithm>
#include <chrono>
#include <cstdarg>
#include <cstdio>
#include <cstdlib>
#include <new>
#include <thread>
#ifdef _WIN32
#include <windows.h>
#else
#include <cerrno>
#include <fcntl.h>
#include <sys/stat.h>
#include <unistd.h>
#endif

namespace rf {

std::atomic<uint64_t> live_bytes{0};

std::string format(const char* fmt, ...) {
  char b[1024];
  va_list a;
  va_start(a, fmt);
  vsnprintf(b, sizeof b, fmt, a);
  va_end(a);
  return b;
}

// ---- input ----
#ifdef _WIN32
bool Source::open_file(const char* path) {
  HANDLE h = CreateFileA(path, GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE, NULL,
                         OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
  if (h == INVALID_HANDLE_VALUE) return false;
  handle = h;
  LARGE_INTEGER n;
  FILETIME t;
  if (!GetFileSizeEx(h, &n) || !GetFileTime(h, NULL, NULL, &t)) return false;
  size = (uint64_t)n.QuadPart;
  id = ((uint64_t)t.dwHighDateTime << 32 | t.dwLowDateTime) | 1;
  return true;
}
void Source::close_file() { if (handle) CloseHandle((HANDLE)handle); handle = nullptr; }
static size_t read_some(const Source& s, uint64_t off, char* dst, size_t n) {
  OVERLAPPED o;
  memset(&o, 0, sizeof o);
  o.Offset = (DWORD)off;
  o.OffsetHigh = (DWORD)(off >> 32);
  DWORD got = 0;
  if (!ReadFile((HANDLE)s.handle, dst, (DWORD)std::min<size_t>(n, 1u << 30), &got, &o)) return 0;
  return got;
}
#else
bool Source::open_file(const char* path) {
  fd = open(path, O_RDONLY | O_CLOEXEC);
  if (fd < 0) return false;
  struct stat st;
  if (fstat(fd, &st) != 0 || !S_ISREG(st.st_mode)) return false;
  size = (uint64_t)st.st_size;
  id = (((uint64_t)st.st_ino * 0x9e3779b97f4a7c15ULL) ^ (uint64_t)st.st_mtime) | 1;
  return true;
}
void Source::close_file() { if (fd >= 0) close(fd); fd = -1; }
static size_t read_some(const Source& s, uint64_t off, char* dst, size_t n) {
  for (;;) {
    ssize_t g = pread(s.fd, dst, std::min<size_t>(n, 1u << 30), (off_t)off);
    if (g >= 0) return (size_t)g;
    if (errno != EINTR) return 0;
  }
}
#endif

void Source::read(uint64_t off, char* dst, size_t n) const {
  if (mem) { memcpy(dst, mem + off, n); return; }
  while (n) {
    size_t g = read_some(*this, off, dst, n);
    if (!g) throw Error{"The file could not be read, or it changed while it was being read."};
    off += g; dst += g; n -= g;
  }
}

Buf::~Buf() { free(mem); }

void Buf::reserve(size_t n) {
  size_t want = LEAD + n + PAD;
  if (want <= cap) return;
  want += want / 4;
  char* m = (char*)malloc(want);
  if (!m) throw std::bad_alloc();
  if (mem) { memcpy(m, mem, LEAD + avail); free(mem); }
  mem = m;
  cap = want;
  p = mem + LEAD;
}

// The file ends with a newline, whether it has one or not. The zeros behind it stop loops
// that skip white space.
void Buf::pad(char eol) {
  memset(p + avail, 0, PAD);
  if (eof) p[avail] = eol;
}

void Buf::load(const Source& s, uint64_t at, size_t n, uint64_t start, char eol) {
  avail = 0;
  n = (size_t)std::min<uint64_t>(n, s.size - at);
  reserve(n);
  off = at;
  size_t back = (size_t)std::min<uint64_t>(LEAD, at - start);
  memset(mem, eol, LEAD);   // whatever precedes the data counts as a finished line
  avail = n;
  s.read(at - back, p - back, back + avail);
  eof = at + avail >= s.size;
  pad(eol);
}

void Buf::more(const Source& s, size_t n, char eol) {
  size_t g = (size_t)std::min<uint64_t>(n, s.size - off - avail);
  reserve(avail + g);
  s.read(off + avail, p + avail, g);
  avail += g;
  eof = off + avail >= s.size;
  pad(eol);
}

// ---- strings ----
static inline uint64_t mix(uint64_t a, uint64_t b) {
  unsigned __int128 m = (unsigned __int128)a * b;
  return (uint64_t)m ^ (uint64_t)(m >> 64);
}

// p must have 8 readable bytes after its end.
static inline uint64_t hash_fast(const char* p, size_t n) {
  const uint64_t k0 = 0xa0761d6478bd642fULL, k1 = 0xe7037ed1a0b428dbULL;
  if (n <= 8) {
    uint64_t a = n ? load8(p) << (64 - 8 * n) : 0;
    return mix(a ^ k0, n ^ k1);
  }
  uint64_t h = n * k1;
  size_t i = 0;
  for (; i + 16 < n; i += 16) h = mix(load8(p + i) ^ k0 ^ h, load8(p + i + 8) ^ k1);
  size_t r = n - i;   // 1 to 16 bytes left
  uint64_t a = load8(p + i), b;
  if (r > 8) b = load8(p + n - 8);
  else { a <<= 64 - 8 * r; b = r; }
  return mix(a ^ k0 ^ h, b ^ k1);
}
uint64_t hash_bytes(const char* p, size_t n) { return hash_fast(p, n); }

void LazyCol::drop_blocks() {
  for (char* m : mem) free(m);
  live_bytes -= bytes;
  bytes = 0;
  std::vector<char*>().swap(mem);
  std::vector<Block>().swap(blocks);
}
LazyCol::~LazyCol() { drop_blocks(); }

// The hash of mkCharLenCE() in R's envir.c. Should R change it, the groups become arbitrary
// and only the speed-up is lost.
static inline uint32_t r_hash(const char* p, uint32_t n) {
  uint32_t h = 5381;
  for (uint32_t i = 0; i < n; i++) h = h * 33 + (uint32_t)(int)p[i];
  return h;
}

// Runs f(0) to f(n - 1) at the same time, or some in turn if threads are hard to get.
template <class F> static void in_parallel(size_t n, F f) {
  std::vector<std::thread> pool;
  pool.reserve(n);
  size_t t = 1;
  for (; t < n; t++) { try { pool.emplace_back(f, t); } catch (...) { break; } }
  f(0);
  for (; t < n; t++) f(t);
  for (auto& x : pool) x.join();
}

Grouped::~Grouped() { for (char*& s : seg_) free(s); }
void Grouped::drop(int s) { free(seg_[s]); seg_[s] = nullptr; }

void Grouped::build(const LazyCol& c, uint64_t total) {
  // R doubles its table, from 2^16 slots, when 85% are in use. That is at about 1.9 strings
  // per slot. Groups are runs of slots in the final table, and in every smaller one too.
  int bits = 16;
  while (bits < 30 && ((uint64_t)2 << bits) < total) bits++;
  const int shift = bits - 11;
  const size_t G = GROUPS, nb = c.blocks.size();
  const size_t T = std::max<size_t>(1, std::min<size_t>({(size_t)c.threads, nb, (size_t)(c.n / 8192 + 1)}));
  std::vector<uint16_t> group(c.n);
  std::vector<uint64_t> at(T * G, 0), count(T, 0);
  auto each = [&](size_t t, auto f) {   // thread t handles a contiguous range of blocks
    for (size_t i = nb * t / T; i < nb * (t + 1) / T; i++) {
      const Block& b = c.blocks[i];
      uint32_t s = 0;
      for (uint32_t r = 0; r < b.nrow; r++) {
        const uint32_t e = b.ends[r] & ~NA_BIT;
        if (e > s) f(b.row0 + r, b.bytes + s, e - s);
        s = e;
      }
    }
  };
  in_parallel(T, [&](size_t t) {
    uint64_t* size = &at[t * G], k = 0;
    each(t, [&](uint64_t row, const char* p, uint32_t len) {
      const uint32_t g = (r_hash(p, len) >> shift) & (GROUPS - 1);
      group[row] = (uint16_t)g;
      size[g] += 8 + len;
      k++;
    });
    count[t] = k;
  });
  for (uint64_t k : count) n += k;
  uint64_t sum = 0;
  for (size_t g = 0; g < G; g++) {
    if (g % PER_SEG == 0) sum = 0;
    for (size_t t = 0; t < T; t++) { uint64_t k = at[t * G + g]; at[t * G + g] = sum; sum += k; }
    end_[g] = sum;
    if ((g + 1) % PER_SEG == 0 && !(seg_[g / PER_SEG] = (char*)malloc((size_t)sum + 1))) throw std::bad_alloc();
  }
  in_parallel(T, [&](size_t t) {
    uint64_t* to = &at[t * G];
    each(t, [&](uint64_t row, const char* p, uint32_t len) {
      const uint32_t g = group[row], r = (uint32_t)row;
      char* o = seg_[g / PER_SEG] + to[g];
      to[g] += 8 + len;
      memcpy(o, &r, 4);
      memcpy(o + 4, &len, 4);
      memcpy(o + 8, p, len);
    });
  });
}

char* StrCol::arena(size_t n) {
  if (n > acap_ - aused_) {
    size_t sz = std::max(anext_, n);
    anext_ = std::min<size_t>(anext_ * 2, (size_t)4 << 20);
    char* m = (char*)malloc(sz);
    if (!m) throw std::bad_alloc();
    std::lock_guard<std::mutex> g(*mu_);
    lazy_->mem.push_back(m);
    lazy_->bytes += sz;
    live_bytes += sz;
    arena_ = m;
    acap_ = sz;
    aused_ = 0;
  }
  return arena_ + aused_;
}

void StrCol::begin(StrOut* out, LazyCol* lazy, std::mutex* mu, uint64_t row0, uint32_t nrow) {
  out_ = out; lazy_ = lazy; mu_ = mu; row0_ = row0; nrow_ = nrow;
  r_ = 0;
  pos_ = 0;
  if (mode == S_DICT) {
    out->reset = fresh_ || dict_.size() > 32768;
    if (out->reset) {
      tab_.assign(nrow < 128 ? 64 : 1024, Slot{0, NA_CODE});   // few rows: many columns
      dict_.clear();
      pool_.clear();
      pool_.reserve(nrow < 128 ? 64 : 4096);   // never null, even for ""
      fresh_ = false;
    }
    out->codes.resize(nrow);
    out->ulen.clear();
    out->ufirst.clear();
    out->ubytes.clear();
  } else {
    blanks_ = 0;
    ends_ = (uint32_t*)arena((size_t)nrow * 4 + 1024);
    aused_ += (size_t)nrow * 4;
    bytes_ = arena_ + aused_;
    room_ = acap_ - aused_;
  }
}

void StrCol::grow_bytes(size_t need) {
  char* old = bytes_;
  aused_ = acap_;               // leave this arena, the row ends in it stay valid
  char* m = arena(need * 2);
  memcpy(m, old, pos_);
  bytes_ = m;
  room_ = acap_;
}

void StrCol::grow_dict() {
  std::vector<Slot> t(tab_.size() * (tab_.size() < 1024 ? 2 : 4), Slot{0, NA_CODE});
  size_t mask = t.size() - 1;
  for (const Slot& s : tab_) if (s.code != NA_CODE) {
    size_t i = (size_t)s.h & mask;
    while (t[i].code != NA_CODE) i = (i + 1) & mask;
    t[i] = s;
  }
  tab_.swap(t);
}

inline void StrCol::add(const char* p, uint32_t len) {
  if (mode != S_DICT) {
    if (__builtin_expect(pos_ + len + 32 > room_, 0)) grow_bytes(pos_ + len + 32);
    char* q = bytes_ + pos_;
    memcpy(q, p, 16);             // p has readable padding behind it, q has room
    if (len > 16) memcpy(q + 16, p + 16, len - 16);
    pos_ += len;
    blanks_ += len == 0;
    ends_[r_++] = (uint32_t)pos_;
    return;
  }
  const uint32_t h = (uint32_t)hash_fast(p, len);
  size_t mask = tab_.size() - 1, i = (size_t)h & mask;
  for (;; i = (i + 1) & mask) {
    const Slot& s = tab_[i];
    if (s.code == NA_CODE) break;
    if (s.h == h && dict_[s.code].len == len &&
        memcmp(pool_.data() + dict_[s.code].off, p, len) == 0) {
      out_->codes[r_++] = s.code;
      return;
    }
  }
  uint32_t code = (uint32_t)dict_.size();
  tab_[i] = Slot{h, code};
  dict_.push_back(Entry{(uint32_t)pool_.size(), len});
  pool_.insert(pool_.end(), p, p + len);
  out_->ulen.push_back(len);
  out_->ufirst.push_back(r_);
  out_->ubytes.insert(out_->ubytes.end(), p, p + len);
  out_->codes[r_++] = code;
  if (dict_.size() * 2 > tab_.size()) grow_dict();
}

inline void StrCol::add_na() {
  if (mode == S_DICT) out_->codes[r_++] = NA_CODE;
  else ends_[r_++] = (uint32_t)pos_ | NA_BIT;
}

void StrCol::add_unescaped(const char* p, uint32_t len, char quote) {
  if (mode != S_DICT) {
    if (pos_ + len + 96 > room_) grow_bytes(pos_ + len + 96);
    pos_ += K->unescape(bytes_ + pos_, p, len, quote);
    ends_[r_++] = (uint32_t)pos_;
    return;
  }
  if (tmp_.size() < (size_t)len + 96) tmp_.resize((size_t)len * 2 + 96);
  add(tmp_.data(), K->unescape(tmp_.data(), p, len, quote));
}

void StrCol::push(const char* buf, const uint32_t* at, uint32_t n, bool backslash) {
  for (uint32_t i = 0; i < n; i++, at += 2) {
    const char *s = buf + at[0] + 1, *e = buf + at[1];
    if (at[1] <= 2) add_na();
    else if (backslash && s[-1] == '"' && memchr(s, '\\', (size_t)(e - s))) {
      if (tmp_.size() < (size_t)(e - s) + 32) tmp_.resize((size_t)(e - s) * 2 + 32);
      add(tmp_.data(), (uint32_t)(unescape(s, e, tmp_.data()) - tmp_.data()));
    } else add(s, (uint32_t)(e - s));
  }
}

void StrCol::end() {
  if (mode != S_BLOCK || !nrow_) return;
  aused_ = (size_t)(bytes_ - arena_) + ((pos_ + 3) & ~(size_t)3);
  if (aused_ > acap_) aused_ = acap_;
  Block b;
  b.row0 = row0_; b.nrow = nrow_; b.ends = ends_; b.bytes = bytes_;
  std::lock_guard<std::mutex> g(*mu_);
  lazy_->blocks.push_back(b);
  lazy_->blanks += blanks_;
}

// All strings of a delimited column. Lives here so that add() is inlined.
void Engine::strings(StrCol& out, const Fields& f, size_t j) {
  const size_t stride = cols.size();
  const uint32_t* ix = f.ix + j;
  const bool cr = f.cr && j + 1 == stride;
  const bool plain = d.na.n == 1 && d.na.len[0] == 2;   // just "NA"
  const uint16_t na2 = plain ? load2(d.na.s[0]) : 0;
  const char quote = d.quote;
  for (uint32_t r = 0; r < f.nrow; r++, ix += stride) {
    const char* s = f.buf + (uint32_t)(ix[-1] + 1);
    const char* e = f.buf + ix[0];
    if (cr) e -= e[-1] == '\r';
    if (d.trim && s < e) {
      while (s < e && *s == ' ') s++;
      while (s < e && e[-1] == ' ') e--;
    }
    if (s == e) {
      if (d.empty_na) out.add_na(); else out.add(s, 0);
      continue;
    }
    if (*s == quote && quote && e - s >= 2 && e[-1] == quote) {
      s++; e--;
      uint32_t n = (uint32_t)(e - s);
      if (n && (out.mode != S_DICT || memchr(s, quote, n))) out.add_unescaped(s, n, quote);
      else out.add(s, n);
      continue;
    }
    uint32_t n = (uint32_t)(e - s);
    if (plain ? (n == 2 && load2(s) == na2) : d.na.has(s, n)) out.add_na();
    else out.add(s, n);
  }
}

// ---- threads ----
void Engine::fail(const std::string& m, uint64_t row) {
  std::lock_guard<std::mutex> g(mu_);
  if (err.empty() || row < err_row_) { err = m; err_row_ = row; }
  stop_ = true;
}
void Engine::poll() {
  if (!watch || std::this_thread::get_id() != main_) return;
  const auto now = std::chrono::steady_clock::now();
  if (now - polled_ < std::chrono::milliseconds(10)) return;
  polled_ = now;
  if (watch->interrupted()) throw Error{"Reading was interrupted."};
}
void Engine::check() { if (stop_) throw Error{err}; }

int Engine::nthreads(uint64_t bytes) const {
  uint64_t t = bytes / (256 << 10) + 1;
  return (int)std::min<uint64_t>((uint64_t)std::max(1, opt.threads), t);
}

// Calls f(worker) on `threads` threads including this one, and rethrows the first error.
template <class F> void Engine::run(int threads, F f) {
  while ((int)workers_.size() < threads) workers_.emplace_back(new Worker);
  auto body = [&](int id) {
    try { f(id); }
    catch (const Error& e) { fail(e.msg, e.at); }
    catch (const std::bad_alloc&) { fail("Out of memory."); }
    catch (const std::exception& e) { fail(e.what()); }
  };
  std::vector<std::thread> pool;
  for (int i = 1; i < threads; i++) {
    try { pool.emplace_back(body, i); } catch (...) { break; }   // carry on with fewer
  }
  body(0);
  for (auto& t : pool) t.join();
  check();
}

const Source& Engine::open(Worker& w, uint32_t file) {
  const bool one = files.size() == 1;
  Source& s = one ? src_ : w.src;
  uint32_t& now = one ? open_ : w.file;
  if (now == file) return s;
  File& f = files[file];
  s.close_file();
  now = UINT32_MAX;
  if (f.mem) { s.mem = f.mem; s.size = f.size; }
  else {
    if (!s.open_file(f.path.c_str())) throw Error{one ? "Cannot open file: " + f.path : "Cannot open the file."};
    if (!f.id) { f.id = s.id; f.size = s.size; }   // the first time only one thread does this
    if (s.id != f.id || s.size != f.size) throw Error{"The file changed while it was being read."};
  }
  now = file;
  return s;
}

// Bytes to read. Opening a file counts as well.
uint64_t Engine::todo() const {
  uint64_t n = files.size() > 1 ? files.size() * (32 << 10) : 0;
  for (const File& f : files) n += f.size - f.start;
  return n;
}

void Engine::each_file(const std::vector<uint32_t>& which, const std::function<void(Worker&, uint32_t)>& f) {
  std::atomic<size_t> next{0};
  uint64_t bytes = 0;
  for (uint32_t i : which) bytes += files[i].size + (32 << 10);
  run((int)std::min<uint64_t>((uint64_t)nthreads(bytes), std::max<size_t>(1, which.size())), [&](int id) {
    for (size_t i; !stop_ && (i = next++) < which.size();)
      named(which[i], [&] { f(*workers_[(size_t)id], which[i]); });
  });
}

void Engine::each(size_t from, size_t to, int threads, const std::function<void(Worker&, size_t)>& f) {
  std::atomic<size_t> next{from};
  run((int)std::min<size_t>((size_t)threads, to - from), [&](int id) {
    for (size_t i; !stop_ && (i = next++) < to;) f(*workers_[(size_t)id], i);
  });
}

void Engine::each_chunk(size_t from, size_t to, const std::function<void(Worker&, size_t)>& f) {
  // This work is light, so a thread needs more of it to be worth starting.
  each(from, to, nthreads((uint64_t)(to - from) * opt.chunk / 4), [&](Worker& w, size_t i) {
    named(chunks[i].file, [&] { poll(); f(w, i); });
  });
}

// With n_max, chunks are counted in batches until there are enough rows. The first one tells
// about how many more it takes.
size_t Engine::batch_end(size_t done, uint64_t rows) const {
  const size_t left = chunks.size() - done;
  if (opt.n_max == UINT64_MAX) return chunks.size();
  if (!done) return std::min<size_t>(left, 1);
  const uint64_t more = rows ? (opt.n_max - rows) / (rows / done + 1) : done;
  return done + (size_t)std::min<uint64_t>(left, more + 1);
}

void Engine::layout() {
  chunks.clear();
  for (uint32_t i = 0; i < files.size(); i++) {
    File& f = files[i];
    f.chunk0 = chunks.size();
    for (uint64_t o = f.start; o < f.size; o += opt.chunk) {
      Chunk c;
      memset(&c, 0, sizeof c);
      c.off = o;
      c.file = i;
      chunks.push_back(c);
    }
    f.nchunk = chunks.size() - f.chunk0;
  }
}

// Once it is known how many rows start in each chunk.
void Engine::number_rows() {
  nrow = 0;
  for (File& f : files) f.nrow = 0;
  for (Chunk& c : chunks) {
    File& f = files[c.file];
    if (!f.nrow) f.row0 = nrow;
    c.row0 = nrow;
    c.nrow = (uint32_t)std::min<uint64_t>(c.total, opt.n_max - nrow);
    nrow += c.nrow;
    f.nrow += c.nrow;
  }
  if (nrow > INT32_MAX) throw Error{"There are more rows than a data frame can hold (2^31 - 1)."};
}

void Engine::parse(Consumer* cons) {
  bool eager = false;
  if (!json()) odd_.assign(chunks.size() * ((cols.size() + 7) / 8), 0);
  const int T = nthreads(std::min<uint64_t>(todo(), chunks.size() * opt.chunk));   // less with n_max
  while ((int)workers_.size() < T) workers_.emplace_back(new Worker);
  for (size_t j = 0; j < cols.size(); j++) {
    Col& c = cols[j];
    if (!c.active) continue;
    c.cur = c.type;
    if (c.type != T_STR) continue;
    if (c.strmode == S_BLOCK) c.lazy.reset(new LazyCol); else eager = true;
  }
  for (auto& w : workers_) {
    w->str.clear();
    w->str.resize(cols.size());
    for (size_t j = 0; j < cols.size(); j++) w->str[j].mode = cols[j].strmode;
    w->extra.clear();
  }

  // Workers fill ChunkOuts, the main thread turns them into R strings. Each worker owns
  // a few, so text waiting to be interned stays bounded.
  const int DEPTH = 3;
  std::vector<std::vector<ChunkOut*>> spare((size_t)T);
  std::vector<std::unique_ptr<ChunkOut>> outs;
  for (int t = 0; t < T; t++)
    for (int k = 0; k < (eager && t ? DEPTH : 1); k++) {
      outs.emplace_back(new ChunkOut);
      outs.back()->worker = t;
      if (eager) outs.back()->str.resize(cols.size());
      spare[(size_t)t].push_back(outs.back().get());
    }
  std::mutex qm;
  std::condition_variable ready, freed;
  std::deque<ChunkOut*> queue;
  std::atomic<size_t> next{0};
  int running = T - 1;

  auto work = [&](int id, ChunkOut* o, size_t i) {
    const Chunk& c = chunks[i];
    if (!c.nrow) return;
    o->row0 = c.row0;
    o->nrow = c.nrow;
    try {
      named(c.file, [&] {
        if (json()) read_json(*workers_[(size_t)id], c, o);
        else read_delim(*workers_[(size_t)id], c, o);
      });
    } catch (const Error& e) { throw Error{e.msg, i + 1}; }
  };
  auto wake = [&] { std::lock_guard<std::mutex> g(qm); ready.notify_all(); freed.notify_all(); };

  auto worker = [&](int id) {
    struct Done {
      std::mutex& m; std::condition_variable& cv; int& n;
      ~Done() { std::lock_guard<std::mutex> g(m); n--; cv.notify_all(); }
    } done{qm, ready, running};
    for (size_t i; !stop_ && (i = next++) < chunks.size();) {
      if (!eager) { work(id, spare[(size_t)id][0], i); continue; }
      ChunkOut* o;
      std::unique_ptr<ChunkOut> last;   // once another thread failed: this chunk may hold an earlier error
      {
        std::unique_lock<std::mutex> l(qm);
        freed.wait(l, [&] { return stop_ || !spare[(size_t)id].empty(); });
        if (spare[(size_t)id].empty()) {
          last.reset(new ChunkOut);
          last->str.resize(cols.size());
          o = last.get();
        } else {
          o = spare[(size_t)id].back();
          spare[(size_t)id].pop_back();
        }
      }
      o->nrow = 0;
      work(id, o, i);
      if (last) return;
      std::lock_guard<std::mutex> l(qm);
      if (o->nrow) { queue.push_back(o); ready.notify_one(); }
      else spare[(size_t)id].push_back(o);
    }
  };

  auto main = [&] {
    auto drain = [&](bool wait) -> bool {   // handles one waiting chunk
      ChunkOut* o;
      {
        std::unique_lock<std::mutex> l(qm);
        if (wait) ready.wait_for(l, std::chrono::milliseconds(100),
                                 [&] { return stop_ || !queue.empty() || !running; });
        if (queue.empty()) return false;
        o = queue.front();
        queue.pop_front();
      }
      if (!cons->consume(*o)) fail("R could not allocate memory for the strings.");
      std::lock_guard<std::mutex> l(qm);
      spare[(size_t)o->worker].push_back(o);
      freed.notify_all();
      return true;
    };
    while (!stop_) {
      poll();
      if (eager && T > 1 && drain(false)) continue;
      size_t i = next++;
      if (i >= chunks.size()) break;
      ChunkOut* o = spare[0][0];
      o->nrow = 0;
      work(0, o, i);
      if (eager && o->nrow && !stop_ && !cons->consume(*o))
        fail("R could not allocate memory for the strings.");
    }
    if (T > 1) while (!stop_) {
      if (!drain(true)) {
        std::lock_guard<std::mutex> l(qm);
        if (!running && queue.empty()) break;
      }
      poll();
    }
  };

  // run() counts on every thread starting; without all of them `running` would never hit 0.
  std::vector<std::thread> pool;
  auto guard = [&](const std::function<void()>& f) {
    try { f(); }
    catch (const Error& e) { fail(e.msg, e.at); }
    catch (const std::bad_alloc&) { fail("Out of memory."); }
    catch (const std::exception& e) { fail(e.what()); }
    if (stop_) wake();
  };
  for (int i = 1; i < T; i++) {
    try { pool.emplace_back([&, i] { guard([&] { worker(i); }); }); }
    catch (...) { std::lock_guard<std::mutex> g(qm); running -= T - i; break; }
  }
  guard(main);
  for (auto& t : pool) t.join();
  check();
  for (Col& c : cols)
    if (c.active && c.lazy) {
      c.lazy->n = nrow;
      c.lazy->latin1 = opt.latin1;
      c.lazy->threads = opt.threads;
      std::sort(c.lazy->blocks.begin(), c.lazy->blocks.end(),
                [](const Block& a, const Block& b) { return a.row0 < b.row0; });
    }
}

// Fills a chunk of column j from its values of the last pass.
void Engine::convert(Worker& w, size_t j, const Chunk& c, ChunkOut* o) {
  Col& k = cols[j];
  const size_t n = c.nrow;
  if (k.type == T_STR) {   // nothing but missing values; the calling thread may be setting k.dest
    StrCol& s = w.str[j];
    s.begin(o->str.empty() ? nullptr : &o->str[j], k.lazy.get(), &mu_, c.row0, c.nrow);
    for (size_t r = 0; r < n; r++) s.add_na();
    s.end();
    return;
  }
  int32_t* i = (int32_t*)k.dest + c.row0;
  double* d = (double*)k.dest + c.row0;
  const bool i64 = k.type == T_I64 && opt.big == BIG_INT64;
  const int64_t none = INT64_MIN;
  if (k.from == T_NA) {
    if (k.type == T_INT) std::fill_n(i, n, NA.i);
    else if (i64) for (size_t r = 0; r < n; r++) memcpy(d + r, &none, 8);
    else if (k.type != T_BOOL) std::fill_n(d, n, NA.d);
  } else if (k.from == T_INT) {
    const int32_t* v = k.old + c.row0;
    if (i64) for (size_t r = 0; r < n; r++) { const int64_t x = v[r] == NA.i ? none : v[r]; memcpy(d + r, &x, 8); }
    else for (size_t r = 0; r < n; r++) d[r] = v[r] == NA.i ? NA.d : v[r];
  } else if (k.from == T_DATE) {
    for (size_t r = 0; r < n; r++) if (memcmp(d + r, &NA.d, 8)) d[r] *= 86400;
  } else if (opt.big == BIG_INT64) {   // T_I64 to T_DBL, otherwise the same thing
    for (size_t r = 0; r < n; r++) {
      int64_t x;
      memcpy(&x, d + r, 8);
      if (x != none && (x > (int64_t)MAX_EXACT || x < -(int64_t)MAX_EXACT) && !k.inexact) k.inexact = true;
      d[r] = x == none ? NA.d : (double)x;
    }
  }
}

bool Engine::settle() {
  bool again = false, late = false, kept = false;
  uint64_t bytes = 0;
  for (Col& c : cols) {
    c.late = false;
    if (!c.active) continue;
    c.active = false;
    c.kept = false;
    c.old = nullptr;
    if (c.type == T_NA && c.blank) c.widen(T_STR);
    if (c.forced || c.cur == c.type) continue;
    c.from = c.type;
    c.type = (Type)c.cur.load();
    c.active = again = true;
    const bool lost = c.inexact;
    c.inexact = false;
    late |= c.late = c.type == T_STR && c.from != T_NA;   // those were empty in the sample
    if (c.late) c.sample.clear();
    c.kept = !json() && (c.from == T_NA || (c.type != T_STR && c.from != T_BOOL));
    if (c.kept && c.from == T_INT && (bytes += nrow * 4) > ((uint64_t)32 << 20)) c.kept = false;   // memory for both
    if (c.kept) {
      kept = true;
      // The chunks that are converted do not show it again.
      c.inexact = lost && c.type == T_DBL;
      if (c.from == T_INT) c.old = (const int32_t*)c.dest;
      else if (c.from != T_NA || c.type == T_BOOL) continue;   // converted where they are
    }
    c.dest = nullptr;
  }
  if (kept) was_.swap(odd_); else was_.clear();
  // Text that nearly always differs is better kept as text, which matters from some size on.
  if (late && nrow >= 10000 && !json()) look(true);
  if (json() && merge_extra()) again = true;
  return again;
}

}  // namespace rf
