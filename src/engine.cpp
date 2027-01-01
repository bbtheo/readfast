#include "engine.h"
#ifdef __linux__
#include <sys/mman.h>
#endif
#include <algorithm>
#include <chrono>
#include <cstdarg>
#include <cstdio>
#include <cstdlib>
#include <new>
#include <thread>
#ifdef __x86_64__
#include <emmintrin.h>
#endif
#ifdef _WIN32
#include <windows.h>
#include <sys/types.h>
#include <sys/stat.h>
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

int file_kind(const char* p, size_t n) {
  static const struct { size_t n; const char* s; int kind; } magic[] = {
      {2, "\x1f\x8b", 4}, {3, "BZh", 2}, {5, "\xfd" "7zXZ", 2}, {4, "\x28\xb5\x2f\xfd", 2}, {4, "PK\x03\x04", 3}};
  for (auto& m : magic) if (n >= m.n && !memcmp(p, m.s, m.n)) return m.kind;
  return 1;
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
bool Source::plain(const char* path) {
  struct _stat64 st;
  return _stat64(path, &st) == 0 && (st.st_mode & S_IFMT) == S_IFREG && st.st_size > 0;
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
bool Source::plain(const char* path) {   // opening a pipe just to look would disturb its writer
  struct stat st;
  return stat(path, &st) == 0 && S_ISREG(st.st_mode) && st.st_size > 0;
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
  if (eof) s.ended = true;
  pad(eol);
}

void Buf::more(const Source& s, size_t n, char eol) {
  size_t g = (size_t)std::min<uint64_t>(n, s.size - off - avail);
  reserve(avail + g);
  s.read(off + avail, p + avail, g);
  avail += g;
  eof = off + avail >= s.size;
  if (eof) s.ended = true;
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

// The first len <= 16 bytes of p, which must have 16 readable ones, and zeros.
static const struct Masks {
  uint64_t m[17][2];
  Masks() {
    char on[32];
    memset(on, 0xff, 16);
    memset(on + 16, 0, 16);
    for (int n = 0; n <= 16; n++) memcpy(m[n], on + 16 - n, 16);
  }
} MASKS;
static inline uint64_t hash_short(uint64_t a, uint64_t b, uint32_t len) {
  return mix(a ^ 0xa0761d6478bd642fULL, b ^ len ^ 0xe7037ed1a0b428dbULL);
}

void LazyCol::drop_blocks() {
  for (char* m : mem) free(m);
  live_bytes -= bytes;
  bytes = 0;
  std::vector<char*>().swap(mem);
  std::vector<Block>().swap(blocks);
  std::vector<std::atomic<uint32_t>>().swap(uses);
}
void LazyCol::plan() {
  std::sort(mem.begin(), mem.end());
  std::vector<std::atomic<uint32_t>> n(mem.size());
  where.resize(blocks.size() * 2);
  for (size_t i = 0; i < where.size(); i++) {
    const char* p = i % 2 ? blocks[i / 2].bytes : (const char*)blocks[i / 2].ends;
    where[i] = (uint32_t)(std::upper_bound(mem.begin(), mem.end(), p) - mem.begin() - 1);
    n[where[i]]++;
  }
  uses.swap(n);
}
void LazyCol::done_with(size_t block) {
  for (size_t i = 2 * block; i < 2 * block + 2; i++)
    if (--uses[where[i]] == 0) { free(mem[where[i]]); mem[where[i]] = nullptr; }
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

void Grouped::build(LazyCol& c, uint64_t total) {
  // R doubles its table, from 2^16 slots, when 85% are in use. That is at about 1.9 strings
  // per slot. Groups are runs of slots in the final table, and in every smaller one too.
  int bits = 16;
  while (bits < 30 && ((uint64_t)2 << bits) < total) bits++;
  const int low = bits - 16;                      // group[] first holds the 16 highest bits
  const size_t slots = (size_t)1 << bits, words = total == c.n ? slots / 64 : 0;
  const size_t G = GROUPS, nb = c.blocks.size();
  const size_t T = std::max<size_t>(1, std::min<size_t>({(size_t)c.threads, nb, (size_t)(c.n / 8192 + 1)}));
  std::vector<uint16_t> group(c.n);
  std::vector<uint64_t> at(T * G, 0), count(T, 0), used(T * words, 0);
  auto each = [&](size_t t, auto f, bool last) {   // thread t handles a contiguous range of blocks
    for (size_t i = nb * t / T; i < nb * (t + 1) / T; i++) {
      const Block& b = c.blocks[i];
      uint32_t s = 0;
      for (uint32_t r = 0; r < b.nrow; r++) {
        const uint32_t e = b.ends[r] & ~NA_BIT;
        if (e > s) f(b.row0 + r, b.bytes + s, e - s);
        s = e;
      }
      if (last) c.done_with(i);
    }
  };
  in_parallel(T, [&](size_t t) {
    uint64_t *slot = used.data() + t * words, k = 0;
    each(t, [&](uint64_t row, const char* p, uint32_t len) {
      const uint32_t h = r_hash(p, len) & (uint32_t)(slots - 1);
      group[row] = (uint16_t)(h >> low);
      if (words) slot[h / 64] |= (uint64_t)1 << h % 64;
      k++;
    }, false);
    count[t] = k;
  });
  // With repeated strings, or numbers in them, which hash badly, fewer slots are in use and the
  // table stays smaller. In a table of half the size, the slots of both halves are one.
  for (size_t i = words; i < used.size(); i++) used[i % words] |= used[i];
  int shift = 5;                                  // from the 16 bits to the 11 of a group
  for (size_t w = words / 2; shift && w * 64 >= 65536; w /= 2, shift--) {
    uint64_t k = 0;
    for (size_t i = 0; i < w; i++) k += (uint64_t)__builtin_popcountll(used[i] |= used[i + w]);
    if ((double)k > 0.85 * 64 * (double)w) break;
  }
  std::vector<uint64_t>().swap(used);
  in_parallel(T, [&](size_t t) {
    uint64_t* size = &at[t * G];
    each(t, [&](uint64_t row, const char*, uint32_t len) {
      size[group[row] = (group[row] >> shift) & (GROUPS - 1)] += 8 + len;
    }, false);
  });
  for (uint64_t k : count) n += k;
  uint64_t sum = 0;
  for (size_t g = 0; g < G; g++) {
    if (g % PER_SEG == 0) sum = 0;
    for (size_t t = 0; t < T; t++) { uint64_t k = at[t * G + g]; at[t * G + g] = sum; sum += k; }
    end_[g] = sum;
    if ((g + 1) % PER_SEG == 0 && !(seg_[g / PER_SEG] = (char*)malloc((size_t)sum + 1))) throw std::bad_alloc();
  }
  c.plan();
  in_parallel(T, [&](size_t t) {
    uint64_t* to = &at[t * G];
    each(t, [&](uint64_t row, const char* p, uint32_t len) {
      const uint32_t g = group[row], r = (uint32_t)row;
      char* o = seg_[g / PER_SEG] + to[g];
      to[g] += 8 + len;
      memcpy(o, &r, 4);
      memcpy(o + 4, &len, 4);
      memcpy(o + 8, p, len);
    }, true);
  });
}

template <class I> std::unique_ptr<LazyCol> LazyCol::pick(const I* row, uint64_t count) const {
  std::unique_ptr<LazyCol> out(new LazyCol);
  out->n = count;
  out->latin1 = latin1;
  out->threads = threads;
  // The block of every 1024th row, so that any row is found in a step or two.
  std::vector<uint32_t> first((size_t)(n >> 10) + 1);
  for (size_t i = 0, b = 0; i < first.size(); i++) {
    while (b + 1 < blocks.size() && blocks[b + 1].row0 <= (uint64_t)i << 10) b++;
    first[i] = (uint32_t)b;
  }
  struct Str { const char* p; uint32_t len, na; };   // before the text is known, p is its end in ends
  const uint32_t STEP = 8192;
  const uint64_t MOST = (uint64_t)1 << 30;           // text per block, whose ends have 31 bits
  std::mutex mu;
  std::atomic<uint64_t> next{0};
  std::atomic<bool> failed{false};
  auto copy = [&](const Str* s, uint32_t m, uint64_t row0, uint64_t text) {
    const size_t size = (size_t)m * 4 + (size_t)text;
    char* to = (char*)malloc(size + 1);
    if (!to) throw std::bad_alloc();
    Block b;
    b.row0 = row0; b.nrow = m; b.ends = (uint32_t*)to; b.bytes = to + (size_t)m * 4;
    char* q = to + (size_t)m * 4;
    uint64_t blank = 0;
    for (uint32_t i = 0; i < m; i++) {
      if (s[i].len) memcpy(q, s[i].p, s[i].len);
      q += s[i].len;
      blank += !s[i].len && !s[i].na;
      ((uint32_t*)to)[i] = (uint32_t)(q - b.bytes) | s[i].na;
    }
    std::lock_guard<std::mutex> g(mu);
    try { out->blocks.push_back(b); out->mem.push_back(to); } catch (...) { free(to); throw; }
    out->blanks += blank;
    out->bytes += size;
    live_bytes += size;
  };
  auto work = [&] {
    std::vector<Str> s(STEP);
    std::vector<const Block*> in(STEP);
    for (uint64_t i0; !failed && (i0 = next.fetch_add(STEP)) < count;) {
      const uint32_t m = (uint32_t)std::min<uint64_t>(STEP, count - i0);
      const Block* b = blocks.data();
      for (uint32_t i = 0; i < m; i++) {
        const double r = (double)row[i0 + i];
        in[i] = nullptr;
        if (!(r >= 1 && r <= (double)n)) continue;
        const uint64_t k = (uint64_t)r - 1;
        if (k - b->row0 >= b->nrow) {   // also if k is smaller
          b = &blocks[first[(size_t)(k >> 10)]];
          while (k - b->row0 >= b->nrow) b++;
        }
        in[i] = b;
        s[i].p = (const char*)(b->ends + (k - b->row0));
        __builtin_prefetch(s[i].p);
      }
      uint32_t from = 0;
      uint64_t text = 0;
      for (uint32_t i = 0; i < m; i++) {
        if (!in[i]) { s[i] = Str{nullptr, 0, NA_BIT}; continue; }
        const uint32_t* e = (const uint32_t*)s[i].p;
        const uint32_t start = in[i]->start((uint32_t)(e - in[i]->ends));
        s[i] = Str{in[i]->bytes + start, (*e & ~NA_BIT) - start, *e & NA_BIT};
        __builtin_prefetch(s[i].p);
        if (i > from && text + s[i].len > MOST) { copy(&s[from], i - from, i0 + from, text); from = i; text = 0; }
        text += s[i].len;
      }
      copy(&s[from], m - from, i0 + from, text);
    }
  };
  const uint64_t T = std::max<uint64_t>(1, std::min<uint64_t>((uint64_t)threads, count / 50000));
  in_parallel((size_t)T, [&](size_t) { try { work(); } catch (...) { failed = true; } });
  if (failed) throw std::bad_alloc();
  std::sort(out->blocks.begin(), out->blocks.end(), [](const Block& a, const Block& b) { return a.row0 < b.row0; });
  return out;
}
template std::unique_ptr<LazyCol> LazyCol::pick(const int*, uint64_t) const;
template std::unique_ptr<LazyCol> LazyCol::pick(const double*, uint64_t) const;

char* StrCol::arena(size_t n) {
  if (n > acap_ - aused_) {
    size_t sz = std::max(anext_, n);
    anext_ = std::min<size_t>(anext_ * 2, (size_t)4 << 20);
    char* m = (char*)malloc(sz);
    if (!m) throw std::bad_alloc();
    std::lock_guard<std::mutex> g(lazy_->mu);
    lazy_->mem.push_back(m);
    lazy_->bytes += sz;
    live_bytes += sz;
    arena_ = m;
    acap_ = sz;
    aused_ = 0;
  }
  return arena_ + aused_;
}

static inline uint64_t slot_hash(uint64_t a, uint64_t b, uint32_t len) { return len <= 16 ? hash_short(a, b, len) : a; }

template <class Slot, class H> static void grow_table(std::vector<Slot>& tab, H hash) {
  std::vector<Slot> t(tab.size() * 4, Slot());
  size_t mask = t.size() - 1;
  for (const Slot& s : tab) if (s.code) {
    size_t i = (size_t)hash(s) & mask;
    while (t[i].code) i = (i + 1) & mask;
    t[i] = s;
  }
  tab.swap(t);
}

// ---- dictionary columns ----
size_t DictCol::limit = 60000;
// Large ones are mapped: malloc() would keep them in the arena of the thread that asked first.
Codes::~Codes() {
#ifdef __linux__
  if (size) { munmap(p, size); return; }
#endif
  free(p);
}
Codes::Codes(uint64_t n, int width) : width(width) {
  const size_t bytes = (size_t)n * (size_t)width + 1;
#ifdef __linux__
  if (bytes >= (size_t)1 << 20) {
    void* m = mmap(nullptr, bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (m == MAP_FAILED) throw std::bad_alloc();
    p = (char*)m;
    size = bytes;
    return;
  }
#endif
  p = (char*)malloc(bytes);
  if (!p) throw std::bad_alloc();
}

void DictCol::merge(const Entry* e, size_t n, const char* from, uint64_t row0, std::vector<uint32_t>& codes) {
  std::lock_guard<std::mutex> g(mu_);
  if (tab_.empty()) tab_.assign(64, Slot());
  for (const Entry* end = e + n; e < end; e++) {
    const size_t mask = tab_.size() - 1;
    if (e + 8 < end) __builtin_prefetch(&tab_[(size_t)e[8].h & mask]);
    const char* p = from + e->off;
    size_t i = (size_t)e->h & mask;
    uint32_t code = 0;
    for (; tab_[i].code; i = (i + 1) & mask) {
      uint32_t len;
      if (tab_[i].h != e->h) continue;
      const char* q = text(tab_[i].code - 1, &len);
      if (len == e->len && (!len || memcmp(q, p, len) == 0)) { code = tab_[i].code; break; }
    }
    if (!code) {
      pool_.insert(pool_.end(), p, p + e->len);
      end_.push_back(pool_.size());
      row_.push_back(row0 + e->row);
      code = (uint32_t)end_.size();
      tab_[i] = Slot{e->h, code};
      if (end_.size() * 2 > tab_.size()) grow_table(tab_, [](const Slot& s) { return s.h; });
    }
    codes.push_back(code);
  }
  if (end_.size() > limit && end_.size() * 8 > n_) full_ = true;
}

template <class T> static void narrow(const uint32_t* from, char* to, size_t n) {
  for (size_t i = 0; i < n; i++) { const T x = (T)from[i]; memcpy(to + i * sizeof(T), &x, sizeof(T)); }
}

void DictCol::store(const uint32_t* codes, uint64_t row0, uint32_t nrow) {
  uint32_t any = 0;
  for (uint32_t r = 0; r < nrow; r++) any |= codes[r];
  int w = any < 256 ? 1 : any < 65536 ? 2 : 4;
  char* to;
  {
    std::lock_guard<std::mutex> g(mu_);
    w = width_ = std::max(w, width_);
    if (!part_[w / 2]) part_[w / 2].reset(new Codes(n_, w));
    to = part_[w / 2]->p + row0 * (uint64_t)w;
    pieces.push_back(Piece{row0, nrow, w});
  }
  if (w == 1) narrow<uint8_t>(codes, to, nrow);
  else if (w == 2) narrow<uint16_t>(codes, to, nrow);
  else memcpy(to, codes, (size_t)nrow * 4);
}

std::unique_ptr<Codes> DictCol::finish() {
  const int w = width_;
  if (!part_[w / 2]) part_[w / 2].reset(new Codes(n_, w));
  char* to = part_[w / 2]->p;
  for (const Piece& b : pieces) {
    if (b.width == w) continue;
    const Codes& from = *part_[b.width / 2];
    for (uint64_t i = b.row0; i < b.row0 + b.nrow; i++) {
      const uint32_t x = from.at(i);
      memcpy(to + i * (uint64_t)w, &x, (size_t)w);
    }
  }
  return std::move(part_[w / 2]);
}

void DictCol::write(const Piece& b, StrCol& to) const {
  const Codes& from = *part_[b.width / 2];
  for (uint64_t i = b.row0; i < b.row0 + b.nrow; i++) {
    const uint32_t x = from.at(i);
    uint32_t len;
    if (!x) { to.add_na(); continue; }
    const char* p = text(x - 1, &len);
    to.add(p, len);
  }
}

void StrCol::begin(DictCol* dict, LazyCol* lazy, uint64_t row0, uint32_t nrow) {
  shared_ = dict; lazy_ = lazy; row0_ = row0; nrow_ = nrow;
  r_ = 0;
  pos_ = 0;
  if (mode == S_DICT && dict->full()) mode = S_BLOCK;
  if (mode == S_DICT) {
    if (tab_.empty() || shared_code_.size() > 65536) {
      tab_.assign(nrow < 128 ? 64 : 256, Slot());
      shared_code_.assign(1, 0);   // missing values
      pool_.clear();
    }
    fresh_.clear();
    text_.clear();
    if (codes_.size() < nrow) codes_.resize(nrow);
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
  // No branch depends on the length, which is hard to predict, unless it is above 16.
  const bool brief = len <= 16;
  uint64_t a, b = 0;
  if (__builtin_expect(brief, 1)) {
    a = load8(p) & MASKS.m[len][0];
    b = load8(p + 8) & MASKS.m[len][1];
  } else {
    a = hash_fast(p, len);
  }
  const uint64_t h = slot_hash(a, b, len);
  size_t mask = tab_.size() - 1, i = (size_t)h & mask;
  for (;; i = (i + 1) & mask) {
    const Slot& s = tab_[i];
    if (!s.code) break;
    if (brief ? ((s.a ^ a) | (s.b ^ b) | (s.len ^ len)) == 0
              : s.a == a && s.len == len && memcmp(pool_.data() + s.b, p, len) == 0) {
      codes_[r_++] = s.code;
      return;
    }
  }
  if (!brief) { b = pool_.size(); pool_.insert(pool_.end(), p, p + len); }
  fresh_.push_back(Entry{h, (uint32_t)text_.size(), len, r_});
  text_.insert(text_.end(), p, p + len);
  const uint32_t code = (uint32_t)(shared_code_.size() + fresh_.size() - 1);
  tab_[i] = Slot{a, b, len, code};
  codes_[r_++] = code;
  if ((size_t)code * 2 > tab_.size()) grow_table(tab_, [](const Slot& s) { return slot_hash(s.a, s.b, s.len); });
}

inline void StrCol::add_na() {
  if (mode == S_DICT) codes_[r_++] = 0;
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
  if (!nrow_) return;
  if (mode == S_DICT) {
    if (!fresh_.empty()) shared_->merge(fresh_.data(), fresh_.size(), text_.data(), row0_, shared_code_);
    for (uint32_t r = 0; r < nrow_; r++) codes_[r] = shared_code_[codes_[r]];
    shared_->store(codes_.data(), row0_, nrow_);
    return;
  }
  aused_ = (size_t)(bytes_ - arena_) + ((pos_ + 3) & ~(size_t)3);
  if (aused_ > acap_) aused_ = acap_;
  Block b;
  b.row0 = row0_; b.nrow = nrow_; b.ends = ends_; b.bytes = bytes_;
  std::lock_guard<std::mutex> g(lazy_->mu);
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
  if (chore && !pool.empty()) {
    const std::function<void()> f = std::move(chore);
    chore = nullptr;
    try { f(); } catch (const Error& e) { fail(e.msg); }   // the threads have to be joined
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
    if (opt.probe && !f.id && !Source::plain(f.path.c_str())) throw Error{"not a plain file"};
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

void Engine::parse(const std::function<void()>& meanwhile) {
  if (!json()) odd_.assign(chunks.size() * ((cols.size() + 7) / 8), 0);
  const int T = nthreads(std::min<uint64_t>(todo(), chunks.size() * opt.chunk));   // less with n_max
  while ((int)workers_.size() < T) workers_.emplace_back(new Worker);
  for (Col& c : cols) {
    if (!c.active) continue;
    c.cur = c.type;
    if (c.type != T_STR) continue;
    c.lazy.reset(new LazyCol);
    if (c.strmode == S_DICT) c.dict.reset(new DictCol(nrow));
  }
  for (auto& w : workers_) {
    w->str.clear();
    w->str.resize(cols.size());
    for (size_t j = 0; j < cols.size(); j++) w->str[j].mode = cols[j].strmode;
    w->extra.clear();
  }
  std::atomic<size_t> next{0};
  run(T, [&](int id) {
    if (!id) meanwhile();
    for (size_t i; !stop_ && (i = next++) < chunks.size();) {
      const Chunk& c = chunks[i];
      poll();
      if (!c.nrow) continue;
      try {
        named(c.file, [&] {
          if (json()) read_json(*workers_[(size_t)id], c);
          else read_delim(*workers_[(size_t)id], c);
        });
      } catch (const Error& e) { throw Error{e.msg, i + 1}; }
    }
  });
  for (size_t j = 0; j < cols.size(); j++) {
    Col& c = cols[j];
    if (!c.active || !c.dict) continue;
    if (c.lazy->blocks.empty()) { c.lazy.reset(); continue; }
    // Too many distinct values after all: what was read before that became clear follows suit.
    c.dict->seal();
    each(0, c.dict->pieces.size(), std::min(nthreads(nrow * 8), (int)workers_.size()), [&](Worker& w, size_t i) {
      const DictCol::Piece& b = c.dict->pieces[i];
      StrCol& s = w.str[j];
      s.mode = S_BLOCK;
      s.begin(nullptr, c.lazy.get(), b.row0, b.nrow);
      c.dict->write(b, s);
      s.end();
    });
    c.dict.reset();
    c.dest = nullptr;
    c.strmode = S_BLOCK;
    c.keep_lazy = opt.lazy;
  }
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
void Engine::convert(Worker& w, size_t j, const Chunk& c) {
  Col& k = cols[j];
  const size_t n = c.nrow;
  if (k.type == T_STR) {   // nothing but missing values; the calling thread may be setting k.dest
    StrCol& s = w.str[j];
    s.begin(k.dict.get(), k.lazy.get(), c.row0, c.nrow);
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

// Past the cache, if the processor can: what is there now need not be fetched, and the threads
// are limited by the speed of the memory.
template <class F> static void write_rows(uint64_t a, uint64_t b, const void** to, F f) {
#ifdef __x86_64__
  for (uint64_t r = a; r < b; r++) _mm_stream_si64((long long*)(to + r), (long long)f(r));
  _mm_sfence();
#else
  for (uint64_t r = a; r < b; r++) to[r] = f(r);
#endif
}

// The threads write to R vectors here, without R's write barrier. The caller has set one
// element to each string through that barrier, and does nothing with R in the meantime.
void Engine::expand() {
  struct Task { Col* c; std::unique_ptr<Codes> codes; };
  std::vector<Task> all;
  for (Col& c : cols) if (c.active && c.dict) all.push_back(Task{&c, c.dict->finish()});
  const uint64_t step = 65536, each = (nrow + step - 1) / step;
  std::atomic<uint64_t> next{0};
  run(nthreads(nrow * all.size() * 2), [&](int) {
    for (uint64_t i; (i = next++) < each * all.size();) {
      const Task& t = all[i / each];
      const void* const* from = t.c->strings.data();
      const void** to = (const void**)t.c->dest;
      const uint64_t a = i % each * step, b = std::min(nrow, a + step);
      const char* p = t.codes->p;
      if (t.codes->width == 1) write_rows(a, b, to, [&](uint64_t r) { return from[(uint8_t)p[r]]; });
      else if (t.codes->width == 2) write_rows(a, b, to, [&](uint64_t r) { return from[load2(p + 2 * r)]; });
      else write_rows(a, b, to, [&](uint64_t r) { return from[load4(p + 4 * r)]; });
    }
  });
  for (Task& t : all) t.c->dict.reset();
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
