// The multithreaded reader. Nothing in here calls the R API; the glue in
// rinit.cpp allocates the columns and makes the strings.
#ifndef READFAST_ENGINE_H
#define READFAST_ENGINE_H
#include "common.h"
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <deque>
#include <functional>
#include <memory>
#include <mutex>
#include <string>
#include <thread>
#include <unordered_map>
#include <vector>

namespace rf {

static const size_t LEAD = 64;    // readable bytes in front of a chunk
static const size_t PAD = 256;    // readable bytes behind it
static const uint32_t NA_BIT = 0x80000000u;

struct Error {
  std::string msg;
  uint64_t at;   // of several errors in one read, the one with the lowest `at` is reported
  Error(std::string m, uint64_t at = 0) : msg(std::move(m)), at(at) {}
};

// A vector whose resize() leaves new elements as they are. There must be room for as many
// separators as there are bytes, and memory that is never written to costs nothing.
template <class T> struct Raw : std::allocator<T> {
  template <class U> struct rebind { typedef Raw<U> other; };
  Raw() {}
  template <class U> Raw(const Raw<U>&) {}
  template <class U> void construct(U*) {}
  template <class U, class V> void construct(U* p, V&& v) { *p = std::forward<V>(v); }
};
typedef std::vector<uint32_t, Raw<uint32_t>> Index;

// ---- input ----
struct Source {
  int fd = -1;
  void* handle = nullptr;   // Windows
  const char* mem = nullptr;
  uint64_t size = 0;
  uint64_t id = 0;          // tells whether a path still leads to the same file
  mutable std::atomic<bool> ended{false};   // the last byte has been read
  static bool plain(const char* path);   // a regular file with something in it?
  bool open_file(const char* path);
  void close_file();
  void read(uint64_t off, char* dst, size_t n) const;  // throws Error
  ~Source() { close_file(); }
};

// A window of the file. p[0] is the byte at `off`; p[-LEAD .. avail+PAD) is readable.
struct Buf {
  char* mem = nullptr;
  size_t cap = 0;
  char* p = nullptr;
  uint64_t off = 0;
  size_t avail = 0;
  bool eof = false;
  void reserve(size_t n);   // room for n bytes from p, keeping content
  void load(const Source& s, uint64_t at, size_t n, uint64_t start, char eol);
  void more(const Source& s, size_t n, char eol);
  void pad(char eol);
  ~Buf();
};

// ---- strings ----
// Strings of one column from one chunk: string r is bytes[ends[r-1], ends[r]).
struct Block {
  uint64_t row0 = 0;
  uint32_t nrow = 0;
  const uint32_t* ends = nullptr;
  const char* bytes = nullptr;
  uint32_t start(uint32_t r) const { return r ? ends[r - 1] & ~NA_BIT : 0; }
};

// The strings of a column, regrouped by their place in R's string table. See "making many
// strings" in rinit.cpp. Each entry is the row (4 bytes), the length (4 bytes) and the text.
struct LazyCol;
struct Grouped {
  static const int GROUPS = 2048, PER_SEG = 64;   // memory is held in segments of 64 groups
  uint64_t n = 0;                                 // strings, without missing and empty ones
  ~Grouped();
  void build(LazyCol& c, uint64_t total);         // takes the text. total: strings about to be made
  const char* begin(int g) const { return seg_[g / PER_SEG] + (g % PER_SEG ? end_[g - 1] : 0); }
  const char* end(int g) const { return seg_[g / PER_SEG] + end_[g]; }
  void drop(int seg);
 private:
  char* seg_[GROUPS / PER_SEG] = {};
  uint64_t end_[GROUPS] = {};
};

// Column whose R strings are only created when something looks at them.
struct LazyCol {
  std::mutex mu;               // for blocks, mem, bytes and blanks while reading
  std::vector<Block> blocks;   // sorted by row0 once the read has finished
  std::vector<char*> mem;
  uint64_t bytes = 0;          // allocated
  uint64_t n = 0;
  uint64_t blanks = 0;         // non-missing "" values
  bool latin1 = false;
  uint64_t made = 0;           // R strings created one at a time so far
  uint64_t picked = 0;         // rows copied by pick() so far
  int threads = 1;             // for regrouping
  std::unique_ptr<Grouped> grouped;
  // The given rows, counted from 1, as a column of their own. Other numbers are missing values.
  template <class I> std::unique_ptr<LazyCol> pick(const I* row, uint64_t count) const;
  // To give up the text on the way: plan() first, then done_with() each block, on any thread.
  void plan();
  void done_with(size_t block);
  bool giving_up() const { return !uses.empty(); }
  void drop_blocks();
  ~LazyCol();
 private:
  std::vector<std::atomic<uint32_t>> uses;   // blocks still to come in each element of mem
  std::vector<uint32_t> where;               // two elements of mem for each block: ends, bytes
};
extern std::atomic<uint64_t> live_bytes;  // held by all LazyCol objects

// S_DICT: few distinct values, kept once each in a DictCol.
// S_BLOCK: many distinct values, kept as text in a LazyCol.
enum StrMode : uint8_t { S_DICT, S_BLOCK };

// A row of a dictionary column is a number of 1, 2 or 4 bytes: 0 for a missing value, else k
// for the k-th distinct string.
struct Codes {
  int width;
  char* p;
  size_t size = 0;   // if mapped
  Codes(uint64_t n, int width);
  Codes(const Codes&) = delete;
  ~Codes();
  uint32_t at(uint64_t i) const {
    return width == 1 ? (uint8_t)p[i] : width == 2 ? load2(p + 2 * i) : load4(p + 4 * i);
  }
};

// A string that a worker saw for the first time: its hash, place, length and row in the chunk.
struct Entry { uint64_t h; uint32_t off, len, row; };

// The dictionary and the codes of a column while it is read. The width can turn out too small
// at any time, so there is an array for each, and memory is only used where they are written.
// With more than `limit` distinct strings, and fewer than 8 rows for each, the column goes on as
// text, in a LazyCol.
class StrCol;
class DictCol {
 public:
  struct Piece { uint64_t row0; uint32_t nrow; int width; };
  static size_t limit;
  explicit DictCol(uint64_t n) : n_(n) {}
  // Finds or adds n strings and appends their codes.
  void merge(const Entry* e, size_t n, const char* text, uint64_t row0, std::vector<uint32_t>& codes);
  void store(const uint32_t* codes, uint64_t row0, uint32_t nrow);
  std::vector<Piece> pieces;                                        // one for each store()
  bool full() const { return full_.load(std::memory_order_relaxed); }
  std::unique_ptr<Codes> finish();                                  // after the last store()
  void seal() { pool_.insert(pool_.end(), 32, 0); }                 // before write()
  void write(const Piece& b, StrCol& to) const;
  size_t size() const { return end_.size(); }
  uint64_t row(size_t k) const { return row_[k]; }                  // one that has string k
  const char* text(size_t k, uint32_t* len) const {
    const uint64_t s = k ? end_[k - 1] : 0;
    *len = (uint32_t)(end_[k] - s);
    return pool_.data() + s;
  }
 private:
  struct Slot { uint64_t h; uint32_t code; };
  uint64_t n_;
  std::atomic<bool> full_{false};
  std::mutex mu_;
  std::vector<Slot> tab_;
  std::vector<uint64_t> end_, row_;
  std::vector<char> pool_;
  std::unique_ptr<Codes> part_[3];
  int width_ = 1;
};

// Collects the strings of one column in one worker.
class StrCol {
 public:
  StrMode mode = S_DICT;
  void begin(DictCol* dict, LazyCol* lazy, uint64_t row0, uint32_t nrow);
  void add(const char* p, uint32_t len);
  void add_na();
  void add_unescaped(const char* p, uint32_t len, char quote);  // collapses doubled quotes
  // The next n values of a JSON column, at the places in `at` that read_json() describes.
  // backslash: some of them may have escapes.
  void push(const char* buf, const uint32_t* at, uint32_t n, bool backslash, bool latin1);
  void end();
 private:
  // Up to 16 bytes are kept right here, with zeros behind them. For longer strings a is the
  // hash and b the place in pool_.
  struct Slot { uint64_t a, b; uint32_t len, code; };
  DictCol* shared_ = nullptr;
  LazyCol* lazy_ = nullptr;
  uint32_t r_ = 0, nrow_ = 0;
  uint64_t row0_ = 0;
  // dictionary: the part of it that this worker has seen, with codes of its own. Those become
  // the shared ones at the end of a chunk, so that workers seldom wait for each other.
  std::vector<uint32_t> codes_, shared_code_;
  std::vector<Slot> tab_;
  std::vector<Entry> fresh_;   // new in this chunk
  std::vector<char> text_;
  std::vector<char> pool_;
  // blocks
  uint32_t* ends_ = nullptr;
  char* bytes_ = nullptr;
  size_t pos_ = 0, room_ = 0;
  uint64_t blanks_ = 0;
  char* arena_ = nullptr;
  size_t acap_ = 0, aused_ = 0, anext_ = 65536;
  std::vector<char> tmp_;
  void grow_bytes(size_t need);
  char* arena(size_t n);
};

// ---- columns ----
struct Col {
  std::string name;
  Type type = T_NA;
  bool forced = false;   // type given by the user: bad values become NA
  bool active = true;    // parsed in the current pass
  bool late = false;     // text that the sample did not show as such everywhere
  void* dest = nullptr;
  bool kept = false;     // values of the last pass, when the type was `from`, are still of use
  Type from = T_NA;
  const int32_t* old = nullptr;         // integers of the last pass, to be converted
  StrMode strmode = S_DICT;
  bool keep_lazy = false;               // S_BLOCK: leave the strings for later
  std::unique_ptr<LazyCol> lazy;
  std::unique_ptr<DictCol> dict;
  std::vector<const void*> strings;     // S_DICT: the R string for each code
  std::atomic<uint8_t> cur{T_NA};       // widest type seen
  std::atomic<uint64_t> nbad{0}, bad_row{UINT64_MAX};
  std::atomic<bool> inexact{false};     // whole numbers above 2^53 stored as double
  std::atomic<bool> blank{false};       // only blanks so far, and blanks are not missing
  // Hashes of some of the strings, with the number of the stretch they are from in the low 6 bits.
  std::vector<uint64_t> sample;
  uint32_t looked = 0;                  // stretches whose strings, if any, are in it
  void saw(uint64_t hash, size_t stretch) { sample.push_back((hash & ~(uint64_t)63) | stretch); }
  void widen(Type t) {
    uint8_t c = cur.load(std::memory_order_relaxed);
    while (!cur.compare_exchange_weak(c, join((Type)c, t))) {}
  }
};

enum BigInt : uint8_t { BIG_DOUBLE, BIG_INT64, BIG_CHAR };
enum Format : uint8_t { F_AUTO, F_DELIM, F_JSON, F_NDJSON, F_LINES };

struct Options {
  Format format = F_AUTO;
  bool delim_auto = true, dec_auto = true;
  int header = -1;          // -1 auto, 0 no, 1 yes
  uint64_t skip = 0;
  std::string comment;
  uint64_t n_max = UINT64_MAX;
  bool fill = false;
  bool lazy = true;
  bool latin1 = false;
  bool all_char = false;    // no type guessing
  BigInt big = BIG_DOUBLE;
  int threads = 1;
  size_t chunk = 131072;
  bool probe = false;       // stop at files that need the help of R, such as compressed ones
};

enum QMode : uint8_t { Q_NONE, Q_FAST, Q_ODD };   // how to deal with quotes

// One of the files that become the data frame.
struct File {
  std::string path;
  std::string name;           // for messages
  const char* mem = nullptr;  // the contents, if they are in memory
  uint64_t size = 0, id = 0;
  uint64_t start = 0;         // first byte of data
  uint64_t row0 = 0, nrow = 0;
  size_t chunk0 = 0, nchunk = 0;
  Format format = F_AUTO;
  bool counted = false;       // `count` holds the rows of the whole file, which is one chunk
  Count count;
  bool array = false;         // JSON: the records are inside [ ]
  std::vector<uint32_t> pos;  // where column j is, if the order differs from the first file
  size_t at(size_t j) const { return j < pos.size() ? pos[j] : j; }
};

struct Chunk {
  uint64_t off;
  uint64_t row0;
  uint32_t total;   // rows that start in this chunk
  uint32_t nrow;    // of which wanted (n_max)
  uint32_t first, last;  // JSON: offsets of the first and last record
  uint8_t state;    // state of step() at the first byte
  QMode quotes;
  bool blank;       // contains blank lines
  uint32_t file;
};

struct Watch {
  virtual bool interrupted() = 0;
  virtual ~Watch() {}
};

struct Worker {
  Source src;             // the file it is working on, if there are several
  uint32_t file = UINT32_MAX;
  Buf buf, alt;
  Index idx, idx2;
  std::vector<StrCol> str;
  std::vector<double> scratch;
  struct Extra { Type type; uint64_t row; };
  std::unordered_map<std::string, Extra> extra;   // JSON keys the sample did not show
  // JSON, see read_json():
  std::unique_ptr<uint32_t[]> tokens;   // not a vector, which would write to all of it
  size_t ntokens = 0;
  std::vector<uint32_t> at;             // places of the values of some rows, by column
  struct Key { uint64_t h; const std::string* raw; uint32_t col; };
  std::vector<Key> keys;                // the columns of the keys, by hash
  size_t nkeys = 0;
  struct Name {                         // what is needed to recognize the key of a column
    uint64_t first, last, mask;   // the first and last 8 characters, up to the closing quote
    uint32_t n, back;             // length, where the last 8 start
    const char* text;
    uint32_t follow;              // the column that came after it the last time
  };
  std::vector<Name> names;        // the first stands for the start of a record
};

// A chunk split into fields.
struct Fields {
  const char* buf;
  const uint32_t* ix;   // ix[-1] is the separator in front of the first field
  const uint32_t* end;
  uint32_t nrow;
  bool cr;
};

class Engine {
 public:
  std::vector<File> files;
  Dialect d;
  Options opt;
  std::deque<Col> cols;   // deque: Col is not movable
  std::vector<Chunk> chunks;
  uint64_t nrow = 0;
  uint64_t row_bytes = 0;           // rough length of a row of text, 0 if not known
  std::function<void()> chore;      // runs once in the calling thread, while others count
  std::string err;
  Watch* watch = nullptr;           // asked now and then whether to stop

  void detect();                    // dialect, header, names
  void count();                     // rows per chunk
  void infer();                     // column types from a sample
  // Fills the active columns, except those with a dictionary. The calling thread first runs
  // `meanwhile`, while the others work.
  void parse(const std::function<void()>& meanwhile);
  void expand();                    // fills those, once dest and strings are set
  bool settle();                    // after parse(): true if another pass is needed
  int json_column(const std::string& raw, bool add = true);   // the column for a key, or -1
  bool extend = true;               // JSON: keys missing from the sample become columns
  Type all_type = T_NA;             // JSON: the type the user wants for all columns, if any
  bool ended() const { return src_.ended; }   // one file: was its last byte looked at?
  int nthreads(uint64_t bytes) const;
  bool int64(const Col& c) const { return opt.big == BIG_INT64 || (c.forced && c.type == T_I64); }
  bool json() const { return opt.format == F_JSON || opt.format == F_NDJSON; }

 private:
  Source src_;            // stays open if there is just one file
  uint32_t open_ = UINT32_MAX;
  std::vector<std::string> head_;   // header of the first file
  std::string top_;                 // the same as it is in the file, with its line end
  bool header_ = false;
  bool crlf_ = false;
  std::atomic<bool> stop_{false};
  std::mutex mu_;
  uint64_t err_row_ = UINT64_MAX;
  std::vector<std::unique_ptr<Worker>> workers_;
  // For each chunk, a bit per column: whether some value did not fit the type, in this pass and
  // in the last one. If a type turns out to be too narrow, the other chunks need not be read again.
  std::vector<uint8_t> odd_, was_;

  const std::thread::id main_ = std::this_thread::get_id();
  std::chrono::steady_clock::time_point polled_ = std::chrono::steady_clock::now();
  void poll();              // for every chunk: throws if the user wants to stop
  void fail(const std::string& m, uint64_t row = 0);
  void check();
  template <class F> void run(int threads, F f);
  void each(size_t from, size_t to, int threads, const std::function<void(Worker&, size_t)>& f);
  void each_chunk(size_t from, size_t to, const std::function<void(Worker&, size_t)>& f);
  void each_file(const std::vector<uint32_t>& which, const std::function<void(Worker&, uint32_t)>& f);
  const Source& open(Worker& w, uint32_t file);
  uint64_t todo() const;
  size_t batch_end(size_t done, uint64_t rows) const;
  void layout();
  void number_rows();
  // Runs f. If there are several files, errors tell which one is to blame.
  template <class F> void named(uint32_t file, F f) {
    try { f(); }
    catch (const Error& e) {
      if (files.size() == 1) throw;
      throw Error{files[file].name + ": " + e.msg};
    }
  }

  // delimited text (delim.cpp)
  uint64_t top(const Source& s, Buf& b, bool first);
  void detect_first(Worker& w, uint32_t file);
  void detect_other(Worker& w, uint32_t file, uint32_t first);
  void unclosed(const File& f);
  void count_small(const Buf& b, File& f);
  Fields split(Worker& w, const Chunk& c, size_t span, bool known);
  void regularize(Worker& w, Fields* f, uint64_t row0);
  void read_delim(Worker& w, const Chunk& c);
  void look(bool again);
  void convert(Worker& w, size_t j, const Chunk& c);
  Type infer_col(Worker& w, Col& c, const Fields& f, size_t j, size_t from, Type t);
  size_t typed(Type t, const Fields& f, size_t j, size_t from, bool lz, void* dest, Col* col);
  void strings(StrCol& s, const Fields& f, size_t j);

  // JSON (json.cpp)
  bool detect_json(const char* p, size_t n, bool eof, File* f);   // false: needs a longer sample
  void count_json();
  void infer_json();
  void read_json(Worker& w, const Chunk& c);
  const char* load_records(Worker& w, const Chunk& c, size_t span, const char** stop = nullptr);
  void index_keys(Worker& w);
  bool merge_extra();
  std::unordered_map<std::string, int> keys_;   // raw key to column
  std::unordered_map<std::string, int> names_;  // the same without escapes
  std::vector<std::string> quoted_;             // raw key of each column, closing quote, padding
};

int file_kind(const char* p, size_t n);   // from the first bytes: 1 plain, 2 compressed, 3 zip, 4 gzip
uint64_t hash_bytes(const char* p, size_t n);
char* unescape(const char* p, const char* e, char* out, bool latin1);   // JSON; out needs room for e - p + 8
std::string utf8(const std::string& x, bool latin1);   // text of the file for messages

// Decompresses a gzip file of one or more members (inflate.cpp). get() returns the next input,
// 0 at the end. put() takes the output in pieces and returns false to stop there.
void gunzip(const std::function<size_t(char*, size_t)>& get, const std::function<bool(const char*, size_t)>& put);
std::string format(const char* fmt, ...);

}  // namespace rf
#endif
