// The only file that talks to R: arguments in, columns out, and the lazy string class.
#include "engine.h"
#include <algorithm>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <thread>
#ifdef _WIN32
#define FSEEK(f, o) _fseeki64(f, o, SEEK_SET)
#else
#define FSEEK(f, o) fseeko(f, (off_t)(o), SEEK_SET)
#endif
#ifdef __linux__
#include <sched.h>
#endif
#include <sys/types.h>
#include <sys/stat.h>
#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Altrep.h>
#include <R_ext/Memory.h>
#include <R_ext/Rdynload.h>
#include <R_ext/Visibility.h>

namespace rf { const Kernels* K = &kernels_base; }
using namespace rf;

// ---- lazy strings ----
// data1: external pointer to a LazyCol, cleared once every string exists. It then protects a
//        vector with all of them, and before that the strings made so far (or NULL), in a list
//        with PAGE strings per element. "" marks the ones still to do.
// data2: if many strings were made together, the same strings in the order they were made. While
//        strings are made in row order, the vector with all of them: should that fail halfway,
//        the text of some is gone already.
static R_altrep_class_t lazy_class, nogc_class;

static LazyCol* lazy_of(SEXP x) { return (LazyCol*)R_ExternalPtrAddr(R_altrep_data1(x)); }
static SEXP strings_of(SEXP x) { return R_ExternalPtrProtected(R_altrep_data1(x)); }
static void lazy_free(SEXP p) {
  delete (LazyCol*)R_ExternalPtrAddr(p);
  R_ClearExternalPtr(p);
}
static R_xlen_t lazy_length(SEXP x) {
  LazyCol* L = lazy_of(x);
  return L ? (R_xlen_t)L->n : XLENGTH(strings_of(x));
}
static inline SEXP make(const LazyCol* L, const Block& b, uint32_t r) {
  uint32_t e = b.ends[r];
  if (e & NA_BIT) return NA_STRING;
  uint32_t s = b.start(r);
  return Rf_mkCharLenCE(b.bytes + s, (int)(e - s), L->latin1 ? CE_LATIN1 : CE_UTF8);
}
static void check_text(const LazyCol* L) {   // regrouping gives up the text while making strings
  if (L->blocks.empty()) Rf_error("The strings of this column were lost when R ran out of memory. Read the file again.");
}
static SEXP lazy_make(SEXP x, const LazyCol* L, uint64_t i) {
  check_text(L);
  size_t lo = 0, hi = L->blocks.size();
  while (hi - lo > 1) {
    size_t m = (lo + hi) / 2;
    if (L->blocks[m].row0 <= i) lo = m; else hi = m;
  }
  if (!L->blocks[lo].ends) return STRING_ELT(R_altrep_data2(x), (R_xlen_t)i);   // made before something went wrong
  return make(L, L->blocks[lo], (uint32_t)(i - L->blocks[lo].row0));
}
static const R_xlen_t PAGE = 512;
static SEXP lazy_page(SEXP x, const LazyCol* L, R_xlen_t i) {   // looking at one string takes little memory
  SEXP all = strings_of(x);
  if (all == R_NilValue) {
    all = PROTECT(Rf_allocVector(VECSXP, (R_xlen_t)L->n / PAGE + 1));
    R_SetExternalPtrProtected(R_altrep_data1(x), all);
    UNPROTECT(1);
  }
  SEXP c = VECTOR_ELT(all, i / PAGE);
  if (c == R_NilValue) {
    c = Rf_allocVector(STRSXP, PAGE);
    SET_VECTOR_ELT(all, i / PAGE, c);
  }
  return c;
}

// ---- making many strings ----
// R keeps every distinct string in one hash table and adds to it from one thread only. In row
// order each new string lands somewhere else in the table, which with millions of them means
// several cache misses for each. So other threads first group the text by place in the table,
// and the strings are then made group by group. That takes about half the time.
//
// By itself that would slow down every later garbage collection. The collector visits strings
// by following a column, so in row order, while they now lie in memory in the order they were
// made. So each column gets a second vector with its strings in that order, for 8 bytes per
// string, which the collector sees first. Collections then take about as long as for strings
// made in row order.
static uint64_t MANY = 1000000;   // with fewer, row order is faster

struct Making {
  LazyCol* const* col;
  const SEXP *to, *list;   // strings in row order, and in the order they are made
  R_xlen_t* k;             // position in list
  int ncol;
  Watch* watch;         // if not null, asked now and then whether to stop
};

static bool regroup(LazyCol* L, SEXP to, uint64_t total) {
  for (const Block& b : L->blocks)
    for (uint32_t r = 0; r < b.nrow; r++)
      if (b.ends[r] & NA_BIT) SET_STRING_ELT(to, (R_xlen_t)(b.row0 + r), NA_STRING);
  try {
    std::unique_ptr<Grouped> g(new Grouped);
    g->build(*L, total);
    L->grouped = std::move(g);
  } catch (...) { return false; }
  L->drop_blocks();
  return true;
}
static void make_grouped(const Making& m) {
  for (int g = 0; g < Grouped::GROUPS; g++) {
    for (int j = 0; j < m.ncol; j++) {
      const LazyCol* L = m.col[j];
      const cetype_t enc = L->latin1 ? CE_LATIN1 : CE_UTF8;
      const SEXP* v = STRING_PTR_RO(m.to[j]);
      const char *p = L->grouped->begin(g), *end = L->grouped->end(g), *ahead = p;
      for (int i = 0; i < 12 && ahead < end; i++) ahead += 8 + load4(ahead + 4);
      while (p < end) {
        if (ahead < end) { __builtin_prefetch(v + load4(ahead), 1); ahead += 8 + load4(ahead + 4); }
        const uint32_t row = load4(p), len = load4(p + 4);
        SEXP s = Rf_mkCharLenCE(p + 8, (int)len, enc);
        if (v[row] == R_BlankString) SET_STRING_ELT(m.to[j], (R_xlen_t)row, s);
        SET_STRING_ELT(m.list[j], m.k[j]++, s);
        p += 8 + len;
      }
    }
    if ((g + 1) % Grouped::PER_SEG == 0) {
      for (int j = 0; j < m.ncol; j++) m.col[j]->grouped->drop(g / Grouped::PER_SEG);
      if (m.watch && m.watch->interrupted()) return;
    }
  }
}
static bool plan(LazyCol* L) { try { L->plan(); return true; } catch (...) { return false; } }
static void make_in_order(LazyCol* L, SEXP to) {
  const bool give = L->giving_up() || plan(L);   // the former if an earlier attempt failed
  for (size_t k = 0; k < L->blocks.size(); k++) {
    Block& b = L->blocks[k];
    if (!b.ends) continue;
    for (uint32_t r = 0; r < b.nrow; r++) {
      R_xlen_t i = (R_xlen_t)(b.row0 + r);
      if (STRING_ELT(to, i) == R_BlankString) SET_STRING_ELT(to, i, make(L, b, r));
    }
    if (give) { L->done_with(k); b.ends = nullptr; }
  }
}

static SEXP lazy_all(SEXP x) {
  LazyCol* L = lazy_of(x);
  if (!L) return strings_of(x);
  check_text(L);
  SEXP c = PROTECT(L->giving_up() ? R_altrep_data2(x) : Rf_allocVector(STRSXP, (R_xlen_t)L->n));
  if (!L->giving_up() && L->n >= MANY && regroup(L, c, L->n)) {
    // Older objects that point to new ones are queued for the collector in the order they
    // were last changed. So the list has to be set before the strings.
    SEXP list = Rf_allocVector(STRSXP, (R_xlen_t)L->grouped->n);
    R_set_altrep_data2(x, list);
    R_xlen_t k = 0;
    make_grouped(Making{&L, &c, &list, &k, 1, nullptr});
  } else {
    R_set_altrep_data2(x, c);
    make_in_order(L, c);
    R_set_altrep_data2(x, R_NilValue);
  }
  R_SetExternalPtrProtected(R_altrep_data1(x), c);
  UNPROTECT(1);
  lazy_free(R_altrep_data1(x));
  return c;
}
static SEXP lazy_elt(SEXP x, R_xlen_t i) {
  LazyCol* L = lazy_of(x);
  if (!L) {
    SEXP c = strings_of(x);
    const SEXP* v = STRING_PTR_RO(c);
    if (i + 32 < XLENGTH(c)) __builtin_prefetch(v[i + 32]);   // usually a loop over all of them
    return v[i];
  }
  SEXP c = lazy_page(x, L, i), s = STRING_ELT(c, i % PAGE);
  if (s == R_BlankString) {   // keep it, so that the caller need not protect it
    if (L->made >= 1000 && L->made > L->n / 64) return STRING_ELT(lazy_all(x), i);   // wants them all
    s = lazy_make(x, L, (uint64_t)i);
    SET_STRING_ELT(c, i % PAGE, s);
    if (s != R_BlankString && ++L->made + L->blanks == L->n) lazy_all(x);
  }
  return s;
}
static SEXP lazy_writable(SEXP x) {   // data2 would keep strings alive that are replaced
  SEXP c = lazy_all(x);
  R_set_altrep_data2(x, R_NilValue);
  return c;
}
static void lazy_set(SEXP x, R_xlen_t i, SEXP v) {
  PROTECT(v);
  SET_STRING_ELT(lazy_writable(x), i, v);
  UNPROTECT(1);
}
static void* lazy_ptr(SEXP x, Rboolean write) {
  return (void*)STRING_PTR_RO(write ? lazy_writable(x) : lazy_all(x));
}
static const void* lazy_ptr_or_null(SEXP x) {
  return lazy_of(x) ? nullptr : (const void*)STRING_PTR_RO(strings_of(x));
}
// Lazy columns live outside R's heap, so R does not know when it is worth collecting them.
static void collect_if_due() {
  static uint64_t floor_bytes = 0;   // what the last collection left
  floor_bytes = std::min<uint64_t>(floor_bytes, live_bytes);   // some of it is gone since
  if (live_bytes > ((uint64_t)256 << 20) && live_bytes > 2 * floor_bytes) { R_gc(); floor_bytes = live_bytes; }
}
static const R_xlen_t KEEP = 10000;   // shorter columns are not worth keeping lazy

static LazyCol* pick(const LazyCol* L, const int* i, const double* d, R_xlen_t n) {
  try { return (i ? L->pick(i, (uint64_t)n) : L->pick(d, (uint64_t)n)).release(); }
  catch (...) { return nullptr; }
}
static SEXP lazy_subset(SEXP x, SEXP idx, SEXP) {   // head(), filters: no need for the rest
  LazyCol* L = lazy_of(x);
  if (!L) return nullptr;
  check_text(L);
  R_xlen_t n = XLENGTH(idx);
  const bool is_int = TYPEOF(idx) == INTSXP;
  // Copying the text is far cheaper than making strings, so leave them for later. But not time
  // and again: the strings are then better made once, here.
  if (n >= KEEP && n <= INT32_MAX && !L->giving_up()) {
    if ((L->picked += (uint64_t)n) > 4 * L->n) return nullptr;
    collect_if_due();
    if (lazy_of(x) != L || L->giving_up()) return nullptr;   // a finalizer has used the column
    SEXP p = PROTECT(R_MakeExternalPtr(nullptr, R_NilValue, R_NilValue));
    R_RegisterCFinalizerEx(p, lazy_free, TRUE);
    SEXP v = PROTECT(R_new_altrep(lazy_class, p, R_NilValue));
    const int* i = is_int ? INTEGER_RO(idx) : nullptr;
    const double* d = is_int ? nullptr : REAL_RO(idx);
    R_SetExternalPtrAddr(p, pick(L, i, d, n));
    UNPROTECT(2);
    if (lazy_of(v)) return v;
  }
  SEXP out = PROTECT(Rf_allocVector(STRSXP, n));
  for (R_xlen_t k = 0; k < n; k++) {
    double i = is_int ? (INTEGER_ELT(idx, k) == NA_INTEGER ? 0 : INTEGER_ELT(idx, k)) : REAL_ELT(idx, k);
    SET_STRING_ELT(out, k, i >= 1 && i <= (double)L->n ? lazy_make(x, L, (uint64_t)i - 1) : NA_STRING);
  }
  UNPROTECT(1);
  return out;
}
static Rboolean lazy_inspect(SEXP x, int, int, int, void (*)(SEXP, int, int, int)) {
  LazyCol* L = lazy_of(x);
  Rprintf(" readfast string column (%s, %.0f bytes held)\n", L ? "lazy" : "complete", L ? (double)L->bytes : 0.0);
  return TRUE;
}

// ---- allocating without garbage collection ----
// Every large allocation makes R collect, which is slow in a session with many objects, and
// a data frame needs one allocation per column. R switches collection off while an ALTREP
// data method runs, so all columns are allocated inside one, after a single collection.
// Lazy strings are created in such a method as well, which saves far more: each collection
// would walk every string made so far.
struct Call { void (*f)(void*); void* data; };
static void* nogc_ptr(SEXP x, Rboolean) {
  static int dummy[2];
  Call* c = (Call*)R_ExternalPtrAddr(R_altrep_data1(x));
  if (c) { R_ClearExternalPtr(R_altrep_data1(x)); c->f(c->data); }
  return dummy;
}
static const void* nogc_none(SEXP) { return nullptr; }
static R_xlen_t nogc_length(SEXP) { return 1; }
static void without_gc(void (*f)(void*), void* data) {   // no R error may leave f
  Call c = {f, data};
  SEXP p = PROTECT(R_MakeExternalPtr(&c, R_NilValue, R_NilValue));
  SEXP x = PROTECT(R_new_altrep(nogc_class, p, R_NilValue));
  (void)DATAPTR_RO(x);
  UNPROTECT(2);
}

// ---- reading ----
struct RWatch : Watch {
  // R_CheckUserInterrupt() ends in an interrupt, or in an error at a time limit. The caller of
  // read_fast() should get the same once everything is cleaned up.
  bool stop = false;
  char why[256] = "";        // message of the error
  static SEXP check(void*) { R_CheckUserInterrupt(); return R_NilValue; }
  static SEXP caught(SEXP cond, void* data) {
    RWatch& c = *(RWatch*)data;
    c.stop = true;
    if (Rf_inherits(cond, "error") && TYPEOF(cond) == VECSXP && XLENGTH(cond) && Rf_isString(VECTOR_ELT(cond, 0)) && XLENGTH(VECTOR_ELT(cond, 0)))
      snprintf(c.why, sizeof c.why, "%s", Rf_translateChar(STRING_ELT(VECTOR_ELT(cond, 0), 0)));
    return R_NilValue;
  }
  struct Job { RWatch* watch; SEXP (*f)(void*); void* data; };
  static void start(void* data) {
    Job& j = *(Job*)data;
    SEXP conds = PROTECT(Rf_allocVector(STRSXP, 2));
    SET_STRING_ELT(conds, 0, Rf_mkChar("interrupt"));
    SET_STRING_ELT(conds, 1, Rf_mkChar("error"));
    R_tryCatch(j.f, j.data, conds, caught, j.watch, nullptr, nullptr);
    UNPROTECT(1);
  }
  // Runs f. True if an interrupt or an error ended it, or something before it.
  // A collection looks for interrupts as well, so one may come before R_tryCatch() is ready.
  bool stops(SEXP (*f)(void*), void* data) {
    Job j = {this, f, data};
    return stop = !R_ToplevelExec(start, &j) || stop;
  }
  bool interrupted() override { return stops(check, nullptr); }
};

struct State {
  Engine e;
  RWatch c;
  SEXP file, opts, out;
  bool schema, probe, partial = false;   // partial: only the top of the file is there
  std::vector<std::string> select, tnames, warn;
  std::vector<int> ttypes;
  bool failed, large;   // large: worth a garbage collection first
  bool collected = false;   // that happened already, while the rows were counted
};

static char message[2048];
// Messages with names from a latin1 file, for R in UTF-8.
static std::string utf8(const std::string& x, bool latin1) {
  static const uint16_t high[32] = {0x20AC, 0x81, 0x201A, 0x192, 0x201E, 0x2026, 0x2020, 0x2021, 0x2C6, 0x2030, 0x160, 0x2039, 0x152, 0x8D, 0x17D, 0x8F,
                                    0x90, 0x2018, 0x2019, 0x201C, 0x201D, 0x2022, 0x2013, 0x2014, 0x2DC, 0x2122, 0x161, 0x203A, 0x153, 0x9D, 0x17E, 0x178};
  if (!latin1) return x;
  std::string y;
  for (char k : x) {
    uint32_t c = (unsigned char)k;
    if (c >= 0x80 && c < 0xA0) c = high[c - 0x80];
    if (c < 0x80) y += (char)c;
    else if (c < 0x800) { y += (char)(0xC0 | c >> 6); y += (char)(0x80 | (c & 63)); }
    else { y += (char)(0xE0 | c >> 12); y += (char)(0x80 | (c >> 6 & 63)); y += (char)(0x80 | (c & 63)); }
  }
  return y;
}
// Runs C++ code that may throw and turns that into an R error once nothing is left to destroy.
#define GUARD(code)                                                                             \
  do {                                                                                          \
    bool bad_ = false;                                                                          \
    try { code; }                                                                               \
    catch (const Error& x) { snprintf(message, sizeof message, "%s", x.msg.c_str()); bad_ = true; } \
    catch (const std::exception& x) { snprintf(message, sizeof message, "%s", x.what()); bad_ = true; } \
    if (bad_) Rf_error("%s", message);                                                          \
  } while (0)

static SEXP get(SEXP list, const char* name) {
  SEXP n = Rf_getAttrib(list, R_NamesSymbol);
  for (R_xlen_t i = 0; i < XLENGTH(list); i++)
    if (!strcmp(CHAR(STRING_ELT(n, i)), name)) return VECTOR_ELT(list, i);
  Rf_error("internal error: missing option '%s'", name);
}
static const char* str0(SEXP x) { return XLENGTH(x) ? CHAR(STRING_ELT(x, 0)) : ""; }

// Types requested by the user, by name or by position.
static void apply_types(State& s) {
  Engine& e = s.e;
  auto find = [&](const std::string& n) -> int {
    if (e.json()) {   // also if the column is there already, perhaps by another spelling of the key
      std::string raw;
      for (char c : n) { if (c == '\\' || c == '"') raw += '\\'; raw += c; }
      return e.json_column(raw);
    }
    for (size_t j = 0; j < e.cols.size(); j++) if (e.cols[j].name == n) return (int)j;
    throw Error{"There is no column called \"" + utf8(n, e.opt.latin1) + "\"."};
  };
  for (size_t k = 0; k < s.ttypes.size(); k++) {
    size_t j;
    if (!s.tnames.empty() && !s.tnames[k].empty()) j = (size_t)find(s.tnames[k]);
    else if (s.ttypes.size() == 1) {
      e.all_type = (Type)s.ttypes[0];
      if (e.all_type != T_NA) for (Col& c : e.cols) { c.type = e.all_type; c.forced = true; }
      break;
    } else {
      if (s.ttypes.size() != e.cols.size())
        throw Error{format("col_types has %d entries but the file has %d columns.", (int)s.ttypes.size(), (int)e.cols.size())};
      j = k;
    }
    if (s.ttypes[k] == T_NA) continue;   // "guess"
    e.cols[j].type = (Type)s.ttypes[k];
    e.cols[j].forced = true;
  }
  if (!s.select.empty()) {
    std::vector<char> keep(e.cols.size(), 0);
    for (auto& n : s.select) {
      size_t j = (size_t)find(n);
      if (j >= keep.size()) keep.resize(j + 1, 0);
      keep[j] = 1;
    }
    for (size_t j = 0; j < keep.size(); j++) if (!keep[j]) { e.cols[j].type = T_SKIP; e.cols[j].forced = true; }
    e.extend = false;
  }
}

static const uint64_t LARGE = (uint64_t)32 << 20;   // bytes of a result that is worth a collection first
static const uint64_t SMALL = 256 << 10;            // and of one whose text vectors R fills in no time
// Whether the result will be that large, as far as can be told before the rows are counted.
static bool surely_large(const Engine& e) {
  if (!e.row_bytes) return false;
  uint64_t size = 0, width = 0;
  for (const File& f : e.files) size += f.size - f.start;
  for (const Col& c : e.cols) if (c.type != T_SKIP) width += c.forced && c.type > T_INT ? 8 : 4;
  return std::min(size / e.row_bytes, e.opt.n_max) * width > LARGE;
}
static void collect_now(void*) { R_gc(); }

static void prepare(State& s) {
  Engine& e = s.e;
  if (!s.probe) e.detect();
  if (s.partial && e.json()) return;   // needs all of it
  const bool late = e.json() || e.opt.fill;   // the columns are not all known before counting
  if (!late) apply_types(s);
  if (!s.schema && !s.partial && !late && surely_large(e))
    e.chore = [&s] {
      s.collected = true;
      if (!R_ToplevelExec(collect_now, nullptr)) { s.c.stop = true; throw Error{"Reading was interrupted."}; }
    };
  e.count();
  e.chore = nullptr;
  if (e.opt.fill && !e.json()) apply_types(s);
  e.infer();
  if (e.json()) apply_types(s);
  for (Col& c : e.cols) {
    if (!c.forced) c.type = e.opt.all_char ? T_STR : (Type)c.cur.load();
    c.active = c.type != T_SKIP;
  }
}

// About how many distinct values a column has, from a sample of up to 48 stretches of rows (see
// Col::sample). Values that two stretches share tell (Chao's estimate). Repeats within a stretch
// do not: in a sorted column every value has them.
static double distinct_values(std::vector<uint64_t> v) {
  std::sort(v.begin(), v.end());
  double all = 0, once = 0, twice = 0;
  for (size_t i = 0; i < v.size();) {
    size_t k = 1, j = i + 1;
    for (; j < v.size() && v[j] >> 6 == v[i] >> 6; j++) k += v[j] != v[j - 1];
    all++; once += k == 1; twice += k == 2;
    i = j;
  }
  return all + once * once / (2 * std::max(twice, 0.5));
}

// How many different hashes there are in a sample.
static size_t distinct_in(const std::vector<uint64_t>& v, std::vector<uint64_t>& slots) {
  size_t size = 256, distinct = 0;
  while (size < v.size() * 2) size *= 2;
  slots.assign(size, 0);
  for (uint64_t h : v) {
    h = (h >> 6) + 1;
    size_t i = (size_t)h & (size - 1);
    while (slots[i] && slots[i] != h) i = (i + 1) & (size - 1);
    distinct += !slots[i];
    slots[i] = h;
  }
  return distinct;
}

static void pick_string_modes(State& s) {
  std::vector<uint64_t> slots;
  for (Col& c : s.e.cols) {
    if (!c.active || c.type != T_STR) continue;
    const size_t n = c.sample.size(), distinct = distinct_in(c.sample, slots);
    bool many = n >= 30 && distinct * 2 > n;
    if (n >= 30 && distinct * 8 > n && s.e.nrow >= 8 * distinct) {   // a small sample, or short runs of equal values
      const double d = distinct_values(c.sample);
      many = d > 30000 || d * 48 > (double)s.e.nrow;
    }
    c.strmode = many ? S_BLOCK : S_DICT;
    c.keep_lazy = many && s.e.opt.lazy && s.e.nrow >= (uint64_t)KEEP;
  }
}

static const char* const TYPE_NAME[] = {"logical", "logical", "integer", "integer64", "double", "Date", "POSIXct", "character", "skip"};

// Columns get their final size, so that threads can write straight into R's memory. R fills
// vectors of strings with "", so those are made last, while other threads parse.
static void allocate(State& s, bool strings) {
  for (size_t j = 0; j < s.e.cols.size(); j++) {
    Col& c = s.e.cols[j];
    if (!c.active || c.dest || (c.type == T_STR && !(strings && c.strmode == S_DICT))) continue;
    SEXPTYPE t = c.type == T_STR ? STRSXP : c.type <= T_BOOL ? LGLSXP : c.type == T_INT ? INTSXP : REALSXP;
    SEXP v = Rf_allocVector(t, (R_xlen_t)s.e.nrow);
    SET_VECTOR_ELT(s.out, (R_xlen_t)j, v);
    c.dest = t == STRSXP ? (void*)STRING_PTR_RO(v) : t == LGLSXP ? (void*)LOGICAL(v) : t == INTSXP ? (void*)INTEGER(v) : (void*)REAL(v);
  }
}
static void allocate_numbers(void* data) { R_ToplevelExec([](void* d) { allocate(*(State*)d, false); }, data); }
static void allocate_strings(void* data) { R_ToplevelExec([](void* d) { allocate(*(State*)d, true); }, data); }
static SEXP allocate_rest(void* data) {
  State& s = *(State*)data;
  bool any = false;
  for (Col& c : s.e.cols) any |= c.active && c.type == T_STR && c.strmode == S_DICT;
  if (s.large) {
    if (any) without_gc(allocate_strings, data);
    // The collection that R put off comes with the next object, and has to walk every element of
    // text vectors. So let it happen now, while the other threads work.
    Rf_allocVector(RAWSXP, 1);
  }
  if (any) allocate(s, true);   // whatever is still missing, or everything
  return R_NilValue;
}

static void parse_pass(void* data) {   // no R error may leave this function
  State& s = *(State*)data;
  bool rest = s.large;   // to ask R takes longer than to read a small file
  for (const Col& c : s.e.cols) rest |= c.active && !c.dest && c.type == T_STR && c.strmode == S_DICT;
  try {
    // An interrupt during a collection, or a lack of memory: see stopped().
    s.e.parse([&] { if (rest && s.c.stops(allocate_rest, data)) throw Error{"Reading was interrupted."}; });
    return;
  }
  catch (const Error& e) { snprintf(message, sizeof message, "%s", e.msg.c_str()); }
  catch (const std::exception& e) { snprintf(message, sizeof message, "%s", e.what()); }
  s.failed = true;
}

// Columns with few distinct strings: R makes those, the threads write the rows.
static void fill_dictionary_columns(State& s, cetype_t enc) {
  bool any = false;
  for (size_t j = 0; j < s.e.cols.size(); j++) {
    Col& c = s.e.cols[j];
    if (!c.active || !c.dict) continue;
    const DictCol& D = *c.dict;
    SEXP v = VECTOR_ELT(s.out, (R_xlen_t)j);
    GUARD(c.strings.assign(D.size() + 1, NA_STRING));
    for (size_t k = 0; k < D.size(); k++) {
      uint32_t n;
      const char* p = D.text(k, &n);
      SEXP x = Rf_mkCharLenCE(p, (int)n, enc);
      SET_STRING_ELT(v, (R_xlen_t)D.row(k), x);   // protects it
      c.strings[k + 1] = x;
    }
    any = true;
  }
  if (any) GUARD(s.e.expand());
}

// All strings of the columns that are not left for later. They and their columns end up in a
// new list: an object from before the last collection must not point to them, or the
// collector would start there and follow the columns.
struct Eager { State* s; SEXP fresh; bool many, ok; };
static void make_eager(void* data) {
  Eager& q = *(Eager*)data;
  auto& cols = q.s->e.cols;
  const size_t most = cols.size() + 1;
  LazyCol** col = (LazyCol**)R_alloc(most, sizeof(LazyCol*));
  SEXP* to = (SEXP*)R_alloc(most, sizeof(SEXP));
  SEXP* list = (SEXP*)R_alloc(most, sizeof(SEXP));
  R_xlen_t* k = (R_xlen_t*)R_alloc(most, sizeof(R_xlen_t));
  int all = 0, m = 0;
  uint64_t total = 0;
  for (Col& c : cols) if (c.active && c.lazy && !c.keep_lazy) { all++; total += c.lazy->n; }
  q.fresh = PROTECT(Rf_allocVector(VECSXP, all));
  int i = 0;
  for (Col& c : cols) {
    if (!c.active || !c.lazy || c.keep_lazy) continue;
    LazyCol* L = c.lazy.get();
    SEXP v = PROTECT(Rf_allocVector(STRSXP, (R_xlen_t)L->n));
    if (total >= MANY && L->n >= std::min<uint64_t>(MANY, 4096) && regroup(L, v, total)) {   // many short columns: not worth it
      col[m] = L;
      to[m] = v;
      k[m] = 0;
      list[m] = PROTECT(Rf_allocVector(STRSXP, (R_xlen_t)L->grouped->n));
      SET_VECTOR_ELT(q.fresh, i, R_new_altrep(lazy_class, PROTECT(R_MakeExternalPtr(nullptr, R_NilValue, v)), list[m++]));
      UNPROTECT(2);
    } else {
      SET_VECTOR_ELT(q.fresh, i, v);
      make_in_order(L, v);
    }
    UNPROTECT(1);
    i++;
  }
  if (m) make_grouped(Making{col, to, list, k, m, &q.s->c});
  q.many = m > 0;
  UNPROTECT(1);
}
static void make_eager_quietly(void* data) { ((Eager*)data)->ok = R_ToplevelExec(make_eager, data); }

static SEXP stopped(const State& s) {   // NULL: R code goes on with the interrupt
  if (*s.c.why) {
    if (s.partial) return Rf_mkString(s.c.why);   // errors lead to another attempt there
    Rf_error("%s", s.c.why);
  }
  return R_NilValue;
}
static SEXP read_body(void* data) {
  State& s = *(State*)data;
  Engine& e = s.e;
  SEXP o = s.opts;
  collect_if_due();

  GUARD({
    if (TYPEOF(s.file) == RAWSXP) {
      e.files.emplace_back();
      e.files[0].mem = (const char*)RAW(s.file);
      e.files[0].size = (uint64_t)XLENGTH(s.file);
    } else {
      SEXP names = Rf_getAttrib(s.file, R_NamesSymbol);
      for (R_xlen_t i = 0; i < XLENGTH(s.file); i++) {
        e.files.emplace_back();
        e.files.back().path = CHAR(STRING_ELT(s.file, i));
        if (names != R_NilValue) e.files.back().name = Rf_translateCharUTF8(STRING_ELT(names, i));
      }
    }
  });
  e.opt.format = (Format)Rf_asInteger(get(o, "format"));
  SEXP x = get(o, "delim");
  if (XLENGTH(x)) { e.d.delim = str0(x)[0]; e.opt.delim_auto = false; }
  x = get(o, "dec");
  if (XLENGTH(x)) { e.d.dec = str0(x)[0]; e.opt.dec_auto = false; }
  e.d.quote = str0(get(o, "quote"))[0];
  e.d.trim = Rf_asLogical(get(o, "trim")) == TRUE;
  int h = Rf_asLogical(get(o, "header"));
  e.opt.header = h == NA_LOGICAL ? -1 : h;
  e.opt.skip = (uint64_t)Rf_asReal(get(o, "skip"));
  double nmax = Rf_asReal(get(o, "n_max"));
  if (nmax < 9007199254740992.0) e.opt.n_max = (uint64_t)nmax;   // R sends 2^53 for "all"
  e.opt.fill = Rf_asLogical(get(o, "fill")) == TRUE;
  e.opt.lazy = Rf_asLogical(get(o, "lazy")) == TRUE;
  e.opt.latin1 = Rf_asLogical(get(o, "latin1")) == TRUE;
  e.opt.big = (BigInt)Rf_asInteger(get(o, "bigint"));
  e.d.big_char = e.opt.big == BIG_CHAR;
  e.d.empty_na = Rf_asLogical(get(o, "empty_na")) == TRUE;
  e.opt.threads = Rf_asInteger(get(o, "threads"));
  e.opt.chunk = (size_t)Rf_asInteger(get(o, "chunk"));
  e.watch = &s.c;
  const cetype_t enc = e.opt.latin1 ? CE_LATIN1 : CE_UTF8;
  SEXP na = get(o, "na"), sel = get(o, "select"), ty = get(o, "types"), tn = get(o, "type_names");
  GUARD({
    e.opt.comment = str0(get(o, "comment"));
    for (R_xlen_t i = 0; i < XLENGTH(na); i++) {
      const char* p = CHAR(STRING_ELT(na, i));
      if (!*p) continue;
      NaSet& z = e.d.na;
      if (z.n == 32) throw Error{"At most 32 values can be given in na."};
      z.add(p, e.d.quote);
    }
    for (R_xlen_t i = 0; i < XLENGTH(sel); i++) s.select.push_back(CHAR(STRING_ELT(sel, i)));
    for (R_xlen_t i = 0; i < XLENGTH(ty); i++) s.ttypes.push_back(INTEGER(ty)[i]);
    for (R_xlen_t i = 0; i < XLENGTH(tn); i++) s.tnames.push_back(CHAR(STRING_ELT(tn, i)));
    s.partial = Rf_asLogical(get(o, "partial")) == TRUE;
  });
  if (s.probe) {   // the caller deals with whatever is wrong here
    bool ok = true;
    e.opt.probe = true;
    try { e.detect(); } catch (...) { ok = false; }
    if (!ok && !s.c.stop) return Rf_ScalarLogical(FALSE);
    e.opt.probe = false;
  }
  GUARD(try { if (!s.c.stop) prepare(s); } catch (const Error&) { if (!s.c.stop) throw; });
  if (s.c.stop) return stopped(s);
  // Only the top of the file is there. If its end was not reached, the rest makes no difference.
  if (s.partial && e.json()) return Rf_ScalarLogical(FALSE);
  if (s.partial && e.ended()) return Rf_ScalarLogical(NA_LOGICAL);

  if (s.schema) {
    R_xlen_t n = (R_xlen_t)e.cols.size();
    SEXP out = PROTECT(Rf_allocVector(VECSXP, 5));
    SEXP nm = Rf_allocVector(STRSXP, n);
    SET_VECTOR_ELT(out, 0, nm);
    SEXP tp = Rf_allocVector(STRSXP, n);
    SET_VECTOR_ELT(out, 1, tp);
    for (R_xlen_t j = 0; j < n; j++) {
      const Col& c = e.cols[(size_t)j];
      SET_STRING_ELT(nm, j, Rf_mkCharLenCE(c.name.data(), (int)c.name.size(), enc));
      SET_STRING_ELT(tp, j, Rf_mkChar(c.type == T_I64 && !e.int64(c) ? "double" : TYPE_NAME[c.type]));
    }
    SET_VECTOR_ELT(out, 2, Rf_ScalarReal((double)e.nrow));
    SET_VECTOR_ELT(out, 3, Rf_mkString(e.opt.format == F_NDJSON ? "ndjson" : e.opt.format == F_JSON ? "json" : e.opt.format == F_LINES ? "lines" : "delim"));
    char dl[2] = {e.d.delim, 0};
    SET_VECTOR_ELT(out, 4, Rf_mkString(dl));
    UNPROTECT(1);
    return out;
  }

  const R_xlen_t n = (R_xlen_t)e.nrow;
  SEXP cols = PROTECT(Rf_allocVector(VECSXP, 1));
  PROTECT_INDEX ip;
  PROTECT_WITH_INDEX(cols, &ip);
  SEXP old = R_NilValue;   // integers to be converted
  PROTECT_INDEX io;
  PROTECT_WITH_INDEX(old, &io);
  for (int pass = 0;; pass++) {
    if (pass == 6) Rf_error("internal error: column types did not settle");
    GUARD(pick_string_modes(s));
    if ((size_t)XLENGTH(cols) < e.cols.size() || !pass) {
      SEXP more = Rf_allocVector(VECSXP, (R_xlen_t)e.cols.size());
      REPROTECT(more, ip);
      for (R_xlen_t j = 0; pass && j < XLENGTH(cols); j++) SET_VECTOR_ELT(more, j, VECTOR_ELT(cols, j));
      cols = more;
    }
    uint64_t bytes = 0;
    for (size_t j = 0; j < e.cols.size(); j++) {
      if (!e.cols[j].active || e.cols[j].dest) continue;
      if (e.cols[j].old) REPROTECT(old = Rf_cons(VECTOR_ELT(cols, (R_xlen_t)j), old), io);
      bytes += e.nrow * (e.cols[j].type <= T_INT ? 4 : 8);
      SET_VECTOR_ELT(cols, (R_xlen_t)j, R_NilValue);   // drops the vector of an earlier pass
    }
    s.out = cols;
    s.large = bytes > LARGE;
    if (s.large) {
      // The result of an earlier read may be garbage. It goes first, so that malloc() can use its
      // memory again. Another collection is due after so much is allocated: see allocate_rest().
      if (!s.collected) R_gc();
      s.collected = false;
      without_gc(allocate_numbers, &s);
    }
    allocate(s, bytes < SMALL);
    parse_pass(&s);
    if (s.failed && s.c.stop) { UNPROTECT(3); return stopped(s); }
    if (s.failed) Rf_error("%s", message);
    REPROTECT(old = R_NilValue, io);
    fill_dictionary_columns(s, enc);
    bool again = false;
    // Hand lazy columns over to R, and turn the others into R strings.
    int eager = 0;
    for (size_t j = 0; j < e.cols.size(); j++) {
      Col& c = e.cols[j];
      if (!c.active || !c.lazy) continue;
      if (!c.keep_lazy) { eager++; continue; }
      SEXP p = PROTECT(R_MakeExternalPtr(nullptr, R_NilValue, R_NilValue));
      R_RegisterCFinalizerEx(p, lazy_free, TRUE);
      SEXP v = R_new_altrep(lazy_class, p, R_NilValue);
      R_SetExternalPtrAddr(p, c.lazy.release());
      SET_VECTOR_ELT(cols, (R_xlen_t)j, v);
      UNPROTECT(1);
    }
    if (eager) {
      Eager q = {&s, R_NilValue, false, false};
      without_gc(make_eager_quietly, &q);
      if (s.c.stop) { UNPROTECT(3); return stopped(s); }
      if (!q.ok) Rf_error("R could not allocate memory for the strings.");
      PROTECT(q.fresh);
      if (q.many) R_gc();   // due anyway
      for (size_t j = 0, i = 0; j < e.cols.size(); j++) {
        Col& c = e.cols[j];
        if (!c.active || !c.lazy) continue;
        SET_VECTOR_ELT(cols, (R_xlen_t)j, VECTOR_ELT(q.fresh, (R_xlen_t)i++));
        c.lazy.reset();
      }
      UNPROTECT(1);
    }
    GUARD(again = e.settle());
    if (!again) break;
  }
  GUARD({
    for (size_t j = 0; j < e.cols.size(); j++) {
      Col& c = e.cols[j];
      if (c.nbad) s.warn.push_back(format("Column '%s': %llu value%s could not be read as %s and became NA (first in row %llu).",
          utf8(c.name, e.opt.latin1).c_str(), (unsigned long long)c.nbad.load(), c.nbad == 1 ? "" : "s", TYPE_NAME[c.type], (unsigned long long)c.bad_row.load() + 1));
      if (c.inexact && c.cur == c.type) s.warn.push_back(format("Column '%s' has whole numbers above 2^53, which lose digits as double. "
          "Use bigint = \"character\"%s to keep them.", utf8(c.name, e.opt.latin1).c_str(), c.type == T_DBL ? "" : " or \"integer64\""));
    }
  });

  if (s.partial && e.ended()) { UNPROTECT(3); return Rf_ScalarLogical(NA_LOGICAL); }

  // Drop skipped columns, add names and classes.
  R_xlen_t keep = 0;
  for (Col& c : e.cols) keep += c.type != T_SKIP;
  SEXP out = PROTECT(Rf_allocVector(VECSXP, keep));
  SEXP names = PROTECT(Rf_allocVector(STRSXP, keep));
  for (size_t j = 0, k = 0; j < e.cols.size(); j++) {
    Col& c = e.cols[j];
    if (c.type == T_SKIP) continue;
    SEXP v = VECTOR_ELT(cols, (R_xlen_t)j);
    SET_VECTOR_ELT(out, (R_xlen_t)k, v);
    SET_STRING_ELT(names, (R_xlen_t)k++, Rf_mkCharLenCE(c.name.data(), (int)c.name.size(), enc));
    if (c.type == T_DATE) Rf_setAttrib(v, R_ClassSymbol, Rf_mkString("Date"));
    if (c.type == T_I64 && e.int64(c)) Rf_setAttrib(v, R_ClassSymbol, Rf_mkString("integer64"));
    if (c.type == T_DTTM) {
      SEXP k2 = PROTECT(Rf_allocVector(STRSXP, 2));
      SET_STRING_ELT(k2, 0, Rf_mkChar("POSIXct"));
      SET_STRING_ELT(k2, 1, Rf_mkChar("POSIXt"));
      Rf_setAttrib(v, R_ClassSymbol, k2);
      Rf_setAttrib(v, Rf_install("tzone"), Rf_mkString("UTC"));
      UNPROTECT(1);
    }
  }
  Rf_setAttrib(out, R_NamesSymbol, names);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 4));
  SET_VECTOR_ELT(res, 0, out);
  SET_VECTOR_ELT(res, 1, Rf_ScalarInteger((int)n));
  SEXP w = Rf_allocVector(STRSXP, (R_xlen_t)s.warn.size());
  SET_VECTOR_ELT(res, 2, w);
  for (size_t i = 0; i < s.warn.size(); i++) SET_STRING_ELT(w, (R_xlen_t)i, Rf_mkCharCE(s.warn[i].c_str(), CE_UTF8));
  SEXP rows = Rf_allocVector(INTSXP, (R_xlen_t)e.files.size());   // rows of each file
  SET_VECTOR_ELT(res, 3, rows);
  for (size_t i = 0; i < e.files.size(); i++) INTEGER(rows)[i] = (int)e.files[i].nrow;
  UNPROTECT(6);
  return res;
}

static void read_done(void* data) { delete (State*)data; }

extern "C" SEXP rf_read(SEXP file, SEXP opts, SEXP schema, SEXP probe) {
  State* s = new (std::nothrow) State;
  if (!s) Rf_error("Out of memory.");
  s->file = file;
  s->opts = opts;
  s->schema = Rf_asLogical(schema) == TRUE;
  s->probe = Rf_asLogical(probe) == TRUE;
  s->failed = false;
  return R_ExecWithCleanup(read_body, s, read_done, s);
}

static void pick_kernels(bool simd) {
  K = &kernels_base;
#ifdef RF_HAVE_AVX2
  __builtin_cpu_init();
  if (simd && __builtin_cpu_supports("avx2") && __builtin_cpu_supports("fma") && __builtin_cpu_supports("bmi") &&
      __builtin_cpu_supports("bmi2") && __builtin_cpu_supports("popcnt")) K = &kernels_avx2;
#else
  (void)simd;
#endif
}

// Name of the SIMD code in use. TRUE or FALSE selects it first, for tests.
extern "C" SEXP rf_simd(SEXP want) {
  if (want != R_NilValue) pick_kernels(Rf_asLogical(want) == TRUE);
  return Rf_mkString(K->name);
}

// Number of strings from which they are made in groups, for tests. Returns the old value.
extern "C" SEXP rf_many(SEXP n) {
  const double old = (double)MANY;
  MANY = (uint64_t)Rf_asReal(n);
  return Rf_ScalarReal(old);
}

// The number of threads to use by default.
extern "C" SEXP rf_cores() {
  int n = 0;
#ifdef __linux__
  // The processors this process may use, as set by taskset, containers and job schedulers.
  // hardware_concurrency() counts all that are online, and reads a file in /sys for it.
  cpu_set_t set;
  if (sched_getaffinity(0, sizeof set, &set) == 0) n = CPU_COUNT(&set);
#endif
  if (n < 1) n = (int)std::max(1u, std::thread::hardware_concurrency());
  const char* v = getenv("OMP_THREAD_LIMIT");
  const int limit = v ? atoi(v) : 0;
  if (limit > 0) n = std::min(n, limit);
  v = getenv("_R_CHECK_LIMIT_CORES_");
  if (v && *v) n = std::min(n, 2);
  return Rf_ScalarInteger(n);
}
// What each path leads to: NA nothing, or a directory; 0 an empty file, or one without a size,
// such as a pipe; 1 a file to read as it is; 2 a compressed file; 3 a zip archive; 4 a
// gzip file.
extern "C" SEXP rf_kind(SEXP paths) {
  SEXP r = PROTECT(Rf_allocVector(INTSXP, XLENGTH(paths)));
  for (R_xlen_t i = 0; i < XLENGTH(paths); i++) {
    const char* f = Rf_translateChar(STRING_ELT(paths, i));
    INTEGER(r)[i] = NA_INTEGER;
#ifdef _WIN32
    struct _stat64 st;
    if (_stat64(f, &st) != 0) continue;
#else
    struct stat st;
    if (stat(f, &st) != 0) continue;
#endif
    if ((st.st_mode & S_IFMT) == S_IFDIR) continue;
    char b[6];
    size_t n = 0;
    if ((st.st_mode & S_IFMT) == S_IFREG && st.st_size > 0) if (FILE* h = fopen(f, "rb")) {
      n = fread(b, 1, sizeof b, h);
      fclose(h);
    }
    INTEGER(r)[i] = n ? file_kind(b, n) : 0;
  }
  UNPROTECT(1);
  return r;
}

// Decompresses gzip files to the given paths, several at the same time. Returns NULL, or what
// went wrong and with which file. FALSE if the user wants to stop.
static void gunzip_file(const char* from, const char* to, double most, const std::atomic<bool>& stop) {
  struct Files {
    FILE *in, *out;
    ~Files() { if (in) fclose(in); if (out) fclose(out); }
  } f = {fopen(from, "rb"), fopen(to, "wb")};
  if (!f.in) throw Error{"Cannot open the file."};
  if (!f.out) throw Error{"Cannot write to the temporary directory."};
  setvbuf(f.in, nullptr, _IONBF, 0);
  setvbuf(f.out, nullptr, _IONBF, 0);
  gunzip([&](char* p, size_t n) {
           const size_t g = fread(p, 1, n, f.in);
           if (g < n && ferror(f.in)) throw Error{"The file could not be read."};
           return g;
         },
         [&](const char* p, size_t n) {
           if (fwrite(p, 1, n, f.out) != n) throw Error{"Cannot write to the temporary directory. It may be full."};
           return !stop && (most -= (double)n) > 0;
         });
}
extern "C" SEXP rf_gunzip(SEXP from, SEXP to, SEXP threads, SEXP limit) {
  const double most = Rf_asReal(limit);
  const size_t n = (size_t)XLENGTH(from);
  const char** path = (const char**)R_alloc(2 * n, sizeof(char*));
  for (size_t i = 0; i < n; i++) {
    path[i] = Rf_translateChar(STRING_ELT(from, (R_xlen_t)i));
    path[n + i] = Rf_translateChar(STRING_ELT(to, (R_xlen_t)i));
  }
  size_t bad = n;
  char why[2048] = "";   // R code may run while this waits, and use `message`
  RWatch watch;
  bool halt = false;
  GUARD({
    std::atomic<size_t> next{0};
    std::atomic<bool> stop{false};
    std::mutex mu;
    std::condition_variable done;
    size_t running = 0;
    auto work = [&] {
      for (size_t i; !stop && (i = next++) < n;) {
        std::string what;
        try { gunzip_file(path[i], path[n + i], most, stop); continue; }
        catch (const Error& e) { what = e.msg; }
        catch (const std::exception& e) { what = e.what(); }
        std::lock_guard<std::mutex> g(mu);
        if (i < bad) { bad = i; snprintf(why, sizeof why, "%s", what.c_str()); }
        stop = true;
      }
      std::lock_guard<std::mutex> g(mu);
      running--;
      done.notify_all();
    };
    std::vector<std::thread> pool;
    const size_t want = std::min(n, (size_t)std::max(1, Rf_asInteger(threads)));
    pool.reserve(want);
    for (size_t t = 0; t < want; t++) {
      { std::lock_guard<std::mutex> g(mu); running++; }
      try { pool.emplace_back(work); }
      catch (...) { std::lock_guard<std::mutex> g(mu); running--; break; }
    }
    if (pool.empty()) { running = 1; work(); }
    for (std::unique_lock<std::mutex> l(mu); running;) {
      done.wait_for(l, std::chrono::milliseconds(100), [&] { return !running; });
      l.unlock();
      if (!halt && watch.interrupted()) stop = halt = true;
      l.lock();
    }
    for (auto& t : pool) t.join();
  });
  if (halt && *watch.why) Rf_error("%s", watch.why);
  if (halt) return Rf_ScalarLogical(FALSE);
  if (bad == n) return R_NilValue;
  SEXP r = PROTECT(Rf_allocVector(VECSXP, 2));
  SET_VECTOR_ELT(r, 0, Rf_mkString(why));
  SET_VECTOR_ELT(r, 1, Rf_ScalarInteger((int)bad + 1));
  UNPROTECT(1);
  return r;
}
// How many bytes a bzip2 or zstd file holds once decompressed: NA if that cannot be told, -1 if the
// file ends too early. Reads only a few bytes per block.
static double full_size(FILE* f) {
  uint8_t b[4096] = {};
  auto at = [&](double o, size_t n) { return o < 2e9 * 2e9 && !FSEEK(f, (int64_t)o) && fread(b, 1, n, f) == n; };
  auto num = [&](const uint8_t* p, int n) { double x = 0; while (n--) x = x * 256 + p[n]; return x; };
  if (!at(0, 4)) return NA_REAL;
  if (!memcmp(b, "BZh", 3)) {   // the end is marked, but not at a whole byte
    if (FSEEK(f, 0) || fseek(f, 0, SEEK_END)) return NA_REAL;
    const long n = ftell(f);
    if (n < 0) return NA_REAL;
    const size_t k = (size_t)std::min<long>(n, (long)sizeof b);
    size_t end = 0;   // of the last stream that is complete, with its checksum
    for (long at = n - (long)k;; at -= std::min(at, (long)k - 16)) {   // further back only if something follows the data
      if (fseek(f, at, SEEK_SET) || fread(b, 1, k, f) != k) return NA_REAL;
      uint64_t x = 0;
      for (size_t i = 0; i < k; i++) {
        x = x << 8 | b[i];
        for (int s = 0; s < 8; s++) if ((x >> s & 0xffffffffffffULL) == 0x177245385090ULL) end = i + 1 + (size_t)(39 - s) / 8;
      }
      if (end || !at) break;
    }
    if (!end || end > k || (end < k && !memcmp(b + end, "BZh", std::min<size_t>(3, k - end)))) return -1;   // another one began
    return NA_REAL;
  }
  double o = 0, size = 0;
  for (;;) {   // frames
    if (!at(o, 4)) { return FSEEK(f, (int64_t)o) || fread(b, 1, 1, f) ? -1 : size; }
    const uint32_t magic = load4((const char*)b);
    if ((magic & ~15u) == 0x184d2a50u) { if (!at(o + 4, 4)) return -1; o += 8 + num(b, 4); continue; }
    if (magic != 0xfd2fb528u) return o > 0 ? size : NA_REAL;   // something else behind the data
    if (!at(o + 4, 1)) return -1;
    const int h = b[0], one = h >> 5 & 1, known = h >> 6 ? 1 << (h >> 6) : one;
    o += 5 + !one + ((1 << (h & 3)) >> 1);
    if (known) { if (!at(o, (size_t)known)) return -1; size += num(b, known) + (known == 2 ? 256 : 0); }
    else size = NA_REAL;
    o += known;
    for (bool last = false; !last;) {   // blocks
      if (!at(o, 3)) return -1;
      const uint32_t w = b[0] | b[1] << 8 | b[2] << 16;
      last = w & 1;
      o += 3 + ((w >> 1 & 3) == 1 ? 1 : w >> 3);
    }
    if (h & 4) o += 4;
    if (!at(o - 1, 1)) return -1;
  }
}
extern "C" SEXP rf_full_size(SEXP path) {
  FILE* f = fopen(Rf_translateChar(STRING_ELT(path, 0)), "rb");
  const double n = f ? full_size(f) : NA_REAL;
  if (f) fclose(f);
  return Rf_ScalarReal(n);
}
extern "C" SEXP rf_is_lazy(SEXP x) {
  return Rf_ScalarLogical(ALTREP(x) && R_altrep_inherits(x, lazy_class) && lazy_of(x) != nullptr);
}

extern "C" void attribute_visible R_init_readfast(DllInfo* dll) {
  static const R_CallMethodDef calls[] = {{"rf_read", (DL_FUNC)&rf_read, 4},
                                          {"rf_simd", (DL_FUNC)&rf_simd, 1},
                                          {"rf_many", (DL_FUNC)&rf_many, 1},
                                          {"rf_cores", (DL_FUNC)&rf_cores, 0},
                                          {"rf_kind", (DL_FUNC)&rf_kind, 1},
                                          {"rf_gunzip", (DL_FUNC)&rf_gunzip, 4},
                                          {"rf_full_size", (DL_FUNC)&rf_full_size, 1},
                                          {"rf_is_lazy", (DL_FUNC)&rf_is_lazy, 1},
                                          {nullptr, nullptr, 0}};
  R_registerRoutines(dll, nullptr, calls, nullptr, nullptr);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
  rf::NA.i = NA_INTEGER;
  rf::NA.d = NA_REAL;
  pick_kernels(true);

  lazy_class = R_make_altstring_class("readfast_string", "readfast", dll);
  R_set_altrep_Length_method(lazy_class, lazy_length);
  R_set_altrep_Inspect_method(lazy_class, lazy_inspect);
  R_set_altvec_Dataptr_method(lazy_class, lazy_ptr);
  R_set_altvec_Dataptr_or_null_method(lazy_class, lazy_ptr_or_null);
  R_set_altvec_Extract_subset_method(lazy_class, lazy_subset);
  R_set_altstring_Elt_method(lazy_class, lazy_elt);
  R_set_altstring_Set_elt_method(lazy_class, lazy_set);

  nogc_class = R_make_altinteger_class("readfast_nogc", "readfast", dll);
  R_set_altrep_Length_method(nogc_class, nogc_length);
  R_set_altvec_Dataptr_method(nogc_class, nogc_ptr);
  R_set_altvec_Dataptr_or_null_method(nogc_class, nogc_none);
}
