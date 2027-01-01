// Runs the engine, without R, on random input and checks that the result does not depend on
// chunk size, SIMD, threads or how the rows are spread over files. Build with sanitizers:
//   g++ -std=gnu++17 -g -O1 -fsanitize=address,undefined -pthread tools/fuzz.cpp \
//       src/{kernels_base,kernels_avx2,parse,engine,delim,json}.cpp -o fuzz && ./fuzz 30 1
#include "../src/engine.h"
#include <algorithm>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <random>
namespace rf { const Kernels* K = &kernels_base; }
using namespace rf;
typedef std::vector<std::vector<std::string>> Table;

typedef std::vector<std::string> Texts;
static const char* sentinel = nullptr;   // a second string that means missing

static std::string run(const Texts& texts, size_t chunk, bool simd, int threads, int force) {
  K = &kernels_base;
#ifdef RF_HAVE_AVX2
  if (simd) K = &kernels_avx2;
#endif
  Texts copy(texts);
  for (std::string& s : copy) s.shrink_to_fit();   // exact-size heap copies, so that overreads are caught
  Table t;
  std::vector<std::vector<double>> mem, old;
  Engine e;
  try {
    for (const std::string& s : copy) { e.files.emplace_back(); e.files.back().mem = s.data(); e.files.back().size = s.size(); }
    e.opt.chunk = chunk; e.opt.threads = threads;
    e.d.na.add("NA");
    if (sentinel) e.d.na.add(sentinel);
    e.opt.fill = force & 1;
    if (force & 2) { e.opt.delim_auto = false; e.opt.header = 1; }
    if (force & 4) e.d.trim = false;
    e.detect(); e.count(); e.infer();
    // The sample depends on the chunk size, so start from a type that is narrow enough.
    int start = (int)(chunk / 64) + force;
    for (Col& c : e.cols) {
      const Type cur = (Type)c.cur.load(), t = (Type)(start++ % T_STR);
      if (!c.forced) c.type = !(force & 8) ? cur : join(t, cur) == cur ? t : T_NA;
      c.active = c.type != T_SKIP;
    }
    for (int pass = 0; pass < 7; pass++) {
      t.resize(e.cols.size()); mem.resize(e.cols.size());
      for (size_t j = 0; j < e.cols.size(); j++) {
        Col& c = e.cols[j];
        if (!c.active) continue;
        t[j].assign(e.nrow, "?");
        c.strmode = (j + (size_t)force) % 2 ? S_DICT : S_BLOCK;
        if (c.dest) continue;       // converted where it is
        if (c.old) old.push_back(std::move(mem[j]));
        mem[j].assign(e.nrow + 1, 0);
        c.dest = mem[j].data();
      }
      DictCol::limit = force % 3 ? 2 : 60000;   // or so many strings that the column becomes text
      e.parse([] {});
      std::deque<std::string> made(1, "<NA>");   // in place of R strings
      for (Col& c : e.cols) if (c.active && c.dict) {
        c.strings.assign(1, &made[0]);
        for (size_t k = 0; k < c.dict->size(); k++) {
          uint32_t len;
          const char* p = c.dict->text(k, &len);
          made.push_back("s:" + std::string(p, len));
          c.strings.push_back(&made.back());
        }
      }
      e.expand();
      for (size_t j = 0; j < e.cols.size(); j++) {
        Col& c = e.cols[j];
        if (!c.active) continue;
        if (c.type == T_STR) {
          if (c.lazy && simd && force & 1) {   // turned around twice, the column stays the same
            std::vector<int> back(e.nrow);
            for (size_t r = 0; r < back.size(); r++) back[r] = (int)(back.size() - r);
            c.lazy = c.lazy->pick(back.data(), e.nrow)->pick(back.data(), e.nrow);
          }
          if (c.lazy) for (const Block& b : c.lazy->blocks) for (uint32_t r = 0; r < b.nrow; r++)
            t[j][b.row0 + r] = b.ends[r] & NA_BIT ? "<NA>" : simd && b.ends[r] > b.start(r) ? "?" : "s:" + std::string(b.bytes + b.start(r), b.ends[r] - b.start(r));
          if (c.lazy && simd) {      // take the other strings from the regrouped text
            Grouped g;
            g.build(*c.lazy, e.nrow << (force * 2));
            c.lazy->drop_blocks();
            uint64_t n = 0;
            for (int k = 0; k < Grouped::GROUPS; k++) {
              for (const char *p = g.begin(k), *end = g.end(k); p < end; n++) {
                uint32_t row = load4(p), len = load4(p + 4);
                t[j].at(row) = "s:" + std::string(p + 8, len);
                p += 8 + len;
              }
              if ((k + 1) % Grouped::PER_SEG == 0) g.drop(k / Grouped::PER_SEG);
            }
            if (n != g.n) return "wrong number of grouped strings";
          }
          if (c.strmode == S_DICT) for (uint64_t r = 0; r < e.nrow; r++) t[j][r] = *((std::string**)c.dest)[r];
          c.lazy.reset();
        } else for (uint64_t r = 0; r < e.nrow; r++)
          t[j][r] = c.type <= T_INT ? format("%d", ((int32_t*)c.dest)[r]) : format("%a", ((double*)c.dest)[r] + 0.0);
      }
      if (!e.settle()) break;
      if (pass == 6) return "did not settle";
    }
  } catch (const Error& x) {
    return copy.size() > 1 ? "error: in one of the files" : "error: " + x.msg.substr(0, 14);
  }
  std::string o;
  for (size_t j = 0; j < e.cols.size(); j++) {
    o += e.cols[j].name + format(" [%d]:", (int)e.cols[j].type);
    for (auto& s : t[j]) o += " " + s + ";";
    o += "\n";
  }
  return o;
}

static bool differ(const Texts& in, const std::string& a, const std::string& b, const std::string& how) {
  if (a == b) return false;
  printf("MISMATCH %s\n", how.c_str());
  for (const std::string& s : in) printf("--- input\n%s\n", s.c_str());
  printf("--- expected\n%s\n--- got\n%s\n", a.c_str(), b.c_str());
  return true;
}

int main(int argc, char** argv) {
  NA.i = INT32_MIN; NA.d = -12345;
  double secs = argc > 1 ? atof(argv[1]) : 10;
  std::mt19937 g((unsigned)(argc > 2 ? atoi(argv[2]) : 1));
  auto pick = [&](int n) { return (int)(g() % (unsigned)n); };
  static const char* bits[] = {"1", "-2", "33.5", "007", "NA", "", "\"", "\"\"", ",", "\n", "\r\n", " ", "a", "bc", "TRUE", "2024-01-31", "1e5",
                               "12345678901", "0.1234567890123456789", ";", "\t", "x y", "2024-01-31 10:00:00", "9999999999999999", "-", ".", "\\",
                               "1706704200", "1706704200123", "1706704200.123456", "-1", "2147483648", "2024-02-29T23:59:60.5Z", "2023-02-29",
                               "2024-01-31T10:00:00+02:00", "2024-01-31 10:00", "2024-01-31 10:00:00.123456789", "1900-01-01", "-0"};
  const int nbits = (int)(sizeof bits / sizeof *bits);
  static const char* js[] = {"1", "-2.5", "null", "true", "\"x\"", "\"a\\\"b\"", "\"\\\\\"", "[1,{\"q\":\"]\"}]", "{\"z\":{}}", "\"2024-01-31\"", "\"2024-01-31T10:00:00.25Z\"", "1706704200123", "\"\\u00e9\"", "12345678901", "{", "\"", "]"};
  long n = 0, errors = 0;
  auto t0 = std::chrono::steady_clock::now();
  while (std::chrono::duration<double>(std::chrono::steady_clock::now() - t0).count() < secs) {
    std::string s;
    int kind = pick(4);
    sentinel = pick(4) ? nullptr : bits[(const int[]){0, 2, 3, 13, 15, 22, 23, 27, 28, 29, 30, 31, 37}[pick(13)]];
    if (kind == 0) for (int i = pick(80); i >= 0; i--) s += bits[pick(nbits)];
    else if (kind == 1) {        // mostly valid CSV
      int nc = 1 + pick(5), nr = pick(40);
      const char* eol = pick(2) ? "\n" : "\r\n";
      const char* usual[5];        // most columns have mostly one kind of value
      for (const char*& u : usual) u = pick(4) ? bits[pick(nbits)] : nullptr;
      for (int r = 0; r <= nr; r++) {
        for (int c = 0; c < nc; c++) {
          if (c) s += ",";
          if (!r) s += (char)('a' + c);
          else if (usual[c] && c >= 3 && pick(12)) {   // in quotes, or with blanks around it
            if (strpbrk(usual[c], "\",\r\n")) continue;
            const std::string x = c == 4 && pick(12) ? "\"" + std::string(usual[c]) + "\"" : usual[c];
            s += c == 4 && pick(4) ? x : std::string((size_t)pick(pick(6) ? 5 : 33), ' ') + x + std::string((size_t)pick(3), ' ');
          }
          else if (pick(usual[c] ? 40 : 4) == 0) { s += '"'; for (int i = pick(6); i > 0; i--) { const char* b = bits[pick(nbits)]; if (*b != '"') s += b; else s += "\"\""; } s += '"'; }
          else { const char* b = usual[c] && pick(12) ? usual[c] : bits[pick(nbits)]; if (!strpbrk(b, "\",\r\n")) s += b; }
        }
        if (r < nr || pick(2)) s += eol;
        if (pick(20) == 0) s += eol;
      }
    } else {                     // JSON, now and then broken
      bool arr = pick(2);
      if (arr) s += "[";
      for (int r = 0, nr = pick(30); r < nr; r++) {
        if (r && arr) s += ",";
        s += "{";
        for (int c = 0, k = 0; c < 5; c++) if (pick(4)) { if (k++) s += ","; s += format(pick(40) ? "\"k%d\":%s" : "\"\\u006b%d\":%s", c, js[pick(pick(30) ? 14 : 17)]); }
        s += "}";
        s += pick(4) ? "\n" : arr ? " " : pick(4) ? "\n\n" : pick(2) ? "\n \n" : "\r\n\r \t\r\n";
      }
      if (arr) s += "]";
    }
    int force = pick(16) | 8;
    // Reads the input in several ways, all of which must give the same.
    auto check = [&](const Texts& in, std::string* out) {
      std::string a = run(in, 1 << 17, false, 1, force);
      for (int v = 0; v < 4; v++) {
        size_t chunk = v < 2 ? 64 : 64 * (size_t)(1 + pick(6));
        if (differ(in, a, run(in, chunk, v & 1, v == 3 ? 3 : 1, force), format("chunk %zu simd %d force %d", chunk, v & 1, force))) return false;
      }
      errors += !a.compare(0, 6, "error:");
      *out = a;
      return true;
    };
    std::string a, b;
    if (!check(Texts{s}, &a)) return 1;

    // The same input cut into arbitrary files, which mostly fails but must do so every time.
    if (pick(4) == 0) {
      size_t cut = s.empty() ? 0 : g() % s.size();
      if (!check(Texts{s.substr(0, cut), s.substr(cut), pick(2) ? s : ""}, &a)) return 1;
    }
    // Good files, which must give the same as one file with everything in it.
    Texts files;
    std::string one;
    if (pick(2)) {
      const int nc = 2 + pick(4);
      force |= 2;
      for (int c = 0; c < nc; c++) one += format("%s%c", c ? "," : "", 'a' + c);
      one += "\n";
      for (int f = 0, nf = 2 + pick(4); f < nf; f++) {
        std::vector<int> order;
        for (int c = 0; c < nc; c++) order.push_back(c);
        if (f && pick(2)) std::shuffle(order.begin(), order.end(), g);
        const std::string eol = pick(2) ? "\n" : "\r\n";
        std::string t;
        if (pick(8) == 0) t += "\xef\xbb\xbf";
        for (int c = 0; c < nc; c++) t += format("%s%c", c ? "," : "", 'a' + order[(size_t)c]);
        const bool quoted = pick(2);
        for (int r = pick(12); r > 0; r--) {
          std::vector<std::string> cell;
          for (int c = 0; c < nc; c++) {
            const char* x = bits[pick(nbits)];
            if (quoted && pick(3) == 0) cell.push_back(*x == '"' ? "\"\"\"\"" : "\"" + std::string(x) + "\"");
            else cell.push_back(strpbrk(x, "\",\r\n") ? "" : x);
          }
          t += eol;
          for (int c = 0; c < nc; c++) { t += (c ? "," : "") + cell[(size_t)order[(size_t)c]]; one += (c ? "," : "") + cell[(size_t)c]; }
          one += "\n";
          if (pick(20) == 0) t += eol;
        }
        if (pick(2)) t += eol;
        files.push_back(t);
        if (pick(8) == 0) files.push_back("");
      }
    } else {
      for (int f = 0, nf = 2 + pick(3); f < nf; f++) {
        const bool arr = pick(2);
        std::string t = arr ? "[" : "";
        for (int r = 0, nr = pick(8); r < nr; r++) {
          std::string x = "{\"k0\":1";
          for (int c = 1; c < 5; c++) if (!one.size() || pick(4)) x += format(",\"k%d\":%s", c, js[pick(14)]);
          x += "}";
          one += x + "\n";
          t += (r && arr ? "," : "") + x + (pick(4) || !arr ? "\n" : " ");
        }
        files.push_back(arr ? t + "]" : t);
      }
    }
    if (!check(files, &a) || !check(Texts{one}, &b)) return 1;
    if (differ(files, b, a, format("one file and several files, force %d", force))) return 1;
    n++;
  }
  printf("%ld inputs, %ld of them rejected with an error, no mismatch\n", n, errors);
}
