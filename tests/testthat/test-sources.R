test_that("the fast kernels are in use where the CPU has them", {
  cpu <- if (file.exists("/proc/cpuinfo")) readLines("/proc/cpuinfo", 40) else ""
  skip_if_not(any(grepl("avx2", cpu)))
  expect_identical(simd(), "avx2")
})

test_that("compressed files, connections, URLs and odd paths", {
  want <- data.frame(a = 1:2, b = c("x", "y"))
  txt <- c("a,b", "1,x", "2,y")
  dir <- tempfile(if (l10n_info()[["UTF-8"]]) "with space \u00f8" else "with space"); dir.create(dir)
  p <- function(x) file.path(dir, x)
  writeLines(txt, p("f.csv"))
  for (z in c("gz", "bz2", "xz")) {
    con <- switch(z, gz = gzfile, bz2 = bzfile, xz = xzfile)(p(z), "w"); writeLines(txt, con); close(con)
    expect_identical(read_fast(p(z)), want, info = z)
  }
  expect_identical(read_fast(p("f.csv")), want)
  expect_identical(read_fast(file(p("f.csv"))), want)
  expect_identical(read_fast(textConnection(txt)), want)
  for (top in c("file://", if (.Platform$OS.type == "windows") "file:///")) {
    url <- paste0(top, normalizePath(p("f.csv")))
    expect_identical(read_fast(url), want)
    expect_identical(readfast:::as_source(url)$temp, character())
  }
  con <- file(p("f.csv")); expect_identical(readfast:::as_source(con)$temp, character())
  expect_error(isOpen(con), "invalid connection")
  expect_identical(read_fast(file(p("gz"))), want)
  con <- file(p("f.csv"), "rb"); readBin(con, "raw", 4); expect_identical(names(read_fast(con)), c("V1", "V2")); close(con)
  expect_error(read_fast(p("nope.csv")), "does not exist")
  expect_error(read_fast(dir), "does not exist")
  if (nzchar(Sys.which("zip"))) {   # unpacked in a directory of its own, which has to go as well
    old <- setwd(dir); utils::zip("f.zip", "f.csv", flags = "-q"); setwd(old)
    expect_identical(read_fast(p("f.zip")), want)
    expect_identical(attr(read_fast_schema(p("f.zip")), "rows"), 2)
  }
  expect_length(list.files(tempdir(), "^readfast-"), 0L)
  file.create(p("empty")); expect_identical(dim(read_fast(p("empty"))), c(0L, 0L))
  unlink(dir, recursive = TRUE)
})

test_that("lines", {
  txt <- "  a, \"b\nNA\n\nlast"
  everywhere(expect_identical(read_fast_lines(csv(txt)), c("  a, \"b", "NA", "", "last")))
})

test_that("lazy strings behave like ordinary ones", {
  n <- 30000
  x <- sprintf("id-%05d-%s", sample(n), strrep("z", sample(0:40, n, TRUE)))
  x[c(5, n)] <- NA
  txt <- c("k,x\n", paste0("a,", ifelse(is.na(x), "", x), "\n"))
  lazy <- function(...) .Call(readfast:::C_rf_is_lazy, ...)
  d <- rf(txt, threads = 2)
  expect_true(lazy(d$x))
  expect_false(lazy(d$k))
  expect_identical(head(d$x), x[1:6])
  expect_identical(d$x[c(n, 1, NA, n + 1, 0)], x[c(n, 1, NA, n + 1, 0)])
  expect_identical(d$x[[7]], x[7])
  expect_identical(d[d$x %in% x[10:12] & !is.na(d$x), "x"], x[10:12])
  expect_identical(d$x, x)
  y <- rf(txt)$x; y[3] <- "new"; expect_identical(y[2:4], c(x[2], "new", x[4]))
  y <- rf(txt); z <- y; z$x[1:2] <- "new"
  expect_identical(y$x, x); expect_identical(z$x, c("new", "new", x[-(1:2)]))
  y <- rf(txt)$x; gc(); expect_identical(unserialize(serialize(y, NULL)), x)
  y <- rf(txt)$x; expect_identical(order(y), order(x))
  y <- rf(txt)$x; for (i in seq_along(y)) if (!identical(y[[i]], x[i])) stop(i); expect_false(lazy(y))
  expect_false(lazy(rf(txt, lazy = FALSE)$x))
  expect_identical(rf(txt, lazy = FALSE)$x, x)
})

test_that("a lack of memory for text is an error, not an interrupt", {
  skip_on_cran()
  skip_on_os(c("windows", "mac"))   # how much R itself needs was only tried on Linux
  x <- csv(strrep("ab\ncd\nef\n", 1e6))   # takes 23 MB in R
  was <- mem.maxVSize()
  # The user's error handler must not run for an error that is caught. Here it would make room.
  old <- options(error = quote(mem.maxVSize(Inf)))
  on.exit({ options(old); mem.maxVSize(was) })
  limit <- gc()[2, 4]   # the lowest that R takes
  mem.maxVSize(limit)
  hold <- raw(max(0, limit - gc()[2, 2] - 16) * 2^20)   # leaves 16 MB, of which R wants 13 free
  got <- tryCatch({ read_fast(x, header = FALSE, threads = 1); "no error" },
                  error = conditionMessage, interrupt = function(e) "interrupt")
  mem.maxVSize(was)
  expect_match(got, "memory")
})

test_that("a finalizer can use a lazy column while rows are taken from it", {
  skip_on_cran()   # a collection comes only once lazy columns hold 256 MB
  u <- paste0(1:10000, strrep("x", 4000))
  x <- rf(c("a\n", paste0(u, "\n")))$a
  i <- 10000:1
  held <- list()
  used <- FALSE
  for (k in 1:12) {
    local({ col <- x; reg.finalizer(new.env(), function(e) { used <<- TRUE; sort(col) }) })
    y <- x[i]
    held[[k]] <- x
    x <- y
    if (used) break
  }
  expect_true(used)
  expect_identical(y[1:10000], if (k %% 2) rev(u) else u)
})

test_that("strings are the same whichever way they are made", {
  n <- 20000
  x <- sprintf("a%d-%s", sample(n), strrep("\u00e9", sample(0:9, n, TRUE)))
  y <- sample(c(x[1:9000], sprintf("%x", 1:9000 + 1e6)), n, TRUE)   # shares strings with x
  x[c(1, 77, n)] <- NA
  x[c(2, 300)] <- ""
  field <- function(v) ifelse(is.na(v), "", ifelse(v == "", "\"\"", v))
  txt <- c("k,x,y\n", paste0("q,", field(x), ",", y, "\n"))
  want <- data.frame(k = "q", x = x, y = y)
  both_orders(for (th in 1:3) for (lazy in c(TRUE, FALSE)) {
    d <- rf(txt, lazy = lazy, threads = th)
    expect_identical(d$x[3], x[3])                   # one string first, then all
    expect_identical(d, want)
    gc()
    expect_identical(d, want)
    e <- d
    e$x[5] <- "new"
    expect_identical(e$x[4:6], c(x[4], "new", x[6]))
    expect_identical(unserialize(serialize(d, NULL)), want)
    expect_identical(nchar(rf(txt, lazy = lazy, threads = th)$y), nchar(y))
  })
  latin <- iconv(paste0(txt, collapse = ""), "UTF-8", "latin1", toRaw = TRUE)[[1]]
  both_orders(expect_identical(read_fast(latin, encoding = "latin1")$x, x))
  js <- paste0('{"x":', ifelse(is.na(x), "null", paste0('"', x, '"')), "}\n")
  both_orders(expect_identical(rf(js)$x, x))
})

test_that("names, NA strings and comments in latin1", {
  rf1 <- function(x, ...) read_fast(iconv(x, "UTF-8", "CP1252", toRaw = TRUE)[[1]], encoding = "latin1", ...)
  name <- "\u00e9t\u00e9"
  x <- paste0(name, ",b\n1,x\n2,y\n")
  expect_identical(rf1(x, col_select = name), setNames(data.frame(1:2), name))
  expect_identical(rf1(x, col_types = setNames("double", name))[[1]], c(1, 2))
  expect_identical(rf1("\u00e9 z\na,b\n1,x\n", comment = "\u00e9"), data.frame(a = 1L, b = "x"))
  expect_identical(rf1("a\nx\n\u20ac\n", na = "\u20ac")$a, c("x", NA))
  # JSON may have escapes as well. What latin1 does not have stays one.
  x <- "{\"\u00e9t\\u00e9\":\"\u00e9 \\u00e9 \\u20ac \\u0041\"}\n{\"\\u00e9t\u00e9\":\"\\u65e5 \\ud83d\\ude00\\n\"}\n"
  for (lazy in c(TRUE, FALSE))
    expect_identical(rf1(x, col_select = name, lazy = lazy), setNames(data.frame(c("\u00e9 \u00e9 \u20ac A", "\\u65e5 \\ud83d\\ude00\n")), name))
  expect_identical(rf1("{\"\\u4E00\":1,\"v\":\"\\u4E00\"}\n{\"\\u4e00\":2,\"v\":\"\\u4e00\"}\n"), data.frame(`\\u4e00` = 1:2, v = c("\\u4e00", "\\u4e00"), check.names = FALSE))
})

test_that("messages with text from a file are valid, whatever its encoding", {
  skip_if_not(l10n_info()[["UTF-8"]])
  latin1 <- function(x) iconv(x, "UTF-8", "latin1", toRaw = TRUE)[[1]]
  f <- tempfile(c("a", "b"))
  on.exit(unlink(f))
  writeBin(latin1("\u00e9t\u00e9,b\nx,1\n"), f[1]); writeBin(latin1("b\n1\n"), f[2])
  expect_error(read_fast(f, encoding = "latin1", delim = ","), "There is no column \"\u00e9t\u00e9\", but", fixed = TRUE)
  expect_error(read_fast(rev(f), encoding = "latin1", delim = ","), "There is a column \"\u00e9t\u00e9\" that", fixed = TRUE)
  near <- function(x, ...) tryCatch(read_fast(x, format = "json", ...), error = conditionMessage)
  expect_match(near(latin1("{\"a\":x\u00e9}"), encoding = "latin1"), "near: x\u00e9}", fixed = TRUE)
  for (n in 20:30) {   # cut in the middle of a character
    x <- near(charToRaw(enc2utf8(paste0("{\"a\":", strrep("x", n), "\u00e9\u20ac\u00e9\u20ac\u00e9}"))))
    expect_true(validUTF8(x))
    expect_match(x, paste0("near: ", strrep("x", n)), fixed = TRUE)
  }
})

test_that("schema and arguments", {
  s <- read_fast_schema(csv("a|b\n1|x\n2.5|y\n"))
  expect_identical(s$type, c("double", "character"))
  expect_identical(attr(s, "delim"), "|")
  expect_identical(attr(s, "rows"), 2)
  expect_error(rf("a", delim = ",,"), "single")
  expect_error(rf("a", threads = "x"), "threads")
  expect_error(read_fast(1), "file")
  expect_s3_class(rf("a\n1\n", tibble = TRUE), "tbl_df")
})

test_that("connections that are already open", {
  f <- tempfile()
  on.exit(unlink(f))
  for (open in list(file, gzfile, bzfile, xzfile)) {
    con <- open(f, "wb"); writeLines(c("a,b", "1,x"), con); close(con)
    for (mode in c("r", "rt", "rb")) {
      con <- open(f, mode)
      expect_identical(read_fast(con), data.frame(a = 1L, b = "x"))
      expect_true(isOpen(con))
      close(con)
    }
    expect_identical(read_fast(open(f)), data.frame(a = 1L, b = "x"))
  }
})

test_that("bzip2 and zstd files that end too early are an error", {
  bytes <- charToRaw(paste0("a\n", paste(1:200000, collapse = "\n"), "\n"))
  z <- tempfile()
  kinds <- list(bzfile = bzfile, zstd = if (exists("zstdfile", baseenv())) get("zstdfile", baseenv()))
  for (open in kinds[lengths(kinds) > 0]) {
    con <- tryCatch(open(z, "wb"), error = function(e) NULL)   # R may be built without it
    if (is.null(con)) next
    writeBin(bytes, con); close(con)
    whole <- readBin(z, "raw", 1e8); k <- length(whole)
    expect_identical(read_fast(z)$a, 1:200000)
    writeBin(c(whole, whole), z)
    expect_identical(nrow(read_fast(z, header = TRUE, col_types = "character")), 400001L)
    if (identical(open, bzfile)) {   # something else behind the data, which R warns about
      writeBin(c(whole, raw(20000)), z)
      expect_identical(suppressWarnings(read_fast(z))$a, 1:200000)
    }
    for (n in c(5, 100, k %/% 2, k %/% 2 + 1, k - 5, k - 4, k - 1)) {
      writeBin(whole[seq_len(n)], z)
      expect_error(read_fast(z), "damaged or incomplete", info = n)
      expect_error(read_fast(z, n_max = 1e6), "damaged or incomplete", info = n)
    }
  }
  expect_length(list.files(tempdir(), "^readfast-"), 0L)
  unlink(z)
})

test_that("no connection stays open when reading one fails", {
  con <- textConnection("a"); f <- tempfile()   # not in binary mode
  before <- getAllConnections()
  expect_error(readfast:::copy_part(con, f, 10), "binary")
  expect_identical(getAllConnections(), before)
  close(con); unlink(f)
})

test_that("a full disk is an error", {
  skip_if_not(file.exists("/dev/full") && file.exists("/proc/self/fd"))
  con <- rawConnection(charToRaw(strrep("a,b\n", 5000)))
  on.exit(close(con))
  expect_error(suppressWarnings(readfast:::copy_connection(con, "/dev/full")), "full")
})

test_that("gzip files are decompressed right, or not at all", {
  n <- 60000L
  plain <- tempfile(fileext = ".csv"); z <- tempfile(fileext = ".gz")
  writeLines(c("a,b", paste0(1:n, ",", strrep("xy", 1:n %% 150L), 1:n * 7)), plain)
  bytes <- readBin(plain, "raw", 1e8)
  want <- read_fast(plain)
  for (level in c(0, 1, 6, 9)) {   # 0: stored blocks
    con <- gzfile(z, "wb", compression = level); writeBin(bytes, con); close(con)
    expect_identical(read_fast(z), want, info = level)
  }
  good <- readBin(z, "raw", 1e8)
  put <- function(x) { writeBin(x, z); z }
  expect_identical(read_fast(put(c(good, raw(100)))), want)          # padding
  con <- gzfile(z, "wb"); writeBin(charToRaw("1,x\n"), con); close(con)
  two <- read_fast(put(c(good, readBin(z, "raw", 1e8))))              # two members
  expect_identical(nrow(two), n + 1L)
  k <- length(good)
  for (m in c(2, 5, 15, k %/% 3, k - 9, k - 1)) {
    expect_error(read_fast(put(good[seq_len(m)])), "ends too early")
    expect_error(read_fast(z, n_max = 1e6), "ends too early")
  }
  bad <- good; bad[k - 7] <- xor(bad[k - 7], as.raw(1)); expect_error(read_fast(put(bad)), "damaged")
  put(good)
  expect_identical(nrow(read_fast(c(z, plain, z, z), threads = 3)), 4L * n)
  expect_error(read_fast(c(plain, put(bad), z), threads = 3), "damaged")
  expect_length(list.files(tempdir(), "^readfast-"), 0L)
  unlink(c(plain, z))
})

test_that("other R code that runs meanwhile does not change what is wrong with a gzip file", {
  skip_if_not(capabilities("tcltk"))
  skip_if_not(tryCatch(suppressWarnings(requireNamespace("tcltk", quietly = TRUE)), error = function(e) FALSE))
  f <- tempfile(c("good", "bad"), fileext = ".gz")
  on.exit(unlink(f))
  for (i in f) { con <- gzfile(i, "wb"); writeLines(as.character(1:300000), con); close(con) }
  b <- readBin(f[2], "raw", 1e7)
  b[length(b) - 6] <- xor(b[length(b) - 6], as.raw(255))   # in the checksum
  writeBin(b, f[2])
  go <- TRUE
  again <- function() if (go) {
    try(rf("a,b\n1,2\n3\n"), silent = TRUE)   # another error
    tcltk::tcl("after", 1L, again)
  }
  again()
  got <- tryCatch(read_fast(f, header = FALSE, threads = 1), error = conditionMessage)
  go <- FALSE
  expect_match(got, "The compressed data are damaged", fixed = TRUE)
})

test_that("a stored block of a gzip file can follow a compressed one anywhere", {
  x <- charToRaw(paste0("a\n", strrep("1234567\n", 90000)))
  z <- tempfile(); con <- gzfile(z, "wb"); writeBin(x, con); close(con)
  end <- utils::tail(readBin(z, "raw", 1e7), 8)   # checksum and size
  two <- function(n) as.raw(c(n %% 256, n %/% 256))
  stored <- function(x, last = FALSE) c(as.raw(last), two(length(x)), two(65535 - length(x)), x)
  many <- function(x) unlist(lapply(seq(1, length(x), 65535), function(i) stored(x[i:min(length(x), i + 65534)])))
  coded <- function(x) {   # a block with the fixed codes, for bytes below 144
    bits <- c(0, 1, 0, vapply(as.integer(x) + 48L, function(b) b %/% 2^(7:0) %% 2, numeric(8)), rep(0, 7))
    packBits(as.integer(c(bits, rep(0, -length(bits) %% 8))))
  }
  n <- 524288   # the size of the output buffer
  for (from in n - 0:4) for (size in 1:4) {
    at <- from + seq_len(size)
    writeBin(c(as.raw(c(31, 139, 8, 0, 0, 0, 0, 0, 0, 3)), many(x[seq_len(from)]), coded(x[at]),
               many(x[(from + size + 1):length(x)])[-1], stored(raw(), TRUE), end), z)   # [-1]: it began in the last byte
    expect_identical(read_fast(z)$a, rep(1234567L, 90000), info = c(from, size))
  }
  unlink(z)
})

test_that("n_max reads only the top of a compressed file, with the same result", {
  n <- 300000L                       # 9 MB, more than the first part
  x <- paste0(1:n, ",\"", sprintf("%020d", 1:n), "\"")
  x[150000] <- "150000,\"a \"\"b\"\"\n\nc\""
  x[n] <- "last,\"z\""
  plain <- tempfile(fileext = ".csv"); writeLines(c("a,b", x), plain)
  z <- tempfile(fileext = ".gz"); con <- gzfile(z, "wb", compression = 1); writeBin(readBin(plain, "raw", 1e8), con); close(con)
  for (k in c(0, 1, 10, 130000, 150000, 150001, 170000, n - 1, n, n + 5)) for (th in 1:2)
    expect_identical(read_fast(z, n_max = k, threads = th), read_fast(plain, n_max = k, threads = th), info = k)
  expect_error(read_fast(z, n_max = 5, col_select = "nope"), "no column")
  writeLines(c("a,b", x[1:20], "7", x[-(1:20)]), plain)
  con <- gzfile(z, "wb", compression = 1); writeBin(readBin(plain, "raw", 1e8), con); close(con)
  why <- function(...) tryCatch(read_fast(...), error = conditionMessage)
  expect_match(why(z, n_max = 21), "Row 21 has 1 field")
  for (k in c(5, 20, 21, 1000)) expect_identical(why(z, n_max = k), why(plain, n_max = k))
  expect_length(list.files(tempdir(), "^readfast-"), 0L)
  unlink(c(plain, z))
})
