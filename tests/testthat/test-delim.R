test_that("types are detected", {
  everywhere({
    d <- rf("i,d,b,s,day,at,big,none\n1,1.5,TRUE,x,2024-02-29,2024-01-02 03:04:05,3000000000,\n-2,1e-3,false,y,1969-12-31,1970-01-01T00:00:00.25Z,-5,NA\n")
    expect_identical(vapply(d, typeof, ""), c(i = "integer", d = "double", b = "logical", s = "character",
                                              day = "double", at = "double", big = "double", none = "logical"))
    expect_identical(d$i, c(1L, -2L))
    expect_identical(d$d, c(1.5, 1e-3))
    expect_identical(d$b, c(TRUE, FALSE))
    expect_identical(d$day, as.Date(c("2024-02-29", "1969-12-31")))
    expect_equal(as.numeric(d$at), c(1704164645, 0.25))
    expect_s3_class(d$at, "POSIXct")
    expect_identical(d$big, c(3e9, -5))
    expect_identical(d$none, c(NA, NA))
  })
})

test_that("integers of every width and sign are exact", {
  x <- unique(as.integer(c(0, outer(c(1, -1), c(10^(0:9), 10^(0:9) - 1, 10^(1:9) + 7, 2147483647, 12345678, 123456789)))))
  everywhere({
    expect_identical(rf(c("x\n", paste0(x, "\n")))$x, x)
    expect_identical(rf(c("a,x\r\n", paste0("q,", x, "\r\n")))$x, x)
  })
})

test_that("doubles are correctly rounded", {
  set.seed(42)
  bits <- function(n) { r <- readBin(as.raw(sample(0:255, 8 * n, TRUE)), "double", n); r[is.finite(r)] }
  x <- c(0, 0.1, 0.5, 123.456, 1e22, 1e23, 5e-324, 2.2250738585072014e-308, 1.7976931348623157e308,
         9007199254740993, 4503599627370496.5, bits(3000), rnorm(3000), runif(3000) * 10^sample(-8:8, 3000, TRUE))
  text <- c(sprintf("%.17g", x), sprintf("%.15g", x), sprintf("%.3f", x[abs(x) < 1e15]),
            "1.", ".5", "-.5", "+1.5", "1E5", "1e+5", "123456789012345678901234567890", "0.000000000000000000000000000012345678901234567890",
            "9007199254740993.0", "1.00000000000000011102230246251565404236316680908203125", "-0.0")
  want <- vapply(text, function(t) scan(text = t, quiet = TRUE, what = 0), 0, USE.NAMES = FALSE)
  # R's own parser is not always correctly rounded, so go through the exact value instead.
  exact <- as.numeric(tryCatch(system2("python3", c("-c", shQuote("import sys\nfor l in sys.stdin: print(float(l).hex())")),
                                       input = text, stdout = TRUE), error = function(e) NULL))   # no python3
  skip_if(length(exact) != length(text), "python3 is needed for exact reference values")
  everywhere({
    got <- suppressWarnings(rf(c("x\n", paste0(text, "\n"))))$x   # some lose digits
    expect_identical(got, exact)
    got <- suppressWarnings(rf(c("x,y\n", paste0(text, ",", rev(text), "\n"))))
    expect_identical(got$x, exact)
    expect_identical(got$y, rev(exact))
  })
  expect_equal(want, exact)
})

test_that("special numbers", {
  d <- rf("x\n1.5\nInf\n-inf\nNaN\nNA\n")
  expect_identical(d$x, c(1.5, Inf, -Inf, NaN, NA))
  expect_identical(1 / rf("x\n0.5\n-0.0\n")$x[2], -Inf)
})

test_that("things that only look like numbers stay text", {
  for (bad in c("-", ".", "-.", "1.2.3", "1-2", "1e", "e5", "--1", "12a", "1 2", "0x10", "1,5"))
    expect_identical(rf(c("x;y\n", "1;1\n", bad, ";2\n"), delim = ";", dec = ".")$x, c("1", bad), info = bad)
  everywhere(expect_identical(rf("zip,n\n00712,0\n12345,0.5\n")$zip, c("00712", "12345")))
  expect_identical(rf("x\n0\n-0\n0.5\n")$x, c(0, 0, 0.5))
  expect_identical(rf("x\n1.5\n007.5\n")$x, c("1.5", "007.5"))
  expect_identical(rf("x\n00712\n", col_types = "integer")$x, 712L)
})

test_that("impossible dates stay text", {
  for (bad in c("2023-02-29", "2024-13-01", "2024-00-10", "2024-01-32", "2024-1-01", "1900-02-29"))
    expect_identical(rf(c("x\n2024-01-01\n", bad, "\n"))$x, c("2024-01-01", bad), info = bad)
  days <- seq(as.Date("1600-01-01"), as.Date("2400-12-31"), by = "13 days")
  expect_identical(rf(c("x\n", paste0(format(days), "\n")))$x, as.Date(as.numeric(days)))
  t <- rf("x\n2024-06-01T12:00:00+02:00\n2024-06-01 12:00\n2024-06-01\n2024-06-01T12:00:00-0530\n")$x
  expect_identical(format(t, "%Y-%m-%d %H:%M:%S"), c("2024-06-01 10:00:00", "2024-06-01 12:00:00", "2024-06-01 00:00:00", "2024-06-01 17:30:00"))
})

test_that("datetimes are exact in every layout", {
  set.seed(7)
  sec <- c(0, -1, 951782400, 951868799, 4107542400, round(runif(60, -3e10, 2.5e11)))   # years 1019 to 9892
  p <- as.POSIXct(sec, origin = "1970-01-01", tz = "UTC")
  day <- format(p, "%Y-%m-%d")
  clock <- format(p, "%H:%M:%S")
  read <- function(x, eol = "\n") as.numeric(rf(c("k,x", eol, paste0("k,", x, eol)))$x)
  everywhere({
    offset <- c("Z" = 0, "+00:00" = 0, "+02:00" = 7200, "-05:30" = -19800, "+0100" = 3600, "-03" = -10800)
    expect_identical(read(paste(day, clock)), sec)
    for (z in names(offset)) expect_identical(read(paste0(day, "T", clock, z)), sec - offset[[z]], info = z)
    for (k in c(1:9, 12)) {
      f <- formatC(floor(runif(length(sec), 0, 10^k)), width = k, flag = "0", format = "f", digits = 0)
      want <- sec + as.numeric(f) / 10^k
      expect_identical(read(paste0(day, " ", clock, ".", f)), want, info = k)
      expect_identical(read(paste0(day, "T", clock, ".", f, "Z"), "\r\n"), want, info = k)
      expect_identical(read(paste0(day, "T", clock, ".", f, "+01:00")), sec - 3600 + as.numeric(f) / 10^k, info = k)
    }
    expect_identical(read(paste(day, substr(clock, 1, 5))), sec - as.numeric(substr(clock, 7, 8)))
    # Quotes and missing values, and rows of different length.
    x <- paste(day, clock)
    x[c(3, 17, 18, 40)] <- c("", "NA", "NA", "")
    want <- replace(sec, c(3, 17, 18, 40), NA)
    expect_identical(read(x), want)
    expect_identical(read(paste0("\"", x, "\"")), want)
    x[seq(2, 60, 7)] <- paste0(x[seq(2, 60, 7)], ".5Z")
    want[seq(2, 60, 7)] <- want[seq(2, 60, 7)] + 0.5
    x[which(is.na(want))] <- ""
    expect_identical(read(x), want)
    d <- rf(c("k,x\n", paste0("k,\"", day, "\"\n")))$x
    expect_identical(d, as.Date(day))
  })
})

test_that("impossible datetimes stay text", {
  ok <- "2024-06-01 12:00:00"
  for (bad in c("2024-06-01 24:00:00", "2024-06-01 12:60:00", "2024-06-01 12:00:61", "2024-06-31 12:00:00", "2024-06-01x12:00:00",
                "2024-06-01 12:00:00.", "2024-06-01 12:00:00.5x", "2024-06-01 12:00:00ZZ", "2024-06-01 12:00:00+16:00", "2024-06-01 12:00:00+01:60",
                "2024-06-01 12:00:0", "2024-06-01 12-00-00", "2024-06-01 12:00:00 ab", "2024-06-01 12:00:00.1Z2"))
    everywhere(expect_identical(rf(c("k,x\n", paste0("k,", c(rep(ok, 6), bad, ok), "\n")))$x, c(rep(ok, 6), bad, ok), info = bad))
})

test_that("unix times in seconds, milliseconds, microseconds and with decimals", {
  set.seed(8)
  sec <- c(1000000000, 2147483647, floor(runif(60, 1e9, 2.1e9)))
  frac <- sprintf("%06d", sample.int(1e6, length(sec)) - 1L)
  everywhere({
    x <- as.integer(sec)
    x[c(5, 30)] <- NA
    for (na in c("", "NA")) expect_identical(rf(c("k,x\n", paste0("k,", ifelse(is.na(x), na, sprintf("%.0f", sec)), "\n")))$x, x)
    ms <- sec * 1000 + as.numeric(substr(frac, 1, 3))
    expect_identical(rf(c("k,x\r\n", paste0("k,", sprintf("%.0f", c(ms, -ms, 0, 7)), "\r\n")))$x, c(ms, -ms, 0, 7))
    us <- sec * 1e6 + as.numeric(frac)
    expect_identical(rf(c("k,x\n", paste0("k,", sprintf("%.0f", c(us, NA)), "\n")))$x, c(us, NA))
    expect_identical(rf(c("k,x\n", paste0("k,", sprintf("%.0f", sec), ".", frac, "\n")))$x, us / 1e6)
    expect_identical(rf(c("k,x\n", paste0("k,", sprintf("%.0f", c(sec, 2147483648)), "\n")))$x, c(sec, 2147483648))
    late <- c(sprintf("%.0f", ms), "0123456789012", sprintf("%.0f", ms))
    expect_identical(rf(c("k,x\n", paste0("k,", late, "\n")))$x, late)
  })
})

test_that("missing values that look like numbers or dates are missing in every row", {
  everywhere({
    for (v in list(c("-999", 1:9), c("9999999999", 1:9), c("-999.0", 1:9), c("0", 1:9 + 1700000000), c("-1", 1:9 + 1.7e12), c("0", 1:9 + 1700000000.25), c("-9.5", 1:9 / 4))) {
      x <- rep(v, length.out = 47)
      expect_identical(is.na(rf(c("k,x\n", paste0("k,", x, "\n")), na = v[1])$x), x == v[1], info = v[1])
    }
    for (v in list(c("1900-01-01", "2024-05-06"), c("9999-12-31 00:00:00", "2024-05-06 07:08:09"))) {
      x <- rep(v[c(1, 2, 2, 2, 2, 2)], length.out = 47)
      expect_identical(is.na(rf(c("k,x\n", paste0("k,", x, "\n")), na = v[1])$x), x == v[1], info = v[1])
    }
  })
})

test_that("a type that turns out too narrow late in the file loses nothing", {
  n <- 200000
  for (late in c("1.5", "3000000000", "oops", "2024-01-01")) {
    x <- as.character(seq_len(n))
    x[n - 777] <- late
    d <- rf(c("k,x\n", paste0("a,", x, "\n")), threads = 3)
    if (late == "1.5" || late == "3000000000") expect_identical(d$x, as.numeric(x)) else expect_identical(d$x, x)
  }
  x <- rep("", n); x[n - 5] <- "7"
  expect_identical(rf(c("k,x\n", paste0("a,", x, "\n")))$x, as.integer(x))
})

test_that("quotes, escapes and embedded newlines", {
  everywhere({
    d <- rf("a,b\n\"x, y\",1\n\"line1\nline2\",2\n\"say \"\"hi\"\"\",3\n\"\",4\n,5\n\"NA\",6\nNA,7\n\"\"\"\",8\n")
    expect_identical(d$a, c("x, y", "line1\nline2", "say \"hi\"", "", NA, "NA", NA, "\""))
    expect_identical(d$b, 1:8)
  })
  expect_identical(rf("a,b\n\"1\",\"x\"\n\"NA\",\"y\"\n\"3\",\"z\"\n")$a, c(1L, NA, 3L))
})

test_that("quotes in odd places are taken literally", {
  everywhere({
    d <- rf("a,b\n5\" pipe,1\nplain,2\n6\" and 7\",3\n\"he said \"hi\" to me\",4\nx,5\n")
    expect_identical(d$a, c("5\" pipe", "plain", "6\" and 7\"", "he said \"hi\" to me", "x"))
    expect_identical(d$b, 1:5)
  })
  expect_error(rf("a,b\n1,\"never closed\n2,3\n"), "never closed")
  expect_identical(rf("a,b\n1,\"x\n2,y\"\n", quote = "")$b, c("\"x", "y\""))
})

test_that("line endings, blank lines and missing final newline", {
  want <- data.frame(a = 1:3, b = c("x", "y", "z"))
  everywhere({
    expect_identical(rf("a,b\n1,x\n2,y\n3,z"), want)
    expect_identical(rf("a,b\r\n1,x\r\n2,y\r\n3,z\r\n"), want)
    expect_identical(rf("a,b\r\n1,x\r\n2,y\r\n3,z"), want)
    expect_identical(rf("a,b\n\n1,x\n\n\n2,y\n3,z\n\n\n"), want)
    expect_identical(rf("\r\na,b\r\n1,x\r\n\r\n2,y\r\n\r\n\r\n3,z\r\n\r\n"), want)
    expect_identical(rf("a\n1\n\n3\n")$a, c(1L, NA, 3L))
  })
  expect_identical(rf("a,b\r1,x\r2,y\r3,z\r"), want)
  expect_identical(rf("\xef\xbb\xbfa,b\n1,x\n2,y\n3,z\n"), want)
})

test_that("ragged rows are reported or filled", {
  everywhere({
    expect_error(rf("a,b,c\n1,2,3\n4,5\n6,7,8\n"), "Row 2 has 2 fields, but 3 were expected")
    expect_error(rf("a,b\n1,2\n4,5\n6,7,8\n", header = TRUE), "Row 3 has 3 fields")
    expect_identical(rf("a,b,c\n1,2,3\n4\n\n6,7,8\n", fill = TRUE), data.frame(a = c(1L, 4L, 6L), b = c(2L, NA, 7L), c = c(3L, NA, 8L)))
  })
  expect_identical(names(rf("a,b\n1,2\n3,4\n5,6,7\n", fill = TRUE)), c("a", "b", "V3"))
  expect_identical(rf('a:b,c\n"x":1\n"y":2\n', fill = TRUE), data.frame(a = c("x", "y"), `b,c` = 1:2, check.names = FALSE))
})

test_that("delimiters and decimal commas are detected", {
  for (s in c(",", "\t", ";", "|")) expect_identical(rf(sprintf("a%1$sb\n1%1$sx y\n2%1$sz: w\n", s)), data.frame(a = 1:2, b = c("x y", "z: w")), info = s)
  expect_identical(rf("a;b\n1,5;x\n2,25;y\n"), data.frame(a = c(1.5, 2.25), b = c("x", "y")))
  expect_identical(rf("a;b\n1.5;x,y\n2.25;y,z\n")$a, c(1.5, 2.25))
  expect_identical(rf("just text\nmore words here\n")[[1]], "more words here")
  for (x in c("\"a\" :\"b\"\n\"x\" :1\n\"y:z\" :2\n", "a : b\n\"x\" : 1\n\"y:z\" : 2\n")) expect_identical(rf(x), data.frame(a = c("x", "y:z"), b = 1:2))
})

test_that("headers are detected", {
  expect_identical(names(rf("a,b\n1,2\n")), c("a", "b"))
  expect_identical(rf("1,2\n3,4\n"), data.frame(V1 = c(1L, 3L), V2 = c(2L, 4L)))
  expect_identical(names(rf("id,2019,2020\n7,1,2\n8,3,4\n")), c("id", "2019", "2020"))
  expect_identical(names(rf("a,,a\n1,2,3\n")), c("a", "V2", "a"))
  expect_identical(names(rf("b c\nr1 1 2\nr2 3 4\n")), c("V1", "b", "c"))
  expect_identical(names(rf("a,b\n1,2,\n3,4,\n")), c("a", "b", "V3"))
  expect_identical(names(rf("1,2\n3,4\n", header = TRUE)), c("1", "2"))
  expect_identical(rf("a,b\nc,d\n", header = FALSE)$V1, c("a", "c"))
  expect_identical(dim(rf("a,b\n")), c(0L, 2L))
  expect_identical(dim(rf("")), c(0L, 0L))
})

test_that("skip, comment, n_max, select and types", {
  txt <- "# made by x\n# y\na,b,c\n1,2,p\n3,4,q\n5,6,r\n"
  everywhere({
    expect_identical(rf(txt, comment = "#")$a, c(1L, 3L, 5L))
    expect_identical(rf(txt, skip = 2)$a, c(1L, 3L, 5L))
    expect_identical(rf(txt, skip = 2, n_max = 2)$c, c("p", "q"))
    expect_identical(rf(txt, skip = 2, col_select = c("c", "a")), data.frame(c = c("p", "q", "r"), a = c(1L, 3L, 5L)))
  })
  expect_identical(dim(rf(txt, skip = 2, n_max = 0)), c(0L, 3L))
  expect_error(rf(txt, skip = 2, col_select = "zz"), "no column called \"zz\"")
  expect_identical(rf(txt, skip = 2, col_types = c(a = "character", b = "double")), data.frame(a = c("1", "3", "5"), b = c(2, 4, 6), c = c("p", "q", "r")))
  expect_identical(rf(txt, skip = 2, col_types = "character")$b, c("2", "4", "6"))
  expect_identical(names(rf(txt, skip = 2, col_types = c("guess", "skip", "guess"))), c("a", "c"))
  expect_warning(d <- rf(txt, skip = 2, col_types = c(c = "integer")), "3 values could not be read as integer")
  expect_identical(d$c, rep(NA_integer_, 3))
  expect_error(rf(txt, col_types = "foo"), "Unknown column type")
})

test_that("missing value strings and trimming", {
  expect_identical(rf("a,b\n-,x\n2,-\n", na = c("-", "")), data.frame(a = c(NA, 2L), b = c("x", NA)))
  x <- replace(character(60000), 30000, "n/a ")   # blanks go first, also behind the sample
  expect_identical(rf(c("k,x\n", paste0("k,", x, "\n")), na = c("", "n/a "))$x[30000], "n/a")
  expect_identical(rf("a,b\nx,\ny,NA\n", na = "NA")$b, c("", NA))
  everywhere({
    expect_identical(rf("a, b\n 1 , x \n 2,y\n"), data.frame(a = 1:2, b = c("x", "y")))
    expect_identical(rf("a,b\n1, x \n2,y\n", trim = FALSE)$b, c(" x ", "y"))
  })
})

test_that("large whole numbers", {
  txt <- "x\n9007199254740993\n1\n"
  expect_warning(d <- rf(txt), "2\\^53")
  expect_identical(d$x, c(9007199254740992, 1))
  expect_identical(rf(txt, bigint = "character")$x, c("9007199254740993", "1"))
  x <- rf("x\n9007199254740993\n\n-1\n", bigint = "integer64")$x
  expect_s3_class(x, "integer64")
  expect_identical(writeBin(unclass(x), raw()), as.raw(c(1, 0, 0, 0, 0, 0, 32, 0, 0, 0, 0, 0, 0, 0, 0, 128, rep(255, 8))))
  expect_no_warning(rf("x\n9007199254740992\n"))
})

test_that("text encodings", {
  expect_identical(rf("a\nTroms\u00f8\n\u65e5\u672c\n")$a, c("Troms\u00f8", "\u65e5\u672c"))
  x <- read_fast(as.raw(c(0x61, 0x0a, 0x78, 0xf8, 0x0a)), encoding = "latin1")$a
  expect_identical(enc2utf8(x), "x\u00f8")
  expect_error(read_fast(as.raw(c(0xff, 0xfe, 0x61, 0x00))), "UTF-16")
  expect_error(read_fast(as.raw(c(0x61, 0x2c, 0x00, 0x0a))), "NUL")
})

test_that("the start state of a chunk is right after a quoted newline", {
  # The 64th byte of data is a newline inside quotes.
  txt <- paste0("k,s\n", strrep("a", 58), ",\"xyz\n", "b\"\nc,d\n")
  everywhere(expect_identical(rf(txt), data.frame(k = c(strrep("a", 58), "c"), s = c("xyz\nb", "d"))))
  # The only \\r\\n of the file straddles the border.
  txt <- paste0("k,s\n", strrep("a", 60), ",xy\r\nc,d\n")
  everywhere(expect_identical(rf(txt)$s, c("xy", "d")))
})

test_that("results match base R on random files", {
  set.seed(1)
  accent <- if (l10n_info()[["UTF-8"]]) "\u00e9" else "e"   # else write.csv() would not write it as UTF-8
  for (i in 1:25) {
    n <- sample(1:400, 1)
    word <- function(n) vapply(seq_len(n), function(k) paste(sample(c(letters, ",", "\"", "\n", " x", accent, "7"), sample(1:20, 1), TRUE), collapse = ""), "")
    d <- data.frame(i = sample(-1e6:1e6, n, TRUE), x = signif(rnorm(n) * 10^sample(-5:5, n, TRUE), 12), s = trimws(word(n)), l = sample(c(TRUE, FALSE, NA), n, TRUE), k = paste0("g", sample(3, n, TRUE)))
    d$i[sample(n, n %/% 10)] <- NA
    d$s[!nzchar(d$s)] <- "z"
    f <- tempfile()
    con <- file(f, "wb")   # in text mode, Windows would write each \n as \r\n, in quotes too
    write.csv(d, con, row.names = FALSE, eol = sample(c("\n", "\r\n"), 1))
    close(con)
    for (chunk in c(64L, 4096L)) for (s in c(TRUE, FALSE)) {
      simd(s)
      options(readfast.chunk = chunk)
      got <- read_fast(f, threads = 2, col_types = c(l = "logical", i = "integer", x = "double", s = "character"))
      expect_equal(got, d, tolerance = 0, info = paste(i, chunk, s))
    }
    unlink(f)
  }
  simd(TRUE)
  options(readfast.chunk = NULL)
})

test_that("a first line as long as the first piece read does not hide its line end", {
  for (n in 4090:4097) {
    h <- paste0("a,", strrep("b", n - 2))
    want <- setNames(data.frame(c(1L, 3L), c(2L, 4L)), c("a", strrep("b", n - 2)))
    expect_identical(rf(paste0(h, "\r\n1,2\r\n3,4\r\n")), want)
    expect_identical(rf(paste0(h, "\r\n1,2\r\n3,4")), want)
    expect_identical(rf(paste0(h, "\r1,2\r3,4\r")), want)
  }
  expect_identical(names(rf(paste0("a,\"b\rc\",", strrep("d", 5000), "\n1,2,3\n")))[2], "b\rc")
  # Old Mac files have \r behind rows and \n inside cells.
  x <- paste0(c("a,b", paste0(1:2000, ",\"text\""), "3,\"x\ny\"", "4,z"), "\r", collapse = "")
  expect_identical(rf(x)$b, c(rep("text", 2000), "x\ny", "z"))
})

test_that("a stray \\r or \\n far down does not pass for the line end", {
  # Files with \n, a first line of more than 4096 bytes and a \r in a field
  long <- strrep("c", 5000)
  x <- paste0("a,", long, "\n1,x\ry\n2,z\n")
  want <- setNames(data.frame(1:2, c("x\ry", "z")), c("a", long))
  expect_identical(rf(x), want)
  expect_identical(nrow(rf(x, format = "lines")), 3L)
  expect_identical(rf(paste0("# ", long, "\na,b\n1,x\ry\n2,z\n"), comment = "#")$b, c("x\ry", "z"))
  f <- tempfile(c("a", "b"))
  for (i in f) writeBin(csv(x), i)
  expect_identical(read_fast(f), rbind(want, want))
  # Old Mac files with a \n in a field behind the first 4096 bytes, and quotes at the top that open no field
  x <- paste0(c(paste0(1:2000, ",text"), "3,\"x\ny\""), "\r", collapse = "")
  b <- c(rep("text", 2000), "x\ny")
  for (top in c("# 5\" pipe\r", "# 5 \"pipe\r")) {
    expect_identical(rf(paste0(top, "a,b\r", x), skip = 1)$b, b)
    expect_identical(rf(paste0(top, "a,b\r", x), comment = "#")$b, b)
  }
  expect_named(rf(paste0("5\" pipe,b\r", x)), c("5\" pipe", "b"))
  expect_named(rf(paste0("\"a\rz\",b\r", x)), c("a\rz", "b"))
  for (i in f) writeBin(csv(paste0("a,b\r", x)), i)
  expect_identical(read_fast(f)$b, c(b, b))
  unlink(f)
})

test_that("a \\n inside quotes near the top does not pass for the line end", {
  expect_identical(rf("name,note\r\"Ann\",\"line 1\nline 2\"\r\"Bob\",\"x\"\r"), data.frame(name = c("Ann", "Bob"), note = c("line 1\nline 2", "x")))
  expect_identical(rf("a\rb,c\n1,2\n"), data.frame(`a\rb` = 1L, c = 2L, check.names = FALSE))
  # One file has only a header, and its only \r is the last byte
  top <- paste0("a", strrep("c", 5000), ",\"b\nc\"\r")
  f <- tempfile(c("a", "b"))
  on.exit(unlink(f))
  writeBin(csv(top), f[1]); writeBin(csv(paste0(top, "1,2\r")), f[2])
  expect_identical(unname(read_fast(f)), unname(data.frame(1L, 2L)))
  expect_identical(unname(read_fast(rev(f))), unname(data.frame(1L, 2L)))
  # \r\r\n, which Windows makes of \r\n in text mode
  for (n in c(1, 5000)) expect_identical(rf(paste0("a,", strrep("c", n), "\r\r\n1,2\r\r\n3,4\r\r\n"))[[1]], c(1L, 3L))
})

test_that("a first row with long text in several lines is read", {
  long <- strrep("line of text\n", 20000)
  for (delim in list(NULL, ","))
    expect_identical(rf(paste0("1,\"", long, "\"\n2,\"b\"\n"), delim = delim), data.frame(V1 = 1:2, V2 = c(long, "b")))
})

test_that("a quote that stays open in the header is an error", {
  for (n in c(2, 30000)) expect_error(rf(c("id,\"name\n", paste0(1:n, ",abcd\n"))), "byte 4 is never closed")
})

test_that("types and selections that meet other arguments", {
  # Chosen and skipped at once
  for (x in c("a,b\n1,2\n", '{"a":1,"b":2}'))
    expect_identical(rf(x, col_select = c("b", "a"), col_types = c(b = "skip")), data.frame(a = 1L))
  # "guess" for all
  expect_identical(rf("a,b\n1,x\n", col_types = "guess"), data.frame(a = 1L, b = "x"))
  # Columns that only a later row has
  x <- paste0("id,a\n", strrep("1,2\n", 1000), "007,x,3\n")
  expect_identical(vapply(rf(x, fill = TRUE, col_types = "character"), class, ""), c(id = "character", a = "character", V3 = "character"))
  expect_identical(rf(x, fill = TRUE, col_select = c("V3", "id"))[1001, 1], 3L)
  expect_identical(rf(x, fill = TRUE, col_types = c("character", "skip", "double"))$V3[1001], 3)
  expect_named(rf(x, fill = TRUE, col_select = "a"), "a")
  expect_identical(rf("a\nb\n\nc\n", format = "lines", fill = TRUE), data.frame(line = c("a", "b", "", "c")))
  # integer64 for one column only
  for (x in c("a,b\n1,12345678901\n,5\n", '{"a":1,"b":12345678901}\n{"b":5}')) {
    d <- rf(x, col_types = c(a = "integer64"))
    expect_s3_class(d$a, "integer64")
    expect_identical(is.na(unclass(d$a) == 0), c(FALSE, FALSE))
    expect_identical(d$b, c(12345678901, 5))
  }
})

test_that("a given decimal comma still allows commas as delimiter", {
  # Other delimiters in the text of most rows
  for (s in c(";", "|", "\t"))
    expect_identical(rf(sprintf("id,tags,price\n1,a%1$sb,\"1,5\"\n2,c%1$sd,\"2,5\"\n3,e%1$sf,\"3,5\"\n", s), dec = ","),
                     data.frame(id = 1:3, tags = paste0(c("a", "c", "e"), s, c("b", "d", "f")), price = c(1.5, 2.5, 3.5)))
  expect_identical(rf("price;EUR,name\n\"1,5\",a\n\"2,5\",b\n", dec = ","), data.frame(`price;EUR` = c(1.5, 2.5), name = c("a", "b"), check.names = FALSE))
  # A number has one comma, and a date is no number
  expect_identical(rf("1,2,3\n4,5,6\n", dec = ","), data.frame(V1 = c(1L, 4L), V2 = c(2L, 5L), V3 = c(3L, 6L)))
  expect_identical(rf("1,2024-01-31,3\n2,2024-02-01,\"1,5\"\n", dec = ","), data.frame(V1 = 1:2, V2 = as.Date(c("2024-01-31", "2024-02-01")), V3 = c(3, 1.5)))
  # The first row could be a number, but not the third
  expect_identical(rf("1,1\n2,2\n3,\n4,4\n", dec = ","), data.frame(V1 = 1:4, V2 = c(1L, 2L, NA, 4L)))
  expect_identical(rf("1,5 2,5\n1,5 b,c\n", dec = ","), data.frame(V1 = c(1.5, 1.5), V2 = c("2,5", "b,c")))
  # One column, with what could be a delimiter in one value
  expect_identical(rf("x\na\nb;c\nd\n", dec = ","), data.frame(x = c("a", "b;c", "d")))
})

test_that("a given decimal mark is not taken for the delimiter", {
  everywhere({
    expect_identical(rf("x\n1,5\n2,5\n", dec = ","), data.frame(x = c(1.5, 2.5)))
    expect_identical(rf("1,5;2,5\n3,5;4,5\n", dec = ","), data.frame(V1 = c(1.5, 3.5), V2 = c(2.5, 4.5)))
    expect_identical(rf("a 1,5\nb -2,5\n", dec = ","), data.frame(V1 = c("a", "b"), V2 = c(1.5, -2.5)))
    expect_identical(rf("-1,5\n2,5\n", dec = ","), data.frame(V1 = c(-1.5, 2.5)))
    # but names that start with a digit are fine
    expect_identical(rf('x,2019,2020\na,"1,5",2\nb,"2,5",3\n', dec = ",", header = TRUE),
                     data.frame(x = c("a", "b"), `2019` = c(1.5, 2.5), `2020` = 2:3, check.names = FALSE))
    # and so is a header without a name for the row names, as write.table() writes it
    expect_identical(rf('"n","p"\n"1","Ann","1,5"\n"2","Bob","2,5"\n', dec = ","),
                     data.frame(V1 = 1:2, n = c("Ann", "Bob"), p = c(1.5, 2.5)))
    expect_identical(rf('x "m, n"\n1,5 2,5\n3,5 4,5\n', dec = ","), data.frame(x = c(1.5, 3.5), `m, n` = c(2.5, 4.5), check.names = FALSE))
  })
})

test_that("lost digits are told in all double columns", {
  for (x in list(c("12345678901234567890", "5"), c("9007199254740993", "0.5"), c("0.5", "\"-12345678901234567890\"")))
    everywhere(expect_warning(rf(paste(c("x", x, ""), collapse = "\n")), "lose digits"))
  expect_warning(rf('{"x":12345678901234567890}'), "lose digits")
  for (x in c("9007199254740992", "1e300", "12345678901234567890.5", "Inf"))
    everywhere(expect_silent(rf(paste0("x\n0.5\n", x, "\n"))))
  expect_silent(rf("x\n12345678901234567890\n", col_types = "double"))
})

test_that("bigint = \"character\" also works in a column with decimals, in any order", {
  x <- c("1.5", "9007199254740993", "1e22", "-2")   # without long double, as.numeric("1e300") is not exact
  for (v in list(x, rev(x))) {
    expect_identical(rf(paste(c("x", v, ""), collapse = "\n"), bigint = "character")$x, v)
    expect_identical(rf(paste(c("x", v[v != x[2]], ""), collapse = "\n"), bigint = "character")$x, as.numeric(v[v != x[2]]))
    expect_identical(rf(paste(c("x", v, ""), collapse = "\n"), bigint = "character", col_types = "double")$x, as.numeric(v))
  }
  n <- 400000   # where the sample does not see it
  y <- paste0("{\"x\":", replace(rep("0.5", n), 271000, x[2]), "}\n", collapse = "")
  expect_identical(rf(y, bigint = "character")$x[271000], x[2])
  y <- paste0("{\"x\":", replace(rep("0.5", n), 271000, "1.2.3"), "}\n", collapse = "")
  expect_error(rf(y, bigint = "character"), "record 271000")
})

test_that("a single column of datetimes or times stays one column", {
  everywhere({
    expect_identical(rf("created at\n2024-01-31 12:30:00\n2024-02-01 08:00:00\n"),
                     data.frame("created at" = as.POSIXct(c("2024-01-31 12:30:00", "2024-02-01 08:00:00"), "UTC"), check.names = FALSE))
    for (x in list(c("12:30:00", "08:15:59"), c("12:30", "08:15"), c("8:15", "12:30")))
      expect_identical(rf(paste0(x, "\n", collapse = "")), data.frame(V1 = x))
    expect_identical(rf("start time\n12:30\n08:15\n"), data.frame("start time" = c("12:30", "08:15"), check.names = FALSE))
    expect_length(rf("date time value\n2024-01-31 12:30:00 5\n2024-01-31 12:31:00 6\n"), 3L)
    expect_length(rf("root:x:0\nbin:x:1\n"), 3L)
    expect_length(rf("1:2\n3:4\n"), 2L)
    expect_length(rf("21:15\n18:75\n"), 2L)
    expect_named(rf("name,08:00,09:00\nAnn,busy,free\nBob,free,busy\n"), c("name", "08:00", "09:00"))
    expect_identical(rf(c(rep("12:30:00\n", 30), "NA\n"))$V1, c(rep("12:30:00", 30), NA))
  })
})

test_that("a number only counts as missing if it is written like the missing value", {
  everywhere({
    x <- rep(c("-999", "-999.0", "1.5", "-9", "0"), 9)
    expect_identical(rf(c("k,x\n", paste0("k,", x, "\n")), na = c("-999", "-9"))$x, ifelse(x %in% c("-999", "-9"), NA, as.numeric(x)))
  })
})

test_that("numbers in quotes and with blanks around them are read like plain ones", {
  set.seed(5)
  for (x in list(c(sample(-99999:99999, 90), NA), c(1700000000 + 0:89, NA), c(1.7e12 + 0:89, NA), c(round(rnorm(90) * 100, 3), NA), c(-0, 0.5, NA))) everywhere({
    s <- ifelse(is.na(x), "NA", sprintf("%.15g", x))
    if (is.integer(x)) s <- ifelse(is.na(x), "NA", as.character(x))
    want <- if (all(x == round(x), na.rm = TRUE) && max(abs(x), na.rm = TRUE) < 2^31 && !any(1 / x[!is.na(x)] == -Inf)) as.integer(x) else as.double(x)
    for (y in list(paste0("\"", s, "\""), ifelse(is.na(x), s, paste0("\"", s, "\"")), formatC(s, width = 15), formatC(s, width = -15), paste0(" \"", s, "\" "), formatC(s, width = 25),
                   ifelse(seq_along(s) %% 7 == 0, paste0("\"", s, "\""), s)))
      expect_identical(rf(c("k,x\r\n", paste0("k,", y, "\r\n")))$x, want)
  })
  everywhere({
    expect_identical(rf(c("k,x\n", rep(c("k,\" 5\"\n", "k,5\n"), 6)))$x, rep(c(" 5", "5"), 6))
    expect_identical(rf(c("k,x\n", rep(c("k,5 5\n", "k, 5\n"), 6)))$x, rep(c("5 5", "5"), 6))
  })
})

test_that("several missing value strings are recognised in every kind of column", {
  na <- c("NA", "-", ".", "N/A", "NULL", "missing", "not known")
  for (v in list(1:9, 1700000000 + 1:9, 1.7e12 + 1:9, 1:9 / 4, -(1:9) / 8)) everywhere({
    x <- rep(c(na, sprintf("%.15g", v)), 5)
    want <- suppressWarnings(as.numeric(x))
    expect_equal(as.numeric(rf(c("k,x\n", paste0("k,", x, "\n")), na = na)$x), want, tolerance = 0)
  })
  everywhere(expect_identical(rf(c("k,x\n", rep(c("k,1.5\n", "k,-\n"), 6)))$x, rep(c("1.5", "-"), 6)))
})

test_that("a late text column with mostly distinct values stays lazy", {
  n <- 60000L
  x <- charToRaw(paste(c("id,v", paste0(seq_len(n), ",", replace(seq_len(n), 41000, "x")), ""), collapse = "\n"))
  v <- read_fast(x)$v
  expect_true(.Call(readfast:::C_rf_is_lazy, v))
  expect_identical(v, replace(as.character(seq_len(n)), 41000, "x"))
  y <- charToRaw(paste0("{\"v\":", replace(seq_len(n), 41000, "\"x\""), "}\n", collapse = ""))
  expect_true(.Call(readfast:::C_rf_is_lazy, read_fast(y)$v))
  expect_true(.Call(readfast:::C_rf_is_lazy, read_fast(y, col_types = "character")$v))
  expect_identical(read_fast(y)$v, v)
})

test_that("values that already fit are kept when a column gets a wider type", {
  n <- 60000L
  day <- rep(c("2024-01-31", "NA", "1969-12-31"), length.out = n)
  num <- c(NA, seq_len(n - 1L) - 5L)
  one <- function(v, x) { v[41000] <- x; v }
  same <- function(v, type, ...) {   # as if the type had been known from the start
    x <- charToRaw(paste(c("id,v", paste0(seq_len(n), ",", v), ""), collapse = "\n"))
    want <- read_fast(x, threads = 1, col_types = c(v = type), ...)
    for (th in c(1, 3)) expect_identical(read_fast(x, threads = th, ...), want)
  }
  empty <- rep(c("", "NA", " "), length.out = n)
  for (x in list(c("7", "integer"), c("TRUE", "logical"), c("1.5", "double"), c("3000000000", "double"),
                 c("2024-01-31", "date"), c("2024-01-31 10:00:00", "datetime"), c("x", "character")))
    same(one(empty, x[1]), x[2])
  same(replace(one(empty, "x"), c(30000, 59000), c("\"NA\"", "\"\"")), "character")
  same(one(num, "0.5"), "double")
  same(one(num, "3000000000"), "double")
  same(one(num, "3000000000"), "integer64", bigint = "integer64")
  big <- sprintf("%.0f", num * 1e6)
  same(one(big, "0.5"), "double", bigint = "integer64")
  same(one(big, "0.5"), "double")
  same(one(day, "2024-01-31 10:00:00.5"), "datetime")
  same(one(num, "x"), "character")
  same(one(day, "x"), "character")
})

test_that("a \\r at the very end of a file whose data fills whole blocks is not part of the value", {
  x <- paste0("a,b\n", strrep("1,2\n", 15), "1,2\r")
  expect_equal(nchar(x) - 4, 64)
  expect_equal(read_fast(charToRaw(x))$b, rep(2L, 16))
})

test_that("the warning about lost digits survives a partial second pass", {
  # whole numbers above 2^53 in the first piece only, and a decimal in the last one only
  x <- paste0("a,b\n", strrep("9007199254740995,1\n", 20000), strrep("12345678901,1\n", 20000), "1.5,1\n")
  for (n in c(1, 4)) {
    expect_warning(r <- read_fast(charToRaw(x), threads = n), "lose digits")
    expect_type(r$a, "double")
    expect_equal(r$a[40001], 1.5)
  }
  x <- paste0("a,b\n", strrep("12345678901,1\n", 40000), "1.5,1\n")
  expect_silent(read_fast(charToRaw(x)))
})

test_that("how a text column is stored does not depend on the number of threads", {
  # numbers in most places, text here and there
  x <- paste0("id,v\n", paste0(ifelse(seq_len(60000) %% 7000 == 0, "x", ""), seq_len(60000), ",1", collapse = "\n"))
  lazy <- vapply(c(1, 2, 6, 6, 6), function(n) .Call(readfast:::C_rf_is_lazy, read_fast(charToRaw(x), threads = n)$id), NA)
  expect_identical(lazy, rep(lazy[1], 5))
})

test_that("a dictionary column with too many distinct strings goes on as text", {
  skip_on_cran()
  # the sample shows one new string in ten
  x <- paste0("code", seq_len(700000) %% 10)
  i <- seq(10, 700000, 10)
  x[i] <- paste0("a longer string with number ", i)
  x[c(5, 699995)] <- NA
  x[c(6, 699996)] <- ""
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeLines(c("n,x", paste0(seq_along(x), ",", ifelse(is.na(x), "NA", x))), f)
  for (lazy in c(TRUE, FALSE)) for (n in c(1, 4)) {
    r <- read_fast(f, lazy = lazy, threads = n, na = "NA")
    expect_identical(r$x, x)
    expect_identical(r$n, seq_along(x))
  }
})

test_that("rows taken from a lazy column stay right", {
  set.seed(1)
  x <- paste0("value ", sample(1e6, 30000), strrep("z", sample(0:40, 30000, TRUE)))
  x[sample(30000, 500)] <- NA
  x[sample(30000, 500)] <- ""
  txt <- charToRaw(paste0(c("x", ifelse(is.na(x), "NA", x)), "\n", collapse = ""))
  for (n in c(1, 4)) {
    d <- read_fast(txt, threads = n, na = "NA", format = "delim")
    expect_true(.Call(readfast:::C_rf_is_lazy, d$x))
    for (i in 1:12) {   # from some point on the strings are made instead
      k <- switch(i %% 4 + 1, sample(30000), sample(30000, 20000), sample(c(NA, 1:30010), 40000, TRUE), which(seq_along(x) %% 2 == 0) + 0.5)
      y <- d$x[k]
      if (i %% 3) expect_identical(y, x[k]) else expect_identical(y[20000:1], x[k][20000:1])
    }
    expect_identical(d$x, x)
  }
})

test_that("with fill, a delimiter need not be in every row to go before a blank", {
  x <- "first name|home town\nAnna Maria|New York\nit is so\n"   # two blanks in every row
  d <- read_fast(charToRaw(x), fill = TRUE)
  expect_identical(d, data.frame(`first name` = c("Anna Maria", "it is so"), `home town` = c("New York", NA), check.names = FALSE))
  x <- "\"a b\",x y,x y\nsay \"hi\" now\n"
  expect_named(read_fast(charToRaw(x), fill = TRUE), c("a b", "x y", "x y"))
  # also if more rows lack it than have any one number of them
  x <- "name,home town,x,y\nAnn Lee,Rome\nBo Li,Oslo,3\nCy Fox,Bern,3,4\nno data\nto follow\n"
  expect_identical(rf(x, fill = TRUE), data.frame(name = c("Ann Lee", "Bo Li", "Cy Fox", "no data", "to follow"), `home town` = c("Rome", "Oslo", "Bern", NA, NA),
                                                  x = c(NA, 3L, 3L, NA, NA), y = c(NA, NA, 4L, NA, NA), check.names = FALSE))
  expect_identical(rf("1,2024-01-01 10:00:00,5\n2,2024-01-01 11:00:00\n3,2024-01-02 10:00:00,1\n", fill = TRUE)$V3, c(5L, NA, 1L))
  # but not if only the header has it
  expect_named(rf("name age city,state\nAnn 5 NY\n", fill = TRUE), c("name", "age", "city,state"))
  # and decimal commas are no delimiter
  expect_identical(rf("12,5 3 7,25\n4 1,5 2\n3,5 2,5 1\n2 3 4,5\n", fill = TRUE),
                   data.frame(V1 = c(12.5, 4, 3.5, 2), V2 = c(3, 1.5, 2.5, 3), V3 = c(7.25, 2, 1, 4.5)))
})

test_that("text that turns out to differ is rewritten by more threads than read it", {
  ids <- do.call(paste0, expand.grid(c(letters, LETTERS), c(letters, LETTERS), c(letters, LETTERS)))
  x <- unlist(lapply(0:15, function(i) c(rep("aaa", 400), rep_len(ids[i * 7000 + 1:7000], 15984))))
  txt <- charToRaw(paste0(x, "\n", collapse = ""))
  old <- options(readfast.chunk = 65536L)
  on.exit(options(old))
  for (i in 1:10) expect_identical(read_fast(txt, format = "lines", threads = 6)[[1]][], x)
})

test_that("of several bad rows the first is reported", {
  x <- rep("1234567,1234567", 65536)
  x[c(8190, 8196)] <- "1234567"   # the end of one piece of the file and the start of the next
  txt <- charToRaw(paste0(x, "\n", collapse = ""))
  for (i in 1:50) expect_error(read_fast(txt, header = FALSE, threads = 4), "Row 8190 ")
})

test_that("a column of fields with only spaces is text if blanks are not missing", {
  everywhere(expect_identical(rf("a,b\n1, \n2, \n", na = "NA")$b, c("", "")))
})

test_that("if blanks are not missing, the type does not depend on where the first value is", {
  n <- 3000
  read <- function(x) rf(c("a,b\n", paste0(x, ",1\n")), na = "NA")$a
  everywhere({
    expect_identical(read(c(rep("", n), "5", rep("", n))), c(rep(NA, n), 5L, rep(NA, n)))
    expect_identical(read(c(rep("", n), "2024-01-31", rep("", n)))[n + 1:2], as.Date(c("2024-01-31", NA)))
    expect_identical(read(c(rep("", n), "x", rep("", n))), c(rep("", n), "x", rep("", n)))
    expect_identical(read(rep("", n)), rep("", n))
  })
})

test_that("a column that is empty but for one remark is read by several threads", {
  x <- replace(character(150000), 70001, "a remark")   # ThreadSanitizer saw a race here
  txt <- charToRaw(paste0("id,note,x\n", paste0(seq_along(x), ",", x, ",7\n", collapse = "")))
  for (i in 1:5) expect_identical(read_fast(txt, threads = 4)$note, replace(x, x == "", NA))
})
