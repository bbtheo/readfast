# Writes each argument to a file and returns the paths.
put <- function(..., dir = tempfile("many")) {
  dir.create(dir)
  text <- list(...)
  path <- file.path(dir, sprintf("f%d.csv", seq_along(text)))
  for (i in seq_along(text)) writeBin(if (is.raw(text[[i]])) text[[i]] else charToRaw(text[[i]]), path[i])
  path
}

test_that("several files become one data frame", {
  f <- put("a,b\n1,x\n2,y\n", "a,b\n3,z", "a,b\r\n4,\"p\nq\"\r\n", "a,b\n")
  want <- data.frame(a = 1:4, b = c("x", "y", "z", "p\nq"))
  everywhere(expect_identical(read_fast(f), want))
  everywhere(expect_identical(read_fast(f, lazy = FALSE), want))
  expect_identical(read_fast(f[c(3, 1)])$a, c(4L, 1L, 2L))
  expect_identical(read_fast(f[c(1, 1)])$a, c(1L, 2L, 1L, 2L))
  expect_identical(attr(read_fast_schema(f), "rows"), 4)
  expect_identical(read_fast(f, header = FALSE)$V1, c("a", "1", "2", "a", "3", "a", "4", "a"))
})

test_that("empty files and files with only a header add no rows", {
  f <- put("", "\n\n", "\xef\xbb\xbfa,b\n", "a,b\n1,2\n", "", "\xef\xbb\xbfa,b\n3,4\n", "\n\na,b\n5,6\n")
  everywhere(expect_identical(read_fast(f), data.frame(a = c(1L, 3L, 5L), b = c(2L, 4L, 6L))))
  expect_identical(dim(read_fast(f[1:2])), c(0L, 0L))
  expect_identical(dim(read_fast(f[1:3])), c(0L, 2L))
})

test_that("columns are matched by name", {
  f <- put("a,b,c\n1,x,1.5\n", "c,a,b\n2.5,2,y\n", "b,c,a\r\nz,3.5,3\r\n")
  want <- data.frame(a = 1:3, b = c("x", "y", "z"), c = c(1.5, 2.5, 3.5))
  everywhere(expect_identical(read_fast(f), want))
  everywhere(expect_identical(read_fast(f, col_select = c("c", "a")), want[c("c", "a")]))
  expect_identical(read_fast(f, col_types = c(a = "character"))$a, c("1", "2", "3"))
  g <- put("a,b\n1,2\n", "a\n1\n", "a,b,x\n1,2,3\n", "b,b\n1,2\n", "7,8\n9,10\n")
  expect_error(read_fast(g[1:2]), "f2.csv: There is no column \"b\", but .*f1.csv has it")
  expect_error(read_fast(g[c(1, 3)]), "f3.csv: There is a column \"x\" that .*f1.csv does not have")
  expect_error(read_fast(g[c(1, 4)]), "f4.csv: There is no column \"a\"")
  expect_error(read_fast(g[c(1, 5)]), "f5.csv: There is no column \"a\"")
  h <- put("a,a,b\n1,2,3\n", "a,a,b\n4,5,6\n", "a,b,a\n7,8,9\n")
  expect_identical(read_fast(h[1:2])[[2]], c(2L, 5L))
  expect_error(read_fast(h), "f3.csv: The columns are in a different order")
})

test_that("a later file can widen a type", {
  f <- put("a,b,c\n1,2,2024-01-31\n", "a,b,c\n2.5,,2024-02-01\n", "b,a,c\nx,3,\n")
  want <- data.frame(a = c(1, 2.5, 3), b = c("2", NA, "x"), c = as.Date(c("2024-01-31", "2024-02-01", NA)))
  everywhere(expect_identical(read_fast(f), want))
  many <- do.call(put, as.list(c(rep("a,b\n1,2\n", 199), "b,a\nlast,0.5\n")))
  d <- read_fast(many)
  expect_identical(d$a, c(rep(1, 199), 0.5))
  expect_identical(d$b, c(rep("2", 199), "last"))
})

test_that("quotes, limits, comments and short rows are handled per file", {
  odd <- "a,b\n5\" pipe,1\n\"he said \"hi\" to me\",2\n"
  f <- put("a,b\nx,0\n", odd, "a,b\n\"y\ny\",3\n", odd)
  a <- c("x", "5\" pipe", "he said \"hi\" to me", "y\ny", "5\" pipe", "he said \"hi\" to me")
  everywhere(for (n in c(1:6, Inf)) expect_identical(read_fast(f, n_max = n)$b, head(c(0L, 1:3, 1:2), n)))
  everywhere(expect_identical(read_fast(f)$a, a))
  expect_error(read_fast(put("a,b\n1,2\n", "a,b\n1,\"2\n")), "f2.csv: The quoted field")
  g <- put("# one\nskip,me\na,b\n1,2\n", "# two\n# three\na,b\n3,4\n")
  everywhere(expect_identical(read_fast(g[c(2, 2)], comment = "#")$a, c(3L, 3L)))
  everywhere(expect_identical(read_fast(g, skip = 2)$b, c(2L, 4L)))
  h <- put("a,b,c\n1,2,3\n4,5,6\n", "a,b,c\n7,8,9\n10,11\n")
  expect_error(read_fast(h), "f2.csv: Row 2 has 2 fields, but 3 were expected")
  everywhere(expect_identical(read_fast(h, fill = TRUE)$c, c(3L, 6L, 9L, NA)))
  expect_error(read_fast(put("a,b\n1,2\n", as.raw(c(0x61, 0x2c, 0x62, 0x0a, 0x31, 0x00, 0x0a)))), "f2.csv: .*NUL")
  expect_warning(d <- read_fast(put("a\n1\n2\n", "a\n3\nx\n"), col_types = c(a = "integer")), "first in row 4")
  expect_identical(d$a, c(1:3, NA))
})

test_that("JSON files may differ in form and keys", {
  f <- put("{\"a\":1,\"b\":\"x\"}\n{\"a\":2}\n", "[{\"b\":\"y\\\"\",\"a\":3.5},\n {\"c\":true}]", "[]", "", "{\n \"c\": false\n}\n")
  want <- data.frame(a = c(1, 2, 3.5, NA, NA), b = c("x", NA, "y\"", NA, NA), c = c(NA, NA, NA, TRUE, FALSE))
  everywhere(expect_identical(read_fast(f), want))
  everywhere(expect_identical(read_fast(f[c(3, 4, 5, 1)])$c, c(FALSE, NA, NA)))
  everywhere(expect_identical(nrow(read_fast(f, n_max = 3)), 3L))
  expect_error(read_fast(c(f, put("a,b\n1,2\n"))), "f1.csv: This does not look like JSON")
  expect_error(read_fast(c(f[1], put("{\"a\":1}\n{\"a\":tru}\n"))), "f1.csv: Invalid JSON in record 2")
  expect_error(read_fast(c(f[2], put("[{\"a\":1}"))), "f1.csv: The JSON is incomplete")
})

test_that("lines, compressed files, URLs and missing files", {
  f <- put("a,b\n1,x\n", "a,b\n2,y\n")
  expect_identical(read_fast_lines(f), c("a,b", "1,x", "a,b", "2,y"))
  gz <- paste0(f[2], ".gz")
  con <- gzfile(gz, "w"); writeLines(c("b,a", "z,3"), con); close(con)
  all <- c(f[1], gz, paste0("file://", normalizePath(f[2])))
  expect_identical(read_fast(all), data.frame(a = c(1L, 3L, 2L), b = c("x", "z", "y")))
  expect_length(list.files(tempdir(), "^readfast-"), 0L)
  expect_error(read_fast(c(f, "nope.csv")), "File does not exist: nope.csv")
  expect_error(read_fast(c(gz, dirname(f[1]))), "does not exist")
  expect_length(list.files(tempdir(), "^readfast-"), 0L)
  expect_error(read_fast(c(f, NA)), "missing")
  expect_error(read_fast(character()), "file")
})

test_that("large and small files mix, and no file stays open", {
  n <- 30000
  id <- sprintf("id-%06d", seq_len(n + 200))
  text <- function(i) paste0("n,id\n", paste0(i, ",", id[i], "\n", collapse = ""))
  small <- lapply(split(n + 1:200, rep(1:100, each = 2)), text)
  f <- do.call(put, unname(c(small[1:50], text(1:n), small[51:100])))
  i <- as.integer(c(n + 1:100, 1:n, n + 101:200))
  open <- function() length(list.files("/proc/self/fd"))
  before <- open()
  for (th in c(1, 4)) for (lazy in c(TRUE, FALSE)) {
    d <- read_fast(f, threads = th, lazy = lazy)
    expect_identical(d$n, i)
    expect_identical(d$id, id[i])
  }
  expect_error(read_fast(c(f, put("n,id\n1\n"))), "Row 1 has 1 field,")
  expect_identical(open(), before)
})

test_that("file_col tells where each row came from", {
  f <- put("a,b\n1,x\n2,y\n", "", "a,b\n", "b,a\nz,3\n", "a,b\n4,w\n5,v\n")
  d <- read_fast(f)
  expect_named(d, c("a", "b"))
  from <- f[c(1, 1, 4, 5, 5)]
  everywhere(expect_identical(read_fast(f, file_col = "src"), cbind(src = from, d)))
  expect_identical(read_fast(f, file_col = "src", n_max = 3)$src, from[1:3])
  expect_identical(read_fast(f, file_col = "src", col_select = "b"), data.frame(src = from, b = d$b))
  expect_identical(read_fast(f[c(5, 1, 5)], file_col = "src")$src, f[c(5, 5, 1, 1, 5, 5)])
  expect_identical(read_fast(f[4], file_col = "src"), data.frame(src = f[4], b = "z", a = 3L))
  expect_identical(read_fast(f[2], file_col = "src"), data.frame(src = character()))
  expect_identical(read_fast(f[1:2], format = "lines", file_col = "src")$src, f[c(1, 1, 1)])
  url <- paste0("file://", normalizePath(f[1]))
  expect_identical(read_fast_csv(c(url, f[4]), file_col = "src")$src, c(url, url, f[4]))
  js <- put("{\"a\":1}\n{\"a\":2}\n", "[{\"a\":3},{\"a\":4},\n{\"a\":5}]")
  everywhere(expect_identical(read_fast(js, file_col = "src")$src, js[c(1, 1, 2, 2, 2)]))
  expect_error(read_fast(f, file_col = "a"), "already has a column")
  expect_error(read_fast(f, file_col = TRUE), "column name")
  expect_error(read_fast(csv("a\n1\n"), file_col = "src"), "paths or URLs")
  expect_error(read_fast_lines(f, file_col = "src"), "vector")
  expect_identical(read_fast_lines(f[2]), character())
})

test_that("Ctrl-C and time limits get through", {
  skip_on_os("windows")
  skip_on_cran()
  heard <- tryCatch({ tools::pskill(Sys.getpid(), tools::SIGINT); Sys.sleep(1); FALSE }, interrupt = function(e) TRUE)
  skip_if_not(heard, "SIGINT is ignored, as in background jobs of a script")
  f <- tempfile()
  on.exit({ unlink(f); setTimeLimit() })
  writeBin(charToRaw(strrep("1,2.5,abc,2024-01-31\n", 5e5)), f)
  files <- rep(f, 100)
  for (wait in c(0.1, 0.5)) {
    got <- tryCatch({
      system(sprintf("(sleep %g; kill -INT %d) &", wait, Sys.getpid()))
      for (i in 1:20) try(read_fast(files, threads = 1, col_select = "V1"), silent = TRUE)
      "nothing"
    }, interrupt = function(e) "interrupt")
    expect_identical(got, "interrupt")
  }
  setTimeLimit(elapsed = 0.2)
  expect_error(for (i in 1:20) read_fast(files, threads = 1, col_select = "V1"), "time limit")
})
