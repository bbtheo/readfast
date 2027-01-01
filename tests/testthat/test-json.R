test_that("the JSON layouts give the same data", {
  want <- data.frame(a = c(1, 2.5, NA), b = c("x", NA, "\u00e9\n\"q\""), c = c(NA, TRUE, FALSE))
  nd <- "{\"a\":1,\"b\":\"x\"}\n{\"a\":2.5,\"b\":null,\"c\":true}\n\n{\"c\":false,\"b\":\"\\u00e9\\n\\\"q\\\"\"}\n"
  arr <- " [ {\"a\":1,\"b\":\"x\"},\n{\"a\":2.5,\"b\":null,\"c\":true} , {\"c\":false,\"b\":\"\\u00e9\\n\\\"q\\\"\"}]\n"
  pretty <- "{\n  \"a\": 1,\n  \"b\": \"x\"\n}\n{\n  \"a\": 2.5,\n  \"b\": null,\n \"c\" : true}\n{\"c\":false,\"b\":\"\\u00e9\\n\\\"q\\\"\"}"
  everywhere({
    expect_identical(rf(nd), want)
    expect_identical(rf(arr), want)
    expect_identical(rf(pretty), want)
    expect_identical(read_fast_json(csv(arr)), want)
  })
  expect_identical(attr(read_fast_schema(csv(nd)), "format"), "ndjson")
  expect_identical(attr(read_fast_schema(csv(arr)), "format"), "json")
})

test_that("nested values, brackets in strings and escapes", {
  everywhere({
    d <- rf("[{\"id\":1,\"n\":{\"k\":[1,{\"z\":\"}]\"}]},\"s\":\"a{b[\\\\\"},{\"id\":2,\"n\":[],\"s\":\"\\ud83d\\ude00 \\/ \\t\"},{\"id\":3}]")
    expect_identical(d$id, 1:3)
    expect_identical(d$n, c("{\"k\":[1,{\"z\":\"}]\"}]}", "[]", NA))
    expect_identical(d$s, c("a{b[\\", "\U1f600 / \t", NA))
  })
})

test_that("keys and types that appear late are found", {
  n <- 60000
  x <- sprintf("{\"i\":%d,\"s\":\"v%d\"}", seq_len(n), seq_len(n) %% 7)
  x[n - 100] <- "{\"i\":0.5,\"s\":12,\"late\":[1]}"
  x[n - 50] <- "{\"late\":\"t\",\"other\":true}"
  for (th in c(1, 3)) for (txt in list(paste0(x, "\n"), c("[", paste(x, collapse = ","), "]"))) {
    d <- rf(txt, threads = th)
    expect_identical(names(d), c("i", "s", "late", "other"))
    expect_identical(dim(d), c(as.integer(n), 4L))
    expect_identical(d$i[c(1, n - 100, n - 50, n)], c(1, 0.5, NA, n))
    expect_identical(d$s[c(1, n - 100, n - 50)], c("v1", "12", NA))
    expect_identical(which(!is.na(d$late)), as.integer(c(n - 100, n - 50)))
    expect_identical(d$late[c(n - 100, n - 50)], c("[1]", "t"))
    expect_identical(which(d$other), as.integer(n - 50))
  }
})

test_that("JSON dates, big numbers, types and selection", {
  txt <- "{\"d\":\"2024-01-31\",\"t\":\"2024-01-31T10:00:00Z\",\"n\":9007199254740993,\"z\":\"0012\"}\n"
  expect_warning(d <- rf(txt), "2\\^53")
  expect_identical(d$d, as.Date("2024-01-31"))
  expect_equal(as.numeric(d$t), 1706695200)
  expect_identical(d$z, "0012")
  expect_identical(rf(txt, bigint = "character")$n, "9007199254740993")
  expect_identical(rf(txt, col_select = c("z", "d")), data.frame(z = "0012", d = as.Date("2024-01-31")))
  expect_identical(rf(txt, col_types = c(z = "integer", n = "character"))$z, 12L)
})

test_that("broken JSON is an error, not a guess", {
  expect_error(rf("[{\"a\":1},{\"a\":2"), "incomplete")
  expect_error(rf("{\"a\":1}\n{\"a\":}\n"), "Invalid JSON in record 2")
  expect_error(rf("{\"a\":1}\n{\"a\" 1}\n"), "Invalid JSON in record 2")
  everywhere(expect_error(rf("{\"a\":1}\n{\"a\":2,\"b\":{\"c\":3}\n"), "Invalid JSON|incomplete"))
  expect_error(rf("[1,2,3]", format = "json"), "objects")
  expect_error(rf("a,b\n1,2\n", format = "json"), "does not look like JSON")
  expect_identical(dim(rf("[]")), c(0L, 0L))
})

test_that("cut off and misplaced records are errors, not lost rows", {
  expect_error(rf('[{"a":1},{"a":2}'), "incomplete")
  expect_error(rf('[{"a":1},{"a":2},'), "incomplete")
  expect_error(rf('{"a":1}\n{"a":2} {"a":3}\n'), "record 2")
  expect_error(rf('{"a":1}\n{"a":2}\n]\n'), "record 3")
  everywhere(expect_identical(rf('{"a":1}\n{"a":2},\n\n {"a":3} \r\n'), data.frame(a = 1:3)))
  everywhere(expect_identical(rf('{"a":1} {"a":2}\n{"a":3}'), data.frame(a = 1:3)))
})

test_that("late keys keep to the types that were asked for, however they are spelled", {
  n <- 60000
  x <- sprintf("{\"i\":%d,\"s\":\"v%d\"}", seq_len(n), seq_len(n) %% 7)
  x[n - 100] <- "{\"\\u0069\":0.5,\"\\u0073\":\"q\",\"late\":1}"
  for (th in c(1, 3)) {
    d <- rf(paste0(x, "\n"), threads = th)
    expect_identical(d$i, replace(as.numeric(seq_len(n)), n - 100, 0.5))
    expect_identical(d$s[n - (101:99)], c("v0", "q", "v2"))
    expect_identical(vapply(rf(paste0(x, "\n"), threads = th, col_types = "character"), class, ""),
                     c(i = "character", s = "character", late = "character"))
  }
  expect_identical(rf("{\"a\":1}\n", col_types = "guess")$a, 1L)
  expect_identical(rf("{\"\\u0061\":1}\n{\"a\":2}\n"), data.frame(a = 1:2))
})

test_that("lines of blanks are not records", {
  x <- sprintf("{\"a\":%d}", 1:30)
  x[c(10, 11, 30)] <- c("  ", "\t\r", " ")
  everywhere({
    expect_identical(rf(paste0(x, "\n")), data.frame(a = c(1:9, 12:29)))
    expect_identical(rf(paste(c(" {\"a\":1}", " {\"a\":2}"), collapse = "\n"), format = "ndjson"), data.frame(a = 1:2))
  })
})

test_that("NUL bytes in JSON are an error when reading", {
  x <- csv(sprintf("{\"a\":\"text %d\"}\n", 1:20000))
  x[which(x == charToRaw("x"))[9000]] <- as.raw(0)
  expect_error(read_fast(x), "NUL byte")
})

test_that("n_max gives the first records", {
  x <- sprintf("{\"i\":%d,\"s\":\"v%d\"}", 1:5000, 1:5000 %% 7)
  want <- data.frame(i = 1:5000, s = paste0("v", 1:5000 %% 7))
  arr <- paste0("[", paste(x, collapse = ",\n"), "]")
  everywhere(for (n in c(0L, 1L, 40L, 4999L, 6000L)) for (txt in list(paste0(x, "\n"), arr)) {
    d <- rf(txt, n_max = n)
    if (n) expect_identical(d, want[seq_len(min(n, 5000L)), ]) else expect_identical(nrow(d), 0L)
  })
})

test_that("lines of blanks are found beyond the first 512 bytes", {
  x <- paste0(strrep('{"a": 1, "b": "xyz"}\n', 200), "   \n", strrep('{"a": 2, "b": "xyz"}\n', 200))
  expect_equal(read_fast(charToRaw(x))$a, rep(1:2, each = 200))
})

test_that("values nested more than 1024 levels deep do not hide the records after them", {
  deep <- function(n) paste0(strrep("[", n), strrep("]", n))
  for (n in c(1000, 1024, 1500, 5000)) for (chunk in c(1024L, 4096L)) {
    old <- options(readfast.chunk = chunk)
    x <- paste0('{"a":', 1:5, ',"b":', c(deep(n), 1, deep(n), deep(n), 2), "}")
    for (text in c(paste0("[", paste(x, collapse = ","), "]"), paste(x, collapse = " ")))
      expect_identical(read_fast(charToRaw(text), format = "json")$a, 1:5)
    options(old)
  }
})

test_that("only white space may follow a number, also outside the sample", {
  x <- sprintf('{"i":%d,"p":"padding"}', 1:60000)
  read <- function(bad) { x[30000] <- sprintf('{"i":5%s,"p":"padding"}', bad); read_fast(charToRaw(paste0(x, "\n", collapse = "")))$i[30000] }
  for (ok in c("", " ", "\t", "\r")) expect_identical(read(ok), 5L)
  for (bad in c("\001", "\v", " \f")) expect_error(read(bad), "record 30000")
})

test_that("one type for all columns also holds for a key that only col_select names", {
  expect_identical(rf("{\"a\":1}\n", col_types = "character", col_select = c("a", "b")), data.frame(a = "1", b = NA_character_))
  x <- sprintf("{\"id\":%d}", 1:3000)
  x[1501] <- "{\"id\":1501,\"code\":12345678901234567890}"
  everywhere({
    d <- rf(paste0(x, "\n"), col_types = "character", col_select = c("code", "id"))
    expect_identical(d$code, replace(rep(NA_character_, 3000), 1501, "12345678901234567890"))
    expect_identical(d$id, as.character(1:3000))
  })
})

test_that("selected keys are found behind the sample if they are written with escapes", {
  x <- sprintf("{\"id\":%d}", 1:3000)
  x[1501] <- "{\"\\u0069d\":-1,\"caf\\u00e9\":\"yes\",\"\\u006fther\":1}"
  everywhere({
    expect_warning(d <- rf(paste0(x, "\n"), col_select = c("caf\u00e9", "id")), NA)   # none about the other key
    expect_identical(names(d), c("caf\u00e9", "id"))
    expect_identical(d[[1]], replace(rep(NA_character_, 3000), 1501, "yes"))
    expect_identical(d$id, replace(1:3000, 1501, -1L))
  })
})

test_that("a key can be written with escapes in the sample and plainly behind it", {
  x <- sprintf("{\"caf\\u00e9\":%d,\"a\\\\b\":%d}", 1:3000, 1:3000)
  x[1501] <- "{\"caf\u00e9\":-5,\"\\u0061\\\\b\":-6}"
  everywhere(for (select in list(NULL, c("caf\u00e9", "a\\b"))) {
    d <- rf(paste0(x, "\n"), col_select = select)
    expect_identical(d, setNames(data.frame(replace(1:3000, 1501, -5L), replace(1:3000, 1501, -6L)), c("caf\u00e9", "a\\b")))
  })
})

test_that("a selected name with a backslash or a quote is found behind the sample", {
  x <- sprintf("{\"id\":%d}", 1:3000)
  x[1501] <- "{\"a\\\\b\":-5,\"c\\\"d\":-6}"
  everywhere({
    d <- rf(paste0(x, "\n"), col_select = c("a\\b", "c\"d"))
    expect_identical(names(d), c("a\\b", "c\"d"))
    expect_identical(c(d[[1]][1501], d[[2]][1501]), c(-5L, -6L))
    d <- rf(paste0(x, "\n"), col_types = c("a\\b" = "character"))
    expect_identical(d[["a\\b"]][1501], "-5")
    expect_length(d, 3L)
  })
})

test_that("a column that is read twice is warned about once, and only if that is still true", {
  warned <- function(...) { w <- character(); withCallingHandlers(rf(...), warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") }); w }
  old <- options(readfast.chunk = 1024L)   # so that row 1501 is not in the sample
  on.exit(options(old))
  x <- sprintf("{\"a\":%d}\n", 1:3000)
  x[1501] <- "{\"\\u0061\":\"worse\"}\n"
  x[5] <- "{\"a\":\"bad\"}\n"
  w <- warned(x, col_types = c(a = "integer"))
  expect_length(w, 1L)
  expect_match(w, "2 values could not be read as integer and became NA (first in row 5)", fixed = TRUE)
  x[5] <- "{\"a\":9007199254740993}\n"
  expect_length(warned(x), 0L)
})
