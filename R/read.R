#' Read a text file into a data frame
#'
#' `read_fast()` reads delimited text (CSV, TSV and similar), JSON, newline
#' delimited JSON and plain lines. It works out the format, delimiter, header and
#' column types by itself. The other functions fix the format and are otherwise
#' the same.
#'
#' @section Types:
#' Columns become logical, integer, double, `Date` (`2024-01-31`), `POSIXct` in
#' UTC (`2024-01-31 12:30:00`, also with `T`, fractions, `Z` or an offset) or
#' character. Types are guessed from a sample spread over the whole file, and every
#' value is checked while reading. If a later value does not fit, only that column
#' is read again with a wider type, so a guess never costs you data. With `n_max`,
#' rows far behind the last one you asked for are not looked at, so a column can get a
#' narrower type than in the whole file.
#'
#' Numbers with leading zeros, such as `00712`, are kept as text because they are
#' nearly always identifiers.
#'
#' @section Missing values:
#' An empty field is missing, and so is anything in `na`. In text columns a quoted
#' field is always kept as it is, so `""` is an empty string and `"NA"` is the text
#' NA.
#'
#' @section Lazy strings:
#' R stores every distinct string as a separate object, and creating those objects
#' can only be done by one thread. For columns where most values differ this takes
#' far longer than reading the file. With `lazy = TRUE` such columns keep the text
#' in compact form and create the R strings when something first uses them. They
#' behave like any other character vector, and taking 10,000 rows or more from one gives
#' another of the same kind, unless you do so many times. With `lazy = FALSE` all strings
#' are created up front.
#'
#' @section JSON:
#' Every object becomes a row and every key a column. Accepted are one object per
#' line, an array of objects, and objects written one after another. Keys that a
#' record lacks are missing. Nested arrays and objects are kept as JSON text. The
#' arguments `na`, `delim`, `quote`, `dec`, `header`, `fill` and `trim` have no effect
#' on JSON, while `skip` and `comment` drop lines at the top as in any other file.
#'
#' @section Several files:
#' `file` can be a vector of paths and URLs. Their rows come one after another in a
#' single data frame, in the order given. The files are read at the same time: a
#' thread takes a small file whole, while large files are divided among threads.
#'
#' The first file that is not empty decides about delimiter, header and column
#' names. The others must have the same columns, though a header may list them in a
#' different order. JSON records may differ in their keys. `skip` and `comment`
#' apply to every file, and `n_max` to the total.
#'
#' @param file Paths or URLs (`http`, `https`, `ftp` or `file`) of one or more
#'   files, a raw vector with the contents, or a connection. Files compressed with gzip, bzip2,
#'   xz or zstd (where R supports it), and zip files holding a single file, are
#'   decompressed to a temporary file first. R stops at damage inside a bzip2 file without
#'   telling, so the rows behind it can be missing. With `n_max`, `read_fast()` decompresses
#'   only as much as it needs of a single file of delimited text or lines, unless it is a zip
#'   file or `fill` is `TRUE`.
#' @param format One of `"auto"`, `"delim"`, `"json"`, `"ndjson"` or `"lines"`.
#' @param delim Field delimiter, a single character. `NULL` detects it.
#' @param header Whether the first row has column names. `NA` detects it.
#' @param col_types Column types that should not be guessed: a character vector
#'   with `"logical"`, `"integer"`, `"double"`, `"integer64"`, `"character"`,
#'   `"date"`, `"datetime"`, `"skip"` or `"guess"`. Name the entries to set only
#'   some columns, as in `c(zip = "character")`. A single unnamed value applies to
#'   all columns. Values that do not fit a given type become `NA` with a warning.
#' @param col_select Names of the columns to read, in the order wanted. Other
#'   columns are not parsed, which saves time and memory.
#' @param na Strings that mean missing. Include `""` to treat empty fields as
#'   missing, which is the default.
#' @param quote Quote character, or `""` for none.
#' @param dec Decimal mark. `NULL` detects a decimal comma when the delimiter is
#'   not a comma.
#' @param skip Number of lines to skip at the top.
#' @param comment Lines at the top that start with this string are skipped.
#' @param n_max Maximum number of rows.
#' @param fill If `TRUE`, rows with too few fields are padded with missing
#'   values, and the widest row decides how many columns there are. If `FALSE`, rows
#'   of different lengths are an error.
#' @param trim Remove spaces around unquoted fields?
#' @param lazy Delay creating R strings for columns with mostly distinct values?
#' @param bigint What to do with whole numbers that do not fit an R integer:
#'   `"double"` (exact up to 2^53, with a warning beyond), `"integer64"` (needs the
#'   bit64 package to be useful) or `"character"` (columns with numbers above 2^53
#'   become text).
#' @param encoding `"UTF-8"` or `"latin1"`.
#' @param threads Number of threads. The default is the option `readfast.threads`,
#'   or else the number of processors available.
#' @param tibble Add the tibble class? Default is the option `readfast.tibble`.
#' @param file_col Name for an extra first column with the path or URL that each row
#'   came from, as given in `file`. The default `NULL` adds no such column.
#' @param ... Passed on to `read_fast()`.
#'
#' @return A data frame.
#' @export
#' @examples
#' f <- tempfile(fileext = ".csv")
#' write.csv(mtcars, f)
#' head(read_fast(f))
#' read_fast(f, col_select = c("mpg", "cyl"), n_max = 3)
#'
#' read_fast(charToRaw('{"a": 1, "b": "x"}\n{"a": 2.5}'))
#'
#' g <- tempfile(fileext = ".csv")
#' write.csv(mtcars[1:2, ], g)
#' read_fast(c(f, g), file_col = "source", n_max = 34)[31:34, 1:4]
read_fast <- function(file, format = c("auto", "delim", "json", "ndjson", "lines"),
                      delim = NULL, header = NA, col_types = NULL, col_select = NULL,
                      na = c("", "NA"), quote = "\"", dec = NULL, skip = 0, comment = "",
                      n_max = Inf, fill = FALSE, trim = TRUE, lazy = TRUE,
                      bigint = c("double", "integer64", "character"),
                      encoding = c("UTF-8", "latin1"),
                      threads = getOption("readfast.threads"),
                      tibble = getOption("readfast.tibble", FALSE), file_col = NULL) {
  # match.arg() is slow enough to matter for tiny files.
  format <- if (missing(format)) "auto" else match.arg(format)
  bigint <- if (missing(bigint)) "double" else match.arg(bigint)
  encoding <- if (missing(encoding)) "UTF-8" else match.arg(encoding)
  opts <- make_opts(format, delim, header, col_types, col_select, na, quote, dec,
                    skip, comment, n_max, fill, trim, lazy, bigint, encoding, threads)
  if (!is.null(file_col)) {
    if (!is.character(file_col) || length(file_col) != 1L || is.na(file_col) || !nzchar(file_col))
      stop("`file_col` must be a column name, or NULL.", call. = FALSE)
    if (!is.character(file)) stop("`file_col` needs `file` to be paths or URLs.", call. = FALSE)
  }
  # Most files can be read as they are. Finding that out is part of reading them, so just try.
  res <- FALSE
  if (is.character(file) && length(file) && !anyNA(file)) {
    path <- enc2native(path.expand(file))
    names(path) <- file
    res <- .Call(C_rf_read, path, opts, FALSE, TRUE)
  }
  if (isFALSE(res)) {   # compressed, empty, a pipe, a URL, a connection, not there, or not valid
    src <- as_sources(file, opts$threads, if (fill) Inf else n_max)   # fill looks at every row
    if (length(src$temp)) on.exit(suspendInterrupts(unlink(src$temp, recursive = TRUE)), add = TRUE)
    res <- if (!is.null(src$more)) read_top(src, opts)
    if (is.null(res)) res <- .Call(C_rf_read, src$data, opts, FALSE, FALSE)
  }
  if (is.null(res)) go_on_interrupt()
  for (w in res[[3L]]) warning(w, call. = FALSE)
  out <- res[[1L]]
  if (!is.null(col_select)) {
    at <- match(col_select, names(out))
    out <- out[at[!is.na(at)]]   # columns of type "skip" are not there
  }
  if (!is.null(file_col)) {
    if (file_col %in% names(out))
      stop("The data already has a column called \"", file_col, "\". Choose another name for `file_col`.", call. = FALSE)
    from <- list(rep.int(file, res[[4L]]))
    names(from) <- file_col
    out <- c(from, out)
  }
  attr(out, "row.names") <- .set_row_names(res[[2L]])
  class(out) <- c(if (isTRUE(tibble)) c("tbl_df", "tbl"), "data.frame")
  out
}

#' @rdname read_fast
#' @export
read_fast_csv <- function(file, ...) read_fast(file, format = "delim", delim = ",", ...)

#' @rdname read_fast
#' @export
read_fast_tsv <- function(file, ...) read_fast(file, format = "delim", delim = "\t", ...)

#' @rdname read_fast
#' @export
read_fast_json <- function(file, ...) read_fast(file, format = "json", ...)

#' @rdname read_fast
#' @export
read_fast_lines <- function(file, ...) {
  if ("file_col" %in% names(list(...)))
    stop("read_fast_lines() returns a vector. For a file column use read_fast(format = \"lines\").", call. = FALSE)
  x <- read_fast(file, format = "lines", ...)
  if (length(x)) x[[1L]] else character()   # an empty file has no columns
}

#' What would `read_fast()` make of a file?
#'
#' Reports the detected format and columns without reading the values. Rows are
#' counted, types come from a sample and could still widen in the full read.
#'
#' @inheritParams read_fast
#' @param ... Other arguments of [read_fast()], such as `skip` or `quote`.
#' @return A data frame with a row per column (`name`, `type`) and the attributes
#'   `format`, `delim` and `rows`.
#' @export
#' @examples
#' f <- tempfile(fileext = ".csv")
#' write.csv(iris, f, row.names = FALSE)
#' read_fast_schema(f)
read_fast_schema <- function(file, ...) {
  args <- list(...)
  known <- setdiff(names(formals(read_fast)), c("file", "tibble", "file_col"))
  bad <- setdiff(names(args), known)
  if (length(bad)) stop("Unknown argument: ", bad[1L], call. = FALSE)
  o <- lapply(formals(read_fast)[known], eval)
  o[c("format", "bigint", "encoding")] <- lapply(o[c("format", "bigint", "encoding")], `[`, 1L)
  o[names(args)] <- args
  opts <- do.call(make_opts, unname(o[known]))
  src <- as_sources(file, opts$threads)
  on.exit(suspendInterrupts(unlink(src$temp, recursive = TRUE)), add = TRUE)
  r <- .Call(C_rf_read, src$data, opts, TRUE, FALSE)
  if (is.null(r)) go_on_interrupt()
  structure(list(name = r[[1L]], type = r[[2L]]), class = "data.frame",   # data.frame() is slow
            row.names = .set_row_names(length(r[[1L]])), rows = r[[3L]], format = r[[4L]],
            delim = if (r[[4L]] == "delim") r[[5L]])
}

# The user pressed Ctrl-C while C++ code was running. Not an error: try() must not hide it.
go_on_interrupt <- function() {
  signalCondition(structure(class = c("interrupt", "condition"), list(message = "", call = NULL)))
  for (r in computeRestarts()) if (r[[1L]] %in% c("browser", "tryRestart", "abort")) invokeRestart(r)   # as R itself does
}

type_codes <- c(guess = 0L, logical = 1L, integer = 2L, integer64 = 3L, double = 4L,
                numeric = 4L, date = 5L, Date = 5L, datetime = 6L, POSIXct = 6L,
                character = 7L, skip = 8L)

make_opts <- function(format, delim, header, col_types, col_select, na, quote, dec, skip,
                      comment, n_max, fill, trim, lazy, bigint, encoding, threads) {
  # Checking everything takes longer than reading a tiny file. Most calls leave these alone.
  if (is.null(delim) && (isTRUE(lazy) || isFALSE(lazy)) &&
      identical(list(header, col_types, col_select, na, quote, dec, skip, comment, n_max, fill,
                     trim, bigint, encoding), usual)) {
    o <- usual_opts
    if (!identical(format, "auto")) o$format <- match(format, c("auto", "delim", "json", "ndjson", "lines")) - 1L
    o$lazy <- lazy
    if (is.null(threads)) threads <- .Call(C_rf_cores)
    else if (!is.numeric(threads) || length(threads) != 1L || is.na(threads) || threads < 0)
      stop("`threads` must be a number of at least 0.", call. = FALSE)
    o$threads <- max(1L, as.integer(threads))
    chunk <- getOption("readfast.chunk")
    if (!is.null(chunk)) o$chunk <- as.integer(chunk) %/% 64L * 64L
    return(o)
  }
  all_opts(format, delim, header, col_types, col_select, na, quote, dec, skip, comment, n_max,
           fill, trim, lazy, bigint, encoding, threads)
}

all_opts <- function(format, delim, header, col_types, col_select, na, quote, dec, skip,
                     comment, n_max, fill, trim, lazy, bigint, encoding, threads) {
  one_char <- function(x, name) {
    if (!is.character(x) || length(x) != 1L || is.na(x) || nchar(x, "bytes") != 1L)
      stop(sprintf("`%s` must be a single-byte character.", name), call. = FALSE)
  }
  flag <- function(x, name, na_ok = FALSE) {
    if (!is.logical(x) || length(x) != 1L || (is.na(x) && !na_ok))
      stop(sprintf("`%s` must be TRUE or FALSE.", name), call. = FALSE)
  }
  number <- function(x, name) {
    if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 0)
      stop(sprintf("`%s` must be a number of at least 0.", name), call. = FALSE)
  }
  if (!is.null(delim)) one_char(delim, "delim")
  if (!is.null(dec)) one_char(dec, "dec")
  if (!identical(quote, "")) one_char(quote, "quote")
  if (!is.null(delim) && delim %in% c(quote, dec, "\n", "\r"))
    stop("`delim` must differ from `quote`, `dec` and line breaks.", call. = FALSE)
  if (!is.character(comment) || length(comment) != 1L || is.na(comment))
    stop("`comment` must be a string.", call. = FALSE)
  flag(header, "header", TRUE)
  flag(fill, "fill")
  flag(trim, "trim")
  flag(lazy, "lazy")
  number(skip, "skip")
  number(n_max, "n_max")
  na <- as.character(na)
  if (is.null(threads)) threads <- .Call(C_rf_cores)
  number(threads, "threads")
  types <- integer()
  if (length(col_types)) {
    types <- type_codes[as.character(col_types)]
    if (anyNA(types))
      stop("Unknown column type: ", col_types[is.na(types)][[1L]], ". Use one of ",
           toString(names(type_codes)), ".", call. = FALSE)
    types <- unname(types)
  }
  type_names <- names(col_types)
  if (!is.null(type_names) && any(type_names == ""))
    stop("Either all or none of `col_types` must be named.", call. = FALSE)
  if (!is.null(col_select) && (!is.character(col_select) || anyNA(col_select) || !length(col_select)))
    stop("`col_select` must be a vector of column names.", call. = FALSE)
  opts <- list(
    format = match(format, c("auto", "delim", "json", "ndjson", "lines")) - 1L,
    delim = as.character(delim), header = header, types = types,
    type_names = enc2utf8(as.character(type_names)), select = enc2utf8(as.character(col_select)),
    na = enc2utf8(na[!is.na(na)]), empty_na = "" %in% na, quote = quote,
    dec = as.character(dec), skip = as.double(skip), comment = comment,
    n_max = min(as.double(n_max), 2^53), fill = fill, trim = trim, lazy = lazy,
    bigint = match(bigint, c("double", "integer64", "character")) - 1L,
    latin1 = encoding == "latin1", threads = max(1L, as.integer(threads)),
    chunk = as.integer(getOption("readfast.chunk", 131072L)) %/% 64L * 64L,
    partial = FALSE
  )
  if (encoding == "latin1") {   # these are compared byte by byte with what is in the file
    text <- c("type_names", "select", "na", "comment")
    opts[text] <- lapply(opts[text], function(x) {
      y <- iconv(enc2utf8(x), "UTF-8", "CP1252")   # as R itself reads strings marked latin1
      ifelse(is.na(y), x, y)
    })
  }
  opts
}

usual <- list(NA, NULL, NULL, c("", "NA"), "\"", NULL, 0, "", Inf, FALSE, TRUE, "double", "UTF-8")
usual_opts <- all_opts("auto", NULL, NA, NULL, NULL, c("", "NA"), "\"", NULL, 0, "", Inf, FALSE,
                       TRUE, TRUE, "double", "UTF-8", 1L)
usual_opts$chunk <- 131072L   # not what the option says while the package is being built

# Decompresses only as much as n_max rows need. C_rf_read returns NA if it came to the end of
# what there is, and FALSE if it needs all. After NA, and after an error, there is a new attempt
# with more of the file. Returns NULL if all of it is needed.
read_top <- function(src, opts) {
  if (!is.null(src$con)) on.exit(suspendInterrupts(close(src$con)))
  opts$partial <- TRUE
  size <- 5242880   # more than the reader looks at before it checks n_max
  while (!src$more(size)) {
    res <- tryCatch(.Call(C_rf_read, src$data, opts, FALSE, FALSE), error = function(e) NA)
    if (is.null(res)) go_on_interrupt()
    if (is.list(res)) return(res)
    if (is.character(res)) stop(res, call. = FALSE)   # a time limit
    size <- if (is.na(res)) size * 4 else Inf         # JSON is read to its end anyway
  }
}

# Returns the paths or raw vector to read, and temporary files to delete afterwards. With a
# finite n_max, a compressed file is left to read_top(): more(size) decompresses the first `size`
# bytes, and returns TRUE if that was all.
# R often notices Ctrl-C only at the call that closes or deletes a file, so interrupts wait there.
as_sources <- function(file, threads = 1L, n_max = Inf) {
  if (!is.character(file) || length(file) < 2L) return(as_source(file, n_max))
  if (anyNA(file)) stop("`file` must not contain missing values.", call. = FALSE)
  path <- path.expand(file)
  temp <- character()
  done <- FALSE
  on.exit(if (!done) suspendInterrupts(unlink(temp, recursive = TRUE)))
  url <- which(grepl("^(https?|ftps?)://", file))
  # At the same time, unless the user chose another method, perhaps for a proxy or a password.
  if (length(url) > 1L && getOption("download.file.method", "auto") %in% c("auto", "libcurl") &&
      capabilities("libcurl")) {
    to <- temp <- tempfile(rep.int("readfast-", length(url)))
    old <- options(timeout = max(3600, getOption("timeout")))
    on.exit(options(old), add = TRUE)
    ok <- TRUE   # a transfer that broke off leaves part of a file, and only a warning
    withCallingHandlers(
      tryCatch(utils::download.file(file[url], to, "libcurl", quiet = TRUE, mode = "wb"),
               error = function(e) ok <<- FALSE),
      warning = function(w) { ok <<- FALSE; invokeRestart("muffleWarning") })
    if (ok && all(file.exists(to))) path[url] <- to   # else one at a time, which tells what is wrong
  }
  kind <- .Call(C_rf_kind, path)
  gz <- which(kind == 4L)
  if (length(gz)) {
    to <- tempfile(rep.int("readfast-", length(gz)))
    temp <- c(temp, to)
    gunzip(path[gz], to, file[gz], threads)
    path[gz] <- to
  }
  for (i in which(is.na(kind) | !kind %in% c(1L, 4L))) {
    x <- as_source(if (i %in% url) path[[i]] else file[[i]], name = file[[i]])
    path[i] <- x$data
    temp <- c(temp, x$temp)
  }
  done <- TRUE
  path <- enc2native(path)
  names(path) <- file
  list(data = path, temp = temp)
}

# `name`: what to call it in messages.
as_source <- function(file, n_max = Inf, name = file) {
  if (is.raw(file)) return(list(data = file, temp = character()))
  is_path <- is.character(file) && length(file) == 1L && !is.na(file)
  if (is_path) {   # the usual case
    path <- path.expand(file)
    if (identical(.Call(C_rf_kind, path), 1L)) return(list(data = enc2native(path), temp = character()))
  }
  # A path in disguise needs no copy. In binary mode, which is used for connections that are not
  # open yet, file() does not convert the encoding either.
  if (inherits(file, "file") && !isOpen(file)) {
    path <- summary(file)$description
    # file("stdin") and file("clipboard") are not files, even if one with that name exists.
    if (!grepl("^(stdin|clipboard|X11_)", path) && isTRUE(file.size(path) > 0)) {
      close(file)   # as copy_connection() does
      file <- path
    }
  } else if (is_path && startsWith(file, "file://")) {   # on Windows file:///C:/x and file://C:/x
    path <- substring(file, if (.Platform$OS.type == "windows" && startsWith(file, "file:///")) 9L else 8L)
    if (isTRUE(file.size(path) > 0)) file <- path
  }
  temp <- character()
  new_temp <- function() {
    f <- tempfile("readfast-")
    temp <<- c(temp, f)
    f
  }
  con <- NULL
  done <- FALSE
  on.exit(if (!done) suspendInterrupts({
    if (!is.null(con)) close(con)
    unlink(temp, recursive = TRUE)
  }))
  if (inherits(file, "connection")) {
    path <- copy_connection(file, new_temp())
  } else {
    if (!is.character(file) || length(file) != 1L || is.na(file))
      stop("`file` must be paths or URLs, a connection or a raw vector.", call. = FALSE)
    if (grepl("://", file, fixed = TRUE) && grepl("^(https?|ftps?|file)://", file)) {
      path <- new_temp()
      old <- options(timeout = max(3600, getOption("timeout")))   # large files take a while
      on.exit(options(old), add = TRUE)
      if (utils::download.file(file, path, mode = "wb", quiet = TRUE) != 0L)
        stop("Download failed: ", file, call. = FALSE)
    } else {
      path <- path.expand(file)
    }
  }
  kind <- .Call(C_rf_kind, path)
  if (is.na(kind)) stop("File does not exist: ", file, call. = FALSE)
  if (kind == 0L && !inherits(file, "connection")) {
    suspendInterrupts(con <- file(path, "rb", raw = TRUE))   # empty, or a pipe such as /dev/stdin
    path <- copy_connection(con, new_temp())
    suspendInterrupts({ close(con); con <- NULL })
    kind <- .Call(C_rf_kind, path)
  }
  if (kind == 3L) {
    inside <- utils::unzip(path, list = TRUE)
    if (nrow(inside) != 1L)
      stop("The zip file must contain exactly one file, not ", nrow(inside), ".", call. = FALSE)
    dir <- new_temp()
    path <- utils::unzip(path, exdir = dir)
    check_size(path, inside$Length)
  } else if (kind == 4L) {
    from <- path
    path <- new_temp()
    if (!is.character(name)) name <- from
    if (n_max < Inf) {
      done <- TRUE
      return(list(data = enc2native(path), temp = temp, more = function(size) {
        gunzip(from, path, name, limit = size)
        file.size(path) < size
      }))
    }
    gunzip(from, path, name)
  } else if (kind == 2L) {
    size <- .Call(C_rf_full_size, path)
    suspendInterrupts(con <- gzfile(path, "rb"))
    path <- new_temp()
    # R does not tell when bzip2 or zstd data end too early. Damage inside bzip2 data still goes
    # unnoticed.
    whole <- function() if (!is.na(size) && size != file.size(path))
      stop(if (is.character(name)) paste0(name, ": "), "The compressed data are damaged or incomplete.", call. = FALSE)
    if (n_max < Inf) {
      done <- TRUE
      have <- 0
      return(list(data = enc2native(path), temp = temp, con = con, more = function(size) {
        end <- copy_part(con, path, size - have)
        have <<- size
        if (end) whole()
        end
      }))
    }
    copy_connection(con, path)
    suspendInterrupts({ close(con); con <- NULL })
    whole()
  }
  done <- TRUE
  list(data = enc2native(path), temp = temp)
}

# `name`: how to call the files in messages. Stops once there are `limit` bytes.
gunzip <- function(from, to, name, threads = 1L, limit = Inf) {
  bad <- .Call(C_rf_gunzip, from, to, threads, limit)
  if (isFALSE(bad)) go_on_interrupt()
  if (!is.null(bad)) stop(name[[bad[[2L]]]], ": ", bad[[1L]], call. = FALSE)
}

# Appends `size` bytes to a file. TRUE if that was all.
copy_part <- function(con, path, size) {
  had <- file.size(path)
  total <- if (is.na(had)) 0 else had
  out <- NULL
  on.exit(if (!is.null(out)) suspendInterrupts(close(out)))
  suspendInterrupts(out <- file(path, "ab"))
  while (size > 0 && length(x <- readBin(con, "raw", min(size, 4194304)))) {
    writeBin(x, out)
    size <- size - length(x)
    total <- total + length(x)
  }
  suspendInterrupts({ close(out); out <- NULL })
  check_size(path, total)
  size > 0
}

copy_connection <- function(con, path) {
  if (!isOpen(con)) {
    on.exit(if (isOpen(con)) suspendInterrupts(close(con)), add = TRUE)
    open(con, "rb")
  }
  out <- NULL
  on.exit(if (!is.null(out)) suspendInterrupts(close(out)), add = TRUE)
  suspendInterrupts(out <- file(path, "wb"))
  text <- summary(con)$text == "text"   # as it was opened, by us or before
  size <- 0
  repeat {
    if (text) {
      x <- readLines(con, 65536L, warn = FALSE)
      if (!length(x)) break
      writeLines(x, out, useBytes = TRUE)
      size <- size + sum(nchar(x, "bytes")) + length(x)
    } else {
      x <- readBin(con, "raw", 4194304L)
      if (!length(x)) break
      writeBin(x, out)
      size <- size + length(x)
    }
  }
  suspendInterrupts({ close(out); out <- NULL })
  check_size(path, size)
  path
}

# R only warns when a disk is full, and nobody would notice that rows are missing.
check_size <- function(path, size) {
  if (!identical(file.size(path), as.double(size)))
    stop("The temporary file could not be written in full. The disk of ", dirname(path), " may be full.", call. = FALSE)
}
