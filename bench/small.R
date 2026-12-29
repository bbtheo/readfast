# Small files. Usage: Rscript small.R READER one|many|own DATA_DIR
#   one:  milliseconds per call on single files of 10 to 10,000 rows
#   many: seconds to get 1000 files of 1000 rows into one data frame and use every value,
#         with a loop and rbindlist(), and with the reader's own way of reading several files
#   own:  only the latter, with the growth of peak memory in MB
if (nzchar(lib <- Sys.getenv("BENCH_LIB"))) .libPaths(c(lib, .libPaths()))
a <- commandArgs(TRUE)
r <- a[1]
dir <- file.path(a[3], "small")
pkg <- sub("1$|_eager$", "", r)   # fread1 and readfast1 use one thread
if (pkg == "fread") pkg <- "data.table"
suppressMessages(suppressWarnings({
  library(data.table)
  if (pkg != "base") library(pkg, character.only = TRUE)
}))
now <- function() proc.time()[[3]]
con <- if (r == "duckdb") dbConnect(duckdb())
one <- switch(r,
  readfast = function(f) read_fast(f),
  readfast1 = function(f) read_fast(f, threads = 1),
  readfast_eager = function(f) read_fast(f, lazy = FALSE),
  fread = function(f) fread(f),
  fread1 = function(f) fread(f, nThread = 1),
  basetable = function(f) btread(f),
  zucsv = function(f) zucsv::read_csv(f),
  iotools = function(f) read.csv.raw(f),
  vroom = function(f) vroom(f, show_col_types = FALSE, progress = FALSE),
  readr = function(f) readr::read_csv(f, show_col_types = FALSE, progress = FALSE, lazy = FALSE),
  arrow = function(f) as.data.frame(read_csv_arrow(f)),
  duckdb = function(f) dbGetQuery(con, sprintf("SELECT * FROM read_csv('%s')", f)),
  base = function(f) read.csv(f))
own <- switch(r,
  readfast = one, readfast1 = one, readfast_eager = one, vroom = one, readr = one,
  duckdb = function(f) dbGetQuery(con, sprintf("SELECT * FROM read_csv('%s/many/*.csv')", dir)),
  arrow = function(f) as.data.frame(open_csv_dataset(file.path(dir, "many"))))
# first use of every value
use <- function(x) for (v in x) if (is.character(v)) sum(nchar(v, "bytes")) else sum(as.numeric(v), na.rm = TRUE)

if (a[2] == "one") {
  for (n in c(10, 100, 1000, 10000)) {
    f <- sprintf("%s/n%d.csv", dir, n)
    for (i in 1:5) one(f)
    k <- max(5, min(300, ceiling(0.25 / max(1e-4, system.time(one(f))[[3]]))))
    t <- replicate(7, { t0 <- now(); for (i in 1:k) one(f); (now() - t0) / k })
    cat(sprintf("%s,one,%d,%.4f\n", r, n, 1000 * median(t)))
  }
} else {
  peak <- function() as.numeric(gsub("\\D", "", grep("VmHWM", readLines("/proc/self/status"), value = TRUE))) / 1024
  fs <- list.files(file.path(dir, "many"), full.names = TRUE)
  time <- function(what, read, times) {
    for (i in seq_len(times)) {
      invisible(gc())
      t0 <- now()
      x <- read(fs)
      t1 <- now()
      use(x)
      t2 <- now()
      stopifnot(nrow(x) == 1e6)
      rm(x)
      cat(sprintf("%s,%s,%.3f,%.3f\n", r, what, t1 - t0, t2 - t0))
    }
  }
  one(fs[1])
  if (a[2] == "many") time("loop", function(fs) rbindlist(lapply(fs, one)), if (r == "duckdb") 1 else 3)
  base <- peak()
  if (!is.null(own)) time("own", own, if (a[2] == "many") 3 else 1)
  if (a[2] == "own") cat(sprintf("%s,peak_mb,%.0f,\n", r, peak() - base))
}
