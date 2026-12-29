# Reads one file once in a fresh R process and prints a line of results.
# Usage: Rscript one.R READER FILE THREADS
#
# Memory is the growth of the peak resident set size (VmHWM), so it covers the
# result, everything needed on the way and what the garbage collector left behind.
if (nzchar(Sys.getenv("BENCH_LIB"))) .libPaths(c(Sys.getenv("BENCH_LIB"), .libPaths()))
a <- commandArgs(TRUE); reader <- a[1]; f <- a[2]; th <- as.integer(a[3])
peak <- function() {
  as.numeric(gsub("\\D", "", grep("VmHWM", readLines("/proc/self/status"), value = TRUE))) / 1024
}
json <- grepl("json$", f)
read <- switch(reader,
  fread = {
    suppressMessages(library(data.table)); setDTthreads(th)
    function() fread(f, showProgress = FALSE)
  },
  duckdb = {
    suppressMessages(library(duckdb)); con <- dbConnect(duckdb())
    dbExecute(con, sprintf("SET threads = %d", th))
    q <- sprintf("SELECT * FROM %s('%s')", if (json) "read_json" else "read_csv", f)
    function() dbGetQuery(con, q)
  },
  readfast = { library(readfast); function() read_fast(f, threads = th) },
  "readfast, lazy = FALSE" = { library(readfast); function() read_fast(f, threads = th, lazy = FALSE) })
invisible(gc())
before <- peak()
secs <- system.time(d <- read())[["elapsed"]]
mem <- peak() - before
cat(sprintf('"%s","%s",%d,%.3f,%.0f,%d,%d\n', reader, basename(f), th, secs, mem, nrow(d), ncol(d)))
