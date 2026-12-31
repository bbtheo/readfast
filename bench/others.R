# Like one.R, for other readers on CRAN. Also times the first use of every value, because
# several of them put off part of the work until then.
# Usage: Rscript others.R READER FILE THREADS [types]
# With `types` the line ends with the class of the first column.
if (nzchar(Sys.getenv("BENCH_LIB"))) .libPaths(c(Sys.getenv("BENCH_LIB"), .libPaths()))
a <- commandArgs(TRUE); r <- a[1]; f <- a[2]; th <- as.integer(a[3])
suppressMessages(suppressWarnings(library(sub("[_ ].*", "", r), character.only = TRUE)))
peak <- function() as.numeric(gsub("\\D", "", grep("VmHWM", readLines("/proc/self/status"), value = TRUE))) / 1024
read <- switch(r,
  readfast = function() read_fast(f, threads = th),
  readfast_eager = function() read_fast(f, threads = th, lazy = FALSE),
  data.table = { setDTthreads(th); function() fread(f, showProgress = FALSE) },
  duckdb = { con <- dbConnect(duckdb()); dbExecute(con, sprintf("SET threads = %d", th)); function() dbGetQuery(con, sprintf("SELECT * FROM read_csv('%s')", f)) },
  zucsv = function() zucsv::read_csv(f),
  basetable = function() btread(f, n_threads = th),
  basetable_lazy = function() btread(f, n_threads = th, lazy = TRUE),
  vroom = function() vroom(f, num_threads = th, progress = FALSE, show_col_types = FALSE),
  vroom_eager = function() vroom(f, num_threads = th, progress = FALSE, show_col_types = FALSE, altrep = FALSE),
  readr = function() readr::read_csv(f, num_threads = th, progress = FALSE, show_col_types = FALSE, lazy = FALSE),
  arrow = { set_cpu_count(th); function() as.data.frame(read_csv_arrow(f)) },
  arrow_eager = { options(arrow.use_altrep = FALSE); set_cpu_count(th); function() as.data.frame(read_csv_arrow(f)) },
  iotools = function() read.csv.raw(f),
  yyjsonr = function() read_ndjson_file(f),
  yyjsonr_array = function() read_json_file(f),
  RcppSimdJson = function() fload(f),
  glazelite = function() if (grepl("ndjson", f)) stream_in(file(f), verbose = FALSE) else read_json(f, simplifyVector = TRUE),
  jsonlite = function() fromJSON(f))
invisible(gc()); b <- peak(); t <- system.time(d <- read())[[3]]; m <- peak() - b
# first use of every value in every column
u <- system.time(for (n in names(d)) { x <- d[[n]]; if (is.character(x)) sum(nchar(x, "bytes"), na.rm = TRUE) else sum(as.numeric(x), na.rm = TRUE) })[[3]]
cat(sprintf('"%s","%s",%d,%.3f,%.3f,%.0f,%.0f,%d,%d%s\n', r, basename(f), th, t, u, m, peak() - b, nrow(d), ncol(d),
            if (length(a) > 3) sprintf(',"%s"', class(d[[1]])[1]) else ""))
