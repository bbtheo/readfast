# Writes the benchmark files. Usage: Rscript gen.R DIR ROWS
library(data.table)
a <- commandArgs(TRUE); out <- a[1]; n <- as.integer(a[2])
dir.create(out, showWarnings = FALSE)
set.seed(1)

# Eight columns of the usual kinds. `code` differs in every row.
mixed <- data.table(
  id    = seq_len(n),
  qty   = sample.int(5000L, n, TRUE),
  price = round(runif(n, 1, 999), 2),
  score = rnorm(n),
  day   = as.Date("2015-01-01") + sample.int(3650L, n, TRUE),
  city  = sample(c("Oslo","Bergen","Trondheim","Stavanger","Troms\u00f8","Drammen"), n, TRUE),
  code  = sprintf("cust_%07d", sample.int(n)),
  flag  = sample(c(TRUE,FALSE,NA), n, TRUE, c(.45,.45,.1)))
fwrite(mixed, file.path(out, "mixed.csv"))
fwrite(mixed, file.path(out, "quoted.csv"), quote = TRUE)

# Five integer and five decimal columns.
num <- as.data.table(setNames(c(lapply(1:5, function(i) sample.int(10^(i+1), n, TRUE)),
                                lapply(1:5, function(i) round(rnorm(n,0,100), i))), paste0("x",1:10)))
fwrite(num, file.path(out, "numeric.csv"))

# Three columns with 500 distinct strings each, three with mostly distinct strings.
str <- as.data.table(setNames(c(lapply(1:3, function(i) sample(sprintf("group_%03d",1:500), n, TRUE)),
                                lapply(1:3, function(i) sprintf("%s-%08x", c("a","bc","def")[i], sample.int(.Machine$integer.max, n)))), paste0("s",1:6)))
fwrite(str, file.path(out, "strings.csv"))
rm(num, str)

# The first 40% of the mixed rows as JSON.
m <- mixed[seq_len(n * 0.4)]
rec <- m[, sprintf('{"id":%d,"qty":%d,"price":%.15g,"score":%.15g,"day":"%s","city":"%s","code":"%s","flag":%s}',
                   id, qty, price, score, day, city, code,
                   fifelse(is.na(flag), "null", fifelse(flag, "true", "false")))]
writeLines(rec, file.path(out, "mixed.ndjson"), useBytes = TRUE)
cat("[", paste0(rec, rep(c(",\n", "]\n"), c(length(rec) - 1L, 1L))), sep = "",
    file = file.path(out, "mixed.json"))
