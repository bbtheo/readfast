# Writes one file per way to write a point in time. Usage: Rscript dates_gen.R DIR ROWS
# Each has three columns of that kind, with random moments from 2015 to 2024.
a <- commandArgs(TRUE); out <- a[1]; n <- as.integer(a[2])
dir.create(out, showWarnings = FALSE)
set.seed(1)
day <- sample.int(3653L, 3 * n, TRUE)
sec <- sample.int(86400L, 3 * n, TRUE)
us <- sample.int(1000000L, 3 * n, TRUE) - 1L
unix <- 1420070400L + (day - 1L) * 86400L + sec - 1L

# Everything has a fixed width, so the files are put together from tables of bytes, with one
# column per value. Going through 15 million strings per file would take minutes.
bytes <- function(x) matrix(charToRaw(paste(x, collapse = "")), ncol = length(x))
days <- bytes(format(as.Date("2015-01-01") + 0:3652))
clock <- bytes(sprintf("%02d:%02d:%02d", rep(0:23, each = 3600), rep(0:59, each = 60), 0:59))
five <- bytes(sprintf("%05d", 0:99999))
three <- bytes(sprintf("%03d", 0:999))
zone <- bytes(c("+01:00", "+02:00", "-05:00"))
raw1 <- charToRaw

date <- function(i) days[, day[i]]
time <- function(i) clock[, sec[i]]
ms <- function(i) three[, us[i] %/% 1000L + 1L]
micro <- function(i) rbind(ms(i), three[, us[i] %% 1000L + 1L])
seconds <- function(i) rbind(five[, unix[i] %/% 100000L + 1L], five[, unix[i] %% 100000L + 1L])

write <- function(name, value) {
  con <- file(file.path(out, paste0(name, ".csv")), "wb")
  on.exit(close(con))
  writeLines("created,updated,closed", con)
  for (from in seq(1L, n, 500000L)) {
    i <- from:min(n, from + 499999L)
    writeBin(as.vector(rbind(value(i), raw1(","), value(i + n), raw1(","), value(i + 2L * n), raw1("\n"))), con)
  }
}
write("date", date)
write("datetime", function(i) rbind(date(i), raw1(" "), time(i)))
write("datetime_us", function(i) rbind(date(i), raw1(" "), time(i), raw1("."), micro(i)))
write("iso_ms", function(i) rbind(date(i), raw1("T"), time(i), raw1("."), ms(i), raw1("Z")))
write("iso_offset", function(i) rbind(date(i), raw1("T"), time(i), zone[, 1L + day[i] %% 3L]))
write("unix_s", seconds)
write("unix_ms", function(i) rbind(seconds(i), ms(i)))
write("unix_frac", function(i) rbind(seconds(i), raw1("."), micro(i)))
