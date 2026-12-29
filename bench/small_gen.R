# Files for small.R, made from mixed.csv. Usage: Rscript small_gen.R DATA_DIR
library(data.table)
data <- commandArgs(TRUE)[1]
d <- fread(file.path(data, "mixed.csv"), nrows = 1e6)
dir.create(file.path(data, "small/many"), recursive = TRUE, showWarnings = FALSE)
for (i in 1:1000) fwrite(d[((i - 1) * 1000 + 1):(i * 1000)], sprintf("%s/small/many/f%04d.csv", data, i))
for (n in c(10, 100, 1000, 10000)) fwrite(d[1:n], sprintf("%s/small/n%d.csv", data, n))
