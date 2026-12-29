# Medians of the runs in a results file as a Markdown table. Usage: Rscript table.R results.csv
d <- read.csv(commandArgs(TRUE)[1])
m <- aggregate(cbind(seconds, mb) ~ reader + threads + file, d, median)
th <- sort(unique(m$threads))
cat("| File | Reader |", sprintf("%d thread%s |", th, ifelse(th == 1, "", "s")), "Peak memory |\n")
cat("|---|---|", rep("---:|", length(th) + 1L), "\n", sep = "")
for (f in unique(d$file)) for (r in unique(d$reader[d$file == f])) {
  x <- m[m$file == f & m$reader == r, ]
  cat("|", f, "|", r, "|", sprintf("%.2f s |", x$seconds[match(th, x$threads)]), sprintf("%.0f MB |\n", max(x$mb)))
}
