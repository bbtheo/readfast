#!/bin/bash
# Runs small.R for every reader, one process at a time. Usage: small.sh DATA_DIR OUT_PREFIX [one|many]
here=$(cd "$(dirname "$0")" && pwd); data=$1; o=$2
ulimit -n 8192   # vroom keeps every file open
cat "$data"/small/*.csv "$data"/small/many/*.csv > /dev/null
for m in ${3:-one many}; do
  rm -f "$o$m.csv" "$o$m.log"
  for r in readfast readfast_eager readfast1 fread fread1 basetable zucsv iotools vroom readr arrow duckdb base; do
    timeout 200 Rscript "$here/small.R" $r $m "$data" 2>> "$o$m.log" >> "$o$m.csv" || echo "$r,$m,NA,NA" >> "$o$m.csv"
  done
done
