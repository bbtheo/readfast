#!/bin/bash
# Runs every reader on every file, one process at a time, and appends to a CSV.
# Usage: run.sh DATA_DIR OUT.csv [REPEATS] [THREADS...]
here=$(cd "$(dirname "$0")" && pwd)
data=$1; out=$2; reps=${3:-3}; shift 3; threads=${*:-1 $(nproc)}
[ -s "$out" ] || echo "reader,file,threads,seconds,mb,rows,cols" > "$out"
for f in numeric.csv mixed.csv quoted.csv strings.csv mixed.ndjson mixed.json; do
  cat "$data/$f" > /dev/null     # every reader finds the file in the page cache
  for _ in $(seq "$reps"); do
    for t in $threads; do
      for r in fread duckdb "readfast" "readfast, lazy = FALSE"; do
        case $r$f in fread*json) continue;; esac
        Rscript "$here/one.R" "$r" "$data/$f" "$t" 2>> "$out.log" >> "$out"
      done
    done
  done
done
