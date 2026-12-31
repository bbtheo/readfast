#!/bin/bash
# Times dates and unix times with the readers that turn them into dates, one process at a time.
# Usage: dates.sh DATA_DIR OUT.csv [REPEATS] [THREADS]. Make the files with dates_gen.R.
here=$(cd "$(dirname "$0")" && pwd); data=$1; o=$2; th=${4:-$(nproc)}; rm -f "$o" "$o.log"
echo reader,file,threads,read,use,mb_read,mb_all,rows,cols,type > "$o"
for f in date datetime datetime_us iso_ms iso_offset unix_s unix_ms unix_frac; do
  cat "$data/$f.csv" > /dev/null
  for _ in $(seq "${3:-3}"); do
    for r in readfast data.table arrow vroom readr duckdb; do
      Rscript "$here/others.R" $r "$data/$f.csv" "$th" types 2>> "$o.log" | grep '^"' >> "$o" ||
        echo "\"$r\",\"$f.csv\",$th,NA,NA,NA,NA,NA,NA,NA" >> "$o"
    done
  done
done
