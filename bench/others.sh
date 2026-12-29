#!/bin/bash
# Runs others.R for every reader, one process at a time. Usage: others.sh DATA_DIR OUT.csv
here=$(cd "$(dirname "$0")" && pwd); data=$1; o=$2; rm -f $o $o.log; echo reader,file,threads,read,use,mb_read,mb_all,rows,cols > $o
csv="readfast readfast_eager data.table duckdb basetable basetable_lazy vroom readr arrow zucsv iotools"
go() { timeout 120 Rscript "$here/others.R" $1 "$data/$2" $3 2>> $o.log | grep '^"' >> $o || echo "\"$1\",\"$2\",$3,NA,NA,NA,NA,NA,NA" >> $o; }
for i in 1 2 3; do
  for f in mixed.csv numeric.csv strings.csv; do cat "$data/$f" > /dev/null; for r in $csv; do go $r $f 6; done; done
  cat "$data"/*json > /dev/null
  for r in readfast yyjsonr glazelite; do go $r mixed.ndjson 6; done
  for r in readfast yyjsonr_array RcppSimdJson glazelite; do go $r mixed.json 6; done
  if [ $i = 1 ]; then for f in mixed.csv numeric.csv; do cat "$data/$f" > /dev/null; for r in $csv; do go $r $f 1; done; done; fi
  echo "round $i done"
done
