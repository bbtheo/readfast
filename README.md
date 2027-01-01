# readfast

An R package that reads CSV, TSV, JSON, newline-delimited JSON and plain lines into data
frames. It has no dependencies beyond base R, and nothing to install but a C++17 compiler.

```r
library(readfast)

d <- read_fast("trips.csv")                          # format, delimiter and types are detected
d <- read_fast("https://example.com/trips.csv.gz")   # downloads and decompresses first
d <- read_fast("events.ndjson")
d <- read_fast(list.files("trips", full.names = TRUE))   # many files, one data frame
d <- read_fast(c("may.csv", "june.csv"), file_col = "source")   # and which file a row is from
d <- read_fast("trips.csv", col_select = c("id", "fare"), col_types = c(id = "character"))

read_fast_schema("trips.csv")                        # columns, types and row count
```

`read_fast_csv()`, `read_fast_tsv()`, `read_fast_json()` and `read_fast_lines()` fix the
format instead of detecting it. The result is a plain data frame. Set
`options(readfast.tibble = TRUE)` to get tibbles.

## Install

```r
install.packages("path/to/readfast", repos = NULL, type = "source")
```

## Speed and memory

| File | Reader | 1 thread | 6 threads | Peak memory |
|---|---|---:|---:|---:|
| numeric.csv | fread | 0.81 s | 0.23 s | 589 MB |
| numeric.csv | duckdb | 2.46 s | 2.56 s | 890 MB |
| numeric.csv | readfast | 0.41 s | 0.10 s | 290 MB |
| numeric.csv | readfast, lazy = FALSE | 0.41 s | 0.10 s | 290 MB |
| mixed.csv | fread | 5.90 s | 5.58 s | 916 MB |
| mixed.csv | duckdb | 6.46 s | 6.50 s | 1035 MB |
| mixed.csv | readfast | 0.43 s | 0.12 s | 293 MB |
| mixed.csv | readfast, lazy = FALSE | 1.74 s | 1.29 s | 643 MB |
| quoted.csv | fread | 5.85 s | 5.40 s | 935 MB |
| quoted.csv | duckdb | 6.87 s | 6.86 s | 1024 MB |
| quoted.csv | readfast | 0.53 s | 0.12 s | 293 MB |
| quoted.csv | readfast, lazy = FALSE | 1.84 s | 1.29 s | 643 MB |
| strings.csv | fread | 11.14 s | 11.19 s | 1576 MB |
| strings.csv | duckdb | 17.99 s | 18.00 s | 1717 MB |
| strings.csv | readfast | 0.57 s | 0.15 s | 362 MB |
| strings.csv | readfast, lazy = FALSE | 3.94 s | 3.32 s | 1456 MB |
| mixed.ndjson | duckdb | 3.15 s | 2.85 s | 399 MB |
| mixed.ndjson | readfast | 0.38 s | 0.10 s | 120 MB |
| mixed.ndjson | readfast, lazy = FALSE | 0.86 s | 0.56 s | 271 MB |
| mixed.json | duckdb | 3.42 s | 3.05 s | 399 MB |
| mixed.json | readfast | 0.43 s | 0.10 s | 120 MB |
| mixed.json | readfast, lazy = FALSE | 0.88 s | 0.56 s | 271 MB |

Median of three runs, each in a new R process, on a virtual machine with a Xeon W-1250
(3 cores, 6 threads) and the file already in the page cache. Memory is how much the peak
memory of the process grew. Versions: R 4.6.2, data.table 1.18.6.1, duckdb 2.0.1. The CSV
files have 5 million rows and 313 to 393 MB, the JSON files 2 million rows and about
275 MB. duckdb was timed with `dbGetQuery()`, so its time includes making the data frame.
Queries that stay inside duckdb skip that step and were not measured.

To repeat it, run `bench/gen.R` and then `bench/run.sh`.

On a desktop with a Core i9-12900K (8 performance and 8 efficiency cores, 24 threads), the same
files and package versions give:

| File | readfast, 1 thread | readfast, 6 threads | readfast, 24 threads | fread, 24 threads | duckdb, 24 threads |
|---|---:|---:|---:|---:|---:|
| numeric.csv | 0.24 s | 0.06 s | 0.05 s | 0.09 s | 1.42 s |
| mixed.csv | 0.25 s | 0.06 s | 0.06 s | 3.78 s | 4.38 s |
| quoted.csv | 0.31 s | 0.07 s | 0.06 s | 3.74 s | 4.46 s |
| strings.csv | 0.37 s | 0.09 s | 0.09 s | 7.46 s | 11.24 s |
| mixed.ndjson | 0.25 s | 0.07 s | 0.05 s | | 1.49 s |
| mixed.json | 0.27 s | 0.06 s | 0.05 s | | 1.66 s |

More than 6 threads save at most 0.02 s there. Reading mixed.csv and using every value took
0.94 s with `lazy = FALSE`, against 3.1 s for arrow, the fastest of the others. On strings.csv it was
2.2 s against 4.9 s. The other tables are from the virtual machine.

## Other readers on CRAN

Several readers put off work until you use the data, so this table also times the first use
of every value. Same machine, 6 threads, median of three runs, 5 million rows.

| Reader | Mixed, read | Mixed, read and use | Mixed, peak memory | Numbers, read and use | Text, read and use | Text, peak memory |
|---|---:|---:|---:|---:|---:|---:|
| readfast, `lazy = FALSE` | 1.28 s | 1.6 s | 795 MB | 0.22 s | 3.9 s | 1520 MB |
| readfast | 0.12 s | 1.7 s | 700 MB | 0.22 s | 6.3 s | 1426 MB |
| arrow | 0.79 s | 4.6 s | 1501 MB | 1.18 s | 7.3 s | 1414 MB |
| basetable, `lazy = TRUE` | 0.15 s | 5.5 s | 1031 MB | 2.86 s | 10.6 s | 1598 MB |
| readr | 5.50 s | 5.6 s | 1325 MB | 1.40 s | 15.4 s | 1804 MB |
| data.table | 5.49 s | 5.6 s | 916 MB | 0.33 s | 10.8 s | 1576 MB |
| vroom | 0.47 s | 6.2 s | 1152 MB | 4.08 s | 8.5 s | 990 MB |
| duckdb | 6.39 s | 6.5 s | 1035 MB | 2.45 s | 17.7 s | 1718 MB |
| basetable | 6.76 s | 6.9 s | 966 MB | 0.45 s | 14.8 s | 1584 MB |
| iotools | 7.38 s | 7.5 s | 932 MB | 2.05 s | 12.0 s | 1525 MB |
| zucsv | 8.72 s | 8.9 s | 753 MB | 2.97 s | 16.6 s | 1329 MB |

Three things to know when comparing:

- With `lazy = TRUE`, basetable returns sooner than readfast on the number and text files,
  because it puts off parsing numbers as well. It is slower once you use them.
- arrow and vroom do not keep the strings they make, so each further pass over the text of
  `strings.csv` costs them about 6 s and 8 s again. readfast keeps them, and its second pass
  takes 0.6 s. That is also why vroom needs less memory there.
- For JSON, yyjsonr was the fastest of the others: 2.6 s to read the NDJSON file, against
  0.10 s here, or 0.71 s with first use included.

Versions: arrow 26.0.1.1, basetable 1.4.6, glazelite 0.3.0, iotools 0.4-0.1, RcppSimdJson
0.1.17, readr 2.2.0, vroom 1.7.1, yyjsonr 0.1.22, zucsv 0.1.1. csvread and LaF need the
column types up front and were not timed. The scripts are `bench/others.R` and
`bench/others.sh`.

## Dates and unix times

Seconds to read 5 million rows with three columns of one kind and use every value once. Same
machine, 6 threads, median of seven runs. The files have 165 to 405 MB, and only one at a time
was in the page cache. With other files filling the memory arrow took up to 0.75 s, while
readfast and data.table took the same time.

| Written as | readfast | data.table | arrow | vroom | readr | duckdb |
|---|---:|---:|---:|---:|---:|---:|
| `2024-01-31` | 0.12 s | 0.17 s | 0.28 s | 0.77 s | 0.83 s | 1.14 s |
| `2024-01-31 12:30:00` | 0.13 s | 0.27 s | 0.36 s | 1.00 s | 1.04 s | 1.83 s |
| `2024-01-31 12:30:00.123456` | 0.15 s | 0.26 s | 0.40 s | 1.18 s | 1.24 s | 2.08 s |
| `2024-01-31T12:30:00.123Z` | 0.14 s | 0.26 s | 0.38 s | 1.15 s | 1.21 s | 2.00 s |
| `2024-01-31T12:30:00+02:00` | 0.14 s | 0.28 s | 0.39 s | 1.08 s | 1.11 s | 2.11 s |
| `1706704200` | 0.10 s | 0.12 s | 0.26 s | 1.31 s | 0.61 s | 0.97 s |
| `1706704200123` | 0.08 s | 0.18 s | 0.33 s | 1.38 s | 0.63 s | 1.07 s |
| `1706704200.123456` | 0.09 s | 0.12 s | 0.21 s | 1.46 s | 0.64 s | 1.04 s |

These are the readers that recognise dates. basetable, iotools and zucsv return them as text, so I left
them out. Peak memory grew by 99 to 156 MB with readfast and by 216 to 502 MB with
data.table, which comes closest in speed. All readers return unix times as numbers. The scripts are
`bench/dates_gen.R` and `bench/dates.sh`, and the results are in `bench/dates.csv`.

## Small files

Milliseconds per read of one small file with the columns of `mixed.csv`, and seconds to turn
1000 files of 1000 rows into one data frame and use every value once. Same machine, default
threads.

| Reader | 10 rows | 100 rows | 1000 rows | 10,000 rows | 1000 files, loop | 1000 files, one call |
|---|---:|---:|---:|---:|---:|---:|
| readfast, `lazy = FALSE` | 0.04 | 0.07 | 0.18 | 0.97 | 0.86 s | 0.28 s |
| readfast | 0.04 | 0.06 | 0.19 | 0.59 | 0.86 s | 0.38 s |
| basetable | 0.06 | 0.11 | 0.55 | 4.84 | 1.32 s | |
| zucsv | 0.08 | 0.13 | 0.61 | 5.53 | 1.38 s | |
| data.table | 0.25 | 0.42 | 0.63 | 2.38 | 1.41 s | |
| iotools | 0.30 | 0.34 | 0.66 | 4.12 | 1.68 s | |
| arrow | 2.42 | 2.37 | 2.56 | 4.02 | 3.42 s | 0.47 s |
| vroom | 1.36 | 1.66 | 1.71 | 2.68 | 3.80 s | 11.6 s |
| base R | 0.31 | 0.43 | 1.71 | 15.9 | 4.33 s | |
| readr | 1.70 | 1.86 | 3.30 | 7.07 | 6.27 s | 1.03 s |
| duckdb | 3.22 | 8.52 | 60.8 | 57.4 | 62.6 s | 1.43 s |

The loop is `rbindlist(lapply(files, reader))`. One call means the reader's own way to read
many files: `read_fast(files)`, `open_csv_dataset()` for arrow, `read_csv()` with a vector or a
pattern for readr, vroom and duckdb. An empty cell means that I know of no such way, or did not
time it. In a new R process, `read_fast(files)` made peak memory grow by 150 MB, arrow by 256 MB
and readr by 291 MB. The scripts are `bench/small_gen.R`,
`bench/small.R` and `bench/small.sh`.

## Lazy strings

R stores each distinct string as its own object, and only one thread can create them. For a
column where nearly every value differs, that step takes many times longer than reading the
file. So by default `read_fast()` leaves such columns as compact text and creates the R
strings when something first uses them. If you only filter on other columns, or take
`head()`, you never pay for the strings you did not touch. Taking 10,000 rows or more from such
a column gives another one with its own copy of the text, unless you do so many times.

This means part of the cost can come later. On the mixed file, reading takes 0.12 s with 6
threads and the first use of every value another 1.6 s.

If you will use every string, set `lazy = FALSE`. It makes the strings of all columns
together, so R collects garbage once instead of once per column. On `strings.csv` that takes
3.9 s including first use, against 6.3 s with the default.

## How it works

1. A first pass counts rows and quotes in 128 KB pieces, 64 bytes per step. After it, every
   piece knows its first row and whether it starts inside quotes.
2. Column types are guessed from up to 48 places spread over the file.
3. R's vectors are allocated once at their final size. Threads then parse pieces straight
   into them, without locks and without copying.
4. Several files in one call share the same threads. A thread takes a small file whole, and
   large files are read in pieces as usual, so a mix of sizes keeps all threads busy.
5. Every value is checked against its column type. If one does not fit, only that column is
   read again, and only the pieces whose values cannot be converted.
6. In columns with few distinct strings, threads write small codes. The main thread makes
   each string once, and the threads then fill in the column.
7. A large read makes R collect garbage, which only its main thread can do. That happens
   while the other threads count and parse.
8. R keeps all distinct strings in one hash table. From a million strings on, threads first
   sort the text by its place in that table, so that R fills it from front to back instead of
   jumping around in memory. This costs 8 bytes per string.

With AVX2, numbers, dates, datetimes and logicals are parsed four rows at a time. That includes
missing values, numbers in quotes or padded with blanks, and dates and datetimes in quotes.
Values that do not fit the common layouts go through slower code that gives the same result.

The file is read through small buffers and is never held in memory, so peak memory is about
the size of the result. AVX2 and FMA are used when the processor has them, SSE2 or NEON otherwise.

Decimal numbers are rounded correctly, like `as.numeric()` should. On a million random
doubles with 15 digits, fread was off by the last bit in 254 of them and readfast in none.

## Limits

- Files must be UTF-8 or latin1. UTF-16 is not supported.
- Files read in one call must have the same columns, though not in the same order.
- Compressed files are decompressed to a temporary file first. readfast does this itself for
  gzip, on one thread per file. R does it for the other formats, one file at a time. With
  `n_max`, only the part that is needed is decompressed if there is a single file of delimited
  text or lines, it is not a zip file and `fill` is `FALSE`.
- URLs are downloaded in full before reading starts.
- Nested JSON values are kept as JSON text.
- A quote inside quoted text must be doubled, as `write.csv()` does. `write.table()` writes
  `\"` unless you set `qmethod = "double"`.
- Datetimes are read as UTC. Numbers with leading zeros stay text.
- Unix times are read as numbers. `.POSIXct(x, "UTC")` turns seconds into datetimes. Divide
  milliseconds by 1000 first.
- A result can have at most 2^31 - 1 rows, as R data frames do.

## Development

`tests/testthat` runs everything with and without SIMD, with 64 byte pieces so that every
construct crosses a boundary, and with one and two threads. `tools/fuzz.cpp` does the same
on random input under the address, undefined behaviour and thread sanitizers.
