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
| numeric.csv | fread | 0.78 s | 0.23 s | 589 MB |
| numeric.csv | duckdb | 2.41 s | 2.40 s | 890 MB |
| numeric.csv | readfast | 0.41 s | 0.13 s | 292 MB |
| numeric.csv | readfast, lazy = FALSE | 0.40 s | 0.12 s | 292 MB |
| mixed.csv | fread | 5.61 s | 5.44 s | 916 MB |
| mixed.csv | duckdb | 6.27 s | 6.24 s | 1035 MB |
| mixed.csv | readfast | 0.64 s | 0.19 s | 294 MB |
| mixed.csv | readfast, lazy = FALSE | 1.98 s | 1.49 s | 645 MB |
| quoted.csv | fread | 5.69 s | 5.34 s | 935 MB |
| quoted.csv | duckdb | 6.34 s | 6.28 s | 1024 MB |
| quoted.csv | readfast | 0.75 s | 0.20 s | 293 MB |
| quoted.csv | readfast, lazy = FALSE | 2.00 s | 1.47 s | 645 MB |
| strings.csv | fread | 10.53 s | 10.57 s | 1576 MB |
| strings.csv | duckdb | 16.48 s | 16.41 s | 1717 MB |
| strings.csv | readfast | 0.65 s | 0.22 s | 339 MB |
| strings.csv | readfast, lazy = FALSE | 4.43 s | 3.62 s | 1458 MB |
| mixed.ndjson | duckdb | 2.99 s | 2.79 s | 399 MB |
| mixed.ndjson | readfast | 0.59 s | 0.15 s | 118 MB |
| mixed.ndjson | readfast, lazy = FALSE | 1.03 s | 0.57 s | 269 MB |
| mixed.json | duckdb | 3.32 s | 3.04 s | 399 MB |
| mixed.json | readfast | 0.61 s | 0.15 s | 118 MB |
| mixed.json | readfast, lazy = FALSE | 1.04 s | 0.58 s | 269 MB |

Median of three runs, each in a new R process, on a virtual machine with a Xeon W-1250
(3 cores, 6 threads) and the file already in the page cache. Memory is how much the peak
memory of the process grew. Versions: R 4.6.2, data.table 1.18.6.1, duckdb 2.0.1. The CSV
files have 5 million rows and 313 to 393 MB, the JSON files 2 million rows and about
275 MB. duckdb was timed with `dbGetQuery()`, so its time includes making the data frame.
Queries that stay inside duckdb skip that step and were not measured.

To repeat it, run `bench/gen.R` and then `bench/run.sh`.

## Other readers on CRAN

Several readers put off work until you use the data, so this table also times the first use
of every value. Same machine, 6 threads, median of three runs, 5 million rows.

| Reader | Mixed, read | Mixed, read and use | Mixed, peak memory | Numbers, read and use | Text, read and use | Text, peak memory |
|---|---:|---:|---:|---:|---:|---:|
| readfast, `lazy = FALSE` | 1.42 s | 1.7 s | 795 MB | 0.23 s | 4.0 s | 1522 MB |
| readfast | 0.19 s | 1.9 s | 719 MB | 0.24 s | 6.0 s | 1427 MB |
| arrow | 0.93 s | 4.8 s | 1505 MB | 1.19 s | 7.5 s | 1411 MB |
| basetable, `lazy = TRUE` | 0.15 s | 5.5 s | 1031 MB | 2.86 s | 11.0 s | 1598 MB |
| data.table | 5.37 s | 5.5 s | 916 MB | 0.32 s | 11.0 s | 1576 MB |
| readr | 5.55 s | 5.7 s | 1325 MB | 1.43 s | 15.8 s | 1804 MB |
| vroom | 0.51 s | 6.3 s | 1152 MB | 4.05 s | 8.5 s | 990 MB |
| duckdb | 6.39 s | 6.5 s | 1035 MB | 2.44 s | 17.7 s | 1717 MB |
| basetable | 6.76 s | 6.9 s | 966 MB | 0.44 s | 15.1 s | 1584 MB |
| iotools | 7.65 s | 7.8 s | 932 MB | 2.06 s | 12.4 s | 1525 MB |
| zucsv | 8.74 s | 8.9 s | 753 MB | 2.96 s | 16.8 s | 1329 MB |

Three things to know when comparing:

- With `lazy = TRUE`, basetable returns sooner than readfast, because it puts off parsing
  numbers as well. It is slower once you use them.
- arrow and vroom do not keep the strings they make, so each further pass over the text of
  `strings.csv` costs them about 6 s and 8 s again. readfast keeps them, and its second pass
  takes 0.5 s. That is also why vroom needs less memory there.
- For JSON, yyjsonr was the fastest of the others: 2.4 s to read the NDJSON file, against
  0.15 s here, or 0.76 s with first use included.

Versions: arrow 26.0.1.1, basetable 1.4.6, glazelite 0.3.0, iotools 0.4-0.1, RcppSimdJson
0.1.17, readr 2.2.0, vroom 1.7.1, yyjsonr 0.1.22, zucsv 0.1.1. csvread and LaF need the
column types up front and were not timed. The scripts are `bench/others.R` and
`bench/others.sh`.

## Dates and unix times

Seconds to read 5 million rows with three columns of one kind and use every value once. Same
machine, 6 threads, median of three runs. The files have 165 to 405 MB.

| Written as | readfast | data.table | arrow | vroom | readr | duckdb |
|---|---:|---:|---:|---:|---:|---:|
| `2024-01-31` | 0.13 s | 0.16 s | 0.28 s | 0.78 s | 0.82 s | 1.13 s |
| `2024-01-31 12:30:00` | 0.15 s | 0.25 s | 0.38 s | 0.97 s | 1.05 s | 1.81 s |
| `2024-01-31 12:30:00.123456` | 0.17 s | 0.29 s | 0.44 s | 1.16 s | 1.22 s | 2.08 s |
| `2024-01-31T12:30:00.123Z` | 0.16 s | 0.26 s | 0.38 s | 1.16 s | 1.21 s | 1.99 s |
| `2024-01-31T12:30:00+02:00` | 0.16 s | 0.27 s | 0.38 s | 1.07 s | 1.10 s | 2.11 s |
| `1706704200` | 0.12 s | 0.13 s | 0.26 s | 1.31 s | 0.62 s | 0.95 s |
| `1706704200123` | 0.10 s | 0.19 s | 0.32 s | 1.38 s | 0.63 s | 1.05 s |
| `1706704200.123456` | 0.10 s | 0.12 s | 0.21 s | 1.46 s | 0.67 s | 1.06 s |

These are the readers that recognise dates. basetable, iotools and zucsv return them as text, so I left
them out. Peak memory grew by 101 to 159 MB with readfast and by 216 to 502 MB with
data.table, which comes closest in speed. All readers return unix times as numbers. The scripts are
`bench/dates_gen.R` and `bench/dates.sh`, and the results are in `bench/dates.csv`.

## Small files

Milliseconds per read of one small file with the columns of `mixed.csv`, and seconds to turn
1000 files of 1000 rows into one data frame and use every value once. Same machine, default
threads.

| Reader | 10 rows | 100 rows | 1000 rows | 10,000 rows | 1000 files, loop | 1000 files, one call |
|---|---:|---:|---:|---:|---:|---:|
| readfast | 0.08 | 0.13 | 0.31 | 1.04 | 1.02 s | 0.39 s |
| readfast, `lazy = FALSE` | | | | | 1.08 s | 0.30 s |
| basetable | 0.06 | 0.11 | 0.56 | 4.84 | 1.29 s | |
| zucsv | 0.08 | 0.13 | 0.61 | 5.50 | 1.39 s | |
| data.table | 0.25 | 0.42 | 0.63 | 2.32 | 1.41 s | |
| iotools | 0.29 | 0.34 | 0.64 | 3.86 | 1.69 s | |
| arrow | 2.37 | 2.34 | 2.50 | 4.00 | 3.39 s | 0.47 s |
| vroom | 1.38 | 1.58 | 1.66 | 2.63 | 3.66 s | 11.7 s |
| base R | 0.30 | 0.43 | 1.68 | 15.5 | 4.27 s | |
| readr | 1.56 | 1.77 | 3.38 | 7.07 | 6.19 s | 0.99 s |
| duckdb | 3.13 | 8.36 | 60.4 | 56.4 | 62.1 s | 1.42 s |

The loop is `rbindlist(lapply(files, reader))`. One call means the reader's own way to read
many files: `read_fast(files)`, `open_csv_dataset()` for arrow, `read_csv()` with a vector or a
pattern for readr, vroom and duckdb. An empty cell means that I know of no such way, or did not
time it. In a new R process, `read_fast(files)` made peak memory grow by 149 MB, arrow by 234 MB
and readr by 292 MB. The scripts are `bench/small_gen.R`,
`bench/small.R` and `bench/small.sh`.

## Lazy strings

R stores each distinct string as its own object, and only one thread can create them. For a
column where nearly every value differs, that step takes many times longer than reading the
file. So by default `read_fast()` leaves such columns as compact text and creates the R
strings when something first uses them. If you only filter on other columns, or take
`head()`, you never pay for the strings you did not touch. Taking 10,000 rows or more from such
a column gives another one with its own copy of the text, unless you do so many times.

This means part of the cost can come later. On the mixed file, reading takes 0.19 s with 6
threads and the first use of every value another 1.7 s.

If you will use every string, set `lazy = FALSE`. It makes the strings of all columns
together, so R collects garbage once instead of once per column. On `strings.csv` that takes
4.0 s including first use, against 6.0 s with the default.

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
