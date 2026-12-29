csv <- function(...) charToRaw(paste0(..., collapse = ""))
rf <- function(text, ...) read_fast(csv(text), ...)
simd <- function(on = NULL) .Call(readfast:::C_rf_simd, on)

# Runs code with tiny chunks as well, so that rows, quotes and numbers cross chunk borders,
# with and without SIMD, and on one and several threads.
everywhere <- function(code) {
  code <- substitute(code)
  env <- parent.frame()
  was <- simd()
  on.exit({ simd(TRUE); options(readfast.chunk = NULL, readfast.threads = NULL) })
  for (s in c(TRUE, FALSE)) for (chunk in c(64L, 192L, 131072L)) for (th in c(1L, 2L)) {
    simd(s)
    options(readfast.chunk = chunk, readfast.threads = th)
    withr_info <- paste0("simd=", s, " chunk=", chunk, " threads=", th)
    tryCatch(eval(code, env), error = function(e) stop(withr_info, ": ", conditionMessage(e), call. = FALSE))
  }
}

# Runs code with strings made in row order, and grouped by place in R's string table.
both_orders <- function(code) {
  code <- substitute(code)
  env <- parent.frame()
  many <- function(n) .Call(readfast:::C_rf_many, n)
  was <- many(1e15)
  on.exit(many(was))
  eval(code, env)
  many(1)
  eval(code, env)
}
