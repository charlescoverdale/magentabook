# Stops unless `x` is one number inside the limits. `above` and `below` leave
# the limit itself out; `from` and `to` include it.
check_number <- function(x, name, above = -Inf, below = Inf, from = -Inf, to = Inf,
                         whole = FALSE) {
  limits <- c(
    if (above > -Inf) paste("more than", above), if (from > -Inf) paste("at least", from),
    if (below < Inf) paste("less than", below), if (to < Inf) paste("at most", to)
  )
  kind <- if (whole) "one whole number" else "one number"
  ok <- is.numeric(x) && length(x) == 1L && is.finite(x) && x > above && x < below &&
    x >= from && x <= to && (!whole || x == round(x))
  if (!ok) {
    stop("`", name, "` must be ", paste(c(kind, limits), collapse = ", "), ".", call. = FALSE)
  }
  invisible(x)
}

# Stops unless `x` holds numbers and nothing is missing
check_numbers <- function(x, name) {
  if (!is.numeric(x) || !length(x) || !all(is.finite(x))) {
    stop("`", name, "` must be numbers, with none missing.", call. = FALSE)
  }
  invisible(x)
}

check_text <- function(x, name) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    stop("`", name, "` must be one piece of text.", call. = FALSE)
  }
  invisible(x)
}

read_table <- function(file) {
  utils::read.csv(system.file("extdata", file, package = "magentabook"))
}

# In full, with commas, to at least three significant figures
in_full <- function(x) {
  vapply(x, function(v) {
    if (is.na(v)) return("NA")
    digits <- if (abs(v) >= 100 || v == 0) 0 else 2 - floor(log10(abs(v)))
    out <- formatC(v, format = "f", digits = digits, big.mark = ",")
    if (digits > 0) sub("\\.?0+$", "", out) else out
  }, character(1))
}
