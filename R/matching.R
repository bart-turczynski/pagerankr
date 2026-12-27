# How this package looks up text. `match()`, `%in%`, `setdiff()` and
# `intersect()` anywhere in R/ are the functions below, not those of base R.
# They give what base R documents, and keep a missing value apart from a page
# called "NA" on every version of R that the package supports.
#
# Functions of base R that look up text themselves don't come here: factor(),
# and with it split(), tapply(), table() and ave(), and merge(). Give them the
# numbers that `match()` returns, not names of pages.

#' Look up values as `base::match()` does.
#'
#' Missing text is looked up apart from the rest: it matches missing text only.
#' @noRd
match <- function(x, table, nomatch = NA_integer_, incomparables = NULL) {
  if (is.factor(x)) x <- as.character(x)
  if (is.factor(table)) table <- as.character(table)
  by_text <- .is_text(x) && .is_text(table) && (anyNA(x) || anyNA(table))
  if (!by_text || !(is.null(incomparables) || identical(incomparables, NA))) {
    return(base::match(x, table, nomatch, incomparables))
  }
  given <- !is.na(x)
  listed <- which(!is.na(table))
  at <- rep.int(NA_integer_, length(x))
  at[given] <- listed[base::match(x[given], table[listed])]
  if (is.null(incomparables)) {
    at[!given] <- which(is.na(table))[1L]
  }
  at[is.na(at)] <- as.integer(nomatch)[1L]
  at
}

#' Whether a vector is text, or a column without any value.
#' @noRd
.is_text <- function(x) {
  is.character(x) || (is.logical(x) && all(is.na(x)))
}

#' @noRd
`%in%` <- function(x, table) {
  match(x, table, nomatch = 0L) > 0L
}

#' @noRd
setdiff <- function(x, y) {
  if (!is.character(x)) {
    return(base::setdiff(x, y))
  }
  x <- unique(as.vector(x))
  x[!x %in% y]
}

#' @noRd
intersect <- function(x, y) {
  if (!is.character(x) || !is.character(y)) {
    return(base::intersect(x, y))
  }
  x <- unique(as.vector(x))
  x[x %in% y]
}

#' Which links are also in another table of links.
#'
#' Compares numbers from `match()`, since joined names say less than the two
#' names do. A missing end matches a missing end only.
#' @param x,table Data frames with `from` and `to`.
#' @return A logical per row of `x`.
#' @noRd
.pairs_in <- function(x, table) {
  from <- unique(as.character(table$from))
  to <- unique(as.character(table$to))
  # Doubles: the product can pass the integer range.
  pair <- function(links) {
    as.numeric(match(links$from, from)) * (length(to) + 1) +
      match(links$to, to)
  }
  # NA for a link with an end that the table doesn't have.
  pair(x) %in% pair(table)
}
