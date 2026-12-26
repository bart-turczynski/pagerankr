# The one way to sort pages by name.
#
# The language of a session decides how R sorts text: `B`, `a` in the C locale
# and `a`, `B` in an English one. So the same crawl would give tables, and
# through the order of the pages the last bits of scores, that differ between
# computers.

#' Order rows by name, in the order of the characters' code points.
#'
#' The order of the C locale, whatever the session's language. Names in Latin-1
#' and in UTF-8 are sorted by their text, not by their bytes.
#' @param ... As in `order()`: names, or keys of other types, such as
#'   `-.score_level(x)` or a time. The first one decides, the next ones where it
#'   ties. A factor counts as text.
#' @param na.last As in `order()`.
#' @noRd
.name_order <- function(..., na.last = TRUE) {
  keys <- lapply(list(...), function(key) {
    if (is.factor(key)) key <- as.character(key)
    if (is.character(key)) enc2utf8(key) else key
  })
  do.call(order, c(keys, list(na.last = na.last, method = "radix")))
}

#' Sort names as `.name_order()` does. Missing ones are dropped.
#' @noRd
.sort_names <- function(x) {
  x[.name_order(x, na.last = NA)]
}
