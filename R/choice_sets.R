#' Assemble link choices for each page impression
#'
#' Keep every eligible link shown, including those nobody clicked. Add an
#' outside option (exit) to every impression and flag exactly one selection.
#'
#' @param impressions A data frame with one row per page impression, including
#'   impressions without clicks. Supply a unique `impression_id`, the `source`
#'   page, the number of eligible links displayed (`n_shown`, a nonnegative
#'   whole number), and `clicked_link_id` (one displayed link ID or `NA` for a
#'   known absence of a click). Other columns are ignored.
#' @param links A data frame with one row per eligible link displayed,
#'   including the clicked link. Supply `impression_id` and a `link_id` unique
#'   within that impression. Use a separate ID for each placement, even when
#'   several links share a destination. Additional columns, such as `target`,
#'   position or placement, supply link features. Use atomic vectors that
#'   support missing values. Names `source`, `is_exit` and `selected` are
#'   reserved for the result.
#'
#' @details
#' Supply IDs and source pages as character strings. Blank strings are
#' invalid. IDs must match exactly. Each impression represents one decision.
#' Resolve multiple clicks and unknown outcomes before calling this function.
#' Exit means no eligible link was clicked, which need not mean the session
#' ended.
#'
#' Record `n_shown` independently at display time. A count mismatch, duplicate
#' link ID within an impression or click on an absent link raises an error.
#' Counts computed after dropping links nobody clicked cannot detect that
#' loss. The caller must guarantee complete impression coverage, accurate
#' click outcomes and the identities of all displayed links. Counts alone
#' cannot detect a substituted link or an impression missing from both inputs.
#'
#' @return A data frame in impression order, with links in input order and
#'   one exit row last in each set (the only row when `n_shown` is zero).
#'   Columns are `impression_id`, `source`, `link_id`, any link features,
#'   and logical flags `is_exit` and `selected`. Exit rows have missing link
#'   IDs and features. Only the clicked link or, for a no-click impression,
#'   the exit is selected.
#' @export
#' @examples
#' impressions <- data.frame(
#'   impression_id = c("i1", "i2"), source = "/home",
#'   n_shown = c(2, 1), clicked_link_id = c("body", NA)
#' )
#' links <- data.frame(
#'   impression_id = c("i1", "i1", "i2"),
#'   link_id = c("menu", "body", "menu"),
#'   target = c("/shop", "/shop", "/about"), position = c(1, 2, 1)
#' )
#' choice_sets(impressions, links)
choice_sets <- function(impressions, links) {
  .choice_columns(impressions, "impressions",
                  c("impression_id", "source", "n_shown", "clicked_link_id"))
  .choice_columns(links, "links", c("impression_id", "link_id"))
  features <- .choice_feature_names(links)
  group <- .choice_link_groups(impressions, links)
  .check_shown_counts(impressions$n_shown, group, nrow(impressions))
  selected <- .choice_selection(impressions, links, group)

  # Append one missing link per impression, then group stably with exits last.
  ids <- impressions$impression_id
  index <- c(group, seq_along(ids))
  rows <- c(seq_along(group), rep(NA_integer_, length(ids)))
  out <- as.data.frame(links)[rows, c("link_id", features), drop = FALSE]
  out$impression_id <- ids[index]
  out$source <- impressions$source[index]
  out$is_exit <- is.na(rows)
  out$selected <- selected
  columns <- c("impression_id", "source", "link_id", features,
               "is_exit", "selected")
  out <- out[order(index), columns, drop = FALSE]
  rownames(out) <- NULL
  out
}

.choice_feature_names <- function(links) {
  features <- setdiff(names(links), c("impression_id", "link_id"))
  if (any(features %in% c("source", "is_exit", "selected"))) {
    stop("Reserved link feature name: source, is_exit or selected.",
         call. = FALSE)
  }
  for (name in features) {
    x <- links[[name]]
    if (!is.atomic(x) || is.raw(x) || !is.null(dim(x))) {
      stop("Link features must be vectors supporting NA.", call. = FALSE)
    }
  }
  features
}

# The impression row each link belongs to, once all IDs are known to be sound.
.choice_link_groups <- function(impressions, links) {
  ids <- impressions$impression_id
  .choice_strings(ids, "impressions$impression_id")
  .choice_strings(impressions$source, "source")
  .choice_strings(links$impression_id, "links$impression_id")
  .choice_strings(links$link_id, "link_id")
  if (anyDuplicated(ids)) {
    stop("Duplicate impression_id in impressions.", call. = FALSE)
  }
  group <- match(links$impression_id, ids)
  if (anyNA(group)) {
    stop("Unknown impression_id in links.", call. = FALSE)
  }
  if (anyDuplicated(data.frame(group, link_id = links$link_id))) {
    stop("Duplicate link_id within an impression.", call. = FALSE)
  }
  group
}

.check_shown_counts <- function(counts, group, n) {
  if (!is.numeric(counts) || !is.null(dim(counts)) || anyNA(counts) ||
      any(counts != tabulate(group, n))) {
    stop("n_shown must match the number of links for each impression.",
         call. = FALSE)
  }
}

# Selection flags for every link in input order, then for every exit.
.choice_selection <- function(impressions, links, group) {
  clicked <- impressions$clicked_link_id
  if (is.logical(clicked) && is.null(dim(clicked)) && all(is.na(clicked))) {
    clicked <- as.character(clicked)
  }
  .choice_strings(clicked, "clicked_link_id", allow_na = TRUE)
  selected <- !is.na(clicked[group]) & links$link_id == clicked[group]
  if (!all(is.na(clicked) | seq_along(clicked) %in% group[selected])) {
    stop("Each clicked_link_id must be shown in its impression.", call. = FALSE)
  }
  c(selected, is.na(clicked))
}

.choice_columns <- function(x, arg, required) {
  if (!is.data.frame(x) || !.are_unique_names(names(x)) ||
      !all(required %in% names(x))) {
    stop(arg, " must be a data frame with unique column names including ",
         toString(required), ".", call. = FALSE)
  }
}

.choice_strings <- function(x, name, allow_na = FALSE) {
  if (!is.character(x) || !is.null(dim(x)) || (!allow_na && anyNA(x)) ||
      !all(nzchar(trimws(x)))) {
    stop(name, " must contain nonblank character strings.", call. = FALSE)
  }
}
