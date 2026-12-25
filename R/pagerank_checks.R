#' Validate the arguments passed to pagerank().
#'
#' Front-loads all of `pagerank()`'s argument checks (type / length / range,
#' required columns, and the reverse-mode compatibility guards). Errors carry
#' `call. = FALSE`, so their messages are identical to when the checks lived
#' inline. Returns `invisible(NULL)`; called purely for its side effect of
#' erroring on invalid input. `nofollow_action` is expected already
#' `match.arg()`-normalized by the caller.
#' @keywords internal
#' @noRd
.validate_pagerank_args <- function(
  edge_list_df,
  redirects_df,
  canonicals_df,
  clean_urls,
  rurl_params,
  drop_isolates_flag,
  reverse,
  damping,
  weight_col,
  nofollow_col,
  nofollow_action,
  indexability_df,
  status_df,
  prior_df,
  prior_rules
) {
  .validate_graph_inputs(
    edge_list_df, redirects_df, canonicals_df, clean_urls, rurl_params,
    drop_isolates_flag
  )
  .assert_flag(reverse, "reverse", allow_na = FALSE)
  .assert_unit_interval(damping, "damping", "numeric value")

  .validate_reverse_guards(
    reverse,
    indexability_df,
    nofollow_col,
    nofollow_action,
    status_df
  )

  .assert_col_or_null(weight_col, "weight_col", edge_list_df)
  .assert_col_or_null(nofollow_col, "nofollow_col", edge_list_df)
  .validate_nofollow_values(nofollow_col, edge_list_df)
  .require_columns(
    indexability_df, "indexability_df", c("url", "indexability_status")
  )
  .require_columns(status_df, "status_df", c("url", "status_code"))
  .validate_prior_df(prior_df, prior_rules$weight_col)

  invisible(NULL)
}

#' Error unless `x` is a single logical value (NA allowed unless `allow_na`).
#' @keywords internal
#' @noRd
.assert_flag <- function(x, name, allow_na = TRUE) {
  if (!is.logical(x) || length(x) != 1 || (!allow_na && is.na(x))) {
    stop("`", name, "` must be a single logical value.", call. = FALSE)
  }
  invisible(NULL)
}

#' Error unless `x` is NULL or a data frame.
#' @keywords internal
#' @noRd
.assert_df_or_null <- function(x, name) {
  if (!is.null(x) && !is.data.frame(x)) {
    stop("`", name, "` must be a data frame or NULL.", call. = FALSE)
  }
  invisible(NULL)
}

#' Error unless `x` is a single number in `[0, 1]`. `word` tunes the message
#' ("numeric value" for `damping`, "number" for `uniform_share`).
#' @keywords internal
#' @noRd
.assert_unit_interval <- function(x, name, word) {
  # Sequential checks (rather than one `||` chain) keep the short-circuit order
  # and message identical while staying low-complexity.
  bad <- function() {
    stop(
      "`",
      name,
      "` must be a single ",
      word,
      " between 0 and 1.",
      call. = FALSE
    )
  }
  if (!is.numeric(x)) {
    bad()
  }
  if (length(x) != 1) {
    bad()
  }
  if (is.na(x)) {
    bad()
  }
  if (x < 0) {
    bad()
  }
  if (x > 1) {
    bad()
  }
  invisible(NULL)
}

#' Error unless `x` is NULL or a single character string naming a column present
#' in `edge_list_df` (the latter only when the frame has rows).
#' @keywords internal
#' @noRd
.assert_col_or_null <- function(x, name, edge_list_df) {
  if (is.null(x)) {
    return(invisible(NULL))
  }
  if (!is.character(x) || length(x) != 1) {
    stop(
      "`",
      name,
      "` must be a single character string or NULL.",
      call. = FALSE
    )
  }
  if (nrow(edge_list_df) > 0 && !(x %in% names(edge_list_df))) {
    stop(
      "`", name, "` '", x, "' not found in `edge_list_df`. It has ",
      .shown_columns(edge_list_df), ".",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Stop unless a table is a data frame with its standard columns.
#'
#' `NULL` passes, and so does a table without rows. The message names the
#' columns found, as the cause is usually a table with other headers.
#' @param name The argument that takes the table.
#' @param cols The columns the table must have, by name or by number.
#' @param fix What the caller can do about it.
#' @keywords internal
#' @noRd
.require_columns <- function(df, name, cols, fix = "Rename yours.") {
  .assert_df_or_null(df, name)
  if (!.df_has_rows(df) || .has_columns(df, cols)) {
    return(invisible(NULL))
  }
  stop(
    "`", name, "` must have the column", if (length(cols) > 1L) "s", " ",
    paste0("`", cols, "`", collapse = " and "), ". It has ",
    .shown_columns(df), ". ", fix,
    call. = FALSE
  )
}

#' Whether a table has the columns, each given by name or by number.
#' @keywords internal
#' @noRd
.has_columns <- function(df, cols) {
  all(vapply(cols, function(col) {
    all(col %in% if (is.numeric(col)) seq_along(df) else names(df))
  }, logical(1)))
}

#' The column names of a table, for a message.
#' @keywords internal
#' @noRd
.shown_columns <- function(df) {
  found <- names(df)
  if (length(found) == 0L) {
    return("no columns")
  }
  toString(c(
    paste0("`", utils::head(found, 10L), "`"),
    if (length(found) > 10L) "..."
  ))
}

#' Error unless the nofollow column is logical or numeric.
#'
#' Text such as "nofollow" or "TRUE" cannot be read as a flag.
#' @keywords internal
#' @noRd
.validate_nofollow_values <- function(nofollow_col, edge_list_df) {
  if (is.null(nofollow_col)) {
    return(invisible(NULL))
  }
  flag <- edge_list_df[[nofollow_col]]
  if (nrow(edge_list_df) == 0 || is.logical(flag) || is.numeric(flag)) {
    return(invisible(NULL))
  }
  example <- as.character(flag)
  example <- example[!is.na(example)]
  stop(
    "`nofollow_col` '",
    nofollow_col,
    "' must be TRUE/FALSE or 0/1. It is a ",
    class(flag)[1L],
    " column",
    if (length(example) > 0) {
      paste0(" with values such as \"", example[1L], "\"")
    },
    ".",
    call. = FALSE
  )
}

#' CheiRank compatibility guards.
#'
#' Reversal transposes only the link graph. Features whose semantics depend on
#' the *direction of authority flow* do not transpose cleanly and are rejected
#' rather than silently producing misleading scores:
#'   * nofollow "evaporate": the sink device models the SOURCE wasting its
#'     outgoing budget (a forward concept); reversed, the sink would inject rank
#'     instead. Use "drop" (the correct CheiRank treatment: a nofollowed link
#'     funnels no authority outward) or "keep".
#'   * indexability: noindex and robots-blocked both route the page's outgoing
#'     budget to the waste sink, encoding forward crawl/index behavior with no
#'     meaningful transpose.
#' Direction-agnostic features (cleaning, redirect folding, dedup, weights,
#' domain/host filtering, TIPR prior) remain fully supported under reverse.
#' @keywords internal
#' @noRd
.validate_reverse_guards <- function(
  reverse,
  indexability_df,
  nofollow_col,
  nofollow_action,
  status_df = NULL
) {
  if (!isTRUE(reverse)) {
    return(invisible(NULL))
  }
  if (!is.null(indexability_df) && nrow(indexability_df) > 0) {
    stop(
      "`indexability_df` is not supported with `reverse = TRUE`: noindex ",
      "and robots.txt handling encode forward crawl semantics that do not ",
      "transpose. Drop `indexability_df` or set `reverse = FALSE`.",
      call. = FALSE
    )
  }
  if (!is.null(status_df) && nrow(status_df) > 0) {
    stop(
      "`status_df` is not supported with `reverse = TRUE`: a response-dead ",
      "page collecting authority it cannot pass on encodes forward crawl ",
      "semantics that do not transpose. Drop `status_df` or set ",
      "`reverse = FALSE`.",
      call. = FALSE
    )
  }
  if (!is.null(nofollow_col) && nofollow_action == "evaporate") {
    stop(
      "`nofollow_action = \"evaporate\"` is not supported with ",
      "`reverse = TRUE`: the evaporation sink models a source wasting its ",
      "outgoing budget and does not transpose. Use `nofollow_action = ",
      "\"drop\"` (a nofollowed link funnels no authority outward) or ",
      "\"keep\", or set `reverse = FALSE`.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Validate the TIPR `prior_df` and its columns.
#' @keywords internal
#' @noRd
.validate_prior_df <- function(prior_df, prior_weight_col) {
  .require_columns(prior_df, "prior_df", "url")
  if (!.df_has_rows(prior_df)) {
    return(invisible(NULL))
  }
  if (!(prior_weight_col %in% names(prior_df))) {
    stop(
      "`prior_df` has no column `", prior_weight_col, "` for the weights. ",
      "It has ", .shown_columns(prior_df), ". Name yours in ",
      "`prior_rules = prior_rules(weight_col = )`.",
      call. = FALSE
    )
  }
  if (!is.numeric(prior_df[[prior_weight_col]])) {
    stop(
      "The column `", prior_weight_col, "` of `prior_df` must be numeric.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' TRUE when `df` is a non-NULL data frame with at least one row.
#' @keywords internal
#' @noRd
.df_has_rows <- function(df) {
  !is.null(df) && nrow(df) > 0
}
