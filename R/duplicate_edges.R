# Which of several links between two pages counts: the duplicate-edge policy
# shared by pagerank() and, through .prepare_link_graph(), hits() and salsa().
# Nothing here may depend on the row order of the edge list.

#' Match `duplicate_edge_policy`, refusing the removed `"aggregate"`.
#'
#' @param policy The argument as the caller's formal holds it.
#' @param weighted Whether link weights are in effect. They decide which
#'   policy the message names: `"aggregate"` added up weights, and counted
#'   repeated links without weights once.
#' @return `"collapse"` or `"count_instances"`.
#' @keywords internal
#' @noRd
.match_duplicate_edge_policy <- function(policy, weighted) {
  removed <- is.character(policy) && length(policy) == 1L &&
    policy %in% substring("aggregate", 1L, 1:9)
  if (removed) {
    stop(
      "`duplicate_edge_policy = \"aggregate\"` has been removed. Use ",
      if (weighted) {
        "\"count_instances\", which also adds up the weights of repeated links."
      } else {
        "\"collapse\", which counts repeated links once."
      },
      call. = FALSE
    )
  }
  match.arg(policy, c("collapse", "count_instances"))
}

#' Reduce repeated `from -> to` rows to the edges a policy scores.
#'
#' `"collapse"` keeps one row per pair, the strongest link (see
#' `.strongest_links_first()`). `"count_instances"` adds up the rows of a pair
#' and counts them in `__pr_instance_count__`, except that a pair holding
#' followed and nofollow links gives one row for each kind, so that nofollow
#' handling reaches the nofollow links only.
#'
#' @param weight_col,nofollow_col The weight and nofollow columns in effect,
#'   or `NULL`. Pass `nofollow_col = NULL` when nofollow links are followed.
#' @keywords internal
#' @noRd
.apply_duplicate_edge_policy <- function(edge_list_df, policy, self_loops,
                                         from_col, to_col, weight_col = NULL,
                                         nofollow_col = NULL) {
  keyed <- nrow(edge_list_df) > 0 &&
    all(c(from_col, to_col) %in% names(edge_list_df))
  nofollow <- if (keyed) .nofollow_flag(edge_list_df, nofollow_col)

  if (policy == "collapse") {
    if (keyed) {
      edge_list_df <- .strongest_links_first(
        edge_list_df, from_col, to_col, weight_col, nofollow
      )
    }
    return(get_unique_edges(
      edge_list_df = edge_list_df, self_loops = self_loops,
      from_col = from_col, to_col = to_col
    ))
  }

  if (!keyed) {
    return(aggregate_edges(
      edge_list_df = edge_list_df, self_loops = self_loops,
      from_col = from_col, to_col = to_col
    ))
  }
  edge_list_df[["__pr_instance_count__"]] <- 1L
  # A nofollow link next to a followed one of the same pair is summed apart.
  apart <- rep(FALSE, nrow(edge_list_df))
  if (!is.null(nofollow)) {
    edge_list_df[[nofollow_col]] <- nofollow
    pair <- .edge_pair_id(edge_list_df, from_col, to_col)
    apart <- nofollow & !is.na(pair) & pair %in% pair[!nofollow]
  }
  sum_rows <- function(rows) {
    aggregate_edges(
      edge_list_df = edge_list_df[rows, , drop = FALSE],
      self_loops = self_loops, from_col = from_col, to_col = to_col
    )
  }
  if (!any(apart)) {
    return(sum_rows(!apart))
  }
  rbind(sum_rows(!apart), sum_rows(apart))
}

#' Put the strongest link of each `from -> to` pair first.
#'
#' A followed link is stronger than a nofollow one; among links of one kind,
#' the highest weight wins and a missing weight comes last. The pairs keep the
#' order they first appear in, so [get_unique_edges()], which keeps the first
#' row of a pair, returns the same rows as before for pairs whose links agree.
#' @param nofollow Logical per row, or `NULL` when nofollow has no effect.
#' @return `edge_list_df` with its rows permuted.
#' @keywords internal
#' @noRd
.strongest_links_first <- function(edge_list_df, from_col, to_col,
                                   weight_col, nofollow) {
  if (is.null(weight_col) && is.null(nofollow)) {
    return(edge_list_df)
  }
  n <- nrow(edge_list_df)
  pair <- .edge_pair_id(edge_list_df, from_col, to_col)
  if (anyDuplicated(pair[!is.na(pair)]) == 0L) {
    return(edge_list_df)
  }
  if (is.null(nofollow)) nofollow <- rep(FALSE, n)
  weight <- if (is.null(weight_col)) rep(0, n) else edge_list_df[[weight_col]]
  first_seen <- match(pair, pair)
  # A non-numeric weight column is refused later, by the scoring core.
  if (!is.numeric(weight)) weight <- rep(0, n)
  edge_list_df[
    order(first_seen, nofollow, -weight, seq_len(n), na.last = TRUE), ,
    drop = FALSE
  ]
}

#' Number the `from -> to` pairs of an edge list.
#' @return A number per row, equal for rows of one pair, `NA` when an endpoint
#'   is missing.
#' @keywords internal
#' @noRd
.edge_pair_id <- function(edge_list_df, from_col, to_col) {
  from <- as.character(edge_list_df[[from_col]])
  to <- as.character(edge_list_df[[to_col]])
  # Doubles: the product can pass the integer range.
  id <- as.numeric(match(from, from)) * (length(to) + 1) + match(to, to)
  id[is.na(from) | is.na(to)] <- NA
  id
}

#' Which links are nofollow; a missing flag means followed.
#' @return A logical per row, or `NULL` without a usable nofollow column.
#' @keywords internal
#' @noRd
.nofollow_flag <- function(edge_list_df, nofollow_col) {
  if (is.null(nofollow_col) || !(nofollow_col %in% names(edge_list_df))) {
    return(NULL)
  }
  flag <- edge_list_df[[nofollow_col]]
  if (is.numeric(flag)) flag <- as.logical(flag)
  !is.na(flag) & flag
}
