#' @title Compare Two PageRank Results
#' @description Performs a full outer join on two PageRank result data frames
#'   and computes deltas, percentage changes, and rank changes for each node.
#'   Summary statistics are attached as an attribute.
#'
#' @param pr_a A data frame of PageRank results (model A / baseline).
#' @param pr_b A data frame of PageRank results (model B / comparison).
#' @param node_col Name of the node column present in both data frames.
#'   Default `"node_name"`.
#' @param pr_col Name of the PageRank value column present in both data frames.
#'   Default `"pagerank"`.
#' @param label_a Short label for model A (used in output column names).
#'   Default `"a"`.
#' @param label_b Short label for model B (used in output column names).
#'   Default `"b"`.
#'
#' @return A data frame with columns:
#'   \describe{
#'     \item{node_name}{Node identifier}
#'     \item{pagerank_a, pagerank_b}{PageRank scores from each model (`NA` when
#'       the node is absent from that model)}
#'     \item{delta}{`pagerank_b - pagerank_a`}
#'     \item{pct_change}{Percentage change from a to b (`NA` when a is `NA` or
#'       0)}
#'     \item{rank_a, rank_b}{Rank within each model, 1 for the highest score.
#'       Pages with equal scores share the best rank among them, and the next
#'       page's rank counts all of them, as in 1, 2, 2, 4. `NA` when the node
#'       is absent or its score is `NA`}
#'     \item{rank_delta}{`rank_a - rank_b` (positive = improved in b)}
#'   }
#'
#'   Scores the default solver cannot tell apart count as equal: neighbors in
#'   the order of scores that are within a billionth of each other, or of the
#'   average score of the model where they are below it. So a run of close
#'   neighbors shares one rank, and so can very small scores that do differ,
#'   such as those of pages far from every seed. `algo = "arpack"` with a loose
#'   `eps` leaves larger errors, which still rank pages apart. The score columns
#'   and `delta` keep every digit.
#'
#'   Rows are sorted by the size of `delta`, the largest change first, and by
#'   name where changes are equal. Here too a run of close neighbors counts as
#'   equal. So on a large site the many pages with the smallest changes, less
#'   than about a hundred-thousandth of the average score, can form one block
#'   sorted by name. Nodes that only one model scores come last.
#'
#'   Rows are joined by node, never by position. A node value repeated within
#'   either input is an error naming the first duplicate.
#'
#'   A `"summary"` attribute (named list) is attached with:
#'   \describe{
#'     \item{spearman_rho}{Spearman rank correlation on common nodes (both
#'       scores present)}
#'     \item{mean_abs_delta}{Mean of absolute delta on common nodes}
#'     \item{nodes_gained}{Count of nodes listed in b but not a}
#'     \item{nodes_lost}{Count of nodes listed in a but not b; a node listed
#'       with a `NA` score counts as present}
#'   }
#'
#' @export
#' @examples
#' pr_a <- data.frame(
#'   node_name = c("A", "B", "C"),
#'   pagerank = c(0.5, 0.3, 0.2)
#' )
#' pr_b <- data.frame(
#'   node_name = c("A", "B", "D"),
#'   pagerank = c(0.4, 0.35, 0.25)
#' )
#' result <- compare_pagerank(pr_a, pr_b)
#' print(result)
#' attr(result, "summary")
compare_pagerank <- function(pr_a, pr_b,
                             node_col = "node_name",
                             pr_col = "pagerank",
                             label_a = "a",
                             label_b = "b") {
  # --- Validation ---
  .validate_compare_pagerank_frames(pr_a, pr_b, node_col, pr_col)

  # --- Extract and Rank ---
  a <- data.frame(
    node = as.character(pr_a[[node_col]]),
    pr_a = as.numeric(pr_a[[pr_col]])
  )
  b <- data.frame(
    node = as.character(pr_b[[node_col]]),
    pr_b = as.numeric(pr_b[[pr_col]])
  )

  a$rank_a <- .score_rank(a$pr_a)
  b$rank_b <- .score_rank(b$pr_b)
  # Presence is tracked apart from the score, so a node listed with a NA
  # score is neither gained nor lost.
  a$in_a <- rep(TRUE, nrow(a))
  b$in_b <- rep(TRUE, nrow(b))

  # --- Full Outer Join ---
  nodes <- unique(c(a$node, b$node))
  a$node <- match(a$node, nodes)
  b$node <- match(b$node, nodes)
  merged <- merge(a, b, by = "node", all = TRUE)
  merged$node <- nodes[merged$node]
  merged <- merged[.name_order(merged$node), , drop = FALSE]
  merged$in_a <- !is.na(merged$in_a)
  merged$in_b <- !is.na(merged$in_b)

  # --- Compute Deltas ---
  merged$delta <- merged$pr_b - merged$pr_a
  merged$pct_change <- ifelse(
    is.na(merged$pr_a) | merged$pr_a == 0,
    NA_real_,
    (merged$pr_b - merged$pr_a) / merged$pr_a * 100
  )
  # rank_delta: positive = improved in b (lower rank number in b)
  merged$rank_delta <- merged$rank_a - merged$rank_b

  # --- Rename Columns + sort by absolute delta descending, then by name ---
  result <- .compare_pagerank_finalize(
    merged, node_col, pr_col, label_a, label_b
  )

  # --- Summary Statistics ---
  attr(result, "summary") <- .compare_pagerank_summary(merged)

  result
}

#' Validate the two input data frames and required columns for compare_pagerank
#' @keywords internal
#' @noRd
.validate_compare_pagerank_frames <- function(pr_a, pr_b, node_col, pr_col) {
  if (!is.data.frame(pr_a)) stop("`pr_a` must be a data frame.", call. = FALSE)
  if (!is.data.frame(pr_b)) stop("`pr_b` must be a data frame.", call. = FALSE)
  if (!(node_col %in% names(pr_a))) {
    stop("Column '", node_col, "' not found in `pr_a`.", call. = FALSE)
  }
  if (!(node_col %in% names(pr_b))) {
    stop("Column '", node_col, "' not found in `pr_b`.", call. = FALSE)
  }
  if (!(pr_col %in% names(pr_a))) {
    stop("Column '", pr_col, "' not found in `pr_a`.", call. = FALSE)
  }
  if (!(pr_col %in% names(pr_b))) {
    stop("Column '", pr_col, "' not found in `pr_b`.", call. = FALSE)
  }
  .check_unique_nodes(pr_a[[node_col]], "pr_a", node_col)
  .check_unique_nodes(pr_b[[node_col]], "pr_b", node_col)
  invisible(NULL)
}

#' Error on a duplicate node key: a by-node join would multiply its rows
#' @keywords internal
#' @noRd
.check_unique_nodes <- function(nodes, arg, node_col) {
  nodes <- as.character(nodes)
  dup <- nodes[duplicated(nodes)]
  if (anyNA(dup)) {
    stop("`", arg, "` has more than one missing (NA) '", node_col,
      "' value. Each node must appear once to be compared.",
      call. = FALSE
    )
  }
  if (length(dup) > 0) {
    stop("Duplicate '", node_col, "' value in `", arg, "`: '", dup[1],
      "'. Each node must appear once to be compared.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Rename the merged comparison columns and put the largest changes first
#'
#' Changes the solver's error may have told apart count as equal, and equal
#' ones are sorted by name. Nodes without a change come last.
#' @keywords internal
#' @noRd
.compare_pagerank_finalize <- function(merged, node_col, pr_col,
                                       label_a, label_b) {
  pr_col_a <- paste0(pr_col, "_", label_a)
  pr_col_b <- paste0(pr_col, "_", label_b)
  rank_col_a <- paste0("rank_", label_a)
  rank_col_b <- paste0("rank_", label_b)

  result <- data.frame(
    node = merged$node,
    pr_a_val = merged$pr_a,
    pr_b_val = merged$pr_b,
    delta = merged$delta,
    pct_change = merged$pct_change,
    rank_a_val = merged$rank_a,
    rank_b_val = merged$rank_b,
    rank_delta = merged$rank_delta
  )
  names(result) <- c(
    node_col, pr_col_a, pr_col_b, "delta", "pct_change",
    rank_col_a, rank_col_b, "rank_delta"
  )

  size <- pmax(.score_size(merged$pr_a), .score_size(merged$pr_b))
  change <- .score_level(abs(merged$delta), size)
  result <- result[.name_order(-change, merged$node), , drop = FALSE]
  row.names(result) <- NULL
  result
}

#' Compute the comparison summary statistics on the common (matched) nodes
#' @keywords internal
#' @noRd
.compare_pagerank_summary <- function(merged) {
  common_mask <- !is.na(merged$pr_a) & !is.na(merged$pr_b)
  common_a_ranks <- merged$rank_a[common_mask]
  common_b_ranks <- merged$rank_b[common_mask]

  spearman_rho <- if (sum(common_mask) >= 3) {
    # cor() warns when sd is zero (e.g. all ranks identical); return NA directly
    if (stats::sd(common_a_ranks) == 0 || stats::sd(common_b_ranks) == 0) {
      NA_real_
    } else {
      stats::cor(common_a_ranks, common_b_ranks, method = "spearman")
    }
  } else {
    NA_real_
  }
  mean_abs_delta <- if (sum(common_mask) > 0) {
    mean(abs(merged$delta[common_mask]), na.rm = TRUE)
  } else {
    NA_real_
  }
  nodes_gained <- sum(!merged$in_a & merged$in_b)
  nodes_lost <- sum(merged$in_a & !merged$in_b)

  list(
    spearman_rho = spearman_rho,
    mean_abs_delta = mean_abs_delta,
    nodes_gained = nodes_gained,
    nodes_lost = nodes_lost
  )
}
