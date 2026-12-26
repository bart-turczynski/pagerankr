#' @title Report how stable a PageRank ranking is across damping factors
#' @description Sweeps [pagerank()] over several damping factors with
#'   [damping_sensitivity()], compares each ranking against the one at a
#'   reference value with [compare_pagerank()], and returns one summary row per
#'   damping factor. It answers the open question flagged in the "Damping
#'   factor" section of [pagerank()]: on *your* graph, how much does the ranking
#'   actually move with the damping factor?
#'
#' @details
#' A Spearman rank correlation near 1 across the whole grid means the choice of
#' damping factor is immaterial for this graph — the conventional `0.85` is as
#' good as any nearby value. A low correlation, or a top-\eqn{k} overlap well
#' below 1, flags a graph whose ranking really depends on the damping factor and
#' is worth investigating before trusting any single solve.
#'
#' This is a thin orchestration layer: it performs no PageRank math of its own,
#' delegating the solves to [damping_sensitivity()] and the rank-comparison
#' statistics to [compare_pagerank()]. The `reference` factor is always included
#' in the sweep (even if absent from `damping`) so it can serve as the
#' comparison baseline; its own row is a sanity anchor (`spearman_rho = 1`,
#' `mean_abs_delta = 0`, `top_k_overlap = 1`).
#'
#' @inheritParams damping_sensitivity
#' @param reference The baseline damping factor every other one is compared
#'   against. A single number strictly between 0 and 1, default `0.85`.
#'   Included in the sweep automatically if not already in `damping`.
#' @param top_k Size of the top-scoring set used for the `top_k_overlap`
#'   churn metric. Positive integer, default `10`.
#' @param ... Additional arguments forwarded to [damping_sensitivity()] and on
#'   to [pagerank()] (e.g. `redirects_df`, `weight_col`, `algo`, `prior_df`).
#'
#' @return A data frame with one row per damping factor (ascending), with
#'   columns:
#'   \describe{
#'     \item{`damping`}{The damping factor.}
#'     \item{`spearman_rho`}{Spearman rank correlation of this row's ranking
#'       against the reference, on their common nodes (`NA` if fewer than 3
#'       common nodes or either score vector is constant). The nonempty
#'       reference run is always compared with itself as 1.}
#'     \item{`mean_abs_delta`}{Mean absolute score difference vs the reference
#'       on common nodes.}
#'     \item{`top_k_overlap`}{Fraction in `[0, 1]` of the reference's top-`k`
#'       pages that are also in this row's top-`k` (1 = identical top set). The
#'       effective `k` shrinks to the node count on small graphs.}
#'     \item{`nodes_gained`, `nodes_lost`}{Nodes present at this damping
#'       factor but not the reference, and vice versa. Normally 0: the damping
#'       factor changes scores, not the node set.}
#'     \item{`algo`, `iters`, `iters_estimate`, `residual`, `tol`, `converged`,
#'       `n_nodes`}{The convergence metadata of each solve, carried over from
#'       [damping_sensitivity()].}
#'   }
#'
#'   The scores of every page at every damping factor, from
#'   [damping_sensitivity()], are attached as the `"sensitivity"` attribute, and
#'   the `reference` and `top_k` used are attached as same-named attributes.
#'
#' @seealso [damping_sensitivity()], [compare_pagerank()],
#'   [pagerank()] (the "Damping factor" section)
#' @export
#' @examples
#' edges <- data.frame(
#'   from = c("A", "B", "C", "A", "D"),
#'   to = c("B", "C", "A", "C", "A")
#' )
#' stab <- pagerank_stability(edges, clean_urls = FALSE)
#' print(stab)
#'
#' # Drill into the scores behind the summary.
#' head(attr(stab, "sensitivity"))
pagerank_stability <- function(edge_list_df,
                               damping = c(0.75, 0.80, 0.85, 0.90, 0.95),
                               reference = 0.85,
                               top_k = 10,
                               ...) {
  .check_stability_args(edge_list_df, reference, top_k)
  .check_pagerank_args(
    c("edge_list_df", "damping", ...names()), pagerank_stability
  )
  top_k <- as.integer(top_k)

  # The reference must be one of the solved values so it can serve as baseline.
  .ds_validate(edge_list_df, damping)
  values <- c(reference, damping)
  swept <- sort(values[!duplicated(signif(values, 15))])
  sens <- damping_sensitivity(edge_list_df, damping = swept, ...)
  out <- attr(sens, "convergence") # one row per damping factor, ascending

  ref_rows <- sens[sens$damping == reference, , drop = FALSE] # score-descending
  ref_frame <- data.frame(
    node_name = ref_rows$url,
    pagerank = ref_rows$score
  )

  out$spearman_rho <- NA_real_
  out$mean_abs_delta <- NA_real_
  out$top_k_overlap <- NA_real_
  out$nodes_gained <- NA_integer_
  out$nodes_lost <- NA_integer_

  for (i in seq_len(nrow(out))) {
    out <- .stability_fill_row(out, i, sens, ref_rows, ref_frame,
                               reference, top_k)
  }

  .finalize_stability_out(out, sens, reference, top_k)
}

#' Validate `pagerank_stability()` scalar arguments.
#'
#' Guards are delegated to sequential-`if` predicates (rather than `||`-chains)
#' so each check stays cheap for cyclomatic-complexity budgeting; validation
#' order and error text are preserved verbatim.
#' @return Invisibly `NULL`; called for its side effect of `stop()`ing.
#' @noRd
.check_stability_args <- function(edge_list_df, reference, top_k) {
  if (!is.data.frame(edge_list_df)) {
    stop("`edge_list_df` must be a data frame.", call. = FALSE)
  }
  if (!.is_valid_reference(reference)) {
    stop(
      "`reference` must be a single number strictly between 0 and 1.",
      call. = FALSE
    )
  }
  if (!.is_valid_top_k(top_k)) {
    stop("`top_k` must be a single positive integer.", call. = FALSE)
  }
  invisible(NULL)
}

#' Is `reference` a single number strictly in (0, 1)?
#'
#' Sequential guards (returning `FALSE` on the first failure) keep each test
#' cheap for cyclomatic complexity while preserving the original condition set.
#' @return `TRUE` if valid, `FALSE` otherwise.
#' @noRd
.is_valid_reference <- function(reference) {
  if (!is.numeric(reference)) return(FALSE)
  if (length(reference) != 1) return(FALSE)
  if (is.na(reference)) return(FALSE)
  if (reference <= 0) return(FALSE)
  if (reference >= 1) return(FALSE)
  TRUE
}

#' Is `top_k` a single positive number?
#'
#' Sequential guards keep each test cheap for cyclomatic complexity while
#' preserving the original condition set.
#' @return `TRUE` if valid, `FALSE` otherwise.
#' @noRd
.is_valid_top_k <- function(top_k) {
  if (!is.numeric(top_k)) return(FALSE)
  if (length(top_k) != 1) return(FALSE)
  if (!is.finite(top_k) || top_k > .Machine$integer.max) return(FALSE)
  if (top_k < 1) return(FALSE)
  TRUE
}

#' Fill the stability metrics for a single row (one damping factor).
#'
#' @return The `out` data frame with row `i` populated.
#' @noRd
.stability_fill_row <- function(out, i, sens, ref_rows, ref_frame,
                                reference, top_k) {
  a <- out$damping[i]
  rows_a <- sens[sens$damping == a, , drop = FALSE] # score-descending
  if (nrow(rows_a) == 0) return(out)

  k_eff <- min(top_k, nrow(ref_rows), nrow(rows_a))

  if (isTRUE(all.equal(a, reference))) {
    out$spearman_rho[i] <- 1
    out$mean_abs_delta[i] <- 0
    out$nodes_gained[i] <- 0L
    out$nodes_lost[i] <- 0L
    out$top_k_overlap[i] <- if (k_eff > 0) 1 else NA_real_
    return(out)
  }

  frame_a <- data.frame(
    node_name = rows_a$url,
    pagerank = rows_a$score
  )
  cmp <- attr(compare_pagerank(ref_frame, frame_a), "summary")
  out$spearman_rho[i] <- cmp$spearman_rho
  out$mean_abs_delta[i] <- cmp$mean_abs_delta
  out$nodes_gained[i] <- cmp$nodes_gained
  out$nodes_lost[i] <- cmp$nodes_lost

  out$top_k_overlap[i] <- .top_k_overlap(ref_rows$url, rows_a$url, top_k)
  out
}

#' Share of the first `k` pages of one ranking among the first `k` of another
#' @param a,b Page names, the highest score first.
#' @noRd
.top_k_overlap <- function(a, b, k) {
  k <- as.integer(min(k, length(a), length(b)))
  if (k == 0L) {
    return(NA_real_)
  }
  length(intersect(a[seq_len(k)], b[seq_len(k)])) / k
}

#' Reorder columns and attach the `pagerank_stability()` result attributes.
#'
#' @return The finalized stability data frame, one row per damping factor.
#' @noRd
.finalize_stability_out <- function(out, sens, reference, top_k) {
  # Lead with the stability metrics, then the convergence metadata.
  conv_cols <- c(
    "algo", "iters", "iters_estimate", "residual", "tol", "converged",
    "n_nodes"
  )
  out <- out[, c(
    "damping", "spearman_rho", "mean_abs_delta", "top_k_overlap",
    "nodes_gained", "nodes_lost", conv_cols
  ), drop = FALSE]
  row.names(out) <- NULL

  attr(sens, "convergence") <- NULL # lives on `out` now; avoid duplication
  attr(out, "sensitivity") <- sens
  attr(out, "reference") <- reference
  attr(out, "top_k") <- top_k
  out
}
