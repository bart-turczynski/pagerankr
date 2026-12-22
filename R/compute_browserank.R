#' BrowseRank with page-specific dwell times
#'
#' Estimate the fraction of browsing time spent on each page. The visitor
#' waits an independent exponential time with the given page mean, then
#' follows a link or starts a new session as in [compute_exit_pagerank()].
#' A return to the same page starts a fresh visit. Restarts take no time.
#'
#' @details
#' Use final vertex names throughout. No URL cleaning or folding is done.
#' With visit transition matrix `P` and mean times `t`, the continuous-time
#' generator is `diag(1 / t) %*% (P - I)`. The stationary time shares are
#' proportional to the stationary visit shares times `t`. Changing the
#' unit of time leaves scores unchanged. Equal times recover the discrete
#' walk. With equal exit probabilities `q` as well, the transition matrix
#' matches weighted [compute_pagerank()] with damping `1 - q` and the same
#' entrances. At zero exit probability its default PRPACK solver can
#' return `NaN` even when the visit walk has a unique stationary solution.
#'
#' Power iteration starts at the entrance distribution. Zero exits can
#' allow cycles or multiple stationary distributions in the visit walk.
#' For visits `x` and one further step `y`, `residual` is `sum(abs(y - x))`.
#' To account for changes that could reach a long visit later, set
#' `m = pmax(x, y)` and `s = sum(m * t) / max(t)`. The additional
#' `dwell_residual` sums `abs(y - x) / pmax(m, s)` over visited pages.
#' This checks each change relative to the page's visit share or, for
#' very rare pages, its potential impact at the longest mean time.
#' Convergence requires both residuals to meet `eps`.
#' A small residual establishes neither uniqueness nor a general error bound.
#' Use plain numeric edge and entrance weights and unambiguous column names.
#' If a positive probability rounds to zero during normalization or the
#' visit walk, the solver stops with an underflow error.
#'
#' @inheritParams compute_exit_pagerank
#' @param dwell_time Named plain numeric vector of positive finite mean
#'   times per visit in one common unit. Name each vertex exactly once,
#'   including isolates and dangling pages. Use `numeric(0)` for no pages.
#' @param eps Positive finite tolerance for both residual checks.
#' @return A data frame in graph order (explicit vertices or first appearance
#'   in sources then targets) with `node_name`, `visit_share`, `browserank`
#'   (time share) and, when supplied for a nonempty graph, `prior_weight`
#'   (entrance share). Nonempty results have a [pagerank_convergence]
#'   attribute named `"convergence"`. If iteration reaches `niter` without
#'   meeting `eps`, the function warns and returns the last estimates with
#'   `tol_met = FALSE`.
#' @export
#' @examples
#' links <- data.frame(from = c("A", "B"), to = c("B", "A"))
#' # Equally frequent visits, but B accounts for three quarters of the time.
#' compute_browserank(links, c(A = 0.2, B = 0.2), c(B = 30, A = 10))
compute_browserank <- function(edge_list_df, exit_prob, dwell_time,
                               vertices_df = NULL, prior_df = NULL,
                               weight_col = NULL, from_col = "from",
                               to_col = "to", vertex_col_name = "node_name",
                               eps = 1e-12, niter = 1000L) {
  if (is.null(dwell_time)) {
    stop("`dwell_time` must be a named numeric vector.", call. = FALSE)
  }
  if (!is.null(weight_col)) vew_check_col_name(weight_col, "weight_col")
  .check_browse_columns(edge_list_df, c(from_col, to_col, weight_col),
    weight_col
  )
  .check_browse_columns(prior_df, c("url", "weight"), "weight")
  .check_browse_columns(vertices_df, vertex_col_name, NULL)

  out <- .compute_exit_walk(
    edge_list_df, exit_prob, vertices_df, prior_df, weight_col, from_col,
    to_col, vertex_col_name, eps, niter, dwell_time
  )
  names(out)[2] <- "visit_share"
  if (nrow(out) == 0) out$browserank <- numeric()
  out
}

.check_browse_columns <- function(df, cols, weight) {
  if (!is.data.frame(df)) return(invisible(NULL))
  selected <- names(df) %in% cols
  if (anyDuplicated(cols) || anyDuplicated(names(df)[selected])) {
    stop("Selected columns must have distinct names.", call. = FALSE)
  }
  if (!is.null(weight) && is.object(df[[weight]])) {
    stop("Supply plain numeric weights in `", weight, "`.", call. = FALSE)
  }
}

.align_dwell_time <- function(dwell_time, nodes) {
  if (is.object(dwell_time) || !is.numeric(dwell_time) ||
      !is.null(dim(dwell_time)) || !all(is.finite(dwell_time)) ||
      any(dwell_time <= 0)) {
    stop("`dwell_time` must contain plain positive finite numeric means.",
      call. = FALSE
    )
  }
  keys <- names(dwell_time)
  if (length(dwell_time) != length(nodes) || anyDuplicated(keys) ||
      anyNA(keys) || !all(nzchar(keys)) || !setequal(keys, nodes)) {
    stop("`dwell_time` must name every graph vertex exactly once.",
      call. = FALSE
    )
  }
  unname(dwell_time[nodes])
}

.residence_share <- function(visits, dwell_time) {
  # Scale the products in log space. Even the longest dwell can have
  # zero visits, and direct multiplication can underflow on every page.
  mass <- log(visits) + log(dwell_time)
  scaled <- exp(mass - max(mass))
  scaled / sum(scaled)
}

.dwell_residual <- function(x, y, dwell_time) {
  peak <- pmax(x, y)
  keep <- peak > 0
  # A change on a short visit can flow into a long one several steps later.
  # Scale before summing. If the floor underflows, positive peaks still
  # give a finite relative change, including for newly reached pages.
  floor_share <- sum(peak * (dwell_time / max(dwell_time)))
  sum(abs(y[keep] - x[keep]) / pmax(peak[keep], floor_share))
}

.check_browse_underflow <- function(probability, positive) {
  if (any(probability == 0 & positive)) {
    stop("BrowseRank probability underflow in the visit walk.", call. = FALSE)
  }
}
