#' PageRank with page-specific exit probabilities
#'
#' Estimate the share of visits to each page in a discrete browsing model.
#' At page `i` the visitor starts a new session with probability
#' `exit_prob[i]`. Otherwise they follow an outgoing link in proportion to
#' its weight. A page without outgoing links always starts a new session.
#' Each new session starts from the same entrance distribution.
#'
#' @details
#' Supply processed edges, exit probabilities and entrances using the same
#' final page names. This function performs no URL cleaning or folding.
#' A common exit probability `q` gives the [compute_pagerank()] walk with
#' damping `1 - q` and the same prior. Scores count visits regardless of
#' time spent on a page.
#'
#' Power iteration starts at the entrance distribution. With zero exit
#' probabilities the walk may cycle or have multiple stationary distributions.
#' The residual measures how much one more step changes the returned scores.
#' A small residual does not establish uniqueness.
#'
#' @inheritParams compute_pagerank
#' @param exit_prob Named plain numeric vector of probabilities in `[0, 1]`.
#'   Name every vertex exactly once, including isolates and dangling pages.
#'   Use `numeric(0)` for an empty graph.
#' @param prior_df Optional entrance counts with columns `url` and `weight`,
#'   as returned by [ga4_entrance_teleport()]. Counts must be finite and
#'   nonnegative. [align_prior_to_vertices()] adds duplicate counts, ignores
#'   unmatched pages and warns before using uniform entrances if no positive
#'   count matches. The default `NULL` gives uniform entrances.
#' @param weight_col Optional numeric edge weight column. Weights must be
#'   finite and nonnegative with positive finite totals per source. By
#'   default each edge has equal weight, including parallel edges.
#' @param eps Positive finite tolerance for the full L1 residual.
#' @param niter Maximum number of power iterations, a positive integer.
#' @return A data frame with `node_name` and `pagerank` in graph order
#'   (explicit vertex order or first appearances in sources then targets).
#'   With a prior, `prior_weight` gives the entrance share. Nonempty results
#'   carry a [pagerank_convergence] attribute named `"convergence"` with
#'   `algo = "power"`. If the residual still exceeds `eps` after `niter`
#'   steps, the function warns and returns the last scores with
#'   `tol_met = FALSE`.
#' @export
#' @examples
#' links <- data.frame(from = c("A", "B"), to = c("B", "A"))
#' starts <- data.frame(url = "A", entrances = 10)
#' compute_exit_pagerank(links, c(B = 0.8, A = 0.2),
#'   prior_df = ga4_entrance_teleport(starts)
#' )
compute_exit_pagerank <- function(edge_list_df, exit_prob, vertices_df = NULL,
                                  prior_df = NULL, weight_col = NULL,
                                  from_col = "from", to_col = "to",
                                  vertex_col_name = "node_name",
                                  eps = 1e-12, niter = 1000L) {
  .compute_exit_walk(
    edge_list_df, exit_prob, vertices_df, prior_df, weight_col, from_col,
    to_col, vertex_col_name, eps, niter
  )
}

.compute_exit_walk <- function(edge_list_df, exit_prob, vertices_df, prior_df,
                               weight_col, from_col, to_col, vertex_col_name,
                               eps, niter, dwell_time = NULL) {
  niter <- .check_exit_iteration(eps, niter)
  .check_exit_graph_inputs(
    edge_list_df, vertices_df, weight_col, from_col, to_col, vertex_col_name
  )
  graph <- .build_pagerank_input(
    edge_list_df, vertices_df, vertex_col_name, from_col, to_col, weight_col,
    weight_expected_total = NULL, weight_tolerance = sqrt(.Machine$double.eps),
    weight_validation = "error", reverse = FALSE
  )
  nodes <- if (is.null(graph)) character() else igraph::V(graph)$name
  exits <- .align_exit_prob(exit_prob, nodes)
  if (!is.null(dwell_time)) dwell_time <- .align_dwell_time(dwell_time, nodes)
  entrance <- .exit_entrance_prior(prior_df, nodes)
  if (is.null(graph)) {
    return(.empty_pagerank_result("node_name", "pagerank"))
  }

  if (!is.null(dwell_time) && !is.null(prior_df) && nrow(prior_df) > 0) {
    index <- match(as.character(prior_df[["url"]]), nodes)
    .check_browse_underflow(entrance[index],
      !is.na(index) & prior_df[["weight"]] > 0
    )
  }
  fit <- .solve_exit_pagerank(graph, exits, entrance, eps, niter, dwell_time)
  out <- data.frame(node_name = nodes, pagerank = fit$scores)
  if (!is.null(dwell_time)) {
    out$browserank <- .residence_share(fit$scores, dwell_time)
  }
  if (!is.null(prior_df)) out$prior_weight <- entrance
  attr(out, "convergence") <- fit$convergence
  out
}

# Both solver controls are required here. Returns `niter` as an integer.
.check_exit_iteration <- function(eps, niter) {
  if (is.null(eps) || is.null(niter)) {
    stop("`eps` and `niter` must be supplied as numbers.", call. = FALSE)
  }
  .assert_positive_number_or_null(eps)
  .coerce_niter_or_null(niter)
}

.check_exit_graph_inputs <- function(edge_list_df, vertices_df, weight_col,
                                     from_col, to_col, vertex_col_name) {
  vew_check_col_name(from_col, "from_col")
  vew_check_col_name(to_col, "to_col")
  vew_check_col_name(vertex_col_name, "vertex_col_name")
  .validate_edge_df(edge_list_df, from_col, to_col)
  .validate_vertices_df(vertices_df, vertex_col_name)
  .validate_weight_col(weight_col, edge_list_df)
  if (!is.null(weight_col) && !is.null(dim(edge_list_df[[weight_col]]))) {
    stop("`weight_col` must select a numeric vector.", call. = FALSE)
  }
}

.align_exit_prob <- function(exit_prob, nodes) {
  if (is.object(exit_prob) || !.is_finite_vector(exit_prob) ||
      any(exit_prob < 0 | exit_prob > 1)) {
    stop("`exit_prob` must be a plain numeric vector with values in [0, 1].",
      call. = FALSE
    )
  }
  .order_by_vertex(exit_prob, nodes, "exit_prob")
}

# Values named by vertex, returned unnamed in graph order. A missing, extra
# or repeated vertex is an error, never a default.
.order_by_vertex <- function(x, nodes, arg) {
  keys <- names(x)
  if (length(x) != length(nodes) || !.are_unique_names(keys) ||
      !setequal(keys, nodes)) {
    stop("`", arg, "` must name every graph vertex exactly once.",
      call. = FALSE
    )
  }
  unname(x[nodes])
}

.exit_entrance_prior <- function(prior_df, nodes) {
  if (is.null(prior_df)) return(rep(1 / length(nodes), length(nodes)))
  .align_validate(prior_df, "url", "weight", 0)
  if (nrow(prior_df) > 0) {
    w <- prior_df[["weight"]]
    if (!.is_finite_vector(w) || any(w < 0) || !is.finite(sum(w))) {
      stop("`prior_df` must have finite nonnegative counts and a finite sum.",
        call. = FALSE
      )
    }
  }
  align_prior_to_vertices(nodes, prior_df)
}

# Long sequential sums can push the residual above eps even at stationarity.
# Precompute a tree of short sums once, then reuse it on every walk step.
.exit_group_sum <- function(index, n) {
  counts <- tabulate(index, nbins = n)
  if (any(counts > 32L)) {
    ord <- order(index, method = "radix")
    # Within each vertex, start a block on edges 1, 33, 65, ...
    first <- sequence(counts) %% 32L == 1L
    block <- cumsum(first)
    combine <- .exit_group_sum(index[ord[first]], n)
    return(function(x) {
      combine(rowsum(x[ord], block, reorder = FALSE)[, 1])
    })
  }
  vertices <- unique(index)
  function(x) {
    out <- numeric(n)
    if (length(index) > 0) {
      out[vertices] <- rowsum(x, index, reorder = FALSE)[, 1]
    }
    out
  }
}

# One step of the walk, as a function of the current visit shares. The edge
# probabilities are computed once here and reused on every step.
.exit_walk_step <- function(graph, exits, entrance, dwell_time) {
  edges <- igraph::as_edgelist(graph, names = FALSE)
  from <- edges[, 1]
  to <- edges[, 2]
  n <- length(exits)
  incoming <- .exit_group_sum(to, n)
  weights <- .effective_pagerank_weights(graph)
  totals <- .exit_group_sum(from, n)(weights)
  if (!all(is.finite(totals))) {
    stop("Outgoing weight totals must be finite.", call. = FALSE)
  }
  exits[totals == 0] <- 1
  follow <- (weights / totals[from]) * (1 - exits[from])
  if (!is.null(dwell_time)) {
    .check_browse_underflow(follow, weights > 0 & exits[from] < 1)
  }

  # Keep the reset separate so even a dense prior costs one vector per step.
  function(x) {
    reset <- x * exits
    starts <- sum(reset) * entrance
    traffic <- x[from] * follow
    if (!is.null(dwell_time)) {
      .check_browse_underflow(reset, x > 0 & exits > 0)
      .check_browse_underflow(starts, any(reset > 0) & entrance > 0)
      .check_browse_underflow(traffic, x[from] > 0 & follow > 0)
    }
    starts + incoming(traffic)
  }
}

.solve_exit_pagerank <- function(graph, exits, entrance, eps, niter,
                                 dwell_time = NULL) {
  step <- .exit_walk_step(graph, exits, entrance, dwell_time)
  candidate <- step(entrance)
  for (iter in seq_len(niter)) {
    scores <- candidate / sum(candidate)
    candidate <- step(scores)
    residual <- sum(abs(candidate - scores))
    tol_met <- residual <= eps
    if (!is.null(dwell_time) && (tol_met || iter == niter)) {
      dwell_residual <- .dwell_residual(scores, candidate, dwell_time)
      tol_met <- tol_met && dwell_residual <= eps
    }
    if (tol_met) break
  }
  if (!tol_met) {
    model <- if (is.null(dwell_time)) "Exit PageRank" else "BrowseRank"
    warning(model, " did not converge after ", niter, " iterations.",
      call. = FALSE
    )
  }
  convergence <- new_pagerank_convergence(
    algo = "power", iters = iter, residual = residual, tol = eps,
    tol_met = tol_met, eps = eps, niter = niter
  )
  if (!is.null(dwell_time)) {
    convergence$dwell_residual <- dwell_residual
  }
  list(scores = scores, convergence = convergence)
}
