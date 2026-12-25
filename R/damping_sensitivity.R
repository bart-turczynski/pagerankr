#' @title Sweep PageRank across a range of damping factors
#' @description Runs [pagerank()] at each damping factor \eqn{\alpha} in
#'   `alphas` and returns a tidy data frame of per-URL scores alongside the
#'   convergence metadata for each solve. This makes the sensitivity of the
#'   ranking to \eqn{\alpha} directly inspectable on *your* graph, rather than
#'   relying on the field default of `0.85` (see the "Damping factor" section of
#'   [pagerank()] for why that default is only an empirical convention).
#'
#' @details
#' The helper is the empirical companion to the closed-form
#' \eqn{\alpha}-derivative analysis of Boldi, Santini & Vigna (\emph{PageRank as
#' a Function of the Damping Factor}, WWW 2005): instead of differentiating the
#' PageRank vector with respect to \eqn{\alpha} analytically, it samples the
#' vector at a grid of \eqn{\alpha} values so you can see how much each page's
#' score (and the overall ranking) actually moves. Pair it with
#' [compare_pagerank()] to quantify the rank churn between any two \eqn{\alpha}
#' values.
#'
#' Each row also carries the convergence metadata for that \eqn{\alpha}'s solve.
#' The empirical `iters` count is only reported by the ARPACK solver; under the
#' default PRPACK direct solver it is `NA` (PRPACK exposes no iteration count).
#' To populate it, forward `algo = "arpack"` (or an `eps` / `niter` control)
#' through `...`. The solver-independent `iters_estimate` column is always
#' populated: it is the power-iteration rule of thumb
#' \eqn{\lceil \log_{10}(\tau) / \log_{10}(\alpha) \rceil} (Langville & Meyer,
#' 2004) at the convergence tolerance \eqn{\tau}, and shows how the required
#' iteration count climbs as \eqn{\alpha} approaches 1 regardless of solver.
#'
#' @param edge_list_df A data frame with one row per link, in the columns
#'   `from` and `to`, passed to every [pagerank()] call.
#' @param alphas Numeric vector of damping factors to sweep, each strictly
#'   between 0 and 1. Default `c(0.75, 0.80, 0.85, 0.90, 0.95)`. Duplicate
#'   values are dropped.
#' @param ... Additional arguments forwarded to [pagerank()] (e.g.
#'   `redirects_df`, `weight_col`, `algo`, `eps`, `niter`, `prior_df`). Passing
#'   `damping` here is an error, since `alphas` is what drives the damping
#'   factor.
#'
#' @return A tidy data frame with one row per (URL, \eqn{\alpha}) pair, sorted
#'   by `alpha` ascending then `score` descending, with columns:
#'   \describe{
#'     \item{`url`}{Node / page identifier.}
#'     \item{`alpha`}{The damping factor used for this solve.}
#'     \item{`score`}{The page's PageRank score at this `alpha`.}
#'     \item{`iters`}{Iterations the solver used (ARPACK only; `NA` under
#'       PRPACK).}
#'     \item{`iters_estimate`}{Power-iteration iteration-count estimate at the
#'       convergence tolerance (solver-independent).}
#'     \item{`residual`}{Post-hoc L1 residual \eqn{\|G x - x\|_1} of the solve.}
#'     \item{`converged`}{Whether the residual met the tolerance.}
#'   }
#'
#'   A `"convergence"` attribute is attached: a compact one-row-per-`alpha` data
#'   frame (`alpha`, `algo`, `iters`, `iters_estimate`, `residual`, `tol`,
#'   `converged`, `n_nodes`) summarizing each solve.
#'
#' @seealso [pagerank()] (the "Damping factor" section), [pagerank_convergence],
#'   [compare_pagerank()], [pagerank_grid()]
#' @export
#' @examples
#' edges <- data.frame(
#'   from = c("A", "B", "C", "A", "D"),
#'   to = c("B", "C", "A", "C", "A")
#' )
#' sens <- damping_sensitivity(edges, clean_urls = FALSE)
#' print(sens)
#' attr(sens, "convergence")
#'
#' # Populate the empirical iteration count by using the ARPACK solver.
#' sens_ar <- suppressMessages(
#'   damping_sensitivity(edges, algo = "arpack", clean_urls = FALSE)
#' )
#' attr(sens_ar, "convergence")
damping_sensitivity <- function(edge_list_df,
                                alphas = c(0.75, 0.80, 0.85, 0.90, 0.95),
                                ...) {
  .ds_validate(edge_list_df, alphas, ...names())
  .check_pagerank_args(
    c("edge_list_df", "damping", ...names()), damping_sensitivity,
    c(damping = "alphas")
  )
  dots <- list(...)

  # Sweep in ascending order so both the result and the summary attribute are
  # ordered by alpha (documented contract); duplicates collapse to one solve.
  alphas <- sort(unique(alphas))

  empty_cols <- c(
    "url", "alpha", "score", "iters", "iters_estimate", "residual", "converged"
  )

  per_alpha <- vector("list", length(alphas))
  summary_rows <- vector("list", length(alphas))
  once <- .show_notes_once()
  sweep <- once(.ds_prepare_sweep(edge_list_df, alphas, dots))

  for (i in seq_along(alphas)) {
    alpha <- alphas[i]
    if (is.null(sweep)) {
      res <- once(
        do.call(pagerank, c(list(edge_list_df, damping = alpha), dots))
      )
    } else {
      sweep$prepared$damping <- alpha
      res <- once(do.call(.pagerank_score(sweep$prepared), sweep$solver))
      if (!sweep$reuse) sweep <- NULL
    }
    meta <- .ds_conv_meta(attr(res, "convergence"), alpha)
    per_alpha[[i]] <- .ds_per_alpha_df(res, alpha, meta)
    summary_rows[[i]] <- .ds_summary_df(alpha, meta, nrow(res))
  }

  result <- .ds_assemble(per_alpha, empty_cols)
  attr(result, "convergence") <- do.call(rbind, summary_rows)
  result
}

# Only exact, named options with known destinations can skip pagerank()'s
# argument matching. Leave presets, custom weighting policies, unevaluated
# calls and unfamiliar options to the public wrapper on every iteration.
.ds_prepare_sweep <- function(edges, alphas, dots) {
  if (length(alphas) == 1L || is.object(alphas)) return(NULL)
  policy <- c(
    "clean_urls", "self_loops", "duplicate_edge_policy",
    "drop_isolates_flag", "reverse", "weight_col", "prior_df",
    "prior_rules", "status_df", "nofollow_col"
  )
  solver <- c("algo", "eps", "niter", "vids", "directed", "weights")
  keys <- names(dots)
  if (length(keys) != length(dots) || anyDuplicated(keys)) return(NULL)
  if (!all(keys %in% c(policy, solver))) return(NULL)
  if (!all(vapply(c(list(edges), dots), .ds_plain_input, logical(1)))) {
    return(NULL)
  }

  # A warning or message from preparation belongs to each call. Let it
  # through for the first alpha and prepare independently thereafter.
  sweep <- new.env(parent = emptyenv())
  sweep$reuse <- TRUE
  disable <- function(cnd) sweep$reuse <- FALSE
  sweep$solver <- dots[keys %in% solver]
  sweep$prepared <- withCallingHandlers(
    .ds_prepare(edges, alphas[1L], dots[keys %in% policy]),
    warning = disable, message = disable
  )
  sweep
}

.ds_plain_input <- function(x) {
  if (identical(class(x), "data.frame")) {
    return(all(vapply(x, function(col) !is.object(col) && is.atomic(col),
                      logical(1))))
  }
  # Settings are plain values that their own function checked.
  is.null(x) || (!is.object(x) && is.atomic(x)) || inherits(x, "prior_rules")
}

# Read the public defaults before overlaying the fixed sweep arguments.
# The only vector defaults are match.arg choices. No supported option can
# select a placement preset or conflict with an explicit weight column.
.ds_prepare <- function(edges, alpha, policy) {
  defaults <- as.list(formals(pagerank))
  defaults[c("edge_list_df", "...", "algo", "eps", "niter")] <- NULL
  defaults <- lapply(defaults, eval, envir = baseenv())
  args <- defaults
  args[names(policy)] <- policy
  # Matched here for its message on a removed choice, as pagerank() does.
  args$duplicate_edge_policy <- .match_duplicate_edge_policy(
    args$duplicate_edge_policy, weighted = !is.null(args$weight_col)
  )
  for (key in names(defaults)[lengths(defaults) > 1L]) {
    args[[key]] <- match.arg(args[[key]], defaults[[key]])
  }
  args$fold_rules <- .resolve_fold_rules(args$fold_rules)
  args$link_weights <- .resolve_link_weights(args$link_weights)
  args$prior_rules <- .resolve_prior_rules(args$prior_rules, args$prior_df)
  args$edge_list_df <- edges
  args$damping <- alpha
  checks <- names(formals(.validate_pagerank_args))
  do.call(.validate_pagerank_args, args[checks])
  do.call(.pagerank_prepare, args)
}

#' Validate `damping_sensitivity()` inputs
#'
#' Runs the argument guards in their documented order, preserving the exact
#' error-message text pinned by the test suite. `||`-chains are split into
#' sequential `if` statements (same order, same text) to keep complexity low.
#'
#' @param edge_list_df Candidate edge-list data frame.
#' @param alphas Candidate numeric vector of damping factors.
#' @param dot_names The names in `...`, checked for a stray `damping`.
#' @return Invisibly `NULL`; called for its side effect of erroring on bad
#'   input.
#' @noRd
.ds_validate <- function(edge_list_df, alphas, dot_names) {
  if (!is.data.frame(edge_list_df)) {
    stop("`edge_list_df` must be a data frame.", call. = FALSE)
  }
  if (!is.numeric(alphas)) {
    stop(
      "`alphas` must be a non-empty numeric vector with no missing values.",
      call. = FALSE
    )
  }
  if (length(alphas) == 0) {
    stop(
      "`alphas` must be a non-empty numeric vector with no missing values.",
      call. = FALSE
    )
  }
  if (anyNA(alphas)) {
    stop(
      "`alphas` must be a non-empty numeric vector with no missing values.",
      call. = FALSE
    )
  }
  if (any(alphas <= 0 | alphas >= 1)) {
    stop(
      "`alphas` must lie strictly between 0 and 1.",
      call. = FALSE
    )
  }
  if ("damping" %in% dot_names) {
    stop(
      "Do not pass `damping` to `damping_sensitivity()`; `alphas` drives the ",
      "damping factor.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Extract convergence metadata for one solve
#'
#' The convergence attribute is absent for empty graphs (no nodes scored), so
#' each field falls back to a typed `NA`.
#'
#' @param conv The `"convergence"` attribute from a [pagerank()] result, or
#'   `NULL`.
#' @param alpha The damping factor used for this solve.
#' @return A named list of the per-solve metadata fields.
#' @noRd
.ds_conv_meta <- function(conv, alpha) {
  tol <- if (is.null(conv)) NA_real_ else conv$tol
  iters <- if (is.null(conv)) NA_integer_ else conv$iters
  residual <- if (is.null(conv)) NA_real_ else conv$residual
  converged <- if (is.null(conv)) NA else conv$tol_met
  algo <- if (is.null(conv)) NA_character_ else conv$algo
  iters_estimate <- if (is.na(tol)) {
    NA_real_
  } else {
    ceiling(log10(tol) / log10(alpha))
  }
  list(
    tol = tol, iters = iters, residual = residual,
    converged = converged, algo = algo, iters_estimate = iters_estimate
  )
}

#' Build the per-URL rows for one solve
#'
#' @param res A [pagerank()] result data frame.
#' @param alpha The damping factor used for this solve.
#' @param meta The per-solve metadata list from `.ds_conv_meta()`.
#' @return A data frame of per-URL rows sorted by score descending then node,
#'   or `NULL` when the solve scored no nodes.
#' @noRd
.ds_per_alpha_df <- function(res, alpha, meta) {
  if (nrow(res) == 0) {
    return(NULL)
  }
  node_col <- names(res)[1]
  value_col <- names(res)[2]
  ord <- order(-res[[value_col]], res[[node_col]])
  data.frame(
    url = as.character(res[[node_col]])[ord],
    alpha = alpha,
    score = as.numeric(res[[value_col]])[ord],
    iters = meta$iters,
    iters_estimate = meta$iters_estimate,
    residual = meta$residual,
    converged = meta$converged
  )
}

#' Build the one-row summary for one solve
#'
#' @param alpha The damping factor used for this solve.
#' @param meta The per-solve metadata list from `.ds_conv_meta()`.
#' @param n_nodes Number of nodes scored by this solve.
#' @return A one-row data frame for the `"convergence"` summary attribute.
#' @noRd
.ds_summary_df <- function(alpha, meta, n_nodes) {
  data.frame(
    alpha = alpha,
    algo = meta$algo,
    iters = meta$iters,
    iters_estimate = meta$iters_estimate,
    residual = meta$residual,
    tol = meta$tol,
    converged = meta$converged,
    n_nodes = n_nodes
  )
}

#' Assemble the per-URL result data frame
#'
#' @param per_alpha List of per-solve data frames (some possibly `NULL`).
#' @param empty_cols Column order for the zero-row fallback frame.
#' @return The row-bound tidy result, or a typed zero-row frame when nothing was
#'   scored.
#' @noRd
.ds_assemble <- function(per_alpha, empty_cols) {
  per_alpha <- per_alpha[!vapply(per_alpha, is.null, logical(1))]
  if (length(per_alpha) > 0) {
    out <- do.call(rbind, per_alpha)
    row.names(out) <- NULL
    return(out)
  }
  empty <- data.frame(
    url = character(0), alpha = numeric(0), score = numeric(0),
    iters = integer(0), iters_estimate = numeric(0),
    residual = numeric(0), converged = logical(0)
  )
  empty[, empty_cols, drop = FALSE]
}
