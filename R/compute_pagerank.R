#' @title Compute PageRank using igraph
#' @description Builds a graph from a processed edge list and computes PageRank
#'   scores using `igraph::page_rank()`.
#'
#' @param edge_list_df A data frame representing the processed edge list,
#'   typically with columns "from" and "to" (or as specified by `from_col`,
#'   `to_col`).
#'   It should contain only edges to be included in the graph. NAs in these
#'   columns will be omitted before graph construction.
#' @param vertices_df An optional single-column data frame of node names to
#'   define
#'   the set of vertices for the graph. If `NULL` (default), all unique non-NA
#'   nodes
#'   present in `edge_list_df` (after NA removal from edges) are used.
#'   The column name is specified by `vertex_col_name`.
#' @param damping The damping factor for PageRank. A single number in `[0, 1]`,
#'   default `0.85`. `NA`, `NaN` and the infinities are rejected, and so is `1`
#'   unless `algo` is `"arpack"`.
#' @param algo The solver. `"auto"` (default) takes the one that suits the size
#'   of the graph and the damping. `"prpack"` and `"arpack"` name one of
#'   igraph's. On a large graph `"prpack"` can run forever, without a message
#'   and without a way to interrupt it, all the more with a damping near 1.
#'   Only `"arpack"` honors `eps` and `niter`, so naming either one switches to
#'   it. See [pagerank_convergence] for all three.
#' @param eps Optional convergence tolerance (L1, the ARPACK `options$tol`).
#'   When supplied, the solver switches to `"arpack"` and iterates until the
#'   residual is at or below `eps`. A single finite positive number, or `NULL`
#'   (default) to use the solver's own default.
#' @param niter Optional maximum iteration count (the ARPACK `options$maxiter`).
#'   When supplied, the solver switches to `"arpack"`. A single whole number
#'   from `1` to `.Machine$integer.max`, or `NULL` (default) to use the
#'   solver's own default. A fractional value is an error rather than being
#'   truncated. As a rule of thumb, power-iteration PageRank needs about
#'   `log10(eps) / log10(damping)` iterations, so raise `niter` when you raise
#'   `damping` toward 1.
#' @param from_col Name of the source node column in `edge_list_df`. Default
#'   "from".
#' @param to_col Name of the target node column in `edge_list_df`. Default "to".
#' @param vertex_col_name Name of the column in `vertices_df` containing node
#'   names.
#'   Default "node_name".
#' @param reverse Logical. If `TRUE`, edge orientation is flipped before the
#'   graph is built. This computes CheiRank, a measure of outflow centrality.
#'   Vertices, weights, and the teleport prior are unaffected by the flip.
#'   Default `FALSE`. See [cheirank()] for the higher-level wrapper and
#'   [pagerank()] for restrictions on direction-sensitive features.
#' @param weight_col Optional name of a numeric column in `edge_list_df`
#'   containing
#'   edge weights. Higher weights make edges more likely to be followed in the
#'   random surfer model. If `NULL` (default), all edges have equal weight
#'   (unweighted PageRank).
#' @param weight_validation How invalid edge weights are handled when
#'   `weight_col` is supplied: `"error"` (default), `"warning"`, or `"none"`.
#'   Validation covers negative and non-finite values plus sources whose
#'   outgoing weights are all zero. With `reverse = TRUE`, the source of a link
#'   is the page in its `to` column. [pagerank()] checks each link it scores
#'   before it combines repeated ones, and none of the links it adds itself.
#'   See [validate_edge_weights()].
#' @param weight_expected_total Optional expected per-source weight total.
#'   Leave `NULL` (default) for ordinary raw edge weights. Set to `1` when
#'   `weight_col` contains pre-normalized transition probabilities.
#' @param weight_tolerance Non-negative tolerance used with
#'   `weight_expected_total`.
#' @param pr_node_col Name for the node column in the output PageRank data
#'   frame. Default "node_name".
#' @param pr_value_col Name for the PageRank value column in the output data
#'   frame. Default "pagerank".
#' @param prior_df Optional per-URL external-authority prior (TIPR). When
#'   supplied, a personalization/teleport vector is built via
#'   [align_prior_to_vertices()] from the final vertex set and passed to
#'   `igraph::page_rank(personalized = )`. The prior URLs must already share the
#'   vertex namespace (canonicalized + redirect-folded); [pagerank()] handles
#'   that. Default `NULL` (uniform teleport).
#' @param prior_url_col,prior_weight_col Column names in `prior_df`. Defaults
#'   `"url"` / `"weight"`.
#' @param prior_transform,prior_uniform_share,prior_exclude_nodes,prior_verbose
#'   Passed to [align_prior_to_vertices()] as `transform`, `uniform_share`,
#'   `exclude_nodes`, `verbose`. See that function for semantics. When
#'   `prior_df` is `NULL`, `prior_exclude_nodes` still applies: the teleport is
#'   uniform over the vertices it does not name (empty vector => plain uniform
#'   teleport).
#' @param ... Additional arguments passed to `igraph::page_rank()`. With
#'   `vids`, the full graph is scored and the selected scores are returned
#'   in `vids` order, without rescaling; the `"convergence"` residual
#'   covers the full vector and the walk set by `directed`, `weights` and
#'   `personalized`, abbreviated or not. Any other name is an error.
#'
#' @return A data frame with two columns: one for node names (named by
#'   `pr_node_col`)
#'   and one for their PageRank scores (named by `pr_value_col`), which sum to 1
#'   for non-empty graphs. Returns an empty data frame with correct column names
#'   if the graph is empty or has no nodes after processing.
#'
#'   For non-empty graphs the result carries a `"convergence"` attribute (a
#'   [pagerank_convergence] object) recording the solver used, iterations (when
#'   the solver exposes them), and the post-hoc L1 residual of the returned
#'   vector. Retrieve it with `attr(result, "convergence")`.
#' @export
#' @examples
#' edges <- data.frame(
#'   from = c("A", "B", "C"), to = c("B", "C", "A")
#' )
#' pr_results <- compute_pagerank(edges)
#' print(pr_results)
#' if (nrow(pr_results) > 0) sum(pr_results$pagerank)
#'
#' # With specified vertices (e.g., from drop_isolates)
#' vertices <- data.frame(
#'   node_name = c("A", "B", "C", "D")
#' ) # D is an isolate
#' pr_results_isolates_kept <- compute_pagerank(edges, vertices_df = vertices)
#' print(pr_results_isolates_kept)
#' if (nrow(pr_results_isolates_kept) > 0) {
#'   sum(pr_results_isolates_kept$pagerank)
#' }
#'
#' # Single node graph with self-loop
#' single_node_edges <- data.frame(
#'   from = "A", to = "A"
#' )
#' compute_pagerank(single_node_edges)
#'
#' # Single node, no edges, defined by vertices_df
#' single_node_no_loop <- data.frame(
#'   from = character(0), to = character(0)
#' )
#' compute_pagerank(
#'   single_node_no_loop,
#'   vertices_df = data.frame(node_name = "A")
#' )
#'
#' # Empty graph (no edges, no vertices defined)
#' empty_edges <- data.frame(
#'   from = character(), to = character()
#' )
#' compute_pagerank(empty_edges)
#'
#' # Edges with NAs (these edges will be dropped)
#' edges_with_na <- data.frame(
#'   from = c("A", NA, "C"), to = c("B", "D", NA)
#' )
#' compute_pagerank(edges_with_na) # Should only process A->B
#' compute_pagerank(
#'   edges_with_na,
#'   vertices_df = data.frame(node_name = c("A", "B", "C", "D"))
#' )
compute_pagerank <- function(edge_list_df,
                             vertices_df = NULL,
                             damping = 0.85,
                             algo = c("auto", "prpack", "arpack"),
                             eps = NULL,
                             niter = NULL,
                             from_col = "from",
                             to_col = "to",
                             vertex_col_name = "node_name",
                             reverse = FALSE,
                             weight_col = NULL,
                             weight_validation = c("error", "warning", "none"),
                             weight_expected_total = NULL,
                             weight_tolerance = sqrt(.Machine$double.eps),
                             pr_node_col = "node_name",
                             pr_value_col = "pagerank",
                             prior_df = NULL,
                             prior_url_col = "url",
                             prior_weight_col = "weight",
                             prior_transform = "none",
                             prior_uniform_share = 0,
                             prior_exclude_nodes = character(0),
                             prior_verbose = TRUE,
                             ...) {
  .check_unknown_args(
    ...names(), .igraph_pagerank_free_args,
    suggest = names(formals(compute_pagerank))
  )
  weight_validation <- .match_choice(weight_validation)
  algo <- .match_choice(algo)

  # --- Convergence-control validation and solver selection ---
  # `eps` / `niter` are friendly aliases for the ARPACK options$tol /
  # options$maxiter; supplying either switches to ARPACK. See
  # .validate_and_select_solver.
  .cc <- .validate_and_select_solver(eps, niter, algo)
  eps <- .cc$eps
  niter <- .cc$niter
  algo <- .cc$algo

  # --- Input validation (see .validate_compute_pagerank_args) ---
  .validate_compute_pagerank_args(
    edge_list_df, vertices_df, damping, reverse, pr_node_col,
    pr_value_col, weight_col, from_col, to_col, vertex_col_name
  )
  .refuse_damping_of_one(damping, algo)

  empty_pr_result <- .empty_pagerank_result(pr_node_col, pr_value_col)

  # --- Build the graph to score (NULL => empty result) ---
  current_graph <- .build_pagerank_input(
    edge_list_df, vertices_df, vertex_col_name, from_col, to_col,
    weight_col, weight_expected_total, weight_tolerance,
    weight_validation, reverse
  )
  if (is.null(current_graph)) {
    return(empty_pr_result)
  }

  # --- Personalization, PageRank, formatting, convergence attribute ---
  .finalize_pagerank(
    ...,
    graph = current_graph, algo = algo, damping = damping, eps = eps,
    niter = niter, pr_node_col = pr_node_col, pr_value_col = pr_value_col,
    empty_pr_result = empty_pr_result, prior_df = prior_df,
    prior_url_col = prior_url_col, prior_weight_col = prior_weight_col,
    prior_transform = prior_transform,
    prior_uniform_share = prior_uniform_share,
    prior_exclude_nodes = prior_exclude_nodes, prior_verbose = prior_verbose,
    keep_all_scores = isTRUE(attr(edge_list_df, "prepared"))
  )
}

#' Build the empty (zero-row) PageRank result data frame.
#'
#' @keywords internal
#' @noRd
.empty_pagerank_result <- function(pr_node_col, pr_value_col) {
  empty_pr_result <- stats::setNames(
    data.frame(matrix(ncol = 2, nrow = 0)),
    c(pr_node_col, pr_value_col)
  )
  # Ensure columns of empty result are character and numeric respectively
  empty_pr_result[[pr_node_col]] <- character(0)
  empty_pr_result[[pr_value_col]] <- numeric(0)
  empty_pr_result
}

#' Resolve vertices + edges and build the igraph object to score, also for
#' [compute_hits()] and [compute_salsa()].
#'
#' Returns the graph, or `NULL` when the result should be the empty data frame
#' (no valid edges and no defined nodes, or an empty / vertex-less graph).
#' @keywords internal
#' @noRd
.build_pagerank_input <- function(edge_list_df, vertices_df, vertex_col_name,
                                  from_col, to_col, weight_col = NULL,
                                  weight_expected_total = NULL,
                                  weight_tolerance = sqrt(.Machine$double.eps),
                                  weight_validation = "error",
                                  reverse = FALSE) {
  defined_nodes <- .compute_defined_nodes(vertices_df, vertex_col_name)

  # --- Prepare edges (remove NAs, extract aligned weight vector) ---
  .pe <- .prepare_graph_edges(
    edge_list_df = edge_list_df,
    from_col = from_col,
    to_col = to_col,
    weight_col = weight_col,
    weight_expected_total = weight_expected_total,
    weight_tolerance = weight_tolerance,
    weight_validation = weight_validation,
    reverse = reverse
  )
  valid_edges_df <- .pe$valid_edges_df
  weight_vector <- .pe$weight_vector

  # If no valid edges and no defined nodes, the result is an empty graph.
  if (nrow(valid_edges_df) == 0 && is.null(defined_nodes)) {
    return(NULL)
  }
  current_graph <- .build_pagerank_graph(
    valid_edges_df = valid_edges_df,
    defined_nodes = defined_nodes,
    weight_vector = weight_vector,
    reverse = reverse,
    from_col = from_col,
    to_col = to_col
  )
  # NULL (unreachable safeguard) or a vertex-less graph => empty result.
  if (is.null(current_graph) || igraph::vcount(current_graph) == 0) {
    return(NULL)
  }
  current_graph
}

#' Run PageRank on a built graph and assemble the formatted result.
#'
#' Solve, diagnose, format: builds the teleport/personalization vector, runs
#' the solver on the full graph, projects `vids`, and (unless the output is
#' empty, in which case `empty_pr_result` is returned) computes the
#' `"convergence"` diagnostic of the full vector before formatting the
#' requested scores and attaching it. Call it with every
#' argument but `...` named, so that no name in `...` can match one of them.
#' @param keep_all_scores Whether to attach the scores of every vertex as
#'   `"all_scores"` when `vids` selects some.
#' @keywords internal
#' @noRd
.finalize_pagerank <- function(graph, algo, damping, eps, niter,
                               pr_node_col, pr_value_col, empty_pr_result,
                               prior_df, prior_url_col, prior_weight_col,
                               prior_transform, prior_uniform_share,
                               prior_exclude_nodes, prior_verbose,
                               keep_all_scores, ...) {
  personalized_vec <- .compute_personalization(
    graph, prior_df, prior_url_col, prior_weight_col,
    prior_transform, prior_uniform_share, prior_exclude_nodes, prior_verbose
  )

  # Read the walk from `...` once, matched as igraph matches it. `vids` is
  # held back so igraph scores the full graph: the residual needs the full
  # vector, and the selection is projected afterwards without
  # renormalization. Everything else reaches igraph; the residual uses the
  # same `directed`, `personalized` and `weights`.
  walk <- .read_pagerank_walk(
    ..., personalized_taken = !is.null(personalized_vec)
  )
  if (is.null(walk)) {
    return(empty_pr_result)
  }
  # igraph checks a `vids` selection in two steps: names, NA and whole
  # numbers before it solves, the vertex range after its other checks.
  vid_index <- NULL
  if (walk$has_vids) {
    vid_index <- .pagerank_vids_step(.resolve_pagerank_vids(graph, walk$vids))
    if (is.null(vid_index)) {
      return(empty_pr_result)
    }
  }
  # Forward every `...` element but `vids` and the empty ones to igraph as
  # the promise it is (`..k`), so igraph forces it as it would have. Each
  # goes under the igraph argument it fills, as dropping `vids` would shift
  # the positional ones. When igraph would reject the call, all of `...`
  # goes under the names it was given, so igraph raises its own error.
  if (walk$matched) {
    keep <- setdiff(which(!walk$empty), walk$vids_at)
    forwarded <- lapply(sprintf("..%d", keep), as.name)
    names(forwarded) <- walk$canonical[keep]
  } else {
    forwarded <- lapply(sprintf("..%d", seq_along(walk$empty)), as.name)
    forwarded[walk$empty] <- list(quote(expr = ))
    names(forwarded) <- walk$names
  }
  solve <- function(algo, restarts = niter) {
    eval(as.call(c(
      list(quote(.run_page_rank)), forwarded,
      alist(
        graph = graph, algo = algo, damping = damping,
        personalized_vec = personalized_vec, eps = eps, niter = restarts
      )
    )))
  }
  teleport <- personalized_vec
  if (walk$has_personalized) teleport <- walk$personalized
  solution <- if (algo == "auto") {
    .solve_by_default(solve, graph, walk, teleport, damping)
  } else {
    list(output = solve(algo), algo = algo)
  }
  pr_igraph_output <- solution$output
  full_vector <- pr_igraph_output$vector

  # Project only a solved vector: a failed solve has warned already.
  if (!is.null(vid_index) && length(full_vector) > 0) {
    vid_index <- .pagerank_vids_step(
      .check_pagerank_vid_range(vid_index, length(full_vector))
    )
    pr_igraph_output$vector <- full_vector[vid_index]
  }

  # A NULL output (page_rank or the vids selection errored) or an empty
  # score vector cannot be formatted; return the empty result.
  if (.is_empty_pagerank_output(pr_igraph_output)) {
    return(empty_pr_result)
  }

  # Diagnose the full solution on the walk igraph scored, then format the
  # requested vertices: the residual never sees the `vids` projection.
  convergence <- .build_convergence_attr(
    graph, full_vector, solution$algo, damping, teleport,
    eps, niter, pr_igraph_output$options,
    directed = walk$directed, weights = walk$weights, rounds = solution$iters
  )
  .stop_on_wrong_arpack(full_vector, convergence, damping)

  pagerank_df <- .format_pagerank_output(
    pr_igraph_output, pr_node_col, pr_value_col, personalized_vec, graph,
    attach_prior_weight = !is.null(prior_df)
  )
  attr(pagerank_df, "convergence") <- convergence
  # `pagerank()` accounts for the scores that `vids` leaves out.
  if (keep_all_scores && walk$has_vids) {
    attr(pagerank_df, "all_scores") <- full_vector
  }

  pagerank_df
}

#' Stop when ARPACK's answer is no probability vector.
#'
#' On some graphs ARPACK gives a vector for another eigenvalue than 1 and
#' reports success. Such a vector sums to 0, so scaling it to a sum of 1 gives
#' scores up to 1e15, negative ones among them. The answer is refused when it
#' is not finite, or when a score is negative or the residual large by more
#' than 100 times the tolerance. A tolerance is counted as at least 1.5e-8,
#' far above rounding noise.
#' @param x The full score vector.
#' @param convergence From `.build_convergence_attr()`.
#' @keywords internal
#' @noRd
.stop_on_wrong_arpack <- function(x, convergence, damping) {
  if (convergence$algo != "arpack") {
    return(invisible(NULL))
  }
  limit <- 100 * max(convergence$tol, sqrt(.Machine$double.eps))
  # A loose `eps` must not pass a clearly negative score.
  is_wrong <- !all(is.finite(x)) || min(x) < -min(limit, 1e-3) ||
    convergence$residual > limit
  if (is_wrong) {
    shown <- function(value) format(value, digits = 3)
    stop(
      "The ARPACK solver found no valid scores for this graph: they run from ",
      shown(min(x)), " to ", shown(max(x)), ", with a residual of ",
      shown(convergence$residual), ". Use the default solver",
      if (damping == 1) " and a `damping` below 1",
      ": leave out `algo`, `eps` and `niter`, as `eps` and `niter` select ",
      "ARPACK too.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Read the walk settings from the `...` forwarded to `igraph::page_rank()`.
#'
#' Names in `...` are matched to `igraph::page_rank()`'s arguments as R
#' matches them in the call `.run_page_rank()` makes (exact, then partial,
#' then by position), so `dir = FALSE` or `vid = "B"` mean what they mean
#' to igraph. Values are forced in igraph's order (`vids`, `directed`,
#' `personalized`, `weights`); an error while forcing one gives the
#' "igraph::page_rank computation failed" warning and `NULL`, as an error
#' inside igraph does. When igraph would reject the arguments (unused,
#' ambiguous or repeated), `matched` is `FALSE`, nothing is forced, and the
#' caller forwards all of `...` so igraph raises its own error. An empty
#' element (`directed = `) takes its place in the matching but is otherwise
#' absent, so igraph uses the argument's default.
#' @param personalized_taken `TRUE` when `.run_page_rank()` passes its own
#'   `personalized`. It follows `...` so that no `...` name can match it.
#' @return A list with `matched`, `names` (the `...` names), `canonical`
#'   (the igraph argument each element fills, when matched), `empty` (which
#'   elements are empty), `has_vids`, `vids_at` (the position of `vids` in
#'   `...`), `vids`, `directed` (as given, default `TRUE`),
#'   `has_personalized`, `personalized` and `weights` (default `NULL`); or
#'   `NULL` after the warning.
#' @keywords internal
#' @noRd
.read_pagerank_walk <- function(..., personalized_taken) {
  exprs <- as.list(substitute(list(...)))[-1]
  empty <- vapply(exprs, identical, logical(1), quote(expr = ))
  walk <- list(
    matched = FALSE, names = names(exprs), canonical = NULL, empty = empty,
    has_vids = FALSE, vids_at = integer(0), vids = NULL, directed = TRUE,
    has_personalized = FALSE, personalized = NULL, weights = NULL
  )
  canonical <- .match_pagerank_dots(
    walk$names, ...length(), personalized_taken
  )
  if (is.null(canonical)) {
    return(walk)
  }
  walk$matched <- TRUE
  walk$canonical <- canonical
  walk$vids_at <- which(canonical == "vids" & !empty)
  walk$has_vids <- length(walk$vids_at) > 0
  # An empty `personalized` leaves `walk$personalized` NULL, the uniform
  # teleport igraph then uses.
  walk$has_personalized <- "personalized" %in% canonical
  tryCatch(
    {
      for (arg in c("vids", "directed", "personalized", "weights")) {
        k <- match(arg, canonical)
        if (!is.na(k) && !empty[k]) walk[arg] <- list(...elt(k))
      }
      walk
    },
    error = function(e) {
      warning("igraph::page_rank computation failed: ", conditionMessage(e),
        call. = FALSE
      )
      NULL
    }
  )
}

#' Match `...` names to `igraph::page_rank()`'s arguments without forcing.
#'
#' Builds the call `.run_page_rank()` makes, with a placeholder per `...`
#' element, and lets [match.call()] match it.
#' @param nms The `...` names (`NULL` when none is named).
#' @param n The number of `...` elements.
#' @return The igraph argument each element fills, or `NULL` when igraph
#'   would reject the call.
#' @keywords internal
#' @noRd
.match_pagerank_dots <- function(nms, n, personalized_taken) {
  slots <- sprintf(".pagerank_dot%d", seq_len(n))
  placeholders <- lapply(slots, as.name)
  names(placeholders) <- nms
  fixed <- c(
    graph = "graph", algo = "algo", damping = "damping", options = "o",
    if (personalized_taken) c(personalized = "personalized")
  )
  matched <- tryCatch(
    match.call(
      igraph::page_rank,
      as.call(c(quote(page_rank), lapply(fixed, as.name), placeholders))
    ),
    error = function(e) NULL
  )
  if (is.null(matched)) {
    return(NULL)
  }
  args <- as.list(matched)[-1]
  # Every argument of this call is a symbol.
  names(args)[match(slots, vapply(args, as.character, ""))]
}

#' Run one step of the `vids` selection, warning as a solver error does.
#'
#' A step that fails gives the "igraph::page_rank computation failed"
#' warning a solver error gives and returns `NULL`. The prefix is igraph's;
#' the message after it is this package's own, and for an out-of-range or
#' fractional id it differs from igraph's wording.
#' @param step The step, evaluated here.
#' @return The step's value, or `NULL`.
#' @keywords internal
#' @noRd
.pagerank_vids_step <- function(step) {
  tryCatch(step, error = function(e) {
    warning("igraph::page_rank computation failed: ", conditionMessage(e),
      call. = FALSE
    )
    NULL
  })
}

#' Resolve a `vids` value to 1-based vertex positions, as igraph does.
#'
#' Mirrors igraph's vertex selection: names, positive or negative indices,
#' logical masks and `NULL` (nothing); order and duplicates follow `vids`.
#' Raises the errors igraph raises before it solves (another graph's vertex
#' sequence, an unknown name, `NA`, a value that is not a whole number);
#' the range is checked after the solve by `.check_pagerank_vid_range()`.
#' @return Numeric positions, not yet range-checked.
#' @keywords internal
#' @noRd
.resolve_pagerank_vids <- function(graph, vids) {
  if (inherits(vids, "igraph.vs")) {
    stop("Cannot use a vertex sequence from another graph.", call. = FALSE)
  }
  if (is.character(vids)) {
    idx <- match(vids, igraph::V(graph)$name)
    if (anyNA(idx)) stop("Invalid vertex names", call. = FALSE)
    return(idx)
  }
  negative <- is.numeric(vids) && any(vids < 0, na.rm = TRUE)
  idx <- if (is.logical(vids) || negative) {
    seq_len(igraph::vcount(graph))[vids]
  } else {
    as.numeric(vids)
  }
  if (anyNA(idx)) stop("Invalid vertex name(s)", call. = FALSE)
  # igraph converts to C integers first: no fraction, no Inf, no overflow.
  whole <- abs(idx) <= .Machine$integer.max & idx == round(idx)
  if (!all(whole)) stop("Invalid vertex ID", call. = FALSE)
  idx
}

#' Check resolved `vids` positions against the vertex count, as igraph does
#' once its other checks have passed.
#' @return `idx`, unchanged.
#' @keywords internal
#' @noRd
.check_pagerank_vid_range <- function(idx, n) {
  if (any(idx < 1 | idx > n)) stop("Invalid vertex ID", call. = FALSE)
  idx
}

#' L1 residual of a PageRank vector
#'
#' Computes \eqn{\|G x - x\|_1}, the L1 norm of one application of the Google
#' operator implied by `graph`, `damping`, and the teleport vector. Used as a
#' solver-independent convergence check (Kamvar, Haveliwala & Golub 2004): a
#' converged stationary vector sits near machine precision.
#'
#' @param graph The igraph object actually scored (already transposed when
#'   `reverse = TRUE`, so out-edges here are the walk direction).
#' @param x The full returned PageRank vector, in `V(graph)` order (before
#'   any `vids` projection).
#' @param damping The damping factor used.
#' @param teleport The personalization/teleport vector in `V(graph)` order, or
#'   `NULL` for the uniform `1/n` teleport.
#' @param directed The `directed` given to `igraph::page_rank()`, read as
#'   igraph reads it: only a value `as.logical()` turns into `FALSE` (`FALSE`,
#'   `0`, `"F"`, `"FALSE"`, ...) takes the undirected walk, where each edge is
#'   walked both ways, so a loop counts twice; `NA` stays directed.
#' @param weights The `weights` given to `igraph::page_rank()`, resolved as
#'   igraph does: `NULL` uses `E(graph)$weight` when present; all-`NA` means
#'   unweighted.
#' @return The L1 residual (numeric scalar), or `NA_real_` for an empty graph
#'   or a vector that does not cover every vertex.
#' @keywords internal
#' @noRd
.pagerank_l1_residual <- function(graph, x, damping, teleport = NULL,
                                  directed = TRUE, weights = NULL) {
  n <- igraph::vcount(graph)
  if (n == 0 || length(x) != n) {
    return(NA_real_)
  }
  step <- .pagerank_step(graph, damping, teleport, directed, weights)
  sum(abs(step(x) - x))
}

#' Edge weights `igraph::page_rank()` uses for a given `weights` argument.
#' @keywords internal
#' @noRd
.effective_pagerank_weights <- function(graph, weights = NULL) {
  # Only weight can be present. Avoid E(graph) naming every edge.
  if (is.null(weights)) weights <- igraph::edge_attr(graph)[["weight"]]
  if (is.null(weights) || all(is.na(weights))) {
    return(rep(1, igraph::ecount(graph)))
  }
  as.numeric(weights)
}

#' Validate the convergence controls and pick the solver back-end.
#'
#' `eps` / `niter` are friendly aliases for the ARPACK `options$tol` /
#' `options$maxiter`; the other solvers ignore them, so supplying either
#' transparently switches `algo` to `"arpack"` (with an informational message).
#' `niter` is coerced to integer.
#' @return A list with the validated `eps`, `niter`, and (possibly switched)
#'   `algo`.
#' @keywords internal
#' @noRd
.validate_and_select_solver <- function(eps, niter, algo) {
  .assert_positive_number_or_null(eps)
  niter <- .coerce_niter_or_null(niter)
  if ((!is.null(eps) || !is.null(niter)) && algo != "arpack") {
    message(
      "`eps`/`niter` are only honored by the ARPACK solver; switching ",
      "`algo` to \"arpack\". Pass `algo = \"arpack\"` explicitly to silence ",
      "this message."
    )
    algo <- "arpack"
  }
  list(eps = eps, niter = niter, algo = algo)
}

#' Refuse a damping of 1, unless the caller has named ARPACK.
#'
#' Without a jump to other pages, a site with two groups of pages that lead
#' nowhere else has no single answer. PRPACK then gives `NaN` for every page of
#' a small site, and never comes back on a larger one.
#' @keywords internal
#' @noRd
.refuse_damping_of_one <- function(damping, algo) {
  if (damping == 1 && algo != "arpack") {
    stop(
      "`damping` must be below 1, such as 0.99: at 1 the walk never starts ",
      "again, so a site can have more than one answer. If yours has one, ",
      "`algo = \"arpack\"` can find it.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Error unless `eps` is NULL or a single finite positive number.
#' Sequential checks keep the short-circuit order and message identical.
#' `!is.finite()` covers `NA`, `NaN` and both infinities in one test: an
#' infinite tolerance is not a tolerance, and ARPACK would take it silently.
#' @keywords internal
#' @noRd
.assert_positive_number_or_null <- function(eps) {
  if (is.null(eps)) {
    return(invisible(NULL))
  }
  bad <- function() {
    stop("`eps` must be a single positive number or NULL.", call. = FALSE)
  }
  if (!is.numeric(eps)) bad()
  if (length(eps) != 1) bad()
  if (!is.finite(eps)) bad()
  if (eps <= 0) bad()
  invisible(NULL)
}

#' Validate `niter` (NULL or a single positive integer) and coerce to integer.
#'
#' A fractional `niter` is REJECTED rather than truncated: `as.integer(2.7)`
#' silently gives an iteration cap of 2, which is not what the caller asked for
#' and not what the documented contract promises.
#' @return `NULL`, or `as.integer(niter)`.
#' @keywords internal
#' @noRd
.coerce_niter_or_null <- function(niter) {
  if (is.null(niter)) {
    return(NULL)
  }
  bad <- function() {
    stop("`niter` must be a single positive integer or NULL.", call. = FALSE)
  }
  if (!is.numeric(niter)) bad()
  if (length(niter) != 1) bad()
  if (!is.finite(niter)) bad()
  if (niter < 1) bad()
  if (niter != trunc(niter)) bad()
  # Beyond the integer range `as.integer()` returns NA with a coercion warning,
  # which reaches ARPACK as a missing iteration cap.
  if (niter > .Machine$integer.max) bad()
  as.integer(niter)
}

#' Validate `compute_pagerank()` arguments (delegates to smaller validators).
#'
#' Preserves every error message and short-circuit order. `damping` is checked
#' by the same `.assert_unit_interval()` `pagerank()` uses, so both entry points
#' reject the typed NAs and the infinities identically.
#' Returns `invisible(NULL)`.
#' @keywords internal
#' @noRd
.validate_compute_pagerank_args <- function(edge_list_df,
                                            vertices_df,
                                            damping,
                                            reverse,
                                            pr_node_col,
                                            pr_value_col,
                                            weight_col,
                                            from_col,
                                            to_col,
                                            vertex_col_name) {
  .validate_edge_df(edge_list_df, from_col, to_col)
  .validate_vertices_df(vertices_df, vertex_col_name)
  .assert_unit_interval(damping, "damping", "numeric value")
  .assert_flag(reverse, "reverse", allow_na = FALSE)
  .assert_nonempty_string(pr_node_col, "pr_node_col")
  .assert_nonempty_string(pr_value_col, "pr_value_col")
  if (pr_node_col == pr_value_col) {
    stop("`pr_node_col` and `pr_value_col` must be different.", call. = FALSE)
  }
  .validate_weight_col(weight_col, edge_list_df)
  invisible(NULL)
}

#' Error unless `edge_list_df` is a data frame with the from/to cols (if rows).
#' @keywords internal
#' @noRd
.validate_edge_df <- function(edge_list_df, from_col, to_col) {
  .assert_nonempty_string(from_col, "from_col")
  .assert_nonempty_string(to_col, "to_col")
  if (!is.data.frame(edge_list_df)) {
    stop("`edge_list_df` must be a data frame.", call. = FALSE)
  }
  if (nrow(edge_list_df) > 0 &&
        !all(c(from_col, to_col) %in% names(edge_list_df))) {
    stop("`edge_list_df` must have '", from_col, "' and '", to_col,
      "' columns if not empty.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Error unless `vertices_df` is NULL or a data frame carrying the vertex col.
#' @keywords internal
#' @noRd
.validate_vertices_df <- function(vertices_df, vertex_col_name) {
  if (is.null(vertices_df)) {
    return(invisible(NULL))
  }
  .assert_nonempty_string(vertex_col_name, "vertex_col_name")
  if (!is.data.frame(vertices_df)) {
    stop("`vertices_df` must be a data frame or NULL.", call. = FALSE)
  }
  if (nrow(vertices_df) > 0 && !(vertex_col_name %in% names(vertices_df))) {
    stop("`vertices_df` must have a column named '", vertex_col_name,
      "' if not empty.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Error unless `x` is a single non-empty character string.
#' @keywords internal
#' @noRd
.assert_nonempty_string <- function(x, name) {
  if (!is.character(x) || length(x) != 1 || is.na(x) || !nzchar(x)) {
    stop("`", name, "` must be a non-empty character string.", call. = FALSE)
  }
  invisible(NULL)
}

#' Resolve the defined vertex set from `vertices_df` (NULL when none / empty).
#' @keywords internal
#' @noRd
.compute_defined_nodes <- function(vertices_df, vertex_col_name) {
  if (!is.null(vertices_df) && nrow(vertices_df) > 0 &&
        vertex_col_name %in% names(vertices_df)) {
    defined_nodes <- unique(
      stats::na.omit(as.character(vertices_df[[vertex_col_name]]))
    )
    # Treat empty after na.omit as NULL
    if (length(defined_nodes) == 0) {
      return(NULL)
    }
    return(defined_nodes)
  }
  NULL
}

#' Select edge columns, drop NA-endpoint rows, and extract the weight vector.
#'
#' When `weight_col` is supplied and any valid edges remain, weights are
#' validated via [validate_edge_weights()] and returned aligned to the surviving
#' rows; the returned `valid_edges_df` then carries only the from/to columns
#' (weights travel via the separate vector, set as an edge attribute later).
#' The totals are those of the pages the walk leaves. When `edge_list_df` comes
#' from `.pagerank_prepare()`, the links to check come with it, see
#' `.links_to_check()`.
#' @return A list with `valid_edges_df` and `weight_vector` (`NULL` if
#'   unweighted).
#' @keywords internal
#' @noRd
.prepare_graph_edges <- function(edge_list_df,
                                 from_col,
                                 to_col,
                                 weight_col,
                                 weight_expected_total,
                                 weight_tolerance,
                                 weight_validation,
                                 reverse) {
  weight_vector <- NULL
  if (nrow(edge_list_df) > 0) {
    # Select from/to (and weight if present) columns
    cols_to_keep <- c(from_col, to_col)
    if (!is.null(weight_col)) cols_to_keep <- c(cols_to_keep, weight_col)
    edges_for_graph <- .plain_columns(
      edge_list_df[, cols_to_keep, drop = FALSE]
    )
    edges_for_graph[[from_col]] <- as.character(edges_for_graph[[from_col]])
    edges_for_graph[[to_col]] <- as.character(edges_for_graph[[to_col]])

    # igraph cannot handle NAs in edge lists for graph_from_data_frame
    na_in_edges <- is.na(edges_for_graph[[from_col]]) |
      is.na(edges_for_graph[[to_col]])
    valid_edges_df <- edges_for_graph[!na_in_edges, , drop = FALSE]

    # Extract aligned weight vector after NA removal
    if (!is.null(weight_col) && nrow(valid_edges_df) > 0) {
      given <- attr(edge_list_df, "links_to_check")
      validate_edge_weights(
        edge_list_df = if (is.null(given)) valid_edges_df else given,
        weight_col = weight_col,
        from_col = if (reverse) to_col else from_col,
        expected_total = weight_expected_total,
        tolerance = weight_tolerance,
        action = weight_validation
      )
      weight_vector <- valid_edges_df[[weight_col]]
      # Pass only from/to to graph_from_data_frame (weights set via edge attr)
      valid_edges_df <- valid_edges_df[, c(from_col, to_col), drop = FALSE]
    }
  } else {
    # No rows in edge_list_df, so valid_edges_df remains an empty structure
    valid_edges_df <- data.frame(
      matrix(ncol = 2, nrow = 0, dimnames = list(NULL, c(from_col, to_col)))
    )
    valid_edges_df[[from_col]] <- character(0)
    valid_edges_df[[to_col]] <- character(0)
  }
  list(valid_edges_df = valid_edges_df, weight_vector = weight_vector)
}

#' Build the igraph object to score (edges and/or defined isolate vertices).
#'
#' Under `reverse = TRUE` edge orientation is flipped by feeding
#' `graph_from_data_frame` the columns in (to, from) order (it keys on column
#' POSITION, not name). Weights, when present, are set as the `weight` edge
#' attribute. Returns `NULL` in the (unreachable, guarded upstream) case of no
#' edges and no defined nodes.
#' @return An igraph graph, or `NULL`.
#' @keywords internal
#' @noRd
.build_pagerank_graph <- function(valid_edges_df,
                                  defined_nodes,
                                  weight_vector,
                                  reverse,
                                  from_col,
                                  to_col) {
  if (nrow(valid_edges_df) > 0) {
    edges_for_construction <- if (reverse) {
      valid_edges_df[, c(to_col, from_col), drop = FALSE]
    } else {
      valid_edges_df
    }
    current_graph <- igraph::graph_from_data_frame(
      d = edges_for_construction,
      directed = TRUE,
      vertices = defined_nodes
    )
    if (!is.null(weight_vector)) {
      igraph::E(current_graph)$weight <- weight_vector
    }
    return(current_graph)
  }
  # No valid edges, but defined_nodes might exist -> a graph of isolates.
  if (!is.null(defined_nodes) && length(defined_nodes) > 0) {
    current_graph <- igraph::make_empty_graph(
      n = length(defined_nodes), directed = TRUE
    )
    igraph::V(current_graph)$name <- defined_nodes
    return(current_graph)
  }
  NULL
}

#' Run `igraph::page_rank()` with the chosen solver, returning NULL on error.
#'
#' Builds the ARPACK options only when that solver is in use (PRPACK ignores
#' them). Extra `...` are forwarded to `igraph::page_rank()`. Call it with
#' every other argument named, so that an abbreviated name in `...` (`pe`)
#' cannot match one of them.
#' @keywords internal
#' @noRd
.run_page_rank <- function(graph,
                           algo,
                           damping,
                           personalized_vec,
                           eps,
                           niter,
                           ...) {
  pr_options <- NULL
  if (algo == "arpack") {
    pr_options <- igraph::arpack_defaults()
    if (!is.null(eps)) pr_options$tol <- eps
    if (!is.null(niter)) pr_options$maxiter <- niter
  }
  tryCatch(
    {
      if (is.null(personalized_vec)) {
        igraph::page_rank(
          graph = graph, algo = algo, damping = damping,
          options = pr_options, ...
        )
      } else {
        igraph::page_rank(
          graph = graph, algo = algo, damping = damping,
          personalized = personalized_vec, options = pr_options, ...
        )
      }
    },
    error = function(e) {
      warning("igraph::page_rank computation failed: ", e$message,
        call. = FALSE
      )
      NULL # Return NULL on error to distinguish from valid empty results
    }
  )
}

#' Build the TIPR personalization vector aligned to the graph's vertex set.
#'
#' Returns `NULL` (uniform teleport) when no `prior_df` is supplied; otherwise
#' delegates to [align_prior_to_vertices()], and says how many vertices the
#' prior leaves without a share.
#' @keywords internal
#' @noRd
.compute_personalization <- function(graph,
                                     prior_df,
                                     prior_url_col,
                                     prior_weight_col,
                                     prior_transform,
                                     prior_uniform_share,
                                     prior_exclude_nodes,
                                     prior_verbose) {
  if (is.null(prior_df)) {
    # No external-authority prior: teleport is uniform. When some nodes must be
    # excluded (the synthetic sinks always; the waste class under
    # `exclude_waste`), spread the uniform teleport over the eligible
    # nodes only; with nothing to exclude, return NULL so igraph uses its
    # built-in uniform 1/n fast path (and no prior_weight column is attached).
    return(.uniform_excluding_teleport(
      igraph::V(graph)$name, prior_exclude_nodes
    ))
  }
  vertex_names <- igraph::V(graph)$name
  teleport <- align_prior_to_vertices(
    vertex_names = vertex_names,
    prior_df = prior_df,
    prior_url_col = prior_url_col,
    prior_weight_col = prior_weight_col,
    transform = prior_transform,
    uniform_share = prior_uniform_share,
    exclude_nodes = prior_exclude_nodes,
    verbose = prior_verbose
  )
  if (prior_verbose) {
    .note_prior_share(teleport, !(vertex_names %in% prior_exclude_nodes))
  }
  teleport
}

#' Uniform teleport that skips excluded nodes.
#'
#' Returns a personalization vector placing equal mass on every eligible vertex
#' and zero on the excluded ones (the synthetic sinks, and the waste class under
#' `exclude_waste`). Excluded vertices still receive rank via inlinks;
#' only their uniform teleport share is removed. Returns `NULL` when nothing in
#' the graph is excluded — the caller then lets igraph use its built-in uniform
#' `1/n` teleport — and also in the degenerate case where every vertex would be
#' excluded, for which uniform-over-all is the only sensible fallback.
#' @keywords internal
#' @noRd
.uniform_excluding_teleport <- function(vertex_names, exclude_nodes) {
  exclude_nodes <- as.character(exclude_nodes)
  if (length(exclude_nodes) == 0) {
    return(NULL)
  }
  eligible <- !(vertex_names %in% exclude_nodes)
  n_eligible <- sum(eligible)
  # No vertex actually excluded, or every vertex excluded: uniform-over-all.
  if (n_eligible == 0 || n_eligible == length(vertex_names)) {
    return(NULL)
  }
  ifelse(eligible, 1 / n_eligible, 0)
}

#' TRUE when a page_rank output cannot be formatted (NULL or empty vector).
#' @keywords internal
#' @noRd
.is_empty_pagerank_output <- function(pr_igraph_output) {
  is.null(pr_igraph_output) || is.null(pr_igraph_output$vector) ||
    length(pr_igraph_output$vector) == 0
}

#' Format the igraph page_rank output into the two-column result data frame.
#'
#' Attaches the aligned teleport share as a `prior_weight` column when a
#' personalization vector was used, so the input prior sits next to the score.
#' @return A data frame with `pr_node_col` / `pr_value_col` (+ optional
#'   `prior_weight`).
#' @keywords internal
#' @noRd
.format_pagerank_output <- function(pr_igraph_output,
                                    pr_node_col,
                                    pr_value_col,
                                    personalized_vec,
                                    graph,
                                    attach_prior_weight = TRUE) {
  pagerank_df <- data.frame(
    node = names(pr_igraph_output$vector),
    pagerank_val = pr_igraph_output$vector,
    row.names = NULL
  )
  names(pagerank_df) <- c(pr_node_col, pr_value_col)

  # The prior_weight column reports the external-authority teleport share, so it
  # is attached only when a real prior_df was supplied. A personalization vector
  # built purely to exclude nodes from an otherwise-uniform teleport carries no
  # such prior and must not surface a column.
  if (!is.null(personalized_vec) && attach_prior_weight) {
    pw <- stats::setNames(personalized_vec, igraph::V(graph)$name)
    pagerank_df[["prior_weight"]] <- unname(pw[pagerank_df[[pr_node_col]]])
  }
  pagerank_df
}

#' Build the [pagerank_convergence] attribute for a computed result.
#'
#' The L1 residual is computed post hoc from the full returned vector (before
#' any `vids` projection), on the walk igraph scored (`directed`, `weights`),
#' and is solver-independent (PRPACK exposes no iteration count, but its
#' direct solution still has a measurable residual). ARPACK iterations / info
#' are read from `arpack_options` when available.
#' @param rounds How many rounds the package's own iteration took, if it did.
#' @return A `pagerank_convergence` object.
#' @keywords internal
#' @noRd
.build_convergence_attr <- function(graph,
                                    x,
                                    algo,
                                    damping,
                                    personalized_vec,
                                    eps,
                                    niter,
                                    arpack_options,
                                    directed = TRUE,
                                    weights = NULL,
                                    rounds = NULL) {
  residual <- .pagerank_l1_residual(
    graph = graph,
    x = x,
    damping = damping,
    teleport = personalized_vec,
    directed = directed,
    weights = weights
  )
  tol <- if (!is.null(eps)) eps else 1e-3
  iters <- NA_integer_
  arpack_info <- NA_integer_
  if (algo == "arpack" && !is.null(arpack_options)) {
    iters <- as.integer(arpack_options$iter)
    arpack_info <- as.integer(arpack_options$info)
  }
  if (!is.null(rounds)) iters <- rounds
  tol_met <- is.finite(residual) && residual <= tol &&
    (algo != "arpack" || (!is.na(arpack_info) && arpack_info == 0L))
  new_pagerank_convergence(
    algo = algo,
    iters = iters,
    residual = residual,
    tol = tol,
    tol_met = tol_met,
    info = arpack_info,
    eps = if (!is.null(eps)) eps else NA_real_,
    niter = if (!is.null(niter)) niter else NA_integer_
  )
}
