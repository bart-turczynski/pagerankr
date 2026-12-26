# Which solver scores the graph when the caller names none, `algo = "auto"`.
#
# igraph's default solver, PRPACK, works through the groups of pages that link
# to each other in a circle. It repeats a group until its error falls below
#
#   1e-10 * (1 - damping) * pages in the group / pages in the graph
#
# without a limit on the rounds and without a look at Ctrl-C. Rounding can hold
# the error above that for good: in a small group that keeps much of the score,
# on a large site, and with a damping near 1. Such a call never comes back.
# So PRPACK scores by default only where that can't happen. Elsewhere it is
# ARPACK, with a limit on its rounds, and its answer is checked and, if need be,
# finished here.

#' Can PRPACK never run on forever for a graph of this size?
#'
#' Below 128 pages it solves the equations directly. Above that, the error that
#' rounding leaves in a group is a few times the machine precision times the
#' group's score, on a scale where all scores add up to `1 / (1 - damping)`.
#' A page that holds everything is the worst case, which gives a number of
#' pages in proportion to `(1 - damping)^2`: 9,000 at 0.85, 1,000 at 0.95. In
#' notes/solver-choice.md, no graph up to nine times that size ran on, and the
#' first ones did at 18 times.
#' @keywords internal
#' @noRd
.prpack_comes_back <- function(n, damping) {
  n < 128 || n <= 4e5 * (1 - damping)^2
}

# The most by which all scores together may be off. PRPACK stops there too,
# and .score_tolerance counts on it.
.score_error <- 1e-10

# How often ARPACK may start over. It needs up to 29 restarts for most graphs,
# but thousands for a long chain or ring of pages, which takes minutes and can't
# be interrupted. `.iterate_scores()` does those in seconds.
.arpack_restarts <- 30

#' Score a graph with the solver that suits it.
#'
#' @param solve A function of a solver's name and a limit for the `restarts` of
#'   ARPACK that returns what `.run_page_rank()` does.
#' @param walk From `.read_pagerank_walk()`.
#' @param teleport The teleport vector igraph gets, `NULL` for a uniform one.
#' @param max_rounds After this many rounds the last resort gives up.
#' @return A list: `output`, as from `.run_page_rank()`; `algo`, the solver the
#'   scores come from, `"prpack"`, `"arpack"` or `"power"`; and `iters`, the
#'   rounds of `"power"`.
#' @keywords internal
#' @noRd
.solve_by_default <- function(solve, graph, walk, teleport, damping,
                              max_rounds = 1e4) {
  # A call that igraph refuses anyway needs no choice of solver.
  if (!walk$matched || .prpack_comes_back(igraph::vcount(graph), damping)) {
    return(list(output = solve("prpack"), algo = "prpack"))
  }
  # Input that no solver takes. igraph says what is wrong with it.
  if (!.is_scorable_walk(graph, teleport, walk$weights)) {
    return(list(output = solve("arpack"), algo = "arpack"))
  }
  # A failure of ARPACK is no news to the caller: what follows makes up for it.
  output <- suppressWarnings(solve("arpack", restarts = .arpack_restarts))
  step <- .pagerank_step(
    graph, damping, teleport, walk$directed, walk$weights
  )
  found <- .iterate_scores(
    .start_scores(output$vector, graph, teleport), step, damping, max_rounds
  )
  is_arpack <- found$rounds == 1L && !is.null(output)
  if (is.null(output)) output <- list(options = NULL)
  output$vector <- stats::setNames(found$scores, igraph::V(graph)$name)
  list(
    output = output, algo = if (is_arpack) "arpack" else "power",
    iters = if (!is_arpack) found$rounds
  )
}

#' Where the last resort starts: ARPACK's answer, if it is one.
#'
#' Any shares of the score will do as a start, and the closer they are, the
#' fewer rounds it takes. ARPACK can give numbers just below 0 for pages that
#' score 0, and no usable number at all on some graphs.
#' @keywords internal
#' @noRd
.start_scores <- function(vector, graph, teleport) {
  n <- igraph::vcount(graph)
  if (length(vector) == n && all(is.finite(vector))) {
    scores <- pmax(unname(vector), 0)
    if (sum(scores) > 0) {
      return(scores / sum(scores))
    }
  }
  if (is.null(teleport)) rep(1 / n, n) else teleport / sum(teleport)
}

#' Follow the walk step by step until the scores stand still.
#'
#' Each step brings the scores closer by `damping` at least, whatever the graph,
#' and R can be interrupted between two steps.
#' @param step From `.pagerank_step()`.
#' @return A list: `scores`, `rounds`, and `error`, the most by which all scores
#'   together are off.
#' @keywords internal
#' @noRd
.iterate_scores <- function(scores, step, damping, max_rounds) {
  for (round in seq_len(max_rounds)) {
    after <- step(scores)
    error <- sum(abs(after - scores)) / (1 - damping)
    scores <- after / sum(after)
    if (error <= .score_error) {
      return(list(scores = scores, rounds = round, error = error))
    }
  }
  stop(
    "No solver found the scores of this graph with a `damping` of ", damping,
    ": after ", format(max_rounds, big.mark = ",", scientific = FALSE),
    " rounds, all scores together can still be off by ",
    format(error, digits = 2), ". The closer `damping` is to 1, the longer it ",
    "takes. Use a lower one, or name a solver in `algo`.",
    call. = FALSE
  )
}

#' Does igraph's PageRank take these weights and this teleport vector?
#' @keywords internal
#' @noRd
.is_scorable_walk <- function(graph, teleport, weights) {
  weights <- .effective_pagerank_weights(graph, weights)
  all_fine <- function(x) all(is.finite(x)) && all(x >= 0)
  length(weights) == igraph::ecount(graph) && all_fine(weights) &&
    (is.null(teleport) ||
       (length(teleport) == igraph::vcount(graph) && all_fine(teleport) &&
          sum(teleport) > 0))
}

#' One step of the walk igraph scores, as a function of the current scores.
#'
#' Follow a link with probability `damping`, else start again. A page without
#' an outgoing link always starts again. What does not change from step to step
#' is worked out once.
#' @param teleport The personalization vector in `V(graph)` order, or `NULL`
#'   for the uniform `1/n`.
#' @param directed,weights As `.pagerank_l1_residual()` takes them.
#' @return A function of a full score vector that returns the next one.
#' @keywords internal
#' @noRd
.pagerank_step <- function(graph, damping, teleport = NULL, directed = TRUE,
                           weights = NULL) {
  n <- igraph::vcount(graph)
  weights <- .effective_pagerank_weights(graph, weights)
  links <- igraph::as_edgelist(graph, names = FALSE)
  if (isFALSE(as.logical(directed))) {
    links <- rbind(links, links[, c(2, 1), drop = FALSE])
    weights <- c(weights, weights)
  }
  from <- links[, 1]
  strength <- .exit_group_sum(from, n)(weights)
  stuck <- strength == 0
  chance <- ifelse(stuck[from], 0, weights / strength[from])
  arriving <- .exit_group_sum(links[, 2], n)
  start <- if (is.null(teleport)) {
    rep(1 / n, n)
  } else {
    as.numeric(teleport) / sum(as.numeric(teleport))
  }
  function(x) {
    damping * arriving(x[from] * chance) +
      (damping * sum(x[stuck]) + (1 - damping)) * start
  }
}
