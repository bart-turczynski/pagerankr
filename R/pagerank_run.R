# One call of pagerank() in steps, for the functions that score several times:
# topics, damping sweeps, grids and simulated changes.
#
#   run <- do.call(.bind_pagerank, args)   # which argument has which value
#   .run_pagerank(run, shared)             # settle, prepare, score
#
# or, to look at the graph as well, .prepare_run(run) and then run$score().
#
# pagerank() takes the same steps with nothing shared. Every run binds and
# settles its own arguments, so it stops, warns and scores as its own
# pagerank() call would. Runs with the same graph prepare it once: `shared`
# holds the last one, with everything it was made from.

#' Bind the arguments of one `pagerank()` call, with its preset, and stop there.
#'
#' It has the arguments of [pagerank()], set below, so R matches names, short
#' names and positions alike.
#' @return A list for `.run_pagerank()`: `frame`, an environment with the value
#'   of each argument, where a caller can put another one, and `score`, a
#'   function that scores a prepared graph with the caller's `...`.
#' @keywords internal
#' @noRd
.bind_pagerank <- function() {
  .check_unknown_args(
    ...names(), c(.compute_pagerank_free_args, .igraph_pagerank_free_args),
    suggest = names(formals(pagerank))
  )
  .pr_apply_preset(preset, match.call(), environment())
  list(
    frame = environment(),
    score = function(prepared, algo) {
      .pagerank_score(prepared)(..., algo = algo, eps = eps, niter = niter)
    }
  )
}
formals(.bind_pagerank) <- formals(pagerank)

#' Settle, prepare and score one bound call.
#' @param run From `.bind_pagerank()`.
#' @param shared From `.new_shared_graph()`, or `NULL` to share nothing.
#' @return The `pagerank()` result.
#' @keywords internal
#' @noRd
.run_pagerank <- function(run, shared = NULL) {
  force(run) # its errors come before those of settling
  ready <- .prepare_run(run, shared)
  run$score(ready$prepared, ready$algo)
}

#' Settle and prepare one bound call, all but the scores.
#' @inheritParams .run_pagerank
#' @param also_crawled,every_rule See `.prepare_graph()`.
#' @return A list: `prepared` and `algo` for the `score` of `run`.
#' @keywords internal
#' @noRd
.prepare_run <- function(run, shared = NULL, also_crawled = NULL,
                         every_rule = FALSE) {
  settled <- .settle_pagerank(run$frame)
  settled$inputs["also_crawled"] <- list(also_crawled)
  settled$inputs$every_rule <- every_rule
  list(
    prepared = .pagerank_prepare(settled$inputs, shared), algo = settled$algo
  )
}

#' Match and validate the arguments of one bound call.
#'
#' Changes nothing in `frame`.
#' @param frame Where the arguments have their values.
#' @return A list: `algo`, and `inputs`, every setting of the preparation with
#'   its final value. The settings objects are plain lists there, with no
#'   setting left out.
#' @keywords internal
#' @noRd
.settle_pagerank <- function(frame) {
  value <- function(name) get(name, envir = frame, inherits = FALSE)
  arguments <- formals(.bind_pagerank)
  choice <- function(name) {
    given <- value(name)
    tryCatch(
      match.arg(given, eval(arguments[[name]])),
      error = function(e) {
        # The error shows its call, which has to name the argument.
        e$call <- call("match.arg", as.name(name))
        stop(e)
      }
    )
  }
  matched <- list(
    self_loops = choice("self_loops"),
    nofollow_action = choice("nofollow_action"),
    robots_blocked_action = choice("robots_blocked_action")
  )
  matched$link_weights <- .resolve_link_weights(
    value("link_weights"), value("weight_col"), value("preset")
  )
  matched$duplicate_edge_policy <- .match_duplicate_edge_policy(
    value("duplicate_edge_policy"),
    weighted = !is.null(value("weight_col")) ||
      .weighs_links(matched$link_weights)
  )
  matched$fold_rules <- .resolve_fold_rules(
    value("fold_rules"),
    redirects_df = value("redirects_df"), canonicals_df = value("canonicals_df")
  )
  matched$prior_rules <- .resolve_prior_rules(
    value("prior_rules"), value("prior_df")
  )
  algo <- choice("algo")

  # Passed by name, so an argument has its value taken when its check comes, as
  # in any call: the first mistake is the one reported.
  checks <- lapply(
    stats::setNames(nm = names(formals(.validate_pagerank_args))), as.name
  )
  do.call(
    .validate_pagerank_args, checks,
    envir = list2env(matched, parent = frame)
  )

  solver <- c("algo", "eps", "niter", "...")
  others <- setdiff(names(arguments), c(names(matched), solver))
  inputs <- c(lapply(stats::setNames(nm = others), value), matched)
  list(inputs = inputs, algo = algo)
}

#' A place for one prepared graph, shared by the runs of one function call.
#'
#' Make a new one in each call, so that nothing is kept between calls.
#' @keywords internal
#' @noRd
.new_shared_graph <- function() {
  new.env(parent = emptyenv())
}

#' Prepare a graph, or take the shared one if it was made from the same values.
#'
#' `.prepare_graph()` reads nothing but its arguments, so equal arguments mean
#' the same graph. The one exception is an unevaluated call in `rurl_params`,
#' which gives a new value each time it is used: such a graph is never shared.
#' Only the last graph is kept, as it can be large.
#'
#' A shared graph repeats the warnings and messages of its preparation, as each
#' `pagerank()` call would give them.
#' @param args The arguments of `.prepare_graph()`.
#' @inheritParams .run_pagerank
#' @keywords internal
#' @noRd
.prepare_graph_once <- function(args, shared) {
  prepare <- function() do.call(.prepare_graph, args, quote = TRUE)
  changing <- any(vapply(args$rurl_params, is.language, NA))
  if (is.null(shared) || changing) {
    return(prepare())
  }
  # Bit by bit: negative integer64 numbers are stored as different kinds of NaN,
  # which identical() otherwise takes for equal.
  if (identical(args, shared$args, num.eq = FALSE, single.NA = FALSE)) {
    for (cnd in shared$conditions) {
      if (inherits(cnd, "warning")) warning(cnd) else message(cnd)
    }
    return(shared$graph)
  }
  shared$args <- shared$graph <- NULL
  shared$conditions <- list()
  # Copied first, as a table can change while the graph is made and scored:
  # see .own_copy().
  made_from <- .own_copy(args)
  remember <- function(cnd) {
    shared$conditions <- c(shared$conditions, list(cnd))
  }
  graph <- withCallingHandlers(
    prepare(), warning = remember, message = remember
  )
  shared$graph <- graph
  shared$args <- made_from
  graph
}

#' Copy a value with everything in it: columns, names, other attributes.
#'
#' R copies a value before it changes it, so this is not needed in R code. But
#' data.table changes tables in place, plain data frames as well, and a caller
#' can do that between two runs: in a quoted argument or a condition handler.
#' Functions and environments stay as they are.
#' @keywords internal
#' @noRd
.own_copy <- function(x) {
  if (is.null(x) || !(is.atomic(x) || is.list(x))) {
    return(x)
  }
  # No method of a class may have a say in this.
  plain <- unclass(x)
  copy <- if (is.list(plain)) {
    lapply(plain, .own_copy)
  } else {
    plain[seq_along(plain)]
  }
  attributes(copy) <- lapply(attributes(x), .own_copy)
  if (isS4(x)) asS4(copy) else copy
}
