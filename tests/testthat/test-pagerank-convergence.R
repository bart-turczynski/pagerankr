test_that("default solver attaches a near-zero-residual convergence object", {
  edges <- data.frame(
    from = c("A", "B", "C", "A", "D"),
    to = c("B", "C", "A", "C", "A")
  )
  res <- pagerank(edges)
  conv <- attr(res, "convergence")

  expect_s3_class(conv, "pagerank_convergence")
  expect_identical(conv$algo, "prpack")
  expect_true(is.na(conv$iters)) # PRPACK exposes no iteration count
  expect_lt(conv$residual, 1e-8) # direct solve is exact
  expect_true(conv$tol_met)
})

test_that("supplying eps or niter transparently switches to ARPACK", {
  edges <- data.frame(
    from = c("A", "B", "C", "A", "D"),
    to = c("B", "C", "A", "C", "A")
  )

  expect_message(
    res <- pagerank(edges, eps = 1e-8),
    "switching `algo` to \"arpack\""
  )
  conv <- attr(res, "convergence")
  expect_identical(conv$algo, "arpack")
  expect_false(is.na(conv$iters))
  expect_gte(conv$iters, 1L)
  expect_identical(conv$eps, 1e-8)
  expect_lt(conv$residual, 1e-8)
  expect_true(conv$tol_met)

  # niter alone also switches; explicit algo silences the message.
  expect_silent(res2 <- pagerank(edges, algo = "arpack", niter = 5000))
  expect_identical(attr(res2, "convergence")$algo, "arpack")
})

test_that("PRPACK and ARPACK agree on the ranking", {
  edges <- data.frame(
    from = c("A", "B", "C", "A", "D", "E", "B"),
    to = c("B", "C", "A", "C", "A", "A", "E")
  )
  pr <- pagerank(edges)
  ar <- suppressMessages(pagerank(edges, eps = 1e-10, niter = 10000))

  m <- merge(pr, ar, by = "node_name", suffixes = c("_pr", "_ar"))
  expect_equal(m$pagerank_pr, m$pagerank_ar, tolerance = 1e-6)
  # Identical ranking order.
  expect_identical(
    order(m$pagerank_pr, m$node_name),
    order(m$pagerank_ar, m$node_name)
  )
})

test_that("residual is solver-independent across weights, reverse and prior", {
  edges <- data.frame(
    from = c("A", "B", "C", "A", "D"),
    to = c("B", "C", "A", "C", "A"),
    w = c(2, 1, 3, 1, 1)
  )

  expect_lt(attr(pagerank(edges, reverse = TRUE), "convergence")$residual, 1e-8)
  expect_lt(
    attr(pagerank(edges, weight_col = "w"), "convergence")$residual,
    1e-8
  )
  prior <- data.frame(url = c("A", "C"), weight = c(10, 5))
  res <- pagerank(
    edges, prior_df = prior, prior_rules = prior_rules(verbose = FALSE)
  )
  expect_lt(attr(res, "convergence")$residual, 1e-8)
})

test_that("convergence controls validate their inputs", {
  edges <- data.frame(from = "A", to = "B")

  expect_error(pagerank(edges, eps = -1), "`eps` must be")
  expect_error(pagerank(edges, eps = c(1e-3, 1e-4)), "`eps` must be")
  expect_error(pagerank(edges, niter = 0), "`niter` must be")
  expect_error(pagerank(edges, niter = -5), "`niter` must be")
})

test_that("a fractional `niter` is rejected, not truncated", {
  # `as.integer(2.7)` is 2 -- an iteration cap the caller never asked for, and
  # silently three times smaller than the request.
  edges <- data.frame(from = "A", to = "B")

  expect_error(pagerank(edges, niter = 2.7), "`niter` must be")
  expect_error(compute_pagerank(edges, niter = 2.7), "`niter` must be")
  # A whole number stored as a double is still a valid integer count.
  expect_silent(compute_pagerank(edges, algo = "arpack", niter = 100))
})

test_that("non-finite and out-of-range convergence controls are named errors", {
  edges <- data.frame(from = "A", to = "B")

  for (bad in list(Inf, -Inf, NaN, NA_real_, NA_integer_)) {
    expect_error(pagerank(edges, niter = bad), "`niter` must be")
    expect_error(compute_pagerank(edges, niter = bad), "`niter` must be")
  }
  # Above the integer range `as.integer()` yields NA plus a coercion warning,
  # which would reach ARPACK as a missing cap.
  expect_error(pagerank(edges, niter = 1e10), "`niter` must be")

  for (bad in list(Inf, NaN, NA_real_)) {
    expect_error(pagerank(edges, eps = bad), "`eps` must be")
    expect_error(compute_pagerank(edges, eps = bad), "`eps` must be")
  }
})

test_that("both entry points name the error for non-finite `damping`", {
  # `NA_real_ < 0` is NA, so the old `||` chain handed the `if` an NA and R
  # raised "missing value where TRUE/FALSE needed" instead of this message.
  edges <- data.frame(from = "A", to = "B")
  msg <- "`damping` must be a single numeric value between 0 and 1."

  for (bad in list(NA_real_, NA_integer_, NaN, Inf, -Inf, NA)) {
    expect_error(pagerank(edges, damping = bad), msg, fixed = TRUE)
    expect_error(compute_pagerank(edges, damping = bad), msg, fixed = TRUE)
  }
})

test_that("empty graphs carry no convergence attribute", {
  empty <- data.frame(
    from = character(0), to = character(0)
  )
  res <- pagerank(empty)
  expect_null(attr(res, "convergence"))
})

test_that("compute_pagerank exposes the same convergence attribute", {
  edges <- data.frame(
    from = c("A", "B", "C"), to = c("B", "C", "A")
  )
  conv <- attr(compute_pagerank(edges), "convergence")
  expect_s3_class(conv, "pagerank_convergence")
  expect_lt(conv$residual, 1e-8)
})

test_that("print.pagerank_convergence is informative", {
  edges <- data.frame(from = c("A", "B"), to = c("B", "A"))
  conv <- attr(pagerank(edges), "convergence")
  out <- paste(capture.output(print(conv)), collapse = "\n")
  expect_match(out, "PageRank Convergence")
  expect_match(out, "Residual")
  expect_match(out, "prpack")
})

# ---------------------------------------------------------------------------
# design/calculations.md: the effective walk, checked against a dense oracle
# (helper-pagerank-oracle.R) and against igraph.
# ---------------------------------------------------------------------------

test_that("the oracle builds the documented transition rows", {
  # Example graph with p = (0.6, 0.3, 0.1): C has zero outgoing strength.
  p <- c(0.6, 0.3, 0.1)
  ex <- oracle_example_edges()
  trans <- oracle_transition(c("A", "B", "C"), ex$from, ex$to, teleport = p)
  expect_equal(unname(trans[1, ]), c(0, 0.5, 0.5))
  expect_equal(unname(trans[2, ]), c(0, 0, 1))
  expect_equal(unname(trans[3, ]), p)

  # Reciprocal edges with a parallel copy accumulate their weights.
  trans <- oracle_transition(
    c("A", "B"), c("A", "B", "A"), c("B", "A", "B"),
    weights = c(1, 1, 2)
  )
  expect_equal(unname(trans[1, ]), c(0, 1))
  expect_equal(unname(trans[2, ]), c(1, 0))

  # An undirected loop is walked both ways: it adds twice to the diagonal.
  trans <- oracle_transition(
    c("A", "B", "C"), c("A", "B", "A"), c("B", "C", "A"),
    directed = FALSE
  )
  expect_equal(unname(trans[1, ]), c(2 / 3, 1 / 3, 0))
  expect_equal(unname(trans[2, ]), c(0.5, 0, 0.5))
  expect_equal(unname(trans[3, ]), c(0, 1, 0))

  # A directed loop counts once.
  trans <- oracle_transition(
    c("A", "B", "C"), c("A", "B", "A"), c("B", "C", "A")
  )
  expect_equal(unname(trans[1, ]), c(0.5, 0.5, 0))
})

# Tiny directed fixtures: loops, reciprocal edges, dangling nodes, isolates.
convergence_fixtures <- function() {
  list(
    loop = list(
      edges = data.frame(from = c("A", "B", "A"), to = c("B", "C", "A")),
      nodes = c("A", "B", "C")
    ),
    reciprocal = list(
      edges = data.frame(
        from = c("A", "B", "B", "C", "A"),
        to = c("B", "A", "C", "B", "B")
      ),
      nodes = c("A", "B", "C")
    ),
    isolates = list(
      edges = data.frame(from = c("A", "B"), to = c("B", "A")),
      nodes = c("A", "B", "Z"),
      vertices = data.frame(node_name = c("A", "B", "Z"))
    )
  )
}

test_that("igraph and the residual agree with the oracle on both solvers", {
  for (fx in convergence_fixtures()) {
    trans <- oracle_transition(fx$nodes, fx$edges$from, fx$edges$to)
    expected <- oracle_pagerank(trans, 0.85)
    for (algo in c("prpack", "arpack")) {
      res <- compute_pagerank(fx$edges, vertices_df = fx$vertices, algo = algo)
      got <- stats::setNames(res$pagerank, res$node_name)
      expect_equal(got[fx$nodes], expected, tolerance = oracle_score_tol)
      conv <- attr(res, "convergence")
      expect_lt(conv$residual, oracle_residual_tol)
      expect_lt(
        oracle_residual(trans, expected, 0.85), oracle_residual_tol
      )
      expect_true(conv$tol_met)
    }
  }
})

test_that("a personalized teleport with dangling nodes matches the oracle", {
  edges <- oracle_example_edges()
  prior <- data.frame(url = c("A", "B", "C"), weight = c(6, 3, 1))
  p <- c(0.6, 0.3, 0.1)
  trans <- oracle_transition(c("A", "B", "C"), edges$from, edges$to,
    teleport = p
  )
  expected <- oracle_pagerank(trans, 0.85, teleport = p)
  for (algo in c("prpack", "arpack")) {
    res <- compute_pagerank(edges,
      algo = algo, prior_df = prior,
      prior_verbose = FALSE
    )
    got <- stats::setNames(res$pagerank, res$node_name)
    expect_equal(got[c("A", "B", "C")], expected, tolerance = oracle_score_tol)
    expect_equal(res$prior_weight, p)
    conv <- attr(res, "convergence")
    expect_lt(conv$residual, oracle_residual_tol)
    expect_true(conv$tol_met)
  }
})

test_that("igraph's undirected walk matches the oracle", {
  edges <- data.frame(from = c("A", "B", "A"), to = c("B", "C", "A"))
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  trans <- oracle_transition(c("A", "B", "C"), edges$from, edges$to,
    directed = FALSE
  )
  expected <- oracle_pagerank(trans, 0.85)
  for (algo in c("prpack", "arpack")) {
    got <- igraph::page_rank(g, algo = algo, directed = FALSE)$vector
    expect_equal(got[c("A", "B", "C")], expected, tolerance = oracle_score_tol)
    res <- compute_pagerank(edges, algo = algo, directed = FALSE)
    got <- stats::setNames(res$pagerank, res$node_name)
    expect_equal(got[c("A", "B", "C")], expected, tolerance = oracle_score_tol)
  }
})

test_that("a perturbed vector fails the residual check", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  trans <- oracle_transition(c("A", "B", "C"), edges$from, edges$to)
  x <- oracle_pagerank(trans, 0.85)
  bad <- oracle_perturb(x, "C", "A")

  expect_lt(.pagerank_l1_residual(g, x, 0.85), oracle_residual_tol)
  expect_gt(oracle_residual(trans, bad, 0.85), oracle_perturb_floor)
  expect_gt(.pagerank_l1_residual(g, bad, 0.85), oracle_perturb_floor)
  expect_equal(
    .pagerank_l1_residual(g, bad, 0.85),
    oracle_residual(trans, bad, 0.85),
    tolerance = 1e-12
  )

  conv <- .build_convergence_attr(
    g, bad, "prpack", 0.85, NULL,
    eps = 1e-6, niter = NULL, arpack_options = NULL
  )
  expect_false(conv$tol_met)
  conv <- .build_convergence_attr(
    g, x, "prpack", 0.85, NULL,
    eps = 1e-6, niter = NULL, arpack_options = NULL
  )
  expect_true(conv$tol_met)
})

test_that("ARPACK solver status stays separate from the residual", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  trans <- oracle_transition(c("A", "B", "C"), edges$from, edges$to)
  x <- oracle_pagerank(trans, 0.85)
  conv <- .build_convergence_attr(
    g, x, "arpack", 0.85, NULL,
    eps = NULL, niter = NULL, arpack_options = list(iter = 7, info = 1)
  )
  expect_lt(conv$residual, oracle_residual_tol)
  expect_identical(conv$info, 1L)
  expect_identical(conv$iters, 7L)
  expect_false(conv$tol_met)
})

test_that("the calculations.md cases return igraph's scores by name", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  w <- c(9, 1, 1)
  cases <- list(
    list(), list(directed = FALSE), list(vids = c("C", "B", "A")),
    list(vids = "B"), list(weights = w)
  )
  for (opts in cases) {
    res <- do.call(compute_pagerank, c(list(edges), opts))
    ref <- do.call(igraph::page_rank, c(list(g), opts))$vector
    expect_identical(res$node_name, names(ref))
    expect_equal(res$pagerank, unname(ref), tolerance = 1e-10)
  }
})

test_that("the diagnostic follows the effective walk", {
  edges <- oracle_example_edges()
  w <- c(9, 1, 1)
  conv <- function(...) attr(compute_pagerank(edges, ...), "convergence")
  for (algo in c("prpack", "arpack")) {
    full <- conv(algo = algo)
    expect_true(full$tol_met)
    for (opts in list(
      list(directed = FALSE), list(vids = c("C", "B", "A")),
      list(vids = "B"), list(weights = w)
    )) {
      got <- do.call(conv, c(list(algo = algo), opts))
      expect_lt(got$residual, oracle_residual_tol)
      expect_true(got$tol_met)
    }
    # A reordered or partial selection keeps the full-graph residual (up to
    # ARPACK's run-to-run rounding).
    for (vids in list(c("C", "B", "A"), "B")) {
      got <- conv(algo = algo, vids = vids)$residual
      expect_lt(abs(got - full$residual), 1e-15)
    }
  }
})

test_that("the residual uses the undirected walk under directed = FALSE", {
  edges <- data.frame(from = c("A", "B", "A"), to = c("B", "C", "A"))
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  trans <- oracle_transition(c("A", "B", "C"), edges$from, edges$to,
    directed = FALSE
  )
  x <- oracle_pagerank(trans, 0.85)
  bad <- oracle_perturb(x, "A", "C")
  expect_lt(
    .pagerank_l1_residual(g, x, 0.85, directed = FALSE), oracle_residual_tol
  )
  expect_equal(
    .pagerank_l1_residual(g, bad, 0.85, directed = FALSE),
    oracle_residual(trans, bad, 0.85),
    tolerance = 1e-12
  )
  for (algo in c("prpack", "arpack")) {
    conv <- attr(
      compute_pagerank(edges, algo = algo, directed = FALSE), "convergence"
    )
    expect_lt(conv$residual, oracle_residual_tol)
    expect_true(conv$tol_met)
  }
})

test_that("the residual uses the weights igraph takes", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  w <- c(9, 1, 1)
  trans <- oracle_transition(c("A", "B", "C"), edges$from, edges$to,
    weights = w
  )
  x <- oracle_pagerank(trans, 0.85)
  expect_lt(.pagerank_l1_residual(g, x, 0.85, weights = w), oracle_residual_tol)
  bad <- oracle_perturb(x, "C", "B")
  expect_equal(
    .pagerank_l1_residual(g, bad, 0.85, weights = w),
    oracle_residual(trans, bad, 0.85),
    tolerance = 1e-12
  )
  # Explicit weights win over E(g)$weight; NA means unweighted.
  igraph::E(g)$weight <- c(1, 5, 2)
  expect_lt(.pagerank_l1_residual(g, x, 0.85, weights = w), oracle_residual_tol)
  plain <- oracle_transition(c("A", "B", "C"), edges$from, edges$to)
  expect_lt(
    .pagerank_l1_residual(g, oracle_pagerank(plain, 0.85), 0.85,
      weights = NA
    ),
    oracle_residual_tol
  )
  # A perturbed vector fails through the full diagnostic too.
  conv <- .build_convergence_attr(
    g, bad, "prpack", 0.85, NULL,
    eps = 1e-6, niter = NULL, arpack_options = NULL, weights = w
  )
  expect_false(conv$tol_met)
})

test_that("vids keep igraph's order, duplicates and subset mass", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  full <- igraph::page_rank(g)$vector
  for (vids in list(c("B", "B", "A"), c(3, 1), c(TRUE, FALSE, TRUE), "B")) {
    res <- compute_pagerank(edges, vids = vids)
    ref <- igraph::page_rank(g, vids = vids)$vector
    expect_identical(res$node_name, names(ref))
    expect_equal(res$pagerank, unname(ref), tolerance = 1e-12)
    # No renormalization: each score is its full-graph score.
    expect_equal(res$pagerank, unname(full[res$node_name]), tolerance = 1e-12)
  }
})

test_that("positional `...` fill the igraph arguments they fill in igraph", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  # Name every compute_pagerank() argument, so that unnamed values go to
  # `...` and reach igraph by position.
  own <- setdiff(names(formals(compute_pagerank)), c("...", "edge_list_df"))
  args <- lapply(own, function(nm) eval(formals(compute_pagerank)[[nm]]))
  names(args) <- own
  args <- c(list(edge_list_df = edges), args)
  cases <- list(
    list(ours = list(c("C", "A"), FALSE),
         ref = list(g, "prpack", c("C", "A"), FALSE)),
    list(ours = list(vids = c("C", "A"), FALSE),
         ref = list(g, algo = "prpack", vids = c("C", "A"), FALSE))
  )
  for (case in cases) {
    res <- do.call(compute_pagerank, c(args, case$ours))
    ref <- do.call(igraph::page_rank, case$ref)$vector
    expect_identical(res$node_name, c("C", "A"))
    expect_identical(res$node_name, names(ref))
    expect_equal(res$pagerank, unname(ref), tolerance = 1e-12)
    conv <- attr(res, "convergence")
    expect_lt(conv$residual, oracle_residual_tol)
    expect_true(conv$tol_met)
  }
})

# The empty arguments below are the behavior under test.
# nolint start: missing_argument_linter.
test_that("an empty `...` argument takes igraph's default", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  ref <- igraph::page_rank(g, directed = )$vector
  for (res in list(
    compute_pagerank(edges, directed = ), compute_pagerank(edges, weights = ),
    compute_pagerank(edges, vids = ), compute_pagerank(edges, pe = )
  )) {
    expect_identical(res$node_name, names(ref))
    expect_equal(res$pagerank, unname(ref), tolerance = 1e-12)
    conv <- attr(res, "convergence")
    expect_lt(conv$residual, oracle_residual_tol)
    expect_true(conv$tol_met)
  }
  expect_error(compute_pagerank(edges, foo = ), "Unknown argument `foo`")
})
# nolint end

test_that("`...` naming an internal or already set argument is an error", {
  edges <- oracle_example_edges()
  for (nm in c(
    "graph", "g", "options", "empty_pr_result", "em", "personalized_vec",
    "personalized_taken"
  )) {
    opts <- stats::setNames(list(1), nm)
    expect_error(
      do.call(compute_pagerank, c(list(edges), opts)),
      paste0("Unknown argument `", nm, "`"),
      fixed = TRUE
    )
  }
})

test_that("negative vids drop vertices as igraph does", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  for (vids in list(-1, c(-1, -4), -5, -1.5, c(-0.2, -1))) {
    res <- compute_pagerank(edges, vids = vids)
    ref <- igraph::page_rank(g, vids = vids)$vector
    expect_identical(res$node_name, names(ref))
    expect_equal(res$pagerank, unname(ref), tolerance = 1e-12)
    expect_true(attr(res, "convergence")$tol_met)
  }
})

test_that("non-numeric teleport and weights igraph accepts are read", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  for (opts in list(
    list(personalized = list(1, 0, 3)), list(personalized = c("1", "0", "3")),
    list(weights = c("9", "1", "1"))
  )) {
    res <- do.call(compute_pagerank, c(list(edges), opts))
    ref <- do.call(igraph::page_rank, c(list(g), opts))$vector
    expect_identical(res$node_name, names(ref))
    expect_equal(res$pagerank, unname(ref), tolerance = 1e-12)
    conv <- attr(res, "convergence")
    expect_lt(conv$residual, oracle_residual_tol)
    expect_true(conv$tol_met)
  }
})

test_that("an invalid vid keeps the solver-failure warning", {
  edges <- oracle_example_edges()
  for (vids in list("Z", 9, 1.5)) {
    expect_warning(
      res <- compute_pagerank(edges, vids = vids),
      "igraph::page_rank computation failed"
    )
    expect_identical(nrow(res), 0L)
    expect_null(attr(res, "convergence"))
  }
})

test_that("an empty vids selection gives the empty result", {
  edges <- oracle_example_edges()
  res <- compute_pagerank(edges, vids = character(0))
  expect_identical(nrow(res), 0L)
  expect_null(attr(res, "convergence"))
})

test_that("weights via ... match the weight_col control", {
  edges <- oracle_example_edges()
  w <- c(9, 1, 1)
  via_dots <- compute_pagerank(edges, weights = w)
  via_col <- compute_pagerank(transform(edges, w = w), weight_col = "w")
  expect_identical(via_dots$node_name, via_col$node_name)
  expect_equal(via_dots$pagerank, via_col$pagerank, tolerance = 1e-12)
  expect_lt(attr(via_col, "convergence")$residual, oracle_residual_tol)
  expect_lt(attr(via_dots, "convergence")$residual, oracle_residual_tol)
  expect_true(attr(via_dots, "convergence")$tol_met)

  # weights = NA overrides weight_col: the unweighted walk.
  unweighted <- compute_pagerank(edges)
  na_w <- compute_pagerank(transform(edges, w = w),
    weight_col = "w", weights = NA
  )
  expect_equal(na_w$pagerank, unweighted$pagerank, tolerance = 1e-12)
  expect_lt(attr(na_w, "convergence")$residual, oracle_residual_tol)
  expect_true(attr(na_w, "convergence")$tol_met)
})

test_that("invalid weights via ... keep the solver-failure warning", {
  edges <- oracle_example_edges()
  expect_warning(
    res <- compute_pagerank(edges, weights = c(-1, 1, 1)),
    "igraph::page_rank computation failed"
  )
  expect_identical(nrow(res), 0L)
  expect_null(attr(res, "convergence"))
})

test_that("abbreviated `...` names are read as igraph matches them", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  cases <- list(
    list(dir = FALSE), list(di = "F"), list(vid = "B"),
    list(vid = c("C", "A")), list(pe = c(1, 0, 3))
  )
  for (algo in c("prpack", "arpack")) {
    for (opts in cases) {
      res <- do.call(compute_pagerank, c(list(edges, algo = algo), opts))
      ref <- do.call(igraph::page_rank, c(list(g, algo = algo), opts))$vector
      expect_identical(res$node_name, names(ref))
      expect_equal(res$pagerank, unname(ref), tolerance = 1e-9)
      conv <- attr(res, "convergence")
      expect_lt(conv$residual, oracle_residual_tol)
      expect_true(conv$tol_met)
    }
  }
  # `weights` abbreviations stop at compute_pagerank's own `weight_*`
  # arguments, so read them at the reader.
  w <- c(9, 1, 1)
  read <- function(taken, ...) {
    .read_pagerank_walk(..., personalized_taken = taken)
  }
  expect_identical(read(FALSE, wei = w)$weights, w)
  expect_identical(read(FALSE, d = 0)$directed, 0)
  expect_identical(read(FALSE, pe = 2)$personalized, 2)
  # A name igraph would reject is left for igraph to reject.
  expect_false(read(TRUE, pe = 1)$matched)
})

test_that("`...` igraph rejects keeps the solver-failure warning", {
  edges <- oracle_example_edges()
  expect_warning(
    res <- compute_pagerank(
      edges, prior_exclude_nodes = "A", pe = c(1, 1, 1)
    ),
    "igraph::page_rank computation failed: unused argument"
  )
  expect_identical(nrow(res), 0L)
})

test_that("`directed` is read the way igraph reads it", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  for (directed in list(NA, "abc", 2, "FALSE", 0, "F")) {
    res <- compute_pagerank(edges, directed = directed)
    ref <- igraph::page_rank(g, directed = directed)$vector
    expect_equal(res$pagerank, unname(ref), tolerance = 1e-12)
    conv <- attr(res, "convergence")
    expect_lt(conv$residual, oracle_residual_tol)
    expect_true(conv$tol_met)
  }
})

test_that("vids igraph rejects give the warning and the empty result", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  other <- igraph::V(igraph::make_ring(3))[2]
  cases <- list(
    list(vids = other, msg = "vertex sequence from another graph"),
    list(vids = c(1, NA), msg = "Invalid vertex name\\(s\\)"),
    list(vids = c(TRUE, NA, TRUE), msg = "Invalid vertex name\\(s\\)"),
    list(vids = 0, msg = "Invalid vertex ID"),
    list(vids = c(0, 2), msg = "Invalid vertex ID")
  )
  for (case in cases) {
    expect_error(igraph::page_rank(g, vids = case$vids))
    expect_warning(
      res <- compute_pagerank(edges, vids = case$vids),
      paste0("igraph::page_rank computation failed: .*", case$msg)
    )
    expect_identical(nrow(res), 0L)
    expect_null(attr(res, "convergence"))
  }
})

test_that("vids errors come before or after the solve, as in igraph", {
  edges <- oracle_example_edges()
  g <- igraph::graph_from_data_frame(edges, directed = TRUE)
  bad_w <- c(-1, 1, 1)
  warnings_of <- function(vids) {
    seen <- new.env()
    seen$messages <- character(0)
    res <- withCallingHandlers(
      compute_pagerank(edges, vids = vids, weights = bad_w),
      warning = function(w) {
        seen$messages <- c(seen$messages, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_identical(nrow(res), 0L)
    seen$messages
  }
  # Names, NA and whole numbers are checked first; the range after the
  # weights. One warning each time.
  for (case in list(
    list(vids = "Z", first = "vertex name"),
    list(vids = c(1, NA), first = "vertex name"),
    list(vids = 1.5, first = "integer"), list(vids = Inf, first = "integer"),
    list(vids = 9, first = "weights"), list(vids = 0, first = "weights")
  )) {
    ref <- tryCatch(
      igraph::page_rank(g, vids = case$vids, weights = bad_w),
      error = conditionMessage
    )
    expect_match(ref, case$first, ignore.case = TRUE)
    seen <- warnings_of(case$vids)
    expect_length(seen, 1L)
    if (case$first == "weights") {
      expect_match(seen, "weights must not be negative")
    } else {
      expect_no_match(seen, "weights")
    }
  }
})

test_that("an error in a `...` value keeps the solver-failure warning", {
  edges <- oracle_example_edges()
  for (opts in list(
    list(weights = quote(stop("boom"))), list(vids = quote(stop("boom")))
  )) {
    expect_warning(
      res <- do.call(compute_pagerank, c(list(edges), opts)),
      "igraph::page_rank computation failed: boom"
    )
    expect_identical(nrow(res), 0L)
    expect_null(attr(res, "convergence"))
  }
})

test_that("zero outgoing strength follows each weight_validation mode", {
  edges <- data.frame(
    from = c("A", "A", "B"), to = c("B", "C", "C"), w = c(0, 0, 1)
  )
  expect_error(
    compute_pagerank(edges, weight_col = "w"),
    "all-zero outgoing weights"
  )
  # A's outgoing weights are all zero: its row is the teleport row.
  trans <- oracle_transition(c("A", "B", "C"), edges$from, edges$to,
    weights = edges$w
  )
  expect_equal(unname(trans[1, ]), rep(1 / 3, 3))
  expected <- oracle_pagerank(trans, 0.85)
  expect_warning(
    res_warn <- compute_pagerank(edges,
      weight_col = "w",
      weight_validation = "warning"
    ),
    "all-zero outgoing weights"
  )
  res_none <- compute_pagerank(edges,
    weight_col = "w",
    weight_validation = "none"
  )
  for (res in list(res_warn, res_none)) {
    got <- stats::setNames(res$pagerank, res$node_name)
    expect_equal(got[c("A", "B", "C")], expected, tolerance = oracle_score_tol)
    expect_lt(attr(res, "convergence")$residual, oracle_residual_tol)
  }
})

test_that("permuting input rows keeps each vertex's score and prior", {
  edges <- data.frame(
    from = c("A", "B", "C", "A", "D"),
    to = c("B", "C", "A", "C", "A")
  )
  prior <- data.frame(url = c("A", "C", "D"), weight = c(10, 5, 1))
  base <- compute_pagerank(edges, prior_df = prior, prior_verbose = FALSE)
  perm <- compute_pagerank(edges[c(5, 3, 1, 4, 2), ],
    prior_df = prior[c(3, 1, 2), ], prior_verbose = FALSE
  )
  key <- function(df, col) stats::setNames(df[[col]], df$node_name)
  nodes <- base$node_name
  expect_equal(key(perm, "pagerank")[nodes], key(base, "pagerank")[nodes],
    tolerance = 1e-12
  )
  expect_equal(key(perm, "prior_weight")[nodes],
    key(base, "prior_weight")[nodes],
    tolerance = 1e-12
  )
  expect_lt(attr(perm, "convergence")$residual, oracle_residual_tol)
})

test_that("damping near and at one is checked separately", {
  edges <- oracle_example_edges()
  trans <- oracle_transition(c("A", "B", "C"), edges$from, edges$to)
  res <- compute_pagerank(edges, damping = 0.999)
  got <- stats::setNames(res$pagerank, res$node_name)
  # For d < 1 the L1 score error is bounded by residual / (1 - d).
  expect_equal(got[c("A", "B", "C")], oracle_pagerank(trans, 0.999),
    tolerance = 1e-8
  )
  expect_lt(attr(res, "convergence")$residual, oracle_residual_tol)

  # d = 1 on a strongly connected graph: ARPACK finds the stationary
  # distribution; PRPACK returns NaN, which the diagnostic must not pass.
  cyc <- data.frame(from = c("A", "B", "C", "A"), to = c("B", "C", "A", "C"))
  ar <- compute_pagerank(cyc, damping = 1, algo = "arpack")
  expect_equal(ar$pagerank, c(0.4, 0.2, 0.4), tolerance = 1e-9)
  expect_true(attr(ar, "convergence")$tol_met)
  expect_warning(
    pr <- compute_pagerank(cyc, damping = 1),
    "Damping factor is 1"
  )
  expect_true(all(is.nan(pr$pagerank)))
  expect_true(is.na(attr(pr, "convergence")$residual))
  expect_false(attr(pr, "convergence")$tol_met)
})

describe("an ARPACK answer that is no probability vector", {
  # Five pages, one nofollow link, one noindex page and one 404: with igraph
  # 2.3, ARPACK gives scores around 1e15 in about half of all runs (#56).
  bundle <- function() {
    u <- function(x) paste0("https://example.com/", x)
    screaming_frog_bundle(
      data.frame(
        Address = u(c("", "a", "b", "c", "d")),
        `Status Code` = c("200", "200", "200", "200", "404"),
        Indexability = rep(c("Indexable", "Non-Indexable"), c(3, 2)),
        `Indexability Status` = c("", "", "", "noindex", ""),
        check.names = FALSE
      ),
      data.frame(
        Type = "Hyperlink", Source = u(c("", "", "", "a", "b", "c", "a")),
        Destination = u(c("a", "b", "c", "", "", "a", "d")),
        Follow = c(rep("TRUE", 6), "FALSE"), check.names = FALSE
      ),
      "all_outlinks"
    )
  }
  # Each run's scores, or the error's message.
  runs <- function(...) {
    lapply(1:25, function(i) {
      tryCatch(
        suppressMessages(pagerank_screaming_frog(bundle(), ...))$pagerank,
        error = conditionMessage
      )
    })
  }

  it("stops, and never comes back as scores", {
    set.seed(56)
    right <- pagerank_screaming_frog(bundle())$pagerank
    solver <- list(
      list(algo = "arpack"), list(eps = 1e-8), list(eps = 0.5),
      list(niter = 500)
    )
    for (args in solver) {
      out <- do.call(runs, args)
      failed <- vapply(out, is.character, NA)
      # A repaired igraph may never fail here, which is fine too.
      for (message in out[failed]) {
        expect_match(
          message, "leave out `algo`, `eps` and `niter`", fixed = TRUE
        )
      }
      for (scores in out[!failed]) expect_equal(scores, right)
    }
  })

  it("may be a little below 0 when it is as good as `eps` asks", {
    # Pages without a share of the prior: their scores are 0 or close to it.
    set.seed(56)
    pages <- c("a", "b", "c", "d", "e")
    call <- list(
      data.frame(
        from = c("c", "d", "a", "a", "b"), to = c("e", "d", "d", "d", "c")
      ),
      vertices_df = data.frame(node_name = pages),
      prior_df = data.frame(url = pages, weight = c(0, 1, 0, 0, 0))
    )
    right <- do.call(compute_pagerank, call)$pagerank
    for (i in 1:10) {
      scores <- do.call(compute_pagerank, c(call, eps = 1e-8, algo = "arpack"))
      expect_equal(scores$pagerank, right, tolerance = 1e-6)
    }
  })

  it("is told from an approximate one", {
    check <- function(x, residual, tol = 1e-3, algo = "arpack",
                      damping = 0.85) {
      .stop_on_wrong_arpack(
        x, list(algo = algo, residual = residual, tol = tol), damping
      )
    }
    expect_silent(check(c(0.4, 0.6), 1e-16))
    expect_silent(check(c(0.4, 0.6), 0.1))
    expect_silent(check(c(-1e-7, 1 + 1e-7), 1e-7))
    expect_silent(check(c(-1e-7, 1 + 1e-7), 1e-9, tol = 1e-8))
    expect_error(check(c(-1e-5, 1), 1e-9, tol = 1e-8), "no valid scores")
    expect_silent(check(c(0.4, 0.6), 1e-13, tol = 1e-15))
    expect_silent(check(c(0.3, 0.7), 0.4, tol = 0.5))
    expect_silent(check(c(-3, 4), 9, algo = "prpack"))

    expect_error(check(c(-0.01, 1.01), 1e-3), "from -0.01 to 1.01")
    expect_error(check(c(-0.01, 1.01), 0.02, tol = 0.5), "from -0.01 to 1.01")
    expect_error(check(c(NaN, NaN), NaN), "no valid scores")
    expect_error(check(c(Inf, 0), NaN), "from 0 to Inf")
    expect_error(check(c(0.4, 0.6), 0.2), "residual of 0.2")
    expect_error(
      check(c(-2, 3), 4, damping = 1),
      "default solver and a `damping` below 1: leave out", fixed = TRUE
    )
  })
})
