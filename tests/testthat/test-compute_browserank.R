test_that("time shares solve the continuous-time balance equations", {
  edges <- data.frame(
    src = c("B", "A", "A", "A", "B", NA),
    dst = c("B", "C", "B", "B", "A", "X"),
    count = c(1, 1, 2, 1, 1, NA)
  )
  entrances <- data.frame(url = c("A", "B", "A"), weight = c(2, 1, 1))
  exits <- c(B = 0.6, C = 0, A = 0.2)
  dwell <- c(C = 5, A = 2, B = 4)
  # A follows links 80% of the time, split 3:1 between B and C.
  # B follows A or itself equally. Dangling C always resets 3:1 to A/B.
  # Divide off-diagonal transition probabilities by each mean visit time.
  generator <- rbind(
    A = c(-0.425, 0.325, 0.1),
    B = c(0.1625, -0.1625, 0),
    C = c(0.15, 0.05, -0.2)
  )
  equations <- t(generator)
  equations[3, ] <- 1
  expected <- solve(equations, c(0, 0, 1))

  for (rows in list(1:6, c(2:6, 1))) {
    out <- compute_browserank(edges[rows, ], exits, dwell,
      prior_df = entrances, weight_col = "count",
      from_col = "src", to_col = "dst"
    )
    time <- stats::setNames(out$browserank, out$node_name)[names(expected)]
    expect_equal(time, expected, tolerance = 1e-11)
    expect_lt(max(abs(crossprod(generator, time))), 1e-12)
    expect_true(all(is.finite(time) & time >= 0))
    expect_equal(sum(time), 1)
    first <- if (rows[1] == 1) c("B", "A", "C") else c("A", "B", "C")
    expect_identical(out$node_name, first)
    expect_equal(out$prior_weight[match(names(expected), first)],
      c(0.75, 0.25, 0)
    )
    expect_true(attr(out, "convergence")$tol_met)
  }
})

test_that("constant times recover visits and uniform exits give weighted PR", {
  edges <- data.frame(from = c("A", "A", "B"), to = c("B", "C", "A"),
    w = c(7, 2, 1)
  )
  vertices <- data.frame(node_name = c("C", "D", "B", "A"))
  prior <- data.frame(url = c("D", "A"), weight = c(3, 2))
  times <- c(B = 8, D = 8, A = 8, C = 8)
  uniform <- c(A = 0.15, B = 0.15, C = 0.15, D = 0.15)
  for (q in list(uniform, c(C = 0, B = 0.3, D = 1, A = 0.2))) {
    out <- compute_browserank(edges, q, times, vertices, prior, "w")
    ref <- compute_exit_pagerank(edges, q, vertices, prior, "w")
    expect_identical(out$node_name, vertices$node_name)
    idx <- match(ref$node_name, out$node_name)
    expect_equal(out$visit_share[idx], ref$pagerank, tolerance = 1e-11)
    expect_equal(out$browserank[idx], ref$pagerank, tolerance = 1e-11)
    if (identical(q, uniform)) {
      pr <- compute_pagerank(edges, vertices, damping = 0.85,
        prior_df = prior, weight_col = "w"
      )
      expect_equal(out$browserank[match(pr$node_name, out$node_name)],
        pr$pagerank, tolerance = 1e-10
      )
    }
  }
})

test_that("residence is invariant to units, even at floating point limits", {
  vertices <- data.frame(page = c("B", "A", "C"))
  exits <- c(C = 0, A = 0, B = 0)
  prior <- data.frame(url = c("A", "B"), weight = c(3, 1))
  tiny <- .Machine$double.xmin * .Machine$double.eps
  big <- .Machine$double.xmax
  for (unit in c(tiny, 1, 1000, big / 2)) {
    out <- compute_browserank(data.frame(), exits,
      c(A = unit, B = 2 * unit, C = big), vertices, prior,
      vertex_col_name = "page"
    )
    expect_identical(out$node_name, vertices$page)
    expect_equal(out$visit_share, c(0.25, 0.75, 0))
    expect_equal(out$browserank, c(0.4, 0.6, 0), tolerance = 1e-12)
  }
  equal <- compute_browserank(data.frame(), exits, c(A = tiny, B = tiny,
    C = tiny
  ), vertices, vertex_col_name = "page")
  expect_equal(equal$browserank, rep(1 / 3, 3))
  empty <- compute_browserank(data.frame(), numeric(), numeric())
  expect_identical(empty, data.frame(node_name = character(),
    visit_share = numeric(), browserank = numeric()
  ))
})

test_that("small changes in visits can matter for time shares", {
  edges <- data.frame(from = c("A", "A", "B", "C"),
    to = c("A", "B", "C", "D"), w = c(1e300, 1, 1, 1)
  )
  exits <- c(A = 0, B = 0, C = 0, D = 0)
  times <- c(A = 1, B = 1, C = 1, D = 1e300)
  prior <- data.frame(url = "A", weight = 1)
  out <- compute_browserank(edges, exits, times, prior_df = prior,
    weight_col = "w"
  )
  expect_equal(out$browserank[c(1, 4)], c(0.5, 0.5), tolerance = 1e-12)
  expect_true(attr(out, "convergence")$tol_met)
  expect_gte(attr(out, "convergence")$iters, 3L)

  # A tiny transient visit to B halves on each step. After step one the
  # ordinary visit residual is 1e-15, but B still holds half the time.
  transient <- data.frame(from = c("B", "B", "A"), to = c("B", "A", "A"))
  starts <- data.frame(url = c("A", "B"), weight = c(1e15, 2))
  expect_warning(
    capped <- compute_browserank(transient, c(A = 0, B = 0),
      c(A = 1, B = 1e15), prior_df = starts, niter = 1
    ),
    "BrowseRank did not converge"
  )
  expect_false(attr(capped, "convergence")$tol_met)
  expect_lt(attr(capped, "convergence")$residual, 1e-12)
  expect_equal(attr(capped, "convergence")$dwell_residual, 0.25)
  expect_equal(capped$browserank, c(0.5, 0.5))
  fit <- compute_browserank(transient, c(A = 0, B = 0), c(A = 1, B = 1e15),
    prior_df = starts
  )
  expect_lt(fit$browserank[1], 3e-12)
})

test_that("a rare path can change time shares after all pages are reached", {
  edges <- data.frame(
    from = c("A", "A", "A", "A", "B", "C"),
    to = c("A", "B", "C", "D", "C", "D"),
    w = c(1, 1e-15, 1e-30, 1e-30, 1, 1)
  )
  exits <- c(A = 0, B = 0, C = 0, D = 0)
  times <- c(A = 1, B = 1, C = 1, D = 1e15)
  out <- compute_browserank(edges, exits, times,
    prior_df = data.frame(url = "A", weight = 1), weight_col = "w"
  )
  # For each A visit, all three routes to D together contribute about
  # 1e-15 visits to D. The two tiny shortcuts arrive before the main flow.
  expect_equal(out$browserank[out$node_name == "D"], 0.5, tolerance = 1e-12)
  expect_true(attr(out, "convergence")$tol_met)

  # With positive entrances everywhere solve the damped visit equations.
  edges <- data.frame(
    from = c("A", "A", "B", "C", "D"), to = c("A", "B", "C", "D", "A"),
    w = c(1e13, 1, 1, 1, 1)
  )
  starts <- data.frame(url = names(times), weight = c(1e20, 1, 1, 1))
  times["D"] <- 8e13
  out <- compute_browserank(edges, exits + 0.5, times,
    prior_df = starts, weight_col = "w"
  )
  walk <- rbind(
    A = c(1e13, 1, 0, 0) / (1e13 + 1), B = c(0, 0, 1, 0),
    C = c(0, 0, 0, 1), D = c(1, 0, 0, 0)
  )
  p <- starts$weight / sum(starts$weight)
  visits <- solve(diag(4) - 0.5 * t(walk), 0.5 * p)
  mass <- times * visits
  scores <- stats::setNames(out$browserank, out$node_name)
  expect_equal(scores[names(times)], mass / sum(mass), tolerance = 1e-11)
  expect_true(attr(out, "convergence")$tol_met)
})

test_that("positive visit probabilities cannot silently round to zero", {
  exits <- c(A = 0, B = 0)
  times <- c(A = 1e-200, B = 1e200)
  prior <- data.frame(url = c("A", "B"), weight = c(1e200, 1e-200))
  expect_error(compute_browserank(data.frame(), exits, times,
    vertices_df = data.frame(node_name = names(times)), prior_df = prior
  ), "underflow")
  edges <- data.frame(from = "A", to = c("A", "B"), w = prior$weight)
  expect_error(compute_browserank(edges, exits, times,
    prior_df = data.frame(url = "A", weight = 1), weight_col = "w"
  ), "underflow")
  # The transition is representable but the flow into B is too small.
  edges$w <- c(1, 1e-200)
  prior$weight <- c(1e-200, 1)
  expect_error(compute_browserank(edges, exits, times,
    prior_df = prior, weight_col = "w"
  ), "underflow")
})

test_that("a cycling visit walk returns the last iterate with a warning", {
  edges <- data.frame(from = c("A", "B"), to = c("B", "A"))
  expect_warning(
    out <- compute_browserank(edges, c(A = 0, B = 0), c(B = 3, A = 1),
      prior_df = data.frame(url = "A", weight = 1), niter = 3
    ),
    "BrowseRank did not converge"
  )
  expect_equal(out$browserank, c(0, 1))
  conv <- attr(out, "convergence")
  expect_false(conv$tol_met)
  expect_identical(conv$iters, 3L)
  expect_equal(conv$residual, 2)
})

test_that("dwell means and graph inputs must be unambiguous", {
  edges <- data.frame(from = "A", to = "B")
  q <- c(A = 0, B = 1)
  times <- c(A = 1, B = 2)
  for (bad in list(
    NULL, numeric(), unname(times), c(A = 1), c(times, C = 3), c(A = 1, C = 2),
    stats::setNames(times, c("A", "A")), stats::setNames(times, c("", "B")),
    stats::setNames(times, c("A", NA)), c(A = 0, B = 1), c(A = -1, B = 1),
    c(A = Inf, B = 1), c(A = NA, B = 1), c(A = NaN, B = 1),
    c(A = "1", B = "2"), c(A = TRUE, B = TRUE), matrix(times),
    structure(times, class = "integer64")
  )) {
    expect_error(compute_browserank(edges, q, bad), "dwell_time")
  }
  expect_error(compute_browserank(edges, structure(q, class = "integer64"),
    times
  ), "exit_prob")
  edges$w <- structure(1, class = "integer64")
  expect_error(compute_browserank(edges, q, times, weight_col = "w"),
    "plain numeric"
  )
  prior <- data.frame(url = "A")
  prior$weight <- edges$w
  expect_error(compute_browserank(edges, q, times, prior_df = prior),
    "plain numeric"
  )
  expect_error(compute_browserank(edges, q, times, to_col = "from"),
    "distinct"
  )
  names(edges)[3] <- "to"
  expect_error(compute_browserank(edges, q, times), "distinct")
})
