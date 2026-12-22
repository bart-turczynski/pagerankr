test_that("each source resets its own share to the entrance distribution", {
  edges <- data.frame(
    from = c("B", "A", "A", "A", "B", NA),
    to = c("B", "C", "B", "B", "A", "X"),
    w = c(1, 1, 2, 1, 1, NA)
  )
  exits <- c(C = 0, B = 0.6, A = 0.2)
  prior <- ga4_entrance_teleport(data.frame(
    url = c("B", "A", "A"), entrances = c(1, 1, 2)
  ))
  # A splits continuation 3:1 between B and C. B splits it evenly between
  # itself and A. C always restarts. Entrances split 3:1 between A and B.
  walk <- rbind(
    A = c(0.15, 0.65, 0.20),
    B = c(0.65, 0.35, 0),
    C = c(0.75, 0.25, 0)
  )
  equations <- diag(3) - t(walk)
  equations[3, ] <- 1
  expected <- solve(equations, c(0, 0, 1))

  for (rows in list(1:6, c(2:6, 1))) {
    result <- compute_exit_pagerank(edges[rows, ], exits,
      weight_col = "w", prior_df = prior
    )
    keys <- if (rows[1] == 1) c("B", "A", "C") else c("A", "B", "C")
    expect_identical(result$node_name, keys)
    scores <- stats::setNames(result$pagerank, result$node_name)
    x <- scores[rownames(walk)]
    expect_equal(x, expected, tolerance = 1e-11)
    expect_true(all(x >= 0))
    expect_equal(sum(x), 1)
    expect_equal(result$prior_weight[match(rownames(walk), keys)],
      c(0.75, 0.25, 0)
    )
    conv <- attr(result, "convergence")
    expect_s3_class(conv, "pagerank_convergence")
    expect_identical(conv$algo, "power")
    expect_true(conv$tol_met)
    residual <- sum(abs(drop(crossprod(walk, x)) - x))
    expect_lt(abs(conv$residual - residual), 1e-15)
  }
})

test_that("uniform exits reproduce ordinary and personalized PageRank", {
  edges <- data.frame(
    from = c("B", "A", "A"), to = c("A", "C", "B"), w = c(1, 2, 7)
  )
  vertices <- data.frame(node_name = c("C", "D", "B", "A"))
  prior <- data.frame(url = c("A", "D"), weight = c(2, 3))
  for (p in list(NULL, prior)) {
    ref <- compute_pagerank(edges, vertices, damping = 0.85,
      weight_col = "w", prior_df = p
    )
    exits <- c(A = 0.15, B = 0.15, C = 0.15, D = 0.15)
    out <- compute_exit_pagerank(edges, exits, vertices,
      prior_df = p, weight_col = "w"
    )
    expect_identical(out$node_name, vertices$node_name)
    expect_named(out, names(ref))
    expect_equal(out$pagerank[match(ref$node_name, out$node_name)],
      ref$pagerank, tolerance = 1e-10
    )
  }
})

test_that("full exit, isolates and empty inputs follow entrance semantics", {
  edges <- data.frame(from = "A", to = "B")
  prior <- data.frame(url = c("B", "A"), weight = c(3, 1))
  out <- compute_exit_pagerank(edges, c(B = 1, A = 1), prior_df = prior)
  expect_equal(out$pagerank, c(0.25, 0.75))
  isolates <- compute_exit_pagerank(data.frame(), c(A = 0, B = 0),
    vertices_df = data.frame(node_name = c("B", "A")), prior_df = prior
  )
  expect_equal(isolates$pagerank, c(0.75, 0.25))
  expect_warning(
    fallback <- compute_exit_pagerank(edges, c(B = 1, A = 1),
      prior_df = data.frame(url = "unknown", weight = 1)
    ),
    "falling back to uniform"
  )
  expect_equal(fallback$pagerank, c(0.5, 0.5))
  empty <- compute_exit_pagerank(data.frame(), numeric())
  expect_identical(empty, compute_pagerank(data.frame()))
})

test_that("capped iteration reports the residual of the returned scores", {
  edges <- data.frame(from = c("A", "B"), to = c("B", "A"))
  prior <- data.frame(url = "A", weight = 1)
  # From A the first step gives (0.25, 0.75), then (0.8125, 0.1875).
  expect_warning(
    out <- compute_exit_pagerank(edges, c(A = 0.25, B = 0),
      prior_df = prior, niter = 1
    ),
    "did not converge"
  )
  expect_equal(out$pagerank, c(0.25, 0.75))
  conv <- attr(out, "convergence")
  expect_false(conv$tol_met)
  expect_identical(conv$iters, 1L)
  expect_equal(conv$residual, 1.125)
  expect_warning(
    cycle <- compute_exit_pagerank(edges, c(A = 0, B = 0),
      prior_df = prior, niter = 3
    ),
    "did not converge"
  )
  expect_equal(cycle$pagerank, c(0, 1))
  expect_equal(attr(cycle, "convergence")$residual, 2)
})

test_that("many parallel links preserve a stationary walk's residual", {
  # Tighten eps to expose sequential rounding on a small fixture. Each
  # vertex sends half its mass to each target, even with fractional weights.
  edges <- data.frame(
    from = rep(c("A", "B"), each = 2000),
    to = rep(c("B", "A"), 2000),
    w = 0.1
  )
  for (weight in list(NULL, "w")) {
    result <- compute_exit_pagerank(edges, c(A = 0, B = 0),
      weight_col = weight, eps = 1e-14, niter = 2
    )
    expect_equal(result$pagerank, c(0.5, 0.5))
    conv <- attr(result, "convergence")
    expect_true(conv$tol_met)
    expect_identical(conv$iters, 1L)
    expect_lte(conv$residual, 1e-14)
  }
})

test_that("invalid exit maps, counts, weights and controls are rejected", {
  edges <- data.frame(from = "A", to = "B", w = 0)
  exits <- c(A = 0, B = 1)
  for (bad in list(
    unname(exits), c(A = 0), stats::setNames(exits, c("A", "A")),
    c(A = 0, C = 1), structure(exits, class = "integer64"),
    c(exits, C = 0), c(A = NA, B = 1), c(A = Inf, B = 0),
    c(A = -0.1, B = 0), c(A = 0, B = 2), c(A = "1", B = "0")
  )) {
    expect_error(compute_exit_pagerank(edges, bad), "exit_prob")
  }
  for (w in c(-1, Inf, NA)) {
    expect_error(compute_exit_pagerank(edges, exits,
      prior_df = data.frame(url = "A", weight = w)
    ), "prior_df")
  }
  expect_error(compute_exit_pagerank(edges, exits, weight_col = "w"),
    "all-zero"
  )
  expect_error(compute_exit_pagerank(edges, exits, niter = 1.5), "niter")
  expect_error(compute_exit_pagerank(edges, exits, eps = 0), "eps")
})
