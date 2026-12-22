test_that("implicit weights do not materialize named edge endpoints", {
  g <- igraph::graph_from_data_frame(oracle_example_edges())
  weighted <- igraph::set_edge_attr(g, "weight", value = c(9, 1, 2))
  calls <- new.env()
  calls$n <- 0L
  original <- igraph::ends
  local_mocked_bindings(
    ends = function(...) {
      calls$n <- calls$n + 1L
      original(...)
    },
    .package = "igraph"
  )

  # Calibrate without requiring E() to construct names on every igraph.
  invisible(igraph::ends(g, es = seq_len(igraph::ecount(g))))
  expect_gt(calls$n, 0L)
  calls$n <- 0L
  expect_identical(.effective_pagerank_weights(g), rep(1, 3))
  expect_identical(.effective_pagerank_weights(weighted), c(9, 1, 2))
  expect_identical(calls$n, 0L)
})

test_that("weight selection remains exact and explicit weights take priority", {
  empty <- igraph::make_empty_graph(2)
  expect_identical(.effective_pagerank_weights(empty), numeric())
  g <- igraph::graph_from_data_frame(oracle_example_edges())
  g <- igraph::set_edge_attr(g, "weight_extra", value = 5:7)
  expect_identical(.effective_pagerank_weights(g), rep(1, 3))
  for (w in list(3:1, c(NA, 2, 1), rep(NA_real_, 3))) {
    weighted <- igraph::set_edge_attr(g, "weight", value = w)
    expected <- if (all(is.na(w))) rep(1, 3) else as.numeric(w)
    expect_identical(.effective_pagerank_weights(weighted), expected)
    expect_identical(.effective_pagerank_weights(weighted, NA), rep(1, 3))
    expect_identical(.effective_pagerank_weights(weighted, 7:9), c(7, 8, 9))
  }
})

test_that("filtered reversed weights diagnose the full walk before vids", {
  edges <- data.frame(
    from = c("B", NA, "B", "A", "C"), to = c("A", "C", "A", "A", "A"),
    w = c(2, 99, 3, 5, 1)
  )
  # After reversal A has parallel links to B, a loop and a link to C.
  # Both B and C are dangling on the directed walk.
  graph <- .build_pagerank_input(
    edges, NULL, "node_name", "from", "to", "w", NULL,
    sqrt(.Machine$double.eps), "error", TRUE
  )
  expect_identical(.effective_pagerank_weights(graph), c(2, 3, 5, 1))
  nodes <- c("A", "B", "C")
  vids <- c("C", "A")
  for (directed in c(TRUE, FALSE)) {
    trans <- oracle_transition(
      nodes, rep("A", 4), c("B", "B", "A", "C"), c(2, 3, 5, 1), directed
    )
    expected <- oracle_pagerank(trans, 0.85)
    score <- function(...) compute_pagerank(
      edges, weight_col = "w", reverse = TRUE, directed = directed, ...
    )
    expect_no_warning(full <- score())
    expect_no_warning(part <- score(vids = vids))
    expect_identical(full$node_name, nodes)
    expect_identical(part$node_name, vids)
    expect_equal(full$pagerank, unname(expected[full$node_name]),
                 tolerance = oracle_score_tol)
    expect_equal(part$pagerank, unname(expected[part$node_name]),
                 tolerance = oracle_score_tol)
    conv <- attr(full, "convergence")
    expect_lt(conv$residual, oracle_residual_tol)
    expect_identical(attr(part, "convergence"), conv)
  }
})
