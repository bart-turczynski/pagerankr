describe("analyze_pagerank_grid", {
  it("computes metrics for each model in a grid result", {
    edges <- data.frame(
      from = c("A", "B", "C"),
      to = c("B", "C", "A")
    )
    params <- list(
      low = list(damping = 0.5),
      high = list(damping = 0.95)
    )
    grid <- pagerank_grid(edges, params, clean_urls = FALSE)
    analysis <- analyze_pagerank_grid(grid)

    expect_s3_class(analysis, "data.frame")
    expect_equal(nrow(analysis), 2)
    expect_true(all(c(
      "model_id", "num_nodes", "pr_sum", "pr_max",
      "pr_gini", "pr_entropy", "pr_top10_share"
    ) %in%
      names(analysis)))
    expect_equal(sort(analysis$model_id), c("high", "low"))
    # Each model has 3 nodes
    expect_true(all(analysis$num_nodes == 3))
    # PR sums to ~1 for standard graphs
    expect_true(all(abs(analysis$pr_sum - 1) < 0.01))
  })

  it("handles single-model grids", {
    grid <- data.frame(
      model_id = rep("only", 3),
      node_name = c("A", "B", "C"),
      pagerank = c(0.5, 0.3, 0.2)
    )
    analysis <- analyze_pagerank_grid(grid)
    expect_equal(nrow(analysis), 1)
    expect_equal(analysis$model_id, "only")
    expect_equal(analysis$num_nodes, 3)
    expect_equal(analysis$pr_max, 0.5)
  })

  it("errors on missing columns", {
    bad <- data.frame(x = 1)
    expect_error(analyze_pagerank_grid(bad), "not found")
  })

  it("errors on non-dataframe input", {
    expect_error(analyze_pagerank_grid("not_a_df"), "data frame")
  })

  it("errors when model_id_col is missing", {
    df <- data.frame(pagerank = 0.5)
    expect_error(analyze_pagerank_grid(df), "not found")
  })

  it("errors when pr_col is missing", {
    df <- data.frame(model_id = "m1", wrong = 0.5)
    expect_error(analyze_pagerank_grid(df), "not found")
  })
})

describe("analyze_pagerank_grid() with a reference", {
  grid <- data.frame(
    model_id = rep(c("a", "b", "c"), each = 4),
    node_name = c("w", "x", "y", "z")[c(1:4, 4:1, 1, 2, 3, 3)],
    pagerank = c(0.4, 0.3, 0.2, 0.1, 0.4, 0.3, 0.2, 0.1, 0.5, 0.2, 0.2, 0.1)
  )
  grid$node_name[12] <- "new"

  it("compares every model's ranking with that one", {
    out <- analyze_pagerank_grid(grid, reference = "a", top_k = 2)
    expect_equal(out$spearman_rho[1:2], c(1, -1))
    expect_equal(out$top_k_overlap, c(1, 0, 1))
    expect_equal(out$mean_abs_delta[1:2], c(0, 0.2))
    expect_identical(out[1:7], analyze_pagerank_grid(grid))
    # More pages asked for than there are: all of them count.
    wide <- analyze_pagerank_grid(grid, reference = "a", top_k = 10)
    expect_equal(wide$top_k_overlap, c(1, 1, 0.75))
  })

  it("agrees with pagerank_stability()", {
    edges <- data.frame(
      from = c("A", "B", "C", "A", "D", "E", "E"),
      to = c("B", "C", "A", "C", "A", "D", "B")
    )
    sweep <- list(low = list(damping = 0.5), usual = list(damping = 0.85))
    grid <- pagerank_grid(edges, sweep, clean_urls = FALSE)
    out <- analyze_pagerank_grid(grid, reference = "usual", top_k = 2)
    by_damping <- pagerank_stability(
      edges, damping = c(0.5, 0.85), top_k = 2, clean_urls = FALSE
    )
    same <- c("spearman_rho", "mean_abs_delta", "top_k_overlap")
    expect_equal(out[same], by_damping[same], ignore_attr = TRUE)
  })

  it("does not depend on the order of the rows", {
    out <- analyze_pagerank_grid(grid, reference = "a", top_k = 2)
    turned <- grid[order(grid$model_id, grid$node_name), ]
    expect_equal(
      analyze_pagerank_grid(turned, reference = "a", top_k = 2), out
    )
  })

  it("settles ties by name and leaves out pages without a score", {
    ties <- data.frame(
      model_id = rep(c("a", "b"), each = 4),
      node_name = c("w", "x", "y", "z", "z", "y", "x", "w"),
      # x and y differ only by what the solver can't tell apart.
      pagerank = c(0.4, 0.2, 0.2 + 1e-12, 0.2, 0.3, 0.2, 0.2, NA)
    )
    out <- analyze_pagerank_grid(ties, reference = "a", top_k = 2)
    expect_equal(out$top_k_overlap, c(1, 0.5)) # w, x against z, x
    out <- analyze_pagerank_grid(ties, reference = "a", top_k = Inf)
    expect_equal(out$top_k_overlap, c(1, 2 / 3)) # w, x, y against z, x, y
  })

  it("needs a known model, a node column and a whole number of pages", {
    expect_error(analyze_pagerank_grid(grid, reference = "d"), "a, b, c")
    expect_error(
      analyze_pagerank_grid(grid, reference = "a", top_k = 0), "top_k"
    )
    expect_error(
      analyze_pagerank_grid(grid, reference = "a", node_col = "url"), "url"
    )
    expect_error(
      analyze_pagerank_grid(grid, reference = "a", node_col = NULL), "node_col"
    )
  })
})
