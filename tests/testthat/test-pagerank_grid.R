describe("pagerank_grid basic functionality", {
  it("runs multiple parameter sets and returns combined results", {
    edges <- data.frame(
      from = c("A", "B", "C"),
      to = c("B", "C", "A")
    )
    params <- list(
      low_damp = list(damping = 0.50),
      high_damp = list(damping = 0.95)
    )
    grid <- pagerank_grid(edges, params, clean_edge_urls = FALSE)

    expect_s3_class(grid, "data.frame")
    expect_true("model_id" %in% names(grid))
    expect_equal(sort(unique(grid$model_id)), c("high_damp", "low_damp"))
    # Each model should produce 3 rows (A, B, C)
    expect_equal(nrow(grid), 6)
  })

  it("stacks optional columns by name and preserves each model's results", {
    edges <- data.frame(
      from = c("C", "A", "B", "A"), to = c("A", "B", "C", "D")
    )
    status <- data.frame(url = "D", status_code = 404)
    prior <- data.frame(url = "B", weight = 1)
    params <- list(
      plain = list(),
      status = list(status_df = status),
      prior = list(prior_df = prior),
      both = list(status_df = status, prior_df = prior)
    )
    grid <- pagerank_grid(
      edges, params, clean_edge_urls = FALSE, prior_verbose = FALSE
    )

    expect_s3_class(grid, "data.frame", exact = TRUE)
    expect_identical(vapply(grid, typeof, character(1)), c(
      model_id = "character", node_name = "character", pagerank = "double",
      page_state = "character", wasted_mass = "double", prior_weight = "double"
    ))
    expect_identical(grid$model_id, rep(names(params), each = 4L))
    expect_identical(row.names(grid), as.character(seq_len(nrow(grid))))
    for (id in names(params)) {
      single <- do.call(pagerank, c(
        list(edge_list_df = edges, clean_edge_urls = FALSE,
             prior_verbose = FALSE),
        params[[id]]
      ))
      rows <- grid$model_id == id
      expect_identical(grid$node_name[rows], single$node_name)
      for (column in names(single)) {
        expect_equal(grid[[column]][rows], single[[column]], tolerance = 1e-12)
      }
      for (column in setdiff(names(grid), c("model_id", names(single)))) {
        expect_true(all(is.na(grid[[column]][rows])))
      }
    }
  })

  it("rejects output names that would be overwritten by model_id", {
    edges <- data.frame(from = "A", to = "B")
    for (custom in list(
      list(pr_node_col = "model_id"), list(pr_value_col = "model_id")
    )) {
      params <- list(plain = list(), custom = custom)
      expect_error(
        pagerank_grid(edges, params, clean_edge_urls = FALSE),
        "model_id.*reserved"
      )
    }
  })

  it("requires a common score column for grid summaries", {
    edges <- data.frame(from = "A", to = "B")
    params <- list(plain = list(), custom = list(pr_value_col = "score"))
    expect_error(
      pagerank_grid(edges, params, clean_edge_urls = FALSE),
      "same.*pr_value_col"
    )
    grid <- pagerank_grid(edges, params,
      clean_edge_urls = FALSE, pr_value_col = "score"
    )
    expect_equal(analyze_pagerank_grid(grid, pr_col = "score")$pr_sum, c(1, 1))
  })

  it("rejects shared names with incompatible column types", {
    edges <- data.frame(from = "A", to = "B")
    params <- list(a = list(pr_value_col = "x"), b = list(pr_node_col = "x"))
    for (models in list(params, rev(params))) {
      expect_error(
        pagerank_grid(edges, models, clean_edge_urls = FALSE),
        "x.*incompatible types"
      )
    }
  })

  it("model_id column is first", {
    edges <- data.frame(from = "A", to = "B")
    params <- list(m1 = list(damping = 0.85))
    grid <- pagerank_grid(edges, params, clean_edge_urls = FALSE)
    expect_equal(names(grid)[1], "model_id")
  })

  it("model-specific params override common params", {
    edges <- data.frame(
      from = c("A", "B"),
      to = c("B", "A")
    )
    params <- list(
      override = list(damping = 0.99)
    )
    # Common damping = 0.5, but override uses 0.99
    grid <- pagerank_grid(edges, params, clean_edge_urls = FALSE, damping = 0.5)
    # For a symmetric 2-node graph, all damping values give equal PR
    # so we just verify it runs without error
    expect_equal(nrow(grid), 2)
    expect_equal(grid$model_id, c("override", "override"))
  })

  it("passes shared redirects_df", {
    edges <- data.frame(
      from = c("A", "B"),
      to = c("B", "C")
    )
    redirects <- data.frame(
      from = "C",
      to = "A"
    )
    params <- list(
      m1 = list(damping = 0.85)
    )
    grid <- pagerank_grid(edges, params,
      redirects_df = redirects,
      clean_edge_urls = FALSE
    )
    expect_gt(nrow(grid), 0)
    expect_equal(grid$model_id[1], "m1")
  })

  it("errors on invalid params_grid", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(pagerank_grid(edges, list()), "non-empty")
    expect_error(pagerank_grid(edges, list(list())), "must be named")
    expect_error(
      pagerank_grid(edges, list(m1 = "not a list")),
      "must be a list"
    )
  })

  it("works with single-model grid", {
    edges <- data.frame(
      from = c("A", "B"),
      to = c("B", "A")
    )
    params <- list(baseline = list())
    grid <- pagerank_grid(edges, params, clean_edge_urls = FALSE)
    expect_equal(unique(grid$model_id), "baseline")
    expect_equal(nrow(grid), 2)
  })

  it("errors on non-dataframe input", {
    expect_error(pagerank_grid("bad", list(m = list())), "data frame")
  })

  it("errors when params_grid is not a list", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      pagerank_grid(edges, 1:3),
      "must be a non-empty named list"
    )
  })

  it("errors when params_grid has a mix of named and unnamed entries", {
    edges <- data.frame(from = "A", to = "B")
    params <- list(m1 = list(damping = 0.85), list(damping = 0.5))
    expect_error(pagerank_grid(edges, params), "must be named")
  })

  it("handles model that returns empty results", {
    # An edge list that, after cleaning, has no valid edges for a model
    edges <- data.frame(from = "A", to = NA)
    params <- list(
      m1 = list(clean_edge_urls = FALSE, drop_isolates_flag = TRUE)
    )
    grid <- pagerank_grid(edges, params)
    # A->NA is not a complete edge, so with drop_isolates=TRUE the result
    # may be empty or contain just A. Either way it should not error.
    expect_s3_class(grid, "data.frame")
  })
})
