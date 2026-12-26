describe("compare_pagerank basic functionality", {
  it("performs full outer join and computes deltas", {
    pr_a <- data.frame(
      node_name = c("A", "B", "C"),
      pagerank = c(0.5, 0.3, 0.2)
    )
    pr_b <- data.frame(
      node_name = c("A", "B", "D"),
      pagerank = c(0.4, 0.35, 0.25)
    )
    result <- compare_pagerank(pr_a, pr_b)

    expect_s3_class(result, "data.frame")
    expect_equal(nrow(result), 4) # A, B, C, D
    expect_true(all(c(
      "node_name", "pagerank_a", "pagerank_b",
      "delta", "pct_change", "rank_a", "rank_b",
      "rank_delta"
    ) %in% names(result)))

    # A is in both: delta = 0.4 - 0.5 = -0.1
    a_row <- result[result$node_name == "A", ]
    expect_equal(a_row$pagerank_a, 0.5)
    expect_equal(a_row$pagerank_b, 0.4)
    expect_equal(a_row$delta, -0.1, tolerance = 1e-9)
    expect_equal(a_row$pct_change, -20, tolerance = 1e-9)

    # C is only in a
    c_row <- result[result$node_name == "C", ]
    expect_equal(c_row$pagerank_a, 0.2)
    expect_true(is.na(c_row$pagerank_b))

    # D is only in b
    d_row <- result[result$node_name == "D", ]
    expect_true(is.na(d_row$pagerank_a))
    expect_equal(d_row$pagerank_b, 0.25)
  })

  it("computes ranks correctly (1 = highest)", {
    pr_a <- data.frame(
      node_name = c("X", "Y", "Z"),
      pagerank = c(0.5, 0.3, 0.2)
    )
    pr_b <- data.frame(
      node_name = c("X", "Y", "Z"),
      pagerank = c(0.2, 0.5, 0.3)
    )
    result <- compare_pagerank(pr_a, pr_b)

    x_row <- result[result$node_name == "X", ]
    expect_equal(x_row$rank_a, 1) # highest PR in a
    expect_equal(x_row$rank_b, 3) # lowest PR in b

    y_row <- result[result$node_name == "Y", ]
    expect_equal(y_row$rank_a, 2)
    expect_equal(y_row$rank_b, 1)

    # rank_delta: rank_a - rank_b, positive = improved in b
    # For Y, rank_a minus rank_b yields one, meaning improved.
    expect_equal(y_row$rank_delta, 1)
    # For X, rank_a minus rank_b yields negative two, meaning worsened.
    expect_equal(x_row$rank_delta, -2)
  })

  it("attaches summary statistics as attribute", {
    pr_a <- data.frame(
      node_name = c("A", "B", "C"),
      pagerank = c(0.5, 0.3, 0.2)
    )
    pr_b <- data.frame(
      node_name = c("A", "B", "D"),
      pagerank = c(0.4, 0.35, 0.25)
    )
    result <- compare_pagerank(pr_a, pr_b)
    summary <- attr(result, "summary")

    expect_type(summary, "list")
    expect_true(all(c(
      "spearman_rho", "mean_abs_delta",
      "nodes_gained", "nodes_lost"
    ) %in% names(summary)))
    expect_equal(summary$nodes_gained, 1) # D
    expect_equal(summary$nodes_lost, 1) # C
    expect_type(summary$spearman_rho, "double")
    expect_type(summary$mean_abs_delta, "double")
    expect_gt(summary$mean_abs_delta, 0)
  })

  it("handles custom column names and labels", {
    pr_a <- data.frame(url = "X", pr = 0.5)
    pr_b <- data.frame(url = "X", pr = 0.8)
    result <- compare_pagerank(pr_a, pr_b,
      node_col = "url", pr_col = "pr",
      label_a = "base", label_b = "new"
    )
    expect_true("pr_base" %in% names(result))
    expect_true("pr_new" %in% names(result))
    expect_true("rank_base" %in% names(result))
    expect_true("rank_new" %in% names(result))
  })

  it("handles identical data frames", {
    pr <- data.frame(
      node_name = c("A", "B"),
      pagerank = c(0.6, 0.4)
    )
    result <- compare_pagerank(pr, pr)
    expect_true(all(result$delta == 0))
    expect_true(all(result$pct_change == 0))
    summary <- attr(result, "summary")
    expect_equal(summary$nodes_gained, 0)
    expect_equal(summary$nodes_lost, 0)
    expect_equal(summary$mean_abs_delta, 0, tolerance = 1e-9)
  })

  it("errors on missing columns", {
    bad <- data.frame(x = 1)
    good <- data.frame(
      node_name = "A",
      pagerank = 0.5
    )
    expect_error(compare_pagerank(bad, good), "not found")
    expect_error(compare_pagerank(good, bad), "not found")
  })

  it("errors on non-dataframe inputs", {
    expect_error(compare_pagerank("not_a_df", data.frame()), "data frame")
    good <- data.frame(
      node_name = "A",
      pagerank = 0.5
    )
    expect_error(compare_pagerank(good, "not_a_df"), "data frame")
  })

  it("errors when pr_col is missing from pr_a", {
    pr_a <- data.frame(node_name = "A", wrong = 0.5)
    pr_b <- data.frame(
      node_name = "A",
      pagerank = 0.5
    )
    expect_error(compare_pagerank(pr_a, pr_b), "not found")
  })

  it("errors when pr_col is missing from pr_b", {
    pr_a <- data.frame(
      node_name = "A",
      pagerank = 0.5
    )
    pr_b <- data.frame(node_name = "A", wrong = 0.5)
    expect_error(compare_pagerank(pr_a, pr_b), "not found")
  })
})

describe("compare_pagerank keys and missing scores", {
  it("joins by node, not by row order", {
    pr_a <- data.frame(
      node_name = c("A", "B", "C"), pagerank = c(0.5, 0.3, 0.2)
    )
    pr_b <- data.frame(
      node_name = c("C", "A", "B"), pagerank = c(0.1, 0.6, 0.3)
    )
    result <- compare_pagerank(pr_a, pr_b)
    a_row <- result[result$node_name == "A", ]
    expect_equal(a_row$delta, 0.1, tolerance = 1e-12)
    expect_equal(a_row$rank_a, 1L)
    expect_equal(a_row$rank_b, 1L)
    c_row <- result[result$node_name == "C", ]
    expect_equal(c_row$rank_a, 3L)
    expect_equal(c_row$rank_b, 3L)
  })

  it("errors on a duplicate node key, naming it", {
    pr_a <- data.frame(
      node_name = c("A", "A", "B"), pagerank = c(0.5, 0.2, 0.3)
    )
    pr_b <- data.frame(
      node_name = c("A", "B"), pagerank = c(0.4, 0.6)
    )
    expect_error(
      compare_pagerank(pr_a, pr_b),
      "Duplicate 'node_name' value in `pr_a`: 'A'"
    )
    expect_error(
      compare_pagerank(pr_b, pr_a),
      "Duplicate 'node_name' value in `pr_b`: 'A'"
    )
    expect_error(
      compare_pagerank(
        data.frame(url = c("X", "Y", "Y"), pr = 1:3),
        data.frame(url = "X", pr = 1),
        node_col = "url", pr_col = "pr"
      ),
      "Duplicate 'url' value in `pr_a`: 'Y'"
    )
  })

  it("names repeated missing node keys as missing, not as a node 'NA'", {
    pr_a <- data.frame(
      node_name = c("A", NA, NA), pagerank = c(0.5, 0.2, 0.3)
    )
    pr_b <- data.frame(node_name = c("A", "B"), pagerank = c(0.4, 0.6))
    expect_error(
      compare_pagerank(pr_a, pr_b),
      "`pr_a` has more than one missing (NA) 'node_name' value.",
      fixed = TRUE
    )
    one_na <- data.frame(node_name = c("A", NA), pagerank = c(0.5, 0.5))
    expect_no_error(compare_pagerank(one_na, pr_b))
  })

  it("keeps a NA rank for a NA score and counts the node as present", {
    pr_a <- data.frame(
      node_name = c("A", "B", "C", "D"), pagerank = c(0.5, NA, 0.2, 0.1)
    )
    pr_b <- data.frame(
      node_name = c("A", "B", "C"), pagerank = c(0.4, 0.3, 0.3)
    )
    result <- compare_pagerank(pr_a, pr_b)
    b_row <- result[result$node_name == "B", ]
    expect_true(is.na(b_row$rank_a))
    expect_equal(b_row$rank_b, 2L)
    expect_true(is.na(b_row$rank_delta))
    expect_true(is.na(b_row$delta))
    expect_equal(result$rank_a[result$node_name == "D"], 3L)
    s <- attr(result, "summary")
    expect_equal(s$nodes_gained, 0L)
    expect_equal(s$nodes_lost, 1L)
    expect_equal(s$mean_abs_delta, 0.1, tolerance = 1e-12)
    flipped <- attr(compare_pagerank(pr_b, pr_a), "summary")
    expect_equal(flipped$nodes_gained, 1L)
    expect_equal(flipped$nodes_lost, 0L)
  })

  it("compares two empty results", {
    empty <- data.frame(node_name = character(0), pagerank = numeric(0))
    result <- compare_pagerank(empty, empty)
    expect_identical(nrow(result), 0L)
    expect_equal(attr(result, "summary")$nodes_gained, 0L)
  })
})

describe("compare_pagerank() row order", {
  it("puts the largest change first, equal ones by name, gaps last", {
    a <- data.frame(
      node_name = c("up", "Down", "big", "lost", "none", "Gap"),
      pagerank = c(0.1, 0.3, 0.2, 0.1, 0.2, NA)
    )
    b <- data.frame(
      node_name = c("up", "Down", "big", "new", "none", "Gap"),
      pagerank = c(0.2, 0.2, 0.05, 0.1, 0.2, 0.1)
    )
    expected <- c("big", "Down", "up", "none", "Gap", "lost", "new")
    expect_identical(compare_pagerank(a, b)$node_name, expected)
    expect_identical(compare_pagerank(a[6:1, ], b[6:1, ])$node_name, expected)
  })
})
