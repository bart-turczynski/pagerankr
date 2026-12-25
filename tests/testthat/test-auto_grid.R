describe("auto_grid", {
  it("generates all combinations of parameters", {
    grid <- auto_grid(damping = c(0.85, 0.95), self_loops = c("drop", "keep"))
    expect_length(grid, 4)
    expect_true(all(vapply(grid, is.list, logical(1))))
    # Check all combinations exist
    dampings <- vapply(grid, function(x) x$damping, numeric(1))
    loops <- vapply(grid, function(x) x$self_loops, character(1))
    expect_equal(sort(unique(dampings)), c(0.85, 0.95))
    expect_equal(sort(unique(loops)), c("drop", "keep"))
  })

  it("generates descriptive model IDs", {
    grid <- auto_grid(damping = c(0.5, 0.9))
    expect_true("damping=0.5" %in% names(grid))
    expect_true("damping=0.9" %in% names(grid))
  })

  it("works with a single parameter", {
    grid <- auto_grid(damping = c(0.7, 0.85, 0.95))
    expect_length(grid, 3)
  })

  it("integrates with pagerank_grid()", {
    edges <- data.frame(
      from = c("A", "B"),
      to = c("B", "A")
    )
    grid_params <- auto_grid(damping = c(0.5, 0.85))
    result <- pagerank_grid(edges, grid_params, clean_urls = FALSE)
    expect_length(unique(result$model_id), 2)
    expect_equal(nrow(result), 4) # 2 models x 2 nodes
  })

  it("takes a settings object as one value, with a readable model ID", {
    rules <- fold_rules(duplicates = "last_wins", loops = "prune_loop")
    grid <- auto_grid(fold_rules = rules, damping = c(0.5, 0.85))
    expect_named(grid, paste0(
      "fold_rules(duplicates=last_wins, loops=prune_loop)_damping=",
      c(0.5, 0.85)
    ))
    expect_identical(grid[[1L]]$fold_rules, rules)
  })

  it("takes a list of values, named or not", {
    last <- fold_rules(duplicates = "last_wins")
    grid <- auto_grid(
      fold_rules = list("lenient", last = last, fold_rules(loops = "break")),
      accepted_placements = list(NULL, c("content", "nav"))
    )
    expect_named(grid, paste0(
      c(
        "fold_rules=lenient", "fold_rules=last", "fold_rules(loops=break_arrow)"
      ),
      rep(c("_accepted_placements=NULL", "_accepted_placements=content+nav"),
        each = 3L
      )
    ))
    expect_identical(grid[[1L]], list(
      fold_rules = "lenient", accepted_placements = NULL
    ))
    expect_identical(grid[[5L]]$fold_rules, last)
    expect_identical(grid[[5L]]$accepted_placements, c("content", "nav"))
  })

  it("sweeps settings through pagerank_grid()", {
    edges <- data.frame(from = c("A", "B"), to = c("B", "A"))
    redirects <- data.frame(from = c("B", "B"), to = c("C", "D"))
    models <- auto_grid(fold_rules = list(
      first = fold_rules("first_wins"), last = fold_rules("last_wins")
    ))
    result <- pagerank_grid(edges, models, redirects, clean_urls = FALSE)
    expect_setequal(
      result$node_name[result$model_id == "fold_rules=last"], c("A", "D")
    )
  })

  it("errors on unnamed or empty arguments", {
    expect_error(auto_grid(), "At least one")
    expect_error(auto_grid(c(0.5, 0.85)), "must be named")
  })
})
