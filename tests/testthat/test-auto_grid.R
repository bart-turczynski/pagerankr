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
      keep_hosts = list(NULL, c("a.com", "b.com"))
    )
    expect_named(grid, paste0(
      c(
        "fold_rules=lenient", "fold_rules=last", "fold_rules(loops=break_arrow)"
      ),
      rep(c("_keep_hosts=NULL", "_keep_hosts=a.com+b.com"), each = 3L)
    ))
    expect_identical(grid[[1L]], list(
      fold_rules = "lenient", keep_hosts = NULL
    ))
    expect_identical(grid[[5L]]$fold_rules, last)
    expect_identical(grid[[5L]]$keep_hosts, c("a.com", "b.com"))
  })

  it("takes `rurl_params` as one value, or a list of them", {
    keep <- list(protocol_handling = "keep")
    grid <- auto_grid(rurl_params = keep, damping = c(0.5, 0.85))
    expect_named(grid, paste0(
      "rurl_params=protocol_handling=keep_damping=", c(0.5, 0.85)
    ))
    expect_identical(grid[[2L]]$rurl_params, keep)
    two <- auto_grid(rurl_params = list(keep, list(www_handling = "keep")))
    expect_named(two, c(
      "rurl_params=protocol_handling=keep", "rurl_params=www_handling=keep"
    ))
  })

  it("takes a preset as one value, by name or as a bundle", {
    raw <- pr_preset("raw")
    one <- auto_grid(preset = raw, damping = c(0.5, 0.85))
    expect_named(one, c("preset=raw_damping=0.5", "preset=raw_damping=0.85"))
    expect_identical(one[[1L]]$preset, raw)
    ids <- c("preset=raw", "preset=content")
    expect_named(auto_grid(preset = c("raw", "content")), ids)
    expect_named(auto_grid(preset = list(raw, pr_preset("content"))), ids)
    # An edited bundle is no longer the preset, and shows what it holds.
    raw$drop_isolates_flag <- TRUE
    expect_named(auto_grid(preset = list(raw, pr_preset("raw"))), c(
      paste0(
        "preset=self_loops=keep+drop_isolates_flag=TRUE+nofollow_action=keep+",
        "fold_rules=fold_rules(out_of_scope=keep)"
      ),
      "preset=raw"
    ))
  })

  it("never gives two models one ID", {
    sweep <- function(...) auto_grid(link_weights = list(...))
    weights <- function(...) link_weights(placement_weights = c(...))
    expect_named(sweep(weights(nav = 0.1), weights(footer = 0.1)), c(
      "link_weights(placement_weights=c(nav=0.1))",
      "link_weights(placement_weights=c(footer=0.1))"
    ))
    expect_error(
      auto_grid(fold_rules = list("strict", strict = fold_rules("last_wins"))),
      "Two values of `fold_rules` give the model ID 'fold_rules=strict'",
      fixed = TRUE
    )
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

  it("errors on an argument given twice, as only the first would count", {
    twice <- stats::setNames(list(0.5, 0.85), c("damping", "damping"))
    expect_error(
      do.call(auto_grid, twice),
      "`auto_grid()` sets `damping` more than once.",
      fixed = TRUE
    )
  })
})
