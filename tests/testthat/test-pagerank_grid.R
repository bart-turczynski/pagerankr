# Count one entry to the cleaning stage per preparation, and retain each
# report before stacking drops its individual diagnostics.
grid_probe <- function() {
  seen <- new.env(parent = emptyenv())
  seen$count <- 0L
  seen$reports <- list()
  clean <- .pagerank_clean_inputs
  report <- .pagerank_report
  local_mocked_bindings(
    .pagerank_clean_inputs = function(...) {
      seen$count <- seen$count + 1L
      clean(...)
    },
    .pagerank_report = function(...) {
      result <- report(...)
      seen$reports <- c(seen$reports, list(result))
      result
    },
    .env = parent.frame()
  )
  seen
}

describe("pagerank_grid graph preparation", {
  edges <- data.frame(
    from = c("C", "A", "B", "A", "A"), to = c("A", "B", "C", "D", "A")
  )

  it("prepares once but scores and diagnoses every effective damping", {
    prior <- data.frame(url = c("C", "B"), value = c(1, 3))
    common <- list(
      edge_list_df = edges, clean_urls = FALSE,
      preset = list(self_loops = "drop"),
      status_df = data.frame(url = "D", status_code = 404),
      prior_df = prior,
      prior_rules = prior_rules(verbose = FALSE, weight_col = "value")
    )
    params <- list(
      low = list(damping = 0.5), shared = list(self_loops = "drop"),
      high = list(damping = 0.95), again = list(damping = 0.5),
      default = list(damping = NULL)
    )
    expected <- lapply(c(0.5, 0.7, 0.95, 0.5, 0.85), function(d) {
      do.call(pagerank, c(common, list(damping = d)))
    })
    seen <- grid_probe()
    grid <- do.call(pagerank_grid, c(
      common, list(params_grid = params, damping = 0.7)
    ))
    expect_identical(seen$count, 1L)
    expect_equal(seen$reports, expected, tolerance = 1e-12)
    expect_identical(grid$model_id, rep(names(params), each = 4L))
    for (i in seq_along(params)) {
      rows <- grid$model_id == names(params)[i]
      single <- expected[[i]]
      expect_identical(grid$node_name[rows], single$node_name)
      by_name <- match(single$node_name, grid$node_name[rows])
      for (column in names(single)) {
        expect_equal(
          grid[[column]][rows][by_name], single[[column]], tolerance = 1e-12
        )
      }
    }
    pagerank_grid(edges, params, clean_urls = FALSE)
    expect_identical(seen$count, 2L)
  })

  it("prepares independently when a model changes a common policy", {
    params <- list(a = list(), b = list(self_loops = "keep"), c = list())
    seen <- grid_probe()
    grid <- pagerank_grid(
      edges, params, clean_urls = FALSE, self_loops = "drop"
    )
    expect_identical(seen$count, 3L)
    expect_identical(grid$model_id, rep(names(params), each = 4L))
    expect_identical(seen$reports[[1L]], seen$reports[[3L]])
    expect_equal(seen$reports[[2L]], pagerank(
      edges, clean_urls = FALSE, self_loops = "keep"
    ), tolerance = 1e-12)
  })

  it("repeats preparation warnings and preserves solver failures", {
    query <- data.frame(from = "A?q=1", to = "B")
    params <- list(a = list(damping = 0.7), b = list())
    seen <- grid_probe()
    warnings <- new.env(parent = emptyenv())
    capture <- function(...) {
      warnings$text <- character()
      withCallingHandlers(
        pagerank_grid(query, params, clean_urls = FALSE, ...),
        warning = function(w) {
          warnings$text <- c(warnings$text, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
    }
    capture()
    expect_identical(seen$count, 1L)
    expect_length(warnings$text, 2L)
    expect_match(warnings$text, "query parameters")
    failed <- capture(vids = "missing")
    expect_identical(seen$count, 3L)
    expect_identical(nrow(failed), 0L)
    expect_length(warnings$text, 4L)
    expect_match(warnings$text[c(1, 3)], "query parameters")
    expect_match(warnings$text[c(2, 4)], "computation failed")
  })

  it("evaluates dynamic URL policies per model, including presets", {
    urls <- data.frame(from = "https://www.example.org/a",
                       to = "https://example.org/b")
    seen <- grid_probe()
    policy <- function() {
      if (seen$count == 1L) "keep" else "strip"
    }
    options <- list(rurl_params = list(www_handling = as.call(list(policy))))
    for (args in list(options, list(preset = options))) {
      seen$count <- 0L
      grid <- do.call(pagerank_grid, c(
        list(urls, list(a = list(), b = list())), args
      ))
      expect_identical(seen$count, 2L)
      www <- grepl("www", grid$node_name, fixed = TRUE)
      expect_identical(unique(grid$model_id[www]), "a")
    }
  })

  it("keeps cache bindings out of quoted argument lookup", {
    params <- list(a = list(), b = list(
      damping = quote(get0("model", inherits = FALSE, ifnotfound = 0.7))
    ))
    grid <- pagerank_grid(edges, params, clean_urls = FALSE)
    single <- pagerank(edges, clean_urls = FALSE, damping = 0.7)
    expect_equal(grid$pagerank[grid$model_id == "b"], single$pagerank,
                 tolerance = 1e-12)
  })

  it("handles empty graphs and validates later damping values", {
    seen <- grid_probe()
    params <- list(a = list(), b = list(damping = 0.7))
    grid <- pagerank_grid(edges[0, ], params, clean_urls = FALSE)
    expect_identical(seen$count, 1L)
    expect_identical(grid, data.frame(
      model_id = character(), node_name = character(), pagerank = numeric()
    ))
    isolates <- data.frame(from = c("B", "A"), to = NA_character_)
    kept <- pagerank_grid(
      isolates, params, clean_urls = FALSE, drop_isolates_flag = FALSE
    )
    expect_identical(seen$count, 2L)
    expect_identical(kept$node_name, rep(c("A", "B"), 2L))
    expect_equal(kept$pagerank, rep(0.5, 4L), tolerance = 1e-12)
    params$b$damping <- 2
    expect_error(
      pagerank_grid(edges, params, clean_urls = FALSE), "damping"
    )
  })
})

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
    grid <- pagerank_grid(edges, params, clean_urls = FALSE)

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
      edges, params, clean_urls = FALSE,
      prior_rules = prior_rules(verbose = FALSE)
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
        list(edge_list_df = edges, clean_urls = FALSE,
             prior_rules = prior_rules(verbose = FALSE)),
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
        pagerank_grid(edges, params, clean_urls = FALSE),
        "model_id.*reserved"
      )
    }
  })

  it("requires a common score column for grid summaries", {
    edges <- data.frame(from = "A", to = "B")
    params <- list(plain = list(), custom = list(pr_value_col = "score"))
    expect_error(
      pagerank_grid(edges, params, clean_urls = FALSE),
      "same.*pr_value_col"
    )
    grid <- pagerank_grid(edges, params,
      clean_urls = FALSE, pr_value_col = "score"
    )
    expect_equal(analyze_pagerank_grid(grid, pr_col = "score")$pr_sum, c(1, 1))
  })

  it("rejects shared names with incompatible column types", {
    edges <- data.frame(from = "A", to = "B")
    params <- list(a = list(pr_value_col = "x"), b = list(pr_node_col = "x"))
    for (models in list(params, rev(params))) {
      expect_error(
        pagerank_grid(edges, models, clean_urls = FALSE),
        "x.*incompatible types"
      )
    }
  })

  it("model_id column is first", {
    edges <- data.frame(from = "A", to = "B")
    params <- list(m1 = list(damping = 0.85))
    grid <- pagerank_grid(edges, params, clean_urls = FALSE)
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
    grid <- pagerank_grid(edges, params, clean_urls = FALSE, damping = 0.5)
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
      clean_urls = FALSE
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
    grid <- pagerank_grid(edges, params, clean_urls = FALSE)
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
      m1 = list(clean_urls = FALSE, drop_isolates_flag = TRUE)
    )
    grid <- pagerank_grid(edges, params)
    # A->NA is not a complete edge, so with drop_isolates=TRUE the result
    # may be empty or contain just A. Either way it should not error.
    expect_s3_class(grid, "data.frame")
  })
})

describe("pagerank_grid() with a preset", {
  edges <- data.frame(from = c("A", "B", "C", "A"), to = c("B", "C", "A", "C"))
  grid <- function(params, ...) {
    out <- pagerank_grid(edges, params, ..., clean_urls = FALSE)
    split(out$pagerank, out$model_id)
  }
  plain <- pagerank(edges, clean_urls = FALSE)$pagerank

  it("lets NULL in a model turn off what the preset sets", {
    prior <- data.frame(url = "B", weight = 1)
    rules <- prior_rules(verbose = FALSE)
    set <- list(
      prior_df = prior, redirects_df = data.frame(from = "C", to = "B"),
      keep_hosts = "none.com"
    )
    for (arg in names(set)) {
      models <- auto_grid(x = list(off = NULL, on = set[[arg]]))
      models <- lapply(models, stats::setNames, arg)
      scores <- grid(models, preset = set[arg], prior_rules = rules)
      expect_identical(scores[["x=off"]], plain, label = arg)
    }
  })

  it("uses the preset's redirects unless the grid or a model names some", {
    redirects <- data.frame(from = "C", to = "B")
    preset <- list(redirects_df = redirects)
    models <- list(theirs = list(), none = list(redirects_df = NULL))
    folded <- pagerank(edges, redirects, clean_urls = FALSE)$pagerank
    scores <- grid(models, preset = preset)
    expect_identical(scores, list(none = plain, theirs = folded))
    scores <- grid(models["theirs"], redirects_df = NULL, preset = preset)
    expect_identical(scores, list(theirs = plain))
  })

  it("stops on a model with a value named twice, or not at all", {
    twice <- stats::setNames(list(0.5, 0.6), c("damping", "damping"))
    expect_error(
      grid(list(a = twice)),
      "Model 'a' sets `damping` more than once.",
      fixed = TRUE
    )
    expect_error(
      grid(list(a = list(0.5))),
      "Every value in model 'a' needs the name of its argument.",
      fixed = TRUE
    )
  })
})
