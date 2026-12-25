pr_value <- function(result, node) {
  result$pagerank[result$node_name == node]
}

expect_same_scores <- function(a, b, tolerance = 1e-9) {
  a <- a[order(a$node_name), c("node_name", "pagerank")]
  b <- b[order(b$node_name), c("node_name", "pagerank")]
  row.names(a) <- NULL
  row.names(b) <- NULL
  expect_equal(a$node_name, b$node_name)
  expect_equal(a$pagerank, b$pagerank, tolerance = tolerance)
}

test_that("default collapse preserves duplicate-unweighted behavior", {
  edges_dup <- data.frame(
    from = c("A", "A", "A", "B", "C"),
    to = c("B", "C", "C", "A", "A")
  )
  edges_collapsed <- data.frame(
    from = c("A", "A", "B", "C"),
    to = c("B", "C", "A", "A")
  )

  pr_default <- pagerank(edges_dup, clean_urls = FALSE)
  pr_collapsed <- pagerank(edges_collapsed, clean_urls = FALSE)

  expect_same_scores(pr_default, pr_collapsed)

  audit <- attr(pr_default, "transition_audit")
  expect_equal(audit$duplicates$policy, "collapse")
  expect_equal(audit$dropped$n_rows_duplicate, 1L)
})

test_that("count_instances gives repeated links extra transition mass", {
  edges_dup <- data.frame(
    from = c("A", "A", "A", "B", "C"),
    to = c("B", "C", "C", "A", "A")
  )
  edges_weighted <- data.frame(
    from = c("A", "A", "B", "C"),
    to = c("B", "C", "A", "A"),
    w = c(1, 2, 1, 1)
  )

  pr_counted <- pagerank(
    edges_dup,
    duplicate_edge_policy = "count_instances",
    clean_urls = FALSE
  )
  pr_weighted <- pagerank(
    edges_weighted,
    weight_col = "w",
    clean_urls = FALSE
  )

  expect_same_scores(pr_counted, pr_weighted)
  expect_gt(pr_value(pr_counted, "C"), pr_value(pr_counted, "B"))

  audit <- attr(pr_counted, "transition_audit")
  expect_equal(audit$coverage$weight_col, "__pr_instance_count__")
  expect_equal(audit$duplicates$instance_count_col, "__pr_instance_count__")
  expect_equal(audit$duplicates$n_duplicate_rows, 1L)
  expect_equal(audit$duplicates$n_duplicate_instances, 2L)
  expect_equal(nrow(audit$duplicates$duplicate_edges), 1L)
  expect_equal(audit$duplicates$duplicate_edges$from, "A")
  expect_equal(audit$duplicates$duplicate_edges$to, "C")
  expect_equal(audit$duplicates$duplicate_edges$instance_count, 2L)
  expect_equal(audit$duplicates$duplicate_edges$effective_weight, 2)
})

test_that("count_instances sums duplicate weight_col values", {
  edges <- data.frame(
    from = c("A", "A", "A", "B", "C"),
    to = c("B", "C", "C", "A", "A"),
    w = c(1, 2, 3, 1, 1)
  )
  expected <- data.frame(
    from = c("A", "A", "B", "C"),
    to = c("B", "C", "A", "A"),
    w = c(1, 5, 1, 1)
  )

  pr_counted <- pagerank(
    edges,
    weight_col = "w",
    duplicate_edge_policy = "count_instances",
    clean_urls = FALSE
  )
  pr_expected <- pagerank(
    expected,
    weight_col = "w",
    clean_urls = FALSE
  )

  expect_same_scores(pr_counted, pr_expected)
  expect_equal(attr(pr_counted, "transition_audit")$config$weight_col, "w")
  expect_equal(
    attr(pr_counted, "transition_audit")$config$effective_weight_col,
    "w"
  )
})

test_that("redirect and canonical folding duplicates obey count_instances", {
  edges <- data.frame(
    from = c("A-old", "A", "A", "B", "C"),
    to = c("B", "C-old", "C", "A", "A")
  )
  redirects <- data.frame(
    from = "A-old",
    to = "A"
  )
  canonicals <- data.frame(
    from = "C-old",
    to = "C"
  )
  expected <- data.frame(
    from = c("A", "A", "B", "C"),
    to = c("B", "C", "A", "A"),
    w = c(1, 2, 1, 1)
  )

  pr_counted <- pagerank(
    edges,
    redirects_df = redirects,
    canonicals_df = canonicals,
    clean_urls = FALSE,
    duplicate_edge_policy = "count_instances"
  )
  pr_expected <- pagerank(
    expected,
    weight_col = "w",
    clean_urls = FALSE
  )

  expect_same_scores(pr_counted, pr_expected)

  audit <- attr(pr_counted, "transition_audit")
  expect_true(audit$config$has_redirects)
  expect_true(audit$config$has_canonicals)
  expect_equal(audit$dropped$n_rows_duplicate, 1L)
})

# --- Row order and links that differ within a pair (#50) ---------------------

# A graph with pairs whose links differ in every attribute that can weigh.
mixed_links <- function(n = 160, pages = 12, seed = 50) {
  withr::with_seed(seed, {
    page <- function() {
      sprintf("https://example.com/%02d", sample(pages, n, TRUE))
    }
    data.frame(
      from = page(), to = page(),
      region = sample(c("content", "nav", "footer", NA), n, TRUE),
      box = sample(c("menu", "cta", "related"), n, TRUE),
      slot = sample(c(1:9, NA), n, TRUE),
      w = sample(c(0.1, 0.5, 1, 3), n, TRUE),
      nofollow = sample(c(TRUE, FALSE, FALSE, NA), n, TRUE)
    )
  })
}

shuffled <- function(df, seed) {
  withr::with_seed(seed, df[sample(nrow(df)), , drop = FALSE])
}

policy_settings <- list(
  plain = list(),
  weight_col = list(weight_col = "w"),
  placement = list(
    preset = "content", link_weights = link_weights(placement_col = "region")
  ),
  boilerplate = list(link_weights = link_weights(
    container_col = "box",
    min_container_pages = 2
  )),
  position = list(link_weights = link_weights(position_col = "slot")),
  all_axes = list(
    preset = "content", link_weights = link_weights(
      placement_col = "region",
      container_col = "box",
      min_container_pages = 2,
      position_col = "slot"
    )
  )
)

test_that("row order changes no pagerank() score", {
  links <- mixed_links()
  for (policy in c("collapse", "count_instances")) {
    for (setting in names(policy_settings)) {
      for (action in c("none", "evaporate", "drop", "keep")) {
        run <- function(df) {
          args <- c(policy_settings[[setting]], list(
            duplicate_edge_policy = policy
          ))
          if (action != "none") {
            args <- c(args, nofollow_col = "nofollow", nofollow_action = action)
          }
          do.call(pagerank, c(list(df), args))
        }
        reference <- run(links)
        for (df in list(links[rev(seq_len(nrow(links))), ],
                        shuffled(links, 1))) {
          other <- run(df)
          info <- paste(policy, setting, action)
          expect_identical(other$node_name, reference$node_name, info = info)
          expect_equal(other$pagerank, reference$pagerank,
            tolerance = 1e-10, info = info
          )
        }
      }
    }
  }
})

test_that("row order changes no hits() or salsa() score", {
  links <- mixed_links()
  for (policy in c("collapse", "count_instances")) {
    for (args in list(list(), list(weight_col = "w"))) {
      args$duplicate_edge_policy <- policy
      expect_equal(
        do.call(hits, c(list(shuffled(links, 2)), args)),
        do.call(hits, c(list(links), args)),
        tolerance = 1e-7
      )
    }
    expect_equal(
      salsa(shuffled(links, 2), duplicate_edge_policy = policy),
      salsa(links, duplicate_edge_policy = policy)
    )
  }
})

test_that("collapse keeps the followed link, then the highest weight", {
  links <- data.frame(
    from = c("A", "A", "A", "A", "A", "B", "C"),
    to = c("B", "B", "B", "C", "C", "A", "A"),
    w = c(9, 1, 2, 4, NA, 1, 1),
    nofollow = c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)
  )
  run <- function(df, ...) {
    pagerank(df, weight_col = "w", clean_urls = FALSE, ...)
  }
  strongest <- function(w) {
    data.frame(from = c("A", "A", "B", "C"), to = c("B", "C", "A", "A"), w = w)
  }
  for (df in list(links, links[7:1, ])) {
    for (action in c("evaporate", "drop")) {
      expect_same_scores(
        run(df, nofollow_col = "nofollow", nofollow_action = action),
        run(strongest(c(2, 4, 1, 1)))
      )
    }
    # Kept nofollow links are followed, so only the weight decides, as it
    # does without a nofollow column.
    expect_same_scores(
      run(df, nofollow_col = "nofollow", nofollow_action = "keep"),
      run(strongest(c(9, 4, 1, 1)))
    )
    expect_same_scores(run(df), run(strongest(c(9, 4, 1, 1))))
  }
})

test_that("only the nofollow links of a pair lose their share", {
  links <- data.frame(
    from = c("A", "A", "A", "A", "B", "C"),
    to = c("B", "B", "B", "C", "A", "A"),
    w = c(1, 2, 4, 1, 1, 1),
    nofollow = c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE)
  )
  run <- function(...) {
    pagerank(links,
      duplicate_edge_policy = "count_instances", nofollow_col = "nofollow",
      clean_urls = FALSE, ...
    )
  }
  # The same graph with the nofollow links of A -> B aimed at a page X of
  # their own, which passes nothing on and gets no teleport share.
  by_hand <- function(b, x, c) {
    edges <- data.frame(
      from = c("A", "A", "A", "B", "C", "X"),
      to = c("B", "X", "C", "A", "A", "X"), w = c(b, x, c, 1, 1, 1)
    )
    scores <- compute_pagerank(edges,
      weight_col = "w", prior_exclude_nodes = "X"
    )
    scores[scores$node_name != "X", ]
  }
  expect_same_scores(run(), by_hand(1, 2, 1))
  expect_same_scores(run(weight_col = "w"), by_hand(2, 5, 1))
  dropped <- data.frame(
    from = c("A", "A", "B", "C"), to = c("B", "C", "A", "A"), w = c(2, 1, 1, 1)
  )
  expect_same_scores(
    run(weight_col = "w", nofollow_action = "drop"),
    pagerank(dropped, weight_col = "w", clean_urls = FALSE)
  )

  # The audit still counts pairs.
  audit <- attr(run(weight_col = "w"), "transition_audit")
  expect_identical(audit$counts$n_edges, 4L)
  expect_identical(audit$dropped$n_rows_duplicate, 2L)
  expect_equal(
    audit$duplicates$duplicate_edges,
    data.frame(
      from = "A", to = "B", instance_count = 3L, effective_weight = 7
    )
  )
})

test_that("numeric nofollow flags act like logical ones", {
  links <- mixed_links()
  numeric_flag <- transform(links, nofollow = as.integer(nofollow))
  for (policy in c("collapse", "count_instances")) {
    run <- function(df) {
      pagerank(df, nofollow_col = "nofollow", duplicate_edge_policy = policy)
    }
    expect_equal(run(numeric_flag)$pagerank, run(links)$pagerank)
  }
})

test_that("aggregate is refused with the setting to use instead", {
  edges <- data.frame(from = c("A", "B"), to = c("B", "A"), w = 1, r = "nav")
  refused <- function(fun, ...) {
    tryCatch(
      fun(edges, ..., duplicate_edge_policy = "aggregate"),
      error = conditionMessage
    )
  }
  for (fun in list(pagerank, hits, salsa, cheirank, damping_sensitivity)) {
    expect_match(refused(fun), "Use \"collapse\"", fixed = TRUE)
  }
  for (fun in list(pagerank, hits, cheirank, damping_sensitivity)) {
    expect_match(refused(fun, weight_col = "w"), "Use \"count_instances\"",
      fixed = TRUE
    )
  }
  expect_match(
    refused(
      pagerank,
      preset = "content",
      link_weights = link_weights(placement_col = "r")
    ),
    "Use \"count_instances\"",
    fixed = TRUE
  )
  expect_error(
    pagerank(edges, duplicate_edge_policy = "sum"), "should be one of"
  )
})
