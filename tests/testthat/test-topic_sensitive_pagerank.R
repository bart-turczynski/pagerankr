# Tests for topic_sensitive_pagerank(): multi-vector personalized PageRank.

# A small multi-topic site: an "ai" cluster (/ai, /ai-demo) and a "pricing"
# cluster (/pricing), wired so each cluster's seed bias concentrates authority
# locally in a way the uniform run does not.
make_site <- function() {
  data.frame(
    from = c("/", "/", "/", "/ai", "/ai", "/ai-demo", "/blog", "/pricing"),
    to = c(
      "/ai", "/blog", "/pricing", "/ai-demo", "/pricing", "/ai", "/ai", "/"
    )
  )
}

run_tspr <- function(...) {
  suppressMessages(topic_sensitive_pagerank(...))
}

test_that("returns one column per topic plus a blended column, sorted", {
  res <- run_tspr(
    make_site(),
    topics = list(ai = c("/ai", "/ai-demo"), pricing = "/pricing"),
    clean_edge_urls = FALSE
  )

  expect_s3_class(res, "data.frame")
  expect_named(res, c("node_name", "ai", "pricing", "blended"))
  # Sorted by blended descending.
  expect_equal(res$blended, sort(res$blended, decreasing = TRUE))
  # Attributes carry the normalized weights and per-topic audits.
  expect_equal(unname(attr(res, "topic_weights")), c(0.5, 0.5))
  expect_named(attr(res, "topic_audits"), c("ai", "pricing"))
})

test_that("each topic biases authority toward its own cluster", {
  topics <- list(ai = c("/ai", "/ai-demo"), pricing = "/pricing")
  res <- run_tspr(make_site(), topics = topics, clean_edge_urls = FALSE)

  ai_score <- function(node) res$ai[res$node_name == node]
  pr_score <- function(node) res$pricing[res$node_name == node]

  # /ai-demo is squarely inside the AI cluster: higher under the AI vector
  # than under the pricing vector.
  expect_gt(ai_score("/ai-demo"), pr_score("/ai-demo"))
  # /pricing is the pricing seed: higher under the pricing vector.
  expect_gt(pr_score("/pricing"), ai_score("/pricing"))
})

test_that("blended equals the weighted combination of per-topic scores", {
  topics <- list(ai = c("/ai", "/ai-demo"), pricing = "/pricing")
  w <- c(ai = 0.7, pricing = 0.3)
  res <- run_tspr(
    make_site(),
    topics = topics, topic_weights = w, clean_edge_urls = FALSE
  )

  expect_equal(
    res$blended,
    0.7 * res$ai + 0.3 * res$pricing,
    tolerance = 1e-12
  )
  expect_equal(attr(res, "topic_weights"), c(ai = 0.7, pricing = 0.3))
})

test_that("equal weights are the default and weights normalize to sum 1", {
  topics <- list(ai = "/ai", pricing = "/pricing")
  res_default <- run_tspr(make_site(), topics = topics, clean_edge_urls = FALSE)
  # Unnormalized weights with the same ratio give an identical blend.
  res_scaled <- run_tspr(
    make_site(),
    topics = topics, topic_weights = c(5, 5), clean_edge_urls = FALSE
  )
  expect_equal(res_default$blended, res_scaled$blended, tolerance = 1e-12)
  expect_equal(sum(attr(res_default, "topic_weights")), 1)
})

test_that("a single topic reproduces the equivalent prior_df pagerank run", {
  edges <- make_site()
  prior <- data.frame(url = "/ai", weight = 1)
  direct <- suppressMessages(
    pagerank(edges, prior_df = prior, clean_edge_urls = FALSE)
  )
  res <- run_tspr(edges, topics = list(ai = "/ai"), clean_edge_urls = FALSE)

  merged <- merge(
    direct[, c("node_name", "pagerank")],
    res[, c("node_name", "ai")],
    by = "node_name"
  )
  expect_equal(merged$ai, merged$pagerank, tolerance = 1e-10)
  # With one topic the blended column equals that topic.
  expect_equal(res$ai, res$blended, tolerance = 1e-12)
})

test_that("weighted-seed data-frame topics are accepted", {
  topics <- list(
    ai = data.frame(
      url = c("/ai", "/ai-demo"), weight = c(3, 1)
    ),
    pricing = "/pricing"
  )
  res <- run_tspr(make_site(), topics = topics, clean_edge_urls = FALSE)
  expect_named(res, c("node_name", "ai", "pricing", "blended"))
  expect_true(all(is.finite(res$ai)))
})

test_that("custom topic url/weight column names are honored", {
  topics <- list(
    ai = data.frame(
      page = c("/ai", "/ai-demo"), w = c(1, 1)
    )
  )
  res <- run_tspr(
    make_site(),
    topics = topics, topic_url_col = "page", topic_weight_col = "w",
    clean_edge_urls = FALSE
  )
  expect_named(res, c("node_name", "ai", "blended"))
})

# --- Validation / error paths ---

test_that("topics must be a non-empty uniquely named list", {
  expect_error(
    topic_sensitive_pagerank(make_site(), topics = list()),
    "non-empty named list"
  )
  expect_error(
    topic_sensitive_pagerank(make_site(), topics = list("/ai")),
    "non-empty name"
  )
  expect_error(
    topic_sensitive_pagerank(
      make_site(),
      topics = setNames(list("/ai", "/pricing"), c("ai", "ai"))
    ),
    "unique"
  )
})

test_that("reserved topic names are rejected", {
  expect_error(
    topic_sensitive_pagerank(
      make_site(),
      topics = list(node_name = "/ai")
    ),
    "must not be"
  )
  expect_error(
    topic_sensitive_pagerank(
      make_site(),
      topics = list(blended = "/ai")
    ),
    "must not be"
  )
})

test_that("a negative seed weight identifies the topic before alignment", {
  seeds <- data.frame(url = c("/ai", "/ai-demo"), weight = c(3, -1))
  expect_error(
    run_tspr(make_site(), list(ai = seeds), clean_edge_urls = FALSE),
    "Topic 'ai'.*seed weights must be non-negative"
  )

  unmatched <- data.frame(page = "/absent", w = -1)
  expect_error(
    run_tspr(
      make_site(), list(pricing = "/pricing", other = unmatched),
      topic_url_col = "page", topic_weight_col = "w", clean_edge_urls = FALSE
    ),
    "Topic 'other'.*seed weights must be non-negative"
  )
})

test_that("topic and seed priors drop unusable URLs before checking weights", {
  seeds <- data.frame(
    url = c("/ai", "/ai-demo", "", NA), weight = c(0, NA, -1, -2)
  )
  expect_identical(
    .normalize_topic_prior(seeds, "ai", "url", "weight"),
    seed_prior(seeds)
  )
})

test_that("topic_weights are validated", {
  topics <- list(ai = "/ai", pricing = "/pricing")
  expect_error(
    topic_sensitive_pagerank(make_site(), topics, topic_weights = c(ai = 1)),
    "same names"
  )
  expect_error(
    topic_sensitive_pagerank(make_site(), topics, topic_weights = c(1, 2, 3)),
    "one weight per topic"
  )
  expect_error(
    topic_sensitive_pagerank(make_site(), topics, topic_weights = c(-1, 2)),
    "non-negative"
  )
  expect_error(
    topic_sensitive_pagerank(make_site(), topics, topic_weights = c(0, 0)),
    "positive value"
  )
})

test_that("passing prior args directly is an error", {
  topics <- list(ai = "/ai")
  prior <- data.frame(url = "/ai", weight = 1)
  expect_error(
    topic_sensitive_pagerank(make_site(), topics, prior_df = prior),
    "Do not pass"
  )
  expect_error(
    topic_sensitive_pagerank(make_site(), topics, prior_url_col = "u"),
    "Do not pass"
  )
})

test_that("an empty topic seed set is rejected", {
  expect_error(
    topic_sensitive_pagerank(make_site(), topics = list(ai = character(0))),
    "no usable seed URLs"
  )
})

test_that("edge_list_df must be a data frame", {
  expect_error(
    topic_sensitive_pagerank(list(), topics = list(ai = "/ai")),
    "must be a data frame"
  )
})

test_that("a non-list topics argument is rejected", {
  expect_error(
    topic_sensitive_pagerank(make_site(), topics = "/ai"),
    "non-empty named list"
  )
})

test_that("a data-frame topics argument is rejected", {
  expect_error(
    topic_sensitive_pagerank(make_site(), topics = data.frame(x = 1)),
    "non-empty named list"
  )
})

test_that("NA and empty-string topic names are rejected", {
  expect_error(
    topic_sensitive_pagerank(
      make_site(),
      topics = stats::setNames(list("/ai", "/pricing"), c("ai", NA))
    ),
    "non-empty name"
  )
  expect_error(
    topic_sensitive_pagerank(
      make_site(),
      topics = stats::setNames(list("/ai", "/pricing"), c("ai", ""))
    ),
    "non-empty name"
  )
})

test_that("an internal pagerank() result missing expected columns errors", {
  local_mocked_bindings(
    pagerank = function(edge_list_df, prior_df, clean_edge_urls, ...) {
      data.frame(node_name = "a")
    },
    .package = "pagerankr"
  )
  expect_error(
    topic_sensitive_pagerank(
      make_site(), topics = list(ai = "/ai"), clean_edge_urls = FALSE
    ),
    "did not return expected columns"
  )
})

test_that("a data-frame topic missing required columns errors", {
  expect_error(
    topic_sensitive_pagerank(
      make_site(),
      topics = list(ai = data.frame(x = 1)), clean_edge_urls = FALSE
    ),
    "must have"
  )
})

test_that("a topic that is neither character nor data frame errors", {
  expect_error(
    topic_sensitive_pagerank(
      make_site(), topics = list(ai = 123), clean_edge_urls = FALSE
    ),
    "must be a character vector of seed URLs or a"
  )
})

test_that("non-numeric topic_weights are rejected", {
  expect_error(
    topic_sensitive_pagerank(
      make_site(),
      topics = list(ai = "/ai", pricing = "/pricing"),
      topic_weights = "abc"
    ),
    "must be a numeric vector or NULL"
  )
})

test_that("non-finite / missing topic_weights are rejected", {
  expect_error(
    topic_sensitive_pagerank(
      make_site(),
      topics = list(ai = "/ai", pricing = "/pricing"),
      topic_weights = c(ai = NA, pricing = 1)
    ),
    "finite and non-missing"
  )
})

# --- Explicit-walk oracle (PAGE-sxggigma) ---
#
# Each topic's teleport vector p is built by hand from its seeds, and the walk
# is a base-R power iteration on the dense matrix of
# helper-pagerank-oracle.R, whose dangling rows teleport to p.

walk_tol <- 1e-10

walk_scores <- function(nodes, from, to, p, weights = NULL, damping = 0.85) {
  p <- p[nodes] / sum(p)
  trans <- oracle_transition(nodes, from, to, weights, teleport = unname(p))
  x <- rep(1 / length(nodes), length(nodes))
  for (k in seq_len(5000)) {
    nxt <- damping * drop(crossprod(trans, x)) + (1 - damping) * unname(p)
    step <- sum(abs(nxt - x))
    x <- nxt
    if (step < 1e-15) break
  }
  stats::setNames(x, nodes)
}

hand_teleport <- function(nodes, urls, weights) {
  p <- stats::setNames(rep(0, length(nodes)), nodes)
  for (k in seq_along(urls)) p[urls[k]] <- p[urls[k]] + weights[k]
  p / sum(p)
}

named_col <- function(res, col) stats::setNames(res[[col]], res$node_name)

# Every warning `expr` raises, in order, so a test can pin the exact set.
warnings_of <- function(expr) {
  seen <- new.env(parent = emptyenv())
  seen$msgs <- character(0)
  value <- withCallingHandlers(expr, warning = function(w) {
    seen$msgs <- c(seen$msgs, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = seen$msgs)
}

# Every message and warning `expr` raises, in order.
conditions_of <- function(expr) {
  seen <- new.env(parent = emptyenv())
  seen$messages <- character(0)
  got <- withCallingHandlers(warnings_of(expr), message = function(m) {
    seen$messages <- c(seen$messages, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  c(got, list(messages = seen$messages))
}

fallback_warning <- function(nm) {
  paste0(
    "Topic '", nm, "': no seed matched a graph vertex with positive ",
    "weight; its scores fall back to uniform teleport (plain PageRank)."
  )
}

expect_walk <- function(res, col, want) {
  got <- named_col(res, col)
  expect_setequal(names(got), names(want))
  expect_lt(max(abs(got[names(want)] - want)), walk_tol)
}

describe("topic_sensitive_pagerank against explicit walks", {
  # Six pages, asymmetric edge weights, /e has no outlinks and /f no inlinks.
  edges <- data.frame(
    from = c("/a", "/a", "/b", "/c", "/c", "/d", "/f"),
    to = c("/b", "/c", "/c", "/a", "/d", "/e", "/a"),
    w = c(3, 1, 2, 5, 1, 4, 2)
  )
  nodes <- c("/a", "/b", "/c", "/d", "/e", "/f")
  topics <- list(
    graded = data.frame(url = c("/a", "/d"), weight = c(3, 1)),
    plain = c("/e", "/f")
  )
  p_graded <- hand_teleport(nodes, c("/a", "/d"), c(3, 1))
  p_plain <- hand_teleport(nodes, c("/e", "/f"), c(1, 1))
  want_graded <- walk_scores(nodes, edges$from, edges$to, p_graded, edges$w)
  want_plain <- walk_scores(nodes, edges$from, edges$to, p_plain, edges$w)
  run_ts <- function(e = edges, tp = topics, ...) {
    topic_sensitive_pagerank(
      e, tp,
      weight_col = "w", clean_edge_urls = FALSE, ...
    )
  }

  it("scores each topic as its own walk and blends by hand weights", {
    res <- run_ts(topic_weights = c(graded = 3, plain = 1))
    expect_walk(res, "graded", want_graded)
    expect_walk(res, "plain", want_plain)
    want_blend <- 0.75 * want_graded + 0.25 * want_plain
    expect_walk(res, "blended", want_blend)
    expect_gt(min(diff(sort(want_blend))), 1e-6)
    expect_identical(
      res$node_name,
      names(want_blend)[order(-want_blend, names(want_blend))]
    )
  })

  it("agrees with igraph::page_rank for each topic", {
    g <- igraph::graph_from_data_frame(
      edges[, c("from", "to")],
      vertices = data.frame(name = nodes)
    )
    res <- run_ts()
    for (nm in names(topics)) {
      p <- if (nm == "graded") p_graded else p_plain
      ref <- igraph::page_rank(
        g,
        personalized = unname(p[igraph::V(g)$name]),
        damping = 0.85, weights = edges$w
      )$vector
      expect_walk(res, nm, ref)
    }
  })

  it("is invariant to edge, seed and topic order", {
    base <- run_ts()
    tp <- list(
      plain = c("/f", "/e"),
      graded = topics$graded[2:1, ]
    )
    perm <- run_ts(edges[c(6, 2, 7, 4, 1, 5, 3), ], tp)
    expect_identical(perm$node_name, base$node_name)
    for (col in c("graded", "plain", "blended")) {
      expect_lt(max(abs(perm[[col]] - base[[col]])), 1e-12)
    }
  })

  it("scores a topic matching no vertex as uniform PageRank", {
    uniform <- stats::setNames(rep(1 / 6, 6), nodes)
    got <- warnings_of(run_ts(tp = list(ok = "/a", none = c("/zzz", "/yyy"))))
    expect_identical(got$warnings, fallback_warning("none"))
    res <- got$value
    expect_walk(
      res, "none",
      walk_scores(nodes, edges$from, edges$to, uniform, edges$w)
    )
    audit <- attr(res, "topic_audits")$none
    expect_identical(audit$dropped$n_prior_unmatched, 2L)
  })

  it("warns once, naming only the topic that matches no vertex", {
    expect_no_message(
      got <- warnings_of(run_ts(tp = list(ok = "/a", none = "/zzz")))
    )
    expect_identical(got$warnings, fallback_warning("none"))
    expect_no_warning(run_ts(tp = list(ok = "/a", also = "/d")))
  })

  it("warns under a uniform floor (prior_alpha > 0) too", {
    uniform <- stats::setNames(rep(1 / 6, 6), nodes)
    got <- warnings_of(
      run_ts(tp = list(ok = "/a", none = "/zzz"), prior_alpha = 0.1)
    )
    expect_identical(got$warnings, fallback_warning("none"))
    expect_walk(
      got$value, "none",
      walk_scores(nodes, edges$from, edges$to, uniform, edges$w)
    )
    # A seed that matches with weight 0 adds no authority either.
    zero <- data.frame(url = "/a", weight = 0)
    got <- warnings_of(run_ts(tp = list(zero = zero), prior_alpha = 0.1))
    expect_identical(got$warnings, fallback_warning("zero"))
  })

  it("does not warn when equal seeds cover every vertex (a flat teleport)", {
    every <- list(all = nodes, ok = "/a")
    for (alpha in c(0, 0.1)) {
      expect_no_message(
        got <- warnings_of(run_ts(tp = every, prior_alpha = alpha))
      )
      expect_identical(got$warnings, character(0))
    }
  })

  it("keeps coverage messages under prior_verbose = TRUE and still warns", {
    expect_message(
      got <- warnings_of(
        run_ts(tp = list(none = "/zzz"), prior_verbose = TRUE)
      ),
      "TIPR prior aligned"
    )
    expect_identical(got$warnings, fallback_warning("none"))
  })

  it("keeps the probe's messages and warnings out of a verbose run", {
    # `eps` adds a solver message to every walk, and the `?` URL with
    # clean_edge_urls = FALSE a core warning, so a leak from the probe shows.
    q_edges <- rbind(edges, data.frame(from = "/b", to = "/q?x=1", w = 1))
    got <- conditions_of(
      run_ts(
        e = q_edges, tp = list(none = "/zzz"),
        prior_verbose = TRUE, prior_alpha = 0.1, eps = 1e-12
      )
    )
    expect_length(got$messages, 2L)
    expect_true(startsWith(got$messages[1], "`eps`/`niter` are only honored"))
    expect_true(startsWith(got$messages[2], "TIPR prior aligned"))
    expect_length(got$warnings, 2L)
    expect_true(startsWith(got$warnings[1], "URLs in `edge_list_df` may"))
    expect_identical(got$warnings[2], fallback_warning("none"))
  })

  it("reads prior_verbose as pagerank()'s `if (prior_verbose)` does", {
    seedless <- list(none = "/zzz")
    for (shown in list(1, "TRUE", "T")) {
      got <- conditions_of(run_ts(tp = seedless, prior_verbose = shown))
      expect_length(got$messages, 1L)
      expect_true(startsWith(got$messages, "TIPR prior aligned"))
      expect_identical(got$warnings, fallback_warning("none"))
    }
    for (silent in list(0, "false")) {
      got <- conditions_of(run_ts(tp = seedless, prior_verbose = silent))
      expect_identical(got$messages, character(0))
      expect_identical(got$warnings, fallback_warning("none"))
    }
    for (bad in list("yes", NA, logical(0), c(TRUE, FALSE))) {
      expect_error(
        run_ts(prior_verbose = bad),
        "`prior_verbose` must be TRUE or FALSE"
      )
    }
  })

  it("binds abbreviated prior_alpha and prior_verbose as pagerank() does", {
    tp <- list(ok = "/a", none = "/zzz")
    full <- warnings_of(run_ts(tp = tp, prior_alpha = 0.1))
    short <- warnings_of(run_ts(tp = tp, prior_al = 0.1))
    expect_identical(short$warnings, fallback_warning("none"))
    expect_identical(short$value, full$value)
    got <- conditions_of(run_ts(tp = list(none = "/zzz"), prior_verb = TRUE))
    expect_length(got$messages, 1L)
    expect_true(startsWith(got$messages, "TIPR prior aligned"))
    expect_identical(got$warnings, fallback_warning("none"))
  })

  it("binds prior_verb before forwarding solver options", {
    selected <- c("/a", "/d")
    got <- conditions_of(run_ts(prior_verb = TRUE, vids = selected))
    expect_identical(got$warnings, character(0))
    # One line per topic, and one note on starting shares for the whole call.
    coverage <- startsWith(got$messages, "TIPR prior aligned")
    expect_identical(sum(coverage), length(topics))
    expect_match(got$messages[!coverage], "get no starting share")
    expect_walk(got$value, "graded", want_graded[selected])
    expect_walk(got$value, "plain", want_plain[selected])

    expect_error(
      run_ts(prior_verb = NA),
      "`prior_verbose` must be TRUE or FALSE"
    )
    expect_warning(
      run_ts(tp = list(ok = "/a"), prior_verb = FALSE, vids = "/missing"),
      "igraph::page_rank computation failed: Invalid vertex names"
    )
  })
})
