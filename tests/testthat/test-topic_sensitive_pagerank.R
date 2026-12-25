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
    clean_urls = FALSE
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
  res <- run_tspr(make_site(), topics = topics, clean_urls = FALSE)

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
    topics = topics, topic_weights = w, clean_urls = FALSE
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
  res_default <- run_tspr(make_site(), topics = topics, clean_urls = FALSE)
  # Unnormalized weights with the same ratio give an identical blend.
  res_scaled <- run_tspr(
    make_site(),
    topics = topics, topic_weights = c(5, 5), clean_urls = FALSE
  )
  expect_equal(res_default$blended, res_scaled$blended, tolerance = 1e-12)
  expect_equal(sum(attr(res_default, "topic_weights")), 1)
})

test_that("a single topic reproduces the equivalent prior_df pagerank run", {
  edges <- make_site()
  prior <- data.frame(url = "/ai", weight = 1)
  direct <- suppressMessages(
    pagerank(edges, prior_df = prior, clean_urls = FALSE)
  )
  res <- run_tspr(edges, topics = list(ai = "/ai"), clean_urls = FALSE)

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
  res <- run_tspr(make_site(), topics = topics, clean_urls = FALSE)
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
    clean_urls = FALSE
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
    run_tspr(make_site(), list(ai = seeds), clean_urls = FALSE),
    "Topic 'ai'.*seed weights must be non-negative"
  )

  unmatched <- data.frame(page = "/absent", w = -1)
  expect_error(
    run_tspr(
      make_site(), list(pricing = "/pricing", other = unmatched),
      topic_url_col = "page", topic_weight_col = "w", clean_urls = FALSE
    ),
    "Topic 'other'.*seed weights must be non-negative"
  )
})

test_that("a topic hands pagerank() what seed_prior() makes of its seeds", {
  seen <- new.env()
  local_mocked_bindings(.run_pagerank = function(run, ...) {
    seen$prior <- run$frame$prior_df
    data.frame(node_name = "/ai", pagerank = 1)
  })
  # Rows without a URL go before the weights are checked.
  table <- data.frame(
    url = c("/ai", "/ai-demo", "", NA), weight = c(0, NA, -1, -2)
  )
  for (seeds in list(table, c("/ai", NA, "/ai-demo"), factor("/ai"))) {
    topic_sensitive_pagerank(make_site(), list(ai = seeds))
    expect_identical(seen$prior, seed_prior(seeds))
  }
  own <- stats::setNames(table, c("page", "w"))
  topic_sensitive_pagerank(
    make_site(), list(ai = own),
    topic_url_col = "page", topic_weight_col = "w"
  )
  expect_identical(seen$prior, seed_prior(table))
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
    topic_sensitive_pagerank(
      make_site(), topics, prior_rules = prior_rules(weight_col = "w")
    ),
    paste(
      "Leave `weight_col` out of `prior_rules`: `topic_sensitive_pagerank()`",
      "builds the weights itself. Name your column in `topic_weight_col`."
    ),
    fixed = TRUE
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
    .run_pagerank = function(...) data.frame(node_name = "a")
  )
  expect_error(
    topic_sensitive_pagerank(
      make_site(), topics = list(ai = "/ai"), clean_urls = FALSE
    ),
    "did not return expected columns"
  )
})

test_that("a data-frame topic missing required columns errors", {
  expect_error(
    topic_sensitive_pagerank(
      make_site(),
      topics = list(ai = data.frame(x = 1)), clean_urls = FALSE
    ),
    "must have"
  )
})

test_that("a topic that is neither character nor data frame errors", {
  expect_error(
    topic_sensitive_pagerank(
      make_site(), topics = list(ai = 123), clean_urls = FALSE
    ),
    "Topic 'ai' must be a character vector of URLs or a data frame"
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
    "Topic '", nm, "': none of its seeds can be a start, so its ",
    "scores are plain PageRank. A seed needs a page in the link graph, a ",
    "weight above 0 and no bar from `exclude_waste` in `prior_rules()`."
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
      weight_col = "w", clean_urls = FALSE, ...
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

  it("warns under a uniform floor (uniform_share > 0) too", {
    uniform <- stats::setNames(rep(1 / 6, 6), nodes)
    got <- warnings_of(
      run_ts(
        tp = list(ok = "/a", none = "/zzz"),
        prior_rules = prior_rules(uniform_share = 0.1)
      )
    )
    expect_identical(got$warnings, fallback_warning("none"))
    expect_walk(
      got$value, "none",
      walk_scores(nodes, edges$from, edges$to, uniform, edges$w)
    )
    # The floor may come from a preset, and so may the messages.
    floor <- function(...) {
      list(prior_rules = prior_rules(uniform_share = 0.1, ...))
    }
    preset <- warnings_of(
      run_ts(tp = list(ok = "/a", none = "/zzz"), preset = floor())
    )
    expect_identical(preset$warnings, got$warnings)
    expect_identical(preset$value$none, got$value$none)
    expect_message(
      run_ts(tp = list(ok = "/a"), preset = floor(verbose = TRUE)),
      "TIPR prior aligned"
    )
    # A seed that matches with weight 0 adds no authority either.
    zero <- data.frame(url = "/a", weight = 0)
    got <- warnings_of(run_ts(
      tp = list(zero = zero), prior_rules = prior_rules(uniform_share = 0.1)
    ))
    expect_identical(got$warnings, fallback_warning("zero"))
  })

  it("does not warn when equal seeds cover every vertex (a flat teleport)", {
    every <- list(all = nodes, ok = "/a")
    for (share in c(0, 0.1)) {
      expect_no_message(
        got <- warnings_of(run_ts(
          tp = every, prior_rules = prior_rules(uniform_share = share)
        ))
      )
      expect_identical(got$warnings, character(0))
    }
  })

  it("keeps coverage messages under verbose = TRUE and still warns", {
    expect_message(
      got <- warnings_of(
        run_ts(
          tp = list(none = "/zzz"), prior_rules = prior_rules(verbose = TRUE)
        )
      ),
      "TIPR prior aligned"
    )
    expect_identical(got$warnings, fallback_warning("none"))
  })

  it("shows each message and warning of a verbose run once", {
    # `eps` adds a solver message to every walk, and the `?` URL with
    # clean_urls = FALSE a core warning, so a second run would show.
    q_edges <- rbind(edges, data.frame(from = "/b", to = "/q?x=1", w = 1))
    got <- conditions_of(
      run_ts(
        e = q_edges, tp = list(none = "/zzz"),
        prior_rules = prior_rules(uniform_share = 0.1, verbose = TRUE),
        eps = 1e-12
      )
    )
    expect_length(got$messages, 2L)
    expect_true(startsWith(got$messages[1], "`eps`/`niter` are only honored"))
    expect_true(startsWith(got$messages[2], "TIPR prior aligned"))
    expect_length(got$warnings, 2L)
    expect_true(startsWith(got$warnings[1], "URLs in `edge_list_df` may"))
    expect_identical(got$warnings[2], fallback_warning("none"))
  })

  it("binds an abbreviated prior_rules as pagerank() does", {
    tp <- list(ok = "/a", none = "/zzz")
    rules <- prior_rules(uniform_share = 0.1)
    full <- warnings_of(run_ts(tp = tp, prior_rules = rules))
    short <- warnings_of(run_ts(tp = tp, prior_r = rules))
    expect_identical(short$warnings, fallback_warning("none"))
    expect_identical(short$value, full$value)
    got <- conditions_of(run_ts(
      tp = list(none = "/zzz"), prior_r = prior_rules(verbose = TRUE)
    ))
    expect_length(got$messages, 1L)
    expect_true(startsWith(got$messages, "TIPR prior aligned"))
    expect_identical(got$warnings, fallback_warning("none"))
  })

  it("binds prior_rules before forwarding solver options", {
    selected <- c("/a", "/d")
    got <- conditions_of(run_ts(
      prior_r = prior_rules(verbose = TRUE), vids = selected
    ))
    expect_identical(got$warnings, character(0))
    # One line per topic, and one note on starting shares for the whole call.
    coverage <- startsWith(got$messages, "TIPR prior aligned")
    expect_identical(sum(coverage), length(topics))
    expect_match(got$messages[!coverage], "get no starting share")
    expect_walk(got$value, "graded", want_graded[selected])
    expect_walk(got$value, "plain", want_plain[selected])

    expect_warning(
      run_ts(tp = list(ok = "/a"), vids = "/missing"),
      "igraph::page_rank computation failed: Invalid vertex names"
    )
  })
})

describe("seeds that do not count (#42)", {
  edges <- data.frame(
    from = c("/a", "/a", "/b", "/c", "/c", "/d"),
    to = c("/b", "/c", "/c", "/a", "/d", "/a")
  )
  run <- function(topics, ...) {
    conditions_of(
      topic_sensitive_pagerank(edges, topics, ..., clean_urls = FALSE)
    )
  }
  url <- function(x) paste0("https://example.com", x)
  run_urls <- function(topics, ...) {
    links <- data.frame(from = url(edges$from), to = url(edges$to))
    conditions_of(topic_sensitive_pagerank(links, topics, ...))
  }
  # Each way a prior rule can reach the topics.
  with_rules <- function(topics, ...) {
    rules <- prior_rules(...)
    list(
      argument = run(topics, prior_rules = rules),
      preset = run(topics, preset = list(prior_rules = rules))
    )
  }

  it("prepares once and solves once per topic, whatever the rules", {
    count <- new.env()
    prepare <- .prepare_graph
    solve <- .pagerank_solve
    local_mocked_bindings(
      .prepare_graph = function(...) {
        count$prepare <- count$prepare + 1L
        prepare(...)
      },
      .pagerank_solve = function(...) {
        count$solve <- count$solve + 1L
        solve(...)
      }
    )
    topics <- list(
      none = "/zzz", zero = data.frame(url = "/a", weight = 0),
      all = c("/a", "/b", "/c", "/d"), some = c("/a", "/zzz")
    )
    for (share in c(0, 0.1, 1)) {
      for (verbose in c(TRUE, FALSE)) {
        count$prepare <- count$solve <- 0L
        with_rules(topics, uniform_share = share, verbose = verbose)
        expect_identical(count$prepare, 2L)
        expect_identical(count$solve, 2L * length(topics))
      }
    }
    # Injected seeds are vertices, so each topic has its own graph.
    count$prepare <- 0L
    with_rules(topics, inject_unmatched = TRUE)
    expect_identical(count$prepare, 2L * length(topics))
  })

  it("warns, naming the topic, wherever the uniform share comes from", {
    for (share in c(0, 0.1, 1)) {
      got <- with_rules(list(ok = "/a", none = "/zzz"), uniform_share = share)
      expect_identical(got$argument$warnings, fallback_warning("none"))
      expect_identical(got$argument$messages, character(0))
      expect_identical(got$preset$warnings, got$argument$warnings)
      expect_identical(got$preset$messages, got$argument$messages)
      expect_identical(got$preset$value$none, got$argument$value$none)
    }
  })

  it("warns when the seeds in the graph carry no weight", {
    noindex <- data.frame(url = "/b", indexability_status = "noindex")
    dead <- data.frame(url = "/c", status_code = 404L)
    topics <- list(
      zero = data.frame(url = c("/a", "/zzz"), weight = c(0, 1)),
      hidden = c("/b", "/c")
    )
    for (share in c(0, 0.1)) {
      rules <- prior_rules(uniform_share = share)
      got <- run(
        topics, indexability_df = noindex, status_df = dead,
        prior_rules = rules
      )
      expect_identical(
        got$warnings, vapply(names(topics), fallback_warning, "",
          USE.NAMES = FALSE
        )
      )
      # The warning says it all: `zero` has a missing seed as well.
      expect_identical(got$messages, character(0))
    }
    counted <- run(
      topics["hidden"], indexability_df = noindex, status_df = dead,
      prior_rules = prior_rules(exclude_waste = FALSE)
    )
    expect_identical(counted$warnings, character(0))
  })

  it("counts the missing seeds of every topic in one message", {
    topics <- list(
      shoes = c("/a", "/x", "/y"), all = c("/b", "/c"),
      boots = data.frame(url = c("/x", "/d"), weight = 2:1), none = "/zzz"
    )
    text <- "Seeds not found: shoes 2 of 3, boots 1 of 2.\n"
    got <- run(topics)
    expect_identical(got$messages, text)
    expect_identical(got$warnings, fallback_warning("none"))
    expect_identical(run(topics["all"])$messages, character(0))

    # `verbose` turns it off from anywhere, and any other rule leaves it on.
    for (quiet in with_rules(topics, verbose = FALSE)) {
      expect_identical(quiet$messages, character(0))
      expect_identical(quiet$value$blended, got$value$blended)
      expect_identical(quiet$warnings, got$warnings)
    }
    for (other in with_rules(topics, transform = "log")) {
      expect_identical(other$messages, text)
    }
    for (loud in with_rules(topics, verbose = TRUE)) {
      expect_identical(utils::tail(loud$messages, 1L), text)
      expect_identical(
        sum(startsWith(loud$messages, "TIPR prior aligned")), length(topics)
      )
      expect_identical(loud$warnings, got$warnings)
    }
  })

  it("counts a seed by the page it stands for", {
    redirects <- data.frame(from = url("/old"), to = url("/a"))
    seeds <- c(url("/old"), "HTTPS://Example.com:443/b", url(c("/x", "/x")))
    got <- run_urls(list(t = seeds), redirects_df = redirects)
    expect_identical(got$messages, "Seeds not found: t 1 of 3.\n")

    # Added as pages without links, the missing seeds are in the graph.
    got <- run_urls(
      list(t = seeds), redirects_df = redirects,
      prior_rules = prior_rules(inject_unmatched = TRUE)
    )
    expect_identical(got$messages, character(0))

    # A page that leaves through the leak sink is not.
    away <- data.frame(from = url("/b"), to = "https://example.org/b")
    got <- run_urls(
      list(t = url(c("/a", "/b"))), redirects_df = away,
      fold_rules = fold_rules(out_of_scope = "leak")
    )
    expect_identical(got$messages, "Seeds not found: t 1 of 2.\n")
  })

  it("warns for every topic when no page can be a start", {
    noindex <- data.frame(
      url = c("/a", "/b", "/c", "/d"), indexability_status = "noindex"
    )
    for (share in c(0, 0.1)) {
      got <- run(
        list(one = "/a", two = "/b"), indexability_df = noindex,
        prior_rules = prior_rules(uniform_share = share)
      )
      expect_identical(
        got$warnings, c(fallback_warning("one"), fallback_warning("two"))
      )
    }
  })

  it("leaves no condition behind for others to catch", {
    prior <- data.frame(url = c("/a", "/zzz"), weight = 1:2)
    expect_no_condition(pagerank(
      edges, prior_df = prior, clean_urls = FALSE,
      prior_rules = prior_rules(verbose = FALSE)
    ))
    run(list(t = "/a"))
    expect_null(.prior_listener$tell)
    expect_error(topic_sensitive_pagerank(edges, list(t = "/a"), damping = 2))
    expect_null(.prior_listener$tell)
  })

  it("says nothing about seeds when no link is left to score", {
    got <- run_urls(
      list(t = url(c("/a", "/zzz"))), keep_domains = "example.org"
    )
    expect_identical(nrow(got$value), 0L)
    expect_identical(got$warnings, character(0))
    expect_identical(got$messages, character(0))
  })
})
