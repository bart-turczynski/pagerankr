describe("seed_prior", {
  it("builds an equal-weight prior from a character vector", {
    p <- seed_prior(c("/ai", "/ai-demo"))
    expect_equal(p$url, c("/ai", "/ai-demo"))
    expect_equal(p$weight, c(1, 1))
  })

  it("recycles a scalar seed_weight and accepts per-seed weights", {
    expect_equal(
      seed_prior(c("a", "b"), seed_weight = 3)$weight, c(3, 3)
    )
    expect_equal(
      seed_prior(c("a", "b"), seed_weight = c(2, 5))$weight, c(2, 5)
    )
  })

  it("reads URL/weight columns from a data frame", {
    df <- data.frame(
      url = c("a", "b"), weight = c(4, 1)
    )
    expect_equal(seed_prior(df)$weight, c(4, 1))
  })

  it("rejects seed_weight alongside a data frame", {
    df <- data.frame(url = "a", weight = 1)
    expect_error(
      seed_prior(df, seed_weight = 2),
      "applies only when `seeds` is a character vector"
    )
  })

  it("errors on negative weights and on empty seed sets", {
    expect_error(
      seed_prior("a", seed_weight = -1),
      "must be non-negative"
    )
    expect_error(seed_prior(c(NA, "")), "no usable seed URLs")
  })

  it("errors on a mismatched seed_weight length", {
    expect_error(
      seed_prior(c("a", "b", "c"), seed_weight = c(1, 2)),
      "length 1 or match the number of seeds"
    )
  })

  it("errors when seeds data frame lacks required columns", {
    expect_error(
      seed_prior(data.frame(x = 1)),
      "must have"
    )
  })

  it("errors when seed_weight is non-numeric", {
    expect_error(
      seed_prior(c("a", "b"), seed_weight = "bad"),
      "must be numeric or NULL"
    )
  })

  it("errors when seeds is neither a character vector nor a data frame", {
    expect_error(
      seed_prior(123),
      "must be a character vector of URLs or a data frame"
    )
  })
})

describe("topic_feeder_pagerank", {
  # F1 feeds the cluster {X1, X2} via two links; F2 feeds X1 only;
  # N1 -> N2 is noise disconnected from the cluster.
  edges <- data.frame(
    from = c("F1", "F1", "F2", "X1", "N1"),
    to = c("X1", "X2", "X1", "X2", "N2")
  )

  it("surfaces feeders: F1 (feeds both) outranks F2 (feeds one)", {
    fr <- topic_feeder_pagerank(
      edges, seeds = c("X1", "X2"),
      clean_urls = FALSE, prior_rules = prior_rules(verbose = FALSE)
    )
    feeders <- fr[fr$prior_weight == 0, ]
    # Top feeder by construction is F1; F2 is the weaker feeder.
    expect_equal(feeders$node_name[1], "F1")
    expect_gt(
      feeders$pagerank[feeders$node_name == "F1"],
      feeders$pagerank[feeders$node_name == "F2"]
    )
    # Noise disconnected from the cluster earns no feeder credit.
    noise <- feeders$pagerank[feeders$node_name %in% c("N1", "N2")]
    expect_equal(noise, c(0, 0))
  })

  it("places the cluster's teleport mass on the seeds only", {
    fr <- topic_feeder_pagerank(
      edges, seeds = c("X1", "X2"),
      clean_urls = FALSE, prior_rules = prior_rules(verbose = FALSE)
    )
    seeds <- fr$node_name[fr$prior_weight > 0]
    expect_setequal(seeds, c("X1", "X2"))
  })

  it("equals pagerank() with the same prior under reverse = TRUE", {
    fr <- topic_feeder_pagerank(
      edges, seeds = c("X1", "X2"),
      clean_urls = FALSE, prior_rules = prior_rules(verbose = FALSE)
    )
    prior <- seed_prior(c("X1", "X2"))
    manual <- pagerank(
      edges, prior_df = prior, reverse = TRUE,
      clean_urls = FALSE, prior_rules = prior_rules(verbose = FALSE)
    )
    a <- fr[order(fr$node_name), ]
    b <- manual[order(manual$node_name), ]
    expect_equal(a$node_name, b$node_name)
    expect_equal(a$pagerank, b$pagerank, tolerance = 1e-12)
  })

  it("differs from forward topic_sensitive_pagerank (flow direction matters)", {
    feeders <- topic_feeder_pagerank(
      edges, seeds = c("X1", "X2"),
      clean_urls = FALSE, prior_rules = prior_rules(verbose = FALSE)
    )
    auth <- topic_sensitive_pagerank(
      edges, topics = list(cluster = c("X1", "X2")),
      clean_urls = FALSE, prior_rules = prior_rules(verbose = FALSE)
    )
    # Forward (authority) credits the cluster itself; reverse credits feeders.
    top_feeder <- feeders$node_name[feeders$prior_weight == 0][1]
    top_auth <- auth$node_name[which.max(auth$cluster)]
    expect_equal(top_feeder, "F1")
    expect_true(top_auth %in% c("X1", "X2"))
    expect_false(top_feeder == top_auth)
  })

  it("records reverse = TRUE in the transition audit", {
    fr <- topic_feeder_pagerank(
      edges, seeds = c("X1", "X2"),
      clean_urls = FALSE, prior_rules = prior_rules(verbose = FALSE)
    )
    expect_true(attr(fr, "transition_audit")$config$reverse)
  })

  it("is sorted by pagerank descending", {
    fr <- topic_feeder_pagerank(
      edges, seeds = c("X1", "X2"),
      clean_urls = FALSE, prior_rules = prior_rules(verbose = FALSE)
    )
    expect_false(is.unsorted(rev(fr$pagerank)))
  })

  it("honors graded cluster weights", {
    expect_silent(
      fr <- topic_feeder_pagerank(
        edges,
        seeds = data.frame(
          url = c("X1", "X2"), weight = c(3, 1)
        ),
        clean_urls = FALSE, prior_rules = prior_rules(verbose = FALSE)
      )
    )
    pw <- stats::setNames(fr$prior_weight, fr$node_name)
    expect_gt(pw[["X1"]], pw[["X2"]])
  })

  it("rejects caller-owned prior and reverse arguments", {
    for (arg in list(
      list(prior_df = data.frame(url = "X1", weight = 1)),
      list(reverse = FALSE)
    )) {
      expect_error(
        do.call(
          topic_feeder_pagerank,
          c(list(edges, seeds = "X1", clean_urls = FALSE), arg)
        ),
        "Do not pass"
      )
    }
    expect_error(
      topic_feeder_pagerank(
        edges, "X1", prior_rules = prior_rules(weight_col = "w")
      ),
      "Name your column in `seed_weight_col`."
    )
  })

  it("errors on a non-data-frame edge list", {
    expect_error(
      topic_feeder_pagerank(list(), seeds = "X1"),
      "must be a data frame"
    )
  })

  it("inherits pagerank()'s reverse-mode guards (evaporate is rejected)", {
    nf <- data.frame(
      from = c("F1", "F1"), to = c("X1", "X2"),
      nofollow = c(FALSE, TRUE)
    )
    expect_error(
      topic_feeder_pagerank(
        nf, seeds = c("X1", "X2"),
        nofollow_col = "nofollow", nofollow_action = "evaporate",
        clean_urls = FALSE, prior_rules = prior_rules(verbose = FALSE)
      ),
      "evaporate.*reverse|reverse.*evaporate"
    )
  })
})

# --- Explicit-walk oracle (PAGE-sxggigma) ---
#
# The teleport vector p is built by hand from the seeds and the reversed graph
# by hand-swapping each row's endpoints (weights stay on their row). The walk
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

expect_walk <- function(res, col, want) {
  got <- named_col(res, col)
  expect_setequal(names(got), names(want))
  expect_lt(max(abs(got[names(want)] - want)), walk_tol)
}

describe("topic_feeder_pagerank against an explicit reversed walk", {
  # Six pages, asymmetric edge weights, /e has no outlinks and /f no inlinks.
  edges <- data.frame(
    from = c("/a", "/a", "/b", "/c", "/c", "/d", "/f"),
    to = c("/b", "/c", "/c", "/a", "/d", "/e", "/a"),
    w = c(3, 1, 2, 5, 1, 4, 2)
  )
  nodes <- c("/a", "/b", "/c", "/d", "/e", "/f")
  seeds <- data.frame(url = c("/e", "/c"), weight = c(2, 1))
  p <- hand_teleport(nodes, seeds$url, seeds$weight)
  want <- walk_scores(nodes, edges$to, edges$from, p, edges$w)
  # `verbose` is TRUE by default, so the zero-overlap warning can fire.
  run_fr <- function(e = edges, s = seeds, ...) {
    suppressMessages(topic_feeder_pagerank(
      e, s,
      weight_col = "w", clean_urls = FALSE, ...
    ))
  }

  it("matches the walk on hand-transposed edges, by name then order", {
    fr <- run_fr()
    expect_walk(fr, "pagerank", want)
    expect_walk(fr, "prior_weight", p)
    # Order: by score descending; the oracle has no near ties here.
    expect_gt(min(diff(sort(want))), 1e-6)
    expect_identical(fr$node_name, names(want)[order(-want, names(want))])
  })

  it("agrees with igraph::page_rank on a hand-swapped graph", {
    g <- igraph::graph_from_data_frame(
      data.frame(from = edges$to, to = edges$from),
      vertices = data.frame(name = nodes)
    )
    ref <- igraph::page_rank(
      g,
      personalized = unname(p[igraph::V(g)$name]),
      damping = 0.85, weights = edges$w
    )$vector
    expect_walk(run_fr(), "pagerank", ref)
  })

  it("keeps the convergence diagnostic of the underlying reverse run", {
    fr <- run_fr()
    direct <- pagerank(
      edges,
      prior_df = seed_prior(seeds), reverse = TRUE, weight_col = "w",
      clean_urls = FALSE, prior_rules = prior_rules(verbose = FALSE)
    )
    expect_s3_class(attr(fr, "convergence"), "pagerank_convergence")
    expect_identical(attr(fr, "convergence"), attr(direct, "convergence"))
    expect_true(attr(fr, "convergence")$tol_met)
  })

  it("is invariant to edge and seed row order", {
    base <- run_fr()
    perm <- run_fr(edges[c(4, 7, 1, 6, 3, 5, 2), ], seeds[2:1, ])
    expect_identical(perm$node_name, base$node_name)
    for (col in c("pagerank", "prior_weight")) {
      expect_lt(max(abs(perm[[col]] - base[[col]])), 1e-12)
    }
  })

  it("warns and scores as uniform reverse PageRank on zero overlap", {
    uniform <- stats::setNames(rep(1 / 6, 6), nodes)
    expect_warning(
      fr <- run_fr(s = "/zzz"),
      "prior gives no page a weight"
    )
    expect_walk(fr, "prior_weight", uniform)
    expect_walk(
      fr, "pagerank",
      walk_scores(nodes, edges$to, edges$from, uniform, edges$w)
    )
  })

  it("adds the weights of seeds folding onto one vertex", {
    fr <- run_fr(
      s = data.frame(url = c("/old", "/e", "/c"), weight = c(1, 1, 1)),
      redirects_df = data.frame(from = "/old", to = "/e")
    )
    # By hand: /old folds onto /e, so /e carries 2 against /c's 1 (= p).
    expect_walk(fr, "prior_weight", p)
    expect_walk(fr, "pagerank", want)
  })
})
