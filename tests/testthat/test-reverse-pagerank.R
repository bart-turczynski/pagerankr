describe("compute_pagerank reverse = TRUE", {
  it("matches igraph::page_rank on a manually reversed edge list", {
    # Hand-built graph: A funnels outward (A->B, A->C), B->C.
    edges <- data.frame(
      from = c("A", "A", "B"),
      to = c("B", "C", "C")
    )

    pr_rev <- compute_pagerank(edges, reverse = TRUE)

    # Ground truth: igraph on the manually swapped edge list.
    edges_swapped <- data.frame(
      from = edges$to, to = edges$from
    )
    g_manual <- igraph::graph_from_data_frame(edges_swapped, directed = TRUE)
    pr_manual <- igraph::page_rank(g_manual)$vector

    got <- stats::setNames(pr_rev$pagerank, pr_rev$node_name)
    expect_equal(got[names(pr_manual)], pr_manual, tolerance = 1e-9)
  })

  it("equals running compute_pagerank on swapped columns", {
    edges <- data.frame(
      from = c("A", "A", "B", "C"),
      to = c("B", "C", "C", "A")
    )
    pr_rev <- compute_pagerank(edges, reverse = TRUE)

    edges_swapped <- data.frame(
      from = edges$to, to = edges$from
    )
    pr_swapped <- compute_pagerank(edges_swapped, reverse = FALSE)

    a <- pr_rev[order(pr_rev$node_name), ]
    b <- pr_swapped[order(pr_swapped$node_name), ]
    expect_equal(a$node_name, b$node_name)
    expect_equal(a$pagerank, b$pagerank, tolerance = 1e-12)
  })

  it("surfaces the outflow funnel: A scores highest reversed", {
    edges <- data.frame(
      from = c("A", "A", "B"),
      to = c("B", "C", "C")
    )
    pr_fwd <- compute_pagerank(edges, reverse = FALSE)
    pr_rev <- compute_pagerank(edges, reverse = TRUE)

    # Forward: C (pure inflow sink) is top. Reversed: A (pure outflow) is top.
    expect_equal(pr_fwd$node_name[which.max(pr_fwd$pagerank)], "C")
    expect_equal(pr_rev$node_name[which.max(pr_rev$pagerank)], "A")
  })

  it("preserves edge weights under reversal", {
    edges <- data.frame(
      from = c("A", "A", "B"),
      to = c("B", "C", "C"),
      w = c(5, 1, 1)
    )
    pr_rev <- compute_pagerank(edges, weight_col = "w", reverse = TRUE)

    edges_swapped <- data.frame(
      from = edges$to, to = edges$from, w = edges$w
    )
    pr_manual <- compute_pagerank(edges_swapped, weight_col = "w")

    a <- pr_rev[order(pr_rev$node_name), ]
    b <- pr_manual[order(pr_manual$node_name), ]
    expect_equal(a$pagerank, b$pagerank, tolerance = 1e-12)
  })

  it("reverse = FALSE is identical to the default", {
    edges <- data.frame(
      from = c("A", "B", "C"), to = c("B", "C", "A")
    )
    expect_equal(
      compute_pagerank(edges, reverse = FALSE),
      compute_pagerank(edges)
    )
  })

  it("errors on a non-logical reverse argument", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      compute_pagerank(edges, reverse = "yes"),
      "`reverse` must be a single logical value"
    )
    expect_error(
      compute_pagerank(edges, reverse = NA),
      "`reverse` must be a single logical value"
    )
  })
})

describe("pagerank wrapper reverse = TRUE", {
  it("equals running pagerank on swapped edge columns end-to-end", {
    edges <- data.frame(
      from = c("http://A.com/", "http://A.com/", "B.com"),
      to = c("B.com", "C.com", "C.com")
    )
    pr_rev <- pagerank(edges, reverse = TRUE)

    edges_swapped <- data.frame(
      from = edges$to, to = edges$from
    )
    pr_manual <- pagerank(edges_swapped, reverse = FALSE)

    a <- pr_rev[order(pr_rev$node_name), ]
    b <- pr_manual[order(pr_manual$node_name), ]
    expect_equal(a$node_name, b$node_name)
    expect_equal(a$pagerank, b$pagerank, tolerance = 1e-12)
  })

  it("allows nofollow_action = 'drop' under reverse", {
    edges <- data.frame(
      from = c("A", "A", "B"),
      to = c("B", "C", "C"),
      nofollow = c(FALSE, TRUE, FALSE)
    )
    expect_silent(
      pr <- pagerank(
        edges,
        nofollow_col = "nofollow", nofollow_action = "drop",
        reverse = TRUE, clean_edge_urls = FALSE
      )
    )
    expect_s3_class(pr, "data.frame")
  })

  it("errors on nofollow_action = 'evaporate' under reverse", {
    edges <- data.frame(
      from = c("A", "A"), to = c("B", "C"),
      nofollow = c(FALSE, TRUE)
    )
    expect_error(
      pagerank(
        edges,
        nofollow_col = "nofollow", nofollow_action = "evaporate",
        reverse = TRUE, clean_edge_urls = FALSE
      ),
      "evaporate.*reverse|reverse.*evaporate"
    )
  })

  it("errors when indexability_df is supplied under reverse", {
    edges <- data.frame(from = "A", to = "B")
    idx <- data.frame(
      url = "A", indexability_status = "noindex"
    )
    expect_error(
      pagerank(
        edges,
        indexability_df = idx, reverse = TRUE, clean_edge_urls = FALSE
      ),
      "indexability_df.*reverse|reverse.*indexability"
    )
  })

  it("is orthogonal to the TIPR prior (reverse + prior_df combine)", {
    edges <- data.frame(
      from = c("A", "A", "B"), to = c("B", "C", "C")
    )
    prior <- data.frame(url = "C", weight = 10)
    expect_silent(
      pr <- pagerank(
        edges,
        prior_df = prior, reverse = TRUE,
        clean_edge_urls = FALSE, prior_verbose = FALSE
      )
    )
    expect_true("prior_weight" %in% names(pr))
  })

  it("errors on a non-logical reverse argument", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      pagerank(edges, reverse = "yes"),
      "`reverse` must be a single logical value"
    )
  })
})

# --- Explicit-walk oracle (PAGE-sxggigma) ---
#
# The reversed graph is built by hand (each row's endpoints swapped, weights
# kept on their row) and walked by base-R power iteration on the dense matrix
# of helper-pagerank-oracle.R, whose dangling rows teleport to p.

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

expect_walk <- function(res, col, want) {
  got <- stats::setNames(res[[col]], res$node_name)
  expect_setequal(names(got), names(want))
  expect_lt(max(abs(got[names(want)] - want)), 1e-10)
}

describe("pagerank(reverse = TRUE) against an explicit walk", {
  edges <- data.frame(
    from = c("A", "A", "B", "C", "C", "D", "F"),
    to = c("B", "C", "C", "A", "D", "E", "A"),
    w = c(3, 1, 2, 5, 1, 4, 2)
  )
  nodes <- c("A", "B", "C", "D", "E", "F")
  uniform <- stats::setNames(rep(1 / 6, 6), nodes)

  it("matches the walk on the hand-transposed weighted list", {
    pr <- pagerank(edges, reverse = TRUE, weight_col = "w",
      clean_edge_urls = FALSE
    )
    expect_walk(pr, "pagerank", walk_scores(
      nodes, edges$to, edges$from, uniform, edges$w
    ))
  })

  it("matches the walk with a graded prior on the transposed list", {
    prior <- data.frame(url = c("E", "C"), weight = c(2, 1))
    p <- stats::setNames(c(0, 0, 1, 0, 2, 0) / 3, nodes)
    pr <- pagerank(
      edges,
      prior_df = prior, reverse = TRUE, weight_col = "w",
      clean_edge_urls = FALSE, prior_verbose = FALSE
    )
    expect_walk(pr, "prior_weight", p)
    expect_walk(pr, "pagerank", walk_scores(
      nodes, edges$to, edges$from, p, edges$w
    ))
  })

  it("equals the forward run on hand-swapped weighted columns", {
    rev_pr <- pagerank(edges, reverse = TRUE, weight_col = "w",
      clean_edge_urls = FALSE
    )
    swapped <- data.frame(from = edges$to, to = edges$from, w = edges$w)
    fwd <- pagerank(swapped, weight_col = "w", clean_edge_urls = FALSE)
    expect_walk(rev_pr, "pagerank",
      stats::setNames(fwd$pagerank, fwd$node_name)
    )
  })

  it("leaks only walks entering the folded page in the scored direction", {
    oos <- data.frame(from = c("X", "Y", "A"), to = c("A", "A", "Z"))
    can <- data.frame(from = "A", to = "outside")
    run <- function(reverse) {
      pagerank(oos,
        canonicals_df = can, out_of_scope_fold = "leak",
        clean_edge_urls = FALSE, clean_canonical_urls = FALSE,
        drop_isolates_flag = FALSE, reverse = reverse
      )
    }
    # X and Y feed the sink forward, only Z in reverse. Each feeder
    # contributes d / (1 - d) = 17/3 times its own mass to the sink.
    for (reverse in c(FALSE, TRUE)) {
      pr <- run(reverse)
      leaked <- if (reverse) 17 / 26 else 34 / 43
      expect_identical(pr$node_name, c("X", "Y", "Z"))
      expect_walk(pr, "pagerank", c(X = 1, Y = 1, Z = 1) * (1 - leaked) / 3)
      mass <- attr(pr, "transition_audit")$mass
      expect_equal(mass$leaked, leaked, tolerance = 1e-9)
      expect_equal(mass$reported, 1 - leaked, tolerance = 1e-9)
    }
  })

  it("checks normalized weights at the source of each reverse leak step", {
    edges <- data.frame(from = c("A", "B"), to = c("B", "A"), w = 1)
    run <- function(edges, reverse) {
      pagerank(edges,
        canonicals_df = data.frame(from = "A", to = "outside"),
        clean_edge_urls = FALSE, clean_canonical_urls = FALSE,
        weight_col = "w", weight_expected_total = 1,
        reverse = reverse, out_of_scope_fold = "leak"
      )
    }
    rev_pr <- run(edges, TRUE)
    fwd <- run(data.frame(from = edges$to, to = edges$from, w = 1), FALSE)
    expect_identical(rev_pr$node_name, "B")
    expect_equal(rev_pr$pagerank, fwd$pagerank)
    expect_equal(attr(rev_pr, "transition_audit")$mass$leaked, 0.85)
    edges$w[1] <- 0.5
    expect_error(run(edges, TRUE), "total")
  })

  it("preserves weighted reverse choices between a real page and a leak", {
    edges <- data.frame(
      from = factor(c("A", "B", "C", "D")),
      to = factor(c("C", "C", "B", "A")),
      w = c(3, 1, 2, 1)
    )
    run <- function(policy) {
      pagerank(edges,
        canonicals_df = data.frame(from = "A", to = "outside"),
        clean_edge_urls = FALSE, clean_canonical_urls = FALSE,
        weight_col = "w", reverse = TRUE, out_of_scope_fold = policy
      )
    }
    # C sends 3/4 to the sink and 1/4 to B. A -> D disappears in the
    # reversed walk, leaving D isolated and the sink absorbing.
    expect_no_warning(leak <- run("leak"))
    want <- walk_scores(
      c("B", "C", "sink"), c("C", "C", "B", "sink"),
      c("sink", "B", "C", "sink"), c(B = 1, C = 1, sink = 0), c(3, 1, 2, 1)
    )
    expect_identical(leak$node_name, c("B", "C"))
    expect_walk(leak, "pagerank", want[c("B", "C")])
    expect_equal(attr(leak, "transition_audit")$mass$leaked, want[["sink"]])

    keep <- run("keep")
    expect_identical(keep$node_name, c("A", "B", "C", "D"))
    expect_walk(keep, "pagerank", walk_scores(
      c("A", "B", "C", "D"), edges$to, edges$from,
      c(A = 1, B = 1, C = 1, D = 1), edges$w
    ))
    expect_equal(attr(keep, "transition_audit")$mass$leaked, 0)
  })
})
