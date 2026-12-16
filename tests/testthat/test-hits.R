describe("compute_hits", {
  it("matches igraph::hits_scores on a hand-built graph", {
    edges <- data.frame(
      from = c("A", "A", "B"),
      to = c("B", "C", "C")
    )
    res <- compute_hits(edges)

    g <- igraph::graph_from_data_frame(edges, directed = TRUE)
    truth <- igraph::hits_scores(g)

    got_hub <- stats::setNames(res$hub, res$node_name)
    got_auth <- stats::setNames(res$authority, res$node_name)
    expect_equal(got_hub[names(truth$hub)], truth$hub, tolerance = 1e-9)
    expect_equal(
      got_auth[names(truth$authority)], truth$authority,
      tolerance = 1e-9
    )
  })

  it("returns node_name, hub and authority columns", {
    edges <- data.frame(from = c("A", "B"), to = c("B", "C"))
    res <- compute_hits(edges)
    expect_named(res, c("node_name", "hub", "authority"))
    expect_equal(nrow(res), 3)
  })

  it("encodes Kleinberg direction semantics", {
    # A is a pure hub (only points out); C is a pure authority (only pointed
    # to). Good hubs point to good authorities and vice versa.
    edges <- data.frame(
      from = c("A", "A", "B"),
      to = c("B", "C", "C")
    )
    res <- compute_hits(edges)
    expect_equal(res$node_name[which.max(res$hub)], "A")
    expect_equal(res$node_name[which.max(res$authority)], "C")
  })

  it("scales scores so the maximum is 1 by default", {
    edges <- data.frame(from = c("A", "A", "B"), to = c("B", "C", "C"))
    res <- compute_hits(edges)
    expect_equal(max(res$hub), 1, tolerance = 1e-9)
    expect_equal(max(res$authority), 1, tolerance = 1e-9)
  })

  it("scale = FALSE returns unit-norm eigenvectors", {
    edges <- data.frame(from = c("A", "A", "B"), to = c("B", "C", "C"))
    res <- compute_hits(edges, scale = FALSE)
    expect_equal(sum(res$hub^2), 1, tolerance = 1e-9)
    expect_equal(sum(res$authority^2), 1, tolerance = 1e-9)
  })

  it("retains isolates supplied via vertices_df with zero scores", {
    edges <- data.frame(from = c("A", "B"), to = c("B", "C"))
    verts <- data.frame(node_name = c("A", "B", "C", "D"))
    res <- compute_hits(edges, vertices_df = verts)
    expect_true("D" %in% res$node_name)
    d <- res[res$node_name == "D", ]
    expect_equal(d$hub, 0)
    expect_equal(d$authority, 0)
  })

  it("honors edge weights", {
    edges <- data.frame(
      from = c("A", "A", "B"),
      to = c("B", "C", "C"),
      w = c(5, 1, 1)
    )
    res <- compute_hits(edges, weight_col = "w")

    g <- igraph::graph_from_data_frame(
      edges[, c("from", "to")],
      directed = TRUE
    )
    truth <- igraph::hits_scores(g, weights = edges$w)
    got_auth <- stats::setNames(res$authority, res$node_name)
    expect_equal(
      got_auth[names(truth$authority)], truth$authority,
      tolerance = 1e-9
    )
  })

  it("returns an empty data frame for an empty edge list", {
    res <- compute_hits(data.frame(from = character(0), to = character(0)))
    expect_named(res, c("node_name", "hub", "authority"))
    expect_equal(nrow(res), 0)
  })

  it("drops NA edges before computation", {
    edges <- data.frame(
      from = c("A", NA, "B"),
      to = c("B", "C", NA)
    )
    res <- compute_hits(edges)
    # Only A -> B survives.
    expect_setequal(res$node_name, c("A", "B"))
  })

  it("errors on duplicate output column names", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      compute_hits(edges, hub_col = "node_name"),
      "must be distinct"
    )
  })

  it("errors on a non-logical scale argument", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(compute_hits(edges, scale = "yes"), "`scale` must be")
  })
})

describe("hits wrapper", {
  it("aligns its vertex set with pagerank() on the same input", {
    edges <- data.frame(
      from = c("http://A.com/", "http://A.com/", "B.com"),
      to = c("B.com", "C.com", "C.com")
    )
    h <- hits(edges)
    pr <- pagerank(edges)
    expect_setequal(h$node_name, pr$node_name)
  })

  it("canonicalizes URLs through the shared rurl profile", {
    # Trailing-slash / fragment variants fold to the same cleaned node as in
    # pagerank(), so the node set is the cleaned form.
    edges <- data.frame(
      from = c("http://A.com/", "http://A.com"),
      to = c("B.com#frag", "B.com")
    )
    h <- hits(edges)
    pr <- pagerank(edges)
    expect_setequal(h$node_name, pr$node_name)
  })

  it("folds redirects into the same identities as pagerank()", {
    edges <- data.frame(
      from = c("A.com", "B.com"),
      to = c("B.com", "C.com")
    )
    redirects <- data.frame(
      from = "B.com", to = "C.com"
    )
    h <- hits(edges, redirects_df = redirects)
    pr <- pagerank(edges, redirects_df = redirects)
    expect_setequal(h$node_name, pr$node_name)
    expect_false("B.com" %in% h$node_name)
  })

  it("surfaces hub vs authority on a cleaned graph", {
    edges <- data.frame(
      from = c("http://A.com/", "http://A.com/", "B.com"),
      to = c("B.com", "C.com", "C.com")
    )
    h <- hits(edges)
    top_hub <- h$node_name[which.max(h$hub)]
    top_auth <- h$node_name[which.max(h$authority)]
    # Host is lowercased by the shared canonicalization profile.
    expect_true(grepl("a.com", top_hub, fixed = TRUE))
    expect_true(grepl("c.com", top_auth, fixed = TRUE))
  })

  it("keeps isolates when drop_isolates_flag = FALSE", {
    edges <- rbind(
      data.frame(from = "A", to = "B"),
      data.frame(from = "ISO", to = "LAND")
    )
    h <- hits(edges, drop_isolates_flag = FALSE, clean_edge_urls = FALSE)
    expect_true(all(c("A", "B", "ISO", "LAND") %in% h$node_name))
  })

  it("respects domain filtering (user-filtered graph HITS)", {
    edges <- data.frame(
      from = c("http://site.com/a", "http://site.com/a"),
      to = c("http://site.com/b", "http://other.com/x")
    )
    h <- hits(edges, keep_domains = "site.com")
    expect_false(any(grepl("other.com", h$node_name)))
  })

  it("counts duplicate link slots under count_instances", {
    edges <- data.frame(
      from = c("A", "A", "A"),
      to = c("B", "C", "C")
    )
    # A -> C twice should make C a stronger authority than B.
    h <- hits(edges,
      duplicate_edge_policy = "count_instances",
      clean_edge_urls = FALSE
    )
    auth <- stats::setNames(h$authority, h$node_name)
    expect_gt(auth[["C"]], auth[["B"]])
  })

  it("errors on a non-data-frame edge list", {
    expect_error(hits(list(a = 1)), "must be a data frame")
  })
})

describe("compute_hits input validation", {
  it("errors on a non-data-frame edge list", {
    expect_error(compute_hits(list(from = "A")), "must be a data frame")
  })

  it("errors on nonempty edge list missing from/to columns", {
    edges <- data.frame(src = "A", dst = "B")
    expect_error(compute_hits(edges, from_col = "from"), "'from'")
  })

  it("errors on a non-data-frame vertices_df", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      compute_hits(edges, vertices_df = list(node_name = "A")),
      "must be a data frame"
    )
  })

  it("errors on nonempty vertices_df missing the vertex column", {
    edges <- data.frame(from = "A", to = "B")
    verts <- data.frame(bad_col = "A")
    expect_error(
      compute_hits(edges, vertices_df = verts),
      "must have a column named"
    )
  })

  it("errors on an empty pr_node_col string", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      compute_hits(edges, pr_node_col = ""),
      "non-empty character strings"
    )
  })

  it("errors on a non-character weight_col", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      compute_hits(edges, weight_col = 1L),
      "single character string"
    )
  })

  it("errors when weight_col is absent from edge_list_df", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(compute_hits(edges, weight_col = "w"), "not found")
  })

  it("errors when weight_col column is not numeric", {
    edges <- data.frame(from = "A", to = "B", w = "heavy")
    expect_error(
      compute_hits(edges, weight_col = "w"),
      "must be a numeric column"
    )
  })
})

describe("hits wrapper input validation", {
  it("errors on a non-data-frame redirects_df", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      hits(edges, redirects_df = list(from = "A")),
      "must be a data frame"
    )
  })

  it("errors on a non-data-frame canonicals_df", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      hits(edges, canonicals_df = list(from = "A")),
      "must be a data frame"
    )
  })

  it("errors on a non-logical clean_canonical_urls", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      hits(edges, clean_canonical_urls = "yes"),
      "single logical value"
    )
  })

  it("errors when nonempty canonicals_df is missing required columns", {
    edges <- data.frame(from = "A", to = "B")
    canonicals <- data.frame(bad_col = "A")
    expect_error(hits(edges, canonicals_df = canonicals), "must have '")
  })

  it("errors on a non-logical clean_edge_urls", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(hits(edges, clean_edge_urls = "yes"), "single logical value")
  })

  it("errors on a non-logical clean_redirect_urls", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      hits(edges, clean_redirect_urls = "yes"),
      "single logical value"
    )
  })

  it("errors on a non-list rurl_params", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(hits(edges, rurl_params = "bad"), "must be a list")
  })

  it("errors on a non-logical drop_isolates_flag", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(hits(edges, drop_isolates_flag = 1), "single logical value")
  })

  it("errors on a non-character weight_col", {
    edges <- data.frame(from = "A", to = "B", w = 1)
    expect_error(hits(edges, weight_col = 1L), "single character string")
  })

  it("errors when weight_col is absent from edge_list_df", {
    edges <- data.frame(from = "A", to = "B")
    expect_error(hits(edges, weight_col = "missing"), "not found")
  })
})

describe("hits wrapper canonicals_df path", {
  it("folds canonicals into the same node identities as pagerank()", {
    edges <- data.frame(from = c("A.com", "B.com"), to = c("B.com", "C.com"))
    canonicals <- data.frame(from = "B.com", to = "C.com")
    h <- hits(edges, canonicals_df = canonicals)
    pr <- pagerank(edges, canonicals_df = canonicals)
    expect_setequal(h$node_name, pr$node_name)
    expect_false("B.com" %in% h$node_name)
  })
})

# Pins against igraph::hits_scores() on fixtures with a unique leading
# direction, plus invariant relations where the leading eigenspace is not
# unique. Exact vectors are never compared on nonunique eigenspaces.

hits_fixture_unweighted <- function() {
  data.frame(from = c("A", "A", "B"), to = c("B", "C", "C"))
}

hits_fixture_weighted <- function(w = c(5, 1, 1)) {
  data.frame(from = c("A", "A", "B"), to = c("B", "C", "C"), w = w)
}

# Collect every warning raised by `expr`, keeping its value.
hits_collect <- function(expr) {
  log <- new.env()
  log$msgs <- character(0)
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      log$msgs <- c(log$msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = log$msgs)
}

# Dense adjacency matrix: rows are sources, columns are targets.
hits_dense_adjacency <- function(edges, weight_col = NULL) {
  nodes <- unique(c(edges$from, edges$to))
  w <- if (is.null(weight_col)) {
    rep(1, nrow(edges))
  } else {
    edges[[weight_col]]
  }
  adj <- matrix(0, length(nodes), length(nodes),
    dimnames = list(nodes, nodes)
  )
  adj[cbind(edges$from, edges$to)] <- w
  adj
}

# Leading eigenvalues of t(A) %*% A (authority) and A %*% t(A) (hub).
hits_leading_values <- function(adj) {
  list(
    authority = eigen(crossprod(adj), symmetric = TRUE,
      only.values = TRUE)$values,
    hub = eigen(tcrossprod(adj), symmetric = TRUE,
      only.values = TRUE)$values
  )
}

expect_unique_leading_direction <- function(edges, weight_col = NULL) {
  vals <- hits_leading_values(hits_dense_adjacency(edges, weight_col))
  expect_gt(vals$authority[1] - vals$authority[2], 1e-6)
  expect_gt(vals$hub[1] - vals$hub[2], 1e-6)
}

expect_nonunique_leading <- function(edges) {
  vals <- hits_leading_values(hits_dense_adjacency(edges))
  expect_gte(sum(abs(vals$authority - vals$authority[1]) < 1e-9), 2)
}

# Named comparison with igraph::hits_scores() on graph `g`, then the output
# row order against igraph's vertex order.
expect_hits_matches_graph <- function(res, g, weights = NULL, scale = TRUE) {
  truth <- igraph::hits_scores(g, scale = scale, weights = weights)
  got_hub <- stats::setNames(res$hub, res$node_name)
  got_auth <- stats::setNames(res$authority, res$node_name)
  expect_equal(got_hub[names(truth$hub)], truth$hub, tolerance = 1e-9)
  expect_equal(
    got_auth[names(truth$authority)], truth$authority,
    tolerance = 1e-9
  )
  expect_identical(res$node_name, names(truth$hub))
}

# Relations that hold for any leading pair, even on a nonunique eigenspace:
# authority is an eigenvector of t(A) %*% A at the top eigenvalue, hub is
# proportional to A %*% authority, scores are nonnegative, and the scale
# matches `scale`. `unit_hub = FALSE` skips the hub norm check where igraph
# returns a shorter hub on a nonunique eigenspace (pinned separately).
expect_hits_relations <- function(res, edges, scale = TRUE,
                                  weight_col = NULL, unit_hub = TRUE) {
  adj <- hits_dense_adjacency(edges, weight_col)
  nodes <- rownames(adj)
  hub <- res$hub[match(nodes, res$node_name)]
  auth <- res$authority[match(nodes, res$node_name)]
  ata <- crossprod(adj)
  top <- max(eigen(ata, symmetric = TRUE, only.values = TRUE)$values)
  expect_equal(as.vector(ata %*% auth), top * auth, tolerance = 1e-8)
  ax <- as.vector(adj %*% auth)
  hub_factor <- sum(ax * hub) / sum(hub * hub)
  expect_equal(ax, hub_factor * hub, tolerance = 1e-8)
  expect_gte(min(hub), -1e-12)
  expect_gte(min(auth), -1e-12)
  if (scale) {
    expect_equal(max(hub), 1, tolerance = 1e-9)
    expect_equal(max(auth), 1, tolerance = 1e-9)
  } else {
    expect_equal(sum(auth^2), 1, tolerance = 1e-9)
    if (unit_hub) {
      expect_equal(sum(hub^2), 1, tolerance = 1e-9)
    }
  }
}

describe("compute_hits agrees with igraph::hits_scores()", {
  it("matches igraph at scale = TRUE on the unweighted fixture", {
    edges <- hits_fixture_unweighted()
    expect_unique_leading_direction(edges)
    g <- igraph::graph_from_data_frame(edges, directed = TRUE)
    expect_hits_matches_graph(compute_hits(edges), g)
  })

  it("matches igraph at scale = FALSE on the unweighted fixture", {
    edges <- hits_fixture_unweighted()
    expect_unique_leading_direction(edges)
    g <- igraph::graph_from_data_frame(edges, directed = TRUE)
    res <- compute_hits(edges, scale = FALSE)
    expect_hits_matches_graph(res, g, scale = FALSE)
  })

  it("matches igraph hub and authority on the weighted fixture", {
    edges <- hits_fixture_weighted()
    expect_unique_leading_direction(edges, "w")
    g <- igraph::graph_from_data_frame(edges[, 1:2], directed = TRUE)
    res <- compute_hits(edges, weight_col = "w")
    expect_hits_matches_graph(res, g, weights = edges$w)
  })

  it("matches igraph at scale = FALSE on the weighted fixture", {
    edges <- hits_fixture_weighted()
    expect_unique_leading_direction(edges, "w")
    g <- igraph::graph_from_data_frame(edges[, 1:2], directed = TRUE)
    res <- compute_hits(edges, weight_col = "w", scale = FALSE)
    expect_hits_matches_graph(res, g, weights = edges$w, scale = FALSE)
  })
})

describe("compute_hits eigenvector relations", {
  it("holds on two disjoint edges with a 2-dim leading eigenspace", {
    edges <- data.frame(from = c("A", "C"), to = c("B", "D"))
    expect_nonunique_leading(edges)
    expect_hits_relations(compute_hits(edges), edges, scale = TRUE)
    expect_hits_relations(
      compute_hits(edges, scale = FALSE), edges,
      scale = FALSE, unit_hub = FALSE
    )
  })

  it("bounds the hub norm on two disjoint edges at scale = FALSE", {
    # On the nonunique hub eigenspace of A -> B, C -> D, igraph's hub norm
    # varies between runs: 1 in some, near 1 / sqrt(2) in others. Both are
    # eigenvectors, so only the bound is pinned. The roxygen says unit norm
    # holds for a unique leading direction; no score change ships here.
    edges <- data.frame(from = c("A", "C"), to = c("B", "D"))
    res <- compute_hits(edges, scale = FALSE)
    expect_gt(sum(res$hub^2), 0.4)
    expect_lte(sum(res$hub^2), 1 + 1e-9)
    expect_equal(sum(res$authority^2), 1, tolerance = 1e-9)
  })

  it("holds on a symmetric two-cycle with a 2-dim leading eigenspace", {
    edges <- data.frame(from = c("A", "B"), to = c("B", "A"))
    expect_nonunique_leading(edges)
    expect_hits_relations(compute_hits(edges), edges, scale = TRUE)
    expect_hits_relations(
      compute_hits(edges, scale = FALSE), edges,
      scale = FALSE
    )
  })

  it("holds on the weighted fixture at both scales", {
    edges <- hits_fixture_weighted()
    res_max <- compute_hits(edges, weight_col = "w")
    expect_hits_relations(res_max, edges, scale = TRUE, weight_col = "w")
    res_unit <- compute_hits(edges, weight_col = "w", scale = FALSE)
    expect_hits_relations(
      res_unit, edges,
      scale = FALSE, weight_col = "w"
    )
  })
})

describe("compute_hits on filtered, isolated and edgeless inputs", {
  it("matches igraph on the kept edges and their aligned weights", {
    edges <- data.frame(
      from = c("A", NA, "A", "B"),
      to = c("B", "C", "C", "C"),
      w = c(5, 100, 1, 2)
    )
    kept <- edges[!is.na(edges$from) & !is.na(edges$to), ]
    expect_unique_leading_direction(kept, "w")
    res <- compute_hits(edges, weight_col = "w")
    expect_setequal(res$node_name, c("A", "B", "C"))
    g <- igraph::graph_from_data_frame(kept[, 1:2], directed = TRUE)
    expect_hits_matches_graph(res, g, weights = kept$w)
  })

  it("matches igraph with an isolate kept via vertices_df", {
    edges <- hits_fixture_unweighted()
    verts <- data.frame(node_name = c("A", "B", "C", "D"))
    res <- compute_hits(edges, vertices_df = verts)
    g <- igraph::graph_from_data_frame(
      edges,
      directed = TRUE,
      vertices = verts$node_name
    )
    expect_hits_matches_graph(res, g)
    iso <- res[res$node_name == "D", ]
    expect_lt(max(abs(iso$hub), abs(iso$authority)), 1e-12)
  })

  it("scores every vertex 1 when vertices_df is the only input", {
    # igraph special-cases an edgeless graph; this pins that parity at both
    # scales, so the roxygen note on edgeless graphs stays true.
    edges <- data.frame(from = character(0), to = character(0))
    verts <- data.frame(node_name = c("A", "B"))
    g <- igraph::make_empty_graph(n = 2, directed = TRUE)
    igraph::V(g)$name <- c("A", "B")
    for (s in c(TRUE, FALSE)) {
      res <- compute_hits(edges, vertices_df = verts, scale = s)
      expect_hits_matches_graph(res, g, scale = s)
      expect_equal(res$hub, c(1, 1))
      expect_equal(res$authority, c(1, 1))
    }
  })

  it("returns zero-row frames for empty inputs", {
    no_edges <- data.frame(from = character(0), to = character(0))
    empty_verts <- data.frame(node_name = character(0))
    empty_w <- data.frame(
      from = character(0), to = character(0), w = numeric(0)
    )
    all_na <- data.frame(from = c("A", NA), to = c(NA, "B"), w = c(1, 2))
    results <- list(
      compute_hits(no_edges),
      compute_hits(no_edges, vertices_df = empty_verts),
      compute_hits(empty_w, weight_col = "w"),
      compute_hits(all_na, weight_col = "w")
    )
    for (res in results) {
      expect_identical(nrow(res), 0L)
      expect_named(res, c("node_name", "hub", "authority"))
      expect_type(res$hub, "double")
    }
  })
})

describe("compute_hits under invalid edge weights", {
  it("errors for each invalid kind under the default validation", {
    expect_error(
      compute_hits(hits_fixture_weighted(c(5, -1, 1)), weight_col = "w"),
      "Invalid edge weights in `w`: 1 negative weight",
      fixed = TRUE
    )
    expect_error(
      compute_hits(hits_fixture_weighted(c(5, NA, 1)), weight_col = "w"),
      "1 non-finite weight",
      fixed = TRUE
    )
    expect_error(
      compute_hits(hits_fixture_weighted(c(5, Inf, 1)), weight_col = "w"),
      "0 NA, 0 NaN, 1 Inf",
      fixed = TRUE
    )
    expect_error(
      compute_hits(hits_fixture_weighted(c(0, 0, 1)), weight_col = "w"),
      "all-zero outgoing weights",
      fixed = TRUE
    )
  })

  it("warns and keeps igraph's negative-weight scores under 'warning'", {
    edges <- hits_fixture_weighted(c(5, -1, 1))
    g <- igraph::graph_from_data_frame(edges[, 1:2], directed = TRUE)
    out <- hits_collect(
      compute_hits(edges, weight_col = "w", weight_validation = "warning")
    )
    expect_length(out$warnings, 2)
    expect_match(
      out$warnings[[1]],
      "Invalid edge weights in `w`: 1 negative weight",
      fixed = TRUE
    )
    expect_match(out$warnings[[2]], "Negative weight in graph", fixed = TRUE)
    suppressWarnings(
      expect_hits_matches_graph(out$value, g, weights = edges$w)
    )
  })

  it("drops the validation warning under 'none' for negative weights", {
    edges <- hits_fixture_weighted(c(5, -1, 1))
    g <- igraph::graph_from_data_frame(edges[, 1:2], directed = TRUE)
    out <- hits_collect(
      compute_hits(edges, weight_col = "w", weight_validation = "none")
    )
    expect_length(out$warnings, 1)
    expect_match(out$warnings[[1]], "Negative weight in graph", fixed = TRUE)
    suppressWarnings(
      expect_hits_matches_graph(out$value, g, weights = edges$w)
    )
  })

  it("leaves authority NA for NA weights under 'warning' and 'none'", {
    # Hub is not pinned: with NA weights ARPACK's random start changes it.
    edges <- hits_fixture_weighted(c(5, NA, 1))
    out_w <- hits_collect(
      compute_hits(edges, weight_col = "w", weight_validation = "warning")
    )
    expect_length(out_w$warnings, 1)
    expect_match(out_w$warnings[[1]], "1 non-finite weight", fixed = TRUE)
    expect_identical(nrow(out_w$value), 3L)
    expect_true(all(is.na(out_w$value$authority)))
    out_n <- hits_collect(
      compute_hits(edges, weight_col = "w", weight_validation = "none")
    )
    expect_length(out_n$warnings, 0)
    expect_identical(nrow(out_n$value), 3L)
    expect_true(all(is.na(out_n$value$authority)))
  })

  it("follows igraph for infinite weights in both modes", {
    edges <- hits_fixture_weighted(c(5, Inf, 1))
    expect_error(
      compute_hits(edges, weight_col = "w"),
      "0 NA, 0 NaN, 1 Inf",
      fixed = TRUE
    )
    # Whether igraph::hits_scores() fails on an Inf weight depends on the
    # platform's eigensolver, so the expectation follows igraph itself.
    g <- igraph::graph_from_data_frame(edges[, 1:2], directed = TRUE)
    igraph_fails <- inherits(
      tryCatch(igraph::hits_scores(g, weights = edges$w), error = identity),
      "error"
    )
    out_w <- hits_collect(
      compute_hits(edges, weight_col = "w", weight_validation = "warning")
    )
    out_n <- hits_collect(
      compute_hits(edges, weight_col = "w", weight_validation = "none")
    )
    expect_match(out_w$warnings[[1]], "1 Inf", fixed = TRUE)
    if (igraph_fails) {
      expect_length(out_w$warnings, 2)
      expect_match(
        out_w$warnings[[2]],
        "igraph::hits_scores computation failed",
        fixed = TRUE
      )
      expect_length(out_n$warnings, 1)
      expect_match(
        out_n$warnings[[1]],
        "igraph::hits_scores computation failed",
        fixed = TRUE
      )
      for (res in list(out_w$value, out_n$value)) {
        expect_identical(nrow(res), 0L)
        expect_named(res, c("node_name", "hub", "authority"))
      }
    } else {
      expect_length(out_w$warnings, 1)
      expect_length(out_n$warnings, 0)
      expect_hits_matches_graph(out_w$value, g, weights = edges$w)
      expect_hits_matches_graph(out_n$value, g, weights = edges$w)
    }
  })

  it("scores an all-zero source as igraph does under 'warning' and 'none'", {
    edges <- hits_fixture_weighted(c(0, 0, 1))
    g <- igraph::graph_from_data_frame(edges[, 1:2], directed = TRUE)
    out_w <- hits_collect(
      compute_hits(edges, weight_col = "w", weight_validation = "warning")
    )
    expect_length(out_w$warnings, 1)
    expect_match(out_w$warnings[[1]], "all-zero outgoing weights", fixed = TRUE)
    expect_hits_matches_graph(out_w$value, g, weights = edges$w)
    out_n <- hits_collect(
      compute_hits(edges, weight_col = "w", weight_validation = "none")
    )
    expect_length(out_n$warnings, 0)
    expect_hits_matches_graph(out_n$value, g, weights = edges$w)
  })
})
