# Crawler-neutral throughout: position is a plain numeric per-source index, so
# these tests prove the axis works on any edge list rather than asserting it.

apply_pos <- function(edges,
                      position_col = "pos",
                      transform = "zipf",
                      exponent = 1,
                      floor = 0.01,
                      weight_col = NULL) {
  pagerankr:::.pr_apply_position(
    edge_list_df = edges,
    position_col = position_col,
    source_page = edges[["from"]],
    position_transform = transform,
    position_exponent = exponent,
    position_floor = floor,
    weight_col = weight_col
  )
}

# Two source pages, each carrying its own reading-order index.
two_page_edges <- function() {
  data.frame(
    from = c("A", "A", "A", "E", "E"),
    to = c("B", "C", "D", "F", "G"),
    pos = c(1, 2, 3, 1, 2)
  )
}

weight_of <- function(res) res$edge_list_df[[res$weight_col]]

describe("the reading-order decay", {
  it("applies a zipf decay within each source page", {
    res <- apply_pos(two_page_edges())
    # 1 / rank^1, ranked per source: A -> 1, 1/2, 1/3; E -> 1, 1/2.
    expect_equal(weight_of(res), c(1, 1 / 2, 1 / 3, 1, 1 / 2))
  })

  it("ranks per source, so every page's first link keeps full weight", {
    res <- apply_pos(two_page_edges())
    w <- weight_of(res)
    expect_equal(w[[1L]], 1) # A's first
    expect_equal(w[[4L]], 1) # E's first
  })

  it("honors the rank_linear shape", {
    res <- apply_pos(two_page_edges(), transform = "rank_linear")
    # (n - rank + 1) / n: A (n=3) -> 1, 2/3, 1/3; E (n=2) -> 1, 1/2.
    expect_equal(weight_of(res), c(1, 2 / 3, 1 / 3, 1, 1 / 2))
  })

  it("makes the drop-off steeper as the exponent rises", {
    res <- apply_pos(two_page_edges(), exponent = 2)
    # 1 / rank^2: A -> 1, 1/4, 1/9.
    expect_equal(weight_of(res)[1:3], c(1, 1 / 4, 1 / 9))
  })

  it("clamps decayed weights up to the floor", {
    edges <- data.frame(
      from = "A",
      to = sprintf("t%03d", seq_len(100)),
      pos = seq_len(100)
    )
    res <- apply_pos(edges, floor = 0.05)
    w <- weight_of(res)
    # zipf reaches 1/100 by the last link; the floor holds it at 0.05.
    expect_equal(min(w), 0.05)
    expect_true(all(w >= 0.05))
  })

  it("leaves unindexed (NA) edges at weight 1", {
    edges <- data.frame(
      from = c("A", "A", "A"),
      to = c("B", "C", "D"),
      pos = c(1, NA, 2)
    )
    res <- apply_pos(edges)
    w <- weight_of(res)
    expect_equal(w[[2L]], 1) # the chrome / unindexed link is untouched
    expect_equal(w[[1L]], 1) # rank 1 among the two indexed links
    expect_equal(w[[3L]], 1 / 2) # rank 2 among the two indexed links
  })

  it("records the factors it used in provenance", {
    res <- apply_pos(two_page_edges(), exponent = 1.5, floor = 0.02)
    prov <- res$provenance
    expect_equal(prov$position_transform, "zipf")
    expect_equal(prov$position_exponent, 1.5)
    expect_equal(prov$position_floor, 0.02)
    expect_equal(prov$n_edges_scored, 5L)
    expect_equal(prov$n_sources_scored, 2L)
    expect_equal(prov$min_position_weight, 1 / 3^1.5)
  })

  it("is a no-op when no position column is supplied", {
    edges <- two_page_edges()
    res <- pagerankr:::.pr_apply_position(
      edge_list_df = edges,
      position_col = NULL,
      source_page = edges[["from"]],
      position_transform = "zipf",
      position_exponent = 1,
      position_floor = 0.01,
      weight_col = NULL
    )
    expect_null(res$weight_col)
    expect_null(res$provenance)
    expect_identical(res$edge_list_df, edges)
  })
})

describe("composition with the graded boilerplate axis", {
  it("multiplies into an existing synthetic weight column", {
    edges <- two_page_edges()
    wc <- pagerankr:::.pr_edge_weight_col()
    # Pretend placement/boilerplate already graded these edges.
    edges[[wc]] <- c(0.1, 1, 1, 0.5, 1)
    res <- apply_pos(edges, weight_col = wc)
    # graded * zipf: 0.1*1, 1*1/2, 1*1/3, 0.5*1, 1*1/2.
    expect_equal(weight_of(res), c(0.1, 1 / 2, 1 / 3, 0.5, 1 / 2))
  })

  it("lets a top boilerplate CTA outrank a trailing organic link", {
    # notes/edge-weighting-model.md section 2: 0.5 * 1.0 beats 1.0 * 0.2, and it
    # falls out of the arithmetic rather than a special case.
    wc <- pagerankr:::.pr_edge_weight_col()
    edges <- data.frame(
      from = c("P", "P", "P", "P", "P", "Q"),
      to = c("t1", "t2", "t3", "t4", "organic", "cta"),
      pos = c(1, 2, 3, 4, 5, 1)
    )
    # P's links are organic (graded 1.0); Q's lone link is a boilerplate CTA
    # (graded 0.5) sitting at the top of its page.
    edges[[wc]] <- c(1, 1, 1, 1, 1, 0.5)
    res <- apply_pos(edges, weight_col = wc)
    w <- weight_of(res)
    trailing_organic <- w[[5L]] # 1.0 * (1/5)
    top_cta <- w[[6L]] # 0.5 * 1.0
    expect_equal(trailing_organic, 0.2)
    expect_equal(top_cta, 0.5)
    expect_gt(top_cta, trailing_organic)
  })
})

describe("validation", {
  it("errors when position_col is not in the edge list", {
    expect_error(
      apply_pos(two_page_edges(), position_col = "nope"),
      "position_col"
    )
  })

  it("rejects an unknown transform", {
    expect_error(
      apply_pos(two_page_edges(), transform = "exponential"),
      "position_transform"
    )
  })

  it("rejects a non-positive exponent", {
    expect_error(
      apply_pos(two_page_edges(), exponent = 0),
      "position_exponent"
    )
  })

  it("rejects a floor outside (0, 1]", {
    expect_error(apply_pos(two_page_edges(), floor = 0), "position_floor")
    expect_error(apply_pos(two_page_edges(), floor = 1.5), "position_floor")
  })

  it("rejects a non-numeric position column", {
    edges <- two_page_edges()
    edges$pos <- as.character(edges$pos)
    expect_error(apply_pos(edges), "must be a numeric column")
  })

  it("composes on the synthetic weight column without error", {
    edges <- two_page_edges()
    wc <- pagerankr:::.pr_edge_weight_col()
    edges[[wc]] <- 1
    expect_silent(apply_pos(edges, weight_col = wc))
  })
})

describe("pagerank() end to end", {
  it("switches the axis on and records it in the audit", {
    edges <- data.frame(
      from = c("A", "A", "B", "C"),
      to = c("B", "C", "A", "A"),
      pos = c(1, 2, NA, NA)
    )
    pr <- pagerank(
      edges,
      link_weights = link_weights(position_col = "pos"),
      clean_urls = FALSE
    )
    audit <- attr(pr, "transition_audit")
    expect_false(is.null(audit$config$position))
    expect_equal(audit$config$position$position_transform, "zipf")
    expect_equal(audit$config$position$n_edges_scored, 2L)
    # A splits its vote 1 : 0.5 toward B, so B outscores C.
    score <- stats::setNames(pr[[2L]], pr[[1L]])
    expect_gt(score[["B"]], score[["C"]])
  })

  it("is off by default and leaves the audit position slot NULL", {
    edges <- data.frame(from = c("A", "A"), to = c("B", "C"))
    pr <- pagerank(edges, clean_urls = FALSE)
    audit <- attr(pr, "transition_audit")
    expect_null(audit$config$position)
  })

  it("rejects position_col combined with a caller weight_col up front", {
    edges <- data.frame(
      from = c("A", "A"), to = c("B", "C"),
      pos = c(1, 2), w = c(1, 1)
    )
    expect_error(
      pagerank(
        edges,
        link_weights = link_weights(position_col = "pos"),
        weight_col = "w",
        clean_urls = FALSE
      ),
      "cannot be combined with `position_col`"
    )
  })
})

describe("a source page crawled under two spellings", {
  # A page with four links, and pages that link back to it.
  hub <- "https://example.com/x"
  targets <- paste0("https://example.com/t", 1:4)
  one <- data.frame(
    from = c(rep(hub, 4L), targets), to = c(targets, rep(hub, 4L)),
    pos = c(1:4, rep(NA, 4L))
  )
  two <- rbind(
    one,
    data.frame(
      from = rep(paste0(hub, "?utm_source=a"), 4L), to = targets, pos = 1:4
    )
  )

  for (transform in c("zipf", "rank_linear")) {
    for (policy in c("collapse", "count_instances")) {
      it(paste("scores as under one spelling:", transform, policy), {
        score <- function(edges) {
          pagerank(
            edges, link_weights = link_weights(
              position_col = "pos",
              position_transform = transform
            ), duplicate_edge_policy = policy
          )
        }
        expected <- score(one)
        for (rows in list(seq_len(nrow(two)), rev(seq_len(nrow(two))))) {
          result <- score(two[rows, ])
          expect_identical(result$node_name, expected$node_name)
          expect_equal(result$pagerank, expected$pagerank)
        }
      })
    }
  }

  it("gives the scores the ticket expects", {
    scores <- pagerank(two, link_weights = link_weights(position_col = "pos"))
    expect_equal(
      scores$pagerank[match(targets, scores$node_name)],
      c(0.2240757, 0.1270378, 0.0946919, 0.0785189), tolerance = 1e-6
    )
  })

  it("counts the two lists as two sources in the audit", {
    position <- function(edges) {
      result <- pagerank(
        edges, link_weights = link_weights(position_col = "pos")
      )
      attr(result, "transition_audit")$config$position
    }
    expect_equal(position(one)$n_sources_scored, 1L)
    expect_equal(position(two)$n_sources_scored, 2L)
    expect_equal(position(two)$min_position_weight, 0.25)
  })

  it("keeps the lists apart when placement drops rows first", {
    menu <- data.frame(from = hub, to = targets[4], pos = NA, region = "nav")
    result <- pagerank(
      rbind(menu, cbind(two, region = "content")),
      link_weights = link_weights(
        placement_col = "region",
        accepted_placements = "content",
        position_col = "pos"
      )
    )
    expect_equal(result$pagerank, pagerank(
      one, link_weights = link_weights(position_col = "pos")
    )$pagerank)
  })
})

describe("link position with simulate_changes()", {
  it("ranks an added link among its page's links, however it is spelled", {
    page <- "https://example.com/x"
    edges <- data.frame(
      from = c(rep(page, 4), "https://example.com/p1"),
      to = c(paste0("https://example.com/p", 1:4), page),
      pos = c(1:4, 1L)
    )
    after_adding <- function(source, crawl = edges) {
      result <- simulate_changes(
        crawl,
        add_links_df = data.frame(
          from = source, to = "https://example.com/new", pos = 5L
        ),
        link_weights = link_weights(position_col = "pos"),
        on_unknown_target = "allow"
      )
      result[order(result$node_name), c("node_name", "pagerank_proposed")]
    }
    expected <- after_adding(page)
    for (source in c("https://EXAMPLE.com/x", paste0(page, "#top"))) {
      expect_equal(after_adding(source), expected, ignore_attr = TRUE)
    }
    # Without the page name, the longest list takes the link, in any order.
    split <- edges
    split$from[1:4] <- paste0(page, "?utm_source=", c("a", "b", "b", "b"))
    moved <- after_adding(page, split)
    expect_equal(after_adding(page, split[5:1, ]), moved, ignore_attr = TRUE)
    expect_equal(
      after_adding(paste0(page, "?utm_source=b"), split), moved,
      ignore_attr = TRUE
    )
    # Of several crawled spellings, the page name's list takes the link.
    tracked <- edges[1:4, ]
    tracked$from <- paste0(page, "?utm_source=a")
    both <- rbind(tracked[1:2, ], edges)
    expect_equal(
      after_adding("https://EXAMPLE.com/x", both), after_adding(page, both),
      ignore_attr = TRUE
    )
  })
})
