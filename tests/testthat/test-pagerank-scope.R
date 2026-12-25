# Tests for scope-aware folding (out_of_scope, PAGE-ttlaxjkw).
# An "out-of-scope fold" is a composed fold-map entry whose TARGET is not a
# crawled node; folding it relabels a crawled page onto a phantom vertex.

describe("the rule out_of_scope", {
  # Crawled node set = {x, y, a, z}. The canonical a -> c points at the
  # uncrawled c, so a -> c is an out-of-scope fold.
  edges <- data.frame(
    from = c("http://x/", "http://y/", "http://a/"),
    to   = c("http://a/", "http://a/", "http://z/")
  )
  can <- data.frame(from = "http://a/", to = "http://c/")

  it("defaults to relabel: preserves today's cross-scope folding", {
    pr_default <- pagerank(edges,
      canonicals_df = can, drop_isolates_flag = FALSE
    )
    pr_relabel <- pagerank(edges,
      canonicals_df = can, fold_rules = fold_rules(out_of_scope = "relabel"),
      drop_isolates_flag = FALSE
    )
    # Default equals explicit "relabel".
    expect_equal(pr_default, pr_relabel)
    nodes <- pr_default[[1]]
    # a was relabeled onto the uncrawled target c.
    expect_true("http://c/" %in% nodes)
    expect_false("http://a/" %in% nodes)
  })

  it("keep: crawled source retains its as-crawled identity", {
    pr_keep <- pagerank(edges,
      canonicals_df = can, fold_rules = fold_rules(out_of_scope = "keep"),
      drop_isolates_flag = FALSE
    )
    nodes <- pr_keep[[1]]
    # The out-of-scope target does NOT appear as a vertex.
    expect_false("http://c/" %in% nodes)
    # The crawled source node survives under its own identity.
    expect_true("http://a/" %in% nodes)
  })

  it("keep folds the TIPR prior through the same filtered map", {
    # Prior on the crawled source a; under keep, a stays a, so the prior lands
    # on a (not on the dropped phantom c).
    prior <- data.frame(url = "http://a/", weight = 100)
    pr_keep <- pagerank(edges,
      canonicals_df = can, fold_rules = fold_rules(out_of_scope = "keep"),
      prior_df = prior,
      prior_rules = prior_rules(uniform_share = 0, verbose = FALSE),
      drop_isolates_flag = FALSE
    )
    pw <- pr_keep$prior_weight[pr_keep[[1]] == "http://a/"]
    expect_length(pw, 1)
    expect_gt(pw, 0)
    expect_false("http://c/" %in% pr_keep[[1]])
  })

  it("keep still applies in-scope folds", {
    # a -> z is in scope (z is crawled); keep must still fold it, only skipping
    # the out-of-scope a -> c. Use two canonicals: one in-scope, one out.
    edges2 <- data.frame(
      from = c("http://p/", "http://q/"),
      to   = c("http://z/", "http://a/")
    )
    can2 <- data.frame(
      from = c("http://p/", "http://q/"),
      to   = c("http://z/", "http://out/")
    )
    pr_keep <- pagerank(edges2,
      canonicals_df = can2, fold_rules = fold_rules(out_of_scope = "keep"),
      drop_isolates_flag = FALSE
    )
    nodes <- pr_keep[[1]]
    # In-scope fold applied: p folded onto crawled z.
    expect_false("http://p/" %in% nodes)
    expect_true("http://z/" %in% nodes)
    # Out-of-scope fold skipped: q kept, phantom out absent.
    expect_true("http://q/" %in% nodes)
    expect_false("http://out/" %in% nodes)
  })

  it("leak: routes the out-of-scope source's inbound equity out of the graph", {
    pr_leak <- pagerank(edges,
      canonicals_df = can, fold_rules = fold_rules(out_of_scope = "leak"),
      drop_isolates_flag = FALSE
    )
    nodes <- pr_leak[[1]]
    # The out-of-scope target is NOT invented as a vertex.
    expect_false("http://c/" %in% nodes)
    # The leaking source itself does not rank (routed onto the leak sink).
    expect_false("http://a/" %in% nodes)
    # The synthetic leak sink is internal and never reported.
    expect_false("__pr_leak_sink__" %in% nodes)
    # z survives but is NOT credited the leaked inbound equity (a -> z dropped),
    # so its only mass is teleport -- strictly less than under relabel/keep,
    # where a passes equity to z.
    pr_keep <- pagerank(edges,
      canonicals_df = can, fold_rules = fold_rules(out_of_scope = "keep"),
      drop_isolates_flag = FALSE
    )
    z_leak <- pr_leak[[2]][pr_leak[[1]] == "http://z/"]
    z_keep <- pr_keep[[2]][pr_keep[[1]] == "http://z/"]
    expect_lt(z_leak, z_keep)
  })

  it("leak: records the leaked mass and reconciles the mass accounting", {
    audit <- attr(
      pagerank(edges,
        canonicals_df = can, fold_rules = fold_rules(out_of_scope = "leak"),
        drop_isolates_flag = FALSE
      ),
      "transition_audit"
    )
    # The inbound equity left the measured graph as leaked mass.
    expect_gt(audit$mass$leaked, 0)
    # reported + sink + leaked + hidden == total, and total reconciles to 1.
    expect_equal(
      audit$mass$reported + audit$mass$sink +
        audit$mass$leaked + audit$mass$hidden,
      audit$mass$total,
      tolerance = 1e-8
    )
    expect_equal(audit$mass$total, 1, tolerance = 1e-8)
  })

  it("leak: leaked mass is zero when no fold is out of scope", {
    # Canonical y -> a is in scope (a crawled), so nothing leaks.
    can_in <- data.frame(from = "http://y/", to = "http://a/")
    audit <- attr(
      pagerank(edges,
        canonicals_df = can_in, fold_rules = fold_rules(out_of_scope = "leak"),
        drop_isolates_flag = FALSE
      ),
      "transition_audit"
    )
    expect_equal(audit$mass$leaked, 0)
    expect_equal(audit$mass$total, 1, tolerance = 1e-8)
  })
})

describe("transition_audit fold section", {
  edges <- data.frame(
    from = c("http://x/", "http://y/", "http://a/"),
    to   = c("http://a/", "http://a/", "http://z/")
  )
  can <- data.frame(from = "http://a/", to = "http://c/")

  it("reports the out-of-scope count and list under relabel", {
    audit <- attr(
      pagerank(edges,
        canonicals_df = can, fold_rules = fold_rules(out_of_scope = "relabel"),
        drop_isolates_flag = FALSE
      ),
      "transition_audit"
    )
    expect_equal(audit$fold$policy, "relabel")
    expect_equal(audit$fold$n_out_of_scope, 1L)
    expect_true(audit$fold$applied)
    expect_s3_class(audit$fold$out_of_scope, "data.frame")
    expect_equal(audit$fold$out_of_scope$source, "http://a/")
    expect_equal(audit$fold$out_of_scope$target, "http://c/")
    expect_equal(audit$fold$out_of_scope$signal, "canonical")
  })

  it("reports the same diagnostics but skipped=TRUE under keep", {
    audit <- attr(
      pagerank(edges,
        canonicals_df = can, fold_rules = fold_rules(out_of_scope = "keep"),
        drop_isolates_flag = FALSE
      ),
      "transition_audit"
    )
    expect_equal(audit$fold$policy, "keep")
    expect_equal(audit$fold$n_out_of_scope, 1L)
    expect_false(audit$fold$applied)
    expect_equal(audit$fold$out_of_scope$target, "http://c/")
  })

  it("reports policy == 'leak' and applied == TRUE under leak", {
    audit <- attr(
      pagerank(edges,
        canonicals_df = can, fold_rules = fold_rules(out_of_scope = "leak"),
        drop_isolates_flag = FALSE
      ),
      "transition_audit"
    )
    expect_equal(audit$fold$policy, "leak")
    expect_equal(audit$fold$n_out_of_scope, 1L)
    # Under leak the out-of-scope folds are acted upon (routed to the sink).
    expect_true(audit$fold$applied)
    expect_equal(audit$fold$out_of_scope$source, "http://a/")
    expect_equal(audit$fold$out_of_scope$target, "http://c/")
  })

  it("reports zero out-of-scope folds when all targets are crawled", {
    # Canonical y -> a: a is crawled, so the fold is in scope.
    can_in <- data.frame(from = "http://y/", to = "http://a/")
    audit <- attr(
      pagerank(edges, canonicals_df = can_in, drop_isolates_flag = FALSE),
      "transition_audit"
    )
    expect_equal(audit$fold$n_out_of_scope, 0L)
    expect_null(audit$fold$out_of_scope)
  })
})

describe("folded-away domain filter warning (PAGE-owdnylqo)", {
  # Repro: a crawl on reviews-microsite.example.net whose canonicals fold
  # every node onto the never-crawled reviews-microsite.example.com. Filtering
  # on the crawled domain (which runs AFTER folding) then matches nothing.
  crawled <- "reviews-microsite.example.net"
  folded <- "reviews-microsite.example.com"
  edges <- data.frame(
    from = c(
      "https://reviews-microsite.example.net/",
      "https://reviews-microsite.example.net/a",
      "https://reviews-microsite.example.net/b"
    ),
    to = c(
      "https://reviews-microsite.example.net/a",
      "https://reviews-microsite.example.net/b",
      "https://reviews-microsite.example.net/"
    )
  )
  # Every crawled node declares a canonical onto reviews-microsite.example.com.
  can <- data.frame(
    from = c(
      "https://reviews-microsite.example.net/",
      "https://reviews-microsite.example.net/a",
      "https://reviews-microsite.example.net/b"
    ),
    to = c(
      "https://reviews-microsite.example.com/",
      "https://reviews-microsite.example.com/a",
      "https://reviews-microsite.example.com/b"
    )
  )

  it("warns, naming the crawled value and pointing at the fold", {
    expect_warning(
      pagerank(
        edges,
        canonicals_df = can,
        keep_hosts = crawled,
        drop_isolates_flag = FALSE
      ),
      regexp = crawled
    )
    # The warning also blames the fold, not the filter.
    expect_warning(
      pagerank(
        edges,
        canonicals_df = can,
        keep_hosts = crawled,
        drop_isolates_flag = FALSE
      ),
      regexp = "fold"
    )
  })

  it("does not warn for a normal same-domain crawl (post-fold match)", {
    # Canonicals fold within the crawled domain, so the filter still matches.
    can_in <- data.frame(
      from = "https://reviews-microsite.example.net/a",
      to = "https://reviews-microsite.example.net/"
    )
    expect_no_warning(
      pagerank(
        edges,
        canonicals_df = can_in,
        keep_hosts = crawled,
        drop_isolates_flag = FALSE
      )
    )
  })

  it("does not warn for a genuinely absent domain (no pre-fold match)", {
    # example.org appears nowhere pre- or post-fold: this is an ordinary empty
    # filter result, not a folded-away crawled domain.
    expect_no_warning(
      pagerank(
        edges,
        canonicals_df = can,
        keep_domains = "example.org",
        drop_isolates_flag = FALSE
      )
    )
  })
})

describe("the values the folded-away warning names", {
  # Every page of moved.net and old.site.com folds onto new.com. stay.com
  # keeps a page; gone.org was never crawled.
  crawled <- data.frame(
    from = c("http://moved.net/", "http://www.moved.net/a", "http://stay.com/"),
    to = c("http://www.moved.net/a", "http://stay.com/", "http://old.site.com/")
  )
  moves <- data.frame(
    from = c(
      "http://moved.net/", "http://www.moved.net/a", "http://old.site.com/"
    ),
    to = c("http://new.com/", "http://new.com/a", "http://new.com/b")
  )
  named_values <- function(redirects = NULL, canonicals = NULL, ...) {
    warned <- capture_warnings(suppressMessages(pagerank(
      crawled, redirects_df = redirects, canonicals_df = canonicals, ...
    )))
    about <- grepl("Domain/host filter value(s) ", warned, fixed = TRUE)
    sub(" matched the crawled input but no node.*", "", sub(
      "Domain/host filter value(s) ", "", warned[about], fixed = TRUE
    ))
  }

  it("are the same for redirects, canonicals and both", {
    signals <- list(
      list(moves, NULL), list(NULL, moves), list(moves[1:2, ], moves[3, ])
    )
    for (signal in signals) {
      expect_identical(
        named_values(
          signal[[1]], signal[[2]],
          keep_hosts = c("old.site.com", "stay.com", "gone.org"),
          exclude_hosts = "www.moved.net", exclude_domains = "moved.net"
        ),
        "`moved.net`, `old.site.com`, `www.moved.net`"
      )
    }
  })

  it("are shown once and as typed", {
    expect_identical(
      named_values(
        moves,
        exclude_domains = "Moved.NET",
        keep_hosts = c("OLD.site.com", "stay.com", "old.site.com")
      ),
      "`Moved.NET`, `OLD.site.com`, `old.site.com`"
    )
  })

  it("leave out values that still match, or never did", {
    expect_identical(
      named_values(moves, keep_domains = c("stay.com", "gone.org", "new.com")),
      character(0)
    )
    expect_identical(
      named_values(NULL, keep_domains = c("moved.net", "gone.org")),
      character(0)
    )
  })

  it("take one reading of the pages, however many values there are", {
    readings <- function(...) {
      calls <- new.env()
      calls$n <- 0L
      build <- .build_url_maps
      local_mocked_bindings(.build_url_maps = function(...) {
        calls$n <- calls$n + 1L
        build(...)
      })
      suppressWarnings(suppressMessages(pagerank(crawled, ...)))
      calls$n
    }
    hosts <- c("moved.net", "stay.com", sprintf("h%d.com", 1:20))
    expect_identical(readings(keep_hosts = hosts), 1L)
    expect_identical(readings(keep_hosts = hosts, redirects_df = moves), 1L)
  })
})

describe("fold-target collision detection (PAGE-rjrduvmy)", {
  # A collision: a canonical folds a crawled page (pages.dev/X) onto .com/X --
  # a URL that is UNCRAWLED (absent from indexability_df) yet ALSO the target of
  # a genuine, independent link. The two silently merge into one vertex,
  # inflating .com/X's PageRank invisibly.
  it("flags a fold that merges onto an independently-linked uncrawled URL", {
    edges <- data.frame(
      from = c("http://pages.dev/X/", "http://blog.com/"),
      to   = c("http://pages.dev/out/", "http://target.com/X/")
    )
    can <- data.frame(
      from = "http://pages.dev/X/",
      to   = "http://target.com/X/"
    )
    # The crawl knows pages.dev/X (+ its outlink and the blog) but NOT
    # target.com/X, so target.com/X is an uncrawled fold target.
    idx <- data.frame(
      url = c(
        "http://pages.dev/X/", "http://pages.dev/out/", "http://blog.com/"
      ),
      indexability_status = ""
    )
    expect_warning(
      pr <- pagerank(edges,
        canonicals_df = can, indexability_df = idx, drop_isolates_flag = FALSE
      ),
      "target.com/X"
    )
    audit <- attr(pr, "transition_audit")
    expect_s3_class(audit$fold$collisions, "data.frame")
    expect_true("http://target.com/X/" %in% audit$fold$collisions$target)
    row <- audit$fold$collisions[
      audit$fold$collisions$target == "http://target.com/X/",
    ]
    expect_equal(row$n_independent_refs, 1L)
    expect_true(grepl("pages.dev/X", row$source))
  })

  it("does not flag a fold onto a genuinely crawled leaf page", {
    # B is a genuinely crawled LEAF page: it has no outlinks (appears only as a
    # `to`) but IS in the crawl table (indexability_df), so folding A -> B is a
    # correct merge, not a collision. This is the SF-fixture case.
    edges <- data.frame(
      from = c("http://a/", "http://c/"),
      to   = c("http://b/", "http://b/")
    )
    red <- data.frame(
      from = "http://a/", to = "http://b/"
    )
    idx <- data.frame(
      url = c("http://a/", "http://b/", "http://c/"),
      indexability_status = ""
    )
    expect_no_warning(
      pr <- pagerank(edges,
        redirects_df = red, indexability_df = idx, drop_isolates_flag = FALSE
      )
    )
    audit <- attr(pr, "transition_audit")
    expect_null(audit$fold$collisions)
  })

  it("skips detection (NULL, no warning) when no indexability_df is supplied", {
    # b2 fallback: without crawl-URL knowledge, an uncrawled fold target is
    # indistinguishable from a crawled leaf page, so detection is a no-op.
    edges <- data.frame(
      from = c("http://pages.dev/X/", "http://blog.com/"),
      to   = c("http://pages.dev/out/", "http://target.com/X/")
    )
    can <- data.frame(
      from = "http://pages.dev/X/",
      to   = "http://target.com/X/"
    )
    expect_no_warning(
      pr <- pagerank(edges, canonicals_df = can, drop_isolates_flag = FALSE)
    )
    audit <- attr(pr, "transition_audit")
    expect_null(audit$fold$collisions)
  })

  it("leaves collisions NULL on a fold-free run", {
    edges <- data.frame(
      from = "http://a/", to = "http://b/"
    )
    idx <- data.frame(
      url = c("http://a/", "http://b/"), indexability_status = ""
    )
    audit <- attr(
      pagerank(edges, indexability_df = idx, drop_isolates_flag = FALSE),
      "transition_audit"
    )
    expect_null(audit$fold$collisions)
  })
})

describe("fold collisions with many targets", {
  it("lists targets in fold order with their links and sources", {
    # t2 has two crawled sources and one that was not crawled. Links from a
    # source do not count for its own target, but do for another one.
    fold_map <- c(
      s1 = "t2", ghost = "t1", s2 = "t1", s3 = "t2", ghost2 = "t2",
      s4 = "t3", s5 = "crawled", s6 = "links_out", ghost3 = "t4"
    )
    from <- c("p", "p", "s1", "s1", "q", "s4", "links_out", "p", "p", NA)
    to <- c("t1", "t2", "t2", "t1", "t2", "t3", "p", "t4", "crawled", "t2")
    expect_identical(
      .collect_fold_collisions(
        fold_map, from, to,
        prefold_nodes = c("p", "q", paste0("s", 1:6), "t1", "t2", "t3"),
        crawl_urls = c("p", "crawled")
      ),
      list(
        targets = c("t2", "t1"), nrefs = c(3L, 2L), sources = c("s1, s3", "s2")
      )
    )
  })

  it("finds nothing when no target is linked from elsewhere", {
    none <- list(
      targets = character(0), nrefs = integer(0), sources = character(0)
    )
    expect_identical(
      .collect_fold_collisions(c(s = "t"), "s", "t", c("s", "t"), "s"), none
    )
    expect_identical(
      .collect_fold_collisions(c(x = "t"), "s", "t", c("s", "t"), "s"), none
    )
  })
})
