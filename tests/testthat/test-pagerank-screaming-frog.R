sf_pr_internal_fixture <- function() {
  data.frame(
    Address = c(
      "https://example.com/",
      "https://example.com/a",
      "https://example.com/b",
      "https://example.com/c",
      "https://example.com/noindex",
      "https://example.com/old",
      "https://example.com/canon"
    ),
    `Status Code` = c("200", "200", "200", "200", "200", "301", "200"),
    Indexability = c(
      "Indexable", "Indexable", "Indexable", "Indexable", "Non-Indexable",
      "Non-Indexable", "Indexable"
    ),
    `Indexability Status` = c("", "", "", "", "noindex", "Redirected", ""),
    `Redirect URL` = c(
      "", "", "", "", "", "https://example.com/b", ""
    ),
    `Canonical Link Element` = c(
      "", "", "", "", "", "", "https://example.com/c"
    ),
    check.names = FALSE
  )
}

sf_pr_links_fixture <- function() {
  data.frame(
    Type = c(
      "Hyperlink", "Hyperlink", "Image", "HTML Canonical",
      "Hyperlink", "Hyperlink", "Hyperlink"
    ),
    Source = c(
      "https://example.com/",
      "https://example.com/",
      "https://example.com/",
      "https://example.com/canon",
      "https://example.com/noindex",
      "https://example.com/old",
      "https://example.com/a"
    ),
    Destination = c(
      "https://example.com/a",
      "https://example.com/canon",
      "https://example.com/logo.png",
      "https://example.com/c",
      "https://example.com/b",
      "https://example.com/c",
      "https://example.com/b"
    ),
    Follow = c("TRUE", "FALSE", "TRUE", "TRUE", "TRUE", "TRUE", "TRUE"),
    Rel = c("", "nofollow", "", "canonical", "", "", ""),
    `Link Position` = c(
      "Navigation", "Footer", "Head", "Head", "Content", "Content",
      "Navigation"
    ),
    `Link Origin` = c(
      "HTML", "Rendered HTML", "HTML", "HTML", "HTML & Rendered HTML",
      "Rendered HTML", "HTML"
    ),
    check.names = FALSE
  )
}

sf_pr_bundle_fixture <- function() {
  screaming_frog_bundle(
    sf_pr_internal_fixture(),
    sf_pr_links_fixture(),
    "all_outlinks"
  )
}

sf_pr_crossdomain_internal_fixture <- function() {
  data.frame(
    Address = c(
      "https://example.com/",
      "https://example.com/a",
      "https://example.com/b"
    ),
    `Status Code` = c("200", "200", "200"),
    Indexability = c("Indexable", "Indexable", "Indexable"),
    `Indexability Status` = c("", "", ""),
    `Redirect URL` = c("", "", ""),
    `Canonical Link Element` = c("", "https://mirror.example.net/a", ""),
    check.names = FALSE
  )
}

sf_pr_crossdomain_links_fixture <- function() {
  data.frame(
    Type = c("Hyperlink", "Hyperlink", "Hyperlink"),
    Source = c(
      "https://example.com/",
      "https://example.com/",
      "https://example.com/a"
    ),
    Destination = c(
      "https://example.com/a",
      "https://example.com/b",
      "https://example.com/b"
    ),
    Follow = c("TRUE", "TRUE", "TRUE"),
    Rel = c("", "", ""),
    `Link Position` = c("Navigation", "Navigation", "Content"),
    `Link Origin` = c("HTML", "HTML", "HTML"),
    check.names = FALSE
  )
}

sf_pr_crossdomain_bundle_fixture <- function() {
  screaming_frog_bundle(
    sf_pr_crossdomain_internal_fixture(),
    sf_pr_crossdomain_links_fixture(),
    "all_outlinks"
  )
}

describe("pagerank_screaming_frog()", {
  it("matches manual pagerank() over normalized bundle component tables", {
    bundle <- sf_pr_bundle_fixture()

    wrapped <- pagerank_screaming_frog(
      bundle,
      clean_urls = FALSE,
      self_loops = "drop",
      nofollow_action = "drop",
      prior_rules = prior_rules(verbose = FALSE)
    )
    manual <- pagerank(
      bundle$edges,
      redirects_df = bundle$redirects,
      canonicals_df = bundle$canonicals,
      indexability_df = bundle$indexability,
      nofollow_col = "nofollow",
      clean_urls = FALSE,
      self_loops = "drop",
      nofollow_action = "drop",
      prior_rules = prior_rules(verbose = FALSE)
    )

    transition <- attr(wrapped, "transition_audit")
    import <- attr(wrapped, "screaming_frog_import")
    attr(wrapped, "transition_audit") <- NULL
    attr(wrapped, "screaming_frog_import") <- NULL
    attr(manual, "transition_audit") <- NULL
    expect_equal(wrapped, manual)
    expect_s3_class(transition, "transition_audit")
    expect_s3_class(import, "screaming_frog_import_audit")
  })

  it("scores only bundle graph edges and carries import diagnostics", {
    bundle <- sf_pr_bundle_fixture()
    result <- pagerank_screaming_frog(
      bundle,
      clean_urls = FALSE,
      nofollow_action = "drop",
      prior_rules = prior_rules(verbose = FALSE)
    )

    transition <- attr(result, "transition_audit")
    import <- attr(result, "screaming_frog_import")

    expect_identical(transition$counts$n_input_rows, nrow(bundle$edges))
    expect_lt(nrow(bundle$edges), nrow(bundle$observations))
    expect_identical(import$diagnostics$links$excluded_type_rows, 2L)
    expect_identical(import$scoring$input_edges, nrow(bundle$edges))
    expect_identical(import$scoring$nofollow_col, "nofollow")
    expect_equal(import$diagnostics$links$follow_rel_disagreements, 0L)
  })

  it("requires explicit placement and origin filters", {
    bundle <- sf_pr_bundle_fixture()
    result <- pagerank_screaming_frog(
      bundle,
      link_weights = link_weights(
        accepted_placements = c("nav", "content")
      ),
      link_origins = c("html_only", "both"),
      clean_urls = FALSE,
      nofollow_action = "drop",
      prior_rules = prior_rules(verbose = FALSE)
    )

    import <- attr(result, "screaming_frog_import")
    expect_identical(import$scoring$accepted_placements, c("nav", "content"))
    expect_identical(import$scoring$link_origins, c("html_only", "both"))
    expect_identical(import$scoring$edge_rows_to_pagerank, 3L)
  })

  it("supports opt-in placement weighting", {
    bundle <- sf_pr_bundle_fixture()
    result <- pagerank_screaming_frog(
      bundle,
      link_weights = link_weights(
        placement_weights = c(nav = 3, content = 2, footer = 0.5)
      ),
      clean_urls = FALSE,
      nofollow_action = "keep",
      prior_rules = prior_rules(verbose = FALSE)
    )

    transition <- attr(result, "transition_audit")
    import <- attr(result, "screaming_frog_import")
    expect_true(transition$coverage$weighted)
    expect_identical(
      transition$coverage$weight_col,
      ".__pr_edge_weight__"
    )
    expect_identical(import$scoring$placement_weights[["nav"]], 3)
    expect_null(import$scoring$weight_col)
  })

  it("rejects node-only bundles clearly", {
    bundle <- sf_pr_bundle_fixture()
    bundle$edges <- bundle$edges[0, , drop = FALSE]

    expect_error(
      pagerank_screaming_frog(bundle),
      "node-only bundle"
    )
  })

  it("rejects ambiguous reserved pagerank arguments", {
    bundle <- sf_pr_bundle_fixture()

    expect_error(
      pagerank_screaming_frog(bundle, nofollow_col = "source"),
      "reserved pagerank argument"
    )
    # The names of 0.1 for columns of the tables the bundle fills.
    expect_error(
      pagerank_screaming_frog(bundle, canonical_to_col = "target"),
      "maps bundle component columns itself.*: canonical_to_col"
    )
    expect_error(
      pagerank_screaming_frog(
        bundle,
        link_weights = link_weights(placement_weights = c(nav = 2)),
        weight_col = "weight"
      ),
      "cannot be combined"
    )
  })

  it("still blocks the reserved raw canonicals_df / redirects_df args", {
    bundle <- sf_pr_bundle_fixture()

    expect_error(
      pagerank_screaming_frog(bundle, canonicals_df = bundle$canonicals),
      "reserved pagerank argument"
    )
    expect_error(
      pagerank_screaming_frog(bundle, redirects_df = bundle$redirects),
      "reserved pagerank argument"
    )
  })

  it("apply_canonicals = FALSE keeps the as-crawled node identities", {
    bundle <- sf_pr_crossdomain_bundle_fixture()

    as_crawled <- pagerank_screaming_frog(
      bundle,
      apply_canonicals = FALSE,
      clean_urls = FALSE,
      nofollow_action = "drop",
      prior_rules = prior_rules(verbose = FALSE)
    )
    manual <- pagerank(
      bundle$edges,
      redirects_df = NULL,
      canonicals_df = NULL,
      indexability_df = bundle$indexability,
      nofollow_col = "nofollow",
      clean_urls = FALSE,
      nofollow_action = "drop",
      prior_rules = prior_rules(verbose = FALSE)
    )

    attr(as_crawled, "transition_audit") <- NULL
    attr(as_crawled, "screaming_frog_import") <- NULL
    attr(manual, "transition_audit") <- NULL
    expect_equal(as_crawled, manual)
    expect_true("https://example.com/a" %in% as_crawled[[1]])
    expect_false("https://mirror.example.net/a" %in% as_crawled[[1]])
  })

  it("default folds off-domain canonicals, relabeling crawled pages", {
    bundle <- sf_pr_crossdomain_bundle_fixture()

    relabeled <- pagerank_screaming_frog(
      bundle,
      clean_urls = FALSE,
      nofollow_action = "drop",
      prior_rules = prior_rules(verbose = FALSE)
    )

    import <- attr(relabeled, "screaming_frog_import")
    expect_true(import$scoring$apply_canonicals)
    expect_true("https://mirror.example.net/a" %in% relabeled[[1]])
    expect_false("https://example.com/a" %in% relabeled[[1]])
  })

  it("apply_redirects = FALSE skips redirect folding", {
    bundle <- sf_pr_bundle_fixture()

    as_crawled <- pagerank_screaming_frog(
      bundle,
      apply_redirects = FALSE,
      clean_urls = FALSE,
      nofollow_action = "drop",
      prior_rules = prior_rules(verbose = FALSE)
    )
    manual <- pagerank(
      bundle$edges,
      redirects_df = NULL,
      canonicals_df = bundle$canonicals,
      indexability_df = bundle$indexability,
      nofollow_col = "nofollow",
      clean_urls = FALSE,
      nofollow_action = "drop",
      prior_rules = prior_rules(verbose = FALSE)
    )

    import <- attr(as_crawled, "screaming_frog_import")
    expect_false(import$scoring$apply_redirects)
    expect_true("https://example.com/old" %in% as_crawled[[1]])
    attr(as_crawled, "transition_audit") <- NULL
    attr(as_crawled, "screaming_frog_import") <- NULL
    attr(manual, "transition_audit") <- NULL
    expect_equal(as_crawled, manual)
  })

  it("reports the off-domain canonical count at import and scoring time", {
    cross <- sf_pr_crossdomain_bundle_fixture()
    expect_identical(cross$diagnostics$counts$canonicals_off_domain, 1L)
    expect_identical(summary(cross)$canonicals_off_domain, 1L)

    cross_result <- pagerank_screaming_frog(
      cross,
      apply_canonicals = FALSE,
      clean_urls = FALSE,
      prior_rules = prior_rules(verbose = FALSE)
    )
    expect_identical(
      attr(cross_result, "screaming_frog_import")$scoring$canonicals_off_domain,
      1L
    )

    self <- sf_pr_bundle_fixture()
    expect_identical(self$diagnostics$counts$canonicals_off_domain, 0L)
    self_result <- pagerank_screaming_frog(
      self,
      clean_urls = FALSE,
      prior_rules = prior_rules(verbose = FALSE)
    )
    expect_identical(
      attr(self_result, "screaming_frog_import")$scoring$canonicals_off_domain,
      0L
    )
  })

  it("rejects non-scalar-logical fold flags", {
    bundle <- sf_pr_bundle_fixture()

    expect_error(
      pagerank_screaming_frog(bundle, apply_canonicals = "yes"),
      "single `TRUE` or `FALSE`"
    )
    expect_error(
      pagerank_screaming_frog(bundle, apply_redirects = c(TRUE, FALSE)),
      "single `TRUE` or `FALSE`"
    )
  })

  it("requires an actual screaming_frog_bundle object", {
    expect_error(
      pagerank_screaming_frog(list(edges = data.frame())),
      "must be a `screaming_frog_bundle` object"
    )
  })

  it("rejects malformed weight_col values", {
    bundle <- sf_pr_bundle_fixture()

    expect_error(
      pagerank_screaming_frog(bundle, weight_col = 123),
      "single non-empty string or NULL"
    )
    expect_error(
      pagerank_screaming_frog(bundle, weight_col = c("a", "b")),
      "single non-empty string or NULL"
    )
    expect_error(
      pagerank_screaming_frog(bundle, weight_col = NA_character_),
      "single non-empty string or NULL"
    )
    expect_error(
      pagerank_screaming_frog(bundle, weight_col = ""),
      "single non-empty string or NULL"
    )
  })

  it("rejects a weight_col absent from bundle$edges", {
    bundle <- sf_pr_bundle_fixture()

    expect_error(
      pagerank_screaming_frog(bundle, weight_col = "does_not_exist"),
      "is not present in"
    )
  })

  it("rejects filters that leave no graph-eligible edges", {
    bundle <- sf_pr_bundle_fixture()

    # The origin filter is wrapper-owned; the placement filter now lives in
    # pagerank(), so each reports the empty result at its own layer.
    expect_error(
      pagerank_screaming_frog(
        sf_pr_crossdomain_bundle_fixture(),
        link_origins = "rendered_only"
      ),
      "after Screaming Frog wrapper filters"
    )
    expect_error(
      pagerank_screaming_frog(
        bundle, link_weights = link_weights(accepted_placements = "aside")
      ),
      "No edges remain after filtering to `accepted_placements`"
    )
  })

  it("requires the standard bundle fields, edges frame, and edge columns", {
    bundle <- sf_pr_bundle_fixture()

    incomplete <- bundle
    incomplete$diagnostics <- NULL
    expect_error(
      pagerank_screaming_frog(incomplete),
      "missing required field"
    )

    not_a_frame <- bundle
    not_a_frame$edges <- "not a data frame"
    expect_error(
      pagerank_screaming_frog(not_a_frame),
      "must be a data frame"
    )

    missing_col <- bundle
    missing_col$edges <- missing_col$edges[
      , setdiff(names(missing_col$edges), "nofollow"),
      drop = FALSE
    ]
    expect_error(
      pagerank_screaming_frog(missing_col),
      "missing required column"
    )
  })

  it("rejects malformed accepted_placements values", {
    bundle <- sf_pr_bundle_fixture()

    expect_error(
      pagerank_screaming_frog(
        bundle, link_weights = link_weights(accepted_placements = 123)
      ),
      "character vector or NULL"
    )
    expect_error(
      pagerank_screaming_frog(
        bundle, link_weights = link_weights(accepted_placements = "bogus")
      ),
      "must contain only"
    )
  })

  it("rejects malformed link_origins values", {
    bundle <- sf_pr_bundle_fixture()

    expect_error(
      pagerank_screaming_frog(bundle, link_origins = 123),
      "character vector or NULL"
    )
    expect_error(
      pagerank_screaming_frog(bundle, link_origins = "bogus"),
      "must contain only"
    )
  })

  it("keeps the links seen where each link_origins value says", {
    bundle <- sf_pr_bundle_fixture()
    labels <- c("HTML", "Rendered HTML", "HTML & Rendered HTML")
    n <- nrow(bundle$edges)
    bundle$edges$link_origin <- rep(labels, length.out = n)
    seen <- c(html_only = labels[1], rendered_only = labels[2],
              both = labels[3])
    rows_kept <- function(origins) {
      result <- pagerank_screaming_frog(bundle, link_origins = origins)
      scoring <- attr(result, "screaming_frog_import")$scoring
      expect_identical(scoring$link_origins, origins)
      scoring$edge_rows_to_pagerank
    }
    for (origins in list(
      "html_only", "both", c("html_only", "both"), c("rendered_only", "both")
    )) {
      expect_equal(
        rows_kept(origins), sum(bundle$edges$link_origin %in% seen[origins])
      )
    }
    expect_identical(.sf_validate_link_origins(" BOTH "), "both")
  })

  it("stops on the old link_origins names and gives the new ones", {
    bundle <- sf_pr_bundle_fixture()
    old_names <- list(
      html = c("\"html_only\"", "c(\"html_only\", \"both\")"),
      rendered = c("\"rendered_only\"", "c(\"rendered_only\", \"both\")"),
      html_rendered = "is now \"both\"",
      "Rendered HTML" = "\"Rendered HTML\" is now \"rendered_only\""
    )
    for (old in names(old_names)) {
      for (text in old_names[[old]]) {
        expect_error(
          pagerank_screaming_frog(bundle, link_origins = old), text,
          fixed = TRUE
        )
        expect_error(
          simulate_changes_screaming_frog(bundle, link_origins = old), text,
          fixed = TRUE
        )
      }
    }
    expect_error(
      pagerank_screaming_frog(bundle, link_origins = c("html", "both")),
      "\"html\" is now \"html_only\"", fixed = TRUE
    )
  })

  it("rejects malformed placement_weights values", {
    bundle <- sf_pr_bundle_fixture()

    expect_error(
      pagerank_screaming_frog(
        bundle, link_weights = link_weights(placement_weights = c(3, 2))
      ),
      "named positive numeric vector"
    )
    expect_error(
      pagerank_screaming_frog(
        bundle, link_weights = link_weights(placement_weights = c(nav = -1))
      ),
      "finite positive values"
    )
    expect_error(
      pagerank_screaming_frog(
        bundle, link_weights = link_weights(placement_weights = c(bogus = 2))
      ),
      "must contain only"
    )
    expect_error(
      pagerank_screaming_frog(
        bundle,
        link_weights = link_weights(
          placement_weights = c(nav = 1, NAV = 2)
        )
      ),
      "must be unique"
    )
  })

  # A robots-blocked page makes the raw defect visible: robots_blocked_action
  # defaults to "trap" and the `raw` preset does not override it, so an always-
  # fed indexability table would trap inbound rank even under raw. This bundle
  # carries a redirect, an off-page canonical AND a robots-blocked page, so it
  # exercises all three declared tables the raw view must switch off.
  sf_pr_raw_bundle_fixture <- function() {
    internal <- data.frame(
      Address = c(
        "https://example.com/", "https://example.com/a",
        "https://example.com/b", "https://example.com/c",
        "https://example.com/old", "https://example.com/canon",
        "https://example.com/blocked"
      ),
      `Status Code` = c("200", "200", "200", "200", "301", "200", "0"),
      Indexability = c(
        "Indexable", "Indexable", "Indexable", "Indexable",
        "Non-Indexable", "Indexable", "Non-Indexable"
      ),
      `Indexability Status` = c(
        "", "", "", "", "Redirected", "", "Blocked by robots.txt"
      ),
      `Redirect URL` = c("", "", "", "", "https://example.com/b", "", ""),
      `Canonical Link Element` = c(
        "", "", "", "", "", "https://example.com/c", ""
      ),
      check.names = FALSE
    )
    links <- data.frame(
      Type = rep("Hyperlink", 6),
      Source = c(
        "https://example.com/", "https://example.com/",
        "https://example.com/a", "https://example.com/old",
        "https://example.com/canon", "https://example.com/blocked"
      ),
      Destination = c(
        "https://example.com/a", "https://example.com/blocked",
        "https://example.com/b", "https://example.com/c",
        "https://example.com/c", "https://example.com/"
      ),
      Follow = rep("TRUE", 6),
      Rel = rep("", 6),
      `Link Position` = rep("Content", 6),
      `Link Origin` = rep("HTML", 6),
      check.names = FALSE
    )
    screaming_frog_bundle(internal, links, "all_outlinks")
  }

  it("preset = 'raw' produces the graph exactly as crawled", {
    bundle <- sf_pr_raw_bundle_fixture()

    wrapped <- pagerank_screaming_frog(
      bundle, preset = "raw", prior_rules = prior_rules(verbose = FALSE)
    )
    # The raw view honors no declaration, so it must equal a pagerank() run
    # over the bundle edges alone with none of the declared tables supplied.
    pure_raw <- pagerank(
      bundle$edges,
      preset = "raw", prior_rules = prior_rules(verbose = FALSE)
    )

    expect_setequal(wrapped$node_name, pure_raw$node_name)
    expect_equal(
      wrapped$pagerank[order(wrapped$node_name)],
      pure_raw$pagerank[order(pure_raw$node_name)]
    )
    expect_equal(attr(wrapped, "transition_audit")$config$preset, "raw")
  })

  it("preset = 'raw' switches off all three declared tables", {
    bundle <- sf_pr_raw_bundle_fixture()

    scoring <- attr(
      pagerank_screaming_frog(
        bundle, preset = "raw", prior_rules = prior_rules(verbose = FALSE)
      ),
      "screaming_frog_import"
    )$scoring

    expect_false(scoring$apply_canonicals)
    expect_false(scoring$apply_redirects)
    expect_false(scoring$apply_indexability)
  })

  it("preset = 'raw' differs from the default (declared) view", {
    bundle <- sf_pr_raw_bundle_fixture()

    raw <- pagerank_screaming_frog(
      bundle, preset = "raw", prior_rules = prior_rules(verbose = FALSE)
    )
    declared <- pagerank_screaming_frog(
      bundle, prior_rules = prior_rules(verbose = FALSE)
    )

    expect_false(setequal(raw$node_name, declared$node_name) &&
      isTRUE(all.equal(
        raw$pagerank[order(raw$node_name)],
        declared$pagerank[order(declared$node_name)]
      )))
  })

  it("an explicit apply_* argument overrides the raw preset default", {
    bundle <- sf_pr_raw_bundle_fixture()

    scoring <- attr(
      pagerank_screaming_frog(
        bundle, preset = "raw", apply_canonicals = TRUE,
        prior_rules = prior_rules(verbose = FALSE)
      ),
      "screaming_frog_import"
    )$scoring

    # The explicitly named flag wins; the ones left to the preset stay off.
    expect_true(scoring$apply_canonicals)
    expect_false(scoring$apply_redirects)
    expect_false(scoring$apply_indexability)
  })

  it("presets other than 'raw' leave the declared tables applied", {
    bundle <- sf_pr_raw_bundle_fixture()

    scoring <- attr(
      pagerank_screaming_frog(
        bundle, preset = "content", prior_rules = prior_rules(verbose = FALSE)
      ),
      "screaming_frog_import"
    )$scoring

    expect_true(scoring$apply_canonicals)
    expect_true(scoring$apply_redirects)
    expect_true(scoring$apply_indexability)
  })

  it("preset = pr_preset('raw') is recognized as the raw view", {
    bundle <- sf_pr_raw_bundle_fixture()

    scoring <- attr(
      pagerank_screaming_frog(
        bundle, preset = pr_preset("raw"),
        prior_rules = prior_rules(verbose = FALSE)
      ),
      "screaming_frog_import"
    )$scoring

    expect_false(scoring$apply_canonicals)
    expect_false(scoring$apply_redirects)
    expect_false(scoring$apply_indexability)
  })
})

sf_pr_status_internal_fixture <- function() {
  data.frame(
    Address = c(
      "https://example.com/",
      "https://example.com/a",
      "https://example.com/dead"
    ),
    `Status Code` = c("200", "200", "404"),
    Indexability = c("Indexable", "Indexable", "Non-Indexable"),
    `Indexability Status` = c("", "", ""),
    `Redirect URL` = c("", "", ""),
    `Canonical Link Element` = c("", "", ""),
    check.names = FALSE
  )
}

sf_pr_status_links_fixture <- function() {
  data.frame(
    Type = c("Hyperlink", "Hyperlink"),
    Source = c("https://example.com/", "https://example.com/a"),
    Destination = c("https://example.com/a", "https://example.com/dead"),
    Follow = c("TRUE", "TRUE"),
    Rel = c("", ""),
    `Link Position` = c("Content", "Content"),
    `Link Origin` = c("HTML", "HTML"),
    check.names = FALSE
  )
}

sf_pr_status_bundle_fixture <- function() {
  screaming_frog_bundle(
    sf_pr_status_internal_fixture(),
    sf_pr_status_links_fixture(),
    "all_outlinks"
  )
}

describe("pagerank_screaming_frog() HTTP status pass-through", {
  it("passes bundle node status through and counts response-dead pages", {
    bundle <- sf_pr_status_bundle_fixture()
    result <- pagerank_screaming_frog(bundle)
    audit <- attr(result, "transition_audit")

    expect_equal(audit$dropped$n_status_dead, 1L)
    expect_true(audit$config$has_status)
    expect_true(
      attr(result, "screaming_frog_import")$scoring$apply_status
    )
  })

  it("matches raw internal status rows to cleaned link destinations", {
    internal <- sf_pr_status_internal_fixture()
    internal$Address[3] <- "https://EXAMPLE.com:443/dead"
    bundle <- screaming_frog_bundle(
      internal, sf_pr_status_links_fixture(), "all_outlinks"
    )
    result <- pagerank_screaming_frog(bundle)
    dead <- result$node_name == "https://example.com/dead"
    expect_equal(result$page_state[dead], "response_dead")
    expect_equal(attr(result, "transition_audit")$dropped$n_status_dead, 1L)
  })

  it("preset = 'raw' scores a 4xx page as an ordinary vertex", {
    bundle <- sf_pr_status_bundle_fixture()
    result <- pagerank_screaming_frog(bundle, preset = "raw")
    audit <- attr(result, "transition_audit")

    expect_equal(audit$dropped$n_status_dead, 0L)
    expect_false(audit$config$has_status)
    expect_false(
      attr(result, "screaming_frog_import")$scoring$apply_status
    )
  })

  it("rejects a caller-supplied status_df (wrapper owns the mapping)", {
    bundle <- sf_pr_status_bundle_fixture()
    expect_error(
      pagerank_screaming_frog(
        bundle,
        status_df = data.frame(url = "x", status_code = 404L)
      ),
      "status_df"
    )
  })
})

# --- Presets and the controls the wrappers forward (#49) ---------------------

sf_preset_bundle <- function() {
  internal <- data.frame(
    Address = paste0("https://example.com/", c("", "a", "b", "c")),
    `Status Code` = "200", check.names = FALSE
  )
  links <- data.frame(
    Type = "Hyperlink",
    Source = paste0("https://example.com/", c("", "", "", "a", "b", "c")),
    Destination = paste0("https://example.com/", c("a", "b", "c", "", "", "a")),
    Follow = "TRUE",
    `Link Position` = c(
      "Navigation", "Content", "Footer", "Content", "Header", "Content"
    ),
    check.names = FALSE
  )
  bundle <- screaming_frog_bundle(internal, links, "all_outlinks")
  bundle$edges$slot <- c(5, 1, 1, 1, 1, 1)
  bundle
}

# One comparable result per wrapper, or the error message.
sf_wrapper_scores <- function(...) {
  bundle <- sf_preset_bundle()
  run <- function(expr) tryCatch(expr, error = conditionMessage)
  list(
    pagerank = run(
      pagerank_screaming_frog(bundle, ...)[c("node_name", "pagerank")]
    ),
    simulate = run({
      sim <- simulate_changes_screaming_frog(
        bundle, remove_urls = "https://example.com/b", ...
      )
      sim[c("node_name", "pagerank_baseline", "pagerank_proposed")]
    })
  )
}

describe("presets through the Screaming Frog wrappers", {
  it("scores every preset as the same arguments passed by hand", {
    for (name in names(.pr_preset_registry())) {
      by_hand <- unclass(pr_preset(name))
      attr(by_hand, "pr_preset_name") <- NULL
      # "raw" also switches off the declared tables. The canonical and
      # redirect flags are all this bundle, whose pages are live, needs.
      if (name == "raw") {
        by_hand <- c(by_hand, apply_canonicals = FALSE, apply_redirects = FALSE)
      }
      expect_equal(
        sf_wrapper_scores(preset = name), do.call(sf_wrapper_scores, by_hand),
        info = name
      )
    }
  })

  it("weights the content preset, unlike the plain ranking", {
    plain <- sf_wrapper_scores()
    content <- sf_wrapper_scores(preset = "content")
    expect_false(isTRUE(all.equal(content$pagerank, plain$pagerank)))
    expect_false(isTRUE(all.equal(content$simulate, plain$simulate)))
  })

  it("applies the controls a custom preset sets", {
    for (custom in list(
      list(weight_col = "slot"),
      list(link_weights = link_weights(accepted_placements = "content")),
      list(
        link_weights = link_weights(placement_weights = c(nav = 0.2)),
        damping = 0.5
      )
    )) {
      by_preset <- sf_wrapper_scores(preset = custom)
      expect_equal(by_preset, do.call(sf_wrapper_scores, custom))
      expect_false(isTRUE(all.equal(by_preset, sf_wrapper_scores())))
    }
  })

  it("lets an argument the user sets win, an explicit NULL included", {
    weights <- c(footer = 0.01)
    expect_equal(
      sf_wrapper_scores(
        preset = "content",
        link_weights = link_weights(placement_weights = weights)
      ),
      sf_wrapper_scores(
        link_weights = link_weights(placement_weights = weights)
      )
    )
    expect_equal(
      sf_wrapper_scores(
        preset = "content",
        link_weights = link_weights(placement_weights = NULL)
      ),
      sf_wrapper_scores()
    )
    expect_equal(
      sf_wrapper_scores(
        preset = list(weight_col = "slot"), weight_col = NULL
      ),
      sf_wrapper_scores()
    )
  })

  it("records the preset's weights in the import audit", {
    result <- pagerank_screaming_frog(sf_preset_bundle(), preset = "content")
    scoring <- attr(result, "screaming_frog_import")$scoring
    expect_identical(
      scoring$placement_weights,
      pr_preset("content")$link_weights$placement_weights
    )
    expect_null(scoring$weight_col)
  })

  it("names the preset when its weights clash with weight_col", {
    both <- sf_wrapper_scores(preset = "content", weight_col = "slot")
    expect_match(
      both$pagerank, "It was set by `preset = \"content\"`.", fixed = TRUE
    )
    expect_identical(both$simulate, both$pagerank)
  })
})

describe("the Screaming Frog wrappers' other arguments", {
  it("give a positional value the same argument, whatever is set", {
    bundle <- sf_preset_bundle()
    # The values of the arguments before `duplicate_edge_policy` that the
    # wrapper neither fills itself nor holds a place for.
    before <- formals(pagerank)[setdiff(
      names(formals(pagerank)),
      c(
        "edge_list_df", "redirects_df", "canonicals_df", "indexability_df",
        "status_df", "nofollow_col", "weight_col", "link_weights"
      )
    )]
    before <- before[
      seq_len(match("duplicate_edge_policy", names(before)) - 1L)
    ]
    before <- lapply(before, function(value) {
      value <- eval(value)
      if (length(value) > 1L) value[1L] else value
    })
    by_name <- pagerank_screaming_frog(
      bundle, duplicate_edge_policy = "count_instances"
    )
    left_out <- rep(list(quote(expr = )), 6L)
    by_position <- do.call(pagerank_screaming_frog, c(
      list(bundle), left_out, unname(before), "count_instances"
    ))
    expect_equal(by_position$pagerank, by_name$pagerank)
    policy <- attr(by_position, "transition_audit")$duplicates$policy
    expect_identical(policy, "count_instances")
  })

  it("take a quoted preset", {
    quoted <- sf_wrapper_scores(preset = quote(pr_preset("content")))
    expect_equal(quoted, sf_wrapper_scores(preset = "content"))
  })

  it("blame a preset only for the weights it sets", {
    clash <- sf_wrapper_scores(
      weight_col = "slot",
      link_weights = link_weights(placement_weights = c(nav = 0.1)),
      preset = list(link_weights = link_weights(accepted_placements = "nav"))
    )
    expect_no_match(clash$pagerank, "preset")
    expect_match(clash$pagerank, "`weight_col` cannot be combined")
  })

  it("fill in the region column themselves", {
    named <- sf_wrapper_scores(
      link_weights = link_weights(placement_col = "slot")
    )
    for (message in named) {
      expect_match(
        message,
        paste(
          "Leave `placement_col` out of `link_weights`: the bundle's own",
          "`placement` column is used."
        ),
        fixed = TRUE
      )
    }
    loose <- sf_wrapper_scores(placement_weights = c(nav = 0.1))
    for (message in loose) {
      expect_match(
        message, "is now `link_weights = link_weights(placement_weights = )`",
        fixed = TRUE
      )
    }
  })

  it("say how to turn on the table a rule needs", {
    bundle <- sf_pr_bundle_fixture()
    for (score in list(
      pagerank_screaming_frog, simulate_changes_screaming_frog
    )) {
      expect_error(
        score(
          bundle, apply_redirects = FALSE,
          fold_rules = fold_rules(conflicts = "error")
        ),
        "needs both `apply_redirects = TRUE` and `apply_canonicals = TRUE`.",
        fixed = TRUE
      )
      expect_error(
        score(
          bundle, apply_canonicals = FALSE,
          fold_rules = fold_rules(canonical_loops = "prune_loop")
        ),
        "needs `apply_canonicals = TRUE`", fixed = TRUE
      )
    }
    # Redirects in the changeset are a table too.
    change <- function(rules) {
      simulate_changes_screaming_frog(
        bundle, apply_redirects = FALSE, apply_canonicals = FALSE,
        redirect_urls_df = data.frame(
          from = "https://example.com/a", to = "https://example.com/"
        ),
        fold_rules = rules
      )
    }
    expect_no_error(change(fold_rules(loops = "prune_loop")))
    expect_error(
      change(fold_rules(canonical_loops = "prune_loop")),
      "needs `apply_canonicals = TRUE`", fixed = TRUE
    )
  })
})

test_that("a customized raw view still leaves crawl declarations aside", {
  b <- sf_pr_bundle_fixture()
  v <- pr_preset("raw")
  v$self_loops <- "drop"
  out <- pagerank_screaming_frog(b, preset = v)
  ref <- pagerank_screaming_frog(b, preset = "raw", self_loops = "drop")
  expect_identical(attr(out, "transition_audit")$config$preset, "custom")
  expect_identical(out$node_name, ref$node_name)
  expect_equal(out$pagerank, ref$pagerank)
  expect_error(
    pagerank_screaming_frog(b, reverse = TRUE, nofollow_action = "drop"),
    "bundle"
  )
})
