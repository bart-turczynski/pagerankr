# What simulate_changes() lists as a change is in the proposed model, or a
# warning says why not (#77).

u <- function(x) paste0("https://x.test/", x)
df <- function(from, to, ...) data.frame(from = u(from), to = u(to), ...)
links <- df(c("h", "h", "a", "b", "c"), c("a", "b", "h", "h", "h"))
status <- function(result) {
  stats::setNames(result$node_status, sub("https://x.test/", "", result[[1L]]))
}

# The same crawl as a Screaming Frog bundle, `pages` with a canonical or a
# redirect.
bundle_of <- function(links, canonicals = NULL, redirects = NULL,
                      region = "Content") {
  page <- unique(unlist(links[c("from", "to")], use.names = FALSE))
  target <- function(rules) {
    at <- match(page, rules$from)
    ifelse(is.na(at), "", rules$to[at])
  }
  internal <- data.frame(
    Address = page,
    `Status Code` = ifelse(page %in% redirects$from, "301", "200"),
    `Canonical Link Element 1` = target(canonicals),
    `Redirect URL` = target(redirects), check.names = FALSE
  )
  screaming_frog_bundle(internal, data.frame(
    Type = "Hyperlink", Source = links$from, Destination = links$to,
    Follow = "TRUE", `Link Position` = region, check.names = FALSE
  ), "all_outlinks")
}

describe("a removed page", {
  it("is gone, whatever canonical or redirect it had", {
    # Each page gets t = 0.15 / 3 of the start, but the dead page a gets none
    # and the sink doesn't either: t = 0.15 / 2. With d = 0.85, a and b get
    # d * h / 2 each (b also t), h gets t + d * b and nothing from a:
    # h = t + d * (t + d * h / 2)  =>  h = t * 1.85 / (1 - 0.7225 / 2).
    two <- links[1:4, ]
    h <- 0.075 * 1.85 / (1 - 0.7225 / 2)
    expected <- c(a = 0.425 * h, b = 0.075 + 0.425 * h, h = h)
    check <- function(result) {
      found <- stats::setNames(
        result$pagerank_proposed, names(status(result))
      )
      expect_equal(found[names(expected)], expected, tolerance = 1e-8)
      expect_identical(status(result)[["a"]], "removed-dead")
    }
    check(simulate_changes(two, remove_urls = u("a")))
    away <- df("a", "b")
    check(simulate_changes(two, canonicals_df = away, remove_urls = u("a")))
    check(simulate_changes(two, redirects_df = away, remove_urls = u("a")))
    check(simulate_changes(
      two, redirects_df = away, canonicals_df = df("a", "h"),
      fold_rules = "lenient", remove_urls = u("a"), remove_redirects = u("a")
    ))
    for (bundle in list(
      bundle_of(two, canonicals = away), bundle_of(two, redirects = away)
    )) {
      check(simulate_changes_screaming_frog(bundle, remove_urls = u("a")))
    }
  })

  it("keeps a redirect or canonical that leads to it", {
    result <- simulate_changes(
      links, canonicals_df = df("c", "a"), remove_urls = u("a")
    )
    expect_false("c" %in% names(status(result)))
  })
})

test_that("a page that redirects now has no canonical any more", {
  proposed <- function(...) {
    attr(simulate_changes(
      links, redirect_urls_df = df("a", "h"), ...
    ), "proposed")
  }
  expect_equal(
    proposed(canonicals_df = df("a", "b")), proposed(), ignore_attr = TRUE
  )
})

describe("an added link", {
  regions <- df(
    c("h", "h", "a", "b", "b"), c("a", "b", "h", "h", "a"),
    region = c("content", "nav", "content", "content", "nav")
  )
  only_content <- link_weights(
    placement_col = "region", accepted_placements = "content"
  )
  said <- function(..., f = simulate_changes) {
    warned <- testthat::capture_warnings(f(...))
    grep(
      "leaves out links of `add_links_df`", warned, value = TRUE, fixed = TRUE
    )
  }

  it("without an accepted region warns, with one it counts", {
    add <- df("a", "b")
    expect_match(
      said(regions, add_links_df = add, link_weights = only_content),
      "x.test/a -> https://x.test/b (in no accepted region; name it in the col",
      fixed = TRUE
    )
    add$region <- " Content"
    expect_no_warning(result <- simulate_changes(
      regions, add_links_df = add, link_weights = only_content
    ))
    # h > a, h <- a, h <- b, a > b: b is left with t + d * a / 2.
    b <- result[result$node_name == u("b"), ]
    a <- result[result$node_name == u("a"), ]
    expect_equal(b$pagerank_baseline, 0.05, tolerance = 1e-8)
    expect_equal(
      b$pagerank_proposed, 0.05 + 0.85 * a$pagerank_proposed / 2,
      tolerance = 1e-8
    )

    bundle <- bundle_of(regions, region = regions$region)
    expect_match(
      said(
        bundle, add_links_df = df("a", "b"),
        link_weights = link_weights(accepted_placements = "content"),
        f = simulate_changes_screaming_frog
      ),
      "in no accepted region"
    )
  })

  it("that the settings leave out warns with the reason", {
    links$nofollow <- FALSE
    links <- rbind(links, df("h", "n", nofollow = FALSE))
    add <- df(
      c("a", "a", "n", "a", "a"), c("b", "a", "b", "c", NA),
      nofollow = c(FALSE, NA, FALSE, TRUE, FALSE)
    )
    add$to[5] <- NA
    noindex <- data.frame(url = u("n"), indexability_status = "noindex")
    found <- said(
      links, add_links_df = add, indexability_df = noindex,
      nofollow_col = "nofollow", nofollow_action = "drop"
    )
    expect_length(found, 1L)
    for (part in c(
      "a -> https://x.test/a (from a page to itself)",
      "n -> https://x.test/b (from a page that is noindex, blocked or dead)",
      "a -> https://x.test/c (a nofollow link)", "a -> NA (without both pages)"
    )) {
      expect_match(found, part, fixed = TRUE)
    }
    expect_no_match(found, "a -> https://x.test/b", fixed = TRUE)
    # The score of a nofollow link that evaporates is part of the model.
    expect_length(said(
      links, add_links_df = add[c(1, 4), ], nofollow_col = "nofollow"
    ), 0L)
    expect_match(
      said(
        links, add_links_df = data.frame(from = u("a"), to = "https://y.test/"),
        keep_hosts = "x.test", on_unknown_target = "allow"
      ),
      "outside the domains or hosts to keep"
    )
  })

  it("to or from a page that redirects counts for the page behind it", {
    expect_no_warning(simulate_changes(
      links, redirects_df = df("c", "b"),
      add_links_df = df(c("a", "c"), c("c", "a"))
    ))
  })

  it("into a page that redirects out of the crawl leaks, one out of it goes", {
    leave <- function(add) {
      said(
        links, redirects_df = df("c", "out"), add_links_df = add,
        fold_rules = fold_rules(out_of_scope = "leak")
      )
    }
    expect_length(leave(df("a", "c")), 0L)
    expect_match(leave(df("c", "a")), "from a page that redirects out of the")
  })
})

describe("a link to remove that is not there", {
  old <- df(c("h", "h", "a", "b"), c("a", "old", "h", "h"))

  it("warns, and names the address to give behind a redirect", {
    expect_warning(
      simulate_changes(old, remove_links_df = df(c("h", "a"), c("a", "typo"))),
      "link for `remove_links_df`: https://x.test/a -> https://x.test/typo\\.$"
    )
    expect_warning(
      simulate_changes(
        old, redirects_df = df("old", "new"), remove_links_df = df("h", "new")
      ),
      "h -> https://x.test/new\\. Give the address in the link, not the page"
    )
    expect_warning(
      simulate_changes_screaming_frog(
        bundle_of(old, redirects = df("old", "a")),
        remove_links_df = df("h", "typo")
      ),
      "Found no matching link for `remove_links_df`"
    )
    expect_no_warning(simulate_changes(
      old, redirects_df = df("old", "new"), remove_links_df = df("h", "old")
    ))
  })
})

test_that("a page that the crawl only redirects to is a known target", {
  old <- df(c("h", "h", "a", "b"), c("a", "old", "h", "h"))
  run <- function(...) {
    simulate_changes(
      old, redirects_df = df("old", "new"), ..., on_unknown_target = "error"
    )
  }
  expect_no_warning(run(add_links_df = df("a", "new")))
  expect_no_warning(run(redirect_urls_df = df("b", "new")))
  expect_error(run(add_links_df = df("a", "newer")), "not present")
  # A prior puts a page in the graph that nothing links to.
  expect_no_error(run(
    add_links_df = df("a", "ad"),
    prior_df = data.frame(url = u(c("h", "ad")), weight = 1),
    prior_rules = prior_rules(inject_unmatched = TRUE)
  ))
})

test_that("a page that only the crawl has is gone", {
  result <- simulate_changes(
    links, redirect_urls_df = df("a", "b"), remove_links_df = df("c", "h")
  )
  expect_identical(
    status(result)[c("a", "b", "c", "h")],
    c(a = "gone", b = "normal", c = "gone", h = "normal")
  )
})

test_that("the names that pagerank() gives its columns are kept", {
  result <- simulate_changes(
    links, add_links_df = df("a", "z"), remove_urls = u("b"),
    pr_node_col = "page", pr_value_col = "score", on_unknown_target = "allow"
  )
  expect_named(result, c(
    "page", "score_baseline", "score_proposed", "delta", "pct_change",
    "rank_baseline", "rank_proposed", "rank_delta", "node_status"
  ), ignore.order = TRUE)
  plain <- simulate_changes(
    links, add_links_df = df("a", "z"), remove_urls = u("b"),
    on_unknown_target = "allow"
  )
  expect_equal(result$score_proposed, plain$pagerank_proposed)
  expect_identical(result$node_status, plain$node_status)
})

test_that("canonicals that can't be read stop, as in pagerank()", {
  for (table in list(data.frame(source = u("a"), to = u("b")), u("a"))) {
    message <- tryCatch(
      pagerank(links, canonicals_df = table), error = conditionMessage
    )
    expect_error(
      simulate_changes(links, canonicals_df = table, remove_urls = u("c")),
      message, fixed = TRUE
    )
  }
})
