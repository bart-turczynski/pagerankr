describe("removing baseline redirects", {
  url <- function(path) paste0("https://example.com/", path)
  upper <- function(path) paste0("https://EXAMPLE.com/", path)
  edges <- data.frame(
    from = url(c("", "", "a", "b", "c")),
    to = url(c("a", "b", "c", "c", ""))
  )
  base <- data.frame(from = url("a"), to = url("b"))

  it("removes all matching rules and retains the other hops in order", {
    rules <- data.frame(
      from = factor(url(c("b", "a", "a/", "old"))),
      to = url(c("a", "c", "", "a"))
    )
    score <- function(rules) {
      pagerank(
        edges,
        redirects_df = rules,
        fold_rules = fold_rules(duplicates = "first_wins"),
        rurl_params = list(trailing_slash_handling = "strip")
      )
    }
    result <- simulate_changes(
      edges,
      redirects_df = rules,
      fold_rules = fold_rules(duplicates = "first_wins"),
      preset = list(rurl_params = list(trailing_slash_handling = "strip")),
      remove_redirects = factor(c(upper("a/"), NA, url("a")))
    )
    before <- score(rules)
    after <- score(rules[c(1, 4), ])
    expect_equal(result$pagerank_baseline,
      before$pagerank[match(result$node_name, before$node_name)]
    )
    expect_equal(result$pagerank_proposed,
      after$pagerank[match(result$node_name, after$node_name)]
    )
    expect_identical(attr(result, "proposed")$node_name, after$node_name)
    expect_identical(attr(result, "manifest")$redirects_removed, upper("a/"))
    expect_identical(result$node_status[result$node_name == url("a")],
      "new-target"
    )
  })

  it("keeps raw redirect identity independent of edge cleaning", {
    expect_warning(
      result <- simulate_changes(
        edges, redirects_df = base, clean_urls = FALSE,
        remove_redirects = c(upper("a"), url("a"))
      ),
      "no matching baseline redirect.*EXAMPLE.com/a[.]$"
    )
    expect_identical(attr(result, "manifest")$redirects_removed, url("a"))
    expect_identical(attr(result, "proposed"), pagerank(edges))
    expect_warning(
      raw <- simulate_changes(
        edges, redirects_df = base, remove_redirects = upper("a"),
        clean_urls = FALSE
      ),
      "no matching baseline redirect"
    )
    expect_true(all(raw$delta == 0))
  })

  it("validates the baseline before looking up sources", {
    expect_error(
      simulate_changes(
        edges, redirects_df = "bad", remove_redirects = url("a")
      ),
      "`redirects_df` must be a data frame"
    )
  })

  it("warns once for missing rules, even on known pages", {
    ignored <- data.frame(from = url(c("a", "b")), to = c(upper("a"), NA))
    expect_warning(
      result <- simulate_changes(
        edges, redirects_df = ignored, on_unknown_target = "error",
        remove_redirects = c(upper("a"), url("a"), url("b"), url("x"))
      ),
      "EXAMPLE.com/a, https://example.com/b, https://example.com/x[.]$"
    )
    expect_identical(attr(result, "manifest")$redirects_removed, character())
    expect_true(all(result$delta == 0))
    expect_warning(
      simulate_changes(edges, remove_redirects = url("a")),
      "no matching baseline redirect"
    )
    expect_error(simulate_changes(edges, remove_redirects = 1), "character")
    expect_identical(
      simulate_changes(edges, remove_redirects = NA_character_),
      simulate_changes(edges)
    )
  })

  it("ignores normalized self rows before checking collisions", {
    self <- data.frame(from = upper("a"), to = url("a"))
    expect_warning(
      unchanged <- simulate_changes(
        edges, redirects_df = base, redirect_urls_df = self
      ), "same node"
    )
    expect_true(all(unchanged$delta == 0))
    expect_warning(
      result <- simulate_changes(
        edges, redirects_df = base, redirect_urls_df = self,
        remove_redirects = url("a")
      ), "same node"
    )
    expect_identical(attr(result, "proposed"), pagerank(edges))
    expect_error(
      simulate_changes(
        edges, redirects_df = base, redirect_urls_df = base,
        remove_redirects = upper("a")
      ), "both `remove_redirects` and `redirect_urls_df`"
    )
    conflict <- rbind(self, base, data.frame(from = url("a"), to = url("c")))
    expect_warning(expect_error(
      simulate_changes(
        edges,
        redirect_urls_df = conflict,
        fold_rules = fold_rules(duplicates = "first_wins")
      ), "Ambiguous redirect"
    ), "same node")
  })

  it("models a 404 also when dropping a redirect exposes a canonical", {
    canon <- data.frame(from = upper("a"), to = url("c"))
    simulate <- function(target, removed) {
      canon$to <- target
      simulate_changes(
        edges, redirects_df = base, canonicals_df = canon,
        remove_redirects = url("a"), remove_urls = removed
      )
    }
    folded <- attr(simulate(url("c"), NULL), "proposed")
    expect_false(url("a") %in% folded$node_name)
    dead <- simulate(url("a"), upper("a"))
    expect_identical(dead$node_status[dead$node_name == url("a")],
      "removed-dead"
    )
    expect_equal(
      simulate(url("c"), upper("a"))$pagerank_proposed, dead$pagerank_proposed
    )
  })

  it("allows a 404 and reports only new changeset targets", {
    status <- data.frame(url = upper(c("a", "c")), status_code = factor(200))
    result <- simulate_changes(
      edges, redirects_df = base, status_df = status,
      remove_redirects = url("a"), remove_urls = upper("a"),
      redirect_urls_df = data.frame(from = url("b"), to = upper("new")),
      add_links_df = data.frame(from = url("c"), to = url("new")),
      on_unknown_target = "allow"
    )
    expect_identical(attr(result, "manifest")$unknown_targets, upper("new"))
    expect_identical(result$node_status[result$node_name == url("a")],
      "removed-dead"
    )
    proposed <- attr(result, "proposed")
    expect_equal(proposed$page_state[proposed$node_name == url("a")],
      "response_dead"
    )
    expect_equal(attr(proposed, "transition_audit")$dropped$n_status_dead, 1)
  })

  it("removes a crawled redirect only in the proposed bundle model", {
    internal <- data.frame(
      Address = url(c("", "a", "b", "c")),
      `Status Code` = c("200", "301", "200", "200"),
      `Redirect URL` = c("", url("b"), "", ""), check.names = FALSE
    )
    links <- data.frame(
      Type = "Hyperlink", Source = edges$from, Destination = edges$to,
      Follow = "TRUE"
    )
    bundle <- screaming_frog_bundle(internal, links, "all_outlinks")
    result <- simulate_changes_screaming_frog(
      bundle, remove_redirects = upper("a")
    )
    a <- result$node_name == url("a")
    expect_true(is.na(result$pagerank_baseline[a]))
    expect_gt(result$pagerank_proposed[a], 0)
    expect_identical(attr(result, "manifest")$redirects_removed, upper("a"))
    expect_warning(
      simulate_changes_screaming_frog(
        bundle, apply_redirects = FALSE, remove_redirects = url("a")
      ), "no matching baseline redirect"
    )
  })
})

describe("redirects that a preset sets", {
  edges <- data.frame(from = c("A", "B", "C", "A"), to = c("B", "C", "A", "C"))
  redirects <- data.frame(from = "C", to = "B")
  change <- function(...) {
    simulate_changes(edges,
      preset = list(redirects_df = redirects), clean_urls = FALSE, ...
    )
  }
  folded <- pagerank(edges, redirects, clean_urls = FALSE)$pagerank
  plain <- pagerank(edges, clean_urls = FALSE)$pagerank

  it("count in both models, so that no change shows none", {
    result <- change()
    expect_identical(result$pagerank_baseline, folded)
    expect_identical(result$delta, c(0, 0))
  })

  it("can be removed, or turned off for both models", {
    result <- change(remove_redirects = "C")
    result <- result[order(result$node_name), ]
    expect_identical(result$pagerank_baseline, c(folded, NA))
    expect_identical(result$pagerank_proposed, plain)
    result <- change(redirects_df = NULL)
    expect_setequal(result$pagerank_baseline, plain)
    expect_identical(result$delta, c(0, 0, 0))
  })
})
