describe("simulate_changes missing sources", {
  url <- function(path) paste0("https://example.com/", path)
  edges <- data.frame(from = url(c("a", "b")), to = url(c("b", "c")))

  it("warns once with the first spelling per missing key and keeps requests", {
    removed <- c(NA, "https://EXAMPLE.com/x", url("x"), url("x"))
    redirects <- data.frame(from = url(c("y", "y/", "z")), to = url("a"))
    redirects$to[3] <- NA
    expect_warning(
      result <- simulate_changes(
        edges, remove_urls = removed, redirect_urls_df = redirects,
        preset = list(rurl_params = list(trailing_slash_handling = "strip")),
        on_unknown_target = "allow"
      ),
      paste0(
        "no matching node for `remove_urls`: https://EXAMPLE.com/x",
        " and `redirect_urls_df`: https://example.com/y[.]$"
      )
    )
    expect_identical(attr(result, "manifest")$urls_removed, removed[2:3])
    expect_identical(attr(result, "manifest")$redirects_applied, redirects[1, ])
    expect_true(all(result$delta == 0))
    expect_true(all(result$node_status == "normal"))
  })

  it("recognizes added endpoints, redirect chains and baseline overrides", {
    expect_no_warning(
      result <- simulate_changes(
        edges,
        redirects_df = data.frame(from = url("old"), to = url("c")),
        add_links_df = data.frame(from = url("new"), to = url("dead")),
        redirect_urls_df = data.frame(
          from = url(c("old", "new", "middle", "b", "next")),
          to = url(c("a", "a", "next", "middle", "c"))
        ),
        remove_urls = "https://EXAMPLE.com/dead",
        on_unknown_target = "allow"
      )
    )
    expect_identical(attr(result, "manifest")$redirects_overrode, url("old"))
    dead <- result$node_name == url("dead")
    expect_equal(result$node_status[dead], "removed-dead")
  })

  it("matches custom columns before folding, even for an intermediate URL", {
    expect_no_warning(
      simulate_changes(
        data.frame(src = edges$from, dst = edges$to),
        edge_from_col = "src", edge_to_col = "dst",
        redirect_from_col = "old", redirect_to_col = "new",
        redirects_df = data.frame(
          old = url(c("b", "mid")), new = url(c("mid", "a"))
        ),
        redirect_urls_df = data.frame(
          old = "https://EXAMPLE.com/mid", new = url("c")
        )
      )
    )
  })

  it("recognizes redirects that forward prior weight or canonical links", {
    expect_no_warning(
      simulate_changes(
        edges,
        prior_df = data.frame(page = url(c("a", "old")), weight = c(1, 2)),
        prior_url_col = "page", prior_verbose = FALSE,
        canonicals_df = data.frame(from = url("b"), to = url("mid")),
        redirect_urls_df = data.frame(
          from = url(c("mid", "old")), to = url(c("c", "a"))
        )
      )
    )
  })

  it("recognizes a folded removal before output projection", {
    expect_no_warning(
      result <- simulate_changes(
        edges, redirects_df = data.frame(from = url("b"), to = url("x")),
        remove_urls = url("x"), vids = url("a")
      )
    )
    expect_identical(result$node_name, url("a"))
    audit <- attr(attr(result, "proposed"), "transition_audit")
    expect_equal(audit$dropped$n_status_dead, 1L)
  })

  it("ignores incomplete and self-referencing fold inputs", {
    ignored <- data.frame(from = c(NA, url("x")), to = url("x"))
    expect_warning(
      simulate_changes(
        edges, redirects_df = ignored, canonicals_df = ignored,
        redirect_urls_df = data.frame(from = url("x"), to = url("a"))
      ),
      "`redirect_urls_df`.*example.com/x"
    )
  })

  it("does not count an orphaned or discarded fold target as a node", {
    expect_warning(
      simulate_changes(
        edges,
        redirects_df = data.frame(
          from = url(c("b", "b", "orphan")), to = url(c("c", "x", "x"))
        ),
        duplicate_from_policy = "first_wins",
        redirect_urls_df = data.frame(from = url("x"), to = url("a"))
      ),
      "`redirect_urls_df`.*example.com/x"
    )
  })

  it("honors explicit NULL arguments that disable preset tables", {
    expect_warning(
      simulate_changes(
        edges, prior_df = NULL, canonicals_df = NULL,
        preset = list(
          prior_df = data.frame(url = url("x"), weight = 1),
          canonicals_df = data.frame(from = url("b"), to = url("x"))
        ),
        redirect_urls_df = data.frame(from = url("x"), to = url("a"))
      ),
      "`redirect_urls_df`.*example.com/x"
    )
  })
})
