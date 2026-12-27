describe("simulate_changes basic functionality", {
  # Shared test graph: A -> B -> C -> A (triangle)
  base_edges <- data.frame(
    from = c("A", "B", "C"),
    to = c("B", "C", "A")
  )

  it("returns a comparison data frame with node_status", {
    result <- simulate_changes(
      base_edges,
      clean_urls = FALSE
    )
    expect_s3_class(result, "data.frame")
    expect_false(is.null(attr(result, "summary")))
    expect_true("node_status" %in% names(result))
    expect_true(all(result$node_status == "normal"))
  })

  it("with no changes, baseline and proposed are identical", {
    result <- simulate_changes(
      base_edges,
      clean_urls = FALSE
    )
    # All deltas should be 0
    expect_true(all(result$delta == 0))
    s <- attr(result, "summary")
    expect_equal(s$mean_abs_delta, 0)
    expect_equal(s$nodes_gained, 0)
    expect_equal(s$nodes_lost, 0)
  })

  it("attaches the full proposed pagerank() result", {
    result <- simulate_changes(
      base_edges,
      clean_urls = FALSE
    )
    proposed <- attr(result, "proposed")
    expect_s3_class(proposed, "data.frame")
    expect_true("node_name" %in% names(proposed))
    expect_false(is.null(attr(proposed, "transition_audit")))
  })

  it("attaches a change manifest", {
    result <- simulate_changes(
      base_edges,
      clean_urls = FALSE
    )
    m <- attr(result, "manifest")
    expect_type(m, "list")
    expect_equal(m$links_added, 0L)
    expect_equal(m$links_removed, 0L)
    expect_length(m$unknown_targets, 0)
  })
})

describe("simulate_changes adding links", {
  base_edges <- data.frame(
    from = c("A", "B", "C"),
    to = c("B", "C", "A")
  )

  it("adding a link to a page increases its PR", {
    # Add A -> C (A now links to both B and C)
    add <- data.frame(from = "A", to = "C")
    result <- simulate_changes(
      base_edges,
      add_links_df = add,
      clean_urls = FALSE
    )
    c_row <- result[result$node_name == "C", ]
    # C should gain PR (gets a direct link from A now)
    expect_gt(c_row$delta, 0)
    expect_equal(attr(result, "manifest")$links_added, 1L)
  })

  it("adding a new node warns and flags it new-target", {
    add <- data.frame(from = "A", to = "NewPage")
    expect_warning(
      result <- simulate_changes(
        base_edges,
        add_links_df = add,
        clean_urls = FALSE
      ),
      "NewPage"
    )
    s <- attr(result, "summary")
    expect_gt(s$nodes_gained, 0)
    expect_true("NewPage" %in% result$node_name)
    new_row <- result[result$node_name == "NewPage", ]
    expect_equal(new_row$node_status, "new-target")
    expect_true("NewPage" %in% attr(result, "manifest")$unknown_targets)
  })

  it("keeps a weighted edge schema when adding links", {
    weighted <- data.frame(
      from = c("A", "B", "C"),
      to = c("B", "C", "A"),
      weight = c(1, 1, 1)
    )
    # The added link supplies its own weight; the schema (weight column) must
    # survive the bind so pagerank(weight_col=) still finds it. Existing node
    # C, so no unknown-target warning.
    add <- data.frame(from = "A", to = "C", weight = 2)
    result <- simulate_changes(
      weighted,
      add_links_df = add,
      weight_col = "weight",
      clean_urls = FALSE
    )
    at <- match(c("A", "B", "C"), result$node_name)
    expect_equal(result$pagerank_proposed[at],
                 c(0.410123555202, 0.166201673974, 0.423674770825))
  })
})

describe("simulate_changes removing links", {
  base_edges <- data.frame(
    from = c("A", "A", "B", "C"),
    to = c("B", "C", "C", "A")
  )

  it("removing a link reduces PR for the target page", {
    # Remove A -> C
    remove <- data.frame(from = "A", to = "C")
    result <- simulate_changes(
      base_edges,
      remove_links_df = remove,
      clean_urls = FALSE
    )
    c_row <- result[result$node_name == "C", ]
    # C loses a direct link from A, so its PR should decrease
    expect_lt(c_row$delta, 0)
    expect_equal(attr(result, "manifest")$links_removed, 1L)
  })
})

describe("simulate_changes redirect_urls_df (retire semantics)", {
  it("retires the source: it disappears from the proposed set", {
    # B -> A, A -> X, Z -> C. Retire A -> C.
    edges <- data.frame(
      from = c("B", "A", "Z"),
      to = c("A", "X", "C")
    )
    redir <- data.frame(from = "A", to = "C")
    result <- simulate_changes(
      edges,
      redirect_urls_df = redir,
      clean_urls = FALSE,
      drop_isolates_flag = TRUE
    )
    a_row <- result[result$node_name == "A", ]
    # A is folded into C: present in baseline, absent (NA) in proposed.
    expect_true(is.na(a_row$pagerank_proposed))
    # C inherits A's inbound authority -> it gains.
    c_row <- result[result$node_name == "C", ]
    expect_gt(c_row$delta, 0)
  })

  it("strips the source's outedges (retire, not move)", {
    # The bug: folding a live source relabels its outlink A->X to C->X, so the
    # target would inherit the source's outlinks. Retire must strip them.
    edges <- data.frame(
      from = c("B", "A", "Z"),
      to = c("A", "X", "C")
    )
    redir <- data.frame(from = "A", to = "C")
    result <- simulate_changes(
      edges,
      redirect_urls_df = redir,
      clean_urls = FALSE,
      drop_isolates_flag = TRUE
    )
    # X's only inbound was A->X. With retire, that edge is stripped and C does
    # NOT inherit it, so X has no inbound/outbound and drops out (NA proposed).
    x_row <- result[result$node_name == "X", ]
    expect_true(is.na(x_row$pagerank_proposed))
  })

  it("passes inbound authority through at 100% (no redirect decay)", {
    # Pure relabel: retire A -> C where A has no outlinks. C should end up with
    # exactly the mass A held (same graph, one node renamed).
    edges <- data.frame(
      from = c("H", "H", "P"),
      to = c("A", "P", "H")
    )
    redir <- data.frame(from = "A", to = "C")
    result <- simulate_changes(
      edges,
      redirect_urls_df = redir,
      on_unknown_target = "allow", # C is a fresh node; relabel, not a warning
      clean_urls = FALSE
    )
    a_base <- result[result$node_name == "A", "pagerank_baseline"]
    c_prop <- result[result$node_name == "C", "pagerank_proposed"]
    # A was a pure sink (no outlinks); relabeling A -> C conserves its score.
    expect_equal(c_prop, a_base, tolerance = 1e-6)
  })

  it("overrides a prior baseline redirect and records it in the manifest", {
    # Baseline redirect A -> B; changeset repoints A -> C.
    edges <- data.frame(
      from = c("X", "W", "V"),
      to = c("A", "B", "C")
    )
    baseline_redir <- data.frame(from = "A", to = "B")
    change <- data.frame(from = "A", to = "C")
    result <- simulate_changes(
      edges,
      redirects_df = baseline_redir,
      redirect_urls_df = change,
      clean_urls = FALSE
    )
    # In baseline X -> A folds to B; in proposed it folds to C instead.
    c_row <- result[result$node_name == "C", ]
    b_row <- result[result$node_name == "B", ]
    expect_gt(c_row$delta, 0) # C gains X's authority
    expect_lt(b_row$delta, 0) # B loses it
    expect_true("A" %in% attr(result, "manifest")$redirects_overrode)
  })
})

describe("simulate_changes on_unknown_target", {
  base_edges <- data.frame(from = c("A", "B"), to = c("B", "A"))

  it("warns by default on an unknown redirect target", {
    redir <- data.frame(from = "A", to = "BrandNew")
    expect_warning(
      simulate_changes(
        base_edges,
        redirect_urls_df = redir,
        clean_urls = FALSE
      ),
      "BrandNew"
    )
  })

  it("errors when on_unknown_target = 'error'", {
    redir <- data.frame(from = "A", to = "BrandNew")
    expect_error(
      simulate_changes(
        base_edges,
        redirect_urls_df = redir,
        on_unknown_target = "error",
        clean_urls = FALSE
      ),
      "BrandNew"
    )
  })

  it("is silent when on_unknown_target = 'allow'", {
    redir <- data.frame(from = "A", to = "BrandNew")
    expect_no_warning(
      simulate_changes(
        base_edges,
        redirect_urls_df = redir,
        on_unknown_target = "allow",
        clean_urls = FALSE
      )
    )
  })
})

describe("simulate_changes validation", {
  edges <- data.frame(from = "A", to = "B")

  it("errors on non-dataframe edge_list_df", {
    expect_error(simulate_changes("bad"), "data frame")
  })

  it("errors on non-dataframe add_links_df", {
    expect_error(
      simulate_changes(edges, add_links_df = "bad"),
      "data frame"
    )
  })

  it("errors on non-dataframe remove_links_df", {
    expect_error(
      simulate_changes(edges, remove_links_df = 42),
      "data frame"
    )
  })

  it("errors on non-dataframe redirect_urls_df", {
    expect_error(
      simulate_changes(edges, redirect_urls_df = "bad"),
      "data frame"
    )
  })

  it("errors on non-dataframe redirects_df", {
    expect_error(
      simulate_changes(edges, redirects_df = "bad"),
      "data frame"
    )
  })

  it("errors when add_links_df is missing required columns", {
    bad_add <- data.frame(x = "A", y = "B")
    expect_error(
      simulate_changes(edges, add_links_df = bad_add),
      "columns"
    )
  })

  it("errors when redirect_urls_df is missing required columns", {
    bad <- data.frame(x = "A", y = "B")
    expect_error(
      simulate_changes(edges, redirect_urls_df = bad),
      "columns"
    )
  })

  it("errors on a duplicate source with distinct targets (strict)", {
    dup <- data.frame(from = c("A", "A"), to = c("B", "C"))
    expect_error(
      simulate_changes(edges, redirect_urls_df = dup),
      "multiple distinct targets"
    )
  })

  it("allows an exact-duplicate redirect row", {
    dup <- data.frame(from = c("A", "A"), to = c("B", "B"))
    # A -> B twice is not a conflict; B is a known node so no unknown warning.
    result <- simulate_changes(
      edges,
      redirect_urls_df = dup,
      clean_urls = FALSE
    )
    expect_s3_class(result, "data.frame")
  })

  it("rejects the removed add_redirects_df argument with guidance", {
    gone <- data.frame(from = "A", to = "B")
    expect_error(
      simulate_changes(edges, add_redirects_df = gone),
      "redirect_urls_df"
    )
  })
})

describe("simulate_changes passthrough args", {
  base_edges <- data.frame(
    from = c("A", "B"), to = c("B", "A")
  )

  it("passes ... to pagerank()", {
    result <- simulate_changes(
      base_edges[1, ], clean_urls = FALSE, damping = 0.5
    )
    at <- match(c("A", "B"), result$node_name)
    expect_equal(result$pagerank_baseline[at], c(0.4, 0.6))
    expect_equal(result$pagerank_proposed[at], c(0.4, 0.6))
  })

  it("uses custom labels", {
    result <- simulate_changes(base_edges,
      clean_urls = FALSE,
      label_baseline = "before",
      label_proposed = "after"
    )
    expect_true("pagerank_before" %in% names(result))
    expect_true("pagerank_after" %in% names(result))
  })
})

describe("simulate_changes remove_urls (404 / evaporate)", {
  # A -> B -> C -> A triangle; plus D -> B so B has two inbound sources.
  base_edges <- data.frame(
    from = c("A", "B", "C", "D"),
    to = c("B", "C", "A", "B")
  )

  it("flags a removed URL removed-dead and keeps it in the output", {
    result <- simulate_changes(
      base_edges,
      remove_urls = "B",
      clean_urls = FALSE
    )
    expect_true("B" %in% result$node_name)
    b_row <- result[result$node_name == "B", ]
    expect_equal(b_row$node_status, "removed-dead")
    # Every other surviving node stays normal.
    others <- result[result$node_name != "B", ]
    expect_true(all(others$node_status == "normal"))
  })

  it("drops the removed page's outlinks so its target loses authority", {
    result <- simulate_changes(
      base_edges,
      remove_urls = "B",
      clean_urls = FALSE
    )
    # C's only inbound was B -> C, now stripped: C must lose PageRank.
    c_row <- result[result$node_name == "C", ]
    expect_lt(c_row$delta, 0)
  })

  it("evaporates absorbed mass to the waste sink (not dangle, not self-loop)", {
    result <- simulate_changes(
      base_edges,
      remove_urls = "B",
      clean_urls = FALSE
    )
    audit <- attr(attr(result, "proposed"), "transition_audit")
    expect_true(audit$config$has_status)
    expect_gte(audit$dropped$n_status_dead, 1L)
    # Mass parked on the sink is the evaporation signature.
    expect_gt(audit$mass$sink, 0)
  })

  it("records removed URLs in the manifest", {
    result <- simulate_changes(
      base_edges,
      remove_urls = c("B", "B"),
      clean_urls = FALSE
    )
    expect_equal(attr(result, "manifest")$urls_removed, "B")
  })

  it("treats an unknown removed URL as a no-op but still records it", {
    expect_warning(
      result <- simulate_changes(
        base_edges,
        remove_urls = "Ghost",
        clean_urls = FALSE
      ),
      "`remove_urls`.*Ghost"
    )
    expect_false("Ghost" %in% result$node_name)
    expect_true(all(result$node_status == "normal"))
    expect_true("Ghost" %in% attr(result, "manifest")$urls_removed)
  })

  it("errors when a URL is both removed and redirected", {
    redir <- data.frame(from = "B", to = "C")
    expect_error(
      simulate_changes(
        base_edges,
        remove_urls = "B",
        redirect_urls_df = redir,
        clean_urls = FALSE
      ),
      "both `remove_urls` and `redirect_urls_df`"
    )
  })

  it("errors on a non-character remove_urls", {
    expect_error(
      simulate_changes(
        base_edges,
        remove_urls = 42,
        clean_urls = FALSE
      ),
      "must be a character vector"
    )
  })

  it("composes with a redirect on a different URL", {
    # Retire A behind a redirect to C, and 404 B, in one changeset.
    redir <- data.frame(from = "A", to = "C")
    result <- simulate_changes(
      base_edges,
      redirect_urls_df = redir,
      remove_urls = "B",
      clean_urls = FALSE
    )
    b_row <- result[result$node_name == "B", ]
    expect_equal(b_row$node_status, "removed-dead")
    # A was folded into C by the redirect: it leaves the proposed set.
    a_row <- result[result$node_name == "A", ]
    expect_true(is.na(a_row[["pagerank_proposed"]]))
    m <- attr(result, "manifest")
    expect_equal(m$urls_removed, "B")
    expect_equal(nrow(m$redirects_applied), 1L)
  })

  it("forces removal even on top of a supplied status_df", {
    # B is live (200) in the crawl status; remove_urls must override to 404.
    status <- data.frame(
      url = c("A", "B", "C", "D"),
      status_code = c(200L, 200L, 200L, 200L)
    )
    result <- simulate_changes(
      base_edges,
      remove_urls = "B",
      status_df = status,
      clean_urls = FALSE
    )
    b_row <- result[result$node_name == "B", ]
    expect_equal(b_row$node_status, "removed-dead")
    audit <- attr(attr(result, "proposed"), "transition_audit")
    # Exactly B flips dead; A/C/D keep their supplied 200s.
    expect_equal(audit$dropped$n_status_dead, 1L)
  })

  it("counts only real links when the change retires every one (#64)", {
    for (add in list(NULL, data.frame(from = "b", to = "c"))) {
      result <- simulate_changes(
        data.frame(from = "a", to = c("b", "c")),
        redirect_urls_df = data.frame(from = "a", to = "b"),
        add_links_df = add,
        remove_links_df = data.frame(from = "a", to = "b"),
        clean_urls = FALSE
      )
      audit <- attr(attr(result, "proposed"), "transition_audit")
      n <- if (is.null(add)) 0L else 1L
      expect_equal(audit$counts$n_input_rows, n)
      expect_equal(audit$dropped$n_rows_na, 0L)
      expect_equal(audit$dropped$n_rows_collapsed, 0L)
    }
  })

  it("keeps the type of a column when no crawled link is left (#64)", {
    for (retired in list(NULL, data.frame(from = "a", to = "b"))) {
      result <- simulate_changes(
        data.frame(from = "a", to = c("b", "c"), pos = 1:2),
        redirect_urls_df = data.frame(from = "a", to = "b"),
        add_links_df = data.frame(from = "b", to = "c"),
        remove_links_df = retired,
        clean_urls = FALSE, link_weights = link_weights(position_col = "pos")
      )
      proposed <- attr(result, "proposed")
      expect_equal(
        proposed$pagerank, pagerank(
          data.frame(from = "b", to = "c"), clean_urls = FALSE
        )$pagerank
      )
    }
  })

  it("adds a link to a table with a list column", {
    links <- data.frame(from = c("p", "q"), to = c("q", "x"))
    added <- data.frame(from = "x", to = "p")
    plain <- simulate_changes(links, add_links_df = added, clean_urls = FALSE)
    links$notes <- list("one", 2:3)
    result <- simulate_changes(links, add_links_df = added, clean_urls = FALSE)
    expect_equal(result$pagerank_proposed, plain$pagerank_proposed)
  })

  it("binds an abbreviated status argument for removals", {
    status <- data.frame(url = c("B", "C"), status_code = c(200L, 503L))
    exact <- simulate_changes(
      base_edges, remove_urls = "B", clean_urls = FALSE, status_df = status
    )
    proposed <- attr(exact, "proposed")
    expect_setequal(
      proposed$node_name[proposed$page_state == "response_dead"], c("B", "C")
    )
    abbreviated <- simulate_changes(
      base_edges, remove_urls = "B", clean_urls = FALSE, status_d = status
    )
    expect_identical(abbreviated, exact)
  })

  it("uses preset status settings unless explicitly overridden", {
    status <- data.frame(url = "C", status_code = 503L)
    result <- simulate_changes(
      base_edges, remove_urls = "B", clean_urls = FALSE,
      preset = list(status_df = status)
    )
    proposed <- attr(result, "proposed")
    expect_setequal(
      proposed$node_name[proposed$page_state == "response_dead"], c("B", "C")
    )

    live <- data.frame(url = "C", status_code = 200L)
    overridden <- simulate_changes(
      base_edges, remove_urls = "B", clean_urls = FALSE,
      preset = list(status_df = live), status_d = status
    )
    expect_identical(overridden, result)
  })

  it("leaves an ambiguous argument for pagerank to reject", {
    expect_error(
      simulate_changes(base_edges, remove_urls = "B", nofollow = "u"),
      "matches multiple formal arguments"
    )
  })
})

# --- Standalone reproduction ------------------------------------------------
# For each changeset the after graph is built by hand and scored with its own
# pagerank() call. simulate_changes() must agree with the two standalone runs
# by URL (never by row), with URL cleaning on and off.

sim_u <- function(path) paste0("https://example.com/", path)

# The same URLs with the host upper-cased: cleaning folds them onto sim_u().
sim_shout <- function(path) paste0("https://EXAMPLE.com/", path)

sim_url_edges <- function() {
  data.frame(
    from = sim_u(c("", "", "a", "b", "c", "d")),
    to = sim_u(c("a", "b", "b", "c", "", "b"))
  )
}

sim_standalone <- function(edges, clean, ...) {
  pagerank(
    edges,
    clean_urls = clean,
    ...
  )
}

sim_run <- function(clean, ...) {
  simulate_changes(
    sim_url_edges(),
    ...,
    clean_urls = clean
  )
}

sim_scores <- function(pr, ids) {
  unname(stats::setNames(pr$pagerank, pr$node_name)[ids])
}

sim_ranks <- function(pr, ids) {
  unname(stats::setNames(.score_rank(pr$pagerank), pr$node_name)[ids])
}

expect_standalone_match <- function(result, before, after) {
  ids <- result$node_name
  expect_setequal(ids, union(before$node_name, after$node_name))
  base <- sim_scores(before, ids)
  prop <- sim_scores(after, ids)
  expect_equal(result$pagerank_baseline, base, tolerance = 1e-12)
  expect_equal(result$pagerank_proposed, prop, tolerance = 1e-12)
  expect_equal(result$delta, prop - base, tolerance = 1e-12)
  pct <- ifelse(is.na(base) | base == 0, NA_real_, (prop - base) / base * 100)
  expect_equal(result$pct_change, pct, tolerance = 1e-12)
  expect_identical(result$rank_baseline, sim_ranks(before, ids))
  expect_identical(result$rank_proposed, sim_ranks(after, ids))
  expect_identical(
    result$rank_delta,
    sim_ranks(before, ids) - sim_ranks(after, ids)
  )
  expect_identical(attr(result, "proposed"), after)
}

expect_mass_closes <- function(pr) {
  m <- attr(pr, "transition_audit")$mass
  expect_equal(m$reported, sum(pr$pagerank), tolerance = 1e-12)
  expect_equal(
    sum(pr$pagerank) + m$sink + m$leaked + m$hidden, 1,
    tolerance = 1e-12
  )
}

describe("simulate_changes reproduces standalone pagerank() runs", {
  for (clean in c(TRUE, FALSE)) {
    lab <- paste0(" (clean = ", clean, ")")

    it(paste0("no-op", lab), {
      result <- sim_run(clean)
      before <- sim_standalone(sim_url_edges(), clean)
      expect_standalone_match(result, before, before)
      expect_true(all(result$delta == 0))
      expect_true(all(result$node_status == "normal"))
      expect_mass_closes(before)
    })

    it(paste0("adds a link", lab), {
      add <- data.frame(from = sim_u("c"), to = sim_u("a"))
      result <- sim_run(clean, add_links_df = add)
      before <- sim_standalone(sim_url_edges(), clean)
      after_edges <- data.frame(
        from = sim_u(c("", "", "a", "b", "c", "d", "c")),
        to = sim_u(c("a", "b", "b", "c", "", "b", "a"))
      )
      after <- sim_standalone(after_edges, clean)
      expect_standalone_match(result, before, after)
      expect_gt(result$delta[result$node_name == sim_u("a")], 0)
      expect_equal(attr(result, "manifest")$links_added, 1L)
      expect_mass_closes(after)
    })

    it(paste0("removes a link", lab), {
      rm_df <- data.frame(from = sim_u(""), to = sim_u("b"))
      result <- sim_run(clean, remove_links_df = rm_df)
      before <- sim_standalone(sim_url_edges(), clean)
      after_edges <- data.frame(
        from = sim_u(c("", "a", "b", "c", "d")),
        to = sim_u(c("a", "b", "c", "", "b"))
      )
      after <- sim_standalone(after_edges, clean)
      expect_standalone_match(result, before, after)
      expect_lt(result$delta[result$node_name == sim_u("b")], 0)
      expect_mass_closes(after)
    })

    it(paste0("retires a URL behind a redirect", lab), {
      redir <- data.frame(from = sim_u("a"), to = sim_u("b"))
      result <- sim_run(clean, redirect_urls_df = redir)
      before <- sim_standalone(sim_url_edges(), clean)
      # Retire: a's own outlink is stripped, then a folds onto b.
      after_edges <- data.frame(
        from = sim_u(c("", "", "b", "c", "d")),
        to = sim_u(c("a", "b", "c", "", "b"))
      )
      after <- sim_standalone(after_edges, clean, redirects_df = redir)
      expect_standalone_match(result, before, after)
      a_row <- result[result$node_name == sim_u("a"), ]
      expect_true(is.na(a_row$pagerank_proposed))
      expect_true(is.na(a_row$rank_proposed))
      expect_equal(a_row$node_status, "gone")
      expect_equal(attr(result, "summary")$nodes_lost, 1L)
      expect_equal(attr(result, "summary")$nodes_gained, 0L)
      expect_mass_closes(after)
    })

    it(paste0("overrides a baseline redirect", lab), {
      base_redir <- data.frame(from = sim_u("d"), to = sim_u("c"))
      redir <- data.frame(from = sim_u("d"), to = sim_u(""))
      result <- simulate_changes(
        sim_url_edges(),
        redirects_df = base_redir,
        redirect_urls_df = redir,
        clean_urls = clean
      )
      before <- sim_standalone(
        sim_url_edges(), clean,
        redirects_df = base_redir
      )
      after_edges <- data.frame(
        from = sim_u(c("", "", "a", "b", "c")),
        to = sim_u(c("a", "b", "b", "c", ""))
      )
      after <- sim_standalone(after_edges, clean, redirects_df = redir)
      expect_standalone_match(result, before, after)
      expect_equal(attr(result, "manifest")$redirects_overrode, sim_u("d"))
      expect_mass_closes(before)
      expect_mass_closes(after)
    })

    it(paste0("removes a URL (404)", lab), {
      result <- sim_run(clean, remove_urls = sim_u("b"))
      before <- sim_standalone(sim_url_edges(), clean)
      after <- sim_standalone(
        sim_url_edges(), clean,
        status_df = data.frame(url = sim_u("b"), status_code = 404L)
      )
      expect_standalone_match(result, before, after)
      b_row <- result[result$node_name == sim_u("b"), ]
      expect_equal(b_row$node_status, "removed-dead")
      expect_true(all(
        result$node_status[result$node_name != sim_u("b")] == "normal"
      ))
      proposed <- attr(result, "proposed")
      audit <- attr(proposed, "transition_audit")
      expect_equal(audit$dropped$n_status_dead, 1L)
      expect_equal(
        proposed$wasted_mass[proposed$node_name == sim_u("b")],
        audit$mass$sink,
        tolerance = 1e-12
      )
      expect_gt(audit$mass$sink, 0)
      expect_mass_closes(after)
    })

    it(paste0("adds a node (new-target)", lab), {
      add <- data.frame(from = sim_u("c"), to = sim_u("new"))
      expect_warning(
        result <- sim_run(clean, add_links_df = add),
        "modeled as new nodes.*example.com/new"
      )
      before <- sim_standalone(sim_url_edges(), clean)
      after <- sim_standalone(rbind(sim_url_edges(), add), clean)
      expect_standalone_match(result, before, after)
      new_row <- result[result$node_name == sim_u("new"), ]
      expect_true(is.na(new_row$pagerank_baseline))
      expect_true(is.na(new_row$rank_baseline))
      expect_equal(new_row$node_status, "new-target")
      expect_equal(attr(result, "summary")$nodes_gained, 1L)
      expect_equal(attr(result, "manifest")$unknown_targets, sim_u("new"))
      expect_error(
        sim_run(clean, add_links_df = add, on_unknown_target = "error"),
        "example.com/new"
      )
      expect_silent(
        quiet <- sim_run(clean, add_links_df = add, on_unknown_target = "allow")
      )
      expect_identical(quiet$pagerank_proposed, result$pagerank_proposed)
    })
  }
})

describe("simulate_changes edge inputs", {
  it("treats a zero-row add_links_df as a no-op", {
    add <- data.frame(from = character(0), to = character(0))
    result <- sim_run(TRUE, add_links_df = add)
    before <- sim_standalone(sim_url_edges(), TRUE)
    expect_standalone_match(result, before, before)
    expect_equal(attr(result, "manifest")$links_added, 0L)
  })

  it("drops NA from remove_urls", {
    result <- sim_run(TRUE, remove_urls = c(NA, sim_u("b")))
    expected <- sim_run(TRUE, remove_urls = sim_u("b"))
    expect_identical(result, expected)
  })

  it("accepts factor columns in the changeset", {
    add <- data.frame(
      from = factor(sim_u("c")), to = factor(sim_u("a"))
    )
    rm_df <- data.frame(
      from = factor(sim_u("")), to = factor(sim_u("b"))
    )
    result <- sim_run(TRUE, add_links_df = add, remove_links_df = rm_df)
    expected <- sim_run(
      TRUE,
      add_links_df = data.frame(from = sim_u("c"), to = sim_u("a")),
      remove_links_df = data.frame(from = sim_u(""), to = sim_u("b"))
    )
    expect_equal(result, expected, tolerance = 1e-12)
  })

  it("scores a non-ASCII URL as its own node", {
    add <- data.frame(from = sim_u("c"), to = sim_u("café"))
    result <- sim_run(TRUE, add_links_df = add, on_unknown_target = "allow")
    before <- sim_standalone(sim_url_edges(), TRUE)
    after <- sim_standalone(rbind(sim_url_edges(), add), TRUE)
    expect_standalone_match(result, before, after)
    expect_true(sim_u("café") %in% result$node_name)
  })

  it("counts requested link rows in the manifest, not matched edges", {
    rm_df <- data.frame(
      from = sim_u(c("", "ghost")), to = sim_u(c("b", "a"))
    )
    expect_warning(
      result <- sim_run(TRUE, remove_links_df = rm_df),
      "matching link for `remove_links_df`: https://example.com/ghost -> "
    )
    expect_equal(attr(result, "manifest")$links_removed, 2L)
  })

  it("surfaces a solver failure rather than an all-NA comparison", {
    seen <- new.env()
    seen$w <- character(0)
    result <- withCallingHandlers(
      sim_run(TRUE, vids = "missing"),
      warning = function(w) {
        seen$w <- c(seen$w, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    # One warning per model: both pagerank() calls fail and say so.
    expect_length(seen$w, 2L)
    failed <- grepl("page_rank computation failed", seen$w, fixed = TRUE)
    expect_true(all(failed))
    expect_identical(nrow(result), 0L)
    expect_equal(attr(result, "summary")$nodes_gained, 0L)
  })
})

describe("simulate_changes changeset identity under URL cleaning", {
  # pagerank() scores cleaned URLs, so the changeset is matched on the same
  # keys: a spelling that cleaning folds (here the host's case) still applies.
  before <- sim_standalone(sim_url_edges(), TRUE)

  it("removes a URL spelled differently from its cleaned key", {
    result <- sim_run(TRUE, remove_urls = sim_shout("b"))
    after <- sim_standalone(
      sim_url_edges(), TRUE,
      status_df = data.frame(url = sim_u("b"), status_code = 404L)
    )
    expect_standalone_match(result, before, after)
    b_row <- result[result$node_name == sim_u("b"), ]
    expect_equal(b_row$node_status, "removed-dead")
    # The manifest keeps the caller's spelling.
    expect_equal(attr(result, "manifest")$urls_removed, sim_shout("b"))
  })

  it("removes a link spelled differently", {
    rm_df <- data.frame(from = sim_shout(""), to = sim_u("b"))
    result <- sim_run(TRUE, remove_links_df = rm_df)
    after_edges <- data.frame(
      from = sim_u(c("", "a", "b", "c", "d")),
      to = sim_u(c("a", "b", "c", "", "b"))
    )
    expect_standalone_match(result, before, sim_standalone(after_edges, TRUE))
  })

  it("retires a source spelled differently", {
    redir <- data.frame(from = sim_shout("a"), to = sim_u("b"))
    result <- sim_run(TRUE, redirect_urls_df = redir)
    after_edges <- data.frame(
      from = sim_u(c("", "", "b", "c", "d")),
      to = sim_u(c("a", "b", "c", "", "b"))
    )
    after <- sim_standalone(after_edges, TRUE, redirects_df = redir)
    expect_standalone_match(result, before, after)
  })

  it("overrides a baseline redirect spelled differently", {
    base_redir <- data.frame(from = sim_u("d"), to = sim_u("c"))
    redir <- data.frame(from = sim_shout("d"), to = sim_u(""))
    result <- simulate_changes(
      sim_url_edges(),
      redirects_df = base_redir,
      redirect_urls_df = redir
    )
    expect_equal(attr(result, "manifest")$redirects_overrode, sim_shout("d"))
    after_edges <- data.frame(
      from = sim_u(c("", "", "a", "b", "c")),
      to = sim_u(c("a", "b", "b", "c", ""))
    )
    after <- sim_standalone(after_edges, TRUE, redirects_df = redir)
    expect_identical(attr(result, "proposed"), after)
  })

  it("rejects competing targets for one redirect key under either policy", {
    redir <- data.frame(
      from = c(sim_shout("a"), sim_u("a")), to = sim_u(c("b", "c"))
    )
    for (policy in c("strict", "first_wins")) {
      expect_error(
        simulate_changes(
          sim_url_edges(), redirect_urls_df = redir,
          fold_rules = fold_rules(duplicates = policy)
        ),
        "Ambiguous redirect in `redirect_urls_df`.*example.com/a.*com/b.*com/c"
      )
    }
  })

  it("applies and reports equivalent redirects once in their first spelling", {
    base <- data.frame(from = sim_u("d"), to = sim_u("c"))
    redir <- data.frame(
      from = c(sim_shout("d"), sim_u("d"), sim_u("d")),
      to = c(sim_u("b"), sim_u("b"), sim_shout("b"))
    )
    result <- sim_run(TRUE, redirects_df = base, redirect_urls_df = redir)
    manifest <- attr(result, "manifest")
    expect_identical(manifest$redirects_applied, redir[1, ])
    expect_identical(manifest$redirects_overrode, sim_shout("d"))
    edges <- sim_url_edges()
    after <- pagerank(
      edges[edges$from != sim_u("d"), ], redirects_df = redir[1, ]
    )
    expect_identical(attr(result, "proposed"), after)
  })

  it("ignores missing endpoints when checking and applying redirects", {
    redir <- data.frame(
      from = c(sim_shout("a"), sim_u("a"), NA_character_),
      to = c(NA_character_, sim_u("b"), sim_u("new"))
    )
    result <- sim_run(
      TRUE, redirect_urls_df = redir, on_unknown_target = "error"
    )
    expect_identical(attr(result, "manifest")$redirects_applied, redir[2, ])
    valid <- sim_run(TRUE, redirect_urls_df = redir[2, ])
    expect_identical(attr(result, "proposed"), attr(valid, "proposed"))
  })

  it("keeps a page live with only a self-redirect and a missing target", {
    redir <- data.frame(from = sim_u("a"), to = c(sim_shout("a"), NA))
    expect_warning(
      result <- sim_run(TRUE, redirect_urls_df = redir), "same node"
    )
    expect_identical(nrow(attr(result, "manifest")$redirects_applied), 0L)
    expect_standalone_match(result, before, before)
  })

  it("uses the cleaning switch and profile for the changeset", {
    redir <- data.frame(from = sim_u(c("a", "a/")), to = sim_u(c("b", "c")))
    strip <- list(trailing_slash_handling = "strip")
    expect_error(
      simulate_changes(
        sim_url_edges(), redirect_urls_df = redir,
        preset = list(rurl_params = strip)
      ),
      "Ambiguous redirect in `redirect_urls_df`"
    )
    expect_warning(
      result <- simulate_changes(
        sim_url_edges(), redirect_urls_df = redir,
        rurl_params = strip, clean = FALSE
      ),
      "`redirect_urls_df`.*example.com/a/"
    )
    expect_identical(attr(result, "manifest")$redirects_applied, redir)
  })

  it("ignores a self-redirect before checking the remaining destinations", {
    redir <- data.frame(from = sim_u("a"), to = c(sim_shout("a"), sim_u("b")))
    expect_warning(
      result <- sim_run(TRUE, redirect_urls_df = redir), "same node"
    )
    expect_identical(attr(result, "manifest")$redirects_applied, redir[2, ])
  })

  it("knows a target spelled differently", {
    add <- data.frame(from = sim_u("c"), to = sim_shout("a"))
    expect_no_warning(result <- sim_run(TRUE, add_links_df = add))
    expect_length(attr(result, "manifest")$unknown_targets, 0L)
    after <- sim_standalone(rbind(sim_url_edges(), add), TRUE)
    expect_standalone_match(result, before, after)
    expect_true(all(result$node_status == "normal"))
  })

  it("rejects a removed-and-redirected URL spelled differently", {
    redir <- data.frame(from = sim_u("b"), to = sim_u("c"))
    expect_error(
      sim_run(TRUE, remove_urls = sim_shout("b"), redirect_urls_df = redir),
      "both `remove_urls` and `redirect_urls_df`.*EXAMPLE.com/b"
    )
  })

  it("overrides a supplied live status for a removal spelled differently", {
    status <- data.frame(url = sim_u(c("a", "b")), status_code = 200L)
    result <- sim_run(TRUE, remove_urls = sim_shout("b"), status_df = status)
    audit <- attr(attr(result, "proposed"), "transition_audit")
    expect_equal(audit$dropped$n_status_dead, 1L)
    expect_equal(
      result$node_status[result$node_name == sim_u("b")], "removed-dead"
    )
  })

  it("keeps raw identity when cleaning is off", {
    expect_warning(
      result <- sim_run(FALSE, remove_urls = sim_shout("b")),
      "`remove_urls`.*EXAMPLE.com/b"
    )
    expect_true(all(result$delta == 0))
    expect_true(all(result$node_status == "normal"))
  })

  it("follows a hand-rolled preset that turns cleaning off", {
    expect_warning(
      result <- simulate_changes(
        sim_url_edges(),
        remove_urls = sim_shout("b"),
        preset = list(clean_urls = FALSE)
      ),
      "`remove_urls`.*EXAMPLE.com/b"
    )
    expect_true(all(result$delta == 0))
  })

  it("keys the changeset through an explicit rurl_params profile", {
    # The default profile keeps a trailing slash; this one strips it.
    strip <- list(trailing_slash_handling = "strip")
    after <- pagerank(
      sim_url_edges(),
      rurl_params = strip,
      status_df = data.frame(url = sim_u("b"), status_code = 404L)
    )
    before_strip <- pagerank(sim_url_edges(), rurl_params = strip)
    for (dots in list(list(rurl_params = strip), list(rurl = strip))) {
      result <- do.call(
        simulate_changes,
        c(list(sim_url_edges(), remove_urls = sim_u("b/")), dots)
      )
      expect_standalone_match(result, before_strip, after)
      expect_equal(
        result$node_status[result$node_name == sim_u("b")], "removed-dead"
      )
    }
  })

  it("reads the cleaning switch spelled as a pagerank() abbreviation", {
    raw_edges <- data.frame(
      from = c(sim_u(c("", "", "a")), sim_shout("b"), sim_u(c("c", "d"))),
      to = c(sim_u("a"), sim_shout("b"), sim_shout("b"), sim_u("c"),
        sim_u(""), sim_shout("b"))
    )
    result <- simulate_changes(
      raw_edges,
      remove_urls = sim_shout("b"), clean = FALSE
    )
    before_raw <- pagerank(raw_edges, clean_urls = FALSE)
    after_raw <- pagerank(
      raw_edges,
      clean_urls = FALSE,
      status_df = data.frame(url = sim_shout("b"), status_code = 404L)
    )
    expect_standalone_match(result, before_raw, after_raw)
    expect_equal(
      result$node_status[result$node_name == sim_shout("b")], "removed-dead"
    )
  })

  it("strips the source matched on the edge list's cleaned key", {
    # The graph is spelled raw; the changeset uses the cleaned spelling.
    shout_edges <- data.frame(
      from = sim_shout(c("", "", "a", "b", "c", "d")),
      to = sim_shout(c("a", "b", "b", "c", "", "b"))
    )
    redir <- data.frame(from = sim_u("a"), to = sim_u("b"))
    result <- simulate_changes(shout_edges, redirect_urls_df = redir)
    after <- pagerank(
      shout_edges[shout_edges$from != sim_shout("a"), ],
      redirects_df = redir
    )
    expect_standalone_match(result, pagerank(shout_edges), after)
  })

  it("knows a link target against the edge list's cleaned keys", {
    shout_edges <- data.frame(
      from = sim_shout(c("", "", "a", "b", "c", "d")),
      to = sim_shout(c("a", "b", "b", "c", "", "b"))
    )
    add <- data.frame(from = sim_u("c"), to = sim_u("a"))
    expect_no_warning(
      result <- simulate_changes(shout_edges, add_links_df = add)
    )
    expect_length(attr(result, "manifest")$unknown_targets, 0L)
  })

  it("knows a redirect target spelled differently", {
    redir <- data.frame(from = sim_u("d"), to = sim_shout("c"))
    expect_no_warning(result <- sim_run(TRUE, redirect_urls_df = redir))
    expect_length(attr(result, "manifest")$unknown_targets, 0L)
  })

  it("reports each unknown node once using its first spelling", {
    redir <- data.frame(from = sim_u("a"), to = sim_shout("new"))
    add <- data.frame(from = sim_u("c"), to = sim_u(c("new", "other")))
    expected <- c(sim_shout("new"), sim_u("other"))
    expect_warning(
      result <- sim_run(TRUE, redirect_urls_df = redir, add_links_df = add),
      paste0("new nodes): ", toString(expected), "."), fixed = TRUE
    )
    expect_identical(attr(result, "manifest")$unknown_targets, expected)
  })

  it("keeps distinct unknown targets when link cleaning is off", {
    add <- data.frame(
      from = sim_u("c"), to = c(sim_shout("new"), sim_u("new"), sim_u("new"))
    )
    result <- sim_run(FALSE, add_links_df = add, on_unknown_target = "allow")
    expect_identical(attr(result, "manifest")$unknown_targets, add$to[1:2])
  })

  it("keys redirects on the raw string when cleaning is off", {
    redir <- data.frame(from = sim_shout("a"), to = sim_u("b"))
    expect_warning(
      result <- sim_run(FALSE, redirect_urls_df = redir),
      "`redirect_urls_df`.*EXAMPLE.com/a"
    )
    # The other spelling is another page: a keeps its links.
    raw <- pagerank(sim_url_edges(), clean_urls = FALSE)
    expect_equal(result$pagerank_baseline, result$pagerank_proposed)
    expect_equal(attr(result, "proposed")$pagerank, raw$pagerank)
  })

  check_removal <- function(raw, keys, params) {
    edges <- data.frame(from = sim_u(""), to = raw)
    cleaned <- do.call(clean_url_columns, c(list(edges), params))
    expect_identical(cleaned$to, keys)
    for (code in c("200", "503")) {
      result <- simulate_changes(
        edges, remove_urls = raw[1],
        status_df = data.frame(url = raw[2], status_code = factor(code)),
        rurl_params = params
      )
      proposed <- attr(result, "proposed")
      expect_setequal(proposed$node_name, c(sim_u(""), keys))
      expect_identical(
        result$node_name[result$node_status == "removed-dead"], keys[1]
      )
      expect_equal(result$node_status[result$node_name == keys[2]], "normal")
      expect_setequal(
        proposed$node_name[proposed$page_state == "response_dead"],
        if (code == "200") keys[1] else keys[1:2]
      )
    }
  }

  it("cleans a synthetic 404 once and preserves a distinct page status", {
    raw <- paste0("https://", c("www.www.", "www."), "example.com/a")
    params <- list(www_handling = "strip")
    if (rurl_strip_www_www() == "https://example.com/") {
      # Both are one page, however often its address is cleaned.
      removed <- simulate_changes(
        data.frame(from = sim_u(""), to = raw), remove_urls = raw[1],
        rurl_params = params
      )
      expect_setequal(removed$node_name, sim_u(c("", "a")))
      expect_identical(
        removed$node_name[removed$node_status == "removed-dead"], sim_u("a")
      )
    } else {
      # A second cleaning would move the 404 onto the other page.
      check_removal(raw, c(raw[2], sim_u("a")), params)
    }
  })

  it("keeps escaped paths distinct by default and follows explicit decode", {
    raw <- sim_u(c("a%252Fb", "a%2Fb", "a/b", "%7E"))
    check_removal(raw, raw, list())

    # Probe rurl independently. 3.1.0 decodes one layer including %25
    # and %2F. Later versions preserve both. Both decode unreserved %7E.
    slash <- rurl::get_clean_url(
      sim_u("x%2Fy"), url_standard = "whatwg", path_encoding = "decode"
    )
    expect_true(slash %in% sim_u(c("x/y", "x%2Fy")))
    paths <- if (slash == sim_u("x/y")) raw[c(2, 3, 3)] else raw[1:3]
    keys <- c(paths, sim_u("~"))
    params <- list(path_encoding = "decode")
    check_removal(raw, keys, params)

    edges <- data.frame(from = sim_u(""), to = raw)
    redirect <- data.frame(from = raw[1], to = raw[4])
    result <- simulate_changes(
      edges, redirect_urls_df = redirect, rurl_params = params,
      on_unknown_target = "error"
    )
    expect_setequal(attr(result, "proposed")$node_name, c(sim_u(""), keys[-1]))
    expect_length(attr(result, "manifest")$unknown_targets, 0L)
  })

  it("replaces a supplied status row in either spelling", {
    status <- data.frame(
      url = c(sim_u("a"), sim_u("b"), sim_shout("b")),
      status_code = 200L
    )
    frame <- .bind_pagerank(NULL, status_df = status)$frame
    .apply_removed_status(
      frame, sim_shout("b"), sim_u("b"), .simulate_identity(frame)$page
    )
    expect_identical(
      frame$status_df,
      data.frame(
        url = c(sim_u("a"), sim_shout("b")), status_code = c(200L, 404L)
      )
    )
  })

  it("ignores a NA target instead of reporting it unknown", {
    add <- data.frame(from = sim_u("c"), to = NA_character_)
    redir <- data.frame(from = sim_u("d"), to = NA_character_)
    expect_warning(
      result <- sim_run(TRUE, add_links_df = add, on_unknown_target = "error"),
      "c -> NA (without both pages)", fixed = TRUE
    )
    expect_length(attr(result, "manifest")$unknown_targets, 0L)
    expect_no_warning(
      result <- sim_run(
        TRUE,
        redirect_urls_df = redir, on_unknown_target = "error"
      )
    )
    expect_length(attr(result, "manifest")$unknown_targets, 0L)
  })

  it("warns on and ignores a redirect onto its own cleaned node", {
    loop_edges <- data.frame(
      from = sim_u(c("a", "a", "b", "c")),
      to = sim_u(c("b", "c", "a", "a"))
    )
    redir <- data.frame(from = sim_shout("a"), to = sim_u("a"))
    expect_warning(
      result <- simulate_changes(loop_edges, redirect_urls_df = redir),
      "same node.*'https://EXAMPLE.com/a' -> 'https://example.com/a'"
    )
    before_loop <- pagerank(loop_edges)
    expect_standalone_match(result, before_loop, before_loop)
    expect_true(all(result$delta == 0))
    expect_identical(nrow(attr(result, "manifest")$redirects_applied), 0L)
  })
})
