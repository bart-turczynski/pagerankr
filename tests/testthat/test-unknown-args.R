# A name no argument takes stops the call before any work (#51).

ua_edges <- data.frame(
  from = c("A", "B", "C", "A"), to = c("B", "C", "A", "C")
)

ua_bundle <- function() {
  internal <- data.frame(
    Address = c("https://example.com/", "https://example.com/a"),
    `Status Code` = c("200", "200"),
    check.names = FALSE
  )
  links <- data.frame(
    Type = "Hyperlink", Source = "https://example.com/",
    Destination = "https://example.com/a", Follow = "TRUE",
    check.names = FALSE
  )
  screaming_frog_bundle(internal, links, "all_outlinks")
}

# The error, after checking that nothing else was signaled on the way.
ua_error <- function(expr) {
  message <- NULL
  expect_no_warning(expect_no_message(
    message <- tryCatch(
      {
        expr
        NA_character_
      },
      error = conditionMessage
    )
  ))
  message
}

describe("a mistyped argument", {
  damping <- "Unknown argument `dampng`. Did you mean `damping`?"

  it("stops pagerank() and the functions built on it, naming the argument", {
    e <- ua_edges
    # A query string would warn if the edges were looked at first.
    q <- rbind(e, data.frame(from = "A", to = "D?x=1"))
    expect_identical(
      ua_error(pagerank(q, dampng = 0.5, clean_urls = FALSE)), damping
    )
    expect_identical(ua_error(compute_pagerank(e, dampng = 0.5)), damping)
    expect_identical(ua_error(cheirank(e, dampng = 0.5)), damping)
    expect_identical(ua_error(trustrank(e, "A", dampng = 0.5)), damping)
    expect_identical(
      ua_error(topic_feeder_pagerank(e, "A", dampng = 0.5)), damping
    )
    expect_identical(
      ua_error(topic_sensitive_pagerank(e, list(a = "A"), dampng = 0.5)),
      damping
    )
    expect_identical(
      ua_error(simulate_changes(q, remove_urls = "nowhere", dampng = 0.5)),
      damping
    )
  })

  it("stops the Screaming Frog wrappers", {
    bundle <- ua_bundle()
    expect_identical(
      ua_error(pagerank_screaming_frog(bundle, dampng = 0.5)), damping
    )
    expect_identical(
      ua_error(simulate_changes_screaming_frog(
        bundle, remove_urls = "https://example.com/nowhere", dampng = 0.5
      )),
      damping
    )
    # `status_df` comes from the bundle, so it is no suggestion.
    expect_identical(
      ua_error(pagerank_screaming_frog(bundle, status_dff = 1)),
      "Unknown argument `status_dff`."
    )
  })

  it("stops hits() and salsa()", {
    expect_identical(
      ua_error(hits(ua_edges, dampng = 0.5)), "Unknown argument `dampng`."
    )
    expect_identical(
      ua_error(salsa(ua_edges, dampng = 0.5)), "Unknown argument `dampng`."
    )
    expect_identical(
      ua_error(hits(ua_edges, weights = 1:4)),
      "Unknown argument `weights`. Did you mean `weight_col`?"
    )
    expect_identical(
      ua_error(salsa(ua_edges, self_loop_policy = "drop", hub_cool = "h")),
      paste0(
        "Unknown argument `self_loop_policy`.\n",
        "Unknown argument `hub_cool`. Did you mean `hub_col`?"
      )
    )
    expect_error(
      compute_hits(ua_edges, optins = list()),
      "Unknown argument `optins`. Did you mean `options`?",
      fixed = TRUE
    )
  })

  it("stops a grid before any model runs and names the model", {
    grid <- list(fine = list(damping = 0.5), typo = list(dampng = 0.5))
    expect_identical(
      ua_error(pagerank_grid(ua_edges, grid)),
      "Unknown argument `dampng` in model 'typo'. Did you mean `damping`?"
    )
    # Duplicate model names stop the grid before individual models run.
    grid <- stats::setNames(
      list(list(damping = 0.5), list(dampng = 0.5)), c("a", "a")
    )
    expect_match(ua_error(pagerank_grid(ua_edges, grid)), "Duplicate.*a$")
    # A shared typo is no model's fault.
    grid <- list(fine = list(damping = 0.5), too = list())
    expect_identical(
      ua_error(pagerank_grid(ua_edges, grid, dampng = 0.5)), damping
    )
    # A model can still remove a shared argument.
    expect_no_error(pagerank_grid(
      ua_edges, list(a = list(damp = NULL, damping = 0.6)), damp = 0.5
    ))
  })

  it("suggests `damping` in a sweep", {
    damping <- "Unknown argument `dampng`. Did you mean `damping`?"
    for (sweep in list(damping_sensitivity, pagerank_stability)) {
      expect_identical(ua_error(sweep(ua_edges, dampng = 0.5)), damping)
    }
  })

  it("suggests the wrapper's own arguments", {
    expect_match(
      ua_error(trustrank(ua_edges, "A", seed_wieght = 1)),
      "Did you mean `seed_weight`?",
      fixed = TRUE
    )
    expect_match(
      ua_error(trustrank(ua_edges, "A", prior_dff = 1)),
      "Did you mean `seeds`?",
      fixed = TRUE
    )
    expect_match(
      ua_error(simulate_changes(ua_edges, label_basline = "now")),
      "Did you mean `label_baseline`?",
      fixed = TRUE
    )
  })

  it("gets no suggestion that would fail in turn", {
    expect_identical(
      ua_error(cheirank(ua_edges, revers = TRUE)), "Unknown argument `revers`."
    )
    # The seed-based functions set the teleport vector themselves.
    for (nm in c("personalised", "personalized")) {
      dots <- stats::setNames(list(c(1, 0, 0)), nm)
      unknown <- paste0("Unknown argument `", nm, "`.")
      for (rank in list(trustrank, topic_feeder_pagerank)) {
        expect_identical(
          ua_error(do.call(rank, c(list(ua_edges, "A"), dots))), unknown
        )
      }
      expect_identical(
        ua_error(do.call(
          topic_sensitive_pagerank, c(list(ua_edges, list(a = "A")), dots)
        )),
        unknown
      )
    }
    # Not `redirects_df` or `remove_redirects`, which do something else.
    expect_match(
      ua_error(simulate_changes(ua_edges, add_redirects = 1)),
      "Did you mean `redirect_urls_df`?",
      fixed = TRUE
    )
    expect_match(
      ua_error(simulate_changes_screaming_frog(
        ua_bundle(), add_redirects_df = 1
      )),
      "Did you mean `redirect_urls_df`?",
      fixed = TRUE
    )
  })

  it("is reported with every other one, and without a far-fetched guess", {
    expect_identical(
      ua_error(pagerank(ua_edges, nofolow_col = "nf", foo = 1)),
      paste0(
        "Unknown argument `nofolow_col`. Did you mean `nofollow_col`?\n",
        "Unknown argument `foo`."
      )
    )
    expect_match(
      ua_error(pagerank(ua_edges, isolates_flag = FALSE)),
      "Did you mean `drop_isolates_flag`?",
      fixed = TRUE
    )
  })

  it("covers a short form of an argument that is set already", {
    expect_match(
      ua_error(pagerank(ua_edges, damping = 0.5, damp = 0.6)),
      "Unknown argument `damp`. Did you mean `damping`?",
      fixed = TRUE
    )
    expect_identical(
      ua_error(compute_pagerank(ua_edges, vids = "A", vid = "B")),
      "Argument `vid` sets `vids`, which is given already."
    )
    expect_match(ua_error(pagerank(ua_edges, vi = "A", vid = "B")), "`vid`")
    # The solver would refuse these, after the grid has run other models.
    e <- ua_edges
    late <- list(
      list(list(vid = "B"), list(vids = "A")),
      list(list(dir = FALSE), list(directed = TRUE)),
      list(list(pr_node = "x"), list(pr_node_col = "url")),
      list(list(weight_v = "none"), list(weight_validation = "none"))
    )
    for (case in late) {
      message <- ua_error(do.call(
        pagerank_grid, c(list(e, list(a = list(), b = case[[1]])), case[[2]])
      ))
      expect_identical(message, paste0(
        "Argument `", names(case[[1]]), "` in model 'b' sets `",
        names(case[[2]]), "`, which is given already."
      ))
    }
  })

  it("is found before any value in `...` is computed", {
    e <- ua_edges
    sweep <- "Unknown argument `dampng`. Did you mean `damping`?"
    expect_identical(ua_error(damping_sensitivity(e, dampng = stop())), sweep)
    expect_identical(ua_error(pagerank_stability(e, dampng = stop())), sweep)
    expect_identical(ua_error(trustrank(e, "A", dampng = stop())), damping)
    expect_identical(ua_error(cheirank(e, dampng = stop())), damping)
    expect_identical(
      ua_error(topic_feeder_pagerank(e, "A", dampng = stop())), damping
    )
    expect_identical(
      ua_error(topic_sensitive_pagerank(e, list(a = "A"), dampng = stop())),
      damping
    )
    expect_identical(ua_error(simulate_changes(e, dampng = stop())), damping)
    expect_match(
      ua_error(pagerank_grid(
        e, list(a = list(dampng = 0.5)), prior_df = stop()
      )),
      "Unknown argument `dampng` in model 'a'."
    )
  })
})

describe("the names `...` accepts", {
  it("keep working, in full and abbreviated", {
    score <- function(...) pagerank(ua_edges, clean_urls = FALSE, ...)
    options <- list(
      list(algo = "arpack"), list(al = "arpack"),
      list(algo = "arpack", eps = 1e-8, niter = 500L),
      list(algo = "arpack", ep = 1e-8, ni = 500L),
      list(vids = "A"), list(vi = "A"), list(directed = FALSE),
      list(di = FALSE), list(weights = 1:4), list(personalized = c(1, 0, 0)),
      list(weight_validation = "none"), list(weight_v = "none"),
      list(weight_tolerance = 1), list(pr_node_col = "url"), list(damp = 0.5)
    )
    for (opts in options) {
      expect_no_warning(res <- do.call(score, opts))
      expect_gt(nrow(res), 0L)
    }
    expect_gt(nrow(hits(ua_edges, options = igraph::arpack_defaults())), 0L)
    expect_named(salsa(ua_edges, hub = "h"), c("node_name", "h", "authority"))
  })

  it("are the compute_pagerank() arguments pagerank() does not set", {
    solve <- body(.pagerank_solve)
    calls <- all.names(solve)
    expect_true("compute_pagerank" %in% calls)
    find <- function(x) {
      if (!is.call(x)) return(NULL)
      if (identical(x[[1L]], quote(compute_pagerank))) return(names(x))
      unlist(lapply(as.list(x), find))
    }
    # The solver settings are arguments of pagerank() too, by the same name.
    free <- setdiff(
      names(formals(compute_pagerank)),
      c(find(solve), names(formals(pagerank)))
    )
    expect_setequal(.compute_pagerank_free_args, free)
  })

  it("leave R's own error for an ambiguous one", {
    expect_error(
      pagerank_grid(ua_edges, list(a = list(nofollow = "drop"))),
      "matches multiple formal arguments"
    )
  })
})
