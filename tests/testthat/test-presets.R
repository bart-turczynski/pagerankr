nf_edges <- function() {
  data.frame(
    from = c("A", "A", "B", "C"),
    to = c("B", "C", "A", "A"),
    nofollow = c(FALSE, TRUE, FALSE, FALSE)
  )
}

describe("pr_preset()", {
  it("returns a named list of pagerank() arguments", {
    raw <- pr_preset("raw")
    expect_type(raw, "list")
    expect_equal(raw$nofollow_action, "keep")
    expect_false(raw$drop_isolates_flag)
    expect_equal(raw$self_loops, "keep")
    expect_equal(raw$fold_rules$out_of_scope, "keep")
  })

  it("only ever names real pagerank() arguments", {
    formal_names <- names(formals(pagerank))
    for (bundle in pagerankr:::.pr_preset_registry()) {
      expect_named(bundle)
      expect_length(setdiff(names(bundle), formal_names), 0)
    }
  })

  it("rejects an unknown preset name and lists the available ones", {
    expect_error(pr_preset("nope"), "Unknown preset")
    expect_error(pr_preset("nope"), "raw")
  })

  it("rejects a non-string name", {
    expect_error(pr_preset(1), "single preset name")
    expect_error(pr_preset(c("raw", "content")), "single preset name")
    expect_error(pr_preset(NA_character_), "single preset name")
  })

  it("says what replaces the presets that are gone", {
    edges <- nf_edges()
    expect_error(
      pagerank(edges, preset = "declared"),
      "\"declared\" is gone. It only repeated the defaults, so leave `preset`"
    )
    expect_error(
      pagerank(edges, preset = "reversed"),
      "\"reversed\" is gone. Use `cheirank()`, or `reverse = TRUE`",
      fixed = TRUE
    )
  })
})

describe("preset = on pagerank()", {
  it("leaves default behavior unchanged when preset is NULL", {
    edges <- nf_edges()
    expect_equal(
      pagerank(edges, nofollow_col = "nofollow", clean_urls = FALSE),
      pagerank(
        edges,
        nofollow_col = "nofollow",
        clean_urls = FALSE,
        preset = NULL
      )
    )
  })

  it("applies a named preset", {
    edges <- nf_edges()
    default <- pagerank(
      edges,
      nofollow_col = "nofollow",
      clean_urls = FALSE
    )
    raw <- pagerank(
      edges,
      nofollow_col = "nofollow",
      clean_urls = FALSE,
      preset = "raw"
    )
    # Default evaporates the nofollowed edge; "raw" keeps it, so raw retains
    # the full unit of PageRank mass.
    expect_lt(sum(default$pagerank), 1)
    expect_equal(sum(raw$pagerank), 1)
    expect_equal(attr(raw, "transition_audit")$mass$sink, 0)
  })

  it("accepts a pr_preset() result as a list", {
    edges <- nf_edges()
    by_name <- pagerank(
      edges,
      nofollow_col = "nofollow",
      clean_urls = FALSE,
      preset = "raw"
    )
    by_list <- pagerank(
      edges,
      nofollow_col = "nofollow",
      clean_urls = FALSE,
      preset = pr_preset("raw")
    )
    expect_equal(by_name, by_list)
  })

  it("accepts a hand-rolled bundle", {
    edges <- nf_edges()
    expect_equal(
      pagerank(
        edges,
        nofollow_col = "nofollow",
        clean_urls = FALSE,
        preset = list(nofollow_action = "keep")
      )$pagerank,
      pagerank(
        edges,
        nofollow_col = "nofollow",
        clean_urls = FALSE,
        nofollow_action = "keep"
      )$pagerank
    )
  })

  it("is spliceable through do.call()", {
    edges <- nf_edges()
    spliced <- do.call(
      pagerank,
      c(
        list(edges, nofollow_col = "nofollow", clean_urls = FALSE),
        pr_preset("raw")
      )
    )
    via_preset <- pagerank(
      edges,
      nofollow_col = "nofollow",
      clean_urls = FALSE,
      preset = "raw"
    )
    # Same scores, same configuration. The audit's `preset` provenance field
    # differs on purpose: splicing passes plain arguments, so there is no
    # preset to attribute the run to.
    expect_equal(spliced$pagerank, via_preset$pagerank)
    strip_preset <- function(x) {
      cfg <- attr(x, "transition_audit")$config
      cfg[setdiff(names(cfg), "preset")]
    }
    expect_equal(strip_preset(spliced), strip_preset(via_preset))
    expect_null(attr(spliced, "transition_audit")$config$preset)
    expect_equal(attr(via_preset, "transition_audit")$config$preset, "raw")
  })

})

placed_edges <- function() {
  # B is linked from the main content, C only from the footer.
  data.frame(
    from = c("A", "A", "B", "C"),
    to = c("B", "C", "A", "A"),
    region = c("content", "footer", "content", "content")
  )
}

describe("the content preset", {
  it("names all five placements, so no region silently keeps weight 1", {
    weights <- pr_preset("content")$link_weights$placement_weights
    expect_setequal(
      names(weights),
      c("content", "nav", "header", "footer", "aside")
    )
    expect_equal(unname(weights[["content"]]), 1)
    expect_true(all(weights[names(weights) != "content"] == 0.1))
  })

  it("sets placement weights only, leaving graph hygiene at the defaults", {
    expect_named(pr_preset("content"), "link_weights")
    expect_named(pr_preset("content")$link_weights, "placement_weights")
  })

  it("downweights links found outside the main content", {
    edges <- placed_edges()
    scores <- pagerank(
      edges,
      preset = "content",
      link_weights = link_weights(placement_col = "region")
    )
    b <- scores$pagerank[scores$node_name == "B"]
    c_score <- scores$pagerank[scores$node_name == "C"]
    expect_gt(b, c_score)

    # Unweighted, the two are indistinguishable -- A splits its vote evenly.
    flat <- pagerank(edges)
    expect_equal(
      flat$pagerank[flat$node_name == "B"],
      flat$pagerank[flat$node_name == "C"]
    )
  })

  it("downweights rather than drops: no region disappears from the graph", {
    edges <- placed_edges()
    scores <- pagerank(
      edges,
      preset = "content",
      link_weights = link_weights(placement_col = "region")
    )
    expect_setequal(scores$node_name, c("A", "B", "C"))
  })

  it("records the placement factors in the transition audit", {
    edges <- placed_edges()
    scores <- pagerank(
      edges,
      preset = "content",
      link_weights = link_weights(placement_col = "region")
    )
    config <- attr(scores, "transition_audit")$config
    expect_equal(config$preset, "content")
    expect_equal(config$placement$placement_col, "region")
    expect_equal(
      config$placement$placement_weights,
      pr_preset("content")$link_weights$placement_weights
    )
  })

  it("works through pagerank(), not just the Screaming Frog wrapper", {
    # The edge list is a plain data frame with no crawler columns: placement is
    # crawler-neutral, so the preset must ride on bare pagerank().
    expect_s3_class(
      pagerank(
        placed_edges(),
        preset = "content",
        link_weights = link_weights(placement_col = "region")
      ),
      "data.frame"
    )
  })

  it("errors without placement_col, naming the preset that set the policy", {
    err <- expect_error(
      pagerank(placed_edges(), preset = "content"),
      "requires `placement_col`"
    )
    expect_match(conditionMessage(err), "preset = \"content\"", fixed = TRUE)
  })

  it("does not blame a preset when the caller typed the argument", {
    err <- expect_error(
      pagerank(
        placed_edges(),
        link_weights = link_weights(placement_weights = c(nav = 0.1))
      ),
      "requires `placement_col`"
    )
    expect_false(grepl("preset", conditionMessage(err), fixed = TRUE))
  })

  it("still lets an explicit placement_weights win over the preset", {
    edges <- placed_edges()
    override <- c(content = 1, nav = 1, header = 1, footer = 1, aside = 1)
    scores <- pagerank(
      edges,
      preset = "content",
      link_weights = link_weights(
        placement_col = "region",
        placement_weights = override
      )
    )
    expect_equal(
      attr(scores, "transition_audit")$config$placement$placement_weights,
      override
    )
  })
})

describe("preset precedence (explicit arg > preset > default)", {
  it("an explicit argument wins over the preset", {
    edges <- nf_edges()
    overridden <- pagerank(
      edges,
      nofollow_col = "nofollow",
      clean_urls = FALSE,
      preset = "raw",
      nofollow_action = "evaporate"
    )
    expect_equal(
      attr(overridden, "transition_audit")$config$nofollow_action,
      "evaporate"
    )
    expect_lt(sum(overridden$pagerank), 1)
    # The preset's other values still apply -- only the named one is protected.
    expect_false(attr(overridden, "transition_audit")$config$drop_isolates_flag)
  })

  it("an explicit argument wins over a list preset", {
    edges <- nf_edges()
    overridden <- pagerank(
      edges,
      nofollow_col = "nofollow",
      clean_urls = FALSE,
      preset = pr_preset("raw"),
      nofollow_action = "evaporate"
    )
    expect_lt(sum(overridden$pagerank), 1)
  })

  it("an explicit argument matched positionally still wins", {
    edges <- data.frame(from = c("A", "B", "ISO"), to = c("B", "C", NA))
    # "raw" would set drop_isolates_flag to FALSE.
    before <- names(formals(pagerank))
    before <- before[seq_len(match("drop_isolates_flag", before) - 1L)][-1L]
    values <- lapply(formals(pagerank)[before], function(value) {
      value <- eval(value)
      if (length(value) > 1L) value[1L] else value
    })
    positional <- do.call(
      pagerank, c(list(edges), unname(values), TRUE, preset = "raw")
    )
    expect_false("ISO" %in% positional$node_name)
  })

  it("holds through a ...-forwarding wrapper", {
    edges <- nf_edges()
    raw <- trustrank(
      edges,
      seeds = "A",
      nofollow_col = "nofollow",
      clean_urls = FALSE,
      preset = "raw"
    )
    overridden <- trustrank(
      edges,
      seeds = "A",
      nofollow_col = "nofollow",
      clean_urls = FALSE,
      preset = "raw",
      nofollow_action = "evaporate"
    )
    expect_equal(sum(raw$pagerank), 1)
    expect_lt(sum(overridden$pagerank), 1)
  })
})

# What pagerank() hands to its two stages. Each setting stands on its own, with
# the name of its settings object first.
pc_seen <- function(...) {
  call <- new.env(parent = emptyenv())
  local_mocked_bindings(
    .pagerank_prepare = function(inputs, shared) inputs,
    .pagerank_score = function(prepared) {
      function(...) {
        call$args <- c(prepared, list(...))
        stop("seen")
      }
    }
  )
  expect_error(
    pagerank(
      data.frame(
        from = c("A", "B"), to = c("B", "C"), w = 1, v = 1,
        nf = FALSE, nf2 = FALSE
      ),
      redirects_df = data.frame(from = "C", to = "D"),
      canonicals_df = data.frame(from = "B", to = "D"),
      prior_df = data.frame(url = "A", weight = 1, w = 1, v = 1),
      ...
    ),
    "^seen$"
  )
  seen <- call$args
  settings <- do.call(c, seen[.settings_args])
  c(seen[setdiff(names(seen), .settings_args)], settings)
}

# Every argument that is no table: its default, and one value for a preset and
# one for the caller. A setting has the name of its settings object first.
pc_table <- list(
  clean_urls = list(TRUE, FALSE, TRUE),
  rurl_params = list(
    list(), list(scheme_handling = "keep"), list(www_handling = "keep")
  ),
  keep_domains = list(NULL, "a.com", "b.com"),
  exclude_domains = list(NULL, "a.com", "b.com"),
  keep_hosts = list(NULL, "a.com", "b.com"),
  exclude_hosts = list(NULL, "a.com", "b.com"),
  self_loops = list("drop", "keep", "drop"),
  drop_isolates_flag = list(TRUE, FALSE, TRUE),
  reverse = list(FALSE, TRUE, FALSE),
  weight_col = list(NULL, "w", "v"),
  duplicate_edge_policy = list("collapse", "count_instances", "collapse"),
  nofollow_col = list(NULL, "nf", "nf2"),
  nofollow_action = list("evaporate", "drop", "keep"),
  robots_blocked_action = list("show", "vanish", "show"),
  damping = list(0.85, 0.5, 0.6),
  algo = list("prpack", "arpack", "prpack"),
  eps = list(NULL, 1e-8, 1e-9),
  niter = list(NULL, 500, 600),
  fold_rules.duplicates = list("strict", "first_wins", "last_wins"),
  fold_rules.loops = list("error", "prune_loop", "break_arrow"),
  fold_rules.canonical_duplicates = list("strict", "first_wins", "last_wins"),
  fold_rules.canonical_loops = list("error", "prune_loop", "break_arrow"),
  fold_rules.conflicts = list("redirect_wins", "error", "canonical_wins"),
  fold_rules.out_of_scope = list("relabel", "keep", "leak"),
  link_weights.placement_col = list(NULL, "nf", "nf2"),
  link_weights.accepted_placements = list(NULL, "nav", "content"),
  link_weights.placement_weights = list(NULL, c(nav = 0.1), c(nav = 0.2)),
  link_weights.container_col = list(NULL, "nf", "nf2"),
  link_weights.boilerplate_threshold = list(0.5, 0.6, 0.7),
  link_weights.min_container_pages = list(10, 20, 30),
  link_weights.boilerplate_weight = list(0.5, 0.6, 0.7),
  link_weights.position_col = list(NULL, "nf", "nf2"),
  link_weights.position_transform = list("zipf", "rank_linear", "zipf"),
  link_weights.position_exponent = list(1, 2, 3),
  link_weights.position_floor = list(0.01, 0.02, 0.03),
  prior_rules.transform = list("none", "log", "zipf"),
  prior_rules.uniform_share = list(0, 0.1, 0.2),
  prior_rules.inject_unmatched = list(FALSE, TRUE, FALSE),
  prior_rules.exclude_waste = list(TRUE, FALSE, TRUE),
  prior_rules.verbose = list(TRUE, FALSE, TRUE),
  prior_rules.weight_col = list("weight", "w", "v")
)

# The arguments that pass `value` for one row of the table.
pc_args <- function(row, value) {
  path <- strsplit(row, ".", fixed = TRUE)[[1L]]
  if (length(path) == 1L) {
    return(stats::setNames(list(value), path))
  }
  # With the column the setting works on.
  needs <- vapply(.link_weight_parts, function(part) path[2L] %in% part, NA)
  columns <- rep(list("nf"), sum(needs))
  settings <- do.call(path[1L], c(
    stats::setNames(list(value), path[2L]),
    stats::setNames(columns, names(needs)[needs])
  ))
  stats::setNames(list(settings), path[1L])
}

describe("the precedence rule, setting by setting", {
  it("covers every argument that is no table, and every setting", {
    settings <- unlist(lapply(.settings_args, function(kind) {
      paste0(kind, ".", setdiff(names(formals(kind)), "..."))
    }))
    plain <- grep(
      "_df$",
      setdiff(names(formals(pagerank)), c("...", "preset", .settings_args)),
      invert = TRUE, value = TRUE
    )
    expect_setequal(names(pc_table), c(plain, settings))
  })

  for (row in names(pc_table)) {
    it(paste("holds for", row), {
      value <- pc_table[[row]]
      preset <- pc_args(row, value[[2L]])
      expect_identical(pc_seen()[[row]], value[[1L]])
      expect_identical(pc_seen(preset = preset)[[row]], value[[2L]])
      both <- do.call(pc_seen, c(
        pc_args(row, value[[3L]]), list(preset = preset)
      ))
      expect_identical(both[[row]], value[[3L]])
    })
  }

  it("keeps what a preset sets beside the settings of the caller", {
    # `"lenient"` names the rules for several targets and for loops only.
    for (given in list("lenient", "strict", fold_rules(loops = "prune_loop"))) {
      seen <- pc_seen(preset = "raw", fold_rules = given)
      expect_identical(seen$fold_rules.out_of_scope, "keep")
    }
    seen <- pc_seen(
      preset = list(fold_rules = fold_rules(
        duplicates = "last_wins", canonical_loops = "break_arrow"
      )),
      fold_rules = fold_rules(loops = "prune_loop")
    )
    expect_identical(seen$fold_rules.duplicates, "last_wins")
    expect_identical(seen$fold_rules.canonical_duplicates, "last_wins")
    expect_identical(seen$fold_rules.loops, "prune_loop")
    expect_identical(seen$fold_rules.canonical_loops, "break_arrow")
    # `NULL` is a setting too: it turns off what the preset turns on.
    seen <- pc_seen(
      preset = "content", link_weights = link_weights(placement_weights = NULL)
    )
    expect_null(seen$link_weights.placement_weights)
    # An object that names nothing leaves everything to the preset.
    for (given in list(NULL, link_weights())) {
      seen <- pc_seen(
        preset = list(link_weights = link_weights(container_col = "nf")),
        link_weights = given
      )
      expect_identical(seen$link_weights.container_col, "nf")
    }
  })

  it("holds for every registered preset", {
    for (name in names(.pr_preset_registry())) {
      seen <- pc_seen(
        preset = name, link_weights = link_weights(placement_col = "nf")
      )
      bundle <- unclass(pr_preset(name))
      settings <- bundle[intersect(names(bundle), .settings_args)]
      flat <- c(
        bundle[setdiff(names(bundle), .settings_args)],
        do.call(c, lapply(settings, unclass))
      )
      for (setting in names(flat)) {
        expect_identical(seen[[setting]], flat[[setting]], info = setting)
      }
    }
  })
})

describe("preset validation", {
  it("rejects a preset that is neither a name nor a list", {
    edges <- nf_edges()
    expect_error(
      pagerank(edges, clean_urls = FALSE, preset = 1),
      "must be a preset name"
    )
  })

  it("rejects unnamed and duplicated bundle entries", {
    edges <- nf_edges()
    expect_error(
      pagerank(edges, clean_urls = FALSE, preset = list("keep")),
      "must be named"
    )
    dupes <- stats::setNames(list(0.5, 0.6), c("damping", "damping"))
    expect_error(
      pagerank(edges, clean_urls = FALSE, preset = dupes),
      "Duplicated"
    )
  })

  it("rejects reserved and unknown arguments in a bundle", {
    edges <- nf_edges()
    expect_error(
      pagerank(
        edges,
        clean_urls = FALSE,
        preset = list(edge_list_df = edges)
      ),
      "cannot set"
    )
    expect_error(
      pagerank(edges, clean_urls = FALSE, preset = list(preset = "raw")),
      "cannot set"
    )
    expect_error(
      pagerank(edges, clean_urls = FALSE, preset = list(dampng = 0.5)),
      "does not have"
    )
  })
})

describe(".pr_apply_preset()", {
  it("reports which arguments it applied", {
    env <- new.env(parent = emptyenv())
    applied <- pagerankr:::.pr_apply_preset(
      "raw",
      quote(pagerank(edges, nofollow_action = "drop")),
      env
    )
    expect_equal(
      sort(applied),
      sort(c("self_loops", "drop_isolates_flag", "fold_rules"))
    )
    expect_false(exists("nofollow_action", envir = env, inherits = FALSE))
    expect_equal(get("self_loops", envir = env), "keep")
  })

  it("does nothing for a NULL preset", {
    env <- new.env(parent = emptyenv())
    expect_length(
      pagerankr:::.pr_apply_preset(NULL, quote(pagerank(e)), env),
      0
    )
    expect_length(ls(env), 0)
  })
})

describe("preset provenance in the transition audit", {
  audit_of <- function(...) {
    attr(pagerank(...), "transition_audit")
  }

  it("records the preset name for a registry preset", {
    edges <- nf_edges()
    audit <- audit_of(edges, clean_urls = FALSE, preset = "raw")
    expect_equal(audit$config$preset, "raw")
  })

  it("records \"custom\" for a hand-rolled bundle", {
    edges <- nf_edges()
    audit <- audit_of(
      edges,
      clean_urls = FALSE,
      preset = list(nofollow_action = "keep")
    )
    expect_equal(audit$config$preset, "custom")
  })

  it("records NULL when no preset was used", {
    edges <- nf_edges()
    audit <- audit_of(edges, clean_urls = FALSE)
    expect_null(audit$config$preset)
  })

  it("distinguishes a preset run from the same arguments typed by hand", {
    edges <- nf_edges()
    by_preset <- audit_of(edges, clean_urls = FALSE, preset = "raw")
    by_hand <- audit_of(
      edges,
      clean_urls = FALSE,
      self_loops = "keep",
      drop_isolates_flag = FALSE,
      nofollow_action = "keep"
    )
    expect_equal(by_preset$config$preset, "raw")
    expect_null(by_hand$config$preset)
    # Everything else about the two configs is identical -- the preset field is
    # the only thing carrying which named view was asked for.
    expect_equal(
      by_preset$config[setdiff(names(by_preset$config), "preset")],
      by_hand$config[setdiff(names(by_hand$config), "preset")]
    )
  })

  it("records the preset through a ...-forwarding wrapper", {
    edges <- nf_edges()
    audit <- attr(
      trustrank(edges, seeds = "A", clean_urls = FALSE, preset = "raw"),
      "transition_audit"
    )
    expect_equal(audit$config$preset, "raw")
  })

  it("prints the preset only when one was used", {
    edges <- nf_edges()
    with_preset <- capture.output(
      print(audit_of(edges, clean_urls = FALSE, preset = "raw"))
    )
    without <- capture.output(print(audit_of(edges, clean_urls = FALSE)))
    expect_true(any(grepl("Preset:\\s+raw", with_preset)))
    expect_false(any(grepl("Preset:", without, fixed = TRUE)))
  })
})
