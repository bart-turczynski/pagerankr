# Arguments that 0.2.0 renamed or moved (#54, #55): each stops with its new
# form.

oa_edges <- data.frame(from = c("A", "B", "C"), to = c("B", "C", "A"))

# The arguments each function had in 0.1.x.
oa_former <- local({
  columns <- c(
    "edge_from_col", "edge_to_col", "redirect_from_col", "redirect_to_col",
    "canonical_from_col", "canonical_to_col"
  )
  cleaning <- c(
    "clean_edge_urls", "clean_redirect_urls", "clean_canonical_urls"
  )
  fold <- c(
    "duplicate_from_policy", "loop_handling",
    "canonical_duplicate_from_policy", "canonical_loop_handling",
    "canonical_conflict_policy"
  )
  graph <- c(
    "edge_list_df", "redirects_df", "canonicals_df", "rurl_params",
    "self_loops", "drop_isolates_flag", "duplicate_edge_policy",
    "keep_domains", "exclude_domains", "keep_hosts", "exclude_hosts",
    columns, cleaning, fold
  )
  list(
    pagerank = c(
      graph, "reverse", "weight_col", "placement_col", "accepted_placements",
      "placement_weights", "container_col", "boilerplate_threshold",
      "min_container_pages", "boilerplate_weight", "position_col",
      "position_transform", "position_alpha", "position_floor",
      "nofollow_col", "nofollow_action", "indexability_df",
      "indexability_url_col", "indexability_status_col", "status_df",
      "status_url_col", "status_col", "robots_blocked_action",
      "out_of_scope_fold", "prior_df", "prior_url_col", "prior_weight_col",
      "prior_transform", "prior_alpha", "prior_inject_unmatched",
      "prior_exclude_waste", "prior_verbose", "damping", "preset"
    ),
    hits = c(graph, "weight_col", "scale"),
    salsa = graph
  )
})

# "Alpha" in the functions that kept their other arguments, with its new name.
oa_alpha <- list(
  damping_sensitivity = c(alphas = "damping"),
  pagerank_stability = c(alphas = "damping"),
  compute_pagerank = c(prior_alpha = "prior_uniform_share"),
  align_prior_to_vertices = c(alpha = "uniform_share"),
  ga4_entrance_teleport = c(alpha = "uniform_share"),
  transform_weights = c(alpha = "exponent"),
  transform_edge_weights = c(alpha = "exponent")
)

oa_error <- function(fn, args) {
  tryCatch(
    {
      do.call(fn, args)
      NA_character_
    },
    error = conditionMessage
  )
}

describe("an argument of 0.1.x", {
  it("is either still there or in the table", {
    expect_length(oa_former$pagerank, 58L)
    expect_length(oa_former$hits, 27L)
    expect_length(oa_former$salsa, 25L)
    for (fn in names(oa_former)) {
      gone <- setdiff(oa_former[[fn]], names(formals(fn)))
      moved <- .old_args[!.old_args$old %in% c("alphas", "alpha"), ]
      known <- moved$old[moved$arg %in% names(formals(fn))]
      # Only pagerank() had this one. The others stop on the rule it became.
      if (fn != "pagerank") known <- setdiff(known, "out_of_scope_fold")
      expect_setequal(gone, known)
    }
    expect_identical(anyDuplicated(.old_args[c("old", "arg")]), 0L)
    # Every plain change of a name is one of the seven below.
    plain <- .old_args[
      is.na(.old_args$column) & is.na(.old_args$setting) &
        .old_args$arg != "clean_urls",
    ]
    expect_setequal(
      paste(plain$old, plain$arg),
      paste(unlist(lapply(oa_alpha, names)), unlist(oa_alpha))
    )
  })

  for (fn in names(oa_former)) {
    it(paste("stops", paste0(fn, "()"), "with the new form"), {
      gone <- .old_args[
        .old_args$old %in% oa_former[[fn]] &
          .old_args$arg %in% names(formals(fn)),
      ]
      for (i in seq_len(nrow(gone))) {
        row <- gone[i, ]
        message <- oa_error(
          fn, c(list(oa_edges), stats::setNames(list("x"), row$old))
        )
        expect_match(message, paste0("^`", row$old, "` is "))
        if (!is.na(row$setting)) {
          expect_match(
            message,
            sprintf("is now `%s = %s(%s = )`.", row$arg, row$arg, row$setting),
            fixed = TRUE
          )
          next
        }
        expect_match(message, paste0("`", row$arg, "`"), fixed = TRUE)
        if (!is.na(row$column)) {
          expect_match(
            message, paste0("rename the column to `", row$column, "` in"),
            fixed = TRUE
          )
        }
      }
    })
  }
})

describe("an old argument name", {
  it("is explained in every function that passes arguments on", {
    calls <- list(
      function(...) cheirank(oa_edges, ...),
      function(...) trustrank(oa_edges, "A", ...),
      function(...) topic_feeder_pagerank(oa_edges, "A", ...),
      function(...) topic_sensitive_pagerank(oa_edges, list(t = "A"), ...),
      function(...) damping_sensitivity(oa_edges, ...),
      function(...) pagerank_stability(oa_edges, ...),
      function(...) pagerank_grid(oa_edges, list(a = list()), ...),
      function(...) simulate_changes(oa_edges, ...)
    )
    for (call in calls) {
      expect_error(
        call(clean_edge_urls = FALSE),
        "^`clean_edge_urls` is now `clean_urls`, one switch for all tables.$"
      )
    }
    expect_error(
      pagerank_grid(oa_edges, list(
        a = list(), b = list(clean_edge_urls = FALSE)
      )),
      "`clean_edge_urls` in model 'b' is now `clean_urls`", fixed = TRUE
    )
    expect_error(
      pagerank(oa_edges, preset = list(clean_edge_urls = FALSE)),
      "`clean_edge_urls` in `preset` is now `clean_urls`", fixed = TRUE
    )
  })

  it("lets a caller keep a column already named from", {
    expect_error(pagerank(oa_edges, edge_from_col = "from"), "Leave it out")
  })

  it("names every table it was for", {
    expect_error(
      simulate_changes(oa_edges, redirect_to_col = "new"),
      "rename the column to `to` in `redirects_df` and `redirect_urls_df`.",
      fixed = TRUE
    )
    expect_error(
      simulate_changes(oa_edges, edge_from_col = "old"),
      "in `edge_list_df`, `add_links_df` and `remove_links_df`.", fixed = TRUE
    )
  })

  it("may come from a low-level function", {
    for (fn in list(pagerank, hits, salsa)) {
      expect_error(
        fn(oa_edges, to_col = "target"), paste(
          "^`to_col` is not an argument here.",
          "Rename the column to `to` in `edge_list_df`.$"
        )
      )
    }
  })

  it("may be shortened, and stands beside other errors", {
    expect_error(
      pagerank(oa_edges, clean_edge = FALSE, foo = 1),
      paste0(
        "^`clean_edge` is now `clean_urls`, one switch for all tables.\n",
        "Unknown argument `foo`.$"
      )
    )
  })

  it("is not explained where its replacement does not exist", {
    expect_error(
      hits(oa_edges, status_col = "x"), "^Unknown argument `status_col`"
    )
    expect_error(
      compute_pagerank(oa_edges, edge_to_col = "x"),
      "^Unknown argument `edge_to_col`"
    )
  })
})

describe("an argument named alpha", {
  first <- list(
    damping_sensitivity = list(oa_edges),
    pagerank_stability = list(oa_edges),
    compute_pagerank = list(oa_edges),
    align_prior_to_vertices = list("A", data.frame(url = "A", weight = 1)),
    ga4_entrance_teleport = list(data.frame(url = "A", entrances = 1)),
    transform_weights = list(1:3),
    transform_edge_weights = list(cbind(oa_edges, position = 1:3), "position")
  )

  for (fn in names(oa_alpha)) {
    it(paste("stops", paste0(fn, "()"), "with the new name"), {
      new <- oa_alpha[[fn]]
      says <- paste0("`", names(new), "` is now `", new, "`.")
      value <- stats::setNames(list(0.5), names(new))
      expect_identical(oa_error(fn, c(first[[fn]], value)), says)
      # The new name works, and so does its short form.
      names(value) <- new
      expect_identical(oa_error(fn, c(first[[fn]], value)), NA_character_)
      names(value) <- substr(new, 1L, nchar(new) - 1L)
      expect_identical(oa_error(fn, c(first[[fn]], value)), NA_character_)
      # Without rows there is nothing to compute, but the name is still wrong.
      names(value) <- names(new)
      empty <- first[[fn]]
      empty[] <- lapply(empty, utils::head, 0L)
      if (fn == "transform_edge_weights") empty[[2L]] <- "position"
      expect_identical(oa_error(fn, c(empty, value)), says)
    })
  }

  it("is explained in its short form as well", {
    expect_error(
      damping_sensitivity(oa_edges, alpha = 0.5), "`alpha` is now `damping`.",
      fixed = TRUE
    )
  })

  it("exists nowhere any more", {
    exports <- getNamespaceExports("pagerankr")
    functions <- Filter(
      function(name) is.function(getExportedValue("pagerankr", name)), exports
    )
    arguments <- lapply(functions, function(name) {
      names(formals(getExportedValue("pagerankr", name)))
    })
    expect_false(any(grepl("alpha", unlist(arguments), fixed = TRUE)))

    sweep <- damping_sensitivity(oa_edges, c(0.5, 0.85))
    stable <- pagerank_stability(oa_edges, 0.5)
    scores <- pagerank(
      transform(oa_edges, position = 1),
      link_weights = link_weights(position_col = "position")
    )
    fields <- c(
      names(sweep), names(attr(sweep, "convergence")), names(stable),
      names(attr(stable, "sensitivity")),
      names(unlist(attr(scores, "transition_audit")$config))
    )
    expect_true(all(
      c("damping", "prior_uniform_share", "position.position_exponent") %in%
        fields
    ))
    expect_false(any(grepl("alpha", fields, fixed = TRUE)))
  })
})

describe("a function that takes `...` only for old names", {
  it("still stops on anything else", {
    prior <- data.frame(url = "A", weight = 1)
    expect_error(
      transform_weights(1:3, "zipf", exponet = 2),
      "Unknown argument `exponet`. Did you mean `exponent`?", fixed = TRUE
    )
    expect_error(
      transform_weights(1:3, "zipf", 1, 1, 0.01, TRUE, 7),
      "`transform_weights()` got more values than it has arguments.",
      fixed = TRUE
    )
    expect_error(
      align_prior_to_vertices("A", prior, uniform = 0.1, foo = 1),
      "Unknown argument `foo`.", fixed = TRUE
    )
    expect_error(
      ga4_entrance_teleport(data.frame(url = "A", entrances = 1), vertx = "A"),
      "Unknown argument `vertx`.", fixed = TRUE
    )
    expect_error(
      transform_edge_weights(
        cbind(oa_edges, position = 1:3), "position", ofset = 2
      ),
      "Unknown argument `ofset`. Did you mean `offset`?", fixed = TRUE
    )
  })
})
