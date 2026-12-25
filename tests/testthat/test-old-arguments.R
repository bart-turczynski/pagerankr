# Arguments that 0.2.0 renamed or moved (#54): each stops with its new form.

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
      known <- .old_args$old[.old_args$arg %in% names(formals(fn))]
      # Only pagerank() had this one. The others stop on the rule it became.
      if (fn != "pagerank") known <- setdiff(known, "out_of_scope_fold")
      expect_setequal(gone, known)
    }
    expect_identical(anyDuplicated(.old_args$old), 0L)
  })

  for (fn in names(oa_former)) {
    it(paste("stops", paste0(fn, "()"), "with the new form"), {
      gone <- .old_args[.old_args$old %in% oa_former[[fn]], ]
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
            message, paste0("Rename the column to `", row$column, "` in"),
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

  it("names every table it was for", {
    expect_error(
      simulate_changes(oa_edges, redirect_to_col = "new"),
      "Rename the column to `to` in `redirects_df` and `redirect_urls_df`.",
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
