# Characterization of pagerank() and compute_pagerank() (PAGE-yicxwcaq).
#
# The goldens were written by data-raw/pagerank-pipeline-goldens.R from main
# at 46faf98, before the preparation and scoring stages were separated. Each
# case must give the same value, error and condition sequence: everything but
# the doubles is compared with expect_identical(), the doubles with a 1e-12
# tolerance, since igraph and BLAS may differ in the last bits between
# platforms. The digests the generator prints compare two revisions exactly.

source(test_path("fixtures", "pagerank-pipeline-cases.R"), local = TRUE)
pp_goldens <- readRDS(test_path("fixtures", "pagerank-pipeline-goldens.rds"))

describe("the exported signatures", {
  it("keeps the arguments of pagerank(), hits() and salsa() in order", {
    graph <- c(
      "edge_list_df", "redirects_df", "canonicals_df", "clean_urls",
      "rurl_params"
    )
    fold <- c(
      "duplicate_from_policy", "loop_handling",
      "canonical_duplicate_from_policy", "canonical_loop_handling",
      "canonical_conflict_policy"
    )
    scope <- c(
      "keep_domains", "exclude_domains", "keep_hosts", "exclude_hosts",
      "self_loops", "drop_isolates_flag"
    )
    expect_named(formals(pagerank), c(
      graph[1:3], "indexability_df", "status_df", "prior_df", graph[4:5],
      fold, "out_of_scope_fold", scope, "reverse", "weight_col",
      "placement_col", "accepted_placements", "placement_weights",
      "container_col", "boilerplate_threshold", "min_container_pages",
      "boilerplate_weight", "position_col", "position_transform",
      "position_alpha", "position_floor", "duplicate_edge_policy",
      "nofollow_col", "nofollow_action", "robots_blocked_action",
      "prior_weight_col", "prior_transform", "prior_alpha",
      "prior_inject_unmatched", "prior_exclude_waste", "prior_verbose",
      "damping", "...", "preset"
    ))
    expect_named(formals(hits), c(
      graph, fold, scope, "weight_col", "duplicate_edge_policy", "scale", "..."
    ))
    expect_named(
      formals(salsa), c(graph, fold, scope, "duplicate_edge_policy", "...")
    )
  })

  it("keeps the formals of compute_pagerank()", {
    expect_identical(
      formals(compute_pagerank), pp_goldens$formals_compute_pagerank
    )
  })
})

describe("the characterized cases", {
  cases <- pp_cases()

  it("covers every golden case and no other", {
    golden_cases <- setdiff(
      names(pp_goldens), "formals_compute_pagerank"
    )
    expect_named(cases, golden_cases)
  })

  for (case in names(cases)) {
    it(paste("reproduces", case), {
      actual <- pp_capture(cases[[case]])
      golden <- pp_goldens[[case]]
      expect_identical(actual$error, golden$error)
      expect_identical(
        pp_portable_conditions(actual$conditions),
        pp_portable_conditions(golden$conditions)
      )
      expect_identical(pp_skeleton(actual$value), pp_skeleton(golden$value))
      expect_equal(actual$value, golden$value, tolerance = 1e-12)
    })
  }
})

describe("the accounting of a full call", {
  it("reconciles visible and hidden mass to one", {
    for (case in c("pr_waste_show", "pr_waste_vanish", "pr_oos_leak")) {
      pr <- pp_capture(pp_cases()[[case]])$value
      mass <- attr(pr, "transition_audit")$mass
      expect_equal(
        sum(pr$pagerank) + mass$sink + mass$leaked + mass$hidden, 1,
        tolerance = 1e-10
      )
    }
  })

  it("gives the excluded waste class no teleport share", {
    pr <- pp_capture(pp_cases()$pr_waste_show)$value
    kept <- pp_capture(pp_cases()$pr_waste_noindex_keep_teleport)$value
    expect_lt(
      pr$pagerank[pr$node_name == "B"], kept$pagerank[kept$node_name == "B"]
    )
  })
})

# The prepared object pagerank() hands to its scoring stage, for one case.
pp_prepared <- function(case) {
  local_mocked_bindings(
    .pagerank_score = function(prepared) function(...) prepared
  )
  pp_cases()[[case]]()
}

describe("the prepared graph", {
  sink_cases <- c(
    waste = "pr_waste_vanish", leak = "pr_oos_leak", plain = "pr_plain"
  )

  it("orders unique, non-missing vertex keys that cover every edge", {
    for (case in sink_cases) {
      graph <- pp_prepared(case)$graph
      keys <- graph$vertices_df[[graph$node_col]]
      expect_false(anyNA(keys))
      expect_false(anyDuplicated(keys) > 0)
      expect_identical(keys, sort(keys))
      ends <- c(graph$edge_list_df[[graph$from_col]],
        graph$edge_list_df[[graph$to_col]])
      expect_true(all(ends[!is.na(ends)] %in% keys))
    }
  })

  it("carries the synthetic sinks and keeps them out of the teleport", {
    waste <- pp_prepared("pr_waste_vanish")
    expect_true(waste$sinks$used_waste)
    expect_false(waste$sinks$used_leak)
    expect_true("__pr_waste_sink__" %in% waste$graph$vertices_df$node_name)
    expect_true(all(
      c("__pr_waste_sink__", "B", "C", "D") %in% waste$prior$exclude_nodes
    ))
    leak <- pp_prepared("pr_oos_leak")
    expect_true(leak$sinks$used_leak)
    expect_true("__pr_leak_sink__" %in% leak$graph$vertices_df$node_name)
    expect_true("__pr_leak_sink__" %in% leak$prior$exclude_nodes)
  })

  it("solves the full graph to a unit total before hiding any mass", {
    for (case in sink_cases) {
      prepared <- pp_prepared(case)
      full <- .pagerank_solve(prepared)()
      expect_identical(
        full$node_name, prepared$graph$vertices_df$node_name
      )
      expect_true(all(is.finite(full$pagerank) & full$pagerank >= 0))
      expect_equal(sum(full$pagerank), 1, tolerance = 1e-12)
      expect_lt(attr(full, "convergence")$residual, 1e-10)
    }
  })

  it("reports what pagerank() returns from the full solution", {
    for (case in sink_cases) {
      prepared <- pp_prepared(case)
      full <- .pagerank_solve(prepared)()
      expect_identical(
        .pagerank_report(full, prepared), pp_cases()[[case]]()
      )
    }
  })

  it("diagnoses the full vector, not the vids projection", {
    full <- pp_pr(status_df = data.frame(url = "D", status_code = 404))
    subset <- pp_pr(
      status_df = data.frame(url = "D", status_code = 404),
      vids = c("D", "A")
    )
    expect_identical(
      attr(subset, "convergence"), attr(full, "convergence")
    )
    expect_identical(subset$node_name, c("D", "A"))
    expect_identical(
      subset$pagerank, full$pagerank[match(c("D", "A"), full$node_name)]
    )
  })

  it("leaves the weight column and verbose unevaluated without a prior", {
    expect_no_error(pp_pr(
      prior_weight_col = stop("forced"), prior_verbose = stop("forced")
    ))
  })

  it("keeps no frame of the preparation alive in the unforced prior", {
    # serialize() hands every environment it writes to the refhook: the
    # unforced promises' environments among them, without forcing them.
    prior <- pp_prepared("pr_plain")$prior
    seen <- new.env(parent = emptyenv())
    seen$envs <- list()
    invisible(serialize(prior, NULL, refhook = function(env) {
      seen$envs[[length(seen$envs) + 1]] <- env
      NULL
    }))
    holds <- function(name) {
      any(vapply(seen$envs, exists, logical(1), x = name, inherits = FALSE))
    }
    expect_false(holds(".fold"))
    expect_false(holds("current_edge_list"))
    expect_true(holds(".pr_matched_call"))
  })
})
