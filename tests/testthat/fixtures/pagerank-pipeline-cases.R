# Characterization cases for pagerank() and compute_pagerank() (PAGE-yicxwcaq).
#
# Sourced by tests/testthat/test-pagerank-pipeline.R, which compares every case
# with the golden outputs in pagerank-pipeline-goldens.rds, and by
# data-raw/pagerank-pipeline-goldens.R, which writes those goldens and prints
# serialize() digests of the same outputs. Each case is a function of no
# arguments; pp_capture() runs it and records the value (or the error) and
# every warning and message in order, as text.

pp_edges <- function() {
  data.frame(
    from = c("A", "A", "A", "B", "C", "C", "D", "E", "D", NA, "E", "F"),
    to = c("B", "C", "B", "C", "A", "D", "A", "A", "D", "B", NA, "A"),
    w = c(2, 1, 3, 1, 1, 4, 1, 2, 1, 1, 1, 0.5),
    nf = c(
      FALSE, TRUE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE,
      FALSE, FALSE
    ),
    stringsAsFactors = FALSE
  )
}

pp_url_edges <- function() {
  data.frame(
    from = c(
      "http://a.example/", "http://a.example/x", "http://a.example/y",
      "http://a.example/z?utm_source=1", "http://a.example/old",
      "http://a.example/x", "http://b.example/p",
      "http://a.example/zażółć"
    ),
    to = c(
      "http://a.example/x", "http://a.example/old", "http://a.example/z",
      "http://a.example/", "http://a.example/y", "http://b.example/p",
      "http://a.example/", "http://a.example/x"
    ),
    stringsAsFactors = FALSE
  )
}

pp_pr <- function(...) pagerank(pp_edges(), clean_urls = FALSE, ...)

pp_cases <- function() {
  e <- pp_edges()
  status <- data.frame(
    url = c("A", "B", "C", "D", "E"), status_code = c(200, 200, 200, 404, 200)
  )
  noindex <- data.frame(url = "B", indexability_status = "noindex")
  robots <- data.frame(
    url = c("B", "C"),
    indexability_status = c("noindex", "Blocked by robots.txt")
  )
  prior <- data.frame(url = c("A", "C", "Z"), weight = c(10, 1, 5))
  list(
    pr_plain = function() pp_pr(),
    pr_weighted = function() pp_pr(weight_col = "w"),
    pr_reverse = function() pp_pr(reverse = TRUE),
    pr_self_loops_keep = function() pp_pr(self_loops = "keep"),
    pr_keep_isolates = function() pp_pr(drop_isolates_flag = FALSE),
    pr_prior_alpha = function() {
      pp_pr(
        prior_df = prior,
        prior_rules = prior_rules(transform = "log", uniform_share = 0.3)
      )
    },
    pr_prior_inject = function() {
      pp_pr(
        prior_df = prior,
        prior_rules = prior_rules(inject_unmatched = TRUE, verbose = FALSE),
        drop_isolates_flag = FALSE
      )
    },
    pr_waste_show = function() {
      pp_pr(status_df = status, indexability_df = robots)
    },
    pr_waste_vanish = function() {
      pp_pr(
        status_df = status, indexability_df = robots,
        robots_blocked_action = "vanish"
      )
    },
    pr_waste_noindex_keep_teleport = function() {
      pp_pr(
        indexability_df = noindex,
        prior_rules = prior_rules(exclude_waste = FALSE)
      )
    },
    pr_waste_prior = function() {
      pp_pr(
        status_df = status, indexability_df = robots, prior_df = prior,
        prior_rules = prior_rules(verbose = FALSE)
      )
    },
    pr_all_excluded_teleport = function() {
      pagerank(
        data.frame(from = c("A", "B"), to = c("B", "A")),
        status_df = data.frame(url = c("A", "B"), status_code = c(404, 410)),
        clean_urls = FALSE
      )
    },
    pr_nofollow_evaporate = function() pp_pr(nofollow_col = "nf"),
    pr_nofollow_drop = function() {
      pp_pr(nofollow_col = "nf", nofollow_action = "drop")
    },
    pr_nofollow_keep = function() {
      pp_pr(nofollow_col = "nf", nofollow_action = "keep")
    },
    pr_dup_count_weighted = function() {
      pp_pr(weight_col = "w", duplicate_edge_policy = "count_instances")
    },
    pr_dup_count = function() {
      pp_pr(duplicate_edge_policy = "count_instances")
    },
    pr_dup_count_nofollow = function() {
      pp_pr(duplicate_edge_policy = "count_instances", nofollow_col = "nf")
    },
    pr_folds_collisions = function() {
      pagerank(
        pp_url_edges(),
        redirects_df = data.frame(
          from = c("http://a.example/old", "http://a.example/y"),
          to = c("http://a.example/x", "http://a.example/x")
        ),
        canonicals_df = data.frame(
          from = "http://a.example/z", to = "http://a.example/"
        ),
        drop_isolates_flag = FALSE
      )
    },
    pr_oos_leak = function() {
      pagerank(
        pp_url_edges(),
        redirects_df = data.frame(
          from = "http://a.example/old", to = "http://b.example/q"
        ),
        keep_hosts = "a.example", fold_rules = fold_rules(out_of_scope = "leak")
      )
    },
    pr_oos_keep = function() {
      pagerank(
        pp_url_edges(),
        redirects_df = data.frame(
          from = "http://a.example/old", to = "http://b.example/q"
        ),
        keep_hosts = "a.example", fold_rules = fold_rules(out_of_scope = "keep")
      )
    },
    pr_non_ascii = function() pagerank(pp_url_edges()),
    pr_zero_edge = function() {
      pagerank(data.frame(from = character(0), to = character(0)))
    },
    pr_zero_edge_isolates = function() {
      pagerank(
        data.frame(from = c("A", NA), to = c(NA, "B")),
        clean_urls = FALSE, drop_isolates_flag = FALSE
      )
    },
    pr_zero_edge_dropped = function() {
      pagerank(
        data.frame(from = c("A", NA), to = c(NA, "B")),
        clean_urls = FALSE
      )
    },
    pr_vids = function() pp_pr(vids = c("D", "A", "D")),
    pr_vids_waste = function() {
      pp_pr(status_df = status, vids = c("C", "D", "__pr_waste_sink__"))
    },
    pr_vids_unknown = function() pp_pr(vids = "ZZZ"),
    pr_vids_range = function() pp_pr(vids = 99),
    pr_dots_bad = function() pp_pr(no_such_igraph_arg = 1),
    pr_dots_undirected = function() pp_pr(directed = FALSE),
    pr_arpack_eps = function() pp_pr(eps = 1e-10),
    pr_arpack_niter = function() pp_pr(algo = "arpack", niter = 2),
    pr_damping_0 = function() pp_pr(damping = 0),
    pr_damping_1 = function() pp_pr(damping = 1),
    pr_damping_1_arpack = function() pp_pr(damping = 1, algo = "arpack"),
    pr_bad_damping = function() pp_pr(damping = 2),
    pr_preset_raw = function() pp_pr(preset = "raw"),
    cp_plain = function() compute_pagerank(e),
    cp_weighted = function() compute_pagerank(e, weight_col = "w"),
    cp_weight_warning = function() {
      e2 <- e
      e2$w[2] <- -1
      compute_pagerank(e2, weight_col = "w", weight_validation = "warning")
    },
    cp_vertices = function() {
      compute_pagerank(
        e,
        vertices_df = data.frame(
          node_name = c("F", "A", "Q", "B", "C", "D", "E", NA, "A")
        )
      )
    },
    cp_reverse_prior = function() {
      compute_pagerank(
        e,
        reverse = TRUE, prior_df = prior, prior_uniform_share = 0.2,
        prior_verbose = FALSE
      )
    },
    cp_exclude = function() {
      compute_pagerank(e, prior_exclude_nodes = c("A", "B"))
    },
    cp_exclude_all = function() {
      compute_pagerank(
        e,
        prior_exclude_nodes = c("A", "B", "C", "D", "E", "F")
      )
    },
    cp_empty = function() {
      compute_pagerank(data.frame(from = character(0), to = character(0)))
    },
    cp_empty_vertices = function() {
      compute_pagerank(
        data.frame(from = character(0), to = character(0)),
        vertices_df = data.frame(node_name = c("A", "B"))
      )
    },
    cp_vids = function() compute_pagerank(e, vids = c(3, 1)),
    cp_vids_fail = function() compute_pagerank(e, vids = "nope"),
    cp_arpack = function() compute_pagerank(e, eps = 1e-12, niter = 500),
    cp_damping_1 = function() compute_pagerank(e, damping = 1),
    cp_reserved_dot = function() compute_pagerank(e, graph = 1),
    trustrank = function() {
      trustrank(e, c("A", "B"), clean_urls = FALSE)
    },
    topic_sensitive = function() {
      topic_sensitive_pagerank(
        e,
        topics = list(t1 = "A", t2 = c("C", "D")), clean_urls = FALSE
      )
    },
    topic_feeder = function() {
      topic_feeder_pagerank(e, seeds = "C", clean_urls = FALSE)
    },
    simulate = function() {
      simulate_changes(
        e,
        add_links_df = data.frame(from = "E", to = "C"),
        remove_links_df = data.frame(from = "C", to = "D"),
        clean_urls = FALSE
      )
    },
    grid = function() {
      pagerank_grid(
        e,
        list(
          base = list(damping = 0.85),
          loops = list(damping = 0.5, self_loops = "keep"),
          reverse = list(reverse = TRUE, weight_col = "w")
        ),
        clean_urls = FALSE
      )
    },
    # A `...` element named after a formal of an internal stage still
    # reaches igraph::page_rank(), which rejects it: a warning and the empty
    # result, never an R matching error.
    pr_dot_stage_formal = function() pp_pr(.prepared = 1),
    pr_dot_stage_formal_bare = function() pp_pr(prepared = 1),
    trustrank_dot_stage_formal = function() {
      trustrank(e, c("A", "B"), clean_urls = FALSE, .prepared = 1)
    }
  )
}

# Run one case: its value or error, and every condition in order, as text.
# The seed fixes ARPACK's random start vector, so its last bits and its
# iteration count repeat from run to run.
pp_capture <- function(fun) {
  out <- new.env(parent = emptyenv())
  out$conditions <- list()
  record <- function(type, cnd) {
    call <- conditionCall(cnd)
    out$conditions[[length(out$conditions) + 1]] <- list(
      type = type,
      class = class(cnd),
      message = conditionMessage(cnd),
      call = if (is.null(call)) NULL else deparse(call)
    )
  }
  tryCatch(
    withCallingHandlers(
      out$value <- withr::with_seed(20261219, fun()),
      warning = function(w) {
        record("warning", w)
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        record("message", m)
        invokeRestart("muffleMessage")
      }
    ),
    error = function(e) {
      out$error <- list(message = conditionMessage(e))
    }
  )
  list(value = out$value, error = out$error, conditions = out$conditions)
}

# Everything but the doubles: each double vector keeps its attributes and
# NA positions, its values set to 0, so expect_identical() can compare names,
# classes, types, order, row.names and text while scores get a tolerance.
pp_skeleton <- function(x) {
  if (is.environment(x) || is.function(x)) {
    return(paste0("<", typeof(x), ">"))
  }
  if (is.double(x)) {
    x[!is.na(x)] <- 0
  } else if (is.list(x)) {
    x[] <- lapply(x, pp_skeleton)
  }
  structural <- c("names", "row.names", "class", "dim", "dimnames")
  for (a in setdiff(names(attributes(x)), structural)) {
    attr(x, a) <- pp_skeleton(attr(x, a))
  }
  x
}

# The conditions as the suite compares them: type, class and text, without
# the igraph source location and the call, which follow the igraph release.
# The digests in data-raw/pagerank-pipeline-goldens.R keep both.
pp_portable_conditions <- function(conditions) {
  lapply(conditions, function(cnd) {
    list(
      type = cnd$type,
      class = cnd$class,
      message = sub("\nSource: [^\n]*$", "", cnd$message)
    )
  })
}
