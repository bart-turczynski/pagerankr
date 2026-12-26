# Topics, damping sweeps, grids and simulated changes prepare a graph once for
# all runs that have the same one. Each run has to give what its own pagerank()
# call gives, and two runs with different graphs may never share.

sg_url <- function(x) paste0("https://example.com/", x)

# A small crawl in which every argument of pagerank() can matter.
sg_args <- function() {
  list(
    edge_list_df = data.frame(
      from = sg_url(c("a", "a", "a", "b", "c", "c", "d", "e", "b", "b?x=1")),
      to = sg_url(c("b", "b", "c", "c", "a", "old", "d", "a", NA, "a")),
      w = c(1, 2, 1, 3, 1, 1, 1, 2, 1, 1),
      v = c(2, 1, 1, 1, 5, 1, 1, 1, 1, 1),
      nofollow = rep(c(FALSE, TRUE), c(8, 2)),
      placement = rep(c("content", "nav"), 5)
    ),
    redirects_df = data.frame(from = sg_url("old"), to = sg_url("e")),
    canonicals_df = data.frame(from = sg_url("d"), to = sg_url("gone")),
    indexability_df = data.frame(
      url = sg_url(c("b", "e")),
      indexability_status = c("noindex", "Blocked by robots.txt")
    ),
    status_df = data.frame(url = sg_url("c"), status_code = 404L),
    prior_df = data.frame(url = sg_url(c("a", "new")), weight = c(1, 2)),
    nofollow_col = "nofollow"
  )
}

# Another value of every argument that a graph is made from.
sg_graph_changes <- function() {
  args <- sg_args()
  links <- args$edge_list_df
  list(
    edge_list_df = links[-1L, ],
    redirects_df = data.frame(from = sg_url("old"), to = sg_url("b")),
    canonicals_df = data.frame(from = sg_url("d"), to = sg_url("a")),
    indexability_df = args$indexability_df[2L, ],
    status_df = data.frame(url = sg_url("c"), status_code = 200L),
    clean_urls = FALSE,
    rurl_params = list(query_handling = "drop"),
    fold_rules = fold_rules(out_of_scope = "keep"),
    keep_domains = "example.com",
    exclude_domains = "example.org",
    keep_hosts = "example.com",
    exclude_hosts = "www.example.org",
    self_loops = "keep",
    drop_isolates_flag = FALSE,
    reverse = list(
      TRUE, nofollow_action = "keep", indexability_df = NULL, status_df = NULL
    ),
    weight_col = "w",
    link_weights = link_weights(
      placement_col = "placement", accepted_placements = "content"
    ),
    duplicate_edge_policy = "count_instances",
    nofollow_col = list(NULL),
    nofollow_action = "drop",
    robots_blocked_action = "vanish"
  )
}

# Values of the other arguments, which any graph can take.
sg_run_changes <- function() {
  list(
    prior_df = data.frame(url = sg_url(c("b", "nowhere")), weight = 1:2),
    prior_rules = prior_rules(uniform_share = 0.3, exclude_waste = FALSE),
    damping = 0.6,
    algo = "arpack",
    eps = 1e-6,
    niter = 500,
    preset = list(damping = 0.7)
  )
}

# Not modifyList(), which would merge two data frames column by column.
sg_set <- function(args, change) {
  args[names(change)] <- change
  args
}

# The result, or the error, with every message and warning in order.
sg_seen <- function(expr) {
  heard <- new.env(parent = emptyenv())
  hear <- function(cnd, restart) {
    heard$all <- c(heard$all, class(cnd)[1L], conditionMessage(cnd))
    invokeRestart(restart)
  }
  set.seed(1)
  value <- tryCatch(
    withCallingHandlers(
      expr,
      warning = function(w) hear(w, "muffleWarning"),
      message = function(m) hear(m, "muffleMessage")
    ),
    error = conditionMessage
  )
  list(value = value, heard = heard$all)
}

# Counts the graphs that are prepared, and keeps every pagerank() result.
sg_probe <- function(env = parent.frame()) {
  seen <- new.env(parent = emptyenv())
  prepare <- .prepare_graph
  report <- .pagerank_report
  local_mocked_bindings(
    .prepare_graph = function(...) {
      seen$graphs <- c(seen$graphs, 1L)
      prepare(...)
    },
    .pagerank_report = function(...) {
      result <- report(...)
      seen$results <- c(seen$results, list(result))
      result
    },
    .env = env
  )
  seen
}

describe("a graph shared by several runs", {
  grid <- function(models, common = sg_args()) {
    names(models) <- paste0("m", seq_along(models))
    edges <- common$edge_list_df
    common$edge_list_df <- NULL
    args <- c(list(edges, params_grid = models), common)
    # Each run starts the solver at the same point, as a lone call does.
    sg_seen(do.call(pagerank_grid, args))
  }
  alone <- function(change) {
    sg_seen(do.call(pagerank, sg_set(sg_args(), change)))
  }

  it("knows for every argument whether the graph is made from it", {
    known <- c(names(sg_graph_changes()), names(sg_run_changes()), "...")
    expect_setequal(names(formals(pagerank)), known)
    solver <- c("algo", "eps", "niter")
    of_the_graph <- setdiff(
      names(formals(.prepare_graph)),
      c("inject_urls", "also_crawled", "every_rule")
    )
    expect_setequal(of_the_graph, names(sg_graph_changes()))
    expect_setequal(
      names(.settle_pagerank(.bind_pagerank(sg_args()[[1L]])$frame)$inputs),
      setdiff(names(formals(pagerank)), c(solver, "..."))
    )
  })

  changes <- sg_graph_changes()
  for (name in names(changes)) {
    it(paste("is not used for a run with another", name), {
      change <- changes[[name]]
      if (inherits(change, "list") && name != "rurl_params") {
        names(change)[1L] <- name
      } else {
        change <- stats::setNames(list(change), name)
      }
      one <- alone(list())$value
      other <- alone(change)$value
      expect_s3_class(other, "data.frame")
      seen <- sg_probe()
      # Both ways, so that neither run can take the other's graph.
      grid(list(list(), change, list()))
      expect_length(seen$graphs, 3L)
      expect_equal(seen$results, list(one, other, one), tolerance = 1e-12)
    })
  }

  changes <- sg_run_changes()
  for (name in names(changes)) {
    it(paste("is used for a run with another", name), {
      change <- changes[name]
      one <- alone(list())$value
      other <- alone(change)$value
      seen <- sg_probe()
      grid(list(list(), change, list()))
      expect_length(seen$graphs, 1L)
      # ARPACK starts at a random point.
      expect_equal(seen$results, list(one, other, one), tolerance = 1e-9)
    })
  }

  it("is not used when a prior adds pages of its own", {
    inject <- list(prior_rules = prior_rules(inject_unmatched = TRUE))
    moved <- c(inject, list(prior_df = sg_run_changes()$prior_df))
    heavier <- c(inject, list(prior_df = data.frame(
      url = sg_url(c("a", "new")), weight = c(5, 1)
    )))
    expected <- lapply(list(list(), inject, heavier, moved), alone)
    seen <- sg_probe()
    grid(list(list(), inject, heavier, moved))
    # The weights of the same pages change no graph.
    expect_length(seen$graphs, 3L)
    expect_equal(seen$results, lapply(expected, `[[`, "value"),
      tolerance = 1e-12
    )
  })

  it("is not used when a cleaning rule is a call to evaluate each time", {
    calls <- new.env()
    calls$n <- 0L
    policy <- function() {
      calls$n <- calls$n + 1L
      if (calls$n %% 2L == 1L) "drop" else "filter"
    }
    rules <- list(query_handling = as.call(list(policy)))
    seen <- sg_probe()
    grid(list(list(), list()), c(sg_args(), list(rurl_params = rules)))
    expect_length(seen$graphs, 2L)
  })

  it("is compared with a copy that shares no memory with the arguments", {
    # data.table changes tables in place, and a caller can do that between runs.
    vectors <- function(x) {
      if (is.null(x) || !(is.atomic(x) || is.list(x))) return(NULL)
      parts <- if (is.list(x)) lapply(seq_along(x), function(i) .subset2(x, i))
      # R makes the row numbers of a table anew each time they are read.
      kept <- setdiff(names(attributes(x)), "row.names")
      parts <- c(parts, attributes(x)[kept])
      c(list(x), unlist(lapply(parts, vectors), FALSE))
    }
    addresses <- function(x) {
      on.exit(lapply(all, untracemem))
      all <- Filter(length, vectors(x))
      vapply(all, tracemem, "")
    }
    args <- sg_args()
    args$edge_list_df$placement <- factor(args$edge_list_df$placement)
    attr(args$edge_list_df$w, "label") <- "weight"
    args$status_df <- args$status_df[0L, ]
    args$keep_domains <- character(0)
    args$rurl_params <- list(www_handling = "strip")[-1L]
    args$prior_rules <- prior_rules(inject_unmatched = TRUE)
    # A column of an S4 class, as lubridate has them.
    args$edge_list_df$period <- asS4(structure(1:10 + 0, class = "sg_period"))
    expect_identical(.own_copy(args), args)

    seen <- sg_probe()
    shared <- .new_shared_graph()
    for (i in 1:2) .run_pagerank(do.call(.bind_pagerank, args), shared)
    expect_length(seen$graphs, 1L)
    if (capabilities("profmem")) {
      kept <- addresses(shared$args)
      expect_gt(length(kept), 30L)
      expect_length(intersect(kept, addresses(args)), 0L)
    }
  })

  it("is not used when numbers differ in a way that R shows as equal", {
    # integer64 keeps -1 and -2 as two doubles that are both NaN.
    minus <- lapply(c(0xff, 0xfe), function(last) {
      readBin(as.raw(c(last, rep(0xff, 7L))), "double", endian = "little")
    })
    expect_identical(minus[[1L]], minus[[2L]])
    links <- lapply(minus, function(x) {
      sg_set(sg_args()$edge_list_df, list(position = rep(x, 10L)))
    })
    seen <- sg_probe()
    grid(list(list(), list(edge_list_df = links[[2L]])),
      sg_set(sg_args(), list(edge_list_df = links[[1L]]))
    )
    expect_length(seen$graphs, 2L)
  })

  it("names the pages of a prior once", {
    calls <- new.env()
    calls$n <- 0L
    policy <- function() {
      calls$n <- calls$n + 1L
      "drop"
    }
    rules <- list(query_handling = as.call(list(policy)))
    cleanings <- function(...) {
      calls$n <- 0L
      do.call(pagerank, sg_set(sg_args(), list(rurl_params = rules, ...)))
      calls$n
    }
    inject <- prior_rules(inject_unmatched = TRUE)
    expect_identical(cleanings(prior_rules = inject), cleanings())
  })

  it("stops at the first mistake, as a check of each argument would", {
    links <- sg_args()$edge_list_df
    expect_error(
      pagerank(links, damping = -1, keep_domains = stop("later")), "damping"
    )
  })

  it("names the argument in the error on a wrong choice", {
    links <- sg_args()$edge_list_df
    wrong <- function(...) {
      deparse(conditionCall(tryCatch(pagerank(links, ...), error = identity)))
    }
    expect_match(wrong(self_loops = "no"), "self_loops", fixed = TRUE)
    expect_match(wrong(algo = "no"), "algo", fixed = TRUE)
  })

  it("gives every run the warnings and messages of its own call", {
    noisy <- sg_args()
    noisy$clean_urls <- FALSE
    values <- c(0.5, 0.7, 0.9)
    expected <- lapply(values, function(d) {
      sg_seen(do.call(pagerank, c(noisy, list(damping = d))))
    })
    expect_match(expected[[1L]]$heard, "query parameters", all = FALSE)
    shared <- .new_shared_graph()
    seen <- sg_probe()
    for (i in seq_along(values)) {
      run <- do.call(.bind_pagerank, c(noisy, list(damping = values[i])))
      expect_equal(
        sg_seen(.run_pagerank(run, shared)), expected[[i]], tolerance = 1e-12
      )
    }
    expect_length(seen$graphs, 1L)
  })

  it("is forgotten when the preparation of the next one stops", {
    shared <- .new_shared_graph()
    run <- function(...) {
      .run_pagerank(do.call(.bind_pagerank, list(...)), shared)
    }
    links <- data.frame(from = c("a", "b"), to = c("b", "a"))
    first <- run(links, clean_urls = FALSE)
    both <- data.frame(from = c("a", "a"), to = c("x", "y"))
    expect_error(run(links, both, clean_urls = FALSE), "multiple")
    expect_identical(run(links, clean_urls = FALSE), first)
  })

  it("lasts for one call of the function only", {
    seen <- sg_probe()
    links <- sg_args()$edge_list_df
    topics <- list(one = sg_url("a"), two = sg_url("b"))
    for (i in 1:2) {
      topic_sensitive_pagerank(links, topics)
      damping_sensitivity(links, c(0.5, 0.9))
      pagerank_grid(links, list(a = list(), b = list(damping = 0.5)))
      expect_length(seen$graphs, 3L * i)
    }
  })
})
