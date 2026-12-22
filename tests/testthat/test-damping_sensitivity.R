edges <- data.frame(
  from = c("A", "B", "C", "A", "D"),
  to = c("B", "C", "A", "C", "A")
)

test_that("returns tidy frame keyed by (url, alpha) with documented cols", {
  alphas <- c(0.80, 0.85, 0.90)
  sens <- damping_sensitivity(edges, alphas = alphas, clean_edge_urls = FALSE)

  expect_named(sens, c(
    "url", "alpha", "score", "iters", "iters_estimate", "residual", "converged"
  ))
  # One block of rows per alpha; every node appears at every alpha.
  n_nodes <- length(unique(edges$from)) +
    length(setdiff(edges$to, edges$from))
  expect_identical(sort(unique(sens$alpha)), sort(alphas))
  expect_equal(as.numeric(table(sens$alpha)), rep(n_nodes, length(alphas)))

  # Scores sum to 1 within each alpha (uniform teleport, no leakage here).
  sums <- tapply(sens$score, sens$alpha, sum)
  expect_equal(as.numeric(sums), rep(1, length(alphas)), tolerance = 1e-8)
})

test_that("sorted by alpha ascending then score descending", {
  sens <- damping_sensitivity(
    edges,
    alphas = c(0.90, 0.75),
    clean_edge_urls = FALSE
  )
  expect_identical(sens$alpha, sort(sens$alpha))
  for (a in unique(sens$alpha)) {
    block <- sens$score[sens$alpha == a]
    expect_identical(block, sort(block, decreasing = TRUE))
  }
})

test_that("default solver leaves iters NA but populates iters_estimate", {
  sens <- damping_sensitivity(
    edges,
    alphas = c(0.85, 0.95),
    clean_edge_urls = FALSE
  )
  expect_true(all(is.na(sens$iters))) # PRPACK exposes no iteration count
  expect_true(all(is.finite(sens$iters_estimate)))
  # The estimate climbs as alpha approaches 1.
  est_85 <- unique(sens$iters_estimate[sens$alpha == 0.85])
  est_95 <- unique(sens$iters_estimate[sens$alpha == 0.95])
  expect_gt(est_95, est_85)
})

test_that("ARPACK solver populates the empirical iteration count", {
  sens <- suppressMessages(damping_sensitivity(
    edges,
    alphas = c(0.85, 0.95),
    algo = "arpack",
    clean_edge_urls = FALSE
  ))
  expect_false(anyNA(sens$iters))
  expect_true(all(sens$iters >= 1L))
  expect_true(all(sens$converged))
  for (a in unique(sens$alpha)) {
    ref <- pagerank(
      edges, damping = a, algo = "arpack", clean_edge_urls = FALSE
    )
    block <- sens[sens$alpha == a, ]
    expect_equal(block$score[match(ref$node_name, block$url)], ref$pagerank,
                 tolerance = 1e-10)
    conv <- attr(ref, "convergence")
    expect_identical(unique(block$converged), conv$tol_met)
    expect_lt(abs(unique(block$residual) - conv$residual), 1e-10)
  }
})

test_that("convergence summary attribute has one row per alpha", {
  alphas <- c(0.75, 0.85, 0.95)
  sens <- damping_sensitivity(edges, alphas = alphas, clean_edge_urls = FALSE)
  summ <- attr(sens, "convergence")

  expect_s3_class(summ, "data.frame")
  expect_identical(summ$alpha, alphas)
  expect_named(summ, c(
    "alpha", "algo", "iters", "iters_estimate", "residual", "tol",
    "converged", "n_nodes"
  ))
  expect_true(all(summ$residual < 1e-8)) # direct solve is exact
})

test_that("forwards pagerank() arguments (e.g. reverse) through ...", {
  fwd <- damping_sensitivity(
    edges,
    alphas = 0.85,
    reverse = TRUE,
    clean_edge_urls = FALSE
  )
  ref <- pagerank(
    edges,
    damping = 0.85,
    reverse = TRUE,
    clean_edge_urls = FALSE
  )
  m <- merge(
    fwd[, c("url", "score")],
    data.frame(url = ref[[1]], ref_score = ref[[2]]),
    by = "url"
  )
  expect_equal(m$score, m$ref_score, tolerance = 1e-10)
})

test_that("duplicate alphas are dropped", {
  sens <- damping_sensitivity(
    edges,
    alphas = c(0.85, 0.85, 0.90),
    clean_edge_urls = FALSE
  )
  expect_identical(sort(unique(sens$alpha)), c(0.85, 0.90))
  expect_identical(nrow(attr(sens, "convergence")), 2L)
})

test_that("input validation", {
  expect_error(damping_sensitivity("nope"), "must be a data frame")
  expect_error(
    damping_sensitivity(edges, alphas = numeric(0)),
    "non-empty numeric"
  )
  expect_error(
    damping_sensitivity(edges, alphas = c(0.5, NA)),
    "no missing values"
  )
  expect_error(
    damping_sensitivity(edges, alphas = c(0.5, 1)),
    "strictly between 0 and 1"
  )
  expect_error(
    damping_sensitivity(edges, alphas = c(0, 0.5)),
    "strictly between 0 and 1"
  )
  expect_error(
    damping_sensitivity(edges, damping = 0.9),
    "Do not pass `damping`"
  )
})

test_that("empty graph yields an empty tidy frame with correct columns", {
  empty <- data.frame(
    from = character(0), to = character(0)
  )
  sens <- damping_sensitivity(empty, alphas = c(0.85, 0.95))
  expect_identical(nrow(sens), 0L)
  expect_named(sens, c(
    "url", "alpha", "score", "iters", "iters_estimate", "residual", "converged"
  ))
  # Summary still reports one row per alpha (with n_nodes = 0).
  expect_identical(attr(sens, "convergence")$n_nodes, c(0L, 0L))
})

test_that("a sweep prepares once and diagnoses each distinct alpha", {
  count <- new.env()
  count$preparations <- 0L
  count$diagnostics <- 0L
  prepare <- .pagerank_prepare
  diagnose <- .build_convergence_attr
  local_mocked_bindings(
    .pagerank_prepare = function(...) {
      count$preparations <- count$preparations + 1L
      prepare(...)
    },
    .build_convergence_attr = function(...) {
      count$diagnostics <- count$diagnostics + 1L
      diagnose(...)
    }
  )

  damping_sensitivity(edges, c(0.99, 0.6, 0.6), clean_edge_urls = FALSE)
  expect_identical(count$preparations, 1L)
  expect_identical(count$diagnostics, 2L)
  pagerank_stability(edges, c(0.99, 0.6), clean_edge_urls = FALSE)
  expect_identical(count$preparations, 2L)
  expect_identical(count$diagnostics, 5L)

  # Options outside the supported set still reach the public wrapper.
  damping_sensitivity(
    edges, c(0.6, 0.8), clean_edge_urls = FALSE, pr_value_col = "value"
  )
  expect_identical(count$preparations, 4L)
})

test_that("projected sweeps retain full diagnostics and scores by name", {
  opts <- list(
    clean_edge_urls = FALSE, vids = c("C", "A"),
    status_df = data.frame(url = "B", status_code = 404),
    prior_df = data.frame(url = c("C", "A"), weight = c(1, 3)),
    prior_verbose = FALSE
  )
  alphas <- c(0.65, 0.85, 0.999)
  sens <- do.call(damping_sensitivity, c(list(edges, rev(alphas)), opts))
  summary <- attr(sens, "convergence")
  expect_identical(summary$alpha, alphas)
  for (i in seq_along(alphas)) {
    a <- alphas[i]
    ref <- do.call(pagerank, c(list(edges, damping = a), opts))
    conv <- attr(ref, "convergence")
    block <- sens[sens$alpha == a, ]
    ord <- order(-ref$pagerank, ref$node_name)
    expect_identical(block$url, ref$node_name[ord])
    expect_equal(block$score[match(ref$node_name, block$url)], ref$pagerank,
                 tolerance = 1e-12)
    expect_identical(summary$n_nodes[i], nrow(ref))
    expect_identical(summary$algo[i], conv$algo)
    expect_identical(summary$iters[i], conv$iters)
    expect_identical(summary$tol[i], conv$tol)
    expect_identical(summary$converged[i], conv$tol_met)
    expect_identical(summary$residual[i], conv$residual)
    expect_equal(summary$iters_estimate[i], ceiling(log10(conv$tol) / log10(a)))
    for (field in c("iters", "iters_estimate", "residual", "converged")) {
      expect_identical(block[[field]], rep(summary[[field]][i], nrow(ref)))
    }
  }
})

test_that("preparation and solver warnings repeat in standalone order", {
  query <- edges
  query$from[1] <- "A?x"
  alphas <- c(0.7, 0.999)
  capture <- function(expr) {
    seen <- new.env()
    seen$warnings <- character()
    value <- withCallingHandlers(expr, warning = function(w) {
      seen$warnings <- c(seen$warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    list(value = value, warnings = seen$warnings)
  }
  for (args in list(
    list(edges, clean_edge_urls = FALSE, vids = "Z"),
    list(query, clean_edge_urls = FALSE, vids = "Z"),
    list(query, clean_edge_urls = FALSE, unknown_option = TRUE)
  )) {
    refs <- capture(lapply(alphas, function(a) {
      do.call(pagerank, c(args, list(damping = a)))
    }))
    got <- capture(do.call(damping_sensitivity, c(args, list(alphas = alphas))))
    expect_length(refs$warnings, if (identical(args[[1]], query)) 4L else 2L)
    expect_identical(got$warnings, refs$warnings)
    expect_identical(nrow(got$value), 0L)
    summary <- attr(got$value, "convergence")
    expect_identical(summary$n_nodes, c(0L, 0L))
    expect_true(all(is.na(summary$residual)))
  }
})
