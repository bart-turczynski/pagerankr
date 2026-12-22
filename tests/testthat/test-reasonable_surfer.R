# A fixed menu with observed counts 4, 8, 2 and one exit. The ratios
# identify both feature effects and the link intercept relative to exit.
surfer_choices <- function() {
  impressions <- data.frame(
    impression_id = letters[1:15], source = "/home", n_shown = 3,
    clicked_link_id = rep(c("base", "body", "footer", NA), c(4, 8, 2, 1))
  )
  links <- data.frame(
    impression_id = rep(impressions$impression_id, each = 3),
    link_id = c("base", "body", "footer"),
    prominent = c(FALSE, TRUE, FALSE), depth = c(0, 0, 2)
  )
  choice_sets(impressions, links)
}

test_that("the fit recovers known link utilities relative to exit", {
  choices <- surfer_choices()
  cols <- c("depth", "prominent")
  coefs <- reasonable_surfer(choices, cols, lambda = 0)
  expect_named(coefs, c("(Intercept)", cols))
  expect_equal(unname(coefs), log(c(4, 1 / sqrt(2), 2)), tolerance = 1e-7)
  shuffled <- choices[order(choices$link_id), ]
  expect_equal(reasonable_surfer(shuffled, cols, 0), coefs)
  links <- choices[1:3, ]
  expect_equal(model_link_weights(links, coefs), c(4, 8, 2) / 14)
})

test_that("impressions on one source can show different menus", {
  # With just one link per display, click to exit odds are 2 and 6.
  impressions <- data.frame(
    impression_id = letters[1:10], source = "/home", n_shown = 1,
    clicked_link_id = c("a", "a", NA, rep("b", 6), NA)
  )
  links <- data.frame(
    impression_id = letters[1:10], link_id = rep(c("a", "b"), c(3, 7)),
    featured = rep(c(FALSE, TRUE), c(3, 7))
  )
  b <- reasonable_surfer(choice_sets(impressions, links), "featured", 0)
  expect_equal(unname(b), log(c(2, 3)), tolerance = 1e-7)
})

test_that("ridge fits the penalized likelihood for each supplied strength", {
  choices <- surfer_choices()
  cols <- c("prominent", "depth")
  x <- cbind(c(1, 1, 1, 0), c(0, 1, 0, 0), c(0, 0, 2, 0))
  counts <- c(4, 8, 2, 1)
  for (lambda in c(0.5, 5)) {
    b <- reasonable_surfer(choices, cols, lambda)
    scores <- exp(x %*% b)
    residual <- counts - sum(counts) * scores / sum(scores)
    gradient <- crossprod(x, residual) - lambda * b
    expect_lt(max(abs(gradient)), 1e-6)
  }
  choices$rare <- seq_len(nrow(choices)) == 1
  sparse <- reasonable_surfer(choices, c(cols, "rare"))
  expect_true(all(is.finite(sparse)))
  expect_gt(sparse[["rare"]], 0)
})

test_that("a click, a no-click and an empty display fit together", {
  impressions <- data.frame(
    impression_id = c("b", "a", "empty"),
    source = c("/home", "/home", "/end"),
    n_shown = c(2L, 2L, 0L), clicked_link_id = c("body", NA, NA)
  )
  links <- data.frame(
    impression_id = c("a", "b", "a", "b"),
    link_id = c("body", "menu", "exit", "body"),
    target = c("/news", "/shop", "/out", "/shop"),
    position = c(1L, 1L, 2L, 2L),
    placement = factor(c("body", "nav", "footer", "body"))
  )
  choices <- choice_sets(impressions, links)
  b <- reasonable_surfer(choices, "position")
  expect_gt(b[["position"]], 0)
  expect_equal(reasonable_surfer(choices[-7, ], "position"), b)
  expect_error(reasonable_surfer(choices[7, ], "position"), "displayed link")
  expect_error(reasonable_surfer(choices, "placement"), "numeric")
})

test_that("incomplete or ambiguous alternatives never drop out silently", {
  d <- surfer_choices()
  expect_error(reasonable_surfer(d[-1, ], "depth"), "selected")
  expect_error(reasonable_surfer(d[-4, ], "depth"), "is_exit")
  expect_error(reasonable_surfer(rbind(d, d[2, ]), "depth"), "link IDs")
  d$selected[2] <- TRUE
  expect_error(reasonable_surfer(d, "depth"), "selected")
  d$selected[2] <- FALSE
  d$depth[2] <- NA
  expect_error(reasonable_surfer(d, "depth"), "finite")
  d$source[2] <- "/other"
  expect_error(reasonable_surfer(d, "depth"), "source")
})

test_that("features and regularization must specify an estimable model", {
  d <- surfer_choices()
  for (lambda in list(NA, Inf, -1, 1:2, "1")) {
    expect_error(reasonable_surfer(d, "depth", lambda), "lambda")
  }
  for (cols in list(character(), "selected", "absent", rep("depth", 2))) {
    expect_error(reasonable_surfer(d, cols), "feature")
  }
  d$copy <- d$depth
  expect_error(reasonable_surfer(d, c("depth", "copy"), 0), "coefficients")
})

test_that("weights use stable source totals and preserve placement order", {
  edges <- data.frame(
    from = c("b", "a", "b", "c", "a"), to = c("a", "b", "a", "b", "c"),
    x = c(1000, -1000, 1000, 0, -1000), y = c(1, 0, 0, 1, 1)
  )
  coefs <- c(y = log(3), x = 1)
  edges$w <- model_link_weights(edges, coefs, from_col = "from")
  expect_equal(edges$w, c(0.75, 0.25, 0.25, 1, 0.75))
  expect_identical(model_link_weights(edges[0, ], coefs, "from"), numeric())
  result <- compute_pagerank(edges, weight_col = "w", weight_expected_total = 1)
  reference <- compute_pagerank(edges, weights = c(3, 1, 1, 1, 3))
  expect_identical(result$node_name, reference$node_name)
  expect_equal(result$pagerank, reference$pagerank)
})

test_that("encoded numbers never enter plain matrix arithmetic", {
  d <- surfer_choices()
  edges <- d[1:3, ]
  encoded <- function(x) structure(x, class = "encoded_number")
  expect_error(reasonable_surfer(d, "depth", encoded(1)), "lambda")
  expect_error(model_link_weights(edges, encoded(c(depth = 1))), "coefs")
  d$depth <- encoded(d$depth)
  edges$depth <- encoded(edges$depth)
  expect_error(reasonable_surfer(d, "depth"), "plain numeric")
  expect_error(model_link_weights(edges, c(depth = 1)), "plain numeric")
})

test_that("scoring rejects exits, missing features and invalid weights", {
  d <- surfer_choices()
  expect_error(model_link_weights(d, c(depth = 1)), "exit")
  links <- d[!d$is_exit, ]
  expect_error(model_link_weights(links, c(x = 1)), "feature")
  expect_error(model_link_weights(links, c(depth = Inf)), "coefs")
  expect_error(model_link_weights(links, 1), "coefs")
  duplicate <- rep(c(depth = 1), 2)
  expect_error(model_link_weights(links, duplicate), "coefs")
  links$depth[1] <- Inf
  expect_error(model_link_weights(links, c(depth = 1)), "finite")
})
