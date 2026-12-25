# When several arguments are wrong, the first failing check decides which
# message the caller sees. Pin that order and the exact wording.
expect_message_text <- function(expr, text) {
  err <- expect_error(expr)
  expect_identical(conditionMessage(err), text)
  expect_null(conditionCall(err))
  expect_s3_class(err, c("simpleError", "error", "condition"), exact = TRUE)
}

test_that("choice_sets reports the first problem in a fixed order", {
  impressions <- data.frame(
    impression_id = c("a", "a"), source = c("/", NA), n_shown = c(9, 9),
    clicked_link_id = c("absent", " ")
  )
  links <- data.frame(
    impression_id = c("z", NA), link_id = c("x", ""), selected = 1
  )
  links$bytes <- raw(2)
  check <- function(text) {
    expect_message_text(choice_sets(impressions, links), text)
  }
  id <- links$impression_id
  links$impression_id <- NULL
  check(paste(
    "links must be a data frame with unique column names including",
    "impression_id, link_id."
  ))
  links$impression_id <- id
  check("Reserved link feature name: source, is_exit or selected.")
  links$selected <- NULL
  check("Link features must be vectors supporting NA.")
  links$bytes <- NULL
  check("source must contain nonblank character strings.")
  impressions$source <- "/"
  check("links$impression_id must contain nonblank character strings.")
  links$impression_id <- "z"
  check("link_id must contain nonblank character strings.")
  links$link_id <- "x"
  check("Duplicate impression_id in impressions.")
  impressions$impression_id <- c("a", "b")
  check("Unknown impression_id in links.")
  links$impression_id <- "b"
  check("Duplicate link_id within an impression.")
  links$link_id <- c("x", "y")
  check("n_shown must match the number of links for each impression.")
  impressions$n_shown <- c(0, 2)
  check("clicked_link_id must contain nonblank character strings.")
  impressions$clicked_link_id <- c("absent", NA)
  check("Each clicked_link_id must be shown in its impression.")
  impressions$clicked_link_id <- NA
  expect_identical(choice_sets(impressions, links), data.frame(
    impression_id = c("a", "b", "b", "b"), source = "/",
    link_id = c(NA, "x", "y", NA), is_exit = c(TRUE, FALSE, FALSE, TRUE),
    selected = c(TRUE, FALSE, FALSE, TRUE)
  ))
})

test_that("reasonable_surfer reports the first problem in a fixed order", {
  choices <- data.frame(
    impression_id = "i", source = c("/", "/other", "/"),
    link_id = c("a", "a", NA), is_exit = c(TRUE, TRUE, TRUE),
    selected = c(TRUE, TRUE, FALSE), depth = c(1, NA, NA)
  )
  lambda <- -1
  cols <- "absent"
  check <- function(text) {
    expect_message_text(reasonable_surfer(choices, cols, lambda), text)
  }
  check("lambda must be one finite nonnegative number.")
  lambda <- 0
  check("Each impression must have exactly one TRUE in is_exit.")
  choices$is_exit <- c(FALSE, FALSE, TRUE)
  check("Each impression must have exactly one TRUE in selected.")
  choices$selected[2] <- FALSE
  check("Check link IDs, exits and source within each impression.")
  choices$link_id[2] <- "b"
  check("Check link IDs, exits and source within each impression.")
  choices$source <- "/"
  check("Supply unique link feature names present in the data.")
  cols <- "depth"
  check(paste(
    "Link feature depth must be plain numeric or logical with finite values."
  ))
  expect_message_text(
    reasonable_surfer(choices[3, ], cols),
    "Each impression must have exactly one TRUE in selected."
  )
})

test_that("model_link_weights reports the first problem in a fixed order", {
  links <- data.frame(source = c("/", NA), is_exit = NA, depth = c(1e200, NA))
  coefs <- c(1e200, 1)
  from <- c("source", "source")
  check <- function(text) {
    expect_message_text(model_link_weights(links, coefs, from), text)
  }
  check("Supply one from_col.")
  from <- "source"
  check("source must contain nonblank character strings.")
  links$source <- "/"
  check("Score only displayed links, without exit rows.")
  links$is_exit <- FALSE
  check("Supply finite coefs with unique names.")
  names(coefs) <- c("depth", "absent")
  check("Supply unique link feature names present in the data.")
  names(coefs)[2] <- "(Intercept)"
  check(paste(
    "Link feature depth must be plain numeric or logical with finite values."
  ))
  links$depth <- 1e200
  check("Nonfinite link utility. Check feature scales.")
  links$depth <- 1
  expect_identical(model_link_weights(links, coefs, from), c(0.5, 0.5))
})

test_that("browsing walks report the first problem in a fixed order", {
  edges <- data.frame(from = "A", to = "B", w = 0)
  exits <- 2
  dwell <- 0
  prior <- data.frame(url = "A", weight = -1)
  eps <- 0
  niter <- 0
  check <- function(text) {
    expect_message_text(compute_browserank(
      edges, exits, dwell,
      prior_df = prior, weight_col = "w", eps = eps, niter = niter
    ), text)
  }
  check("`eps` must be a single positive number or NULL.")
  eps <- 1e-12
  check("`niter` must be a single positive integer or NULL.")
  niter <- 10
  edges$w <- 1
  check("`exit_prob` must be a plain numeric vector with values in [0, 1].")
  exits <- stats::setNames(c(1, 1), c("A", "A"))
  check("`exit_prob` must name every graph vertex exactly once.")
  exits <- c(B = 1, A = 1)
  check("`dwell_time` must contain plain positive finite numeric means.")
  dwell <- c(A = 1, C = 1)
  check("`dwell_time` must name every graph vertex exactly once.")
  dwell <- c(B = 1, A = 3)
  check("`prior_df` must have finite nonnegative counts and a finite sum.")
  prior <- data.frame(url = c("A", "B"), weight = .Machine$double.xmax)
  check("`prior_df` must have finite nonnegative counts and a finite sum.")
  prior$weight <- c(1, 3)
  out <- compute_browserank(edges, exits, dwell, prior_df = prior)
  expect_identical(out$node_name, c("A", "B"))
  expect_identical(out$visit_share, c(0.25, 0.75))
  expect_equal(out$browserank, c(0.5, 0.5))
  expect_named(
    attributes(out), c("names", "class", "row.names", "convergence"),
    ignore.order = TRUE
  )
})

test_that("placement weights are normalized after their values are checked", {
  check <- .pr_validate_placement_weights
  expect_null(check(NULL))
  expect_identical(
    check(c(" NAV " = 1L, Content = 2L)), c(nav = 1L, content = 2L)
  )
  expect_message_text(
    check(stats::setNames(-1, "")),
    "`placement_weights` must be a named positive numeric vector."
  )
  expect_message_text(
    check(stats::setNames(c(-1, 1), c("bogus", "bogus"))),
    "`placement_weights` must contain finite positive values."
  )
  expect_error(
    check(stats::setNames(c(1, 1), c("bogus", "bogus"))),
    "must contain only: "
  )
  expect_message_text(
    check(c(nav = 1, NAV = 1)), "`placement_weights` names must be unique."
  )
})

test_that("ratios and weights must be one number in (0, 1]", {
  text <- "`share` must be a single number in (0, 1]."
  for (bad in list(NULL, "1", TRUE, numeric(), c(0.5, 0.5), NA_real_, NaN,
                   Inf, 0, -1, 1 + 1e-9)) {
    expect_message_text(.pr_assert_unit_scalar(bad, "share"), text)
  }
  expect_invisible(.pr_assert_unit_scalar(1L, "share"))
  expect_null(.pr_assert_unit_scalar(1e-300, "share"))
})

test_that("only fully named, evaluated grid arguments share a preparation", {
  static <- .grid_static_args
  expect_true(static(list()))
  expect_true(static(list(damping = 0.5, preset = list(damping = NULL))))
  expect_true(static(list(rurl_params = list(case = "keep"))))
  for (dynamic in list(
    list(0.5), list(damp = 0.5),
    stats::setNames(list(1, 2), c("damping", "damping")),
    list(damping = quote(x)), list(preset = list(unknown = 1)),
    list(preset = list(damping = quote(f()))),
    list(rurl_params = list(case = quote(f())))
  )) {
    expect_false(static(dynamic))
  }
})

describe("the cleaning switch and the link columns", {
  links <- data.frame(source = "A", target = "B")

  it("are checked before any work", {
    edges <- data.frame(from = "A", to = "B")
    for (fn in list(pagerank, hits, salsa)) {
      expect_error(fn(edges, clean_urls = NA), "`clean_urls` must be")
    }
    expect_error(
      simulate_changes(
        links, add_links_df = data.frame(from = "A", to = "C"),
        on_unknown_target = "error"
      ),
      "`edge_list_df` must have the columns `from` and `to`", fixed = TRUE
    )
  })
})
