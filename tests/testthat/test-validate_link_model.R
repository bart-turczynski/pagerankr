# Clicks drawn from a known link choice model. Each page keeps its links, so
# their features are the same in all its impressions. `beta` holds the link
# intercept and the coefficients of in_body and position; `products` is used
# for every second page instead. On long pages every link gains `long`.
made_up_clicks <- function(beta = c(-1.5, 1.2, -0.3), products = beta,
                           long = 0, pages = 60L, shown = 50L, seed = 1) {
  set.seed(seed)
  k <- 5L
  page <- rep(seq_len(pages), each = shown)
  n <- length(page)
  row <- rep(seq_len(n), each = k)
  slot <- rep(seq_len(k), n)
  body <- matrix(stats::runif(pages * k) < 0.5, pages)
  image <- matrix(stats::runif(pages * k) < 0.3, pages)
  at <- cbind(page[row], slot)
  is_long <- page[row] %% 3 == 0
  b <- cbind(beta, products)[, 1L + (page[row] %% 2 == 0)]
  utility <- matrix(
    b[1L, ] + b[2L, ] * body[at] + b[3L, ] * slot + long * is_long, k
  )
  chance <- rbind(exp(utility), 1)
  chance <- apply(chance, 2L, function(p) cumsum(p) / sum(p))
  pick <- 1L + colSums(sweep(chance, 2L, stats::runif(n), "<"))
  id <- paste0("i", seq_len(n))
  impressions <- data.frame(
    impression_id = id, source = paste0("/p", page), n_shown = k,
    clicked_link_id = ifelse(pick > k, NA, paste0("l", pick)),
    week = rep_len(1:4, n), product = page %% 2 == 0
  )
  links <- data.frame(
    impression_id = id[row], link_id = paste0("l", slot),
    in_body = body[at], position = slot, image = image[at], long = is_long,
    session = paste0("s", (row - 1L) %/% 2L)
  )
  list(
    choices = choice_sets(impressions, links),
    last_week = id[impressions$week == 4], products = id[impressions$product]
  )
}

used <- c("in_body", "position")
truth <- c("(Intercept)" = -1.5, in_body = 1.2, position = -0.3)
clicks <- made_up_clicks()

check <- function(coefs = truth, data = clicks, holdout = data$last_week, ...) {
  set.seed(2)
  validate_link_model(
    data$choices, used, holdout, coefs = coefs, n_boot = 400, ...
  )
}

measure <- function(v, name) v$measures[v$measures$measure == name, ]
misses <- function(rows, ideal = 0) {
  which(rows$lower > ideal | rows$upper < ideal)
}
# What a reader would find wrong: the parts with an interval that leaves out
# what a right model gives.
wrong_in <- function(v) {
  found <- c(
    rate = length(misses(measure(v, "click_rate_gap"))),
    slope = length(misses(measure(v, "calibration_slope"), 1)),
    calibration = length(misses(v$calibration)),
    features = length(misses(v$features))
  )
  names(found)[found > 0]
}

describe("validate_link_model() finds planted wrong models", {
  it("passes the model that made the clicks", {
    v <- check(check_cols = c("image", "long"))
    expect_identical(wrong_in(v), character())
    expect_gt(measure(v, "choice_gain")$lower, 0)
    expect_gt(measure(v, "link_gain")$lower, 0)
  })

  it("passes a fit of the right model, by time and by template", {
    for (part in c("last_week", "products")) {
      v <- check(NULL, holdout = clicks[[part]], check_cols = "image")
      expect_identical(wrong_in(v), character())
      expect_gt(measure(v, "link_gain")$lower, 0)
    }
    expect_identical(v$n_shared_sources, 0L)
  })

  it("finds a wrong sign", {
    v <- check(truth * c(1, -1, 1))
    expect_true(all(c("slope", "calibration", "features") %in% wrong_in(v)))
    bad <- v$features[misses(v$features), ]
    expect_true("in_body" %in% bad$feature[bad$about == "which link"])
  })

  it("finds swapped coefficients", {
    v <- check(stats::setNames(truth[c(1, 3, 2)], names(truth)))
    expect_true("features" %in% wrong_in(v))
    expect_lt(measure(v, "link_gain")$upper, 0)
  })

  it("finds coefficients that are twice or half as large", {
    expect_lt(measure(check(truth * c(1, 2, 2)), "calibration_slope")$upper, 1)
    expect_equal(
      measure(check(truth * c(1, 2, 2)), "calibration_slope")$estimate,
      measure(check(), "calibration_slope")$estimate / 2
    )
    v <- check(truth * c(1, 0.5, 0.5))
    expect_gt(measure(v, "calibration_slope")$lower, 1)
  })

  it("finds a wrong click rate, and nothing wrong about which link", {
    v <- check(truth + c(0.5, 0, 0))
    expect_true("rate" %in% wrong_in(v))
    expect_false("slope" %in% wrong_in(v))
    expect_identical(misses(v$features), integer())
    expect_equal(measure(v, "link_log_loss"), measure(check(), "link_log_loss"))
  })

  it("finds a feature that the model leaves out", {
    set.seed(3)
    v <- validate_link_model(
      clicks$choices, "in_body", clicks$last_week, check_cols = "position"
    )
    bad <- v$features[misses(v$features), ]
    expect_identical(unique(bad$feature), "position")
    expect_false(unique(bad$in_model))
    expect_lt(bad$gap[bad$about == "which link"], 0)
  })

  it("finds a left out feature that all links of a page share", {
    v <- check(data = made_up_clicks(long = 1), check_cols = "long")
    bad <- v$features[misses(v$features), ]
    expect_identical(bad$feature, "long")
    expect_identical(bad$about, "whether")
    expect_gt(bad$gap, 0)
  })

  it("finds a template where visitors behave differently", {
    mixed <- made_up_clicks(products = c(-1.5, -0.8, 0.3))
    v <- check(NULL, mixed, mixed$products)
    expect_true(all(c("slope", "features") %in% wrong_in(v)))
    expect_lt(measure(v, "link_gain")$upper, 0)
  })
})

describe("errors that cancel each other out", {
  # Two links on every page, half of the impressions clicked. Among the clicks
  # the top link gets 95 in 100 on products and 65 in 100 on guides.
  n <- 2000L
  page <- rep(seq_len(100L), each = n / 100)
  product <- page > 50
  clicked <- rep(c(TRUE, FALSE), n / 2)
  set.seed(5)
  top <- stats::runif(n) < ifelse(product, 0.95, 0.65)
  id <- paste0("i", seq_len(n))
  choice <- ifelse(top, "a", "b")
  choices <- choice_sets(
    data.frame(
      impression_id = id, source = paste0("/p", page), n_shown = 2,
      clicked_link_id = ifelse(clicked, choice, NA)
    ),
    data.frame(
      impression_id = rep(id, each = 2), link_id = c("a", "b"),
      top = c(1, 0), product = rep(product, each = 2),
      top_on_product = rep(product, each = 2) * c(1, 0)
    )
  )
  # The share over both kinds of page, known and not taken from the clicks.
  share <- 0.8
  pooled <- c("(Intercept)" = log((1 - share)), top = stats::qlogis(share))
  held <- id[-(1:2)]

  it("stay hidden without the product of the two features", {
    set.seed(6)
    v <- validate_link_model(choices, "top", held, coefs = pooled,
                             check_cols = "product", n_boot = 400)
    expect_identical(wrong_in(v), character())
  })

  it("show with it, and in a template of its own", {
    set.seed(6)
    v <- validate_link_model(choices, "top", held, coefs = pooled,
                             check_cols = "top_on_product", n_boot = 400)
    bad <- v$features[misses(v$features), ]
    expect_true("top_on_product" %in% bad$feature)
    expect_gt(bad$gap[bad$feature == "top_on_product"][1L], 0)
    v <- validate_link_model(choices, "top", id[product], coefs = pooled,
                             n_boot = 400)
    expect_true("features" %in% wrong_in(v))
  })
})

describe("the numbers of validate_link_model()", {
  # Two pages by hand: links of utility 0 and log(3), and one link of 0.
  small <- choice_sets(
    data.frame(
      impression_id = letters[1:8], source = rep(c("/a", "/b"), 4),
      n_shown = rep(c(2, 1), 4),
      clicked_link_id = c("x", "x", "y", NA, "y", "x", NA, NA)
    ),
    data.frame(
      impression_id = c("a", "a", "b", "c", "c", "d", "e", "e", "f", "g", "g",
                        "h"),
      link_id = c("x", "y", "x")[rep(1:3, 4)],
      top = c(FALSE, TRUE, FALSE)[rep(1:3, 4)]
    )
  )
  coefs <- c("(Intercept)" = 0, top = log(3))
  v <- validate_link_model(small, "top", letters[3:8], coefs = coefs,
                           n_boot = 100)
  value <- function(name) measure(v, name)$estimate

  it("match a calculation by hand", {
    # /a: exit 1/5, x 1/5, y 3/5. /b: exit 1/2, x 1/2. Held out: y, y and
    # exit on /a, x and two exits on /b.
    expect_equal(
      value("choice_log_loss"),
      -(2 * log(3 / 5) + log(1 / 5) + 3 * log(1 / 2)) / 6
    )
    expect_equal(value("link_log_loss"), -2 * log(3 / 4) / 3)
    expect_equal(value("link_log_loss_baseline"), 2 * log(2) / 3)
    expect_equal(value("click_rate"), 0.5)
    expect_equal(
      value("click_gain"),
      value("choice_gain") - value("click_rate") * value("link_gain")
    )
    expect_equal(value("click_rate_predicted"), (3 * 0.8 + 3 * 0.5) / 6)
    # Only `y` was clicked where there was a choice: no finite slope is best.
    expect_true(is.na(value("calibration_slope")))
    expect_equal(v$features$about, c("which link", "whether"))
    expect_equal(v$features$observed, c(2 / 3, 2 * 0.75 / 3))
    expect_equal(v$features$expected, c(2 * 0.75 / 3, 0.75 * 2.4 / 3.9))
    expect_identical(v$split$n_impressions, c(2L, 6L))
    expect_identical(v$split$n_clicks, c(2L, 3L))
    expect_identical(v$n_shared_sources, 2L)
  })

  it("compare with a model without features fitted to the rest", {
    fitted <- clicks$choices[!clicks$choices$impression_id %in%
                               clicks$last_week, ]
    fitted$none <- 0
    a <- reasonable_surfer(fitted, "none", lambda = 1)[[1L]]
    held <- clicks$choices[clicks$choices$impression_id %in%
                             clicks$last_week, ]
    clicked <- !held$selected[held$is_exit]
    loss <- log1p(5 * exp(a)) - clicked * a
    expect_equal(
      measure(check(), "choice_log_loss_baseline")$estimate, mean(loss),
      tolerance = 1e-6
    )
  })

  it("give the slope that fits the held-out clicks best", {
    held <- clicks$choices[clicks$choices$impression_id %in%
                             clicks$last_week & !clicks$choices$is_exit, ]
    held <- held[held$impression_id %in% held$impression_id[held$selected], ]
    held$u <- 1.2 * held$in_body - 0.3 * held$position
    fit <- survival::clogit(selected ~ u + strata(impression_id), held)
    v <- check()
    expect_equal(
      measure(v, "calibration_slope")$estimate, unname(stats::coef(fit)),
      tolerance = 1e-6
    )
  })

  it("add up over the groups of links", {
    v <- check()
    expect_identical(sum(v$calibration$n_links), v$split$n_links[2L])
    expect_identical(sum(v$calibration$n_clicks), v$split$n_clicks[2L])
    expect_false(is.unsorted(v$calibration$predicted))
    expect_equal(
      sum(v$calibration$predicted * v$calibration$n_links),
      measure(v, "click_rate_predicted")$estimate * v$split$n_impressions[2L]
    )
    expect_identical(nrow(check(n_bins = 1)$calibration), 1L)
  })

  it("don't depend on the order of the rows or on the held-out clicks", {
    set.seed(4)
    mixed <- clicks
    mixed$choices <- mixed$choices[sample.int(nrow(mixed$choices)), ]
    v <- check(NULL)
    expect_equal(check(NULL, mixed)$coefs, v$coefs)
    expect_equal(check(NULL, mixed)$measures$estimate, v$measures$estimate)
    # Move every held-out click to the exit: the fit has to stay the same.
    held <- mixed$choices$impression_id %in% mixed$last_week
    mixed$choices$selected[held] <- mixed$choices$is_exit[held]
    expect_equal(check(NULL, mixed)$coefs, v$coefs)
  })

  it("count impressions without links and leave them out", {
    more <- clicks
    more$choices <- rbind(more$choices, transform(
      more$choices[more$choices$is_exit, ][1:2, ], impression_id = c("n", "o"),
      selected = TRUE
    ))
    v <- check(data = more, holdout = c(more$last_week, "n"))
    expect_identical(v$split$n_without_links, c(1L, 1L))
    expect_equal(v$measures, check()$measures)
  })
})

describe("links at the edges of what a model can say", {
  it("keep their probabilities with very large utilities", {
    # The same model with features on another scale, up to a utility of 3000.
    far <- clicks
    far$choices$position[clicks$choices$position == 5] <- -1e4
    v <- check(data = far)
    expect_false(anyNA(v$measures$estimate))
    expect_lt(max(v$calibration$predicted), 1 + 1e-9)
    expect_equal(
      sum(v$calibration$predicted * v$calibration$n_links),
      measure(v, "click_rate_predicted")$estimate * v$split$n_impressions[2L]
    )
    expect_lte(nrow(v$calibration), 10L)
    # No link has any chance: one group, and every click is a surprise.
    v <- check(truth - c(1500, 0, 0))
    expect_identical(nrow(v$calibration), 1L)
    expect_gt(v$calibration$lower, 0)
  })

  it("show a link that nobody clicks as wrong", {
    n <- 1000L
    id <- paste0("i", seq_len(n))
    footer <- choice_sets(
      data.frame(impression_id = id, source = paste0("/p", seq_len(n) %% 40),
                 n_shown = 2, clicked_link_id = rep(c("main", NA), n / 2)),
      data.frame(impression_id = rep(id, each = 2), body = c(1, 0),
                 link_id = c("main", "foot"))
    )
    v <- validate_link_model(footer, "body", id[-(1:80)], n_boot = 100,
                             cluster_col = "impression_id",
                             coefs = c("(Intercept)" = -3.3, body = 2.5))
    expect_identical(v$calibration$n_clicks[1L], 0L)
    expect_lt(v$calibration$upper[1L], 0)
    expect_true("features" %in% wrong_in(v))
  })

  it("share a group when the model gives them the same chance", {
    flat <- check(truth * c(1, 0, 0))
    expect_identical(nrow(flat$calibration), 1L)
    by_body <- check(truth * c(1, 1, 0), cluster_col = "impression_id")
    expect_lte(nrow(by_body$calibration), 60L)
    predicted <- signif(by_body$calibration$predicted, 6)
    expect_identical(anyDuplicated(predicted), 0L)
  })

  it("come in fewer groups with few clusters or few clicks", {
    few_pages <- made_up_clicks(pages = 12, shown = 250)
    expect_identical(nrow(check(data = few_pages)$calibration), 3L)
    few_clicks <- made_up_clicks(beta = c(-4.5, 1.2, -0.3))
    v <- check(truth - c(3, 0, 0), few_clicks)
    expected <- sum(v$calibration$predicted * v$calibration$n_links)
    expect_lte(nrow(v$calibration), max(1, expected / 10))
  })
})

describe("the intervals of validate_link_model()", {
  it("are as wide as theory says", {
    # Impressions are independent here, so the rate has a known error.
    v <- check(cluster_col = "impression_id")
    rate <- measure(v, "click_rate")
    n <- v$split$n_impressions[2L]
    error <- sqrt(rate$estimate * (1 - rate$estimate) / n)
    expect_equal((rate$upper - rate$lower) / 2, stats::qnorm(0.975) * error,
                 tolerance = 0.1)

    reach <- function(...) {
      .interval_reach(c(0, 0, 0), drawn, conf_level = 0.95, ...)
    }
    set.seed(9)
    drawn <- matrix(stats::rnorm(3e4), ncol = 3)
    none <- c(0, 0, 0)
    many <- rep(1e6, 3)
    expect_equal(reach(many, none, FALSE), rep(1.96, 3), tolerance = 0.03)
    # Together, each has to hold in 0.95^(1/3) of cases.
    expect_equal(reach(many, none, TRUE), rep(2.388, 3), tolerance = 0.03)
    # Five clusters: the t interval of a mean of five.
    expect_equal(
      reach(rep(5, 3), none, FALSE),
      rep(stats::qt(0.975, 4) * sqrt(5 / 4), 3), tolerance = 0.03
    )
    # Never narrower than chance.
    some <- c(0, 3, 0)
    expect_equal(reach(many, some, FALSE), c(1.96, 5.88, 1.96),
                 tolerance = 0.03)
    expect_equal(reach(many, some, TRUE), 2.388 * c(1, 3, 1), tolerance = 0.03)
    # Up to 1 in 20 resamples can be missing.
    drawn[1:500, 1] <- NA
    drawn[1:501, 2] <- NA
    expect_identical(is.na(reach(many, none, FALSE)), c(FALSE, TRUE, FALSE))
  })

  it("count the clusters behind each row", {
    # With few clicks some pages have none, and those say nothing about links.
    few <- made_up_clicks(beta = c(-4.5, 1.2, -0.3))
    v <- check(truth - c(3, 0, 0), few, check_cols = "image")
    held <- few$choices[few$choices$impression_id %in% few$last_week, ]
    ids <- held$impression_id[held$selected & !held$is_exit]
    held <- held[held$impression_id %in% ids & !held$is_exit, ]
    mixed <- tapply(held$image, held$source, function(x) any(x) && !all(x))
    row <- v$features$feature == "image" & v$features$about == "which link"
    expect_identical(v$features$n_clusters[row], sum(mixed))
    expect_lt(sum(mixed), 50L)
  })

  it("come out the same after the same seed", {
    expect_identical(check(), check())
  })

  it("widen when the clicks of a cluster go together", {
    # Every impression four times over adds no information.
    held <- clicks$choices[clicks$choices$impression_id %in%
                             clicks$last_week, ]
    copies <- lapply(1:4, function(i) {
      transform(held, impression_id = paste0(impression_id, "-", i))
    })
    rest <- clicks$choices[!clicks$choices$impression_id %in%
                             clicks$last_week, ]
    many <- do.call(rbind, c(list(rest), copies))
    ids <- setdiff(many$impression_id, rest$impression_id)
    width <- function(...) {
      m <- measure(check(data = list(choices = many), holdout = ids, ...),
                   "link_log_loss")
      m$upper - m$lower
    }
    once <- measure(check(), "link_log_loss")
    expect_equal(width(), once$upper - once$lower)
    expect_lt(width(cluster_col = "impression_id"), 0.8 * width())
  })

  it("rejects a missing cluster beside a literal NA", {
    choices <- data.frame(session = c(NA, "NA", "\u00e9"))
    expect_error(
      .impression_clusters(choices, "session", rep(TRUE, 3), 1:3),
      "missing ones"
    )
  })

  it("take clusters from another column of the links", {
    v <- check(cluster_col = "session")
    expect_gt(v$measures$n_clusters[1L], 60L)
    expect_error(check(cluster_col = "image"), "one value for all links")
    expect_error(check(cluster_col = "nope"), "cluster_col")
    gone <- clicks
    gone$choices$session[gone$choices$source == "/p1"] <- NA
    expect_error(check(data = gone, cluster_col = "session"), "missing ones")
  })

  # One link for each impression, or two when `u` has two columns.
  alone <- function(clicked, u) {
    u <- as.matrix(u)
    k <- ncol(u)
    n <- nrow(u)
    id <- paste0("i", seq_len(n))
    list(choices = choice_sets(
      data.frame(
        impression_id = c(id, "x", "y"), source = c(id, "x", "y"), n_shown = k,
        clicked_link_id = c(clicked, "l1", NA)
      ),
      data.frame(
        impression_id = rep(c(id, "x", "y"), each = k),
        link_id = paste0("l", seq_len(k)), u = c(t(u), rep(0, 2 * k))
      )
    ), held = id)
  }

  it("leave room for the clicks that a right model would give", {
    # 100 pages, each clicked with a chance of about 1 in 100: none was.
    data <- alone(rep(NA, 100), stats::qlogis(rep(c(0.009, 0.011), 50)))
    set.seed(7)
    v <- validate_link_model(data$choices, "u", data$held,
                             coefs = c("(Intercept)" = 0, u = 1), n_boot = 400)
    expect_identical(misses(measure(v, "click_rate_gap")), integer())
    expect_false(anyNA(v$calibration$lower))
    expect_identical(misses(v$calibration), integer())
    losses <- c("choice_log_loss", "choice_gain", "click_gain", "click_rate")
    quiet <- v$measures[v$measures$measure %in% losses, ]
    expect_true(all(is.na(quiet$lower)))
    expect_identical(quiet$n_clusters, rep(100L, 4L))
  })

  # Two links and `pages * times` impressions, half of them clicked, with the
  # chance `share` of the second link and `second` of the clicks on it.
  two_links <- function(second, share, pages, times, x = 0:1, ...) {
    n <- pages * times
    link <- rep(c("l1", "l2"), c(n / 2 - second, second))
    id <- paste0("i", seq_len(n + 2L))
    page <- paste0("/p", rep(seq_len(pages), each = times))
    choices <- choice_sets(
      data.frame(
        impression_id = id, source = c(page, "/x", "/y"), n_shown = 2,
        clicked_link_id = c(c(rbind(link, NA)), "l1", NA)
      ),
      data.frame(
        impression_id = rep(id, each = 2), link_id = c("l1", "l2"),
        x = x, large = 1e8 + x
      )
    )
    set.seed(7)
    validate_link_model(
      choices, "x", id[seq_len(n)], n_boot = 1000,
      coefs = c("(Intercept)" = log(1 - share), x = stats::qlogis(share)), ...
    )
  }

  it("allow for pages where all visitors do the same", {
    # Each of 100 pages has one link for all its clicks, the second one with a
    # chance of 1 in 100. None has it in more than a third of such cases.
    v <- two_links(0, 0.01, 100, 20)
    expect_identical(misses(v$calibration), integer())
    expect_identical(misses(v$features), integer())
    # If nothing ties impressions together, 0 of 1000 is too few.
    v <- two_links(0, 0.01, 100, 20, cluster_col = "impression_id")
    expect_true("features" %in% wrong_in(v))
  })

  # Pages with one link each, seen `times` times, that the model expects to be
  # clicked with the chance `p`. `clicked` has one value for each impression.
  one_link <- function(clicked, p, times, ...) {
    page <- rep(seq_len(length(p) / times), each = times)
    id <- as.character(seq_len(length(p) + 2L))
    choices <- choice_sets(
      data.frame(
        impression_id = id, source = as.character(c(page, 0, 0)), n_shown = 1,
        clicked_link_id = ifelse(c(clicked, TRUE, FALSE), "l1", NA)
      ),
      data.frame(impression_id = id, link_id = "l1",
                 u = c(stats::qlogis(p), 0, 0))
    )
    set.seed(1)
    validate_link_model(choices, "u", id[seq_along(p)], n_boot = 400,
                        coefs = c("(Intercept)" = 0, u = 1), ...)
  }

  it("allow for such pages when their predictions differ a little", {
    # One draw for each page of 20. On 50 pages the chance of a click is about
    # 1 in 50: no click at all on any of them has a chance of 36 in 100.
    rare <- rep(c(TRUE, FALSE), each = 1000)
    set.seed(11)
    chances <- list(
      same = 0.02, by_page = rep(c(0.019, 0.021), each = 20),
      nearly = 0.02 + rep(c(0, 1e-9), each = 20),
      within_pages = stats::runif(1000, 0.01, 0.05)
    )
    for (rare_chance in chances) {
      p <- c(rep_len(rare_chance, 1000), rep(0.9999, 1000))
      v <- one_link(!rare, p, 20)
      expect_identical(wrong_in(v), character())
      expect_false(anyNA(v$calibration$lower))
    }
    v <- one_link(!rare, p, 20, cluster_col = "impression_id")
    expect_identical(wrong_in(v), c("rate", "calibration", "features"))
  })

  it("stay narrow when visitors of a page don't act alike", {
    # 0.04 predicted, 0.015 true.
    for (times in c(60, 600)) {
      set.seed(12)
      clicked <- stats::runif(60 * times) < 0.015
      v <- one_link(clicked, rep(0.04, 60 * times), times)
      expect_identical(wrong_in(v), c("rate", "calibration"))
    }
    # The clicks on half of the pages show it for the others, without a click.
    p <- rep(c(0.5, 0.03), each = 1000)
    set.seed(13)
    v <- one_link(stats::runif(2000) < p & p > 0.1, p, 20)
    expect_identical(v$calibration$n_clicks[1L], 0L)
    expect_lt(v$calibration$upper[1L], 0)
    expect_true("features" %in% wrong_in(v))
  })

  it("get narrower click by click", {
    # Clicks on pages of their own, where the model expects 144.
    width <- vapply(0:12, function(n) {
      v <- one_link(seq_len(3600) %in% (60 * seq_len(n)), rep(0.04, 3600), 60)
      v$calibration$upper - v$calibration$lower
    }, 0)
    expect_true(all(diff(width) < 0))
    expect_true(all(width[-1L] / width[-13L] > 0.65))
    expect_lt(width[13L], width[1L] / 2)
  })

  it("know how alike visitors of a page act", {
    page <- rep(1:200, each = 20)
    alike <- function(clicked, p = 0.3, cluster = page) {
      .clicks_alike(data.frame(clicked = clicked, p_click = p, cluster))
    }
    set.seed(14)
    by_page <- stats::runif(200)[page]
    own <- stats::runif(4000)
    expect_identical(alike(by_page < 0.3), 1)
    expect_lt(alike(own < 0.3), 0.02)
    # Half of the visitors do as their page does: a quarter of the pairs.
    follow <- stats::runif(4000) < 0.5
    expect_equal(alike(ifelse(follow, by_page, own) < 0.3), 0.25,
                 tolerance = 0.2)
    # A model that is wrong everywhere doesn't make them alike.
    expect_equal(alike(own < 0.3, 0.6), alike(own < 0.3), tolerance = 0.01)
    # The made-up event counts as much as one of the others, which are 1/4 each
    # here: 7, 3, 7 and 3 clicks on 4 pages of 10, where 5 are expected.
    clicked <- rep(c(TRUE, FALSE, TRUE, FALSE, TRUE), c(7, 10, 10, 10, 3))
    expect_equal(alike(clicked, 0.5, rep(1:4, each = 10)),
                 (4 * (2^2 - 10 / 4) + 9 / 4) / (4 * 9 * 10 / 4 + 9 / 4))
    # Nothing to learn from.
    expect_identical(alike(logical(4000)), 1)
    expect_identical(alike(own < 0.3, cluster = 1:4000), 1)
  })

  it("are those of a t test for the mean of independent clusters", {
    # All impressions of a page do the same, on 70 of 200 pages a click.
    clicked <- rep(rep(c(TRUE, FALSE), c(70, 130)), each = 10)
    id <- paste0("i", 1:2002)
    choices <- choice_sets(
      data.frame(
        impression_id = id, n_shown = 1,
        source = c(rep(paste0("/p", 1:200), each = 10), "/x", "/y"),
        clicked_link_id = ifelse(c(clicked, TRUE, FALSE), "l1", NA)
      ),
      data.frame(impression_id = id, link_id = "l1", x = 1)
    )
    set.seed(9)
    v <- validate_link_model(choices, "x", id[1:2000], n_boot = 4000,
                             coefs = c("(Intercept)" = 0, x = 0))
    rate <- measure(v, "click_rate_gap")
    test <- stats::t.test(rep(c(0.5, -0.5), c(70, 130)))$conf.int
    expect_equal(c(rate$lower, rate$upper), as.vector(test), tolerance = 0.05)
  })

  it("never fall below what chance alone needs", {
    v <- two_links(3, 0.083, 200, 1)
    error <- sqrt(0.083 * (1 - 0.083) / 100)
    expect_gte(v$features$upper - v$features$gap, 1.96 * error)
    expect_identical(misses(v$features), integer())
  })

  it("don't change when a feature gets a constant added", {
    v <- two_links(0, 0.001, 2000, 1, check_cols = "large")
    expect_equal(v$features$gap[2L], v$features$gap[1L], tolerance = 1e-6)
    expect_equal(v$features$upper[2L], v$features$upper[1L], tolerance = 1e-6)
    expect_equal(v$features$observed[2L], 1e8)
  })

  it("take the slope's chance error from a right model", {
    v <- two_links(50, 0.1, 200, 1)
    slope <- measure(v, "calibration_slope")
    expect_equal(slope$estimate, 0, tolerance = 1e-6)
    error <- 1 / sqrt(100 * 0.1 * 0.9 * stats::qlogis(0.1)^2)
    expect_gte(slope$upper, 1.96 * error)
  })

  it("exist for links that are certain to be clicked", {
    data <- alone(rep("l1", 50), matrix(0, 50, 2))
    expect_silent(v <- validate_link_model(
      data$choices, "u", data$held, coefs = c("(Intercept)" = 1000, u = 1),
      n_boot = 100
    ))
    expect_false(anyNA(v$calibration$lower))
  })

  it("don't put a model outside for rounding alone", {
    data <- alone(rep(c("l1", "l2"), 50), matrix(0, 100, 2))
    for (a in c(1000, 36.5, log(1e15 / 3))) {
      v <- validate_link_model(data$choices, "u", data$held, n_boot = 100,
                               coefs = c("(Intercept)" = a, u = 1))
      expect_identical(misses(v$calibration), integer())
      expect_identical(
        misses(v$measures[v$measures$measure == "click_rate_gap", ]), integer()
      )
    }
  })

  it("don't depend on a constant that the intercept takes back", {
    u <- cbind(rep(c(1, 0), 50), 0)
    check_shifted <- function(shift) {
      data <- alone(rep(c("l1", "l1", "l2", NA), 25), u + shift)
      set.seed(7)
      v <- validate_link_model(data$choices, "u", data$held, n_boot = 100,
                               coefs = c("(Intercept)" = -1 - shift, u = 1))
      expect_false(anyNA(v$measures$estimate))
      v$measures
    }
    expect_equal(check_shifted(1e12), check_shifted(0))
    data <- alone(rep(c("l1", "l2"), 50), matrix(1e16, 100, 2))
    v <- validate_link_model(data$choices, "u", data$held, n_boot = 100,
                             coefs = c("(Intercept)" = -1e16, u = 1))
    expect_equal(measure(v, "link_log_loss")$estimate, log(2))
    expect_equal(measure(v, "link_gain")$estimate, 0)
  })

  it("exist for features when a click is next to impossible", {
    data <- alone(rep(c("l1", NA), 50), rep(c(0, 1), 50))
    v <- validate_link_model(data$choices, "u", data$held, n_boot = 100,
                             coefs = c("(Intercept)" = -40, u = 1))
    predicted <- measure(v, "click_rate_predicted")$estimate
    expect_equal(predicted / mean(exp(c(-40, -39))), 1)
    expect_equal(v$features$expected, stats::plogis(1))
  })

  it("are missing for a slope that many resamples don't have", {
    # The preferred link wins 99 times in 100: no resample without the odd one
    # has a slope that fits best.
    u <- matrix(c(log(3), 0), 100, 2, byrow = TRUE)
    data <- alone(rep(c("l1", "l2"), c(99, 1)), u)
    set.seed(8)
    v <- validate_link_model(data$choices, "u", data$held,
                             coefs = c("(Intercept)" = 0, u = 1), n_boot = 400)
    slope <- measure(v, "calibration_slope")
    expect_equal(slope$estimate, stats::qlogis(0.99) / log(3), tolerance = 1e-6)
    expect_true(is.na(slope$lower))
  })

  it("find a slope far from 1", {
    u <- cbind(c(1, rep(0.001, 99)), 0)
    data <- alone(rep(c("l1", "l2"), c(80, 20)), u)
    v <- validate_link_model(data$choices, "u", data$held,
                             coefs = c("(Intercept)" = 0, u = 1), n_boot = 100)
    b <- measure(v, "calibration_slope")$estimate
    expect_equal(99 * stats::plogis(b / 1000), 79, tolerance = 1e-6)

    u <- matrix(c(1e-9, 0), 150, 2, byrow = TRUE)
    data <- alone(rep(c("l1", "l2"), c(100, 50)), u)
    v <- validate_link_model(data$choices, "u", data$held,
                             coefs = c("(Intercept)" = 0, u = 1), n_boot = 100)
    b <- measure(v, "calibration_slope")$estimate
    expect_equal(b * 1e-9, log(2), tolerance = 1e-6)

    # Equal links but for rounding: 0.3 - 3 * 0.1 is not quite 0.
    data$choices$v <- 0.3 * (data$choices$u > 0)
    data$choices$w <- 0.1 * (data$choices$u > 0)
    v <- validate_link_model(data$choices, c("v", "w"), data$held, n_boot = 100,
                             coefs = c("(Intercept)" = 0, v = 1, w = -3))
    expect_true(is.na(measure(v, "calibration_slope")$estimate))
  })

  it("are missing with one cluster or without clicks", {
    one <- clicks$choices$impression_id[clicks$choices$source == "/p1"]
    v <- check(holdout = unique(one))
    expect_true(all(is.na(v$measures$lower)))
    expect_true(all(is.na(v$calibration$lower)))
    expect_false(anyNA(v$measures$estimate[1:3]))

    exits <- clicks$choices$impression_id[
      clicks$choices$is_exit & clicks$choices$selected
    ]
    v <- check(holdout = intersect(clicks$last_week, exits))
    expect_identical(measure(v, "click_rate")$estimate, 0)
    expect_true(is.na(measure(v, "link_gain")$estimate))
    expect_true(is.na(measure(v, "calibration_slope")$estimate))
    expect_true(all(is.na(v$features$gap)))
  })
})

describe("validate_link_model() refuses what it can't check", {
  it("needs a holdout that leaves links on both sides", {
    ids <- unique(clicks$choices$impression_id)
    expect_error(check(holdout = "unknown"), "not in choices: unknown")
    expect_error(check(holdout = ids), "in the rest")
    expect_error(check(holdout = character()), "in the rest")
    expect_error(check(holdout = 1:3), "holdout")
  })

  it("needs coefficients for the features", {
    expect_error(check(truth[-1]), "(Intercept), in_body, position",
                 fixed = TRUE)
    expect_error(check(c(truth, image = 1)), "coefs must hold")
    expect_identical(check(truth[3:1])$coefs, truth)
  })

  it("needs settings that make sense", {
    expect_error(check(n_boot = 10), "n_boot")
    expect_error(check(n_bins = 1.5), "n_bins")
    expect_error(check(conf_level = 95), "conf_level")
    expect_error(check(lambda = -1), "lambda")
    expect_error(check(check_cols = "in_body"), "feature")
    expect_error(check(check_cols = "session"), "session")
  })

  it("needs clicks and exits for the baseline without a penalty", {
    exits <- with(clicks$choices, impression_id[is_exit & selected])
    expect_error(check(holdout = setdiff(clicks$choices$impression_id, exits),
                       lambda = 0), "with and without a click")
  })
})

it("prints the three tables", {
  expect_output(print(check()), "Held out: 750 impressions on 60 pages")
  expect_output(print(check()), "calibration_slope")
  expect_output(print(check()), "which link")
})
