# Which solver scores a graph when the caller names none (#73).

# Pages 3 to n each link to page 1, and pages 1 and 2 link to each other. With
# one share s = (1 - d) / n for every page's start:
#   x1 = s + d * x2 + d * (n - 2) * s   and   x2 = s + d * x1,
# hence x1 = s * (1 + d * (n - 1)) / (1 - d^2).
closed_pair <- function(n) {
  page <- sprintf("p%06d", seq_len(n))
  data.frame(from = page, to = c(page[c(2, 1)], rep(page[1], n - 2)))
}
closed_pair_scores <- function(n, d) {
  s <- (1 - d) / n
  x1 <- s * (1 + d * (n - 1)) / (1 - d^2)
  c(x1, s + d * x1, rep(s, n - 2))
}
# Lets igraph solve only with the solvers in `allowed`, and writes down which
# ones were asked. PRPACK must never run where it may not come back.
watch_solver <- function(allowed, answer = NULL, env = parent.frame()) {
  asked <- new.env(parent = emptyenv())
  asked$algo <- character(0)
  real <- .run_page_rank
  local_mocked_bindings(
    .run_page_rank = function(graph, algo, ...) {
      asked$algo <- c(asked$algo, algo)
      if (!algo %in% allowed) stop("asked ", algo)
      if (is.null(answer)) real(graph = graph, algo = algo, ...) else answer()
    },
    .env = env
  )
  asked
}
scores_of <- function(result) {
  result$pagerank[order(result$node_name)]
}

describe("the default solver", {
  it("is PRPACK only on a site small enough for the damping", {
    expect_true(.prpack_comes_back(127, 1 - 1e-9))
    expect_true(.prpack_comes_back(9000, 0.85))
    expect_false(.prpack_comes_back(9001, 0.85))
    expect_true(.prpack_comes_back(999, 0.95))
    expect_false(.prpack_comes_back(1001, 0.95))
    expect_false(.prpack_comes_back(128, 0.99))
  })

  it("never asks PRPACK above that size, and gives the exact scores", {
    asked <- watch_solver("arpack")
    n <- 1500
    for (d in c(0.95, 0.99, 0.999)) {
      result <- compute_pagerank(closed_pair(n), damping = d)
      expect_lt(sum(abs(scores_of(result) - closed_pair_scores(n, d))), 1e-10)
      convergence <- attr(result, "convergence")
      expect_true(convergence$algo %in% c("arpack", "power"))
      expect_gt(convergence$iters, 0)
      expect_true(convergence$tol_met)
    }
    expect_setequal(asked$algo, "arpack")
  })

  it("is PRPACK for a small site, as before", {
    asked <- watch_solver("prpack")
    result <- compute_pagerank(closed_pair(100), damping = 0.99)
    expect_equal(scores_of(result), closed_pair_scores(100, 0.99))
    expect_identical(attr(result, "convergence")$algo, "prpack")
    expect_identical(asked$algo, "prpack")
  })

  it("is the same for pagerank() and for a sweep over dampings", {
    watch_solver("arpack")
    links <- closed_pair(1500)
    expect_equal(
      scores_of(pagerank(links, clean_urls = FALSE, damping = 0.99)),
      closed_pair_scores(1500, 0.99)
    )
    swept <- damping_sensitivity(
      links, damping = c(0.95, 0.99), clean_urls = FALSE
    )
    for (d in c(0.95, 0.99)) {
      one <- swept[swept$damping == d, ]
      expect_equal(one$score[order(one$url)], closed_pair_scores(1500, d))
    }
  })

  it("takes weights, a prior and links backward to the right answer", {
    n <- 200
    set.seed(73)
    page <- sprintf("p%03d", seq_len(n))
    links <- data.frame(
      from = sample(page, 900, TRUE), to = sample(page[1:150], 900, TRUE),
      w = sample(c(0.25, 1, 3), 900, TRUE)
    )
    links <- links[!duplicated(links[1:2]) & links$from != links$to, ]
    prior <- data.frame(url = page[c(3, 50, 180)], weight = c(1, 5, 2))
    start <- numeric(n)
    start[c(3, 50, 180)] <- prior$weight
    for (back in c(FALSE, TRUE)) {
      ends <- links[c("from", "to")]
      if (back) ends <- links[c("to", "from")]
      right <- oracle_pagerank(
        oracle_transition(page, ends[[1]], ends[[2]], links$w,
          teleport = start
        ),
        0.99, start
      )
      result <- compute_pagerank(
        links, data.frame(node_name = page), damping = 0.99, weight_col = "w",
        prior_df = prior, reverse = back, prior_verbose = FALSE
      )
      expect_lt(sum(abs(scores_of(result) - right)), 1e-10)
      expect_false(attr(result, "convergence")$algo == "prpack")
    }
  })
})

describe("when ARPACK has no good answer, the default solver", {
  n <- 300
  finish <- function(answer) {
    watch_solver("arpack", answer)
    compute_pagerank(closed_pair(n), damping = 0.98)
  }
  # The scores as igraph returns them, in the order of the pages.
  as_answer <- function(x) {
    function() {
      list(vector = stats::setNames(x, closed_pair(n)$from), options = NULL)
    }
  }
  right <- closed_pair_scores(n, 0.98)

  it("goes on from a wrong or rough one until the scores are right", {
    answers <- list(
      wrong = c(3e15, -3e15, rep(0, n - 2)), nothing = rep(NaN, n),
      zero = numeric(n), rough = right + c(1e-6, -1e-6, rep(0, n - 2))
    )
    for (x in answers) {
      expect_silent(result <- finish(as_answer(x)))
      expect_lt(sum(abs(scores_of(result) - right)), 1e-10)
      expect_identical(attr(result, "convergence")$algo, "power")
      expect_gt(attr(result, "convergence")$iters, 1)
    }
  })

  it("does without one after an error, and says nothing of it", {
    failed <- function() {
      warning("igraph::page_rank computation failed: ARPACK", call. = FALSE)
      NULL
    }
    expect_silent(result <- finish(failed))
    expect_lt(sum(abs(scores_of(result) - right)), 1e-10)
    expect_identical(attr(result, "convergence")$algo, "power")
  })

  it("doesn't wait for ARPACK on a long ring of pages", {
    # One page of the ring has a second link, halfway across. ARPACK alone
    # would start over hundreds of times.
    page <- sprintf("p%03d", 1:600)
    from <- c(page, page[1])
    to <- c(page[-1], page[1], page[300])
    asked <- watch_solver("arpack")
    result <- compute_pagerank(data.frame(from = from, to = to), damping = 0.99)
    start <- rep(1 / 600, 600)
    right <- oracle_pagerank(oracle_transition(page, from, to), 0.99, start)
    expect_lt(sum(abs(scores_of(result) - right)), 1e-10)
    expect_identical(attr(result, "convergence")$algo, "power")
    expect_identical(asked$algo, "arpack")
  })

  it("stops with a message after a set number of steps", {
    stuck <- function(x) rev(x)
    expect_error(
      .iterate_scores(c(1, 0), stuck, damping = 0.999, max_rounds = 1200),
      paste(
        "No solver found the scores of this graph with a `damping` of 0.999:",
        "after 1,200 rounds"
      )
    )
  })
})

describe("what the caller sets", {
  it("keeps a solver that is named", {
    asked <- watch_solver(c("prpack", "arpack"))
    links <- closed_pair(300)
    for (algo in c("prpack", "arpack")) {
      result <- compute_pagerank(links, damping = 0.9, algo = algo)
      expect_equal(scores_of(result), closed_pair_scores(300, 0.9))
      expect_identical(attr(result, "convergence")$algo, algo)
    }
    expect_identical(asked$algo, c("prpack", "arpack"))
  })

  it("refuses a damping of 1 unless ARPACK is named", {
    ring <- data.frame(from = c("A", "B", "C"), to = c("B", "C", "A"))
    for (algo in c("auto", "prpack")) {
      expect_error(
        compute_pagerank(ring, damping = 1, algo = algo),
        "`damping` must be below 1, such as 0.99", fixed = TRUE
      )
    }
    expect_error(pagerank(ring, damping = 1, clean_urls = FALSE), "below 1")
    result <- compute_pagerank(ring, damping = 1, algo = "arpack")
    expect_equal(result$pagerank, rep(1 / 3, 3))
  })

  it("hears of weights igraph refuses, on a large site too", {
    for (n in c(50, 1500)) {
      links <- closed_pair(n)
      links$w <- c(-1, rep(1, n - 1))
      expect_warning(
        result <- compute_pagerank(
          links, damping = 0.99, weight_col = "w", weight_validation = "none"
        ),
        "igraph::page_rank computation failed"
      )
      expect_true(all(is.na(result$pagerank)))
    }
  })
})
