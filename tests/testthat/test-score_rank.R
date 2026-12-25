# Ranking pages by score: noise of the solver must not rank equal pages apart.

# Runs `code` with every score moved by up to `size` of itself, up or down, as
# another processor would move it.
with_noise <- function(size, code) {
  solve <- .run_page_rank
  local_mocked_bindings(.run_page_rank = function(...) {
    out <- solve(...)
    x <- out$vector
    out$vector[] <- x *
      (1 + size * rep_len(c(1, -1, 0.3, -0.6, 0.1), length(x)))
    out
  })
  force(code)
}

describe("the level of a score", {
  it("numbers scores from the lowest up and shares a level between equals", {
    expect_identical(.score_level(c(3, 1, 2, 3)), c(3L, 1L, 2L, 3L))
    expect_identical(.score_level(c(0.3, 0.1 + 0.2, 0.1)), c(2L, 2L, 1L))
  })

  it("keeps a missing score missing", {
    expect_identical(.score_level(c(2, NA, 1, NaN)), c(2L, NA, 1L, NA))
    expect_identical(.score_level(c(NA_real_, NA_real_)), c(NA_integer_, NA))
    expect_identical(.score_level(numeric(0)), integer(0))
    expect_identical(.score_level(5), 1L)
  })

  it("does not depend on the scale of the scores or on their order", {
    x <- c(0.5, 0.25, 0.25 * (1 + 1e-12), 1e-7, 0)
    expect_identical(.score_level(x), c(4L, 3L, 3L, 2L, 1L))
    expect_identical(.score_level(x * 1e6), .score_level(x))
    expect_identical(.score_level(rev(x)), rev(.score_level(x)))
  })

  it("splits scores further apart than the solver's error", {
    gap <- 10 * .score_tolerance
    expect_identical(.score_level(0.5 * c(1, 1 + gap)), c(1L, 2L))
    expect_identical(.score_level(0.5 * c(1, 1 + gap / 1000)), c(1L, 1L))
  })

  it("takes a score far below the average for zero", {
    # ARPACK returns something like 1e-19 for a page no visitor reaches.
    expect_identical(.score_level(c(0.6, 0.4, 0, 1e-19)), c(3L, 2L, 1L, 1L))
  })

  it("reads infinite and negative values without mixing them up", {
    expect_identical(
      .score_level(c(Inf, 1, -Inf, Inf, -1)), c(4L, 3L, 1L, 4L, 2L)
    )
    expect_identical(.score_level(c(0, 0, 0)), rep(1L, 3L))
  })

  it("takes the error of a change from the scores behind it", {
    # Both pages gain 1e-4. The noise in the change of the large score is far
    # more than a billionth of the change, and of the small score.
    before <- c(0.8, 1e-3, 1e-3)
    change <- c(1e-4 + 1e-11, 1e-4, 2e-4)
    expect_identical(
      .score_level(change, .score_size(before)), c(1L, 1L, 2L)
    )
    expect_identical(.score_level(c(0, Inf), c(1, Inf)), 1:2)
  })

  it("has no rounding edge that splits equal pages", {
    # Equal pages on both sides of the edges of 10 and of 9 digits.
    for (edge in c(0.12345678905, 0.123456789505, 0.1, 0.5)) {
      x <- edge * (1 + c(-1, 1, 0) * 1e-12)
      expect_identical(.score_level(c(x, 0.2)[1:3]), rep(1L, 3L))
    }
  })
})

describe("functions that rank pages by score", {
  # Three pages that nothing tells apart, and a chain below them.
  links <- data.frame(
    from = c("home", "home", "home", "a", "b", "c", "z", "y"),
    to = c("a", "b", "c", "home", "home", "home", "y", "x")
  )
  score <- function(noise = 0, ...) {
    with_noise(noise, pagerank(links, clean_urls = FALSE, ...))
  }

  it("compare_pagerank() ranks the same with and without noise", {
    ranks <- function(noise) {
      out <- compare_pagerank(score(noise), score(-noise, damping = 0.5))
      out <- out[order(out$node_name), ]
      list(out$rank_a, out$rank_b, attr(out, "summary")$spearman_rho)
    }
    expect_identical(ranks(1e-11), ranks(0))
    a <- compare_pagerank(score(1e-11), score(0))
    expect_length(unique(a$rank_a[a$node_name %in% c("a", "b", "c")]), 1L)
    # The scores themselves keep the noise.
    expect_false(all(a$delta == 0))
  })

  it("compare_pagerank() sorts equal changes by name, noise or not", {
    rows <- function(noise) {
      compare_pagerank(score(noise), score(-noise, damping = 0.5))$node_name
    }
    expect_identical(rows(1e-11), rows(0))
    expect_identical(rows(-1e-11), rows(0))
    expect_identical(intersect(rows(1e-11), c("a", "b", "c")), c("a", "b", "c"))
    # No page changes: all in one level, whatever the noise says.
    same <- compare_pagerank(score(1e-11), score(-1e-11))
    expect_identical(same$node_name, sort(same$node_name))
  })

  it("topics, feeders and the damping sweep list equal pages by name", {
    first <- function(noise) {
      with_noise(noise, list(
        topic_sensitive_pagerank(
          links, list(t = "home", u = c("z", "home")), clean_urls = FALSE
        )$node_name,
        topic_feeder_pagerank(
          links, c("home", "x"), clean_urls = FALSE
        )$node_name,
        damping_sensitivity(
          links, damping = c(0.5, 0.85), clean_urls = FALSE
        )$url
      ))
    }
    expect_identical(first(1e-11), first(0))
    expect_identical(first(-1e-11), first(0))
    topics <- first(1e-11)[[1L]]
    expect_identical(intersect(topics, c("a", "b", "c")), c("a", "b", "c"))
  })

  it("the command line writes equal pages by name", {
    noisy <- .cli_join_scores(score(1e-11), score(0))
    expect_identical(
      intersect(noisy$node_name, c("a", "b", "c")), c("a", "b", "c")
    )
  })
})
