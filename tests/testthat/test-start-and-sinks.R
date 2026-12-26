# Which pages a walk starts on, and what the audit counts (#81). The expected
# scores are worked out by hand.

score_of <- function(result, page) {
  result$pagerank[match(page, result$node_name)]
}

mass_of <- function(result) {
  attr(result, "transition_audit")$mass
}

ring <- data.frame(from = c("A", "B", "C"), to = c("B", "C", "A"))
backlinks <- data.frame(url = c("A", "OLD404"), weight = c(10, 90))
# The whole start on A: A = 0.15 + 0.85 C, B = 0.85 A, C = 0.85 B.
ring_from_a <- 0.15 / (1 - 0.85^3) * c(1, 0.85, 0.85^2)

describe("a page that only the prior names", {
  it("is dead when it answers 404", {
    status <- data.frame(
      url = c("A", "B", "C", "OLD404"), status_code = c(200, 200, 200, 404)
    )
    result <- pagerank(ring,
      prior_df = backlinks, status_df = status, clean_urls = FALSE,
      prior_rules = prior_rules(inject_unmatched = TRUE, verbose = FALSE)
    )
    expect_equal(score_of(result, c("A", "B", "C")), ring_from_a)
    expect_identical(score_of(result, "OLD404"), 0)
    expect_identical(
      result$page_state[result$node_name == "OLD404"], "response_dead"
    )
  })

  it("has one link to the sink, like a page with links", {
    # OLD404 starts nine walks of ten, and each one ends in the sink.
    scores <- function(...) {
      pagerank(ring,
        prior_df = backlinks, clean_urls = FALSE,
        prior_rules = prior_rules(
          inject_unmatched = TRUE, exclude_waste = FALSE, verbose = FALSE
        ), ...
      )
    }
    dead <- scores(
      status_df = data.frame(url = "OLD404", status_code = 404)
    )
    noindex <- scores(
      indexability_df = data.frame(
        url = "OLD404", indexability_status = "noindex"
      )
    )
    for (result in list(dead, noindex)) {
      expect_equal(score_of(result, "OLD404"), 0.15 * 0.9)
      expect_equal(score_of(result, c("A", "B", "C")), 0.1 * ring_from_a)
      expect_equal(mass_of(result)$sink, 0.85 * 0.9)
    }
  })
})

describe("a site without a page to start on", {
  pair <- data.frame(from = c("A", "B"), to = c("B", "A"))
  noindex <- data.frame(url = c("A", "B"), indexability_status = "noindex")

  it("starts on its pages, not on the sink", {
    result <- pagerank(pair, clean_urls = FALSE, indexability_df = noindex)
    expect_equal(score_of(result, c("A", "B")), c(0.075, 0.075))
    expect_equal(mass_of(result)$sink, 0.85)
  })

  it("does so with a prior too", {
    result <- pagerank(pair,
      clean_urls = FALSE, indexability_df = noindex,
      prior_df = data.frame(url = c("A", "B"), weight = c(1, 3)),
      prior_rules = prior_rules(verbose = FALSE)
    )
    expect_equal(score_of(result, c("A", "B")), 0.15 * c(0.25, 0.75))
  })
})

describe("the masses of the audit", {
  links <- data.frame(from = c("A", "A", "B", "C"), to = c("B", "C", "A", "A"))
  noindex <- data.frame(url = "C", indexability_status = "noindex")

  it("don't depend on `vids`", {
    all <- pagerank(links, clean_urls = FALSE, indexability_df = noindex)
    some <- pagerank(links,
      clean_urls = FALSE, indexability_df = noindex, vids = c("A", "C")
    )
    expect_setequal(some$node_name, c("A", "C"))
    expect_equal(mass_of(some), mass_of(all))
    expect_gt(mass_of(some)$sink, 0)
    expect_null(attr(some, "all_scores"))
  })

  it("count pages, not sinks, for numbers in `vids`", {
    some <- pagerank(links,
      clean_urls = FALSE, indexability_df = noindex, vids = 1:3
    )
    expect_setequal(some$node_name, c("A", "B", "C"))
  })
})

describe("seeds that match no page", {
  it("give a warning with `verbose = FALSE`", {
    expect_warning(
      trustrank(ring, "Ax",
        clean_urls = FALSE, prior_rules = prior_rules(verbose = FALSE)
      ),
      "matched no vertices"
    )
  })
})

describe("a weight column of seeds that isn't numeric", {
  it("is an error", {
    seeds <- data.frame(url = c("A", "B"), weight = c("1", "many"))
    expect_error(seed_prior(seeds), "`weight` of .* must be numeric")
    expect_error(
      trustrank(ring, seeds, clean_urls = FALSE), "must be numeric"
    )
  })
})
