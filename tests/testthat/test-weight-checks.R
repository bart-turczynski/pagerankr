# The weights of the links that are scored, before they are combined (#76).

u <- function(x) paste0("https://a.test/", x)
links <- data.frame(
  from = u(c("a", "a", "a", "b", "c")), to = u(c("b", "b", "c", "a", "a")),
  w = c(1, 2, 4, 1, 1)
)
# 64-bit integers as bit64 stores them: the bits of an integer in a double.
as_integer64 <- function(x) {
  low <- x %% 2^32
  halves <- rbind(ifelse(low >= 2^31, low - 2^32, low), floor(x / 2^32))
  if (.Platform$endian == "big") halves <- halves[2:1, ]
  # -2^31 becomes NA, which has the same bits.
  bits <- writeBin(suppressWarnings(as.integer(halves)), raw())
  structure(readBin(bits, "double", length(x)), class = "integer64")
}

describe("a weight that is no weight", {
  it("stops both ways to count repeated links", {
    for (policy in c("collapse", "count_instances")) {
      for (bad in list(NA, NaN, Inf, -3)) {
        for (row in seq_len(nrow(links))) {
          wrong <- links
          wrong$w[row] <- bad
          expect_error(
            pagerank(wrong, weight_col = "w", duplicate_edge_policy = policy),
            if (identical(bad, -3)) "1 negative weight" else "1 non-finite"
          )
        }
      }
    }
  })

  it("stops a change that adds a link without a weight", {
    for (policy in c("collapse", "count_instances")) {
      change <- function(...) {
        simulate_changes(
          links, add_links_df = data.frame(from = u("b"), to = u("c"), ...),
          weight_col = "w", duplicate_edge_policy = policy
        )
      }
      expect_error(change(), "1 non-finite weight")
      expect_gt(max(abs(change(w = 1)$delta)), 0.01)
    }
  })

  it("does no harm on a link that isn't scored", {
    extra <- rbind(links, data.frame(
      from = u(c("a", "d", "b")), to = c(u(c("a", "a")), NA), w = NA
    ))
    extra$nofollow <- FALSE
    dead <- data.frame(url = u("d"), status_code = 404)
    for (policy in c("collapse", "count_instances")) {
      score <- function(links, ...) {
        pagerank(
          links, weight_col = "w", duplicate_edge_policy = policy,
          nofollow_col = "nofollow", nofollow_action = "drop", ...
        )
      }
      expect_no_error(score(extra, status_df = dead))
      expect_error(score(extra), "1 non-finite weight")
      extra$nofollow[extra$from == u("d")] <- TRUE
      expect_no_error(score(extra))
      extra$nofollow <- FALSE
    }
  })
})

describe("64-bit integer weights", {
  weights <- c(6, 2, 1, 1, 2)

  it("score like the same numbers", {
    given <- links
    given$w <- weights
    wide <- links
    wide$w <- as_integer64(weights)
    for (policy in c("collapse", "count_instances")) {
      score <- function(f, ...) {
        f(..., weight_col = "w", duplicate_edge_policy = policy)
      }
      expect_equal(score(pagerank, wide), score(pagerank, given))
      expect_equal(score(hits, wide), score(hits, given))
    }
    expect_equal(
      compute_pagerank(wide, weight_col = "w"),
      compute_pagerank(given, weight_col = "w")
    )
    expect_equal(aggregate_edges(wide)$w, c(8, 1, 1, 2))
    expect_equal(
      validate_edge_weights(wide, "w"), validate_edge_weights(given, "w")
    )
  })

  it("keep their values", {
    x <- c(0, 1, -1, 2^31 - 1, 2^31, -2^31, 2^32 + 5, -2^40 - 3, 2^53)
    expect_identical(.plain_number(as_integer64(x)), x)
    missing <- structure(
      readBin(as.raw(c(rep(0, 7), 0x80)), "double", endian = "little"),
      class = "integer64"
    )
    expect_identical(.plain_number(missing), NA_real_)
    expect_identical(.plain_number(as_integer64(numeric(0))), numeric(0))
    skip_if_not_installed("bit64")
    expect_identical(.plain_number(bit64::as.integer64(x)), x)
  })
})

test_that("combined links keep the class of their columns", {
  day <- as.Date("2026-01-05") + c(0, 3, 1)
  combined <- aggregate_edges(
    data.frame(
      from = c("A", "A", "B"), to = c("B", "B", "C"), seen = day,
      at = as.POSIXct(day, tz = "UTC")
    ),
    agg = list(seen = "max")
  )
  expect_identical(combined$seen, day[2:3])
  expect_equal(combined$at, as.POSIXct(day[c(1, 3)], tz = "UTC"))
  none <- aggregate_edges(
    data.frame(from = "A", to = "A", seen = day[1], n = 1)
  )
  expect_identical(none$seen, day[0])
  expect_identical(none$n, numeric(0))
})

describe("the totals per page", {
  it("are those of the walk, forward and backward", {
    links <- data.frame(
      from = c("A", "B", "B"), to = c("C", "C", "A"), w = c(0, 1, 1)
    )
    # Forward, all links of A weigh 0. Backward, C goes to B only (A > C weighs
    # 0), A goes to B, and B leads nowhere.
    expect_error(
      pagerank(links, weight_col = "w", clean_urls = FALSE), "all-zero"
    )
    back <- cheirank(links, weight_col = "w", clean_urls = FALSE)
    built <- compute_pagerank(links, weight_col = "w", reverse = TRUE)
    expect_equal(
      back[order(back$node_name), ], built[order(built$node_name), ],
      ignore_attr = TRUE
    )
    expect_equal(sum(back$pagerank), 1)

    links$w <- c(1, 1, 0)
    expect_no_error(pagerank(links, weight_col = "w", clean_urls = FALSE))
    expect_error(
      cheirank(links, weight_col = "w", clean_urls = FALSE),
      "1 source.* all-zero"
    )
    expect_error(
      compute_pagerank(links, weight_col = "w", reverse = TRUE), "all-zero"
    )
  })

  it("leave out the links that pagerank() adds", {
    links <- data.frame(
      from = c("A", "A", "B"), to = c("B", "C", "A"), w = c(40, 60, 100),
      nofollow = c(FALSE, TRUE, FALSE)
    )
    score <- function(...) {
      pagerank(
        links, weight_col = "w", clean_urls = FALSE,
        weight_expected_total = 100, ...
      )
    }
    noindex <- data.frame(url = "C", indexability_status = "noindex")
    expect_no_error(score(indexability_df = noindex))
    expect_no_error(score(nofollow_col = "nofollow"))
    links$w[1] <- 50
    expect_error(
      score(indexability_df = noindex), "1 source total(s) outside 100",
      fixed = TRUE
    )
  })
})
