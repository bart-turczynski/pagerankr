# Input that cannot be read stops, or warns, with a message that says why (#52).

ui_edges <- data.frame(
  from = c("A", "B", "C", "A"), to = c("B", "C", "A", "C")
)

describe("a redirect table without the named columns", {
  wrong <- data.frame(old = "B", new = "C")

  it("stops every function that takes one", {
    needed <- paste0(
      "`redirects_df` must have the columns `from` and `to`. ",
      "It has `old`, `new`. Rename yours."
    )
    calls <- list(
      function(...) pagerank(ui_edges, ...),
      function(...) hits(ui_edges, ...),
      function(...) salsa(ui_edges, ...),
      function(...) cheirank(ui_edges, ...),
      function(...) trustrank(ui_edges, "A", ...),
      function(...) pagerank_grid(ui_edges, list(a = list()), ...),
      function(...) damping_sensitivity(ui_edges, ...),
      function(...) simulate_changes(ui_edges, ...),
      function(...) {
        simulate_changes(ui_edges, remove_redirects = "B", ...)
      }
    )
    right <- stats::setNames(wrong, c("from", "to"))
    for (call in calls) {
      expect_error(call(redirects_df = wrong), needed, fixed = TRUE)
      expect_no_error(call(redirects_df = right))
    }
  })

  it("asks a low-level function for the names of its columns", {
    needed <- paste0(
      "`redirects_df` must have the columns `from` and `to`. ",
      "It has `old`, `new`. ",
      "Name yours in `redirect_from_col` and `redirect_to_col`."
    )
    calls <- list(
      function(...) resolve_links(ui_edges, ...),
      function(...) resolve_redirects(ui_edges, ...),
      function(...) build_fold_map(...)
    )
    for (call in calls) {
      expect_error(call(redirects_df = wrong), needed, fixed = TRUE)
      expect_no_error(call(
        redirects_df = wrong,
        redirect_from_col = "old", redirect_to_col = "new"
      ))
    }
  })

  it("names ten of the columns found", {
    wide <- as.data.frame(as.list(stats::setNames(1:12, letters[1:12])))
    expect_error(
      pagerank(ui_edges, redirects_df = data.frame(row.names = 1:2)),
      "It has no columns.",
      fixed = TRUE
    )
    expect_error(
      pagerank(ui_edges, redirects_df = wide),
      "It has `a`, .*`j`, \\.\\.\\.\\. Rename"
    )
  })

  it("still means no redirects when it is empty", {
    plain <- pagerank(ui_edges, clean_urls = FALSE)
    for (empty in list(wrong[0, ], data.frame())) {
      expect_equal(
        pagerank(ui_edges, redirects_df = empty, clean_urls = FALSE),
        plain,
        ignore_attr = TRUE
      )
      expect_no_error(hits(ui_edges, redirects_df = empty))
      expect_no_error(salsa(ui_edges, redirects_df = empty))
      expect_no_error(resolve_links(ui_edges, redirects_df = empty))
    }
  })

  it("stops a canonical table given to build_fold_map() too", {
    expect_error(
      build_fold_map(canonicals_df = wrong),
      paste0(
        "`canonicals_df` must have the columns `from` and `to`. ",
        "It has `old`, `new`. ",
        "Name yours in `canonical_from_col` and `canonical_to_col`."
      ),
      fixed = TRUE
    )
  })
})

describe("region labels outside the vocabulary", {
  edges <- cbind(ui_edges, region = c("Main", "Navigation", "NAV ", "Main"))
  score <- function(edges, ...) {
    weights <- link_weights(placement_col = "region", ...)
    pagerank(edges, link_weights = weights, clean_urls = FALSE)
  }

  it("give a warning with the labels and their row counts", {
    expect_warning(
      res <- score(edges, placement_weights = c(nav = 0.1)),
      paste0(
        "`placement_col` 'region' has labels that are no known region ",
        "(rows): \"Main\" (2), \"Navigation\" (1). These links keep full ",
        "weight. Known regions: content, nav, header, footer, aside."
      ),
      fixed = TRUE
    )
    mapped <- transform(edges, region = c("content", "content", "nav", NA))
    expect_no_warning(
      known <- score(mapped, placement_weights = c(nav = 0.1))
    )
    expect_identical(res$pagerank, known$pagerank)
  })

  it("say so when `accepted_placements` drops them", {
    expect_warning(
      score(edges, accepted_placements = "nav"),
      "\"Main\" (2), \"Navigation\" (1). `accepted_placements` drops these",
      fixed = TRUE
    )
  })

  it("list ten labels at most, the most frequent first", {
    many <- data.frame(
      from = "A", to = "B", region = c(sprintf("r%02d", 1:12), "r12")
    )
    expect_warning(
      score(many, placement_weights = c(nav = 0.1)),
      "\"r12\" \\(2\\), \"r01\" \\(1\\), .*\"r09\" \\(1\\), 2 more\\. These"
    )
  })

  it("give no warning when missing, blank or unused", {
    blank <- transform(edges, region = c(NA, "", " ", "Nav"))
    expect_no_warning(score(blank, placement_weights = c(nav = 0.1)))
    expect_no_warning(score(edges))
  })
})

describe("a nofollow column that holds text", {
  score <- function(flag, ...) {
    edges <- ui_edges
    edges$nf <- flag
    pagerank(edges, nofollow_col = "nf", clean_urls = FALSE, ...)
  }

  it("stops with the values it needs", {
    for (action in c("evaporate", "drop", "keep")) {
      expect_error(
        score(c(NA, "nofollow", NA, NA), nofollow_action = action),
        paste0(
          "`nofollow_col` 'nf' must be TRUE/FALSE or 0/1. It is a character ",
          "column with values such as \"nofollow\"."
        ),
        fixed = TRUE
      )
    }
    expect_error(score("TRUE"), "values such as \"TRUE\".", fixed = TRUE)
    expect_error(score(factor("FALSE")), "It is a factor column", fixed = TRUE)
    expect_error(
      score(NA_character_), "It is a character column.", fixed = TRUE
    )
  })

  it("leaves flags and numbers as they were", {
    reference <- score(c(TRUE, FALSE, NA, FALSE))
    expect_no_error(score(NA))
    for (flag in list(c(1L, 0L, NA, 0L), c(1, 0, NA, 0), c(2, 0, NA, 0))) {
      expect_identical(score(flag)$pagerank, reference$pagerank)
    }
  })
})

describe("a redirect or canonical column given by number", {
  it("is found, as it is by name", {
    table <- data.frame(note = "x", old = "B", new = "C")
    by_name <- build_fold_map(
      table, redirect_from_col = "old", redirect_to_col = "new"
    )
    expect_identical(
      build_fold_map(table, redirect_from_col = 2, redirect_to_col = 3L),
      by_name
    )
    expect_identical(nrow(by_name), 1L)
    canonical <- build_fold_map(
      canonicals_df = table, canonical_from_col = 2, canonical_to_col = 3
    )
    expect_identical(canonical$to, "C")
    expect_error(
      build_fold_map(table, redirect_from_col = 2, redirect_to_col = 4),
      "`redirects_df` must have the columns `2` and `4`"
    )
  })
})
