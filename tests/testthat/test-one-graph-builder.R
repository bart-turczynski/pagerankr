# compute_pagerank(), compute_hits() and compute_salsa() score the same graph:
# the pages in the same order, with the same links and weights.
describe("the graph behind PageRank, HITS and SALSA", {
  # The graph each function hands to its solver, or "none".
  scored <- function(links, pages = NULL, weight_col = NULL) {
    seen <- new.env(parent = emptyenv())
    keep <- function(name) {
      function(graph, ...) {
        seen[[name]] <- graph
        stop(errorCondition("seen", class = "seen"))
      }
    }
    local_mocked_bindings(
      .finalize_pagerank = keep("pagerank"),
      .run_hits_scores = keep("hits"),
      .compute_salsa_closed_form = keep("salsa")
    )
    args <- list(links, vertices_df = pages)
    # Without a graph the function returns no rows and calls no solver.
    run <- function(score, args) {
      result <- tryCatch(do.call(score, args), seen = function(cnd) NULL)
      if (!is.null(result)) expect_identical(nrow(result), 0L)
    }
    weighted <- c(args, list(weight_col = weight_col))
    run(compute_pagerank, weighted)
    run(compute_hits, weighted)
    run(compute_salsa, args)
    lapply(c("pagerank", "hits", "salsa"), function(name) {
      graph <- seen[[name]]
      if (is.null(graph)) {
        return("none")
      }
      list(
        pages = igraph::V(graph)$name, links = igraph::as_edgelist(graph),
        # SALSA counts links and takes no weights.
        weights = if (name != "salsa") igraph::E(graph)$weight
      )
    })
  }
  expect_graph <- function(got, pages, from, to, weights = NULL) {
    links <- unname(cbind(from, to))
    if (length(from) == 0L) links <- matrix(character(0), 0L, 2L)
    want <- list(pages = pages, links = links, weights = weights)
    expect_identical(got[[1L]], want)
    expect_identical(got[[2L]], want)
    want["weights"] <- list(NULL)
    expect_identical(got[[3L]], want)
  }
  links <- data.frame(
    from = c("b", "a", NA, "a", "c", "b"), to = c("a", "c", "a", NA, "c", "a"),
    w = c(2, 1, 9, 9, 3, 0.5)
  )
  from <- c("b", "a", "c", "b")
  to <- c("a", "c", "c", "a")

  it("leaves out links with a missing end", {
    expect_graph(scored(links), c("b", "a", "c"), from, to)
  })

  it("reads factors by their labels", {
    factors <- data.frame(
      from = factor(links$from, c("z", "c", "b", "a")), to = factor(links$to)
    )
    expect_graph(scored(factors), c("b", "a", "c"), from, to)
  })

  it("keeps each weight with its link", {
    expect_graph(
      scored(links, weight_col = "w"), c("b", "a", "c"), from, to,
      c(2, 1, 3, 0.5)
    )
  })

  it("takes pages without links, in the order given", {
    pages <- data.frame(node_name = factor(c("d", "c", NA, "a", "b", "d")))
    expect_graph(scored(links, pages), c("d", "c", "a", "b"), from, to)
    expect_graph(
      scored(links[0L, ], pages), c("d", "c", "a", "b"), NULL, NULL
    )
  })

  it("is none without links and pages", {
    none <- rep(list("none"), 3L)
    expect_identical(scored(links[0L, ]), none)
    expect_identical(scored(links[3:4, ]), none)
    expect_identical(scored(links[0L, ], data.frame(node_name = NA)), none)
  })
})
