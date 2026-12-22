describe("cheirank()", {
  edges <- data.frame(
    from = c("B", "A", "A", "D"),
    to = c("C", "B", "C", "B"),
    w = c(2, 1, 4, 3)
  )

  it("scores the reversed graph globally and keeps pagerank() output order", {
    expect_no_warning(expected <- pagerank(edges, reverse = TRUE))
    actual <- cheirank(edges)
    graph <- igraph::graph_from_data_frame(edges[c("to", "from")])
    ref <- igraph::page_rank(graph)$vector

    expect_setequal(actual$node_name, names(ref))
    expect_equal(
      actual$pagerank, unname(ref[actual$node_name]), tolerance = 1e-10
    )
    expect_identical(actual$node_name, expected$node_name)
    expect_identical(actual, expected)
  })

  it("forwards graph options and solver arguments without sorting the rows", {
    args <- list(
      edge_list_df = edges, weight_col = "w", damping = 0.7,
      clean_edge_urls = FALSE, vids = c("D", "C", "A")
    )
    actual <- do.call(cheirank, args)
    expected <- do.call(pagerank, c(args, list(reverse = TRUE)))

    expect_identical(actual$node_name, args$vids)
    expect_identical(actual, expected)
  })

  it("owns the walk direction and keeps the reverse compatibility checks", {
    expect_error(cheirank(edges, reverse = FALSE), "Do not pass `reverse`")
    status <- data.frame(url = "C", status_code = 404)
    expect_error(cheirank(edges, status_df = status), "status_df.*reverse")
  })
})
