# The Shiny explorer's server, run without a browser.

explorer_csv <- function(df) {
  path <- tempfile(fileext = ".csv")
  utils::write.csv(df, path, row.names = FALSE)
  list(name = "upload.csv", datapath = path)
}

# Runs `expr` in the app's server with the given files loaded.
in_explorer <- function(edges, redirects, expr, clean = TRUE,
                        self_loops = "drop", from = "from", to = "to",
                        drop_isolates = TRUE) {
  skip_if_not_installed("shiny")
  skip_if_not_installed("DT")
  app <- system.file("shiny", "pagerank_explorer", package = "pagerankr")
  setup <- quote({
    session$setInputs(
      from_col = from, to_col = to, damping = 0.85, self_loops = self_loops,
      drop_isolates = drop_isolates, clean_urls = clean, min_pr = 0,
      max_nodes = 100, show_labels = TRUE, layout_algo = "layout_in_circle"
    )
    session$setInputs(edges_file = explorer_csv(edges))
    if (!is.null(redirects)) {
      session$setInputs(redirects_file = explorer_csv(redirects))
    }
    session$setInputs(compute_btn = 1)
  })
  run <- bquote(
    shiny::testServer(app, {
      .(setup)
      .(checks)
    }),
    list(setup = setup, checks = substitute(expr))
  )
  settings <- list(
    app = app, edges = edges, redirects = redirects, clean = clean,
    self_loops = self_loops, from = from, to = to,
    drop_isolates = drop_isolates
  )
  suppressPackageStartupMessages(
    eval(run, list2env(settings, parent = parent.frame()))
  )
}

crawled_links <- data.frame(
  from = c(
    "https://e.com", "https://e.com", "https://e.com/a?utm_source=x",
    "https://e.com/b", "https://e.com/b"
  ),
  to = c(
    "https://e.com/a", "https://e.com/a#top", "https://e.com/b",
    "https://e.com/old", "https://e.com/b"
  )
)
old_page <- data.frame(from = "https://e.com/old", to = "https://e.com/")

# The graph holds the pages and scores of the table, whatever their order.
expect_graph_matches_table <- function(graph, table) {
  score <- stats::setNames(igraph::V(graph)$pagerank, igraph::V(graph)$name)
  expect_setequal(names(score), table$node_name)
  expect_equal(unname(score[table$node_name]), table$pagerank)
  expect_true(all(score > 0))
}

describe("the explorer's graph", {
  it("has the table's scores after cleaning and a redirect", {
    in_explorer(crawled_links, old_page, {
      expect_equal(nrow(pr_data()), 3L)
      expect_graph_matches_table(graph_obj(), pr_data())
      expect_equal(output$n_edges, "3")
    })
  })

  it("has the table's scores without redirects or cleaning", {
    in_explorer(crawled_links, NULL, {
      expect_graph_matches_table(graph_obj(), pr_data())
    })
    suppressWarnings(in_explorer(crawled_links, NULL, clean = FALSE, {
      expect_equal(nrow(pr_data()), 6L)
      expect_graph_matches_table(graph_obj(), pr_data())
    }))
  })

  it("follows the self-loop setting and the column mapping", {
    links <- stats::setNames(crawled_links, c("Source", "Destination"))
    in_explorer(
      links, NULL, self_loops = "keep", from = "Source", to = "Destination", {
        expect_graph_matches_table(graph_obj(), pr_data())
        expect_true(any(igraph::which_loop(graph_obj())))
        session$setInputs(from_col = "from")
        expect_graph_matches_table(graph_obj(), pr_data())
      }
    )
  })

  it("places the pages as the Layout choice says", {
    skip_if_not_installed("visNetwork")
    links <- data.frame(from = "hub", to = c("a", "b", "c"))
    in_explorer(links, NULL, {
      shown <- function(layout) {
        session$setInputs(layout_algo = layout)
        jsonlite::fromJSON(output$vis_graph)$x
      }
      circle <- shown("layout_in_circle")
      expect_false(circle$options$physics$enabled)
      # Four pages fill an area of 400 by 400 around the middle.
      expect_equal(
        sqrt(circle$nodes$x^2 + circle$nodes$y^2), rep(200, 4),
        tolerance = 1e-6
      )
      # The hub on top, which is where y is lowest, and its links in a row.
      tree <- shown("layout_as_tree")$nodes
      is_hub <- tree$id == "hub"
      expect_equal(tree$y, ifelse(is_hub, -200, 200), tolerance = 1e-6)
      expect_equal(sort(tree$x[!is_hub]), c(-200, 0, 200), tolerance = 1e-6)
      expect_type(shown("layout_with_kk")$nodes$x, "double")
      # The browser places the pages of a force-directed graph.
      force <- shown("layout_with_fr")
      expect_true(force$options$physics$enabled)
      expect_false(any(c("x", "y") %in% names(force$nodes)))
    })
  })

  it("filters pages by score, down to one without links", {
    skip_if_not_installed("visNetwork")
    links <- data.frame(from = c("a", "b", "c", "hub"), to = "hub")
    links$to[4] <- "a"
    in_explorer(links, NULL, {
      shown <- function(...) {
        session$setInputs(...)
        graph <- jsonlite::fromJSON(output$vis_graph)$x
        list(pages = graph$nodes$id, n_links = length(graph$edges$from))
      }
      expect_identical(shown(min_pr = 0)$n_links, 4L)
      expect_identical(shown(min_pr = 0.46), list(pages = "hub", n_links = 0L))
      expect_setequal(shown(min_pr = 0, max_nodes = 2)$pages, c("hub", "a"))
      expect_error(shown(min_pr = 0.9), "No page has that much PageRank")
    })
  })

  it("shows a URL with markup as text", {
    skip_if_not_installed("visNetwork")
    links <- data.frame(from = "a", to = "https://e.com/<img src=x>")
    in_explorer(links, NULL, clean = FALSE, {
      nodes <- jsonlite::fromJSON(output$vis_graph)$x$nodes
      expect_false(any(grepl("<img", nodes$title, fixed = TRUE)))
      expect_true(any(grepl("&lt;img", nodes$title, fixed = TRUE)))
    })
  })

  it("is not hidden behind a condition in the page", {
    skip_if_not_installed("shiny")
    skip_if_not_installed("DT")
    app <- system.file("shiny", "pagerank_explorer", package = "pagerankr")
    page <- new.env()
    suppressPackageStartupMessages(
      sys.source(file.path(app, "app.R"), envir = page)
    )
    html <- as.character(page$ui)
    expect_match(html, "id=\"(vis|static)_graph\"")
    expect_no_match(html, "data-display-if", fixed = TRUE)
  })

  it("has the pages without links when the table does", {
    links <- data.frame(from = c("a", "c"), to = c("b", "c"))
    in_explorer(links, NULL, drop_isolates = FALSE, {
      expect_setequal(igraph::V(graph_obj())$name, c("a", "b", "c"))
      expect_graph_matches_table(graph_obj(), pr_data())
      session$setInputs(edges_file = explorer_csv(links[2, ]), compute_btn = 2)
      expect_identical(igraph::V(graph_obj())$name, "c")
      expect_no_error(output$vis_graph)
    })
  })

  it("uses the current settings for the scores of a file", {
    raw <- suppressWarnings(pagerank(crawled_links, clean_urls = FALSE))
    in_explorer(crawled_links, NULL, {
      session$setInputs(pr_file = explorer_csv(raw), clean_urls = FALSE)
      expect_graph_matches_table(graph_obj(), raw)
      # With the wrong setting, pages of both kinds are there to see.
      session$setInputs(clean_urls = TRUE)
      expect_true(any(igraph::V(graph_obj())$pagerank == 0))
      expect_true(all(raw$node_name %in% igraph::V(graph_obj())$name))
    })
  })

  it("keeps the scores when a file has none", {
    in_explorer(crawled_links, old_page, {
      before <- pr_data()
      other <- explorer_csv(data.frame(url = "A", pagerank = 1))
      session$setInputs(pr_file = other)
      expect_identical(pr_data(), before)
    })
  })

  it("drops computed scores with their links, but not those of a file", {
    in_explorer(crawled_links, old_page, {
      scores <- pr_data()
      session$setInputs(edges_file = explorer_csv(crawled_links[1, ]))
      expect_null(pr_data())
      expect_null(graph_obj())
      expect_equal(output$n_edges, "1")

      session$setInputs(pr_file = explorer_csv(scores))
      session$setInputs(edges_file = explorer_csv(crawled_links))
      expect_equal(pr_data(), scores, ignore_attr = TRUE)
      expect_graph_matches_table(graph_obj(), scores)
    })
  })
})

describe("the explorer's score table", {
  it("opens with rank 1 first", {
    in_explorer(crawled_links, old_page, {
      table <- jsonlite::fromJSON(output$pr_table, simplifyVector = FALSE)$x
      header <- gregexpr("(?<=<th>)[^<]*", table$container, perl = TRUE)
      headers <- regmatches(table$container, header)[[1]]
      sorted_by <- table$options$order[[1]]
      # DataTables counts columns from 0.
      expect_identical(headers[sorted_by[[1]] + 1], "rank")
      expect_identical(sorted_by[[2]], "asc")
    })
  })
})

describe("an upload that the explorer can't read", {
  # The app's messages to its user, which a test session does not show.
  collect_messages <- function(server_env) {
    log <- new.env()
    log$shown <- character()
    note <- function(ui, ...) log$shown <- c(log$shown, ui)
    assign("showNotification", note, envir = parent.env(server_env))
    log
  }
  bad_csv <- function(...) {
    path <- tempfile(fileext = ".csv")
    writeLines(c(...), path)
    list(name = "bad.csv", datapath = path)
  }

  it("shows a message and keeps what was loaded", {
    in_explorer(crawled_links, old_page, {
      log <- collect_messages(environment(loaded_links))
      before <- list(edges_data(), redirects_data(), pr_data(), scored_links())
      upload <- function(input_id, ...) {
        file <- stats::setNames(list(bad_csv(...)), input_id)
        do.call(session$setInputs, file)
      }
      # An empty file, then rows with a comma at their end: ones whose first
      # fields repeat, and ones whose first fields differ.
      upload("edges_file", character())
      upload("edges_file", "from,to", "a,b,", "a,c,")
      upload("edges_file", "from,to", "a,b,", "b,c,")
      upload("redirects_file", character())
      upload("redirects_file", "Address,Target", "a,b")
      upload("pr_file", "node_name,pagerank", "a,0.5,", "a,0.5,")
      upload("pr_file", "url,pagerank", "a,1")
      upload("pr_file", "node_name,pagerank", "a,high")
      expect_length(log$shown, 8L)
      expect_true(all(
        startsWith(log$shown, "Couldn't load bad.csv, so nothing has changed: ")
      ))
      expect_match(log$shown[2:3], "line 2 has 3 cells and the header 2, and 1")
      expect_match(
        log$shown[5], "needs the columns 'from', 'to'. It has 'Address',",
        fixed = TRUE
      )
      expect_match(log$shown[7], "needs the columns 'node_name', 'pagerank'")
      expect_match(log$shown[8], "'pagerank' must hold numbers")
      expect_identical(
        list(edges_data(), redirects_data(), pr_data(), scored_links()), before
      )

      # The session goes on.
      session$setInputs(edges_file = explorer_csv(crawled_links[1:2, ]))
      session$setInputs(compute_btn = 2)
      expect_identical(log$shown[-(1:8)], "PageRank computed!")
    })
  })
})

describe("the explorer's redirect audit", {
  it("reads the redirects as from and to, and the links as mapped", {
    links <- stats::setNames(crawled_links, c("Source", "Destination"))
    redirects <- rbind(old_page, list("https://e.com/gone", "https://e.com/"))
    in_explorer(links, redirects, from = "Source", to = "Destination", {
      report <- output$audit_report
      expect_match(report, "Total rules (after NA removal): 2", fixed = TRUE)
      expect_match(report, "(not in edge list): 1", fixed = TRUE)
    })
  })
})

describe("the explorer's downloads", {
  read_downloads <- function(output) {
    graph <- igraph::read_graph(output$dl_graphml, format = "graphml")
    list(
      graph = graph, dot = readLines(output$dl_dot),
      links = utils::read.csv(output$dl_edgelist)
    )
  }

  it("hold the scored pages and links", {
    for (redirects in list(old_page, NULL)) {
      in_explorer(crawled_links, redirects, {
        expect_no_warning(files <- read_downloads(output))
        expect_graph_matches_table(files$graph, pr_data())
        expect_equal(
          igraph::ecount(files$graph), igraph::ecount(graph_obj())
        )
        expect_named(files$links, c("from", "to"))
        expect_setequal(unlist(files$links), pr_data()$node_name)
        expect_equal(nrow(files$links), igraph::ecount(graph_obj()))
        n_dot_links <- sum(grepl("->", files$dot, fixed = TRUE))
        expect_equal(n_dot_links, nrow(files$links))
        expect_false(any(grepl("PR: 0\"", files$dot, fixed = TRUE)))
      })
    }
  })

  it("keep the links as scored when a setting changes afterwards", {
    in_explorer(crawled_links, old_page, {
      session$setInputs(clean_urls = FALSE)
      expect_no_warning(files <- read_downloads(output))
      expect_graph_matches_table(files$graph, pr_data())
    })
  })

  it("work for scores loaded from a file", {
    scores <- pagerank(crawled_links, redirects_df = old_page)
    in_explorer(crawled_links, old_page, {
      session$setInputs(pr_file = explorer_csv(scores))
      expect_no_warning(files <- read_downloads(output))
      expect_graph_matches_table(files$graph, scores)
    })
  })

  it("fail with the reason when the links cannot be resolved", {
    loop <- data.frame(from = c("a", "b"), to = c("b", "a"))
    in_explorer(crawled_links, loop, {
      session$setInputs(
        pr_file = explorer_csv(data.frame(node_name = "a", pagerank = 1))
      )
      expect_error(output$dl_dot, "Links: .*cycle")
      expect_error(output$dl_edgelist, "Links: .*cycle")
      expect_equal(output$n_edges, "5")
    })
  })
})
