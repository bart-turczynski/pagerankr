# pagerankr PageRank Explorer -- Shiny App
#
# Launch with the launch_pagerank_explorer helper from the pagerankr package,
# or point shiny runApp at this app directory inside the installed package.

library(shiny)

# --- UI ---
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI',
             Roboto, sans-serif; }
      .sidebar-panel { background: #f8f9fa; border-right: 1px solid #dee2e6; }
      .metric-box { background: #fff; border: 1px solid #dee2e6;
                    border-radius: 8px;
                    padding: 16px; margin: 8px 0; text-align: center; }
      .metric-box h4 { color: #6c757d; font-size: 12px;
                        text-transform: uppercase;
                        letter-spacing: 1px; margin-bottom: 4px; }
      .metric-box .value { font-size: 24px; font-weight: 700; color: #212529; }
      #graph_container { min-height: 500px; }
      .nav-tabs { margin-bottom: 16px; }
    "))
  ),

  titlePanel("PageRank Explorer"),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Data Input"),
      fileInput("edges_file", "Edge List (CSV)", accept = ".csv"),
      fileInput("redirects_file", "Redirects (CSV, optional)", accept = ".csv"),
      fileInput("pr_file", "PageRank Results (CSV, optional)", accept = ".csv"),

      hr(),
      h4("Column Mapping"),
      textInput("from_col", "From column", value = "from"),
      textInput("to_col", "To column", value = "to"),

      hr(),
      h4("PageRank Settings"),
      sliderInput("damping", "Damping Factor", min = 0.5, max = 0.99,
                  value = 0.85, step = 0.01),
      selectInput("self_loops", "Self-loops", choices = c("drop", "keep")),
      checkboxInput("drop_isolates", "Drop Isolates", value = TRUE),
      checkboxInput("clean_urls", "Clean URLs", value = FALSE),

      hr(),
      actionButton("compute_btn", "Compute PageRank",
                   class = "btn-primary btn-block",
                   style = "width: 100%;"),

      hr(),
      h4("Graph Display"),
      sliderInput("min_pr", "Min PR to show", min = 0, max = 0.5,
                  value = 0, step = 0.001),
      sliderInput("max_nodes", "Max nodes", min = 10, max = 500,
                  value = 100, step = 10),
      checkboxInput("show_labels", "Show labels", value = TRUE),
      selectInput("layout_algo", "Layout",
                  choices = c("Force-directed" = "layout_with_fr",
                              "Kamada-Kawai" = "layout_with_kk",
                              "Circle" = "layout_in_circle",
                              "Tree" = "layout_as_tree"))
    ),

    mainPanel(
      width = 9,
      tabsetPanel(
        id = "main_tabs",

        tabPanel(
          "Graph",
          fluidRow(
            column(3, div(
              class = "metric-box",
              h4("Nodes"), div(class = "value", textOutput("n_nodes"))
            )),
            column(3, div(
              class = "metric-box",
              h4("Edges"), div(class = "value", textOutput("n_edges"))
            )),
            column(3, div(
              class = "metric-box",
              h4("Gini"), div(class = "value", textOutput("gini_val"))
            )),
            column(3, div(
              class = "metric-box",
              h4("Max PR"), div(class = "value", textOutput("max_pr_val"))
            ))
          ),
          div(id = "graph_container",
            if (requireNamespace("visNetwork", quietly = TRUE)) {
              visNetwork::visNetworkOutput("vis_graph", height = "500px")
            } else {
              plotOutput("static_graph", height = "500px")
            }
          )
        ),

        tabPanel(
          "PageRank Table",
          DT::dataTableOutput("pr_table")
        ),

        tabPanel(
          "Distribution",
          fluidRow(
            column(6, plotOutput("pr_histogram", height = "400px")),
            column(6, plotOutput("pr_cumulative", height = "400px"))
          )
        ),

        tabPanel(
          "Redirect Audit",
          verbatimTextOutput("audit_report")
        ),

        tabPanel(
          "Export",
          h4("Download Graph"),
          downloadButton("dl_graphml", "GraphML"),
          downloadButton("dl_dot", "DOT (Graphviz)"),
          downloadButton("dl_edgelist", "Edge List CSV"),
          downloadButton("dl_pr_csv", "PageRank CSV")
        )
      )
    )
  )
)

# Reads an uploaded CSV file whole, or stops with the reason why it can't.
read_table <- function(upload, needs, numbers) {
  df <- pagerankr:::.read_csv_file(
    upload$datapath, "the file",
    pages = function(header) c("from", "to", "node_name"), name = upload$name
  )$table
  df <- utils::type.convert(df, na.strings = c("NA", ""), as.is = TRUE)
  absent <- setdiff(needs, names(df))
  if (length(absent) > 0) {
    stop(
      "it needs the columns ", toString(sQuote(needs, FALSE)), ". It has ",
      toString(sQuote(utils::head(names(df), 10), FALSE)), "."
    )
  }
  for (column in numbers) {
    if (!is.numeric(df[[column]])) {
      stop("its column ", sQuote(column, FALSE), " must hold numbers.")
    }
  }
  df
}

# The table in an upload. When it can't be read, the user gets a message and
# the caller NULL, so that what was loaded before stays.
read_upload <- function(upload, needs = NULL, numbers = NULL) {
  tryCatch(
    read_table(upload, needs, numbers),
    error = function(e) {
      reader <- paste0("cannot read the file '", upload$name, "': ")
      showNotification(
        paste0(
          "Couldn't load ", upload$name, ", so nothing has changed: ",
          sub(reader, "", conditionMessage(e), fixed = TRUE)
        ),
        type = "error", duration = NULL
      )
      NULL
    }
  )
}

# --- Server ---
server <- function(input, output, session) {

  # Reactive: loaded data
  edges_data <- reactiveVal(NULL)
  redirects_data <- reactiveVal(NULL)
  pr_data <- reactiveVal(NULL)
  # The links behind the scores on display, on the pages they were scored as.
  # NULL when the scores come from a file, or there are none.
  scored_links <- reactiveVal(NULL)

  # The loaded links, always named `from` and `to`, whatever the file calls
  # them.
  loaded_links <- function() {
    links <- edges_data()
    mapped <- c(input$from_col, input$to_col)
    absent <- setdiff(mapped, names(links))
    if (length(absent) > 0) {
      stop(
        "The links have no column ", toString(sQuote(absent, FALSE)),
        ". They have ", toString(sQuote(names(links), FALSE)), ".",
        call. = FALSE
      )
    }
    stats::setNames(links[mapped], c("from", "to"))
  }

  # The loaded links on the pages pagerank() scores: cleaned like them,
  # redirects followed, repeats and self-loops treated alike.
  resolve_loaded_links <- function() {
    pagerankr::resolve_links(
      loaded_links(), redirects_data(),
      clean_urls = input$clean_urls,
      self_loops = input$self_loops
    )
  }

  # The links of the graph and its downloads. Scores from a file bring none, so
  # the loaded links are resolved under the current settings.
  graph_links <- reactive({
    links <- scored_links()
    if (!is.null(links)) return(links)
    req(edges_data())
    tryCatch(resolve_loaded_links(), error = function(e) {
      validate(need(FALSE, paste("Links:", conditionMessage(e))))
    })
  })

  # The graph on display: every page of the table with its score, and any
  # linked page that has none, with 0.
  graph_obj <- reactive({
    pr <- pr_data()
    if (is.null(pr) || is.null(edges_data())) return(NULL)
    links <- graph_links()
    linked <- stats::na.omit(unique(unlist(links, use.names = FALSE)))
    unscored <- setdiff(linked, pr$node_name)
    if (length(unscored) > 0) {
      showNotification(
        paste(
          "Linked pages without a score:", length(unscored),
          "- check that the settings match those of the scores."
        ),
        type = "warning"
      )
    }
    igraph::graph_from_data_frame(
      links[stats::complete.cases(links), ],
      directed = TRUE,
      vertices = data.frame(
        name = c(pr$node_name, unscored),
        pagerank = c(pr$pagerank, rep(0, length(unscored)))
      )
    )
  })

  # Computed scores belong to the links and redirects they came from. Scores
  # from a file stay, whichever file is loaded first.
  drop_computed_scores <- function() {
    if (is.null(scored_links())) return()
    pr_data(NULL)
    scored_links(NULL)
  }

  # Load edges CSV
  observeEvent(input$edges_file, {
    df <- read_upload(input$edges_file)
    req(df)
    edges_data(df)
    drop_computed_scores()
  })

  # Load redirects CSV
  observeEvent(input$redirects_file, {
    df <- read_upload(input$redirects_file, needs = c("from", "to"))
    req(df)
    redirects_data(df)
    drop_computed_scores()
  })

  # Load pre-computed PR CSV
  observeEvent(input$pr_file, {
    df <- read_upload(
      input$pr_file,
      needs = c("node_name", "pagerank"), numbers = "pagerank"
    )
    req(df)
    pr_data(df[!is.na(df$node_name) & !duplicated(df$node_name), ])
    scored_links(NULL)
  })

  # Compute PageRank
  observeEvent(input$compute_btn, {
    req(edges_data())

    pr_args <- list(
      self_loops = input$self_loops,
      drop_isolates_flag = input$drop_isolates,
      damping = input$damping,
      clean_urls = input$clean_urls
    )

    redir <- redirects_data()
    if (!is.null(redir) && nrow(redir) > 0) {
      pr_args$redirects_df <- redir
    }

    tryCatch({
      result <- do.call(
        pagerankr::pagerank, c(list(edge_list_df = loaded_links()), pr_args)
      )
      links <- resolve_loaded_links()
      pr_data(result)
      scored_links(links)

      showNotification("PageRank computed!", type = "message")
    }, error = function(e) {
      showNotification(paste("Error:", e$message), type = "error")
    })
  })

  # --- Metrics ---
  output$n_nodes <- renderText({
    pr <- pr_data()
    if (is.null(pr)) return("--")
    nrow(pr)
  })

  output$n_edges <- renderText({
    g <- tryCatch(graph_obj(), error = function(e) NULL)
    if (is.null(g)) {
      edges <- edges_data()
      if (is.null(edges)) return("--")
      return(nrow(edges))
    }
    igraph::ecount(g)
  })

  output$gini_val <- renderText({
    pr <- pr_data()
    if (is.null(pr) || nrow(pr) == 0) return("--")
    round(pagerankr::pr_gini(pr$pagerank), 3)
  })

  output$max_pr_val <- renderText({
    pr <- pr_data()
    if (is.null(pr) || nrow(pr) == 0) return("--")
    round(max(pr$pagerank), 4)
  })

  # --- Graph visualization ---
  # Fails with a message when no page has the score asked for.
  pages_to_show <- function(g) {
    score <- igraph::V(g)$pagerank
    enough <- which(score >= input$min_pr)
    validate(need(
      length(enough) > 0,
      "No page has that much PageRank. Max PR gives the highest score."
    ))
    best_first <- enough[order(pagerankr:::.score_rank(score)[enough])]
    igraph::V(g)$name[sort(utils::head(best_first, input$max_nodes))]
  }

  # Where the Layout choice puts each page.
  page_positions <- function(g) {
    layout <- switch(input$layout_algo,
      "layout_with_kk" = igraph::layout_with_kk,
      "layout_in_circle" = igraph::layout_in_circle,
      "layout_as_tree" = igraph::layout_as_tree,
      igraph::layout_with_fr
    )
    layout(g)
  }

  output$vis_graph <- if (requireNamespace("visNetwork", quietly = TRUE)) {
    visNetwork::renderVisNetwork({
      g <- graph_obj()
      req(g, igraph::vcount(g) > 0)

      sub_g <- igraph::induced_subgraph(g, pages_to_show(g))

      sub_pr <- igraph::V(sub_g)$pagerank
      sub_max <- max(sub_pr, na.rm = TRUE)
      if (sub_max == 0) sub_max <- 1

      nodes <- data.frame(
        id = igraph::V(sub_g)$name,
        label = if (input$show_labels) igraph::V(sub_g)$name else "",
        value = sub_pr / sub_max * 30 + 5,
        title = paste0(
          "<b>", htmltools::htmlEscape(igraph::V(sub_g)$name), "</b><br>",
          "PageRank: ", round(sub_pr, 6), "<br>",
          "Rank: ", pagerankr:::.score_rank(sub_pr)
        ),
        color = grDevices::colorRampPalette(
          c("#4dabf7", "#1971c2", "#862e9c")
        )(100)[pmax(1, pmin(100, ceiling(sub_pr / sub_max * 100)))]
      )

      # The browser places the pages itself for the force-directed layout, and
      # keeps them moving. For the others it gets their places, on an area that
      # grows with their number, and with y pointing down.
      moving <- identical(input$layout_algo, "layout_with_fr")
      if (!moving) {
        half <- 100 * sqrt(nrow(nodes))
        places <- igraph::norm_coords(
          page_positions(sub_g), -half, half, -half, half
        )
        nodes$x <- places[, 1]
        nodes$y <- -places[, 2]
      }

      el <- igraph::as_edgelist(sub_g)
      edges_vis <- data.frame(
        from = el[, 1], to = el[, 2],
        arrows = rep("to", nrow(el)),
        color = rep("#adb5bd", nrow(el))
      )

      visNetwork::visNetwork(nodes, edges_vis) |>
        visNetwork::visOptions(
          highlightNearest = list(enabled = TRUE, degree = 1),
          nodesIdSelection = TRUE
        ) |>
        visNetwork::visPhysics(
          enabled = moving,
          solver = "forceAtlas2Based",
          forceAtlas2Based = list(gravitationalConstant = -50)
        ) |>
        visNetwork::visInteraction(
          navigationButtons = TRUE,
          zoomView = TRUE
        )
    })
  } else {
    NULL
  }

  # Static fallback graph (base R plot)
  output$static_graph <- renderPlot({
    g <- graph_obj()
    req(g, igraph::vcount(g) > 0)

    sub_g <- igraph::induced_subgraph(g, pages_to_show(g))
    sub_pr <- igraph::V(sub_g)$pagerank

    lo <- page_positions(sub_g)
    node_size <- 5 + 20 * (sub_pr / max(sub_pr, na.rm = TRUE))

    igraph::plot.igraph(
      sub_g, layout = lo,
      vertex.size = node_size,
      vertex.label = if (input$show_labels) igraph::V(sub_g)$name else NA,
      vertex.label.cex = 0.7,
      vertex.color = "#4dabf7",
      edge.arrow.size = 0.3,
      edge.color = "#adb5bd",
      main = "PageRank Graph"
    )
  })

  # --- PR Table ---
  output$pr_table <- DT::renderDataTable({
    pr <- pr_data()
    req(pr)
    pr$rank <- pagerankr:::.score_rank(pr$pagerank)
    pr$pagerank <- round(pr$pagerank, 8)
    pr <- pr[order(pr$rank), ]
    # DT counts columns from 0, and the row names would be the first.
    by_rank <- match("rank", names(pr)) - 1
    DT::datatable(
      pr,
      rownames = FALSE,
      options = list(pageLength = 25, order = list(list(by_rank, "asc")))
    )
  })

  # --- Distribution ---
  output$pr_histogram <- renderPlot({
    pr <- pr_data()
    req(pr)
    hist(pr$pagerank, breaks = 30, col = "#4dabf7", border = "white",
         main = "PageRank Distribution", xlab = "PageRank Score",
         ylab = "Frequency")
  })

  output$pr_cumulative <- renderPlot({
    pr <- pr_data()
    req(pr)
    sorted_pr <- sort(pr$pagerank, decreasing = TRUE)
    cumshare <- cumsum(sorted_pr) / sum(sorted_pr)
    plot(seq_along(cumshare), cumshare, type = "l", lwd = 2, col = "#1971c2",
         main = "Cumulative PageRank Share",
         xlab = "Number of Pages (ranked)", ylab = "Cumulative Share",
         ylim = c(0, 1))
    abline(h = 0.5, lty = 2, col = "#adb5bd")
    abline(h = 0.8, lty = 2, col = "#adb5bd")
  })

  # --- Redirect Audit ---
  output$audit_report <- renderPrint({
    redir <- redirects_data()
    if (is.null(redir) || nrow(redir) == 0) {
      cat(
        "No redirects loaded.",
        "Upload a redirects CSV to see the audit report."
      )
      return(invisible(NULL))
    }

    edges <- edges_data()
    audit <- pagerankr::audit_redirects(
      redir,
      edge_list_df = edges,
      edge_from_col = input$from_col,
      edge_to_col = input$to_col
    )
    print(audit)
  })

  # --- Export downloads ---
  # Runs a download, showing its errors in the app: a failed download shows
  # nothing by itself.
  download_or_notify <- function(expr) {
    tryCatch(expr, error = function(e) {
      if (nzchar(conditionMessage(e))) {
        showNotification(conditionMessage(e), type = "error")
      }
      stop(e)
    })
  }

  # Missing scores are reported with the graph, so not again here.
  export_scored_graph <- function(file, format) {
    download_or_notify({
      req(pr_data())
      suppressWarnings(
        pagerankr::export_graph(pr_data(), graph_links(), file, format = format)
      )
    })
  }

  output$dl_graphml <- downloadHandler(
    filename = function() "pagerank_graph.graphml",
    content = function(file) export_scored_graph(file, "graphml")
  )

  output$dl_dot <- downloadHandler(
    filename = function() "pagerank_graph.dot",
    content = function(file) export_scored_graph(file, "dot")
  )

  output$dl_edgelist <- downloadHandler(
    filename = function() "pagerank_edges.csv",
    # export_graph() writes two files for an edge list. A download is one, and
    # the scores have a download of their own.
    content = function(file) {
      download_or_notify({
        req(pr_data())
        pagerankr:::.write_csv_utf8(graph_links(), file)
      })
    }
  )

  output$dl_pr_csv <- downloadHandler(
    filename = function() "pagerank_results.csv",
    content = function(file) {
      pr <- pr_data()
      req(pr)
      pagerankr:::.write_csv_utf8(pr, file)
    }
  )
}

shinyApp(ui = ui, server = server)
