# Tests for export_graph()

describe("export_graph GraphML format", {
  it("writes a valid GraphML file", {
    edges <- data.frame(
      from = c("A", "B", "C"),
      to = c("B", "C", "A")
    )
    pr <- pagerank(edges, clean_urls = FALSE)
    tmp <- tempfile(fileext = ".graphml")
    on.exit(unlink(tmp))

    result <- export_graph(pr, edges, tmp, format = "graphml")
    expect_equal(result, tmp)
    expect_true(file.exists(tmp))
    content <- readLines(tmp)
    expect_true(any(grepl("graphml", content, ignore.case = TRUE)))
  })

  it("includes pagerank as vertex attribute", {
    edges <- data.frame(
      from = c("A", "B"), to = c("B", "A")
    )
    pr <- pagerank(edges, clean_urls = FALSE)
    tmp <- tempfile(fileext = ".graphml")
    on.exit(unlink(tmp))

    export_graph(pr, edges, tmp, format = "graphml")
    content <- paste(readLines(tmp), collapse = "\n")
    expect_true(grepl("pagerank", content, fixed = TRUE))
  })
})


describe("export_graph DOT format", {
  it("writes a valid DOT file", {
    edges <- data.frame(
      from = c("A", "B", "C"),
      to = c("B", "C", "A")
    )
    pr <- pagerank(edges, clean_urls = FALSE)
    tmp <- tempfile(fileext = ".dot")
    on.exit(unlink(tmp))

    export_graph(pr, edges, tmp, format = "dot")
    expect_true(file.exists(tmp))
    content <- readLines(tmp)
    expect_true(any(grepl("digraph pagerank", content, fixed = TRUE)))
    expect_true(any(grepl("->", content, fixed = TRUE)))
    # Check PR values are included
    full <- paste(content, collapse = "\n")
    expect_true(grepl("PR:", full, fixed = TRUE))
  })

  it("handles URLs with special characters", {
    edges <- data.frame(
      from = "http://example.com/a",
      to = "http://example.com/b"
    )
    pr <- pagerank(edges, clean_urls = FALSE)
    tmp <- tempfile(fileext = ".dot")
    on.exit(unlink(tmp))

    export_graph(pr, edges, tmp, format = "dot")
    expect_true(file.exists(tmp))
  })
})


describe("export_graph edgelist format", {
  it("writes edge and node CSV files", {
    edges <- data.frame(
      from = c("A", "B"), to = c("B", "A")
    )
    pr <- pagerank(edges, clean_urls = FALSE)
    tmp <- tempfile(fileext = ".csv")
    on.exit({
      base <- tools::file_path_sans_ext(tmp)
      unlink(paste0(base, "_edges.csv"))
      unlink(paste0(base, "_nodes.csv"))
    })

    expect_message(
      export_graph(pr, edges, tmp, format = "edgelist"),
      "Wrote:"
    )

    base <- tools::file_path_sans_ext(tmp)
    expect_true(file.exists(paste0(base, "_edges.csv")))
    expect_true(file.exists(paste0(base, "_nodes.csv")))

    nodes <- read.csv(paste0(base, "_nodes.csv"))
    expect_true("pagerank" %in% names(nodes))
  })
})


describe("export_graph with extra attributes", {
  it("includes edge attributes", {
    edges <- data.frame(
      from = c("A", "B"), to = c("B", "A"),
      weight = c(1.0, 2.0)
    )
    pr <- pagerank(edges, clean_urls = FALSE)
    tmp <- tempfile(fileext = ".graphml")
    on.exit(unlink(tmp))

    export_graph(pr, edges, tmp,
      format = "graphml",
      edge_attrs = "weight"
    )
    content <- paste(readLines(tmp), collapse = "\n")
    expect_true(grepl("weight", content, fixed = TRUE))
  })
})


describe("export_graph pajek format", {
  it("writes a pajek file", {
    edges <- data.frame(
      from = c("A", "B"), to = c("B", "A")
    )
    pr <- pagerank(edges, clean_urls = FALSE)
    tmp <- tempfile(fileext = ".net")
    on.exit(unlink(tmp))

    result <- export_graph(pr, edges, tmp, format = "pajek")
    expect_equal(result, tmp)
    expect_true(file.exists(tmp))
  })
})


describe("export_graph node_attrs parameter", {
  it("includes additional node attributes from pagerank_df", {
    edges <- data.frame(
      from = c("A", "B", "C"), to = c("B", "C", "A")
    )
    pr <- pagerank(edges, clean_urls = FALSE)
    pr$my_rank <- seq_len(nrow(pr))
    tmp <- tempfile(fileext = ".graphml")
    on.exit(unlink(tmp))

    export_graph(pr, edges, tmp,
      format = "graphml",
      node_attrs = list(rank = "my_rank")
    )
    content <- paste(readLines(tmp), collapse = "\n")
    expect_true(grepl("rank", content, fixed = TRUE))
  })
})


describe("export_graph missing vertices in edge list", {
  it("adds vertices from edge list not in pagerank_df", {
    # pagerank_df only has A, but edges reference A and B
    pr <- data.frame(node_name = "A", pagerank = 1.0)
    edges <- data.frame(from = "A", to = "B")
    tmp <- tempfile(fileext = ".graphml")
    on.exit(unlink(tmp))

    expect_warning(
      export_graph(pr, edges, tmp, format = "graphml"),
      "1 linked URL has no score in `pagerank_df` and gets 0: `B`. ",
      fixed = TRUE
    )
    g <- igraph::read_graph(tmp, format = "graphml")
    expect_equal(igraph::V(g)$name, c("A", "B"))
    expect_equal(igraph::V(g)$pagerank, c(1, 0))
  })

  it("counts the URLs and names the first three", {
    pr <- data.frame(node_name = "A", pagerank = 1.0)
    edges <- data.frame(from = "A", to = c("B", "C", "D", "E"))
    tmp <- tempfile(fileext = ".dot")
    on.exit(unlink(tmp))
    expect_warning(
      export_graph(pr, edges, tmp, format = "dot"),
      "4 linked URLs have no score .* get 0, such as `B`, `C`, `D`\\. "
    )
    expect_warning(
      export_graph(pr, edges[1:2, ], tmp, format = "dot"), "get 0: `B`, `C`"
    )
  })

  it("has no other attributes for a URL without a score", {
    pr <- data.frame(node_name = "A", pagerank = 1, rank = 1L)
    tmp <- tempfile(fileext = ".graphml")
    on.exit(unlink(tmp))
    expect_warning(
      export_graph(
        pr, data.frame(from = "A", to = "B"), tmp,
        node_attrs = list(rank = "rank")
      ),
      "`B`"
    )
    g <- igraph::read_graph(tmp, format = "graphml")
    expect_equal(igraph::V(g)$rank, c(1, NaN))
  })

  it("has no TRUE for a page without a score in a column of FALSE", {
    pr <- data.frame(node_name = c("A", "C"), pagerank = 0.5, orphan = FALSE)
    tmp <- withr::local_tempfile(fileext = ".graphml")
    expect_warning(
      export_graph(
        pr, data.frame(from = "A", to = "B"), tmp,
        node_attrs = list(orphan = "orphan")
      ),
      "`B`"
    )
    g <- igraph::read_graph(tmp, format = "graphml")
    expect_identical(igraph::V(g)$name, c("A", "C", "B"))
    expect_equal(igraph::V(g)$orphan, c(0, 0, NaN))
  })

  it("matches scores with canonicals, resolved as the help says", {
    crawled <- data.frame(
      from = paste0("https://e.com/", c("", "p", "r", "q")),
      to = paste0("https://e.com/", c("p", "r", "q", "a"))
    )
    # The canonical of /p redirects, and /r both redirects and declares one.
    # /a declares /b, which redirects to /d but declares /c.
    canonicals <- data.frame(
      from = paste0("https://e.com/", c("p", "r", "a", "b")),
      to = paste0("https://e.com/", c("old", "other", "b", "c"))
    )
    redirects <- data.frame(
      from = paste0("https://e.com/", c("old", "r", "b")),
      to = paste0("https://e.com/", c("new", "", "d"))
    )
    pr <- suppressMessages(pagerank(
      crawled, redirects_df = redirects, canonicals_df = canonicals
    ))
    cleaned <- lapply(
      list(redirects, canonicals, crawled), clean_url_columns,
      columns = c("from", "to")
    )
    fold <- build_fold_map(cleaned[[1]], cleaned[[2]])
    links <- resolve_links(
      cleaned[[3]], redirects_df = fold, clean_urls = FALSE
    )
    expect_setequal(unlist(links[c("from", "to")]), pr$node_name)
    tmp <- tempfile(fileext = ".dot")
    on.exit(unlink(tmp))
    expect_no_warning(export_graph(pr, links, tmp, format = "dot"))
  })

  it("does not warn once the links are resolved as they were scored", {
    crawled <- data.frame(
      from = c("https://e.com", "https://e.com/a?utm_source=x"),
      to = c("https://e.com/old", "https://e.com")
    )
    redirects <- data.frame(from = "https://e.com/old", to = "https://e.com/a")
    pr <- pagerank(crawled, redirects_df = redirects)
    tmp <- tempfile(fileext = ".graphml")
    on.exit(unlink(tmp))
    expect_warning(
      export_graph(pr, crawled, tmp),
      "3 linked URLs .*`https://e.com`, .*`resolve_links\\(\\)`"
    )
    links <- resolve_links(crawled, redirects)
    expect_no_warning(export_graph(pr, links, tmp))
    g <- igraph::read_graph(tmp, format = "graphml")
    expect_equal(igraph::V(g)$name, pr$node_name)
    expect_equal(igraph::V(g)$pagerank, pr$pagerank)
    expect_equal(igraph::ecount(g), 2)
  })
})


describe("export_graph DOT with zero pagerank", {
  it("handles max_pr == 0 without error", {
    pr <- data.frame(
      node_name = c("A", "B"), pagerank = c(0, 0)
    )
    edges <- data.frame(from = "A", to = "B")
    tmp <- tempfile(fileext = ".dot")
    on.exit(unlink(tmp))

    export_graph(pr, edges, tmp, format = "dot")
    expect_true(file.exists(tmp))
    content <- readLines(tmp)
    expect_true(any(grepl("digraph pagerank", content, fixed = TRUE)))
  })
})


describe("export_graph edgelist with no file extension", {
  it("defaults to csv extension when file has none", {
    edges <- data.frame(
      from = c("A", "B"), to = c("B", "A")
    )
    pr <- pagerank(edges, clean_urls = FALSE)
    tmp <- tempfile(fileext = "")
    on.exit({
      unlink(paste0(tmp, "_edges.csv"))
      unlink(paste0(tmp, "_nodes.csv"))
    })

    expect_message(
      export_graph(pr, edges, tmp, format = "edgelist"),
      "Wrote:"
    )
    expect_true(file.exists(paste0(tmp, "_edges.csv")))
    expect_true(file.exists(paste0(tmp, "_nodes.csv")))
  })
})


describe("export_graph input validation", {
  it("errors on non-data-frame pagerank_df", {
    expect_error(
      export_graph("bad", data.frame(from = "A", to = "B"), tempfile()),
      "must be a data frame"
    )
  })

  it("errors on missing PR url column", {
    pr <- data.frame(x = "A", y = 0.5)
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      export_graph(pr, edges, tempfile(), format = "graphml"),
      "must have.*node_name"
    )
  })

  it("errors on missing PR score column", {
    pr <- data.frame(node_name = "A", wrong = 0.5)
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      export_graph(pr, edges, tempfile(), format = "graphml"),
      "must have.*pagerank"
    )
  })

  it("errors on non-data-frame edge_list_df", {
    pr <- data.frame(node_name = "A", pagerank = 0.5)
    expect_error(
      export_graph(pr, "not_a_df", tempfile(), format = "graphml"),
      "must be a data frame"
    )
  })

  it("errors on missing edge list columns", {
    pr <- data.frame(node_name = "A", pagerank = 0.5)
    edges <- data.frame(x = "A", y = "B")
    expect_error(
      export_graph(pr, edges, tempfile(), format = "graphml"),
      "must have.*from.*to"
    )
  })

  it("errors on invalid file path", {
    pr <- data.frame(node_name = "A", pagerank = 0.5)
    edges <- data.frame(from = "A", to = "B")
    expect_error(
      export_graph(pr, edges, 123, format = "graphml"),
      "must be a single file path"
    )
  })
})


# Round trips: what a file gives back. Three pages in a ring have a third of
# the score each. A quote, a backslash and an accent are what a format can trip
# over in a name.

ring_pages <- c("A", "B \"b\" \\", "C\u00e9")
ring_edges <- data.frame(
  from = ring_pages, to = ring_pages[c(2, 3, 1)],
  n = c(5L, NA, 7L), flag = c(FALSE, NA, TRUE), text = c("x", NA, "a, b")
)
ring_scores <- data.frame(
  node_name = ring_pages, pagerank = rep(1 / 3, 3),
  visits = c(10L, NA, 30L), indexable = c(FALSE, NA, FALSE),
  title = c("One \"1\"", NA, "")
)
ring_node_attrs <- list(
  visits = "visits", indexable = "indexable", title = "title"
)
ring_edge_attrs <- c("n", "flag", "text")

# The bytes of a file as text, marked as UTF-8 whatever the locale.
utf8_text <- function(path) {
  text <- rawToChar(readBin(path, "raw", file.size(path)))
  Encoding(text) <- "UTF-8"
  text
}

# Whether a file holds the text, byte for byte.
has_utf8 <- function(path, text) {
  grepl(
    enc2utf8(text), utf8_text(path),
    fixed = TRUE, useBytes = TRUE
  )
}

# The statements of a DOT file as Graphviz reads them: a quoted string ends at
# the first quote without a backslash, and only `\"` is an escape.
read_dot <- function(path) {
  quoted <- "\"(?:[^\"\\\\]|\\\\.)*\""
  id <- paste0("(?:", quoted, "|[A-Za-z_][A-Za-z0-9_]*)")
  lines <- strsplit(utf8_text(path), "\r?\n")[[1]]
  statement <- paste0(
    "^  (", quoted, ")(?: -> (", quoted, "))?",
    "(?: \\[((?:", id, "=", quoted, " ?)*)\\])?;$"
  )
  parts <- regmatches(lines, regexec(statement, lines, perl = TRUE))
  parts <- do.call(rbind, parts[lengths(parts) > 0])
  value <- function(x) {
    x <- sub("^\"(.*)\"$", "\\1", x)
    gsub("\\\\(.)", "\\1", gsub("\\n", "\n", x, fixed = TRUE))
  }
  pairs <- lapply(parts[, 4], function(attrs) {
    pair <- paste0(id, "=", quoted)
    found <- regmatches(attrs, gregexpr(pair, attrs, perl = TRUE))[[1]]
    key <- sub("=.*", "", found)
    values <- value(substring(found, nchar(key) + 2L))
    stats::setNames(values, gsub("\"", "", key, fixed = TRUE))
  })
  list(
    from = value(parts[, 2]), to = value(parts[, 3]), attrs = pairs,
    n_lines = length(lines)
  )
}

describe("a round trip through export_graph()", {
  it("keeps names, scores and missing values in GraphML", {
    file <- withr::local_tempfile(fileext = ".graphml")
    out <- expect_invisible(export_graph(
      ring_scores, ring_edges, file,
      node_attrs = ring_node_attrs, edge_attrs = ring_edge_attrs
    ))
    expect_identical(out, file)
    g <- igraph::read_graph(file, format = "graphml")
    pages <- igraph::vertex_attr(g)
    # In a C locale igraph does not mark the text it reads.
    Encoding(pages$name) <- "UTF-8"
    expect_identical(pages$name, enc2utf8(ring_pages))
    expect_equal(pages$pagerank, rep(1 / 3, 3), tolerance = 1e-14)
    # igraph has no missing text, and reads it as empty.
    expect_identical(is.na(pages$visits), c(FALSE, TRUE, FALSE))
    expect_equal(pages$visits[c(1, 3)], c(10, 30))
    expect_identical(is.na(pages$indexable), c(FALSE, TRUE, FALSE))
    expect_equal(pages$indexable[c(1, 3)], c(0, 0))
    expect_identical(pages$title, c("One \"1\"", "", ""))

    expect_equal(igraph::ends(g, 1:3, names = FALSE), cbind(1:3, c(2, 3, 1)))
    links <- igraph::edge_attr(g)
    expect_identical(is.na(links$n), c(FALSE, TRUE, FALSE))
    expect_equal(links$n[c(1, 3)], c(5, 7))
    expect_identical(is.na(links$flag), c(FALSE, TRUE, FALSE))
    expect_equal(links$flag[c(1, 3)], c(0, 1))
    expect_identical(links$text, c("x", "", "a, b"))
  })

  it("leaves missing text out of GraphML, and keeps empty text", {
    file <- withr::local_tempfile(fileext = ".graphml")
    scores <- ring_scores
    # No text stands for a missing one: "NA" is a title like any other.
    scores$title <- c("NA", NA, "")
    export_graph(scores, ring_edges, file, node_attrs = list(title = "title"))
    lines <- readLines(file, encoding = "UTF-8")
    is_title <- grepl("<data key=\"v_title\">", lines, fixed = TRUE)
    titles <- trimws(lines[is_title])
    expect_identical(titles, c(
      "<data key=\"v_title\">NA</data>", "<data key=\"v_title\"></data>"
    ))
  })

  it("keeps a complete TRUE/FALSE column as it is in GraphML", {
    file <- withr::local_tempfile(fileext = ".graphml")
    scores <- cbind(ring_scores, home = c(TRUE, FALSE, FALSE))
    export_graph(scores, ring_edges, file, node_attrs = list(home = "home"))
    g <- igraph::read_graph(file, format = "graphml")
    expect_identical(igraph::V(g)$home, c(TRUE, FALSE, FALSE))
  })

  it("writes factors and dates as text in GraphML", {
    file <- withr::local_tempfile(fileext = ".graphml")
    scores <- ring_scores
    scores$kind <- factor(c("home", NA, "post"))
    scores$seen <- as.Date(c("2024-02-29", NA, "2024-03-01"))
    export_graph(
      scores, ring_edges, file, node_attrs = list(kind = "kind", seen = "seen")
    )
    g <- igraph::read_graph(file, format = "graphml")
    expect_identical(igraph::V(g)$kind, c("home", "", "post"))
    expect_identical(igraph::V(g)$seen, c("2024-02-29", "", "2024-03-01"))
  })

  it("keeps names, scores and missing values in DOT", {
    file <- withr::local_tempfile(fileext = ".dot")
    out <- export_graph(
      ring_scores, ring_edges, file, "dot",
      node_attrs = ring_node_attrs, edge_attrs = ring_edge_attrs
    )
    expect_identical(out, file)
    dot <- read_dot(file)
    is_page <- dot$to == ""
    # Four lines open the file, a blank one follows the pages, `}` closes it.
    expect_identical(dot$n_lines, 4L + 3L + 1L + 3L + 1L)
    expect_identical(enc2utf8(dot$from[is_page]), enc2utf8(ring_pages))
    expect_identical(enc2utf8(dot$from[!is_page]), enc2utf8(ring_pages))
    expect_identical(
      enc2utf8(dot$to[!is_page]), enc2utf8(ring_pages[c(2, 3, 1)])
    )

    # The same score everywhere, so the greatest width everywhere.
    pages <- dot$attrs[is_page]
    expect_identical(pages[[1]], c(
      label = "A\nPR: 0.333333", width = "2", pagerank = "0.333333333333333",
      visits = "10", indexable = "false", title = "One \"1\""
    ))
    expect_named(pages[[2]], c("label", "width", "pagerank"))
    expect_identical(pages[[3]][4:6], c(
      visits = "30", indexable = "false", title = ""
    ))
    expect_identical(dot$attrs[!is_page], list(
      c(n = "5", flag = "false", text = "x"),
      stats::setNames(character(), character()),
      c(n = "7", flag = "true", text = "a, b")
    ))
  })

  it("keeps names, scores and missing values in the two CSV files", {
    folder <- withr::local_tempdir()
    expect_message(
      out <- export_graph(
        ring_scores, ring_edges, file.path(folder, "links.csv"), "edgelist",
        node_attrs = ring_node_attrs, edge_attrs = ring_edge_attrs
      ),
      "links_edges.csv.*links_nodes.csv"
    )
    expect_identical(out, c(
      edges = file.path(folder, "links_edges.csv"),
      nodes = file.path(folder, "links_nodes.csv")
    ))
    expect_setequal(list.files(folder, full.names = TRUE), out)

    links <- utils::read.csv(out[["edges"]], encoding = "UTF-8")
    expect_identical(links[c("n", "flag", "text")], ring_edges[3:5])
    expect_identical(enc2utf8(links$from), enc2utf8(ring_pages))
    expect_identical(enc2utf8(links$to), enc2utf8(ring_pages[c(2, 3, 1)]))
    pages <- utils::read.csv(out[["nodes"]], encoding = "UTF-8")
    expect_named(
      pages, c("name", "pagerank", "visits", "indexable", "title")
    )
    expect_identical(enc2utf8(pages$name), enc2utf8(ring_pages))
    expect_equal(pages$pagerank, rep(1 / 3, 3), tolerance = 1e-14)
    expect_identical(pages[3:5], ring_scores[3:5])
  })

  it("keeps names and links in Pajek, with a missing weight as missing", {
    file <- withr::local_tempfile(fileext = ".net")
    scores <- data.frame(node_name = c("A", "B b", "C\\"), pagerank = 1 / 3)
    links <- data.frame(
      from = c("A", "B b", "C\\"), to = c("B b", "C\\", "A"),
      weight = c(1.5, NA, 100000)
    )
    expect_no_warning(
      out <- export_graph(scores, links, file, "pajek", edge_attrs = "weight")
    )
    expect_identical(out, file)
    expect_identical(readLines(file), c(
      "*Vertices 3", "1 \"A\"", "2 \"B b\"", "3 \"C\\\"",
      "*Arcs", "1 2 1.5", "2 3", "3 1 100000"
    ))
    g <- igraph::read_graph(file, format = "pajek")
    expect_identical(igraph::V(g)$id, scores$node_name)
    expect_true(igraph::is_directed(g))
    expect_equal(igraph::ends(g, 1:3, names = FALSE), cbind(1:3, c(2, 3, 1)))
    expect_identical(is.na(igraph::E(g)$weight), c(FALSE, TRUE, FALSE))
    expect_equal(igraph::E(g)$weight[c(1, 3)], c(1.5, 100000))
  })

  it("marks a Pajek file with other letters as UTF-8, and escapes quotes", {
    file <- withr::local_tempfile(fileext = ".net")
    export_graph(ring_scores, ring_edges, file, "pajek")
    # Pajek reads UTF-8 only after a byte-order mark, and a quote as a code.
    expect_identical(
      strsplit(enc2utf8(utf8_text(file)), "\r?\n")[[1]][1:4],
      enc2utf8(c(
        "\ufeff*Vertices 3", "1 \"A\"", "2 \"B &#34;b&#34; \\\"",
        "3 \"C\u00e9\""
      ))
    )
  })
})


describe("export_graph() writes UTF-8", {
  formats <- c("graphml", "dot", "edgelist", "pajek")

  # The folder's files after an export in each format.
  export_all <- function(scores, links, folder) {
    for (format in formats) {
      suppressMessages(suppressWarnings(export_graph(
        scores, links, file.path(folder, format), format,
        node_attrs = list(title = "title")
      )))
    }
    list.files(folder, full.names = TRUE)
  }

  it("in a C locale, also for text without an encoding mark", {
    folder <- withr::local_tempdir()
    withr::local_locale(c(LC_CTYPE = "C"))
    skip_if_not(
      identical(Sys.getlocale("LC_CTYPE"), "C"), "cannot switch to the C locale"
    )
    # A C locale reads a UTF-8 file without marking its text.
    unmarked <- c("C\u00e9", "D")
    Encoding(unmarked) <- "unknown"
    for (pages in list(c("C\u00e9", "D"), unmarked)) {
      scores <- data.frame(node_name = pages, pagerank = 0.5, title = pages)
      links <- data.frame(from = pages, to = rev(pages))
      files <- export_all(scores, links, folder)
      expect_length(files, 5L)
      for (path in files) {
        expect_true(has_utf8(path, "C\u00e9"), label = basename(path))
        # How R spells a character that its locale doesn't have.
        expect_false(has_utf8(path, "<U+"), label = basename(path))
        expect_false(has_utf8(path, "<c3>"), label = basename(path))
      }
    }
  })

  it("for names in Latin-1", {
    folder <- withr::local_tempdir()
    pages <- c(iconv("C\u00e9", "UTF-8", "latin1"), "D")
    scores <- data.frame(node_name = pages, pagerank = 0.5, title = pages)
    links <- data.frame(from = pages, to = rev(pages))
    for (path in export_all(scores, links, folder)) {
      expect_true(has_utf8(path, "C\u00e9"), label = basename(path))
      expect_true(validUTF8(utf8_text(path)), label = basename(path))
    }
  })
})


describe("export_graph() with columns it can't write", {
  edges <- data.frame(from = c("A", "B"), to = c("B", "A"), weight = 1:2)
  pr <- data.frame(node_name = c("A", "B"), pagerank = 0.5, rank = 1L)

  it("stops on a mistyped column, whatever the format", {
    file <- file.path(withr::local_tempdir(), "graph")
    for (format in c("graphml", "dot", "edgelist", "pajek")) {
      expect_error(
        export_graph(pr, edges, file, format, edge_attrs = "wieght"),
        paste0(
          "`edge_attrs` 'wieght' not found in `edge_list_df`. ",
          "It has `from`, `to`, `weight`."
        ),
        fixed = TRUE
      )
      expect_error(
        export_graph(
          pr, edges, file, format, node_attrs = list(a = "rnk", b = "depth")
        ),
        paste0(
          "`node_attrs` 'rnk', 'depth' not found in `pagerank_df`. ",
          "It has `node_name`, `pagerank`, `rank`."
        ),
        fixed = TRUE
      )
    }
    expect_length(list.files(dirname(file)), 0L)
  })

  it("takes a list or a character vector, with or without new names", {
    file <- withr::local_tempfile(fileext = ".graphml")
    page_columns <- function(node_attrs) {
      export_graph(pr, edges, file, node_attrs = node_attrs)
      g <- igraph::read_graph(file, format = "graphml")
      setdiff(igraph::vertex_attr_names(g), c("name", "pagerank", "id"))
    }
    expect_identical(page_columns("rank"), "rank")
    expect_identical(page_columns(list("rank")), "rank")
    expect_identical(page_columns(c(place = "rank")), "place")
    expect_identical(page_columns(list(place = "rank", "rank")), c(
      "place", "rank"
    ))
    export_graph(pr, edges, file, edge_attrs = c(clicks = "weight"))
    g <- igraph::read_graph(file, format = "graphml")
    expect_identical(igraph::edge_attr_names(g), "clicks")
  })

  it("does not let a column take the place of a page name or a score", {
    file <- withr::local_tempfile(fileext = ".graphml")
    expect_error(
      export_graph(pr, edges, file, node_attrs = list(name = "rank")),
      paste0(
        "`node_attrs` can't write 'rank' as `name`: the file has 'node_name' ",
        "under that name."
      ),
      fixed = TRUE
    )
    links <- stats::setNames(cbind(edges, from = 1:2), c("a", "b", "w", "from"))
    expect_error(
      export_graph(
        pr, links, file, edge_from_col = "a", edge_to_col = "b",
        edge_attrs = "from"
      ),
      "`edge_attrs` can't write 'from' as `from`: the file has 'a' under",
      fixed = TRUE
    )
    twice <- stats::setNames(c("weight", "to"), c("n", "n"))
    expect_error(
      export_graph(pr, edges, file, edge_attrs = twice),
      "`edge_attrs` can't write 'to' as `n`: the file has 'weight' under",
      fixed = TRUE
    )
    # Asking for every column is fine.
    export_graph(
      pr, edges, file, node_attrs = names(pr)[2:3], edge_attrs = names(edges)
    )
    g <- igraph::read_graph(file, format = "graphml")
    expect_identical(igraph::V(g)$name, c("A", "B"))
    expect_identical(igraph::edge_attr_names(g), "weight")
  })

  it("warns about what Pajek has no place for", {
    file <- withr::local_tempfile(fileext = ".net")
    edges$region <- c("nav", "main")
    expect_warning(
      export_graph(
        pr, edges, file, "pajek",
        node_attrs = "rank", edge_attrs = c("weight", "region")
      ),
      "left out: `rank`, `region`.",
      fixed = TRUE
    )
    expect_identical(readLines(file)[5:6], c("1 2 1", "2 1 2"))
    # A weight that isn't a number has no place either.
    expect_warning(
      export_graph(pr, edges, file, "pajek", edge_attrs = c(weight = "region")),
      "left out: `weight`.",
      fixed = TRUE
    )
    expect_identical(readLines(file)[5:6], c("1 2", "2 1"))
  })

  it("stops when a page has two rows", {
    file <- withr::local_tempfile()
    twice <- pr[c(1, 2, 1), ]
    for (format in c("graphml", "dot", "edgelist", "pajek")) {
      expect_error(
        export_graph(twice, edges, file, format),
        "`pagerank_df` has more than one row for `A`.",
        fixed = TRUE
      )
    }
  })
})


describe("export_graph() with a link that has a missing end", {
  it("leaves the link out, as pagerank() does", {
    links <- data.frame(
      from = c("A", NA, "B", "C", "X"), to = c("B", "C", "C", "A", NA),
      n = 1:5
    )
    pr <- pagerank(links[1:2], clean_urls = FALSE)
    expect_setequal(pr$node_name, c("A", "B", "C"))
    folder <- withr::local_tempdir()

    # X has no link left, so nothing is said about its missing score.
    file <- file.path(folder, "graph.graphml")
    expect_no_warning(export_graph(pr, links, file, edge_attrs = "n"))
    g <- igraph::read_graph(file, format = "graphml")
    expect_identical(
      igraph::as_edgelist(g),
      cbind(c("A", "B", "C"), c("B", "C", "A"))
    )
    expect_equal(igraph::E(g)$n, c(1, 3, 4))

    file <- file.path(folder, "graph.dot")
    expect_no_warning(export_graph(pr, links, file, "dot"))
    dot <- read_dot(file)
    expect_identical(dot$to[dot$to != ""], c("B", "C", "A"))

    file <- file.path(folder, "graph.csv")
    files <- suppressMessages(export_graph(pr, links, file, "edgelist"))
    expect_identical(
      utils::read.csv(files[["edges"]]),
      data.frame(from = c("A", "B", "C"), to = c("B", "C", "A"))
    )

    file <- file.path(folder, "graph.net")
    export_graph(pr, links, file, "pajek")
    expect_length(readLines(file), 1L + 3L + 1L + 3L)
  })

  it("writes the pages when no link is left", {
    pr <- data.frame(node_name = c("A", "B"), pagerank = c(0.5, NA))
    links <- data.frame(from = "A", to = NA)
    folder <- withr::local_tempdir()
    file <- file.path(folder, "graph.dot")
    export_graph(pr, links, file, "dot")
    dot <- read_dot(file)
    expect_identical(dot$from, c("A", "B"))
    # A page without a score has its name alone, and no width.
    expect_identical(dot$attrs[[2]], c(label = "B"))
    file <- file.path(folder, "graph.net")
    export_graph(pr, links, file, "pajek")
    expect_identical(
      readLines(file), c("*Vertices 2", "1 \"A\"", "2 \"B\"", "*Arcs")
    )
    file <- file.path(folder, "graph.graphml")
    export_graph(pr, links, file)
    g <- igraph::read_graph(file, format = "graphml")
    expect_identical(igraph::V(g)$name, c("A", "B"))
    expect_identical(is.na(igraph::V(g)$pagerank), c(FALSE, TRUE))
    expect_equal(igraph::ecount(g), 0)
  })
})


describe("export_graph() DOT text", {
  it("keeps a name with a backslash inside its quotes", {
    # The second name would end the quotes and add an attribute of its own.
    pages <- c("a\\", "x\\\" [URL=\"b\"]; //", "two\nlines")
    pr <- data.frame(node_name = pages, pagerank = c(0.5, 0.25, 0.25))
    links <- data.frame(from = pages, to = pages[c(2, 3, 1)])
    file <- withr::local_tempfile(fileext = ".dot")
    export_graph(pr, links, file, "dot")
    lines <- readLines(file)
    expect_identical(lines[5:7], c(
      r"(  "a\\" [label="a\\\nPR: 0.5" width="2" pagerank="0.5"];)",
      paste0(
        r"(  "x\\\" [URL=\"b\"]; //" [label="x\\\" [URL=\"b\"]; //\nPR: 0.25")",
        r"( width="1.25" pagerank="0.25"];)"
      ),
      paste0(
        r"(  "two\nlines" [label="two\nlines\nPR: 0.25")",
        r"( width="1.25" pagerank="0.25"];)"
      )
    ))
    dot <- read_dot(file)
    expect_identical(dot$from, c(pages, pages))
    expect_identical(dot$to[4:6], pages[c(2, 3, 1)])
    expect_named(dot$attrs[[2]], c("label", "width", "pagerank"))
  })

  it("quotes a column name that DOT would misread", {
    pr <- data.frame(node_name = "A", pagerank = 1, a = 1, b = 2, c = 3)
    file <- withr::local_tempfile(fileext = ".dot")
    export_graph(
      pr, data.frame(from = "A", to = "A"), file, "dot",
      node_attrs = c("my \"a\"" = "a", Node = "b", c1 = "c")
    )
    expect_match(
      readLines(file)[5], r"( "my \"a\""="1" "Node"="2" c1="3"];)",
      fixed = TRUE
    )
  })

  it("lets a column replace the label", {
    pr <- data.frame(node_name = "A", pagerank = 1, title = "Home")
    file <- withr::local_tempfile(fileext = ".dot")
    export_graph(
      pr, data.frame(from = "A", to = "A"), file, "dot",
      node_attrs = list(label = "title")
    )
    expect_identical(read_dot(file)$attrs[[1]], c(
      width = "2", pagerank = "1", label = "Home"
    ))
  })
})
