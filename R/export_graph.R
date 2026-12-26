#' @title Export PageRank Graph
#' @description Writes a PageRank result and its links to a file for tools such
#'   as Gephi, yEd, Graphviz and Pajek: GraphML, DOT, Pajek, or two CSV files.
#'
#' @param pagerank_df A data frame with at least `node_name` and `pagerank`
#'   columns, as returned by [pagerank()].
#' @param edge_list_df A data frame of links with from/to columns, naming the
#'   pages as `pagerank_df` does. See Details.
#' @param file Path of the file to write. `"edgelist"` writes two files instead,
#'   named after it: `links.csv` gives `links_edges.csv` and `links_nodes.csv`.
#'   A file that is there already is replaced.
#' @param format Output format: `"graphml"`, `"dot"`, `"edgelist"` or
#'   `"pajek"`. See the section on what each one holds.
#' @param edge_from_col,edge_to_col Names of from/to columns in
#'   `edge_list_df`. Default `"from"` and `"to"`.
#' @param pr_url_col Name of the URL column in `pagerank_df`. Default
#'   `"node_name"` (matching [pagerank()] output).
#' @param pr_score_col Name of the PageRank score column. Default `"pagerank"`.
#' @param node_attrs,edge_attrs Optional names of more columns to write, from
#'   `pagerank_df` for the pages and from `edge_list_df` for the links, as a
#'   character vector or a list. An element's name is the column's name in the
#'   file: `list(place = "rank")` writes `rank` as `place`. A column that isn't
#'   there stops with an error.
#'
#' @details
#' [pagerank()] scores pages under their cleaned URLs, after redirects, so the
#' links as crawled can name pages that have no score. Pass them through
#' [resolve_links()] with the same cleaning and redirect settings first, as in
#' the last example. If you export weights, sort the links before that, as
#' `?resolve_links` shows. Otherwise a link can get a weight that the scores
#' don't use. A linked URL without a score is exported with a score of 0
#' and a warning. A link with a missing end is left out, as `pagerank()` does.
#'
#' If you scored with canonicals, clean the links, redirects and canonicals with
#' [clean_url_columns()] and the same settings. Combine the redirects and
#' canonicals with [build_fold_map()], and pass the result as `redirects_df` of
#' `resolve_links()`, with `clean_urls = FALSE`. If you scored with domain or
#' host filters, pass the resolved links through [filter_links_by_domain()] with
#' the same values.
#'
#' @section What each format holds:
#' All files are written as UTF-8.
#'
#' * `"graphml"`: page names, scores and all the columns you name. A missing
#'   value is left out of its page or link. `TRUE` and `FALSE` become 1 and 0 in
#'   a column with missing values, because some readers, igraph among them, take
#'   a missing one for `FALSE`.
#' * `"dot"`: the same, as attributes. A page's label shows its rounded score,
#'   and its width grows with it. A column written as `label` or `width` takes
#'   the place of these.
#' * `"edgelist"`: the same, with the links in one CSV file and the pages in the
#'   other. A missing value is `NA`.
#' * `"pajek"`: page names and links, but no scores or other page columns. A
#'   link can have one number, its weight: `edge_attrs = "weight"`, or
#'   `c(weight = "clicks")` for a column with another name. Other columns are
#'   left out with a warning. A double quote in a name is written as `&#34;`.
#'
#' @return The path of the file written, invisibly. For `"edgelist"`, the paths
#'   of both files, named `edges` and `nodes`.
#'
#' @export
#' @examples
#' edges <- data.frame(
#'   from = c("A", "B", "C"),
#'   to = c("B", "C", "A")
#' )
#' pr <- pagerank(edges, clean_urls = FALSE)
#'
#' # Export to GraphML (for Gephi)
#' tmp <- tempfile(fileext = ".graphml")
#' export_graph(pr, edges, file = tmp, format = "graphml")
#'
#' # Export as DOT (for Graphviz)
#' tmp_dot <- tempfile(fileext = ".dot")
#' export_graph(pr, edges, file = tmp_dot, format = "dot")
#'
#' # With cleaned URLs or redirects, resolve the links the same way first
#' crawled <- data.frame(
#'   from = c("https://example.com", "https://example.com/a"),
#'   to = c("https://example.com/old", "https://example.com/")
#' )
#' redirects <- data.frame(
#'   from = "https://example.com/old", to = "https://example.com/a"
#' )
#' pr <- pagerank(crawled, redirects_df = redirects)
#' links <- resolve_links(crawled, redirects_df = redirects)
#' export_graph(pr, links, file = tmp, format = "graphml")
export_graph <- function(pagerank_df,
                         edge_list_df,
                         file,
                         format = c("graphml", "dot", "edgelist", "pajek"),
                         edge_from_col = "from",
                         edge_to_col = "to",
                         pr_url_col = "node_name",
                         pr_score_col = "pagerank",
                         node_attrs = NULL,
                         edge_attrs = NULL) {
  format <- .match_choice(format)

  .export_validate(
    pagerank_df, edge_list_df, file,
    edge_from_col, edge_to_col, pr_url_col, pr_score_col
  )

  edges <- .export_edges(
    edge_list_df, c(from = edge_from_col, to = edge_to_col), edge_attrs
  )
  vertices <- .export_vertices(
    pagerank_df, c(name = pr_url_col, pagerank = pr_score_col), node_attrs,
    edges
  )

  writer <- switch(format,
    graphml = .write_graphml,
    dot = .write_dot,
    edgelist = .write_edgelist_csv,
    pajek = .write_pajek
  )
  invisible(writer(edges, vertices, file))
}


#' Validate export_graph arguments
#' @noRd
.export_validate <- function(pagerank_df, edge_list_df, file,
                             edge_from_col, edge_to_col,
                             pr_url_col, pr_score_col) {
  if (!is.data.frame(pagerank_df)) {
    stop("`pagerank_df` must be a data frame.", call. = FALSE)
  }
  if (!pr_url_col %in% names(pagerank_df)) {
    stop("`pagerank_df` must have a '", pr_url_col, "' column.", call. = FALSE)
  }
  if (!pr_score_col %in% names(pagerank_df)) {
    stop("`pagerank_df` must have a '", pr_score_col, "' column.",
      call. = FALSE
    )
  }
  if (!is.data.frame(edge_list_df)) {
    stop("`edge_list_df` must be a data frame.", call. = FALSE)
  }
  if (!all(c(edge_from_col, edge_to_col) %in% names(edge_list_df))) {
    stop("`edge_list_df` must have '", edge_from_col, "' and '",
      edge_to_col, "' columns.",
      call. = FALSE
    )
  }
  if (!is.character(file)) {
    stop("`file` must be a single file path string.", call. = FALSE)
  }
  if (length(file) != 1) {
    stop("`file` must be a single file path string.", call. = FALSE)
  }
  invisible(NULL)
}


#' The links to export: `from`, `to` and the columns asked for
#' @noRd
.export_edges <- function(edge_list_df, standard, edge_attrs) {
  edges <- .export_columns(
    edge_list_df, "edge_list_df", standard, edge_attrs, "edge_attrs"
  )
  edges$from <- as.character(edges$from)
  edges$to <- as.character(edges$to)
  # To pagerank() a link with a missing end is no link.
  edges[!is.na(edges$from) & !is.na(edges$to), , drop = FALSE]
}


#' The pages to export: `name`, `pagerank` and the columns asked for
#'
#' Linked pages that have no score follow the others, with a warning.
#' @noRd
.export_vertices <- function(pagerank_df, standard, node_attrs, edges) {
  vertices <- .export_columns(
    pagerank_df, "pagerank_df", standard, node_attrs, "node_attrs"
  )
  vertices$name <- as.character(vertices$name)
  twice <- unique(vertices$name[duplicated(vertices$name)])
  if (length(twice) > 0L) {
    stop(
      "`pagerank_df` has more than one row for ",
      toString(c(
        paste0("`", utils::head(twice, 3L), "`"),
        if (length(twice) > 3L) "..."
      )), ".",
      call. = FALSE
    )
  }

  unscored <- setdiff(c(edges$from, edges$to), vertices$name)
  .warn_unscored_urls(unscored)
  # A row number that is missing gives a row of missing values.
  vertices <- vertices[
    c(seq_len(nrow(vertices)), rep(NA_integer_, length(unscored))), ,
    drop = FALSE
  ]
  added <- nrow(vertices) - length(unscored) + seq_along(unscored)
  vertices$name[added] <- unscored
  vertices$pagerank[added] <- 0
  vertices
}


#' The columns to export, under the names they have in the file
#'
#' Numbers and TRUE/FALSE stay what they are. All the rest, such as factors and
#' dates, becomes text in UTF-8.
#' @param df_name,arg The arguments that take `df` and `attrs`, for errors.
#' @param standard The columns that every file has, by their names there.
#' @param attrs `node_attrs` or `edge_attrs`.
#' @noRd
.export_columns <- function(df, df_name, standard, attrs, arg) {
  attrs <- c(character(0), unlist(attrs))
  absent <- setdiff(attrs, names(df))
  if (length(absent) > 0L) {
    stop(
      "`", arg, "` ", toString(paste0("'", absent, "'")), " not found in `",
      df_name, "`. It has ", .shown_columns(df), ".",
      call. = FALSE
    )
  }
  in_file <- names(attrs)
  if (is.null(in_file)) in_file <- rep("", length(attrs))
  names(attrs) <- ifelse(nzchar(in_file), in_file, attrs)

  # One name in the file is one column, first of all the page and its score.
  chosen <- c(standard, attrs)
  first <- chosen[match(names(chosen), names(chosen))]
  clash <- which(chosen != first)
  if (length(clash) > 0L) {
    clash <- clash[1L]
    stop(
      "`", arg, "` can't write '", chosen[clash], "' as `",
      names(chosen)[clash], "`: the file has '", first[clash],
      "' under that name. Choose another one.",
      call. = FALSE
    )
  }
  chosen <- chosen[!duplicated(names(chosen))]

  columns <- lapply(chosen, function(col) {
    x <- df[[col]]
    if (is.numeric(x) || is.logical(x)) x else .export_utf8(x)
  })
  names(columns) <- .export_utf8(names(chosen))
  list2DF(columns)
}


#' Text in UTF-8
#'
#' A C locale does not mark the text it reads from a UTF-8 file, and
#' `enc2utf8()` would spell its bytes out there, as in `<c3><a9>`.
#' @noRd
.export_utf8 <- function(x) {
  x <- as.character(x)
  unmarked <- Encoding(x) == "unknown" & validUTF8(x)
  x[unmarked] <- `Encoding<-`(x[unmarked], "UTF-8")
  enc2utf8(x)
}


#' Warn about linked URLs that the export has to give a score of 0
#' @noRd
.warn_unscored_urls <- function(urls) {
  n <- length(urls)
  if (n == 0L) {
    return(invisible(NULL))
  }
  shown <- paste0("`", utils::head(urls, 3L), "`", collapse = ", ")
  warning(
    if (n == 1L) {
      paste0("1 linked URL has no score in `pagerank_df` and gets 0: ", shown)
    } else {
      paste0(
        n, " linked URLs have no score in `pagerank_df` and get 0",
        if (n > 3L) ", such as " else ": ", shown
      )
    },
    ". `pagerank()` scores cleaned URLs after redirects, canonicals and ",
    "filters, so prepare the links the same way, starting with ",
    "`resolve_links()`. See Details in `?export_graph`.",
    call. = FALSE
  )
}


#' Write GraphML, with igraph
#'
#' igraph writes a missing text as `NA` and a missing TRUE/FALSE as `true`. The
#' format has no missing value: a page or link lacks the element instead.
#' @noRd
.write_graphml <- function(edges, vertices, file) {
  # Missing text goes in as a word that no page or column holds, and its lines
  # come out again.
  text <- unlist(
    Filter(is.character, c(edges, vertices)), use.names = FALSE
  )
  missing_text <- "missing"
  while (missing_text %in% text) missing_text <- paste0(missing_text, "-")

  graph <- igraph::graph_from_data_frame(
    .graphml_columns(edges, missing_text),
    vertices = .graphml_columns(vertices, missing_text)
  )
  draft <- tempfile(fileext = ".graphml")
  on.exit(unlink(draft))
  igraph::write_graph(graph, draft, format = "graphml")
  lines <- readLines(draft, encoding = "UTF-8")
  is_missing <- endsWith(lines, paste0(">", missing_text, "</data>"))
  .cli_write(lines[!is_missing], file)
  file
}


#' Columns as igraph can write them with their missing values
#'
#' igraph leaves out a missing number only when it is a double.
#' @noRd
.graphml_columns <- function(df, missing_text) {
  df[] <- lapply(df, function(x) {
    if (is.character(x)) {
      x[is.na(x)] <- missing_text
      x
    } else if (is.numeric(x) || anyNA(x)) {
      as.double(x)
    } else {
      x
    }
  })
  df
}


#' Write DOT, the format of Graphviz
#' @noRd
.write_dot <- function(edges, vertices, file) {
  score <- vertices$pagerank
  max_pr <- max(0, score, na.rm = TRUE)
  if (max_pr == 0) max_pr <- 1
  shown <- list(
    label = paste0(
      vertices$name,
      ifelse(is.na(score), "", paste0("\nPR: ", .export_text(round(score, 6))))
    ),
    # The width grows with the score: 0.5 to 2.0
    width = round(0.5 + 1.5 * (pmax(score, 0) / max_pr), 2)
  )
  asked <- vertices[-1L]
  shown <- c(shown[setdiff(names(shown), names(asked))], asked)

  .cli_write(c(
    "digraph pagerank {",
    "  rankdir=LR;",
    "  node [shape=ellipse];",
    "",
    paste0(
      "  ", .dot_quote(vertices$name), .dot_attrs(shown), ";",
      recycle0 = TRUE
    ),
    "",
    paste0(
      "  ", .dot_quote(edges$from), " -> ", .dot_quote(edges$to),
      .dot_attrs(edges[-(1:2)]), ";",
      recycle0 = TRUE
    ),
    "}"
  ), file)
  file
}


#' The attribute lists of DOT statements, without the missing values
#' @param columns A list with one vector per attribute.
#' @return One text per row, `""` for a row without attributes. A single `""`
#'   when there are no columns.
#' @noRd
.dot_attrs <- function(columns) {
  cells <- Map(function(name, x) {
    x <- .export_text(x)
    ifelse(
      is.na(x), "", paste0(" ", .dot_name(name), "=", .dot_quote(x))
    )
  }, names(columns), columns)
  pairs <- do.call(paste0, c(list(""), unname(cells)))
  ifelse(nzchar(pairs), paste0(" [", substring(pairs, 2L), "]"), "")
}


#' Quote text for DOT
#'
#' Graphviz takes `\"` for a quote inside the text, so a backslash before the
#' closing quote needs one of its own.
#' @noRd
.dot_quote <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  paste0("\"", x, "\"", recycle0 = TRUE)
}


#' An attribute's name in DOT, quoted unless it is a plain word
#' @noRd
.dot_name <- function(x) {
  keywords <- c("node", "edge", "graph", "digraph", "subgraph", "strict")
  plain <- grepl("^[A-Za-z_][A-Za-z0-9_]*$", x, perl = TRUE) &&
    !.pr_ascii_lower(x) %in% keywords
  if (plain) x else .dot_quote(x)
}


#' Values as text for DOT and Pajek; `NA` stays missing
#' @noRd
.export_text <- function(x) {
  if (is.logical(x)) {
    ifelse(x, "true", "false")
  } else if (is.numeric(x)) {
    .cli_format_num(as.double(x))
  } else {
    x
  }
}


#' Write the links and the pages as two CSV files
#' @noRd
.write_edgelist_csv <- function(edges, vertices, file) {
  base <- tools::file_path_sans_ext(file)
  ext <- tools::file_ext(file)
  if (ext == "") ext <- "csv"
  files <- c(
    edges = paste0(base, "_edges.", ext), nodes = paste0(base, "_nodes.", ext)
  )

  .write_csv_utf8(edges, files[["edges"]])
  .write_csv_utf8(vertices, files[["nodes"]])

  message("Wrote: ", files[["edges"]], "\nWrote: ", files[["nodes"]])
  files
}


#' Write a CSV file in UTF-8, whatever the locale
#'
#' `write.csv()` translates text to the locale, and a C locale has no accents.
#' Without its mark, text passes for the locale's own and is written as it is.
#' @noRd
.write_csv_utf8 <- function(df, file) {
  as_bytes <- function(x) `Encoding<-`(.export_utf8(x), "unknown")
  df[] <- lapply(df, function(x) if (is.character(x)) as_bytes(x) else x)
  names(df) <- as_bytes(names(df))
  utils::write.csv(df, file, row.names = FALSE)
}


#' Write a Pajek network: page names, links and their weights
#'
#' Not with igraph, which writes a missing weight as `NaN` and then can't read
#' the file. Here such a link has no number.
#' @noRd
.write_pajek <- function(edges, vertices, file) {
  weight <- edges[["weight"]]
  has_weight <- is.numeric(weight)
  left_out <- c(
    names(vertices)[-(1:2)],
    setdiff(names(edges)[-(1:2)], if (has_weight) "weight")
  )
  if (length(left_out) > 0L) {
    warning(
      "Pajek files hold page names, links and a numeric `weight` for each ",
      "link, so these columns are left out: ",
      toString(paste0("`", left_out, "`")), ".",
      call. = FALSE
    )
  }

  weight <- if (has_weight) .export_text(weight) else NA
  # Pajek has a code for a quote and one for a new line, and none for a
  # backslash.
  label <- gsub("\"", "&#34;", vertices$name, fixed = TRUE)
  label <- gsub("\n", "\\n", label, fixed = TRUE)
  # Pajek takes a file for UTF-8 only when it starts with a byte-order mark.
  bom <- if (any(Encoding(vertices$name) == "UTF-8")) "\ufeff" else ""
  .cli_write(c(
    paste0(bom, "*Vertices ", nrow(vertices)),
    paste0(seq_along(label), " \"", label, "\"", recycle0 = TRUE),
    "*Arcs",
    paste0(
      match(edges$from, vertices$name), " ", match(edges$to, vertices$name),
      ifelse(is.na(weight), "", paste0(" ", weight)),
      recycle0 = TRUE
    )
  ), file)
  file
}
