#' @title Find pages that no link in the page content reaches
#' @description Lists the pages that other pages link to only from the menu, the
#'   header, the footer or a sidebar, or not at all. [pagerank()] can still give
#'   such a page a high score, because a menu links to it from everywhere.
#'
#' @details
#' URLs are cleaned and redirects and canonicals are followed before links are
#' counted, as in [pagerank()], so `/a` and `/a?utm_source=x` are one page. A
#' link from a page to itself does not count, a nofollow link does.
#'
#' The report covers the pages that appear in the links, as a source or as a
#' target. To include a page that no link mentions, such as one from a sitemap,
#' add a row with its URL in `from` and `NA` in `to`. Pages of other sites are
#' covered too when the links lead there; `keep_domains` leaves them out. A page
#' whose redirect or canonical leads to another site goes by that URL, so
#' `keep_domains` leaves it out as well.
#'
#' With a [screaming_frog_bundle()], pass its tables and your domain:
#' `audit_content_links(bundle$edges, bundle$redirects, bundle$canonicals,
#' keep_domains = "example.com")`.
#'
#' @inheritParams hits
#' @param edge_list_df A data frame with a row for each link: its source in
#'   `from`, its target in `to`, and its region in the column that
#'   `placement_col` names.
#' @param placement_col Column with the region of each link: `"content"`,
#'   `"nav"`, `"header"`, `"footer"` or `"aside"`, in any case. For Screaming
#'   Frog's labels see [sf_normalize_position()]; a bundle has the column
#'   already. Without the default column `"placement"` the report says that it
#'   can't tell. Any other name has to exist.
#' @param accepted_placements The regions that count as page content. Default
#'   `"content"`. `c("content", "aside")` adds sidebars. Only the five names
#'   above work, here and in the column. Rename your own labels first, as in
#'   `links$placement[links$placement == "main"] <- "content"`.
#' @param start Where visits begin, such as the URL of the home page. With
#'   `NULL` (default), one content link from any other page is enough to reach
#'   a page. With one or more URLs, a page is reached only when a chain of
#'   content links leads to it from one of them. That also finds groups of pages
#'   that link to each other and that nothing else links to. The start pages
#'   themselves count as reached, which a home page often does not without this.
#'
#' @return A list of class `"content_link_audit"`:
#'   \describe{
#'     \item{n_pages}{Number of pages in the links that the filters keep.}
#'     \item{n_unreached}{Number of pages that no content link reaches. `NA`
#'       when no link has a known region.}
#'     \item{unreached}{Data frame with these pages, the most linked ones first:
#'       `node_name`, `n_linking` (how many other pages link there from
#'       any region) and `n_linking_content` (how many of them do so from
#'       the content; always 0 without `start`). `NULL` when no
#'       link has a known region.}
#'     \item{accepted_placements, start}{What was asked, with the pages of
#'       `start` as named in the report.}
#'     \item{note}{What limits the report, such as links without a region.
#'       Empty when nothing does.}
#'   }
#'
#' @seealso [link_weights()] to let links outside the content count less in
#'   [pagerank()]; [audit_redirects()], [audit_canonicals()] and [audit_fold()]
#'   for the other tables of a crawl.
#' @export
#' @examples
#' links <- data.frame(
#'   from = c("/", "/", "/", "/blog", "/blog", "/terms"),
#'   to = c("/blog", "/terms", "/login", "/", "/terms", "/"),
#'   placement = c("content", "footer", "nav", "nav", "footer", "content")
#' )
#' audit <- audit_content_links(links, clean_urls = FALSE)
#' audit
#' audit$unreached
#'
#' # A crawl without regions can't tell
#' audit_content_links(links[c("from", "to")], clean_urls = FALSE)$note
audit_content_links <- function(edge_list_df,
                                redirects_df = NULL,
                                canonicals_df = NULL,
                                placement_col = "placement",
                                accepted_placements = "content",
                                start = NULL,
                                clean_urls = TRUE,
                                rurl_params = list(),
                                fold_rules = "strict",
                                keep_domains = NULL,
                                exclude_domains = NULL,
                                keep_hosts = NULL,
                                exclude_hosts = NULL) {
  .validate_graph_inputs(
    edge_list_df, redirects_df, canonicals_df, clean_urls, rurl_params,
    drop_isolates_flag = FALSE
  )
  fold_rules <- .resolve_fold_rules(
    fold_rules, "audit_content_links", redirects_df, canonicals_df,
    unused = "out_of_scope"
  )
  .check_content_start(start)
  accepted <- .pr_validate_accepted_placements(accepted_placements)
  if (length(accepted) == 0L) {
    stop("`accepted_placements` must name at least one region.", call. = FALSE)
  }

  prep <- .prepare_link_graph(
    edge_list_df = .content_link_rows(edge_list_df, placement_col, accepted),
    redirects_df = redirects_df,
    canonicals_df = canonicals_df,
    rurl_params = rurl_params,
    clean_urls = clean_urls,
    fold_rules = fold_rules,
    keep_domains = keep_domains,
    exclude_domains = exclude_domains,
    keep_hosts = keep_hosts,
    exclude_hosts = exclude_hosts,
    # One link for each pair of pages, one in the content if there is any.
    duplicate_edge_policy = "collapse",
    weight_col = "in_content",
    self_loops = "drop",
    drop_isolates_flag = FALSE
  )
  pages <- as.character(prep$vertices_df[[prep$node_col]])
  start <- .find_content_start(start, prep$page_of, pages)
  # A link of a page to itself, also through a redirect, says nothing here.
  region <- prep$links$region[which(prep$links$from != prep$links$to)]
  known <- length(region) == 0L || !all(is.na(region))
  unreached <- if (known) .unreached_pages(pages, prep$edge_list, start)

  structure(
    list(
      n_pages = length(pages),
      n_unreached = if (known) nrow(unreached) else NA_integer_,
      unreached = unreached,
      accepted_placements = accepted,
      start = start,
      note = .content_link_note(
        region, accepted, placement_col,
        no_column = .lacks_placement(edge_list_df, placement_col)
      )
    ),
    class = "content_link_audit"
  )
}


#' The links with what the report needs to know about each
#'
#' A row without a source or a target names a page and is no link. It becomes a
#' link of the page to itself, which the filters treat as they treat the page
#' and which counts for nothing.
#' @return A data frame: `from`, `to`; `region`, `NA` for a link without a known
#'   one; and `in_content`, 1 or 0.
#' @noRd
.content_link_rows <- function(edge_list_df, placement_col, accepted) {
  labels <- if (.lacks_placement(edge_list_df, placement_col)) {
    rep(NA, nrow(edge_list_df))
  } else {
    .assert_nonempty_string(placement_col, "placement_col")
    .assert_col_or_null(placement_col, "placement_col", edge_list_df)
    edge_list_df[[placement_col]]
  }
  region <- .pr_ascii_lower(trimws(as.character(labels)))
  .pr_warn_unknown_placements(
    labels, region, placement_col, "These links don't count as content."
  )
  region[!(region %in% .pr_placement_vocabulary())] <- NA

  # A file read as CSV has an empty text where there is no URL.
  from <- as.character(edge_list_df[["from"]])
  from[!nzchar(trimws(from))] <- NA
  to <- as.character(edge_list_df[["to"]])
  to[!nzchar(trimws(to))] <- NA
  data.frame(
    from = ifelse(is.na(from), to, from),
    to = ifelse(is.na(to), from, to),
    region = region,
    in_content = as.numeric(region %in% accepted)
  )
}


#' Do the links lack the column that `placement_col` names by default?
#' @noRd
.lacks_placement <- function(edge_list_df, placement_col) {
  identical(placement_col, "placement") &&
    !("placement" %in% names(edge_list_df))
}


#' Say what limits the report, if anything
#' @param region The region of every link between two pages of the report, `NA`
#'   for a link without a known one.
#' @param no_column Do the links lack the column with the regions?
#' @return Sentences, `NULL` when there is nothing to say.
#' @noRd
.content_link_note <- function(region, accepted, placement_col, no_column) {
  n <- length(region)
  missing <- sum(is.na(region))
  if (n == 0L) {
    return("There are no links between the pages in the report.")
  }
  if (missing == n) {
    return(paste0(
      if (no_column) {
        "The links have no column `placement`"
      } else {
        paste0("No link has a known region in the column `", placement_col, "`")
      },
      ", so the report can't tell which links are in the content. Crawl with ",
      "link positions, or name the column with the regions in `placement_col`."
    ))
  }
  c(
    if (!any(region %in% accepted)) {
      paste0("No link is in the accepted regions: ", toString(accepted), ".")
    },
    if (missing > 0L) {
      paste0(
        missing, " of ", n, " links have no known region and don't count as ",
        "content, so some pages may be listed by mistake."
      )
    }
  )
}


#' @noRd
.check_content_start <- function(start) {
  if (is.null(start)) {
    return(invisible(NULL))
  }
  if (!is.character(start) || length(start) == 0L || anyNA(start)) {
    stop("`start` must be one or more URLs, or NULL.", call. = FALSE)
  }
  invisible(NULL)
}


#' The pages of `start`, all of which have to be in the links
#' @param page_of From `.prepare_link_graph()`.
#' @noRd
.find_content_start <- function(start, page_of, pages) {
  if (is.null(start)) {
    return(NULL)
  }
  found <- page_of(start)
  lost <- !(found %in% pages)
  if (any(lost)) {
    stop(
      "`start` has pages that are not in the links or that a filter leaves ",
      "out: ", toString(start[lost]), ".",
      call. = FALSE
    )
  }
  unique(found)
}


#' Look for the pages that no content link reaches
#'
#' @param links One row for each pair of pages, without links of a page to
#'   itself: `from`, `to`, and `in_content`, 1 when one of them is there.
#' @return The `unreached` of [audit_content_links()].
#' @noRd
.unreached_pages <- function(pages, links, start) {
  to <- match(links$to, pages)
  content <- links$in_content == 1
  n_linking <- tabulate(to, length(pages))
  n_content <- tabulate(to[content], length(pages))
  reached <- if (is.null(start)) {
    n_content > 0L
  } else {
    pages %in% .follow_links(links[content, , drop = FALSE], pages, start)
  }
  out <- data.frame(
    node_name = pages,
    n_linking = n_linking,
    n_linking_content = n_content
  )[!reached, , drop = FALSE]
  out <- out[.name_order(-out$n_linking, out$node_name), , drop = FALSE]
  row.names(out) <- NULL
  out
}


#' All pages that links lead to from some pages, those included
#' @noRd
.follow_links <- function(links, pages, start) {
  g <- igraph::graph_from_data_frame(
    links[c("from", "to")],
    directed = TRUE, vertices = data.frame(name = pages)
  )
  # One extra page that links to every start makes this a single search.
  hub <- igraph::vcount(g) + 1L
  g <- igraph::add_vertices(g, 1L)
  g <- igraph::add_edges(g, rbind(hub, match(start, pages)))
  found <- as.integer(igraph::subcomponent(g, hub, mode = "out"))
  pages[setdiff(found, hub)]
}


#' @export
print.content_link_audit <- function(x, ...) {
  cat("=== Content Link Audit ===\n\n")
  line <- function(label, value) cat(formatC(label, width = -32L), value, "\n")
  line("Pages in the links:", x$n_pages)
  line("Not reached by a content link:", x$n_unreached)
  line("Regions that count as content:", toString(x$accepted_placements))
  if (length(x$start)) line("Followed from:", toString(x$start))
  if (length(x$note)) {
    cat("\n")
    writeLines(strwrap(paste("Note:", x$note)))
  }
  if (.df_has_rows(x$unreached)) {
    cat("\n--- Pages not reached, most linked first ---\n")
    shown <- utils::head(x$unreached, 20L)
    print(shown, row.names = FALSE)
    more <- nrow(x$unreached) - nrow(shown)
    if (more > 0L) cat("... and", more, "more in `$unreached`\n")
  }
  invisible(x)
}
