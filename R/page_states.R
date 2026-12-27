#' Identify response-dead URLs (HTTP 4xx/5xx) present in the graph.
#'
#' Parses the status codes to integer and returns the pages whose code
#' is in `400:599` (see `.worst_row_per_page()` for a page with several rows)
#' AND that appear as a vertex in `vertex_universe`. Restricting to actual
#' vertices keeps phantom rows (URLs listed in the status export but never
#' linked in the graph) out of the count and out of any downstream flow
#' treatment. 4xx and 5xx are one class (no split); 3xx and codes below 400 are
#' not dead. A code that cannot be parsed as an integer says nothing, so its
#' row is skipped, and a page with no other row is live.
#' @keywords internal
#' @noRd
.classify_status_dead <- function(
  status_df,
  vertex_universe,
  naming
) {
  if (is.null(status_df) || nrow(status_df) == 0) {
    return(character(0))
  }
  codes <- as.character(status_df[["status_code"]])
  codes <- suppressWarnings(as.integer(codes))
  known <- !is.na(codes)
  dead <- .worst_row_per_page(
    urls = status_df[["url"]][known],
    severity = as.integer(codes >= 400L & codes <= 599L)[known],
    naming = naming
  )
  intersect(dead$page, vertex_universe)
}

#' What a table of URL states says about each page.
#'
#' Rows are matched to pages by cleaned URL. The page's own row decides (see
#' `.is_own_row()`). Other spellings count only for a page without a row of its
#' own, since cleaning drops tracking parameters and a noindex on
#' `/x?utm_source=a` must not hide `/x`. Among the rows that count, the highest
#' `severity` applies. Without cleaning, every row is the own row of the page
#' it names.
#'
#' @param urls URLs as given in the table.
#' @param severity Integer per row, `0` for a page in good order.
#' @param naming From `.page_naming()`.
#' @return A list with the `page` names above severity 0, in the order the
#'   table first mentions them, and the `severity` of each.
#' @keywords internal
#' @noRd
.worst_row_per_page <- function(urls, severity, naming) {
  urls <- .comparable_urls(urls)
  flagged <- severity > 0L
  # Only a flagged page needs its other rows, and its exact row settles it, so
  # most of a large table is not cleaned as long as that row is there. Without
  # it any row may turn out to be the page's own, so all are cleaned.
  flagged_pages <- unique(.name_pages(urls[flagged], naming)$page)
  flagged_pages <- flagged_pages[!is.na(flagged_pages)]
  rows <- which(flagged | urls %in% flagged_pages)
  page <- .name_pages(urls[rows], naming)$page
  if (!all(flagged_pages %in% page[which(page == urls[rows])])) {
    page <- .name_pages(urls, naming)$page
    rows <- which(page %in% flagged_pages)
    page <- page[rows]
  }
  if (anyNA(page)) {
    named <- !is.na(page)
    rows <- rows[named]
    page <- page[named]
  }
  urls <- urls[rows]
  severity <- severity[rows]
  own <- .is_own_row(urls, page, naming)
  counts <- own | !(page %in% page[own])
  worst <- integer(length(flagged_pages))
  for (level in sort(unique(severity[counts]))) {
    at <- match(page[counts & severity == level], flagged_pages)
    worst[at[!is.na(at)]] <- level
  }
  list(page = flagged_pages[worst > 0L], severity = worst[worst > 0L])
}

#' URLs that can be compared with page names.
#'
#' R stops when one of the two is marked as bytes.
#' @noRd
.comparable_urls <- function(urls) {
  urls <- as.character(urls)
  marked <- Encoding(urls) == "bytes"
  Encoding(urls[marked]) <- "unknown"
  urls
}

#' The address each URL stands for, however it is written.
#'
#' The default profile undoes an uppercase host, a space at the end, a missing
#' scheme and the like, and with the query kept whole it drops no parameter.
#' What `rurl_params` merges beyond that, such as `/x/` with `/x`, stays two
#' addresses. A URL with a fragment stays as it is.
#' @param urls URLs as given.
#' @noRd
.address_of <- function(urls) {
  fragment <- grepl("#", urls, fixed = TRUE, useBytes = TRUE)
  whole <- .page_naming(TRUE, list(
    query_handling = "keep", empty_param_handling = "keep"
  ))
  address <- .name_pages(urls, whole)$page
  as_given <- fragment | is.na(address)
  address[as_given] <- urls[as_given]
  address
}

#' Which redirects and canonicals don't count for the page they name?
#'
#' Cleaning drops tracking parameters, so a redirect recorded for
#' `/x?utm_source=a` names the page `/x`. It counts only when nothing shows how
#' `/x` itself answers. A row for the same address counts, however it is
#' written. These rows show it, if they are the page's own (see
#' `.is_own_row()`, over all tables together):
#'
#' * a redirect or canonical, even one from the page to itself or without a
#'   target;
#' * a link from the page;
#' * a status code outside 300 to 399. A redirect without its target says too
#'   little, and `0` stands for no answer;
#' * an indexability status that is blank, noindex or canonicalized.
#'
#' @param rules The sources of the redirects and of the canonicals, a list of
#'   two vectors of URLs as given.
#' @param linking The URLs that links come from, as given.
#' @param status_df,indexability_df As in [pagerank()].
#' @param naming From `.page_naming()`.
#' @return A list of two logical vectors, `TRUE` for each rule to leave out.
#' @keywords internal
#' @noRd
.other_spelling_rules <- function(rules, linking, status_df = NULL,
                                  indexability_df = NULL, naming) {
  size <- lengths(rules)
  urls <- .comparable_urls(unlist(lapply(rules, as.character)))
  page <- .name_pages(urls, naming)$page
  rewritten <- which(urls != page)
  urls[rewritten] <- .address_of(urls[rewritten])
  drop <- logical(length(urls))
  other <- which(urls != page)
  if (length(other) > 0L) {
    answers <- unique(c(
      urls, .comparable_urls(linking),
      .comparable_urls(.answering_urls(status_df, indexability_df))
    ))
    # Most pages have a row with their exact name, which settles them without
    # naming every page of the crawl.
    # A name without a scheme stands for the address with either scheme.
    drop[other] <- page[other] %in% answers &
      sub("^https?://", "", urls[other], useBytes = TRUE) != page[other]
    open <- !is.na(page) & !(page %in% answers)
    open[open] <- page[open] %in%
      page[open][!.is_own_row(urls[open], page[open], naming)]
    if (any(open)) {
      answer_page <- .name_pages(answers, naming)$page
      at <- which(answer_page %in% page[open])
      own <- at[.is_own_row(answers[at], answer_page[at], naming)]
      drop[open] <- page[open] %in% answer_page[own] &
        !(urls[open] %in% c(answers[own], .address_of(answers[own])))
    }
  }
  split(drop, rep(factor(seq_along(size)), size))
}

#' The URLs that a crawl found to answer with a page, or with an error.
#' @inheritParams .other_spelling_rules
#' @noRd
.answering_urls <- function(status_df, indexability_df) {
  codes <- suppressWarnings(
    as.integer(as.character(status_df[["status_code"]]))
  )
  answers <- which(codes >= 100L & !(codes %in% 300:399))
  state <- .blank_as_na(indexability_df[["indexability_status"]])
  is_page <- is.na(state) | grepl("noindex|canonicali", .pr_ascii_lower(state))
  c(
    as.character(status_df[["url"]])[answers],
    as.character(indexability_df[["url"]])[is_page]
  )
}

#' Which rows of a crawl table are the pages' own?
#'
#' The row spelled exactly like the page name. Cleaning rewrites some normal
#' addresses, though: it encodes an international host, and `rurl_params` can
#' drop `www.` or a trailing slash. No row can then have the exact name. So for
#' a page without an exact row, a row is its own when cleaning dropped none of
#' its parameters and the address is spelled the usual way.
#'
#' Whether a parameter was dropped shows in the key made with the query kept
#' whole. Every other option acts on both keys alike, whatever it rewrites. An
#' empty part, as in `a=1&&b=2`, is no parameter.
#' @param urls URLs as crawled.
#' @param page The page each one names.
#' @param naming From `.page_naming()`, as it named them.
#' @keywords internal
#' @noRd
.is_own_row <- function(urls, page, naming) {
  own <- !is.na(urls) & urls == page
  rest <- which(!is.na(page) & !(page %in% page[own]))
  if (length(rest) == 0L) {
    return(own)
  }
  naming$profile$query_handling <- "keep"
  naming$profile$empty_param_handling <- "keep"
  whole <- .name_pages(urls[rest], naming)$page
  own[rest] <- (whole == page[rest] |
                  .drop_empty_parts(whole) == page[rest]) &
    .is_usual_spelling(urls[rest], page[rest])
  own
}

#' Leave out the empty parts of a query, as in `a=1&&b=2`
#'
#' rurl 3.1.0 does so with every `query_handling`, later versions not with
#' `"keep"`.
#' @noRd
.drop_empty_parts <- function(urls) {
  at <- grep("[?](.*&)?(&|$)", urls, useBytes = TRUE)
  query <- sub("^[^?]*[?]", "", urls[at], useBytes = TRUE)
  query <- gsub("&+", "&", query, useBytes = TRUE)
  query <- gsub("^&|&$", "", query, useBytes = TRUE)
  urls[at] <- paste0(
    sub("[?].*", "", urls[at], useBytes = TRUE),
    ifelse(nzchar(query), "?", ""), query, recycle0 = TRUE
  )
  urls
}

#' Is each address spelled the way a crawler would report it?
#'
#' `FALSE` for a fragment, an uppercase host, an explicit default port,
#' userinfo, stray whitespace, a home page without its slash and the like: a
#' second way to write an address that has a usual one. Works on bytes, because
#' a crawl can hold URLs in a broken encoding.
#' @noRd
.is_usual_spelling <- function(urls, page) {
  stray <- grepl("#|[\\x01-\\x1F]|^ | $", urls, perl = TRUE, useBytes = TRUE)
  # The default profile undoes the other spellings, so it must leave the part
  # before the query alone. It would also encode an international host and
  # escape a space, which are usual spellings, so letters stand in for those.
  # A `?` with nothing after it stays, for the profile to remove.
  plain <- gsub("[^!-~]+", "x", urls, perl = TRUE, useBytes = TRUE)
  plain <- sub("[?].+", "", plain)
  # A crawl may leave out the scheme, which the page name always has.
  plain <- sub("^//", "", plain)
  bare <- !grepl("^[A-Za-z][A-Za-z0-9+.-]*:/", plain)
  plain[bare] <- paste0("http://", plain[bare], recycle0 = TRUE)
  !stray & .name_pages(plain, .page_naming(TRUE))$page == plain &
    .count_idle_escapes(urls) <= .count_idle_escapes(page)
}

#' Count the escapes of characters that never need one, as `%61` for `a`
#'
#' A page name has fewer of them than the row if cleaning resolved some.
#' @noRd
.count_idle_escapes <- function(urls) {
  idle <- "%(?:2[DE]|3[0-9]|[46][1-9A-F]|[57][0-9A]|5F|7E)"
  rest <- gsub(idle, "", urls, perl = TRUE, useBytes = TRUE, ignore.case = TRUE)
  (nchar(urls, "bytes") - nchar(rest, "bytes")) / 3L
}

#' Classify indexability directives into noindex / robots-blocked URL sets.
#'
#' Detection only: parses `indexability_df` statuses and returns the pages
#' declared noindex or robots.txt-blocked, with robots.txt taking priority (a
#' page that is both is treated as robots-blocked, never noindex). Rows are
#' matched to pages by `.worst_row_per_page()`. Flow treatment — routing the
#' whole "collects PR but cannot pass it" class through the waste sink — happens
#' uniformly in `.route_waste_class`, so this no longer mutates edges or the
#' nofollow column.
#'
#' @return A list with `noindex_urls` and `robots_blocked_urls` character
#'   vectors (both empty when no `indexability_df` was supplied).
#' @keywords internal
#' @noRd
.classify_indexability <- function(
  indexability_df,
  naming
) {
  if (is.null(indexability_df) || nrow(indexability_df) == 0) {
    return(list(
      noindex_urls = character(0),
      robots_blocked_urls = character(0)
    ))
  }
  statuses <- as.character(indexability_df[["indexability_status"]])
  # robots.txt takes priority over noindex.
  severity <- ifelse(
    grepl("Blocked by robots.txt", statuses, fixed = TRUE), 2L,
    as.integer(grepl("noindex", .pr_ascii_lower(statuses), fixed = TRUE))
  )
  state <- .worst_row_per_page(
    urls = indexability_df[["url"]],
    severity = severity,
    naming = naming
  )
  list(
    noindex_urls = state$page[state$severity == 1L],
    robots_blocked_urls = state$page[state$severity == 2L]
  )
}

#' Tag each reported page with its page_state and wasted_mass (per-URL waste
#' attribution).
#'
#' Appends two columns to the visible results, present only when
#' `indexability_df` or `status_df` was supplied (mirroring how `prior_weight`
#' appears only with `prior_df`):
#'
#' * `page_state` ∈ {`live`, `noindex`, `robots_blocked`, `response_dead`} —
#'   the page's health/indexability state. Precedence, highest first:
#'   robots_blocked > response_dead > noindex > live.
#' * `wasted_mass` — the share of the shared waste sink's stationary mass this
#'   page is responsible for: the authority it collected and black-holed. A
#'   waste-class member routes its entire throughput through one edge to the
#'   absorbing sink, so at convergence the mass it evaporates is
#'   `damping / (1 - damping)` times its own reported score — larger than, and
#'   distinct from, that score. Summed over the class this equals the evaporated
#'   mass in the transition audit (`mass$sink`). A live page routes nothing to
#'   the sink, so its `wasted_mass` is `0`.
#'
#' Called after the internal / vanished nodes are stripped, so the sink and any
#' vanished robots pages are never tagged.
#' @keywords internal
#' @noRd
.attach_page_state <- function(
  pagerank_results,
  indexability_df,
  status_df,
  noindex_urls,
  robots_blocked_urls,
  status_dead_urls,
  damping
) {
  has_idx <- !is.null(indexability_df) && nrow(indexability_df) > 0
  has_status <- !is.null(status_df) && nrow(status_df) > 0
  if ((!has_idx && !has_status) || nrow(pagerank_results) == 0) {
    return(pagerank_results)
  }
  nodes <- pagerank_results[[1]]
  score <- pagerank_results[[2]]
  state <- rep("live", length(nodes))
  # Lowest precedence first so higher-precedence assignments win.
  state[nodes %in% noindex_urls] <- "noindex"
  state[nodes %in% status_dead_urls] <- "response_dead"
  state[nodes %in% robots_blocked_urls] <- "robots_blocked"
  pagerank_results[["page_state"]] <- state

  # Per-URL wasted mass. `damping == 1` is degenerate (no teleport); the
  # attribution factor is undefined there, so the class is reported as NA.
  waste_factor <- if (damping < 1) damping / (1 - damping) else NA_real_
  is_waste <- state %in% c("noindex", "robots_blocked", "response_dead")
  wasted <- rep(0, length(nodes))
  wasted[is_waste] <- waste_factor * score[is_waste]
  pagerank_results[["wasted_mass"]] <- wasted

  pagerank_results
}
