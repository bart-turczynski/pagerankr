#' @title Filter Edge List by Domain or Host
#' @description
#' Filters an edge list by registrable domain and/or host rules. Rows are kept
#' only when both endpoints pass. Excluded values always win over kept ones.
#' When keep rules are provided, `drop_third_party = TRUE` removes URLs outside
#' the keep lists.
#'
#' This function is intended as a **pre-processing step** before calling
#' [pagerank()]. For example, to scope a PageRank analysis to a single site
#' or exclude CDN / tracking domains.
#'
#' **Ordering relative to folding:** when `pagerank()` calls this filter
#' internally (via its `keep_domains` / `exclude_domains` / `keep_hosts` /
#' `exclude_hosts` arguments), the filter runs *after* redirect and canonical
#' folding, so it scopes the post-fold (canonical) namespace. If an out-of-scope
#' canonical/redirect rewrites the crawled domain/host onto a different one,
#' filtering on the crawled value inside `pagerank()` matches nothing. To
#' domain-scope the **crawled input** instead, call `filter_links_by_domain()`
#' on the edge list yourself *before* folding (i.e. before passing it to
#' `pagerank()`).
#'
#' @param edge_list_df A data frame representing the edge list, with at least
#'   two URL columns.
#' @param from_col Name of the source URL column. Default `"from"`.
#' @param to_col Name of the target URL column. Default `"to"`.
#' @param keep_domains,exclude_domains Character vectors of registrable domains
#'   to keep or drop, such as `"example.com"`. A domain covers itself and every
#'   subdomain. `NULL` or an empty vector means no filter. See "Domains and
#'   hosts".
#' @param keep_hosts,exclude_hosts Character vectors of hosts to keep or drop,
#'   such as `"www.example.com"`. A host is exactly that one host. `NULL` or an
#'   empty vector means no filter.
#' @param drop_third_party Logical. When keep lists are provided and this is
#'   `TRUE` (default), URLs outside the keep lists are dropped. When `FALSE`,
#'   only explicitly excluded URLs are dropped.
#' @param return_report Logical. If `TRUE`, returns a list with the filtered
#'   data frame and a filter report. Default `FALSE`.
#' @param psl_section Public Suffix List section used to derive registrable
#'   domains, passed to `rurl::get_domain()` / `rurl::safe_parse_urls()`. One of
#'   `"all"` (default, ICANN + private suffixes), `"icann"`, or `"private"`.
#'   Affects domain-based (not host-based) matching; e.g. under
#'   `"icann"`, `user.github.io` has registrable domain `github.io`, while under
#'   `"all"` it is `user.github.io`.
#' @param rurl_params A list of `rurl` canonicalization arguments overriding
#'   pagerankr's profile per key, used when extracting hosts/domains from both
#'   the edge URLs and the filter values. For raw inputs, pass the same
#'   profile used to clean the graph. For already cleaned URLs, supply
#'   selectors in their cleaned form and omit transformations that would
#'   change the host again. For example, after stripping `www.` from
#'   `www.www.example.com`, use `keep_hosts = "www.example.com"` with the
#'   default `www_handling = "none"`. Filter before stripping the scheme
#'   if the resulting strings cannot be parsed as URLs. The
#'   host-relevant knobs are `host_encoding` (`"idna"`, the profile's value, or
#'   `"unicode"` makes `münchen.de` and `xn--mnchen-3ya.de` match; for `"keep"`
#'   see [canonical_profile()]), `www_handling`, `subdomain_levels_to_keep`,
#'   `case_handling`, and `protocol_handling`. Registrable-domain matching is
#'   encoding-independent.
#'   When called from [pagerank()], this is forwarded automatically.
#'
#' @section Domains and hosts:
#' A domain covers the domain itself and every subdomain. A host is exactly one
#' host. Kept values add up: a URL passes when it is on any kept domain or
#' host. Excluded values always win.
#'
#' | Value | Option | Covers |
#' |---|---|---|
#' | `"example.com"` | domain | example.com and every subdomain |
#' | `"example.com"` | host | example.com only |
#' | `"blog.example.com"` | host | blog.example.com only |
#' | `"blog.example.com"` | domain | an error: use a host option |
#' | `"*.example.com"` | either | an error: use a domain option |
#'
#' A value that cannot be used is an error that lists every such value with a
#' fix: an empty or missing value, a wildcard, and in a domain option a single
#' host, a public suffix such as `"co.uk"`, an IP address or a name like
#' `"localhost"`. So is a kept value that does nothing: a domain or host that
#' is excluded as well, or a host whose domain is kept or excluded. A bare host
#' or domain works under every `scheme_policy`. A full URL stands for its host,
#' whatever its port and path. [pagerank()], [hits()] and [salsa()] follow the
#' same rules.
#'
#' @return If `return_report = FALSE` (default), the filtered data frame
#'   (preserving all columns). If `TRUE`, a list with elements
#'   `filtered_df` and `report`.
#' @export
#' @importFrom rurl get_host get_domain
#' @examples
#' links <- data.frame(
#'   from = c(
#'     "http://www.example.com/a", "http://example.com/b",
#'     "http://cdn.tracker.com/c"
#'   ),
#'   to = c(
#'     "http://example.com/b", "http://help.example.com/d",
#'     "http://www.example.com/a"
#'   )
#' )
#'
#' # Keep only example.com edges
#' filter_links_by_domain(links, keep_domains = "example.com")
#'
#' # Drop one host
#' filter_links_by_domain(links, exclude_hosts = "cdn.tracker.com")
#'
#' # A domain without one of its hosts, and a domain plus a host elsewhere
#' filter_links_by_domain(links,
#'   keep_domains = "example.com", exclude_hosts = "help.example.com"
#' )
#' filter_links_by_domain(links,
#'   keep_domains = "example.com", keep_hosts = "cdn.tracker.com"
#' )
#'
#' # Get a report of what was filtered
#' result <- filter_links_by_domain(links,
#'   keep_domains = "example.com",
#'   return_report = TRUE
#' )
#' result$report
filter_links_by_domain <- function(edge_list_df,
                                   from_col = "from",
                                   to_col = "to",
                                   keep_domains = NULL,
                                   keep_hosts = NULL,
                                   exclude_domains = NULL,
                                   exclude_hosts = NULL,
                                   drop_third_party = TRUE,
                                   return_report = FALSE,
                                   psl_section = c("all", "icann", "private"),
                                   rurl_params = list()) {
  psl_section <- match.arg(psl_section)
  # Resolve the canonicalization profile (user rurl_params override per key) so
  # host/domain extraction here matches how node URLs were (or will be) cleaned.
  rurl_profile <- .resolve_rurl_params(rurl_params)
  attr(rurl_profile, "filter_inputs") <- attr(rurl_params, "filter_inputs")
  .validate_filter_edges(edge_list_df, from_col, to_col)
  filters <- .resolve_url_filters(
    keep_domains, exclude_domains, keep_hosts, exclude_hosts,
    psl_section, rurl_profile
  )

  if (nrow(edge_list_df) == 0 || !.has_url_filters(filters)) {
    return(.unfiltered_result(edge_list_df, return_report))
  }

  filtered_df <- .apply_url_filters(
    edge_list_df, from_col, to_col, filters,
    .build_url_maps(
      c(as.character(edge_list_df[[from_col]]),
        as.character(edge_list_df[[to_col]])),
      psl_section, rurl_profile
    ),
    drop_third_party
  )
  if (return_report) {
    return(.build_filter_report(edge_list_df, filtered_df, filters))
  }
  filtered_df
}


#' Drop the rows with an endpoint that the filters reject
#'
#' @param filters From `.resolve_url_filters()`.
#' @param url_maps From `.build_url_maps()`, covering both URL columns.
#' @keywords internal
#' @noRd
.apply_url_filters <- function(edge_list_df, from_col, to_col, filters,
                               url_maps, drop_third_party = TRUE) {
  passes <- function(col) {
    .classify_url_vector(
      as.character(edge_list_df[[col]]), url_maps, filters, drop_third_party
    )
  }
  # Both endpoints must pass
  filtered_df <- edge_list_df[passes(from_col) & passes(to_col), , drop = FALSE]
  row.names(filtered_df) <- NULL
  filtered_df
}


# --- Validation / result helpers ---

#' Error unless `x` is NULL or a character vector
#' @noRd
.check_char_or_null <- function(x, name) {
  if (is.null(x)) {
    return(invisible())
  }
  if (!is.character(x)) {
    stop("`", name, "` must be a character vector or NULL.", call. = FALSE)
  }
  invisible()
}

#' Validate the edge list given to [filter_links_by_domain()]
#' @noRd
.validate_filter_edges <- function(edge_list_df, from_col, to_col) {
  if (!is.data.frame(edge_list_df)) {
    stop("`edge_list_df` must be a data frame.", call. = FALSE)
  }
  if (nrow(edge_list_df) > 0 &&
        !all(c(from_col, to_col) %in% names(edge_list_df))) {
    stop(
      "`edge_list_df` must have '", from_col, "' and '", to_col, "' columns.",
      call. = FALSE
    )
  }
  invisible()
}

#' Build the pass-through result for empty / no-filter cases
#'
#' Returns `edge_list_df` unchanged, or (when `return_report`) a list carrying
#' the unfiltered frame plus a minimal row-count report.
#' @noRd
.unfiltered_result <- function(edge_list_df, return_report) {
  if (return_report) {
    n <- nrow(edge_list_df)
    return(list(
      filtered_df = edge_list_df,
      report = list(rows_before = n, rows_after = n, rows_dropped = 0L)
    ))
  }
  edge_list_df
}

#' Assemble the full filter report list
#' @noRd
.build_filter_report <- function(edge_list_df, filtered_df, filters) {
  list(
    filtered_df = filtered_df,
    report = c(
      list(
        rows_before = nrow(edge_list_df),
        rows_after = nrow(filtered_df),
        rows_dropped = nrow(edge_list_df) - nrow(filtered_df)
      ),
      filters[c(
        "keep_domains", "keep_hosts", "exclude_domains", "exclude_hosts"
      )]
    )
  )
}

# --- Internal helpers ---
#
# All extraction routes through `rurl::safe_parse_urls()` under the resolved
# canonicalization profile (`rurl_profile`), the SAME knobs that clean the node
# URLs, so filter keys and node keys are derived identically. `tld_source`
# (= `psl_section`) selects the PSL section for the registrable domain.

# Keep original authorities for edges and reachable fold targets only.
# An unrelated redirect can otherwise turn an opaque token into a host
# just because its target has the same spelling after scheme removal.
.filter_url_inputs <- function(params, map, signal, fold_rules) {
  candidates <- attr(params, "filter_candidates")
  if (is.null(candidates)) return(params)
  attr(params, "filter_candidates") <- NULL
  keys <- candidates$keys
  originals <- candidates$originals
  from <- candidates$from
  to <- candidates$to
  # Only follow the chosen signal to the terminal actually used by the
  # scorers. Discarded duplicates and conflicts cannot admit an endpoint.
  valid <- which(
    from != to & signal[from] == candidates$signal &
      map[from] == .apply_fold_map(to, map)
  )
  # Distinct first hops can converge on the same terminal. Use the same
  # duplicate policy as the fold builder before following such a chain.
  if (anyDuplicated(from[valid])) {
    selected <- function(kind, policy) {
      rows <- which(candidates$signal == kind & from != to)
      if (!length(rows)) return(integer())
      hops <- data.frame(from = from[rows], to = to[rows])
      chosen <- .preprocess_redirects(hops, "from", "to", policy)
      destination <- chosen$to[match(hops$from, chosen$from)]
      rows[which(hops$to == destination)]
    }
    valid <- intersect(valid, c(
      selected("redirect", fold_rules$duplicates),
      selected("canonical", fold_rules$canonical_duplicates)
    ))
  }
  if (length(valid)) {
    # Follow chains without rescanning the crawl or revisiting loops.
    sources <- unique(from[valid])
    by_source <- split(valid, match(from[valid], sources))
    next_source <- match(to, sources)
    seen <- sources %in% keys
    frontier <- which(seen)
    while (length(frontier)) {
      rows <- unlist(by_source[frontier], use.names = FALSE)
      next_ids <- unique(next_source[rows])
      frontier <- next_ids[which(!seen[next_ids])]
      seen[frontier] <- TRUE
    }
    rows <- unlist(by_source[seen], use.names = FALSE)
    keys <- c(keys, to[rows])
    originals <- c(originals, candidates$targets[rows])
  }
  changed <- which(keys != originals)
  changed <- changed[!duplicated(keys[changed])]
  attr(params, "filter_inputs") <- stats::setNames(
    originals[changed], keys[changed]
  )
  params
}

#' Parse a vector of strings for filtering under the canonicalization profile
#' @noRd
.parse_for_filter <- function(urls, psl_section, rurl_profile) {
  rurl_profile <- Filter(Negate(is.null), rurl_profile)
  project_host <- !identical(rurl_profile$www_handling, "none") ||
    !is.null(rurl_profile$subdomain_levels_to_keep)
  # Keep the scheme on the intermediate URL. A stripped single-label host
  # such as intranet cannot be parsed again as a bare URL.
  if (project_host && .drops_scheme(rurl_profile)) {
    rurl_profile$protocol_handling <- "keep"
  }
  parsed <- do.call(
    rurl::safe_parse_urls,
    c(list(urls), rurl_profile, list(tld_source = psl_section))
  )
  # Newer rurl applies www and subdomain policies to clean_url only.
  # Read that URL's authority without applying either transformation twice.
  # Keep the parsed fields when rurl supplies no cleaned URL.
  if (project_host) {
    use <- !is.na(parsed$clean_url)
    if (any(use)) {
      rurl_profile$www_handling <- "none"
      rurl_profile$subdomain_levels_to_keep <- NULL
      cleaned <- do.call(
        rurl::safe_parse_urls,
        c(list(parsed$clean_url[use]), rurl_profile,
          list(tld_source = psl_section))
      )
      parsed$host[use] <- cleaned$host
      parsed$domain_ascii[use] <- cleaned$domain_ascii
    }
  }
  .add_underscore_domains(parsed, psl_section)
}

#' Give the hosts with an underscore their registrable domain
#'
#' rurl gives none, as no hostname may hold an underscore, but browsers and
#' crawlers fetch such hosts. The domain is read from the same host with a
#' plain label in place of each one with an underscore.
#' @param parsed What `rurl::safe_parse_urls()` returned.
#' @return `parsed` with `domain_ascii` and `parse_status` of these hosts.
#' @noRd
.add_underscore_domains <- function(parsed, psl_section) {
  rows <- which(is.na(parsed$domain_ascii) &
                  grepl("_.*[.]|[.].*_", parsed$host))
  if (length(rows) == 0L) {
    return(parsed)
  }
  hosts <- unique(parsed$host[rows])
  at <- match(parsed$host[rows], hosts)
  # Short, so that no host outgrows the 253 characters rurl accepts, and a
  # label that no public suffix has.
  own <- .pr_ascii_lower(hosts)
  read <- rurl::safe_parse_urls(
    paste0("http://", gsub("[^.]*_[^.]*", "q0", own), "/"),
    tld_source = psl_section
  )
  parsed$domain_ascii[rows] <- .restore_underscores(read$domain_ascii, own)[at]
  parsed$parse_status[rows] <- read$parse_status[at]
  parsed
}

#' Put the labels with an underscore back into the domains read without them
#' @param domain The registrable domains, `NA` for a host without one.
#' @param host The host of each, in its own spelling.
#' @noRd
.restore_underscores <- function(domain, host) {
  found <- which(!is.na(domain))
  read <- strsplit(domain[found], ".", fixed = TRUE)
  own <- strsplit(sub("[.]$", "", host[found]), ".", fixed = TRUE)
  domain[found] <- vapply(seq_along(found), function(i) {
    labels <- utils::tail(own[[i]], length(read[[i]]))
    # The other labels stay as read, in ASCII.
    replaced <- grepl("_", labels, fixed = TRUE)
    paste(ifelse(replaced, labels, read[[i]]), collapse = ".")
  }, "")
  domain
}

#' Build named host/domain lookup maps for a vector of URLs
#'
#' Parses unique URLs via `rurl::safe_parse_urls()` and reads the
#' `host` and `domain_ascii` columns under the resolved canonicalization
#' profile. Host uses the profile's encoding; the registrable domain uses
#' `domain_ascii` (canonical Punycode, independent of the profile's
#' `host_encoding`, `rurl` >= 2.1.0) so its comparison key is
#' encoding-independent -- no second IDNA-forced parse needed.
#' @noRd
.build_url_maps <- function(urls, psl_section, rurl_profile) {
  urls <- as.character(urls)
  urls <- urls[!is.na(urls) & nzchar(urls)]
  unique_urls <- unique(urls)
  if (length(unique_urls) == 0) {
    return(list(host_map = character(0), domain_map = character(0)))
  }
  # A stripped graph key may no longer be admissible on its own. Use
  # the input that produced the key, including for post-fold targets.
  inputs <- unique_urls
  originals <- attr(rurl_profile, "filter_inputs")
  if (length(originals)) {
    at <- match(unique_urls, names(originals))
    found <- !is.na(at)
    inputs[found] <- originals[at[found]]
  }
  parsed <- .parse_for_filter(inputs, psl_section, rurl_profile)
  list(
    host_map = stats::setNames(parsed$host, unique_urls),
    domain_map = stats::setNames(parsed$domain_ascii, unique_urls)
  )
}

#' Classify a vector of URLs as keep (TRUE) or drop (FALSE)
#' @noRd
.classify_url_vector <- function(urls, url_maps, filters, drop_third_party) {
  host <- url_maps$host_map[urls]
  domain <- url_maps$domain_map[urls]

  is_excluded <- (!is.na(host) & host %in% filters$exclude_hosts) |
    (!is.na(domain) & domain %in% filters$exclude_domains)

  if (!filters$has_keep_list) {
    # No keep list: keep everything except excluded
    return(!is_excluded)
  }

  is_kept <- (!is.na(host) & host %in% filters$keep_hosts) |
    (!is.na(domain) & domain %in% filters$keep_domains)

  # Excluded always wins over kept
  !is_excluded & (is_kept | !drop_third_party)
}
