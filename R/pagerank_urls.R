#' Clean pagerank() inputs and snapshot the pre-fold namespace.
#'
#' Settles once how URLs become page names (`naming`, see `.page_naming()`) and
#' names the pages of the edge / redirect / canonical tables. Fold collision
#' detection, page states, domain filtering and prior prep get the same
#' `naming`, so node identities never drift. `urls` holds every URL of the three
#' tables as given, beside its page.
#'
#' Also captures the raw input-row count and the crawled node snapshot taken
#' BEFORE any fold (cleaned edge endpoints only; indexability URLs are not part
#' of scope) that the domain filter uses to detect folded-away filter values.
#' @keywords internal
#' @noRd
.pagerank_clean_inputs <- function(
  edge_list_df,
  redirects_df,
  canonicals_df,
  clean_urls,
  rurl_params,
  keep_domains,
  exclude_domains,
  keep_hosts,
  exclude_hosts,
  status_df,
  indexability_df,
  every_rule
) {
  n_input_rows <- nrow(edge_list_df)
  naming <- .page_naming(clean_urls, rurl_params)
  filters <- .resolve_url_filters(
    keep_domains, exclude_domains, keep_hosts, exclude_hosts,
    "all", naming$profile
  )
  cleaned <- .clean_pipeline_urls(
    edge_list_df = edge_list_df,
    redirects_df = redirects_df,
    canonicals_df = canonicals_df,
    naming = naming,
    status_df = status_df,
    indexability_df = indexability_df,
    every_rule = every_rule
  )
  edge_list_df <- cleaned$edge_list_df
  sf_prefold_nodes <- unique(stats::na.omit(c(
    as.character(edge_list_df[["from"]]),
    as.character(edge_list_df[["to"]])
  )))
  list(
    edge_list_df = edge_list_df,
    redirects_df = cleaned$redirects_df,
    canonicals_df = cleaned$canonicals_df,
    urls = cleaned$urls,
    naming = naming,
    filters = filters,
    sf_prefold_nodes = sf_prefold_nodes,
    n_input_rows = n_input_rows
  )
}

#' Name the pages in the edge / redirect / canonical tables.
#'
#' All three get their names the same way, so the composed fold map operates in
#' one node namespace. When edge cleaning is disabled and edge URLs still
#' contain query parameters, emits an advisory warning, but only when
#' `warn_uncleaned_edges` is `TRUE` (pagerank()); hits()/salsa() share this
#' spine and have never emitted it.
#'
#' Redirects and canonicals that count only for another spelling of a page are
#' left out, see `.other_spelling_rules()`.
#'
#' @param naming From `.page_naming()`.
#' @param status_df,indexability_df What else shows how a page answers.
#' @param every_rule Leave none out.
#' @return A list with `edge_list_df`, `redirects_df` and `canonicals_df`, their
#'   URLs replaced by page names, and `urls`: for the three tables, as `links`,
#'   `redirects` and `canonicals`, what `.name_pages()` gave for `from` and
#'   `to`.
#' @keywords internal
#' @noRd
.clean_pipeline_urls <- function(
  edge_list_df,
  redirects_df,
  canonicals_df,
  naming,
  warn_uncleaned_edges = TRUE,
  status_df = NULL,
  indexability_df = NULL,
  every_rule = FALSE
) {
  if (naming$clean && !every_rule) {
    drop <- .other_spelling_rules(
      list(redirects_df[["from"]], canonicals_df[["from"]]),
      edge_list_df[["from"]], status_df, indexability_df, naming
    )
    redirects_df <- redirects_df[!drop[[1L]], , drop = FALSE]
    canonicals_df <- canonicals_df[!drop[[2L]], , drop = FALSE]
  }
  links <- .name_table(edge_list_df, naming)
  redirects <- .name_table(redirects_df, naming)
  canonicals <- .name_table(canonicals_df, naming)

  if (warn_uncleaned_edges) {
    .warn_uncleaned_query_params(
      links$table, names(links$urls), naming$clean
    )
  }
  list(
    edge_list_df = links$table,
    redirects_df = redirects$table,
    canonicals_df = canonicals$table,
    urls = list(
      links = links$urls, redirects = redirects$urls,
      canonicals = canonicals$urls
    )
  )
}

#' The URL columns a table has: `from`, `to`, both or none.
#' @keywords internal
#' @noRd
.url_cols_of <- function(df) {
  intersect(c("from", "to"), names(df))
}

#' Warn when edge cleaning is disabled but edge URLs still carry query params.
#' @keywords internal
#' @noRd
.warn_uncleaned_query_params <- function(
  edge_list_df,
  edge_url_cols,
  clean_urls
) {
  if (
    !clean_urls &&
      length(edge_url_cols) > 0 &&
      .urls_contain_query_params(edge_list_df, columns = edge_url_cols)
  ) {
    warning(
      "URLs in `edge_list_df` may contain query parameters ",
      "(e.g. '?' or '&'). Unless you cleaned them yourself, set ",
      "`clean_urls = TRUE` so that one page is one node. `rurl_params` ",
      "says how `rurl::get_clean_url()` cleans them.",
      call. = FALSE
    )
  }
  invisible(NULL)
}
