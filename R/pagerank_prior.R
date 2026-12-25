#' Prepare the TIPR authority prior in the final vertex namespace.
#'
#' Summing of coalesced weights happens later in [align_prior_to_vertices()].
#'
#' @param folding From `.prepare_graph()`; see `.fold_prior_urls()`.
#' @param pages The page of each prior URL if the graph was made with them, or
#'   `NULL` to find it now.
#' @return The folded prior data frame, or `NULL` when no prior was supplied.
#' @keywords internal
#' @noRd
.prepare_prior <- function(prior_df, prior_weight_col, folding,
                           pages = NULL) {
  if (!.df_has_rows(prior_df)) {
    return(NULL)
  }
  folded_prior_df <- prior_df[, c("url", prior_weight_col), drop = FALSE]
  if (is.null(pages)) {
    pages <- .fold_prior_urls(prior_df[["url"]], folding)
  }
  folded_prior_df[["url"]] <- pages
  folded_prior_df
}

#' The page each prior URL stands for.
#'
#' Canonicalizes prior URLs with the SAME rurl profile as the edges (only when
#' edges were cleaned), folds them through the SAME composed map so they land on
#' the same representatives as the vertices, and under `leak` routes a leaking
#' source onto the leak sink.
#' @param folding A list: `naming`, `fold_map`, `used_leak_sink`,
#'   `leak_sources` and `leak_sink_name`.
#' @keywords internal
#' @noRd
.fold_prior_urls <- function(urls, folding) {
  page <- .name_pages(urls, folding$naming, folding$fold_map)$page
  if (folding$used_leak_sink) {
    page[page %in% folding$leak_sources] <- folding$leak_sink_name
  }
  page
}

#' Nodes excluded from the teleport prior (synthetic waste / leak sinks).
#'
#' Class members (noindex / robots-blocked / response-dead) are real pages and
#' keep their authority, so they are NOT excluded here (excluding them is
#' PAGE-bcpacnfm, a separate change).
#' @return A character vector of node names to exclude from teleport.
#' @keywords internal
#' @noRd
.prior_exclude_nodes <- function(
  used_waste_sink,
  waste_sink_name,
  used_leak_sink,
  leak_sink_name,
  prior_exclude_waste = FALSE,
  noindex_urls = character(0),
  robots_blocked_urls = character(0),
  status_dead_urls = character(0)
) {
  # The synthetic sinks never receive teleport: they are not real pages, so
  # paying them the uniform teleport share would inflate the accounting sink.
  # When `prior_exclude_waste` is on, the collect-but-cannot-pass class
  # (noindex / robots-blocked / 4xx-5xx) is zeroed too, so a hub cannot
  # manufacture authority by linking to dead ends (PAGE-bcpacnfm). Class members
  # keep the rank that reaches them via inlinks; only their teleport is removed.
  nodes <- character(0)
  if (used_waste_sink) {
    nodes <- c(nodes, waste_sink_name)
  }
  if (used_leak_sink) {
    nodes <- c(nodes, leak_sink_name)
  }
  if (isTRUE(prior_exclude_waste)) {
    nodes <- c(nodes, noindex_urls, robots_blocked_urls, status_dead_urls)
  }
  unique(nodes)
}
