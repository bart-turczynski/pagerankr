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
#' edges were cleaned) and folds them through the SAME composed map, so they
#' land on the same representatives as the vertices. A page that leaves under
#' `out_of_scope = "leak"` keeps its name. It is no vertex, so its weight counts
#' as dropped.
#' @param folding A list: `naming` and `fold_map`.
#' @keywords internal
#' @noRd
.fold_prior_urls <- function(urls, folding) {
  .name_pages(urls, folding$naming, folding$fold_map)$page
}

#' The names of the synthetic sinks that a graph has.
#' @param sinks A list: `waste` and `leak`, the names, and `used_waste` and
#'   `used_leak`, whether the graph has them. A page can have the name of a sink
#'   that its graph does not use.
#' @keywords internal
#' @noRd
.used_sinks <- function(sinks) {
  c(if (sinks$used_waste) sinks$waste, if (sinks$used_leak) sinks$leak)
}

#' Nodes excluded from the teleport prior.
#'
#' The synthetic sinks never receive teleport: they are not real pages, so
#' paying them the uniform teleport share would inflate the accounting sink.
#' The collect-but-cannot-pass class (noindex / robots-blocked / 4xx-5xx) is
#' zeroed too, so a hub cannot manufacture authority by linking to dead ends
#' (PAGE-bcpacnfm). Class members keep the rank that reaches them via inlinks;
#' only their teleport is removed. When they are all the pages there are, a walk
#' has to start on them, so they are not excluded.
#' @param sinks From `.used_sinks()`.
#' @param waste_class A list of page names, or `NULL` to exclude none.
#' @param vertices Every vertex of the graph.
#' @return A character vector of node names to exclude from teleport.
#' @keywords internal
#' @noRd
.prior_exclude_nodes <- function(sinks, waste_class, vertices) {
  waste_class <- unlist(waste_class, use.names = FALSE)
  if (all(vertices %in% c(sinks, waste_class))) {
    return(as.character(sinks))
  }
  unique(as.character(c(sinks, waste_class)))
}
