#' Scope the post-fold namespace.
#'
#' Applies domain/host filtering (which runs AFTER the fold, and warns when an
#' out-of-scope fold rewrote a crawled filter value away), snapshots the full
#' vertex universe before NA rows are stripped, routes out-of-scope-folded
#' sources onto the leak sink (retargeting their inbound equity and dropping
#' their outbound edges). Returns the scoped edge list and vertex universe.
#' @keywords internal
#' @noRd
.pagerank_scope <- function(
  edge_list_df,
  sf_prefold_nodes,
  filters,
  readable_urls,
  reverse,
  naming,
  used_leak_sink,
  leak_sources,
  leak_sink_name
) {
  edge_list_df <- .apply_domain_host_filter(
    edge_list_df = edge_list_df,
    prefold_nodes = sf_prefold_nodes,
    filters = filters,
    profile = naming$profile,
    readable_urls = readable_urls
  )
  all_vertex_universe <- unique(stats::na.omit(c(
    as.character(edge_list_df[["from"]]),
    as.character(edge_list_df[["to"]])
  )))
  # Route in walk direction. The solver transposes the stored edges
  # later, so a reverse walk enters the sink via the from column.
  .route_leak_sources(
    edge_list_df = edge_list_df,
    all_vertex_universe = all_vertex_universe,
    used_leak_sink = used_leak_sink,
    leak_sources = leak_sources,
    leak_sink_name = leak_sink_name,
    reverse = reverse
  )
}

#' Detect keep/exclude filter values folded out of scope.
#'
#' Returns the supplied domain / host filter values, as typed, that match one or
#' more crawled (pre-fold) nodes but no surviving post-fold node -- i.e. an
#' out-of-scope canonical/redirect fold rewrote the crawled domain/host away
#' before the domain filter ran.
#' @param values The `values` of `.resolve_url_filters()`.
#' @param url_maps From `.build_url_maps()`, covering both node sets, so each
#'   page is read once however many values there are.
#' @keywords internal
#' @noRd
.sf_folded_away_filter_values <- function(
  prefold_nodes,
  postfold_nodes,
  values,
  url_maps
) {
  matches_any <- function(nodes) {
    ifelse(
      values$kind == "domain",
      values$key %in% url_maps$domain_map[nodes],
      values$key %in% url_maps$host_map[nodes]
    )
  }
  unique(values$value[
    matches_any(prefold_nodes) & !matches_any(postfold_nodes)
  ])
}

#' Apply post-fold domain / host filtering, warning on folded-away values.
#'
#' No-op when no keep/exclude domain or host values are supplied. Otherwise
#' warns when an out-of-scope canonical/redirect fold rewrote a crawled filter
#' value onto a different domain/host (so filtering on the crawled value now
#' matches zero post-fold nodes), then filters with the same resolved rurl
#' profile as cleaning.
#'
#' @param filters From `.resolve_url_filters()`.
#' @param profile The `profile` of `.page_naming()`.
#' @param readable_urls From `.readable_urls()`.
#' @return The (possibly filtered) edge list data frame.
#' @keywords internal
#' @noRd
.apply_domain_host_filter <- function(
  edge_list_df,
  prefold_nodes,
  filters,
  profile,
  readable_urls
) {
  if (!.has_url_filters(filters)) {
    return(edge_list_df)
  }

  # The post-fold node namespace the filter actually sees (folded edge
  # endpoints, before the filter drops anything). Compared against the pre-fold
  # snapshot so the fold -- not the filter -- is isolated as the cause of a
  # folded-away value.
  postfold_nodes <- unique(stats::na.omit(c(
    as.character(edge_list_df[["from"]]),
    as.character(edge_list_df[["to"]])
  )))

  # Nothing was folded away when the pages are the same, and each page is read
  # once, for the check and the filter alike.
  is_folded <- !setequal(prefold_nodes, postfold_nodes)
  url_maps <- .build_url_maps(
    if (is_folded) c(postfold_nodes, prefold_nodes) else postfold_nodes,
    "all", profile, readable_urls
  )
  folded_away <- if (is_folded) {
    .sf_folded_away_filter_values(
      prefold_nodes, postfold_nodes, filters$values, url_maps
    )
  }
  if (length(folded_away) > 0) {
    warning(
      "Domain/host filter value(s) ",
      paste0("`", folded_away, "`", collapse = ", "),
      " matched the crawled input but no node after canonical/redirect ",
      "folding. An out-of-scope canonical/redirect fold rewrote the crawled ",
      "node(s) onto a different domain/host BEFORE filtering, so filtering ",
      "on the crawled value now matches zero nodes. Filtering happens AFTER ",
      "folding: to scope the crawled input, run `filter_links_by_domain()` ",
      "on the edge list before `pagerank()`; to scope the folded graph, ",
      "filter on the post-fold (canonical) domain/host instead.",
      call. = FALSE
    )
  }

  .apply_url_filters(
    edge_list_df, "from", "to", filters, url_maps
  )
}

#' Build the final vertex set (isolate handling + optional prior injection).
#'
#' With `drop_isolates_flag = TRUE` only nodes on a complete edge survive;
#' otherwise the full known universe (original vertices plus any synthetic
#' sink / robots self-loop nodes introduced upstream) is kept. Those of
#' `inject_pages` that are no vertex yet are added without edges, to carry their
#' teleport prior.
#'
#' @return A one-column data frame of vertex names, or `NULL` when there are no
#'   vertices.
#' @keywords internal
#' @noRd
.build_vertex_set <- function(
  edge_list_df,
  all_vertex_universe,
  drop_isolates_flag,
  inject_pages,
  node_col_name
) {
  current_edge_nodes <- unique(c(
    as.character(edge_list_df[["from"]]),
    as.character(edge_list_df[["to"]])
  ))
  current_edge_nodes <- current_edge_nodes[!is.na(current_edge_nodes)]

  vertices_for_pagerank_df <- NULL
  if (drop_isolates_flag) {
    # Only keep nodes that participate in at least one complete edge.
    if (length(current_edge_nodes) > 0) {
      vertices_for_pagerank_df <- stats::setNames(
        data.frame(.sort_names(current_edge_nodes)),
        node_col_name
      )
    }
  } else {
    # Keep all known nodes: original universe PLUS nodes introduced upstream.
    full_universe <- unique(c(all_vertex_universe, current_edge_nodes))
    if (length(full_universe) > 0) {
      vertices_for_pagerank_df <- stats::setNames(
        data.frame(.sort_names(full_universe)),
        node_col_name
      )
    }
  }

  if (length(inject_pages) > 0 && !is.null(vertices_for_pagerank_df)) {
    existing_nodes <- vertices_for_pagerank_df[[node_col_name]]
    prior_dests <- unique(stats::na.omit(inject_pages))
    to_add <- setdiff(prior_dests, existing_nodes)
    if (length(to_add) > 0) {
      vertices_for_pagerank_df <- stats::setNames(
        data.frame(.sort_names(c(existing_nodes, to_add))),
        node_col_name
      )
    }
  }
  vertices_for_pagerank_df
}
