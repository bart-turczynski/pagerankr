# Shared link-graph preparation spine for the undirected hub/authority scorers
# (hits(), salsa()) and for audit_content_links(). It sequences the steps they
# have in common: clean the URL columns -> compose and apply the
# redirect/canonical fold map -> domain/host filter -> snapshot the vertex
# universe -> deduplicate -> assemble the vertex set.
#
# pagerank() deliberately does NOT route through here: its forward-flow devices
# (out-of-scope-fold policy, leak sink, fold-collision detection, indexability,
# the TIPR prior, reverse) enrich the same spine with scorer-specific steps, so
# it keeps its own richer orchestrators and only shares the atomic cleaning
# helper (`.clean_pipeline_urls`, with the uncleaned-edge advisory suppressed
# here). See the "Relationship to the PageRank pipeline" sections in ?hits and
# ?salsa.

#' Prepare the link graph of hits(), salsa() and audit_content_links().
#'
#' Runs the identity-forming pipeline that they share: URL
#' cleaning (one resolved `rurl` profile), composed redirect + canonical
#' folding, domain/host filtering, vertex-universe capture, deduplication per
#' `duplicate_edge_policy`, and isolate-aware vertex-set assembly. Returns the
#' prepared edge list, the vertex data frame (or `NULL`), the effective weight
#' column, and the node-column name the caller passes to its `compute_*` core.
#'
#' The advisory that `pagerank()` emits when edge cleaning is disabled but query
#' parameters remain is intentionally suppressed here, matching the historical
#' behavior of both wrappers. `weight_col` is honored by the deduplication (the
#' highest or the summed weight); `salsa()` passes `NULL` and ignores the
#' returned `weight_col` because SALSA v1 is unweighted.
#'
#' @param fold_rules Every rule, from `.resolve_fold_rules()`.
#' @return A list with `edge_list` (prepared edges), `vertices_df` (a
#'   single-column vertex frame or `NULL`), `weight_col` (the effective weight
#'   column, possibly the synthetic instance-count column), `node_col` (the
#'   vertex-column name), `links` (the rows of the links that the filters left,
#'   before deduplication) and `page_of`, a function that gives the page of a
#'   URL from outside the links.
#' @keywords internal
#' @noRd
.prepare_link_graph <- function(edge_list_df,
                                redirects_df,
                                canonicals_df,
                                rurl_params,
                                clean_urls,
                                fold_rules,
                                keep_domains,
                                exclude_domains,
                                keep_hosts,
                                exclude_hosts,
                                duplicate_edge_policy,
                                self_loops,
                                drop_isolates_flag,
                                weight_col = NULL) {
  node_col <- "node_name"
  if (!is.null(weight_col)) {
    edge_list_df[[weight_col]] <- .plain_number(edge_list_df[[weight_col]])
  }

  # --- 1. URL cleaning (shared resolved rurl profile) ---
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
    warn_uncleaned_edges = FALSE
  )

  # --- 2. Redirect + canonical resolution (one composed fold map) ---
  folded <- .compose_and_apply_fold_map(
    edge_list_df = cleaned$edge_list_df,
    redirects_df = cleaned$redirects_df,
    canonicals_df = cleaned$canonicals_df,
    fold_rules = fold_rules
  )

  # --- 2.7. Domain / host filtering ---
  current_edge_list <- .filter_graph_domains(
    edge_list_df = folded$edges,
    filters = filters,
    urls = cleaned$urls,
    fold = folded$fold,
    profile = naming$profile
  )

  # --- 2.5. Full vertex universe (before NA rows are stripped by dedup) ---
  all_vertex_universe <- unique(stats::na.omit(c(
    as.character(current_edge_list[["from"]]),
    as.character(current_edge_list[["to"]])
  )))

  # --- 3. Duplicate-edge policy (handles self-loops) ---
  links <- current_edge_list
  effective_weight_col <- weight_col
  current_edge_list <- .apply_duplicate_edge_policy(
    edge_list_df = current_edge_list,
    policy = duplicate_edge_policy,
    self_loops = self_loops,
    weight_col = weight_col
  )
  if (duplicate_edge_policy == "count_instances" && is.null(weight_col)) {
    effective_weight_col <- "__pr_instance_count__"
  }

  # --- 4. Handle isolates / assemble vertex set ---
  vertices_df <- .assemble_vertices_df(
    edge_list_df = current_edge_list,
    drop_isolates_flag = drop_isolates_flag,
    all_vertex_universe = all_vertex_universe,
    node_col = node_col
  )

  list(
    edge_list = current_edge_list,
    vertices_df = vertices_df,
    weight_col = effective_weight_col,
    node_col = node_col,
    links = links,
    page_of = function(urls) .name_pages(urls, naming, folded$fold$map)$page
  )
}

#' Compose the redirect + canonical fold map and apply it to the edge endpoints.
#'
#' Shared by [hits()] and [salsa()] (via `.prepare_link_graph()`). No-op when
#' neither redirects nor canonicals are supplied, or when the composed map is
#' empty. This is the plain fold applier; [pagerank()] uses its own richer
#' `.resolve_fold_and_apply()` that additionally classifies out-of-scope folds,
#' routes leak sources, and detects fold-target collisions.
#' @return The relabeled `edges`, and the `fold` for host filtering.
#' @keywords internal
#' @noRd
.compose_and_apply_fold_map <- function(edge_list_df,
                                        redirects_df,
                                        canonicals_df,
                                        fold_rules) {
  has_redirects <- .df_has_rows(redirects_df)
  has_canonicals <- .df_has_rows(canonicals_df)

  if (!has_redirects && !has_canonicals) {
    return(list(edges = edge_list_df))
  }

  fold <- .compose_fold_map(
    redirects_df = if (has_redirects) redirects_df else NULL,
    canonicals_df = if (has_canonicals) canonicals_df else NULL,
    rules = fold_rules
  )
  list(edges = .apply_map_to_edges(edge_list_df, fold$map), fold = fold)
}

#' Apply optional domain / host filtering to the shared edge list.
#'
#' No-op unless at least one keep/exclude domain or host value is supplied.
#' Shared by [hits()] and [salsa()]; [pagerank()] uses its own
#' `.apply_domain_host_filter()`, which additionally warns when an out-of-scope
#' fold rewrote a crawled filter value away.
#' @param urls,fold,profile See `.readable_urls()`.
#' @return The (possibly filtered) edge list.
#' @keywords internal
#' @noRd
.filter_graph_domains <- function(edge_list_df,
                                  filters, urls, fold, profile) {
  if (!.has_url_filters(filters)) {
    return(edge_list_df)
  }
  pages <- c(
    as.character(edge_list_df[["from"]]),
    as.character(edge_list_df[["to"]])
  )
  .apply_url_filters(
    edge_list_df, "from", "to", filters,
    .build_url_maps(pages, "all", profile, .readable_urls(urls, fold, profile))
  )
}

#' Assemble the vertex data frame, honoring the isolate-handling flag.
#'
#' With `drop_isolates_flag = TRUE` only nodes on a surviving (deduplicated)
#' edge are kept; otherwise the full pre-dedup vertex universe is retained so
#' partial-row / isolate nodes appear in the result. Returns `NULL` when the
#' resulting node set is empty. Shared by [hits()] and [salsa()].
#' @return A single-column, sorted vertex frame named `node_col`, or `NULL`.
#' @keywords internal
#' @noRd
.assemble_vertices_df <- function(edge_list_df,
                                  drop_isolates_flag,
                                  all_vertex_universe,
                                  node_col) {
  current_edge_nodes <- unique(c(
    as.character(edge_list_df[["from"]]),
    as.character(edge_list_df[["to"]])
  ))
  current_edge_nodes <- current_edge_nodes[!is.na(current_edge_nodes)]

  if (drop_isolates_flag) {
    node_set <- current_edge_nodes
  } else {
    node_set <- unique(c(all_vertex_universe, current_edge_nodes))
  }

  if (length(node_set) == 0) {
    return(NULL)
  }
  stats::setNames(data.frame(.sort_names(node_set)), node_col)
}
