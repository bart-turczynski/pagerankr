#' Score a prepared graph: solve, diagnose and report, as `pagerank()` does.
#'
#' The second of the two stages behind [pagerank()], after
#' `.pagerank_prepare()`. `.pagerank_solve()` scores the full prepared graph,
#' synthetic sinks included, through [compute_pagerank()], which attaches the
#' `"convergence"` diagnostic of the full solution. `.pagerank_report()`
#' then removes the internal nodes, booking their mass, tags each page with
#' its `page_state`, and attaches the transition audit and that diagnostic.
#'
#' Each stage takes the prepared object and returns a function whose only
#' formal is `...`, called as `.pagerank_score(prepared)(...)`. No `...`
#' name can then match a formal of a stage: every `...` element reaches
#' [compute_pagerank()], and on to `igraph::page_rank()`, as it did before the
#' split, unforced and in the same order.
#' @param prepared The list `.pagerank_prepare()` returns.
#' @return A function of `...` (passed to [compute_pagerank()]) returning the
#'   `pagerank()` result.
#' @keywords internal
#' @noRd
.pagerank_score <- function(prepared) {
  function(...) {
    full_results <- .pagerank_solve(prepared)(...)
    .pagerank_report(full_results, prepared)
  }
}

#' Solve the prepared graph with every vertex, synthetic sinks included.
#'
#' @param prepared The list `.pagerank_prepare()` returns.
#' @return A function of `...` (passed to [compute_pagerank()]) returning the
#'   [compute_pagerank()] result over the full vertex set (or the `vids` it
#'   was given), with its `"convergence"` attribute: the solution before any
#'   internal node is removed.
#' @keywords internal
#' @noRd
.pagerank_solve <- function(prepared) {
  # Every compute_pagerank() argument but `...` is named in full, so `...`
  # fills only compute_pagerank()'s own `...`, as in pagerank()'s call before.
  function(...) {
    graph <- prepared$graph
    prior <- prepared$prior
    # Reverse leak edges are stored with the sink in the from column.
    # Orient them before weight validation so only the sink's self-loop
    # counts towards its outgoing total. Keep the audit in crawl order.
    if (graph$reverse && prepared$sinks$used_leak) {
      graph$from_col <- prepared$graph$to_col
      graph$to_col <- prepared$graph$from_col
      graph$reverse <- FALSE
    }
    compute_pagerank(
      edge_list_df = graph$edge_list_df,
      vertices_df = graph$vertices_df,
      from_col = graph$from_col,
      to_col = graph$to_col,
      vertex_col_name = graph$node_col,
      reverse = graph$reverse,
      damping = prepared$damping,
      weight_col = graph$weight_col,
      prior_df = prior$prior_df,
      prior_url_col = prior$url_col,
      prior_weight_col = prior$weight_col,
      prior_transform = prior$transform,
      prior_alpha = prior$alpha,
      prior_exclude_nodes = prior$exclude_nodes,
      prior_verbose = prior$verbose,
      ...
    )
  }
}

#' Turn the full solution into the reported `pagerank()` result.
#'
#' The stationary vector spans EVERY node, including the shared waste sink
#' and any robots-blocked nodes the caller asked to vanish, so it sums to 1 by
#' construction. The visible result only carries real, reported pages, so its
#' scores can sum to less than 1. `.strip_internal_nodes()` measures the mass
#' each internal node carried away before dropping it: evaporated (the waste
#' sink: the noindex, robots-blocked and 4xx/5xx class and every real
#' nofollowed outlink), leaked (the leak sink, under
#' `out_of_scope_fold = "leak"`) and hidden (the own mass of robots-blocked
#' nodes removed under `robots_blocked_action = "vanish"`; their pass-through
#' still reached the waste sink, so it is counted as evaporated). The
#' transition audit records those masses.
#' @param full_results The `.pagerank_solve()` result.
#' @param prepared The list `.pagerank_prepare()` returns.
#' @keywords internal
#' @noRd
.pagerank_report <- function(full_results, prepared) {
  # Capture the convergence diagnostic of the full solution and re-attach it
  # at the end. A guard only: the row subsetting, `[[<-` and `row.names<-`
  # below keep non-standard attributes today, but a later step that rebuilt
  # the data frame would silently lose it.
  convergence <- attr(full_results, "convergence")
  sinks <- prepared$sinks
  states <- prepared$states

  .stripped <- .strip_internal_nodes(
    pagerank_results = full_results,
    used_waste_sink = sinks$used_waste,
    waste_sink_name = sinks$waste,
    used_leak_sink = sinks$used_leak,
    leak_sink_name = sinks$leak,
    robots_blocked_action = states$robots_blocked_action,
    robots_blocked_urls = states$robots_blocked_urls
  )

  # Per-URL waste attribution: tag every reported page with its page_state
  # (live / noindex / robots_blocked / response_dead) and wasted_mass (the
  # authority it collected and routed to the black-hole sink). Present only when
  # indexability_df or status_df was supplied, mirroring how prior_weight
  # appears only with prior_df. Added after the internal nodes are stripped so
  # the sink and vanished robots pages are never tagged.
  pagerank_results <- .attach_page_state(
    pagerank_results = .stripped$pagerank_results,
    indexability_df = states$indexability_df,
    status_df = states$status_df,
    noindex_urls = states$noindex_urls,
    robots_blocked_urls = states$robots_blocked_urls,
    status_dead_urls = states$status_dead_urls,
    damping = prepared$damping
  )

  # The transition audit / provenance object, assembled from the counts the
  # preparation captured and the masses measured above. As an attribute, the
  # return value stays the same data frame with the same columns.
  graph <- prepared$graph
  prior <- prepared$prior
  audit <- prepared$audit
  attr(pagerank_results, "transition_audit") <- .build_transition_audit(
    pagerank_results = pagerank_results,
    current_edge_list = graph$edge_list_df,
    folded_prior_df = prior$prior_df,
    vertices_for_pagerank_df = graph$vertices_df,
    node_col_name = graph$node_col,
    prior_url_col = prior$url_col,
    effective_weight_col = graph$weight_col,
    weight_col = audit$weight_col,
    n_input_rows = audit$n_input_rows,
    n_edges = audit$n_edges,
    duplicate_edge_policy = audit$duplicate_edge_policy,
    instance_count_col = audit$instance_count_col,
    n_duplicate_instances = audit$n_duplicate_instances,
    duplicate_edges = audit$duplicate_edges,
    n_rows_na = audit$n_rows_na,
    n_rows_duplicate = audit$n_rows_duplicate,
    n_self_loops = audit$n_self_loops,
    robots_blocked_urls = states$robots_blocked_urls,
    status_dead_urls = states$status_dead_urls,
    mass_evaporated = .stripped$mass_evaporated,
    mass_leaked = .stripped$mass_leaked,
    mass_hidden = .stripped$mass_hidden,
    out_of_scope_fold = audit$out_of_scope_fold,
    oos_sources = audit$oos_sources,
    oos_targets = audit$oos_targets,
    oos_signals = audit$oos_signals,
    oos_applied = audit$oos_applied,
    collisions_df = audit$collisions_df,
    self_loops = audit$self_loops,
    drop_isolates_flag = audit$drop_isolates_flag,
    reverse = graph$reverse,
    nofollow_col = audit$nofollow_col,
    nofollow_action = audit$nofollow_action,
    robots_blocked_action = states$robots_blocked_action,
    prior_alpha = prior$alpha,
    prior_transform = prior$transform,
    prior_inject_unmatched = audit$prior_inject_unmatched,
    prior_exclude_waste = audit$prior_exclude_waste,
    has_redirects = audit$has_redirects,
    has_canonicals = audit$has_canonicals,
    indexability_df = states$indexability_df,
    status_df = states$status_df,
    preset = audit$preset,
    placement = audit$placement,
    boilerplate = audit$boilerplate,
    position = audit$position
  )
  attr(pagerank_results, "convergence") <- convergence

  pagerank_results
}
