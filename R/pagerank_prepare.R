#' Prepare the graph `pagerank()` scores: every crawl policy, no solving.
#'
#' The first of the two stages behind [pagerank()] (the second is
#' `.pagerank_score()` in R/pagerank_score.R). Takes the validated, matched
#' arguments by name and runs the policies in their fixed order: placement,
#' URL cleaning, boilerplate, position, the composed redirect and canonical
#' fold, scope and prior folding, response-dead classification, the dropped-row
#' counts, the edge policies (dedup, nofollow, the waste and leak sinks), the
#' vertex set and the teleport exclusions.
#'
#' @param placement_preset_source Where `placement_weights` came from, for
#'   the placement provenance (see `.pr_placement_preset_source()`).
#' @return A list:
#'   * `graph`: the edge list to score, synthetic sink rows included, with
#'     `vertices_df` (the ordered vertex set, in column `node_col`),
#'     `from_col`, `to_col`, the effective `weight_col` and `reverse`.
#'   * `prior`: an environment holding the folded `prior_df`, the
#'     `exclude_nodes` teleport exclusions and the prior settings
#'     (`url_col`, `weight_col`, `transform`, `alpha`, `verbose`). The column
#'     names and `verbose` stay promises until the solver reads them, so they
#'     are evaluated when, and only if, they were before the split.
#'   * `damping`.
#'   * `sinks`: the waste and leak sink names and whether each was used.
#'   * `states`: what `.attach_page_state()` and `.strip_internal_nodes()`
#'     read (`indexability_df`, `status_df`, `noindex_urls`,
#'     `robots_blocked_urls`, `status_dead_urls`, `robots_blocked_action`).
#'   * `audit`: the counts and settings `.build_transition_audit()` records.
#' @keywords internal
#' @noRd
.pagerank_prepare <- function(
  edge_list_df,
  redirects_df,
  canonicals_df,
  clean_edge_urls,
  clean_redirect_urls,
  clean_canonical_urls,
  rurl_params,
  self_loops,
  drop_isolates_flag,
  reverse,
  weight_col,
  placement_col,
  accepted_placements,
  placement_weights,
  placement_preset_source,
  container_col,
  boilerplate_threshold,
  min_container_pages,
  boilerplate_weight,
  position_col,
  position_transform,
  position_alpha,
  position_floor,
  duplicate_edge_policy,
  nofollow_col,
  nofollow_action,
  indexability_df,
  indexability_url_col,
  indexability_status_col,
  status_df,
  status_url_col,
  status_col,
  robots_blocked_action,
  edge_from_col,
  edge_to_col,
  redirect_from_col,
  redirect_to_col,
  duplicate_from_policy,
  loop_handling,
  canonical_from_col,
  canonical_to_col,
  canonical_duplicate_from_policy,
  canonical_loop_handling,
  canonical_conflict_policy,
  out_of_scope_fold,
  keep_domains,
  exclude_domains,
  keep_hosts,
  exclude_hosts,
  prior_df,
  prior_url_col,
  prior_weight_col,
  prior_transform,
  prior_alpha,
  prior_inject_unmatched,
  prior_exclude_waste,
  prior_verbose,
  damping,
  preset
) {
  # --- 0. Placement: region filter + region weighting -----------------------
  # Runs before URL cleaning so the rest of the pipeline sees a plain weighted
  # edge list and knows nothing about page regions. `placement_weights` builds
  # a synthetic weight column and hands it back as `weight_col`; see
  # .pr_apply_placement() in R/placement.R.
  .placement <- .pr_apply_placement(
    edge_list_df = edge_list_df,
    placement_col = placement_col,
    accepted_placements = accepted_placements,
    placement_weights = placement_weights,
    weight_col = weight_col,
    preset_source = placement_preset_source
  )
  edge_list_df <- .placement$edge_list_df
  weight_col <- .placement$weight_col

  # --- 1. Working copies, input-row count, URL cleaning + fold-scope snap ---
  # See .pagerank_clean_inputs: resolves the canonicalization profile once,
  # cleans the edge / redirect / canonical URL columns through it, and captures
  # the raw input-row count and the pre-fold crawled node snapshot used by the
  # domain filter (step 2.7).
  .prep <- .pagerank_clean_inputs(
    edge_list_df = edge_list_df,
    redirects_df = redirects_df,
    canonicals_df = canonicals_df,
    edge_from_col = edge_from_col,
    edge_to_col = edge_to_col,
    redirect_from_col = redirect_from_col,
    redirect_to_col = redirect_to_col,
    canonical_from_col = canonical_from_col,
    canonical_to_col = canonical_to_col,
    clean_edge_urls = clean_edge_urls,
    clean_redirect_urls = clean_redirect_urls,
    clean_canonical_urls = clean_canonical_urls,
    rurl_params = rurl_params,
    filter_active = .has_url_filters(
      keep_domains, exclude_domains, keep_hosts, exclude_hosts
    )
  )
  current_edge_list <- .prep$edge_list_df

  # --- 1.5. Boilerplate: container-conditioned recurrence discount ----------
  # Runs *after* URL cleaning, unlike placement: placement reads a categorical
  # column and does not care what the URLs look like, whereas this detector
  # counts distinct source pages and distinct targets, so it needs identities
  # already normalized or the same page counts twice under two spellings. It
  # runs *before* the fold (step 2) so a container is judged on what it links
  # to as crawled. See .pr_apply_boilerplate() in R/boilerplate.R.
  .boilerplate <- .pr_apply_boilerplate(
    edge_list_df = current_edge_list,
    container_col = container_col,
    from_col = edge_from_col,
    to_col = edge_to_col,
    boilerplate_threshold = boilerplate_threshold,
    min_container_pages = min_container_pages,
    boilerplate_weight = boilerplate_weight,
    weight_col = weight_col
  )
  current_edge_list <- .boilerplate$edge_list_df
  weight_col <- .boilerplate$weight_col

  # --- 1.6. Position: reading-order decay within the source page -----------
  # The orthogonal axis. Placement and recurrence feed one graded axis (via
  # `pmin`); position measures reading order instead and so *multiplies* into
  # the weight. Runs after boilerplate so it composes on top of whatever the
  # graded axis produced. Links are ranked per source page as crawled, so by
  # the spelling from before URL cleaning (step 1) as well as before the fold
  # (step 2): a page crawled under two spellings has two lists of links, each
  # with its own first link. The per-source position index is data the caller
  # supplies (materialized at ingest); pagerank() never reads order from
  # row order here. See .pr_apply_position() in R/position.R.
  .position <- .pr_apply_position(
    edge_list_df = current_edge_list,
    position_col = position_col,
    source_page = edge_list_df[[edge_from_col]],
    position_transform = position_transform,
    position_alpha = position_alpha,
    position_floor = position_floor,
    weight_col = weight_col
  )
  current_edge_list <- .position$edge_list_df
  weight_col <- .position$weight_col

  # --- 2. Redirect + canonical resolution (one composed fold map) ---
  # Build and apply the single composed fold map (redirects + canonicals),
  # handling out-of-scope-fold policy and fold-target collision detection. See
  # .resolve_fold_and_apply. `.fold$fold_map` remains the source of truth for
  # TIPR prior folding (step 2.8). The leak sink is a synthetic node, distinct
  # from the nofollow sink, that later absorbs equity flowing into
  # out-of-scope-folded sources under `out_of_scope_fold = "leak"`.
  leak_sink_name <- "__pr_leak_sink__"
  .fold <- .resolve_fold_and_apply(
    edge_list_df = current_edge_list,
    redirects_df = .prep$redirects_df,
    canonicals_df = .prep$canonicals_df,
    edge_from_col = edge_from_col,
    edge_to_col = edge_to_col,
    redirect_from_col = redirect_from_col,
    redirect_to_col = redirect_to_col,
    canonical_from_col = canonical_from_col,
    canonical_to_col = canonical_to_col,
    duplicate_from_policy = duplicate_from_policy,
    loop_handling = loop_handling,
    canonical_duplicate_from_policy = canonical_duplicate_from_policy,
    canonical_loop_handling = canonical_loop_handling,
    canonical_conflict_policy = canonical_conflict_policy,
    out_of_scope_fold = out_of_scope_fold,
    indexability_df = indexability_df,
    indexability_url_col = indexability_url_col,
    clean_edge_urls = clean_edge_urls,
    effective_rurl_params = .prep$effective_rurl_params
  )
  used_leak_sink <- .fold$used_leak_sink
  if (!is.null(attr(.prep$effective_rurl_params, "filter_candidates"))) {
    .prep$effective_rurl_params <- .filter_url_inputs(
      .prep$effective_rurl_params, .fold$fold_map, .fold$fold_signal,
      duplicate_from_policy, canonical_duplicate_from_policy
    )
  }

  # --- 2.5-2.8. Scope the post-fold namespace + prepare the prior ---
  # See .pagerank_scope_and_prior: applies domain/host filtering (AFTER the
  # fold), snapshots the full vertex universe BEFORE NA rows are stripped (so
  # drop_isolates_flag = FALSE can keep partial-row nodes as isolates), routes
  # out-of-scope-folded sources to the leak sink, and folds the TIPR prior into
  # the same namespace. The leak-sink self-loop is added later (after dedup) so
  # self_loops = "drop" cannot strip it.
  node_col_name <- "node_name"
  .scoped <- .pagerank_scope_and_prior(
    edge_list_df = .fold$edge_list_df,
    sf_prefold_nodes = .prep$sf_prefold_nodes,
    keep_domains = keep_domains,
    exclude_domains = exclude_domains,
    keep_hosts = keep_hosts,
    exclude_hosts = exclude_hosts,
    edge_from_col = edge_from_col,
    edge_to_col = edge_to_col,
    reverse = reverse,
    effective_rurl_params = .prep$effective_rurl_params,
    used_leak_sink = used_leak_sink,
    leak_sources = .fold$leak_sources,
    leak_sink_name = leak_sink_name,
    prior_df = prior_df,
    prior_url_col = prior_url_col,
    prior_weight_col = prior_weight_col,
    clean_edge_urls = clean_edge_urls,
    fold_map = .fold$fold_map
  )
  current_edge_list <- .scoped$edge_list_df
  all_vertex_universe <- .scoped$all_vertex_universe
  folded_prior_df <- .scoped$folded_prior_df

  # Response-dead pages (HTTP 4xx/5xx) among the surviving vertices. Classified
  # against the post-fold universe so URLs folded away by a redirect/canonical
  # are not counted. Surfaced in the transition audit; see
  # .classify_status_dead.
  status_dead_urls <- .classify_status_dead(
    status_df = status_df,
    status_url_col = status_url_col,
    status_col = status_col,
    vertex_universe = all_vertex_universe,
    clean_edge_urls = clean_edge_urls,
    effective_rurl_params = .prep$effective_rurl_params
  )

  # --- Transition audit: account for rows dropped (dedup / NA / self-loops) ---
  # Measured against the post-fold/post-filter edge list, mirroring exactly what
  # get_unique_edges() removes, so the audit reflects the data that actually
  # reached the deduplication step.
  .dropped <- .count_dropped_edge_rows(
    edge_list_df = current_edge_list,
    self_loops = self_loops,
    edge_from_col = edge_from_col,
    edge_to_col = edge_to_col
  )

  # --- 3. Edge policies: dedup, waste-sink routing, leak-sink self-loop ---
  # See .pagerank_apply_edge_policies: dedups per duplicate_edge_policy (fixing
  # n_edges before any synthetic rows are added), evaporates real nofollow edges
  # per nofollow_action, routes the whole "collects PR but cannot pass it" class
  # (noindex, robots-blocked, 4xx/5xx) through the shared waste sink -- exactly
  # one member -> sink edge each -- and adds the leak-sink self-loop. All after
  # dedup so self_loops = "drop" cannot strip the synthetic rows.
  waste_sink_name <- "__pr_waste_sink__"
  .edges <- .pagerank_apply_edge_policies(
    edge_list_df = current_edge_list,
    duplicate_edge_policy = duplicate_edge_policy,
    self_loops = self_loops,
    weight_col = weight_col,
    edge_from_col = edge_from_col,
    edge_to_col = edge_to_col,
    indexability_df = indexability_df,
    indexability_url_col = indexability_url_col,
    indexability_status_col = indexability_status_col,
    clean_edge_urls = clean_edge_urls,
    effective_rurl_params = .prep$effective_rurl_params,
    status_dead_urls = status_dead_urls,
    nofollow_col = nofollow_col,
    all_vertex_universe = all_vertex_universe,
    nofollow_action = nofollow_action,
    waste_sink_name = waste_sink_name,
    used_leak_sink = used_leak_sink,
    leak_sink_name = leak_sink_name
  )
  current_edge_list <- .edges$edge_list_df

  # --- 4. Handle isolates + inject unmatched prior URLs (opt-in) ---
  # See .build_vertex_set: with drop_isolates_flag = TRUE only nodes on a
  # complete edge survive; otherwise the full known universe (including
  # synthetic sink / robots self-loop nodes) is kept, and
  # prior_inject_unmatched surfaces authoritative prior URLs that fold onto no
  # vertex as edge-less isolates.
  vertices_df <- .build_vertex_set(
    edge_list_df = current_edge_list,
    all_vertex_universe = all_vertex_universe,
    drop_isolates_flag = drop_isolates_flag,
    folded_prior_df = folded_prior_df,
    prior_inject_unmatched = prior_inject_unmatched,
    prior_url_col = prior_url_col,
    node_col_name = node_col_name,
    edge_from_col = edge_from_col,
    edge_to_col = edge_to_col
  )

  # The synthetic waste and leak sinks never receive teleport. By default
  # (`prior_exclude_waste = TRUE`) the collect-but-cannot-pass class
  # (noindex / robots-blocked / response-dead) is excluded from teleport too:
  # class members keep the authority that flows to them via inlinks but are no
  # longer paid the uniform teleport share for merely existing (PAGE-bcpacnfm).
  prior <- new.env(parent = emptyenv())
  prior$prior_df <- folded_prior_df
  prior$exclude_nodes <- .prior_exclude_nodes(
    used_waste_sink = .edges$used_waste_sink,
    waste_sink_name = waste_sink_name,
    used_leak_sink = used_leak_sink,
    leak_sink_name = leak_sink_name,
    prior_exclude_waste = prior_exclude_waste,
    noindex_urls = .edges$noindex_urls,
    robots_blocked_urls = .edges$robots_blocked_urls,
    status_dead_urls = status_dead_urls
  )
  prior$transform <- prior_transform
  prior$alpha <- prior_alpha
  # The promises re-evaluate the caller's argument expressions in the
  # caller's frame (pagerank()'s, which owns those arguments), not in this
  # one, so the prepared object holds none of this frame's intermediates.
  caller <- parent.frame()
  .pr_delay_arg("url_col", substitute(prior_url_col), caller, prior)
  .pr_delay_arg("weight_col", substitute(prior_weight_col), caller, prior)
  .pr_delay_arg("verbose", substitute(prior_verbose), caller, prior)

  list(
    graph = list(
      edge_list_df = current_edge_list,
      vertices_df = vertices_df,
      node_col = node_col_name,
      from_col = edge_from_col,
      to_col = edge_to_col,
      weight_col = .edges$effective_weight_col,
      reverse = reverse
    ),
    prior = prior,
    damping = damping,
    sinks = list(
      waste = waste_sink_name,
      used_waste = .edges$used_waste_sink,
      leak = leak_sink_name,
      used_leak = used_leak_sink
    ),
    states = list(
      indexability_df = indexability_df,
      status_df = status_df,
      noindex_urls = .edges$noindex_urls,
      robots_blocked_urls = .edges$robots_blocked_urls,
      status_dead_urls = status_dead_urls,
      robots_blocked_action = robots_blocked_action
    ),
    audit = list(
      weight_col = weight_col,
      n_input_rows = .prep$n_input_rows,
      n_edges = .edges$n_edges,
      duplicate_edge_policy = duplicate_edge_policy,
      instance_count_col = .edges$instance_count_col,
      n_duplicate_instances = .edges$n_duplicate_instances,
      duplicate_edges = .edges$duplicate_edges,
      n_rows_na = .dropped$n_rows_na,
      n_rows_duplicate = .dropped$n_rows_duplicate,
      n_self_loops = .dropped$n_self_loops,
      out_of_scope_fold = out_of_scope_fold,
      oos_sources = .fold$audit_oos_sources,
      oos_targets = .fold$audit_oos_targets,
      oos_signals = .fold$audit_oos_signals,
      # TRUE when out-of-scope folds were acted upon (relabeled through, or
      # routed to the leak sink), FALSE when skipped / kept.
      oos_applied = out_of_scope_fold %in% c("relabel", "leak"),
      collisions_df = .fold$audit_collisions_df,
      self_loops = self_loops,
      drop_isolates_flag = drop_isolates_flag,
      nofollow_col = .edges$nofollow_col,
      nofollow_action = nofollow_action,
      prior_inject_unmatched = prior_inject_unmatched,
      prior_exclude_waste = prior_exclude_waste,
      has_redirects = .fold$audit_has_redirects,
      has_canonicals = .fold$audit_has_canonicals,
      preset = preset,
      placement = .placement$provenance,
      boilerplate = .boilerplate$provenance,
      position = .position$provenance
    )
  )
}

#' Bind `name` in `assign_env` to a promise of `expr` in `eval_env`.
#'
#' [delayedAssign()] with the expression given as a value. The caller passes
#' the expression its own caller gave (from `substitute()`), a symbol naming
#' that caller's argument, so forcing the promise reads that argument once,
#' as it was read before the stages were split.
#' @keywords internal
#' @noRd
.pr_delay_arg <- function(name, expr, eval_env, assign_env) {
  do.call(delayedAssign, list(name, expr, eval_env, assign_env))
}
