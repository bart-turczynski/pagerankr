# The node that takes the score of pages folded out of the crawl.
.leak_sink <- "__pr_leak_sink__"

#' Prepare what `pagerank()` scores: every crawl policy, no solving.
#'
#' The first of the two stages behind [pagerank()] (the second is
#' `.pagerank_score()` in R/pagerank_score.R). It has two parts.
#' `.prepare_graph()` builds the graph. It is given only the settings a graph
#' is made from, so runs that differ in the others can share one. Then the
#' settings of the single run are added: the prior folded into the graph's page
#' names, the pages without teleport, the damping and the name of the preset.
#'
#' @param inputs Every setting with its final value, from `.settle_pagerank()`.
#' @param shared From `.new_shared_graph()`, or `NULL` to prepare anew.
#' @return A list:
#'   * `graph`: the edge list to score, synthetic sink rows included, with
#'     `vertices_df` (the ordered vertex set, in column `node_col`),
#'     `from_col`, `to_col`, the effective `weight_col` and `reverse`.
#'   * `prior`: the folded `prior_df`, the `exclude_nodes` teleport exclusions
#'     and the prior settings (`weight_col`, `transform`, `uniform_share`,
#'     `verbose`).
#'   * `damping`.
#'   * `sinks`: the waste and leak sink names and whether each was used.
#'   * `states`: what `.attach_page_state()` and `.strip_internal_nodes()`
#'     read (`indexability_df`, `status_df`, `noindex_urls`,
#'     `robots_blocked_urls`, `status_dead_urls`, `robots_blocked_action`).
#'   * `folding`: how a URL gets its page here, for `.fold_prior_urls()`, and
#'     the pages that have left the crawl (`leaving`).
#'   * `audit`: the arguments of [new_transition_audit()] known by now.
#'   * `config` and `preset`: the settings that object records.
#' @keywords internal
#' @noRd
.pagerank_prepare <- function(inputs, shared = NULL) {
  prior_rules <- inputs$prior_rules
  # Every setting is a setting of the graph, but for these. A new one that is
  # not named here has to become an argument of .prepare_graph(), or it stops.
  of_the_run <- c("prior_df", "prior_rules", "damping", "preset")
  graph_args <- inputs[setdiff(names(inputs), of_the_run)]
  # The one way a prior changes the graph: its unmatched pages become vertices.
  # Assigned as a list, so that no prior stays an argument with value NULL.
  graph_args["inject_urls"] <- list(
    if (prior_rules$inject_unmatched && .df_has_rows(inputs$prior_df)) {
      inputs$prior_df[["url"]]
    }
  )
  built <- .prepare_graph_once(graph_args, shared)

  # The synthetic waste and leak sinks never receive teleport. By default
  # (`exclude_waste = TRUE`) the collect-but-cannot-pass class
  # (noindex / robots-blocked / response-dead) is excluded from teleport too:
  # class members keep the authority that flows to them via inlinks but are no
  # longer paid the uniform teleport share for merely existing (PAGE-bcpacnfm).
  exclude_nodes <- .prior_exclude_nodes(
    sinks = .used_sinks(built$sinks),
    waste_class = if (isTRUE(prior_rules$exclude_waste)) {
      built$states[c("noindex_urls", "robots_blocked_urls", "status_dead_urls")]
    },
    vertices = built$graph$vertices_df[[built$graph$node_col]]
  )
  folded_prior_df <- .prepare_prior(
    prior_df = inputs$prior_df,
    prior_weight_col = prior_rules$weight_col,
    folding = built$folding,
    pages = built$inject_pages
  )
  list(
    graph = built$graph,
    prior = c(
      list(prior_df = folded_prior_df, exclude_nodes = exclude_nodes),
      prior_rules
    ),
    damping = inputs$damping,
    sinks = built$sinks,
    states = built$states,
    folding = built$folding,
    audit = built$audit,
    config = built$config,
    preset = inputs$preset
  )
}

#' Build the graph: every policy that decides its pages, links and weights.
#'
#' Runs the policies in their fixed order: placement, URL cleaning,
#' boilerplate, position, the composed redirect and canonical fold, scope,
#' response-dead classification, the edge policies (dedup, nofollow, the waste
#' and leak sinks) and the vertex set.
#'
#' The result depends on these arguments and nothing else, which is what lets
#' `.prepare_graph_once()` share it: a new setting that changes the graph
#' becomes an argument here.
#'
#' @param fold_rules,link_weights Every setting, as plain lists: see
#'   `.resolve_fold_rules()` and `.resolve_link_weights()`.
#' @param inject_urls URLs whose pages join the graph without a link of their
#'   own when it does not have them yet, or `NULL`.
#' @param also_crawled URLs of pages that count as crawled for the rule
#'   `out_of_scope`, although no link touches them. `simulate_changes()` names
#'   the pages of the crawl here, since a change can take the last link of one,
#'   and the pages that its redirects lead to.
#' @param every_rule Whether each redirect and canonical counts, however it
#'   spells its page: see `.other_spelling_rules()`. `simulate_changes()` has
#'   settled that for the crawl, before the change.
#' @return The `graph`, `sinks`, `states`, `audit` and `config` of
#'   `.pagerank_prepare()`, `folding`, what `.fold_prior_urls()` needs to find
#'   a URL's page here, and `inject_pages`, the page of each of `inject_urls`.
#' @keywords internal
#' @noRd
.prepare_graph <- function(
  edge_list_df,
  redirects_df,
  canonicals_df,
  clean_urls,
  rurl_params,
  self_loops,
  drop_isolates_flag,
  reverse,
  weight_col,
  link_weights,
  duplicate_edge_policy,
  nofollow_col,
  nofollow_action,
  indexability_df,
  status_df,
  robots_blocked_action,
  fold_rules,
  keep_domains,
  exclude_domains,
  keep_hosts,
  exclude_hosts,
  inject_urls,
  also_crawled = NULL,
  every_rule = FALSE
) {
  if (!is.null(weight_col)) {
    edge_list_df[[weight_col]] <- .plain_number(edge_list_df[[weight_col]])
  }

  # --- 0. Placement: region filter + region weighting -----------------------
  # Runs before URL cleaning so the rest of the pipeline sees a plain weighted
  # edge list and knows nothing about page regions. `placement_weights` builds
  # a synthetic weight column and hands it back as `weight_col`; see
  # .pr_apply_placement() in R/placement.R.
  .placement <- .pr_apply_placement(
    edge_list_df = edge_list_df,
    placement_col = link_weights$placement_col,
    accepted_placements = link_weights$accepted_placements,
    placement_weights = link_weights$placement_weights,
    weight_col = weight_col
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
    clean_urls = clean_urls,
    rurl_params = rurl_params,
    keep_domains = keep_domains,
    exclude_domains = exclude_domains,
    keep_hosts = keep_hosts,
    exclude_hosts = exclude_hosts,
    status_df = status_df,
    indexability_df = indexability_df,
    every_rule = every_rule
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
    container_col = link_weights$container_col,
    boilerplate_threshold = link_weights$boilerplate_threshold,
    min_container_pages = link_weights$min_container_pages,
    boilerplate_weight = link_weights$boilerplate_weight,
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
    position_col = link_weights$position_col,
    source_page = edge_list_df[["from"]],
    position_transform = link_weights$position_transform,
    position_exponent = link_weights$position_exponent,
    position_floor = link_weights$position_floor,
    weight_col = weight_col
  )
  current_edge_list <- .position$edge_list_df
  weight_col <- .position$weight_col

  # --- 2. Redirect + canonical resolution (one composed fold map) ---
  # Build and apply the single composed fold map (redirects + canonicals),
  # handling out-of-scope-fold policy and fold-target collision detection. See
  # .resolve_fold_and_apply. `.fold$fold_map` remains the source of truth for
  # TIPR prior folding (.fold_prior_urls). The leak sink is a synthetic node,
  # distinct from the nofollow sink, that later absorbs equity flowing into
  # out-of-scope-folded sources under `out_of_scope = "leak"`.
  leak_sink_name <- .leak_sink
  .fold <- .resolve_fold_and_apply(
    edge_list_df = current_edge_list,
    redirects_df = .prep$redirects_df,
    canonicals_df = .prep$canonicals_df,
    fold_rules = fold_rules,
    indexability_df = indexability_df,
    naming = .prep$naming,
    also_crawled = .name_pages(also_crawled, .prep$naming)$page
  )
  used_leak_sink <- .fold$used_leak_sink

  # --- 2.5-2.7. Scope the post-fold namespace ---
  # See .pagerank_scope: applies domain/host filtering (AFTER the fold),
  # snapshots the full vertex universe BEFORE NA rows are stripped (so
  # drop_isolates_flag = FALSE can keep partial-row nodes as isolates), and
  # drops out-of-scope-folded sources with their own links. The links into them
  # go to the leak sink after dedup, and so does its self-loop, so that
  # self_loops = "drop" cannot strip it.
  node_col_name <- "node_name"
  .scoped <- .pagerank_scope(
    edge_list_df = .fold$edge_list_df,
    sf_prefold_nodes = .prep$sf_prefold_nodes,
    filters = .prep$filters,
    readable_urls = if (.has_url_filters(.prep$filters)) {
      .readable_urls(.prep$urls, .fold$fold, .prep$naming$profile)
    },
    reverse = reverse,
    naming = .prep$naming,
    leak_sources = .fold$leak_sources
  )
  current_edge_list <- .scoped$edge_list_df
  all_vertex_universe <- .scoped$all_vertex_universe

  # The pages of inject_urls join the graph (opt-in). They get the same state
  # and links to the sink as any other page, so they have to be known here.
  folding <- list(
    naming = .prep$naming, fold_map = .fold$fold_map,
    leaving = .fold$leak_sources
  )
  inject_pages <- if (!is.null(inject_urls)) {
    .fold_prior_urls(inject_urls, folding)
  }
  # A page that has left the crawl does not come back.
  joining <- setdiff(inject_pages, c(.fold$leak_sources, NA))
  all_pages <- union(all_vertex_universe, joining)

  # Response-dead pages (HTTP 4xx/5xx) among the surviving vertices. Classified
  # against the post-fold universe so URLs folded away by a redirect/canonical
  # are not counted. Surfaced in the transition audit; see
  # .classify_status_dead.
  status_dead_urls <- .classify_status_dead(
    status_df = status_df,
    vertex_universe = all_pages,
    naming = .prep$naming
  )

  # --- 3. Edge policies: dedup, waste-sink routing, leak sink ---
  # See .pagerank_apply_edge_policies: dedups per duplicate_edge_policy,
  # sends the links into leaving pages to the leak sink, evaporates real
  # nofollow edges per nofollow_action, routes the whole "collects PR but cannot
  # pass it" class (noindex, robots-blocked, 4xx/5xx) through the shared waste
  # sink -- exactly one member -> sink edge each -- and adds the leak-sink
  # self-loop. All after dedup so self_loops = "drop" cannot strip the synthetic
  # rows.
  waste_sink_name <- "__pr_waste_sink__"
  .edges <- .pagerank_apply_edge_policies(
    edge_list_df = current_edge_list,
    duplicate_edge_policy = duplicate_edge_policy,
    self_loops = self_loops,
    weight_col = weight_col,
    indexability_df = indexability_df,
    naming = .prep$naming,
    status_dead_urls = status_dead_urls,
    nofollow_col = nofollow_col,
    all_vertex_universe = if (drop_isolates_flag) joining else all_pages,
    nofollow_action = nofollow_action,
    waste_sink_name = waste_sink_name,
    used_leak_sink = used_leak_sink,
    leak_sources = .fold$leak_sources,
    leak_sink_name = leak_sink_name,
    reverse = reverse
  )
  current_edge_list <- .edges$edge_list_df

  # --- 4. Handle isolates + inject unmatched prior URLs (opt-in) ---
  # See .build_vertex_set: with drop_isolates_flag = TRUE only nodes on a
  # complete edge survive; otherwise the full known universe (including
  # synthetic sink / robots self-loop nodes) is kept, and the pages of
  # inject_urls join as isolates when they are no vertex yet.
  sinks <- list(
    waste = waste_sink_name,
    used_waste = .edges$used_waste_sink,
    leak = leak_sink_name,
    used_leak = used_leak_sink
  )
  vertices_df <- .build_vertex_set(
    edge_list_df = current_edge_list,
    all_vertex_universe = all_vertex_universe,
    drop_isolates_flag = drop_isolates_flag,
    inject_pages = joining,
    node_col_name = node_col_name,
    sinks = .used_sinks(sinks)
  )
  # So compute_pagerank() knows that pagerank() reads its result.
  attr(current_edge_list, "prepared") <- TRUE

  list(
    graph = list(
      edge_list_df = current_edge_list,
      vertices_df = vertices_df,
      node_col = node_col_name,
      from_col = "from",
      to_col = "to",
      weight_col = .edges$effective_weight_col,
      reverse = reverse
    ),
    folding = folding,
    inject_pages = inject_pages,
    sinks = sinks,
    states = list(
      indexability_df = indexability_df,
      status_df = status_df,
      noindex_urls = .edges$noindex_urls,
      robots_blocked_urls = .edges$robots_blocked_urls,
      status_dead_urls = status_dead_urls,
      robots_blocked_action = robots_blocked_action
    ),
    audit = c(
      list(
        n_input_rows = .prep$n_input_rows,
        duplicate_edge_policy = duplicate_edge_policy,
        n_robots_blocked = length(.edges$robots_blocked_urls),
        n_status_dead = length(status_dead_urls)
      ),
      .edges$counts,
      .audit_folds(.fold, fold_rules$out_of_scope)
    ),
    config = list(
      placement = .placement$provenance,
      boilerplate = .boilerplate$provenance,
      position = .position$provenance,
      self_loops = self_loops,
      drop_isolates_flag = drop_isolates_flag,
      reverse = reverse,
      weight_col = weight_col,
      effective_weight_col = .edges$effective_weight_col,
      duplicate_edge_policy = duplicate_edge_policy,
      nofollow_col = nofollow_col,
      nofollow_action = nofollow_action,
      robots_blocked_action = robots_blocked_action,
      has_redirects = isTRUE(.fold$audit_has_redirects),
      has_canonicals = isTRUE(.fold$audit_has_canonicals),
      has_indexability = .df_has_rows(indexability_df),
      has_status = .df_has_rows(status_df)
    )
  )
}
