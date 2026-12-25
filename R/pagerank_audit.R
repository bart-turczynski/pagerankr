#' Remove synthetic / hidden nodes from results, measuring their mass first.
#'
#' The stationary vector spans EVERY node (it sums to 1 by construction),
#' including the shared waste sink, the leak sink, and any robots-blocked nodes
#' the caller asked to vanish. This measures the mass each carried away —
#' evaporated (waste sink), leaked (leak sink), and hidden (the own mass of
#' robots-blocked nodes under `robots_blocked_action = "vanish"`; their
#' pass-through already routed to the waste sink) — then drops those rows so the
#' visible result carries only real, reported pages.
#'
#' @return A list with the trimmed `pagerank_results` and the `mass_evaporated`
#'   / `mass_leaked` / `mass_hidden` scalars.
#' @keywords internal
#' @noRd
.strip_internal_nodes <- function(
  pagerank_results,
  used_waste_sink,
  waste_sink_name,
  used_leak_sink,
  leak_sink_name,
  robots_blocked_action,
  robots_blocked_urls
) {
  mass_evaporated <- 0
  mass_leaked <- 0
  mass_hidden <- 0
  if (nrow(pagerank_results) > 0) {
    pr_node_col <- names(pagerank_results)[1]
    pr_value_col <- names(pagerank_results)[2]

    if (used_waste_sink) {
      sink_mask <- pagerank_results[[pr_node_col]] == waste_sink_name
      mass_evaporated <- sum(
        pagerank_results[[pr_value_col]][sink_mask],
        na.rm = TRUE
      )
      pagerank_results <- pagerank_results[!sink_mask, , drop = FALSE]
    }

    if (used_leak_sink) {
      leak_sink_mask <- pagerank_results[[pr_node_col]] == leak_sink_name
      mass_leaked <- sum(
        pagerank_results[[pr_value_col]][leak_sink_mask],
        na.rm = TRUE
      )
      pagerank_results <- pagerank_results[!leak_sink_mask, , drop = FALSE]
    }

    if (robots_blocked_action == "vanish" && length(robots_blocked_urls) > 0) {
      hidden_mask <- pagerank_results[[pr_node_col]] %in% robots_blocked_urls
      mass_hidden <- sum(
        pagerank_results[[pr_value_col]][hidden_mask],
        na.rm = TRUE
      )
      pagerank_results <- pagerank_results[!hidden_mask, , drop = FALSE]
    }

    row.names(pagerank_results) <- NULL
  }
  list(
    pagerank_results = pagerank_results,
    mass_evaporated = mass_evaporated,
    mass_leaked = mass_leaked,
    mass_hidden = mass_hidden
  )
}

#' Build the transition_audit object attached to a pagerank() result.
#'
#' Adds what only the solution shows to the counts the preparation took.
#' @param results The scores to report, internal nodes removed.
#' @param mass The masses from `.strip_internal_nodes()`.
#' @param prepared From `.pagerank_prepare()`.
#' @return A `transition_audit` object.
#' @keywords internal
#' @noRd
.build_transition_audit <- function(results, mass, prepared) {
  total <- if (nrow(results) > 0 && ncol(results) >= 2) {
    sum(results[[2]], na.rm = TRUE)
  } else {
    NA_real_
  }
  solved <- c(
    list(
      n_vertices = nrow(results),
      n_prior_unmatched = .count_unmatched_prior(prepared),
      pagerank_total = total,
      mass_reported = total
    ),
    .count_scored_links(prepared),
    mass[c("mass_evaporated", "mass_leaked", "mass_hidden")]
  )
  config <- .transition_audit_config(prepared)
  do.call(
    new_transition_audit, c(prepared$audit, solved, list(config = config)),
    quote = TRUE
  )
}

#' The folds onto pages that were not crawled, for the transition_audit.
#' @param fold From `.resolve_fold_and_apply()`.
#' @param out_of_scope The rule for such folds.
#' @return Five arguments of [new_transition_audit()].
#' @keywords internal
#' @noRd
.audit_folds <- function(fold, out_of_scope) {
  n <- length(fold$audit_oos_sources)
  list(
    out_of_scope_fold = out_of_scope,
    n_out_of_scope_folds = n,
    # TRUE when these folds were made, or led to the leak sink.
    out_of_scope_folds_applied = out_of_scope %in% c("relabel", "leak"),
    out_of_scope_fold_list = if (n > 0) {
      data.frame(
        source = fold$audit_oos_sources,
        target = fold$audit_oos_targets,
        signal = fold$audit_oos_signals
      )
    },
    fold_collisions = fold$audit_collisions_df
  )
}

#' Count the scored links, and those with a usable weight.
#'
#' Both on the same links: those between pages. The rows to and from the sinks
#' are the package's own.
#' @inheritParams .build_transition_audit
#' @return Four arguments of [new_transition_audit()].
#' @keywords internal
#' @noRd
.count_scored_links <- function(prepared) {
  graph <- prepared$graph
  links <- graph$edge_list_df
  # A page can have the name of a sink that this graph does not use.
  sinks <- c(
    if (prepared$sinks$used_waste) prepared$sinks$waste,
    if (prepared$sinks$used_leak) prepared$sinks$leak
  )
  scored <- !(links[["from"]] %in% sinks | links[["to"]] %in% sinks)
  weighted <- !is.null(graph$weight_col) && graph$weight_col %in% names(links)
  n_edges_weighted <- 0L
  if (weighted) {
    w <- suppressWarnings(as.numeric(links[[graph$weight_col]][scored]))
    n_edges_weighted <- sum(is.finite(w) & w > 0)
  }
  list(
    n_edges = sum(scored),
    weighted = weighted, weight_col = if (weighted) graph$weight_col,
    n_edges_weighted = n_edges_weighted
  )
}

#' Count the authority-prior pages that are no vertex.
#' @return The number, or `NA` without a prior or a vertex set.
#' @keywords internal
#' @noRd
.count_unmatched_prior <- function(prepared) {
  prior_df <- prepared$prior$prior_df
  vertices_df <- prepared$graph$vertices_df
  if (is.null(prior_df) || is.null(vertices_df)) {
    return(NA_integer_)
  }
  pages <- unique(stats::na.omit(prior_df[["url"]]))
  length(setdiff(pages, vertices_df[[prepared$graph$node_col]]))
}

#' The settings of a run, as the `config` of its transition_audit.
#' @inheritParams .build_transition_audit
#' @keywords internal
#' @noRd
.transition_audit_config <- function(prepared) {
  prior <- prepared$prior
  c(
    list(preset = .pr_preset_label(prepared$preset)),
    prepared$config,
    list(
      prior_uniform_share = prior$uniform_share,
      prior_transform = prior$transform,
      prior_inject_unmatched = prior$inject_unmatched,
      prior_exclude_waste = isTRUE(prior$exclude_waste),
      has_prior = !is.null(prior$prior_df)
    )
  )[.audit_config_fields]
}

# The fields of `config`, in the order they are shown.
.audit_config_fields <- c(
  "preset", "placement", "boilerplate", "position", "self_loops",
  "drop_isolates_flag", "reverse", "weight_col", "effective_weight_col",
  "duplicate_edge_policy", "nofollow_col", "nofollow_action",
  "robots_blocked_action", "prior_uniform_share", "prior_transform",
  "prior_inject_unmatched", "prior_exclude_waste", "has_redirects",
  "has_canonicals", "has_indexability", "has_status", "has_prior"
)
