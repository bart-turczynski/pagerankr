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
#' @param pagerank_results The scores of every node, or of those that `vids`
#'   selects.
#' @param all_scores The score of every node, named.
#' @param sinks,states From `.prepare_graph()`.
#' @return A list with the trimmed `pagerank_results` and the masses, which
#'   don't depend on `vids`: `mass_reported` (on visible pages),
#'   `mass_evaporated`, `mass_leaked` and `mass_hidden`.
#' @keywords internal
#' @noRd
.strip_internal_nodes <- function(pagerank_results, all_scores, sinks,
                                  states) {
  parts <- list(
    mass_evaporated = if (sinks$used_waste) sinks$waste,
    mass_leaked = if (sinks$used_leak) sinks$leak,
    mass_hidden = if (states$robots_blocked_action == "vanish") {
      states$robots_blocked_urls
    }
  )
  mass <- lapply(parts, function(nodes) {
    sum(all_scores[names(all_scores) %in% nodes])
  })
  internal <- unlist(parts, use.names = FALSE)
  visible <- !(names(all_scores) %in% internal)
  mass$mass_reported <- if (any(visible)) sum(all_scores[visible]) else NA_real_

  keep <- !(pagerank_results[[1L]] %in% internal)
  pagerank_results <- pagerank_results[keep, , drop = FALSE]
  row.names(pagerank_results) <- NULL
  c(list(pagerank_results = pagerank_results), mass)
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
      pagerank_total = total
    ),
    .count_scored_links(prepared),
    mass[c("mass_reported", "mass_evaporated", "mass_leaked", "mass_hidden")]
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
  sinks <- .used_sinks(prepared$sinks)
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
