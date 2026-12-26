#' Build and apply the composed redirect + canonical fold map.
#'
#' Composes the single fold map from both signals (empty when neither is
#' supplied; the plain redirect map when canonicals are absent), records which
#' signal materially folded an edge, classifies out-of-scope folds (targets that
#' are not crawled nodes) and applies the `out_of_scope` policy (see
#' `.classify_oos_folds()`), runs fold-target collision detection, then applies
#' the map to the edge endpoints. `fold_map` (after any keep/leak dropping)
#' remains the source of truth for TIPR prior folding.
#'
#' @param also_crawled Pages that count as crawled although no link of
#'   `edge_list_df` touches them. See `.prepare_graph()`.
#' @return A list with the folded `edge_list_df`, the applied `fold_map`, the
#'   `fold` it comes from (see `.compose_fold_map()`; its `signal` has only the
#'   applied folds), the `audit_has_redirects` / `audit_has_canonicals` flags,
#'   the out-of-scope `audit_oos_sources` / `_targets` / `_signals`,
#'   `audit_collisions_df`, and `leak_sources` / `used_leak_sink`.
#' @keywords internal
#' @noRd
.resolve_fold_and_apply <- function(
  edge_list_df,
  redirects_df,
  canonicals_df,
  fold_rules,
  indexability_df,
  naming,
  also_crawled = character(0)
) {
  has_redirects <- .df_has_rows(redirects_df)
  has_canonicals <- .df_has_rows(canonicals_df)

  out <- .fold_result_skeleton(edge_list_df)
  if (!has_redirects && !has_canonicals) {
    return(out)
  }

  fold <- .compose_fold_map(
    redirects_df = if (has_redirects) redirects_df else NULL,
    canonicals_df = if (has_canonicals) canonicals_df else NULL,
    rules = fold_rules
  )
  fold_map <- fold$map
  out$fold_map <- fold_map
  out$fold <- fold

  # Classify out-of-scope folds, detect collisions, and apply the composed map
  # to the edges (see .apply_composed_fold; skipped when the map is empty).
  if (length(fold_map) > 0) {
    out <- .apply_composed_fold(
      out = out,
      fold = fold,
      edge_list_df = edge_list_df,
      fold_rules = fold_rules,
      indexability_df = indexability_df,
      naming = naming,
      also_crawled = also_crawled
    )
    # Folds that `out_of_scope` left undone lead nowhere.
    out$fold$signal <- fold$signal[names(fold_map) %in% names(out$fold_map)]
    ends <- c(as.character(edge_list_df$from), as.character(edge_list_df$to))
    # A leak also moves an endpoint, to the sink. Count every signal
    # followed, including the second signal of a mixed chain.
    used <- if (length(out$leak_sources)) fold else out$fold
    moved <- .hops_taken(used, ends)$signal
    out$audit_has_redirects <- "redirect" %in% moved
    out$audit_has_canonicals <- "canonical" %in% moved
  }
  out
}

#' Empty fold-resolution result skeleton.
#'
#' The default result returned when no redirects/canonicals apply, and the base
#' object that .resolve_fold_and_apply mutates. `edge_list_df` starts as the
#' unmodified input.
#' @keywords internal
#' @noRd
.fold_result_skeleton <- function(edge_list_df) {
  list(
    edge_list_df = edge_list_df,
    fold_map = character(0),
    fold = NULL,
    audit_has_redirects = FALSE,
    audit_has_canonicals = FALSE,
    audit_oos_sources = character(0),
    audit_oos_targets = character(0),
    audit_oos_signals = character(0),
    audit_collisions_df = NULL,
    leak_sources = character(0),
    used_leak_sink = FALSE
  )
}

#' Classify out-of-scope folds, detect collisions, and apply the fold map.
#'
#' Runs on a non-empty composed fold map: captures the pre-fold crawled node
#' set, applies the out_of_scope policy (via .classify_oos_folds), and --
#' when a non-empty map survives -- records fold-target collisions and relabels
#' the edge endpoints through the map. Mutates and returns `out`.
#' @keywords internal
#' @noRd
.apply_composed_fold <- function(
  out,
  fold,
  edge_list_df,
  fold_rules,
  indexability_df,
  naming,
  also_crawled = character(0)
) {
  # Pre-fold crawled node set: unique, non-NA edge endpoints captured
  # IMMEDIATELY BEFORE the fold is applied. Indexability URLs are NOT part of
  # scope -- the crawled set is edge endpoints only.
  prefold_nodes <- unique(stats::na.omit(c(
    as.character(edge_list_df[["from"]]),
    as.character(edge_list_df[["to"]])
  )))

  # Classify out-of-scope entries (fold targets that are not crawled nodes)
  # and apply the out_of_scope policy. See .classify_oos_folds.
  crawled <- union(prefold_nodes, also_crawled)
  .oos <- .classify_oos_folds(fold, crawled, fold_rules)
  fold_map <- .oos$fold_map
  out$audit_oos_sources <- .oos$oos_sources
  out$audit_oos_targets <- .oos$oos_targets
  out$audit_oos_signals <- .oos$oos_signals
  out$leak_sources <- .oos$leak_sources
  out$used_leak_sink <- .oos$used_leak_sink
  if (identical(fold_rules$out_of_scope, "relabel")) {
    .note_uncrawled_canonicals(.oos, prefold_nodes)
  }

  if (length(fold_map) > 0) {
    out$audit_collisions_df <- .detect_fold_collisions(
      fold_map = fold_map,
      edge_list_df = edge_list_df,
      prefold_nodes = prefold_nodes,
      indexability_df = indexability_df,
      naming = naming
    )

    edge_list_df <- .apply_map_to_edges(edge_list_df, fold_map)
  }

  out$edge_list_df <- edge_list_df
  out$fold_map <- fold_map
  out
}

#' Classify out-of-scope fold entries and apply the out_of_scope policy.
#'
#' An out-of-scope entry is a fold-map `source -> target` whose target is not a
#' crawled page (folding it invents a phantom vertex). `relabel` (default) keeps
#' the full map. `keep` undoes the step that leaves the crawl: the source folds
#' onto the last crawled page on its way, see `.last_crawled()`, or stays as
#' crawled. `leak` drops the entries and records the sources, so the caller can
#' route them onto the leak sink.
#'
#' @param fold From `.compose_fold_map()`.
#' @param crawled The pages that count as crawled.
#' @param rules Every rule, from `.resolve_fold_rules()`.
#' @return A list with the (possibly trimmed) `fold_map`, the out-of-scope
#'   `oos_sources` / `oos_targets` / `oos_signals`, and `leak_sources` /
#'   `used_leak_sink`. Under `keep`, the sources are the pages that stay.
#' @keywords internal
#' @noRd
.classify_oos_folds <- function(fold, crawled, rules) {
  oos_mask <- !(unname(fold$map) %in% crawled)
  out <- list(
    fold_map = fold$map,
    oos_sources = character(0),
    oos_targets = character(0),
    oos_signals = character(0),
    leak_sources = character(0),
    used_leak_sink = FALSE
  )
  if (!any(oos_mask)) {
    return(out)
  }
  if (rules$out_of_scope == "keep") {
    out$fold_map <- .keep_in_crawl(fold, crawled, rules$loops)
    oos_mask <- oos_mask & !(names(fold$map) %in% names(out$fold_map))
  }
  out$oos_sources <- names(fold$map)[oos_mask]
  out$oos_targets <- unname(fold$map)[oos_mask]
  out$oos_signals <- unname(fold$signal)[oos_mask]
  if (rules$out_of_scope == "leak") {
    out$fold_map <- fold$map[!oos_mask]
    out$leak_sources <- out$oos_sources
    out$used_leak_sink <- TRUE
  }
  out
}

#' The fold map without the steps that leave the crawl.
#'
#' A page whose way ends outside folds onto the last crawled page on it. That
#' page can have a signal of its own that the way passed by, such as a redirect
#' on a page in the middle of a chain of canonicals. Then the fold goes on
#' there.
#' @inheritParams .classify_oos_folds
#' @param loops The rule for a loop that this closes.
#' @return A map as in `.compose_fold_map()`, in the same order.
#' @keywords internal
#' @noRd
.keep_in_crawl <- function(fold, crawled, loops) {
  leaves <- !(unname(fold$map) %in% crawled)
  end <- unname(fold$map)
  end[leaves] <- .last_crawled(fold, names(fold$map)[leaves], crawled)
  moves <- end != names(fold$map)
  hops <- .settle_loops(names(fold$map)[moves], end[moves], loops)
  end <- .follow_hops(hops)$page
  end <- end[intersect(names(fold$map), names(end))]
  end[end != names(end)]
}

#' The last crawled page on the way of each page.
#' @param fold From `.compose_fold_map()`.
#' @param pages The pages that set out.
#' @return For each page, the last page of `crawled` that its way leads to, or
#'   the page itself when it leads to none.
#' @keywords internal
#' @noRd
.last_crawled <- function(fold, pages, crawled) {
  way <- .way_of(fold, pages)
  # `last` and `after` cover one hop at first, and twice as many each round.
  last <- ifelse(way$hops$to %in% crawled, way$hops$to, NA_character_)
  after <- way$after
  for (round in seq_len(ceiling(log2(length(after) + 1)))) {
    if (all(is.na(after))) break
    further <- last[after]
    last <- ifelse(is.na(further), last, further)
    after <- after[after]
  }
  found <- last[way$first]
  ifelse(is.na(found), pages, found)
}

#' Detect fold-target collisions and warn (SF-scope / PAGE-rjrduvmy).
#'
#' Computed on the PRE-fold edge endpoints (`edge_list_df`), using the fold map
#' exactly as it will be applied. A fold entry `source -> target` COLLIDES when
#' the relabel silently merges the crawled source's node with a node that
#' already carries genuine, INDEPENDENT inbound links to `target`, inflating its
#' PageRank invisibly:
#'   (1) `target` is a pure link-target -- it appears ONLY as a `to`, never as a
#'       `from`, AND is NOT a known crawled URL (absent from the crawl table
#'       `indexability_df`). This second clause separates the harmful case (an
#'       UNCRAWLED canonical/redirect target, e.g. a production URL a staged
#'       page folds onto) from a benign fold onto a genuinely crawled LEAF
#'       page (a real 200 page that simply has no outlinks -- it appears only
#'       as a `to` too, but IS in the crawl table, so it is not flagged); AND
#'   (2) `target` is independently referenced -- it is the `to` of >=1 edge
#'       whose `from` is NOT itself a source folding onto `target`; AND
#'   (3) >=1 source folding onto `target` is an actual pre-fold edge endpoint,
#'       so the relabel genuinely merges a crawled node onto it.
#' A normal redirect/canonical onto a genuinely crawled target (a `from`, or a
#' leaf listed in `indexability_df`) is NOT flagged -- correct merge.
#'
#' b2 fallback: this diagnostic REQUIRES crawl-URL knowledge. Without
#' `indexability_df` there is no way to tell a crawled leaf page from an
#' uncrawled fold target (they are identical in the edge list), so detection is
#' skipped entirely and the function returns NULL.
#'
#' @return A data frame of colliding targets (`target`, `n_independent_refs`,
#'   `source`) and emits a `warning()`, or `NULL` when there are none / the
#'   diagnostic is unavailable.
#' @keywords internal
#' @noRd
.detect_fold_collisions <- function(
  fold_map,
  edge_list_df,
  prefold_nodes,
  indexability_df,
  naming
) {
  have_crawl_urls <- !is.null(indexability_df) && nrow(indexability_df) > 0
  if (!have_crawl_urls) {
    return(NULL)
  }

  # Known crawled URLs, canonicalized into the SAME namespace as the edges /
  # fold targets.
  crawl_urls <- unique(.name_pages(indexability_df[["url"]], naming)$page)

  prefold_from <- as.character(edge_list_df[["from"]])
  prefold_to <- as.character(edge_list_df[["to"]])

  # Scan fold targets for silent merges (see .collect_fold_collisions).
  coll <- .collect_fold_collisions(
    fold_map = fold_map,
    prefold_from = prefold_from,
    prefold_to = prefold_to,
    prefold_nodes = prefold_nodes,
    crawl_urls = crawl_urls
  )

  if (length(coll$targets) == 0) {
    return(NULL)
  }

  warning(
    "Fold-target collision: canonical/redirect folding relabeled ",
    "crawled page(s) onto uncrawled URL(s) that are ALSO ",
    "independently linked, silently merging their inbound link equity ",
    "and inflating PageRank: ",
    paste0("`", coll$targets, "`", collapse = ", "),
    ". Inspect `attr(result, \"transition_audit\")$fold$collisions`.",
    call. = FALSE
  )
  data.frame(
    target = coll$targets,
    n_independent_refs = coll$nrefs,
    source = coll$sources
  )
}

#' Scan fold targets for silent inbound-equity merges.
#'
#' A collision is an out-of-crawl fold target (never a `from`, not a crawled
#' URL) that at least one real crawled source folds onto AND that is also
#' independently linked from a page outside that source set. Returns parallel
#' `targets` / `nrefs` / `sources` vectors (empty when there are none).
#' @keywords internal
#' @noRd
.collect_fold_collisions <- function(
  fold_map,
  prefold_from,
  prefold_to,
  prefold_nodes,
  crawl_urls
) {
  fold_sources <- names(fold_map)
  fold_targets <- unname(fold_map)
  is_real <- fold_sources %in% prefold_nodes

  # Candidate targets: pure link-targets (never a `from`) that are ALSO not
  # known crawled URLs. A merge only happens if >=1 folding source is a real
  # crawled node.
  targets <- unique(fold_targets)
  targets <- targets[
    targets %in% fold_targets[is_real] &
      !(targets %in% prefold_from) &
      !(targets %in% crawl_urls)
  ]

  # Independent inbound references: edges to a target from a page that does not
  # itself fold onto that target.
  target_id <- match(prefold_to, targets)
  own_target_id <- match(fold_targets, targets)[
    match(prefold_from, fold_sources)
  ]
  is_own <- !is.na(own_target_id) & own_target_id == target_id
  nrefs <- tabulate(target_id[!is_own], nbins = length(targets))

  hit <- nrefs > 0L
  sources <- split(
    fold_sources[is_real],
    factor(match(fold_targets[is_real], targets), levels = which(hit))
  )
  list(
    targets = targets[hit],
    nrefs = nrefs[hit],
    sources = vapply(sources, toString, "", USE.NAMES = FALSE)
  )
}

#' Take out-of-scope-folded sources out of the graph.
#'
#' Under `out_of_scope = "leak"`, a crawled page whose canonical/redirect
#' folds OUT of scope is treated like an external redirect. The walk still
#' enters it, but its own links are dropped, and it leaves the vertex universe
#' (it must not linger as an isolate). The links into it keep its name for now:
#' `.route_leak_links()` turns them to the leak sink once repeated links are
#' merged, so that links to two leaving pages stay two links.
#'
#' @param leak_sources The leaving pages. Without any, nothing changes.
#' @param reverse The walk follows links backward: it leaves a page through
#'   the `to` column.
#' @return A list with the mutated `edge_list_df` and `all_vertex_universe`.
#' @keywords internal
#' @noRd
.drop_leak_sources <- function(
  edge_list_df,
  all_vertex_universe,
  leak_sources,
  reverse
) {
  out_of <- if (reverse) "to" else "from"
  if (length(leak_sources) > 0 && nrow(edge_list_df) > 0) {
    leaving <- edge_list_df[[out_of]] %in% leak_sources
    edge_list_df <- edge_list_df[!leaving, , drop = FALSE]
  }
  list(
    edge_list_df = edge_list_df,
    all_vertex_universe = setdiff(all_vertex_universe, leak_sources)
  )
}

#' Turn the links into leaving pages to the leak sink.
#'
#' What such a link passes on reaches the sink and is counted as leaked mass.
#' @inheritParams .drop_leak_sources
#' @param reverse The walk enters a page through the `from` column.
#' @return The mutated `edge_list_df`.
#' @keywords internal
#' @noRd
.route_leak_links <- function(
  edge_list_df,
  leak_sources,
  leak_sink_name,
  reverse
) {
  if (length(leak_sources) == 0 || nrow(edge_list_df) == 0) {
    return(edge_list_df)
  }
  into <- if (reverse) "from" else "to"
  # With URL cleaning off, a factor may lack the synthetic sink level.
  destinations <- as.character(edge_list_df[[into]])
  destinations[destinations %in% leak_sources] <- leak_sink_name
  edge_list_df[[into]] <- destinations
  edge_list_df
}
