#' Apply pagerank() edge policies to the scoped edge list.
#'
#' Dedups per `duplicate_edge_policy`, sends the links into leaving pages to the
#' leak sink, evaporates real nofollowed edges per
#' `nofollow_action`, routes the whole "collects PageRank but cannot pass it"
#' class (noindex, robots-blocked, 4xx/5xx) through the shared waste sink via a
#' single member -> sink edge each, adds one absorbing sink self-loop when the
#' sink was used, and adds the leak-sink self-loop. All mutations happen after
#' dedup so `self_loops = "drop"` cannot strip the synthetic rows. Returns the
#' mutated edge list plus the dedup / class audit and column metadata.
#' @keywords internal
#' @noRd
.pagerank_apply_edge_policies <- function(
  edge_list_df,
  duplicate_edge_policy,
  self_loops,
  weight_col,
  indexability_df,
  naming,
  status_dead_urls,
  nofollow_col,
  all_vertex_universe,
  nofollow_action,
  waste_sink_name,
  used_leak_sink,
  leak_sources,
  leak_sink_name,
  reverse
) {
  links <- edge_list_df
  dup <- .apply_duplicate_policy_audited(
    edge_list_df = edge_list_df,
    duplicate_edge_policy = duplicate_edge_policy,
    self_loops = self_loops,
    weight_col = weight_col,
    # Kept nofollow links are followed like any other.
    nofollow_col = if (nofollow_action != "keep") nofollow_col
  )
  edge_list_df <- .route_leak_links(
    dup$edge_list_df, leak_sources, leak_sink_name, reverse
  )

  # Classify indexability directives (detection only; flow handled below).
  idx <- .classify_indexability(
    indexability_df = indexability_df,
    naming = naming
  )

  # Real rel=nofollow edges evaporate to (or drop before reaching) the shared
  # waste sink per nofollow_action; noindex is decoupled from this and routed
  # below with the rest of the class.
  nf <- .apply_nofollow(
    edge_list_df = edge_list_df,
    nofollow_col = nofollow_col,
    nofollow_action = nofollow_action,
    waste_sink_name = waste_sink_name
  )
  edge_list_df <- nf$edge_list_df

  # Route the whole class through the sink: strip each member's outedges and add
  # exactly one member -> sink edge (the "adds one" that stops a no-outlink 404
  # from dangling into teleport).
  class_urls <- unique(c(
    idx$noindex_urls,
    idx$robots_blocked_urls,
    status_dead_urls
  ))
  wc <- .route_waste_class(
    edge_list_df = edge_list_df,
    class_urls = class_urls,
    all_vertex_universe = all_vertex_universe,
    waste_sink_name = waste_sink_name
  )
  edge_list_df <- wc$edge_list_df

  # Exactly one absorbing sink self-loop if either channel used the sink.
  used_waste_sink <- isTRUE(nf$used_waste_sink) || isTRUE(wc$used_sink)
  if (used_waste_sink) {
    edge_list_df <- rbind(
      edge_list_df,
      .make_sink_rows(edge_list_df, waste_sink_name)
    )
  }

  edge_list_df <- .add_leak_sink_selfloop(
    edge_list_df = edge_list_df,
    used_leak_sink = used_leak_sink,
    leak_sink_name = leak_sink_name
  )
  if (!is.null(weight_col)) {
    attr(edge_list_df, "links_to_check") <- .links_to_check(
      links, weight_col, self_loops, class_urls,
      dropped = nofollow_action == "drop" & .nofollow_flag(links, nofollow_col)
    )
  }
  list(
    edge_list_df = edge_list_df,
    effective_weight_col = dup$effective_weight_col,
    counts = dup[c(
      "instance_count_col", "n_duplicate_instances", "duplicate_edges",
      "n_rows_na", "n_rows_duplicate", "n_self_loops"
    )],
    robots_blocked_urls = idx$robots_blocked_urls,
    noindex_urls = idx$noindex_urls,
    used_waste_sink = used_waste_sink
  )
}

#' The links whose weights `.prepare_graph_edges()` checks.
#'
#' The links of the crawl that are scored, before repeated ones are combined:
#' adding up can hide a missing or a negative weight. The links that
#' [pagerank()] adds, such as those to a sink, are not among them.
#' @param links The links as they came to `.pagerank_apply_edge_policies()`.
#' @param class_urls The pages whose own links don't count.
#' @param dropped Logical per link, whether it was left out as nofollow.
#'   Nothing without a nofollow column.
#' @return The rows of `links`, with the columns `from`, `to` and `weight_col`.
#' @keywords internal
#' @noRd
.links_to_check <- function(links, weight_col, self_loops, class_urls,
                            dropped) {
  from <- as.character(links[["from"]])
  to <- as.character(links[["to"]])
  scored <- !is.na(from) & !is.na(to) & !(from %in% class_urls)
  if (self_loops == "drop") scored <- scored & from != to
  if (length(dropped) > 0L) scored <- scored & !dropped
  links[scored, c("from", "to", weight_col), drop = FALSE]
}

#' Apply the duplicate-edge policy and collect its audit metadata.
#'
#' Dedups the edge list per `duplicate_edge_policy` (see
#' `.apply_duplicate_edge_policy`); under `"count_instances"` also records the
#' synthetic instance-count column, the effective weight column (the
#' instance-count column when no `weight_col` was supplied), the per-edge
#' duplicate audit rows, and the total duplicate-instance count. The audit
#' counts `from -> to` pairs, so a pair scored as one followed and one nofollow
#' edge is one edge there, with the instances and weights of both. Every row
#' that is no edge afterwards is counted under the reason it went.
#'
#' @param nofollow_col The nofollow column, or `NULL` when nofollow links are
#'   followed (`nofollow_action = "keep"`).
#' @return A list with `edge_list_df`, `instance_count_col`,
#'   `effective_weight_col`, `duplicate_edges`, `n_duplicate_instances`,
#'   `n_rows_na`, `n_self_loops` and `n_rows_duplicate`.
#' @keywords internal
#' @noRd
.apply_duplicate_policy_audited <- function(
  edge_list_df,
  duplicate_edge_policy,
  self_loops,
  weight_col,
  nofollow_col = NULL
) {
  n_rows <- nrow(edge_list_df)
  # As text, since a factor can have a missing value among its levels.
  from <- as.character(edge_list_df[["from"]])
  to <- as.character(edge_list_df[["to"]])
  no_page <- is.na(from) | is.na(to)
  n_self_loops <- if (self_loops == "drop") {
    sum(from == to, na.rm = TRUE)
  } else {
    0L
  }
  edge_list_df <- .apply_duplicate_edge_policy(
    edge_list_df = edge_list_df,
    policy = duplicate_edge_policy,
    self_loops = self_loops,
    weight_col = weight_col,
    nofollow_col = nofollow_col
  )
  n_edges <- nrow(edge_list_df)

  instance_count_col <- NULL
  effective_weight_col <- weight_col
  duplicate_edges <- NULL
  n_duplicate_instances <- 0L

  if (duplicate_edge_policy == "count_instances") {
    instance_count_col <- "__pr_instance_count__"
    if (is.null(weight_col)) {
      effective_weight_col <- instance_count_col
    }
    pairs_df <- .merge_pair_counts(
      edge_list_df, instance_count_col, effective_weight_col
    )
    n_edges <- nrow(pairs_df)
    duplicate_edges <- .duplicate_edge_audit_rows(
      edge_list_df = pairs_df,
      instance_count_col = instance_count_col,
      weight_col = effective_weight_col
    )
    if (is.data.frame(duplicate_edges) && nrow(duplicate_edges) > 0) {
      n_duplicate_instances <- sum(duplicate_edges$instance_count, na.rm = TRUE)
    }
  }

  list(
    edge_list_df = edge_list_df,
    instance_count_col = instance_count_col,
    effective_weight_col = effective_weight_col,
    duplicate_edges = duplicate_edges,
    n_duplicate_instances = n_duplicate_instances,
    n_rows_na = sum(no_page),
    n_self_loops = n_self_loops,
    n_rows_duplicate = n_rows - sum(no_page) - n_self_loops - n_edges
  )
}

#' Merge the followed and nofollow edges of a pair for the duplicate audit.
#' @return One row per `from -> to` pair, counts and weights added up.
#' @keywords internal
#' @noRd
.merge_pair_counts <- function(edge_list_df, count_col, weight_col) {
  if (nrow(edge_list_df) == 0) {
    return(edge_list_df)
  }
  pair <- .edge_pair_id(edge_list_df)
  twice <- pair %in% pair[duplicated(pair)]
  if (!any(twice)) {
    return(edge_list_df)
  }
  cols <- unique(c("from", "to", count_col, weight_col))
  edge_list_df <- edge_list_df[, cols, drop = FALSE]
  rbind(
    edge_list_df[!twice, , drop = FALSE],
    aggregate_edges(
      edge_list_df[twice, , drop = FALSE], self_loops = "keep"
    )[, cols, drop = FALSE]
  )
}

#' Build compact duplicate-edge audit rows for counted mode.
#' @keywords internal
#' @noRd
.duplicate_edge_audit_rows <- function(
  edge_list_df,
  instance_count_col,
  weight_col
) {
  if (
    is.null(instance_count_col) ||
      !(instance_count_col %in% names(edge_list_df)) ||
      nrow(edge_list_df) == 0
  ) {
    return(NULL)
  }

  instance_count <- suppressWarnings(
    as.integer(edge_list_df[[instance_count_col]])
  )
  duplicated_edges <- !is.na(instance_count) & instance_count > 1L
  if (!any(duplicated_edges)) {
    return(data.frame(
      from = character(0),
      to = character(0),
      instance_count = integer(0)
    ))
  }

  audit <- data.frame(
    from = as.character(edge_list_df[["from"]][duplicated_edges]),
    to = as.character(edge_list_df[["to"]][duplicated_edges]),
    instance_count = instance_count[duplicated_edges]
  )

  if (!is.null(weight_col) && weight_col %in% names(edge_list_df)) {
    audit[["effective_weight"]] <- suppressWarnings(
      as.numeric(edge_list_df[[weight_col]][duplicated_edges])
    )
  }

  audit
}

#' Apply nofollow handling to real rel=nofollow edges.
#'
#' Drops, evaporates (retargets onto the shared waste sink), or keeps nofollowed
#' edges per `nofollow_action`. The nofollow column is coerced to logical (0/1
#' numeric accepted); `NA` is treated as not-nofollow. The absorbing sink
#' self-loop is added once by the caller, so this only signals whether the sink
#' was used.
#'
#' @return A list with `edge_list_df` (mutated) and `used_waste_sink`
#'   (whether any edge was retargeted to the sink).
#' @keywords internal
#' @noRd
.apply_nofollow <- function(
  edge_list_df,
  nofollow_col,
  nofollow_action,
  waste_sink_name
) {
  used_waste_sink <- FALSE

  # No-op when there is no usable nofollow column.
  if (
    is.null(nofollow_col) ||
      !(nofollow_col %in% names(edge_list_df)) ||
      nrow(edge_list_df) == 0
  ) {
    return(list(edge_list_df = edge_list_df, used_waste_sink = FALSE))
  }

  nf_mask <- .nofollow_flag(edge_list_df, nofollow_col)

  if (any(nf_mask)) {
    if (nofollow_action == "drop") {
      # Simply remove nofollow edges
      edge_list_df <- edge_list_df[!nf_mask, , drop = FALSE]
    } else if (nofollow_action == "evaporate") {
      # Retarget nofollow edges to the shared waste sink.
      edge_list_df[["to"]][nf_mask] <- waste_sink_name
      used_waste_sink <- TRUE
    }
    # nofollow_action == "keep": do nothing
  }

  list(edge_list_df = edge_list_df, used_waste_sink = used_waste_sink)
}

#' Route the whole waste class through a single edge to the shared sink.
#'
#' Every member of the "collects PageRank but cannot pass it" class (noindex,
#' robots-blocked, response-dead 4xx/5xx) loses ALL of its outgoing edges and
#' gains EXACTLY ONE `member -> sink` edge. For a page with real outlinks
#' (noindex, robots-blocked) this REPLACES them; for a page with none (a 404)
#' it ADDS one, which is what stops a no-outlink dead page from dangling and
#' recycling its inbound authority to every page via teleport. Only members
#' still present as a real node (an edge endpoint after the strip, or in
#' `all_vertex_universe`) get the sink edge, so a class URL that never appears
#' in the graph introduces no phantom node. The absorbing sink self-loop is
#' added once by the caller.
#'
#' @return A list with `edge_list_df` (mutated) and `used_sink` (whether any
#'   member -> sink edge was added).
#' @keywords internal
#' @noRd
.route_waste_class <- function(
  edge_list_df,
  class_urls,
  all_vertex_universe,
  waste_sink_name
) {
  if (length(class_urls) == 0) {
    return(list(edge_list_df = edge_list_df, used_sink = FALSE))
  }
  # Decide isolation after link filtering, before replacing real outlinks.
  all_vertex_universe <- union(all_vertex_universe, edge_list_df[["from"]])
  # Strip every outgoing edge from a class member.
  if (nrow(edge_list_df) > 0) {
    from_in_class <- edge_list_df[["from"]] %in% class_urls
    if (any(from_in_class)) {
      edge_list_df <- edge_list_df[!from_in_class, , drop = FALSE]
    }
  }
  # Exactly one member -> sink edge per class member that is a real node.
  members_present <- unique(class_urls[
    class_urls %in% edge_list_df[["from"]] |
      class_urls %in% edge_list_df[["to"]] |
      class_urls %in% all_vertex_universe
  ])
  if (length(members_present) == 0) {
    return(list(edge_list_df = edge_list_df, used_sink = FALSE))
  }
  sink_edges <- .make_synthetic_rows(
    edge_list_df,
    from_nodes = members_present,
    to_nodes = rep(waste_sink_name, length(members_present))
  )
  list(
    edge_list_df = rbind(edge_list_df, sink_edges),
    used_sink = TRUE
  )
}

#' Build synthetic self-loop rows for a sink node.
#'
#' Constructs one `from == to == node` row per element of `nodes` (via
#' `.make_synthetic_rows`), matching the column structure of `edge_list_df`.
#' Used for the absorbing waste-sink and leak-sink self-loops.
#' @keywords internal
#' @noRd
.make_sink_rows <- function(edge_list_df, nodes) {
  .make_synthetic_rows(edge_list_df, nodes, nodes)
}

#' Build synthetic edge rows with an explicit from/to pairing.
#'
#' Generalizes `.make_sink_rows`: constructs one row per `from_nodes[i] ->
#' to_nodes[i]` pair (recycled the usual R way), matching the column structure
#' of `edge_list_df`. Extra columns beyond the from/to pair are filled with
#' type-appropriate neutral defaults (`FALSE` for logical, `1` for numeric, `NA`
#' otherwise) so the rows `rbind()` cleanly. Used both for self-loop sink rows
#' (`to_nodes == from_nodes`) and for the class members' single edge to the
#' waste sink (`to_nodes == waste_sink_name`).
#' @keywords internal
#' @noRd
.make_synthetic_rows <- function(edge_list_df, from_nodes, to_nodes) {
  rows <- data.frame(from = from_nodes, to = to_nodes)
  extra_cols <- setdiff(names(edge_list_df), c("from", "to"))
  for (col in extra_cols) {
    rows[[col]] <- if (is.logical(edge_list_df[[col]])) {
      FALSE
    } else if (is.numeric(edge_list_df[[col]])) {
      1
    } else {
      NA
    }
  }
  rows
}

#' Add the leak-sink self-loop (no-op unless the leak sink was used).
#'
#' Added after deduplication so `self_loops = "drop"` cannot strip it, mirroring
#' the nofollow sink. Keeps the sink from being a dangling node so the equity
#' routed to it stays trapped and later evaporates.
#' @return The (possibly extended) edge list data frame.
#' @keywords internal
#' @noRd
.add_leak_sink_selfloop <- function(
  edge_list_df,
  used_leak_sink,
  leak_sink_name
) {
  if (used_leak_sink && nrow(edge_list_df) > 0) {
    edge_list_df <- rbind(
      edge_list_df, .make_sink_rows(edge_list_df, leak_sink_name)
    )
  }
  edge_list_df
}
