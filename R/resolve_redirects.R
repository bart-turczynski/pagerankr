#' @title Resolve Redirects in an Edge List
#' @description Updates an edge list by replacing URLs with their final
#'   destinations based on a redirect data frame. Handles redirect chains,
#'   detects cycles, and resolves conflicting redirects using configurable
#'   policies.
#'
#' @param edge_list_df A data frame representing the edge list.
#' @param redirects_df A data frame containing redirect rules, with 'from' and
#'   'to' columns specifying the source and target of a redirect.
#' @param edge_from_col Character, the name of the column in `edge_list_df`
#'   containing source URLs. Default "from".
#' @param edge_to_col Character, the name of the column in `edge_list_df`
#'   containing target URLs. Default "to".
#' @param redirect_from_col Character, the name of the column in `redirects_df`
#'   containing source URLs of redirects. Default "from".
#' @param redirect_to_col Character, the name of the column in `redirects_df`
#'   containing target URLs of redirects. Default "to".
#' @param fold_rules What to do with several targets for one page and with
#'   loops: `"strict"` (default), `"lenient"` or the result of [fold_rules()].
#' @param ... Not used. An argument name from before version 0.2.0 stops with
#'   its new form.
#'
#' @return An updated `edge_list_df` with URLs in `edge_from_col` and
#'   `edge_to_col` replaced by their final resolved destinations.
#' @family edge-list resolvers
#' @export
#' @examples
#' edges <- data.frame(
#'   from = c("A", "B", "C"),
#'   to = c("B", "C", "D")
#' )
#' redirects <- data.frame(
#'   from = c("B", "C", "E"),
#'   to = c("B_final", "C_final", "E_final")
#' )
#' resolve_redirects(edges, redirects)
#'
#' # Example with a redirect chain
#' edges_chain <- data.frame(from = "X", to = "Y")
#' redirects_chain <- data.frame(
#'   from = c("Y", "Z"),
#'   to = c("Z", "Z_final")
#' )
#' resolve_redirects(edges_chain, redirects_chain)
#'
#' # Example with conflicting redirects resolved via first_wins
#' edges_conflict <- data.frame(
#'   from = "A", to = "B"
#' )
#' redirects_conflict <- data.frame(
#'   from = c("B", "B"),
#'   to = c("C", "D")
#' )
#' resolve_redirects(edges_conflict, redirects_conflict,
#'   fold_rules = fold_rules(duplicates = "first_wins")
#' )
#'
#' # Example with different column names
#' edges_custom <- data.frame(
#'   source_url = "Page1", target_url = "Page2"
#' )
#' redirects_custom <- data.frame(
#'   original = "Page2", final = "Page2_resolved"
#' )
#' resolve_redirects(edges_custom, redirects_custom,
#'   edge_from_col = "source_url",
#'   edge_to_col = "target_url",
#'   redirect_from_col = "original",
#'   redirect_to_col = "final"
#' )
#' @details
#' Self-referencing redirects (where from == to) and any redirects with NA
#' in from or to are automatically filtered out before processing.
#'
#' When crawl data contains conflicting redirects (the same URL redirecting
#' to different targets), the rule \code{duplicates} in [fold_rules()] says what
#' happens. The default stops with an error on any conflict.
#'
#' Redirect resolution uses a graph-based approach: an igraph is built from
#' the redirect rules, strongly connected components (SCCs) are used to
#' detect loops, and the rule \code{loops} determines what happens
#' to cycles. After loop handling, each URL is mapped to its terminal
#' destination by traversing the acyclic graph.

resolve_redirects <- function(edge_list_df,
                              redirects_df,
                              edge_from_col = "from",
                              edge_to_col = "to",
                              redirect_from_col = "from",
                              redirect_to_col = "to",
                              fold_rules = "strict",
                              ...) {
  .check_no_dots(...names(), ...length(), "resolve_redirects")
  fold_rules <- .resolve_fold_rules(
    fold_rules, "resolve_redirects", redirects_df,
    unused = .canonical_fold_rules
  )

  # --- Input Validation ---
  .validate_redirect_inputs(
    edge_list_df, redirects_df,
    edge_from_col, edge_to_col, redirect_from_col, redirect_to_col
  )

  # If redirects_df is empty or has no valid rules, return edge_list_df as is.
  if (nrow(redirects_df) == 0) {
    return(edge_list_df)
  }

  fold <- .fold_signal(
    redirects_df[[redirect_from_col]], redirects_df[[redirect_to_col]],
    duplicates = fold_rules$duplicates, loops = fold_rules$loops
  )
  .apply_map_to_edges(
    edge_list_df, fold$map,
    intersect(c(edge_from_col, edge_to_col), names(edge_list_df))
  )
}


#' Validate `resolve_redirects()` inputs
#'
#' Stops with the original error text if either data frame is malformed or is
#' missing its required columns. Split into sequential `if` guards (rather than
#' `&&`-chains) to keep cyclomatic complexity low.
#' @noRd
.validate_redirect_inputs <- function(edge_list_df, redirects_df,
                                      edge_from_col, edge_to_col,
                                      redirect_from_col, redirect_to_col) {
  if (!is.data.frame(edge_list_df)) {
    stop("`edge_list_df` must be a data frame.", call. = FALSE)
  }
  if (nrow(edge_list_df) > 0) {
    if (!all(c(edge_from_col, edge_to_col) %in% names(edge_list_df))) {
      stop(
        "`edge_list_df` must have '", edge_from_col, "' and '",
        edge_to_col, "' columns if not empty.",
        call. = FALSE
      )
    }
  }

  if (!is.data.frame(redirects_df)) {
    stop("`redirects_df` must be a data frame.", call. = FALSE)
  }
  .require_fold_columns(
    redirects_df, "redirect", redirect_from_col, redirect_to_col
  )

  invisible(NULL)
}


#' Replace the pages in columns of an edge list by their final pages
#'
#' With an empty map nothing changes, not even a factor column.
#' @noRd
.apply_map_to_edges <- function(edge_list_df, map,
                                cols = .url_cols_of(edge_list_df)) {
  if (length(map) == 0L) {
    return(edge_list_df)
  }
  for (col in cols) {
    edge_list_df[[col]] <- .apply_fold_map(edge_list_df[[col]], map)
  }
  edge_list_df
}


# --- Internal: fold one signal, redirects or canonicals ---

#' Fold one signal and keep how it was done
#'
#' Knows nothing of whether the pairs are redirects or canonicals. Rows with an
#' NA or a blank and rows from a page to itself don't fold. `duplicates` then
#' leaves each page one target, `loops` cuts the loops, and every page follows
#' what is left to its end.
#'
#' @param from,to The source and target of each rule.
#' @param duplicates,loops One choice each, as in [fold_rules()].
#' @param report Whether to go on where a rule would stop, for [audit_fold()].
#'   The pages concerned get no target then, and are listed in `open`.
#' @return A list:
#'   \describe{
#'     \item{map}{The final page of every page in the rules, named by the page.
#'       Pages that stay as they are are in it. Apply it with
#'       `.apply_fold_map()`.}
#'     \item{n_hops}{How many hops lead there, with the same names.}
#'     \item{hops}{A row for every page that still has a target once
#'       `duplicates` has chosen: `from`, `to`, `loop` (the number of the loop
#'       the hop is part of, `NA` outside loops) and `kept` (`FALSE` where
#'       `loops` cut it).}
#'     \item{duplicates}{The pages with several targets, as `from` and `to`,
#'       with a row for every target.}
#'     \item{open}{The pages a rule would have stopped at. Always empty without
#'       `report`.}
#'   }
#' @noRd
.fold_signal <- function(from, to, duplicates = "strict", loops = "error",
                         report = FALSE) {
  from <- .blank_as_na(from)
  to <- .blank_as_na(to)
  use <- which(!is.na(from) & !is.na(to) & from != to)
  pairs <- data.frame(from = from[use], to = to[use])

  several <- .several_targets(pairs$from, pairs$to)
  strict <- duplicates %in% .strict_duplicates
  pairs <- .preprocess_redirects(
    pairs, "from", "to", unique(several$from),
    policy = if (report && strict) "prune_source" else duplicates
  )
  hops <- .settle_loops(pairs$from, pairs$to, loops, report)
  end <- .follow_hops(hops)
  list(
    map = end$page,
    n_hops = end$n_hops,
    hops = hops,
    duplicates = several,
    open = c(
      if (report && strict) unique(several$from),
      if (report && loops == "error") hops$from[!is.na(hops$loop)]
    )
  )
}


#' The pages with several targets, with a row for every target
#'
#' The page whose second target comes first is first.
#' @noRd
.several_targets <- function(from, to) {
  repeated <- from %in% from[duplicated(from)]
  pairs <- unique(data.frame(from = from[repeated], to = to[repeated]))
  many <- unique(pairs$from[duplicated(pairs$from)])
  pairs <- pairs[pairs$from %in% many, , drop = FALSE]
  pairs <- pairs[order(match(pairs$from, many)), , drop = FALSE]
  row.names(pairs) <- NULL
  pairs
}


#' Find the loops and cut them as the rule says
#'
#' @param from,to One hop per page, so a loop is a plain circle of pages.
#' @param loops,report See `.fold_signal()`. With `report`, `"error"` cuts a
#'   loop as `"prune_loop"` does.
#' @return The `hops` of `.fold_signal()`.
#' @noRd
.settle_loops <- function(from, to, loops, report = FALSE) {
  hops <- data.frame(from = from, to = to)
  pages <- unique(c(from, to))
  g <- igraph::graph_from_data_frame(hops, directed = TRUE)
  part <- unname(igraph::components(g, mode = "strong")$membership)
  part_from <- part[match(from, pages)]
  in_loop <- part_from == part[match(to, pages)]
  hops$loop <- match(part_from, sort(unique(part_from[in_loop])))
  hops$kept <- !in_loop
  if (!any(in_loop)) {
    return(hops)
  }

  if (loops == "error" && !report) {
    stop("Redirect cycle detected: ", .loop_path(hops, 1L), call. = FALSE)
  }
  if (loops == "break_arrow") {
    # The page of the loop that most redirects point to, from outside the loop
    # too, keeps its place, the first one on a tie. Only its own hop goes.
    n_in <- tabulate(match(to, from), length(from))
    by_loop <- order(hops$loop, -n_in)
    end <- by_loop[!duplicated(hops$loop[by_loop])]
    hops$kept <- !(seq_along(from) %in% end[in_loop[end]])
  }
  hops
}


#' Write out a loop, from its first page back to it: a -> b -> a
#' @param hops From `.settle_loops()`.
#' @param loop The number of the loop.
#' @noRd
.loop_path <- function(hops, loop) {
  hops <- hops[hops$loop %in% loop, , drop = FALSE]
  ahead <- match(hops$to, hops$from)
  at <- rep(1L, nrow(hops))
  for (i in seq_along(at)[-1L]) {
    at[i] <- ahead[at[i - 1L]]
  }
  paste(hops$from[c(at, 1L)], collapse = " -> ")
}


#' Follow the kept hops of every page to the end
#'
#' @param hops From `.settle_loops()`: one hop per page and no loop left.
#' @return A list of two vectors named by page: `page`, the last page, and
#'   `n_hops`, the number of hops to it.
#' @noRd
.follow_hops <- function(hops) {
  pages <- unique(c(hops$from, hops$to))
  hops <- hops[hops$kept, , drop = FALSE]
  ahead <- seq_along(pages)
  ahead[match(hops$from, pages)] <- match(hops$to, pages)
  n_hops <- as.integer(ahead != seq_along(pages))
  # Each round doubles how far `ahead` looks, so this many reach any end.
  for (round in seq_len(ceiling(log2(length(pages) + 1)))) {
    more <- n_hops[ahead]
    if (!any(more > 0L)) break
    n_hops <- n_hops + more
    ahead <- ahead[ahead]
  }
  list(
    page = stats::setNames(pages[ahead], pages),
    n_hops = stats::setNames(n_hops, pages)
  )
}


#' Apply a terminal fold map to a vector of URLs
#'
#' Replaces each URL with its mapped representative, leaving unmapped URLs and
#' NAs untouched. Mirrors the vectorized replacement used throughout the
#' redirect/canonical machinery so edges, priors, and externally reported maps
#' all fold identically.
#'
#' @param urls Character vector (or coercible) of URLs to fold.
#' @param map Named character vector (source -> representative), e.g. from
#'   `.fold_signal()` or `.compose_fold_map()`.
#' @return Character vector the same length as `urls`, with mapped entries
#'   replaced and original NAs preserved.
#' @noRd
.apply_fold_map <- function(urls, map) {
  original <- as.character(urls)
  if (length(map) == 0) {
    return(original)
  }
  idx <- match(original, names(map))
  resolved <- ifelse(!is.na(idx), unname(map)[idx], original)
  resolved[is.na(original)] <- NA_character_
  resolved
}


# --- Internal: preprocess conflicting redirects ---

#' Preprocess redirects to handle conflicting sources
#'
#' Leaves one row per source of a two-column data frame of (from, to) redirect
#' pairs, already cleaned of NAs and self-refs.
#'
#' @param redirects_df Data frame with columns named by `from_col` and `to_col`.
#' @param from_col Character, name of the source column.
#' @param to_col Character, name of the target column.
#' @param conflicting_sources The sources with several distinct targets.
#' @param policy One of "strict", "first_wins", "last_wins", "most_frequent",
#'   "prune_source", "resolve_if_consistent", for those sources.
#' @return A deduplicated data frame where each source maps to exactly one
#'   target.
#' @noRd
.preprocess_redirects <- function(redirects_df, from_col, to_col,
                                  conflicting_sources, policy = "strict") {
  sources <- redirects_df[[from_col]]
  if (length(conflicting_sources) == 0L) {
    return(redirects_df[!duplicated(sources), , drop = FALSE])
  }
  .apply_redirect_conflict_policy(
    redirects_df, from_col, to_col, policy,
    sources, redirects_df[[to_col]], conflicting_sources
  )
}

#' Resolve conflicting redirect sources according to the chosen policy
#'
#' Invoked by `.preprocess_redirects()` only when at least one source has
#' multiple distinct targets. Error-message text and per-policy behavior are
#' preserved verbatim.
#' @noRd
.apply_redirect_conflict_policy <- function(redirects_df, from_col, to_col,
                                            policy, sources, targets,
                                            conflicting_sources) {
  if (policy == "strict") {
    first_conflict <- conflicting_sources[1]
    conflict_targets <- unique(targets[sources == first_conflict])
    stop("Ambiguous redirect: URL '", first_conflict,
      "' maps to multiple distinct targets: ",
      toString(conflict_targets),
      call. = FALSE
    )
  }

  if (policy == "resolve_if_consistent") {
    first_conflict <- conflicting_sources[1]
    conflict_targets <- unique(targets[sources == first_conflict])
    stop("Ambiguous redirect: URL '", first_conflict,
      "' maps to multiple distinct targets: ",
      toString(conflict_targets),
      call. = FALSE
    )
  }

  if (policy == "first_wins") {
    return(redirects_df[!duplicated(sources), , drop = FALSE])
  }

  if (policy == "last_wins") {
    return(redirects_df[!duplicated(sources, fromLast = TRUE), , drop = FALSE])
  }

  if (policy == "prune_source") {
    keep <- !(sources %in% conflicting_sources)
    # Also deduplicate the remaining non-conflicting redirects
    result <- redirects_df[keep, , drop = FALSE]
    if (nrow(result) > 0) {
      dedup_key <- paste0(result[[from_col]], "\t", result[[to_col]])
      result <- result[!duplicated(dedup_key), , drop = FALSE]
    }
    return(result)
  }

  if (policy == "most_frequent") {
    return(.resolve_most_frequent(
      redirects_df, from_col, to_col, conflicting_sources
    ))
  }

  # The caller has matched the policy, so this is only a safeguard.
  stop("Unknown rule for duplicates: ", policy, call. = FALSE) # nocov
}


#' Resolve conflicting sources by keeping the most frequent target
#'
#' Non-conflicting sources are simply deduplicated; each conflicting source is
#' reduced to its modal target (ties broken by first occurrence) via
#' `.most_frequent_target()`.
#' @noRd
.resolve_most_frequent <- function(redirects_df, from_col, to_col,
                                   conflicting_sources) {
  # For non-conflicting sources: just deduplicate
  is_conflict <- redirects_df[[from_col]] %in% conflicting_sources
  non_conflict <- redirects_df[!is_conflict, , drop = FALSE]
  if (nrow(non_conflict) > 0) {
    nc_key <- paste0(non_conflict[[from_col]], "\t", non_conflict[[to_col]])
    non_conflict <- non_conflict[!duplicated(nc_key), , drop = FALSE]
  }

  # For conflicting sources: find the mode target per source
  conflict_df <- redirects_df[is_conflict, , drop = FALSE]
  resolved_rows <- lapply(conflicting_sources, function(src) {
    .most_frequent_target(conflict_df, from_col, to_col, src)
  })
  resolved <- do.call(rbind, resolved_rows)
  names(resolved) <- c(from_col, to_col)
  rbind(non_conflict, resolved)
}


#' Pick the modal target for one conflicting source
#'
#' Returns a one-row `data.frame(from, to)` with the most frequent target for
#' `src`; ties are broken by earliest occurrence in `conflict_df`.
#' @noRd
.most_frequent_target <- function(conflict_df, from_col, to_col, src) {
  idx <- conflict_df[[from_col]] == src
  src_targets <- conflict_df[[to_col]][idx]
  freq <- table(src_targets)
  max_freq <- max(freq)
  candidates <- names(freq)[freq == max_freq]
  # Tie-break: first occurrence in original data
  winner <- candidates[1]
  for (cand in candidates) {
    if (match(cand, src_targets) < match(winner, src_targets)) {
      winner <- cand
    }
  }
  data.frame(from = src, to = winner)
}
