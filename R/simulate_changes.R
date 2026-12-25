#' @title Simulate the PageRank Impact of Link and Redirect Changes
#' @description Compares PageRank before and after proposed changes to the link
#'   graph, at both the edge level (adding/removing links) and the URL level
#'   (retiring a page, repointing a redirect or removing one).
#'   The whole graph is recomputed and a before/after table is returned;
#'   interpretation is left to the caller. This is a faithful recompute
#'   primitive, not a ranking or target-optimization engine.
#'
#' @param edge_list_df A data frame representing the current link edge list.
#' @param add_links_df Optional data frame of links to add. Must have the same
#'   from/to column names as \code{edge_list_df}. Columns present in
#'   \code{edge_list_df} but absent here are padded with \code{NA} on the added
#'   rows, so weighted / annotated edge lists keep their schema.
#'   With \code{position_col}, an added link is ranked among the links its
#'   page has in the crawl, even when the page is spelled differently there.
#'   Of several crawled spellings it joins the page name itself, or else the
#'   one with the most links.
#'   Default \code{NULL}.
#' @param remove_links_df Optional data frame of links to remove. Matching is
#'   by from+to pair. Must have the same from/to column names as
#'   \code{edge_list_df}. Default \code{NULL}.
#'
#'   Every changeset URL (link endpoints, redirect sources and targets,
#'   \code{remove_urls}) is matched on the node identity \code{pagerank()}
#'   scores: cleaned through the same \code{rurl_params} profile when
#'   \code{clean_edge_urls} (links, \code{remove_urls}) or
#'   \code{clean_redirect_urls} (redirects) is on, raw otherwise. So
#'   \code{"https://EXAMPLE.com/a"} matches the node
#'   \code{"https://example.com/a"} under the default cleaning.
#'
#'   A warning lists unmatched \code{remove_urls} entries and
#'   \code{redirect_urls_df} sources once per node, using the first spelling.
#'   This warning is independent of \code{on_unknown_target}. The manifest
#'   still records the requested changes.
#' @param redirect_urls_df Optional two-column \code{from}/\code{to} data frame
#'   of URL-level redirects to model. Each row retires the \code{from} URL and
#'   sends its inbound authority to \code{to} at 100\% pass-through. Retire
#'   semantics: the live source's own outbound links are \strong{stripped}
#'   before folding (an honest 301 has no body), so the target inherits the
#'   source's inbound authority only, never its outlinks. A row for source
#'   \code{A} \strong{overrides} any baseline redirect for \code{A}. Rows
#'   with a missing source or target are ignored. A redirect to the same
#'   node changes nothing and warns.
#'   Among the remaining rows, each source node must have one target node,
#'   even when \code{duplicate_from_policy} allows conflicting baseline
#'   redirects. Repeated redirects between the same two nodes are applied
#'   once and reported in the manifest using the first row's spelling.
#'   Default \code{NULL}.
#' @param remove_urls Optional character vector of URLs to model as removed
#'   (turned into HTTP 404s). Each removed URL keeps its inbound links -- other
#'   pages still point at it -- but now they flow into a dead page: authority
#'   arrives and \strong{evaporates} to the shared waste sink rather than
#'   redistributing across the site (dangle) or self-amplifying (self-loop). The
#'   page's own outbound links are dropped. The node stays in the output holding
#'   the mass it absorbed once, flagged \code{"removed-dead"} in
#'   \code{node_status} so its residual score is never misread as earned
#'   authority. Under the hood this forces a \code{status_df} entry (HTTP
#'   \code{404}) into the proposed model only, and clears the page's statuses in
#'   \code{indexability_df} there; 4xx and 5xx are one class (no split). A URL
#'   appearing in both \code{remove_urls} and \code{redirect_urls_df} is an
#'   error (a page cannot be both a 301 and a 404). To also model cleaning up
#'   the inbound links, compose with \code{remove_links_df}. Default
#'   \code{NULL}.
#' @param redirects_df Optional data frame of existing redirects (baseline).
#'   Default \code{NULL}.
#' @param remove_redirects Optional character vector of baseline redirect
#'   sources. The proposed model drops all redirects from each matching
#'   source, using \code{clean_redirect_urls} and \code{rurl_params} for
#'   matching. Links and HTTP status stay unchanged. To replace a redirect
#'   with a 404, also pass the source to \code{remove_urls}. This fails if
#'   a canonical would send that page to another URL. To repoint a redirect,
#'   use \code{redirect_urls_df} alone. Asking to remove and set a redirect
#'   for the same node is an error. Missing values are ignored. A warning
#'   lists sources with no baseline redirect, even for known pages.
#' @param on_unknown_target How to treat a redirect or link \emph{target} that
#'   is not a node in the current graph (it may be a legitimate new page,
#'   modeled as a new node that carries inbound authority with no outlinks yet).
#'   One of \code{"warn"} (default, warn and proceed), \code{"error"}, or
#'   \code{"allow"} (proceed silently). Warnings, errors and the manifest's
#'   \code{unknown_targets} list each unknown node once, using the first
#'   spelling encountered in redirects, then added links.
#' @param ... Additional arguments passed to both \code{pagerank()} calls
#'   (e.g., \code{clean_edge_urls}, \code{damping}, \code{nofollow_col},
#'   \code{indexability_df}, etc.).
#' @param edge_from_col Name of the from column in edge list data frames.
#'   Default \code{"from"}.
#' @param edge_to_col Name of the to column in edge list data frames.
#'   Default \code{"to"}.
#' @param redirect_from_col Name of the source column in \code{redirect_urls_df}
#'   and \code{redirects_df}. Default \code{"from"}.
#' @param redirect_to_col Name of the target column in \code{redirect_urls_df}
#'   and \code{redirects_df}. Default \code{"to"}.
#' @param label_baseline Label for the baseline model in the comparison output.
#'   Default \code{"baseline"}.
#' @param label_proposed Label for the proposed model in the comparison output.
#'   Default \code{"proposed"}.
#'
#' @return The output of \code{\link{compare_pagerank}} (per-node deltas,
#'   percentage changes, and rank changes between baseline and proposed) with an
#'   added \code{node_status} column: \code{"normal"} for a node present and
#'   live in both models, \code{"new-target"} for a node introduced by the
#'   changeset (present in the proposed model, absent from the baseline), or
#'   \code{"removed-dead"} for a node retired via \code{remove_urls} (its
#'   proposed score is residual absorbed mass on the way to the waste sink, not
#'   earned authority).
#'
#'   \code{node_status} describes a node's \emph{role in this before/after
#'   comparison}, which is a different axis from the \code{page_state} column
#'   \code{\link{pagerank}} attaches to describe a page's \emph{health/index
#'   state} (\code{live} / \code{noindex} / \code{robots_blocked} /
#'   \code{response_dead}). The two are deliberately not merged into one
#'   vocabulary: \code{new-target} has no health analog, and
#'   \code{removed-dead} is the single value bridging both axes — a node whose
#'   comparison role is "removed" \emph{because} its proposed health state is
#'   \code{response_dead} (a forced 404). Attributes:
#'   \describe{
#'     \item{summary}{Aggregate statistics from \code{compare_pagerank()}.}
#'     \item{proposed}{The full proposed \code{pagerank()} result, including its
#'       \code{transition_audit} attribute, so the evaporated-mass cost of a
#'       removal is surfaced by default.}
#'     \item{manifest}{A named list describing the changeset: redirects applied,
#'       which sources overrode a prior redirect, URLs removed, link add/remove
#'       counts, and any unknown targets. When redirect removals are requested,
#'       \code{redirects_removed} lists matched sources once per node,
#'       using the first requested spelling.}
#'   }
#'
#' @seealso \code{\link{simulate_changes_screaming_frog}} for the Screaming Frog
#'   bundle entry point.
#' @export
#' @examples
#' # Current site links
#' edges <- data.frame(
#'   from = c("Home", "Home", "About", "Blog"),
#'   to = c("About", "Blog", "Home", "Home")
#' )
#'
#' # Propose adding a link from Blog to About
#' new_links <- data.frame(
#'   from = "Blog", to = "About"
#' )
#' result <- simulate_changes(edges,
#'   add_links_df = new_links,
#'   clean_edge_urls = FALSE
#' )
#' print(result)
#' attr(result, "summary")
#'
#' # Retire the About page behind a redirect to Home
#' retire <- data.frame(from = "About", to = "Home")
#' simulate_changes(edges, redirect_urls_df = retire, clean_edge_urls = FALSE)
#'
#' # Stop redirecting About to Home and keep the original links
#' simulate_changes(edges, redirects_df = retire, remove_redirects = "About",
#'   clean_edge_urls = FALSE, clean_redirect_urls = FALSE
#' )
#'
#' # Model the About page 404-ing: inbound authority flows in and evaporates
#' simulate_changes(edges, remove_urls = "About", clean_edge_urls = FALSE)
simulate_changes <- function(edge_list_df,
                             add_links_df = NULL,
                             remove_links_df = NULL,
                             redirect_urls_df = NULL,
                             remove_urls = NULL,
                             redirects_df = NULL,
                             on_unknown_target = c("warn", "error", "allow"),
                             ...,
                             edge_from_col = "from",
                             edge_to_col = "to",
                             redirect_from_col = "from",
                             redirect_to_col = "to",
                             label_baseline = "baseline",
                             label_proposed = "proposed",
                             remove_redirects = NULL) {
  on_unknown_target <- match.arg(on_unknown_target)

  if (!is.data.frame(edge_list_df)) {
    stop("`edge_list_df` must be a data frame.", call. = FALSE)
  }
  if ("add_redirects_df" %in% ...names()) {
    stop("`add_redirects_df` has been removed. Use `redirect_urls_df` ",
      "(create-or-override, retire semantics) instead.",
      call. = FALSE
    )
  }

  .check_pagerank_args(
    c(
      "edge_list_df", "redirects_df", "edge_from_col", "edge_to_col",
      "redirect_from_col", "redirect_to_col", ...names()
    ),
    simulate_changes, c(add_redirects_df = "redirect_urls_df")
  )
  baseline_args <- c(
    list(
      edge_list_df = edge_list_df,
      redirects_df = redirects_df,
      edge_from_col = edge_from_col,
      edge_to_col = edge_to_col,
      redirect_from_col = redirect_from_col,
      redirect_to_col = redirect_to_col
    ),
    list(...)
  )

  .simulate_changes_engine(
    baseline_args = baseline_args,
    add_links_df = add_links_df,
    remove_links_df = remove_links_df,
    redirect_urls_df = redirect_urls_df,
    remove_redirects = remove_redirects,
    remove_urls = remove_urls,
    on_unknown_target = on_unknown_target,
    edge_from_col = edge_from_col,
    edge_to_col = edge_to_col,
    redirect_from_col = redirect_from_col,
    redirect_to_col = redirect_to_col,
    label_baseline = label_baseline,
    label_proposed = label_proposed
  )
}


#' Shared changeset engine for both `simulate_changes()` entry points
#'
#' Takes a fully-built list of baseline `pagerank()` arguments (from the bare
#' edge-list path or the Screaming Frog bundle adapter), applies the URL- and
#' edge-level verbs to produce the proposed graph, recomputes both models, and
#' assembles the comparison output. `baseline_args` must contain at least
#' `edge_list_df` and `redirects_df`; everything else rides along unchanged into
#' both `pagerank()` calls so the two models differ only by the changeset.
#' @noRd
.simulate_changes_engine <- function(baseline_args,
                                     add_links_df, remove_links_df,
                                     redirect_urls_df, remove_urls = NULL,
                                     on_unknown_target,
                                     edge_from_col, edge_to_col,
                                     redirect_from_col, redirect_to_col,
                                     label_baseline, label_proposed,
                                     remove_redirects = NULL) {
  edge_list_df <- baseline_args$edge_list_df
  baseline_redirects <- baseline_args$redirects_df
  .assert_df_or_null(baseline_redirects, "redirects_df")
  .validate_redirect_cols(
    baseline_redirects, redirect_from_col, redirect_to_col
  )

  # --- Validate the changeset ---
  required_cols <- c(edge_from_col, edge_to_col)
  .validate_link_df(
    add_links_df, "add_links_df", required_cols, edge_from_col, edge_to_col
  )
  .validate_link_df(
    remove_links_df, "remove_links_df", required_cols,
    edge_from_col, edge_to_col
  )
  remove_urls <- .validate_remove_urls(remove_urls)

  # --- Identity: match the changeset on the keys pagerank() scores ---
  # pagerank() cleans edge and redirect URLs (by default) before building the
  # graph, so every changeset URL is compared through the same profile;
  # otherwise a spelling that cleaning folds would silently match nothing.
  keys <- .simulate_identity(baseline_args)
  remove_keys <- keys$edge(remove_urls)

  redirect_urls_df <- .validate_redirect_urls_df(
    redirect_urls_df, redirect_from_col, redirect_to_col, keys$redirect
  )
  redirect_sources <- .redirect_urls_sources(
    redirect_urls_df, redirect_from_col
  )
  redirect_source_keys <- keys$redirect(redirect_sources)
  removal <- .remove_baseline_redirects(
    baseline_redirects, remove_redirects, redirect_source_keys,
    redirect_from_col, redirect_to_col, keys$redirect
  )

  # A URL cannot be both a 301 (redirect_urls_df) and a 404 (remove_urls): a
  # genuine contradiction, not a precedence question -- error rather than guess.
  both <- remove_urls[remove_keys %in% redirect_source_keys]
  if (length(both) > 0) {
    stop("URL(s) in both `remove_urls` and `redirect_urls_df` ",
      "(a page cannot be both a 301 and a 404): ", toString(both), ".",
      call. = FALSE
    )
  }

  # --- Unknown-target handling (warn / error / allow) ---
  unknown_targets <- .simulate_unknown_targets(
    edge_list_df, redirect_urls_df, add_links_df,
    edge_from_col, edge_to_col, redirect_to_col, keys
  )
  .handle_unknown_targets(unknown_targets, on_unknown_target)

  # --- Build the proposed graph (order: redirect -> remove -> add links) ---
  proposed_edges <- .build_proposed_edges(
    edge_list_df, add_links_df, remove_links_df, redirect_source_keys,
    edge_from_col, edge_to_col, keys$edge
  )
  proposed_redirects <- .build_proposed_redirects(
    removal$remaining, redirect_urls_df, redirect_from_col, redirect_to_col,
    keys$redirect
  )

  # --- Recompute both models ---
  # The baseline keeps each page's real status; the proposed model forces the
  # removed URLs to 404 so pagerank()'s waste-sink mechanism strips their
  # outedges and evaporates their inbound authority (the first consumer of the
  # PAGE-qzskzcfd dead-class mechanism). Removal affects the proposed model.
  once <- .show_notes_once()
  pr_baseline <- once(do.call(pagerank, baseline_args))
  if (length(removal$removed) && length(remove_keys)) {
    .check_redirect_removal_404(removal$removed, remove_keys, keys)
  }
  proposed_args <- baseline_args
  proposed_args$edge_list_df <- proposed_edges
  proposed_args$redirects_df <- proposed_redirects
  proposed_args <- .apply_removed_status(
    proposed_args, remove_urls, remove_keys, keys$edge
  )
  pr_proposed <- once(do.call(pagerank, proposed_args))

  # --- Assemble output ---
  result <- compare_pagerank(
    pr_baseline, pr_proposed,
    label_a = label_baseline, label_b = label_proposed
  )
  result <- .attach_node_status(
    result, label_baseline, label_proposed, remove_keys
  )

  attr(result, "proposed") <- pr_proposed
  manifest <- .build_change_manifest(
    redirect_urls_df, baseline_redirects, redirect_sources,
    remove_urls, add_links_df, remove_links_df, unknown_targets,
    redirect_from_col, keys$redirect
  )
  manifest$redirects_removed <- removal$removed
  attr(result, "manifest") <- manifest
  .warn_missing_sources(
    result, remove_keys, redirect_sources, redirect_source_keys,
    edge_list_df, add_links_df, proposed_redirects,
    edge_from_col, edge_to_col, keys
  )
  result
}


# Check the union of both models, including pages introduced by the changeset.
# A missing output row alone is inconclusive: a fold or filter can hide a
# genuine endpoint. Only clean the inputs again for unresolved sources.
.warn_missing_sources <- function(result, remove_keys, redirect_sources,
                                  redirect_keys, edges, added, redirects,
                                  from_col, to_col, keys) {
  manifest <- attr(result, "manifest")
  missing_remove <- !duplicated(remove_keys) &
    !remove_keys %in% result$node_name
  missing_redirect <- !redirect_keys %in% result$node_name
  if (!any(missing_remove) && !any(missing_redirect)) {
    return(invisible(NULL))
  }

  endpoints <- function(df) {
    c(as.character(df[[from_col]]), as.character(df[[to_col]]))
  }
  nodes <- keys$edge(unique(c(endpoints(edges), endpoints(added))))
  missing_remove <- missing_remove & !remove_keys %in% nodes
  missing_redirect <- missing_redirect & !redirect_keys %in% nodes

  # A fold can introduce a removed page before vids projects the result.
  # Its intermediate targets can also feed a redirect without a direct edge.
  if (any(missing_remove) || any(missing_redirect)) {
    inputs <- .simulate_fold_inputs(nodes, redirects, keys)
    missing_remove <- missing_remove & !remove_keys %in% inputs$nodes
    missing_redirect <- missing_redirect & !redirect_keys %in% inputs$sources
  }

  details <- c(
    if (any(missing_remove)) {
      paste("`remove_urls`:", toString(manifest$urls_removed[missing_remove]))
    },
    if (any(missing_redirect)) {
      paste("`redirect_urls_df`:", toString(redirect_sources[missing_redirect]))
    }
  )
  if (length(details)) {
    warning("Found no matching node for ",
      paste(details, collapse = " and "), ".",
      call. = FALSE
    )
  }
  invisible(NULL)
}


# Keep usable one-hop pairs so intermediate targets survive chain resolution.
# Match .build_terminal_map() before considering overrides or forwarding.
.simulate_fold_pairs <- function(df, key, setting, canonical = FALSE) {
  if (!.df_has_rows(df)) {
    return(data.frame(from = character(), to = character()))
  }
  prefix <- if (canonical) "canonical_" else "redirect_"
  from <- key(df[[setting(paste0(prefix, "from_col"), "from")]])
  to <- key(df[[setting(paste0(prefix, "to_col"), "to")]])
  keep <- !is.na(from) & !is.na(to) & from != to
  policy <- if (canonical) {
    "canonical_duplicate_from_policy"
  } else {
    "duplicate_from_policy"
  }
  .preprocess_redirects(
    data.frame(from = from[keep], to = to[keep]), "from", "to",
    policy = match.arg(setting(policy), eval(formals(pagerank)[[policy]]))
  )
}

.simulate_fold_inputs <- function(nodes, redirects, keys) {
  setting <- keys$setting
  baseline <- .simulate_fold_pairs(
    setting("redirects_df"), keys$redirect, setting
  )
  proposed <- .simulate_fold_pairs(redirects, keys$redirect, setting)
  canon <- .simulate_fold_pairs(
    setting("canonicals_df"), keys$canonical, setting, canonical = TRUE
  )
  prior <- setting("prior_df")
  prior_urls <- keys$edge(prior[[setting("prior_url_col", "url")]])
  conflict <- match.arg(
    setting("canonical_conflict_policy"),
    eval(formals(pagerank)$canonical_conflict_policy)
  )
  if (conflict == "canonical_wins") {
    proposed <- proposed[!proposed$from %in% canon$from, ]
  } else {
    canon <- canon[!canon$from %in% proposed$from, ]
  }
  pairs <- rbind(proposed, canon)
  # Only folds reachable from a real endpoint create graph nodes. Priors
  # can also feed redirects, even when unmatched priors are not injected.
  successor <- match(pairs$to, pairs$from, nomatch = 0L)
  follow <- function(roots) {
    reached <- pairs$from %in% roots
    front <- which(reached)
    while (length(front)) {
      front <- successor[front]
      front <- front[front != 0L]
      front <- front[!reached[front]]
      reached[front] <- TRUE
    }
    pairs$to[reached]
  }
  folded <- follow(nodes)
  weighted <- c(prior_urls, follow(prior_urls))
  list(
    nodes = c(folded, if (isTRUE(setting("prior_inject_unmatched"))) weighted),
    sources = c(baseline$from, folded, weighted)
  )
}


#' Identity key functions for matching a changeset against the graph
#'
#' Reads the effective cleaning settings from the baseline `pagerank()`
#' arguments (an explicit argument, else a hand-rolled `preset` list entry,
#' else `pagerank()`'s default `TRUE`) and returns two functions mapping raw
#' URLs to the node keys `pagerank()` will score: `edge` (under
#' `clean_edge_urls`) and `redirect` (under `clean_redirect_urls`), both
#' through the same resolved `rurl_params` profile. The canonical key and
#' setting lookup support the fold checks for missing sources. With cleaning
#' off a key is the raw string. Arguments are bound to `pagerank()`'s formals
#' with R's own matching, so an abbreviation `pagerank()` accepts
#' (`clean_edge = FALSE`, `rurl = list(...)`) is read as that setting.
#' @noRd
.simulate_identity <- function(args) {
  args <- .simulate_bind_pagerank_args(args)
  preset <- args[["preset"]]
  setting <- function(name) {
    val <- args[[name]]
    if (is.null(val) && is.list(preset)) {
      val <- preset[[name]]
    }
    val
  }
  flag <- function(name) {
    val <- setting(name)
    is.null(val) || isTRUE(val)
  }
  profile <- .resolve_rurl_params(setting("rurl_params"))
  key_fn <- function(clean) {
    force(clean)
    function(x) .simulate_key(x, clean, profile)
  }
  list(
    edge = key_fn(flag("clean_edge_urls")),
    redirect = key_fn(flag("clean_redirect_urls")),
    canonical = key_fn(flag("clean_canonical_urls")),
    # As in .pr_apply_preset(), an explicitly disabled table stays disabled.
    setting = function(name, default = NULL) {
      if (name %in% names(args)) return(args[[name]])
      if (is.list(preset) && name %in% names(preset)) return(preset[[name]])
      default
    }
  )
}


#' Bind `pagerank()` arguments to their full formal names
#'
#' Matches the list against `pagerank()`'s formals as a call would (exact,
#' then partial before `...`), so every spelling `pagerank()` accepts gives
#' the full name. A list `pagerank()` would itself reject is returned as is;
#' the `pagerank()` call then reports it.
#' @noRd
.simulate_bind_pagerank_args <- function(args) {
  call <- as.call(c(list(as.name("pagerank")), args))
  tryCatch(
    as.list(match.call(pagerank, call))[-1],
    error = function(e) args
  )
}


#' Map raw URLs to node keys through the resolved rurl profile
#'
#' Cleans with the exported `clean_url_columns()` exactly as `pagerank()` does
#' (unparseable tokens keep their raw value, NA stays NA). Returns the input as
#' character when `clean` is `FALSE`.
#' @noRd
.simulate_key <- function(x, clean, rurl_params) {
  x <- as.character(x)
  if (!clean) {
    return(x)
  }
  cleaned <- do.call(
    clean_url_columns,
    c(list(data_frame = data.frame(u = x), columns = "u"), rurl_params)
  )
  as.character(cleaned$u)
}


#' Validate a link data frame argument for simulate_changes()
#' @noRd
.validate_link_df <- function(df, arg_name, required_cols, from_col, to_col) {
  if (is.null(df)) {
    return(invisible(NULL))
  }
  if (!is.data.frame(df)) {
    stop("`", arg_name, "` must be a data frame or NULL.", call. = FALSE)
  }
  if (nrow(df) > 0 && !all(required_cols %in% names(df))) {
    stop("`", arg_name, "` must have '", from_col, "' and '",
      to_col, "' columns.",
      call. = FALSE
    )
  }
  invisible(NULL)
}


#' Validate `redirect_urls_df` and return one row per redirect source
#'
#' Compare node keys, keeping the first raw row of each pair for both the
#' proposed graph and the manifest. The changeset is always strict, even
#' when the baseline allows conflicting redirects.
#' @noRd
.validate_redirect_urls_df <- function(df, from_col, to_col, redirect_key) {
  if (is.null(df)) {
    return(df)
  }
  if (!is.data.frame(df)) {
    stop("`redirect_urls_df` must be a data frame or NULL.", call. = FALSE)
  }
  if (nrow(df) == 0) {
    return(df)
  }
  if (!all(c(from_col, to_col) %in% names(df))) {
    stop("`redirect_urls_df` must have '", from_col, "' and '",
      to_col, "' columns.",
      call. = FALSE
    )
  }

  sources <- redirect_key(df[[from_col]])
  targets <- redirect_key(df[[to_col]])

  # Match .build_terminal_map(): incomplete rows and self-references
  # neither retire the source nor compete with another destination for it.
  valid <- !is.na(sources) & !is.na(targets)
  same <- valid & sources == targets
  if (any(same)) {
    rows <- unique(paste0(
      "'", df[[from_col]][same], "' -> '", df[[to_col]][same], "'"
    ))
    warning("Ignoring `redirect_urls_df` row(s) whose source and target are ",
      "the same node (no change): ", toString(rows), ".",
      call. = FALSE
    )
  }

  keep <- valid & !same & !duplicated(data.frame(sources, targets))
  conflict <- anyDuplicated(sources[keep])
  if (conflict > 0L) {
    first <- sources[keep][conflict]
    tgts <- targets[keep & sources %in% first]
    stop("Ambiguous redirect in `redirect_urls_df`: URL '", first,
      "' maps to multiple distinct targets: ", toString(tgts),
      ". A single changeset must send each URL to one destination.",
      call. = FALSE
    )
  }
  df[keep, , drop = FALSE]
}


#' Unique redirect source URLs (the pages being retired)
#' @noRd
.redirect_urls_sources <- function(df, from_col) {
  if (is.null(df) || nrow(df) == 0) {
    return(character(0))
  }
  as.character(df[[from_col]])
}


#' Validate and normalize `remove_urls` to a unique character vector
#'
#' URLs are singletons, so the argument is a character vector (mirroring
#' `keep_domains` / `exclude_domains`), not a data frame. Returns
#' `character(0)` for `NULL` / empty input; otherwise a de-duplicated,
#' `NA`-dropped character vector.
#' @noRd
.validate_remove_urls <- function(remove_urls, arg_name = "remove_urls") {
  if (is.null(remove_urls) || length(remove_urls) == 0) {
    return(character(0))
  }
  if (!is.character(remove_urls) && !is.factor(remove_urls)) {
    stop("`", arg_name, "` must be a character vector of URLs or NULL.",
      call. = FALSE
    )
  }
  out <- as.character(remove_urls)
  unique(out[!is.na(out)])
}


#' Force removed URLs to HTTP 404 in the proposed pagerank() arguments
#'
#' Builds (or extends) the proposed model's `status_df` so every removed URL is
#' marked `404`, overriding any real crawled status it carried. Rows for
#' non-removed URLs are preserved. Uses the caller's resolved `status_url_col` /
#' `status_col` (defaulting to `"url"` / `"status_code"`, matching `pagerank()`)
#' so a supplied status table and the synthetic dead rows share a schema. A
#' robots.txt or noindex row would outrank the 404, so the statuses of removed
#' URLs in `indexability_df` are cleared. This mutates the proposed arguments
#' only. Match on edge keys, but pass the raw
#' URLs to `pagerank()` so it cleans them only once (decoding a path twice
#' can identify a different page).
#' @noRd
.apply_removed_status <- function(proposed_args, remove_urls,
                                  remove_keys, edge_key) {
  if (length(remove_urls) == 0) {
    return(proposed_args)
  }
  # Resolve abbreviations before writing full names so the original
  # arguments cannot fall through pagerank()'s ... to the solver.
  proposed_args <- .simulate_bind_pagerank_args(proposed_args)
  preset <- .pr_resolve_preset(proposed_args[["preset"]])
  setting <- function(name) {
    if (name %in% names(proposed_args)) {
      return(proposed_args[[name]])
    }
    preset[[name]]
  }
  url_col <- setting("status_url_col")
  code_col <- setting("status_col")
  if (is.null(url_col)) {
    url_col <- "url"
  }
  if (is.null(code_col)) {
    code_col <- "status_code"
  }

  synth <- stats::setNames(
    list(as.character(remove_urls), rep(404L, length(remove_urls))),
    c(url_col, code_col)
  )
  synth <- data.frame(synth, check.names = FALSE)

  existing <- setting("status_df")
  if (is.null(existing) || nrow(existing) == 0) {
    proposed_args$status_df <- synth
  } else {
    keep <- !(edge_key(existing[[url_col]]) %in% remove_keys)
    retained <- existing[keep, , drop = FALSE]
    # Binding an integer 404 to a factor without that level produces NA.
    if (is.factor(retained[[code_col]])) {
      retained[[code_col]] <- as.character(retained[[code_col]])
    }
    proposed_args$status_df <- .rbind_aligned(retained, synth)
  }
  proposed_args$status_url_col <- url_col
  proposed_args$status_col <- code_col

  crawl <- setting("indexability_df")
  if (is.data.frame(crawl) && nrow(crawl) > 0) {
    column <- function(name) {
      if (is.null(setting(name))) formals(pagerank)[[name]] else setting(name)
    }
    state_col <- column("indexability_status_col")
    removed <- edge_key(crawl[[column("indexability_url_col")]]) %in%
      remove_keys
    # The rows stay: they also tell which pages were crawled.
    crawl[[state_col]] <- replace(as.character(crawl[[state_col]]), removed, "")
    proposed_args$indexability_df <- crawl
  }
  proposed_args
}


#' Redirect / link targets that are not yet nodes in the current graph
#'
#' Compares node keys (`keys$redirect` for redirect targets, `keys$edge` for
#' link targets and the graph's endpoints) and returns the first raw spelling
#' of each unknown node.
#' @noRd
.simulate_unknown_targets <- function(edge_list_df, redirect_urls_df,
                                      add_links_df, edge_from_col,
                                      edge_to_col, redirect_to_col, keys) {
  targets <- character(0)
  target_keys <- character(0)
  if (!is.null(redirect_urls_df) && nrow(redirect_urls_df) > 0) {
    raw <- as.character(redirect_urls_df[[redirect_to_col]])
    targets <- c(targets, raw)
    target_keys <- c(target_keys, keys$redirect(raw))
  }
  if (!is.null(add_links_df) && nrow(add_links_df) > 0) {
    raw <- as.character(add_links_df[[edge_to_col]])
    targets <- c(targets, raw)
    target_keys <- c(target_keys, keys$edge(raw))
  }
  present <- !is.na(targets)
  targets <- targets[present]
  target_keys <- target_keys[present]
  if (length(targets) == 0) {
    return(character(0))
  }
  known_nodes <- unique(keys$edge(c(
    as.character(edge_list_df[[edge_from_col]]),
    as.character(edge_list_df[[edge_to_col]])
  )))
  targets[!duplicated(target_keys) & !(target_keys %in% known_nodes)]
}


#' Apply the `on_unknown_target` policy to unknown targets
#' @noRd
.handle_unknown_targets <- function(unknown_targets, on_unknown_target) {
  if (length(unknown_targets) == 0 || on_unknown_target == "allow") {
    return(invisible(NULL))
  }
  msg <- paste0(
    "Change targets not present in the current graph ",
    "(modeled as new nodes): ", toString(unknown_targets), "."
  )
  if (on_unknown_target == "error") {
    stop(msg, call. = FALSE)
  }
  warning(msg, call. = FALSE)
  invisible(NULL)
}


#' Build the proposed edge list
#'
#' Applies, in order: strip retired redirect sources' outedges (retire, not
#' move), remove exact from+to pairs, then append added links (aligned to the
#' edge list's full schema so weighted / annotated columns survive). Matching is
#' on node keys (`edge_key()`), so a source or pair spelled differently from
#' its cleaned form still matches; the rows kept are the raw input rows.
#' @noRd
.build_proposed_edges <- function(edge_list_df, add_links_df, remove_links_df,
                                  redirect_source_keys, from_col, to_col,
                                  edge_key = as.character) {
  proposed_edges <- edge_list_df

  if (length(redirect_source_keys) > 0) {
    from_keys <- edge_key(proposed_edges[[from_col]])
    keep <- !(from_keys %in% redirect_source_keys)
    proposed_edges <- proposed_edges[keep, , drop = FALSE]
  }

  if (!is.null(remove_links_df) && nrow(remove_links_df) > 0) {
    remove_key <- paste0(
      edge_key(remove_links_df[[from_col]]), "\t",
      edge_key(remove_links_df[[to_col]])
    )
    current_key <- paste0(
      edge_key(proposed_edges[[from_col]]), "\t",
      edge_key(proposed_edges[[to_col]])
    )
    proposed_edges <- proposed_edges[!(current_key %in% remove_key), ,
      drop = FALSE
    ]
  }

  if (!is.null(add_links_df) && nrow(add_links_df) > 0) {
    add_links_df[[from_col]] <- .as_crawled(
      as.character(add_links_df[[from_col]]),
      as.character(proposed_edges[[from_col]]), edge_key
    )
    proposed_edges <- .rbind_aligned(proposed_edges, add_links_df)
  }

  proposed_edges
}


#' Spell added link sources as the crawl does
#'
#' Link position is ranked within each page as crawled, so an added link has to
#' join its page's list even when it spells the page differently. Of several
#' crawled spellings, it takes the page name itself, or else the one with the
#' most links, the first in alphabetical order on a tie.
#' @param crawled The source of every crawled link.
#' @noRd
.as_crawled <- function(urls, crawled, edge_key) {
  new <- which(!(urls %in% crawled))
  if (length(new) == 0L) {
    return(urls)
  }
  crawled <- crawled[!is.na(crawled)]
  spelling <- unique(crawled)
  key <- edge_key(spelling)
  n_links <- tabulate(match(crawled, spelling), length(spelling))
  first <- order(spelling != key, -n_links, spelling, method = "radix")
  at <- match(edge_key(urls[new]), key[first], incomparables = NA)
  urls[new] <- ifelse(is.na(at), urls[new], spelling[first][at])
  urls
}


#' Row-bind `add_df` onto `base_df`, keeping `base_df`'s columns
#'
#' Columns present in `base_df` but not in `add_df` are padded with `NA` on the
#' added rows; columns present only in `add_df` are dropped. This keeps a
#' weighted / Screaming Frog edge schema (nofollow, placement, weight, ...)
#' intact when a bare two-column set of links is added.
#' @noRd
.rbind_aligned <- function(base_df, add_df) {
  n <- nrow(add_df)
  cols <- names(base_df)
  filled <- stats::setNames(vector("list", length(cols)), cols)
  for (cn in cols) {
    filled[[cn]] <- if (cn %in% names(add_df)) add_df[[cn]] else rep(NA, n)
  }
  new_rows <- data.frame(filled, check.names = FALSE)
  rbind(base_df, new_rows)
}


#' Build the proposed redirect table (baseline overridden by the changeset)
#'
#' Any baseline redirect whose source appears in `redirect_urls_df` is dropped,
#' then the changeset rows are appended, so a changeset row for source A wins
#' over a prior redirect for A (create-or-override). Only the from/to columns
#' are carried forward. Sources are compared by node key (`redirect_key()`), so
#' a changeset row overrides a baseline redirect spelled differently.
#' @noRd
.build_proposed_redirects <- function(baseline_redirects, redirect_urls_df,
                                      from_col, to_col,
                                      redirect_key = as.character) {
  if (is.null(redirect_urls_df) || nrow(redirect_urls_df) == 0) {
    return(baseline_redirects)
  }

  ru <- redirect_urls_df[, c(from_col, to_col), drop = FALSE]
  if (is.null(baseline_redirects) || nrow(baseline_redirects) == 0) {
    return(ru)
  }

  sources <- redirect_key(ru[[from_col]])
  base_keep <- !(redirect_key(baseline_redirects[[from_col]]) %in% sources)
  base_kept <- baseline_redirects[base_keep, c(from_col, to_col), drop = FALSE]
  rbind(base_kept, ru)
}


#' Add the per-row `node_status` column to the comparison table
#'
#' A node retired via `remove_urls` is `removed-dead` (its proposed score is
#' residual absorbed mass en route to the waste sink, not earned authority). A
#' node absent from the baseline but present in the proposed model is a
#' `new-target` (a page the changeset introduced, carrying inbound authority it
#' did not earn in the baseline); every other node is `normal`. `removed-dead`
#' is assigned last so it wins for a URL that is somehow both. `remove_keys` are
#' the removed URLs as node keys, matched against the scored `node_name`s.
#' @noRd
.attach_node_status <- function(result, label_baseline, label_proposed,
                                remove_keys = character(0)) {
  base_col <- paste0("pagerank_", label_baseline)
  prop_col <- paste0("pagerank_", label_proposed)
  status <- rep("normal", nrow(result))
  is_new <- is.na(result[[base_col]]) & !is.na(result[[prop_col]])
  status[is_new] <- "new-target"
  if (length(remove_keys) > 0) {
    status[as.character(result[["node_name"]]) %in% remove_keys] <-
      "removed-dead"
  }
  result$node_status <- status
  result
}


#' Build the change manifest attached to the comparison output
#'
#' URLs are reported as the caller spelled them. `links_added` and
#' `links_removed` count the requested rows, not the edges they matched.
#' @noRd
.build_change_manifest <- function(redirect_urls_df, baseline_redirects,
                                   redirect_sources, remove_urls, add_links_df,
                                   remove_links_df, unknown_targets,
                                   redirect_from_col,
                                   redirect_key = as.character) {
  overrode <- character(0)
  if (length(redirect_sources) > 0 && !is.null(baseline_redirects) &&
    nrow(baseline_redirects) > 0 &&
    redirect_from_col %in% names(baseline_redirects)) {
    base_src <- redirect_key(baseline_redirects[[redirect_from_col]])
    overrode <- redirect_sources[redirect_key(redirect_sources) %in% base_src]
  }
  list(
    redirects_applied = redirect_urls_df,
    redirects_overrode = overrode,
    urls_removed = remove_urls,
    links_added = if (is.null(add_links_df)) 0L else nrow(add_links_df),
    links_removed = if (is.null(remove_links_df)) 0L else nrow(remove_links_df),
    unknown_targets = unknown_targets
  )
}
