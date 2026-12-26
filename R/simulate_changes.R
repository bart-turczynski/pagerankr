#' @title Simulate the PageRank Impact of Link and Redirect Changes
#' @description Compares PageRank before and after proposed changes to the link
#'   graph, at both the edge level (adding/removing links) and the URL level
#'   (retiring a page, repointing a redirect or removing one).
#'   The whole graph is recomputed and a before/after table is returned;
#'   interpretation is left to the caller. This is a faithful recompute
#'   primitive, not a ranking or target-optimization engine.
#'
#' @param edge_list_df A data frame with the current links, one row per link,
#'   in the columns \code{from} and \code{to}.
#' @param add_links_df Optional data frame of links to add, with columns
#'   \code{from} and \code{to}. Columns present in
#'   \code{edge_list_df} but absent here are padded with \code{NA} on the added
#'   rows, so weighted / annotated edge lists keep their schema.
#'   With \code{position_col} in \code{\link{link_weights}()}, an added link is
#'   ranked among the links its page has in the crawl, even when the page is
#'   spelled differently there.
#'   Of several crawled spellings it joins the page name itself, or else the
#'   one with the most links.
#'   Default \code{NULL}.
#' @param remove_links_df Optional data frame of links to remove. Matching is
#'   by \code{from} and \code{to}, its two columns, with the address that is
#'   in the link, not the page that it redirects to. Default \code{NULL}.
#'
#'   Every changeset URL (link endpoints, redirect sources and targets,
#'   \code{remove_urls}) is matched on the node identity \code{pagerank()}
#'   scores: cleaned through the same \code{rurl_params} profile when
#'   \code{clean_urls} is on, raw otherwise. So
#'   \code{"https://EXAMPLE.com/a"} matches the node
#'   \code{"https://example.com/a"} under the default cleaning.
#'
#'   A warning lists unmatched \code{remove_urls} entries and
#'   \code{redirect_urls_df} sources once per node, using the first spelling.
#'   Others name links in \code{remove_links_df} that no link matches, and
#'   links in \code{add_links_df} that the proposed model leaves out, and why.
#'   These warnings are independent of \code{on_unknown_target}. The manifest
#'   still records the requested changes.
#' @param redirect_urls_df Optional two-column \code{from}/\code{to} data frame
#'   of URL-level redirects to model. Each row retires the \code{from} URL and
#'   sends its inbound authority to \code{to} at 100\% pass-through. Retire
#'   semantics: the live source's own outbound links are \strong{stripped}
#'   before folding. We ignore links on a redirect, so the target inherits the
#'   source's inbound authority only, never its outlinks. A row for source
#'   \code{A} \strong{overrides} any baseline redirect for \code{A}. Rows
#'   with a missing source or target are ignored. A redirect to the same
#'   node changes nothing and warns.
#'   Among the remaining rows, each source node must have one target node,
#'   even when \code{fold_rules} allows conflicting baseline
#'   redirects. Repeated redirects between the same two nodes are applied
#'   once and reported in the manifest using the first row's spelling.
#'   Default \code{NULL}.
#' @param remove_urls Optional character vector of URLs to model as removed
#'   (turned into HTTP 404s). Each removed URL keeps its inbound links -- other
#'   pages still point at it -- but now they flow into a dead page: authority
#'   arrives and \strong{evaporates} to the shared waste sink rather than
#'   redistributing across the site (dangle) or self-amplifying (self-loop). The
#'   page's own outbound links are dropped, and so are a redirect and a
#'   canonical of it. The node stays in the output holding
#'   the mass it absorbed once, flagged \code{"removed-dead"} in
#'   \code{node_status} so its residual score is never misread as earned
#'   authority. Under the hood this forces a \code{status_df} entry (HTTP
#'   \code{404}) into the proposed model only, and clears the page's statuses in
#'   \code{indexability_df} there; 4xx and 5xx are one class (no split). A URL
#'   appearing in both \code{remove_urls} and \code{redirect_urls_df} is an
#'   error (a page cannot be both a 301 and a 404). To also model cleaning up
#'   the inbound links, compose with \code{remove_links_df}. Default
#'   \code{NULL}.
#' @param redirects_df Optional data frame of existing redirects (baseline),
#'   with the columns \code{from} and \code{to}. Default \code{NULL}.
#' @param remove_redirects Optional character vector of baseline redirect
#'   sources. The proposed model drops all redirects from each matching
#'   source, using \code{clean_urls} and \code{rurl_params} for
#'   matching. Links and HTTP status stay unchanged. To replace a redirect
#'   with a 404, pass the source to \code{remove_urls}. To repoint a redirect,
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
#'   (e.g., \code{clean_urls}, \code{damping}, \code{nofollow_col},
#'   \code{indexability_df}, etc.).
#' @param label_baseline Label for the baseline model in the comparison output.
#'   Default \code{"baseline"}.
#' @param label_proposed Label for the proposed model in the comparison output.
#'   Default \code{"proposed"}.
#'
#' @return The output of \code{\link{compare_pagerank}} (per-node deltas,
#'   percentage changes, and rank changes between baseline and proposed) with an
#'   added \code{node_status} column: \code{"normal"} for a node present and
#'   live in both models, \code{"new-target"} for a node introduced by the
#'   changeset (present in the proposed model, absent from the baseline),
#'   \code{"gone"} for a node that only the baseline has, as when it redirects
#'   now or no link touches it any more, or \code{"removed-dead"} for a node
#'   retired via \code{remove_urls} (its proposed score is residual absorbed
#'   mass on the way to the waste sink, not earned authority).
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
#'   clean_urls = FALSE
#' )
#' print(result)
#' attr(result, "summary")
#'
#' # Retire the About page behind a redirect to Home
#' retire <- data.frame(from = "About", to = "Home")
#' simulate_changes(edges, redirect_urls_df = retire, clean_urls = FALSE)
#'
#' # Stop redirecting About to Home and keep the original links
#' simulate_changes(edges, redirects_df = retire, remove_redirects = "About",
#'   clean_urls = FALSE
#' )
#'
#' # Model the About page 404-ing: inbound authority flows in and evaporates
#' simulate_changes(edges, remove_urls = "About", clean_urls = FALSE)
simulate_changes <- function(edge_list_df,
                             add_links_df = NULL,
                             remove_links_df = NULL,
                             redirect_urls_df = NULL,
                             remove_urls = NULL,
                             redirects_df = NULL,
                             on_unknown_target = c("warn", "error", "allow"),
                             ...,
                             label_baseline = "baseline",
                             label_proposed = "proposed",
                             remove_redirects = NULL) {
  on_unknown_target <- .match_choice(on_unknown_target)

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
    c("edge_list_df", "redirects_df", ...names()),
    simulate_changes, c(add_redirects_df = "redirect_urls_df")
  )
  baseline_args <- c(
    list(edge_list_df = edge_list_df),
    # Left out when not given, so that a preset's table counts.
    if (!missing(redirects_df)) list(redirects_df = redirects_df),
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
#' `edge_list_df`; everything else is bound unchanged in both models (see
#' `.bind_pagerank()`), so they differ only by the changeset, which is written
#' into the bound proposed model.
#' @noRd
.simulate_changes_engine <- function(baseline_args,
                                     add_links_df, remove_links_df,
                                     redirect_urls_df, remove_urls = NULL,
                                     on_unknown_target,
                                     label_baseline, label_proposed,
                                     remove_redirects = NULL) {
  edge_list_df <- baseline_args$edge_list_df
  .require_columns(edge_list_df, "edge_list_df", c("from", "to"))
  # The settings of the baseline, and the keys pagerank() scores.
  baseline <- do.call(.bind_pagerank, baseline_args)
  keys <- .simulate_identity(baseline$frame)
  baseline_redirects <- keys$setting("redirects_df")
  .require_columns(baseline_redirects, "redirects_df", c("from", "to"))
  if (is.null(baseline_redirects) && !is.null(redirect_urls_df)) {
    # The changeset brings the first redirects. The baseline takes the same
    # `fold_rules`, which need a table.
    baseline_redirects <- .no_folds
  }
  baseline_canonicals <- keys$setting("canonicals_df")
  .require_columns(baseline_canonicals, "canonicals_df", c("from", "to"))
  # A change can take what shows how a page answers, so the rules that count
  # for it are settled before.
  drop <- keys$other_spelling_rules(baseline_redirects)
  baseline_redirects <- baseline_redirects[!drop[[1L]], , drop = FALSE]
  baseline_canonicals <- baseline_canonicals[!drop[[2L]], , drop = FALSE]
  baseline$frame$redirects_df <- baseline_redirects
  baseline$frame$canonicals_df <- baseline_canonicals

  # --- Validate the changeset ---
  .require_columns(add_links_df, "add_links_df", c("from", "to"))
  .require_columns(remove_links_df, "remove_links_df", c("from", "to"))
  remove_urls <- .validate_remove_urls(remove_urls)

  # --- Identity: match the changeset on the keys pagerank() scores ---
  # pagerank() cleans edge and redirect URLs (by default) before building the
  # graph, so every changeset URL is compared through the same profile;
  # otherwise a spelling that cleaning folds would silently match nothing.
  remove_keys <- keys$page(remove_urls)

  redirect_urls_df <- .validate_redirect_urls_df(redirect_urls_df, keys$page)
  redirect_sources <- as.character(redirect_urls_df[["from"]])
  redirect_source_keys <- keys$page(redirect_sources)
  removal <- .remove_baseline_redirects(
    baseline_redirects, remove_redirects, redirect_source_keys, keys$page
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

  # The pages of the links, only taken when needed: a large crawl takes a while.
  delayedAssign("crawled", keys$pairs(edge_list_df))
  once <- .show_notes_once()
  ready <- once(.prepare_run(baseline, every_rule = TRUE))

  # --- Unknown-target handling (warn / error / allow) ---
  unknown_targets <- .simulate_unknown_targets(
    redirect_urls_df, add_links_df, crawled, ready$prepared$graph, keys$page
  )
  .handle_unknown_targets(unknown_targets, on_unknown_target)
  .warn_unmatched_links(
    remove_links_df, crawled, ready$prepared$folding$fold_map, keys
  )

  # --- Build the proposed graph (order: redirect -> remove -> add links) ---
  proposed_edges <- .build_proposed_edges(
    edge_list_df, add_links_df, remove_links_df, redirect_source_keys,
    crawled, keys
  )
  # A page that is gone, or that redirects now, has no canonical any more, and
  # one that is gone doesn't redirect either.
  proposed_redirects <- .drop_rules_from(
    .build_proposed_redirects(removal$remaining, redirect_urls_df, keys$page),
    remove_keys, keys$page
  )
  proposed_canonicals <- .drop_rules_from(
    baseline_canonicals, c(remove_keys, redirect_source_keys), keys$page
  )

  # --- Recompute both models ---
  # The baseline keeps each page's real status; the proposed model forces the
  # removed URLs to 404 so pagerank()'s waste-sink mechanism strips their
  # outedges and evaporates their inbound authority (the first consumer of the
  # PAGE-qzskzcfd dead-class mechanism). Removal affects the proposed model.
  pr_baseline <- once(baseline$score(ready$prepared, ready$algo))
  proposed <- do.call(.bind_pagerank, baseline_args)
  proposed$frame$edge_list_df <- proposed_edges
  proposed$frame$redirects_df <- proposed_redirects
  proposed$frame$canonicals_df <- proposed_canonicals
  .apply_removed_status(proposed$frame, remove_urls, remove_keys, keys$page)
  # A change can take the last link of a crawled page.
  also_crawled <- c(
    as.character(edge_list_df[["from"]]), as.character(edge_list_df[["to"]]),
    as.character(redirect_urls_df[["to"]])
  )
  ready <- once(.prepare_run(
    proposed, also_crawled = also_crawled, every_rule = TRUE
  ))
  .warn_unscored_links(add_links_df, ready$prepared)
  pr_proposed <- once(proposed$score(ready$prepared, ready$algo))

  # --- Assemble output ---
  # `...` can name the two columns.
  cols <- names(pr_baseline)
  result <- compare_pagerank(
    pr_baseline, pr_proposed, node_col = cols[1L], pr_col = cols[2L],
    label_a = label_baseline, label_b = label_proposed
  )
  result <- .attach_node_status(
    result, paste0(cols[2L], "_", c(label_baseline, label_proposed)),
    remove_keys
  )

  attr(result, "proposed") <- pr_proposed
  manifest <- .build_change_manifest(
    redirect_urls_df, baseline_redirects, redirect_sources,
    remove_urls, add_links_df, remove_links_df, unknown_targets, keys$page
  )
  manifest$redirects_removed <- removal$removed
  attr(result, "manifest") <- manifest
  .warn_missing_sources(
    result, remove_keys, redirect_sources, redirect_source_keys,
    crawled, proposed_edges, keys, folds = list(
      before = list(baseline_redirects, baseline_canonicals),
      after = list(proposed_redirects, proposed_canonicals)
    )
  )
  result
}


# Check the union of both models, including pages introduced by the changeset.
# A missing output row alone is inconclusive: a fold or filter can hide a
# genuine endpoint. Only clean the inputs again for unresolved sources.
.warn_missing_sources <- function(result, remove_keys, redirect_sources,
                                  redirect_keys, crawled, proposed_edges,
                                  keys, folds) {
  manifest <- attr(result, "manifest")
  missing_remove <- !duplicated(remove_keys) &
    !remove_keys %in% result[[1L]]
  missing_redirect <- !redirect_keys %in% result[[1L]]
  if (!any(missing_remove) && !any(missing_redirect)) {
    return(invisible(NULL))
  }

  crawled <- unique(unlist(crawled))
  proposed <- keys$page(unique(c(
    as.character(proposed_edges[["from"]]), as.character(proposed_edges[["to"]])
  )))
  linked <- c(crawled, proposed)
  missing_remove <- missing_remove & !remove_keys %in% linked
  missing_redirect <- missing_redirect & !redirect_keys %in% linked

  # A fold can introduce a removed page before vids projects the result.
  # Its intermediate targets can also feed a redirect without a direct edge.
  if (any(missing_remove) || any(missing_redirect)) {
    targets <- keys$page(manifest$redirects_applied[["to"]])
    inputs <- .simulate_fold_inputs(crawled, proposed, targets, folds, keys)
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


#' The pages that folding adds to the graph of either model
#'
#' A page on the way of a fold is no node, only the last one is. But a redirect
#' can start from any of them, also on the way of a prior that is not injected.
#' @param crawled,proposed The pages on links before and after the change.
#' @param targets The pages that the redirects of the change lead to.
#' @param folds The redirects and the canonicals, `before` and `after` the
#'   change.
#' @param keys From `.simulate_identity()`.
#' @return A list: `nodes`, the pages that can be in a graph, and `sources`,
#'   those a redirect can start from.
#' @noRd
.simulate_fold_inputs <- function(crawled, proposed, targets, folds, keys) {
  rules <- keys$fold_rules()
  fold_for <- function(crawled, tables) {
    tables <- lapply(tables, keys$pairs)
    fold <- .compose_fold_map(tables[[1L]], tables[[2L]], rules = rules)
    done <- .classify_oos_folds(fold, crawled, rules)$fold_map
    fold$signal <- fold$signal[names(fold$map) %in% names(done)]
    fold$map <- done
    fold
  }
  before <- fold_for(crawled, folds$before)
  after <- fold_for(c(crawled, proposed, targets), folds$after)
  prior <- keys$setting("prior_df")
  prior_urls <- keys$page(prior[["url"]])

  injected <- if (keys$prior_rules()$inject_unmatched) prior_urls
  list(
    nodes = c(
      injected,
      .apply_fold_map(c(crawled, injected), before$map),
      .apply_fold_map(c(proposed, injected), after$map)
    ),
    sources = c(
      before$redirects$hops$from, prior_urls,
      .hops_taken(before, c(crawled, prior_urls))$to,
      .hops_taken(after, c(proposed, prior_urls))$to
    )
  )
}


#' Leave out the redirects or canonicals of some pages
#' @param rules A table with a `from` column, or `NULL`.
#' @param pages Page names.
#' @noRd
.drop_rules_from <- function(rules, pages, page_key) {
  if (length(pages) == 0L || !.df_has_rows(rules)) {
    return(rules)
  }
  rules[!(page_key(rules[["from"]]) %in% pages), , drop = FALSE]
}


#' Identity key function for matching a changeset against the graph
#'
#' Reads the settings of the bound baseline call and returns `page`, a function
#' mapping raw URLs to the node keys `pagerank()` will score through the
#' resolved `rurl_params` profile, and for the fold checks for missing sources
#' `pairs`, which gives a table of redirects or canonicals as node keys, the
#' lookup of any argument (`setting`), the redirects and canonicals that don't
#' count (`other_spelling_rules`), the rules for folding (`fold_rules`) and
#' those for the prior (`prior_rules`). With cleaning off a key is the raw
#' string.
#' @param frame From `.bind_pagerank()`, so names, short names and the preset
#'   count as they do in `pagerank()`.
#' @noRd
.simulate_identity <- function(frame) {
  setting <- function(name) get(name, envir = frame, inherits = FALSE)
  naming <- .page_naming(
    isTRUE(setting("clean_urls")), setting("rurl_params")
  )
  page <- function(x) .name_pages(x, naming)$page
  list(
    page = page,
    pairs = function(df) {
      data.frame(from = page(df[["from"]]), to = page(df[["to"]]))
    },
    setting = setting,
    other_spelling_rules = function(redirects) {
      .other_spelling_rules(
        list(redirects[["from"]], setting("canonicals_df")[["from"]]),
        setting("edge_list_df")[["from"]], setting("status_df"),
        setting("indexability_df"), naming
      )
    },
    fold_rules = function() {
      .fill_fold_rules(unclass(.as_fold_rules(setting("fold_rules"))))
    },
    prior_rules = function() {
      rules <- .as_prior_rules(setting("prior_rules"))
      .fill_settings("prior_rules", unclass(rules))
    }
  )
}


#' Validate `redirect_urls_df` and return one row per redirect source
#'
#' Compare node keys, keeping the first raw row of each pair for both the
#' proposed graph and the manifest. The changeset is always strict, even
#' when the baseline allows conflicting redirects.
#' @noRd
.validate_redirect_urls_df <- function(df, page_key) {
  .require_columns(df, "redirect_urls_df", c("from", "to"))
  if (!.df_has_rows(df)) {
    return(df)
  }

  sources <- page_key(df[["from"]])
  targets <- page_key(df[["to"]])

  # Match .fold_signal(): incomplete rows and self-references
  # neither retire the source nor compete with another destination for it.
  valid <- !is.na(sources) & !is.na(targets)
  same <- valid & sources == targets
  if (any(same)) {
    rows <- unique(paste0(
      "'", df[["from"]][same], "' -> '", df[["to"]][same], "'"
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


#' Force removed URLs to HTTP 404 in the proposed model
#'
#' Builds (or extends) the proposed model's `status_df` so every removed URL is
#' marked `404`, overriding any real crawled status it carried. Rows for
#' non-removed URLs are preserved. A robots.txt or noindex row would outrank
#' the 404, so the statuses of removed URLs in `indexability_df` are cleared.
#' This changes the proposed model's `frame` only. Match on page keys, but pass
#' the raw URLs to `pagerank()` so it cleans them only once (decoding a path
#' twice can identify a different page).
#' @noRd
.apply_removed_status <- function(frame, remove_urls, remove_keys, page_key) {
  if (length(remove_urls) == 0) {
    return(invisible(NULL))
  }
  frame$status_df <- .with_dead_pages(
    frame$status_df, remove_urls, remove_keys, page_key
  )
  crawl <- frame$indexability_df
  if (.df_has_rows(crawl)) {
    removed <- page_key(crawl[["url"]]) %in% remove_keys
    # The rows stay: they also tell which pages were crawled.
    crawl[["indexability_status"]] <- replace(
      as.character(crawl[["indexability_status"]]), removed, ""
    )
    frame$indexability_df <- crawl
  }
  invisible(NULL)
}


# A status table with the removed pages at 404, one row for each.
.with_dead_pages <- function(status_df, remove_urls, remove_keys, page_key) {
  dead <- data.frame(
    url = as.character(remove_urls),
    status_code = rep(404L, length(remove_urls))
  )
  if (!.df_has_rows(status_df)) {
    return(dead)
  }
  keep <- !(page_key(status_df[["url"]]) %in% remove_keys)
  retained <- status_df[keep, , drop = FALSE]
  # Binding an integer 404 to a factor without that level produces NA.
  if (is.factor(retained[["status_code"]])) {
    retained[["status_code"]] <- as.character(retained[["status_code"]])
  }
  .rbind_aligned(retained, dead)
}


#' Redirect / link targets that are not yet nodes in the current graph
#'
#' Compares node keys and returns the first raw spelling of each unknown node.
#' @param crawled The pages of the links, from `keys$pairs()`.
#' @param graph The graph of the baseline, from `.prepare_run()`. A redirect
#'   can lead to a page there that no link names.
#' @noRd
.simulate_unknown_targets <- function(redirect_urls_df, add_links_df, crawled,
                                      graph, page_key) {
  targets <- c(
    as.character(redirect_urls_df[["to"]]), as.character(add_links_df[["to"]])
  )
  target_keys <- page_key(targets)
  present <- !is.na(targets)
  targets <- targets[present]
  target_keys <- target_keys[present]
  if (length(targets) == 0) {
    return(character(0))
  }
  known <- c(unlist(crawled), graph$vertices_df[[graph$node_col]])
  targets[!duplicated(target_keys) & !(target_keys %in% known)]
}


#' Warn about the links to remove that no link of the crawl matches
#'
#' The results name the page behind a redirect, and the crawl the address in the
#' link. So a link that would match behind redirects gets a hint.
#' @param crawled The pages of the links, from `keys$pairs()`.
#' @param map The fold map of the baseline.
#' @noRd
.warn_unmatched_links <- function(remove_links_df, crawled, map, keys) {
  if (!.df_has_rows(remove_links_df)) {
    return(invisible(NULL))
  }
  pair_of <- function(pages, map = NULL) {
    paste(
      .apply_fold_map(pages$from, map), .apply_fold_map(pages$to, map),
      sep = "\t"
    )
  }
  given <- keys$pairs(remove_links_df)
  missing <- which(!(pair_of(given) %in% pair_of(crawled)))
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  behind <- pair_of(given, map)[missing] %in% pair_of(crawled, map)
  warning(
    "Found no matching link for `remove_links_df`: ",
    .show_links(remove_links_df[missing, , drop = FALSE]), ".",
    if (any(behind)) {
      paste(
        " Give the address in the link, not the page that it redirects to or",
        "that its canonical names."
      )
    },
    call. = FALSE
  )
}


#' Warn about the added links that the proposed model leaves out
#' @param prepared From `.prepare_run()`, for the proposed model.
#' @noRd
.warn_unscored_links <- function(add_links_df, prepared) {
  if (!.df_has_rows(add_links_df)) {
    return(invisible(NULL))
  }
  pages <- list2DF(lapply(
    add_links_df[c("from", "to")], .fold_prior_urls, prepared$folding
  ))
  scored <- prepared$graph$edge_list_df
  left_out <- which(!(
    paste(pages$from, pages$to, sep = "\t") %in%
      paste(scored$from, scored$to, sep = "\t")
  ))
  why <- .why_unscored(
    add_links_df[left_out, , drop = FALSE], pages[left_out, , drop = FALSE],
    prepared
  )
  found <- vapply(unique(why[!is.na(why)]), function(reason) {
    links <- add_links_df[left_out[why %in% reason], , drop = FALSE]
    paste0(.show_links(links), " (", reason, ")")
  }, "")
  if (length(found) > 0L) {
    warning(
      "The proposed model leaves out links of `add_links_df`: ",
      paste(found, collapse = "; "), ".",
      call. = FALSE
    )
  }
  invisible(NULL)
}


#' Say why links are not in the graph
#' @param links Rows of `add_links_df`.
#' @param pages Their `from` and `to` as page names, folded.
#' @inheritParams .warn_unscored_links
#' @return A reason per link, `NA` for one whose score goes to a sink instead.
#' @noRd
.why_unscored <- function(links, pages, prepared) {
  config <- prepared$config
  states <- prepared$states
  # The page that the walk leaves, and the one it goes to.
  walk <- if (config$reverse) pages[c("to", "from")] else pages
  leaving <- prepared$folding$leaving

  # Of several reasons the last one here counts.
  why <- rep("outside the domains or hosts to keep", nrow(links))
  why[walk[[2L]] %in% leaving] <- NA
  nofollow <- .nofollow_flag(links, config$nofollow_col)
  if (config$nofollow_action != "keep" && any(nofollow)) {
    why[nofollow] <-
      if (config$nofollow_action == "drop") "a nofollow link" else NA
  }
  why[which(pages$from == pages$to)] <- "from a page to itself"
  why[walk[[1L]] %in% leaving] <- "from a page that redirects out of the crawl"
  why[walk[[1L]] %in% unlist(states[c(
    "noindex_urls", "robots_blocked_urls", "status_dead_urls"
  )])] <- "from a page that is noindex, blocked or dead"
  why[is.na(pages$from) | is.na(pages$to)] <- "without both pages"

  accepted <- config$placement$accepted_placements
  if (!is.null(accepted)) {
    column <- config$placement$placement_col
    region <- links[[column]]
    if (is.null(region)) region <- rep(NA, nrow(links))
    region <- .pr_ascii_lower(trimws(as.character(region)))
    why[!(region %in% accepted)] <- sprintf(
      "in no accepted region; name it in the column `%s`", column
    )
  }
  why
}


#' Write out links as given: a -> b, c -> d
#' @noRd
.show_links <- function(links) {
  toString(paste(links[["from"]], "->", links[["to"]]))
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
#' on node keys (`page_key()`), so a source or pair spelled differently from
#' its cleaned form still matches; the rows kept are the raw input rows.
#' @param crawled The pages of the links, from `keys$pairs()`.
#' @noRd
.build_proposed_edges <- function(edge_list_df, add_links_df, remove_links_df,
                                  redirect_source_keys, crawled, keys) {
  page_key <- keys$page
  gone <- logical(nrow(edge_list_df))
  if (length(redirect_source_keys) > 0) {
    gone <- crawled$from %in% redirect_source_keys
  }
  if (.df_has_rows(remove_links_df)) {
    pair_key <- function(pages) paste(pages$from, pages$to, sep = "\t")
    gone <- gone | pair_key(crawled) %in% pair_key(keys$pairs(remove_links_df))
  }
  proposed_edges <- edge_list_df[!gone, , drop = FALSE]

  if (!is.null(add_links_df) && nrow(add_links_df) > 0) {
    add_links_df[["from"]] <- .as_crawled(
      as.character(add_links_df[["from"]]),
      as.character(proposed_edges[["from"]]), page_key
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
.as_crawled <- function(urls, crawled, page_key) {
  new <- which(!(urls %in% crawled))
  if (length(new) == 0L) {
    return(urls)
  }
  crawled <- crawled[!is.na(crawled)]
  spelling <- unique(crawled)
  key <- page_key(spelling)
  n_links <- tabulate(match(crawled, spelling), length(spelling))
  first <- .name_order(+(spelling != key), -n_links, spelling)
  at <- match(page_key(urls[new]), key[first], incomparables = NA)
  urls[new] <- ifelse(is.na(at), urls[new], spelling[first][at])
  urls
}


#' Row-bind `add_df` onto `base_df`, keeping `base_df`'s columns
#'
#' Columns present in `base_df` but not in `add_df` are padded with `NA` on the
#' added rows, of the column's own type even when `base_df` has no rows left;
#' columns present only in `add_df` are dropped. This keeps a
#' weighted / Screaming Frog edge schema (nofollow, placement, weight, ...)
#' intact when a bare two-column set of links is added.
#' @noRd
.rbind_aligned <- function(base_df, add_df) {
  n <- nrow(add_df)
  cols <- names(base_df)
  filled <- stats::setNames(vector("list", length(cols)), cols)
  for (cn in cols) {
    filled[[cn]] <- if (cn %in% names(add_df)) {
      add_df[[cn]]
    } else {
      base_df[[cn]][rep(NA_integer_, n)]
    }
  }
  rbind(base_df, list2DF(filled, n))
}


#' Build the proposed redirect table (baseline overridden by the changeset)
#'
#' Any baseline redirect whose source appears in `redirect_urls_df` is dropped,
#' then the changeset rows are appended, so a changeset row for source A wins
#' over a prior redirect for A (create-or-override). Only the from/to columns
#' are carried forward. Sources are compared by node key (`page_key()`), so
#' a changeset row overrides a baseline redirect spelled differently.
#' @noRd
.build_proposed_redirects <- function(baseline_redirects, redirect_urls_df,
                                      page_key) {
  if (is.null(redirect_urls_df) || nrow(redirect_urls_df) == 0) {
    return(baseline_redirects)
  }

  ru <- redirect_urls_df[, c("from", "to"), drop = FALSE]
  if (is.null(baseline_redirects) || nrow(baseline_redirects) == 0) {
    return(ru)
  }

  sources <- page_key(ru[["from"]])
  base_keep <- !(page_key(baseline_redirects[["from"]]) %in% sources)
  base_kept <- baseline_redirects[base_keep, c("from", "to"), drop = FALSE]
  rbind(base_kept, ru)
}


#' Add the per-row `node_status` column to the comparison table
#'
#' A node retired via `remove_urls` is `removed-dead` (its proposed score is
#' residual absorbed mass en route to the waste sink, not earned authority). A
#' node absent from the baseline but present in the proposed model is a
#' `new-target` (a page the changeset introduced, carrying inbound authority it
#' did not earn in the baseline), and one that only the baseline has is `gone`;
#' every other node is `normal`. `removed-dead` is assigned last so it wins for
#' a URL that is somehow both. `remove_keys` are the removed URLs as node keys,
#' matched against the scored nodes.
#' @param score_cols The score columns of the baseline and the proposed model.
#' @noRd
.attach_node_status <- function(result, score_cols,
                                remove_keys = character(0)) {
  before <- !is.na(result[[score_cols[1L]]])
  after <- !is.na(result[[score_cols[2L]]])
  status <- rep("normal", nrow(result))
  status[!before & after] <- "new-target"
  status[before & !after] <- "gone"
  if (length(remove_keys) > 0) {
    status[as.character(result[[1L]]) %in% remove_keys] <- "removed-dead"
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
                                   page_key) {
  overrode <- character(0)
  if (length(redirect_sources) > 0 && .df_has_rows(baseline_redirects)) {
    base_src <- page_key(baseline_redirects[["from"]])
    overrode <- redirect_sources[page_key(redirect_sources) %in% base_src]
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
