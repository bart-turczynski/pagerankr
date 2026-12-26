#' @title Build a Composed Fold Map from Redirects and Canonicals
#' @description Composes a single URL fold map from two distinct web signals --
#'   3xx **redirects** and declared **rel=canonical** links -- and reports, per
#'   folded URL, which signal caused the fold. This is the source of truth that
#'   [pagerank()] uses to fold edge endpoints and TIPR prior URLs.
#'
#'   The two signals are kept separate internally for auditability and resolved
#'   with their own duplicate/loop policies, then composed with explicit
#'   precedence (see Details). Self-referential pairs (self-redirects,
#'   self-canonicals) are dropped as no-ops.
#'
#' @param redirects_df Optional data frame of 3xx redirect rules, or `NULL`.
#' @param canonicals_df Optional data frame of declared rel=canonical links, or
#'   `NULL`. Each row pairs a source URL with the canonical it declares.
#' @param redirect_from_col,redirect_to_col From/to columns in `redirects_df`.
#'   Default `"from"` / `"to"`.
#' @param canonical_from_col,canonical_to_col From/to columns in
#'   `canonicals_df`. Default `"from"` / `"to"`.
#' @param fold_rules What to do with several targets, loops and disagreements:
#'   `"strict"` (default), `"lenient"` or the result of [fold_rules()].
#' @param ... Not used. An argument name from before version 0.2.0 stops with
#'   its new form.
#'
#' @details
#' ## Composition semantics
#'
#' 1. Resolve each signal separately, using its own duplicate and loop rules.
#' 2. For a page with both signals, `conflicts` selects which to follow when
#'    starting there. A chain already following one signal continues to
#'    its end. For example, with redirect A to B and canonicals X to A and
#'    A to C, `"redirect_wins"` sends A to B but X to C.
#' 3. At each end follow the other signal if present. Apply `loops` to
#'    mixed loops. With `conflicts = "error"`, compare final destinations.
#'
#' Inputs are expected to be **already canonicalized** to the node namespace
#' (e.g. via the same `rurl` profile used for edges). [pagerank()] cleans
#' redirects and canonicals before composing; call this directly only when your
#' URLs already share that namespace.
#'
#' @return A data frame with one row per folded source URL (rows where the URL
#'   actually changes), with columns:
#'   \describe{
#'     \item{from}{The source URL.}
#'     \item{to}{Its final composed representative.}
#'     \item{signal}{Which signal folded this source: `"redirect"` or
#'       `"canonical"`.}
#'   }
#'   The data frame additionally carries the cross-signal conflict tables as
#'   attributes `"conflicts"` and `"ignored_canonicals"` (see
#'   [audit_canonicals()] / `audit_fold()`).
#' @seealso [fold_rules()], [resolve_redirects()], [audit_canonicals()],
#'   [pagerank()]
#' @export
#' @examples
#' redirects <- data.frame(from = "http://a", to = "http://b")
#' canonicals <- data.frame(from = "http://c", to = "http://a")
#' # c declares canonical a, a redirects to b => c folds to b via both signals
#' build_fold_map(redirects, canonicals)
build_fold_map <- function(redirects_df = NULL,
                           canonicals_df = NULL,
                           redirect_from_col = "from",
                           redirect_to_col = "to",
                           canonical_from_col = "from",
                           canonical_to_col = "to",
                           fold_rules = "strict",
                           ...) {
  .check_no_dots(...names(), ...length(), "build_fold_map")
  fold_rules <- .resolve_fold_rules(
    fold_rules, "build_fold_map", redirects_df, canonicals_df,
    unused = "out_of_scope"
  )
  .require_fold_columns(
    redirects_df, "redirect", redirect_from_col, redirect_to_col
  )
  .require_fold_columns(
    canonicals_df, "canonical", canonical_from_col, canonical_to_col
  )

  fold <- .compose_fold_map(
    redirects_df = redirects_df,
    canonicals_df = canonicals_df,
    redirect_from_col = redirect_from_col,
    redirect_to_col = redirect_to_col,
    canonical_from_col = canonical_from_col,
    canonical_to_col = canonical_to_col,
    rules = fold_rules
  )

  .fold_map_data_frame(fold)
}


# --- Internal: compose redirect + canonical signals into one fold map ---

#' Compose redirect and canonical signals into a single terminal fold map
#'
#' The shared engine behind [build_fold_map()], [pagerank()] (edge + TIPR prior
#' folding), and [audit_fold()]. Folds redirects and canonicals on their own,
#' lets the rule for `conflicts` pick the signal of a page that has both, and
#' follows the result to idempotent terminal representatives.
#'
#' @inheritParams build_fold_map
#' @param rules Every rule, from `.resolve_fold_rules()`.
#' @param report Whether to go on where a rule would stop, for [audit_fold()].
#'   A page whose end depends on that rule then has `NA` as its final page.
#' @return A list with components:
#'   \describe{
#'     \item{map}{Named character vector (source -> representative) covering
#'       only sources whose URL actually changes. Idempotent: applying it to its
#'       own values is a no-op. Use `.apply_fold_map()` to fold URLs with it.}
#'     \item{signal}{Named character vector (source -> "redirect"|"canonical")
#'       over the same keys as `map`, in the same order.}
#'     \item{conflicts}{Data frame of same-source redirect-vs-canonical cases:
#'       source, redirect_to, canonical_to, disagrees, resolution.}
#'     \item{ignored_canonicals}{Data frame of canonicals dropped because their
#'       source also redirects (only populated under `"redirect_wins"`).}
#'     \item{redirects, canonicals}{What `.fold_signal()` made of each. Together
#'       with `signal` they hold the way of every page, see `.hops_taken()`.}
#'     \item{joint}{The last pass, as `hops` in `.fold_signal()`: a hop from
#'       each page to the next decision. Its loops are those
#'       that take both redirects and canonicals.}
#'   }
#' @noRd
.compose_fold_map <- function(redirects_df = NULL,
                              canonicals_df = NULL,
                              redirect_from_col = "from",
                              redirect_to_col = "to",
                              canonical_from_col = "from",
                              canonical_to_col = "to",
                              rules = .fill_fold_rules(),
                              report = FALSE) {
  redirects <- .fold_signal(
    redirects_df[[redirect_from_col]], redirects_df[[redirect_to_col]],
    rules$duplicates, rules$loops, report
  )
  canonicals <- .fold_signal(
    canonicals_df[[canonical_from_col]], canonicals_df[[canonical_to_col]],
    rules$canonical_duplicates, rules$canonical_loops, report
  )
  cases <- .conflicting_folds(redirects, canonicals, rules, report)
  start <- .choose_signals(
    redirects, canonicals, cases$conflicts$source, rules$conflicts
  )

  # Loops within a signal are gone by now. What is left are loops that take
  # both signals, and the rule for `loops` settles those too.
  open <- unique(c(redirects$open, canonicals$open, cases$open))
  joint <- start[!start$from %in% open, , drop = FALSE]
  joint <- .joint_steps(joint, redirects, canonicals, rules$loops, report)
  if (report && rules$loops == "error") {
    open <- c(open, joint$from[!is.na(joint$loop)])
  }
  end <- .leave_open(.follow_hops(joint)$page, open)
  end <- end[is.na(end) | end != names(end)]
  changed <- names(end)
  signal <- start$signal[match(changed, start$from)]
  signal[changed %in% cases$open] <- NA_character_
  list(
    map = end,
    signal = stats::setNames(signal, changed),
    conflicts = cases$conflicts,
    ignored_canonicals = cases$ignored,
    redirects = redirects,
    canonicals = canonicals,
    joint = joint
  )
}


# Keep the intermediate pages of a mixed loop. A hop through a page whose
# own choice differs must still follow the original signal to its end.
.joint_steps <- function(start, redirects, canonicals, loops, report) {
  paths <- list(redirect = redirects$hops, canonical = canonicals$hops)
  for (kind in c("redirect", "canonical")) {
    hops <- paths[[kind]]
    hops <- hops[hops$kept, , drop = FALSE]
    take <- start$signal == kind
    at <- match(start$from[take], hops$from)
    next_page <- hops$to[at]
    bypass <- !hops$from %in% start$from[take]
    if (any(bypass)) {
      onward <- .follow_hops(hops[bypass, , drop = FALSE])$page
      next_page <- .apply_fold_map(next_page, onward)
    }
    start$to[take] <- next_page
  }
  joint <- .settle_loops(start$from, start$to, loops, report = TRUE)
  joint$signal <- start$signal
  if (loops == "error" && !all(joint$kept)) {
    joint$label <- .joint_labels(joint, paths)
    if (!report) {
      stop("Redirect cycle detected: ", .loop_paths(joint)[1L], call. = FALSE)
    }
  }
  joint
}

# Spell out the steps through pages that choose the other signal when they
# start a chain of their own. Within either signal the path is acyclic.
.joint_labels <- function(joint, paths) {
  label <- joint$from
  for (kind in names(paths)) {
    at <- which(!joint$kept & joint$signal == kind)
    hops <- paths[[kind]]
    next_row <- match(hops$to, hops$from)
    first <- match(joint$from[at], hops$from)
    for (i in seq_along(at)) {
      j <- first[i]
      row <- at[i]
      while (hops$to[j] != joint$to[row]) {
        label[row] <- paste(label[row], hops$to[j], sep = " -> ")
        j <- next_row[j]
      }
    }
  }
  label
}

#' The pages a signal folds, those without a settled target included
#' @param fold From `.fold_signal()`.
#' @noRd
.folding_pages <- function(fold) {
  union(names(fold$map)[fold$map != names(fold$map)], fold$open)
}


#' Give no final page to open pages and to those that end at one
#' @param end Final pages, named by page.
#' @param open Pages without a settled target.
#' @noRd
.leave_open <- function(end, open) {
  if (length(open) == 0L) {
    return(end)
  }
  new <- setdiff(open, names(end))
  end <- c(end, stats::setNames(new, new))
  end[end %in% open | names(end) %in% open] <- NA_character_
  end
}


#' The first step of every folded page: its signal, and its end within that
#'
#' A page with both signals starts with the one that the rule for `conflicts`
#' picks. When the two agree under `"error"`, that is the redirect.
#' @param conflicts The pages with both.
#' @return A data frame with `from`, `to` and `signal`, redirects first.
#' @noRd
.choose_signals <- function(redirects, canonicals, conflicts, rule) {
  by_redirect <- .folding_pages(redirects)
  by_canonical <- .folding_pages(canonicals)
  if (rule == "canonical_wins") {
    by_redirect <- setdiff(by_redirect, conflicts)
  } else {
    by_canonical <- setdiff(by_canonical, conflicts)
  }
  data.frame(
    from = c(by_redirect, by_canonical),
    to = c(
      .apply_fold_map(by_redirect, redirects$map),
      .apply_fold_map(by_canonical, canonicals$map)
    ),
    signal = rep(
      c("redirect", "canonical"), c(length(by_redirect), length(by_canonical))
    )
  )
}


#' List the pages that both redirect and declare a canonical
#'
#' Compare both destinations after following both signals to their ends.
#'
#' @param redirects,canonicals From `.fold_signal()`.
#' @param rules Resolved fold rules, including the policy for mixed loops.
#' @param report Whether to go on instead. A page whose redirect or canonical is
#'   open has no known end there, so whether the two agree is `NA`.
#' @return A list with the data frames `conflicts` and `ignored`, and `open`,
#'   the pages `"error"` would have stopped at.
#' @noRd
.conflicting_folds <- function(redirects, canonicals, rules, report) {
  rule <- rules$conflicts
  source <- intersect(.folding_pages(redirects), .folding_pages(canonicals))
  redirect_map <- .leave_open(redirects$map, redirects$open)
  redirect_to <- .apply_fold_map(source, redirect_map)
  canonical_to <- .apply_fold_map(
    source, .leave_open(canonicals$map, canonicals$open)
  )
  disagrees <- logical(0)
  if (length(source)) {
    open <- union(redirects$open, canonicals$open)
    destination <- function(winner) {
      start <- .choose_signals(redirects, canonicals, source, winner)
      start <- start[!start$from %in% open, , drop = FALSE]
      joint <- .joint_steps(start, redirects, canonicals, rules$loops, TRUE)
      ends <- .leave_open(.follow_hops(joint)$page, open)
      .apply_fold_map(source, ends)
    }
    disagrees <- destination("redirect_wins") != destination("canonical_wins")
  }
  resolution <- switch(rule,
    redirect_wins = rep("redirect", length(source)),
    canonical_wins = rep("canonical", length(source)),
    error = as.character(ifelse(disagrees, "error", "redirect"))
  )
  conflicts <- data.frame(
    source, redirect_to, canonical_to, disagrees, resolution
  )

  stops <- rule == "error" & (is.na(disagrees) | disagrees)
  if (any(stops) && !report) {
    bad <- conflicts[stops, , drop = FALSE]
    stop(
      "Redirect/canonical conflict on ", nrow(bad),
      " source(s) under `conflicts = \"error\"` in `fold_rules`. First: '",
      bad$source[1], "' redirects to '", bad$redirect_to[1],
      "' but declares canonical '", bad$canonical_to[1], "'.",
      call. = FALSE
    )
  }
  ignored <- conflicts[
    rep(rule == "redirect_wins", length(source)),
    c("source", "canonical_to", "redirect_to")
  ]
  list(conflicts = conflicts, ignored = ignored, open = source[stops])
}


#' The hops that pages take on the way to their final page
#'
#' @param fold From `.compose_fold_map()`.
#' @param pages The pages that set out.
#' @return A data frame with `from`, `to` and `signal`, a row for every hop that
#'   any of them takes.
#' @noRd
.hops_taken <- function(fold, pages) {
  way <- .way_of(fold, pages)
  taken <- logical(nrow(way$hops))
  front <- way$first
  while (length(front) > 0L) {
    front <- unique(front[!is.na(front)])
    front <- front[!taken[front]]
    taken[front] <- TRUE
    front <- way$after[front]
  }
  way$hops[taken, , drop = FALSE]
}


#' How the hops of a fold follow one another
#'
#' A page starts with the signal that `signal` gives it and follows that one to
#' its end. Only there does the next page's own signal count: with
#' `"canonical_wins"`, a redirect that leads through a page with a canonical
#' still goes on along the redirects.
#'
#' @inheritParams .hops_taken
#' @return A list: `hops`, the kept hops of both signals as `from`, `to` and
#'   `signal`; `after`, for each its next hop, `NA` at an end; and `first`, for
#'   each of `pages` its first hop, `NA` for a page that stays.
#' @noRd
.way_of <- function(fold, pages) {
  kept <- lapply(fold[c("redirects", "canonicals")], function(signal) {
    signal$hops[signal$hops$kept, c("from", "to")]
  })
  size <- vapply(kept, nrow, 0L)
  hops <- rbind(kept$redirects, kept$canonicals)
  hops$signal <- rep(c("redirect", "canonical"), size)

  own <- which(hops$signal == fold$signal[match(hops$from, names(fold$signal))])
  first <- function(pages) own[match(pages, hops$from[own])]
  after <- c(
    match(kept$redirects$to, kept$redirects$from),
    match(kept$canonicals$to, kept$canonicals$from) + size[["redirects"]]
  )
  ends <- is.na(after)
  after[ends] <- first(hops$to[ends])
  # A mixed loop can be cut midway through an otherwise intact chain.
  cut <- fold$joint[!fold$joint$kept, , drop = FALSE]
  if (nrow(cut)) {
    at <- match(hops$from, cut$from)
    stop_at <- which(hops$signal == cut$signal[at])
    after[after %in% stop_at] <- NA_integer_
  }
  list(hops = hops, after = after, first = first(pages))
}

#' Error unless a non-empty fold table has the two columns the caller named.
#'
#' For the low-level functions, whose callers name the columns themselves.
#' Without them, every redirect or canonical would be ignored.
#' @param kind `"redirect"` or `"canonical"`, as the argument names begin.
#' @keywords internal
#' @noRd
.require_fold_columns <- function(df, kind, from_col, to_col) {
  .require_columns(
    df, paste0(kind, "s_df"), list(from_col, to_col),
    sprintf("Name yours in `%s_from_col` and `%s_to_col`.", kind, kind)
  )
}
