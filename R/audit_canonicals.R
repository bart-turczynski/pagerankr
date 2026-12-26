#' @title Audit Declared Canonical Links
#' @description Analyzes a `rel=canonical` data frame and returns a diagnostic
#'   report covering chain lengths, loops, conflicting sources (a page declaring
#'   multiple distinct canonicals), self-referencing canonicals, and terminal
#'   destinations.
#'   The audit compares URLs as written. [pagerank()] cleans them first by
#'   default. Use [clean_url_columns()] with the same options before auditing
#'   raw tables, since cleaning can create or remove a conflict.
#'
#'   Declared canonicals are an **advisory** signal, distinct from enforced 3xx
#'   redirects. To see how the two interact -- which one wins on a shared
#'   source,
#'   and which canonicals are ignored because their source also redirects -- use
#'   [audit_fold()].
#'
#' @inheritParams build_fold_map
#' @param canonicals_df A data frame of declared canonical links, pairing a
#'   source URL with the canonical it declares.
#' @param edge_list_df Optional data frame of edges. If provided, orphaned
#'   canonicals (sources not present in the edge list) are identified.
#' @param edge_from_col,edge_to_col From/to columns in `edge_list_df`. Default
#'   `"from"` / `"to"`.
#'
#' @return A list with class `"canonical_audit"` mirroring the structure of
#'   [audit_redirects()]: `n_rules`, `n_self_refs`, `self_refs`, `n_conflicts`,
#'   `conflicts`, `n_loops`, `loops`, `chains`, `max_chain_length`, and (when
#'   `edge_list_df` is given) `orphaned_redirects` (orphaned canonical sources).
#' @seealso [audit_redirects()], [audit_fold()], [build_fold_map()]
#' @export
#' @examples
#' canonicals <- data.frame(
#'   from = c("http://a?x=1", "http://b", "http://c"),
#'   to = c("http://a", "http://canon", "http://c")
#' )
#' audit_canonicals(canonicals)
audit_canonicals <- function(canonicals_df,
                             edge_list_df = NULL,
                             canonical_from_col = "from",
                             canonical_to_col = "to",
                             edge_from_col = "from",
                             edge_to_col = "to") {
  result <- .audit_signal(
    signal_df = canonicals_df,
    edge_list_df = edge_list_df,
    from_col = canonical_from_col,
    to_col = canonical_to_col,
    edge_from_col = edge_from_col,
    edge_to_col = edge_to_col,
    what = "canonicals_df"
  )
  class(result) <- "canonical_audit"
  result
}


#' @export
print.canonical_audit <- function(x, ...) {
  .print_signal_audit(x, "Canonical", "canonicals")
}


#' @title Combined Cross-Signal Fold Audit (Redirects + Canonicals)
#' @description Audits how 3xx **redirects** and declared **rel=canonical**
#'   links combine into a single fold map, under the same [fold_rules()] that
#'   [pagerank()] would get. It shows where every page ends, the pages that both
#'   redirect and declare a canonical, the canonicals ignored because their
#'   source also redirects, and every reason why scoring would stop.
#'
#'   Disagreements are never silently resolved -- they are always reported here,
#'   regardless of which rule decides the winner.
#'
#'   The audit compares URLs as they are written, while [pagerank()] cleans them
#'   first. Clean raw crawl tables with [clean_url_columns()] and the same
#'   settings before you audit them. Otherwise it can miss a problem, or name
#'   one that cleaning removes.
#'
#' @inheritParams build_fold_map
#' @param edge_list_df Optional edge list, passed to the per-signal audits for
#'   orphan detection.
#' @param edge_from_col,edge_to_col From/to columns in `edge_list_df`.
#'
#' @details
#' ## Where scoring would stop
#'
#' With the default rules, scoring stops at the first page with several targets
#' and at the first loop. The audit goes on. It names every such problem in
#' `problems` and reports the rest as usual. A page has `NA` as its final page
#' when a problem names it, or when its way ends at such a page. A problem can
#' hide another: whether `a` is on a loop can depend on which of its two targets
#' you keep. With `"break_arrow"`, so can the page where another loop ends. So
#' run the audit again once the listed ones are fixed.
#'
#' [audit_redirects()] and [audit_canonicals()] take no rules. They describe the
#' file: the first target of each page counts there, and loops are cut.
#'
#' @return A list with class `"fold_audit"` containing:
#'   \describe{
#'     \item{redirects}{An [audit_redirects()] result (or `NULL`), except that
#'       its loops and chains follow `fold_rules`. The chains go along redirects
#'       only.}
#'     \item{canonicals}{The same for [audit_canonicals()].}
#'     \item{conflicts}{Data frame of same-source redirect-vs-canonical cases:
#'       `source`, `redirect_to`, `canonical_to`, `disagrees`, `resolution`.
#'       `disagrees` is `NA` when a problem leaves one of the two open, and
#'       under `"error"` so is `resolution`.}
#'     \item{ignored_canonicals}{Data frame of canonicals dropped because their
#'       source also redirects (populated under `"redirect_wins"`).}
#'     \item{conflict_policy}{The rule for `conflicts` in effect.}
#'     \item{problems}{Character vector of the reasons why scoring would stop,
#'       such as "Scoring would stop: `a` maps to `b` and `c` in
#'       `redirects_df`." Empty when it would not.}
#'     \item{fold_map}{Data frame of every page that folds, with `from`, its
#'       final page `to` and the `signal` that folds it, as from
#'       [build_fold_map()]. `to` is `NA` for a page that a problem affects.
#'       `signal` is `NA` too for a page whose redirect and canonical don't
#'       agree under `"error"`.}
#'   }
#' @seealso [audit_redirects()], [audit_canonicals()], [build_fold_map()]
#' @export
#' @examples
#' redirects <- data.frame(from = "http://a", to = "http://b")
#' canonicals <- data.frame(from = "http://a", to = "http://d")
#' # a redirects to b but also declares canonical d => disagreement
#' audit_fold(redirects, canonicals)
#'
#' # With the default rules, two targets for one page stop pagerank().
#' redirects <- data.frame(from = c("a", "a", "x"), to = c("b", "c", "a"))
#' audit_fold(redirects)$problems
#' audit_fold(redirects, fold_rules = "lenient")$fold_map
audit_fold <- function(redirects_df = NULL,
                       canonicals_df = NULL,
                       edge_list_df = NULL,
                       redirect_from_col = "from",
                       redirect_to_col = "to",
                       canonical_from_col = "from",
                       canonical_to_col = "to",
                       fold_rules = "strict",
                       edge_from_col = "from",
                       edge_to_col = "to",
                       ...) {
  .check_no_dots(...names(), ...length(), "audit_fold")
  fold_rules <- .resolve_fold_rules(
    fold_rules, "audit_fold", redirects_df, canonicals_df,
    unused = "out_of_scope"
  )
  if (!is.null(redirects_df)) {
    .audit_validate_inputs(
      redirects_df, redirect_from_col, redirect_to_col, "redirects_df"
    )
  }
  if (!is.null(canonicals_df)) {
    .audit_validate_inputs(
      canonicals_df, canonical_from_col, canonical_to_col, "canonicals_df"
    )
  }

  fold <- .compose_fold_map(
    redirects_df = redirects_df,
    canonicals_df = canonicals_df,
    redirect_from_col = redirect_from_col,
    redirect_to_col = redirect_to_col,
    canonical_from_col = canonical_from_col,
    canonical_to_col = canonical_to_col,
    rules = fold_rules,
    report = TRUE
  )
  audit <- function(df, from_col, to_col, what, signal, class) {
    if (!.df_has_rows(df)) {
      return(NULL)
    }
    structure(
      .audit_signal(
        df, edge_list_df, from_col, to_col, edge_from_col, edge_to_col,
        what = what, fold = signal
      ),
      class = class
    )
  }
  fold_map <- .fold_map_data_frame(fold)
  attr(fold_map, "conflicts") <- attr(fold_map, "ignored_canonicals") <- NULL

  structure(
    list(
      redirects = audit(
        redirects_df, redirect_from_col, redirect_to_col,
        "redirects_df", fold$redirects, "redirect_audit"
      ),
      canonicals = audit(
        canonicals_df, canonical_from_col, canonical_to_col,
        "canonicals_df", fold$canonicals, "canonical_audit"
      ),
      conflicts = fold$conflicts,
      ignored_canonicals = fold$ignored_canonicals,
      conflict_policy = fold_rules$conflicts,
      problems = .fold_problems(fold, fold_rules),
      fold_map = fold_map
    ),
    class = "fold_audit"
  )
}


#' Say why scoring would stop, one sentence per reason
#' @param fold From `.compose_fold_map()` with `report`.
#' @param rules Every rule, from `.resolve_fold_rules()`.
#' @noRd
.fold_problems <- function(fold, rules) {
  disagree <- fold$conflicts[
    which(rules$conflicts == "error" & fold$conflicts$disagrees),
  ]
  found <- c(
    .signal_problems(
      fold$redirects, rules$duplicates, rules$loops, "`redirects_df`"
    ),
    .signal_problems(
      fold$canonicals, rules$canonical_duplicates, rules$canonical_loops,
      "`canonicals_df`"
    ),
    sprintf(
      "the redirect of `%s` leads to `%s`, but its canonical to `%s`",
      disagree$source, disagree$redirect_to, disagree$canonical_to
    ),
    .loop_problems(
      fold$joint, rules$loops, "`redirects_df` and `canonicals_df` together"
    )
  )
  sprintf("Scoring would stop: %s.", found)
}


#' Name the pages with several targets, and the loops, where they stop scoring
#' @param signal From `.fold_signal()`.
#' @param table What to call its table.
#' @noRd
.signal_problems <- function(signal, duplicates, loops, table) {
  several <- signal$duplicates
  if (!duplicates %in% .strict_duplicates) {
    several <- several[0L, ]
  }
  listed <- vapply(.targets_by_page(several), function(to) {
    to <- paste0("`", to, "`")
    last <- length(to)
    paste(toString(to[-last]), "and", to[last])
  }, "")
  c(
    sprintf("`%s` maps to %s in %s", names(listed), listed, table),
    .loop_problems(signal$hops, loops, table)
  )
}

.loop_problems <- function(hops, loops, table) {
  paths <- if (loops == "error") .loop_paths(hops)
  sprintf("%s is a loop in %s", paths, rep(table, length(paths)))
}


#' @export
print.fold_audit <- function(x, ...) {
  rules <- function(audit) if (is.null(audit)) 0L else audit$n_rules
  cat("=== Combined Fold Audit (redirects + canonicals) ===\n\n")
  cat("Conflict policy:", x$conflict_policy, "\n")
  cat("Redirect rules: ", rules(x$redirects), "\n")
  cat("Canonical rules:", rules(x$canonicals), "\n")
  cat(
    "Same-source disagreements:", sum(x$conflicts$disagrees, na.rm = TRUE),
    "\n"
  )
  cat(
    "Ignored canonicals (source also redirects):", nrow(x$ignored_canonicals),
    "\n"
  )

  shown <- utils::head(x$problems, 20L)
  if (length(shown) > 0L) {
    cat("\n--- Problems ---\n")
    cat(shown, sep = "\n")
    more <- length(x$problems) - length(shown)
    if (more > 0L) cat("... and", more, "more in `problems`\n")
  }
  if (nrow(x$conflicts) > 0L) {
    cat("\n--- Same-source redirect/canonical cases ---\n")
    print(x$conflicts, row.names = FALSE)
  }
  invisible(x)
}
