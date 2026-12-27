#' @title Audit Redirect Rules
#' @description Analyzes a redirect data frame and returns a diagnostic report
#'   covering chain lengths, loops, conflicting sources, self-referencing
#'   redirects, and terminal destinations.
#'   The audit compares URLs as written. [pagerank()] cleans them first by
#'   default. Use [clean_url_columns()] with the same options before auditing
#'   raw tables, since cleaning can create or remove a conflict.
#'
#' @inheritParams resolve_redirect_urls
#' @param edge_list_df Optional data frame of edges. If provided, orphaned
#'   redirects (rules whose source URL does not appear in the edge list) are
#'   identified.
#' @param redirect_from_col Character, name of the source column in
#'   \code{redirects_df}. Default \code{"from"}.
#' @param redirect_to_col Character, name of the target column in
#'   \code{redirects_df}. Default \code{"to"}.
#' @param edge_from_col Character, name of the source column in
#'   \code{edge_list_df}. Default \code{"from"}.
#' @param edge_to_col Character, name of the target column in
#'   \code{edge_list_df}. Default \code{"to"}.
#'
#' @return A list with class \code{"redirect_audit"} containing:
#'   \describe{
#'     \item{n_rules}{Total number of redirect rules (after NA removal).}
#'     \item{n_self_refs}{Number of self-referencing redirects (from == to).}
#'     \item{self_refs}{Data frame of self-referencing redirects.}
#'     \item{n_conflicts}{Number of source URLs with conflicting targets.}
#'     \item{conflicts}{Data frame listing each conflicting source and its
#'       distinct targets.}
#'     \item{n_loops}{Number of redirect loops detected.}
#'     \item{loops}{List of character vectors, each describing a cycle path.}
#'     \item{chains}{One row per source, with \code{from}, \code{to_final},
#'       \code{chain_length} and \code{in_loop} (whether the source is in a
#'       loop).}
#'     \item{max_chain_length}{Maximum chain length found.}
#'     \item{orphaned_redirects}{Data frame of redirect sources not found in
#'       the edge list. An empty table leaves all rules orphaned. Omitting
#'       \code{edge_list_df} gives \code{NULL}.}
#'   }
#'
#' @export
#' @examples
#' redirects <- data.frame(
#'   from = c("A", "B", "C", "D", "D", "E"),
#'   to = c("B", "C", "final", "X", "Y", "E")
#' )
#' audit <- audit_redirects(redirects)
#' print(audit)
#'
#' # With an edge list to detect orphaned redirects
#' edges <- data.frame(from = "Z", to = "A")
#' audit2 <- audit_redirects(redirects, edge_list_df = edges)
#' audit2$orphaned_redirects
audit_redirects <- function(redirects_df,
                            edge_list_df = NULL,
                            redirect_from_col = "from",
                            redirect_to_col = "to",
                            edge_from_col = "from",
                            edge_to_col = "to") {
  result <- .audit_signal(
    signal_df = redirects_df,
    edge_list_df = edge_list_df,
    from_col = redirect_from_col,
    to_col = redirect_to_col,
    edge_from_col = edge_from_col,
    edge_to_col = edge_to_col,
    what = "redirects_df"
  )
  class(result) <- "redirect_audit"
  result
}


# --- Internal: neutral, signal-agnostic audit core ---

#' Audit a single URL fold signal (redirects or canonicals)
#'
#' Signal-agnostic engine shared by [audit_redirects()] and
#' [audit_canonicals()]: computes rule counts, self-references, conflicting
#' sources, cycles, chain
#' lengths, and (optionally) orphaned rules against an edge list. Knows nothing
#' about whether the pairs are 3xx redirects or declared canonicals; callers
#' attach the appropriate S3 class.
#'
#' @param signal_df Data frame of (from, to) pairs for one signal.
#' @param edge_list_df Optional edge list for orphan detection.
#' @param from_col,to_col Column names in `signal_df`.
#' @param edge_from_col,edge_to_col Column names in `edge_list_df`.
#' @param what Label used in validation error messages (e.g. `"redirects_df"`).
#' @param fold How the signal folds, from `.fold_signal()`, for `n_loops`,
#'   `loops`, `chains` and `max_chain_length`. By default the first target of
#'   each page counts and loops are cut, whatever scoring would do.
#' @return An unclassed list with the audit fields (see [audit_redirects()]).
#' @noRd
.audit_signal <- function(signal_df,
                          edge_list_df = NULL,
                          from_col = "from",
                          to_col = "to",
                          edge_from_col = "from",
                          edge_to_col = "to",
                          what = "redirects_df",
                          fold = NULL) {
  redirects_df <- signal_df
  redirect_from_col <- from_col
  redirect_to_col <- to_col

  .audit_validate_inputs(
    redirects_df, redirect_from_col, redirect_to_col, what
  )
  .require_columns(
    edge_list_df, "edge_list_df", c(edge_from_col, edge_to_col),
    "Name yours in `edge_from_col` and `edge_to_col`."
  )

  result <- list()

  # --- Clean: remove NAs and blanks ---
  sources <- .blank_as_na(redirects_df[[redirect_from_col]])
  targets <- .blank_as_na(redirects_df[[redirect_to_col]])
  valid <- !is.na(sources) & !is.na(targets)
  sources <- sources[valid]
  targets <- targets[valid]
  result$n_rules <- length(sources)

  if (result$n_rules == 0) {
    return(.audit_empty_result())
  }

  if (is.null(fold)) {
    fold <- .fold_signal(sources, targets, "first_wins", "prune_loop")
  }
  .audit_signal_analysis(
    result, sources, targets, edge_list_df, edge_from_col, edge_to_col, fold
  )
}

#' Compute the self-ref / conflict / loop / orphan audit fields.
#'
#' Extends `result` (which already carries `n_rules`) with the remaining audit
#' fields in the original order and returns it. Assumes at least one rule.
#' @noRd
.audit_signal_analysis <- function(result, sources, targets, edge_list_df,
                                   edge_from_col, edge_to_col, fold) {
  # --- Self-referencing redirects ---
  self_ref_mask <- sources == targets
  result$n_self_refs <- sum(self_ref_mask)
  result$self_refs <- data.frame(
    from = sources[self_ref_mask], to = targets[self_ref_mask]
  )

  # Work with non-self-ref redirects for remaining analysis
  clean_sources <- sources[!self_ref_mask]
  clean_targets <- targets[!self_ref_mask]

  # --- Conflicting sources ---
  conflicts <- .audit_conflicts(clean_sources, clean_targets)
  result$n_conflicts <- conflicts$n_conflicts
  result$conflicts <- conflicts$conflicts

  # --- Loops and chains, as folding found them ---
  graph_res <- .audit_loops_and_chains(unique(clean_sources), fold)
  result$n_loops <- graph_res$n_loops
  result$loops <- graph_res$loops
  result$chains <- graph_res$chains
  result$max_chain_length <- graph_res$max_chain_length

  # --- Orphaned redirects ---
  result$orphaned_redirects <- .audit_orphans(
    clean_sources, clean_targets, edge_list_df, edge_from_col, edge_to_col
  )

  result
}


#' Validate `.audit_signal()` inputs
#'
#' Preserves the original validation order and error-message text verbatim.
#' @noRd
.audit_validate_inputs <- function(redirects_df, redirect_from_col,
                                   redirect_to_col, what) {
  if (!is.data.frame(redirects_df)) {
    stop("`", what, "` must be a data frame.", call. = FALSE)
  }
  if (nrow(redirects_df) > 0) {
    if (!all(c(redirect_from_col, redirect_to_col) %in% names(redirects_df))) {
      stop("`", what, "` must have '", redirect_from_col, "' and '",
        redirect_to_col, "' columns.",
        call. = FALSE
      )
    }
  }
  invisible(NULL)
}


#' Empty audit result (used when no valid rules remain)
#' @noRd
.audit_empty_result <- function() {
  list(
    n_rules = 0L,
    n_self_refs = 0L,
    self_refs = data.frame(from = character(0), to = character(0)),
    n_conflicts = 0L,
    conflicts = data.frame(
      source = character(0),
      targets = character(0),
      n_targets = integer(0)
    ),
    n_loops = 0L,
    loops = list(),
    chains = data.frame(
      from = character(0), to_final = character(0),
      chain_length = integer(0)
    ),
    max_chain_length = 0L,
    orphaned_redirects = data.frame(
      from = character(0),
      to = character(0)
    )
  )
}


#' Conflicting-source analysis for `.audit_signal()`
#' @return list(n_conflicts, conflicts)
#' @noRd
.audit_conflicts <- function(clean_sources, clean_targets) {
  empty <- data.frame(
    source = character(0),
    targets = character(0),
    n_targets = integer(0)
  )
  several <- .several_targets(clean_sources, clean_targets)
  if (nrow(several) == 0L) {
    return(list(n_conflicts = 0L, conflicts = empty))
  }
  conflict_rows <- lapply(.targets_by_page(several), function(tgts) {
    data.frame(targets = toString(tgts), n_targets = length(tgts))
  })
  list(
    n_conflicts = length(conflict_rows),
    conflicts = data.frame(
      source = names(conflict_rows), do.call(rbind, unname(conflict_rows))
    )
  )
}


#' The targets of every page in `.several_targets()`, in a list named by page
#' @noRd
.targets_by_page <- function(several) {
  pages <- unique(several$from)
  stats::setNames(split(several$to, match(several$from, pages)), pages)
}


#' Loops and chains for `.audit_signal()`
#' @param pages The pages with a rule.
#' @param fold From `.fold_signal()`. A page that ends at one of its `open`
#'   pages gets no final page and no chain length.
#' @return list(n_loops, loops, chains, max_chain_length)
#' @noRd
.audit_loops_and_chains <- function(pages, fold) {
  at <- match(pages, names(fold$map))
  to_final <- .leave_open(
    stats::setNames(.apply_fold_map(pages, fold$map), pages), fold$open
  )
  chain_length <- unname(fold$n_hops)[at]
  chain_length[is.na(at)] <- 0L
  chain_length[is.na(to_final)] <- NA_integer_
  loops <- as.list(.loop_paths(fold$hops))
  list(
    n_loops = length(loops),
    loops = loops,
    chains = data.frame(
      from = pages, to_final = unname(to_final), chain_length = chain_length,
      in_loop = pages %in% fold$hops$from[!is.na(fold$hops$loop)]
    ),
    max_chain_length = max(chain_length, 0L, na.rm = TRUE)
  )
}


#' Orphaned-redirect detection against an edge list
#' @noRd
.audit_orphans <- function(clean_sources, clean_targets, edge_list_df,
                           edge_from_col, edge_to_col) {
  if (is.null(edge_list_df)) {
    return(NULL)
  }
  edge_urls <- unique(c(
    as.character(edge_list_df[[edge_from_col]]),
    as.character(edge_list_df[[edge_to_col]])
  ))
  edge_urls <- edge_urls[!is.na(edge_urls)]
  orphan_mask <- !(clean_sources %in% edge_urls)
  # Deduplicate orphans
  orphan_df <- data.frame(
    from = clean_sources[orphan_mask],
    to = clean_targets[orphan_mask]
  )
  # paste0() with the tab as a value would give one key for a table without
  # rows, and so a row of NA.
  orphan_key <- paste(orphan_df$from, orphan_df$to, sep = "\t")
  orphan_df[!duplicated(orphan_key), , drop = FALSE]
}


#' @export
print.redirect_audit <- function(x, ...) {
  .print_signal_audit(x, "Redirect", "redirects")
}


#' Print the audit of one signal
#' @param title,rules What the signal and its rules are called.
#' @noRd
.print_signal_audit <- function(x, title, rules) {
  count <- function(label, n) cat(formatC(label, width = -32L), n, "\n")
  section <- function(name, table) {
    cat("\n---", name, "---\n")
    print(table, row.names = FALSE)
  }
  cat("===", title, "Audit Report ===\n\n")
  cat("Total rules (after NA removal):", x$n_rules, "\n")
  count(paste0("Self-referencing ", rules, ":"), x$n_self_refs)
  count("Conflicting sources:", x$n_conflicts)
  count(paste(title, "loops:"), x$n_loops)
  count("Max chain length:", x$max_chain_length)

  if (x$n_self_refs > 0) {
    section(paste("Self-referencing", rules), x$self_refs)
  }
  if (x$n_conflicts > 0) section("Conflicting sources", x$conflicts)
  if (x$n_loops > 0) {
    cat("\n--- Loops ---\n")
    for (path in x$loops) cat("  ", path, "\n")
  }
  if (.df_has_rows(x$orphaned_redirects)) {
    cat(
      "\nOrphaned", rules, "(not in edge list):",
      nrow(x$orphaned_redirects), "\n"
    )
  }
  long <- x$chains[which(x$chains$chain_length > 1), , drop = FALSE]
  if (nrow(long) > 0) section("Long chains (>1 hop)", long)
  invisible(x)
}
