#' @title Rules for redirects and canonicals
#' @description Redirect and canonical tables from a crawl are rarely clean: a
#'   page has two targets, two pages redirect to each other, or a redirect and
#'   a canonical disagree. The rules say what happens then. Pass them to
#'   [pagerank()], [hits()], [salsa()] or one of the `resolve_*()` functions as
#'   `fold_rules`, which takes either a word or the result of this function:
#'
#'   * `fold_rules = "strict"` (the default) stops on a page with several
#'     targets and on a loop.
#'   * `fold_rules = "lenient"` takes the first target of such a page and leaves
#'     the pages of a loop as they are, for redirects and canonicals. It is
#'     short for `"first_wins"` in both `duplicates` rules below and
#'     `"prune_loop"` in both `loops` rules.
#'   * `fold_rules = fold_rules(...)` sets the rules one by one.
#'
#' @param duplicates What to do when a page redirects to several targets:
#'   \describe{
#'     \item{`"strict"`}{(default) Stop with an error. Rows that repeat one
#'       target are fine.}
#'     \item{`"first_wins"`}{Keep the first row of the page.}
#'     \item{`"last_wins"`}{Keep its last row.}
#'     \item{`"most_frequent"`}{Keep its most common target. The first row
#'       breaks a tie.}
#'     \item{`"prune_source"`}{Drop every redirect of the page.}
#'     \item{`"resolve_if_consistent"`}{The same as `"strict"`.}
#'   }
#' @param loops What to do when redirects form a loop:
#'   \describe{
#'     \item{`"error"`}{(default) Stop with an error that shows the loop.}
#'     \item{`"prune_loop"`}{Drop the redirects of the loop, so its pages stay
#'       as they are.}
#'     \item{`"break_arrow"`}{Keep the page of the loop that the most redirects
#'       point to, and drop only the redirects that lead away from it.}
#'   }
#'   The rule also covers a loop that takes both redirects and canonicals.
#' @param canonical_duplicates The same choices as `duplicates`, for a page
#'   that declares several canonicals. Follows `duplicates` unless set.
#' @param canonical_loops The same choices as `loops`, for a loop of
#'   canonicals. Follows `loops` unless set.
#' @param conflicts What to do when a page redirects and also declares a
#'   canonical:
#'   \describe{
#'     \item{`"redirect_wins"`}{(default) Follow the redirect. The canonical is
#'       ignored and listed by [audit_fold()], never moved to where the
#'       redirect leads.}
#'     \item{`"error"`}{Stop when the two lead to different pages.}
#'     \item{`"canonical_wins"`}{Follow the canonical. [audit_fold()] lists the
#'       page.}
#'   }
#' @param out_of_scope What [pagerank()] does with a page whose redirect or
#'   canonical leads to a URL that no link in the table touches, such as a
#'   staging crawl whose canonicals name the live site. Only link endpoints
#'   count, not the URLs of `indexability_df`.
#'   \describe{
#'     \item{`"relabel"`}{(default) Give the page that URL as its name. A
#'       message counts the pages that a canonical renames this way.}
#'     \item{`"keep"`}{Ignore the step that leads out, so the page keeps its
#'       crawled URL, in the links and in the prior. A redirect or canonical
#'       from one crawled page to another still counts, also when the page it
#'       leads to names a URL outside.}
#'     \item{`"leak"`}{Treat the page as gone from the site: what links pass to
#'       it leaves the graph. The amount is the leaked mass in the
#'       [transition_audit]. No walk starts on such a page. Its weight in
#'       `prior_df` is dropped, with a message, and the other pages share the
#'       starts.}
#'   }
#'   The audit lists these pages under each of the three.
#' @param ... Not used. An argument name from before version 0.2.0 stops with
#'   its new name.
#'
#' @details
#' ## What each function reads
#'
#' `duplicates` and `loops` work in every function that takes `fold_rules`. The
#' two canonical rules need a function that reads canonicals, `conflicts` one
#' that reads redirects as well, and `out_of_scope` works only in [pagerank()]
#' and the functions that pass their arguments on to it. A rule that a function
#' can't use is an error, and so is a rule whose table is missing, such as
#' `canonical_loops` without `canonicals_df`. The words `"strict"` and
#' `"lenient"` fit every function, with or without tables.
#'
#' ## With a preset
#'
#' The object holds only the rules you name. With `preset = "raw"`, which sets
#' `out_of_scope = "keep"`, `fold_rules = fold_rules(loops = "prune_loop")`
#' changes the rule for loops and leaves the preset's rule alone. So does
#' `"lenient"`, which names the four rules for several targets and loops.
#'
#' @return An object that holds the rules you named, for `fold_rules`.
#' @seealso [build_fold_map()] for how redirects and canonicals are combined,
#'   [audit_redirects()], [audit_canonicals()] and [audit_fold()] to find the
#'   pages these rules decide.
#' @export
#' @examples
#' links <- data.frame(from = c("A", "B", "C"), to = c("B", "C", "A"))
#' redirects <- data.frame(from = c("B", "B"), to = c("C", "D"))
#'
#' # B has two targets, so the default stops. Take the first one.
#' pagerank(links, redirects_df = redirects, fold_rules = "lenient")
#'
#' # Take the last one, and still stop on a loop.
#' pagerank(
#'   links,
#'   redirects_df = redirects,
#'   fold_rules = fold_rules(duplicates = "last_wins")
#' )
fold_rules <- function(
  duplicates = c(
    "strict",
    "first_wins",
    "last_wins",
    "most_frequent",
    "prune_source",
    "resolve_if_consistent"
  ),
  loops = c("error", "prune_loop", "break_arrow"),
  canonical_duplicates = duplicates,
  canonical_loops = loops,
  conflicts = c("redirect_wins", "error", "canonical_wins"),
  out_of_scope = c("relabel", "keep", "leak"),
  ...
) {
  .check_setting_names("fold_rules", ...names(), ...length())
  rules <- mget(.named_settings("fold_rules", match.call()))
  # `NULL` leaves a rule open, for callers that pass on what they were given.
  rules <- rules[!vapply(rules, is.null, NA)]
  .new_settings("fold_rules", .match_fold_rules(rules))
}

# An empty redirect or canonical table.
.no_folds <- data.frame(from = character(0), to = character(0))

# The choices for `duplicates` that stop on a page with several targets.
.strict_duplicates <- c("strict", "resolve_if_consistent")

# The rules only a function that reads canonicals can use.
.canonical_fold_rules <- c(
  "canonical_duplicates", "canonical_loops", "conflicts", "out_of_scope"
)

#' Match every rule in a list against its choices.
#' @keywords internal
#' @noRd
.match_fold_rules <- function(rules) {
  choices <- .fold_rule_choices()
  for (name in names(rules)) {
    rules[[name]] <- .match_setting(
      rules[[name]], choices[[name]], name, "fold_rules"
    )
  }
  rules
}

#' The choices of every rule, the default first, as the help page shows them.
#' @keywords internal
#' @noRd
.fold_rule_choices <- function() {
  signature <- formals(fold_rules)
  signature$canonical_duplicates <- signature$duplicates
  signature$canonical_loops <- signature$loops
  lapply(signature[names(signature) != "..."], eval, envir = baseenv())
}

#' Read a `fold_rules` argument: a word, or the result of `fold_rules()`.
#' @keywords internal
#' @noRd
.as_fold_rules <- function(value) {
  if (inherits(value, "fold_rules")) {
    return(.reread_settings("fold_rules", value))
  }
  word <- is.character(value) && length(value) == 1L
  if (!word || !value %in% c("strict", "lenient")) {
    stop(
      "`fold_rules` must be \"strict\", \"lenient\" or the result of ",
      "`fold_rules()`, such as `fold_rules(duplicates = \"first_wins\")`.",
      call. = FALSE
    )
  }
  rules <- if (value == "strict") {
    fold_rules("strict", "error", "strict", "error")
  } else {
    fold_rules("first_wins", "prune_loop", "first_wins", "prune_loop")
  }
  .as_general(rules)
}

#' Every rule for one call, with its value.
#'
#' Rules the caller named come first, then the canonical ones follow the
#' redirect ones, then the defaults.
#' @param value The `fold_rules` argument of the function the user called.
#' @param fun That function.
#' @param unused Rules it cannot use.
#' @param redirects_df,canonicals_df Its tables, `NULL` when not given.
#' @param tables What gives each table in `fun`, for messages.
#' @return A plain list with all six rules.
#' @keywords internal
#' @noRd
.resolve_fold_rules <- function(value, fun = "pagerank",
                                redirects_df = NULL, canonicals_df = NULL,
                                unused = character(0),
                                tables = .fold_table_names(fun)) {
  rules <- .as_fold_rules(value)
  asked <- setdiff(names(rules), attr(rules, "general"))
  useless <- intersect(asked, unused)
  if (length(useless) > 0L) {
    stop(
      "`", useless[1L], "` in `fold_rules` has no use in `", fun,
      "()`. Leave it out.",
      call. = FALSE
    )
  }
  .check_fold_tables(
    asked, !is.null(redirects_df), !is.null(canonicals_df), tables
  )
  .fill_fold_rules(unclass(rules))
}

#' The arguments of a function that take redirects and canonicals.
#' @keywords internal
#' @noRd
.fold_table_names <- function(fun) {
  takes <- intersect(c("redirects_df", "canonicals_df"), names(formals(fun)))
  stats::setNames(as.list(paste0("`", takes, "`")), takes)
}

.fill_fold_rules <- function(rules = list()) {
  rules <- .match_fold_rules(rules)
  first <- lapply(.fold_rule_choices(), `[`, 1L)
  value <- function(name, otherwise = first[[name]]) {
    if (is.null(rules[[name]])) otherwise else rules[[name]]
  }
  list(
    duplicates = value("duplicates"),
    loops = value("loops"),
    canonical_duplicates = value("canonical_duplicates", value("duplicates")),
    canonical_loops = value("canonical_loops", value("loops")),
    conflicts = value("conflicts"),
    out_of_scope = value("out_of_scope")
  )
}

#' Stop on a rule whose table was not given.
#' @param asked The rules the user named one by one.
#' @param redirects,canonicals Whether those tables were given.
#' @param tables What gives them, in a named list.
#' @keywords internal
#' @noRd
.check_fold_tables <- function(asked, redirects, canonicals, tables) {
  either <- paste(tables, collapse = " or ")
  needs <- c(
    if (!redirects && !canonicals) {
      c(duplicates = either, loops = either, out_of_scope = either)
    },
    if (!canonicals) {
      c(
        canonical_duplicates = tables$canonicals_df,
        canonical_loops = tables$canonicals_df
      )
    },
    if (!redirects || !canonicals) {
      c(conflicts = paste("both", paste(tables, collapse = " and ")))
    }
  )
  alone <- intersect(asked, names(needs))
  if (length(alone) > 0L) {
    stop(
      "`", alone[1L], "` in `fold_rules` needs ", needs[[alone[1L]]], ".",
      call. = FALSE
    )
  }
  invisible(NULL)
}
