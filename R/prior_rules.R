#' @title Rules for external authority
#' @description `prior_df` in [pagerank()] tells how much authority each page
#'   gets from outside the site, such as its number of referring domains. A
#'   random visitor then starts on a page in proportion to that number, and not
#'   on every page alike. These rules say how to read the numbers. Pass the
#'   result to [pagerank()] as `prior_rules`.
#'
#' @param transform How to scale the numbers before they become starting shares.
#'   One of
#'   \describe{
#'     \item{`"none"`}{(default) As they are: ten times the links, ten times the
#'       share.}
#'     \item{`"log"`}{The logarithm of the number plus 1, so a few very strong
#'       pages don't take almost everything.}
#'     \item{`"percentile"`, `"minmax"`, `"zipf"`, `"rank_linear"`}{See
#'       [transform_weights()].}
#'   }
#' @param uniform_share The part of all starts, from `0` to `1`, that is spread
#'   evenly over the pages; the rest follows `prior_df`. With `0` (default) a
#'   page that has no weight in `prior_df`, such as one without backlinks, is
#'   never a start. It scores only what other pages pass to it: `0` when no path
#'   of links leads to it from a page with weight. A message counts these pages.
#'   Any value above `0` gives every page a start, except those that
#'   `exclude_waste` leaves out, and `1` ignores the weights. When no page has
#'   weight, all get the same share.
#' @param inject_unmatched Whether to add pages that are in `prior_df` but not
#'   in the link graph, as pages without links. `FALSE` (default) leaves them
#'   out and says how many there are. `TRUE` shows them in the result, with the
#'   share they take, also when they are on a host that a filter such as
#'   `keep_hosts` leaves out.
#' @param exclude_waste Whether pages that can't pass their score on are never a
#'   start: noindex and robots.txt-blocked pages from `indexability_df`, and
#'   4xx and 5xx pages from `status_df`. `TRUE` (default) means they score only
#'   what links bring them, so a site can't raise its scores by linking to many
#'   dead pages. `FALSE` treats them as any other page, as
#'   `igraph::page_rank()` does.
#' @param verbose Whether to say how many pages found their weight, how many
#'   rows of `prior_df` match no page, and how many pages have no start. Default
#'   `TRUE`.
#' @param weight_col Name of the column with the weights in `prior_df`. Default
#'   `"weight"`. Use it to compare measures that sit in one table, for example
#'   with [pagerank_grid()].
#' @param ... Not used. An argument name from before version 0.2.0 stops with
#'   its new name.
#'
#' @details
#' ## Which numbers work
#'
#' Counts that add up: referring domains, backlinks, dofollow links, or
#' entrances from GA4 (see [ga4_entrance_teleport()]). When a redirect or
#' canonical makes two URLs one page, their numbers are summed, before any
#' `transform`.
#'
#' Ratings such as Ahrefs UR and DR, or any other score from 0 to 100, don't
#' work: they can't be summed, and a rating of a URL is itself computed much
#' like PageRank.
#'
#' ## Without `prior_df`
#'
#' `exclude_waste` and `verbose` work without it. Any other rule has nothing to
#' work on then, and stops the call.
#'
#' ## With a preset
#'
#' The object holds only the rules you name, so a preset can set the others.
#'
#' @return An object that holds the rules you named, for `prior_rules`.
#' @seealso [align_prior_to_vertices()] for the calculation, [trustrank()] and
#'   [topic_sensitive_pagerank()] for starts on pages you choose yourself.
#' @export
#' @examples
#' links <- data.frame(from = c("A", "B", "C", "D"), to = c("B", "C", "A", "A"))
#' backlinks <- data.frame(url = c("A", "B"), weight = c(900, 10))
#'
#' # Tame the 900, and give C and D a start as well.
#' pagerank(
#'   links,
#'   prior_df = backlinks,
#'   prior_rules = prior_rules(transform = "log", uniform_share = 0.15)
#' )
prior_rules <- function(
  transform = c(
    "none", "log", "percentile", "minmax", "zipf", "rank_linear"
  ),
  uniform_share = 0,
  inject_unmatched = FALSE,
  exclude_waste = TRUE,
  verbose = TRUE,
  weight_col = "weight",
  ...
) {
  .check_setting_names("prior_rules", ...names(), ...length())
  rules <- mget(.named_settings("prior_rules", match.call()))
  .new_settings("prior_rules", .check_prior_rules(rules))
}

#' Check every rule in a list, and match the transform.
#' @keywords internal
#' @noRd
.check_prior_rules <- function(rules) {
  for (name in names(rules)) {
    value <- rules[[name]]
    # The checks put backticks around the name they get.
    label <- paste0(name, "` in `prior_rules()")
    switch(name,
      transform = rules[[name]] <- .match_setting(
        value, eval(formals(prior_rules)$transform), name, "prior_rules"
      ),
      uniform_share = .assert_unit_interval(value, label, "number"),
      weight_col = if (!is.character(value) || length(value) != 1L) {
        stop("`", label, "` must be a single column name.", call. = FALSE)
      },
      .assert_flag(value, label, allow_na = FALSE)
    )
  }
  rules
}

#' Read a `prior_rules` argument: the result of `prior_rules()`, or `NULL`.
#' @keywords internal
#' @noRd
.as_prior_rules <- function(value) {
  if (is.null(value)) {
    return(prior_rules())
  }
  if (!inherits(value, "prior_rules")) {
    stop(
      "`prior_rules` must be the result of `prior_rules()`, such as ",
      "`prior_rules(transform = \"log\")`. The weights themselves go in ",
      "`prior_df`.",
      call. = FALSE
    )
  }
  value
}

#' Every rule for one call, with its value.
#' @param value The `prior_rules` argument, joined with the preset.
#' @param prior_df That argument of the same call.
#' @return A plain list with all six rules.
#' @keywords internal
#' @noRd
.resolve_prior_rules <- function(value, prior_df = NULL) {
  given <- .as_prior_rules(value)
  asked <- setdiff(names(given), attr(given, "general"))
  idle <- setdiff(asked, c("exclude_waste", "verbose"))
  if (is.null(prior_df) && length(idle) > 0L) {
    stop("`", idle[1L], "` in `prior_rules` needs `prior_df`.", call. = FALSE)
  }
  # Checked again, for an object somebody edited.
  .fill_settings("prior_rules", .check_prior_rules(unclass(given)))
}

#' The prior rules of a function that builds the prior itself.
#'
#' Stops when they name the column of weights, which is not the caller's there.
#' @param args The arguments for `pagerank()` in `...`.
#' @param fun,column The function, and its argument for the column of weights.
#' @return The rules the caller named, joined with the preset's, or `NULL`.
#' @keywords internal
#' @noRd
.seed_rules <- function(args, fun, column) {
  bound <- .simulate_bind_pagerank_args(
    c(list(edge_list_df = NULL, prior_df = NULL), args)
  )
  rules <- .settings_with_preset(
    "prior_rules", bound$prior_rules,
    .pr_resolve_preset(bound$preset)$prior_rules
  )
  if ("weight_col" %in% names(rules)) {
    stop(
      "Leave `weight_col` out of `prior_rules`: `", fun, "()` builds the ",
      "weights itself. Name your column in `", column, "`.",
      call. = FALSE
    )
  }
  rules
}
