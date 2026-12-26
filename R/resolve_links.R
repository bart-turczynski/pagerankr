#' @title Resolve Links Through Redirects
#' @description Applies redirect rules to an edge list and returns the resolved
#'   link graph without computing PageRank. Useful for inspecting what the
#'   link graph looks like after redirects are applied, deduplication, and
#'   optional URL cleaning.
#'
#' @param edge_list_df A data frame representing the edge list with at least
#'   two columns for source and target URLs.
#' @param redirects_df A data frame containing redirect rules with 'from' and
#'   'to' columns (or as specified by `redirect_from_col`/`redirect_to_col`).
#'   If `NULL`, no redirects are applied.
#' @param clean_urls Logical, whether to clean/normalize URLs using
#'   `rurl::get_clean_url()` before resolving. Default `TRUE`.
#' @param self_loops How to handle self-links, including those already in
#'   the input and those from redirects. Use `"drop"` (default) or `"keep"`.
#' @param edge_from_col,edge_to_col Names of the from/to columns in
#'   `edge_list_df`. Default `"from"` and `"to"`.
#' @param redirect_from_col,redirect_to_col Names of the from/to columns in
#'   `redirects_df`. Default `"from"` and `"to"`.
#' @param fold_rules What to do with several targets for one page and with
#'   loops: `"strict"` (default), `"lenient"` or the result of [fold_rules()].
#' @param rurl_params Named list of additional arguments passed to
#'   `rurl::get_clean_url()` when `clean_urls = TRUE`.
#' @param ... Not used. An argument name from before version 0.2.0 stops with
#'   its new form.
#'
#' @return A data frame with the same columns as `edge_list_df`, but with
#'   URLs replaced by their final redirect destinations, duplicate edges
#'   removed, and self-loops handled according to `self_loops`. Of several links
#'   between the same two pages the first row stays, with its own weight and
#'   other columns. [pagerank()] takes a followed link first, then the highest
#'   weight. For the same choice here, sort the links before, as in the last
#'   example.
#'
#' @family edge-list resolvers
#' @export
#' @examples
#' edges <- data.frame(
#'   from = c("A", "B", "C", "A"),
#'   to = c("B", "C", "D", "B")
#' )
#' redirects <- data.frame(
#'   from = c("B", "C"),
#'   to = c("B_final", "C_final")
#' )
#' resolve_links(edges, redirects, clean_urls = FALSE)
#'
#' # Without redirects: just deduplicate and clean
#' resolve_links(edges, clean_urls = FALSE)
#'
#' # Inspect the graph before and after a redirect change
#' before <- resolve_links(edges, clean_urls = FALSE)
#' new_redirects <- data.frame(
#'   from = "D", to = "B_final"
#' )
#' after <- resolve_links(edges, new_redirects, clean_urls = FALSE)
#'
#' # Keep the link that pagerank() counts: followed, then the highest weight
#' twice <- data.frame(
#'   from = "A", to = c("B", "B"), nofollow = c(TRUE, FALSE), weight = c(1, 9)
#' )
#' twice <- twice[order(twice$nofollow, -twice$weight), ]
#' resolve_links(twice, clean_urls = FALSE)
resolve_links <- function(edge_list_df,
                          redirects_df = NULL,
                          clean_urls = TRUE,
                          self_loops = c("drop", "keep"),
                          edge_from_col = "from",
                          edge_to_col = "to",
                          redirect_from_col = "from",
                          redirect_to_col = "to",
                          fold_rules = "strict",
                          rurl_params = list(),
                          ...) {
  .check_no_dots(...names(), ...length(), "resolve_links")
  self_loops <- .match_choice(self_loops)
  .resolve_fold_rules(
    fold_rules, "resolve_links", redirects_df,
    unused = .canonical_fold_rules
  )

  # --- Input Validation ---
  .validate_resolve_links_inputs(
    edge_list_df = edge_list_df,
    redirects_df = redirects_df,
    clean_urls = clean_urls,
    edge_from_col = edge_from_col,
    edge_to_col = edge_to_col
  )
  .require_fold_columns(
    redirects_df, "redirect", redirect_from_col, redirect_to_col
  )

  # --- 1. Optional URL Cleaning ---
  cleaned <- .clean_resolve_links_urls(
    edge_list_df, redirects_df, clean_urls,
    edge_from_col, edge_to_col, redirect_from_col, redirect_to_col,
    rurl_params
  )
  current_edges <- cleaned$edges
  current_redirects <- cleaned$redirects

  # --- 2. Redirect Resolution ---
  if (!is.null(current_redirects) && nrow(current_redirects) > 0) {
    current_edges <- resolve_redirects(
      edge_list_df = current_edges,
      redirects_df = current_redirects,
      edge_from_col = edge_from_col,
      edge_to_col = edge_to_col,
      redirect_from_col = redirect_from_col,
      redirect_to_col = redirect_to_col,
      fold_rules = fold_rules
    )
  }

  # --- 3. Deduplicate and handle self-loops ---
  current_edges <- get_unique_edges(
    edge_list_df = current_edges,
    self_loops = self_loops,
    from_col = edge_from_col,
    to_col = edge_to_col
  )

  current_edges
}

#' Optionally clean the edge and redirect URL columns for resolve_links
#'
#' Returns a list with `edges` and `redirects`. When `clean_urls` is FALSE the
#' frames are returned unchanged; redirect cleaning is skipped for empty frames.
#'
#' @noRd
.clean_resolve_links_urls <- function(edge_list_df, redirects_df, clean_urls,
                                      edge_from_col, edge_to_col,
                                      redirect_from_col, redirect_to_col,
                                      rurl_params) {
  if (clean_urls) {
    naming <- .page_naming(TRUE, as.list(rurl_params))
    linking <- edge_list_df[[edge_from_col]]
    edge_list_df <- .name_table(
      edge_list_df, naming, c(edge_from_col, edge_to_col)
    )$table
    if (.df_has_rows(redirects_df)) {
      drop <- .other_spelling_rules(
        list(redirects_df[[redirect_from_col]]), linking, naming = naming
      )[[1L]]
      redirects_df <- .name_table(
        redirects_df[!drop, , drop = FALSE], naming,
        c(redirect_from_col, redirect_to_col)
      )$table
    }
  }
  list(edges = edge_list_df, redirects = redirects_df)
}

#' Validate inputs for resolve_links
#'
#' Preserves the original validation order and error-message text.
#'
#' @noRd
.validate_resolve_links_inputs <- function(edge_list_df,
                                           redirects_df,
                                           clean_urls,
                                           edge_from_col,
                                           edge_to_col) {
  .assert_nonempty_string(edge_from_col, "edge_from_col")
  .assert_nonempty_string(edge_to_col, "edge_to_col")
  if (!is.data.frame(edge_list_df)) {
    stop("`edge_list_df` must be a data frame.", call. = FALSE)
  }
  if (!all(c(edge_from_col, edge_to_col) %in% names(edge_list_df))) {
    stop("`edge_list_df` must have '", edge_from_col, "' and '",
      edge_to_col, "' columns.",
      call. = FALSE
    )
  }
  if (!is.null(redirects_df) && !is.data.frame(redirects_df)) {
    stop("`redirects_df` must be a data frame or NULL.", call. = FALSE)
  }
  if (!is.logical(clean_urls) || length(clean_urls) != 1 || is.na(clean_urls)) {
    stop("`clean_urls` must be TRUE or FALSE.", call. = FALSE)
  }
  invisible(NULL)
}
