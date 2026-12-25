#' Arguments that 0.2.0 renamed, and what each one became.
#'
#' The only list of them: the messages for old names are written from it, and
#' the tests check every row. `arg` is the argument to use now. `column` is
#' set for an argument that named a column of that table; the column now has
#' this fixed name.
#' @keywords internal
#' @noRd
.old_args <- data.frame(
  old = c(
    "edge_from_col", "edge_to_col",
    "redirect_from_col", "redirect_to_col",
    "canonical_from_col", "canonical_to_col",
    "indexability_url_col", "indexability_status_col",
    "status_url_col", "status_col",
    "prior_url_col",
    "clean_edge_urls", "clean_redirect_urls", "clean_canonical_urls"
  ),
  arg = c(
    "edge_list_df", "edge_list_df",
    "redirects_df", "redirects_df",
    "canonicals_df", "canonicals_df",
    "indexability_df", "indexability_df",
    "status_df", "status_df",
    "prior_df",
    "clean_urls", "clean_urls", "clean_urls"
  ),
  column = c(
    "from", "to",
    "from", "to",
    "from", "to",
    "url", "indexability_status",
    "url", "status_code",
    "url",
    NA, NA, NA
  )
)

#' Say what to write for each old name.
#'
#' An abbreviation counts when it fits one old name, as R would have matched
#' it.
#' @param nms Names no argument takes.
#' @param args The arguments of the function the user called. An old name is
#'   only explained where its replacement exists, and only in a function that
#'   takes `clean_urls`: the low-level functions still name their columns.
#' @param where Text after the name, such as the grid model.
#' @return One message for each of `nms`, `NA` for a name that is not old.
#' @keywords internal
#' @noRd
.old_arg_messages <- function(nms, args, where = "") {
  known <- .old_args[
    "clean_urls" %in% args & .old_args$arg %in% args, ,
    drop = FALSE
  ]
  at <- pmatch(nms, known$old, duplicates.ok = TRUE)
  now <- ifelse(
    is.na(known$column),
    sprintf("is now `%s`, one switch for all tables.", known$arg),
    sprintf(
      "is gone. Rename the column to `%s` in `%s`.", known$column, known$arg
    )
  )
  ifelse(is.na(at), NA_character_, paste0("`", nms, "`", where, " ", now[at]))
}
