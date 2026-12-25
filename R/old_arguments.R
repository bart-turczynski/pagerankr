#' Arguments that 0.2.0 renamed, and what each one became.
#'
#' The only list of them: the messages for old names are written from it, and
#' the tests check every row. `arg` is the argument to use now. `column` is
#' set for an argument that named a column of that table; the column now has
#' this fixed name. `setting` is set for one that moved into a settings
#' object: `arg` is the function that makes it as well as the argument.
#' @keywords internal
#' @noRd
.old_args <- rbind(
  data.frame(
    old = c(
      "edge_from_col", "edge_to_col",
      "redirect_from_col", "redirect_to_col",
      "canonical_from_col", "canonical_to_col",
      "indexability_url_col", "indexability_status_col",
      "status_url_col", "status_col",
      "prior_url_col"
    ),
    arg = c(
      "edge_list_df", "edge_list_df",
      "redirects_df", "redirects_df",
      "canonicals_df", "canonicals_df",
      "indexability_df", "indexability_df",
      "status_df", "status_df",
      "prior_df"
    ),
    column = c(
      "from", "to",
      "from", "to",
      "from", "to",
      "url", "indexability_status",
      "url", "status_code",
      "url"
    ),
    setting = NA_character_
  ),
  data.frame(
    old = c("clean_edge_urls", "clean_redirect_urls", "clean_canonical_urls"),
    arg = "clean_urls",
    column = NA_character_,
    setting = NA_character_
  ),
  data.frame(
    old = c(
      "duplicate_from_policy", "loop_handling",
      "canonical_duplicate_from_policy", "canonical_loop_handling",
      "canonical_conflict_policy", "out_of_scope_fold"
    ),
    arg = "fold_rules",
    column = NA_character_,
    setting = c(
      "duplicates", "loops",
      "canonical_duplicates", "canonical_loops",
      "conflicts", "out_of_scope"
    )
  )
)

#' Say what to write for each old name.
#'
#' A setting such as `loops`, passed as an argument of its own, gets the same
#' advice.
#'
#' An abbreviation counts when it fits one old name, as R would have matched
#' it.
#' @param nms Names no argument takes.
#' @param args The arguments of the function the user called. An old name is
#'   only explained where its replacement exists. The low-level functions still
#'   name their columns, so a column is only explained in a function that has
#'   one `clean_urls` switch for all tables.
#' @param where Text after the name, such as the grid model.
#' @return One message for each of `nms`, `NA` for a name that is not old.
#' @keywords internal
#' @noRd
.old_arg_messages <- function(nms, args, where = "") {
  known <- .old_args[
    .old_args$arg %in% args &
      ("clean_urls" %in% args | !is.na(.old_args$setting)), ,
    drop = FALSE
  ]
  now <- sprintf("is now `%s`, one switch for all tables.", known$arg)
  column <- !is.na(known$column)
  now[column] <- sprintf(
    "is gone. Rename the column to `%s` in `%s`.", known$column, known$arg
  )[column]
  setting <- !is.na(known$setting)
  now[setting] <- sprintf(
    "is now `%s = %s(%s = )`.", known$arg, known$arg, known$setting
  )[setting]
  at <- match(nms, known$old)
  # The name of a setting, given to the function instead of the settings object.
  loose <- is.na(at) & nms %in% known$setting
  at[loose] <- match(nms[loose], known$setting)
  short <- is.na(at)
  at[short] <- pmatch(nms[short], known$old, duplicates.ok = TRUE)
  text <- now[at]
  text[loose] <- sub("^is now", "belongs in", text[loose])
  ifelse(is.na(at), NA_character_, paste0("`", nms, "`", where, " ", text))
}
