#' Arguments that 0.2.0 renamed, and what each one became.
#'
#' The only list of them: the messages for old names are written from it, and
#' the tests check every row. `arg` is the argument to use now. `column` is
#' set for an argument that named a column of that table; the column now has
#' this fixed name. `setting` is set for one that moved into a settings
#' object: `arg` is the function that makes it as well as the argument. The
#' last rows only change a name. "Alpha" stood for three things there, so the
#' function tells which name is meant.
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
  ),
  data.frame(
    old = c(
      "placement_col", "accepted_placements", "placement_weights",
      "container_col", "boilerplate_threshold", "min_container_pages",
      "boilerplate_weight", "position_col", "position_transform",
      "position_alpha", "position_floor"
    ),
    arg = "link_weights",
    column = NA_character_,
    setting = c(
      "placement_col", "accepted_placements", "placement_weights",
      "container_col", "boilerplate_threshold", "min_container_pages",
      "boilerplate_weight", "position_col", "position_transform",
      "position_exponent", "position_floor"
    )
  ),
  data.frame(
    old = c(
      "prior_transform", "prior_alpha", "prior_inject_unmatched",
      "prior_exclude_waste", "prior_verbose", "prior_weight_col"
    ),
    arg = "prior_rules",
    column = NA_character_,
    setting = c(
      "transform", "uniform_share", "inject_unmatched",
      "exclude_waste", "verbose", "weight_col"
    )
  ),
  data.frame(
    old = c("alphas", "prior_alpha", "alpha", "alpha"),
    arg = c("damping", "prior_uniform_share", "uniform_share", "exponent"),
    column = NA_character_,
    setting = NA_character_
  )
)

#' Say what to write for each old name.
#'
#' A setting such as `loops`, passed as an argument of its own, gets the same
#' advice.
#'
#' An abbreviation counts when it fits one old name, as R would have matched
#' it. The names the low-level functions use for the link columns count as
#' old too.
#' @param nms Names no argument takes.
#' @param args The arguments of the function the user called. An old name is
#'   only explained where its replacement exists. The low-level functions still
#'   name their columns, so a column is only explained in a function that has
#'   one `clean_urls` switch for all tables.
#' @param where Text after the name, such as the grid model.
#' @return One message for each of `nms`, `NA` for a name that is not old.
#'   Several settings of one object share the first one's, so that nobody
#'   writes the object twice; the others are `""`.
#' @keywords internal
#' @noRd
.old_arg_messages <- function(nms, args, where = "") {
  known <- .old_args[
    .old_args$arg %in% args &
      ("clean_urls" %in% args | is.na(.old_args$column)), ,
    drop = FALSE
  ]
  low_level <- c(from_col = "edge_from_col", to_col = "edge_to_col")
  is_low <- nms %in% names(low_level)
  at <- match(ifelse(is_low, low_level[nms], nms), known$old)
  # The name of a setting, given to the function instead of the settings object.
  loose <- is.na(at) & nms %in% known$setting
  at[loose] <- match(nms[loose], known$setting)
  short <- is.na(at)
  at[short] <- pmatch(nms[short], known$old, duplicates.ok = TRUE)

  now <- known[at, ]
  text <- ifelse(is.na(at), NA_character_, paste0(
    "`", nms, "`", where, " is now `", now$arg, "`",
    ifelse(now$arg == "clean_urls", ", one switch for all tables", ""), "."
  ))
  for (i in which(!is.na(now$column))) {
    text[i] <- paste0(
      "`", nms[i], "`", where,
      if (is_low[i]) " is not an argument here. Rename" else {
        " is gone. Leave it out. If needed, rename"
      },
      " the column to `", now$column[i], "` in ",
      .tables_with_columns_of(now$arg[i], args), "."
    )
  }
  is_setting <- !is.na(now$setting)
  for (kind in unique(now$arg[is_setting])) {
    mine <- which(is_setting & now$arg == kind)
    text[mine] <- ""
    text[mine[1L]] <- .old_settings_message(
      kind, nms[mine], now$setting[mine], any(loose[mine]), where
    )
  }
  text
}

#' Say where the settings of one object go now.
#' @param loose Whether one of `nms` is a setting and no old name.
#' @keywords internal
#' @noRd
.old_settings_message <- function(kind, nms, settings, loose, where) {
  one <- length(nms) == 1L
  verb <- if (loose) {
    if (one) "belongs in" else "belong in"
  } else {
    if (one) "is now" else "are now"
  }
  paste0(
    .and_list(nms), where, " ", verb, " `", kind, " = ", kind, "(",
    paste(unique(settings), "= ", collapse = ", "), ")`."
  )
}

#' Names in backticks, as a list in a sentence.
#' @keywords internal
#' @noRd
.and_list <- function(x) {
  x <- paste0("`", x, "`")
  n <- length(x)
  paste(c(if (n > 1L) toString(x[-n]), x[n]), collapse = " and ")
}

#' The tables one old column argument was for, as text.
#'
#' In the what-if functions it also named the columns of the changes.
#' @keywords internal
#' @noRd
.tables_with_columns_of <- function(table, args) {
  changes <- list(
    edge_list_df = c("add_links_df", "remove_links_df"),
    redirects_df = "redirect_urls_df"
  )
  .and_list(c(table, intersect(changes[[table]], args)))
}
