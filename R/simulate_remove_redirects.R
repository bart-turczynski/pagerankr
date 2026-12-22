# Remove rules before resolving chains. Keep the surviving rows raw so
# pagerank() cleans them exactly once, in their original order.
.remove_baseline_redirects <- function(baseline, sources, replacement_keys,
                                       from_col, to_col, redirect_key) {
  sources <- .validate_remove_urls(sources, "remove_redirects")
  if (!length(sources)) {
    return(list(remaining = baseline, removed = NULL))
  }

  keys <- redirect_key(sources)
  sources <- sources[!duplicated(keys)]
  keys <- unique(keys)
  both <- sources[keys %in% replacement_keys]
  if (length(both)) {
    stop("URL(s) in both `remove_redirects` and `redirect_urls_df`: ",
      toString(both), ".", call. = FALSE
    )
  }

  .assert_df_or_null(baseline, "redirects_df")
  matched <- rep(FALSE, length(keys))
  if (.df_has_rows(baseline)) {
    from <- redirect_key(baseline[[from_col]])
    to <- redirect_key(baseline[[to_col]])
    # As in .build_terminal_map(), incomplete and self rows do not redirect.
    valid <- !is.na(from) & !is.na(to) & from != to
    matched <- keys %in% from[valid]
    keep <- !(from %in% keys[matched])
    baseline <- baseline[keep, , drop = FALSE]
  }
  if (!all(matched)) {
    warning("Found no matching baseline redirect for `remove_redirects`: ",
      toString(sources[!matched]), ".", call. = FALSE
    )
  }
  list(remaining = baseline, removed = sources[matched])
}
