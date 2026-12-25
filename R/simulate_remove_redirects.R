# Remove rules before resolving chains. Keep the surviving rows raw so
# pagerank() cleans them exactly once, in their original order.
.remove_baseline_redirects <- function(baseline, sources, replacement_keys,
                                       page_key) {
  sources <- .validate_remove_urls(sources, "remove_redirects")
  if (!length(sources)) {
    return(list(remaining = baseline, removed = NULL))
  }

  keys <- page_key(sources)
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
    from <- page_key(baseline[["from"]])
    to <- page_key(baseline[["to"]])
    # As in .fold_signal(), incomplete and self rows do not redirect.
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

# Dropping a redirect can expose a canonical previously hidden by it.
.check_redirect_removal_404 <- function(removed, remove_keys, keys) {
  dead <- intersect(keys$page(removed), remove_keys)
  if (!length(dead)) return(invisible(NULL))
  canonicals <- keys$pairs(keys$setting("canonicals_df"))
  rules <- keys$fold_rules()
  fold <- .fold_signal(
    canonicals$from, canonicals$to,
    rules$canonical_duplicates, rules$canonical_loops
  )
  conflict <- intersect(dead, fold$hops$from[fold$hops$kept])
  if (length(conflict)) {
    stop("Remove the conflicting canonical before modeling a 404 for ",
      toString(conflict), ".", call. = FALSE
    )
  }
  invisible(NULL)
}
