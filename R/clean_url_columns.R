#' @title Clean URL Columns in a Data Frame
#' @description Applies `rurl::get_clean_url` to specified columns of a data
#'   frame. URLs are cleaned under pagerankr's explicit canonicalization profile
#'   (see Details), with any arguments in `...` overriding individual knobs.
#'
#' @param data_frame A data frame containing URL columns to be cleaned.
#' @param columns A character vector specifying the names of the columns
#'   containing URLs. Defaults to `c("from", "to")`.
#' @param ... `rurl::get_clean_url` arguments that override the canonicalization
#'   profile and crawl defaults, including `scheme_policy`, `scheme_acceptance`,
#'   `protocol_handling`, `case_handling`, `www_handling`,
#'   `trailing_slash_handling`, `index_page_handling`, `path_normalization`,
#'   `scheme_relative_handling`, `subdomain_levels_to_keep`, `host_encoding`,
#'   `path_encoding`, `url_standard`, `port_handling`, `query_handling`,
#'   `params_keep`, `params_drop`, `params_case_sensitive`, `sort_params`,
#'   `empty_param_handling`, `decode_plus`, `credential_handling`.
#'   Note `url_standard` governs
#'   `case_handling` and `path_normalization`, so `rurl` rejects an override of
#'   either while the profile pins a standard selector.
#'
#' @return A data frame with the specified URL columns cleaned.
#' @export
#' @importFrom rurl get_clean_url
#' @examples
#' df <- data.frame(
#'   from = c(
#'     "http://example.com/path",
#'     "HTTPS://Example.com/PATH#frag", NA,
#'     "http://example.com/path"
#'   ),
#'   to = c(
#'     "www.another.com?q=1", "another.com/?q=1&b=2",
#'     "http://foo.bar", NA
#'   ),
#'   other_col = 1:4
#' )
#' cleaned_df <- clean_url_columns(df, columns = c("from", "to"))
#' print(cleaned_df)
#'
#' # Pass extra arguments to rurl::get_clean_url via ...
#' cleaned_df_custom <- clean_url_columns(
#'   df,
#'   columns = c("from", "to"),
#'   protocol_handling = "http"
#' )
#' print(cleaned_df_custom)
#'
#' @details
#' [pagerank()] uses cleaned addresses as page names by default. Keep the
#' original address for robots.txt checks. Cleaning can change query text,
#' such as a comma or the spelling of a percent escape. For a join, use
#' `keys <- clean_url_columns(crawl, "url")` with the same options, then
#' `merge(keys, scores, by.x = "url", by.y = "node_name", all.x = TRUE)`.
#'
#' Cleaning and domain filtering share [canonical_profile()] and its crawl
#' input defaults. Bare hosts and scheme-relative links get HTTP by default.
#' In particular `path_encoding = "keep"` holds that
#' presentation dial at its only identity-preserving value, and `url_standard =
#' "whatwg"` is where the path-identity semantics actually live. See
#' [canonical_profile()] for details.
#'
#' NA values in the specified columns are preserved in the output. Downstream
#' functions in the pagerankr workflow (such as get_unique_edges and pagerank)
#' will automatically drop any edge where either from or to is NA.
#'
#' Tokens that `rurl` cannot parse as a URL (e.g. a dotless bare label such as
#' `"A"`, which newer `rurl` normalizes to NA) are left as their raw input value
#' rather than becoming NA. This keeps unparseable but non-missing node
#' identities as opaque nodes instead of silently dropping them, so an odd URL
#' in a crawl is scored as its own node rather than vanishing. Only genuinely
#' missing (NA) inputs stay NA. This raw-fallback is a deliberate, accepted
#' divergence from the sibling `semantic` project (which drops such inputs); see
#' [canonical_profile()] for why it does not desync the cross-repo node join.
clean_url_columns <- function(data_frame,
                              columns = c("from", "to"),
                              ...) {
  .clean_url_columns_validate(data_frame, columns)

  # Apply pagerankr's explicit canonicalization profile, letting any `...`
  # arguments override individual knobs. Pinning every knob keeps node
  # identities independent of rurl's own (version-dependent) defaults.
  rurl_args <- .resolve_rurl_params(list(...))
  cleaned_data_frame <- data_frame

  for (col_name in columns) {
    # It's already confirmed col_name is in names(data_frame)
    cleaned_data_frame[[col_name]] <- .clean_one_url_column(
      cleaned_data_frame[[col_name]], rurl_args
    )
  }

  cleaned_data_frame
}

#' Validate the inputs to [clean_url_columns()]
#'
#' Preserves the original validation order and error-message text verbatim.
#'
#' @keywords internal
#' @noRd
.clean_url_columns_validate <- function(data_frame, columns) {
  if (!is.data.frame(data_frame)) {
    stop("`data_frame` must be a data frame.", call. = FALSE)
  }
  cols_exist <- vapply(
    columns, function(cn) cn %in% names(data_frame), logical(1L)
  )
  if (!is.character(columns) || !all(cols_exist)) {
    # Ensure all specified columns actually exist
    missing_cols <- columns[
      !cols_exist
    ]
    if (length(missing_cols) > 0) {
      stop("Column(s) not found in `data_frame`: ",
        toString(missing_cols),
        ". It has ", .shown_columns(data_frame), ".",
        call. = FALSE
      )
    }
    # This case should ideally not be reached if the above check is
    # comprehensive, but as a general guard for columns argument type.
    stop(
      "`columns` must be a character vector of existing column names.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Clean a single URL column vector under the resolved rurl profile
#'
#' Returns the column unchanged when it holds no parseable (non-NA) values, so
#' an all-NA column keeps its original type. Otherwise cleans each unique URL
#' once and maps the results back, preserving NAs.
#'
#' @keywords internal
#' @noRd
.clean_one_url_column <- function(column, rurl_args) {
  original_column_as_char <- as.character(column)
  unique_urls_to_clean <- unique(stats::na.omit(original_column_as_char))

  # If length(unique_urls_to_clean) == 0, the column was all NAs or empty,
  # no cleaning needed.
  if (length(unique_urls_to_clean) == 0) {
    return(column)
  }

  # Clean each unique URL once. rurl::get_clean_url is vectorized and
  # memoizes parses internally (the cache is shared across columns and
  # calls), so no local memoization is needed here.
  cleaned_unique <- do.call(
    rurl::get_clean_url,
    c(list(unique_urls_to_clean), Filter(Negate(is.null), rurl_args))
  )

  # `rurl::get_clean_url()` returns NA for inputs it cannot parse as a URL
  # (e.g. a dotless bare token such as "A"). `unique_urls_to_clean` is
  # already NA-free (na.omit above), so any NA here is a parse failure, not
  # a genuine NA input. Fall back to the raw token for those so unparseable
  # node identities survive as opaque nodes instead of collapsing to NA and
  # being silently dropped by get_unique_edges() -- mirroring
  # `.apply_fold_map()`, which likewise leaves unmapped values untouched.
  unparseable <- is.na(cleaned_unique)
  cleaned_unique[unparseable] <- unique_urls_to_clean[unparseable]

  cleaned_url_lookup <- stats::setNames(
    cleaned_unique, unique_urls_to_clean
  )

  # Apply the map back to the original column structure, preserving NAs.
  new_column_values <- character(length(original_column_as_char))
  is_na_in_original <- is.na(original_column_as_char)
  if (!all(is_na_in_original)) {
    new_column_values[!is_na_in_original] <-
      cleaned_url_lookup[original_column_as_char[!is_na_in_original]]
  }
  new_column_values[is_na_in_original] <- NA_character_

  new_column_values
}
