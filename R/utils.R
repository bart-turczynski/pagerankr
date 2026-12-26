
#' @title Check if URLs in Data Frame Columns Contain Query Parameters
#' @description Checks specified columns of a data frame for URLs that contain
#' query parameters ('?' or '&').
#'
#' @param data_frame A data frame.
#' @param columns A character vector of column names to check.
#' @return Logical. TRUE if any URL in the specified columns contains query
#'   parameters, FALSE otherwise.
#' @noRd
.urls_contain_query_params <- function(data_frame, columns) {
  if (!is.data.frame(data_frame) || nrow(data_frame) == 0) {
    return(FALSE)
  }
  for (col_name in columns) {
    if (col_name %in% names(data_frame)) {
      urls <- stats::na.omit(data_frame[[col_name]])
      if (length(urls) > 0) {
        # Check for presence of '?’ or '&' characters
        # Using grepl for vectorized check.
        # useBytes for potentially non-ASCII URLs
        if (any(grepl("[?&]", urls, useBytes = TRUE))) {
          return(TRUE)
        }
      }
    }
  }
  FALSE
}

# Match in the caller's frame so match.arg() can read its formal choices.
.match_choice <- function(arg, choices, name = deparse(substitute(arg))) {
  if (missing(choices)) {
    choices <- eval(formals(sys.function(-1L))[[name]], parent.frame())
  }
  tryCatch(
    match.arg(arg, choices),
    error = function(e) {
      e$call <- call("match.arg", as.name(name))
      e$message <- paste0("`", name, "`: ", conditionMessage(e))
      stop(e)
    }
  )
}

#' Turn 64-bit integers into ordinary numbers
#'
#' `data.table::fread()` and `bigrquery` can return counts of the class
#' `integer64`. It keeps the bits of an integer in a double, and unless the
#' package bit64 is loaded, R takes them for tiny numbers.
#' @param x Any column.
#' @return `x`, or its values as doubles, which are exact up to 2^53.
#' @keywords internal
#' @noRd
.plain_number <- function(x) {
  if (!inherits(x, "integer64")) {
    return(x)
  }
  half <- .int64_halves(x)
  half[2L, ] * 2^32 + half[1L, ]
}

#' The lower and upper 32 bits of the numbers in an `integer64` column.
#'
#' Such a column, from bit64, keeps 64-bit integers in the bytes of doubles.
#' Where bit64 isn't loaded, as with a table read back from a file, R takes them
#' for tiny numbers and a missing one for zero. So this reads the bytes.
#' @return A matrix with a column per value: the lower half, from 0 up, and the
#'   upper half, with the sign. The number is `upper * 2^32 + lower`, as a
#'   double exact up to 2^53. The microseconds of `event_timestamp` reach that
#'   in the year 2255.
#' @keywords internal
#' @noRd
.int64_halves <- function(x) {
  bytes <- writeBin(as.vector(unclass(x)), raw(), endian = "little")
  half <- matrix(
    as.numeric(readBin(bytes, "integer", 2L * length(x), endian = "little")),
    nrow = 2L
  )
  # What R shows as a missing integer is -2^31 among the halves.
  half[is.na(half)] <- -2^31
  half[1L, ] <- half[1L, ] %% 2^32
  half[, half[1L, ] == 0 & half[2L, ] == -2^31] <- NA
  half
}

#' Decode the 64-bit integers of a table with `.plain_number()`
#'
#' Do it before a step that picks rows: without the bit64 package, `[` drops
#' the class and leaves numbers near zero.
#' @keywords internal
#' @noRd
.plain_columns <- function(df) {
  wide <- vapply(df, inherits, logical(1), what = "integer64")
  if (any(wide)) df[wide] <- lapply(df[wide], .plain_number)
  df
}

#' Validate an optional `weight_col` argument
#'
#' Error unless `weight_col` is NULL or a single string naming a numeric column
#' present in `edge_list_df`. Shared by the PageRank and HITS compute paths.
#' @keywords internal
#' @noRd
.validate_weight_col <- function(weight_col, edge_list_df) {
  .assert_col_or_null(weight_col, "weight_col", edge_list_df)
  if (is.null(weight_col)) {
    return(invisible(NULL))
  }
  if (nrow(edge_list_df) > 0 && !is.numeric(edge_list_df[[weight_col]])) {
    stop("`weight_col` '", weight_col, "' must be a numeric column.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Validate the links, the fold tables and the settings that prepare them.
#'
#' Shared by [pagerank()], [hits()] and [salsa()].
#' @keywords internal
#' @noRd
.validate_graph_inputs <- function(edge_list_df, redirects_df, canonicals_df,
                                   clean_urls, rurl_params,
                                   drop_isolates_flag) {
  if (!is.data.frame(edge_list_df)) {
    stop("`edge_list_df` must be a data frame.", call. = FALSE)
  }
  cols <- names(edge_list_df)
  if (anyNA(cols) || !all(nzchar(cols)) || anyDuplicated(cols)) {
    stop("`edge_list_df` needs unique, nonempty column names.", call. = FALSE)
  }
  .require_columns(edge_list_df, "edge_list_df", c("from", "to"))
  .require_columns(redirects_df, "redirects_df", c("from", "to"))
  .require_columns(canonicals_df, "canonicals_df", c("from", "to"))
  .assert_flag(clean_urls, "clean_urls", allow_na = FALSE)
  if (!is.list(rurl_params)) {
    stop("`rurl_params` must be a list.", call. = FALSE)
  }
  .assert_flag(drop_isolates_flag, "drop_isolates_flag", allow_na = FALSE)
  invisible(NULL)
}

#' A numeric vector without dimensions whose values are all finite
#'
#' Says nothing about classes: a caller that needs plain numbers also rejects
#' `is.object(x)`, and does so first.
#' @keywords internal
#' @noRd
.is_finite_vector <- function(x) {
  is.numeric(x) && is.null(dim(x)) && all(is.finite(x))
}

#' Names that are all present, nonempty and distinct
#'
#' `NULL` passes, so a caller that requires names checks their number too.
#' @keywords internal
#' @noRd
.are_unique_names <- function(x) {
  !anyNA(x) && all(nzchar(x)) && !anyDuplicated(x)
}
