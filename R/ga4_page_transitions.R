#' @title Build Page-Transition Counts from a GA4 BigQuery Export
#' @description Builds consecutive-page-view **transition counts** from a
#'   Google Analytics 4 (GA4) BigQuery event-export data frame. The result is a
#'   `from`/`to` edge list with a count column, in the shape that
#'   [pagerank()] accepts (see *From the counts to pagerank()*).
#'
#'   This function operates entirely on a data frame **you supply** — it does
#'   **not** query BigQuery and adds no database dependencies. Extract the GA4
#'   `events_*` rows you care about (typically `page_view` events, with the
#'   session identifier extracted from `event_params` and ordering columns
#'   such as `batch_page_id`, `batch_ordering_id` and `batch_event_index`)
#'   into a data frame, then pass it here.
#'
#' @section What this measures (transition, NOT link-click):
#'   The output is a **behavioral navigation signal** — the empirical
#'   "where did users go next" sequence of page views within a session. It is
#'   **not** a measured link-click probability. GA4 page-view sequences are
#'   contaminated by page reloads, browser back/forward navigation, server
#'   redirects, single-page-application route changes, dropped/missing events,
#'   and off-site returns. A transition `A -> B` means "a session viewed page A
#'   and then viewed page B next", which is **not** the same as "a user clicked
#'   a link from A to B." To count clicks on links, record the clicks
#'   themselves; do not use this function as a substitute.
#'
#' @section Session / event ordering contract:
#'   Within each session, events are ordered by `event_timestamp` and then by a
#'   deterministic chain of tie-break fields, **in this order**:
#'   \enumerate{
#'     \item `event_timestamp` (microseconds since epoch),
#'     \item `batch_page_id`,
#'     \item `batch_ordering_id`,
#'     \item `batch_event_index`.
#'   }
#'   `event_timestamp` **alone is insufficient**: GA4 batches events and
#'   multiple events in a session can share the exact same `event_timestamp`.
#'   When timestamps tie, the `batch_*` fields (assigned by the GA4 SDK in the
#'   order events were recorded on the client) break the tie so the ordering is
#'   stable and reproducible. Any tie-break column that is absent from
#'   `events_df` is simply skipped, but supplying all of them is strongly
#'   recommended to guarantee a deterministic order. As a final stabilizer the
#'   original row order of `events_df` is used, so the result never depends on
#'   the platform's sort implementation. A missing value in a tie-break column
#'   comes after the others.
#'
#'   All of these columns hold numbers, and `event_timestamp` can also hold
#'   date-times. Text that is all numbers is read as numbers. Other text stops
#'   with an error, and so does a missing `event_timestamp` in a session with
#'   more than one page view, as the order of its views is then unknown. R's own
#'   integers end at 2147483647, far below these timestamps, so a 64-bit column
#'   that is read as integers becomes `NA`. The `bigrquery` package does so by
#'   default: download the table with
#'   `bigrquery::bq_table_download(bigint = "integer64")`.
#'
#'   A *session* is identified by the combination of `user_id_col` and
#'   `session_id_col` (GA4: `user_pseudo_id` and the `ga_session_id` event
#'   parameter). Transitions are only formed **within** a single session;
#'   consecutive page views that cross a session boundary are never joined.
#'   Page views whose user or session ID is missing or blank belong to no known
#'   session. They are left out, and a warning says how many there are.
#'
#' @section From the counts to pagerank():
#'   Pass the count column as `weight_col`, and set
#'   `duplicate_edge_policy = "count_instances"`. GA4 records addresses with
#'   their tracking parameters, so one page can have many, such as `/?gclid=1`
#'   and `/?gclid=2`. When [pagerank()] cleans them, several rows become one
#'   link: `"count_instances"` adds up their counts, while the default keeps
#'   only the highest one.
#'
#'   What you do with the counts before that, such as [smooth_transitions()] or
#'   [transform_weights()], still sees each address as a page of its own. Clean
#'   the addresses before you count, with
#'   `clean_url_columns(events_df, "page_location")`.
#'
#' @param events_df A data frame of GA4 export rows, one row per event
#'   (typically filtered to `page_view` events upstream). Must contain the
#'   session-identity, page, and timestamp columns named below; the `batch_*`
#'   tie-break columns are optional but recommended.
#' @param user_id_col Name of the user-identity column. GA4 default
#'   `"user_pseudo_id"`.
#' @param session_id_col Name of the session-identity column (the un-nested
#'   `ga_session_id` event parameter). GA4 default `"ga_session_id"`.
#' @param page_col Name of the page-identity column whose consecutive values
#'   form the transitions. GA4 default `"page_location"`.
#' @param timestamp_col Name of the primary ordering column. GA4 default
#'   `"event_timestamp"`.
#' @param batch_page_id_col,batch_ordering_id_col,batch_event_index_col Names
#'   of the GA4 batch tie-break columns, applied in this order after
#'   `timestamp_col`. GA4 defaults `"batch_page_id"`, `"batch_ordering_id"`,
#'   `"batch_event_index"`. A column that is not present in `events_df` is
#'   skipped.
#' @param from_col,to_col Names of the source/target columns in the returned
#'   edge list. Defaults `"from"` / `"to"` (the [pagerank()] defaults).
#' @param count_col Name of the transition-count column in the returned edge
#'   list. Default `"n"`. Pass this name to `pagerank(weight_col = ...)`, with
#'   `duplicate_edge_policy = "count_instances"`.
#' @param drop_self_transitions Logical. If `TRUE` (default), consecutive page
#'   views of the **same** page (reloads, SPA re-renders to the same route) are
#'   dropped before counting. If `FALSE`, self-transitions are kept and counted.
#'
#' @return A data frame with one row per distinct `from -> to` page transition,
#'   carrying the columns named by `from_col`, `to_col`, and `count_col`. The
#'   count column is an integer tally of how many times that consecutive
#'   page-view transition was observed across all sessions. Rows are ordered by
#'   `from` then `to` for stable output. When no transitions exist (e.g. every
#'   session has a single page view), an empty data frame with the correct
#'   columns is returned.
#'
#' @seealso [pagerank()] for consuming the result; [transform_weights()] for
#'   turning raw transition counts into PageRank edge weights.
#'
#' @export
#' @examples
#' events <- data.frame(
#'   user_pseudo_id = c("u1", "u1", "u1", "u2", "u2"),
#'   ga_session_id = c(1, 1, 1, 9, 9),
#'   page_location = c("/home", "/blog", "/contact", "/home", "/blog"),
#'   event_timestamp = c(100, 200, 300, 100, 200),
#'   batch_page_id = c(0, 1, 2, 0, 1),
#'   batch_ordering_id = c(0, 0, 0, 0, 0),
#'   batch_event_index = c(0, 1, 2, 0, 1)
#' )
#' transitions <- ga4_page_transitions(events)
#' transitions
#'
#' # Feed to pagerank() as a behavioral transition model. The counts of
#' # addresses that turn out to be one page are added up:
#' pagerank(
#'   transitions,
#'   weight_col = "n", duplicate_edge_policy = "count_instances"
#' )
ga4_page_transitions <- function(events_df,
                                 user_id_col = "user_pseudo_id",
                                 session_id_col = "ga_session_id",
                                 page_col = "page_location",
                                 timestamp_col = "event_timestamp",
                                 batch_page_id_col = "batch_page_id",
                                 batch_ordering_id_col = "batch_ordering_id",
                                 batch_event_index_col = "batch_event_index",
                                 from_col = "from",
                                 to_col = "to",
                                 count_col = "n",
                                 drop_self_transitions = TRUE) {
  # --- Validation ---
  char_args <- list(
    user_id_col = user_id_col,
    session_id_col = session_id_col,
    page_col = page_col,
    timestamp_col = timestamp_col,
    from_col = from_col,
    to_col = to_col,
    count_col = count_col
  )
  .ga4_validate_args(events_df, char_args, drop_self_transitions)

  # Required identity / page / ordering columns.
  required_cols <- c(user_id_col, session_id_col, page_col, timestamp_col)
  .ga4_check_required_cols(events_df, required_cols)

  # Optional tie-break columns, applied in the documented order. Skip any that
  # the user did not supply in `events_df`.
  tie_break_cols <- .ga4_resolve_tie_break_cols(
    c(batch_page_id_col, batch_ordering_id_col, batch_event_index_col),
    events_df
  )

  # --- Empty input: return an empty edge list with the right shape. ---
  if (nrow(events_df) == 0) {
    return(.ga4_empty_transitions(from_col, to_col, count_col))
  }

  # --- Build within-session consecutive transitions ---
  .ga4_compute_transitions(
    events_df, user_id_col, session_id_col, page_col, timestamp_col,
    tie_break_cols, drop_self_transitions, from_col, to_col, count_col
  )
}

#' Empty transition edge list with the documented column shape.
#' @noRd
.ga4_empty_transitions <- function(from_col, to_col, count_col) {
  out <- data.frame(
    a = character(0), b = character(0), c = integer(0)
  )
  names(out) <- c(from_col, to_col, count_col)
  out
}

#' Order events, build consecutive transitions, and aggregate to counts.
#'
#' Assumes `events_df` is non-empty. Returns the empty-shaped edge list when
#' fewer than two ordered events exist or no transitions survive.
#' @noRd
.ga4_compute_transitions <- function(events_df, user_id_col, session_id_col,
                                     page_col, timestamp_col, tie_break_cols,
                                     drop_self_transitions, from_col, to_col,
                                     count_col) {
  # --- Deterministic ordering contract ---
  ordered <- .ga4_order_events(
    events_df, user_id_col, session_id_col, page_col, timestamp_col,
    tie_break_cols
  )

  # --- Build within-session consecutive transitions ---
  if (length(ordered$page) < 2L) {
    return(.ga4_empty_transitions(from_col, to_col, count_col))
  }

  trans <- .ga4_build_transitions(
    ordered$user, ordered$session, ordered$page, drop_self_transitions
  )

  if (length(trans$from) == 0) {
    return(.ga4_empty_transitions(from_col, to_col, count_col))
  }

  # --- Aggregate to transition counts ---
  .ga4_aggregate_transitions(
    trans$from, trans$to, from_col, to_col, count_col
  )
}

#' Validate a single scalar non-NA character argument.
#' @noRd
.ga4_check_scalar_string <- function(val, nm) {
  msg <- paste0("`", nm, "` must be a single non-NA character string.")
  if (!is.character(val)) {
    stop(msg, call. = FALSE)
  }
  if (length(val) != 1) {
    stop(msg, call. = FALSE)
  }
  if (is.na(val)) {
    stop(msg, call. = FALSE)
  }
  invisible(TRUE)
}

#' Validate the `drop_self_transitions` flag.
#' @noRd
.ga4_check_drop_self <- function(drop_self_transitions) {
  msg <- "`drop_self_transitions` must be TRUE or FALSE."
  if (!is.logical(drop_self_transitions)) {
    stop(msg, call. = FALSE)
  }
  if (length(drop_self_transitions) != 1) {
    stop(msg, call. = FALSE)
  }
  if (is.na(drop_self_transitions)) {
    stop(msg, call. = FALSE)
  }
  invisible(TRUE)
}

#' Validate `events_df` shape and all scalar arguments, in order.
#' @noRd
.ga4_validate_args <- function(events_df, char_args, drop_self_transitions) {
  if (!is.data.frame(events_df)) {
    stop("`events_df` must be a data frame.", call. = FALSE)
  }
  for (nm in names(char_args)) {
    .ga4_check_scalar_string(char_args[[nm]], nm)
  }
  .ga4_check_drop_self(drop_self_transitions)
  invisible(TRUE)
}

#' Ensure all required columns are present in `events_df`.
#' @noRd
.ga4_check_required_cols <- function(events_df, required_cols) {
  missing_required <- required_cols[!required_cols %in% names(events_df)]
  if (length(missing_required) > 0) {
    stop(
      "`events_df` is missing required column(s): ",
      toString(missing_required), ".",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Drop tie-break columns that are NULL or absent from `events_df`.
#' @noRd
.ga4_resolve_tie_break_cols <- function(cols, events_df) {
  cols <- cols[!vapply(cols, is.null, logical(1))]
  cols[cols %in% names(events_df)]
}

#' Apply the deterministic ordering contract and return ordered vectors.
#'
#' Leaves out the views without a user or session ID, with a warning.
#' @noRd
.ga4_order_events <- function(events_df, user_id_col, session_id_col, page_col,
                              timestamp_col, tie_break_cols) {
  # Order by session identity, then event_timestamp, then the batch tie-break
  # fields in order, then original row order as a final stabilizer.
  page <- as.character(events_df[[page_col]])
  user <- .ga4_read_id(events_df[[user_id_col]])
  session <- .ga4_read_id(events_df[[session_id_col]])
  times <- lapply(c(timestamp_col, tie_break_cols), function(cc) {
    .read_numbers(
      events_df[[cc]], "`events_df`", cc,
      advice = "Turn the column into numbers, or a timestamp into a date-time."
    )
  })

  known <- !is.na(user) & !is.na(session)
  .ga4_warn_unknown_session(known, user_id_col, session_id_col)
  ord <- which(known)
  order_keys <- lapply(c(list(user, session), times), function(key) key[ord])
  ord <- ord[do.call(.name_order, c(order_keys, list(ord)))]

  user <- user[ord]
  session <- session[ord]
  .ga4_check_timestamps(times[[1L]][ord], user, session, timestamp_col)
  list(user = user, session = session, page = page[ord])
}

#' Read an ID column as text or numbers; a blank ID is a missing one.
#'
#' A 64-bit ID becomes the text of its two halves, as a double can't tell all of
#' them apart.
#' @noRd
.ga4_read_id <- function(x) {
  if (inherits(x, "integer64")) {
    half <- .int64_halves(x)
    return(ifelse(is.na(half[1L, ]), NA, paste(half[2L, ], half[1L, ])))
  }
  if (is.factor(x)) x <- as.character(x)
  if (is.character(x)) x[.is_blank(x)] <- NA
  x
}

#' Say how many views are left out because no session is known for them.
#' @param known Whether each view has a user and a session ID.
#' @noRd
.ga4_warn_unknown_session <- function(known, user_id_col, session_id_col) {
  if (!all(known)) {
    n <- format(c(sum(!known), length(known)), big.mark = ",", trim = TRUE)
    warning(
      n[1L], " of ", n[2L], " page views have no `", user_id_col, "` or no `",
      session_id_col, "` and are left out: their session is unknown.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Stop when a session has views whose place in it is unknown.
#'
#' Sorting puts them last, which would make up an order. A view that is alone in
#' its session needs no time.
#' @param time,user,session Of the sorted views.
#' @noRd
.ga4_check_timestamps <- function(time, user, session, timestamp_col) {
  if (length(time) < 2L) {
    return(invisible(NULL))
  }
  joined <- .ga4_same_session(user, session)
  ordered <- c(FALSE, joined) | c(joined, FALSE)
  missing <- is.na(time) & ordered
  if (any(missing)) {
    n <- format(c(sum(missing), sum(ordered)), big.mark = ",", trim = TRUE)
    stop(
      "`events_df`: column '", timestamp_col, "' is missing for ", n[1L],
      " of the ", n[2L], " page views in sessions with more than one, so ",
      "their order is unknown. A 64-bit column that is read as R integers ",
      "becomes NA. With bigrquery, download it with ",
      "`bigint = \"integer64\"`.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Whether each sorted view but the first is in the session of the one before.
#' @noRd
.ga4_same_session <- function(user, session) {
  n <- length(user)
  (user[-1L] == user[-n]) & (session[-1L] == session[-n])
}

#' Build within-session consecutive from/to transition vectors.
#' @noRd
.ga4_build_transitions <- function(user, session, page,
                                   drop_self_transitions) {
  n <- length(page)

  # A transition is valid only between adjacent rows of the SAME session.
  same_session <- .ga4_same_session(user, session)

  from_vec <- page[-n][same_session]
  to_vec <- page[-1][same_session]

  # Drop transitions with an NA page on either side.
  keep <- !is.na(from_vec) & !is.na(to_vec)
  from_vec <- from_vec[keep]
  to_vec <- to_vec[keep]

  if (drop_self_transitions) {
    not_self <- from_vec != to_vec
    from_vec <- from_vec[not_self]
    to_vec <- to_vec[not_self]
  }

  list(from = from_vec, to = to_vec)
}

#' Aggregate from/to vectors into a stable-ordered transition-count edge list.
#' @noRd
.ga4_aggregate_transitions <- function(from_vec, to_vec, from_col, to_col,
                                       count_col) {
  agg <- stats::aggregate(
    list(count = rep(1L, length(from_vec))),
    by = list(from = from_vec, to = to_vec),
    FUN = sum
  )

  # Stable output order: by from, then to.
  agg <- agg[.name_order(agg$from, agg$to), , drop = FALSE]

  out <- data.frame(
    a = as.character(agg$from),
    b = as.character(agg$to),
    c = as.integer(agg$count)
  )
  names(out) <- c(from_col, to_col, count_col)
  row.names(out) <- NULL
  out
}
