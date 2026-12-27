#' Import Screaming Frog All Inlinks or All Outlinks observations
#'
#' Normalizes a Screaming Frog **All Inlinks** or **All Outlinks** CSV or data
#' frame. Both exports retain their native `Source -> Destination` orientation.
#' Raw observations are kept separately from graph-eligible edges, and URLs are
#' preserved for one downstream canonicalization pass.
#'
#' Only `Type = "Hyperlink"` observations are graph-eligible. `Follow` is the
#' authoritative field used to derive `nofollow`; `Rel` is parsed independently
#' for disagreement diagnostics, and decides where `Follow` is blank or can't be
#' read. Duplicate observations are not aggregated.
#'
#' A warning names the cells of `Follow` and `Status Code` that are filled and
#' can't be read, such as `FALSCH` for `false`, and an export without any
#' hyperlink.
#'
#' @param x A path to an All Inlinks/All Outlinks CSV file or an equivalent
#'   data frame.
#' @param export_kind Declared export provenance: `"all_inlinks"` or
#'   `"all_outlinks"`. This never changes edge orientation.
#' @param origin_policy Which DOM observations may become graph edges:
#'   `"all"` (default), `"html"`, or `"rendered"`. Combined
#'   `"HTML & Rendered HTML"` observations qualify for either selective policy.
#'   The raw observation table is never filtered.
#' @param endpoint_action How graph-eligible rows with a blank source or
#'   destination are handled: `"drop"` (default) or `"error"`. Such rows remain
#'   in `observations` in either mode.
#'
#' @return An object of class `screaming_frog_links` with components:
#'   \describe{
#'     \item{observations}{Normalized observations in input row order.}
#'     \item{edges}{Unaggregated, graph-eligible `from` / `to` rows with
#'       nofollow, placement, origin, and link provenance. `position_index`
#'       carries each link's reading-order rank among its source page's
#'       content links (`1` = first), materialized from document order for
#'       `all_outlinks` and `NA` otherwise; it feeds `position_col` in
#'       [link_weights()].}
#'     \item{diagnostics}{Input, eligibility, endpoint, type, origin,
#'       Follow/Rel, and schema counts plus row-level issues.}
#'     \item{provenance}{Export kind, source, policy, retained input-row IDs,
#'       and detected columns.}
#'   }
#'
#' @export
#' @examples
#' links <- data.frame(
#'   Type = c("Hyperlink", "Image"),
#'   Source = c("https://example.com/", "https://example.com/"),
#'   Destination = c("https://example.com/a", "https://example.com/logo.png"),
#'   Follow = c("TRUE", "TRUE"),
#'   check.names = FALSE
#' )
#' imported <- screaming_frog_links(links, "all_outlinks")
#' imported$edges
screaming_frog_links <- function(x,
                                 export_kind = c(
                                   "all_inlinks", "all_outlinks"
                                 ),
                                 origin_policy = c(
                                   "all", "html", "rendered"
                                 ),
                                 endpoint_action = c("drop", "error")) {
  export_kind <- .match_choice(export_kind)
  origin_policy <- .match_choice(origin_policy)
  endpoint_action <- .match_choice(endpoint_action)

  raw <- sf_read_input(x, export_kind)
  schema <- attr(raw, "sf_schema")
  input_rows <- nrow(raw)
  input_row <- seq_len(input_rows)
  fields <- sf_contract()$links$order
  missing_optional <- setdiff(
    setdiff(fields, sf_contract()$links$required),
    names(raw)
  )
  raw <- .sf_add_missing_columns(raw, fields)

  d <- .sf_links_classify(raw, origin_policy)
  if (endpoint_action == "error" && any(d$invalid_graph_endpoints)) {
    stop(
      "Screaming Frog link input has ",
      sum(d$invalid_graph_endpoints),
      " graph-eligible row(s) with a blank source or destination.",
      call. = FALSE
    )
  }
  .sf_warn_links(raw, d, origin_policy, schema)

  observations <- .sf_links_observations(raw, input_row, d)
  edges <- .sf_links_edges(raw, input_row, d, export_kind)
  issues <- .sf_links_issues(raw, input_row, d)
  diagnostics <- .sf_links_diagnostics(
    raw, d, observations, edges, input_rows, missing_optional, schema, issues
  )
  provenance <- .sf_links_provenance(
    x, export_kind, origin_policy, endpoint_action,
    schema, input_rows, input_row, d
  )

  structure(
    list(
      observations = observations,
      edges = edges,
      diagnostics = diagnostics,
      provenance = provenance
    ),
    class = "screaming_frog_links"
  )
}

#' Derive per-row link classifications, edge selection, and issue flags
#'
#' @keywords internal
#' @noRd
.sf_links_classify <- function(raw, origin_policy) {
  follow <- sf_parse_follow(raw$follow)
  rel_nofollow <- sf_rel_nofollow(raw$rel)
  # Placement prefers the DOM path, which carries the enclosing region even
  # when a <nav> is nested inside it; Link Position is the fallback for rows
  # (or crawls) with no path. See sf_region_from_path().
  position_placement <- sf_normalize_position(raw$link_position)
  placement <- sf_region_from_path(raw$link_path)
  from_position <- is.na(placement)
  placement[from_position] <- position_placement[from_position]
  # Component identity for the boilerplate detector. Unlike placement there is
  # no Link Position fallback: a row with no path has no component identity, and
  # guessing one from a region label would invent evidence.
  container <- sf_container_from_path(raw$link_path)
  status_code <- .sf_parse_status_code(raw$status_code)
  graph_type <- sf_graph_eligible(raw$type)
  valid_source <- !is.na(raw$source)
  valid_destination <- !is.na(raw$destination)
  valid_endpoints <- valid_source & valid_destination
  origin_eligible <- .sf_origin_eligible(raw$link_origin, origin_policy)
  edge_rows <- graph_type & valid_endpoints & origin_eligible
  invalid_graph_endpoints <- graph_type & !valid_endpoints

  invalid_follow <- !is.na(raw$follow) & is.na(follow)
  follow_rel_disagreement <- !is.na(follow) & !is.na(rel_nofollow) &
    ((!follow) != rel_nofollow)
  unmapped_position <- !is.na(raw$link_position) & is.na(position_placement)
  invalid_status <- .sf_is_unread_status(raw$status_code, status_code)

  list(
    follow = follow,
    nofollow = ifelse(is.na(follow), rel_nofollow, !follow),
    rel_nofollow = rel_nofollow,
    placement = placement,
    container = container,
    placement_from_position = from_position & !is.na(placement),
    status_code = status_code,
    graph_type = graph_type,
    valid_source = valid_source,
    valid_destination = valid_destination,
    valid_endpoints = valid_endpoints,
    origin_eligible = origin_eligible,
    edge_rows = edge_rows,
    invalid_graph_endpoints = invalid_graph_endpoints,
    invalid_follow = invalid_follow,
    follow_rel_disagreement = follow_rel_disagreement,
    unmapped_position = unmapped_position,
    invalid_status = invalid_status
  )
}

#' Warn about links that don't count as the export says
#' @param d From `.sf_links_classify()`.
#' @keywords internal
#' @noRd
.sf_warn_links <- function(raw, d, origin_policy, schema) {
  .sf_warn_unread(
    raw$follow[d$invalid_follow], schema$columns[["follow"]],
    "Those links count as followed unless `Rel` says nofollow."
  )
  .sf_warn_unread_status(raw$status_code[d$invalid_status], schema)
  if (nrow(raw) > 0L && !any(d$graph_type)) {
    warning(
      "The Screaming Frog link export has no row of the type ",
      toString(sQuote(sf_contract()$graph_eligible_types, FALSE)),
      ", so no link counts. Its types are: ",
      toString(sQuote(utils::head(unique(raw$type), 5L), FALSE)), ".",
      call. = FALSE
    )
  }
  if (any(d$graph_type) && origin_policy != "all" &&
    all(is.na(raw$link_origin))) {
    warning(
      "The Screaming Frog link export doesn't say where its links come from ",
      "(`Link Origin`), so `origin_policy = \"", origin_policy,
      "\"` leaves out every link.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Build the lossless normalized link observation table
#'
#' @keywords internal
#' @noRd
.sf_links_observations <- function(raw, input_row, d) {
  data.frame(
    input_row = input_row,
    type = raw$type,
    source = raw$source,
    source_segments = as.character(raw$source_segments),
    destination = raw$destination,
    destination_segments = as.character(raw$destination_segments),
    size_bytes = .sf_parse_number(raw$size_bytes),
    alt_text = raw$alt_text,
    anchor = raw$anchor,
    http_status = d$status_code,
    status = raw$status,
    crawlability = raw$crawlability,
    follow = d$follow,
    target = raw$target,
    rel = raw$rel,
    rel_nofollow = d$rel_nofollow,
    path_type = raw$path_type,
    link_path = raw$link_path,
    link_position = raw$link_position,
    placement = d$placement,
    container = d$container,
    link_origin = raw$link_origin
  )
}

#' Build the graph-eligible edge table
#'
#' @keywords internal
#' @noRd
.sf_links_edges <- function(raw, input_row, d, export_kind) {
  edge_rows <- d$edge_rows
  follow <- d$follow
  data.frame(
    input_row = input_row[edge_rows],
    from = raw$source[edge_rows],
    to = raw$destination[edge_rows],
    nofollow = d$nofollow[edge_rows],
    follow = follow[edge_rows],
    rel = raw$rel[edge_rows],
    rel_nofollow = d$rel_nofollow[edge_rows],
    anchor = raw$anchor[edge_rows],
    alt_text = raw$alt_text[edge_rows],
    target = raw$target[edge_rows],
    path_type = raw$path_type[edge_rows],
    link_path = raw$link_path[edge_rows],
    link_position = raw$link_position[edge_rows],
    placement = d$placement[edge_rows],
    container = d$container[edge_rows],
    position_index = .sf_content_position_index(
      raw$source[edge_rows], d$placement[edge_rows], export_kind
    ),
    link_origin = raw$link_origin[edge_rows],
    destination_status_code = d$status_code[edge_rows],
    destination_status = raw$status[edge_rows],
    destination_crawlability = raw$crawlability[edge_rows]
  )
}

#' Reading-order position index among a source's main-content links
#'
#' Materializes `link_weights()`'s `position_col` at ingest, while row order is
#' still trustworthy. Rows arrive in the export's file order, so a per-source
#' running count over the **content**-placement edges is each link's reading-
#' order rank -- `1` for the first content link on the page, `2` for the second.
#'
#' Only **All Outlinks** carries document order (it is grouped by source and its
#' row order *is* the order links were met); All Inlinks is grouped by
#' destination and its row order is destination-alphabetical, so an index built
#' from it would rank pages by the spelling of their destination URLs. The index
#' is therefore left `NA` for anything but an `all_outlinks` export, which makes
#' the positional-decay axis inert rather than wrong if it is switched on.
#'
#' Chrome links (nav / header / footer / aside, and any row with no placement)
#' get `NA`: reading order among them is not the signal, and their discount is
#' the placement axis's job.
#'
#' @keywords internal
#' @noRd
.sf_content_position_index <- function(from, placement, export_kind) {
  idx <- rep(NA_integer_, length(from))
  if (!identical(export_kind, "all_outlinks")) {
    return(idx)
  }
  is_content <- !is.na(placement) & placement == "content" & !is.na(from)
  if (!any(is_content)) {
    return(idx)
  }
  src <- from[is_content]
  idx[is_content] <- as.integer(
    stats::ave(seq_along(src), match(src, src), FUN = seq_along)
  )
  idx
}

#' Assemble row-level link issue records
#'
#' @keywords internal
#' @noRd
.sf_links_issues <- function(raw, input_row, d) {
  issues <- data.frame(
    input_row = integer(0),
    field = character(0),
    value = character(0),
    issue = character(0)
  )
  issues <- .sf_append_issues(
    issues, input_row[!d$valid_source], "source", raw$source[!d$valid_source],
    "missing_endpoint"
  )
  issues <- .sf_append_issues(
    issues, input_row[!d$valid_destination], "destination",
    raw$destination[!d$valid_destination], "missing_endpoint"
  )
  issues <- .sf_append_issues(
    issues, input_row[d$invalid_follow], "follow", raw$follow[d$invalid_follow],
    "invalid_follow_value"
  )
  issues <- .sf_append_issues(
    issues, input_row[d$follow_rel_disagreement], "rel",
    raw$rel[d$follow_rel_disagreement], "follow_rel_disagreement"
  )
  issues <- .sf_append_issues(
    issues, input_row[d$unmapped_position], "link_position",
    raw$link_position[d$unmapped_position], "unmapped_position"
  )
  issues <- .sf_append_issues(
    issues, input_row[d$invalid_status], "status_code",
    raw$status_code[d$invalid_status], "invalid_status_code"
  )
  issues
}

#' Build the link import diagnostics list
#'
#' @keywords internal
#' @noRd
.sf_links_diagnostics <- function(raw, d, observations, edges, input_rows,
                                  missing_optional, schema, issues) {
  excluded_types <- unique(raw$type[!d$graph_type & !is.na(raw$type)])
  list(
    input_rows = input_rows,
    observation_rows = nrow(observations),
    graph_type_rows = sum(d$graph_type),
    edge_rows = nrow(edges),
    duplicate_observation_rows = .sf_duplicate_link_rows(raw),
    dropped_missing_source = sum(d$graph_type & !d$valid_source),
    dropped_missing_destination = sum(d$graph_type & !d$valid_destination),
    dropped_invalid_endpoints = sum(d$invalid_graph_endpoints),
    excluded_type_rows = sum(!d$graph_type),
    excluded_types = excluded_types,
    excluded_origin_rows = sum(
      d$graph_type & d$valid_endpoints & !d$origin_eligible
    ),
    invalid_follow_values = sum(d$invalid_follow),
    follow_rel_disagreements = sum(d$follow_rel_disagreement),
    unmapped_position_rows = sum(d$unmapped_position),
    placement_from_position_rows = sum(d$placement_from_position),
    container_rows = sum(!is.na(d$container)),
    invalid_status_codes = sum(d$invalid_status),
    missing_optional_columns = missing_optional,
    ignored_columns = schema$ignored_columns,
    issues = issues
  )
}

#' Build the link import provenance list
#'
#' @keywords internal
#' @noRd
.sf_links_provenance <- function(x, export_kind, origin_policy, endpoint_action,
                                 schema, input_rows, input_row, d) {
  list(
    export_kind = export_kind,
    source = if (is.data.frame(x)) "<data.frame>" else x,
    origin_policy = origin_policy,
    endpoint_action = endpoint_action,
    detected_columns = schema$columns,
    aliases = schema$aliases,
    ignored_columns = schema$ignored_columns,
    input_rows = input_rows,
    retained_input_row_ids = input_row[d$edge_rows]
  )
}

.sf_origin_eligible <- function(x, policy) {
  if (identical(policy, "all")) {
    return(rep(TRUE, length(x)))
  }
  value <- .pr_ascii_lower(trimws(as.character(x)))
  if (identical(policy, "html")) {
    value %in% c("html", "html & rendered html")
  } else {
    value %in% c("rendered html", "html & rendered html")
  }
}

.sf_duplicate_link_rows <- function(x) {
  sum(duplicated(x) | duplicated(x, fromLast = TRUE))
}
