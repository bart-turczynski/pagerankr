#' Score a Screaming Frog bundle with PageRank
#'
#' Thin convenience wrapper around [pagerank()] for the stable
#' [screaming_frog_bundle()] handoff object. Only `bundle$edges` enter the
#' graph. Raw observations and dedicated redirect, canonical, indexability, and
#' resource rows stay out of the edge list and are mapped to the existing
#' [pagerank()] arguments.
#'
#' @param bundle A `screaming_frog_bundle` object.
#' @param link_weights Weights for links by region, template and position, the
#'   result of [link_weights()]. Leave out `placement_col`, which this function
#'   fills from the bundle: `link_weights(placement_weights = c(nav = 0.1))`.
#'   The bundle's links also have the columns `container` for `container_col`
#'   and, from an All Outlinks export, `position_index` for `position_col`.
#'   `NULL` (default) weighs all links alike, unless a `preset` says otherwise.
#' @param link_origins Optional character vector of the links to keep, by where
#'   Screaming Frog saw them: `"html_only"` (in the raw HTML and not in the
#'   rendered page), `"rendered_only"` (the other way around) or `"both"`. So
#'   `c("html_only", "both")` keeps every link in the raw HTML and
#'   `c("rendered_only", "both")` every link in the rendered page. `NULL` keeps
#'   all links. The `origin_policy` of [screaming_frog_bundle()] works at
#'   import instead, where `"html"` and `"rendered"` keep links seen in both.
#' @param weight_col Optional existing edge weight column, forwarded to
#'   [pagerank()]. Cannot be combined with weights from `link_weights`.
#' @param apply_canonicals Logical flag (default `TRUE`). When `TRUE` the
#'   bundle's `rel=canonical` signals are folded into the graph via
#'   [pagerank()]'s `canonicals_df`. Set `FALSE` for an as-crawled run that
#'   preserves the crawled node identities (no canonical folding) — useful when
#'   canonicals point off the crawled domain (e.g. a mirror/staging host) and
#'   would otherwise relabel crawled pages onto uncrawled targets.
#' @param apply_redirects Logical flag (default `TRUE`). When `TRUE` the
#'   bundle's redirect signals are folded into the graph via [pagerank()]'s
#'   `redirects_df`. Set `FALSE` to skip redirect folding and keep the
#'   as-crawled node identities.
#' @param preset Optional named view forwarded to [pagerank()]'s `preset`, one
#'   of `"raw"` and `"content"`, or a [pr_preset()] result. The `"raw"` view
#'   switches off the canonical, redirect, indexability and status tables.
#'   Editing a `pr_preset("raw")` list keeps these defaults as long as it
#'   retains its name attribute. The audit labels the edited list `"custom"`.
#'   An explicit `apply_canonicals` or `apply_redirects` still overrides the
#'   `"raw"` default for that table. See `vignette("presets")`.
#' @param ... Additional scoring controls passed to [pagerank()], such as
#'   `self_loops`, `drop_isolates_flag`, `nofollow_action`,
#'   `robots_blocked_action`, `rurl_params`, prior settings, and `damping`.
#'
#' @return The [pagerank()] result data frame. It retains the
#'   `"transition_audit"` attribute from [pagerank()] and adds a
#'   `"screaming_frog_import"` attribute containing bundle diagnostics,
#'   provenance, and wrapper filtering/weighting choices.
#' @export
#'
#' @examples
#' internal <- data.frame(
#'   Address = c("https://example.com/", "https://example.com/a"),
#'   `Status Code` = c("200", "200"),
#'   check.names = FALSE
#' )
#' links <- data.frame(
#'   Type = "Hyperlink",
#'   Source = "https://example.com/",
#'   Destination = "https://example.com/a",
#'   Follow = "TRUE",
#'   check.names = FALSE
#' )
#' bundle <- screaming_frog_bundle(internal, links, "all_outlinks")
#' pagerank_screaming_frog(bundle)
pagerank_screaming_frog <- function(bundle,
                                    link_weights = NULL,
                                    link_origins = NULL,
                                    weight_col = NULL,
                                    apply_canonicals = TRUE,
                                    apply_redirects = TRUE,
                                    preset = NULL,
                                    ...) {
  .sf_check_unknown_args(...names(), pagerank_screaming_frog)
  # `missing()` is read here, in the frame that owns these formals: the prep
  # needs to know what the caller set, for the raw-preset flip and to leave
  # everything else to the preset.
  controls <- if (missing(weight_col)) list() else list(weight_col = weight_col)
  prep <- .sf_prepare_pr_args(
    bundle, link_weights, controls, link_origins, apply_canonicals,
    apply_redirects, preset, list(...), missing(apply_canonicals),
    missing(apply_redirects)
  )
  .sf_check_fold_rules(prep$pr_args)
  result <- do.call(pagerank, prep$pr_args)

  attr(result, "screaming_frog_import") <- .sf_build_import_attr(
    bundle, prep$input_edges, prep$edges,
    prep$link_weights[["accepted_placements"]], prep$link_origins,
    prep$link_weights[["placement_weights"]], prep$weight_col,
    prep$apply_canonicals, prep$apply_redirects, prep$apply_indexability,
    prep$apply_status
  )

  result
}

#' Validate a bundle and build the [pagerank()] argument list from it
#'
#' The shared bundle -> `pagerank()` adapter behind both
#' [pagerank_screaming_frog()] and [simulate_changes_screaming_frog()]. Runs the
#' wrapper-owned validation, applies the `"raw"` preset's declaration flip,
#' filters edges by link origin, and assembles the full `pagerank()` argument
#' list. Returns that list plus the pieces the scoring entry point needs to
#' build its import-audit attribute, so no bundle logic is duplicated between
#' the two entry points.
#'
#' @param controls `weight_col`, when the caller set it (an explicit `NULL`
#'   included). When not, it is left out of the `pagerank()` call too:
#'   [pagerank()] lets a preset fill only arguments missing from its call, so a
#'   forwarded default would beat the preset.
#' @param missing_canonicals,missing_redirects Whether the caller left
#'   `apply_canonicals` / `apply_redirects` at their defaults, captured via
#'   `missing()` in the public function's frame (the `"raw"` flip only overrides
#'   a defaulted flag).
#' @return A list with `pr_args`, and what the import audit records.
#'   `link_weights` and `weight_col` there are the caller's or the preset's.
#' @noRd
.sf_prepare_pr_args <- function(bundle, link_weights, controls, link_origins,
                                apply_canonicals, apply_redirects, preset, dots,
                                missing_canonicals, missing_redirects) {
  if (!inherits(bundle, "screaming_frog_bundle")) {
    stop("`bundle` must be a `screaming_frog_bundle` object.", call. = FALSE)
  }
  .sf_validate_bundle_for_pagerank(bundle)
  # do.call() would evaluate a quoted preset in the wrapper's frame.
  if (is.language(preset)) preset <- eval(preset, parent.frame())
  apply_canonicals <- .sf_validate_fold_flag(
    apply_canonicals, "apply_canonicals"
  )
  apply_redirects <- .sf_validate_fold_flag(apply_redirects, "apply_redirects")

  # The `raw` preset means "the graph exactly as crawled -- nothing applied."
  # The wrapper feeds pagerank() the bundle's declared canonical, redirect and
  # indexability tables, and folding any of that declared data IS an
  # application, so the raw view has to switch it all off. This cannot be
  # delegated to pagerank(): a preset sets policy, never data, so pagerank()
  # sees the wrapper-fed `canonicals_df` / `redirects_df` / `indexability_df`
  # as caller-named and (correctly) refuses to let the preset unset them. Hence
  # the flip lives here.
  #
  # Canonicals and redirects have public apply_* flags, so an explicitly passed
  # one still wins over the preset. Indexability has no such flag -- it drives
  # `robots_blocked_action`, which `raw` leaves at its "show" default, so a
  # robots-blocked page would otherwise route its inbound rank to the waste sink
  # even under raw. It is dropped for the raw view with no override, because
  # "raw but still honor robots-blocking" contradicts the view's definition.
  raw_view <- identical(.pr_preset_origin(preset), "raw")
  if (raw_view) {
    if (missing_canonicals) apply_canonicals <- FALSE
    if (missing_redirects) apply_redirects <- FALSE
  }
  apply_indexability <- !raw_view
  # Response status is crawl-observed health, not a declared directive, but
  # recognizing a 404 as response-dead is still an application, so the raw
  # "graph exactly as crawled" view leaves it off (a 4xx page is scored as an
  # ordinary vertex), mirroring the indexability flip above.
  apply_status <- !raw_view

  .sf_check_reserved_dots(dots)
  controls$link_weights <- .sf_link_weights(link_weights)
  # What pagerank() will use: the caller's controls, then the preset's. The
  # import audit records these, so it names the weights that shaped the scores.
  scoring <- .pr_resolve_preset(preset)
  used_weights <- .settings_with_preset(
    "link_weights", controls$link_weights, scoring[["link_weights"]]
  )
  scoring[names(controls)] <- controls
  .sf_validate_weight_col(scoring[["weight_col"]])
  # Checked here, not left to pagerank(), so the wrapper's own weight_col
  # presence check below cannot pre-empt the clearer combination error.
  .check_one_weight(used_weights, scoring[["weight_col"]], preset)

  edges <- bundle$edges
  input_edges <- nrow(edges)

  link_origins <- .sf_validate_link_origins(link_origins)
  edges <- .sf_filter_by_origins(edges, link_origins)

  .sf_check_weight_col_present(scoring[["weight_col"]], edges)
  .sf_check_nonempty_edges(edges)

  pr_args <- .sf_build_pr_args(
    edges, bundle, apply_redirects, apply_canonicals, apply_indexability,
    apply_status, controls, preset, dots
  )
  list(
    pr_args = pr_args,
    link_weights = used_weights,
    weight_col = scoring[["weight_col"]],
    input_edges = input_edges,
    edges = edges,
    apply_canonicals = apply_canonicals,
    apply_redirects = apply_redirects,
    apply_indexability = apply_indexability,
    apply_status = apply_status,
    link_origins = link_origins
  )
}

#' The `link_weights` of the `pagerank()` call, with the bundle's region column
#' @noRd
.sf_link_weights <- function(value) {
  settings <- .as_link_weights(value)
  if ("placement_col" %in% names(settings)) {
    stop(
      "Leave `placement_col` out of `link_weights`: the bundle's own ",
      "`placement` column is used.",
      call. = FALSE
    )
  }
  .merge_settings(settings, link_weights(placement_col = "placement"))
}

# The pagerank() arguments the wrappers fill from the bundle.
.sf_reserved_args <- c(
  "edge_list_df", "redirects_df", "canonicals_df", "indexability_df",
  "status_df", "nofollow_col"
)

#' Stop on a `...` name [pagerank()] would not accept, reserved ones aside.
#'
#' `own` is the public wrapper. A name close to a reserved argument gets no
#' suggestion, as the wrapper would refuse that argument too. `instead` adds
#' replacements for arguments the wrapper does not have. The old names for the
#' columns of the tables the wrapper fills are left to
#' `.sf_check_reserved_dots()` as well.
#' @noRd
.sf_check_unknown_args <- function(nms, own, instead = character(0)) {
  fed <- .sf_reserved_args
  .check_pagerank_args(
    c(fed, "preset", setdiff(nms, .sf_reserved_names())), own,
    instead = c(stats::setNames(rep(NA_character_, length(fed)), fed), instead)
  )
}

#' Stop on a fold rule whose table is switched off, naming the switch.
#' @param changes Redirects from a changeset, which count as a table too.
#' @noRd
.sf_check_fold_rules <- function(pr_args, changes = NULL) {
  if (!is.null(pr_args[["fold_rules"]])) {
    .resolve_fold_rules(
      pr_args[["fold_rules"]],
      redirects_df = c(pr_args[["redirects_df"]], changes),
      canonicals_df = pr_args[["canonicals_df"]],
      tables = list(
        redirects_df = "`apply_redirects = TRUE`",
        canonicals_df = "`apply_canonicals = TRUE`"
      )
    )
  }
  invisible(NULL)
}

# The reserved arguments, and the old ones that named the bundle's columns.
.sf_reserved_names <- function() {
  columns <- .old_args[!is.na(.old_args$column), ]
  c(
    .sf_reserved_args, columns$old[columns$arg %in% .sf_reserved_args],
    "placement_col"
  )
}

.sf_check_reserved_dots <- function(dots) {
  reserved <- intersect(names(dots), .sf_reserved_names())
  if (length(reserved) > 0L) {
    stop(
      "`pagerank_screaming_frog()` maps bundle component columns itself; ",
      "do not pass reserved pagerank argument(s): ",
      toString(reserved), ".",
      call. = FALSE
    )
  }
  invisible(NULL)
}

.sf_validate_weight_col <- function(weight_col) {
  if (is.null(weight_col)) {
    return(invisible(NULL))
  }
  if (!is.character(weight_col) || length(weight_col) != 1L) {
    stop("`weight_col` must be a single non-empty string or NULL.",
      call. = FALSE
    )
  }
  if (is.na(weight_col) || !nzchar(weight_col)) {
    stop("`weight_col` must be a single non-empty string or NULL.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

.sf_filter_by_origins <- function(edges, link_origins) {
  origin_keys <- .sf_link_origin_key(edges$link_origin)
  if (is.null(link_origins)) {
    return(edges)
  }
  edges[
    !is.na(origin_keys) & origin_keys %in% link_origins,
    ,
    drop = FALSE
  ]
}

.sf_check_weight_col_present <- function(weight_col, edges) {
  if (is.null(weight_col)) {
    return(invisible(NULL))
  }
  if (nrow(edges) > 0L && !(weight_col %in% names(edges))) {
    stop(
      "`weight_col` '", weight_col,
      "' is not present in `bundle$edges`. It has ", .shown_columns(edges), ".",
      call. = FALSE
    )
  }
  invisible(NULL)
}

.sf_check_nonempty_edges <- function(edges) {
  if (nrow(edges) == 0L) {
    stop(
      "`bundle` has no graph-eligible edges after Screaming Frog wrapper ",
      "filters; `pagerank_screaming_frog()` cannot score a node-only graph.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

.sf_build_pr_args <- function(edges, bundle, apply_redirects,
                              apply_canonicals, apply_indexability,
                              apply_status, controls, preset, dots) {
  redirects_df <- .sf_fold_table(bundle$redirects, apply_redirects)
  canonicals_df <- .sf_fold_table(bundle$canonicals, apply_canonicals)
  indexability_df <- if (apply_indexability) {
    .sf_nullable_df(bundle$indexability)
  } else {
    NULL
  }
  status_df <- if (apply_status) {
    .sf_status_df_from_bundle(bundle)
  } else {
    NULL
  }
  # Every control is named while `...` is matched, set or not, so a positional
  # value in `...` fills the same argument whichever controls the caller sets.
  held <- list(weight_col = NULL, link_weights = NULL)
  args <- .sf_name_args(c(
    list(
      edge_list_df = edges,
      redirects_df = redirects_df,
      canonicals_df = canonicals_df,
      indexability_df = indexability_df,
      status_df = status_df,
      nofollow_col = "nofollow",
      preset = preset
    ),
    held,
    dots
  ))
  if (isTRUE(args$reverse) && (!is.null(indexability_df) ||
                               !is.null(status_df))) {
    stop(
      "`reverse` cannot use the bundle's indexability or status tables. ",
      "Use `preset = 'raw'` or pass the links to pagerank().", call. = FALSE
    )
  }
  c(args[!(names(args) %in% names(held))], controls)
}

#' Give every value the full name of the `pagerank()` argument it fills.
#'
#' `pagerank()` itself reports a list it cannot match, so that one is returned
#' as it is.
#' @keywords internal
#' @noRd
.sf_name_args <- function(args) {
  call <- as.call(c(list(as.name("pagerank")), args))
  tryCatch(
    as.list(match.call(pagerank, call))[-1],
    error = function(e) args
  )
}

#' Build a `status_df` (url + status_code) from a bundle's node table.
#'
#' The node table carries the parsed integer `http_status` per crawled URL
#' (`.sf_internal_nodes`); this maps it to the `url` / `status_code` shape
#' `pagerank()` expects. Returns `NULL` when the bundle has no usable node
#' status column, so a link-only bundle degrades to "no status supplied"
#' rather than erroring.
#' @keywords internal
#' @noRd
.sf_status_df_from_bundle <- function(bundle) {
  nodes <- bundle$nodes
  if (
    !is.data.frame(nodes) ||
      nrow(nodes) == 0L ||
      !all(c("url", "http_status") %in% names(nodes))
  ) {
    return(NULL)
  }
  data.frame(
    url = as.character(nodes$url),
    status_code = nodes$http_status
  )
}

.sf_build_import_attr <- function(bundle, input_edges, edges,
                                  accepted_placements, link_origins,
                                  placement_weights, weight_col,
                                  apply_canonicals, apply_redirects,
                                  apply_indexability, apply_status = TRUE) {
  structure(
    list(
      diagnostics = bundle$diagnostics,
      provenance = bundle$provenance,
      scoring = list(
        input_edges = input_edges,
        # Rows handed to pagerank(), i.e. after the wrapper-owned origin
        # filter. The placement filter now runs inside pagerank(), which
        # records what it dropped in the transition audit's config$placement.
        edge_rows_to_pagerank = nrow(edges),
        accepted_placements = accepted_placements,
        link_origins = link_origins,
        placement_weights = placement_weights,
        weight_col = weight_col,
        apply_canonicals = apply_canonicals,
        apply_redirects = apply_redirects,
        apply_indexability = apply_indexability,
        apply_status = apply_status,
        canonicals_off_domain =
          bundle$diagnostics$counts$canonicals_off_domain,
        nofollow_col = "nofollow"
      )
    ),
    class = "screaming_frog_import_audit"
  )
}

.sf_validate_bundle_for_pagerank <- function(bundle) {
  required <- c(
    "edges", "redirects", "canonicals", "indexability",
    "diagnostics", "provenance"
  )
  missing <- setdiff(required, names(bundle))
  if (length(missing) > 0L) {
    stop(
      "`bundle` is missing required field(s): ",
      toString(missing), ".",
      call. = FALSE
    )
  }
  if (!is.data.frame(bundle$edges)) {
    stop("`bundle$edges` must be a data frame.", call. = FALSE)
  }
  edge_cols <- c("from", "to", "nofollow", "placement", "link_origin")
  missing_edge_cols <- setdiff(edge_cols, names(bundle$edges))
  if (length(missing_edge_cols) > 0L) {
    stop(
      "`bundle$edges` is missing required column(s): ",
      toString(missing_edge_cols), ".",
      call. = FALSE
    )
  }
  if (nrow(bundle$edges) == 0L) {
    stop(
      "`bundle` has no graph-eligible edges; ",
      "`pagerank_screaming_frog()` requires a link export with Hyperlink ",
      "edges, not a node-only bundle.",
      call. = FALSE
    )
  }
}

.sf_validate_fold_flag <- function(x, arg) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    stop("`", arg, "` must be a single `TRUE` or `FALSE`.", call. = FALSE)
  }
  x
}

.sf_validate_link_origins <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (!is.character(x) || anyNA(x)) {
    stop("`link_origins` must be a character vector or NULL.", call. = FALSE)
  }
  .sf_stop_on_old_origins(x)
  x <- unique(.pr_ascii_lower(trimws(x)))
  allowed <- c("html_only", "rendered_only", "both")
  if (!all(x %in% allowed)) {
    stop(
      "`link_origins` must contain only: ",
      toString(allowed), ".",
      call. = FALSE
    )
  }
  x
}

#' Stop on a name `link_origins` took before 0.2.0, giving the new one.
#'
#' It took Screaming Frog's own labels as well, so every spelling
#' `.sf_link_origin_key()` reads in the crawl data counts as an old name.
#' @noRd
.sf_stop_on_old_origins <- function(x) {
  key <- .sf_link_origin_key(x)
  old <- !is.na(key) & !duplicated(key)
  if (!any(old)) {
    return(invisible(NULL))
  }
  meaning <- c(
    html_only = paste(
      ", links in the raw HTML only. For every link in the raw HTML, use",
      "c(\"html_only\", \"both\")"
    ),
    rendered_only = paste(
      ", links in the rendered page only. For every link in the rendered",
      "page, use c(\"rendered_only\", \"both\")"
    ),
    both = ", links in the raw HTML and the rendered page"
  )
  stop(
    "The values of `link_origins` have new names:\n",
    paste0(
      "* \"", x[old], "\" is now \"", key[old], "\"", meaning[key[old]], ".",
      collapse = "\n"
    ),
    call. = FALSE
  )
}

#' Where a link was seen, from the label in the crawl data.
#' @return `"html_only"`, `"rendered_only"`, `"both"` or `NA`.
#' @noRd
.sf_link_origin_key <- function(x) {
  value <- .pr_ascii_lower(trimws(as.character(x)))
  out <- rep(NA_character_, length(value))
  out[value == "html"] <- "html_only"
  out[value %in% c("rendered", "rendered html")] <- "rendered_only"
  out[value %in% c("html_rendered", "html & rendered html")] <- "both"
  out[is.na(x) | value == ""] <- NA_character_
  out
}

# A crawl without redirects still counts as given, so that one set of
# `fold_rules` works for every crawl. A table switched off does not.
.sf_fold_table <- function(x, apply) {
  if (!apply) {
    return(NULL)
  }
  if (.df_has_rows(x)) x else .no_folds
}

.sf_nullable_df <- function(x) {
  if (is.data.frame(x) && nrow(x) > 0L) {
    x
  } else {
    NULL
  }
}
