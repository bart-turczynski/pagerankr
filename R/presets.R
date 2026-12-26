#' Named argument bundles for common PageRank views
#'
#' [pagerank()] exposes many graph-preparation knobs. A **preset** is a small,
#' named bundle of those arguments describing one recurring *view* of the link
#' graph, so a view is a one-liner instead of a hand-assembled argument list.
#'
#' `pr_preset()` returns the bundle as a plain named list. Print it to see
#' exactly what a preset does, or change it and pass the result as `preset`.
#' `pagerank(edges, preset = "raw")` and `pagerank(edges, preset =
#' pr_preset("raw"))` are the same.
#'
#' @section Presets:
#'
#' \describe{
#'   \item{`"raw"`}{The graph exactly as crawled: nothing is applied. Self
#'     loops are kept, isolates are kept, `rel=nofollow` is ignored (the edge
#'     votes like any other), and fold-map entries pointing at uncrawled
#'     targets are dropped rather than relabeling crawled pages onto phantom
#'     vertices. This is the faithful baseline to compare every other view
#'     against.}
#'   \item{`"content"`}{Weights edges by the page region they were found in:
#'     links in the main content keep their full vote, while links in
#'     navigation, header, footer and aside are discounted to a tenth. Site
#'     chrome is typically the large majority of a crawl's edges, so left
#'     unweighted it *manufactures* the ranking. Edges are **downweighted, never
#'     dropped** -- placement is a heuristic classification, so a misclassified
#'     content link at 0.1 is a small error where a dropped one is a silent
#'     deletion, and dropping most of the graph would also manufacture isolates
#'     and dangling pages. All five placement terms are named explicitly, so
#'     this is a complete recipe rather than a partial adjustment.
#'
#'   This preset sets policy. The *data* is the column with the regions, which
#'   you name: `link_weights = link_weights(placement_col = "region")`. Without
#'   it the call stops. [pagerank_screaming_frog()] names the bundle's own
#'   column, so `preset = "content"` works there directly.}
#' }
#'
#' `preset` takes a single bundle. `"content"` sets only `placement_weights` in
#' [link_weights()] and leaves everything else at its default.
#'
#' @section Provenance:
#'
#' The [transition_audit] attached to a [pagerank()] result records which
#' preset produced it, in `audit$config$preset`: the preset name for a
#' registered preset (whether passed by name or as a `pr_preset()` result),
#' `"custom"` for an edited or hand-written bundle, and `NULL` otherwise.
#' [pagerank_screaming_frog()] still uses the original view to decide which
#' crawl tables to supply. Save the call and input tables to repeat the run.
#'
#' @section Precedence:
#'
#' Arguments resolve **explicit argument > preset > base default**. A preset
#' value is applied only to arguments the caller did not name, so an explicit
#' argument is never silently overridden:
#'
#' ```r
#' pagerank(edges, preset = "raw")                        # nofollow kept
#' pagerank(edges, preset = "raw", nofollow_action = "drop")  # "drop" wins
#' ```
#'
#' In a settings object, from [fold_rules()], [link_weights()] or
#' [prior_rules()], the rule holds setting by setting: the ones you name win,
#' and the preset fills the others. `link_weights = NULL` names none, so the
#' preset's weights stay; `link_weights(placement_weights = NULL)` turns them
#' off.
#'
#' This holds through the wrappers that forward `...` to [pagerank()]
#' ([cheirank()], [trustrank()], [topic_sensitive_pagerank()],
#' [topic_feeder_pagerank()], [pagerank_screaming_frog()]), with one
#' boundary: arguments a wrapper sets itself are wrapper-owned and a preset
#' cannot change them.
#'
#' @param name A single string naming a registered preset. See "Presets".
#'
#' @return A named list of [pagerank()] arguments.
#' @seealso `vignette("presets")` for each preset's full expansion, worked
#'   examples, and the precedence rule.
#' @export
#' @examples
#' pr_preset("raw")
#' pr_preset("content")
#'
#' edges <- data.frame(from = c("A", "B"), to = c("B", "C"))
#'
#' # Equivalent ways to run the raw view
#' pagerank(edges, preset = "raw")
#' do.call(pagerank, c(list(edges), pr_preset("raw")))
#'
#' # An explicit argument always wins over the preset
#' pagerank(edges, preset = "raw", drop_isolates_flag = TRUE)
#'
#' # "content" needs a placement column to read regions from. B is linked from
#' # the main content and C only from the footer, so B outranks C.
#' placed <- data.frame(
#'   from = c("A", "A", "B", "C"),
#'   to = c("B", "C", "A", "A"),
#'   region = c("content", "footer", "content", "content")
#' )
#' pagerank(
#'   placed,
#'   preset = "content",
#'   link_weights = link_weights(placement_col = "region")
#' )
pr_preset <- function(name) {
  registry <- .pr_preset_registry()
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("`name` must be a single preset name (a string).", call. = FALSE)
  }
  .pr_check_old_preset(name)
  if (!name %in% names(registry)) {
    stop(
      "Unknown preset \"",
      name,
      "\". Available presets: ",
      toString(names(registry)),
      ".",
      call. = FALSE
    )
  }
  # Tag the bundle with its name so provenance survives
  # `pagerank(edges, preset = pr_preset("raw"))` -- the list form is still just
  # a plain named list, but the audit can tell it apart from a hand-rolled one.
  structure(registry[[name]], pr_preset_name = name)
}

# Presets of version 0.1, and what to write now.
.pr_check_old_preset <- function(name) {
  now <- c(
    declared = "It only repeated the defaults, so leave `preset` out.",
    reversed = "Use `cheirank()`, or `reverse = TRUE` in `pagerank()`."
  )
  if (name %in% names(now)) {
    stop("The preset \"", name, "\" is gone. ", now[[name]], call. = FALSE)
  }
  invisible(NULL)
}

# Single source of truth for preset names and their expansions. Every entry
# must be a named list of `pagerank()` formals (enforced by tests) so that a
# preset can never introduce an argument `pagerank()` does not have.
.pr_preset_registry <- function() {
  list(
    raw = list(
      self_loops = "keep",
      drop_isolates_flag = FALSE,
      nofollow_action = "keep",
      fold_rules = .as_general(fold_rules(out_of_scope = "keep"))
    ),
    # All five placements are named on purpose. Placements absent from
    # `placement_weights` keep weight 1, so a partial recipe such as
    # `c(nav = 0.1)` would leave footer and aside outweighing nav tenfold. A
    # preset is a *complete* recipe, so it names every term.
    content = list(
      link_weights = .as_general(link_weights(
        placement_weights = c(
          content = 1,
          nav = 0.1,
          header = 0.1,
          footer = 0.1,
          aside = 0.1
        )
      ))
    )
  )
}

# Normalize `preset` (NULL / name / hand-rolled list) to a named list of
# `pagerank()` arguments. Hand-rolled lists are validated against
# `pagerank()`'s formals so a typo fails loudly here instead of silently
# sliding through `...` into compute_pagerank().
.pr_resolve_preset <- function(preset) {
  if (is.null(preset)) {
    return(list())
  }
  if (is.character(preset)) {
    return(pr_preset(preset))
  }
  if (!is.list(preset)) {
    stop(
      "`preset` must be a preset name, a `pr_preset()` result, or NULL.",
      call. = FALSE
    )
  }
  .pr_check_preset_names(preset)
  preset
}

.pr_check_preset_names <- function(preset) {
  nms <- names(preset)
  if (length(preset) > 0L && (is.null(nms) || !all(nzchar(nms)))) {
    stop("Every element of a `preset` list must be named.", call. = FALSE)
  }
  if (anyDuplicated(nms) > 0L) {
    stop(
      "Duplicated `preset` argument(s): ",
      toString(unique(nms[duplicated(nms)])),
      ".",
      call. = FALSE
    )
  }
  reserved <- c("edge_list_df", "preset", "...")
  bad_reserved <- intersect(nms, reserved)
  if (length(bad_reserved) > 0L) {
    stop(
      "A `preset` cannot set: ",
      toString(bad_reserved),
      ".",
      call. = FALSE
    )
  }
  unknown <- setdiff(nms, names(formals(pagerank)))
  if (length(unknown) > 0L) {
    renamed <- .old_arg_messages(
      unknown, names(formals(pagerank)), " in `preset`"
    )
    if (!all(is.na(renamed))) {
      renamed <- renamed[!is.na(renamed) & nzchar(renamed)]
      stop(paste(renamed, collapse = "\n"), call. = FALSE)
    }
    stop(
      "`preset` contains argument(s) `pagerank()` does not have: ",
      toString(unknown),
      ".",
      call. = FALSE
    )
  }
  invisible(NULL)
}

# Provenance label for the `preset` argument, recorded in the transition audit
# so a result says which named view produced it. A registry preset is recorded
# by name; a hand-rolled bundle is recorded as "custom" (its expansion is
# already visible in the rest of the config); no preset is recorded as NULL.
.pr_preset_label <- function(preset) {
  name <- .pr_preset_origin(preset)
  if (!is.null(preset) && is.list(preset) &&
      name %in% names(.pr_preset_registry()) &&
      !identical(preset, pr_preset(name))) {
    return("custom")
  }
  name
}

.pr_preset_origin <- function(preset) {
  if (is.null(preset)) {
    return(NULL)
  }
  if (is.character(preset)) {
    return(preset)
  }
  name <- attr(preset, "pr_preset_name", exact = TRUE)
  if (is.character(name) && length(name) == 1L) {
    return(name)
  }
  "custom"
}

# Apply a preset into `env` (a `pagerank()` evaluation frame), honoring the
# precedence rule explicit arg > preset > base default: only arguments absent
# from `mcall` (the matched call, dots expanded) are written, and an argument
# that takes a settings object is joined with the preset's setting by setting.
# Returns the names actually applied, invisibly.
.pr_apply_preset <- function(preset, mcall, env) {
  values <- .pr_resolve_preset(preset)
  joined <- intersect(names(values), .settings_args)
  for (arg in joined) {
    given <- if (arg %in% names(mcall)) .as_settings(env[[arg]], arg)
    values[[arg]] <- .settings_with_preset(arg, given, values[[arg]])
  }
  applied <- c(setdiff(names(values), c(names(mcall), joined)), joined)
  if (length(applied) > 0L) {
    list2env(values[applied], envir = env)
  }
  invisible(applied)
}
