#' @title Weights for links by region, template and position
#' @description Not every link on a page deserves the same vote. The menu links
#'   to the same few pages everywhere, a "related articles" box repeats itself,
#'   and the first link of a text is clicked more than the last. Pass the result
#'   to [pagerank()] as `link_weights` to make such links count less.
#'
#'   There are three parts, and each one reads a column of the links table that
#'   you name:
#'
#'   * **Region** (`placement_col`): menu, header, footer and sidebar links
#'     count less than links in the main content, by `placement_weights`.
#'   * **Template** (`container_col`): links that a part of the template repeats
#'     on many pages count less, by `boilerplate_weight`.
#'   * **Position** (`position_col`): a later link on a page counts less than an
#'     earlier one, by `position_transform`.
#'
#'   A part you leave out changes nothing, and a column is only read when you
#'   name it here. `container_col` and `position_col` work on their own;
#'   `placement_col` needs `placement_weights` or `accepted_placements` beside
#'   it. When the links already have a column of weights, use `weight_col` in
#'   [pagerank()] instead. It can't be combined with weights from here, only
#'   with `accepted_placements`.
#'
#' @param placement_col Column with the region of each link: `"content"`,
#'   `"nav"`, `"header"`, `"footer"` or `"aside"`, in any case. Another label
#'   gives a warning; an empty one does not. For Screaming Frog's labels see
#'   [sf_normalize_position()]; [pagerank_screaming_frog()] fills this in
#'   itself.
#' @param accepted_placements Regions to keep. Links elsewhere, or without a
#'   region, are dropped. This changes which pages are linked at all: a page
#'   reached only through the menu loses its links. A small weight in
#'   `placement_weights` keeps them, and [audit_content_links()] lists these
#'   pages. Needs `placement_col`.
#' @param placement_weights Weight of each region, a named vector such as
#'   `c(nav = 0.1, footer = 0.1)`. A region without a name in it keeps the
#'   weight `1`. Needs `placement_col`.
#' @param container_col Column that names the part of the template each link
#'   sits in, the same on every page that part appears on, such as an element
#'   ID or a path from [sf_container_from_path()].
#' @param boilerplate_threshold A link is a template link when the part it sits
#'   in links to the same target on at least this share of its pages. A number
#'   in `(0, 1]`, default `0.5`. `1` means the part links there on every page.
#'   Needs `container_col`.
#' @param min_container_pages A part on fewer pages than this is not judged,
#'   since its shares say little: on three pages only `0.33`, `0.67` and `1` are
#'   possible. Default `10`, a judgment call. Needs `container_col`.
#' @param boilerplate_weight Weight of a template link, in `(0, 1]`, default
#'   `0.5`. Needs `container_col`.
#' @param position_col Numeric column with the position of each link on its
#'   page: `1` for the first link, `2` for the second. It has to come from the
#'   crawl, in document order; the order of the rows is never used. A link
#'   without a position keeps its weight. For Screaming Frog, the bundle's
#'   `position_index` column holds it when the links come from an All Outlinks
#'   export.
#' @param position_transform How weights fall with the position:
#'   \describe{
#'     \item{`"zipf"`}{(default) `1 / rank^position_exponent`. The first link
#'       keeps its weight, and later ones drop fast.}
#'     \item{`"rank_linear"`}{Evenly, from `1` for the first of `n` links to
#'       `1 / n` for the last.}
#'   }
#'   The rank is the place of a link among those of its page that are kept and
#'   have a position, so positions 5, 10 and 20 count as 1, 2 and 3. Pages are
#'   taken as crawled: `/x` and `/x?utm_source=a` each have a first link. If you
#'   clean the links yourself before the call, the two count as one page. Needs
#'   `position_col`.
#' @param position_exponent How steeply `"zipf"` falls, a positive number.
#'   Default `1`; more is steeper. Needs `position_col`.
#' @param position_floor Smallest weight a position can give, in `(0, 1]`.
#'   Default `0.01`, so a late link never drops out. Needs `position_col`.
#' @param ... Not used. An argument name from before version 0.2.0 stops with
#'   its new name.
#'
#' @details
#' ## How the parts combine
#'
#' Region and template describe the same thing, that a link belongs to the
#' frame of the site and not to the text. So they don't multiply: a template
#' link gets the smaller of the two weights. A menu link that repeats on every
#' page gets `0.1` from its region, not `0.1 * 0.5`. Any other link keeps the
#' weight of its region, also one above `1`. Position is a separate matter, and
#' multiplies: with a template weight of `0.5`, the first link of a page gets
#' `0.5 * 1` and the tenth `0.5 * 0.1`.
#'
#' `accepted_placements` drops links before anything is counted. Several links
#' between two pages become one, as `duplicate_edge_policy` in [pagerank()]
#' says.
#'
#' ## Settings that need another one
#'
#' Each part does nothing without its column, so a setting whose column is
#' missing stops the call. To turn a part off that a preset sets, pass `NULL`
#' for its column or for `placement_weights`.
#'
#' ## With a preset
#'
#' The object holds only the settings you name, and `preset = "content"`, which
#' sets `placement_weights` for all five regions, fills the others. The preset
#' can't know your column, so name it:
#' `pagerank(links, preset = "content", link_weights =
#' link_weights(placement_col = "region"))`.
#'
#' @return An object that holds the settings you named, for `link_weights`.
#' @seealso [pr_preset()] for ready weights by region,
#'   `vignette("boilerplate")` for the template part, and [transition_audit] for
#'   the counts each part leaves in the result.
#' @export
#' @examples
#' links <- data.frame(
#'   from = c("A", "A", "B", "C"),
#'   to = c("B", "C", "A", "A"),
#'   region = c("content", "footer", "content", "content"),
#'   position = c(1, 2, 1, 1)
#' )
#'
#' # A links to B in its text and to C in its footer, so B scores higher.
#' pagerank(
#'   links,
#'   link_weights = link_weights(
#'     placement_col = "region",
#'     placement_weights = c(footer = 0.1)
#'   )
#' )
#'
#' # Later links count less.
#' pagerank(links, link_weights = link_weights(position_col = "position"))
link_weights <- function(
  placement_col = NULL,
  accepted_placements = NULL,
  placement_weights = NULL,
  container_col = NULL,
  boilerplate_threshold = 0.5,
  min_container_pages = 10,
  boilerplate_weight = 0.5,
  position_col = NULL,
  position_transform = c("zipf", "rank_linear"),
  position_exponent = 1,
  position_floor = 0.01,
  ...
) {
  .check_setting_names("link_weights", ...names(), ...length())
  settings <- mget(.named_settings("link_weights", match.call()))
  if ("position_transform" %in% names(settings)) {
    settings$position_transform <- .match_setting(
      position_transform, .pr_position_transforms(), "position_transform",
      "link_weights"
    )
  }
  .new_settings("link_weights", settings)
}

#' Read a `link_weights` argument: the result of `link_weights()`, or `NULL`.
#' @keywords internal
#' @noRd
.as_link_weights <- function(value) {
  if (is.null(value)) {
    return(link_weights())
  }
  if (!inherits(value, "link_weights")) {
    stop(
      "`link_weights` must be the result of `link_weights()`, such as ",
      "`link_weights(placement_col = \"region\", ",
      "placement_weights = c(nav = 0.1))`. For a column of weights use ",
      "`weight_col`.",
      call. = FALSE
    )
  }
  .reread_settings("link_weights", value)
}

#' Every setting for the weights of one call, with its value.
#'
#' @param value The `link_weights` argument, joined with the preset.
#' @param weight_col,preset Those arguments of the same call.
#' @return A plain list with all settings.
#' @keywords internal
#' @noRd
.resolve_link_weights <- function(value, weight_col = NULL, preset = NULL) {
  given <- .drop_parts_off(.as_link_weights(value))
  .check_one_weight(given, weight_col, preset)
  .check_link_columns(given, preset)
  .fill_settings("link_weights", unclass(given))
}

#' Drop what a preset sets for a part that the caller turned off.
#'
#' `container_col = NULL` turns the template part off, so the preset's
#' `boilerplate_weight` has nothing to work on. A setting the caller typed
#' stays, and stops the call for want of its column.
#' @keywords internal
#' @noRd
.drop_parts_off <- function(given) {
  for (column in names(.link_weight_parts)) {
    if (column %in% names(given) && is.null(given[[column]])) {
      given[intersect(.link_weight_parts[[column]], attr(given, "general"))] <-
        NULL
    }
  }
  given
}

#' Whether any part of the settings gives the links weights.
#' @keywords internal
#' @noRd
.weighs_links <- function(settings) {
  !is.null(settings$placement_weights) || !is.null(settings$container_col) ||
    !is.null(settings$position_col)
}

#' Stop when the links have a column of weights and `link_weights` too.
#' @param given The settings, joined with the preset.
#' @keywords internal
#' @noRd
.check_one_weight <- function(given, weight_col, preset) {
  makes <- c("placement_weights", "container_col", "position_col")
  makes <- makes[!vapply(makes, function(x) is.null(given[[x]]), NA)]
  if (is.null(weight_col) || length(makes) == 0L) {
    return(invisible(NULL))
  }
  stop(
    "`weight_col` cannot be combined with `", makes[1L],
    "` in `link_weights`.", .preset_hint(given, makes[1L], preset),
    call. = FALSE
  )
}

# The settings each column switches on.
.link_weight_parts <- list(
  placement_col = c("accepted_placements", "placement_weights"),
  container_col = c(
    "boilerplate_threshold", "min_container_pages", "boilerplate_weight"
  ),
  position_col = c(
    "position_transform", "position_exponent", "position_floor"
  )
)

#' Stop on a setting whose column was not named.
#'
#' `NULL` turns a part off, so it needs no column.
#' @inheritParams .check_one_weight
#' @keywords internal
#' @noRd
.check_link_columns <- function(given, preset) {
  for (column in names(.link_weight_parts)) {
    set <- Filter(
      function(x) !is.null(given[[x]]), .link_weight_parts[[column]]
    )
    if (length(set) > 0L && is.null(given[[column]])) {
      hint <- .preset_hint(given, set[1L], preset)
      stop(
        "`", set[1L], "` in `link_weights` requires `", column, "`.", hint,
        if (nzchar(hint)) {
          paste0(
            " A preset can't know your columns: add `link_weights = ",
            "link_weights(", column, " = )`."
          )
        },
        call. = FALSE
      )
    }
  }
  invisible(NULL)
}

#' Say that a setting the caller never typed came from the call's preset.
#'
#' A setting can also be general because the caller took it out of
#' `pr_preset()` and passed it as an argument. Then no preset is to blame.
#' @keywords internal
#' @noRd
.preset_hint <- function(given, setting, preset) {
  bundle <- if (is.character(preset)) pr_preset(preset) else preset
  sets <- names(bundle[["link_weights"]])
  if (!setting %in% intersect(attr(given, "general"), sets)) {
    return("")
  }
  label <- .pr_preset_label(preset)
  value <- if (label != "custom") paste0(" = \"", label, "\"")
  paste0(" It was set by `preset", value, "`.")
}
