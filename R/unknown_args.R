# Names in `...` that no function on the way to igraph can take. They used to
# reach igraph, whose error became a warning and an empty result.

#' The arguments `pagerank()` forwards through `...`, by where they end up.
#'
#' `compute_pagerank()`'s arguments that `.pagerank_solve()` does not set,
#' then `igraph::page_rank()`'s that `.run_page_rank()` does not set. R
#' matches both partially.
#' @keywords internal
#' @noRd
.compute_pagerank_free_args <- c(
  "weight_validation", "weight_expected_total", "weight_tolerance",
  "pr_node_col", "pr_value_col"
)

.igraph_pagerank_free_args <- c(
  "vids", "directed", "personalized", "weights"
)

#' Stop on a name that matches no argument.
#'
#' Works on names alone, so no value in `...` is forced. A name matches when
#' it is one of `known` or abbreviates one that is still free, as R matches
#' it. A second name for an argument that is given already is an error too:
#' R would pass it on to a function that has no place for it. `NA` and empty
#' names (positional values) are skipped.
#' @param nms The names in `...` (`NULL` when none is named).
#' @param known Arguments that `...` can still fill.
#' @param suggest Further arguments of the function the user called, as
#'   suggestions: R has matched them already, so no name in `nms` fills them.
#' @param instead Named character vector: arguments not to suggest because the
#'   function the user called refuses them, or no longer has them, each with
#'   the argument to suggest in its place or `NA`.
#' @param where Text after the argument's name, such as the grid model.
#' @param exact Arguments that `...` can fill by their full name only.
#' @return Invisibly `NULL`.
#' @keywords internal
#' @noRd
.check_unknown_args <- function(nms, known, suggest = character(0),
                                instead = character(0), where = "",
                                exact = character(0)) {
  nms <- nms[!is.na(nms) & nzchar(nms)]
  given <- .given_already(nms, known, exact)
  unknown <- unique(nms[is.na(given)])
  again <- !is.na(given) & nzchar(given)
  if (length(unknown) == 0 && !any(again)) {
    return(invisible(NULL))
  }
  candidates <- setdiff(unique(c(suggest, known, exact, names(instead))), "...")
  # A refused name has its own advice below, so it takes no part in this one.
  open <- !unknown %in% names(instead)
  renamed <- rep(NA_character_, length(unknown))
  renamed[open] <- .old_arg_messages(
    unknown[open], setdiff(candidates, names(instead)), where
  )
  unknown <- unknown[is.na(renamed)]
  hints <- vapply(unknown, .closest_arg, "", candidates, instead)
  stop(
    paste(c(
      renamed[!is.na(renamed) & nzchar(renamed)],
      sprintf(
        "Unknown argument `%s`%s.%s", unknown, where,
        ifelse(is.na(hints), "", paste0(" Did you mean `", hints, "`?"))
      ),
      sprintf(
        "Argument `%s`%s sets `%s`, which is given already.", nms[again],
        where, given[again]
      )
    ), collapse = "\n"),
    call. = FALSE
  )
}

#' Match names to arguments as R does: full names first, then short forms.
#' @return For each name, the argument it stands for when an earlier match
#'   has filled it, `NA` when it stands for none, and `""` when it is fine. A
#'   short form of several free arguments is fine here: the call itself stops
#'   on it.
#' @keywords internal
#' @noRd
.given_already <- function(nms, known, exact) {
  full <- nms %in% c(known, exact) & !duplicated(nms)
  free <- setdiff(known, nms[full])
  given <- rep("", length(nms))
  for (i in which(!full)) {
    fits <- free[startsWith(free, nms[i])]
    if (length(fits) == 0L) {
      filled <- c(known[startsWith(known, nms[i])], exact[exact == nms[i]])
      given[i] <- filled[1L]
    } else if (length(fits) == 1L) {
      free <- setdiff(free, fits)
    }
  }
  given
}

#' The argument a mistyped name was most likely meant to be.
#'
#' At most one edit per three letters, or, failing that, an argument that
#' contains the name with at most one edit per four letters (`isolates_flag`
#' in `drop_isolates_flag`).
#' @return One of `candidates` (or its replacement in `instead`), or `NA`.
#' @keywords internal
#' @noRd
.closest_arg <- function(nm, candidates, instead) {
  distance <- drop(utils::adist(nm, candidates, ignore.case = TRUE))
  best <- which.min(distance)
  if (distance[best] > nchar(nm) / 3) {
    inside <- drop(
      utils::adist(nm, candidates, ignore.case = TRUE, partial = TRUE)
    )
    best <- order(inside, distance)[1L]
    if (inside[best] > nchar(nm) %/% 4 || nchar(nm) < 4) {
      return(NA_character_)
    }
  }
  guess <- candidates[best]
  if (guess %in% names(instead)) as.character(instead[[guess]]) else guess
}

#' Stop on a name that `pagerank()` would not accept, before any work.
#'
#' For the wrappers that build a `pagerank()` call: it checks the whole call,
#' so an abbreviation that a full name in the call already claims
#' (`redirects` beside `redirects_df`) counts as unknown, which is how
#' `pagerank()` treats it.
#' @param args The argument list, or just its names as a character vector.
#' @param own The wrapper, for suggestions among its own arguments.
#' @param taken Arguments of `igraph::page_rank()` that the call sets already:
#'   the teleport vector for a wrapper that always has a prior.
#' @inheritParams .check_unknown_args
#' @keywords internal
#' @noRd
.check_pagerank_args <- function(args, own = pagerank,
                                 instead = character(0), where = "",
                                 taken = character(0)) {
  nms <- if (is.character(args)) args else names(args)
  if (is.null(nms)) {
    return(invisible(NULL))
  }
  nms[is.na(nms)] <- ""
  call <- as.call(c(
    quote(pagerank), stats::setNames(rep(list(quote(value)), length(nms)), nms)
  ))
  # An ambiguous or repeated name is R's own error, raised by the call.
  extra <- tryCatch(
    names(match.call(pagerank, call, expand.dots = FALSE)$...),
    error = function(e) NULL
  )
  .check_unknown_args(
    extra,
    setdiff(c(.compute_pagerank_free_args, .igraph_pagerank_free_args), taken),
    suggest = names(c(formals(own), formals(pagerank))),
    instead = instead, where = where
  )
}
