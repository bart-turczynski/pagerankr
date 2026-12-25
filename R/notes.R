# Notes: messages that explain a default which can change a ranking a lot.
# Each has a kind, so a function that calls pagerank() several times can show
# it once.

#' Emit a note.
#' @param kind A short name for what the note is about; it ends the first
#'   class of the condition, `pagerankr_note_<kind>`.
#' @param ... The text, pasted together.
#' @keywords internal
#' @noRd
.pr_note <- function(kind, ...) {
  message(structure(
    class = c(
      paste0("pagerankr_note_", kind), "pagerankr_note", "message", "condition"
    ),
    list(message = paste0(..., "\n"), call = NULL)
  ))
}

#' Show each kind of note once over several `pagerank()` calls.
#'
#' The first of a kind is shown, even when a later call would give another
#' count; each call's audit has its own.
#' @return A function that evaluates its argument and returns its value. Every
#'   expression passed to the same function shares the record of notes shown.
#' @keywords internal
#' @noRd
.show_notes_once <- function() {
  shown <- new.env(parent = emptyenv())
  function(expr) {
    withCallingHandlers(expr, pagerankr_note = function(note) {
      kind <- class(note)[1L]
      if (!is.null(shown[[kind]])) invokeRestart("muffleMessage")
      shown[[kind]] <- TRUE
    })
  }
}

#' Say that canonicals rename pages to URLs outside the link graph.
#'
#' Counts pages of the graph only: a canonical table can list pages without
#' links. Usually the target was not crawled, but it can also be a crawled page
#' that no link in this graph touches, so the text claims no more than that.
#' @param oos The `.classify_oos_folds()` result.
#' @param crawled The crawled URLs before folding.
#' @keywords internal
#' @noRd
.note_uncrawled_canonicals <- function(oos, crawled) {
  renamed <- oos$oos_signals == "canonical" & oos$oos_sources %in% crawled
  n <- sum(renamed)
  if (n == 0) {
    return(invisible(NULL))
  }
  .pr_note(
    "uncrawled_canonicals",
    n, ngettext(n, " page is", " pages are"), " renamed by ",
    ngettext(n, "its canonical", "their canonicals"),
    " to a URL that is not in the link graph, such as ",
    oos$oos_targets[renamed][1L], ". Usually that URL was not crawled. ",
    "Such a page takes that name, and pages that share one are merged. ",
    "`fold_rules = fold_rules(out_of_scope = \"keep\")` keeps the crawled ",
    "URLs, and so does ",
    "`apply_canonicals = FALSE` for a Screaming Frog bundle."
  )
}

#' Say that a prior leaves pages without a starting share.
#'
#' The text has to hold for a reversed walk too, where a page passes its score
#' to the pages that link to it.
#' @param teleport The aligned teleport vector.
#' @param eligible Which vertices can have a share (not a sink, not excluded).
#' @keywords internal
#' @noRd
.note_prior_share <- function(teleport, eligible) {
  n <- sum(eligible & teleport == 0)
  if (n == 0) {
    return(invisible(NULL))
  }
  .pr_note(
    "prior_share",
    n, " of ", sum(eligible), " pages get no starting share: the prior has no ",
    "weight for them and the uniform share is 0. They score only what other ",
    "pages pass to them, which can be 0. To give these pages a share, set it ",
    "above 0: `uniform_share` in `prior_rules()`, or `prior_uniform_share` in ",
    "`compute_pagerank()`."
  )
}
