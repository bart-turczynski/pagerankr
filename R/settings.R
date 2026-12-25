# What the settings functions share. `fold_rules()` returns an object that holds
# only the settings its caller named, so that a preset can fill the others.

#' Make a settings object from the settings the caller named.
#' @param kind The settings function, also the class of the object.
#' @param values Named list of those settings, checked.
#' @keywords internal
#' @noRd
.new_settings <- function(kind, values) {
  structure(values, class = c(kind, "pagerank_settings"))
}

#' The settings named in a call, in the order of the help page.
#' @keywords internal
#' @noRd
.named_settings <- function(kind, call) {
  known <- names(formals(kind))
  known[known %in% names(call)]
}

#' Mark settings that nobody asked for one by one.
#'
#' They come from a preset or from a word such as `"lenient"`, which fit any
#' crawl, so they do not need the table or column they work on.
#' @keywords internal
#' @noRd
.as_general <- function(settings) {
  attr(settings, "general") <- names(settings)
  settings
}

#' Fill the settings the caller left open with those of a preset.
#' @param given,preset Settings objects of one kind.
#' @keywords internal
#' @noRd
.merge_settings <- function(given, preset) {
  open <- setdiff(names(preset), names(given))
  structure(
    c(unclass(given), unclass(preset)[open]),
    class = class(given), general = c(attr(given, "general"), open)
  )
}

#' A settings argument together with its preset.
#' @param arg The argument.
#' @param given What the caller passed, `NULL` for nothing.
#' @param preset The preset's value, `NULL` for nothing.
#' @keywords internal
#' @noRd
.settings_with_preset <- function(arg, given, preset) {
  if (is.null(preset)) {
    return(given)
  }
  preset <- .as_general(.as_settings(preset, arg))
  if (is.null(given)) {
    return(preset)
  }
  .merge_settings(.as_settings(given, arg), preset)
}

#' Match one setting against its choices, as `match.arg()` does.
#' @keywords internal
#' @noRd
.match_setting <- function(value, choices, name, kind) {
  at <- NA_integer_
  if (is.character(value) && length(value) == 1L) {
    at <- pmatch(value, choices)
  }
  if (is.na(at)) {
    stop(
      "`", name, "` in `", kind, "()` must be one of ",
      toString(dQuote(choices, FALSE)), ".",
      call. = FALSE
    )
  }
  choices[at]
}

#' Stop on a name that a settings function does not know.
#'
#' The name an argument of `pagerank()` had before 0.2.0 gets the new one.
#' @param nms,n Names and number of the values in `...`.
#' @keywords internal
#' @noRd
.check_setting_names <- function(kind, nms, n) {
  former <- .old_args[.old_args$arg == kind, ]
  at <- pmatch(nms, former$old, duplicates.ok = TRUE)
  if (!all(is.na(at))) {
    stop(
      paste0(
        "`", nms, "` in `", kind, "()` is now `", former$setting[at], "`."
      )[!is.na(at)][1L],
      call. = FALSE
    )
  }
  .check_no_dots(nms, n, kind, paste0(" in `", kind, "()`"))
}

#' Stop on anything in a `...` that is only there to explain old names.
#' @param fun The function's name.
#' @inheritParams .check_setting_names
#' @keywords internal
#' @noRd
.check_no_dots <- function(nms, n, fun, where = "") {
  .check_unknown_args(
    nms, character(0), suggest = names(formals(fun)), where = where
  )
  if (n > 0L) {
    stop("`", fun, "()` got more values than it has arguments.", call. = FALSE)
  }
  invisible(NULL)
}

#' Every setting of one kind, the ones not named with their default.
#' @param given Named list of settings.
#' @return A plain list. A default that lists the choices gives the first one.
#' @keywords internal
#' @noRd
.fill_settings <- function(kind, given) {
  signature <- formals(kind)
  out <- lapply(signature[names(signature) != "..."], eval, baseenv())
  several <- lengths(out) > 1L
  out[several] <- lapply(out[several], `[`, 1L)
  out[names(given)] <- given
  out
}

#' Read a settings argument of `pagerank()`, whoever wrote it.
#' @param arg The argument, which is also the kind of settings it takes.
#' @keywords internal
#' @noRd
.as_settings <- function(value, arg) {
  switch(arg,
    fold_rules = .as_fold_rules(value),
    link_weights = .as_link_weights(value),
    prior_rules = .as_prior_rules(value)
  )
}

#' Read a settings object as its function would read the same settings.
#'
#' An object is a list, so its user can edit it. A misspelled or old name, or a
#' value that does not fit, then stops as in the function itself.
#' @keywords internal
#' @noRd
.reread_settings <- function(kind, value) {
  again <- do.call(kind, unclass(value), quote = TRUE)
  attr(again, "general") <- attr(value, "general")
  again
}

# The arguments of `pagerank()` that take a settings object.
.settings_args <- c("fold_rules", "link_weights", "prior_rules")

#' Settings as the code that makes them, such as
#' `fold_rules(loops = "prune_loop")`.
#' @export
#' @noRd
format.pagerank_settings <- function(x, ...) {
  paste0(class(x)[1L], "(", toString(.settings_code(x)), ")")
}

#' @export
#' @noRd
print.pagerank_settings <- function(x, ...) {
  code <- format(x)
  if (nchar(code) > 80L) {
    lines <- paste0("  ", .settings_code(x), collapse = ",\n")
    code <- paste0(class(x)[1L], "(\n", lines, "\n)")
  }
  cat(code, "\n", sep = "")
  invisible(x)
}

#' The code of each setting, `name = value`.
#' @keywords internal
#' @noRd
.settings_code <- function(x) {
  vapply(names(x), function(name) {
    value <- deparse1(x[[name]])
    paste(name, "=", value)
  }, "")
}
