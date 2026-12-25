#' @title Generate Parameter Grid for pagerank_grid()
#' @description
#' Creates a named list of parameter lists suitable for passing to
#' [pagerank_grid()]. Each combination of the supplied parameter values
#' becomes one entry, with an auto-generated model ID describing the
#' configuration.
#'
#' This is the "exhaustive search" complement to manually specifying a
#' `params_grid` -- it generates all combinations of the parameter values
#' you provide.
#'
#' @param ... Named arguments where each value is a vector of options to
#'   sweep. Parameter names must match [pagerank()] arguments. For a settings
#'   object, such as the result of [fold_rules()], pass a list of options. The
#'   names in the list, if any, go into the model IDs.
#'
#' @return A named list of named lists, ready to pass as `params_grid` to
#'   [pagerank_grid()]. Names are auto-generated from the parameter values
#'   (e.g., `"damping=0.85_self_loops=drop"`).
#'
#' @export
#' @examples
#' # Generate all combinations of damping and self-loop handling
#' grid <- auto_grid(damping = c(0.85, 0.95), self_loops = c("drop", "keep"))
#' str(grid)
#' # $`damping=0.85_self_loops=drop`
#' # $`damping=0.85_self_loops=keep`
#' # $`damping=0.95_self_loops=drop`
#' # $`damping=0.95_self_loops=keep`
#'
#' # Use with pagerank_grid()
#' edges <- data.frame(
#'   from = c("A", "B"), to = c("B", "A")
#' )
#' results <- pagerank_grid(edges, auto_grid(damping = c(0.5, 0.85, 0.95)),
#'   clean_urls = FALSE
#' )
#'
#' # Sweep rules for redirects, with names for the model IDs
#' names(auto_grid(
#'   fold_rules = list(
#'     first = fold_rules(duplicates = "first_wins"),
#'     last = fold_rules(duplicates = "last_wins")
#'   )
#' ))
auto_grid <- function(...) {
  params <- list(...)
  if (length(params) == 0) {
    stop("At least one parameter must be provided.", call. = FALSE)
  }
  if (is.null(names(params)) || any(names(params) == "")) {
    stop(
      "All arguments must be named (parameter names for pagerank()).",
      call. = FALSE
    )
  }

  options <- lapply(params, function(values) {
    # A settings object is a list, but one value to sweep.
    if (inherits(values, "pagerank_settings")) list(values) else values
  })
  # Combine positions, so a value can be anything a list or vector holds.
  combinations <- expand.grid(lapply(options, seq_along))
  pick <- function(from, i) {
    Map(function(values, at) values[[at]], from, combinations[i, ])
  }
  labels <- Map(.auto_grid_labels, names(options), options)
  rows <- seq_len(nrow(combinations))
  stats::setNames(
    lapply(rows, function(i) pick(options, i)),
    vapply(rows, function(i) paste(pick(labels, i), collapse = "_"), "")
  )
}

#' The part of the model ID each value of one parameter gives.
#'
#' A name in a list of values wins over the value.
#' @noRd
.auto_grid_labels <- function(parameter, values) {
  given <- names(values)
  vapply(seq_along(values), function(i) {
    value <- values[[i]]
    named <- is.list(values) && !is.null(given) && nzchar(given[i])
    if (!named && inherits(value, "pagerank_settings")) {
      code <- gsub(" = ", "=", format(value), fixed = TRUE)
      return(gsub("\"", "", code, fixed = TRUE))
    }
    label <- if (named) {
      given[i]
    } else if (is.null(value)) {
      "NULL"
    } else {
      paste(value, collapse = "+")
    }
    paste0(parameter, "=", label)
  }, "")
}
