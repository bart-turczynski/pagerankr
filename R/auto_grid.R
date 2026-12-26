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
  .stop_named_twice(names(params), "`auto_grid()`")

  options <- Map(.auto_grid_options, names(params), params)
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

#' The values to sweep. Some lists are one value: a settings object, the result
#' of `pr_preset()`, and a `rurl_params` list that holds the parameters
#' themselves.
#' @noRd
.auto_grid_options <- function(parameter, values) {
  holds_values <- is.list(values) &&
    !all(vapply(values, function(x) is.list(x) || is.null(x), NA))
  one <- is.null(values) || inherits(values, "pagerank_settings") ||
    !is.null(attr(values, "pr_preset_name")) ||
    (parameter == "rurl_params" && holds_values)
  if (one) list(values) else values
}

#' The part of the model ID each value of one parameter gives.
#'
#' A name in a list of values wins over the value.
#' @noRd
.auto_grid_labels <- function(parameter, values) {
  given <- names(values)
  labels <- vapply(seq_along(values), function(i) {
    value <- values[[i]]
    if (is.list(values) && !is.null(given) && nzchar(given[i])) {
      return(paste0(parameter, "=", given[i]))
    }
    if (inherits(value, "pagerank_settings")) {
      return(.auto_grid_text(value))
    }
    paste0(parameter, "=", .auto_grid_text(value))
  }, "")
  twice <- labels[duplicated(labels)]
  if (length(twice) > 0L) {
    stop(
      "Two values of `", parameter, "` give the model ID '", twice[1L],
      "'. Drop one, or name them: `", parameter, " = list(a = , b = )`.",
      call. = FALSE
    )
  }
  labels
}

#' One value as text, such as `content=1+nav=0.1`. A settings object shows its
#' call, and a preset goes by its name as long as nobody edited it.
#' @noRd
.auto_grid_text <- function(value) {
  if (is.null(value)) {
    return("NULL")
  }
  if (inherits(value, "pagerank_settings")) {
    code <- gsub(" = ", "=", format(value), fixed = TRUE)
    return(gsub("\"", "", code, fixed = TRUE))
  }
  preset <- attr(value, "pr_preset_name")
  if (!is.null(preset) && identical(value, pr_preset(preset))) {
    return(preset)
  }
  text <- vapply(value, function(part) {
    if (is.list(part)) .auto_grid_text(part) else paste(part, collapse = ",")
  }, "")
  named <- nzchar(names(text)) & !is.na(names(text))
  if (!is.null(names(value))) {
    text[named] <- paste0(names(text)[named], "=", text[named])
  }
  paste(text, collapse = "+")
}
