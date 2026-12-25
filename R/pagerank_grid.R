#' @title Run PageRank Across Multiple Parameter Sets
#' @description Executes [pagerank()] for each entry in a named parameter grid,
#'   returning a single combined data frame with a `model_id` column
#'   identifying which configuration produced each row.
#'
#' @param edge_list_df A data frame with one row per link, in the columns
#'   `from` and `to` (passed to every [pagerank()] call).
#' @param params_grid A named list of named lists. Each inner list contains
#'   parameter overrides for [pagerank()]. The top-level names become the
#'   `model_id` values in the output. The name `model_id` is reserved for
#'   the grid and cannot be used for `pr_node_col` or `pr_value_col`.
#'   Use the same `pr_value_col` for every model so [analyze_pagerank_grid()]
#'   can summarize the scores. Shared columns must have compatible types.
#' @param redirects_df An optional data frame of redirects, with the columns
#'   `from` and `to` (passed to every call). Default `NULL`.
#' @param ... Common parameters shared across all models (e.g.,
#'   `clean_urls`, `rurl_params`, `damping`). These are passed to every
#'   [pagerank()] call and can be overridden by entries in `params_grid`.
#'   An entry replaces the whole argument, so a model that sets
#'   `fold_rules = fold_rules(...)` names every rule it needs, and one without
#'   the common redirects sets the rules for them back as well:
#'   `list(redirects_df = NULL, fold_rules = NULL)`. `NULL` takes back the
#'   common value. For an argument whose default is `NULL`, such as
#'   `prior_df`, it also turns off what a `preset` sets.
#'   An argument [pagerank()] does not know stops the grid before any model
#'   runs, here or in `params_grid`.
#'
#' @return A data frame with `model_id` first, followed by all columns
#'   returned by [pagerank()] in order of first appearance. Rows are stacked
#'   in grid order. Columns a model does not return contain `NA` for its rows.
#'
#' @export
#' @examples
#' edges <- data.frame(
#'   from = c("A", "B", "C", "A"),
#'   to = c("B", "C", "A", "C")
#' )
#' params <- list(
#'   baseline = list(damping = 0.85, self_loops = "drop"),
#'   high_damp = list(damping = 0.95, self_loops = "drop"),
#'   keep_loops = list(damping = 0.85, self_loops = "keep")
#' )
#' grid <- pagerank_grid(edges, params, clean_urls = FALSE)
#' print(grid)
#'
#' # Compare two models from the grid
#' baseline <- grid[grid$model_id == "baseline", ]
#' high_damp <- grid[grid$model_id == "high_damp", ]
#' compare_pagerank(baseline, high_damp)
pagerank_grid <- function(edge_list_df,
                          params_grid,
                          redirects_df = NULL,
                          ...) {
  .validate_pagerank_grid(edge_list_df, params_grid)
  dot_names <- ...names()
  if (is.null(dot_names)) dot_names <- character(...length())
  .check_grid_args(params_grid, c("redirects_df", dot_names))
  # Left out when not given, so that a preset's table counts.
  common_args <- c(
    if (!missing(redirects_df)) list(redirects_df = redirects_df),
    list(...)
  )

  once <- .show_notes_once()
  results_list <- once(.run_pagerank_grid(
    edge_list_df = edge_list_df,
    params_grid = params_grid,
    redirects_df = redirects_df,
    common_args = common_args
  ))

  .combine_pagerank_grid(results_list)
}

#' Validate inputs to [pagerank_grid()]
#' @noRd
.validate_pagerank_grid <- function(edge_list_df, params_grid) {
  if (!is.data.frame(edge_list_df)) {
    stop("`edge_list_df` must be a data frame.", call. = FALSE)
  }
  if (!is.list(params_grid)) {
    stop(
      "`params_grid` must be a non-empty named list of parameter lists.",
      call. = FALSE
    )
  }
  if (length(params_grid) == 0) {
    stop(
      "`params_grid` must be a non-empty named list of parameter lists.",
      call. = FALSE
    )
  }
  if (is.null(names(params_grid))) {
    stop(
      "All entries in `params_grid` must be named (these become model IDs).",
      call. = FALSE
    )
  }
  if (any(names(params_grid) == "")) {
    stop(
      "All entries in `params_grid` must be named (these become model IDs).",
      call. = FALSE
    )
  }
  for (nm in names(params_grid)) {
    if (!is.list(params_grid[[nm]])) {
      stop(
        "Each entry in `params_grid` must be a list. '", nm, "' is not.",
        call. = FALSE
      )
    }
    .check_model_names(names(params_grid[[nm]]), length(params_grid[[nm]]), nm)
  }
  invisible(NULL)
}

#' Stop when a model names an argument twice or gives a value without a name:
#' only the first would count, or none.
#' @param nms,n The names and the number of its values.
#' @noRd
.check_model_names <- function(nms, n, model) {
  if (n > 0L && (is.null(nms) || !all(nzchar(nms)))) {
    stop("Every value in model '", model, "' needs the name of its argument.",
      call. = FALSE
    )
  }
  .stop_named_twice(nms, paste0("Model '", model, "'"))
}

#' Stop when a list of arguments holds one name twice.
#' @param what What holds them, to start the message.
#' @noRd
.stop_named_twice <- function(nms, what) {
  twice <- unique(nms[duplicated(nms)])
  if (length(twice) > 0L) {
    stop(what, " sets ", paste0("`", twice, "`", collapse = ", "),
      " more than once.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Stop on an unknown argument before any model runs, naming the model.
#'
#' The common arguments come first, so a typo there is reported once and not
#' blamed on the first model. One that every model removes with `NULL` is never
#' passed on, so it does no harm. The common arguments come as names only, as
#' their values are not needed and may be costly.
#' @noRd
.check_grid_args <- function(params_grid, common_names) {
  common <- stats::setNames(rep(list(TRUE), length(common_names)), common_names)
  call_args <- lapply(params_grid, function(model_params) {
    names(.build_grid_call_args(model_params, TRUE, common))
  })
  shared <- Reduce(intersect, call_args, c("edge_list_df", common_names))
  .check_pagerank_args(shared, pagerank_grid)
  for (i in seq_along(call_args)) {
    .check_pagerank_args(
      call_args[[i]],
      where = paste0(" in model '", names(params_grid)[i], "'")
    )
  }
  invisible(NULL)
}

#' Build the argument list for a single [pagerank()] call in the grid
#'
#' `NULL` in a model takes back the common value. An argument that is `NULL` by
#' default is passed on as `NULL`, which also turns off what a preset sets.
#' @noRd
.build_grid_call_args <- function(model_params, edge_list_df, common_args) {
  call_args <- c(list(edge_list_df = edge_list_df), common_args)
  off <- names(Filter(is.null, formals(pagerank)))
  # Override with model-specific params
  for (pname in names(model_params)) {
    value <- model_params[[pname]]
    if (is.null(value) && pname %in% off) {
      call_args[pname] <- list(NULL)
    } else {
      call_args[[pname]] <- value
    }
  }
  call_args
}

# Leave positional, abbreviated, forwarded and unevaluated arguments on the
# ordinary path. URL cleaning uses do.call() again, so even identical calls
# inside rurl_params could select different node identities on each run.
.grid_static_args <- function(args) {
  if (!.has_exact_pagerank_names(args) || .has_language(args)) {
    return(FALSE)
  }
  preset <- args[["preset"]]
  if (is.list(preset) && !.grid_static_args(preset)) {
    return(FALSE)
  }
  params <- args[["rurl_params"]]
  !is.list(params) || !.has_language(params)
}

.has_exact_pagerank_names <- function(args) {
  known <- setdiff(names(formals(pagerank)), "...")
  length(names(args)) == length(args) && !anyDuplicated(names(args)) &&
    all(names(args) %in% known)
}

.has_language <- function(args) {
  any(vapply(args, is.language, logical(1)))
}

# One preparation can serve the whole grid only if no argument has to be
# evaluated anew for each model.
.grid_can_share_preparation <- function(params_grid, common_args) {
  length(params_grid) > 1L &&
    .grid_static_args(common_args) &&
    all(vapply(params_grid, .grid_static_args, logical(1)))
}

# Keep pagerank() in charge of preset expansion, argument matching, validation
# and scoring. Only this grid's local copy sees the memoized preparation
# stage. Neither the package namespace nor a subsequent grid shares its state.
.grid_pagerank <- function() {
  cache <- new.env(parent = emptyenv())
  cache$conditions <- list()
  remember <- function(cnd) {
    cache$conditions <- c(cache$conditions, list(cnd))
  }
  prepare <- function(damping, ...) {
    # Compare the actual matched policy inputs, including provenance. Stop
    # reusing on the first change, even if a later model switches back.
    inputs <- list(...)
    args <- c(inputs, list(damping = damping))
    if (is.null(cache$inputs)) {
      cache$inputs <- inputs
      cache$prepared <- withCallingHandlers(
        do.call(.pagerank_prepare, args, quote = TRUE),
        warning = remember, message = remember
      )
      return(cache$prepared)
    }
    if (is.null(cache$prepared) || !identical(inputs, cache$inputs)) {
      cache$prepared <- NULL
      return(do.call(.pagerank_prepare, args, quote = TRUE))
    }
    for (cnd in cache$conditions) {
      if (inherits(cnd, "warning")) warning(cnd) else message(cnd)
    }
    prepared <- cache$prepared
    prepared$damping <- damping
    prepared
  }

  model <- pagerank
  environment(model) <- list2env(
    list(.pagerank_prepare = prepare), parent = environment(pagerank)
  )
  model
}

#' Run [pagerank()] for every parameter set in the grid
#' @noRd
.run_pagerank_grid <- function(edge_list_df,
                               params_grid,
                               redirects_df,
                               common_args) {
  results_list <- vector("list", length(params_grid))
  model_names <- names(params_grid)
  # Quoted values in do.call() look up names in this frame. Keep the
  # original bindings intact for grids that need independent calls.
  if (.grid_can_share_preparation(params_grid, common_args)) {
    pagerank <- .grid_pagerank()
  }

  for (i in seq_along(params_grid)) {
    call_args <- .build_grid_call_args(
      model_params = params_grid[[i]],
      edge_list_df = edge_list_df,
      common_args = common_args
    )

    pr_result <- do.call(pagerank, call_args)

    if ("model_id" %in% names(pr_result)) {
      stop(
        "`model_id` is reserved for grid labels. ",
        "Choose a different `pr_node_col` or `pr_value_col`.",
        call. = FALSE
      )
    }
    if (nrow(pr_result) > 0) {
      pr_result$model_id <- model_names[i]
    } else {
      pr_result$model_id <- character(0)
    }
    results_list[[i]] <- pr_result
  }

  results_list
}

#' Combine per-model results into a single data frame with `model_id` first
#' @noRd
.combine_pagerank_grid <- function(results_list) {
  # Use the first occurrence of each column to supply correctly typed NAs.
  columns <- do.call(c, lapply(results_list, as.list))
  col_order <- c("model_id", setdiff(names(columns), "model_id"))
  score_col <- names(results_list[[1L]])[2L]
  results_list <- lapply(results_list, function(result) {
    for (column in names(result)) {
      if (typeof(result[[column]]) != typeof(columns[[column]])) {
        stop("Column '", column, "' has incompatible types across models.",
          call. = FALSE
        )
      }
    }
    if (names(result)[2L] != score_col) {
      stop("All models must use the same `pr_value_col`.", call. = FALSE)
    }
    for (column in setdiff(col_order, names(result))) {
      result[[column]] <- rep(columns[[column]][NA_integer_], nrow(result))
    }
    result
  })

  combined <- do.call(rbind, results_list)
  row.names(combined) <- NULL
  combined[, col_order, drop = FALSE]
}
