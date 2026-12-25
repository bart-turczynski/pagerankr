#' @title Run PageRank Across Multiple Parameter Sets
#' @description Executes [pagerank()] for each entry in a named parameter grid,
#'   returning a single combined data frame with a `model_id` column
#'   identifying which configuration produced each row.
#'
#' @param edge_list_df A data frame representing the edge list (passed to every
#'   [pagerank()] call).
#' @param params_grid A named list of named lists. Each inner list contains
#'   parameter overrides for [pagerank()]. The top-level names become the
#'   `model_id` values in the output. The name `model_id` is reserved for
#'   the grid and cannot be used for `pr_node_col` or `pr_value_col`.
#'   Use the same `pr_value_col` for every model so [analyze_pagerank_grid()]
#'   can summarize the scores. Shared columns must have compatible types.
#' @param redirects_df An optional redirect data frame (passed to every call).
#'   Default `NULL`.
#' @param ... Common parameters shared across all models (e.g.,
#'   `clean_edge_urls`, `rurl_params`, `damping`). These are passed to every
#'   [pagerank()] call and can be overridden by entries in `params_grid`.
#'   An argument [pagerank()] does not know stops the grid before any model
#'   runs, here or in `params_grid`.
#' @param edge_from_col,edge_to_col Names of from/to columns in
#'   `edge_list_df`. Default `"from"` / `"to"`.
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
#' grid <- pagerank_grid(edges, params, clean_edge_urls = FALSE)
#' print(grid)
#'
#' # Compare two models from the grid
#' baseline <- grid[grid$model_id == "baseline", ]
#' high_damp <- grid[grid$model_id == "high_damp", ]
#' compare_pagerank(baseline, high_damp)
pagerank_grid <- function(edge_list_df,
                          params_grid,
                          redirects_df = NULL,
                          ...,
                          edge_from_col = "from",
                          edge_to_col = "to") {
  .validate_pagerank_grid(edge_list_df, params_grid)
  .check_grid_args(params_grid, ...names(), ...length())
  common_args <- list(...)

  once <- .show_notes_once()
  results_list <- once(.run_pagerank_grid(
    edge_list_df = edge_list_df,
    params_grid = params_grid,
    redirects_df = redirects_df,
    common_args = common_args,
    edge_from_col = edge_from_col,
    edge_to_col = edge_to_col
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
  }
  invisible(NULL)
}

#' Stop on an unknown argument before any model runs, naming the model.
#'
#' The common arguments come first, so a typo there is reported once and not
#' blamed on the first model. One that every model removes with `NULL` is never
#' passed on, so it does no harm. `dot_names` and `n_dots` describe the common
#' arguments, whose values are not needed and may be costly.
#' @noRd
.check_grid_args <- function(params_grid, dot_names, n_dots) {
  common <- rep(list(TRUE), n_dots)
  names(common) <- dot_names
  call_args <- lapply(params_grid, function(model_params) {
    names(.build_grid_call_args(model_params, TRUE, TRUE, TRUE, TRUE, common))
  })
  fixed <- c("edge_list_df", "redirects_df", "edge_from_col", "edge_to_col")
  shared <- Reduce(intersect, call_args, c(fixed, dot_names))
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
#' @noRd
.build_grid_call_args <- function(model_params,
                                  edge_list_df,
                                  redirects_df,
                                  edge_from_col,
                                  edge_to_col,
                                  common_args) {
  call_args <- c(
    list(
      edge_list_df = edge_list_df,
      redirects_df = redirects_df,
      edge_from_col = edge_from_col,
      edge_to_col = edge_to_col
    ),
    common_args
  )
  # Override with model-specific params
  for (pname in names(model_params)) {
    call_args[[pname]] <- model_params[[pname]]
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
.grid_can_share_preparation <- function(params_grid, redirects_df,
                                        common_args, edge_from_col,
                                        edge_to_col) {
  length(params_grid) > 1L &&
    !.has_language(list(redirects_df, edge_from_col, edge_to_col)) &&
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
                               common_args,
                               edge_from_col,
                               edge_to_col) {
  results_list <- vector("list", length(params_grid))
  model_names <- names(params_grid)
  # Quoted values in do.call() look up names in this frame. Keep the
  # original bindings intact for grids that need independent calls.
  if (.grid_can_share_preparation(params_grid, redirects_df, common_args,
                                  edge_from_col, edge_to_col)) {
    pagerank <- .grid_pagerank()
  }

  for (i in seq_along(params_grid)) {
    call_args <- .build_grid_call_args(
      model_params = params_grid[[i]],
      edge_list_df = edge_list_df,
      redirects_df = redirects_df,
      edge_from_col = edge_from_col,
      edge_to_col = edge_to_col,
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
