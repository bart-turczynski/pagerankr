#' @title Analyze PageRank Grid Results
#' @description
#' Computes distribution metrics for each model in a [pagerank_grid()] result,
#' producing a one-row-per-model summary. Useful for quickly comparing how
#' different parameter configurations affect the shape of the PageRank
#' distribution. With `reference`, it also says how much the ranking of pages
#' moves between the models.
#'
#' @param grid_result A data frame returned by [pagerank_grid()], with columns
#'   `model_id`, a node column, and a PageRank value column.
#' @param model_id_col Name of the model identifier column. Default
#'   `"model_id"`.
#' @param pr_col Name of the PageRank value column. Default `"pagerank"`.
#' @param reference Optional identifier of the model to compare the ranking of
#'   every model with. Default `NULL`: no comparison.
#' @param top_k How many of the highest-scoring pages `top_k_overlap` compares.
#'   Default `10`.
#' @param node_col Name of the node column. Used only with `reference`. Default
#'   `"node_name"`.
#'
#' @return A data frame with one row per model and the following columns:
#'   \describe{
#'     \item{model_id}{Model identifier}
#'     \item{num_nodes}{Number of nodes in the model}
#'     \item{pr_sum}{Sum of PageRank scores (1 for standard graphs, less when
#'       evaporation or vanish is active)}
#'     \item{pr_max}{Maximum PageRank score}
#'     \item{pr_gini}{Gini coefficient (see [pr_gini()])}
#'     \item{pr_entropy}{Shannon entropy (see [pr_entropy()])}
#'     \item{pr_top10_share}{Share of total PR held by the top 10 percent of
#'       nodes (see [pr_top_k_share()])}
#'   }
#'   With `reference`, three more columns compare each model with that one, as
#'   [pagerank_stability()] does for damping factors:
#'   \describe{
#'     \item{spearman_rho}{Rank correlation of the pages that both models score
#'       (`NA` with fewer than 3 such pages, or when all their scores are equal
#'       in one model)}
#'     \item{mean_abs_delta}{Mean absolute difference of their scores}
#'     \item{top_k_overlap}{Share of the reference's `top_k` pages that are
#'       also among this model's `top_k`. With fewer pages than `top_k` in one
#'       of the two, that number of pages counts. Pages with equal scores
#'       count in order of their names, so a tie at the last place can hide or
#'       show a difference}
#'   }
#'
#' @seealso [validate_link_model()] to check the click model behind the weights
#'   of a grid.
#' @export
#' @examples
#' edges <- data.frame(
#'   from = c("A", "B", "C", "A"),
#'   to = c("B", "C", "A", "C")
#' )
#' params <- list(
#'   low = list(damping = 0.5),
#'   high = list(damping = 0.95)
#' )
#' grid <- pagerank_grid(edges, params, clean_urls = FALSE)
#' analyze_pagerank_grid(grid)
#'
#' # How far does the ranking move from that of the first model?
#' analyze_pagerank_grid(grid, reference = "low", top_k = 1)
analyze_pagerank_grid <- function(grid_result,
                                  model_id_col = "model_id",
                                  pr_col = "pagerank",
                                  reference = NULL,
                                  top_k = 10,
                                  node_col = "node_name") {
  # --- Validation ---
  if (!is.data.frame(grid_result)) {
    stop("`grid_result` must be a data frame.", call. = FALSE)
  }
  if (!(model_id_col %in% names(grid_result))) {
    stop(
      "Column '", model_id_col, "' not found in `grid_result`.",
      call. = FALSE
    )
  }
  if (!(pr_col %in% names(grid_result))) {
    stop("Column '", pr_col, "' not found in `grid_result`.", call. = FALSE)
  }

  models <- unique(grid_result[[model_id_col]])

  rows <- lapply(models, function(mid) {
    pr_vals <- grid_result[[pr_col]][grid_result[[model_id_col]] == mid]
    data.frame(
      model_id = mid,
      num_nodes = length(pr_vals),
      pr_sum = sum(pr_vals, na.rm = TRUE),
      pr_max = if (length(pr_vals) > 0) {
        max(pr_vals, na.rm = TRUE)
      } else {
        NA_real_
      },
      pr_gini = pr_gini(pr_vals),
      pr_entropy = pr_entropy(pr_vals),
      pr_top10_share = pr_top_k_share(pr_vals, k = 0.1)
    )
  })

  result <- do.call(rbind, rows)
  names(result)[1] <- model_id_col
  row.names(result) <- NULL
  if (!is.null(reference)) {
    .check_grid_reference(grid_result, models, reference, top_k, node_col)
    result <- cbind(result, .grid_agreement(
      grid_result, grid_result[[model_id_col]], models, reference, top_k,
      node_col, pr_col
    ))
  }
  result
}

#' @noRd
.check_grid_reference <- function(grid_result, models, reference, top_k,
                                  node_col) {
  if (length(reference) != 1L || !reference %in% models) {
    stop("`reference` must be one of the models: ", toString(models), ".",
         call. = FALSE)
  }
  if (!.is_valid_top_k(top_k)) {
    stop("`top_k` must be a single positive integer.", call. = FALSE)
  }
  .assert_nonempty_string(node_col, "node_col")
  if (!(node_col %in% names(grid_result))) {
    stop("Column '", node_col, "' not found in `grid_result`.", call. = FALSE)
  }
  invisible(NULL)
}

#' How well the ranking of each model agrees with that of `reference`
#' @param model The model of each row of `grid_result`.
#' @return A data frame with one row for each of `models`.
#' @noRd
.grid_agreement <- function(grid_result, model, models, reference, top_k,
                            node_col, pr_col) {
  scores <- lapply(models, function(mid) {
    rows <- grid_result[model == mid, , drop = FALSE]
    data.frame(node_name = rows[[node_col]], pagerank = rows[[pr_col]])
  })
  base <- scores[[match(reference, models)]]
  do.call(rbind, lapply(scores, function(x) {
    summary <- attr(compare_pagerank(base, x), "summary")
    data.frame(
      spearman_rho = summary$spearman_rho,
      mean_abs_delta = summary$mean_abs_delta,
      top_k_overlap = .top_k_overlap(.by_score(base), .by_score(x), top_k)
    )
  }))
}

#' The pages with a score, the highest first and by name where scores are equal
#' @noRd
.by_score <- function(x) {
  x <- x[!is.na(x$pagerank), , drop = FALSE]
  as.character(x$node_name)[.name_order(-.score_level(x$pagerank), x$node_name)]
}

#' @rdname analyze_pagerank_grid
#' @export
analyse_pagerank_grid <- analyze_pagerank_grid
