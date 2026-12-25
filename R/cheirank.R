#' CheiRank for global outflow centrality
#'
#' CheiRank runs PageRank on the reversed link graph. Each page passes
#' credit back to the pages that link to it. Use `cheirank()` to find
#' pages that distribute authority across the site. To focus on links
#' into a particular cluster, use [topic_feeder_pagerank()].
#'
#' @inheritParams pagerank
#' @param ... Additional arguments to [pagerank()], such as `redirects_df`,
#'   `weight_col` and `damping`. Omit `reverse`, which is always `TRUE`.
#'   The same restrictions apply as for `pagerank(reverse = TRUE)`.
#' @return The same data frame as `pagerank(edge_list_df, reverse = TRUE, ...)`,
#'   with CheiRank scores in the `pagerank` column and the original row order
#'   and attributes preserved.
#' @examples
#' edges <- data.frame(from = c("A", "A", "B"), to = c("B", "C", "C"))
#' scores <- cheirank(edges, clean_edge_urls = FALSE)
#' scores[which.max(scores$pagerank), "node_name"]
#' @export
cheirank <- function(edge_list_df, ...) {
  .reject_owned_args(
    ...names(), "reverse", "cheirank",
    "CheiRank always uses reverse = TRUE."
  )
  .check_pagerank_args(
    c("edge_list_df", "reverse", ...names()), cheirank, c(reverse = NA)
  )
  pagerank(edge_list_df, reverse = TRUE, ...)
}
