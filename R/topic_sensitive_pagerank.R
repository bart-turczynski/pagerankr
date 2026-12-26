#' @title Topic-Sensitive PageRank (multi-vector personalized PageRank)
#' @description Computes a per-topic PageRank by running the standard
#'   [pagerank()] engine once per topic, biasing the random surfer's teleport
#'   toward each topic's seed pages, then optionally blends the per-topic scores
#'   into a single combined ranking.
#'
#'   This is Haveliwala's (2002) Topic-Sensitive PageRank adapted to a single
#'   site: instead of one global ranking, each "topic" is a content cluster
#'   (e.g. the *pricing* section, the *AI-Agent* product area, the *support*
#'   docs) defined by a set of seed URLs. A page can be highly authoritative for
#'   one topic and unimportant for another on the *same* link graph — the only
#'   thing that changes between runs is where the surfer teleports.
#'
#'   Mechanically this is pure orchestration over the existing TIPR
#'   personalization path: each topic becomes a `prior_df` handed to
#'   [pagerank()] (see [align_prior_to_vertices()]). There is no new solver and
#'   no topic inference — the caller supplies the seed sets.
#'
#' @inheritParams pagerank
#' @param topics A **uniquely named** list, one element per topic. Each element
#'   defines that topic's teleport seed set and is either:
#'   \describe{
#'     \item{a character vector of seed URLs}{each seed gets equal weight `1`;}
#'     \item{a data frame}{with a URL column and a numeric column of
#'       non-negative seed weights (see `topic_url_col` / `topic_weight_col`).}
#'   }
#'   The list names become the per-topic score column names in the result, so
#'   they must be non-empty, unique, and must not be the reserved names
#'   `"node_name"` or `"blended"`. Seed URLs are canonicalized and redirect- /
#'   canonical-folded into the graph's vertex namespace by [pagerank()] before
#'   alignment, identically to any other prior.
#' @param topic_weights Optional blend weights for the `blended` column. Either
#'   a named numeric whose names match `topics`, or an unnamed numeric of the
#'   same length as `topics` (applied in list order). Must be non-negative,
#'   finite, and sum to a positive value; they are normalized to sum to 1
#'   internally. Default `NULL` gives every topic equal weight.
#' @param topic_url_col,topic_weight_col Column names used when a topic is
#'   supplied as a data frame. Defaults `"url"` / `"weight"`. Ignored for topics
#'   given as plain character vectors.
#' @param ... Additional arguments forwarded to [pagerank()] and onward to
#'   `igraph::page_rank` (e.g. `redirects_df`, `canonicals_df`, `rurl_params`,
#'   `weight_col`, `prior_rules`, `damping`). Because this function owns the
#'   teleport prior, passing `prior_df` here is an error — supply `topics`
#'   instead.
#'
#' @details
#' ## Seeds that are not in the graph
#'
#' A topic of which no seed counts gives a warning with its name, and its column
#' is plain PageRank. A seed counts when its page is in the link graph, has a
#' weight above 0 and can be a start: by default `exclude_waste` in
#' [prior_rules()] rules out noindex, blocked and dead pages.
#'
#' When only some seeds of a topic are in the graph, one message for the whole
#' call says how many are not, such as "Seeds not found: shoes 2 of 3, boots 1
#' of 8." What `verbose` in [prior_rules()] adds or takes away here:
#'
#' * left out, this message and no other about the seeds;
#' * `FALSE`, not even this one;
#' * `TRUE`, also how many pages of each topic found their weight, and one note
#'   on the pages without a start.
#'
#' ## One graph for all topics
#'
#' All topics are scored on the **same** prepared graph: graph construction
#' (URL cleaning, redirect/canonical folding, domain/host filtering, duplicate
#' and isolate handling) depends only on `edge_list_df` and the forwarded
#' options, never on the teleport prior, so the vertex set is identical across
#' topics. The per-topic results are combined with a full outer join on
#' `node_name`; any node missing from a topic (which can only happen if you opt
#' into `inject_unmatched = TRUE` in [prior_rules()], where unmatched seed URLs
#' are injected as topic-specific isolates) is filled with score `0` for that
#' topic.
#'
#' The `blended` column is the weight-normalized linear combination
#' \eqn{\sum_t w_t \cdot score_t}. Each per-topic column carries the same mass
#' semantics as a single [pagerank()] run (it can sum to less than 1 under
#' nofollow evaporation or `robots_blocked_action = "vanish"`), and the blend
#' inherits that — it is a weighted average of the per-topic distributions, not
#' renormalized.
#'
#' @return A data frame with one row per node, sorted by `blended` descending
#'   and then by name:
#'   \describe{
#'     \item{node_name}{Node identifier (shared vertex namespace).}
#'     \item{<one column per topic>}{The personalized PageRank score for that
#'       topic, named after the corresponding `topics` entry.}
#'     \item{blended}{The `topic_weights`-weighted combination of the per-topic
#'       scores.}
#'   }
#'   Two attributes are attached: `"topic_weights"`, the normalized weights used
#'   for the blend, and `"topic_audits"`, a named list of the per-topic
#'   [transition_audit] objects from each underlying [pagerank()] run.
#'
#' @seealso [pagerank()], [align_prior_to_vertices()], [compare_pagerank()]
#' @export
#' @examples
#' edges <- data.frame(
#'   from = c("/", "/", "/", "/ai", "/ai", "/blog", "/pricing"),
#'   to = c("/ai", "/blog", "/pricing", "/ai-demo", "/pricing", "/ai", "/")
#' )
#'
#' # Two topics: the AI cluster and the pricing cluster.
#' res <- topic_sensitive_pagerank(
#'   edges,
#'   topics = list(
#'     ai_agent = c("/ai", "/ai-demo"),
#'     pricing = "/pricing"
#'   ),
#'   clean_urls = FALSE
#' )
#' print(res)
#'
#' # Bias the blend 70/30 toward the AI cluster.
#' res2 <- topic_sensitive_pagerank(
#'   edges,
#'   topics = list(
#'     ai_agent = c("/ai", "/ai-demo"),
#'     pricing = "/pricing"
#'   ),
#'   topic_weights = c(ai_agent = 0.7, pricing = 0.3),
#'   clean_urls = FALSE
#' )
#' attr(res2, "topic_weights")
topic_sensitive_pagerank <- function(edge_list_df,
                                     topics,
                                     topic_weights = NULL,
                                     topic_url_col = "url",
                                     topic_weight_col = "weight",
                                     ...) {
  topic_names <- .validate_topics(edge_list_df, topics)
  w <- .resolve_topic_weights(topic_weights, topic_names)
  .check_topic_dots(...names())
  dots <- list(...)
  given <- .topic_prior_rules(dots)
  runs <- .run_topic_pageranks(
    edge_list_df, topics, topic_names,
    topic_url_col, topic_weight_col, dots, given$rules
  )
  if (given$show_missing) .note_missing_seeds(runs$seeds)
  out <- .assemble_topic_result(runs$score_dfs, runs$audits, topic_names, w)
  if (!is.null(dots$pr_node_col)) {
    if (dots$pr_node_col %in% c(topic_names, "blended")) {
      stop("`pr_node_col` overlaps a topic or blended score.", call. = FALSE)
    }
    names(out)[1L] <- dots$pr_node_col
  }
  out
}

#' Validate `edge_list_df` and the `topics` list; return the topic names.
#' @keywords internal
#' @noRd
.validate_topics <- function(edge_list_df, topics) {
  if (!is.data.frame(edge_list_df)) {
    stop("`edge_list_df` must be a data frame.", call. = FALSE)
  }
  msg_list <- "`topics` must be a non-empty named list, one element per topic."
  if (!is.list(topics)) stop(msg_list, call. = FALSE)
  if (is.data.frame(topics)) stop(msg_list, call. = FALSE)
  if (length(topics) == 0) stop(msg_list, call. = FALSE)

  topic_names <- names(topics)
  msg_names <-
    "`topics` must be a list with a non-empty name for every element."
  if (is.null(topic_names)) stop(msg_names, call. = FALSE)
  if (anyNA(topic_names)) stop(msg_names, call. = FALSE)
  if (!all(nzchar(topic_names))) stop(msg_names, call. = FALSE)

  if (anyDuplicated(topic_names)) {
    stop("`topics` names must be unique (they become result columns).",
      call. = FALSE
    )
  }
  reserved <- c("node_name", "blended")
  if (any(topic_names %in% reserved)) {
    stop("Topic names must not be 'node_name' or 'blended' (reserved result ",
      "columns).",
      call. = FALSE
    )
  }
  topic_names
}

#' Stop on a prior argument the function builds itself, or an unknown one.
#' @keywords internal
#' @noRd
.check_topic_dots <- function(dot_names) {
  .reject_owned_args(
    dot_names,
    "prior_df",
    "topic_sensitive_pagerank",
    "the teleport prior is built from `topics`."
  )
  .check_pagerank_args(
    c("edge_list_df", "prior_df", dot_names), topic_sensitive_pagerank,
    c(
      prior_df = "topics", prior_url_col = "topic_url_col",
      prior_weight_col = "topic_weight_col"
    ),
    taken = "personalized"
  )
}

#' The prior rules of every topic: the caller's, joined with the preset's, and
#' `verbose` off unless one of them turns it on.
#' @return A list: `rules`, and `show_missing`, whether to count the seeds that
#'   are not in the graph. Only a `verbose` of `FALSE` from the caller or a
#'   preset turns that off.
#' @keywords internal
#' @noRd
.topic_prior_rules <- function(dots) {
  rules <- .seed_rules(dots, "topic_sensitive_pagerank", "topic_weight_col")
  list(
    # Silence per-topic TIPR alignment messages unless the caller opts in.
    rules = .merge_settings(
      .as_prior_rules(rules), prior_rules(verbose = FALSE)
    ),
    show_missing = !isFALSE(rules$verbose)
  )
}

#' Run one personalized PageRank per topic.
#' @return A list with one element per topic in each of `score_dfs`, `audits`
#'   and `seeds` (from `.count_missing_seeds()`).
#' @keywords internal
#' @noRd
.run_topic_pageranks <- function(edge_list_df, topics, topic_names,
                                 topic_url_col, topic_weight_col, args,
                                 rules) {
  score_dfs <- vector("list", length(topics))
  audits <- stats::setNames(score_dfs, topic_names)
  seeds <- audits
  once <- .show_notes_once()
  shared <- .new_shared_graph()
  node <- if (is.null(args$pr_node_col)) "node_name" else args$pr_node_col
  score <- if (is.null(args$pr_value_col)) "pagerank" else args$pr_value_col
  for (i in seq_along(topics)) {
    nm <- topic_names[[i]]
    prior <- .read_seeds(
      topics[[i]], NULL, topic_url_col, topic_weight_col,
      topic = nm
    )
    run <- once(.run_one_topic(edge_list_df, prior, nm, args, rules, shared))
    res <- run$result
    if (!all(c(node, score) %in% names(res))) {
      stop("Internal: pagerank() did not return expected columns for topic '",
        nm, "'.",
        call. = FALSE
      )
    }
    df <- res[, c(node, score), drop = FALSE]
    names(df) <- c("node_name", nm)
    score_dfs[[i]] <- df
    audits[i] <- list(attr(res, "transition_audit"))
    seeds[i] <- list(run$seeds)
  }
  list(score_dfs = score_dfs, audits = audits, seeds = seeds)
}

#' Score one topic; warn, naming it, when none of its seeds counts.
#'
#' [align_prior_to_vertices()] reports what the seeds found. Its own warning
#' does not know the topic and is shown under `verbose = TRUE` only, so the
#' one here takes its place.
#' @param prior The topic's seeds, from `.read_seeds()`.
#' @param args,rules The caller's arguments for `pagerank()`, and the prior
#'   rules that take the place of theirs.
#' @param shared From `.new_shared_graph()`.
#' @return A list: `result`, the pagerank() data frame, and `seeds`, from
#'   `.count_missing_seeds()`.
#' @keywords internal
#' @noRd
.run_one_topic <- function(edge_list_df, prior, nm, args, rules, shared) {
  # Both tables are bound by name first, so no value without a name can take
  # their place.
  topic <- do.call(
    .bind_pagerank,
    c(list(edge_list_df = edge_list_df, prior_df = prior), args)
  )
  topic$frame$prior_rules <- rules
  heard <- new.env(parent = emptyenv())
  res <- withCallingHandlers(
    .hear_prior(
      .run_pagerank(topic, shared),
      tell = function(report) heard$report <- report
    ),
    pagerankr_prior_fallback = function(w) invokeRestart("muffleWarning")
  )
  if (isFALSE(heard$report$has_weight)) {
    warning("Topic '", nm, "': none of its seeds can be a start, so its ",
      "scores are plain PageRank. A seed needs a page in the link graph, a ",
      "weight above 0 and no bar from `exclude_waste` in `prior_rules()`.",
      call. = FALSE
    )
  }
  list(result = res, seeds = .count_missing_seeds(prior$url, heard$report))
}

#' Count the seeds of a topic that are not in the graph.
#'
#' Each spelling the caller listed counts once.
#' @param url The seeds as given.
#' @param report What `.report_prior_match()` told, one page per seed;
#'   `NULL` when there was no graph to score.
#' @return `c(missing = , given = )`, or `NULL` when no seed counts: the topic
#'   has its own warning then.
#' @keywords internal
#' @noRd
.count_missing_seeds <- function(url, report) {
  if (!isTRUE(report$has_weight)) {
    return(NULL)
  }
  found <- report$in_graph
  c(missing = length(unique(url[!found])), given = length(unique(url)))
}

#' Say how many seeds of each topic are not in the graph.
#' @param seeds Named list of `.count_missing_seeds()` results.
#' @keywords internal
#' @noRd
.note_missing_seeds <- function(seeds) {
  some <- Filter(function(n) isTRUE(n[["missing"]] > 0L), seeds)
  if (length(some) == 0L) {
    return(invisible(NULL))
  }
  counts <- vapply(some, function(n) {
    paste(n[["missing"]], "of", n[["given"]])
  }, "")
  .pr_note(
    "missing_seeds", "Seeds not found: ", toString(paste(names(some), counts)),
    "."
  )
}

#' Merge, blend, order and annotate the per-topic score frames.
#' @keywords internal
#' @noRd
.assemble_topic_result <- function(score_dfs, audits, topic_names, w) {
  # --- Merge per-topic scores (full outer join; absent node -> 0) ---
  merged <- Reduce(
    function(a, b) merge(a, b, by = "node_name", all = TRUE),
    score_dfs
  )
  for (nm in topic_names) {
    merged[[nm]][is.na(merged[[nm]])] <- 0
  }

  # --- Blend: weight-normalized linear combination of per-topic scores ---
  score_mat <- as.matrix(merged[, topic_names, drop = FALSE])
  merged[["blended"]] <- as.numeric(score_mat %*% w[topic_names])

  # --- Order columns and rows for a ranking-friendly result ---
  merged <- merged[, c("node_name", topic_names, "blended"), drop = FALSE]
  highest_first <- .name_order(
    -.score_level(merged[["blended"]]), merged[["node_name"]]
  )
  merged <- merged[highest_first, , drop = FALSE]
  row.names(merged) <- NULL

  attr(merged, "topic_weights") <- w
  attr(merged, "topic_audits") <- audits
  merged
}

#' Resolve and normalize topic blend weights to sum to 1.
#' @keywords internal
#' @noRd
.resolve_topic_weights <- function(topic_weights, topic_names) {
  n <- length(topic_names)
  if (is.null(topic_weights)) {
    w <- rep(1 / n, n)
    names(w) <- topic_names
    return(w)
  }
  if (!is.numeric(topic_weights)) {
    stop("`topic_weights` must be a numeric vector or NULL.", call. = FALSE)
  }
  if (!is.null(names(topic_weights))) {
    if (!setequal(names(topic_weights), topic_names)) {
      stop("Named `topic_weights` must have exactly the same names as ",
        "`topics`.",
        call. = FALSE
      )
    }
    w <- topic_weights[topic_names]
  } else {
    if (length(topic_weights) != n) {
      stop("Unnamed `topic_weights` must have one weight per topic (got ",
        length(topic_weights), " for ", n, " topics).",
        call. = FALSE
      )
    }
    w <- topic_weights
    names(w) <- topic_names
  }
  if (anyNA(w) || !all(is.finite(w))) {
    stop("`topic_weights` must be finite and non-missing.", call. = FALSE)
  }
  if (any(w < 0)) {
    stop("`topic_weights` must be non-negative.", call. = FALSE)
  }
  s <- sum(w)
  if (s <= 0) {
    stop("`topic_weights` must sum to a positive value.", call. = FALSE)
  }
  w / s
}
