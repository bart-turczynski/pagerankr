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
#'   `weight_col`, `prior_transform`, `prior_alpha`, `damping`). Because this
#'   function owns the teleport prior, passing `prior_df`, `prior_url_col`, or
#'   `prior_weight_col` here is an error — supply `topics` instead. Inner
#'   per-topic alignment diagnostics are silenced by default
#'   (`prior_verbose = FALSE`); pass `prior_verbose = TRUE` to re-enable them.
#'   Whatever `prior_verbose` and `prior_alpha` say, a topic whose seeds match
#'   no graph vertex warns, naming the topic: its column then falls back to
#'   uniform teleport, that is plain PageRank.
#'
#' @details
#' All topics are scored on the **same** prepared graph: graph construction
#' (URL cleaning, redirect/canonical folding, domain/host filtering, duplicate
#' and isolate handling) depends only on `edge_list_df` and the forwarded
#' options, never on the teleport prior, so the vertex set is identical across
#' topics. The per-topic results are combined with a full outer join on
#' `node_name`; any node missing from a topic (which can only happen if you opt
#' into `prior_inject_unmatched = TRUE`, where unmatched seed URLs are injected
#' as topic-specific isolates) is filled with score `0` for that topic.
#'
#' The `blended` column is the weight-normalized linear combination
#' \eqn{\sum_t w_t \cdot score_t}. Each per-topic column carries the same mass
#' semantics as a single [pagerank()] run (it can sum to less than 1 under
#' nofollow evaporation or `robots_blocked_action = "vanish"`), and the blend
#' inherits that — it is a weighted average of the per-topic distributions, not
#' renormalized.
#'
#' @return A data frame with one row per node, sorted by `blended` descending:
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
#'   clean_edge_urls = FALSE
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
#'   clean_edge_urls = FALSE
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
  dots <- .prepare_topic_dots(list(...), edge_list_df)
  runs <- .run_topic_pageranks(
    edge_list_df, topics, topic_names,
    topic_url_col, topic_weight_col, dots
  )
  .assemble_topic_result(runs$score_dfs, runs$audits, topic_names, w)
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
    c("prior_df", "prior_url_col", "prior_weight_col"),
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

#' Bind the caller's args as pagerank() binds them, and default
#' `prior_verbose` to FALSE.
#'
#' Binding gives an abbreviated or positional argument its full pagerank()
#' name (`prior_al = 0.1` becomes `prior_alpha`), so the wrapper reads and
#' sets the value pagerank() would use. `edge_list_df` and `prior_df` are
#' bound by name first, so no positional value can take their place.
#' @keywords internal
#' @noRd
.prepare_topic_dots <- function(dots, edge_list_df) {
  bound <- .simulate_bind_pagerank_args(
    c(list(edge_list_df = edge_list_df, prior_df = NULL), dots)
  )
  dots <- bound[!(names(bound) %in% c("edge_list_df", "prior_df"))]
  # Silence per-topic TIPR alignment messages unless the caller opts in.
  if (!("prior_verbose" %in% names(dots))) {
    dots$prior_verbose <- FALSE
  }
  # Each walk forces prior_verbose = TRUE, so read the caller's value here,
  # as pagerank()'s `if (prior_verbose)` would.
  dots$prior_verbose <- .topic_verbose_flag(dots$prior_verbose)
  dots
}

#' TRUE or FALSE, as `if (pv)` reads `pv`; an error naming `prior_verbose`
#' where `if ()` refuses it.
#' @keywords internal
#' @noRd
.topic_verbose_flag <- function(pv) {
  tryCatch(
    {
      # Before R 4.2, `if ()` only warns on a longer condition, and
      # R CMD check --as-cran aborts on it.
      if (length(pv) > 1L) stop("the condition has length > 1")
      if (pv) TRUE else FALSE
    },
    error = function(e) {
      stop("`prior_verbose` must be TRUE or FALSE (",
        conditionMessage(e), ").",
        call. = FALSE
      )
    }
  )
}

#' Run one personalized PageRank per topic; return per-topic scores + audits.
#' @keywords internal
#' @noRd
.run_topic_pageranks <- function(edge_list_df, topics, topic_names,
                                 topic_url_col, topic_weight_col, dots) {
  score_dfs <- vector("list", length(topics))
  audits <- vector("list", length(topics))
  once <- .show_notes_once()
  for (i in seq_along(topics)) {
    nm <- topic_names[[i]]
    prior <- .normalize_topic_prior(
      topics[[i]], nm, topic_url_col, topic_weight_col
    )
    res <- once(.run_one_topic(edge_list_df, prior, nm, dots))
    if (!all(c("node_name", "pagerank") %in% names(res))) {
      stop("Internal: pagerank() did not return expected columns for topic '",
        nm, "'.",
        call. = FALSE
      )
    }
    df <- res[, c("node_name", "pagerank"), drop = FALSE]
    names(df) <- c("node_name", nm)
    score_dfs[[i]] <- df
    audits[[i]] <- attr(res, "transition_audit")
  }
  names(audits) <- topic_names
  list(score_dfs = score_dfs, audits = audits)
}

#' Run one topic's pagerank(); warn, naming the topic, when its prior falls
#' back to uniform teleport.
#'
#' The fallback warning of [align_prior_to_vertices()] fires only under
#' `prior_verbose = TRUE`, which the wrapper turns off by default, and only
#' when `prior_alpha` is 0: a uniform floor hides an empty authority part. So
#' the run always aligns verbosely, catches that warning to re-raise it with
#' the topic name, and drops the coverage message unless the caller asked for
#' it. Under `prior_alpha > 0`, a topic's teleport (`prior_weight`) is flat
#' when its authority part is empty, and otherwise only when equal seeds cover
#' every vertex; a flat teleport gets a quiet probe at `prior_alpha = 0`, where
#' the core's warning settles whether any seed carried weight.
#' @keywords internal
#' @noRd
.run_one_topic <- function(edge_list_df, prior, nm, dots) {
  run <- .run_topic_walk(edge_list_df, prior, dots)
  fell_back <- run$fell_back
  floored <- isTRUE(dots$prior_alpha > 0)
  if (floored && !fell_back && .flat_teleport(run$result$prior_weight)) {
    dots$prior_alpha <- 0
    probe <- .run_topic_walk(edge_list_df, prior, dots, probe = TRUE)
    fell_back <- probe$fell_back
  }
  res <- run$result
  if (fell_back) {
    warning("Topic '", nm, "': no seed matched a graph vertex with positive ",
      "weight; its scores fall back to uniform teleport (plain PageRank).",
      call. = FALSE
    )
  }
  res
}

#' One verbose pagerank() run for a topic; report whether the prior fell back.
#'
#' Catches the core's uniform-fallback warning. Outside a probe, it drops the
#' coverage message and the note on starting shares unless the caller set
#' `prior_verbose = TRUE`; a probe repeats a run already made, so it drops
#' every warning and message.
#' @return A list: `result` (the pagerank() data frame) and `fell_back`.
#' @keywords internal
#' @noRd
.run_topic_walk <- function(edge_list_df, prior, dots, probe = FALSE) {
  show_messages <- !probe && isTRUE(dots$prior_verbose)
  dots$prior_verbose <- TRUE
  seen <- new.env(parent = emptyenv())
  seen$fell_back <- FALSE
  res <- withCallingHandlers(
    do.call(
      pagerank,
      c(list(edge_list_df = edge_list_df, prior_df = prior), dots)
    ),
    warning = function(w) {
      fell_back <- startsWith(conditionMessage(w), "Prior matched no vertices")
      if (fell_back) seen$fell_back <- TRUE
      if (fell_back || probe) invokeRestart("muffleWarning")
    },
    message = function(m) {
      about_prior <- inherits(m, "pagerankr_note_prior_share") ||
        startsWith(conditionMessage(m), "TIPR prior aligned")
      if (probe || (!show_messages && about_prior)) {
        invokeRestart("muffleMessage")
      }
    }
  )
  list(result = res, fell_back = seen$fell_back)
}

#' Is a teleport vector flat (every positive share equal)?
#'
#' An empty authority part leaves the uniform floor alone, which is flat. A
#' missing `prior_weight` column counts as flat, so the caller probes.
#' @keywords internal
#' @noRd
.flat_teleport <- function(prior_weight) {
  if (is.null(prior_weight)) {
    return(TRUE)
  }
  pos <- prior_weight[!is.na(prior_weight) & prior_weight > 0]
  if (length(pos) == 0) {
    return(TRUE)
  }
  max(pos) - min(pos) <= 1e-12 * max(pos)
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
  merged <- merged[order(-merged[["blended"]], merged[["node_name"]]),
    ,
    drop = FALSE
  ]
  row.names(merged) <- NULL

  attr(merged, "topic_weights") <- w
  attr(merged, "topic_audits") <- audits
  merged
}

#' Normalize one topic specification into a `prior_df` for pagerank().
#' @keywords internal
#' @noRd
.normalize_topic_prior <- function(topic, name, url_col, weight_col) {
  if (is.data.frame(topic)) {
    if (!all(c(url_col, weight_col) %in% names(topic))) {
      stop("Topic '", name, "' (a data frame) must have '", url_col,
        "' and '", weight_col, "' columns.",
        call. = FALSE
      )
    }
    urls <- as.character(topic[[url_col]])
    wts <- suppressWarnings(as.numeric(topic[[weight_col]]))
  } else if (is.character(topic) || is.factor(topic)) {
    urls <- as.character(topic)
    wts <- rep(1, length(urls))
  } else {
    stop("Topic '", name, "' must be a character vector of seed URLs or a ",
      "data frame with URL and weight columns.",
      call. = FALSE
    )
  }

  keep <- !is.na(urls) & nzchar(urls)
  urls <- urls[keep]
  wts <- wts[keep]
  if (length(urls) == 0) {
    stop("Topic '", name, "' has no usable seed URLs.", call. = FALSE)
  }
  if (any(!is.na(wts) & wts < 0)) {
    stop("Topic '", name, "': seed weights must be non-negative.",
      call. = FALSE
    )
  }

  data.frame(url = urls, weight = wts)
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
