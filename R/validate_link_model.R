#' Check how well a click model predicts clicks it has not seen
#'
#' Fits [reasonable_surfer()] without the impressions you hold out, then
#' compares what it predicts for those with what visitors did. Use it before
#' you give the weights of [model_link_weights()] to [pagerank()].
#'
#' @inheritParams reasonable_surfer
#' @param holdout Character vector with the `impression_id` of every impression
#'   to hold out. Pick them by time (the last weeks) or by template (all pages
#'   of one kind), see Details.
#' @param coefs Optional coefficients to check instead of fitted ones, named
#'   `(Intercept)` and as in `feature_cols`. They must not come from the
#'   impressions in `holdout`.
#' @param check_cols Optional names of more link features in `choices` that the
#'   model leaves out, to see in `features` whether it should.
#' @param cluster_col Name of the column in `choices` whose values say which
#'   impressions belong together. Default `"source"`: all impressions of a page.
#'   It changes the intervals and how many groups `calibration` has, not what is
#'   held out.
#'   Pass a visitor or session column that you gave to [choice_sets()] in
#'   `links` if that is what ties impressions together, or `"impression_id"` if
#'   nothing does.
#' @param n_boot Number of resamples for the intervals. Default `1000`.
#' @param n_bins The most rows that `calibration` can have. Default `10`.
#' @param conf_level How sure the intervals are. Default `0.95`.
#'
#' @details
#' # What to hold out
#'
#' Don't hold out impressions at random. The same page, visitor and week would
#' then be on both sides, and the model would look better than it is.
#'
#' * **By time**, such as the last month: does the model still hold later on?
#'   The same pages are usually on both sides, as they will be when you use it.
#' * **By template**, such as all product pages: does the model hold for pages
#'   of a kind it has not seen? `n_shared_sources` should then be 0.
#'
#' Nothing about the held-out clicks may reach the fit. So work out a feature
#' that uses clicks, such as a link's past click rate, from the other
#' impressions only. Choose `lambda` and the features without looking at the
#' held-out part too, or hold out another part for the final check. Visitors who
#' come back can be in both parts either way. To know how the model does for
#' new ones, hold out all impressions of some visitors.
#'
#' # What to look at
#'
#' `measures` has one row for each of these, with its interval:
#'
#' * `choice_log_loss`: the mean of minus the log of the probability that the
#'   model gave to what happened, a click on that link or the exit. Lower is
#'   better. `choice_log_loss_baseline` is that of a model without features,
#'   fitted to the same impressions with the same `lambda`. `choice_gain` is how
#'   much lower the model's is: at or below 0 the features don't help.
#' * `click_gain`: the part of `choice_gain` that comes from knowing better
#'   whether visitors click at all. The rest is `link_gain` times `click_rate`.
#' * `link_log_loss`, `link_log_loss_baseline` and `link_gain`: the same for
#'   which link was clicked, over the impressions with a click. The baseline
#'   gives every link on the page the same chance, as PageRank without weights
#'   does. This is the part that [model_link_weights()] uses.
#' * `click_rate`, `click_rate_predicted` and `click_rate_gap`: the share of
#'   impressions with a click, what the model predicts, and the first minus the
#'   second.
#' * `calibration_slope`: the number that the model's differences between links
#'   would have to be multiplied by to fit the held-out clicks best. It is 1 for
#'   a right model, below 1 when the model makes too much of the differences and
#'   above 1 when it makes too little of them, as a large `lambda` does. It is
#'   `NA` when the model sees no difference between the links of a page, and
#'   when no finite number fits best.
#'
#' `calibration` sorts the held-out links by their predicted probability and
#' cuts them into groups that expect about as many clicks each. A right model
#' has a `gap` near 0 in every row. There are fewer than `n_bins` groups when a
#' group would expect fewer than 10 clicks on average, or when there are fewer
#' than four clusters for each. Links with the same prediction stay together, so
#' groups can still differ a lot in size.
#'
#' `features` asks two things about each feature, in the column `about`:
#'
#' * `"which link"`: the mean of the feature among the clicked links, against
#'   the mean that the model expects once a link is clicked. This row is left
#'   out for a feature that all links of a page share.
#' * `"whether"`: do visitors click more on pages where the feature is high? It
#'   takes the model's expected mean for each impression and compares the
#'   impressions with a click with those where the model expects one. This row
#'   is left out when the model expects the same mean for every impression.
#'
#' A gap says that the coefficient is wrong for these impressions or, for a
#' feature in `check_cols`, that the model misses it or something that goes with
#' it. It doesn't tell which of several related features is to blame.
#'
#' # What it can't see
#'
#' No gap doesn't prove that a model is right. A feature that you don't name in
#' `check_cols` can't show up. And all numbers are taken over the held-out
#' impressions together, so errors that cancel each other out stay hidden: if a
#' feature counts for more on product pages than the model says and for less on
#' guides, all rows can look fine. So hold out one template at a time, or add
#' the product of the two columns, such as `in_body * product`, to `check_cols`.
#'
#' # What the intervals mean
#'
#' They say how far a number could be off because only these held-out pages were
#' seen: whole clusters are drawn again with replacement `n_boot` times, and the
#' interval reaches as far to both sides of the estimate as `conf_level` of the
#' resamples stay within. It is made wider when few clusters stand behind a
#' number. For a gap and for the slope it is also never narrower than chance
#' alone would make it under a right model. How much chance can do depends on
#' how alike the impressions of a cluster turn out. That is taken from all
#' held-out impressions, once for whether visitors click and once for which link
#' they choose. If too little happened to tell, whole clusters count as going
#' the same way.
#'
#' In `calibration` and in `features`, the intervals of a table hold together: a
#' right model has 0 in all of them in about `conf_level` of cases or more, if
#' there are enough clusters and clicks. In `measures`, each row stands alone.
#' For the slope, each resample moves one step of Newton's method from the
#' estimate instead of a full new fit.
#'
#' The model stays the same in all resamples. So the intervals say how well
#' *this* fit predicts, not how much another fit would differ. They also say
#' nothing about pages of another kind or another season than the held-out ones.
#' A model with the right features that was fitted to few clicks can be off too,
#' and shows up as such.
#'
#' A right model can fall outside more often when visitors act alike only on
#' some pages, or only now and then, and the held-out clicks show little of it.
#'
#' With fewer than about 20 clusters, with a few clusters that have most of the
#' impressions, or with few clicks, take the intervals as a rough guide. An
#' interval is `NA`
#'
#' * when fewer than two clusters stand behind the number;
#' * when more than 1 in 20 resamples have no value for it, such as a slope when
#'   nearly all clicks went to the link that the model likes best;
#' * for the losses, the gains, `click_rate` and the slope with fewer than 10
#'   clicks, and for those that count all impressions also with fewer than 10
#'   impressions without a click.
#'
#' The draws use R's random numbers. Call [set.seed()] first to get the same
#' intervals again from the same rows in the same order.
#'
#' # What has been checked
#'
#' The check itself was tested on made-up clicks with known answers only: it
#' passes the model that made the clicks and finds planted wrong ones. No model
#' has been checked against the clicks of a real site here. That takes your own
#' data.
#'
#' @return A list of class `link_model_validation`:
#'   \describe{
#'     \item{coefs}{The coefficients that were checked.}
#'     \item{measures}{A data frame with the columns `measure`, `estimate`,
#'       `lower`, `upper` and `n_clusters`.}
#'     \item{calibration}{A data frame with one row for each group of links:
#'       `bin`, `n_links`, `n_clicks`, `predicted` and `observed` (clicks per
#'       link shown), `gap` (observed minus predicted), `lower`, `upper`,
#'       `n_clusters`.}
#'     \item{features}{A data frame with up to two rows for each name in
#'       `feature_cols` and `check_cols`: `feature`, `in_model`, `about`,
#'       `observed`, `expected`, `gap`, `lower`, `upper`, `n_clusters`.}
#'     \item{split}{A data frame with the rows `fitted` and `held_out`, and the
#'       columns `part`, `n_impressions`, `n_without_links`, `n_links`,
#'       `n_clicks` and `n_sources`. Impressions without links are counted here
#'       and used nowhere else.}
#'     \item{n_shared_sources}{Number of source pages in both parts.}
#'     \item{settings}{A list with `lambda`, `cluster_col`, `n_boot` and
#'       `conf_level`.}
#'   }
#'   `n_clusters` counts contributing clusters. Zero means no interval.
#'   Even with a positive count, check `lower` and `upper` for `NA` before
#'   using the interval.
#' @seealso [analyze_pagerank_grid()] with `reference` to see how much the
#'   ranking of pages moves with the model's settings, and
#'   `vignette("link-model-check")` for both.
#' @export
#' @examples
#' # Made-up clicks: visitors prefer links in the body, four times over.
#' set.seed(1)
#' n <- 400
#' clicked <- sample(c("body", "menu", NA), n, TRUE, prob = c(4, 1, 5))
#' impressions <- data.frame(
#'   impression_id = as.character(1:n), source = paste0("/p", 1:40),
#'   n_shown = 2, clicked_link_id = clicked, week = rep(1:4, each = n / 4)
#' )
#' links <- data.frame(
#'   impression_id = rep(as.character(1:n), each = 2),
#'   link_id = c("body", "menu"), in_body = c(TRUE, FALSE)
#' )
#' choices <- choice_sets(impressions, links)
#' last_week <- impressions$impression_id[impressions$week == 4]
#' validate_link_model(choices, "in_body", holdout = last_week)
validate_link_model <- function(choices, feature_cols, holdout, lambda = 1,
                                coefs = NULL, check_cols = NULL,
                                cluster_col = "source", n_boot = 1000,
                                n_bins = 10, conf_level = 0.95) {
  .check_lambda(lambda)
  .check_resampling(n_boot, n_bins, conf_level)
  group <- .choice_strata(choices)
  cols <- c(feature_cols, check_cols)
  .check_feature_names(cols, names(choices))
  held <- .held_out(choices, holdout)
  if (is.null(coefs)) {
    coefs <- reasonable_surfer(choices[!held, ], feature_cols, lambda)
  } else {
    coefs <- .check_model_coefs(coefs, feature_cols)
  }

  fitted <- .impression_table(choices[!held, ], group[!held])
  shown <- .predict_choices(
    choices[held, ], group[held], cols, coefs,
    baseline = .featureless_intercept(fitted, lambda),
    cluster_col = cluster_col
  )
  parts <- list(
    measures = .choice_measures(shown),
    calibration = .calibration_groups(shown, n_bins),
    features = .feature_gaps(shown, feature_cols)
  )
  tables <- .with_intervals(parts, n_boot, conf_level)

  sources <- split(choices$source, held)
  structure(
    c(list(coefs = coefs), tables, list(
      split = rbind(
        .split_counts("fitted", choices[!held, ]),
        .split_counts("held_out", choices[held, ])
      ),
      n_shared_sources = length(intersect(sources[[1L]], sources[[2L]])),
      settings = list(
        lambda = lambda, cluster_col = cluster_col, n_boot = n_boot,
        conf_level = conf_level
      )
    )),
    class = "link_model_validation"
  )
}

.check_resampling <- function(n_boot, n_bins, conf_level) {
  .check_count(n_boot, "n_boot", 100)
  .check_count(n_bins, "n_bins", 1)
  if (!.is_finite_vector(conf_level) || length(conf_level) != 1L ||
      conf_level <= 0 || conf_level >= 1) {
    stop("conf_level must be one number between 0 and 1.", call. = FALSE)
  }
}

.check_count <- function(x, name, least) {
  if (!.is_finite_vector(x) || length(x) != 1L || x < least || x %% 1 != 0) {
    stop(name, " must be one whole number, at least ", least, ".",
         call. = FALSE)
  }
}

# Which rows of `choices` belong to a held-out impression.
.held_out <- function(choices, holdout) {
  .choice_strings(holdout, "holdout")
  unknown <- setdiff(holdout, choices$impression_id)
  if (length(unknown)) {
    stop("holdout names an impression_id that is not in choices: ",
         unknown[1L], call. = FALSE)
  }
  held <- choices$impression_id %in% holdout
  if (all(choices$is_exit[held]) || all(choices$is_exit[!held])) {
    stop("Displayed links are needed both in the held-out impressions and in ",
         "the rest.", call. = FALSE)
  }
  held
}

# Coefficients given by the user, in the order that a fit returns.
.check_model_coefs <- function(coefs, feature_cols) {
  expected <- c("(Intercept)", feature_cols)
  if (is.object(coefs) || !.is_finite_vector(coefs) ||
      length(coefs) != length(expected) || !setequal(names(coefs), expected)) {
    stop("coefs must hold finite numbers named ", toString(expected), ".",
         call. = FALSE)
  }
  coefs[expected]
}

.split_counts <- function(part, choices) {
  link <- !choices$is_exit
  n <- sum(choices$is_exit)
  data.frame(
    part = part,
    n_impressions = n,
    n_without_links = n - length(unique(choices$impression_id[link])),
    n_links = sum(link),
    n_clicks = sum(choices$selected[link]),
    n_sources = length(unique(choices$source))
  )
}

# One row for each impression with links: how many, and whether one was clicked.
.impression_table <- function(choices, group) {
  link <- !choices$is_exit
  id <- unique(group[link])
  at <- match(group[link], id)
  data.frame(
    n = tabulate(at, length(id)),
    clicked = seq_along(id) %in% at[choices$selected[link]]
  )
}

# The link intercept of a model without features, with the same penalty as
# the model it is compared with.
.featureless_intercept <- function(impressions, lambda) {
  clicks <- sum(impressions$clicked)
  if (lambda == 0 && (clicks == 0 || clicks == nrow(impressions))) {
    stop("Impressions with and without a click are needed outside holdout ",
         "when lambda is 0.", call. = FALSE)
  }
  slope <- function(a) {
    clicks - sum(stats::plogis(a + log(impressions$n))) - lambda * a
  }
  stats::uniroot(slope, c(-1000, 1000), tol = 1e-10)$root
}

# The largest x of each group. Every group from 1 to the last needs a row.
.group_max <- function(x, group) {
  o <- order(group, x)
  x[o[!duplicated(group[o], fromLast = TRUE)]]
}

# Log of the sum of exp(x) within each group.
.log_sum_exp <- function(x, group) {
  top <- .group_max(x, group)
  top + log(as.vector(rowsum(exp(x - top[group]), group, reorder = TRUE)))
}

# What an impression costs in log loss, from the log odds of a click on any
# link and the loss `link` of the choice between the links.
.choice_loss <- function(log_odds, link, clicked) {
  ifelse(
    clicked, link - stats::plogis(log_odds, log.p = TRUE),
    -stats::plogis(-log_odds, log.p = TRUE)
  )
}

# Held-out links and impressions with everything the model says about them.
# `p` is the probability of a click on a link, `q` that probability given that
# some link was clicked. `u` counts from the best link of the impression, which
# keeps the digits that large utilities would lose, and `u_error` is what
# rounding can do to it.
.predict_choices <- function(choices, group, cols, coefs, baseline,
                             cluster_col) {
  link <- !choices$is_exit
  impressions <- .impression_table(choices, group)
  n <- nrow(impressions)
  at <- match(group[link], unique(group[link]))
  y <- choices$selected[link]
  x <- .link_features(choices, cols, link)[link, , drop = FALSE]
  colnames(x) <- cols
  in_model <- x[, names(coefs)[-1L], drop = FALSE]
  u <- as.vector(in_model %*% coefs[-1L])
  if (!all(is.finite(u))) {
    stop("Nonfinite link utility. Check feature scales.", call. = FALSE)
  }
  best <- .group_max(u, at)
  u <- u - best[at]
  all_links <- .log_sum_exp(u, at)
  q <- exp(u - all_links[at])
  log_odds <- best + coefs[[1L]] + all_links
  link_loss <- rep(NA_real_, n)
  link_loss[at[y]] <- (all_links[at] - u)[y]

  impressions$cluster <- .impression_clusters(choices, cluster_col, link, at)
  impressions$p_click <- stats::plogis(log_odds)
  impressions$choice_loss <-
    .choice_loss(log_odds, link_loss, impressions$clicked)
  impressions$choice_loss_baseline <- .choice_loss(
    baseline + log(impressions$n), log(impressions$n), impressions$clicked
  )
  impressions$link_loss <- link_loss
  list(
    impressions = impressions, at = at, y = y, x = x, u = u,
    p = q * impressions$p_click[at], q = q,
    alike = c(click = .clicks_alike(impressions),
              link = .links_alike(x, y, q, at, impressions)),
    u_error = 8 * .Machine$double.eps * max(abs(in_model) %*% abs(coefs[-1L]))
  )
}

# The cluster of each impression with links, as whole numbers from 1.
.impression_clusters <- function(choices, cluster_col, link, at) {
  .choice_strings(cluster_col, "cluster_col")
  if (length(cluster_col) != 1L || !cluster_col %in% names(choices)) {
    stop("cluster_col must name one column of choices.", call. = FALSE)
  }
  value <- choices[[cluster_col]][link]
  has_missing <- anyNA(value)
  value <- match(value, unique(value))
  first <- value[match(seq_len(max(at)), at)]
  if (has_missing || any(value != first[at])) {
    stop("Column ", cluster_col, " must have one value for all links of an ",
         "impression, without missing ones.", call. = FALSE)
  }
  first
}

# Each part below is a table without intervals plus what the intervals need:
# `sums`, one row for each cluster, and `value`, which turns rows of such sums
# into one column of numbers for each row of the table. `weight` says which
# clusters stand behind each number, and `joint` whether the intervals have to
# hold together. `chance` is the standard deviation that a number has when the
# model is right: no interval gets narrower than that, as resamples of a few
# clicks can't show how many there might have been, and none is so narrow that
# rounding puts the model outside. `enough` says which numbers get an interval
# at all.

# `sd` has the standard deviation that each impression adds to each number, and
# `alike` the correlation between two impressions of a cluster.
.chance <- function(sd, cluster, alike) {
  sqrt(colSums(sd^2) + alike * .pairs(sd, cluster))
}

# The sum of x[i] * x[j] over all ordered pairs of rows of the same cluster.
.pairs <- function(x, cluster) {
  colSums(.by_cluster(x, cluster)^2 - .by_cluster(x^2, cluster))
}

# How alike the impressions of a cluster turn out, from 0 (no more than the
# model says) to 1 (all the same way): the correlation of `gap`, what happened
# minus what the model expects. `square` and `fourth` are the means of gap^2
# and gap^4 under the model. The gaps count from their own level, so that a
# model that is wrong everywhere doesn't pass for visitors who act alike. One
# made-up event that a whole cluster shares is added. So the answer is 1 when
# nothing happened that could tell, and moves away from it click by click.
.alike <- function(gap, square, fourth, cluster) {
  use <- colSums(square) > 0
  if (!any(use)) {
    return(1)
  }
  total <- colSums(square)[use]
  # The size of gap^2 for an event, near 1 for a rare click.
  size <- colSums(fourth)[use] / total
  share <- sweep(square[, use, drop = FALSE], 2L, total, "/")
  gap <- gap[, use, drop = FALSE]
  gap <- gap - sweep(share, 2L, colSums(gap), "*")
  others <- tabulate(cluster)[cluster] - 1
  same <- mean(.pairs(gap, cluster) / size) + mean(others)
  all <- mean(colSums(gap^2 * others) / size) + mean(others)
  if (all > 0) min(1, max(0, same / all)) else 1
}

# Whether visitors click.
.clicks_alike <- function(impressions) {
  p <- impressions$p_click
  square <- cbind(p * (1 - p))
  .alike(cbind(impressions$clicked - p), square, square * (1 - 3 * square),
         impressions$cluster)
}

# Which links they click, seen in the features.
.links_alike <- function(x, y, q, at, impressions) {
  clicked <- which(impressions$clicked)
  row <- at %in% clicked
  at <- match(at[row], clicked)
  x <- x[row, , drop = FALSE]
  x <- x - x[match(at, at), , drop = FALSE]
  x <- x[, colSums(x != 0) > 0, drop = FALSE]
  if (!length(x)) {
    return(1)
  }
  x <- sweep(x, 2L, apply(abs(x), 2L, max), "/")
  mean_of <- function(x) rowsum(x * q[row], at, reorder = TRUE)
  x <- x - mean_of(x)[at, , drop = FALSE]
  .alike(rowsum(x * y[row], at, reorder = TRUE), mean_of(x^2), mean_of(x^4),
         impressions$cluster[clicked])
}

.by_cluster <- function(x, cluster) {
  rowsum(x * 1, factor(cluster, seq_len(max(cluster))), reorder = TRUE)
}

.choice_measures <- function(shown) {
  d <- shown$impressions
  clicked <- d$clicked
  slope <- .calibration_slope(shown)
  sums <- .by_cluster(cbind(
    n = 1, clicks = clicked, p = d$p_click,
    choice = d$choice_loss, choice0 = d$choice_loss_baseline,
    link = ifelse(clicked, d$link_loss, 0),
    link0 = ifelse(clicked, log(d$n), 0),
    score = slope$score, info = slope$info,
    above = slope$above, below = slope$below
  ), d$cluster)

  value <- function(s) {
    choice <- s[, c("choice", "choice0"), drop = FALSE] / s[, "n"]
    link <- s[, c("link", "link0"), drop = FALSE] / s[, "clicks"]
    rate <- s[, c("clicks", "p"), drop = FALSE] / s[, "n"]
    whether <- s[, c("choice", "choice0"), drop = FALSE] -
      s[, c("link", "link0"), drop = FALSE]
    # One Newton step from the slope of all clusters, where one exists.
    step <- s[, "score"] / s[, "info"]
    step[s[, "above"] == 0 | s[, "below"] == 0] <- NA
    cbind(
      choice_log_loss = choice[, 1L],
      choice_log_loss_baseline = choice[, 2L],
      choice_gain = choice[, 2L] - choice[, 1L],
      click_gain = (whether[, 2L] - whether[, 1L]) / s[, "n"],
      link_log_loss = link[, 1L],
      link_log_loss_baseline = link[, 2L],
      link_gain = link[, 2L] - link[, 1L],
      click_rate = rate[, 1L],
      click_rate_predicted = rate[, 2L],
      click_rate_gap = rate[, 1L] - rate[, 2L],
      calibration_slope = slope$estimate + step
    )
  }
  estimate <- value(t(colSums(sums)))[1L, ]
  estimate[!is.finite(estimate)] <- NA
  behind <- c("n", "clicks", "n", "info")[rep(1:4, c(4, 3, 3, 1))]
  chance <- rep(1e-12, length(estimate))
  chance[names(estimate) == "click_rate_gap"] <- max(1e-12, .chance(
    cbind(sqrt(d$p_click * (1 - d$p_click))), d$cluster, shown$alike[["click"]]
  ) / nrow(d))
  chance[names(estimate) == "calibration_slope"] <- .chance(
    cbind(sqrt(slope$info_at_1)), d$cluster, shown$alike[["link"]]
  ) / sum(slope$info_at_1)
  # Too few clicks, or impressions without one, to know how much a loss varies.
  few <- c(n = min(sum(clicked), sum(!clicked)), clicks = sum(clicked))
  few <- few[c(n = "n", clicks = "clicks", info = "clicks")[behind]]
  enough <- few >= 10 |
    names(estimate) %in% c("click_rate_predicted", "click_rate_gap")
  list(
    table = data.frame(measure = names(estimate), estimate = estimate),
    gap = estimate, sums = sums, value = value,
    weight = sums[, behind, drop = FALSE], chance = chance, enough = enough,
    joint = FALSE
  )
}

# The factor on the model's utilities that fits the held-out clicks best, with
# what each impression adds to the first two derivatives of the likelihood.
# There is one only if some clicked link has a link of higher utility beside it
# (`above`) and some has one of lower utility (`below`).
.calibration_slope <- function(shown) {
  clicked <- which(shown$impressions$clicked)
  none <- numeric(nrow(shown$impressions))
  out <- list(
    estimate = NA_real_, score = none, info = none, info_at_1 = none,
    above = none, below = none
  )
  row <- shown$at %in% clicked
  at <- match(shown$at[row], clicked)
  y <- shown$y[row]
  u <- shown$u[row]
  # Utilities relative to the clicked link, so the clicked one is 0.
  u <- u - u[y][order(at[y])][at]
  widest <- max(0, abs(u))
  # Nothing but rounding: the model sees no difference.
  if (widest <= shown$u_error) {
    return(out)
  }
  u <- u / widest
  out$above[clicked[at[u > 1e-9]]] <- 1
  out$below[clicked[at[u < -1e-9]]] <- 1
  if (!any(out$above > 0) || !any(out$below > 0)) {
    return(out)
  }
  parts <- function(b) {
    q <- exp(b * u - .log_sum_exp(b * u, at)[at])
    mean <- as.vector(rowsum(q * u, at, reorder = TRUE))
    list(
      score = -mean,
      info = as.vector(rowsum(q * (u - mean[at])^2, at, reorder = TRUE))
    )
  }
  slope <- function(b) sum(parts(b)$score)
  limit <- 1
  while (slope(-limit) <= 0 || slope(limit) >= 0) {
    limit <- 2 * limit
  }
  best <- stats::uniroot(slope, c(-limit, limit), tol = 1e-10 * limit)$root
  at_best <- parts(best)
  out$estimate <- best / widest
  out$score[clicked] <- at_best$score * widest
  out$info[clicked] <- at_best$info * widest^2
  out$info_at_1[clicked] <- parts(widest)$info * widest^2
  out
}

.calibration_groups <- function(shown, n_bins) {
  p <- shown$p
  cluster <- shown$impressions$cluster[shown$at]
  n_bins <- max(1, min(n_bins, floor(sum(p) / 10), floor(max(cluster) / 4)))
  # Links with the same prediction stay together: the middle of their share of
  # the expected clicks says which group they are in.
  o <- order(p)
  level <- integer(length(p))
  level[o] <- cumsum(!duplicated(signif(p[o], 10)))
  expected <- as.vector(rowsum(p, level, reorder = TRUE))
  middle <- cumsum(expected) - expected / 2
  bin <- ceiling(n_bins * middle / max(sum(expected), .Machine$double.xmin))
  bin <- pmin(n_bins, pmax(1, bin))[level]
  bin <- match(bin, sort(unique(bin)))
  k <- max(bin)

  wide <- function(x) {
    out <- matrix(0, max(cluster), k)
    each <- rowsum(as.numeric(x), (bin - 1) * max(cluster) + cluster)
    out[as.integer(rownames(each))] <- each
    out
  }
  links <- wide(rep(1, length(p)))
  clicks <- wide(shown$y)
  expected <- wide(p)
  value <- function(s) {
    s[, k + seq_len(k), drop = FALSE] / s[, seq_len(k), drop = FALSE]
  }
  n <- colSums(links)
  gap <- (colSums(clicks) - colSums(expected)) / n
  list(
    table = data.frame(
      bin = seq_len(k), n_links = as.integer(n),
      n_clicks = as.integer(colSums(clicks)),
      predicted = colSums(expected) / n, observed = colSums(clicks) / n,
      gap = gap
    ),
    gap = gap, sums = cbind(links, clicks - expected), value = value,
    weight = links, chance = pmax(.group_chance(shown, bin) / n, 1e-12),
    enough = TRUE, joint = TRUE
  )
}

# The standard deviation of the clicks in each group of links. At most one link
# of an impression is clicked, so its links in a group are one event together.
# Two visitors can be alike in whether they click and in which link they take.
.group_chance <- function(shown, bin) {
  d <- shown$impressions
  q <- matrix(0, nrow(d), max(bin))
  cell <- (bin - 1) * nrow(q) + shown$at
  q[unique(cell)] <- pmin(1, rowsum(shown$q, cell, reorder = FALSE))
  p <- q * d$p_click
  click <- sqrt(d$p_click * (1 - d$p_click))
  link <- sqrt(q * (1 - q))
  alike <- shown$alike
  sqrt(
    colSums(p * (1 - p)) +
      alike[["click"]] * .pairs(click * q, d$cluster) +
      alike[["link"]] * .pairs(d$p_click * link, d$cluster) +
      prod(alike) * .pairs(click * link, d$cluster)
  )
}

# Two questions for each feature. "which link": its mean among the clicked
# links against the mean that `q` gives. "whether": the mean of what `q` gives
# for each impression, over those with a click, against the same mean weighted
# by the probability of a click. The first can't see a feature that all links of
# a page share, the second none that is the same in all impressions.
.feature_gaps <- function(shown, feature_cols) {
  d <- shown$impressions
  # Around the middle, so that a feature with large values loses no digits.
  center <- colMeans(shown$x)
  x <- sweep(shown$x, 2L, center)
  clicked <- as.numeric(d$clicked)
  seen <- unname(rowsum(x * shown$y, shown$at, reorder = TRUE))
  typical <- unname(rowsum(x * shown$q, shown$at, reorder = TRUE))
  first <- x[match(shown$at, shown$at), , drop = FALSE]
  inside <- unname(rowsum((x != first) * 1, shown$at, reorder = TRUE)) > 0
  size <- apply(abs(x), 2L, max)
  rounding <- 1e-12 * size + 1e-15 * abs(center)
  between <- abs(sweep(typical, 2L, typical[1L, ])) >
    rep(1e-9 * size, each = nrow(d))

  k <- ncol(x)
  blocks <- list(
    clicked, d$p_click, seen, typical * clicked, typical * d$p_click
  )
  sums <- .by_cluster(do.call(cbind, blocks), d$cluster)
  at <- function(block) 2L + (block - 1L) * k + seq_len(k)
  means <- function(s) {
    seen <- s[, at(1L), drop = FALSE] / s[, 1L]
    given <- s[, at(2L), drop = FALSE] / s[, 1L]
    whether <- s[, at(3L), drop = FALSE] / s[, 2L]
    list(observed = cbind(seen, given), expected = cbind(given, whether))
  }
  behind <- .by_cluster(
    cbind(inside, matrix(TRUE, nrow(d), k)) & d$clicked,
    d$cluster
  )
  keep <- order(rep(seq_len(k), 2L))
  keep <- keep[c(colSums(inside) > 0, colSums(between) > 0)[keep]]
  value <- function(s) {
    m <- means(s)
    (m$observed - m$expected)[, keep, drop = FALSE]
  }
  total <- means(t(colSums(sums)))
  known <- function(m) ifelse(is.finite(m[1L, keep]), m[1L, keep], NA)
  gap <- known(total$observed) - known(total$expected)
  name <- rep(colnames(x), 2L)[keep]
  squares <- rowsum(
    (x - typical[shown$at, , drop = FALSE])^2 * shown$q, shown$at,
    reorder = TRUE
  )
  usual <- colSums(typical * d$p_click) / sum(d$p_click)
  chance <- c(
    .chance(sqrt(squares) * clicked, d$cluster, shown$alike[["link"]]) /
      sum(clicked),
    .chance(
      abs(sweep(typical, 2L, usual)) * sqrt(d$p_click * (1 - d$p_click)),
      d$cluster, shown$alike[["click"]]
    ) / sum(d$p_click)
  )
  chance <- pmax(chance, rounding)
  list(
    table = data.frame(
      feature = name, in_model = name %in% feature_cols,
      about = rep(c("which link", "whether"), each = k)[keep],
      observed = known(total$observed) + rep(center, 2L)[keep],
      expected = known(total$expected) + rep(center, 2L)[keep],
      gap = gap
    ),
    gap = gap, sums = sums, value = value,
    weight = behind[, keep, drop = FALSE],
    chance = chance[keep],
    enough = TRUE, joint = TRUE
  )
}

# The tables of all parts with their intervals, from one set of resamples.
.with_intervals <- function(parts, n_boot, conf_level) {
  sums <- lapply(parts, `[[`, "sums")
  together <- do.call(cbind, sums)
  n <- nrow(together)
  drawn <- vapply(seq_len(n_boot), function(i) {
    times <- tabulate(sample.int(n, n, replace = TRUE), n)
    as.vector(crossprod(together, times))
  }, numeric(ncol(together)))
  drawn <- t(drawn)
  colnames(drawn) <- colnames(together)
  part <- rep(seq_along(parts), vapply(sums, ncol, 0L))
  lapply(stats::setNames(seq_along(parts), names(parts)), function(i) {
    x <- parts[[i]]
    n_clusters <- unname(colSums(x$weight > 0))
    reach <- .interval_reach(
      x$gap, x$value(drawn[, part == i, drop = FALSE]), n_clusters,
      conf_level, x$chance, x$joint
    )
    reach[!x$enough] <- NA
    out <- x$table
    out$lower <- unname(x$gap - reach)
    out$upper <- unname(x$gap + reach)
    out$n_clusters <- as.integer(n_clusters)
    rownames(out) <- NULL
    out
  })
}

# How far an interval reaches to each side of an estimate: as far as
# `conf_level` of the resamples stay from it. With `joint`, the distances
# count in standard deviations of their column, and the largest one of each
# resample has to stay within, so that the intervals of a table hold together.
.interval_reach <- function(estimate, drawn, n_clusters, conf_level, chance,
                            joint) {
  reach <- rep(NA_real_, length(estimate))
  away <- abs(sweep(drawn, 2L, estimate))
  away[!is.finite(away)] <- NA
  spread <- sqrt(colMeans(away^2, na.rm = TRUE))
  use <- which(is.finite(estimate) & n_clusters > 1L &
                 colMeans(is.na(away)) <= 0.05)
  if (!length(use)) {
    return(reach)
  }
  away <- away[, use, drop = FALSE]
  # The same number in all resamples but for rounding.
  still <- spread < 1e-12 | spread < 1e-9 * chance
  spread <- ifelse(still, 0, spread)[use]
  chance <- chance[use]
  tail <- (1 + conf_level) / 2
  if (joint) {
    away <- sweep(away, 2L, ifelse(spread > 0, spread, Inf), "/")
    away[is.na(away)] <- 0
    worst <- away[cbind(seq_len(nrow(away)), max.col(away, "first"))]
    # What as many independent normal numbers need to hold together.
    least <- stats::qnorm((1 + conf_level^(1 / length(use))) / 2)
    reach[use] <- pmax(
      stats::quantile(worst, conf_level) * spread, least * chance
    )
  } else {
    reach[use] <- pmax(
      apply(away, 2L, stats::quantile, conf_level, na.rm = TRUE),
      stats::qnorm(tail) * chance
    )
  }
  # Resamples of few clusters vary too little. This is the ratio of the t
  # interval of a mean to the one that resampling gives.
  df <- n_clusters[use] - 1
  reach[use] <- reach[use] * sqrt(1 + 1 / df) *
    stats::qt(tail, df) / stats::qnorm(tail)
  reach
}

#' @param x A `link_model_validation` object.
#' @param ... Ignored.
#' @rdname validate_link_model
#' @export
print.link_model_validation <- function(x, ...) {
  held <- x$split[2L, ]
  cat("=== Link Model Check ===\n\n")
  cat("Held out:", held$n_impressions, "impressions on", held$n_sources,
      "pages,", held$n_clicks, "clicks\n")
  cat("Fitted on:", x$split$n_impressions[1L], "impressions;",
      x$n_shared_sources, "pages are in both parts\n")
  cat("Intervals:", format(100 * x$settings$conf_level), "percent, from",
      x$settings$n_boot, "resamples by", x$settings$cluster_col, "\n")
  headings <- c(
    measures = "Overall", calibration = "Links by predicted probability",
    features = "Features of the links"
  )
  for (name in names(headings)) {
    cat("\n--- ", headings[[name]], " ---\n", sep = "")
    print(x[[name]], digits = 3, row.names = FALSE)
  }
  invisible(x)
}
