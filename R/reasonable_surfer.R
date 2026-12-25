#' Fit a reasonable surfer model and weight outgoing links
#'
#' `reasonable_surfer()` fits a conditional logit model to all alternatives
#' shown on each impression, including the exit. `model_link_weights()`
#' scores a set of outgoing links conditional on following a link.
#'
#' @param choices Complete output of [choice_sets()]. Keep all displayed
#'   links and the exit even for impressions without clicks.
#' @param feature_cols Nonempty character vector naming numeric or logical
#'   link features. Encode categories as indicator columns before fitting
#'   and use the same encoding and units when scoring. Reserve `(Intercept)`.
#' @param lambda Nonnegative ridge penalty strength. The penalty subtracted
#'   from the summed log likelihood is `lambda / 2` times the sum of squared
#'   coefficients, including the link intercept. Features are not rescaled.
#'   Use zero for an unpenalized fit on identifiable data.
#' @param features Data frame with one row per outgoing link placement,
#'   without exits. Supply one set of links per source, with finite feature
#'   values. Repeated destinations are separate alternatives.
#' @param coefs Named numeric vector returned by `reasonable_surfer()` or
#'   supplied directly, with one coefficient per feature and an optional
#'   `(Intercept)`.
#' @param from_col Name of the character source column. Source keys are
#'   matched exactly. Apply any URL cleaning before scoring.
#'
#' @details
#' Each impression is a separate stratum in [survival::clogit()]. The exit
#' has utility zero. Each link has utility equal to the link intercept plus
#' the sum of its feature values times their coefficients. Choice probabilities
#' are proportional to the exponential of utility. An impression showing no
#' links contributes no information. Missing feature values are allowed only
#' on exits. A positive penalty can stabilize sparse or separated features.
#'
#' Use plain numeric or logical vectors. Convert encoded values such as
#' `integer64` to ordinary numbers before fitting or scoring, checking that
#' the conversion preserves the precision you need.
#'
#' When scoring, the link intercept cancels. The resulting probabilities
#' divide the outgoing weight among links and do not estimate how often a
#' visitor exits. Assign them to a column and pass its name as `weight_col`
#' to [compute_pagerank()] or [pagerank()]. With [pagerank()], set
#' `duplicate_edge_policy = "count_instances"` to add up the weights of
#' links that share a destination, including after redirects or URL folding.
#' The default keeps only the highest weight for each pair.
#'
#' @return `reasonable_surfer()` returns a named numeric vector starting
#'   with `(Intercept)` followed by the coefficients in `feature_cols` order.
#'   `model_link_weights()` returns a numeric vector in input row order,
#'   summing to one per source.
#' @seealso [validate_link_model()] to check a fit on clicks it has not seen.
#' @importFrom survival coxph Surv strata ridge
#' @export
#' @examples
#' impressions <- data.frame(
#'   impression_id = letters[1:4], source = "/home", n_shown = 2,
#'   clicked_link_id = c("body", "body", "menu", NA)
#' )
#' links <- data.frame(
#'   impression_id = rep(letters[1:4], each = 2),
#'   link_id = c("body", "menu"), in_body = c(TRUE, FALSE)
#' )
#' coefs <- reasonable_surfer(choice_sets(impressions, links), "in_body")
#' edges <- data.frame(
#'   source = "/home", target = c("/shop", "/news"), in_body = c(TRUE, FALSE)
#' )
#' edges$weight <- model_link_weights(edges, coefs)
#' compute_pagerank(edges, from_col = "source", to_col = "target",
#'                  weight_col = "weight", weight_expected_total = 1)
reasonable_surfer <- function(choices, feature_cols, lambda = 1) {
  .check_lambda(lambda)
  group <- .choice_strata(choices)
  link <- !choices$is_exit
  x <- .link_features(choices, feature_cols, link)
  design <- cbind(as.numeric(link), x)
  selected <- choices$selected

  # clogit evaluates a call to coxph in this frame. With one selection per
  # stratum, Efron gives the exact choice likelihood and supports ridge.
  formula <- if (lambda > 0) {
    selected ~ ridge(design, theta = lambda, scale = FALSE) + strata(group)
  } else {
    selected ~ design + strata(group)
  }
  fit <- tryCatch(
    survival::clogit(formula, method = "efron"),
    warning = function(w) {
      stop("Link choice fit failed: ", conditionMessage(w), call. = FALSE)
    }
  )
  coefs <- fit$coefficients
  if (length(coefs) != ncol(design) || !all(is.finite(coefs))) {
    stop("Cannot estimate all coefficients. Check features or increase lambda.",
         call. = FALSE)
  }
  names(coefs) <- c("(Intercept)", feature_cols)
  coefs
}

.check_lambda <- function(lambda) {
  if (is.object(lambda) || !.is_finite_vector(lambda) ||
      length(lambda) != 1L || lambda < 0) {
    stop("lambda must be one finite nonnegative number.", call. = FALSE)
  }
}

.choice_strata <- function(choices) {
  .choice_columns(choices, "choices", c("impression_id", "source", "link_id",
                                        "is_exit", "selected"))
  .choice_strings(choices$impression_id, "impression_id")
  .choice_strings(choices$source, "source")
  .choice_strings(choices$link_id, "link_id", allow_na = TRUE)
  ids <- unique(choices$impression_id)
  group <- match(choices$impression_id, ids)
  for (name in c("is_exit", "selected")) {
    .check_choice_flag(choices[[name]], name, group, length(ids))
  }
  if (all(choices$is_exit)) {
    stop("At least one displayed link is required.", call. = FALSE)
  }
  if (any(is.na(choices$link_id) != choices$is_exit) ||
      anyDuplicated(data.frame(group, link_id = choices$link_id)) ||
      any(choices$source != choices$source[match(group, group)])) {
    stop("Check link IDs, exits and source within each impression.",
         call. = FALSE)
  }
  group
}

.check_choice_flag <- function(flag, name, group, n) {
  if (!is.logical(flag) || !is.null(dim(flag)) || anyNA(flag) ||
      any(tabulate(group[flag], n) != 1L)) {
    stop("Each impression must have exactly one TRUE in ", name, ".",
         call. = FALSE)
  }
}

# Feature matrix with one column per name. Rows outside `link` stay zero.
.link_features <- function(data, cols, link) {
  .check_feature_names(cols, names(data))
  x <- matrix(0, nrow(data), length(cols))
  for (i in seq_along(cols)) {
    feature <- data[[cols[i]]]
    if (!.is_plain_feature(feature) || !all(is.finite(feature[link]))) {
      stop("Link feature ", cols[i], " must be plain numeric or logical",
           " with finite values.",
           call. = FALSE)
    }
    x[link, i] <- feature[link]
  }
  x
}

.check_feature_names <- function(cols, available) {
  .choice_strings(cols, "feature names")
  reserved <- c("(Intercept)", "is_exit", "selected", "impression_id",
                "link_id", "source")
  if (!length(cols) || anyDuplicated(cols) || any(cols %in% reserved) ||
      !all(cols %in% available)) {
    stop("Supply unique link feature names present in the data.", call. = FALSE)
  }
}

.is_plain_feature <- function(x) {
  !is.object(x) && (is.numeric(x) || is.logical(x)) && is.null(dim(x))
}

#' @rdname reasonable_surfer
#' @export
model_link_weights <- function(features, coefs, from_col = "source") {
  source <- .scoring_sources(features, from_col)
  if (is.object(coefs) || !.is_finite_vector(coefs) ||
      is.null(names(coefs)) || anyDuplicated(names(coefs))) {
    stop("Supply finite coefs with unique names.", call. = FALSE)
  }
  coefs <- coefs[names(coefs) != "(Intercept)"]
  x <- .link_features(features, names(coefs), rep(TRUE, nrow(features)))
  utility <- as.vector(x %*% coefs)
  if (!all(is.finite(utility))) {
    stop("Nonfinite link utility. Check feature scales.", call. = FALSE)
  }
  stats::ave(utility, match(source, unique(source)), FUN = function(u) {
    weight <- exp(u - max(u))
    weight / sum(weight)
  })
}

# The source page of each link to score, after rejecting exit rows.
.scoring_sources <- function(features, from_col) {
  .choice_strings(from_col, "from_col")
  if (length(from_col) != 1L) {
    stop("Supply one from_col.", call. = FALSE)
  }
  .choice_columns(features, "features", from_col)
  source <- features[[from_col]]
  .choice_strings(source, from_col)
  if ("is_exit" %in% names(features) &&
      (!is.logical(features$is_exit) || !isFALSE(any(features$is_exit)))) {
    stop("Score only displayed links, without exit rows.", call. = FALSE)
  }
  source
}
