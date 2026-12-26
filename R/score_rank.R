# The one way to rank or sort pages by score.
#
# Pages with the same score in exact arithmetic come out of the solver a few
# bits apart, and which one is ahead depends on the processor. So scores the
# solver cannot tell apart count as equal here. The scores stay as they are.

#' How far apart two scores have to be to count as different.
#'
#' A share of the scores themselves, or of the average score where they are
#' below it. The default solver, PRPACK, stops when the scores of all pages
#' together are within 1e-10, which is a share of 1e-10 for a page of average
#' score if the error is spread evenly. It does not shrink with the score, so a
#' small score is known less well than its own size says: hence the average as
#' the smallest scale. The value leaves a factor of ten. On generated graphs of
#' 100 to 200,000 pages the scores of pages with the same links were at most
#' 1e-10 apart on this scale. A loose `eps` for ARPACK can leave more.
#' @noRd
.score_tolerance <- 1e-9

#' Number the levels of score from the lowest, 1, up.
#'
#' Neighbors in the sorted scores share a level unless they are further apart
#' than `.score_tolerance`. So a row of close neighbors is one level, however
#' far apart its ends are. Rounding to some digits instead would split equal
#' pages wherever their scores fall on both sides of a rounding edge.
#' @param x Scores, in any order and on any scale. Or numbers worked out from
#'   scores, such as their change between two models.
#' @param size For each `x`, the size its error is a share of: `.score_size()`
#'   of the scores behind it. Of two neighbors the larger one counts.
#' @return Whole numbers, `NA` for a missing score.
#' @noRd
.score_level <- function(x, size = .score_size(x)) {
  known <- which(!is.na(x))
  at <- known[order(x[known])]
  low <- at[-length(at)]
  high <- at[-1L]
  gap <- x[high] - x[low]
  same <- x[low] == x[high] |
    (is.finite(gap) & gap <= .score_tolerance * pmax(size[low], size[high]))
  level <- rep(NA_integer_, length(x))
  level[at] <- cumsum(c(1L, !same))[seq_along(at)]
  level
}

#' The size the solver's error in each score is a share of.
#' @inheritParams .score_level
#' @noRd
.score_size <- function(x) {
  pmax(abs(x), mean(abs(x[is.finite(x)])), na.rm = TRUE)
}

#' Rank pages by score: 1 is the highest, and equal scores share a rank.
#' @inheritParams .score_level
#' @noRd
.score_rank <- function(x) {
  rank(-.score_level(x), ties.method = "min", na.last = "keep")
}
