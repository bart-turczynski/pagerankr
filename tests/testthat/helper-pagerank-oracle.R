# Dense-matrix PageRank oracle for tiny fixtures (design/calculations.md,
# "Proposed numerical contract"). Built in base R only, independently of
# igraph and of `.pagerank_l1_residual()`, so the package can be checked
# against it. Keep fixtures small: the matrices are dense.

# Explicit fixture tolerances. PRPACK solves directly and ARPACK is run to
# machine precision (its default `tol = 0`), so both sit far below these on
# the fixtures used here. `oracle_residual_tol` bounds the L1 residual of a
# correct vector; a perturbed vector must exceed `oracle_perturb_floor`.
oracle_score_tol <- 1e-9
oracle_residual_tol <- 1e-9
oracle_perturb_floor <- 1e-3

# Normalized teleport distribution p (uniform when `teleport` is NULL).
oracle_teleport <- function(n, teleport = NULL) {
  if (is.null(teleport)) {
    return(rep(1 / n, n))
  }
  teleport / sum(teleport)
}

# Row-stochastic transition matrix P: one row per source, one column per
# destination, in `nodes` order. Parallel edges accumulate; an undirected
# edge is walked both ways, so an undirected loop adds its weight twice to
# the diagonal. Rows with zero outgoing strength are replaced by p.
oracle_transition <- function(nodes, from, to, weights = NULL,
                              directed = TRUE, teleport = NULL) {
  n <- length(nodes)
  if (is.null(weights)) weights <- rep(1, length(from))
  adj <- matrix(0, n, n, dimnames = list(nodes, nodes))
  src <- match(from, nodes)
  dst <- match(to, nodes)
  for (k in seq_along(src)) {
    adj[src[k], dst[k]] <- adj[src[k], dst[k]] + weights[k]
    if (!directed) {
      adj[dst[k], src[k]] <- adj[dst[k], src[k]] + weights[k]
    }
  }
  p <- oracle_teleport(n, teleport)
  strength <- rowSums(adj)
  trans <- adj
  live <- strength > 0
  trans[live, ] <- adj[live, , drop = FALSE] / strength[live]
  for (i in which(!live)) trans[i, ] <- p
  trans
}

# Solve (I - d t(P)) x = (1 - d) p for d < 1; named by the rows of P.
oracle_pagerank <- function(trans, damping, teleport = NULL) {
  n <- nrow(trans)
  p <- oracle_teleport(n, teleport)
  x <- solve(diag(n) - damping * t(trans), (1 - damping) * p)
  stats::setNames(drop(x), rownames(trans))
}

# L1 residual of one Google-operator step on the full vector x.
oracle_residual <- function(trans, x, damping, teleport = NULL) {
  p <- oracle_teleport(nrow(trans), teleport)
  next_x <- damping * drop(crossprod(trans, x)) + (1 - damping) * p
  sum(abs(next_x - x))
}

# Shift `amount` of mass from vertex `from` to vertex `to` (total kept).
oracle_perturb <- function(x, from, to, amount = 0.05) {
  x[from] <- x[from] - amount
  x[to] <- x[to] + amount
  x
}

# The example graph of design/calculations.md.
oracle_example_edges <- function() {
  data.frame(from = c("A", "A", "B"), to = c("B", "C", "C"))
}
