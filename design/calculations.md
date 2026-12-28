# Checking PageRank

## Reproduce the diagnostic discrepancy

Run after `devtools::load_all()`. These are regression inputs for the
proposed fix. Inspect the returned convergence attribute as well as scores.

```r
edges <- data.frame(from = c("A", "A", "B"), to = c("B", "C", "C"))
g <- igraph::graph_from_data_frame(edges, directed = TRUE)
w <- c(9, 1, 1)
cases <- list(list(), list(directed = FALSE), list(vids = c("C", "B", "A")),
              list(vids = "B"), list(weights = w))
for (opts in cases) {
  result <- do.call(compute_pagerank, c(list(edges), opts))
  ref <- do.call(igraph::page_rank, c(list(g), opts))$vector
  stopifnot(identical(result$node_name, names(ref)),
            max(abs(result$pagerank - unname(ref))) < 1e-10)
  print(attr(result, "convergence"))
}
```

Before PAGE-toknegdm, with igraph 2.3.4, the default passed and the other
four returned matching scores but reported failed convergence. Corrected:
all five now report convergence. `compute_pagerank()` holds `vids` back,
scores the full graph, computes the residual on the full vector with the
effective `directed`, `weights` and `personalized`, then projects `vids` in
igraph's order without renormalization. It matches `...` names as igraph
does, abbreviations and positions included (`dir = FALSE`, `vid = "B"`),
forwards each under the igraph argument it fills, treats an empty one
(`directed = `) as absent, reads
`directed` as igraph does (`NA` stays directed), and checks `vids` in
igraph's two steps: names, `NA` and whole numbers before the solve, the
range after it. tests/testthat/test-pagerank-convergence.R pins the five
cases and each of these. As a control, pass the same weights via
`compute_pagerank(transform(edges, w = w), weight_col = "w")`.

The positional vector follows the effective edge order. Prefer the
column control when rows can be filtered. The example tolerance applies
to these tiny default-solver fixtures only.

## Proposed numerical contract

Implemented for `compute_pagerank()` by PAGE-toknegdm: the oracle is
tests/testthat/helper-pagerank-oracle.R, with its fixture tolerances.
Under `directed = FALSE` igraph walks each edge both ways, so an
undirected loop adds its weight twice to its row (pinned against igraph).
d = 1 is refused unless ARPACK is named: PRPACK returns NaN scores there
or never comes back, while ARPACK returns the stationary distribution of a
strongly connected graph. The full-pipeline checks (synthetic nodes,
`.strip_internal_nodes()`) are in tests/testthat/test-pagerank-pipeline.R
(PAGE-yicxwcaq). They cover the prepared graph `.pagerank_prepare()`
returns and the full solution `.pagerank_solve()` returns.

For small fixtures build a transition matrix independently in base R.
Use one row per source and one column per destination in graph order.
Accumulate parallel weights, account for the effective orientation and
test loops and reciprocal edges against igraph. Normalize positive rows.
Replace dangling rows with the normalized teleport distribution p (uniform
when unspecified). For damping d and full column vector x, compute

```r
next_x <- d * drop(crossprod(P, x)) + (1 - d) * p
residual <- sum(abs(next_x - x))
```

On the example graph with p = (0.6, 0.3, 0.1), use rows (0, 0.5, 0.5),
(0, 0, 1) and p. Both PRPACK and ARPACK match this construction at
d = 0.85 with igraph 2.3.4. Write explicit expected rows for reciprocal
edges, undirected loops and zero outgoing strength. Exercise invalid
weights through the documented validation modes.

For d below one, independently solve the small linear system
`(I - d * t(P)) x = (1 - d) p`. Compare scores by name, then assert
order separately. Use explicit tolerances appropriate to the solver and
fixture. For d < 1 the L1 score error is bounded by the L1 residual
divided by (1 - d) in exact arithmetic. Allow for rounding and check
near-one cases separately. At d = 1 check documented boundary behavior separately since a
unique solution is no longer guaranteed. Keep dense matrices in tests.

Check unique, nonmissing vertex keys and unit total on the full solution
after synthetic nodes are added and before `.strip_internal_nodes()`.
Resolve direction, weights, damping and personalization once. Compute
the residual on the entire graph, including sinks, before projecting
`vids`. A reordered full result must have the same residual. A subset
must preserve its original scores without renormalization. Check an
intentionally perturbed vector so a constant success flag fails the test.

Keep residual tolerance distinct from solver stopping criteria. Preserve
ARPACK status and reported iterations when supplied. Check warnings and
errors separately. Leave unavailable PRPACK iteration
counts missing. Check both backends and keep solver failures distinguishable
from valid empty graphs through their existing warning behavior.

## Applying the pattern elsewhere

For HITS compare with `igraph::hits_scores()` at matching scale on graphs
with a unique leading direction. For SALSA check the component weighting
and two-step walks on tiny bipartite examples. For TrustRank, topics and
reverse PageRank construct the expected seeds and orientation independently
before calling igraph. Exercise wrappers through their public outputs.

## Quick local test filter

For a quick local check from the package root, run
`Rscript --vanilla -e 'devtools::test(filter = "compute_pagerank|pagerank-convergence", stop_on_failure = TRUE)'`.
For core changes include `trustrank|topic|reverse|damping|pagerank_grid`
in the filter too. The quick check covers only part of the merge gate.
