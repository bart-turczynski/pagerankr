# PageRank benchmark baseline

First baseline per design/performance.md ("First baseline"), recorded
2026-12-16 for PAGE-toknegdm. Informational only: the machine was shared
with other work while it ran, so treat the times as an upper bound and
compare only against runs made the same way.

Reproduce from the repository root in a fresh process:

```sh
Rscript --vanilla scripts/benchmark-pagerank.R
```

## Environment

- R 4.6.2 (2026-10-29), igraph 2.3.4, rurl 3.1.0.9000, pagerankr
  0.1.1.9000 at a386efa (convergence fix applied), loaded with pkgload.
- Darwin 25.6.0 arm64, Apple M1, 8 cores reported; reference BLAS.
- Threads: `OMP_NUM_THREADS` and `OPENBLAS_NUM_THREADS` unset.
- Seed 42; one warm-up, then five timed runs.
- Load averages 11.87 / 10.43 / 7.56 before and 10.44 / 10.18 / 7.52
  after: about ten concurrent jobs.

## Input

5,000 URLs and 50,000 sampled edges; `pagerank_grid()` over dampings
0.7, 0.8, 0.85, 0.9 and 0.95 with `clean_edge_urls = FALSE`,
`self_loops = "drop"` and `duplicate_edge_policy = "collapse"`. After
dropping loops and duplicates: 5,000 vertices and 49,956 edges.

## Time

| Measure | Median | Range |
|---|---|---|
| Grid end to end (warm-up 1.274 s) | 1.127 s | 1.066-1.207 s |
| `compute_pagerank()` input build | 0.013 s | 0.012-0.014 s |
| igraph solve (PRPACK) | 0.010 s | 0.009-0.012 s |
| Diagnostics (convergence residual) | 0.031 s | 0.029-0.033 s |
| Assembly | 0.001 s | 0.000-0.001 s |

The stage rows split one `compute_pagerank()` call at d = 0.85 on the
prepared edge list; the grid row includes preparation, five solves and
the grid's own assembly. The residual check costs about three times the
PRPACK solve on this input.

## Memory

- Rprofmem, one grid run: 271.5 MB allocated in large vectors, plus
  5,223 small-vector pages.
- Peak resident memory in fresh processes: 118.6 MB for package load
  only, 231.2 MB for package load plus one grid run.

## Fixture tolerances

The correctness fixtures in tests/testthat/helper-pagerank-oracle.R use
a score tolerance of 1e-9, a residual tolerance of 1e-9 for a correct
vector and a floor of 1e-3 that a perturbed vector must exceed. Damping
0.999 is checked against the oracle at 1e-8.
