# PageRank memory on synthetic crawls

Measured on 2026-12-22 for #10. Each pair shows the result at
`3dcb33e` followed by the same checkout with the implicit weight lookup
changed in `.effective_pagerank_weights()`. Both used the same
[benchmark script](../scripts/benchmark-pagerank.R) and the
[separate allocation and peak runs](../design/performance.md#large-input-memory-runs).

## Inputs and environment

- Apple M1, 16 GiB, macOS 26.7.1 arm64, R 4.6.2 with reference BLAS,
  igraph 2.3.4, rurl 3.1.0.9000, pagerankr 0.1.1.9000 via pkgload 1.5.3.
  One R process at a time with `OMP_NUM_THREADS`, `OPENBLAS_NUM_THREADS`,
  `VECLIB_MAXIMUM_THREADS` and `MKL_NUM_THREADS` each set to 1.
- Seed 42 per input. The URL pool has one tenth as many entries as input
  rows. Uniform samples both endpoints independently with replacement.
  Skew draws 75% of the rows with sources uniform over the first 90% of
  URLs and targets proportional to rank raised to −0.85. It repeats
  the first quarter of the requested row count. The remaining 10% of URLs
  can appear only as targets.
- All calls skip URL cleaning, drop loops and collapse duplicates. Single
  runs `pagerank()` at 0.85. Grid and sensitivity run `pagerank_grid()`
  and `damping_sensitivity()` at 0.70, 0.80, 0.85, 0.90 and 0.95.
  Each solve includes its full convergence diagnostic.

## Measurements

One warm-up and one Rprofmem sample per allocation measurement, counting
numeric records at a 65,536-byte threshold. The helper column includes the
unit-weight fallback and is part of the cumulative total (decimal MB).
Peak RSS comes from a separate fresh process per cell via
`/usr/bin/time -l`, including startup, loading, input generation and one
call (MiB).

| Rows | Shape | Call | Large R allocations (MB) | Weight helper (MB) | Peak RSS (MiB) |
| --- | --- | --- | ---: | ---: | ---: |
| 100k | uniform | single | 108.15 → 89.42 | 17.43 → 0.80 | 203.75 → 202.66 |
| 100k | uniform | grid | 324.06 → 238.80 | 87.16 → 4.00 | 229.30 → 217.44 |
| 100k | uniform | sensitivity | 330.07 → 244.81 | 87.16 → 4.00 | 230.13 → 216.89 |
| 100k | skew | single | 93.14 → 80.83 | 12.91 → 0.59 | 196.88 → 195.84 |
| 100k | skew | grid | 263.25 → 201.67 | 64.53 → 2.95 | 214.45 → 207.27 |
| 100k | skew | sensitivity | 269.14 → 207.55 | 64.53 → 2.95 | 216.78 → 205.38 |
| 1M | uniform | single | 1041.79 → 874.59 | 175.19 → 8.00 | 626.81 → 609.42 |
| 1M | uniform | grid | 3217.91 → 2381.96 | 875.95 → 40.00 | 754.73 → 678.86 |
| 1M | uniform | sensitivity | 3284.79 → 2448.84 | 875.95 → 40.00 | 774.91 → 763.73 |
| 1M | skew | single | 914.39 → 789.28 | 131.06 → 5.95 | 623.17 → 594.70 |
| 1M | skew | grid | 2637.66 → 2012.09 | 655.32 → 29.75 | 738.95 → 700.81 |
| 1M | skew | sensitivity | 2702.89 → 2077.32 | 655.32 → 29.75 | 747.44 → 721.44 |

## Interpretation and limits

On the million-row uniform grid the weight helper allocated 40.00 MB
across five solves, down from 875.95 MB. Peak RSS for the grid went from
754.73 to 678.86 MiB. The remaining helper allocation matches
one double per retained edge per solve for the unweighted walk. In
igraph 2.3.4, both `E(graph)$weight` and `edge_attr(graph, "weight")`
force an edge sequence that constructs endpoint names on named graphs.
Reading the attribute list and selecting the exact key avoids that work
while keeping the residual sparse. Graphs built for scoring carry at most one
edge attribute. Bulk retrieval could copy additional attributes on other graphs.

The cumulative figures exclude small allocations and native work. They
cannot predict peak RSS. The RSS samples describe these runs on a shared
machine and establish neither a general memory bound nor a timing result.
All three calls completed at both sizes on both shapes. The optional
`isolates` workload was added afterward and has no memory measurements
here. No local crawl export directory was available, so these
measurements cover synthetic input only.

The package specifies no minimum igraph version. Only 2.3.4 was installed
for this comparison. The regression checks count endpoint calls and
exercise absent, partial-name, all-missing and explicit weights, filtering,
reversal and projection. A separate small before-and-after comparison
found identical results (including order and attributes) and warnings
for single, grid and sensitivity calls, including invalid weight lengths.
