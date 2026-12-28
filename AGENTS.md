R package `pagerankr`: SEO PageRank modeling on crawl data (edge lists, redirect reports,
Screaming Frog exports); on CRAN, lifecycle experimental.

Gate: local
Verify: .fleet-ci/gate auto

- `page_state` = crawl-derived page condition; `node_status` = graph role (separate axes).
- Node identity: rurl canonicalization profile pinned in `canonical_profile()`; changes
  re-key the graph and must match other rurl consumers.
- Defaults stay untransformed (site as crawled); log priors, folds, and weighting are
  opt-ins. Derive cheap variants as columns from `pagerank_grid()` scores.
- `R/matching.R` overrides `match()`, `%in%`, `setdiff()`, and `intersect()` in `R/`. Group
  table text by `match()` indices instead of passing strings to `factor()`, `split()`,
  `tapply()`, `table()`, `ave()`, or `merge()`; add new page-reading functions to
  `tests/testthat/test-page-called-na.R`.
- `NEWS.md`: user-noticeable changes only, one terse line per bullet (at most 32 words),
  governing standard as a short clause, at most one trailing issue or MR reference, no
  housekeeping bullets or Internal section (`news-terse` hook).

For hooks, gate setup, and the WORDLIST rule, see CONTRIBUTING.md.
For CI tiers and a red gate on an untouched tree, see design/ci.md.
For architecture and the scoring map, see ARCHITECTURE.md#following-a-score.
For scoring checks and the quick test filter, see design/calculations.md.
For scoring compatibility invariants, see design/invariants.md.
For benchmarks, memory runs, and local crawl exports, see design/performance.md.
