# Measuring scoring changes

## First baseline

Use a fresh R process, record R, igraph, rurl and package revisions,
machine, thread settings and seed. A small repeatable input follows.

```r
set.seed(42)
urls <- paste0("https://example.org/", seq_len(5000))
edges <- data.frame(from = sample(urls, 50000, replace = TRUE),
                    to = sample(urls, 50000, replace = TRUE))
grid <- setNames(lapply(c(.7, .8, .85, .9, .95), function(d) list(damping = d)),
                 letters[1:5])
run_grid <- function() pagerank_grid(edges, grid, clean_urls = FALSE,
                                    self_loops = "drop", duplicate_edge_policy = "collapse")
```

Load the package first. Warm up once, then report the median and range
of at least five elapsed times. Compare identical end-to-end workloads
before and after. Separately time preparation, igraph, diagnostics and
assembly to locate costs. A solver-only time excludes real work and
cannot predict an achievable speedup. Track allocated bytes with Rprofmem
where available and peak resident memory in separate fresh processes.
Keep timings informational. Test deterministic preparation counts and
[output equivalence](invariants.md) in the suite.

## Safe reuse

Topics, sweeps and grids share a prepared graph through
`.prepare_graph_once()` (`R/pagerank_run.R`), only when every value the graph
is made from is identical. Priors, damping and the solver's options are not
among them, except the pages that `inject_unmatched` adds. Every run settles
its own arguments and gets its own diagnostics. Test each new setting in
`test-shared-graph.R`, with models in turn. Avoid persistent caches.

Scale to 100,000 and one million edges as memory permits. Include skewed
degrees, repeated URLs, isolates and dangling nodes. Stop before exhausting
memory. Profile before optimizing, keep graph operations sparse and report
any time versus memory tradeoff. For local crawl validation follow
[Local crawl exports](#local-crawl-exports) and record aggregate measurements only in
`notes/`. Keep raw exports and profiling output out of source control.

## Large input memory runs

Run one workload at a time in a fresh process. For example, on macOS
with the thread limits set as in the [measurement notes](../notes/pagerank-memory.md),
run these two commands separately from the package root.

```sh
Rscript --vanilla scripts/benchmark-pagerank.R --memory 100000 uniform grid alloc
/usr/bin/time -l Rscript --vanilla scripts/benchmark-pagerank.R --memory 100000 uniform grid peak
```

Choose the input size (`100000` or `1000000` rows), shape (`uniform` or
`skew`) and call (`single`, `grid`, `sensitivity` or `isolates`). To compare revisions,
pass another checkout's path as the last argument to the same script.
Check available memory before increasing the size.

The optional `isolates` workload uses the single call with
`drop_isolates_flag = FALSE`. It replaces the first 1% of rows with
distinct new sources and missing targets. These vertices have no edges
in either direction. The recorded grid, sensitivity and single runs
use the default isolate policy.

- `alloc` warms up once, then profiles one call with an Rprofmem threshold
  of 65,536 bytes. The helper subtotal is part of the total. Both sum
  numeric allocation records and exclude page events and native allocations.
- `peak` executes one call without profiling or warm-up. Read maximum
  resident set size from the external timer (bytes on macOS, KiB with GNU
  `/usr/bin/time -v`). This includes startup, package loading and generation.

Keep the full residual on every solve. For the scorer's graphs, the only
possible edge attribute is `weight`. Reading the attribute list avoids
constructing endpoint names on igraph 2.3.4. Recheck that tradeoff if the
graph starts carrying other large attributes.

## Local crawl exports

Crawl exports under `_scratch/crawls/` exceed 1 GB. Aggregate in Rscript with
`data.table::fread(select = ...)`, print summaries only, and bound schema peeks
with `head -c`. Crawl measurements and ranking predictions go in a vignette or
`notes/`.
