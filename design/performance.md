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
run_grid <- function() pagerank_grid(edges, grid, clean_edge_urls = FALSE,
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

Start with damping-only sweeps and one prepared graph per call. Check
that all other effective arguments are identical. Fall back to independent
calls for unknown options or changes to identities, policies, weights,
direction, vertices or priors. Recompute diagnostics at each damping.
Test interleaved models and one-model overhead. Avoid persistent caches.

Scale to 100,000 and one million edges as memory permits. Include skewed
degrees, repeated URLs, isolates and dangling nodes. Stop before exhausting
memory. Profile before optimizing, keep graph operations sparse and report
any time versus memory tradeoff. For local crawl validation follow
[AGENTS.md](../AGENTS.md) and record aggregate measurements only in
`notes/`. Keep raw exports and profiling output out of source control.
