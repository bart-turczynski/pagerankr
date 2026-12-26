# pagerankr architecture

pagerankr turns crawl data (edge lists, redirect reports, Screaming Frog
exports, GA4 transitions) into a link graph and scores it with PageRank and
related centrality measures. This file is the fixed entry point every package
in the fleet carries; the reference index on the
[docs site](https://bart-turczynski.gitlab.io/pagerankr/reference/) groups
the exported functions by the same layers.

## Layers

1. **Crawl import.** `R/screaming_frog_*.R` read Screaming Frog exports and
   check them against a column contract; `R/ga4_*.R` read behavioral
   transitions. Only `Hyperlink` rows become graph edges
   (`sf_graph_eligible()`).
2. **URL folding.** `R/clean_url_columns.R`, `R/canonicalization.R` and
   `R/fold_map.R` key every node through rurl. The canonicalization profile is
   pinned in `canonical_profile()`; changing it re-keys the graph. Every table
   of `pagerank()`, `hits()`, `salsa()`, `simulate_changes()`,
   `resolve_links()` and `audit_content_links()` gets its page names from `.name_pages()` in
   `R/page_names.R`, so that a row counts whichever way it spells its URL. The
   other resolvers and the audits of redirects and canonicals compare URLs as
   written. A fold records each hop it kept, dropped or settled: read the way of
   a page with `.hops_taken()`, don't work it out again.
3. **Graph preparation.** Redirect and canonical resolution
   (`R/resolve_*.R`, `R/audit_*.R`), edge deduplication and weighting
   (`R/get_unique_edges.R`, `R/aggregate_edges.R`, `R/transform_*.R`,
   `R/placement.R`, `R/position.R`, `R/boilerplate.R`) and isolate handling
   (`R/drop_isolates.R`). `page_state` (crawl-derived page condition) and
   `node_status` (graph role) stay separate axes.
4. **Scoring.** `R/compute_pagerank.R` wraps `igraph::page_rank()`;
   `R/pagerank.R` is the end-to-end wrapper. Variants live beside it: HITS,
   SALSA, TrustRank, topic-sensitive and reverse (feeder) PageRank, seed
   priors and convergence controls.
5. **Comparison and simulation.** `R/pagerank_grid.R`, `R/auto_grid.R`,
   `R/compare_pagerank.R`, `R/simulate_changes*.R` and the stability and
   sensitivity reports. Use `pagerank_grid()` to compare parameter sets and
   derive cheap metrics from the same scores.
6. **Export and exploration.** `R/export_graph.R` and the optional Shiny
   explorer in `inst/shiny/` (`launch_pagerank_explorer()`).

## Invariants

- Defaults are faithful: the untransformed choice shows the site as crawled.
  Log priors, folds and weighting are documented opt-ins.
- Base R does the data manipulation; igraph does the graph algorithms; rurl
  does URL identity. The recommended survival package fits link choices.

## Where else to look

- Contributing and the local gate: [`CONTRIBUTING.md`](CONTRIBUTING.md).
- CI and the gate, the linter set, renaming an export and the CRAN release deltas:
  [`design/`](https://gitlab.com/bart-turczynski/pagerankr/-/tree/main/design).
- Measurements and modeling notes: `notes/` and the vignettes.
- Release history: [`NEWS.md`](NEWS.md).

## Following a score

Start with the failing observable. The paths below describe the current code.

| Symptom | Start here | Focused tests under `tests/testthat/` |
| --- | --- | --- |
| Missing node or unexpected sink | `.prepare_graph()` in `R/pagerank_prepare.R`, from `.pagerank_clean_inputs()` (`R/pagerank_urls.R`) through `.build_vertex_set()` (`R/pagerank_scope.R`) | `test-pagerank-scope.R`, `test-waste-sink.R`, `test-pagerank-pipeline.R` |
| Wrong transition or retained mass | `.pagerank_apply_edge_policies()` in `R/pagerank_links.R`, then `.pagerank_report()` in `R/pagerank_score.R`, which calls `.strip_internal_nodes()` and `.build_transition_audit()` in `R/pagerank_audit.R` | `test-mass-accounting.R`, `test-transition_audit.R` |
| Wrong score or prior | `.pagerank_solve()` in `R/pagerank_score.R`, then `R/compute_pagerank.R` at `.build_pagerank_input()`, `.compute_personalization()`, `.run_page_rank()` | `test-compute_pagerank.R`, `test-pagerank-prior.R` |
| Unexpected convergence flag | `.build_convergence_attr()` in that core, then `R/pagerank_convergence.R` | `test-pagerank-convergence.R` |
| Argument refused or explained | `R/unknown_args.R`; `R/old_arguments.R` for a renamed argument | `test-unknown-args.R`, `test-old-arguments.R` |
| Different results across models or topics | `.prepare_graph_once()` in `R/pagerank_run.R`, then the function itself | `test-shared-graph.R`, `test-pagerank_grid.R`, `test-damping_sensitivity.R` |
| A refactor changed an output | `test-pagerank-pipeline.R`, whose goldens `data-raw/pagerank-pipeline-goldens.R` writes | `test-pagerank-pipeline.R` |

### Internal boundaries

`pagerank()` expands the preset, then takes the three steps of
`.run_pagerank()` in `R/pagerank_run.R`:

1. **Settle**: `.settle_pagerank()` matches and validates the arguments and
   gives every setting its final value.
2. **Prepare**: `.pagerank_prepare()` has two parts. `.prepare_graph()` runs
   the crawl policies in order and gives the edge list with the synthetic
   sink rows, the ordered vertex set, the sinks, the page-state inputs and
   the audit counts. It gets the settings a graph is made from and no others.
   Then the settings of the single run join: the folded prior, the teleport
   exclusions, the damping and the preset's name.
3. **Score**: `.pagerank_score()` runs `.pagerank_solve()`, then
   `.pagerank_report()`. The solve calls `compute_pagerank()` on the full
   vertex set, synthetic sinks included. The report removes the internal
   nodes and books their mass, then adds `page_state` and the transition
   audit. It re-attaches the convergence diagnostic as a guard: today's
   subsetting keeps the attribute. Each stage takes the prepared object and
   returns a function of `...` alone (`.pagerank_score(prepared)(...)`), so
   no `...` name can match a stage's formal and every element still reaches
   igraph.

The helpers of these steps have a file each: `R/pagerank_checks.R`
(arguments), `R/pagerank_urls.R` (cleaning), `R/pagerank_folds.R` (redirects
and canonicals), `R/pagerank_scope.R` (filters and the vertex set),
`R/pagerank_links.R` (edge policies and sinks), `R/page_states.R` (noindex,
blocked and dead pages), `R/pagerank_prior.R` and `R/pagerank_audit.R`.

Inside `compute_pagerank()`, `.finalize_pagerank()` runs solve, diagnose,
format: it solves the full graph, projects `vids`, computes the convergence
diagnostic of the full vector on the walk igraph scored, then formats the
requested rows. `.build_pagerank_input()`, `.run_page_rank()`,
`.build_convergence_attr()`, `.format_pagerank_output()` and
`.pagerank_l1_residual()` keep their positional signatures:
`scripts/benchmark-pagerank.R` and the convergence tests call them by name.

`test-pagerank-pipeline.R` pins both exports against goldens written before
the split. Keep the [compatibility checks](design/invariants.md) alongside
any further extraction. HITS and SALSA share `R/prepare_link_graph.R`. Their
preparation omits PageRank-specific leak, prior and reverse handling. All
three turn their links into a graph with `.build_pagerank_input()`.

### Several runs in one call

`pagerank_grid()`, `damping_sensitivity()` and `topic_sensitive_pagerank()`
bind each run as its own `pagerank()` call would (`.bind_pagerank()`) and pass
all of them one `.new_shared_graph()`. A run whose graph has exactly the
arguments of the last one takes that graph, and repeats the warnings and
messages of its preparation. Any other run prepares its own, such as one whose
prior adds pages, and so does every run with a quoted call in `rurl_params`.
Nothing outlives the call. `simulate_changes()` binds its two models the same way, but their
graphs differ. A new argument of `pagerank()` counts as a setting of the graph
unless `.pagerank_prepare()` names it as one of the run;
`test-shared-graph.R` then asks for a value to test it with.
