# Compatibility checks for scoring changes

Use these checks when comparing the original and refactored paths.
[Architecture](../ARCHITECTURE.md#following-a-score) maps symptoms to files.

| Boundary | What to compare |
| --- | --- |
| Identity | Same rurl profile, fold targets, URL keys and isolate policy. Permuting input rows must preserve the association between each vertex and its prior. |
| Crawl policy | Preserve the untransformed defaults. Test duplicate collapse and instance counts separately, with shuffled rows. Keep crawl-derived `page_state` distinct from graph role `node_status`. |
| Solver | Compare the effective graph including synthetic nodes. On valid stochastic fixtures check finite, nonnegative scores within tolerance and unit total before hiding any mass. |
| Output | Preserve signatures, defaults, classes, column names, ordering, prior shares, warnings and attributes. Document corrected diagnostics in NEWS. |
| Accounting | Reconcile visible and hidden mass using the existing audit. A projected subset need not sum to one. Check zero-edge graphs with and without explicit vertices. |
| Multiple models | Compare each model to its standalone call, using exact labels and order, explicit numerical tolerances and the documented grid metadata. Changing one model must leave its neighbors unchanged. |

For a numerical change, use both [independent checks](calculations.md)
and igraph comparisons. Keep a passing control for each regression.
A warning followed by an empty result is observable behavior. Exercise
it explicitly before changing any error path. A name in `...` that no
function takes is not such a case: it stops the call before any work
(`R/unknown_args.R`). Values igraph rejects still warn.
