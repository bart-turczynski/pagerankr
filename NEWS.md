# pagerankr (development version)

## Breaking changes

* Give every column in the link table a distinct, nonempty name, including unused columns, before calling `pagerank()`, `hits()` or `salsa()` (#84).

* pagerankr now requires R >= 4.1.0 (was R >= 4.0.0), as `pslr`, which it needs through `rurl`, does (`SEOR-wurguiqa`).
* pagerankr now requires rurl >= 3.1.0 (was >= 3.0.1).
* pagerankr now requires igraph >= 2.1.0. With an older one it didn't load (#84).
* `duplicate_edge_policy = "aggregate"` now stops with an error in `pagerank()`, `hits()` and `salsa()`. Use `"count_instances"` with weights and `"collapse"` without (#50).
* An argument that no function takes, such as `dampng`, now stops the call and suggests the closest name. It used to give an empty table or a missing grid model (#51).
* Domain and host filters now stop on a value they can't use, such as `"*.example.com"` or `"co.uk"`, and suggest a fix. The value was dropped, sometimes with the whole filter (#40).
* `keep_domains` and `exclude_domains` now refuse a single host such as `"blog.example.com"`, which used to cover its whole domain. Use `keep_hosts` or `exclude_hosts` for one host (#40).
* A kept host now stops with an error when its domain is kept or excluded too, because the host then does nothing (#40).
* The same domain or host in a keep and an exclude filter now stops with an error in every function that filters. It gave an empty result (#60).
* `filter_links_by_domain()` renames `ignore_domains` and `ignore_hosts` to `exclude_domains` and `exclude_hosts`, in its report as well. The old names no longer work (#40).
* `link_origins` in the Screaming Frog functions renames `"html"`, `"rendered"` and `"html_rendered"` to `"html_only"`, `"rendered_only"` and `"both"`. The old names stop with an error (#39).
* Functions that score read tables by fixed column names: `from` and `to`, or `url` with `indexability_status`, `status_code` or `weight`. Arguments such as `edge_from_col` are gone (#54).
* `clean_urls` replaces `clean_edge_urls`, `clean_redirect_urls` and `clean_canonical_urls`. To clean only some of these tables, see its entry in `?pagerank` (#54).
* The arguments of `pagerank()`, `hits()` and `salsa()` have a new order, tables first. Name every argument after the links (#54).
* Name arguments from the fourth in `pagerank_screaming_frog()` and the ninth in `simulate_changes_screaming_frog()`. Their order changed (#54).
* `fold_rules` replaces the six arguments for redirects and canonicals in 11 functions. It takes `"strict"` (default), `"lenient"` or `fold_rules()`; the old names stop with their new form (#54).
* Rules for canonicals now follow those for redirects unless `fold_rules()` names them. Add `canonical_duplicates = "strict"` or `canonical_loops = "error"` to keep a different rule (#54).
* A rule in `fold_rules()` stops with an error when its table is missing or the function can't use it. It was ignored (#54).
* `link_weights()` replaces 11 arguments of `pagerank()` for weights by region, template and position, two of them also in the Screaming Frog functions. The old names stop with their new form (#54).
* `pr_preset()` returns settings objects: `pr_preset("content")$placement_weights` is now `pr_preset("content")$link_weights$placement_weights` (#54).
* A template or position setting in `link_weights()` stops with an error when its column is not named. It was ignored (#54).
* `prior_rules()` replaces the `prior_` arguments of `pagerank()`, except `prior_df`. `prior_alpha` is now its `uniform_share`. The old names stop with their new form (#54).
* `transform`, `uniform_share`, `inject_unmatched` and `weight_col` in `prior_rules()` stop with an error without `prior_df`. They were ignored (#54).
* The presets `"declared"` and `"reversed"` are gone and stop with an error. Leave `preset` out for the first and use `cheirank()` for the second (#54).
* `damping` replaces `alphas` in `damping_sensitivity()` and `pagerank_stability()`, and the result column `alpha` is now `damping`. The old name stops with an error (#55).
* `uniform_share` replaces `alpha` in `align_prior_to_vertices()` and `ga4_entrance_teleport()`, and `prior_uniform_share` replaces `prior_alpha` in `compute_pagerank()`. The old names stop with an error (#55).
* `exponent` replaces `alpha` in `transform_weights()` and `transform_edge_weights()`. The old name stops with an error (#55).
* The transition audit renames two fields of `config`: `prior_alpha` to `prior_uniform_share`, and `position_alpha` under `position` to `position_exponent` (#55).
* `damping = 1` now stops with an error unless `algo` is `"arpack"`. It gave `NaN` for every page, or never came back (#73).
* With rurl 4.0.0, default names keep more of the query as written: `?q=a+b` was `?q=a%2Bb`, `?print` was `?print=`. Compare only scores made with one rurl version (#67).
* With rurl 4.0.0, `srsltid`, `_ga` and `hsa_*` count as tracking parameters and leave the page name. Pages that differ only in these become one (#107).
* With rurl 4.0.0, `rurl_params` changes more names. `host_encoding = "keep"` gives `münchen.de` in punycode, and `path_encoding = "decode"` leaves `%2F`, `%25` and `%20` escaped (#67).
* With rurl 4.0.0, `scheme_relative_handling = "keep"` leaves `//example.com/a` and `url_standard = "rfc3986"` leaves URLs outside ASCII as written. `www_handling = "strip"` keeps `www.gov.uk` and turns `www.www.example.com` into `example.com` (#67).
* A redirect or canonical for `/?utm_source=mail` no longer counts for `/` when the crawl shows how `/` itself answers. Such live pages left the results, and their targets got the score (#80).

## New features

* New guide `vignette("csv-crawl")`: score a crawl from plain CSV files with redirects, regions and backlinks (#54).
* `audit_content_links()` lists the pages that no link in the page content reaches, such as those linked only from a menu. With `start`, it follows content links from there (#18).
* `auto_grid()` sweeps settings objects such as `fold_rules()` and `link_weights()`. Pass a named list, and its names go into the model IDs (#54).
* A preset can now set `algo`, `eps` and `niter`, which are named arguments of `pagerank()` (#54).
* `cheirank()` measures global outflow centrality and returns the same scores as `pagerank(reverse = TRUE)` in the `pagerank` column (#17).
* `simulate_changes()` and `simulate_changes_screaming_frog()` accept `remove_redirects` to drop baseline redirects by source while keeping the pages and their links (#27).
* `reasonable_surfer()` fits link choices including exits with configurable ridge regularization. `model_link_weights()` turns the coefficients into outgoing weights for each source (#6).
* `validate_link_model()` checks such a click model on impressions you hold out, by time or by template: log loss, calibration and features, with bootstrap intervals. See `vignette("link-model-check")` (#12).
* `analyze_pagerank_grid()` takes a `reference` model and then adds rank correlation, mean score difference and top-page overlap with it for every model (#12).
* `compute_exit_pagerank()` models the probability of leaving each page and uses entrance counts to distribute new visits (#13).
* `compute_browserank()` estimates the share of browsing time on each page from weighted transitions, exit probabilities and mean time per visit (#14).
* `choice_sets()` keeps all displayed links, checks their count per impression and marks the selected link or exit, including impressions without clicks (#5).
* New `pagerankr_cli()` and an installed `pagerankr` script score an edge-list CSV (`pagerankr score`) or compare two score files (`pagerankr compare`) without an interactive R session (`PAGE-nsdtszsj`).
* A message counts the pages that canonicals rename to URLs outside the link graph, such as an uncrawled host. `fold_rules(out_of_scope = "keep")` keeps the crawled URLs (#53).
* With `prior_df` and no `uniform_share` in `prior_rules()`, a message counts the pages that get no starting share and score only what other pages pass to them (#53).
* `topic_sensitive_pagerank()` counts the seeds of each topic that are not in the link graph, in one message. `prior_rules(verbose = FALSE)` turns it off (#42).

## Bug fixes

* A page called `"NA"` gets the same scores, prior weight, audits and reports as under any other name, on every supported version of R (#96).

* Redirect and canonical audits count only named link endpoints when checking for orphaned rules (#94).

* Only crawl rows with a page name set the page state and affect how it passes on PageRank (#93).

* For Screaming Frog data frames, use UTF-8 for unmarked text. The reader also accepts text marked as Latin-1 (#91).

* On R 4.1.0, weight reports, cluster checks and fold signals distinguish missing values from the text `"NA"` alongside non-ASCII names (#90).

* To join scores to crawl data, clean both sets of addresses with the same options. Use the original addresses for robots.txt checks (#85).

* `drop_isolates_flag = TRUE` also drops isolated noindex and dead pages. Set it to `FALSE` to keep known isolates under host and domain filters (#84).
* `pagerank_grid()` requires distinct model names. `auto_grid()` keeps an explicit `NULL` as one choice (#84).
* `smooth_transitions()` requires finite nonnegative counts. The minimum weight for min-max scaling must be between zero and one (#84).
* `sf_read_input()` includes the required columns when you select additional fields (#84).
* Mixed redirect and canonical loops show each step. The lenient rule leaves loop members in place, and conflict checks compare final destinations (#84).

* `out_of_scope = "leak"` in `fold_rules()` now leaks each link into a page that redirects out of the crawl, and `"keep"`, as in `preset = "raw"`, follows redirects between crawled pages (#74).
* With `clean_urls = FALSE`, a blank cell in links, redirects or canonicals is now a missing one. It counted as a page without a name, which took a share of the score (#75).
* A CSV file that can't be read whole now stops with the line at fault: text that isn't UTF-8, a stray quotation mark, a row too long or short. Rows went missing (#75).
* `simulate_changes()` now models the removal of a page with a canonical or redirect, and warns about links it can't add or find. Those changes did nothing, without a word (#77).
* In `simulate_changes()`, `node_status` is `"gone"` for a page that only the baseline has, such as a retired one. It was `"normal"` (#77).
* `export_graph()` keeps missing values missing in every format, writes UTF-8 in any locale, and names the pages in Pajek files. DOT files hold full scores, `node_attrs` and `edge_attrs` (#82).
* `export_graph()` stops when `node_attrs` or `edge_attrs` names a column that isn't there. It was left out without a word (#82).
* `export_graph()` leaves out links with a missing end instead of stopping, and returns the paths of both files for `"edgelist"` (#82).
* The PageRank Explorer opens its score table with rank 1, keeps your data when an upload can't be read, and applies the Layout choice to the interactive graph (#82).
* The Screaming Frog import now reads status codes such as `200.0`. It ignored them, so redirects and dead pages were lost (#79).
* The Screaming Frog import warns about cells of `Status Code` and `Follow` that it can't read, such as `FALSCH`, and `print()` counts them. Such nofollow links counted as followed (#79).
* Screaming Frog imports hold the text of the Segments columns instead of `NA`, and an export without links or rows no longer stops with an R error (#79).
* `sf_container_from_path()` and `sf_region_from_path()` now understand a class name with a bracket or a slash, which gave a wrong container or region (#79).
* A missing or negative weight now stops `pagerank()` under every `duplicate_edge_policy`. It counted as 0 under `"count_instances"`, and a duplicate link could hide it under `"collapse"` (#76).
* Weights and counts of the class `integer64`, as from `data.table` or `bigrquery`, now score like other numbers. They gave `NaN`. `aggregate_edges()` keeps dates (#76).
* Weights are checked per page that the walk leaves, so also in `cheirank()`. `weight_expected_total` no longer stops on the links that `pagerank()` adds for noindex pages (#76).
* A page that only `prior_df` names is now dead or noindex like any other page. A backlink target that answers 404 took a share of the score (#81).
* When every page is noindex, blocked or dead, the walk starts on those pages. A part of the start went to the sink, so scores came out too low (#81).
* The masses in the transition audit no longer depend on `vids`, and numbers in `vids` count pages only (#81).
* A prior or seeds that match no page now give a warning also with `verbose = FALSE` (#81).
* `ga4_entrance_teleport()`, `seed_prior()`, `trustrank()` and the topic functions stop at a count or weight they can't read, such as `"12,400"`. It was dropped. Factors are read by their labels (#78).
* `ga4_page_transitions()` stops when a session's timestamps are missing or can't be read. It made up an order. Numbers stored as text now sort as numbers (#78).
* `ga4_page_transitions()` warns with the number of page views it leaves out because they have no user or session ID. A blank ID now counts as missing (#78).
* `pagerank()` could run forever on sites from about 160,000 pages, or 1,400 with `damping = 0.99`, ignoring Ctrl-C. The new default `algo = "auto"` never does; `"prpack"` still can (#73).
* A `redirects_df` without its two named columns now stops `pagerank()`, `hits()`, `salsa()`, `resolve_links()` and `build_fold_map()`, naming the columns found. The redirects were ignored without a word (#52).
* `pagerank()` now warns, with row counts, about regions in `placement_col` other than the five known ones, when `link_weights()` reads that column (#52).
* A text `nofollow_col` now stops with an error that asks for TRUE/FALSE or 0/1 (#52).
* `pagerank_screaming_frog()` and `simulate_changes_screaming_frog()` now apply every setting of a `preset`. `preset = "content"` returned the plain ranking there (#49).
* When several links join two pages, row order no longer decides the score. `duplicate_edge_policy = "collapse"` counts the strongest link: followed before nofollow, then the highest weight (#50).
* With `duplicate_edge_policy = "count_instances"`, a nofollow link no longer costs the followed links between the same two pages their share (#50).
* `pagerank()` and the Screaming Frog functions now match noindex and robots.txt rows spelled differently from their page, such as `/x#top`. A page's own row outranks other spellings (#36).
* With `position_col` in `link_weights()`, `pagerank()` now ranks the links of `/x` and `/x?utm_source=a` separately, as crawled. It pooled them into one list, which gave wrong weights (#41).
* Region weights above 1 in `link_weights()` now also count with `container_col`, which cut them down to 1. Only template links get the smaller of the two weights (#62).
* `simulate_changes()` and `pagerank_grid()` now use the `redirects_df` of a `preset` in every model. The baseline and the grid ignored it, so an empty change could show differences (#54).
* `NULL` in a model of `pagerank_grid()` now turns off what a `preset` sets, such as its `prior_df`. The model was scored with it (#54).
* `auto_grid()` and `pagerank_grid()` stop on an argument given twice, and a grid model on a value without a name. They were ignored without a word (#54).
* The PageRank Explorer draws its graph, hidden so far with visNetwork installed, with each page's score instead of 0. Its downloads hold the scored pages, and the edge list download works (#37).
* `export_graph()` now warns when linked URLs have no score instead of writing 0 without a word. Pass the links through `resolve_links()` first, as its help shows (#37).
* The Redirect Audit tab of the PageRank Explorer now works when the link columns have other names than `from` and `to` (#59).
* `audit_redirects()`, `audit_canonicals()` and `audit_fold()` stop when `edge_list_df` lacks its two link columns. They listed redirects as orphaned that links did use (#59).
* `audit_redirects()`, `audit_canonicals()` and `audit_fold()` no longer report one orphaned rule, a row of `NA`, when links use every rule (#61).
* `audit_fold()` reports every problem that stops scoring. Unresolved chains have `NA` destinations and lengths. With no conflicts, `conflicts` is an empty table (#43).
* With `protocol_handling` or `www_handling = "strip"`, host and domain filters no longer drop pages when redirects and canonicals meet on the way of a fold (#43).
* `simulate_changes()` no longer warns of a missing node for a page that is in the graph but hidden by `vids` (#43).
* When every link is retired, `simulate_changes()` no longer stops on an added link with `position_col` in `link_weights()`, and its audit counts no link that does not exist (#64).
* Pages with equal scores now share a rank, and topic, sweep and command-line tables sort them by name. Rounding noise made ranks and `compare_pagerank()`'s `spearman_rho` depend on the processor (#65).
* Sorting by name gives the same order in any language, capitals first, in every table. `compare_pagerank()` and `simulate_changes()` sort equal changes by name, where rounding noise decided (#70).
* `topic_sensitive_pagerank()`, and `damping_sensitivity()` with redirects or canonicals, are several times faster: runs with the same graph prepare it once (#45).
* The transition audit's `n_edges` and `coverage` count only scored links between pages. Noindex, blocked or dead pages no longer lower `coverage`, but `n_edges` can fall and `n_rows_collapsed` rise (#63).
* `keep_domains` and `exclude_domains` now cover hosts with an underscore, such as `my_site.example.com`. A filter for `example.com` missed them without a word (#58).
* `algo = "arpack"`, `eps` and `niter` now stop with an error when the ARPACK solver fails, as on some very small graphs. Scores around 1e15 came back without a word (#56).
* Bare hosts and scheme-relative links retain their HTTP graph keys across rurl versions. Domain and host filters respect the same URL cleaning settings.
* `pagerank()` now matches HTTP statuses from `status_df` and Screaming Frog using the same URL cleaning settings as the graph edges (#21).
* `simulate_changes()` and `simulate_changes_screaming_frog()` warn when a removal or redirect source matches no node under the chosen URL cleaning settings (#23).
* With `out_of_scope = "leak"` in `fold_rules()`, `pagerank()` now routes reverse walks entering an out-of-scope fold to the leak sink and validates outgoing weights in walk direction (#19).
* `pagerank_grid()` fills absent columns with `NA`, reserves `model_id` for labels and requires a common score column and consistent column types across models (#28).
* Case-insensitive matching of Screaming Frog headers, XPath regions, placement labels and hosts no longer depends on the locale (`PAGE-vzetnwuu`).
* Help pages render their Markdown formatting instead of showing it as literal text (`PAGE-iyfuhqyz`).
* `salsa()` and `compute_salsa()` now weight scores by components of the bipartite hub/authority graph, not weakly connected components, which gave wrong scores when one split (`PAGE-bboqnfll`).
* The PageRank convergence check no longer reports converged results as failed under `directed`, `vids`, `weights` or `personalized` in `...`, abbreviated or not; `personalized` there no longer gives an empty result (`PAGE-toknegdm`).
* `simulate_changes()` matches changeset URLs on cleaned node keys, so a removal, redirect or link spelled differently no longer does nothing; a redirect onto its own node warns (`PAGE-dzqelsjv`).
* `simulate_changes()` rejects conflicting targets for the same cleaned redirect source and reports equivalent redirects only once (#22).
* `simulate_changes()` reports each unknown target node once in warnings, errors and the manifest, using its first spelling (#24).
* With `remove_urls`, `simulate_changes()` now accepts the same unambiguous abbreviations for status arguments as `pagerank()` (#25).
* `compare_pagerank()` errors on a duplicate node instead of multiplying rows, and gives a `NA` score a `NA` rank without counting its node as gained or lost (`PAGE-dzqelsjv`).
* `topic_sensitive_pagerank()` warns, naming the topic, when a topic's seeds match no vertex; such a topic scored as uniform PageRank without notice (`PAGE-sxggigma`).
* `topic_sensitive_pagerank()` now rejects negative seed weights and names the affected topic (#20).
* `topic_sensitive_pagerank()` scores each topic once. With a `uniform_share`, it scored a topic without usable seeds twice to find out (#42).
* Scoring with a `weight_col` is much faster on graphs with many pages. `validate_edge_weights()`, which took most of the time, returns the same report (#32).
* `pagerank()` with several domain or host filters is much faster: the check for values that redirects or canonicals moved away reads each page once (#38).
* `pagerank()` with `indexability_df` is much faster when many canonicals or redirects point to URLs that were not crawled (#33).

# pagerankr 0.1.1

* pagerankr is on CRAN: install it with `install.packages("pagerankr")` (`PAGE-gwgjmtmw`).
* Works with rurl 3.1.0, whose `path_normalisation` alias tripped a canonicalization guard; node keys are unchanged (`PAGE-lgsbjjuf`).
* `analyse_pagerank_grid()` and `sf_normalise_position()` are exported as British-spelling aliases of `analyze_pagerank_grid()` and `sf_normalize_position()` (`SEOR-qwomlgjd`).
* Help pages, and the message `compute_pagerank()` prints when switching to ARPACK, use US spellings (`SEOR-kfiqpymb`).
* The documentation site moves to <https://bart-turczynski.gitlab.io/pagerankr/>; the old Pages domain will stop resolving once turned off (`SEOR-vujgdjfv`).

# pagerankr 0.1.0

* pagerankr is hosted on GitLab: install it with `devtools::install_gitlab("bart-turczynski/pagerankr")`; bug reports go to the GitLab tracker, security reports by email (see `SECURITY.md`).
* `rurl` is required at >= 3.0.1 and installs from CRAN; the `Remotes:` field is gone (`PAGE-tsbkxhoz`).
* **Breaking:** `canonical_profile()` pins `url_standard = "whatwg"` and `path_encoding = "keep"`, re-keying nodes: `%2F` no longer folds to `/`, and `/a%7Eb` and `/a~b` are distinct.
* Paths with a tab or newline, URLs with surrounding whitespace, and literal spaces now parse and key normally instead of becoming raw-token nodes.
* `rurl_params` can no longer override `case_handling` or `path_normalization`, which are now node identity.
* **Breaking:** `canonical_profile()` keeps non-default ports and contentful query parameters as distinct nodes and folds IDN hosts to punycode (`rurl_params = list(host_encoding = "keep")` restores the split); tracking parameters are still dropped.
* `canonical_profile()` pins `credential_handling = "strip"`, so a credentialed URL still yields a node key; no keys change.
* `clean_url_columns()` keeps tokens `rurl` cannot parse, such as bare labels, as opaque nodes instead of `NA`.
* `pagerank()` and `compute_pagerank()` reject a fractional `niter`, a non-finite `eps`, and a typed-missing or infinite `damping` with a named error.
* `pagerank()` and `compute_pagerank()` gain `algo`, `eps` and `niter`; results carry a `"convergence"` attribute with the solver, iterations and an L1 residual.
* **Breaking:** noindex, robots-blocked and 4xx/5xx pages collect PageRank but pass none, routing to a shared waste sink; any graph containing them scores differently (`PAGE-qzskzcfd`).
* `pagerank()` gains `prior_exclude_waste` (default `TRUE`), keeping that class out of the teleport vector; `FALSE` restores uniform teleport, matching `igraph::page_rank()`.
* `pagerank()` gains `status_df`, marking pages that returned 4xx or 5xx as response-dead; `pagerank_screaming_frog()` feeds it from the crawl.
* **Breaking:** `robots_blocked_action` takes `"show"` or `"vanish"`; the self-looping `"trap"` is gone.
* A noindex page always routes to the waste sink; `nofollow_action` now governs only `rel=nofollow` edges.
* With `indexability_df` or `status_df`, `pagerank()` returns `page_state` (`"live"`, `"noindex"`, `"robots_blocked"`, `"response_dead"`) and `wasted_mass`, each page's share of the sink.
* **Breaking:** `simulate_changes()` replaces `add_redirects_df` with `redirect_urls_df`, which retires a page behind a redirect: the target inherits its inbound authority, never its outlinks.
* `simulate_changes()` gains `remove_urls`, modeling URLs that return 404, and `on_unknown_target` for targets not yet in the graph.
* `simulate_changes()` output gains a `node_status` column and `proposed` and `manifest` attributes.
* New `simulate_changes_screaming_frog()` applies the same what-ifs to a `screaming_frog_bundle()`.
* `pagerank()` gains `placement_col`, `accepted_placements` and `placement_weights`, so any crawler that reports link regions can filter or weight edges by region.
* `pagerank()` gains `position_col`, `position_transform` and `position_floor` to weight links by reading order within a page; off unless `position_col` is supplied.
* `pagerank()` gains `container_col`, `boilerplate_threshold`, `min_container_pages` and `boilerplate_weight` to discount repetitive template links in the main content.
* Placement and boilerplate discounts do not multiply: the strongest applicable discount wins.
* The synthetic weight column is renamed from `.__pr_placement_weight__` to `.__pr_edge_weight__`, as shown in the transition audit's `config$weight_col`.
* New `preset` argument on `pagerank()` and new `pr_preset()` bundle arguments into named views; an explicit argument wins over the preset, also through wrappers.
* Presets `"raw"`, `"declared"`, `"reversed"` and `"content"` ship; `"content"` weights links in site chrome at a tenth of in-content links.
* The transition audit records the preset in `config$preset`, and an error about placement arguments names the preset that set them.
* New vignettes: `vignette("presets")`, `vignette("boilerplate")`, `vignette("case-study")`, `vignette("trustrank")` and `vignette("topic_feeder_pagerank")`.
* A two-crawl Screaming Frog fixture of one site, before and after an internal-linking change, ships in `inst/extdata/`.
* **Breaking:** the six exported `.sf_*` helpers lose their leading dot (`sf_contract()`, `sf_read_input()` and others) and are now documented.
* **Breaking:** `resolve_urls()` is renamed `resolve_redirect_urls()`.
* **Breaking:** the placement `"sidebar"` is renamed `"aside"` in `sf_normalize_position()`, `accepted_placements` and `placement_weights`.
* New `sf_region_from_path()` derives Screaming Frog placement from the DOM path, so footer and header navigation no longer read as `nav`.
* New `sf_container_from_path()` derives a link's component from its `Link Path`; `screaming_frog_links()` adds `container` and `position_index` columns.
* `pagerank_screaming_frog()` gains `preset`, `apply_canonicals` and `apply_redirects`; `preset = "raw"` switches off the bundle's canonical, redirect and indexability tables.
* In the `screaming_frog_import` attribute, `scoring$scored_edge_rows` is renamed `scoring$edge_rows_to_pagerank` and `scoring$effective_weight_col` is dropped.
* `screaming_frog_bundle()` counts off-domain canonicals in `counts$canonicals_off_domain`.
* With `indexability_df` supplied, `pagerank()` warns when a canonical or redirect folds a crawled page onto an uncrawled URL that is also linked, listing them in the audit's `fold$collisions`.
* `pagerank()` warns when a domain or host filter value matched the input but was folded away before filtering.
* `pagerank()` gains `out_of_scope_fold` (`"relabel"`, `"keep"` or `"leak"`) for canonicals and redirects that point outside the crawl.
* `pagerank()` gains `duplicate_edge_policy`: `"collapse"` (the default, unchanged), `"aggregate"` or `"count_instances"`.
* `pagerank()` results carry a `transition_audit` attribute recording counts, dropped data, mass and configuration, with a `print()` method.
* New `topic_sensitive_pagerank()` computes per-topic PageRank for caller-supplied seed clusters, plus a blended score (Haveliwala 2002).
* New `topic_feeder_pagerank()` finds the pages that feed a cluster by running seeded PageRank on the reversed graph.
* New `trustrank()` and `seed_prior()` compute seed-biased, TrustRank-style PageRank (Gyöngyi, Garcia-Molina & Pedersen 2004).
* New `hits()` and `compute_hits()` compute Kleinberg's HITS hub and authority scores over the same link graph as `pagerank()`.
* New `salsa()` and `compute_salsa()` compute SALSA hub and authority scores (Lempel & Moran 2001) over the same link graph as `pagerank()`.
* New `smooth_transitions()` shrinks sparse empirical transition shares toward the crawl's link structure, so no crawled link gets zero probability.
* New `screaming_frog_internal()` imports Internal: All exports into node, redirect, canonical and indexability tables.
* New `screaming_frog_links()` imports All Inlinks and All Outlinks exports into raw observations and Hyperlink-only graph edges.
* New `screaming_frog_bundle()` combines those imports into one crawl object, and new `pagerank_screaming_frog()` scores it through `pagerank()`.
* New `resolve_canonicals()`, `resolve_canonical_urls()` and `resolve_folded_urls()` resolve rel=canonical and composed redirect and canonical folds.
* New `aggregate_edges()` aggregates edges after folding with per-column rules.
* New `transform_edge_weights()` turns per-source weights into a `transition_probability` that sums to 1 within each source.
* New `ga4_page_transitions()` counts consecutive page-view transitions from a GA4 BigQuery export.
* New `ga4_entrance_teleport()` builds a teleport vector from GA4 entrance counts.
