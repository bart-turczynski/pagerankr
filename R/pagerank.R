#' @title Master PageRank Calculation Wrapper
#' @description Orchestrates the complete PageRank calculation workflow,
#' including URL cleaning, redirect resolution, edge deduplication,
#' indexability handling, nofollow handling, isolate handling, and
#' PageRank computation.
#'
#' `vignette("csv-crawl")` walks through a call for a crawl in CSV files, with
#' redirects, regions and backlinks. For Screaming Frog exports see
#' [pagerank_screaming_frog()].
#'
#' With the default cleaning, `node_name` holds cleaned addresses. To join
#' scores to a crawl, first use `clean_url_columns(crawl, "url")` with the
#' same cleaning options, then match `url` to `node_name`. A query such as
#' `?print` may appear as `?print=`. Check robots.txt against the original
#' request address, since the spelling can affect the rule that matches.
#' @name pagerank
#'
#' @param edge_list_df A data frame with one row per link, from the page in
#'   column `from` to the page in column `to`. Edges are expected to be
#'   page-to-page
#'   hyperlinks: `pagerank()` is graph-agnostic and treats every endpoint as a
#'   node, so resource links (images, CSS, JS, and other non-HTML references)
#'   must be filtered upstream or they collect authority as ordinary vertices.
#'   `pagerank_screaming_frog()` does this at the crawl boundary via
#'   [sf_graph_eligible()] (`Hyperlink` only); a hand-built or non-SF edge list
#'   should apply the same hyperlink-only filter before scoring.
#' @param redirects_df An optional data frame of redirects, with the columns
#'   `from` and `to`. `NULL` (default) or no rows means no redirects.
#' @param clean_urls Logical, whether to clean the URLs of every table given.
#'   Default `TRUE`. To clean only some of the links, redirects and canonicals,
#'   set it to `FALSE` and run [clean_url_columns()] on those, with the same
#'   `rurl_params`. A table with a `url` column then needs one row per page,
#'   named as in the links.
#' @param rurl_params A list of parameters to pass to `rurl::get_clean_url()`.
#'   Defaults to an empty list. `protocol_handling` defaults to `"keep"` and
#'   `case_handling` to `"lower_host"` for cross-project canonicalization
#'   consistency. `host_encoding` defaults to `"idna"`, which folds the two
#'   spellings of an internationalized (IDN) host; for `"keep"` see
#'   [canonical_profile()]. Whatever value you set is also passed to the
#'   domain-filtering step so its comparisons stay consistent with the cleaned
#'   node keys. (Registrable-domain matching is encoding-independent, so this
#'   only matters if host-level filtering is involved.)
#' @param self_loops A character string specifying how to handle self-loops.
#'   Either "drop" (default) or "keep".
#' @param drop_isolates_flag Logical, whether to drop isolated nodes before
#'   PageRank computation. Defaults to TRUE.
#' @param reverse Logical. If `TRUE`, compute [cheirank()] on the reversed
#'   link graph. Default `FALSE`. See the "CheiRank" section in Details for
#'   what it measures and which other arguments are compatible.
#' @param damping The PageRank damping factor \eqn{\alpha} (the random surfer's
#'   continue probability; the teleport probability is \eqn{1 - \alpha}). A
#'   single number in `[0, 1]`, default `0.85` — the field convention from Brin
#'   & Page. `1` needs `algo = "arpack"`. Forwarded to [compute_pagerank()] and
#'   on to `igraph::page_rank()`.
#'   Higher values weight the link structure more heavily but converge more
#'   slowly: a power-iteration solve needs roughly
#'   \eqn{\log_{10}(\tau) / \log_{10}(\alpha)} iterations to reach residual
#'   \eqn{\tau}, so pushing \eqn{\alpha} toward 1 sharply raises the iteration
#'   count (raise `niter` accordingly when using the ARPACK solver). See the
#'   "Damping factor" section in Details for guidance on choosing it, and
#'   [damping_sensitivity()] to sweep a range of values.
#' @param weight_col Optional name of a numeric column in `edge_list_df`
#'   containing edge weights. Higher weights make edges more likely to be
#'   followed. If `NULL` (default), all edges have equal weight.
#' @param link_weights Weights for links by the region of the page they sit in,
#'   by how often the template repeats them, and by their position on the page:
#'   the result of [link_weights()], such as
#'   `link_weights(placement_col = "region", placement_weights = c(nav = 0.1))`.
#'   `NULL` (default) names no setting, so all links weigh the same unless
#'   `preset` says otherwise. Weights from it can't be combined with
#'   `weight_col`.
#' @param duplicate_edge_policy How repeated `from -> to` rows are represented
#'   after URL cleaning, redirect/canonical folding, and domain filtering. One
#'   of:
#'   \describe{
#'     \item{`"collapse"`}{(default) Destination-level surfer: one edge per
#'       pair, the common binary PageRank convention. The strongest link
#'       stands for the pair: a followed link before a nofollow one, then the
#'       link with the highest weight, from `weight_col` or `link_weights`. A
#'       missing weight ranks last.}
#'     \item{`"count_instances"`}{Link-slot / edge-level surfer: repeated
#'       rows increase transition probability. Without weights, a pair counts
#'       as many times as it has links. With weights, the weights of its links
#'       are added up. Only the nofollow links of a pair lose their share; its
#'       followed links still count.}
#'   }
#'   The order of the rows never matters.
#' @param nofollow_col Optional name of a logical or 0/1 column in
#'   `edge_list_df` indicating nofollow edges. A missing value means followed;
#'   a text column is an error. If `NULL` (default), no nofollow handling is
#'   performed.
#' @param nofollow_action How to handle nofollow edges when `nofollow_col` is
#'   provided. One of:
#'   \describe{
#'     \item{`"evaporate"`}{(default) Nofollow links remain outgoing slots:
#'       they consume their weighted share of the source node's outgoing PR
#'       budget but pass nothing to their targets. Implemented via a sink node
#'       that absorbs the unpropagated PR.}
#'     \item{`"drop"`}{Remove nofollow edges before allocating the outgoing
#'       budget. They consume no slots, so followed edges divide the full
#'       budget among themselves.}
#'     \item{`"keep"`}{Retain and follow these edges normally, so their targets
#'       receive their allocated shares.}
#'   }
#' @param indexability_df Optional data frame mapping URLs to their indexability
#'   status (e.g., from an SEO crawl export), with the columns `url` and
#'   `indexability_status`. Statuses are comma-separated strings. Recognized are
#'   `"Blocked by robots.txt"` and `"noindex"` (the latter in any case). See
#'   Details.
#' @param status_df Optional data frame mapping URLs to their HTTP response
#'   status code (e.g., from an SEO crawl export), with the columns `url` and
#'   `status_code`. Codes are integers or text that reads as one. Codes in
#'   `400:599` mark a page response-dead, which would otherwise be scored as an
#'   ordinary live vertex. See the "HTTP response status" section in Details.
#' @param robots_blocked_action How to present robots.txt-blocked pages in
#'   results. Both values route the page's throughput to the shared waste sink
#'   (no self-loop); they differ only in whether the page itself is shown. One
#'   of:
#'   \describe{
#'     \item{`"show"`}{(default) Blocked pages appear in results showing the
#'       authority they collect, useful for seeing wasted PageRank. What they
#'       would pass on evaporates to the sink.}
#'     \item{`"vanish"`}{Blocked pages are removed from results; their own
#'       stationary mass is booked as hidden (their throughput still evaporates
#'       to the sink).}
#'   }
#' @param canonicals_df An optional data frame of declared `rel=canonical`
#'   links, with the columns `from` (a page) and `to` (the canonical it
#'   declares).
#'   Default `NULL` (opt-in; the default preserves current behavior).
#'   Canonicals are a **distinct, advisory** signal from enforced 3xx
#'   `redirects_df`: they are tracked separately and audited via
#'   [audit_canonicals()] / [audit_fold()], then folded into the same composed
#'   map as redirects (see [build_fold_map()]). Self-canonicals drop as no-ops.
#' @param fold_rules What to do when redirects or canonicals are not clear, such
#'   as a page with two targets or a loop. `"strict"` (default) stops with an
#'   error. `"lenient"` takes the first target and skips loops. For single
#'   rules, and for pages whose target was not crawled, use [fold_rules()].
#' @param keep_domains Optional character vector of domains to keep, such as
#'   `"example.com"`, which covers the domain and every subdomain. Only links
#'   with both endpoints on a kept domain or host stay. Useful for restricting
#'   to internal links. Default `NULL` (no filter). A value that cannot be used,
#'   such as `"*.example.com"` or `"www.example.com"`, is an error. See the
#'   "Domains and hosts" section of [filter_links_by_domain()] for the rules
#'   and examples.
#'
#'   **Ordering:** filtering runs *after* redirect/canonical folding, so it
#'   scopes the post-fold (canonical) namespace, not the crawled input. If an
#'   out-of-scope canonical/redirect rewrites the crawled domain onto a
#'   different one, filtering on the crawled domain matches nothing (an empty
#'   graph). To scope the INPUT you crawled, run [filter_links_by_domain()] on
#'   the edge list *before* calling `pagerank()`.
#' @param exclude_domains Optional character vector of domains to exclude, each
#'   with every subdomain. Links with either endpoint on one of them are
#'   removed, whatever is kept. Like `keep_domains`, this filters the post-fold
#'   namespace (see the ordering note above). Default `NULL` (no exclusion).
#' @param keep_hosts Optional character vector of hosts to keep, each exactly
#'   one host, such as `"www.example.com"`. Kept hosts and kept domains add up.
#'   Hosts are matched under the same canonicalization profile as cleaning, so
#'   IDN folding (`host_encoding` in `rurl_params`) applies consistently.
#'   Default `NULL`.
#' @param exclude_hosts Optional character vector of hosts to exclude, each
#'   exactly one host. Links with either endpoint on one of them are removed,
#'   whatever is kept. Default `NULL`.
#' @param prior_df Optional authority of each page from outside the site, for
#'   TIPR (authority-weighted teleport): a data frame with the column `url` and
#'   a numeric column `weight`, such as the number of referring domains. A
#'   random visitor then starts on pages in proportion to it, and not on every
#'   page alike. The URLs are cleaned and folded like the links, and the weights
#'   of URLs that become one page are summed, so use counts and no ratings; see
#'   [prior_rules()]. Default `NULL`.
#' @param prior_rules How to read `prior_df`: how to scale the weights, what
#'   part of the starts to spread evenly, which column holds the weights, and
#'   whether noindex, blocked and dead pages can be a start. The result of
#'   [prior_rules()], such as `prior_rules(transform = "log")`. `NULL` (default)
#'   names no rule, so the weights count as they are unless `preset` says
#'   otherwise.
#' @param algo The solver. `"auto"` (default) takes the one that suits the size
#'   of the graph and the damping. Naming `"prpack"` is a risk on a large
#'   graph: it can run forever, and you can't interrupt it. See the "Convergence
#'   controls" section below.
#' @param eps,niter Tolerance and largest number of iterations of the ARPACK
#'   solver. Naming either one, here or in a preset, switches to that solver
#'   whatever `algo` says. Default `NULL`.
#' @param ... Further arguments of [compute_pagerank()], such as
#'   `weight_validation`, and of `igraph::page_rank()`, such as `vids`. A name
#'   none of these functions takes is an error.
#' @param preset Optional named argument bundle describing a common view of
#'   the graph: a preset name (`"raw"` or `"content"`), a [pr_preset()]
#'   result, or `NULL` (default, no preset). Preset values are applied only to
#'   arguments and settings you did not name yourself, so precedence is
#'   **explicit argument > preset > base default**. Must be named in full (it
#'   sits after `...`).
#'   See [pr_preset()] for the exact expansion of each preset.
#'
#' @details
#' ## Damping factor
#'
#' The `damping` factor \eqn{\alpha} is the probability that the random surfer
#' follows a link rather than teleporting; the remaining \eqn{1 - \alpha} is
#' spread over the teleport vector (uniform, or the supplied TIPR `prior_df`).
#'
#' The default `0.85` is the original Brin & Page value and remains the field
#' convention, but it is *eminently empirical* — Boldi, Santini & Vigna
#' (\emph{PageRank as a Function of the Damping Factor}, WWW 2005) show it has
#' no analytical claim to being uniquely correct. A common misconception is that
#' values close to 1 yield "more accurate" rankings by trusting the link graph
#' more; for real-world graphs they instead make the ranking dominated by the
#' graph's largest near-cyclic component and, in the limit \eqn{\alpha \to 1},
#' degenerate rather than converge to a more meaningful order.
#'
#' Raising \eqn{\alpha} also degrades convergence sharply. A power-iteration
#' solve needs about \eqn{\log_{10}(\tau) / \log_{10}(\alpha)} iterations to
#' reach residual \eqn{\tau} (Langville & Meyer, \emph{Deeper Inside PageRank},
#' Internet Mathematics 2004). At \eqn{\tau = 10^{-8}}: \eqn{\alpha = 0.85}
#' needs ~114 iterations, \eqn{\alpha = 0.95} ~362, and \eqn{\alpha = 0.99}
#' ~1,833 — so a high damping factor is both slower and rarely better. When you
#' do raise it on the ARPACK solver, raise `niter` to match (see "Convergence
#' controls" below).
#'
#' Both of those papers study the open web. Whether `0.85` is still the right
#' convention for a site-scale intranet graph is an open empirical question;
#' [damping_sensitivity()] sweeps a range of \eqn{\alpha} values so you can see
#' how much the ranking on *your* graph actually moves.
#'
#' ## Convergence controls
#'
#' `algo` selects the solver:
#' \describe{
#'   \item{`"auto"`}{(default) `"prpack"` where it is sure to finish, and
#'     `"arpack"` on larger graphs: above 9,000 pages at a damping of 0.85,
#'     1,000 at 0.95 and 160 at 0.98. Each answer of `"arpack"` is checked.
#'     Where it is not close enough, pagerankr goes on from there step by
#'     step, and the solver is reported as `"power"`. All scores together are
#'     off by 1e-10 at most, as with `"prpack"`. A graph that needs more than
#'     10,000 steps stops with an error.}
#'   \item{`"prpack"`}{igraph's fast solver. It has **no** tolerance or
#'     iteration cap to set, and reports no iteration count. **On a large graph
#'     it can run forever**, without a message, and Ctrl-C does not stop it.
#'     That was seen from 162,000 pages at a damping of 0.85, and from 1,400
#'     at 0.99.}
#'   \item{`"arpack"`}{An iterative eigensolver that honors `eps` (the L1
#'     tolerance) and `niter` (the maximum iterations), and reports how many
#'     iterations it used. When you name it and it finds no valid scores, which
#'     happens on some very small graphs and long chains of pages, the call
#'     stops with an error.}
#' }
#'
#' Modern `igraph` (2.x) removed the legacy `page_rank()` `eps` / `niter`
#' arguments; this package re-exposes them as friendly aliases for the ARPACK
#' `options$tol` / `options$maxiter` controls. Because the other solvers ignore
#' them, supplying either `eps` or `niter` transparently switches `algo` to
#' `"arpack"`. As a rule of thumb a power-iteration solve needs about
#' `log10(eps) / log10(damping)` iterations, so raise `niter` when you push
#' `damping` toward 1.
#'
#' Every non-empty result carries a `"convergence"` attribute (a
#' [pagerank_convergence] object) reporting the solver, iteration count (when
#' the solver exposes it), and the solver-independent post-hoc L1 residual
#' \eqn{\|G x - x\|_1} of the returned vector. Retrieve it with
#' `attr(result, "convergence")`.
#'
#' ## The waste class (noindex, robots-blocked, response-dead)
#'
#' `pagerankr` models one **"collects PageRank but cannot pass it"** class and
#' routes every member through a single shared **waste sink** with the same
#' mechanism: the member loses all of its outgoing edges and gains exactly one
#' edge to the sink, so it still absorbs the authority its inlinks send but
#' passes none of it back into the graph. The sink is an internal accounting
#' bucket (never a page, always stripped from the returned result); the mass it
#' collects is reported as **evaporated** mass in the transition audit. Removing
#' the old robots-blocked self-loop is deliberate: a self-loop is an absorbing
#' rank sink that compounds inbound authority every iteration (a measured 8.3×
#' inflation), whereas the waste sink lets authority flow in and stop.
#'
#' Members come from three signals:
#'
#' **noindex** (`indexability_df`): `pagerankr` models the ranked corpus as the
#' set of indexed documents, so a noindex page is outside it — it may receive
#' authority through inlinks but cannot redistribute it within the indexed
#' graph. This is a PageRank modeling choice; it does not assert that Google
#' defines noindex as a nofollow directive. noindex routing to the sink is
#' independent of `nofollow_action` (which governs only real `rel=nofollow`
#' edges): a noindex page always routes to the sink. noindex pages still appear
#' in results so their received authority remains auditable.
#'
#' **robots.txt-blocked** (`indexability_df`): Google cannot access the page
#' content, so there are no visible outgoing links. `robots_blocked_action`
#' controls only whether the page appears in results (`"show"`, the default) or
#' is removed with its own mass booked as hidden (`"vanish"`) — both route the
#' page's throughput to the sink.
#'
#' **Priority rule:** robots.txt always takes precedence over noindex. If a
#' page is both robots-blocked and noindex, it is treated as robots-blocked.
#'
#' **Which row counts:** URLs in `indexability_df` and `status_df` are cleaned
#' with the same settings as edge URLs, so several rows can name one page. The
#' page's own row decides: the one spelled exactly like its name in the result.
#' Cleaning rewrites some normal addresses, such as `/s?q=a+b`, so if no row
#' has the exact name, a row with the page's normal address and all its
#' parameters is its own. Other spellings, such as `/x?utm_source=a`, `/x#top`
#' or `https://EXAMPLE.com/x` for `/x`, count only when the page has no row of
#' its own. The same holds for the `from` column of `redirects_df` and
#' `canonicals_df`: a redirect recorded for `/x?utm_source=a` counts for `/x`
#' only when nothing shows how `/x` itself answers. A row of its own in either
#' table shows it, even one from the page to itself or without a target. So
#' does a link from the page, a status code outside 300 to 399, and an
#' indexability status that is blank, noindex or canonicalized. A redirect for
#' `https://EXAMPLE.com/x` does count, since that is the address of `/x`.
#'
#' If several status or indexability rows count, the worst one applies. An own
#' row with a blank indexability status keeps its page `live`; a row without a
#' status code is skipped. With `clean_urls = FALSE` only the exact spelling
#' matches.
#'
#' ## HTTP response status
#'
#' Rows of `status_df` are matched to pages as described above. Only surviving
#' vertices count. A redirect or canonical target does not inherit the
#' source's status.
#'
#' When `status_df` is provided, pages whose HTTP status code falls in
#' `400:599` are recognized as **response-dead**: at crawl time they returned
#' no content and expose no outgoing links, so they can collect authority
#' through their inlinks but cannot pass any of it on. They belong to the same
#' waste class as noindex pages and route to the same sink; because a dead page
#' typically has no outlinks, this ADDS the one edge to the sink that stops it
#' from dangling and recycling its inbound authority to every page via teleport.
#'
#' `pagerankr` does **not** split 4xx from 5xx. The crawl is a snapshot, and at
#' crawl time a transient `503` and a permanent `404` are indistinguishable:
#' both return no content and expose no links. Modeling one as recoverable
#' would require guessing about a future the crawl has no data on — the same
#' reason `pagerankr` folds a `302` exactly like a `301`. A caller who knows a
#' given `5xx` was a blip should re-crawl rather than have the tool assume
#' recovery on its behalf.
#'
#' `3xx` redirects are **not** part of this class; they are modeled through
#' `redirects_df`. Codes below `400` are live. A row whose status is missing or
#' cannot be parsed as an integer is skipped, and a page with no other row is
#' treated as live. Response-dead pages
#' that are present in the graph are counted in the returned `transition_audit`
#' (`config$has_status` and `n_status_dead`).
#'
#' ## CheiRank (`reverse = TRUE`)
#'
#' Standard PageRank measures **inflow** importance ("who points to me").
#' [cheirank()] measures **outflow centrality** by running PageRank on the
#' reversed link graph. This is the *reverse PageRank* of Bar-Yossef &
#' Mashiach (CIKM 2008). `cheirank(edges)` and
#' `pagerank(edges, reverse = TRUE)` return the same result.
#'
#' Supply links in their original direction. The walk follows them backward,
#' keeping each weight with its edge. You can still supply a teleport prior
#' with `prior_df`. For a walk seeded on a target cluster, see
#' [topic_feeder_pagerank()].
#'
#' **Direction-sensitive features are rejected under `reverse = TRUE`** because
#' their semantics do not transpose:
#' \describe{
#'   \item{`nofollow_action = "evaporate"`}{Errors when `nofollow_col` is set.
#'     The evaporation sink models
#'     a *source* wasting its outgoing budget; reversed, it would inject rank
#'     instead. Use `"drop"` — the correct treatment of a nofollowed link for
#'     outflow centrality, since it funnels no authority outward — or `"keep"`.}
#'   \item{`indexability_df`, `status_df`}{Nonempty tables cause an error.
#'     Routing a blocked or failed page's outgoing budget to a waste sink
#'     assumes a forward walk.}
#' }
#'
#' ## Duplicate edge policy
#'
#' The original PageRank papers define a page's vote as divided by its outgoing
#' link count but do not pin down how repeated hyperlinks from one source page
#' to the same target are represented. The standard textbook / binary
#' operationalization treats the outgoing set as a destination relation, so
#' multiple `A -> C` rows collapse to one destination edge. `pagerankr` keeps
#' that as the default (`duplicate_edge_policy = "collapse"`) for backward
#' compatibility and as the less spam-sensitive model.
#'
#' Weighted / multigraph PageRank is also valid when repeated link slots are
#' the intended unit. Use `duplicate_edge_policy = "count_instances"` for a
#' link-slot surfer: `A -> B, A -> C, A -> C` sends twice as much outgoing mass
#' to `C` as to `B`, equivalent to explicit weights `B = 1, C = 2` and to
#' igraph's treatment of parallel edges. It is also the choice for weights that
#' should add up, such as clicks counted per link.
#'
#' When the links of a pair differ, `"collapse"` keeps the strongest one: say a
#' page links to another from its menu and from its text, and content links
#' weigh more. Then the text link counts. A pair with a followed and a nofollow
#' link counts as followed. With `nofollow_action = "keep"` every link is
#' followed, so only the weight decides.
#'
#' ## Fold-then-filter ordering (domain / host scope)
#'
#' Redirect and canonical folding runs **before** the
#' `keep_domains` / `exclude_domains` / `keep_hosts` / `exclude_hosts`
#' filter. Folding can rewrite the node namespace: an out-of-scope canonical
#' (e.g. every `staging.example.dev` page declaring a `example.com` canonical)
#' relabels crawled nodes onto a domain you never crawled. Because the filter
#' then sees only the post-fold (canonical) namespace, filtering on the domain
#' you actually crawled matches nothing and returns an empty graph.
#'
#' `pagerank()` detects this specific case -- a filter value that classified
#' one or more crawled (pre-fold) nodes but no surviving post-fold node -- and
#' emits an actionable `warning()` naming the folded-away value(s) and pointing
#' at the out-of-scope fold as the cause. This is a diagnostic only; the
#' fold-then-filter order is unchanged.
#'
#' To scope the **input you crawled**, filter first: run
#' [filter_links_by_domain()] on the edge list (and, if used, the redirect /
#' canonical data frames) *before* calling `pagerank()`. To scope the folded
#' graph, filter on the post-fold (canonical) domain/host instead.
#'
#' @return A data frame with node names and their PageRank scores. When
#'   nofollow evaporation, the waste class (noindex / robots-blocked /
#'   response-dead), or `robots_blocked_action = "vanish"` is active, the
#'   returned scores may sum to less than 1. The difference is not
#'   undifferentiated "leakage": it is decomposed into **evaporated mass**
#'   (authority sent to the shared waste sink, i.e. what the class and every
#'   real nofollowed link passed on but could not deliver), **leaked mass**
#'   (authority sent to the leak sink under `out_of_scope = "leak"` in
#'   [fold_rules()]), and
#'   **hidden mass** (the own stationary mass of robots-blocked nodes removed
#'   from the results). The full breakdown — reported / evaporated (sink) /
#'   leaked / hidden / total (= 1) — is recorded in the `mass` field of the
#'   transition audit (see below).
#'
#'   When `indexability_df` or `status_df` is supplied, the result gains two
#'   per-URL waste-attribution columns, present only with those inputs
#'   (mirroring how `prior_weight` appears only with `prior_df`), so the result
#'   is otherwise unchanged:
#'   \describe{
#'     \item{`page_state`}{The page's health/indexability state: `"live"`,
#'       `"noindex"`, `"robots_blocked"`, or `"response_dead"` (robots-blocked
#'       > response-dead > noindex > live when a page carries more than one
#'       signal).}
#'     \item{`wasted_mass`}{The authority the page collected and black-holed —
#'       its share of the shared waste sink's stationary mass. A waste-class
#'       page routes its whole throughput to the absorbing sink, so this is
#'       `damping / (1 - damping)` times its own reported score: larger than,
#'       and distinct from, that score, which answers the "how much did this
#'       page amass and evaporate" question `page_state` only labels. It sums
#'       across the waste class to the evaporated mass reported in the
#'       transition audit (`mass$sink`). A `"live"` page routes nothing to the
#'       sink, so its `wasted_mass` is `0`.}
#'   }
#'   `page_state` is the page's *health* state; the `node_status` column
#'   returned by [simulate_changes()] is a distinct axis — a node's *role in a
#'   before/after comparison* (`normal` / `new-target` / `gone` /
#'   `removed-dead`) — not a second name for the same thing.
#'
#'   The data frame additionally carries a `"transition_audit"` attribute (a
#'   [transition_audit] object) recording how the transition graph was built:
#'   row/edge counts, behavioral-weight coverage, normalization totals, the
#'   page-mass decomposition (reported / evaporated / leaked / hidden / total),
#'   dropped
#'   data (rows lost to NA / dedup / self-loops, unmatched prior URLs), and the
#'   model configuration used. Retrieve it with
#'   `attr(result, "transition_audit")`.
#'
#'   The result additionally carries a `"convergence"` attribute (a
#'   [pagerank_convergence] object); see the "Convergence controls" section.
#' @export
#' @examples
#' # Basic example
#' edges <- data.frame(
#'   from = c("http://A.com/", "B", "C?q=1", "D"),
#'   to = c("B", "http://A.com", "D#frag", "D")
#' )
#' redirects <- data.frame(
#'   from = c("C?q=1", "B"),
#'   to = c("http://C_resolved.com", "A") # B redirects to A, C to C_resolved
#' )
#'
#' # Run full pipeline
#' pr_full <- pagerank(
#'   edges,
#'   redirects_df = redirects, self_loops = "drop", drop_isolates_flag = TRUE
#' )
#' print(pr_full)
#'
#' # Run without URL cleaning
#' # (warning expected if query params present)
#' pr_no_clean <- pagerank(edges, redirects_df = redirects, clean_urls = FALSE)
#' print(pr_no_clean)
#'
#' # Keep isolates
#' edges_isol <- rbind(edges, data.frame(from = "ISO", to = "LAND"))
#' pr_keep_isolates <- pagerank(edges_isol, drop_isolates_flag = FALSE)
#' print(pr_keep_isolates)
#'
#' # With nofollow edges (evaporate mode)
#' edges_nf <- data.frame(
#'   from = c("A", "A", "B"), to = c("B", "C", "A"),
#'   nofollow = c(FALSE, TRUE, FALSE)
#' )
#' pr_nf <- pagerank(edges_nf,
#'   nofollow_col = "nofollow",
#'   nofollow_action = "evaporate", clean_urls = FALSE
#' )
#' print(pr_nf)
#'
#' # CheiRank measures global outflow centrality.
#' pr_reverse <- cheirank(edges, redirects_df = redirects)
#' print(pr_reverse)
pagerank <- function(
  edge_list_df,
  redirects_df = NULL,
  canonicals_df = NULL,
  indexability_df = NULL,
  status_df = NULL,
  prior_df = NULL,
  clean_urls = TRUE,
  rurl_params = list(),
  fold_rules = "strict",
  keep_domains = NULL,
  exclude_domains = NULL,
  keep_hosts = NULL,
  exclude_hosts = NULL,
  self_loops = c("drop", "keep"),
  drop_isolates_flag = TRUE,
  reverse = FALSE,
  weight_col = NULL,
  link_weights = NULL,
  duplicate_edge_policy = c("collapse", "count_instances"),
  nofollow_col = NULL,
  nofollow_action = c("evaporate", "drop", "keep"),
  robots_blocked_action = c("show", "vanish"),
  prior_rules = NULL,
  damping = 0.85,
  algo = c("auto", "prpack", "arpack"),
  eps = NULL,
  niter = NULL,
  ...,
  preset = NULL
) {
  # A name no argument takes would fail in the solver, after all the work.
  .check_unknown_args(
    ...names(), c(.compute_pagerank_free_args, .igraph_pagerank_free_args),
    suggest = names(formals(pagerank))
  )

  # --- Preset expansion (before anything reads an argument) ---
  # Writes preset values into this frame for arguments the caller did not
  # name, so precedence stays explicit arg > preset > base default. See
  # .pr_apply_preset() in R/presets.R.
  .pr_apply_preset(preset, match.call(), environment())

  # --- Settle, prepare, score (R/pagerank_run.R) ---
  # Settle: match and validate every argument. Prepare: every crawl policy, in
  # order (R/pagerank_prepare.R). Score: solve the full graph, the synthetic
  # sinks included, then report (R/pagerank_score.R); `...` reaches
  # igraph::page_rank() unchanged.
  .run_pagerank(list(
    frame = environment(),
    score = function(prepared, algo) {
      .pagerank_score(prepared)(..., algo = algo, eps = eps, niter = niter)
    }
  ))
}
