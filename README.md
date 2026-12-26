
# pagerankr <img src="man/figures/logo.png" align="right" height="139" alt="hex logo, white on black" />

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/pagerankr)](https://CRAN.R-project.org/package=pagerankr)
[![CRAN
downloads](https://cranlogs.r-pkg.org/badges/pagerankr)](https://CRAN.R-project.org/package=pagerankr)
[![CRAN
checks](https://badges.cranchecks.info/worst/pagerankr.svg)](https://cran.r-project.org/web/checks/check_results_pagerankr.html)
[![r-universe](https://bart-turczynski.r-universe.dev/pagerankr/badges/version)](https://bart-turczynski.r-universe.dev/pagerankr)
[![Pipeline](https://gitlab.com/bart-turczynski/pagerankr/badges/main/pipeline.svg)](https://gitlab.com/bart-turczynski/pagerankr/-/pipelines)
[![Coverage](https://gitlab.com/bart-turczynski/pagerankr/badges/main/coverage.svg)](https://gitlab.com/bart-turczynski/pagerankr/-/pipelines)
[![Docs](https://img.shields.io/website?url=https%3A%2F%2Fbart-turczynski.gitlab.io%2Fpagerankr%2F&label=docs&logo=gitlab&logoColor=white&up_message=pkgdown&up_color=1f75cb)](https://bart-turczynski.gitlab.io/pagerankr/)
[![Latest
release](https://img.shields.io/gitlab/v/release/bart-turczynski%2Fpagerankr)](https://gitlab.com/bart-turczynski/pagerankr/-/releases)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![Project Status:
Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.23046334.svg)](https://doi.org/10.5281/zenodo.23046334)
[![Zenodo](https://img.shields.io/badge/Zenodo-all_software-1682D4?logo=zenodo&logoColor=white)](https://zenodo.org/search?q=metadata.creators.person_or_org.identifiers.identifier:0000-0002-8788-7980)
[![OpenSSF Best
Practices](https://www.bestpractices.dev/projects/13553/badge)](https://www.bestpractices.dev/projects/13553)
[![License](https://img.shields.io/gitlab/license/bart-turczynski%2Fpagerankr)](https://gitlab.com/bart-turczynski/pagerankr/-/blob/main/LICENSE.md)
[![Dependencies](https://tinyverse.netlify.app/badge/pagerankr)](https://CRAN.R-project.org/package=pagerankr)
[![Last
commit](https://img.shields.io/gitlab/last-commit/bart-turczynski%2Fpagerankr)](https://gitlab.com/bart-turczynski/pagerankr/-/commits/main)
<!-- badges: end -->

`pagerankr` models PageRank on crawl data for SEO work. Give it an edge
list, a redirect report or a Screaming Frog crawl export, and it
resolves redirects and canonicals, builds the link graph, and scores how
authority flows through the site’s internal links. Beyond PageRank it
computes CheiRank, HITS, SALSA, TrustRank and topic-sensitive PageRank,
compares models across parameter sweeps, simulates proposed link and
redirect changes, and exports the graph for other tools. It is for SEO
practitioners and analysts who want to measure internal linking from the
crawls they already have.

## Installation

``` r
# From CRAN
install.packages("pagerankr")

# From r-universe
install.packages(
  "pagerankr",
  repos = c("https://bart-turczynski.r-universe.dev", "https://cloud.r-project.org")
)
```

## Quick Start

``` r
library(pagerankr)

edges <- data.frame(
  from = c("http://example.com/home",
           "http://example.com/about",
           "http://example.com/blog"),
  to   = c("http://example.com/about",
           "http://example.com/home",
           "http://example.com/home")
)

redirects <- data.frame(
  from = "http://example.com/old-blog",
  to   = "http://example.com/blog"
)

pr <- pagerank(edges, redirects_df = redirects)
print(pr)
```

## Learn More

The documentation site, <https://bart-turczynski.gitlab.io/pagerankr/>,
holds the function reference and these articles:

- Scoring a crawl from plain CSV files, `vignette("csv-crawl")`: links,
  redirects, regions and backlinks in one call. Start here.
- Visits and time on a page, `vignette("browserank")`.
- Checking a link model against held-out clicks,
  `vignette("link-model-check")`.
- [Using the pagerankr
  Package](https://bart-turczynski.gitlab.io/pagerankr/articles/pagerankr-usage.html):
  the full pipeline from an edge list to a scored graph.
- [Case study: measuring an internal-linking
  intervention](https://bart-turczynski.gitlab.io/pagerankr/articles/case-study.html)
- [Presets: named views of the link
  graph](https://bart-turczynski.gitlab.io/pagerankr/articles/presets.html)
- [Boilerplate detection: template links that live in the
  content](https://bart-turczynski.gitlab.io/pagerankr/articles/boilerplate.html)
- [TrustRank: seed-biased PageRank in
  pagerankr](https://bart-turczynski.gitlab.io/pagerankr/articles/trustrank.html)
- [Topic Feeder PageRank: what powers a content
  cluster](https://bart-turczynski.gitlab.io/pagerankr/articles/topic_feeder_pagerank.html)

The same material ships with the package: `help(package = "pagerankr")`
and `vignette(package = "pagerankr")`.

To report a bug or request an enhancement, use [GitLab
Issues](https://gitlab.com/bart-turczynski/pagerankr/-/work_items).
Please read
[CONTRIBUTING.md](https://gitlab.com/bart-turczynski/pagerankr/-/blob/main/CONTRIBUTING.md)
before proposing a change. For privately reported security
vulnerabilities, follow
[SECURITY.md](https://gitlab.com/bart-turczynski/pagerankr/-/blob/main/SECURITY.md).

## Code of Conduct

Please note that the `pagerankr` project is released with a [Contributor
Code of
Conduct](https://contributor-covenant.org/version/2/1/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.

## License

MIT License. See the `LICENSE` file for details.
