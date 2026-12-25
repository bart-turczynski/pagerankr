# Notes on two defaults that can change a ranking a lot (#53).

notes_of <- function(expr, kind) {
  seen <- new.env()
  seen$text <- character(0)
  withCallingHandlers(expr, message = function(m) {
    if (inherits(m, paste0("pagerankr_note_", kind))) {
      seen$text <- c(seen$text, conditionMessage(m))
    }
    invokeRestart("muffleMessage")
  })
  seen$text
}

nt_url <- function(x, host = "example.com") paste0("https://", host, "/", x)

nt_edges <- data.frame(
  from = nt_url(c("a", "b", "c", "a", "d")),
  to = nt_url(c("b", "c", "a", "c", "a"))
)

describe("the note on canonicals to uncrawled URLs", {
  canonicals <- data.frame(
    from = nt_url(c("a", "b", "unlinked")),
    to = nt_url(c("a", "b", "unlinked"), "www.example.org")
  )
  notes <- function(expr) notes_of(expr, "uncrawled_canonicals")

  it("gives the count, the effect and the argument", {
    text <- notes(
      res <- pagerank(nt_edges, canonicals_df = canonicals)
    )
    expect_identical(text, paste0(
      "2 pages are renamed by their canonicals to a URL that is not in the ",
      "link graph, such as https://www.example.org/a. Usually that URL was ",
      "not crawled. Such a page takes that name, and pages that share one ",
      "are merged. `fold_rules = fold_rules(out_of_scope = \"keep\")` keeps ",
      "the crawled URLs, and so does `apply_canonicals = FALSE` for a ",
      "Screaming Frog bundle.\n"
    ))
    expect_true(canonicals$to[1] %in% res$node_name)
    expect_match(
      notes(pagerank(nt_edges, canonicals_df = canonicals[1, ])),
      "^1 page is renamed by its canonical to a URL"
    )
  })

  it("counts the 62 renamed pages of the shipped crawl", {
    dir <- system.file("extdata", "reviews-microsite-after",
      package = "pagerankr"
    )
    read <- function(file) {
      utils::read.csv(file.path(dir, file),
        check.names = FALSE, colClasses = "character", encoding = "UTF-8"
      )
    }
    bundle <- suppressWarnings(suppressMessages(screaming_frog_bundle(
      read("internal_all.csv"), read("all_inlinks.csv"), "all_inlinks"
    )))
    expect_match(
      notes(suppressWarnings(pagerank_screaming_frog(bundle))),
      "^62 pages are renamed by their canonicals"
    )
    expect_length(notes(suppressWarnings(
      pagerank_screaming_frog(bundle, apply_canonicals = FALSE)
    )), 0L)
  })

  it("does not appear when no page is renamed", {
    inside <- data.frame(from = nt_url("b"), to = nt_url("a"))
    redirects <- setNames(canonicals[1, ], c("from", "to"))
    expect_length(notes(pagerank(nt_edges)), 0L)
    expect_length(notes(pagerank(nt_edges, canonicals_df = inside)), 0L)
    expect_length(notes(pagerank(nt_edges, redirects_df = redirects)), 0L)
    expect_length(
      notes(pagerank(nt_edges, canonicals_df = canonicals[3, ])), 0L
    )
    for (policy in c("keep", "leak")) {
      expect_length(notes(pagerank(
        nt_edges, canonicals_df = canonicals,
        fold_rules = fold_rules(out_of_scope = policy)
      )), 0L)
    }
  })

  it("appears once for a grid, a sweep, a simulation and several topics", {
    models <- list(
      a = list(damping = 0.5), b = list(),
      c = list(canonicals_df = canonicals[1, ])
    )
    expect_length(
      notes(pagerank_grid(nt_edges, models, canonicals_df = canonicals)), 1L
    )
    expect_length(
      notes(damping_sensitivity(nt_edges, canonicals_df = canonicals)), 1L
    )
    expect_length(notes(simulate_changes(
      nt_edges, remove_urls = nt_url("d"), canonicals_df = canonicals
    )), 1L)
    expect_length(notes(topic_sensitive_pagerank(
      nt_edges, list(x = nt_url("c"), y = nt_url("d")),
      canonicals_df = canonicals
    )), 1L)
    # The next call starts afresh.
    expect_length(notes(pagerank(nt_edges, canonicals_df = canonicals)), 1L)
  })
})

describe("the note on pages without a starting share", {
  prior <- data.frame(url = nt_url("b"), weight = 10)
  notes <- function(expr) notes_of(expr, "prior_share")

  it("gives the count, the effect and the argument", {
    text <- notes(res <- pagerank(nt_edges, prior_df = prior))
    expect_identical(text, paste0(
      "3 of 4 pages get no starting share: the prior has no weight for them ",
      "and the uniform share is 0. They score only what other pages pass to ",
      "them, which can be 0. To give these pages a share, set it above 0: ",
      "`uniform_share` in `prior_rules()`, or `prior_uniform_share` in ",
      "`compute_pagerank()`.\n"
    ))
    # What it says: nothing links to d, so it scores 0.
    expect_identical(res$pagerank[res$node_name == nt_url("d")], 0)
    expect_identical(sum(res$prior_weight == 0), 3L)
  })

  it("leaves out the synthetic sinks and excluded pages", {
    flagged <- transform(nt_edges, nf = c(TRUE, FALSE, FALSE, FALSE, FALSE))
    dead <- data.frame(url = nt_url("c"), status_code = 404L)
    expect_match(
      notes(pagerank(
        flagged, prior_df = prior, nofollow_col = "nf", status_df = dead
      )),
      "^2 of 3 pages"
    )
  })

  it("does not appear without a prior, with a share for all, or silenced", {
    all <- data.frame(url = nt_url(c("a", "b", "c", "d")), weight = 1:4)
    nowhere <- data.frame(url = nt_url("nowhere"), weight = 1)
    expect_length(notes(pagerank(nt_edges)), 0L)
    expect_length(notes(pagerank(nt_edges, prior_df = all)), 0L)
    expect_length(
      notes(pagerank(
        nt_edges,
        prior_df = prior,
        prior_rules = prior_rules(uniform_share = 0.1)
      )), 0L
    )
    expect_length(notes(suppressWarnings(
      pagerank(nt_edges, prior_df = nowhere)
    )), 0L)
    expect_no_message(
      pagerank(
        nt_edges, prior_df = prior, prior_rules = prior_rules(verbose = FALSE)
      )
    )
  })

  it("appears once for a grid and a sweep", {
    models <- list(a = list(damping = 0.5), b = list())
    expect_length(notes(pagerank_grid(nt_edges, models, prior_df = prior)), 1L)
    expect_length(notes(damping_sensitivity(nt_edges, prior_df = prior)), 1L)
    expect_length(notes(pagerank_stability(nt_edges, prior_df = prior)), 1L)
  })

  it("follows `verbose` for topics", {
    topics <- list(x = nt_url("a"), y = nt_url("b"))
    expect_no_message(topic_sensitive_pagerank(nt_edges, topics))
    expect_length(
      notes(topic_sensitive_pagerank(
        nt_edges, topics, prior_rules = prior_rules(verbose = TRUE)
      )),
      1L
    )
  })
})
