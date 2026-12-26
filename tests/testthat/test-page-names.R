# One URL, spelled in many ways, in every table that names pages (#44).

url <- function(x) paste0("https://example.com/", x)
links <- data.frame(
  from = url(c("a", "a", "b", "c", "d", "old")),
  to = url(c("b", "c", "c", "a", "a", "d")), w = 1:6
)
# The same without a link from /old, so that nothing shows how /old answers. A
# redirect or canonical of it counts then, however it spells /old (#80).
unseen <- replace(links, c("from", "to"), list(
  replace(links$from, 6L, url("d")), replace(links$to, 6L, url("old"))
))
# Other ways to write the address of a page. None is its own address.
spellings <- c(
  host = "HTTPS://Example.COM/%s", port = "https://example.com:443/%s",
  fragment = "https://example.com/%s#top", dots = "https://example.com/x/../%s",
  tracking = "https://example.com/%s?utm_source=mail",
  user = "https://me@example.com/%s", www = "https://www.example.com/%s"
)
# Only with these settings does the last one name the same page.
profile <- list(www_handling = "strip")

# What each table says about /b, /old or a new page, with those URLs written by
# `s()`. `scores` are the functions that read the table.
walks <- list(pagerank = pagerank, hits = hits, salsa = salsa)
change <- function(..., edges = links) {
  list(
    simulate = function() simulate_changes(edges, ..., rurl_params = profile)
  )
}
score <- function(edges = links, ..., walk = walks) {
  lapply(walk, function(f) function() f(edges, ..., rurl_params = profile))
}
tables <- list(
  "links, source" = function(s) {
    score(replace(links, "from", replace(links$from, 3L, s("b"))))
  },
  "links, target" = function(s) {
    score(replace(links, "to", replace(links$to, 1L, s("b"))))
  },
  "redirects, source" = function(s) {
    score(unseen, redirects_df = data.frame(from = s("old"), to = url("b")))
  },
  "redirects, target" = function(s) {
    score(redirects_df = data.frame(from = url("old"), to = s("b")))
  },
  "canonicals, source" = function(s) {
    score(unseen, canonicals_df = data.frame(from = s("old"), to = url("b")))
  },
  "canonicals, target" = function(s) {
    score(canonicals_df = data.frame(from = url("old"), to = s("b")))
  },
  "status codes" = function(s) {
    score(
      status_df = data.frame(url = s("b"), status_code = 404L),
      walk = walks["pagerank"]
    )
  },
  "noindex rows" = function(s) {
    score(
      indexability_df = data.frame(
        url = s("b"), indexability_status = "noindex"
      ),
      walk = walks["pagerank"]
    )
  },
  # The report on folds onto linked pages leaves out those listed as crawled.
  "crawled pages" = function(s) {
    list(collisions = function() {
      result <- pagerank(
        rbind(links, list(url("c"), url("z"), 1)),
        data.frame(from = url("d"), to = url("z")),
        indexability_df = data.frame(
          url = s("z"), indexability_status = "indexable"
        ),
        rurl_params = profile
      )
      attr(result, "transition_audit")$fold$collisions
    })
  },
  "prior" = function(s) {
    score(
      prior_df = data.frame(url = s("b"), weight = 1),
      prior_rules = prior_rules(verbose = FALSE), walk = walks["pagerank"]
    )
  },
  "prior of a page that redirects" = function(s) {
    score(
      prior_df = data.frame(url = s("old"), weight = 1),
      prior_rules = prior_rules(verbose = FALSE),
      redirects_df = data.frame(from = url("old"), to = url("b")),
      walk = walks["pagerank"]
    )
  },
  "seeds" = function(s) {
    list(
      trustrank = function() trustrank(links, s("b"), rurl_params = profile),
      feeder = function() {
        topic_feeder_pagerank(links, s("b"), rurl_params = profile)
      },
      topics = function() {
        topic_sensitive_pagerank(
          links, list(t = s("b")), rurl_params = profile
        )
      }
    )
  },
  "filters" = function(s) {
    away <- rbind(links, list(url("a"), "https://other.org/x", 1))
    c(
      score(away, keep_hosts = s("b")), score(away, exclude_hosts = s("b")),
      filter = function() {
        filter_links_by_domain(
          away, keep_hosts = s("b"), rurl_params = profile
        )
      }
    )
  },
  "remove_urls" = function(s) change(remove_urls = s("b")),
  "redirect_urls_df, source" = function(s) {
    # b loses both its links, one of which no other page has.
    change(
      redirect_urls_df = data.frame(from = s("b"), to = url("a")),
      edges = rbind(links, list(url("b"), url("d"), 1))
    )
  },
  "redirect_urls_df, over a redirect of the crawl" = function(s) {
    change(
      redirects_df = data.frame(from = s("old"), to = url("b")),
      redirect_urls_df = data.frame(from = s("old"), to = url("c")),
      edges = unseen
    )
  },
  "redirect_urls_df, target" = function(s) {
    change(redirect_urls_df = data.frame(from = url("b"), to = s("a")))
  },
  "remove_redirects" = function(s) {
    change(
      redirects_df = data.frame(from = url("old"), to = url("b")),
      remove_redirects = s("old")
    )
  },
  "add_links_df" = function(s) {
    change(add_links_df = data.frame(from = s("b"), to = s("d")))
  },
  "remove_links_df" = function(s) {
    change(remove_links_df = data.frame(from = s("a"), to = s("b")))
  },
  "resolve_links()" = function(s) {
    list(resolve = function() {
      resolve_links(
        replace(unseen, "from", replace(unseen$from, 3L, s("b"))),
        data.frame(from = s("old"), to = s("b")), rurl_params = profile
      )
    })
  }
)

# The scores, page by page. The manifest and audit repeat the URLs as given, and
# hits() starts at random, so equal pages can trade places.
plain <- function(result) {
  result <- as.data.frame(lapply(result, function(x) {
    if (is.numeric(x)) round(x, 9L) else x
  }))
  if ("node_name" %in% names(result)) {
    result <- result[order(result$node_name), ]
    row.names(result) <- NULL
    result <- result[!startsWith(names(result), "rank")]
  }
  result
}
untouched <- c(score(), change())

describe("a URL in any table names its page however it is spelled (#44)", {
  for (name in names(tables)) {
    it(paste("in", name), {
      own <- lapply(tables[[name]](url), function(f) plain(f()))
      for (way in names(spellings)) {
        got <- tables[[name]](function(x) sprintf(spellings[[way]], x))
        for (i in seq_along(got)) {
          expect_identical(plain(got[[i]]()), own[[i]], label = paste(
            way, "in", names(got)[i]
          ))
        }
      }
      # The table does something: its row isn't simply ignored.
      without <- untouched[[names(own)[1L]]]
      if (name %in% c("redirects, source", "canonicals, source")) {
        expect_false(url("old") %in% own$pagerank$node_name)
      } else if (name == "filters") {
        expect_false("https://other.org/x" %in% own$pagerank$node_name)
      } else if (!startsWith(name, "links") && !is.null(without)) {
        expect_false(identical(own[[1L]], plain(without())))
      }
    })
  }

  it("so a prior on a page that redirects counts where that leads", {
    start_at <- function(page) {
      plain(pagerank(
        links, data.frame(from = url("old"), to = url("b")),
        prior_df = data.frame(url = page, weight = 1),
        prior_rules = prior_rules(verbose = FALSE)
      ))
    }
    expect_identical(start_at(url("old")), start_at(url("b")))
  })

  it("and simulate_changes() finds a removed page behind a redirect", {
    for (way in names(spellings)) {
      old <- sprintf(spellings[[way]], "old")
      new <- sprintf(spellings[[way]], "new")
      run <- change(
        redirects_df = data.frame(from = url("old"), to = new),
        remove_urls = new, vids = url("a"),
        edges = data.frame(from = url("a"), to = old)
      )
      expect_no_warning(run$simulate())
    }
  })

  it("and without cleaning only by its exact name", {
    s <- function(x) sprintf(spellings[["host"]], x)
    noindex <- data.frame(url = s("b"), indexability_status = "noindex")
    result <- pagerank(links, indexability_df = noindex, clean_urls = FALSE)
    expect_identical(unique(result$page_state), "live")
    noindex$url <- url("b")
    result <- pagerank(links, indexability_df = noindex, clean_urls = FALSE)
    expect_identical(
      result$node_name[result$page_state == "noindex"], url("b")
    )
  })
})

describe(".name_pages()", {
  it("keeps the URL beside its page, and follows a fold", {
    urls <- factor(c("https://EXAMPLE.com/a", NA, "B", "https://example.com/a"))
    named <- .name_pages(urls, .page_naming(TRUE))
    expect_identical(named, data.frame(
      url = as.character(urls), page = c(url("a"), NA, "B", url("a"))
    ))
    map <- stats::setNames(url("z"), url("a"))
    folded <- .name_pages(urls, .page_naming(TRUE), map)
    expect_identical(folded$url, named$url)
    expect_identical(folded$page, c(url("z"), NA, "B", url("z")))
    expect_identical(
      .name_pages(urls, .page_naming(FALSE))$page, as.character(urls)
    )
  })

  it("leaves a column without a URL as it is", {
    table <- data.frame(from = NA, to = factor(NA))
    expect_identical(.name_table(table, .page_naming(TRUE))$table, table)
    expect_null(.name_table(NULL, .page_naming(TRUE))$table)
  })
})

describe(".readable_urls()", {
  tables <- function(profile, redirects = NULL) {
    naming <- .page_naming(TRUE, profile)
    named <- .clean_pipeline_urls(
      data.frame(from = "//intranet/a", to = "https://example.com/b"),
      redirects, NULL, naming
    )
    fold <- .compose_fold_map(named$redirects_df)
    .readable_urls(named$urls, fold, naming$profile)
  }

  it("lists the pages whose name no longer shows the host", {
    strip <- list(protocol_handling = "strip")
    expect_identical(tables(strip)$url, c(
      "//intranet/a", "https://example.com/b"
    ))
    # Of the redirects only what a link leads to counts.
    redirects <- data.frame(
      from = c("https://example.com/b", "https://example.com/x"),
      to = c("https://example.com/c", "https://example.com/y")
    )
    expect_identical(tables(strip, redirects)$page, c(
      "intranet/a", "example.com/b", "example.com/c"
    ))
  })

  it("is needed for a host that cleaning shortens or hides only", {
    expect_null(tables(list()))
    expect_null(tables(list(trailing_slash_handling = "strip")))
    expect_identical(nrow(tables(list(www_handling = "strip"))), 1L)
  })
})
