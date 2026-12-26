# Links as `from region> to`, such as "/ content> /a".
content_links <- function(...) {
  parts <- strsplit(c(...), "[ >]+")
  part <- function(i) vapply(parts, `[`, "", i)
  data.frame(from = part(1L), to = part(3L), placement = part(2L))
}
unreached <- function(links, ..., clean_urls = FALSE) {
  audit_content_links(links, ..., clean_urls = clean_urls)$unreached
}

describe("pages that no content link reaches", {
  links <- content_links(
    "/ content> /blog", "/ footer> /terms", "/ nav> /login",
    "/blog nav> /", "/blog footer> /terms", "/terms content> /"
  )

  it("lists them, the most linked first, with their other links", {
    audit <- audit_content_links(links, clean_urls = FALSE)
    expect_s3_class(audit, "content_link_audit")
    expect_identical(audit$n_pages, 4L)
    expect_identical(audit$n_unreached, 2L)
    expect_identical(audit$unreached, data.frame(
      node_name = c("/terms", "/login"), n_linking = 2:1,
      n_linking_content = c(0L, 0L)
    ))
    expect_length(audit$note, 0L)
  })

  it("sorts pages with equally many links by name", {
    tied <- content_links("/ nav> /b", "/ nav> /B", "/ nav> /a")
    expect_identical(unreached(tied)$node_name, c("/B", "/a", "/b", "/"))
  })

  it("counts every page that links once, and one content link is enough", {
    twice <- content_links(
      "/ nav> /a", "/ content> /a", "/ nav> /a", "/ nav> /b", "/ footer> /b"
    )
    out <- unreached(twice)
    expect_identical(out$node_name, c("/b", "/"))
    expect_identical(out$n_linking, 1:0)
    # The order of the links does not matter.
    expect_identical(unreached(twice[5:1, ]), out)
  })

  it("ignores a link of a page to itself", {
    self <- content_links("/ content> /a", "/b content> /b", "/a content> /")
    expect_identical(unreached(self)$node_name, "/b")
    expect_identical(unreached(self)$n_linking, 0L)
  })

  it("covers a page that only a row without a target names", {
    listed <- rbind(links, data.frame(from = "/x", to = NA, placement = NA))
    audit <- audit_content_links(listed, clean_urls = FALSE)
    expect_identical(audit$n_pages, 5L)
    expect_identical(audit$unreached$node_name, c("/terms", "/login", "/x"))
    expect_length(audit$note, 0L)
  })

  it("lets the caller say what counts as content", {
    aside <- content_links("/ aside> /a", "/a Content> /", "/a nav> /b")
    expect_identical(unreached(aside)$node_name, c("/a", "/b"))
    both <- c("content", "Aside")
    expect_identical(unreached(aside, accepted_placements = both)$node_name,
                     "/b")
    names(aside)[3L] <- "where"
    expect_identical(unreached(aside, placement_col = "where")$node_name,
                     c("/a", "/b"))
  })
})

describe("the start pages of a content link audit", {
  # An island, /x and /y, that has content links of its own and a menu link.
  links <- content_links(
    "/ content> /a", "/a content> /b", "/b content> /a",
    "/x content> /y", "/y content> /x", "/ nav> /x"
  )

  it("find groups of pages that only link to each other", {
    expect_identical(unreached(links)$node_name, "/")
    out <- unreached(links, start = "/")
    expect_identical(out$node_name, c("/x", "/y"))
    expect_identical(out$n_linking, 2:1)
    expect_identical(out$n_linking_content, c(1L, 1L))
  })

  it("can be several, and count as reached", {
    expect_identical(nrow(unreached(links, start = c("/", "/y"))), 0L)
    expect_identical(unreached(links, start = "/b")$node_name,
                     c("/x", "/y", "/"))
  })

  it("are named as the links are after cleaning and folding", {
    urls <- data.frame(
      from = c("http://a.test/", "http://a.test/old"),
      to = c("http://a.test/old", "http://a.test/new"),
      placement = "content"
    )
    redirects <- data.frame(from = "http://a.test/old", to = "http://a.test/n")
    audit <- audit_content_links(
      urls, redirects, start = "HTTP://A.test/old?utm_source=x"
    )
    expect_identical(audit$start, unname(rurl::get_clean_url(
      "http://a.test/n", url_standard = "whatwg"
    )))
    expect_length(audit$unreached$node_name, 1L)
  })

  it("have to be in the links", {
    expect_error(
      unreached(links, start = c("/", "/nowhere")),
      "or that a filter leaves out: /nowhere"
    )
    expect_error(unreached(links, start = NA_character_), "one or more URLs")
    expect_error(unreached(links, start = 1), "one or more URLs")
    expect_error(unreached(links, start = character(0)), "one or more URLs")
  })

  it("agree with a search by hand on random links", {
    set.seed(18)
    regions <- c("content", "nav", "footer")
    for (i in 1:30) {
      n <- sample(3:12, 1L)
      m <- sample(3:30, 1L)
      some <- data.frame(
        from = paste0("/", sample(n, m, TRUE)),
        to = paste0("/", sample(n, m, TRUE)),
        placement = sample(regions, m, TRUE)
      )
      pages <- unique(c(some$from, some$to))
      own <- some[some$from != some$to, ]
      content <- own[own$placement == "content", ]
      expect_setequal(unreached(some)$node_name, setdiff(pages, content$to))

      start <- sample(pages, 2L)
      found <- start
      for (step in seq_len(n)) {
        found <- union(found, content$to[content$from %in% found])
      }
      out <- unreached(some, start = start)
      expect_setequal(out$node_name, setdiff(pages, found))
      expect_identical(out$n_linking, vapply(out$node_name, function(page) {
        length(unique(own$from[own$to == page]))
      }, 1L, USE.NAMES = FALSE))
    }
  })
})

describe("cleaning and folding before a content link audit", {
  urls <- data.frame(
    from = paste0("http://a.example.com/", c("", "", "b")),
    to = paste0("http://a.example.com/", c("b?utm_source=x", "b", "")),
    placement = c("content", "nav", "content")
  )

  it("treats two spellings of one page as one", {
    expect_identical(audit_content_links(urls)$n_pages, 2L)
    expect_identical(nrow(unreached(urls, clean_urls = TRUE)), 0L)
    # Without cleaning, the page that the menu links to looks unreached.
    expect_identical(unreached(urls)$node_name, "http://a.example.com/b")
  })

  it("follows redirects and canonicals", {
    old <- content_links("/ content> /old", "/ nav> /new", "/new content> /")
    to_new <- data.frame(from = "/old", to = "/new")
    expect_identical(unreached(old)$node_name, "/new")
    expect_identical(nrow(unreached(old, redirects_df = to_new)), 0L)
    expect_identical(nrow(unreached(old, canonicals_df = to_new)), 0L)
    # A link of a page to its old address is a link to itself.
    own <- content_links("/new content> /old", "/ nav> /new")
    expect_identical(
      unreached(own, redirects_df = to_new)$node_name, c("/new", "/")
    )
  })

  it("keeps a page without links when it is in a site to keep", {
    alone <- data.frame(
      from = c("http://a.example.com/x", NA, "http://b.example.org/y", NA),
      to = c(NA, "http://a.example.com/z", NA, NA), placement = NA
    )
    for (keep in list(
      list(keep_domains = "example.com"), list(keep_hosts = "a.example.com"),
      list(exclude_domains = "example.org"),
      list(exclude_hosts = "b.example.org")
    )) {
      audit <- do.call(audit_content_links, c(list(rbind(urls, alone)), keep))
      expect_match(audit$unreached$node_name, "a.example.com/[xz]$")
      expect_identical(audit$n_unreached, 2L)
      expect_length(audit$note, 0L)
    }
  })

  it("judges only the links that the filters keep", {
    away <- data.frame(
      from = "http://a.example.com/", to = "http://b.example.org/",
      placement = NA
    )
    kept <- audit_content_links(rbind(urls, away), keep_domains = "example.com")
    expect_length(kept$note, 0L)

    bare <- transform(urls, placement = NA)
    away$placement <- "footer"
    kept <- audit_content_links(rbind(bare, away), keep_domains = "example.com")
    expect_null(kept$unreached)
    expect_match(kept$note, "can't tell")

    none <- audit_content_links(urls, keep_domains = "example.net")
    expect_identical(none$n_pages, 0L)
    expect_match(none$note, "no links between the pages")
  })

  it("leaves out other sites on request", {
    away <- rbind(urls, data.frame(
      from = "http://a.example.com/", to = "http://b.example.org/",
      placement = "footer"
    ))
    expect_match(unreached(away, clean_urls = TRUE)$node_name, "b.example.org")
    expect_identical(
      nrow(unreached(away, clean_urls = TRUE, keep_hosts = "a.example.com")),
      0L
    )
  })
})

describe("a content link audit of links without regions", {
  bare <- data.frame(from = c("/", "/a"), to = c("/a", "/"))

  it("says so when there is no column, and lists nothing", {
    audit <- audit_content_links(bare, clean_urls = FALSE)
    expect_identical(audit$n_unreached, NA_integer_)
    expect_null(audit$unreached)
    expect_match(audit$note, "no column `placement`, so the report can't tell")
    expect_identical(audit$n_pages, 2L)
    expect_output(print(audit), "can't tell")
  })

  it("says so when no link has a region", {
    for (empty in list(NA, NA_character_, "", " ")) {
      bare$placement <- empty
      audit <- audit_content_links(bare, clean_urls = FALSE)
      expect_null(audit$unreached)
      expect_match(audit$note, "No link has a known region in the column")
    }
  })

  it("says how many links have none", {
    bare$placement <- c("content", NA)
    audit <- audit_content_links(bare, clean_urls = FALSE)
    expect_identical(audit$unreached$node_name, "/")
    expect_match(audit$note, "^1 of 2 links have no known region")
  })

  it("says when no link is in an accepted region", {
    bare$placement <- "nav"
    audit <- audit_content_links(bare, clean_urls = FALSE)
    expect_identical(audit$n_unreached, 2L)
    expect_match(audit$note, "No link is in the accepted regions: content")
  })

  it("says when there are no links", {
    audit <- audit_content_links(bare[0L, ])
    expect_identical(audit$n_pages, 0L)
    expect_match(audit$note, "There are no links")
    expect_output(print(audit), "There are no links")
  })
})

describe("the arguments of a content link audit", {
  links <- content_links("/ content> /a", "/ menu> /b")

  it("name a column and regions that exist", {
    expect_error(
      audit_content_links(links, placement_col = "region"), "not found"
    )
    expect_error(audit_content_links(links, placement_col = NULL), "non-empty")
    expect_error(
      audit_content_links(links, accepted_placements = "main"),
      "must contain only"
    )
    expect_error(
      audit_content_links(links, accepted_placements = NULL), "at least one"
    )
  })

  it("warn about regions that are not known", {
    expect_warning(
      out <- unreached(links), "\"menu\" (1). These links don't count",
      fixed = TRUE
    )
    expect_identical(out$node_name, c("/b", "/"))
    expect_warning(audit <- audit_content_links(links), "menu")
    expect_match(audit$note, "^1 of 2 links have no known region")
    expect_warning(
      audit <- audit_content_links(links[2L, ], clean_urls = FALSE), "menu"
    )
    expect_null(audit$unreached)
    expect_match(audit$note, "can't tell")
  })

  it("can be factors, next to columns of any name", {
    odd <- content_links("/ content> /a", "/ nav> /b", "/b content> /")
    plain <- unreached(odd)
    odd[] <- lapply(odd, factor)
    odd$in_content <- "x"
    odd$region <- 1
    expect_identical(unreached(odd), plain)
  })

  it("reach the cleaning and the folding", {
    urls <- data.frame(
      from = "http://a.test/", to = c("http://a.test/x", "http://www.a.test/x"),
      placement = c("content", "nav")
    )
    expect_identical(audit_content_links(urls)$n_pages, 3L)
    same <- audit_content_links(
      urls, rurl_params = list(www_handling = "strip")
    )
    expect_identical(same$n_pages, 2L)

    two <- data.frame(from = "/x", to = c("/y", "/z"))
    links <- content_links("/ content> /x", "/ nav> /y", "/ nav> /z")
    expect_error(unreached(links, redirects_df = two))
    expect_identical(
      unreached(links, redirects_df = two, fold_rules = "lenient")$node_name,
      c("/z", "/")
    )
  })
})

describe("a content link audit of the shipped crawls", {
  audit <- function(phase, ...) {
    dir <- system.file(
      "extdata", paste0("reviews-microsite-", phase), package = "pagerankr"
    )
    bundle <- suppressMessages(screaming_frog_bundle(
      file.path(dir, "internal_all.csv"), file.path(dir, "all_inlinks.csv")
    ))
    audit_content_links(
      bundle$edges, bundle$redirects, bundle$canonicals,
      keep_domains = c("example.net", "example.com"), ...
    )
  }
  site <- "https://reviews-microsite.example.com/s2/"

  home <- "https://reviews-microsite.example.net/s2/"

  it("finds the pages that a search by hand finds", {
    before <- audit("before")
    expect_identical(before$n_pages, 67L)
    expect_identical(
      before$unreached$node_name, paste0(site, c("p01/p07/", "p12/"))
    )
    expect_identical(before$unreached$n_linking, c(66L, 3L))
    expect_length(before$note, 0L)

    after <- audit("after")
    expect_identical(after$n_pages, 62L)
    expect_identical(after$unreached$node_name, c(site, paste0(site, "p12/")))
  })

  it("follows content links from the home page", {
    after <- audit("after", start = home)
    expect_identical(after$start, site)
    expect_identical(after$unreached$node_name, paste0(site, "p12/"))
  })
})

describe("printing a content link audit", {
  it("shows the first 20 pages and counts the rest", {
    many <- data.frame(from = "/", to = paste0("/", 1:30), placement = "nav")
    audit <- audit_content_links(many, clean_urls = FALSE, start = "/")
    expect_output(print(audit), "Not reached by a content link: +30")
    expect_output(print(audit), "Followed from: +/ ")
    expect_output(print(audit), "... and 10 more in `$unreached`", fixed = TRUE)
    capture.output(shown <- withVisible(print(audit)))
    expect_false(shown$visible)
    expect_identical(shown$value, audit)
  })
})

describe("rows that are no link between two pages", {
  h <- function(path) paste0("http://a.example.com/", path)

  it("name a page with an empty cell as with a missing one", {
    rows <- data.frame(
      from = h(c("", "b", "x")), to = c(h("b"), h(""), ""),
      placement = c("content", "content", NA)
    )
    for (empty in list("", " ", NA)) {
      rows$to[3] <- empty
      for (keep in list(NULL, "example.com")) {
        audit <- audit_content_links(rows, keep_domains = keep)
        expect_identical(audit$n_pages, 3L)
        expect_identical(audit$unreached$node_name, h("x"))
        expect_length(audit$note, 0L)
      }
      expect_identical(
        audit_content_links(rows, clean_urls = FALSE)$n_pages, 3L
      )
    }
  })

  it("don't decide what the report says about regions", {
    report <- function(from, to, placement, ...) {
      audit_content_links(
        data.frame(from = from, to = to, placement = placement),
        clean_urls = FALSE, ...
      )
    }
    # Only the link of /a to itself has a region, then lacks one, then is in
    # the content.
    audit <- report(c("/", "/a"), c("/a", "/a"), c(NA, "content"))
    expect_null(audit$unreached)
    expect_match(audit$note, "can't tell")
    audit <- report(c("/", "/a", "/a"), c("/a", "/", "/a"),
                    c("content", "content", NA))
    expect_length(audit$note, 0L)
    audit <- report(c("/", "/a"), c("/a", "/a"), c("nav", "content"))
    expect_match(audit$note, "No link is in the accepted regions")
    # A redirect can make one.
    audit <- report(
      c("/", "/a"), c("/a", "/old"), c("nav", "content"),
      redirects_df = data.frame(from = "/old", to = "/a")
    )
    expect_match(audit$note, "No link is in the accepted regions")
  })

  it("give a report without links", {
    audit <- audit_content_links(
      data.frame(from = c("/x", "/y"), to = NA, placement = NA),
      clean_urls = FALSE
    )
    expect_identical(audit$n_unreached, 2L)
    expect_identical(
      audit$note, "There are no links between the pages in the report."
    )
  })
})
