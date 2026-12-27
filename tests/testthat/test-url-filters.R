# The domain and host filters: which values they take, what each covers, and
# that a value they cannot use is an error in every function that filters.

filter_edges <- data.frame(
  from = c(
    "https://example.com/", "https://www.example.com/a",
    "https://blog.example.com/b", "https://shop.example.net/c",
    "http://localhost/d", "http://192.168.0.1/e"
  ),
  to = c(
    "https://www.example.com/a", "https://blog.example.com/b",
    "https://example.com/", "https://example.com/",
    "https://example.com/", "http://localhost/d"
  )
)

filtering <- list(
  pagerank = pagerank, hits = hits, salsa = salsa,
  filter_links_by_domain = filter_links_by_domain
)

# The pages left, whichever function did the filtering.
pages_left <- function(name, ..., edges = filter_edges) {
  out <- filtering[[name]](edges, ...)
  if (name == "filter_links_by_domain") {
    out <- list(node_name = c(out$from, out$to))
  }
  sort(unique(sub("^https?://", "", out$node_name)))
}

expect_filter_error <- function(args, ..., rurl_params = list()) {
  for (name in names(filtering)) {
    call <- c(list(filter_edges, rurl_params = rurl_params), args)
    message <- tryCatch(
      {
        do.call(filtering[[name]], call)
        "no error"
      },
      error = conditionMessage
    )
    for (text in c(...)) {
      expect_match(message, text, fixed = TRUE, info = name)
    }
  }
}

describe("filter values that cannot be used", {
  # Each row: the option, its value, and the fix the message must give.
  refused <- list(
    list("keep_domains", "*.example.com", "`keep_domains = \"example.com\"`"),
    list("exclude_domains", "*.example.com",
         "`exclude_domains = \"example.com\"`"),
    list("keep_hosts", "*.example.com", "`keep_domains = \"example.com\"`"),
    list("exclude_hosts", "*.example.com",
         "`exclude_domains = \"example.com\"`"),
    list("keep_domains", "*", "Name each domain or host in full"),
    list("keep_domains", "example", "Write it like \"example.com\""),
    list("keep_domains", "http://intranet/",
         "Use `keep_hosts = \"http://intranet\"`"),
    list("exclude_domains", "*.cdn.example.com",
         "or `exclude_hosts = \"cdn.example.com\"` for that host"),
    list("keep_domains", "example.com,example.net", "Give several values"),
    list("exclude_hosts", "a.example.com, b.example.com", "as a vector"),
    list("exclude_hosts", "%2A.example.com", "has a wildcard"),
    list("exclude_hosts", "//example.com,foo.com", "Give several values"),
    list("keep_domains", "https://example.com/, https://example.net/",
         "Give several values"),
    list("keep_hosts", "https://example.com/,https://example.net/",
         "Give several values"),
    list("keep_domains", "https://example.com/a,https://example.net/b",
         "Give several values"),
    list("exclude_domains", "https://example.com/\nhttps://example.net/",
         "Give several values"),
    list("keep_domains", "example.com/ , example.net", "Give several values"),
    list("keep_domains", "co.uk", "such as \"example.co.uk\""),
    list("keep_domains", "192.168.0.1", "Use `keep_hosts = \"192.168.0.1\"`"),
    list("exclude_domains", "[::1]", "Use `exclude_hosts = \"[::1]\"`"),
    list("keep_domains", "localhost", "Use `keep_hosts = \"localhost\"`"),
    list("keep_domains", "app.internal",
         "or use `keep_hosts = \"app.internal\"`"),
    list("keep_domains", "exam ple.com", "cannot be read"),
    list("keep_hosts", "exam ple.com", "cannot be read"),
    list("keep_hosts", "intranet", "\"http://intranet\""),
    list("keep_hosts", "", "empty or missing"),
    list("exclude_hosts", NA_character_, "empty or missing"),
    list("keep_domains", "  ", "empty or missing"),
    list("exclude_domains", "", "empty or missing")
  )
  for (row in refused) {
    it(paste0("stops on ", row[[1]], " = \"", row[[2]], "\""), {
      args <- stats::setNames(row[2], row[[1]])
      expect_filter_error(args, paste0("`", row[[1]], " = "), row[[3]])
    })
  }

  it("gives both choices for a hostname in a domain option", {
    for (kind in c("keep", "exclude")) {
      option <- paste0(kind, "_domains")
      for (host in c("blog.example.com", "www.example.com")) {
        expect_filter_error(
          stats::setNames(list(host), option),
          sprintf("`%s_hosts = \"%s\"` for that host only", kind, host),
          sprintf("`%s = \"example.com\"` for the domain", option)
        )
      }
    }
    # A hostname is one host even when cleaning drops its label.
    expect_filter_error(
      list(keep_domains = "www.example.com"), "is one host",
      rurl_params = list(www_handling = "strip")
    )
    expect_filter_error(
      list(keep_domains = "https://www.example.com/a"),
      "`keep_hosts = \"www.example.com\"` for that host only"
    )
  })

  it("offers `www.gov.uk` as a domain only when cleaning leaves it one", {
    strip <- list(www_handling = "strip")
    links <- data.frame(
      from = "https://www.gov.uk/a",
      to = c("https://www.gov.uk/b", "https://example.com/")
    )
    kept <- function(...) {
      sort(pagerank(links, ..., rurl_params = strip)$node_name)
    }
    refusal <- function(value) {
      tryCatch(kept(keep_domains = value), error = conditionMessage)
    }
    offer <- "`keep_domains = \"www.gov.uk\"`"
    if (rurl_strip_keeps_domain()) {
      pages <- c("https://www.gov.uk/a", "https://www.gov.uk/b")
      expect_identical(kept(keep_domains = "www.gov.uk"), pages)
      expect_identical(kept(keep_hosts = "www.gov.uk"), pages)
    } else {
      # Dropping `www.` leaves a public suffix.
      expect_filter_error(
        list(keep_domains = "www.gov.uk"),
        "no domain left", "Use `keep_hosts = \"www.gov.uk\"`.",
        rurl_params = strip
      )
      expect_identical(
        kept(keep_hosts = "www.gov.uk"),
        c("https://gov.uk/a", "https://gov.uk/b")
      )
    }
    for (value in c("*.www.gov.uk", "blog.www.gov.uk")) {
      expect_match(refusal(value), "cannot be used")
      expect_identical(
        grepl(offer, refusal(value), fixed = TRUE), rurl_strip_keeps_domain()
      )
    }
  })

  it("lists every bad value of every option, and only those", {
    args <- list(
      keep_domains = c("example.com", "exmaple"),
      keep_hosts = c(NA, "shop.example.net"),
      exclude_hosts = c("*.example.com", "cdn.example.com")
    )
    expect_filter_error(
      args, "`keep_domains = \"exmaple\"`", "`keep_hosts = NA`",
      "`exclude_hosts = \"*.example.com\"`"
    )
    message <- tryCatch(
      do.call(pagerank, c(list(filter_edges), args)), error = conditionMessage
    )
    expect_length(strsplit(message, "\n", fixed = TRUE)[[1]], 4L)
  })

  it("stops before any work, with no edges as well", {
    none <- filter_edges[0, ]
    for (name in names(filtering)) {
      expect_error(filtering[[name]](none, keep_domains = "co.uk"), "co.uk")
    }
    local_mocked_bindings(.clean_pipeline_urls = function(...) stop("late"))
    for (name in c("pagerank", "hits", "salsa")) {
      expect_error(
        filtering[[name]](filter_edges, exclude_domains = "co.uk"), "co.uk"
      )
    }
  })

  it("stops in the functions that forward the filters", {
    expect_error(
      simulate_changes(
        filter_edges, remove_urls = "https://example.com/",
        keep_domains = "example"
      ),
      "keep_domains"
    )
    expect_error(cheirank(filter_edges, keep_hosts = ""), "keep_hosts")
  })

  it("no longer takes the old names", {
    expect_error(
      filter_links_by_domain(filter_edges, ignore_domains = "example.com"),
      "ignore_domains"
    )
    expect_error(
      filter_links_by_domain(filter_edges, ignore_hosts = "example.com"),
      "ignore_hosts"
    )
  })
})

describe("filters that repeat or contradict each other", {
  it("stops on a kept host that a kept domain covers", {
    expect_filter_error(
      list(keep_domains = "example.com", keep_hosts = "blog.example.com"),
      "`keep_hosts = \"blog.example.com\"` does nothing",
      "`keep_domains = \"example.com\"` covers it already"
    )
  })

  it("stops on a kept host whose domain is excluded", {
    expect_filter_error(
      list(keep_hosts = "blog.example.com", exclude_domains = "example.com"),
      "`keep_hosts = \"blog.example.com\"` does nothing",
      "`exclude_domains = \"example.com\"` excludes the whole domain"
    )
  })

  it("lists every such host once", {
    expect_filter_error(
      list(
        keep_hosts = c("a.example.com", "b.example.net", "a.example.com"),
        keep_domains = c("example.com", "example.net"),
        exclude_domains = "example.com"
      ),
      "`keep_hosts = \"a.example.com\"` does nothing: `exclude_domains",
      "`keep_hosts = \"b.example.net\"` does nothing: `keep_domains"
    )
  })

  it("stops on a domain or host that is both kept and excluded", {
    expect_filter_error(
      list(keep_domains = "example.com", exclude_domains = "example.com"),
      "`keep_domains = \"example.com\"` does nothing",
      "`exclude_domains = \"example.com\"` excludes it"
    )
    # Also beside other values, and in two spellings of one value.
    expect_filter_error(
      list(
        keep_domains = c("example.net", "EXAMPLE.com"),
        exclude_domains = c("b\u00fccher.de", "https://example.com/a"),
        keep_hosts = "xn--bcher-kva.at", exclude_hosts = "B\u00fccher.at"
      ),
      paste(
        "`keep_domains = \"EXAMPLE.com\"` does nothing:",
        "`exclude_domains = \"https://example.com/a\"` excludes it"
      ),
      enc2native(paste(
        "`keep_hosts = \"xn--bcher-kva.at\"` does nothing:",
        "`exclude_hosts = \"B\u00fccher.at\"` excludes it"
      ))
    )
    expect_filter_error(
      list(keep_hosts = "www.example.com", exclude_hosts = "example.com"),
      "`exclude_hosts = \"example.com\"` excludes it",
      rurl_params = list(www_handling = "strip")
    )
  })

  it("takes a kept domain with an excluded host, and two different hosts", {
    for (name in names(filtering)) {
      expect_equal(
        pages_left(
          name, keep_domains = "example.com", exclude_hosts = "blog.example.com"
        ),
        c("example.com/", "www.example.com/a")
      )
      expect_equal(
        pages_left(
          name, keep_hosts = c("example.com", "www.example.com"),
          exclude_hosts = "blog.example.com"
        ),
        c("example.com/", "www.example.com/a")
      )
    }
  })

  it("does not tie together hosts that have no domain", {
    for (name in names(filtering)) {
      expect_equal(
        pages_left(
          name, keep_hosts = c("localhost", "192.168.0.1"),
          exclude_domains = "example.com"
        ),
        c("192.168.0.1/e", "localhost/d")
      )
    }
  })
})

describe("what a filter covers", {
  example <- c("blog.example.com/b", "example.com/", "www.example.com/a")
  it("is the same in every function", {
    for (name in names(filtering)) {
      left <- function(...) pages_left(name, ...)
      expect_equal(left(keep_domains = "example.com"), example)
      expect_equal(left(keep_domains = "https://EXAMPLE.com/x"), example)
      expect_equal(
        left(keep_hosts = c("example.com", "www.example.com")), example[2:3]
      )
      # A domain minus one host.
      expect_equal(
        left(keep_domains = "example.com", exclude_hosts = "blog.example.com"),
        example[2:3]
      )
      # A domain plus a host elsewhere.
      expect_equal(
        left(keep_domains = "example.com", keep_hosts = "shop.example.net"),
        sort(c(example, "shop.example.net/c"))
      )
      expect_equal(
        left(exclude_domains = "example.com"), c("192.168.0.1/e", "localhost/d")
      )
    }
  })

  it("is everything for NULL and an empty vector", {
    for (name in names(filtering)) {
      everything <- pages_left(name)
      expect_length(everything, 6L)
      expect_equal(
        pages_left(
          name, keep_domains = character(0), keep_hosts = character(0),
          exclude_domains = NULL, exclude_hosts = character(0)
        ),
        everything
      )
    }
  })

  it("reads only the host of a URL, whatever its path and query hold", {
    for (value in c("https://example.com/search?q=*",
                    "https://example.com?tag=a,b",
                    "https://example.com/search?q=red, blue",
                    "https://example.com/?next=a,https://example.net/",
                    "https://example.com/a, b",
                    "https://us,er:p*ss@example.com/a,b")) {
      for (name in names(filtering)) {
        expect_identical(
          pages_left(name, exclude_hosts = value),
          pages_left(name, exclude_hosts = "example.com")
        )
      }
    }
  })

  it("accepts the schemes that the pages may have", {
    sockets <- data.frame(
      from = "ws://example.com/a", to = "ws://example.com/b"
    )
    kept <- filter_links_by_domain(
      sockets, keep_domains = "ws://example.com",
      rurl_params = list(scheme_acceptance = "general")
    )
    expect_identical(nrow(kept), 1L)
  })

  it("does not depend on the scheme policy for a bare value", {
    for (policy in c("infer", "require")) {
      params <- list(scheme_policy = policy)
      for (name in names(filtering)) {
        expect_equal(
          pages_left(name, keep_hosts = "example.com", rurl_params = params),
          character(0)
        )
        expect_equal(
          pages_left(name, keep_domains = "example.com", rurl_params = params),
          example
        )
        expect_equal(
          pages_left(name, keep_hosts = "localhost", rurl_params = params,
                     edges = data.frame(
                       from = "http://localhost/a",
                       to = c("http://localhost/b", "https://example.com/")
                     )),
          c("localhost/a", "localhost/b")
        )
      }
    }
  })

  it("reports the values under the names of the arguments", {
    report <- filter_links_by_domain(
      filter_edges, keep_domains = c("example.net", "EXAMPLE.com"),
      exclude_hosts = "blog.example.com", return_report = TRUE
    )$report
    expect_named(report, c(
      "rows_before", "rows_after", "rows_dropped", "keep_domains",
      "keep_hosts", "exclude_domains", "exclude_hosts"
    ))
    expect_equal(report$keep_domains, c("example.com", "example.net"))
    expect_equal(report$exclude_hosts, "blog.example.com")
    expect_equal(report$exclude_domains, character(0))
  })
})

describe("a host with an underscore", {
  edges <- data.frame(
    from = c(
      "https://my_site.example.com/a", "https://my_site.example.com/b",
      "https://www.a_b.co.uk/", "https://example.net/"
    ),
    to = c(
      "https://my_site.example.com/b", "https://example.com/",
      "https://a_b.co.uk/", "https://my_site.example.net/"
    )
  )
  site <- c("example.com/", "my_site.example.com/a", "my_site.example.com/b")
  other <- c("a_b.co.uk/", "www.a_b.co.uk/")

  it("belongs to its domain in every function", {
    for (name in names(filtering)) {
      left <- function(...) pages_left(name, ..., edges = edges)
      expect_equal(left(keep_domains = "example.com"), site, info = name)
      expect_equal(left(keep_domains = "a_b.co.uk"), other, info = name)
      expect_equal(
        left(exclude_domains = c("example.com", "example.net")), other,
        info = name
      )
      expect_equal(left(keep_hosts = "my_site.example.com"), site[2:3])
    }
  })

  it("is refused as a domain for the right reason", {
    expect_filter_error(
      list(keep_domains = "my_site.example.com"),
      "is one host. Use `keep_hosts = \"my_site.example.com\"`",
      "`keep_domains = \"example.com\"` for the domain and every subdomain"
    )
    expect_filter_error(
      list(exclude_domains = "my_site.ck"), "is a public suffix"
    )
    expect_filter_error(
      list(keep_domains = "my_site.example.notatld"),
      "is under no known public suffix"
    )
    expect_filter_error(
      list(keep_domains = "example.com", keep_hosts = "my_site.example.com"),
      "`keep_domains = \"example.com\"` covers it already"
    )
  })

  it("follows the suffix list section and the spelling of the crawl", {
    urls <- c("https://my_site.github.io/", "https://MY_shop.b\u00fccher.de/")
    links <- data.frame(from = urls, to = urls)
    kept <- function(...) filter_links_by_domain(links, ...)$from
    expect_equal(kept(keep_domains = "my_site.github.io"), urls[1])
    expect_equal(
      kept(keep_domains = "github.io", psl_section = "icann"), urls[1]
    )
    expect_equal(kept(keep_domains = "b\u00fccher.de"), urls[2])
  })

  it("keeps its own name under a wildcard suffix and in a long host", {
    urls <- paste0("https://", c(
      "www.a_b.sch.uk", "www.c_d.sch.uk",
      paste0(strrep("a_b.", 55), "example.com")
    ), "/")
    links <- data.frame(from = urls, to = urls)
    kept <- function(...) filter_links_by_domain(links, ...)$from
    expect_equal(kept(keep_domains = "www.a_b.sch.uk"), urls[1])
    expect_equal(kept(exclude_domains = "www.a_b.sch.uk"), urls[2:3])
    expect_equal(kept(keep_domains = "example.com"), urls[3])
  })
})
