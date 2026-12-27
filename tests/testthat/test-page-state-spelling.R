# Rows of `indexability_df` and `status_df` spelled differently from the page
# they describe. The page's own row decides, other spellings only stand in.

home <- "https://example.com/"
page <- "https://example.com/x"
state_edges <- data.frame(
  from = c(home, page, "https://example.com/y"),
  to = c(page, "https://example.com/y", home)
)

# The value a table needs to put a page in each state.
state_values <- list(
  noindex = "noindex",
  robots_blocked = "Blocked by robots.txt",
  response_dead = 404L
)

score_states <- function(urls, values, edges = state_edges, ...) {
  if (is.character(values)) {
    table <- data.frame(url = urls, indexability_status = values)
    pagerank(edges, indexability_df = table, ...)
  } else {
    table <- data.frame(url = urls, status_code = values)
    pagerank(edges, status_df = table, ...)
  }
}

# The name of a page as the installed rurl spells it, which differs by version.
name_of <- function(url, params = list()) {
  .name_pages(url, .page_naming(TRUE, params))$page
}

state_of <- function(result, node = page) {
  result$page_state[result$node_name == node]
}

# Everything but the row names of the crawl tables is the same call.
expect_same_scores <- function(object, expected) {
  expect_identical(object$node_name, expected$node_name)
  expect_equal(object$pagerank, expected$pagerank)
  expect_identical(object$page_state, expected$page_state)
  expect_equal(object$wasted_mass, expected$wasted_mass)
}

describe("page states given under another spelling", {
  spellings <- c(
    "https://EXAMPLE.com:443/x", "https://example.com/x#top",
    "https://example.com/x?utm_source=a"
  )
  for (state in names(state_values)) {
    value <- state_values[[state]]
    it(paste("applies", state, "whatever the spelling"), {
      expected <- score_states(page, value)
      expect_equal(state_of(expected), state)
      for (spelling in spellings) {
        expect_same_scores(score_states(spelling, value), expected)
      }
      expect_same_scores(
        score_states("https://example.com", value), score_states(home, value)
      )
    })

    it(paste("counts only the exact spelling of", state, "without cleaning"), {
      raw <- score_states(c(page, spellings), rep(value, 4L),
        clean_urls = FALSE)
      expect_same_scores(raw, score_states(page, value))
      others <- score_states(spellings, rep(value, 3L), clean_urls = FALSE)
      expect_equal(state_of(others), "live")
    })
  }

  it("gives the scores of the ticket's small graph", {
    result <- score_states("https://example.com/x#top", "noindex")
    expect_equal(state_of(result), "noindex")
    live <- score_states(home, "")
    expect_equal(
      live$pagerank[live$node_name == page], 1 / 3, tolerance = 1e-8
    )
    expect_equal(
      result$pagerank[result$node_name == page], 0.1179375, tolerance = 1e-8
    )
  })

  it("counts a page once in the audit under several spellings", {
    result <- score_states(spellings, rep("Blocked by robots.txt", 3L))
    expect_equal(
      attr(result, "transition_audit")$dropped$n_robots_blocked, 1L
    )
  })
})

describe("a page with rows under several spellings", {
  variant <- "https://example.com/x?utm_source=a"
  good <- list(noindex = "", robots_blocked = NA_character_,
               response_dead = 200L)
  for (state in names(state_values)) {
    bad_value <- state_values[[state]]
    good_value <- good[[state]]
    it(paste("follows its own row, not a variant, for", state), {
      urls <- c(page, variant)
      for (rows in list(1:2, 2:1)) {
        cleared <- score_states(urls[rows], c(good_value, bad_value)[rows])
        expect_equal(state_of(cleared), "live")
        kept <- score_states(urls[rows], c(bad_value, good_value)[rows])
        expect_equal(state_of(kept), state)
      }
    })

    it(paste("applies the worst of several variants for", state), {
      urls <- c(variant, "https://example.com/x#top")
      for (rows in list(1:2, 2:1)) {
        result <- score_states(urls[rows], c(good_value, bad_value)[rows])
        expect_equal(state_of(result), state)
      }
    })
  }

  # Scores a page known by `url` under the given table rows.
  rows_state <- function(url, urls, values, params = list()) {
    name <- name_of(url, params)
    edges <- data.frame(from = c(home, url), to = c(url, home))
    state_of(suppressMessages(
      score_states(urls, values, edges, rurl_params = params)
    ), name)
  }
  tracked_copy <- function(url) {
    paste0(url, if (grepl("?", url, fixed = TRUE)) "&" else "?", "utm_source=a")
  }

  # Each row's address is normal, yet cleaning can give its page another name.
  rewritten <- list(
    list("https://example.com/s?q=red+shoes"),
    list("https://example.com/s?f[color]=red"),
    list("https://example.com/s?q=what+is+it?"),
    list("https://example.com/a?print"),
    list("https://example.com/s?q=caf%c3%a9"),
    list("https://example.com/s?q=caf\u00e9"),
    list("https://example.com/s?q=a%2fb"),
    list("https://example.com/s?a=1&&b=2"),
    list("https://example.com/s?&q=1&"),
    list("https://example.com/%7Eme/s?q=a+b"),
    list("https://example.com/a b"),
    list("example.com/x"),
    list("//example.com/x"),
    list("https://b\u00fccher.example.com/x"),
    list("https://www.example.com/x", list(www_handling = "strip")),
    list("https://www.www.example.com/x", list(www_handling = "strip")),
    list(page, list(protocol_handling = "strip")),
    list("https://example.com/x/", list(trailing_slash_handling = "strip")),
    list("https://example.com/x/index.html",
         list(index_page_handling = "strip")),
    list("https://example.com/x?b=1&a=2", list(sort_params = TRUE)),
    list("https://example.com:8080/x", list(port_handling = "exclude")),
    list("https://example.com/X",
         list(url_standard = NULL, case_handling = "lower")),
    list("https://a.b.example.com/x", list(subdomain_levels_to_keep = 0)),
    list("https://example.com/x?a=b+c",
         list(query_handling = "allow", params_keep = "a"))
  )
  for (case in rewritten) {
    url <- case[[1]]
    params <- if (length(case) > 1L) case[[2]] else list()
    label <- paste(c(encodeString(url), names(params)), collapse = " with ")
    it(paste("knows the own row of", label), {
      name <- name_of(url, params)
      for (state in names(state_values)) {
        values <- c(good[[state]], state_values[[state]])
        # The tracked copy loses to the normal address, in any order.
        rows <- c(url, tracked_copy(url))
        expect_equal(rows_state(url, rows, values, params), "live")
        expect_equal(rows_state(url, rev(rows), rev(values), params), "live")
        expect_equal(rows_state(url, rev(rows), values, params), state)
        # The exact name beats the normal address, whichever is worse. For
        # `www.www.` a row with that name is about another page.
        if (name != url && !startsWith(url, "https://www.www.")) {
          rows <- c(name, url)
          expect_equal(rows_state(url, rows, values, params), "live")
          expect_equal(rows_state(url, rev(rows), values, params), state)
        }
        # Without an own row, the worst one still applies.
        rows <- paste0(c(tracked_copy(url), url), "#top")
        expect_equal(rows_state(url, rows, values, params), state)
      }
    })
  }

  it("tries addresses that cleaning rewrites", {
    skip_on_cran() # a later rurl can leave more of them as they are
    unchanged <- Filter(function(case) {
      params <- if (length(case) > 1L) case[[2]] else list()
      name_of(case[[1]], params) == case[[1]]
    }, rewritten)
    # A later rurl leaves these queries alone (rurl#82, rurl#134).
    expect_identical(
      vapply(unchanged, `[[`, "", 1L),
      if (rurl_keeps_query_text()) {
        c(
          "https://example.com/s?q=red+shoes",
          "https://example.com/s?f[color]=red",
          "https://example.com/s?q=what+is+it?",
          "https://example.com/a?print",
          "https://example.com/s?q=caf%c3%a9",
          "https://example.com/s?q=a%2fb",
          "https://example.com/%7Eme/s?q=a+b",
          "https://example.com/x?a=b+c"
        )
      } else {
        character(0)
      }
    )
  })

  it("names a page with a plus sign in its query as the installed rurl does", {
    plus <- "https://example.com/s?q=a+b"
    expect_identical(name_of(plus), rurl_name_of_plus())
    # An escaped plus sign is the same character in both versions.
    expect_identical(
      name_of("https://example.com/s?q=a%2Bb"), "https://example.com/s?q=a%2Bb"
    )
  })

  it("applies the worst of several own rows", {
    # Two addresses of a page whose name is a third one: \u00e9 gets encoded.
    query <- paste0("https://example.com/s?", c("", "&"), "q=caf\u00e9")
    for (values in list(c("", "noindex"), c("noindex", ""))) {
      expect_equal(rows_state(query[1], query, values), "noindex")
    }
  })

  it("takes no second spelling of an address for the page's own", {
    drop <- list(query_handling = "drop")
    # A row in good order, and the page it is another spelling of.
    others <- list(
      list("https://example.com/x?q=%61", "https://example.com/x?q=a"),
      list("https://EXAMPLE.com/x", page),
      list("HTTPS://example.com/x", page),
      list("https://example.com:443/x", page),
      list("https://example.com/x#top", page),
      list("https://user:pw@example.com/x", page),
      list(" https://example.com/x", page),
      list("https://example.com/x?q=a ", "https://example.com/x?q=a"),
      list("https://example.com/x\n", page),
      list("https://example.com/a/../x", page),
      list("https://example.com/x?", page),
      list("https://example.com", home),
      list("https://example.com/x?q=a", page, drop),
      list("https://example.com/x?q=", page,
           list(empty_param_handling = "drop"))
    )
    for (case in others) {
      params <- if (length(case) > 2L) case[[3]] else list()
      bad <- sub("https://example.com", "https://EXAMPLE.com:443", case[[2]],
                 fixed = TRUE)
      node <- "https://example.com/y"
      edges <- data.frame(from = c(case[[2]], node), to = c(node, case[[2]]))
      result <- score_states(
        c(case[[1]], bad), c(200L, 404L), edges, rurl_params = params
      )
      expect_equal(
        state_of(result, case[[2]]), "response_dead", info = case[[1]]
      )
    }
  })

  it("uses only named crawl rows to set page states and scores", {
    edges <- data.frame(from = c("NA", "A", "\u00e9"), to = c("A", "NA", "A"))
    by_name <- function(x) stats::setNames(x$pagerank, x$node_name)
    for (value in state_values) {
      expected <- score_states("\u00e9", value, edges, clean_urls = FALSE)
      actual <- score_states(c(NA, "\u00e9"), value, edges, clean_urls = FALSE)
      expect_identical(actual$node_name, expected$node_name)
      expect_identical(actual$page_state, expected$page_state)
      expect_equal(by_name(actual)[expected$node_name], by_name(expected))
    }
  })

  it("reads tables with missing, empty and badly encoded URLs", {
    broken <- "https://example.com/caf\xe9"
    marked <- paste0(broken, "/")
    Encoding(marked) <- "bytes"
    urls <- c(
      NA, marked, broken,
      paste0(broken, "?q=\xe9+a"), paste0(broken, "?q=a#top"),
      "https://example.com/s?q=a+b", "https://example.com/s?q=a+b&utm_source=a"
    )
    edges <- data.frame(from = c(home, urls[6]), to = c(urls[6], home))
    node <- name_of(urls[6])
    for (bad in list(1:5, 7L, c(1:5, 7L))) {
      values <- replace(rep("", 7L), bad, "noindex")
      empty <- replace(urls, 2L, "")
      for (rows in list(urls, empty, factor(empty))) {
        expect_equal(state_of(score_states(rows, values, edges), node), "live")
      }
    }
    result <- score_states(urls, replace(rep(200L, 7L), 1:6, 404L), edges)
    expect_equal(state_of(result, node), "response_dead")
  })

  it("cleans the unflagged rows only for a page without its exact row", {
    cleaned <- new.env()
    local_mocked_bindings(.clean_one_url_column = function(column, ...) {
      cleaned$urls <- c(cleaned$urls, column)
      sub("[?]utm_source=a$", "", column)
    })
    clean <- "https://example.com/other"
    worst <- function(urls) {
      severity <- c(1L, rep(0L, length(urls) - 1L))
      .worst_row_per_page(urls, severity, .page_naming(TRUE))
    }
    expect_length(worst(c(variant, page, clean))$page, 0L)
    expect_false(clean %in% cleaned$urls)
    expect_equal(worst(c(variant, clean))$page, page)
    expect_true(clean %in% cleaned$urls)
  })

  it("finds the own row when a row of another page has the page's name", {
    # With `www.` dropped, the first row is about example.com/x.
    strip <- list(www_handling = "strip")
    url <- "https://www.www.example.com/x"
    edges <- data.frame(from = c(home, url), to = c(url, home))
    result <- score_states(
      c("https://www.example.com/x", url, paste0(url, "?utm_source=a")),
      c("", "", "noindex"), edges, rurl_params = strip
    )
    expect_equal(state_of(result, paste0(rurl_strip_www_www(), "x")), "live")
  })

  it("puts robots.txt before noindex within the rows that count", {
    variants <- c(variant, "https://example.com/x#top")
    both <- c("noindex", "Blocked by robots.txt")
    for (rows in list(1:2, 2:1)) {
      expect_equal(
        state_of(score_states(variants[rows], both[rows])), "robots_blocked"
      )
      expect_equal(
        state_of(score_states(rep(page, 2L), both[rows])), "robots_blocked"
      )
    }
    # The own row still beats a variant with the worse state.
    expect_equal(state_of(score_states(c(page, variant), both)), "noindex")
  })

  it("lets a status row without a readable code say nothing", {
    expect_equal(
      state_of(score_states(c(page, variant), c(NA, 404L))), "response_dead"
    )
    expect_equal(state_of(score_states(page, NA_integer_)), "live")
  })

  it("keeps a removed page dead whatever rows the crawl has for it", {
    for (removed in c(page, "https://EXAMPLE.com/x#top")) {
      result <- simulate_changes(
        state_edges, remove_urls = removed,
        status_df = data.frame(
          url = c(page, variant, home), status_code = 200L
        )
      )
      expect_equal(state_of(attr(result, "proposed")), "response_dead")
    }
  })

  it("keeps a removed page dead and in the result beside a blocked row", {
    crawl <- data.frame(
      url = c(paste0(page, "#top"), home),
      indexability_status = c("Blocked by robots.txt", "noindex")
    )
    for (action in c("show", "vanish")) {
      result <- simulate_changes(
        state_edges, remove_urls = page, indexability_df = crawl,
        robots_blocked_action = action
      )
      expect_equal(state_of(attr(result, "proposed")), "response_dead")
      expect_equal(state_of(attr(result, "proposed"), home), "noindex")
      expect_equal(
        result$node_status[result$node_name == page], "removed-dead"
      )
    }
  })
})

describe("page states in a Screaming Frog bundle", {
  bundle_with <- function(address, status, code) {
    screaming_frog_bundle(
      data.frame(
        Address = address, `Indexability Status` = status,
        `Status Code` = code, check.names = FALSE
      ),
      data.frame(
        Type = "Hyperlink", Source = state_edges$from,
        Destination = state_edges$to, Follow = "TRUE", check.names = FALSE
      ),
      "all_outlinks"
    )
  }
  variant <- "https://example.com/x?utm_source=a"

  it("matches a differently spelled row", {
    noindex <- pagerank_screaming_frog(
      bundle_with(c(home, "https://EXAMPLE.com:443/x"), c("", "noindex"),
                  c("200", "200"))
    )
    expect_equal(state_of(noindex), "noindex")
  })

  it("lets the page's own row win over a tracked variant", {
    live <- pagerank_screaming_frog(
      bundle_with(c(home, page, variant), c("", "", "noindex"),
                  c("200", "200", "404"))
    )
    expect_equal(state_of(live), "live")
    bad <- pagerank_screaming_frog(
      bundle_with(c(home, page, variant), c("", "noindex", ""), "200")
    )
    expect_equal(state_of(bad), "noindex")
  })
})
