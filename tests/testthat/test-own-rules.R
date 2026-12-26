# A redirect or canonical recorded for another spelling of a page (#80).

u <- function(x) paste0("https://s.test", x)
pairs <- function(from, to) data.frame(from = u(from), to = u(to))
score_of <- function(result) {
  stats::setNames(result$pagerank, sub(u(""), "", result$node_name))
}

describe("a redirect for a campaign address", {
  links <- pairs(c("/", "/", "/shop", "/offer"), c("/shop", "/offer", "/", "/"))
  campaign <- pairs("/?utm_source=mail", "/offer")
  # / links to the two others and they link back, so with d = 0.85
  #   home = 0.05 + 0.85 * (1 - home) and each other = (1 - home) / 2.
  home <- 0.9 / 1.85
  live <- c("/" = home, "/offer" = (1 - home) / 2, "/shop" = (1 - home) / 2)
  # With / folded into /offer only /offer and /shop are left.
  gone <- c("/offer" = 0.5, "/shop" = 0.5)

  it("leaves a page alone that answers itself", {
    for (rule in list(
      campaign, pairs("/#top", "/offer"),
      # Two campaigns are no contradiction of the page's.
      pairs(c("/?utm_source=a", "/?utm_source=b"), c("/offer", "/shop"))
    )) {
      expect_equal(score_of(pagerank(links, rule)), live)
      expect_equal(score_of(pagerank(links, canonicals_df = rule)), live)
      expect_setequal(
        hits(links, rule)$node_name, u(c("/", "/offer", "/shop"))
      )
      expect_setequal(
        unlist(resolve_links(links, rule)), u(c("/", "/offer", "/shop"))
      )
    }
  })

  it("counts for a page of which nothing else is known", {
    # Links lead to / but none comes from it. Then /offer gets them.
    into <- pairs(c("/shop", "/offer"), c("/", "/shop"))
    folded <- pairs(c("/shop", "/offer"), c("/offer", "/shop"))
    expect_equal(pagerank(into, campaign), pagerank(folded), ignore_attr = TRUE)
    expect_equal(
      resolve_links(into, campaign), resolve_links(folded), ignore_attr = TRUE
    )
  })

  it("is outranked by every kind of row that shows an answer", {
    into <- pairs(c("/shop", "/offer"), c("/", "/shop"))
    counts <- function(...) {
      !(u("/") %in% suppressWarnings(pagerank(into, campaign, ...))$node_name)
    }
    status <- function(code, url = "/") {
      data.frame(url = u(url), status_code = code)
    }
    state <- function(status, url = "/") {
      data.frame(url = u(url), indexability_status = status)
    }
    expect_true(counts())
    for (code in list(200, "404", 503L)) {
      expect_false(counts(status_df = status(code)))
    }
    for (code in list(301, "308", 0, NA, "")) {
      expect_true(counts(status_df = status(code)))
    }
    expect_true(counts(status_df = status(200, "/?utm_source=mail")))
    for (x in list("", NA, "noindex", "Canonicalised")) {
      expect_false(counts(indexability_df = state(x)))
    }
    for (x in list("Redirected", "Blocked by robots.txt")) {
      expect_true(counts(indexability_df = state(x)))
    }
    expect_false(counts(canonicals_df = pairs("/", "/")))
    blank <- data.frame(from = u("/"), to = "")
    expect_false(counts(canonicals_df = blank))
  })

  it("counts when only the host is written another way", {
    for (address in c(
      "https://S.test/", "https://s.test", "HTTPS://s.test:443/"
    )) {
      rule <- data.frame(from = address, to = u("/offer"))
      expect_equal(score_of(pagerank(links, rule)), gone)
      expect_error(
        pagerank(links, rbind(rule, pairs("/", "/shop"))), "/shop"
      )
    }
  })

  it("counts for the same address, however it is written", {
    into <- function(page) {
      data.frame(
        from = c(page, u(c("/offer", "/shop"))),
        to = c(u("/shop"), page, u("/offer"))
      )
    }
    expect_folds <- function(address, page, folds = TRUE, ...) {
      rule <- data.frame(from = address, to = u("/shop"))
      result <- pagerank(into(page), rule, ...)
      expect_identical(nrow(result), if (folds) 2L else 3L, info = address)
    }
    expect_folds(u("/x "), u("/x"))
    expect_folds(u("/a b"), u("/a%20b"))
    expect_folds(u("/old/../x"), u("/x"))
    expect_folds("s.test/x", "http://s.test/x")
    expect_folds("https://m\u00fcnchen.test/x", "https://xn--mnchen-3ya.test/x")
    # So it is when an option renames the page.
    strip_slash <- list(trailing_slash_handling = "strip")
    expect_folds("https://S.TEST/x/", u("/x/"), rurl_params = strip_slash)
    expect_folds(u("/x/ "), u("/x/"), rurl_params = strip_slash)
    expect_folds(u("/x/#top"), u("/x/"), FALSE, rurl_params = strip_slash)
    # A page name without a scheme stands for both.
    strip_scheme <- list(protocol_handling = "strip")
    expect_folds(u("/x"), "s.test/x", rurl_params = strip_scheme)
    expect_folds(u("/x#top"), "s.test/x", FALSE, rurl_params = strip_scheme)
    # These are other addresses.
    expect_folds(u("/x?utm_source=mail"), u("/x"), folds = FALSE)
    expect_folds(u("/x#top"), u("/x"), folds = FALSE)
  })

  it("gives way to the page's own redirect", {
    rules <- rbind(campaign, pairs("/", "/shop"))
    into <- pairs(c("/shop", "/offer"), c("/offer", "/"))
    expect_equal(
      pagerank(into, rules), pagerank(into, pairs("/", "/shop")),
      ignore_attr = TRUE
    )
    # A canonical of the campaign address is no conflict with it either.
    expect_equal(
      pagerank(
        into, pairs("/", "/shop"), canonicals_df = campaign,
        fold_rules = fold_rules(conflicts = "canonical_wins")
      ),
      pagerank(into, pairs("/", "/shop")), ignore_attr = TRUE
    )
  })

  it("holds for pages whose name no address has", {
    # The name of /s?q=a+b escapes the plus, so no row has it exactly.
    links <- pairs(
      c("/s?q=a+b", "/", "/offer"), c("/", "/s?q=a+b", "/s?q=a+b")
    )
    rule <- pairs("/s?q=a+b&utm_source=mail", "/offer")
    expect_equal(
      pagerank(links, rule), pagerank(links), ignore_attr = TRUE
    )
    own <- pairs("/s?q=a+b", "/offer")
    expect_equal(nrow(pagerank(links, own)), 2L)
    # Without another sign of the page, the rule counts.
    expect_equal(nrow(pagerank(links[2:3, ], rule)), 2L)
  })

  it("changes nothing when URLs stay as they are", {
    expect_setequal(
      pagerank(links, campaign, clean_urls = FALSE)$node_name,
      u(c("/", "/offer", "/shop"))
    )
  })
})

describe("the own-row rule in the functions around pagerank()", {
  int <- data.frame(
    Address = u(c("/", "/?utm_source=mail", "/offer", "/shop")),
    `Status Code` = c(200, 302, 200, 200),
    `Redirect URL` = c("", u("/offer"), "", ""), check.names = FALSE
  )
  lnk <- data.frame(
    Type = "Hyperlink", Source = u(c("/", "/", "/shop", "/offer")),
    Destination = u(c("/shop", "/offer", "/", "/")), Follow = "true"
  )

  it("keeps the home page of a crawl with a campaign address", {
    result <- pagerank_screaming_frog(screaming_frog_bundle(int, lnk))
    expect_equal(
      score_of(result)[c("/", "/offer", "/shop")],
      c("/" = 0.9 / 1.85, "/offer" = 0.475 / 1.85, "/shop" = 0.475 / 1.85)
    )
  })

  it("settles the rules of a crawl before a change", {
    links <- pairs(
      c("/", "/", "/shop", "/offer", "/shop"),
      c("/shop", "/offer", "/", "/", "/offer")
    )
    campaign <- pairs("/?utm_source=mail", "/offer")
    # Without its links, / shows no answer any more. It is still the same page.
    change <- simulate_changes(
      links, redirects_df = campaign,
      remove_links_df = pairs(c("/", "/"), c("/shop", "/offer"))
    )
    plain <- simulate_changes(
      links, remove_links_df = pairs(c("/", "/"), c("/shop", "/offer"))
    )
    expect_equal(change, plain, ignore_attr = TRUE)
    expect_true(u("/") %in% change$node_name)
    # A redirect that the change brings counts, whatever its spelling.
    moved <- simulate_changes(links, redirect_urls_df = campaign)
    expect_true(is.na(moved$pagerank_proposed[moved$node_name == u("/")]))
  })
})
