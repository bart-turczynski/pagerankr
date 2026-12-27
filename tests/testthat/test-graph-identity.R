test_that("URL variants join before redirects and duplicate weighting", {
  source_url <- "https://source.example.org/"
  variants <- c(
    "http://example.com/a", "//example.com/a", "example.com/a",
    "EXAMPLE.com/a?utm_source=x", "http://EXAMPLE.com:80/a?utm_source=x"
  )
  other <- "http://example.com/a%2Fb"
  edges <- data.frame(from = source_url, to = c(variants, other), w = 1:6)
  expect_identical(clean_url_columns(edges)$to, c(rep(variants[1], 5), other))

  redirects <- data.frame(from = "//EXAMPLE.com/a", to = "example.com/b")
  target <- "http://example.com/b"
  control <- data.frame(from = source_url, to = c(target, other))
  cases <- list(
    list(policy = "collapse", weights = c(1, 1)),
    list(policy = "count_instances", weights = c(5, 1)),
    list(policy = "collapse", weight_col = "w", weights = c(5, 6)),
    list(policy = "count_instances", weight_col = "w", weights = c(15, 6))
  )
  for (case in cases) {
    actual <- pagerank(
      edges, redirects_df = redirects, duplicate_edge_policy = case$policy,
      weight_col = case$weight_col
    )
    control$weight <- case$weights
    reference <- pagerank(
      control, clean_urls = FALSE, weight_col = "weight"
    )
    expect_identical(actual$node_name, reference$node_name)
    expect_equal(actual$pagerank, reference$pagerank, tolerance = 1e-10)
    if (case$policy == "count_instances") {
      dup <- attr(actual, "transition_audit")$duplicates$duplicate_edges
      expect_identical(dup$to, target)
      expect_equal(dup$instance_count, 5)
      expect_equal(dup$effective_weight, case$weights[1])
    }
  }
})

test_that("web defaults retain opaque nodes and respect explicit options", {
  urls <- c(
    "ws://EXAMPLE.com:80/a", "mailto:User@Example.com", "/a", "B",
    "ftp://EXAMPLE.com:21/a", "//EXAMPLE.com/a", "example.com/a", NA
  )
  clean <- function(...) {
    clean_url_columns(data.frame(url = urls), "url", ...)$url
  }
  expect_identical(clean(), c(
    urls[1:4], "ftp://example.com/a", rep("http://example.com/a", 2), NA
  ))
  expect_identical(clean(scheme_policy = "require")[7], urls[7])
  expect_identical(clean(scheme_relative_handling = "error")[6], urls[6])
  kept <- rurl::get_clean_url(
    urls[6], url_standard = "whatwg", scheme_relative_handling = "keep",
    scheme_policy = "infer", scheme_acceptance = "web"
  )
  expect_identical(
    clean(scheme_relative_handling = "keep")[6],
    if (is.na(kept)) urls[6] else unname(kept)
  )
  expect_identical(
    clean(scheme_relative_handling = "https")[6], "https://example.com/a"
  )
  expect_identical(
    clean(scheme_acceptance = "general")[1], "ws://example.com/a"
  )
})

test_that("explicit NULL scheme options survive repeated graph preparation", {
  edges <- data.frame(
    from = "https://example.com/a",
    to = c("//example.com/b", "example.com/c", "ws://EXAMPLE.com:80/d")
  )
  for (params in list(
    list(scheme_relative_handling = NULL), list(scheme_policy = NULL),
    list(scheme_acceptance = NULL)
  )) {
    cleaned <- do.call(clean_url_columns, c(list(edges), params))
    pr <- pagerank(edges, rurl_params = params)
    expect_setequal(pr$node_name, c(cleaned$from, cleaned$to))
  }
})

test_that("filter keys follow the cleaned host for raw and cleaned endpoints", {
  links <- data.frame(
    from = "//www.example.com/a",
    to = c("www.example.com/b", "https://sub.example.com/b", "other.org/b"),
    id = 1:3
  )
  for (prefix in c("", "https://")) {
    domain <- paste0(prefix, "example.com")
    third <- paste0(prefix, "other.org")
    for (params in list(
      list(www_handling = "strip"),
      list(www_handling = "strip", subdomain_levels_to_keep = 0L)
    )) {
      cleaned <- do.call(clean_url_columns, c(list(links), params))
      expected <- if (is.null(params$subdomain_levels_to_keep)) 1L else 1:2
      for (input in list(links, cleaned)) {
        filter <- function(...) {
          filter_links_by_domain(input, rurl_params = params, ...)$id
        }
        expect_identical(filter(keep_hosts = domain), expected)
        expect_identical(filter(exclude_hosts = third), 1:2)
        expect_identical(filter(keep_domains = domain), 1:2)
        expect_identical(filter(exclude_domains = third), 1:2)
      }
    }
  }
})

test_that("stripping protocols does not invalidate admitted hosts", {
  links <- data.frame(
    from = "https://www.example.com/a",
    to = c("https://example.com/b", "https://other.org/b", "example.com/c")
  )
  out <- filter_links_by_domain(
    links, keep_hosts = "https://example.com",
    rurl_params = list(
      scheme_policy = "require", protocol_handling = "strip",
      www_handling = "strip"
    )
  )
  expect_identical(out$to, links$to[1])
})

test_that("scoring filters strip a host as often as rurl does", {
  links <- data.frame(
    from = "https://www.www.example.com/a",
    to = c("https://www.www.example.com/b", "https://www.example.com/b")
  )
  params <- list(www_handling = "strip")
  host <- "www.www.example.com"
  # A rurl that strips every `www.` gives both links one host.
  one_host <- rurl_strip_www_www() == "https://example.com/"
  filtered <- filter_links_by_domain(
    links, keep_hosts = host, rurl_params = params
  )
  expect_identical(filtered$to, if (one_host) links$to else links$to[1])
  cleaned <- clean_url_columns(links, www_handling = "strip")
  # Already projected inputs and selectors need no further www stripping.
  once <- filter_links_by_domain(
    cleaned, keep_hosts = if (one_host) "example.com" else "www.example.com"
  )
  expect_identical(once$to, if (one_host) cleaned$to else cleaned$to[1])
  expected <- paste0(rurl_strip_www_www(), c("a", "b"))
  for (score in list(pagerank, hits, salsa)) {
    kept <- score(links, keep_hosts = host, rurl_params = params)
    expect_setequal(kept$node_name, expected)
    excluded <- score(
      links, exclude_hosts = "example.com", rurl_params = params
    )
    left <- if (one_host) character(0) else expected
    expect_setequal(excluded$node_name, left)
  }
})

test_that("unused folds cannot make an opaque endpoint pass a host filter", {
  links <- data.frame(
    from = "https://example.com/a",
    to = c("example.com/b", "https://example.com/c")
  )
  params <- list(scheme_policy = "require", protocol_handling = "strip")
  unused <- data.frame(from = "https://old.org/x", to = "https://example.com/b")
  for (score in list(pagerank, hits, salsa)) {
    run <- function(...) {
      score(
        links, keep_hosts = "https://example.com", rurl_params = params, ...
      )$node_name
    }
    expected <- c("example.com/a", "example.com/c")
    expect_setequal(run(), expected)
    expect_setequal(run(redirects_df = unused), expected)
    expect_setequal(run(canonicals_df = unused), expected)
  }
})

test_that("discarded mappings cannot supply a host for an opaque node", {
  links <- data.frame(
    from = "https://example.com/a",
    to = c("example.com/b", "https://example.com/c")
  )
  chosen <- data.frame(from = links$to[2], to = "https://example.com/d")
  ignored <- data.frame(from = links$to[2], to = "https://example.com/b")
  params <- list(scheme_policy = "require", protocol_handling = "strip")
  for (score in list(pagerank, hits, salsa)) {
    run <- function(...) {
      score(
        links, keep_hosts = "https://example.com", rurl_params = params, ...
      )$node_name
    }
    expected <- c("example.com/a", "example.com/d")
    expect_setequal(
      run(redirects_df = chosen, canonicals_df = ignored), expected
    )
    expect_setequal(
      run(redirects_df = rbind(chosen, ignored),
          fold_rules = fold_rules(duplicates = "first_wins")),
      expected
    )
    # Both routes end on the same key. Only the rejected route gives
    # that key a parseable authority.
    routes <- data.frame(
      from = c(links$to[2], links$to[2], chosen$to),
      to = c(links$to[1], chosen$to, ignored$to)
    )
    expect_length(
      run(
        redirects_df = routes,
        fold_rules = fold_rules(duplicates = "first_wins")
      ), 0L
    )
  }
})

test_that("a computed www policy is shared by cleaning and filtering", {
  links <- data.frame(
    from = "https://www.example.com/a", to = "https://example.com/b"
  )
  state <- new.env()
  state$calls <- 0L
  policy <- function() {
    state$calls <- state$calls + 1L
    if (state$calls == 1L) "strip" else "none"
  }
  result <- pagerank(
    links, keep_hosts = "example.com",
    rurl_params = list(www_handling = as.call(list(policy)))
  )
  expect_identical(state$calls, 1L)
  expect_setequal(
    result$node_name, paste0("https://example.com/", c("a", "b"))
  )
})

test_that("unfiltered scoring skips the original URL lookup", {
  local_mocked_bindings(
    .readable_urls = function(...) stop("unexpected filter lookup")
  )
  links <- data.frame(
    from = "https://example.com/a", to = "https://example.com/b"
  )
  for (score in list(pagerank, hits, salsa)) {
    result <- score(links, rurl_params = list(protocol_handling = "strip"))
    expect_setequal(result$node_name, c("example.com/a", "example.com/b"))
  }
})

test_that("a stripped single-label host still restricts the edge list", {
  links <- data.frame(
    from = "https://intranet/a",
    to = c("https://intranet/b", "https://other.org/b")
  )
  out <- filter_links_by_domain(
    links, keep_hosts = "https://intranet",
    rurl_params = list(protocol_handling = "strip", www_handling = "strip")
  )
  expect_identical(out$to, links$to[1])
})

test_that("scoring filters stripped keys using their admitted URLs", {
  for (host in c("intranet", "example.com")) {
    prefix <- if (host == "intranet") "//" else "https://"
    links <- data.frame(
      from = paste0(prefix, host, "/a"),
      to = c("https://old.org/b", "https://other.org/b")
    )
    redirects <- data.frame(
      from = c("https://old.org/b", "https://old.org/c"),
      to = c("https://old.org/c", paste0(prefix, host, "/b"))
    )
    params <- list(protocol_handling = "strip", www_handling = "strip")
    if (host == "example.com") params$scheme_policy <- "require"
    for (score in list(pagerank, hits, salsa)) {
      out <- score(
        links, redirects_df = redirects, keep_hosts = paste0("https://", host),
        rurl_params = params
      )
      expect_setequal(out$node_name, paste0(host, c("/a", "/b")))
    }
  }
})

test_that("computed stripping and abbreviated scheme options work", {
  links <- data.frame(
    from = "https://www.example.org/a",
    to = c("https://example.org/b", "https://other.org/b")
  )
  out <- filter_links_by_domain(
    links, keep_hosts = "https://example.org",
    rurl_params = list(
      protocol_handling = quote(paste0("str", "ip")),
      scheme_policy = "require", www_handling = "strip"
    )
  )
  expect_identical(out$to, links$to[1])
  bare <- data.frame(from = "example.org/a", to = "ws://EXAMPLE.org:80/b")
  expect_identical(
    clean_url_columns(bare, scheme_pol = "require", scheme_acc = "web"),
    bare
  )
})

test_that("a subdomain limit alone scopes hosts by their cleaned spelling", {
  links <- data.frame(
    from = "https://sub.example.com/a",
    to = c("https://example.com/b", "https://other.org/b")
  )
  out <- filter_links_by_domain(
    links, keep_hosts = "https://example.com",
    rurl_params = list(subdomain_levels_to_keep = 0L)
  )
  expect_identical(out$to, links$to[1])
})

test_that("IDN selectors include just the equivalent host after www removal", {
  links <- data.frame(
    from = "https://www.m\u00fcnchen.de/a",
    to = c("//xn--mnchen-3ya.de/b", "other.de/b")
  )
  for (host in c("m\u00fcnchen.de", "https://www.xn--mnchen-3ya.de")) {
    out <- filter_links_by_domain(
      links, keep_hosts = host, rurl_params = list(www_handling = "strip")
    )
    expect_identical(out$to, links$to[1])
  }
})
