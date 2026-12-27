# The way that folding takes, and those who read it (#43).

pairs_of <- function(...) {
  steps <- strsplit(c(...), ">", fixed = TRUE)
  data.frame(from = vapply(steps, `[`, "", 1L), to = vapply(steps, `[`, "", 2L))
}
every_rule <- lapply(.fold_rule_choices(), identity)

describe("audit_fold() against the fold that scoring uses (#43)", {
  # Random tables with several targets, chains, loops within a signal and
  # across both, and pages in both tables.
  tables <- lapply(1:4, function(seed) {
    set.seed(seed)
    draw <- function(n) {
      data.frame(
        from = sample(letters[1:7], n, TRUE), to = sample(letters[1:9], n, TRUE)
      )
    }
    list(redirects = draw(5L), canonicals = draw(4L))
  })
  plain <- function(fold) {
    data.frame(from = fold$from, to = fold$to, signal = fold$signal)
  }

  it("ends every page where scoring does, under every rule", {
    links <- data.frame(from = letters[1:9], to = letters[c(2:9, 1)])
    rules <- expand.grid(
      every_rule[c("duplicates", "loops", "conflicts")],
      stringsAsFactors = FALSE
    )
    # The canonical rules take the other choices in turn.
    pick <- function(name, shift) {
      choices <- every_rule[[name]]
      choices[(seq_len(nrow(rules)) + shift) %% length(choices) + 1L]
    }
    rules$canonical_duplicates <- pick("canonical_duplicates", 1L)
    rules$canonical_loops <- pick("canonical_loops", 0L)
    stopped <- 0L

    for (i in seq_len(nrow(rules))) {
      asked <- do.call(fold_rules, as.list(rules[i, ]))
      scorings <- 1L
      for (table in tables) {
        audit <- audit_fold(
          table$redirects, table$canonicals, fold_rules = asked
        )
        fold <- tryCatch(
          build_fold_map(table$redirects, table$canonicals, fold_rules = asked),
          error = identity
        )
        # It names a problem exactly when scoring stops.
        expect_identical(length(audit$problems) > 0L, inherits(fold, "error"))
        if (inherits(fold, "error")) {
          stopped <- stopped + 1L
          expect_true(anyNA(audit$fold_map$to))
          next
        }
        expect_identical(audit$fold_map, plain(fold))
        expect_identical(audit$conflicts, attr(fold, "conflicts"))
        expect_identical(
          audit$ignored_canonicals, attr(fold, "ignored_canonicals")
        )
        if (scorings > 0L) {
          scorings <- scorings - 1L
          scored <- suppressMessages(pagerank(
            links, table$redirects, table$canonicals,
            fold_rules = asked, clean_urls = FALSE, self_loops = "keep"
          ))
          ends <- audit$fold_map$to[match(letters[1:9], audit$fold_map$from)]
          ends[is.na(ends)] <- letters[1:9][is.na(ends)]
          expect_setequal(scored$node_name, ends)
        }
      }
    }
    # Both outcomes came up.
    expect_gt(stopped, 50L)
    expect_gt(nrow(rules) * length(tables) - stopped, 50L)
  })

  it("ends the chains of each signal where a fold of that signal does", {
    for (duplicates in setdiff(every_rule$duplicates, .strict_duplicates)) {
      for (loops in setdiff(every_rule$loops, "error")) {
        for (table in tables) {
          rules <- fold_rules(duplicates, loops)
          audit <- audit_fold(
            table$redirects, table$canonicals, fold_rules = rules
          )
          for (signal in names(table)) {
            chains <- audit[[signal]]$chains
            expect_identical(
              chains$to_final,
              resolve_redirect_urls(
                chains$from, table[[signal]], fold_rules = rules
              )$resolved
            )
            expect_identical(chains$chain_length > 0L,
                             chains$from != chains$to_final)
          }
        }
      }
    }
  })

  it("follows the rules it is given", {
    several <- pairs_of("a>b", "a>c")
    end <- function(...) audit_fold(...)$redirects$chains$to_final
    expect_identical(
      end(several, fold_rules = fold_rules(duplicates = "last_wins")), "c"
    )
    loop <- pairs_of("a>b", "b>a", "d>b")
    broken <- audit_fold(loop, fold_rules = fold_rules(loops = "break_arrow"))
    expect_identical(broken$redirects$chains, data.frame(
      from = c("a", "b", "d"), to_final = "b", chain_length = c(1L, 0L, 1L),
      in_loop = c(TRUE, TRUE, FALSE)
    ))
    # The plain check of the file takes no rules.
    expect_identical(audit_redirects(several)$chains$to_final, "b")
    expect_identical(
      audit_redirects(loop)$chains$to_final, c("a", "b", "b")
    )
  })
})

describe("audit_fold() where scoring would stop (#43)", {
  ends <- function(audit) {
    stats::setNames(audit$fold_map$to, audit$fold_map$from)
  }

  it("names every problem and reports the rest", {
    redirects <- pairs_of(
      "a>b", "a>c", "a>e", "x>a", "l>m", "m>l", "n>m", "p>q", "g>h", "o>o1"
    )
    canonicals <- pairs_of(
      "s>t", "s>u", "p>r", "g>h", "a>z", "o1>o2", "y>s"
    )
    audit <- audit_fold(redirects, canonicals)
    expect_identical(audit$problems, c(
      "Scoring would stop: `a` maps to `b`, `c` and `e` in `redirects_df`.",
      "Scoring would stop: l -> m -> l is a loop in `redirects_df`.",
      "Scoring would stop: `s` maps to `t` and `u` in `canonicals_df`."
    ))
    expect_mapequal(ends(audit), c(
      x = NA, n = NA, p = "q", g = "h", o = "o2", o1 = "o2", y = NA, a = NA,
      l = NA, m = NA, s = NA
    ))
    expect_identical(audit$conflicts, data.frame(
      source = c("p", "g", "a"), redirect_to = c("q", "h", NA),
      canonical_to = c("r", "h", "z"), disagrees = c(TRUE, FALSE, NA),
      resolution = "redirect"
    ))
    chains <- audit$redirects$chains
    open <- chains$from %in% c("a", "x", "l", "m", "n")
    expect_identical(is.na(chains$to_final), open)
    expect_identical(is.na(chains$chain_length), open)
    expect_identical(audit$redirects$max_chain_length, 1L)
    # What the file holds doesn't depend on the rules.
    alone <- audit_redirects(redirects)
    for (field in c("n_rules", "n_conflicts", "conflicts", "n_loops")) {
      expect_identical(audit$redirects[[field]], alone[[field]])
    }
  })

  it("names disagreements and loops across the two tables", {
    rules <- fold_rules(conflicts = "error")
    audit <- audit_fold(
      pairs_of("a>b", "c>d", "e>f"), pairs_of("a>z", "d>c", "e>f", "k>a"),
      fold_rules = rules
    )
    expect_identical(audit$problems, c(
      paste(
        "Scoring would stop: the redirect of `a` leads to `b`, but its",
        "canonical to `z`."
      ),
      paste(
        "Scoring would stop: c -> d -> c is a loop in `redirects_df` and",
        "`canonicals_df` together."
      )
    ))
    # `k` ends where the canonical of `a` leads, whoever wins at `a`.
    expect_mapequal(
      ends(audit), c(a = NA, c = NA, d = NA, e = "f", k = "z")
    )
    signals <- stats::setNames(audit$fold_map$signal, audit$fold_map$from)
    expect_identical(signals[["a"]], NA_character_)
    expect_identical(audit$conflicts$resolution, c("error", "redirect"))
    expect_identical(nrow(audit$ignored_canonicals), 0L)
  })

  it("prints the problems, 20 at most", {
    many <- data.frame(from = rep(sprintf("p%02d", 1:23), 2), to = 1:46)
    out <- capture.output(print(audit_fold(many)))
    expect_length(grep("^Scoring would stop: `p", out), 20L)
    expect_true("... and 3 more in `problems`" %in% out)

    out <- capture.output(print(audit_fold(pairs_of("a>b"), pairs_of("a>c"))))
    expect_true("Same-source disagreements: 1 " %in% out)
    expect_false(any(grepl("Problems", out, fixed = TRUE)))
    # Undecided cases are no disagreements.
    out <- capture.output(
      print(audit_fold(pairs_of("a>b", "a>c"), pairs_of("a>d")))
    )
    expect_true("Same-source disagreements: 0 " %in% out)
  })

  it("still stops on a table it can't read", {
    bad <- data.frame(Source = "a", Target = "b")
    expect_error(audit_fold(bad), "`redirects_df` must have 'from' and 'to'")
    expect_error(audit_fold(NULL, bad), "`canonicals_df` must have")
    expect_error(audit_fold("a"), "`redirects_df` must be a data frame")
  })
})

describe("the fold map", {
  it("has no page without a name", {
    redirects <- data.frame(from = c("", "x"), to = c("q", "z"))
    expected <- data.frame(from = "x", to = "z", signal = "redirect")
    expect_equal(build_fold_map(redirects), expected, ignore_attr = TRUE)
    expect_identical(audit_fold(redirects)$fold_map, expected)
  })
})

describe(".hops_taken()", {
  hops <- function(redirects, canonicals, pages, ...) {
    rules <- .fill_fold_rules(list(...))
    fold <- .compose_fold_map(redirects, canonicals, rules = rules)
    taken <- .hops_taken(fold, pages)
    sprintf("%s>%s %s", taken$from, taken$to, taken$signal)
  }

  it("goes on with the signal it started with", {
    redirects <- pairs_of("x>y", "y>z", "w>v")
    canonicals <- pairs_of("y>w")
    # The redirect of x leads through y, whose own canonical wins.
    expect_identical(
      hops(redirects, canonicals, "x", conflicts = "canonical_wins"),
      c("x>y redirect", "y>z redirect")
    )
    expect_identical(
      hops(redirects, canonicals, "y", conflicts = "canonical_wins"),
      c("w>v redirect", "y>w canonical")
    )
    expect_identical(
      hops(redirects, canonicals, c("y", NA, "v", "nowhere")), "y>z redirect"
    )
    expect_identical(hops(NULL, NULL, "x"), character(0))
  })

  it("takes no hop that a rule dropped", {
    redirects <- pairs_of("a>b", "a>c", "d>e", "e>d", "f>d")
    lenient <- .fold_signal(
      redirects$from, redirects$to, "last_wins", "prune_loop"
    )
    expect_identical(lenient$hops$to, c("c", "e", "d", "d"))
    expect_identical(lenient$hops$loop, c(NA, 1L, 1L, NA))
    expect_identical(lenient$hops$kept, c(TRUE, FALSE, FALSE, TRUE))
    expect_identical(lenient$duplicates, pairs_of("a>b", "a>c"))
    expect_identical(
      hops(redirects, NULL, c("a", "f"),
           duplicates = "last_wins", loops = "prune_loop"),
      c("a>c redirect", "f>d redirect")
    )
  })
})

describe("those who read the way of a fold (#43)", {
  url <- function(x) paste0("https://example.com/", x)
  urls <- function(...) {
    df <- pairs_of(...)
    data.frame(from = url(df$from), to = url(df$to))
  }
  # x redirects through y, a page whose own fold is the other signal.
  cases <- list(
    canonical_wins = list(urls("x>y", "y>z"), urls("y>w")),
    redirect_wins = list(urls("y>w"), urls("x>y", "y>z"))
  )

  it("a host filter keeps the page that a fold leads to", {
    links <- urls("q>x")
    for (rule in names(cases)) {
      for (score in list(pagerank, hits, salsa)) {
        kept <- suppressMessages(score(
          links, cases[[rule]][[1L]], cases[[rule]][[2L]],
          fold_rules = fold_rules(conflicts = rule),
          keep_hosts = "https://example.com",
          rurl_params = list(
            scheme_policy = "require", protocol_handling = "strip"
          )
        ))
        expect_setequal(kept$node_name, c("example.com/q", "example.com/z"))
      }
    }
  })

  it("a host filter goes past a loop of both signals, and keeps `www.`", {
    at <- function(host, ...) {
      df <- pairs_of(...)
      data.frame(from = paste0(host, df$from), to = paste0(host, df$to))
    }
    kept <- function(host, redirects, canonicals, rules, profile) {
      lapply(list(pagerank, hits, salsa), function(score) {
        score(
          at(host, "q>x"), redirects, canonicals, fold_rules = rules,
          keep_hosts = host, rurl_params = profile
        )$node_name
      })
    }
    # Pruning both steps of the y-z loop leaves the link from x at y.
    plain <- "https://example.com/"
    for (pages in kept(
      plain, at(plain, "x>y", "y>z"), at(plain, "z>y"), "lenient",
      list(scheme_policy = "require", protocol_handling = "strip")
    )) {
      expect_setequal(pages, c("example.com/q", "example.com/y"))
    }
    # Of two `www.` only those go that rurl strips, and none is lost to a
    # second cleaning.
    www <- "https://www.www.example.com/"
    for (pages in kept(
      www, at(www, "x>y", "y>z"), at(www, "y>w"),
      fold_rules(conflicts = "canonical_wins"), list(www_handling = "strip")
    )) {
      expect_setequal(pages, paste0(rurl_strip_www_www(), c("q", "z")))
    }
  })

  it("a host filter reads no host from a fold that wasn't applied", {
    # Without its scheme, the link to y is a token. The redirect from x to y
    # gives it a host. The one from y to w is left undone under `"keep"`, so
    # y keeps that host.
    links <- data.frame(
      from = url("a"), to = c(url("x"), "example.com/y", url("b"))
    )
    redirects <- data.frame(
      from = url(c("x", "y")), to = c(url("y"), "https://other.org/w")
    )
    kept <- function(...) {
      result <- pagerank(
        ..., keep_hosts = "https://example.com",
        rurl_params = list(
          scheme_policy = "require", protocol_handling = "strip"
        )
      )
      result[order(result$node_name), ]
    }
    expect_equal(
      kept(links, redirects, fold_rules = fold_rules(out_of_scope = "keep")),
      kept(data.frame(from = url("a"), to = url(c("y", "b")))),
      ignore_attr = TRUE
    )
  })

  it("simulate_changes() finds the page that a fold leads to", {
    links <- urls("p>q", "q>x")
    for (rule in names(cases)) {
      run <- function(...) {
        suppressMessages(simulate_changes(
          links,
          redirects_df = cases[[rule]][[1L]],
          canonicals_df = cases[[rule]][[2L]],
          fold_rules = fold_rules(conflicts = rule), vids = url("q"), ...
        ))
      }
      expect_no_warning(run(remove_urls = url("z")))
      # No link leads to w: y is only on the way.
      expect_warning(
        run(remove_urls = url("w")),
        "Found no matching node for `remove_urls`: https://example.com/w",
        fixed = TRUE
      )
    }
  })

  it("simulate_changes() misses a page that is only on the way", {
    run <- function(...) {
      simulate_changes(
        urls("p>q", "q>x"), redirects_df = urls("x>y", "y>z"),
        remove_urls = url("y"), ...
      )
    }
    missing <- "Found no matching node for `remove_urls`: https://example.com/y"
    # Without its redirect, y is where the links to x end.
    expect_no_warning(result <- run())
    expect_identical(
      result$node_status[result$node_name == url("y")], "removed-dead"
    )
    expect_warning(run(redirect_urls_df = urls("x>p")), missing, fixed = TRUE)
    expect_warning(run(remove_redirects = url("x")), missing, fixed = TRUE)
  })

  it("simulate_changes() misses the end of a fold that no graph has", {
    run <- function(..., links = urls("p>q", "q>x"), removed = url("z")) {
      simulate_changes(links, remove_urls = removed, ...)
    }
    missing <- "Found no matching node for `remove_urls`: https://example.com/z"
    for (rule in c("keep", "leak")) {
      expect_warning(
        run(
          redirects_df = urls("x>z"), redirect_urls_df = urls("x>p"),
          fold_rules = fold_rules(out_of_scope = rule)
        ),
        missing, fixed = TRUE
      )
    }
    # The only link to x goes with the same change.
    expect_warning(
      run(remove_links_df = urls("q>x"), redirect_urls_df = urls("x>z"),
          on_unknown_target = "allow"),
      missing, fixed = TRUE
    )
  })

  it("simulate_changes() ignores a canonical that a rule dropped", {
    run <- function(canonicals) {
      simulate_changes(
        urls("p>q", "q>x"), redirects_df = urls("x>p"),
        canonicals_df = canonicals, fold_rules = "lenient",
        remove_redirects = url("x"), remove_urls = url("x")
      )
    }
    for (canonicals in list(urls("q>x", "x>q"), urls("x>q"))) {
      result <- run(canonicals)
      expect_identical(
        result$node_status[result$node_name == url("x")], "removed-dead"
      )
    }
  })

  it("simulate_changes() knows a page that only the old graph has", {
    # The change takes z out of the graph, and `vids` hides it before that.
    expect_no_warning(simulate_changes(
      urls("p>q", "q>x"),
      redirects_df = urls("x>z"), vids = url("q"),
      redirect_urls_df = urls("x>p", "z>q")
    ))
  })
})
