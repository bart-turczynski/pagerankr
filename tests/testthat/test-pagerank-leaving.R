# Pages whose redirect or canonical leads out of the crawl: what the rule
# `out_of_scope` in fold_rules() does with them (#74). Every expected score is
# solved by hand from the equations beside it.

url <- function(x) paste0("https://a.test/", x)
table_of <- function(from, to, host = "a.test") {
  data.frame(from = url(from), to = paste0("https://", host, "/", to))
}
score <- function(pr) {
  stats::setNames(pr$pagerank, sub("https://a.test/", "", pr$node_name))
}
leaked <- function(pr) attr(pr, "transition_audit")$mass$leaked

describe("fold_rules(out_of_scope = \"leak\")", {
  # A links to B and to `n` pages that leave; B links to A.
  leaving <- function(n) paste0("L", seq_len(n))
  run <- function(n, ...) {
    links <- table_of(c(rep("A", n + 1), "B"), c("B", leaving(n), "A"))
    away <- table_of(leaving(n), leaving(n), "live.test")
    pagerank(links, canonicals_df = away,
      fold_rules = fold_rules(out_of_scope = "leak"), ...
    )
  }
  # Two starts of a half: a = 0.075 + 0.85 b and b = 0.075 + 0.85 a / (n + 1).
  # The rest is what leaves.
  by_hand <- function(share_b) {
    a <- (0.075 + 0.85 * 0.075) / (1 - 0.85^2 * share_b)
    c(A = a, B = 0.075 + 0.85 * share_b * a)
  }

  it("counts each link to a leaving page", {
    expect_equal(by_hand(1 / 3), c(A = 0.1828, B = 0.1268), tolerance = 1e-3)
    for (n in c(1, 2, 99)) {
      want <- by_hand(1 / (n + 1))
      for (policy in c("collapse", "count_instances")) {
        pr <- run(n, duplicate_edge_policy = policy)
        expect_equal(score(pr), want)
        expect_equal(leaked(pr), 1 - sum(want))
      }
    }
  })

  it("counts the weight of each link to a leaving page", {
    links <- cbind(
      table_of(c("A", "A", "A", "A", "B"), c("B", "L1", "L2", "L2", "A")),
      w = c(2, 3, 4, 1, 1)
    )
    away <- table_of(c("L1", "L2"), c("L1", "L2"), "live.test")
    share <- list(collapse = 2 / 9, count_instances = 2 / 10)
    for (policy in names(share)) {
      pr <- pagerank(links, canonicals_df = away, weight_col = "w",
        fold_rules = fold_rules(out_of_scope = "leak"),
        duplicate_edge_policy = policy
      )
      expect_equal(score(pr), by_hand(share[[policy]]))
    }
  })

  it("counts them in a reversed walk too", {
    # Reversed, the pages that link to A take its score: B and two that leave.
    links <- table_of(c("B", "L1", "L2", "A"), c("A", "A", "A", "B"))
    away <- table_of(c("L1", "L2"), c("L1", "L2"), "live.test")
    pr <- pagerank(links, canonicals_df = away, reverse = TRUE,
      fold_rules = fold_rules(out_of_scope = "leak")
    )
    expect_equal(score(pr), by_hand(1 / 3))
  })

  it("sends a nofollow link to a leaving page to the waste sink", {
    links <- cbind(table_of(c("A", "A", "B"), c("B", "L", "A")),
      nofollow = c(FALSE, TRUE, FALSE)
    )
    pr <- pagerank(links, canonicals_df = table_of("L", "L", "live.test"),
      nofollow_col = "nofollow",
      fold_rules = fold_rules(out_of_scope = "leak")
    )
    expect_equal(score(pr), by_hand(1 / 2))
    expect_equal(leaked(pr), 0)
  })

  it("names the prior weight of a leaving page, which is no start", {
    links <- table_of(c("a", "a", "b"), c("b", "L", "a"))
    call <- list(links,
      canonicals_df = table_of("L", "L", "live.test"),
      fold_rules = fold_rules(out_of_scope = "leak"),
      prior_df = data.frame(url = url(c("a", "L")), weight = c(1, 999))
    )
    said <- testthat::capture_messages(pr <- do.call(pagerank, call))
    expect_match(said, "1 prior URL(s) (sum weight 999)",
      fixed = TRUE, all = FALSE
    )
    # Every visit starts on a: a = 0.15 + 0.85 b, b = 0.85 a / 2.
    a <- 0.15 / (1 - 0.85^2 / 2)
    expect_equal(score(pr), c(a = a, b = 0.425 * a))
    expect_identical(pr$prior_weight, c(1, 0))
    expect_identical(attr(pr, "transition_audit")$dropped$n_prior_unmatched, 1L)

    # It isn't added either: it is a page that has left.
    call$prior_rules <- prior_rules(inject_unmatched = TRUE, verbose = FALSE)
    expect_equal(score(do.call(pagerank, call)), score(pr))
  })
})

describe("fold_rules(out_of_scope = \"keep\")", {
  # A staging crawl: A redirects to B, and every canonical names the live site.
  links <- table_of(c("H", "H", "B", "C", "C"), c("A", "C", "H", "H", "B"))
  redirects <- table_of("A", "B")
  live <- table_of(c("H", "B", "C"), c("H", "B", "C"), "live.test")
  # H > B, H > C, B > H, C > H, C > B with three starts of 0.05:
  # c = 0.05 + 0.425 h, b = 0.05 + 0.425 h + 0.425 c,
  # h = 0.05 + 0.85 b + 0.425 c.
  h <- (0.05 + 0.85 * (0.05 + 0.425 * 0.05) + 0.425 * 0.05) /
    (1 - 0.85 * (0.425 + 0.425^2) - 0.425^2)
  want <- c(
    B = 0.05 * 1.425 + (0.425 + 0.425^2) * h, C = 0.05 + 0.425 * h, H = h
  )

  it("applies a redirect between crawled pages, whatever the canonicals say", {
    expect_equal(want, c(B = 0.3333, C = 0.2339, H = 0.4327), tolerance = 1e-3)
    keep <- pagerank(links, redirects, live,
      fold_rules = fold_rules(out_of_scope = "keep")
    )
    expect_equal(score(keep), want)
    expect_equal(score(pagerank(links, redirects, live, preset = "raw")), want)
    expect_equal(score(pagerank(links, redirects)), want)
  })

  it("lists the pages it kept, and only those", {
    pr <- pagerank(links, redirects, live,
      fold_rules = fold_rules(out_of_scope = "keep")
    )
    fold <- attr(pr, "transition_audit")$fold
    expect_identical(sort(fold$out_of_scope$source), url(c("B", "C", "H")))
    expect_identical(fold$n_out_of_scope, 3L)
  })

  it("stops at the last crawled page of a longer way", {
    # A > X > B > Y > Z, where only A, B and H have links.
    chain <- table_of(c("A", "X", "B", "Y"), c("X", "B", "Y", "Z"))
    links <- table_of(c("H", "A", "B"), c("A", "H", "H"))
    pr <- pagerank(links, chain, fold_rules = fold_rules(out_of_scope = "keep"))
    # H and B link to each other, so they share the score.
    expect_equal(score(pr), c(B = 0.5, H = 0.5))
    # A start on A counts for B as well.
    pr <- pagerank(links, chain, fold_rules = fold_rules(out_of_scope = "keep"),
      prior_df = data.frame(url = url(c("A", "X")), weight = 1),
      prior_rules = prior_rules(uniform_share = 0, verbose = FALSE)
    )
    expect_identical(pr$prior_weight, c(1, 0))
  })

  it("ends where the whole fold ends when every page was crawled", {
    set.seed(74)
    pages <- letters[1:12]
    for (i in 1:40) {
      draw <- function() {
        data.frame(from = sample(pages, 6), to = sample(pages, 6, TRUE))
      }
      rules <- .fill_fold_rules(list(
        loops = "break_arrow", canonical_loops = "prune_loop",
        conflicts = sample(c("redirect_wins", "canonical_wins"), 1)
      ))
      fold <- .compose_fold_map(draw(), draw(), rules = rules)
      from <- names(fold$map)
      expect_identical(.last_crawled(fold, from, pages), unname(fold$map))
      expect_identical(.keep_in_crawl(fold, pages, rules$loops), fold$map)
      # With no page crawled, none moves.
      expect_identical(.last_crawled(fold, from, character(0)), from)
    }
  })

  it("follows the page it stops at where its own signal leads", {
    # The canonicals lead A > T > X, out of the crawl. T redirects to R.
    links <- table_of(c("H", "H", "A", "T", "R"), c("A", "T", "H", "H", "H"))
    pr <- pagerank(links, table_of("T", "R"),
      table_of(c("A", "T"), c("T", "X")),
      fold_rules = fold_rules(out_of_scope = "keep")
    )
    expect_equal(score(pr), c(H = 0.5, R = 0.5))
  })
})

describe("a redirect of simulate_changes()", {
  links <- table_of(c("h", "h", "a", "b"), c("a", "b", "leaf", "h"))
  # Once a is gone, h links to leaf and b, and leaf leads nowhere. With starts
  # t = 0.05 + 0.85 leaf / 3 each: leaf = b = t + 0.425 h, h = t + 0.85 b.
  # By hand: h = 1.85 t / (1 - 0.36125), leaf = b = t + 0.425 h.
  h <- 1.85 / (1 - 0.36125)
  other <- 1 + 0.425 * h
  want <- c(b = other, h = h, leaf = other) / (h + 2 * other)

  it("works for a target that only the changed page links to", {
    for (rule in c("relabel", "keep", "leak")) {
      out <- simulate_changes(links,
        redirect_urls_df = table_of("a", "leaf"),
        fold_rules = fold_rules(out_of_scope = rule)
      )
      expect_equal(score(attr(out, "proposed")), want)
    }
    raw <- simulate_changes(links,
      redirect_urls_df = table_of("a", "leaf"), preset = "raw"
    )
    expect_equal(score(attr(raw, "proposed")), want)
  })

  it("works for a target that is new", {
    for (rule in c("relabel", "keep", "leak")) {
      out <- simulate_changes(links,
        redirect_urls_df = table_of("a", "new"), on_unknown_target = "allow",
        fold_rules = fold_rules(out_of_scope = rule)
      )
      # As above, with new in the place of leaf, which no page links to now.
      expect_equal(
        score(attr(out, "proposed")),
        stats::setNames(want, c("b", "h", "new"))
      )
    }
  })
})
