test_that("a grid has one row per model name and keeps NULL settings", {
  e <- data.frame(from = "A", to = "B")
  grid <- c(
    auto_grid(damping = c(0.5, 0.85)), auto_grid(damping = c(0.85, 0.95))
  )
  expect_error(pagerank_grid(e, grid, clean_urls = FALSE), "damping=0.85")
  grid <- auto_grid(damping = c(0.5, 0.9), redirects_df = NULL)
  expect_length(grid, 2)
  expect_true(all(vapply(grid, function(x) "redirects_df" %in% names(x), NA)))
})

test_that("stability checks damping and includes one reference", {
  e <- data.frame(from = "A", to = "B")
  expect_error(pagerank_stability(e, c(0.5, NA)), "damping")
  expect_error(pagerank_stability(e, top_k = Inf), "top_k")
  s <- pagerank_stability(e, seq(0.5, 0.95, 0.05), clean_urls = FALSE)
  expect_equal(s$damping, (10:19) / 20)
})

test_that("shares and group weights use the requested pages", {
  expect_equal(pr_top_k_share(100:1, 0.07), sum(100:94) / sum(100:1))
  e <- data.frame(from = c("/a", "/a.html"), part = c("html.nav", "nav"), n = 1)
  w <- transform_edge_weights(e, "n", by = c("from", "part"))
  expect_equal(w$transition_probability, c(1, 1))
})

test_that("probability inputs have useful ranges", {
  e <- data.frame(from = "A", to = "B")
  wide <- e
  wide$n <- structure(8 * 2^-1074, class = "integer64")
  expect_equal(smooth_transitions(wide, e)$support, 8)
  for (n in c(-1, Inf)) {
    expect_error(smooth_transitions(transform(e, n = n), e), "count_col")
  }
  expect_error(transform_weights(1:3, "minmax", floor_value = 2), "floor_value")
  expect_error(seed_prior("A", Inf), "seed_weight")
  prior <- data.frame(url = "A", weight = Inf)
  expect_error(pagerank(e, prior_df = prior, clean_urls = FALSE), "prior_df")
})

test_that("prior comparisons agree for equal totals in different orders", {
  p <- data.frame(
    url = rep(c("A", "B"), each = 4),
    weight = c(0.9, 0.7, 0.9, 0.7, 0.7, 0.7, 0.9, 0.9)
  )
  for (method in c("minmax", "percentile", "rank_linear", "zipf")) {
    w <- align_prior_to_vertices(c("A", "B"), p, transform = method)
    expect_equal(unname(w[1]), unname(w[2]))
  }
})

test_that("argument errors identify the setting or table", {
  e <- data.frame(from = "A", to = "B")
  expect_error(resolve_redirects(e, e, edge_from_col = NULL), "edge_from_col")
  expect_error(pagerank(e, drop_isolates_flag = NA), "drop_isolates_flag")
  expect_error(pagerank(e, self_loops = "other"), "self_loops")
  expect_error(
    filter_links_by_domain(e, ignore_hosts = "a.test"), "exclude_hosts"
  )
  expect_error(compute_pagerank(e, from_col = NULL), "from_col")
  expect_error(compute_pagerank(e, algo = "other"), "algo")
  expect_error(resolve_links(e, clean_urls = NA), "clean_urls")
  for (name in c("", "from")) {
    links <- transform(e, extra = 1)
    names(links)[3] <- name
    expect_error(pagerank(links, clean_urls = FALSE), "edge_list_df")
  }
})

test_that("the CLI compares finite scores", {
  f <- withr::local_tempfile()
  writeLines(c("node_name,pagerank", "A,Inf", "B,1"), f)
  expect_error(pagerankr_cli(c("compare", f, f)), "finite")
})

test_that("topics read the column names passed to pagerank", {
  e <- data.frame(from = "A", to = "B")
  feeder <- topic_feeder_pagerank(
    e, "B", clean_urls = FALSE, pr_node_col = "page", pr_value_col = "score"
  )
  expect_equal(feeder$score, sort(feeder$score, decreasing = TRUE))
  topics <- topic_sensitive_pagerank(
    e, list(one = "A"), clean_urls = FALSE,
    pr_node_col = "page", pr_value_col = "score"
  )
  expect_setequal(topics$page, c("A", "B"))
  expect_equal(topics$one, topics$blended)
})

test_that("host filters retain known isolates when requested", {
  pages <- paste0("https://a.test/", letters[1:3])
  e <- data.frame(from = pages[c(1, 3)], to = c(pages[2], NA))
  by_host <- pagerank(e, keep_hosts = "a.test", drop_isolates_flag = FALSE)
  expect_setequal(by_host$node_name, pages)
})

test_that("a sink edge alone does not keep an isolate", {
  e <- data.frame(from = c("A", "B", "N"), to = c("B", "A", "N"))
  idx <- data.frame(url = "N", indexability_status = "noindex")
  out <- pagerank(e, indexability_df = idx, clean_urls = FALSE)
  expect_setequal(out$node_name, c("A", "B"))
})

test_that("fold flags count moved endpoints", {
  e <- data.frame(from = "A", to = "B")
  r <- data.frame(from = "X", to = "B")
  pr <- pagerank(e, redirects_df = r, canonicals_df = r, clean_urls = FALSE)
  config <- attr(pr, "transition_audit")$config
  expect_false(config$has_redirects)
  expect_false(config$has_canonicals)
})

test_that("agreement follows both signals and mixed loops show every hop", {
  r <- data.frame(from = c("A", "B"), to = c("B", "C"))
  same <- data.frame(from = c("A", "B"), to = "C")
  rules <- fold_rules(conflicts = "error")
  m <- build_fold_map(r[1, ], same, fold_rules = rules)
  expect_equal(m$to, c("C", "C"))
  back <- data.frame(from = "C", to = "A")
  expect_error(build_fold_map(r, back), "A -> B -> C -> A")
  expect_equal(nrow(build_fold_map(r, back, fold_rules = "lenient")), 0L)
})

test_that("Screaming Frog keeps required columns and identifies invalid text", {
  x <- data.frame(Address = "https://a.test/", "Status Code" = 200,
                  check.names = FALSE)
  out <- sf_read_input(x, "internal_all", fields = "status_code")
  expect_named(out, c("address", "status_code"))
  links <- data.frame(Type = "Hyperlink", Source = "A", Destination = "B",
                      Follow = "True", Anchor = rawToChar(as.raw(255)))
  expect_error(screaming_frog_links(links), "anchor")
})

test_that("a mixed loop cut ends the path even inside one signal", {
  r <- data.frame(from = c("A", "B", "X", "Y"), to = c("B", "C", "B", "OUT"))
  canon <- data.frame(from = "C", to = "A")
  links <- data.frame(from = c("L", "L", "L", "A", "C"),
                      to = c("X", "Y", "A", "L", "L"))
  for (policy in c("break_arrow", "prune_loop")) {
    rules <- fold_rules(loops = policy, out_of_scope = "keep")
    fold <- .compose_fold_map(r, canon, rules = .fill_fold_rules(rules))
    path <- .way_of(fold, "X")
    at <- path$first
    expect_identical(path$hops$to[at], "B")
    ended <- is.na(path$after[at])
    expect_true(ended)
    if (ended) {
      pr <- pagerank(links, r, canon, fold_rules = rules, clean_urls = FALSE)
      expect_true("X" %in% pr$node_name)
    }
  }
  more <- rbind(canon, data.frame(from = "B", to = "D"))
  rules <- fold_rules(conflicts = "canonical_wins")
  expect_error(build_fold_map(r, more, fold_rules = rules), "A -> B -> C -> A")
})

test_that("the audit follows both signals and counts leaks", {
  e <- data.frame(from = "L", to = "A")
  r <- data.frame(from = "A", to = "B")
  canon <- data.frame(from = "B", to = "C")
  pr <- suppressMessages(pagerank(e, r, canon, clean_urls = FALSE))
  config <- attr(pr, "transition_audit")$config
  expect_true(config$has_redirects)
  expect_true(config$has_canonicals)
  leak <- pagerank(
    e, r, fold_rules = fold_rules(out_of_scope = "leak"), clean_urls = FALSE
  )
  expect_true(attr(leak, "transition_audit")$config$has_redirects)
})

test_that("Screaming Frog reads marked and unmarked text as UTF-8", {
  label <- "caf\u00e9"
  unmarked <- paste0(" ", label, " ")
  Encoding(unmarked) <- "unknown"
  address <- c(unmarked, iconv(label, "UTF-8", "latin1"), label, NA)
  x <- data.frame(Address = address, "Status Code" = 200, check.names = FALSE)
  out <- sf_read_input(x, "internal_all")
  expect_identical(out$address, c(rep(label, 3), NA))
  expect_identical(Encoding(out$address[1:3]), rep("UTF-8", 3))
})

test_that("marked Latin-1 text is readable", {
  label <- iconv("caf\u00e9", "UTF-8", "latin1")
  x <- data.frame(Type = "Hyperlink", Source = "A", Destination = "B",
                  Follow = "True", Anchor = label)
  expect_equal(sf_read_input(x, "all_outlinks")$anchor, label)
})

test_that("a dead target of a noindex page was linked before routing", {
  e <- data.frame(from = c("L", "N", "L"), to = c("N", "M", "K"))
  idx <- data.frame(url = "N", indexability_status = "noindex")
  status <- data.frame(url = "M", status_code = 404)
  pr <- pagerank(e, indexability_df = idx, status_df = status,
                 clean_urls = FALSE)
  expect_equal(pr$page_state[pr$node_name == "M"], "response_dead")
})

test_that("conflicts compare the destinations after cutting mixed loops", {
  r <- data.frame(from = c("C", "D", "E"), to = c("A", "E", "B"))
  canon <- data.frame(from = c("B", "A", "D"), to = c("C", "B", "C"))
  for (policy in c("prune_loop", "break_arrow")) {
    rules <- fold_rules(loops = policy, conflicts = "error")
    expect_error(build_fold_map(r, canon, fold_rules = rules), "conflict.*'D'")
    audit <- audit_fold(r, canon, fold_rules = rules)
    expect_true(audit$conflicts$disagrees)
  }
})
