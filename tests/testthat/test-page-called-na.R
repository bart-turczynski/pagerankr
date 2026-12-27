# A page may be called "NA". The text is not a missing value, so every function
# has to treat that page as it treats any other. Each call here runs twice, with
# the page under the name "NA" and under another name that sorts alike, beside a
# page with an accent and missing values. Apart from the name, the results, the
# messages and the warnings have to be the same.

# The name in all text of `x`, also inside a longer text. NA stays NA.
other_name <- function(x) {
  rename <- function(text) gsub("\\bNA\\b", "NB", text)
  if (is.function(x) || is.environment(x)) {
    return(NULL)
  }
  if (is.list(x)) {
    x[] <- lapply(x, other_name)
  } else if (is.character(x)) {
    x[] <- rename(x)
  }
  for (name in setdiff(names(attributes(x)), c("class", "dim", "row.names"))) {
    attr(x, name) <- other_name(attr(x, name))
  }
  x
}

# Everything a call gives: its value and what it says.
all_of <- function(call, page) {
  heard <- new.env(parent = emptyenv())
  hear <- function(restart) {
    function(cnd) {
      heard$text <- c(heard$text, conditionMessage(cnd))
      invokeRestart(restart)
    }
  }
  printed <- utils::capture.output(
    value <- withCallingHandlers(
      # The solver of hits() starts at random.
      withr::with_seed(1, call(page)),
      message = hear("muffleMessage"), warning = hear("muffleWarning")
    )
  )
  other_name(list(value = value, said = heard$text, printed = printed))
}

expect_same_for_any_name <- function(calls) {
  for (what in names(calls)) {
    expect_identical(
      all_of(calls[[what]], "NA"), all_of(calls[[what]], "NB"),
      info = what
    )
  }
}

accented <- "\u00e9"

# One set of tables. `page` is linked, links, redirects, gets redirected to,
# has a prior, and stands next to missing values in every table.
links_with <- function(page) {
  data.frame(
    from = c("A", "A", "B", accented, NA, page, page, "B", "A", "C", NA),
    to = c("B", page, "A", "A", "A", accented, "A", page, NA, page, NA),
    weight = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11),
    placement = c("content", "nav", "content", "content", "nav", "content",
                  "content", "footer", "content", "content", NA),
    container = c(page, accented, page, page, accented, page, accented, NA,
                  accented, page, page),
    position = c(1, 2, 1, 1, 1, 1, 2, 2, 3, 1, 1),
    nofollow = rep(c(FALSE, TRUE, FALSE, FALSE), length.out = 11)
  )
}
rules_with <- function(page) {
  data.frame(
    from = c("s", "t", NA, "u", page, accented, "s"),
    to = c(page, "Y", page, accented, "v", NA, page)
  )
}
into_page <- function(page) {
  data.frame(from = c("s", "t", NA, "B"), to = c(page, "Y", accented, NA))
}
canonicals_with <- function(page) {
  data.frame(from = c("C", NA, accented, "w"), to = c(page, "A", NA, accented))
}
several_with <- function(page) {
  data.frame(
    from = c(page, page, accented, accented, NA, "x"),
    to = c("A", "B", "A", "C", "A", page)
  )
}
prior_with <- function(page) {
  data.frame(
    url = c(page, accented, NA, "A", page, "gone"), weight = c(9, 1, 5, 2, 3, 1)
  )
}
crawl_with <- function(page, status = "noindex") {
  data.frame(
    url = c(NA, accented, page, "A"),
    indexability = c("Non-Indexable", "Non-Indexable", "Indexable",
                     "Indexable"),
    indexability_status = c(status, status, "", "")
  )
}
status_with <- function(page) {
  data.frame(url = c(accented, NA, page, "A"), status_code = c(404, 404, 200,
                                                               200))
}

test_that("other_name() renames the page and leaves missing values", {
  x <- data.frame(a = c("NA", NA, "NAME"), b = 1:3)
  attr(x, "note") <- list("pages: NA, A")
  want <- data.frame(a = c("NB", NA, "NAME"), b = 1:3)
  attr(want, "note") <- list("pages: NB, A")
  expect_identical(other_name(x), want)
})

test_that("matching keeps missing text apart from a page called \"NA\"", {
  ns <- asNamespace("pagerankr")
  is_in <- ns[["%in%"]]
  x <- c("NA", accented, NA, "a", "NA")
  expect_identical(ns$match(x, x), c(1L, 2L, 3L, 4L, 1L))
  expect_identical(ns$match(x, c(NA, accented)), c(NA, 2L, 1L, NA, NA))
  expect_identical(ns$match(x, c(NA, accented), 0L), c(0L, 2L, 1L, 0L, 0L))
  expect_identical(
    ns$match(x, c(NA, "NA", accented), incomparables = NA),
    c(2L, 3L, NA, NA, 2L)
  )
  as_factor <- structure(
    c(1L, 2L, NA, 3L, 1L), levels = c("NA", accented, "a"), class = "factor"
  )
  expect_identical(
    ns$match(as_factor, c("NA", accented)), c(1L, 2L, NA, NA, 1L)
  )
  expect_identical(ns$match(c(NA, NA), c("NA", accented)), c(NA, NA_integer_))
  expect_identical(ns$match(NA, 1:2), NA_integer_)
  expect_identical(ns$match(character(0), NA), integer(0))
  expect_identical(is_in(c("NA", accented), NA), c(FALSE, FALSE))
  expect_identical(ns$setdiff(x, NA), c("NA", accented, "a"))
  expect_identical(ns$setdiff(c(NA, accented), "NA"), c(NA, accented))
  expect_identical(ns$setdiff(3:1, 2L), c(3L, 1L))
  expect_identical(ns$intersect(c("NA", accented), c(NA, accented)), accented)
  expect_identical(ns$intersect(x, c("NA", NA)), c("NA", NA))
  expect_identical(ns$intersect(3:1, 1:2), 2:1)
  expect_null(ns$setdiff(NULL, "a"))
})

test_that("matching gives what base R gives for other values", {
  ns <- asNamespace("pagerankr")
  y <- c("a", "NaN", NA)
  expect_identical(ns$match(NaN, y), 2L)
  expect_identical(ns$match(c(NaN, NA, 1), c(1, NA, NaN)), c(3L, 2L, 1L))
  expect_identical(ns$match(factor(NA_character_, exclude = NULL), y), 3L)
  expect_identical(ns$match(c("a", NA), y, incomparables = "a"), c(NA, 3L))
  expect_identical(ns$match(c(NA, "b"), "a", nomatch = 2:3), c(2L, 2L))
  few <- factor("b", levels = c("a", "b"))
  both <- factor(c("a", "b"))
  expect_identical(ns$setdiff(both, few), base::setdiff(both, few))
  expect_identical(ns$intersect(both, few), base::intersect(both, few))
})

test_that("links are the same when both ends are", {
  links <- data.frame(from = c("A", "A", NA, "B"), to = c("NA", NA, "NA", "A"))
  in_links <- function(from, to) .pairs_in(data.frame(from, to), links)
  expect_identical(
    in_links(
      c("A", "A", NA, "NA", "B", "A"), c("NA", NA, "NA", "NA", "NA", "A")
    ),
    c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
  )
  expect_false(in_links(NA, NA))
  expect_identical(in_links(character(0), character(0)), logical(0))
  expect_identical(.pairs_in(links, links[0L, ]), rep(FALSE, 4L))
})

test_that("a crawl row without an address blocks no page", {
  edges <- data.frame(from = c("A", "B"), to = c("B", "A"))
  blocked <- data.frame(
    url = NA_character_, indexability = "Non-Indexable",
    indexability_status = "Blocked by robots.txt"
  )
  n_blocked <- function(crawl) {
    result <- pagerank(edges, indexability_df = crawl, clean_urls = FALSE)
    attr(result, "transition_audit")$dropped$n_robots_blocked
  }
  expect_identical(n_blocked(blocked), 0L)
  blocked$url <- "A"
  expect_identical(n_blocked(blocked), 1L)
})

test_that("the scores of a site don't depend on the name of a page", {
  score <- function(page, ..., clean_urls = FALSE) {
    pagerank(links_with(page), ..., clean_urls = clean_urls)
  }
  calls <- list(
    plain = function(page) score(page),
    cleaned = function(page) {
      score(page, prior_df = prior_with(page), clean_urls = TRUE,
            redirects_df = into_page(page))
    },
    weighted = function(page) score(page, weight_col = "weight"),
    prior = function(page) score(page, prior_df = prior_with(page)),
    injected = function(page) {
      pagerank(
        data.frame(from = c("A", "B"), to = c("B", "A")),
        prior_df = prior_with(page), clean_urls = FALSE,
        prior_rules = prior_rules(inject_unmatched = TRUE)
      )
    },
    link_weights = function(page) {
      score(page, link_weights = link_weights(
        placement_col = "placement", accepted_placements = "content",
        container_col = "container", boilerplate_threshold = 0.4,
        min_container_pages = 1, position_col = "position"
      ))
    },
    crawl = function(page) {
      score(page, indexability_df = crawl_with(page),
            status_df = status_with(page),
            prior_df = prior_with(page))
    },
    robots = function(page) {
      blocked <- crawl_with(page, "Blocked by robots.txt")
      list(
        score(page, indexability_df = blocked),
        score(page, indexability_df = blocked,
              robots_blocked_action = "vanish")
      )
    },
    nofollow = function(page) {
      score(page, nofollow_col = "nofollow", nofollow_action = "drop")
    },
    filtered = function(page) {
      score(page, exclude_hosts = "example.test", drop_isolates_flag = TRUE)
    },
    reverse = function(page) cheirank(links_with(page), clean_urls = FALSE)
  )
  for (scope in c("keep", "relabel", "leak")) {
    calls[[scope]] <- local({
      rules <- fold_rules(out_of_scope = scope)
      function(page) {
        list(
          score(page, redirects_df = into_page(page),
                canonicals_df = canonicals_with(page), fold_rules = rules),
          score(page, redirects_df = rules_with(page), fold_rules = rules,
                indexability_df = crawl_with(page))
        )
      }
    })
  }
  expect_same_for_any_name(calls)
})

test_that("other scores don't depend on the name of a page", {
  links <- function(page) {
    x <- links_with(page)
    x[!is.na(x$from) & !is.na(x$to), ]
  }
  exits <- function(page) {
    stats::setNames(c(1, 2, 3, 4, 5) / 10, c(accented, page, "C", "B", "A"))
  }
  pages <- function(page) {
    data.frame(name = c("A", page, accented, "Z", "B", "C"))
  }
  expect_same_for_any_name(list(
    hits = function(page) {
      hits(links_with(page), redirects_df = into_page(page), clean_urls = FALSE)
    },
    salsa = function(page) {
      salsa(links_with(page), redirects_df = into_page(page),
            clean_urls = FALSE)
    },
    compute_pagerank = function(page) {
      compute_pagerank(
        links_with(page), pages(page), vertex_col_name = "name",
        prior_df = prior_with(page), prior_exclude_nodes = c(NA, accented)
      )
    },
    compute_hits = function(page) {
      compute_hits(links_with(page), pages(page), vertex_col_name = "name")
    },
    compute_salsa = function(page) {
      compute_salsa(links_with(page), pages(page), vertex_col_name = "name")
    },
    trustrank = function(page) {
      trustrank(links_with(page), seeds = c(page, accented),
                clean_urls = FALSE)
    },
    topics = function(page) {
      topic_sensitive_pagerank(
        links_with(page), clean_urls = FALSE,
        topics = list(one = c(page, accented), two = c("A", "gone"))
      )
    },
    feeders = function(page) {
      topic_feeder_pagerank(links_with(page), seeds = c(page, accented),
                            clean_urls = FALSE)
    },
    grid = function(page) {
      grid <- pagerank_grid(
        links_with(page), list(a = list(damping = 0.5), b = list()),
        redirects_df = into_page(page), clean_urls = FALSE
      )
      list(grid, analyze_pagerank_grid(grid, reference = "a"))
    },
    damping = function(page) {
      list(
        damping_sensitivity(links_with(page), c(0.5, 0.85), clean_urls = FALSE),
        pagerank_stability(links_with(page), c(0.5, 0.85), clean_urls = FALSE)
      )
    },
    exits = function(page) {
      list(
        compute_exit_pagerank(
          links(page), exit_prob = exits(page), prior_df = stats::na.omit(
            prior_with(page)[1:4, ]
          )
        ),
        compute_browserank(links(page), exits(page), 10 * exits(page))
      )
    }
  ))
})

test_that("resolvers and audits don't depend on the name of a page", {
  urls <- function(page) c(page, NA, accented, "s", "C", "x")
  expect_same_for_any_name(list(
    resolve_redirects = function(page) {
      resolve_redirects(links_with(page), rules_with(page))
    },
    resolve_canonicals = function(page) {
      resolve_canonicals(links_with(page), canonicals_with(page))
    },
    resolve_links = function(page) {
      resolve_links(links_with(page), into_page(page), clean_urls = FALSE)
    },
    several_targets = function(page) {
      lapply(c("first_wins", "last_wins"), function(rule) {
        resolve_redirect_urls(
          urls(page), several_with(page),
          fold_rules = fold_rules(duplicates = rule)
        )
      })
    },
    resolve_urls = function(page) {
      list(
        resolve_redirect_urls(urls(page), rules_with(page)),
        resolve_canonical_urls(urls(page), canonicals_with(page)),
        resolve_folded_urls(
          urls(page), into_page(page), canonicals_with(page)
        )
      )
    },
    fold_map = function(page) {
      build_fold_map(into_page(page), canonicals_with(page))
    },
    audits = function(page) {
      list(
        audit_redirects(several_with(page), links_with(page)),
        audit_redirects(
          data.frame(from = c(page, "o"), to = c("A", page)),
          data.frame(from = c(accented, NA), to = c("A", "B"))
        ),
        audit_canonicals(canonicals_with(page), links_with(page)),
        audit_fold(into_page(page), canonicals_with(page), links_with(page))
      )
    },
    content_links = function(page) {
      audit_content_links(
        links_with(page), into_page(page), clean_urls = FALSE,
        placement_col = "placement", start = "A"
      )
    },
    fold_collisions = function(page) {
      .collect_fold_collisions(
        c(s = page, t = "Y"), c("p", "p"), c(page, "Y"),
        c("s", "t", "p", page, "Y"), c(NA, accented)
      )
    }
  ))
})

test_that("tables of links and weights don't depend on the name of a page", {
  events <- function(page) {
    data.frame(
      user_pseudo_id = rep(c(page, accented, NA), c(4, 3, 2)),
      ga_session_id = 1,
      page_location = c("A", page, accented, page, page, accented, "A", "A",
                        page),
      event_timestamp = 1:9
    )
  }
  scores <- function(page) {
    list(
      data.frame(node_name = c("A", page, accented), pagerank = c(5, 3, 2)),
      data.frame(node_name = c(NA, accented, "A"), pagerank = c(5, 4, 1))
    )
  }
  expect_same_for_any_name(list(
    unique_edges = function(page) get_unique_edges(links_with(page)),
    aggregate_edges = function(page) {
      aggregate_edges(
        rbind(links_with(page), links_with(page))[c("from", "to", "weight")]
      )
    },
    aggregate_factors = function(page) {
      aggregate_edges(
        data.frame(
          from = "A", to = factor(c(page, NA), exclude = NULL), weight = 1:2
        ),
        agg = list(weight = sum), self_loops = "keep"
      )
    },
    drop_isolates = function(page) {
      list(drop_isolates(links_with(page), drop = TRUE),
           drop_isolates(links_with(page), drop = FALSE))
    },
    clean_url_columns = function(page) {
      clean_url_columns(links_with(page), c("from", "to"))
    },
    filter_links = function(page) {
      filter_links_by_domain(links_with(page), "from", "to",
                             keep_hosts = "example.test",
                             drop_third_party = FALSE)
    },
    prior = function(page) {
      align_prior_to_vertices(c("A", page, accented), prior_with(page),
                              exclude_nodes = c(NA, "A"))
    },
    entrances = function(page) {
      entrances <- prior_with(page)
      names(entrances) <- c("url", "entrances")
      ga4_entrance_teleport(entrances, "url", "entrances",
                            vertex_names = c("A", page, accented))
    },
    seeds = function(page) seed_prior(c(page, accented, "A")),
    transitions = function(page) {
      steps <- ga4_page_transitions(events(page))
      list(steps, smooth_transitions(steps, links_with(page), min_support = 1))
    },
    weights = function(page) {
      list(
        transform_edge_weights(links_with(page), "weight", by = "from"),
        validate_edge_weights(links_with(page), "weight", action = "none")
      )
    },
    compare = function(page) {
      both <- scores(page)
      list(compare_pagerank(both[[1]], both[[2]]),
           compare_pagerank(both[[2]], both[[1]]))
    },
    choices = function(page) {
      choice_sets(
        data.frame(impression_id = c(page, accented), source = c(page, "A"),
                   n_shown = 1:2, clicked_link_id = c(page, NA)),
        data.frame(impression_id = c(page, accented, accented),
                   link_id = c(page, page, accented))
      )
    },
    link_model = function(page) {
      shown <- c(page, accented, "a", "b", "c", "d")
      choices <- choice_sets(
        data.frame(impression_id = shown, source = rev(shown), n_shown = 2L,
                   clicked_link_id = c("x", "y", NA, page, "x", NA)),
        data.frame(impression_id = rep(shown, each = 2),
                   link_id = c("x", "y", "x", "y", "x", "y", "x", page, "x",
                               "y", "x", "y"),
                   slot = rep(1:2, 6), session = rep(shown[c(1, 2, 1, 2, 1, 2)],
                                                     each = 2))
      )
      list(
        reasonable_surfer(choices, "slot", lambda = 1),
        validate_link_model(
          choices, "slot", holdout = c(page, accented, "a"), lambda = 1,
          cluster_col = "session", n_boot = 100
        )
      )
    },
    model_weights = function(page) {
      model_link_weights(
        data.frame(source = c(page, accented, page, accented), x = 1:4),
        c(x = 0.5)
      )
    }
  ))
})

test_that("exports and simulations don't depend on the name of a page", {
  simulate <- function(page, ...) {
    simulate_changes(links_with(page), ..., clean_urls = FALSE)
  }
  export <- function(page, format) {
    links <- links_with(page)
    folder <- withr::local_tempdir()
    # The message names the folder, which is another one each time.
    suppressMessages(export_graph(
      pagerank(links, clean_urls = FALSE), links,
      file.path(folder, "graph.txt"), format
    ))
    lapply(
      sort(list.files(folder, full.names = TRUE)), readLines,
      encoding = "UTF-8", warn = FALSE
    )
  }
  calls <- list(
    unchanged = function(page) simulate(page),
    links = function(page) {
      simulate(
        page,
        add_links_df = data.frame(from = c(page, "A"), to = c("C", accented)),
        remove_links_df = data.frame(
          from = c(page, accented), to = c(accented, "B")
        )
      )
    },
    links_and_missing_ends = function(page) {
      no_target <- data.frame(from = "A", to = NA_character_)
      no_source <- data.frame(from = NA_character_, to = "B")
      list(
        simulate(page, remove_links_df = data.frame(from = "A", to = page)),
        simulate(page, remove_links_df = data.frame(from = page, to = "A")),
        simulate(page, remove_links_df = no_target),
        simulate(page, add_links_df = no_target),
        # No link matches, and the warning looks behind redirects too.
        simulate_changes(
          rbind(no_target, data.frame(from = c("A", "B"), to = c("B", "A"))),
          remove_links_df = data.frame(from = "A", to = page),
          redirects_df = data.frame(from = "s", to = page), clean_urls = FALSE
        ),
        simulate_changes(
          rbind(no_source, data.frame(from = c("A", "B"), to = c("B", "A"))),
          remove_links_df = data.frame(from = page, to = "B"),
          clean_urls = FALSE
        )
      )
    },
    moved = function(page) {
      simulate(page, redirect_urls_df = data.frame(from = "A", to = page),
               redirects_df = into_page(page))
    },
    removed = function(page) simulate(page, remove_urls = c(page, "s")),
    exported = function(page) {
      lapply(c("graphml", "dot", "edgelist", "pajek"), export, page = page)
    }
  )
  for (scope in c("keep", "leak")) {
    calls[[scope]] <- local({
      rules <- fold_rules(out_of_scope = scope)
      function(page) {
        simulate(
          page, fold_rules = rules,
          redirects_df = data.frame(from = c("A", "B"), to = c(page, "X"))
        )
      }
    })
  }
  expect_same_for_any_name(calls)
})

test_that("crawl tables don't depend on the name of a page", {
  site <- "https://example.test/"
  bundle <- function(page) {
    urls <- c(site, paste0(site, accented), paste0(site, "a"))
    screaming_frog_bundle(
      data.frame(
        Address = urls, `Status Code` = "200",
        Indexability = c("Indexable", page, accented),
        `Indexability Status` = c(page, accented, page),
        `Redirect URL` = "", `Canonical Link Element` = "", check.names = FALSE
      ),
      data.frame(
        Type = "Hyperlink", Source = c(urls, page, urls[1], NA),
        Destination = c(urls[c(2, 3, 1, 1)], accented, page),
        Follow = "TRUE", Rel = "", `Link Position` = "Content",
        `Link Origin` = "HTML", check.names = FALSE
      ),
      "all_outlinks"
    )
  }
  expect_same_for_any_name(list(
    bundle = bundle,
    scores = function(page) pagerank_screaming_frog(bundle(page)),
    simulated = function(page) {
      simulate_changes_screaming_frog(
        bundle(page), remove_urls = paste0(site, "a")
      )
    },
    positions = function(page) {
      .sf_content_position_index(
        c(page, accented, page, NA, accented, page), rep("content", 6),
        "all_outlinks"
      )
    }
  ))
})

test_that("a missing cluster stops the check of a link model", {
  # A factor can have a level for missing values and miss a value besides.
  cluster <- factor(c(NA, NA, "x", "x"), exclude = NULL)
  is.na(cluster)[2] <- TRUE
  expect_error(
    .impression_clusters(
      data.frame(session = cluster), "session", 1:4, c(1, 1, 2, 2)
    ),
    "without missing ones"
  )
})
