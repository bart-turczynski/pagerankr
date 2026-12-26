# Tests for ga4_page_transitions()

describe("ga4_page_transitions: basic edge list", {
  it("produces a from/to edge list with counts in pagerank() input shape", {
    events <- data.frame(
      user_pseudo_id = c("u1", "u1", "u1", "u2", "u2"),
      ga_session_id = c(1, 1, 1, 9, 9),
      page_location = c("/home", "/blog", "/contact", "/home", "/blog"),
      event_timestamp = c(100, 200, 300, 100, 200),
      batch_page_id = c(0, 1, 2, 0, 1),
      batch_ordering_id = c(0, 0, 0, 0, 0),
      batch_event_index = c(0, 1, 2, 0, 1)
    )
    res <- ga4_page_transitions(events)

    expect_s3_class(res, "data.frame")
    expect_named(res, c("from", "to", "n"))
    expect_type(res$from, "character")
    expect_type(res$to, "character")
    expect_type(res$n, "integer")

    # /home->/blog occurs in both sessions, so count == 2.
    home_blog <- res[res$from == "/home" & res$to == "/blog", ]
    expect_equal(home_blog$n, 2L)
    blog_contact <- res[res$from == "/blog" & res$to == "/contact", ]
    expect_equal(blog_contact$n, 1L)
  })

  it("feeds straight into pagerank()", {
    events <- data.frame(
      user_pseudo_id = c("u1", "u1", "u1"),
      ga_session_id = c(1, 1, 1),
      page_location = c("/a", "/b", "/c"),
      event_timestamp = c(1, 2, 3)
    )
    res <- ga4_page_transitions(events)
    pr <- pagerank(res, weight_col = "n", clean_urls = FALSE)
    expect_s3_class(pr, "data.frame")
    expect_gte(nrow(pr), 3)
  })
})


describe("ga4_page_transitions: deterministic ordering with tied timestamps", {
  # The acceptance fixture: events sharing the SAME event_timestamp must order
  # deterministically via the batch tie-break fields.
  make_tied_events <- function(row_order) {
    e <- data.frame(
      user_pseudo_id = rep("u1", 3),
      ga_session_id = rep(1, 3),
      page_location = c("/p1", "/p2", "/p3"),
      event_timestamp = c(500, 500, 500), # all tied
      batch_page_id = c(0, 0, 0),
      batch_ordering_id = c(0, 0, 0),
      batch_event_index = c(0, 1, 2) # true client order
    )
    e[row_order, , drop = FALSE]
  }

  it("recovers stable order from tied timestamps via batch_event_index", {
    # Even when the rows arrive shuffled, the batch fields impose order
    # /p1 -> /p2 -> /p3.
    res <- ga4_page_transitions(make_tied_events(c(3, 1, 2)))
    expect_equal(
      res[order(res$from), c("from", "to")],
      data.frame(
        from = c("/p1", "/p2"),
        to = c("/p2", "/p3")
      ),
      ignore_attr = TRUE
    )
  })

  it("is invariant to input row permutation (deterministic)", {
    perms <- list(c(1, 2, 3), c(3, 2, 1), c(2, 3, 1), c(2, 1, 3))
    results <- lapply(perms, function(p) {
      ga4_page_transitions(make_tied_events(p))
    })
    for (r in results[-1]) {
      expect_equal(r, results[[1]])
    }
  })

  it("breaks ties on batch_page_id then batch_ordering_id", {
    # All timestamps tied; ordering must walk batch_page_id, then
    # batch_ordering_id, then batch_event_index.
    e <- data.frame(
      user_pseudo_id = rep("u1", 3),
      ga_session_id = rep(1, 3),
      page_location = c("/third", "/first", "/second"),
      event_timestamp = c(7, 7, 7),
      batch_page_id = c(2, 0, 1),
      batch_ordering_id = c(0, 0, 0),
      batch_event_index = c(0, 0, 0)
    )
    res <- ga4_page_transitions(e)
    # Order is /first -> /second -> /third.
    expect_equal(res$n[res$from == "/first" & res$to == "/second"], 1L)
    expect_equal(res$n[res$from == "/second" & res$to == "/third"], 1L)
    expect_false(any(res$from == "/third"))
  })
})


describe("ga4_page_transitions: session boundaries", {
  it("never joins page views across sessions", {
    events <- data.frame(
      user_pseudo_id = c("u1", "u1", "u1"),
      ga_session_id = c(1, 1, 2), # last view is a new session
      page_location = c("/a", "/b", "/c"),
      event_timestamp = c(1, 2, 3)
    )
    res <- ga4_page_transitions(events)
    # /b -> /c crosses a session boundary and must not appear.
    expect_false(any(res$from == "/b" & res$to == "/c"))
    expect_true(any(res$from == "/a" & res$to == "/b"))
  })

  it("separates sessions by user too", {
    events <- data.frame(
      user_pseudo_id = c("u1", "u2"),
      ga_session_id = c(1, 1), # same session id, different user
      page_location = c("/a", "/b"),
      event_timestamp = c(1, 2)
    )
    res <- ga4_page_transitions(events)
    expect_equal(nrow(res), 0L)
    expect_named(res, c("from", "to", "n"))
  })
})


describe("ga4_page_transitions: self-transitions", {
  it("drops consecutive same-page views by default (reloads)", {
    events <- data.frame(
      user_pseudo_id = c("u1", "u1", "u1"),
      ga_session_id = c(1, 1, 1),
      page_location = c("/a", "/a", "/b"),
      event_timestamp = c(1, 2, 3)
    )
    res <- ga4_page_transitions(events)
    expect_false(any(res$from == "/a" & res$to == "/a"))
    expect_true(any(res$from == "/a" & res$to == "/b"))
  })

  it("keeps self-transitions when drop_self_transitions = FALSE", {
    events <- data.frame(
      user_pseudo_id = c("u1", "u1"),
      ga_session_id = c(1, 1),
      page_location = c("/a", "/a"),
      event_timestamp = c(1, 2)
    )
    res <- ga4_page_transitions(events, drop_self_transitions = FALSE)
    expect_equal(res$n[res$from == "/a" & res$to == "/a"], 1L)
  })
})


describe("ga4_page_transitions: custom column names", {
  it("honors custom session/page/ordering and output column names", {
    events <- data.frame(
      uid = c("u1", "u1"),
      sess = c(1, 1),
      page = c("/x", "/y"),
      ts = c(1, 2)
    )
    res <- ga4_page_transitions(
      events,
      user_id_col = "uid",
      session_id_col = "sess",
      page_col = "page",
      timestamp_col = "ts",
      from_col = "source",
      to_col = "target",
      count_col = "weight"
    )
    expect_named(res, c("source", "target", "weight"))
    expect_equal(res$weight, 1L)
  })

  it("works without any batch tie-break columns present", {
    events <- data.frame(
      user_pseudo_id = c("u1", "u1"),
      ga_session_id = c(1, 1),
      page_location = c("/a", "/b"),
      event_timestamp = c(1, 2)
    )
    expect_silent(ga4_page_transitions(events))
  })
})


describe("ga4_page_transitions: edge cases", {
  it("returns an empty edge list for empty input", {
    events <- data.frame(
      user_pseudo_id = character(0),
      ga_session_id = numeric(0),
      page_location = character(0),
      event_timestamp = numeric(0)
    )
    res <- ga4_page_transitions(events)
    expect_equal(nrow(res), 0L)
    expect_named(res, c("from", "to", "n"))
  })

  it("returns empty when every session has a single page view", {
    events <- data.frame(
      user_pseudo_id = c("u1", "u2"),
      ga_session_id = c(1, 1),
      page_location = c("/a", "/b"),
      event_timestamp = c(1, 1)
    )
    res <- ga4_page_transitions(events)
    expect_equal(nrow(res), 0L)
  })

  it("drops transitions adjacent to an NA page", {
    events <- data.frame(
      user_pseudo_id = c("u1", "u1", "u1"),
      ga_session_id = c(1, 1, 1),
      page_location = c("/a", NA, "/b"),
      event_timestamp = c(1, 2, 3)
    )
    res <- ga4_page_transitions(events)
    # /a->NA and NA->/b both dropped; no usable transition remains.
    expect_equal(nrow(res), 0L)
  })

  it("returns empty when events_df has only a single row", {
    events <- data.frame(
      user_pseudo_id = "u1",
      ga_session_id = 1,
      page_location = "/a",
      event_timestamp = 1
    )
    res <- ga4_page_transitions(events)
    expect_equal(nrow(res), 0L)
    expect_named(res, c("from", "to", "n"))
  })
})


describe("ga4_page_transitions: validation", {
  it("errors when events_df is not a data frame", {
    expect_error(ga4_page_transitions(list(a = 1)), "must be a data frame")
  })

  it("errors on a missing required column", {
    events <- data.frame(
      user_pseudo_id = "u1",
      ga_session_id = 1,
      page_location = "/a"
    )
    expect_error(
      ga4_page_transitions(events),
      "missing required column"
    )
  })

  it("errors on a bad drop_self_transitions flag", {
    events <- data.frame(
      user_pseudo_id = "u1", ga_session_id = 1,
      page_location = "/a", event_timestamp = 1
    )
    expect_error(
      ga4_page_transitions(events, drop_self_transitions = "yes"),
      "must be TRUE or FALSE"
    )
  })

  it("errors when a scalar-string argument is not a character", {
    events <- data.frame(
      user_pseudo_id = "u1", ga_session_id = 1,
      page_location = "/a", event_timestamp = 1
    )
    expect_error(
      ga4_page_transitions(events, user_id_col = 123),
      "must be a single non-NA character string"
    )
  })

  it("errors when a scalar-string argument has length != 1", {
    events <- data.frame(
      user_pseudo_id = "u1", ga_session_id = 1,
      page_location = "/a", event_timestamp = 1
    )
    expect_error(
      ga4_page_transitions(events, user_id_col = c("a", "b")),
      "must be a single non-NA character string"
    )
  })

  it("errors when a scalar-string argument is NA", {
    events <- data.frame(
      user_pseudo_id = "u1", ga_session_id = 1,
      page_location = "/a", event_timestamp = 1
    )
    expect_error(
      ga4_page_transitions(events, user_id_col = NA_character_),
      "must be a single non-NA character string"
    )
  })

  it("errors when drop_self_transitions has length != 1", {
    events <- data.frame(
      user_pseudo_id = "u1", ga_session_id = 1,
      page_location = "/a", event_timestamp = 1
    )
    expect_error(
      ga4_page_transitions(events, drop_self_transitions = c(TRUE, FALSE)),
      "must be TRUE or FALSE"
    )
  })

  it("errors when drop_self_transitions is NA", {
    events <- data.frame(
      user_pseudo_id = "u1", ga_session_id = 1,
      page_location = "/a", event_timestamp = 1
    )
    expect_error(
      ga4_page_transitions(events, drop_self_transitions = NA),
      "must be TRUE or FALSE"
    )
  })
})


# One session whose views are /first, /second and /third, in rows that are not
# in that order.
ordered_views <- function(...) {
  data.frame(
    user_pseudo_id = "u", ga_session_id = 1,
    page_location = c("/third", "/first", "/second"), ...
  )
}
in_order <- data.frame(
  from = c("/first", "/second"), to = c("/second", "/third"), n = c(1L, 1L)
)

# A 64-bit integer column. bit64 keeps the integer n in the bytes of the double
# n * 2^-1074, and a missing one in those of -0.
as_int64 <- function(x) {
  structure(ifelse(is.na(x), -0, x * 2^-1074), class = "integer64")
}

describe("ga4_page_transitions: order columns that aren't stored as numbers", {
  it("reads text and factors as numbers", {
    # As text, "10000" comes first and "999" last.
    times <- c("20000", "999", "10000")
    for (time in list(times, factor(times))) {
      expect_identical(
        ga4_page_transitions(ordered_views(event_timestamp = time)), in_order
      )
    }
    for (column in c(
      "batch_page_id", "batch_ordering_id", "batch_event_index"
    )) {
      events <- ordered_views(event_timestamp = 5)
      for (index in list(c("100", "9", "10"), factor(c("100", "9", "10")))) {
        events[[column]] <- index
        expect_identical(ga4_page_transitions(events), in_order)
      }
    }
  })

  it("stops at other text, and names the column and the value", {
    events <- ordered_views(
      event_timestamp = c("300", "2026-12-26 10:00:00", "soon")
    )
    expect_error(
      ga4_page_transitions(events),
      paste0(
        "column 'event_timestamp' has \"2026-12-26 10:00:00\", ",
        "which is not a number"
      ),
      fixed = TRUE
    )
    events <- ordered_views(event_timestamp = 5, page_no = c("1", "2", "p3"))
    expect_error(
      ga4_page_transitions(events, batch_page_id_col = "page_no"),
      "column 'page_no' has \"p3\"",
      fixed = TRUE
    )
  })

  it("keeps the order of 64-bit integers, also when bit64 is not loaded", {
    # Microseconds that differ in the last digit.
    events <- ordered_views(event_timestamp = 0)
    events$event_timestamp <- as_int64(1.7e15 + c(3, 1, 2))
    expect_identical(ga4_page_transitions(events), in_order)

    events$event_timestamp <- as_int64(c(5, 5, 5))
    events$batch_event_index <- as_int64(c(10, 0, 9))
    events$ga_session_id <- as_int64(c(7, 7, 7))
    expect_identical(ga4_page_transitions(events), in_order)

    events$event_timestamp <- as_int64(c(3, NA, 2))
    expect_error(ga4_page_transitions(events), "'event_timestamp' is missing")
  })

  it("takes date-times", {
    time <- as.POSIXct("2026-12-26 10:00:00", tz = "UTC") + c(60, 0, 30)
    expect_identical(
      ga4_page_transitions(ordered_views(event_timestamp = time)), in_order
    )
  })
})


describe("ga4_page_transitions: missing order values", {
  it("stops when the order of a session's views is unknown", {
    # What bigrquery makes of microseconds by default: R integers end at
    # 2147483647, and larger numbers become NA.
    for (time in list(NA_integer_, NA, "", c("3", "1", ""))) {
      expect_error(
        ga4_page_transitions(ordered_views(event_timestamp = time)),
        "column 'event_timestamp' is missing for [13] of the 3 page views"
      )
    }
    expect_error(
      ga4_page_transitions(ordered_views(event_timestamp = NA_integer_)),
      "`bigint = \"integer64\"`",
      fixed = TRUE
    )
    expect_error(
      ga4_page_transitions(
        ordered_views(event_timestamp = 1, ts = c(3, NA, 2)),
        timestamp_col = "ts"
      ),
      "column 'ts' is missing for 1 of the 3 page views",
      fixed = TRUE
    )
  })

  it("needs no time for a view that is alone in its session", {
    events <- rbind(
      ordered_views(event_timestamp = c(3, 1, 2)),
      data.frame(
        user_pseudo_id = c("u", "v"), ga_session_id = c(2, 1),
        page_location = "/alone", event_timestamp = NA
      )
    )
    expect_silent(res <- ga4_page_transitions(events))
    expect_identical(res, in_order)
  })

  it("puts a missing batch value after the others at the same time", {
    for (index in list(c(NA, 0, 1), c("", "9", "10"))) {
      events <- ordered_views(event_timestamp = 5, batch_event_index = index)
      expect_identical(ga4_page_transitions(events), in_order)
    }
  })
})


describe("ga4_page_transitions: views without a user or session ID", {
  it("leaves them out and gives one warning with their number", {
    views <- ordered_views(event_timestamp = c(3, 1, 2))
    no_user <- transform(views, user_pseudo_id = NA)
    no_session <- transform(views, ga_session_id = NA)
    warned <- capture_warnings(
      res <- ga4_page_transitions(rbind(no_user, views, no_session))
    )
    expect_length(warned, 1L)
    expect_match(
      warned,
      "6 of 9 page views have no `user_pseudo_id` or no `ga_session_id`",
      fixed = TRUE
    )
    expect_identical(res, in_order)
  })

  it("takes a blank ID for a missing one", {
    # Two visitors, who would otherwise look like one session of /a, then /b.
    events <- data.frame(
      user_pseudo_id = c("", " "), ga_session_id = 1,
      page_location = c("/a", "/b"), event_timestamp = 1:2
    )
    expect_warning(
      res <- ga4_page_transitions(events), "2 of 2 page views",
      fixed = TRUE
    )
    expect_identical(nrow(res), 0L)
    events$user_pseudo_id <- factor(c("", "u"))
    expect_warning(ga4_page_transitions(events), "1 of 2 page views")
  })

  it("finds a missing 64-bit ID, also when bit64 is not loaded", {
    events <- ordered_views(event_timestamp = c(3, 1, 2))
    events$ga_session_id <- as_int64(c(NA, NA, 7))
    expect_warning(
      res <- ga4_page_transitions(events), "2 of 3 page views",
      fixed = TRUE
    )
    expect_identical(nrow(res), 0L)
  })

  it("writes large numbers in full", {
    events <- data.frame(
      user_pseudo_id = rep(c(NA, "u"), c(600, 400)), ga_session_id = 1,
      page_location = "/a", event_timestamp = 1:1000
    )
    expect_warning(
      ga4_page_transitions(events), "600 of 1,000 page views",
      fixed = TRUE
    )
  })

  it("asks nothing of the times of the views it leaves out", {
    events <- rbind(
      ordered_views(event_timestamp = c(3, 1, 2)),
      transform(ordered_views(event_timestamp = NA), ga_session_id = NA)
    )
    expect_warning(res <- ga4_page_transitions(events), "3 of 6 page views")
    expect_identical(res, in_order)
  })
})


describe("ga4_page_transitions: the way to pagerank()", {
  # Twelve sessions of two views: ten go from the home page to /b, each with an
  # address of its own for the home page, and two go to /c.
  visits <- data.frame(
    user_pseudo_id = rep(sprintf("u%d", 1:12), each = 2), ga_session_id = 1,
    page_location = paste0("https://s.test/", rbind(
      c(sprintf("?gclid=%d", 1:10), "", ""), rep(c("b", "c"), c(10, 2))
    )),
    event_timestamp = 1:2
  )
  # /b and /c link nowhere, so each page starts with 1 / (3 + 0.85), and the
  # home page passes 0.85 of it on.
  expect_scores <- function(res, share_b) {
    score <- stats::setNames(res$pagerank, res$node_name)
    pages <- paste0("https://s.test/", c("", "b", "c"))
    expect_setequal(names(score), pages)
    expect_equal(
      unname(score[pages]),
      c(1, 1 + 0.85 * share_b, 1 + 0.85 * (1 - share_b)) / 3.85
    )
  }

  it("keeps every visit with count_instances", {
    res <- ga4_page_transitions(visits)
    expect_identical(nrow(res), 11L)
    expect_identical(sum(res$n), 12L)
    expect_scores(
      pagerank(
        res, weight_col = "n", duplicate_edge_policy = "count_instances"
      ),
      10 / 12
    )
  })

  it("keeps every visit through smooth_transitions() after cleaning", {
    links <- data.frame(
      from = "https://s.test/", to = c("https://s.test/b", "https://s.test/c")
    )
    counted <- ga4_page_transitions(clean_url_columns(visits, "page_location"))
    expect_identical(counted$n, c(10L, 2L))
    # With k = 12 the twelve visits and the two links weigh the same.
    smooth <- smooth_transitions(counted, clean_url_columns(links), k = 12)
    share <- (10 / 12 + 1 / 2) / 2
    expect_equal(smooth$transition_probability, c(share, 1 - share))
    expect_scores(
      pagerank(
        smooth,
        weight_col = "transition_probability",
        duplicate_edge_policy = "count_instances"
      ),
      share
    )
  })
})
