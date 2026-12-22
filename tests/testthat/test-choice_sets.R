choice_impressions <- data.frame(
  impression_id = c("b", "a", "empty"),
  source = c("/home", "/home", "/end"),
  n_shown = c(2L, 2L, 0L),
  clicked_link_id = c("body", NA, NA)
)
choice_links <- data.frame(
  impression_id = c("a", "b", "a", "b"),
  link_id = c("body", "menu", "exit", "body"),
  target = c("/news", "/shop", "/out", "/shop"),
  position = c(1L, 1L, 2L, 2L),
  placement = factor(c("body", "nav", "footer", "body"))
)

test_that("each impression keeps its links in order and has one exit", {
  out <- choice_sets(choice_impressions, choice_links)
  expect_identical(out, data.frame(
    impression_id = c("b", "b", "b", "a", "a", "a", "empty"),
    source = c(rep("/home", 6), "/end"),
    link_id = c("menu", "body", NA, "body", "exit", NA, NA),
    target = c("/shop", "/shop", NA, "/news", "/out", NA, NA),
    position = c(1L, 2L, NA, 1L, 2L, NA, NA),
    placement = factor(c("nav", "body", NA, "body", "footer", NA, NA)),
    is_exit = c(FALSE, FALSE, TRUE, FALSE, FALSE, TRUE, TRUE),
    selected = c(FALSE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE)
  ))
})

test_that("a click-only subset or missing non-click fails the count check", {
  expect_error(choice_sets(choice_impressions, choice_links[4, ]), "n_shown")
  for (i in 1:3) {
    expect_error(choice_sets(choice_impressions, choice_links[-i, ]), "n_shown")
  }
  moved <- choice_links
  moved$impression_id[3] <- "b"
  expect_error(choice_sets(choice_impressions, moved), "n_shown")
})

test_that("the clicked link must occur in that impression", {
  impressions <- choice_impressions
  impressions$clicked_link_id[1] <- "exit"
  expect_error(choice_sets(impressions, choice_links), "clicked_link_id")
  impressions$clicked_link_id <- c("menu", "body", "menu")
  expect_error(choice_sets(impressions, choice_links), "clicked_link_id")
  impressions$clicked_link_id[3] <- NA
  out <- choice_sets(impressions, choice_links)
  expect_identical(out$link_id[out$selected], c("menu", "body", NA))
})

test_that("no clicks and empty inputs need no placeholder link", {
  impressions <- choice_impressions
  impressions$clicked_link_id <- NA
  links <- choice_links[c("link_id", "impression_id")]
  out <- choice_sets(impressions, links)
  expect_identical(out$selected, out$is_exit)
  expect_named(out, c("impression_id", "source", "link_id", "is_exit",
                      "selected"))
  exits <- choice_sets(impressions[3, ], links[0, ])
  expect_true(exits$is_exit)
  expect_true(exits$selected)
  expect_identical(choice_sets(impressions[0, ], links[0, ]), out[0, ])
})

test_that("ambiguous and orphaned records are rejected", {
  repeated <- choice_impressions[c(1:3, 1), ]
  expect_error(choice_sets(repeated, choice_links), "Duplicate impression_id")
  expect_error(choice_sets(choice_impressions[-2, ], choice_links), "Unknown")
  links <- choice_links
  links$link_id[2] <- "body"
  expect_error(choice_sets(choice_impressions, links), "Duplicate link_id")
})

test_that("choice sets require explicit outcomes, counts and valid IDs", {
  expect_error(choice_sets(choice_impressions[-4], choice_links),
               "clicked_link_id")
  for (count in list(NA, -1, 1.5, Inf, "2")) {
    impressions <- choice_impressions
    impressions$n_shown[1] <- count
    expect_error(choice_sets(impressions, choice_links), "n_shown")
  }
  for (id in list(NA, " ", 1:4, factor(letters[1:4]))) {
    links <- choice_links
    links$link_id <- id
    expect_error(choice_sets(choice_impressions, links), "link_id")
  }
  impressions <- choice_impressions
  impressions$clicked_link_id[2] <- ""
  expect_error(choice_sets(impressions, choice_links), "clicked_link_id")
})

test_that("link features cannot overwrite output or lose their meaning", {
  for (name in c("selected", "is_exit", "source")) {
    links <- choice_links
    links[[name]] <- FALSE
    expect_error(choice_sets(choice_impressions, links), "Reserved")
  }
  links <- choice_links
  links$bytes <- raw(4)
  expect_error(choice_sets(choice_impressions, links), "features")
  names(links)[6] <- "target"
  expect_error(choice_sets(choice_impressions, links), "unique column names")
})
