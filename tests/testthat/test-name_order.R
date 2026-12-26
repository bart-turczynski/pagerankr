# Sorting pages by name: the same order in every language.

# Runs `code` in a language that sorts "/B" between "/a-b" and "/ab" or behind
# them, not before them as the C locale does.
in_a_language <- function(code) {
  old <- Sys.getlocale("LC_COLLATE")
  on.exit(suppressWarnings(Sys.setlocale("LC_COLLATE", old)))
  # The gate has the Turkish locale only.
  for (name in c("en_US.UTF-8", "tr_TR.UTF-8", "English_United States.utf8")) {
    if (nzchar(suppressWarnings(Sys.setlocale("LC_COLLATE", name)))) {
      if (!identical(sort(c("/a-b", "/B")), c("/B", "/a-b"))) {
        return(force(code))
      }
    }
  }
  skip("No locale here sorts capitals among small letters.")
}

in_c <- function(code) {
  old <- Sys.getlocale("LC_COLLATE")
  on.exit(suppressWarnings(Sys.setlocale("LC_COLLATE", old)))
  Sys.setlocale("LC_COLLATE", "C")
  force(code)
}

describe("the order of names", {
  names <- c("/ab", "/B", "/a-b", "/a", "/_", "/A")
  sorted <- c("/A", "/B", "/_", "/a", "/a-b", "/ab")

  it("goes by code point in any language", {
    expect_identical(in_c(.sort_names(names)), sorted)
    expect_identical(in_a_language(.sort_names(names)), sorted)
  })

  it("sorts by the first key, then by the next", {
    expect_identical(.name_order(c(2, 1, 1), c("a", "b", "B")), c(3L, 2L, 1L))
    expect_identical(
      .name_order(-c(1L, 1L, NA), c("b", "a", "A")), c(2L, 1L, 3L)
    )
  })

  it("drops or keeps missing names", {
    expect_identical(.sort_names(c("b", NA, "a")), c("a", "b"))
    expect_identical(.name_order(c("b", NA, "a")), c(3L, 1L, 2L))
    expect_identical(.sort_names(character(0)), character(0))
  })

  it("sorts one text alike in Latin-1 and in UTF-8", {
    utf8 <- c("caf\u00e9/b", "caf\u00e9/a", "caf\u00e8/c", "cafz")
    latin1 <- utf8
    latin1[c(1L, 3L)] <- iconv(utf8[c(1L, 3L)], "UTF-8", "latin1")
    expect_identical(.name_order(latin1), .name_order(utf8))
    expect_identical(.name_order(utf8), c(4L, 3L, 2L, 1L))
  })
})

describe("tables in another language", {
  # Every page but "/" has the same links, so all of them tie.
  pages <- c("/ab", "/B", "/a-b", "/Z", "/_x", "/a")
  links <- data.frame(from = c(rep("/", 6), pages), to = c(pages, rep("/", 6)))
  views <- data.frame(from = links$from, to = links$to, n = c(6:1, 1:6))
  tables <- function() {
    set.seed(1)
    score <- function(...) pagerank(links, clean_urls = FALSE, ...)
    list(
      pagerank = score(),
      prior = score(prior_df = data.frame(url = pages, weight = 1 / (1:6))),
      isolates = score(drop_isolates_flag = FALSE),
      hits = hits(links, clean_urls = FALSE),
      salsa = salsa(links, clean_urls = FALSE),
      compared = compare_pagerank(score(), score(damping = 0.5)),
      sweep = damping_sensitivity(links, damping = 0.5, clean_urls = FALSE),
      stable = pagerank_stability(links, top_k = 3, clean_urls = FALSE),
      topics = topic_sensitive_pagerank(
        links, list(t = "/", u = "/B"), clean_urls = FALSE
      ),
      feeders = topic_feeder_pagerank(links, "/", clean_urls = FALSE),
      changed = simulate_changes(
        links, add_links_df = data.frame(from = "/B", to = "/a"),
        clean_urls = FALSE
      ),
      nodes = drop_isolates(links),
      smooth = smooth_transitions(views, links, count_col = "n"),
      entrances = ga4_entrance_teleport(
        data.frame(url = pages, entrances = 1:6), pages,
        url_col = "url", entrances_col = "entrances"
      ),
      events = ga4_page_transitions(data.frame(
        user_pseudo_id = "u", ga_session_id = 1, event_timestamp = 1,
        batch_page_id = c("a", "B", "c", "_", "a-b", "Z"), page_location = pages
      )),
      absent = .sf_classify_absent_urls(
        data.frame(url = paste0("https://x.test", pages), input_row = 1:6),
        character(0)
      ),
      counts = .sf_count_df(data.frame(a = pages, b = rev(pages)), c("a", "b"))
    )
  }

  it("are the same as in the C locale, row by row and bit by bit", {
    quiet <- function() suppressMessages(tables())
    expect_identical(in_a_language(quiet()), in_c(quiet()))
  })
})
