# Time in line with the input, and not with its square (#86).

# How many times as long `run` takes for eight times the input: about 8 when
# the time is in line with it, and up to 64 when it grows with the square. CPU
# time and the shortest of three runs, as other jobs on the machine stretch the
# rest.
growth <- function(n, make, run) {
  spent <- vapply(c(n, 8 * n), function(size) {
    input <- make(size)
    min(replicate(3L, cpu_seconds(function() run(input))))
  }, numeric(1))
  spent[2L] / spent[1L]
}

# The clock of Windows moves in steps of 16 ms, longer than some runs take. So
# `run` is repeated until the steps no longer matter.
cpu_seconds <- function(run) {
  times <- 1L
  repeat {
    time <- system.time(for (i in seq_len(times)) run())
    spent <- sum(time[c("user.self", "sys.self")])
    if (spent >= 0.2) {
      return(spent / times)
    }
    times <- 2L * times
  }
}

two_page_loops <- function(n) {
  a <- paste0("a", seq_len(n))
  b <- paste0("b", seq_len(n))
  data.frame(from = c(a, b), to = c(b, a))
}

describe("eight times the input takes far less than 64 times as long", {
  it("in export_graph(format = \"dot\")", {
    skip_on_cran()
    file <- withr::local_tempfile(fileext = ".dot")
    ratio <- growth(4000L, function(n) {
      pages <- paste0("p", seq_len(n))
      list(
        pages = data.frame(node_name = pages, pagerank = 1 / n),
        links = data.frame(from = pages, to = rev(pages))
      )
    }, function(input) export_graph(input$pages, input$links, file, "dot"))
    expect_lt(ratio, 20)
  })

  it("in smooth_transitions()", {
    skip_on_cran()
    ratio <- growth(500L, function(n) {
      # Every page links to the ten after it, and one of these was followed.
      from <- rep(seq_len(n), each = 10L)
      links <- data.frame(
        from = paste0("p", from), to = paste0("p", from + 1:10)
      )
      followed <- links[seq(1L, nrow(links), by = 10L), ]
      followed$n <- 1
      list(followed = followed, links = links)
    }, function(input) smooth_transitions(input$followed, input$links))
    expect_lt(ratio, 20)
  })

  it("in the rule duplicates = \"most_frequent\"", {
    skip_on_cran()
    links <- data.frame(from = "p1", to = "p2")
    rules <- fold_rules(duplicates = "most_frequent")
    ratio <- growth(2000L, function(n) {
      page <- rep(seq_len(n), each = 2L)
      data.frame(from = paste0("p", page), to = paste0(c("a", "b"), page))
    }, function(input) resolve_redirects(links, input, fold_rules = rules))
    expect_lt(ratio, 20)
  })

  it("in audit_redirects() on many loops", {
    skip_on_cran()
    expect_lt(growth(2000L, two_page_loops, audit_redirects), 20)
  })

  it("in audit_fold() on many canonical loops", {
    skip_on_cran()
    ratio <- growth(2000L, two_page_loops, function(input) {
      audit_fold(canonicals_df = input)
    })
    expect_lt(ratio, 20)
  })
})

test_that("most frequent counts a page named NaN", {
  links <- data.frame(from = "A", to = "D")
  rules <- data.frame(from = "A", to = c("NaN", "NaN", "B"))
  out <- resolve_redirects(
    links, rules, fold_rules = fold_rules(duplicates = "most_frequent")
  )
  expect_identical(out$from, "NaN")
})
