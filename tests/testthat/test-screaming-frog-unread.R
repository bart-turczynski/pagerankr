# What the Screaming Frog import can't read, it says (#79).

u <- function(x) paste0("https://s.test/", x)
hyperlinks <- function(to, ..., from = "", follow = "true") {
  data.frame(
    Type = "Hyperlink", Source = u(from), Destination = u(to), Follow = follow,
    ..., check.names = FALSE
  )
}
pages <- function(path, ...) {
  data.frame(Address = u(path), ..., check.names = FALSE)
}
score_of <- function(result) {
  stats::setNames(result$pagerank, sub(u(""), "/", result$node_name))
}
warned <- function(expr) testthat::capture_warnings(expr)

describe("status codes with a decimal zero", {
  it("read as the codes they are", {
    expect_identical(
      .sf_parse_status_code(c("200.0", "404.00", "301", " 503.0 ", "20.0",
                              "200.5", "2000", "0", "", NA)),
      c(200L, 404L, 301L, 503L, NA, NA, NA, NA, NA, NA)
    )
  })

  it("keep redirects and dead pages, from a file and from a table", {
    links <- hyperlinks(c("old", "a", "gone"))
    text <- c(
      "Address,Status Code,Redirect URL", "https://s.test/,200.0,",
      "https://s.test/old,301.0,https://s.test/a", "https://s.test/a,200.0,",
      "https://s.test/gone,404.0,"
    )
    path <- withr::local_tempfile(fileext = ".csv")
    writeLines(text, path)
    # Three pages are left: / links to /a, twice through /old, and to /gone.
    # The links to /a count once, so /a and /gone get half each. /gone gets no
    # start and passes its score to the sink. With a start of t = 0.15 / 2 and
    # everything of /a starting again at / and /a:
    #   x = s + 0.85 * a / 2,  a = s + 0.85 * a / 2 + 0.425 * x,  gone = 0.425 x
    x <- 0.075 / (1 - 0.425)
    read <- pagerank_screaming_frog(screaming_frog_bundle(path, links))
    table <- pagerank_screaming_frog(screaming_frog_bundle(
      utils::read.csv(text = text, check.names = FALSE), links
    ))
    expect_equal(read, table, ignore_attr = TRUE)
    expect_setequal(names(score_of(read)), c("/", "/a", "/gone"))
    score <- score_of(read)
    expect_equal(
      score[["/"]], 0.075 + 0.425 * score[["/a"]], tolerance = 1e-8
    )
    expect_equal(score[["/gone"]], 0.425 * score[["/"]], tolerance = 1e-8)
    expect_identical(
      read$page_state[read$node_name == u("gone")], "response_dead"
    )
  })
})

describe("a filled cell that can't be read", {
  it("warns for status codes, but not for a page without an answer", {
    page <- pages(
      c("", "a", "b", "c"), `Status Code` = c("200", "0", "n/a", "OK")
    )
    expect_identical(
      warned(result <- screaming_frog_internal(page)),
      paste(
        "The column `Status Code` of the Screaming Frog export has 2 cells",
        "that can't be read: 'n/a', 'OK'. Those rows count as if they had no",
        "status code."
      )
    )
    expect_identical(result$diagnostics$invalid_status_codes, 2L)
    expect_no_warning(result <- screaming_frog_internal(page[1:2, ]))
    expect_identical(result$nodes$http_status, c(200L, NA))
    expect_match(
      warned(screaming_frog_links(hyperlinks("a", `Status Code` = "oui"))),
      "`Status Code` .* 1 cell that can't be read: 'oui'"
    )
  })

  it("warns for Follow, and Rel then decides", {
    links <- hyperlinks(
      c("a", "b", "c", "d", "e"),
      follow = c("WAHR", "FALSCH", "", "FALSCH", "true"),
      Rel = c("", "nofollow", "ugc nofollow", "", "nofollow")
    )
    expect_match(
      warned(result <- screaming_frog_links(links)),
      paste(
        "`Follow` .* 3 cells that can't be read: 'WAHR', 'FALSCH'. Those",
        "links count as followed unless `Rel` says nofollow"
      )
    )
    expect_identical(result$edges$nofollow, c(NA, TRUE, TRUE, NA, FALSE))
  })

  it("shows in print()", {
    links <- hyperlinks(
      c("a", "b", "c"), follow = c("WAHR", "true", "true"),
      `Status Code` = c("200", "x", "200"),
      `Link Origin` = c("HTML", "HTML", "Rendered HTML")
    )
    page <- pages(c("", "a"), `Status Code` = c("y", "200"))
    bundle <- suppressWarnings(
      screaming_frog_bundle(page, links, origin_policy = "html")
    )
    shown <- capture.output(print(bundle))
    for (line in c(
      "Excluded by origin: *1 *$", "Unreadable Follow cells: 1 *$",
      "Unreadable status codes: 2 *$"
    )) {
      expect_match(shown, line, all = FALSE)
    }
  })
})

describe("an export without links or rows", {
  page <- pages("", `Status Code` = 200L)

  it("makes a bundle, with a warning that says what is missing", {
    spanish <- hyperlinks("a")
    spanish$Type <- "Hiperenlace"
    expect_match(
      warned(bundle <- screaming_frog_bundle(page, spanish)),
      "no row of the type 'Hyperlink', so no link counts. .* 'Hiperenlace'"
    )
    expect_identical(nrow(bundle$edges), 0L)
    expect_output(print(bundle), "Excluded by type: *1")
    expect_error(pagerank_screaming_frog(bundle), "no graph-eligible edges")

    expect_match(
      warned(bundle <- screaming_frog_bundle(
        page, hyperlinks("a"), origin_policy = "html"
      )),
      "doesn't say where its links come from .* `origin_policy = \"html\"`"
    )
    expect_identical(nrow(bundle$edges), 0L)
  })

  it("reads tables with a header alone", {
    none <- screaming_frog_internal(page[0, ])
    expect_identical(nrow(none$nodes), 0L)
    expect_no_warning(links <- screaming_frog_links(hyperlinks("a")[0, ]))
    expect_identical(nrow(links$edges), 0L)
    expect_output(print(screaming_frog_bundle(none, links)), "Nodes: *0")
  })
})

test_that("segments are the text of the export", {
  page <- pages(c("", "a"), `Status Code` = 200, Segments = c("Shop", "2"))
  expect_identical(
    screaming_frog_internal(page)$nodes$segments, c("Shop", "2")
  )
  links <- hyperlinks(
    "a", `Source Segments` = "Shop", `Destination Segments` = "Blog"
  )
  seen <- screaming_frog_links(links)$observations
  expect_identical(
    c(seen$source_segments, seen$destination_segments), c("Shop", "Blog")
  )
})

test_that("a comma in Response Time is a decimal mark", {
  page <- pages(
    c("", "a", "b"), `Status Code` = 200, `Size (Bytes)` = "1,234",
    `Response Time` = c("0,123", "1.5", "2")
  )
  nodes <- screaming_frog_internal(page)$nodes
  expect_identical(nodes$response_time_seconds, c(0.123, 1.5, 2))
  expect_identical(nodes$size_bytes, rep(1234, 3))
})

test_that("a class name with a bracket or a slash is still one predicate", {
  expect_identical(
    sf_container_from_path(c(
      "//body/main/div[@class='w-[14px]'][2]/a[@class='text-[14px]']",
      "//body/main/div[@class='c[2]']/a[3]", "//body/p[2]/A",
      "//body/div[@class=\"it's\"]/a[@class=\"x's/a\"]"
    )),
    c(
      "//body/main/div[@class='w-[14px]']", "//body/main/div[@class='c[2]']",
      "//body/p", "//body/div[@class=\"it's\"]"
    )
  )
  expect_identical(
    sf_region_from_path(c(
      "//body/main/div[@class='x/footer/y']/a", "//body/footer[@id='a/b']/a",
      "//body/div[@class='a]/nav/b']/a", "//body/div[broken/a"
    )),
    c("content", "footer", "content", "content")
  )
})
