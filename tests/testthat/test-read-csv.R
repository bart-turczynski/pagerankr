# A CSV file is read whole or not at all (#75).

# Writes `text` as it is, byte by byte, whatever the locale.
raw_csv <- function(..., env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeBin(unlist(lapply(list(...), function(x) {
    if (is.raw(x)) x else charToRaw(x)
  })), path)
  path
}
read <- function(path, ...) .read_csv_file(path, "file", ...)$table
bom <- as.raw(c(0xef, 0xbb, 0xbf))
utf8 <- Filter(
  function(x) nzchar(suppressWarnings(withr::with_locale(
    c(LC_CTYPE = Sys.getlocale("LC_CTYPE")), Sys.setlocale("LC_CTYPE", x)
  ))),
  c("C.UTF-8", "en_US.UTF-8", "English_United States.utf8")
)

for (locale in c("C", utf8[1L])) {
  if (is.na(locale)) next
  describe(paste("a CSV file, read under", locale), {
    withr::local_locale(c(LC_CTYPE = locale))

    it("gives every row, with cells as written", {
      path <- raw_csv(
        "from,to,note\r\n", "/a,/b,x\n", "\n",
        "\"/a,1\",\"/b\"\"2\"\"\",\"two\nlines, \"\"x\"\"\n\"\n",
        "/c, \"/d\" ,\r\n", "NA,\"NA\",' #"
      )
      expect_identical(read(path), data.frame(
        from = c("/a", "/a,1", "/c", NA), to = c("/b", "/b\"2\"", " /d ", NA),
        note = c("x", "two\nlines, \"x\"\n", "", "' #")
      ))
    })

    it("may begin with a mark and hold letters outside ASCII", {
      for (quote in c("", "\"")) {
        path <- raw_csv(
          bom, quote, "from", quote, ",to\n/caf\u00e9,/\u65e5\u672c\n"
        )
        table <- read(path)
        expect_named(table, c("from", "to"))
        expect_identical(
          lapply(table, charToRaw),
          list(from = charToRaw("/caf\u00e9"), to = charToRaw("/\u65e5\u672c"))
        )
        expect_identical(Encoding(table$from), "UTF-8")
      }
    })

    it("stops at the first line that is not UTF-8", {
      path <- raw_csv("from,to\n/a,/b\n/caf", as.raw(0xe9), ",/b\n/c,/d\n")
      expect_error(
        read(path), "cannot read file .*: line 3 is not UTF-8 text"
      )
      utf16 <- raw_csv(as.raw(c(0xff, 0xfe, 0x66, 0, 0x2c, 0, 0x74, 0)))
      expect_error(read(utf16), "it is not UTF-8 text")
      zeros <- raw_csv("from,to\n/a,/b\n", as.raw(rep(0, 9)))
      expect_error(read(zeros), "it is not UTF-8 text")
    })

    it("stops at quotation marks that enclose no cell", {
      wrong <- c(
        "/a?size=5\",/b\n/c,/d\n/e?size=5\",/f\n" = "on line 2 don't",
        "/a,/b\n/c,/d?q=\"x\"\n" = "on line 3 don't",
        "/a,\"/b\" x\n" = "on line 2 don't",
        "/a,\"/b\n/c,/d\n/e,/f \"x\n" = "on line 2 to line 4 don't",
        "/a,/b\n/c,\"/d\n/e,/f\n" = "opens on line 3 and never closes",
        "\"/a\n\",\"/d\n/e,/f\n" = "opens on line 3 and never closes"
      )
      for (text in names(wrong)) {
        expect_error(read(raw_csv("from,to\n", text)), wrong[[text]])
      }
    })

    it("stops at a row that is longer or shorter than the header", {
      wrong <- c(
        "/a,/b\n/c?x=1,2,/d\n" = "line 3 has 3 cells and the header 2\\.",
        "/a,/b,\n/c,/d,\n/e,/f,\n" =
          "line 2 has 3 cells and the header 2, and 2 more lines differ too",
        "/a,/b\n/c\n" = "line 3 has 1 cell and the header 2\\.",
        "/a,/b,/c,/d\n" = "line 2 has 4 cells",
        "\"/a\n\n\",/b\n/c\n" = "line 5 has 1 cell"
      )
      for (text in names(wrong)) {
        expect_error(read(raw_csv("from,to\n", text)), wrong[[text]])
      }
    })
  })
}

describe("the CSV reader", {
  it("reads only the columns it is asked for", {
    path <- raw_csv("a,b,a,c\n1,2,3,4\n")
    expect_identical(
      read(path, pick = function(header) c("c", "a")),
      data.frame(c = "4", a = "1")
    )
  })

  it("stops at a line break in a page name, and only there", {
    path <- raw_csv("from,note\n/a,\"x\ny\"\n\"/b\n/c\",z\n")
    page <- function(header) c("from", "to")
    expect_error(
      read(path, pages = page), "the from cell in the row on line 4 has a line"
    )
    expect_identical(read(path)$from, c("/a", "/b\n/c"))
  })

  it("takes a file in parts to the same table", {
    text <- c(
      "from,to\n", "/a,\"/b\n\n\"\"\n\"\n", "\n", rep("\"/c\",/d\n", 5), "/e,/f"
    )
    path <- raw_csv(paste(text, collapse = ""))
    fail <- function(...) stop(...)
    whole <- .check_csv_file(path, fail)
    expect_identical(
      whole,
      list(header = "from,to", header_end = 1L, starts = c(2L, 7:12))
    )
    for (n in 1:7) {
      expect_identical(.check_csv_file(path, fail, n), whole)
    }
    late <- raw_csv(paste(c(text, "\n\"/g\n", "/h,/i"), collapse = ""))
    for (n in 1:7) {
      expect_error(.check_csv_file(late, fail, n), "opens on line 13 and")
    }
  })

  it("tells an empty file from one with only a header", {
    expect_error(read(raw_csv(raw(0))), "it is empty")
    expect_error(read(raw_csv("\n\n")), "it is empty")
    expect_identical(
      read(raw_csv("from,to")), data.frame(from = character(), to = character())
    )
  })

  it("reads what write.csv() writes", {
    table <- data.frame(
      from = c("/a \"b\"", NA, "/c,d"), note = c("x\ny", "", "\\"), n = 1:3
    )
    path <- withr::local_tempfile()
    utils::write.csv(table, path, row.names = FALSE)
    table$n <- as.character(table$n)
    expect_identical(read(path), table)
  })
})

describe("a Screaming Frog export", {
  internal <- function(..., env = parent.frame()) {
    raw_csv(
      "Address,Status Code,Canonical Link Element 1,Redirect URL\n", ...,
      env = env
    )
  }

  it("is read whole or not at all", {
    dir <- system.file(
      "extdata", "reviews-microsite-before", package = "pagerankr"
    )
    path <- file.path(dir, "all_inlinks.csv")
    bytes <- readBin(path, "raw", file.size(path))
    at <- which(bytes == as.raw(10))[100] + 5L
    bytes[at] <- as.raw(0xe9)
    expect_error(
      screaming_frog_bundle(file.path(dir, "internal_all.csv"), raw_csv(bytes)),
      "cannot read the Screaming Frog file .*: line 101 is not UTF-8 text"
    )
    expect_error(
      screaming_frog_internal(internal("/a,200,,,\n/b,404,,,\n")),
      "line 2 has 5 cells and the header 4"
    )
  })

  it("with a header alone has its columns and no rows", {
    out <- sf_read_input(internal(), "internal_all")
    expect_identical(nrow(out), 0L)
    expect_identical(names(out)[1:2], c("address", "status_code"))
  })

  it("means the same with NA cells as the table it was written from", {
    page <- paste0("https://example.com/", c("a", "b", "c", "d"))
    table <- data.frame(
      Address = page, `Status Code` = c(200, 200, 301, 200),
      `Canonical Link Element 1` = c(page[1], NA, NA, page[2]),
      `Redirect URL` = c(NA, NA, page[1], NA), check.names = FALSE
    )
    path <- withr::local_tempfile()
    utils::write.csv(table, path, row.names = FALSE)
    from_file <- screaming_frog_internal(path)
    from_table <- screaming_frog_internal(table)
    expect_equal(from_file$nodes, from_table$nodes)
    expect_identical(from_file$nodes$canonical, c(page[1], NA, NA, page[2]))
    expect_identical(from_file$nodes$redirect_to, c(NA, NA, page[1], NA))
  })
})

describe("a blank URL cell is no page", {
  rules <- data.frame(
    from = c("/a", "/b", "/c", ""), to = c("/d", "", " ", "/e")
  )
  links <- data.frame(from = c("/a", "/b", "/c"), to = c("/b", "/c", "/a"))

  it("for the functions that fold", {
    folded <- data.frame(from = c("/d", "/b", "/c"), to = c("/b", "/c", "/d"))
    expect_equal(
      resolve_redirects(links, rules), folded, ignore_attr = "fold_map"
    )
    expect_equal(
      resolve_canonicals(links, rules), folded, ignore_attr = "fold_map"
    )
    expect_identical(build_fold_map(rules)$from, "/a")
    expect_identical(build_fold_map(NULL, rules)$from, "/a")
    expect_identical(audit_redirects(rules)$n_rules, 1L)
  })

  it("for scores, whether URLs are cleaned or not", {
    broken <- rbind(
      links, data.frame(from = c("/a", "", " "), to = c("", "/a", "/b"))
    )
    for (clean in c(TRUE, FALSE)) {
      score <- function(links, rules) {
        pagerank(links, canonicals_df = rules, clean_urls = clean)
      }
      expect_equal(
        score(broken, rules), score(links, rules[1, ]), ignore_attr = TRUE
      )
      expect_setequal(score(broken, rules)$node_name, c("/b", "/c", "/d"))
    }
  })
})
