rr_edges <- data.frame(from = c("A", "B", "C", "D"), to = c("B", "C", "A", "A"))
rr_prior <- data.frame(
  url = c("A", "B", "Z"), weight = c(90, 9, 1), clicks = c(1, 1, 5)
)
rr_score <- function(...) {
  pagerank(rr_edges, prior_df = rr_prior, clean_urls = FALSE, ...)
}

describe("prior_rules()", {
  it("keeps only the rules it was given, in a fixed order", {
    rules <- prior_rules(verbose = FALSE, transform = "log")
    expect_named(rules, c("transform", "verbose"))
    expect_length(prior_rules(), 0L)
  })

  it("prints as the call that makes it", {
    rules <- prior_rules(uniform_share = 0.15, weight_col = "clicks")
    code <- "prior_rules(uniform_share = 0.15, weight_col = \"clicks\")"
    expect_output(print(rules), code, fixed = TRUE)
    expect_identical(eval(parse(text = format(rules))), rules)
  })

  it("stops on a value it can't use, NULL included", {
    bad <- list(
      transform = list("sqrt", c("log", "zipf"), 1, NULL),
      uniform_share = list(-0.1, 1.1, NA_real_, "0.1", c(0, 1), NULL),
      inject_unmatched = list("yes", NA, 1, NULL),
      exclude_waste = list("yes", NA, 1, NULL),
      verbose = list("yes", NA, 1, NULL),
      weight_col = list(NULL, 2, c("weight", "clicks"))
    )
    expect_setequal(names(bad), setdiff(names(formals(prior_rules)), "..."))
    for (rule in names(bad)) {
      for (value in bad[[rule]]) {
        args <- stats::setNames(list(value), rule)
        expect_error(
          do.call(prior_rules, args),
          sprintf("`%s` in `prior_rules()` must be ", rule), fixed = TRUE
        )
      }
    }
  })

  it("stops on a name it does not know, or an old one", {
    expect_error(
      prior_rules(transfrom = "log"),
      "`transfrom` in `prior_rules\\(\\)`. Did you mean `transform`"
    )
    expect_error(
      prior_rules(prior_alpha = 0.1),
      "`prior_alpha` in `prior_rules()` is now `uniform_share`.", fixed = TRUE
    )
  })
})

describe("the prior_rules argument", {
  it("changes nothing when it names nothing", {
    plain <- suppressMessages(rr_score())
    for (rules in list(NULL, prior_rules())) {
      expect_identical(suppressMessages(rr_score(prior_rules = rules)), plain)
    }
  })

  it("takes the result of prior_rules() only", {
    for (bad in list("log", list(transform = "log"), rr_prior)) {
      expect_error(
        rr_score(prior_rules = bad),
        "`prior_rules` must be the result of `prior_rules()`, such as ",
        fixed = TRUE
      )
    }
  })

  it("checks an object that was edited", {
    rules <- prior_rules(uniform_share = 0.1)
    rules$uniform_share <- 7
    expect_error(rr_score(prior_rules = rules), "between 0 and 1")

    rules <- prior_rules()
    rules$inject_unmatchd <- TRUE
    expect_error(rr_score(prior_rules = rules), "Did you mean `inject_unm")
    expect_error(rr_score(preset = list(prior_rules = rules)), "Did you mean")
  })

  it("hands every rule to the calculation", {
    quiet <- function(...) prior_rules(..., verbose = FALSE)
    share <- function(...) {
      res <- rr_score(prior_rules = quiet(...))
      stats::setNames(res$prior_weight, res$node_name)[c("A", "B", "D")]
    }
    expect_equal(share(), c(A = 90, B = 9, D = 0) / 99)
    expect_equal(
      share(transform = "log"), c(A = log1p(90), B = log1p(9), D = 0) /
        (log1p(90) + log1p(9))
    )
    expect_equal(share(uniform_share = 1), c(A = 1, B = 1, D = 1) / 4)
    expect_equal(share(weight_col = "clicks"), c(A = 1, B = 1, D = 0) / 2)
    expect_equal(share(inject_unmatched = TRUE), c(A = 90, B = 9, D = 0) / 100)
    expect_message(rr_score(), "TIPR prior aligned")
    expect_no_message(rr_score(prior_rules = quiet()))
  })

  it("stops on a rule that has no prior to work on", {
    for (rule in list(
      list(transform = "log"), list(uniform_share = 0),
      list(inject_unmatched = TRUE), list(weight_col = "weight")
    )) {
      expect_error(
        pagerank(rr_edges, prior_rules = do.call(prior_rules, rule)),
        sprintf("`%s` in `prior_rules` needs `prior_df`.", names(rule)),
        fixed = TRUE
      )
    }
    # These two also mean something without one, and a preset fits any crawl.
    plain <- pagerank(rr_edges)$pagerank
    for (args in list(
      list(prior_rules = prior_rules(exclude_waste = FALSE, verbose = FALSE)),
      list(preset = list(prior_rules = prior_rules(transform = "log")))
    )) {
      res <- do.call(pagerank, c(list(rr_edges), args))
      expect_identical(res$pagerank, plain)
    }
  })

  it("names the columns when the one for the weights is missing", {
    expect_error(
      rr_score(prior_rules = prior_rules(weight_col = "links")),
      paste0(
        "`prior_df` has no column `links` for the weights. It has `url`, ",
        "`weight`, `clicks`. Name yours in ",
        "`prior_rules = prior_rules(weight_col = )`."
      ),
      fixed = TRUE
    )
  })
})

describe("functions that pass prior_rules on", {
  it("compare columns of weights in a grid", {
    columns <- list(
      links = prior_rules(verbose = FALSE),
      clicks = prior_rules(verbose = FALSE, weight_col = "clicks")
    )
    grid <- pagerank_grid(
      rr_edges, auto_grid(prior_rules = columns),
      prior_df = rr_prior, clean_urls = FALSE
    )
    for (name in names(columns)) {
      want <- rr_score(prior_rules = columns[[name]])
      got <- grid[grid$model_id == paste0("prior_rules=", name), ]
      expect_equal(got$pagerank, want$pagerank)
    }
    expect_length(unique(grid$model_id), 2L)
  })

  it("follow them in a sweep", {
    rules <- prior_rules(
      transform = "log", uniform_share = 0.2, verbose = FALSE
    )
    swept <- damping_sensitivity(
      rr_edges, damping = c(0.5, 0.85), clean_urls = FALSE,
      prior_df = rr_prior, prior_rules = rules
    )
    want <- rr_score(prior_rules = rules)
    last <- swept[swept$damping == 0.85, ]
    expect_equal(
      last$score[match(want$node_name, last$url)], want$pagerank
    )
  })

  it("read them before they compare two versions of a site", {
    # Z is in the prior only, so it is a page when the rule adds it.
    change <- function(...) {
      simulate_changes(
        rr_edges, remove_urls = "Z", prior_df = rr_prior, clean_urls = FALSE,
        ...
      )
    }
    quiet <- prior_rules(verbose = FALSE)
    added <- prior_rules(verbose = FALSE, inject_unmatched = TRUE)
    expect_warning(change(prior_rules = quiet), "Z")
    expect_no_warning(change(prior_rules = added))
    expect_no_warning(change(
      prior_rules = quiet,
      preset = list(prior_rules = prior_rules(inject_unmatched = TRUE))
    ))
  })
})

describe("algo, eps and niter", {
  it("are arguments of pagerank(), so a preset can set them", {
    solver <- function(...) {
      set.seed(1)
      suppressMessages(attr(rr_score(...), "convergence")$algo)
    }
    expect_identical(solver(), "prpack")
    expect_identical(solver(algo = "arpack"), "arpack")
    expect_identical(solver(preset = list(algo = "arpack")), "arpack")
    expect_identical(
      solver(preset = list(algo = "arpack"), algo = "prpack"), "prpack"
    )
    expect_error(rr_score(algo = "jacobi"), "should be one of")
  })
})
