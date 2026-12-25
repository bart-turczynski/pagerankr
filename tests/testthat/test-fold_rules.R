fr_edges <- data.frame(from = c("A", "B", "C"), to = c("B", "C", "A"))
fr_two <- data.frame(from = c("B", "B"), to = c("C", "D"))

# Every function that takes `fold_rules`, called with both tables if it can.
fr_calls <- list(
  pagerank = function(...) pagerank(fr_edges, fr_two, fr_two, ...),
  hits = function(...) hits(fr_edges, fr_two, fr_two, ...),
  salsa = function(...) salsa(fr_edges, fr_two, fr_two, ...),
  build_fold_map = function(...) build_fold_map(fr_two, fr_two, ...),
  audit_fold = function(...) audit_fold(fr_two, fr_two, ...),
  resolve_folded_urls = function(...) {
    resolve_folded_urls("B", fr_two, fr_two, ...)
  },
  resolve_canonicals = function(...) resolve_canonicals(fr_edges, fr_two, ...),
  resolve_canonical_urls = function(...) {
    resolve_canonical_urls("B", fr_two, ...)
  },
  resolve_redirects = function(...) resolve_redirects(fr_edges, fr_two, ...),
  resolve_redirect_urls = function(...) {
    resolve_redirect_urls("B", fr_two, ...)
  },
  resolve_links = function(...) {
    resolve_links(fr_edges, fr_two, clean_urls = FALSE, ...)
  }
)

describe("fold_rules()", {
  it("keeps only the rules it was given, in a fixed order", {
    rules <- fold_rules(conflicts = "error", duplicates = "last_wins")
    expect_named(rules, c("duplicates", "conflicts"))
    expect_length(fold_rules(), 0L)
    # A caller that passes on an argument it did not get leaves the rule open.
    expect_length(fold_rules(duplicates = NULL), 0L)
  })

  it("prints as the call that makes it", {
    rules <- fold_rules("first_wins", conflicts = "error")
    code <- "fold_rules(duplicates = \"first_wins\", conflicts = \"error\")"
    expect_identical(format(rules), code)
    expect_output(print(rules), code, fixed = TRUE)
    expect_identical(eval(parse(text = format(rules))), rules)
    expect_output(print(fold_rules()), "fold_rules()", fixed = TRUE)
  })

  it("takes a short form of a choice, and stops on anything else", {
    expect_identical(fold_rules(loops = "prune")$loops, "prune_loop")
    for (bad in list("best", c("strict", "first_wins"), 1, NA, "")) {
      expect_error(
        fold_rules(canonical_duplicates = bad),
        "`canonical_duplicates` in `fold_rules()` must be one of \"strict\", ",
        fixed = TRUE
      )
    }
  })

  it("stops on a name it does not know", {
    expect_error(
      fold_rules(loop = "error", loopz = "error"),
      "^Unknown argument `loopz` in `fold_rules\\(\\)`. Did you mean `loops`"
    )
    expect_error(
      fold_rules("strict", "error", "strict", "error", "error", "keep", 7),
      "more values than it has arguments"
    )
  })
})

describe("the rules a call ends up with", {
  resolve <- function(rules) .fill_fold_rules(unclass(.as_fold_rules(rules)))

  it("are those of version 0.1 by default", {
    strict <- list(
      duplicates = "strict", loops = "error", canonical_duplicates = "strict",
      canonical_loops = "error", conflicts = "redirect_wins",
      out_of_scope = "relabel"
    )
    expect_identical(resolve("strict"), strict)
    expect_identical(resolve(fold_rules()), strict)
    for (fn in names(fr_calls)) {
      expect_identical(formals(fn)$fold_rules, "strict", info = fn)
    }
  })

  it("take the first target and skip loops when lenient", {
    lenient <- resolve("lenient")
    expect_identical(lenient, resolve(
      fold_rules(duplicates = "first_wins", loops = "prune_loop")
    ))
    expect_identical(lenient$canonical_duplicates, "first_wins")
    expect_identical(lenient$canonical_loops, "prune_loop")
    expect_identical(lenient$conflicts, "redirect_wins")
    expect_identical(lenient$out_of_scope, "relabel")
  })

  it("use the redirect rules for canonicals, unless those are set", {
    follows <- resolve(fold_rules("last_wins", "break_arrow"))
    expect_identical(follows$canonical_duplicates, "last_wins")
    expect_identical(follows$canonical_loops, "break_arrow")
    apart <- resolve(fold_rules("last_wins", canonical_duplicates = "strict"))
    expect_identical(apart$duplicates, "last_wins")
    expect_identical(apart$canonical_duplicates, "strict")
    expect_identical(
      resolve(fold_rules(canonical_loops = "prune_loop"))$loops, "error"
    )
  })

  it("are checked again, so an edited object can't slip through", {
    rules <- fold_rules(loops = "prune_loop")
    rules$loops <- "prune-loop"
    expect_error(pagerank(fr_edges, fr_two, fold_rules = rules), "one of")

    rules <- fold_rules()
    rules$dupes <- "first_wins"
    expect_error(
      pagerank(fr_edges, fr_two, fold_rules = rules),
      "Unknown argument `dupes` in `fold_rules()`.",
      fixed = TRUE
    )
  })
})

describe("the fold_rules argument", {
  for (fn in names(fr_calls)) {
    it(paste0("takes a word or an object in ", fn, "()"), {
      call <- fr_calls[[fn]]
      if (fn != "audit_fold") {
        expect_error(call(), "maps to multiple distinct targets: C, D")
        expect_error(call(fold_rules = "strict"), "multiple distinct targets")
      }
      expect_identical(
        call(fold_rules = "lenient"),
        call(fold_rules = fold_rules(duplicates = "first_wins"))
      )
      for (bad in list(NULL, "first_wins", list(loops = "error"), TRUE)) {
        expect_error(
          call(fold_rules = bad),
          "`fold_rules` must be \"strict\", \"lenient\" or the result of",
          fixed = TRUE
        )
      }
    })

    it(paste0("explains the old arguments in ", fn, "()"), {
      moved <- .old_args[.old_args$arg == "fold_rules", ]
      for (i in seq_len(nrow(moved))) {
        new <- sprintf("fold_rules = fold_rules(%s = )", moved$setting[i])
        expect_error(
          do.call(fr_calls[[fn]], stats::setNames(list("x"), moved$old[i])),
          sprintf("`%s` is now `%s`.", moved$old[i], new),
          fixed = TRUE
        )
        expect_error(
          do.call(fr_calls[[fn]], stats::setNames(list("x"), moved$setting[i])),
          sprintf("`%s` belongs in `%s`.", moved$setting[i], new),
          fixed = TRUE
        )
        expect_error(
          do.call(fold_rules, stats::setNames(list("x"), moved$old[i])),
          sprintf(
            "`%s` in `fold_rules()` is now `%s`.", moved$old[i],
            moved$setting[i]
          ),
          fixed = TRUE
        )
      }
    })
  }

  it("stops on a rule the function can't use", {
    redirects <- c("resolve_redirects", "resolve_redirect_urls",
      "resolve_links")
    canonicals <- c("resolve_canonicals", "resolve_canonical_urls")
    choices <- lapply(.fold_rule_choices(), `[`, 1L)
    for (fn in setdiff(names(fr_calls), "pagerank")) {
      useless <- c(
        "out_of_scope",
        if (fn %in% c(redirects, canonicals)) "conflicts",
        if (fn %in% redirects) c("canonical_duplicates", "canonical_loops")
      )
      for (rule in useless) {
        expect_error(
          fr_calls[[fn]](fold_rules = do.call(fold_rules, choices[rule])),
          sprintf("`%s` in `fold_rules` has no use in `%s()`.", rule, fn),
          fixed = TRUE
        )
      }
    }
  })

  it("stops on a rule without its table", {
    both <- "`redirects_df` or `canonicals_df`"
    # One row per rule: does it stop without redirects, canonicals, either?
    needs <- list(
      duplicates = c(NA, NA, both), loops = c(NA, NA, both),
      out_of_scope = c(NA, NA, both),
      canonical_duplicates = c(NA, "`canonicals_df`", "`canonicals_df`"),
      canonical_loops = c(NA, "`canonicals_df`", "`canonicals_df`"),
      conflicts = rep("both `redirects_df` and `canonicals_df`", 3L)
    )
    one <- data.frame(from = "B", to = "C")
    tables <- list(list(NULL, one), list(one, NULL), list(NULL, NULL))
    choices <- lapply(.fold_rule_choices(), `[`, 1L)
    for (rule in names(needs)) {
      for (i in seq_along(tables)) {
        call <- function() {
          pagerank(
            fr_edges, tables[[i]][[1L]], tables[[i]][[2L]],
            fold_rules = do.call(fold_rules, choices[rule])
          )
        }
        if (is.na(needs[[rule]][i])) {
          expect_no_error(call())
        } else {
          expect_error(
            call(),
            sprintf("`%s` in `fold_rules` needs %s.", rule, needs[[rule]][i]),
            fixed = TRUE
          )
        }
      }
    }
    # Only the tables the function takes are named.
    expect_error(
      resolve_canonicals(fr_edges, NULL, fold_rules = fold_rules("strict")),
      "`duplicates` in `fold_rules` needs `canonicals_df`.", fixed = TRUE
    )
    # Words and presets fit a crawl without redirects or canonicals.
    expect_no_error(pagerank(fr_edges, fold_rules = "lenient"))
    expect_no_error(pagerank(fr_edges, preset = "raw"))
    # An empty table is a table: the crawl had no redirects.
    expect_no_error(pagerank(
      fr_edges, fr_two[0L, ], fold_rules = fold_rules(loops = "prune_loop")
    ))
  })
})

describe("functions that pass fold_rules on", {
  it("accept rules for the redirects a change brings", {
    rules <- fold_rules(loops = "prune_loop")
    change <- data.frame(from = "B", to = "A")
    expect_no_error(
      simulate_changes(fr_edges, redirect_urls_df = change, fold_rules = rules)
    )
    expect_error(
      simulate_changes(fr_edges, remove_urls = "B", fold_rules = rules),
      "`loops` in `fold_rules` needs `redirects_df` or `canonicals_df`.",
      fixed = TRUE
    )
  })

  it("let a grid model replace the shared rules as a whole", {
    grid <- pagerank_grid(
      fr_edges,
      list(first = list(), last = list(fold_rules = fold_rules("last_wins"))),
      fr_two, fold_rules = "lenient"
    )
    expect_false("D" %in% grid$node_name[grid$model_id == "first"])
    expect_true("D" %in% grid$node_name[grid$model_id == "last"])
  })
})
