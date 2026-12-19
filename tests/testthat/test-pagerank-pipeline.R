# Characterization of pagerank() and compute_pagerank() (PAGE-yicxwcaq).
#
# The goldens were written by data-raw/pagerank-pipeline-goldens.R from main
# at 46faf98, before the preparation and scoring stages were separated. Each
# case must give the same value, error and condition sequence: everything but
# the doubles is compared with expect_identical(), the doubles with a 1e-12
# tolerance, since igraph and BLAS may differ in the last bits between
# platforms. The digests the generator prints compare two revisions exactly.

source(test_path("fixtures", "pagerank-pipeline-cases.R"), local = TRUE)
pp_goldens <- readRDS(test_path("fixtures", "pagerank-pipeline-goldens.rds"))

describe("the exported signatures", {
  it("keeps the formals of pagerank() and compute_pagerank()", {
    expect_identical(formals(pagerank), pp_goldens$formals_pagerank)
    expect_identical(
      formals(compute_pagerank), pp_goldens$formals_compute_pagerank
    )
  })
})

describe("the characterized cases", {
  cases <- pp_cases()

  it("covers every golden case and no other", {
    golden_cases <- setdiff(
      names(pp_goldens),
      c("formals_pagerank", "formals_compute_pagerank")
    )
    expect_named(cases, golden_cases)
  })

  for (case in names(cases)) {
    it(paste("reproduces", case), {
      actual <- pp_capture(cases[[case]])
      golden <- pp_goldens[[case]]
      expect_identical(actual$error, golden$error)
      expect_identical(
        pp_portable_conditions(actual$conditions),
        pp_portable_conditions(golden$conditions)
      )
      expect_identical(pp_skeleton(actual$value), pp_skeleton(golden$value))
      expect_equal(actual$value, golden$value, tolerance = 1e-12)
    })
  }
})

describe("the accounting of a full call", {
  it("reconciles visible and hidden mass to one", {
    for (case in c("pr_waste_show", "pr_waste_vanish", "pr_oos_leak")) {
      pr <- pp_capture(pp_cases()[[case]])$value
      mass <- attr(pr, "transition_audit")$mass
      expect_equal(
        sum(pr$pagerank) + mass$sink + mass$leaked + mass$hidden, 1,
        tolerance = 1e-10
      )
    }
  })

  it("gives the excluded waste class no teleport share", {
    pr <- pp_capture(pp_cases()$pr_waste_show)$value
    kept <- pp_capture(pp_cases()$pr_waste_noindex_keep_teleport)$value
    expect_lt(
      pr$pagerank[pr$node_name == "B"], kept$pagerank[kept$node_name == "B"]
    )
  })
})
