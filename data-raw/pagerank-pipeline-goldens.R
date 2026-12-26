# Golden outputs for tests/testthat/test-pagerank-pipeline.R (PAGE-yicxwcaq).
#
# Runs every case in tests/testthat/fixtures/pagerank-pipeline-cases.R against
# the package at <root> and prints one serialize() digest per case, so two
# revisions can be compared byte for byte on one machine. With --write it also
# writes the outputs to tests/testthat/fixtures/pagerank-pipeline-goldens.rds,
# which the test compares with expect_identical() on everything but the
# doubles and expect_equal(tolerance = 1e-12) on those.
#
# Not run by the tests. Write the goldens only from a revision whose
# behavior is the reference: they were written from main at 46faf98, and
# rewritten where a ticket changed a case on purpose: #50 (pr_weighted, the
# duplicate_edge_policy default, pr_dup_count_weighted for the removed
# "aggregate" case) and #51 (a `...` name nothing takes is an error:
# pr_dots_bad, cp_reserved_dot and the *_dot_stage_formal* cases) and #53 (a
# message on pages without a starting share: trustrank, topic_feeder) and #63
# (the counts of the transition audit in ten cases with noindex, blocked or
# dead pages, nofollow links or leaked folds) and #73 (pr_damping_1 and
# cp_damping_1 are errors, and `algo` has a new default) and #81 (a site that
# is all noindex starts on its pages, and the masses of the audit don't depend
# on `vids`).
#
# Usage:
#   Rscript --vanilla data-raw/pagerank-pipeline-goldens.R <root> [--write]

args <- commandArgs(trailingOnly = TRUE)
root <- if (length(args) > 0 && !startsWith(args[[1]], "--")) {
  normalizePath(args[[1]])
} else {
  normalizePath(".")
}
write_goldens <- "--write" %in% args

pkgload::load_all(root, quiet = TRUE, export_all = TRUE)
fixtures <- file.path(root, "tests", "testthat", "fixtures")
source(file.path(fixtures, "pagerank-pipeline-cases.R"), local = TRUE)

outputs <- lapply(pp_cases(), pp_capture)
outputs$formals_compute_pagerank <- formals(compute_pagerank)

digest_of <- function(x) {
  path <- tempfile(fileext = ".bin")
  on.exit(unlink(path))
  writeBin(serialize(x, NULL, version = 3), path)
  unname(tools::md5sum(path))
}

digests <- vapply(outputs, digest_of, character(1))
cat(sprintf("%s %s", digests, names(digests)), sep = "\n")
cat(sprintf("%s ALL", digest_of(outputs)), sep = "\n")

if (write_goldens) {
  target <- file.path(fixtures, "pagerank-pipeline-goldens.rds")
  saveRDS(outputs, target, version = 3, compress = "xz")
  cat("wrote", target, "\n")
}
