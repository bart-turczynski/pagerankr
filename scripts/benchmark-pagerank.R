#!/usr/bin/env Rscript
# PageRank baseline benchmark (design/performance.md, "First baseline").
#
# Usage, from the repository root, in a fresh process:
#   Rscript --vanilla scripts/benchmark-pagerank.R [root] [--runs N]
#   Rscript --vanilla scripts/benchmark-pagerank.R --memory N shape path mode
#     [root] (see design/performance.md for the two separate memory runs)
#
# Loads the checkout at `root` (default ".") with pkgload, builds the seeded
# 5,000-URL / 50,000-edge input, and reports:
#   - environment: R, igraph, rurl, pagerankr and git revision, machine,
#     thread settings, seed and machine load (uptime);
#   - end-to-end elapsed time of the five-damping pagerank_grid() run: one
#     warm-up, then the median and range of `--runs` (default 5) timed runs;
#   - a stage split of one compute_pagerank() call on the prepared edge list
#     (input build, igraph solve, diagnostics, assembly), median of the runs;
#   - bytes allocated during one grid run (Rprofmem, when available);
#   - peak resident memory of separate fresh processes (package load only,
#     and package load plus one grid run), via /usr/bin/time.
# Timings are informational: they depend on machine load. Raw profiling
# output stays in tempdir() and out of git; record aggregates in notes/.

args <- commandArgs(trailingOnly = TRUE)
memory <- NULL
if ("--memory" %in% args) {
  stopifnot(args[1] == "--memory", length(args) %in% 5:6,
            args[2] %in% c("100000", "1000000"),
            args[3] %in% c("uniform", "skew"),
            args[4] %in% c("single", "grid", "sensitivity", "isolates"),
            args[5] %in% c("alloc", "peak"))
  memory <- args[2:5]
  args <- args[-(1:5)]
}
child <- "--child" %in% args
runs <- 5L
runs_at <- which(args == "--runs")
if (length(runs_at) > 0) {
  runs <- as.integer(args[runs_at[1] + 1L])
  args <- args[-c(runs_at[1], runs_at[1] + 1L)]
}
stopifnot(!is.na(runs), runs >= 5L || child)
positional <- args[!startsWith(args, "--")]
root <- if (length(positional) > 0) positional[1] else "."
root <- normalizePath(root, mustWork = TRUE)

seed <- 42L
bench_input <- function(n = 50000L, shape = "uniform") {
  set.seed(seed)
  urls <- paste0("https://example.org/", seq_len(n / 10))
  if (shape == "skew") {
    size <- n * 0.75
    edges <- data.frame(
      from = sample(urls[seq_len(n * 0.09)], size, replace = TRUE),
      to = sample(urls, size, replace = TRUE, prob = seq_along(urls)^(-0.85))
    )
    return(rbind(edges, edges[seq_len(n / 4), ]))
  }
  data.frame(
    from = sample(urls, n, replace = TRUE),
    to = sample(urls, n, replace = TRUE)
  )
}
alphas <- c(0.7, 0.8, 0.85, 0.9, 0.95)
bench_grid <- stats::setNames(
  lapply(alphas, function(d) list(damping = d)),
  letters[1:5]
)
run_grid <- function(edges) {
  pagerankr::pagerank_grid(edges, bench_grid,
    clean_edge_urls = FALSE,
    self_loops = "drop", duplicate_edge_policy = "collapse"
  )
}

suppressMessages(pkgload::load_all(root, quiet = TRUE, export_all = FALSE))

# One integrated workload per process. Keep profiling out of RSS runs.
profile_alloc <- function(run) {
  stopifnot(capabilities("profmem"))
  invisible(run())
  path <- tempfile()
  on.exit(unlink(path))
  utils::Rprofmem(path, threshold = 65536)
  tryCatch(invisible(run()), finally = utils::Rprofmem(NULL))
  lines <- readLines(path)
  bytes <- suppressWarnings(as.numeric(sub(" .*", "", lines)))
  helper <- grepl(".effective_pagerank_weights", lines, fixed = TRUE)
  cat("large R bytes", sum(bytes, na.rm = TRUE),
      "including weight lookup and fallback", sum(bytes[helper], na.rm = TRUE),
      "\n")
}
if (!is.null(memory)) {
  edges <- bench_input(as.integer(memory[1]), memory[2])
  if (memory[3] == "isolates") {
    # Keep the input size fixed. Only partial rows mention these URLs.
    rows <- seq_len(nrow(edges) / 100)
    edges$from[rows] <- paste0("https://example.org/isolated/", rows)
    edges$to[rows] <- NA_character_
  }
  run <- switch(memory[3],
    single = function() pagerankr::pagerank(edges, clean_edge_urls = FALSE,
      self_loops = "drop", duplicate_edge_policy = "collapse"),
    isolates = function() pagerankr::pagerank(edges, clean_edge_urls = FALSE,
      self_loops = "drop", duplicate_edge_policy = "collapse",
      drop_isolates_flag = FALSE),
    grid = function() run_grid(edges),
    sensitivity = function() pagerankr::damping_sensitivity(edges, alphas,
      clean_edge_urls = FALSE, self_loops = "drop",
      duplicate_edge_policy = "collapse")
  )
  cat(memory, "\n")
  if (memory[4] == "alloc") profile_alloc(run) else invisible(run())
  quit(save = "no", status = 0)
}

# Child mode: one fresh process for the peak-RSS measurement.
if (child) {
  if ("--grid" %in% args) invisible(run_grid(bench_input()))
  quit(save = "no", status = 0)
}

elapsed <- function(expr) {
  unname(system.time(expr, gcFirst = TRUE)[["elapsed"]])
}
fmt_s <- function(x) formatC(x, format = "f", digits = 3)
summarise_times <- function(x) {
  sprintf(
    "median %s s, range %s-%s s (n = %d)",
    fmt_s(stats::median(x)), fmt_s(min(x)), fmt_s(max(x)), length(x)
  )
}
shell_out <- function(cmd, args) {
  out <- tryCatch(
    suppressWarnings(system2(cmd, args, stdout = TRUE, stderr = TRUE)),
    error = function(e) NA_character_
  )
  paste(out, collapse = " ")
}

edges <- bench_input()

# --- Environment -----------------------------------------------------------
info <- Sys.info()
cpu <- if (info[["sysname"]] == "Darwin") {
  shell_out("sysctl", c("-n", "machdep.cpu.brand_string"))
} else {
  NA_character_
}
env_lines <- c(
  paste("R:", R.version.string),
  paste("igraph:", as.character(utils::packageVersion("igraph"))),
  paste("rurl:", tryCatch(
    as.character(utils::packageVersion("rurl")),
    error = function(e) "not installed"
  )),
  paste("pagerankr:", as.character(utils::packageVersion("pagerankr"))),
  paste("git revision:", shell_out("git", c("-C", root, "rev-parse",
    "--short", "HEAD"
  ))),
  paste("machine:", info[["sysname"]], info[["release"]], info[["machine"]]),
  paste("cpu:", cpu, "| cores:", parallel::detectCores()),
  paste("BLAS:", extSoftVersion()[["BLAS"]]),
  paste(
    "threads: OMP_NUM_THREADS =", Sys.getenv("OMP_NUM_THREADS", "(unset)"),
    "| OPENBLAS_NUM_THREADS =",
    Sys.getenv("OPENBLAS_NUM_THREADS", "(unset)")
  ),
  paste("seed:", seed, "| runs:", runs),
  paste("load before:", shell_out("uptime", character(0)))
)

# --- End-to-end grid -------------------------------------------------------
warm <- elapsed(run_grid(edges))
grid_times <- vapply(seq_len(runs), function(i) elapsed(run_grid(edges)),
  numeric(1)
)

# --- Stage split of one compute_pagerank() call ----------------------------
ns <- asNamespace("pagerankr")
prepared <- unique(edges[edges$from != edges$to, , drop = FALSE])
stage_once <- function() {
  t <- numeric(4)
  t[1] <- elapsed(g <- ns$.build_pagerank_input(
    prepared, NULL, "node_name", "from", "to", NULL, NULL,
    sqrt(.Machine$double.eps), "none", FALSE
  ))
  t[2] <- elapsed(out <- ns$.run_page_rank(g, "prpack", 0.85, NULL,
    NULL, NULL
  ))
  t[3] <- elapsed(conv <- ns$.build_convergence_attr(
    g, out$vector, "prpack", 0.85, NULL, NULL, NULL, out$options
  ))
  t[4] <- elapsed(df <- ns$.format_pagerank_output(
    out, "node_name", "pagerank", NULL, g
  ))
  stopifnot(isTRUE(conv$tol_met), nrow(df) == igraph::vcount(g))
  t
}
invisible(stage_once())
stages <- do.call(rbind, lapply(seq_len(runs), function(i) stage_once()))
stage_names <- c("input build", "igraph solve", "diagnostics", "assembly")

# --- Allocations (Rprofmem) ------------------------------------------------
alloc_line <- "Rprofmem: not available in this R build"
if (capabilities("profmem")) {
  prof_file <- tempfile("rprofmem-", fileext = ".txt")
  utils::Rprofmem(prof_file, threshold = 0)
  invisible(run_grid(edges))
  utils::Rprofmem(NULL)
  prof <- readLines(prof_file)
  big <- suppressWarnings(as.numeric(sub(" ?:.*$", "", prof)))
  pages <- sum(startsWith(prof, "new page"))
  alloc_line <- sprintf(
    "Rprofmem, one grid run: %.1f MB in large vectors, %d small-vector pages",
    sum(big, na.rm = TRUE) / 1e6, pages
  )
  unlink(prof_file)
}

# --- Peak RSS in fresh processes -------------------------------------------
peak_rss <- function(extra) {
  rscript <- file.path(R.home("bin"), "Rscript")
  script <- normalizePath(sys_script(), mustWork = TRUE)
  flag <- if (info[["sysname"]] == "Darwin") "-l" else "-v"
  out <- tryCatch(
    suppressWarnings(system2("/usr/bin/time",
      c(flag, rscript, "--vanilla", shQuote(script), shQuote(root),
        "--child", extra),
      stdout = TRUE, stderr = TRUE
    )),
    error = function(e) character(0)
  )
  hit <- grep("maximum resident set size", out, ignore.case = TRUE,
    value = TRUE
  )
  if (length(hit) == 0) {
    return(NA_real_)
  }
  value <- as.numeric(gsub("[^0-9]", "", hit[1]))
  # macOS reports bytes, GNU time reports kilobytes.
  if (info[["sysname"]] == "Darwin") value / 1e6 else value / 1e3
}
sys_script <- function() {
  file_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  sub("^--file=", "", file_arg[1])
}
rss_load <- peak_rss(character(0))
rss_grid <- peak_rss("--grid")

# --- Report ----------------------------------------------------------------
stage_lines <- vapply(seq_along(stage_names), function(i) {
  sprintf("  %-13s %s", stage_names[i], summarise_times(stages[, i]))
}, character(1))
report <- c(
  "## Environment", env_lines,
  paste("load after:", shell_out("uptime", character(0))),
  "",
  "## pagerank_grid(), five dampings, end to end",
  sprintf("warm-up: %s s", fmt_s(warm)),
  summarise_times(grid_times),
  "",
  sprintf(
    "## compute_pagerank() stages, d = 0.85, %d vertices, %d edges",
    length(unique(c(prepared$from, prepared$to))), nrow(prepared)
  ),
  stage_lines,
  "",
  "## Memory",
  alloc_line,
  sprintf("peak RSS, fresh process, package load only: %.1f MB", rss_load),
  sprintf("peak RSS, fresh process, load + one grid run: %.1f MB", rss_grid)
)
writeLines(report)
