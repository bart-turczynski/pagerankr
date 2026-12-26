# Tests for TrustRank seed-biased PageRank: seed_prior() + trustrank().

# A site with a trusted core (/, /hub) and an untrusted region (/spam, /sink)
# that is only reachable far from the seeds.
make_trust_site <- function() {
  data.frame(
    from = c("/", "/", "/hub", "/hub", "/good", "/spam", "/spam"),
    to = c("/hub", "/good", "/good", "/deep", "/hub", "/sink", "/good")
  )
}

run_tr <- function(...) suppressMessages(trustrank(...))

# --- seed_prior() helper ---

test_that("seed_prior() builds a uniform-weight prior_df from a vector", {
  prior <- seed_prior(c("/", "/hub"))
  expect_named(prior, c("url", "weight"))
  expect_identical(prior$url, c("/", "/hub"))
  expect_equal(prior$weight, c(1, 1))
})

test_that("seed_prior() honors scalar and per-seed weights", {
  expect_equal(seed_prior(c("a", "b"), seed_weight = 5)$weight, c(5, 5))
  expect_equal(
    seed_prior(c("a", "b"), seed_weight = c(3, 1))$weight,
    c(3, 1)
  )
  expect_error(
    seed_prior(c("a", "b"), seed_weight = c(1, 2, 3)),
    "length 1 or match"
  )
})

test_that("seed_prior() accepts a data frame with custom columns", {
  seeds <- data.frame(
    page = c("/", "/hub"), trust = c(2, 1)
  )
  prior <- seed_prior(
    seeds,
    seed_url_col = "page", seed_weight_col = "trust"
  )
  expect_named(prior, c("url", "weight"))
  expect_equal(prior$weight, c(2, 1))
})

test_that("seed_prior() validates input", {
  expect_error(seed_prior(character(0)), "no usable seed URLs")
  expect_error(seed_prior(c("a", "b"), seed_weight = c(-1, 2)),
    "non-negative"
  )
  expect_error(
    seed_prior(data.frame(x = 1)),
    "must have 'url' and 'weight'"
  )
  expect_error(
    seed_prior(data.frame(url = "a", weight = 1), seed_weight = 1),
    "applies only when"
  )
  expect_error(
    seed_prior(42L),
    "character vector of URLs or a data frame"
  )
})

# --- Acceptance: seeds align/fold to vertices; trust flows from seeds ---

test_that("seed URLs align onto graph vertices and carry teleport weight", {
  edges <- make_trust_site()
  tr <- run_tr(edges, c("/", "/hub"), clean_urls = FALSE)

  expect_true(all(c("/", "/hub") %in% tr$node_name))
  # The prior path attaches a per-vertex teleport weight; seeds carry it.
  expect_true("prior_weight" %in% names(tr))
  seed_pw <- tr$prior_weight[tr$node_name %in% c("/", "/hub")]
  expect_true(all(seed_pw > 0))
  # Untrusted, seed-unreachable pages get no teleport mass.
  expect_equal(tr$prior_weight[tr$node_name == "/spam"], 0)
})

test_that("a non-seed page reachable from seeds receives trust", {
  edges <- make_trust_site()
  tr <- run_tr(edges, c("/", "/hub"), clean_urls = FALSE)

  # /deep is not a seed but is linked directly from the trusted /hub.
  deep <- tr$pagerank[tr$node_name == "/deep"]
  spam <- tr$pagerank[tr$node_name == "/spam"]
  expect_gt(deep, 0)
  # /spam is outside the trusted neighborhood -> less trust than /deep.
  expect_gt(deep, spam)
})

test_that("seed bias lifts the trusted core above uniform PageRank", {
  edges <- make_trust_site()
  uni <- pagerank(edges, clean_urls = FALSE)
  tr <- run_tr(edges, c("/", "/hub"), clean_urls = FALSE)

  hub_uni <- uni$pagerank[uni$node_name == "/hub"]
  hub_tr <- tr$pagerank[tr$node_name == "/hub"]
  expect_gt(hub_tr, hub_uni)
})

test_that("trustrank() equals pagerank() with the equivalent seed prior", {
  edges <- make_trust_site()
  prior <- seed_prior(c("/", "/hub"))
  direct <- suppressMessages(
    pagerank(edges, prior_df = prior, clean_urls = FALSE)
  )
  tr <- run_tr(edges, c("/", "/hub"), clean_urls = FALSE)
  expect_equal(tr$pagerank, direct$pagerank, tolerance = 1e-12)
})

test_that("trusted seeds on redirect sources fold onto their targets", {
  # S only exists as a redirect source; it should fold to T and seed T.
  edges <- data.frame(
    from = c("a", "b", "t"), to = c("t", "t", "a")
  )
  redirects <- data.frame(from = "s", to = "t")
  tr <- run_tr(
    edges, "s",
    redirects_df = redirects,
    clean_urls = FALSE
  )
  expect_false("s" %in% tr$node_name)
  expect_gt(tr$prior_weight[tr$node_name == "t"], 0)
})

test_that("trustrank() rejects caller-supplied prior args", {
  edges <- make_trust_site()
  prior <- seed_prior("/")
  expect_error(
    trustrank(edges, "/", prior_df = prior),
    "Do not pass"
  )
  expect_error(
    trustrank(edges, "/", prior_rules = prior_rules(weight_col = "w")),
    "Name your column in `seed_weight_col`."
  )
  # Also under a short name, and from a preset.
  expect_error(
    trustrank(edges, "/", prior_r = prior_rules(weight_col = "w")),
    "Name your column in `seed_weight_col`."
  )
  expect_error(
    trustrank(
      edges, "/", preset = list(prior_rules = prior_rules(weight_col = "w"))
    ),
    "Name your column in `seed_weight_col`."
  )
  # The refused argument keeps its own advice beside an old name.
  expect_error(
    trustrank(edges, "/", prior_weight_col = "w", prior_alpha = 0.1),
    paste0(
      "^`prior_alpha` is now `prior_rules = prior_rules\\(uniform_share = \\)`",
      ".\nUnknown argument `prior_weight_col`. ",
      "Did you mean `seed_weight_col`\\?$"
    )
  )
})

test_that("uniform_share gives untrusted pages a teleport floor", {
  edges <- make_trust_site()
  tr0 <- run_tr(edges, c("/", "/hub"), clean_urls = FALSE)
  tr_floor <- run_tr(
    edges, c("/", "/hub"),
    prior_rules = prior_rules(uniform_share = 0.2), clean_urls = FALSE
  )
  expect_equal(tr0$prior_weight[tr0$node_name == "/spam"], 0)
  expect_gt(tr_floor$prior_weight[tr_floor$node_name == "/spam"], 0)
})

# --- Explicit-walk oracle (PAGE-sxggigma) ---
#
# The teleport vector p is built by hand from the seeds (fold, sum,
# normalize) and the walk is a base-R power iteration on the dense matrix of
# helper-pagerank-oracle.R, whose dangling rows teleport to p, as pagerank()
# documents. Scores are compared by node name, then order separately.

walk_tol <- 1e-10

walk_scores <- function(nodes, from, to, p, weights = NULL, damping = 0.85) {
  p <- p[nodes] / sum(p)
  trans <- oracle_transition(nodes, from, to, weights, teleport = unname(p))
  x <- rep(1 / length(nodes), length(nodes))
  for (k in seq_len(5000)) {
    nxt <- damping * drop(crossprod(trans, x)) + (1 - damping) * unname(p)
    step <- sum(abs(nxt - x))
    x <- nxt
    if (step < 1e-15) break
  }
  stats::setNames(x, nodes)
}

hand_teleport <- function(nodes, urls, weights) {
  p <- stats::setNames(rep(0, length(nodes)), nodes)
  for (k in seq_along(urls)) p[urls[k]] <- p[urls[k]] + weights[k]
  p / sum(p)
}

named_col <- function(res, col) stats::setNames(res[[col]], res$node_name)

expect_walk <- function(res, col, want) {
  got <- named_col(res, col)
  expect_setequal(names(got), names(want))
  expect_lt(max(abs(got[names(want)] - want)), walk_tol)
}

# Six pages, asymmetric edge weights, a dangling page (/e) and a page with
# no inlinks (/f).
make_walk_site <- function() {
  data.frame(
    from = c("/a", "/a", "/b", "/c", "/c", "/d", "/f"),
    to = c("/b", "/c", "/c", "/a", "/d", "/e", "/a"),
    w = c(3, 1, 2, 5, 1, 4, 2)
  )
}
walk_nodes <- c("/a", "/b", "/c", "/d", "/e", "/f")
graded_seeds <- data.frame(url = c("/a", "/d"), weight = c(3, 1))

test_that("trustrank() matches the explicit walk, graded and weighted", {
  edges <- make_walk_site()
  p <- hand_teleport(walk_nodes, graded_seeds$url, graded_seeds$weight)
  want <- walk_scores(walk_nodes, edges$from, edges$to, p, edges$w)

  tr <- run_tr(edges, graded_seeds, weight_col = "w", clean_urls = FALSE)
  expect_walk(tr, "pagerank", want)
  expect_walk(tr, "prior_weight", p)

  # Output order is pagerank()'s own: the wrapper does not re-sort.
  direct <- suppressMessages(pagerank(
    edges,
    prior_df = seed_prior(graded_seeds), weight_col = "w",
    clean_urls = FALSE
  ))
  expect_identical(tr$node_name, direct$node_name)
  expect_true(attr(tr, "convergence")$tol_met)
})

test_that("trustrank() agrees with igraph::page_rank on a hand-built graph", {
  edges <- make_walk_site()
  p <- hand_teleport(walk_nodes, graded_seeds$url, graded_seeds$weight)
  g <- igraph::graph_from_data_frame(
    edges[, c("from", "to")],
    vertices = data.frame(name = walk_nodes)
  )
  ref <- igraph::page_rank(
    g,
    personalized = unname(p[igraph::V(g)$name]),
    damping = 0.85, weights = edges$w
  )$vector
  tr <- run_tr(edges, graded_seeds, weight_col = "w", clean_urls = FALSE)
  expect_walk(tr, "pagerank", ref)
})

test_that("a perturbed score fails the explicit-walk comparison", {
  edges <- make_walk_site()
  p <- hand_teleport(walk_nodes, graded_seeds$url, graded_seeds$weight)
  want <- walk_scores(walk_nodes, edges$from, edges$to, p, edges$w)
  tr <- run_tr(edges, graded_seeds, weight_col = "w", clean_urls = FALSE)
  bad <- oracle_perturb(named_col(tr, "pagerank"), "/a", "/e")
  expect_gt(max(abs(bad[names(want)] - want)), oracle_perturb_floor)
})

test_that("two seeds folding onto one vertex add their weights", {
  edges <- make_walk_site()
  seeds <- data.frame(url = c("/old", "/a", "/d"), weight = c(2, 1, 1))
  tr <- run_tr(
    edges, seeds,
    redirects_df = data.frame(from = "/old", to = "/a"),
    clean_urls = FALSE
  )
  # By hand: /old folds onto /a, so /a carries 2 + 1 against /d's 1.
  p <- hand_teleport(walk_nodes, c("/a", "/a", "/d"), c(2, 1, 1))
  expect_false("/old" %in% tr$node_name)
  expect_walk(tr, "prior_weight", p)
  expect_walk(tr, "pagerank", walk_scores(walk_nodes, edges$from, edges$to, p))
})

test_that("seeds matching no vertex warn and score as uniform PageRank", {
  edges <- make_walk_site()
  uniform <- stats::setNames(rep(1 / 6, 6), walk_nodes)
  expect_warning(
    tr <- run_tr(edges, c("/zzz", "/yyy"), clean_urls = FALSE),
    "prior gives no page a weight"
  )
  expect_walk(tr, "prior_weight", uniform)
  expect_walk(
    tr, "pagerank",
    walk_scores(walk_nodes, edges$from, edges$to, uniform)
  )
})

test_that("edge and seed row order do not change scores or prior shares", {
  edges <- make_walk_site()
  seeds <- data.frame(url = c("/a", "/d", "/f"), weight = c(3, 1, 2))
  base <- run_tr(edges, seeds, weight_col = "w", clean_urls = FALSE)
  perm <- run_tr(
    edges[c(7, 3, 5, 1, 6, 2, 4), ], seeds[c(3, 1, 2), ],
    weight_col = "w", clean_urls = FALSE
  )
  for (col in c("pagerank", "prior_weight")) {
    got <- named_col(perm, col)
    want <- named_col(base, col)
    expect_setequal(names(got), names(want))
    expect_lt(max(abs(got[names(want)] - want)), 1e-12)
  }
})

test_that("an NA seed weight carries no teleport mass", {
  # Pins today's behavior: seed_prior() keeps the NA weight and
  # align_prior_to_vertices() drops that row, so /a gets no teleport share.
  edges <- make_walk_site()
  seeds <- data.frame(url = c("/a", "/d"), weight = c(NA, 1))
  expect_true(is.na(seed_prior(seeds)$weight[1]))
  tr <- run_tr(edges, seeds, clean_urls = FALSE)
  p <- hand_teleport(walk_nodes, "/d", 1)
  expect_walk(tr, "prior_weight", p)
  expect_walk(tr, "pagerank", walk_scores(walk_nodes, edges$from, edges$to, p))
})

test_that("empty, factor and non-ASCII seeds align by name", {
  edges <- make_walk_site()
  edges$to[edges$to == "/e"] <- "/café"
  nodes <- c(setdiff(walk_nodes, "/e"), "/café")
  p <- hand_teleport(nodes, c("/café", "/a"), c(1, 1))
  want <- walk_scores(nodes, edges$from, edges$to, p)

  chr <- run_tr(edges, c("/café", "", "/a"), clean_urls = FALSE)
  fct <- run_tr(edges, factor(c("/café", "/a")), clean_urls = FALSE)
  for (res in list(chr, fct)) {
    expect_walk(res, "prior_weight", p)
    expect_walk(res, "pagerank", want)
  }
})

describe("a seed table with weights that aren't stored as numbers", {
  edges <- data.frame(from = c("/a", "/b", "/c"), to = c("/b", "/c", "/a"))
  seeds <- function(weight) data.frame(url = c("/a", "/b"), weight = weight)

  it("stops at a filled weight that can't be read, and names it", {
    needed <- "`seeds`: column 'weight' has \"1,200\", which is not a number"
    for (weight in list(c("300", "1,200"), factor(c("300", "1,200")))) {
      table <- seeds(weight)
      expect_error(seed_prior(table), needed, fixed = TRUE)
      expect_error(
        trustrank(edges, table, clean_urls = FALSE), needed,
        fixed = TRUE
      )
      expect_error(
        topic_feeder_pagerank(edges, table, clean_urls = FALSE), needed,
        fixed = TRUE
      )
      expect_error(
        topic_sensitive_pagerank(
          edges, list(shoes = "/c", boots = table), clean_urls = FALSE
        ),
        "Topic 'boots': column 'weight' has \"1,200\"",
        fixed = TRUE
      )
    }
    expect_error(
      seed_prior(
        data.frame(page = "/a", trust = "high"),
        seed_url_col = "page", seed_weight_col = "trust"
      ),
      "column 'trust' has \"high\"",
      fixed = TRUE
    )
  })

  it("reads text, and a factor by its labels", {
    # The codes of this factor are 2 and 1.
    for (weight in list(c("300", "20"), factor(c("300", "20")))) {
      expect_identical(seed_prior(seeds(weight)), seeds(c(300, 20)))
    }
    expect_identical(seed_prior(seeds(c("300", "")))$weight, c(300, NA))
  })
})
