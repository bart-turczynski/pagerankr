lw_edges <- data.frame(
  from = c("A", "A", "B", "C"),
  to = c("B", "C", "A", "A"),
  region = c("content", "nav", "content", "content"),
  box = c("text", "menu", "text", "text"),
  place = c(1, 2, 1, 1),
  votes = c(3, 1, 1, 1)
)
lw_score <- function(...) pagerank(lw_edges, clean_urls = FALSE, ...)

# One value for each setting, valid beside the column it needs.
lw_values <- list(
  placement_col = "region", accepted_placements = "content",
  placement_weights = c(nav = 0.1), container_col = "box",
  boilerplate_threshold = 0.9, min_container_pages = 2,
  boilerplate_weight = 0.2, position_col = "place",
  position_transform = "rank_linear", position_exponent = 2,
  position_floor = 0.2
)

describe("link_weights()", {
  it("keeps only the settings it was given, in a fixed order", {
    settings <- link_weights(
      placement_weights = c(nav = 0.1), placement_col = "region"
    )
    expect_named(settings, c("placement_col", "placement_weights"))
    expect_length(link_weights(), 0L)
    # A setting that is turned off is a choice too, against a preset.
    off <- link_weights(placement_weights = NULL)
    expect_named(off, "placement_weights")
    expect_null(off$placement_weights)
  })

  it("prints as the call that makes it", {
    small <- link_weights(container_col = "box")
    expect_output(
      print(small), "link_weights(container_col = \"box\")", fixed = TRUE
    )
    large <- do.call(link_weights, lw_values)
    shown <- capture.output(print(large))
    expect_length(shown, length(lw_values) + 2L)
    expect_identical(shown[2L], "  placement_col = \"region\",")
    for (settings in list(small, large, link_weights())) {
      printed <- capture.output(print(settings))
      expect_equal(eval(parse(text = printed)), settings)
      expect_equal(eval(parse(text = format(settings))), settings)
    }
  })

  it("takes a short form of the transform, and stops on another", {
    expect_identical(
      link_weights(position_transform = "rank")$position_transform,
      "rank_linear"
    )
    expect_error(
      link_weights(position_transform = "steep"),
      "`position_transform` in `link_weights()` must be one of \"zipf\", ",
      fixed = TRUE
    )
  })

  it("stops on a name it does not know", {
    expect_error(
      link_weights(container = "box", placement_cols = "region"),
      paste(
        "^Unknown argument `placement_cols` in `link_weights\\(\\)`.",
        "Did you mean `placement_col`"
      )
    )
  })
})

describe("the link_weights argument", {
  it("changes nothing when it names nothing", {
    plain <- lw_score()
    expect_identical(lw_score(link_weights = NULL), plain)
    expect_identical(lw_score(link_weights = link_weights()), plain)
    # A region column alone gives no link another weight.
    named <- lw_score(link_weights = link_weights(placement_col = "region"))
    expect_identical(named$pagerank, plain$pagerank)
  })

  it("takes the result of link_weights() only", {
    for (bad in list("content", c(nav = 0.1), list(placement_col = "region"))) {
      expect_error(
        lw_score(link_weights = bad),
        "`link_weights` must be the result of `link_weights()`, such as ",
        fixed = TRUE
      )
    }
  })

  it("stops on a setting without its column", {
    parts <- .link_weight_parts
    expect_setequal(c(names(parts), unlist(parts)), names(lw_values))
    for (column in names(parts)) {
      for (setting in parts[[column]]) {
        expect_error(
          lw_score(link_weights = do.call(link_weights, lw_values[setting])),
          sprintf("`%s` in `link_weights` requires `%s`.", setting, column),
          fixed = TRUE
        )
      }
    }
  })

  it("lets NULL turn a part of a preset off, by its column or weights", {
    plain <- lw_score()$pagerank
    for (off in list(
      link_weights(placement_weights = NULL), link_weights(placement_col = NULL)
    )) {
      off <- lw_score(preset = "content", link_weights = off)
      expect_identical(off$pagerank, plain)
    }
    mine <- list(link_weights = do.call(link_weights, lw_values))
    expect_false(identical(lw_score(preset = mine)$pagerank, plain))
    without <- lw_score(preset = mine, link_weights = link_weights(
      placement_col = NULL, container_col = NULL, position_col = NULL
    ))
    expect_identical(without$pagerank, plain)
    # What the caller typed is not dropped without a word.
    expect_error(
      lw_score(preset = mine, link_weights = link_weights(
        container_col = NULL, boilerplate_weight = 0.3
      )),
      "`boilerplate_weight` in `link_weights` requires `container_col`.",
      fixed = TRUE
    )
  })

  it("is checked again, so an edited object can't slip through", {
    edited <- link_weights(position_col = "place")
    edited$position_alpha <- 3
    expect_error(
      lw_score(link_weights = edited),
      "`position_alpha` in `link_weights()` is now `position_exponent`.",
      fixed = TRUE
    )
    expect_error(lw_score(preset = list(link_weights = edited)), "is now")
  })

  it("names the columns when one is missing", {
    for (column in c("placement_col", "container_col", "position_col")) {
      settings <- if (column == "placement_col") lw_values["placement_weights"]
      settings[[column]] <- "none"
      expect_error(
        lw_score(link_weights = do.call(link_weights, settings)),
        paste0(
          "`", column, "` 'none' not found in `edge_list_df`. ",
          "It has `from`, `to`, `region`, `box`, `place`, `votes`."
        ),
        fixed = TRUE
      )
    }
    expect_error(lw_score(weight_col = "none"), "It has `from`, `to`, `region`")
  })

  it("stops when the links have a column of weights too", {
    makes_weights <- list(
      placement_weights = c("placement_col", "placement_weights"),
      container_col = "container_col", position_col = "position_col"
    )
    for (setting in names(makes_weights)) {
      settings <- do.call(link_weights, lw_values[makes_weights[[setting]]])
      expect_error(
        lw_score(weight_col = "votes", link_weights = settings),
        sprintf(
          "`weight_col` cannot be combined with `%s` in `link_weights`.",
          setting
        ),
        fixed = TRUE
      )
    }
    # Keeping some regions makes no weights.
    kept <- lw_score(
      weight_col = "votes",
      link_weights = link_weights(
        placement_col = "region", accepted_placements = "content"
      )
    )
    expect_setequal(kept$node_name, c("A", "B", "C"))
  })

  it("says when a preset set the weights in the way", {
    settings <- link_weights(placement_col = "region")
    expect_error(
      lw_score(
        preset = "content", weight_col = "votes", link_weights = settings
      ),
      "in `link_weights`. It was set by `preset = \"content\"`.",
      fixed = TRUE
    )
    expect_error(
      lw_score(preset = "content"),
      paste(
        "requires `placement_col`. It was set by `preset = \"content\"`.",
        "A preset can't know your columns: add",
        "`link_weights = link_weights(placement_col = )`."
      ),
      fixed = TRUE
    )
  })

  it("blames no preset for a setting that was passed as an argument", {
    content <- pr_preset("content")
    for (call in list(
      function() do.call(pagerank, c(list(lw_edges), content)),
      function() lw_score(link_weights = content$link_weights),
      function() lw_score(preset = "raw", link_weights = content$link_weights)
    )) {
      expect_error(
        call(),
        "^`placement_weights` in `link_weights` requires `placement_col`.$"
      )
    }
  })

  it("explains several old arguments in one sentence", {
    expect_error(
      lw_score(
        placement_col = "region", placement_weights = c(nav = 0.1),
        clean_edge_urls = FALSE
      ),
      paste0(
        "^`placement_col` and `placement_weights` are now ",
        "`link_weights = link_weights\\(placement_col = , ",
        "placement_weights = \\)`.\n",
        "`clean_edge_urls` is now `clean_urls`, one switch for all tables.$"
      )
    )
    expect_error(
      lw_score(position_col = "place", position_exponent = 2),
      paste(
        "`position_col` and `position_exponent` belong in",
        "`link_weights = link_weights(position_col = , position_exponent = )`."
      ),
      fixed = TRUE
    )
  })
})

describe("functions that pass link_weights on", {
  settings <- link_weights(
    placement_col = "region", placement_weights = c(nav = 0.1)
  )

  it("score with them", {
    want <- lw_score(link_weights = settings)
    grid <- pagerank_grid(
      lw_edges,
      auto_grid(link_weights = list(plain = NULL, nav = settings)),
      clean_urls = FALSE
    )
    expect_setequal(
      unique(grid$model_id), c("link_weights=plain", "link_weights=nav")
    )
    weighted <- grid[grid$model_id == "link_weights=nav", ]
    expect_equal(weighted$pagerank, want$pagerank)

    swept <- damping_sensitivity(
      lw_edges, damping = 0.85, clean_urls = FALSE, link_weights = settings
    )
    expect_equal(
      swept$score[match(want$node_name, swept$url)], want$pagerank
    )
    expect_false(isTRUE(all.equal(want$pagerank, lw_score()$pagerank)))
  })
})
