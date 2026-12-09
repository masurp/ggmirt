test_that("item information of items with known parameters", {
  # Hand calculation at each item's location (P* = .5), see test-helpers.R:
  # easy .25, mid 1, hard .0625, guess .375.
  d <- itemInfoPlot(test_model("known_dich"))$data
  at_b <- vapply(1:4, function(i) {
    d$info[d$item == known_dich_pars$item[i] & at_theta(d$theta, known_dich_pars$b[i])]
  }, numeric(1))
  expect_equal(at_b, c(.25, 1, .0625, .375), tolerance = 1e-10)
  # A 2PL item is most informative at its difficulty.
  mid <- d[d$item == "mid", ]
  expect_equal(mid$theta[which.max(mid$info)], 0, tolerance = 1e-8)
})

test_that("item information matches the closed-form information", {
  # Closed-form information per item type (helper-reference.R).
  for (name in ordered_models) {
    m <- test_model(name)
    p <- itemInfoPlot(m, theta_range = c(-1, 1))
    ref <- ref_model(m, unique(p$data$theta))$info
    for (item in colnames(ref)) {
      expect_equal(p$data$info[p$data$item == item], ref[, item],
                   tolerance = 1e-8, label = paste(name, item))
    }
  }
})

test_that("a subset keeps each item's own curve", {
  # Silent wrongness: the curve shown under a name must belong to that item,
  # also when items are selected by name and in a different order.
  m <- test_model("graded")
  p <- itemInfoPlot(m, items = c("Future", "Comfort"), theta_range = c(-1, 1))
  ref <- ref_model(m, unique(p$data$theta))$info
  expect_equal(p$data$info[p$data$item == "Future"], ref[, "Future"],
               tolerance = 1e-8)
  expect_equal(p$data$info[p$data$item == "Comfort"], ref[, "Comfort"],
               tolerance = 1e-8)
  # 2 items x 201 grid points.
  expect_equal(nrow(p$data), 402)
})

test_that("items are labelled with their real names, also for subsets", {
  m <- test_model("2PL")
  expect_equal(levels(itemInfoPlot(m)$data$item), paste0("Item.", 1:5))
  expect_equal(levels(itemInfoPlot(m, items = c(5, 1))$data$item),
               c("Item.5", "Item.1"))
  expect_equal(levels(itemInfoPlot(m, items = "Item.2")$data$item), "Item.2")
})

test_that("invalid items give a clear error", {
  m <- test_model("2PL")
  expect_error(itemInfoPlot(m, items = 6), "between 1 and 5")
  expect_error(itemInfoPlot(m, items = "nope"),
               "Unknown item name(s) in `items`: nope.", fixed = TRUE)
})

test_that("facet controls panels and coloring", {
  m <- test_model("2PL")
  p <- itemInfoPlot(m)
  expect_s3_class(p$facet, "FacetNull")
  expect_equal(rlang::as_label(p$mapping$colour), "item")

  p <- itemInfoPlot(m, facet = TRUE)
  expect_s3_class(p$facet, "FacetWrap")
  expect_null(p$mapping$colour)
})

test_that("legend toggles the item legend", {
  hidden <- function(p) identical(p$guides$guides$colour, "none") ||
    inherits(p$guides$guides$colour, "GuideNone")
  # Shown by default while items have distinct colors (up to eight).
  expect_false(hidden(itemInfoPlot(test_model("2PL"))))
  expect_true(hidden(itemInfoPlot(test_model("many"))))
  expect_true(hidden(itemInfoPlot(test_model("2PL"), legend = FALSE)))
  expect_false(hidden(itemInfoPlot(test_model("many"), legend = TRUE)))
})

test_that("the default legend switches off between eight and nine items", {
  # Boundary of "up to eight items": the "many" model has 14 items.
  hidden <- function(p) identical(p$guides$guides$colour, "none") ||
    inherits(p$guides$guides$colour, "GuideNone")
  m <- test_model("many")
  expect_false(hidden(itemInfoPlot(m, items = 1:8)))
  expect_true(hidden(itemInfoPlot(m, items = 1:9)))
})

test_that("up to eight items get distinct colors, more are all grey", {
  p <- itemInfoPlot(test_model("2PL"), legend = TRUE)
  expect_setequal(unique(ggplot2::layer_data(p)$colour), ggmirt_categorical[1:5])

  p <- itemInfoPlot(test_model("many"), legend = TRUE)
  expect_equal(unique(ggplot2::layer_data(p)$colour), ggmirt_colors$many)

  # Boundary: eight items still have eight different colors, nine have one.
  m <- test_model("many")
  expect_length(unique(ggplot2::layer_data(itemInfoPlot(m, items = 1:8))$colour), 8)
  expect_length(unique(ggplot2::layer_data(itemInfoPlot(m, items = 1:9))$colour), 1)
})

test_that("facets draw curves in the accent color", {
  p <- itemInfoPlot(test_model("2PL"), facet = TRUE)
  expect_equal(p$layers[[1]]$aes_params$colour, ggmirt_colors$accent)
  # The accent is the maroon of the package logo.
  expect_equal(p$layers[[1]]$aes_params$colour, "#A3302F")
})
