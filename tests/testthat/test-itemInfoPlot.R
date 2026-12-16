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

# Ridges ------------------------------------------------------------------------

# The drawn data of the layer with the given geom.
drawn_layer <- function(p, geom) {
  ggplot2::layer_data(p, which(vapply(p$layers, function(layer) {
    inherits(layer$geom, geom)
  }, logical(1))))
}
row_labels <- function(p) p$scales$get_scales("y")$labels

test_that("ridges have one row per item, sorted by location", {
  # known_dich (see helper-models.R): b = -1, 0, 1.5, 0.5. Lowest row first.
  p <- itemInfoPlot(test_model("known_dich"), ridges = TRUE)
  expect_equal(row_labels(p), c("easy", "mid", "guess", "hard"))
  points <- drawn_layer(p, "GeomPoint")
  expect_equal(points$x[order(points$y)], c(-1, 0, .5, 1.5), tolerance = 1e-8)
  # `items` selects, the order stays that of the locations.
  expect_equal(row_labels(itemInfoPlot(test_model("known_dich"), ridges = TRUE,
                                       items = c("hard", "easy"))),
               c("easy", "hard"))
})

test_that("ridges stand on their row, with heights on a common scale", {
  # Information at the location by hand (see test-helpers.R): mid 1, easy .25,
  # hard .0625, so the ridges are 4 and 16 times as high for mid.
  p <- itemInfoPlot(test_model("known_dich"), ridges = TRUE)
  ribbon <- drawn_layer(p, "GeomRibbon")
  height <- function(row, theta) {
    x <- ribbon[ribbon$ymin == row & at_theta(ribbon$x, theta), ]
    x$ymax - x$ymin
  }
  expect_equal(height(2, 0) / height(1, -1), 4, tolerance = 1e-6)
  expect_equal(height(2, 0) / height(4, 1.5), 16, tolerance = 1e-6)
  # The highest ridge stays below the next row.
  expect_lt(max(ribbon$ymax - ribbon$ymin), 1)
  # The line follows the upper edge.
  expect_equal(drawn_layer(p, "GeomLine")$y, ribbon$ymax)
})

test_that("discriminations are printed next to their row", {
  # a = 1, 2, 0.5, 1.5 for easy, mid, hard, guess.
  text <- drawn_layer(itemInfoPlot(test_model("known_dich"), ridges = TRUE), "GeomText")
  expect_equal(text$label[order(text$y)],
               c("a = 1.00", "a = 2.00", "a = 1.50", "a = 0.50"))
  expect_equal(unique(text$colour), ggmirt_colors$ink2)
})

test_that("items with a negative discrimination stand out", {
  # b = -d / a: pos 0, neg 1 (a = -1, d = 1), so "neg" is in the upper row.
  data <- expand.grid(pos = 0:1, neg = 0:1, x = 0:1)
  m <- fixed_model(data, "2PL", list(pos = list(a1 = 1, d = 0),
                                     neg = list(a1 = -1, d = 1),
                                     x = list(a1 = 1, d = 2)))
  p <- itemInfoPlot(m, ridges = TRUE, items = c("pos", "neg"))
  ribbon <- drawn_layer(p, "GeomRibbon")
  expect_equal(unique(ribbon$fill[ribbon$ymin == 1]), ggmirt_colors$fill)
  expect_equal(unique(ribbon$fill[ribbon$ymin == 2]), ggmirt_colors$neutral)
  text <- drawn_layer(p, "GeomText")
  expect_equal(text$colour[text$label == "a = -1.00"], ggmirt_colors$critical)
})

test_that("the axis of ridges covers the locations up to 6", {
  # known_extreme (see helper-models.R): low -20, -7.3, 5; mid -3; high 13.2.
  p <- itemInfoPlot(test_model("known_extreme"), ridges = TRUE)
  expect_equal(range(p$data$theta), c(-6, 6))
  expect_equal(sort(drawn_layer(p, "GeomPoint")$x), c(-6, -6, -3, 5, 6),
               tolerance = 1e-8)
  labels <- find_layer_n(p, "GeomText", 1)$data
  expect_setequal(labels$label, c("13.2 >", "< -20.0, -7.3"))
  expect_equal(row_labels(p)[labels$row], as.character(labels$item))
  # known_dich fits the default range, and a narrower one is widened.
  m <- test_model("known_dich")
  expect_equal(range(itemInfoPlot(m, ridges = TRUE)$data$theta), c(-4, 4))
  expect_equal(range(itemInfoPlot(m, ridges = TRUE, theta_range = c(-1, 1))$data$theta),
               c(-1, 2))
})

test_that("items without locations are sorted by the peak of their curve", {
  p <- itemInfoPlot(test_model("nominal"), ridges = TRUE)
  expect_null(find_layer(p, "GeomPoint"))
  expect_null(find_layer(p, "GeomText"))
  peak <- vapply(row_labels(p), function(item) {
    x <- p$data[p$data$item == item, ]
    x$theta[which.max(x$info)]
  }, numeric(1))
  expect_length(peak, 4)
  expect_false(is.unsorted(peak))
  # Nominal and graded items in one test: only the latter have triangles.
  m <- fit_quiet(mirt::Science, 1, itemtype = c("nominal", rep("graded", 3)))
  p <- itemInfoPlot(m, ridges = TRUE)
  expect_length(row_labels(p), 4)
  expect_equal(nrow(drawn_layer(p, "GeomPoint")), 3 * 3)
})

test_that("ridges show groups in separate panels with their own values", {
  # known_groups: cross a = 2 in R, 0.5 in F; shift b = 0 in R, 1 in F.
  p <- itemInfoPlot(test_model("known_groups"), ridges = TRUE)
  text <- drawn_layer(p, "GeomText")
  cross <- match("cross", row_labels(p))
  shift <- match("shift", row_labels(p))
  expect_equal(text$label[floor(text$y) == cross][order(text$PANEL[floor(text$y) == cross])],
               c("a = 2.00", "a = 0.50"))
  points <- drawn_layer(p, "GeomPoint")
  points <- points[points$y == shift, ]
  expect_equal(points$x[order(points$PANEL)], c(0, 1), tolerance = 1e-8)
})

test_that("ridges cannot be combined with facets or intervals", {
  m <- test_model("2PL_se")
  expect_error(itemInfoPlot(m, ridges = TRUE, facet = TRUE), "cannot be combined")
  expect_error(itemInfoPlot(m, ridges = TRUE, ci = TRUE), "cannot be combined")
  expect_error(itemInfoPlot(m, ridges = "yes"), "`ridges` must be")
  expect_error(itemInfoPlot(m, ridges = TRUE, theta_range = 1), "theta_range")
  expect_equal(itemInfoPlot(m, ridges = TRUE, title = "T")$labels$title, "T")
})

test_that("polytomous items are sorted by the mean of their thresholds", {
  # wide: a = 1, b = -d = -2, 0, 3.5, mean 0.5. single: b = 0. Sorted by the mean,
  # "wide" is on top; by its lowest threshold, it would be at the bottom.
  data <- data.frame(wide = rep(1:4, 2), single = rep(0:1, each = 4),
                     other = rep(0:1, 4))
  m <- fixed_model(data, c("graded", "2PL", "2PL"),
                   list(wide = list(a1 = 1, d1 = 2, d2 = 0, d3 = -3.5),
                        single = list(a1 = 1, d = 0), other = list(a1 = 1, d = 3)))
  expect_equal(row_labels(itemInfoPlot(m, ridges = TRUE)),
               c("other", "single", "wide"))
})

test_that("edge labels are in the row of their item, whatever the item order", {
  # known_extreme: from bottom to top low, mid, high.
  p <- itemInfoPlot(test_model("known_extreme"), ridges = TRUE,
                    items = c("high", "mid", "low"))
  # The first text layer; the second one holds the discriminations.
  is_text <- vapply(p$layers, function(l) inherits(l$geom, "GeomText"), logical(1))
  text <- ggplot2::layer_data(p, which(is_text)[1])
  expect_equal(floor(text$y[text$label == "13.2 >"]), 3)
  expect_equal(floor(text$y[text$label == "< -20.0, -7.3"]), 1)
})

test_that("every group has its own panel of ridges", {
  p <- itemInfoPlot(test_model("known_groups"), ridges = TRUE)
  layout <- ggplot2::ggplot_build(p)$layout$layout
  expect_equal(as.character(layout$group), c("R", "F"))
})
