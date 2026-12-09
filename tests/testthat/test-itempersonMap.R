test_that("returns a two-panel grid for dichotomous and polytomous models", {
  for (name in c("2PL", "graded")) {
    # Bars outside theta_range are dropped with a warning; that is expected.
    p <- suppressWarnings(itempersonMap(test_model(name)))
    expect_s3_class(p, "ggplot")
    expect_renders(p)
  }
})

test_that("arguments are passed to the panels", {
  m <- test_model("graded")
  expect_renders(itempersonMap(m, density = TRUE, size = 1, shape = 16,
                               theme = ggplot2::theme_classic(),
                               theta_range = c(-3, 3), title = "Map",
                               colors = c(b1 = "red", b2 = "green", b3 = "blue")))
  expect_renders(itempersonMap(test_model("2PL"), color = "blue"))
})

test_that("both panels share the widened theta range", {
  # The lowest graded threshold of "Comfort" lies at about -4.67, so the item
  # panel needs -5 to 4. The person panel must get the same axis; before the
  # fix it kept -4 to 4 and the two panels were misaligned. Observed on the
  # drawn plot: the theta axes of both panels carry the same tick labels as
  # a plot whose range is -5 to 4.
  m <- test_model("graded")
  axes <- theta_axis_labels(suppressWarnings(itempersonMap(m)))
  expected <- theta_axis_labels(scaleCharPlot(m, theta_range = c(-5, 4)))[[1]]
  expect_length(axes, 2)
  expect_equal(axes[[1]], expected)
  expect_equal(axes[[2]], expected)
  # The comparison can tell the ranges apart.
  expect_false(identical(
    expected, theta_axis_labels(scaleCharPlot(m, theta_range = c(-4, 4)))[[1]]
  ))
})

test_that("a theta_range set by the user is used by both panels", {
  m <- test_model("2PL")
  axes <- theta_axis_labels(suppressWarnings(itempersonMap(m, theta_range = c(-3, 1))))
  expected <- theta_axis_labels(scaleCharPlot(m, theta_range = c(-3, 1)))[[1]]
  expect_equal(axes, list(expected, expected))
})

test_that("the title is shown on the map", {
  p <- suppressWarnings(itempersonMap(test_model("2PL"), title = "My map"))
  grobs <- lapply(p$layers, function(l) l$geom_params$grob)
  titles <- unlist(lapply(grobs, function(g) {
    title <- g$grobs[[which(g$layout$name == "title")]]
    title$children[[1]]$label
  }))
  expect_true("My map" %in% titles)
})
