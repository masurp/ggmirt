# Not run on CRAN to keep its check time short (this file fits or scores
# several models). It runs locally and on GitHub Actions.
testthat::skip_on_cran()

test_that("summaryPlot works for models with more than ten items (regression)", {
  expect_renders(summaryPlot(test_model("many")))
})

test_that("summaryPlot works for polytomous models (regression)", {
  expect_renders(summaryPlot(test_model("graded")))
  expect_renders(summaryPlot(test_model("mixed")))
})

test_that("theta_range is accepted and adj_factor is deprecated", {
  expect_renders(summaryPlot(test_model("2PL"), theta_range = c(-3, 3)))
  warnings <- capture_warnings(summaryPlot(test_model("2PL"), adj_factor = 2))
  expect_true(any(grepl("deprecated", warnings)))
  # Regression: the stacked information panels broke the panel alignment.
  expect_false(any(grepl("aligned", warnings)))
})

test_that("a badly estimated item does not stretch the shared axis past +/-6", {
  # The mixed test model has an item with b of about 16.8. Observed on the
  # drawn plot: every theta axis carries the tick labels of a -6 to 6 range.
  m <- test_model("mixed")
  axes <- theta_axis_labels(suppressWarnings(summaryPlot(m)))
  expected <- theta_axis_labels(scaleCharPlot(m, theta_range = c(-6, 6)))[[1]]
  expect_length(axes, 5)
  for (axis in axes) expect_equal(axis, expected)
  expect_false(identical(
    expected, theta_axis_labels(scaleCharPlot(m, theta_range = c(-4, 4)))[[1]]
  ))
})

test_that("all panels share the widened theta range", {
  # The lowest graded threshold lies at about -4.67, so all five theta axes
  # (persons, items, information, expected score, reliability) must span
  # -5 to 4, as a plot with that range does.
  m <- test_model("graded")
  axes <- theta_axis_labels(suppressWarnings(summaryPlot(m)))
  expected <- theta_axis_labels(scaleCharPlot(m, theta_range = c(-5, 4)))[[1]]
  expect_length(axes, 5)
  for (axis in axes) expect_equal(axis, expected)
})

test_that("a theta_range set by the user is used by all panels", {
  m <- test_model("2PL")
  axes <- theta_axis_labels(suppressWarnings(summaryPlot(m, theta_range = c(-3, 1))))
  expected <- theta_axis_labels(scaleCharPlot(m, theta_range = c(-3, 1)))[[1]]
  expect_length(axes, 5)
  for (axis in axes) expect_equal(axis, expected)
})

test_that("adj_factor does not warn unless it is used", {
  warnings <- capture_warnings(summaryPlot(test_model("2PL")))
  expect_false(any(grepl("deprecated", warnings)))
})

test_that("summaryPlot does not drop thresholds", {
  m <- test_model("graded")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  warnings <- character()
  withCallingHandlers(
    print(summaryPlot(m)),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("geom_point", warnings)))
})

test_that("item names move from the axis into the panel above ten items", {
  # Spec: with more than ten items the names on the y-axis would overlap, so
  # they are drawn next to the points instead. Observed on the drawn plot:
  # the names are the tick labels of a left axis for ten items, but not for
  # eleven.
  on_left_axis <- function(n) {
    p <- suppressWarnings(summaryPlot(model_with_items(n)))
    "V1" %in% unlist(axis_labels(p, "l"))
  }
  expect_true(on_left_axis(10))
  expect_false(on_left_axis(11))
})
