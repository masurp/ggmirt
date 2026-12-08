test_that("dichotomous models show only P(correct), one panel per item", {
  p <- tracePlot(test_model("2PL"))
  expect_true(all(p$data$top))
  expect_equal(as.character(unique(p$data$category)), "1")
  expect_null(p$mapping$colour)
  expect_s3_class(p$facet, "FacetWrap")
})

test_that("P(correct) is increasing in theta for 2PL items", {
  d <- tracePlot(test_model("2PL"))$data
  for (item in levels(d$item)) {
    expect_true(all(diff(d$prob[d$item == item]) > 0), label = item)
  }
})

test_that("polytomous models show every response category", {
  p <- tracePlot(test_model("gpcm"))
  expect_equal(levels(droplevels(p$data$category)), c("1", "2", "3", "4"))
  expect_equal(rlang::as_label(p$mapping$colour), "category")
  expect_equal(p$labels$colour, "Response")
})

test_that("mixed models show all categories of all items", {
  d <- tracePlot(test_model("mixed"))$data
  expect_equal(nrow(unique(d[d$item == "Item.1", "category", drop = FALSE])), 2)
  expect_equal(nrow(unique(d[d$item == "Comfort", "category", drop = FALSE])), 4)
})

test_that("items are labelled with their real names, also for subsets", {
  m <- test_model("2PL")
  expect_equal(levels(tracePlot(m)$data$item), paste0("Item.", 1:5))
  expect_equal(levels(tracePlot(m, items = c(4, 2))$data$item),
               c("Item.4", "Item.2"))
  expect_equal(levels(tracePlot(m, items = c("Item.3"))$data$item), "Item.3")
})

test_that("items is respected for graded response models", {
  p <- tracePlot(test_model("graded"), items = c("Work", "Future"))
  expect_equal(levels(p$data$item), c("Work", "Future"))
})

test_that("facet = FALSE draws all items in one panel, colored by item", {
  p <- tracePlot(test_model("graded"), facet = FALSE)
  expect_s3_class(p$facet, "FacetNull")
  expect_equal(rlang::as_label(p$mapping$colour), "item")
  expect_equal(p$labels$colour, "Item")
})

test_that("legend defaults to shown for categories and hidden for items", {
  hidden <- function(p) identical(p$guides$guides$colour, "none") ||
    inherits(p$guides$guides$colour, "GuideNone")
  expect_false(hidden(tracePlot(test_model("graded"))))
  expect_true(hidden(tracePlot(test_model("2PL"), facet = FALSE)))
  expect_true(hidden(tracePlot(test_model("graded"), legend = FALSE)))
  expect_false(hidden(tracePlot(test_model("2PL"), facet = FALSE, legend = TRUE)))
})

test_that("n.answers is deprecated and ignored", {
  m <- test_model("graded")
  expect_warning(p <- tracePlot(m, n.answers = 7), "deprecated")
  expect_equal(p$data, tracePlot(m)$data)
})

test_that("invalid items give a clear error", {
  expect_error(tracePlot(test_model("2PL"), items = 6), "between 1 and 5")
  expect_error(tracePlot(test_model("2PL"), items = "nope"), "Unknown item")
})

test_that("categories are labelled as mirt scores them, also after recoding", {
  # "Comfort" is scored 1-4; remove all 3s so the observed values are 1, 2, 4.
  # mirt recodes the item to 1, 2, 3 and does not keep the original values,
  # so the labels follow mirt's scoring. See the documentation of tracePlot().
  x <- mirt::Science
  x$Comfort[x$Comfort == 3] <- 4
  m <- suppressMessages(fit_quiet(x, 1, itemtype = "graded"))
  p <- tracePlot(m, items = "Comfort")
  expect_equal(levels(droplevels(p$data$category)), c("1", "2", "3"))
})
