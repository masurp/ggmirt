test_that("dichotomous models show only P(correct), one panel per item", {
  p <- tracePlot(test_model("2PL"))
  expect_true(all(p$data$top))
  expect_equal(as.character(unique(p$data$category)), "1")
  expect_null(p$mapping$colour)
  expect_s3_class(p$facet, "FacetWrap")
})

test_that("dichotomous curves show the probabilities of known parameters", {
  # At its own difficulty a 2PL item is solved with P = .5; the 3PL item
  # "guess" (g = .2) with P = .2 + .8 * .5 = .6 (see helper-models.R).
  d <- tracePlot(test_model("known_dich"))$data
  at_b <- vapply(1:4, function(i) {
    d$prob[d$item == known_dich_pars$item[i] & at_theta(d$theta, known_dich_pars$b[i])]
  }, numeric(1))
  expect_equal(at_b, c(.5, .5, .5, .6), tolerance = 1e-10)
  # Far below its difficulty, the 3PL item approaches its guessing parameter.
  d <- tracePlot(test_model("known_dich"), items = "guess",
                 theta_range = c(-20, -19))$data
  expect_equal(d$prob[1], .2, tolerance = 1e-8)
  # One row per item and theta: only P(correct) is kept. 4 x 801 = 3204.
  expect_equal(nrow(tracePlot(test_model("known_dich"))$data), 3204)
})

test_that("polytomous curves show the probabilities of known parameters", {
  # Category probabilities at theta = 0, derived by hand in test-helpers.R.
  d <- tracePlot(test_model("known_poly"))$data
  zero <- d[at_theta(d$theta, 0), ]
  prob <- function(item, category) {
    zero$prob[zero$item == item & zero$category == category]
  }
  expect_equal(vapply(1:4, function(k) prob("G1", k), numeric(1)),
               c(.1192029, .3807971, .3807971, .1192029), tolerance = 1e-6)
  expect_equal(vapply(1:4, function(k) prob("G2", k), numeric(1)),
               c(.1086960, .2954664, .4871416, .1086960), tolerance = 1e-6)
  # In a mixed model the dichotomous item keeps both of its categories.
  expect_equal(c(prob("B", 0), prob("B", 1)), c(.6224593, .3775407),
               tolerance = 1e-6)
  # (4 + 4 + 2 categories) x 801 grid points.
  expect_equal(nrow(d), 8010)
})

test_that("every curve matches the closed-form category probability", {
  # Closed-form probabilities per item type (helper-reference.R). Categories
  # are matched by their label: an item's lowest response plus 0, 1, 2, ...
  for (name in ordered_models) {
    m <- test_model(name)
    d <- tracePlot(m, theta_range = c(-2, 2))$data
    ref <- ref_model(m, unique(d$theta))$prob
    mins <- mirt::extract.mirt(m, "mins")
    names(mins) <- names(ref)
    shown <- 0
    for (item in names(ref)) {
      for (k in seq_len(ncol(ref[[item]]))) {
        rows <- d$item == item & d$category == mins[[item]] + k - 1
        if (!any(rows)) next   # lower category of an all-dichotomous model
        expect_equal(d$prob[rows], ref[[item]][, k], tolerance = 1e-8,
                     label = paste(name, item, "category", k))
        shown <- shown + sum(rows)
      }
    }
    # Every row of the plot data was compared.
    expect_equal(shown, nrow(d), label = paste("rows compared for", name))
  }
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

test_that("facet = FALSE keeps one line per item and category", {
  # Silent wrongness: without the grouping, the categories of an item would
  # be joined into one zigzag line.
  p <- tracePlot(test_model("known_poly"), facet = FALSE)
  lines <- ggplot2::layer_data(p)
  # 4 + 4 + 2 categories.
  expect_length(unique(lines$group), 10)
  # One color per item.
  expect_length(unique(lines$colour), 3)
})

test_that("legend defaults to shown for categories and for up to eight items", {
  hidden <- function(p) identical(p$guides$guides$colour, "none") ||
    inherits(p$guides$guides$colour, "GuideNone")
  expect_false(hidden(tracePlot(test_model("graded"))))
  expect_true(hidden(tracePlot(test_model("2PL"))))
  expect_false(hidden(tracePlot(test_model("2PL"), facet = FALSE)))
  expect_true(hidden(tracePlot(test_model("many"), facet = FALSE)))
  expect_true(hidden(tracePlot(test_model("graded"), legend = FALSE)))
  expect_true(hidden(tracePlot(test_model("2PL"), facet = FALSE, legend = FALSE)))
})

test_that("the default item legend switches off between eight and nine items", {
  # Boundary of "up to eight items": the "many" model has 14 items.
  hidden <- function(p) identical(p$guides$guides$colour, "none") ||
    inherits(p$guides$guides$colour, "GuideNone")
  m <- test_model("many")
  expect_false(hidden(tracePlot(m, items = 1:8, facet = FALSE)))
  expect_true(hidden(tracePlot(m, items = 1:9, facet = FALSE)))
})

test_that("n.answers is deprecated and ignored", {
  m <- test_model("graded")
  expect_warning(p <- tracePlot(m, n.answers = 7), "deprecated")
  expect_equal(p$data, tracePlot(m)$data)
})

test_that("n.answers does not warn unless it is used", {
  expect_no_warning(tracePlot(test_model("graded")))
})

test_that("invalid items give a clear error", {
  expect_error(tracePlot(test_model("2PL"), items = 6), "between 1 and 5")
  expect_error(tracePlot(test_model("2PL"), items = "nope"), "Unknown item")
})

test_that("the y-axis always spans the full probability range", {
  p <- tracePlot(test_model("2PL"), theta_range = c(0, 1))
  expect_equal(p$scales$get_scales("y")$limits, c(0, 1))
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
