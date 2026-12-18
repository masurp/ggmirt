z80 <- 1.281552   # 90% quantile of the normal distribution
z95 <- 1.959964   # 97.5% quantile

test_that("traceData returns the probabilities of a model with known parameters", {
  # known_dich at theta = 0, P(X = 1) = g + (1 - g) logistic(d):
  # easy .7310586, mid .5, hard .3208213, guess .4566570 (see helper-models.R).
  d <- traceData(test_model("known_dich"), theta = 0)
  expect_equal(names(d), c("item", "theta", "category", "prob"))
  expect_equal(nrow(d), 8)
  correct <- d[d$category == "1", ]
  expect_equal(as.character(correct$item), c("easy", "mid", "hard", "guess"))
  expect_equal(correct$prob, c(.7310586, .5, .3208213, .4566570), tolerance = 1e-6)
  expect_equal(d$prob[d$category == "0"], 1 - correct$prob, tolerance = 1e-10)
})

test_that("itemInfoData returns the information at each item's location", {
  # By hand (see test-itemInfoPlot.R): easy .25 at -1, mid 1 at 0.
  d <- itemInfoData(test_model("known_dich"), items = c("mid", "easy"),
                    theta = c(-1, 0))
  expect_equal(names(d), c("item", "theta", "info"))
  expect_equal(levels(d$item), c("mid", "easy"))
  expect_equal(d$info[d$item == "easy" & d$theta == -1], .25, tolerance = 1e-10)
  expect_equal(d$info[d$item == "mid" & d$theta == 0], 1, tolerance = 1e-10)
  expect_equal(nrow(d), 4)
})

test_that("itemScoreData returns the expected score on the scale of the item", {
  # known_poly at theta = 0. G1 is scored 1 to 4 with the probabilities
  # .1192029, .3807971, .3807971, .1192029 (see test-traceCompare.R): by
  # symmetry the expected score is 2.5. B: logistic(-.5) = .3775407.
  d <- itemScoreData(test_model("known_poly"), items = c("G1", "B"), theta = 0)
  expect_equal(names(d), c("item", "theta", "score"))
  expect_equal(d$score, c(2.5, .3775407), tolerance = 1e-6)
})

test_that("testCurveData returns the test-level curves of a known model", {
  # known_flat at theta = 0 (see helper-models.R): information 4, standard
  # error .5, reliability .5, expected score 2.
  m <- test_model("known_flat")
  d <- testCurveData(m, theta = 0)
  expect_equal(names(d), c("curve", "theta", "value"))
  expect_equal(as.character(d$curve), c("info", "se", "reliability", "score"))
  expect_equal(d$value, c(4, .5, .5, 2), tolerance = 1e-8)
  # A selection, in the order asked for.
  d <- testCurveData(m, what = c("se", "info"), theta = 0)
  expect_equal(as.character(d$curve), c("se", "info"))
  expect_equal(d$value, c(.5, 4), tolerance = 1e-8)
  expect_equal(levels(d$curve), c("se", "info"))
})

test_that("itemParData returns the parameters that were put into the model", {
  # known_dich: a = 1, 2, 0.5, 1.5; b = -1, 0, 1.5, 0.5; g = 0, 0, 0, 0.2.
  d <- itemParData(test_model("known_dich"))
  expect_equal(names(d), c("item", "parameter", "value", "fixed"))
  value <- function(parameter) d$value[d$parameter == parameter]
  expect_equal(as.character(d$item[d$parameter == "a"]),
               c("easy", "mid", "hard", "guess"))
  expect_equal(value("a"), c(1, 2, .5, 1.5), tolerance = 1e-8)
  expect_equal(value("b"), c(-1, 0, 1.5, .5), tolerance = 1e-8)
  expect_equal(value("g"), c(0, 0, 0, .2), tolerance = 1e-8)
  expect_true(all(d$fixed))
  # Thresholds of polytomous items: G1 -1, 0, 1 (known_poly).
  d <- itemParData(test_model("known_poly"), items = "G1")
  expect_equal(d$parameter, c("a", "b1", "b2", "b3"))
  expect_equal(d$value, c(2, -1, 0, 1), tolerance = 1e-8)
  # Estimated and fixed parameters are told apart.
  d <- itemParData(test_model("Rasch"), items = 1)
  expect_equal(d$fixed[match(c("a", "b"), d$parameter)], c(TRUE, FALSE))
})

test_that("items are returned in the order asked for", {
  d <- itemParData(test_model("known_dich"), items = c("hard", "easy"))
  expect_equal(as.character(unique(d$item)), c("hard", "easy"))
  expect_equal(d$value[d$parameter == "b"], c(1.5, -1), tolerance = 1e-8)
  expect_equal(levels(traceData(test_model("2PL"), items = c(5, 1), theta = 0)$item),
               c("Item.5", "Item.1"))
})

test_that("multiple-group models add the group, single-group models do not", {
  # known_groups at theta = 0: shift has d = 0 in R and -1 in F, so
  # P = .5 and logistic(-1) = .2689414. cross: a = 2 in R, 0.5 in F.
  m <- test_model("known_groups")
  d <- traceData(m, items = "shift", theta = 0)
  expect_equal(names(d), c("item", "group", "theta", "category", "prob"))
  correct <- d[d$category == "1", ]
  expect_equal(stats::setNames(correct$prob, correct$group),
               c(R = .5, F = .2689414), tolerance = 1e-6)
  d <- itemParData(m, items = "cross")
  expect_equal(d$value[d$parameter == "a"], c(2, .5), tolerance = 1e-8)
  expect_equal(as.character(d$group[d$parameter == "a"]), c("R", "F"))
  expect_equal(names(testCurveData(m, theta = 0))[1:2], c("curve", "group"))
  expect_equal(names(itemInfoData(m, theta = 0))[1:2], c("item", "group"))
  expect_false("group" %in% names(itemScoreData(test_model("2PL"), theta = 0)))
})

test_that("theta_range gives a grid in steps of .01, theta replaces it", {
  m <- test_model("known_flat")
  d <- itemInfoData(m, items = 1, theta_range = c(-1, 1))
  expect_equal(nrow(d), 201)
  expect_equal(range(d$theta), c(-1, 1))
  expect_equal(nrow(itemInfoData(m, items = 1)), 801)
  d <- itemInfoData(m, items = 1, theta_range = c(-1, 1), theta = c(3, 0))
  expect_equal(d$theta, c(3, 0))
  # 2PL with a = 2, b = 0: 4 P (1 - P) with P = logistic(6) at theta = 3.
  expect_equal(d$info, c(4 * ref_logistic(6) * (1 - ref_logistic(6)), 1),
               tolerance = 1e-8)
})

test_that("confidence limits enclose the values and follow ci_level", {
  m <- test_model("2PL_se")
  for (f in list(traceData, itemInfoData, itemScoreData)) {
    d <- f(m, theta = c(-1, 0), ci = TRUE)
    expect_equal(rev(names(d))[1:2], c("upper", "lower"))
    value <- d[[ncol(d) - 2]]
    expect_true(all(d$lower < value & value < d$upper))
    expect_false("lower" %in% names(f(m, theta = 0)))
  }
  d <- testCurveData(m, theta = 0, ci = TRUE)
  expect_true(all(d$lower < d$value & d$value < d$upper))
  d <- itemParData(m, ci = TRUE)
  estimated <- d[!d$fixed, ]
  expect_true(all(estimated$lower < estimated$value & estimated$value < estimated$upper))
  expect_true(all(is.na(d$lower[d$fixed])))

  # The limits of a probability are symmetric on the logit scale, so the half
  # widths at two levels are in the ratio of the normal quantiles.
  half_width <- function(level) {
    d <- traceData(m, items = 1, theta = 0, ci = TRUE, ci_level = level)
    stats::qlogis(d$upper[2]) - stats::qlogis(d$prob[2])
  }
  expect_equal(half_width(.8) / half_width(.95), z80 / z95, tolerance = 1e-5)
})

test_that("the data functions agree with what the plots draw", {
  # Characterization: the same helpers feed both, so this only guards the wiring.
  m <- test_model("graded")
  expect_equal(itemInfoData(m)$info, itemInfoPlot(m)$data$info)
  expect_equal(traceData(m)$prob, tracePlot(m)$data$prob)
})

test_that("the data functions work for every supported model type", {
  for (name in c(ordered_models, no_location_models)) {
    m <- test_model(name)
    d <- traceData(m, theta = c(-1, 1))
    # Probabilities of the categories of an item sum to 1.
    sums <- tapply(d$prob, list(d$item, d$theta), sum)
    expect_equal(as.vector(sums), rep(1, length(sums)), tolerance = 1e-8,
                 label = name)
    expect_equal(nrow(itemInfoData(m, theta = 0)), nlevels(d$item))
    expect_equal(nrow(itemScoreData(m, theta = 0)), nlevels(d$item))
    expect_equal(nrow(testCurveData(m, theta = 0)), 4)
  }
  for (name in ordered_models) {
    expect_gt(nrow(itemParData(test_model(name))), 0)
  }
})

test_that("invalid input gives a clear error", {
  m <- test_model("2PL")
  functions <- list(traceData, itemInfoData, itemScoreData, testCurveData)
  for (f in functions) {
    expect_error(f(m, theta = "a"), "`theta` must be a vector of numbers")
    expect_error(f(m, theta = c(0, NA)), "`theta` must be a vector of numbers")
    expect_error(f(m, theta = numeric()), "`theta` must be a vector of numbers")
    expect_error(f(m, theta_range = c(1, -1)), "theta_range")
    expect_error(f(m, ci = TRUE), "SE = TRUE", fixed = TRUE)
    expect_error(f(test_model("2dim")), "unidimensional")
    expect_error(f(data.frame(x = 1)), "SingleGroupClass")
  }
  expect_error(traceData(m, items = "nope"), "Unknown item name")
  expect_error(itemParData(m, items = 9), "between 1 and 5")
  expect_error(itemParData(m, ci = TRUE), "SE = TRUE", fixed = TRUE)
  expect_error(itemParData(test_model("nominal")), "no item location")
  expect_error(testCurveData(m, what = "information"), "`what` must contain")
  expect_error(testCurveData(m, what = character()), "`what` must contain")
})
