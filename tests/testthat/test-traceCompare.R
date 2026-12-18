# known_dich with other parameters: all items a = 1, d = 0, so P = .5 at theta = 0.
plain_dich <- function() {
  data <- expand.grid(easy = 0:1, mid = 0:1, hard = 0:1, guess = 0:1)
  one <- list(a1 = 1, d = 0)
  fixed_model(data, "2PL", list(easy = one, mid = one, hard = one, guess = one))
}

# The curves at one value of theta, as a matrix of panels by models.
curves_at <- function(p, theta) {
  d <- p$data[at_theta(p$data$theta, theta), ]
  tapply(d$prob, list(as.character(d$panel), as.character(d$model)), unique)
}

test_that("every model has its own curve in the panel of each item", {
  # known_dich at theta = 0 (see helper-models.R), P = g + (1 - g) logistic(d):
  #   easy logistic(1) = .7310586, mid .5, hard logistic(-.75) = .3208213,
  #   guess .2 + .8 * .3208213 = .4566570. plain_dich(): .5 for all items.
  known <- test_model("known_dich")
  plain <- plain_dich()
  p <- traceCompare(known, plain)
  at_zero <- curves_at(p, 0)
  items <- c("easy", "mid", "hard", "guess")
  expect_equal(unname(at_zero[items, "known"]),
               c(.7310586, .5, .3208213, .4566570), tolerance = 1e-6)
  expect_equal(unname(at_zero[items, "plain"]), rep(.5, 4), tolerance = 1e-8)
  # One panel per item, in the order of the first model; 801 points per curve.
  expect_equal(levels(p$data$panel), items)
  expect_equal(nrow(p$data), 2 * 4 * 801)
  # Swapping the models swaps the curves, not only the labels.
  swapped <- curves_at(traceCompare(plain, known), 0)
  expect_equal(swapped["easy", "known"], .7310586, tolerance = 1e-6)
  expect_equal(levels(traceCompare(plain, known)$data$model), c("plain", "known"))
})

test_that("the lines are colored by model", {
  p <- traceCompare(test_model("known_dich"), plain_dich())
  expect_equal(rlang::as_label(p$mapping$colour), "model")
  expect_setequal(unique(ggplot2::layer_data(p)$colour), ggmirt_categorical[1:2])
  expect_renders(p)
})

test_that("polytomous items get one panel per response category", {
  # known_poly, item G1 (graded, a = 2, d = 2, 0, -2), at theta = 0:
  # P(X >= 2) = logistic(2) = .8807971, P(X >= 3) = .5, P(X >= 4) = .1192029,
  # so the categories 1 to 4 have .1192029, .3807971, .3807971, .1192029.
  # B (2PL, d = -.5): logistic(-.5) = .3775407.
  m <- test_model("known_poly")
  p <- traceCompare(m, m, labels = c("one", "two"))
  expect_equal(levels(p$data$panel),
               c(paste0("G1: ", 1:4), paste0("G2: ", 1:4), "B"))
  # The panels are drawn in this order as well.
  layout <- ggplot2::ggplot_build(p)$layout$layout
  expect_equal(as.character(layout$panel), levels(p$data$panel))
  at_zero <- curves_at(p, 0)
  expect_equal(unname(at_zero[paste0("G1: ", 1:4), "one"]),
               c(.1192029, .3807971, .3807971, .1192029), tolerance = 1e-6)
  expect_equal(at_zero[["B", "two"]], .3775407, tolerance = 1e-6)
  expect_renders(p)
})

test_that("items of the same length form the rows of a grid", {
  columns <- function(p) p$facet$params$ncol
  graded <- test_model("graded")
  expect_equal(columns(traceCompare(graded, test_model("gpcm"))), 4)
  # Not for dichotomous items, and not if the items differ in length.
  expect_null(columns(traceCompare(test_model("2PL"), test_model("Rasch"))))
  expect_null(columns(traceCompare(test_model("mixed"), test_model("mixed"))))
})

test_that("items are selected in the first model and found by name in the others", {
  known <- test_model("known_dich")
  # The same items in another order: the curves must not be mixed up.
  data <- expand.grid(guess = 0:1, hard = 0:1, mid = 0:1, easy = 0:1)
  reordered <- fixed_model(
    data, c("3PL", "2PL", "2PL", "2PL"),
    list(easy = list(a1 = 1, d = 1), mid = list(a1 = 2, d = 0),
         hard = list(a1 = .5, d = -.75),
         guess = list(a1 = 1.5, d = -.75, g = .2))
  )
  p <- traceCompare(known, reordered, items = c(3, 1))
  expect_equal(levels(p$data$panel), c("hard", "easy"))
  at_zero <- curves_at(p, 0)
  expect_equal(at_zero[, "known"], at_zero[, "reordered"], tolerance = 1e-8)
  expect_equal(at_zero[["easy", "reordered"]], .7310586, tolerance = 1e-6)
})

test_that("items that a model lacks are named", {
  full <- test_model("2PL")
  short <- fit_quiet(mirt::expand.table(mirt::LSAT7)[, 1:3], 1)
  expect_error(traceCompare(full, short),
               "Not part of the model \"short\": Item.4, Item.5")
  expect_renders(traceCompare(full, short, items = 1:3))
  expect_error(traceCompare(full, short, items = 6), "between 1 and 5")
})

test_that("items with different response categories cannot be compared", {
  # The same item names, once with four categories and once with two.
  data <- mirt::Science
  dichotomized <- as.data.frame(lapply(data, function(x) as.integer(x > 2)))
  expect_error(traceCompare(test_model("graded"), fit_quiet(dichotomized, 1)),
               "different response categories for: Comfort, Work, Future, Benefit")
})

test_that("theta_range and title are passed on", {
  m <- test_model("2PL")
  p <- traceCompare(m, m, theta_range = c(-2, 1), title = "T")
  expect_equal(range(p$data$theta), c(-2, 1))
  expect_equal(p$labels$title, "T")
  expect_error(traceCompare(m, m, theta_range = 1), "theta_range")
})

# Shared with testInfoCompare(): which models, under which labels ----------------

test_that("more than two models can be compared", {
  # I(0): known_flat 4, known_dich 1.5266310 (derived in
  # test-testInfoCompare.R), plain_dich 4 * .25 = 1.
  flat <- test_model("known_flat")
  dich <- test_model("known_dich")
  plain <- plain_dich()
  p <- testInfoCompare(flat, dich, plain)
  d <- p$data[at_theta(p$data$Theta, 0), ]
  expect_equal(stats::setNames(d$value, d$model),
               c(flat = 4, dich = 1.5266310, plain = 1), tolerance = 1e-6)
  expect_equal(length(unique(ggplot2::layer_data(p)$colour)), 3)
  expect_equal(levels(traceCompare(dich, plain, dich)$data$model),
               c("dich 1", "plain", "dich 2"))
})

test_that("models can be labelled by naming them", {
  a <- test_model("2PL")
  b <- test_model("Rasch")
  models <- function(p) levels(p$data$model)
  expect_equal(models(testInfoCompare(a, b, Third = a)), c("a", "b", "Third"))
  expect_equal(models(traceCompare(First = a, "2nd" = b)), c("First", "2nd"))
  expect_equal(models(testInfoCompare(a, b, a, labels = c("x", "y", "z"))),
               c("x", "y", "z"))
  # Models passed by argument name, in reverse order: model1 stays the first.
  flat <- test_model("known_flat")
  dich <- test_model("known_dich")
  p <- testInfoCompare(model2 = dich, model1 = flat)
  expect_equal(models(p), c("flat", "dich"))
  expect_equal(p$data$value[at_theta(p$data$Theta, 0)], c(4, 1.5266310),
               tolerance = 1e-6)
  # Other arguments between the models do not shift the labels.
  expect_equal(models(traceCompare(a, b, theta_range = c(-1, 1), a)),
               c("a 1", "b", "a 2"))
})

test_that("a list of models is labelled by its names", {
  a <- test_model("known_flat")
  b <- test_model("known_dich")
  p <- testInfoCompare(list(Flat = a, b))
  expect_equal(levels(p$data$model), c("Flat", "Model 2"))
  d <- p$data[at_theta(p$data$Theta, 0), ]
  expect_equal(d$value, c(4, 1.5266310), tolerance = 1e-6)
  expect_equal(levels(traceCompare(list(a, a))$data$model), c("Model 1", "Model 2"))
  expect_error(testInfoCompare(list(a, b), b), "either one by one or as a single list")
  expect_error(testInfoCompare(list(a, "x")), "`model1[[2]]` must be a model",
               fixed = TRUE)
})

test_that("the number of models and of labels is checked", {
  m <- test_model("2PL")
  for (f in list(testInfoCompare, traceCompare)) {
    expect_error(f(m), "At least two models")
    expect_error(f(list(m)), "At least two models")
    expect_error(f(m, m, m, labels = c("a", "b")), "`labels` must have length 3.",
                 fixed = TRUE)
    expect_error(do.call(f, rep(list(m), 9)), "At most 8 models")
    expect_renders(do.call(f, rep(list(m), 8)))
  }
})

test_that("arguments that are not models must be named", {
  # Up to ggmirt 0.2.0, the third argument of testInfoCompare() was theta_range.
  m <- test_model("2PL")
  expect_error(testInfoCompare(m, m, c(-2, 2)),
               "All unnamed arguments must be models.*theta_range")
  expect_error(traceCompare(m, m, "Item.1"), "All unnamed arguments must be models")
  expect_error(traceCompare(m, m, test_model("2dim")), "model3")
  expect_error(traceCompare(m, test_model("groups")), "multiple-group")
})

test_that("areas are filled by default for two models only", {
  m <- test_model("2PL")
  filled <- function(p) !is.null(find_layer(p, "GeomArea"))
  expect_true(filled(testInfoCompare(m, m)))
  expect_false(filled(testInfoCompare(m, m, m)))
  p <- testInfoCompare(m, m, m, fill = TRUE)
  expect_true(filled(p))
  expect_setequal(unique(ggplot2::layer_data(p, 1)$fill), ggmirt_categorical[1:3])
})
