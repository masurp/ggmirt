# check_model ------------------------------------------------------------------

test_that("check_model rejects non-mirt objects and multidimensional models", {
  expect_error(check_model(lm(dist ~ speed, cars)), "SingleGroupClass")
  expect_error(check_model(test_model("2dim")), "unidimensional")
  expect_silent(check_model(test_model("2dim"), unidimensional = FALSE))
})

test_that("check_model errors name the argument, the class and the dimensions", {
  # Spec: the message tells the user what they passed and why it is rejected.
  wrong <- lm(dist ~ speed, cars)
  expect_error(check_model(wrong), "`wrong` must be a model fitted with",
               fixed = TRUE)
  expect_error(check_model(wrong), "not an object of class `lm`", fixed = TRUE)
  # The 2dim test model was fitted with two factors.
  two <- test_model("2dim")
  expect_error(check_model(two), "`two` has 2 latent dimensions", fixed = TRUE)
})

test_that("check_model returns a valid model invisibly", {
  m <- test_model("2PL")
  expect_invisible(check_model(m))
  expect_identical(check_model(m), m)
})

# theta_grid -------------------------------------------------------------------

test_that("theta_grid validates its input", {
  expect_equal(range(theta_grid(c(-2, 2))), c(-2, 2))
  expect_error(theta_grid(c(2, -2)), "increasing")
  expect_error(theta_grid(1), "increasing")
})

test_that("theta_grid steps by .01 from the lower to the upper end", {
  # By hand: -1, -0.99, ..., 1 are the 201 values -100/100, ..., 100/100.
  expect_equal(theta_grid(c(-1, 1)), (-100:100) / 100, tolerance = 1e-12)
  # Default range of all plots: 8 / .01 + 1 = 801 points.
  expect_length(theta_grid(c(-4, 4)), 801)
  expect_equal(theta_grid(c(0, 1), by = .5), c(0, .5, 1))
})

test_that("theta_grid rejects malformed ranges with the theta_range message", {
  msg <- "`theta_range` must be two increasing numbers"
  expect_error(theta_grid(c(1, 1)), msg, fixed = TRUE)         # not increasing
  expect_error(theta_grid(c(-1, 0, 1)), msg, fixed = TRUE)     # three values
  expect_error(theta_grid(c(NA, 1)), msg, fixed = TRUE)
  expect_error(theta_grid(c("-1", "1")), msg, fixed = TRUE)
  expect_error(theta_grid(NULL), msg, fixed = TRUE)
  expect_error(theta_grid(numeric(0)), msg, fixed = TRUE)
})

# widen_theta_range --------------------------------------------------------------

test_that("widen_theta_range widens outward to whole numbers only when needed", {
  expect_equal(widen_theta_range(c(-4, 4), c(-2, 3)), c(-4, 4))
  expect_equal(widen_theta_range(c(-4, 4), c(-4.67, 1)), c(-5, 4))
  expect_equal(widen_theta_range(c(-4, 4), c(-1, 5.2)), c(-4, 6))
  expect_equal(widen_theta_range(c(-2.5, 2.5), c(-2.6, 2.6)), c(-3, 3))
  expect_equal(widen_theta_range(c(-4, 4), numeric(0)), c(-4, 4))
  expect_equal(widen_theta_range(c(-4, 4), c(NA, -5.5, Inf)), c(-6, 4))
})

test_that("widen_theta_range stops at +/-6 but keeps wider user ranges", {
  expect_equal(widen_theta_range(c(-4, 4), c(-1, 13.2)), c(-4, 6))
  expect_equal(widen_theta_range(c(-4, 4), c(-20, 1)), c(-6, 4))
  expect_equal(widen_theta_range(c(-8, 8), c(-20, 13.2)), c(-8, 8))
  expect_equal(widen_theta_range(c(-4, 4), c(-5.5, 5.5), cap = 5), c(-5, 5))
})

test_that("widen_theta_range handles values exactly on a boundary", {
  # A value on the edge of the range is inside it: nothing changes.
  expect_equal(widen_theta_range(c(-4, 4), c(-4, 4)), c(-4, 4))
  # A whole number outside the range becomes the new edge, without a margin.
  expect_equal(widen_theta_range(c(-4, 4), c(-5, 5)), c(-5, 5))
  # Exactly at the cap and just beyond it both end at the cap.
  expect_equal(widen_theta_range(c(-4, 4), c(-6, 6)), c(-6, 6))
  expect_equal(widen_theta_range(c(-4, 4), c(-6.01, 6.01)), c(-6, 6))
  # Only missing values: there is nothing to widen for.
  expect_equal(widen_theta_range(c(-4, 4), c(NA_real_, NA_real_)), c(-4, 4))
})

# resolve_items, item_meta -------------------------------------------------------

test_that("resolve_items accepts indices and names", {
  m <- test_model("graded")
  expect_equal(resolve_items(m, NULL), 1:4)
  expect_equal(resolve_items(m, c(3, 1)), c(3L, 1L))
  expect_equal(resolve_items(m, c("Work", "Comfort")), c(2L, 1L))
  expect_error(resolve_items(m, "Nope"), "Unknown item")
  expect_error(resolve_items(m, 9), "between 1 and 4")
})

test_that("resolve_items checks the boundaries of the index range", {
  # The Science data have four items.
  m <- test_model("graded")
  msg <- "`items` must be whole numbers between 1 and 4."
  expect_equal(resolve_items(m, 1), 1L)
  expect_equal(resolve_items(m, 4), 4L)
  expect_error(resolve_items(m, 0), msg, fixed = TRUE)
  expect_error(resolve_items(m, 5), msg, fixed = TRUE)
  expect_error(resolve_items(m, -1), msg, fixed = TRUE)
  expect_error(resolve_items(m, 1.5), msg, fixed = TRUE)
  # One bad entry is enough.
  expect_error(resolve_items(m, c(1, 2, 7)), msg, fixed = TRUE)
})

test_that("resolve_items names every unknown item and rejects other types", {
  m <- test_model("graded")
  expect_error(resolve_items(m, c("Work", "Nope", "Nada")),
               "Unknown item name(s) in `items`: Nope, Nada.", fixed = TRUE)
  # Item names are case-sensitive.
  expect_error(resolve_items(m, "work"), "Unknown item name(s)", fixed = TRUE)
  expect_error(resolve_items(m, TRUE),
               "`items` must be a numeric or character vector.", fixed = TRUE)
  expect_error(resolve_items(m, list(1)),
               "`items` must be a numeric or character vector.", fixed = TRUE)
})

test_that("item_meta reports names, category counts and lowest response", {
  # known_poly: G1 and G2 are scored 1-4, B is scored 0/1 (see helper-models.R).
  meta <- item_meta(test_model("known_poly"))
  expect_equal(meta$item, c("G1", "G2", "B"))
  expect_equal(unname(meta$K), c(4, 4, 2))
  expect_equal(unname(meta$min), c(1, 1, 0))
})

# trace_data ---------------------------------------------------------------------

test_that("trace probabilities sum to one per item and theta", {
  # Invariant: the categories of an item are exhaustive.
  for (name in c(ordered_models, "nominal")) {
    d <- trace_data(test_model(name), theta_grid(c(-3, 3), by = .5))
    sums <- tapply(d$prob, list(d$item, d$theta), sum)
    expect_equal(as.vector(sums), rep(1, length(sums)), tolerance = 1e-8,
                 label = paste("probability sums for", name))
  }
})

test_that("trace_data labels categories with the observed response values", {
  d <- trace_data(test_model("mixed"), 0)
  expect_equal(as.character(d$category[d$item == "Comfort"]), c("1", "2", "3", "4"))
  expect_equal(as.character(d$category[d$item == "Item.1"]), c("0", "1"))
  expect_true(all(d$dichotomous[d$item == "Item.1"]))
  expect_equal(sum(d$top), 7)
})

test_that("trace_data and info_data keep real item names and requested order", {
  m <- test_model("2PL")
  expect_equal(levels(trace_data(m, 0, items = c(5, 2))$item), c("Item.5", "Item.2"))
  expect_equal(levels(info_data(m, 0, items = c(5, 2))$item), c("Item.5", "Item.2"))
})

test_that("trace_data returns the probabilities of a model with known parameters", {
  # Hand calculation at theta = 0 for known_poly (see helper-models.R).
  # G1 (graded, a = 2, d = 2, 0, -2): P(X >= 2) = 1 / (1 + exp(-2)) = .8807971,
  # P(X >= 3) = .5, P(X >= 4) = 1 / (1 + exp(2)) = .1192029, so the categories
  # have .1192029, .3807971, .3807971, .1192029.
  # B (2PL, a = 1, d = -.5): P(1) = 1 / (1 + exp(.5)) = .3775407.
  d <- trace_data(test_model("known_poly"), 0)
  expect_equal(d$prob[d$item == "G1"],
               c(.1192029, .3807971, .3807971, .1192029), tolerance = 1e-6)
  expect_equal(d$prob[d$item == "B"], c(.6224593, .3775407), tolerance = 1e-6)
  # G2 (gpcm, a = 1, d = 0, 1, 1.5, 0): exp(d) = 1, 2.718282, 4.481689, 1,
  # sum 9.199971, so the categories have .1086960, .2954664, .4871416, .1086960.
  expect_equal(d$prob[d$item == "G2"],
               c(.1086960, .2954664, .4871416, .1086960), tolerance = 1e-6)
})

test_that("trace_data has one row per item, category and theta, correctly paired", {
  m <- test_model("known_poly")
  theta <- c(-1, 0, 1)
  d <- trace_data(m, theta)
  # 3 thetas x (4 + 4 + 2 categories) = 30 rows.
  expect_equal(nrow(d), 30)
  expect_equal(as.vector(table(d$item)), c(12, 12, 6))
  # Silent wrongness: theta and category must not be recycled against each
  # other. B's P(1) rises with theta: logistic(theta - .5) at -1, 0, 1.
  b1 <- d[d$item == "B" & d$category == "1", ]
  expect_equal(b1$theta, theta)
  expect_equal(b1$prob, c(.1824255, .3775407, .6224593), tolerance = 1e-6)
  # Only the highest category of each item is flagged as top.
  expect_equal(as.character(unique(d$category[d$top & d$item == "G1"])), "4")
  expect_equal(as.character(unique(d$category[d$top & d$item == "B"])), "1")
  expect_equal(unique(d$dichotomous[d$item == "B"]), TRUE)
  expect_equal(unique(d$dichotomous[d$item == "G1"]), FALSE)
  # Categories are ordered numerically across items.
  expect_equal(levels(d$category), c("0", "1", "2", "3", "4"))
})

# info_data ----------------------------------------------------------------------

test_that("item information sums to test information", {
  # Invariant (additivity of information under local independence). The
  # package computes item information with iteminfo(); testinfo() is a
  # different mirt entry point.
  for (name in ordered_models) {
    m <- test_model(name)
    theta <- theta_grid(c(-2, 2), by = .5)
    d <- info_data(m, theta)
    expect_equal(as.vector(tapply(d$info, d$theta, sum)),
                 as.vector(mirt::testinfo(m, matrix(theta))),
                 tolerance = 1e-8, label = paste("information for", name))
  }
})

test_that("info_data returns the information of items with known parameters", {
  # Hand calculation at each item's own location, where P* = .5:
  #   easy  (a = 1):            1^2 * .25            = .25
  #   mid   (a = 2):            2^2 * .25            = 1
  #   hard  (a = .5):           .5^2 * .25           = .0625
  #   guess (a = 1.5, g = .2):  P = .2 + .8 * .5 = .6,
  #         a^2 (P - g)^2 (1 - P) / ((1 - g)^2 P) = 2.25 * .16 * .4 / (.64 * .6)
  #                                                = .375
  m <- test_model("known_dich")
  at_b <- vapply(1:4, function(i) {
    info_data(m, known_dich_pars$b[i], items = i)$info
  }, numeric(1))
  expect_equal(at_b, c(.25, 1, .0625, .375), tolerance = 1e-10)

  d <- info_data(m, c(-1, 0, 1))
  expect_equal(nrow(d), 3 * 4)
  expect_equal(d$theta, rep(c(-1, 0, 1), 4))
})

test_that("the general information formula gives the known values", {
  # Same hand calculation as above (.25, 1, .0625, .375 at the items' locations),
  # now with sum_k P_k'^2 / P_k and numerical derivatives.
  m <- test_model("known_dich")
  at_b <- vapply(1:4, function(i) {
    general_information(mirt::extract.item(m, i), known_dich_pars$b[i])
  }, numeric(1))
  expect_equal(at_b, c(.25, 1, .0625, .375), tolerance = 1e-7)

  # Polytomous items against the textbook formulas (Samejima; Muraki).
  theta <- c(-2.5, -1, 0, .4, 3)
  poly <- test_model("known_poly")
  expect_equal(general_information(mirt::extract.item(poly, 1), theta),
               ref_graded(theta, a = 2, d = c(2, 0, -2))$info, tolerance = 1e-7)
  expect_equal(general_information(mirt::extract.item(poly, 2), theta),
               ref_gpcm(theta, a = 1, d = c(0, 1, 1.5, 0))$info, tolerance = 1e-7)
})

test_that("a category that cannot occur adds no information", {
  # Item `low` (graded, a = 1, b = -20, -7.3, 5) at theta = 60: all cumulative
  # probabilities are 1 in floating point, so only the top category can occur
  # and all slopes are 0. The information is 0, not 0 / 0.
  item <- mirt::extract.item(test_model("known_extreme"), 1)
  expect_identical(general_information(item, 60), 0)
})

test_that("item types without a closed form in mirt use the general formula", {
  # mirt::iteminfo() is not called by the package for these item classes, so it
  # serves as the reference here. It differentiates numerically as well.
  theta <- c(-3, -1.2, 0, .7, 2.5)
  for (name in c("grsm", "sequential")) {
    m <- test_model(name)
    for (i in 1:2) {
      item <- mirt::extract.item(m, i)
      expect_equal(item_information(item, theta),
                   as.vector(mirt::iteminfo(item, matrix(theta))),
                   tolerance = 1e-6, label = paste(name, "item", i))
      expect_identical(item_information(item, theta),
                       general_information(item, theta))
    }
  }
  # Common item types keep mirt's closed form.
  dich <- mirt::extract.item(test_model("known_dich"), 2)
  expect_identical(item_information(dich, theta),
                   as.vector(mirt::iteminfo(dich, matrix(theta))))
})

# location_data ------------------------------------------------------------------

test_that("location_data returns thresholds and explains unsupported models", {
  expect_setequal(unique(location_data(test_model("2PL"))$parameter), "b")
  expect_setequal(unique(location_data(test_model("graded"))$parameter),
                  c("b1", "b2", "b3"))
  expect_setequal(unique(location_data(test_model("mixed"))$parameter),
                  c("b", "b1", "b2", "b3"))
  expect_error(location_data(test_model("nominal")), "no item location")
})

test_that("location_data returns the difficulties that were put into the model", {
  # known_dich: b = -d / a was set by hand (see helper-models.R).
  d <- location_data(test_model("known_dich"))
  expect_equal(d$item, c("easy", "mid", "hard", "guess"))
  expect_equal(d$parameter, rep("b", 4))
  expect_equal(d$value, c(-1, 0, 1.5, .5), tolerance = 1e-10)
})

test_that("location_data returns every threshold once, without missing rows", {
  # known_poly: G1 has -1, 0, 1; G2 has -1, -.5, 1.5; B has .5.
  d <- location_data(test_model("known_poly"))
  # 3 + 3 thresholds + 1 difficulty; the empty cells (B has no b1, G1 no b)
  # must not appear as NA rows.
  expect_equal(nrow(d), 7)
  expect_false(anyNA(d$value))
  value <- function(item, parameter) {
    d$value[d$item == item & d$parameter == parameter]
  }
  expect_equal(c(value("G1", "b1"), value("G1", "b2"), value("G1", "b3")),
               c(-1, 0, 1), tolerance = 1e-10)
  expect_equal(c(value("G2", "b1"), value("G2", "b2"), value("G2", "b3")),
               c(-1, -.5, 1.5), tolerance = 1e-10)
  expect_equal(value("B", "b"), .5, tolerance = 1e-10)
  expect_length(value("B", "b1"), 0)
  expect_length(value("G1", "b"), 0)
})

test_that("location_data converts estimated 2PL intercepts to difficulties", {
  # Independent conversion from the slope-intercept parameters: b = -d / a.
  m <- test_model("2PL")
  pars <- mirt::coef(m, simplify = TRUE)$items
  d <- location_data(m)
  expect_equal(d$value[match(rownames(pars), d$item)],
               unname(-pars[, "d"] / pars[, "a1"]), tolerance = 1e-8)
})

test_that("location_data explains which item types cannot be converted", {
  expect_error(location_data(test_model("grsm")),
               "mirt cannot convert this model to the IRT parameterization",
               fixed = TRUE)
  expect_error(location_data(test_model("grsm")), "item types: grsm", fixed = TRUE)
  expect_error(location_data(test_model("nominal")), "item types: nominal",
               fixed = TRUE)
})
