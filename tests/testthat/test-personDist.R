# Not run on CRAN to keep its check time short (this file fits or scores
# several models). It runs locally and on GitHub Actions.
testthat::skip_on_cran()

test_that("person parameters are the posterior means for known parameters", {
  # known_dich has all 16 response patterns. EAP estimates are integrated
  # numerically from the parameters in helper-models.R (helper-reference.R).
  # Tolerance 1e-3: the package asks mirt for quasi-Monte Carlo integration,
  # which differs from the exact integral in about the fourth decimal.
  X <- expand.grid(easy = 0:1, mid = 0:1, hard = 0:1, guess = 0:1)
  pars <- known_dich_pars
  expected <- ref_eap(X, pars$a, -pars$a * pars$b, pars$g)
  p <- personDist(test_model("known_dich"))
  # One row per person, in the order of the data.
  expect_equal(nrow(p$data), 16)
  expect_equal(p$data$value, unname(expected), tolerance = 1e-3)
  # Sanity of the reference itself: solving everything gives the highest
  # estimate, solving nothing the lowest.
  expect_equal(which.max(p$data$value), 16)
  expect_equal(which.min(p$data$value), 1)
})

test_that("the prior variance of the model enters the person parameters", {
  # known_flat has latent variance .25 (sd .5), see helper-models.R.
  X <- expand.grid(I1 = 0:1, I2 = 0:1, I3 = 0:1, I4 = 0:1)
  expected <- ref_eap(X, rep(2, 4), rep(0, 4), sd = .5)
  p <- personDist(test_model("known_flat"))
  expect_equal(p$data$value, unname(expected), tolerance = 1e-3)
  # Two of four identical items solved: the estimate is the prior mean.
  expect_equal(p$data$value[rowSums(X) == 2], rep(0, 6), tolerance = 1e-3)
})

test_that("person parameters of a fitted model are its posterior means", {
  m <- test_model("2PL")
  X <- as.matrix(mirt::expand.table(mirt::LSAT7))
  pars <- mirt::coef(m, simplify = TRUE)$items
  p <- personDist(m)
  # One row per person: LSAT7 has 1000 respondents.
  expect_equal(nrow(p$data), 1000)
  expect_equal(p$data$value, unname(ref_eap(X, pars[, "a1"], pars[, "d"])),
               tolerance = 1e-3)
  expect_equal(unique(p$data$dimension), "F1")
})

test_that("histogram is the default and density is optional", {
  m <- test_model("2PL")
  expect_false(is.null(find_layer(personDist(m), "GeomBar")))
  expect_false(is.null(find_layer(personDist(m, density = TRUE), "GeomDensity")))
  # Never both.
  expect_null(find_layer(personDist(m), "GeomDensity"))
  expect_null(find_layer(personDist(m, density = TRUE), "GeomBar"))
  expect_equal(personDist(m)$labels$y, "Persons")
  expect_equal(personDist(m, density = TRUE)$labels$y, "Density")
})

test_that("theta_range sets the limits of the x-axis", {
  p <- personDist(test_model("2PL"), theta_range = c(-3, 2))
  expect_equal(p$scales$get_scales("x")$limits, c(-3, 2))
})

test_that("the histogram counts every person once", {
  # All LSAT7 estimates lie well within -10 to 10, so no bar is dropped.
  p <- personDist(test_model("2PL"), theta_range = c(-10, 10))
  expect_equal(sum(ggplot2::layer_data(p)$count), 1000)
  # Default number of bins.
  expect_equal(nrow(ggplot2::layer_data(p)), 35)
})

test_that("bins controls the number of histogram bins", {
  p <- personDist(test_model("2PL"), bins = 10, theta_range = c(-10, 10))
  expect_equal(nrow(ggplot2::layer_data(p)), 10)
})

test_that("multidimensional models show one panel per dimension, not stacked", {
  p <- personDist(test_model("2dim"))
  expect_setequal(unique(p$data$dimension), c("F1", "F2"))
  # 500 simulated persons, one row per person and dimension.
  expect_equal(as.vector(table(p$data$dimension)), c(500, 500))
  expect_s3_class(p$facet, "FacetWrap")
  # Regression: bars were stacked, so heights summed over dimensions.
  bars <- ggplot2::layer_data(p)
  expect_equal(sum(bars$count), nrow(p$data))
  expect_true(all(bars$ymin == 0))

  expect_s3_class(personDist(test_model("2PL"))$facet, "FacetNull")
})

test_that("histogram bins span theta_range, so no bar is dropped", {
  # Regression: the outermost bars extended beyond the axis limits and were
  # removed with a warning, along with any persons in them.
  m <- test_model("2PL")
  p <- personDist(m, theta_range = c(-4, 4), bins = 20)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_warning(print(p))

  bars <- ggplot2::layer_data(p)
  expect_equal(nrow(bars), 20)
  expect_equal(range(c(bars$xmin, bars$xmax)), c(-4, 4))
  expect_equal(sum(bars$count), nrow(p$data))

  expect_no_warning(print(itempersonMap(m)))
  expect_no_warning(print(summaryPlot(m)))
})

test_that("person estimates are the EAP estimates (regression: QMC integration)", {
  # Up to ggmirt 0.2.0, quasi-Monte Carlo integration was used for all models,
  # which is less exact. Reference: independent numerical integration.
  m <- test_model("2PL")
  pars <- mirt::coef(m, simplify = TRUE)$items
  eap <- ref_eap(mirt::expand.table(mirt::LSAT7), pars[, "a1"], pars[, "d"])
  expect_equal(personDist(m)$data$value, unname(eap), tolerance = 1e-4)
})
