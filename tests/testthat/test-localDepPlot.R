# Not run on CRAN to keep its check time short (this file fits or scores
# several models). It runs locally and on GitHub Actions.
testthat::skip_on_cran()

pair <- function(d, a, b) d$value[d$item1 == a & d$item2 == b]

test_that("Q3 is the correlation of the residuals", {
  # Residuals at the EAP estimates, both from helper-reference.R.
  m <- test_model("2PL")
  X <- as.matrix(mirt::expand.table(mirt::LSAT7))
  pars <- mirt::coef(m, simplify = TRUE)$items
  theta <- ref_eap(X, pars[, "a1"], pars[, "d"])
  R <- vapply(1:5, function(j) {
    X[, j] - ref_dich(theta, pars[j, "a1"], pars[j, "d"])$prob[, 2]
  }, numeric(nrow(X)))
  ref <- stats::cor(R)
  d <- localDepPlot(m)$data
  # 5 * 4 / 2 pairs, each once.
  expect_equal(nrow(d), 10)
  for (i in 1:4) for (j in (i + 1):5) {
    expect_equal(pair(d, paste0("Item.", i), paste0("Item.", j)), ref[i, j],
                 tolerance = 1e-3)
  }
})

test_that("LD is the standardized chi-square statistic of Chen and Thissen", {
  # Expected 2 x 2 tables by integration over N(0, 1); V = sqrt(X2 / N) for
  # two dichotomous items.
  m <- test_model("2PL")
  X <- as.matrix(mirt::expand.table(mirt::LSAT7))
  pars <- mirt::coef(m, simplify = TRUE)$items
  P <- function(j, k, t) ref_dich(t, pars[j, "a1"], pars[j, "d"])$prob[, k + 1]
  d <- localDepPlot(m, type = "LD")$data
  for (j in 2:5) {
    x2 <- 0
    for (k in 0:1) for (l in 0:1) {
      E <- 1000 * stats::integrate(function(t) P(1, k, t) * P(j, l, t) * stats::dnorm(t),
                                   -8, 8)$value
      x2 <- x2 + (sum(X[, 1] == k & X[, j] == l) - E)^2 / E
    }
    # Three decimals: mirt rounds and uses a coarser grid.
    expect_lt(abs(abs(pair(d, "Item.1", paste0("Item.", j))) - sqrt(x2 / 1000)), 2e-3)
  }
})

test_that("a duplicated item is flagged, and only that pair", {
  # Known truth: V9 repeats 75% of the answers to V1. Fitted as a Rasch model,
  # whose discriminations cannot adapt to the pair.
  data <- sim_irt(500, 8, seed = 123)
  data$V9 <- ifelse(seq_len(500) %% 4 == 0, data$V2, data$V1)
  m <- fit_quiet(data, 1, itemtype = "Rasch")
  d <- localDepPlot(m)$data
  expect_equal(d$item1[d$flagged], "V1")
  expect_equal(d$item2[d$flagged], "V9")
  expect_gt(d$value[d$flagged], .5)
  # Q3 is judged relative to the mean over all pairs.
  expect_equal(d$deviation, d$value - mean(d$value))
})

test_that("threshold decides which pairs are outlined, in both directions", {
  m <- test_model("graded")
  flagged <- function(...) sum(localDepPlot(m, type = "LD", ...)$data$flagged)
  values <- localDepPlot(m, type = "LD")$data$value
  expect_true(any(values < 0) && any(values > 0))
  middle <- mean(sort(abs(values))[2:3])
  # 6 pairs; a threshold between the 2nd and 3rd smallest leaves 4.
  expect_equal(flagged(threshold = middle), 4)
  expect_equal(flagged(threshold = 1), 0)
})

test_that("cells form the lower triangle in the order of the test", {
  # Item 1 of the pair is on the x-axis; the y-axis lists items top to bottom.
  p <- localDepPlot(test_model("graded"))
  expect_equal(axis_labels(p, "b")[[1]], c("Comfort", "Work", "Future"))
  expect_equal(axis_labels(p, "l")[[1]], c("Benefit", "Future", "Work"))
})

test_that("values are printed for up to 12 items", {
  has_text <- function(...) !is.null(find_layer(localDepPlot(...), "GeomText"))
  expect_true(has_text(model_with_items(12)))
  expect_false(has_text(model_with_items(13)))
  expect_true(has_text(model_with_items(13), labels = TRUE))
  expect_false(has_text(test_model("graded"), labels = FALSE))
})

test_that("values are formatted without a leading zero", {
  expect_equal(format_residual(c(.123, -.456, 0, -.001, 1, -1)),
               c(".12", "-.46", ".00", ".00", "1.00", "-1.00"))
})

test_that("groups get their own panel, values and mean", {
  # Invariant: without constraints, a group has the residuals of a model that
  # was fitted to that group alone.
  d <- localDepPlot(test_model("groups_free"))$data
  alone <- fit_quiet(group_data()[1:600, ], 1)
  expect_equal(d$value[d$group == "old"], localDepPlot(alone)$data$value,
               tolerance = 1e-2)
  expect_equal(as.vector(tapply(d$deviation, d$group, mean)), c(0, 0))
})

test_that("invalid input gives a clear error", {
  m <- test_model("2PL")
  expect_error(localDepPlot(m, type = "JSI"), "`type` must be")
  for (threshold in list(0, -1, NA, "a", c(.1, .2))) {
    expect_error(localDepPlot(m, threshold = threshold), "positive number")
  }
})
