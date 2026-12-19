# Not run on CRAN to keep its check time short (this file fits or scores
# several models). It runs locally and on GitHub Actions.
testthat::skip_on_cran()

test_that("parameters that were put into a model are in the right cells", {
  # known_poly (see helper-models.R): G1 a = 2, b = -1, 0, 1; G2 a = 1,
  # b = -1, -0.5, 1.5; B a = 1, b = 0.5.
  d <- itemParTable(test_model("known_poly"), fit_stats = NULL)
  expect_equal(names(d), c("item", "a", "b", "b1", "b2", "b3"))
  expect_equal(d$item, c("G1", "G2", "B"))
  expect_equal(d$a, c(2, 1, 1), tolerance = 1e-8)
  expect_equal(d$b, c(NA, NA, .5), tolerance = 1e-8)
  expect_equal(d$b1, c(-1, -1, NA), tolerance = 1e-8)
  expect_equal(d$b2, c(0, -.5, NA), tolerance = 1e-8)
  expect_equal(d$b3, c(1, 1.5, NA), tolerance = 1e-8)
})

test_that("asymptotes get a column only if one differs from 0 and 1", {
  # known_dich: g = 0.2 for "guess", 0 otherwise; u = 1 everywhere.
  d <- itemParTable(test_model("known_dich"), fit_stats = NULL)
  expect_equal(names(d), c("item", "a", "b", "g"))
  expect_equal(d$g, c(0, 0, 0, .2), tolerance = 1e-8)
  expect_false("g" %in% names(itemParTable(test_model("2PL"), fit_stats = NULL)))
  # The columns do not depend on the selected items.
  expect_equal(names(itemParTable(test_model("known_dich"), items = "easy",
                                  fit_stats = NULL)), names(d))
})

test_that("items are returned in the requested order, with groups stacked", {
  # known_groups: shift has b = 0 in R and 1 in F; cross a = 2 in R, 0.5 in F.
  d <- itemParTable(test_model("known_groups"), items = c("cross", "shift"),
                    fit_stats = NULL)
  expect_equal(d$item, c("cross", "shift", "cross", "shift"))
  expect_equal(d$group, c("R", "R", "F", "F"))
  expect_equal(d$a, c(2, 1, .5, 1), tolerance = 1e-8)
  expect_equal(d$b, c(0, 0, 0, 1), tolerance = 1e-8)
})

test_that("intervals of the discrimination are estimate -/+ z * SE", {
  # Var(a) is the first of the two diagonal entries per item (a1, d).
  m <- test_model("2PL_se")
  d <- itemParTable(m, ci = TRUE, ci_level = .9, fit_stats = NULL)
  a <- unname(mirt::coef(m, simplify = TRUE)$items[, "a1"])
  se <- unname(sqrt(diag(mirt::vcov(m)))[c(1, 3, 5, 7, 9)])
  # 1.644854: 95% quantile of the normal distribution.
  expect_equal(d$a_lower, a - 1.644854 * se, tolerance = 1e-5)
  expect_equal(d$a_upper, a + 1.644854 * se, tolerance = 1e-5)
  expect_true(all(d$b_lower < d$b & d$b < d$b_upper))
})

test_that("fixed parameters have no interval, constrained ones share theirs", {
  d <- itemParTable(test_model("Rasch_se"), ci = TRUE, fit_stats = NULL)
  expect_equal(d$a, rep(1, 5))
  expect_true(all(is.na(d$a_lower)) && all(is.na(d$a_upper)))
  expect_false(anyNA(d$b_lower))

  d <- itemParTable(test_model("equal_a_se"), ci = TRUE, fit_stats = NULL)
  expect_false(anyNA(d$a_lower))
  expect_length(unique(round(d$a_lower, 8)), 1)
})

test_that("guessing intervals are symmetric on the logit scale", {
  # Independent route: mirt's standard error of g on the probability scale,
  # turned into one of the logit by the derivative 1 / (g (1 - g)).
  m <- test_model("3PL_se")
  d <- itemParTable(m, ci = TRUE, fit_stats = NULL)
  par <- mirt::coef(m, printSE = TRUE, IRTpars = TRUE)$Item_1[, "g"]
  g <- par[[1]]
  se <- par[[2]] / (g * (1 - g))
  expect_equal(stats::qlogis(c(d$g_lower[1], d$g_upper[1])),
               stats::qlogis(g) + c(-1, 1) * 1.959964 * se, tolerance = 1e-4)
  # The data were simulated with g = .3 (guessing_data()).
  expect_true(d$g_lower[1] < .3 && .3 < d$g_upper[1])
  expect_true(all(is.na(d$g_lower[-1])))
})

test_that("guessing intervals stay between 0 and 1", {
  # LSAT7 has hardly any guessing; mirt's own intervals extend below 0.
  m <- fit_quiet(mirt::expand.table(mirt::LSAT7), 1, SE = TRUE,
                 itemtype = c("3PL", rep("2PL", 4)))
  expect_lt(mirt::coef(m, IRTpars = TRUE)$Item.1["CI_2.5", "g"], 0)
  d <- itemParTable(m, ci = TRUE, fit_stats = NULL)
  expect_gte(d$g_lower[1], 0)
  expect_lte(d$g_upper[1], 1)
  expect_true(d$g_lower[1] <= d$g[1] && d$g[1] <= d$g_upper[1])
})

test_that("the slope of gpcmIRT items is found under its other name", {
  # For two categories, gpcmIRT is the 2PL model: same data, same estimates.
  # Tolerance: both are iterative solutions of the same problem.
  data <- mirt::expand.table(mirt::LSAT7)
  m <- fit_quiet(data, 1, itemtype = c("gpcmIRT", rep("2PL", 4)))
  d <- itemParTable(m, fit_stats = NULL)
  two_pl <- mirt::coef(test_model("2PL"), simplify = TRUE)$items
  expect_equal(d$a, unname(two_pl[, "a1"]), tolerance = .02)
  expect_equal(d$b1[1], unname(-two_pl[1, "d"] / two_pl[1, "a1"]), tolerance = .02)
})

test_that("nominal items in a mixed model keep a row without parameters", {
  # mirt calls the slope of their first category "a1", which is not a
  # discrimination.
  m <- fit_quiet(mirt::Science, 1, itemtype = c("nominal", rep("graded", 3)))
  d <- itemParTable(m)
  expect_equal(d$item, c("Comfort", "Work", "Future", "Benefit"))
  expect_equal(is.na(d$a), c(TRUE, FALSE, FALSE, FALSE))
  expect_false(is.na(d$S_X2[1]))
})

# Item fit ----------------------------------------------------------------------

test_that("the fit columns belong together and to the right item", {
  m <- test_model("2PL")
  d <- itemParTable(m)
  expect_equal(names(d), c("item", "a", "b", "S_X2", "df", "RMSEA", "p"))
  # p and RMSEA follow from the statistic, its df and N = 1000.
  expect_equal(d$p, stats::pchisq(d$S_X2, d$df, lower.tail = FALSE), tolerance = 1e-6)
  expect_equal(d$RMSEA, sqrt(pmax(0, (d$S_X2 - d$df) / (d$df * 999))),
               tolerance = 1e-6)
  # Another order of the items does not move the values to other items.
  expect_equal(itemParTable(m, items = 5:1)$S_X2, rev(d$S_X2))
})

test_that("p-values are adjusted for all items, not only the selected ones", {
  # Bonferroni by hand: five items, so p * 5, at most 1.
  m <- test_model("2PL")
  p <- itemParTable(m)$p
  expect_equal(itemParTable(m, items = 2, p.adjust = "bonferroni")$p,
               min(1, 5 * p[2]), tolerance = 1e-8)
})

test_that("infit and outfit follow their definitions", {
  # See test-itemfitPlot.R: closed-form probabilities at the persons' EAP.
  m <- test_model("2PL")
  X <- as.matrix(mirt::expand.table(mirt::LSAT7))
  pars <- mirt::coef(m, simplify = TRUE)$items
  theta <- ref_eap(X, pars[, "a1"], pars[, "d"])
  P <- vapply(1:5, function(j) ref_dich(theta, pars[j, "a1"], pars[j, "d"])$prob[, 2],
              numeric(length(theta)))
  ref <- ref_fit(X, P)
  d <- itemParTable(m, fit_stats = "infit")
  expect_equal(names(d), c("item", "a", "b", "infit", "outfit"))
  expect_equal(d$infit, unname(ref$item_infit), tolerance = 1e-4)
  expect_equal(d$outfit, unname(ref$item_outfit), tolerance = 1e-4)
})

test_that("fit in multiple-group models is matched to the group", {
  # The infit of each group from the responses of that group alone.
  m <- test_model("groups")
  X <- group_data()[group_labels() == "old", ]
  pars <- mirt::coef(m, simplify = TRUE)$old
  # ref_eap() assumes a mean of 0, so the latent mean is moved into d.
  mean <- pars$means[[1]]
  theta <- mean + ref_eap(X, pars$items[, "a1"],
                          pars$items[, "d"] + pars$items[, "a1"] * mean,
                          sd = sqrt(pars$cov[1, 1]))
  P <- vapply(1:6, function(j) {
    ref_dich(theta, pars$items[j, "a1"], pars$items[j, "d"])$prob[, 2]
  }, numeric(length(theta)))
  d <- itemParTable(m, fit_stats = "infit")
  expect_equal(d$infit[d$group == "old"], unname(ref_fit(X, P)$item_infit),
               tolerance = 1e-3)
})

test_that("missing responses explain what to do", {
  data <- mirt::expand.table(mirt::LSAT7)
  data[1:5, 1] <- NA
  m <- fit_quiet(data, 1)
  expect_error(itemParTable(m), "na.rm=TRUE.*fit_stats = NULL")
  expect_equal(nrow(itemParTable(m, fit_stats = NULL)), 5)
  expect_false(anyNA(suppressMessages(itemParTable(m, na.rm = TRUE))$S_X2))
})

# Formatted table -----------------------------------------------------------------

test_that("a formatted table contains rounded text and empty cells", {
  d <- itemParTable(test_model("known_poly"), fit_stats = NULL, format = TRUE)
  expect_equal(names(d), c("Item", "a", "b", "b1", "b2", "b3"))
  expect_equal(d$a, c("2.00", "1.00", "1.00"))
  expect_equal(d$b, c("", "", "0.50"))
  expect_equal(d$b2, c("0.00", "-0.50", ""))
  d <- itemParTable(test_model("known_poly"), fit_stats = NULL, format = TRUE,
                    digits = 1)
  expect_equal(d$b3, c("1.0", "1.5", ""))
})

test_that("formatted intervals follow the estimate, if there is one", {
  m <- test_model("Rasch_se")
  d <- itemParTable(m, ci = TRUE, format = TRUE)
  expect_equal(names(d), c("Item", "a", "b", "S-X2", "df", "RMSEA", "p"))
  expect_equal(d$a, rep("1.00", 5))
  # Parsed back rather than formatted the way the package does. Rounding to two
  # decimals moves a value by at most .005.
  raw <- itemParTable(m, ci = TRUE)
  expect_match(d$b, "^-?[0-9.]+ \\[-?[0-9.]+, -?[0-9.]+\\]$")
  parsed <- utils::strcapture("^(\\S+) \\[(\\S+), (\\S+)\\]$", d$b,
                              data.frame(b = 0, lower = 0, upper = 0))
  expect_lte(max(abs(parsed$b - raw$b)), .005 + 1e-9)
  expect_lte(max(abs(parsed$lower - raw$b_lower)), .005 + 1e-9)
  expect_lte(max(abs(parsed$upper - raw$b_upper)), .005 + 1e-9)
  expect_match(d$df, "^[0-9]+$")
  expect_equal(names(itemParTable(test_model("groups"), format = TRUE))[1:2],
               c("Item", "Group"))
})

test_that("numbers and p-values are formatted as in a publication", {
  expect_equal(format_number(c(1.234, -.001, NA, -1.5), 2),
               c("1.23", "0.00", "", "-1.50"))
  expect_equal(format_number(-.2, 0), "0")
  expect_equal(format_p(c(.0004, .001, .0494, 1, NA)),
               c("< .001", ".001", ".049", "> .999", ""))
})

test_that("invalid arguments and models give a clear error", {
  m <- test_model("2PL")
  expect_error(itemParTable(m, format = "yes"), "`format` must be")
  expect_error(itemParTable(m, digits = -1), "`digits` must be")
  expect_error(itemParTable(m, digits = 1.5), "`digits` must be")
  expect_error(itemParTable(m, fit_stats = "Zh"), "in this table", fixed = TRUE)
  expect_error(itemParTable(m, ci = TRUE), "SE = TRUE", fixed = TRUE)
  expect_error(itemParTable(m, items = 9), "between 1 and 5")
  expect_error(itemParTable(test_model("nominal")), "no item location")
  expect_error(itemParTable(test_model("grsm")), "cannot convert")
  expect_error(itemParTable(test_model("2dim")), "unidimensional")
  expect_error(itemParTable(data.frame(x = 1)), "SingleGroupClass")
})

test_that("interval limits stay with their item when items are reordered", {
  m <- test_model("2PL_se")
  d <- itemParTable(m, ci = TRUE, fit_stats = NULL)
  reversed <- itemParTable(m, items = 5:1, ci = TRUE, fit_stats = NULL)
  expect_equal(reversed$a_lower, rev(d$a_lower))
  expect_equal(reversed$b_upper, rev(d$b_upper))
  # The five intervals differ, so a mix-up cannot go unnoticed.
  expect_length(unique(round(d$a_lower, 6)), 5)
})
