test_that("expected scores are the weighted sum of the categories", {
  # Category probabilities of known_poly at theta = 0, derived in
  # test-helpers.R:
  #   G1 (1-4): symmetric around 2.5
  #   G2 (1-4): 1(.1086960) + 2(.2954664) + 3(.4871416) + 4(.1086960) = 2.5958376
  #   B  (0/1): .3775407
  d <- itemScorePlot(test_model("known_poly"))$data
  x <- d[at_theta(d$theta, 0), ]
  expect_equal(x$score[match(c("G1", "G2", "B"), x$item)],
               c(2.5, 2.5958376, .3775407), tolerance = 1e-6)
  # 3 items x 801 grid points.
  expect_equal(nrow(d), 2403)
})

test_that("item scores add up to the expected sum score", {
  # Reference: closed-form sum score (helper-reference.R).
  for (name in c("graded", "gpcm", "mixed", "3PL")) {
    m <- test_model(name)
    d <- itemScorePlot(m)$data
    theta <- unique(d$theta)
    sums <- as.vector(tapply(d$score, factor(d$theta, levels = theta), sum))
    expect_equal(sums, ref_model(m, theta)$score, tolerance = 1e-8, label = name)
  }
})

test_that("the band of a dichotomous item equals the closed form", {
  # Score 0/1: the logit is a * theta + d (see test-uncertainty.R).
  m <- test_model("2PL_se")
  est <- mirt::coef(m, simplify = TRUE)$items[1, ]
  v <- mirt::vcov(m)[1:2, 1:2]
  d <- itemScorePlot(m, items = 1, ci = TRUE)$data
  x <- d[at_theta(d$theta, 1), ]
  half <- 1.959964 * sqrt(sum(v))
  expect_equal(c(x$lower, x$upper),
               ref_logistic(est[["a1"]] + est[["d"]] + c(-1, 1) * half), tolerance = 1e-6)
})

test_that("items, facet, legend and title are respected", {
  m <- test_model("graded")
  p <- itemScorePlot(m, items = c("Work", "Comfort"), title = "T")
  expect_equal(levels(p$data$item), c("Work", "Comfort"))
  expect_equal(p$labels$title, "T")
  expect_s3_class(p$facet, "FacetWrap")
  p <- itemScorePlot(m, facet = FALSE)
  expect_s3_class(p$facet, "FacetNull")
  expect_equal(rlang::as_label(p$mapping$colour), "item")
  expect_error(itemScorePlot(m, theta_range = c(1, 0)), "theta_range")
  expect_error(itemScorePlot(m, items = 9), "between 1 and 4")
})
