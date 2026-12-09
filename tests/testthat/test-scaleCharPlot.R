test_that("expected score of a model with known parameters", {
  # known_flat: four items with P = .5 at theta = 0, so T(0) = 4 * .5 = 2.
  d <- scaleCharPlot(test_model("known_flat"))$data
  expect_equal(d$score[at_theta(d$theta, 0)], 2, tolerance = 1e-10)

  # known_poly at theta = 0, with the category probabilities derived by hand
  # in test-helpers.R and items scored from their lowest response:
  #   G1 (1-4): symmetric around 2.5                                  = 2.5
  #   G2 (1-4): 1(.1086960) + 2(.2954664) + 3(.4871416) + 4(.1086960) = 2.5958376
  #   B  (0/1): P(1)                                                  = 0.3775407
  d <- scaleCharPlot(test_model("known_poly"))$data
  expect_equal(d$score[at_theta(d$theta, 0)], 2.5 + 2.5958376 + .3775407,
               tolerance = 1e-6)
})

test_that("expected scores are the probability-weighted category scores", {
  # Closed-form category probabilities (helper-reference.R), summed over
  # categories and items, for every model type with ordered categories.
  for (name in ordered_models) {
    m <- test_model(name)
    p <- scaleCharPlot(m, theta_range = c(-2, 2))
    expect_equal(p$data$score, ref_model(m, p$data$theta)$score,
                 tolerance = 1e-8, label = name)
  }
})

test_that("expected score increases with theta and stays within the scale range", {
  m <- test_model("graded")
  d <- scaleCharPlot(m, theta_range = c(-6, 6))$data
  expect_true(all(diff(d$score) > 0))
  # Science items are scored 1-4, so sum scores range from 4 to 16.
  expect_true(all(d$score > 4 & d$score < 16))
})

test_that("color sets the line color", {
  p <- scaleCharPlot(test_model("2PL"), color = "blue")
  expect_equal(p$layers[[1]]$aes_params$colour, "blue")
})
