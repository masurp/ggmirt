points_data <- function(p) find_layer(p, "GeomPoint")$data

test_that("observed proportions follow their definition for known parameters", {
  # known_dich: 16 response patterns, known parameters, N(0, 1). Expected
  # values person by person in ref_empirical() (helper-reference.R). Five
  # points: -2, -1, 0, 1, 2.
  pars <- known_dich_pars
  X <- expand.grid(easy = 0:1, mid = 0:1, hard = 0:1, guess = 0:1)
  d <- points_data(tracePlot(test_model("known_dich"), empirical = TRUE, points = 5))
  expect_equal(nrow(d), 20)
  for (j in 1:4) {
    for (t in -2:2) {
      ref <- ref_empirical(X, j, t, pars$a, -pars$a * pars$b, pars$g)
      x <- d[d$item == pars$item[j] & at_theta(d$theta, t), ]
      expect_equal(x$prob, ref$prob, tolerance = 1e-6)
      # 95% interval, symmetric on the logit scale.
      logit <- log(ref$prob / (1 - ref$prob))
      half <- 1.959964 * ref$se / (ref$prob * (1 - ref$prob))
      expect_equal(c(x$lower, x$upper), ref_logistic(logit + c(-1, 1) * half),
                   tolerance = 1e-6)
    }
  }
})

test_that("missing responses are ignored for the item and the posterior", {
  # Same reference; person 1 skipped "easy", person 16 skipped "mid".
  pars <- known_dich_pars
  X <- expand.grid(easy = 0:1, mid = 0:1, hard = 0:1, guess = 0:1)
  X[1, 1] <- NA
  X[16, 2] <- NA
  m <- fixed_model(X, c("2PL", "2PL", "2PL", "3PL"), list(
    easy = list(a1 = 1, d = 1), mid = list(a1 = 2, d = 0),
    hard = list(a1 = .5, d = -.75), guess = list(a1 = 1.5, d = -.75, g = .2)
  ))
  d <- points_data(tracePlot(m, empirical = TRUE, points = 5))
  for (j in 1:2) {
    ref <- ref_empirical(X, j, 1, pars$a, -pars$a * pars$b, pars$g)
    expect_equal(d$prob[d$item == pars$item[j] & at_theta(d$theta, 1)], ref$prob,
                 tolerance = 1e-6)
  }
})

test_that("points lie on the curve if the model is correct", {
  # Invariant: if the response patterns occur exactly as often as the model
  # predicts, the weighted proportions equal the curve. known_flat (a = 2,
  # b = 0, latent variance .25): pattern frequencies by numerical integration,
  # times 1e6 and rounded, which limits the precision to about 1e-4.
  # (Grouping persons by their estimated theta fails this by more than .1.)
  X <- expand.grid(I1 = 0:1, I2 = 0:1, I3 = 0:1, I4 = 0:1)
  p <- apply(X, 1, function(x) {
    stats::integrate(function(t) {
      P <- ref_logistic(2 * t)
      P^sum(x) * (1 - P)^(4 - sum(x)) * stats::dnorm(t, 0, .5)
    }, -5, 5)$value
  })
  counts <- round(1e4 * p)
  pars <- list(a1 = 2, d = 0)
  m <- fixed_model(X[rep(1:16, counts), ], "2PL",
                   list(I1 = pars, I2 = pars, I3 = pars, I4 = pars), latent_var = .25)
  d <- points_data(tracePlot(m, empirical = TRUE))
  # Points cover mean +/- 2 SD = -1 to 1.
  expect_equal(range(d$theta), c(-1, 1))
  expect_equal(d$prob, ref_logistic(2 * d$theta), tolerance = 2e-3)
})

test_that("points reveal an item with guessing that was fitted as a 2PL", {
  # Known truth: 20 items, item 1 has a lower asymptote of .3, the others have
  # none. At mean - 2 SD the observed proportion must be clearly above the
  # curve for item 1, and not for (nearly all of) the others.
  set.seed(5)
  X <- mirt::simdata(matrix(rep(1.5, 20)), matrix(c(-2, seq(-2, 2, length.out = 19))),
                     2000, "3PL", guess = c(.3, rep(0, 19)))
  m <- fit_quiet(X, 1, itemtype = "2PL")
  p <- tracePlot(m, empirical = TRUE)
  lowest <- points_data(p)
  lowest <- lowest[at_theta(lowest$theta, -2), ]
  curve <- p$data[at_theta(p$data$theta, -2), ]
  above <- lowest$lower > curve$prob[match(lowest$item, curve$item)]
  expect_true(above[1])
  expect_gt(lowest$prob[1] - curve$prob[1], .05)
  # 95% intervals: one false alarm in 19 is expected, three are very unlikely.
  expect_lt(sum(above[-1]), 3)
})

test_that("proportions of all categories sum to one and keep their labels", {
  for (name in c("graded", "mixed", "nominal")) {
    d <- empirical_data(test_model(name))
    sums <- tapply(d$prob, interaction(d$item, d$theta, drop = TRUE), sum)
    expect_equal(as.vector(sums), rep(1, length(sums)), tolerance = 1e-10, label = name)
  }
  # Science items are scored 1-4; 4 items x 4 categories x 10 points.
  d <- points_data(tracePlot(test_model("graded"), empirical = TRUE))
  expect_equal(levels(d$category), c("1", "2", "3", "4"))
  expect_equal(nrow(d), 160)
})

test_that("groups are compared with their own latent distribution", {
  # known_groups: R is N(0, 1), F is N(0.5, 1.5^2), so 3 points are at
  # -2, 0, 2 and at -2.5, 0.5, 3.5.
  m <- test_model("known_groups")
  d <- points_data(tracePlot(m, empirical = TRUE, points = 3))
  expect_equal(sort(unique(d$theta[d$group == "R"])), c(-2, 0, 2))
  expect_equal(sort(unique(d$theta[d$group == "F"])), c(-2.5, .5, 3.5))
  X <- expand.grid(same = 0:1, shift = 0:1, cross = 0:1)
  ref <- ref_empirical(X, 2, .5, a = c(1, 1, .5), d = c(0, -1, 0), mean = .5, sd = 1.5)
  expect_equal(d$prob[d$group == "F" & d$item == "shift" & at_theta(d$theta, .5)],
               ref$prob, tolerance = 1e-5)
})

test_that("a respondent without any response does not change the result", {
  # mirt drops the row from the data. If the groups were not aligned after
  # that, persons would end up in the wrong group.
  X <- group_data()
  m <- fit_groups(X, group_labels())
  X_empty <- rbind(NA, X)
  m_empty <- fit_groups(X_empty, c("old", group_labels()))
  expect_equal(empirical_data(m_empty)$prob, empirical_data(m)$prob, tolerance = 1e-3)
  # The estimates belong to the same persons as before, in the same order.
  expect_equal(person_data(m_empty)$theta[, 1], person_data(m)$theta[, 1],
               tolerance = 1e-3, ignore_attr = TRUE)
  count <- function(p) as.vector(table(p$data$group))
  expect_equal(count(personDist(m_empty)), c(600, 600))
  # Two statistics per person.
  expect_equal(count(personfitPlot(m_empty)), c(1200, 1200))
})

test_that("points outside theta_range are left out", {
  # 10 points from -2 to 2 in steps of 4/9: those within [0, 2] are
  # 2/9, 6/9, 10/9, 14/9, 2, i.e. 5 per item.
  p <- tracePlot(test_model("2PL"), empirical = TRUE, theta_range = c(0, 2))
  expect_equal(nrow(points_data(p)), 25)
})

test_that("invalid requests for observed proportions give a clear error", {
  m <- test_model("2PL")
  for (points in list(1, 2.5, NA, "a", c(5, 6))) {
    expect_error(tracePlot(m, empirical = TRUE, points = points),
                 "whole number of at least 2")
  }
  expect_no_error(tracePlot(m, empirical = TRUE, points = 2))
  # Empirical histogram instead of a normal distribution.
  m <- fit_quiet(sim_irt(500, 10, seed = 6), 1, dentype = "EH",
                 technical = list(NCYCLES = 20))
  expect_error(tracePlot(m, empirical = TRUE), "normal latent distribution")
})
