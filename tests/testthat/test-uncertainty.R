# Confidence intervals. Expected values are closed-form delta-method results for
# 2PL-type items, written out per test. What they take from mirt is the point
# estimates and the covariance matrix V of the estimates, i.e. the input.

z95 <- 1.959964  # 97.5% quantile of the standard normal distribution

# Estimates and covariance matrix of a 2PL model with `J` items. V is ordered
# a1, d per item.
parameters_2pl <- function(m, J) {
  pars <- mirt::coef(m, simplify = TRUE)$items
  V <- unname(mirt::vcov(m))
  stopifnot(ncol(V) == 2 * J)
  list(a = unname(pars[, "a1"]), d = unname(pars[, "d"]), V = V)
}

test_that("vcov columns are matched to parameters by number", {
  # Hand-made table: parameters 1 and 5 share a column, 3 is fixed, and the
  # number 1 also occurs inside the names "a1" and "MEAN_1".
  values <- data.frame(
    name = c("a1", "d", "g", "a1", "d", "MEAN_1"),
    parnum = c(1, 2, 3, 5, 6, 10),
    est = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE)
  )
  expect_equal(vcov_columns(c("a1.1.5", "d.2", "d.6", "MEAN_1.10"), values),
               c(1, 2, NA, 1, 3, 4))
  # Custom items may have dots in their parameter names: "b.2.7" is parameter
  # 7 named "b.2", not parameters 2 and 7 named "b".
  values <- data.frame(name = c("b", "b.2"), parnum = c(2, 7), est = TRUE)
  expect_equal(vcov_columns(c("b.2", "b.2.7"), values), c(1, 2))
})

test_that("bands of 2PL trace lines follow the closed form", {
  # The logit of P is a * theta + d, with variance
  # theta^2 Var(a) + 2 theta Cov(a, d) + Var(d). The band is symmetric there.
  m <- test_model("2PL_se")
  p <- parameters_2pl(m, 5)
  d <- tracePlot(m, ci = TRUE, theta_range = c(-3, 3))$data
  for (j in 1:5) {
    x <- d[d$item == paste0("Item.", j), ]
    v <- p$V[2 * j - 1:0, 2 * j - 1:0]
    se <- sqrt(x$theta^2 * v[1, 1] + 2 * x$theta * v[1, 2] + v[2, 2])
    eta <- p$a[j] * x$theta + p$d[j]
    expect_equal(x$lower, ref_logistic(eta - z95 * se), tolerance = 1e-6)
    expect_equal(x$upper, ref_logistic(eta + z95 * se), tolerance = 1e-6)
  }
})

test_that("ci_level sets the width of the band", {
  # 80% interval: normal quantile 1.281552 instead of 1.959964.
  m <- test_model("2PL_se")
  half_width <- function(level) {
    d <- tracePlot(m, items = 1, ci = TRUE, ci_level = level)$data
    stats::qlogis(d$upper) - stats::qlogis(d$prob)
  }
  expect_equal(half_width(.80) / half_width(.95), rep(1.281552 / 1.959964, 801),
               tolerance = 1e-5)
})

test_that("the outer categories of graded items have the closed-form band", {
  # P(lowest) = 1 - logistic(a theta + d1), P(highest) = logistic(a theta + d3).
  # Estimates of "Comfort" are the first four columns of V: a1, d1, d2, d3.
  m <- test_model("graded_se")
  est <- mirt::coef(m, simplify = TRUE)$items["Comfort", ]
  V <- unname(mirt::vcov(m))
  d <- tracePlot(m, items = "Comfort", ci = TRUE, theta_range = c(-2, 2))$data
  check <- function(category, k, sign) {
    x <- d[d$category == category, ]
    se <- sqrt(x$theta^2 * V[1, 1] + 2 * x$theta * V[1, 1 + k] + V[1 + k, 1 + k])
    eta <- est[["a1"]] * x$theta + est[[paste0("d", k)]]
    ends <- cbind(ref_logistic(sign * eta - z95 * se), ref_logistic(sign * eta + z95 * se))
    expect_equal(x$lower, ends[, 1], tolerance = 1e-6)
    expect_equal(x$upper, ends[, 2], tolerance = 1e-6)
  }
  check("1", 1, -1)
  check("4", 3, 1)
})

test_that("guessing parameters enter on the logit scale", {
  # P = g + (1 - g) L with L = logistic(a theta + d) and g = logistic(c):
  # dP/da = (1 - g) L (1 - L) theta, dP/dd = (1 - g) L (1 - L),
  # dP/dc = (1 - L) g (1 - g). The band is symmetric on the logit of P.
  m <- test_model("3PL_se")
  est <- mirt::coef(m, simplify = TRUE)$items[1, ]
  V <- unname(mirt::vcov(m))[1:3, 1:3]
  d <- tracePlot(m, items = 1, ci = TRUE)$data
  d <- d[at_theta(d$theta, -2) | at_theta(d$theta, 1), ]
  for (row in 1:2) {
    t <- d$theta[row]
    g <- est[["g"]]
    L <- ref_logistic(est[["a1"]] * t + est[["d"]])
    P <- g + (1 - g) * L
    G <- c((1 - g) * L * (1 - L) * t, (1 - g) * L * (1 - L), (1 - L) * g * (1 - g))
    half <- z95 * sqrt(drop(G %*% V %*% G)) / (P * (1 - P))
    logit <- log(P / (1 - P))
    expect_equal(d$lower[row], ref_logistic(logit - half), tolerance = 1e-5)
    expect_equal(d$upper[row], ref_logistic(logit + half), tolerance = 1e-5)
  }
})

test_that("bands of the test curves follow the closed form for 2PL items", {
  # With P_j = logistic(a_j t + d_j) and W_j = P_j (1 - P_j):
  #   T = sum P_j       dT/da_j = W_j t            dT/dd_j = W_j
  #   I = sum a_j^2 W_j dI/da_j = 2 a_j W_j + a_j^2 W_j (1 - 2 P_j) t
  #                     dI/dd_j = a_j^2 W_j (1 - 2 P_j)
  # Symmetric on the log scale for I, on the logit of T / 5 for T.
  m <- test_model("2PL_se")
  p <- parameters_2pl(m, 5)
  score <- scaleCharPlot(m, ci = TRUE)$data
  info <- testInfoPlot(m, ci = TRUE)$data
  rel <- conRelPlot(m, ci = TRUE)$data
  item <- itemInfoPlot(m, items = 2, ci = TRUE)$data
  for (t in c(-2, 0, 1.5)) {
    P <- ref_logistic(p$a * t + p$d)
    W <- P * (1 - P)
    interleave <- function(x, y) as.vector(rbind(x, y))
    se <- function(G) sqrt(drop(G %*% p$V %*% G))

    G <- interleave(W * t, W)
    half <- z95 * se(G) / 5 / (sum(P) / 5 * (1 - sum(P) / 5))
    logit <- log(sum(P) / (5 - sum(P)))
    s <- score[at_theta(score$theta, t), ]
    expect_equal(c(s$lower, s$upper), 5 * ref_logistic(logit + c(-1, 1) * half),
                 tolerance = 1e-6)

    I <- sum(p$a^2 * W)
    dI_a <- 2 * p$a * W + p$a^2 * W * (1 - 2 * P) * t
    dI_d <- p$a^2 * W * (1 - 2 * P)
    factor <- exp(z95 * se(interleave(dI_a, dI_d)) / I)
    x <- info[at_theta(info$Theta, t), ]
    i <- x[x$key == "Information", ]
    expect_equal(c(i$lower, i$upper), c(I / factor, I * factor), tolerance = 1e-5)
    # SE = 1 / sqrt(I) decreases in I, so the limits swap.
    e <- x[x$key == "Standard error", ]
    expect_equal(c(e$lower, e$upper), 1 / sqrt(c(I * factor, I / factor)),
                 tolerance = 1e-5)
    # Latent variance fixed to 1: r = I / (I + 1).
    r <- rel[at_theta(rel$theta, t), ]
    expect_equal(c(r$lower, r$upper),
                 c(I / factor / (I / factor + 1), I * factor / (I * factor + 1)),
                 tolerance = 1e-5)

    # A single item: only its own two parameters contribute.
    one <- replace(numeric(10), 3:4, c(dI_a[2], dI_d[2]))
    I2 <- p$a[2]^2 * W[2]
    x <- item[at_theta(item$theta, t), ]
    expect_equal(c(x$lower, x$upper), I2 * exp(c(-1, 1) * z95 * se(one) / I2),
                 tolerance = 1e-5)
  }
})

test_that("an estimated latent variance adds to the uncertainty of reliability", {
  # Rasch model: the odds of the reliability are I * s with s the latent
  # variance, so d log(odds) / dd_j = W_j (1 - 2 P_j) / I and / ds = 1 / s.
  # V is ordered d_1, ..., d_5, s.
  m <- test_model("Rasch_se")
  V <- unname(mirt::vcov(m))
  pars <- mirt::coef(m, simplify = TRUE)
  s <- pars$cov[1, 1]
  x <- conRelPlot(m, ci = TRUE)$data
  for (t in c(-1, 1)) {
    P <- ref_logistic(t + pars$items[, "d"])
    W <- P * (1 - P)
    G <- unname(c(W * (1 - 2 * P) / sum(W), 1 / s))
    odds <- sum(W) * s * exp(c(-1, 1) * z95 * sqrt(drop(G %*% V %*% G)))
    row <- x[at_theta(x$theta, t), ]
    expect_equal(c(row$lower, row$upper), odds / (1 + odds), tolerance = 1e-5)
  }
})

test_that("parameters constrained to be equal count as one parameter", {
  # One common a and five d. V is ordered a, d_1, ..., d_5, so
  # dT/da = sum W_j t. Treating the a's as separate would miss the covariances.
  m <- test_model("equal_a_se")
  V <- unname(mirt::vcov(m))
  expect_equal(ncol(V), 6)
  pars <- mirt::coef(m, simplify = TRUE)$items
  P <- ref_logistic(pars[, "a1"] * 2 + pars[, "d"])
  W <- P * (1 - P)
  G <- unname(c(sum(W) * 2, W))
  half <- z95 * sqrt(drop(G %*% V %*% G)) / 5 / (mean(P) * (1 - mean(P)))
  x <- scaleCharPlot(m, ci = TRUE)$data
  x <- x[at_theta(x$theta, 2), ]
  expect_equal(c(x$lower, x$upper),
               5 * ref_logistic(log(mean(P) / (1 - mean(P))) + c(-1, 1) * half),
               tolerance = 1e-6)
})

test_that("two constrained parameters of the same item add up", {
  # Item 1 with a = d: the logit is a (theta + 1), so its standard error at
  # theta = 1 is 2 SE(a).
  m <- fit_quiet(mirt::expand.table(mirt::LSAT7),
                 mirt::mirt.model("F = 1-5\nCONSTRAIN = (1, a1, d)"), SE = TRUE)
  a <- mirt::coef(m, simplify = TRUE)$items[1, "a1"]
  half <- z95 * 2 * sqrt(mirt::vcov(m)[1, 1])
  d <- tracePlot(m, items = 1, ci = TRUE)$data
  x <- d[at_theta(d$theta, 1), ]
  expect_equal(c(x$lower, x$upper), ref_logistic(2 * a + c(-1, 1) * half),
               tolerance = 1e-5)
})

test_that("bands of multiple-group models use the parameters of each group", {
  # Closed form as above. The columns of V that belong to an item of a group
  # are found by the parameter numbers in mod2values().
  m <- test_model("groups")
  V <- mirt::vcov(m)
  values <- mirt::mod2values(m)
  d <- tracePlot(m, items = "Item_5", ci = TRUE)$data
  for (g in c("new", "old")) {
    v <- values[values$group == g & values$item == "Item_5", ]
    number <- function(name) paste0(name, ".", v$parnum[v$name == name])
    cols <- c(number("a1"), number("d"))
    se <- sqrt(drop(c(2, 1) %*% V[cols, cols] %*% c(2, 1)))
    eta <- v$value[v$name == "a1"] * 2 + v$value[v$name == "d"]
    x <- d[d$group == g & at_theta(d$theta, 2), ]
    expect_equal(c(x$lower, x$upper), ref_logistic(eta + c(-1, 1) * z95 * se),
                 tolerance = 1e-5)
  }
})

test_that("every band contains its curve and stays in the possible range", {
  for (name in c("3PL_se", "graded_se", "gpcm_se", "mixed_se", "groups_graded")) {
    m <- test_model(name)
    inside <- function(d, y, min, max) {
      # 1e-12: rounding error where the curve is practically 0.
      expect_true(all(d$lower <= d[[y]] + 1e-12 & d[[y]] <= d$upper + 1e-12),
                  label = name)
      expect_true(all(d$lower >= min & d$upper <= max), label = name)
      expect_false(anyNA(d[c("lower", "upper")]), label = name)
      # Not degenerate either.
      expect_gt(max(d$upper - d$lower), .01)
    }
    r <- c(-6, 6)
    inside(tracePlot(m, theta_range = r, ci = TRUE)$data, "prob", 0, 1)
    inside(itemInfoPlot(m, theta_range = r, ci = TRUE)$data, "info", 0, Inf)
    inside(conRelPlot(m, theta_range = r, ci = TRUE)$data, "rxx", 0, 1)
    K <- mirt::extract.mirt(m, "K")
    mins <- mirt::extract.mirt(m, "mins")
    inside(scaleCharPlot(m, theta_range = r, ci = TRUE)$data, "score",
           sum(mins), sum(mins + K - 1))
  }
})

test_that("intervals of item locations follow the delta method for b = -d / a", {
  # db/da = d / a^2, db/dd = -1 / a.
  m <- test_model("2PL_se")
  p <- parameters_2pl(m, 5)
  d <- itemDist(m, ci = TRUE)$data
  for (j in 1:5) {
    G <- c(p$d[j] / p$a[j]^2, -1 / p$a[j])
    v <- p$V[2 * j - 1:0, 2 * j - 1:0]
    half <- z95 * sqrt(drop(G %*% v %*% G))
    x <- d[d$item == paste0("Item.", j), ]
    expect_equal(c(x$lower, x$upper), -p$d[j] / p$a[j] + c(-1, 1) * half,
                 tolerance = 1e-5)
  }
})

test_that("thresholds are paired with their own interval", {
  # Graded item: b_k = -d_k / a with V ordered a1, d1, d2, d3 per item.
  m <- test_model("graded_se")
  pars <- mirt::coef(m, simplify = TRUE)$items
  V <- unname(mirt::vcov(m))
  d <- location_data(m, ci_level = .95)
  expect_equal(nrow(d), 12)
  for (row in seq_len(nrow(d))) {
    j <- match(d$item[row], rownames(pars))
    k <- as.integer(substring(d$parameter[row], 2))
    a <- pars[j, "a1"]
    dk <- pars[j, paste0("d", k)]
    cols <- 4 * (j - 1) + c(1, 1 + k)
    G <- unname(c(dk / a^2, -1 / a))
    half <- z95 * sqrt(drop(G %*% V[cols, cols] %*% G))
    expect_equal(c(d$lower[row], d$upper[row]), unname(-dk / a) + c(-1, 1) * half,
                 tolerance = 1e-5)
  }
})

test_that("invalid standard errors give a clear error", {
  m <- test_model("2PL_se")
  m@vcov[1, 1] <- -1
  expect_error(tracePlot(m, ci = TRUE), "valid standard errors")
  m@vcov[1, 1] <- NA
  expect_error(tracePlot(m, ci = TRUE), "valid standard errors")
})

test_that("an extracted group explains why it has no standard errors", {
  g <- mirt::extract.group(test_model("groups"), "new")
  expect_error(tracePlot(g, ci = TRUE), "pass the multiple-group model")
})

test_that("limits collapse to the estimate at the edge of the range", {
  # A probability of exactly 0 or 1 has no finite logit.
  x <- limits_bounded(c(0, 1), c(.1, .1), .95, 0, 1)
  expect_equal(x$lower, c(0, 1))
  expect_equal(x$upper, c(0, 1))
  x <- limits_positive(0, .1, .95)
  expect_equal(c(x$lower, x$upper), c(0, 0))
})
