# Not run on CRAN to keep its check time short (this file fits or scores
# several models). It runs locally and on GitHub Actions.
testthat::skip_on_cran()

# Probability of a correct response for every person (row of theta) and item
# of known_dich, from the parameters in helper-models.R.
known_dich_prob <- function(theta) {
  pars <- known_dich_pars
  vapply(seq_len(nrow(pars)), function(j) {
    ref_dich(theta, pars$a[j], -pars$a[j] * pars$b[j], pars$g[j])$prob[, 2]
  }, numeric(length(theta)))
}

test_that("infit and outfit follow their definitions for known parameters", {
  # known_dich has all 16 response patterns; the persons' thetas are passed
  # in, so everything that enters the statistics is known. Infit and outfit
  # are computed from their definitions in helper-reference.R.
  m <- test_model("known_dich")
  theta <- seq(-1.5, 1.5, length.out = 16)
  X <- as.matrix(expand.grid(easy = 0:1, mid = 0:1, hard = 0:1, guess = 0:1))
  ref <- ref_fit(X, known_dich_prob(theta))

  p <- itemfitPlot(m, Theta = matrix(theta))
  value <- function(key) {
    d <- p$data[p$data$key == key, ]
    d$value[match(known_dich_pars$item, d$item)]
  }
  expect_equal(value("infit"), unname(ref$item_infit), tolerance = 1e-6)
  expect_equal(value("outfit"), unname(ref$item_outfit), tolerance = 1e-6)
  # One infit and one outfit value per item.
  expect_equal(nrow(p$data), 8)
  expect_equal(as.vector(table(p$data$key)), c(4, 4))
})

test_that("infit and outfit of a fitted model follow their definitions", {
  # Fitted 2PL: probabilities from the closed form at the persons' EAP
  # estimates, which are integrated numerically here (helper-reference.R).
  # Tolerance: the two numerical integrations of the EAP differ slightly.
  m <- test_model("2PL")
  X <- as.matrix(mirt::expand.table(mirt::LSAT7))
  pars <- mirt::coef(m, simplify = TRUE)$items
  theta <- ref_eap(X, pars[, "a1"], pars[, "d"])
  P <- vapply(1:5, function(j) ref_dich(theta, pars[j, "a1"], pars[j, "d"])$prob[, 2],
              numeric(length(theta)))
  ref <- ref_fit(X, P)

  p <- itemfitPlot(m)
  expect_equal(p$data$value[p$data$key == "infit"], unname(ref$item_infit),
               tolerance = 1e-4)
  expect_equal(p$data$value[p$data$key == "outfit"], unname(ref$item_outfit),
               tolerance = 1e-4)
})

test_that("items are listed top to bottom in their original order", {
  p <- itemfitPlot(test_model("graded"))
  expect_equal(levels(p$data$item), rev(c("Comfort", "Work", "Future", "Benefit")))
})

test_that("color and shape set the points", {
  p <- itemfitPlot(test_model("2PL"), color = "blue", shape = 16)
  params <- find_layer(p, "GeomPoint")$aes_params
  expect_equal(params$colour, "blue")
  expect_equal(params$shape, 16)
})

test_that("unsupported fit statistics give an error instead of NULL", {
  # S_X2 was unsupported up to ggmirt 0.2.0; Zh still is (it has no p-value).
  expect_error(itemfitPlot(test_model("2PL"), fit_stats = "Zh"), "infit")
  expect_error(itemfitPlot(test_model("2PL"), fit_stats = "Zh"),
               "not currently supported for plotting", fixed = TRUE)
  # Also when infit is requested together with another statistic.
  expect_error(itemfitPlot(test_model("2PL"), fit_stats = c("infit", "S_X2")),
               "currently supported", fixed = TRUE)
})

test_that("the benchmarks 0.5, 1 and 1.5 are marked", {
  # Spec (Linacre, 2002): productive for measurement between 0.5 and 1.5.
  p <- itemfitPlot(test_model("2PL"))
  lines <- unname(unlist(lapply(p$layers, function(l) {
    if (inherits(l$geom, "GeomVline")) l$data$xintercept
  })))
  expect_setequal(lines, c(.5, 1, 1.5))
  expect_equal(p$scales$get_scales("x")$breaks, c(.5, 1, 1.5))
})

# Chi-square type statistics --------------------------------------------------

# S-X2 (Orlando & Thissen, 2000) for 2PL items without collapsing of cells: for
# every sum score k = 1, ..., J - 1, observed and expected proportion correct,
#   X2 = sum_k N_k (O_k - E_k)^2 / (E_k (1 - E_k)).
# The score distributions given theta follow from the Lord-Wingersky recursion.
ref_s_x2 <- function(X, a, d) {
  theta <- seq(-6, 6, length.out = 241)
  prior <- stats::dnorm(theta)
  P <- vapply(seq_along(a), function(j) ref_logistic(a[j] * theta + d[j]),
              numeric(length(theta)))
  scores <- function(items) {
    S <- matrix(1, length(theta), 1)
    for (j in items) S <- cbind(S * (1 - P[, j]), 0) + cbind(0, S * P[, j])
    S
  }
  J <- ncol(X)
  total <- rowSums(X)
  full <- scores(1:J)
  vapply(1:J, function(i) {
    rest <- scores(setdiff(1:J, i))
    sum(vapply(1:(J - 1), function(k) {
      E <- sum(P[, i] * rest[, k] * prior) / sum(full[, k + 1] * prior)
      at_k <- total == k
      sum(at_k) * (mean(X[at_k, i]) - E)^2 / (E * (1 - E))
    }, numeric(1)))
  }, numeric(1))
}

test_that("the RMSEA of S-X2 follows from the statistic's definition", {
  # group_data(): 1200 persons, six items, no sparse cells. df = number of score
  # groups (5) - number of item parameters (2) = 3 and
  # RMSEA = sqrt(max(0, X2 - df) / (df (N - 1))).
  X <- as.matrix(group_data())
  m <- fit_quiet(X, 1)
  pars <- mirt::coef(m, simplify = TRUE)$items
  x2 <- ref_s_x2(X, pars[, "a1"], pars[, "d"])
  d <- itemfitPlot(m, fit_stats = "S_X2")$data
  expect_equal(d$value, sqrt(pmax(0, x2 - 3) / (3 * 1199)), tolerance = 1e-2)
  expect_equal(d$p, stats::pchisq(x2, 3, lower.tail = FALSE), tolerance = 1e-2)
})

test_that("items below alpha are highlighted", {
  m <- test_model("Rasch")
  d <- itemfitPlot(m, fit_stats = "S_X2")$data
  # The boundary is strict: an item with p exactly alpha is not highlighted.
  p <- itemfitPlot(m, fit_stats = "S_X2", alpha = sort(d$p)[3])
  expect_equal(sum(grepl("<", p$data$significance)), 2)
  drawn <- ggplot2::layer_data(p, which(vapply(
    p$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)
  )))
  expect_equal(sum(drawn$colour == "#A3302F"), 2)
})

test_that("p-values are adjusted on request, and the caption says so", {
  m <- test_model("Rasch")
  raw <- itemfitPlot(m, fit_stats = "S_X2")
  holm <- itemfitPlot(m, fit_stats = "S_X2", p.adjust = "holm")
  expect_equal(holm$data$p, stats::p.adjust(raw$data$p, "holm"))
  expect_match(raw$labels$caption, "not adjusted")
  expect_match(holm$labels$caption, "are adjusted.*holm")
})

test_that("items without degrees of freedom are named, not dropped silently", {
  # With 40 persons, the sparse cells of some graded items collapse to df = 0.
  m <- fit_quiet(mirt::Science[1:40, ], 1)
  expect_warning(p <- itemfitPlot(m, fit_stats = "S_X2"),
                 "could not be computed for: Comfort, Future")
  expect_equal(axis_labels(p, "l")[[1]], c("Benefit", "Future", "Work", "Comfort"))
  # Three Rasch items leave no degrees of freedom at all.
  m <- fit_quiet(mirt::expand.table(mirt::LSAT7)[, 1:3], 1, itemtype = "Rasch")
  expect_error(itemfitPlot(m, fit_stats = "S_X2"), "too short for this statistic")
})

test_that("the title names the statistic unless it is set", {
  m <- test_model("2PL")
  expect_equal(itemfitPlot(m)$labels$title, "Item Infit and Outfit Statistics")
  expect_equal(itemfitPlot(m, "S_X2")$labels$title, "Item Fit (S-X2)")
  expect_equal(itemfitPlot(m, "S_X2", title = "T")$labels$title, "T")
})

test_that("alpha is validated", {
  for (alpha in list(0, 1, NA, "a", c(.05, .01))) {
    expect_error(itemfitPlot(test_model("2PL"), "S_X2", alpha = alpha),
                 "`alpha` must be")
  }
})
