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
  expect_error(itemfitPlot(test_model("2PL"), fit_stats = "S_X2"), "infit")
  expect_error(itemfitPlot(test_model("2PL"), fit_stats = "S_X2"),
               "Only `fit_stats = \"infit\"` is currently supported for plotting.",
               fixed = TRUE)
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
