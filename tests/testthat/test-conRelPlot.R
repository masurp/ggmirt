test_that("reliability of a model with known parameters is I / (I + 1 / variance)", {
  # known_flat (see helper-models.R): test information 4 at theta = 0 and
  # latent variance .25, so r = 4 / (4 + 1 / .25) = .5.
  d <- conRelPlot(test_model("known_flat"))$data
  expect_equal(d$rxx[at_theta(d$theta, 0)], .5, tolerance = 1e-10)
})

test_that("reliability matches I / (I + 1 / latent variance)", {
  # Information from the closed-form item formulas (helper-reference.R), the
  # latent variance from the model's parameter table. The Rasch model
  # estimates its variance, so this also covers a variance other than 1.
  for (name in c("2PL", "Rasch", "graded", "mixed")) {
    m <- test_model(name)
    p <- conRelPlot(m, theta_range = c(-1, 1))
    info <- rowSums(ref_model(m, p$data$theta)$info)
    values <- mirt::mod2values(m)
    var <- values$value[values$name == "COV_11"]
    expect_equal(p$data$rxx, info / (info + 1 / var), tolerance = 1e-8,
                 label = name)
  }
  values <- mirt::mod2values(test_model("Rasch"))
  expect_false(isTRUE(all.equal(values$value[values$name == "COV_11"], 1)))
})

test_that("reliability lies between 0 and 1", {
  d <- conRelPlot(test_model("graded"), theta_range = c(-6, 6))$data
  expect_true(all(d$rxx > 0 & d$rxx < 1))
})

test_that("results are unchanged from the original implementation (ggmirt 0.1.0)", {
  # Characterization test: it pins the output of the 0.1.0 conRelPlot(), which
  # used copies of mirt internals and mirt's compiled code, at theta = -4, 0, 4.
  # It guards the rewrite against drift; correctness is tested above.
  at <- function(p) p$data$rxx[match(c(-4, 0, 4), round(p$data$theta, 2))]
  expect_equal(at(conRelPlot(test_model("2PL"))),
               c(0.22327356824, 0.47856790558, 0.02968302727), tolerance = 1e-6)
  expect_equal(at(conRelPlot(test_model("graded"))),
               c(0.4437768973, 0.6459154686, 0.1888689538), tolerance = 1e-6)
})

test_that("there is one row per theta and the y-axis runs from 0 to 1", {
  p <- conRelPlot(test_model("2PL"), theta_range = c(-1, 1))
  # -1 to 1 in steps of .01: 201 points.
  expect_equal(nrow(p$data), 201)
  expect_equal(p$scales$get_scales("y")$limits, c(0, 1))
})

test_that("color sets the line color", {
  p <- conRelPlot(test_model("2PL"), color = "blue")
  expect_equal(p$layers[[1]]$aes_params$colour, "blue")
  # Documented default.
  expect_equal(conRelPlot(test_model("2PL"))$layers[[1]]$aes_params$colour,
               "#A3302F")
})
