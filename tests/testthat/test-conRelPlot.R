test_that("reliability matches I / (I + 1 / latent variance)", {
  for (name in c("2PL", "Rasch", "graded", "mixed")) {
    m <- test_model(name)
    p <- conRelPlot(m, theta_range = c(-1, 1))
    info <- as.vector(mirt::testinfo(m, matrix(p$data$theta)))
    var <- mirt::coef(m, simplify = TRUE)$cov[1, 1]
    expect_equal(p$data$rxx, info / (info + 1 / var), label = name)
  }
})

test_that("reliability lies between 0 and 1", {
  d <- conRelPlot(test_model("graded"), theta_range = c(-6, 6))$data
  expect_true(all(d$rxx > 0 & d$rxx < 1))
})

test_that("results are unchanged from the original implementation (ggmirt 0.1.0)", {
  # Reference values computed with the 0.1.0 conRelPlot(), which used copies
  # of mirt internals and mirt's compiled code, at theta = -4, 0, 4.
  at <- function(p) p$data$rxx[match(c(-4, 0, 4), round(p$data$theta, 2))]
  expect_equal(at(conRelPlot(test_model("2PL"))),
               c(0.22327356824, 0.47856790558, 0.02968302727), tolerance = 1e-6)
  expect_equal(at(conRelPlot(test_model("graded"))),
               c(0.4437768973, 0.6459154686, 0.1888689538), tolerance = 1e-6)
})

test_that("color sets the line color", {
  p <- conRelPlot(test_model("2PL"), color = "blue")
  expect_equal(p$layers[[1]]$aes_params$colour, "blue")
})
